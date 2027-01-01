;; async-dispatch.ss — where core.async runs what is not a channel op: callbacks,
;; go blocks on the thread backend, and thread bodies. Loaded after async.ss,
;; which calls into it at run time only.
;;
;; The model is core.async 1.9.865's, the version the overlay tracks (io-thread,
;; flow, the :io/:mixed/:compute workloads):
;;
;;   - A callback with on-caller? true (put!/take!'s default) runs on the thread
;;     that completes its op: inline when the op completes at once, else on the
;;     thread whose take, put or close completes it, once that thread has let go
;;     of the channel's mutex (dispatch/run honors :on-caller? meta there).
;;   - Any other callback (on-caller? false, a port's Handler, which carries no
;;     such meta), every go block on the :thread backend and every thread body
;;     run on the :mixed executor, which :core-async-dispatch maps to: a cached
;;     pool of daemon platform threads named async-mixed-N.
;;
;; A pending op holds no thread either way. Its handler carries a cb-wake, and
;; whoever completes it hands the callback on from there.

;; --- the :mixed and :compute executors -------------------------------------
;; upstream's (Executors/newCachedThreadPool (counted-thread-factory
;; "async-<workload>-%d" true)): no core threads, no bound, 60s keep-alive. Its
;; SynchronousQueue hands a task straight to an idle worker, the one that went
;; idle LAST (the queue's non-fair mode is a stack), and starts a worker when
;; none is idle. So it is here: each idle worker waits on its own slot, and the
;; idle list is that stack. A worker is #(task cv): task is #f while it waits.
(define-record-type async-pool
  (fields prefix mu (mutable idle) (mutable n))
  (nongenerative async-pool-v1))
(define (make-pool prefix) (make-async-pool prefix (make-mutex) '() 0))
(define mixed-pool (make-pool "async-mixed-"))
(define compute-pool (make-pool "async-compute-"))
(define pool-keep-alive-ms 60000)

(define (async-pool-execute! p thunk)
  (let ((n (jolt-with-mutex (async-pool-mu p)
             (let ((idle (async-pool-idle p)))
               (if (pair? idle)
                   (let ((w (car idle)))
                     (async-pool-idle-set! p (cdr idle))
                     (vector-set! w 0 thunk)
                     (jolt-cv-signal-one! (vector-ref w 1))
                     #f)
                   (let ((n (fx+ (async-pool-n p) 1))) (async-pool-n-set! p n) n))))))
    (when n (pool-spawn-worker! p n thunk))))

;; Go idle and wait for a handoff: the next task, or #f once the keep-alive ran
;; out with none (the worker then leaves the stack and ends).
(define (pool-next-task! p w)
  (jolt-with-mutex (async-pool-mu p)
    (vector-set! w 0 #f)
    (async-pool-idle-set! p (cons w (async-pool-idle p)))
    (let ((deadline (mono-deadline pool-keep-alive-ms)))
      (let wait ()
        (cond ((vector-ref w 0))
              ((mono-due? deadline) (async-pool-idle-set! p (remq w (async-pool-idle p))) #f)
              (else (jolt-condition-wait (vector-ref w 1) (async-pool-mu p) (mono-duration-until deadline))
                    (wait)))))))

;; A worker starts each task with no bindings, since a go or thread body installs a
;; snapshot and leaves it (async.ss), and with no interrupt left by the last one.
;; A new thread's Scheme stack (about 84KB, Chez's default-stack-size) comes out
;; of the heap and counts toward the collect trip like any allocation, so a
;; burst of growth requests collections that cannot reclaim it: the stacks are
;; live. Under a flood of callbacks parked in foreign calls not marked
;; :blocking, each such collection waits for every one of those calls to
;; return (the rendezvous; rt.ss's stall watch says so), and growth crawls one
;; batch per call. So the trip is moved out by what the stack takes; the next
;; collection's policy sets it afresh.
(define pool-thread-stack-bytes (* 96 1024))
(define (pool-spawn-worker! p n first)
  (sa-gc-trip-bytes! (+ (sa-gc-trip-bytes) pool-thread-stack-bytes))
  (fork-runtime-thread #t
    (lambda ()
      (jolt-thread-name-set! (get-thread-id) (string-append (async-pool-prefix p) (number->string n)))
      (let ((w (vector #f (jolt-make-cv))))
        (let loop ((task first))
          (when task
            (dyn-binding-stack '())
            (chez-current-ns-param thread-root-ns)
            (jolt-interrupt-take! (current-interrupt-box))
            (guard (e (#t (async-report-uncaught! "core.async dispatch" e))) (task))
            (loop (pool-next-task! p w))))))))

;; --- clojure.core.async.executor-factory --------------------------------------
;; upstream's executor-for: the system property names a fn (requiring-resolve'd)
;; asked once per workload for an Executor; nil means the default. The
;; :core-async-dispatch workload (callbacks, go blocks) falls back to whatever
;; :mixed gets. Memoized per workload, as upstream memoizes executor-for.
(define kw-core-async-dispatch (keyword #f "core-async-dispatch"))
(define kw-mixed (keyword #f "mixed"))
(define kw-io (keyword #f "io"))
(define kw-compute (keyword #f "compute"))
(define factory-memo '())             ; ((workload . executor-or-#f) ...), replaced whole
(define factory-mu (make-mutex))
(define (factory-executor kw)
  (let ((hit (assq kw factory-memo)))
    (if hit
        (cdr hit)
        (let ((e (jolt-run-program (lambda () (factory-lookup kw)))))
          (jolt-with-mutex factory-mu
            (let ((hit (assq kw factory-memo)))
              (if hit
                  (cdr hit)
                  (begin (set! factory-memo (cons (cons kw e) factory-memo)) e))))))))
;; requiring-resolve on "ns/name", done with the host's own require and cell
;; lookup (a clojure.core reference here would have to be a tree-shaking root)
(define (factory-resolve name)
  (let ((slash (let loop ((i 0))
                 (cond ((fx=? i (string-length name)) #f)
                       ((char=? (string-ref name i) #\/) i)
                       (else (loop (fx+ i 1)))))))
    (and slash
         (let ((ns (substring name 0 slash))
               (nm (substring name (fx+ slash 1) (string-length name))))
           (jolt-require (jolt-symbol #f ns))
           (let ((cell (var-cell-lookup ns nm)))
             (and cell (var-cell-defined? cell) (var-cell-root cell)))))))
(define (factory-lookup kw)
  (let ((name (sys-get-property "clojure.core.async.executor-factory")))
    (and (string? name)
         (let* ((f (factory-resolve name))
                (e (if f (jolt-invoke f kw) jolt-nil)))
           (and (not (jolt-nil? e)) e)))))
;; The executor for a workload: a factory's, else :core-async-dispatch's falls
;; back to :mixed's, else the default (a pool, or 'io for io-thread's fiber).
(define (workload-executor kw)
  (or (factory-executor kw)
      (cond ((eq? kw kw-core-async-dispatch) (workload-executor kw-mixed))
            ((eq? kw kw-mixed) mixed-pool)
            ((eq? kw kw-compute) compute-pool)
            (else 'io))))
;; Run THUNK on WORKLOAD's executor. A pool's worker calls it in a hold (locks.ss
;; jolt-held): it calls the program's code itself, or it is that code
;; (async-exec-program!).
(define (async-exec! kw thunk*)
  (let ((e (workload-executor kw)) (thunk (carry-load-record thunk*)))
    (cond ((async-pool? e) (async-pool-execute! e thunk))
          ((eq? e 'io) (async-fiber-execute thunk))
          (else (jolt-run-program (lambda () (record-method-dispatch e "execute" (jolt-list thunk))))))))
(define (async-exec-program! kw thunk)
  (async-exec! kw (lambda () (jolt-run-program thunk))))
;; :core-async-dispatch, the one callbacks and go blocks run on
(define (async-mixed-execute! thunk) (async-exec-program! kw-core-async-dispatch thunk))

;; --- callbacks ---------------------------------------------------------------
;; A pending op's callback: FN takes the op's value; INLINE? is on-caller?.
(define-record-type cb-wake
  (fields fn inline?)
  (nongenerative cb-wake-v1))

;; Callbacks owed by this thread, newest first, in virtual register 12
;; (rt.ss's slot map), 0 when none: a vreg read is what every channel op pays to
;; find out, and a fresh thread starts with 0. A delivery adds to it under the
;; channel's mutex; the op takes it before letting go (async.ss ac-locked,
;; fibers-async.ss jolt-chan-unlock!) and runs it after (ac-run-owed!).
;; Each entry is #(fn value inline?): data, not a closure over the dispatch,
;; so nothing reachable from a delivery under the lock can park
;; (park-lock-check.ss reads calls by name).
(define (ac-defer! fn v inline?)
  (let ((d (virtual-register jolt-vreg-chan-deferred)))
    (set-virtual-register! jolt-vreg-chan-deferred
                           (cons (vector fn v inline?) (if (pair? d) d '())))))
(define (ac-run-owed! d)
  (for-each (lambda (e)
              (let ((fn (vector-ref e 0)) (v (vector-ref e 1)))
                (if (vector-ref e 2)
                    (let ((r (jolt-call-program (lambda () (fn v)))))
                      (unless (car r) (async-report-uncaught! "core.async callback" (cdr r))))
                    (async-mixed-execute! (lambda () (fn v))))))
            (reverse d)))

;; Hand callback FN its value V, once the channel's mutex is let go either way:
;; run here then, or handed to the pool then. Nothing a dispatch does (a
;; factory's Executor is user code) may run under a channel's lock, as upstream
;; unlocks before dispatch/run.
(define (ac-callback! fn v inline?) (ac-defer! fn v inline?))
;; alt-deliver!'s arm for a cb-wake (called under the channel's mutex)
(define (ac-deliver-cb! w v) (ac-callback! (cb-wake-fn w) v (cb-wake-inline? w)))

;; A Clojure callback for a pending op: invoked with the value, on-caller?
;; given, or read off its :on-caller? meta (a fn a port's take!/put! was handed).
(define on-caller-kw (keyword #f "on-caller?"))
(define (on-caller-fn? cb)
  (let ((m (jolt-meta cb)))
    (and (not (jolt-nil? m)) (jolt-truthy? (jolt-get m on-caller-kw)))))
(define (ac-cb-wake cb on-caller?)
  (make-cb-wake (lambda (v) (jolt-invoke cb v)) on-caller?))

;; An op that completed at once, its callback not on the caller: the pool.
(define (ac-dispatch-cb! cb v)
  (unless (jolt-nil? cb) (async-mixed-execute! (lambda () (jolt-invoke cb v)))))

(def-var! "clojure.core.async" "__mixed-execute"
  (lambda (r) (async-mixed-execute! (runnable->thunk r)) jolt-nil))
;; (__exec r workload) — upstream's dispatch/exec, with the factory honored
(def-var! "clojure.core.async" "__exec"
  (lambda (r kw) (async-exec-program! kw (runnable->thunk r)) jolt-nil))
;; (__executor-for workload) — the factory's Executor for it, or nil
(def-var! "clojure.core.async" "__factory-executor"
  (lambda (kw) (or (factory-executor kw) jolt-nil)))
