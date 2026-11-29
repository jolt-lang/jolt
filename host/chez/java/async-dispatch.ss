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

;; --- the :mixed executor ------------------------------------------------------
;; upstream's (Executors/newCachedThreadPool (counted-thread-factory
;; "async-mixed-%d" true)): no core threads, no bound, 60s keep-alive. Its
;; SynchronousQueue hands a task straight to an idle worker, the one that went
;; idle LAST (the queue's non-fair mode is a stack), and starts a worker when
;; none is idle. So it is here: each idle worker waits on its own slot, and the
;; idle list is that stack.
;;
;; A worker is #(task cv): task is #f while it waits, set by the handoff.
(define mixed-mu (make-mutex))
(define mixed-idle '())
(define mixed-n 0)
(define mixed-keep-alive-ms 60000)

(define (async-mixed-execute! thunk)
  (let ((n (jolt-with-mutex mixed-mu
             (if (pair? mixed-idle)
                 (let ((w (car mixed-idle)))
                   (set! mixed-idle (cdr mixed-idle))
                   (vector-set! w 0 thunk)
                   (jolt-cv-signal-one! (vector-ref w 1))
                   #f)
                 (begin (set! mixed-n (fx+ mixed-n 1)) mixed-n)))))
    (when n (mixed-spawn-worker! n thunk))))

;; Go idle and wait for a handoff: the next task, or #f once the keep-alive ran
;; out with none (the worker then leaves the stack and ends).
(define (mixed-next-task! w)
  (jolt-with-mutex mixed-mu
    (vector-set! w 0 #f)
    (set! mixed-idle (cons w mixed-idle))
    (let ((deadline (mono-deadline mixed-keep-alive-ms)))
      (let wait ()
        (cond ((vector-ref w 0))
              ((mono-due? deadline) (set! mixed-idle (remq w mixed-idle)) #f)
              (else (jolt-condition-wait (vector-ref w 1) mixed-mu (mono-duration-until deadline))
                    (wait)))))))

;; A worker starts each task as a pool thread does: no transaction, no bindings
;; (a go or thread body installs its own), and no interrupt left by the last one.
(define (mixed-spawn-worker! n first)
  (fork-thread/daemon #t
    (lambda ()
      (jolt-thread-name-set! (get-thread-id) (string-append "async-mixed-" (number->string n)))
      (let ((w (vector #f (jolt-make-cv))))
        (let loop ((task first))
          (when task
            (*txn* #f)
            (dyn-binding-stack '())
            (chez-current-ns-param thread-root-ns)
            (jolt-interrupt-take! (current-interrupt-box))
            (guard (e (#t (async-report-uncaught! "core.async dispatch" e))) (task))
            (loop (mixed-next-task! w))))))))

;; --- callbacks ---------------------------------------------------------------
;; A pending op's callback: FN takes the op's value; INLINE? is on-caller?.
(define-record-type cb-wake
  (fields fn inline?)
  (nongenerative cb-wake-v1))

;; Callbacks owed by this thread, run once it holds no channel mutex
;; (ac-run-deferred!, from ac-locked and jolt-chan-unlock!). Newest first.
;; Virtual register 12 (rt.ss's slot map), 0 when none: a vreg read is what
;; every channel op pays to find out, and a fresh thread starts with 0.
(define (ac-defer! thunk)
  (let ((d (virtual-register jolt-vreg-chan-deferred)))
    (set-virtual-register! jolt-vreg-chan-deferred (cons thunk (if (pair? d) d '())))))
(define (ac-run-deferred!)
  (let ((d (virtual-register jolt-vreg-chan-deferred)))
    (when (pair? d)
      (set-virtual-register! jolt-vreg-chan-deferred 0)
      (for-each (lambda (t) (guard (e (#t (async-report-uncaught! "core.async callback" e))) (t)))
                (reverse d))
      (ac-run-deferred!))))

;; Hand callback FN its value V: here, after the mutex, or on the pool.
(define (ac-callback! fn v inline?)
  (if inline?
      (ac-defer! (lambda () (fn v)))
      (async-mixed-execute! (lambda () (fn v)))))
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
