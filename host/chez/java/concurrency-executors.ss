;; concurrency-executors.ss — lazy java.util.Timer, Executors pool factories,
;; BlockingQueues (ABQ/LBQ/SynchronousQueue), ScheduledExecutorService,
;; ForkJoinPool, and ReentrantLock / Condition.
;; Loaded on first reference (lazy-shims.ss) after concurrency.ss.

;; --- java.util.Timer / java.util.TimerTask ----------------------------------
;; One background thread per Timer runs its tasks in due order, as the JDK's
;; TimerThread does: due times are wall-clock milliseconds, a period > 0 is fixed
;; rate (the next run is the previous DUE time plus the period) and a period < 0
;; fixed delay (the next run is when this one started, plus the period). A task
;; that throws kills the thread and cancels the timer, as on the JVM.
;;
;; A TimerTask is a proxy over the abstract class, so its own state -- VIRGIN,
;; SCHEDULED, EXECUTED or CANCELLED, plus its period and next due time -- lives in
;; a weak table keyed by the task, and cancel / scheduledExecutionTime are the
;; class's concrete methods (register-abstract-methods!).
;; timer state: #(mu cv queue accepting? name daemon?); queue: tasks, due order
(define timer-serial 0)
(define timer-serial-mu (make-mutex))
(define timertask-states (make-weak-eq-hashtable))     ; task -> #(state next period)
(define timertask-mu (make-mutex))
(define (timertask-state task)
  (jolt-with-mutex timertask-mu
    (or (hashtable-ref timertask-states task #f)
        (let ((v (vector 'virgin 0 0)))
          (hashtable-set! timertask-states task v)
          v))))
(define (timer-next-name)
  (jolt-with-mutex timer-serial-mu
    (let ((n timer-serial)) (set! timer-serial (+ n 1)) (string-append "Timer-" (number->string n)))))
(define (timer-insert q task ts)
  (cond ((null? q) (list task))
        ((< (vector-ref ts 1) (vector-ref (timertask-state (car q)) 1)) (cons task q))
        (else (cons (car q) (timer-insert (cdr q) task ts)))))
(define (timer-wait-ms st ms)
  (jolt-condition-wait (vector-ref st 1) (vector-ref st 0)
    (make-time 'time-duration (* 1000000 (remainder ms 1000)) (quotient ms 1000))))
(define (timer-main-loop st)
  (let loop ()
    (let ((task
           (jolt-with-mutex (vector-ref st 0)
             (let wait ()
               (cond
                 ((and (null? (vector-ref st 2)) (vector-ref st 3))
                  (jolt-condition-wait (vector-ref st 1) (vector-ref st 0)) (wait))
                 ((null? (vector-ref st 2)) #f)          ; cancelled and drained
                 (else
                  (let* ((task (car (vector-ref st 2))) (ts (timertask-state task)))
                    (if (eq? (vector-ref ts 0) 'cancelled)
                        (begin (vector-set! st 2 (cdr (vector-ref st 2))) (wait))
                        (let ((now (now-millis)) (due (vector-ref ts 1)) (period (vector-ref ts 2)))
                          (if (<= due now)
                              (begin
                                (vector-set! st 2 (cdr (vector-ref st 2)))
                                (if (= period 0)
                                    (vector-set! ts 0 'executed)
                                    (begin
                                      (vector-set! ts 1 (if (< period 0) (- now period) (+ due period)))
                                      (vector-set! st 2 (timer-insert (vector-ref st 2) task ts))))
                                task)
                              (begin (timer-wait-ms st (- due now)) (wait))))))))))))
      (when task
        (guard (e (#t (jolt-with-mutex (vector-ref st 0)
                        (vector-set! st 3 #f)
                        (vector-set! st 2 '()))
                      (raise e)))
          (record-method-dispatch task "run" jolt-nil))
        (loop)))))
(define (make-jtimer name daemon?)
  (let* ((st (vector (make-mutex) (jolt-make-cv) '() #t name daemon?))
         (timer (make-jhost "timer" st))
         (t (make-jthread (lambda () (timer-main-loop st) jolt-nil) name)))
    (vector-set! (jhost-state t) 8 daemon?)
    ((host-method-ref "user-thread" "start") t)
    timer))
(for-each (lambda (nm)
            (register-class-ctor! nm
              (lambda args
                (cond ((null? args) (make-jtimer (timer-next-name) #f))
                      ((and (null? (cdr args)) (boolean? (car args))) (make-jtimer (timer-next-name) (car args)))
                      ((and (string? (car args)) (null? (cdr args))) (make-jtimer (car args) #f))
                      ((and (string? (car args)) (pair? (cdr args)) (boolean? (cadr args)) (null? (cddr args)))
                       (make-jtimer (car args) (cadr args)))
                      ((jolt-nil? (car args)) (jolt-throw (jolt-host-throwable "java.lang.NullPointerException" jolt-nil)))
                      (else (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                                             "No matching ctor found for class java.util.Timer")))))))
          '("Timer" "java.util.Timer"))
;; A due time: a delay in ms from now, or a java.util.Date's instant.
(define (timer-due-of x)
  (if (number? x)
      (let ((d (jnum->exact x)))
        (when (< d 0) (throw-jvm (quote IllegalArgumentException) "Negative delay."))
        (+ (now-millis) d))
      (let ((ms (jolt-invoke1 (var-deref "clojure.core" "inst-ms") x)))
        (when (< ms 0) (throw-jvm (quote IllegalArgumentException) "Illegal execution time."))
        ms)))
(define (timer-schedule! self task due period)
  (let ((st (jhost-state self)))
    (jolt-with-mutex (vector-ref st 0)
      (unless (vector-ref st 3)
        (throw-jvm (quote IllegalStateException) "Timer already cancelled."))
      (let ((ts (timertask-state task)))
        (jolt-with-mutex timertask-mu
          (unless (eq? (vector-ref ts 0) 'virgin)
            (throw-jvm (quote IllegalStateException) "Task already scheduled or cancelled"))
          (vector-set! ts 0 'scheduled)
          (vector-set! ts 1 due)
          (vector-set! ts 2 period))
        (vector-set! st 2 (timer-insert (vector-ref st 2) task ts))
        (jolt-cv-wake! (vector-ref st 1)))))
  jolt-nil)
(define (timer-period p)
  (let ((p (jnum->exact p)))
    (when (<= p 0) (throw-jvm (quote IllegalArgumentException) "Non-positive period."))
    p))
(register-host-methods! "timer"
  (list (cons "schedule"
              (lambda (self task when . rest)
                (if (null? rest)
                    (timer-schedule! self task (timer-due-of when) 0)
                    (timer-schedule! self task (timer-due-of when) (- (timer-period (car rest)))))))
        (cons "scheduleAtFixedRate"
              (lambda (self task when period)
                (timer-schedule! self task (timer-due-of when) (timer-period period))))
        (cons "cancel"
              (lambda (self)
                (let ((st (jhost-state self)))
                  (jolt-with-mutex (vector-ref st 0)
                    (vector-set! st 3 #f)
                    (vector-set! st 2 '())
                    (jolt-cv-wake! (vector-ref st 1))))
                jolt-nil))
        (cons "purge"
              (lambda (self)
                (let ((st (jhost-state self)))
                  (jolt-with-mutex (vector-ref st 0)
                    (let* ((q (vector-ref st 2))
                           (keep (filter (lambda (t) (not (eq? 'cancelled (vector-ref (timertask-state t) 0)))) q)))
                      (vector-set! st 2 keep)
                      (- (length q) (length keep)))))))))
(register-abstract-methods! "java.util.TimerTask"
  (list (cons "cancel"
              (lambda (self)
                (let ((ts (timertask-state self)))
                  (jolt-with-mutex timertask-mu
                    (let ((was (eq? (vector-ref ts 0) 'scheduled)))
                      (vector-set! ts 0 'cancelled)
                      was)))))
        (cons "scheduledExecutionTime"
              (lambda (self)
                (let* ((ts (timertask-state self)) (p (vector-ref ts 2)))
                  (if (< p 0) (+ (vector-ref ts 1) p) (- (vector-ref ts 1) p)))))))


;; newVirtualThreadPerTaskExecutor / newThreadPerTaskExecutor: no pool at all, as
;; on the JVM, where the first is newThreadPerTaskExecutor over
;; Thread.ofVirtual().factory(). Slot 22 set routes executor-enqueue! to a fresh
;; thread per task; live-workers (st 4) counts the tasks still running, so
;; shutdown, isTerminated, awaitTermination and close read it as they read a
;; pool's workers, and slot 18 holds their interrupt boxes for shutdownNow. Slot
;; 17 holds the caller's ThreadFactory when one was given (#f means the default
;; virtual factory, whose threads are unnamed), so each task's thread comes from
;; it (name, daemon flag, virtual or platform).
(define (make-thread-per-task-executor factory)
  (let ((ex (make-executor* "vthread-executor" 0 executor-unbounded-workers #f #f #t factory)))
    (vector-set! (jhost-state ex) 22 #t)
    ex))
(define (make-virtual-thread-executor)
  (make-thread-per-task-executor #f))

;; newScheduledThreadPool / newSingleThreadScheduledExecutor / the
;; ScheduledThreadPoolExecutor ctor: a fixed pool (the JVM's grows to
;; Integer.MAX_VALUE on paper and never does in practice, its queue being
;; unbounded) whose tag adds the three schedule methods.
(define (make-scheduled-executor n-workers . spec)
  (apply make-executor* "scheduled-executor" n-workers n-workers #f #f spec))


(let ((single (lambda args (make-executor* "executor-service" 1 1 #f #f #f (pool-thread-factory args))))
      (fixed  (lambda (n . args)
                (let ((n (max 1 (jnum->exact n))))
                  (make-executor* "executor-service" n n #f #f #f (pool-thread-factory args)))))
      ;; the two scheduled factories: the same fixed pools under the tag that
      ;; answers schedule (jolt-hgjo). newSingleThreadScheduledExecutor's class
      ;; is a private delegating wrapper on the JVM, which jolt does not model —
      ;; it reports the pool it wraps, as newSingleThreadExecutor already does.
      (scheduled-single (lambda args (make-scheduled-executor 1 #f (pool-thread-factory args))))
      (scheduled-fixed  (lambda (n . args)
                          (make-scheduled-executor (max 1 (jnum->exact n)) #f (pool-thread-factory args))))
      ;; cached: UNBOUNDED on the JVM, (0, Integer.MAX_VALUE, 60s,
      ;; SynchronousQueue), so a burst of n concurrent tasks gets n threads. This
      ;; was one fixed 32-worker pool, which meant task 33 of a burst did not start
      ;; until an earlier one finished — invisible while tasks are short, and a
      ;; deadlock when they are not: 32 tasks that block waiting for the 33rd (a
      ;; fan-out whose children hand results back through a channel, say) never let
      ;; it run. Growing on demand takes that ceiling away. A grown worker is
      ;; REUSED for a later task and retired after 60s idle.
      (cached (lambda args (make-cached-executor #f (pool-thread-factory args))))
      ;; virtual thread per task: a fresh virtual thread (a fiber) for every task,
      ;; no pool (make-virtual-thread-executor). It used to be the cached pool
      ;; with daemon workers, so a task saw (.isVirtual (Thread/currentThread))
      ;; false and every blocked task held an OS thread. Fibers are daemons, so a
      ;; script that never closes the executor still exits when it returns.
      (vcached (lambda _ (make-virtual-thread-executor)))
      (tpt (lambda (factory)
             (when (jolt-nil? factory) (throw-jvm 'NullPointerException jolt-nil))
             (make-thread-per-task-executor factory)))
      ;; newWorkStealingPool is NOT one of those and stays a fixed pool: a
      ;; ForkJoinPool is sized at availableProcessors, because work stealing is for
      ;; CPU-bound tasks that would only contend if there were more of them than
      ;; cores. It does grow past that, but only to REPLACE a worker the JVM can
      ;; see is blocked in a join, which is a thing jolt cannot see; a flat 32 sits
      ;; between the two bounds and errs toward not stranding a blocking task.
      ;; ForkJoinPool's workers are daemons.
      (stealing (lambda _ (make-executor* "executor-service" 32 32 #f #f #t))))
  (for-each (lambda (nm) (register-class-statics! nm
              (list (cons "newSingleThreadExecutor" single)
                    (cons "newSingleThreadScheduledExecutor" scheduled-single)
                    (cons "newFixedThreadPool" fixed) (cons "newScheduledThreadPool" scheduled-fixed)
                    (cons "newVirtualThreadPerTaskExecutor" vcached)
                    (cons "newThreadPerTaskExecutor" tpt)
                    (cons "newCachedThreadPool" cached) (cons "newWorkStealingPool" stealing)
)))
            '("Executors" "java.util.concurrent.Executors")))

;; --- ArrayBlockingQueue / FutureTask / ThreadPoolExecutor --------------------
;; The construction Grain's SQLite write coordinator does directly:
;; (ThreadPoolExecutor. 1 1 keepAlive unit (ArrayBlockingQueue. n)) plus
;; FutureTask. ArrayBlockingQueue is a real bounded blocking queue (fiber-aware
;; through jolt-cv-wait); FutureTask a run-once future; the ThreadPoolExecutor
;; ctor builds on make-executor* above, sized by maximumPoolSize, its queue
;; argument contributing capacity to .getQueue's view. Tasks flow through the
;; executor's own unbounded queue — the JVM REJECTS a submit when the bounded
;; queue is full, jolt queues it; that is the deliberate divergence here.
;;
;; abq state: #(capacity mutex cond queue-pair count); queue-pair is (out . in)
;; like the executor's. One condition serves takers and putters (broadcast). The
;; jhost TAG is what names the class — "abq" or "lbq" (see LinkedBlockingQueue
;; below) — so everything from here down is written against the tag it is given.
(define (make-abq* tag cap)
  ;; Both classes reject a capacity below 1 at CONSTRUCTION on the JVM, with a
  ;; bare IllegalArgumentException (no message — the JDK's ctor throws the
  ;; no-arg one). jolt used to build the queue: its put then blocked forever and
  ;; its offer always answered false, so a bad argument surfaced as a hang with
  ;; nothing pointing at the ctor that caused it (jolt-eyi).
  (when (< cap 1) (throw-jvm (quote IllegalArgumentException) jolt-nil))
  (make-jhost tag (vector cap (make-mutex) (jolt-make-cv) (cons '() '()) 0)))
(define (make-abq cap) (make-abq* "abq" cap))
(define-jhost-tag-pred (abq? t) (or (string=? t "abq") (string=? t "lbq")))
;; the mutators run under the mutex (jolt-cv-wait's decide, or jolt-with-mutex)
(define (abq-enq! st v)
  (let ((q (vector-ref st 3)))
    (set-cdr! q (cons v (cdr q)))
    (vector-set! st 4 (fx+ (vector-ref st 4) 1))
    (jolt-cv-wake! (vector-ref st 2))))
(define (abq-norm! st)
  (let ((q (vector-ref st 3)))
    (when (and (null? (car q)) (pair? (cdr q)))
      (set-car! q (reverse (cdr q)))
      (set-cdr! q '()))))
;; BlockingQueues take no nil: poll's nil means empty.
(define (bq-null-check v) (when (jolt-nil? v) (throw-jvm (quote NullPointerException) jolt-nil)))
;; the elements head-first, copied out under the mutex
(define (abq-snapshot self)
  (let ((st (jhost-state self)))
    (jolt-with-mutex (vector-ref st 1)
      (abq-norm! st)
      (let ((q (vector-ref st 3))) (append (car q) (reverse (cdr q)))))))
(define (abq-deq! st)
  (abq-norm! st)
  (let* ((q (vector-ref st 3)) (out (car q)) (v (car out)))
    (set-car! q (cdr out))
    (vector-set! st 4 (fx- (vector-ref st 4) 1))
    (jolt-cv-wake! (vector-ref st 2))
    v))
;; a constructor's elements, before anything else can see the queue
(define (abq-fill! q xs)
  (for-each (lambda (v) (bq-null-check v) (abq-enq! (jhost-state q) v)) xs)
  q)
;; put V back at the head, for a drainTo whose target refused it
(define (abq-push-front! st v)
  (let ((q (vector-ref st 3)))
    (set-car! q (cons v (car q)))
    (vector-set! st 4 (fx+ (vector-ref st 4) 1))
    (jolt-cv-wake! (vector-ref st 2))))
;; Take out the first element that is V itself; #f when it has already gone. The
;; members that pick by equals or a predicate choose from a snapshot and then
;; remove this way, since user code may park and so cannot run under the mutex.
(define (abq-remove-eq! self v) ((abq-remover) self v))
;; abq-remove-eq! for an iterator, which goes on from where its last removal was: the
;; queue's own cells are cut, after one copy of them no other reader can hold. PREV is
;; the cell to go on from. It is good while the queue's front is the cell this left
;; there: a take, a clear and another remover each put another cell in its place.
(define (abq-remover)
  (let ((front #f) (prev #f))
    (lambda (self v)
      (let* ((st (jhost-state self)) (q (vector-ref st 3)))
        (define (front! cells) (set-car! q cells) (set! front cells))
        (jolt-with-mutex (vector-ref st 1)
          (unless (and (pair? front) (eq? front (car q)))
            (front! (append (car q) (reverse (cdr q))))
            (set-cdr! q '())
            (set! prev #f))
          (let find ((p prev) (cells (if prev (cdr prev) front)))
            (cond ((null? cells) #f)
                  ((not (eq? (car cells) v)) (find cells (cdr cells)))
                  (else
                   (if p
                       (let ((at-front? (eq? p front)))
                         (set-cdr! p (cdr cells))
                         (front! (cons (car front) (cdr front)))
                         (set! prev (if at-front? front p)))
                       (front! (cdr cells)))
                   (vector-set! st 4 (fx- (vector-ref st 4) 1))
                   (jolt-cv-wake! (vector-ref st 2))
                   #t))))))))
(define (abq-remove-equal! self v)
  (let loop ()
    (let ((hit (memp (lambda (a) (objects-equals? v a)) (abq-snapshot self))))
      ;; gone since the snapshot: another remover had it, so look again
      (and hit (or (abq-remove-eq! self (car hit)) (loop))))))
;; drainTo: one at a time, each added outside the mutex. One the target refuses
;; goes back to the head, so it is not lost.
(define (abq-drain! self c max)
  (bq-null-check c)
  (when (eq? c self) (throw-jvm (quote IllegalArgumentException) jolt-nil))
  (let* ((st (jhost-state self)) (n (min max (vector-ref st 4))))
    (let loop ((k 0))
      (let ((r (and (< k n)
                    (jolt-with-mutex (vector-ref st 1)
                      (and (fx>? (vector-ref st 4) 0) (cons (abq-deq! st) #t))))))
        (if r
            (begin
              (guard (e (#t (jolt-with-mutex (vector-ref st 1) (abq-push-front! st (car r))) (raise e)))
                (cd-call c "add" (car r)))
              (loop (+ k 1)))
            k)))))
;; blocking take/put; timeout is the (n unit) argument list, or #f to wait
;; forever. take answers (v . #t) so a #f ELEMENT stays distinct from a timeout's
;; #f.
;;
;; Each first tries the op outright, and only builds the wait (deadline, ibox,
;; handler, interrupt registration) when that fails: a timed poll on a queue with
;; data in it was paying all of that to run decide once, 1.5-5x an untimed poll
;; (#1303). The JDK makes the same split — lockInterruptibly, then the count
;; check, then the wait. Its lockInterruptibly throws on a set flag even when an
;; element is ready, so the fast path stands aside for a set flag and the wait,
;; which checks the flag first, throws and clears it.
(define (abq-take-now st)
  (and (not (unbox (current-interrupt-box)))
       (jolt-with-mutex (vector-ref st 1)
         (and (fx>? (vector-ref st 4) 0) (cons (abq-deq! st) #t)))))
(define (abq-put-now st v)
  (and (not (unbox (current-interrupt-box)))
       (jolt-with-mutex (vector-ref st 1)
         (and (fx<? (vector-ref st 4) (vector-ref st 0)) (begin (abq-enq! st v) #t)))))
(define (abq-take-wait self timeout)
  (let ((st (jhost-state self)))
    (or (abq-take-now st)
        (jolt-cv-wait-interruptibly "BlockingQueue.take"
                                    (vector-ref st 1) (vector-ref st 2)
                                    (and timeout (ms->timeout (tu-args->ms timeout)))
          (lambda (timed-out?)
            (cond ((fx>? (vector-ref st 4) 0) (cons (abq-deq! st) #t))
                  (timed-out? #f)
                  (else jolt-cv-again)))))))
(define (abq-put-wait self v timeout)
  (bq-null-check v)
  (let ((st (jhost-state self))
        (ms (and timeout (tu-args->ms timeout))))   ; a nil unit throws even with room
    (or (abq-put-now st v)
        (jolt-cv-wait-interruptibly "BlockingQueue.put"
                                    (vector-ref st 1) (vector-ref st 2)
                                    (and ms (ms->timeout ms))
          (lambda (timed-out?)
            (cond ((fx<? (vector-ref st 4) (vector-ref st 0)) (abq-enq! st v) #t)
                  (timed-out? #f)
                  (else jolt-cv-again)))))))
(for-each (lambda (nm) (register-class-ctor! nm
            ;; (cap) / (cap fair) / (cap fair coll): fairness is accepted and
            ;; ignored; a collection that does not fit is IllegalArgumentException
            (case-lambda
              ((cap) (make-abq (jnum->exact cap)))
              ((cap fair) (make-abq (jnum->exact cap)))
              ((cap fair c)
               (bq-null-check c)
               (let ((q (make-abq (jnum->exact cap))) (xs (seq->list (jolt-seq c))))
                 (abq-fill! q xs)
                 (when (> (length xs) (vector-ref (jhost-state q) 0))
                   (throw-jvm (quote IllegalArgumentException) jolt-nil))
                 q)))))
          '("ArrayBlockingQueue" "java.util.concurrent.ArrayBlockingQueue"))
;; LinkedBlockingQueue is the same queue with a different bound: its no-arg ctor
;; is unbounded (Integer.MAX_VALUE capacity, which is literally what the JDK
;; stores and what .remainingCapacity answers), (int) is the bounded form, and
;; (Collection) fills an unbounded one. It gets its OWN tag rather than a second
;; ctor onto "abq" because jhost-tag->fqn is the single value -> class map:
;; sharing the tag would make (class (LinkedBlockingQueue.)) answer
;; ArrayBlockingQueue. The methods themselves are identical, so the tag aliases
;; abq's table instead of copying it (jolt#951).
(define lbq-unbounded-capacity 2147483647)   ; Integer.MAX_VALUE, as the JDK stores it
;; A blocking queue's iterator: over a snapshot, weakly consistent as the JDK's
;; are. Its remove takes the element it last returned out of the queue through
;; REMOVE-EQ!, by identity; one already gone is left alone.
;; State #(queue remove-eq! remaining last has-last?).
(define (make-bq-itr tag q xs remove-eq!) (make-jhost tag (vector q remove-eq! xs jolt-nil #f)))
(define (bqi-left it) (vector-ref (jhost-state it) 2))
(define (bqi-next! it)
  (let ((st (jhost-state it)) (xs (bqi-left it)))
    (when (null? xs) (throw-jvm (quote NoSuchElementException) jolt-nil))
    (vector-set! st 2 (cdr xs))
    (vector-set! st 3 (car xs))
    (vector-set! st 4 #t)
    (car xs)))
(define bq-itr-methods
  (list (cons "hasNext" (lambda (self) (pair? (bqi-left self))))
        (cons "next" bqi-next!)
        (cons "remove" (lambda (self)
          (let ((st (jhost-state self)))
            (unless (vector-ref st 4) (throw-jvm (quote IllegalStateException) jolt-nil))
            (let ((x (vector-ref st 3)))
              (vector-set! st 3 jolt-nil)
              (vector-set! st 4 #f)
              ((vector-ref st 1) (vector-ref st 0) x)
              jolt-nil))))
        (cons "forEachRemaining" (lambda (self f)
          (let loop ()
            (when (pair? (bqi-left self))
              (jolt-fi-call f "accept" (bqi-next! self))
              (loop)))
          jolt-nil))))
(define (register-bq-itr! tag class)
  (jx-class! tag class '("java.util.Iterator"))
  (jx-register! tag 'iter bqi-left #f #f #f)
  (register-host-methods! tag bq-itr-methods))
(register-bq-itr! "jx-abq-itr" "java.util.concurrent.ArrayBlockingQueue$Itr")
(register-bq-itr! "jx-lbq-itr" "java.util.concurrent.LinkedBlockingQueue$Itr")
(for-each (lambda (nm) (register-class-ctor! nm
            (lambda args
              (cond ((null? args) (make-abq* "lbq" lbq-unbounded-capacity))
                    ((number? (car args)) (make-abq* "lbq" (jnum->exact (car args))))
                    ;; (LinkedBlockingQueue. coll) — seeded and unbounded
                    (else (abq-fill! (make-abq* "lbq" lbq-unbounded-capacity)
                                     (let ((s (jolt-seq (car args))))
                                       (if (jolt-nil? s) '() (seq->list s)))))))))
          '("LinkedBlockingQueue" "java.util.concurrent.LinkedBlockingQueue"))
(register-host-methods! "abq"
  (list (cons "offer" (lambda (self v . args)
          (bq-null-check v)
          (if (null? args)
              (let ((st (jhost-state self)))
                (jolt-with-mutex (vector-ref st 1)
                  (if (fx<? (vector-ref st 4) (vector-ref st 0))
                      (begin (abq-enq! st v) #t)
                      #f)))
              (abq-put-wait self v args))))
        (cons "put" (lambda (self v) (abq-put-wait self v #f) jolt-nil))
        (cons "take" (lambda (self) (car (abq-take-wait self #f))))
        (cons "poll" (lambda (self . args)
          (if (null? args)
              (let ((st (jhost-state self)))
                (jolt-with-mutex (vector-ref st 1)
                  (if (fx>? (vector-ref st 4) 0) (abq-deq! st) jolt-nil)))
              (let ((r (abq-take-wait self args)))
                (if r (car r) jolt-nil)))))
        (cons "peek" (lambda (self)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (if (fx>? (vector-ref st 4) 0)
                  (begin (abq-norm! st) (car (car (vector-ref st 3))))
                  jolt-nil)))))
        (cons "size" (lambda (self) (vector-ref (jhost-state self) 4)))
        (cons "remainingCapacity" (lambda (self)
          (let ((st (jhost-state self))) (fx- (vector-ref st 0) (vector-ref st 4)))))
        (cons "isEmpty" (lambda (self) (fx=? 0 (vector-ref (jhost-state self) 4))))
        (cons "clear" (lambda (self)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (let ((q (vector-ref st 3)))
                (set-car! q '()) (set-cdr! q '())
                (vector-set! st 4 0)
                (jolt-cv-wake! (vector-ref st 2)))))
          jolt-nil))
        ;; Collection's half: add is offer-or-throw (Queue.add on a full bounded
        ;; queue is IllegalStateException "Queue full"), and the read-only walks
        ;; take a SNAPSHOT under the mutex — the JVM's iterators are weakly
        ;; consistent too, so a walk never sees a half-moved element.
        (cons "add" (lambda (self v)
          (bq-null-check v)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (if (fx<? (vector-ref st 4) (vector-ref st 0))
                  (begin (abq-enq! st v) #t)
                  (throw-jvm (quote IllegalStateException) "Queue full"))))))
        (cons "contains" (lambda (self v)
          (and (memp (lambda (a) (objects-equals? v a)) (abq-snapshot self)) #t)))
        (cons "remove" (case-lambda
                         ((self) (let ((st (jhost-state self)))
                                   (jolt-with-mutex (vector-ref st 1)
                                     (if (fx>? (vector-ref st 4) 0)
                                         (abq-deq! st)
                                         (throw-jvm (quote NoSuchElementException) jolt-nil)))))
                         ((self v) (abq-remove-equal! self v))))
        (cons "drainTo" (case-lambda
                          ((self c) (abq-drain! self c lbq-unbounded-capacity))
                          ((self c n) (abq-drain! self c (jnum->exact n)))))
        (cons "iterator" (lambda (self)
          (make-bq-itr (if (string=? (jhost-tag self) "abq") "jx-abq-itr" "jx-lbq-itr")
                       self (abq-snapshot self) (abq-remover))))
        (cons "toArray" (lambda (self . args) (cd-to-array (abq-snapshot self) args)))
        ;; the tag, not a literal: "lbq" shares this table and must not print as
        ;; an ArrayBlockingQueue.
        ;; AbstractCollection.toString: the elements, head first
        (cons "toString" (lambda (self) (host-elems-tostring self (abq-snapshot self))))))
(alias-host-methods! "lbq" "abq")
;; --- SynchronousQueue ---------------------------------------------------------
;; A queue with no capacity: each insert waits for a remove and each remove for
;; an insert, so an element is handed from one thread straight to another.
;; promesa's cached-executor builds its ThreadPoolExecutor over one, and that
;; pool honours its handoff rule (executor-enqueue!: a task no idle worker can
;; take starts a thread up to the maximum, and is rejected past it).
;;
;; state #(mutex cond putters takers). PUTTERS are the put/timed-offer elements
;; waiting to be taken, oldest first, each #(value taken?). TAKERS are the
;; take/timed-poll waits with no element yet, oldest first, each a SLOT
;; #(value filled?). At most one of the two lists is non-empty: an insert that
;; finds a taker fills that taker's slot and is done, and a remove that finds a
;; putter takes its element.
;;
;; The slot is what makes a handoff final. Once an insert has filled a slot it
;; has answered true, so the element belongs to that taker: a taker that is then
;; interrupted, or whose timeout runs out before it wakes, still takes the
;; element (keeping the interrupt status set, as the JDK does), and no other
;; remover can reach it. An element dropped into a shared list instead would be
;; orphaned by exactly that interrupt, after its offer had already succeeded.
;; As a Collection the queue is always empty.
(define (make-sync-queue) (make-jhost "sync-queue" (vector (make-mutex) (jolt-make-cv) '() '())))
(define-jhost-tag-pred (sync-queue? t) (string=? t "sync-queue"))
(define (sq-take-item! st)               ; under the mutex, PUTTERS non-empty
  (let ((e (car (vector-ref st 2))))
    (vector-set! st 2 (cdr (vector-ref st 2)))
    (vector-set! e 1 #t)
    (jolt-cv-wake! (vector-ref st 1))
    (vector-ref e 0)))
;; Under the mutex: hand V to the oldest waiting taker, or answer #f with none.
(define (sq-fill-taker! st v)
  (let ((ts (vector-ref st 3)))
    (and (pair? ts)
         (let ((slot (car ts)))
           (vector-set! st 3 (cdr ts))
           (vector-set! slot 0 v)
           (vector-set! slot 1 #t)
           (jolt-cv-wake! (vector-ref st 1))
           #t))))
(define (sq-withdraw! st e) (vector-set! st 2 (remq e (vector-ref st 2))))
;; Hand V over, waiting until a taker has it. TIMEOUT is the (n unit) argument
;; list, or #f to wait for as long as it takes. Answers #t once taken, #f when
;; the timeout runs out first.
(define (sq-put-wait self v timeout)
  (let* ((st (jhost-state self)) (mu (vector-ref st 0)) (e (vector v #f)))
    (or (jolt-with-mutex mu
          (or (sq-fill-taker! st v)
              (begin (vector-set! st 2 (append (vector-ref st 2) (list e))) #f)))
        (guard (x (#t (jolt-with-mutex mu (unless (vector-ref e 1) (sq-withdraw! st e))) (raise x)))
          (jolt-cv-wait-interruptibly "SynchronousQueue.put" mu (vector-ref st 1)
                                      (and timeout (ms->timeout (tu-args->ms timeout)))
            (lambda (timed-out?)
              (cond ((vector-ref e 1) #t)
                    (timed-out? (sq-withdraw! st e) #f)
                    (else jolt-cv-again))))))))
(define (sq-interrupted-exception? x)
  (let ((v (jolt-unwrap-throw x)))
    (and (jolt-ex-info-record? v)
         (equal? (jolt-ex-info-record-class-name v) "java.lang.InterruptedException"))))
;; Take an item, waiting for one. Answers (v . #t), or #f on a timeout.
(define (sq-take-wait self timeout)
  (let* ((st (jhost-state self)) (mu (vector-ref st 0)) (slot (vector jolt-nil #f)))
    (or (jolt-with-mutex mu
          (if (pair? (vector-ref st 2))
              (cons (sq-take-item! st) #t)
              (begin (vector-set! st 3 (append (vector-ref st 3) (list slot))) #f)))
        ;; An interrupt (or any throw) out of the wait: a slot an insert already
        ;; filled is still taken, with the interrupt status set again — the
        ;; insert has answered true and nobody else can take the element. Only
        ;; an unfilled slot is withdrawn.
        (guard (x (#t (let ((filled? (jolt-with-mutex mu
                                       (or (vector-ref slot 1)
                                           (begin (vector-set! st 3 (remq slot (vector-ref st 3))) #f)))))
                        (cond ((not filled?) (raise x))
                              (else (when (sq-interrupted-exception? x)
                                      (set-box! (current-interrupt-box) #t))
                                    (cons (vector-ref slot 0) #t))))))
          (jolt-cv-wait-interruptibly "SynchronousQueue.take" mu (vector-ref st 1)
                                      (and timeout (ms->timeout (tu-args->ms timeout)))
            (lambda (timed-out?)
              (cond ((vector-ref slot 1) (cons (vector-ref slot 0) #t))
                    (timed-out? (vector-set! st 3 (remq slot (vector-ref st 3))) #f)
                    (else jolt-cv-again))))))))
;; An untimed offer: only into the hands of a taker already waiting.
(define (sq-offer-now self v)
  (let ((st (jhost-state self)))
    (jolt-with-mutex (vector-ref st 0) (sq-fill-taker! st v))))
(register-host-methods! "sync-queue"
  (list (cons "offer" (lambda (self v . args)
          (bq-null-check v)
          (if (null? args) (sq-offer-now self v) (sq-put-wait self v args))))
        (cons "put" (lambda (self v) (bq-null-check v) (sq-put-wait self v #f) jolt-nil))
        (cons "add" (lambda (self v)
          (bq-null-check v)
          (or (sq-offer-now self v) (throw-jvm (quote IllegalStateException) "Queue full"))))
        (cons "take" (lambda (self) (car (sq-take-wait self #f))))
        (cons "poll" (lambda (self . args)
          (if (null? args)
              (let ((st (jhost-state self)))
                (jolt-with-mutex (vector-ref st 0)
                  (if (pair? (vector-ref st 2)) (sq-take-item! st) jolt-nil)))
              (let ((r (sq-take-wait self args))) (if r (car r) jolt-nil)))))
        (cons "peek" (lambda (self) jolt-nil))
        (cons "size" (lambda (self) 0))
        (cons "remainingCapacity" (lambda (self) 0))
        (cons "isEmpty" (lambda (self) #t))
        (cons "contains" (lambda (self v) #f))
        (cons "clear" (lambda (self) jolt-nil))
        (cons "iterator" (lambda (self) (make-jiterator (list->cseq '()))))
        (cons "toArray" (lambda (self . args) (cd-to-array '() args)))
        (cons "toString" (lambda (self) "[]"))))
(for-each (lambda (nm) (register-class-ctor! nm (lambda _ (make-sync-queue))))
          '("SynchronousQueue" "java.util.concurrent.SynchronousQueue"))
;; a blocking queue is a java.util Collection: str, seq and the image see its
;; elements (jutil-colls.ss)
(register-jutil-coll! "abq" 'coll abq-snapshot)
(register-jutil-coll! "lbq" 'coll abq-snapshot)
(register-jutil-coll! "sync-queue" 'coll (lambda (q) '()))
;; (seq q), (vec q) over a queue: the same snapshot, head first; (count q) is
;; the size, without one. A SynchronousQueue holds nothing: nil and 0.
(register-seq-arm! abq? (lambda (q) (list->cseq (abq-snapshot q))))
(register-count-arm! abq? (lambda (q) (vector-ref (jhost-state q) 4)))
(register-seq-arm! sync-queue? (lambda (q) jolt-nil))
(register-count-arm! sync-queue? (lambda (q) 0))


;; --- ScheduledExecutorService ------------------------------------------------
;; schedule, scheduleAtFixedRate and scheduleWithFixedDelay on the scheduled pools
;; (jolt-hgjo). Executors/newSingleThreadScheduledExecutor and newScheduledThreadPool
;; answered plain pools, so (.schedule ex f 1 TimeUnit/MILLISECONDS) was "No
;; matching method schedule found taking 3 args".
;;
;; THE POOL'S OWN WORKERS RUN THE DELAYED TASKS, as on the JVM, where a scheduled
;; pool's work queue IS the delay queue (ScheduledThreadPoolExecutor.DelayedWorkQueue)
;; and the workers block on its head. Here the delayed tasks are a second list on
;; the executor state (st 13), in due order, that executor-take-job! reads after
;; the immediate queue and before it parks: a due head is the worker's next job, a
;; head not yet due is what one idle worker's wait is timed against
;; (executor-idle-wait!, which explains the leader). No timer thread, no sleeping
;; thread per task, and the consequences the JVM's design has fall out of it here
;; too — shutdown lets a delayed one-shot run because the worker attending it does
;; not leave until the list is empty, and a pool with every worker busy runs a due
;; task when one frees up, late, rather than growing for it.
;;
;; THE FUTURE is the j-future's five slots — status, value, error, mutex, condition
;; — with five more behind them, so get, deref, cancel, isDone and isCancelled are
;; the j-future's procedures unchanged:
;;   5 due      the mono-millis the task is next due
;;   6 period   0 for a one-shot; >0 for fixed-rate; <0 for fixed-delay — the JVM's
;;              own encoding of the two periodic kinds, in ms
;;   7 thunk
;;   8 seq      the pool's submission number, ordering equal due times FIFO (the
;;              JVM's sequencer does the same)
;;   9 pool     the executor state a periodic run re-queues into
;; A periodic future RUNS AND RESETS: the status goes new -> running -> new around
;; each run and the future never completes normally — .get on it waits until a
;; cancel (CancellationException) or a run that threw (ExecutionException), which
;; also ends the repetition, all as FutureTask.runAndReset has it. cancel therefore
;; wins against a periodic task that is mid-run (its status is new on the JVM
;; while running; here the cancel lands on 'running and the reset honours it),
;; and the run that was in flight finishes and is not re-queued.
;;
;; MILLISECONDS are the pool's clock (mono-millis, the deadline every wait in this
;; file takes), so a period is floored at 1ms after conversion: a 500us period on
;; the JVM runs about two thousand times a second; here it would run without bound.
(define (make-scheduled-future thunk due period seq pool-st)
  (make-jhost "scheduled-future"
              (vector 'new jolt-nil #f (make-mutex) (jolt-make-cv) due period thunk seq pool-st)))
(define (scheduled-future? x) (and (jhost? x) (string=? (jhost-tag x) "scheduled-future")))

;; Queue order: due time, then submission.
(define (sf-before? a b)
  (let ((da (sf-due a)) (db (sf-due b)))
    (or (< da db)
        (and (= da db) (< (vector-ref (jhost-state a) 8) (vector-ref (jhost-state b) 8))))))
;; The delayed list (st 13), every operation with the pool's queue mutex HELD.
(define (executor-delayed-head st)
  (let ((d (vector-ref st 13))) (and (pair? d) (car d))))
(define (executor-delayed-due? st)
  (let ((head (executor-delayed-head st))) (and head (mono-due? (sf-due head)) #t)))
(define (executor-delayed-pop! st)
  (let ((d (vector-ref st 13))) (vector-set! st 13 (cdr d)) (car d)))
;; Insert in due order. A NEW HEAD demotes whoever is timing the old one (their
;; wait is against a later deadline than this task's) and signals one parked worker
;; to claim it; with nobody parked, the next worker through executor-take-job!
;; claims it. The demoted leader wakes on its stale deadline eventually, finds the
;; claim is not its own, and re-polls like anyone else.
(define (executor-delayed-add! st sf)
  (vector-set! st 13
    (let ins ((d (vector-ref st 13)))
      (if (or (null? d) (sf-before? sf (car d))) (cons sf d) (cons (car d) (ins (cdr d))))))
  (when (eq? (car (vector-ref st 13)) sf)
    (vector-set! st 14 #f)
    (when (fx>? (vector-ref st 9) 0) (jolt-cv-signal-one! (vector-ref st 3)))))
;; The next due time of a periodic task after a run: fixed-rate advances from the
;; time it WAS due (a run that overran is followed by the next at once, the JVM's
;; catch-up), fixed-delay from the time the run finished.
(define (sf-advance! sf)
  (let* ((st (jhost-state sf)) (p (vector-ref st 6)))
    (vector-set! st 5 (if (> p 0) (+ (vector-ref st 5) p) (mono-deadline (- p))))))
;; Run SF on the calling thread: claim it (a cancelled one is skipped, as
;; FutureTask.run on a cancelled task does nothing), run, then settle or reset.
;; The worker installs the empty binding stack before calling this; the .run
;; member below runs on the caller's own bindings, as FutureTask.run does.
;; A periodic task re-queues itself UNLESS the pool has shut down meanwhile,
;; in which case it is cancelled instead — what a periodic task that was mid-run
;; when shutdown dropped the rest of them from the queue gets on the JVM too
;; (canRunInCurrentRunState).
(define (scheduled-future-run! sf pool-st)
  (let ((st (jhost-state sf)))
    (when (jolt-with-mutex (vector-ref st 3)
            (and (eq? (vector-ref st 0) 'new)
                 (begin (vector-set! st 0 'running) (task-runner-set! sf) #t)))
      (let* ((r (guard (e (#t (vector-set! st 2 e) #f)) (jolt-invoke (vector-ref st 7))))
             (again? (jolt-with-mutex (vector-ref st 3)
                       (task-runner-clear! sf)
                       (let ((again? (cond ((eq? (vector-ref st 0) 'cancelled) #f)
                                           ((vector-ref st 2) (vector-set! st 0 'done) #f)
                                           ((sf-periodic? sf) (vector-set! st 0 'new) #t)
                                           (else (vector-set! st 1 r) (vector-set! st 0 'done) #f))))
                         (jolt-cv-wake! (vector-ref st 4))
                         again?))))
        (when again?
          (jolt-with-mutex (vector-ref pool-st 2)
            (cond ((vector-ref pool-st 0) (j-future-cancel! sf))
                  ;; queued at most once, at the due time it was queued with: a
                  ;; .run from the caller's thread on a periodic task the pool
                  ;; still holds neither adds a twin nor re-times the entry in
                  ;; place, which would break the list's order
                  ((memq sf (vector-ref pool-st 13)) (void))
                  (else (sf-advance! sf) (executor-delayed-add! pool-st sf)))))))))
;; The three methods' shared entry: reject after shutdown (the JVM's delayedExecute
;; does, with the same AbortPolicy exception submit gets), else build the future
;; under the mutex — its sequence number is the pool's counter — and queue it. A
;; negative delay is now, as on the JVM; a nil task is its NullPointerException.
(define (executor-schedule! self task delay unit period-ms)
  (when (jolt-nil? task) (throw-jvm (quote NullPointerException) jolt-nil))
  (let* ((st (jhost-state self))
         (thunk (runnable->thunk task))
         (due (mono-deadline (max 0 (tu->ms delay unit))))
         (spawn? #f)
         (sf (jolt-with-mutex (vector-ref st 2)
               (and (not (vector-ref st 0))
                    (let ((sf (make-scheduled-future thunk due period-ms (vector-ref st 15) st)))
                      (vector-set! st 15 (fx+ (vector-ref st 15) 1))
                      (executor-delayed-add! st sf)
                      ;; the JVM's ensurePrestart: a core worker to time it, or
                      ;; one worker for a pool of core 0
                      (set! spawn? (and (or (fx<? (vector-ref st 4) (vector-ref st 6))
                                            (fx=? 0 (vector-ref st 4)))
                                        (executor-claim-worker! st)))
                      sf)))))
    (when spawn? (executor-spawn-worker! st))
    (or sf (executor-reject-task! st))))
;; The period, validated on the amount as GIVEN (the JVM throws a bare
;; IllegalArgumentException for period <= 0) and floored at the clock's 1ms after
;; conversion; SIGN is +1 for fixed-rate and -1 for fixed-delay.
(define (scheduled-period-ms period unit sign)
  (unless (and (number? period) (> period 0))
    (throw-jvm (quote IllegalArgumentException) jolt-nil))
  (* sign (max 1 (tu->ms period unit))))
;; ScheduledThreadPoolExecutor's removeOnCancel policy, false by default. Set,
;; a scheduled task that is cancelled leaves the delayed list at once instead of
;; staying in getQueue until its delay runs out. Held beside the pool rather
;; than in its state vector, keyed by that vector, which every task carries.
(define stpe-remove-on-cancel (make-weak-eq-hashtable))
;; A Chez hashtable is not safe to touch from two threads at once, and pools are
;; made, configured and cancelled on many: every access goes through this mutex,
;; as task-runners' do.
(define stpe-remove-on-cancel-mu (make-mutex))
(define (stpe-remove-on-cancel? pool-st)
  (jolt-with-mutex stpe-remove-on-cancel-mu
    (and (hashtable-ref stpe-remove-on-cancel pool-st #f) #t)))
(define (stpe-remove-on-cancel-set! pool-st v)
  (jolt-with-mutex stpe-remove-on-cancel-mu
    (hashtable-set! stpe-remove-on-cancel pool-st v)))
(define (stpe-drop-cancelled! sf)
  (let ((pool-st (vector-ref (jhost-state sf) 9)))
    (when (and (vector? pool-st) (stpe-remove-on-cancel? pool-st))
      (jolt-with-mutex (vector-ref pool-st 2)
        (let ((d (vector-ref pool-st 13)))
          (vector-set! pool-st 13 (remq sf d))
          ;; the head left: the worker timing it re-polls, so a shut-down pool
          ;; with nothing left delayed terminates now, as remove's tryTerminate does
          (when (and (pair? d) (eq? (car d) sf))
            (vector-set! pool-st 14 #f)
            (jolt-cv-wake! (vector-ref pool-st 3))))))))
(derive-host-methods! "scheduled-executor" "executor-service"
  (list (cons "shutdownNow" (lambda (self) (executor-shutdown-now! (jhost-state self) #f)))
        (cons "setRemoveOnCancelPolicy" (lambda (self v)
          (stpe-remove-on-cancel-set! (jhost-state self) (jolt-truthy? v))
          jolt-nil))
        (cons "getRemoveOnCancelPolicy" (lambda (self)
          (stpe-remove-on-cancel? (jhost-state self))))
        (cons "schedule" (lambda (self task delay unit)
          (executor-schedule! self task delay unit 0)))
        (cons "scheduleAtFixedRate" (lambda (self task initial period unit)
          (executor-schedule! self task initial unit (scheduled-period-ms period unit 1))))
        (cons "scheduleWithFixedDelay" (lambda (self task initial delay unit)
          (executor-schedule! self task initial unit (scheduled-period-ms delay unit -1))))))

(set-scheduled-future-run-hook! scheduled-future-run!)
;; --- ForkJoinPool -------------------------------------------------------------
;; The pool behind promesa's default executor (ForkJoinPool/commonPool) and its
;; forkjoin-executor. It is jolt's executor service under the ForkJoinPool class:
;; submit, execute, invokeAll, shutdown and awaitTermination work as they do for
;; a ThreadPoolExecutor, with daemon workers that start as tasks arrive, up to
;; the parallelism, and retire after the keep-alive (60 seconds by default, the
;; JDK's). There is no work stealing and no ForkJoinTask: a task runs on a
;; worker like any other pool's.
;;
;; The commonPool is one pool for the process, sized at availableProcessors - 1
;; (at least 1), as the JDK sizes it, and shutdown and shutdownNow leave it
;; running, as the JDK's do.
;;
;; A ForkJoinWorkerThreadFactory reaches the pool as a ThreadFactory would: each
;; worker is the Thread its newThread answers, started by the pool. So a factory
;; that names its threads or sets their daemon flag (promesa's does both, over
;; defaultForkJoinWorkerThreadFactory) sees those threads run the tasks. The
;; argument its newThread receives is the worker to run rather than the pool, and
;; the Thread it answers is a java.lang.Thread, not a ForkJoinWorkerThread; that
;; is the one divergence a factory can observe.
(define fj-default-keep-alive-ms 60000)
(define (make-forkjoin-pool parallelism factory keep-ms)
  (let ((n (jnum->exact parallelism)))
    (when (or (< n 1) (> n #x7fff))
      (throw-jvm (quote IllegalArgumentException) jolt-nil))
    (make-executor* "forkjoin-pool" 0 n keep-ms #f #t
                    (and factory (not (fj-default-factory? factory)) factory))))
(define fj-default-factory (make-jhost "fj-default-factory" (vector)))
(define (fj-default-factory? x) (eq? x fj-default-factory))
;; newThread(worker): an unstarted daemon Thread over the worker. Called with an
;; actual pool (directly, not by a pool spawning a worker), it answers a daemon
;; Thread with nothing to run.
(register-host-methods! "fj-default-factory"
  (list (cons "newThread" (lambda (self x)
          (let ((t (host-new "java.lang.Thread"
                             (if (and (jhost? x) (string=? (jhost-tag x) "forkjoin-pool"))
                                 (lambda () jolt-nil)
                                 x))))
            (record-method-dispatch t "setDaemon" (jolt-list #t))
            t)))
        (cons "toString" host-object-tostring)))
(define fj-common-pool-cell #f)
(define fj-common-pool-mu (make-mutex))
(define (fj-common-parallelism) (max 1 (- (jolt-available-processors) 1)))
;; Built outside the lock (making a pool can park, which a held lock must not
;; see) and installed under it only if no other thread got there first. A pool
;; that loses that race has no workers yet, since they start with the first task,
;; so dropping it costs nothing.
(define (fj-common-pool)
  (or (jolt-with-mutex fj-common-pool-mu fj-common-pool-cell)
      (let ((p (make-forkjoin-pool (fj-common-parallelism) #f fj-default-keep-alive-ms)))
        (jolt-with-mutex fj-common-pool-mu
          (unless fj-common-pool-cell (set! fj-common-pool-cell p))
          fj-common-pool-cell))))
(define (fj-common? self) (and fj-common-pool-cell (eq? self fj-common-pool-cell)))
;; Its own table rather than the ThreadPoolExecutor's (ForkJoinPool is not one,
;; so derive-host-methods! refuses, and alias-host-methods! would share the
;; table and its overrides): the members a ForkJoinPool has call through to the
;; executor service's.
(define (fj-delegate name)
  (lambda (self . args) (apply (host-method-ref "executor-service" name) self args)))
(register-host-methods! "forkjoin-pool"
  (map (lambda (nm) (cons nm (fj-delegate nm)))
       '("submit" "execute" "invokeAll" "invokeAny" "isShutdown" "isTerminated"
         "awaitTermination" "getPoolSize" "getActiveCount" "toString")))
(register-host-methods! "forkjoin-pool"
  (list (cons "getParallelism" (lambda (self) (vector-ref (jhost-state self) 7)))
        (cons "shutdown" (lambda (self)
          (unless (fj-common? self) ((host-method-ref "executor-service" "shutdown") self))
          jolt-nil))
        (cons "shutdownNow" (lambda (self)
          (if (fj-common? self)
              (host-new "java.util.ArrayList")
              ((host-method-ref "executor-service" "shutdownNow") self))))
        (cons "close" (lambda (self)
          (unless (fj-common? self) ((host-method-ref "executor-service" "close") self))
          jolt-nil))))
;; (), (parallelism), (parallelism factory handler asyncMode), and the JDK 9
;; (parallelism factory handler asyncMode corePoolSize maximumPoolSize
;; minimumRunnable saturate keepAliveTime unit). The handler, asyncMode and the
;; sizing arguments past the parallelism are accepted and not used; keepAliveTime
;; is.
(for-each (lambda (nm) (register-class-ctor! nm
            (case-lambda
              (() (make-forkjoin-pool (jolt-available-processors) #f fj-default-keep-alive-ms))
              ((n) (make-forkjoin-pool n #f fj-default-keep-alive-ms))
              ((n factory handler async?)
               (make-forkjoin-pool n (if (jolt-nil? factory) #f factory) fj-default-keep-alive-ms))
              ((n factory handler async? core max-n min-run saturate keep unit)
               (make-forkjoin-pool n (if (jolt-nil? factory) #f factory) (tu->ms keep unit))))))
          '("ForkJoinPool" "java.util.concurrent.ForkJoinPool"))
;; one list for both spellings: they share a member table, and registering a
;; fresh lambda under each reads as one member registered twice.
(let ((statics (list (cons "commonPool" (lambda () (fj-common-pool)))
                     (cons "getCommonPoolParallelism" (lambda () (fj-common-parallelism)))
                     (cons "defaultForkJoinWorkerThreadFactory" fj-default-factory))))
  (for-each (lambda (nm) (register-class-statics! nm statics))
            '("ForkJoinPool" "java.util.concurrent.ForkJoinPool")))
;; ScheduledThreadPoolExecutor ctor: (corePoolSize [factory] [handler]) — at least
;; one worker, as every pool here (a pool with no worker runs nothing; the JVM's
;; ensurePrestart starts one on demand for core 0).
(for-each (lambda (nm) (register-class-ctor! nm
            (lambda (core-n . rest)
              (make-scheduled-executor (max 1 (jnum->exact core-n)) #f (pool-thread-factory rest)))))
          '("ScheduledThreadPoolExecutor" "java.util.concurrent.ScheduledThreadPoolExecutor"))
;; The future's own members over the j-future's: Delayed's getDelay (remaining
;; time in UNIT, negative once overdue, truncated toward zero as TimeUnit.convert
;; truncates), Comparable's compareTo (queue order), isPeriodic, and
;; RunnableScheduledFuture's run — the task on the caller's thread, which is how a
;; task shutdownNow handed back is run, and which re-queues a periodic one only
;; into a pool that is still open.
(derive-host-methods! "scheduled-future" "j-future"
  (list (cons "getDelay" (lambda (self unit)
          (let ((ms (mono-ms-until (sf-due self))))
            (truncate (if (time-unit? unit) (/ (* ms 1000000) (time-unit-scale unit)) ms)))))
        (cons "compareTo" (lambda (self other)
          (unless (scheduled-future? other)
            (throw-jvm (quote ClassCastException)
                       "cannot compare a ScheduledFutureTask with a non-ScheduledFutureTask"))
          (cond ((eq? self other) 0) ((sf-before? self other) -1) ((sf-before? other self) 1) (else 0))))
        (cons "isPeriodic" (lambda (self) (sf-periodic? self)))
        ;; j-future's cancel, then the pool's removeOnCancel policy
        (cons "cancel" (lambda (self may)
          (let ((r (j-future-cancel! self (jolt-truthy? may))))
            (when (jolt-truthy? r) (stpe-drop-cancelled! self))
            r)))
        (cons "run" (lambda (self) (scheduled-future-run! self (vector-ref (jhost-state self) 9)) jolt-nil))))


;; java.util.concurrent.locks.ReentrantLock — a reentrant mutual-exclusion lock.
;; State: #(monitor), one MONITOR record of its own (make-monitor above), not the
;; object's — (locking lk …) and (.lock lk) are different locks on the JVM and stay
;; different here.
;;
;; A MONITOR AND NOT A CHEZ MUTEX, for the reasons set out at jolt-with-monitor and
;; for the third time in this file (jolt-ga8o, after jolt-3a87 for the monitor and
;; jolt-pb2s for the STM lock). This held a Chez mutex from .lock to .unlock with
;; (current-interrupt-box) as the owner, and a ReentrantLock's region is a USER body:
;; it is as long as the caller's critical section and the caller may park in it. So
;; both halves of locks.ss's premise are false of it, and it failed both ways.
;;
;;   Two fibers on one carrier share a thread and therefore shared that owner, so
;;   the second one's .lock read the owner as ITS OWN identity, took the reentrant
;;   arm, and walked into a section the first was halfway through. Measured with one
;;   carrier and two fibers that lock, park on a channel and unlock: occupancy inside
;;   the section reached 2. The owner test in .unlock is the same test, so a fiber
;;   could also release a lock a sibling took, dropping the mutex the sibling was
;;   still relying on with nothing raised to say so.
;;
;;   And the acquire was COUNTED, so jolt-locks-held stayed above zero for the whole
;;   body and forever if the holder parked in it. The scheduler refuses to preempt
;;   while that count is non-zero, so every later fiber on that carrier became
;;   unpreemptible too — the unbounded starvation window the head of fibers.ss says
;;   no setting can open, reachable from ordinary jolt code.
;;
;; Ownership as a field fixes both at once, and it is not a coincidence that it fixes
;; both: they are one bug seen from two sides, which is that an OS mutex has THREAD
;; granularity and a fiber is not a thread. A field survives a switch, and no counted
;; lock is held while the body runs.
;;
;; What the bounded and interruptible acquires add on top is a deadline and an
;; interrupt check, which monitor-wait! has neither of, so those two poll — through
;; monitor-poll-round!, which yields on a fiber. Sleeping there was the reason a timed
;; tryLock against a sibling fiber could never succeed: the carrier it slept is the one
;; the holder needs in order to reach its release.
(define (make-reentrant-lock) (make-jhost "reentrant-lock" (vector (make-monitor))))
(define (rlock-monitor self) (vector-ref (jhost-state self) 0))
(for-each (lambda (nm) (register-class-ctor! nm (lambda _ (make-reentrant-lock))))
          '("ReentrantLock" "java.util.concurrent.locks.ReentrantLock"))
(define (rlock-interrupted-check! me)
  (when (unbox me)
    (set-box! me #f)
    (jolt-throw (jolt-host-throwable "java.lang.InterruptedException" "lock interrupted"))))
(register-host-methods! "reentrant-lock"
  ;; An uninterruptible acquire: a fiber contender parks on the monitor's waiter
  ;; list and a thread waits on its condition. monitor-exit! wakes both.
  (list (cons "lock" (lambda (self)
          (parameterize ((thread-enter-state 'WAITING)) (monitor-enter! (rlock-monitor self)))
          jolt-nil))
        ;; monitor-exit! is where "unlock from a non-owner throws" already lives, and
        ;; it throws the IllegalMonitorStateException the JVM does.
        (cons "unlock" (lambda (self) (monitor-exit! (rlock-monitor self)) jolt-nil))
        ;; tryLock() gives up at once; tryLock(timeout, unit) keeps trying until the
        ;; deadline. The timeout used to be discarded, so the bounded form gave up
        ;; immediately on any lock that happened to be held at that instant; then it
        ;; was honoured but polled with (sleep), which on a fiber guaranteed it would
        ;; run to the deadline whenever the holder was a sibling.
        (cons "tryLock" (lambda (self . args)
          ;; The deadline is built only once the first try has failed, so an
          ;; uncontended tryLock(timeout) reads no clock. It is exact, and the
          ;; poll gives up once it has passed: (<= (mono-millis) deadline) kept
          ;; trying through the whole millisecond after it, and the 1ms naps on
          ;; top made tryLock(1ms) take 3.5ms. The timed form is interruptible,
          ;; as the JDK's: a set flag throws before the first try, free lock or
          ;; not, and an interrupt during the poll throws too. tryLock() is not.
          (let ((m (rlock-monitor self))
                (ms (tu-args->ms args)))
            (if (not ms)
                (monitor-try-enter! m)
                (let ((me (current-interrupt-box)))
                  (rlock-interrupted-check! me)
                  (or (monitor-try-enter! m)
                      (and (> ms 0)
                           (let ((deadline (ms->deadline-millis ms)))
                             (call-with-thread-state 'TIMED_WAITING
                               (lambda ()
                                 (let attempt ()
                                   ;; Chez has no timed acquire, so poll. The round
                                   ;; yields first so the holder can run.
                                   (cond ((mono-due? deadline) (monitor-try-enter! m))
                                         (else (monitor-poll-round! deadline)
                                               (rlock-interrupted-check! me)
                                               (or (monitor-try-enter! m) (attempt)))))))))))))))
        (cons "lockInterruptibly" (lambda (self)
          (let ((m (rlock-monitor self))
                (me (current-interrupt-box)))
            (rlock-interrupted-check! me)
            (call-with-thread-state 'WAITING
              (lambda ()
                (let loop ()
                  (unless (monitor-try-enter! m)
                    (monitor-poll-round!)
                    (rlock-interrupted-check! me)
                    (loop)))))
            jolt-nil)))
        ;; isLocked is "held by ANY thread"; getHoldCount and isHeldByCurrentThread are
        ;; about the CURRENT one, and the count is 0 rather than the raw depth for a
        ;; caller that does not hold it. The old versions read the raw fields, so
        ;; getHoldCount reported the holder's depth to everybody.
        (cons "isLocked" (lambda (self) (monitor-locked? (rlock-monitor self))))
        (cons "getHoldCount" (lambda (self) (monitor-self-count (rlock-monitor self))))
        (cons "isHeldByCurrentThread"
              (lambda (self) (monitor-held-by-self? (rlock-monitor self))))
        (cons "newCondition" (lambda (self) (condition-make (rlock-monitor self))))
        (cons "toString" (lambda (self) (rlock-tostring self)))))

;; --- Condition (ReentrantLock.newCondition) -----------------------------------
;; State #(monitor waiters wcv): its own wait set on the same monitor's bk, the
;; same protocol Object.wait uses but a separate queue per Condition, so signal
;; wakes only its own waiters. await releases the lock fully and restores the
;; hold depth on reacquire, as ReentrantLock's Condition does on the JVM.
(define (condition-make m)
  (make-jhost "condition" (vector m '() (jolt-make-cv))))
(define (condition-monitor c) (vector-ref (jhost-state c) 0))
(define (condition-waiters c) (vector-ref (jhost-state c) 1))
(define (condition-waiters-set! c ws) (vector-set! (jhost-state c) 1 ws))
(define (condition-cv c) (vector-ref (jhost-state c) 2))
(define (condition-check-owner! m me)
  (unless (monitor-owner? m me)
    (jolt-throw (jolt-host-throwable "java.lang.IllegalMonitorStateException" jolt-nil))))
(define (condition-wait-enter! c me w)
  (let* ((m (condition-monitor c))
         (r (jolt-with-mutex (vector-ref m monitor-i-bk)
              (condition-check-owner! m me)
              (jolt-locks-enter!)
              (let ((saved (vector-ref m monitor-i-count))
                    (fs (vector-ref m monitor-i-fibers)))
                (condition-waiters-set! c (append (condition-waiters c) (list w)))
                (vector-set! m monitor-i-count 0)
                (monitor-release-word! m)
                (vector-set! m monitor-i-fibers '())
                (monitor-wake-entry! m)
                (cons saved fs)))))
    (for-each sa-fiber-resume (cdr r))
    (car r)))
(define (condition-mark-notified! c all?)
  (let ((ws (condition-waiters c)))
    (cond
      ((null? ws) #f)
      (all? (for-each (lambda (w) (set-box! w #t)) ws)
            (condition-waiters-set! c '())
            #t)
      (else (set-box! (car ws) #t)
            (condition-waiters-set! c (cdr ws))
            #t))))
(define (condition-wait-exit! c saved w threw?)
  (let ((m (condition-monitor c)))
    (monitor-enter-masked! m)
    (jolt-with-mutex (vector-ref m monitor-i-bk)
      (vector-set! m monitor-i-count saved)
      (let ((ws (condition-waiters c)))
        (cond
          ((memq w ws) (condition-waiters-set! c (remq w ws)))
          ((and threw? (unbox w))
           (when (condition-mark-notified! c #f)
             (jolt-cv-wake! (condition-cv c))))
          (else (void)))))))
;; Wait on C until signalled or DEADLINE (mono-millis, or #f); answers #t when
;; the deadline passed, #f when signalled. INTERRUPTIBLE? uses the interruptible
;; carrier wait; awaitUninterruptibly preserves the flag and keeps waiting.
(define (condition-wait-until! c deadline interruptible?)
  (let* ((m (condition-monitor c))
         (me (monitor-self))
         (w (box #f))
         (saved #f))
    (define (retake! threw?)
      (condition-wait-exit! c saved w threw?)
      (set! saved #f)
      (jolt-locks-exit!))
    (define (decide timed-out?)
      (cond ((unbox w) 'signaled)
            (timed-out?
             (condition-waiters-set! c (remq w (condition-waiters c)))
             'timeout)
            (else jolt-cv-again)))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (set! saved (condition-wait-enter! c me w))
        (jolt-locks-exit!)
        (let ((r (guard (e (#t (retake! #t) (raise e)))
                   (if interruptible?
                       (jolt-cv-wait-interruptibly jolt-nil
                         (vector-ref m monitor-i-bk) (condition-cv c) deadline decide)
                       (jolt-cv-wait
                         (vector-ref m monitor-i-bk) (condition-cv c) deadline decide)))))
          (retake! #f)
          (eq? r 'timeout)))
      (lambda ()
        (when (and saved (not (jolt-park-unwinding?)))
          (retake! #t))))))
(define (condition-signal! c all?)
  (let ((m (condition-monitor c)) (me (monitor-self)))
    (jolt-with-mutex (vector-ref m monitor-i-bk)
      (condition-check-owner! m me)
      (when (condition-mark-notified! c all?)
        (jolt-cv-wake! (condition-cv c)))))
  jolt-nil)
(define (condition-await! c args)
  (cond
    ((null? args)
     (condition-wait-until! c #f #t)
     jolt-nil)
    (else
     (let ((ms (tu-args->ms args)))
       (not (condition-wait-until! c (and ms (ms->deadline-millis ms)) #t))))))
(define (condition-await-nanos! c nanos)
  (let* ((n (jnum->exact nanos))
         (start (jolt-mono-nanos))
         (deadline (/ (+ start n) 1000000)))
    (condition-wait-until! c deadline #t)
    (->num (- (+ start n) (jolt-mono-nanos)))))
(define (condition-await-until! c date)
  (when (jolt-nil? date)
    (throw-jvm 'NullPointerException jolt-nil))
  (let* ((millis (jnum->exact (record-method-dispatch date "getTime" jolt-nil)))
         (remaining (- millis (now-millis))))
    (not (condition-wait-until! c (ms->deadline-millis remaining) #t))))
(register-host-methods! "condition"
  (list (cons "await" (lambda (self . args) (condition-await! self args)))
        (cons "awaitNanos" condition-await-nanos!)
        (cons "awaitUntil" condition-await-until!)
        (cons "awaitUninterruptibly"
              (lambda (self)
                (condition-wait-until! self #f #f)
                jolt-nil))
        (cons "signal" (lambda (self) (condition-signal! self #f)))
        (cons "signalAll" (lambda (self) (condition-signal! self #t)))
        (cons "toString" host-object-tostring)))

;; ReentrantLock.toString: Object's, then [Unlocked] or [Locked by thread NAME].
;; The owner word is a fiber or a thread's interrupt box, not a Thread, so the
;; name is found from it when asked rather than recorded on every lock: a fiber
;; has its thread object, and a live thread's box is in thread-boxes-by-id. A
;; thread that ended while holding the lock has left that table.
(define (rlock-owner-name owner)
  (cond
    ((jolt-fiber? owner)
     (jolt-str-piece (record-method-dispatch (fiber-thread-object owner) "getName" jolt-nil)))
    ((let-values (((ids boxes) (jolt-with-mutex thread-boxes-mu (hashtable-entries thread-boxes-by-id))))
       (let loop ((i 0))
         (cond ((fx= i (vector-length ids)) #f)
               ((eq? (vector-ref boxes i) owner) (vector-ref ids i))
               (else (loop (fx+ i 1))))))
     => jolt-thread-name)
    (else "<terminated>")))
(define (rlock-tostring self)
  (let ((owner (let ((m (rlock-monitor self)))
                 (jolt-with-mutex (vector-ref m monitor-i-bk) (monitor-owner-id m)))))
    (string-append (host-object-tostring self)
                   (if owner
                       (string-append "[Locked by thread " (rlock-owner-name owner) "]")
                       "[Unlocked]"))))

