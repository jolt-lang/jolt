;; concurrency.ss — real OS-thread futures + promises for the Chez host.
;;
;; SHARED-HEAP semantics, like JVM Clojure: a future body runs on a native thread
;; (fork-thread) over the SAME heap, so a captured atom is shared and the body's
;; mutations are visible to the parent. deref blocks on a mutex+condition latch.
;;
;; future / future-call / future-cancel / future? / future-done? / future-cancelled?
;; promise / deliver, and the deref extension for both, are bound here (some
;; re-asserted in post-prelude.ss over the overlay's versions).
;;
;; pmap / pcalls / pvalues live in the clojure.core overlay (40-lazy) expressed
;; over `future`, so they light up for free once future-call exists.
;;
;; Loaded near the end of rt.ss — after atoms.ss (jolt-deref, the atom lock) and
;; dyn-binding.ss (the thread-local binding stack we convey into the worker).
;; Requires a threaded Chez build (fork-thread / make-mutex / make-condition).

;; --- time helpers -----------------------------------------------------------
;; A relative duration / absolute deadline from a millisecond count (a jolt number).
;; The duration is ms to the nanosecond, rounded up: ms may be a fraction (what is
;; left of an exact deadline, a TimeUnit finer than a millisecond), and flooring it
;; turned a pause of 0.4ms into none at all and a poll loop into a spin.
(define (ms->duration ms)
  (wait-ns->duration (exact (ceiling (* ms 1000000)))))
;; ms from now as a deadline on mono-millis, the form jolt-cv-wait and the timer
;; take: a fiber's deadline has to be comparable against the clock and against the
;; entries in the shared timer, and a thread's wait is converted from it. One
;; clock, so the two cannot drift apart — and the monotonic one, so a wall-clock
;; step does not move a deadline.
(define (ms->deadline-millis ms) (mono-deadline ms))
;; ms as the timeout of ONE timed wait (jolt-timeout, host/chez/locks.ss): it
;; starts when the wait first has to wait, so a wait that answers at once reads no
;; clock. A plain number of milliseconds is a long to the JVM, so a double is
;; truncated; tu->ms's exact answer for a finer TimeUnit is kept.
(define (ms->timeout ms)
  (jolt-timeout (if (and (number? ms) (exact? ms)) ms (jnum->exact ms))))

;; --- java.util.concurrent.TimeUnit ------------------------------------------
;; A TimeUnit is a scale, so each constant is an object carrying its name and its
;; size in nanoseconds; every method taking a (timeout, unit) pair converts through
;; tu->ms. Nothing modeled TimeUnit before, so none of those methods could be CALLED
;; with a unit at all — which is how each of them went so long with its timeout
;; argument quietly discarded. Adding the type makes them reachable, so they are all
;; fixed below rather than left as newly-reachable silent no-ops.
(define time-unit-nanos
  '(("NANOSECONDS" . 1) ("MICROSECONDS" . 1000) ("MILLISECONDS" . 1000000)
    ("SECONDS" . 1000000000) ("MINUTES" . 60000000000)
    ("HOURS" . 3600000000000) ("DAYS" . 86400000000000)))
(define (make-time-unit nm nanos) (make-jhost "time-unit" (vector nm nanos)))
(define (time-unit? x) (and (jhost? x) (string=? (jhost-tag x) "time-unit")))
(define (time-unit-scale u) (vector-ref (jhost-state u) 1))
;; JVM conversions TRUNCATE toward zero (SECONDS.toMinutes(90) is 1) and
;; saturate at Long's range (DAYS.toMicros(Long.MAX_VALUE) is Long.MAX_VALUE);
;; tu-saturate is below, read only when a conversion runs.
(define (tu-convert self n per)
  (tu-saturate (quotient (* (jnum->exact n) (time-unit-scale self)) per)))

;; (amount, unit) -> milliseconds. A missing or non-TimeUnit unit leaves the amount
;; alone, which is the plain-milliseconds shape awaitTermination has always taken.
;; EXACT, not truncated to a whole millisecond: (.poll q 500 MICROSECONDS) is half
;; a millisecond, where the quotient made it no wait at all.
(define (tu->ms amount unit)
  (let ((n (if (number? amount) (jnum->exact amount) 0)))
    (if (time-unit? unit)
        ;; a unit of a millisecond or more scales by a whole number, which skips
        ;; the rational division the polls with a timeout would pay on every call
        (let ((scale (time-unit-scale unit)))
          (if (fx>= scale 1000000)
              (* n (fxquotient scale 1000000))
              (/ (* n scale) 1000000)))
        n)))

;; The timeout of a (… timeout unit) argument tail, in ms, or #f when absent — the
;; untimed overload of the same method.
(define (tu-args->ms args)
  (cond ((null? args) #f)
        ((null? (cdr args)) (tu->ms (car args) #f))
        ((jolt-nil? (cadr args))
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.util.concurrent.TimeUnit.toNanos(long)\" because \"unit\" is null"))
        (else (tu->ms (car args) (cadr args)))))

(define time-unit-constants
  (map (lambda (p) (cons (car p) (make-time-unit (car p) (cdr p)))) time-unit-nanos))
(register-enum-class! "java.util.concurrent.TimeUnit" time-unit-constants)
;; TimeUnit <-> java.time.temporal.ChronoUnit (the java.time base, autoloaded)
(define time-unit-chrono-names
  '(("NANOSECONDS" . "NANOS") ("MICROSECONDS" . "MICROS") ("MILLISECONDS" . "MILLIS")
    ("SECONDS" . "SECONDS") ("MINUTES" . "MINUTES") ("HOURS" . "HOURS") ("DAYS" . "DAYS")))
(define (time-unit-of-chrono cu)
  (when (jolt-nil? cu) (throw-jvm 'NullPointerException "chronoUnit"))
  (let* ((nm (jolt-final-str (record-method-dispatch cu "name" jolt-nil)))
         (hit (find (lambda (p) (string=? (cdr p) nm)) time-unit-chrono-names)))
    (if hit
        (cdr (assoc (car hit) time-unit-constants))
        ;; named by the ChronoUnit's toString (Weeks), as TimeUnit.of words it
        (throw-jvm 'IllegalArgumentException
                   (string-append "No TimeUnit equivalent for " (jolt-final-str (record-method-dispatch cu "toString" jolt-nil)))))))
;; convert(duration, unit) and convert(Duration): truncated toward zero and
;; saturated at Long's range, as TimeUnit.convert is
(define (tu-saturate n)
  (cond ((> n 9223372036854775807) 9223372036854775807)
        ((< n -9223372036854775808) -9223372036854775808)
        (else n)))
(define (tu-from-nanos self nanos) (tu-saturate (truncate (/ nanos (time-unit-scale self)))))
(register-class-statics! "java.util.concurrent.TimeUnit" (list (cons "of" time-unit-of-chrono)))
(register-host-methods! "time-unit"
  (list (cons "toNanos"   (lambda (self n) (tu-convert self n 1)))
        (cons "toMicros"  (lambda (self n) (tu-convert self n 1000)))
        (cons "toMillis"  (lambda (self n) (tu-convert self n 1000000)))
        (cons "toSeconds" (lambda (self n) (tu-convert self n 1000000000)))
        (cons "toMinutes" (lambda (self n) (tu-convert self n 60000000000)))
        (cons "toHours"   (lambda (self n) (tu-convert self n 3600000000000)))
        (cons "toDays"    (lambda (self n) (tu-convert self n 86400000000000)))
        ;; the same interruptible sleep Thread/sleep takes (java/host-static-methods.ss)
        ;; exact, not tu->ms's whole milliseconds: a sub-millisecond sleep is
        ;; rounded up by the sleep, never down to nothing. A timeout <= 0 does
        ;; nothing at all, as TimeUnit.sleep's own (timeout > 0) guard has it: no
        ;; yield, and no InterruptedException for an already-interrupted thread.
        (cons "sleep"     (lambda (self n)
                            (let ((n (jnum->exact n)))
                              (if (positive? n)
                                  (jolt-thread-sleep-ms
                                    (if (time-unit? self)
                                        (/ (* n (time-unit-scale self)) 1000000)
                                        n))
                                  jolt-nil))))
        (cons "name"      (lambda (self) (vector-ref (jhost-state self) 0)))
        (cons "convert"
              (case-lambda
                ((self d)
                 (tu-from-nanos self (or (duration-arg-nanos d)
                                         (jolt-checkcast "java.time.Duration" d))))
                ((self n unit)
                 (tu-from-nanos self (* (jnum->exact n) (time-unit-scale unit))))))
        ;; timedJoin / timedWait: Thread.join / Object.wait for a timeout in
        ;; this unit; one of zero or less does nothing, as the JDK's guard has it
        (cons "timedJoin" (lambda (self th n)
                            (let ((ms (tu-convert self n 1000000)))
                              (when (positive? (jnum->exact n))
                                (record-method-dispatch th "join" (jolt-list (max ms 1))))
                              jolt-nil)))
        (cons "timedWait" (lambda (self o n)
                            (let ((ms (tu-convert self n 1000000)))
                              (when (positive? (jnum->exact n))
                                (record-method-dispatch o "wait" (jolt-list (max ms 1))))
                              jolt-nil)))
        (cons "toChronoUnit"
              (lambda (self)
                (host-static-ref "java.time.temporal.ChronoUnit"
                                 (cdr (assoc (vector-ref (jhost-state self) 0) time-unit-chrono-names)))))))

;; --- futures ----------------------------------------------------------------
;; A future is a mutable cell guarded by `mu`; workers/derefs coordinate on `cv`.
;;   done?       — result (or cancellation) is final; derefs may proceed
;;   cancelled?  — future-cancel won before the body finished
;;   ok?         — payload is a value (else payload is a raised condition/value)
;;   payload     — the result value, or the captured throw
;;   ibox        — the WORKER's interrupt box, so future-cancel can interrupt the
;;                 running body the way the JVM's cancel(true) does. Allocated by
;;                 future-call and adopted by the worker, not read out of it after
;;                 the fork: a cancel that lands before the worker has run a line
;;                 must still reach it.
;;
;; The tag is jolt-future-v2 and not -v1 because a jolt-future is IMAGE-FORMAT
;; surface (jolt.image round-trips record values by nongenerative tag), so adding a
;; field to the old tag would let a new image read as an old record. `make
;; stateimage` is the gate.
(define-record-type jolt-future
  (fields (mutable done?) (mutable cancelled?) (mutable ok?) (mutable payload) mu cv ibox)
  (nongenerative jolt-future-v2))

;; (future-call thunk): run (thunk) on the solo pool (below). The dynamic
;; bindings and current namespace in effect now are conveyed into the task as a
;; snapshot, and the worker gets its own back afterwards, so an in-ns inside one
;; future does not leak into the next task the pooled thread runs. The result —
;; value or thrown condition — is latched and broadcast; a cancel that already
;; finalized the future makes the late result a no-op, and a cancel that lands
;; before a worker takes the task keeps the body from running at all, as a
;; FutureTask cancelled before run() never runs.
;; A future runs on the agent system's cached pool on the JVM, so after
;; shutdown-agents it is refused.
;; The executors send and send-off (a future too) hand work to: 'send and 'send-off
;; are jolt's own pools, anything else is what set-agent-send-executor! or
;; set-agent-send-off-executor! was given.
(define agent-send-executor 'send)
(define agent-send-off-executor 'send-off)
(define (jolt-future-call thunk)
  (if (symbol? agent-send-off-executor)
      (future-call-pooled thunk)
      (future-call-on agent-send-off-executor thunk)))
;; Run THUNK under a conveyed binding stack and *ns*, putting this thread's own
;; back after: (#t . value) or (#f . condition).
(define (call-conveyed snap ns thunk)
  (let ((own (dyn-binding-stack)) (own-ns (chez-current-ns-param)))
    (dyn-binding-stack (dyn-conveyed snap))
    (chez-current-ns-param ns)
    (let ((r (jolt-call-program thunk)))
      (dyn-binding-stack own)
      (chez-current-ns-param own-ns)
      r)))
(define (jolt-future-settle! f r)
  (jolt-with-mutex (jolt-future-mu f)
    (unless (jolt-future-done? f)            ; not already cancelled
      (jolt-future-ok?-set! f (car r))
      ;; a failure is kept as the throwable, which any build reads back from an image
      (jolt-future-payload-set! f (if (car r) (cdr r) (jolt-unwrap-throw (cdr r))))
      (jolt-future-done?-set! f #t))
    (jolt-cv-wake! (jolt-future-cv f))))
;; On the program's own executor. Cancelling interrupts through the task its
;; submit answered, which the future's ibox slot holds in a vector.
(define (future-call-on exec thunk)
  (let* ((task (vector #f))
         (f (make-jolt-future #f #f #f jolt-nil (make-mutex) (jolt-make-cv) task))
         (snap (dyn-binding-stack))
         (ns (chez-current-ns-param)))
    (vector-set! task 0
      (record-method-dispatch exec "submit"
        (jolt-list
          (lambda ()
            (jolt-held
              (unless (jolt-future-settled? f)
                (jolt-future-settle! f (call-conveyed snap ns (lambda () (jolt-invoke thunk))))))
            jolt-nil))))
    f))
(define (future-call-pooled thunk)
  (when (jolt-agents-shutdown?)
    (jolt-throw (jolt-host-throwable "java.util.concurrent.RejectedExecutionException" jolt-nil)))
  (let* ((ibox (box #f))
         (f (make-jolt-future #f #f #f jolt-nil (make-mutex) (jolt-make-cv) ibox))
         (snap (dyn-binding-stack))
         (ns (chez-current-ns-param)))
    (solo-pool-run!
     (lambda ()
       (unless (jolt-future-settled? f)              ; cancelled before it started
         ;; The worker's flag is the future's flag while the body runs:
         ;; future-cancel sets it, and (Thread/currentThread) inside the body
         ;; hands back a handle onto the same box, so .isInterrupted /
         ;; Thread/interrupted inside the worker and the cancel from outside are
         ;; ONE flag (the shape jolt#727 fixed for Thread.). The worker takes its
         ;; own flag back when the body is done.
         (let ((own (current-os-thread-box)))
           (adopt-interrupt-box! ibox)
           ;; who is running the body, for a load's cycle walk (locks.ss
           ;; jolt-blocked-on): until it settles the payload holds the runner
           (jolt-future-payload-set! f (make-future-runner (get-thread-id)))
           (let* ((slot (agent-pool-take! 'send-off))
                  (_ (jolt-thread-name-set! (get-thread-id) (agent-pool-thread-name 'send-off slot)))
                  (r (call-conveyed snap ns (lambda () (jolt-invoke thunk)))))
             (agent-pool-give! 'send-off slot)
             (adopt-interrupt-box! own)
             (jolt-future-settle! f r))))))
    f))

;; The STM's waits (refs.ss): a transaction blocked by another one's claim waits
;; on that one's latch, a mutex and a jolt-cv, for a bounded time; the owner
;; releases it when it finishes or is killed. The clock times barging.
(set! stm-now-ms (lambda () (quotient (mono-nanos) 1000000)))
(set! stm-raise jolt-raise-thrown)
(set! stm-make-latch (lambda () (vector (make-mutex) (jolt-make-cv) #f)))
(set! stm-latch-wait
  (lambda (l ms)
    (jolt-cv-wait (vector-ref l 0) (vector-ref l 1) (mono-deadline ms)
      (lambda (timed-out?) (if (or timed-out? (vector-ref l 2)) #t jolt-cv-again)))))
(set! stm-latch-release!
  (lambda (l)
    (jolt-with-mutex (vector-ref l 0)
      (vector-set! l 2 #t)
      (jolt-cv-wake! (vector-ref l 1)))))

;; Wrap a task's captured throw in an ExecutionException, the original as the
;; cause so ex-cause and .getCause both reach it. One helper for every place a
;; task's throw surfaces — a clojure `future`'s deref just below, and the .get of
;; either Future shim (the ExecutorService's and FutureTask's, further down) —
;; because the JVM makes a caller catch ExecutionException at all of them.
(define (task-execution-exception e)
  (let ((cause (jolt-unwrap-throw e)))
    (jolt-host-throwable "java.util.concurrent.ExecutionException"
                         (jolt-str-piece cause)
                         cause)))

;; Final value of a settled future (called OUTSIDE the lock): wrap a captured
;; throw in an ExecutionException (JVM semantics), signal a cancellation, else
;; the value. The original exception is stored as the cause so ex-cause works.
(define (jolt-future-finish f)
  (cond
    ;; CancellationException, certified against JVM Clojure 1.12 — @a-cancelled-future
    ;; raises java.util.concurrent.CancellationException there, where jolt raised a
    ;; bare ExceptionInfo, so (catch java.util.concurrent.CancellationException _ …)
    ;; around a deref did not catch on jolt.
    ((jolt-future-cancelled? f)
     (jolt-throw (jolt-host-throwable "java.util.concurrent.CancellationException"
                                      "Future cancelled")))
    ((jolt-future-ok? f) (jolt-future-payload f))
    (else (jolt-throw (task-execution-exception (jolt-future-payload f))))))

;; jolt-cv-wait and not a bare condition-wait, here and at every other wait in this
;; file: @a-future from a go block used to block the fiber's CARRIER, so every other
;; fiber on it stopped until the future settled, and if the thing that would settle
;; it was itself a fiber on that carrier the two deadlocked (jolt-x1no). A fiber
;; parks now and the settle resumes it; a thread still blocks, which is what a
;; thread should do.
;;
;; SPIN BRIEFLY FIRST. A deref of a future still running, or one a worker has
;; not reached yet, is usually answered within a few microseconds, and parking
;; costs more than that: the waker's broadcast, the kernel's wake and the
;; reschedule. The JVM's FutureTask yields before it parks for the same reason,
;; and its handoff queues spin. task-spin-until reads the flag WITHOUT the mutex,
;; so it is only a hint of when to take it: a #t from it is followed by
;; jolt-future-settled? under the mutex, which is what orders the payload's
;; read after the worker's write. A fiber does not spin; it parks, so its carrier
;; runs the other fibers instead.
(define task-spin-rounds 64)
(define (task-spin-until done?)
  (and (not (jolt-current-fiber))
       (let loop ((i 0))
         (cond ((done?) #t)
               ((fx=? i task-spin-rounds) #f)
               (else (thread-yield!) (loop (fx+ i 1)))))))

;; A settled one answers without the wait. The wait begins by checking that the
;; caller may park (jolt-fiber-may-park!, which must precede the commit), and a
;; fiber holding a counted lock may not, so @ on a future or promise that had
;; long since settled threw there, from inside a channel's close! (a
;; transducer's completion) say, although nothing would wait. The settled
;; check takes only the value's own mutex, which never parks.
(define (jolt-future-settled? f)
  (jolt-with-mutex (jolt-future-mu f) (jolt-future-done? f)))

(define (jolt-future-deref f)
  (unless (begin (task-spin-until (lambda () (jolt-future-done? f)))
                 (jolt-future-settled? f))
    (jolt-call-blocked-on f
      (lambda ()
        (jolt-cv-await-settled "future deref" (jolt-future-mu f) (jolt-future-cv f) #f
          (lambda (_timed-out?)
            (if (jolt-future-done? f) #t jolt-cv-again))))))
  (jolt-future-finish f))

;; A running future's payload slot names its runner until the body settles it.
;; Nothing reads the payload of an unsettled future, and the cycle walk reads
;; this one only to follow the edge: a stale read is a settled future, whose
;; waiter is about to be woken anyway.
(define-record-type future-runner (fields ctx) (nongenerative jolt-future-runner-v1))
(let ((prior jolt-block-releaser))
  (set! jolt-block-releaser
    (lambda (obj)
      (cond ((jolt-future? obj)
             (let ((r (jolt-future-payload obj)))
               (and (not (jolt-future-done? obj)) (future-runner? r)
                    (cons (future-runner-ctx r) "a future"))))
            ((and (jhost? obj) (equal? (jhost-tag obj) "user-thread"))
             (let ((id (jthread-running-id (jhost-state obj))))
               (and id (cons id "a thread it joins"))))
            (else (prior obj))))))

;; (deref f timeout-ms timeout-val): wait up to timeout-ms; return timeout-val if
;; it has not settled by the absolute deadline.
(define (jolt-future-deref-timed f ms timeout-val)
  (let ((settled (jolt-cv-await-settled "future deref" (jolt-future-mu f) (jolt-future-cv f)
                                        (ms->timeout ms)
                   (lambda (timed-out?)
                     ;; done? FIRST on both paths: a future that settled as the
                     ;; deadline passed is not a timeout, which is the re-check the
                     ;; old (else (jolt-future-done? f)) arm was there for.
                     (cond ((jolt-future-done? f) #t)
                           (timed-out? #f)
                           (else jolt-cv-again))))))
    (if settled (jolt-future-finish f) timeout-val)))

;; future-cancel: mark the future cancelled+done if it has not settled — so derefs
;; raise and the predicates flip — and INTERRUPT the worker, which is what
;; clojure.core/future-cancel does on the JVM (it calls cancel(true)). A worker
;; blocked in an interruptible wait is thrown out of it; one running compute sees
;; the flag through Thread/interrupted or .isInterrupted, the same as on the JVM,
;; which cannot stop a computation either. Returns true iff this call cancelled it.
;;
;; The interrupt is delivered OUTSIDE the future's mutex. jolt-interrupt-wake-waits!
;; takes the registry's mutex and then each waiter's, and the worker may itself be
;; waiting on something; doing that under mu here would order this future's mutex
;; above the whole set of them for no reason.
(define (jolt-future-cancel f . interrupt?)
  (let ((cancelled (jolt-with-mutex (jolt-future-mu f)
                     (if (jolt-future-done? f)
                         #f
                         (begin (jolt-future-cancelled?-set! f #t)
                                (jolt-future-done?-set! f #t)
                                (jolt-cv-wake! (jolt-future-cv f))
                                #t)))))
    ;; Future.cancel(false) cancels without interrupting the worker
    (when (and cancelled (or (null? interrupt?) (car interrupt?)))
      (let ((b (jolt-future-ibox f)))
        (cond ((box? b)
               (set-box! b #t)
               (jolt-interrupt-wake-waits! b))
              ((vector-ref b 0) => (lambda (task) (future-method task "cancel" #t))))))
    cancelled))


;; future? / future-done? / future-cancelled? / future-cancel over ANY
;; java.util.concurrent.Future, as clojure.core defines them on the JVM:
;; (instance? Future x), .isDone, .isCancelled and .cancel(true). A jolt future
;; answers from its record; a FutureTask, an executor's future, a
;; ScheduledFutureTask or a CompletableFuture (or a reify of Future) through its
;; own methods. They used to accept the jolt future only, so (future? a-FutureTask)
;; was false and future-done? threw on one. Anything that is not a Future is the
;; JVM's failed cast.
(define future-type-sym (jolt-symbol #f "java.util.concurrent.Future"))
(define (jolt-java-future? x)
  (let ((r (instance-check future-type-sym x))) (and r (not (jolt-nil? r)))))
(define (jolt-any-future? x) (or (jolt-future? x) (jolt-java-future? x)))
(define (future-cast-error x)
  (jolt-throw
   (jolt-host-throwable "java.lang.ClassCastException"
     (string-append "class " (guard (e (#t "?")) (jolt-class-label x))
                    " cannot be cast to class java.util.concurrent.Future"))))
(define (future-method x name . args)
  (record-method-dispatch x name (if (null? args) jolt-nil (list->cseq args))))
(define (jolt-native-future-done? x)
  (cond ((jolt-future? x) (jolt-future-done? x))
        ((jolt-java-future? x) (jolt-truthy? (future-method x "isDone")))
        (else (future-cast-error x))))
(define (jolt-native-future-cancelled? x)
  (cond ((jolt-future? x) (jolt-future-cancelled? x))
        ((jolt-java-future? x) (jolt-truthy? (future-method x "isCancelled")))
        (else (future-cast-error x))))
(define (jolt-any-future-cancel x)
  (cond ((jolt-future? x) (jolt-future-cancel x))
        ((jolt-java-future? x) (jolt-truthy? (future-method x "cancel" #t)))
        (else (future-cast-error x))))

;; --- promises ---------------------------------------------------------------
;; A blocking promise (like the JVM): deref parks until deliver, then caches the
;; value. deliver wins once; later delivers return nil.
(define-record-type jolt-promise
  (fields (mutable delivered?) (mutable value) mu cv)
  (nongenerative jolt-promise-v1))

(define (jolt-promise-new) (make-jolt-promise #f jolt-nil (make-mutex) (jolt-make-cv)))

;; (class a-future)/(class a-promise): both are anonymous reify instances of a
;; clojure.core fn on the JVM — clojure.core$future_call$reify__N /
;; clojure.core$promise$reify__N. The __N counter is unstable per eval; jolt
;; matches the stable enclosing-fn prefix and pins __0 (rather than :object).
(register-class-arm! jolt-future? (lambda (f) "clojure.core$future_call$reify__0"))
(register-class-arm! jolt-promise? (lambda (p) "clojure.core$promise$reify__0"))
;; ...and what those reifies implement. A row is needed: to the class graph a
;; $-name with no row is a fn (AFunction), which neither of these is.
(jch-register-supers! "clojure.core$future_call$reify__0"
  '("clojure.lang.IDeref" "clojure.lang.IBlockingDeref" "clojure.lang.IPending"
    "java.util.concurrent.Future"))
(jch-register-supers! "clojure.core$promise$reify__0"
  '("clojure.lang.IDeref" "clojure.lang.IBlockingDeref" "clojure.lang.IPending"
    "clojure.lang.IFn"))

(define (jolt-deliver p v)
  (if (jolt-promise? p)
      (let ((won (jolt-with-mutex (jolt-promise-mu p)
                   (if (jolt-promise-delivered? p)
                       #f
                       (begin (jolt-promise-value-set! p v)
                              (jolt-promise-delivered?-set! p #t)
                              (jolt-cv-wake! (jolt-promise-cv p))
                              #t)))))
        (if won p jolt-nil))
      ;; clojure.core/deliver invokes the supplied value with one argument.
      (jolt-invoke p v)))

;; A delivered promise answers without the wait, as a settled future does
;; (jolt-future-settled?, above).
(define (jolt-promise-settled? p)
  (jolt-with-mutex (jolt-promise-mu p) (jolt-promise-delivered? p)))

;; CountDownLatch.await's order: the interrupt flag is asked ahead of the value, so a
;; thread told to stop does so at its next deref, delivered or not.
(define (jolt-promise-deref p)
  (jolt-interrupt-poll-check! "promise deref")
  (unless (jolt-promise-settled? p)
    (jolt-cv-wait-interruptibly "promise deref" (jolt-promise-mu p) (jolt-promise-cv p) #f
      (lambda (_timed-out?)
        (if (jolt-promise-delivered? p) #t jolt-cv-again))))
  (jolt-promise-value p))

(define (jolt-promise-deref-timed p ms timeout-val)
  (jolt-interrupt-poll-check! "promise deref")
  (let ((got (or (jolt-promise-settled? p)
                 (jolt-cv-wait-interruptibly "promise deref"
                                             (jolt-promise-mu p) (jolt-promise-cv p)
                                             (ms->timeout ms)
                   (lambda (timed-out?)
                     (cond ((jolt-promise-delivered? p) #t)
                           (timed-out? #f)
                           (else jolt-cv-again)))))))
    (if got (jolt-promise-value p) timeout-val)))

;; --- agents (async, per-agent serialized dispatch) --------------------------
;; JVM semantics: send/send-off enqueue an action and a single worker thread
;; applies them to the state IN ORDER; deref reads the (possibly not-yet-updated)
;; state without blocking; await blocks until the queue drains. An action error
;; is handled per the agent's error-mode (:fail halts and stores the error;
;; :continue swallows it and keeps going), with an optional error-handler fired
;; in either mode. Sends made from inside an action are held until it completes.
;; After shutdown-agents, new sends throw RejectedExecutionException.
(define-record-type jolt-agent
  (fields (mutable state) (mutable err) (mutable validator)
          (mutable queue) (mutable running?) mu cv
          (mutable err-mode) (mutable err-handler))
  (nongenerative jolt-agent-v2))

;; A global gate: once shutdown-agents runs, new sends are rejected (running
;; workers still drain their queues). Mirrors the JVM executor shutdown.
(define agents-shutdown? (box #f))
(define (jolt-agents-shutdown?) (unbox agents-shutdown?))
(define (jolt-shutdown-agents)
  (set-box! agents-shutdown? #t)
  (solo-pool-shutdown!)
  (for-each (lambda (e) (unless (symbol? e) (record-method-dispatch e "shutdown" jolt-nil)))
            (list agent-send-off-executor agent-send-executor))
  (exit-release-pools!)
  jolt-nil)

;; --- the process's exit wait ----------------------------------------------------
;; The JVM ends when the program's main returns only once every live non-daemon
;; thread has finished; clojure.main does nothing else, so a script whose last act
;; starts work on a non-daemon thread waits for it. The live count is kept where
;; every thread is forked (lazy-bridge.ss, exit-nondaemon-live), and a thread's
;; daemon flag is the one Thread.isDaemon answers, so the two cannot disagree.
;;
;; The agent system's pools keep a JVM up after their last task as well,
;; certified with timing probes on JDK 21:
;;
;;   future / future-call / pmap  the cached "solo" pool, which jolt runs (below):
;;       its idle workers are live threads until their 60s keep-alive runs out,
;;       so the process ends 60s after the last task finishes.
;;   send-off  the same pool on the JVM; here an agent's actions get a thread of
;;       their own, so exit-linger-after-task! stands in for the idle worker. It
;;       is called as each run of actions ends, on that thread, and only a
;;       non-daemon one counts (a pool thread made on a daemon thread is a daemon).
;;   send / await / await-for  the fixed pool: its workers never time out, so
;;       after one of these the process never ends by itself.
;;
;; shutdown-agents ends both at once; what is still running is waited for, as the
;; JVM's shutdown lets running tasks finish. System/exit, Runtime.halt and an
;; uncaught error end the process without any of this, as there.
;; A babashka task (`jolt run`) is the one entry that is not clojure.main: bb's
;; agent pools are made of DAEMON threads (certified on bb: a future's, a
;; send-off's isDaemon is true), so a task that leaves a future running ends
;; without it, and nothing lingers. jolt.main switches this on before a task runs.
;; A plain Thread and an Executors pool behave as on the JVM under bb too.
(define agent-threads-daemon? #f)
(def-var! "jolt.host" "agent-threads-daemon!"
  (lambda () (set! agent-threads-daemon? #t) jolt-nil))
;; Otherwise an agent pool thread is never a daemon, whatever thread starts it,
;; as clojure.core's pools are not, so the exit waits for it.
(define (fork-agent-thread thunk)
  (fork-runtime-thread agent-threads-daemon? thunk))
(define solo-pool-keep-alive-ms 60000)     ; Executors.newCachedThreadPool's 60L, SECONDS

;; The solo pool: what a future runs on, as clojure.lang.Agent/soloExecutor is on
;; the JVM — a cached pool (0, unbounded, 60s keep-alive), so a worker that has
;; finished a task takes the next one instead of a thread being forked per future
;; (~25us a fork, against ~1us for a handoff to a parked worker). Its idle workers
;; are live threads, so they hold the process up until their keep-alive runs out,
;; which is the exit the JVM has after a future; shutdown-agents shuts the pool
;; down, which retires them at once and lets running tasks finish.
;;
;; Its workers are never daemons, whatever thread's submit starts one, as
;; clojure.core's pools are not (exit-wait-smoke pins a future started from a
;; daemon thread holding the exit); under bb's semantics (agent-threads-daemon!)
;; every worker is one. Made on first use, after jolt.main has settled that.
(define solo-pool #f)
(define solo-pool-mu (make-mutex))
;; Built OUTSIDE the mutex and published under it, so nothing that may park runs
;; with the lock held (park-lock-check.ss); a pool that loses the race to publish
;; is dropped, and with no core workers it has forked nothing.
(define (solo-pool-state)
  (or solo-pool
      (let ((p (make-executor* "executor-service" 0 executor-unbounded-workers
                               solo-pool-keep-alive-ms #f
                               agent-threads-daemon? #f)))
        (jolt-with-mutex solo-pool-mu
          (unless solo-pool (set! solo-pool p))
          solo-pool))))
(define (solo-pool-run! job)
  (executor-enqueue! (solo-pool-state) job))
(define (solo-pool-shutdown!)
  (let ((p (jolt-with-mutex solo-pool-mu solo-pool)))
    (when p (executor-shutdown! (jhost-state p)))))
(define (exit-linger-after-task!)
  (unless (jolt-thread-daemon? (get-thread-id))
    (let ((until (mono-deadline solo-pool-keep-alive-ms)))
      (jolt-with-mutex exit-mu
        (unless exit-pools-shut?
          (when (or (not exit-linger-until) (> until exit-linger-until))
            (set! exit-linger-until until)))))))
(define (exit-hold-pooled!)
  (unless (or agent-threads-daemon? (jolt-thread-daemon? (get-thread-id)))
    (jolt-with-mutex exit-mu
      (unless exit-pools-shut? (set! exit-pooled-held? #t)))))
(define (exit-release-pools!)
  (jolt-with-mutex exit-mu
    (set! exit-pools-shut? #t)
    (set! exit-pooled-held? #f)
    (set! exit-linger-until #f)
    (condition-broadcast exit-cv)))
;; Blocks the calling THREAD until nothing holds the process up. Called at
;; process end on the main thread (the CLI's normal return and a built binary's
;; launcher), never from a fiber.
(define (jolt-await-user-threads!)
  (unless exit-wait-skipped? (await-exit-holds!)))
;; The tooling commands — `jolt build` and its compile workers, the AOT cache
;; worker — are the compiler, not the program: they load the program's
;; namespaces to compile them, and a namespace whose top level starts a future
;; or a pool would otherwise hold the compiler up for that pool's keep-alive
;; (60s per build for test/chez/build-app, whose app.core derefs a future at
;; load). They end when their work is done, as a build tool's compile process
;; does. Set by the CLI dispatch before the command runs.
(define exit-wait-skipped? #f)
(define (jolt-skip-exit-wait!) (set! exit-wait-skipped? #t))
(define (await-exit-holds!)
  (jolt-with-mutex exit-mu
    (let loop ()
      (cond
        ((fx>? exit-nondaemon-live 0) (jolt-condition-wait exit-cv exit-mu) (loop))
        (exit-pooled-held? (jolt-condition-wait exit-cv exit-mu) (loop))
        ((and exit-linger-until (not (mono-due? exit-linger-until)))
         (jolt-condition-wait exit-cv exit-mu (jolt-deadline->timeout exit-linger-until))
         (loop))
        (else (void))))))

;; The agent system's pool threads carry the names the JVM's thread factories give
;; them: send runs on clojure-agent-send-pool-N, send-off and future on
;; clojure-agent-send-off-pool-N, each pool numbering its own threads from 0. A
;; worker takes the lowest number no running worker of its pool holds and gives
;; it back when it ends, as a pool hands work to an idle thread, so the numbers
;; stay as low as the pool's concurrency.
(define agent-pool-slots (vector (vector 0 '()) (vector 0 '())))   ; #(next free)
(define agent-pool-mu (make-mutex))
(define (agent-pool-of pool) (vector-ref agent-pool-slots (if (eq? pool 'send) 0 1)))
(define (agent-pool-take! pool)
  (jolt-with-mutex agent-pool-mu
    (let* ((slot (agent-pool-of pool)) (free (vector-ref slot 1)))
      (if (pair? free)
          (begin (vector-set! slot 1 (cdr free)) (car free))
          (let ((n (vector-ref slot 0))) (vector-set! slot 0 (+ n 1)) n)))))
(define (agent-pool-give! pool n)
  (jolt-with-mutex agent-pool-mu
    (let ((slot (agent-pool-of pool)))
      (vector-set! slot 1 (let ins ((l (vector-ref slot 1)))
                            (if (or (null? l) (< n (car l))) (cons n l) (cons (car l) (ins (cdr l)))))))))
(define (agent-pool-thread-name pool n)
  (string-append (if (eq? pool 'send) "clojure-agent-send-pool-" "clojure-agent-send-off-pool-")
                 (number->string n)))

;; Thread-local list of (agent pool f . args) sent from within the action currently
;; running on this thread (#f outside an action). Holds nested sends until the
;; action completes, like the JVM's ThreadLocal `nested`. Its box-ness is also
;; the signal that *agent* is bound (an action is in flight on this thread).
(define *agent-nested* (sa-make-fresh-parameter #f))
(define (jolt-in-agent-action?) (box? (*agent-nested*)))

;; (agent state :meta m :validator f :error-handler h :error-mode e): the ARef
;; ctor contract like atom's — the validator runs against the initial state,
;; :meta must be a map. Default error-mode is :fail, unless an :error-handler is
;; given (then :continue), matching clojure.core.
(define (jolt-agent-new state . opts)
  (let loop ((o opts) (validator jolt-nil) (m #f) (handler jolt-nil) (mode #f))
    (cond
      ((or (null? o) (null? (cdr o)))
       (let* ((em (or mode (if (jolt-nil? handler) 'fail 'continue)))
              (a (make-jolt-agent state jolt-nil validator (vector '() '()) #f
                                  (make-mutex) (jolt-make-cv) em handler)))
         (jolt-validate-with validator state)
         (when (and m (not (jolt-nil? m)))
           (unless (jolt-map? m)
             (jolt-throw (jolt-host-throwable
                          "java.lang.ClassCastException"
                          (string-append "class " (jolt-class-label m)
                                         " cannot be cast to class clojure.lang.IPersistentMap"))))
           (meta-table-set! a m))
         a))
      ((and (keyword-t? (car o)) (string=? (keyword-t-name (car o)) "validator"))
       (loop (cddr o) (cadr o) m handler mode))
      ((and (keyword-t? (car o)) (string=? (keyword-t-name (car o)) "meta"))
       (loop (cddr o) validator (cadr o) handler mode))
      ((and (keyword-t? (car o)) (string=? (keyword-t-name (car o)) "error-handler"))
       (loop (cddr o) validator m (cadr o) mode))
      ((and (keyword-t? (car o)) (string=? (keyword-t-name (car o)) "error-mode"))
       (loop (cddr o) validator m handler (kw->mode (cadr o))))
      (else (loop (cddr o) validator m handler mode)))))
(define (kw->mode k)
  (let ((n (keyword-t-name k))) (if (string=? n "continue") 'continue 'fail)))
;; agents are watchable IRefs; the worker notifies on each state change.
(register-iref-arm! jolt-agent?)

;; The action queue is an amortized-O(1) FIFO held as a mutable #(out in): `out` is
;; the front, `in` holds sends reversed onto it (an append-to-a-list send was O(n)).
;; These helpers run under the agent mutex.
(define (jagent-q-empty? a)
  (let ((q (jolt-agent-queue a))) (and (null? (vector-ref q 0)) (null? (vector-ref q 1)))))
(define (jagent-q-push! a entry)
  (let ((q (jolt-agent-queue a))) (vector-set! q 1 (cons entry (vector-ref q 1)))))
(define (jagent-q-peek a)
  (let ((q (jolt-agent-queue a)))
    (when (null? (vector-ref q 0))
      (vector-set! q 0 (reverse (vector-ref q 1))) (vector-set! q 1 '()))
    (car (vector-ref q 0))))
(define (jagent-q-pop! a)
  (let ((act (jagent-q-peek a)) (q (jolt-agent-queue a)))
    (vector-set! q 0 (cdr (vector-ref q 0)))
    act))
(define (jagent-q-clear! a)
  (jolt-agent-queue-set! a (vector '() '())))
(define (jagent-q-count a)
  (let ((q (jolt-agent-queue a)))
    (fx+ (length (vector-ref q 0)) (length (vector-ref q 1)))))

;; Each action runs with *agent* bound to its agent, like the JVM's action
;; binding frame — (send a (fn [s] (send *agent* …))) works. The cell resolves
;; lazily (dynamic-var-defaults.ss loads after this file).
(define agent-star-cell #f)
(define (with-agent-binding a thunk)
  (let ((cell (or agent-star-cell
                  (let ((c (var-cell-lookup "clojure.core" "*agent*")))
                    (set! agent-star-cell c) c))))
    (if (not cell)
        (thunk)
        (dyn-with-frame (list (cons cell a)) thunk))))

;; Enqueue an action and start running the queue if the agent is idle. No
;; precondition checks — used by the direct send path (after checks), by
;; nested-send release, and by restart resuming a held queue. A queue entry is
;; (pool env f . args): env is its sender's (sender-env); pool is send or send-off, jolt's own, or an Executor. An
;; action that reaches send's fixed pool holds the process up for good, as that
;; pool's worker does.
(define (jolt-agent-enqueue! a pool env f args)
  (when (eq? pool 'send) (exit-hold-pooled!))
  (when (jolt-with-mutex (jolt-agent-mu a)
          (jagent-q-push! a (cons* pool env f args))
          (and (not (jolt-agent-running? a))
               (begin (jolt-agent-running?-set! a #t) #t)))
    (jolt-agent-run-queue! a))
  a)

;; What a running agent does next: #f when there is nothing to run (the queue is
;; empty, or the agent failed), in which case it is marked idle and its waiters
;; woken; #(exec) when the next action, left on the queue, is an executor's; and
;; when it is for a pool of jolt's own, the action itself, popped if POP?.
(define (jolt-agent-next! a pop?)
  (jolt-with-mutex (jolt-agent-mu a)
    (if (or (not (jolt-nil? (jolt-agent-err a))) (jagent-q-empty? a))
        (begin (jolt-agent-running?-set! a #f)
               (jolt-cv-wake! (jolt-agent-cv a))
               #f)
        (let ((act (jagent-q-peek a)))
          (cond ((not (symbol? (car act))) (vector (car act)))
                (else (when pop? (jagent-q-pop! a)) act))))))

;; Run a running agent's queue from its next action: on a worker of jolt's own
;; for the pools it models, else one execute per action, as the JVM's Agent does.
(define (jolt-agent-run-queue! a)
  (let ((next (jolt-agent-next! a #f)))
    (cond ((not next) (void))
          ((vector? next) (jolt-agent-execute! a (vector-ref next 0)))
          (else (fork-agent-thread
                 (lambda () (jolt-agent-worker a) (jthread-task-over!)))))))

;; An executor that refuses the action (or is nil) has the error handler told, and
;; the action is dropped; the send itself answers the agent. The JVM leaves the
;; action at the head of the queue, where it blocks every later one.
(define (jolt-agent-execute! a exec)
  (let ((r (jolt-call-program
             (lambda ()
               (record-method-dispatch exec "execute"
                 (jolt-list
                   (lambda ()
                     (jolt-held
                       (let ((own (dyn-binding-stack)) (own-ns (chez-current-ns-param)))
                         (jolt-agent-run-action! a (jolt-with-mutex (jolt-agent-mu a) (jagent-q-pop! a)))
                         (dyn-binding-stack own)
                         (chez-current-ns-param own-ns))
                       (jolt-agent-run-queue! a))
                     jolt-nil)))))))
    (unless (car r)
      (jolt-agent-tell-handler a (jolt-unwrap-throw (cdr r)))
      (jolt-with-mutex (jolt-agent-mu a) (jagent-q-pop! a))
      (jolt-agent-run-queue! a))))

;; Dispatch the held nested sends accumulated on this thread, returning the count
;; dispatched (0 outside an action). Release empties the list first so the
;; dispatched sends (which call jolt-agent-enqueue! directly, bypassing the hold)
;; are not re-held.
(define (jolt-release-pending-sends)
  (let ((nested (*agent-nested*)))
    (if (not (box? nested))
        0
        (let ((sends (unbox nested)))
          (set-box! nested '())
          (for-each (lambda (e) (jolt-agent-enqueue! (car e) (cadr e) (caddr e) (cadddr e) (cddddr e)))
                    (reverse sends))
          (length sends)))))

;; Tell the error handler, if any; what it throws is swallowed. It runs as if
;; outside the action: its sends go direct.
(define (jolt-agent-tell-handler a err)
  (let ((handler (jolt-agent-err-handler a)))
    (unless (jolt-nil? handler)
      (parameterize ((*agent-nested* #f))
        (jolt-call-program (lambda () (jolt-invoke handler a err)))))))

;; What an action runs under: the binding stack and *ns* of the send that queued
;; it, as binding-conveyor-fn conveys them; a queue's actions come from different
;; senders. Install leaves it in place for the next action, which nearly always
;; has the same one: writing the two thread parameters around every action cost a
;; quarter of it.
(define (sender-env) (cons (dyn-binding-stack) (chez-current-ns-param)))
(define (install-env! env)
  (let ((s (dyn-binding-stack)))
    (unless (and (pair? s) (eq? (cdr s) (car env)) (eq? (dyn-frame-owner (car s)) 'conveyed))
      (dyn-binding-stack (dyn-conveyed (car env)))))
  (unless (eq? (chez-current-ns-param) (cdr env))
    (chez-current-ns-param (cdr env))))

;; Apply one action (f state arg*) outside the lock (an action may send/deref the
;; same agent). A successful action flushes any nested sends it accumulated; a
;; thrown one tells the error handler and then either continues (:continue, state
;; left untouched) or fails the agent (:fail, error stored, queue halted). Called in a
;; hold (locks.ss jolt-held), as the rest of a queue's run is: the action, its validator
;; and the watches are the program's, and an error anywhere else would leave the agent
;; marked running with nobody running it.
(define (jolt-agent-run-action! a act)
  (parameterize ((*agent-nested* (box '())))
    (install-env! (cadr act))
    (let ((r (jolt-call-program
               (lambda ()
                 (let* ((old (jolt-agent-state a))
                        (nv (with-agent-binding a
                              (lambda () (apply jolt-invoke (caddr act) old (cdddr act))))))
                   (jolt-validate-with (jolt-agent-validator a) nv)
                   (jolt-agent-state-set! a nv)
                   (iref-notify a old nv))))))
      ;; post-action handling runs while *agent-nested* is still the box, so
      ;; the success flush sees the held sends.
      (if (car r)
          (jolt-release-pending-sends)       ; success: flush nested sends
          (let ((err (jolt-unwrap-throw (cdr r))))
            (jolt-agent-tell-handler a err)
            (when (eq? (jolt-agent-err-mode a) 'fail)
              (jolt-with-mutex (jolt-agent-mu a)
                (jolt-agent-err-set! a err)
                (jolt-cv-wake! (jolt-agent-cv a)))))))))

;; Drain the queue's actions sent to jolt's own pools. The worker takes the name
;; of the pool each action was sent to, one number per pool for the worker's life
;; (names: pool -> number, cur: the pool it is named for), and gives the numbers
;; back when it ends: the queue is empty, or its next action is an executor's.
(define (jolt-agent-worker a)
  (define (end! names)
    (for-each (lambda (pn) (agent-pool-give! (car pn) (cdr pn))) names)
    (exit-linger-after-task!))   ; the pool worker this stands for would linger (exit wait)
  (let loop ((names '()) (cur #f))
    (let ((act (jolt-agent-next! a #t)))
      (cond
        ((not act) (end! names))
        ((vector? act) (end! names) (jolt-agent-execute! a (vector-ref act 0)))
        (else
         (let* ((pool (car act))
                (names (if (or (eq? pool cur) (assq pool names))
                           names
                           (cons (cons pool (agent-pool-take! pool)) names))))
           (unless (eq? pool cur)
             (jolt-thread-name-set! (get-thread-id) (agent-pool-thread-name pool (cdr (assq pool names)))))
           (jolt-agent-run-action! a act)
           (loop names pool)))))))

;; send / send-off: enqueue the action, start the worker if idle. (One serialized
;; worker per agent runs both, observably a superset of the JVM fixed/cached pool
;; split; the pool names the worker's thread. An executor given to send-via or a
;; set-agent-send*-executor! runs its own actions.) A send after shutdown-agents, to a failed
;; agent, inside a transaction, or from within an action is handled specially.
;; A send after shutdown-agents is the pool REJECTING the action, which the JVM's
;; Agent catches and hands to the agent's error handler: the send itself returns
;; the agent and the action never runs (certified: (send a inc) after
;; shutdown-agents answers the agent). It used to throw RejectedExecutionException.
;;
;; send and send-off differ only in the pool the JVM runs the action on, and so in
;; what keeps the process up after it: send's fixed pool for good, send-off's cached
;; pool for its keep-alive (the exit wait, below). send-via takes the caller's
;; executor and holds nothing of the agent system's.
;; The fixed pool gains a worker only once an action reaches it (jolt-agent-enqueue!):
;; a send that throws (a failed agent) or is rejected holds nothing up.
(define (jolt-agent-send a f . args)
  (jolt-agent-dispatch agent-send-executor a (sender-env) f args))
(define (jolt-agent-send-off a f . args)
  (jolt-agent-dispatch agent-send-off-executor a (sender-env) f args))
;; A send inside a transaction is held as a thunk the commit runs (refs.ss).
;; The clojure.core agent fns hint their receiver ^clojure.lang.Agent.
(define (agent-op-check a method)
  (unless (jolt-agent? a)
    (jolt-cast-throw a "clojure.lang.Agent"
                     (jolt-null-invoke (string-append "clojure.lang.Agent." method) "a"))))
(define agent-dispatch-method
  "dispatch(clojure.lang.IFn, clojure.lang.ISeq, java.util.concurrent.Executor)")
(define (jolt-agent-dispatch pool a env f* args)
  (define f (carry-load-record f*))
  (agent-op-check a agent-dispatch-method)
  (cond
    ((and (symbol? pool) (jolt-agents-shutdown?))
     (jolt-agent-tell-handler a (jolt-host-throwable
                                 "java.util.concurrent.RejectedExecutionException" jolt-nil)))
    ((not (jolt-nil? (jolt-agent-err a)))
     (jolt-throw (jolt-host-throwable "java.lang.RuntimeException"
                                      "Agent is failed, needs restart")))
    ((*txn*)
     (let ((txn (*txn*)))
       (jolt-txn-pending-sends-set! txn
         (cons (lambda () (jolt-agent-dispatch pool a env f args))
               (jolt-txn-pending-sends txn)))))
    ((jolt-in-agent-action?)
     (let ((nested (*agent-nested*)))
       (set-box! nested (cons (cons* a pool env f args) (unbox nested)))))
    (else (jolt-agent-enqueue! a pool env f args)))
  a)

;; (await & agents) / (await-for ms & agents): block until each agent's queue has
;; drained. Illegal inside a transaction or an agent action; a failed agent
;; rethrows its stored error (the JVM dispatches a sentinel action that would
;; throw on a failed agent). await-for returns false on timeout.
(define (jolt-agent-await-check)
  (when (*txn*)
    (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException" "await in transaction")))
  (when (jolt-in-agent-action?)
    (jolt-throw (jolt-host-throwable "java.lang.Exception" "Can't await in agent action"))))
;; An already-failed agent rejects the await like it rejects a send — the JVM's
;; await dispatches a latch action to each agent and the send throws (verified
;; against JVM Clojure 1.12). The same throw fires when an agent fails DURING
;; the wait: the loop below exits on the failure broadcast (the worker halts and
;; broadcasts), and the post-loop check re-throws — (await a) / (await-for ms a)
;; never return normally on a failed agent.
(define (jolt-agent-failed-throw a)
  (jolt-throw (jolt-host-throwable "java.lang.RuntimeException"
                                   "Agent is failed, needs restart"
                                   (jolt-agent-err a))))
;; The err check runs on every pass rather than once before the wait and once after
;; it, which is the same two cases the retake makes one: the agent failed before we
;; got here, or it failed while we waited (the worker halts and wakes us). Either
;; way the JVM throws on a failed agent rather than returning normally.
;; await and await-for dispatch their latch action with send on the JVM, so they
;; hold the process up as a send does.
(define (jolt-agent-await . agents)
  (jolt-agent-await-check)
  (for-each (lambda (a) (agent-op-check a agent-dispatch-method)) agents)
  (when (null? agents) (jolt-interrupt-poll-check! "agent await"))   ; no wait below asks
  (unless (or (null? agents) (not (eq? agent-send-executor 'send))) (exit-hold-pooled!))
  (for-each
    (lambda (a)
      (jolt-cv-wait-interruptibly "agent await" (jolt-agent-mu a) (jolt-agent-cv a) #f
        (lambda (_timed-out?)
          (cond
            ((not (jolt-nil? (jolt-agent-err a))) (jolt-agent-failed-throw a))
            ((or (jolt-agent-running? a) (not (jagent-q-empty? a))) jolt-cv-again)
            (else #t)))))
    agents)
  jolt-nil)
(define (jolt-agent-await-for ms . agents)
  (when (*txn*)
    (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException" "await-for in transaction")))
  (when (jolt-in-agent-action?)
    (jolt-throw (jolt-host-throwable "java.lang.Exception" "Can't await in agent action")))
  ;; before the hold: a refused call dispatched nothing, so nothing keeps the process up
  (for-each (lambda (a) (agent-op-check a agent-dispatch-method)) agents)
  (when (null? agents) (jolt-interrupt-poll-check! "agent await-for"))
  (unless (or (null? agents) (not (eq? agent-send-executor 'send))) (exit-hold-pooled!))
  (let ((deadline (ms->deadline-millis ms)) (ok #t))
    (for-each
      (lambda (a)
        (when ok
          (unless
            (jolt-cv-wait-interruptibly "agent await-for"
                                        (jolt-agent-mu a) (jolt-agent-cv a) deadline
              (lambda (timed-out?)
                (cond
                  ;; DRAINED is tested before the deadline on purpose: a drain that
                  ;; completed as the deadline hit is not a timeout. Failure during
                  ;; the wait throws here, as it did before (JVM parity).
                  ((not (or (jolt-agent-running? a) (not (jagent-q-empty? a))))
                   (if (jolt-nil? (jolt-agent-err a)) #t (jolt-agent-failed-throw a)))
                  ;; ...and a genuine timeout answers #f without throwing, even for
                  ;; an agent that failed, which is what the old arm ordering did.
                  (timed-out? #f)
                  ((not (jolt-nil? (jolt-agent-err a))) (jolt-agent-failed-throw a))
                  (else jolt-cv-again))))
            (set! ok #f))))
      agents)
    ok))

(define (jolt-agent-error a)
  (agent-op-check a "getError()")
  (jolt-agent-err a))
(define (jolt-agent-get-error-mode a)
  (agent-op-check a "getErrorMode()")
  (keyword #f (symbol->string (jolt-agent-err-mode a))))

;; Agent.setErrorMode and setErrorHandler are VOID, so set-error-mode! and
;; set-error-handler! answer nil rather than the agent — these used to hand the
;; agent back, which threads but is not what (set-error-mode! a :continue)
;; evaluates to on the JVM.
(define (jolt-agent-set-error-mode! a k)
  (agent-op-check a "setErrorMode(clojure.lang.Keyword)")
  (jolt-agent-err-mode-set! a (kw->mode k)) jolt-nil)
(define (jolt-agent-get-error-handler a)
  (agent-op-check a "getErrorHandler()")
  (jolt-agent-err-handler a))
(define (jolt-agent-set-error-handler! a f)
  (agent-op-check a "setErrorHandler(clojure.lang.IFn)")
  (jolt-agent-err-handler-set! a f) jolt-nil)

;; --- clojure.lang.Agent's own method surface --------------------------------
;; The watch/validator half an agent shares with atom/ref/var is answered in
;; records-dispatch.ss's base; these are the methods only an Agent has. They are
;; registered as a method ARM rather than written into that base because the
;; natives are here, this file loads long after it, and the Gambit host does not
;; include this file at all — an agent does not exist there to have methods.
;;
;; Two of them are not just the native under another name:
;;   restart(newState, clearActions) is positional where restart-agent takes
;;   :clear-actions. Both answer the new state.
;;   dispatch(fn, args, exec) is send-via with the arguments in another order.
;; getQueueCount reads the pending queue under the agent mutex: it is two list
;; traversals over a structure a worker mutates, so unlike getError (a field
;; read) it cannot be taken unsynchronized.
(define (jolt-agent-queue-count a)
  (jolt-with-mutex (jolt-agent-mu a) (jagent-q-count a)))
(define (jagent-restart-2 a new-state clear?)
  (jolt-agent-restart a new-state (keyword #f "clear-actions") (jolt-truthy? clear?)))
(define (jagent-dispatch-3 a f args exec)
  (jolt-agent-dispatch (agent-executor exec) a (cons '() (chez-current-ns-param)) f (rd-args->list args)))
(define (jagent-method name argc)
  (cond ((string=? name "getError")        (and (fx=? argc 0) jolt-agent-error))
        ((string=? name "getErrorMode")    (and (fx=? argc 0) jolt-agent-get-error-mode))
        ((string=? name "getErrorHandler") (and (fx=? argc 0) jolt-agent-get-error-handler))
        ((string=? name "setErrorMode")    (and (fx=? argc 1) jolt-agent-set-error-mode!))
        ((string=? name "setErrorHandler") (and (fx=? argc 1) jolt-agent-set-error-handler!))
        ((string=? name "getQueueCount")   (and (fx=? argc 0) jolt-agent-queue-count))
        ((string=? name "restart")         (and (fx=? argc 2) jagent-restart-2))
        ((string=? name "dispatch")        (and (fx=? argc 3) jagent-dispatch-3))
        (else #f)))
(register-method-arm! arm-priority-agent
  (lambda (obj method-name rest-args)
    (if (jolt-agent? obj)
        (let* ((rest (if (jolt-nil? rest-args) (quote ()) (seq->list rest-args)))
               (f (jagent-method method-name (length rest))))
          (if f (apply f obj rest) (quote pass)))
        (quote pass))))

;; --- java.util.concurrent.Future on a clojure.core future --------------------
;; A future is a reify of IDeref, IBlockingDeref, IPending and Future on the JVM,
;; and records-dispatch.ss answers the IDeref half (.deref, the no-arg .get). The
;; Future half was missing: (.get f 100 TimeUnit/MILLISECONDS), .isDone,
;; .isCancelled and .cancel all failed with "No matching method". Same tier as the
;; agent arm below it, on a disjoint type.
(define jfuture-timeout (list 'jfuture-timeout))
(define (jfuture-get-2 f amount unit)
  (let ((r (jolt-future-deref-timed f (tu->ms amount unit) jfuture-timeout)))
    (if (eq? r jfuture-timeout) (future-timeout-throw) r)))
(define (jfuture-method name argc)
  (cond ((string=? name "get")         (and (fx=? argc 2) jfuture-get-2))
        ((string=? name "isDone")      (and (fx=? argc 0) jolt-future-done?))
        ((string=? name "isCancelled") (and (fx=? argc 0) jolt-future-cancelled?))
        ((string=? name "cancel")
         (and (fx=? argc 1) (lambda (f b) (jolt-future-cancel f (jolt-truthy? b)))))
        (else #f)))
(register-method-arm! arm-priority-agent
  (lambda (obj method-name rest-args)
    (if (jolt-future? obj)
        (let* ((rest (if (jolt-nil? rest-args) (quote ()) (seq->list rest-args)))
               (f (jfuture-method method-name (length rest))))
          (if f (apply f obj rest) (quote pass)))
        (quote pass))))

;; The other four IDeref types: records-dispatch.ss answers .deref / .get and the
;; getAs* bridges for every deref-able reference, but it can only SEE the ones
;; defined before it. These four are defined here, so this is where they join —
;; and the split it asks for is the JVM's: a promise and a future are
;; IBlockingDeref, so they carry the two-argument (ms, timeout-val) deref, while
;; an agent and a delay are plain IDeref and have no such method to reflect onto.
(set-rd-extra-deref-hook!
  (lambda (x)
    (cond ((or (jolt-future? x) (jolt-promise? x)) (quote iblocking))
          ((or (jolt-agent? x) (jolt-delay? x)) (quote ideref))
          (else #f))))
;; Deprecated JVM helpers: agent-errors is a seq of the error or nil; clear-agent
;; -errors restarts with the current state (so it throws on a healthy agent, as on
;; the JVM).
(define (jolt-agent-errors a)
  (agent-op-check a "getError()")
  (let ((e (jolt-agent-err a))) (if (jolt-nil? e) jolt-nil (list e))))
(define (jolt-clear-agent-errors a) (jolt-agent-restart a (jolt-agent-state a)))

;; restart-agent: un-fail the agent with new-state. Throws if not failed; the
;; new-state must pass the validator (else the agent stays failed); :clear-actions
;; discards the held queue, otherwise the queued actions resume. Watchers are NOT
;; notified (per the JVM contract).
;; THE VALIDATOR IS USER CODE, so it does not run under the bookkeeping mutex.
;; Agent.restart is `synchronized` on the JVM and its whole body — the error check,
;; the validate, and the writes — is one critical section. A mutex cannot be that
;; section here: a validator that parks would have it released mid-way by the unwind
;; (and now raises instead, see locks.ss). So the section is the agent's own OBJECT
;; MONITOR, which is what `synchronized` is, and which tolerates a park because
;; ownership is a field rather than an OS mutex. The bookkeeping mutex stays for what
;; it is for — the field reads and writes, with no user code between an acquire and
;; its release.
;;
;; Both properties the one big mutex was providing survive. Two concurrent restarts
;; still serialize, on the monitor, so the JVM's "the second is told the agent does
;; not need a restart" still holds; and the error check still precedes the validate,
;; so which of the two errors a healthy agent with an invalid value reports is
;; unchanged. Validating before taking anything would have reversed that, and
;; re-checking under a re-taken mutex would have let two restarts through.
;;
;; Same choice and the same reason as the object monitor (jolt-3a87), the delay
;; (jolt-232k) and the transaction (jolt-pb2s): the locks in this runtime that wrap
;; code they did not write are the ones that cannot be OS mutexes.
(define (jolt-agent-restart a new-state . opts)
  (let ((clear? (and (pair? opts) (keyword-t? (car opts))
                     (string=? (keyword-t-name (car opts)) "clear-actions")
                     (pair? (cdr opts)) (eq? (cadr opts) #t))))
    (agent-op-check a "restart(Object, boolean)")
    (jolt-with-monitor a
      (lambda ()
        (jolt-with-mutex (jolt-agent-mu a)
          (when (jolt-nil? (jolt-agent-err a))
            (jolt-throw (jolt-host-throwable "java.lang.RuntimeException"
                                             "Agent does not need a restart"))))
        (jolt-validate-with (jolt-agent-validator a) new-state)
        (when (jolt-with-mutex (jolt-agent-mu a)
                (jolt-agent-state-set! a new-state)
                (jolt-agent-err-set! a jolt-nil)
                (cond (clear? (jagent-q-clear! a) #f)
                      ((and (not (jagent-q-empty? a)) (not (jolt-agent-running? a)))
                       (jolt-agent-running?-set! a #t)
                       #t)
                      (else #f)))
          (jolt-agent-run-queue! a)))))
  ;; Agent.restart answers the NEW STATE, not the agent (and clear-agent-errors,
  ;; which is restart-agent over the current state, answers that state in turn).
  new-state)

;; --- taps (tap>/add-tap/remove-tap) -----------------------------------------
;; Mirrors the JVM tap system: a bounded (1024) FIFO of queued values plus a
;; single daemon delivery thread. tap> offers without blocking (true if the value
;; was enqueued, false if the queue is full); the delivery thread blocks on take
;; and applies every registered fn to the value, catching throws so a failing tap
;; can't kill the loop. nil is queued as a private sentinel so a real nil
;; round-trips through the queue.
(define tapq-capacity 1024)
(define tapq-sentinel (list 'jolt 'tapq-nil))   ; unique; never a user value

(define-record-type jolt-tap-queue
  (fields (mutable out) (mutable in) (mutable len) cap mu cv)
  (nongenerative jolt-tap-queue-v1))

(define tapq (make-jolt-tap-queue '() '() 0 tapq-capacity (make-mutex) (make-condition)))

;; The registered taps are a set (a fn registers once). Held as a Scheme list
;; under a lock; identity comparison matches the JVM's set semantics for fns.
(define tapset-mu (make-mutex))
(define tapset (box '()))
(define (tapset-add! f)
  (jolt-with-mutex tapset-mu
    (unless (memq f (unbox tapset))
      (set-box! tapset (cons f (unbox tapset))))))
(define (tapset-remove! f)
  (jolt-with-mutex tapset-mu
    (set-box! tapset (filter (lambda (x) (not (eq? x f))) (unbox tapset)))))
(define (tapset-snapshot)
  (jolt-with-mutex tapset-mu (unbox tapset)))

(define (tapq-offer! v)
  (jolt-with-mutex (jolt-tap-queue-mu tapq)
    (if (>= (jolt-tap-queue-len tapq) tapq-capacity)
        #f
        (begin
          (jolt-tap-queue-in-set! tapq (cons v (jolt-tap-queue-in tapq)))
          (jolt-tap-queue-len-set! tapq (fx+ 1 (jolt-tap-queue-len tapq)))
          (condition-broadcast (jolt-tap-queue-cv tapq))
          #t))))

(define (tapq-take!)
  (jolt-with-mutex (jolt-tap-queue-mu tapq)
    (let loop ()
      (cond
        ((fx> (jolt-tap-queue-len tapq) 0)
         (when (null? (jolt-tap-queue-out tapq))
           (jolt-tap-queue-out-set! tapq (reverse (jolt-tap-queue-in tapq)))
           (jolt-tap-queue-in-set! tapq '()))
         (let ((v (car (jolt-tap-queue-out tapq))))
           (jolt-tap-queue-out-set! tapq (cdr (jolt-tap-queue-out tapq)))
           (jolt-tap-queue-len-set! tapq (fx- (jolt-tap-queue-len tapq) 1))
           v))
        (else (jolt-condition-wait (jolt-tap-queue-cv tapq) (jolt-tap-queue-mu tapq)) (loop))))))

;; The delivery thread starts lazily on the first add-tap/tap>, like the JVM's
;; `(delay (doto (Thread. …) (.start)))`.
(define tap-thread-started? (box #f))
(define (start-tap-thread!)
  (unless (unbox tap-thread-started?)
    (set-box! tap-thread-started? #t)
    (fork-runtime-thread #t                ; clojure.core's tap-loop thread is a daemon
     (lambda ()
       (let loop ()
         (let* ((t (tapq-take!))
                (x (if (eq? t tapq-sentinel) jolt-nil t))
                (taps (tapset-snapshot)))
           (for-each
             (lambda (tap) (jolt-call-program (lambda () (jolt-invoke tap x))))
             taps)
           (loop)))))))

(define (jolt-add-tap f)
  (start-tap-thread!)
  (tapset-add! f)
  jolt-nil)
(define (jolt-remove-tap f)
  (tapset-remove! f)
  jolt-nil)
(define (jolt-tap> x)
  (start-tap-thread!)
  (tapq-offer! (if (jolt-nil? x) tapq-sentinel x)))

;; --- delay (lazy once-forced computation) -----------------------------------
;; (delay body) -> (make-delay (^:once fn* [] body)) (overlay macro); force/deref run the
;; thunk once under a lock and cache the value (JVM delays are thread-safe). force
;; (overlay) is (if (delay? x) (deref x) x), so it works once delay?/deref do.
;;
;; jolt-delay is what an image holds, and nothing in memory is a plain one: a live-delay
;; keeps the thunk in a field it can empty, so what the body captured can be collected
;; once there is an answer (Delay.realize clears fn). state-image.ss walk-delay turns
;; the one into the other. The monitor is the delay's own and no program can reach it,
;; as Delay's lock is private: a thread in (locking d …) does not hold up another's @d.
(define-record-type jolt-delay (fields thunk (mutable realized?) (mutable value) (mutable exn))
  (nongenerative jolt-delay-v2))
(define-record-type live-delay (parent jolt-delay)
  (fields (mutable body) (mutable monitor)) (nongenerative jolt-live-delay-v1))
(define (new-live-delay body word value exn) (make-live-delay #f word value exn body #f))
(define (jolt-make-delay thunk) (new-live-delay thunk #f jolt-nil #f))
;; The first forcer makes the monitor, so a delay nobody forces pays nothing for one.
;; Two at once: the swap decides whose both take.
(define live-delay-monitor-slot 5)
(let ((d (new-live-delay 'b 'w 'v 'e)))
  (unless (and (sa-record-cas! d live-delay-monitor-slot #f 'probe)
               (eq? (live-delay-monitor d) 'probe) (eq? (live-delay-body d) 'b))
    (error 'concurrency.ss "live-delay-monitor-slot does not address the monitor field")))
(define (jolt-delay-monitor d)
  (or (live-delay-monitor d)
      (let ((m (make-lazy-monitor)))
        (when jolt-mt? (memory-order-release)) ; its slots before the pointer to it
        (if (sa-record-cas! d live-delay-monitor-slot #f m) m (live-delay-monitor d)))))
;; realized? is the one word a reader needs: #f, or the answer, (value) or #(exn), exn
;; the throwable itself. The loads of two fields can reorder on arm64, so a reader that
;; went by a flag could see it set with exn still unset and answer nil for a failed
;; delay. value and exn are still filled in for the record's layout, which an image
;; holds; #t in this word is a delay realized by a build older than this one.
(define (jolt-delay-publish! d word)
  (when jolt-mt? (memory-order-release))
  (jolt-delay-realized?-set! d word)
  (live-delay-body-set! d #f))
(define (jolt-delay-answer d w)
  (cond ((pair? w) (car w))
        ((vector? w) (jolt-delay-rethrow (vector-ref w 0)))
        ((jolt-delay-exn d) => jolt-delay-rethrow)
        (else (jolt-delay-value d))))
;; Every deref of a failed delay is a rethrow of what its body threw: with the slot
;; holding e, jolt-throw keeps the stack e was thrown with, so the report of one that
;; nothing catches names the call that failed, as the JVM's does.
(define (jolt-delay-rethrow e)
  (let ((c (jolt-thrown-cont e)))
    (when c
      (jolt-throw-cont (cons e (car c)))
      (jolt-throw-sitep (cdr c)))
    (jolt-throw e)))

;; How futures, promises, delays and agents print (printing.ss register-deref-print!):
;; pending until realized, failed with the throwable a deref would raise, else
;; ready with the value. A failed agent prints its state.
(register-deref-print! jolt-future?
  (lambda (f)
    (cond ((not (jolt-future-done? f)) (cons "pending" jolt-nil))
          ((jolt-future-cancelled? f)
           (cons "failed" (jolt-host-throwable "java.util.concurrent.CancellationException" jolt-nil)))
          ((jolt-future-ok? f) (cons "ready" (jolt-future-payload f)))
          (else (cons "failed" (task-execution-exception (jolt-future-payload f)))))))
(register-deref-print! jolt-promise?
  (lambda (p) (if (jolt-promise-delivered? p) (cons "ready" (jolt-promise-value p)) (cons "pending" jolt-nil))))
(register-deref-print! jolt-delay?
  (lambda (d)
    (let ((w (jolt-delay-realized? d)))
      (cond ((not w) (cons "pending" jolt-nil))
            ((if (vector? w) (vector-ref w 0) (and (not (pair? w)) (jolt-delay-exn d)))
             => (lambda (e) (cons "failed" e)))
            (else (cons "ready" (if (pair? w) (car w) (jolt-delay-value d))))))))
(register-deref-print! jolt-agent?
  (lambda (a) (cons (if (jolt-nil? (jolt-agent-err a)) "ready" "failed") (jolt-agent-state a))))
;; run the thunk once, like Clojure's Delay: if it throws, cache the exception
;; (the delay IS realized) and re-throw it on every deref — do NOT re-run the
;; body (so value-fns memoize and there is no cache-stampede / retried side
;; effect). Store the exception inside the lock, re-raise outside it so the lock
;; is always released.
;;
;; ONCE IS THE CONTRACT, AND A MUTEX CANNOT KEEP IT (jolt-232k).
;;
;; This was jolt-with-mutex on a per-delay mutex around the body. jolt-with-mutex is
;; a dynamic-wind, so a fiber that PARKS in the body releases the mutex while still
;; lexically inside it; the next forcer acquired the free mutex, found realized?
;; still #f, and ran the body AGAIN. Both then wrote the value slot, so @d answered
;; whichever finished last and the two forcers could come back with different values
;; from one delay. Measured on (delay (swap! runs inc) (<!! ch)): runs = 2, and the
;; forcers got 2 and 1. Delay.deref is `synchronized` on the JVM, so the second one
;; waits — the same reason jolt-3a87 made ownership a field for `locking`.
;;
;; So the unrealized path takes the delay's own monitor. Ownership is a field
;; and survives the park, so the second forcer waits; a fiber contender PARKS rather
;; than blocking the carrier the holder may need to finish; and no COUNTED lock is
;; held while the body runs, so a long delay body is preemptible instead of pinning
;; its carrier for its whole extent.
;;
;; The realized? FAST PATH is not just an optimisation for the monitor's cost, it is
;; sound on its own and was worth having anyway: the writes are ordered value-then-
;; realized? and exn-then-realized?, so realized? = #t implies the payload is
;; published, and a reader that sees it needs no lock at all. Every deref of an
;; already-forced delay used to take the mutex; now none do.
;;
;; Reentrancy is unchanged in observable terms: a delay whose body derefs itself
;; re-enters the monitor, finds realized? #f and recurses, which is what the JVM does
;; too (synchronized is reentrant and fn is still non-null).
(define (jolt-delay-force-slow d w)
  (unless w
    (jolt-call-with-monitor (jolt-delay-monitor d)
      (lambda ()
        (unless (jolt-delay-realized? d)
          ;; A try's handler (rt.ss jolt-guard-body), not guard: a delay whose
          ;; body derefs itself nests one of these per level, and guard's escape
          ;; walks every winder on the stack, so the StackOverflowError took
          ;; time quadratic in the depth to come back out.
          (let ((gr (call/1cc
                      (lambda (k)
                        (jolt-guard-body k
                          (let ((v (jolt-invoke0 (live-delay-body d))))
                            (jolt-delay-value-set! d v)
                            (jolt-delay-publish! d (list v))))))))
            (when (jolt-caught? gr)
              (let ((e (jolt-unwrap-throw (jolt-caught-val gr))))
                (jolt-delay-exn-set! d e)
                (jolt-delay-publish! d (vector e)))))))))
  (jolt-delay-answer d (jolt-delay-realized? d)))
(define (jolt-delay-force d)
  (let ((w (jolt-delay-realized? d)))
    (if (pair? w) (car w) (jolt-delay-force-slow d w))))
;; Delay.force, what clojure.core/force calls
(register-class-statics! "clojure.lang.Delay"
  (list (cons "force" (lambda (x) (if (jolt-delay? x) (jolt-delay-force x) x)))))

;; --- deref extension --------------------------------------------------------
;; Chain the fully-built jolt-deref (atoms/vars/volatiles/reduced) with futures,
;; promises, agents, and delays; accept the timed (deref ref ms val) arity for the
;; blocking ref types. This is the GENERAL body — the entry point installed into
;; jolt-deref is the case-lambda below it, which takes the atom case first.
(define %pre-conc-deref jolt-deref)
(define %conc-deref-general
  (lambda (x . opts)
    (cond
      ((jolt-future? x)
       (if (null? opts) (jolt-future-deref x)
           (jolt-future-deref-timed x (car opts) (cadr opts))))
      ((jolt-promise? x)
       (if (null? opts) (jolt-promise-deref x)
           (jolt-promise-deref-timed x (car opts) (cadr opts))))
      ;; An agent and a delay are IDeref but NOT IBlockingDeref, so the timed
      ;; arity is a failed interface cast on the JVM, not a silent 1-arity call
      ;; that drops the timeout.
      ((jolt-agent? x)
       (if (null? opts) (jolt-agent-state x) (jolt-throw (deref-cast-error x opts))))
      ((jolt-delay? x)
       (if (null? opts) (jolt-delay-force x) (jolt-throw (deref-cast-error x opts))))
      ;; java.util.concurrent.Future — a FutureTask, and what an ExecutorService's
      ;; submit hands back. Neither is IDeref on the JVM either; clojure.core/deref
      ;; falls THROUGH to deref-future for anything that is not, which is .get, and
      ;; for the timed arity .get(ms, MILLISECONDS) with a TimeoutException answered
      ;; by the timeout value rather than thrown. Without this arm @a-future-task
      ;; raised "deref: unsupported reference type", so @(.submit pool f) — and
      ;; core.async.flow's own @(flow/inject …) and @(futurize …) — did not work.
      ;; The ms goes through tu-args->ms so the timed arity normalizes its amount
      ;; exactly as the .get(timeout, unit) overload does.
      ;;
      ;; ONE jhost? test and then the tag, rather than an arm per shim: anything
      ;; that is not one of these shims falls past the whole cond, so what a
      ;; non-shim pays for them is a single record-type predicate. (An ATOM never
      ;; gets here at all — the case-lambda entry below answers it first.)
      ((and (jhost? x) (future-shim-get* x))
       => (lambda (get*)
            (if (null? opts)
                (get* x #f future-timeout-throw)
                (get* x (tu-args->ms (list (car opts))) (lambda () (cadr opts))))))
      ;; a record/reify implementing clojure.lang.IDeref: @x calls its `deref`
      ;; method with the value itself as the leading `this`. The timed arity
      ;; passes its opts through — (deref r ms val) reaches the IBlockingDeref
      ;; 3-arity method. A deref method that exists only at the other arity is
      ;; the JVM's fall-through to deref-future: a ClassCastException to
      ;; java.util.concurrent.Future.
      ((own-deref-method x (if (null? opts) 1 3))
       => (lambda (m) (apply jolt-invoke m x opts)))
      ;; and a type or reify that is a java.util.concurrent.Future answers its get, the
      ;; timeout value for a TimeoutException of the timed one
      ((and (or (jrec? x) (jreify? x)) (rd-instance-of? "java.util.concurrent.Future" x))
       (if (null? opts)
           (record-method-dispatch x "get" jolt-nil)
           (let ((r (false-on-throw '("java.util.concurrent.TimeoutException")
                      (lambda ()
                        (list (record-method-dispatch x "get"
                                (jolt-list (car opts) (host-static-ref "java.util.concurrent.TimeUnit" "MILLISECONDS"))))))))
             (if r (car r) (cadr opts)))))
      ;; Everything else (atom, ref, var, …) is IDeref at most: the timed arity
      ;; is the same failed cast. Without this it reached %pre-conc-deref, which
      ;; raised a host error whose (class e) was the opaque :object sentinel.
      ((null? opts) (%pre-conc-deref x))
      (else (jolt-throw (deref-cast-error x opts))))))

;; The ATOM and VOLATILE arms, ahead of the whole chain. Reaching an atom used
;; to mean a rest-arg list allocated on every single call, then a walk down four
;; chained lambdas (futures -> vars -> volatiles -> atoms) with a predicate at
;; each — ~60ns to read one record field, and every loop that keeps mutable
;; state in an atom pays it per iteration (bench/cst-format derefs a per-node
;; atom several times per node). A volatile is the same read one step earlier
;; in that chain, and every stateful transducer (partition-by, take, distinct)
;; derefs its box per input. A ref is a field read too, once its transaction has been
;; asked. A `case-lambda` fixed clause allocates nothing and
;; answers each with one record-type test; every other reference type and arity
;; reaches the general body above completely unchanged.
(set! jolt-deref
  (case-lambda
    ((x) (cond ((jolt-atom? x) (jolt-atom-val x))
               ((jvol? x) (jvol-v x))
               ((jolt-delay? x) (jolt-delay-force x))
               ((jolt-ref? x) (jolt-ref-deref x))
               (else (%conc-deref-general x))))
    ((x ms val) (%conc-deref-general x ms val))
    ((x . opts) (apply %conc-deref-general x opts))))

;; clojure.core/deref tries the interface the arity belongs to (IDeref, or
;; IBlockingDeref for the timed one) and falls through to deref-future for
;; anything that is not, so the cast that fails is always the Future one.
(define (deref-cast-error x opts)
  (if (jolt-nil? x)
      (jolt-host-throwable
       "java.lang.NullPointerException"
       (jolt-null-invoke "java.util.concurrent.Future.get(long, java.util.concurrent.TimeUnit)" "fut"))
      (jolt-host-throwable
       "java.lang.ClassCastException"
       (string-append "class " (guard (e (#t "?")) (jolt-class-label x))
                      " cannot be cast to class java.util.concurrent.Future"))))

;; realized? for a future/promise/delay. Wrapped over the overlay version in
;; post-prelude.ss.
(define (jolt-conc-realized? x)
  (cond ((jolt-future? x) (jolt-future-done? x))
        ((jolt-promise? x) (jolt-promise-delivered? x))
        ((jolt-delay? x) (and (jolt-delay-realized? x) #t))
        (else #f)))

;; --- bind into clojure.core -------------------------------------------------
(def-var! "clojure.core" "future-call" jolt-future-call)
(def-var! "clojure.core" "future-cancel" jolt-any-future-cancel)
(def-var! "clojure.core" "future?" jolt-any-future?)
(def-var! "clojure.core" "future-done?" jolt-native-future-done?)
(def-var! "clojure.core" "future-cancelled?" jolt-native-future-cancelled?)
(def-var! "clojure.core" "promise" jolt-promise-new)
(def-var! "clojure.core" "deliver" jolt-deliver)
;; a promise is an IFn on the JVM: (p val) delivers. Registered as a cold
;; invoke arm; callable-host? feeds the ifn? overlay (multimethods included).
(register-invoke-arm! jolt-promise?
  (lambda (p args)
    (if (and (pair? args) (null? (cdr args)))
        (jolt-deliver p (car args))
        (jolt-throw (jolt-host-throwable "clojure.lang.ArityException"
                                         "Wrong number of args passed to a promise")))))
(def-var! "jolt.host" "callable-host?"
  (lambda (x) (if (or (jolt-multifn? x) (jolt-promise? x)) #t jolt-nil)))
(def-var! "clojure.core" "agent" jolt-agent-new)
(def-var! "clojure.core" "agent?" jolt-agent?)
(def-var! "clojure.core" "send" jolt-agent-send)
(def-var! "clojure.core" "send-off" jolt-agent-send-off)
;; clojure.lang.Agent's two pools as values, so a program can put back the one it
;; replaced. jolt's own are named by a symbol inside (agent-executor); the fixed
;; pool is made only for a program that asks for the object.
(define agent-pooled-static
  (make-static-deferred (lambda ()
    (let ((n (+ 2 (jolt-available-processors))))
      (make-executor* "executor-service" n n #f #f agent-threads-daemon? #f)))))
(define agent-solo-static (make-static-deferred solo-pool-state))
;; unread, neither has been handed to anyone
(define (agent-executor e)
  (cond ((eq? e (unbox (static-deferred-cell agent-pooled-static))) 'send)
        ((eq? e (unbox (static-deferred-cell agent-solo-static))) 'send-off)
        (else e)))
(define (agent-static-set! member v)
  (register-class-statics! "clojure.lang.Agent" (list (cons member v))))
(agent-static-set! "pooledExecutor" agent-pooled-static)
(agent-static-set! "soloExecutor" agent-solo-static)
(def-var! "clojure.core" "send-via"
  (lambda (exec a f . args) (jolt-agent-dispatch (agent-executor exec) a (sender-env) f args)))
(def-var! "clojure.core" "set-agent-send-executor!"
  (lambda (e)
    (set! agent-send-executor (agent-executor e))
    (agent-static-set! "pooledExecutor" e)
    e))
(def-var! "clojure.core" "set-agent-send-off-executor!"
  (lambda (e)
    (set! agent-send-off-executor (agent-executor e))
    (agent-static-set! "soloExecutor" e)
    e))
(def-var! "clojure.core" "await" jolt-agent-await)
(def-var! "clojure.core" "await-for" jolt-agent-await-for)
(def-var! "clojure.core" "release-pending-sends" (lambda () (jolt-release-pending-sends)))
(def-var! "clojure.core" "agent-error" jolt-agent-error)
(def-var! "clojure.core" "agent-errors" jolt-agent-errors)
(def-var! "clojure.core" "clear-agent-errors" jolt-clear-agent-errors)
(def-var! "clojure.core" "error-mode" jolt-agent-get-error-mode)
(def-var! "clojure.core" "set-error-mode!" jolt-agent-set-error-mode!)
(def-var! "clojure.core" "error-handler" jolt-agent-get-error-handler)
(def-var! "clojure.core" "set-error-handler!" jolt-agent-set-error-handler!)
(def-var! "clojure.core" "restart-agent" jolt-agent-restart)
(def-var! "clojure.core" "shutdown-agents" jolt-shutdown-agents)
(def-var! "clojure.core" "tap>" jolt-tap>)
(def-var! "clojure.core" "add-tap" jolt-add-tap)
(def-var! "clojure.core" "remove-tap" jolt-remove-tap)
(def-var! "clojure.core" "make-delay" jolt-make-delay)
;; (clojure.lang.Delay. thunk) — the class (delay …) already reports, so a
;; library spelling its own delay macro as the constructor (fully-satisfies'
;; safe-locals-clearing does, to control when locals clear) builds the same
;; object core's delay does and derefs through the same force.
(register-class-ctor! "clojure.lang.Delay" (lambda (thunk) (jolt-make-delay thunk)))
(register-class-ctor! "Delay" (lambda (thunk) (jolt-make-delay thunk)))
;; (clojure.lang.LazySeq. thunk) — the cell core's lazy-seq builds, forced once
;; through the same bridge (lazy-bridge.ss: the thunk yields the body coerced to
;; cells). fully-satisfies' safe-locals-clearing spells its lazy-seq as this
;; constructor, exactly as it spells its delay above.
(define (lazyseq-ctor f)
  (jolt-make-lazy-seq (lambda () (jolt-coll->cells (jolt-invoke0 f)))))
(register-class-ctor! "clojure.lang.LazySeq" lazyseq-ctor)
(register-class-ctor! "LazySeq" lazyseq-ctor)
(def-var! "clojure.core" "delay?" jolt-delay?)
(def-var! "clojure.core" "deref" jolt-deref)

;; --- object monitors (locking) ----------------------------------------------
;; (locking obj body…) takes obj's monitor for the body — a real per-object lock
;; now that futures/agents/threads share one heap. Monitors live in an
;; identity-keyed weak table so they are reclaimed with their objects, and a
;; monitor is REENTRANT for its holder, like a JVM intrinsic lock: a nested
;; (locking x …) on the same object re-enters instead of deadlocking.
;;
;; OWNERSHIP IS A FIELD, NOT THE OS MUTEX, AND THAT IS THE WHOLE DESIGN (jolt-3a87).
;;
;; This used to be the obvious thing: one Chez mutex per object, acquired through
;; jolt-lock! for the length of the body, with the owner recorded as the thread's
;; interrupt box. Every lock in the runtime is held that way, and locks.ss explains
;; why it is sound — the scheduler refuses to preempt a fiber that holds a counted
;; lock, and such regions are SHORT (~55ns mean) and never span a park.
;;
;; A monitor is the one lock in the runtime that wraps code it did not write, so
;; neither half of that premise holds, and it failed three ways at once:
;;
;;   1. `locking` was a dynamic-wind, so a park UNWOUND it: the monitor was released
;;      mid-body and re-taken on resume, and two fibers on one carrier were inside
;;      one body at the same time. Worse, the second one's re-entry found the owner
;;      equal to its own identity, because the owner was the CARRIER THREAD and
;;      same-carrier fibers share it — so it took the reentrant arm silently.
;;   2. the bare (monitor-enter x) / (monitor-exit x) halves have no wind at all, so
;;      a park in between kept the OS mutex across the switch. jolt-locks-held then
;;      stayed up on the carrier for as long as the fiber was parked, which makes
;;      every LATER fiber on that carrier unpreemptible, and a sibling's acquire
;;      succeeded anyway because Chez mutexes are recursive per thread.
;;   3. holding the mutex for the body meant jolt-locks-held was up for the body, so
;;      a long (locking o …) could not be preempted at all and starved everything
;;      queued behind it — the unbounded starvation window fibers.ss says no setting
;;      can open.
;;
;; All three come through the same trapdoor: an OS mutex has THREAD granularity and a
;; fiber is not a thread. So the mutex below is no longer the monitor. It is a
;; BOOKKEEPING lock, held only across the enter/exit decision — which really is one
;; of the short regions locks.ss is about — and mutual exclusion is carried by the
;; owner field, which a context switch cannot disturb because it is not a wind.
;;
;; What that buys, in the order the symptoms above appear: ownership survives a park
;; and a preemption, so nothing else can be inside the body; the bare halves become
;; correct rather than merely diagnosable; and the body is preemptible again, because
;; no counted lock is held while it runs.
;;
;; A contender WAITS, and how it waits depends on what it is. A fiber parks on the
;; monitor's own waiter list and the release resumes it — never a condition-wait,
;; which would block the carrier that may be the very thing the holder needs in order
;; to reach its release. A thread waits on the condition variable. A release resumes
;; every parked fiber and signals one thread. Neither can lose a wakeup, because the
;; registration happens under the bookkeeping lock that the release also takes.
;;
;; WHERE THE FIBER'S SWITCH HAPPENS, and why it is not inside bk (jolt-dfuo). The
;; fiber registers itself and commits to 'parked under bk, and then bk is RELEASED and
;; the switch runs outside it. It used to park inside the region and lean on
;; jolt-with-mutex being a dynamic-wind to release on the way out and re-acquire on
;; the resume. That reading of locks.ss's precondition was too weak: it is not "no
;; fiber is parked while HOLDING bk", it is that no fiber on the carrier may be
;; holding bk while this one is off the CPU, because the re-acquire runs from Chez's
;; rewind, on the carrier thread, at the interrupt depth the fiber parked at, and the
;; carrier can do nothing else until it succeeds. A monitor's bk does not satisfy
;; that: several fibers on one carrier, plus any number of threads, all pass through
;; this region for the same monitor. Measured: one OS thread and eight fibers taking
;; the same monitor in a loop wedged the whole process in 1 run of 12, with bk left
;; held by a carrier whose fiber had parked in the wait and every other carrier
;; blocked in that re-acquire (the process it wedged was `make test`, jolt-8tma).
;;
;; Committing under the lock and switching outside it is what the channel waiters
;; (java/fibers-async.ss jolt-fiber-<!) and jolt.io-poller/wait-fiber already do, for
;; this reason. It also needs no interrupt disable: the window between the release and
;; the switch belongs to a fiber that is already 'parked, and
;; jolt-fiber-preempt-handler refuses to preempt a fiber that is not 'running.
;;
;; It is not open-coded here any more. Five sites needed this protocol and four of
;; them had written it out, which is four chances to write a fifth — and loader.ss's
;; load claims were that fifth (jolt-04ee). It is now jolt-lock-wait in
;; host/chez/locks.ss, where the rule it keeps is also stated: a fiber never leaves
;; the CPU while its carrier holds a counted lock, checked at both switch points, so
;; breaking it raises at the park instead of wedging the process.
;;
;; NOT the JEP 491 reimplementation locks.ss rules out. That paragraph is about the
;; runtime's own locks, of which there are many and all short. The locks that wrap
;; code they did not write are countable — the object monitor here, the STM lock
;; (refs.ss), the delay's force, and ReentrantLock below — and they all reach for the
;; mechanism in this section. Making those four fiber-aware is not making all of them
;; so, which is the line that keeps the rest of the runtime on jolt-with-mutex.
(define monitor-table (make-weak-eq-hashtable))
;; Immediates (fixnums, chars, booleans) are never collected by a weak-eq-hashtable,
;; so locking on boxed numbers would retain a monitor entry forever (TA-32). Keep
;; immediate keys in a refcounted table and evict entries as soon as the last
;; contender/holder leaves.
(define imm-monitor-table (make-eq-hashtable))
(define monitor-table-lock (make-mutex))
(define (imm-monitor-key? obj) (or (fixnum? obj) (char? obj) (boolean? obj)))
(define (imm-monitor-acquire-ref! obj)
  (jolt-with-mutex monitor-table-lock
    (let ((e (hashtable-ref imm-monitor-table obj #f)))
      (if e
          (begin (set-cdr! e (fx+ (cdr e) 1)) (car e))
          (let ((m (make-monitor)))
            (hashtable-set! imm-monitor-table obj (cons m 1))
            m)))))
(define (imm-monitor-release-ref! obj)
  (jolt-with-mutex monitor-table-lock
    (let ((e (hashtable-ref imm-monitor-table obj #f)))
      (when e
        (let ((n (fx- (cdr e) 1)))
          (if (fx<=? n 0)
              (hashtable-delete! imm-monitor-table obj)
              (set-cdr! e n)))))))
(define (imm-monitor-peek obj)
  (jolt-with-mutex monitor-table-lock
    (let ((e (hashtable-ref imm-monitor-table obj #f)))
      (and e (car e)))))
;; #(bk owner count cv fibers box wcv waiters)
;;   bk     the bookkeeping mutex — held across a decision, never across a body
;;   owner  the OWNER WORD: the FIBER when a fiber holds it, else the thread's
;;          interrupt box (current-interrupt-box), or #f when free, or #t while a
;;          monitor-quick (locks.ss) has it — or what it was wrapped in a
;;          monitor-contended record once some contender is waiting for it. The
;;          uncontended enter and exit are one compare-and-swap on this word and
;;          never take bk; see "the owner word" below
;;   count  reentrancy depth for the owner
;;   cv     thread waiters; condition-wait releases bk atomically with blocking
;;   fibers parked fiber waiters, resumed by the release
;;   box    for an owner that is a fiber, the interrupt box of the OS thread it took
;;          it on — the THREAD identity (current-os-thread-box, not the fiber's own
;;          box), which is what monitor-owner? needs then
;;   wcv    the WAIT SET's condition — Object.wait/notify, not monitor entry
;;   waiters the wait set itself, FIFO. The last two are the condition-variable
;;          half and are documented at monitor-object-wait! below; every monitor
;;          carries them, but a monitor nobody waits on never touches them.
(define monitor-i-bk 0)
(define monitor-i-owner (monitor-word-slot))   ; locks.ss, whose monitor-quick takes it too
(define monitor-i-count (monitor-count-slot))
(define monitor-i-cv 3)
(define monitor-i-fibers 4)
(define monitor-i-box 5)
(define monitor-i-wcv 6)
(define monitor-i-waiters 7)
;; A fresh monitor. Named rather than inlined at the one use site, because
;; object-monitor is no longer the only thing that needs one:
;; java.util.concurrent.locks.ReentrantLock is a lock in its own right — (locking
;; lk …) and (.lock lk) are DIFFERENT locks on the JVM and stay different here,
;; so it gets its own record rather than the object's — but the hard part it needs
;; is exactly this (jolt-ga8o). One implementation, two locks.
;; Both conditions are jolt-cvs, like every condition a value carries: a monitor
;; travels in an image inside a ReentrantLock, and an image written before format
;; 11 restores every condition as a jolt-cv. A raw entry condition here came back
;; from such an image as a jolt-cv and the first contended exit's broadcast raised.
;; Its fibers are in the fibers slot, not on the cv, so a wake of it only reaches
;; the blocked threads -- and skips the signal when there are none.
(define (make-monitor)
  (vector (make-mutex) #f 0 (jolt-make-cv) '() #f (jolt-make-cv) '()))
;; One whose bk, cv and wcv are made when a slow path first asks (monitor-bk).
(define (make-lazy-monitor) (vector #f #f 0 #f '() #f #f '()))
;; A stream's, with a slot more (monitor-pass!).
(define (make-stream-monitor) (vector #f #f 0 #f '() #f #f '() #f))

;; --- the owner word -------------------------------------------------------------
;; A thin lock. An uncontended enter is CAS #f -> me and an uncontended exit is
;; CAS me -> #f, with no bk and no wake. What makes the exit safe without bk is
;; that "somebody is waiting" lives in the SAME word: a contender, under bk and
;; before it waits, swaps owner X for (monitor-contended X), so the owner's
;; me -> #f CAS fails and it takes the slow exit, which frees the word and signals
;; one waiting thread under bk. A waiter cannot be missed, because it marks the word
;; before it waits and the slow exit needs the bk the waiter holds until its wait
;; releases it; no store-load fence is needed, because both sides agree through
;; one CAS'd location.
;;
;; monitor-quick (locks.ss) takes the word for #t, which is no context: what runs under it
;; cannot ask who the owner is, nor enter again. It waits for nobody: a word that is taken
;; sends its caller to the ordinary enter.
;;
;; Model-checked in tools/monitor-model.pl (`make monitormodel`; every interleaving
;; of three contexts, no spurious wakeups so a lost one cannot be rescued by a
;; retry): mutual exclusion, no deadlock, every waiter can leave its wait and is
;; always covered by the contended mark or a pending signal, and with two
;; contexts each can always re-enter. The mutant whose fast exit frees a contended
;; word leaves a waiter uncovered, and the run fails if the model stops seeing it.
;; Change the protocol here, change the model there.
;;
;; vector-cas! is a WEAK compare-and-swap on arm64 (measured: 34 spurious failures
;; in 10^8 uncontended attempts). A spurious failure only moves an enter or an exit
;; onto its slow path, which handles every word it can find; the model allows the
;; slow release from an uncontended word for that reason.
;;
;; count and box belong to the owner: only the context holding the word writes
;; them, so the reentrant enter and exit touch them without bk too.
(define-record-type monitor-contended (fields id) (nongenerative jolt-monitor-contended-v1))
(define (monitor-word-id w) (if (monitor-contended? w) (monitor-contended-id w) w))
(define (monitor-owner-id m) (monitor-word-id (vector-ref m monitor-i-owner)))
;; Take a free word: CAS #f -> WORD, then the owner's own fields. WORD is the context that
;; takes it, or that context in a monitor-contended (monitor-claim-slow!). Its thread is
;; noted for a fiber alone: any other context is its thread's box. Syntax, as the
;; uncontended enter is little more than this.
(define-syntax monitor-claim!
  (syntax-rules ()
    ((_ m word)
     (and (sa-uvector-cas! m (monitor-word-slot) #f word)
          (begin
            (memory-order-acquire)
            (unless (eq? (virtual-register 0) 0) (vector-set! m monitor-i-box (current-os-thread-box)))
            (sa-uvector-set! m (monitor-count-slot) 1)
            #t)))))
;; THE RELEASE SIGNALS ONE THREAD (jolt#1654), so the duty to wake the next one
;; travels with the monitor: a slow claim made while other contenders wait takes the
;; word already marked contended (monitor-claim-slow!), and that owner's exit then
;; signals the next. A signalled thread stays counted until it holds bk, so a claim
;; made ahead of it marks the word too. Fibers are all resumed and each retakes the
;; decision from the top.
;;
;; Call with bk held.
(define (monitor-entry-waiters? m)
  (or (fx>? (jolt-cv-threads (vector-ref m monitor-i-cv)) 0)
      (pair? (vector-ref m monitor-i-fibers))))
(define (monitor-claim-slow! m me)
  (let ((word (if (monitor-entry-waiters? m) (make-monitor-contended me) me)))
    (monitor-claim! m word)))
;; Signal one entry thread once the word is free (bk held). The caller resumes the
;; fibers outside bk.
(define (monitor-wake-entry! m)
  (jolt-cv-signal-one! (vector-ref m monitor-i-cv)))

;; Free the word outright (bk held): the slow exit and Object.wait's release.
(define (monitor-release-word! m)
  (vector-set! m monitor-i-box #f)
  (memory-order-release)
  (vector-set! m monitor-i-owner #f))

(define (object-monitor obj)
  (cond
    ;; nil is one immediate, so every (locking nil ...) would share a monitor
    ((jolt-nil? obj)
     (throw-jvm 'NullPointerException "Cannot enter synchronized block because the value is null"))
    (else
     (jolt-with-mutex monitor-table-lock
       (or (hashtable-ref monitor-table obj #f)
           (let ((m (make-monitor)))
             (hashtable-set! monitor-table obj m) m))))))

;; A delay normally takes its monitor exactly once, with no contention. Its
;; owner word, recursive count and release path work as usual, but no OS
;; synchronization objects are needed until a slow path asks for bk. All
;; users of either condition take bk first, including Object.wait/notify.
;; Publish bk last so a racing forcer sees both conditions with it.
(define (monitor-bk m)
  (let ((bk (vector-ref m monitor-i-bk)))
    (if bk
        (begin (memory-order-acquire) bk)
        (jolt-with-mutex monitor-table-lock
          (or (vector-ref m monitor-i-bk)
              (let ((bk (make-mutex)))
                (vector-set! m monitor-i-cv (jolt-make-cv))
                (vector-set! m monitor-i-wcv (jolt-make-cv))
                (memory-order-release)
                (vector-set! m monitor-i-bk bk)
                bk))))))

;; Who is asking. The FIBER when there is one, and this is the field that decides
;; reentrancy, so it is also what stopped a sibling fiber walking into a held
;; section: two fibers on one carrier share a thread and therefore shared the old
;; answer. A fiber is only ever compared and used as a list element here, so nothing
;; depends on the record's shape.
;;
;; Open-coded for the enter and the exit: virtual register 0 is the running fiber, or 0,
;; and 9 this thread's interrupt box, once it has one (java/host-static-methods.ss).
(define-syntax monitor-self/i
  (syntax-rules ()
    ((_) (let ((f (virtual-register 0)))
           (if (eq? f 0)
               (let ((b (virtual-register 9))) (if (box? b) b (current-os-thread-box)))
               f)))))
(define (monitor-self) (monitor-self/i))

;; Does `me` own m? Normally one eq?, and the second arm is not a loosening of it but
;; the completion of it.
;;
;; A fiber's own winders run DURING its escape, and jolt-fiber-done! / jolt-fiber-dead!
;; clear the current-fiber vreg before escaping. So a wind that belongs to the fiber —
;; jolt-with-monitor's release, or a jolt `finally` calling the bare (monitor-exit x) —
;; arrives here off-fiber even though it is the owner. java/sm.ss makes that reachable
;; on purpose: it handles a throwing body with with-exception-handler rather than
;; guard, precisely so the handler runs at the raise point, which puts dead! before the
;; winders instead of after them. Refusing there left the monitor held for the life of
;; the process and raised IllegalMonitorState out of an after-thunk, mid-escape, on top
;; of an already-dying fiber.
;;
;; Narrow on purpose: the owner is a fiber, that fiber is TERMINAL, we are on the
;; thread it ran on, and no fiber is mounted. A terminal fiber will never release the
;; monitor itself, so the only alternative to accepting this is leaking it. A different
;; fiber on the same carrier does not match (it has a current fiber), and neither does
;; another thread (its interrupt box differs).
(define (monitor-owner? m me)
  (let ((owner (monitor-owner-id m)))
    (or (eq? owner me)
        (and (jolt-fiber? owner)
             (not (jolt-current-fiber))
             (eq? (vector-ref m monitor-i-box) (current-os-thread-box))
             (memq (jolt-fiber-state owner) '(done dead))
             #t))))

;; Call with bk HELD. Two different answers, because the two contenders wait in
;; different places:
;;
;;   a THREAD waits here, on the condition variable, which releases bk atomically
;;   with blocking and holds it again on return. Answers #f: bk is held, and the
;;   caller re-checks under it — a wakeup means "something changed", never "the
;;   monitor is yours".
;;
;;   a FIBER must not touch the condition variable (condition-wait would block the
;;   carrier, and the holder may be a fiber on that same carrier). It registers on the
;;   monitor's waiter list and COMMITS to 'parked, both under bk so monitor-exit!
;;   cannot run between them and no wakeup can be lost. It answers jolt-lock-parked,
;;   which is jolt-lock-wait's instruction to release bk and switch it out THERE: the
;;   park must not happen inside this region, or the resume's re-acquire deadlocks the
;;   carrier (see the header, jolt-dfuo).
(define (monitor-wait! m)
  (let ((f (jolt-current-fiber)))
    (if f
        (begin
          (vector-set! m monitor-i-fibers (cons f (vector-ref m monitor-i-fibers)))
          (jolt-fiber-wstate-set! f (thread-enter-state))
          (jolt-fiber-state-set! f 'parked)
          jolt-lock-parked)
        (begin
          ;; BLOCKED, as the JVM reports a thread entering a monitor; a
          ;; ReentrantLock's acquire says WAITING instead (thread-enter-state)
          ;; An escape out of this wait must not eat the only wake: the wait holds
          ;; bk as a counted lock, and escapes hold off until the count is zero,
          ;; when this waiter owns the monitor or waits again (monitor-escape-test.ss 3b).
          (call-with-thread-state (thread-enter-state)
            (lambda ()
              (jolt-condition-wait (vector-ref m monitor-i-cv) (monitor-bk m))))
          #f))))
;; What a thread waiting in monitor-wait! is: BLOCKED for a monitor (locking), and
;; WAITING for a ReentrantLock, which parks on the JVM rather than blocking.
(define thread-enter-state (sa-make-fresh-parameter 'BLOCKED))

;; The decision is made under bk; a fiber's SWITCH is made outside it, and then the
;; whole decision is retaken, because a resume says only that something changed. All
;; three of those are jolt-lock-wait (host/chez/locks.ss), which is this protocol
;; named once rather than open-coded at each of the sites that needs it.
;;
;; THE MASKED ENTER. It returns with this thread's counted-lock depth one higher
;; (jolt-locks-enter!, host/chez/locks.ss), and the caller drops it once whatever
;; releases the monitor on an escape is in place. run-interruptible leaves its body
;; by jumping out of a timer interrupt, and a fiber interrupt is raised where a
;; preemption resumed, so any event check could be the last thing this thread does
;; in here: one between the claim and the caller's wind left the monitor held for
;; the life of the process, and one inside the claim left it held at depth 0. Both
;; of those handlers hold off while the depth is above zero, so from before the
;; claim until the wind is installed no escape can land
;; (test/chez/monitor-escape-test.ss). The count rather than disable-interrupts
;; because it is what those two handlers already test, and a virtual-register
;; increment where disable/enable-interrupts cost every `locking` a fifth of its time.
;; Never across a wait: the slow path drops it before it blocks or parks, and takes
;; it again only to commit.
(define (monitor-enter-masked! m)
  (jolt-locks-enter!)
  (let* ((me (monitor-self/i)) (w (sa-uvector-ref m (monitor-word-slot))))
    (cond
      ((and (not w) (monitor-claim! m me)) (void))
      ;; reentrant: the word is mine (a contender may have wrapped it), and the
      ;; count is the owner's alone
      ((eq? (monitor-word-id w) me)
       (vector-set! m monitor-i-count (fx+ 1 (vector-ref m monitor-i-count))))
      (else (jolt-locks-exit!) (monitor-enter-slow! m me)))))
(define (monitor-enter! m)
  (monitor-enter-masked! m)
  (jolt-locks-exit!))
(define (monitor-enter-slow! m me)
  (jolt-lock-wait (monitor-bk m)
    (lambda ()
      (let loop ()
        (let ((w (vector-ref m monitor-i-owner)))
          (cond
            ((not w)
             (jolt-locks-enter!)
             (if (monitor-claim-slow! m me) #f (begin (jolt-locks-exit!) (loop))))
            ((eq? (monitor-word-id w) me)
             (jolt-locks-enter!)
             (vector-set! m monitor-i-count (fx+ 1 (vector-ref m monitor-i-count)))
             #f)
            ;; held by someone else: mark the word contended BEFORE waiting, so the
            ;; holder's fast exit fails and it wakes us. A failed mark means the
            ;; word moved; decide again. A thread's wait ends under this same bk,
            ;; so it loops HERE; a fiber answers jolt-lock-parked and jolt-lock-wait
            ;; retakes this decision from the top once something has resumed it.
            ((monitor-contended? w) (or (monitor-wait! m) (loop)))
            ((vector-cas! m monitor-i-owner w (make-monitor-contended w))
             (or (monitor-wait! m) (loop)))
            (else (loop)))))))
  (void))

;; The same decision without the wait: #t if this context now holds the monitor,
;; #f if something else does. ReentrantLock.tryLock is the caller, and the reason
;; it is a variant of monitor-enter! rather than a peek followed by an enter is
;; that a peek-then-enter is two steps — the monitor could be taken in between
;; and the "try" would block.
;;
;; Note what it does NOT do: take a Chez mutex. That is the whole difference from
;; the ReentrantLock this replaces, whose failed try had to give a counted lock
;; back and whose successful one held one for the length of the caller's critical
;; section. Here bk is dropped before the caller runs a line of its body, so
;; jolt-locks-held is zero inside the section and the section is preemptible.
(define (monitor-try-enter! m)
  ;; vector-cas! is weak on arm64 (see "the owner word"): a claim of a word
  ;; that still reads free can fail spuriously, and there is no slow path here
  ;; to absorb it, so a free lock answered #f now and then. Re-read and retry;
  ;; only a word someone else holds is a refusal.
  (let ((me (monitor-self)))
    (let retry ()
      (let ((w (vector-ref m monitor-i-owner)))
        (cond
          ((not w) (or (monitor-claim! m me) (retry)))
          ((eq? (monitor-word-id w) me)
           (vector-set! m monitor-i-count (fx+ 1 (vector-ref m monitor-i-count)))
           #t)
          (else #f))))))

;; The three questions ReentrantLock exposes. All strict eq? against monitor-self,
;; NOT monitor-owner?: that predicate's second arm exists so a TERMINAL fiber's own
;; unwind can release what it was holding, and answering a query #t on that basis
;; would tell a live thread it holds a lock a dead fiber took. Release is lenient
;; because the alternative is leaking the monitor; a query has no such excuse.
(define (monitor-held-by-self? m)
  (jolt-with-mutex (monitor-bk m)
    (eq? (monitor-owner-id m) (monitor-self))))
;; Thread.holdsLock(obj): whether the invoking thread/fiber holds OBJ's object
;; monitor. A nil object is the JVM's NullPointerException; an object that has
;; never been locked has no monitor entry and answers false without creating one.
(define (jolt-holds-lock obj)
  (when (jolt-nil? obj) (throw-jvm 'NullPointerException jolt-nil))
  (let ((m (if (imm-monitor-key? obj)
               (imm-monitor-peek obj)
               (jolt-with-mutex monitor-table-lock
                 (hashtable-ref monitor-table obj #f)))))
    (and m (monitor-held-by-self? m) #t)))
;; getHoldCount is "holds by the CURRENT thread" on the JVM — 0 for anyone else,
;; not the raw depth.
(define (monitor-self-count m)
  (jolt-with-mutex (monitor-bk m)
    (if (eq? (monitor-owner-id m) (monitor-self))
        (vector-ref m monitor-i-count)
        0)))
(define (monitor-locked? m)
  (jolt-with-mutex (monitor-bk m)
    (and (vector-ref m monitor-i-owner) #t)))

;; One round of a POLLED wait — the bounded and interruptible acquires, which
;; cannot use monitor-wait! because that has no deadline and no interrupt check.
;;
;; On a fiber this yields, and that is the load-bearing part rather than a
;; politeness: the holder may be a sibling fiber on this very carrier, and
;; sleeping the carrier is then the one thing that guarantees the wait cannot
;; succeed — the holder never gets the CPU it needs to reach its release, so the
;; call runs to its deadline every time however long the deadline is. That is what
;; a (sleep) poll did here.
;;
;; It naps only when the yield came back to an empty run queue, so the nap costs no
;; queued fiber its turn and the poll does not spin a core for the length of the
;; timeout. The queue read is unlocked on purpose: it is a hint, and being wrong
;; either way costs one 1ms nap or one extra yield.
(define lock-poll-nap (make-time 'time-duration 1000000 0))   ; 1ms
;; With a DEADLINE the nap is cut to what is left of it, so a bounded acquire gives
;; up at its deadline and not up to a nap past it.
(define monitor-poll-round!
  (case-lambda
    (() (monitor-poll-round* lock-poll-nap))
    ((deadline)
     (let ((left (mono-duration-until deadline)))
       (monitor-poll-round* (if (time<? left lock-poll-nap) left lock-poll-nap))))))
(define (monitor-poll-round* nap)
  (let ((f (jolt-current-fiber)))
    (cond
      ((not f) (sleep nap))
      (else
       (sa-fiber-yield)
       (unless (jolt-carrier-head (jolt-fiber-carrier f))
         (sleep nap))))))

;; The waiters are taken and cleared under bk so no resume is delivered twice, and
;; they are woken OUTSIDE it: sa-fiber-resume takes the carrier's run-queue mutex,
;; and keeping the two apart means this path closes no cycle at all rather than
;; relying on that mutex being last in the order. Threads get one signal (see "THE
;; RELEASE SIGNALS ONE THREAD").
;;
;; MASKED? is the release a masked enter pairs with: the caller raised the
;; counted-lock depth before it, and this drops it once the monitor is released —
;; and before the IllegalMonitorState throw, which must not leave it raised.
(define (monitor-exit! m) (monitor-exit* m #f))
(define (monitor-exit* m masked?)
  (let* ((me (monitor-self/i))
         (w (sa-uvector-ref m (monitor-word-slot)))
         (n (sa-uvector-ref m (monitor-count-slot))))
    (cond
      ;; reentrant exit by the owner: its own count, no word change
      ((and (fx>? n 1) (eq? (monitor-word-id w) me))
       (vector-set! m monitor-i-count (fx- n 1)))
      ;; uncontended release: me -> #f. Fails only if a contender marked the word
      ;; since, and then the slow exit wakes it.
      ((and (eq? w me) (begin (memory-order-release) (sa-uvector-cas! m (monitor-word-slot) me #f)))
       (void))
      (else (monitor-exit-slow! m me masked?)))
    (when masked? (jolt-locks-exit!))))
(define (monitor-exit-slow! m me masked?)
  (let ((wake
         (jolt-with-mutex (monitor-bk m)
           (unless (monitor-owner? m me)
             (when masked? (jolt-locks-exit!))
             (jolt-throw (jolt-host-throwable "java.lang.IllegalMonitorStateException"
                                              "not lock owner")))
           (vector-set! m monitor-i-count (fx- (vector-ref m monitor-i-count) 1))
           (if (fx=? 0 (vector-ref m monitor-i-count))
               (let ((fs (vector-ref m monitor-i-fibers)))
                 (monitor-release-word! m)
                 (vector-set! m monitor-i-fibers '())
                 (monitor-wake-entry! m)
                 fs)
               '()))))
    (for-each sa-fiber-resume wake)))
;; The end of a monitor-quick (locks.ss) whose compare-and-swap failed: a contender has
;; marked the word, or it failed for nothing.
(define (monitor-quick-exit! m)
  (vector-set! m monitor-i-count 1)
  (monitor-exit-slow! m #t #f)
  (jolt-locks-exit!))

;; Whether a context has m. A monitor-quick is none, and is over in a moment.
(define (monitor-kept? m) (monitor-word-kept? (vector-ref m monitor-i-owner)))
(define (monitor-word-kept? w)
  (let ((id (monitor-word-id w))) (and id (not (eq? id #t)))))
;; The same of a stream's monitor, for a close that will not wait for that context
;; (stream-lock.ss stream-soon). After a #t no monitor-quick does any work under m: what
;; runs in one cannot bear that the port goes away meanwhile. The owner's word is marked
;; first, as a waiter marks it, so that the owner cannot leave, and a quick section come
;; in, before the slot says so.
(define (monitor-pass! m)
  (jolt-with-mutex (monitor-bk m)
    (let loop ()
      (let ((w (vector-ref m monitor-i-owner)))
        (and (monitor-word-kept? w)
             (if (or (monitor-contended? w)
                     (vector-cas! m monitor-i-owner w (make-monitor-contended w)))
                 (begin (vector-set! m (monitor-passed-slot) #t) #t)
                 (loop)))))))

;; THUNK under the monitor. A raise and run-interruptible's escape release it through a
;; winder, which is pushed and popped by hand, as a jolt `finally`'s is (rt.ss
;; jolt-wind-inline): dynamic-wind takes its body as a closure, and with the flag that one
;; would need here it cost as much as the enter and the exit together.
;;
;; A park is not an exit: the monitor is meant to still be held when the fiber comes back,
;; which is the entire point of the owner field. So the winder carries the mark of a
;; `finally` (values.ss jolt-finally-in), and a park takes it off the chain before it
;; escapes (fibers.ss jolt-park-drop-finallys!); the resume has the whole chain again. The
;; enter is not the winder's, as a resume would run it once more.
;;
;; WHAT THE WINDER RESTS ON, and where it is checked. A CHEAP park (java/sm.ss) never
;; rewinds: it escapes and comes back through the fiber thunk with the winder gone — so
;; the release would never run and the monitor would be held for the life of the process,
;; with every later contender waiting and no error anywhere. The reason that cannot happen
;; is that `locking` hands its body over as a THUNK and `fn*` is opaque to the CPS pass, so
;; a park in there falls back to a capture, which rewinds properly.
;;
;; It is the same thing parameterize and binding rely on and sm.ss's invariant names all
;; three — but this one is invisible to the check sm.ss cites. run-gosm.ss section 1c
;; scans the EMITTED Scheme for a rewritten park site inside a dynamic-wind, and the winder
;; here is a host procedure's, which the emission merely calls, so nothing textual can see
;; it. Section 1d is the one that covers this shape: a park inside `locking` is not
;; rewritten, with controls for the parks either side of the monitor that must stay
;; cheap, and section 2 checks that the monitor is actually released afterwards by having
;; a second go block take it.
;;
;; NEITHER END MAY BE ESCAPED. run-interruptible leaves by jumping out of a timer
;; interrupt, so any event check can be the escape point (see monitor-enter-masked!). The
;; enter leaves the counted-lock depth raised until the winder is in place, and a normal
;; return raises it again before the winder comes off and until the monitor is released.
;; The winder is left the raises and escapes, which are already under way when it runs.
;;
;; A body that let go of the monitor itself (a bare monitor-exit) gets the exit's
;; IllegalMonitorStateException, as a synchronized block's own monitorexit does on
;; the JVM; monitor-exit* drops the mask before it throws.
(define-syntax monitor-run-masked      ; after a masked enter of m
  (syntax-rules ()
    ((_ m thunk)
     (begin
       (sa-winders-set! (cons (sa-make-winder jolt-finally-in (lambda () (monitor-exit! m))) (sa-winders)))
       (jolt-locks-exit!)
       (let ((r (thunk)))
         (jolt-locks-enter!)
         (sa-winders-set! (cdr (sa-winders)))
         (monitor-exit* m #t)
         r)))))
(define (jolt-call-with-monitor m thunk)
  (monitor-enter-masked! m)
  (monitor-run-masked m thunk))
;; THUNK holding m, or (late), without waiting, when something else holds it.
(define (jolt-try-with-monitor m thunk late)
  (jolt-locks-enter!)
  (if (monitor-try-enter! m)
      (monitor-run-masked m thunk)
      (begin (jolt-locks-exit!) (late))))
;; A caller that holds an object's monitor already (a StringBuffer resolves its
;; own once, at construction) enters it through jolt-call-with-monitor directly;
;; the table lookup is the same monitor either way.
(define (jolt-with-imm-monitor obj thunk)
  (jolt-locks-enter!)
  (let ((m (imm-monitor-acquire-ref! obj)))
    (sa-winders-set! (cons (sa-make-winder jolt-finally-in
                             (lambda ()
                               (jolt-locks-enter!)
                               (imm-monitor-release-ref! obj)
                               (jolt-locks-exit!)))
                           (sa-winders)))
    (jolt-locks-exit!)
    (monitor-enter-masked! m)
    (sa-winders-set! (cons (sa-make-winder jolt-finally-in
                             (lambda ()
                               (jolt-locks-enter!)
                               (guard (e (#t (jolt-locks-exit!) (raise e)))
                                 (monitor-exit! m))
                               (imm-monitor-release-ref! obj)
                               (jolt-locks-exit!)))
                           (cdr (sa-winders))))
    (jolt-locks-exit!)
    (let ((r (thunk)))
      (jolt-locks-enter!)
      (sa-winders-set! (cdr (sa-winders)))
      (guard (e (#t (jolt-locks-exit!) (raise e)))
        (monitor-exit! m))
      (imm-monitor-release-ref! obj)
      (jolt-locks-exit!)
      r)))
(define (jolt-with-monitor obj thunk)
  (cond ((jolt-nil? obj)
         (throw-jvm 'NullPointerException "Cannot enter synchronized block because the value is null"))
        ((imm-monitor-key? obj) (jolt-with-imm-monitor obj thunk))
        (else (jolt-call-with-monitor (object-monitor obj) thunk))))
(def-var! "jolt.host" "with-monitor" jolt-with-monitor)

;; The bare halves of the same monitor, for the (monitor-enter x) /
;; (monitor-exit x) special forms. Code that expands its own locking macro
;; instead of calling clojure.core/locking emits these directly — dynaload does,
;; and it sits under malli — so they take and release the very same per-object
;; monitor `locking` uses, and the two compose. Holding one across a park is now
;; simply correct: there is no wind to unwind and ownership is a field, so the
;; monitor is still held when the fiber comes back and a sibling waits for it.
;; Both yield nil: the JVM emits a NIL after the monitor op rather than the object.
(define (jolt-monitor-enter obj)
  (cond ((jolt-nil? obj)
         (throw-jvm 'NullPointerException "Cannot enter synchronized block because the value is null"))
        ((imm-monitor-key? obj)
         (jolt-locks-enter!)
         (let ((m (imm-monitor-acquire-ref! obj)))
           (sa-winders-set! (cons (sa-make-winder jolt-finally-in
                                    (lambda ()
                                      (jolt-locks-enter!)
                                      (imm-monitor-release-ref! obj)
                                      (jolt-locks-exit!)))
                                  (sa-winders)))
           (jolt-locks-exit!)
           (monitor-enter-masked! m)
           (sa-winders-set! (cdr (sa-winders)))
           (jolt-locks-exit!)))
        (else (monitor-enter! (object-monitor obj))))
  jolt-nil)
(define (jolt-monitor-exit obj)
  (when (jolt-nil? obj)
    (throw-jvm 'NullPointerException "Cannot exit synchronized block because the value is null"))
  (if (imm-monitor-key? obj)
      (let ((m (imm-monitor-peek obj)))
        (unless m
          (jolt-throw (jolt-host-throwable "java.lang.IllegalMonitorStateException" "not lock owner")))
        (jolt-locks-enter!)
        (guard (e (#t (jolt-locks-exit!) (raise e)))
          (monitor-exit! m))
        (imm-monitor-release-ref! obj)
        (jolt-locks-exit!))
      (monitor-exit! (object-monitor obj)))
  jolt-nil)
(def-var! "jolt.host" "monitor-enter" jolt-monitor-enter)
(def-var! "jolt.host" "monitor-exit" jolt-monitor-exit)

;; --- Object.wait / .notify / .notifyAll -------------------------------------
;; The condition-variable half of the object monitor. `locking` is the exclusion
;; half and was already here; this is the part that lets a holder GIVE THE MONITOR
;; BACK while it waits for someone else to change the state it guards, which is the
;; portable primitive every hand-rolled condition variable on the JVM is built from
;; (jolt#1011).
;;
;; THE WAIT SET IS NOT THE ENTRY SET, and that is the whole shape of this code. A
;; monitor already had one queue — the contenders blocked in monitor-enter!, on the
;; cv and the fibers list — and a waiter is not one of them: it is not trying to
;; take the monitor, it is waiting to be told. So there is a second queue (waiters,
;; woken through wcv) and a notify moves an entry from it to the entry set; mixing
;; the two would make every monitor release wake every waiter and every notify wake
;; every contender.
;;
;; WHAT MAKES IT ATOMIC. "Releases the monitor and enters the wait set" has to be
;; one step or a notify lands in the gap and is lost. Both structures are guarded by
;; bk, so one critical section covers both — and the notification is a FIELD on the
;; waiter's own entry, not the wake itself, so a wake that arrives early (or a
;; spurious one, which is allowed and which jolt-cv-wake! delivers freely) is
;; re-checked against it rather than believed.
;;
;; THE RELEASE IS FULL, the re-acquire restores the DEPTH. wait releases a reentrant
;; monitor completely however deep it was held — the JVM's rule, and the reason a
;; (locking o (locking o (.wait o))) does not deadlock its own notifier — so the
;; saved count is what makes the return indistinguishable from never having waited.
;;
;; The wait itself is jolt-cv-wait-interruptibly over bk and wcv, so it inherits
;; everything that carrier already settles: a thread blocks, a FIBER parks and gives
;; its carrier up, the decision is retaken on every wake (which is what makes a
;; spurious wake harmless), and .interrupt throws InterruptedException and clears
;; the flag. The one thing the carrier cannot know about is the monitor, so the
;; re-acquire is done here on BOTH exits — the guard below is not cleanup, it is the
;; JVM's rule that an interrupted wait reacquires before it throws.

;; Enter the wait set and release the monitor outright; answers the hold count to
;; restore, masked (the counted-lock depth one higher) so the caller can record it
;; before an escape could land — see monitor-object-wait!. The fiber contenders are resumed OUTSIDE bk for monitor-exit!'s reason
;; — sa-fiber-resume takes a carrier's run-queue mutex, and keeping the two apart
;; means this path closes no cycle at all.
;;
;; Appended rather than consed: the wait set is FIFO, so a notify wakes the waiter
;; that has been waiting longest. The JVM picks arbitrarily and HotSpot is FIFO by
;; default; arbitrary permits fair, and a wait set is short enough that the append
;; is not worth a second data structure.
(define (monitor-wait-enter! m me w)
  (let ((r (jolt-with-mutex (monitor-bk m)
             (unless (monitor-owner? m me)
               (jolt-throw (jolt-host-throwable "java.lang.IllegalMonitorStateException"
                                                "current thread is not owner")))
             ;; masked until the caller has recorded the count it must restore
             (jolt-locks-enter!)
             (let ((saved (vector-ref m monitor-i-count))
                   (fs (vector-ref m monitor-i-fibers)))
               (vector-set! m monitor-i-waiters
                            (append (vector-ref m monitor-i-waiters) (list w)))
               ;; the count BEFORE the word, as monitor-exit-slow! orders them: a
               ;; fast enter claims a free word without bk and then writes its own
               ;; count of 1, so a 0 written after the release could land on top of
               ;; it, and that owner's exit then took the count to -1 and never
               ;; freed the word -- every later contender blocked for good (jolt-are)
               (vector-set! m monitor-i-count 0)
               (monitor-release-word! m)
               (vector-set! m monitor-i-fibers '())
               (monitor-wake-entry! m)
               (cons saved fs)))))
    (for-each sa-fiber-resume (cdr r))
    (car r)))

;; Mark the next waiter notified, or all of them. Call with bk HELD. A notified
;; entry LEAVES the wait set here rather than on its own way out: it is in the
;; entry set from this moment, so a second notify reaches the next waiter instead
;; of the same one twice. Answers whether anything was marked, so a notify with no
;; waiters costs no wake.
(define (monitor-mark-notified! m all?)
  (let ((ws (vector-ref m monitor-i-waiters)))
    (cond
      ((null? ws) #f)
      (all? (for-each (lambda (w) (set-box! w #t)) ws)
            (vector-set! m monitor-i-waiters '())
            #t)
      (else (set-box! (car ws) #t)
            (vector-set! m monitor-i-waiters (cdr ws))
            #t))))

;; Take the monitor again at the depth it was released at, and leave the wait set.
;; Returns masked, like monitor-enter-masked!; the caller drops it.
;;
;; threw? is the interrupted exit, and the one case that has to hand a notification
;; ON: a waiter that was notified and then interrupted before it could return has
;; consumed a notify that was meant to move SOMEBODY to the entry set, so it
;; notifies the next waiter in its place. That is HotSpot's own behaviour and the
;; alternative is a lost wakeup on a wait set that may still hold the only thread
;; able to make progress.
(define (monitor-wait-exit! m saved w threw?)
  (monitor-enter-masked! m)
  (jolt-with-mutex (monitor-bk m)
    (vector-set! m monitor-i-count saved)
    (let ((ws (vector-ref m monitor-i-waiters)))
      (cond
        ;; still queued — a timeout or an interrupt that no notify reached
        ((memq w ws) (vector-set! m monitor-i-waiters (remq w ws)))
        ((and threw? (unbox w))
         (when (monitor-mark-notified! m #f)
           (jolt-cv-wake! (vector-ref m monitor-i-wcv))))
        (else (void))))))

;;
;; Between the release and the re-acquire the monitor is NOT held, and every way out
;; has to take it back first or the enclosing section's exit throws
;; IllegalMonitorState. The guard covers a raise and the wind covers an escape
;; (run-interruptible jumps out of a timer interrupt; a guard does not see that). The
;; release and each re-acquire run masked (see monitor-enter-masked!) up to the point
;; where `saved` says which state this is in, so no escape lands between the two
;; (test/chez/monitor-escape-test.ss). A park unwinds the wind too, and is not an exit.
;;
;; DEADLINE is mono-deadline's, or #f to wait for a notify however long it takes.
;; A caller that waits again for the same condition passes the same deadline.
(define (monitor-object-wait! m ms)
  (monitor-wait-until! m (and ms (mono-deadline ms))))
(define (monitor-wait-until! m deadline)
  (let* ((me (monitor-self))
         (w (box #f))
         (saved #f))
    (define (retake! threw?)
      (monitor-wait-exit! m saved w threw?)
      (set! saved #f)
      (jolt-locks-exit!))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (set! saved (monitor-wait-enter! m me w))
        (jolt-locks-exit!)
        (guard (e (#t (retake! #t) (raise e)))
          (jolt-cv-wait-interruptibly "Object.wait"
            (monitor-bk m) (vector-ref m monitor-i-wcv) deadline
            (lambda (timed-out?)
              (cond ((unbox w) #t)
                    ;; the deadline is read by decide, never signalled, so a timeout
                    ;; leaving the wait set HERE is atomic with the decision: a notify
                    ;; that had already marked us takes the arm above instead.
                    (timed-out?
                     (vector-set! m monitor-i-waiters
                                  (remq w (vector-ref m monitor-i-waiters)))
                     #t)
                    (else jolt-cv-again)))))
        (retake! #f)
        jolt-nil)
      (lambda ()
        (when (and saved (not (jolt-park-unwinding?)))
          (retake! #t))))))

(define (monitor-notify! m all?)
  (let ((me (monitor-self)))
    (jolt-with-mutex (monitor-bk m)
      (unless (monitor-owner? m me)
        (jolt-throw (jolt-host-throwable "java.lang.IllegalMonitorStateException"
                                         "current thread is not owner")))
      ;; jolt-cv-wake! is documented "call with mu HELD": it broadcasts to the
      ;; thread waiters and resumes the parked fibers, and every one of them
      ;; re-reads its own entry, so the broadcast is a wake and not a decision.
      (when (monitor-mark-notified! m all?)
        (jolt-cv-wake! (vector-ref m monitor-i-wcv)))))
  jolt-nil)

;; (.wait o) / (.wait o ms) / (.wait o ms ns) -> the timeout in ms, or #f for an
;; unbounded wait. The JVM's own arithmetic and its own two refusals, which it
;; makes BEFORE the ownership check (they are argument validation in Object.java,
;; above the native): a negative timeout and a nanosecond argument outside its
;; range are IllegalArgumentException, and any positive nanos rounds the
;; millisecond up — so (.wait o 0 1) waits about a millisecond rather than forever.
;;
;; A non-number where a timeout belongs is a ClassCastException and not a silent
;; forever-wait: wait(long) is a declared signature, so reference Clojure compiles
;; the argument through a Number cast and (.wait o :x) is "class
;; clojure.lang.Keyword cannot be cast to class java.lang.Number" there (probed on
;; 1.12.5). A fourth argument is no overload at all — the same "No matching method"
;; every other arity miss answers.
(define (object-wait-timeout args)
  ;; TRUNCATED toward zero, like the cast to long the parameter type forces: the
  ;; JVM takes (.wait o 10.5) as ten milliseconds rather than refusing it.
  (define (num-arg x)
    (unless (number? x) (jolt-num-cast-throw x))
    (truncate (jnum->exact x)))
  (define (ms-arg x)
    (let ((n (num-arg x)))
      (when (negative? n)
        (throw-jvm (quote IllegalArgumentException) "timeout value is negative"))
      n))
  (let ((ms (cond ((null? args) 0)
                  ((null? (cdr args)) (ms-arg (car args)))
                  (else
                   (let ((ms (ms-arg (car args)))
                         (ns (num-arg (cadr args))))
                     (when (or (negative? ns) (> ns 999999))
                       (throw-jvm (quote IllegalArgumentException)
                                  "nanosecond timeout value out of range"))
                     (if (positive? ns) (+ ms 1) ms))))))
    ;; zero is "wait forever", not "do not wait" — the JVM's one piece of
    ;; overloading in this API, and what the no-arg form means.
    (and (positive? ms) ms)))

(define (object-monitor-existing obj)
  (cond ((jolt-nil? obj)
         (throw-jvm 'NullPointerException "Cannot enter synchronized block because the value is null"))
        ((imm-monitor-key? obj)
         (or (imm-monitor-peek obj)
             (jolt-throw (jolt-host-throwable "java.lang.IllegalMonitorStateException"
                                              "current thread is not owner"))))
        (else (object-monitor obj))))
(define (jolt-object-wait obj . args)
  (when (> (length args) 2) (no-method-throw "wait" obj (length args)))
  (monitor-object-wait! (object-monitor-existing obj) (object-wait-timeout args)))
(define (jolt-object-notify obj) (monitor-notify! (object-monitor-existing obj) #f))
(define (jolt-object-notify-all obj) (monitor-notify! (object-monitor-existing obj) #t))

;; wait / notify / notifyAll are FINAL on java.lang.Object: no class can define one,
;; and every object has a monitor. So they are a universal arm in the tier .getClass
;; already occupies rather than a per-type entry, and no type arm below can shadow
;; them — which is what keeps (.wait s) on a string or a record working, the same
;; values `locking` already takes a monitor for.
;;
;; The arm is consulted on EVERY .method call in the process, so the reject has to
;; be cheap: three string=? would be three string walks per call, while the first
;; character rules out all but a handful of method names in one char compare. Priced
;; on bench/char_scan_unhinted.clj, whose .charAt and .length reach the generic
;; dispatcher: 203-207ms with this arm ahead of the string tier and 204-206ms with
;; it demoted below every arm (two runs of three each way, release binary), so the
;; universal placement is inside the run-to-run spread.

;; notify and notifyAll take no arguments, so a call that passes one is the arity
;; miss the JVM reports rather than a silently ignored argument. The count is read
;; only once a name has matched: ".next" and ".name" reach this arm too.
(define (object-monitor-notify obj name rest-args f)
  (let ((argc (if (jolt-nil? rest-args) 0 (jolt-count rest-args))))
    (if (fx=? argc 0) (f obj) (no-method-throw name obj argc))))

(register-method-arm! arm-priority-monitor
  (lambda (obj method-name rest-args)
    (let ((c (and (fx>? (string-length method-name) 0) (string-ref method-name 0))))
      (cond
        ((eqv? c #\w)
         (if (string=? method-name "wait")
             (apply jolt-object-wait obj (method-rest-args->list rest-args))
             (quote pass)))
        ((eqv? c #\n)
         (cond ((string=? method-name "notify")
                (object-monitor-notify obj "notify" rest-args jolt-object-notify))
               ((string=? method-name "notifyAll")
                (object-monitor-notify obj "notifyAll" rest-args jolt-object-notify-all))
               (else (quote pass))))
        (else (quote pass))))))

;; --- cooperative thread interrupt -------------------------------------------
;; Chez has no force-kill, but its engine timer (set-timer + timer-interrupt-
;; handler, thread-local) is polled at procedure-call / loop back-edges — so a
;; running computation, even a tight Scheme loop, can be aborted from another
;; thread. An interrupt TOKEN is a shared box; run-interruptible arms a periodic
;; timer in the eval thread whose handler escapes (via call/cc) when the token is
;; set; interrupt! sets the token from any thread. The aborted eval throws a jolt
;; ex-info {:jolt/interrupted true}, so the thread is REUSED, not abandoned.
;;
;; Caveat: a thread blocked in a __collect_safe foreign call (socket recv/accept,
;; sleep) only sees the interrupt when it returns to Scheme — like the JVM not
;; killing native code.
;;
;; The timer is shared with fiber preemption and the sampler, so this does not
;; own it: it is the POLL client of the tick scheduler (ticks.ss), which keeps
;; one demand per client and charges them all the same ticks. The borrow
;; registers a poll every interrupt-check-ticks and cancels it on the way out;
;; the quantum of a fiber it runs on keeps falling due as it would without the
;; borrow, and is taken by the preempt client. It used to install its own
;; handler and count what it borrowed so the quantum still fell due, and three
;; bugs were found in that hand-off (jolt-ly62, jolt-1rod, jolt-449m).
;;
;; Borrows nest. The poll client runs the INNERMOST borrow's check, kept on
;; interrupt-poll-stack, and an inner borrow's exit leaves the poll registered
;; when an outer one is still live, so the outer token keeps being polled.
;;
;; WHY THE BORROW IS STILL A dynamic-wind (jolt-1rod). A fiber PARK is a way
;; out of the body too, through the carrier's sched-k, and the poll must not
;; outlive the extent: a poll left registered over the next fiber on the carrier
;; would run this borrow's check there, and its escape would invoke a
;; continuation captured in the PARKED fiber's stack under whichever fiber owned
;; the carrier. The after-thunk cancels the poll on every way out, the park
;; included, and the before-thunk re-registers it on resume, so an interrupt
;; raised while the borrower is parked still lands on the fiber that asked for
;; it.
;;
;; WHAT THIS RESTS ON, the same thing jolt-with-monitor's after-thunk rests on: a
;; CHEAP park (java/sm.ss) never rewinds, so it would fire this after-thunk and
;; never run the before-thunk again — the borrow would end with the computation
;; still inside it. It cannot happen because run-interruptible takes its body as a
;; THUNK and fn* is opaque to the CPS pass, so a park in there falls back to a
;; capture. run-gosm.ss section 1d is where that argument is checked.
(define interrupt-check-ticks 100000)   ; ~poll interval; responsive + low overhead
(define interrupt-sentinel (cons 'jolt 'interrupted))
(define jolt-kw-interrupted (keyword "jolt" "interrupted"))
(define (jolt-make-interrupt) (box #f))
(define (jolt-interrupt! token) (when (box? token) (set-box! token #t)) jolt-nil)
(define (jolt-interrupted? token) (and (box? token) (unbox token) #t))
;; The checks of the borrows live on this thread, innermost first.
(define interrupt-poll-stack (sa-make-fresh-parameter '()))
;; The poll client: the innermost borrow's check. With no borrow live (one that
;; exited between the fire and this read) there is nothing to poll, and the
;; demand stays cancelled.
(jolt-tick-client-set! jolt-tick-slot-poll
  (lambda ()
    (let ((st (interrupt-poll-stack)))
      (when (pair? st) ((car st))))))
(define (jolt-run-interruptible token thunk)
  (let* ((outer-bindings (dyn-binding-stack))
         ;; Captured once, outside the wind: the stack this borrow sits on, the
         ;; same on the way in after a resume as on the first entry.
         (outer-stack (interrupt-poll-stack))
         ;; This wind's own edges are masked (jolt-wind*, locks.ss). A deferred
         ;; interrupt re-arms a short retry, and when the body returned normally
         ;; that retry could land at this after-thunk's entry, the winder already
         ;; popped: the escape then jumped back into an extent that had already
         ;; returned.
         (lv (jolt-locks-held))
         (chain (jolt-foreign-call-chain))
         (r (call/cc
              (lambda (k)
                (jolt-locks-enter!)
                (dynamic-wind
                  (lambda ()
                    (let ((check
                           (lambda ()
                             (cond
                               ((not (and (box? token) (unbox token)))
                                (jolt-tick-set! jolt-tick-slot-poll interrupt-check-ticks))
                               ;; Not while this thread holds a counted lock taken in
                               ;; here. The escape skips any cleanup that has not
                               ;; started, and jolt-with-mutex's edges are the place
                               ;; that costs: an escape between the count and the wind
                               ;; left the count up for good (no preemption on that
                               ;; carrier again, every park refused), and one at the
                               ;; after-thunk's entry — the winder already popped —
                               ;; left the mutex held. The count goes up first and
                               ;; comes down last (host/chez/locks.ss), so the count
                               ;; this borrow began at is outside both edges. Nor in a
                               ;; foreign callback entered in here, since the escape would
                               ;; jump over C's frames; one this borrow began inside is
                               ;; no bar, or an eval run from a GUI's callback could never
                               ;; be interrupted. The count covers a callback's body and
                               ;; the chain its entry too (jolt-carrier-base-cchain). The
                               ;; preempt handler refuses and retries in the same way, and
                               ;; for a park committed to as well (jolt-park-committed?).
                               ((and (fx=? lv (jolt-locks-held))
                                     (eq? chain (jolt-foreign-call-chain))
                                     (not (jolt-park-committed?)))
                                (k interrupt-sentinel))
                               (else (jolt-tick-set! jolt-tick-slot-poll
                                                     (jolt-fiber-preempt-retry-ticks)))))))
                      ;; Push is the poll-ownership linearization point.
                      (interrupt-poll-stack (cons check outer-stack))
                      (jolt-tick-set! jolt-tick-slot-poll interrupt-check-ticks)))
                  (jolt-masked-body thunk)
                  ;; Runs on every way out of the body, the park included. Pop,
                  ;; then poll for the enclosing borrow if there is one: a poll
                  ;; that fires between the two runs the enclosing check, which
                  ;; is the right one either way. On a park the enclosing
                  ;; borrow's own after-thunk runs next and cancels it.
                  (lambda ()
                    (interrupt-poll-stack outer-stack)
                    (jolt-tick-set! jolt-tick-slot-poll
                                    (if (pair? outer-stack) interrupt-check-ticks 0))
                    (when (fx>? (jolt-locks-held) lv) (jolt-locks-exit!))))))))
    (if (eq? r interrupt-sentinel)
        (begin
          ;; The bindings the interrupted body left. Its winds are masked at their
          ;; edges, but a `binding` pops in a user finally, and the escape can land
          ;; in that finally's code before the pop. Everything inside the extent was
          ;; abandoned, so the stack goes back to what it was on the way in.
          (dyn-binding-stack outer-bindings)
          (jolt-throw (jolt-ex-info "Evaluation interrupted" (jolt-hash-map jolt-kw-interrupted #t))))
        r)))
(def-var! "jolt.host" "make-interrupt" jolt-make-interrupt)
(def-var! "jolt.host" "interrupt!" jolt-interrupt!)
(def-var! "jolt.host" "interrupted?" jolt-interrupted?)
(def-var! "jolt.host" "run-interruptible" jolt-run-interruptible)

;; --- java.lang.Thread / java.util.concurrent.CountDownLatch -----------------
;; Real OS threads over Chez fork-thread (shared heap — a captured atom/var is
;; shared). A Thread runs its Runnable thunk; start forks, join waits on a
;; condition latched at completion. CountDownLatch is a counting barrier.
;; Slot 6 is the thread's NAME, in a box so .setName after .start reaches the
;; running thread through the same box the start published. Unnamed threads get
;; the JVM's construction-order default rather than nothing, so .getName has an
;; answer before the thread has an id to be named after.
(define jthread-name-counter 0)
(define jthread-name-mutex (make-mutex))
(define (next-jthread-name)
  (jolt-with-mutex jthread-name-mutex
    (let ((n jthread-name-counter))
      (set! jthread-name-counter (+ n 1))
      (string-append "Thread-" (number->string n)))))
;; Slots 8 and 9, daemon and priority, start as the CREATING thread's, which is
;; the JVM's rule: a Thread made on a daemon thread is a daemon, and one made on a
;; thread of priority 3 has priority 3.
(define (make-jthread thunk name)
  (let ((me (get-thread-id)))
    (let ((t (make-thread-object thunk (or name (next-jthread-name)) #f #f
                                 (jolt-thread-daemon? me) (jolt-thread-priority me) (box #f))))
      ;; its creator's group, as on the JVM
      (vector-set! (jhost-state t) 12 (thread-group-of (current-thread-handle)))
      (jthread-inherit! t))))
;; slot 7: the id of the thread the start forked, #f until then. A rename needs
;; it to reach the id-keyed name table the handles read.
(define (jthread-id st) (vector-ref st 7))
;; slot 8: daemon. The JVM keeps the process alive until every non-daemon thread
;; has finished, and exits regardless of the daemon ones; a thread is what its
;; flag said when it STARTED, and setDaemon on a live thread is an
;; IllegalThreadStateException. jolt used to exit the moment -main returned,
;; live threads or not, and accept setDaemon silently, so a program whose work
;; ran on a Thread it started lost that work at exit. The fork counts a non-
;; daemon thread in and its end counts it out (lazy-bridge.ss), whatever started
;; it; the CLI's normal-return path and a built binary's launcher wait before the
;; shutdown hooks run (jolt-await-user-threads!). System/exit does not wait --
;; neither does the JVM's.
(define (jthread-daemon? st) (vector-ref st 8))
;; The runtime id of a thread that is running, else #f. While it runs its name,
;; daemon status and priority are the id-keyed tables' (every object for it reads
;; the same); once it has finished they are the object's own slots, which the exit
;; hook (io.ss) filled before the tables let go.
(define (jthread-running-id st) (and (not (vector-ref st 1)) (jthread-id st)))
;; Read one of those: the table's answer, unless the thread finished while it was
;; read — the hook sets done before it deletes the entry, so a read that missed
;; the entry for that reason sees done and takes the slot.
(define (jthread-attr st table-ref slot-ref)
  (let ((id (jthread-running-id st)))
    (if id
        (let ((v (table-ref id)))
          (if (vector-ref st 1) (slot-ref st) v))
        (slot-ref st))))
;; Slot 1 is #f until jolt's own thread for the object is done, then #t, or 'pooled
;; when that thread stood for a pool's (jthread-task-over!), which outlives its tasks.
;; A go block's fiber answers as the virtual thread it says it is, which has ended.
(define (jthread-terminated? st)
  (let ((done (vector-ref st 1)))
    (and done (or (eq? done #t) (and (jthread-fiber st) #t)))))
;; No task will run on it again: what a pipe asks of its last reader and writer.
(define (jthread-gone? st) (eq? (vector-ref st 1) #t))
;; What isAlive answers: started and not terminated.
(define (jthread-alive? st) (and (vector-ref st 5) (not (jthread-terminated? st))))
;; join waits for jolt's thread, so one that was never started is not waited for at
;; all (JVM: isAlive is false before .start, so join returns at once), and neither is
;; a pool's, which nothing would end.
(define (jthread-joinable? st) (and (vector-ref st 5) (not (vector-ref st 1))))
(define (jthread-join-wait st ms)
  (jolt-cv-await-settled "Thread.join"
                (vector-ref st 2) (vector-ref st 3)
                (and ms (not (= ms 0)) (ms->timeout ms))
    (lambda (timed-out?)
      (cond ((not (jthread-joinable? st)) #t)
            (timed-out? #f)
            (else jolt-cv-again)))))
;; Wait for the thread, at most MS (exact, in milliseconds) unless that is #f or 0.
(define (jthread-join self ms)
  (let ((st (jhost-state self)))
    ;; An absolute deadline, so a spurious wakeup resumes waiting for what
    ;; is LEFT of the timeout rather than restarting it. A joining FIBER
    ;; parks: blocking its carrier would stop every other fiber on it until
    ;; the thread it joins exits.
    ;; a thread that has finished is joined without being recorded as a
    ;; wait (the read is a hint; the wait's decide is the answer)
    (if (jthread-joinable? st)
        (jolt-call-blocked-on self (lambda () (jthread-join-wait st ms)))
        (jthread-join-wait st ms))
    jolt-nil))
;; Under st's mutex: the thread is done. The object takes the name, priority and
;; daemon status the id-keyed tables held, is marked done and its joiners woken,
;; in that order (jthread-attr relies on it) — ONCE. The body's end and the exit
;; hook (io.ss) both finish a thread, and the hook runs after the body has
;; already woken join; copying the tables again there overwrote whatever the
;; joiner had set since. Thread.setDaemon is legal on a finished thread, so
;; (.join t) (.setDaemon t true) (.isDaemon t) answered false whenever the hook
;; landed between the two.
(define (jthread-finish! st id done)
  (unless (vector-ref st 1)
    (set-box! (vector-ref st 6) (jolt-thread-name id))
    (vector-set! st 9 (jolt-thread-priority id))
    (vector-set! st 8 (jolt-thread-daemon? id))
    (vector-set! st 1 done)
    (jolt-cv-wake! (vector-ref st 3))))
;; The last thing the calling thread or fiber does for a pool: an agent's worker whose
;; queue is dry, a go block that has finished. jolt ends the thread there and the JVM
;; hands its thread the pool's next task, so the Thread object somebody kept (a pipe
;; keeps its last reader's and writer's) stays alive. Nobody asked for one: nothing to
;; do.
(define (jthread-task-over!)
  (let* ((f (jolt-current-fiber))
         (obj (if f
                  (jolt-fiber-thread f)
                  (jolt-with-mutex thread-handles-mutex
                    (hashtable-ref thread-handles-by-id (get-thread-id) #f)))))
    (when obj
      (let ((st (jhost-state obj)))
        (jolt-with-mutex (vector-ref st 2)
          (if f
              (vector-set! st 1 'pooled)
              (jthread-finish! st (get-thread-id) 'pooled)))))))
;; JVM Thread() is legal: the target is null and run/start are no-ops.
;; The rest take [group] [target] [name] in that order, and a stack size and
;; inheritInheritableThreadLocals after all three. The count and the arguments' classes
;; pick the overload: a nil in the group's place is no group, not the target.
(define (thread-ctor-args args)            ; -> (group target name . inherit?)
  (let ((no-ctor (lambda () (throw-no-ctor "java.lang.Thread"))))
    (define (group x) (cond ((jolt-nil? x) #f) ((thread-group? x) x) (else (no-ctor))))
    (define (target x) (cond ((jolt-nil? x) #f) ((thread-runnable? x) x) (else (no-ctor))))
    (define (name x)
      (cond ((string? x) x)
            ((jolt-nil? x) (throw-jvm 'NullPointerException "'name' is null"))
            (else (no-ctor))))
    (define (target-or-name g x)
      (if (string? x) (cons* g #f x #t) (cons* g (target x) #f #t)))
    (define (full g t n i) (let* ((g (group g)) (t (target t))) (cons* g t (name n) i)))
    (apply (case-lambda
             (() (cons* #f #f #f #t))
             ((x) (target-or-name #f x))
             ((x y) (if (or (jolt-nil? x) (thread-group? x))
                        (target-or-name (group x) y)
                        (cons* #f (target x) (name y) #t)))
             ((g t n) (full g t n #t))
             ((g t n size) (if (number? size) (full g t n #t) (no-ctor)))
             ((g t n size inherit)
              (if (and (number? size) (boolean? inherit)) (full g t n inherit) (no-ctor)))
             (_ (no-ctor)))
           args)))
;; Does X fit Thread's Runnable parameter? A fn and any other IFn object do.
(define (thread-runnable? x)
  (or (procedure? x) (var-cell? x) (keyword? x) (jolt-symbol? x)
      (jolt-truthy? (instance-check "java.lang.Runnable" x))
      (jolt-ifn-value? x)
      (and (iface-method x "run" #f) #t)))
;; What Thread.run calls: the target, or #f without one. runnable->thunk and not
;; the target itself, since Thread(Runnable) takes any Runnable on the JVM: a
;; FutureTask or a reify is no procedure.
(define (jthread-target st)
  (let ((r (vector-ref st 0))) (and r (runnable->thunk r))))
;; What a started thread calls: this.run(), so the run a (proxy [Thread] ...)
;; declares, else Thread.run's own target.
(define (jthread-body st)
  (let ((p (vector-ref st jthread-proxy-slot)))
    (if (and p (reify-method-ref p "run"))
        (lambda () (record-method-dispatch p "run" jolt-nil))
        (jthread-target st))))
(for-each (lambda (nm)
            (register-class-ctor! nm
              (lambda args
                (let* ((a (thread-ctor-args args))
                       (t (make-jthread (cadr a) (caddr a))))
                  (when (car a) (vector-set! (jhost-state t) 12 (car a)))
                  (unless (cdddr a) (jthread-locals-take! (jhost-state t)))
                  t))))
          '("Thread" "java.lang.Thread"))
(register-host-methods! "user-thread"
  ;; another thread's frames live on its own continuation, which this thread
  ;; cannot walk: an empty StackTraceElement[]
  (list
        ;; the calling thread's frames, reconstructed the way an uncaught error's
        ;; backtrace is (source-registry.ss); another thread's stack is not
        ;; reachable, so it answers an empty array
        ;; Self is the running fiber's own object on a fiber (a virtual thread's
        ;; object has no thread id), the thread's on a thread.
        (cons "getStackTrace" (lambda (self)
          (let* ((st (jhost-state self)) (f (jolt-current-fiber)))
            (jolt-ref-array
             (if (if f (eq? (jthread-fiber st) f) (eqv? (jthread-id st) (get-thread-id)))
                 (jolt-current-stack-trace)
                 '())
             "java.lang.StackTraceElement"))))
        (cons "getId" (lambda (self) (vector-ref (jhost-state self) 10)))
        (cons "threadId" (lambda (self) (vector-ref (jhost-state self) 10)))
        (cons "getContextClassLoader" (lambda (self) (thread-context-class-loader)))
        (cons "start" (lambda (self)
          (let ((st (jhost-state self)))
            (when (vector-ref st 5)
              (jolt-throw (jolt-host-throwable "java.lang.IllegalThreadStateException"
                                               "Thread already started")))
            (vector-set! st 5 #t)  ; mark started before forking
            (if (jthread-fiber st)
                (start-virtual-thread! self)
            ;; born with the object's daemon flag; the object is registered as
            ;; the thread's by the parent once the fork returns (below) and by the
            ;; child as its first act, so it is what every way of asking finds
            (let ((t (fork-runtime-thread (jthread-daemon? st) (lambda ()
               ;; Adopt the Thread object's own interrupt flag, so .interrupt from
               ;; outside and this thread's Thread/currentThread view are ONE flag.
               (adopt-interrupt-box! (vector-ref st 4))
               ;; what it inherits is from the thread that made it, not this start's
               (jolt-thread-locals-set! (jthread-locals-take! st))
               ;; publish the name under this thread's id, so .getName agrees
               ;; whether it is asked of the Thread object or of the handle
               ;; Thread/currentThread (and getAllStackTraces) hands out.
               ;; Under st's mutex, as setName/setPriority write: once slot 7
               ;; is set the parent's setPriority writes the table, and a copy
               ;; read before it and written after put the old value back
               ;; (CI: (.setPriority t 7) right after .start read back 5).
               (jolt-with-mutex (vector-ref st 2)
                 (vector-set! st 7 (get-thread-id))
                 (jolt-thread-name-set! (get-thread-id) (unbox (vector-ref st 6)))
                 (jolt-thread-priority-set! (get-thread-id) (vector-ref st 9)))
               (register-thread-object! (get-thread-id) self)
               (thread-handle-cell self)
               ;; Thread.start conveys nothing: the body starts with no bindings
               ;; and *ns* at its root, as every new thread does
               ;; (scheme-adapter-runtime.ss sa-adopt-thread!), and bound-fn is how
               ;; it carries the caller's in.
               ;; surface a thread body's throw like the JVM's default uncaught-
              ;; exception handler; the thread still completes (isAlive/join
              ;; semantics unchanged). Reporting failures are swallowed.
              (let ((r (jolt-call-program
                         (lambda () (let ((body (jthread-body st))) (when body (jolt-invoke body)))))))
                (unless (car r)
                  (jolt-thread-uncaught! self (cdr r) "Exception in Thread body:\n")))
              (jolt-with-mutex (vector-ref st 2)
                 (jthread-finish! st (get-thread-id) #t))))))
              (let ((id (sa-thread-id-of t)))
                (when id
                  ;; the id-keyed name and priority first: getName and
                  ;; getPriority read them as soon as slot 7 is set
                  ;; ...unless the child already has, and may have renamed itself
                  ;; Nothing is registered for a thread that has already
                  ;; finished: its exit hook has run, and an entry made now
                  ;; would outlive it (ids are never reused).
                  ;; st's mutex first, then the tables', the order every
                  ;; holder of both takes them (jthread-finish!, setName).
                  (jolt-with-mutex (vector-ref st 2)
                    (jolt-with-mutex thread-handles-mutex
                      (when (jolt-started-thread? id)
                        (unless (hashtable-contains? thread-names-by-id id)
                          (hashtable-set! thread-names-by-id id (unbox (vector-ref st 6)))
                          (unless (eqv? 5 (vector-ref st 9))
                            (hashtable-set! thread-priorities-by-id id (vector-ref st 9))))
                        (hashtable-set! thread-handles-by-id id self)))
                    (unless (vector-ref st 7) (vector-set! st 7 id)))))))
            jolt-nil)))
        (cons "run" (lambda (self)
          (let ((body (jthread-target (jhost-state self)))) (when body (jolt-invoke body))) jolt-nil))
        ;; join() and join(0) wait indefinitely; join(ms) and join(ms, nanos) wait
        ;; at most that long and return whether or not the thread finished, and
        ;; join(Duration) answers whether it did. A negative timeout is an
        ;; IllegalArgumentException, a negative Duration no wait at all.
        (cons "join" (case-lambda
          ((self) (jthread-join self #f))
          ((self t)
           (if (number? t)
               (jthread-join self (thread-sleep-millis-arg t))
               (let ((ns (duration-arg-nanos t)))
                 (unless ns (no-method-throw "join" self 1))
                 (let ((st (jhost-state self)))
                   (unless (vector-ref st 5)
                     (jolt-throw (jolt-host-throwable "java.lang.IllegalThreadStateException" "Thread not started")))
                   (when (positive? ns) (jthread-join self (/ ns 1000000)))
                   (not (jthread-alive? st))))))
          ((self ms ns) (jthread-join self (thread-timeout-ms ms ns)))))
        (cons "isAlive" (lambda (self) (jthread-alive? (jhost-state self))))
        ;; flag then poke, so a wait already parked on a condition this thread
        ;; registered is thrown out of it rather than merely told afterwards. A
        ;; virtual thread's fiber owns its box, so the poke also resumes it from a
        ;; channel wait (locks.ss jolt-interrupt-owner-set!).
        (cons "interrupt" (lambda (self . _)
          (let* ((st (jhost-state self)) (b (vector-ref st 4)))
            (set-box! b #t)
            (jolt-interrupt-wake-waits! b))
          jolt-nil))
        (cons "isInterrupted" (lambda (self) (and (unbox (vector-ref (jhost-state self) 4)) #t)))
        ;; once running, the thread's name is the id-keyed table's, which is what
        ;; an executor's ThreadFactory and a rename from inside write
        (cons "getName" (lambda (self)
          (let ((st (jhost-state self)))
            (jthread-attr st jolt-thread-name (lambda (st) (unbox (vector-ref st 6)))))))
        ;; A rename after .start has to reach the running thread too, or the two
        ;; spellings of the same thread's name disagree.
        (cons "setName" (lambda (self nm)
          (let* ((st (jhost-state self)) (s (jolt-final-str nm)))
            ;; under st's mutex, so it can't interleave with the start's publish
            (jolt-with-mutex (vector-ref st 2)
              (set-box! (vector-ref st 6) s)
              (when (jthread-running-id st) (jolt-thread-name-set! (jthread-id st) s))))
          jolt-nil))
        ;; refused while the thread is ALIVE, as Thread.setDaemon checks isAlive():
        ;; before start and after it has finished the flag can still be set.
        ;; A virtual thread is always a daemon: false is refused before the
        ;; liveness check, as Thread.setDaemon orders them.
        (cons "setDaemon" (lambda (self flag)
          (let ((st (jhost-state self)))
            (when (and (not (jolt-truthy? flag))
                       (let ((f (jthread-fiber st))) (or (eq? f 'virtual) (jolt-fiber? f))))
              (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                               "'false' not legal for virtual threads")))
            (when (jthread-alive? st)
              (jolt-throw (jolt-host-throwable "java.lang.IllegalThreadStateException" jolt-nil)))
            (vector-set! st 8 (and (jolt-truthy? flag) #t)))
          jolt-nil))
        (cons "isDaemon" (lambda (self)
          (let ((st (jhost-state self)))
            (jthread-attr st jolt-thread-daemon? (lambda (st) (and (jthread-daemon? st) #t))))))
        ;; Priority: advisory, as the JVM documents it, and jolt schedules no
        ;; differently for it — but it is stored, validated and inherited as there,
        ;; and once started it is the thread's, so the handle reads the same value.
        (cons "getPriority" (lambda (self)
          (let ((st (jhost-state self)))
            (jthread-attr st jolt-thread-priority (lambda (st) (vector-ref st 9))))))
        ;; a virtual thread's priority is always NORM_PRIORITY; the argument is
        ;; still checked, and then ignored, as the JVM does
        (cons "setPriority" (lambda (self p)
          (let ((st (jhost-state self)) (p (jolt-thread-priority-arg p)))
            (unless (jthread-fiber st)
              (jolt-with-mutex (vector-ref st 2)
                (vector-set! st 9 p)
                (when (jthread-running-id st) (jolt-thread-priority-set! (jthread-id st) p)))))
          jolt-nil))
        (cons "isVirtual" (lambda (self) (and (jthread-fiber (jhost-state self)) #t)))
        ;; its group while it lives; nil once it has terminated, as on the JVM
        (cons "getThreadGroup" (lambda (self) (thread-group-of self)))
        ;; NEW before start, TERMINATED after; while it runs, what it is waiting in
        ;; (locks.ss records it), else RUNNABLE. A thread object the fiber layer
        ;; answers for (jolt-thread-state-hook) reports what that says.
        (cons "getState" (lambda (self)
          (let ((st (jhost-state self)))
            (thread-state-constant
              (cond ((not (vector-ref st 5)) "NEW")
                    ((jthread-terminated? st) "TERMINATED")
                    ((vector-ref st 1) "WAITING")      ; a pool's, for its next task
                    ((jolt-thread-state-hook self) => values)
                    (else (let ((w (and (jthread-id st) (thread-wait-state (jthread-id st)))))
                            (if w (symbol->string w) "RUNNABLE"))))))))
        (cons "setUncaughtExceptionHandler" (lambda (self h)
          (vector-set! (jhost-state self) 11 (if (jolt-nil? h) #f h))
          jolt-nil))
        ;; nil once the thread has terminated, whatever was set; before that the
        ;; handler set on it, else its ThreadGroup (itself a handler on the JVM)
        (cons "getUncaughtExceptionHandler" (lambda (self)
          (let ((st (jhost-state self)))
            (cond ((jthread-terminated? st) jolt-nil)
                  ((vector-ref st 11) => values)
                  (else (thread-group-of self))))))))

;; Thread.toString as JDK 21 writes it: Thread[#id,name,priority,group], the
;; group left empty once the thread has terminated; a virtual thread is
;; VirtualThread[#id,name]/state (the JDK adds @carrier while it is mounted,
;; which jolt's carriers have no name for). Through the methods, so a thread
;; whose name or priority changed reports what they answer now.
(define (jthread-to-string self)
  (let ((id (number->string (jnum->exact (record-method-dispatch self "threadId" jolt-nil))))
        (nm (jolt-final-str (record-method-dispatch self "getName" jolt-nil))))
    (if (jthread-fiber (jhost-state self))
        (string-append "VirtualThread[#" id (if (string=? nm "") "" (string-append "," nm)) "]/"
                       (string-downcase (jolt-final-str (record-method-dispatch (record-method-dispatch self "getState" jolt-nil) "name" jolt-nil))))
        (let ((g (thread-group-of self)))
          (string-append "Thread[#" id "," nm ","
                         (number->string (jnum->exact (record-method-dispatch self "getPriority" jolt-nil))) ","
                         (if (jolt-nil? g) "" (vector-ref (jhost-state g) 0)) "]")))))
(register-host-methods! "user-thread" (list (cons "toString" jthread-to-string)))

;; The thread table keeps native delegates. Java callers see each Thread's
;; public proxy so a call on currentThread can dispatch to its overrides.
(proxy-attach-hook! "user-thread"
  (lambda (base proxy) (vector-set! (jhost-state base) jthread-proxy-slot proxy)))

;; --- uncaught exceptions ---------------------------------------------------
;; A throw that ends a thread goes to that thread's handler if it has one, else
;; to the default handler (Thread/setDefaultUncaughtExceptionHandler), else it is
;; reported — which is the JVM's dispatch through the thread's ThreadGroup. A
;; handler's own throw is ignored, as the JVM ignores it.
(define default-uncaught-handler #f)
;; A killed fiber (jolt.fibers/kill!) was asked to end: nothing went uncaught.
(define (jolt-thread-uncaught! th e label)
  (unless (jolt-kill? e) (jolt-tell-uncaught! th e label)))
(define (jolt-tell-uncaught! th e label)
  (let* ((x (jolt-unwrap-throw e))
         (h (or (and th (jhost? th) (vector-ref (jhost-state th) 11))
                default-uncaught-handler)))
    (jolt-call-program
      (if h
          (lambda ()
            (jolt-fi-call h "uncaughtException" (if (jhost? th) (jthread-visible-object th) th) x))
          (lambda ()
            (display label (current-error-port))
            (jolt-report-throwable e (current-error-port)))))))
(let ((statics
       (list (cons "setDefaultUncaughtExceptionHandler"
                   (lambda (h) (set! default-uncaught-handler (if (jolt-nil? h) #f h)) jolt-nil))
             (cons "getDefaultUncaughtExceptionHandler"
                   (lambda () (or default-uncaught-handler jolt-nil)))
             (cons "holdsLock" jolt-holds-lock))))
  (register-class-statics! "Thread" statics)
  (register-class-statics! "java.lang.Thread" statics))

;; --- java.lang.ThreadGroup --------------------------------------------------
;; A minimal, consistent model: the JVM's two built-in groups, "system" and its
;; child "main" (every thread jolt runs that no one placed elsewhere is in main,
;; as the JVM's main thread, its pools' and its futures' threads are), groups a
;; program makes, and a thread's membership, which a new Thread takes from its
;; creator. activeCount counts live threads in a group and its subgroups.
;; State: #(name parent max-priority subgroups).
(define (make-thread-group name parent)
  (let ((g (make-jhost "thread-group" (vector name parent 10 '()))))
    (when parent
      (let ((pst (jhost-state parent)))
        (jolt-with-mutex thread-groups-mu
          (vector-set! pst 3 (cons g (vector-ref pst 3))))))
    g))
(define thread-groups-mu (make-mutex))
(define (thread-group? x) (and (jhost? x) (string=? (jhost-tag x) "thread-group")))
(define system-thread-group (make-thread-group "system" #f))
(define main-thread-group (make-thread-group "main" system-thread-group))
(define (thread-group-parent g) (vector-ref (jhost-state g) 1))
;; A thread's group: the one it was made in, main when nobody placed it, and nil
;; once it has terminated.
(define (thread-group-of th)
  (let ((st (jhost-state th)))
    (if (jthread-terminated? st) jolt-nil (or (vector-ref st 12) main-thread-group))))
(define (thread-group-within? g ancestor)
  (let loop ((g g)) (and g (or (eq? g ancestor) (loop (thread-group-parent g))))))
(define (live-thread-objects)
  (let loop ((ids (cons (get-thread-id) (cons jolt-boot-thread-id (live-thread-ids)))) (seen '()) (acc '()))
    (cond ((null? ids) acc)
          ((memv (car ids) seen) (loop (cdr ids) seen acc))
          (else (loop (cdr ids) (cons (car ids) seen) (cons (thread-handle-for-id (car ids)) acc))))))
(define (thread-group-active-count g)
  (let loop ((ts (live-thread-objects)) (n 0))
    (if (null? ts)
        n
        (let ((tg (thread-group-of (car ts))))
          (loop (cdr ts) (if (and (thread-group? tg) (thread-group-within? tg g)) (+ n 1) n))))))
(define (thread-group-subgroups g)
  (jolt-with-mutex thread-groups-mu (vector-ref (jhost-state g) 3)))
(define (thread-group-group-count g)
  (let loop ((gs (thread-group-subgroups g)) (n 0))
    (if (null? gs) n (loop (cdr gs) (+ n 1 (thread-group-group-count (car gs)))))))
;; ThreadGroup(name) is a child of the current thread's group; ThreadGroup(parent, name).
(for-each (lambda (nm)
            (register-class-ctor! nm
              (case-lambda
                ((name) (make-thread-group (jolt-final-str name)
                                           (let ((g (thread-group-of (current-thread-handle))))
                                             (if (thread-group? g) g main-thread-group))))
                ((parent name)
                 (unless (thread-group? parent) (throw-jvm 'NullPointerException jolt-nil))
                 (make-thread-group (jolt-final-str name) parent)))))
          '("ThreadGroup" "java.lang.ThreadGroup"))
(register-host-methods! "thread-group"
  (list (cons "getName" (lambda (self) (vector-ref (jhost-state self) 0)))
        (cons "getParent" (lambda (self) (or (thread-group-parent self) jolt-nil)))
        (cons "getMaxPriority" (lambda (self) (vector-ref (jhost-state self) 2)))
        (cons "setMaxPriority" (lambda (self p)
          (let ((n (jnum->exact p)))
            (when (and (integer? n) (<= 1 n 10)) (vector-set! (jhost-state self) 2 n)))
          jolt-nil))
        ;; true of this group and of any group under it
        (cons "parentOf" (lambda (self g) (and (thread-group? g) (thread-group-within? g self) #t)))
        (cons "activeCount" (lambda (self) (thread-group-active-count self)))
        (cons "activeGroupCount" (lambda (self) (thread-group-group-count self)))
        (cons "isDaemon" (lambda (self) #f))
        ;; a ThreadGroup is its threads' uncaught-exception handler by default
        (cons "uncaughtException" (lambda (self th e)
          (jolt-thread-uncaught! #f e "Exception in Thread body:\n") jolt-nil))
        (cons "toString" (lambda (self)
          (string-append "java.lang.ThreadGroup[name=" (vector-ref (jhost-state self) 0)
                         ",maxpri=" (number->string (vector-ref (jhost-state self) 2)) "]")))))
(register-str-render! thread-group?
  (lambda (g) (string-append "java.lang.ThreadGroup[name=" (vector-ref (jhost-state g) 0)
                             ",maxpri=" (number->string (vector-ref (jhost-state g) 2)) "]")))
;; Thread/activeCount: the live threads in the current thread's group.
(let ((statics (list (cons "activeCount"
                           (lambda () (let ((g (thread-group-of (current-thread-handle))))
                                        (if (thread-group? g) (thread-group-active-count g) 0)))))))
  (register-class-statics! "Thread" statics)
  (register-class-statics! "java.lang.Thread" statics))

;; --- java.lang.Thread$State --------------------------------------------------
;; The enum getState answers, one object per constant so = compares them.
(define thread-state-names '("NEW" "RUNNABLE" "BLOCKED" "WAITING" "TIMED_WAITING" "TERMINATED"))
(define thread-state-constants
  (map (lambda (nm) (cons nm (make-jhost "thread-state" nm))) thread-state-names))
(define (thread-state-constant nm) (cdr (assoc nm thread-state-constants)))
;; For a thread the runtime does not track by id — a fiber's own Thread object —
;; the fiber layer answers its state name here ("WAITING" while it is parked, say),
;; or #f to fall through to the OS-thread answer.
(define jolt-thread-state-hook (lambda (th) #f))
(register-enum-class! "java.lang.Thread$State" thread-state-constants)

;; --- java.lang.management.ThreadMXBean (the current thread's CPU clock) -----
;; ManagementFactory/getThreadMXBean, for what callers time with it: the CPU time
;; of the CALLING thread, which — unlike wall time — does not grow while other
;; processes hold the CPU. Chez's thread clock counts user and system time
;; together, so getCurrentThreadUserTime answers the same total (the JVM's
;; excludes system time; it is never larger than the CPU time on either).
(define (current-thread-cpu-nanos)
  (let ((t (current-time 'time-thread)))
    (+ (* (time-second t) 1000000000) (time-nanosecond t))))
(define the-thread-mx-bean (make-jhost "thread-mx-bean" #f))
;; How many mutexes the runtime has allocated so far (locks.ss).
(def-var! "jolt.host" "mutex-allocations" (lambda () (unbox jolt-mutex-allocations)))
(register-host-methods! "thread-mx-bean"
  (list (cons "getCurrentThreadCpuTime" (lambda (self) (current-thread-cpu-nanos)))
        (cons "getCurrentThreadUserTime" (lambda (self) (current-thread-cpu-nanos)))
        (cons "isCurrentThreadCpuTimeSupported" (lambda (self) #t))
        (cons "isThreadCpuTimeSupported" (lambda (self) #t))
        (cons "isThreadCpuTimeEnabled" (lambda (self) #t))))
(let ((statics (list (cons "getThreadMXBean" (lambda () the-thread-mx-bean)))))
  (register-class-statics! "ManagementFactory" statics)
  (register-class-statics! "java.lang.management.ManagementFactory" statics))

;; --- virtual threads --------------------------------------------------------
;; getState for a virtual thread is its fiber's: RUNNABLE while it runs or waits
;; for a turn, WAITING while parked, or what the park recorded (TIMED_WAITING for a
;; wait with a deadline, BLOCKED entering a monitor). NEW and TERMINATED are the
;; object's own, answered before the hook.
(set! jolt-thread-state-hook
  (lambda (th)
    (let ((f (jthread-fiber (jhost-state th))))
      (and (jolt-fiber? f)
           (case (jolt-fiber-state f)
             ((parked) (symbol->string (or (jolt-fiber-wstate f) 'WAITING)))
             ((done dead) "TERMINATED")
             (else "RUNNABLE"))))))
;; A virtual thread's group while it lives, as the JVM's: "VirtualThreads", under
;; "system".
(define virtual-thread-group (make-thread-group "VirtualThreads" system-thread-group))
;; A virtual thread is a fiber (fibers.ss), and its Thread object is the one
;; Thread/currentThread answers inside it (io.ss virtual-thread-object). Its fiber
;; slot is 'virtual on an object made by a builder and not started yet, then the fiber.
;; The body's throw is reported as an uncaught exception, as the JVM's default
;; handler does, and the fiber ends normally.
(define (start-virtual-thread! obj)
  (let* ((st (jhost-state obj))
         (r (vector-ref st 0))
         (thunk (lambda ()
                  ;; a fiber starts with its spawner's slice; a Thread starts with
                  ;; none, virtual or not: no bindings, *ns* at its root
                  (dyn-binding-stack '())
                  (chez-current-ns-param thread-root-ns)
                  (guard (e (#t (jolt-thread-uncaught! obj e "Exception in virtual thread:\n")))
                    (when r (jolt-invoke (runnable->thunk r))))
                  jolt-nil)))
    (jolt-fiber-spawn* thunk (vector-ref st 4)
      (lambda (f)
        (bind-virtual-thread! obj f)
        (jolt-fiber-locals-set! f (jthread-locals-take! st))))
    (jolt-fiber-ensure-carrier!)
    obj))
(define (unstarted-virtual-thread r name)
  (let ((obj (make-thread-object r name #f #f #t 5 (box #f))))
    (jthread-fiber-set! (jhost-state obj) 'virtual)
    (vector-set! (jhost-state obj) 12 virtual-thread-group)
    (jthread-inherit! obj)))
;; Thread.ofVirtual(): a builder. name(String) names every thread it makes;
;; name(prefix, start) numbers them from start; inheritInheritableThreadLocals(false)
;; has them start with none. unstarted/start/factory as on the JVM. State
;; #(name counter mutex inherit? uncaught-handler). A factory is a SNAPSHOT of its builder,
;; counting on its own from there, and is thread-safe as the JDK's is (the mutex); a
;; builder is not, and has none.
(define (vbuilder-next-name! st)
  (define (next!)
    (let ((n (vector-ref st 1)))
      (if n
          (begin (vector-set! st 1 (+ n 1))
                 (string-append (vector-ref st 0) (number->string n)))
          (vector-ref st 0))))
  (let ((mu (vector-ref st 2)))
    (if mu (jolt-with-mutex mu (next!)) (next!))))
(define (vbuilder-unstarted st r)
  (when (jolt-nil? r) (throw-jvm 'NullPointerException jolt-nil))
  (let ((t (unstarted-virtual-thread r (vbuilder-next-name! st))))
    (unless (vector-ref st 3) (jthread-locals-take! (jhost-state t)))
    (vector-set! (jhost-state t) 11 (vector-ref st 4))
    t))
(register-host-methods! "vthread-builder"
  (list (cons "name" (lambda (self nm . start)
          (let ((st (jhost-state self)))
            (vector-set! st 0 (jolt-final-str nm))
            (vector-set! st 1 (if (pair? start) (jnum->exact (car start)) #f)))
          self))
        (cons "inheritInheritableThreadLocals" (lambda (self inherit)
          (vector-set! (jhost-state self) 3 (jolt-truthy? inherit))
          self))
        (cons "uncaughtExceptionHandler" (lambda (self h)
          (when (jolt-nil? h) (throw-jvm 'NullPointerException jolt-nil))
          (vector-set! (jhost-state self) 4 h)
          self))
        (cons "unstarted" (lambda (self r) (vbuilder-unstarted (jhost-state self) r)))
        (cons "start" (lambda (self r)
          (let ((t (vbuilder-unstarted (jhost-state self) r)))
            (vector-set! (jhost-state t) 5 #t)
            (start-virtual-thread! t))))
        (cons "factory" (lambda (self)
          (let ((st (jhost-state self)))
            (make-jhost "vthread-factory"
                        (vector (vector-ref st 0) (vector-ref st 1) (make-mutex) (vector-ref st 3) (vector-ref st 4))))))))
(register-host-methods! "vthread-factory"
  (list (cons "newThread" (lambda (self r) (vbuilder-unstarted (jhost-state self) r)))))
(let ((statics (list (cons "ofVirtual" (lambda () (make-jhost "vthread-builder" (vector "" #f #f #t #f))))
                     (cons "startVirtualThread"
                           (lambda (r)
                             (let ((t (unstarted-virtual-thread r "")))
                               (vector-set! (jhost-state t) 5 #t)
                               (start-virtual-thread! t)))))))
  (register-class-statics! "Thread" statics)
  (register-class-statics! "java.lang.Thread" statics))

(define (make-jlatch n) (make-jhost "count-down-latch" (vector n (make-mutex) (jolt-make-cv))))
(for-each (lambda (nm) (register-class-ctor! nm (lambda (n . _) (make-jlatch (jnum->exact n)))))
          '("CountDownLatch" "java.util.concurrent.CountDownLatch"))
(register-host-methods! "count-down-latch"
  (list (cons "countDown" (lambda (self)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (when (> (vector-ref st 0) 0) (vector-set! st 0 (- (vector-ref st 0) 1)))
              (when (= (vector-ref st 0) 0) (jolt-cv-wake! (vector-ref st 2)))))
          jolt-nil))
        ;; await() waits indefinitely and is void; await(timeout, unit) waits at most
        ;; that long and answers whether the count reached zero. The timeout used to
        ;; be discarded, so the bounded form was an unbounded one — the same bug
        ;; Thread.join had, unreachable until TimeUnit existed to write the call with.
        (cons "await" (lambda (self . args)
          (let ((st (jhost-state self))
                (ms (tu-args->ms args)))
            ;; absolute deadline, so a spurious wakeup resumes waiting for what is
            ;; left of the timeout rather than restarting it
            (let ((reached (jolt-cv-wait-interruptibly "CountDownLatch.await"
                                         (vector-ref st 1) (vector-ref st 2)
                                         (and ms (ms->timeout ms))
                             (lambda (timed-out?)
                               (cond ((<= (vector-ref st 0) 0) #t)
                                     (timed-out? #f)
                                     (else jolt-cv-again))))))
              ;; await() is void; await(timeout, unit) answers whether it reached zero
              (if ms reached jolt-nil)))))
         (cons "getCount" (lambda (self) (vector-ref (jhost-state self) 0)))
         (cons "toString" (lambda (self)
           (string-append (host-object-tostring self) "[Count = " (number->string (vector-ref (jhost-state self) 0)) "]")))))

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

;; --- java.util.concurrent.ExecutorService / Executors ----------------------
;; A real task QUEUE served by a fixed number of worker threads (FIFO). A single
;; worker (newSingleThreadExecutor) runs tasks strictly in submission order —
;; code relies on that ordering (claxon dispatches handlers on a single-thread
;; executor and a later empty task acts as a barrier). submit returns a Future
;; whose .get waits for the result (re-raising the task's throw, like the JVM).
;; Future.get reports a task's throw as an ExecutionException wrapping it, on the
;; JVM and here — the raw throw used to come straight back out, so a caller
;; catching ExecutionException (what the JVM makes them catch) caught nothing and
;; .getCause had nothing to read. task-execution-exception (above) is the wrap,
;; the same one a clojure `future` already did on deref; the two now agree.
;; j-future state: #(status result error mutex condition); status is one of
;; new/running/done/cancelled, the same four a FutureTask carries (further down)
;; and for the same reason — cancel has to win over a task that has not started
;; and lose to one that has. It used to be a done? boolean with .cancel answering
;; #f unconditionally, which left invokeAll's deadline and invokeAny's losers with
;; nothing to cancel WITH.
;;
;; Cancelling a task that is already RUNNING finalizes the future as cancelled —
;; .get raises and the late result is dropped — and cancel(true) also interrupts
;; the thread running it (task-runners, below), as the JVM's does.
(define (make-j-future) (make-jhost "j-future" (vector 'new jolt-nil #f (make-mutex) (jolt-make-cv))))
(define (j-future-settled? status) (and (memq status '(done cancelled)) #t))
;; THE RUNNER, for cancel(true). A task future records the interrupt box of the
;; thread running it while it runs — under the future's own mutex, the one its
;; claim and its completion take — so a cancel that finds it still unsettled
;; finds the runner too, and one that finds it settled interrupts nobody. Kept
;; aside rather than in the futures' vectors because three layouts share this
;; (j-future, the scheduled future that extends it, FutureTask).
(define task-runners (make-weak-eq-hashtable))
(define task-runners-mu (make-mutex))
(define (task-runner-set! fut)
  (jolt-with-mutex task-runners-mu (hashtable-set! task-runners fut (current-interrupt-box))))
(define (task-runner-clear! fut)
  (jolt-with-mutex task-runners-mu (hashtable-delete! task-runners fut)))
(define (task-runner fut)
  (jolt-with-mutex task-runners-mu (hashtable-ref task-runners fut #f)))
;; cancel(true)'s second half: the runner's flag is SET under the future's mutex
;; (so it cannot land after the task has completed and the worker moved on), and
;; the poke that throws it out of an interruptible wait comes after, outside it.
;; A stale poke reaching the worker's next task finds the flag cleared and waits
;; on (executor-worker-loop* clears it before each task, as the JVM's runWorker
;; does).
(define (task-interrupt-runner! b)
  (when b (jolt-interrupt-wake-waits! b)))
;; In a hold from the claim to the wake: a task claimed and never settled is one its
;; .get waits on for ever.
(define (j-future-complete! self thunk)
  (let ((st (jhost-state self)))
    (jolt-held
      ;; claim the task, or leave it alone: a cancelled future's thunk never runs.
      (when (jolt-with-mutex (vector-ref st 3)
              (and (eq? (vector-ref st 0) 'new)
                   (begin (vector-set! st 0 'running) (task-runner-set! self) #t)))
        (let ((r (jolt-call-program (lambda () (jolt-invoke thunk)))))
          (jolt-with-mutex (vector-ref st 3)
            (task-runner-clear! self)
            ;; a cancel that landed while this ran keeps the future cancelled
            (unless (eq? (vector-ref st 0) 'cancelled)
              (vector-set! st (if (car r) 1 2) (cdr r))
              (vector-set! st 0 'done))
            (jolt-cv-wake! (vector-ref st 4))))))))
;; Future.cancel(mayInterruptIfRunning): wins over a task that has not settled,
;; running or not, and with MAY set interrupts the thread running it — which is
;; what cancel(true), future-cancel, invokeAll's deadline and invokeAny's losers
;; all mean on the JVM. It used to only mark the future, and the task ran on.
(define (j-future-cancel! self . may)
  (let* ((st (jhost-state self))
         (may? (and (pair? may) (car may)))
         (r (jolt-with-mutex (vector-ref st 3)
              (if (j-future-settled? (vector-ref st 0))
                  #f
                  (let ((b (and may? (task-runner self))))
                    (vector-set! st 0 'cancelled)
                    (when b (set-box! b #t))
                    (jolt-cv-wake! (vector-ref st 4))
                    (or b #t))))))
    (when (box? r) (task-interrupt-runner! r))
    (and r #t)))
;; A ForkJoinPool's worker that waits for another task of its pool leaves the pool one short
;; while it waits, and once every worker waits no task runs again. The JDK answers with
;; ForkJoinTask's join, which runs the awaited task on the waiting worker if none has taken
;; it, and with ForkJoinPool.managedBlock, which lets another worker stand in for a blocked
;; one. The waits it makes that way are the ones here: get of a pool's Future, those of a
;; CompletableFuture and of a SynchronousQueue, and Condition.await, which an untimed take or
;; put of a BlockingQueue and an untimed CyclicBarrier.await are made of. A promise, a latch,
;; a semaphore, a monitor, a lock and Thread.join hold their worker, there and here.
;;
;; The state of the pool this thread works for, or #f.
(define fj-worker (sa-make-fresh-parameter #f))
(define (jolt-managed-wait wait)
  (let ((st (fj-worker)))
    (if (not st)
        (wait)
        (begin
          (fj-count-blocked! st 1)
          (dynamic-wind jolt-finally-in wait (lambda () (fj-count-blocked! st -1)))))))
;; The pool may have a worker more for each that is blocked (executor-most-workers). It
;; starts here if a task is waiting for it, and otherwise with the next task to come.
(define (fj-count-blocked! st n)
  (when (jolt-with-mutex (vector-ref st 2)
          (vector-set! st 27 (fx+ (vector-ref st 27) n))
          (and (fx>? n 0)
               (fx>? (executor-queued st) (fx+ (vector-ref st 9) (vector-ref st 12)))
               (executor-claim-worker! st)))
    (executor-spawn-worker! st)))
(define (fj-run-awaited! fut who)
  (let ((st (fj-worker)))
    (when st
      (when who (jolt-interrupt-poll-check! who))
      (let ((job (executor-take-queued! st fut)))
        (when job (job) (executor-task-done! st))))))
;; Take TASK's entry out of the queue and answer its job, or #f when it is not there. Looked
;; for from both ends, so that tasks joined in the order they were submitted in, or in the
;; reverse, are found at once.
(define (executor-take-queued! st task)
  (define (mine? e) (executor-entry-is? e task))
  ;; from the list L, whose first pair FIRST! replaces
  (define (cut! l first!)
    (let loop ((prev #f) (l l))
      (cond ((null? l) #f)
            ((mine? (car l))
             (if prev (set-cdr! prev (cdr l)) (first! (cdr l)))
             (vector-set! st 10 (fx- (vector-ref st 10) 1))
             (car (car l)))
            (else (loop l (cdr l))))))
  (jolt-with-mutex (vector-ref st 2)
    (let ((q (unbox (vector-ref st 1))))
      (unless (and (pair? (cdr q)) (mine? (cadr q))) (executor-turn-queue! q))
      (or (cut! (cdr q) (lambda (l) (set-cdr! q l)))
          (cut! (car q) (lambda (l) (set-car! q l)))))))
;; get() waits for the task; get(timeout, unit) gives up at the deadline and throws
;; TimeoutException, like the JVM. The timeout used to be discarded, so the bounded
;; overload waited forever on a task that never finished.
;;
;; ON-TIMEOUT is what a missed deadline produces. Future.get throws there;
;; `deref` with a timeout value returns it instead (Clojure's deref-future
;; swallows exactly TimeoutException), so both spellings share one wait rather
;; than one of them catching what the other just threw.
;; The wait, against a deadline or #f for none, raising nothing that the task did: the
;; status, or #f at the deadline. WHO as jolt-cv-await-settled takes it.
(define (j-future-await self deadline who)
  (let ((st (jhost-state self)))
    (define (settled?) (j-future-settled? (vector-ref st 0)))
    (define (wait)
      (jolt-cv-await-settled who (vector-ref st 3) (vector-ref st 4) deadline
        (lambda (timed-out?)
          (cond ((settled?) (vector-ref st 0))
                (timed-out? #f)
                (else jolt-cv-again)))))
    ;; the deref's short spin (task-spin-until), for an untimed get: a hint
    ;; only, the wait reads the status again under the mutex. A timed
    ;; one does not spin, so a zero-timeout poll still answers at once.
    (unless deadline
      (unless (settled?) (fj-run-awaited! self who))
      (task-spin-until settled?))
    (if (settled?) (wait) (jolt-managed-wait wait))))
(define (j-future-get* self ms on-timeout)
  (let* ((status (j-future-await self (and ms (ms->timeout ms)) "Future.get")) (st (jhost-state self)))
    (cond ((not status) (on-timeout))
          ((eq? status 'cancelled)
           (jolt-throw (jolt-host-throwable "java.util.concurrent.CancellationException"
                                            "task was cancelled")))
          ((vector-ref st 2) (jolt-throw (task-execution-exception (vector-ref st 2))))
          (else (vector-ref st 1)))))
(define (future-timeout-throw)
  ;; no message: FutureTask.get's TimeoutException carries none on the JVM
  (jolt-throw (jolt-host-throwable "java.util.concurrent.TimeoutException" jolt-nil)))
(define (j-future-get self . args)
  (j-future-get* self (tu-args->ms args) future-timeout-throw))
;; A submitted task's Future that shutdownNow handed back still runs its task on
;; .run, as the JVM's FutureTask does: the drain records the queued job for it
;; here, and .run takes it out, so the task runs once. A future with no recorded
;; job (it ran, or was never dropped) does nothing, as a settled FutureTask does.
;; A job already recorded stays: handed to a second pool's execute, the future's
;; queued job there is a call of its own .run, which would then find itself.
(define j-future-runners (make-weak-eq-hashtable))
(define j-future-runners-mu (make-mutex))
(define (j-future? x) (and (jhost? x) (string=? (jhost-tag x) "j-future")))
(define (j-future-runner-set! f job)
  (jolt-with-mutex j-future-runners-mu
    (unless (hashtable-contains? j-future-runners f) (hashtable-set! j-future-runners f job))))
(define (j-future-run! f)
  (let ((job (jolt-with-mutex j-future-runners-mu
               (let ((j (hashtable-ref j-future-runners f #f)))
                 (when j (hashtable-delete! j-future-runners f))
                 j))))
    (when job (job))
    jolt-nil))
(register-host-methods! "j-future"
  (list (cons "get" j-future-get)
        (cons "run" j-future-run!)
        (cons "isDone" (lambda (self) (j-future-settled? (vector-ref (jhost-state self) 0))))
        (cons "isCancelled" (lambda (self) (eq? (vector-ref (jhost-state self) 0) 'cancelled)))
        (cons "cancel" (lambda (self may) (j-future-cancel! self (jolt-truthy? may))))))
;; executor-service state: #(shutdown? queue-box queue-mutex task-cond
;; live-workers advisory-queue-capacity core-workers max-workers keep-alive-ms
;; idle-workers queue-depth term-cond starting-workers delayed lead seq) — the
;; capacity is #f except for a ThreadPoolExecutor built with an ArrayBlockingQueue;
;; .getQueue's view subtracts the live depth from it. starting-workers is the
;; forked-but-not-yet-arrived count the growth rule adds to idle-workers; see it
;; for why. The last three belong to the scheduled pools (further down): the
;; delayed tasks in due order, the token of the idle worker timing the head of
;; that list, and the submission counter that orders equal due times (#f in the
;; other pools, executor-scheduled?).
;;
;; TWO CONDITIONS, one mutex. task-cond carries "a task is queued, or the pool is
;; shutting down" to the WORKERS, which are threads; term-cond carries "shut down
;; and the last worker is gone" to awaitTermination, which a fiber can reach. They
;; were one condition, and an enqueue therefore broadcast to every waiter on it:
;; with 130 idle workers, one task woke all 130, and 129 of them took the queue
;; mutex, found the task already claimed and parked again. Fire-and-forget cost
;; 152us per no-op task that way, against 5.2us on the JVM (and 26.5us with the
;; fixed 32-worker pool this replaced, which woke 32), and the herd fed the
;; growth rule below — workers that slow to return look like workers that are not
;; coming, so a 200k-task burst grew the pool to 134 threads, which made the herd
;; bigger still. Split, an enqueue signals exactly ONE worker (jolt-cv-signal-one!,
;; locks.ss, where the preconditions this relies on are written out): the same
;; no-op task costs 8.9us and the same burst needs 7 threads, which is the pool the
;; JVM grows for it too.
;; queue-box holds a pair (out . in) — out is the dequeue head-list, in is the
;; enqueue tail-list (reversed). Enqueue conses onto in (O(1)); dequeue pops from
;; out, reversing in into out when out is empty (amortized O(1)). queue-depth is
;; that pair's length, maintained rather than walked: the growth decision below
;; reads it on every enqueue.
;;
;; A POOL THAT GROWS, because two of the factories on the JVM have no fixed size
;; at all. The shape is java.util.concurrent.ThreadPoolExecutor's, with the three
;; numbers that decide when a thread is created and when one is retired:
;;
;;   core-workers   forked at construction and never retired.
;;   max-workers    the ceiling live-workers may grow to.
;;   keep-alive-ms  how long a worker ABOVE core may sit idle before it exits,
;;                  or #f for a pool whose workers never expire.
;;
;; A fixed pool is core = max, keep-alive #f — no worker retired, which is what
;; newFixedThreadPool and newSingleThreadExecutor are (single-thread submission
;; ORDER depends on it: one worker, forever). Core workers start ON DEMAND, as
;; the JVM's do: a task that arrives while the pool is below core starts one,
;; even with others idle (executor-admit), so a fresh pool's getPoolSize is 0 and
;; prestartCoreThread has a thread to start. They were forked at construction.
;;
;; newCachedThreadPool is core 0, max unbounded, keep-alive 60s — the JVM's own
;; (0, Integer.MAX_VALUE, 60L, SECONDS).
;;
;; WHEN A THREAD IS CREATED is the part worth stating exactly, because the JVM
;; expresses it through a data structure jolt does not have. There, a cached pool
;; hands tasks over a SynchronousQueue, whose offer succeeds only if a worker is
;; already parked in a take; when it fails the executor starts a thread. So the
;; rule is "a task that no idle worker is waiting to accept starts one", and that
;; is what executor-enqueue! tests directly: queue-depth > idle-workers, decided
;; under the queue mutex, so an idle worker cannot have claimed the task between
;; the test and the fork. Tasks still go through the one unbounded queue either
;; way, which is why the test is a depth against a count rather than a handoff.
(define executor-unbounded-workers 2147483647)   ; Integer.MAX_VALUE, as the JVM passes
(define cached-pool-keep-alive-ms 60000)         ; 60L, TimeUnit.SECONDS, as the JVM passes
;; SPEC is (daemon factory), both optional: slots 16 and 17, what the pool's
;; workers are born as. A pool Executors builds with its defaultThreadFactory has
;; non-daemon workers, which is the default; a ForkJoin-style pool's are daemons;
;; and a ThreadFactory the caller passed decides for itself, per worker, through
;; the Thread its newThread answers (executor-spawn-worker!).
(define (make-executor* tag core-n max-n keep-alive-ms cap . spec)
  (let ((self (make-jhost tag
                          (vector #f (box (cons '() '())) (make-mutex) (jolt-make-cv) 0
                                  cap core-n max-n keep-alive-ms 0 0 (jolt-make-cv) 0
                                  '() #f #f
                                  (and (pair? spec) (car spec) #t)
                                  (and (pair? spec) (pair? (cdr spec)) (cadr spec))
                                  '() #f #f 0 #f #f 0
                                  ;; slot 25: the tag of getQueue's view, which
                                  ;; names the work queue's JVM class
                                  "executor-queue-view"
                                  ;; slot 26: the caller's own work queue, when the
                                  ;; pool runs over it (a PriorityBlockingQueue:
                                  ;; executor-own-queue)
                                  #f
                                  ;; slot 27: how many of a ForkJoinPool's workers are
                                  ;; blocked (jolt-managed-wait); #f for any other pool
                                  #f))))
    ;; No thread yet: a worker starts when a task arrives (executor-admit).
    self))
;; newCachedThreadPool, and the CompletableFuture async pool. SPEC as make-executor*.
(define (make-cached-executor . spec)
  (let ((ex (apply make-executor* "executor-service" 0 executor-unbounded-workers cached-pool-keep-alive-ms #f spec)))
    (vector-set! (jhost-state ex) 25 "executor-queue-view-sync")   ; a SynchronousQueue on the JVM
    ex))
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
;; The task-finished bookkeeping shared by both thread-per-task paths.
(define (executor-finish-task! st ibox)
  (executor-task-done! st)
  (jolt-with-mutex (vector-ref st 2)
    (vector-set! st 18 (remq ibox (vector-ref st 18)))
    (vector-set! st 4 (fx- (vector-ref st 4) 1))
    (jolt-cv-wake! (vector-ref st 11))))
;; What such a thread runs: JOB, then FINISH! whether it threw or not.
(define (executor-task-body job finish!)
  (lambda ()
    (jolt-held
      (let ((r (jolt-answer-held (begin (job) '(#t)))))
        (finish!)
        (unless (car r) (raise (cdr r)))))
    jolt-nil))
;; Start JOB on its own virtual thread. Called with the queue mutex RELEASED and
;; the task already counted in st 4, and its interrupt box already in st 18:
;; both under the hold that checked the shutdown flag, so a shutdownNow after the
;; submit returns always finds the task to interrupt, and awaitTermination never
;; reads zero while a task it accepted has not started yet. The count comes off
;; with a guard and not a dynamic-wind, which a fiber's park would run.
(define (executor-start-task-thread! st t)
  (let* ((tst (jhost-state t))
         (ibox (vector-ref tst 4))
         (job (vector-ref tst 0))
         (finish! (lambda () (executor-finish-task! st ibox))))
    (vector-set! tst 0 (executor-task-body job finish!))
    (vector-set! tst 5 #t)
    (guard (e (#t (finish!) (raise e)))
      (start-virtual-thread! t))))
;; Start JOB through FACTORY.newThread, as ThreadPerTaskExecutor.execute does.
;; IBOX is the reservation made under the queue mutex; it becomes the started
;; thread's interrupt box, so shutdownNow sees the task as soon as submit
;; returns. A factory returning nil is a RejectedExecutionException with no
;; message, as ThreadPerTaskExecutor.newThread throws it (JDK 21); the task is
;; released first, so close still terminates.
(define (executor-start-factory-task! st factory ibox job)
  (let ((finish! (lambda () (executor-finish-task! st ibox))))
    (let ((runnable (executor-task-body job finish!)))
      (let ((t (guard (e (#t (finish!) (raise e)))
                 (let ((t (record-method-dispatch factory "newThread" (jolt-list runnable))))
                   (when (jolt-nil? t)
                     (jolt-throw (jolt-host-throwable
                                  "java.util.concurrent.RejectedExecutionException" jolt-nil)))
                   t))))
        ;; an interrupt the factory made before the start still counts, and a thread
        ;; already started (which start refuses below) keeps its own box
        (when (and (jhost? t) (string=? (jhost-tag t) "user-thread"))
          (let ((ts (jhost-state t)))
            (unless (vector-ref ts 5)
              (when (unbox (vector-ref ts 4)) (set-box! ibox #t))
              (vector-set! ts 4 ibox))))
        (guard (e (#t (finish!) (raise e)))
          (record-method-dispatch t "start" jolt-nil))))))
;; The checks ThreadPoolExecutor's constructor makes of the sizes it is given.
(define (executor-check-sizes! core-n max-n keep-alive-ms)
  (when (or (< core-n 0) (<= max-n 0) (< max-n core-n) (< keep-alive-ms 0))
    (throw-jvm 'IllegalArgumentException jolt-nil)))
;; newFixedThreadPool and newSingleThreadExecutor: N workers over a queue without
;; a bound, and a keep-alive of 0, so a worker above a lowered core leaves as soon
;; as it is idle.
(define (make-fixed-executor n args)
  (executor-check-sizes! n n 0)
  (make-executor* "executor-service" n n 0 lbq-unbounded-capacity #f (pool-thread-factory args)))
;; newScheduledThreadPool, newSingleThreadScheduledExecutor and the
;; ScheduledThreadPoolExecutor constructor: N core workers, with the maximum and
;; the keep-alive that constructor passes. The queue has no bound, so the pool
;; stays at core whatever its maximum (executor-schedule-thunk!). The tag adds the
;; three schedule methods.
(define scheduled-pool-keep-alive-ms 10)   ; DEFAULT_KEEPALIVE_MILLIS
(define (make-scheduled-executor n args)
  (executor-check-sizes! n executor-unbounded-workers scheduled-pool-keep-alive-ms)
  (let ((ex (make-executor* "scheduled-executor" n executor-unbounded-workers scheduled-pool-keep-alive-ms
                            lbq-unbounded-capacity #f (pool-thread-factory args))))
    (vector-set! (jhost-state ex) 15 0)
    (vector-set! (jhost-state ex) 23 (rejection-handler-in args))
    ex))
(define (executor-scheduled? self) (vector-ref (jhost-state self) 15))

;; The ThreadFactory argument of an Executors factory or a pool constructor, or
;; #f: anything answering newThread. (A RejectedExecutionHandler in the same
;; position of the other ThreadPoolExecutor overload does not.)
(define (thread-factory-arg x)
  (and (not (jolt-nil? x)) (not (procedure? x))
       (or (iface-method x "newThread" 2)
           (and (jhost? x) (host-method-ref (jhost-tag x) "newThread")))
       x))
(define (thread-factory-in args)
  (let loop ((as args)) (cond ((null? as) #f) ((thread-factory-arg (car as)) => values) (else (loop (cdr as))))))
;; Executors.defaultThreadFactory: threads named pool-N-thread-M, N counted per
;; factory made (process-wide) and M per thread it makes, from 1; non-daemon, at
;; NORM_PRIORITY. A pool given no factory gets one, as every JDK pool does, so
;; its workers carry those names. state #(name next-thread-number), NAME being what
;; stands before the number.
(define default-tf-mu (make-mutex))
(define default-tf-pools 0)
(define (make-naming-factory name) (make-jhost "default-thread-factory" (vector name 1)))
(define (make-default-thread-factory)
  (let ((n (jolt-with-mutex default-tf-mu
             (set! default-tf-pools (+ default-tf-pools 1))
             default-tf-pools)))
    (make-naming-factory (string-append "pool-" (number->string n) "-thread-"))))
(define (default-thread-factory? x) (and (jhost? x) (string=? (jhost-tag x) "default-thread-factory")))
(define (default-tf-next-name! f)
  (let* ((st (jhost-state f))
         (m (jolt-with-mutex default-tf-mu
              (let ((m (vector-ref st 1))) (vector-set! st 1 (+ m 1)) m))))
    (string-append (vector-ref st 0) (number->string m))))
(register-host-methods! "default-thread-factory"
  (list (cons "newThread" (lambda (self r)
          (let ((t (make-jthread r (default-tf-next-name! self))))
            (vector-set! (jhost-state t) 8 #f)     ; daemon off
            (vector-set! (jhost-state t) 9 5)      ; NORM_PRIORITY
            t)))))
;; The ThreadFactory of a JDK pool built with ARGS after its sizes and queue: the
;; one passed, or a fresh defaultThreadFactory. A nil there, factory or handler, is
;; the JVM's NullPointerException.
(define (pool-thread-factory args)
  (when (memq jolt-nil args) (throw-jvm 'NullPointerException jolt-nil))
  (or (thread-factory-in args) (make-default-thread-factory)))

;; The most workers the pool may have now: its maximum, and in a ForkJoinPool one more for
;; each that is blocked, up to the JDK's MAX_CAP.
(define (executor-most-workers st)
  (let ((most (vector-ref st 7)) (blocked (vector-ref st 27)))
    (if blocked (fxmin #x7fff (fx+ most blocked)) most)))
;; Whether there are more than that, because the maximum has gone down. A ForkJoinPool's
;; are left to take tasks, as the JDK leaves them, and to retire once they are idle.
(define (executor-surplus? st)
  (and (not (vector-ref st 27)) (fx>? (vector-ref st 4) (vector-ref st 7))))
;; Claim a worker slot, or answer #f because the pool is at max. Called with the
;; queue mutex HELD, and the slot is claimed BEFORE the fork rather than counted
;; by the new thread on arrival: live-workers is what isTerminated and
;; awaitTermination read, so a count that dipped between the decision and the
;; thread's first instruction would report a pool terminated while a task it
;; accepted was still on its way to a worker. It is also what keeps two
;; concurrent enqueues from both spawning past max.
;;
;; STARTING (st 12) is claimed here too, and dropped on the new worker's first trip
;; through executor-take-job!. It is what keeps the growth rule below from counting
;; a worker that is on its way as a worker that is not coming — see the rule for
;; what that costs when it is missing.
(define (executor-claim-worker! st)
  (and (fx<? (vector-ref st 4) (executor-most-workers st))
       (begin (vector-set! st 4 (fx+ (vector-ref st 4) 1))
              (vector-set! st 12 (fx+ (vector-ref st 12) 1))
              ;; slot 24: the largest the pool has been (getLargestPoolSize)
              (when (fx>? (vector-ref st 4) (vector-ref st 24))
                (vector-set! st 24 (vector-ref st 4)))
              #t)))
;; Fork the thread for a slot already claimed, OUTSIDE the mutex. A fork that
;; fails gives the slot back; whether that is the caller's problem depends on
;; whether anything is left to run the task — with other workers live it waits
;; for one of them, with none it would wait forever, and a submit whose task can
;; never run is a failure the caller has to see (the JVM's own answer to a thread
;; it cannot create is to reject the task, not to queue it silently).
;;
;; FIRST, when given, is an entry (executor-entry) the new worker runs before it goes to the queue
;; (the JVM's addWorker(firstTask)); such a worker was claimed and then taken out
;; of STARTING, since it is not on its way to take a queued task. If its fork
;; fails the task goes to the queue for the workers that are left.
(define (executor-spawn-worker! st . first)
  (define orphan #f)   ; FIRST, for the caller's own queue, which the mutex does not cover
  (guard (e (#t (let ((none-left? (jolt-with-mutex (vector-ref st 2)
                                    (vector-set! st 4 (fx- (vector-ref st 4) 1))
                                    (if (pair? first)
                                        (if (executor-own-queue st)
                                            (set! orphan (car first))
                                            (executor-queue-job! st (car first) 'queue))
                                        (vector-set! st 12 (fx- (vector-ref st 12) 1)))
                                    (jolt-cv-wake! (vector-ref st 11))
                                    (fx=? 0 (vector-ref st 4)))))
                  (when none-left? (raise e))
                  (when (and orphan (eq? 'spawn (executor-add-own! st orphan)))
                    (executor-spawn-worker! st)))))
    ;; A pool with a ThreadFactory hands it the worker, as the JVM's does —
    ;; newThread(worker) — and STARTS the Thread it answers: the worker runs on
    ;; that Thread, so Thread/currentThread in a task is it (its name, daemon
    ;; flag, priority and uncaught-exception handler), and a factory that wraps
    ;; the Runnable it was handed sees its wrapper run. Without a factory, the
    ;; worker is a thread of the pool's own daemon status (a factory answering
    ;; nil gets the same).
    (let* ((worker (lambda ()
                     (executor-worker-loop st (and (pair? first) (car (car first))))
                     jolt-nil))
           (factory (vector-ref st 17))
           ;; the default factory's thread is a plain pool worker under the
           ;; name the factory gives it: no Thread object is needed for that
           (name (and (default-thread-factory? factory) (default-tf-next-name! factory)))
           (t (and factory (not name)
                   (let ((t (jolt-run-program
                              (lambda () (record-method-dispatch factory "newThread" (jolt-list worker))))))
                     (and (not (jolt-nil? t)) t)))))
      (if t
          (jolt-run-program (lambda () (record-method-dispatch t "start" jolt-nil)))
          (fork-runtime-thread (vector-ref st 16)
            (lambda ()
              (when name (jolt-thread-name-set! (get-thread-id) name))
              (guard (e (#t (jolt-thread-uncaught! (current-thread-handle) e
                                                   "Exception in executor task:\n")))
                (worker))))))))

;; A queue entry is (job . task): the thunk a worker runs, and the task as the
;; caller handed it over (the Runnable execute took, or the Future submit
;; answered), which remove, getQueue and shutdownNow match and answer. Carried in
;; the entry rather than a side table keyed by job: a weak eq-hashtable insert and
;; delete per task, and the collector's work on its entries, cost the enqueue-bound
;; benchmark rows a quarter of their time (executors' drain phase, 0.8.32).
(define (executor-entry job task) (cons job task))
(define (executor-entry-is? e task) (eq? (cdr e) task))
;; What execute gave a scheduled pool has the pool's state in place of its task, which is
;; a future that nobody was handed. That costs several times what the rest of such a task
;; does, so it is made when the queue is read, and the entry is its from then on. With the
;; mutex held.
(define (executor-entry-task e)
  (when (vector? (cdr e))
    (let* ((st (cdr e))
           (sf (make-scheduled-future (car e) 0 0 (executor-next-seq! st) st)))
      (set-car! e (lambda () (scheduled-future-run! sf st)))
      (set-cdr! e sf)))
  (cdr e))
;; The task a RejectedExecutionHandler is handed: the caller's own, as the JVM's
;; reject(command) passes it (for submit, the FutureTask it answered). A Future
;; answers .run with the job it stands for, as shutdownNow's do.
(define (executor-entry-rejected e)
  (let ((t (executor-entry-task e)))
    (when (j-future? t) (j-future-runner-set! t (car e)))
    t))
;; A pool over a PriorityBlockingQueue uses the caller's queue itself (slot 26),
;; as the JVM does: its comparator decides the order, over the tasks as the caller
;; handed them over, and getQueue answers it. The other queues hold their order
;; whoever keeps them, so the pool keeps its own (slot 1).
;;
;; The comparator is user code, which may park, so nothing here touches that
;; queue's order under the pool's mutex. An enqueue adds the task first, with the
;; mutex released, and the queue then calls executor-wake-one!, which signals under
;; it, so an offer made straight to the queue wakes a worker too; a worker that
;; sees the queue non-empty under the mutex releases it and polls
;; (executor-poll-own!), and looks again if another got there first. The size is
;; one slot, read without that queue's lock: a worker parks only after reading 0
;; under the mutex, and every add is followed by a signal under it, so no task is
;; left with every worker parked.
(define (executor-own-queue st) (vector-ref st 26))
(define (executor-wake-one! st)
  (jolt-with-mutex (vector-ref st 2)
    (when (fx>? (vector-ref st 9) 0) (jolt-cv-signal-one! (vector-ref st 3)))))
(define (executor-use-queue! st q)
  (vector-set! st 26 q)
  (vector-set! (jhost-state q) 6
               (cons (lambda () (executor-wake-one! st)) (vector-ref (jhost-state q) 6))))
;; The immediate tasks waiting, in whichever queue holds them.
(define (executor-queued st)
  (let ((own (executor-own-queue st)))
    (if own (vector-ref (jhost-state own) 1) (vector-ref st 10))))
;; A worker calls its job in a hold (locks.ss jolt-held). A Runnable's is the program's
;; code; a Future's has its own claim and settling around it.
(define (executor-runnable-job thunk)
  (lambda () (jolt-pass-program (jolt-invoke thunk))))
;; The job a task from that queue stands for: the one a submit's Future was given
;; as it was queued, or the Runnable itself.
(define (executor-task-job task)
  (if (j-future? task)
      (lambda () (j-future-run! task))
      (executor-runnable-job (runnable->thunk task))))
;; The queue's comparator is the program's.
(define (executor-poll-own! st)
  (let ((t (jolt-run-program (lambda () (cd-call (executor-own-queue st) "poll")))))
    (and (not (jolt-nil? t)) (executor-task-job t))))
;; executor-take-job!'s answer for "there is one, poll it outside the mutex"
(define executor-poll-outside (list 'poll-outside))
;; Once the head list has run out, the tail takes its place.
(define (executor-turn-queue! q)
  (when (null? (car q))
    (set-car! q (reverse (cdr q)))
    (set-cdr! q '())))
;; Dequeue, with the mutex held. Callers test queue-depth first.
(define (executor-dequeue! st)
  (let ((q (unbox (vector-ref st 1))))
    (executor-turn-queue! q)
    (let ((out (car q)))
      (set-car! q (cdr out))
      (vector-set! st 10 (fx- (vector-ref st 10) 1))
      (car (car out)))))
;; Park until something changes: a task arrives, the pool shuts down, a delayed
;; task comes due, or (for a worker above core) the keep-alive deadline DL (mono
;; ms, or #f) passes. The idle count is raised before the wait releases the mutex
;; and dropped after it retakes it, so the growth test in executor-enqueue! sees
;; exactly the workers that are available to take a task.
;;
;; ONE LEADER times the delayed head; the rest wait untimed. With every idle worker
;; timing it, a due task woke all of them for the one that takes it — the herd the
;; two conditions above exist to avoid, once per due time. This is the JVM's own
;; DelayedWorkQueue leader/follower: the first idle worker to find the head
;; unclaimed claims it (st 14 holds its token) and waits until the head is due;
;; every later one, seeing a leader, waits for a signal. The claim is released on
;; the way out ONLY IF IT IS STILL THIS WORKER'S — a schedule that landed an
;; earlier head demoted the leader (executor-delayed-add!) and signalled a
;; replacement, and that replacement's claim must not be cleared by the stale
;; leader waking on the deadline it was timing.
;;
;; enter! and leave! are the two ends of the wait, for the worker that parks between
;; them (executor-park-for-job!); enter! answers (claim . deadline), either #f.
(define (executor-idle-enter! st dl)
  (let* ((head (executor-delayed-head st))
         (token (and head (not (vector-ref st 14)) (list 'lead)))
         (wake (cond ((not token) dl)
                     ((and dl (< dl (sf-due head))) dl)
                     (else (sf-due head)))))
    (when token (vector-set! st 14 token))
    (vector-set! st 9 (fx+ (vector-ref st 9) 1))
    (cons token wake)))
(define (executor-idle-leave! st idle)
  (vector-set! st 9 (fx- (vector-ref st 9) 1))
  (when (and (car idle) (eq? (vector-ref st 14) (car idle))) (vector-set! st 14 #f)))
(define (executor-idle-wait! st dl)
  (let ((idle (executor-idle-enter! st dl)))
    (if (cdr idle)
        (jolt-condition-wait (vector-ref st 3) (vector-ref st 2) (jolt-deadline->timeout (cdr idle)))
        (jolt-condition-wait (vector-ref st 3) (vector-ref st 2)))
    (executor-idle-leave! st idle)))
;; With the mutex held, by a worker leaving the idle set for a job or for good: if
;; delayed tasks remain with nobody timing the head, hand the timed wait to one
;; parked worker. The signalled worker re-polls, finds the head unclaimed and
;; claims it; signalling with nobody parked would be a wake nobody hears, and the
;; next worker to finish its job claims the head on its own way through
;; executor-take-job!.
(define (executor-lead-handoff! st)
  (when (and (pair? (vector-ref st 13)) (not (vector-ref st 14)) (fx>? (vector-ref st 9) 0))
    (jolt-cv-signal-one! (vector-ref st 3))))
;; Leave the pool: drop out of the live count and announce it, since
;; awaitTermination waits on exactly this reaching zero. Answers #f, the "no job,
;; you are done" answer executor-take-job! returns.
;;
;; UNDER THE SAME MUTEX HOLD AS THE DECISION TO GO, which is the whole reason it
;; is a procedure and not two lines in the worker loop. Released in between, the
;; count says a worker is live for a moment after it has stopped taking work, and
;; an enqueue in that moment reads it and declines to grow — with max reached it
;; declines for good, and the task waits for a worker that has already left. A TPE
;; of (0, 1, 0ms) strands a task that way on the first idle gap. Deciding and
;; decrementing under one hold makes the two orders the only two: an enqueue
;; before it sees this worker idle and waiting (and needs no new one, because the
;; wake sends it back to the queue), one after sees the count without it.
(define (executor-worker-exit! st)
  (vector-set! st 4 (fx- (vector-ref st 4) 1))
  (executor-lead-handoff! st)
  ;; One above a lowered maximum leaves with tasks waiting, and the signal that woke it may
  ;; have been for one of them: a worker that stays has to hear it.
  (when (and (fx>? (executor-queued st) 0) (fx>? (vector-ref st 9) 0))
    (jolt-cv-signal-one! (vector-ref st 3)))
  ;; Announced on term-cond only, and only to a waiter that can care: what
  ;; awaitTermination waits for is live 0 with the pool shut down, so a keep-alive
  ;; retirement in a RUNNING pool wakes nobody at all. (isTerminated polls.)
  (when (or (vector-ref st 0) (fx=? 0 (vector-ref st 4)))
    (jolt-cv-wake! (vector-ref st 11)))
  #f)
;; Does an idle worker's keep-alive count: is the pool above core, or
;; allowCoreThreadTimeOut on?
(define (executor-worker-timed? st)
  (and (vector-ref st 8) (or (vector-ref st 19) (fx>? (vector-ref st 4) (vector-ref st 6)))))
;; IDLE, or the one that starts here. A shorter keep-alive set meanwhile counts from now, and
;; a longer one for the next time this worker is idle, as the JDK wakes its workers for the
;; first only.
(define (executor-idle-since st idle)
  (let ((ms (vector-ref st 8)))
    (cond ((and idle (eqv? ms (car idle))) idle)
          (else (cons ms (if (and idle (> ms (car idle))) (cdr idle) (mono-deadline ms)))))))
;; The next task for this worker, or #f meaning it has exited — because the pool
;; is shut down and drained, because this worker is above core and has been idle for
;; keep-alive, or because the maximum has gone below the count. Runs with the mutex held.
;; Only the last of the three exits with tasks queued, and other workers are left then,
;; so no task is left with nobody to run it. Drained means BOTH
;; queues: a delayed one-shot still runs after shutdown (the JVM's default
;; executeExistingDelayedTasksAfterShutdownPolicy), so a worker waits out its
;; delay rather than leaving it behind; shutdown has already dropped the periodic
;; tasks, which are the ones that would otherwise keep the pool alive forever.
;;
;; The keep-alive deadline is absolute and survives the loop, so a broadcast that
;; woke every idle worker for one task resumes the losers waiting for what is LEFT
;; of their keep-alive rather than restarting it — the same reason Thread.join and
;; the waits above carry deadlines rather than durations. IDLE is that deadline with the
;; keep-alive in force, (ms . deadline), or #f.
;;
;; A thread waits in here and looks again. A fiber cannot, with the mutex held: its
;; PARK! takes the deadline to wait until and the IDLE to come back with, and answers
;; for it.
(define (executor-take-job! st idle park!)
  (let poll ((idle idle) (spun? #f))
    (define (wait until idle)
      (cond (park! (park! until idle))
            ;; the spin gives the mutex up, so everything is asked again after it;
            ;; keep spinning enabled if work appeared during the spin (even if
            ;; another worker took it before we re-locked) so contended bursts
            ;; don't thrash into pthread_cond_wait.
            ((and (not spun?) (executor-idle-spin! st))
             => (lambda (res) (poll idle (not (eq? res 'found)))))
            (else (executor-idle-wait! st until) (poll idle #f))))
    (cond ((or (executor-stopping? st) (executor-surplus? st))    ; shutdownNow: take nothing
           (executor-worker-exit! st))
          ((fx>? (executor-queued st) 0)
           (if (executor-own-queue st)
               executor-poll-outside
               (begin (executor-lead-handoff! st) (executor-dequeue! st))))
          ((executor-delayed-due? st)                      ; the head's time has come
           (let ((sf (executor-delayed-pop! st)))
             (executor-lead-handoff! st)
             (lambda () (scheduled-future-run! sf st))))
          ((and (vector-ref st 0) (null? (vector-ref st 13)))
           (executor-worker-exit! st))                     ; shutdown + drained
          ;; The last worker stays past its keep-alive while a delayed task waits,
          ;; since no other is there to time it (the JVM's getTask: wc > 1 || the
          ;; queue is empty).
          ((executor-worker-timed? st)
           (let* ((idle (executor-idle-since st idle)) (due? (mono-due? (cdr idle))))
             (if (and due? (or (null? (vector-ref st 13)) (fx>? (vector-ref st 4) 1)))
                 (executor-worker-exit! st)                ; idle past keep-alive
                 (wait (and (not due?) (cdr idle)) idle))))
          (else (wait #f #f)))))
;; executor-take-job! for a worker that is a virtual thread, as a ThreadFactory's may
;; be. It parks as any fiber does (locks.ss jolt-lock-wait): registered and counted
;; idle under the mutex, switched out once that is released, and looking again when it
;; is resumed, by a signal, by the shutdown, or at its own deadline.
;;
;; A fiber parks in no hold either (rt.ss jolt-held), so the worker's is let go for the
;; wait, and taken back under the same mutex hold that takes the job.
(define (executor-park-for-job! st arrived!)
  (let ((f (jolt-current-fiber)) (mu (vector-ref st 2)) (cv (vector-ref st 3))
        (held (jolt-locks-held)) (wait #f) (timer #f) (keep #f))
    (define (back!)
      (when timer (jolt-timer-cancel! timer) (set! timer #f))
      (when wait (executor-idle-leave! st wait) (set! wait #f)))
    (define (park! until idle)
      (set! keep idle)
      (set! wait (executor-idle-enter! st until))
      (when (cdr wait)
        (jolt-fiber-wstate-set! f 'TIMED_WAITING)
        (set! timer (jolt-timer-at! (cdr wait)
                                    (lambda () (jolt-with-mutex mu (jolt-cv-wake-fiber! cv f))))))
      (jolt-cv-register! cv f)
      (jolt-fiber-state-set! f 'parked)
      jolt-lock-parked)
    (set-virtual-register! 7 (jolt-count-unheld held))
    (let ((job (jolt-lock-wait/abandon mu
                 (case-lambda
                   ;; abandoned: a signal this worker has had is another's now
                   ((_) (jolt-with-mutex mu
                          (if (memq f (jolt-cv-fibers cv))
                              (jolt-cv-unregister! cv f)
                              (jolt-cv-signal-one! cv))
                          (back!)))
                   (()
                    (arrived!)
                    (back!)
                    (let ((r (executor-take-job! st keep park!)))
                      (unless (eq? r jolt-lock-parked) (set-virtual-register! 7 (fx+ held 1)))
                      r)))
                 #t)))
      (set-virtual-register! 7 held)
      job)))
;; Before an untimed park, a short spin with the mutex RELEASED, watching the queue
;; depth and the shutdown flag: a burst of tasks (a fan-out, a submit/get loop)
;; refills the queue within microseconds, and a worker that is still spinning takes
;; the next task without the condition's wake, which costs the waker a signal and
;; this thread a kernel wake and a reschedule. The JVM's cached pool hands over
;; through a SynchronousQueue, which spins before it parks for the same reason.
;;
;; The spinner counts as IDLE (st 9), so the growth rule in executor-enqueue! sees
;; it as a taker and forks no worker for a task it is about to take. An enqueue's
;; signal finds no thread parked in the condition on its account (the condition's
;; own count is of parked threads), so a lone spinner costs the enqueue nothing; with
;; others parked, one of them may also wake, find the task taken, and park again,
;; which is the spurious wake every waiter here already re-checks for. The depth is
;; read without the mutex, as a hint: whatever it says, the caller re-polls under
;; the mutex. Called and returning with the mutex HELD.
;;
;; NOT while delayed tasks are pending (a scheduled pool's st 13), and a schedule
;; landing during the spin ends it. An idle worker is what times the delayed head
;; (executor-idle-wait!'s leader), and executor-lead-handoff! / a schedule signal
;; the condition for one when the idle count says one is parked: a spinner in
;; that count is not parked, so the signal reached nobody and the head went
;; untimed — periodic tasks skipped runs and missed their cancellation at
;; shutdown (the corpus's scheduleAtFixedRate rows). Answers whether it span.
;;
;; The caller asks everything again under the mutex. An enqueue between the spin's last
;; look and the lock counted this worker idle, so it neither grew the pool nor reached a
;; parked waiter, and parking now would strand its task; and a maximum, a core size or a
;; keep-alive lowered meanwhile woke only those that were parked.
(define (executor-idle-spin! st)
  (and (null? (vector-ref st 13))
       (not (jolt-current-fiber))
       (let ((mu (vector-ref st 2))
             (ready? (lambda () (or (fx>? (executor-queued st) 0) (vector-ref st 0)
                                    (pair? (vector-ref st 13))))))
         (vector-set! st 9 (fx+ (vector-ref st 9) 1))
         (jolt-unlock! mu)
         (let ((found? (task-spin-until ready?)))
           (jolt-lock! mu)
           (vector-set! st 9 (fx- (vector-ref st 9) 1))
           (if (or found? (ready?)) 'found #t)))))
;; A worker that dies must not take the pool's accounting with it. Everything a
;; TASK can throw is already caught at the task (submit's future keeps it, execute
;; reports it), so reaching this handler means the queue mechanics threw — which
;; nothing in them does today. Unhandled, it would leave live-workers counting a
;; thread that is gone: isTerminated would never answer true and awaitTermination
;; would wait out its whole deadline on a pool that is finished. The bookkeeping
;; here is the same one a retiring worker does, and the next enqueue replaces the
;; worker for free, because a live count below max with a task waiting is exactly
;; what the growth rule starts one on (the JVM replaces an abruptly-dead worker
;; too, for the same reason).
(define (executor-worker-loop st first)
  ;; STARTING (st 12) is this worker's from the claim until it first reaches the
  ;; queue. The flag lives out here so the guard can give the count back for a
  ;; worker that dies before it ever arrives: a LEAKED start is worse than the
  ;; over-spawn it prevents, because the growth rule would then read a taker that
  ;; is never coming and decline to grow for good — a pool that strands the task
  ;; instead of one that runs it on a thread too many.
  ;; Slot 18 lists the live workers' interrupt boxes, so shutdownNow can
  ;; interrupt the tasks they are running, as the JVM's does. A virtual thread's park
  ;; in one of them is not the worker's end (values.ss jolt-finally-in).
  (let ((box (current-interrupt-box)) (fj? (and (vector-ref st 27) (not (jolt-current-fiber)))))
    (jolt-held
      (jolt-with-mutex (vector-ref st 2) (vector-set! st 18 (cons box (vector-ref st 18))))
      (when fj? (fj-worker st))
      (dynamic-wind
        jolt-finally-in
        (lambda () (executor-worker-loop* st first))
        (lambda ()
          (when fj? (fj-worker #f))
          (jolt-with-mutex (vector-ref st 2) (vector-set! st 18 (remq box (vector-ref st 18)))))))))
(define (executor-worker-loop* st first)
  ;; a worker started with a task of its own is not in STARTING (executor-spawn-worker!)
  (let ((arriving? (not first)))
    (define (arrived!)
      (when arriving?
        (set! arriving? #f)
        (vector-set! st 12 (fx- (vector-ref st 12) 1))))
    ;; A worker that ends ABRUPTLY — an executed task threw — gives its slot
    ;; back and, unless the pool is stopping, starts its replacement, as the
    ;; JVM's processWorkerExit does; then the throw goes on to end this thread,
    ;; where its uncaught-exception handler sees it (executor-spawn-worker!).
    (define (work first)
      (when first
        (unless (executor-stopping? st) (set-box! (current-interrupt-box) #f))
        (first)
        (jolt-fiber-check-killed!)
        (executor-task-done! st))
      (let loop ()
        ;; Out of STARTING and into whatever executor-take-job! decides,
        ;; under that ONE hold: this worker leaves it either running the
        ;; job it dequeues or counted in idle-workers by
        ;; executor-idle-enter!, and is never absent from all three.
        (let* ((next (if (jolt-current-fiber)
                         (executor-park-for-job! st arrived!)
                         (jolt-with-mutex (vector-ref st 2)
                           (arrived!)
                           (executor-take-job! st #f #f))))
               (own? (eq? next executor-poll-outside))
               (job (if own? (executor-poll-own! st) next)))
          ;; the JVM's runWorker clears the worker's interrupt before each task
          ;; (unless the pool is stopping), so a cancel(true) that reached the
          ;; last task is not carried into the next one
          (cond (job
                 (unless (executor-stopping? st) (set-box! (current-interrupt-box) #f))
                 (job)
                 (jolt-fiber-check-killed!)
                 (executor-task-done! st)
                 (loop))
                (own? (loop))))))   ; another worker took it
    (let run ((first first))
      (let ((r (jolt-answer-held (begin (work first) '(#t)))))
        (unless (car r)
          (executor-task-done! st)
          (cond
            ;; What a scheduled pool's task throws is in its future, which execute hands
            ;; to nobody, and the worker goes on.
            ((and (vector-ref st 15) (not (jolt-fiber-dying-of? (cdr r)))) (run #f))
            (else
             (when (jolt-with-mutex (vector-ref st 2)
                     (arrived!) (executor-worker-exit! st)
                     (and (not (executor-stopping? st))
                          (executor-claim-worker! st)))
               (executor-spawn-worker! st))
             (raise (cdr r)))))))))

;; shutdown: stop accepting, let what is queued drain — the delayed one-shots
;; included, which the workers wait out (executor-take-job!). The periodic tasks
;; are cancelled and dropped here, as ScheduledThreadPoolExecutor.onShutdown does
;; under its default policies, and so are the entries a cancel already settled:
;; the JVM leaves a cancelled entry in the queue until then (removeOnCancel is off
;; by default), and a pool that waited out a cancelled task's whole delay before
;; it could terminate would be waiting for nothing.
(define (executor-shutdown! st)
  (vector-set! st 0 #t)
  (jolt-with-mutex (vector-ref st 2)
    (when (vector-ref st 15)
      (let ((q (unbox (vector-ref st 1))) (delayed (vector-ref st 13)))
        (define (cancel-periodic! sf) (when (sf-periodic? sf) (j-future-cancel! sf)))
        (for-each cancel-periodic! delayed)
        (vector-set! st 13 (filter (lambda (sf) (not (sf-settled? sf))) delayed))
        ;; one that came due while the workers were busy; its turn skips it
        (for-each (lambda (e) (when (scheduled-future? (cdr e)) (cancel-periodic! (cdr e))))
                  (append (car q) (cdr q)))))
    (jolt-cv-wake! (vector-ref st 3))       ; every idle worker: leave, or re-time the head
    (jolt-cv-wake! (vector-ref st 11))))    ; awaitTermination: re-read the flag

;; shutdownNow: stop accepting AND drop what is queued, answering the dropped
;; tasks in queue order — which is the whole difference between the two methods and
;; the whole point of this one. It used to set the flag, answer an empty vector, and
;; leave the queue to drain, so the method that exists to say "do not run the rest"
;; ran the rest: a caller shutting a pool down hard because its work had become
;; irrelevant (a cancelled request, a failing import) got every queued task
;; executed anyway, and an empty list claiming nothing had been pending.
;;
;; A dropped task's Future never completes, so a .get on it waits forever. That is
;; the JVM's behaviour too — the tasks it hands back are the pending FutureTasks
;; themselves, and nothing runs them unless the caller does — which is why they are
;; returned rather than discarded. They come back as the caller handed them over,
;; as the JVM's do: the Runnable execute took, and for submit the Future it
;; answered, whose .run runs the task on the caller's thread (j-future-runners).
;; A scheduled pool's are its futures, neither cancelled nor done, as the JVM's are.
;;
;; The other half of shutdownNow, interrupting the tasks already running, is in
;; executor-shutdown-now! below: each worker registers its interrupt box.
(define (executor-drain-queue! st)
  (let ((q (unbox (vector-ref st 1))) (tasks (executor-queued-tasks st)))
    (define (keep-job! e)
      (let ((task (executor-entry-task e)))
        (when (j-future? task) (j-future-runner-set! task (car e)))))
    (for-each keep-job! (car q))
    (for-each keep-job! (cdr q))
    (set-car! q '())
    (set-cdr! q '())
    (vector-set! st 10 0)
    (vector-set! st 13 '())
    tasks))
;; Slot 20: STOP, which only shutdownNow reaches — the state in which a worker
;; keeps its interrupt rather than having it cleared before a task.
(define (executor-stopping? st) (vector-ref st 20))
;; Slot 21: the tasks the workers have finished, normally or not, which is
;; ThreadPoolExecutor's completedTaskCount. Counted without the queue mutex, by
;; a CAS retried until it lands (vector-cas! may fail spuriously on arm64).
(define (executor-task-done! st)
  (let loop ()
    (let ((n (vector-ref st 21)))
      (unless (vector-cas! st 21 n (fx+ n 1)) (loop)))))
(define (executor-shutdown-now! st)
  ;; STOP, and the queue drained, under ONE hold of the queue mutex, and the
  ;; workers interrupted only after it. A worker takes its next task under that
  ;; same mutex and takes none once it reads STOP (executor-take-job!), which is
  ;; the JVM's getTask; so no queued task can slip past the drain and run. The
  ;; interrupt used to come first: a worker it woke could take the mutex ahead
  ;; of the drain and run what was queued, and shutdownNow handed back nothing
  ;; for tasks that had run anyway (unit row executor-shutdown, seen on CI).
  (let* ((boxes #f)
         (dropped (jolt-with-mutex (vector-ref st 2)
                    (vector-set! st 0 #t)
                    (vector-set! st 20 #t)
                    (let ((jobs (executor-drain-queue! st)))
                      (set! boxes (vector-ref st 18))
                      (jolt-cv-wake! (vector-ref st 3))
                      (jolt-cv-wake! (vector-ref st 11))
                      jobs)))
         ;; the caller's own queue is drained outside the mutex, after STOP: a
         ;; worker already on its way to poll it may still take one task, as one
         ;; past the JVM's getTask check may, and runs it interrupted
         (dropped (if (executor-own-queue st)
                      (let ((out (make-arraylist '())))
                        (cd-call (executor-own-queue st) "drainTo" out)
                        (append (al->list out) dropped))
                      dropped)))
    ;; ...then interrupt what is running: each worker's flag, then a poke at
    ;; whatever interruptible wait it is in (the protocol Thread.interrupt uses).
    ;; A task in Thread/sleep or a deref is thrown out with InterruptedException,
    ;; and one that polls Thread/interrupted sees it; the worker then finds the
    ;; pool stopped and exits.
    (for-each (lambda (b) (set-box! b #t) (jolt-interrupt-wake-waits! b)) boxes)
    (cond ((vector-ref st 27)     ; a ForkJoinPool cancels what it drops, and hands none back
           (for-each (lambda (t) (when (j-future? t) (j-future-cancel! t))) dropped)
           (jolt-vector))
          (else (apply jolt-vector dropped)))))

;; Is the thrown X the InterruptedException of a wait?
(define (interrupted-exception? x)
  (let ((v (jolt-unwrap-throw x)))
    (and (jolt-ex-info-record? v)
         (equal? (jolt-ex-info-record-class-name v) "java.lang.InterruptedException"))))
;; The wait awaitTermination and close share. DEADLINE #f waits for as long as it
;; takes, which is what close does.
(define (executor-await-termination st deadline)
  (jolt-cv-await-settled "ExecutorService.awaitTermination"
                         (vector-ref st 2) (vector-ref st 11) deadline
    (lambda (timed-out?)
      (cond ((executor-workers-gone? st) #t)
            (timed-out? #f)
            (else jolt-cv-again)))))
;; Under the queue mutex: shut down, and the last worker has left?
(define (executor-workers-gone? st) (and (vector-ref st 0) (fx=? 0 (vector-ref st 4))))

;; A submit or execute after shutdown is REJECTED, as on the JVM, whose default
;; handler is AbortPolicy. jolt used to accept it and queue it, which is a promise
;; the pool cannot keep: the workers leave as soon as the queue they are draining
;; runs dry, so the task ran only if one happened to still be there, and otherwise
;; sat in the queue for good — with a Future whose .get waits forever and an
;; isTerminated that answers false about a pool with nothing left to run it. A
;; throw at the submit says the same thing the JVM says, at the only point where
;; the caller can still do something about it.
;;
;; Decided under the queue mutex, which is what makes the answer honest either way:
;; shutdown sets the flag and then takes this mutex, so a task that gets in ahead of
;; the flag is enqueued with a worker still live, and a worker drains the queue
;; before it leaves (executor-take-job! reads the depth before it reads the flag).
;; Checked outside, the window between reading the flag and enqueueing is exactly
;; the one where the task can be both accepted and abandoned.
;; A pool whose work queue has a capacity (slot 5: what an ArrayBlockingQueue or a
;; LinkedBlockingQueue holds, 0 for a SynchronousQueue) admits a task the way the
;; JVM's execute does: into the queue while it has room, else onto a new thread
;; while the pool is below its maximum, else to the rejection handler. So over a
;; queue without a bound the pool never grows past core, whatever its maximum.
;; Called under the queue mutex, before the task is queued. Answers queue, spawn
;; (the slot is already claimed), full, or default: for a pool that hands its tasks
;; over (slot 5 #f: a cached pool, a ForkJoinPool), which grows by the rule in
;; executor-queue-job!, and for the caller's own queue (executor-add-own!).
;;
;; "Room" counts only the tasks no taker is on its way to: a queued task an idle
;; or starting worker will take is the JVM's handoff, not an occupied slot. So a
;; SynchronousQueue, capacity 0, accepts a task exactly when a worker is free to
;; take it. A pool whose workers have all gone (core 0) still gets one for a task
;; it queues, as the JVM's recheck after the offer starts one.
(define (executor-admit st)
  (let ((cap (vector-ref st 5)))
    (cond
      ;; below core: a task starts a core worker whoever is idle, as execute()
      ;; does on the JVM
      ((and (fx<? (vector-ref st 4) (vector-ref st 6)) (executor-claim-worker! st)) 'direct)
      ((or (not cap) (executor-own-queue st)) 'default)
      (else
        (let ((waiting (fx- (fx+ (vector-ref st 10) 1) (fx+ (vector-ref st 9) (vector-ref st 12)))))
          (cond ((fx<=? waiting cap)
                 (if (and (fx=? 0 (vector-ref st 4)) (executor-claim-worker! st)) 'spawn 'queue))
                ((executor-claim-worker! st) 'direct)
                (else 'full)))))))
;; A task the pool cannot take goes to its RejectedExecutionHandler (slot 23),
;; or, with none set, to the JVM's default AbortPolicy. Called with the mutex
;; released. JOB is the caller's task (executor-entry-rejected).
(define (executor-rejected-throw job ex)
  (jolt-throw (jolt-host-throwable
               "java.util.concurrent.RejectedExecutionException"
               (string-append "Task " (java-string-of job) " rejected from " (executor-to-string ex)))))
(define (executor-reject-to-handler! self job)
  (let ((h (vector-ref (jhost-state self) 23)))
    (if h
        (record-method-dispatch h "rejectedExecution" (list->cseq (list job self)))
        (executor-rejected-throw job self))))
;; A task given to a pool that has shut down: its handler's, or AbortPolicy.
(define (executor-reject-shut! self job)
  (executor-reject-to-handler! self job))
;; Queue ENTRY (executor-entry), under the queue mutex, and answer spawn when a
;; worker has to be forked for it (outside the mutex) or #f. ADMIT is
;; executor-admit's answer.
(define (executor-queue-job! st entry admit)
  (let ((q (unbox (vector-ref st 1))))
    (set-cdr! q (cons entry (cdr q))))
  (vector-set! st 10 (fx+ (vector-ref st 10) 1))
  ;; One task, one taker: signal a single parked worker, and
  ;; none at all when none is parked — a worker that is running
  ;; or waiting on this mutex re-reads the queue before it
  ;; parks, under this same hold, so there is no wake for it to
  ;; miss.
  (when (fx>? (vector-ref st 9) 0)
    (jolt-cv-signal-one! (vector-ref st 3)))
  ;; Grow if this task has no worker to take it — one parked in
  ;; idle-wait, or one already forked and on its way to the queue.
  ;;
  ;; STARTING (st 12) belongs in that count for the reason the herd
  ;; did (see the two conditions, above): a worker slow to ARRIVE
  ;; also looks like a worker that is not coming. Counting only the
  ;; parked ones, a fork that has not landed yet is invisible, so on
  ;; a contended machine every submit inside that window forked
  ;; another worker — and each one lengthened the window by
  ;; contending for this mutex, which forked more still. A
  ;; SEQUENTIAL submit/get loop, concurrency one throughout, took
  ;; ~20 threads that way (one per task, all the work on the first
  ;; of them) where it needs one; jolt-jml has the measurements.
  ;; A starting worker is a taker, so counting it costs no
  ;; legitimate growth: a burst that really does need n workers
  ;; keeps depth ahead of idle+starting and still grows to n.
  ;;
  ;; This is Go's rule. Its scheduler counts the threads that are
  ;; on their way to look for work (sched.nmspinning) and wakep()
  ;; declines to start another while one exists — added there for
  ;; the same symptom, "lots of unnecessary thread wake ups". The
  ;; JVM does NOT do this: a SynchronousQueue offer succeeds only
  ;; against a worker already parked in take, so a cached pool
  ;; there counts parked workers exactly as this rule used to, and
  ;; ThreadPoolExecutor's own javadoc grants that direct handoffs
  ;; "admit the possibility of unbounded thread growth". So this
  ;; is jolt being tighter than the JVM, not catching up to it.
  ;;
  ;; Go carries one more rule that this does not need: the last
  ;; spinner to find work must wake a replacement. Go compares
  ;; against "is there ANY spinner", because a spinner scans every
  ;; queue and can absorb arbitrary work, so the invariant needs
  ;; re-establishing by hand. The comparison here is against the
  ;; COUNT of takers and each queued task needs its own, so it
  ;; maintains itself: idle+starting >= depth already means one
  ;; taker per queued task, and a worker cannot park while work is
  ;; queued (executor-take-job! re-reads the depth under this same
  ;; mutex before it waits).
  ;;
  ;; A bounded queue has already decided (executor-admit).
  (case admit
    ((spawn) 'spawn)
    ((queue) #f)
    (else
     (if (and (fx>? (vector-ref st 10)
                    (fx+ (vector-ref st 9) (vector-ref st 12)))
              (executor-claim-worker! st))
         'spawn
         #f))))
;; Add ENTRY's task to the caller's own queue, with the mutex released; the queue
;; signals a worker for it (executor-wake-one!). Answers shut when the pool has shut down,
;; spawn when a worker has to be forked (one only when there is none: that queue is
;; unbounded, so as on the JVM the pool does not grow past core over it), or #f.
(define (executor-add-own! st entry)
  (cd-call (executor-own-queue st) "offer" (executor-entry-rejected entry))
  (jolt-with-mutex (vector-ref st 2)
    (cond ((vector-ref st 0) 'shut)
          (else (and (fx=? 0 (vector-ref st 4)) (executor-claim-worker! st) 'spawn)))))
;; A shutdown between the two takes the task back and rejects it, unless a worker
;; already has it: the recheck in the JVM's execute.
(define (executor-enqueue-own! self st entry)
  (case (executor-add-own! st entry)
    ((spawn) (executor-spawn-worker! st))
    ((shut) (when (jolt-truthy? (cd-call (executor-own-queue st) "remove" (executor-entry-task entry)))
              (executor-reject-to-handler! self (executor-entry-task entry))))
    (else (void))))
;; ORIG, when given, is the caller's task JOB runs (the Runnable execute took,
;; or the Future submit answers): slot 25 maps the queued job to it, so remove
;; and getQueue see the caller's object rather than jolt's wrapper.
(define (executor-enqueue! self job* . orig)
  (let* ((st (jhost-state self))
         (job (carry-load-record job*))
         (entry (executor-entry job (if (pair? orig) (car orig) job)))
         (factory (and (vector-ref st 22) (vector-ref st 17)))
         (vt (and (vector-ref st 22) (not factory) (unstarted-virtual-thread job "")))
         (ibox (and factory (box #f)))
         (action (jolt-with-mutex (vector-ref st 2)
                   (cond
                     ((vector-ref st 0) 'reject)
                     (vt
                      (vector-set! st 4 (fx+ (vector-ref st 4) 1))
                      (vector-set! st 18 (cons (vector-ref (jhost-state vt) 4) (vector-ref st 18)))
                      'thread)
                     (factory
                      (vector-set! st 4 (fx+ (vector-ref st 4) 1))
                      (vector-set! st 18 (cons ibox (vector-ref st 18)))
                      'factory-thread)
                     (else
                      (let ((admit (executor-admit st)))
                        (cond ((eq? admit 'full) 'full)
                              ;; a worker of its own: not queued, and not a taker
                              ;; for what is (executor-spawn-worker!)
                              ((eq? admit 'direct)
                               (vector-set! st 12 (fx- (vector-ref st 12) 1))
                               'direct)
                              ((executor-own-queue st) 'own)
                              (else (executor-queue-job! st entry admit)))))))))
    ;; Both of these happen with the mutex RELEASED: a fork takes ~80us and the
    ;; queue cannot be shut for that long, and a throw has no business unwinding
    ;; through a lock region it does not need to hold.
    (case action
      ((spawn) (executor-spawn-worker! st))
      ((direct) (executor-spawn-worker! st entry))
      ((own) (executor-enqueue-own! self st entry))
      ((thread) (executor-start-task-thread! st vt))
      ((factory-thread) (executor-start-factory-task! st factory ibox job))
      ((reject) (executor-reject-shut! self (executor-entry-rejected entry)))
      ((full) (executor-reject-to-handler! self (executor-entry-rejected entry)))
      (else (void)))))
(let ((single (lambda args (make-fixed-executor 1 args)))
      (fixed  (lambda (n . args) (make-fixed-executor (jnum->exact n) args)))
      ;; newSingleThreadScheduledExecutor's class is a private delegating wrapper
      ;; on the JVM, which jolt does not model: it reports the pool it wraps, as
      ;; newSingleThreadExecutor does.
      (scheduled-single (lambda args (make-scheduled-executor 1 args)))
      (scheduled-fixed  (lambda (n . args) (make-scheduled-executor (jnum->exact n) args)))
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
      (stealing (case-lambda
                  (() (make-forkjoin-pool (jolt-available-processors) #f fj-default-keep-alive-ms))
                  ((n) (make-forkjoin-pool n #f fj-default-keep-alive-ms)))))
  (for-each (lambda (nm) (register-class-statics! nm
              (list (cons "newSingleThreadExecutor" single)
                    (cons "newSingleThreadScheduledExecutor" scheduled-single)
                    (cons "newFixedThreadPool" fixed) (cons "newScheduledThreadPool" scheduled-fixed)
                    (cons "newVirtualThreadPerTaskExecutor" vcached)
                    (cons "newThreadPerTaskExecutor" tpt)
                    (cons "newCachedThreadPool" cached) (cons "newWorkStealingPool" stealing)
                    (cons "defaultThreadFactory" make-default-thread-factory)
                    ;; the JDK's subclass only adds security-manager context, which
                    ;; jolt has none of
                    (cons "privilegedThreadFactory" make-default-thread-factory))))
            '("Executors" "java.util.concurrent.Executors")))
;; submit, as a named procedure: invokeAll and invokeAny below are defined in
;; terms of it, exactly as the JVM's AbstractExecutorService defines them.
;; A task runs under the bindings of the thread that runs it, as on the JVM:
;; ExecutorService conveys nothing (future, send, pmap and core.async do, each
;; restoring a snapshot). A worker starts with none, but a ThreadFactory's thread
;; may have bound some around the worker, and a task its caller runs
;; (CallerRunsPolicy) sees the caller's.
;;
;; submit(task), and submit(runnable, result), whose Future answers RESULT once
;; the task has run.
(define executor-submit
  (case-lambda
    ((self task) (executor-submit-thunk self (executor-task-thunk task)))
    ((self task result)
     (let ((run (executor-task-thunk (jolt-checkcast "java.lang.Runnable" task))))
       (executor-submit-thunk self (lambda () (jolt-invoke run) result))))))
(define (executor-task-thunk task)
  (when (jolt-nil? task) (throw-jvm 'NullPointerException jolt-nil))
  (runnable->thunk task))
(define (executor-submit-thunk self thunk)
  (if (executor-scheduled? self)
      (executor-schedule-thunk! self thunk 0 0)
      (let ((fut (make-j-future)))
        (executor-run-future! self fut thunk)
        fut)))
(define (executor-run-future! self fut thunk)
  (let ((job (lambda () (j-future-complete! fut thunk))))
    (if (executor-scheduled? self)
        (executor-schedule-unseen! self job)
        (executor-enqueue! self job fut))))
(define (executor-task-list tasks)
  (when (jolt-nil? tasks) (throw-jvm 'NullPointerException jolt-nil))
  (let ((s (jolt-seq tasks))) (if (jolt-nil? s) '() (seq->list s))))
;; invokeAll: run every task and wait for them all -> their futures, in the tasks' order. A
;; task that threw is done, and what it threw is its future's to raise. Whatever ends the
;; call early cancels every task of it, as the JDK's cancelAll does: a task that is nil or
;; refused, an interrupt of the wait. WHO is the wait's (jolt-cv-await-settled).
;;
;; Without a deadline a task is submitted as the collection's iterator comes to it. With
;; one, for the whole call and not for each task, they are read first, and what has not
;; been submitted or has not finished by then is cancelled.
(define (executor-invoke-all self tasks deadline who)
  (when (jolt-nil? tasks) (throw-jvm 'NullPointerException jolt-nil))
  (let ((futs '()))                                ; newest first
    (define (cancel! fs) (for-each (lambda (f) (j-future-cancel! f #t)) fs))
    (define (add! task)
      (let ((thunk (executor-task-thunk task)) (f (make-j-future)))
        (set! futs (cons f futs))
        (lambda () (executor-run-future! self f thunk))))
    (define (due?) (and deadline (jolt-deadline-due? deadline)))
    (guard (e (#t (cancel! (reverse futs)) (raise e)))
      (let ((runs '()))
        (cd-some (lambda (task)
                   (let ((run (add! task)))
                     (if deadline (set! runs (cons run runs)) (run))
                     #f))
                 tasks)
        (let submit ((rs (reverse runs)))
          (unless (or (null? rs) (due?))
            ((car rs))
            (submit (cdr rs)))))
      (let ((all (reverse futs)))
        (let wait ((fs all))
          (cond ((null? fs))
                ((j-future-await (car fs) deadline who) (wait (cdr fs)))
                (else (cancel! fs))))
        (apply jolt-vector all)))))

(register-host-methods! "executor-service"
  (list (cons "submit" executor-submit)
        (cons "execute" (lambda (self thunk*)
          (let ((thunk (executor-task-thunk thunk*)))
            ;; A task's throw is NOT caught here: on the JVM it ends the worker
            ;; running it, goes to that thread's uncaught-exception handler, and
            ;; the pool starts a replacement (executor-worker-loop*). A scheduled
            ;; pool's stays in the future that nobody was handed.
            (if (executor-scheduled? self)
                (executor-schedule-unseen! self thunk)
                (executor-enqueue! self (executor-runnable-job thunk) thunk*))
          jolt-nil)))
        ;; Shutdown wakes BOTH conditions, and every waiter on each: task-cond so
        ;; that all the idle workers see the flag and leave (the one place a
        ;; broadcast there is the point — the news is for all of them, not for
        ;; whichever one a signal would pick), term-cond because a pool with no
        ;; live worker is already terminated and awaitTermination has to re-read
        ;; the flag to find out.
        (cons "invokeAll" (lambda (self tasks . timeout)
          (let ((ms (tu-args->ms timeout)))
            (executor-invoke-all self tasks (and ms (ms->deadline-millis ms)) "ExecutorService.invokeAll"))))
        ;; invokeAny answers the first task that succeeded, skipping the ones that
        ;; threw, and raises only when every one of them failed (the JVM re-raises
        ;; the last failure as an ExecutionException). An empty task list is
        ;; IllegalArgumentException there. Every OTHER task is CANCELLED once one
        ;; has succeeded, as the JVM does: a caller relies on that to stop work
        ;; whose answer it no longer needs. The deadline (when given) is the whole
        ;; call's — nothing having succeeded by then is TimeoutException, not a
        ;; late answer.
        ;;
        ;; FIRST means first to FINISH, which is what the JVM's
        ;; ExecutorCompletionService gives it: each task reports its outcome to one
        ;; shared queue as it ends, and the wait takes from that. This used to wait
        ;; on the futures in list order, so a slow first task was the answer even
        ;; when a later one had long since succeeded.
        (cons "invokeAny" (lambda (self tasks . timeout)
          (let ((ts (executor-task-list tasks))
                (deadline (let ((ms (tu-args->ms timeout))) (and ms (ms->deadline-millis ms)))))
            (when (null? ts)
              (throw-jvm (quote IllegalArgumentException) "tasks is empty"))
            (let* ((mu (make-mutex))
                   (cv (jolt-make-cv))
                   (outcomes (cons '() '()))      ; (out . in), as the executor queue
                   (report! (lambda (r)
                              (jolt-with-mutex mu
                                (set-cdr! outcomes (cons r (cdr outcomes)))
                                (jolt-cv-wake! cv))))
                   ;; An outcome carries its task's index, so a success cancels
                   ;; only the OTHER futures: the winner reports before its own
                   ;; future settles, and cancelling it in that gap would mark it
                   ;; cancelled and interrupt its runner.
                   (wrap (lambda (t i)
                           (let ((thunk (runnable->thunk t)))
                             (lambda ()
                               (let ((r (guard (e (#t (cons 'err e)))
                                          (cons 'ok (jolt-invoke thunk)))))
                                 (report! (cons i r))
                                 (if (eq? (car r) 'ok) (cdr r) (raise (cdr r))))))))
                   (submitted '())
                   (cancel-all! (lambda (keep)
                                  (let loop ((fs submitted) (i (fx- (length submitted) 1)))
                                    (unless (null? fs)
                                      (unless (eqv? i keep) (j-future-cancel! (car fs) #t))
                                      (loop (cdr fs) (fx- i 1))))))
                   ;; Every exit cancels what was submitted, as the JDK's
                   ;; doInvokeAny does in a finally: a rejection partway through
                   ;; the submits, or an interrupt of the waiting caller, used to
                   ;; leave the tasks running.
                   (all (guard (e (#t (cancel-all! #f) (raise e)))
                          (let loop ((ts ts) (i 0))
                            (unless (null? ts)
                              (set! submitted (cons (executor-submit self (wrap (car ts) i)) submitted))
                              (loop (cdr ts) (fx+ i 1))))
                          submitted))
                   (outcome (lambda (timed-out?)
                              (when (null? (car outcomes))
                                (set-car! outcomes (reverse (cdr outcomes)))
                                (set-cdr! outcomes '()))
                              (cond ((pair? (car outcomes))
                                     (let ((r (caar outcomes)))
                                       (set-car! outcomes (cdar outcomes))
                                       r))
                                    (timed-out? #f)
                                    (else jolt-cv-again))))
                   (next! (lambda ()
                            (jolt-managed-wait
                              (lambda ()
                                (jolt-cv-wait-interruptibly "ExecutorService.invokeAny"
                                                            mu cv deadline outcome))))))
              (guard (e (#t (cancel-all! #f) (raise e)))
                (let loop ((left (length all)) (err #f))
                  (if (fx=? left 0)
                      (jolt-throw (task-execution-exception err))   ; every task failed
                      (let ((o (next!)))
                        (cond ((not o)
                               (jolt-throw (jolt-host-throwable
                                            "java.util.concurrent.TimeoutException"
                                            jolt-nil)))   ; the JVM's carries no message
                              ((eq? (cadr o) 'ok) (cancel-all! (car o)) (cddr o))
                              (else (loop (fx- left 1) (cddr o))))))))))))
        (cons "shutdown" (lambda (self) (executor-shutdown! (jhost-state self)) jolt-nil))
        (cons "shutdownNow" (lambda (self) (executor-shutdown-now! (jhost-state self))))
        ;; ThreadPoolExecutor.allowCoreThreadTimeOut: core workers retire after the
        ;; keep-alive too, so an idle pool stops holding the process up. The JVM
        ;; refuses it for a pool whose keep-alive is not positive.
        (cons "allowCoreThreadTimeOut" (lambda (self on)
          (let ((st (jhost-state self)) (on (jolt-truthy? on)))
            (when (and on (not (and (vector-ref st 8) (> (vector-ref st 8) 0))))
              (throw-jvm 'IllegalArgumentException "Core threads must have nonzero keep alive times"))
            (jolt-with-mutex (vector-ref st 2)
              (vector-set! st 19 on)
              (jolt-cv-wake! (vector-ref st 3))))   ; idle core workers: start timing
          jolt-nil))
        (cons "allowsCoreThreadTimeOut" (lambda (self) (and (vector-ref (jhost-state self) 19) #t)))
        ;; close is shutdown plus an unbounded awaitTermination, and it BLOCKS —
        ;; "blocks until all tasks have completed execution", as the JVM has it
        ;; since 19. It used to return the moment the flag was set, so the one
        ;; spelling of shutdown that promises the work is finished when it returns
        ;; was the one that did not wait: (with-open [ex …] …) left its tasks
        ;; running behind it and the body's cleanup ran against a live pool.
        ;;
        ;; An interrupt does not end the wait. The first stops the tasks, as shutdownNow
        ;; does, and the caller's flag is set again once the pool has terminated.
        (cons "close" (lambda (self)
          (let ((st (jhost-state self)))
            (executor-shutdown! st)
            (let wait ((interrupted? #f))
              (cond ((jolt-catch-when (e ((interrupted-exception? e) #f)) (executor-await-termination st #f))
                     (when interrupted? (set-box! (current-interrupt-box) #t)))
                    (else
                     (unless interrupted? (executor-shutdown-now! st))
                     (wait #t)))))
          jolt-nil))
        (cons "isShutdown" (lambda (self) (vector-ref (jhost-state self) 0)))
        (cons "isTerminated" (lambda (self) (let ((st (jhost-state self)))
          (and (vector-ref st 0) (fx=? 0 (executor-queued st)) (null? (vector-ref st 13))
               (fx=? 0 (vector-ref st 4))))))
        ;; (timeout, unit) on the JVM. The unit used to be dropped and the amount read
        ;; as milliseconds outright, so (.awaitTermination ex 5 TimeUnit/SECONDS)
        ;; waited five MILLISECONDS and reported the pool still running.
        ;; A WAIT AND NOT A POLL (executor-await-termination above). This used to
        ;; check under the mutex and sleep outside it in 10-100ms steps, because
        ;; sleeping while HOLDING the mutex starves the worker exit it waits for. A
        ;; condition wait releases the mutex atomically with blocking, so it needs
        ;; neither the poll nor the care: the workers already broadcast term-cond as
        ;; each one exits, and shutdown broadcasts it too. It also stops a fiber
        ;; calling this from sleeping its carrier in 100ms chunks. term-cond and not
        ;; task-cond: a wait that can belong to a FIBER must not sit on the
        ;; condition the enqueue path signals one thread on.
        ;; No time to wait is no wait, so no interrupt ends it either.
        (cons "awaitTermination" (lambda (self ms . rest)
          (let ((ms (tu->ms ms (if (null? rest) #f (car rest)))) (st (jhost-state self)))
            (if (<= ms 0)
                (jolt-with-mutex (vector-ref st 2) (executor-workers-gone? st))
                (executor-await-termination st (ms->timeout ms))))))))

;; --- ArrayBlockingQueue / FutureTask / ThreadPoolExecutor --------------------
;; The construction Grain's SQLite write coordinator does directly:
;; (ThreadPoolExecutor. 1 1 keepAlive unit (ArrayBlockingQueue. n)) plus
;; FutureTask. ArrayBlockingQueue is a real bounded blocking queue (fiber-aware
;; through jolt-cv-wait); FutureTask a run-once future; the ThreadPoolExecutor
;; ctor builds on make-executor* above, its queue argument giving the kind and the
;; capacity of the pool's work queue (executor-admit).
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
(define-jhost-tag-pred (abq? t) (or (string=? t "abq") (string=? t "lbq") (string=? t "lbd")))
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
;; the same as a walk (jutil-colls.ss walk-on)
(define (abq-walk self)
  (let ((st (jhost-state self)))
    (jolt-with-mutex (vector-ref st 1)
      (abq-norm! st)
      (let ((q (vector-ref st 3))) (walk-queue (car q) (cdr q))))))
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
;; removeIf, removeAll and retainAll: every element is asked about before any goes
(define (abq-remove-if! self doomed?)
  (let ((remove! (abq-remover)))
    (fold-left (lambda (gone? x) (or (remove! self x) gone?)) #f (filter doomed? (abq-snapshot self)))))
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
    (define (wait)
      (jolt-cv-wait-interruptibly "BlockingQueue.take"
                                  (vector-ref st 1) (vector-ref st 2)
                                  (and timeout (ms->timeout (tu-args->ms timeout)))
        (lambda (timed-out?)
          (cond ((fx>? (vector-ref st 4) 0) (cons (abq-deq! st) #t))
                (timed-out? #f)
                (else jolt-cv-again)))))
    (or (abq-take-now st) (if timeout (wait) (jolt-managed-wait wait)))))
(define (abq-put-wait self v timeout)
  (bq-null-check v)
  (let ((st (jhost-state self))
        (ms (and timeout (tu-args->ms timeout))))   ; a nil unit throws even with room
    (define (wait)
      (jolt-cv-wait-interruptibly "BlockingQueue.put"
                                  (vector-ref st 1) (vector-ref st 2)
                                  (and ms (ms->timeout ms))
        (lambda (timed-out?)
          (cond ((fx<? (vector-ref st 4) (vector-ref st 0)) (abq-enq! st v) #t)
                (timed-out? #f)
                (else jolt-cv-again)))))
    (or (abq-put-now st v) (if timeout (wait) (jolt-managed-wait wait)))))
(for-each (lambda (nm) (register-class-ctor! nm
            ;; (cap) / (cap fair) / (cap fair coll): fairness is accepted and
            ;; ignored; a collection that does not fit is IllegalArgumentException
            (case-lambda
              ((cap) (make-abq (sr-int-arg cap)))
              ((cap fair) (make-abq (sr-int-arg cap)))
              ((cap fair c)
               (let ((q (make-abq (sr-int-arg cap))) (xs (jutil-arg-elems c)))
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
;; XS is a walk (jutil-colls.ss walk-on)
(define (make-bq-itr tag q xs remove-eq!) (make-jhost tag (vector q remove-eq! (walk-on xs) jolt-nil #f)))
(define (bqi-left it) (vector-ref (jhost-state it) 2))
(define (bqi-next! it)
  (let ((st (jhost-state it)) (xs (bqi-left it)))
    (when (null? xs) (throw-jvm (quote NoSuchElementException) jolt-nil))
    (vector-set! st 2 (walk-rest xs))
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
  (jx-register! tag 'iter (lambda (it) (walk->list (bqi-left it))) #f #f #f)
  (register-host-methods! tag bq-itr-methods))
(register-bq-itr! "jx-abq-itr" "java.util.concurrent.ArrayBlockingQueue$Itr")
(register-bq-itr! "jx-lbq-itr" "java.util.concurrent.LinkedBlockingQueue$Itr")
(for-each (lambda (nm) (register-class-ctor! nm
            (lambda args
              (cond ((null? args) (make-abq* "lbq" lbq-unbounded-capacity))
                    ((ctor-int-arg? (car args)) (make-abq* "lbq" (sr-int-arg (car args))))
                    ;; (LinkedBlockingQueue. coll) — seeded and unbounded
                    (else (abq-fill! (make-abq* "lbq" lbq-unbounded-capacity)
                                     (ctor-collection-elems nm (car args) "iterator")))))))
          '("LinkedBlockingQueue" "java.util.concurrent.LinkedBlockingQueue"))
(define abq-methods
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
        ;; AbstractQueue refuses to add a queue to itself
        (cons "addAll" (lambda (self c)
          (jutil-need-coll c)
          (when (eq? c self) (throw-jvm (quote IllegalArgumentException) jolt-nil))
          (cd-each-changes? (lambda (x) (cd-call self "add" x)) c)))
        (cons "removeIf" (lambda (self p)
          (bq-null-check p)
          (abq-remove-if! self (lambda (x) (jolt-truthy? (jolt-fi-call p "test" x))))))
        (cons "removeAll" (lambda (self c) (jutil-need-coll c) (abq-remove-if! self (cd-asker c))))
        (cons "retainAll" (lambda (self c) (jutil-need-coll c) (abq-remove-if! self (cd-lacks c))))
        (cons "drainTo" (case-lambda
                          ((self c) (abq-drain! self c lbq-unbounded-capacity))
                          ((self c n) (abq-drain! self c (jnum->exact n)))))
        (cons "iterator" (lambda (self)
          (make-bq-itr (if (string=? (jhost-tag self) "abq") "jx-abq-itr" "jx-lbq-itr")
                       self (abq-walk self) (abq-remover))))
        (cons "toArray" (lambda (self . args) (cd-to-array (abq-snapshot self) args)))
        ;; the tag, not a literal: "lbq" shares this table and must not print as
        ;; an ArrayBlockingQueue.
        ;; AbstractCollection.toString: the elements, head first
        (cons "toString" (lambda (self) (host-elems-tostring self (abq-snapshot self))))))
(register-host-methods! "abq" abq-methods)
(alias-host-methods! "lbq" "abq")

;; --- LinkedBlockingDeque -----------------------------------------------------
;; Reuses abq's #(capacity mutex cond (out . in) count) state with deque ops at
;; both ends: out is head-first, in is tail-first.
(define (lbd-norm-back! st)
  (let ((q (vector-ref st 3)))
    (when (and (null? (cdr q)) (pair? (car q)))
      (set-cdr! q (reverse (car q)))
      (set-car! q '()))))
(define (lbd-enq-first! st v)
  (let ((q (vector-ref st 3)))
    (set-car! q (cons v (car q)))
    (vector-set! st 4 (fx+ (vector-ref st 4) 1))
    (jolt-cv-wake! (vector-ref st 2))))
(define (lbd-deq-last! st)
  (lbd-norm-back! st)
  (let* ((q (vector-ref st 3)) (in (cdr q)) (v (car in)))
    (set-cdr! q (cdr in))
    (vector-set! st 4 (fx- (vector-ref st 4) 1))
    (jolt-cv-wake! (vector-ref st 2))
    v))
(define (lbd-put-first-wait self v timeout)
  (bq-null-check v)
  (let ((st (jhost-state self))
        (ms (and timeout (tu-args->ms timeout))))
    (define (wait)
      (jolt-cv-wait-interruptibly "BlockingDeque.putFirst"
                                  (vector-ref st 1) (vector-ref st 2)
                                  (and ms (ms->timeout ms))
        (lambda (timed-out?)
          (cond ((fx<? (vector-ref st 4) (vector-ref st 0)) (lbd-enq-first! st v) #t)
                (timed-out? #f)
                (else jolt-cv-again)))))
    (or (and (not (unbox (current-interrupt-box)))
             (jolt-with-mutex (vector-ref st 1)
               (and (fx<? (vector-ref st 4) (vector-ref st 0)) (begin (lbd-enq-first! st v) #t))))
        (if timeout (wait) (jolt-managed-wait wait)))))
(define (lbd-take-last-wait self timeout)
  (let ((st (jhost-state self)))
    (define (wait)
      (jolt-cv-wait-interruptibly "BlockingDeque.takeLast"
                                  (vector-ref st 1) (vector-ref st 2)
                                  (and timeout (ms->timeout (tu-args->ms timeout)))
        (lambda (timed-out?)
          (cond ((fx>? (vector-ref st 4) 0) (cons (lbd-deq-last! st) #t))
                (timed-out? #f)
                (else jolt-cv-again)))))
    (or (and (not (unbox (current-interrupt-box)))
             (jolt-with-mutex (vector-ref st 1)
               (and (fx>? (vector-ref st 4) 0) (cons (lbd-deq-last! st) #t))))
        (if timeout (wait) (jolt-managed-wait wait)))))
(define (lbd-remove-last-equal! self v)
  (let loop ()
    (let ((hit (memp (lambda (a) (objects-equals? v a)) (reverse (abq-snapshot self)))))
      (and hit
           (let* ((target (car hit))
                  (st (jhost-state self))
                  (q (vector-ref st 3)))
             (or (jolt-with-mutex (vector-ref st 1)
                   (let ((rev (reverse (append (car q) (reverse (cdr q))))))
                     (let find ((prev #f) (xs rev))
                       (cond ((null? xs) #f)
                             ((not (eq? (car xs) target)) (find xs (cdr xs)))
                             (else
                              (if prev (set-cdr! prev (cdr xs)) (set! rev (cdr xs)))
                              (set-car! q (reverse rev))
                              (set-cdr! q '())
                              (vector-set! st 4 (fx- (vector-ref st 4) 1))
                              (jolt-cv-wake! (vector-ref st 2))
                              #t)))))
                 (loop)))))))
(define (lbd-desc-remover)
  (lambda (self v)
    (let* ((st (jhost-state self)) (q (vector-ref st 3)))
      (jolt-with-mutex (vector-ref st 1)
        (let ((rev (reverse (append (car q) (reverse (cdr q))))))
          (let find ((prev #f) (xs rev))
            (cond ((null? xs) #f)
                  ((not (eq? (car xs) v)) (find xs (cdr xs)))
                  (else
                   (if prev (set-cdr! prev (cdr xs)) (set! rev (cdr xs)))
                   (set-car! q (reverse rev))
                   (set-cdr! q '())
                   (vector-set! st 4 (fx- (vector-ref st 4) 1))
                   (jolt-cv-wake! (vector-ref st 2))
                   #t))))))))
(register-bq-itr! "jx-lbd-itr" "java.util.concurrent.LinkedBlockingDeque$Itr")
(register-bq-itr! "jx-lbd-desc-itr" "java.util.concurrent.LinkedBlockingDeque$DescendingItr")
(for-each (lambda (nm) (register-class-ctor! nm
            (lambda args
              (cond ((null? args) (make-abq* "lbd" lbq-unbounded-capacity))
                    ((ctor-int-arg? (car args)) (make-abq* "lbd" (sr-int-arg (car args))))
                    (else (abq-fill! (make-abq* "lbd" lbq-unbounded-capacity)
                                     (ctor-collection-elems nm (car args) "iterator")))))))
          '("LinkedBlockingDeque" "java.util.concurrent.LinkedBlockingDeque"))
(register-host-methods! "lbd"
  (append
    (filter (lambda (p) (not (or (string=? (car p) "iterator") (string=? (car p) "add")))) abq-methods)
    (list
    (cons "add" (lambda (self v)
      (bq-null-check v)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx<? (vector-ref st 4) (vector-ref st 0))
              (begin (abq-enq! st v) #t)
              (throw-jvm (quote IllegalStateException) "Deque full"))))))
    (cons "addFirst" (lambda (self v)
      (bq-null-check v)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx<? (vector-ref st 4) (vector-ref st 0))
              (begin (lbd-enq-first! st v) jolt-nil)
              (throw-jvm (quote IllegalStateException) "Deque full"))))))
    (cons "addLast" (lambda (self v)
      (bq-null-check v)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx<? (vector-ref st 4) (vector-ref st 0))
              (begin (abq-enq! st v) jolt-nil)
              (throw-jvm (quote IllegalStateException) "Deque full"))))))
    (cons "offerFirst" (lambda (self v . args)
      (bq-null-check v)
      (if (null? args)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (if (fx<? (vector-ref st 4) (vector-ref st 0))
                  (begin (lbd-enq-first! st v) #t)
                  #f)))
          (lbd-put-first-wait self v args))))
    (cons "offerLast" (lambda (self v . args)
      (bq-null-check v)
      (if (null? args)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (if (fx<? (vector-ref st 4) (vector-ref st 0))
                  (begin (abq-enq! st v) #t)
                  #f)))
          (abq-put-wait self v args))))
    (cons "putFirst" (lambda (self v) (lbd-put-first-wait self v #f) jolt-nil))
    (cons "putLast" (lambda (self v) (abq-put-wait self v #f) jolt-nil))
    (cons "push" (lambda (self v)
      (bq-null-check v)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx<? (vector-ref st 4) (vector-ref st 0))
              (begin (lbd-enq-first! st v) jolt-nil)
              (throw-jvm (quote IllegalStateException) "Deque full"))))))
    (cons "removeFirst" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (abq-deq! st)
              (throw-jvm (quote NoSuchElementException) jolt-nil))))))
    (cons "removeLast" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (lbd-deq-last! st)
              (throw-jvm (quote NoSuchElementException) jolt-nil))))))
    (cons "pop" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (abq-deq! st)
              (throw-jvm (quote NoSuchElementException) jolt-nil))))))
    (cons "pollFirst" (lambda (self . args)
      (if (null? args)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (if (fx>? (vector-ref st 4) 0) (abq-deq! st) jolt-nil)))
          (let ((r (abq-take-wait self args))) (if r (car r) jolt-nil)))))
    (cons "pollLast" (lambda (self . args)
      (if (null? args)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 1)
              (if (fx>? (vector-ref st 4) 0) (lbd-deq-last! st) jolt-nil)))
          (let ((r (lbd-take-last-wait self args))) (if r (car r) jolt-nil)))))
    (cons "takeFirst" (lambda (self) (car (abq-take-wait self #f))))
    (cons "takeLast" (lambda (self) (car (lbd-take-last-wait self #f))))
    (cons "getFirst" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (begin (abq-norm! st) (car (car (vector-ref st 3))))
              (throw-jvm (quote NoSuchElementException) jolt-nil))))))
    (cons "element" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (begin (abq-norm! st) (car (car (vector-ref st 3))))
              (throw-jvm (quote NoSuchElementException) jolt-nil))))))
    (cons "getLast" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (begin (lbd-norm-back! st) (car (cdr (vector-ref st 3))))
              (throw-jvm (quote NoSuchElementException) jolt-nil))))))
    (cons "peekFirst" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (begin (abq-norm! st) (car (car (vector-ref st 3))))
              jolt-nil)))))
    (cons "peekLast" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1)
          (if (fx>? (vector-ref st 4) 0)
              (begin (lbd-norm-back! st) (car (cdr (vector-ref st 3))))
              jolt-nil)))))
    (cons "removeFirstOccurrence" (lambda (self v) (abq-remove-equal! self v)))
    (cons "removeLastOccurrence" (lambda (self v) (lbd-remove-last-equal! self v)))
    (cons "iterator" (lambda (self) (make-bq-itr "jx-lbd-itr" self (abq-walk self) (abq-remover))))
    (cons "descendingIterator"
          (lambda (self)
            (make-bq-itr "jx-lbd-desc-itr" self (reverse (abq-snapshot self)) (lbd-desc-remover)))))))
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
;; put and take, which have no timeout, ask the interrupt flag before anything else (JDK 21).
(define (sq-put-wait self v timeout)
  (unless timeout (jolt-interrupt-poll-check! "SynchronousQueue.put"))
  (let* ((st (jhost-state self)) (mu (vector-ref st 0)) (e (vector v #f)))
    (or (jolt-with-mutex mu
          (or (sq-fill-taker! st v)
              (begin (vector-set! st 2 (append (vector-ref st 2) (list e))) #f)))
        (guard (x (#t (jolt-with-mutex mu (unless (vector-ref e 1) (sq-withdraw! st e))) (raise x)))
          (jolt-managed-wait
            (lambda ()
              (jolt-cv-wait-interruptibly "SynchronousQueue.put" mu (vector-ref st 1)
                                          (and timeout (ms->timeout (tu-args->ms timeout)))
                (lambda (timed-out?)
                  (cond ((vector-ref e 1) #t)
                        (timed-out? (sq-withdraw! st e) #f)
                        (else jolt-cv-again))))))))))
;; Take an item, waiting for one. Answers (v . #t), or #f on a timeout.
(define (sq-take-wait self timeout)
  (unless timeout (jolt-interrupt-poll-check! "SynchronousQueue.take"))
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
                              (else (when (interrupted-exception? x)
                                      (set-box! (current-interrupt-box) #t))
                                    (cons (vector-ref slot 0) #t))))))
          (jolt-managed-wait
            (lambda ()
              (jolt-cv-wait-interruptibly "SynchronousQueue.take" mu (vector-ref st 1)
                                          (and timeout (ms->timeout (tu-args->ms timeout)))
                (lambda (timed-out?)
                  (cond ((vector-ref slot 1) (cons (vector-ref slot 0) #t))
                        (timed-out? (vector-set! st 3 (remq slot (vector-ref st 3))) #f)
                        (else jolt-cv-again))))))))))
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
(register-jutil-coll! "lbd" 'coll abq-snapshot)
(register-jutil-walk! "abq" abq-walk)
(register-jutil-walk! "lbq" abq-walk)
(register-jutil-walk! "lbd" abq-walk)
(register-jutil-coll! "sync-queue" 'coll (lambda (q) '()))
;; (seq q), (vec q) over a queue: its elements as the seq was made, head first;
;; (count q) is the size, without them. A SynchronousQueue holds nothing: nil and 0.
(register-seq-arm! abq? (lambda (q) (jutil-ff-seq q (abq-walk q))))
(register-count-arm! abq? (lambda (q) (vector-ref (jhost-state q) 4)))
(register-empty-arm! abq? (lambda (q) (fx=? 0 (vector-ref (jhost-state q) 4))))
(register-seq-arm! sync-queue? (lambda (q) jolt-nil))
(register-count-arm! sync-queue? (lambda (q) 0))

;; FutureTask — a run-once task with a blocking get. State:
;; #(status override-flag override value error mutex cond thunk); status is one
;; of new/running/done/cancelled. cancel wins until the task settles, and
;; cancel(true) interrupts the thread running it, as on the JVM.
(define (make-future-task* thunk override-flag override on-done)
  (make-jhost "future-task"
              ;; a reified Callable or Runnable is called through its method, as
              ;; submit calls one (it was invoked as a fn and failed the task)
              (vector 'new override-flag override jolt-nil #f (make-mutex) (jolt-make-cv)
                      (runnable->thunk thunk) thunk on-done)))
(define (make-future-task thunk override-flag override)
  (make-future-task* thunk override-flag override #f))
(define (future-task-on-done self)
  (let ((st (jhost-state self)))
    (and (fx>? (vector-length st) 9) (vector-ref st 9))))
(define (future-task? x) (and (jhost? x) (string=? (jhost-tag x) "future-task")))
;; in a hold from the claim to the wake, as j-future-complete! is
(define (future-task-run! self)
  (let ((st (jhost-state self)) (finished? #f))
    (jolt-held
      (when (jolt-with-mutex (vector-ref st 5)
              (and (eq? (vector-ref st 0) 'new)
                   (begin (vector-set! st 0 'running) (task-runner-set! self) #t)))
        (let ((r (jolt-call-program (lambda () (jolt-invoke (vector-ref st 7))))))
          (jolt-with-mutex (vector-ref st 5)
            (task-runner-clear! self)
            ;; a cancel that landed while it ran keeps it cancelled, as the JVM's
            ;; does (this used to overwrite it with the result)
            (unless (eq? (vector-ref st 0) 'cancelled)
              (if (car r)
                  (vector-set! st 3 (if (vector-ref st 1) (vector-ref st 2) (cdr r)))
                  (vector-set! st 4 (cdr r)))
              (vector-set! st 0 'done)
              (set! finished? #t))
            (jolt-cv-wake! (vector-ref st 6))))))
    (when finished?
      (let ((cb (future-task-on-done self)))
        (when cb (cb self))))
    jolt-nil))
(for-each (lambda (nm) (register-class-ctor! nm
            (lambda (thunk . rest)
              (make-future-task thunk (pair? rest) (if (pair? rest) (car rest) jolt-nil)))))
          '("FutureTask" "java.util.concurrent.FutureTask"))
(define (future-task-get* self ms on-timeout)
  (let* ((st (jhost-state self))
         (r (jolt-cv-await-settled "FutureTask.get"
                          (vector-ref st 5) (vector-ref st 6)
                          (and ms (ms->timeout ms))
              (lambda (timed-out?)
                (cond ((memq (vector-ref st 0) '(done cancelled)) (vector-ref st 0))
                      (timed-out? #f)
                      (else jolt-cv-again))))))
    (cond ((not r) (on-timeout))
          ((eq? r 'cancelled)
           (jolt-throw (jolt-host-throwable "java.util.concurrent.CancellationException"
                                            "task was cancelled")))
          ((vector-ref st 4) (jolt-throw (task-execution-exception (vector-ref st 4))))
          (else (vector-ref st 3)))))
(define (future-task-get self . args)
  (future-task-get* self (tu-args->ms args) future-timeout-throw))

;; The get* of a Future-shaped shim value, or #f. Both spellings of the deref
;; arity go through it: ms #f waits forever (Future.get()), an ms with a timeout
;; thunk is the bounded overload.
(define (future-shim-get* x)
  (let ((tag (jhost-tag x)))
    (cond ((string=? tag "future-task") future-task-get*)
          ((string=? tag "j-future") j-future-get*)
          ((string=? tag "scheduled-future") j-future-get*)   ; the same five slots (below)
          ((string=? tag "completable-future") cf-get*)      ; CompletableFuture (below)
          (else #f))))
(register-host-methods! "future-task"
  (list (cons "run" (lambda (self) (future-task-run! self)))
        (cons "get" future-task-get)
        (cons "isDone" (lambda (self) (and (memq (vector-ref (jhost-state self) 0) '(done cancelled)) #t)))
        (cons "isCancelled" (lambda (self) (eq? (vector-ref (jhost-state self) 0) 'cancelled)))
        ;; cancel wins while the task has not settled, running or not, and
        ;; cancel(true) interrupts the thread running it (j-future-cancel!)
        (cons "cancel" (lambda (self may)
          (let* ((st (jhost-state self))
                 (r (jolt-with-mutex (vector-ref st 5)
                      (if (memq (vector-ref st 0) '(new running))
                          (let ((b (and (jolt-truthy? may) (task-runner self))))
                            (vector-set! st 0 'cancelled)
                            (when b (set-box! b #t))
                            (jolt-cv-wake! (vector-ref st 6))
                            (or b #t))
                          #f))))
            (when (box? r) (task-interrupt-runner! r))
            (when r
              (let ((cb (future-task-on-done self)))
                (when cb (cb self))))
            (and r #t))))
        ;; FutureTask.toString: Object's, then the state
        (cons "toString" (lambda (self)
          (let ((st (jhost-state self)))
            (string-append (host-object-tostring self) "["
                           (case (vector-ref st 0)
                             ((done) (if (vector-ref st 4)
                                         (string-append "Completed exceptionally: "
                                                        (jolt-str-piece (vector-ref st 4)))
                                         "Completed normally"))
                             ((cancelled) "Cancelled")
                             (else (string-append "Not completed, task = "
                                                  (jolt-str-piece (vector-ref st 8)))))
                           "]"))))))

;; --- java.util.concurrent.ExecutorCompletionService --------------------------
;; state: #(executor completion-queue)
(for-each
  (lambda (nm)
    (register-class-ctor! nm
      (case-lambda
        ((executor)
         (when (jolt-nil? executor) (throw-jvm 'NullPointerException jolt-nil))
         (make-jhost "executor-completion-service"
                     (vector executor (make-abq* "lbq" lbq-unbounded-capacity))))
        ((executor queue)
         (when (or (jolt-nil? executor) (jolt-nil? queue)) (throw-jvm 'NullPointerException jolt-nil))
         (make-jhost "executor-completion-service" (vector executor queue))))))
  '("ExecutorCompletionService" "java.util.concurrent.ExecutorCompletionService"))
(register-host-methods! "executor-completion-service"
  (list
    (cons "submit"
          (case-lambda
            ((self task)
             (when (jolt-nil? task) (throw-jvm 'NullPointerException jolt-nil))
             (let* ((st (jhost-state self)) (ex (vector-ref st 0)) (q (vector-ref st 1))
                    (ft (make-future-task* task #f jolt-nil
                          (lambda (f) (record-method-dispatch q "add" (list->cseq (list f)))))))
               (record-method-dispatch ex "execute" (list->cseq (list ft)))
               ft))
            ((self task result)
             (when (jolt-nil? task) (throw-jvm 'NullPointerException jolt-nil))
             (let* ((st (jhost-state self)) (ex (vector-ref st 0)) (q (vector-ref st 1))
                    (ft (make-future-task* task #t result
                          (lambda (f) (record-method-dispatch q "add" (list->cseq (list f)))))))
               (record-method-dispatch ex "execute" (list->cseq (list ft)))
               ft))))
    (cons "take" (lambda (self) (record-method-dispatch (vector-ref (jhost-state self) 1) "take" jolt-nil)))
    (cons "poll"
          (case-lambda
            ((self) (record-method-dispatch (vector-ref (jhost-state self) 1) "poll" jolt-nil))
            ((self timeout unit)
             (record-method-dispatch (vector-ref (jhost-state self) 1) "poll"
               (list->cseq (list timeout unit))))))))

;; --- java.util.concurrent.Exchanger ------------------------------------------
;; Two-party rendezvous point; fiber-aware via jolt-cv-wait-interruptibly.
;; state: #(mutex cv waiting-slot), where waiting-slot is #f or #(in out matched?)
(for-each
  (lambda (nm)
    (register-class-ctor! nm
      (lambda () (make-jhost "exchanger" (vector (make-mutex) (jolt-make-cv) #f)))))
  '("Exchanger" "java.util.concurrent.Exchanger"))
(define (exchanger-exchange self x timeout)
  (let* ((st (jhost-state self)) (mu (vector-ref st 0)) (cv (vector-ref st 1))
         (ms (and timeout (tu-args->ms timeout))))
    (jolt-interrupt-poll-check! "Exchanger.exchange")
    (let ((deadline (and ms (> ms 0) (ms->timeout ms)))
          (fast (jolt-with-mutex mu
                  (let ((w (vector-ref st 2)))
                    (cond
                      (w
                       (vector-set! st 2 #f)
                       (vector-set! w 1 x)
                       (vector-set! w 2 #t)
                       (jolt-cv-wake! cv)
                       (cons 'matched (vector-ref w 0)))
                      ((and ms (<= ms 0))
                       (cons 'timeout #f))
                      (else
                       (let ((slot (vector x jolt-nil #f)))
                         (vector-set! st 2 slot)
                         (cons 'waiting slot))))))))
      (case (car fast)
        ((matched) (cdr fast))
        ((timeout) (jolt-throw (jolt-host-throwable "java.util.concurrent.TimeoutException" jolt-nil)))
        (else
         (let ((slot (cdr fast)))
           (define (wait)
             (jolt-cv-wait-interruptibly "Exchanger.exchange" mu cv deadline
               (lambda (timed-out?)
                 (cond ((vector-ref slot 2) (cons (vector-ref slot 1) #t))
                       (timed-out?
                        (when (eq? (vector-ref st 2) slot) (vector-set! st 2 #f))
                        #f)
                       (else jolt-cv-again)))))
           (let ((r (guard (e (#t
                               (let ((matched? (jolt-with-mutex mu
                                                 (or (vector-ref slot 2)
                                                     (begin
                                                       (when (eq? (vector-ref st 2) slot)
                                                         (vector-set! st 2 #f))
                                                       #f)))))
                                 (if matched?
                                     (begin
                                       (when (interrupted-exception? e)
                                         (set-box! (current-interrupt-box) #t))
                                       (cons (vector-ref slot 1) #t))
                                     (raise e)))))
                      (if timeout (wait) (jolt-managed-wait wait)))))
             (if r
                 (car r)
                 (jolt-throw (jolt-host-throwable "java.util.concurrent.TimeoutException" jolt-nil))))))))))
(register-host-methods! "exchanger"
  (list (cons "exchange"
              (case-lambda
                ((self x) (exchanger-exchange self x #f))
                ((self x timeout unit) (exchanger-exchange self x (list timeout unit)))))))

;; --- java.util.concurrent.atomic.DoubleAdder & DoubleAccumulator -------------
(define (double-saturate-long d)
  (let ((n (double-value->integer d)))
    (cond ((> n 9223372036854775807) 9223372036854775807)
          ((< n -9223372036854775808) -9223372036854775808)
          (else n))))
(define (double-saturate-int d)
  (let ((n (double-value->integer d)))
    (cond ((> n 2147483647) 2147483647)
          ((< n -2147483648) -2147483648)
          (else n))))
(define (double-adder-sum self) (unbox (jhost-state self)))
(for-each
  (lambda (nm)
    (register-class-ctor! nm (lambda () (make-jhost "double-adder" (box 0.0)))))
  '("DoubleAdder" "java.util.concurrent.atomic.DoubleAdder"))
(register-host-methods! "double-adder"
  (list
    (cons "add" (lambda (self x)
                  (let ((b (jhost-state self)) (d (jolt-unbox-double x)))
                    (let loop ()
                      (let ((cur (unbox b)))
                        (unless (box-cas! b cur (+ cur d)) (loop)))))
                  jolt-nil))
    (cons "sum" double-adder-sum)
    (cons "reset" (lambda (self) (set-box! (jhost-state self) 0.0) jolt-nil))
    (cons "sumThenReset" (lambda (self)
                           (let ((b (jhost-state self)))
                             (let loop ()
                               (let ((cur (unbox b)))
                                 (if (box-cas! b cur 0.0) cur (loop)))))))
    (cons "doubleValue" double-adder-sum)
    (cons "longValue" (lambda (self) (double-saturate-long (double-adder-sum self))))
    (cons "intValue" (lambda (self) (double-saturate-int (double-adder-sum self))))
    (cons "floatValue" (lambda (self) (jolt-unchecked-float (double-adder-sum self))))
    (cons "shortValue" (lambda (self) (unsigned->signed (bitwise-and (double-saturate-int (double-adder-sum self)) #xffff) 16)))
    (cons "byteValue" (lambda (self) (unsigned->signed (bitwise-and (double-saturate-int (double-adder-sum self)) #xff) 8)))
    (cons "toString" (lambda (self) (jolt-str-piece (double-adder-sum self))))))

;; state: #(box fn identity)
(define (double-accumulator-get self) (unbox (vector-ref (jhost-state self) 0)))
(for-each
  (lambda (nm)
    (register-class-ctor! nm
      (lambda (fn identity)
        (when (jolt-nil? fn) (throw-jvm 'NullPointerException jolt-nil))
        (let ((id (jolt-unbox-double identity)))
          (make-jhost "double-accumulator" (vector (box id) fn id))))))
  '("DoubleAccumulator" "java.util.concurrent.atomic.DoubleAccumulator"))
(register-host-methods! "double-accumulator"
  (list
    (cons "accumulate"
          (lambda (self x)
            (let* ((st (jhost-state self)) (b (vector-ref st 0)) (fn (vector-ref st 1))
                   (d (jolt-unbox-double x)))
              (let loop ()
                (let* ((cur (unbox b))
                       (nxt (jolt-unbox-double (jolt-fi-call fn "applyAsDouble" cur d))))
                  (unless (box-cas! b cur nxt) (loop)))))
            jolt-nil))
    (cons "get" double-accumulator-get)
    (cons "reset" (lambda (self)
                    (let ((st (jhost-state self)))
                      (set-box! (vector-ref st 0) (vector-ref st 2)))
                    jolt-nil))
    (cons "getThenReset"
          (lambda (self)
            (let* ((st (jhost-state self)) (b (vector-ref st 0)) (id (vector-ref st 2)))
              (let loop ()
                (let ((cur (unbox b)))
                  (if (box-cas! b cur id) cur (loop)))))))
    (cons "doubleValue" double-accumulator-get)
    (cons "longValue" (lambda (self) (double-saturate-long (double-accumulator-get self))))
    (cons "intValue" (lambda (self) (double-saturate-int (double-accumulator-get self))))
    (cons "floatValue" (lambda (self) (jolt-unchecked-float (double-accumulator-get self))))
    (cons "shortValue" (lambda (self) (unsigned->signed (bitwise-and (double-saturate-int (double-accumulator-get self)) #xffff) 16)))
    (cons "byteValue" (lambda (self) (unsigned->signed (bitwise-and (double-saturate-int (double-accumulator-get self)) #xff) 8)))
    (cons "toString" (lambda (self) (jolt-str-piece (double-accumulator-get self))))))
;; submit/execute above route a FutureTask through its own run (a Runnable on
;; the JVM), and a reify or deftype implementing Callable or Runnable through its
;; call or run — invoking one directly was "cannot be cast to clojure.lang.IFn",
;; so (.submit pool (reify Callable (call [_] …))) failed its future. Anything
;; else is an invokable thunk.
(define (runnable->thunk x)
  (cond ((future-task? x) (lambda () (future-task-run! x) jolt-nil))
        ((j-future? x) (lambda () (j-future-run! x)))
        ((procedure? x) x)
        ((iface-method x "call" 1) (lambda () (record-method-dispatch x "call" jolt-nil)))
        ((iface-method x "run" 1) (lambda () (record-method-dispatch x "run" jolt-nil) jolt-nil))
        (else x)))

;; ThreadPoolExecutor ctor: (core max keepAlive unit [queue] [factory]
;; [handler]). A factory decides each worker's daemon flag and name
;; (executor-spawn-worker!), and a handler is where a rejected task goes
;; (executor-reject-to-handler!). An above-core worker retires after keepAlive.
;;
;; The pool grows past core only once the work queue is full, and rejects past its
;; maximum, as the JVM's does (executor-admit): over a SynchronousQueue (capacity
;; 0, a direct handoff) at once, over an unbounded LinkedBlockingQueue never. The
;; queue's object is not the one the pool uses; .getQueue answers a view of the
;; pool's own. A PriorityBlockingQueue is used itself, since its order is the
;; point (executor-own-queue). Without a queue, which the JVM has no constructor
;; for, the pool grows as a cached one does.
(define (rejection-handler-arg x)
  (and (not (jolt-nil? x)) (not (procedure? x))
       (or (iface-method x "rejectedExecution" 3)
           (and (jhost? x) (host-method-ref (jhost-tag x) "rejectedExecution")))
       x))
(define (rejection-handler-in args)
  (let loop ((as args))
    (cond ((null? as) #f)
          ((rejection-handler-arg (car as)) => values)
          (else (loop (cdr as))))))
(for-each (lambda (nm) (register-class-ctor! nm
            (lambda (core-n max-n . rest)
              (let* ((core-n (jnum->exact core-n))
                     (max-n (jnum->exact max-n))
                     ;; #f only when the ctor was called without them at all; a
                     ;; keepAlive of 0 is the JVM's "retire the moment you are
                     ;; idle" and stays 0.
                     (keep (and (>= (length rest) 2) (tu->ms (car rest) (cadr rest))))
                     (q (begin (executor-check-sizes! core-n max-n (or keep 0))
                               (and (>= (length rest) 3) (list-ref rest 2))))
                     (cap (cond ((not q) #f)
                                ((jolt-nil? q) (throw-jvm 'NullPointerException jolt-nil))
                                ((abq? q) (vector-ref (jhost-state q) 0))
                                ((sync-queue? q) 0)
                                (else lbq-unbounded-capacity)))
                     (opts (if (>= (length rest) 3) (cdddr rest) '()))
                     (ex (make-executor* "executor-service" core-n max-n keep cap
                                         #f (pool-thread-factory opts))))
                (vector-set! (jhost-state ex) 23 (rejection-handler-in opts))
                ;; getQueue answers as the class of the queue the caller passed
                (vector-set! (jhost-state ex) 25
                  (cond ((not q) "executor-queue-view")
                        ((sync-queue? q) "executor-queue-view-sync")
                        ((and (jhost? q) (string=? (jhost-tag q) "abq")) "executor-queue-view-abq")
                        (else "executor-queue-view")))
                (when (and (jhost? q) (string=? (jhost-tag q) "jx-pbq"))
                  (executor-use-queue! (jhost-state ex) q))
                ex))))
          '("ThreadPoolExecutor" "java.util.concurrent.ThreadPoolExecutor"))
;; The four RejectedExecutionHandlers ThreadPoolExecutor nests. AbortPolicy is
;; what a pool with no handler of its own does (executor-rejected-throw);
;; getRejectedExecutionHandler answers one shared instance of it for such a pool.
(define (executor-shut-down? ex)
  (and (jhost? ex) (vector? (jhost-state ex)) (vector-ref (jhost-state ex) 0)))
(define (tpe-policy-reject kind r ex)
  (case kind
    ((abort) (executor-rejected-throw r ex))
    ;; runs the task on the thread that submitted it, unless the pool is shut down
    ((caller-runs) (unless (executor-shut-down? ex) (jolt-invoke (runnable->thunk r))) jolt-nil)
    ((discard) jolt-nil)
    ;; drops the oldest waiting task and submits this one again
    ((discard-oldest)
     (unless (executor-shut-down? ex)
       (executor-drop-oldest-waiting! (jhost-state ex))
       (executor-enqueue! ex (executor-task-job r) r))
     jolt-nil)))
;; The oldest task in the queue that no worker is on its way to take. The first
;; idle+starting tasks are the ones those workers will dequeue next (the JVM
;; hands them over directly and they are not in its queue), so the one to drop
;; is the next after them, if any.
;; The caller's own queue drops its head, as the JVM's getQueue().poll() does.
(define (executor-drop-oldest-waiting! st)
  (when (executor-own-queue st) (cd-call (executor-own-queue st) "poll"))
  (jolt-with-mutex (vector-ref st 2)
    (let ((k (fx+ (vector-ref st 9) (vector-ref st 12))))
      (when (fx>? (vector-ref st 10) k)
        (let* ((q (unbox (vector-ref st 1)))
               (all (append (car q) (reverse (cdr q)))))
          (set-car! q (let drop ((xs all) (i 0))
                        (if (fx=? i k) (cdr xs) (cons (car xs) (drop (cdr xs) (fx+ i 1))))))
          (set-cdr! q '())
          (vector-set! st 10 (fx- (vector-ref st 10) 1)))))))
;; The queued tasks as the caller handed them over, head first: an immediate
;; task's Runnable or Future (its entry's task), then the delayed ones. Under
;; the mutex.
(define (executor-queued-tasks st)
  (let* ((q (unbox (vector-ref st 1)))
         (entries (append (car q) (reverse (cdr q)))))
    (for-each executor-entry-task entries)       ; the futures made here get their numbers in order
    (append (map executor-entry-task entries) (vector-ref st 13))))
;; ThreadPoolExecutor.remove: take TASK out of the queue if it is still there,
;; matched by identity against what the caller handed over, and answer whether
;; it was. A shut-down pool whose queue this empties can then terminate.
(define (executor-remove-task! st task)
  (define own? (and (executor-own-queue st)
                    (jolt-truthy? (cd-call (executor-own-queue st) "remove" task))))
  (jolt-with-mutex (vector-ref st 2)
    (let* ((q (unbox (vector-ref st 1)))
           (all (append (car q) (reverse (cdr q))))
           (hit (find (lambda (e) (or (eq? (car e) task) (executor-entry-is? e task))) all))
           (found (cond (own? #t)
                        (hit (set-car! q (remq hit all))
                             (set-cdr! q '())
                             (vector-set! st 10 (fx- (vector-ref st 10) 1))
                             #t)
                        ((memq task (vector-ref st 13))
                         (vector-set! st 13 (remq task (vector-ref st 13)))
                         (vector-set! st 14 #f)
                         #t)
                        (else #f))))
      (when found
        (jolt-cv-wake! (vector-ref st 3))
        (jolt-cv-wake! (vector-ref st 11)))
      found)))
(for-each
  (lambda (p)
    (let ((tag (car p)) (kind (cadr p)))
      (register-host-methods! tag
        (list (cons "rejectedExecution" (lambda (self r ex) (tpe-policy-reject kind r ex)))))
      (for-each (lambda (nm) (register-class-ctor! nm (lambda () (make-jhost tag kind))))
                (cddr p))))
  '(("tpe-abort-policy" abort "ThreadPoolExecutor$AbortPolicy" "java.util.concurrent.ThreadPoolExecutor$AbortPolicy")
    ("tpe-caller-runs-policy" caller-runs "ThreadPoolExecutor$CallerRunsPolicy" "java.util.concurrent.ThreadPoolExecutor$CallerRunsPolicy")
    ("tpe-discard-policy" discard "ThreadPoolExecutor$DiscardPolicy" "java.util.concurrent.ThreadPoolExecutor$DiscardPolicy")
    ("tpe-discard-oldest-policy" discard-oldest "ThreadPoolExecutor$DiscardOldestPolicy" "java.util.concurrent.ThreadPoolExecutor$DiscardOldestPolicy")))
(define tpe-default-handler (make-jhost "tpe-abort-policy" 'abort))
;; .getQueue answers a live VIEW of the executor's internal queue — size reads
;; the real depth, remainingCapacity subtracts it from the advisory capacity
;; (Integer/MAX_VALUE without one). Honest for monitoring; not the caller's
;; ArrayBlockingQueue instance, which the executor does not use.
(define (executor-queue-depth ex)
  (let ((st (jhost-state ex)))
    (fx+ (executor-queued st) (length (vector-ref st 13)))))   ; the delayed tasks are queued too
(define executor-queue-view-methods
  (list (cons "size" (lambda (self) (executor-queue-depth (vector-ref (jhost-state self) 0))))
        (cons "isEmpty" (lambda (self) (fx=? 0 (executor-queue-depth (vector-ref (jhost-state self) 0)))))
        (cons "remainingCapacity" (lambda (self)
          (let* ((ex (vector-ref (jhost-state self) 0))
                 (cap (cond ((string=? (jhost-tag self) "executor-queue-view-sync") 0)
                            ;; a DelayedWorkQueue has room whatever it holds
                            ((string=? (jhost-tag self) "executor-queue-view-delayed") #f)
                            (else (vector-ref (jhost-state ex) 5)))))
            (if cap (max 0 (- cap (executor-queue-depth ex))) 2147483647))))
        ;; the work queue's tasks, head first, as the caller handed them over
        ;; (executor-queued-tasks): a snapshot, as the JVM's weakly consistent
        ;; iterators are
        (cons "toString" (lambda (self) (host-elems-tostring self (queue-view-tasks self))))
        (cons "toArray" (lambda (self . args) (cd-to-array (queue-view-tasks self) args)))
        (cons "iterator" (lambda (self) (make-jiterator (list->cseq (queue-view-tasks self)))))
        (cons "contains" (lambda (self x) (and (memq x (queue-view-tasks self)) #t)))
        (cons "peek" (lambda (self) (let ((ts (queue-view-tasks self))) (if (pair? ts) (car ts) jolt-nil))))
        (cons "remove" (lambda (self x)
          (executor-remove-task! (jhost-state (vector-ref (jhost-state self) 0)) x)))))
(define (queue-view-tasks view)
  (let ((st (jhost-state (vector-ref (jhost-state view) 0))))
    (jolt-with-mutex (vector-ref st 2) (executor-queued-tasks st))))
;; One tag per JVM class the work queue can be (class-hierarchy.ss): a fixed pool
;; runs over a LinkedBlockingQueue, a cached one over a SynchronousQueue, a
;; scheduled one over its DelayedWorkQueue, and a ThreadPoolExecutor over the
;; kind of queue it was given. The pool's own queue stands behind every one.
(define executor-queue-view-tags
  '("executor-queue-view" "executor-queue-view-sync" "executor-queue-view-abq"
    "executor-queue-view-delayed"))
;; A BlockingQueue is a Collection: str and pr see its tasks, and seq and count
;; walk the snapshot above, as they do the other blocking queues.
(define (executor-queue-view? x)
  (and (jhost? x) (member (jhost-tag x) executor-queue-view-tags) #t))
(for-each (lambda (tag)
            (register-host-methods! tag executor-queue-view-methods)
            (register-jutil-coll! tag 'coll queue-view-tasks))
          executor-queue-view-tags)
;; At the END of the arm walks: a rare value, whose predicate has no business in
;; every ArrayList's or HashSet's count (fastpathratio).
(register-seq-arm-last! executor-queue-view?
  (lambda (v) (let ((ts (queue-view-tasks v))) (if (null? ts) jolt-nil (list->cseq ts)))))
(register-count-arm-last! executor-queue-view?
  (lambda (v) (executor-queue-depth (vector-ref (jhost-state v) 0))))
(register-host-methods! "executor-service"
  (list (cons "getQueue" (lambda (self)
          (or (executor-own-queue (jhost-state self))
              (make-jhost (if (string=? (jhost-tag self) "scheduled-executor")
                              "executor-queue-view-delayed"
                              (vector-ref (jhost-state self) 25))
                          (vector self)))))
        ;; ThreadPoolExecutor's size accessors, which are how a caller (and the
        ;; test suite) can see the pool grow and retire at all. getActiveCount is
        ;; documented as approximate on the JVM and is approximate here for the
        ;; same reason: it is a live count read without stopping the pool.
        ;; getMaximumPoolSize of a cached pool answers Integer/MAX_VALUE, which is
        ;; the number the JVM's own newCachedThreadPool passes.
        (cons "getPoolSize" (lambda (self) (vector-ref (jhost-state self) 4)))
        ;; neither an idle worker nor one still starting (st 12, not yet at the
        ;; queue) is running a task
        (cons "getActiveCount" (lambda (self)
          (let ((st (jhost-state self)))
            (max 0 (fx- (vector-ref st 4) (fx+ (vector-ref st 9) (vector-ref st 12)))))))
        (cons "getCorePoolSize" (lambda (self) (vector-ref (jhost-state self) 6)))
        (cons "getMaximumPoolSize" (lambda (self) (vector-ref (jhost-state self) 7)))
        (cons "getCompletedTaskCount" (lambda (self) (vector-ref (jhost-state self) 21)))
        (cons "getRejectedExecutionHandler" (lambda (self) (or (vector-ref (jhost-state self) 23) tpe-default-handler)))
        (cons "setRejectedExecutionHandler" (lambda (self h)
          (when (jolt-nil? h) (throw-jvm (quote NullPointerException) jolt-nil))
          (vector-set! (jhost-state self) 23 h)
          jolt-nil))
        (cons "toString" (lambda (self) (executor-to-string self)))))
;; The rest of ThreadPoolExecutor's sizing surface. setCorePoolSize starts a
;; worker for each queued task the raise can take while the pool is below the
;; new core, as the JVM's does, and a
;; lowered core lets the idle workers above it retire after the keep-alive.
(define (executor-set-core! self n)
  (let* ((st (jhost-state self)) (n (jnum->exact n)))
    (when (or (< n 0) (> n (vector-ref st 7))) (throw-jvm 'IllegalArgumentException jolt-nil))
    (let ((spawns (jolt-with-mutex (vector-ref st 2)
                    (let ((old (vector-ref st 6)))
                      (vector-set! st 6 n)
                      (jolt-cv-wake! (vector-ref st 3))
                      (let loop ((k (min (max 0 (- n old)) (max 0 (- n (vector-ref st 4))) (executor-queue-depth self))) (got 0))
                        (if (and (> k 0) (executor-claim-worker! st))
                            (loop (- k 1) (+ got 1))
                            got))))))
      (do ((i 0 (+ i 1))) ((= i spawns)) (executor-spawn-worker! st))
      jolt-nil)))
;; prestartCoreThread: one more core worker, if the pool is below core.
(define (executor-prestart-core! st)
  (and (jolt-with-mutex (vector-ref st 2)
         (and (fx<? (vector-ref st 4) (vector-ref st 6)) (executor-claim-worker! st)))
       (begin (executor-spawn-worker! st) #t)))
(register-host-methods! "executor-service"
  (list
        (cons "remove" (lambda (self task) (executor-remove-task! (jhost-state self) task)))
        (cons "getThreadFactory" (lambda (self)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 2)
              (or (vector-ref st 17)
                  (let ((f (make-default-thread-factory))) (vector-set! st 17 f) f))))))
        (cons "setThreadFactory" (lambda (self f)
          (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
          (let ((st (jhost-state self))) (jolt-with-mutex (vector-ref st 2) (vector-set! st 17 f)))
          jolt-nil))
        (cons "getLargestPoolSize" (lambda (self) (vector-ref (jhost-state self) 24)))
        ;; completed + running + queued, approximate as the JVM's is
        (cons "getTaskCount" (lambda (self)
          (let ((st (jhost-state self)))
            (jolt-with-mutex (vector-ref st 2)
              (+ (vector-ref st 21)
                 (max 0 (fx- (vector-ref st 4) (fx+ (vector-ref st 9) (vector-ref st 12))))
                 (executor-queued st) (length (vector-ref st 13)))))))
        (cons "setCorePoolSize" executor-set-core!)
        (cons "setMaximumPoolSize" (lambda (self n)
          (let ((st (jhost-state self)) (n (jnum->exact n)))
            (when (or (<= n 0) (< n (vector-ref st 6))) (throw-jvm 'IllegalArgumentException jolt-nil))
            (jolt-with-mutex (vector-ref st 2)
              (vector-set! st 7 n)
              (when (executor-surplus? st) (jolt-cv-wake! (vector-ref st 3))))   ; the idle ones leave
            jolt-nil)))
        (cons "getKeepAliveTime" (lambda (self unit)
          (let ((ms (or (vector-ref (jhost-state self) 8) 0)))
            (tu-from-nanos unit (* ms 1000000)))))
        (cons "setKeepAliveTime" (lambda (self n unit)
          (let ((st (jhost-state self)) (ms (tu->ms n unit)))
            (when (< ms 0) (throw-jvm 'IllegalArgumentException jolt-nil))
            (when (and (= ms 0) (vector-ref st 19))
              (throw-jvm 'IllegalArgumentException "Core threads must have nonzero keep alive times"))
            (jolt-with-mutex (vector-ref st 2)
              (vector-set! st 8 ms)
              (jolt-cv-wake! (vector-ref st 3)))
            jolt-nil)))
        (cons "prestartCoreThread" (lambda (self) (executor-prestart-core! (jhost-state self))))
        (cons "prestartAllCoreThreads" (lambda (self)
          (let loop ((n 0)) (if (executor-prestart-core! (jhost-state self)) (loop (+ n 1)) n))))
        (cons "isTerminating" (lambda (self)
          (and (vector-ref (jhost-state self) 0)
               (not (jolt-truthy? (record-method-dispatch self "isTerminated" jolt-nil))))))))
;; ThreadPoolExecutor.toString: Object's, then the run state and the four counts
(define (executor-to-string self)
  (let ((st (jhost-state self)))
    (string-append (host-object-tostring self)
                   "[" (cond ((not (vector-ref st 0)) "Running")
                             ((jolt-truthy? (record-method-dispatch self "isTerminated" jolt-nil)) "Terminated")
                             (else "Shutting down"))
                   ", pool size = " (number->string (vector-ref st 4))
                   ", active threads = " (number->string (record-method-dispatch self "getActiveCount" jolt-nil))
                   ", queued tasks = " (number->string (executor-queue-depth self))
                   ", completed tasks = " (number->string (vector-ref st 21)) "]")))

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
;;   5 due      the mono-millis the task is next due, 0 for one without a delay: that one
;;              is due before any with a delay, and nothing else asks when it came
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
(define (sf-due sf) (vector-ref (jhost-state sf) 5))
(define (sf-periodic? sf) (not (eqv? 0 (vector-ref (jhost-state sf) 6))))
(define (sf-settled? sf)
  (let ((st (jhost-state sf)))
    (jolt-with-mutex (vector-ref st 3) (j-future-settled? (vector-ref st 0)))))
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
;; (canRunInCurrentRunState). So is one shutdownNow handed back, if its .run is
;; called.
(define (scheduled-future-run! sf pool-st)
  (let ((st (jhost-state sf)))
   (jolt-held
    (when (or (executor-stopping? pool-st) (and (vector-ref pool-st 0) (sf-periodic? sf)))
      (j-future-cancel! sf))
    (when (jolt-with-mutex (vector-ref st 3)
            (and (eq? (vector-ref st 0) 'new)
                 (begin (vector-set! st 0 'running) (task-runner-set! sf) #t)))
      (let* ((r (jolt-call-program (lambda () (jolt-invoke (vector-ref st 7)))))
             (again? (jolt-with-mutex (vector-ref st 3)
                       (task-runner-clear! sf)
                       (let ((again? (cond ((eq? (vector-ref st 0) 'cancelled) #f)
                                           ((not (car r)) (vector-set! st 2 (cdr r)) (vector-set! st 0 'done) #f)
                                           ((sf-periodic? sf) (vector-set! st 0 'new) #t)
                                           (else (vector-set! st 1 (cdr r)) (vector-set! st 0 'done) #f))))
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
                  (else (sf-advance! sf) (executor-delayed-add! pool-st sf))))))))))
;; The three methods' shared entry. A negative delay is now, as on the JVM; a nil task
;; is its NullPointerException.
(define (executor-schedule! self task delay unit period-ms)
  (executor-schedule-thunk! self (executor-task-thunk task) (max 0 (tu->ms delay unit)) period-ms))
;; A one-shot with no delay, which submit gives too, is due after all that is due already:
;; it goes into the queue the other pools use, where a task is added in one step.
(define (executor-schedule-thunk! self thunk delay-ms period-ms)
  (let* ((st (jhost-state self))
         (now? (and (eqv? 0 delay-ms) (eqv? 0 period-ms)))
         (due (if now? 0 (mono-deadline delay-ms)))
         (sf (make-scheduled-future (carry-load-record thunk) due period-ms 0 st)))
    (executor-delayed-execute! self sf (and now? (scheduled-entry sf st)))
    sf))
;; execute's: the same, with the future left out (executor-entry-task).
(define (executor-schedule-unseen! self thunk)
  (executor-delayed-execute! self #f
    (executor-entry (executor-runnable-job (carry-load-record thunk)) (jhost-state self))))
(define (scheduled-entry sf st) (executor-entry (lambda () (scheduled-future-run! sf st)) sf))
;; The JVM's delayedExecute: put the task in the queue, when it has an ENTRY for that, or
;; its future SF in the delayed list, or after shutdown reject it. A handler that does not
;; throw leaves the caller a future nothing runs.
(define (executor-delayed-execute! self sf entry)
  (let* ((st (jhost-state self))
         ;; spawn, or the task that is rejected, or #f
         (action (jolt-with-mutex (vector-ref st 2)
                   (when sf (vector-set! (jhost-state sf) 8 (executor-next-seq! st)))
                   (cond ((vector-ref st 0) (or sf (executor-entry-task entry)))
                         (else
                          (if entry (executor-queue-undelayed! st entry) (executor-delayed-add! st sf))
                          (and (executor-prestart! st) 'spawn))))))
    (cond ((eq? action 'spawn) (executor-spawn-worker! st))
          (action (executor-reject-shut! self action)))))
;; A worker takes what is in the queue before it looks at the delayed list, so the delayed
;; tasks that are due by now go in first.
(define (executor-queue-undelayed! st entry)
  (let loop ()
    (when (executor-delayed-due? st)
      (executor-queue-job! st (scheduled-entry (executor-delayed-pop! st) st) 'queue)
      (loop)))
  (executor-queue-job! st entry 'queue))
;; The number of a scheduled pool's next future, with the mutex held.
(define (executor-next-seq! st)
  (let ((n (vector-ref st 15)))
    (vector-set! st 15 (fx+ n 1))
    n))
;; The JVM's ensurePrestart: claim a core worker for what was queued, or one worker for a
;; pool of core 0. Answers whether there is one to start.
(define (executor-prestart! st)
  (and (or (fx<? (vector-ref st 4) (vector-ref st 6)) (fx=? 0 (vector-ref st 4)))
       (executor-claim-worker! st)))
;; The period, validated on the amount as GIVEN (the JVM throws a bare
;; IllegalArgumentException for period <= 0) and floored at the clock's 1ms after
;; conversion; SIGN is +1 for fixed-rate and -1 for fixed-delay.
(define (scheduled-period-ms period unit sign)
  (unless (and (number? period) (> period 0))
    (throw-jvm (quote IllegalArgumentException) jolt-nil))
  (* sign (max 1 (tu->ms period unit))))
;; The virtual-thread-per-task executor is the same state vector as a pool's
;; (slot 22 set), so it shares the executor-service table; the tag differs only
;; for the class it reports: java.util.concurrent.ThreadPerTaskExecutor, which is
;; an ExecutorService but NOT a ThreadPoolExecutor.
(alias-host-methods! "vthread-executor" "executor-service")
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
    (when (and (vector? pool-st) (stpe-remove-on-cancel? pool-st)
               (not (executor-take-queued! pool-st sf)))
      (jolt-with-mutex (vector-ref pool-st 2)
        (let ((d (vector-ref pool-st 13)))
          (vector-set! pool-st 13 (remq sf d))
          ;; the head left: the worker timing it re-polls, so a shut-down pool
          ;; with nothing left delayed terminates now, as remove's tryTerminate does
          (when (and (pair? d) (eq? (car d) sf))
            (vector-set! pool-st 14 #f)
            (jolt-cv-wake! (vector-ref pool-st 3))))))))
(derive-host-methods! "scheduled-executor" "executor-service"
  (list (cons "setRemoveOnCancelPolicy" (lambda (self v)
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
;; --- ForkJoinPool -------------------------------------------------------------
;; The pool behind promesa's default executor (ForkJoinPool/commonPool) and its
;; forkjoin-executor. It is jolt's executor service under the ForkJoinPool class:
;; submit, execute, invokeAll, shutdown and awaitTermination work as they do for
;; a ThreadPoolExecutor, with daemon workers that start as tasks arrive, up to
;; the parallelism, and retire after the keep-alive (60 seconds by default, the
;; JDK's). There is no work stealing and no ForkJoinTask: a task runs on a
;; worker like any other pool's, or on the one that waits for it, and a blocked
;; worker has another in its place (jolt-managed-wait).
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
    (let ((pool (make-executor* "forkjoin-pool" 0 n keep-ms #f #t
                                (if (and factory (not (fj-default-factory? factory)))
                                    factory
                                    (make-fj-names)))))
      (vector-set! (jhost-state pool) 27 0)
      pool)))
;; Its threads are named as the JDK's: ForkJoinPool-N-worker-M, the N-th pool made, and
;; in the common pool, which CompletableFuture's async stages run in too on the JVM,
;; ForkJoinPool.commonPool-worker-M.
(define fj-pools 0)
(define (make-fj-names)
  (let ((n (jolt-with-mutex default-tf-mu (set! fj-pools (+ fj-pools 1)) fj-pools)))
    (make-naming-factory (string-append "ForkJoinPool-" (number->string n) "-worker-"))))
(define fj-common-names (make-naming-factory "ForkJoinPool.commonPool-worker-"))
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
      (let ((p (make-forkjoin-pool (fj-common-parallelism) fj-common-names fj-default-keep-alive-ms)))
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
       '("submit" "execute" "invokeAny" "isShutdown" "isTerminated"
         "awaitTermination" "getPoolSize" "getActiveCount" "toString")))
(register-host-methods! "forkjoin-pool"
  (list ;; no interrupt ends the untimed one, which joins its tasks
        (cons "invokeAll" (lambda (self tasks . timeout)
          (if (null? timeout)
              (executor-invoke-all self tasks #f #f)
              (apply (host-method-ref "executor-service" "invokeAll") self tasks timeout))))
        (cons "getParallelism" (lambda (self) (vector-ref (jhost-state self) 7)))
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
;; ScheduledThreadPoolExecutor ctor: (corePoolSize [factory] [handler]).
(for-each (lambda (nm) (register-class-ctor! nm
            (lambda (core-n . rest) (make-scheduled-executor (jnum->exact core-n) rest))))
          '("ScheduledThreadPoolExecutor" "java.util.concurrent.ScheduledThreadPoolExecutor"))
;; The future's own members over the j-future's: Delayed's getDelay (remaining
;; time in UNIT, negative once overdue, truncated toward zero as TimeUnit.convert
;; truncates), Comparable's compareTo (queue order), isPeriodic, and
;; RunnableScheduledFuture's run — the task on the caller's thread, which is how a
;; task shutdownNow handed back is run, and which re-queues a periodic one only
;; into a pool that is still open.
(derive-host-methods! "scheduled-future" "j-future"
  (list (cons "getDelay" (lambda (self unit)
          (let ((ms (if (eqv? 0 (sf-due self)) 0 (mono-ms-until (sf-due self)))))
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

;; --- java.util.concurrent.CompletableFuture ----------------------------------
;; A settable Future whose completion drives a graph of dependent stages. State:
;;   #(result mutex condition dependents)
;; result is cf-pending until the future settles, then the value itself (nil is
;; jolt-nil, so false and nil results need no box) or a cf-alt carrying the
;; throwable — the JVM's AltResult, and for the same reason: a result slot that
;; holds either a value or a failure, written once under the mutex.
;;
;; DEPENDENTS are procedures of one argument, the result, pushed onto a list while
;; the future is pending and run by whichever call settles it, AFTER the mutex is
;; released. One registered once the future has settled runs at once in the
;; registering thread instead. Both decisions are taken under the mutex, so each
;; runs exactly once: either it was on the list when the settle took it, or
;; the registrar saw the result and ran it itself.
;;
;; A dependent settles a stage of its own, whose dependents are then to run. It does not
;; run them but answers them (cf-put!), and the call that began it all runs them in a
;; loop (cf-run!), so a chain may be of any length. The order is the JVM's postComplete's:
;; the list is a stack, so the dependents of the future settled first run newest first,
;; and those of each stage settled on the way oldest first, before what was left to run.
;; A stage with a result of its own by then, completed or cancelled by hand, does not
;; have its function called.
;;
;; THE EXCEPTION WRAPPING is the JVM's, and it is what most code catching around
;; a CompletableFuture depends on, so it is spelled out:
;;   - completeExceptionally / failedFuture / orTimeout store the throwable RAW;
;;   - a dependent stage stores a failure WRAPPED in CompletionException, once
;;     (a failure that already is one is reused, not wrapped again), and so does
;;     supplyAsync's own failure;
;;   - get throws ExecutionException over the underlying cause (unwrapping one
;;     CompletionException), join and getNow throw CompletionException (wrapping
;;     a raw failure), and a CancellationException is rethrown as is by both;
;;   - exceptionally / handle / whenComplete hand their function the stored
;;     throwable: raw on the stage that failed, the CompletionException on a
;;     stage downstream of it.
;;
;; get is interruptible, as every jolt wait a JVM caller can name is (locks.ss,
;; jolt-cv-wait-interruptibly); join is NOT, on the JVM or here: it keeps waiting
;; and leaves the interrupt flag set. Both park a fiber rather than block its
;; carrier, through the same seam.
(define-record-type cf-alt (fields ex) (nongenerative jolt-cf-alt-v1))
(define cf-pending (list 'cf-pending))
(define cf-timed-out (list 'cf-timed-out))
(define (cf-pending? r) (eq? r cf-pending))
(define (make-cf* r) (make-jhost "completable-future" (vector r (make-mutex) (jolt-make-cv) '())))
(define (make-cf) (make-cf* cf-pending))
(define (cf? x) (and (jhost? x) (string=? (jhost-tag x) "completable-future")))
;; E with the future's mutex held, by the pair of locks.ss rather than jolt-with-mutex,
;; whose winds are a tenth of what completing a stage takes. For an E that cannot raise and
;; does not park.
(define-syntax cf-locked
  (syntax-rules ()
    ((_ st e)
     (let ((mu (vector-ref st 1)))
       (jolt-lock! mu)
       (let ((r e)) (jolt-unlock! mu) r)))))
;; The result, read under the mutex: it is published by another thread, and the
;; lock is what orders the read after the write on a weakly-ordered machine.
(define (cf-result c)
  (let ((st (jhost-state c))) (cf-locked st (vector-ref st 0))))
;; Whether C has none yet, which needs no lock: a result this thread has not seen is one
;; that came a moment later.
(define (cf-unsettled? c) (cf-pending? (vector-ref (jhost-state c) 0)))

;; Class tests on a stored throwable, by the class graph like a catch clause.
(define (cf-exc-isa? x simple)
  (and (jolt-ex-info-record? x) (exception-isa? (ex-info-class x) simple)))
(define (cf-cancellation? x) (cf-exc-isa? x "CancellationException"))
(define (cf-completion? x) (cf-exc-isa? x "CompletionException"))
(define (cf-cause x) (if (jolt-ex-info-record? x) (throwable-cause x) jolt-nil))
(define (cf-npe) (throw-jvm 'NullPointerException jolt-nil))

;; new CompletionException(x): the message is x.toString(), as Throwable(cause) makes it.
(define (cf-completion-exception x)
  (jolt-host-throwable "java.util.concurrent.CompletionException" (jolt-str-piece x) x))
(define (cf-new-cancellation)
  (jolt-host-throwable "java.util.concurrent.CancellationException" jolt-nil))
;; encodeThrowable(x): a failure a dependent stage stores.
(define (cf-encode-throwable x)
  (make-cf-alt (if (cf-completion? x) x (cf-completion-exception x))))
;; encodeRelay(r): a source's result carried into a dependent — a value as is, a
;; raw failure wrapped, an already-wrapped one reused (the same AltResult).
(define (cf-encode-relay r)
  (if (and (cf-alt? r) (not (cf-completion? (cf-alt-ex r))))
      (make-cf-alt (cf-completion-exception (cf-alt-ex r)))
      r))

;; Make R — a value or a cf-alt — the result of C. What that leaves to run, a list of
;; (dependent . R) with the newest first; #f if C has a result. FORCE? is obtrude's
;; overwrite of one.
(define (cf-put! c r force?)
  (let* ((st (jhost-state c))
         (deps (cf-locked st
                 (and (or force? (cf-pending? (vector-ref st 0)))
                      (let ((ds (vector-ref st 3)))
                        (vector-set! st 0 r)
                        (vector-set! st 3 '())
                        (jolt-cv-wake! (vector-ref st 2))
                        ds)))))
    (and deps (map-flat (lambda (d) (cons d r)) deps))))
;; Make what the program's THUNK answers the result of D, or the failure it throws, wrapped.
(define (cf-put-answer! d thunk)
  (let ((r (jolt-call-program thunk)))
    (cf-put! d (if (car r) (cdr r) (cf-encode-throwable (jolt-unwrap-throw (cdr r)))) #f)))
;; Have DEPENDENT called with C's result once it has one. What there is to run now: it, if
;; C had one, else #f.
(define (cf-then! c dependent)
  (let* ((st (jhost-state c))
         (r (cf-locked st
              (let ((r (vector-ref st 0)))
                (when (cf-pending? r)
                  (vector-set! st 3 (cons dependent (vector-ref st 3))))
                r))))
    (if (cf-pending? r) #f (list (cons dependent r)))))
;; Run the work E answers and all that it leaves. In a hold (rt.ss jolt-held), E too: a
;; dependent taken off a list and not run is a stage waited for for ever.
(define-syntax cf-run
  (syntax-rules () ((_ e) (jolt-held (cf-run! e)))))
(define (cf-run! work)
  (let loop ((work (or work '())))
    (when (pair? work)
      (let ((left ((caar work) (cdar work))))
        (loop (if (pair? left)
                  (fold-left (lambda (work d) (cons d work)) (cdr work) left)
                  (cdr work)))))))

;; Settle C with R and run its dependents, on the calling thread. #t iff this call did it.
(define (cf-settle! c r force?)
  (jolt-held
    (let ((work (cf-put! c r force?)))
      (and work (begin (cf-run! work) #t)))))
;; Have DEPENDENT called with C's result, at once if it has one. That needs no hold: the
;; stage DEPENDENT settles is one that nobody has yet, let alone waits for.
(define (cf-when-done! c dependent) (cf-run! (cf-then! c dependent)))

;; The functional-interface argument of a stage method — a Clojure fn, or a
;; reified Function/Supplier/Consumer/Runnable/BiFunction/BiConsumer — goes
;; through jolt-fi-call (host-static-classes.ss), named for its one method.
(define cf-fn-call jolt-fi-call)
(define (cf-require! x) (when (jolt-nil? x) (cf-npe)) x)

;; The async pool: the JVM's is ForkJoinPool.commonPool. jolt's is a cached pool
;; (the one newCachedThreadPool builds), made on first use, whose workers do not
;; hold the process open — the commonPool's are daemons too.
(define cf-default-pool #f)
(define cf-default-pool-mu (make-mutex))
(define (cf-default-executor)
  (jolt-with-mutex cf-default-pool-mu
    ;; daemon workers, named as the commonPool's are
    (unless cf-default-pool (set! cf-default-pool (make-cached-executor #t fj-common-names)))
    cf-default-pool))
;; Hand THUNK to an Executor: 'default is the async pool, anything else answers
;; execute(Runnable) — a pool shim, a delayedExecutor, a reified Executor. The
;; thunk is a jolt fn, so it is a Runnable to code that calls (.run r).
(define (cf-execute! exec thunk)
  (let ((e (if (eq? exec 'default) (cf-default-executor) exec)))
    (record-method-dispatch e "execute" (jolt-list (lambda () (thunk) jolt-nil)))))
;; Do WORK, which gives D its result, inline (EXEC #f) or on EXEC, and answer what is left
;; to run; not when D has one, now or by the time EXEC comes to it. An executor that
;; refuses the task (a shut-down pool) fails D with the rejection, as the JVM's claim()
;; does.
(define (cf-fire! d exec work)
  (define (work-if-pending) (and (cf-unsettled? d) (work)))
  (cond ((not exec) (work-if-pending))
        ((not (cf-unsettled? d)) #f)
        (else
         (let ((r (jolt-call-program (lambda () (cf-execute! exec (lambda () (cf-run (work-if-pending))))))))
           (if (car r) #f (cf-put! d (cf-encode-throwable (jolt-unwrap-throw (cdr r))) #f))))))
;; The two overloads of an *Async method: without an Executor it is the async
;; pool, with one it is that (a nil one is a NullPointerException). G takes the
;; executor ahead of the function; a two-stage method passes the other stage.
(define (cf-async-1 g)
  (case-lambda ((self f) (g self 'default f))
               ((self f e) (g self (cf-require! e) f))))
(define (cf-async-2 g)
  (case-lambda ((self o f) (g self o 'default f))
               ((self o f e) (g self o (cf-require! e) f))))

;; Another CompletionStage argument, as the CompletableFuture its methods read.
(define (cf-as-cf x)
  (cond ((cf? x) x)
        ((jolt-nil? x) (cf-npe))
        ((iface-method x "toCompletableFuture" 1)
         (cf-as-cf (record-method-dispatch x "toCompletableFuture" jolt-nil)))
        (else (throw-jvm 'ClassCastException
                         (string-append "class " (guard (e (#t "?")) (jolt-class-label x))
                                        " cannot be cast to class java.util.concurrent.CompletionStage")))))

;; reportGet / reportJoin: a settled result as get and join answer it.
(define (cf-report-get r)
  (if (cf-alt? r)
      (let ((x (cf-alt-ex r)))
        (if (cf-cancellation? x)
            (jolt-throw x)
            (let ((x (if (and (cf-completion? x) (not (jolt-nil? (cf-cause x)))) (cf-cause x) x)))
              (jolt-throw (jolt-host-throwable "java.util.concurrent.ExecutionException"
                                               (jolt-str-piece x) x)))))
      r))
(define (cf-report-join r)
  (if (cf-alt? r)
      (let ((x (cf-alt-ex r)))
        (jolt-throw (if (or (cf-cancellation? x) (cf-completion? x)) x (cf-completion-exception x))))
      r))

;; The wait: the result, or cf-timed-out. WHO as jolt-cv-await-settled takes it.
(define (cf-await c who deadline)
  (let ((st (jhost-state c)))
    (define (wait)
      (jolt-cv-await-settled who (vector-ref st 1) (vector-ref st 2) deadline
        (lambda (timed-out?)
          (let ((r (vector-ref st 0)))
            (cond ((not (cf-pending? r)) r)
                  (timed-out? cf-timed-out)
                  (else jolt-cv-again))))))
    (if (cf-pending? (vector-ref st 0)) (jolt-managed-wait wait) (wait))))
(define (cf-timeout-throw)
  (jolt-throw (jolt-host-throwable "java.util.concurrent.TimeoutException" jolt-nil)))
;; get and its timed overload, in the shape future-shim-get* hands deref.
(define (cf-get* c ms on-timeout)
  (let ((r (cf-await c "CompletableFuture.get" (and ms (ms->timeout ms)))))
    (if (eq? r cf-timed-out) (on-timeout) (cf-report-get r))))

(define (cf-cancelled? c)
  (let ((r (cf-result c))) (and (cf-alt? r) (cf-cancellation? (cf-alt-ex r)))))

;; --- the stage methods --------------------------------------------------------
;; thenApply / thenAccept / thenRun and their Async forms. A failure is carried
;; to the dependent inline, without the executor — the JVM propagates before it
;; claims — and only the function call goes to the executor.
(define (cf-uni src exec f kind)
  (cf-require! f)
  (let ((d (make-cf)))
    (cf-when-done! src
      (lambda (r)
        (if (cf-alt? r)
            (cf-put! d (cf-encode-relay r) #f)
            (cf-fire! d exec
              (lambda ()
                (cf-put-answer! d
                  (lambda ()
                    (case kind
                      ((apply) (cf-fn-call f "apply" r))
                      ((accept) (cf-fn-call f "accept" r) jolt-nil)
                      (else (cf-fn-call f "run") jolt-nil)))))))))
    d))

;; thenCombine / thenAcceptBoth / runAfterBoth: a dependent of both sides, which does its
;; work when it finds both settled. Then the first failure in (this, other) order wins, or
;; the function runs. The claim box makes the second call a no-op.
(define (cf-both a other exec f kind)
  (cf-require! f)
  (let ((b (cf-as-cf other)) (d (make-cf)) (claimed (box #f)))
    (define (fire r s)
      (cond ((or (cf-pending? r) (cf-pending? s) (not (sa-box-cas! claimed #f #t))) #f)
            ((cf-alt? r) (cf-put! d (cf-encode-relay r) #f))
            ((cf-alt? s) (cf-put! d (cf-encode-relay s) #f))
            (else
             (cf-fire! d exec
               (lambda ()
                 (cf-put-answer! d
                   (lambda ()
                     (case kind
                       ((apply) (cf-fn-call f "apply" r s))
                       ((accept) (cf-fn-call f "accept" r s) jolt-nil)
                       (else (cf-fn-call f "run") jolt-nil)))))))))
    (cf-when-done! a (lambda (r) (fire r (cf-result b))))
    (cf-when-done! b (lambda (s) (fire (cf-result a) s)))
    d))

;; applyToEither / acceptEither / runAfterEither: whichever side settles first,
;; this one if both already have. The claim box makes the loser a no-op.
(define (cf-either a other exec f kind)
  (cf-require! f)
  (let* ((b (cf-as-cf other)) (d (make-cf)) (claimed (box #f))
         (fire (lambda (r)
                 (cond ((not (sa-box-cas! claimed #f #t)) #f)
                       ((cf-alt? r) (cf-put! d (cf-encode-relay r) #f))
                       (else
                        (cf-fire! d exec
                          (lambda ()
                            (cf-put-answer! d
                              (lambda ()
                                (case kind
                                  ((apply) (cf-fn-call f "apply" r))
                                  ((accept) (cf-fn-call f "accept" r) jolt-nil)
                                  (else (cf-fn-call f "run") jolt-nil)))))))))))
    (cf-when-done! a fire)
    (cf-when-done! b fire)
    d))

;; Give D the result, relayed, of the stage that F answers for ARG, or the failure F throws:
;; thenCompose's work.
(define (cf-put-stage! d f arg)
  (let ((g (jolt-call-program
             (lambda ()
               (let ((g (cf-fn-call f "apply" arg)))
                 (if (jolt-nil? g)
                     (throw-jvm 'NullPointerException
                                "Cannot invoke \"java.util.concurrent.CompletionStage.toCompletableFuture()\" because the return value of \"java.util.function.Function.apply(Object)\" is null")
                     (cf-as-cf g)))))))
    (if (car g)
        (cf-then! (cdr g) (lambda (r) (cf-put! d (cf-encode-relay r) #f)))
        (cf-put! d (cf-encode-throwable (jolt-unwrap-throw (cdr g))) #f))))

(define (cf-compose src exec f)
  (cf-require! f)
  (let ((d (make-cf)))
    (cf-when-done! src
      (lambda (r)
        (if (cf-alt? r)
            (cf-put! d (cf-encode-relay r) #f)
            (cf-fire! d exec (lambda () (cf-put-stage! d f r))))))
    d))

(define (cf-exceptionally-compose src exec f)
  (cf-require! f)
  (let ((d (make-cf)))
    (cf-when-done! src
      (lambda (r)
        (if (cf-alt? r)
            (cf-fire! d exec (lambda () (cf-put-stage! d f (cf-alt-ex r))))
            (cf-put! d r #f))))
    d))

;; handle: the function sees (value, nil) or (nil, the stored throwable) and its
;; answer is the dependent's value.
(define (cf-handle src exec f)
  (cf-require! f)
  (let ((d (make-cf)))
    (cf-when-done! src
      (lambda (r)
        (cf-fire! d exec
          (lambda ()
            (cf-put-answer! d
              (lambda ()
                (if (cf-alt? r)
                    (cf-fn-call f "apply" jolt-nil (cf-alt-ex r))
                    (cf-fn-call f "apply" r jolt-nil))))))))
    d))

;; whenComplete: the action sees what handle's function sees; the dependent
;; keeps the source's result, unless the action throws over a NORMAL result,
;; which then fails the dependent. Over a failure the action's throw is added to
;; that failure as suppressed, as the JDK does.
(define (cf-when-complete src exec f)
  (cf-require! f)
  (let ((d (make-cf)))
    (cf-when-done! src
      (lambda (r)
        (cf-fire! d exec
          (lambda ()
            (let* ((a (jolt-call-program
                        (lambda ()
                          (if (cf-alt? r)
                              (cf-fn-call f "accept" jolt-nil (cf-alt-ex r))
                              (cf-fn-call f "accept" r jolt-nil)))))
                   (thrown (and (not (car a)) (jolt-unwrap-throw (cdr a)))))
              (when (and thrown (cf-alt? r) (not (eq? thrown (cf-alt-ex r))))
                (throwable-add-suppressed! (cf-alt-ex r) thrown))
              (cf-put! d
                       (if (and thrown (not (cf-alt? r)))
                           (cf-encode-throwable thrown)
                           (cf-encode-relay r))
                       #f))))))
    d))

;; exceptionally: a value passes through inline; a failure goes to the function.
(define (cf-exceptionally src exec f)
  (cf-require! f)
  (let ((d (make-cf)))
    (cf-when-done! src
      (lambda (r)
        (if (cf-alt? r)
            (cf-fire! d exec
              (lambda () (cf-put-answer! d (lambda () (cf-fn-call f "apply" (cf-alt-ex r))))))
            (cf-put! d r #f))))
    d))

;; supplyAsync / runAsync / completeAsync. An executor that refuses the task
;; raises to the caller here, as it does on the JVM.
(define (cf-async-supply d s exec kind)
  (cf-require! s)
  (cf-execute! exec
    (lambda ()
      (cf-run
        (and (cf-pending? (cf-result d))
             (cf-put-answer! d
               (lambda ()
                 (if (eq? kind 'supply) (cf-fn-call s "get") (begin (cf-fn-call s "run") jolt-nil))))))))
  d)

(define (cf-stage-list args)
  (let ((xs (if (and (= 1 (length args)) (not (cf? (car args))))
                (let ((s (jolt-seq (cf-require! (car args)))))
                  (if (jolt-nil? s) '() (seq->list s)))
                args)))
    (let loop ((xs xs) (acc '()))
      (if (null? xs) (reverse acc) (loop (cdr xs) (cons (cf-as-cf (car xs)) acc))))))

;; allOf: settles once every stage has, with nil, or with the first failure in
;; argument order (the JVM's tree of pairwise relays prefers the left side at
;; every node, which is the same thing).
(define (cf-all-of cfs)
  (let ((d (make-cf)) (left (box (length cfs))))
    (if (null? cfs)
        (cf-settle! d jolt-nil #f)
        (for-each
          (lambda (c)
            (cf-when-done! c
              (lambda (_)
                (and (let retry ()
                       (let ((n (unbox left)))
                         (if (box-cas! left n (fx- n 1)) (fx=? n 1) (retry))))
                     (cf-put! d
                              (let loop ((cs cfs))
                                (if (null? cs)
                                    jolt-nil
                                    (let ((r (cf-result (car cs))))
                                      (if (cf-alt? r) (cf-encode-relay r) (loop (cdr cs))))))
                              #f)))))
          cfs))
    d))
;; anyOf: the first stage to settle, and of stages already settled the first in
;; argument order (each registers in turn, and one already settled fires as it
;; registers). Of none, a future that never completes.
(define (cf-any-of cfs)
  (let ((d (make-cf)))
    (for-each (lambda (c) (cf-when-done! c (lambda (r) (cf-put! d (cf-encode-relay r) #f)))) cfs)
    d))

;; orTimeout / completeOnTimeout. The deadline is the shared timer's (async.ss),
;; and the settle is handed to the async pool rather than run on the timer
;; thread, so dependents never run there; settling the future cancels the timer.
(define (cf-on-timeout! self amount unit r)
  (when (cf-pending? (cf-result self))
    (let ((e (jolt-timer-at! (ms->deadline-millis (tu->ms amount unit))
               (lambda () (cf-execute! 'default (lambda () (cf-settle! self (r) #f)))))))
      (cf-when-done! self (lambda (_) (jolt-timer-cancel! e) #f))))
  self)

;; CompletableFuture.delayedExecutor(delay, unit[, executor]): an Executor that
;; hands each task to the base executor once the delay has passed.
(define (make-cf-delayed-executor amount unit base)
  (make-jhost "cf-delayed-executor" (vector (tu->ms amount unit) base)))
(register-host-methods! "cf-delayed-executor"
  (list (cons "execute" (lambda (self r)
          (cf-require! r)
          (let ((st (jhost-state self)))
            (jolt-timer-at! (ms->deadline-millis (vector-ref st 0))
              (lambda ()
                (jolt-run-program
                  (lambda () (cf-execute! (vector-ref st 1) (lambda () (cf-fn-call r "run"))))))))
          jolt-nil))
        (cons "toString" host-object-tostring)))

;; java.util.concurrent.Future.State, what state() answers: an enum, so each
;; constant is one object and = compares them by identity.
(define future-state-constants
  (map (lambda (nm) (cons nm (make-jhost "future-state" nm)))
       '("RUNNING" "SUCCESS" "FAILED" "CANCELLED")))
(define (future-state nm) (cdr (assoc nm future-state-constants)))
(register-enum-class! "java.util.concurrent.Future$State" future-state-constants)

(define (cf-to-string self)
  (let* ((st (jhost-state self))
         (snap (jolt-with-mutex (vector-ref st 1)
                 (cons (vector-ref st 0) (length (vector-ref st 3)))))
         (r (car snap)) (n (cdr snap)))
    (string-append
      "java.util.concurrent.CompletableFuture@"
      ;; Integer.toHexString of the identity hash: unsigned, lowercase
      (string-downcase (number->string (bitwise-and (jolt-identity-hasheq self) #xFFFFFFFF) 16))
      (cond ((cf-pending? r)
             (if (fx=? n 0)
                 "[Not completed]"
                 (string-append "[Not completed, " (number->string n) " dependents]")))
            ((cf-alt? r) (string-append "[Completed exceptionally: " (jolt-str-piece (cf-alt-ex r)) "]"))
            (else "[Completed normally]")))))
(register-str-render! cf? cf-to-string)

(for-each (lambda (nm) (register-class-ctor! nm (case-lambda (() (make-cf)))))
          '("CompletableFuture" "java.util.concurrent.CompletableFuture"))
(let ((statics
       (list
         (cons "completedFuture" (lambda (v) (make-cf* v)))
         (cons "failedFuture" (lambda (x) (make-cf* (make-cf-alt (cf-require! x)))))
         (cons "supplyAsync" (case-lambda
           ((s) (cf-async-supply (make-cf) s 'default 'supply))
           ((s exec) (cf-require! s) (cf-async-supply (make-cf) s (cf-require! exec) 'supply))))
         (cons "runAsync" (case-lambda
           ((r) (cf-async-supply (make-cf) r 'default 'run))
           ((r exec) (cf-require! r) (cf-async-supply (make-cf) r (cf-require! exec) 'run))))
         (cons "allOf" (lambda cfs (cf-all-of (cf-stage-list cfs))))
         (cons "anyOf" (lambda cfs (cf-any-of (cf-stage-list cfs))))
         (cons "delayedExecutor" (case-lambda
           ((amount unit) (make-cf-delayed-executor amount (cf-require! unit) 'default))
           ((amount unit exec) (make-cf-delayed-executor amount (cf-require! unit) (cf-require! exec))))))))
  (register-class-statics! "CompletableFuture" statics)
  (register-class-statics! "java.util.concurrent.CompletableFuture" statics))

(register-host-methods! "completable-future"
  (list
    (cons "complete" (lambda (self v) (cf-settle! self v #f)))
    (cons "completeExceptionally" (lambda (self x) (cf-settle! self (make-cf-alt (cf-require! x)) #f)))
    ;; cancel(mayInterruptIfRunning): the flag is ignored on the JVM too — a
    ;; CompletableFuture has no thread of its own to interrupt. It answers true
    ;; for a future that is cancelled, whichever call cancelled it.
    (cons "cancel" (lambda (self _may-interrupt)
      (or (cf-settle! self (make-cf-alt (cf-new-cancellation)) #f)
          (cf-cancelled? self))))
    (cons "isDone" (lambda (self) (not (cf-pending? (cf-result self)))))
    (cons "isCancelled" (lambda (self) (cf-cancelled? self)))
    (cons "isCompletedExceptionally" (lambda (self) (cf-alt? (cf-result self))))
    (cons "get" (case-lambda
      ((self) (cf-get* self #f cf-timeout-throw))
      ((self amount unit) (cf-get* self (tu->ms amount unit) cf-timeout-throw))))
    (cons "join" (lambda (self) (cf-report-join (cf-await self #f #f))))
    (cons "getNow" (lambda (self v)
      (let ((r (cf-result self))) (if (cf-pending? r) v (cf-report-join r)))))
    (cons "resultNow" (lambda (self)
      (let ((r (cf-result self)))
        (if (or (cf-pending? r) (cf-alt? r))
            (throw-jvm 'IllegalStateException jolt-nil)
            r))))
    (cons "exceptionNow" (lambda (self)
      (let ((r (cf-result self)))
        (if (and (cf-alt? r) (not (cf-cancellation? (cf-alt-ex r))))
            (let ((x (cf-alt-ex r)))
              (if (and (cf-completion? x) (not (jolt-nil? (cf-cause x)))) (cf-cause x) x))
            (throw-jvm 'IllegalStateException jolt-nil)))))
    (cons "state" (lambda (self)
      (let ((r (cf-result self)))
        (future-state (cond ((cf-pending? r) "RUNNING")
                            ((not (cf-alt? r)) "SUCCESS")
                            ((cf-cancellation? (cf-alt-ex r)) "CANCELLED")
                            (else "FAILED"))))))
    (cons "obtrudeValue" (lambda (self v) (cf-settle! self v #t) jolt-nil))
    (cons "obtrudeException" (lambda (self x) (cf-settle! self (make-cf-alt (cf-require! x)) #t) jolt-nil))
    (cons "getNumberOfDependents" (lambda (self)
      (let ((st (jhost-state self)))
        (jolt-with-mutex (vector-ref st 1) (length (vector-ref st 3))))))
    (cons "toCompletableFuture" (lambda (self) self))
    (cons "copy" (lambda (self)
      (let ((d (make-cf)))
        (cf-when-done! self (lambda (r) (cf-put! d (cf-encode-relay r) #f)))
        d)))
    (cons "newIncompleteFuture" (lambda (self) (make-cf)))
    (cons "toString" cf-to-string)
    (cons "orTimeout" (lambda (self amount unit)
      (cf-on-timeout! self amount (cf-require! unit)
        (lambda () (make-cf-alt (jolt-host-throwable "java.util.concurrent.TimeoutException" jolt-nil))))))
    (cons "completeOnTimeout" (lambda (self v amount unit)
      (cf-on-timeout! self amount (cf-require! unit) (lambda () v))))
    (cons "completeAsync" (case-lambda
      ((self s) (cf-async-supply self s 'default 'supply))
      ((self s exec) (cf-require! s) (cf-async-supply self s (cf-require! exec) 'supply))))
    (cons "thenApply" (lambda (self f) (cf-uni self #f f 'apply)))
    (cons "thenApplyAsync" (cf-async-1 (lambda (self exec f) (cf-uni self exec f 'apply))))
    (cons "thenAccept" (lambda (self f) (cf-uni self #f f 'accept)))
    (cons "thenAcceptAsync" (cf-async-1 (lambda (self exec f) (cf-uni self exec f 'accept))))
    (cons "thenRun" (lambda (self f) (cf-uni self #f f 'run)))
    (cons "thenRunAsync" (cf-async-1 (lambda (self exec f) (cf-uni self exec f 'run))))
    (cons "thenCombine" (lambda (self o f) (cf-both self o #f f 'apply)))
    (cons "thenCombineAsync" (cf-async-2 (lambda (self o exec f) (cf-both self o exec f 'apply))))
    (cons "thenAcceptBoth" (lambda (self o f) (cf-both self o #f f 'accept)))
    (cons "thenAcceptBothAsync" (cf-async-2 (lambda (self o exec f) (cf-both self o exec f 'accept))))
    (cons "runAfterBoth" (lambda (self o f) (cf-both self o #f f 'run)))
    (cons "runAfterBothAsync" (cf-async-2 (lambda (self o exec f) (cf-both self o exec f 'run))))
    (cons "applyToEither" (lambda (self o f) (cf-either self o #f f 'apply)))
    (cons "applyToEitherAsync" (cf-async-2 (lambda (self o exec f) (cf-either self o exec f 'apply))))
    (cons "acceptEither" (lambda (self o f) (cf-either self o #f f 'accept)))
    (cons "acceptEitherAsync" (cf-async-2 (lambda (self o exec f) (cf-either self o exec f 'accept))))
    (cons "runAfterEither" (lambda (self o f) (cf-either self o #f f 'run)))
    (cons "runAfterEitherAsync" (cf-async-2 (lambda (self o exec f) (cf-either self o exec f 'run))))
    (cons "thenCompose" (lambda (self f) (cf-compose self #f f)))
    (cons "thenComposeAsync" (cf-async-1 (lambda (self exec f) (cf-compose self exec f))))
    (cons "handle" (lambda (self f) (cf-handle self #f f)))
    (cons "handleAsync" (cf-async-1 (lambda (self exec f) (cf-handle self exec f))))
    (cons "whenComplete" (lambda (self f) (cf-when-complete self #f f)))
    (cons "whenCompleteAsync" (cf-async-1 (lambda (self exec f) (cf-when-complete self exec f))))
    (cons "exceptionally" (lambda (self f) (cf-exceptionally self #f f)))
    (cons "exceptionallyAsync" (cf-async-1 (lambda (self exec f) (cf-exceptionally self exec f))))
    (cons "exceptionallyCompose" (lambda (self f) (cf-exceptionally-compose self #f f)))
    (cons "exceptionallyComposeAsync" (cf-async-1 (lambda (self exec f) (cf-exceptionally-compose self exec f))))))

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
    (define (wait)
      (if interruptible?
          (jolt-cv-wait-interruptibly jolt-nil
            (vector-ref m monitor-i-bk) (condition-cv c) deadline decide)
          (jolt-cv-wait (vector-ref m monitor-i-bk) (condition-cv c) deadline decide)))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (set! saved (condition-wait-enter! c me w))
        (jolt-locks-exit!)
        (let ((r (guard (e (#t (retake! #t) (raise e)))
                   (if deadline (wait) (jolt-managed-wait wait)))))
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

;; --- main-thread executor ---------------------------------------------------
;; Lets a worker thread (e.g. an nREPL eval future) run a thunk on the thread
;; that owns the process's main loop. This is for main-thread-affine work: many
;; native UI toolkits require their event loop and widget mutation to run on the
;; process main thread (on macOS, AppKit aborts if the main menu is set off the
;; main thread), so a library that runs such a loop cannot just start it on
;; whatever thread happened to call it.
;;
;; Under `jolt nrepl-server` the accept loop is backgrounded in a future and the
;; primordial thread parks in jolt-park-until-interrupt, which doubles as the main
;; pump (see below). A library that must run on the main thread marshals its work
;; through jolt-call-on-main-thread(-async) so it lands there.
;;
;; - With no pump running (e.g. `jolt -M:run` calls straight through on the main
;;   thread), call-on-main-thread(-async) runs the thunk INLINE — unchanged.
;; - A call from a thunk already executing on the pump runs inline too, so the
;;   pump can't deadlock on itself.
;; - Otherwise the thunk is enqueued; call-on-main-thread blocks for the result,
;;   call-on-main-thread-async returns right away (fire-and-forget).
;;
;; jolt-run-main-pump / stop-main-pump remain the external blocking-pump API (a
;; pump that drains queued jobs and returns on stop). The nREPL server uses the
;; interruptible park variant instead, since run-main-pump's bare condition-wait
;; can't be broken by ^C. The pump-active flag is flipped under jolt-main-queue-mu
;; in the same critical section that decides to exit, and call-on-main-thread reads
;; that flag and enqueues under the SAME mutex, so a job can never slip in after
;; the pump has left — a losing call runs inline instead of blocking on a dead pump.

(define jolt-main-queue-mu (make-mutex))
(define jolt-main-queue-cv (make-condition))
;; FIFO of jolt-main-job as a front/rear two-list queue, guarded by mu: enqueue
;; is one cons where a single list re-copied per (append q (list j)) cost
;; O(depth) under the mutex. Callers hold jolt-main-queue-mu for both ops.
(define jolt-main-queue '())            ; dequeue end, oldest first
(define jolt-main-queue-rear '())       ; enqueue end, newest first
(define (jolt-main-enqueue! j)
  (set! jolt-main-queue-rear (cons j jolt-main-queue-rear)))
;; next job or #f, rebalancing rear->front when the front drains.
(define (jolt-main-dequeue!)
  (when (and (null? jolt-main-queue) (pair? jolt-main-queue-rear))
    (set! jolt-main-queue (reverse jolt-main-queue-rear))
    (set! jolt-main-queue-rear '()))
  (and (not (null? jolt-main-queue))
       (let ((j (car jolt-main-queue)))
         (set! jolt-main-queue (cdr jolt-main-queue))
         j)))
(define jolt-main-pump-active (box #f)) ; #t while run-main-pump owns this thread
(define jolt-main-pump-stop (box #f))   ; set by stop-main-pump to drain + exit
;; thread-local: this thread is the pump, mid-thunk → nested calls run inline.
(define jolt-in-main-pump? (sa-make-fresh-parameter #f))

(define-record-type jolt-main-job
  (fields thunk (mutable done?) (mutable ok?) (mutable val) mu cv)
  (nongenerative jolt-main-job-v1))

(define (jolt-call-on-main-thread thunk)
  (if (jolt-in-main-pump?)              ; reentrant — already on the pump
      (jolt-invoke thunk)
      ;; Decide-and-enqueue atomically: read pump-active and (if active) push the
      ;; job under jolt-main-queue-mu, the same lock the pump holds when it flips
      ;; active to #f on exit. So we either get queued before the pump leaves, or
      ;; we see #f and fall through to inline — never enqueue onto a dead pump.
      (let ((job (jolt-with-mutex jolt-main-queue-mu
                   (and (unbox jolt-main-pump-active)
                        (let ((j (make-jolt-main-job thunk #f #f jolt-nil
                                                     (make-mutex) (jolt-make-cv))))
                          (jolt-main-enqueue! j)
                          (condition-signal jolt-main-queue-cv)
                          j)))))
        (if (not job)
            (jolt-invoke thunk)         ; no pump (or stopped) — inline, like -M:run
            (begin
              ;; A fiber parks here: the pump is another thread, but blocking the
              ;; carrier would stop every other fiber on it for as long as the main
              ;; thread takes to run the job.
              (jolt-cv-wait (jolt-main-job-mu job) (jolt-main-job-cv job) #f
                (lambda (_timed-out?)
                  (if (jolt-main-job-done? job) #t jolt-cv-again)))
              (if (jolt-main-job-ok? job)
                  (jolt-main-job-val job)
                  (raise (jolt-main-job-val job))))))))

;; Fire-and-forget variant: schedule `thunk` on the pump and return immediately,
;; without waiting for it to finish. This suits a main-thread event loop started
;; from nREPL — the thunk blocks the pump for the loop's whole lifetime, but the
;; eval that started it returns, so the REPL session stays live. Errors in the
;; thunk have no waiter to re-raise into (the caller has already returned). With no
;; pump active it runs inline (like -M:run, where the caller is already on the main
;; thread). A reentrant call (already on the pump) also runs inline.
(define (jolt-call-on-main-thread-async thunk)
  (if (jolt-in-main-pump?)
      (begin (jolt-invoke thunk) jolt-nil)
      (let ((enq (jolt-with-mutex jolt-main-queue-mu
                   (and (unbox jolt-main-pump-active)
                        (let ((j (make-jolt-main-job thunk #f #f jolt-nil
                                                     (make-mutex) (jolt-make-cv))))
                          (jolt-main-enqueue! j)
                          (condition-signal jolt-main-queue-cv)
                          #t)))))
        (unless enq (jolt-invoke thunk))
        jolt-nil)))

;; (exit …) rather than calling jolt-c-exit: the exit handler runs the hooks, so ^C
;; while parked reaches exactly the same cleanup every other exit path does.
;; 130 = 128+SIGINT, the status a shell reports for a process killed by ^C and
;; what the shutdown watcher exits with — the two ^C paths must not disagree on
;; the status just because of which one got there first.
(define jolt-pump-kih (lambda () (exit 130)))

;; Park the calling thread until a keyboard interrupt (^C), running the shutdown
;; hooks and exiting when it arrives — AND own the main-thread pump while parked.
;; The nREPL server parks the primordial thread here: it must both be interruptible
;; for ^C and be the thread call-on-main-thread(-async) marshals onto, so a worker
;; that must run on the main thread (e.g. a UI toolkit's event loop) runs on THIS
;; (main) thread instead of inline off-main (on macOS an off-main native UI call
;; can abort the process).
;;
;; Interruptibility is subtle. A keyboard interrupt raised while a thread blocks
;; in condition-wait is only *delivered* at the next Scheme safe point OUTSIDE the
;; wait, and the ordinary dequeue primitives (jolt-with-mutex / null? / car) are NOT
;; reliable interrupt-check points — only a real syscall is. run-main-pump idles
;; in a bare condition-wait with no such safe point, so a pending ^C is never
;; delivered (it also holds jolt-main-queue-mu across the wait — the "thread does
;; not own mutex" hazard). This loop idles in (sleep …) instead: sleep is a
;; syscall Chez interrupt-checks around, so a pending ^C fires jolt-pump-kih there
;; (shutdown hooks -> exit) within one poll interval. jolt-park-poll-ms is short
;; enough that the latency to pick up a job after an nREPL eval is imperceptible.
;;
;; SIGINT is unblocked in this thread first (it was masked by jolt-block-sigint so
;; the accept loop inherited a blocked mask and couldn't absorb ^C in its foreign
;; accept() call). pump-active is set so call-on-main-thread(-async) enqueues onto
;; us rather than running inline. While a job runs (e.g. an event loop that blocks
;; for its lifetime) the mutex is NOT held, so other threads keep enqueueing; ^C
;; during that foreign call is uninterruptible, exactly as under -M:run.
(define jolt-park-poll-ms 50)
(define (jolt-park-until-interrupt)
  (keyboard-interrupt-handler jolt-pump-kih)
  ;; …unless the shutdown watcher already owns SIGINT (it does whenever a hook was
  ;; registered, which is the nREPL server's own case). Unblocking here would let
  ;; the kernel deliver ^C to this thread instead of leaving it pending for
  ;; sigwait, and then the two paths race for the same shutdown. The watcher's is
  ;; the one that works from a foreign call, so leave the signal to it; the
  ;; handler above stays installed for the unarmed case.
  (unless (jolt-shutdown-watcher-running?)
    (jolt-set-sigint-blocked #f))
  (jolt-with-mutex jolt-main-queue-mu (set-box! jolt-main-pump-active #t))
  (dynamic-wind
    (lambda () #f)
    (lambda ()
      (let loop ()
        (let ((job (jolt-with-mutex jolt-main-queue-mu (jolt-main-dequeue!))))
          (if job
              ;; run the job on THIS (main) thread — a UI event loop blocks here
              ;; for its lifetime; the mutex is released so other threads keep
              ;; enqueueing. jolt-in-main-pump? makes a reentrant call-on-main-thread
              ;; run inline instead of self-deadlocking.
              (let ((r (dynamic-wind
                         (lambda () (jolt-in-main-pump? #t))
                         (lambda ()
                           (guard (e (#t (cons #f e)))
                             (cons #t (jolt-invoke (jolt-main-job-thunk job)))))
                         (lambda () (jolt-in-main-pump? #f)))))
                (jolt-with-mutex (jolt-main-job-mu job)
                  (jolt-main-job-ok?-set! job (car r))
                  (jolt-main-job-val-set! job (cdr r))
                  (jolt-main-job-done?-set! job #t)
                  (jolt-cv-wake! (jolt-main-job-cv job))))
              ;; idle: sleep — an interrupt-checked syscall — so a pending ^C fires.
              (sleep (ms->duration jolt-park-poll-ms)))
          (loop))))
    (lambda ()
      (jolt-with-mutex jolt-main-queue-mu (set-box! jolt-main-pump-active #f))))
  jolt-nil)

(define (jolt-run-main-pump)
  (jolt-with-mutex jolt-main-queue-mu
    (set-box! jolt-main-pump-stop #f)
    (set-box! jolt-main-pump-active #t))
  ;; dynamic-wind guarantees active is cleared even if the pump escapes abnormally,
  ;; so a later run-main-pump starts clean and call-on-main-thread never sees a
  ;; stale #t. The clean-exit path below also clears it under the mutex (the flip
  ;; that races call-on-main-thread); this is the belt-and-suspenders for escapes.
  (dynamic-wind
    (lambda () #f)
    (lambda ()
      (let loop ()
        (let ((job (jolt-with-mutex jolt-main-queue-mu
                     (let wait ()
                       (cond
                         ((jolt-main-dequeue!) => values)
                         ((unbox jolt-main-pump-stop)
                          ;; drain done, told to exit — clear active in the same
                          ;; critical section so no job can be enqueued after.
                          (set-box! jolt-main-pump-active #f)
                          #f)
                         (else (jolt-condition-wait jolt-main-queue-cv jolt-main-queue-mu)
                               (wait)))))))
          (when job
            (let ((r (dynamic-wind
                       (lambda () (jolt-in-main-pump? #t))
                       (lambda ()
                         (guard (e (#t (cons #f e)))
                           (cons #t (jolt-invoke (jolt-main-job-thunk job)))))
                       (lambda () (jolt-in-main-pump? #f)))))
              (jolt-with-mutex (jolt-main-job-mu job)
                (jolt-main-job-ok?-set! job (car r))
                (jolt-main-job-val-set! job (cdr r))
                (jolt-main-job-done?-set! job #t)
                (jolt-cv-wake! (jolt-main-job-cv job))))
            (loop)))))
    (lambda ()
      (jolt-with-mutex jolt-main-queue-mu (set-box! jolt-main-pump-active #f))))
  jolt-nil)

(define (jolt-stop-main-pump)
  (jolt-with-mutex jolt-main-queue-mu
    (set-box! jolt-main-pump-stop #t)
    (condition-broadcast jolt-main-queue-cv))
  jolt-nil)

;; --- POSIX signal masks ------------------------------------------------------
;; pthread_sigmask/sigaddset are libc/libpthread symbols, resolvable once the
;; process object is loaded (as the socket fns already are). foreign-procedure
;; resolves its symbol eagerly, and these POSIX signal fns don't exist on
;; Windows — resolving them unguarded aborted startup ("no entry for
;; pthread_sigmask"). Guard so a non-POSIX host yields #f; every caller below
;; then no-ops (Windows delivers ^C through the console, not a per-thread mask).
;;
;; The sets live in FOREIGN memory, not bytevectors: the watcher below hands one
;; to a __collect_safe sigwait and stays parked in it, where the collector is
;; free to move a bytevector out from under the pointer C is holding.
(define c-pthread-sigmask
  (jolt-foreign-proc-safe "pthread_sigmask" '(int void* void*) 'int))
(define c-sigemptyset (jolt-foreign-proc-safe "sigemptyset" '(void*) 'int))
(define c-sigaddset (jolt-foreign-proc-safe "sigaddset" '(void* int) 'int))
;; POSIX SIG_BLOCK/SIG_UNBLOCK numerics differ by platform: Linux/glibc 0/1,
;; Darwin/macOS 1/2 (SIG_UNBLOCK is SIG_BLOCK+1 on both). Resolve SIG_BLOCK for
;; this host from the os-family property.
(define jolt-sig-block-how (if (eq? (sa-os-family) 'macos) 1 0))
(define jolt-sig-unblock-how (+ jolt-sig-block-how 1))
(define jolt-sig-setmask-how (+ jolt-sig-block-how 2))
(define jolt-sigmask-ok? (and c-pthread-sigmask c-sigemptyset c-sigaddset #t))
;; 128 bytes covers Linux's 1024-bit sigset_t and is larger than macOS's 4-byte
;; one. The caller owns the block and frees it (or keeps it for the process's
;; life, as the watcher does).
(define (jolt-make-sigset sigs)
  (let ((s (sa-foreign-alloc 128)))
    (c-sigemptyset s)
    (for-each (lambda (n) (c-sigaddset s n)) sigs)
    s))

;; Run THUNK with (HOW, SET) applied to THIS thread's mask and put the mask back
;; exactly as it was afterwards. Both of jolt's mask windows are this shape: the
;; spawn window that hands a child a default mask, and the fork window that hands
;; a new thread jolt's. The restore is SIG_SETMASK from the saved old set rather
;; than the inverse operation, because the caller's own mask is whatever it is and
;; "unblock what we blocked" would unblock a signal the caller had blocked for its
;; own reasons.
(define (jolt-with-sigmask how set thunk)
  (if (not (and jolt-sigmask-ok? set))
      (thunk)
      (let* ((old (sa-foreign-alloc 128))
             (restore (lambda ()
                        (c-pthread-sigmask jolt-sig-setmask-how old 0)
                        (sa-foreign-free old))))
        (c-pthread-sigmask how set old)
        ;; not dynamic-wind: its after-thunk can run more than once, and this one
        ;; frees. Normal return and throw both restore exactly once; multiple
        ;; values survive the round trip.
        (let ((vals (guard (e (#t (restore) (raise e))) (call-with-values thunk list))))
          (restore)
          (apply values vals)))))

;; --- a blocking call on a helper thread, ended by interrupt or close ---------
;; A kernel wait that a JVM thread makes in place (FileChannel.lock's F_SETLKW,
;; a blocking LockFileEx) would pin a fiber's carrier here, and nothing could end
;; it when the waiter is interrupted or its channel closed. So the call runs on a
;; thread of its own, the way process.ss's output pumps do (proc-pump): the
;; caller waits on a condition the helper wakes when the call returns, which
;; parks a fiber and blocks a thread, and an interrupt reaches that wait through
;; the interrupt registry like any other (locks.ss). The helper runs no jolt
;; code, so it forks dormant (lazy-bridge.ss).
;;
;; Ending the call is the JDK's NativeThread.signal: on POSIX the helper is sent
;; a signal whose handler does nothing and is installed without SA_RESTART, so
;; the call returns EINTR (chez-patches/0011; the signal relay installs with
;; SA_RESTART, which would restart it). Linux uses SIGRTMAX-2 and macOS SIGIO,
;; the JDK's choices. On Windows the helper's synchronous call is cancelled with
;; CancelSynchronousIo. A cancel is only a request: the helper may be between
;; its check and the call when the signal lands, so the canceller repeats it
;; until the helper says it is done, as NativeThreadSet.signalAndWait does.
;;
;; Without the patched kernel (a stock Chez) there is no way to end the call, so
;; jolt-offload-available? answers #f and the caller keeps its own fallback.
;; JOLT_NO_INTERRUPT_SIGNAL=1 takes that path on a patched kernel too, which is
;; how the gate covers both (as JOLT_NO_SIGNAL_RELAY does for the relay).
;;
;; An op is #(mu cv done? result cancel? thread abandoned? after): THREAD is the
;; helper's pthread_t or Windows thread HANDLE while it can still be signalled,
;; set and cleared under mu, so a signal never reaches a thread that has moved
;; on. ABANDONED is set when a cancel gave up (Windows, below); AFTER is what the
;; helper runs once its call has returned (jolt-offload-handoff!).
(define jolt-thread-interrupt-signal
  (case (sa-os-family) ((linux) 62) ((macos) 23) (else #f)))
(define jsig-interrupt-init
  (jolt-foreign-proc-safe "(cs)jolt_signal_interrupt_init" '(int) 'int))
(define c-pthread-self (jolt-foreign-proc-safe "pthread_self" '() 'uptr))
(define c-pthread-kill (jolt-foreign-proc-safe "pthread_kill" '(uptr int) 'int))
(define-win32-proc win32-get-current-thread-id
  "kernel32.dll" "GetCurrentThreadId" () unsigned-32)
(define-win32-proc win32-open-thread
  "kernel32.dll" "OpenThread" (unsigned-32 int unsigned-32) iptr)
(define-win32-proc win32-cancel-synchronous-io
  "kernel32.dll" "CancelSynchronousIo" (iptr) int)
(define win32-THREAD-TERMINATE 1)          ; the right CancelSynchronousIo needs
;; The handler is installed once, the first time it is needed; the answer is
;; remembered with the mark in one store (define-win32-memo's reason).
(define jolt-offload-ready 'unresolved)
(define jolt-offload-ready-mu (make-mutex))
(define jolt-offload-signal-set #f)
(define (jolt-offload-available?)
  (when (eq? jolt-offload-ready 'unresolved)
    (jolt-with-mutex jolt-offload-ready-mu
      (when (eq? jolt-offload-ready 'unresolved)
        (set! jolt-offload-ready
              (if (win32?)
                  (and (win32-get-current-thread-id) (win32-open-thread)
                       (win32-cancel-synchronous-io) (win32-close-handle) #t)
                  (and jolt-thread-interrupt-signal jsig-interrupt-init
                       (not (equal? (getenv "JOLT_NO_INTERRUPT_SIGNAL") "1"))
                       c-pthread-self c-pthread-kill jolt-sigmask-ok?
                       (= 0 (jsig-interrupt-init jolt-thread-interrupt-signal))
                       (begin
                         (set! jolt-offload-signal-set
                               (jolt-make-sigset (list jolt-thread-interrupt-signal)))
                         #t)))))))
  jolt-offload-ready)
;; The helper's own identity, for the canceller: the signal unblocked first (a
;; thread jolt forks is born with the watcher's signals blocked, and SIGIO is
;; one of them on macOS), then pthread_self. On Windows a HANDLE to itself with
;; the right to cancel its I/O, closed when it is done.
(define (jolt-offload-self)
  (if (win32?)
      ((win32-open-thread) win32-THREAD-TERMINATE 0 ((win32-get-current-thread-id)))
      (begin
        (c-pthread-sigmask jolt-sig-unblock-how jolt-offload-signal-set 0)
        (c-pthread-self))))
(define (jolt-offload-poke t)
  (if (win32?)
      ((win32-cancel-synchronous-io) t)
      (c-pthread-kill t jolt-thread-interrupt-signal)))

;; (jolt-offload-start! body) -> op. BODY gets the op and runs on the helper; it
;; makes the blocking call, checks (jolt-offload-cancelled? op) before it and
;; after an interrupted return, and answers the result. A raise is kept and
;; re-raised in the waiter.
(define (jolt-offload-start! body)
  (let ((op (vector (make-mutex) (jolt-make-cv) #f #f #f #f #f #f)))
    (fork-runtime-thread-dormant
      (lambda ()
        (let ((me (jolt-offload-self)))
          (jolt-with-mutex (vector-ref op 0) (vector-set! op 5 me))
          (let* ((r (guard (e (#t (cons jolt-offload-start! e))) (body op)))
                 (after (jolt-with-mutex (vector-ref op 0)
                          (vector-set! op 3 r)
                          (vector-set! op 2 #t)
                          (vector-set! op 5 #f)
                          (jolt-cv-wake! (vector-ref op 1))
                          (vector-ref op 7))))
            (when (win32?) ((win32-close-handle) me))
            (when after (guard (e (#t #f)) (after)))))))
    op))
;; (jolt-offload-handoff! op thunk) — run THUNK once the helper's call has
;; returned: now if it has, else on the helper as it finishes. For what has to
;; wait for the call to give its resource back (a HANDLE a cancel could not
;; free, below).
(define (jolt-offload-handoff! op thunk)
  (when (jolt-with-mutex (vector-ref op 0)
          (or (vector-ref op 2) (begin (vector-set! op 7 thunk) #f)))
    (thunk)))
(define (jolt-offload-cancelled? op) (vector-ref op 4))
(define (jolt-offload-result op)
  (let ((r (vector-ref op 3)))
    (if (and (pair? r) (eq? (car r) jolt-offload-start!)) (raise (cdr r)) r)))
;; (jolt-offload-await op ibox) -> 'done once the call has returned,
;; 'abandoned when a cancel gave up on it, or 'interrupted when IBOX's flag is
;; set first (left set; the caller decides what an interrupt means). A fiber
;; parks.
(define (jolt-offload-await op ibox)
  (let ((mu (vector-ref op 0)) (cv (vector-ref op 1)))
    (let ((entry (cons mu cv)))
      (jolt-interrupt-wait-add! ibox entry)
      ;; not dynamic-wind: a fiber's park leaves through the winders, which would
      ;; take the registration away while it waits
      (let ((r (guard (e (#t (jolt-interrupt-wait-remove! ibox entry) (raise e)))
                 (jolt-cv-wait mu cv #f
                   (lambda (_) (cond ((vector-ref op 2) 'done)
                                     ((vector-ref op 6) 'abandoned)
                                     ((unbox ibox) 'interrupted)
                                     (else jolt-cv-again)))))))
        (jolt-interrupt-wait-remove! ibox entry)
        r))))
;; (jolt-offload-cancel! op) — end the call and wait until the helper is done:
;; #t then. On POSIX the signal always ends it, so this waits as long as it
;; takes. On Windows CancelSynchronousIo is tried for a while (about 200 ms) and
;; then given up on with #f: not every Windows ends a synchronous lock that way
;; (Wine never does). The op is marked abandoned, which ends its waiter's wait,
;; and the caller hands what still needs the call to be over (closing the
;; HANDLE, which would block behind the pending call on a synchronous handle) to
;; jolt-offload-handoff!. The helper never touches the HANDLE again on its own:
;; it reads the cancel flag before every retry.
(define (jolt-offload-cancel! op)
  (let ((mu (vector-ref op 0)) (cv (vector-ref op 1)))
    (let loop ((rounds (if (win32?) 40 -1)))
      (cond ((jolt-with-mutex mu
               (vector-set! op 4 #t)
               (or (vector-ref op 2)
                   (begin (let ((t (vector-ref op 5))) (when t (jolt-offload-poke t))) #f)))
             #t)
            ((= rounds 0)
             (jolt-with-mutex mu (vector-set! op 6 #t) (jolt-cv-wake! cv))
             #f)
            (else
             (jolt-cv-wait mu cv (mono-deadline 5)
               (lambda (timed-out?) (if (or timed-out? (vector-ref op 2)) #t jolt-cv-again)))
             (loop (- rounds 1)))))))

;; Per-thread SIGINT mask. A worker thread parked in a foreign call (the nREPL
;; accept loop in c-accept, or a conn handler) can't run Chez's keyboard-interrupt
;; handler on ^C, so if SIGINT is delivered there the process hangs — which the
;; fork guard further down rules out for every thread jolt forks. What is left for
;; this to say is the PRIMORDIAL thread's mask, the one no fork can set: a server
;; blocks SIGINT here before it starts accepting, and park-until-interrupt unblocks
;; it once its handler is installed, so ^C lands on the parked thread and nowhere
;; else.
(define (jolt-set-sigint-blocked block?)
  (when jolt-sigmask-ok?
    (let ((set (jolt-make-sigset '(2)))              ; SIGINT = 2
          (old (sa-foreign-alloc 128)))
      (c-pthread-sigmask (if block? jolt-sig-block-how jolt-sig-unblock-how) set old)
      (sa-foreign-free set)
      (sa-foreign-free old)))
  jolt-nil)

;; --- shutdown hooks ----------------------------------------------------------
;; ONE registry for every "run this before the process ends" hook, whichever API
;; asked for it: jolt.host/add-shutdown-hook (nREPL closing its socket and
;; dropping .nrepl-port on ^C) and java.lang.Runtime's addShutdownHook, which is
;; what babashka.process's `:shutdown` option registers. Those were two separate
;; lists with one runner between them, and the Runtime one was written and never
;; read — so `:shutdown destroy-tree` cleaned up nothing at all, on any exit path
;; (#571).
;;
;; The hooks run:
;;   - on every (exit n), via the exit handler the arming below installs — a
;;     -main that returns, an explicit (System/exit n), and an uncaught throw all
;;     end there;
;;   - on SIGINT (^C), SIGTERM and SIGHUP, through the watcher thread further down;
;;   - on ^C while parked in park-until-interrupt without the watcher armed
;;     (jolt-pump-kih exits) — the fallback for a hook-free park.
;; Once per process.
;;
;; Entries are (key . hook), latest first. A program's HOOK is a java.lang.Thread, as on
;; the JVM: all are started, in the order they were registered, and then all joined, so
;; one can wait for what another does, and one that throws is reported as any thread's
;; throw is. One of the runtime's own is a thunk, called on the exiting thread before
;; them. The key is what removeShutdownHook matches on: the Thread, or the fn that
;; jolt.host/add-shutdown-hook was given.
(define jolt-shutdown-hooks (box '()))
(define jolt-shutdown-mutex (make-mutex))
;; #f until the hooks run, then who runs them (jolt-block-ctx: a thread or a fiber)
(define jolt-shutdown-ran (box #f))
;; the program's hooks, once they have been started
(define jolt-shutdown-threads (box '()))

(define (jolt-shutdown-late!) (throw-jvm 'IllegalStateException "Shutdown in progress"))
;; REFUSED, called with the entries there are, answers why HOOK cannot be one, or #f.
(define (jolt-register-shutdown-hook! key hook refused)
  ;; A program's hook is a second mutator: on a signal the watcher thread runs it
  ;; while the program's own threads are still running, and it can touch whatever
  ;; jolt value they can. That is what jolt-mt? guards. Flipping HERE is race-free
  ;; for the same reason the fork does it: the registering thread is either
  ;; registering or forcing a cell, never both, and if any other thread exists the
  ;; flag is already on. Flipping later, as the watcher wakes, is not: the program
  ;; may be halfway through realizing a cell the hook goes on to force, and what it
  ;; published on the single-threaded path went out without a release fence.
  (jolt-mark-mt!)
  (let ((why (jolt-enlist-shutdown-hook! key hook refused)))
    (cond ((not why) jolt-nil)
          ((eq? why 'late) (jolt-shutdown-late!))
          (else (throw-jvm 'IllegalArgumentException why)))))

(define (jolt-add-shutdown-hook f)
  (jolt-register-shutdown-hook! f (make-jthread f "shutdown hook") (lambda (entries) #f)))
;; Runtime.addShutdownHook and removeShutdownHook, whose TH may be a (proxy [Thread] ...).
(define (jolt-hook-thread th) (or (reify-delegate th) th))
(define (jolt-hook-thread-check! th null-message)
  (let ((t (jolt-hook-thread th)))
    (cond ((jolt-nil? th) (throw-jvm 'NullPointerException null-message))
          ((and (jhost? t) (string=? (jhost-tag t) "user-thread")) (void))
          (else (throw-jvm 'ClassCastException
                  (or (wrong-type-cast-message th "java.lang.Thread") jolt-nil))))))
(define (jolt-add-hook-thread! th)
  (jolt-hook-thread-check! th
    "Cannot invoke \"java.lang.Thread.isAlive()\" because \"hook\" is null")
  (jolt-register-shutdown-hook! th th
    (lambda (entries)
      (cond ((jthread-alive? (jhost-state (jolt-hook-thread th))) "Hook already running")
            ((assq th entries) "Hook previously registered")
            (else #f)))))
(define (jolt-remove-hook-thread! th)
  (when (unbox jolt-shutdown-ran) (jolt-shutdown-late!))
  (jolt-hook-thread-check! th jolt-nil)
  (jolt-remove-shutdown-hook! th))

;; A hook of the runtime's own: the JOLT_PROFILE reports and the block-count dump
;; a --profile-gen binary writes (sampler.ss, cli-core.ss). Every built binary's
;; launcher registers the dump, so marking the process multi-threaded for it put
;; every such program's lazy seqs on the claim path, up to 1.45x slower. These
;; read only what the runtime keeps for them (sample tables, block counters) and
;; values they build themselves, never a cell or atom the program could be in the
;; middle of, so they are not a second mutator of anything the flag guards. They
;; run on the exiting thread, or on the watcher, which marks the process
;; multi-threaded as it wakes so that its own reads take the guarded paths.
(define (jolt-add-runtime-shutdown-hook thunk)
  (jolt-enlist-shutdown-hook! thunk thunk (lambda (entries) #f))
  jolt-nil)

;; #f when it is enlisted, else why not: 'late once the hooks run, or what REFUSED answers.
(define (jolt-enlist-shutdown-hook! key hook refused)
  (let ((why (jolt-with-mutex jolt-shutdown-mutex
               (let ((entries (unbox jolt-shutdown-hooks)))
                 (cond ((unbox jolt-shutdown-ran) 'late)
                       ((refused entries))
                       (else (set-box! jolt-shutdown-hooks (cons (cons key hook) entries)) #f))))))
    ;; outside the mutex: arming takes it to test the watcher's flag
    (unless why (jolt-arm-shutdown!))
    why))

;; #t when a hook keyed by KEY was registered and is now removed, matching
;; Runtime.removeShutdownHook's boolean.
(define (jolt-remove-shutdown-hook! key)
  (jolt-with-mutex jolt-shutdown-mutex
    (let* ((before (unbox jolt-shutdown-hooks))
           (after (remp (lambda (e) (eq? (car e) key)) before)))
      (set-box! jolt-shutdown-hooks after)
      (not (= (length before) (length after))))))

;; java.io.File.deleteOnExit: the paths to delete once the hooks have run, most
;; recently registered first. That is the JDK's DeleteOnExitHook, a
;; LinkedHashSet walked in reverse: a path registered twice keeps its first
;; place and is deleted once, and a directory registered before the files in it
;; goes after them, by which time it is empty. Deletion is File.delete's, so a
;; directory that is still not empty, or a path already gone, is skipped
;; silently. It runs after the program's hooks, as the JDK's slot for it comes
;; after theirs, so a hook can still read a file it registered, or register one.
;;
;; Paths are stored absolute, resolved at registration as the JVM resolves them
;; against a user.dir that never changes. Registering arms the exit paths like
;; a hook does, so ^C and `kill` delete them too, but it does not mark the
;; process multi-threaded: deleting a path touches no jolt value.
(define jolt-delete-on-exit-paths (box '()))
;; the same paths as a set, so a program registering a temp file per iteration
;; pays O(1) per call, not a walk of the list (the JDK's LinkedHashSet)
(define jolt-delete-on-exit-seen (make-hashtable string-hash string=?))
;; set as the deletions start, DeleteOnExitHook's `files = null`
(define jolt-delete-on-exit-taken (box #f))

(define (jolt-delete-on-exit! path)
  (let ((late? (jolt-with-mutex jolt-shutdown-mutex
                 (or (unbox jolt-delete-on-exit-taken)
                     (begin
                       (unless (hashtable-contains? jolt-delete-on-exit-seen path)
                         (hashtable-set! jolt-delete-on-exit-seen path #t)
                         (set-box! jolt-delete-on-exit-paths
                                   (cons path (unbox jolt-delete-on-exit-paths))))
                       #f)))))
    ;; DeleteOnExitHook.add once its own hook has started. A program's hook
    ;; still runs before that, so a path it registers is deleted with the rest.
    (when late? (throw-jvm 'IllegalStateException "Shutdown in progress")))
  (jolt-arm-shutdown!)
  jolt-nil)

;; Runs the hooks exactly once per process, whichever exit path gets here first.
;; The once-flag is flipped under the mutex together with taking the list, so a
;; SIGTERM landing while the main thread is already exiting cannot run them twice.
;;
;; A second thread that gets here while they are running WAITS, as the JVM blocks
;; a second System.exit caller: answering at once let it end the process with the
;; hooks half run and the deleteOnExit paths still there, under its own status
;; rather than the first caller's. Every caller ends the process once this
;; returns, so the runner is about to; the waiter gives it a moment to, and only
;; then goes on to end the process itself, so a runner that somehow does not end
;; it cannot hang the process forever. A hook that calls System/exit, which blocks
;; forever on the JVM, returns at once, and so ends the process.
(define jolt-shutdown-done (box #f))
(define (jolt-run-shutdown-hooks!)
  (let* ((me (jolt-block-ctx))
         (hooks (jolt-with-mutex jolt-shutdown-mutex
                  (and (not (unbox jolt-shutdown-ran))
                       (begin (set-box! jolt-shutdown-ran me)
                              (map cdr (reverse (unbox jolt-shutdown-hooks))))))))
    (if hooks
        (let-values (((own threads) (partition procedure? hooks)))
          (for-each (lambda (thunk) (guard (_ (#t #f)) (thunk))) own)
          (set-box! jolt-shutdown-threads (map jolt-hook-thread threads))
          (let start ((ths threads) (started '()))
            (if (pair? ths)
                (start (cdr ths) (if (jolt-hook-start! (car ths)) (cons (car ths) started) started))
                (for-each jolt-hook-join! started)))
          (for-each (lambda (p) (guard (_ (#t #f)) (delete-path! p)))
                    (jolt-with-mutex jolt-shutdown-mutex
                      (set-box! jolt-delete-on-exit-taken #t)
                      (unbox jolt-delete-on-exit-paths)))
          (set-box! jolt-shutdown-done #t))
        (unless (or (eqv? (unbox jolt-shutdown-ran) me)
                    (memq (current-thread-handle) (unbox jolt-shutdown-threads)))
          (jolt-exit-wait-while (lambda () (not (unbox jolt-shutdown-done))))
          (let ((end (mono-deadline 5000)))
            (jolt-exit-wait-while (lambda () (not (mono-due? end))))))))
  jolt-nil)
;; Polls, and sleeps with its carrier where a fiber may not park: whatever the program was
;; in the middle of, its exit waits.
(define (jolt-exit-wait-while more?)
  (when (more?)
    (guard (_ (#t (sleep (ms->duration 10)))) (jolt-pause-ms 10))
    (jolt-exit-wait-while more?)))
;; #f when TH cannot start, because it has already run as a thread of the program's.
(define (jolt-hook-start! th)
  (guard (_ (#t #f)) (record-method-dispatch th "start" jolt-nil) #t))
;; Until the hook thread TH has ended, whatever interrupts this one.
(define (jolt-hook-join! th)
  (let* ((t (jolt-hook-thread th)) (st (jhost-state t)))
    (guard (_ (#t #f))
      (jolt-call-blocked-on t
        (lambda ()
          (jolt-cv-wait (vector-ref st 2) (vector-ref st 3) #f
            (lambda (timed-out?) (if (jthread-alive? st) jolt-cv-again #t))))))
    (jolt-exit-wait-while (lambda () (jthread-alive? st)))))
;; rt.ss's jolt-exit-process is defined before this file loads
(set-box! jolt-exit-shutdown-runner jolt-run-shutdown-hooks!)

;; Every exit runs the hooks first, then flushes — a hook that prints must reach
;; the console like any other output. Guarded: a hook that throws, or a broken
;; pipe on the flush, must not turn exit into a second crash.
;;
;; Then the process ends from here, with no unwinding, as from any other thread
;; (rt.ss jolt-exit-process): System.exit runs no finally on the JVM. Chez's own handler
;; leaves by a continuation of the program's entry, so it finds the winders of that entry
;; in force, those this was installed under, and has none to run.
;;
;; Installed at RUN time, not as a top-level form. A standalone binary boots by
;; loading a boot file and then calling Sscheme_start, and whatever the boot
;; file's top-level forms left in exit-handler is not what is in force by the time
;; the program runs — a wrapper installed at load time is simply never called
;; there, which is why hooks ran under `chez --script` and not in a built binary.
;;
;; PER THREAD, because Chez's exit-handler is a thread parameter: a wrapper
;; installed on one thread is invisible to (exit) called on another. So every
;; entry point installs it on the main thread (jolt-cli-run, and the launcher a
;; `jolt build` emits), and arming installs it on whatever thread registered the
;; hook — which is the thread most likely to be the one that later exits.
(define jolt-exit-handler-installed
  (sa-make-inherited-parameter #f
    "it says whether exit-handler holds jolt's, and a new thread copies that parameter of Chez's too"))
(define (jolt-install-exit-handler!)
  (unless (jolt-exit-handler-installed)
    (jolt-exit-handler-installed #t)
    (jolt-cache-kernel-entries!)
    (let ((base (exit-handler)) (entry (sa-winders)))
      (exit-handler
        (lambda args
          (guard (_ (#t #f)) (jolt-run-shutdown-hooks!))
          (guard (_ (#t #f)) (flush-output-port (current-output-port)))
          (guard (_ (#t #f)) (flush-output-port (current-error-port)))
          (when (let tail? ((w (sa-winders))) (or (eq? w entry) (and (pair? w) (tail? (cdr w)))))
            (sa-winders-set! entry))
          (apply base args)))))
  jolt-nil)

;; --- SIGTERM / SIGHUP / SIGINT -----------------------------------------------
;; The signals a JVM runs shutdown hooks for, and jolt takes the same three:
;; SIGTERM (the default `kill`, what a supervisor sends), SIGHUP, and SIGINT (^C).
;; Same numbers on Linux and macOS.
;;
;; A JVM answers all three alike, whatever the program is doing and whichever
;; thread registered the hook: it runs the hooks and exits 128+signal. Measured on
;; OpenJDK 20 / Clojure 1.12.6, for a hook registered on the main thread, a hook
;; registered on a worker, and no hook at all: 130 / 143 / 129 in all nine cells.
;; It can answer that uniformly because a dedicated signal dispatcher thread owns
;; the three from VM startup.
;;
;; jolt's watcher is that thread, and the CLI arms it at entry (cli-core.ss, and
;; the launcher a `jolt build` emits) for the same reason the JVM does it at
;; startup rather than on demand: nothing but a thread itself can mask a signal in
;; it, so arming later — on the first hook, possibly from a worker — leaves the
;; PRIMORDIAL thread unmasked, and the kernel delivers there. That meant SIG_DFL
;; for TERM/HUP, a hard kill with the hooks unrun, and for INT Chez's
;; keyboard-interrupt handler, which unwinds to Chez's top level and exits 255
;; without ever reaching the exit handler (jolt-na7, and #1098 for the worker
;; case).
;;
;; Arming is idempotent and still happens on the first registration too, for a
;; runtime embedded without jolt's CLI entry (a gate harness loading rt.ss).
;;
;; A CHILD process inherits none of this mask (jolt-with-empty-sigmask, further
;; down), so ^C on the foreground process group still kills subprocesses outright.
;;
;; Any other signal a sun.misc.Signal handler is registered for (#1679) goes
;; through the kernel's signal relay (chez-patches/0009): a C handler, installed
;; for that signal when the handler is registered, writes its number to a pipe,
;; and a thread reading the pipe runs the handler. Nothing is blocked for it, so
;; a signal nobody handles keeps the disposition it had, a library build takes
;; nothing it was not asked to, and a signal the kernel sends to one thread
;; (a write's PIPE or XFSZ) still reaches the handler.
;;
;; A stock Chez has no relay. There those signals are blocked up front instead,
;; for the reason the three are (a thread forked before a handler was registered
;; would otherwise be a delivery target), but only where the CLI or a built
;; binary's launcher arms at entry (jolt-arm-signals!); the watcher takes them,
;; and raises one nobody handles again with the process's own disposition
;; (jolt-signal-default!).
(define jolt-shutdown-signals '(15 1 2))
(define jolt-shutdown-sigset (and jolt-sigmask-ok? (jolt-make-sigset jolt-shutdown-signals)))

;; Every signal name this OS has, for (sun.misc.Signal. name). Linux numbers are
;; the generic ones (x86-64, arm64); macOS moves the BSD ones around.
(define jolt-signal-numbers
  (if (eq? (sa-os-family) 'macos)
      '(("HUP" . 1) ("INT" . 2) ("QUIT" . 3) ("ILL" . 4) ("TRAP" . 5) ("ABRT" . 6)
        ("EMT" . 7) ("FPE" . 8) ("KILL" . 9) ("BUS" . 10) ("SEGV" . 11) ("SYS" . 12)
        ("PIPE" . 13) ("ALRM" . 14) ("TERM" . 15) ("URG" . 16) ("STOP" . 17)
        ("TSTP" . 18) ("CONT" . 19) ("CHLD" . 20) ("TTIN" . 21) ("TTOU" . 22)
        ("IO" . 23) ("XCPU" . 24) ("XFSZ" . 25) ("VTALRM" . 26) ("PROF" . 27)
        ("WINCH" . 28) ("INFO" . 29) ("USR1" . 30) ("USR2" . 31))
      '(("HUP" . 1) ("INT" . 2) ("QUIT" . 3) ("ILL" . 4) ("TRAP" . 5) ("ABRT" . 6)
        ("IOT" . 6) ("BUS" . 7) ("FPE" . 8) ("KILL" . 9) ("USR1" . 10) ("SEGV" . 11)
        ("USR2" . 12) ("PIPE" . 13) ("ALRM" . 14) ("TERM" . 15) ("STKFLT" . 16)
        ("CHLD" . 17) ("CONT" . 18) ("STOP" . 19) ("TSTP" . 20) ("TTIN" . 21)
        ("TTOU" . 22) ("URG" . 23) ("XCPU" . 24) ("XFSZ" . 25) ("VTALRM" . 26)
        ("PROF" . 27) ("WINCH" . 28) ("IO" . 29) ("POLL" . 29) ("PWR" . 30)
        ("SYS" . 31))))
(define (jolt-signal-number name)
  (let ((p (assoc name jolt-signal-numbers))) (and p (cdr p))))
(define (jolt-signal-name n)
  (let loop ((ps jolt-signal-numbers))
    (cond ((null? ps) (number->string n))
          ((eqv? (cdar ps) n) (caar ps))
          (else (loop (cdr ps))))))
(define jsig-relay-fd (jolt-foreign-proc-safe "(cs)jolt_signal_relay_fd" '() 'int))
(define jsig-relay-set (jolt-foreign-proc-safe "(cs)jolt_signal_relay_set" '(int int) 'int))
;; JOLT_NO_SIGNAL_RELAY=1 takes the stock-Chez path on a patched kernel, which
;; is how the gate covers both.
(define jolt-signal-relay?
  (and jsig-relay-fd jsig-relay-set
       (not (equal? (getenv "JOLT_NO_SIGNAL_RELAY") "1"))
       #t))
;; Without the relay, the signals blocked up front for the watcher besides the
;; shutdown three. Left out:
;;   - QUIT, KILL, STOP, FPE, SEGV, ILL and BUS: the JVM keeps the first six for
;;     itself, and Chez handles BUS (with SEGV, FPE, ILL) as a fault.
;;   - TTIN and TTOU: the kernel reads a BLOCKED one as ignored, so a background
;;     read of the terminal would fail with EIO, and a write go through, where
;;     the job stops today.
;;   - PROF and VTALRM: a profiler's CPU timers, which have to reach the thread
;;     that is running; blocked everywhere they could only land on the watcher.
(define jolt-user-signals
  (filter values
          (map jolt-signal-number
               '("USR1" "USR2" "WINCH" "ALRM" "URG" "IO" "XCPU" "XFSZ" "PWR" "SYS"
                 "TRAP" "ABRT" "CHLD" "CONT" "TSTP" "PIPE" "STKFLT" "EMT" "INFO"))))
(define jolt-watched-sigset
  (and jolt-sigmask-ok? (jolt-make-sigset (append jolt-shutdown-signals jolt-user-signals))))

;; Every collection runs with all of those blocked on the collecting thread. Chez's
;; parallel collector starts its sweeper threads from inside a collection, and a
;; new thread takes the mask of the thread that made it: the fork guard below
;; never sees them. A collection run while that thread had a signal unblocked (a
;; spawn under jolt-with-empty-sigmask, the watcher re-raising a signal nobody
;; handles, park-until-interrupt's SIGINT, the primordial before arming) left
;; sweepers that never block it, for the life of the process. Without the relay
;; the kernel could hand one of the watcher's signals to a sweeper at SIG_DFL and
;; end the process (a program's own Signal/raise USR2 killed it, exit 140); with
;; it, a ^C landing there reached Chez's SIGINT handler on a thread that is not
;; the main one, which drops it. A sweeper never runs jolt code, so it takes no
;; signal at all. All of them, not jolt-signal-sigset: a sweeper started before
;; arming outlives the arming that decides which signals are the watcher's.
;; The mask to put back is per call: sa-gc-collect's direct attempt runs on
;; whichever thread asked, and two of them can be inside it at once.
;; A refused attempt raises out of COLLECT!, so the buffer is freed on the way out.
(define (jolt-collect-with-signals-blocked collect!)
  (let ((old #f))
    (dynamic-wind
      (lambda ()
        (set! old (sa-foreign-alloc 128))
        (c-pthread-sigmask jolt-sig-block-how jolt-watched-sigset old))
      collect!
      (lambda ()
        (c-pthread-sigmask jolt-sig-setmask-how old 0)
        (sa-foreign-free old)))))
(when jolt-sigmask-ok? (sa-gc-set-collect-guard! jolt-collect-with-signals-blocked))
;; #t once the entry point has claimed the user signals (jolt-arm-signals!). Read
;; by the fork guard and by arming, both of which then use jolt-watched-sigset.
(define jolt-user-signals-taken (box #f))
(define (jolt-signal-sigset)
  (if (unbox jolt-user-signals-taken) jolt-watched-sigset jolt-shutdown-sigset))
(define (jolt-watched-signal? sig)
  (or (memv sig jolt-shutdown-signals)
      (and (unbox jolt-user-signals-taken) (memv sig jolt-user-signals))))
;; #t once the sigwait watcher owns the signals above — park-until-interrupt reads
;; it to decide whether SIGINT is still Chez's to deliver.
(define jolt-shutdown-armed (box #f))
(define (jolt-shutdown-watcher-running?) (unbox jolt-shutdown-armed))

;; EVERY thread jolt forks is born with those signals blocked, armed or not: the
;; fork guard below is what lazy-bridge.ss's fork-thread shadow runs around the
;; spawn. Blocking them on the arming thread alone is not enough. A new thread
;; inherits its creator's mask, so that covers the threads forked AFTER the first
;; hook and none of the ones forked before it — and a dependency that starts a
;; thread at namespace-load time (a server's accept loop, a pool) starts it long
;; before -main can register anything. The kernel picks a thread that does not
;; block the signal, so it skipped the masked arming thread and delivered to one
;; of those: ^C landed where Chez's keyboard-interrupt handler is a no-op and did
;; nothing at all — no exit, no hooks — and SIGTERM landed there at SIG_DFL, a
;; hard kill with the hooks unrun. Minimal programs have no load-time threads,
;; which is why every ^C case in the gate passed while a real app's ^C did not
;; (#1098).
;;
;; Blocked in the PARENT for the length of the spawn, not by the child on its way
;; in: the child then has the mask from its first instruction, leaving no window
;; in which a brand-new thread is the one unmasked thread in the process. The
;; parent's own mask goes back exactly as it was.
;;
;; The one thread this cannot reach is the one jolt did not fork — the primordial
;; — and that is the point: it stays the kernel's delivery target until a hook is
;; registered, so an unarmed program still dies on SIGTERM and still takes ^C
;; through Chez. Arming blocks the signals on the thread that registers the hook,
;; which is the primordial in every case jolt controls (a hook registered from a
;; forked thread leaves the primordial unmasked, and the signal goes there, just
;; as it did before any of this).
(define (jolt-fork-with-shutdown-blocked fork)
  (jolt-with-sigmask jolt-sig-block-how (jolt-signal-sigset) fork))
(set! jolt-fork-sigmask-guard jolt-fork-with-shutdown-blocked)
;; The exit stops the threads that have said they are jolt's (rt.ss jolt-c-exit).
(let ((enter (jolt-foreign-proc-safe "jolt_exe_thread" '() 'void)))
  (when enter (set! jolt-thread-start-hook enter)))
(define c-sigwait
  (or (jolt-foreign-proc-blocking "jolt_exe_sigwait" '(void* void*) 'int)
      (jolt-foreign-proc-blocking "sigwait" '(void* void*) 'int)))
;; What a sigwait answered: its signal when it is one of ours, else #f and the
;; watcher asks again. The answer is checked, not taken on a zero return: on
;; macOS, libsystem_pthread's sigwait turns the kernel's EINTR into a return of
;; 0 WITHOUT writing the signal number (disassembled: a `cmp w19, #4` on errno
;; selects 0), so a handled signal outside the set that lands on the watcher
;; thread, a profiling timer's SIGPROF, read as signal 0 and the watcher ended
;; the process with status 128 and the hooks unrun. The buffer is zeroed before
;; each wait so a stale number from an earlier answer can't be taken for a new
;; one, and 0 is no signal.
(define (jolt-sigwait-signal r sigbuf)
  (and (eqv? r 0)
       (let ((sig (sa-foreign-ref 'int sigbuf 0)))
         (and (jolt-watched-signal? sig) sig))))
;; The watcher cannot leave through Chez's (exit): called off the main thread it
;; never returns. It has already run the hooks and flushed by then, so jolt-c-exit
;; (rt.ss) is the whole of what is left to do.

;; ^C during a REPL evaluation interrupts the evaluation instead of the process.
;; While a target is installed here, SIGINT trips it and the process carries on;
;; with none installed SIGINT is the shutdown it always was. A target is the
;; evaluation's run-interruptible token, which stops a computation, and the
;; evaluating thread's interrupt box, set and poked as Thread.interrupt does, which
;; throws it out of a sleep or a deref the token's timer cannot reach. Where the
;; watcher is not armed (no POSIX signal masks, as on Windows) ^C reaches Chez's
;; keyboard-interrupt handler on the installing thread instead, so that handler is
;; swapped for the duration.
(define jolt-sigint-target (box #f))       ; (token . interrupt-box) or #f
(define jolt-sigint-saved-kih (box #f))
;; Tripping and uninstalling take this mutex, so the watcher cannot read a target,
;; lose the race to the uninstall, and then set the REPL thread's interrupt box
;; for the NEXT entry. Only the boxes are set under it; the wake is outside.
(define jolt-sigint-mu (make-mutex))
;; #f when the target was already uninstalled: the signal is then the shutdown.
(define (jolt-sigint-trip! target)
  (and (jolt-with-mutex jolt-sigint-mu
         (and (eq? (unbox jolt-sigint-target) target)
              (begin (set-box! (car target) #t)
                     (set-box! (cdr target) #t)
                     #t)))
       (begin (jolt-interrupt-wake-waits! (cdr target)) #t)))
(define (jolt-interrupt-on-sigint! token)
  (cond
    ((box? token)
     (let ((target (cons token (current-interrupt-box))))
       (unless (unbox jolt-sigint-saved-kih)
         (set-box! jolt-sigint-saved-kih (keyboard-interrupt-handler)))
       (keyboard-interrupt-handler (lambda () (jolt-sigint-trip! target)))
       (jolt-with-mutex jolt-sigint-mu (set-box! jolt-sigint-target target))))
    (else
     (jolt-with-mutex jolt-sigint-mu
       (let ((target (unbox jolt-sigint-target)))
         (set-box! jolt-sigint-target #f)
         ;; an interrupt the evaluation did not consume must not reach the next one
         (when (and target (unbox (car target)))
           (set-box! (cdr target) #f))))
     (when (unbox jolt-sigint-saved-kih)
       (keyboard-interrupt-handler (unbox jolt-sigint-saved-kih))
       (set-box! jolt-sigint-saved-kih #f))))
  jolt-nil)

;; Taking these signals over means their default "terminate now" disposition no
;; longer applies, so a program with nothing to clean up has to stay killable
;; even when its main thread is somewhere Scheme cannot be resumed from — parked
;; in Chez's own blocking stdin read, say, where no Scheme thread runs at all.
;; The watcher is what keeps that true: it is a DEDICATED THREAD parked in
;; sigwait, and it exits the process itself. Arming can therefore happen up front,
;; before anyone has asked for cleanup, which is what lets the primordial thread
;; be masked in time.
;;
;; sigwait rather than (register-signal-handler): Chez runs a registered handler
;; on the main thread at its next safe point, and the two ways a program most
;; often waits — condition-wait (deref of a promise) and a blocking foreign call —
;; are not safe points. The handler would never run and the process would then
;; ignore the signal entirely, which is worse than not handling it.
;;
;; Blocking the signals here puts the calling thread where every thread jolt forked
;; already is (the fork guard above), so no thread is left for the kernel to
;; deliver to and the signal stays pending for sigwait to take. The watcher itself
;; is forked DORMANT: it runs no jolt code until a signal arrives, and a program
;; that never registers a hook must not pay the multi-threaded lazy path for a
;; thread asleep in a foreign call (lazy-bridge.ss; registration is what flips the
;; flag).
(define (jolt-arm-shutdown!)
  (jolt-install-exit-handler!)
  (when (and jolt-sigmask-ok? jolt-shutdown-sigset c-sigwait jolt-c-exit)
    (let ((start? (jolt-with-mutex jolt-shutdown-mutex
                    (and (not (unbox jolt-shutdown-armed))
                         (begin (set-box! jolt-shutdown-armed #t) #t))))
          (sigset (jolt-signal-sigset)))
      (when start?
        (let ((old (sa-foreign-alloc 128)))
          (c-pthread-sigmask jolt-sig-block-how sigset old)
          (sa-foreign-free old))
        (fork-thread-dormant
          (lambda ()
            ;; Its own set blocked too. A dormant fork skips the fork guard, and
            ;; an unblocked signal arriving while this thread is between waits
            ;; (starting a handler's thread) took its default action here: a
            ;; second USR2 right behind the first ended the process.
            (let ((old (sa-foreign-alloc 128)))
              (c-pthread-sigmask jolt-sig-block-how sigset old)
              (sa-foreign-free old))
            (let ((sigbuf (sa-foreign-alloc 8)))
              (let loop ()
                (sa-foreign-set! 'int sigbuf 0 0)
                (if (jolt-sigwait-signal (c-sigwait sigset sigbuf) sigbuf)
                    (let ((sig (sa-foreign-ref 'int sigbuf 0))
                          (target (unbox jolt-sigint-target)))
                      (cond
                        ;; a program's sun.misc.Signal handler: SIG_IGN drops
                        ;; the signal, anything else runs on a thread of its own.
                        ;; It comes before the REPL's ^C below: a program that
                        ;; registered for INT asked for every INT, as on the JVM,
                        ;; and SIG_DFL gives ^C back to the REPL.
                        ((jolt-signal-handler-of sig)
                         => (lambda (h)
                              (unless (jolt-native-handler-named? h "SIG_IGN")
                                (jolt-signal-dispatch! sig h))
                              (loop)))
                        ((and (= sig 2) target (jolt-sigint-trip! target)) (loop))
                        ;; no handler: what the signal did before jolt took it
                        ((not (memv sig jolt-shutdown-signals))
                         (jolt-signal-default! sig)
                         (loop))
                        (else
                            ;; this thread now runs jolt code alongside the
                            ;; program's (jolt-add-runtime-shutdown-hook)
                            (jolt-mark-mt!)
                            (guard (_ (#t #f)) (jolt-run-shutdown-hooks!))
                            (guard (_ (#t #f)) (flush-output-port (current-output-port)))
                            (guard (_ (#t #f)) (flush-output-port (current-error-port)))
                            ;; 128+signal is the status a shell reports for a process
                            ;; killed by that signal, and what the JVM exits with here.
                            (jolt-c-exit (+ 128 sig)))))
                    (loop))))))))) ; an error number, or 0 with no signal of ours — ask again
  jolt-nil)

;; The CLI's and a built binary's entry. On a kernel without the signal relay,
;; claim jolt-user-signals for the watcher too, then arm. Before anything has
;; forked, so every thread jolt starts is born masked. With the relay only the
;; shutdown three are taken here; the rest are installed one at a time, as a
;; handler is registered.
(define (jolt-arm-signals!)
  (unless (or (unbox jolt-shutdown-armed) jolt-signal-relay?)
    (set-box! jolt-user-signals-taken #t))
  (jolt-arm-shutdown!))

;; --- sun.misc.Signal ---------------------------------------------------------
;; A program's own handler for a signal the watcher takes (#1679). The watcher
;; runs it the way the JVM's dispatcher does: on a fresh daemon thread named
;; "SIG<NAME> handler", handed a Signal. Registering one for INT, TERM or HUP
;; replaces the shutdown, as it does on the JVM; SIG_DFL puts the shutdown back.
(define jolt-signal-handlers (make-eqv-hashtable))
(define jolt-signal-handlers-mu (make-mutex))
;; The registered handler, or #f for the default (none, or SIG_DFL).
(define (jolt-signal-handler-of sig)
  (let ((h (jolt-with-mutex jolt-signal-handlers-mu
             (hashtable-ref jolt-signal-handlers sig #f))))
    (and h (not (jolt-native-handler-named? h "SIG_DFL")) h)))

(define (make-jolt-signal name n) (make-jhost "signal" (vector name n)))
(define-jhost-tag-pred (jolt-signal? t) (string=? t "signal"))
(define (jolt-signal-name-of s) (vector-ref (jhost-state s) 0))
(define (jolt-signal-number-of s) (vector-ref (jhost-state s) 1))
;; SIG_DFL and SIG_IGN, sun.misc.Signal$SunMiscHandler on the JVM.
(define jolt-sig-dfl (make-jhost "signal-native-handler" (vector "SIG_DFL")))
(define jolt-sig-ign (make-jhost "signal-native-handler" (vector "SIG_IGN")))
(define-jhost-tag-pred (jolt-signal-native-handler? t) (string=? t "signal-native-handler"))
;; By name, not identity: a SIG_IGN a built image rebuilt is not jolt-sig-ign.
(define (jolt-native-handler-named? h name)
  (and (jolt-signal-native-handler? h) (string=? (vector-ref (jhost-state h) 0) name)))

(define (jolt-signal-dispatch! sig h)
  ;; this thread now runs jolt code alongside the program's
  (jolt-mark-mt!)
  (let* ((name (jolt-signal-name sig))
         (signal (make-jolt-signal name sig))
         (t (make-jthread (lambda () (record-method-dispatch h "handle" (jolt-list signal)) jolt-nil)
                          (string-append "SIG" name " handler"))))
    (guard (_ (#t #f))
      (record-method-dispatch t "setDaemon" (jolt-list #t))
      (record-method-dispatch t "start" jolt-nil))))

;; A signal the watcher took and nobody handles: raise it again on this thread,
;; unblocked here for the length of the raise, under whatever disposition the
;; process has. The default action is then the one it always was (USR1 ends the
;; process, CHLD and WINCH are dropped, TSTP stops it, PIPE stays ignored), and
;; a handler a C library installed with sigaction still runs. No jolt code runs
;; here: CHLD comes for every child, and that must not cost the program the
;; multi-threaded paths (jolt-mark-mt!).
(define jsig-c-raise (jolt-foreign-proc-safe "raise" '(int) 'int))
(define jsig-c-kill (jolt-foreign-proc-safe "kill" '(int int) 'int))
(define jsig-c-getpid (jolt-foreign-proc-safe "getpid" '() 'int))
(define jolt-signal-raise-sets (make-eqv-hashtable))   ; watcher thread only
(define jolt-signal-raise-old (and jolt-sigmask-ok? (sa-foreign-alloc 128)))
(define (jolt-signal-default! sig)
  (when jsig-c-raise
    (let ((set (or (hashtable-ref jolt-signal-raise-sets sig #f)
                   (let ((s (jolt-make-sigset (list sig))))
                     (hashtable-set! jolt-signal-raise-sets sig s)
                     s))))
      (c-pthread-sigmask jolt-sig-unblock-how set jolt-signal-raise-old)
      (jsig-c-raise sig)
      ;; it did not end the process (ignored, handled, or stopped and continued):
      ;; block it again and go on
      (c-pthread-sigmask jolt-sig-setmask-how jolt-signal-raise-old 0))))

;; The relay's reader: one thread, started with the first relayed handler, that
;; blocks reading the pipe and runs a handler for each signal number it reads.
;; It blocks the shutdown signals itself, as every other jolt thread does, so a
;; SIGTERM never lands here at its default action.
(define jsig-c-read (jolt-foreign-proc-blocking "read" '(int void* size_t) 'ssize_t))
;; fcntl(fd, F_GETFD), F_GETFD being 1 on Linux and macOS: -1 once FD is closed.
;; Declared without the variadic third argument, which F_GETFD does not take.
(define jsig-c-fcntl (jolt-foreign-proc-safe "fcntl" '(int int) 'int))
(define (jolt-signal-relay-fd-open? fd)
  (or (not jsig-c-fcntl) (>= (jsig-c-fcntl fd 1) 0)))
;; The pipe is opened and the start committed under the lock; the fork happens
;; outside it, since a fork can park (park-lock-check.sh). Answers whether the
;; relay can carry a handler: #f only when the pipe could not be opened.
(define jolt-signal-relay-mu (make-mutex))
(define jolt-signal-relay-fd (box #f))       ; the read end once opened, or -1
(define (jolt-signal-relay-start!)
  (let ((fd-to-read
         (jolt-with-mutex jolt-signal-relay-mu
           (and (not (unbox jolt-signal-relay-fd))
                (let ((fd (if jsig-c-read (jsig-relay-fd) -1)))
                  (set-box! jolt-signal-relay-fd fd)
                  (and (>= fd 0) fd))))))
    (when fd-to-read
      (fork-thread-dormant
        (lambda ()
          (let ((old (sa-foreign-alloc 128)))
            (c-pthread-sigmask jolt-sig-block-how (jolt-signal-sigset) old)
            (sa-foreign-free old))
          (let ((buf (sa-foreign-alloc 64)))
            (let loop ()
              (let ((r (jsig-c-read fd-to-read buf 64)))
                ;; 0 (no writer left) does not happen: the kernel abandons the
                ;; pipe open (Sscheme_deinit).
                (do ((i 0 (+ i 1))) ((>= i r))
                  (let* ((sig (sa-foreign-ref 'unsigned-8 buf i))
                         (h (jolt-signal-handler-of sig)))
                    (when (and h (not (jolt-native-handler-named? h "SIG_IGN")))
                      (jolt-signal-dispatch! sig h))))
                ;; -1 on a pipe's read end is EINTR (read again) or EBADF, the
                ;; fd closed under us, which would fail every read after it and
                ;; spin this thread. Told apart by asking whether the fd is still
                ;; open, not by errno: the thread reactivating after a blocking
                ;; call can overwrite errno before it is read.
                (unless (or (eqv? r 0)
                            (and (< r 0) (not (jolt-signal-relay-fd-open? fd-to-read))))
                  (loop))))))))
    (let ((fd (unbox jolt-signal-relay-fd))) (and fd (>= fd 0)))))

;; Without the relay the watcher's sigwait takes a handled signal, which only
;; works while the kernel keeps it pending. macOS doesn't for a signal whose
;; default action is to ignore it: under SIG_DFL it is discarded when sent,
;; blocked or not (Linux keeps a blocked one pending), so a handler for CHLD,
;; URG, IO, WINCH, INFO or CONT was never called. Any installed handler makes the
;; kernel keep it. Chez's register-signal-handler installs one; it never runs
;; while the signal is blocked everywhere, and if jolt-signal-default! raises
;; the signal later its no-op drops it, as SIG_DFL would have.
(define jolt-signals-discarded-at-default
  (if (eq? (sa-os-family) 'macos)
      (filter values (map jolt-signal-number '("CHLD" "URG" "IO" "WINCH" "INFO" "CONT")))
      '()))
(define (jolt-signal-keep-pending! n)
  (when (memv n jolt-signals-discarded-at-default)
    (register-signal-handler n (lambda (sig) (void)))))

;; The JVM keeps the first six for itself and refuses a handler for them; Chez
;; handles BUS as a fault, as it does SEGV, FPE and ILL.
(define jolt-signals-used-by-vm '("QUIT" "KILL" "STOP" "FPE" "SEGV" "ILL" "BUS"))

(define (jolt-signal-ctor name)
  (when (jolt-nil? name) (throw-jvm 'NullPointerException "name"))
  (let* ((nm (jolt-str-piece name)) (n (jolt-signal-number nm)))
    (unless n (throw-jvm 'IllegalArgumentException (string-append "Unknown signal: " nm)))
    (make-jolt-signal nm n)))

(define (jolt-signal-handle sig handler)
  (when (jolt-nil? sig)
    (throw-jvm 'NullPointerException "Cannot read field \"iSignal\" because \"sig\" is null"))
  (unless (jolt-signal? sig)
    (throw-jvm 'ClassCastException
               (string-append "class " (jolt-class-label sig) " cannot be cast to class sun.misc.Signal")))
  (let ((h (if (jolt-nil? handler) jolt-sig-dfl handler))
        (name (jolt-signal-name-of sig))
        (n (jolt-signal-number-of sig)))
    (unless (or (jolt-signal-native-handler? h)
                (instance-check (jolt-symbol #f "sun.misc.SignalHandler") h))
      (throw-jvm 'ClassCastException
                 (string-append "class " (jolt-class-label h)
                                " cannot be cast to class sun.misc.SignalHandler")))
    (when (member name jolt-signals-used-by-vm)
      (throw-jvm 'IllegalArgumentException
                 (string-append "Signal already used by VM or OS: SIG" name)))
    (let ((unsupported
           (lambda ()
             (throw-jvm 'IllegalArgumentException
                        (string-append "Signal not supported by jolt: SIG" name))))
          (swap!
           (lambda ()
             (let ((prev (hashtable-ref jolt-signal-handlers n jolt-sig-dfl)))
               (hashtable-set! jolt-signal-handlers n h)
               prev))))
    (cond
      ;; the shutdown watcher's own: it dispatches the handler
      ((and (memv n jolt-shutdown-signals) jolt-sigmask-ok? c-sigwait)
       (jolt-arm-shutdown!)
       (jolt-with-mutex jolt-signal-handlers-mu (swap!)))
      ;; the relay: SIG_DFL gives back the disposition the signal had, SIG_IGN
      ;; ignores it in the kernel, and a handler relays it
      (jolt-signal-relay?
       (let ((mode (cond ((jolt-native-handler-named? h "SIG_DFL") 0)
                         ((jolt-native-handler-named? h "SIG_IGN") 2)
                         (else 1))))
         (unless (or (not (= mode 1)) (jolt-signal-relay-start!))
           (unsupported))
         ;; the table first, so a signal the new disposition lets through
         ;; finds its handler; put back if the kernel refuses the signal
         (let ((r (jolt-with-mutex jolt-signal-handlers-mu
                    (let ((prev (swap!)))
                      (if (eqv? (jsig-relay-set n mode) 0)
                          (cons 'ok prev)
                          (begin (hashtable-set! jolt-signal-handlers n prev) #f))))))
           (if r (cdr r) (unsupported)))))
      ;; stock Chez: only what the watcher took at entry can reach a handler. A
      ;; signal it does not take would still run its default action, so refuse
      ;; rather than accept and never call it.
      ((and jolt-sigmask-ok? c-sigwait (unbox jolt-user-signals-taken)
            (memv n jolt-user-signals))
       (jolt-arm-shutdown!)
       (unless (jolt-signal-native-handler? h) (jolt-signal-keep-pending! n))
       (jolt-with-mutex jolt-signal-handlers-mu (swap!)))
      (else (unsupported))))))

;; Signal.raise: to the PROCESS, not this thread. This thread blocks the signal,
;; and only a process-directed one is left pending for the watcher's sigwait.
(define (jolt-signal-raise sig)
  (when (jolt-nil? sig)
    (throw-jvm 'NullPointerException "Cannot read field \"number\" because \"sig\" is null"))
  (when (and jsig-c-kill jsig-c-getpid)
    (jsig-c-kill (jsig-c-getpid) (jolt-signal-number-of sig)))
  jolt-nil)

;; under the simple name too: (Signal. n) after an import looks the name up as written
(register-class-ctor! "sun.misc.Signal" jolt-signal-ctor)
(register-class-ctor! "Signal" jolt-signal-ctor)
(register-class-statics! "sun.misc.Signal"
  (list (cons "handle" jolt-signal-handle)
        (cons "raise" jolt-signal-raise)))
(register-class-statics! "sun.misc.SignalHandler"
  (list (cons "SIG_DFL" jolt-sig-dfl)
        (cons "SIG_IGN" jolt-sig-ign)))
(register-host-methods! "signal"
  (list (cons "getName" (lambda (self) (jolt-signal-name-of self)))
        (cons "getNumber" (lambda (self) (jolt-signal-number-of self)))
        (cons "toString" (lambda (self) (string-append "SIG" (jolt-signal-name-of self))))
        (cons "hashCode" (lambda (self) (jolt-signal-number-of self)))
        (cons "equals" (lambda (self o)
                         (and (jolt-signal? o)
                              (eqv? (jolt-signal-number-of self) (jolt-signal-number-of o))
                              (string=? (jolt-signal-name-of self) (jolt-signal-name-of o)))))))
(register-host-methods! "signal-native-handler"
  (list (cons "toString" (lambda (self) (vector-ref (jhost-state self) 0)))
        (cons "handle" (lambda (self s)
                         (throw-jvm 'UnsupportedOperationException
                                    "invoking native signal handle not supported")))))
(register-eq-arm! (lambda (a b) (and (jolt-signal? a) (jolt-signal? b)))
                  (lambda (a b) (and (eqv? (jolt-signal-number-of a) (jolt-signal-number-of b))
                                     (string=? (jolt-signal-name-of a) (jolt-signal-name-of b)))))
(register-hash-arm! jolt-signal? jolt-signal-number-of)
(register-str-render! jolt-signal? (lambda (s) (string-append "SIG" (jolt-signal-name-of s))))
(register-str-render! jolt-signal-native-handler? (lambda (h) (vector-ref (jhost-state h) 0)))

;; --- a child must not inherit jolt's signal mask -----------------------------
;; Both spawn paths hand the calling thread's mask straight to the child —
;; posix_spawn with a NULL attrp, and Chez's own fork — and jolt blocks signals
;; in threads for its own reasons: SIGINT so ^C reaches the thread parked in
;; park-until-interrupt rather than an nREPL worker sitting in a foreign call, and
;; SIGINT/SIGTERM/SIGHUP so the watcher above can take them. Either one inherited
;; is wrong in a way that bites at once: a child with SIGTERM blocked survives the
;; very destroy the shutdown hook exists to call, and a child with SIGINT blocked
;; ignores ^C (jolt-e5sb). A JVM gives its children a default mask; so does this.
;;
;; The mask is emptied on THIS thread for the length of the spawn and put back
;; exactly as it was, so the whole of jolt's private masking is undone at once
;; rather than a named subset of it. That leaves one fork+exec in which jolt
;; itself is unmasked: a SIGTERM landing there kills it without running hooks,
;; and any watched signal still PENDING for the process (a Signal/raise the
;; watcher has not taken yet) is delivered to this thread at its default action.
;; So the posix_spawn path (process.ss proc-spawn-fd-level), which is every
;; ProcessBuilder / jolt.process spawn where posix_spawn resolves, gives the
;; child its empty mask through POSIX_SPAWN_SETSIGMASK and never opens the
;; window. This one is left for the spawns Chez's own fork makes (system,
;; process), which take no attributes.
(define jolt-empty-sigset (and jolt-sigmask-ok? (jolt-make-sigset '())))
(define (jolt-with-empty-sigmask thunk)
  (jolt-with-sigmask jolt-sig-setmask-how jolt-empty-sigset thunk))

(def-var! "jolt.host" "call-on-main-thread" jolt-call-on-main-thread)
(def-var! "jolt.host" "call-on-main-thread-async" jolt-call-on-main-thread-async)
(def-var! "jolt.host" "run-main-pump" jolt-run-main-pump)
(def-var! "jolt.host" "stop-main-pump" jolt-stop-main-pump)
(def-var! "jolt.host" "add-shutdown-hook" jolt-add-shutdown-hook)
(def-var! "jolt.host" "block-sigint" (lambda () (jolt-set-sigint-blocked #t)))
(def-var! "jolt.host" "park-until-interrupt" jolt-park-until-interrupt)
(def-var! "jolt.host" "interrupt-on-sigint!" jolt-interrupt-on-sigint!)

;; reference types report their JVM classes ((class (agent 1)) is
;; clojure.lang.Agent). The IDeref/IRef/IPending/IFn/IBlockingDeref answers come
;; from the class graph's rows for these names (class-hierarchy.ss, and the two
;; reify rows above): instance? and protocol dispatch both read the class a
;; value reports and take its ancestry from there, so there is no second list
;; of "which values are derefable" to keep in step with the graph.
(register-class-arm! jolt-agent? (lambda (x) "clojure.lang.Agent"))
(register-class-arm! jolt-delay? (lambda (x) "clojure.lang.Delay"))
(register-class-arm! (lambda (x) (jvol? x)) (lambda (x) "clojure.lang.Volatile"))
(register-class-arm! (lambda (x) (var-cell? x)) (lambda (x) "clojure.lang.Var"))
;; ...and instance? memoizes these four by kind (records-interop.ss ref-kind-key).
;; The future probe is a bare record: making one through future-call starts a thread.
(set-ref-kind-extra-hook!
  (lambda (x)
    (cond ((jolt-delay? x) "clojure.lang.Delay")
          ((jolt-promise? x) "clojure.core$promise$reify__0")
          ((jolt-future? x) "clojure.core$future_call$reify__0")
          ((jolt-agent? x) "clojure.lang.Agent")
          (else #f)))
  (lambda ()
    (list (jolt-make-delay (lambda () jolt-nil))
          (jolt-promise-new)
          (make-jolt-future #f #f #f jolt-nil (make-mutex) (jolt-make-cv) #f)
          (jolt-agent-new jolt-nil))))
(register-class-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "user-thread"))) (lambda (x) "java.lang.Thread"))
