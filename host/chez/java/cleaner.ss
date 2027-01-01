;; java.lang.ref.Cleaner on Chez. A guardian tracks a registration token
;; that an ephemeron keeps alive while the referent is reachable, and a thread
;; runs the actions outside the collector, in an ordinary thread context. The
;; Cleaners of Cleaner.create() share a guardian and a daemon, woken after each
;; collection by a make-gc-wakeup (references.ss). A Cleaner made with a
;; ThreadFactory has a guardian of its own, a ReferenceQueue's, drained by the
;; thread the factory answers, which is woken as a remove() on that queue is.
;;
;; A Cleaner's state is #f, or #(queue live) for one with a thread of its own:
;; LIVE is how many of its registrations have not run.

(define cleaner-guardian (make-guardian))
(define cleaner-start-mutex (make-mutex))
(define cleaner-started? #f)

;; Guardian representatives are reached after the collector has decided which
;; tokens died. Keep the ephemerons rooted independently while registered so a
;; live referent protects its token even when the caller discards the Cleanable.
(define cleaner-registrations (make-eq-hashtable))
(define cleaner-registrations-mutex (make-mutex))   ; a Cleaner's LIVE as well

;; Register THUNK for REFERENT with the Cleaner of state OWN: the cell holding
;; #(ephemeron thunk own) until the thunk runs.
(define (cleaner-watch! own referent thunk)
  (let* ((token (box #f))
         (cell (box (vector (ephemeron-cons referent token) thunk own))))
    (jolt-with-mutex cleaner-registrations-mutex
      (when own (vector-set! own 1 (fx+ (vector-ref own 1) 1)))
      (hashtable-set! cleaner-registrations cell #t))
    ((if own (rq-guardian-of (vector-ref own 0)) cleaner-guardian) token cell)
    (keep-live referent)
    cell))

(define (cleaner-run-once! cell)
  (let ((registration
          (jolt-with-mutex cleaner-registrations-mutex
            (let ((registration (unbox cell)))
              (when registration
                (set-box! cell #f)
                (hashtable-delete! cleaner-registrations cell)
                (let ((own (vector-ref registration 2)))
                  (when own (vector-set! own 1 (fx- (vector-ref own 1) 1)))))
              registration))))
    ;; The action is outside the lock and the registration is already detached.
    ;; Explicit clean releases the ephemeron even if the referent lives.
    (when registration ((vector-ref registration 1)))
    jolt-nil))

;; Run the action of a cell the collector gave back: one that raises must not end
;; the thread it runs on. No interrupt of that thread reaches an action, neither one
;; that came while it waited, which the wait takes no notice of, nor an earlier
;; action's own.
(define (cleaner-run-found! cell)
  (set-box! (current-interrupt-box) #f)
  (jolt-call-program (lambda () (cleaner-run-once! cell))))

;; The daemon is a thread of its own, as the JDK's is: an action sees the roots,
;; and one that interrupts itself does not interrupt the next one.
(define (cleaner-worker! wait)
  (let loop ()
    (wait)
    (let drain ()
      (let ((cell (cleaner-guardian)))
        (when cell
          (cleaner-run-found! cell)
          (drain))))
    (loop)))

(define (cleaner-create)
  (jolt-with-mutex cleaner-start-mutex
    (unless cleaner-started?
      (let-values (((wake wait) (make-gc-wakeup "Cleaner")))
        ;; Dormant: until something is registered the daemon only waits on the
        ;; wakeup and drains an empty guardian, running no jolt code, so creating
        ;; a Cleaner does not by itself put the process on the multi-threaded
        ;; paths (lazy-bridge.ss fork-thread-dormant). cleaner-register marks it.
        (fork-runtime-thread-dormant (lambda () (cleaner-worker! wait)))
        (sa-gc-add-cleanup-wakeup! wake)
        (set! cleaner-started? #t))))
  (make-jhost "cleaner" #f))

;; The Runnable of a Cleaner's own thread: the actions of its registrations as
;; their referents go, until none is left. The Cleaner is its own first
;; registration, as CleanerImpl has it, so the thread runs for as long as there is
;; the Cleaner or anything it still watches.
(define (cleaner-own-worker own)
  (let ((queue (vector-ref own 0)))
    (define (watch)
      (rq-handler-ensure-started!)
      (rq-waiting-update! queue 1)
      (let loop ()
        ;; the guardian is read with the queue's mutex held, so a collection's
        ;; wake cannot fall between the read and the wait
        (let ((cell (jolt-cv-wait (rq-mutex-of queue) (rq-cv-of queue) #f
                      (lambda (timed-out?)
                        (or ((rq-guardian-of queue))
                            (if (fx=? 0 (vector-ref own 1)) 'done jolt-cv-again))))))
          (unless (eq? cell 'done)
            (cleaner-run-found! cell)
            (loop))))
      (rq-waiting-update! queue -1)
      jolt-nil)
    ;; the runtime's own work on a thread of the program's, so a hold (rt.ss jolt-held);
    ;; but a virtual thread parks in the wait, which it cannot in one
    (lambda () (if (jolt-current-fiber) (watch) (jolt-held (watch))))))

(define (cleaner-create-own factory)
  (when (jolt-nil? factory) (throw-jvm 'NullPointerException "threadFactory"))
  (jolt-checkcast "java.util.concurrent.ThreadFactory" factory)
  ;; its thread is a second mutator from the start
  (jolt-mark-mt!)
  (let* ((own (vector (make-ref-queue) 0))
         (self (make-jhost "cleaner" own))
         (thread (record-method-dispatch factory "newThread" (jolt-list (cleaner-own-worker own)))))
    (when (jolt-nil? thread)
      (throw-jvm 'NullPointerException
                 "Cannot invoke \"java.lang.Thread.setDaemon(boolean)\" because \"thread\" is null"))
    (record-method-dispatch thread "setDaemon" (jolt-list #t))
    (cleaner-watch! own self void)
    (record-method-dispatch thread "start" jolt-nil)
    self))

(define (cleaner-register self referent action)
  (when (or (jolt-nil? referent) (jolt-nil? action))
    (throw-jvm 'NullPointerException jolt-nil))
  ;; The action is a second mutator: the daemon runs it while the program's own
  ;; threads run, and it can touch any jolt value they can. Flip before the
  ;; registration exists, on the registering thread, for the reason
  ;; jolt-register-shutdown-hook! does (concurrency.ss): flipping as the daemon
  ;; wakes would let it force a cell published without a release fence.
  (jolt-mark-mt!)
  (make-jhost "cleanable" (cleaner-watch! (jhost-state self) referent (runnable->thunk action))))

(register-class-statics! "java.lang.ref.Cleaner"
  (list (cons "create" (case-lambda
                         (() (cleaner-create))
                         ((factory) (cleaner-create-own factory))))))
(register-host-methods! "cleaner" (list (cons "register" cleaner-register)))
(register-host-methods! "cleanable" (list (cons "clean" (lambda (self) (cleaner-run-once! (jhost-state self))))))
