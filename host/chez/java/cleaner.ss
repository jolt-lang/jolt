;; java.lang.ref.Cleaner on Chez. A guardian tracks a registration token
;; that an ephemeron keeps alive while the referent is reachable. A shared
;; daemon runs callbacks outside the collector, in an ordinary thread context,
;; woken after each collection by a make-gc-wakeup (references.ss).

(define cleaner-guardian (make-guardian))
(define cleaner-start-mutex (make-mutex))
(define cleaner-started? #f)

;; Guardian representatives are reached after the collector has decided which
;; tokens died. Keep the ephemerons rooted independently while registered so a
;; live referent protects its token even when the caller discards the Cleanable.
(define cleaner-registrations (make-eq-hashtable))
(define cleaner-registrations-mutex (make-mutex))

(define (cleaner-run-once! cell)
  (let ((registration
          (jolt-with-mutex cleaner-registrations-mutex
            (let ((registration (unbox cell)))
              (when registration
                (set-box! cell #f)
                (hashtable-delete! cleaner-registrations cell))
              registration))))
    ;; The action is outside the lock and the registration is already detached.
    ;; Explicit clean releases the ephemeron even if the referent lives.
    (when registration ((cdr registration)))
    jolt-nil))

;; The daemon is a thread of its own, as the JDK's is: an action sees the roots,
;; not what was bound in the thread that happened to create the first Cleaner (a
;; pool worker starts the same way, concurrency.ss executor-spawn-worker!), and
;; an action that interrupts itself does not interrupt the next one.
(define (cleaner-worker! wait)
  (dyn-binding-stack '())
  (chez-current-ns-param thread-root-ns)
  (rdr-default-modes!)
  (let loop ()
    (wait)
    (let drain ()
      (let ((cell (cleaner-guardian)))
        (when cell
          ;; An action that raises must not kill the shared daemon.
          (guard (e (#t jolt-nil)) (cleaner-run-once! cell))
          (set-box! (current-interrupt-box) #f)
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
        (fork-thread-dormant (lambda () (cleaner-worker! wait)))
        (sa-gc-add-cleanup-wakeup! wake)
        (set! cleaner-started? #t))))
  (make-jhost "cleaner" #f))

(define (cleaner-register self referent action)
  (when (or (jolt-nil? referent) (jolt-nil? action))
    (throw-jvm 'NullPointerException jolt-nil))
  ;; The action is a second mutator: the daemon runs it while the program's own
  ;; threads run, and it can touch any jolt value they can. Flip before the
  ;; registration exists, on the registering thread, for the reason
  ;; jolt-register-shutdown-hook! does (concurrency.ss): flipping as the daemon
  ;; wakes would let it force a cell published without a release fence.
  (jolt-mark-mt!)
  (let* ((token (box #f))
         (cell (box (cons (ephemeron-cons referent token) (runnable->thunk action)))))
    (jolt-with-mutex cleaner-registrations-mutex
      (hashtable-set! cleaner-registrations cell #t))
    (cleaner-guardian token cell)
    (keep-live referent)
    (make-jhost "cleanable" cell)))

;; Cleaner.create(ThreadFactory) would give each Cleaner its own thread; every
;; Cleaner here shares the one daemon, so that overload says so rather than
;; ignoring the factory.
(register-class-statics! "java.lang.ref.Cleaner"
  (list (cons "create"
              (case-lambda
                (() (cleaner-create))
                ((factory)
                 (throw-jvm 'UnsupportedOperationException
                            "Cleaner.create(ThreadFactory) is not supported; use Cleaner.create()"))))))
(register-host-methods! "cleaner" (list (cons "register" cleaner-register)))
(register-host-methods! "cleanable" (list (cons "clean" (lambda (self) (cleaner-run-once! (jhost-state self))))))
