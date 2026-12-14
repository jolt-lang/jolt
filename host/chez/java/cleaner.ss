;; java.lang.ref.Cleaner on Chez. A guardian tracks a registration token
;; that an ephemeron keeps alive while the referent is reachable. A shared
;; daemon runs callbacks outside the collector, in an ordinary thread context.

;; A persistent wakeup is needed because a collector cannot take the mutex of
;; a thread it has stopped. Use an auto-reset event on Windows and a pipe with
;; at most one outstanding byte on POSIX. All foreign symbols and storage are
;; resolved before the wakeup is installed.
(define-win32-proc cleaner-win-create
  "kernel32.dll" "CreateEventW" (void* int int void*) void*)
(define-win32-proc cleaner-win-set
  "kernel32.dll" "SetEvent" (void*) int)
(define-win32-proc-blocking cleaner-win-wait
  "kernel32.dll" "WaitForSingleObject" (void* unsigned-32) unsigned-32)

(define (cleaner-win-wakeup)
  (let* ((create (cleaner-win-create))
         (signal (cleaner-win-set))
         (wait (cleaner-win-wait))
         (event (and create signal wait (create 0 0 0 0))))
    (unless (and event (not (= event 0)))
      (throw-jvm 'IllegalStateException "Cannot create Cleaner wakeup event"))
    (values (lambda () (signal event))
            (lambda ()
              (unless (zero? (call-with-thread-state 'WAITING
                              (lambda () (wait event #xffffffff))))
                (throw-jvm 'IllegalStateException "Cannot wait for Cleaner wakeup"))))))

(define cleaner-pipe (jolt-foreign-proc-safe "pipe" '(void*) 'int))
(define cleaner-pipe2 (jolt-foreign-proc-safe "pipe2" '(void* int) 'int))
(define cleaner-fcntl (jolt-foreign-proc-safe (__varargs_after 2) "fcntl" '(int int int) 'int))
(define cleaner-close (jolt-foreign-proc-safe "close" '(int) 'int))
(define cleaner-read (jolt-foreign-proc-collect-safe "read" '(int void* size_t) 'ssize_t))
(define cleaner-write (jolt-foreign-proc-safe "write" '(int void* size_t) 'ssize_t))

(define (cleaner-posix-wakeup)
  (unless (and cleaner-pipe cleaner-fcntl cleaner-close cleaner-read cleaner-write)
    (throw-jvm 'IllegalStateException "Cleaner wakeup pipe is unavailable"))
  (let ((fds (sa-foreign-alloc 8)))
    (let-values (((input output)
                  (dynamic-wind
                    void
                    (lambda ()
                      (let* ((cloexec? (and (eq? (sa-os-family) 'linux)
                                           cleaner-pipe2
                                           (zero? (cleaner-pipe2 fds #x80000))))
                             (ok? (or cloexec? (zero? (cleaner-pipe fds)))))
                        (unless ok?
                          (throw-jvm 'IllegalStateException "Cannot create Cleaner wakeup pipe"))
                        (let ((input (sa-foreign-ref 'int fds 0))
                              (output (sa-foreign-ref 'int fds 4)))
                          ;; F_SETFD / FD_CLOEXEC for platforms without pipe2.
                          (unless (or cloexec?
                                      (and (zero? (cleaner-fcntl input 2 1))
                                           (zero? (cleaner-fcntl output 2 1))))
                            (cleaner-close input)
                            (cleaner-close output)
                            (throw-jvm 'IllegalStateException "Cannot make Cleaner pipe close on exec"))
                          (values input output))))
                    (lambda () (sa-foreign-free fds)))))
      (let ((pending (box #f))
            (sent-byte (sa-foreign-alloc 1))
            (received-byte (sa-foreign-alloc 1)))
        (sa-foreign-set! 'unsigned-8 sent-byte 0 1)
        (values
          (lambda ()
            (when (sa-box-cas! pending #f #t)
              ;; The worker clears pending only after consuming the byte, and
              ;; drains the guardian after that store. A collection before the
              ;; store is covered by the current drain; one after wakes the next.
              (let retry ()
                (let-values (((count errno) (io-call+errno (cleaner-write output sent-byte 1))))
                  (unless (= count 1)
                    (if (= errno 4)         ; EINTR
                        (retry)
                        (set-box! pending #f)))))))
          (lambda ()
            (call-with-thread-state 'WAITING
              (lambda ()
                (let retry ()
                  (let-values (((count errno) (io-call+errno (cleaner-read input received-byte 1))))
                    (unless (= count 1)
                      (if (= errno 4)       ; EINTR
                          (retry)
                          (throw-jvm 'IllegalStateException "Cannot read Cleaner wakeup pipe")))))))
            (set-box! pending #f)))))))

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

(define (cleaner-worker! wait)
  (let loop ()
    (wait)
    (let drain ()
      (let ((cell (cleaner-guardian)))
        (when cell
          ;; An action that raises must not kill the shared daemon.
          (guard (e (#t jolt-nil)) (cleaner-run-once! cell))
          (drain))))
    (loop)))

(define (cleaner-create)
  (jolt-with-mutex cleaner-start-mutex
    (unless cleaner-started?
      (let-values (((wake wait) (if (eq? (sa-os-family) 'windows)
                                    (cleaner-win-wakeup)
                                    (cleaner-posix-wakeup))))
        ;; Dormant: until something is registered the daemon only waits on the
        ;; wakeup and drains an empty guardian, running no jolt code, so creating
        ;; a Cleaner does not by itself put the process on the multi-threaded
        ;; paths (lazy-bridge.ss fork-thread-dormant). cleaner-register marks it.
        (fork-thread-dormant (lambda () (cleaner-worker! wait)))
        (sa-gc-set-cleanup-wakeup! wake)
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
