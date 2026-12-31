;; java.lang.ref on Chez: SoftReference, WeakReference, PhantomReference,
;; ReferenceQueue, and the collection wakeup they share with java.lang.ref.Cleaner
;; (cleaner.ss, loaded after this file).
;;
;; Real GC reclamation via Chez's generational collector: the referent is held
;; through a weak pair (collected once otherwise unreachable, leaving the bwp
;; object), and a guardian registered on the referent makes the reference itself
;; available the moment its referent is reclaimed — which the ReferenceQueue
;; surfaces as enqueued, exactly like the JVM. (Chez has no softer-than-weak
;; reference, so a SoftReference clears on unreachability rather than under memory
;; pressure — its SoftCache evicts more eagerly than the JVM's, but it is genuine
;; GC eviction, not an unbounded strong cache. Immediates like fixnums/keywords
;; are never collected.)

;; ---- the collection wakeup ----
;; A persistent wakeup is needed because a collector cannot take the mutex of
;; a thread it has stopped: a daemon waits on one, and the collection wakes it.
;; Use an auto-reset event on Windows and a pipe with at most one outstanding
;; byte on POSIX. All foreign symbols and storage are resolved before the wakeup
;; is installed.
(define-win32-proc gc-wakeup-win-create
  "kernel32.dll" "CreateEventW" (void* int int void*) void*)
(define-win32-proc gc-wakeup-win-set
  "kernel32.dll" "SetEvent" (void*) int)
(define-win32-proc-blocking gc-wakeup-win-wait
  "kernel32.dll" "WaitForSingleObject" (void* unsigned-32) unsigned-32)

(define (gc-wakeup-win who)
  (let* ((create (gc-wakeup-win-create))
         (signal (gc-wakeup-win-set))
         (wait (gc-wakeup-win-wait))
         (event (and create signal wait (create 0 0 0 0))))
    (unless (and event (not (= event 0)))
      (throw-jvm 'IllegalStateException (string-append "Cannot create " who " wakeup event")))
    (values (lambda () (signal event))
            (lambda ()
              (unless (zero? (call-with-thread-state 'WAITING
                              (lambda () (wait event #xffffffff))))
                (throw-jvm 'IllegalStateException (string-append "Cannot wait for " who " wakeup")))))))

(define gc-wakeup-pipe (jolt-foreign-proc-safe "pipe" '(void*) 'int))
(define gc-wakeup-pipe2 (jolt-foreign-proc-safe "pipe2" '(void* int) 'int))
(define gc-wakeup-fcntl (jolt-foreign-proc-safe (__varargs_after 2) "fcntl" '(int int int) 'int))
(define gc-wakeup-close (jolt-foreign-proc-safe "close" '(int) 'int))
(define gc-wakeup-read (jolt-foreign-proc-collect-safe "read" '(int void* size_t) 'ssize_t))
(define gc-wakeup-write (jolt-foreign-proc-safe "write" '(int void* size_t) 'ssize_t))

(define (gc-wakeup-posix who)
  (unless (and gc-wakeup-pipe gc-wakeup-fcntl gc-wakeup-close gc-wakeup-read gc-wakeup-write)
    (throw-jvm 'IllegalStateException (string-append who " wakeup pipe is unavailable")))
  (let ((fds (sa-foreign-alloc 8)))
    (let-values (((input output)
                  (dynamic-wind
                    jolt-finally-in
                    (lambda ()
                      (let* ((cloexec? (and (eq? (sa-os-family) 'linux)
                                           gc-wakeup-pipe2
                                           (zero? (gc-wakeup-pipe2 fds #x80000))))
                             (ok? (or cloexec? (zero? (gc-wakeup-pipe fds)))))
                        (unless ok?
                          (throw-jvm 'IllegalStateException (string-append "Cannot create " who " wakeup pipe")))
                        (let ((input (sa-foreign-ref 'int fds 0))
                              (output (sa-foreign-ref 'int fds 4)))
                          ;; F_SETFD / FD_CLOEXEC for platforms without pipe2.
                          (unless (or cloexec?
                                      (and (zero? (gc-wakeup-fcntl input 2 1))
                                           (zero? (gc-wakeup-fcntl output 2 1))))
                            (gc-wakeup-close input)
                            (gc-wakeup-close output)
                            (throw-jvm 'IllegalStateException (string-append "Cannot make " who " pipe close on exec")))
                          (values input output))))
                    (lambda () (sa-foreign-free fds)))))
      (let ((pending (box #f))
            (sent-byte (sa-foreign-alloc 1))
            (received-byte (sa-foreign-alloc 1)))
        (sa-foreign-set! 'unsigned-8 sent-byte 0 1)
        (values
          (lambda ()
            (when (sa-box-cas! pending #f #t)
              ;; The daemon clears pending only after consuming the byte, and
              ;; drains its guardian after that store. A collection before the
              ;; store is covered by the current drain; one after wakes the next.
              (let retry ()
                (let-values (((count errno) (io-call+errno (gc-wakeup-write output sent-byte 1))))
                  (unless (= count 1)
                    (if (= errno 4)         ; EINTR
                        (retry)
                        (set-box! pending #f)))))))
          (lambda ()
            (call-with-thread-state 'WAITING
              (lambda ()
                (let retry ()
                  (let-values (((count errno) (io-call+errno (gc-wakeup-read input received-byte 1))))
                    (unless (= count 1)
                      (if (= errno 4)       ; EINTR
                          (retry)
                          (throw-jvm 'IllegalStateException (string-append "Cannot read " who " wakeup pipe"))))))))
            (set-box! pending #f)))))))

;; (make-gc-wakeup who) -> (values wake wait): WAKE is safe to call with the
;; world stopped (sa-gc-add-cleanup-wakeup!) and leaves at most one wakeup
;; outstanding; WAIT blocks the daemon until the next one. WHO names the daemon
;; in the IllegalStateException a missing pipe or event raises.
(define (make-gc-wakeup who)
  (if (eq? (sa-os-family) 'windows) (gc-wakeup-win who) (gc-wakeup-posix who)))

;; ---- references and queues ----
;; ref-queue state: #(guardian pending-front pending-rear mutex cv) — the pending
;; refs as a front/rear two-list queue (rq-add! is one cons; the old single list
;; was re-copied per append, O(n^2) across a mass eviction's pump), and the
;; condition a blocked remove() waits on.
;; reference state: #(weak-pair queue status proxy). PROXY is the proxy that stands
;; over the reference, which is then what the queue hands out, or #f. The status is
;; where the reference is on its one trip through its queue, the JVM's Reference.queue
;; states:
;;   #f        not enqueued yet: the collector enqueues it when its referent goes
;;   cleared   cleared by the program (.clear) before that: the collector no
;;             longer enqueues it, as on the JVM, where a cleared reference has no
;;             referent left to discover; an explicit .enqueue still may
;;   enqueued  on its queue, put there by the collector or by .enqueue
;;   dequeued  taken off by poll or remove, and never enqueued again
;; So a reference comes off its queue at most once. The guardian still holds a
;; reference that was enqueued by hand or cleared until its referent goes, and
;; rq-pump! then drops it rather than queueing it a second time.
;;
;; Every read or write of a queue's state, and every status change of a reference
;; registered with it, holds the queue's mutex (slot 3). Taking one entry out of
;; a Chez guardian is an unlocked read-modify-write of its queue (cp0's
;; inline-make-guardian: read the head cell, set the head to the cell's cdr, then
;; clear the cell to (#f . #f)). Two threads that drain one guardian at once can
;; both take the same head cell. The slower one then stores the cleared cdr, #f,
;; as the guardian's head, and every later drain runs an unchecked (car #f):
;; SIGSEGV at address 0xd, in every poll from then on (#2259). A JVM
;; ReferenceQueue may be polled from any thread, so the lock is here and not left
;; to the caller. Registering a referent ((guardian v ref) in make-reference)
;; needs no lock: it goes on the registering thread's own list.
(define (rq-guardian-of q) (vector-ref (jhost-state q) 0))
(define (rq-mutex-of q) (vector-ref (jhost-state q) 3))
(define (rq-cv-of q) (vector-ref (jhost-state q) 4))
(define (reference-status r) (vector-ref (jhost-state r) 2))
(define (reference-status-set! r s) (vector-set! (jhost-state r) 2 s))
;; under the queue's mutex; wakes a remove() waiting on the queue
(define (rq-add! q ref)
  (reference-status-set! ref 'enqueued)
  (let ((st (jhost-state q))) (vector-set! st 2 (cons ref (vector-ref st 2))))
  (jolt-cv-wake! (rq-cv-of q)))
;; under the queue's mutex: move the references whose referents the collector
;; reclaimed onto the queue, all but those already enqueued or cleared
(define (rq-pump! q)
  (let loop ()
    (let ((rep ((rq-guardian-of q))))
      (when rep
        (unless (reference-status rep) (rq-add! q rep))
        (loop)))))
;; under the queue's mutex: the next reference, or nil
(define (rq-take! q)
  (rq-pump! q)
  (let ((st (jhost-state q)))
    (when (and (null? (vector-ref st 1)) (pair? (vector-ref st 2)))
      (vector-set! st 1 (reverse (vector-ref st 2)))
      (vector-set! st 2 '()))
    (let ((l (vector-ref st 1)))
      (if (null? l)
          jolt-nil
          (let ((r (car l)))
            (vector-set! st 1 (cdr l))
            (reference-status-set! r 'dequeued)
            (or (vector-ref (jhost-state r) 3) r))))))
(define (rq-poll q) (jolt-with-mutex (rq-mutex-of q) (rq-take! q)))
;; ---- the reference handler ----
;; The JVM's Reference Handler thread, cut down to what a blocked remove() needs.
;; A guardian fills during a collection, and the only code that runs then is the
;; cleanup wakeups (sa-gc-add-cleanup-wakeup!), with the world stopped: no
;; queue's mutex can be taken there to signal its waiters, since a stopped thread
;; may hold it. So the wakeup only pokes this daemon (make-gc-wakeup), and the
;; daemon, in an ordinary thread, wakes every queue a remove() is waiting on. A
;; woken remove() drains the guardian itself (rq-take!), so the daemon never
;; touches a queue's contents, and a collection that reclaimed nothing of a
;; queue's costs its waiters one spurious wake.
;;
;; rq-waiting counts the remove() calls waiting per queue. A waiter is counted
;; BEFORE the look at the queue that decides whether it parks (the fast-path
;; poll ahead of that only answers a reference already there), so a collection
;; after that look always reaches it: the daemon takes the queue's mutex to wake
;; it, and the waiter holds that mutex from its look until it is parked. It
;; stays counted while a virtual thread is parked (rq-remove). Started on the
;; first remove() that has to wait, so a program that never blocks on a queue
;; has no daemon.
(define rq-waiting (make-eq-hashtable))   ; queue -> waiting remove() calls
(define rq-waiting-mutex (make-mutex))
(define rq-handler-mutex (make-mutex))
(define rq-handler-started? #f)

(define (rq-wake-waiters!)
  (for-each (lambda (q) (jolt-with-mutex (rq-mutex-of q) (jolt-cv-wake! (rq-cv-of q))))
            (jolt-with-mutex rq-waiting-mutex (vector->list (hashtable-keys rq-waiting)))))

(define (rq-handler-ensure-started!)
  (jolt-with-mutex rq-handler-mutex
    (unless rq-handler-started?
      (let-values (((wake wait) (make-gc-wakeup "Reference Handler")))
        ;; Dormant, and for good: the handler only signals condition variables
        ;; and never touches a jolt value, so it is no second mutator and must
        ;; not put the process on the multi-threaded paths (lazy-bridge.ss
        ;; fork-thread-dormant; the Cleaner daemon is forked the same way).
        (fork-runtime-thread-dormant
          (lambda ()
            (let loop ()
              (wait)
              ;; nothing here runs user code, but a daemon that died would
              ;; leave every later remove() waiting for good
              (guard (e (#t #f)) (rq-wake-waiters!))
              (loop))))
        (sa-gc-add-cleanup-wakeup! wake)
        (set! rq-handler-started? #t)))))

(define (rq-waiting-update! q delta)
  (jolt-with-mutex rq-waiting-mutex
    (let ((n (+ delta (hashtable-ref rq-waiting q 0))))
      (if (zero? n) (hashtable-delete! rq-waiting q) (hashtable-set! rq-waiting q n)))))

;; ReferenceQueue.remove() and remove(timeout): wait for a reference, for at most
;; timeout ms when it is positive and forever when it is 0 (the JDK's reading).
;; An interrupt throws InterruptedException at once, and a negative timeout is
;; IllegalArgumentException. A reference already queued is answered with no
;; wait, no daemon and no clock read.
(define (rq-remove q timeout)
  (let ((ms (jnum->exact timeout)))
    (when (negative? ms)
      (throw-jvm (quote IllegalArgumentException) "Negative timeout value"))
    (let ((r (rq-poll q)))
      (if (not (jolt-nil? r))
          r
          (let ((counted? #f))
            (rq-handler-ensure-started!)
            ;; A virtual thread's park leaves this dynamic-wind and its resume
            ;; re-enters it. The waiter stays counted across the park, which is
            ;; when it most needs the handler, so it is counted once and given
            ;; back only on a real exit (jolt-park-unwinding?, as
            ;; jolt-call-blocked-on does).
            (dynamic-wind
              (lambda ()
                (unless counted?
                  (set! counted? #t)
                  (rq-waiting-update! q 1)))
              (lambda ()
                (jolt-cv-wait-interruptibly "ReferenceQueue.remove"
                  (rq-mutex-of q) (rq-cv-of q) (and (positive? ms) (jolt-timeout ms))
                  (lambda (timed-out?)
                    (let ((r (rq-take! q)))
                      (cond ((not (jolt-nil? r)) r)
                            (timed-out? jolt-nil)
                            (else jolt-cv-again))))))
              (lambda ()
                (when (and counted? (not (jolt-park-unwinding?)))
                  (set! counted? #f)
                  (rq-waiting-update! q -1)))))))))
(define (a-ref-queue? x) (and (jhost? x) (string=? (jhost-tag x) "ref-queue")))
;; the queue a reference was made with, or #f
(define (reference-queue r)
  (let ((rq (vector-ref (jhost-state r) 1))) (and (a-ref-queue? rq) rq)))
;; Reference.reachabilityFence(obj): obj stays strongly reachable until the call,
;; so a weak or soft reference to it (or a Cleaner watching it) cannot fire
;; before the code ahead of the fence is done with it. Chez's keep-live is the
;; same contract: the compiler may not drop obj before this point.
(register-class-statics! "java.lang.ref.Reference"
  (list (cons "reachabilityFence" (lambda (obj) (keep-live obj) jolt-nil))))
;; Each reference class has its own tag (class-hierarchy.ss maps the tag to the class).
;; They have one set of methods, but for a PhantomReference's get.
(define (make-reference tag v rest)
  (let* ((rq (if (pair? rest) (car rest) jolt-nil))
         (ref (make-jhost tag (vector (weak-cons v #f) rq #f #f))))
    (when (a-ref-queue? rq) ((rq-guardian-of rq) v ref))   ; fire on the referent's collection
    ref))
(for-each (lambda (nm) (register-class-ctor! nm (lambda (v . rest) (make-reference "soft-ref" v rest))))
          '("SoftReference" "java.lang.ref.SoftReference"))
(for-each (lambda (nm) (register-class-ctor! nm (lambda (v . rest) (make-reference "weak-ref" v rest))))
          '("WeakReference" "java.lang.ref.WeakReference"))
(for-each (lambda (nm)
            (register-class-ctor! nm
              (case-lambda
                ((v rq) (make-reference "phantom-ref" v (list rq)))
                (_ (throw-no-ctor "java.lang.ref.PhantomReference")))))
          '("PhantomReference" "java.lang.ref.PhantomReference"))
(define reference-tags '("weak-ref" "soft-ref" "phantom-ref"))
(for-each (lambda (tag)
            (proxy-attach-hook! tag (lambda (base proxy) (vector-set! (jhost-state base) 3 proxy))))
          reference-tags)
;; the referent, or nil once cleared — by the program or by the collector
(define (reference-referent self)
  (let ((r (car (vector-ref (jhost-state self) 0))))
    (if (bwp-object? r) jolt-nil r)))
(define (reference-forget-referent! self) (set-car! (vector-ref (jhost-state self) 0) jolt-nil))
;; Reference.clear(): the referent goes, and the collector will not enqueue the
;; reference for it. Unless the collector got there first: a referent already
;; reclaimed (its weak car is the bwp object) has its reference waiting in the
;; guardian, which on the JVM is already pending, and that enqueue still lands.
(define (reference-clear! self)
  (let ((rq (reference-queue self)))
    (if rq
        (jolt-with-mutex (rq-mutex-of rq)
          (unless (or (reference-status self) (bwp-object? (car (vector-ref (jhost-state self) 0))))
            (reference-status-set! self 'cleared))
          (reference-forget-referent! self))
        (reference-forget-referent! self))
    jolt-nil))
;; Reference.enqueue(): clears the referent, queue or not, then answers whether it
;; put the reference on its queue: false with no queue, and false once it has
;; been enqueued, by the collector or by hand, even after it was dequeued.
(define (reference-enqueue! self)
  (reference-forget-referent! self)
  (let ((rq (reference-queue self)))
    (and rq
         (jolt-with-mutex (rq-mutex-of rq)
           (and (memq (reference-status self) '(#f cleared))
                (begin (rq-add! rq self) #t))))))
;; Reference.isEnqueued(): on its queue now, by the collector included, so the
;; guardian is drained first
(define (reference-enqueued? self)
  (let ((rq (reference-queue self)))
    (and rq
         (jolt-with-mutex (rq-mutex-of rq)
           (rq-pump! rq)
           (eq? (reference-status self) 'enqueued)))))
(for-each
  (lambda (tag)
    (register-host-methods! tag
      (list (cons "get" (if (string=? tag "phantom-ref") (lambda (self) jolt-nil) reference-referent))
            (cons "clear" reference-clear!)
            ;; Reference.refersTo(obj): identity against the referent, so a cleared
            ;; reference refers to null — the JDK 16 spelling of "is it still x"
            ;; that avoids strengthening the referent the way get() does.
            (cons "refersTo" (lambda (self x) (eq? (reference-referent self) x)))
            (cons "isEnqueued" reference-enqueued?)
            (cons "enqueue" reference-enqueue!))))
  reference-tags)
(define (make-ref-queue . _) (make-jhost "ref-queue" (vector (make-guardian) '() '() (make-mutex) (jolt-make-cv))))
(for-each (lambda (nm) (register-class-ctor! nm make-ref-queue))
          '("ReferenceQueue" "java.lang.ref.ReferenceQueue"))
(register-host-methods! "ref-queue"
  (list (cons "poll" (lambda (self) (rq-poll self)))
        (cons "remove" (case-lambda
                         ((self) (rq-remove self 0))
                         ((self timeout) (rq-remove self timeout))))))

