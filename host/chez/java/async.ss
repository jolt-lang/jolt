;; async.ss — clojure.core.async channel primitives.
;;
;; A channel is a queue under a Chez mutex, with a condition for the threads that wait
;; on it and lists of handlers for everything else that does. The ops here block their
;; thread; on a fiber, which is what a `go` block is unless *go-backend* says :thread,
;; fibers-async.ss parks it instead. So <! and >! work ANYWHERE, in functions a go
;; block calls and outside of one, which is a superset of the JVM model.
;;
;; Channel: an unbuffered channel is a rendezvous (the putter blocks until its
;; value is taken); a buffered (chan n) put blocks only when full; dropping/sliding
;; buffers never block the putter. A transducer is applied on the put side; an
;; optional ex-handler catches a throw from the transducer step.
;;
;; This file provides the primitives; the higher-level dataflow API (mult, mix,
;; pub/sub, pipeline, map, merge, reduce, …) is a Clojure overlay over them.
;; `thread` is a macro here (mark-macro!) expanding to thread-spawn. `go` and
;; `go-loop` are NOT: they live in the overlay, because the CPS pass that decides
;; a park's representation per site needs &env, macroexpand and resolve, which a
;; Scheme expander over reader forms does not have. go-spawn — the runtime the
;; overlay's fallback path emits — stays here. Loaded after concurrency.ss
;; (reuses ms->duration). Requires a threaded Chez build.

;; --- buffers ----------------------------------------------------------------
;; Keep the FIFO on an explicit buffer: the caller may retain it and observe
;; its occupancy after handing it to chan. The length is one fixnum read,
;; including when an xform counts its own buffer under the channel mutex.
(define-record-type (async-buffer %make-async-buffer async-buffer?)
  (fields n kind items mu) (nongenerative async-buffer-v2))
(define (make-async-buffer n kind)
  (%make-async-buffer n kind (ac-qnew) (make-mutex)))
(register-count-arm! async-buffer? (lambda (b) (vector-ref (async-buffer-items b) 2)))
(define (jolt-async-buffer n)
  (unless (jolt-pos? n) (async-assert-failed "fixed buffers must have size > 0\n(pos? n)"))
  (make-async-buffer (jolt-unbox-long n) 'fixed))
(define (jolt-async-dropping-buffer n) (make-async-buffer (jolt-unbox-long n) 'dropping))
(define (jolt-async-sliding-buffer n)  (make-async-buffer (jolt-unbox-long n) 'sliding))
(define (async-assert-failed what)
  (jolt-throw (jolt-host-throwable "java.lang.AssertionError" (string-append "Assert failed: " what))))
;; A buffer of the program's own, anything chan is given that is neither a number nor
;; one of these three, is used through impl.protocols/Buffer, under the channel's mutex.
(define (own-buffer-call method . args)
  (apply jolt-invoke (var-deref "clojure.core.async.impl.protocols" method) args))
;; the simple class name upstream's buffer of KIND has, #f for no buffer
(define (ac-buffer-type kind)
  (case kind
    ((fixed) "FixedBuffer") ((dropping) "DroppingBuffer")
    ((sliding) "SlidingBuffer") ((promise) "PromiseBuffer")
    (else #f)))
(define (jolt-async-unblocking-buffer? b)
  (if (async-buffer? b)
      (and (memq (async-buffer-kind b) '(dropping sliding promise)) #t)
      (jolt-truthy? (jolt-satisfies? (var-deref "clojure.core.async.impl.protocols" "UnblockingBuffer") b))))

;; --- alt-handler: the ONE waiter notion (alts!, plus R3 fiber waiters) --------
;; A pending channel operation is a handler with active?/claim/commit semantics
;; and a wakeup strategy. The `wake` field is #f for a thread-waiter (the
;; blocked <!!/>!! waiter: alt-deliver! signals wcv, exactly as before) or a
;; fiber record for a fiber-waiter (alt-deliver! resumes it — enqueues it on
;; its carrier's run queue). The channel core never inspects the wake: it
;; commits via claim+mailbox and lets the handler decide how to wake. This is
;; the R3 waiter protocol — one handler notion, two wakeup strategies, no fork
;; of the channel code into fiber and thread paths. The name stays alt-handler
;; because the alt-takers/alt-putters lists ARE the shared waiter lists: a
;; fiber's <! registers as an alt-taker, exactly as alts! does.
(define-record-type alt-handler
  (fields fmu (mutable active?) wmu wcv mailbox (mutable wake))
  (nongenerative alt-handler-v2))
(define (alt-handler-alloc . wake)
  ((record-constructor (record-type-descriptor alt-handler))
   (make-mutex) #t (make-mutex) (jolt-make-cv) (vector #f #f #f)
   (if (pair? wake) (car wake) #f)))

;; --- channels ---------------------------------------------------------------
;; items: an amortized-O(1) FIFO held as a mutable #(out in len) — `out` is the
;; front (pop from its head), `in` holds pushed entries reversed onto it, `len` is
;; the count (an append-to-a-list FIFO is O(n) per push and O(n) to measure).
;; Each entry is (value . box); box is #f for a buffered value or a 1-slot vector
;; for an unbuffered rendezvous put (set #t when taken, waking the putter).
;; cap 0 + kind 'unbuffered or 'fixed = rendezvous; cap>0 with kind
;; fixed/dropping/sliding. Under kind 'own items is not that vector but the program's
;; own buffer, which the queue steps ask, and cap is 1.
;; takew counts threads parked in a blocking take (so a non-blocking offer! to an
;; unbuffered channel can tell a taker is waiting). alt-takers/alt-putters are
;; pending alt-handler registrations (alts! ops parked on this channel). xrf is the
;; transducer reducing fn (or #f); exh the ex-handler (or #f). cvw counts every
;; thread waiting on cv, takers and putters alike (ac-cv-wait), so a take or put
;; that nobody waits on skips the broadcast (ac-broadcast!). That is not a nicety
;; on Android: bionic's pthread_cond_broadcast makes a futex syscall whether or
;; not anyone waits (glibc's and macOS's return first), 187ns against 6ns here,
;; and every take and put broadcast, so an immediate take cost 350ns there.
;; Every broadcast and every wait runs holding mu, so the count cannot miss a
;; waiter: one that has not counted itself yet re-checks its condition under mu
;; before it waits.
;;
;; The layout is image surface (a channel travels raw, its mu and cv swapped for
;; image-sync placeholders): async-chan-v3, without cvw, restores through
;; state-image.ss's legacy arm. The v3 uid is retired.
(define-record-type async-chan
  (fields mu cv (mutable items) cap kind (mutable closed?) (mutable xrf) (mutable takew)
          exh (mutable alt-takers) (mutable alt-putters) (mutable cvw))
  (nongenerative async-chan-v4))
;; Run BODY holding CH's mutex, then the callbacks its deliveries owe this
;; thread (async-dispatch.ss): a pending op's on-caller? callback runs on the
;; thread completing it, once no channel mutex is held. The owed list is taken
;; off the vreg BEFORE the mutex goes: while a counted lock is held no
;; preemption can switch fibers, so the list ends up on this fiber's stack and a
;; sibling fiber on the same carrier can never run it.
(define jolt-vreg-chan-deferred 12)
(define-syntax ac-take-owed!            ; with the mutex held: the owed list, or 0
  (syntax-rules ()
    ((_) (let ((d (virtual-register 12)))
           (unless (eqv? d 0) (set-virtual-register! 12 0))
           d))))
;; The common case owes nothing and allocates nothing: only an op that did owe
;; something wraps its result with the list (an ac-owed record, which no op
;; ever returns otherwise).
(define-record-type ac-owed (fields result list) (nongenerative ac-owed-v1) (sealed #t))
(define-syntax ac-locked
  (syntax-rules ()
    ((_ ch body ...)
     (let ((x (jolt-with-mutex (async-chan-mu ch)
                (let ((r (begin body ...)))
                  (if (eqv? 0 (virtual-register 12))
                      r
                      (make-ac-owed r (ac-take-owed!)))))))
       (if (ac-owed? x)
           (begin (ac-run-owed! (ac-owed-list x)) (ac-owed-result x))
           x)))))
(define (ac-cv-wait ch)
  (async-chan-cvw-set! ch (fx+ (async-chan-cvw ch) 1))
  (jolt-condition-wait (async-chan-cv ch) (async-chan-mu ch))
  (async-chan-cvw-set! ch (fx- (async-chan-cvw ch) 1)))
(define (ac-broadcast! ch)
  (when (fx>? (async-chan-cvw ch) 0) (jolt-cv-wake! (async-chan-cv ch))))

;; --- the blocking ops are interruptible, the parking ones are not ------------
;; <!!, >!! and alts!! block a thread on the JVM by deref'ing a promise, so
;; .interrupt throws InterruptedException out of them and clears the flag, and a
;; flag already set makes them throw as soon as they would wait. <!, >! and alts!
;; park a go block, which on the JVM holds no thread to interrupt. So INTR? below
;; is #t only for the three blocking vars; the parking ones, go bodies on the
;; thread backend, the dispatch fibers put!/take! callbacks run on, and every other piece of
;; channel plumbing pass #f and wait exactly as before (locks.ss: interrupting
;; runtime plumbing breaks the runtime, not the caller's code).
;;
;; THE FLAG IS READ ONLY WHEN THE OP WOULD WAIT, at entry and after every wake.
;; An op that can complete completes, and leaves a set flag set. That is the JVM's
;; rule for the entry (the op returns straight from take!/put! without touching
;; the promise), and applied after a wake it keeps every outcome linearizable:
;; either the op finished before the interrupt (value returned, flag still set)
;; or the interrupt came first (nothing consumed, flag cleared, throw). The JVM
;; deref can do neither: its handler stays registered after the throw, so a later
;; put hands a value to a taker that is gone, and a later taker takes the value of
;; a put that threw. jolt retracts instead (known-divergences.edn).
;;
;; (ac-intr-wait! mu cv wait reg) — with MU held and the op committed to waiting.
;; REG is what the previous round answered: #f before the first wait, else the
;; op's registration. Answers #f when the calling thread is interrupted (flag
;; consumed, registration dropped, nothing waited), else runs WAIT (which waits on
;; cv, releasing mu) and answers the registration to pass to the next round.
;;
;; The registration is locks.ss's jolt-cv-wait-interruptibly protocol: the waiter
;; lists (mu . cv) where its interrupt box's wake will find it and re-reads the
;; flag after, because the interrupter sets the flag BEFORE the wake reads the
;; entry and takes mu to wake — so it either found the entry and its broadcast
;; waits on the mu held here, or it did not and the re-read sees its flag. It is
;; made ONCE PER OP and kept across wakes, and the op drops it (ac-unreg!) on every
;; way out; the listing itself is the thread's standing cell below. Made per round, it put
;; two operations on the registry's one global mutex into every wake, and a put to
;; a channel with 1000 threads blocked in <!! wakes all 1000 (the condition is a
;; broadcast): 2000 contended acquisitions per put, which cost a 1000-taker fan-out
;; about 35%. Kept across rounds, a wake reads the flag and nothing else, since the
;; mu held from that read to the next wait closes the same window the re-read does.
;; Threads only: a fiber never reaches these waits (the fiber ops divert first,
;; fibers-async.ss).

;; Drop an op's registration, if it made one (REG from ac-intr-wait!, or #f/#t).
;; A plain write: a wake that still reads the old entry broadcasts on a condition
;; nobody it concerns is waiting on, which every waiter already survives.
(define-syntax ac-unreg!                ; a macro: it sits on every op's exit
  (syntax-rules () ((_ reg) (let ((r reg)) (when (vector? r) (vector-set! r 1 #f))))))
(define-syntax ac-done                  ; (ac-done reg value): leave the op
  (syntax-rules () ((_ reg e) (begin (ac-unreg! reg) e))))

(define (ac-intr-wait! mu cv wait reg)
  (let ((b (current-interrupt-box)))
    (cond
      ((jolt-interrupt-take! b) (ac-unreg! reg) #f)
      ((vector? reg) (wait) reg)
      (else
       (let* ((cell (ac-thread-wait-cell b)) (cmu (vector-ref cell 0)))
         ;; the entry is written and the flag re-read under the cell's mutex,
         ;; which the wake takes to read the entry after setting the flag: one of
         ;; the two sees the other's write
         (jolt-lock! cmu)
         (vector-set! cell 1 (cons mu cv))
         (let ((set? (jolt-interrupt-take! b)))
           (jolt-unlock! cmu)
           (if set?
               (begin (vector-set! cell 1 #f) #f)
               (begin (wait) cell))))))))

;; THE THREAD'S STANDING REGISTRATION. A thread waits on one channel at a time, so
;; instead of adding and removing a registry entry per op — a global mutex and two
;; hashtable operations, about 5% of a thread-to-thread <!!/>!! handoff — each
;; thread registers ONE wake against its box, the first time it blocks here, and
;; points a cell at the (mu . cv) of whatever it is waiting on now. The cell is
;; #(mutex entry), kept in a virtual register with the box it was made for, since a
;; thread can adopt another box (a future's worker, a Thread.). Slot 11, rt.ss's
;; map.
(define jolt-vreg-chan-wait 11)
(define (ac-thread-wait-cell b)
  (let ((v (virtual-register jolt-vreg-chan-wait)))
    (if (and (pair? v) (eq? (car v) b))
        (cdr v)
        (let ((cell (vector (make-mutex) #f)))
          (jolt-interrupt-wait-add! b
            (lambda ()
              (let ((cmu (vector-ref cell 0)))
                (jolt-lock! cmu)
                (let ((e (vector-ref cell 1)))
                  (jolt-unlock! cmu)
                  ;; outside the cell's mutex: the waiter takes it under mu
                  (when e (jolt-with-mutex (car e) (jolt-cv-wake! (cdr e))))))))
          (set-virtual-register! jolt-vreg-chan-wait (cons b cell))
          cell))))

;; One wait on the channel's condition: the next REG, or #f when interrupted
;; (INTR? only). A non-interruptible wait answers #t and never registers.
(define (ac-wait! ch intr? reg)
  (if intr?
      (ac-intr-wait! (async-chan-mu ch) (async-chan-cv ch) (lambda () (ac-cv-wait ch)) reg)
      (begin (ac-cv-wait ch) #t)))

(define (ac-qnew) (vector '() '() 0))
(define-syntax ac-own-buffer?
  (syntax-rules () ((_ ch) (not (vector? (async-chan-items ch))))))
(define (ac-qlen ch)
  (let ((q (async-chan-items ch))) (if (vector? q) (vector-ref q 2) (jolt-count q))))
(define (ac-qempty? ch) (eqv? 0 (ac-qlen ch)))
(define (ac-room? ch)                   ; for a value more, in a buffered channel
  (let ((q (async-chan-items ch)))
    (if (vector? q)
        (< (vector-ref q 2) (async-chan-cap ch))
        (not (jolt-truthy? (own-buffer-call "full?" q))))))
(define (ac-qpush! ch entry)
  (let ((q (async-chan-items ch)))
    (if (vector? q)
        (begin (vector-set! q 1 (cons entry (vector-ref q 1)))
               (vector-set! q 2 (fx+ 1 (vector-ref q 2))))
        (own-buffer-call "add!*" q (car entry)))))
(define (ac-qfront! q)                  ; ensure `out` is non-empty: out := reverse in
  (when (null? (vector-ref q 0))
    (vector-set! q 0 (reverse (vector-ref q 1)))
    (vector-set! q 1 '())))
(define (ac-qpop! ch)
  (let ((q (async-chan-items ch)))
    (if (vector? q)
        (begin
          (ac-qfront! q)
          (let ((out (vector-ref q 0)))
            (vector-set! q 0 (cdr out))
            (vector-set! q 2 (fx- (vector-ref q 2) 1))
            (car out)))
        (cons (own-buffer-call "remove!" q) #f))))
(define (ac-qremove! ch entry)          ; retract a pending entry, by identity
  (let ((q (async-chan-items ch)))
    (cond ((memq entry (vector-ref q 0)) (vector-set! q 0 (remq entry (vector-ref q 0))))
          (else (vector-set! q 1 (remq entry (vector-ref q 1)))))
    (vector-set! q 2 (fx- (vector-ref q 2) 1))))
(define (ac-qdrop-oldest! ch)
  (let ((q (async-chan-items ch)))
    (ac-qfront! q)
    (vector-set! q 0 (cdr (vector-ref q 0)))
    (vector-set! q 2 (fx- (vector-ref q 2) 1))))

;; enqueue honoring the buffer kind (used by the transducer step + buffered puts).
(define (ac-buf-give! ch v)
  (case (async-chan-kind ch)
    ((dropping) (when (ac-room? ch) (ac-qpush! ch (cons v #f))))
    ((sliding)  (if (eqv? (async-chan-cap ch) 0)
                    ;; upstream looks for an oldest value to drop, and reports this
                    (ac-callback! ac-slide-uncaught! (jolt-host-throwable "java.util.NoSuchElementException" jolt-nil) #t)
                    (begin
                      (when (= (ac-qlen ch) (async-chan-cap ch)) (ac-qdrop-oldest! ch))
                      (ac-qpush! ch (cons v #f)))))
    ((promise)  (when (ac-qempty? ch) (ac-qpush! ch (cons v #f))))  ; first value stays
    (else       (ac-qpush! ch (cons v #f))))      ; fixed: caller ensured room
  (ac-notify! ch))

;; --- alt handler claim/deliver -----------------------------------------------
;; alt-claim! returns #t exactly once per handler (first claim wins).
;; LOCK ORDER: channel mu → fmu → wmu → run-queue mu (a fiber wake's enqueue).
;; Never hold two channel mutexes at once. Never YIELD while holding a channel
;; mutex: a waiter registers under the channel mutex and releases it before it
;; suspends — a fiber that parks holding the mutex deadlocks its carrier and
;; every other fiber on it (the R3 invariant; the fiber-side registration in
;; fibers-async.ss releases before parking).
(define (alt-claim! h)
  (jolt-with-mutex (alt-handler-fmu h)
    (and (alt-handler-active? h)
         (begin (alt-handler-active?-set! h #f)
                (let ((w (alt-handler-wake h)))
                  (if (foreign-wake? w) (foreign-commit! w) #t))))))

;; --- a Handler from outside the runtime --------------------------------------
;; upstream core.async hands a port a Handler: a Lock with active?/commit, whose
;; commit answers the callback. A port that forwards one to a native channel
;; (an alts over your own port, or a port wrapping a channel) registers it here
;; as an alt-handler whose wake is a foreign-wake: claiming it locks the Handler,
;; asks active?, and commits, so a handler another port already won is dropped
;; like any dead registration. Delivery hands the committed callback to
;; dispatch as upstream's dispatch/run does (async-dispatch.ss ac-callback!). The Handler's calls are Clojure fns in
;; clojure.core.async.impl.protocols, looked up when first needed.
(define-record-type foreign-wake
  (fields fh (mutable cb))
  (nongenerative foreign-wake-v1))
(define (fh-call name . args)
  (apply jolt-invoke (var-deref "clojure.core.async.impl.protocols" name) args))
;; under the handler's fmu, the native flag already cleared: #t when the foreign
;; Handler was still active and is now committed, its callback kept
(define (foreign-commit! w)
  (let ((cb (fh-call "__claim-handler" (foreign-wake-fh w))))
    (and (not (jolt-nil? cb))
         (begin (foreign-wake-cb-set! w cb) #t))))
(define (alt-handler-foreign fh)
  (alt-handler-alloc (make-foreign-wake fh #f)))

;; (alt-claim-pair! putter taker) -> 'ok when BOTH were claimed together, else
;; which one was already dead ('putter / 'taker), with neither claimed. Pairing a
;; parked putter with a parked taker commits two handlers, and claiming them one
;; after the other cannot be undone when the second claim loses: the first is
;; then spent on an exchange that never happened. So both fmus are held for the
;; check and the claim. Each is a leaf taken for a field test, but a handler can
;; be a putter on one channel and a taker on another (one alts!!), so two pairings
;; could take the same two in opposite orders: the second is TRIED, and on failure
;; the first is let go and the pair retried, which cannot deadlock.
(define (alt-claim-pair! p t)
  (if (or (foreign-wake? (alt-handler-wake p)) (foreign-wake? (alt-handler-wake t)))
      (alt-claim-pair/foreign! p t)
      (alt-claim-pair/native! p t)))
;; One or both handlers foreign: both native flags are held as below, and the
;; foreign Handlers are locked, checked and committed together (upstream's
;; lock-id order, one lock when both share it) by __claim-handler-pair.
(define (alt-claim-pair/foreign! p t)
  (let ((pm (alt-handler-fmu p)) (tm (alt-handler-fmu t)))
    (let retry ()
      (jolt-lock! pm)
      (if (jolt-lock! tm #f)
          (let ((r (cond ((not (alt-handler-active? p)) 'putter)
                         ((not (alt-handler-active? t)) 'taker)
                         (else
                          (let* ((pw (alt-handler-wake p)) (tw (alt-handler-wake t))
                                 (res (fh-call "__claim-handler-pair"
                                               (if (foreign-wake? pw) (foreign-wake-fh pw) jolt-nil)
                                               (if (foreign-wake? tw) (foreign-wake-fh tw) jolt-nil))))
                            ;; res: [putter-cb taker-cb], or :putter / :taker for
                            ;; the side that was no longer active
                            (cond
                              ((pvec? res)
                               (when (foreign-wake? pw) (foreign-wake-cb-set! pw (pvec-nth-d res 0 jolt-nil)))
                               (when (foreign-wake? tw) (foreign-wake-cb-set! tw (pvec-nth-d res 1 jolt-nil)))
                               (alt-handler-active?-set! p #f)
                               (alt-handler-active?-set! t #f)
                               'ok)
                              ((eq? res (keyword #f "putter")) (alt-handler-active?-set! p #f) 'putter)
                              (else (alt-handler-active?-set! t #f) 'taker)))))))
            (jolt-unlock! tm)
            (jolt-unlock! pm)
            r)
          (begin (jolt-unlock! pm) (sleep (make-time 'time-duration 1000 0)) (retry))))))
(define (alt-claim-pair/native! p t)
  (let ((pm (alt-handler-fmu p)) (tm (alt-handler-fmu t)))
    (let retry ()
      (jolt-lock! pm)
      (if (jolt-lock! tm #f)
          (let ((r (cond ((not (alt-handler-active? p)) 'putter)
                         ((not (alt-handler-active? t)) 'taker)
                         (else (alt-handler-active?-set! p #f)
                               (alt-handler-active?-set! t #f)
                               'ok))))
            (jolt-unlock! tm)
            (jolt-unlock! pm)
            r)
          ;; let the holder of tm finish before trying again, so two pairings
          ;; taking the pair in opposite orders cannot keep failing in step
          (begin (jolt-unlock! pm) (sleep (make-time 'time-duration 1000 0)) (retry))))))

;; Hand V straight to the first live alt-taker on CH (mu held), claiming it FIRST:
;; #t when one received it, #f when none was live. Dead registrations met on the
;; way are dropped. Claim-then-commit is the rendezvous: a put that answered true
;; after only SEEING an active taker could lose that taker to its alts!!'s other
;; port, or to an interrupt, before claiming it, and leave the value buffered for
;; whoever took next.
(define (ac-hand-to-taker! ch v)
  (let loop ()
    (let ((ts (async-chan-alt-takers ch)))
      (and (pair? ts)
           (let ((h (car ts)))
             (async-chan-alt-takers-set! ch (cdr ts))
             (if (alt-claim! h)
                 (begin (alt-deliver! h v ch) #t)
                 (loop)))))))

;; A thread blocked in a take (takew) is not a handler and cannot be claimed, but
;; it can be COUNTED: it takes one queued rendezvous value when it wakes, and a
;; value queued on it is never abandoned (a woken take takes what is there before
;; it reads the interrupt flag). So an unbuffered channel has room for a put
;; without a waiting putter only while blocked takers outnumber the values already
;; queued for them. Testing takew > 0 instead let two offers in a row both answer
;; true to one blocked taker, the second value left for a later one.
(define (ac-thread-taker-free? ch)
  (> (async-chan-takew ch) (ac-qlen ch)))

;; alt-deliver! — call ONLY after alt-claim! returned #t. The mailbox write and
;; the wake decision happen under wmu so a fiber-waiter's park (which checks the
;; mailbox and sets its state under the SAME wmu, see jolt-fiber-waiter-wait!)
;; cannot race the delivery: a deliver that observes the fiber 'running means it
;; has not finished parking and will see the mailbox before it decides to park;
;; one that observes 'parked means the fiber is committed and must be enqueued.
;; The resume runs under wmu and takes the run-queue mutex — a leaf lock never
;; acquired by the fiber park path, so the order above has no cycle.
(define jolt-fiber-wake-fn #f)  ; set by fibers-async.ss (loads after this file)
;; R4: the fiber alts! await — (jolt-fiber-alt-await-fn h ibox) -> [val port],
;; parked; #f when IBOX (alts!!'s interrupt box, else #f) interrupted it.
;; Set by fibers-async.ss (loads after this file); #f until then, which is fine
;; because no alts! can run before the boot finishes loading.
(define jolt-fiber-alt-await-fn #f)
(define (alt-deliver! h val port)
  (jolt-with-mutex (alt-handler-wmu h)
    (let ((mb (alt-handler-mailbox h)))
      (vector-set! mb 1 val) (vector-set! mb 2 port) (vector-set! mb 0 #t))
    (let ((w (alt-handler-wake h)))
      (cond
        ((not w) (jolt-cv-wake! (alt-handler-wcv h)))
        ;; a pending put!/take!'s callback (async-dispatch.ss)
        ((cb-wake? w) (ac-deliver-cb! w val))
        ((foreign-wake? w)
         (let ((cb (foreign-wake-cb w)))
           (unless (jolt-nil? cb)
             (ac-callback! (lambda (v) (jolt-invoke1 cb v)) val (on-caller-fn? cb)))))
        (jolt-fiber-wake-fn (jolt-fiber-wake-fn w))
        (else (jolt-cv-wake! (alt-handler-wcv h)))))))

;; (ac-handler-await h intr?) -- a THREAD waiter's wait on handler H's mailbox,
;; with no channel mutex held. #t once a deliverer filled the mailbox; #f when
;; INTR? and the thread was interrupted first, H then claimed so no port can
;; commit to it. An interrupt that loses the claim to a deliverer is given back
;; to the flag and the delivered result is waited for: the op finished first.
(define (ac-handler-await h intr?)
  (let* ((wmu (alt-handler-wmu h)) (wcv (alt-handler-wcv h))
         (mb (alt-handler-mailbox h))
         (wait (lambda () (jolt-condition-wait wcv wmu)))
         (await-mailbox
          (lambda (intr?)
            (jolt-with-mutex wmu
              (let wait-loop ((reg #f))
                (cond ((vector-ref mb 0) (ac-done reg #t))
                      ((not intr?) (wait) (wait-loop #f))
                      ((ac-intr-wait! wmu wcv wait reg) => wait-loop)
                      (else #f)))))))
    (cond ((await-mailbox intr?) #t)
          ((alt-claim! h) #f)
          (else (set-box! (current-interrupt-box) #t)
                (await-mailbox #f)
                #t))))

;; Park a put of V on CH as an alt-putter with a thread waiter (mu held, the put
;; not completable now): the handler to pass to ac-handler-await. A pending put
;; is a registration on the channel, as on the JVM, so a take moves its value in
;; under the same mu that frees the room (ac-notify! step 2), and close! leaves
;; it queued: a take after the close still consumes it (jolt-5psco).
;; core.async's MAX-QUEUE-SIZE: a channel holds at most 1024 pending puts and
;; 1024 pending takes, and the next one is an AssertionError with the
;; reference's message, word for word. Every op that waits counts, as on the
;; JVM, where each is a handler on the channel's queue: put!/take! callbacks,
;; alts registrations, a port's Handler, fiber parks, and threads blocked in
;; <!! (takew) or in >!! on an unbuffered channel (a queued rendezvous entry).
;; Only live registrations count. A dead one (another op of its alts! won, or
;; a port's Handler was committed elsewhere) is pruned once the list reaches the
;; limit, so dead registrations nobody pairs with cannot pile up either: the JVM
;; prunes every 64 ops (MAX-DIRTY-SIZE) for the same reason. Called with the
;; channel mutex held.
(define ac-max-pending 1024)
;; a registration that can still complete: its native flag, and a port's Handler
;; still active? (foreign-commit! clears the flag only when it claims here)
(define (ac-reg-live? h)
  (and (alt-handler-active? h)
       (let ((w (alt-handler-wake h)))
         (or (not (foreign-wake? w))
             (jolt-truthy? (fh-call "active?" (foreign-wake-fh w)))))))
;; threads blocked in a take that no queued rendezvous value is already theirs
(define (ac-blocked-takes ch) (fxmax 0 (fx- (async-chan-takew ch) (ac-qlen ch))))
;; >!! on an unbuffered channel waits as a queued rendezvous entry
(define (ac-blocked-puts ch)
  (if (and (eq? (async-chan-kind ch) 'unbuffered) (not (async-chan-xrf ch)))
      (fxmax 0 (fx- (ac-qlen ch) (async-chan-takew ch)))
      0))
(define (ac-length-upto es n)
  (let loop ((es es) (k 0))
    (if (or (null? es) (fx>=? k n)) k (loop (cdr es) (fx+ k 1)))))
;; The puts (PUTS?) or takes pending on CH, dead registrations left out. mu held.
(define (ac-pending-count ch puts?)
  (if puts?
      (fx+ (ac-blocked-puts ch)
           (length (filter (lambda (hp) (ac-reg-live? (car hp))) (async-chan-alt-putters ch))))
      (fx+ (ac-blocked-takes ch)
           (length (filter ac-reg-live? (async-chan-alt-takers ch))))))
;; #t when one more pending put (PUTS?) or take would pass the limit
(define (ac-pending-full? ch puts?)
  (let ((room (fx- ac-max-pending (if puts? (ac-blocked-puts ch) (ac-blocked-takes ch))))
        (es (if puts? (async-chan-alt-putters ch) (async-chan-alt-takers ch))))
    (and (fx>=? (ac-length-upto es room) room)
         (let ((live (if puts?
                         (filter (lambda (hp) (ac-reg-live? (car hp))) es)
                         (filter ac-reg-live? es))))
           (if puts? (async-chan-alt-putters-set! ch live) (async-chan-alt-takers-set! ch live))
           (fx>=? (length live) room)))))
(define (ac-throw-pending! puts?)
  (jolt-throw (jolt-host-throwable "java.lang.AssertionError"
    (if puts?
        "Assert failed: No more than 1024 pending puts are allowed on a single channel. Consider using a windowed buffer.\n(< (.size puts) impl/MAX-QUEUE-SIZE)"
        "Assert failed: No more than 1024 pending takes are allowed on a single channel.\n(< (.size takes) impl/MAX-QUEUE-SIZE)"))))
;; under jolt-with-mutex, so the throw releases the channel mutex
(define (ac-check-pending! ch puts?)
  (when (ac-pending-full? ch puts?) (ac-throw-pending! puts?)))
;; A path holding the channel mutex by hand (jolt-chan-lock!) lets it go first.
(define (ac-check-pending/unlock! ch puts?)
  (when (ac-pending-full? ch puts?) (jolt-chan-unlock! ch) (ac-throw-pending! puts?)))
;; Register taker H / putter H of V (mu held) and pair what can pair now.
(define (ac-add-taker! ch h)
  (async-chan-alt-takers-set! ch (append (async-chan-alt-takers ch) (list h)))
  (ac-notify! ch))
(define (ac-add-putter! ch h v)
  (async-chan-alt-putters-set! ch (append (async-chan-alt-putters ch) (list (cons h v))))
  (ac-notify! ch))
(define (ac-park-putter! ch v . wake)
  (ac-check-pending! ch #t)
  (let ((h (apply alt-handler-alloc wake)))
    (ac-add-putter! ch h v)
    h))
;; The take side of the same (mu held). WAKE, if given, is a cb-wake: the
;; callback a pending take!/put! runs when completed (async-dispatch.ss).
(define (ac-park-taker! ch . wake)
  (ac-check-pending! ch #f)
  (let ((h (apply alt-handler-alloc wake)))
    (ac-add-taker! ch h)
    h))
;; Take handler H's registration off CH (a putter when PUT?): a claimed op's on
;; the ports it did not win, or an interrupted one's.
(define (ac-drop! ch h put?)
  (ac-locked ch
    (if put?
        (async-chan-alt-putters-set! ch
          (remp (lambda (hp) (eq? (car hp) h)) (async-chan-alt-putters ch)))
        (async-chan-alt-takers-set! ch (remq h (async-chan-alt-takers ch))))))

;; ac-notify! — drain pending alt registrations after any channel state mutation.
;; Called with the channel mutex held. Loops steps 1→2→3 until a full pass makes
;; no progress.
(define (ac-notify! ch)
  (let loop ()
    (let ((progress #f))
      ;; Step 1: drain queue → alt-takers
      (let drain-takers ()
        (when (and (pair? (async-chan-alt-takers ch)) (not (ac-qempty? ch)))
          (let ((h (car (async-chan-alt-takers ch))))
            (async-chan-alt-takers-set! ch (cdr (async-chan-alt-takers ch)))
            (if (alt-claim! h)
                (begin (alt-deliver! h (ac-take-head! ch) ch) (set! progress #t))
                (set! progress #t)) ; dead registration — dropped
            (drain-takers))))
      ;; Step 2: drain alt-putters → capacity
      (let drain-putters ()
        (when (pair? (async-chan-alt-putters ch))
          (let* ((hp (car (async-chan-alt-putters ch)))
                 (h (car hp)) (v (cdr hp)))
            (cond
              ;; can accept right now?
              ((case (async-chan-kind ch)
                 ((dropping sliding) #t)
                 ((promise) (ac-qempty? ch))
                 (else
                  (if (> (async-chan-cap ch) 0) (ac-room? ch) (ac-thread-taker-free? ch))))
               (async-chan-alt-putters-set! ch (cdr (async-chan-alt-putters ch)))
               (if (alt-claim! h)
                   (begin
                     ;; Same acceptance logic as ac-try-give!'s body
                     (cond
                       ((async-chan-xrf ch)
                        (let ((r (ac-xrf-step! ch v #t)))
                          (when (jolt-reduced? r) (ac-close! ch))))
                       (else
                        (case (async-chan-kind ch)
                          ((dropping sliding)
                           (ac-buf-give! ch v))
                          ((promise)
                           (ac-qpush! ch (cons v #f))
                           (ac-broadcast! ch))
                          (else
                           (if (> (async-chan-cap ch) 0)
                               (begin (ac-qpush! ch (cons v #f))
                                      (ac-broadcast! ch))
                               (let ((box (vector #f)))
                                 (ac-qpush! ch (cons v box))
                                 (ac-broadcast! ch)))))))
                     (alt-deliver! h #t ch)
                     (set! progress #t))
                   (set! progress #t)) ; dead registration
               (drain-putters))
              (else #f)))))
      ;; Step 3: pair a parked alt-putter with a parked alt-taker directly, on an
      ;; unbuffered channel. Both handlers are claimed together (alt-claim-pair!)
      ;; and the value goes straight into the taker's mailbox, so the putter hears
      ;; true only when a live taker received it. A handler never pairs with
      ;; itself: an alts!! that both takes from and puts to the same channel is
      ;; two ops that cannot be each other's partner.
      ;; The first putter with a partner pairs, not only the head: a head putter
      ;; whose one taker is itself must not keep a later putter from that taker.
      (when (and (eqv? (async-chan-cap ch) 0) (not (async-chan-xrf ch)))
        (let pair-loop ()
          (when (pair? (async-chan-alt-takers ch))
            (let scan ((ps (async-chan-alt-putters ch)))
              (when (pair? ps)
                (let* ((hp (car ps)) (h (car hp)) (v (cdr hp))
                       (t (find (lambda (x) (not (or (eq? x h) (same-foreign-op? x h))))
                                (async-chan-alt-takers ch))))
                  (if (not t)
                      (scan (cdr ps))
                      (begin
                        (case (alt-claim-pair! h t)
                          ((ok)
                           (async-chan-alt-putters-set! ch (remq hp (async-chan-alt-putters ch)))
                           (async-chan-alt-takers-set! ch (remq t (async-chan-alt-takers ch)))
                           (alt-deliver! t v ch)
                           (alt-deliver! h #t ch))
                          ((putter)
                           (async-chan-alt-putters-set! ch (remq hp (async-chan-alt-putters ch))))
                          (else
                           (async-chan-alt-takers-set! ch (remq t (async-chan-alt-takers ch)))))
                        (set! progress #t)
                        (pair-loop)))))))))
      (when (ac-complete-if-due! ch) (set! progress #t))
      (when progress (loop))))
  (ac-broadcast! ch))

;; A transducer is a jolt fn (xform); (xform add-rf) yields the channel's reducing
;; fn. add-rf: 0-arg init, 1-arg completion, 2-arg step (enqueue the output). A
;; `reduced` step result closes the channel.
;; Whether a put waits for room when the buffer is full: a fixed buffer's does, and so
;; does one of the program's own. A dropping, sliding or promise buffer never fills from
;; a put's point of view, with or without a transducer; treating one with a transducer as
;; fixed made (chan (sliding-buffer 1) xf) keep its OLDEST value, with each
;; later put queued behind it, where the JVM slides. Named positively so a new
;; buffer kind is unbounded until it says otherwise.
(define (ac-bounded? ch)
  (and (> (async-chan-cap ch) 0)
       (memq (async-chan-kind ch) '(fixed own))
       #t))

(define (ac-make-add-rf ch)
  (lambda args
    (cond ((null? args) ch)                                   ; init
          ((null? (cdr args)) (car args))                     ; completion
          (else (ac-buf-give! ch (cadr args)) (car args)))))  ; step

;; Run one value through the channel's transducer, or its completion. Both run
;; under the channel's mutex. A throw goes to the channel's ex-handler, whose
;; non-nil answer is added to the buffer; a channel without one has core.async's
;; default, which hands the exception to the thread's uncaught-exception handler
;; and adds nothing. Either way the put is done. The answer is what the step
;; answered, for the caller to test for `reduced`.
;;
;; An ex-handler that throws raises out of the put it was running for, unless
;; that put belongs to someone else (OTHERS?): a pending put runs on the thread
;; whose take made room for it, which must get its own value, not that exception.
(define (ac-xrf-step! ch v others?)
  (guard (e (#t (ac-xrf-failed! ch e others?)))
    (jolt-invoke (async-chan-xrf ch) ch v)))
(define (ac-xrf-complete! ch xrf)
  (guard (e (#t (ac-xrf-failed! ch e #t)))
    (jolt-invoke xrf ch)))
(define (ac-xrf-failed! ch e others?)
  (let ((exh (async-chan-exh ch)))
    (cond
      ((not exh) (ac-owe-uncaught! e))
      (others? (guard (e (#t (ac-owe-uncaught! e))) (ac-ex-handle! ch exh e)))
      (else (ac-ex-handle! ch exh e)))
    #f))
;; the handler is jolt code and takes the throwable, unwrapped as a catch
;; clause unwraps it
(define (ac-ex-handle! ch exh e)
  (let ((else (jolt-invoke exh (jolt-unwrap-throw e))))
    (unless (jolt-nil? else) (ac-buf-give! ch else))))
;; The uncaught-exception handler is user code that may use this channel or wait
;; on another, so it runs as an on-caller callback does, on this thread once the
;; channel's mutex is let go (async-dispatch.ss).
(define (ac-owe-uncaught! e) (ac-callback! ac-xrf-uncaught! e #t))
(define (ac-xrf-uncaught! e) (async-report-uncaught! "a channel's transducer" e))
(define (ac-slide-uncaught! e) (async-report-uncaught! "a sliding buffer of size 0" e))

(define (ac-make cap kind xrf) (make-async-chan (make-mutex) (jolt-make-cv) (ac-qnew) cap kind #f xrf 0 #f '() '() 0))
(define (ac-make/exh cap kind exh buf)
  (make-async-chan (if (async-buffer? buf) (async-buffer-mu buf) (make-mutex))
                   (jolt-make-cv)
                   (cond ((async-buffer? buf) (async-buffer-items buf)) ((eq? kind 'own) buf) (else (ac-qnew)))
                   cap kind #f #f 0 exh '() '() 0))

;; (chan) | (chan n) | (chan buf) | (chan n|buf xform) | (chan n|buf xform exh)
(define jolt-async-chan
  (case-lambda
    (() (ac-open jolt-nil jolt-nil jolt-nil))
    ((buf) (ac-open buf jolt-nil jolt-nil))
    ((buf xform) (ac-open buf xform jolt-nil))
    ((buf xform exh) (ac-open buf xform exh))))
(define (ac-open buf-or-n xform exh)
  (when (and (jolt-truthy? xform) (not (jolt-truthy? buf-or-n)))
    (async-assert-failed "buffer must be supplied when transducer is\nbuf-or-n"))
  (let* ((exh (and (jolt-truthy? exh) exh))
         (ch (if (and (fixnum? buf-or-n) (fx>? buf-or-n 0))
                 (ac-make/exh buf-or-n 'fixed exh #f)
                 (let ((buf (if (jolt-truthy? (jolt-number? buf-or-n)) (jolt-async-buffer buf-or-n) buf-or-n)))
                   (cond ((async-buffer? buf) (ac-make/exh (async-buffer-n buf) (async-buffer-kind buf) exh buf))
                         ((jolt-truthy? buf) (ac-make/exh 1 'own exh buf))
                         (else (ac-make/exh 0 'unbuffered exh #f)))))))
    (when (jolt-truthy? xform)
      (async-chan-xrf-set! ch (jolt-invoke xform (ac-make-add-rf ch))))
    ch))

;; close! (idempotent): mark closed, flush a stateful transducer's completion,
;; notify pending alt handlers, and wake everyone. ac-close! assumes the lock is
;; held; the public form takes it.
;;
;; A put pending at the close is NOT failed: as on the JVM, close! resolves only
;; takers, and every pending put (an alt-putter: alts!, a fiber or go >!, a
;; blocked >!! or put! on a full buffer; or a rendezvous entry already queued)
;; stays until a take consumes it (jolt-5psco). Takes drain them before they
;; answer nil, and a transducer's completion waits until the last has gone in
;; (ac-complete-if-due!).
(define (ac-close! ch)
  (unless (async-chan-closed? ch)
    (async-chan-closed?-set! ch #t)
    (ac-notify! ch)
    ;; claim+deliver nil to every remaining alt-taker: a taker still waiting
    ;; after notify found nothing to take
    (for-each (lambda (h) (when (alt-claim! h) (alt-deliver! h jolt-nil ch)))
              (async-chan-alt-takers ch))
    (async-chan-alt-takers-set! ch '())
    (ac-broadcast! ch)
    (when (ac-own-buffer? ch) (own-buffer-call "close-buf!" (async-chan-items ch))))
  jolt-nil)

;; A closed transducer channel runs its completion once no put is pending: then
;; nothing more can go through the transducer. The field is cleared FIRST, so the
;; values the completion adds (whose ac-buf-give! notifies again) cannot run it
;; twice; a closed channel accepts no new put, so nothing reads it after. mu held.
(define (ac-complete-if-due! ch)
  (let ((xrf (async-chan-xrf ch)))
    (and xrf (async-chan-closed? ch) (null? (async-chan-alt-putters ch))
         (begin
           (async-chan-xrf-set! ch #f)
           (ac-xrf-complete! ch xrf)
           #t))))
(define (jolt-async-close! ch) (ac-locked ch (ac-close! ch)))

;; >! / >!! — put, blocking. false if closed; nil may not be put. With a
;; transducer the value is run through it (one put -> zero or more channel values);
;; a `reduced` result closes the channel.
;; A port that is not a native channel (a WritePort of your own) goes through
;; its put! with a promise, as upstream's >!! does (the overlay's __custom-put!!).
(define (jolt-async-give ch v)
  (if (async-chan? ch) (ac-give ch v #f) (async-custom-put!! ch v)))
(define (jolt-async-give!! ch v)
  (if (async-chan? ch) (ac-give ch v #t) (async-custom-put!! ch v)))
(define (async-custom-put!! port v)
  (jolt-invoke (var-deref "clojure.core.async" "__custom-put!!") port v))
(define (async-custom-take!! port)
  (jolt-invoke (var-deref "clojure.core.async" "__custom-take!!") port))
(define (ac-give ch v intr?)
  (async-check-put! v)
  (let ((r (ac-give/locked ch v intr?)))
    (if (alt-handler? r)
        ;; parked behind a full buffer (ac-park-putter!)
        (if (ac-handler-await r intr?)
            (vector-ref (alt-handler-mailbox r) 1)
            (begin (ac-drop! ch r #t) (jolt-interrupted-throw! ">!!")))
        r)))
(define (ac-give/locked ch v intr?)
  (ac-locked ch
    (cond
      ((async-chan-closed? ch) #f)
      ((async-chan-xrf ch)
       (if (ac-bounded? ch)
           ;; Fixed buffered with xform: room now applies the xform, else the put
           ;; parks and notify applies it once a take makes room. The xform step
           ;; may overfill transiently (e.g. mapcat); the NEXT put waits again.
           (if (ac-room? ch)
               (let ((r (ac-xrf-step! ch v #f)))
                 (when (jolt-reduced? r) (ac-close! ch))
                 #t)
               (ac-park-putter! ch v))
           ;; Unbuffered with xform: apply immediately (output goes to rendezvous
           ;; queue). A dropping or sliding buffer too: ac-buf-give! drops or
           ;; slides what the xform yields, so a put never waits.
           (let ((r (ac-xrf-step! ch v #f)))
             (when (jolt-reduced? r) (ac-close! ch))
             #t)))
      (else
       (case (async-chan-kind ch)
         ((dropping sliding) (ac-buf-give! ch v) #t)
          ;; a promise channel takes ONE value, delivered to every taker; further
          ;; puts are dropped. Never blocks.
          ((promise) (when (ac-qempty? ch)
                       (ac-qpush! ch (cons v #f)))
                     (ac-notify! ch)
                     #t)
          (else
           (if (> (async-chan-cap ch) 0)
               (if (ac-room? ch)        ; buffered fixed: room, or park
                   (begin (ac-qpush! ch (cons v #f)) (ac-notify! ch) #t)
                   (ac-park-putter! ch v))
               (let* ((box (vector #f)) (entry (cons v box))  ; unbuffered: rendezvous
                      ;; a blocked thread taker is counted before the push: it
                      ;; takes this value when it wakes and never abandons it, so
                      ;; the put is done now, as on the JVM, and an interrupt
                      ;; flag already set stays set rather than withdrawing it
                      (taken? (ac-thread-taker-free? ch)))
                 (unless taken? (ac-check-pending! ch #t))
                 (ac-qpush! ch entry)
                 (ac-notify! ch)
                 (let loop ((reg #f))
                   (cond ((or taken? (vector-ref box 0)) (ac-done reg #t))
                         ((ac-wait! ch intr? reg) => loop)
                         ;; Interrupted before any taker reached it: the entry is
                         ;; still queued (only a take removes it, and a take sets
                         ;; box), so retract it — a put that threw must not hand
                         ;; its value to the next taker.
                         (else (ac-qremove! ch entry)
                               (jolt-interrupted-throw! ">!!"))))))))))))

;; The value one taker gets from the non-empty queue. Every take goes through
;; here, whoever it is for: a promise channel keeps its one value for all of its
;; takers, any other channel gives its head away and wakes the putter waiting on it.
(define (ac-take-head! ch)
  (if (eq? (async-chan-kind ch) 'promise)
      (let ((q (async-chan-items ch)))
        (ac-qfront! q)
        (car (car (vector-ref q 0))))
      (let* ((entry (ac-qpop! ch)) (v (car entry)) (box (cdr entry)))
        (when box (vector-set! box 0 #t))
        (ac-notify! ch)
        v)))

;; <! / <!! — take, blocking. Drains buffered values, then nil once closed + empty.
;; When the queue is empty, drains pending alt-putters before parking.
(define (jolt-async-take ch)
  (if (async-chan? ch) (ac-take ch #f) (async-custom-take!! ch)))
(define (jolt-async-take!! ch)
  (if (async-chan? ch) (ac-take ch #t) (async-custom-take!! ch)))
(define (ac-take ch intr?)
  (ac-locked ch
    (let loop ((reg #f))
      (cond ((not (ac-qempty? ch)) (ac-done reg (ac-take-head! ch)))
            ;; drain an alt-putter if one is parked (no xform chans — those
            ;; complete immediately into the buffer via ac-buf-give!), before
            ;; the closed answer: a put pending at close! is still taken
            ((and (pair? (async-chan-alt-putters ch))
                  (not (async-chan-xrf ch)))
             (let* ((hp (car (async-chan-alt-putters ch)))
                    (h (car hp)) (v (cdr hp)))
               (async-chan-alt-putters-set! ch (cdr (async-chan-alt-putters ch)))
               (if (alt-claim! h)
                   (begin
                     (alt-deliver! h #t ch)
                     ;; commit value (unbuffered rendezvous)
                     (let ((box (vector #f)))
                       (ac-qpush! ch (cons v box))
                       (ac-broadcast! ch))
                     (ac-done reg (ac-take-head! ch)))
                   (loop reg))))  ; dead registration, retry
            ((async-chan-closed? ch) (ac-done reg jolt-nil))
            ;; An interrupted take leaves nothing behind: it holds no value (it
            ;; only ever takes one under mu and returns it) and ac-take-wait gives
            ;; its takew count back, so an offer! after the throw no longer
            ;; mistakes it for a waiting taker.
            ((ac-take-wait ch intr? reg) => loop)
            (else (jolt-interrupted-throw! "<!!"))))))

;; park in a take, tracking the waiter count so a concurrent offer! to an
;; unbuffered channel can see that a taker is ready. Answers as ac-wait! does.
;; The first wait is where the take becomes pending, and counts toward the limit.
(define (ac-take-wait ch intr? reg)
  (unless reg (ac-check-pending! ch #f))
  (async-chan-takew-set! ch (fx+ 1 (async-chan-takew ch)))
  (let ((next (ac-wait! ch intr? reg)))
    (async-chan-takew-set! ch (fx- (async-chan-takew ch) 1))
    next))

;; non-blocking take for alts!/poll!: a value, jolt-nil (closed+empty), or ac-poll-empty.
;; Drains pending alt-putters when the queue is empty (same drain path as jolt-async-take).
;; ac-poll!/locked: mutex must already be held.
(define ac-poll-empty (list 'empty))
(define (ac-poll!/locked ch)
  (cond ((not (ac-qempty? ch)) (ac-take-head! ch))
        ;; a parked putter before the closed answer, as ac-take
        ((and (pair? (async-chan-alt-putters ch)) (not (async-chan-xrf ch)))
         (let* ((hp (car (async-chan-alt-putters ch)))
                (h (car hp)) (v (cdr hp)))
           (async-chan-alt-putters-set! ch (cdr (async-chan-alt-putters ch)))
           (if (alt-claim! h)
               (begin
                 (alt-deliver! h #t ch)
                 (let ((box (vector #f)))
                   (ac-qpush! ch (cons v box))
                   (ac-broadcast! ch))
                 (ac-take-head! ch))
               (ac-poll!/locked ch))))   ; dead registration, retry
        ((async-chan-closed? ch) jolt-nil)
        (else ac-poll-empty)))
(define (ac-poll! ch)
  (ac-locked ch (ac-poll!/locked ch)))

;; non-blocking give: 'ok (accepted), 'full (would block), or 'closed.
;; ac-try-give!/locked: mutex must already be held.
(define (ac-try-give!/locked ch v)
  (async-check-put! v)
  (cond
    ((async-chan-closed? ch) 'closed)
    ((async-chan-xrf ch) (if (and (ac-bounded? ch) (not (ac-room? ch)))
                       'full
                       (let ((r (ac-xrf-step! ch v #f)))
                         (when (jolt-reduced? r) (ac-close! ch)) 'ok)))
    (else
     (case (async-chan-kind ch)
       ((dropping sliding) (ac-buf-give! ch v) 'ok)
       ((promise) (when (ac-qempty? ch) (ac-qpush! ch (cons v #f))) (ac-notify! ch) 'ok)
       (else
        (cond
          ((> (async-chan-cap ch) 0)
           (if (ac-room? ch)
               (begin (ac-qpush! ch (cons v #f)) (ac-notify! ch) 'ok)
               'full))
          ;; a waiting taker makes the rendezvous possible: a fiber or alts!!
          ;; parked as an alt-taker (R3 — the fiber's <! registers an
          ;; alt-handler, invisible to takew), claimed before the value is handed
          ;; over, or a thread blocked in a take that no queued value is already
          ;; spoken for by. Without the alt-taker clause, offer!/put! to an
          ;; unbuffered channel would report 'full while a fiber waited, and put!
          ;; would fork a thread instead of completing on the caller.
          ((ac-hand-to-taker! ch v) 'ok)
          ((ac-thread-taker-free? ch)
           (let ((box (vector #f)))
             (ac-qpush! ch (cons v box))
             (ac-notify! ch)
             'ok))
          (else 'full)))))))
(define (ac-try-give! ch v)
  (async-check-put! v)
  (ac-locked ch (ac-try-give!/locked ch v)))

;; offer! / poll! — never block. offer! returns #t/#f(closed) on completion, nil if
;; it would block; poll! returns a value, nil (closed+empty), or the ::none sentinel.
(define cca-none (keyword "clojure.core.async" "none"))
(define (jolt-async-offer! ch v)
  (case (ac-try-give! ch v) ((ok) #t) ((closed) #f) (else jolt-nil)))
(define (jolt-async-poll! ch)
  (let ((r (ac-poll! ch))) (if (eq? r ac-poll-empty) cca-none r)))

;; --- the shared timer -------------------------------------------------------
;; ONE timer thread serves every deadline in the runtime — no per-call OS thread.
;; Pending entries are kept as a sorted list of (deadline-ms . thunk) by ascending
;; deadline. The timer runs every thunk whose deadline has passed, then waits for
;; the nearest remaining one; an insert that becomes the HEAD signals timeout-cv,
;; because that is exactly when the deadline it is waiting for changed.
;;
;; A THUNK AND NOT A CHANNEL. (timeout ms) is one caller and closes a channel;
;; the other is a fiber in a timed wait on a condition variable, which needs
;; waking at the deadline (jolt-cv-wait, host/chez/locks.ss). Nothing about a
;; deadline is specific to channels, and a second timer thread for the second
;; kind of deadline would be a second thing to get wrong — this one already had
;; two bugs of its own (jolt-pe84).
;;
;; THE THUNKS RUN OUTSIDE timeout-mu. They used to run under it, which was
;; survivable while the only thunk was a channel close, and is not survivable in
;; general: a thunk that takes a lock while the timer holds timeout-mu puts
;; timeout-mu above that lock in the order, and any code that registers a deadline
;; while holding it closes a cycle. Collecting the due entries under the lock and
;; running them after it is released means the timer holds nothing while calling
;; out, so registering a deadline from inside any critical section stays safe.
;;
;; THE WAIT IS A TIMED condition-wait HELD UNDER timeout-mu, AND THE THREAD IS
;; FORKED ONCE. Both were otherwise, and each was a bug (jolt-pe84):
;;
;;   * The timer used to release timeout-mu and `sleep` to the nearest deadline,
;;     so it was not on timeout-cv when a nearer deadline arrived. The signal
;;     went nowhere and the new timeout did not fire until the deadline the timer
;;     was already sleeping to: a (timeout 100) created while a (timeout 3000)
;;     was pending took 3000ms to close. condition-wait releases the mutex
;;     atomically with committing to the wait, so an insert can no longer slip
;;     between the deadline read and the wait on it.
;;   * timeout-running? used to be cleared before the idle wait, but a timer that
;;     finds the list empty waits rather than exiting — so the next insert both
;;     signalled the live thread AND forked another one, and every timer ever
;;     forked stays alive forever. 100 sequential (timeout 1) calls left 100
;;     timer threads. The flag now means "the one timer thread exists", which
;;     once true never stops being true.
(define timeout-mu (make-mutex))
(define timeout-cv (make-condition))
;; Pending timeouts as a binary min-heap on deadline — (deadline . thunk)
;; entries in timeout-heap[0..n), guarded by timeout-mu like the sorted list it
;; replaces. The list insert walked O(k) per (timeout ms) with k pending —
;; O(k^2) to arm a burst — and the consumer only ever takes the MIN, which is
;; the heap's O(log k) case. Entries with EQUAL deadlines pop in arbitrary
;; order; they were already batched into one collect, so nothing promised an
;; order between them.
;;
;; CANCELLING IS LAZY. A wait that ends before its deadline — a timed socket read
;; that got its data, a timed deref that got its value — cancels its entry
;; (jolt-timer-cancel!), which drops the thunk on the spot: the entry's cdr
;; becomes #f, so the heap no longer keeps the waiter, or anything the thunk
;; closes over, reachable. Before this, a fiber that parked with a 5-minute
;; SO_TIMEOUT stayed pinned by the heap for 5 minutes after its read returned.
;; The dead entry itself stays in place and is dropped when it reaches the top;
;; once dead entries outnumber live ones the heap is rebuilt from the live ones,
;; so it never holds more than twice what is pending. An eager remove would need
;; every entry to carry its slot, and keeping that slot current costs every sift
;; a write — measured at 1.25x on arming, which pays for cancels that most
;; deadlines never see. This way arming is unchanged and a cancel is O(1).
(define timeout-heap (make-vector 64 #f))
(define timeout-heap-n 0)
(define timeout-heap-dead 0)       ; cancelled entries still in the heap
(define timeout-running? #f)       ; the one timer thread has been forked

(define (theap-less? a b) (< (car a) (car b)))
(define (theap-min) (and (fx>? timeout-heap-n 0) (vector-ref timeout-heap 0)))
(define (theap-insert! entry)
  (when (fx=? timeout-heap-n (vector-length timeout-heap))
    (let ((w (make-vector (fx* 2 timeout-heap-n) #f)))
      (do ((i 0 (fx+ i 1))) ((fx=? i timeout-heap-n)) (vector-set! w i (vector-ref timeout-heap i)))
      (set! timeout-heap w)))
  (let sift ((i timeout-heap-n))
    (if (fx=? i 0)
        (vector-set! timeout-heap 0 entry)
        (let* ((p (fxquotient (fx- i 1) 2)) (pv (vector-ref timeout-heap p)))
          (if (theap-less? entry pv)
              (begin (vector-set! timeout-heap i pv) (sift p))
              (vector-set! timeout-heap i entry)))))
  (set! timeout-heap-n (fx+ timeout-heap-n 1)))
;; Put ITEM at slot i of a heap of n entries and sift it down into place.
(define (theap-sift-down! i item n)
  (let sift ((i i))
    (let* ((l (fx+ (fx* 2 i) 1))
           (r (fx+ l 1))
           (m (if (and (fx<? l n) (theap-less? (vector-ref timeout-heap l) item)) l i))
           (m (if (and (fx<? r n)
                       (theap-less? (vector-ref timeout-heap r)
                                    (if (fx=? m i) item (vector-ref timeout-heap m))))
                  r m)))
      (if (fx=? m i)
          (vector-set! timeout-heap i item)
          (begin (vector-set! timeout-heap i (vector-ref timeout-heap m)) (sift m))))))
(define (theap-pop-min!)
  (let ((top (vector-ref timeout-heap 0))
        (n (fx- timeout-heap-n 1)))
    (set! timeout-heap-n n)
    (let ((item (vector-ref timeout-heap n)))
      (vector-set! timeout-heap n #f)
      (when (fx>? n 0) (theap-sift-down! 0 item n)))
    top))
;; Drop the dead entries and restore the order bottom-up, O(n).
(define (theap-compact!)
  (let ((n timeout-heap-n))
    (let copy ((i 0) (j 0))
      (if (fx<? i n)
          (let ((e (vector-ref timeout-heap i)))
            (vector-set! timeout-heap i #f)
            (if (cdr e)
                (begin (vector-set! timeout-heap j e) (copy (fx+ i 1) (fx+ j 1)))
                (copy (fx+ i 1) j)))
          (begin
            (set! timeout-heap-n j)
            (set! timeout-heap-dead 0)
            (do ((k (fx- (fxquotient j 2) 1) (fx- k 1))) ((fx<? k 0))
              (theap-sift-down! k (vector-ref timeout-heap k) j)))))))

;; -> #t iff the new entry became the earliest deadline, i.e. the caller must
;; signal the timer to re-read its wake time (same contract as the old list:
;; empty, or strictly earlier than the previous minimum). A dead minimum only
;; makes that answer #f where it could have been #t — the timer then wakes at
;; the dead deadline, which is no later than it was already going to.
(define (timeout-insert! entry)
  (let ((prev-min (theap-min)))
    (theap-insert! entry)
    (or (not prev-min) (< (car entry) (car prev-min)))))

;; Everything due, removed from the list, newest deadline last. Called with
;; timeout-mu held; answers '() after waiting when nothing is due yet, so the
;; caller's loop is "collect, release, run, repeat".
(define (timeout-collect-due!)
  (let due ((acc '()))
    (cond
      ;; a cancelled entry that reached the top is dropped whatever its deadline
      ((let ((m (theap-min))) (and m (not (cdr m))))
       (theap-pop-min!)
       (set! timeout-heap-dead (fx- timeout-heap-dead 1))
       (due acc))
      ((let ((m (theap-min))) (and m (mono-due? (car m))))
       ;; the cdr is cleared as the entry leaves, so a cancel from here on
       ;; answers #f: the thunk is already on its way to run
       (let* ((e (theap-pop-min!)) (thunk (cdr e)))
         (set-cdr! e #f)
         (due (cons thunk acc))))
      ((pair? acc) (reverse acc))
      (else
       (let ((m (theap-min)))
         (if (not m)
             (jolt-condition-wait timeout-cv timeout-mu)
             (unless (mono-due? (car m))
               (jolt-condition-wait timeout-cv timeout-mu (mono-duration-until (car m))))))
       ;; Either deadline or signal, the answer is the same: come back and re-read
       ;; the min. A spurious wake costs one empty trip.
       '()))))

;; A hold (fork-runtime-thread): a deadline taken off the list and not fired is a timeout
;; channel that never closes. What a thunk calls of the program's it calls through
;; jolt-call-program.
(define (timeout-thread)
  (let loop ()
    (let ((due (jolt-with-mutex timeout-mu (timeout-collect-due!))))
      (for-each (lambda (fire)
                  ;; One thunk must not be able to stop the timer for everything
                  ;; else. A channel close cannot raise; a wake takes a lock it does
                  ;; not own the discipline of, so this is the seam where a bug in
                  ;; somebody else's deadline stays theirs.
                  (guard (e (#t #f)) (fire)))
                due)
      (loop))))

;; (jolt-timer-at! deadline-ms thunk) — run thunk on the timer thread once the
;; deadline has passed, in mono-millis (host-static-methods.ss). The one deadline facility in the runtime.
;; Answers the entry, which is the handle jolt-timer-cancel! takes; a caller with
;; no use for cancelling ignores it.
(define (jolt-timer-at! deadline-ms thunk)
  (let ((e (cons deadline-ms thunk)))
    (jolt-lock! timeout-mu)
    (when (timeout-insert! e)
      (condition-signal timeout-cv))
    (unless timeout-running?
      (set! timeout-running? #t)
      (fork-runtime-thread #t timeout-thread))     ; never keeps the process up
    (jolt-unlock! timeout-mu)
    e))

;; (jolt-timer-cancel! handle) — drop a pending deadline before it fires, so the
;; heap lets go of its thunk now rather than at the deadline. #t when it was still
;; pending and its thunk will not run; #f when it had already been collected to
;; run (it may be running now), or was cancelled before. timeout-mu is a leaf
;; lock — no thunk runs under it — so this is safe to call holding any other lock.
;; No signal: a cancelled minimum wakes the timer at its old deadline, which
;; drops it and re-reads.
(define (jolt-timer-cancel! e)
  (jolt-with-mutex timeout-mu
    (and (cdr e)
         (begin
           (set-cdr! e #f)
           (set! timeout-heap-dead (fx+ timeout-heap-dead 1))
           (when (and (fx>? timeout-heap-n 64)
                      (fx>? (fx* 2 timeout-heap-dead) timeout-heap-n))
             (theap-compact!))
           #t))))

;; Deadlines still to fire, not counting cancelled ones awaiting their drop.
(define (timeout-pending-count) (fx- timeout-heap-n timeout-heap-dead))

;; The same facility for the Clojure layer: jolt.io-poller wakes a fiber parked
;; on a socket once its SO_TIMEOUT or connect deadline passes. F runs on the
;; timer thread, so it must not block; the poller's thunk takes its table lock
;; and resumes the fiber after releasing it. timer-at! answers the handle
;; timer-cancel! takes, which a wait that ends first uses to drop its deadline.
(def-var! "jolt.host" "timer-at!"
  (lambda (deadline-ms f)
    (jolt-timer-at! deadline-ms (lambda () (jolt-invoke f)))))

(def-var! "jolt.host" "timer-cancel!"
  (lambda (h) (jolt-timer-cancel! h)))

;; (timeout ms) — a channel that closes after ms milliseconds.
(define (jolt-async-timeout ms)
  (let ((w (ac-make 0 'unbuffered #f)))
    (jolt-timer-at! (mono-deadline ms)
                    (lambda () (jolt-async-close! w)))
    w))

;; (put! ch v [cb [on-caller?]]) — async put, optional completion callback. With
;; on-caller? (default #t) the callback runs on the calling thread when the put
;; completes at once, else on the thread that completes it; without, on the
;; :mixed pool (async-dispatch.ss). Returns true unless already closed.
(define (ac-start-put! ch v wake)
  (async-check-put! v)
  (ac-locked ch
    (let ((x (ac-try-give!/locked ch v)))
      (if (eq? x 'full) (ac-park-putter! ch v wake) x))))

;; Protocol operations return a derefable for an immediate completion; only
;; a queued operation invokes its callback. Install the waiter before returning
;; so close or a subsequent nonblocking offer sees the registration.
(define (ac-port-result r)
  (if (alt-handler? r) jolt-nil (make-jolt-reduced r)))
(define (ac-port-put! ch v cb)
  (let ((r (ac-start-put! ch v (ac-cb-wake cb (on-caller-fn? cb)))))
    (ac-port-result (case r ((ok) #t) ((closed) #f) (else r)))))
(define (ac-port-take! ch cb)
  (ac-port-result (ac-start-take! ch (ac-cb-wake cb (on-caller-fn? cb)))))
;; a value, or the pending taker's handler carrying WAKE
(define (ac-start-take! ch wake)
  (ac-locked ch
    (let ((x (ac-poll!/locked ch)))
      (if (eq? x ac-poll-empty) (ac-park-taker! ch wake) x))))

;; two registrations of one foreign alts (its put and its take on one channel):
;; like a native handler, it is never its own partner
(define (same-foreign-op? a b)
  (let ((wa (alt-handler-wake a)) (wb (alt-handler-wake b)))
    (and (foreign-wake? wa) (foreign-wake? wb)
         (jolt-truthy? (fh-call "__same-handler-lock?" (foreign-wake-fh wa) (foreign-wake-fh wb))))))
;; take! / put! with a foreign Handler (upstream's ManyToManyChannel contract):
;; an op that can complete now commits the Handler first and answers a box, or
;; nil when the Handler was no longer active (nothing consumed); one that cannot
;; registers it and answers nil, its callback run when a later op completes it.
(define (ac-take-ready?/locked ch)
  (or (not (ac-qempty? ch))
      (and (async-chan-closed? ch) (null? (async-chan-alt-putters ch)))))
(define (ac-port-take/handler! ch fh)
  (ac-locked ch
    (cond
      ((ac-take-ready?/locked ch)
       (let ((cb (fh-call "__claim-handler" fh)))
         (if (jolt-nil? cb) jolt-nil (make-jolt-reduced (ac-poll!/locked ch)))))
      ((jolt-truthy? (fh-call "blockable?" fh))
       (ac-check-pending! ch #f)
       (ac-add-taker! ch (alt-handler-foreign fh))
       jolt-nil)
      (else (ac-try/handler! fh (lambda () (ac-poll!/locked ch))
                             (lambda (r) (not (eq? r ac-poll-empty))) values)))))
;; poll!'s and offer!'s Handler, forwarded by a port of your own, is not
;; blockable: the op meets a parked partner as poll! and offer! do, and one that
;; cannot complete now answers nil and leaves nothing waiting on the channel.
(define (ac-try/handler! fh try done? answer)
  (if (jolt-truthy? (fh-call "active?" fh))
      (let ((r (try)))
        (if (done? r)
            (begin (fh-call "__claim-handler" fh) (make-jolt-reduced (answer r)))
            jolt-nil))
      jolt-nil))
;; would a put go in now without waiting (ac-try-give!/locked's 'ok arms, minus
;; handing to an alt-taker, which a registration + notify pairs instead)
(define (ac-put-room?/locked ch)
  (cond ((async-chan-xrf ch)
         (or (not (ac-bounded? ch)) (ac-room? ch)))
        ((memq (async-chan-kind ch) '(dropping sliding promise)) #t)
        ((> (async-chan-cap ch) 0) (ac-room? ch))
        (else (ac-thread-taker-free? ch))))
(define (ac-port-put/handler! ch v fh)
  (async-check-put! v)
  (ac-locked ch
    (cond
      ((or (async-chan-closed? ch) (ac-put-room?/locked ch))
       (let ((cb (fh-call "__claim-handler" fh)))
         (cond ((jolt-nil? cb) jolt-nil)
               ((async-chan-closed? ch) (make-jolt-reduced #f))
               (else (ac-try-give!/locked ch v) (make-jolt-reduced #t)))))
      ((jolt-truthy? (fh-call "blockable?" fh))
       (ac-check-pending! ch #t)
       (ac-add-putter! ch (alt-handler-foreign fh) v)
       jolt-nil)
      (else (ac-try/handler! fh (lambda () (ac-try-give!/locked ch v))
                             (lambda (r) (not (eq? r 'full)))
                             (lambda (r) (eq? r 'ok)))))))

(define (jolt-async-put! ch v . rest)
  (let* ((cb (if (pair? rest) (car rest) jolt-nil))
         (on-caller? (if (and (pair? rest) (pair? (cdr rest))) (jolt-truthy? (cadr rest)) #t))
         (call-cb (lambda (ok) (unless (jolt-nil? cb) (jolt-invoke cb ok)))))
    ;; pending, the put waits on the channel as a registration and holds no
    ;; thread; its callback rides on the handler (async-dispatch.ss)
    (let ((r (ac-start-put! ch v (and (not (jolt-nil? cb)) (ac-cb-wake cb on-caller?)))))
      (case r
        ((ok) (if on-caller? (call-cb #t) (ac-dispatch-cb! cb #t)) #t)
        ((closed) (if on-caller? (call-cb #f) (ac-dispatch-cb! cb #f)) #f)
        (else #t)))))

;; (take! ch cb [on-caller?]) — async take. Same on-caller? rule as put!.
(define (jolt-async-take! ch cb . rest)
  (let* ((on-caller? (if (pair? rest) (jolt-truthy? (car rest)) #t))
         ;; pending: a taker registration, no thread; the callback runs when a
         ;; put or a close completes it (a close delivers nil)
         (r (ac-start-take! ch (and (not (jolt-nil? cb)) (ac-cb-wake cb on-caller?)))))
    (cond
      ((alt-handler? r) (void))
      (on-caller? (unless (jolt-nil? cb) (jolt-invoke cb r)))
      (else (ac-dispatch-cb! cb r)))
    jolt-nil))

;; (go-spawn thunk) — run thunk on a thread; return a buffered(1) channel that
;; conveys its value once then closes (a nil result just closes). Dynamic bindings
;; are conveyed.

;; A throw nothing caught, in a go block, a thread body, a callback or a channel's
;; transducer: to the thread's uncaught-exception handler, as core.async leaves it
;; to the thread the code runs on, or printed under WHERE when there is none. It
;; never raises (concurrency.ss jolt-thread-uncaught!): a worker must not die
;; reporting.
(define (async-report-uncaught! where e)
  (jolt-thread-uncaught! (current-thread-handle) e (string-append "Exception in " where ":\n"))
  #f)

;; shared nil-put guard (was pasted at three put sites)
;; The message is the reference's, word for word: channels.clj raises
;; IllegalArgumentException "Can't put nil on channel" (no article).
(define (async-check-put! v)
  (when (jolt-nil? v)
    (throw-jvm (quote IllegalArgumentException) "Can't put nil on channel")))

;; clojure.core.async/*go-backend* — the R4 seam (epic jolt-nvpr.5): :fiber
;; (the default) spawns the body on the fiber carrier pool; :thread runs it on
;; an OS thread of its own. Read at SPAWN time — a runtime call, not a
;; macroexpansion — so (binding [*go-backend* :thread] …) covers every go that
;; runs inside the scope, including ones in functions it calls.
;;
;; Why :fiber is the default (R6, jolt-w72). A JVM go block never holds a
;; thread while it is parked: the IOC rewrite stores the rest of the body as a
;; callback on the channel and hands its pool thread (8 of them, fixed) back.
;; The :thread backend is the one model the JVM never had — a parked go IS a
;; blocked OS thread — so 10 000 go blocks parked on a reply channel were 10 000
;; threads, 96KB of stack each and every one of them a participant in each GC
;; rendezvous. Datahike's stress test (10 000 concurrent transact!, each a go
;; parked on the writer's promise-chan) sat at 10 008 threads and never
;; finished; on :fiber it holds a handful. A parked fiber is a stack segment or,
;; when the CPS pass could rewrite the park, a closure — the JVM's shape.
;;
;; JOLT_GO_BACKEND=thread in the environment makes :thread the root value
;; instead, for a program that relied on a go body owning an OS thread (a
;; blocking call no fiber can park on, which pins a carrier; set
;; JOLT_TRACE_PINNED_FIBERS to have the runtime report one, fibers.ss).
(define jolt-go-backend-thread (keyword #f "thread"))
(define jolt-go-backend-fiber (keyword #f "fiber"))
(define jolt-go-backend-default
  (let ((e (getenv "JOLT_GO_BACKEND")))
    (if (and e (string=? e "thread")) jolt-go-backend-thread jolt-go-backend-fiber)))
(def-dynvar! "clojure.core.async" "*go-backend*" jolt-go-backend-default)
;; R5: the fiber carrier-pool size (fibers.ss reads this root; jolt-nil = the
;; clojure.core.async.pool-size system property if set, else the machine's
;; processor count with a floor of 8; a positive fixnum pins the pool — set it BEFORE
;; the first :fiber go, or between a jolt-fiber-pool-reset! and the next go).
;; The host setter jolt-fiber-carrier-count-set! writes this same root, so the
;; two knobs never disagree. The pool starts once per process.
(def-var! "clojure.core.async" "*fiber-carrier-count*" jolt-nil)
;; Preemption quantum, in Chez engine ticks (fibers.ss reads this root; the host
;; setter jolt-fiber-preempt-ticks-set! writes it, so the two never disagree).
;; jolt-nil means the built-in default, which is ON at roughly 0.45ms: a
;; compute-bound go block yields instead of pinning its carrier for as long as
;; it runs. A fixnum at or above jolt-fiber-preempt-ticks-min pins a different
;; quantum; anything below the floor, 0 included, is ignored and the default
;; stands.
;;
;; THERE IS NO VALUE THAT TURNS PREEMPTION OFF. Cooperative-only is not a milder
;; setting, it is an unbounded starvation window: one fiber that never reaches a
;; channel op starves every other fiber on its carrier, and nothing can migrate
;; them because a fiber is pinned to its carrier for life. Ask for a very long
;; quantum if that is what you want. Read at pool start, so set it before the
;; first :fiber go or between a pool reset and the next one; the host setter
;; jolt-fiber-preempt-ticks-set! is immediate and refuses an out-of-range value
;; out loud.
(def-var! "clojure.core.async" "*fiber-preempt-ticks*" jolt-nil)
(define (go-backend-current)
  (let ((cell (var-cell-lookup "clojure.core.async" "*go-backend*")))
    (if (and cell (var-cell-defined? cell))
        (let ((bv (dyn-binding-value cell)))
          (cond ((not (eq? bv dyn-no-binding)) bv)
                ;; The built-in default yields to a program that named its own
                ;; executor for go blocks through clojure.core.async.executor-factory
                ;; (:core-async-dispatch, or :mixed which it falls back to): core.async
                ;; 1.9.865 runs go on that executor, so a go there must be a task
                ;; handed to it, which is the :thread backend's spawn. A binding, or a
                ;; root someone set, still wins — only the default defers.
                ((and (eq? (var-cell-root cell) jolt-go-backend-default)
                      (eq? jolt-go-backend-default jolt-go-backend-fiber)
                      (not (async-pool? (workload-executor kw-core-async-dispatch))))
                 jolt-go-backend-thread)
                (else (var-cell-root cell))))
        jolt-go-backend-default)))

;; The R4 dispatcher: go/go-loop/go-spawn go through here and honor the var.
;; Nothing else does — thread is always an OS thread and io-thread is always a
;; fiber, because both name their carrier at the call site (see async-fiber-spawn
;; below and the workload table in the overlay's thread-call). jolt-fiber-go-spawn
;; is defined in fibers-async.ss, which loads after this file; the reference
;; resolves at call time, before any :fiber spawn can happen.
(define (async-go-spawn thunk)
  (if (eq? (go-backend-current) jolt-go-backend-fiber)
      (jolt-fiber-go-spawn thunk #t)
      (async-go-spawn-thread thunk)))

;; (fiber-spawn thunk) — ALWAYS a fiber, whatever *go-backend* says. This is the
;; other half of the thread-spawn bargain: thread-spawn asks for an OS thread by
;; name and gets one, so asking for a fiber by name has to work the same way, and
;; io-thread (the overlay's thread-call :io) is what asks. A dispatcher would make
;; io-thread mean "a fiber, unless someone above me bound *go-backend* :thread",
;; and there is nothing a caller could do with that.
;;
;; No CPS pass here — the body parks by capturing a continuation, which is exactly
;; what a blocking-shaped body wants: a park works anywhere, including inside a
;; called function, a try or a loop the pass cannot rewrite. That is the
;; difference from go, not an omission.
;;
;; Same forward reference as async-go-spawn: jolt-fiber-go-spawn is defined in
;; fibers-async.ss, which loads after this file, and resolves at call time.
(define (async-fiber-spawn thunk)
  (jolt-fiber-go-spawn thunk #f))

;; A go block on the thread backend runs on :core-async-dispatch's executor and
;; a thread body on its workload's (:mixed unless thread-call says otherwise),
;; as core.async 1.9.865 runs them (async-dispatch.ss), with the spawner's
;; bindings and namespace.
(define (async-go-spawn-thread thunk) (async-spawn-on thunk kw-core-async-dispatch))
(define (async-thread-spawn thunk . workload)
  (async-spawn-on thunk (if (pair? workload) (car workload) kw-mixed)))
(define (async-spawn-on thunk kw)
  (let ((w (ac-make 1 'fixed #f)) (snap (dyn-binding-stack)) (ns (chez-current-ns-param)))
    ;; BEFORE the fork: a body that finishes first would otherwise publish into a
    ;; registry with no entry for it, and every later monitor would read the
    ;; missing entry as "nothing to report" — the clean-completion answer.
    (go-chan-register! w)
    (async-exec! kw
     (lambda ()
       (define (run)
         (dyn-binding-stack snap)
         (chez-current-ns-param ns)
         (let ((r (jolt-call-program (lambda () (jolt-invoke thunk)))))
           (if (car r)
               (when (not (jolt-nil? (cdr r))) (jolt-async-give w (cdr r)))
               (async-report-uncaught! "go/thread body (channel closed)" (cdr r)))
           (go-chan-finish! w (and (not (car r)) (cdr r)))))
       ;; W closes however the body ends: on a thread the way to that is a hold, and an
       ;; io-thread's body runs on a fiber, which closes it if it dies
       (let ((f (jolt-current-fiber)))
         (cond (f (jolt-fiber-chan-set! f w) (run))
               (else (jolt-held (run)))))))
    w))

;; --- monitoring a go block ----------------------------------------------------
;; A go body that threw and a go body that returned nil are indistinguishable on
;; the result channel: both close it and both hand the reader nil. This is what
;; separates them, and it is keyed on the CHANNEL because that is what go returns
;; — changing go's return value would break every program that reads it.
;;
;; ONE REGISTRY FOR EVERY BACKEND, and that is the point rather than a detail.
;; *go-backend* is read at spawn time off a dynamic binding, so which backend ran
;; a body is a property of the caller's binding, not of the code that spawned it;
;; and within the fiber backend, whether the CPS pass could rewrite the body
;; decides between two spawn paths, which is a property of the body. A monitor
;; that reported on some of those and answered "clean" for the rest would be
;; worse than no monitor, because a caller cannot tell from the jolt side which
;; one it got. sm.ss makes the same argument for its own two spawn paths.
;;
;; Completion is published HERE, by every path that terminally closes a go
;; channel, before the close: a reader woken by the close then finds the monitor
;; already settled.
;;
;; WEAK, and keyed by the channel: a strong table would pin every go channel and
;; its outcome for the life of the process, which on a server spawning a go per
;; request is an unbounded leak. A dropped channel takes its entry with it, and
;; the only thing lost is the ability to monitor a go block nobody holds any more.
;;
;; #(done? error monitors) — allocated by the spawn, so a monitor registered on a
;; channel with no entry (a plain chan, or a go channel whose entry the collector
;; took) reads as "nothing to report" rather than raising.
(define go-completions (make-weak-eq-hashtable))
(define go-completions-mu (make-mutex))
(define (go-chan-register! ch)
  (jolt-with-mutex go-completions-mu
    (hashtable-set! go-completions ch (vector #f #f '()))))

;; Publish the outcome and hand it to whatever is already waiting, then close the
;; channel. ERR is the throwable, or #f for a body that completed.
;;
;; The list is taken and cleared under the lock so a monitor cannot fire twice,
;; and the monitors themselves run OUTSIDE it: each gives to a channel, taking
;; that channel's mutex, and the lock order is registry -> channel.
;;
;; Each monitor is CONTAINED, and the close is what it protects. These run on the
;; finishing body's own thread or carrier, and an escape here would take the
;; jolt-async-close! below with it — leaving the result channel open forever, so
;; every reader of a go block whose monitor happened to raise would hang. One
;; monitor must not be able to stop the others either. Nothing left to report to
;; at this point: the body is already finishing.
(define (go-chan-finish! ch err)
  (let ((waiting
         (jolt-with-mutex go-completions-mu
           (let ((c (hashtable-ref go-completions ch #f)))
             (and c
                  (let ((ms (vector-ref c 2)))
                    (vector-set! c 0 #t)
                    (vector-set! c 1 err)
                    (vector-set! c 2 '())
                    ms))))))
    (for-each (lambda (m) (guard (e (#t #f)) (m err))) (or waiting '())))
  (jolt-async-close! ch))

;; Register PROC on CH's completion. Delivered inline when the body has already
;; finished — a caller cannot check the state and register in one step from
;; outside, so without that a body that finished in between would never notify
;; and the caller would wait forever. The read and the insert are one step under
;; the mutex go-chan-finish! publishes through, so "finished" and "with this
;; outcome" are one observation.
(define (go-chan-monitor! ch proc)
  (let ((now
         (jolt-with-mutex go-completions-mu
           (let ((c (hashtable-ref go-completions ch #f)))
             (cond
               ((not c) (list #f))            ; not a go channel: nothing to report
               ((vector-ref c 0) (list (vector-ref c 1)))
               (else (vector-set! c 2 (cons proc (vector-ref c 2))) #f))))))
    (when now (proc (car now)))))

;; (go-monitor ch) -> channel. Yields the throwable if the body died, and
;; CLOSES (nil) if it completed normally. A promise-style buffered(1) channel, so
;; the value is there whether the caller takes before or after the body finishes.
(define (jolt-go-monitor-chan ch)
  (let ((m (ac-make 1 'fixed #f)))
    (go-chan-monitor! ch
      (lambda (err)
        (when err (jolt-async-give m (jolt-unwrap-throw err)))
        (jolt-async-close! m)))
    m))
(def-var! "clojure.core.async" "go-monitor" jolt-go-monitor-chan)

;; --- alts! entry point -------------------------------------------------------
;; (__do-alts ports priority?) — ports is a jolt vector of channels or [ch val]
;; put specs. Returns a jolt vector [val port]. priority? is a boolean: #t
;; starts scanning at index 0 (declared order); #f picks a random start.
;; LOCK ORDER: channel mu → fmu → wmu. Never hold two channel mutexes at once.
;; The fast pass's attempt at one op: [val port] when it completed, else #f.
(define (ac-alts-now port)
  (if (pvec? port)
      (let ((ch (pvec-nth-d port 0 jolt-nil)))
        (case (ac-try-give! ch (pvec-nth-d port 1 jolt-nil))
          ((ok) (jolt-vector #t ch))
          ((closed) (jolt-vector #f ch))
          (else #f)))
      (let ((r (ac-poll! port)))
        (and (not (eq? r ac-poll-empty)) (jolt-vector r port)))))
;; The same for port K > 0 of an alts with :priority. The pass leaves nothing on
;; a port it found empty, so an earlier port filled since must be looked at again
;; before this one is taken from, or a value that came second wins. The look is
;; made holding this port's mutex: whoever filled the earlier port and then this
;; one let go of it after both, so the first fill is visible here. When an earlier
;; port may be ready the answer is #f, and the registering pass decides: it keeps
;; a claim on each port it has passed. The earlier ports' mutexes are not taken
;; (never two channel mutexes at once), which is why the look only has to be right
;; when it says no.
(define (ac-alts-now/after ports k)
  (let* ((port (pvec-nth-d ports k jolt-nil))
         (put? (pvec? port))
         (ch (if put? (pvec-nth-d port 0 jolt-nil) port))
         (v (and put? (pvec-nth-d port 1 jolt-nil))))
    (when put? (async-check-put! v))
    (ac-locked ch
      (and (ac-alts-maybe-ready? port)
           (let loop ((j 0))
             (or (fx=? j k)
                 (and (not (ac-alts-maybe-ready? (pvec-nth-d ports j jolt-nil)))
                      (loop (fx+ j 1)))))
           (if put?
               (case (ac-try-give!/locked ch v)
                 ((ok) (jolt-vector #t ch))
                 ((closed) (jolt-vector #f ch))
                 (else #f))
               (let ((r (ac-poll!/locked ch)))
                 (and (not (eq? r ac-poll-empty)) (jolt-vector r ch))))))))
;; #f only when an op on PORT could not complete now. It reads one field at a
;; time, with or without the channel's mutex, so it may say #t for a port that
;; is not ready (a taker already spoken for, a dead registration). The program's own
;; buffer is asked under the mutex alone, so its channel may always be ready.
(define (ac-alts-maybe-ready? port)
  (if (pvec? port)
      (let ((ch (pvec-nth-d port 0 jolt-nil)))
        (or (async-chan-closed? ch)
            (ac-own-buffer? ch)
            (pair? (async-chan-alt-takers ch))
            (fx>? (async-chan-takew ch) 0)
            (and (or (async-chan-xrf ch) (not (eq? (async-chan-kind ch) 'unbuffered)))
                 (ac-put-room?/locked ch))))
      (or (pair? (async-chan-alt-putters port))
          (ac-own-buffer? port)
          (not (ac-qempty? port))
          (async-chan-closed? port))))
;; A thread's handler for alts with :default, kept between calls: such an alts
;; leaves no registration behind (it unregisters before it answers), so the
;; next one on the thread can reuse it rather than pay for a fresh handler's
;; mutexes and condition. Threads only: a fiber can park in the await, and its
;; carrier's other fibers would share it. A refused alts leaves its handler
;; registered, so it drops it from the cache.
(define ac-default-cache (sa-make-fresh-parameter #f))
(define (ac-default-handler!)
  (let ((h (ac-default-cache)))
    (if h
        (begin (alt-handler-active?-set! h #t)
               (vector-set! (alt-handler-mailbox h) 0 #f)
               h)
        (let ((h (alt-handler-alloc))) (ac-default-cache h) h))))
;; A random order of 0..N-1 (upstream's random-array), the order an alts without
;; :priority tries its ports in.
(define (ac-shuffle n)
  (let ((v (make-vector n 0)))
    (do ((i 1 (fx+ i 1))) ((fx>=? i n) v)
      (let ((j (jolt-random (fx+ i 1))))
        (vector-set! v i (vector-ref v j))
        (vector-set! v j i)))))
;; OPTS: blocking? (alts!!), then default? — with :default, nothing ready answers
;; #f.
;; k -> the index of the alts's k-th try
(define (ac-alts-order n priority?)
  (if (jolt-truthy? priority?)
      (lambda (k) k)
      (let ((perm (ac-shuffle n))) (lambda (k) (vector-ref perm k)))))
;; the I-th optional argument, as a boolean
(define (ac-opt opts i)
  (let ((t (list-tail-or-null opts i))) (and (pair? t) (jolt-truthy? (car t)))))
(define (list-tail-or-null l i)
  (if (or (fx=? i 0) (null? l)) l (list-tail-or-null (cdr l) (fx- i 1))))
(define (jolt-async-do-alts ports priority? . opts)
  (let* ((intr? (ac-opt opts 0))
         (default? (ac-opt opts 1))
         (n (pvec-count ports))
         (idx-of (ac-alts-order n priority?))
         (ordered? (jolt-truthy? priority?)))
    ;; FAST PASS: one non-blocking attempt per op, no handler. Consumption here IS
    ;; the alts result, so consuming directly is correct on this pass only.
    (let fast-loop ((k 0))
      (cond
        ;; with :default, the one pass is the registering one, as upstream's
        ((and (fx<? k n) (not default?))
         (or (if (and ordered? (fx>? k 0))
                 (ac-alts-now/after ports k)
                 (ac-alts-now (pvec-nth-d ports (idx-of k) jolt-nil)))
             (fast-loop (fx+ k 1))))
        (else
          ;; No fast hit — one shared handler across all ports. Per op, under the
          ;; channel mutex: compute readiness with NO side effects; if ready, CLAIM
          ;; FIRST, then consume (a failed claim means a deliverer on an earlier
          ;; registration won — stop and read the mailbox). If not ready, register
          ;; and ac-notify! under the same lock so a fresh taker pairs with parked
          ;; alt-putters (and vice versa) via notify's pairing step.
          ;;
          ;; The handler's wake is the current FIBER when alts! runs on one (R4):
          ;; alt-deliver! then resumes the fiber instead of signalling the condvar,
          ;; and the await below parks instead of blocking the carrier — a fiber
          ;; waiter is exactly the R3 one-waiter protocol, no second mechanism.
          ;; On a plain thread wake is #f and the await is the condvar wait.
          ;;
          ;; PRUNING (which side): the winner prunes. finish/await call
          ;; unregister!, which removes the handler from EVERY port it registered
          ;; on — so a handler that lost on ports B..N is taken off their waiter
          ;; lists the moment the alts! completes on A; a long-lived channel never
          ;; accumulates dead handlers from lost alts! calls. ac-notify!'s scan is
          ;; the backstop for a registration that dies by claim-race mid-notify
          ;; ("dead registration — dropped" in the drain steps).
          ;; A fiber registers on every port below and then parks, so the lock
          ;; check comes first (locks.ss jolt-fiber-may-park!). The gate cannot
          ;; see this one: the await is reached through jolt-fiber-alt-await-fn.
          (let* ((_ (unless default? (jolt-fiber-may-park! 'clojure.core.async/alts!)))
                 (f (jolt-current-fiber))
                 (h (if (and default? (not f)) (ac-default-handler!) (alt-handler-alloc f)))
                 (registered '()))
            (let* ((unregister!
                    (lambda ()
                      (for-each (lambda (entry) (ac-drop! (car entry) h (cdr entry)))
                                registered)))
                   (finish (lambda (val port) (unregister!) (jolt-vector val port)))
                   (await
                    (lambda ()
                      (if (and f jolt-fiber-alt-await-fn)
                          ;; fiber waiter: park, never block the carrier (the
                          ;; handler's channel mutexes are all released here).
                          ;; #f is an interrupted alts!! — the handler is
                          ;; claimed, so no op on any port committed.
                          (let ((r (jolt-fiber-alt-await-fn
                                    h (and intr? (current-interrupt-box)))))
                            (unregister!)
                            (or r (jolt-interrupted-throw! "alts!!")))
                          ;; thread waiter: condvar. #f is interrupted with the handler
                          ;; claimed, so no op on any port committed.
                          (let ((mb (alt-handler-mailbox h)))
                            (if (ac-handler-await h intr?)
                                (begin (unregister!)
                                       (jolt-vector (vector-ref mb 1) (vector-ref mb 2)))
                                (begin (unregister!)
                                       (jolt-interrupted-throw! "alts!!")))))))
                   ;; a port past MAX-QUEUE-SIZE: upstream's assert throws out
                   ;; of the alts and leaves what it registered on earlier
                   ;; ports live, so a later op there still commits to it. A
                   ;; fiber's wake is let go first: nothing may resume it then.
                   (refuse (lambda (puts?)
                             (when (eq? h (ac-default-cache)) (ac-default-cache #f))
                             (jolt-with-mutex (alt-handler-wmu h) (alt-handler-wake-set! h #f))
                             (ac-throw-pending! puts?))))
              (let reg-loop ((j 0))
                (if (fx=? j n)
                    ;; with :default, upstream registers on every port and then
                    ;; commits the flag itself: an op that landed on one of the
                    ;; registrations meanwhile wins, else the default does
                    (cond ((not default?) (await))
                          ((alt-claim! h) (unregister!) #f)
                          (else (await)))
                    (let* ((port (pvec-nth-d ports (idx-of j) jolt-nil))
                           (put? (pvec? port))
                           (ch (if put? (pvec-nth-d port 0 jolt-nil) port))
                           (res (ac-alts-step! h ch put? (and put? (pvec-nth-d port 1 jolt-nil)))))
                      (case res
                        ((registered) (set! registered (cons (cons ch put?) registered))
                                      (reg-loop (fx+ j 1)))
                        ((lost) (await))
                        ((full) (refuse put?))
                        (else (finish (car res) (cdr res))))))))))))))

;; One op of an alts on CH for its handler H, under CH's mutex: (val . ch) when
;; it completed now, 'registered, 'lost when an earlier registration of H
;; already won, or 'full at MAX-QUEUE-SIZE. Readiness is computed with no side
;; effect; a ready op CLAIMS H FIRST and only then consumes. A registration
;; notifies under the same lock, so a fresh taker pairs with parked putters.
(define (ac-alts-step! h ch put? v)
  (ac-locked ch
    (cond
      ((not (if put?
                (or (async-chan-closed? ch) (ac-put-room?/locked ch))
                (or (not (ac-qempty? ch)) (async-chan-closed? ch))))
       (cond ((ac-pending-full? ch put?) 'full)
             (put? (ac-add-putter! ch h v) 'registered)
             (else (ac-add-taker! ch h) 'registered)))
      ((not (alt-claim! h)) 'lost)
      ;; ready holds under this lock: the locked give cannot answer 'full, nor
      ;; the locked poll the empty sentinel
      (put? (case (ac-try-give!/locked ch v)
              ((ok) (cons #t ch))
              ((closed) (cons #f ch))
              (else (jolt-throw (jolt-ex-info "alts put judged ready but the channel was full"
                                              (jolt-hash-map))))))
      (else (cons (ac-poll!/locked ch) ch)))))

;; --- macros (expander fns over the reader forms) ----------------------------
;; go / go-loop are deliberately absent. They used to expand here, to a bare
;; (go-spawn (fn* [] body…)), and the overlay's defmacro then redefined the same
;; two vars — so which expansion a form got depended on whether the overlay had
;; been loaded, and the native pair was dead in every configuration that matters
;; (the loader drops clojure.core.async from loaded-ns precisely so a require
;; always pulls the overlay). One definition now, in the overlay, where the CPS
;; pass can reach &env / macroexpand / resolve.
;; Marked :once, as the reference marks it: the body lets go of a local it captured at
;; the last use of it.
(define cca-fn*-sym
  (jolt-symbol/meta #f "fn*" (jolt-hash-map (keyword #f "once") #t)))

;; (thread body...) — a real OS thread, ALWAYS: unlike go/go-loop it does NOT
;; honor *go-backend*, so a blocking body does not silently pin the fiber
;; carrier when a :fiber binding is in scope. thread is the documented escape
;; for blocking work (fibers-plan.md).
(define cca-thread-spawn-sym (jolt-symbol "clojure.core.async" "thread-spawn"))
(define (cca-thread-macro _form _env . body)
  (jolt-list cca-thread-spawn-sym (apply jolt-list cca-fn*-sym empty-pvec body)))

;; --- install clojure.core.async ---------------------------------------------
(define (cca-def! name v) (def-var! "clojure.core.async" name v))
(cca-def! "chan" jolt-async-chan)
;; (promise-chan) | (promise-chan xform) | (promise-chan xform ex-handler): the
;; transducer and handler go through chan, as on the JVM; they were dropped.
(cca-def! "promise-chan"
  (lambda args (apply jolt-async-chan (make-async-buffer 1 'promise) args)))
(cca-def! "chan?" async-chan?)
(cca-def! "buffer" jolt-async-buffer)
(cca-def! "dropping-buffer" jolt-async-dropping-buffer)
(cca-def! "sliding-buffer" jolt-async-sliding-buffer)
(cca-def! "__promise-buffer" (lambda () (make-async-buffer 1 'promise)))
(cca-def! "unblocking-buffer?" jolt-async-unblocking-buffer?)
;; close! on anything but a native channel goes through impl.protocols/close!,
;; as upstream's async/close! does, so a Channel of your own closes the same way.
(cca-def! "close!" (lambda (ch)
  (if (async-chan? ch) (jolt-async-close! ch)
      (jolt-invoke (var-deref "clojure.core.async.impl.protocols" "close!") ch))))
(cca-def! "__chan-close!" jolt-async-close!)
(cca-def! "__chan-closed?" (lambda (ch) (async-chan-closed? ch)))
;; What datafy reports (impl/protocols.clj), read together under the channel's
;; mutex: [puts takes closed? buffer-type count capacity], buffer-type nil for an
;; unbuffered channel.
(cca-def! "__chan-state"
  (lambda (ch)
    (ac-locked ch
      (let ((type (ac-buffer-type (async-chan-kind ch))))
        (jolt-vector (ac-pending-count ch #t) (ac-pending-count ch #f)
                     (and (async-chan-closed? ch) #t)
                     (if type (jolt-symbol #f type) jolt-nil)
                     ;; closing an undelivered promise buffer delivers nil to it
                     (if (and (eq? (async-chan-kind ch) 'promise) (async-chan-closed? ch))
                         1
                         (ac-qlen ch))
                     (async-chan-cap ch))))))
(cca-def! "__buffer-state"
  (lambda (b)
    (jolt-vector (jolt-symbol #f (ac-buffer-type (async-buffer-kind b)))
                 (jolt-count b) (async-buffer-n b))))
(cca-def! "<!" jolt-async-take)   (cca-def! "<!!" jolt-async-take!!)
(cca-def! ">!" jolt-async-give)   (cca-def! ">!!" jolt-async-give!!)
(cca-def! "timeout" jolt-async-timeout)
(cca-def! "__port-put!" ac-port-put!)
(cca-def! "__port-take!" ac-port-take!)
(cca-def! "__port-take-handler!" ac-port-take/handler!)
(cca-def! "__port-put-handler!" ac-port-put/handler!)
;; nil is refused by a native channel only: upstream's put! hands any value to a
;; port of your own, which decides for itself.
(cca-def! "put!" (lambda (ch v . args)
  (if (async-chan? ch) (apply jolt-async-put! ch v args)
      (apply jolt-invoke (var-deref "clojure.core.async" "__custom-put!") ch v args))))
(cca-def! "take!" (lambda (ch cb . args)
  (if (async-chan? ch) (apply jolt-async-take! ch cb args)
      (apply jolt-invoke (var-deref "clojure.core.async" "__custom-take!") ch cb args))))
(cca-def! "offer!" (lambda (ch v)
  (if (async-chan? ch) (jolt-async-offer! ch v)
      (jolt-invoke (var-deref "clojure.core.async" "__custom-offer!") ch v))))
(cca-def! "go-spawn" async-go-spawn)
;; thread-spawn: always a real OS thread, whatever *go-backend* says (thread
;; is the documented escape; the go macro dispatches, thread must not).
(cca-def! "thread-spawn" async-thread-spawn)
;; fiber-spawn: always a fiber, whatever *go-backend* says — what the overlay's
;; io-thread / (thread-call f :io) spawns through.
(cca-def! "fiber-spawn" async-fiber-spawn)
;; non-blocking primitives also used by the Clojure overlay and external callers.
(cca-def! "__poll!" (lambda (ch)
  (if (async-chan? ch) (jolt-async-poll! ch)
      (jolt-invoke (var-deref "clojure.core.async" "__custom-poll!") ch))))
(cca-def! "__offer!" jolt-async-offer!)
;; alts! entry point — handler-registration, not poll loop
(cca-def! "__do-alts" jolt-async-do-alts)   ; (ports priority? [blocking?])
(cca-def! "thread" cca-thread-macro)   (mark-macro! "clojure.core.async" "thread")

;; go / go-loop are defined by the overlay, but the primitives above pre-seed this
;; namespace, so a bare (clojure.core.async/chan) resolves with no require and a
;; bare (clojure.core.async/go …) would report "No such var" from a namespace that
;; visibly exists. Reserve the two names with a stub that says what to do instead.
;; MARKED a macro, so it raises from the EXPANDER with the body still unevaluated.
;; As a plain fn the stub was reached as an ordinary call, which evaluates the body
;; as arguments first: (clojure.core.async/go (swap! a conj :x)) ran the swap! and
;; then reported that nothing had, and a body that parks —
;; (clojure.core.async/go (clojure.core.async/<! ch)) on an empty channel — blocked
;; forever instead of reporting anything at all, which is worse than the "No such
;; var" this exists to improve on. natives-reader.ss reserves `letfn` with an
;; unmarked fn, but that stub is unreachable (the analyzer lowers every letfn form
;; before any macro runs) and this one is not. The overlay's defmacro replaces both
;; roots and re-marks them.
;;
;; The message names a BARE require, not a :refer. Requiring the namespace at all
;; is what loads the overlay, and whoever reads this wrote the qualified call, so
;; telling them to refer the name asks them to rewrite a call site that is already
;; right. (require 'clojure.core.async) makes the very form that raised work.
(let ((needs-overlay
       (lambda (nm)
         (lambda args
           (jolt-throw
            (jolt-ex-info
             (string-append "clojure.core.async/" nm
                            " is defined by the clojure.core.async overlay: "
                            "(require 'clojure.core.async) first")
             (jolt-hash-map)))))))
  (cca-def! "go" (needs-overlay "go"))           (mark-macro! "clojure.core.async" "go")
  (cca-def! "go-loop" (needs-overlay "go-loop")) (mark-macro! "clojure.core.async" "go-loop"))

;; A channel is opaque, but it should still name itself: without these it fell to
;; the :object catch-all, so (class ch) was :object and pr printed #object[:object].
;; It prints, as on the JVM, as Object's #object form over its toString, which
;; ManyToManyChannel does not override: the class and the identity hash.
(register-type-arm! async-chan? (lambda (x) (keyword "jolt" "chan")))
(register-class-arm! async-chan?
  (lambda (x) "clojure.core.async.impl.channels.ManyToManyChannel"))
(register-str-render! async-chan?
  (lambda (x) (string-append "clojure.core.async.impl.channels.ManyToManyChannel@"
                             (jolt-identity-hex x))))
;; A buffer names itself the same way.
(define (ac-buffer-class b)
  (string-append "clojure.core.async.impl.buffers." (ac-buffer-type (async-buffer-kind b))))
(register-class-arm! async-buffer? ac-buffer-class)
(register-str-render! async-buffer?
  (lambda (b) (string-append (ac-buffer-class b) "@" (jolt-identity-hex b))))

;; Protocol dispatch on a channel (impl.protocols ReadPort/WritePort/Channel are
;; extended to ManyToManyChannel) reads value-host-tags, whose generic chain only
;; reaches a channel at its class-name fallback: ~235ns a call, more than the
;; closed? read it dispatches to. A channel answers first here, with the tags the
;; fallback would give, kept until the class graph changes.
(define ac-mmc-class "clojure.core.async.impl.channels.ManyToManyChannel")
;; One pair, (epoch . tags), so a reader on another thread never pairs one
;; epoch with another's tags.
(define ac-mmc-tags (cons -1 '()))
(define %ac-value-host-tags value-host-tags)
(set! value-host-tags
  (lambda (obj)
    (if (async-chan? obj)
        (let ((c ac-mmc-tags))
          (if (fx= (car c) jch-graph-epoch)
              (cdr c)
              (let* ((e jch-graph-epoch)
                     (ts (if (jch-known-exact? ac-mmc-class) (jch-tags ac-mmc-class) '("Object"))))
                (set! ac-mmc-tags (cons e ts))
                ts)))
        (%ac-value-host-tags obj))))
