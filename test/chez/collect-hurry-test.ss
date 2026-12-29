;; collect-hurry-test.ss — a collection doesn't wait for a thread to finish a run of
;; foreign calls (host/chez/chez-patches/0019-hurry-threads-to-collect.patch).
;;
;; A Chez thread looks for a requested collection only when its trap counter runs
;; out, every 1000 calls or so. A thread that made 1 ms foreign calls held each
;; collection up, and with it every other thread, for up to a second. The patch has
;; the first thread that waits for a collection run the others' counters out.
;;
;; The thread that asks for a collection keeps its count, and allocates on until it
;; looks. A patch that ran that one out too made the stacklimit gate's flat data take
;; more than twice as long.
;;
;; Needs the patched Chez. A stock one reports and passes, unless
;; JOLT_REQUIRE_LOCKFREE_CHEZ=1 says the kernel must carry jolt's patches (CI).
;;
;;   chez --script test/chez/collect-hurry-test.ss
(import (chezscheme))

(define total 0) (define fails 0)
(define (ok name pred detail)
  (set! total (+ total 1))
  (if pred (printf "PASS: ~a (~a)\n" name detail)
      (begin (set! fails (+ fails 1)) (printf "FAIL: ~a (~a)\n" name detail))))

(collect-request-handler (lambda () (collect 0 1)))
(define hurry? (foreign-entry? "(cs)hurry_threads"))
(define required? (equal? (getenv "JOLT_REQUIRE_LOCKFREE_CHEZ") "1"))
(cond
  ((and (threaded?) (not (memq (machine-type) '(ta6nt tarm64nt ti3nt)))
        (or hurry? required?))
   (load-shared-object #f)
   (let ((usleep (foreign-procedure "usleep" (unsigned) int))
         (hurry (if hurry? (foreign-procedure "(cs)hurry_threads" () void) #f))
         (signal-box! (lambda (b) (memory-order-release) (set-box! b #t)))
         (wait-box! (lambda (b) (let loop () (unless (unbox b) (loop))) (memory-order-acquire)))
         (calls 0) (stop? #f))
     (fork-thread (lambda () (let loop () (unless stop? (usleep 1000) (set! calls (+ calls 1)) (loop)))))
     (let wait () (when (< calls 5) (sleep (make-time 'time-duration 1000000 0)) (wait)))
     (let loop ((i 0) (worst 0))
       (if (< i 5)
           (let ((before calls))
             (collect-rendezvous)
             (loop (+ i 1) (max worst (- calls before))))
           (ok "a collection waits for no more than a few calls" (< worst 100)
               (format "~a calls at worst" worst))))
     (set! stop? #t)
     ;; fixplan F-02: a thread with a running set-timer must not have its timer
     ;; cut to one tick by repeated collections from another thread.
     (let ((stop-collect? #f) (fired #f) (ticks 0))
       (fork-thread
         (lambda ()
           (let loop ()
             (unless stop-collect?
               (collect-rendezvous)
               (loop)))))
       (sleep (make-time 'time-duration 10000000 0))
       (timer-interrupt-handler (lambda () (set! fired #t)))
       (set-timer 500)
       (let loop ((i 0))
         (when (and (not fired) (< i 5000))
           (set! ticks (+ i 1))
           (loop (+ i 1))))
       (set! stop-collect? #t)
       (ok "hurry preserves set-timer accounting across collections"
           (and fired (>= ticks 350) (< ticks 1500))
           (format "fired=~a after ~a iterations" fired ticks)))
     ;; fixplan F-02: a thread inside with-interrupts-disabled is not hurried
     ;; into spurious events; the disabled timer does not fire early.
     (let ((fired #f) (inside #f))
       (timer-interrupt-handler (lambda () (set! fired #t)))
       (set-timer 300)
       (with-interrupts-disabled
         (set! inside #t)
         (do ((i 0 (+ i 1))) ((= i 50)))
         (ok "a timer does not fire while interrupts are disabled" (not fired) "pending")
         (set! inside #f))
       (let ((r (begin (do ((i 0 (+ i 1))) ((or fired (= i 2000))))
                       fired)))
         (ok "the timer fires after interrupts are re-enabled" r
             (format "fired=~a" r))))
     ;; fixplan F-02: repeated hurry calls under a large set-timer must not
     ;; wrap TIMERTICKS negative, corrupt Sfalse, or add stale ticks.
     (let ((ready (box #f)) (stop (box #f)) (finished (box #f)) (out (box #f)))
       (fork-thread
         (lambda ()
           (set-timer 50000)
           (signal-box! ready)
           (let loop () (unless (unbox stop) (loop)))
           (set-box! out (set-timer 0))
           (signal-box! finished)))
       (wait-box! ready)
       (do ((i 0 (+ i 1))) ((= i 20)) (hurry))
       (signal-box! stop)
       (wait-box! finished)
       (let ((rem (unbox out)))
         (ok "repeated hurry under set-timer 50000 leaves remaining ticks sane"
             (and (integer? rem) (<= 0 rem 50000))
             (format "remaining ~a" rem))))
     ;; a single hurry must not add ticks to set-timer 500
     (let ((bad 0) (seen 0))
       (do ((round 0 (+ round 1))) ((= round 5))
         (let ((ready (box #f)) (stop (box #f)) (finished (box #f)) (out (box #f)))
           (fork-thread
             (lambda ()
               (set-timer 500)
               (signal-box! ready)
               (let loop () (unless (unbox stop) (loop)))
               (set-box! out (set-timer 0))
               (signal-box! finished)))
           (wait-box! ready)
           (hurry)
           (signal-box! stop)
           (wait-box! finished)
           (let ((rem (unbox out)))
             (set! seen (+ seen 1))
             (unless (and (integer? rem) (<= 0 rem 500))
               (set! bad (+ bad 1))))))
       (ok "a hurry does not add ticks to set-timer 500"
           (and (= seen 5) (= bad 0))
           (format "~a/~a out of range" bad seen)))
     ;; a timer still fires after a hurry
     (let ((ready (box #f)) (done (box #f)) (fired (box #f)) (iters (box 0)))
       (fork-thread
         (lambda ()
           (timer-interrupt-handler (lambda () (set-box! fired #t)))
           (set-timer 500)
           (signal-box! ready)
           (set-box! iters
                     (let loop ((i 0))
                       (if (or (unbox fired) (>= i 50000))
                           i
                           (loop (+ i 1)))))
           (signal-box! done)))
       (wait-box! ready)
       (hurry)
       (wait-box! done)
       (let ((f (unbox fired)) (i (unbox iters)))
         (ok "set-timer 500 still fires after a hurry"
             (and f (>= i 350) (< i 50000))
             (format "fired=~a after ~a iterations" f i))))
     ;; a single hurry under set-timer 50000 keeps iterations + remaining ~= 50000
     (let ((ready (box #f)) (stop (box #f)) (finished (box #f))
           (out-i (box 0)) (out-r (box 0)))
       (fork-thread
         (lambda ()
           (timer-interrupt-handler (lambda () (set-box! stop #t)))
           (set-timer 50000)
           (signal-box! ready)
           (let loop ((i 0))
             (if (unbox stop)
                 (begin (set-box! out-i i)
                        (set-box! out-r (set-timer 0))
                        (signal-box! finished))
                 (loop (+ i 1))))))
       (wait-box! ready)
       (hurry)
       (signal-box! stop)
       (wait-box! finished)
       (let ((i (unbox out-i)) (r (unbox out-r)))
         (ok "a hurry under set-timer 50000 does not add stale ticks"
             (and (integer? r) (<= 0 r 50000) (<= 49500 (+ i r) 50500))
             (format "iters=~a remaining=~a sum=~a" i r (+ i r)))))
     ;; fixplan F-02: set-timer 0 immediately after hurry preserves hurry credit
     ;; (no 999-tick loss when disarming before the next trap check).
     (let ((bad 0))
       (do ((round 0 (+ round 1))) ((= round 5))
         (let ((ready (box #f)) (out (box #f)) (done (box #f)))
           (fork-thread
             (lambda ()
               (set-timer 50000)
               (signal-box! ready)
               (usleep 5000)
               (set-box! out (set-timer 0))
               (signal-box! done)))
           (let wait () (unless (unbox ready) (usleep 100) (wait)))
           (memory-order-acquire)
           (usleep 1000)
           (hurry)
           (let wait () (unless (unbox done) (usleep 100) (wait)))
           (memory-order-acquire)
           (let ((rem (unbox out)))
             (unless (and (integer? rem) (<= 49900 rem 50000))
               (set! bad (+ bad 1))))))
       (ok "immediate set-timer 0 after hurry preserves hurry credit"
           (= bad 0)
           (format "~a/5 lost ticks" bad)))
     ;; fixplan F-02: disable-interrupts followed by set-timer 0 preserves hurry credit.
     (let ((bad 0))
       (do ((round 0 (+ round 1))) ((= round 5))
         (let ((ready (box #f)) (out (box #f)) (done (box #f)))
           (fork-thread
             (lambda ()
               (set-timer 50000)
               (signal-box! ready)
               (usleep 5000)
               (with-interrupts-disabled
                 (set-box! out (set-timer 0)))
               (signal-box! done)))
           (let wait () (unless (unbox ready) (usleep 100) (wait)))
           (memory-order-acquire)
           (usleep 1000)
           (hurry)
           (let wait () (unless (unbox done) (usleep 100) (wait)))
           (memory-order-acquire)
           (let ((rem (unbox out)))
             (unless (and (integer? rem) (<= 49900 rem 50000))
               (set! bad (+ bad 1))))))
       (ok "with-interrupts-disabled + set-timer 0 preserves hurry credit"
           (= bad 0)
           (format "~a/5 lost ticks" bad)))
     ;; fixplan F-02: hurrying while a thread runs pure Scheme after returning
     ;; from C must not add phantom ticks or stall timer expiration.
     (let ((bad 0) (worst 0))
       (do ((round 0 (+ round 1))) ((= round 3))
         (let ((ready (box #f)) (done (box #f)) (fired (box #f)) (iters (box 0)))
           (fork-thread
             (lambda ()
               (timer-interrupt-handler (lambda () (set-box! fired #t)))
               (set-timer 5000)
               (usleep 1000)
               (signal-box! ready)
               (set-box! iters
                         (let loop ((i 0))
                           (if (or (unbox fired) (>= i 50000))
                               i
                               (loop (+ i 1)))))
               (signal-box! done)))
           (wait-box! ready)
           (let hloop ()
             (unless (unbox done)
               (hurry)
               (hloop)))
           (memory-order-acquire)
           (let ((i (unbox iters)))
             (when (> i worst) (set! worst i))
             (unless (and (unbox fired) (<= 4800 i 5200))
               (set! bad (+ bad 1))))))
       (ok "hurry after C return does not add phantom ticks in Scheme loop"
           (= bad 0)
           (format "~a/3 bad, worst=~a" bad worst)))))
  (else (printf "collect-hurry: stock Chez or Windows, the wait is not checked\n")))

(printf "collect-hurry: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))
