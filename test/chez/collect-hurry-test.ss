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
     (set! stop? #t)))
  (else (printf "collect-hurry: stock Chez or Windows, the wait is not checked\n")))

(printf "collect-hurry: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))
