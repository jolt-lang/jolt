;; test/chez/go-backend-default-test.ss — go runs on fibers by default (jolt-w72).
;; Run: chez --script test/chez/go-backend-default-test.ss (wired into `make fibers`).
;;
;; A JVM go block holds no thread while it is parked; jolt's :thread backend held
;; one per parked block, and datahike's stress test (10 000 concurrent transact!,
;; each a go parked on a reply channel) sat at 10 008 threads without finishing.
;; This gate pins what replaced it:
;;   1. the default *go-backend* is :fiber, and a plain go body runs in a fiber
;;   2. thousands of parked go blocks do not cost a thread each (Linux: counted
;;      from /proc/self/task), and all of them resume and finish
;;   3. pinned-carrier tracing is OFF unless asked for (JOLT_TRACE_PINNED_FIBERS,
;;      as the JDK's jdk.tracePinnedThreads is opt-in): no sampler thread runs
;;   4. turned on, it reports a fiber that blocks its carrier's OS thread while
;;      others wait behind it, once per incident ...
;;   5. ... and stays quiet for a busy fiber, which preemption switches out

(import (chezscheme))
(load "host/chez/gate-boot.ss")
;; Compile+eval one jolt form in the "user" ns and return its value.
(define (ev s) (jolt-compile-eval s "user"))
(load "host/chez/gate-async-overlay.ss")
(gate-load-async-overlay!)

(define total 0)
(define fails 0)
(define (ok label v)
  (set! total (+ total 1))
  (if v
      (printf "  ok   ~a\n" label)
      (begin (set! fails (+ fails 1)) (printf "  FAIL ~a\n" label))))

(ev "(require '[clojure.core.async :refer [go chan <! >! <!! >!! close! *go-backend*]])")

(define (thread-count)
  (and (file-directory? "/proc/self/task")
       (length (directory-list "/proc/self/task"))))
(define (pause ms) (sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

;; --- 1. the default --------------------------------------------------------------
(printf "== 1. the default backend ==\n")
(ok "1a. *go-backend* is :fiber" (equal? (jolt-pr-str (ev "*go-backend*")) ":fiber"))
(ok "1b. a plain go body runs in a fiber" (eq? #t (ev "(<!! (go (jolt.host/fiber?)))")))
(ok "1c. :thread is still there on request"
    (eq? #f (ev "(binding [*go-backend* :thread] (<!! (go (jolt.host/fiber?))))")))

;; --- 2. parked go blocks hold no thread --------------------------------------------
;; One channel each (a channel allows 1024 pending takes, as on the JVM).
(printf "\n== 2. 4000 parked go blocks ==\n")
(ev "(def gb-chans (vec (repeatedly 4000 chan)))")
(define before (thread-count))
(ev "(def gb-outs (mapv (fn [c] (go (inc (<! c)))) gb-chans))")
(pause 300)
(define during (thread-count))
(if before
    (ok (format "2a. parked: ~a threads before, ~a with 4000 parked" before during)
        (< (- during before) 64))
    (printf "  skip 2a (no /proc/self/task)\n"))
(ev "(doseq [c gb-chans] (>!! c 1))")
(ok "2b. every parked block resumed and finished"
    (eqv? 8000 (ev "(reduce + (map <!! gb-outs))")))

;; --- 3. off by default ------------------------------------------------------------
;; The gate runs without JOLT_TRACE_PINNED_FIBERS, and the pool started in section 1.
(printf "\n== 3. pinned-carrier tracing is opt-in ==\n")
(ok "3a. JOLT_TRACE_PINNED_FIBERS is unset for this gate"
    (not (getenv "JOLT_TRACE_PINNED_FIBERS")))
(ok "3b. so no sampler thread was started with the pool" (not jolt-fiber-watchdog-started?))

;; --- 4. turned on, a pinned carrier is reported ------------------------------------
(printf "\n== 4. a carrier pinned by a blocking call is reported ==\n")
(define reports '())
(define reports-mu (make-mutex))
(jolt-fiber-pinned-report-set!
 (lambda (i ms q) (with-mutex reports-mu (set! reports (cons (list i ms q) reports)))))
(jolt-fiber-trace-pinned! 150)
(define ncarriers (vector-length jolt-fiber-carriers))
;; The blocker sleeps the OS thread (Chez's own sleep, which no fiber can park
;; on); round-robin placement puts one of the next ncarriers spawns behind it.
(define blocker (jolt-fiber-go-spawn (lambda () (pause 900) 1) #t))
(define behind
  (let loop ((i 0) (acc '()))
    (if (= i ncarriers) acc
        (loop (+ i 1) (cons (jolt-fiber-go-spawn (lambda () 2) #t) acc)))))
(pause 1100)
(ok "4a. the pinned carrier was reported" (pair? reports))
(ok "4b. once per incident"
    (and (pair? reports) (= 1 (length reports))))
(ok "4c. with at least one fiber queued behind it"
    (and (pair? reports) (>= (caddr (car reports)) 1)))
(ok "4d. everything still finished" (and (eqv? 1 (jolt-async-take blocker))
                                        (for-all (lambda (c) (eqv? 2 (jolt-async-take c))) behind)))

;; --- 5. no report for compute --------------------------------------------------------
(printf "\n== 5. a busy fiber is not a pinned one ==\n")
;; One carrier per processor for this section. A carrier the OS has descheduled
;; stops counting just as a pinned one does; the sampler tells them apart by the
;; thread's CPU time over the stall (section 6), but where it cannot ask the OS
;; (Windows) it falls back to the stall alone, and there more carriers than CPUs
;; would leave one off-CPU past the threshold.
(jolt-fiber-pool-reset!)
(jolt-fiber-carrier-count-set! (jolt-available-processors))
(set! ncarriers (jolt-available-processors))
(set! reports '())
;; Reading the clock allocates a time object. Doing it on every iteration on
;; every carrier can stretch one quantum past the threshold, even with GC
;; time subtracted. Spin on a fixnum and check the clock between batches.
(define (spin ms)
  (let ((end (+ (jolt-fiber-now-ms) ms)))
    (let loop ((n 4096))
      (cond ((fxpositive? n) (loop (fx- n 1)))
            ((< (jolt-fiber-now-ms) end) (loop 4096))))))
(define preempts-before (jolt-fiber-preempts))
(define busy (let loop ((i 0) (acc '()))
               (if (= i (* 2 ncarriers)) acc
                   (loop (+ i 1) (cons (jolt-fiber-go-spawn (lambda () (spin 600) 3) #t) acc)))))
(for-each jolt-async-take busy)
(pause 300)
(ok "5a. preempted compute was never reported" (null? reports))
(ok "5b. the busy fibers were preempted" (> (jolt-fiber-preempts) preempts-before))

;; --- 6. pinned, starved, or collecting -------------------------------------------
;; A stalled switch counter has three causes: a call blocking the carrier's OS
;; thread (pinned), the OS not running the thread at all (starved, on a loaded
;; machine), or a collection stopping every thread. Only the first is reported.
;; The verdict reads the thread's OS state and its CPU time over the stall, and
;; leaves the collector's time out of the stall.
(printf "\n== 6. pinned, starved, or collecting ==\n")
;; (jolt-fiber-pinned-verdict held-ms gc-ms os-state cpu-ms span-ms threshold)
(ok "6a. blocked in the kernel past the threshold is pinned"
    (jolt-fiber-pinned-verdict 200 0 'blocked 0 150 150))
(ok "6b. runnable and running is pinned (a computing call that never yields)"
    (jolt-fiber-pinned-verdict 200 0 'runnable 140 150 150))
(ok "6c. runnable with no CPU time is starved, not pinned"
    (not (jolt-fiber-pinned-verdict 200 0 'runnable 3 150 150)))
(ok "6d. a stall the collector accounts for is not pinned"
    (not (jolt-fiber-pinned-verdict 200 120 'blocked 0 150 150)))
(ok "6e. an OS that cannot be asked keeps the old answer"
    (jolt-fiber-pinned-verdict 200 0 #f #f 150 150))
(ok "6f. under the threshold is never pinned"
    (not (jolt-fiber-pinned-verdict 100 0 'blocked 0 80 150)))

;; the probe itself, against a thread in a known state
(if (memq (sa-os-family) '(macos linux))
    (let* ((handle #f) (mu (make-mutex)) (cv (make-condition)) (stop? #f))
      (define (probe-of thunk)
        (set! handle #f)
        (fork-thread (lambda ()
                       (with-mutex mu (set! handle (jolt-os-thread-handle)) (condition-broadcast cv))
                       (thunk)))
        (with-mutex mu (let loop () (unless handle (condition-wait cv mu) (loop))))
        (pause 100)
        handle)
      (let ((h (probe-of (lambda () (pause 600)))))
        (let-values (((st cpu) (jolt-os-thread-probe h)))
          (ok (format "6g. a sleeping thread reads blocked (~s)" st) (eq? st 'blocked))))
      (let ((h (probe-of (lambda () (let loop () (unless stop? (loop)))))))
        ;; CPU time is what the spinner is GIVEN, not what the wall clock
        ;; says: an oversubscribed runner (the Android emulator) gave it 10ms
        ;; of a 200ms window. Poll until it has had 50ms, for up to 10s, so the
        ;; row asks whether CPU time advances, not how fast the runner is.
        (let-values (((st0 cpu0) (jolt-os-thread-probe h)))
          (let-values (((st1 cpu1)
                        (let poll ((i 0))
                          (pause 100)
                          (let-values (((st cpu) (jolt-os-thread-probe h)))
                            (if (or (fx>=? i 100) (not cpu0) (not cpu) (> (- cpu cpu0) 50))
                                (values st cpu)
                                (poll (fx+ i 1)))))))
            (set! stop? #t)
            (ok (format "6h. a spinning thread reads runnable (~s)" st1) (eq? st1 'runnable))
            (ok (format "6i. and its CPU time advances (~s -> ~s ms)" cpu0 cpu1)
                (and cpu0 cpu1 (> (- cpu1 cpu0) 50)))))))
    (printf "  skip 6g-6i (no thread probe on ~a)\n" (sa-os-family)))

;; a reset pool of the same size gets fresh sampler state, not the old pool's
(let* ((st1 (jolt-fiber-watchdog-sample! #f 150))
       (old (car st1)))
  (jolt-fiber-pool-reset!)
  (jolt-fiber-ensure-carriers!)
  (let ((st2 (jolt-fiber-watchdog-sample! st1 150)))
    (ok "6j. sampler state follows the pool, not its size"
        (and (eq? (car st2) jolt-fiber-carriers) (not (eq? (car st2) old))))))

(printf "\ngo-backend-default-test: ~a checks, ~a failure(s)\n" total fails)
(if (= fails 0)
    (begin (printf "go-backend-default-test: PASS — go on fibers by default\n") (exit 0))
    (exit 1))
