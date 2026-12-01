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
;;   3. the :thread backend, still there on request, warns ONCE when more go blocks
;;      than *go-thread-warn-count* are live, and re-arms after the count falls
;;   4. the pinned-carrier watchdog reports a fiber that blocks its carrier's OS
;;      thread while others wait behind it ...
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

;; --- 3. the :thread backend's warning ----------------------------------------------
(printf "\n== 3. :thread backend soft limit ==\n")
(ev "(alter-var-root #'clojure.core.async/*go-thread-warn-count* (constantly 8))")
(define (spawn-thread-gos n)
  ;; the warning is printed by the SPAWNING thread, so capturing this thread's
  ;; error port sees it
  (let-values (((port get) (open-string-output-port)))
    (parameterize ((current-error-port port))
      (ev (format "(def tw-chans (vec (repeatedly ~a chan)))" n))
      (ev "(def tw-outs (binding [*go-backend* :thread] (mapv (fn [c] (go (<! c))) tw-chans)))"))
    (get)))
(define (count-warnings s)
  (let loop ((i 0) (n 0))
    (let ((j (let find ((k i))
               (cond ((> (+ k 8) (string-length s)) #f)
                     ((string=? (substring s k (+ k 8)) "WARNING:") k)
                     (else (find (+ k 1)))))))
      (if j (loop (+ j 8) (+ n 1)) n))))
(define base-live (go-thread-live-count))
(define w1 (spawn-thread-gos 12))
(ok "3a. 12 parked thread-backed go blocks: live count is 12"
    (= (- (go-thread-live-count) base-live) 12))
(ok "3b. crossing 8 printed exactly one warning" (= 1 (count-warnings w1)))
(ok "3c. the warning names the fix"
    (let ((needle "*go-backend*"))
      (let find ((k 0))
        (cond ((> (+ k (string-length needle)) (string-length w1)) #f)
              ((string=? (substring w1 k (+ k (string-length needle))) needle) #t)
              (else (find (+ k 1)))))))
(ev "(doseq [c tw-chans] (>!! c 1)) (doseq [o tw-outs] (<!! o))")
(pause 100)
(ok "3d. finished blocks leave the count" (= (go-thread-live-count) base-live))
(define w2 (spawn-thread-gos 12))
(ok "3e. the warning re-arms once the count fell under half" (= 1 (count-warnings w2)))
(ev "(doseq [c tw-chans] (>!! c 1)) (doseq [o tw-outs] (<!! o))")

;; --- 4. the pinned-carrier watchdog ------------------------------------------------
(printf "\n== 4. a carrier pinned by a blocking call is reported ==\n")
(define reports '())
(define reports-mu (make-mutex))
(jolt-fiber-pinned-report-set!
 (lambda (i ms q) (with-mutex reports-mu (set! reports (cons (list i ms q) reports)))))
(ev "(alter-var-root #'clojure.core.async/*fiber-block-warn-ms* (constantly 150))")
(define ncarriers (vector-length jolt-fiber-carriers))
;; The blocker sleeps the OS thread (Chez's own sleep, which no fiber can park
;; on); round-robin placement puts one of the next ncarriers spawns behind it.
(define blocker (jolt-fiber-go-spawn (lambda () (pause 900) 1)))
(define behind
  (let loop ((i 0) (acc '()))
    (if (= i ncarriers) acc
        (loop (+ i 1) (cons (jolt-fiber-go-spawn (lambda () 2)) acc)))))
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
(set! reports '())
(define (spin ms)
  (let ((end (+ (jolt-fiber-now-ms) ms)))
    (let loop ((n 0)) (if (< (jolt-fiber-now-ms) end) (loop (+ n 1)) n))))
(define busy (let loop ((i 0) (acc '()))
               (if (= i (* 2 ncarriers)) acc
                   (loop (+ i 1) (cons (jolt-fiber-go-spawn (lambda () (spin 600) 3)) acc)))))
(for-each jolt-async-take busy)
(pause 300)
(ok "5a. preempted compute was never reported" (null? reports))

(printf "\ngo-backend-default-test: ~a checks, ~a failure(s)\n" total fails)
(if (= fails 0)
    (begin (printf "go-backend-default-test: PASS — go on fibers by default\n") (exit 0))
    (exit 1))
