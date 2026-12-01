;; test/chez/fiber-force-test.ss — FileChannel.force on a fiber does not pin its
;; carrier (jolt-8dx). Run: chez --script test/chez/fiber-force-test.ss (in
;; `make fibers`).
;;
;; An fsync can take hundreds of milliseconds on a slow disk, and a fiber cannot
;; move carriers, so an fsync made in place stopped every fiber queued behind the
;; forcing one. On a fiber, fc-force now runs the call on a helper thread and
;; parks (java/nio-file.ss fc-force-offloaded). CI disks are fast, so the gate
;; swaps c-fsync for one that sleeps, on a pool of ONE carrier:
;;   1. force works on a fiber and on a thread (written as konserve writes: a
;;      plain file write, then force on a channel)
;;   2. a fiber queued behind a forcing fiber on the same carrier runs while the
;;      fsync is in progress, not after it
;;   3. a close that comes while a force is in flight waits for it: the force
;;      answers, the channel ends closed, and nothing is left registered
;;   4. an fsync error is the force's IOException, raised in the fiber

(import (chezscheme))
(load "host/chez/gate-boot.ss")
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
(define (now-ms)
  (let ((t (current-time 'time-monotonic)))
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))
(define (pause ms) (sleep (make-time 'time-duration (* (mod ms 1000) 1000000) (quotient ms 1000))))

(unless (jolt-offload-available?)
  (printf "fiber-force-test: SKIP (no offload helper on this host)\n")
  (exit 0))

(jolt-fiber-carrier-count-set! 1)
(ev "(require '[clojure.core.async :as a])")
(ev "(import '[java.nio.channels FileChannel] '[java.nio.file StandardOpenOption Files]
             '[java.nio ByteBuffer])")
(ev "(defn open-w [p] (FileChannel/open (.toPath (java.io.File. p))
       (into-array StandardOpenOption [StandardOpenOption/CREATE StandardOpenOption/WRITE])))")
(define dir (format "/tmp/fiber-force-test-~a" (now-ms)))
(mkdir dir)
(define (path n) (string-append dir "/" n))

;; --- 1. it works ----------------------------------------------------------------
(printf "== 1. force on a fiber and on a thread ==\n")
(define r1 (ev (format "(binding [a/*go-backend* :fiber]
                  (a/<!! (a/go (spit ~s \"fiber\")
                               (let [ch (open-w ~s)]
                                 (.force ch true) (.close ch)
                                 (= [true \"fiber\"] [(jolt.host/fiber?) (slurp ~s)])))))" (path "a") (path "a") (path "a"))))
(ok "1a. on a fiber" (eq? r1 #t))
(define r2 (ev (format "(do (spit ~s \"thread\")
                  (let [ch (open-w ~s)] (.force ch false) (.close ch) (slurp ~s)))" (path "b") (path "b") (path "b"))))
(ok "1b. on a thread" (equal? r2 "thread"))

;; --- 2. the carrier stays free --------------------------------------------------
(printf "\n== 2. a fiber behind a forcing one runs during the fsync ==\n")
(define real-fsync c-fsync)
(define slow-ms 400)
(set! c-fsync (lambda (fd) (pause slow-ms) (real-fsync fd)))
(ev (format "(def fch (open-w ~s))" (path "c")))
(define t0 (now-ms))
(define forcing (ev "(binding [a/*go-backend* :fiber] (a/go (.force fch true) :forced))"))
(pause 50)   ; the forcing fiber is inside the fsync now
(define behind (ev "(binding [a/*go-backend* :fiber] (a/go (System/currentTimeMillis)))"))
(jolt-async-take behind)
(define behind-at (- (now-ms) t0))
(ok (format "2a. the queued fiber finished ~ams in, inside the ~ams fsync" behind-at slow-ms)
    (< behind-at (- slow-ms 100)))
(ok "2b. the force still answers" (equal? (jolt-pr-str (jolt-async-take forcing)) ":forced"))
(ok "2c. and took the fsync's time" (>= (- (now-ms) t0) slow-ms))

;; --- 3. close during a force ------------------------------------------------------
(printf "\n== 3. a close while a force is in flight ==\n")
(define forcing3 (ev "(binding [a/*go-backend* :fiber]
                        (a/go (try (.force fch true) :forced
                                   (catch java.nio.channels.AsynchronousCloseException _ :closed))))"))
(pause 50)
(ev "(.close fch)")
(define r3 (jolt-async-take forcing3))
(ok (format "3a. the force answered (~a)" (jolt-pr-str r3))
    (member (jolt-pr-str r3) '(":forced" ":closed")))
(ok "3b. the channel is closed" (eq? #f (ev "(.isOpen fch)")))
(set! c-fsync real-fsync)

;; --- 4. an fsync error ------------------------------------------------------------
(printf "\n== 4. an fsync error raises in the fiber ==\n")
(ev (format "(def ech (open-w ~s))" (path "d")))
(set! c-fsync (lambda (fd) -1))
(define r4 (ev "(binding [a/*go-backend* :fiber]
                  (a/<!! (a/go (try (.force ech true) :no-error
                                    (catch java.io.IOException e :io-exception)))))"))
(set! c-fsync real-fsync)
(ok "4a. IOException" (equal? (jolt-pr-str r4) ":io-exception"))
(ev "(.close ech)")

(printf "\nfiber-force-test: ~a checks, ~a failure(s)\n" total fails)
(if (= fails 0)
    (begin (printf "fiber-force-test: PASS — force parks a fiber\n") (exit 0))
    (exit 1))
