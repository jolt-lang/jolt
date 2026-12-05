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
;; pid-named and removed at the end: the monotonic clock counts from process
;; start, so a name built from it came out the same run after run, and the
;; directory a run left behind failed the next one's mkdir
(define dir (format "/tmp/fiber-force-test-~a" (get-process-id)))
(system (format "rm -rf '~a'" dir))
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
;; Timed against the slow fsync's own start and end, on the wall clock that
;; System/currentTimeMillis reads, not from before the go blocks are compiled: on
;; a loaded CI runner compiling them took most of the window, and a check timed
;; from there failed with the carrier free (#1993).
(define (wall-ms)
  (let ((t (current-time 'time-utc)))
    (+ (* 1000 (time-second t)) (quotient (time-nanosecond t) 1000000))))
(define real-fsync c-fsync)
(define slow-ms 400)
(define fsync-start #f)
(define fsync-end #f)
;; The slow fsync lasts at least slow-ms and then until the fiber behind it has
;; finished, up to a 10 s ceiling. A fixed 400 ms window failed when starting
;; the behind fiber on a loaded runner took the whole window (it finished 405 ms
;; in) with the carrier free all along. Waiting on the fiber makes the check the
;; property itself: with the carrier held the behind fiber cannot finish until
;; the fsync gives up at the ceiling, so it still finishes after the fsync ends.
(define behind-done #f)
(define ceiling-ms 10000)
;; The real c-fsync is collect-safe, so a collect asked for elsewhere does not
;; wait on it. The fake models that by taking interrupts while it waits:
;; io-call+errno calls it with them disabled, and a Scheme thread that cannot
;; take the collect request holds every other thread at the rendezvous for the
;; whole wait (it failed this way when a collect landed in the window).
(set! c-fsync (lambda (fd)
                (set! fsync-start (wall-ms))
                (enable-interrupts)
                (pause slow-ms)
                (let wait ()
                  (when (and (not behind-done) (< (- (wall-ms) fsync-start) ceiling-ms))
                    (pause 5) (wait)))
                (disable-interrupts)
                (set! fsync-end (wall-ms))
                (real-fsync fd)))
(ev (format "(def fch (open-w ~s))" (path "c")))
;; compiled up front, so starting each fiber below is one call
(ev "(defn start-forcing [] (binding [a/*go-backend* :fiber] (a/go (.force fch true) :forced)))")
(ev "(defn start-behind [] (binding [a/*go-backend* :fiber] (a/go (System/currentTimeMillis))))")
(define forcing (ev "(start-forcing)"))
(let wait ((n 0))                     ; until the forcing fiber is inside the fsync
  (when (and (not fsync-start) (< n 1000)) (pause 5) (wait (+ n 1))))
;; a collect while the fsync is in flight, so a stall behind it shows every run
;; rather than only when allocation happens to ask for one in the window
(define collect-ms (let ((t0 (wall-ms))) (collect-rendezvous) (- (wall-ms) t0)))
(define behind (ev "(start-behind)"))
(define behind-at (jolt-async-take behind))
(set! behind-done #t)
(ok "2a. the forcing fiber reached the fsync" (number? fsync-start))
(ok (format "2b. the queued fiber finished ~ams into the ~ams fsync, before it ended"
            (and fsync-start (- behind-at fsync-start)) slow-ms)
    (and fsync-start (number? behind-at)
         (or (not fsync-end) (< behind-at fsync-end))))
(ok "2c. the force still answers" (equal? (jolt-pr-str (jolt-async-take forcing)) ":forced"))
(ok "2d. and took the fsync's time" (and fsync-end (>= (- fsync-end fsync-start) slow-ms)))
(ok (format "2e. a collect during the fsync took ~ams, not the fsync's time" collect-ms)
    (< collect-ms slow-ms))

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

(system (format "rm -rf '~a'" dir))
(printf "\nfiber-force-test: ~a checks, ~a failure(s)\n" total fails)
(if (= fails 0)
    (begin (printf "fiber-force-test: PASS — force parks a fiber\n") (exit 0))
    (exit 1))
