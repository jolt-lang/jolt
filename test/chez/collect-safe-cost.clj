;; The cost of a :blocking (collect-safe) foreign call against a plain one, in
;; one process (collect-safe-activation-test.sh reads the ratio). On a stock
;; Chez kernel a collect-safe call takes the tc mutex four times and locks the
;; calling code object, ~8x a plain call; on a kernel with jolt's
;; lockfree-activation patch it is two CASes and a fence.
(ns collect-safe-cost (:require [jolt.ffi :as ffi]))

(ffi/defcfn c-abs "abs" [:int] :int)
(ffi/defcfn c-abs-blocking "abs" [:int] :int :blocking)

(defn run [f n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc (f (- i)))) acc)))
(defn ns-per [f n]
  (run f 200000)
  (let [t0 (System/nanoTime) _ (run f n) t1 (System/nanoTime)]
    (/ (double (- t1 t0)) n)))

;; An uncontended mutex acquire and release, timed the same way: the yardstick
;; for what a :blocking call adds. A stock kernel's call takes the tc mutex four
;; times, so it adds about 2.7 of these; a patched one's two CASes and a fence
;; add about 0.25 (Apple M-series, plain Chez: 59 ns vs 5.2 ns over a 22 ns
;; pair). A ratio to the plain call instead climbed whenever the plain call got
;; cheaper, which is not the patch getting worse: 4.04x on a 5 ns Android runner
;; against a 4x bound.
(def mutex-pairs
  (jolt.host/scheme-eval-string
    "(let ((m (make-mutex)))
       (lambda (k) (let loop ((i 0)) (when (fx< i k) (mutex-acquire m) (mutex-release m) (loop (fx+ i 1))))))"))
(defn mutex-ns [n]
  (mutex-pairs 200000)
  (let [t0 (System/nanoTime) _ (mutex-pairs n) t1 (System/nanoTime)]
    (/ (double (- t1 t0)) n)))

;; Each round times the three back to back, and the answer is the median
;; round's. A slow stretch on a shared runner then lands on a whole round or
;; spoils one round; taking each side's best separately let it land on one side
;; only (1.5-2x usually, 3.07x once on CI).
(let [excess (fn [[p b m]] (/ (- b p) m))
      rounds (sort-by excess
                      (repeatedly 7 (fn [] [(ns-per c-abs 1000000) (ns-per c-abs-blocking 1000000) (mutex-ns 1000000)])))
      [plain blocking pair :as r] (nth rounds (quot (count rounds) 2))
      lockfree (boolean (jolt.host/scheme-eval-string "(foreign-entry? \"(cs)lockfree_activation\")"))]
  (println (format "LOCKFREE %s PLAIN %.1f BLOCKING %.1f MUTEX %.1f RATIO %.2f EXCESS %.2f"
                   lockfree plain blocking pair (/ blocking plain) (excess r))))
