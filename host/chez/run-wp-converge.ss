;; run-wp-converge.ss — whole-program fixpoint convergence gate.
;;
;; A call chain longer than the old fixed 16-round cap used to stop mid-fixpoint
;; and silently widen every param to :any. The cap now scales with the node
;; count (so a chain within the program converges) and wp-infer! reports
;; non-convergence: wp-converged? is false, the build warns, and wp-explain
;; names the cause. A forced-low cap pins the failure path.
;;
;;   chez --script host/chez/run-wp-converge.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze              (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!   (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!            (var-deref "jolt.passes.types" "wp-infer!"))
(define wp-converged?        (var-deref "jolt.passes.types" "wp-converged?"))
(define wp-explain           (var-deref "jolt.passes.types" "wp-explain"))
(define param-num-seeds-for  (var-deref "jolt.passes.types" "param-num-seeds-for"))
(define pr-str               (var-deref "clojure.core" "pr-str"))
(define (new-u)
  (let ((u ((var-deref "jolt.passes.types" "new-unit"))))
    (set-record-shapes! u (jolt-hash-map))
    (set-protocol-methods! u (jolt-hash-map))
    u))
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))

(define N 24)
(let loop ((i 0))
  (when (< i N)
    (declare-var! "user" (string-append "f" (number->string i)))
    (loop (+ i 1))))
(define chain
  (let loop ((i 0) (acc '()))
    (if (= i N)
        (reverse acc)
        (let ((src (if (= i (- N 1))
                       (string-append "(def f" (number->string i) " (fn [x] (* x x)))")
                       (string-append "(def f" (number->string i)
                                      " (fn [x] (f" (number->string (+ i 1)) " x)))"))))
          (loop (+ i 1) (cons (anode src) acc))))))
(define call (anode "(def call (fn [] (f0 1.5)))"))
(define nodes (append chain (list call)))

;; --- a call chain deeper than the old cap still converges --------------------
(define U (new-u))
(define r1 (wp-infer! U (apply jolt-vector nodes)))
(gate-check "24-deep chain converges" (jolt-truthy? r1) #t)
(gate-check "converged flag true" (wp-converged? U) #t)
(gate-check "deepest fn gets the double seed"
            (gate-sub? (pr-str (param-num-seeds-for U "user/f23")) ":double") #t)
(gate-check "explain says converged" (gate-sub? (wp-explain U) "converged: true") #t)

;; --- a forced-low cap reports non-convergence -------------------------------
(define U2 (new-u))
(define r2 (wp-infer! U2 (apply jolt-vector nodes)
                      (jolt-hash-map (keyword #f "max-rounds") 2)))
(gate-check "low cap returns false" (jolt-truthy? r2) #f)
(gate-check "low cap reported not converged" (wp-converged? U2) #f)
(gate-check "low cap drops the final seed"
            (jolt-truthy? (param-num-seeds-for U2 "user/f23")) #f)
(gate-check "explain says not converged" (gate-sub? (wp-explain U2) "converged: false") #t)
(gate-check "explain names non-convergence" (gate-sub? (wp-explain U2) "did not converge") #t)

(gate-summary "wp-converge")
