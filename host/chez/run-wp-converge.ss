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
(define (condition-text e)
  (if (message-condition? e)
      (condition-message e)
      (call-with-string-output-port (lambda (p) (display-condition e p)))))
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

;; A self-recursive head widens its param in the MAIN phase. That change must
;; travel down the chain through params and back through return types: one graph
;; hop per pass in each direction, so a one-times-node-count cap stops early.
(let loop ((i 0))
  (when (< i N)
    (declare-var! "user" (string-append "r" (number->string i)))
    (loop (+ i 1))))
(define recursive-chain
  (let loop ((i 0) (acc '()))
    (if (= i N)
        (reverse acc)
        (let ((src (cond ((= i 0) "(def r0 (fn [x n] (if (zero? n) (r1 x) (r0 (str x) (dec n)))))")
                         ((= i (- N 1)) (string-append "(def r" (number->string i) " (fn [x] (* x x)))"))
                         (else (string-append "(def r" (number->string i) " (fn [x] (r" (number->string (+ i 1)) " x)))")))))
          (loop (+ i 1) (cons (anode src) acc))))))
(define recursive-call (anode "(def recursive-call (fn [] (r0 1.5 0)))"))
(define recursive-nodes (append recursive-chain (list recursive-call)))
(define R (new-u))
(gate-check "recursive-head 24-deep chain converges"
            (jolt-truthy? (wp-infer! R (apply jolt-vector recursive-nodes))) #t)
(gate-check "recursive-head convergence flag true" (wp-converged? R) #t)
(gate-check "recursive-head explain says converged"
            (gate-sub? (wp-explain R) "converged: true") #t)

;; Also cover the same two-wave shape below the old fixed cap: the small-graph
;; allowance must not conceal an under-bound in the chain itself.
(define small-recursive-chain
  (let loop ((i 0) (acc '()))
    (if (= i 10)
        (reverse acc)
        (let ((src (cond ((= i 0) "(def r0 (fn [x n] (if (zero? n) (r1 x) (r0 (str x) (dec n)))))")
                         ((= i 9) "(def r9 (fn [x] (* x x)))")
                         (else (string-append "(def r" (number->string i) " (fn [x] (r" (number->string (+ i 1)) " x)))")))))
          (loop (+ i 1) (cons (anode src) acc))))))
(gate-check "recursive-head chain converges beyond the lattice allowance"
            (jolt-truthy? (wp-infer! (new-u)
                                     (apply jolt-vector
                                            (append small-recursive-chain (list recursive-call))))) #t)

;; --- a forced-low cap reports non-convergence -------------------------------
;; Reuse the successful unit: the failed run must replace its state and seeds.
(define U2 U)
(define r2 (wp-infer! U2 (apply jolt-vector nodes)
                      (jolt-hash-map (keyword #f "max-rounds") 2)))
(gate-check "low cap returns false" (jolt-truthy? r2) #f)
(gate-check "low cap reported not converged" (wp-converged? U2) #f)
(gate-check "low cap drops the final seed"
            (jolt-truthy? (param-num-seeds-for U2 "user/f23")) #f)
(gate-check "explain says not converged" (gate-sub? (wp-explain U2) "converged: false") #t)
(gate-check "explain names non-convergence" (gate-sub? (wp-explain U2) "did not converge") #t)

;; Zero means no additional passes after the initial one; an already-stable unit
;; can therefore converge under it.
(define zero-node (anode "(def zero-cap-stable (fn [] 42))"))
(gate-check "zero cap still runs the initial pass"
            (jolt-truthy? (wp-infer! (new-u) (jolt-vector zero-node)
                                     (jolt-hash-map (keyword #f "max-rounds") 0))) #t)

;; Invalid overrides must fail at the API boundary, before the iteration compare
;; can hang, silently select a default, or raise an unrelated numeric error.
(for-each
  (lambda (row)
    (let ((label (car row)) (cap (cadr row)))
      (gate-check (string-append "reject " label " :max-rounds")
                  (guard (e (#t (gate-sub? (condition-text e) ":max-rounds")))
                    (wp-infer! (new-u) (apply jolt-vector nodes)
                               (jolt-hash-map (keyword #f "max-rounds") cap))
                    #f)
                  #t)))
  (list (list "string" "2")
        (list "fractional" 1.5)
        (list "inexact integer" 2.0)
        (list "negative" -1)
        (list "infinite" +inf.0)
        (list "NaN" +nan.0)
        (list "complex" 1+2i)))

(gate-summary "wp-converge")
