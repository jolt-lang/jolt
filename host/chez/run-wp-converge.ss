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
(define run-passes           (var-deref "jolt.passes" "run-passes"))
(define emit                 (var-deref "jolt.backend-scheme" "emit"))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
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

;; --- failed inference must not leave return specializations behind ------------
(set-optimize! #t)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(define numeric-consumer (anode "(def numeric-consumer (fn [] (* (f23 1.5) 2.0)))"))
(define NC (new-u))
(gate-check "numeric fixture reaches the forced cap"
            (jolt-truthy?
              (wp-infer! NC (apply jolt-vector (append nodes (list numeric-consumer)))
                         (jolt-hash-map (keyword #f "max-rounds") 2)))
            #f)
((var-deref "jolt.backend-scheme" "set-emit-unit!") NC)
(define numeric-consumer-e (emit (run-passes numeric-consumer (make-analyze-ctx "user") NC)))
(gate-check "partial numeric return does not specialize after a forced cap"
            (gate-sub? numeric-consumer-e "fl*") #f)

(evals "(defrecord CappedReturn [v])")
(declare-var! "user" "cr0")
(declare-var! "user" "cr1")
(define cr0 (anode "(def cr0 (fn [x] (cr1 x)))"))
(define cr1 (anode "(def cr1 (fn [x] (->CappedReturn x)))"))
(define cr-call (anode "(def cr-call (fn [] (cr0 1.5)))"))
(define cr-consumer (anode "(def cr-consumer (fn [] (:v (cr1 1.5))))"))
(define CR (new-u))
(set-record-shapes! CR (chez-record-shapes-map))
(gate-check "record fixture reaches the forced cap"
            (jolt-truthy?
              (wp-infer! CR (jolt-vector cr0 cr1 cr-call cr-consumer)
                         (jolt-hash-map (keyword #f "max-rounds") 0)))
            #f)
((var-deref "jolt.backend-scheme" "set-emit-unit!") CR)
(define cr-consumer-e (emit (run-passes cr-consumer (make-analyze-ctx "user") CR)))
(gate-check "partial record return does not specialize after a forced cap"
            (gate-sub? cr-consumer-e "jrec") #f)

;; --- a new run starts without the preceding run's derived protocol state -------
(evals "(defprotocol StableP (stable-m [x]))")
(evals "(defrecord StableImpl [v] StableP (stable-m [x] (:v x)))")
(define stable-def (anode "(defrecord StableImpl [v] StableP (stable-m [x] (:v x)))"))
(define stable-mk-double (anode "(def stable-mk-double (fn [] (->StableImpl 1.5)))"))
(define stable-mk-string (anode "(def stable-mk-string (fn [] (->StableImpl \"s\")))"))
(define stable-hot (anode "(def stable-hot (fn [y] (* y 2.0)))"))
(define stable-call (anode "(def stable-call (fn [a] (stable-hot (stable-m a))))"))
(define PS (new-u))
(set-record-shapes! PS (chez-record-shapes-map))
(set-protocol-methods! PS (chez-protocol-methods-map))
(gate-check "initial protocol field run converges"
            (jolt-truthy?
              (wp-infer! PS (jolt-vector stable-def stable-mk-double stable-hot stable-call)))
            #t)
(gate-check "string constructor run converges"
            (jolt-truthy?
              (wp-infer! PS (jolt-vector stable-def stable-mk-string stable-hot stable-call)))
            #t)
(gate-check "new run does not reuse stale protocol returns for a numeric seed"
            (jolt-truthy? (param-num-seeds-for PS "user/stable-hot")) #f)
((var-deref "jolt.backend-scheme" "set-emit-unit!") PS)
(define stable-hot-e (emit (run-passes stable-hot (make-analyze-ctx "user") PS)))
(gate-check "new run leaves the newly mixed protocol result generic"
            (gate-sub? stable-hot-e "fl*") #f)

;; Restore a precise derived protocol return, then fail a later run. It must not
;; survive into the final emission merely because no final protocol recollect ran.
(wp-infer! PS (jolt-vector stable-def stable-mk-double stable-hot stable-call))
(define protocol-consumer
  (anode "(def protocol-consumer (fn [] (* (stable-m (stable-mk-double)) 2.0)))"))
(gate-check "protocol fixture reaches the forced cap"
            (jolt-truthy?
              (wp-infer! PS
                         (apply jolt-vector
                                (append (list stable-def stable-mk-double stable-hot stable-call protocol-consumer)
                                        nodes))
                         (jolt-hash-map (keyword #f "max-rounds") 2)))
            #f)
(define protocol-consumer-e (emit (run-passes protocol-consumer (make-analyze-ctx "user") PS)))
(gate-check "derived protocol return does not specialize after a forced cap"
            (gate-sub? protocol-consumer-e "fl*") #f)

(gate-summary "wp-converge")
