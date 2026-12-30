;; run-wp-converge.ss — whole-program fixpoint convergence gate.
;;
;; A Jacobi pass moves a type one call-graph hop, so a fixed 16-round cap stopped
;; a deeper call chain mid-fixpoint and silently typed nothing. The cap scales
;; with the node count; :max-rounds pins it low to drive the non-convergent path,
;; which must leave the emit exactly as if no fixpoint had run: no seeds, no field
;; types, and none of the pre-fixpoint return types its last pass installed.
;;
;;   chez --script host/chez/run-wp-converge.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze               (var-deref "jolt.analyzer" "analyze"))
(define new-unit              (var-deref "jolt.passes.types" "new-unit"))
(define set-record-shapes!    (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!             (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define wp-explain!           (var-deref "jolt.passes.types.whole" "wp-explain!"))
(define wp-converged?         (var-deref "jolt.passes.types.whole" "wp-converged?"))
(define param-num-seeds-for   (var-deref "jolt.passes.types" "param-num-seeds-for"))
(define run-passes            (var-deref "jolt.passes" "run-passes"))
(define emit                  (var-deref "jolt.backend-scheme" "emit"))
(define pr-str                (var-deref "clojure.core" "pr-str"))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (fresh-unit)
  (let ((u (new-unit)))
    (set-record-shapes! u (chez-record-shapes-map))
    (set-protocol-methods! u (chez-protocol-methods-map))
    u))
(define (cap n) (jolt-hash-map (keyword #f "max-rounds") n))
(define (condition-text e)
  (if (message-condition? e)
      (condition-message e)
      (call-with-string-output-port (lambda (p) (display-condition e p)))))

;; f0 -> f1 -> ... -> f23, callers ahead of callees, so each pass moves the
;; caller's 1.5 one fn further down
(define N 24)
(define (fname prefix i) (string-append prefix (number->string i)))
(define (chain prefix n head)
  (let loop ((i 0)) (when (< i n) (declare-var! "user" (fname prefix i)) (loop (+ i 1))))
  (let loop ((i 0) (acc '()))
    (if (= i n)
        (reverse acc)
        (loop (+ i 1)
              (cons (anode (cond ((and head (= i 0)) head)
                                 ((= i (- n 1)) (string-append "(def " (fname prefix i) " (fn [x] (* x x)))"))
                                 (else (string-append "(def " (fname prefix i) " (fn [x] ("
                                                      (fname prefix (+ i 1)) " x)))"))))
                    acc)))))
(define nodes (append (chain "f" N #f) (list (anode "(def call (fn [] (f0 1.5)))"))))
(define (program . extra) (apply jolt-vector (append nodes extra)))

;; --- a chain deeper than the old cap converges --------------------------------
(define U (fresh-unit))
(gate-check "24-deep chain converges" (jolt-truthy? (wp-infer! U (program))) #t)
(gate-check "wp-converged? says so" (jolt-truthy? (wp-converged? U)) #t)
(gate-check "the deepest fn gets the double seed"
            (gate-sub? (pr-str (param-num-seeds-for U "user/f23")) ":double") #t)

;; a self-recursive head widens its param in the MAIN phase, and that change
;; travels down the chain through params and back up through returns
(define rnodes
  (append (chain "r" N "(def r0 (fn [x n] (if (zero? n) (r1 x) (r0 (str x) (dec n)))))")
          (list (anode "(def rcall (fn [] (r0 1.5 0)))"))))
(gate-check "a recursive-head 24-deep chain converges"
            (jolt-truthy? (wp-infer! (fresh-unit) (apply jolt-vector rnodes))) #t)

;; --- a forced-low cap does not converge and types nothing ---------------------
;; on the unit that converged above: the failed run must replace all it derived
(gate-check "a cap of 2 does not converge" (jolt-truthy? (wp-infer! U (program) (cap 2))) #f)
(gate-check "wp-converged? says so" (jolt-truthy? (wp-converged? U)) #f)
(gate-check "the deepest fn gets no seed" (jolt-truthy? (param-num-seeds-for U "user/f23")) #f)
(gate-check "explain says it did not converge"
            (gate-sub? (wp-explain! (fresh-unit) (program) (cap 2)) "did not converge") #t)

;; zero caps the passes AFTER the first, so a program stable from the start converges
(gate-check "a zero cap still runs the first pass"
            (jolt-truthy? (wp-infer! (fresh-unit) (jolt-vector (anode "(def k (fn [] 42))")) (cap 0))) #t)

(for-each
  (lambda (row)
    (gate-check (string-append "reject a " (car row) " :max-rounds")
                (guard (e (#t (gate-sub? (condition-text e) ":max-rounds")))
                  (wp-infer! (fresh-unit) (program) (cap (cadr row)))
                  #f)
                #t))
  (list (list "string" "2") (list "fractional" 1.5) (list "inexact" 2.0) (list "negative" -1)))

;; --- an unconverged run leaves no return type behind ---------------------------
;; its last pass installed f23's :double return; emit must not unbox through it
(set-optimize! #t)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(define consumer (anode "(def consumer (fn [] (* (f23 1.5) 2.0)))"))
(define NC (fresh-unit))
(gate-check "the numeric fixture does not converge"
            (jolt-truthy? (wp-infer! NC (program consumer) (cap 2))) #f)
;; emit reads the back end's unit; the session's goes back after, since
;; jolt-compile-eval below compiles through it (a fresh unit is not in prelude
;; mode, so a clojure.core host fn would read as outside the -e subset)
(define session-unit ((var-deref "jolt.backend-scheme.session" "cur")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") NC)
(gate-check "no flonum op from a pre-fixpoint return type"
            (gate-sub? (emit (run-passes consumer (make-analyze-ctx "user") NC)) "fl*") #f)
((var-deref "jolt.backend-scheme" "set-emit-unit!") session-unit)
(set-optimize! #f)

;; --- a run starts from none of the last run's protocol returns -----------------
(evals "(defprotocol StableP (stable-m [x]))")
(evals "(defrecord StableImpl [v] StableP (stable-m [x] (:v x)))")
(define stable-def (anode "(defrecord StableImpl [v] StableP (stable-m [x] (:v x)))"))
(define mk-double (anode "(def mk-double (fn [] (->StableImpl 1.5)))"))
(define mk-string (anode "(def mk-string (fn [] (->StableImpl \"s\")))"))
(define hot (anode "(def hot (fn [y] (* y 2.0)))"))
(define hot-call (anode "(def hot-call (fn [a] (hot (stable-m a))))"))
(define PS (fresh-unit))
(gate-check "the double-field run converges"
            (jolt-truthy? (wp-infer! PS (jolt-vector stable-def mk-double hot hot-call))) #t)
(gate-check "the string-field run converges"
            (jolt-truthy? (wp-infer! PS (jolt-vector stable-def mk-string hot hot-call))) #t)
(gate-check "it does not seed from the last run's protocol return"
            (jolt-truthy? (param-num-seeds-for PS "user/hot")) #f)

;; a run that does not converge keeps no fn summaries either
(define fn-summary-for (var-deref "jolt.passes.types" "fn-summary-for"))
(define US (fresh-unit))
(wp-infer! US (program) (cap 1))
(gate-check "an unconverged run keeps no summaries"
            (jolt-nil? (fn-summary-for US "user/f23")) #t)
(define US2 (fresh-unit))
(wp-infer! US2 (program))
(gate-check "a converged run keeps them" (jolt-truthy? (fn-summary-for US2 "user/f23")) #t)

(gate-summary "wp-converge")
