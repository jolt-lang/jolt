;; run-string-loops.ss — loop-carried string accumulator lowering.
;;
;; A loop binding an empty-string accumulator updated by (str acc ...) is
;; rewritten to append into a StringBuilder and materialize once at exit.
;; Any other read of the accumulator (test, mid-loop use, non-first str
;; operand, shadowing, non-bare exit) declines the rewrite.
;;
;;   chez --script host/chez/run-string-loops.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes! (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define run-passes (var-deref "jolt.passes" "run-passes"))
(define emit (var-deref "jolt.backend-scheme" "emit"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(set-record-shapes! U (jolt-hash-map))
(set-protocol-methods! U (jolt-hash-map))
(set-optimize! #t)
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
(define (built scm) (eval (read (open-input-string scm)) (interaction-environment)))
(define (compiled src)
  (let* ((ir (anode src))
         (e (emit (run-passes ir (make-analyze-ctx "user") U))))
    (built e)
    e))

;; --- basic loop accumulator lowers to StringBuilder append -------------------
(define build-e (compiled "(def build (fn [n] (loop [i 0 acc \"\"] (if (< i n) (recur (inc i) (str acc \"x\")) acc))))"))
(gate-check "basic string loop emits sb-append!" (gate-sub? build-e "sb-append!") #t)
(define f-build (var-deref "user" "build"))
(gate-check "basic build 4 = xxxx" (jolt-invoke f-build 4) "xxxx")
(gate-check "basic build 0 = empty" (jolt-invoke f-build 0) "")
(gate-check "zero-iteration loop keeps the initial string's identity"
            (jolt-truthy? (evals "(identical? (build 0) \"\")")) #t)

;; --- multiple str operands and evaluation order ------------------------------
(define build2-e (compiled "(def build2 (fn [n log] (loop [i 0 acc \"\"] (if (< i n) (recur (inc i) (str acc (do (swap! log conj i) i) \":\" i)) acc))))"))
(gate-check "multi-operand string loop emits sb-append!" (gate-sub? build2-e "sb-append!") #t)
(evals "(def log (atom []))")
(define f-build2 (var-deref "user" "build2"))
(gate-check "multi-operand loop value"
            (jolt-invoke f-build2 3 (evals "log"))
            "0:01:12:2")
(gate-check "operand side effects run in order"
            (gate-sub? (jolt-repl-str (evals "@log")) "[0 1 2]") #t)

;; --- multiple recur sites, both branches -------------------------------------
(define build3-e (compiled "(def build3 (fn [n] (loop [i 0 acc \"\"] (if (and (< i n) (zero? (mod i 2))) (recur (inc i) (str acc \"a\")) (if (< i n) (recur (inc i) (str acc \"b\")) acc)))))"))
(gate-check "two recur sites both append" (gate-sub? build3-e "sb-append!") #t)
(gate-check "two recur sites value" (jolt-invoke (var-deref "user" "build3") 4) "abab")

;; --- let-wrapped loop body and tail acc --------------------------------------
(define build4-e (compiled "(def build4 (fn [n] (loop [i 0 acc \"\"] (let [j (inc i)] (if (< i n) (recur j (str acc \"y\")) acc)))))"))
(gate-check "let-wrapped loop emits sb-append!" (gate-sub? build4-e "sb-append!") #t)
(gate-check "let-wrapped loop value" (jolt-invoke (var-deref "user" "build4") 3) "yyy")

;; --- nested string loops both lower ------------------------------------------
(define nested-e (compiled "(def nested (fn [n] (loop [i 0 acc \"\"] (if (< i n) (recur (inc i) (str acc (let [part (loop [j 0 s \"\"] (if (< j i) (recur (inc j) (str s \"z\")) s))] part))) acc))))"))
(gate-check "nested string loops emit sb-append!" (gate-sub? nested-e "sb-append!") #t)
(gate-check "nested loop value" (jolt-invoke (var-deref "user" "nested") 3) "zzz")

;; --- ineligible shapes retain their semantics and stay generic ---------------
(define observed-e (compiled "(def observed (fn [n] (loop [i 0 acc \"\"] (if (< i n) (if (= acc \"\") (recur (inc i) (str acc \"a\")) (recur (inc i) (str acc \"b\"))) acc))))"))
(gate-check "mid-loop observation declines rewrite" (gate-sub? observed-e "sb-append!") #f)
(gate-check "observed loop value" (jolt-invoke (var-deref "user" "observed") 3) "abb")

(define rev-e (compiled "(def rev (fn [n] (loop [i 0 acc \"\"] (if (< i n) (recur (inc i) (str \"x\" acc)) acc))))"))
(gate-check "acc not first str arg declines rewrite" (gate-sub? rev-e "sb-append!") #f)
(gate-check "rev loop value" (jolt-invoke (var-deref "user" "rev") 3) "xxx")

(define strtail-e (compiled "(def strtail (fn [n] (loop [i 0 acc \"\"] (if (< i n) (recur (inc i) (str acc \"x\")) (str acc \"!\")))))"))
(gate-check "non-bare tail str declines rewrite" (gate-sub? strtail-e "sb-append!") #f)
(gate-check "strtail value" (jolt-invoke (var-deref "user" "strtail") 2) "xx!")

(define shadow-e (compiled "(def shadow (fn [n] (loop [i 0 acc \"\"] (if (< i n) (let [acc (str acc \"x\")] (recur (inc i) acc)) acc))))"))
(gate-check "shadowed accumulator declines rewrite" (gate-sub? shadow-e "sb-append!") #f)
(gate-check "shadowed loop value" (jolt-invoke (var-deref "user" "shadow") 2) "xx")

(gate-summary "string-loops")
