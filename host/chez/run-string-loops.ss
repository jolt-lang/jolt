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
(define (passed src)
  (run-passes (anode src) (make-analyze-ctx "user") U))
(define (compiled src)
  (let ((e (emit (passed src))))
    (built e)
    e))
(define (compiled-current-unit src)
  (emit (run-passes (anode src) (make-analyze-ctx "user"))))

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

;; --- sequential loop bindings are part of eligibility -------------------------
(define later-init-e (compiled "(def later-init (fn [] (let [acc \"outer\"] (loop [i 0 acc \"\" seed acc] (if (< i 1) (recur (inc i) (str acc \"a\") seed) (if (= seed \"\") acc \"bad\"))))))"))
(gate-check "later initializer reading accumulator declines" (gate-sub? later-init-e "sb-append!") #f)
(gate-check "later initializer retains the initial string" (jolt-invoke (var-deref "user" "later-init")) "a")

;; Duplicate loop names already exceed the named-let backend's accepted shape;
;; this regression pins the string pass's decline without changing that backend.
(define duplicate-e (emit (passed "(def duplicate-binder (fn [] (loop [i 0 acc \"\" acc 7] (if (< i 1) (recur (inc i) (str acc \"a\") 7) acc))))")))
(gate-check "duplicate accumulator binder declines" (gate-sub? duplicate-e "sb-append!") #f)

;; --- the complete str call stays at its recur argument boundary ---------------
(evals "(deftype Render [log] Object (toString [_] (swap! log conj :render) \"x\"))")
(evals "(def render-log (atom []))")
(define render-first-e (compiled "(def render-first (fn [log] (loop [acc \"\" i 0] (if (< i 1) (recur (str acc (Render. log)) (do (swap! log conj :later) (inc i))) acc))))"))
(gate-check "accumulator-first recur lowers" (gate-sub? render-first-e "sb-append!") #t)
(gate-check "accumulator-first value" (jolt-invoke (var-deref "user" "render-first") (evals "render-log")) "x")
(gate-check "rendering precedes later recur arguments" (jolt-truthy? (jolt= (evals "@render-log") (evals "[:render :later]"))) #t)

(evals "(def render-throw-log (atom []))")
(define render-throw-e (compiled "(def render-throws (fn [log] (try (loop [acc \"\" i 0] (if (< i 1) (recur (str acc (Render. log)) (do (swap! log conj :later) (throw (ex-info \"stop\" {})))) acc)) (catch Exception _ :threw))))"))
(gate-check "later-throw loop lowers" (gate-sub? render-throw-e "sb-append!") #t)
(gate-check "later recur argument still throws" (jolt-invoke (var-deref "user" "render-throws") (evals "render-throw-log")) (evals ":threw"))
(gate-check "later throw does not move before rendering" (jolt-truthy? (jolt= (evals "@render-throw-log") (evals "[:render :later]"))) #t)

(define render-middle-e (compiled "(def render-middle (fn [log] (loop [a 0 acc \"\" z 0] (if (< a 1) (recur (inc a) (str acc nil \"s\" (Render. log)) (inc z)) acc))))"))
(gate-check "accumulator-middle recur lowers" (gate-sub? render-middle-e "sb-append!") #t)
(evals "(reset! render-log [])")
(gate-check "nil string and custom operands retain rendering" (jolt-invoke (var-deref "user" "render-middle") (evals "render-log")) "sx")
(gate-check "middle-slot custom operand renders once" (jolt-truthy? (jolt= (evals "@render-log") (evals "[:render]"))) #t)

(define surrogate-e (compiled "(def surrogate-pair (fn [] (loop [i 0 acc \"\"] (if (< i 1) (recur (inc i) (str acc (char 0xD83D) (char 0xDE00))) acc))))"))
(gate-check "surrogate-pair loop lowers" (gate-sub? surrogate-e "sb-append!") #t)
(gate-check "remaining str operands render together" (jolt-invoke (var-deref "user" "surrogate-pair")) (evals "(str (char 0xD83D) (char 0xDE00))"))

;; Seed minting represents a core str callee as a host ref, already canonical.
(def-var! "user" "host-loop-input" (anode "(loop [acc \"\" i 0] (if (< i 1) (recur (str acc \"x\") (inc i)) acc))"))
(evals "(require '[clojure.walk :as walk])")
(define host-loop-ir
  (evals "(walk/postwalk (fn [n] (if (and (map? n) (= :invoke (:op n)) (= :var (get-in n [:fn :op])) (= \"str\" (get-in n [:fn :name]))) (assoc n :fn {:op :host :name \"str\"}) n)) host-loop-input)"))
(define lower-loops (var-deref "jolt.passes.string-loops" "lower-string-loops"))
(define host-loop-e
  (guard (ex (#t ""))
    (emit (jolt-invoke2 lower-loops host-loop-ir U))))
(gate-check "seed host str callee lowers" (gate-sub? host-loop-e "sb-append!") #t)
(gate-check "seed host str callee executes" (if (string=? host-loop-e "") (keyword #f "emit-error") (built host-loop-e)) "x")

;; --- a noncanonical callee continues in the ordinary loop ---------------------
(define redefined-e (compiled "(def redefined-str (fn [n] (with-redefs [str (fn [& xs] \"R\")] (loop [i 0 acc \"\"] (if (< i n) (recur (inc i) (str acc \"a\" \"b\")) acc)))))"))
(gate-check "redefined-str loop has builder fast path" (gate-sub? redefined-e "sb-append!") #t)
(gate-check "with-redefs uses the captured ordinary callee" (jolt-invoke (var-deref "user" "redefined-str") 1) "R")
(gate-check "ordinary fallback continues later iterations" (jolt-invoke (var-deref "user" "redefined-str") 2) "R")

(define callee-order-e (compiled "(def callee-order (fn [] (let [original str] (try (loop [i 0 acc \"\"] (if (< i 1) (recur (inc i) (str acc (do (alter-var-root #'str (fn [_] (fn [& xs] \"R\"))) \"x\"))) acc)) (finally (alter-var-root #'str (fn [_] original)))))))"))
(gate-check "operand-redefinition loop has builder fast path" (gate-sub? callee-order-e "sb-append!") #t)
(gate-check "str callee is read before its operands" (jolt-invoke (var-deref "user" "callee-order")) "x")

;; the guard is the runtime's eq test: redefining identical? too cannot make a
;; redefined str append through the builder
(define both-redefined-e (compiled "(def both-redefined (fn [n] (with-redefs [str (fn [& xs] \"R\") identical? (fn [_ _] true)] (loop [i 0 acc \"\"] (if (< i n) (recur (inc i) (str acc \"a\")) acc)))))"))
(gate-check "the canonical test does not call the identical? var"
            (gate-sub? both-redefined-e "clojure.core/identical?") #f)
(gate-check "a redefined identical? does not bypass a redefined str"
            (jolt-invoke (var-deref "user" "both-redefined") 2) "R")

;; Each lowered loop keeps a fallback copy of its body for a redefined str. The
;; copy is the ORIGINAL body, so nested string loops grow by one copy per level,
;; not double: three levels hold the innermost literal four times, not eight.
(define nested3-src "(def nested3 (fn [n] (loop [a 0 s1 \"\"] (if (< a n) (recur (inc a) (str s1 (loop [b 0 s2 \"\"] (if (< b n) (recur (inc b) (str s2 (loop [c 0 s3 \"\"] (if (< c n) (recur (inc c) (str s3 \"innermost-mark\")) s3)))) s2)))) s1))))")
(define nested3-e (compiled nested3-src))
(define (count-sub hay needle)
  (let ((n (string-length needle)) (h (string-length hay)))
    (let loop ((i 0) (k 0))
      (cond ((> (+ i n) h) k)
            ((string=? (substring hay i (+ i n)) needle) (loop (+ i n) (+ k 1)))
            (else (loop (+ i 1) k))))))
(gate-check "three nested string loops all lower" (gate-sub? nested3-e "sb-append!") #t)
(gate-check "nested lowering grows one body copy per level"
            (<= (count-sub nested3-e "innermost-mark") 4) #t)
(gate-check "three nested string loops compute"
            (string-length (jolt-invoke (var-deref "user" "nested3") 2)) (* 8 (string-length "innermost-mark")))
(gate-check "nested loops fall back under a redefined str"
            (evals "(let [o str] (with-redefs [str (fn [& xs] (apply o \"<\" (concat xs [\">\"])))] (nested3 1)))")
            "<<<innermost-mark>>>")

;; --- identity and all exits ---------------------------------------------------
(define mixed-e (compiled "(def mixed-recurs (fn [n append?] (loop [i 0 acc \"\"] (if (< i n) (if append? (recur (inc i) (str acc \"x\")) (recur (inc i) acc)) (if (= n -1) \"other\" acc)))))"))
(gate-check "mixed identity and append recurs lower" (gate-sub? mixed-e "sb-append!") #t)
(gate-check "mixed recurs append" (jolt-invoke (var-deref "user" "mixed-recurs") 2 #t) "xx")
(gate-check "mixed recurs preserve identity-only updates" (jolt-invoke (var-deref "user" "mixed-recurs") 2 #f) "")
(gate-check "identity-only execution returns the initial literal" (evals "(identical? (mixed-recurs 2 false) \"\")") #t)
(gate-check "non-accumulator exit remains intact" (jolt-invoke (var-deref "user" "mixed-recurs") -1 #f) "other")

;; --- public run-passes inherits the current backend guards -------------------
(define guard-src "(def guard-probe (fn [] (loop [i 0 acc \"\"] (if (< i 1) (recur (inc i) (str acc \"x\")) acc))))")
(define set-target! (var-deref "jolt.backend-scheme" "set-target!"))
(define set-debug-locals! (var-deref "jolt.backend-scheme" "set-debug-locals!"))
(gate-check "two-arg Chez baseline lowers" (gate-sub? (compiled-current-unit guard-src) "sb-append!") #t)
(set-target! (keyword #f "gambit"))
(gate-check "two-arg Gambit compilation declines StringBuilder" (gate-sub? (compiled-current-unit guard-src) "StringBuilder") #f)
(set-target! (keyword #f "chez"))
(set-debug-locals! #t)
(gate-check "two-arg debug-locals compilation declines" (gate-sub? (compiled-current-unit guard-src) "sb-append!") #f)
(set-debug-locals! #f)

;; --- source positions, inline chains, and a traced rendering throw -----------
(define ir-reduce (var-deref "jolt.ir" "reduce-ir-children"))
(define kw-op (keyword #f "op"))
(define kw-fn (keyword #f "fn"))
(define kw-ns (keyword #f "ns"))
(define kw-name (keyword #f "name"))
(define kw-pos (keyword #f "pos"))
(define kw-inline-chain (keyword #f "inline-chain"))
(define kw-runtime-call (keyword #f "runtime-call"))
(define (str-call? node)
  (let ((f (jolt-get node kw-fn jolt-nil)))
    (and (pmap? node)
         (or (and (equal? (jolt-get node kw-op jolt-nil) (keyword #f "invoke"))
                  (pmap? f)
                  (equal? (jolt-get f kw-ns jolt-nil) "clojure.core")
                  (equal? (jolt-get f kw-name jolt-nil) "str"))
             (equal? (jolt-get node kw-runtime-call jolt-nil) "jolt-str")))))
(define (str-call-metadata node)
  (let ((here (if (str-call? node)
                  (list (cons (jolt-get node kw-pos jolt-nil)
                              (jolt-get node kw-inline-chain jolt-nil)))
                  '())))
    (jolt-invoke3 ir-reduce
                  (lambda (out child) (append out (str-call-metadata child)))
                  here node)))
(evals "(deftype ThrowRender [] Object (toString [_] (throw (ex-info \"render boom\" {}))))")
(define set-trace-frames! (var-deref "jolt.backend-scheme" "set-trace-frames!"))
(set-trace-frames! #t)
(define traced-ir (passed "(def traced-render (fn [] (loop [acc \"\" i 0] (if (< i 1) (recur (str acc (ThrowRender.)) (inc i)) acc))))"))
(define traced-e (emit traced-ir))
(built traced-e)
(gate-check "traced render loop lowers" (gate-sub? traced-e "sb-append!") #t)
(gate-check "every synthesized str call keeps its source position"
            (let ((ms (str-call-metadata traced-ir)))
              (and (pair? ms) (for-all (lambda (m) (pmap? (car m))) ms))) #t)
(gate-check "traced custom renderer throws its original error"
            (evals "(try (traced-render) (catch Exception e (ex-message e)))") "render boom")
(set-trace-frames! #f)

(set-direct-link-flag! #t)
(compiled "(def inline-string-step (fn [acc x] (str acc x)))")
(define inline-ir (passed "(def inline-string-loop (fn [] (loop [acc \"\" i 0] (if (< i 1) (recur (inline-string-step acc \"x\") (inc i)) acc))))"))
(set-direct-link-flag! #f)
(gate-check "inlined string loop lowers" (gate-sub? (emit inline-ir) "sb-append!") #t)
(gate-check "synthesized calls from an inlined str retain pos and inline chain"
            (let ((ms (str-call-metadata inline-ir)))
              (and (pair? ms)
                   (for-all (lambda (m)
                              (and (pmap? (car m))
                                   (pvec? (cdr m))
                                   (positive? (pvec-count (cdr m)))))
                            ms))) #t)

(gate-summary "string-loops")
