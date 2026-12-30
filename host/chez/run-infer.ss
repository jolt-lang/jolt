;; run-infer.ss — inference / success-type-checking gate (jolt.passes.types).
;;
;; The corpus and unit gates compile through run-passes' const-fold-only branch,
;; so the inference walk (jolt.passes.types) runs only under `jolt build --opt` —
;; buildsmoke exercises it on one trivial app and asserts stdout only. This gate
;; drives the pass DIRECTLY: analyze a source string to IR, then call the public
;; checker/driver entry points (check-form, infer-body, the set-*! registries) and
;; assert their observable output (diagnostic counts, collected calls/escapes). It
;; pins the behavior the inference walk's internal state produces, so a refactor of
;; that state is gate-validatable.
;;
;;   chez --script host/chez/run-infer.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
;; Inference fixtures analyze fragments with intentionally-free symbols (foo,
;; bar) — this gate tests TYPE inference, not resolution. Late-bind them like
;; the analyzer's nREPL escape hatch; the corpus/unit gates stay strict.
(jolt-push-thread-bindings
  (jolt-hash-map (jolt-var "clojure.core" "*allow-unresolved-vars*") #t))

(define analyze            (var-deref "jolt.analyzer" "analyze"))
(define check-form         (var-deref "jolt.passes.types" "check-form"))
(define infer-body         (var-deref "jolt.passes.types" "infer-body"))
(define reset-escapes!     (var-deref "jolt.passes.types" "reset-escapes!"))
(define collected-escapes  (var-deref "jolt.passes.types" "collected-escapes"))
(define set-record-shapes! (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-vtypes!        (var-deref "jolt.passes.types" "set-vtypes!"))
(define set-check-mode!    (var-deref "jolt.passes.types" "set-check-mode!"))
(define run-inference      (var-deref "jolt.passes.types" "run-inference"))
(define take-diags!        (var-deref "jolt.passes.types" "take-diags!"))
(define reinfer-def        (var-deref "jolt.passes.types" "reinfer-def"))
(define pr-str             (var-deref "clojure.core" "pr-str"))
;; one compilation-unit context threaded through the pass API (was module-global state).
(define U ((var-deref "jolt.passes.types" "new-unit")))

;; analyze a source string to its IR node (fresh ctx, ns "user", no passes).
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define kw (lambda (n) (keyword #f n)))
;; number of success-type diagnostics check-form produces for src.
(define (diags src strict?) (jolt-count (check-form U (anode src) strict?)))
;; argument count of the :invoke node run-inference hands back — a pattern helper
;; that rebuilds :args must reproduce every argument it was given.
(define (inferred-argc src)
  (jolt-count (jolt-get (run-inference U (anode src)) (keyword #f "args"))))

;; --- core error-domain checking (strict not required) -----------------------
(gate-check "num-op on keyword"        (diags "(+ 1 :k)" #f) 1)
(gate-check "num-op all numbers"       (diags "(+ 1 2)" #f) 0)
(gate-check "count on number"          (diags "(count 5)" #f) 1)
(gate-check "count on vector"          (diags "(count [1 2])" #f) 0)
(gate-check "lenient (:k 5)"           (diags "(:k 5)" #f) 0)
(gate-check "call a number"            (diags "(5 1)" #f) 1)
(gate-check "nested count return type" (diags "(+ 1 (count :k))" #f) 1)

;; --- conditional core return types flow through lexical bindings --------------
(gate-check "keyword result flows through let"
       (diags "(let [x (keyword \"one\")] (+ 1 x))" #f) 1)
(gate-check "keyword result flows through nested let"
       (diags "(let [x (keyword \"one\")] (let [y x] (+ 1 y)))" #f) 1)
(gate-check "keyword input result flows through let"
       (diags "(let [x (keyword :already)] (+ 1 x))" #f) 1)
(gate-check "two-arg keyword result flows through let"
       (diags "(let [x (keyword nil \"one\")] (+ 1 x))" #f) 1)
(gate-check "one-arg keyword nil stays nil"
       (diags "(let [x (keyword nil)] (+ 1 x))" #f) 0)
(gate-check "keyword or number remains ambiguous"
       (diags "(fn [c] (let [x (if c (keyword \"one\") 1)] (+ 1 x)))" #f) 0)

;; --- walk arms thread the type env ------------------------------------------
(gate-check "let binds kw"             (diags "(let [x :k] (+ x 1))" #f) 1)
(gate-check "let binds ok"             (diags "(let [x 1] (+ x 1))" #f) 0)
(gate-check "if then branch error"     (diags "(if true (+ 1 :k) 2)" #f) 1)
(gate-check "do statement error"       (diags "(do (+ 1 :k) 2)" #f) 1)
(gate-check "mapv seeds element type"  (diags "(mapv (fn [x] (+ x 1)) [:a :b])" #f) 1)
(gate-check "mapv ok element type"     (diags "(mapv (fn [x] (+ x 1)) [1 2])" #f) 0)
(gate-check "reduce seeds element"     (diags "(reduce (fn [acc x] (+ acc x)) 0 [:a])" #f) 1)

;; --- the HOF/lookup pattern helpers preserve every argument ------------------
;; Each helper rebuilds :args from the operands it inferred. map/mapv/mapcat take
;; one collection PER fn parameter, so a helper that rebuilds a fixed [f coll]
;; pair silently drops the extra collections: the emitted (jolt-map f c1) then
;; hands the 2-ary closure one element and Chez raises an arity error. These rows
;; run the same walk `jolt build` does in release/--opt mode (the corpus and unit
;; gates compile through the const-fold-only branch and never reach it).
(gate-check "map keeps one coll"       (inferred-argc "(map (fn [x] x) [1 2])") 2)
(gate-check "map keeps two colls"      (inferred-argc "(map (fn [x y] x) [1 2] [3 4])") 3)
(gate-check "map keeps three colls"    (inferred-argc "(map (fn [x y z] x) [1] [2] [3])") 4)
(gate-check "mapv keeps two colls"     (inferred-argc "(mapv (fn [x y] x) [1 2] [3 4])") 3)
(gate-check "mapcat keeps two colls"   (inferred-argc "(mapcat (fn [x y] [x]) [1 2] [3 4])") 3)
;; over-arity calls to the fixed-shape helpers fall through to the generic call
;; path rather than being silently truncated to the shape the helper knows.
(gate-check "reduce keeps init + coll" (inferred-argc "(reduce (fn [a x] a) 0 [1 2])") 3)
(gate-check "over-arity reduce intact" (inferred-argc "(reduce (fn [a x] a) 0 [1 2] [3 4])") 4)
(gate-check "get keeps default"        (inferred-argc "(get {:k 1} :k 0)") 3)
(gate-check "over-arity get intact"    (inferred-argc "(get {:k 1} :k 0 :extra)") 4)

;; --- strict user-function domains (checking-box / diag-memo / user-sig) ------
(gate-check "user wrong arg type"      (diags "(do (defn f [x] (+ x 1)) (f :k))" #t) 1)
(gate-check "user wrong arity"         (diags "(do (defn g [x] x) (g 1 2))" #t) 1)
(gate-check "user call ok"             (diags "(do (defn h [x] (+ x 1)) (h 3))" #t) 0)
(gate-check "user domains off w/o strict" (diags "(do (defn f [x] (+ x 1)) (f :k))" #f) 0)
;; recursive user fn terminates (cycle guard) and still flags the bad arg
(gate-check "user recursive terminates"
       (diags "(do (defn rf [x] (+ x (rf x))) (rf :k))" #t) 1)

;; --- infer-body collects calls + escapes ------------------------------------
(reset-escapes! U)
(let ((r (infer-body U (anode "(do (foo 1) (bar 2) (map inc [1]))") (jolt-hash-map))))
  (gate-check "infer-body calls" (jolt-count (jolt-nth r 2)) 3)        ; foo, bar, map
  (gate-check "infer-body escapes" (jolt-count (collected-escapes U)) 1)) ; inc (value position)

;; --- the walk descends through EVERY node, including ops it has no arm for --
;; `infer`'s per-op cond ends in a fallback. Answering :any there is right — the
;; pass has no opinion about such a node's type — but the fallback must still walk
;; the node's children, or nothing inside is annotated and every record read and
;; numeric op in the subtree quietly falls back to the generic path.
;;
;; That is not hypothetical. The inline pass wraps a spliced body in :coerce to
;; carry a callee's ^double/^long return coercion, :coerce had no arm, and so every
;; inlined copy of a return-hinted fn came out untyped: its field reads emitted
;; jolt-get instead of a slot read and its arithmetic the generic ops, which made
;; declaring a return type roughly halve the speed of the fn's inlined copies.
;;
;; Collected calls are the probe: a call inside the node is seen only if the walk
;; reached it. One case for :coerce (which has an arm now) and one for an op that
;; has none and carries a child, so the fallback itself is pinned.
;; :coerce has an arm of its own, so what it must be pinned on is the TYPE it
;; answers, not the walk — the fallback below would walk it either way. The arm is
;; what lets a spliced ^double body's RESULT type as a double for the code around
;; it rather than degrading to :any.
(let ((coerce-node (var-deref "jolt.ir" "coerce-node")))
  (reset-escapes! U)
  (let ((r (infer-body U (coerce-node (kw "double") (anode "(foo 1)")) (jolt-hash-map))))
    (gate-check "infer walks through :coerce" (jolt-count (jolt-nth r 2)) 1)
    (gate-check "a :coerce :double types as :double" (jolt-nth r 0) (kw "double"))))
(reset-escapes! U)
(let* ((unhandled (jolt-hash-map (kw "op") (kw "set-var")
                                 (kw "the-var") (jolt-hash-map (kw "op") (kw "the-var")
                                                               (kw "ns") "user" (kw "name") "sink")
                                 (kw "val") (anode "(foo 1)")))
       (r (infer-body U unhandled (jolt-hash-map))))
  (gate-check "infer walks through an op with no arm" (jolt-count (jolt-nth r 2)) 1))

;; --- the record-shapes registry feeds call-result types --------------------
;; without shapes a (->P …) call result is :any (accepted); with the registry it
;; types as a struct, so an arithmetic op over it is provably not-a-number.
(gate-check "ctor result :any w/o shapes" (diags "(+ (->P 1) 1)" #f) 0)
(set-record-shapes! U
  (jolt-hash-map "user/->P"
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "x"))
                                (keyword #f "tags")   (jolt-vector jolt-nil)
                                (keyword #f "type")   "user.P"
                                (keyword #f "record") #t)))
(gate-check "ctor result struct w/ shapes" (diags "(+ (->P 1) 1)" #f) 1)
(set-record-shapes! U (jolt-hash-map))

;; --- reinfer-def honors check-mode -----------------------------------------
;; When check-mode is on and a def is reinferred with WP seeds, the diagnostics
;; must be reported (they were silently lost before the fix).
(set-check-mode! U #t #f)
(let* ((node (anode "(defn f [x] (+ x :k))"))
       (ptmap (jolt-hash-map "x" (keyword #f "any"))))
  (reinfer-def U node ptmap)
  (gate-check "reinfer-def check-mode reports diags" (jolt-count (take-diags! U)) 1)
  (gate-check "reinfer-def diags drained after take" (jolt-count (take-diags! U)) 0))
(set-check-mode! U #f #f)
(let* ((node (anode "(defn f [x] (+ x :k))"))
       (ptmap (jolt-hash-map "x" (keyword #f "any"))))
  (reinfer-def U node ptmap)
  (gate-check "reinfer-def no diags when check-mode off" (jolt-count (take-diags! U)) 0))

;; --- the opt-path checker: run-inference emits, take-diags! drains -----------
;; (set-check-mode! on strict?) arms checking during the next run-inference; the
;; diagnostics are stashed for take-diags! to drain once.
(set-check-mode! U #t #f)
(run-inference U (anode "(+ 1 :k)"))
(gate-check "take-diags drains run-inference" (jolt-count (take-diags! U)) 1)
(gate-check "take-diags re-drained empty"     (jolt-count (take-diags! U)) 0)
(set-check-mode! U #f #f)
(run-inference U (anode "(+ 1 :k)"))
(gate-check "no diags when check-mode off"    (jolt-count (take-diags! U)) 0)

;; --- pred-on folds nil?/some? on a provably-nil operand ----------------------
;; A nil const initializer types as :nil, and :nil reaches pred-on's case table
;; (it slips past :any/:truthy/nilable?/union?). nil? must fold true, some? and
;; every type predicate false — the case table used to fold them the other way
;; because it assumed every concrete type is non-nil. These rows fail pre-remint
;; (the baked seed still has the old case table) and pass once the seed is reminted.
;; The third argument answers whether a struct's type tag is a defrecord; no
;; struct reaches it here.
(let* ((pred-on0 (var-deref "jolt.passes.types" "pred-on"))
       (pred-on (lambda (p t) (pred-on0 p t (lambda (tag) #f))))
       (t-nil (keyword #f "nil")))
  (gate-check "nil? on :nil folds true"      (pred-on "nil?"    t-nil) #t)
  (gate-check "some? on :nil folds false"    (pred-on "some?"   t-nil) #f)
  (gate-check "number? on :nil folds false"  (pred-on "number?" t-nil) #f)
  (gate-check "record? on :nil folds false"  (pred-on "record?" t-nil) #f)
  (gate-check "seq? on :nil folds false"     (pred-on "seq?"    t-nil) #f))

;; --- loop/fn-self bindings shadow in the inference tenv ----------------------
;; A loop var (or a (fn f [] …) self-name) that rebinds a record-typed outer
;; local must NOT keep the outer type — without shadowing (+ p 1) over the loop
;; body reports a num-op-on-record diag, and under --opt a bare slot read
;; miscompiles and crashes. With shadowing the rebound name is :any -> no diag.
;; The positive row confirms record typing outside the shadow is unchanged.
(set-record-shapes! U
  (jolt-hash-map "user/->P"
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "x"))
                                (keyword #f "tags")   (jolt-vector jolt-nil)
                                (keyword #f "type")   "user.P"
                                (keyword #f "record") #t)))
(gate-check "record local still num-op diag (unshadowed)"
       (diags "(let [p (->P 1.0 2.0)] (+ p 1))" #f) 1)
;; (the loop's p is a number: a leaked outer record type would be the diag. A
;; vector init is no longer a clean control -- the loop var is typed now, and
;; (+ [3 4] 1) is a genuine diag.)
(gate-check "loop var shadows record local (no diag)"
       (diags "(let [p (->P 1.0 2.0)] (loop [p 3] (+ p 1)))" #f) 0)
(gate-check "fn self-name shadows record local (no diag)"
       (diags "(let [f (->P 1.0 2.0)] ((fn f [] (+ f 1))))" #f) 0)
;; A loop var is the JOIN of its init and every recur that targets the loop: a
;; record every recur passes stays that record (so (+ p 1) is the record diag),
;; and one recur passing something else widens it (no diag).
(gate-check "loop var that stays a record is typed (diag)"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (recur (->P 2.0 3.0) (inc i)) (+ p 1)))" #f) 1)
(gate-check "loop var a recur widens is not (no diag)"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (recur [i] (inc i)) (+ p 1)))" #f) 0)
(gate-check "a recur in a nested loop does not feed the outer one"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (do (loop [p [1] j 0] (if (< j 1) (recur [2] (inc j)) p)) (recur (->P 2.0 3.0) (inc i))) (+ p 1)))" #f) 1)
(gate-check "a recur in a nested fn does not feed the outer loop"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (do ((fn [p] (if p (recur nil) p)) 1) (recur (->P 2.0 3.0) (inc i))) (+ p 1)))" #f) 1)
;; Loop inits bind in order, as let's do: q's init reads the loop's p, not an
;; outer p. Inferring every init in the outer env typed it from the wrong local.
(gate-check "a loop init sees the earlier loop binding"
       (diags "(let [p 1] (loop [p (->P 1.0 2.0) q (+ p 1)] q))" #f) 1)
;; --- case-based narrowing (jolt-3h7.1): a type test types the local it tests
;; in the guarded branch, and every conjunct of an and-chain does.
(define (ret-of s)
  (jolt-nth (infer-body U (anode (string-append "(let [x (first q) y (second q)] " s ")")) (jolt-hash-map)) 0))
(gate-check "local identity returns a number at a number call" (ret-of "(let [id (fn [x] x)] (id 1))") (kw "num"))
(gate-check "local identity returns a string at a string call" (ret-of "(let [id (fn [x] x)] (id \"s\"))") (kw "str"))
(gate-check "local identity is polymorphic across calls"
       (diags "(let [id (fn [x] x)] (do (id 1) (id \"s\") (id :k)))" #f) 0)
(gate-check "local numeric fn rejects a keyword argument"
       (diags "(let [f (fn [x] (+ x 1))] (f :k))" #f) 1)
(let ((ds (check-form U (anode "(let [f (fn [x] (+ x 1))] (f :k))") #f)))
  (gate-check "local rejection keeps the local-call operation"
         (jolt-get (jolt-nth ds 0) (kw "op")) (kw "local-call"))
  (gate-check "local rejection keeps local-function wording"
         (gate-sub? (jolt-get (jolt-nth ds 0) (kw "msg")) "local function") #t))
(gate-check "local numeric fn accepts an unknown argument"
       (diags "(fn [x] (let [f (fn [y] (+ y 1))] (f x)))" #f) 0)
(gate-check "unresolved number predicate does not fold"
       (gate-sub? (pr-str (ret-of "(let [f (fn [x] (if (number? x) x :bad))] (f 1))")) ":union") #t)
(gate-check "unresolved string predicate does not fold"
       (gate-sub? (pr-str (ret-of "(let [f (fn [x] (if (string? x) x :bad))] (f \"s\"))")) ":union") #t)
(gate-check "unresolved keyword predicate does not fold"
       (gate-sub? (pr-str (ret-of "(let [f (fn [x] (if (keyword? x) x 0))] (f :k))")) ":union") #t)
(gate-check "unresolved nil predicate does not fold"
       (gate-sub? (pr-str (ret-of "(let [f (fn [x] (if (nil? x) :nil-branch 0))] (f nil))")) ":union") #t)
(gate-check "unresolved some predicate does not fold"
       (gate-sub? (pr-str (ret-of "(let [f (fn [x] (if (some? x) 0 :nil-branch))] (f nil))")) ":union") #t)
(gate-check "conditional numeric path accepts a valid constant branch"
       (diags "(let [f (fn [x c] (if c 0 (+ x 1)))] (f \"s\" true))" #f) 0)
(gate-check "type guarded numeric path accepts a valid call"
       (diags "(let [f (fn [x] (if (string? x) 0 (+ x 1)))] (f \"s\"))" #f) 0)
(gate-check "negative predicate narrows a union"
       (ret-of "(let [x (if c 1 \"s\")] (if (string? x) 0 x))") (kw "num"))
(gate-check "negative predicate exposes a definite error"
       (diags "(fn [c] (let [x (if c 1 (if d \"s\" :k))] (if (number? x) 0 (+ x 1))))" #f) 1)
(gate-check "not narrows by the inverse predicate"
       (ret-of "(let [x (if c 1 \"s\")] (if (not (string? x)) x 0))") (kw "num"))
(gate-check "not dead branch does not report an error"
       (diags "(let [x \"s\"] (if (not (string? x)) (+ x 1) 0))" #f) 0)
(gate-check "false or subtracts both alternatives"
       (ret-of "(let [x (if c :k (if d \"s\" 1))] (if (or (string? x) (keyword? x)) 0 x))") (kw "num"))
(gate-check "true and keeps positive narrowing"
       (ret-of "(let [x (if c 1 \"s\")] (if (and (number? x) (pos? x)) x 0))") (kw "num"))
(gate-check "false and stays ambiguous"
       (diags "(fn [c] (let [x (if c 1 \"s\")] (if (and (number? x) (pos? x)) 0 (+ x 1))))" #f) 0)
(gate-check "keyword nil returns nil type" (ret-of "(keyword nil)") (kw "nil"))
(gate-check "string? narrows the then-branch" (ret-of "(if (string? x) x \"\")") (kw "str"))
(gate-check "keyword? narrows the then-branch" (ret-of "(if (keyword? x) x :k)") (kw "kw"))
(gate-check "number? narrows the then-branch" (ret-of "(if (number? x) x 0)") (kw "num"))
(gate-check "double? narrows to :double" (ret-of "(if (double? x) (* x x) 0.0)") (kw "double"))
(gate-check "an and-chain narrows each conjunct" (ret-of "(if (and (double? x) (double? y)) (+ x y) 0.0)") (kw "double"))
(gate-check "float? narrows nothing" (ret-of "(if (float? x) x 0.0)") (kw "any"))
(gate-check "the else branch is not narrowed" (ret-of "(if (string? x) \"\" x)") (kw "any"))
;; A 1-arg + * min max answers its argument, number or not ((+ nil) is nil, as on
;; the JVM): typing it :num folded (nil? y) over y = (+ x) to false in a build.
(gate-check "(+ x) has x's type, not :num" (ret-of "(+ x)") (kw "any"))
(gate-check "(min x) has x's type" (ret-of "(min x)") (kw "any"))
(gate-check "(+ x 1) is still a number" (ret-of "(+ x 1)") (kw "num"))
(gate-check "(+ s) over a proven string keeps :str" (ret-of "(let [s (str x)] (+ s))") (kw "str"))
(gate-check "a 1-arg min of a string is no checker error" (diags "(min \"s\")" #t) 0)
(gate-check "a 2-arg min of a string still is" (diags "(min \"s\" 1)" #t) 1)

;; --- diagnostic levels: :error only for a call that can never succeed ----------
;; "e/w/l" counts of :error / :warn / :lint diagnostics check-form gives src.
(define (lv src)
  (let ((ds (check-form U (anode src) #f)))
    (let loop ((i 0) (e 0) (w 0) (l 0))
      (if (= i (jolt-count ds))
          (format "~a/~a/~a" e w l)
          (let ((k (jolt-get (jolt-nth ds i) (kw "level") jolt-nil)))
            (loop (+ i 1) (if (eq? k (kw "error")) (+ e 1) e)
                  (if (eq? k (kw "warn")) (+ w 1) w) (if (eq? k (kw "lint")) (+ l 1) l)))))))
(gate-check "literal string to + is an error"     (lv "(+ \"s\" 1)") "1/0/0")
(gate-check "count of a keyword is an error"      (lv "(count :a)") "1/0/0")
(gate-check "calling a string is an error"        (lv "(\"s\" 1)") "1/0/0")
(gate-check "error inside a never-called fn"      (lv "(fn [] (inc :k))") "1/0/0")
(gate-check "narrowed by string? then + is an error" (lv "(fn [x] (if (string? x) (+ x 1) 0))") "1/0/0")
(gate-check "the else branch is not narrowed"     (lv "(fn [x] (if (string? x) 0 (+ x 1)))") "0/0/0")
(gate-check "inside a catching try it warns"      (lv "(try (count :a) (catch Exception e :x))") "0/1/0")
(gate-check "a try without catch still errors"    (lv "(try (count :a) (finally 1))") "1/0/0")
(gate-check "thrown? style assertion warns"       (lv "(try (+ \"s\" 1) (catch ClassCastException e true))") "0/1/0")
(gate-check "a ^String hint only warns"           (lv "(fn [^String s] (+ s 1))") "0/1/0")
(gate-check "min beside a maybe-NaN number warns" (lv "(fn [x] (min x \"s\"))") "0/1/0")
(gate-check "min beside a literal number errors"  (lv "(min \"s\" 1)") "1/0/0")
(gate-check "min beside a literal NaN warns"      (lv "(min \"s\" ##NaN)") "0/1/0")
(gate-check "a var's value proves nothing"        (lv "(do (def v \"s\") (+ v 1))") "0/0/0")
(gate-check "a loop local recur rebinds is no error"
            (lv "(loop [x \"a\" i 0] (if (< i 1) (recur 1 (inc i)) (+ x 1)))") "0/0/0")
(gate-check "a dead hint is lint only"            (lv "(fn [^short n] n)") "0/0/1")

(set-record-shapes! U (jolt-hash-map))

;; A union member is not filtered by a passing test: :num may be a double, so
;; (double? x) on num-or-string narrows x to :double, not to nothing, and the
;; number? under it is true, never folded false.
(define (folded-consts src)
  (let ((s (pr-str (run-inference U (anode src)))))
    (list (gate-sub? s ":val false") (gate-sub? s ":val true"))))
(gate-check "a passing double? on a num union keeps the value a number"
       (folded-consts "(fn [c a] (let [x (if c (/ a 2) \"s\")] (if (double? x) (number? x) :no)))")
       '(#f #t))
;; A requirement is only what every run of the body hands a numeric op: not one
;; a catch handles, a branch guards or a closure defers.
(gate-check "a local fn that catches its own throw is not reported"
       (diags "(let [f (fn [x] (try (inc x) (catch Exception _ 0)))] (f \"s\"))" #f) 0)
(gate-check "a local fn whose op is guarded is not reported"
       (diags "(let [f (fn [x] (if (number? x) (inc x) 0))] (f \"s\"))" #f) 0)
(gate-check "a local fn whose op is in a closure is not reported"
       (diags "(let [f (fn [x] (fn [] (inc x)))] (f \"s\"))" #f) 0)
(gate-check "a local fn that always rejects its argument is reported"
       (diags "(let [f (fn [x] (inc x))] (f \"s\"))" #f) 1)

;; ...nor what a closure handed to a HOF does, run once per element, nor what
;; follows a throw, nor an op on a param the body has rebound.
(gate-check "a local fn whose op a lazy map defers is not reported"
       (diags "(let [f (fn [x] (map (fn [_] (inc x)) [1]))] (f \"s\"))" #f) 0)
(gate-check "a local fn whose op a reduce over nothing skips is not reported"
       (diags "(let [f (fn [x] (reduce (fn [a _] (+ a x)) 0 []))] (f \"s\"))" #f) 0)
(gate-check "a local fn that throws first is not reported"
       (diags "(let [f (fn [x] (do (throw (ex-info \"no\" {})) (inc x)))] (f \"s\"))" #f) 0)
(gate-check "a closure's own name is not the outer fn it shadows"
       (diags "(let [g (fn [x] (+ x 1))] (g 0) (mapv (fn g [x] (if (string? x) 1 (g \"a\"))) [1]))" #f) 0)

;; A closure's param takes its element or accumulator type only while the body
;; leaves it alone.
(gate-check "an element a recur rebinds is not the vector's"
       (folded-consts "(mapv (fn [x] (if (string? x) 1 (recur (str x)))) [1.5 2.5])") '(#f #f))
(gate-check "...nor one the closure's own name rebinds"
       (folded-consts "(mapv (fn g [x] (if (string? x) 1 (g (str x)))) [1.5 2.5])") '(#f #f))
(gate-check "...nor one its own name, as a value, may"
       (folded-consts "(mapv (fn g [x] (if (string? x) 1 (run! g [(str x)]))) [1.5 2.5])") '(#f #f))
(gate-check "one passed on unchanged still is"
       (folded-consts "(mapv (fn [x k] (if (string? x) 1 (recur x k))) [1.5 2.5] [1 2])") '(#t #f))

;; and/or read as the macro wrote them: the second part's temp is not a local of
;; the same name outside.
(gate-check "a test of an and's own temp says nothing of an outer local"
       (lv "(fn [x y] (if (let [x y] (if x (string? x) x)) (+ x 1) 0))") "0/0/0")
(gate-check "...nor does one of an or's"
       (lv "(fn [x y] (if (let [x y] (if x x (not (string? x)))) 0 (+ x 1)))") "0/0/0")
(gate-check "a test before the temp is bound still does"
       (lv "(fn [x y] (if (and (string? x) y) (+ x 1) 0))") "1/0/0")

;; --- code that never answers ---------------------------------------------------
(define (same-type? a b) (jolt-truthy? (jolt= (ret-of a) (ret-of b))))
;; A throw and a recur answer nothing, so they say nothing about the type of the
;; if, do or let around them: what is left is what the value can be.
(gate-check "an arm that throws leaves the other arm's type"
       (ret-of "(if x 1 (throw y))") (kw "num"))
(gate-check "...whichever arm it is" (ret-of "(if x (throw y) \"s\")") (kw "str"))
(gate-check "...through a do and a let"
       (ret-of "(if x 1 (do (prn y) (let [e (ex-info \"m\" {})] (throw e))))") (kw "num"))
(gate-check "a throw has the type of nothing" (ret-of "(throw x)") (kw "throws"))
(gate-check "what follows a throw is never the value" (ret-of "(do (throw x) 1)") (kw "throws"))
(gate-check "a call whose argument throws never answers"
       (ret-of "(if x (inc (throw y)) \"s\")") (kw "str"))
(gate-check "a collection literal holding a throw never exists"
       (same-type? "(if x [1 (throw y)] {:a 1})" "{:a 1}") #t)
(gate-check "a case with no default has its clauses' type"
       (ret-of "(case x :a 1.5 :b 2.5)") (kw "double"))
(gate-check "a loop answers what its exits answer"
       (ret-of "(loop [i 0] (if (< i 3) (recur (inc i)) \"done\"))") (kw "str"))
(gate-check "a loop var's type reaches the loop's answer"
       (ret-of "(loop [a 1.5 i 0] (if (< i 3) (recur (* a 2.0) (inc i)) a))") (kw "double"))
(gate-check "...widened by every recur"
       (ret-of "(loop [a 1.5 i 0] (if (< i 3) (recur (inc i) (inc i)) a))") (kw "num"))
(gate-check "a loop with no exit never answers"
       (ret-of "(if x (loop [] (recur)) 1)") (kw "num"))
(gate-check "a nested loop's answer types the outer loop's var"
       (ret-of "(loop [a 0.0 i 0] (if (< i 3) (recur (loop [b a j 0] (if (< j 3) (recur (+ b 1.0) (inc j)) b)) (inc i)) a))")
       (kw "double"))
(gate-check "...and widens it when the inner loop widens"
       (ret-of "(loop [a 0.0 i 0] (if (< i 3) (recur (loop [b a j 0] (if (< j 3) (recur j (inc j)) b)) (inc i)) a))")
       (kw "num"))
(gate-check "a reduce inside a loop types the loop's var"
       (ret-of "(loop [a 0.0 i 0] (if (< i 3) (recur (reduce (fn [s v] (+ s 1.5)) a x) (inc i)) a))")
       (kw "double"))
(gate-check "a loop inside a reduce types the accumulator"
       (ret-of "(reduce (fn [s v] (loop [t s j 0] (if (< j 3) (recur (* t 2.0) (inc j)) t))) 1.5 x)")
       (kw "double"))
(gate-check "a try answers its body's value" (ret-of "(try 1 (finally x))") (kw "num"))
(gate-check "...or its catch's" (ret-of "(try 1 (catch Exception e 2))") (kw "num"))
(gate-check "...the catch alone when the body always throws"
       (ret-of "(try (throw x) (catch Exception e \"s\"))") (kw "str"))
(gate-check "a vector grown from an empty one holds what was put in it"
       (same-type? "(loop [v [] i 0] (if (< i 3) (recur (conj v 1.5) (inc i)) v))" "[1.5]") #t)
(gate-check "a mapv whose fn throws for some elements keeps the others' type"
       (same-type? "(mapv (fn [e] (if e 1.5 (throw e))) x)" "[1.5]") #t)
(gate-check "a wrong use of a value beside a throw is an error"
       (lv "(fn [c] (inc (if c \"a\" (throw (ex-info \"x\" {})))))") "1/0/0")
(gate-check "...of a loop's answer" (lv "(inc (loop [i 0] (if (< i 3) (recur (inc i)) \"done\")))") "1/0/0")
(gate-check "...of a try's" (lv "(inc (try \"a\" (finally nil)))") "1/0/0")
(gate-check "...of a case's" (lv "(fn [k] (inc (case k :a \"a\" :b \"b\")))") "1/0/0")
(gate-check "an argument that throws is no wrong argument" (lv "(inc (throw (ex-info \"x\" {})))") "0/0/0")
(gate-check "a loop that never ends is no wrong argument" (lv "(fn [] (inc (loop [] (recur))))") "0/0/0")
(gate-check "a loop var's error is reported once, after the types settle"
       (lv "(loop [a \"s\" i 0] (if (< i 3) (recur a (inc i)) (loop [b a] (inc b))))") "1/0/0")
(gate-check "...and not at all when a later recur widens the var"
       (lv "(loop [a \"s\" i 0] (if (< i 3) (recur i (inc i)) (loop [b a] (inc b))))") "0/0/0")

(gate-summary "infer")
