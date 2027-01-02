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
(define run-inference      (var-deref "jolt.passes.types" "run-inference"))
(define pr-str             (var-deref "clojure.core" "pr-str"))
;; one compilation-unit context threaded through the pass API (was module-global state).
(define U ((var-deref "jolt.passes.types" "new-unit")))

;; analyze a source string to its IR node (fresh ctx, ns "user", no passes).
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define kw (lambda (n) (keyword #f n)))
;; number of success-type diagnostics check-form produces for src.
(define (diags src) (jolt-count (check-form U (anode src))))
;; argument count of the :invoke node run-inference hands back — a pattern helper
;; that rebuilds :args must reproduce every argument it was given.
(define (inferred-argc src)
  (jolt-count (jolt-get (run-inference U (anode src)) (keyword #f "args"))))

;; --- core error-domain checking ---------------------------------------------
(gate-check "num-op on keyword"        (diags "(+ 1 :k)") 1)
(gate-check "num-op all numbers"       (diags "(+ 1 2)") 0)
(gate-check "count on number"          (diags "(count 5)") 1)
(gate-check "count on vector"          (diags "(count [1 2])") 0)
(gate-check "lenient (:k 5)"           (diags "(:k 5)") 0)
(gate-check "call a number"            (diags "(5 1)") 1)
(gate-check "nested count return type" (diags "(+ 1 (count :k))") 1)

;; --- conditional core return types flow through lexical bindings --------------
(gate-check "keyword result flows through let"
       (diags "(let [x (keyword \"one\")] (+ 1 x))") 1)
(gate-check "keyword result flows through nested let"
       (diags "(let [x (keyword \"one\")] (let [y x] (+ 1 y)))") 1)
(gate-check "keyword input result flows through let"
       (diags "(let [x (keyword :already)] (+ 1 x))") 1)
(gate-check "two-arg keyword result flows through let"
       (diags "(let [x (keyword nil \"one\")] (+ 1 x))") 1)
(gate-check "one-arg keyword nil stays nil"
       (diags "(let [x (keyword nil)] (+ 1 x))") 1)
(gate-check "keyword or number remains ambiguous"
       (diags "(fn [c] (let [x (if c (keyword \"one\") 1)] (+ 1 x)))") 0)

;; --- walk arms thread the type env ------------------------------------------
(gate-check "let binds kw"             (diags "(let [x :k] (+ x 1))") 1)
(gate-check "let binds ok"             (diags "(let [x 1] (+ x 1))") 0)
(gate-check "if then branch error"     (diags "(if true (+ 1 :k) 2)") 1)
(gate-check "do statement error"       (diags "(do (+ 1 :k) 2)") 1)
(gate-check "mapv seeds element type"  (diags "(mapv (fn [x] (+ x 1)) [:a :b])") 1)
(gate-check "mapv ok element type"     (diags "(mapv (fn [x] (+ x 1)) [1 2])") 0)
(gate-check "reduce seeds element"     (diags "(reduce (fn [acc x] (+ acc x)) 0 [:a])") 1)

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

;; A form checked by itself goes by nothing that a var of the program holds: what a
;; program's definitions say of its calls is `make callcheck`'s.
(gate-check "a var's fn is not looked into" (diags "(do (defn f [x] (+ x 1)) (f :k) (f 1 2))") 0)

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
(gate-check "ctor result :any w/o shapes" (diags "(+ (->P 1) 1)") 0)
(set-record-shapes! U
  (jolt-hash-map "user/->P"
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "x"))
                                (keyword #f "tags")   (jolt-vector jolt-nil)
                                (keyword #f "type")   "user.P"
                                (keyword #f "record") #t)))
(gate-check "ctor result struct w/ shapes" (diags "(+ (->P 1) 1)") 1)
;; A local holding a record is marked :struct, by which a lookup and an edit chain
;; (jolt.passes.edit-chains) skip the test that it is a map. One holding a deftype
;; instance is not: its own methods answer assoc and get.
(let ((marked? (lambda (ctor)
                 (let ((n (run-inference U (anode (string-append "(let [p (" ctor " 1)] (assoc p :a 1))")))))
                   (jolt=2 (kw "struct") (jolt-get (jolt-nth (jolt-get (jolt-get n (kw "body")) (kw "args")) 0) (kw "hint")))))))
  (set-record-shapes! U
    (jolt-assoc (chez-record-shapes-map)
      "user/->P" (jolt-hash-map (kw "fields") (jolt-vector (kw "x")) (kw "tags") (jolt-vector jolt-nil)
                                (kw "type") "user.P" (kw "record") #t)
      "user/->T" (jolt-hash-map (kw "fields") (jolt-vector (kw "x")) (kw "tags") (jolt-vector jolt-nil)
                                (kw "type") "user.T")))
  (gate-check "a record local is a struct" (marked? "->P") #t)
  (gate-check "...and a deftype local is none" (marked? "->T") #f))
(set-record-shapes! U (jolt-hash-map))

;; --- pred-on folds a predicate the operand's type settles --------------------
;; A nil const initializer types as :nil: nil? must fold true, some? and every type
;; predicate false.
(let* ((pred-on (var-deref "jolt.passes.types" "pred-on"))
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
                 (jolt-hash-map (keyword #f "fields") (jolt-vector (keyword #f "x") (keyword #f "y"))
                                (keyword #f "tags")   (jolt-vector jolt-nil jolt-nil)
                                (keyword #f "type")   "user.P"
                                (keyword #f "record") #t)))
(gate-check "record local still num-op diag (unshadowed)"
       (diags "(let [p (->P 1.0 2.0)] (+ p 1))") 1)
;; (the loop's p is a number: a leaked outer record type would be the diag. A
;; vector init is no longer a clean control -- the loop var is typed now, and
;; (+ [3 4] 1) is a genuine diag.)
(gate-check "loop var shadows record local (no diag)"
       (diags "(let [p (->P 1.0 2.0)] (loop [p 3] (+ p 1)))") 0)
(gate-check "a fn's own name shadows a record local"
       (gate-sub? (jolt-get (jolt-nth (check-form U (anode "(let [f (->P 1.0 2.0)] ((fn f [] (+ f 1))))")) 0) (kw "msg"))
                  "argument 1 (`f`) is a function")
       #t)
;; A loop var is the JOIN of its init and every recur that targets the loop: a
;; record every recur passes stays that record (so (+ p 1) is the record diag),
;; and one recur passing something else widens it (no diag).
(gate-check "loop var that stays a record is typed (diag)"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (recur (->P 2.0 3.0) (inc i)) (+ p 1)))") 1)
(gate-check "loop var a recur widens to a number is not (no diag)"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (recur i (inc i)) (+ p 1)))") 0)
(gate-check "...and one that is a record or a vector is no number either way (diag)"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (recur [i] (inc i)) (+ p 1)))") 1)
(gate-check "a recur in a nested loop does not feed the outer one"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (do (loop [p [1] j 0] (if (< j 1) (recur [2] (inc j)) p)) (recur (->P 2.0 3.0) (inc i))) (+ p 1)))") 1)
(gate-check "a recur in a nested fn does not feed the outer loop"
       (diags "(loop [p (->P 1.0 2.0) i 0] (if (< i 3) (do ((fn [p] (if p (recur nil) p)) 1) (recur (->P 2.0 3.0) (inc i))) (+ p 1)))") 1)
;; Loop inits bind in order, as let's do: q's init reads the loop's p, not an
;; outer p. Inferring every init in the outer env typed it from the wrong local.
(gate-check "a loop init sees the earlier loop binding"
       (diags "(let [p 1] (loop [p (->P 1.0 2.0) q (+ p 1)] q))") 1)
;; --- case-based narrowing (jolt-3h7.1): a type test types the local it tests
;; in the guarded branch, and every conjunct of an and-chain does.
(define (ret-of s)
  (jolt-nth (infer-body U (anode (string-append "(let [x (first q) y (second q)] " s ")")) (jolt-hash-map)) 0))
(define (same-type? a b) (jolt-truthy? (jolt= (ret-of a) (ret-of b))))
(gate-check "local identity returns a number at a number call" (ret-of "(let [id (fn [x] x)] (id 1))") (kw "num"))
(gate-check "local identity returns a string at a string call" (ret-of "(let [id (fn [x] x)] (id \"s\"))") (kw "str"))
(gate-check "local identity is polymorphic across calls"
       (diags "(let [id (fn [x] x)] (do (id 1) (id \"s\") (id :k)))") 0)
(gate-check "local numeric fn rejects a keyword argument"
       (diags "(let [f (fn [x] (+ x 1))] (f :k))") 1)
(let ((ds (check-form U (anode "(let [f (fn [x] (+ x 1))] (f :k))"))))
  (gate-check "...naming the local" (jolt-get (jolt-nth ds 0) (kw "op")) "f")
  (gate-check "...and what it does with the argument" (jolt-get (jolt-nth ds 0) (kw "msg"))
         "`f` requires a number (line 1 passes it to `+`), but argument 1 (:k) is a keyword, so this call always throws"))
(gate-check "local numeric fn accepts an unknown argument"
       (diags "(fn [x] (let [f (fn [y] (+ y 1))] (f x)))") 0)
(gate-check "unresolved number predicate does not fold"
       (same-type? "(let [f (fn [x] (if (number? x) x :bad))] (f 1))" "(if x 1 :bad)") #t)
(gate-check "unresolved string predicate does not fold"
       (same-type? "(let [f (fn [x] (if (string? x) x :bad))] (f \"s\"))" "(if x \"s\" :bad)") #t)
(gate-check "unresolved keyword predicate does not fold"
       (same-type? "(let [f (fn [x] (if (keyword? x) x 0))] (f :k))" "(if x :k 0)") #t)
(gate-check "unresolved nil predicate does not fold"
       (same-type? "(let [f (fn [x] (if (nil? x) :nil-branch 0))] (f nil))" "(if x :k 0)") #t)
(gate-check "unresolved some predicate does not fold"
       (same-type? "(let [f (fn [x] (if (some? x) 0 :nil-branch))] (f nil))" "(if x :k 0)") #t)
(gate-check "conditional numeric path accepts a valid constant branch"
       (diags "(let [f (fn [x c] (if c 0 (+ x 1)))] (f \"s\" true))") 0)
(gate-check "type guarded numeric path accepts a valid call"
       (diags "(let [f (fn [x] (if (string? x) 0 (+ x 1)))] (f \"s\"))") 0)
(gate-check "negative predicate narrows a union"
       (ret-of "(let [x (if c 1 \"s\")] (if (string? x) 0 x))") (kw "num"))
(gate-check "negative predicate exposes a definite error"
       (diags "(fn [c] (let [x (if c 1 (if d \"s\" :k))] (if (number? x) 0 (+ x 1))))") 1)
(gate-check "not narrows by the inverse predicate"
       (ret-of "(let [x (if c 1 \"s\")] (if (not (string? x)) x 0))") (kw "num"))
(gate-check "not dead branch does not report an error"
       (diags "(let [x \"s\"] (if (not (string? x)) (+ x 1) 0))") 0)
(gate-check "false or subtracts both alternatives"
       (ret-of "(let [x (if c :k (if d \"s\" 1))] (if (or (string? x) (keyword? x)) 0 x))") (kw "num"))
(gate-check "true and keeps positive narrowing"
       (ret-of "(let [x (if c 1 \"s\")] (if (and (number? x) (pos? x)) x 0))") (kw "num"))
(gate-check "false and stays ambiguous"
       (diags "(fn [c] (let [x (if c 1 \"s\")] (if (and (number? x) (pos? x)) 0 (+ x 1))))") 0)
(gate-check "keyword nil returns nil type" (ret-of "(keyword nil)") (kw "nil"))
(gate-check "string? narrows the then-branch" (ret-of "(if (string? x) x \"\")") (kw "str"))
(gate-check "keyword? narrows the then-branch" (ret-of "(if (keyword? x) x :k)") (kw "kw"))
(gate-check "number? narrows the then-branch" (ret-of "(if (number? x) x 0)") (kw "num"))
(gate-check "double? narrows to :double" (ret-of "(if (double? x) (* x x) 0.0)") (kw "double"))
(gate-check "an and-chain narrows each conjunct" (ret-of "(if (and (double? x) (double? y)) (+ x y) 0.0)") (kw "double"))
(gate-check "float? narrows to a number, which may be no flonum"
       (ret-of "(if (float? x) x 0.0)") (kw "num"))
(gate-check "the else branch is not narrowed" (ret-of "(if (string? x) \"\" x)") (kw "any"))
;; A 1-arg + * min max answers its argument, number or not ((+ nil) is nil, as on
;; the JVM): typing it :num folded (nil? y) over y = (+ x) to false in a build.
(gate-check "(+ x) has x's type, not :num" (ret-of "(+ x)") (kw "any"))
(gate-check "(min x) has x's type" (ret-of "(min x)") (kw "any"))
(gate-check "(+ x 1) is still a number" (ret-of "(+ x 1)") (kw "num"))
(gate-check "(+ s) over a proven string keeps :str" (ret-of "(let [s (str x)] (+ s))") (kw "str"))
(gate-check "a 1-arg min of a string is no checker error" (diags "(min \"s\")") 0)
(gate-check "a 2-arg min of a string still is" (diags "(min \"s\" 1)") 1)

;; --- diagnostic levels: :error only for a call that can never succeed ----------
;; "e/w/l" counts of :error / :warn / :lint diagnostics check-form gives src.
(define (lv src)
  (let ((ds (check-form U (anode src))))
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
(gate-check "a fn literal handed to a call warns"  (lv "(fn [t] (t (fn [] (inc \"s\"))))") "0/1/0")
(gate-check "...in a literal vector, map or set too"
            (lv "(fn [t] (t [(fn [] (inc \"s\")) {:a (fn [] (count :a))} #{(fn [] (count 5))}]))") "0/3/0")
(gate-check "...or one a HOF walks"
            (lv "(fn [t] (mapv (fn [f] (t f)) [(fn [] (inc \"s\"))]))") "0/1/0")
(gate-check "...or one reduce walks"
            (lv "(fn [t] (reduce (fn [a f] (t f)) [(fn [] (count :a))] [(fn [] (inc \"s\"))]))") "0/2/0")
(gate-check "a call the literal itself makes is an error"
            (lv "(fn [t] (t [(inc \"s\") {:a (count :a)}]))") "2/0/0")
(gate-check "...and so is one of a fn nothing is handed"
            (lv "(fn [t] [(fn [] (inc \"s\"))])") "1/0/0")
(gate-check "...or of a fn called where it stands"
            (lv "(fn [t] (t [((fn [] (inc \"s\")))]))") "1/0/0")
;; A load-time value's expression runs as the unit loads, so the try around the site
;; does not catch what it throws; one inside the expression does.
(gate-check "a load-time value is outside the try around it"
            (lv "(fn [] (try (jolt.host/load-time-value (count :a)) (catch Exception e :x)))") "1/0/0")
(gate-check "...and inside a try of its own"
            (lv "(fn [] (jolt.host/load-time-value (try (count :a) (catch Exception e :x))))") "0/1/0")
(gate-check "a ^String hint only warns"           (lv "(fn [^String s] (+ s 1))") "0/1/0")
(gate-check "min beside a maybe-NaN number warns" (lv "(fn [x] (min x \"s\"))") "0/1/0")
(gate-check "min beside a literal number errors"  (lv "(min \"s\" 1)") "1/0/0")
(gate-check "min beside a literal NaN warns"      (lv "(min \"s\" ##NaN)") "0/1/0")
(gate-check "a var's value proves nothing"        (lv "(do (def v \"s\") (+ v 1))") "0/0/0")
(gate-check "a loop local recur rebinds is no error"
            (lv "(loop [x \"a\" i 0] (if (< i 1) (recur 1 (inc i)) (+ x 1)))") "0/0/0")
(gate-check "a test that proves the branch dead reports nothing"
            (lv "(let [x 0] (if (instance? java.util.Collection x) (count x) :no))") "0/0/0")
(gate-check "...of a local fn's call too"
            (lv "(let [f (fn [x] (inc x)) s \"s\"] (if (instance? Number s) (f s) 0))") "0/0/0")
(gate-check "...and through condp = (class x) too"
            (lv "(let [x 0] (condp = (class x) String (count x) :no))") "0/0/0")
(gate-check "a test of something else doesn't"
            (lv "(fn [c] (let [x 5] (if c (count x) 0)))") "1/0/0")
(gate-check "nor one that is the argument itself"
            (lv "(let [x 5] (if x (count x) 0))") "1/0/0")
(gate-check "nor one that gave the argument its type"
            (lv "(fn [x] (if (and x (string? x)) (+ x 1) 0))") "1/0/0")
(gate-check "a dead hint is lint only"            (lv "(fn [^short n] n)") "0/0/1")
;; A C function declared with an ellipsis, bound past its named arguments with no marker.
(define (cfn-lv csym argtypes) (lv (format "(jolt.ffi/__cfn ~s ~a :int)" csym argtypes)))
(gate-check "ioctl bound with no :& warns"        (cfn-lv "ioctl" "[:int :ulong :pointer]") "0/1/0")
(gate-check "...in a def, a fn and a :blocking binding too"
            (lv "(do (def o (jolt.ffi/__cfn \"open\" [:string :int :int] :int)) (fn [] (jolt.ffi/__cfn \"fcntl\" [:int :int :int] :int :blocking)))")
            "0/2/0")
(gate-check "...but not with a declared tail"     (cfn-lv "ioctl" "[:int :ulong :& :pointer]") "0/0/0")
(gate-check "...nor the older spelling"           (cfn-lv "ioctl" "[:int :ulong :varargs :pointer]") "0/0/0")
(gate-check "...nor a bare marker"                (cfn-lv "open" "[:string :int :&]") "0/0/0")
(gate-check "...but warns when :& is misplaced"
            (map (lambda (b) (cfn-lv (car b) (cadr b)))
                 '(("ioctl" "[:int :& :ulong :pointer]")
                   ("ioctl" "[:int :varargs :ulong :pointer]")
                   ("open" "[:string :int :int :&]")
                   ("printf" "[:string :int :&]")))
            '("0/1/0" "0/1/0" "0/1/0" "0/1/0"))
(gate-check "...nor when it passes only the named arguments"
            (map (lambda (b) (cfn-lv (car b) (cadr b)))
                 '(("open" "[:string :int]") ("fcntl" "[:int :int]") ("printf" "[:string]")))
            '("0/0/0" "0/0/0" "0/0/0"))
(gate-check "...nor a function that isn't variadic" (cfn-lv "read" "[:int :pointer :size_t]") "0/0/0")
(gate-check "...nor one called through a pointer"
            (lv "(jolt.ffi/__cfn-pointer [:int :ulong :pointer] :int)") "0/0/0")
;; A form can give a library fn's var another fn, which takes what it likes. A native op
;; is compiled in place, so a call of it never reads the var.
(gate-check "a call of a fn the form replaces"    (lv "(with-redefs [shuffle identity] (shuffle 5))") "0/0/0")
(gate-check "...wherever it is called"
            (lv "(let [f (fn [] (shuffle 5))] (with-redefs [shuffle identity] (f)))") "0/0/0")
(gate-check "...and however it is replaced"
            (lv "(do (alter-var-root #'shuffle (constantly identity)) (shuffle 5))") "0/0/0")
(gate-check "...and not of another"
            (lv "(let [f (fn [] (shuffle 5))] (with-redefs [rand-nth identity] (f)))") "1/0/0")
(gate-check "...nor of a native op"
            (lv "(let [f (fn [] (inc :a))] (with-redefs [inc identity] (f)))") "1/0/0")
;; So can a form that ran before it. Only the fn the library gave the var is the library's.
(let ((cell (jolt-var "clojure.core" "shuffle")) (own (var-deref "clojure.core" "shuffle")))
  (jolt-alter-var-root cell (lambda (_) (lambda (x) x)))
  (gate-check "a call of a fn the program has replaced" (lv "(fn [] (shuffle 5))") "0/0/0")
  (jolt-alter-var-root cell (lambda (_) own))
  (gate-check "...and has put back"               (lv "(fn [] (shuffle 5))") "1/0/0"))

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
       (diags "(let [f (fn [x] (try (inc x) (catch Exception _ 0)))] (f \"s\"))") 0)
(gate-check "a local fn whose op is guarded is not reported"
       (diags "(let [f (fn [x] (if (number? x) (inc x) 0))] (f \"s\"))") 0)
(gate-check "a local fn whose op is in a closure is not reported"
       (diags "(let [f (fn [x] (fn [] (inc x)))] (f \"s\"))") 0)
(gate-check "a local fn that always rejects its argument is reported"
       (diags "(let [f (fn [x] (inc x))] (f \"s\"))") 1)

;; ...nor what a closure handed to a HOF does, run once per element, nor what
;; follows a throw, nor an op on a param the body has rebound.
(gate-check "a local fn whose op a lazy map defers is not reported"
       (diags "(let [f (fn [x] (map (fn [_] (inc x)) [1]))] (f \"s\"))") 0)
(gate-check "a local fn whose op a reduce over nothing skips is not reported"
       (diags "(let [f (fn [x] (reduce (fn [a _] (+ a x)) 0 []))] (f \"s\"))") 0)
(gate-check "a local fn that throws first is not reported"
       (diags "(let [f (fn [x] (do (throw (ex-info \"no\" {})) (inc x)))] (f \"s\"))") 0)
(gate-check "a local fn that goes on for ever first is not reported"
       (diags "(let [f (fn [x c] (if c (loop [] (recur)) (inc x)))] (f \"s\" true))") 0)
(gate-check "...nor one that takes the argument in one branch only"
       (diags "(let [f (fn [x c] (if c (inc x) (str x)))] (f \"s\" true))") 0)
(gate-check "one that takes it in every branch is"
       (diags "(let [f (fn [x c] (if c (inc x) (dec x)))] (f \"s\" true))") 1)
(gate-check "...or in every branch that does not throw"
       (diags "(let [f (fn [x c] (if c (inc x) (throw (ex-info \"no\" {}))))] (f \"s\" true))") 1)
(gate-check "...or on the first round of a recur"
       (diags "(let [f (fn [n acc] (if (zero? n) acc (recur (dec n) (* acc n))))] (f \"s\" 1))") 1)
(gate-check "...or by way of another local fn"
       (diags "(let [g (fn [y] (inc y)) f (fn [x] (g x))] (f \"s\"))") 1)
(gate-check "...or as what a caught error rethrown leaves"
       (diags "(let [f (fn [x] (try (inc x) (catch Exception e (throw e))))] (f \"s\"))") 1)
(gate-check "of two params of one name the body sees the last"
       (diags "(let [f (fn [x x] (inc x))] (f \"s\" 1))") 0)
(gate-check "a closure's own name is not the outer fn it shadows"
       (diags "(let [g (fn [x] (+ x 1))] (g 0) (mapv (fn g [x] (if (string? x) 1 (g \"a\"))) [1]))") 0)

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

;; --- kinds of value (jolt.passes.types.kinds) ----------------------------------
;; A value is of one kind, a type says which it can be, and a call throws when an
;; argument can be none of the kinds its position takes.
(define (lv-rows want srcs)
  (for-each (lambda (src) (gate-check src (lv src) want)) srcs))
;; an error wherever it is reached
(lv-rows "1/0/0"
  '("(inc nil)" "(inc true)" "(inc \\a)" "(fn [a b] (inc (= a b)))" "(fn [x] (inc (nil? x)))"
    "(count true)" "(< 1 \"a\")" "(even? \"a\")" "(even? 1.5)" "(bit-and 1 1.5)" "(rem \"a\" 2)"
    "(subs 5 1)" "(name 5)" "(assoc 5 :a 1)" "(conj 5 1)" "(nth {:a 1} 0)" "(nth [1 2] :a)"
    "(deref 5)" "(swap! 5 inc)" "(swap! (atom 1) 5)" "(reset! {} 1)" "(first 5)" "(vec 5)"
    "(set :a)" "(keys 5)" "(seq 1.5)" "(peek {:a 1})" "(pop \"ab\")" "(subvec '(1 2) 1)"
    "(dissoc [1] 0)" "(update 5 :a inc)" "(update {:a 1} :a 5)" "(apply 5 [1])" "(symbol 5)"
    "(parse-long 5)" "(format 5)" "(re-find \"a\" \"a\")" "(with-meta 5 {})" "(rseq '(1 2))"
    "(zipmap 1 [2])" "(every? odd? 5)" "(clojure.string/join \",\" 5)" "(clojure.string/trim 5)"
    "(clojure.set/subset? 1 #{1})" "(long \"a\")" "(double nil)" "(int :a)" "(char \"a\")"))
;; ...through what the argument is made of
(lv-rows "1/0/0"
  '("(fn [x] (inc {:a x}))" "(inc {:a nil})" "(inc {})" "(inc 'a)" "(inc '(1))" "(inc (fn [x] x))"
    "(fn [c] (inc (if c [1] \"a\")))" "(fn [c] (inc (if c nil \"a\")))" "(fn [c] (inc (if c :a true)))"
    "(let [m {:a 1}] (inc (:b m)))" "(let [m {:a \"s\"}] (inc (:a m)))" "(let [m {:a nil}] (inc (:a m)))"
    "(let [m (assoc {:a 1} :b \"s\")] (inc (:b m)))" "(let [m (dissoc {:a 1} :a)] (inc (:a m)))"
    "(let [m (merge {:a 1} {:b :k})] (inc (:b m)))" "(let [m (assoc-in {} [:a :b] \"s\")] (inc (:b (:a m))))"
    "(let [m (update {:a 1} :a str)] (inc (:a m)))" "(inc (:b {:a 1} \"d\"))"
    "(inc (get {:a 1} :b \"d\"))" "(inc (:k 5))" "(inc (first [\"a\"]))" "(inc (second \"ab\"))"
    "(inc (first (map (fn [x] (str x)) [1 2])))" "(inc (first (filter string? [\"a\"])))"))
;; may answer, so nothing is said
(lv-rows "0/0/0"
  '("(map inc 5)" "(filter odd? 5)" "(mapv inc [])" "(clojure.string/upper-case nil)" "(count nil)"
    "(assoc nil :a 1)" "(conj nil 1)" "(first nil)" "(+ nil)" "(* \"a\")" "(min nil)" "(< \"a\")" "(conj 5)"
    "(get 5 :a)" "(:a 5)" "(nth nil 0)" "(nth {:a 1} -1 :d)" "(nth 5 -1 nil)" "(name 'a)" "(vec {:a 1})" "(seq \"ab\")" "(int \\a)" "(long 1.5)"
    "(fn [x] (inc (:a {:a x})))" "(fn [x k] (inc (get {:a 1} k)))" "(fn [c] (inc (if c 1 \"a\")))"
    "(fn [c] (inc (:a (if c {:a 1} {:b 2}))))" "(fn [x] (inc (get {:a \"s\"} :b x)))"
    "(fn [m k v] (inc (:b (assoc m k v))))" "(fn [k v] (inc (:b (assoc {:a \"s\"} k v))))"
    "(fn [x] (assoc x :a 1))" "(fn [x] (conj (seq x) 1))" "(fn [x] (inc (deref x)))" "(symbol :a)"))
;; a program can teach reduce to walk a number, so that is only likely wrong
(lv-rows "0/1/0"
  '("(reduce + 0 5)" "(into [] 5)" "(mapv inc 5)" "(run! prn 5)" "(reduce (fn [a x] a) 0 5)"
    "(mapv (fn [x] x) 5)" "(try (subs 5 1) (catch Exception e nil))"
    "(mapv (fn [s] (inc s)) [\"a\" \"b\"])"))
;; A macro can ask at run time what it was handed. The arm it writes for the other answer
;; is no call of the program's, whose own is right when x is a format string.
(for-each (lambda (src) (jolt-compile-eval src "user"))
  '("(defmacro ck-log [x & more] `(let [x# ~x] (if (instance? Throwable x#) [x# (format ~@more)] (format x# ~@more))))"
    "(defmacro ck-long [x y] `(if (string? ~x) 0 (long ~y)))"
    "(defmacro ck-both [x y] `(do (format ~y) (if (string? ~x) 0 1)))"))
(gate-check "a call a macro made, in an arm it chooses at run time, is only advice"
            (lv "(fn [x] (ck-log x 42))") "0/0/1")
(gate-check "...so is a cast" (lv "(fn [x] (ck-long x \"a\"))") "0/0/1")
(gate-check "...and under a try" (lv "(fn [x] (try (ck-log x 42) (catch Exception e 1)))") "0/0/1")
(gate-check "...and by what a call before it took" (lv "(fn [x y] (inc y) (ck-log x y))") "0/0/1")
(gate-check "an arm that never runs says nothing" (lv "(fn [x] (ck-log (str x) 42))") "0/0/0")
(gate-check "...and the other one always does"    (lv "(fn [x] (ck-log 5 42))") "1/0/0")
(gate-check "...as does what a macro makes of no `if`" (lv "(fn [x] (ck-both x 42))") "1/0/0")
(lv-rows "1/0/0"
  '("(fn [x] (when x (inc \"a\")))" "(fn [x] (when x (-> \"a\" inc)))" "(fn [x] (when x (->> \"a\" inc)))"
    ;; the program names the fn that these call
    "(fn [x] (cond-> 5 x first))" "(fn [x] (cond-> 5 x (first)))" "(fn [x] (some-> x str inc))"
    "(fn [x] (if x (ck-both x 42) 1))" "(fn [x] (when x (ck-both x 42)))"))
(gate-check "what a macro is handed is the program's, however often it writes it"
            (lv "(fn [x] (ck-log x (str (inc \"a\"))))") "2/0/0")
(gate-check "...and so is a collection of a doseq"
            (lv "(fn [xs] (doseq [x xs y 5] (println x y)))") "2/0/0")
(define (msg-of src) (jolt-get (jolt-nth (check-form U (anode src)) 0) (kw "msg")))
(gate-check "the message says what the fn requires and what it was handed"
  (msg-of "(subs 5 1)")
  "`subs` requires a string, but argument 1 (5) is a number, so this call always throws")
(gate-check "...a local by its name, and each kind it may be"
  (msg-of "(fn [c] (let [x (if c [1] \"a\")] (inc x)))")
  "`inc` requires a number, but argument 1 (`x`) is a string or a vector, so this call always throws")
(gate-check "...nil without repeating it"
  (msg-of "(inc nil)") "`inc` requires a number, but argument 1 is nil, so this call always throws")
(gate-check "...a fn of another namespace by its full name"
  (msg-of "(clojure.string/trim 5)")
  "`clojure.string/trim` requires a string, but argument 1 (5) is a number, so this call always throws")
(gate-check "...where an unmarked C binding needs its marker"
  (msg-of "(jolt.ffi/__cfn \"ioctl\" [:int :ulong :pointer] :int)")
  "C's `ioctl` is variadic after 2 arguments, but this binding passes 3 with no :& after the first 2, so on Apple arm64 C reads the rest from the wrong place")
(gate-check "...and when a variadic C binding puts :& at the wrong position"
  (msg-of "(jolt.ffi/__cfn \"ioctl\" [:int :& :ulong :pointer] :int)")
  "C's `ioctl` is variadic after 2 arguments, but this binding puts :& after 1, so on Apple arm64 C reads the arguments from the wrong place")
(gate-check "...and what a program could do about it"
  (msg-of "(reduce + 0 5)")
  "`reduce` requires a seqable, but argument 3 (5) is a number, so this call throws unless clojure.core.protocols/CollReduce is extended to it")

;; A map literal whose keys the program spells has those keys and no others.
(gate-check "a key of a map literal reads as its value" (ret-of "(:a {:a 1 :b x})") (kw "num"))
(gate-check "...any other key as nil" (ret-of "(:c {:a 1 :b x})") (kw "nil"))
(gate-check "...or as the default" (ret-of "(:c {:a 1 :b x} \"d\")") (kw "str"))
(gate-check "a key that is there ignores the default" (ret-of "(get {:a 1} :a \"d\")") (kw "num"))
(gate-check "...unless it may not be, as one whose value may be nil"
       (same-type? "(:a (if x {:a 1} {}) \"d\")" "(if x 1 (if y nil \"d\"))") #t)
(gate-check "a computed key may be any" (ret-of "(:a {x 1})") (kw "any"))
(gate-check "assoc adds a key" (ret-of "(:b (assoc {:a 1} :b \"s\"))") (kw "str"))
(gate-check "...and update rewrites one" (ret-of "(:a (update {:a 1} :a str))") (kw "str"))
(gate-check "...and assoc of a computed key forgets them" (ret-of "(:a (assoc {:a 1} x \"s\"))") (kw "any"))
(gate-check "either of two maps has the keys of both, or nil"
       (same-type? "(:a (if x {:a 1} {:b 2}))" "(if x 1 nil)") #t)
(gate-check "a map in a loop keeps its keys' types"
       (ret-of "(loop [m {:n 0} i 0] (if (< i 3) (recur (assoc m :n (+ (:n m) i)) (inc i)) (:n m)))") (kw "num"))

;; merge keeps what it had under a key the later map may lack.
(gate-check "merge of a key that is there replaces it" (ret-of "(:a (merge {:a 1} {:a \"s\"}))") (kw "str"))
(gate-check "...of one that may not be keeps either"
       (same-type? "(:a (merge {:a 1} (if x {:a \"s\"} {})))" "(if x 1 (if y \"s\" nil))") #t)
(gate-check "...of one neither has is nil" (ret-of "(:c (merge {:a 1} {:b 2}))") (kw "nil"))
(gate-check "merge into nil is the other map" (ret-of "(:a (merge nil {:a 1}))") (kw "num"))
(gate-check "update of a key nil has hands the fn nil"
       (lv "(let [m (update nil :a identity)] (inc (:a m)))") "1/0/0")

;; --- what a call says of its arguments by answering ------------------------------
;; The code after (inc x) runs only if x is a number.
(lv-rows "1/0/0"
  '("(fn [x] (let [y (inc x)] (count x)))" "(fn [x] (do (inc x) (count x)))"
    "(fn [x] (inc x) (count x))" "(fn [x] (count x) (inc x))" "(fn [x] (subs x 1) (inc x))"
    ;; whichever of two arguments goes first
    "(fn [x] (+ (inc x) (count x)))" "(fn [x] [(inc x) (count x)])" "(fn [x] {:a (inc x) :b (count x)})"
    "(fn [x] #{(inc x) (count x)})" "(fn [x f] (f (inc x) (count x)))" "(fn [x o] (.foo o (inc x) (count x)))"
    "(fn [x] (String. (inc x) (count x)))"
    ;; what a test took
    "(fn [x] (if (pos? x) (count x) 0))" "(fn [x] (if (pos? x) 0 (count x)))"
    "(fn [x] (when (and (pos? x) (seq x)) 1))" "(fn [x y] (when (and (pos? x) y) (count x)))"
    "(fn [x y] (when (and y (pos? x)) (count x)))" "(fn [x] (let [p (pos? x)] (if p (count x) 0)))"
    "(fn [x] (< x 10) (count x))"
    ;; an arm that throws does not come back
    "(fn [x] (when-not (string? x) (throw (ex-info \"\" {}))) (inc x))"
    "(fn [x] (assert (string? x)) (inc x))" "(fn [x] {:pre [(string? x)]} (inc x))"
    "(fn [x c] (if c (inc x) (throw (ex-info \"\" {}))) (count x))"
    ;; nor does an if whose arms both took it
    "(fn [x c] (if c (inc x) (dec x)) (count x))" "(fn [x c] (when (if c (inc x) (dec x)) (count x)))"
    "(fn [x c] (cond c (inc x) (nil? c) (dec x) :else (* x 2)) (count x))"
    ;; tries
    "(fn [x] (try (inc x) (finally (println 1))) (count x))" "(fn [x] (try 1 (finally (inc x))) (count x))"
    "(fn [x] (try (inc x) (catch Exception e (throw e))) (count x))"
    "(fn [x] (try (inc x) (catch Exception e (dec x))) (count x))"
    ;; loops
    "(fn [x] (loop [i 0] (when (< i x) (recur (inc i)))) (count x))" "(fn [x] (loop [i (inc x)] i) (count x))"
    "(fn [x] (dotimes [i x] (println i)) (first x))"
    ;; through another name for the value
    "(fn [x] (let [y x] (inc y)) (count x))" "(fn [x] (let [y x] (inc x) (count y)))"
    "(fn [x] (let [y x] (inc y) (count x)))" "(fn [x] (let [y x z y] (inc z)) (count x))"
    ;; a cast, a call of it, one through it, a method of it, and a closure made after
    "(fn [x] (long x) (count x))" "(fn [f] (f 1) (inc f))" "(fn [x] (deref x) (inc x))"
    "(fn [x] (inc x) (fn [] (count x)))" "(fn [x] (def y (inc x)) (count x))"
    "(fn [x] (.foo x) (if (nil? x) (inc \"dead\") (count 5)))"
    ;; by way of a local fn
    "(fn [x] (let [f (fn [y] (inc y))] (f x) (count x)))"))
(lv-rows "0/0/0"
  '("(fn [x c] (if c (inc x) 0) (count x))" "(fn [x c] (when c (inc x)) (count x))"
    "(fn [x] (try (inc x) (catch Exception e 0)) (count x))"
    "(fn [x] (try 1 (catch Exception e (inc x))) (count x))"
    "(fn [x] (try (inc x) (catch Exception e (count x))))"
    "(fn [x] (try (inc x) (finally (count x))))"
    "(fn [x] (fn [] (inc x)) (count x))" "(fn [x] (mapv (fn [_] (inc x)) [1]) (count x))"
    "(fn [x] (delay (inc x)) (count x))" "(fn [x] (min x 1) (count x))" "(fn [x] (+ x) (count x))"
    "(fn [x] (nth x 0 nil) (inc x))" "(fn [x] (map inc x) (inc x))" "(fn [x] (reduce + 0 x) (inc x))"
    ;; nil is as good a collection as any
    "(fn [x] (when x (inc x)) (count x))" "(fn [x] (or (nil? x) (inc x)) (count x))"
    "(fn [x] (when (and (some? x) (pos? x)) 1) (count x))"
    ;; another local of the same name
    "(fn [x] (let [x 5] (inc x)) (count x))" "(fn [x] (loop [x 5] (inc x)) (count x))"
    "(fn [x] (let [y 1 x y] (inc x)) (count x))" "(fn [x] (inc x) (let [x \"a\"] (count x)))"
    "(fn [x] (inc x) (fn [x] (count x)))" "(fn [x] (inc x) (loop [x \"a\"] (count x)))"
    "(fn [x] (inc x) (letfn [(x [] 1)] (x)))" "(fn [x y] (let [y x] (inc y)) (count y))"
    ;; a round that goes on need not be the last
    "(fn [x] (loop [i 0] (if (zero? i) (recur (inc x)) i)) (count x))"
    ;; a lazy seq's body may run again, its captures gone
    "(fn [x] (inc x) (lazy-seq (count x)))"))
(gate-check "the message says where the value was taken for one"
  (msg-of "(fn [x]\n  (inc x)\n  (count x))")
  "`count` requires a countable collection, but argument 1 (`x`) is a number (line 2 passes it to `inc`), so this call always throws")
(gate-check "...by its full name when it is another namespace's"
  (msg-of "(fn [x]\n  (clojure.string/trim x)\n  (inc x))")
  "`inc` requires a number, but argument 1 (`x`) is nil, a string, a record or an object (line 2 passes it to `clojure.string/trim`), so this call always throws")
(gate-check "...or called"
  (msg-of "(fn [f]\n  (f 1)\n  (inc f))")
  "`inc` requires a number, but argument 1 (`f`) is a keyword, a symbol, a vector, a map, a set, a function, a record or an object (line 2 calls it), so this call always throws")
(gate-check "...and nothing of a call before a test that says more"
  (msg-of "(fn [x]\n  (name x)\n  (if (string? x)\n    (inc x) 0))")
  "`inc` requires a number, but argument 1 (`x`) is a string, so this call always throws")

;; An op over a flonum and any other number answers a flonum.
(gate-check "times a flonum is a flonum" (ret-of "(* x 1.5)") (kw "double"))
(gate-check "...on either side" (ret-of "(/ 1.0 x)") (kw "double"))
(gate-check "...or anywhere among them" (ret-of "(+ x y 1.0 z)") (kw "double"))
(gate-check "...and what is made of it" (ret-of "(inc (* 2 (- x 1.5)))") (kw "double"))
(gate-check "times an integer is a number" (ret-of "(* x 2)") (kw "num"))
(gate-check "max answers one of its arguments" (ret-of "(max x 1.5)") (kw "num"))
(gate-check "one flonum is not two operands" (ret-of "(+ x)") (kw "any"))
(gate-check "a number after inc took it" (ret-of "(do (inc x) x)") (kw "num"))
(gate-check "...and a flonum when it was a flonum or a string"
  (ret-of "(let [y (if x 1.5 \"a\")] (inc y) y)") (kw "double"))
(gate-check "a record after a method of a nilable one"
  (same-type? "(let [y (if x \"a\" nil)] (.length y) y)" "\"a\"") #t)

;; What a test proves of a local the walk has no type for, and of a local fn.
(gate-check "a caught exception a test proves a string is one"
       (lv "(try 1 (catch Exception e (if (string? e) (inc e) 0)))") "1/0/0")
(gate-check "...and a test that settles nothing of it leaves both arms live"
       (lv "(try 1 (catch Exception e (if (integer? e) 1 (inc \"a\"))))") "1/0/0")
(gate-check "a local fn a test asks about keeps its summary"
       (lv "(let [f (fn [x] (+ x 1))] (when f (f :k)))") "1/0/0")
(gate-check "...in the branch where it is no string"
       (lv "(let [f (fn [x] (+ x 1))] (if (string? f) (f :a) (f :k)))") "1/0/0")

;; Predicates the kinds settle.
(gate-check "vector? of a vector literal is true" (folded-consts "(let [v [1]] (vector? v))") '(#f #t))
(gate-check "map? of a map literal is true" (folded-consts "(let [m {:a nil}] (map? m))") '(#f #t))
(gate-check "seq? of a vector is false" (folded-consts "(let [v [1]] (seq? v))") '(#t #f))
(gate-check "vector? of a seq is false" (folded-consts "(let [v (map inc [1])] (vector? v))") '(#t #f))
(gate-check "fn? of a closure is true" (folded-consts "(let [f (fn [x & r] x)] (fn? f))") '(#f #t))
(gate-check "list? of a seq is not settled" (folded-consts "(let [v (map inc [1])] (list? v))") '(#f #f))
(gate-check "ifn? of an object is not settled" (folded-consts "(let [v (atom 1)] (ifn? v))") '(#f #f))
(gate-check "not of nil is true" (folded-consts "(let [v nil] (not v))") '(#f #t))
(gate-check "an if on a local that is never nil or false has one arm"
       (ret-of "(let [v [1]] (if v 1 \"s\"))") (kw "num"))
(gate-check "...on one that always is, the other" (ret-of "(let [v nil] (if v 1 \"s\"))") (kw "str"))

;; A hint is a contract, and what a test proves of the value beside it is a fact.
(gate-check "a hinted local a test proves non-nil is still hinted"
       (lv "(fn [^String s] (when s (+ s 1)))") "0/1/0")
(gate-check "...and one proven to be a string is one"
       (lv "(fn [^String s] (when (string? s) (+ s 1)))") "1/0/0")

;; A closure that answers a Reduced ends the reduce with what that holds.
(gate-check "a reduce that may stop early answers anything"
       (ret-of "(reduce (fn [a e] (if e (reduced :found) a)) 0 x)") (kw "any"))
(gate-check "a type variable does not leave the walk that made it"
       (gate-sub? (pr-str (infer-body U (anode "(let [f (fn [x] (foo (if x [x] nil)))] (f 1))") (jolt-hash-map))) ":var ") #f)

;; --- code that never answers ---------------------------------------------------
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

;; --- what a test says of a local (jolt.passes.outcomes) ----------------------------
;; instance?, of a class whose instances are a kind jolt knows
(lv-rows "1/0/0"
  '("(fn [x] (if (instance? String x) (inc x) 0))" "(fn [x] (if (instance? java.lang.String x) (inc x) 0))"
    "(fn [x] (if (instance? clojure.lang.IPersistentMap x) (inc x) 0))"
    "(fn [x] (if (instance? Long x) (count x) 0))" "(fn [x] (if (instance? clojure.lang.Keyword x) (count x) 0))"
    "(fn [x] (if (not (instance? String x)) 0 (inc x)))" "(fn [x] (when (instance? CharSequence x) (inc x)))"
    "(fn [x] (if (instance? java.io.InputStream x) 0 (inc (if x nil nil))))"))
(lv-rows "0/0/0"
  '("(fn [x] (if (instance? java.io.InputStream x) (inc x) 0))" "(fn [x] (if (instance? Number x) (+ x 1) 0))"
    "(fn [x] (if (instance? String x) 0 (inc x)))" "(fn [x] (if (instance? clojure.lang.IFn x) (x 1) 0))"
    "(fn [x c] (if (instance? c x) (inc x) 0))" "(fn [x] (if (instance? Object x) (inc x) 0))"
    "(fn [x] (if (instance? clojure.lang.ISeq x) (count x) 0))"))
(gate-check "instance? String types a string" (ret-of "(if (instance? String x) x \"\")") (kw "str"))
(gate-check "instance? Double types a double" (ret-of "(if (instance? Double x) (* x x) 0.0)") (kw "double"))
(gate-check "any class proves its instance is not nil"
       (same-type? "(if (instance? java.io.InputStream x) (some? x) true)" "true") #t)
(gate-check "...and says nothing when it is not one"
       (jolt-get (jolt-nth (infer-body U (anode "(if (instance? java.io.InputStream (first q)) 1 (nil? (first q)))") (jolt-hash-map)) 1) (kw "op"))
       (kw "if"))
(gate-check "instance? folds where the type settles it"
       (same-type? "(let [s \"a\"] (instance? String s))" "true") #t)
(gate-check "...either way" (same-type? "(let [s \"a\"] (instance? Long s))" "false") #t)
(gate-check "...but not on a kind that may go either way"
       (same-type? "(let [n 1] (instance? Long n))" "(string? x)") #t)

;; a literal the local is = to
(lv-rows "1/0/0"
  '("(fn [x] (if (= x \"a\") (inc x) 0))" "(fn [x] (if (= :a x) (inc x) 0))" "(fn [x] (if (identical? x :a) (count x) 0))"
    "(fn [x] (if (= x nil) 0 (inc (if (nil? x) 1 \"s\"))))" "(fn [x] (if (= x [1 2]) (inc x) 0))"
    "(fn [x] (if (not= x \"a\") 0 (inc x)))" "(fn [x] (if (= x 'a) (inc x) 0))"
    "(fn [x] (case x :a (inc x) 0))" "(fn [x] (case x \"a\" (inc x) 0))" "(fn [x] (case x (:a :b) (inc x) 0))"
    "(fn [x] (case x nil (inc x) 0))" "(fn [x] (if (#{:a :b} x) (inc x) 0))" "(fn [x] (if (contains? #{\"a\"} x) (inc x) 0))"))
(lv-rows "0/0/0"
  '("(fn [x] (if (= x 1) (count x) 0))" "(fn [x] (case x :a 1 :b 2 (inc x)))" "(fn [x] (if (= x \"a\") 0 (inc x)))"
    "(fn [x y] (if (= x y) (inc x) 0))" "(fn [x] (if (= x [1 2]) (nth x 0) 0))" "(fn [x] (case x 1 (inc x) 0))"
    "(fn [x] (if (= x 1.5) (inc x) 0))" "(fn [x] (if (= x \"a\" \"a\") (inc x) 0))"
    "(fn [x y] (if (#{:a y} x) (inc x) 0))" "(fn [x] (if (= x :a) (count x) 0))"))
(gate-check "what is not = to nil is not nil" (same-type? "(if (= x nil) true (some? x))" "true") #t)
(gate-check "what is not = to :a may be any keyword" (same-type? "(if (= x :a) true (keyword? x))" "(string? x)") #t)

;; a test with a name, or bound by a macro
(lv-rows "1/0/0"
  '("(fn [x] (let [s? (string? x)] (if s? (inc x) 0)))" "(fn [x] (let [s? (string? x)] (when-not s? 0) (if (not s?) 0 (inc x))))"
    "(fn [x y] (let [ok (and (string? x) y)] (if ok (inc x) 0)))" "(fn [x] (let [s? (string? x)] (fn [] (if s? (inc x) 0))))"
    "(fn [x] (let [n? (nil? x) s? (not n?)] (if s? 0 (inc x))))" "(fn [x] (let [s? (string? x) t? s?] (if t? (inc x) 0)))"
    "(fn [x] (let [s? (string? x)] (if (true? s?) (inc x) 0)))"))
(lv-rows "0/0/0"
  '("(fn [x] (let [s? (string? x)] (if s? 0 (inc x))))"
    ;; rebound: another x, or another s?
    "(fn [x y] (let [s? (string? x) x y] (if s? (inc x) 0)))" "(fn [x y] (let [s? (string? x) s? y] (if s? (inc x) 0)))"
    "(fn [x] (let [s? (string? x)] (fn [x] (if s? (inc x) 0))))" "(fn [x] (let [s? (string? x)] (fn [s?] (if s? (inc x) 0))))"
    "(fn [x] (let [s? (string? x)] (loop [x 1] (if s? (inc x) (recur 2)))))"
    "(fn [x y] (let [s? (string? x)] (loop [s? y] (if s? (inc x) (recur 2)))))"
    "(fn [x] (let [s? (string? x)] (fn [& x] (if s? (count x) 0))))"
    "(fn [x] (let [s? (string? x)] (fn x [] (if s? (x) 0))))"
    "(fn [x] (let [s? (string? x)] (letfn [(x [] 1)] (if s? (x) 0))))"
    "(fn [x f] (let [s? (string? x)] (try (f) (catch Exception x (if s? (.getMessage x) 0)))))"
    "(fn [x f] (let [s? (string? x)] (try (f) (catch Exception s? (if s? (inc x) 0)))))"))
(gate-check "a lazy seq's body does not trust a test made outside it"
       (lv "(fn [x] (let [s? (string? x)] (lazy-seq (if s? (if (nil? x) (inc x) (cons x nil)) nil))))") "0/1/0")
(gate-check "...nor one local for another"
       (gate-sub? (pr-str (run-inference U (anode "(fn [x] (let [y x] (lazy-seq (if (some? x) (if (nil? y) 1 2) 3))))"))) "nil?") #t)

;; two locals that hold one value
(lv-rows "1/0/0"
  '("(fn [x] (let [y x] (if (string? y) (inc x) 0)))" "(fn [x] (let [y x] (if (string? x) (inc y) 0)))"
    "(fn [x] (let [y x z y] (if (string? z) (+ (count x) (inc y)) 0)))" "(fn [x] (let [x x] (if (string? x) (inc x) 0)))"
    "(fn [x] (cond-> x (string? x) inc))" "(fn [x] (condp = x \"a\" (inc x) 0))"
    "(fn [x] (condp instance? x String (inc x) 0))" "(fn [x] (when-let [y x] (if (nil? x) (inc nil) (inc (if (nil? x) 1 \"a\")))))"
    "(fn [x] (if-some [y x] (if (nil? x) 1 (inc :a)) 0))"))
(lv-rows "0/0/0"
  '("(fn [x z] (let [y x x z] (if (string? y) (inc x) 0)))" "(fn [x z] (let [y x y z] (if (string? y) (inc x) 0)))"
    "(fn [x] (let [y x] (fn [x] (if (string? y) (inc x) 0))))" "(fn [x] (condp = x 1 (inc x) 0))"
    "(fn [x] (condp instance? x Long (inc x) String (count x) 0))" "(fn [x p] (condp p x String (inc x) 0))"
    "(fn [x] (cond-> x (string? x) count (number? x) inc))"))

;; what several tests say together
(lv-rows "1/0/0"
  '("(fn [x] (if (or (string? x) (keyword? x)) (inc x) 0))" "(fn [x y] (if (and (string? x) y) (inc x) 0))"
    "(fn [x] (if (if (string? x) true false) (inc x) 0))" "(fn [x y] (if (do (prn y) (string? x)) (inc x) 0))"
    "(fn [x] (if (:a x) (inc x) 0))" "(fn [x] (if (get x :a) (inc x) 0))" "(fn [x] (when (or (nil? x) (= x \"\")) (inc x)))"
    "(fn [x] (cond (string? x) 1 (keyword? x) (inc x) :else 0))" "(fn [x] (assert (string? x)) (if (string? x) (inc x) 0))"
    "(fn [x] (if (or (not (string? x)) (= x \"a\")) 0 (inc x)))" "(fn [x y] (if (if y (string? x) (keyword? x)) (inc x) 0))"))
(lv-rows "0/0/0"
  '("(fn [x y] (if (or (string? x) y) (inc x) 0))" "(fn [x] (if (or (string? x) (number? x)) (inc x) 0))"
    "(fn [x y] (if (and (string? x) y) 0 (inc x)))" "(fn [x] (if (and (string? x) (keyword? x)) (inc x) 0))"
    "(fn [x] (if (:a x) 0 (inc x)))" "(fn [x y] (if (if y (string? x) (number? x)) (inc x) 0))"
    "(fn [x] (if (let [x (first x)] (string? x)) (inc x) 0))" "(fn [x] (if (or (string? x) (throw (ex-info \"\" {}))) (count x) (inc x)))"
    "(fn [x] (let [pick (fn [a b] (if (pos? (rand)) a b))] (inc (pick x \"s\"))))"
    "(fn [x] (let [a (atom 0)] (if (instance? (do (swap! a inc) String) nil) (inc x) 0)))"
    "(fn [x] (if (= x (float 1.0)) (inc x) 0))"))
(gate-check "instance? with a computed class expression does not fold away side effects"
       (gate-sub? (pr-str (run-inference U (anode "(fn [a] (instance? (do (swap! a inc) String) nil))"))) "swap!") #t)
(gate-check "local fn joining :any and concrete arg answers :any"
       (ret-of "(let [pick (fn [a b] (if (pos? (rand)) a b))] (pick x \"s\"))") (kw "any"))

(gate-summary "infer")
