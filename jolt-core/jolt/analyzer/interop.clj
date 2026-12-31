(ns jolt.analyzer.interop
  "Host-interop names and rewrites the analyzer recognizes in a call head or a
  symbol: member/ctor/field heads, Clojure 1.12 array class symbols and method
  values, the class-or-namespace decision for a qualified non-var name, and the
  core arithmetic/cast rewrites. Answers names and forms; never analyzes."
  (:require [jolt.host :refer [resolve-global resolve-class-hint host-class-name?
                               namespace-for ns-shaped-name? late-bound-namespace?
                               allow-unresolved-vars? compile-ns invoke-rewriter
                               form-sym? form-sym-name form-sym-ns form-sym-meta
                               deftype-ctor-class]]
            [jolt.analyzer.diagnostics :refer [analysis-error as-analysis-diagnostic deny-private]]))

;; A `.-field` head: `(.-field target)` is field access (the dash signals field
;; access to the host-call dispatcher). analyze-set! and analyze-list both read
;; it.
(defn field-head? [nm]
  (and (> (count nm) 2) (= ".-" (subs nm 0 2))))

;; Host interop method call. `(.method target arg*)` — a head that
;; starts with "." but not ".-" (field access stays punted). Analyzes to a
;; :host-call node; the Chez back end lowers it to a jolt-host-call dispatch.
(defn method-head? [nm]
  (and (> (count nm) 1)
       (= "." (subs nm 0 1))
       (not (= "-" (subs nm 1 2)))     ; .-field is field access
       (not (= "." (subs nm 1 2)))))   ; .. is the threading macro, not .method

;; A constructor head: `Class.` — a symbol ending in "." (but not the member
;; access `.method` / `..` forms). `(Class. args*)` builds an instance.
(defn ctor-head? [nm]
  (and (> (count nm) 1)
       (= "." (subs nm (dec (count nm)) (count nm)))
       (not (= "." (subs nm 0 1)))))

;; ---- Clojure 1.12 qualified methods and array class symbols ----------------
;; The JVM descriptor letter of each primitive an array class symbol may name
;; (long/2 is long[][], "[[J").
(def ^:private array-prim-letters
  {"boolean" "Z" "byte" "B" "char" "C" "short" "S" "int" "I" "long" "J"
   "float" "F" "double" "D"})

;; `Component/N` names an N-dimensional array class (Compiler.maybeArrayClass):
;; a qualified symbol whose name is ONE digit 1-9.
(defn array-class-dims [nm]
  (when (and (= 1 (count nm)) (contains? #{"1" "2" "3" "4" "5" "6" "7" "8" "9"} nm))
    (parse-long nm)))

;; The JVM name of the array class `cname/dims` names — "[[J" for long/2,
;; "[Ljava.lang.String;" for String/1 — or nil when cname is no class. The
;; component resolves the way a class symbol does: a primitive, an auto-imported
;; or :import-ed class, a deftype, or a fully-qualified name.
(defn array-class-name [ctx cname dims]
  (let [prefix (apply str (repeat dims "["))
        letter (get array-prim-letters cname)]
    (if letter
      (str prefix letter)
      (let [own (deftype-ctor-class ctx cname)
            r (when-not own (resolve-global ctx (symbol cname)))
            fqn (cond own own
                      (= :class (:kind r)) (:name r)
                      (resolve-class-hint cname) (resolve-class-hint cname)
                      (host-class-name? ctx cname) cname
                      :else nil)]
        (when fqn (str prefix "L" fqn ";"))))))

;; Fresh parameter names for a synthesized method-value fn. The `__qm` suffix
;; keeps them out of the way of any name the method's class symbol could use.
(defn- qm-params [n] (mapv #(symbol (str "p" % "__qm")) (range n)))

;; `Class/new` and `Class/.method` in VALUE position (Clojure 1.12 method values)
;; are fns. With :param-tags (^[long String] Foo/.bar) the arity is known, so the
;; fn calls the member the tags pick; without them the fn is variadic and reaches the
;; member reflectively, which is what the JVM compiles an unresolved method value
;; to. The forms are analyzed like any written fn.
(defn method-value-form [cname mname ptags]
  (let [csym (symbol cname)
        ctor? (= mname "new")
        n (when (vector? ptags) (count ptags))]
    (if n
      (let [ps (qm-params n)]
        (if ctor?
          (list 'fn* ps (apply list 'new csym ps))
          (let [t (symbol "target__qm")]
            (list 'fn* (into [t] ps)
                  (apply list (with-meta (symbol cname mname) {:param-tags ptags}) t ps)))))
      (let [a (symbol "args__qm")]
        (if ctor?
          (list 'fn* ['& a]
                (list (symbol "clojure.lang.Reflector" "invokeConstructor")
                      csym (list (symbol "clojure.core" "to-array") a)))
          (let [t (symbol "target__qm")]
            (list 'fn* [t '& a]
                  (list (symbol "clojure.lang.Reflector" "invokeInstanceMethod")
                        t (subs mname 1) (list (symbol "clojure.core" "to-array") a)))))))))

;; The namespace half of a qualified, non-var `ns/nm` that the host-static and
;; ctor arms may take as a class: `ns` itself, or, where a miss stays late-bound,
;; the namespace an alias names (an alias is lexical, so it is resolved here, and
;; the miss at the call names the namespace whatever *ns* is then). Raises the
;; JVM's compile-time errors (Compiler.resolveIn) instead when `ns` cannot be a
;; class: "No such namespace" for a namespace-shaped name that names nothing
;; loaded, "No such var" for an alias or loaded namespace that lacks the var. The
;; symbol arm and the zero-arg (ns/nm) and (ns/new …) call arms share it, so
;; `(s/nope)` is the same compile error as `(s/nope 1)` and `s/nope`.
;; A registered class wins over the shape: (defrecord point [x]) makes
;; `point/create` a static call however lowercase the name, as the JVM's
;; macroexpand1 finds the class before resolveIn ever runs.
;; A bare name THIS namespace maps to a class, a type it defines or an import, is
;; that class in full, as a bare (Name. …) is (analyze-ctor): R/create in the
;; ns that defined or imported R is that R's, whichever other R was defined since,
;; and a record named like a host class (Date) keeps its statics apart from it.
(defn static-class-ns [ctx ns nm]
  (let [target (namespace-for ctx ns)
        own (deftype-ctor-class ctx ns)]
    (cond
      own own
      (host-class-name? ctx ns) ns
      (and (ns-shaped-name? ns) (not target))
        (analysis-error :analyze/unknown-namespace
         (str "No such namespace: " ns)
         {:jolt.error/symbol (str ns "/" nm)
          :jolt.error/namespace ns
          :jolt.error/ns (compile-ns ctx)})
      (and target (not (late-bound-namespace? ctx target)) (not (allow-unresolved-vars?)))
        (analysis-error :analyze/no-such-var
         (str "No such var: " ns "/" nm)
         {:jolt.error/symbol (str ns "/" nm)
          :jolt.error/namespace target
          :jolt.error/ns (compile-ns ctx)})
      :else (or target ns))))

;; The wrapping unchecked-* name a core arithmetic op rewrites to under
;; *unchecked-math*, or nil. n is the full item count (head + args); unary - is a
;; negate.
;;
;; The -int family rewrites too, to clojure.core's private __unchecked-*-int
;; natives: the JVM compiler casts an -int op's operands with
;; RT.uncheckedIntCast under *unchecked-math* and with the checked RT.intCast
;; otherwise, so (unchecked-add-int 2147483648 0) wraps in such a file and
;; raises in any other. Only at the op's own arity; another is left to raise.
(def ^:private unchecked-int-ops
  {"unchecked-add-int" [3 "clojure.core/__unchecked-add-int"]
   "unchecked-subtract-int" [3 "clojure.core/__unchecked-subtract-int"]
   "unchecked-multiply-int" [3 "clojure.core/__unchecked-multiply-int"]
   "unchecked-divide-int" [3 "clojure.core/__unchecked-divide-int"]
   "unchecked-remainder-int" [3 "clojure.core/__unchecked-remainder-int"]
   "unchecked-inc-int" [2 "clojure.core/__unchecked-inc-int"]
   "unchecked-dec-int" [2 "clojure.core/__unchecked-dec-int"]
   "unchecked-negate-int" [2 "clojure.core/__unchecked-negate-int"]})

(defn unchecked-arith [hname n]
  (cond
    ;; The JVM inlines + and * only from two args up (:inline-arities >1?), so
    ;; (+ a), (+) and (*) stay the ordinary fns; - inlines from one, as a negate.
    (= hname "+") (when (>= n 3) "unchecked-add")
    (= hname "*") (when (>= n 3) "unchecked-multiply")
    (= hname "-") (cond (= n 2) "unchecked-negate" (>= n 3) "unchecked-subtract")
    (= hname "inc") "unchecked-inc"
    (= hname "dec") "unchecked-dec"
    :else (when-let [[arity target] (get unchecked-int-ops hname)]
            (when (= n arity) target))))

;; The form an unchecked-arith rewrite analyzes: the op over the call's args, and
;; past two args the left-nested pairs clojure.core's nary-inline expands to, since
;; unchecked-add/-subtract/-multiply take exactly two: (+ a b c) is
;; (unchecked-add (unchecked-add a b) c).
(defn unchecked-form [unm args]
  (let [op (symbol unm)]
    (if (and (> (count args) 2)
             (contains? #{"unchecked-add" "unchecked-subtract" "unchecked-multiply"} unm))
      (reduce (fn [acc a] (list op acc a)) (list op (first args) (second args)) (drop 2 args))
      (cons op args))))

;; A clojure.core numeric cast (double/long/int/float/byte/short of one arg)
;; becomes a :coerce node carrying the checked runtime helper, so it feeds the
;; numeric lattice like a ^double/^long hint: (* (double x) 2.0) emits fl*. The
;; helper preserves clojure.core's full JVM semantics (checked, not bare
;; jolt->fl). float -> its own :float kind (a jfloat, which an arithmetic op
;; takes as the double it widens to: jolt.passes.numeric); int ->
;; long-kind (Jolt's integer-box model), routing to jolt-int-cast so the JVM int
;; range is still enforced. Returns {:kind .. :cast-fn ..} or nil. n is the full
;; item count (head + args).
(defn num-cast [hname n]
  (when (= n 2)
    (cond (= hname "double") {:kind :double :cast-fn "jolt-double"}
          (= hname "long")   {:kind :long   :cast-fn "jolt-long-cast"}
          (= hname "int")    {:kind :long   :cast-fn "jolt-int-cast"}
          (= hname "float")  {:kind :float  :cast-fn "jolt-float"}
          ;; byte/short narrow to a RANGE, so their answer is a fixnum on every
          ;; tower jolt has (jolt-checked-cast returns a value inside [lo,hi] or
          ;; throws) — :long, the same kind `int` takes, and for the same reason.
          ;; Being in this table is what keeps (byte v) from costing more than the
          ;; store it feeds: outside it, a var-deref + jolt-invoke1 wrap
          ;; jolt-byte-cast's two fixnum compares for 17.9ns an element, in exactly
          ;; the shape every byte-filling loop is written in.
          (= hname "byte")   {:kind :long   :cast-fn "jolt-byte-cast"}
          (= hname "short")  {:kind :long   :cast-fn "jolt-short-cast"}
          ;; char is a cast too, but its answer is not a numeric operand: kind
          ;; nil, which numeric/an and the back end's cond read as "no kind";
          ;; types.clj's :coerce arm answers :truthy (a char's type) for a cast
          ;; with no kind, never the operand's type. Being a :coerce node is what
          ;; lets a proven-double operand take the inline window (:fl-arg).
          (= hname "char")   {:kind nil     :cast-fn "jolt-char"}
          ;; the unchecked casts are casts too: a primitive long/int on the JVM,
          ;; so the result feeds the :long lattice the same way. Their wrap
          ;; result can be a bignum past the 61-bit fixnum, which is the case
          ;; every :long consumer already guards (the jolt-l* fixnum? tests) —
          ;; the same reason a ^long param is admitted. Before this they were
          ;; ordinary var calls and left every loop counter they fed untyped.
          (= hname "unchecked-long") {:kind :long :cast-fn "jolt-unchecked-long"}
          (= hname "unchecked-int")  {:kind :long :cast-fn "jolt-unchecked-int"}
          (= hname "unchecked-float") {:kind :float :cast-fn "jolt-unchecked-float"})))

;; The compile-time hook over calls through a var (jolt.host/invoke-rewriter,
;; nil unless something bound jolt.host/*invoke-rewrite*): (f var-ns var-name
;; form) answers the form to analyze instead, or nil. Resolved only when a hook
;; is bound, so an ordinary call pays one deref, never a resolution.
(defn invoke-rewrite [ctx head form]
  (when-let [f (invoke-rewriter)]
    (let [r (resolve-global ctx head)]
      (when (= :var (:kind r))
        (f (:ns r) (:name r) form)))))

;; class names that catch everything (the JVM root types); a (catch Throwable e …)
;; clause matches any thrown value unconditionally.
(def ^:private catch-all-names #{"Throwable" "java.lang.Throwable" "Object" "java.lang.Object"})

;; The catch clauses as ONE form over the caught value `evar`: a nested-if chain
;; testing each clause's class in order, re-throwing when none matches.
(defn catch-dispatch-form [evar catches]
  (reduce
    (fn [else cl]
      (let [cform (nth cl 1)
            ;; the binding has the caught class, as the JVM's catch local does,
            ;; so a host call on it resolves (hints.clj node-jclass)
            bindsym (let [b (nth cl 2) m (form-sym-meta b)]
                      (if (and (form-sym? cform) (not (and (map? m) (get m :tag))))
                        (with-meta b (assoc (if (map? m) m {}) :tag cform))
                        b))
            bodyf (drop 3 cl)
            ;; clojure.core-qualified: a ns that excludes (or
            ;; :only-omits) let/or/instance? and defines its
            ;; own must still get core's here (jolt#1095).
            letform (cons 'clojure.core/let (cons (vector bindsym evar) bodyf))
            fullname (when (form-sym? cform) (form-sym-name cform))
            catch-all? (or (not (form-sym? cform))
                           (contains? catch-all-names fullname))]
        (if catch-all?
          letform
          (list 'if (list 'clojure.core/or
                          (list 'clojure.core/instance? cform evar)
                          (list 'clojure.core/__catch-broad? fullname evar))
                letform else))))
    (list 'throw evar)
    (reverse catches)))

;; What an :inline or :inline-arities fn threw, as the diagnostic the analyzer
;; would make of it, naming the call's head as written: the reference compiles
;; the inlining as part of the call, so its CompilerException does.
(defn- inline-fault [head e]
  (let [d (as-analysis-diagnostic e)]
    (if (identical? d e)
      e
      (ex-info (ex-message d) (assoc (ex-data d) :clojure.error/symbol head) (ex-cause d)))))

(defn inline-expansion
  "[form]: the expansion of a direct call through a var carrying :inline
  metadata, boxed so a nil expansion still inlines (as Compiler.isInline's
  does); nil when the call does not inline. Checks the private-var rule before
  calling :inline-arities or the inline fn. When :inline-arities is present it
  gates which argument counts inline."
  [ctx head items shadowed]
  (when (and (form-sym? head) (not shadowed))
    (let [r (resolve-global ctx head)]
      (when (= :var (:kind r))
        (when (form-sym-ns head) (deny-private head r true))
        (when-let [inline-fn (:inline r)]
          (let [arities (:inline-arities r)
                nargs (dec (count items))]
            (try
              (when (or (nil? arities) (arities nargs))
                [(apply inline-fn (rest items))])
              (catch Throwable e (throw (inline-fault head e))))))))))
