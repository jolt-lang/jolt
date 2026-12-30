;;   Portions of this file are from Clojure's src/clj/clojure/core.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

;; clojure.core — macro tier. Macros expressed in Clojure (defmacro + syntax-quote).
;; Loaded after the fn tiers, so a macro here may use any already-frozen core
;; fn/macro.
;;
;; IMPORTANT — only macros NOT used by the self-hosted compiler (jolt-core/jolt/*)
;; or by the earlier overlay tiers belong here. Those needed earlier
;; (and/or/when/when-not/when-let/cond/case/doseq/declare/cond->/->) are defmacros
;; in 00-syntax.clj, which loads first. Everything here is user-facing.
;;
;; Migration: remove the host core-X macro fn AND its core-macro-names entry when
;; moving a macro here (defmacro installs the :macro flag itself).

(defmacro comment [& body] nil)

;; with-out-str: capture everything the body prints to *out* and return it as a
;; string. __with-out-str (clojure.core) runs the thunk with the output captured.
;; The bare try is the same guard locking carries: the reference's with-out-str
;; expands through `binding`, which is a try/finally, so a recur may not cross it.
;; Without it jolt's capture thunk became the recur target and
;; (loop [] (with-out-str (recur))) spun forever.
(defmacro with-out-str [& body]
  `(__with-out-str (fn* [] (try ~@body))))

;; defmulti/defmethod are sugar over defmulti-setup/defmethod-setup (ctx-capturing
;; clojure.core fns) so they compile as plain invokes. name/mm are passed quoted;
;; the dispatch fn, options, and dispatch value evaluate normally, and the method
;; body becomes a compiled (fn …).
;; Clojure allows (defmulti name docstring? attr-map? dispatch-fn & options). The
;; docstring and attr-map join the name's own metadata on the def, as the JVM merges
;; them: the docstring over the attr-map's :doc, both over what is on the name.
(defmacro defmulti [name & args]
  (let [docstring (when (string? (first args)) (first args))
        args (if docstring (rest args) args)
        attr-map (when (and (map? (first args)) (not (symbol? (first args)))) (first args))
        args (if attr-map (rest args) args)
        m (if docstring (assoc (or attr-map {}) :doc docstring) attr-map)
        name (if m (with-meta name (conj (or (meta name) {}) m)) name)
        dispatch (first args)
        opts (rest args)
        _ (when (= 1 (count opts))
            (throw (Exception. "The syntax for defmulti has changed. Example: (defmulti name dispatch-fn :default dispatch-value)")))
        _ (when-not (every? #{:default :hierarchy} (keys (apply hash-map opts)))
            (throw (IllegalArgumentException. "Only these options are valid: :default, :hierarchy")))
        ;; qualify with the EXPANSION ns: a defmulti deferred inside a fn (a
        ;; deftest body) must still define in the ns it was written in.
        qname (symbol (str (clojure.core/ns-name clojure.core/*ns*))
                      (clojure.core/name name))]
    ;; (def ~name) declares at ANALYSIS time (analyze-def interns the cell), so
    ;; a reference later in the same top-level form resolves under strict
    ;; analysis — the JVM's defmulti interns the same way by expanding through
    ;; def. defmulti-setup then fills the root; declare never resets one.
    ;; defmulti returns the var (JVM), not the multifn value defmulti-setup returns.
    `(do (def ~name) (defmulti-setup (quote ~qname) ~dispatch ~@opts) (var ~name))))

(defmacro defmethod [mm dispatch-val & fn-tail]
  ;; the expansion ns rides along so a deferred defmethod resolves its multifn
  ;; against the ns it was written in (aliases and refers included).
  `(defmethod-setup (quote ~mm) ~dispatch-val (fn ~@fn-tail)
                    ~(str (clojure.core/ns-name clojure.core/*ns*))))

;; Multimethod table ops are FUNCTIONS (JVM parity): the multifn VALUE carries
;; its method/prefer tables, so they take the value directly — the same shape
;; methods/get-method always used — and work under apply/map/partial. The *-setup
;; host fns take the value; the old name-quoting was incidental.
(defn prefer-method [mm dval-a dval-b]
  (prefer-method-setup mm dval-a dval-b))

(defn remove-method [mm dval]
  (remove-method-setup mm dval))

(defn remove-all-methods [mm]
  (remove-all-methods-setup mm))

;; methods/get-method take the multimethod VALUE (Clojure semantics); the setup
;; uses it directly, so a bare multifn ref works from a compiled fn in any
;; namespace.
(defn get-method [mm dval]
  (get-method-setup mm dval))

(defn methods [mm]
  (methods-setup mm))

;; prefers reads the store off the multifn VALUE.
(defn prefers [mm]
  (prefers-setup mm))

;; A protocol's identity is its defining namespace plus its name: two protocols
;; named alike in different namespaces are distinct interfaces on the JVM, so
;; their impls must not share a dispatch table. protocol-key-of resolves the
;; symbol through :refer and :as and answers the key the protocol was defined
;; with; a symbol naming no protocol — a host class or interface (Object,
;; java.util.Map, an :import-ed clojure.lang.ILookup) — keeps its bare name,
;; which is how the tags a value reports are spelled.
(defn- protocol-key [sym]
  (or (jolt.host/protocol-key-of sym) (name sym)))

;; deftype, defrecord, reify and extend-type/extend-protocol dispatch on names,
;; not on a generated interface, so a head that names nothing at all used to
;; expand anyway, its methods filed under a name no value ever carries: datahike's
;; (defrecord DB ... data/EqualityPartition ...) loaded against a clojure.data
;; with no such protocol (jolt-cad). The JVM resolves each head when it compiles
;; the form, and this refuses what it would, with its messages:
;;
;;   - a bare name that is no protocol, var or class: "Unable to resolve symbol".
;;     A class is what the analyzer takes as one: an :import (jolt records any
;;     import, modelled or not), the default imports (all of which jolt
;;     models), and the short name of any class jolt registers or deftype it
;;     has seen (Map, StringWriter: the implicit imports, which the analyzer
;;     also lets a bare reference reach). So this costs no program the JVM loads.
;;   - ns/name whose namespace half is an undotted name that is no alias or
;;     loaded namespace: "No such namespace". A DOTTED namespace that is not
;;     loaded is let through: the JVM loads some at startup that jolt loads on
;;     demand, and such a head keeps its bare name, the host interface's tag,
;;     as before. One that is loaded, lacking the var: "No such var". Unlike a
;;     qualified reference in code, which the analyzer may leave late-bound, a
;;     head is read HERE: the key its methods are filed under is fixed as the
;;     form expands, so a var that does not exist yet could never be the one
;;     they dispatch on. jolt.host alone stays exempt, as everywhere.
;;
;; A dotted, unqualified name (java.util.RandomAccess, clojure.lang.IFn, a
;; protocol's class spelling) stays accepted whether or not jolt models the
;; class. The JVM would throw ClassNotFoundException for one that does not exist,
;; but jolt cannot tell an interface it does not model from one that is not
;; there, and libraries name unmodelled JVM interfaces routinely; their methods
;; then answer by name, as they always have. *allow-unresolved-vars* lifts the
;; check, as it does for any other reference.
(defn- check-unresolved-impl-head [sym fail]
  (let [ns-part (namespace sym)]
    (if (nil? ns-part)
      (when-not (or (some #{\.} (name sym)) (jolt.host/host-class-name? (name sym)))
        (fail :analyze/unresolved-symbol
              (str "Unable to resolve symbol: " (name sym) " in this context")
              {:jolt.error/suggestions []}))
      (let [target (or (get (ns-aliases *ns*) (symbol ns-part))
                       (find-ns (symbol ns-part)))]
        (cond
          (and (nil? target) (not (some #{\.} ns-part)))
          (fail :analyze/unknown-namespace (str "No such namespace: " ns-part)
                {:jolt.error/namespace ns-part})
          (and target (not= "jolt.host" (str (ns-name target))))
          (fail :analyze/no-such-var (str "No such var: " sym)
                {:jolt.error/namespace (str (ns-name target))}))))))

;; A head that DOES resolve must resolve to a protocol, a class or a
;; definterface (whose var definterface marks :jolt/interface). A var holding
;; anything else is refused (:analyze/invalid-impl-head): in a protocol slot,
;; "<value> is not a protocol", as the JVM's extend says (its deftype and reify
;; die on a NullPointerException instead); for extend-type's type,
;; "Unable to resolve classname", as the JVM says. An UNBOUND var is how a
;; protocol defined earlier in the same fn, let or when body looks here: the
;; defprotocol has not run when this form expands, so its key is not known.
;; deftype, defrecord and reify refuse it, as the JVM does. extend-type and
;; extend-protocol (slot :extend) do not: the JVM's extend reads the protocol
;; at run time, so there the var is returned and the key is looked up when the
;; form runs (extend-protocol-key). Before this, the methods filed under the
;; bare name and every call answered "No implementation of method".
(defn- check-var-impl-head [sym r slot fail]
  (let [bound (bound? r)]
    (cond
      (or (:jolt/interface (meta r)) (and bound (jolt.host/class-object? @r))) nil
      (and (= slot :extend) (not bound)) r
      :else (fail :analyze/invalid-impl-head
                  (cond (= slot :class) (str "Unable to resolve classname: " sym)
                        bound (str @r " is not a protocol")
                        :else (str r " is not a protocol: it is unbound when this form expands"))
                  {:jolt.error/var (str r)}))))

(defn- check-impl-head
  ([sym] (check-impl-head sym :protocol))
  ([sym slot]
   (when (and (symbol? sym)
              (not (jolt.host/protocol-key-of sym))
              (not (jolt.host/allow-unresolved-vars?)))
     (let [r (try (clojure.core/resolve sym) (catch Throwable _ nil))
           fail (fn [kind msg extra]
                  (throw (ex-info msg (merge {:jolt.error/kind kind
                                              :jolt.error/type :analysis-error
                                              :jolt.error/symbol (str sym)
                                              :jolt.error/ns (str *ns*)}
                                             extra))))]
       (cond
         (nil? r) (check-unresolved-impl-head sym fail)
         (var? r) (check-var-impl-head sym r slot fail))))))

;; The head as protocol-key files it, once check-impl-head has let it through.
(defn- checked-protocol-key [sym]
  (check-impl-head sym)
  (protocol-key sym))

;; extend-type's protocol key: the key itself, or, for a var still unbound when
;; the form expands (a defprotocol earlier in the same body), a form that looks
;; the key up when the extend runs and, if the var holds no protocol by then,
;; throws what the JVM's extend does: "1 is not a protocol", or
;; "Unbound: #'user/P is not a protocol".
(defn- extend-protocol-key [sym]
  (let [v (check-impl-head sym :extend)]
    (if v
      (let [fq (symbol (subs (str v) 2))]
        `(or (jolt.host/protocol-key-of '~fq)
             (throw (IllegalArgumentException.
                     (str (if (bound? (var ~fq)) @(var ~fq) ~(str "Unbound: " v))
                          " is not a protocol")))))
      (protocol-key sym))))

;; instance? stays a MACRO: jolt class names (and host-shim class names registered
;; via __register-class-ctor!) don't uniformly evaluate to values, so a bare
;; class-name symbol is passed QUOTED to the ctx-capturing checker. A LIST in type
;; position is a class-valued expression (Class/forName "[C") — evaluate it. A LOCAL
;; in &env may hold a class value from (let [c java.util.Map] (instance? c x)). A
;; symbol resolving to a var that HOLDS A CLASS VALUE also evaluates. instance? is
;; a macro so it can quote a bare class name, but the analyzer resolves a
;; value-position reference — (partial instance? SomeClass) — to clojure.core/
;; instance-check (the fn this expands to), so instance? works as a value for a
;; class that evaluates to a Class (java.*/clojure.lang.*); only a bare deftype/
;; shim name passed as a value can't (no evaluable Class).
;; A symbol naming a PROTOCOL passes its ns-qualified key instead of the bare
;; name, so (instance? Shape x) asks about the Shape of THIS namespace — the JVM
;; resolves the same symbol to one specific generated interface.
;; A type argument that is not a class name the macro resolves itself -- a local,
;; an expression, a protocol's var (ns/P, or a bare P naming it; its value is the
;; protocol's map), any non-symbol -- is cast to Class at run time, as the JVM's
;; isInstance does (jolt.host/class-arg). A protocol's INTERFACE, the dotted
;; my.ns.P, is a class name.
(defmacro instance? [t x]
  (let [local? (or (seq? t) (contains? &env t) (not (symbol? t)))
        pkey (when (and (symbol? t) (not local?)) (jolt.host/protocol-key-of t))
        pvar? (and pkey (or (namespace t) (not (some #(= % \.) (name t)))))]
    (cond
      (or local? pvar?) `(instance-check (jolt.host/class-arg ~t) ~x)
      pkey `(instance-check ~pkey ~x)
      ;; an array class symbol (String/1, long/2) evaluates to its Class
      (and (symbol? t) (namespace t) (contains? #{"1" "2" "3" "4" "5" "6" "7" "8" "9"} (name t)))
      `(instance-check ~t ~x)
      :else
      ;; what the symbol names: the class of a class mapping, the value a var
      ;; holds ((def C SomeClass) -- resolve keeps the var), else the symbol
      (let [v (clojure.core/resolve t)
            held (cond (nil? v) t
                       (and (var? v) (clojure.core/bound? v)) (clojure.core/var-get v)
                       :else v)]
        (cond
          (jolt.host/class-object? held) `(instance-check ~t ~x)
          ;; a plain value names no class: it is what is cast
          (some #(% held) [nil? string? number? keyword?])
          `(instance-check (jolt.host/class-arg ~t) ~x)
          :else `(instance-check (quote ~t) ~x))))))

;; Take x's monitor for the duration of body (futures/agents/threads share one
;; heap, so this is a real per-object lock), releasing on any exit.
;;
;; The bare try costs nothing — with no catch and no finally, emit-try emits the
;; body and nothing else — and it is what keeps `recur` honest. The reference's
;; locking IS a try/finally, so a recur may not cross it; jolt's thunk is a
;; fiber-scheduling requirement (an OS mutex has thread granularity and a fiber
;; is not a thread — java/concurrency.ss), and without the try that thunk quietly
;; became the recur TARGET: (loop [] (locking o (recur))) spun forever instead of
;; being refused.
(defmacro locking [x & body]
  ;; the thunk is no class of the reference's (it has a let and a try), so it
  ;; names nothing (jolt.analyzer *objx*)
  `(jolt.host/with-monitor ~x (~(with-meta 'fn* {:jolt/same-objx true}) [] (try ~@body))))

;; STM macros over the host transaction seams (refs.ss). sync keeps the
;; reference's (sync flags & body) shape — flags are ignored, like the JVM.
(defmacro sync [flags & body]
  `(clojure.core/__sync-call (fn* [] ~@body)))

;; dosync: run body in a serialized transaction (single global mutex).
(defmacro dosync [& body]
  `(clojure.core/__sync-call (fn* [] ~@body)))

;; io!: inside a transaction, throws WITHOUT evaluating body; an optional
;; leading literal string is the exception message.
(defmacro io! [& body]
  (let [message (when (string? (first body)) (first body))
        body (if message (rest body) body)]
    `(if (clojure.core/__txn-running?)
       (throw (new IllegalStateException ~(or message "I/O in transaction")))
       (do ~@body))))

;; defonce: define name only if it isn't already bound to a non-nil root;
;; returns the existing var untouched otherwise.
;; time: evaluate expr, print how long it took, return the value. Matches the
;; reference macro on both counts it is observed by.
;;
;; The clock is the MONOTONIC nanosecond one, divided to fractional milliseconds,
;; as (System/nanoTime) is there. It used to be current-time-ms — the epoch wall
;; clock — which reported whole milliseconds, so anything faster than 1 ms timed as
;; "0 msecs", and could run backwards across a clock adjustment and print a negative
;; elapsed. (The comment here claimed current-time-ms was monotonic; it is not.)
;;
;; And it prints with prn, not println, so the line is the QUOTED string the
;; reference emits — "Elapsed time: 0.004583 msecs" — which is what a caller
;; comparing jolt's output against Clojure's sees.
(defmacro time [expr]
  `(let [start# (current-time-ns)
         ret# ~expr]
     (prn (str "Elapsed time: " (/ (double (- (current-time-ns) start#)) 1000000.0) " msecs"))
     ret#))

;; with-redefs: temporary root rebinding, restored on exit (incl. throw).
;; Builds (hash-map (var n1) v1 ...) — a call form, since map-literal forms
;; can't carry call forms as keys.
(defmacro with-redefs [bindings & body]
  (let [pairs (reduce (fn [acc p] (conj (conj acc `(var ~(first p))) (second p)))
                      [] (partition 2 bindings))]
    `(with-redefs-fn (hash-map ~@pairs) (fn [] ~@body))))

;; Fresh free-standing var cells bound as locals; read/write with
;; var-get/var-set. The cells come from the host seam __local-var.
;;
;; The init goes into a THREAD BINDING, not the cell's root — Clojure's expansion
;; is Var/create + setDynamic followed by pushThreadBindings, and var-set (Var.set)
;; only ever writes a thread binding. Rooting them instead left the locals
;; thread-bound? false and only worked because var-set used to fall back to a root
;; write. The frame is scoped like `binding`'s, so leaving the form — by a throw as
;; much as by returning — unbinds them again.
(defmacro with-local-vars [bindings & body]
  (let [ps (partition 2 bindings)
        binds (reduce (fn [acc p] (conj (conj acc (first p)) `(__local-var))) [] ps)
        pairs (reduce (fn [acc p] (conj (conj acc (first p)) (second p))) [] ps)]
    `(let* [~@binds
            frame# (array-map ~@pairs)]
       (push-thread-bindings frame#)
       (try (do ~@body) (finally (pop-thread-bindings))))))

;; Canonical recursive expansion; closing goes through the host seam __close
;; (a map-like value's :close fn or a host file — no .close interop here).
(defmacro with-open [bindings & body]
  (if (zero? (count bindings))
    `(do ~@body)
    `(let [~(first bindings) ~(second bindings)]
       (try
         (with-open ~(vec (drop 2 bindings)) ~@body)
         (finally (__close ~(first bindings)))))))

;; Binds *math-context* to a java.math.MathContext, expanding as the JVM's does;
;; BigDecimal arithmetic in the dynamic scope rounds its results to it (default
;; HALF_UP, MathContext's). The rounding mode names a RoundingMode field; a
;; keyword spelling (:half-even) is accepted too and names the same field.
(defmacro with-precision [precision & exprs]
  (let [[body rm] (if (= :rounding (first exprs))
                    (let [r (second exprs)
                          r (if (keyword? r) (symbol (.toUpperCase (.replace (name r) "-" "_"))) r)]
                      [(drop 2 exprs) `((. java.math.RoundingMode ~r))])
                    [exprs nil])]
    `(binding [clojure.core/*math-context* (java.math.MathContext. ~precision ~@rm)]
       ~@body)))

(defmacro with-bindings [binding-map & body]
  `(with-bindings* ~binding-map (fn [] ~@body)))

(defmacro bound-fn [& fntail]
  `(bound-fn* (fn ~@fntail)))

(defmacro defonce [name & body]
  ;; Must NOT reference clojure.core/resolve (a tree-shake bail ref).
  ;; Use jolt.host/find-var — a bare var-cell lookup with no alias resolution.
  ;; The ns/name strings are computed at expansion time.
  ;;
  ;; A leading docstring is accepted, so defonce takes the same
  ;; (sym doc-string? init) shape `def` does. clojure.core's defonce is [name expr]
  ;; only, which makes (defonce x "doc" 42) an arity error there rather than a
  ;; different meaning — so accepting it is a superset, not a divergence. ^meta on
  ;; the name rides along either way, since the expansion hands the symbol to `def`
  ;; untouched.
  (let [ns-str (str (clojure.core/ns-name clojure.core/*ns*))
        n-str (clojure.core/name name)
        n (clojure.core/count body)
        ;; Two forms with a string first is the docstring shape; one form is the
        ;; init — and a lone string IS the init, exactly as (def x "s") means.
        doc (clojure.core/when (clojure.core/and (clojure.core/= 2 n)
                                                 (clojure.core/string? (clojure.core/first body)))
              (clojure.core/first body))
        expr (clojure.core/if doc (clojure.core/second body) (clojure.core/first body))]
    (clojure.core/when-not (clojure.core/or (clojure.core/= 1 n) doc)
      (throw (new IllegalArgumentException
                  (str "defonce takes a name, an optional docstring and an init: "
                       "(defonce " n-str " doc-string? init)"))))
    `(if (jolt.host/find-var ~ns-str ~n-str)
       nil
       ~(clojure.core/if doc
          `(def ~name ~doc ~expr)
          `(def ~name ~expr)))))

;; Single arglist (Jolt defmacro is single-arity); the optional else defaults nil
;; via rest-destructuring.
(defmacro if-not [test then & [else]]
  `(if (not ~test) ~then ~else))

;; Macro-argument validation, the reference implementation verbatim: each
;; pred/message pair expands to a check that throws IllegalArgumentException
;; naming the calling macro (via &form) and the requirement. Private on the JVM,
;; but reachable there as @#'clojure.core/assert-args — the shape typedclojure
;; and other macro-heavy libraries use, and what this exists to serve.
(defmacro ^{:private true} assert-args
  [& pairs]
  `(do (when-not ~(first pairs)
         (throw (IllegalArgumentException.
                  (str (first ~'&form) " requires " ~(second pairs) " in " ~'*ns* ":" (:line (meta ~'&form))))))
     ~(let [more (nnext pairs)]
        (when more
          (list* `assert-args more)))))

;; Conditional binding macros: the name is bound ONLY in the taken branch (the
;; auto-gensym temp# tests the value; the else/empty branch sees the surrounding
;; scope). temp# is a single template-local gensym — referenced twice, same symbol.
(defmacro if-let [bindings then & [else]]
  (when-not (= 2 (count bindings))
    (throw (new IllegalArgumentException "if-let requires exactly 2 forms in binding vector")))
  (let [form (bindings 0) tst (bindings 1)]
    `(let [temp# ~tst]
       (if temp# (let [~form temp#] ~then) ~else))))

;; when-let lives in 00-syntax (not here): 20-coll uses it, which loads before this tier.

(defmacro if-some [bindings then & [else]]
  (when-not (= 2 (count bindings))
    (throw (new IllegalArgumentException "if-some requires exactly 2 forms in binding vector")))
  (let [form (bindings 0) tst (bindings 1)]
    `(let [temp# ~tst]
       (if (some? temp#) (let [~form temp#] ~then) ~else))))

(defmacro when-some [bindings & body]
  (when-not (= 2 (count bindings))
    (throw (new IllegalArgumentException "when-some requires exactly 2 forms in binding vector")))
  (let [form (bindings 0) tst (bindings 1)]
    `(let [temp# ~tst]
       (if (some? temp#) (let [~form temp#] ~@body) nil))))

(defmacro while [test & body]
  `(loop [] (when ~test ~@body (recur))))

;; n goes through long, as the reference's does: (dotimes [i 2.5] …) runs twice.
(defmacro dotimes [bindings & body]
  (let [i (bindings 0) n (bindings 1)]
    `(let [n# (long ~n)]
       (loop [~i 0]
         (when (< ~i n#) ~@body (recur (inc ~i)))))))

;; fresh-sym (a macro-body gensym round-tripped through str) is defined in
;; 00-syntax, which loads before this tier — reuse it.

;; Lazy-safe: take only the head via first (Clojure uses (seq coll), but Jolt's
;; eager seq would realize an infinite coll like (repeat nil) and hang).
(defmacro when-first [bindings & body]
  (let [[x xs] bindings]
    `(when-let [xs# (seq ~xs)]
       (let [~x (first xs#)]
         ~@body))))

;; doto threads a single fresh-bound value as the first arg of each form (side
;; effects), returning the value. A shared explicit gensym is needed because the
;; forms are built outside the let's template.
(defmacro doto [x & forms]
  (let [g (fresh-sym)
        steps (map (fn [f] (if (seq? f) (apply list (first f) g (rest f)) (list f g))) forms)]
    `(let [~g ~x] ~@steps ~g)))

;; Threading-with-rebinding macros. The binding pairs are spliced into a TEMPLATE
;; vector (so core-let sees a tuple form, not a runtime pvec value).
(defn- thread-binds [g steps]
  (reduce (fn [acc s] (conj (conj acc g) s)) [] (butlast steps)))

(defmacro as-> [expr name & forms]
  (let [pairs (reduce (fn [acc f] (conj (conj acc name) f)) [] (butlast forms))]
    `(let [~name ~expr ~@pairs] ~(if (empty? forms) name (last forms)))))

(defmacro some-> [expr & forms]
  (let [g (fresh-sym)
        steps (map (fn [f] `(if (nil? ~g) nil (-> ~g ~f))) forms)]
    `(let [~g ~expr ~@(thread-binds g steps)] ~(if (empty? steps) g (last steps)))))

(defmacro some->> [expr & forms]
  (let [g (fresh-sym)
        steps (map (fn [f] `(if (nil? ~g) nil (->> ~g ~f))) forms)]
    `(let [~g ~expr ~@(thread-binds g steps)] ~(if (empty? steps) g (last steps)))))

(defmacro cond->> [expr & clauses]
  (let [g (fresh-sym)
        steps (map (fn [pair] `(if ~(first pair) (->> ~g ~(second pair)) ~g))
                   (partition 2 clauses))]
    `(let [~g ~expr ~@(thread-binds g steps)] ~(if (empty? steps) g (last steps)))))

(defmacro assert [x & [message]]
  ;; *assert* is read at COMPILE time (JVM elides the check entirely when it is
  ;; false), so a false binding around the compile drops the assertion. The
  ;; message EXPRESSION evaluates at failure time, not at expansion — it may
  ;; embed runtime state.
  (when *assert*
    (if message
      `(when-not ~x
         (throw (new AssertionError (str "Assert failed: " ~message "\n" ~(pr-str x)))))
      `(when-not ~x (throw (new AssertionError ~(str "Assert failed: " (pr-str x))))))))

;; (pvalues e1 e2 ...) — each expression evaluated in parallel (pcalls).
(defmacro pvalues [& exprs]
  `(pcalls ~@(map (fn [e] `(fn [] ~e)) exprs)))

(defmacro delay [& body]
  `(make-delay (fn [] ~@body)))

(defmacro future [& body]
  `(future-call (fn [] ~@body)))

;; Build the fn* form via a template (a reader-list array): cons/list in a macro
;; body produce a plist the evaluator can't call as a form.
;; letfn itself is a macro in 00-syntax.clj expanding to the letfn* special form
;; (mutual recursion, which a plain (let* …) can't express); it lives there
;; because earlier tiers use it.

;; Dynamic binding: install a thread-binding frame of var->value (array-map keeps
;; var-get happy, unlike a phm), restore on exit.
(defmacro binding [bindings & body]
  (assert-args
    (vector? bindings) "a vector for its binding"
    (even? (count bindings)) "an even number of forms in binding vector")
  (if (= 2 (count bindings))
    ;; one var: pushed without the frame map (dyn-binding.ss jolt-push-binding1!).
    ;; let*, not do: a top-level do is split into separate top-level forms, which
    ;; would drop the record of this expansion an error report names
    `(let* []
       (jolt.host/push-binding1! (var ~(first bindings)) ~(second bindings))
       (try (do ~@body) (finally (pop-thread-bindings))))
    (let [pairs (reduce (fn [acc p] (conj (conj acc `(var ~(first p))) (second p)))
                        [] (partition 2 bindings))]
      `(let* [frame# (array-map ~@pairs)]
         (push-thread-bindings frame#)
         (try (do ~@body) (finally (pop-thread-bindings)))))))

;; condp: clauses are test-expr result-expr, or test-expr :>> result-fn (calls
;; result-fn on the truthy (pred test-expr value)); a lone trailing expr is the
;; default. The recursive emit builds a nested if chain.
(defmacro condp [pred expr & clauses]
  (let [gp (fresh-sym) ge (fresh-sym)
        emit (fn emit [args]
               (let [n (if (= :>> (second args)) 3 2)
                     clause (take n args)
                     more (drop n args)
                     cn (count clause)]
                 (cond
                   (= 0 cn) `(throw (new IllegalArgumentException (str "No matching clause: " ~ge)))
                   (= 1 cn) (first clause)
                   (= 2 cn) `(if (~gp ~(first clause) ~ge) ~(second clause) ~(emit more))
                   :else `(if-let [p# (~gp ~(first clause) ~ge)]
                            (~(nth clause 2) p#)
                            ~(emit more)))))]
    `(let [~gp ~pred ~ge ~expr] ~(emit clauses))))

;; --- protocols, records, types ---------------------------------------------
;; These emit Jolt's protocol/type special forms (protocol-dispatch,
;; register-method, make-reified, deftype).

(defn- type-body-error [msg]
  (throw (ex-info msg {:jolt.error/kind :analyze/invalid-type-body
                       :jolt.error/type :analysis-error})))

;; The specs of a deftype, defrecord or reify BODY, past its options: leading
;; keyword/value pairs. The reference reads neither option it takes, and refuses
;; any other. :jolt/field-methods is defrecord's to deftype (field-methods-opt).
(defn- drop-type-opts [body]
  (loop [b (seq body) bad []]
    (if (and b (keyword? (first b)))
      (recur (nnext b)
             (if (contains? #{:load-ns :no-print :jolt/field-methods} (first b)) bad (conj bad (first b))))
      (if (seq bad)
        (type-body-error (apply str "Unsupported option(s) - " (interpose " " bad)))
        b))))

;; X, a method spec of a type body, or an error when it is not one.
(defn- checked-method-spec [x]
  (if (and (symbol? (first x)) (vector? (second x)))
    x
    (type-body-error (str "Expected a method (name [params*] body*) in the type body, got: " (pr-str x)))))

;; Group a type body's specs into [[head spec spec ...] ...] runs: a symbol starts
;; a new group and a method goes in the current one. The reference takes any other
;; form for a head, and fails to cast it to a symbol. (extend-protocol uses
;; parse-extend-impls instead — it must treat a COMPUTED class type like
;; (Class/forName "[B"), a seq, as a head, which this would misread as a method.)
(defn- group-by-head [items]
  (reduce (fn [acc x]
            (cond
              (symbol? x) (conj acc [x])
              (and (seq? x) (seq acc)) (conj (pop acc) (conj (peek acc) (checked-method-spec x)))
              :else (type-body-error (str "Expected a protocol or interface name in the type body, got: " (pr-str x)))))
          [] items))

;; deftype, defrecord and reify read their specs as the reference's parse-impls
;; does: into a map from each interface or protocol head, as written, to the
;; methods after it. A head named twice keeps the LAST run of methods, in the
;; first one's place, and the earlier run is gone, every method of it.
(defn- impl-groups [items]
  (reduce (fn [acc g]
            (let [i (loop [i 0]
                      (cond (= i (count acc)) nil
                            (= (first (nth acc i)) (first g)) i
                            :else (recur (inc i))))]
              (if i (assoc acc i g) (conj acc g))))
          [] (group-by-head items)))

;; The descriptor a class file gives a method parameter or return of this hint, as
;; the JVM's ClassFormatError prints it: a primitive's letter, else the class with
;; dots. No hint is Object.
(defn- method-type-descriptor [tag]
  (let [t (when tag (str tag))
        prims {"long" "J" "double" "D" "int" "I" "boolean" "Z" "float" "F"
               "short" "S" "byte" "B" "char" "C" "void" "V"}]
    (cond
      (nil? t) "Ljava.lang.Object;"
      (get prims t) (get prims t)
      (some #{\.} t) (str "L" t ";")
      :else (str "Ljava.lang." t ";"))))

;; A method's parameter descriptors, the receiver left out.
(defn- method-param-descriptors [argv]
  (apply str (map (fn [p] (method-type-descriptor (:tag (meta p)))) (rest argv))))

;; deftype, defrecord and reify merge every method body sharing a NAME into one
;; multi-arity fn, which dispatches by argument count alone. Two methods of one
;; name, arity and parameter types are one method declared twice, which the JVM
;; refuses when it loads the class (ClassFormatError); jolt refuses it with the
;; JVM's message as the macro expands. Two that differ in a parameter's TYPE are
;; overloads the JVM tells apart -- gvec's Vec has Collection's (remove [_ o])
;; and List's (remove [_ ^int i]) -- and jolt cannot: the first declared answers
;; every call of that count (known-divergences :host-model), and the later one is
;; dropped here rather than emitted as a second same-arity clause the analyzer
;; rejects in a hand-written fn*.
;;
;; specs are method specs, (name [params] body*); the result maps each name to
;; the specs kept for it, in order. class-file names the class as the JVM's
;; message does.
(defn- merge-method-specs [class-file specs]
  (reduce (fn [m spec]
            (let [nm (name (first spec))
                  argv (nth spec 1)
                  prev (get m nm [])
                  same-count (filter (fn [s] (= (count (nth s 1)) (count argv))) prev)
                  sig (method-param-descriptors argv)]
              (cond
                (empty? same-count) (assoc m nm (conj prev spec))
                (some (fn [s] (= sig (method-param-descriptors (nth s 1)))) same-count)
                (throw (ex-info (str "Duplicate method name \"" nm "\" with signature \"("
                                     sig ")"
                                     (method-type-descriptor
                                       (or (:tag (meta (first spec)))
                                           (get {"toString" "String" "hashCode" "int"
                                                 "equals" "boolean"} nm)))
                                     "\" in class file " class-file)
                                {:jolt.error/kind :analyze/duplicate-method
                                 :jolt.error/type :analysis-error}))
                :else m)))
          {} specs))

;; The class file a deftype in the current namespace is written to, as the JVM's
;; message names it: the namespace munged into a package path, the type's name as
;; written.
(defn- type-class-file [tname]
  (str (apply str (map (fn [c] (cond (= c \-) \_ (= c \.) \/ :else c)) (str *ns*)))
       "/" (name tname)))
(defn- type-class-name [tname] (str (namespace-munge *ns*) "." (name tname)))

;; ->Name and map->Name carry the :arglists and :doc of the reference's factories,
;; whose fields past the twentieth are one rest parameter.
(defn- factory-arglist [fields]
  (let [ps (mapv (fn [f] (symbol (name f))) fields)]
    (if (> (count ps) 20) (conj (subvec ps 0 20) '& 'overage) ps)))
(defn- factory-name [sym arglist doc]
  (with-meta sym {:arglists (list 'quote (list arglist)) :doc doc}))

;; The reference's validate-fields, plus the illegal and the duplicate field its
;; class loader refuses, with the JVM's messages. a/b and & get the illegal name's
;; too: the JVM refuses both, in the factory fn it defines, with a message about
;; that fn. A Java field is named by the munged name,
;; so [a-b a_b] is one field twice. Jolt lowers fields to Scheme record slots
;; and positional constructor parameters, so two fields of one name collide even
;; when their primitive hints differ (the JVM's descriptor overload would load
;; there, but Chez codegen would not); reject duplicates by munged name.
(defn- validate-type-fields [tname fields]
  (let [fail (fn [msg]
               (throw (ex-info msg {:jolt.error/kind :analyze/invalid-type-fields
                                    :jolt.error/type :analysis-error})))]
    (when-not (vector? fields)
      (fail "No fields vector given."))
    (when (some (quote #{__meta __hash __hasheq __extmap}) fields)
      (fail "The names in #{__hash __meta __hasheq __extmap} cannot be used as field names for types or records."))
    (let [non-syms (filter (fn [f] (not (symbol? f))) fields)]
      (when (seq non-syms)
        (fail (apply str "defrecord and deftype fields must be symbols, " (str *ns*) "." (name tname)
                     " had: " (interpose ", " non-syms)))))
    (doseq [f fields]
      (when (or (namespace f) (= "&" (name f)) (some #{\.} (name f)))
        (fail (str "Illegal field name \"" f "\" in class " (type-class-file tname)))))
    (reduce (fn [seen f]
              (let [d (method-type-descriptor (:tag (meta f)))
                    d (if (= 1 (count d)) d (method-type-descriptor nil))
                    nm (munge (name f))]
                (when (contains? seen nm)
                  (fail (str "Duplicate field name \"" nm "\" with signature \"" d
                             "\" in class file " (type-class-file tname))))
                (conj seen nm)))
            #{} fields)))

;; clojure.core/maybe-destructured, for deftype/defrecord method params: a param
;; that is not a symbol becomes a gensym, destructured in a let the caller wraps
;; the body in. Returns [param-vector let-bindings]. core.logic's Substitutions
;; has (cons [this [k v]] …), and the JVM accepts it — deftype's own params are
;; not the fn macro's, so each definer desugars them itself. (reify and
;; extend-type reach fn directly and get this for free.)
(defn- destructured-params [argv]
  (loop [ps (seq argv) nps [] lets []]
    (if ps
      (if (symbol? (first ps))
        (recur (next ps) (conj nps (first ps)) lets)
        (let [g (fresh-sym)]
          (recur (next ps) (conj nps g) (conj (conj lets (first ps)) g))))
      [nps lets])))

;; deftype/defrecord rename each _ param to a fresh symbol so two of them don't
;; collide on the field binds, but _ is still a binding the body can read: on the
;; JVM it names the last _ param, as (fn [_ _] _) does. PARAMS is the method's
;; params as written, RENAMED the same vector after renaming.
(declare keep)
(defn- underscore-rebind [params renamed body]
  (let [g (last (keep (fn [[p r]] (when (= p (quote _)) r)) (map vector params renamed)))]
    (if g (list (list* 'clojure.core/let [(quote _) g] body)) body)))

;; Every symbol a destructuring pattern binds (a superset: an :or default's own
;; symbols come along, which only makes the mutable-field live-read rewrite skip
;; a name it would have rewritten). Used to shadow those names against the fields.
(defn- pattern-syms [x]
  (cond
    (symbol? x) (if (= (name x) "&") [] [x])
    (vector? x) (vec (mapcat pattern-syms x))
    (map? x) (vec (mapcat pattern-syms (vals x)))
    :else []))

;; deftype's own reader-meta strip: the reader yields a (with-meta sym m) form
;; for e.g. (deftype ^{:doc …} Foo …), so (name …) must see the bare symbol.
(defn- strip-with-meta-form [x]
  (if (and (seq? x) (symbol? (first x)) (= "with-meta" (name (first x))))
    (second x) x))

;; per-field TYPE HINT: ^Vec3 origin -> "Vec3" (a record type
;; name), ^:num x -> "num", else nil. Lets the inference know a field's
;; exact type up front, so reading it back carries that type (not :any) —
;; the key to fast nested-record code.
(defn- deftype-field-tag [f]
  (let [mt (meta f)]
    (cond (and mt (:tag mt)) (name (:tag mt))   ; symbol or string -> string
          (and mt (:num mt)) "num"
          :else nil)))

(def ^:private prim-tag-names
  #{"double" "long" "float" "int" "short" "byte" "char" "boolean"})
(defn- prim-field? [f] (contains? prim-tag-names (deftype-field-tag f)))
;; The public no-arg methods a defrecord's class has besides its own and Object's.
(def ^:private record-nullary-methods
  #{"clear" "count" "empty" "entrySet" "hasheq" "isEmpty" "iterator" "keySet" "meta"
    "seq" "size" "spliterator" "values"})
;; The names of the fields that the type also has a no-arg method for, from its
;; SPECS or INHERITED. (.f x) calls the method there and does not read the field
;; (jolt.host/field-read?).
(defn- same-named-methods [fields specs inherited]
  (let [nullary (into inherited (map (fn [s] (name (first s)))
                                     (filter (fn [s] (= 1 (count (nth s 1)))) specs)))]
    (vec (filter nullary (map name fields)))))
;; A method's local over immutable field F: a primitive to the JVM when F's hint
;; is one, unlike another hinted local (jolt.analyzer.hints/binding-pcast).
(defn- field-local [f] (if (prim-field? f) (vary-meta f assoc :jolt/prim-field true) f))
;; defrecord expands to a deftype without its methods, and hands it those names as
;; an option.
(defn- field-methods-opt [body]
  (loop [b (seq body)]
    (when (and b (keyword? (first b)))
      (if (= :jolt/field-methods (first b)) (second b) (recur (nnext b))))))

;; per-field MUTABILITY: ^:unsynchronized-mutable / ^:volatile-
;; mutable marks a field set!-able. A type with any mutable field opts out
;; of the immutable shape-rec layout and uses the mutable table form, so
;; set! can mutate it (the ctor reads this vector).
(defn- deftype-field-mutable? [f]
  (let [mt (meta f)]
    (if (and mt (or (:unsynchronized-mutable mt)
                    (:volatile-mutable mt)))
      true false)))

;; The name of a non-empty list form's symbol head, else nil.
(defn- form-head-name [form]
  (when (and (seq? form) (seq form) (symbol? (first form)))
    (name (first form))))

;; A deftype method's read or write of its own field FLD, at PLACE ([index
;; field-count]): (__deftype-slot inst :f i n) for an immutable field,
;; (__deftype-mutable-slot inst :f i n) for a live read of a mutable one -- not a
;; pure call, so nothing moves it across a set! -- and (__deftype-slot-set! inst
;; :f i n v).
;; The field is still named, so anything that cannot use the place (an instance
;; of an older definition of the type, a call that is not open-coded) finds it by
;; name; the place lets the back end read the slot directly (backend_scheme.clj
;; emit-deftype-slot-read).
(defn- deftype-slot-form [op inst fld place more]
  (list* (symbol "clojure.core" op) inst (keyword (name fld)) (nth place 0) (nth place 1) more))

;; True when x names a mutable field no local shadows. mplace answers a mutable
;; field's place in the type, [index field-count], and nil for anything else.
(defn- live-field? [mplace shadowed x]
  (and (symbol? x) (mplace x) (not (contains? shadowed x))))

;; rewrite a method body: (set! mut-field v) -> an in-place slot write
;; (__deftype-slot-set!), and a READ of a mutable field -> a slot read
;; (__deftype-mutable-slot) so it observes the live value after a set! (the
;; double-checked-locking idiom re-reads a field after taking a lock). Both
;; carry the field's place, which the back end reads the slot by. Immutable
;; fields stay let-bound (captured once is correct and cheaper). Tracks lexical
;; shadowing through let/loop/fn/letfn so a same-named local wins over a field.
;; mplace gives a mutable field of the type being defined its place.
(declare rewrite-field-access)

;; let/loop-style vector-binding forms: rewrite inits, then shadow the
;; bound names in the body.
(defn- rewrite-binding-form [mplace inst shadowed form]
  (let [rw (fn [sh x] (rewrite-field-access mplace inst sh x))
        bv (second form) n (count bv)
        bv' (loop [i 0 acc []]
              (if (< i n)
                (recur (+ i 2)
                       (let [a (conj acc (nth bv i))]
                         (if (< (inc i) n) (conj a (rw shadowed (nth bv (inc i)))) a)))
                acc))
        sh (loop [i 0 acc shadowed]
             (if (< i n)
               (recur (+ i 2) (if (symbol? (nth bv i)) (conj acc (nth bv i)) acc))
               acc))]
    (cons (first form) (cons bv' (map (fn [x] (rw sh x)) (drop 2 form))))))

;; fn/fn*: shadow each arity's params in its body.
(defn- rewrite-fn-form [mplace inst shadowed form]
  (let [head (first form) tail (rest form)
        named? (and (seq tail) (symbol? (first tail)))
        fname (when named? (first tail))
        arts (if named? (rest tail) tail)
        psyms (fn [pv] (loop [p (seq pv) acc shadowed]
                         (if p
                           (recur (next p)
                                  (if (and (symbol? (first p)) (not= (name (first p)) "&"))
                                    (conj acc (first p)) acc))
                           acc)))
        do-art (fn [ar] (cons (first ar) (map (fn [x] (rewrite-field-access mplace inst (psyms (first ar)) x))
                                              (rest ar))))
        arts' (if (vector? (first arts)) (do-art arts) (map do-art arts))]
    (concat (list head) (when named? (list fname)) arts')))

;; A rewritten list keeps the reader position of the list it replaces, so a
;; method body's calls report their own lines in a backtrace, and the runtime
;; specializer has the positions to give an inlined copy (#1861). Rebuilt by
;; map, every list lost it.
(declare rewrite-field-access*)
(defn- rewrite-field-access [mplace inst shadowed form]
  (let [r (rewrite-field-access* mplace inst shadowed form)
        m (when (seq? form) (meta form))]
    (if (and m (:line m) (seq? r) (not (identical? r form)))
      (with-meta (apply list r) (merge m (meta r)))
      r)))

(defn- rewrite-field-access* [mplace inst shadowed form]
  (let [rw (fn [x] (rewrite-field-access mplace inst shadowed x))
        h (form-head-name form)]
    (cond
      (and (= "set!" h) (live-field? mplace shadowed (second form)))
      (deftype-slot-form "__deftype-slot-set!" inst (second form) (mplace (second form))
                         (list (rw (nth form 2))))
      (and (contains? #{"let" "let*" "loop" "binding" "when-let" "if-let"
                        "when-some" "if-some"} h)
           (vector? (second form)))
      (rewrite-binding-form mplace inst shadowed form)
      (contains? #{"fn" "fn*"} h)
      (rewrite-fn-form mplace inst shadowed form)
      ;; (. obj member args*) / (. obj (method args*)): the member position
      ;; names a field or method, it is not a value — rewrite the object and
      ;; argument positions only. Without this a member named like a mutable
      ;; field ((. this v)) had its member symbol rewritten into a field
      ;; read, producing (. this (.-v this)).
      (and (= "." h) (>= (count form) 3) (symbol? (nth form 2)))
      (concat (list (first form) (rw (second form)) (nth form 2))
              (map rw (drop 3 form)))
      (and (= "." h) (= 3 (count form)) (seq? (nth form 2)) (symbol? (first (nth form 2))))
      (list (first form) (rw (second form))
            (cons (first (nth form 2))
                  (map rw (rest (nth form 2)))))
      ;; a bare read of a mutable field -> live field access
      (live-field? mplace shadowed form)
      (deftype-slot-form "__deftype-mutable-slot" inst form (mplace form) nil)
      (seq? form) (map rw form)
      (vector? form) (mapv rw form)
      :else form)))

;; build one method clause (argv + field-bound body) from a method spec.
;; The clause is DATA, not a syntax-quote: a body that is itself a syntax-
;; quote would have its ~unquotes consumed a level early if re-spliced.
;; Every name a method body could mean by a bare symbol, so a deftype or
;; defrecord method binds only the fields its body mentions (#1713). Each field
;; binding is a guarded slot read (a record's a get) on every call, and a method
;; that names one field of four paid for all four -- rewrite-clj's node methods
;; (tag, length, string) each touch one at most. Over-approximate by design:
;; every symbol anywhere in the body counts, quoted or nested in a fn, so a field
;; the body can reach is never left unbound.
;;
;; A macro's expansion can name a field the body never spells -- (defmacro
;; use-x [] 'x) called as (use-x) -- and on the JVM every field is in scope for
;; it. So a body that calls a macro from outside clojure.core binds every field
;; (nil here); clojure.core's macros only pass on the symbols they are handed.
(defn- foreign-macro-call? [x]
  (and (seq? x) (symbol? (first x))
       (let [v (resolve (first x))]
         (and (var? v) (:macro (meta v))
              (not= "clojure.core" (str (:ns (meta v))))))))
(defn- body-sym-names [forms]
  (let [walk (fn walk [acc x]
               (cond (nil? acc) nil
                     (symbol? x) (conj acc (name x))
                     (foreign-macro-call? x) nil
                     (coll? x) (reduce walk acc x)
                     :else acc))]
    (reduce walk #{} forms)))

;; A recur in a deftype, defrecord or reify method body passes the method's
;; arguments WITHOUT `this`, as on the JVM, where the method is the recur target
;; and this is not one of its locals to rebind. The method is a fn taking this
;; first, so the body goes inside a loop over the other parameters, which is
;; the target the recur then finds. Only when the body can hold a recur (USED is
;; the body's symbol names, nil when a foreign macro hides them) and every
;; parameter is a plain symbol: a method without one compiles as before.
(defn- method-recur-body [argv used body]
  (if (and (or (nil? used) (contains? used "recur"))
           (every? (fn [p] (and (symbol? p) (not= p (quote &)))) argv))
    (list (list* 'clojure.core/loop (vec (mapcat (fn [p] [p p]) (rest argv))) body))
    body))

(defn- this-typed [inst tname] (vary-meta inst assoc :jolt/this-type (str *ns* "." (name tname))))
(defn- deftype-method-clause [tname fields mplace spec]
  ;; fresh-name each _ param so two _ params don't collide on the
  ;; field binds / live-read instance (see defrecord-method-clause).
  (let [raw (mapv (fn [p] (if (= p (quote _)) (gensym "_p") p)) (nth spec 1))
        dp (destructured-params raw)
        argv (nth dp 0)
        dlets (nth dp 1)
        inst (first argv)
        ;; A method param shadows a same-named field (Clojure
        ;; semantics): don't let-bind a field the param already
        ;; provides, and treat those params as shadowing so a
        ;; mutable field's live-read rewrite doesn't override them.
        ;; A destructured param's own bindings shadow too — hence
        ;; the destructuring let sits INSIDE the field binds.
        dsyms (vec (mapcat pattern-syms dlets))
        shadowed (set (concat argv dsyms))
        pnames (set (map name shadowed))
        ;; let-bind only immutable fields; mutable ones are read live
        ;; via rewrite-field-access so a set! within the method is observed.
        ;; The read is the DECLARED-SLOT one, not get: a type
        ;; declaring clojure.lang.ILookup answers get through its
        ;; own valAt, so binding fields with get would re-enter
        ;; that valAt on every method entry — including valAt's
        ;; own — and never come back. It is also the cheaper read
        ;; (straight to the slot, no type cascade).
        nf (count fields)
        used (body-sym-names (drop 2 spec))
        binds (loop [i 0 fs (seq fields) acc []]
                (if fs
                  (let [f (first fs)]
                    (recur (inc i) (next fs)
                           (if (or (mplace f) (contains? pnames (name f))
                                   (and used (not (contains? used (name f)))))
                             acc
                             (conj acc (field-local f) (deftype-slot-form "__deftype-slot" inst f [i nf] nil)))))
                  acc))
        mbody (map (fn [bf] (rewrite-field-access mplace inst shadowed bf)) (drop 2 spec))
        mbody (if (seq dlets) (list (list* 'clojure.core/let dlets mbody)) mbody)
        mbody (underscore-rebind (nth spec 1) raw mbody)
        ;; `this` is an instance of the type to the JVM compiler, which types a
        ;; read of one of its fields. Not a :tag: that would have the optimizing
        ;; passes test the receiver (jolt.analyzer.hints add-param).
        typed (assoc argv 0 (this-typed inst tname))]
    (list* typed (method-recur-body argv used (list (list* 'clojure.core/let binds mbody))))))

;; A type's inline method clause, its arglist marked so the analyzer knows it is
;; a method of the class rather than a fn: the reference's NewInstanceMethod has
;; no 20-param limit (jolt.analyzer.hints/arglist-type-method?).
(defn- type-method-clause [clause]
  (cons (vary-meta (first clause) assoc :jolt/type-method true
                   ;; the class it is a method of, which names a reify inside it
                   ;; (jolt.analyzer *objx*)
                   :jolt/objx (str (munge (str *ns*)) "." (name (:jolt/type-name (meta (first clause))))))
        (rest clause)))

;; inline impls register for dispatch but are NOT extenders of the
;; protocol (the JVM compiles them into the class) — register-inline-method,
;; not extend-type. One registration per protocol group, then one per method
;; name in it, each the merged fn by-name holds for that name.
(declare distinct) ; 40-lazy.clj; a defmacro body may reach ahead, a defn may not
(defn- inline-impl-registrations [tname by-name groups]
  (mapcat (fn [g]
            (let [proto (checked-protocol-key (first g))
                  names (distinct (map (fn [spec] (name (first spec))) (rest g)))]
              (cons `(register-inline-protocol! ~(name tname) ~proto)
                    (map (fn [nm]
                           `(register-inline-method ~(name tname) ~proto ~nm
                                                    (fn ~@(map (fn [c] (type-method-clause (cons (vary-meta (first c) assoc :jolt/type-name (name tname)) (rest c))))
                                                               (get by-name nm)))))
                         names))))
          groups))

;; deftype is sugar over make-deftype-class (a ctx-capturing clojure.core fn that
;; bakes the ns-qualified type tag at def time) plus extend-type for any inline
;; protocol methods — so it compiles as a plain (do …). Each method body sees the
;; type's fields, bound from the instance (the method's first param), matching
;; Clojure's deftype scope. defrecord (below) expands to a bodyless (deftype …) and
;; handles its own methods, so this also serves the no-body case.
;; Legacy structmap definer: binds a var to the struct basis (see create-struct).
(defmacro defstruct [name & keys]
  `(def ~name (create-struct ~@keys)))

(defmacro deftype [tname fields & body]
  ;; strip ^meta off the type name, so (name …) sees a bare symbol.
  (let [tname (strip-with-meta-form tname)
        _ (validate-type-fields tname fields)
        arrow (symbol (str "->" (name tname)))
        ;; a seq of field keywords; spliced into a vector LITERAL below ([~@…]) so
        ;; the analyzer sees a vector form, not a runtime pvec value.
        field-kws (map (fn [f] (keyword (name f))) fields)
        ;; field hints and mutability, spliced as vector literals too.
        field-tags (map deftype-field-tag fields)
        field-muts (map deftype-field-mutable? fields)
        ;; mutable field symbols (^:unsynchronized-mutable / ^:volatile-mutable):
        ;; (set! field v) in a method body lowers to (__deftype-slot-set! inst
        ;; :field i n v), the in-place write of the field's slot.
        mutable-syms (map first (filter second (map vector fields field-muts)))
        ;; a mutable field's place in the type, [index field-count], else nil
        nf (count fields)
        mplace (fn [s] (when (some (fn [m] (= m s)) mutable-syms)
                         (loop [i 0 fs (seq fields)]
                           (when fs (if (= (first fs) s) [i nf] (recur (inc i) (next fs)))))))
        groups (impl-groups (drop-type-opts body))
        field-methods (or (field-methods-opt body) (same-named-methods fields (mapcat rest groups) #{}))
        ;; merge clauses by method NAME across ALL protocols into one multi-arity
        ;; fn, so a name appearing in two interfaces with different arities
        ;; (data.priority-map's seq is in Seqable [this] AND Sorted [this asc])
        ;; dispatches by arg count instead of one registration shadowing the other.
        ;; (Within one protocol, distinct arities like Indexed's nth merge the same
        ;; way.) Each (protocol, name) registers the merged fn, so dispatch by name
        ;; and satisfies? by protocol both hold.
        by-name (reduce-kv (fn [m nm specs]
                             (assoc m nm (mapv (fn [spec] (deftype-method-clause tname fields mplace spec))
                                               specs)))
                           {} (merge-method-specs (type-class-file tname) (mapcat rest groups)))
        ;; the compiler knows the type's fields from here, as the JVM's does once
        ;; it has compiled the deftype*: its methods are compiled before the code
        ;; that defines the type runs when the form is not at the top level
        _ (jolt.host/declare-type-fields! (str *ns* "." (name tname)) field-kws field-tags
                                          field-muts field-methods)]
    `(do
       (def ~tname (make-deftype-class (quote ~tname) [~@field-kws] [~@field-tags] [~@field-muts] (quote ~(map meta fields))
                                       ~@(when (seq field-methods) [field-methods])))
       (def ~(factory-name arrow (factory-arglist fields)
                           (str "Positional factory function for class " (type-class-name tname) "."))
         (deftype-factory ~tname))
       ~@(inline-impl-registrations tname by-name groups)
       ~tname)))

;; The protocol value is built by make-protocol (a fn call) rather than an embedded
;; tagged map literal: a map carrying :jolt/type is not a map FORM (host-contract.ss
;; hc-map?), so the analyzer would read such a literal as a live value it cannot
;; spell instead of evaluating its fields. methods is a {kw {:name str}} map (only
;; :name is consulted). The rest of the value is Clojure's protocol map, which tooling
;; reads to describe a protocol it was handed:
;;
;;   :sigs       {kw {:name sym :arglists (..) :doc str-or-nil :tag hint-or-nil}}
;;               — the public description of the methods. (The JVM resolves :tag
;;               to a Class; here it is the hint symbol as written.)
;;   :doc        the protocol's own docstring, and ONLY WHEN IT HAS ONE — the JVM
;;               leaves the key absent otherwise, so (contains? P :doc) is false
;;               for an undocumented protocol. Also goes on the var, so (doc P)
;;               prints it.
;;   :method-map {kw kw} over the method names, identity on both halves (the JVM
;;               does not munge either side: :foo-bar maps to :foo-bar).
;;   :var        the protocol's own var, assoc'd AFTER the def below — it does not
;;               exist while make-protocol runs. SCI reads this one (sci.core,
;;               sci.impl.deftype).
;;
;; :on / :on-interface / :method-builders are the JVM's generated-interface keys
;; and are deliberately absent here: jolt generates no interface, dispatching on
;; the receiver's type tag instead. Every leading keyword OPTION lands on the
;; value as the reference's parse puts it there (:extend-via-metadata true is
;; (:extend-via-metadata P) => true), and :extend-via-metadata is also honored:
;; the method shims then resolve through protocol-resolve-meta, which consults
;; the receiver's metadata between its type's own impls and extend's
;; (protocols.ss). See unit.edn's defprotocol-value suite and jolt-2j3.
;;
;; Each method is a thin dispatch fn over protocol-dispatch, def'd with the var
;; metadata the reference gives it — :arglists, :doc, :protocol (the protocol's
;; own var) and the name's ^hint as :tag — so (doc a-method) prints a signature
;; and tooling can tell a protocol method from a plain fn. See the method
;; emission below.
;; Clojure's defprotocol takes an optional docstring and leading keyword
;; options (:extend-via-metadata true, honeysql uses it) before the method
;; signatures. The docstring is kept (it is :doc on the value and on the var);
;; the options are collected into a map merged onto the value. A string
;; anywhere in the leading run is the docstring and the last one wins, which
;; is what the JVM's assoc-in-a-loop parse does. Returns [doc sigs opts].
(defn- parse-protocol-head [sigs]
  (loop [d nil o {} s sigs]
    (cond
      (string? (first s))  (recur (first s) o (rest s))
      (keyword? (first s)) (recur d (assoc o (first s) (second s)) (rest (rest s)))
      :else [d s o])))

;; The value's :sigs map, keyed by method keyword (see the comment above).
(defn- protocol-sigs-map [sigs]
  (reduce (fn [m sig]
            (let [mname (first sig)
                  args (rest sig)
                  doc (when (string? (last args)) (last args))]
              (assoc m (keyword (name mname))
                     {:tag (:tag (meta mname))
                      :name (with-meta mname nil)
                      :arglists (apply list (filter vector? args))
                      :doc doc})))
          {} sigs))

;; one fn clause per declared arity. The protocol/method NAMES pass as
;; strings so the body compiles as a plain invoke (not symbol-as-var). The
;; common 1/2/3-param arities call positional protocol-dispatchN, which
;; applies the impl directly — no rest-list cons; 4+ params fall back to the
;; variadic protocol-dispatch with a vector of the extra args. pn is the
;; protocol key, mn the method's name and msym its qualified symbol.
(defn- protocol-dispatch-clause [pn mn msym via-meta? argv]
  (let [ps (mapv (fn [_] (fresh-sym)) argv)
        n (count ps)
        obj (first ps)]
    (cond
      via-meta? (list ps (list* (list 'clojure.core/protocol-resolve-meta pn mn (list 'quote msym) obj) ps))
      (= n 1) (list ps (list 'clojure.core/protocol-dispatch1 pn mn obj))
      (= n 2) (list ps (list 'clojure.core/protocol-dispatch2 pn mn obj (nth ps 1)))
      (= n 3) (list ps (list 'clojure.core/protocol-dispatch3 pn mn obj (nth ps 1) (nth ps 2)))
      (= n 4) (list ps (list 'clojure.core/protocol-dispatch4 pn mn obj (nth ps 1) (nth ps 2) (nth ps 3)))
      (= n 5) (list ps (list 'clojure.core/protocol-dispatch5 pn mn obj (nth ps 1) (nth ps 2) (nth ps 3) (nth ps 4)))
      :else   (list ps (list 'clojure.core/protocol-dispatch pn mn obj (vec (rest ps)))))))

;; The def of one protocol method sig: its dispatch fn under the var metadata
;; the reference gives it.
(defn- protocol-method-def [pname pkey via-meta? sig]
  (let [pn pkey
        mnm (first sig)
        mn (name mnm)
        arglists (filter vector? (rest sig))
        mdoc (let [args (rest sig)] (when (string? (last args)) (last args)))
        ;; the method var's metadata, as the reference sets it:
        ;; :arglists and :doc (present with a nil value when the
        ;; method has no docstring, as there), :tag, and :protocol
        ;; — the protocol's own var, which is what tells tooling a
        ;; method belongs to a protocol at all. Without these
        ;; (doc a-method) printed a bare name and no arglists.
        ;; The values are QUOTED forms: def evaluates the symbol's
        ;; metadata map, and the arglists' `this` is a symbol, not a
        ;; reference. :tag is NOT set here — it is the method name's
        ;; own ^hint, which def already reads and resolves to a Class,
        ;; the value both hosts put on (defn ^String f ..). The
        ;; reference's defprotocol keeps a resolved SYMBOL instead;
        ;; that one difference is a documented divergence.
        mmeta (assoc (meta mnm)
                     :doc mdoc
                     :arglists (list 'quote (when (seq arglists)
                                              (apply list arglists)))
                     :protocol (list 'var pname))
        ;; the method's qualified symbol, the key a value's
        ;; metadata implements it under
        msym (symbol (str *ns*) mn)]
    (if (seq arglists)
      `(def ~(with-meta mnm mmeta)
         (fn* ~@(map (fn [argv] (protocol-dispatch-clause pn mn msym via-meta? argv)) arglists)))
      (if via-meta?
        `(def ~(with-meta mnm mmeta)
           (fn* [this# & rest#]
             (apply (protocol-resolve-meta ~pn ~mn (quote ~msym) this#) this# rest#)))
        `(def ~(with-meta mnm mmeta)
           (fn* [this# & rest#] (protocol-dispatch ~pn ~mn this# rest#)))))))

(defmacro defprotocol [pname & sigs]
  ;; the docstring and leading options (see parse-protocol-head)
  (let [parsed (parse-protocol-head sigs)
        pdoc (first parsed)
        sigs (second parsed)
        popts (nth parsed 2)
        ;; decided here, from the option's form: a literal nil/false (or no
        ;; option) keeps the plain dispatch path.
        via-meta? (boolean (get popts :extend-via-metadata))
        methods (reduce (fn [m sig]
                          (assoc m (keyword (name (first sig))) {:name (name (first sig))}))
                        {} sigs)
        method-map (reduce (fn [m sig]
                             (let [k (keyword (name (first sig)))]
                               (assoc m k k)))
                           {} sigs)
        sigs-map (protocol-sigs-map sigs)
        ;; the protocol's identity: this namespace plus the name (see protocol-key).
        ;; Baked here so the value, the dispatch shims and every later impl
        ;; registration all key on one string.
        pkey (str *ns* "/" (name pname))]
    `(do
       ;; before the def, while a protocol with no var yet (its ns removed, its
       ;; name unmapped) can still tell itself apart from a re-evaluation: it
       ;; starts with no extensions (protocols.ss protocol-fresh-def!)
       (protocol-fresh-def! ~pkey ~(name pname))
       (def ~(if pdoc (with-meta pname (assoc (meta pname) :doc pdoc)) pname)
         ;; :sigs is nil, not {}, for a protocol with no methods — the JVM's
         ;; (when sigs ..) leaves the key present with a nil value.
         ~(let [mk `(make-protocol ~pkey ~methods (quote ~(when (seq sigs) sigs-map)) ~pdoc ~method-map)]
            (if (seq popts) `(merge ~mk ~popts) mk)))
       ;; :var is the protocol's own var, so it can only be attached once the def
       ;; above has made one. alter-var-root, not a second def: a re-def would
       ;; drop the metadata just written.
       (alter-var-root (var ~pname) assoc :var (var ~pname))
       ;; register method var-keys for devirtualization; the inference
       ;; reads this (via infer-unit!) to resolve a protocol call on a known record
       (register-protocol-methods! ~pkey [~@(map (fn [s] (name (first s))) sigs)])
       ~@(map (fn [sig] (protocol-method-def pname pkey via-meta? sig)) sigs)
       ;; each method's protocol fn as made here, which a protocol call site
       ;; compares the var's value against (protocols.ss protocol-fn-of)
       ~@(map (fn [sig] `(register-protocol-fn! ~(str *ns*) ~(name (first sig)) ~(symbol (str *ns*) (name (first sig))))) sigs)
       ;; the protocol's name, which is what defprotocol answers on the JVM
       (quote ~pname))))

;; Member threading: (.. x f g) => (. (. x f) g); a parenthesized member
;; carries args. Canonical Clojure shape, single-arity defmacro.
(defmacro .. [x form & more]
  (let [step (if (seq? form)
               `(. ~x ~(first form) ~@(rest form))
               `(. ~x ~form))]
    (if (seq more)
      `(.. ~step ~@more)
      step)))

;; True when atype's methods were registered for this protocol (via extend /
;; extend-type). Tags are canonical host names or ns-qualified record names, so a
;; name matches its tag when either is a dotted suffix of the other — a bare
;; record name matches its "ns.Name" tag, and a query for a qualified host class
;; (java.util.Map) matches the canonical short tag (Map) extend registered it as.
(defn extends? [protocol atype]
  (cond
    ;; not a protocol: no type extends it, but a class is asked of its interface
    (nil? (:name protocol))
    (if (nil? atype)
      false
      (throw (NullPointerException.
              "Cannot invoke \"java.lang.Class.isAssignableFrom(java.lang.Class)\"")))
    ;; a redefined type's OLD class, which extenders holds as itself (its name
    ;; is the new class's, so only identity tells them apart)
    (jolt.host/retired-class? atype)
    (boolean (some (fn [t] (identical? t atype)) (extenders protocol)))
    :else
    (let [want (if (nil? atype) "nil" (cond (jolt.host/class-object? atype) (.getName atype)
                                             (symbol? atype) (name atype)
                                             :else (jolt.host/cast-throw atype "java.lang.Class")))
          suffix? (fn [long short]
                    (let [d (str "." short)]
                      (and (> (count long) (count d))
                           (= (subs long (- (count long) (count d))) d))))
          pn-str (some-> protocol :name name)]
      (boolean (or (some (fn [t]
                           (when-not (jolt.host/class-object? t)
                             (let [tn (name t)]
                               (or (= tn want) (suffix? tn want) (suffix? want tn)))))
                         (extenders protocol))
                   (and pn-str (jolt.host/type-satisfies? want pn-str)))))))

;; The canonical name for a protocol-extension type: a symbol/keyword via name, a
;; string as-is, nil as "nil" (extends on nil values), and a Class VALUE — e.g.
;; (Class/forName "[B") for the byte-array class — via .getName. Lets a library
;; extend a protocol to a class it computes rather than names with a symbol.
(defn type->name [t]
  (cond (nil? t) "nil"
        (string? t) t
        (symbol? t) (name t)
        (keyword? t) (name t)
        :else (.getName t)))

;; extend, the FUNCTION (extend-type's runtime sibling): protocol + method-map
;; pairs, methods registered under the type's (canonicalized) name — so
;; (extend 'String P {:m (fn [x] ...)}) dispatches exactly like extend-type.
(defn extend [atype & proto+mmaps]
  ;; nil extends on nil values; its host tag is the string "nil" (as extend-type).
  (let [tname (type->name atype)]
    (loop [s (seq proto+mmaps)]
      (when s
        (let [proto (first s)
              mmap (second s)
              pname (if-let [n (:name proto)]
                      (name n)
                      (throw (IllegalArgumentException. (str proto " is not a protocol"))))]
          (doseq [[k f] mmap]
            (register-method tname pname (name k) f)))
        (recur (nnext s))))))

(defmacro extend-type [tsym & body]
  ;; register-method is a fn (clojure.core); pass type/protocol/method NAMES as
  ;; strings (not the symbols) so the call compiles as a plain invoke. A nil
  ;; type extends on nil values (the host tag is the string "nil").
  ;; `body` is one or more protocols, each followed by its method specs:
  ;; (extend-type T P1 (m1 [_] ..) P2 (m2 [_] ..)) — a bare symbol switches the
  ;; current protocol (like reify), so multiple protocols extend in one form.
  ;; tsym may be a symbol/nil (name resolved at compile time) or a computed class
  ;; expression like (Class/forName "[B") — bind its runtime name once. A type
  ;; symbol naming nothing is refused as a protocol head is (check-impl-head).
  (check-impl-head tsym :class)
  (let [literal? (or (nil? tsym) (symbol? tsym))
        tn (gensym "tname")
        tref (if literal? (if (nil? tsym) "nil" (name tsym)) tn)
        emit (fn []
               (loop [items (seq body) proto nil forms []]
                 (if (empty? items)
                   forms
                   (let [x (first items)]
                     (if (symbol? x)
                       (recur (rest items) (extend-protocol-key x) forms)
                       (recur (rest items) proto
                              (conj forms
                                    `(register-method ~tref ~proto ~(name (first x))
                                                      (fn ~(nth x 1) ~@(drop 2 x))))))))))]
    (if literal?
      `(do ~@(emit))
      `(let [~tn (type->name ~tsym)] ~@(emit) nil))))

;; Group an extend-protocol body into [type method-spec*] groups: the type is the
;; first item and its method specs are the seqs that follow it (up to the next
;; type — a symbol/nil — or end). Handles a computed class type (a seq like
;; (Class/forName "[B")) positionally, matching Clojure's parse-impls.
(defn- parse-extend-impls [items]
  (loop [s (seq items) groups []]
    (if (empty? s)
      groups
      (let [after (rest s)]
        (recur (drop-while seq? after)
               (conj groups (vec (cons (first s) (take-while seq? after)))))))))

(defmacro extend-protocol [psym & type-impls]
  `(do ~@(map (fn [g] `(extend-type ~(first g) ~psym ~@(rest g)))
              (parse-extend-impls type-impls))))

;; extend is a real FUNCTION — defined above extend-type.
;; (proxy [ThreadLocal] [] (initialValue [] body)) is a per-thread store with a
;; lazy initial value (test.check's no-seed PRNG uses one). Every other proxy goes
;; to make-proxy, which EXTENDS BY DELEGATION when the first super names a class
;; it can construct: it builds a real base instance from ctor-args, answers the
;; methods declared here, and forwards the rest to that instance, so an inherited
;; concrete method and proxy-super both work (java/proxy.ss). A super naming an
;; interface has nothing to construct, and the proxy is then exactly a reify of
;; that interface's methods, which is what it has always been. A proxy method body
;; takes the declared args with `this` implicit; reify takes `this` first, so
;; prepend it.
;; One reify spec per arity of a proxy method spec. proxy accepts BOTH shapes:
;;   (name [params*] body*)                          — one arity
;;   (name ([params*] body*) ([params*] body*) ...)  — several
;; Only the first was handled, so the multi-arity form fed reify a spec whose
;; "arglist" was the whole ([params*] body*) list and destructuring died on the
;; body expression ("unsupported destructuring pattern: (.read src buf off ...)").
;; reify wants one (name [params*] body*) per arity and groups same-named specs
;; into a multi-arity fn, so both shapes flatten to the same list here. `this` is
;; implicit in a proxy body and explicit in a reify one, hence the cons.
;; A proxy's supers are classes, named as the namespace names them: a simple
;; name it imported is that import's class, which is what the class graph knows
;; it by (java.util.AbstractList, not AbstractList), so what the class inherits
;; is found. A protocol keeps its key; a name nothing resolves stays as written.
(defn- proxy-super-key [sym]
  (or (jolt.host/protocol-key-of sym)
      (let [c (when (and (symbol? sym) (nil? (namespace sym))) (resolve sym))]
        (if (class? c) (.getName c) (name sym)))))
(defn- proxy-arity-specs [m]
  (let [nm (first m)
        arities (if (vector? (second m)) [(rest m)] (rest m))]
    (map (fn [a] (list* nm (vec (cons 'this (first a))) (rest a))) arities)))

(defmacro proxy [supers ctor-args & methods]
  (if (and (vector? supers) (= 1 (count supers))
           (let [s (name (first supers))] (or (= s "ThreadLocal") (= s "InheritableThreadLocal"))))
    ;; WHICH of the two is load-bearing: they differ only in what a forked thread
    ;; sees, and that is the entire difference between the classes. Lowering both
    ;; to one object made whichever storage was chosen wrong for the other.
    ;;
    ;; initialValue is the only override this lowering can honour — the object it
    ;; builds is a host storage shim, not a subclass, so a get/set/remove/
    ;; toString/childValue body has nowhere to go. It used to be dropped in
    ;; silence, which is a method that looks defined and never runs; say so at
    ;; the call site instead.
    (let [extra (remove (fn [m] (= "initialValue" (name (first m)))) methods)
          init  (some (fn [m] (when (= "initialValue" (name (first m))) m)) methods)]
      (when (seq extra)
        (throw (ex-info (str "proxy over " (name (first supers))
                             " can only override initialValue, not "
                             (apply str (interpose ", " (map (fn [m] (name (first m))) extra))))
                        {:class (name (first supers))
                         :unsupported (mapv (fn [m] (name (first m))) extra)})))
      `(jolt.host/make-thread-local (fn [] ~@(when init (nnext init)))
                                    ~(= (name (first supers)) "InheritableThreadLocal")))
    ;; group the flattened specs by method name, so several arities of one method
    ;; become one multi-arity fn — the same shape reify builds. Several arities
    ;; go in ONE spec, (m ([a] ...) ([a b] ...)); a name given two specs is
    ;; refused as the reference's proxy refuses it.
    (loop [specs (do (reduce (fn [seen m]
                               (let [nm (name (first m))]
                                 (if (contains? seen nm)
                                   (throw (new IllegalArgumentException
                                               (str "Method '" nm "' redefined")))
                                   (conj seen nm))))
                             #{} methods)
                     (seq (apply concat (map proxy-arity-specs methods))))
           clauses {} order []]
      (if (empty? specs)
        ;; the defining ns names the generated class (proxy-name), as on the JVM
        `(jolt.host/make-proxy-in
           ~(str *ns*)
           ~(reduce (fn [m k] (assoc m k `(fn ~@(get clauses k)))) {} order)
           [~@ctor-args]
           ~(vec (map proxy-super-key supers)))
        (let [spec (first specs)
              k (keyword (name (first spec)))]
          (recur (rest specs)
                 (assoc clauses k (conj (get clauses k []) `(~(nth spec 1) ~@(drop 2 spec))))
                 (if (contains? clauses k) order (conj order k))))))))
;; definterface is JVM-only; bind the name to a marker and return the name (not a
;; var), matching the JVM where definterface yields the interface Class.
(defmacro definterface [name-sym & body]
  `(do (def ~(vary-meta name-sym assoc :jolt/interface true) {}) (quote ~name-sym)))

;; Compiler.trimGenID: s up to its last "__", if it has one. Plain seq fns, not
;; String methods: the macro runs on every host.
(defn- trim-gen-id [s]
  (loop [i (- (count s) 2)]
    (cond (neg? i) s
          (and (= \_ (nth s i)) (= \_ (nth s (inc i)))) (subs s 0 i)
          :else (recur (dec i)))))
;; The enclosing class path and its spelling are the analyzer's (jolt.analyzer
;; *objx*), the one place every generated class is named.
(defn- reify-class-name [form]
  (let [f (resolve 'jolt.analyzer/current-objx-name)
        spell (resolve 'jolt.analyzer/objx-path-name)
        id (resolve 'jolt.analyzer/objx-pos-id)
        unit (resolve 'jolt.analyzer/unit-pos)
        o (when f (f))
        pos (meta form)
        nsm (munge (str *ns*))]
    (if (and spell id unit)
      ;; the top-level form tells it apart when no class around it does: two
      ;; that shared a name would share a class, and its ancestry
      (str (cond (= o :top) (str nsm "$eval" (id (unit pos)))
                 (vector? o) (trim-gen-id (spell o))
                 :else nsm)
           "$reify__" (id (if (vector? o) pos (unit pos))))
      (str nsm "$reify__" (name (gensym ""))))))

;; make-reified-at is a fn (clojure.core). The site's SHAPE — its method names and
;; protocol keys, as a literal [[name …] [proto …]] of strings — is a constant, so
;; the compiled site binds it once and every instance hands the runtime the same
;; object, which is what lets it build the method layout once per site instead of
;; a table per instance. The method fns follow, in the order the names list.
(defmacro reify [& forms]
  ;; a reify can implement SEVERAL protocols; collect them all (each bare symbol
  ;; switches the current protocol, like extend-type) and pass every protocol name
  ;; to make-reified so (instance? Proto r)/satisfies? recognise all of them.
  ;; Several bodies for the same method name are distinct arities (clojure.spec
  ;; reifies (specize* [s]) and (specize* [s _])): group them into one multi-arity
  ;; fn so dispatch picks the clause by arg count. A protocol named twice keeps
  ;; its last run of methods (impl-groups), and one method declared twice is
  ;; refused (merge-method-specs).
  ;;
  ;; The third element of the shape names the class as Compiler names a reify's:
  ;; the enclosing fn's class with its trailing __N trimmed (or the namespace),
  ;; then $reify__N (reify-class-name). Each N comes from where its form sits
  ;; (file, line, column), so a form compiled into the AOT cache and one expanded
  ;; fresh in a later process can never share a name; a form with no position
  ;; takes a gensym. The JVM's N is one global counter instead.
  (let [cls (reify-class-name &form)
        ;; methods before any protocol name sit under a nil head
        [loose impls] (split-with seq? (drop-type-opts forms))
        groups (into (if (seq loose) [(into [nil] (map checked-method-spec loose))] [])
                     (impl-groups impls))
        protos (remove nil? (map first groups))
        specs (mapcat rest groups)
        methods (merge-method-specs cls specs)
        order (distinct (map (fn [x] (name (first x))) specs))
        ;; The layout is built when the code loads, before a protocol it
        ;; implements can be redefined (records-dispatch.ss reify-site-shape).
        instance `(make-reified-at
                    (jolt.host/load-time-value (jolt.host/reify-site-shape [[~@order] [~@(map checked-protocol-key protos)] ~cls]))
                    ~@(map (fn [k] `(fn ~@(map (fn [x] `(~(vary-meta (nth x 1) assoc :jolt/type-method true :jolt/objx cls) ~@(method-recur-body (nth x 1) (body-sym-names (drop 2 x)) (drop 2 x))))
                                               (get methods k))))
                           order))]
    ;; The JVM drops source positions and evaluates the remaining metadata
    ;; values in the enclosing scope when the instance is constructed.
    (if-let [m (not-empty (dissoc (meta &form) :line :column :file))]
      `(with-meta ~instance ~m)
      instance)))

;; One clause of a defrecord method, as DATA (see deftype), from its spec. `this`
;; is hinted with the record type so the inference reads its fields bare-index.
;; Unlike a hint a user writes, this one is a proof -- dispatch only reaches the
;; method with an instance of the record -- and :jolt/proven says so (analyzer
;; parse-params). The body sees the record fields, bound from the instance (the
;; method's first param), matching Clojure's defrecord method scope.
(defn- defrecord-method-clause [name-sym fields spec]
  ;; rename each _ parameter to a fresh symbol so two _ params (the common
  ;; (m [_ _] …) on a 1-arg protocol method) don't collide — the field binds read
  ;; (get this :field) off the FIRST param, which an ignored second _ would
  ;; otherwise shadow.
  (let [raw (mapv (fn [p] (if (= p (quote _)) (gensym "_p") p)) (nth spec 1))
        dp (destructured-params raw)
        argv (nth dp 0)
        dlets (nth dp 1)
        inst (first argv)
        hinted (assoc argv 0 (vary-meta (this-typed inst name-sym) assoc :tag (name name-sym) :jolt/proven true))
        ;; a method param shadows a same-named field (Clojure semantics), so
        ;; don't rebind a field the param provides — including a name a
        ;; destructured param binds, whose let sits inside the field binds.
        pnames (set (map name (concat argv (mapcat pattern-syms dlets))))
        used (body-sym-names (drop 2 spec))
        binds (vec (mapcat (fn [f] [(field-local f) `(get ~inst ~(keyword (name f)))])
                           (remove (fn [f] (or (contains? pnames (name f))
                                               (and used (not (contains? used (name f))))))
                                   fields)))
        mbody (drop 2 spec)
        mbody (if (seq dlets) (list (list* 'clojure.core/let dlets mbody)) mbody)
        mbody (underscore-rebind (nth spec 1) raw mbody)]
    (list* hinted (method-recur-body argv used (list (list* 'clojure.core/let binds mbody))))))

(defmacro defrecord [name-sym fields & body]
  (let [_ (validate-type-fields name-sym fields)
        _ (when (some deftype-field-mutable? fields)
            (throw (ex-info ":volatile-mutable or :unsynchronized-mutable not supported for record fields"
                            {:jolt.error/kind :analyze/invalid-type-fields
                             :jolt.error/type :analysis-error})))
        tn (name name-sym)
        arrow (symbol (str "->" tn))
        mapf (symbol (str "map->" tn))
        m (fresh-sym)
        ;; inline impls register for dispatch but are NOT extenders of the
        ;; protocol (the JVM compiles them into the class) — register-inline-method,
        ;; not extend-type.
        groups (impl-groups (drop-type-opts body))
        field-methods (same-named-methods fields (mapcat rest groups)
                                          record-nullary-methods)
        ;; merge clauses by name across protocols into one multi-arity fn (see
        ;; deftype's by-name).
        by-name (reduce-kv (fn [m nm specs] (assoc m nm (mapv (fn [spec] (defrecord-method-clause name-sym fields spec)) specs)))
                           {} (merge-method-specs (type-class-file name-sym) (mapcat rest groups)))]
    `(do
       ;; deftype already defines ->name (= the ctor); no (name. …) interop needed,
       ;; so defrecord compiles too. map->name builds via that ctor.
       (deftype ~name-sym ~fields ~@(when (seq field-methods) [:jolt/field-methods field-methods]))
       ;; mark the type a record (map?/record?/field-seq); a bare deftype is not.
       (register-record-type! (quote ~name-sym))
       ;; build via the positional ctor for declared fields, then carry any
       ;; remaining keys as extension fields (JVM keeps them on the record).
       ;; One pass over the map carries the extensions, skipping the field keys
       ;; by identity: no dissoc copy of the map, and no separate test for
       ;; whether there are any (a count plus a contains? per field cost a map
       ;; that HAS extensions 1.2-1.3x what the copy did).
       (def ~(factory-name mapf [m] (str "Factory function for class " (type-class-name name-sym)
                                         ", taking a map of keywords to field values."))
                  (fn* [~m]
                    ;; anything but a map is poured into one, as (into {} m) reads it
                    (let* [~m (if (map? ~m) ~m (into {} ~m))]
                      ~(let [r (gensym "r") k (gensym "k") v (gensym "v")
                             ctor `(~arrow ~@(map (fn [f] `(get ~m ~(keyword (name f)))) fields))]
                         (if (seq fields)
                           `(reduce-kv (fn* [~r ~k ~v]
                                         (case ~k
                                           ~(apply list (map (fn [f] (keyword (name f))) fields)) ~r
                                           (assoc ~r ~k ~v)))
                                       ~ctor ~m)
                           `(reduce-kv assoc ~ctor ~m))))))
       ~@(mapcat (fn [g]
                   (let [proto (checked-protocol-key (first g))
                         names (distinct (map (fn [spec] (name (first spec))) (rest g)))]
                     (cons `(register-inline-protocol! ~(name name-sym) ~proto)
                           (map (fn [nm]
                                  `(register-inline-method ~(name name-sym) ~proto ~nm
                                                           (fn ~@(map (fn [c] (type-method-clause (cons (vary-meta (first c) assoc :jolt/type-name (name name-sym)) (rest c))))
                                                                      (get by-name nm)))))
                                names))))
                 groups) ~name-sym)))

;; --- laziness --------------------------------------------------------------
;; lazy-seq / lazy-cat moved to the 00-syntax tier: the seq/coll tiers (10-seq,
;; 20-coll) use lazy-seq, and in compile mode a tier's forms are compiled as it
;; loads — so the macro must be registered BEFORE those tiers, else (lazy-seq …)
;; compiles as a call to the macro-as-function and leaks its expansion at runtime.
;; They only need seed fns (make-lazy-seq/coll->cells/concat).

;; memfn: a fn wrapping a method call, (memfn toUpperCase) => #(.toUpperCase %).
;; The method symbol is rewritten to jolt's .method call sugar; extra arg names
;; become fn params, as in Clojure.
(defmacro memfn [method-name & args]
  `(fn [target# ~@args]
     (~(symbol (str "." (name method-name))) target# ~@args)))

;; definline — experimental: defines a named fn whose body is the expansion
;; template applied to the arg symbols, like clojure.core, and stores the
;; template in the var's :inline metadata so direct calls expand through it.
(defmacro definline
  [name & decl]
  (let [[pre-args [args expr]] (split-with (comp not vector?) decl)]
    `(do
       (defn ~name ~@pre-args ~args ~(apply (eval (list `fn args expr)) args))
       (alter-meta! (var ~name) assoc :inline (fn ~name ~args ~expr))
       (var ~name))))

;; --- eduction ---------------------------------------------------------------
;; Here rather than with transduce (22-coll) because Eduction is a deftype.
;; Eduction — a REDUCIBLE and seqable view applying xform to coll, matching
;; clojure.core.Eduction. Reducing one drives the transducer straight into the
;; accumulator (the IReduceInit path, which jolt-reduce honors via iface-method)
;; with no seq cells — which is why (reduce f init (eduction …)) beats the
;; equivalent transduce; seq realizes lazily through `sequence`, so an infinite
;; or expensive source is not forced.
;;
;; It was previously just (sequence xform coll) — a plain lazy seq — so reduce
;; allocated a cell per element and walked it: 152ms where transduce over the
;; same xform and source took 58ms, against the JVM's 9.2ms.
;;
;; Interfaces follow the JVM: Sequential (so sequential? is true) and Iterable,
;; but NOT IPersistentCollection (coll? false) and NOT ISeq (seq? false), and
;; count throws — the value is reducible and seqable, not counted. Iterable is
;; what lets a no-init reduce walk it: an IReduceInit alone refuses one.
(deftype Eduction [xform coll]
  clojure.lang.IReduceInit
  (reduce [_ f init] (transduce xform (completing f) init coll))
  java.lang.Iterable
  (iterator [_] (.iterator ^java.lang.Iterable (sequence xform coll)))
  clojure.lang.Sequential
  clojure.lang.Seqable
  (seq [_] (seq (sequence xform coll)))
  (count [_] (throw (UnsupportedOperationException.
                     "count not supported on this type: Eduction"))))

(defn eduction [& args]
  (->Eduction (apply comp (butlast args)) (last args)))

;; bean — a value's JavaBean properties as a read-only map, Clojure's own design:
;; GETTERS is {property-keyword -> no-arg fn} (jolt.host/bean-getters: a host
;; class's getX/isX members, plus :class), and a property is read only when it is
;; looked up or walked, as the reference's proxy reads it, so a getter that
;; changes state or blocks runs when asked, not when the bean is made. Changing
;; it (assoc, dissoc, conj) gives a plain map of every property read once.
;; java.util.Map + MapEquivalence: a map compares equal to it, as to the JVM's
;; APersistentMap proxy. The type and its factory are private, the JVM's bean
;; class being an anonymous proxy.
(deftype BeanMap [getters]
  clojure.lang.ILookup
  (valAt [_ k] (when-let [g (get getters k)] (g)))
  (valAt [_ k d] (if-let [g (get getters k)] (g) d))
  clojure.lang.Associative
  (containsKey [_ k] (contains? getters k))
  (entryAt [_ k] (when-let [g (get getters k)] (clojure.lang.MapEntry/create k (g))))
  (assoc [this k v] (assoc (into {} (seq this)) k v))
  clojure.lang.IPersistentMap
  (without [this k] (dissoc (into {} (seq this)) k))
  clojure.lang.IPersistentCollection
  (count [_] (count getters))
  (cons [this x] (conj (into {} (seq this)) x))
  (empty [_] {})
  (equiv [this o] (= (into {} (seq this)) o))
  clojure.lang.Counted
  clojure.lang.MapEquivalence
  java.util.Map
  (size [_] (count getters))
  (get [this k] (.valAt this k))
  clojure.lang.IHashEq
  (hasheq [this] (hash (into {} (seq this))))
  clojure.lang.Seqable
  (seq [_]
    ((fn step [ks]
       (lazy-seq
        (when-let [s (seq ks)]
          (cons (clojure.lang.MapEntry/create (first s) ((get getters (first s))))
                (step (rest s))))))
     (keys getters)))
  clojure.lang.IFn
  (invoke [this k] (.valAt this k))
  (invoke [this k d] (.valAt this k d)))
(alter-meta! #'BeanMap assoc :private true)
(alter-meta! #'->BeanMap assoc :private true)

;; A map is its own bean (a documented divergence: the JVM answers the map
;; class's properties, :empty and :class).
(defn bean [x]
  (if (map? x) x (->BeanMap (jolt.host/bean-getters x))))
