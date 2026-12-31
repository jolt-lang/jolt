(ns jolt.analyzer
  "Portable Clojure analyzer: reader form -> host-neutral IR (see jolt.ir).

  Depends only on the host contract (jolt.host), IR
  constructors (jolt.ir) and its own leaf namespaces — jolt.analyzer.diagnostics
  (positions and kinded errors), .hints (type hints, param parsing), .tree (walks
  over analyzed IR), .ffi (literal jolt.ffi forms) and .interop (host member and
  class names), none of which call back into `analyze`. The contract fns are referred unqualified
  (host form predicates are `form-*` to avoid colliding with clojure.core), so the
  bootstrap can compile this namespace via its plain :var path. ctx is an opaque
  host handle threaded to the contract fns; the analyzer never inspects it.

  Unsupported forms throw an ex-info carrying :jolt.error/kind and a position
  the caller reports.

  `env` carries lexical state: {:locals #{names} :recur recur-target-name|nil}.
  Definitions are ordered so only `analyze` (mutually recursive) is forward
  declared — the bootstrap compiles forward refs through var cells, but keeping
  them to one keeps the compiled namespace simple."
  (:require [jolt.ir :refer [const local var-ref the-var host-ref if-node do-node invoke
                             coerce-node
                             def-node let-node fn-node vector-node map-node set-node
                             quote-node throw-node host-static host-new reduce-ir-children]]
            [jolt.analyzer.load-eval :as le]
            [jolt.host :refer [form-sym? form-sym-name form-sym-ns form-list?
                               form-vec? form-map? form-set?
                               form-literal? form-keyword? form-elements form-vec-items
                               form-map-pairs form-set-items form-special? compile-ns
                               form-regex? form-regex-source
                               form-inst? form-inst-source form-uuid? form-uuid-source
                               form-bigdec? form-bigdec-source
                               form-bigdec-value? form-bigdec-value-source
                               form-float-value? form-float-value-double
                               form-inst-value? form-inst-value-source
                               form-uuid-value? form-uuid-value-source
                               form-ns-value? form-ns-value-name
                               form-var-value? form-var-value-ns form-var-value-name
                               form-class-value? form-class-value-name
                               form-tagged? form-tag-name
                               unchecked-math? allow-unresolved-vars?
                               form-macro? form-expand-1 resolve-global
                               form-sym-meta form-coll-meta form-replayed-const host-intern! form-syntax-quote-lower
                               form-syntax-quote-expand
                               deftype-ctor-class form-position form-line
                               host-class-name?
                               embed-plan ctx-for-ns]]
            [jolt.analyzer.diagnostics :refer [*positioned-form-box* *expansion-box*
                                               *macro-run-box* analysis-error
                                               resolve-error as-analysis-diagnostic
                                               current-form-position deny-private
                                               deny-macro-value check-def-form]]
            [jolt.analyzer.hints :refer [fn-name+defn-var jvm-boolean-prim? recur-prim-args hint-of
                                         init-proves-hint add-hint tag->nkind ahint-of
                                         tag-class array-word-tag? sym-tag-class hint-jtype init-jclass add-jclass
                                         binding-jlocal binding-pcast loop-boolean-prims set-field-node add-jlocal loop-body note-recur! *jmemo* jmemo
                                         host-call-resolution field-read-member static-invoke host-call-target-class stamp-prim-ret
                                         with-ret-nhint drop-shadowed
                                         fi-tag-class fi-adapt-form
                                         parse-params strip-arglist-meta arglist-ret-nkind arglist-type-method? arglist-meta
                                         host-call-node
                                         binding-unbox-kind prim-init-cast-kind prim-cast-node]]
            [jolt.analyzer.tree :refer [check-recur-tails! check-recur-tails-since! recur-mark count-recur! fn-free-names check-fn-arities uniquify-params
                                        macro-trail-attr macro-fn-arities]]
            [jolt.analyzer.ffi :refer [analyze-ffi-layout analyze-ffi-fn analyze-ffi-pointer-fn
                                       analyze-ffi-signature-type]]
            [jolt.analyzer.native :refer [native-form? analyze-native-region]]
            [jolt.analyzer.interop :refer [catch-dispatch-form field-head? method-head? ctor-head?
                                           array-class-dims array-class-name
                                           method-value-form static-class-ns
                                           unchecked-arith unchecked-form num-cast invoke-rewrite inline-expansion]]))

(declare analyze)
;; the quote arm reaches it well before its definition (it needs analyze itself)
(declare embedded-plan-node)

;; Special forms analyze-special has a dispatch arm for — the subset of the host
;; contract's reserved words (jolt.host/form-special?) the analyzer lowers itself.
;; The two differ deliberately (e.g. interop heads like `new`/`.` are reserved but
;; analyzed in analyze-list), so keep them in sync by intent, not by equality.
(def ^:private handled
  #{"quote" "if" "do" "def" "fn*" "let*" "loop*" "recur" "throw" "try"
    "syntax-quote" "var" "letfn*" "set!" "defmacro"
    "monitor-enter" "monitor-exit" "load-time-value"})

;; ...of which these dispatch ONLY namespace-qualified. `syntax-quote` names no
;; Clojure special form — it is jolt's marker for a `, which the reader always
;; emits as clojure.core/syntax-quote. Letting the bare name dispatch reserved it
;; against every program: a var or local called syntax-quote compiled into a
;; syntax-quote of its first argument instead of a call (edamame names its own
;; resolver that). The qualified spelling is unreachable from user source in
;; practice, and matches how the reader spells ~ and ~@.
(def ^:private qualified-only #{"syntax-quote"})

;; Process-wide on purpose: an anon fn's generated name is REGISTERED (backend
;; rname), so it has to be unique across every thread compiling, not just within one
;; compilation. Read and bump in one swap! — reading the atom and then incrementing
;; it is two steps, and two threads that interleaved between them got the same name.
(def ^:private gensym-counter (atom 0))
(defn- gen-name [prefix]
  (str "_r$" prefix (or (jolt.host/name-frame-next! 4) (dec (swap! gensym-counter inc)))))

(defn set-name-counter!
  "Reseed the counter behind generated names. The build driver does this at each
  namespace so a namespace's emitted text does not depend on how many names the
  namespaces before it — or the in-process load before the build — used, which is
  what lets the build cache one compiled unit per namespace (#1059). Safe because
  every name this makes is either lexical (a catch, loop or duplicate-param local)
  or qualified by its compile namespace (a fn's rname), and the driver seeds each
  build phase above anything the load phase reached."
  [n]
  (reset! gensym-counter n))

(defn- empty-env [] {:locals #{} :hints {}})

;; ---- the JVM class each piece of code would compile into -------------------------
;; A reify names its class after the code it sits in, as Compiler does: the
;; enclosing fn's class (its trailing __N trimmed) or the namespace, then
;; $reify__N. That class is an ObjExpr's name, built from the namespace, the
;; enclosing fn classes and the def a fn initializes (FnExpr.parse): a fn a def
;; names is ns$name (name__N when it sits inside another fn), a named fn name__N,
;; any other fn__N; a top-level form that is not a def* is compiled as the fn
;; ns$evalN (Compiler.eval), and a try that is not in return position or a loop
;; in expression position is wrapped in a fn of its own.
;;
;; The env carries the enclosing class as a PATH (:objx, nil at namespace level):
;; its root -- the namespace name, or {:class name} for a type's own method --
;; then one segment per class, [kind name position], kind one of :fn :named :def
;; :def-id :eval. Nothing is spelled here: the reify macro spells the path when
;; it expands (munging, and minting each N from its form's position as it mints
;; its own), so a fn pays one conj. The env also carries the context of the form
;; being analyzed (:cx -- :return, :statement, :expression, or :eval for what
;; a top-level def's init is analyzed in, where a let, loop, letfn, try or throw
;; is wrapped too), whether it is a top-level form (:top?), the name a def
;; hands its init (:def-name), and whether the form is what a case answers
;; (:case-value?): the reference's compiler reads a case's branch for its value
;; wherever the case stands, so a local there is read even in a statement.
(def ^:dynamic *objx* nil)
(defn- objx-in [ctx env seg]
  (conj (or (:objx env) [(compile-ns ctx)]) seg))
;; The enclosing class path a macro expanding here sees: a path, :top for a
;; top-level form (its class, ns$evalN, is decided once it has expanded), or nil
;; at namespace level. The reify macro reads it.
(defn current-objx-name [] *objx*)
;; One macro expansion as the analyzer runs it: the expander sees OBJX as the
;; enclosing class path (reify names its class by it). compile-eval's top-level
;; probe expands through this too, with :top, so the expansions it hands the
;; analyzer are the ones the analyzer would have made (host-contract.ss
;; hc-probe-expansions).
(defn expand-1-in [ctx form amp-env objx]
  (binding [*objx* objx]
    (form-expand-1 ctx form amp-env)))
(defn expand-1-top [ctx form] (expand-1-in ctx form {} :top))
;; A generated class's N, from where its form sits (file, line, column), so the
;; same source names the same class in every process and an AOT-cached form and
;; a fresh expansion never share one; a gensym for a form with no position.
;;
;; A form compiled on the runtime load path counts its lines from the line it
;; starts on (jolt.host/emit-line-base; jolt.backend-scheme.session
;; *unit-line-base*), so an edit above it does not rename its classes and its
;; text, which the per-form compile cache is keyed by, stays the same. Every
;; top-level form then starts at line 0, so its own class (:eval) also hashes
;; the form, which the position no longer tells apart from its neighbours'. So
;; does a class with no class around it (unit-pos): the literals of
;; (def a {:f (fn [x] x)}) and (def b {:f (fn [x] x)}) are at one position.
(defn- unit-line-base []
  (let [b (jolt.host/emit-line-base)] (when (int? b) b)))
(defn unit-pos [pos]
  (if (and (map? pos) (unit-line-base)) (assoc pos ::form-hash (jolt.host/emit-form-hash)) pos))
(defn objx-pos-id [pos]
  (if (and pos (:line pos))
    (let [b (unit-line-base)
          l (if (and b (int? (:line pos))) (- (:line pos) b) (:line pos))
          k (if (and b (contains? pos ::form-hash))
              [*file* l (:column pos) (::form-hash pos)]
              [*file* l (:column pos)])]
      (+ 1000000000 (mod (hash k) 1000000000)))
    (name (gensym ""))))
;; The class name a path spells: its root -- a namespace, munged, or a type's
;; class -- then each class's simple name, munged with . as _DOT_.
(defn- objx-seg-name [seg]
  (let [k (nth seg 0) n (nth seg 1) id (objx-pos-id (nth seg 2))
        simple (case k
                 :fn (str "fn__" id)
                 :named (str n "__" id)
                 :def n
                 :def-id (str n "__" id)
                 :eval (str "eval" id))]
    (str "$" (apply str (map (fn [c] (if (= c \.) "_DOT_" c)) (munge simple))))))
(defn objx-path-name [path]
  (let [root (first path)]
    (apply str (if (map? root) (:class root) (munge (str root)))
           (map objx-seg-name (rest path)))))
(defn- top-eval-env [ctx form env]
  (let [pos (form-position form)
        pos (unit-pos pos)]
    (-> (dissoc env :top?) (assoc :objx [(compile-ns ctx) [:eval nil pos]]))))
;; The env a list form's handler analyzes its parts in: parts are expressions
;; unless the handler says otherwise from :here, this form's own context.
(defn- child-env [ctx form env sf-name]
  (let [top? (:top? env)
        here (or (:cx env) :expression)
        [env here] (cond
                     (not top?) [env here]
                     (= sf-name "do") [env :return]
                     (le/def-head? form) [(dissoc env :top?) :eval]
                     :else [(top-eval-env ctx form env) :return])
        env (if (= sf-name "fn*") env (dissoc env :def-name))]
    ;; a part is an expression, or analyzed in :eval under :eval (Compiler's
    ;; context == C.EVAL ? context : C.EXPRESSION). :up-here is the context of
    ;; the form this one is a part of, which a ^:jolt/same-objx fn takes.
    (assoc env :cx (if (= here :eval) :eval :expression) :here here :up-here (:here env))))
;; Does a let/loop/letfn/try/throw in context HERE compile as a fn of its own?
;; Every one does under :eval; a try anywhere but return position; a loop in
;; expression position.
(defn- wraps? [here kind]
  (or (= here :eval)
      (and (= kind :try) (not= here :return))
      (and (= kind :loop) (= here :expression))))
;; A body: every form but the last is a statement, the last takes CX (all of
;; them :eval under :eval, as BodyExpr does).
(defn- analyze-body [ctx forms env cx]
  (let [fs (vec forms)
        n (count fs)
        senv (assoc (dissoc env :case-value?) :cx (if (= cx :eval) :eval :statement))
        lenv (assoc env :cx cx)
        v (mapv (fn [i] (analyze ctx (nth fs i) (if (= i (dec n)) lenv senv))) (range n))]
    (cond
      (zero? n) (const nil)
      (= 1 n) (first v)
      :else (do-node (subvec v 0 (dec n)) (peek v)))))
;; The fn a try or loop is wrapped in when its context asks for one. The node of
;; one is marked :own-fn (own-fn), for the back end's release of ^:once captures.
(defn- own-fn [node wrapped?] (if wrapped? (assoc node :own-fn true) node))
(defn- wrapper-env [ctx form env]
  (assoc env :objx (objx-in ctx env [:fn nil (form-position form)]) :here :return
             :cx :expression))
;; A head the jolt macros mark ^:jolt/same-objx is code of theirs the
;; reference's expansion has no class for (locking's thunk, doseq's block loop).
(defn- same-objx? [items]
  (let [hm (form-sym-meta (first items))] (and (map? hm) (get hm :jolt/same-objx) true)))
(defn- local? [env nm] (contains? (:locals env) nm))
;; ---- the mutable fields of a deftype method ------------------------------------
;; The deftype macro binds a mutable field in the let around a method's body, as it
;; does the others: its binder, marked :jolt/mutable-field, and the read of it,
;; (__deftype-mutable-slot this :f i n). The name stands for the field and not for a
;; value, though: the let binds nothing, a reference to it is that read, made where
;; the reference is, and set! writes the slot. The env's :places has each one by name:
;; the instance's name, the operands that say where the field is, and the binder.
;; What hides a local hides one (add-locals).
;;
;; When a local takes the instance's name, the places read an alias of it, which the
;; let that named them then binds (bind-self). :place-self is the instance's name, the
;; alias and whether it is needed.
(defn- hide-self [env names]
  (let [{:keys [self alias used]} (:place-self env)]
    (if (some (fn [n] (= n self)) names)
      (do (reset! used true)
          (-> (dissoc env :place-self)
              (add-jclass alias (get (:jclasses env) self))
              (assoc :places (into {} (map (fn [[nm p]] [nm (assoc p :self alias)]) (:places env))))))
      env)))
(defn- bind-self [outer env pairs]
  (let [s (:place-self env)]
    (if (and s (nil? (:place-self outer)) @(:used s))
      (into [[(:alias s) (local (:self s))]] pairs)
      pairs)))
;; A new binding of a name forgets what was known about the one it shadows: its
;; type hint and its JVM primitive type. An outer ^String s used to lend its hint
;; to an inner, unhinted s, since add-hint only ever adds.
(defn- add-locals [env names]
  (let [env (if (:place-self env) (hide-self env names) env)]
    (drop-shadowed (assoc env :locals (reduce conj (:locals env) names)) names)))
;; BSYM as a place, READ-FORM the read of its field.
(defn- add-place [env bsym read-form]
  (let [[_ inst field index n] (vec (form-elements read-form))
        nm (form-sym-name bsym)
        self (form-sym-name inst)
        env (add-locals env [nm])
        env (if (:place-self env)
              env
              (assoc env :place-self {:self self :alias (gen-name "self") :used (atom false)}))]
    (assoc-in env [:places nm] {:self self :at [(const field) (const index) (const n)] :binder bsym})))
;; The node of a form, or of a local's init, written with the metadata M: a ^tag in it
;; is what the JVM compiler types that as (hints.clj jvm-type).
(defn- jtag-node [ctx node m]
  (let [t (when (map? m) (get m :tag))] (if t (assoc node :jtag (hint-jtype ctx t)) node)))
(defn- place-of [env sym]
  (when (nil? (form-sym-ns sym)) (get (:places env) (form-sym-name sym))))
;; A read has the type of the field's ^tag; the slot read of a primitive one has its
;; type already (hints.clj core-invoke-jtype).
(defn- read-place [ctx env place]
  (let [m (form-sym-meta (:binder place))
        node (static-invoke ctx (var-ref "clojure.core" "__deftype-mutable-slot")
                            (into [(local (:self place))] (:at place)) env nil)]
    (if (get m :jolt/prim-field) node (jtag-node ctx node m))))
(defn- write-place [place val-node]
  (invoke (var-ref "clojure.core" "__deftype-slot-set!")
          (conj (into [(local (:self place))] (:at place)) val-node)))
;; &env value handed to a macro: a map of each in-scope local SYMBOL to nil
;; (Clojure's &env maps locals to compiler binding objects; consumers like
;; core.logic's matche only read its keys to tell locals from fresh pattern vars).
(defn- amp-env-map [env]
  (reduce (fn [m n] (assoc m (symbol n) nil)) {} (:locals env)))
;; The macro var's qualified symbol, as the reference names an expanding macro
;; whose argument check failed (clojure.core/let for a bare `let`); the head as
;; written when it does not resolve to a var (it cannot fail to, having passed
;; form-macro?, but a name is better than a nil either way). The macro-run box
;; carries this AND the head as written, for the two spellings macro-run-symbol
;; picks between.
(defn- macro-symbol [ctx head]
  (let [r (resolve-global ctx head)]
    (if (and (= :var (:kind r)) (:ns r))
      (symbol (:ns r) (:name r))
      (symbol (form-sym-name head)))))
;; A recur target carries its name (the compiled self-call) and its ARITY (the
;; binding count) so a recur with the wrong number of args is a compile error,
;; like the JVM, instead of failing only at runtime on the branch that runs.
;; Establishing a target also lifts any `try` boundary crossed to get here: the
;; boundary is about reaching an OUTER target, and a fn or loop written inside a
;; try recurs to itself normally, exactly as it does on the JVM.
(defn- with-recur
  ([env name arity] (with-recur env name arity nil))
  ([env name arity prims]
   (-> env (assoc :recur name :recur-arity arity :recur-prims prims)
       (dissoc :recur-blocked :recur-casts :recur-nkinds))))



(defn- binding-vector
  "The binding vector of a (let*|loop*|letfn* [...] body*) form, as a Clojure vector."
  [items]
  (let [bvec (nth items 1 nil)]
    (when-not (form-vec? bvec)
      (analysis-error :analyze/invalid-binding "Bad binding form, expected vector"))
    (vec (form-vec-items bvec))))

;; The [name init] pair of a let or loop local BSYM whose init is the node INIT0, and
;; the env of what follows it.
(defn- bind-local [ctx env bsym init0]
  (let [nm (form-sym-name bsym)
        ;; a ^doubles/^longs/^objects/... let binding wraps its init in a
        ;; :coerce of the array kind, so jolt.passes.numeric seeds the local
        ;; for the direct aget/aset paths. A node, not a key on the init:
        ;; the inline fixpoint rebuilds inits (flatten hoists a let-valued
        ;; one, a splice replaces an invoke), and a key on the old node was
        ;; lost with it. The back end emits an array-kind coerce as its expr.
        ;; ^long/^double over a primitive init: cast once, here (hints.clj
        ;; prim-init-cast-kind); a recur into a loop local cast this way
        ;; is cast the same (analyze-recur)
        pk (prim-init-cast-kind ctx bsym init0 env)
        init0 (if pk (prim-cast-node pk init0) init0)
        ak (ahint-of ctx bsym)
        init (if ak (coerce-node ak init0) init0)
        ;; a let nested in an argument types its locals from their inits,
        ;; not seeing the tag that types this one (hints.clj jvm-type)
        init (jtag-node ctx init (form-sym-meta bsym))
        uk (binding-unbox-kind ctx bsym init)
        pc (binding-pcast bsym pk)
        ;; an explicit hint wins; init-proves-hint only fills in where the
        ;; programmer wrote nothing.
        e (-> (add-locals env [nm])
              (cond-> uk (assoc-in [:dcasts nm] uk))
              (cond-> (some? pc) (assoc-in [:pcasts nm] pc))
              (add-hint nm (or (hint-of ctx bsym) (init-proves-hint init)))
              (add-jclass nm (or (sym-tag-class ctx bsym) (init-jclass ctx init env)))
              (add-jlocal nm (binding-jlocal ctx bsym init env)))]
    [[nm init]
     (if (jvm-boolean-prim? init env)
       (assoc-in e [:jprims nm] :boolean)
       e)]))

(defn- captured-node [pairs node]
  (if (seq pairs) (assoc (let-node pairs node) :captures-places true) node))
;; A closure made in the method keeps each field it names at the value the field had
;; then, as the reference's does: inside, the name is an ordinary local, which set!
;; refuses, bound around the literal to a read made there. F analyzes the literal in
;; the env it is given.
(defn- capture-places [ctx env f]
  (let [places (:places env)
        [pairs env*] (reduce (fn [[ps e] nm]
                               (let [p (get places nm)
                                     [pair e*] (bind-local ctx e (:binder p) (read-place ctx env p))]
                                 [(conj ps pair) e*]))
                             [[] (dissoc env :places :place-self)]
                             (sort (keys places)))
        node (f env*)
        frees (set (:free-names node))]
    (captured-node (filterv (fn [[nm _]] (contains? frees nm)) pairs) node)))
;; Does NODE run without setting a field?
(defn- sets-nothing? [node]
  (case (:op node)
    (:const :quote :local :var :the-var :fn :load-time-value) true
    (:vector :map :set) (reduce-ir-children (fn [ok c] (and ok (sets-nothing? c))) true node)
    :invoke (and (= "clojure.core" (:ns (:fn node))) (= "__deftype-mutable-slot" (:name (:fn node))))
    false))
;; NODES are what one call evaluates, in order. The fields their closures capture,
;; read in front of the call, so that it still sees the literals themselves (a lazy
;; seq's thunk, a reify's methods, the fn mapv is given), and the nodes without them.
;; A closure behind something that could set a field keeps its own reads.
(defn- lift-captured [nodes]
  (loop [i 0 pairs [] out [] movable? true]
    (if (= i (count nodes))
      [pairs out]
      (let [n (nth nodes i)
            lift? (and movable? (:captures-places n))
            n* (if lift? (:body n) n)
            has (set (map first pairs))]
        (recur (inc i)
               (if lift? (into pairs (remove (fn [[nm _]] (contains? has nm)) (:bindings n))) pairs)
               (conj out n*)
               (and movable? (sets-nothing? n*)))))))

(defn- analyze-bindings [ctx bvec env]
  ;; Checked BEFORE the walk, because the walk reads pairs: an odd vector sent
  ;; (nth bvec (inc i)) past the end and the user got the raw fault that came
  ;; back — "java.lang.IndexOutOfBoundsException: index out of bounds" as the
  ;; compile error for (let [a 1 b] a). The reference reports the binding form.
  (when (odd? (count bvec))
    (analysis-error :analyze/invalid-binding
                    "Bad binding form, expected matched symbol expression pairs"))
  (loop [i 0 env env pairs []]
    (if (< i (count bvec))
      (let [bsym (nth bvec i)]
        (when-not (form-sym? bsym)
          (analysis-error :analyze/invalid-binding
                          "Bad binding form, expected symbol"))
        (if (get (form-sym-meta bsym) :jolt/mutable-field)
          (recur (+ i 2) (add-place env bsym (nth bvec (inc i))) pairs)
          (let [fi (fi-tag-class ctx bsym)
                ;; a fn bound here is named by the local (LetExpr hands the name
                ;; to the init's analysis, as a def does)
                [pair env*] (bind-local ctx env bsym
                                        (analyze ctx (if fi
                                                       (fi-adapt-form fi (nth bvec (inc i)))
                                                       (nth bvec (inc i)))
                                                 (assoc env :def-name (form-sym-name bsym))))]
            (recur (+ i 2) env* (conj pairs pair)))))
      [pairs env])))

;; What macroexpand-1 answers for a defmacro form. defmacro is a special form
;; here, so this never runs during compilation — but a tools.analyzer-style
;; consumer expands to a fixpoint and reads the result, and on the JVM that
;; result is a defn plus a setMacro, not an opaque call to defmacro. It shares
;; macro-arity-params with the special-form arm below so the reported shape
;; cannot drift from the compiled one: docstring and attr-map keep their place,
;; every arity becomes a clause, and &form/&env lead the declared params.
(defn defmacro-expansion [form]
  (let [items (vec (form-elements form))
        name-sym (nth items 1)
        after (drop 2 items)
        [after doc] (if (string? (first after)) [(rest after) (first after)] [after nil])
        [after attr] (if (form-map? (first after)) [(rest after) (first after)] [after nil])
        [after trail] (macro-trail-attr after)
        vform (list 'var name-sym)]
    (list 'do
          ;; the arity lowering is macro-fn-arities, the SAME one the special-form
          ;; arm compiles through — a second copy here is a shape that can drift
          ;; from the one the compiler actually uses.
          (concat (list (symbol "clojure.core" "defn") name-sym)
                  (when doc (list doc))
                  (when attr (list attr))
                  (macro-fn-arities after)
                  (when trail (list trail)))
          (list '. vform (list 'setMacro))
          vform)))

(defn- analyze-arity [ctx pvec body env fn-name type-method?]
  (let [pp (parse-params ctx (vec (form-vec-items pvec)))
        ;; The reference's limit (Compiler FnMethod.parse, MAX_POSITIONAL_ARITY):
        ;; more than 20 REQUIRED params is a compile error, a rest param aside.
        ;; A defmacro's &form/&env count, as they do there; a type's method does
        ;; not have the limit (hints/arglist-type-method?).
        _ (when (and (not type-method?) (> (count (:fixed pp)) 20))
            (analysis-error :analyze/invalid-arity "Can't specify more than 20 params"))
        rst (:rest pp)
        ;; uniquify over fixed AND rest together: the rest param shares the one
        ;; Scheme formal list ((lambda (a b . r))), so a positional duplicating
        ;; it ([_ x & _]) must rename too. The rest is the last occurrence and
        ;; always keeps its name, so only fixed slots ever change.
        fixed (let [u (uniquify-params (cond-> (vec (:fixed pp)) rst (conj rst)) gen-name)]
                (if rst (subvec u 0 (dec (count u))) u))
        ;; Always a recur target, variadic included: the back end gives the rest
        ;; param an ordinary positional slot (holding the collected seq), so recur
        ;; is a self-call carrying the rest seq directly — Clojure semantics.
        ;; rname is the env's recur target — a per-unit-unique token recur
        ;; resolves against (gen-name's counter keeps it unique; the ns/fn-name
        ;; prefix is only for readability). The back end labels the emitted frame
        ;; itself, so rname isn't carried on the node.
        rname (gen-name (str (compile-ns ctx) "/" (or fn-name "fn") "--"))
        names (cond-> (vec fixed) rst (conj rst) fn-name (conj fn-name))
        ;; recur arity: fixed params, +1 for a rest param (it takes the collected
        ;; seq as one positional slot). fn-name is the self-ref, not a param.
        ;; each recur slot's ^long/^double kind: a recur value is coerced as the
        ;; param was on entry. On the JVM such a param is a primitive local the
        ;; value must match, where the fn can take primitives at all: at most
        ;; four params, none of them a rest (hints.clj recur-prim-args).
        nkinds (let [nk (into {} (:nhints pp))] (cond-> (mapv #(get nk %) fixed) rst (conj nil)))
        jprim? (and (not rst) (not type-method?) (<= (count fixed) 4))
        env0 (-> (add-locals env names)
                 (with-recur rname (count nkinds) (when jprim? nkinds))
                 (assoc :recur-nkinds nkinds :recur-locals (cond-> (vec fixed) rst (conj rst))))
        env* (reduce (fn [e pr] (add-hint e (nth pr 0) (nth pr 1))) env0 (:hints pp))
        env* (reduce (fn [e pr] (add-jclass e (nth pr 0) (nth pr 1))) env* (:jclasses pp))
        env* (reduce (fn [e pr] (add-jlocal e (nth pr 0) (nth pr 1))) env* (:jlocals pp))
        ;; One of the two recur-target roots (the other is loop*): the body is
        ;; where a recur against THIS arity may legally sit, so it is where the
        ;; tail-position check starts.
        seen (recur-mark)
        body-node (analyze-body ctx body (dissoc env* :body-cx) (or (:body-cx env*) :return))
        _ (check-recur-tails-since! seen body-node)
        arity {:params fixed
               :body body-node}
        ;; carry record param hints (name -> ctor-key) for the inference to seed
        ;; the param type; only when present so a hintless arity stays a struct.
        arity (if (seq (:phints pp)) (assoc arity :phints (:phints pp)) arity)
        ;; a ^Record hint the program wrote: a declaration, guarded by the
        ;; optimizing passes rather than trusted (jolt.passes.types)
        arity (if (seq (:uphints pp)) (assoc arity :uphints (:uphints pp)) arity)
        ;; numeric param hints (name -> :long/:double) for jolt.passes.numeric.
        arity (if (seq (:nhints pp)) (assoc arity :nhints (:nhints pp)) arity)
        ;; array param hints (name -> :doubles/:longs/:ints/:bytes/:objects) for
        ;; jolt.passes.numeric: aget/aset over them lower to the unboxed flvector
        ;; path (:doubles) or the boxed-vector one (the rest).
        arity (if (seq (:ahints pp)) (assoc arity :ahints (:ahints pp)) arity)
        ;; inert primitive hints (name -> tag), for the JOLT_CHECK lint alone.
        ;; Nothing in codegen reads them — that is the point of reporting them.
        arity (if (seq (:dhints pp)) (assoc arity :dead-hints (:dhints pp)) arity)]
    ;; :rest only when variadic — an absent :rest reads back nil, same as before,
    ;; but keeps a fixed arity a nil-free struct rather than a phm.
    (if rst (assoc arity :rest rst) arity)))

;; analyze-arity over the stripped params, with the arglist's own return hint
;; attached. An explicit :ret-nhint already on the arity wins.
(defn- analyze-arity-with-ret [ctx params-form body env fn-name]
  (let [a (analyze-arity ctx (strip-arglist-meta params-form) body env fn-name
                        (arglist-type-method? params-form))
        k (arglist-ret-nkind params-form)]
    (if (and k (not (:ret-nhint a))) (assoc a :ret-nhint k) a)))

;; What the first arglist of a fn* form is marked with.
(defn- first-arglist-meta [rest-items]
  (let [p1 (first rest-items)] (arglist-meta (if (form-list? p1) (first (form-elements p1)) p1))))
;; Is a fn* form code the reference's expansion has inline?
(defn- same-objx-fn? [items rest-items]
  (or (same-objx? items)
      (let [pm (first-arglist-meta rest-items)] (and (map? pm) (get pm :jolt/same-objx) true))))
;; The class the reference has such a fn's code in, which a stack trace names its frame
;; by: the one around it, or the fn that the try it is, in context CX, is wrapped in.
(defn- same-objx-class [ctx env rest-items cx]
  (let [body (last rest-items)
        try? (and (form-list? body)
                  (let [h (first (form-elements body))] (and (form-sym? h) (= "try" (form-sym-name h)))))
        path (if (and try? (wraps? cx :try))
               (objx-in ctx env [:fn nil (form-position body)])
               (:objx env))]
    (when path (objx-path-name path))))
;; The class this fn compiles into (see *objx*). A type's method (the deftype,
;; defrecord and reify macros mark its arglist with the class's name) is a method
;; OF that class, not a class of its own; a fn the jolt macros add where the
;; reference's expansion has none (^:jolt/same-objx on the fn* symbol) stays in
;; its enclosing class, its body in the context of the call it is passed to (the
;; reference's code sits there inline); defn's own name for its fn is the def's.
(defn- fn-objx-env [ctx form items env named fn-name rest-items]
  (let [pm (first-arglist-meta rest-items)
        dn (:def-name env)
        env (dissoc env :def-name)]
    (cond
      (and (map? pm) (string? (get pm :jolt/objx))) (assoc env :objx [{:class (get pm :jolt/objx)}] :deferred? true)
      (same-objx-fn? items rest-items)
      (let [cx (or (:up-here env) :expression)]
        (assoc env :body-cx cx :fn-class (same-objx-class ctx env rest-items cx)))
      :else
      (let [nm (when named (form-sym-meta (nth items 1)))
            defn-self? (and (map? nm) (get nm :jolt/defn))
            pos (form-position form)
            pos (if (:objx env) pos (unit-pos pos))
            seg (cond (and named (not defn-self?)) [:named fn-name pos]
                      dn (if (:objx env) [:def-id dn pos] [:def dn pos])
                      defn-self? [:def fn-name pos]
                      :else [:fn nil pos])
            path (objx-in ctx env seg)
            ;; the enclosing fn's spelling, when the env still holds the path it
            ;; spelled: a fn nested N deep then spells one segment, not N, and
            ;; its prefix is the very name its parent reports
            sp (:objx-spelled env)
            nm (if (and sp (identical? (nth sp 0) (:objx env)))
                 (str (nth sp 1) (objx-seg-name seg))
                 (objx-path-name path))]
        ;; the fn's own class name, which (class f) reports (:class on the node)
        (assoc env :objx path :objx-spelled [path nm] :fn-class nm :deferred? true)))))

;; Is the form's own head already the bare, meta-free symbol fn*? Then the form IS
;; what :src-form rebuilds and the rebuild can be skipped — see analyze-fn.
(defn- fn-head-canonical? [items]
  (let [h (first items)]
    (and (form-sym? h)
         (nil? (form-sym-ns h))
         (= "fn*" (form-sym-name h))
         (let [m (form-sym-meta h)] (or (nil? m) (zero? (count m)))))))

(defn- analyze-fn-literal [ctx form items env]
  (let [env0 env
        named (form-sym? (nth items 1))
        ;; a defn's fn: its name labels the class and trace frames only, and a
        ;; self-call goes through defn-var, as the reference's unnamed fn's does
        [fn-name defn-var self] (fn-name+defn-var (compile-ns ctx) items named (:def-dynamic? env))
        rest-items (if named (drop 2 items) (drop 1 items))
        env (fn-objx-env ctx form items env named fn-name rest-items)
        fn-class (:fn-class env)
        env (dissoc env :fn-class)
        first* (strip-arglist-meta (first rest-items))
        node (cond
               (form-vec? first*)
               (fn-node fn-name [(analyze-arity-with-ret ctx (first rest-items) (rest rest-items)
                                                         env self)])
               (form-list? first*)
               (fn-node fn-name
                        (check-fn-arities
                         rest-items
                         (mapv (fn [clause]
                                 (when-not (form-list? clause)
                                   (analysis-error :analyze/invalid-fn-parameters
                                                   (str "fn* clause " (pr-str clause)
                                                        " should be a list of a parameter vector and a body")))
                                 (let [cl (vec (form-elements clause))]
                                   (analyze-arity-with-ret ctx (first cl) (rest cl) env self)))
                               rest-items)))
               :else (analysis-error :analyze/invalid-fn-parameters
                                     "Parameter declaration should be a vector"))
        ;; :src-form is the original post-expansion (fn* params body…) form —
        ;; what the image rebuilds from; :free-names the original names of the
        ;; locals it captures. Attached to named fns too (invisible to emission
        ;; unless read; the prelude mint ignores them).
        ;;
        ;; The rebuild exists to normalize a clojure.core-QUALIFIED head (a macro's
        ;; syntax-quote can produce one, and analyze-list* dispatches on either
        ;; spelling) down to the bare fn*. When the head is already bare the rebuild
        ;; produces a form equal to the one we were handed, so hand back the ORIGINAL
        ;; OBJECT instead. That is not a micro-optimization: a nested literal's
        ;; :src-form is then the very object sitting inside its parent's :src-form,
        ;; which is what lets the back end emit the parent's registration by pointing
        ;; at the nested one rather than walking into it again (fnsrc-flush). Rebuilt,
        ;; the two are equal and not identical, and the back end has no cheap way to
        ;; discover the relationship — jolt seqs do not cache their hash, so testing
        ;; equality costs the subtree the sharing was meant to save.
        ;; a local the body names is free only if bound outside the literal:
        ;; with none in scope (a top-level defn) there is nothing to walk for
        free-names (if (empty? (:locals env0)) [] (fn-free-names (:arities node) fn-name))
        ;; code that reads a deftype's mutable fields (analyze-fn) has no text of its
        ;; own to be rebuilt from: their names mean nothing outside the method
        node (if (:places env0)
               (assoc node :live-names free-names)
               (assoc node
                      :src-form (if (fn-head-canonical? items) form (cons 'fn* (rest items)))
                      :free-names free-names))
        node (cond-> node fn-class (assoc :class fn-class) defn-var (assoc :defn-var defn-var))
        ;; ^{:once true} on the fn* symbol, as the reference's lazy-seq writes it:
        ;; the fn runs at most once, so its captures may be let go as it runs
        ;; (backend_scheme.clj emit-fn)
        hm (form-sym-meta (first items))
        node (if (and (map? hm) (get hm :once)) (assoc node :once true) node)]
    node))

;; A fn literal. In a deftype's method it takes the mutable fields it names by value
;; (capture-places), unless the reference has its code inline.
(defn- analyze-fn [ctx form items env]
  (if (and (:places env) (not (same-objx-fn? items (drop (if (form-sym? (nth items 1)) 2 1) items))))
    (capture-places ctx env (fn [e] (analyze-fn-literal ctx form items e)))
    (analyze-fn-literal ctx form items env)))

;; NODE's value carrying the metadata form M, which is analyzed: its values may be
;; expressions, ^{:a (f)}. nil M passes the node through.
(defn- with-node-meta [ctx m env node]
  (if (nil? m) node (invoke (var-ref "clojure.core" "with-meta") [node (analyze ctx m env)])))
;; A fn literal's metadata is the fn's, as FnExpr's fmeta: the position the
;; reader adds and :rettag are not.
(defn- analyze-fn-form [ctx form items env]
  (let [m (dissoc (form-coll-meta form) :line :column :file :rettag)]
    (with-node-meta ctx (when (seq m) m) (dissoc env :def-name) (analyze-fn ctx form items env))))

;; Fold one try clause into {:body :catches :finally :finally?}.
;; Clause ordering, like the JVM: body exprs, then catches, then at most one
;; finally which must be last. Enforced eagerly (plain throw) so a misplaced
;; clause is a compile error rather than a silently-relocated body form.
(defn- add-try-clause [acc c]
  (let [head (when (form-list? c) (first (vec (form-elements c))))
        hname (when (and head (form-sym? head)) (form-sym-name head))]
    (when (:finally? acc)
      (analysis-error :analyze/invalid-try
                      "finally clause must be last in try expression"))
    (cond
      (= hname "catch")
        (let [cl (vec (form-elements c))]
          ;; (catch class binding body*) — binding (3rd elem) MUST be a symbol.
          ;; Validate eagerly (plain throw, NOT uncompilable, so it's a real
          ;; error rather than a compile->interpret punt) instead of letting
          ;; form-sym-name crash on a non-symbol.
          (when (or (< (count cl) 3) (not (form-sym? (nth cl 2))))
            (analysis-error :analyze/invalid-try
                          "Unable to parse catch clause; expected (catch class binding body*)"))
          (update acc :catches conj cl))
      (= hname "finally")
        (assoc acc :finally? true :finally (rest (vec (form-elements c))))
      :else
        (do
          ;; a body expr after a catch is illegal — only catch/finally may follow.
          (when (seq (:catches acc))
            (analysis-error :analyze/invalid-try
                  "Only catch or finally clause can follow catch in try expression"))
          (update acc :body conj c)))))

(defn- analyze-try [ctx form items env]
  (let [wrapped? (wraps? (or (:here env) :expression) :try)
        env (if wrapped? (wrapper-env ctx form env) env)
        parts (reduce add-try-clause
                      {:body [] :catches [] :finally nil :finally? false}
                      (rest items))
        ;; Multiple catch clauses dispatch on the thrown value's class, in order. Lower
        ;; them to ONE guard binding a fresh local, then a nested-if chain testing each
        ;; clause's class with (instance? C e) — which respects the exception supertype
        ;; hierarchy — plus __catch-broad? for an untyped host condition. No match
        ;; re-throws. (The earlier single-catch IR ignored the class and caught
        ;; everything; this gives real per-class dispatch.) :catch-sym/:catch-body/
        ;; :finally are added only when present — an absent key must stay absent (a
        ;; nil-valued key would make the node a phm and force back-end densification).
        ;; `recur` may not cross a try. On the JVM that is a bytecode limit; here the
        ;; lowering re-enters the handler scope each iteration without leaving the
        ;; previous one, so a recur that crossed one leaked ~400 bytes an iteration and
        ;; ran `finally` bodies LIFO at loop exit rather than per iteration — and with
        ;; no loop condition it simply hung. The target stays VISIBLE (with-recur in an
        ;; inner fn/loop lifts this again); marking the boundary rather than dropping
        ;; :recur is what lets the recur arm tell "no target at all" from "a target it
        ;; may not reach", which are different diagnostics.
        ;;
        ;; Body and catch/finally are marked differently because the reference reports
        ;; them differently: the body is "Cannot recur across try", while a catch or
        ;; finally is not a tail position in the first place and reports as such.
        benv (assoc env :recur-blocked :try)
        tenv (assoc env :recur-blocked :non-tail)
        n (own-fn {:op :try :body (analyze-body ctx (:body parts) benv :return)} wrapped?)
        n (if (seq (:catches parts))
            (let [evar-name (gen-name "catch")
                  raw-name (gen-name "catch-raw")
                  evar (symbol evar-name)]
              (assoc n :catch-sym evar-name
                       :catch-raw-sym raw-name
                       :catch-body (analyze-body ctx (list (catch-dispatch-form evar (:catches parts)))
                                                 (add-locals tenv [evar-name]) :expression)))
            n)
        n (if (:finally parts)
            (assoc n :finally (analyze-body ctx (:finally parts) (dissoc tenv :case-value?) :statement))
            n)]
    n))

;; letfn*: (letfn* [name1 fn1 name2 fn2 …] body*) — the special form Clojure's
;; letfn macro expands to (flat name/fn-form pairs, the fn forms already named).
;; The named local fns are MUTUALLY recursive, so bind every name into the env
;; BEFORE analyzing any fn form — each then resolves its siblings (and itself) as
;; locals. Emitted as a :let flagged :letrec so the back end lowers it to
;; `letrec*`.
(defn- analyze-letfn* [ctx form items env]
  (let [env   (if (wraps? (:here env) :letfn) (wrapper-env ctx form env) env)
        bvec  (binding-vector items)
        n     (quot (count bvec) 2)
        names (mapv (fn [i] (form-sym-name (nth bvec (* 2 i)))) (range n))
        env*  (add-locals env names)
        [pairs inits] (lift-captured (mapv (fn [i] (analyze ctx (nth bvec (inc (* 2 i))) env*)) (range n)))]
    (captured-node pairs
                   {:op :let :letrec true :bindings (mapv vector names inits)
                    :body (analyze-body ctx (drop 2 items) env* (or (:here env) :expression))})))

;; Clojure evaluates def metadata values as expressions: ^{:k (f)} stores the
;; result of (f), ^{:a some-fn} stores the fn value. Build an IR map that evaluates
;; each value at def time. A resolved :tag class name becomes the Class object
;; (jolt.host/jolt-class-for), as the JVM stores the Class itself in var meta;
;; primitive hints like `double` stay quoted symbols, and a :tag written as a call,
;; ^{:tag 'String}, is evaluated like any other value. nil when there's no
;; metadata, so a plain def keeps the cheap static path.
(defn- def-meta-expr [ctx base env]
  (when (pos? (count base))
    (map-node (mapv (fn [p]
                      (let [k (first p) v (second p)]
                        ;; :arglists is DATA, so it is quoted rather than evaluated.
                        ;; Two shapes reach here: the parameter vectors defn/defmacro
                        ;; derive (a bare seq of vectors) and a user's explicit
                        ;; {:arglists '([x])} (a (quote …) form, since attr-map values
                        ;; are ordinarily evaluated). Quoting the latter as-is would
                        ;; store the quote form itself, so unwrap it first — one
                        ;; (quote …) layer either way.
                        [(const k)
                         (cond (= k :arglists) (quote-node (le/unquote-form v))
                               (and (= k :tag) (string? v))
                               (invoke (var-ref "jolt.host" "jolt-class-for") [(const v)])
                               (and (= k :tag) (not (form-list? v))) (quote-node v)
                               :else (analyze ctx v env))]))
                    (seq base)))))

;; Stamp a top-level def's source position onto both the node (:pos, for the
;; success checker / native stack traces) and its var metadata (:line/:column/
;; :file, like the JVM Compiler). pos is the reader's {:line :column (:file)} for
;; the ORIGINAL form. The position merges into the static :meta so a plain
;; (def x 1) carries it; when the def already evaluates metadata (a defn's
;; :arglists/:doc, or ^{:k (f)}), the :meta-expr is rebuilt from the merged meta so
;; position rides the evaluated path too. Non-def nodes (a cast/:invoke) keep the
;; :pos-only stamp.
;; A position with no :file of its own -- a form eval'd at runtime, a -e or REPL
;; entry, a load-string -- names the file being compiled the way DefExpr does:
;; *file*, or "NO_SOURCE_FILE" when that is nil (a load-string binds it so).
(defn- def-file-pos [pos]
  (if (contains? pos :file)
    pos
    (assoc pos :file (or clojure.core/*file* "NO_SOURCE_FILE"))))

(defn- stamp-def-pos [ctx env node pos]
  (if (and pos (#{:def :defmacro} (:op node)))
    (let [new-meta (merge (or (:meta node) {}) (def-file-pos pos))
          node (assoc node :pos pos :meta new-meta)]
      (if (:meta-expr node)
        (assoc node :meta-expr (def-meta-expr ctx new-meta env))
        node))
    (if pos (assoc node :pos pos) node)))

;; [init node-meta] for a def whose name is hinted TAG. A ^double/^long hint on a
;; defn's name applies to all arities of its fn, where no class is around the defn:
;; the reference's defn hands the tag to its fn as :rettag, which one inside a let
;; or a fn does not get, nor a plain def. The hint is then no promise about what a
;; call answers (host-contract.ss hc-cell-num-ret).
(defn- apply-ret-hint [init node-meta tag env]
  (let [kind (tag->nkind tag)]
    (cond (nil? kind) [init node-meta]
          (and (:defn-var init) (nil? (:objx env))) [(with-ret-nhint init kind) node-meta]
          (= :const (:op init)) [init node-meta]
          :else [init (assoc node-meta :jolt/num-ret :none)])))

(defn- analyze-def [ctx items env]
  (check-def-form items)
  (let [name-sym (nth items 1)]
    (if (< (count items) 3)
      ;; (def name) with no init (declare): intern + reserve the cell so a forward
      ;; reference resolves; the back end keys on :no-init.
      (let [nm (form-sym-name name-sym) cur (compile-ns ctx)]
        (host-intern! ctx cur nm)
        ;; keep the reader meta: (def ^:dynamic *x*) must be bindable before
        ;; its root is set (the backend emits set-var-meta! beside declare-var!).
        {:op :def :ns cur :name nm :no-init true
         :meta (or (form-sym-meta name-sym) {})})
      ;; (def name docstring value): docstring is form 2, value form 3, else the
      ;; docstring is taken as the value.
      (let [nm (form-sym-name name-sym)
            cur (compile-ns ctx)
            has-doc (and (> (count items) 3) (string? (nth items 2)))
            val-form (nth items (if has-doc 3 2))
            base0 (or (form-sym-meta name-sym) {})
            ;; resolve a ^Type hint to the name of the class it means in this
            ;; namespace at def time, as the JVM compiler does (^String ->
            ;; java.lang.String, ^Rec -> the ns's own); unknown hints pass.
            ;; def-meta-expr turns the resolved name into the Class object at
            ;; runtime (the JVM stores the Class itself in var meta).
            tag (get base0 :tag)
            tag-cls (when (and tag (not (array-word-tag? tag))) (tag-class ctx tag))
            base-meta (if tag-cls (assoc base0 :tag tag-cls) base0)
            node-meta (if has-doc (assoc base-meta :doc (nth items 2)) base-meta)]
        (host-intern! ctx cur nm)
        (let [init (analyze ctx val-form (assoc env :def-name nm :def-dynamic? (boolean (get base0 :dynamic))))
              [init node-meta] (apply-ret-hint init node-meta tag env)
              node (def-node cur nm init node-meta)
              me (def-meta-expr ctx node-meta env)]
          (if me (assoc node :meta-expr me) node))))))

(defn- analyze-set-member [ctx ti thead val-node env]
  (cond
    ;; (set! (.-field obj) v) and (set! (.field obj) v) both set an instance
    ;; field in Clojure; accept either. The "." static-field head is handled
    ;; by the next arm (it isn't a .-/.name field head).
    (and (> (count thead) 1) (= \. (first thead)))
    (set-field-node ctx (nth ti 1) (analyze ctx (nth ti 1) env) (subs thead 1) val-node env)
    ;; (set! (. Class member) val) — a host static-field set. clojure.spec.alpha
    ;; toggles clojure.lang.RT/checkSpecAsserts this way. Lowered to a runtime
    ;; jolt.host/set-static-field! call (the read side is a :host-static ref).
    (and (= thead ".") (>= (count ti) 3) (form-sym? (nth ti 1)) (form-sym? (nth ti 2))
         (= :class (:kind (resolve-global ctx (nth ti 1)))))
    (invoke (var-ref "jolt.host" "set-static-field!")
            [(const (:name (resolve-global ctx (nth ti 1))))
             (const (form-sym-name (nth ti 2))) val-node])
    ;; (set! (. obj -field) val) and (set! (. obj field) val) — the two-part
    ;; spelling of the instance-field set above; a deftype method writes its
    ;; mutable fields as (set! (. this -field) v). After the static arm, so a
    ;; class name in the object position still means a static field.
    (and (= thead ".") (= 3 (count ti)) (form-sym? (nth ti 2)))
    (set-field-node ctx (nth ti 1) (analyze ctx (nth ti 1) env) (form-sym-name (nth ti 2)) val-node env)
    :else (analysis-error :analyze/invalid-set "Invalid assignment target")))

(defn- analyze-set-var [ctx target val-node env]
  (when (and (nil? (form-sym-ns target)) (local? env (form-sym-name target)))
    (analysis-error :analyze/invalid-set
                    (str "Cannot assign to non-mutable: " (form-sym-name target))))
  (let [r (resolve-global ctx target)]
    (when-not (= :var (:kind r)) (analysis-error :analyze/invalid-set "Invalid assignment target"))
    {:op :set-var :the-var (the-var (:ns r) (:name r)) :val val-node}))

;; (set! (.-field obj) v) mutates a deftype instance field in place, and (set! f v) a
;; mutable field of the type whose method it is in; (set! *var* v)
;; sets the var's innermost thread binding through jolt.host/set-var! — Var.set,
;; which throws when there is none rather than establishing a root. A local target
;; or any other shape is uncompilable.
(defn- analyze-set! [ctx items env]
  (when-not (= 3 (count items))
    (analysis-error :analyze/invalid-set "Malformed assignment, expecting (set! target val)"))
  (let [target (nth items 1)
        val-node (analyze ctx (nth items 2) env)
        ti (when (form-list? target) (vec (form-elements target)))
        thead (when (and ti (pos? (count ti)) (form-sym? (first ti)))
                (form-sym-name (first ti)))]
    (cond
      thead (analyze-set-member ctx ti thead val-node env)
      (form-sym? target) (if-let [place (place-of env target)]
                           (write-place place val-node)
                           (analyze-set-var ctx target val-node env))
      :else (analysis-error :analyze/invalid-set "Invalid assignment target"))))

;; (monitor-enter x) / (monitor-exit x) — the raw monitor ops, lowered to the same
;; identity-keyed per-object mutex `locking` takes, so the two compose. Both
;; evaluate to nil, matching the JVM (which emits a NIL after the monitor op).
(defn- analyze-monitor-op [ctx items env op]
  (when-not (= 2 (count items))
    (analysis-error :analyze/invalid-arity
            (str "Wrong number of args (" (dec (count items)) ") passed to: " op)))
  (invoke (var-ref "jolt.host" op) [(analyze ctx (nth items 1) env)]))

;; The special forms below each get a function of their own, so analyze-special
;; reads as the dispatch table it is. Each checks its form's SHAPE before reading
;; it: an (nth items i) past the end, or form-vec-items over a symbol, surfaced as
;; :analyze/internal-failure with a raw IndexOutOfBounds or "Don't know how to
;; create ISeq" for (throw), (def), (let* x 1) and (set!). The messages are the
;; reference compiler's own.

;; A quoted datum is the value the reader built, metadata and all, as the
;; reference's ConstantExpr emits it: user metadata (rewrite-clj coerces
;; '^:x (4 5 6) and expects the meta back) and, on a list, the reader's
;; :line/:column -- (meta '(a b)) is {:line 1, :column 2} on the JVM, nested
;; lists included. The back end's quote emit carries it (literals.clj
;; *quote-meta*), dropping only the :file jolt's reader adds for itself.
(defn- analyze-quote [ctx items env]
  (when-not (= 2 (count items))
    (analysis-error :analyze/invalid-arity
                    (str "Wrong number of args (" (dec (count items)) ") passed to quote")))
  (let [qf (second items)]
    ;; Quoting a live VALUE a macro spliced is the value — (quote 5) is
    ;; 5, and (quote <fn>) is that fn — so it rebuilds the same way an
    ;; unquoted one does rather than going to the quoted-data emitter,
    ;; which can only render what has reader syntax. embed-plan answers
    ;; nil for every ordinary form, so this asks one question instead of
    ;; restating the list of shapes analyze already recognizes.
    (if-let [plan (embed-plan qf)]
      (embedded-plan-node ctx plan env)
      (quote-node qf))))

;; 2 or 3 argument forms only (spec 03-special-forms X1)
(defn- analyze-if [ctx items env]
  (when (or (< (count items) 3) (> (count items) 4))
    (analysis-error :analyze/invalid-if
                    (if (< (count items) 3)
                      "Too few arguments to if"
                      "Too many arguments to if")))
  (let [benv (assoc env :cx (or (:here env) :expression))]
    (if-node (analyze ctx (nth items 1) env)
             (analyze ctx (nth items 2) benv)
             (if (> (count items) 3)
               (analyze ctx (nth items 3) benv)
               (const nil)))))

(defn- analyze-throw [ctx form items env]
  (let [env (if (wraps? (:here env) :throw) (wrapper-env ctx form env) env)]
  (case (count items)
    1 (analysis-error :analyze/invalid-throw
                      "Too few arguments to throw, throw expects a single Throwable instance")
    2 (let [node (throw-node (analyze ctx (nth items 1) env))
            m (form-coll-meta form)]
        ;; a case's own throw, for no clause matching, leaves its type to the clauses
        (if (and (map? m) (get m :jolt/case)) (assoc node :jtag :recur) node))
    (analysis-error :analyze/invalid-throw
                    "Too many arguments to throw, throw expects a single Throwable instance"))))

(defn- analyze-let* [ctx form items env]
  (let [env (if (wraps? (:here env) :let) (wrapper-env ctx form env) env)
        bvec (binding-vector items)
        [pairs env*] (analyze-bindings ctx bvec env)
        hm (form-sym-meta (first items))
        env* (if (and (map? hm) (get hm :jolt/case)) (assoc env* :case-value? true) env*)
        body (analyze-body ctx (drop 2 items) env* (or (:here env) :expression))]
    (let-node (bind-self env env* pairs) body)))

(defn- analyze-loop* [ctx form items env]
  (let [hm (form-sym-meta (first items))
        ;; ^:jolt/up-context: the loop stands for the form it sits in (doseq's
        ;; (do loop nil) is the reference's bare loop)
        ;; (a form the loader runs on its own, a top-level do unrolled, has no
        ;; enclosing form: its own context then)
        here (if (and (map? hm) (get hm :jolt/up-context)) (or (:up-here env) (:here env)) (:here env))
        wrapped? (and (wraps? (or here :expression) :loop) (not (same-objx? items)))
        env (if wrapped? (wrapper-env ctx form env) env)
        bvec (binding-vector items)
        rname (gen-name "loop")
        [pairs env*] (analyze-bindings ctx bvec env)
        casts (mapv (fn [[nm _]] (or (get (:pcasts env*) nm) nil)) pairs)
        body-env (cond-> (assoc (with-recur env* rname (quot (count bvec) 2)
                                            (loop-boolean-prims ctx (mapv first pairs) env*))
                                :recur-locals (mapv first pairs))
                   (some some? casts) (assoc :recur-casts casts))
        ;; The other recur-target root (see analyze-arity): a recur
        ;; against THIS loop may only sit in tail position of its body.
        body-node (loop-body ctx (mapv first pairs) body-env #(analyze-body ctx (drop 2 items) % :return))]
    (check-recur-tails! body-node)
    (own-fn {:op :loop :bindings pairs :body body-node} wrapped?)))

(defn- analyze-recur [ctx form items env]
  (count-recur!)
  (let [arity (:recur-arity env)
        n (dec (count items))]
    (when-not (:recur env)
      (analysis-error :analyze/invalid-recur
                      "Cannot recur here: no enclosing loop or fn"))
    ;; A target exists but a `try` stands between here and it. Reported
    ;; before the arity check because the arity is beside the point when
    ;; the recur cannot happen at all, and with the reference's own two
    ;; messages: a try body may not be recurred ACROSS, while a catch or
    ;; finally is not a tail position to begin with.
    (case (:recur-blocked env)
      :try (analysis-error :analyze/invalid-recur "Cannot recur across try")
      :non-tail (analysis-error :analyze/invalid-recur
                                "Can only recur from tail position")
      nil)
    (when (and arity (not= n arity))
      (analysis-error :analyze/invalid-recur
                      (str "Mismatched argument count to recur, expected: " arity
                           " args, got: " n)))
    ;; Carry the recur's own source position: the tail-position check is
    ;; a pass over the finished tree, long after the position box has
    ;; moved on, so the node is the only thing that still knows where
    ;; this recur was written. nil for a macro-built recur with no
    ;; reader metadata, which falls back to the enclosing form.
    (let [args (mapv #(analyze ctx % env) (rest items))
          ;; a loop local cast at its binding takes each recur value cast too
          args (if-let [cs (:recur-casts env)]
                 (mapv (fn [a k] (if k (prim-cast-node k a) a)) args cs)
                 args)
          ;; a ^long/^double fn parameter takes each recur value coerced too
          args (recur-prim-args ctx env args)
          _ (note-recur! ctx env args)
          node {:op :recur :args args}
          p (form-position form)]
      (if p (assoc node :pos p) node))))

;; (var sym): the var itself, resolved at compile time. A non-symbol
;; argument and an unresolvable symbol are distinct errors; the latter uses
;; the reference wording. Note (var String) succeeds where the JVM refuses:
;; jolt holds imported classes in vars, so the symbol resolves as :var.
(defn- analyze-var [ctx items]
  (let [sym (second items)]
    (when-not (form-sym? sym)
      (analysis-error :analyze/invalid-var-reference
                      (str "The argument to `var` must be a symbol, got: " (pr-str sym))))
    (let [r (resolve-global ctx sym)]
      (if (= :var (:kind r))
        (the-var (:ns r) (:name r))
        (analysis-error :analyze/unresolved-var
                        (str "Unable to resolve var: "
                             (if-let [ns (form-sym-ns sym)] (str ns "/") "")
                             (form-sym-name sym) " in this context"))))))

;; A defmacro that is not top-level (the spine intercepts those) — e.g. one
;; produced by a macro like (when … (defmacro …)). Lower it the way the spine
;; does: def the expander fn, then mark the var a macro at runtime so later
;; forms expand it. Strip a leading docstring / attr-map, as defmacro allows.
(defn- analyze-defmacro [ctx items env]
  (let [name-sym (nth items 1)
        nm (form-sym-name name-sym)
        cur (compile-ns ctx)
        after (drop 2 items)
        [after doc] (if (string? (first after)) [(rest after) (first after)] [after nil])
        [after attr] (if (form-map? (first after)) [(rest after) (first after)] [after nil])
        ;; …and a TRAILING attr-map, which defn takes too (the JVM's
        ;; defmacro hands it the whole fdecl, that map included). It
        ;; used to run through the arity lowering, becoming a bogus
        ;; ([&form &env]) clause and a [:k 1] entry in :arglists.
        [after trail] (macro-trail-attr after)
        ;; build (fn params body…) and analyze it through the fn MACRO
        ;; so a destructuring macro arglist desugars (the fn* primitive
        ;; would not), then def it and mark the var a macro. Head with
        ;; the QUALIFIED clojure.core/fn so it resolves to the real fn
        ;; macro even when the macro being defined is `fn` (schema/s/fn)
        ;; or the ns excluded it.
        fn-form (cons (symbol "clojure.core" "fn") (macro-fn-arities after))
        ;; var meta like defn: ^meta on the name, docstring, attr-map, arglists
        arglists (cond (empty? after) nil          ; (defmacro m) declares none
                       (form-list? (first after)) (map first after)
                       :else (list (first after)))
        ;; the derived arglists is a DEFAULT: an explicit :arglists in
        ;; the attr-map (or on the name) overrides it, as defn allows.
        ;; Merging it last instead silently discarded the user's value.
        ;; Precedence is DEFN'S, because on the JVM this form becomes a
        ;; defn: name metadata < the derived arglists < docstring <
        ;; leading attr-map < trailing attr-map. So ^{:arglists …} on
        ;; the NAME does not override (the JVM ignores it there),
        ;; {:arglists …} in an attr-map does, and an attr-map's :doc
        ;; beats the docstring — which is what jolt's own defn already
        ;; did while this arm had the docstring winning.
        base (merge (or (form-sym-meta name-sym) {})
                    (if arglists {:arglists arglists} {})
                    (if doc {:doc doc} {})
                    (or attr {})
                    (or trail {}))
        meta-expr (def-meta-expr ctx base env)]
    (host-intern! ctx cur nm)
    ;; :meta stays beside :meta-expr, as on a :def node: stamp-def-pos rebuilds
    ;; the :meta-expr from :meta merged with the form's position.
    (merge {:op :defmacro :ns cur :name nm
            ;; the macro's fn is the def's (the reference's defmacro is a defn),
            ;; so its class is ns$name
            :fn (analyze ctx fn-form (assoc env :def-name nm))
            :meta base}
           (if meta-expr {:meta-expr meta-expr} {}))))

;; (jolt.host/load-time-value expr) — Common Lisp's load-time-value: EXPR is
;; evaluated once, when the top-level form containing it is loaded (from source
;; or from a compiled artifact alike), and every evaluation of the site reads that
;; value. It is what a JVM class's static initializer is to the constants it sets
;; up, and it is how code captures something that holds while it LOADS — the
;; context a jolt.loader namespace is loaded into — without baking in what held
;; when it was compiled. EXPR sees no locals: it runs before any of them exist.
(defn- analyze-load-time-value [ctx items]
  (when-not (= 2 (count items))
    (analysis-error :analyze/invalid-load-time-value
                    (str "load-time-value takes one expression, got " (dec (count items)))))
  {:op :load-time-value :expr (analyze ctx (second items) (empty-env))})

(defn- analyze-do [ctx items env]
  (analyze-body ctx (rest items) env
                (or (if (get (form-sym-meta (first items)) :jolt/up-context)
                      (or (:up-here env) (:here env)) (:here env))
                    :expression)))

(defn- analyze-try-positioned [ctx form items env]
  (let [node (analyze-try ctx form items env)
        p (or (form-position form) (current-form-position))]
    (if p (assoc node :pos p) node)))

;; The special forms, by name: each analyzer takes (ctx op form items env). A map
;; rather than one case, so the dispatch reads as the table it is.
(def ^:private special-analyzers
  {"quote"   (fn [ctx _ form items env]
               (if-let [made (form-replayed-const form)]
                 (analyze ctx made env)
                 (analyze-quote ctx items env)))
   "if"      (fn [ctx _ _ items env] (analyze-if ctx items env))
   "do"      (fn [ctx _ _ items env] (analyze-do ctx items env))
   "throw"   (fn [ctx _ form items env] (analyze-throw ctx form items env))
   "def"     (fn [ctx _ _ items env] (analyze-def ctx items env))
   "let*"    (fn [ctx _ form items env] (analyze-let* ctx form items env))
   "loop*"   (fn [ctx _ form items env] (analyze-loop* ctx form items env))
   "recur"   (fn [ctx _ form items env] (analyze-recur ctx form items env))
   "try"     (fn [ctx _ form items env] (analyze-try-positioned ctx form items env))
   ;; (monitor-enter x) / (monitor-exit x) — the bare halves of `locking`, which
   ;; is a macro over the same jolt.host per-object monitor. Libraries that
   ;; expand their own locking macro rather than calling clojure.core/locking
   ;; emit these directly (borkdude/dynaload does, under malli), so lower them
   ;; to that seam instead of punting. Like the JVM, both yield nil.
   "monitor-enter" (fn [ctx op _ items env] (analyze-monitor-op ctx items env op))
   "monitor-exit"  (fn [ctx op _ items env] (analyze-monitor-op ctx items env op))
   "letfn*"  (fn [ctx _ form items env] (analyze-letfn* ctx form items env))
   "fn*"     (fn [ctx _ form items env] (analyze-fn-form ctx form items env))
   ;; Lower the backtick to construction code (zero runtime cost), then analyze
   ;; it — the macroexpand/compile-time step, per read -> macroexpand -> compile.
   "syntax-quote" (fn [ctx _ _ items env] (analyze ctx (form-syntax-quote-lower ctx (second items)) env))
   "var"     (fn [ctx _ _ items _] (analyze-var ctx items))
   "defmacro" (fn [ctx _ _ items env] (analyze-defmacro ctx items env))
   "set!"    (fn [ctx _ _ items env] (analyze-set! ctx items env))
   "load-time-value" (fn [ctx _ _ items _] (analyze-load-time-value ctx items))})

(defn- analyze-special [ctx op form items env]
  (if-let [f (get special-analyzers op)]
    (f ctx op form items env)
    (analysis-error :analyze/unsupported-special-form
                    (str "Unsupported special form: " op))))

;; The list form's source position on a node, when the reader recorded one —
;; the same stamp an :invoke carries. A host call in tail position stores it as
;; its trace site (backend sited host call), and it is what a report names when
;; the host raises from inside the call.
(defn- stamp-pos [node form]
  (let [p (form-position form)]
    (if p (assoc node :pos p) node)))

;; The class the JVM compiler would resolve (.m target …) against (hints.clj
;; host-call-resolution): a tag written on the target form wins, ^Object included,
;; which names a class with no such method and so leaves the call reflective. HEAD
;; is the symbol of a qualified call, (List/.remove l 0), nil for the others: its
;; class part wins over all of them, and its :param-tags type the arguments.
(defn- analyze-host-call [ctx hname items env head]
  (when (< (count items) 2)
    (analysis-error :analyze/invalid-member-access
      (str "Malformed member expression, expecting (.method target ...): " hname)))
  (let [raw (nth items 1)
        target (analyze ctx raw env)
        args (mapv #(analyze ctx % env) (drop 2 items))
        {:keys [cls host-fn] :as resolution}
        (host-call-resolution ctx raw target (subs hname 1) args env
                              (when head (form-sym-ns head))
                              (when head (get (form-sym-meta head) :param-tags)))]
    (if host-fn
      ;; an overload that answers differently from the method of that name on
      ;; some receiver (Map.forEach on a jolt map, an Iterable too)
      (invoke (var-ref "jolt.host" host-fn) (into [target] args))
      ;; a receiver of a known class resolves the method, and its primitive
      ;; double or float result types the call: (.doubleValue ^Long x)
      (let [hname (str "." (field-read-member cls (subs hname 1) args))
            node (host-call-node hname raw target args resolution)]
        (if cls (stamp-prim-ret ctx node env) node)))))

;; `(Class. args*)` and `(new Class args*)` -> a :host-new node carrying the class
;; token and the analyzed args. The Chez back end lowers it to a runtime
;; constructor dispatch.
(defn- analyze-ctor [ctx class form args env]
  ;; Qualify a bare (Name. …) to the class this ns maps the name to, a type it
  ;; defines or an import, so a deftype named like a built-in host class
  ;; (tools.reader's PushbackReader) resolves to the deftype here while an unrelated
  ;; ns's bare (PushbackReader. …) still reaches java.io.PushbackReader.
  ;; A throwable is captured where it is constructed, so the node takes the
  ;; form's position as a call's does.
  (assoc (host-new (or (deftype-ctor-class ctx class) class) (mapv #(analyze ctx % env) args))
         :pos (or (form-position form) (current-form-position))))

;; jolt.ffi/__ccallable: the foreign-CALLBACK form (via the jolt.ffi/foreign-callable
;; macro) — the inverse of __cfn. It wraps a jolt fn as a C-callable function
;; pointer so C can call back INTO jolt (GTK signal handlers, qsort comparators).
;; Shape:
;;   (jolt.ffi/__ccallable f [:argtype ...] :rettype)                ; thread stays active
;;   (jolt.ffi/__ccallable f [:argtype ...] :rettype :collect-safe)  ; may be invoked
;;                                                                   ; on a thread that is
;;                                                                   ; not active at the time
;; Unlike __cfn, the fn is a CHILD expression (analyzed + walked by the passes);
;; the types are literal keywords read at compile time. The Chez back end lowers
;; it to a locked `foreign-callable` and returns its entry-point address (a jolt
;; pointer). :collect-safe is required when the callback can arrive on a thread
;; that is not ACTIVE: one the runtime never started, or one in a :blocking call.
;; A type may be [:by-value [:struct ...]], read as foreign-fn reads it.
(defn- analyze-ffi-callable [ctx items env]
  (when-not (<= 4 (count items) 5)
    (analysis-error :ffi/invalid-signature "jolt.ffi/foreign-callable expects (foreign-callable f [argtypes] rettype [:collect-safe])"))
  {:op :ffi-callable
   :fn (analyze ctx (nth items 1) env)
   :argtypes (mapv #(analyze-ffi-signature-type % "callback argument")
                   (form-vec-items (nth items 2)))
   :rettype (analyze-ffi-signature-type (nth items 3) "callback return")
   :collect-safe (and (= 5 (count items)) (= "collect-safe" (name (nth items 4))))})

;; The `.` special form: `(. target member arg*)` — member access / method call.
;; A symbol member whose name starts with "-" is a field read; otherwise it is a
;; method (call with the trailing args). Both lower to a :host-call carrying the
;; member name verbatim (the leading "-" survives so the runtime dispatcher reads
;; it as a field). The Chez back end dispatches it through record-method-dispatch.
(defn- analyze-dot [ctx items env]
  ;; The missing-member form names the shape it wanted, as the reference does;
  ;; the two-element (. 1 5), which HAS a member that is just not one, is the one
  ;; that says only "Malformed member expression".
  (when (< (count items) 3)
    (analysis-error :analyze/invalid-member-access
                    "Malformed member expression, expecting (. target member ...)"))
  (let [member0 (nth items 2)
        ;; (. target (member arg*)) is sugar for (. target member arg*) —
        ;; flatten the list-member form so the rest of the dispatch is uniform.
        items (if (form-list? member0)
                (let [ml (vec (form-elements member0))]
                  (into [(nth items 0) (nth items 1) (first ml)] (rest ml)))
                items)
        target (nth items 1)
        member (nth items 2)
        ;; (. Class method args*) with a class target is a static call —
        ;; equivalent to (Class/method args*). resolve-global tags a class
        ;; symbol :kind :class; a local of the same name shadows it. A type of this
        ;; ns and an import are vars holding the class, which deftype-ctor-class
        ;; answers. The value classes (Long/Integer/String) self-evaluate through a
        ;; clojure.core var, so they resolve :var, not :class — host-class-name?
        ;; catches those, so (. Long parseLong x) dispatches statically like
        ;; (Long/parseLong x). Any other var of the name is a value, and the form a
        ;; call on it.
        class-target (when (and (form-sym? target)
                                (not (local? env (form-sym-name target))))
                       (let [nm (form-sym-name target)
                             own (when-not (form-sym-ns target) (deftype-ctor-class ctx nm))
                             r (when-not own (resolve-global ctx target))]
                         (cond
                           own own
                           (= :class (:kind r)) (:name r)
                           (host-class-name? ctx nm) nm)))]
    (cond
      ;; (. Class -MEMBER) is an EXPLICIT static field read — the leading dash is
      ;; the field spelling, so drop it and take the value without invoking.
      (and class-target (form-sym? member)
           (> (count (form-sym-name member)) 1)
           (= "-" (subs (form-sym-name member) 0 1)))
        (host-static class-target (subs (form-sym-name member) 1))
      ;; (. Class MEMBER) with no arguments is ambiguous, as it is on the JVM: a
      ;; static field if one exists, else a no-arg static method call. jolt keeps
      ;; one registry for both, so the decision happens at runtime on what is
      ;; registered. With arguments it is unambiguously a call.
      (and class-target (form-sym? member) (empty? (drop 3 items)))
        (stamp-prim-ret ctx (invoke (var-ref "jolt.host" "static-member")
                                    [(const class-target) (const (form-sym-name member))])
                        env)
      (and class-target (form-sym? member))
        (static-invoke ctx (host-static class-target (form-sym-name member))
                       (mapv #(analyze ctx % env) (drop 3 items)) env ".")
      ;; (. obj method args*) is (.method obj args*): one analysis, so a receiver
      ;; whose class is known resolves the same overload either way
      (form-sym? member)
        (analyze-host-call ctx (str "." (form-sym-name member))
                           (into [(nth items 0) target] (drop 3 items)) env nil)
      ;; (. obj :kw) is a keyword lookup — invoke the keyword on the target.
      (form-keyword? member)
        (invoke (analyze ctx member env) [(analyze ctx (nth items 1) env)])
      :else (analysis-error :analyze/invalid-member-access
                            "Malformed member expression"))))

(defn- analyze-field [ctx hname items env]
  (when (< (count items) 2)
    (analysis-error :analyze/invalid-member-access "Malformed (.-field target) form"))
  ;; Only the no-argument form is a field read. Clojure treats (.-name target
  ;; args*) as a call of the member named "-name" -- which is how a protocol
  ;; method whose name genuinely begins with a dash gets invoked, e.g.
  ;; cognitect aws-api's (.-invoke-async client op-map). Dropping those args
  ;; silently read the field instead and then called it one argument short.
  (let [raw (nth items 1)
        target (analyze ctx raw env)
        cls (host-call-target-class ctx raw target env)
        node {:op :host-call
              :method (subs hname 1)        ; ".-field" -> "-field"
              :target target
              :args (mapv #(analyze ctx % env) (drop 2 items))}]
    (if cls (stamp-prim-ret ctx (assoc node :target-class cls) env) node)))

;; instance? is a macro on jolt (so it can quote a bare class name — the class
;; model has no evaluable Class for every name), but the JVM has it as a plain fn,
;; so a value-position reference — (partial instance? SomeClass), (map (partial
;; instance? String) xs) — must yield a callable. clojure.core/instance-check is
;; the 2-arg (class-value obj) runtime fn the macro expands to, and a self-
;; evaluating java.*/clojure.lang.* class name evaluates to a usable class value,
;; so resolve the value-position ref to it. (A bare deftype/shim name passed as a
;; value still can't produce a class value — that residual keeps the macro's
;; known divergence.) Returns the node to emit, or nil to fall through.
(defn- macro-value-fn [ctx form r]
  (when (and (form-macro? ctx form)
             (= "clojure.core" (:ns r)) (= "instance?" (:name r)))
    (var-ref "jolt.host" "instance-of")))

;; A symbol that resolved to a var: the var's node, unless it names a macro or a
;; private var of another namespace.
(defn- var-symbol-node [ctx form r]
  (or (macro-value-fn ctx form r)
      (do (deny-private form r false)
          (deny-macro-value ctx form r)
          ;; a ^:const var's value is written in, as the JVM does (host-contract.ss)
          (if (contains? r :const-val) (const (:const-val r))
            (cond-> (var-ref (:ns r) (:name r))
              (:num-ret r) (assoc :num-ret (:num-ret r)) (:jvm-long-ret r) (assoc :jvm-long-ret true))))))

(defn- analyze-qualified-symbol [ctx form nm ns env]
  (cond
    ;; Qualified instance method (Clojure 1.12) used as a value: a fn of the
    ;; target and the method's arguments.
    (and (> (count nm) 1) (= "." (subs nm 0 1)))
      (analyze ctx (method-value-form ns nm (get (form-sym-meta form) :param-tags)) env)
    ;; `Class/new` used as a value — a fn over the constructor — unless the ns
    ;; half is a namespace that really has a var named `new`.
    (and (= nm "new") (not= :var (:kind (resolve-global ctx form))))
      (analyze ctx (method-value-form ns nm (get (form-sym-meta form) :param-tags)) env)
    ;; `Component/N` — an array class symbol (Clojure 1.12): the Class object,
    ;; as any class symbol evaluates to.
    (and (array-class-dims nm) (not= :var (:kind (resolve-global ctx form))))
      (let [cn (array-class-name ctx ns (array-class-dims nm))]
        (if cn
          (invoke (var-ref "jolt.host" "jolt-class-for") [(const cn)])
          ;; the reference's ClassNotFoundException, which the position box
          ;; (as-analysis-diagnostic) carries as the cause of the positioned
          ;; compile error, as a CompilerException carries it on the JVM
          (throw (ClassNotFoundException. (str "Unable to resolve component classname: " ns)))))
    :else
    (let [r (resolve-global ctx form)]
      (if (= :var (:kind r))
        ;; ns/f under a local f: the back end must not spell it as the
        ;; enclosing defn's own name (calls.clj defn-self-of)
        (cond-> (var-symbol-node ctx form r)
          (local? env (:name r)) (assoc :shadowed true))
        ;; A non-var qualified ref `Class/member` is a host class static
        ;; (Math/sqrt, Long/MAX_VALUE, System/getenv). The Chez back end
        ;; lowers it to a runtime static dispatch.
        ;;
        ;; ...but a namespace-shaped ns that is not loaded AT ALL cannot be a
        ;; class either, and reporting it as one is how `(no.such.ns/foo 1)`
        ;; came back "Unknown class no.such.ns" from inside the call, naming a
        ;; class the program never mentioned. resolve-global cannot draw the
        ;; line itself: it answers :unresolved for `Math/sqrt` and for
        ;; `no.such.ns/foo` alike, because looking the name up and finding
        ;; nothing is all it can say. So check the shape, and report the JVM's
        ;; "No such namespace" (Compiler.resolveIn) at COMPILE time — which is
        ;; where a forgotten `require` or a typo in the ns half belongs.
        ;;
        ;; A LOADED namespace merely missing the var is the JVM's compile-time
        ;; "No such var" when the form runs as soon as it compiles (load,
        ;; require, eval: jolt.host/late-bound-namespace?). Left to the static
        ;; arm, the ns half was looked up again when the call RAN, against
        ;; whatever *ns* was current then, so an alias in a -main read as a
        ;; class: `(s/nope 1)` reported "Unknown class s".
        ;;
        ;; Everywhere else it stays on the host-static arm, and deliberately.
        ;; jolt-core and stdlib reach their host contract
        ;; this way on purpose — several hundred `jolt.host/…` references, and
        ;; jolt.ffi's and jolt.time's — and which vars exist depends on which host
        ;; files the current boot loaded: jolt.main names jolt.host/build-library
        ;; in a world where build.ss may not be loaded and the call cannot run.
        ;; Late binding is the point there, so the compile-time guard for that
        ;; namespace is a STATIC one (jolt-host-manifest.txt, pinned against
        ;; both the def-var! sites and every jolt-core reference by
        ;; manifestcheck), and the miss reports at the call, correctly, through
        ;; static-miss-message's live-namespace arm: "No such var: ns/name",
        ;; not "Unknown class".
        ;;
        ;; jolt#879 was in this second group — jolt.host loaded, `getenv` not
        ;; yet — so it is the seed's own gates that hold it: manifestcheck
        ;; rejects a namespace-shaped host-static in the minted seed, and
        ;; `make seeddefs` asserts every var the seed defines survives the load.
        ;;
        ;; static-class-ns draws both lines.
        (host-static (static-class-ns ctx ns nm) nm)))))

(defn- analyze-global-symbol [ctx form nm env]
  (let [r (resolve-global ctx form)]
    (case (:kind r)
      ;; :num-ret (a ^double/^long declared return) rides on the var node so
      ;; jolt.passes.numeric types a call to it (an accumulator over the result).
      :var (var-symbol-node ctx form r)
      :host (host-ref (:name r))
      ;; a class-name symbol (java.util.Map) self-evaluates to an interned
      ;; Class object via the runtime interner, so (= (class x) java.util.Date),
      ;; identity, and defmethod dispatch keys are all stable.
      ;; one nothing supplies (:absent) is the JVM's ClassNotFoundException, so an
      ;; optional-dependency probe (try (eval 'some.Class) ...) sees it as absent.
      :class (if (:absent r) (throw (ClassNotFoundException. (:name r))) (invoke (var-ref "jolt.host" "jolt-class-for") [(const (:name r))]))
      ;; :unresolved — throw "Unable to resolve symbol", matching JVM
      ;; Clojure, wherever the symbol appears: at the compilation-unit
      ;; top level AND inside a scope (fn / loop / let body). The check
      ;; used to stop at the first enclosing scope, which turned a typo
      ;; in a nested body into a late-bound var whose unbound root then
      ;; blew up at runtime on whichever reference was used first —
      ;; naming a symbol that wasn't even the misspelled one.
      ;; Legitimate forward references are unaffected: declare and
      ;; (def name) intern a resolvable cell, so they resolve as :var,
      ;; as do the clojure.core primitives the host declares up front.
      ;; clojure.core/*allow-unresolved-vars* — the JVM's
      ;; RT.ALLOW_UNRESOLVED_VARS, read here the way Compiler.resolveIn
      ;; reads it — late-binds the name instead, for a program that
      ;; binds it itself. jolt's REPLs do not: nREPL, `jolt repl` and
      ;; -e are strict like the JVM's, and a name that arrives in a
      ;; later eval needs a declare.
      (if (allow-unresolved-vars?)
        (var-ref (compile-ns ctx) nm)
        (resolve-error ctx nm env)))))

(defn- analyze-symbol [ctx form env]
  (let [nm (form-sym-name form) ns (form-sym-ns form)]
    (cond
      (place-of env form) (read-place ctx env (place-of env form))
      (and (nil? ns) (local? env nm))
        (let [h (get (:hints env) nm)
              n (if h (assoc (local nm) :hint h) (local nm))
              ;; :unread, for the back end's release of ^:once captures
              n (if (and (= :statement (:cx env)) (not (:case-value? env)))
                  (assoc n :unread true)
                  n)]
          (if-let [k (get (:dcasts env) nm)] (assoc n :dcast k) n))
      ns (analyze-qualified-symbol ctx form nm ns env)
      :else (analyze-global-symbol ctx form nm env))))

;; The special form a call head names, or nil. A special-form head may arrive
;; clojure.core-qualified: syntax-quote namespace-qualifies a macro like `letfn`
;; to `clojure.core/letfn` (matching Clojure, where it is a macro), so a
;; macro-emitted (clojure.core/letfn …) must still dispatch to the special form.
;; A `qualified-only` head is the reverse: bare, it is just a name.
(defn- special-form-name [head hname]
  (or (when-not (contains? qualified-only hname)
        ;; load-time-value is jolt's, so it dispatches only as jolt.host/…: a
        ;; program's own load-time-value stays a plain name
        (when-not (= "load-time-value" hname) hname))
      (when (and (form-sym? head)
                 (= "jolt.host" (form-sym-ns head))
                 (= "load-time-value" (form-sym-name head)))
        "load-time-value")
      ;; clojure.core/load-time-value names no var, as on the JVM: it is not
      ;; the special form
      (when (and (form-sym? head)
                 (= "clojure.core" (form-sym-ns head))
                 (not= "load-time-value" (form-sym-name head))
                 (contains? handled (form-sym-name head)))
        (form-sym-name head))))

;; Does this head actually resolve to the clojure.core var it is named
;; after? `shadowed` sees only LOCALS, so it cannot answer that: a
;; namespace-level (defn byte …) or (defn + …) owns the name in call
;; position, with or without :refer-clojure :exclude, and rewriting
;; such a call to a cast or an unchecked op calls the wrong function.
;;
;; This is the test backend_scheme/native-op already makes on the
;; resolved :var node before lowering first/aset/+ to a primitive, so
;; the two lowering layers now agree about who owns a name — and a
;; user-defined `first` and a user-defined `double` behave alike. A
;; head written clojure.core/-qualified (syntax-quote emits those)
;; names its ns outright and needs no lookup.
;;
;; Called only once unchecked-arith / num-cast have matched a name AND
;; an arity, so an ordinary call — every other list head in the
;; program — never pays for the resolution.
(defn- core-head? [ctx head]
  (or (and (form-sym? head) (= "clojure.core" (form-sym-ns head)))
      (let [r (resolve-global ctx head)]
        (and (= :var (:kind r)) (= "clojure.core" (:ns r))))))

;; The name a core op is called by, for the unchecked-math and cast rewrites:
;; the op may arrive bare (+) or clojure.core-qualified (clojure.core/*), the
;; latter from a macro's syntax-quote — both must rewrite. A shadowed bare head
;; is the local's, not core's.
(defn- core-op-name [head hname shadowed]
  (cond (and hname (not shadowed)) hname
        (and (form-sym? head) (= "clojure.core" (form-sym-ns head)))
        (form-sym-name head)))

;; What `rewrite` (unchecked-arith or num-cast) answers for the call, or nil when
;; it names no such op at this arity or the head is not core's.
(defn- core-rewrite [ctx head opn rewrite n]
  (let [r (when opn (rewrite opn n))] (when (and r (core-head? ctx head)) r)))

;; Core fns whose body at one arity is a native op, written out at the call so
;; it takes that op's inline lowering and typed fast paths instead of a var call
;; (jolt#2180). Each form is the fn's own body at that arity, qualified so a
;; local named = or not at the call site can't capture it. A rewrite must keep
;; the JVM type hints.clj infers for the call: (not ...) is a var invoke, an
;; Object, as (not= a b) is. true?/false?/boolean are NOT here for that reason:
;; their bodies (identical?, an if) type as a primitive boolean, the calls don't.
(defn- core-inline [opn n]
  (and (= 3 n) (#{"not=" "distinct?"} opn)))

;; Stamp a def's source offset so the back end can register it for native stack
;; traces. A def nested in a macro expansion (deftest's do) inherits the nearest
;; positioned source form, just as a generated invocation does.
(defn- stamp-def [ctx env form node]
  (let [p (or (form-position form) (current-form-position))]
    (if (and p (#{:def :defmacro} (:op node)))
      ;; the metadata is re-analyzed in the env the def's own parts are: a
      ;; top-level def is evaluated directly, its metadata in :eval (child-env)
      (stamp-def-pos ctx (-> (if (:top? env)
                               (assoc (dissoc env :top?) :cx :eval)
                               (assoc env :cx (if (= :eval (:cx env)) :eval :expression)))
                             (dissoc :def-name))
                     node p)
      node)))

;; defn/defn- expand to (def name (fn …)); carry the ORIGINAL form's
;; source offset onto the resulting def, since the macro builds a fresh
;; (def …) with no metadata. So the back end can register fn defs.
;; The box covers ANALYSIS of the expansion, not the macro function's
;; own run: an error the macro itself raises (destructure rejecting a
;; binding vector, defn rejecting a clause) is about code the user
;; WROTE, and naming the macro there would tell them their own `let`
;; is the problem.
;; The RUN of the expander is marked separately (macro-run box): a
;; throw out of it is filed under the reference's macro phases and
;; names the macro, which is a different thing from the note above.
(defn- analyze-macro-call [ctx head form env]
  (let* [_ (deny-private head (resolve-global ctx head) true)
         mbox *macro-run-box*
         mprev (when mbox @mbox)
         _ (when mbox (reset! mbox [(macro-symbol ctx head) head form]))
         expanded (expand-1-in ctx form (amp-env-map env)
                               (if (:top? env) :top (:objx env)))
         _ (when mbox (reset! mbox mprev))
         ebox *expansion-box*
         prev (when ebox @ebox)
         ;; fn, let, loop and letfn expand to their own special form
         ;; (fn → fn*) around the code the user wrote, and Clojure
         ;; documents them AS special forms. A diagnostic on that fn*
         ;; is about the user's form, so no expansion is recorded and
         ;; the report says nothing about "expanding the `fn` macro".
         ;; An enclosing user macro's record stays in force. Keyed on
         ;; the resolved core macro, not on the foo → foo* shape: a
         ;; user macro expanding to its own foo* keeps its note.
         own-sf? (contains? '#{clojure.core/fn clojure.core/let
                               clojure.core/loop clojure.core/letfn}
                            (macro-symbol ctx head))
         _ (when (and ebox (not own-sf?)) (reset! ebox [(form-sym-name head) form]))
         node (analyze ctx expanded env)
         _ (when ebox (reset! ebox prev))]
    (stamp-def ctx env form node)))

;; The jolt.ffi special form a head names: always emitted fully-qualified by
;; the jolt.ffi macros, so aliases resolve.
(defn- ffi-form-name [head]
  (when (and (form-sym? head) (= "jolt.ffi" (form-sym-ns head))
             (contains? #{"__cfn" "__cfn-pointer" "__layout" "__ccallable"} (form-sym-name head)))
    (form-sym-name head)))

(defn- analyze-ffi-form [ctx fname items env]
  (case fname
    ;; jolt.ffi/__cfn — the foreign-function special form (the jolt.ffi/foreign-fn
    ;; macro).
    "__cfn" (analyze-ffi-fn ctx items env)
    ;; jolt.ffi/__cfn-pointer — the same signature called through a C function
    ;; pointer passed as the binding's first argument (jolt.ffi/pointer-fn).
    "__cfn-pointer" (analyze-ffi-pointer-fn ctx items env)
    ;; jolt.ffi/layout expands to this literal-only leaf. The back end
    ;; asks Chez for the actual ABI size, alignment and offsets.
    "__layout" (analyze-ffi-layout items)
    ;; jolt.ffi/__ccallable — the foreign-callback special form (the fn is a
    ;; child expression, analyzed here).
    "__ccallable" (analyze-ffi-callable ctx items env)))

;; Interop through an unqualified, unshadowed head, or nil when the head is no
;; interop form.
(defn- analyze-bare-interop [ctx hname form items env]
  (cond
    (method-head? hname)
      (stamp-pos (analyze-host-call ctx hname items env nil) form)
    ;; (Class. args*) — trailing-dot constructor sugar.
    (ctor-head? hname)
      (analyze-ctor ctx (subs hname 0 (dec (count hname))) form (rest items) env)
    ;; (new Class args*) — explicit constructor.
    (and (= hname "new") (>= (count items) 2) (form-sym? (nth items 1)))
      (analyze-ctor ctx (form-sym-name (nth items 1)) form (drop 2 items) env)
    ;; (. target member arg*) — the `.` special form.
    (= hname ".")
      (stamp-pos (analyze-dot ctx items env) form)
    ;; (.-field target) — field-access head.
    (field-head? hname)
      (stamp-pos (analyze-field ctx hname items env) form)
    (form-special? hname)
      (analysis-error :analyze/unsupported-special-form
                       (str "Unsupported special form: " hname))
    :else nil))

;; Interop through a namespace-qualified head, or nil when the head is no
;; interop form (a call through a var).
(defn- analyze-qualified-interop [ctx head form items env]
  (let [n (form-sym-name head)
        cns (form-sym-ns head)]
    (cond
      ;; (ns/Name. args*) — a QUALIFIED trailing-dot constructor (a cross-ns or
      ;; aliased deftype, e.g. sci.impl.types/Reified.). hname is nil for a
      ;; namespaced head, so the bare ctor-head? arm never sees it;
      ;; reconstruct the "ns/Name" class and let analyze-ctor resolve it.
      (and (> (count n) 1) (= "." (subs n (dec (count n)))))
        (analyze-ctor ctx (str cns "/" (subs n 0 (dec (count n)))) form (rest items) env)
      ;; (Class/new arg*) — the qualified constructor (Clojure 1.12), the same
      ;; call as (Class. arg*). A namespace with a var named `new` keeps its call.
      (and (= "new" n) (not= :var (:kind (resolve-global ctx head))))
        ;; an alias or loaded namespace is not a class: (s/new 1) is the JVM's
        ;; compile-time "No such var: s/new", not "No matching ctor found for
        ;; class s" when it runs. A deftype reached through its namespace or an
        ;; alias (other.ns/Point. spelled other.ns.Point/new) is a class.
        (do (when-not (deftype-ctor-class ctx cns)
              (static-class-ns ctx cns "new"))
            (analyze-ctor ctx cns form (rest items) env))
      ;; (Class/.method target arg*) — qualified instance method call (Clojure 1.12).
      ;; The class part resolves the call; dispatch is on the target's runtime type.
      (and (> (count n) 1) (= "." (subs n 0 1)))
        (stamp-pos (analyze-host-call ctx n items env head) form)
      ;; (Class/MEMBER) with no arguments carries the same ambiguity that
      ;; (. Class MEMBER) does, and Clojure reads it as a static field when one
      ;; exists: (Math/PI), (Integer/MAX_VALUE) and (Locale/US) all evaluate to
      ;; the field. Resolve it at runtime through the same seam the dot form
      ;; uses, instead of invoking whatever the member holds, which failed
      ;; outright when that was a value rather than a no-arg method. A var head
      ;; is excluded so a zero-arg (some.ns/f) call is untouched.
      (and (empty? (rest items))
           (not= :var (:kind (resolve-global ctx head))))
        ;; ...and a head whose ns half is an alias or a loaded namespace is a
        ;; var reference, so (s/nope) is "No such var: s/nope" at compile time
        ;; as (s/nope 1) is, not "Unknown class s" when it runs.
        (stamp-prim-ret ctx (invoke (var-ref "jolt.host" "static-member")
                                    [(const (static-class-ns ctx cns n))
                                     (const n)])
                        env)
      :else nil)))

;; A clojure.core numeric cast (bare or clojure.core/-qualified, the latter from
;; syntax-quote) becomes a checked :coerce node.
(defn- analyze-cast [ctx cast form items env]
  (let [node (coerce-node (:kind cast) (analyze ctx (second items) env)
                          (:cast-fn cast))
        p (form-position form)]
    (if p (assoc node :pos p) node)))

;; :inline metadata on a var (alter-meta!/definline/defn attr-map): a direct
;; call through the var is replaced by the form its inline fn returns for the
;; argument forms, as the JVM compiler's Compiler.isInline does. Applies in
;; every compilation mode (it is language semantics, not an optimization pass).
;; :inline-arities, when present, is an IFn over the argument count (a set or
;; predicate fn) gating which arities inline.
(defn- analyze-invoke [ctx head form items env shadowed]
  ;; a call through a var the compile-time hook rewrites (jolt.host/
  ;; *invoke-rewrite*, bound by jolt.loader around a context's
  ;; source): the head is a symbol, not a local, and resolves to a
  ;; var, and the replacement analyzes as if written here. Last, so
  ;; a macro-emitted (clojure.core/require …) is seen and a special
  ;; form never is.
  (if-let [rw (and (form-sym? head) (not shadowed)
                   (invoke-rewrite ctx head form))]
    (analyze ctx rw env)
    (if-let [[iform] (inline-expansion ctx head items shadowed)] (analyze ctx iform env)
    ;; (eval 'FORM) at load time compiles in place (jolt.analyzer.load-eval)
    (if-let [node (when (and (form-sym? head) (not shadowed) (= "eval" (form-sym-name head)) (core-head? ctx head))
                    (le/analyze-in-place #(analyze ctx %1 %2) items env (empty-env)))]
      node
    ;; Stamp the list form's source offset onto the :invoke so the success
    ;; checker and stack reader can report file:line:col. A macro-generated
    ;; call inherits the nearest positioned source form, as the JVM's LINE
    ;; binding does during expansion.
    ;; qualified heads only: an unqualified one resolves again in
    ;; analyze-symbol, which applies the same check.
    (let [_ (when (and (form-sym? head) (form-sym-ns head))
              (deny-private head (resolve-global ctx head) true))
          f (analyze ctx head env)
          args (mapv #(analyze ctx % env) (rest items))
          [pairs nodes] (when (:places env) (lift-captured (into [f] args)))
          n (if (seq pairs)
              (static-invoke ctx (first nodes) (subvec nodes 1) env head)
              (static-invoke ctx f args env head))
          p (or (form-position form) (current-form-position))]
      (captured-node pairs (if p (assoc n :pos p) n)))))))

;; Interop by the head's shape, or nil when it is an ordinary call. Only for a
;; head no local shadows.
(defn- analyze-interop [ctx head hname form items env]
  (cond
    hname (analyze-bare-interop ctx hname form items env)
    (and (form-sym? head) (form-sym-ns head))
      (analyze-qualified-interop ctx head form items env)
    :else nil))

;; A top-level def's value is EVALUATED, not compiled (Compiler.eval, C.EVAL):
;; each call in it that throws wraps the throw in a CompilerException at its own
;; line:col, so the innermost one names the failing call, and a let, loop,
;; letfn, try or throw there compiles as a fn of its own, so a throw inside one
;; names that form. A list form analyzed in :eval is one of those; stamp where
;; it was written. The back end turns the stamp into the position a load's
;; CompilerException reports, and only for a form a load runs
;; (backend_scheme.clj *eval-sites?*, compile-eval.ss jolt-load-run-form);
;; everywhere else it is never read (#1937).
(defn- stamp-eval-site [node form env sf]
  (let [p (when (and (= :eval (:here env)) (or (nil? sf) (#{"def" "let*" "loop*" "letfn*" "try" "throw"} sf)))
            (or (form-position form) (current-form-position)))]
    (cond-> node (and (:line p) (:column p)) (assoc :eval-site (select-keys p [:line :column])))))

(defn- analyze-list* [ctx form env]
  (let [env (le/aot-eval-env env form) items (vec (form-elements form))]
    (if (zero? (count items))
      (quote-node form)
      (let [head (first items)
            hname (when (and (form-sym? head) (nil? (form-sym-ns head))) (form-sym-name head))
            sf-name (special-form-name head hname)
            shadowed (and hname (local? env hname))
            opn (core-op-name head hname shadowed)
            ;; under *unchecked-math*, a core +/-/*/inc/dec becomes its wrapping
            ;; unchecked-* (computed once; nil when off or not such an op).
            unm (when (unchecked-math?)
                  (core-rewrite ctx head opn unchecked-arith (count items)))
            ;; a clojure.core numeric cast becomes a checked :coerce node.
            cast (core-rewrite ctx head opn num-cast (count items))
            ;; a two-argument core not= or distinct? is (not (= a b))
            inl (core-rewrite ctx head opn core-inline (count items))]
        ;; The reference reads the ^tag on a call, and on a fn* (Compiler.tagOf); it
        ;; drops the one on a macro call or on another special form.
        (cond
          inl (jtag-node ctx (analyze ctx (list (symbol "clojure.core" "not") (cons (symbol "clojure.core" "=") (rest items))) env)
                         (form-coll-meta form))
          ;; *unchecked-math* rewrite, before macro/special dispatch (these are
          ;; ordinary core fns). The unchecked-* form re-analyzes normally.
          unm (jtag-node ctx (analyze ctx (unchecked-form unm (rest items)) env) (form-coll-meta form))
          ;; Canonical order (Clojure/CLJS analyze-seq): macroexpand FIRST, then
          ;; dispatch special forms / interop / invoke. A local shadows the macro.
          ;; A true special form is NOT shadowable by a same-named macro, matching
          ;; the reference macroexpand1's isSpecial check — so a ns that redefs a
          ;; macro `def`/`and`/`or` (clojure.spec.alpha) keeps the special form `def`.
          (and (form-sym? head) (not shadowed)
               (not (contains? handled sf-name)) (form-macro? ctx head))
            (analyze-macro-call ctx head form env)
          (ffi-form-name head)
            (analyze-ffi-form ctx (ffi-form-name head) items (child-env ctx form env nil))
          (native-form? head)
            (analyze-native-region analyze ctx items (child-env ctx form env nil))
          ;; special-form heads are NOT shadowable (unlike macros): a local named
          ;; `if` does not change the meaning of (if …) in operator position, per
          ;; spec §3 and the reference. No (not shadowed) guard here.
          (and sf-name (contains? handled sf-name))
            (let [cenv (child-env ctx form env sf-name)
                  node (stamp-def ctx env form (stamp-eval-site (analyze-special ctx sf-name form items cenv) form cenv sf-name))]
              (if (= sf-name "fn*") (jtag-node ctx node (form-coll-meta form)) node))
          :else
            (let [env (child-env ctx form env nil)
                  node (or (when-not shadowed (analyze-interop ctx head hname form items env))
                           (if cast
                             (analyze-cast ctx cast form items env)
                             (analyze-invoke ctx head form items env shadowed)))]
              (jtag-node ctx (stamp-eval-site node form env nil) (form-coll-meta form))))))))

;; Record `form` as the innermost positioned form while its children are analyzed,
;; then put back whatever was there, so a completed sibling subtree cannot leave a
;; deeper position behind for a later sibling's diagnostic. Restoring only on the
;; normal return is deliberate: an escaping throw is on its way to the reporter,
;; which wants the position of the form that failed.
(defn- analyze-list [ctx form env]
  (let [box *positioned-form-box*]
    (if (and box (some? (form-line form)))
      (let [prev @box]
        (reset! box form)
        (let [node (analyze-list* ctx form env)]
          (reset! box prev)
          node))
      (analyze-list* ctx form env))))

;; A vector/map/set literal carrying reader metadata (^:foo {…}, ^{:tag :int} [1])
;; keeps it as a runtime value. Arglist vectors never reach here — analyze-arity
;; reads their items directly — so a ^Type [args] hint is not wrapped.
(defn- with-coll-meta [ctx form env node]
  (with-node-meta ctx (form-coll-meta form) env node))

;; A live value a macro put in its expansion, rendered as code that rebuilds it.
;; embed-plan (state-image.ss) answers with the image writer's verdict:
;;
;;   :var   — the value is some var's root, so read that var. A named fn, a
;;            multimethod, a reify: the restoring code already has it. Note this
;;            tracks the var rather than freezing the object, which is the same
;;            choice the image's fn-ref arm makes and the only one that can be
;;            written as code at all.
;;   :fnsrc — a registered anonymous literal. Its source form and the names it
;;            closed over were recorded at load (fn-form-registry.ss), and the
;;            captured values come back live, so it rebuilds as
;;            ((fn* [free…] <source>) <captured…>) — the wrapper parameters
;;            shadow the outer names the body reads, which is what reconstructs
;;            the lexical environment it was compiled in. Analyzed in the ns it
;;            was compiled in, because that is where its free symbols resolve.
;;            Each captured value is analyzed normally and so lands back here if
;;            it is opaque too.
;;
;; nil means there is nothing to rebuild it from — a closure the runtime built
;; rather than one analyzed from a literal, or a host object with no reader
;; syntax. That is the same line the image draws, and it is a real boundary
;; rather than a missing case, so it reports instead of guessing.
(defn- embedded-plan-node [ctx plan env]
  (if (= (:kind plan) :var)
    (var-ref (:ns plan) (:name plan))
    (invoke (analyze (ctx-for-ns (:ns plan))
                     (list 'fn* (apply vector (map symbol (:frees plan))) (:form plan))
                     (empty-env))
            ;; Each captured value is a VALUE, so it is analyzed QUOTED: a captured
            ;; symbol or list analyzed bare would resolve or invoke instead of
            ;; being the datum it is (a closure over 'foo read back as the var foo;
            ;; one over (1 2) as a call). The quote arm hands a live fn straight
            ;; back here, so a captured closure still rebuilds the same way.
            (mapv #(analyze ctx (list 'quote %) env) (:vals plan)))))

(defn- embedded-value [ctx form env]
  (let [plan (embed-plan form)]
    (if (and plan (not= (:kind plan) :folded))
      (embedded-plan-node ctx plan env)
      (analysis-error
        :analyze/unsupported-form
        (str "Cannot compile this value into code: " (pr-str form) ". "
             "A macro put a live value in the form it returned, and this one "
             "cannot be rebuilt as code. "
             (if plan
               (str "Its source closes over `" (:name plan) "`, whose value the "
                    "compiler folded into the code, so there is no capture left "
                    "to read it back from. Take the constant out of the closure "
                    "— refer to it through a var, or make it a parameter.")
               (str "It is a fn the runtime built rather than one written as a "
                    "literal in a namespace, or a host object with no reader "
                    "syntax. Return a form that BUILDS the value instead of the "
                    "value itself, or store it in a var and splice the var.")))))))

;; Any form that is not a literal, symbol or collection: a reader literal the
;; compiler builds a leaf for, or a live value a macro put in its expansion.
(defn- analyze-leaf [ctx form env]
  (cond
    ;; a value a data reader made, which the quoted-data emitter makes again by
    ;; calling the reader
    (jolt.host/reader-value-call form) (quote-node form)
    ;; regex literal #"…" -> a :regex IR node (leaf). The Chez back end emits a
    ;; jolt-regex value over the vendored irregex.
    (form-regex? form) {:op :regex :source (form-regex-source form)}
    ;; #inst / #uuid literals -> :inst / :uuid IR leaves. The Chez back
    ;; end emits a runtime inst/uuid value (host/chez/java/inst-time.ss).
    (form-inst? form) {:op :inst :source (form-inst-source form)}
    (form-uuid? form) {:op :uuid :source (form-uuid-source form)}
    ;; bigdecimal literal (1.5M) -> a :bigdec leaf; the back end emits a runtime
    ;; jbigdec built from the numeric text.
    (form-bigdec? form) {:op :bigdec :source (form-bigdec-source form)}
    ;; a live bigdec/inst/uuid VALUE embedded in a form handed to eval (read via
    ;; read-string, or an evaluated literal spliced by a macro) -> the same leaf as
    ;; the tagged literal, rebuilt from the value's canonical string. Without this
    ;; an embedded 1M / #inst / #uuid value died as "unsupported form".
    (form-bigdec-value? form) {:op :bigdec :source (form-bigdec-value-source form)}
    ;; a Float has no literal, so a live one embeds as the cast that makes it
    (form-float-value? form)
    (analyze ctx (list (symbol "clojure.core" "float") (form-float-value-double form)) env)
    (form-inst-value? form) {:op :inst :source (form-inst-value-source form)}
    (form-uuid-value? form) {:op :uuid :source (form-uuid-value-source form)}
    ;; a live namespace value spliced into a form (~*ns* in a macro) -> a
    ;; :the-ns leaf the back end reconstructs by name at the call site.
    (form-ns-value? form) {:op :the-ns :name (form-ns-value-name form)}
    ;; a live Var value spliced into a form (a macro that resolves a var and
    ;; splices it, e.g. core.contracts' defcurry-from) -> a :the-var reference,
    ;; same as (var ns/name); the back end emits (jolt-var ns name).
    (form-var-value? form) (the-var (form-var-value-ns form) (form-var-value-name form))
    ;; a live Class value spliced the same way — resolve returns the class for
    ;; a class mapping, so `~(resolve sym) lands one in the expansion. It
    ;; compiles to the interner call the class symbol itself compiles to.
    (form-class-value? form) (invoke (var-ref "jolt.host" "jolt-class-for")
                                     [(const (form-class-value-name form))])
    ;; Any other #tag form is one no reader function was found for — the four
    ;; above are the whole set the compiler builds a leaf for, and a registered
    ;; data reader is applied before the form reaches here (loader.ss
    ;; ldr-apply-readers). Name the tag, the way the JVM's reader does; the
    ;; generic "unsupported form" pointed at nothing to fix.
    (form-tagged? form) (analysis-error :read/invalid-data-reader
                                        (str "No reader function for tag "
                                             (form-tag-name form)))
    ;; a record value: a #ns.Rec{...} literal the reader built (its type was
    ;; loaded, as the JVM's reader requires) or one a macro returned. The JVM
    ;; compiles it as a constant, and so does this -- the quoted-data emitter
    ;; rebuilds it through its type's map->Rec, once per site.
    (jolt.host/record-value-tag form) (quote-node form)
    ;; ...and a deftype instance likewise, rebuilt through its ->T
    (jolt.host/deftype-value-tag form) (quote-node form)
    ;; ...and a java.util collection, through its class's constructor
    (jolt.host/java-coll-value-class form) (quote-node form)
    ;; ...and anything else is a live VALUE a macro put in the form it returned,
    ;; not a syntax error: every shape the reader can produce is handled above,
    ;; so what is left came from evaluation. Clojure's compiler falls through to
    ;; ConstantExpr here and the value simply IS the constant — verified on the
    ;; 1.12.5 oracle, AOT included. jolt compiles to Scheme TEXT, so it cannot
    ;; spell the value and has to rebuild it instead. sci's copy-var reaches
    ;; this with a macro var's root (jolt-l7tq).
    ;;
    ;; How to rebuild it is exactly the question the image writer answers, so
    ;; this reads that same verdict (state-image.ss image-proc-verdict) through
    ;; embed-plan rather than a second copy of the rules: the image scan side,
    ;; the image dump side and the compiler now agree by construction about
    ;; which fns can be rebuilt from source. Both shapes it can return emit as
    ;; ordinary self-contained code, so an embedded value travels into an AOT
    ;; fasl and a built binary and does not need a process-local side table.
    :else (embedded-value ctx form env)))

;; The name of the var a top-level fn form is for, on the head symbol of the fn a
;; build makes of a defmacro (compile-eval.ss ce-defmacro->fn); nil on any other.
(defn- baked-def-name [form]
  (when (form-list? form)
    (let [h (first (form-elements form))]
      (when (form-sym? h) (:jolt/def-name (form-sym-meta h))))))

(defn- coll-form? [form] (or (form-vec? form) (form-map? form) (form-set? form)))

;; A vector, map or set literal: the constant an on-demand fn already made of it
;; (host-contract.ss hc-replay-consts), else its elements.
(defn- analyze-coll [ctx form env]
  (if-let [made (form-replayed-const form)]
    (analyze ctx made env)
    (with-coll-meta ctx form env
      (cond
        (form-vec? form) (vector-node (mapv #(analyze ctx % env) (form-vec-items form)))
        (form-map? form) (map-node (mapv (fn [p] [(analyze ctx (first p) env)
                                                  (analyze ctx (second p) env)])
                                         (form-map-pairs form)))
        :else (set-node (mapv #(analyze ctx % env) (form-set-items form)))))))

(defn analyze
  ([ctx form]
   ;; One position box per compilation, over the catch too — as-analysis-diagnostic
   ;; reads it. `or` rather than a fresh box every time: an analyze that re-enters
   ;; this arity (a macro analyzing a form it built) keeps the chain it is nested
   ;; inside, which is what the single shared atom used to give it on one thread.
   ;; The macro-run box is FRESH per entry, not shared like the other two: a
   ;; macro that re-enters the analyzer (eval on a form it built) is compiling
   ;; on its own account, and a diagnostic raised in there is that code's
   ;; :compile-syntax-check, not the outer macro's run.
   (binding [*positioned-form-box* (or *positioned-form-box* (atom nil))
             *expansion-box* (or *expansion-box* (atom nil))
             *macro-run-box* (atom nil) *jmemo* (or *jmemo* (jmemo))]
     (try
       ;; ` is a reader macro in Clojure, so a form is already past its backticks
       ;; by the time anything looks at it. jolt reads one to a marker and lowers
       ;; it here — up front, over the whole form, so a macro reading its own
       ;; argument forms and a quoted form see the expansion and not the marker.
       ;; Costs nothing on a form that has no backtick in it: the walk returns it
       ;; unchanged and unallocated (jolt-024c).
       ;;
       ;; Stamp the compile namespace on the TOP-LEVEL node so the back end can
       ;; gate anon-fn naming/registration on it even for a non-def form (a def
       ;; carries its own :ns). Invisible to emission unless read.
       (let [dn (baked-def-name form)]
         (assoc (analyze ctx (form-syntax-quote-expand ctx form)
                         (cond-> (assoc (empty-env) :top? true :cx :return) dn (assoc :def-name dn)))
                :fnsrc-ns (compile-ns ctx)))
       (catch Throwable e (throw (as-analysis-diagnostic e))))))
  ([ctx form env]
   (cond
     (form-literal? form) (const form)
     (form-sym? form) (jtag-node ctx (analyze-symbol ctx form env) (form-sym-meta form))
     (and (coll-form? form)
          (or (:top? env) (:def-name env) (not (contains? #{:expression :eval} (:cx env)))))
     ;; a collection's elements are expressions (:eval under :eval); at top
     ;; level it is compiled as a fn, like any non-def form (child-env)
     (analyze ctx form (assoc (dissoc (if (:top? env) (top-eval-env ctx form env) env) :def-name)
                              :cx (if (and (not (:top? env)) (= :eval (:cx env))) :eval :expression)))
     (coll-form? form) (analyze-coll ctx form env)
     (form-list? form) (analyze-list ctx form env)
     :else (analyze-leaf ctx form env))))
