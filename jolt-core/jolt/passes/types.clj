(ns jolt.passes.types
  "Collection-type inference and success-type checking (RFC 0006).
  A forward, soft-typing pass (simplified HM: monovariant, never-fails, lattice
  top = :any) that types expressions and reuses the same walk as a loose success
  checker. Also the inter-procedural driver API the back end calls to
  propagate param types across a unit / the whole program. Weakly coupled to the
  IR-rewriting passes — shares the const-shape predicates (jolt.passes.fold)."
  (:require [jolt.ir :refer [reduce-ir-children map-ir-children coerce-node thread-bindings
                              assoc-ir ann-ir keep-mapped keep-bindings keep-pair]]
            [jolt.host :refer [protocol-method-var?]]
            [jolt.analyzer.diagnostics :refer [diagnostic-data]]
            [jolt.op-registry :as op-registry]
            [jolt.passes.fold :refer [scalar-const? kw-callee? get-callee?]]
            [jolt.passes.types.check :refer
             [type-name check-invoke check-callee register-user-fn!]]
            [jolt.passes.types.lattice :refer
             [velem vec-type? mk-vec mk-set mk-struct
              join-t join type-depth cap struct-safe? field-type
              mark-struct truthy-type? num-ret-fns vector-ret-fns
              str-ret-fns string-ns-ret-fns nilable? strip-nilable
              interop-ret-type decl decl-of erase-decl]]
            [jolt.passes.types.records :refer
             [*field-type-box* record-type-from-entry record-t? map->-self-for-record?
              join-ctor-args derive-field-types shallow-field-type shallow-field-type-rich]]
            [jolt.passes.types.narrow :refer
             [fold-preds defrec-tag-fn pure-node? if-narrow]]))

;; --- engine state ------------------------------------------------------------
;; The walk threads an immutable `env` (mk-env) instead of reading scattered
;; module atoms: it carries the read-only config (rtenv/vtypes/record-shapes/
;; protocol-methods) plus the per-run flags (checking?/strict?) and
;; per-run accumulator/guard CELLS (diags/calls/checking-set/diag-memo). A fresh
;; env per run makes the pass re-entrant — a nested probe (isolated-diag-count)
;; runs under a sub-env with its own diags cell, no save/restore.
;;
;; Only state whose lifecycle spans separate API calls stays module-level: the
;; config the orchestrator installs (set-*! before a sweep), the escapes and
;; user-sig registries (collected/registered across the forms of a sweep), and a
;; bridge holding the last checking run's diagnostics for take-diags!.
;; A compilation-unit context: every piece of pass/inference state that used to be
;; a module-level atom now lives here, as a map of atoms created fresh per unit by
;; new-unit and threaded explicitly (the back-end drivers create one and pass it to
;; run-passes / wp-infer! / the setters). Nothing is process-global, so the compiler
;; is reentrant — two units never see each other's state, and nothing leaks between
;; compilations. The recursive `infer` walk reaches the sweep-level cells through
;; env's :unit (mk-env stashes it); driver fns take `unit` directly.
;;
;;   :config           {:rtenv :vtypes :record-shapes :protocol-methods}
;;                     rtenv "ns/name"->return type; vtypes "ns/name"->var VALUE type
;;                     (fn=:truthy, def=init type); record-shapes "ns/->Name"->{:fields
;;                     :tags :type}; protocol-methods "ns/method"->[proto method].
;;   :escapes          var-keys used as a VALUE (not a call head), accumulated across a
;;                     sweep, reset by reset-escapes!, read by collected-escapes.
;;   :user-sigs        opt-in user-fn error domains: "ns/name"->{:params :body}, each
;;                     non-redefinable single-fixed-arity user fn the checker registers;
;;                     a strict-mode call site re-checks the body with a param bound to
;;                     its concrete arg type. Accumulates ACROSS forms — a def must
;;                     precede its call (the closed-world ordering RFC 0005 assumes).
;;   :last-diags       diagnostics from the last checking run, for take-diags! to drain.
;;   :check-mode       {:on :strict} — whether run-inference also checks, and strictly.
;;   :pm-rets          "Proto/method"->join of its impls' return types, so a protocol-
;;                     method call types as that record when every impl returns the same
;;                     one (monomorphic). A disagreeing impl widens it to :any.
;;   :collecting-fields? gate: only the wp fixpoint's final pass collects ctor sites.
;;   :wp-field-joins   ctor-key->[field-type-or-nil ..] positional arg joins per wp pass.
;;   :wp-field-demote  ctor-keys whose join can't be closed (escape/map->/opaque assoc).
;;   :wp-seeds         per-def structural param seeds param-seeds-for reads.
;;   :wp-num-seeds     per-def :double param seeds param-num-seeds-for reads.
;;   :type-signatures  external EDN sidecar map keyed by ns/var + fixed arity
;;                     (see parse-type-signatures / set-type-signatures!).
(declare env-type-signatures)
(defn new-unit
  "A fresh compilation-unit context (see the block comment above). The back end
  creates one per compilation and threads it through the pass API."
  []
  {:config (atom {:rtenv {} :vtypes {} :record-shapes {} :protocol-methods {}})
   :type-signatures (atom (env-type-signatures))
   :escapes (atom #{})
   :user-sigs (atom {})
   :last-diags (atom [])
   :check-mode (atom {:on false :strict false})
   :pm-rets (atom {})
   :collecting-fields? (atom false)
   :wp-field-joins (atom {})
   :wp-field-demote (atom #{})
   :wp-demote-info (atom {})
   :wp-seeds (atom {})
   :wp-num-seeds (atom {})
   ;; last whole-program round for wp-explain (no live IR nodes retained)
   :wp-last (atom nil)
   ;; the contagion channel — inferred field types + the devirt-clone bookkeeping
   ;; the back-end emit path reads (via the back-end emit-unit pointer, since emit
   ;; threads no unit): the lean field-types the walk reads for an untagged record
   ;; field, the rich variant (keeps :num) a contagion clone reads, and the set of
   ;; "tag|proto|method" clone sites whose clone returns :double.
   :field-types (atom {})
   :rich-field-types (atom {})
   :clone-double-ret (atom #{})
   ;; backend contagion pre-pass state: the accumulator of contagion-eligible impl
   ;; keys, and the resolved clone-site set the :devirt-type emit clause consults
   ;; (via the back-end emit-unit pointer). nil outside a whole-program build.
   :clone-impl-keys (atom nil)
   :clone-sites (atom nil)
   ;; back-end emit-session config (read through the emit-unit pointer, since emit
   ;; threads no unit): the mode flags a driver sets before emitting, the direct-link
   ;; name registries a build accumulates, and the per-form record-ctor shapes the
   ;; direct-ctor-call emit consults. Per-invocation config, but held here so the
   ;; whole compilation context is one value and nothing is process-global.
   :prelude-mode? (atom false)
   :direct-link? (atom false)
   :seed-mint? (atom false)
   :var-cache? (atom false)
   :target (atom :chez)
   :trace-frames? (atom false)
   :source-reg? (atom false)
   ;; runtime loads: mark a top-level fn def's init deferrable (session defer-fns?)
   :defer-fns? (atom false)
   ;; jolt.profile/instrument! :debug — the back end keeps each scope's locals
   ;; visible to its frame (backend_scheme *dbg-scope*)
   :debug-locals? (atom false)
   ;; jolt.profile/instrument! :frames — a fn's tail calls are emitted
   ;; non-tail, so its frame stays while the callee runs (session keep-frames?)
   :keep-frames? (atom false)
   :direct-link-defined (atom #{})
   :direct-link-fns (atom #{})
   ;; the back-end gensym label counter — emit scratch, one per unit and shared by
   ;; every thread emitting into it. Shared is the requirement, not a compromise:
   ;; fresh-label mints names that reach the Scheme TOP LEVEL (emit-impl-clone's
   ;; (define _jcf$n …) is the one that bites), so two namespaces that both emitted
   ;; _jcf$1 would collide at load. swap! is atomic, so the counter is safe to share.
   ;;
   ;; The labels are therefore deterministic exactly as far as the emit order is.
   ;; A sequential build — every build, the seed mint, `make remint` — hands them out
   ;; in one order and the output is byte-reproducible, which is what the fixpoint
   ;; rests on. Namespaces compiled CONCURRENTLY interleave their swap!s, so the same
   ;; source can emit different label numbers run to run. Nothing in the product loads
   ;; in parallel; a caller who does it deliberately (an nREPL session compiling
   ;; beside the main program) gets correct output that is not bit-identical between
   ;; runs. AOT artifacts stay valid either way — the cache key is the source hash,
   ;; not the emitted bytes.
   ;;
   ;; The per-def cache-cell collector and constant pool that used to sit beside it
   ;; are thread-bound vars in the back end (*cache-cells* / *const-pool*) — they are
   ;; per-emit-session scratch that emit-with-cells swaps in and out, and sharing one
   ;; of those across threads corrupts both threads' output.
   :gensym-counter (atom 0)
   ;; jolt.passes.inline scratch: the fixpoint dirty flag run-passes reads/resets and
   ;; the alpha-rename counter for inlined binders.
   :dirty (atom false)
   :fresh-counter (atom 0)
   ;; jolt.passes.facts keeps only the most recently requested body revision.
   :body-facts (atom nil)})

;; build a per-run env: a snapshot of the installed config plus this run's flags and
;; fresh accumulator/guard cells. escapes/user-sigs reference the unit's sweep-level
;; cells (their lifecycle spans calls); diags/calls/checking-set/diag-memo are this
;; run's own. :unit carries the whole context so the walk can reach the other cells.
(defn- mk-env [unit checking? strict?]
  (let [c @(:config unit)]
    {:rtenv (get c :rtenv) :vtypes (get c :vtypes)
     :record-shapes (get c :record-shapes) :protocol-methods (get c :protocol-methods)
     :checking? checking? :strict? strict?
     :diags (atom []) :calls (atom []) :checking-set (atom #{}) :diag-memo (atom {})
     :escapes (:escapes unit) :user-sigs (:user-sigs unit) :unit unit}))

;; clone-resolving devirt sites whose contagion clone returns :double (unit
;; :clone-double-ret). Populated by the backend contagion pre-pass (contagion-prepass!)
;; AFTER wp-infer!; empty outside a whole-program build. infer-call consults it at a
;; devirt site to type the call's return :double per-site — so a caller's accumulator
;; add over that site fires dbl-arith? and lowers to fl+.
(defn reset-clone-double-ret! [unit] (reset! (:clone-double-ret unit) #{}))
(defn add-clone-double-ret! [unit type-tag proto method]
  (swap! (:clone-double-ret unit) conj (str type-tag "|" proto "|" method)))
(defn- clone-double-ret? [unit type-tag proto method]
  (contains? @(:clone-double-ret unit) (str type-tag "|" proto "|" method)))

;; While the pass walks ONE node, record-ctor-site! captures that node's ctor-site
;; ops (in walk order) instead of folding them into the unit accumulator: the
;; accumulator is rebuilt once after convergence (wp-replay-ctor-ops!), in node
;; order and per-node walk order, from the ops each node's LAST walk recorded —
;; the sequence an all-node pass would have written. nil outside a wp-pass walk
;; (the ops then fold into the unit accumulator directly, as before).
(def ^:dynamic *wp-node-cells* nil) ; [join-ops-atom demote-keys-atom demote-info-atom] or nil
(defn- record-ctor-join! [env vk fields ats pos]
  (if *wp-node-cells*
    (swap! (nth *wp-node-cells* 0) conj [vk fields ats pos])
    (swap! (:wp-field-joins (:unit env)) join-ctor-args vk fields ats)))
(defn- record-ctor-demote! [env ck reason pos]
  (if *wp-node-cells*
    (do (swap! (nth *wp-node-cells* 1) conj ck)
        (swap! (nth *wp-node-cells* 2) assoc ck {:reason reason :pos pos}))
    (do (swap! (:wp-field-demote (:unit env)) conj ck)
        (swap! (:wp-demote-info (:unit env)) assoc ck {:reason reason :pos pos}))))

;; fns that RETURN an element of their (first) collection arg, so a lookup on the
;; result of (rand-nth coll-of-structs) etc. types as the element.
(def ^:private elem-fns #{"rand-nth" "first" "peek" "last" "nth" "fnext" "second"})

;; Predicate folding lives in jolt.passes.types.narrow; the host's run-infer gate
;; still reaches pred-on by name in this namespace.
(def ^:private pred-on jolt.passes.types.narrow/pred-on)

;; defined after infer but referenced from it (the rest of the checker lives in
;; jolt.passes.types.check, required above)
(declare check-user-call)
(declare inline-impl-receiver-type)

(defn- var-key [fnode] (str (get fnode :ns) "/" (get fnode :name)))
;; M's entry for fnode's var, or nil. A source load checks each form on a unit
;; of its own, where these tables are empty: the key, a fresh string per call
;; node, is built only for a table that has entries.
(defn- var-entry [m fnode]
  (when (and m (pos? (count m))) (get m (var-key fnode))))
;; The protocol-method registry entry for a call through fnode's var, or nil.
;; The registry records what defprotocol declared, but the var can since have
;; been redefined -- a defmulti or defn over the name, or a fresh var after
;; ns-unmap -- and a call through it is then no protocol call at all.
(defn- protocol-method-of [env fnode]
  (let [pm (var-entry (get env :protocol-methods) fnode)]
    (when (and pm (some? (protocol-method-var? nil (get fnode :ns) (get fnode :name))))
      pm)))

;; The declared return type of a library fn, by bare name.
;; Every table here is keyed by BARE NAME, so which
;; namespace the name came from has to gate the lookup
;; rather than being checked inside it — clojure.core
;; and clojure.string share names whose return types
;; differ (core/replace is polymorphic, string/replace
;; is always a string; core/reverse answers a seq,
;; string/reverse a string). One `case` per ns keeps a
;; name from ever being read against another ns's
;; table, which a shared `nm` plus per-arm ns tests
;; only achieves by there happening to be no overlap.
(defn- library-ret-type [fnode]
  (let [nm (get fnode :name)]
    (case (get fnode :ns)
      "clojure.core"
      (cond (nil? nm) :any
            (contains? num-ret-fns nm) :num
            (contains? vector-ret-fns nm) (mk-vec :any)
            (contains? str-ret-fns nm) :str
            :else :any)
      "clojure.string"
      (if (contains? string-ns-ret-fns nm) :str :any)
      :any)))

;; a protocol-method call types as its impls' joined return
;; (monomorphic): so (:ray (scatter m ..)) reads off a Ray. nil when unknown.
(defn- protocol-ret-type [fnode env]
  (let [pm (protocol-method-of env fnode)
        pmr (when pm (get @(:pm-rets (:unit env)) (str (nth pm 0) "/" (nth pm 1))))]
    (when (and pmr (not= pmr :any)) pmr)))

;; a user fn whose return type the fixpoint has estimated
(defn- var-call-ret-type [fnode env]
  (let [shapes (get env :record-shapes)
        rs (var-entry shapes fnode)
        r (when-not rs (var-entry (get env :rtenv) fnode))]
    (cond
      ;; record ctor -> struct of declared shape; :shape
      ;; is the DECLARED field order the back end indexes by, :type
      ;; the record tag (devirt), and field types come from the
      ;; declared hints so nested records stay typed
      rs (record-type-from-entry rs (var-key fnode) type-depth shapes)
      r r
      :else (let [pr (protocol-ret-type fnode env)]
              (if pr pr (library-ret-type fnode))))))

(defn- call-ret-type [fnode env]
  (let [op (get fnode :op)]
    (cond
      (= op :var) (var-call-ret-type fnode env)
      (= op :host) (let [nm (get fnode :name)]
                    (cond (contains? num-ret-fns nm) :num
                           (contains? vector-ret-fns nm) (mk-vec :any)
                           :else :any))
      ;; `defn` names its fn, so a self-recursive call resolves through that name as
      ;; a :local, not a :var — but it is the same fn, so it returns whatever the
      ;; fixpoint has estimated for the enclosing def (the same rtenv entry the :var
      ;; path reads, reached through the local binding). Without this every
      ;; self-recursive defn reads :any at its own recursive sites: a recursive
      ;; constructor like (defn make-tree [d] ... (->Node (make-tree ..) ..)) fed
      ;; :any into its own ctor args, so the record's field types never resolved.
      ;; A `def` + anonymous `fn` was unaffected, which is why this stayed hidden.
      (and (= op :local) (get env :self-key) (= (get fnode :name) (get env :self-name)))
      (let [r (get (get env :rtenv) (get env :self-key))] (if r r :any))
      :else :any)))


(declare infer)

;; infer (and infer-fn-seeded) return a [type node'] tuple — the result type plus
;; the rewritten subtree. A bare (nth r 0)/(nth r 1) transposes silently and still
;; type-checks, so name the projections; the call-pattern code below is dense in them.
(defn- ty [r] (nth r 0))
(defn- nd [r] (nth r 1))

;; Every arm rebuilds its node through jolt.ir's assoc-ir (child slots, compared
;; by identity) and ann-ir (annotations, compared by value), so an arm whose
;; children all came back unchanged returns the node it was given (`make
;; iridentity`); nds is the child vector of results RS, ORIG when none changed.
(defn- nds [orig rs] (keep-mapped orig rs nd))

;; Whether a self-recursive call's arg types are collected this pass. The param
;; fixpoint runs one PRIMING pass with this false, so a fn's params are first typed
;; from its EXTERNAL callers alone, then iterates with it true until stable.
;;
;; Without the priming pass a recursion that computes its argument from the param
;; can never be typed: on pass 1 the param is still unknown (:any), so the arg is
;; :any, and :any is absorbing — the join pins the param at :any forever, even though
;; every real caller passes a record. That is the recursive-descent shape (a tree
;; walker recurring on a child field). Priming is only a starting point, never a
;; result: the loop still requires a pass WITH the back edges to reproduce the same
;; ptypes before wp-infer! calls it converged, so what ships is a true fixpoint.
(def ^:dynamic *collect-self-rec?* true)

;; Arg types for a self-recursive call. A same-position pass-through of the
;; enclosing param (arg i is the bare param i) contributes nil — the join identity —
;; instead of its type: it can't add information (param i ⊇ param i is trivial), but
;; its type is :any until external callers determine it, and :any is absorbing, so
;; collecting it would pin the param at :any forever (a recursive fn that threads a
;; param straight through, e.g. ray-cast passing `hittables` unchanged). A computed
;; arg, or a DIFFERENT param at this position, is a real constraint and is collected.
(defn- self-rec-argtys [args ares self-params]
  (mapv (fn [i]
          (let [a (nth args i)]
            (if (and self-params (< i (count self-params))
                     (= :local (get a :op)) (= (get a :name) (nth self-params i)))
              nil
              (erase-decl (ty (nth ares i))))))
        (range (count ares))))

;; arithmetic core ops that yield a flonum when their operands are flonums, used
;; to flow :double across fn boundaries so a hintless fn whose callers all pass
;; doubles is unboxed. Comparisons are excluded (bool result); min/max are excluded
;; (they return an operand unchanged, so contagion would change its type —
;; (min 2.5 1) must stay 1). The membership is the registry's :dbl-contagion? set.
(def ^:private dbl-arith-ops op-registry/dbl-arith-ops)
(defn- int-lit-node? [n]
  (and (= :const (get n :op)) (let [v (get n :val)] (and (number? v) (integer? v)))))
;; an arithmetic result is :double when every operand is a proven flonum or a
;; proven numeric type (:num, :long, or an integer literal — all coercible to
;; double) and at least one operand is a proven flonum — so (* x 2) with x:double
;; is :double, and (* x y) with x:double y:num is :double (y coerced at emission).
;; A bare (* a b) with both :num stays :num (no flonum proof, no fl-op).
(defn- dbl-arith? [ares argnodes]
  ;; every operand numeric (or an int literal), and one a double: one pass,
  ;; called on every arithmetic node the checker types
  (let [n (count ares)]
    (loop [i 0 dbl? false]
      (if (< i n)
        (let [t (ty (nth ares i))]
          (if (or (= :double t) (= :num t) (= :long t) (int-lit-node? (nth argnodes i)))
            (recur (inc i) (or dbl? (= :double t)))
            false))
        dbl?))))

;; HOFs that apply their fn arg to the ELEMENTS of a collection. :epos is which
;; param of the fn receives an element. reduce is
;; handled separately (its arity changes the coll position, and its closure
;; also takes an accumulator).
(def ^:private hof-table
  {"map" {:epos 0} "mapv" {:epos 0} "filter" {:epos 0} "filterv" {:epos 0}
   "keep" {:epos 0} "remove" {:epos 0} "run!" {:epos 0} "mapcat" {:epos 0}})

(defn- infer-fn-seeded
  "Infer a fn-literal passed to a HOF, seeding the given params to element/accum
  types (seeds: param-index -> type), other params :any, captured locals from
  tenv. Returns [ret-type node'] — ret is the lub of arity tail types, used to
  type the HOF result (e.g. reduce's accumulator, mapv's element)."
  [node seeds tenv env]
  (let [res (mapv (fn [a]
                    (let [params (get a :params)
                          pe (reduce (fn [e i]
                                       (assoc e (nth params i)
                                              (let [s (get seeds i)] (if s s :any))))
                                     tenv (range (count params)))
                          pe (if (get a :rest) (assoc pe (get a :rest) :any) pe)
                          ;; a seeded :double param (a reduce accumulator over 0.0, or
                          ;; a :double vector element) becomes a ^double nhint so the
                          ;; numeric pass unboxes arithmetic on it — without this a
                          ;; reduce closure's acc stays generic even when the callee's
                          ;; pm-ret is :double.
                          nh (reduce (fn [h i]
                                       (let [s (get seeds i)]
                                         (if (= s :double) (assoc h (nth params i) :double) h)))
                                     {} (range (count params)))
                          br (infer (get a :body) pe env)
                          ret-ty (ty br)]
                      [(ty br) (ann-ir (assoc-ir a :body (nd br)) :nhints
                                 (let [existing (into {} (get a :nhints))]
                                   (if (= ret-ty :double) (merge nh existing) existing)))]))
                  (get node :arities))
        rets (mapv (fn [r] (erase-decl (ty r))) res)
        ret (if (empty? rets) :any (reduce join (first rets) (rest rets)))]
    [ret (assoc-ir node :arities (nds (get node :arities) res))]))

;; --- :invoke call patterns ---------------------------------------------------
;; infer's :invoke arm splits the callee/args once, then dispatches by callee
;; shape to one of these. Each returns [type node']; all recurse through `infer`.

(defn- infer-pred-fold
  "A type predicate over a single side-effect-free arg whose type PROVES the answer
  folds to a boolean constant — eliminating the call, and (once const-fold runs
  after inference) collapsing any `if` it gates. Falls back to the normal call path
  when the answer isn't provable or the arg is impure."
  [node fnode cn args tenv env]
  (let [ar (infer (nth args 0) tenv env)
        v (pred-on cn (ty ar) (defrec-tag-fn env))]
    (if (and (not (nil? v)) (pure-node? (nd ar)))
      [:any {:op :const :val v}]
      [(call-ret-type fnode env) (assoc-ir node :args (nds args [ar]))])))

;; A declared-record guard whose every tested value inference already proves is
;; that record answers true at compile time; const-fold then keeps only the
;; proven branch. Anything else stays a runtime test.
(defn- infer-rec-guard [node tenv env]
  (let [ars (mapv (fn [a] (infer a tenv env)) (get node :args))
        node (assoc-ir node :args (nds (get node :args) ars))
        proven? (fn [g]
                  (let [t (ty (nth ars (* 2 (nth g 0)))) tag (nth g 1)]
                    (and (record-t? t) (not (nilable? t)) (= tag (get t :type)))))
        gs (mapv (fn [i] [i (get (nth (get node :args) (inc (* 2 i))) :val)])
                 (range (count (get node :rec-guard))))]
    (if (and (seq gs) (every? proven? gs) (every? (fn [r] (pure-node? (nd r))) ars))
      [:any {:op :const :val true}]
      [:any node])))

;; A loop var holds its init on the first pass and whatever a recur passed on
;; every later one, so its type is the JOIN of the init's type and every recur
;; arg type at its position. Inferring the body yields the recur types, which
;; can widen the vars, so iterate from the init types to a fixpoint (joins only
;; widen and types are depth-capped, so it settles; if it is still moving at the
;; cap every var is :any). Trial passes run on scratch :diags/:calls so nothing is
;; reported twice; the final pass runs on the real env. Inits bind in order, as
;; let's do: a later init sees the earlier loop var at its init type.
;;
;; The vars shadow any same-named outer local: a loop that rebinds a
;; record-typed p must not keep the outer type (a bare slot read would
;; miscompile). numeric.clj's loop-kinds runs the same fixpoint for kinds.
;;
;; A trial pass exists only to collect THIS loop's recur types, and nothing a
;; nested loop does can change them: a recur inside it targets it, and a loop
;; types as :any whatever its body. So a trial env carries :loop-trial?, and a
;; loop reached under one (directly, or inside a fn or let init in the trial
;; body) answers :any without running its own fixpoint. It is inferred for real
;; in the enclosing loop's final pass. Re-running it in every trial made a nest
;; of loops whose vars widen cost (passes per level)^depth.
(def ^:private loop-fixpoint-cap 4)
(defn- infer-loop [node tenv env]
  (if (get env :loop-trial?)
    [:any node]
  (let [binds (get node :bindings)
        names (mapv (fn [b] (nth b 0)) binds)
        ;; inits in order, each seeing the loop vars bound before it
        inits (loop [i 0 te tenv acc []]
                (if (< i (count binds))
                  (let [r (infer (nth (nth binds i) 1) te env)]
                    (recur (inc i) (assoc te (nth names i) (ty r)) (conj acc r)))
                  acc))
        init-tys (mapv (fn [r] (ty r)) inits)
        body-env (fn [tys] (reduce (fn [t i] (assoc t (nth names i) (nth tys i))) tenv (range (count names))))
        recur-tys (fn [tys]
                    (let [rs (atom [])
                          tenv' (assoc env :in-loop? true :loop-recurs rs :loop-trial? true
                                       :diags (atom []) :calls (atom []) :checking? false)]
                      (infer (get node :body) (body-env tys) tenv')
                      @rs))
        widen (fn [tys rts]
                (mapv (fn [i]
                        (reduce (fn [t rt] (if (< i (count rt)) (join t (nth rt i)) :any))
                                (nth tys i) rts))
                      (range (count tys))))
        final-tys (loop [k 0 tys init-tys]
                    (let [nxt (widen tys (recur-tys tys))]
                      (cond (= nxt tys) tys
                            ;; still moving at the cap: a var that held still may
                            ;; depend on one that didn't, so give up on all of them
                            (>= k loop-fixpoint-cap) (mapv (fn [_] :any) tys)
                            :else (recur (inc k) nxt))))
        lenv (assoc env :in-loop? true :loop-recurs nil)]
    [:any (assoc-ir node
               :bindings (keep-bindings binds (mapv (fn [i] [(nth names i) (nd (nth inits i))]) (range (count names))))
               :body (nth (infer (get node :body) (body-env final-tys) lenv) 1))])))

(defn- infer-kw-lookup
  "(:k m) / (:k m default): the result is m's field type, and if m is a struct the
  subject is tagged so the back end drops the guard — this types nested access end
  to end (RFC 0005)."
  [node fnode args n tenv env]
  (let [mr (infer (nth args 0) tenv env)
        mt (ty mr)
        msub (if (struct-safe? mt) (mark-struct (nd mr) mt) (nd mr))
        ft (field-type mt (get fnode :val))
        dr (when (= n 2) (infer (nth args 1) tenv env))
        rt (if dr (join ft (ty dr)) ft)
        node' (assoc-ir node :args (keep-mapped args (if dr [msub (nd dr)] [msub])))]
    ;; a flonum field read is a :double operand for the numeric pass (fl-ops); the
    ;; lookup itself still emits as a keyword/jrec-field-at read, this only feeds
    ;; its kind up so (* (:x v) (:x v)) over a ^double-fielded record unboxes.
    ;; A nilable flonum read carries :num-nilable too: the numeric pass propagates
    ;; it as maybe-double and only unboxes after a non-nil guard narrows it.
    [rt (cond (= rt :double) (ann-ir node' :num-read :double)
              (and (nilable? rt) (= :double (strip-nilable rt)))
              (ann-ir node' :num-read :double :num-nilable true)
              :else node')]))

(defn- infer-get-lookup
  "(get m :k [default]): the keyword-lookup result type, when the key is a constant
  keyword."
  [node args n tenv env]
  (let [mr (infer (nth args 0) tenv env)
        mt (ty mr)
        msub (if (struct-safe? mt) (mark-struct (nd mr) mt) (nd mr))
        kr (infer (nth args 1) tenv env)
        ft (field-type mt (get (nth args 1) :val))
        dr (when (= n 3) (infer (nth args 2) tenv env))
        rt (if dr (join ft (ty dr)) ft)
        node' (assoc-ir node :args (keep-mapped args (if dr [msub (nd kr) (nd dr)] [msub (nd kr)])))]
    [rt (cond (= rt :double) (ann-ir node' :num-read :double)
              (and (nilable? rt) (= :double (strip-nilable rt)))
              (ann-ir node' :num-read :double :num-nilable true)
              :else node')]))

;; The accumulator of a reduce closure is the init only on the FIRST call; on every
;; later one it is what the closure returned. Its type is therefore the least
;; fixpoint of acc = join(init, ret(f acc elem)) — seeding it from the init alone
;; proved a nil init :nil (nil?/some? folded to constants, so (fn [b x] (if (or
;; (nil? b) (< x b)) x b)) over nil kept the first element's rival) and a string
;; init :str (count lowered to string-length and crashed on the first number).
;; Iterate from the init: probe the closure under the seed, join its return in,
;; and stop when the seed absorbs it. Each step widens (join is monotone and the
;; lattice is finite — :nil/:double widen to :any/:num in one step, unions cap),
;; so it converges in a few rounds; past the cap the seed is :any, the sound top.
;; The probes run under a sub-env with their own diags/calls cells (the
;; isolated-diag-count pattern) so only the final inference reports and feeds the
;; whole-program param joins.
;;
;; A probe of an outer closure re-infers every reduce nested in it, and each of
;; those ran its own fixpoint from scratch, so nested reduce closures cost
;; (probes per level)^depth. Two things keep it polynomial, both scoped to the
;; outermost reduce (its :acc-memo cell, made by infer-reduce-hof):
;;
;; - The memo remembers, per closure, the context it last converged in (init,
;;   element type, tenv) and the answer. The same context answers without a
;;   probe. A context at least as wide as the remembered one restarts from the
;;   remembered answer instead of the init: inference is monotone, so the old
;;   answer is at or below the new least fixpoint, and iterating up from there
;;   reaches the same one. Inside one outer fixpoint the contexts only widen.
;; - A probe only needs a nested reduce's TYPE, which is its accumulator type
;;   (the closure's return under a converged seed is within it), so under
;;   :acc-probe? the nested reduce skips its final, node-producing inference.
(def ^:private reduce-acc-rounds 4)
(defn- type-le? [a b] (= (join a b) b))
(defn- tenv-le? [a b]
  (and (= (count a) (count b))
       (every? (fn [e] (and (contains? a (key e)) (type-le? (get a (key e)) (val e)))) b)))
(defn- reduce-acc-type [fnode init-t et tenv env]
  (let [memo (get env :acc-memo)
        prev (when memo (get @memo fnode))
        ctx [init-t et tenv]]
    (if (and prev (= (nth prev 0) ctx))
      (nth prev 1)
      (let [sub (assoc env :diags (atom []) :calls (atom []) :acc-probe? true)
            pc (when prev (nth prev 0))
            start (if (and pc (type-le? (nth pc 0) init-t) (type-le? (nth pc 1) et)
                           (tenv-le? (nth pc 2) tenv))
                    (join init-t (nth prev 1))
                    init-t)
            r (loop [seed start rounds reduce-acc-rounds]
                (if (or (= seed :any) (= rounds 0))
                  :any
                  (let [next (join seed (ty (infer-fn-seeded fnode {0 seed 1 et} tenv sub)))]
                    (if (= next seed) seed (recur next (- rounds 1))))))]
        (when memo (swap! memo assoc fnode [ctx r]))
        r))))

(defn- infer-reduce-hof
  "reduce over a typed vector with a fn-literal: seed the closure's accumulator
  (param 0) to the converged accumulator type (reduce-acc-type) and its element
  (param 1) to the vector's element type, so its body — and any calls it makes —
  see those types."
  [node args n tenv env]
  (let [env (if (get env :acc-memo) env (assoc env :acc-memo (atom {})))
        three (>= n 3)
        coll-r (infer (nth args (if three 2 1)) tenv env)
        init-r (when three (infer (nth args 1) tenv env))
        et (let [ct (ty coll-r)] (if (vec-type? ct) (velem ct) :any))
        init-t (if init-r (ty init-r) :any)
        acc-t (reduce-acc-type (nth args 0) init-t et tenv env)]
    (if (get env :acc-probe?)
      [acc-t node]
      (let [fn-r (infer-fn-seeded (nth args 0) {0 acc-t 1 et} tenv (assoc env :caught? true))]
        [(join acc-t (ty fn-r))
         (assoc-ir node :args (keep-mapped args (if three
                                           [(nd fn-r) (nd init-r) (nd coll-r)]
                                           [(nd fn-r) (nd coll-r)])))]))))

(defn- infer-seq-hof
  "map/mapv/filter/... over a typed vector with a fn-literal: seed the fn's element
  param; mapv/filterv produce a typed vector.

  map/mapv/mapcat take one collection per fn parameter, so the rebuilt :args must
  carry EVERY collection — a fixed [f coll] pair would drop the rest and emit a
  call whose closure is then applied to too few elements. Only the first
  collection seeds the element type; the remaining parameters stay :any."
  [node cn args tenv env]
  (let [coll-rs (mapv (fn [a] (infer a tenv env)) (rest args))
        et (let [ct (ty (nth coll-rs 0))] (if (vec-type? ct) (velem ct) :any))
        fn-r (infer-fn-seeded (nth args 0) {(get (get hof-table cn) :epos) et} tenv (assoc env :caught? true))
        rt (cond (= cn "mapv") (mk-vec (ty fn-r))
                 (= cn "filterv") (mk-vec et)
                 :else :any)]
    [rt (assoc-ir node :args (keep-mapped args (into [(nd fn-r)] (mapv (fn [r] (nd r)) coll-rs))))]))

(defn- infer-conj-into
  "conj/into: track the element type of a vector being grown."
  [node fnode cn args n tenv env]
  (let [ares (mapv (fn [a] (infer a tenv env)) args)
        base (ty (nth ares 0))
        rest-ts (mapv (fn [r] (ty r)) (rest ares))
        rt (cond
             (and (= cn "conj") (vec-type? base))
             (mk-vec (reduce join (velem base) rest-ts))
             (and (= cn "into") (vec-type? base) (= 2 n) (vec-type? (nth rest-ts 0)))
             (mk-vec (join (velem base) (velem (nth rest-ts 0))))
             :else (call-ret-type fnode env))]
    [rt (assoc-ir node :args (nds args ares))]))

;; record a ctor site's contribution to field-type inference. Called from infer-call
;; only while collecting-fields? is set (the wp fixpoint's final pass). A direct
;; (->Name ...) with matching arity joins each arg's type into its field slot; the
;; map->Name body's ->Name call is excluded (a map->Name CALL demotes instead). A
;; (map->Name m) site demotes (its arg is an untyped map). A (assoc c :k v) the WP
;; can't attribute to a proven record demotes every record declaring :k (sound: an
;; untyped c could be any of them). Escapes/apply are caught via the escapes box
;; (a ->Name in value position -> demote), handled in wp-infer!.
(defn- record-ctor-site! [fnode args ares env pos]
  (let [vk (var-key fnode)
        shapes (get env :record-shapes)
        entry (get shapes vk)
        n (count args)
        ats (mapv (fn [r] (erase-decl (ty r))) ares)]
    (cond
      ;; direct positional ctor ->Name with matching arity. Skip the auto-generated
      ;; map->Name template body (:map->-ctor-key / a specializable map-> self-name):
      ;; that site reads an untyped map, so a CALLED map->Name demotes instead.
      (and entry (= n (count (get entry :fields)))
           (not (= (get env :map->-ctor-key) vk))
           (not (map->-self-for-record? (get env :self-name) vk)))
      (record-ctor-join! env vk (get entry :fields) ats pos)
      (and (nil? entry) (.startsWith ^String (get fnode :name) "map->"))
      (let [ck (str (get fnode :ns) "/->" (.substring ^String (get fnode :name) 5))]
        (when (contains? shapes ck) (record-ctor-demote! env ck "map-> constructor" pos)))
      (and (= "clojure.core" (get fnode :ns)) (= (get fnode :name) "assoc")
           (= n 3) (= :const (get (nth args 1) :op)) (keyword? (get (nth args 1) :val)))
      (let [coll-t (ty (nth ares 0)) kw (get (nth args 1) :val)]
        (when-not (record-t? coll-t)
          (doseq [[ck e] shapes]
            (when (contains? (into #{} (get e :fields)) kw)
              (record-ctor-demote! env ck "assoc on an untyped map" pos)))))
      :else nil)))

;; A parameter carrying a primitive tag jolt acts on nowhere (analyzer
;; dead-hint-of) becomes a JOLT_CHECK warning, so the difference between a
;; load-bearing hint and decoration is visible in the source rather than only in
;; the emitted Scheme. Warning-level and opt-in: nothing about the compile changes.
(def ^:private honoured-prim-tags
  "^long ^double ^int ^doubles ^floats ^longs ^ints ^bytes ^objects")
(defn- report-dead-hints! [a node env]
  (run! (fn [pr]
          (swap! (get env :diags) conj
                 {:op :hint :level :lint :pos (get node :pos)
                  :msg (str "type hint ^" (nth pr 1) " on `" (nth pr 0)
                            "` is ignored — jolt honours " honoured-prim-tags
                            " on a binding")}))
        (get a :dead-hints)))

;; The Chez primitive a clojure.core call over PROVEN-string operands lowers to,
;; or nil for "keep the generic call". This is the collection lattice reaching an
;; emit site: until now :str/:vec/:phm were computed and then read by nothing but
;; the checker, and only :struct ever changed what was emitted.
;;
;; count on a string: jolt-count runs four failed type tests (pvec/pmap/pset)
;; before it reaches its string? arm. str on strings: a var-deref, a jolt-invoke
;; and str's own render loop, to concatenate.
;;
;; The targets are the nil-tolerant jolt-str-* natives, NOT string-length and
;; string-append directly, because a :str can come from a DECLARED ^String hint and
;; a hint is not a nil proof — while (count nil) is 0 and (str nil) is "". Same rule
;; as :nilable on the struct path: where nil is possible, keep the nil-safe form.
;;
;; str needs EVERY argument proven, and stops at three arguments: past that the
;; enumerated natives would be a family with no end, and str's own loop is fine. At
;; ONE argument str is the identity on a string, which is const-fold's business.
;;
;; Deliberately NOT here: nth and get over a proven vector. pvec? is already the
;; FIRST arm of jolt-nth, so a specialization would save one type test and cost a
;; second emit path.
(defn- str-prim-op [cn n ares]
  (let [all-str? (and (pos? n) (every? (fn [r] (= :str (ty r))) ares))]
    (cond
      (and (= cn "count") (= n 1) all-str?) "jolt-str-count"
      (and (= cn "str") (= n 2) all-str?) "jolt-str-cat2"
      (and (= cn "str") (= n 3) all-str?) "jolt-str-cat3"
      :else nil)))

(defn- call-shape
  "An :invoke node split once into the parts the call patterns dispatch on: the
  callee node, whether it is a var (:var?), its clojure.core name (:cn, else nil),
  and the args and their count."
  [node]
  (let [fnode (get node :fn)
        iscall-var (= :var (get fnode :op))
        args (get node :args)]
    {:node node :fnode fnode :var? iscall-var
     :cn (when (and iscall-var (= "clojure.core" (get fnode :ns))) (get fnode :name))
     :args args :n (count args)}))

;; Collect this call's arg types for whole-program param inference.
(defn- collect-call-types! [c ares env]
  (let [fnode (:fnode c) args (:args c) pos (get (:node c) :pos)]
    (when (:var? c)
      ;; a `defn` recurses through its own VAR, so a self-recursion is a var-call
      ;; here (not the :local case below). When the callee is the enclosing def,
      ;; drop same-position pass-through args so threading a param straight through
      ;; the recursion doesn't poison it to :any; the priming pass drops the whole
      ;; back edge.
      (let [self? (= (var-key fnode) (get env :self-key))]
        (when (or *collect-self-rec?* (not self?))
          (swap! (get env :calls) conj
                 [(var-key fnode)
                  (if self?
                    (self-rec-argtys args ares (get env :self-params))
                    (mapv (fn [r] (erase-decl (ty r))) ares))
                  pos]))))
    ;; a named fn calling itself binds its name as a :local, so the recursion is
    ;; invisible to the var-call collection above — yet it constrains the fn's own
    ;; params. Collect it under the fn's var-key so the whole-program fixpoint joins
    ;; the recursive arg types (else a self-recursive param is typed from external
    ;; callers alone and may be specialized to a type the recursion violates).
    (when (and *collect-self-rec?* (= :local (get fnode :op)) (get env :self-key)
               (= (get fnode :name) (get env :self-name)))
      (swap! (get env :calls) conj
             [(get env :self-key) (self-rec-argtys args ares (get env :self-params)) pos]))))

;; success-type check at this call, reusing the arg types just computed (jolt
;; audit): core error domains always, user-fn domains in strict mode.
(defn- check-call! [c ares callee-t env]
  (when (get env :checking?)
    (let [ats (mapv (fn [r] (ty r)) ares) pos (get (:node c) :pos) cn (:cn c)]
      (when cn (check-invoke cn (:args c) ats pos env))
      (check-callee (:fnode c) callee-t pos env)
      (when (and (get env :strict?) (:var? c))
        (let [k (var-key (:fnode c)) usig (get @(get env :user-sigs) k)]
          (when usig (check-user-call k usig ats pos env)))))))

;; [type-tag proto method] when a protocol-method call `pm` can devirtualize, else nil.
;; Only a PROVEN-NON-NIL receiver devirtualizes. devirt resolves the impl
;; by the static tag and a direct-link site caches it, so a nilable receiver
;; would apply the record's impl to nil — where the JVM raises
;; IllegalArgumentException ("No implementation of method ... for class:
;; nil"). A nilable receiver keeps the PIC, which resolves per receiver; a
;; guard (some?/nil?) narrows it back to non-nil and devirt fires again.
(defn- devirt-target [pm n ares]
  (let [rtype (when (and pm (pos? n))
                (let [rt0 (ty (nth ares 0))]
                  (when-not (nilable? rt0) (get rt0 :type))))]
    (when rtype [rtype (nth pm 0) (nth pm 1)])))

(defn- call-result-type [c ares maybe-dbl env]
  (let [cn (:cn c)]
    (cond
      (= cn "range") (mk-vec :num)
      (and cn (contains? elem-fns cn) (> (:n c) 0))
      (let [a0 (ty (nth ares 0))] (if (vec-type? a0) (velem a0) :any))
      ;; flonum arithmetic yields a flonum — flows :double into a callee
      ;; param (and into the fixpoint's return type) so hintless double
      ;; code unboxes.
      maybe-dbl :double
      ;; (+ x), (min x) …: the argument itself (op-registry arg1-identity-ops)
      (and cn (= 1 (:n c)) (contains? op-registry/arg1-identity-ops cn))
      (ty (nth ares 0))
      :else (call-ret-type (:fnode c) env))))

;; When dbl-arith? proves :double, wrap non-double operands in coerce
;; :double nodes so the numeric pass sees :double and emits fl-ops.
(defn- coerce-dbl-args [ares args]
  (mapv (fn [r a]
          (let [t (ty r)]
            (cond (int-lit-node? a)
                  (assoc a :val (double (get a :val)))
                  (= t :num) (coerce-node :double (nd r))
                  (= t :long) (coerce-node :double (nd r))
                  :else (nd r))))
        ares args))

;; stamp the rewritten call with what the back end reads: a :double read, the
;; devirt target, and the string primitive a proven-string call lowers to.
(defn- annotate-call-node [c ares node rt maybe-dbl devirt]
  (let [rt1 (cond
              (and (= rt :double) (not maybe-dbl))
              (ann-ir node :num-read :double)
              (and (nilable? rt) (= :double (strip-nilable rt)) (not maybe-dbl))
              (ann-ir node :num-read :double :num-nilable true)
              :else node)
        rt2 (if devirt
              (ann-ir rt1 :devirt-type (nth devirt 0) :devirt-proto (nth devirt 1)
                        :devirt-method (nth devirt 2))
              rt1)
        prim (when (:var? c) (str-prim-op (:cn c) (:n c) ares))]
    (if prim (ann-ir rt2 :prim-op prim) rt2)))

;; A fn literal handed to a call may be run under a catching try the callee
;; owns, (throws? #(count :a)), so a proven error in its body is a :warn, as it
;; is under a lexically enclosing catching try (infer-try).
(defn- fn-arg-env [a env] (if (= :fn (get a :op)) (assoc env :caught? true) env))

(defn- infer-call
  "Everything else: type the args, collect the call (var callee) for whole-program
  inference, run the success-type check, and use the declared/estimated return type.
  range produces a numeric vector; an element-returning fn over a typed vector
  yields the element type. A protocol-method call whose receiver (arg 0) is a known
  record type is annotated [type-tag proto method] for devirtualization — the back
  end looks up the impl at emit time and calls it directly, skipping the registry
  dispatch (~19x cheaper). `c` is the call-shape of the node."
  [c tenv env]
  (let [node (:node c) fnode (:fnode c) iscall-var (:var? c) args (:args c)
        fr (when (not iscall-var) (infer fnode tenv env))
        fnode' (if iscall-var fnode (nd fr))
        ;; the callee's value type: a var's from vtypes (a fn is :truthy, a def
        ;; carries its inferred type), else the inferred type of the callee expr
        callee-t (if iscall-var (var-entry (get env :vtypes) fnode) (ty fr))
        ares (mapv (fn [a] (infer a tenv (fn-arg-env a env))) args)]
    (when-not (get env :checking?) (collect-call-types! c ares env))
    ;; collect ctor-site arg types for field-type inference (wp fixpoint's final pass)
    (when (and iscall-var @(:collecting-fields? (:unit env)))
      (record-ctor-site! fnode args ares env (get node :pos)))
    (check-call! c ares callee-t env)
    (let [pm (and iscall-var (protocol-method-of env fnode))
          devirt (devirt-target pm (:n c) ares)
          ;; Annotate EVERY recognized protocol call with :proto/:method so the back
          ;; end can build a per-site inline cache even at a megamorphic site (where
          ;; the receiver joins to :any and devirt below doesn't fire). A monomorphic
          ;; site additionally carries :devirt-type and takes the faster devirt path.
          base (assoc-ir node :fn fnode' :args (nds args ares))
          base (if pm (ann-ir base :proto (nth pm 0) :method (nth pm 1)) base)
          cn (:cn c)
          maybe-dbl (and cn (contains? dbl-arith-ops cn) (dbl-arith? ares args))
          rt (call-result-type c ares maybe-dbl env)
          base* (if maybe-dbl (assoc-ir base :args (keep-mapped (get base :args) (coerce-dbl-args ares args))) base)
          ;; a devirt site whose contagion clone returns :double types its
          ;; return :double per-site — so a caller accumulator add over it
          ;; fires dbl-arith? and lowers to fl+. global pm-rets is untouched;
          ;; PIC/megamorphic sites (no rtype) never reach here.
          devirt-double? (and devirt
                              (clone-double-ret? (:unit env) (nth devirt 0) (nth devirt 1) (nth devirt 2)))
          rt* (if devirt-double? :double rt)]
      [rt* (annotate-call-node c ares base* rt* maybe-dbl devirt)])))

(defn- pred-fold-call? [c]
  (and (:var? c) (contains? fold-preds (:cn c)) (= (:n c) 1)))
;; the arity bounds below keep an over-arity call off the fixed-shape
;; helpers: each rebuilds :args from the operand positions it knows, so a
;; call carrying more would come back truncated. The generic call path
;; infers every argument and leaves the (already-invalid) arity alone for
;; the runtime to report.
(defn- get-lookup-call? [c]
  (let [n (:n c) args (:args c)]
    (and (get-callee? (:fnode c)) (>= n 2) (<= n 3)
         (= :const (get (nth args 1) :op)) (keyword? (get (nth args 1) :val)))))
(defn- reduce-hof-call? [c]
  (let [n (:n c)]
    (and (= (:cn c) "reduce") (>= n 2) (<= n 3) (= :fn (get (nth (:args c) 0) :op)))))
(defn- seq-hof-call? [c]
  (let [cn (:cn c)]
    (and cn (get hof-table cn) (>= (:n c) 2) (= :fn (get (nth (:args c) 0) :op)))))

(defn- infer-invoke
  "Split the callee/args once and dispatch by callee shape to a pattern helper."
  [node tenv env]
  (let [c (call-shape node)
        fnode (:fnode c)
        cn (:cn c)
        args (:args c)
        n (:n c)]
    (cond
      (pred-fold-call? c)
      (infer-pred-fold node fnode cn args tenv env)

      (some? (get node :rec-guard))
      (infer-rec-guard node tenv env)

      (and (kw-callee? fnode) (>= n 1) (<= n 2))
      (infer-kw-lookup node fnode args n tenv env)

      (get-lookup-call? c)
      (infer-get-lookup node args n tenv env)

      (reduce-hof-call? c)
      (infer-reduce-hof node args n tenv env)

      (seq-hof-call? c)
      (infer-seq-hof node cn args tenv env)

      (and (or (= cn "conj") (= cn "into")) (>= n 1))
      (infer-conj-into node fnode cn args n tenv env)

      :else
      (infer-call c tenv env))))

;; --- per-op arms of `infer` --------------------------------------------------
;; Each returns [type node'] like infer itself, which dispatches on :op to them.

(defn- const-type [v]
  (cond (and (number? v) (float? v)) :double   ; a flonum literal is :double
        (number? v) :num
        (string? v) :str
        (keyword? v) :kw
        (nil? v) :nil        ; a record|nil branch types as a nilable record
        (= false v) :any     ; false is not struct-eligible
        :else :truthy))                  ; true, char, ... -> non-nil

;; The type a :local reads as when inference has nothing (t0 nil or :any).
;; :rec-hint is a DECLARED ^Record type the splicer moved off a
;; callee arity onto the local that replaced the param (inline.clj
;; try-inline). It fills in only where inference has nothing — the
;; inferred type is at least as precise, and the arity seed it stands
;; in for is a fallback too (types.clj reinfer-def).
(defn- local-hint-type [node t0 env]
  (let [ck (get node :rec-hint)
        ent (when ck (get (get env :record-shapes) ck))]
    (cond
      ent (record-type-from-entry ent ck type-depth (get env :record-shapes))
      ;; a DECLARED ^String / ^Keyword hint, which the analyzer put on
      ;; this reference (hint-of). The interop emit has always trusted
      ;; it — it is what stamps :target-type — and the lattice carries
      ;; it as declared, so a let-bound copy reaches the `.method` path
      ;; too. Not as :str/:kw: a hint proves nothing about the value,
      ;; so string?/nil? mustn't fold on it, nor count/str lower to
      ;; the string natives (lattice decl). Fills in only where
      ;; inference has nothing, exactly as :rec-hint above does.
      ;;
      ;; :struct and :sb are deliberately absent: a :struct hint is
      ;; consumed by mark-struct/:shape at the lookup sites and has no
      ;; scalar to name here, and the lattice has no StringBuilder type.
      (= :str (get node :hint)) (decl :str)
      (= :kw (get node :hint)) (decl :kw)
      :else (if t0 t0 :any))))

(defn- infer-local [node tenv env]
  (let [t0 (get tenv (get node :name))
        t (if (or (nil? t0) (= :any t0)) (local-hint-type node t0 env) t0)]
    [t
     (cond
       ;; mark-struct, not a hand-rolled :hint/:shape pair: it also carries
       ;; :nilable, and :shape without :nilable is exactly the shape the back end
       ;; reads as "proven non-nil, take the direct slot accessor". A lookup site
       ;; re-marks its own subject, so this annotation is superseded there — but
       ;; the two must not be able to drift.
       (struct-safe? t) (mark-struct node t)
       :else node)]))

(defn- infer-map [node tenv env]
  (let [pairs (get node :pairs)
        res (mapv (fn [pr]
                    (let [kr (infer (nth pr 0) tenv env)
                          vr (infer (nth pr 1) tenv env)]
                      [(nth kr 1) (nth vr 1) (nth vr 0) (get (nth pr 0) :val) pr]))
                  pairs)
        struct? (and (> (count res) 0)
                     (every? (fn [pr] (scalar-const? (nth pr 0))) pairs)
                     (every? (fn [r] (truthy-type? (nth r 2))) res))
        base (when struct?
               (cap (mk-struct (reduce (fn [m r] (assoc m (nth r 3) (nth r 2))) {} res)) type-depth))
        t (if base base :any)
        node' (assoc-ir node :pairs (keep-mapped pairs (mapv (fn [r] (keep-pair (nth r 4) (nth r 0) (nth r 1))) res)))]
    [t node']))

;; a vector or set literal: its element type is the join of its items' types.
(defn- infer-items [node tenv env mk]
  (let [irs (mapv (fn [x] (infer x tenv env)) (get node :items))
        ets (mapv (fn [r] (nth r 0)) irs)
        el (if (empty? ets) :any (reduce join (first ets) (rest ets)))]
    [(cap (mk el) type-depth) (assoc-ir node :items (nds (get node :items) irs))]))

;; An arm the test proves unreachable is never run, so nothing in it can be a
;; proven error: it is checked against a scratch diags cell. That is what lets
;; (let [x 5] (when (string? x) (count x))) and a macro's
;; (if (number? ~x) (inc ~x) (count ~x)) compile.
(defn- dead-arm-env [env] (assoc env :diags (atom [])))

(defn- infer-if [node tenv env]
  (let [test (get node :test)
        tr (infer test tenv env)
        nr (if-narrow test tenv env)   ; narrow a local in the proven branch
        ;; a test the predicate fold settled picks its branch now: the const-fold
        ;; after inference drops the other one, so its type must not widen the
        ;; if's. (if (seq? r) (… hash-map …) r) on a proven record is how map
        ;; destructuring starts, and joining the dead branch's map lost the
        ;; record type every field read after it needed.
        tn (nth tr 1)
        settled? (= :const (get tn :op))
        falsey? (and settled? (let [v (get tn :val)] (or (nil? v) (false? v))))
        thn (infer (get node :then) (nth nr 0) (if falsey? (dead-arm-env env) env))
        els (infer (get node :else) (nth nr 1) (if (and settled? (not falsey?)) (dead-arm-env env) env))
        t (if settled?
            (if falsey? (nth els 0) (nth thn 0))
            (join (nth thn 0) (nth els 0)))]
    [t (assoc-ir node :test tn :then (nth thn 1) :else (nth els 1))]))

(defn- infer-do [node tenv env]
  (let [ss (get node :statements)
        stmts (keep-mapped ss (mapv (fn [s] (nth (infer s tenv env) 1)) ss))
        r (infer (get node :ret) tenv env)]
    [(nth r 0) (assoc-ir node :statements stmts :ret (nth r 1))]))

;; a :var reached HERE is in value position (an arg, a let init, ...), not
;; a call head — so the fn it names escapes and its params can't be inferred.
;; Its VALUE type comes from vtypes (a fn is :truthy, a def carries its
;; inferred type); unknown -> :any.
;; A checking run (check-form) records no escapes and no call types: only the
;; whole-program fixpoint reads them, and on the compile check's long-lived unit
;; they would only accumulate.
(defn- infer-var-value [node env]
  (when-not (get env :checking?) (swap! (get env :escapes) conj (var-key node)))
  [(let [vt (var-entry (get env :vtypes) node)] (if vt vt :any)) node])

(defn- infer-let [node tenv env]
  (let [res (thread-bindings node tenv identity
                             (fn [te nm _ t] (assoc te nm (if (nil? t) :any t)))
                             (fn [te init] (let [ir (infer init te env)] [(nth ir 1) (nth ir 0)])))
        br (infer (get node :body) (nth res 0) env)]
    [(nth br 0) (assoc-ir node :bindings (keep-bindings (get node :bindings) (nth res 1)) :body (nth br 1))]))

(defn- infer-recur [node tenv env]
  (let [ares (mapv (fn [a] (infer a tenv env)) (get node :args))]
    ;; a recur that targets the enclosing loop hands its arg types to that
    ;; loop's fixpoint (infer-loop)
    (when (and (get env :in-loop?) (get env :loop-recurs))
      (swap! (get env :loop-recurs) conj (mapv (fn [r] (ty r)) ares)))
    ;; a fn-level recur (not inside a loop) rebinds the enclosing fn's params,
    ;; so its args constrain them like a self-call — collect under the fn key.
    (when (and *collect-self-rec?* (not (get env :in-loop?)) (get env :self-key))
      (swap! (get env :calls) conj
             [(get env :self-key) (self-rec-argtys (get node :args) ares (get env :self-params))
              (get node :pos)]))
    [:any (assoc-ir node :args (nds (get node :args) ares))]))

;; one arity of a fn literal: its params shadow the enclosing tenv (see infer-fn).
(defn- infer-fn-arity [a node self tenv env fenv]
  (let [shapes (get env :record-shapes)
        phm (reduce (fn [m pr] (assoc m (nth pr 0) (nth pr 1)))
                    {} (get a :phints))
        pe (reduce (fn [e p]
                     (assoc e p
                            (let [ent (get shapes (get phm p))]
                              (if ent (record-type-from-entry ent (get phm p) type-depth shapes) :any))))
                   tenv (get a :params))
        pe (if (get a :rest) (assoc pe (get a :rest) :any) pe)
        ;; a (fn f [] …) self-reference shadows any
        ;; same-named outer local — bind it :any (a fn's
        ;; own type is opaque to the lattice), else it
        ;; inherits the outer local's type.
        pe (if self (assoc pe self :any) pe)
        _ (when (get env :checking?) (report-dead-hints! a node env))]
    (assoc-ir a :body (nth (infer (get a :body) pe fenv) 1))))

;; a closure inherits the enclosing tenv so CAPTURED locals keep their
;; types (e.g. a reduce closure that calls (f captured-struct ...)). Its own
;; params shadow to :any UNLESS a param carries a ^Record declared hint
;; (:phints, name -> ctor-key) — then seed it to that record type so field
;; reads off it bare-index per-form, not only under whole-program. This is
;; what makes a protocol method's `this` (hinted by defrecord/extend-type)
;; read its fields without the runtime tag guard.
(defn- infer-fn [node tenv env]
  ;; a nested closure resets the self/loop context: its own recur/self-call
  ;; targets IT, not the enclosing whole-program def, so it must not collect
  ;; into that def's param key.
  (let [fenv (assoc env :self-name nil :self-key nil :self-params nil :in-loop? false
                    :loop-recurs nil)
        self (get node :name)
        ;; A ^:once fn (a lazy-seq thunk) gives up its captures as it runs --
        ;; the JVM nulls them, and the back end empties the closure's box --
        ;; so a body that threw and runs again sees them nil. Whatever their
        ;; type outside, inside they may be nil, or (nil? v) folds to false
        ;; and the rerun takes the wrong branch. :free-names absent (a node a
        ;; pass built) widens every enclosing local.
        tenv (if (get node :once)
               (reduce (fn [e k] (if (contains? e k) (assoc e k (join-t :nil (get e k))) e))
                       tenv (or (get node :free-names) (keys tenv)))
               tenv)]
    [:any (assoc-ir node :arities
               (keep-mapped (get node :arities)
                          (mapv (fn [a] (infer-fn-arity a node self tenv env fenv))
                                (get node :arities))))]))

;; Strict mode is the only reader of the user-fn registry, and the registry
;; lives on the unit: on the always-on compile check's long-lived unit,
;; registering every def would keep each fn body's IR for the process lifetime.
(defn- infer-def [node tenv env]
  (when (get env :strict?) (register-user-fn! node env))
  (let [nm (get node :name)
        ;; a defrecord emits (def map->Name (fn [m] (->Name (get m :f) ...)))
        ;; whose body is the untyped-map ctor path. Mark it so record-ctor-site!
        ;; skips that template site (a CALLED/escaped map->Name demotes the
        ;; record separately — see record-ctor-site!/derive-field-types), else a
        ;; never-called map-> would poison every field to :any.
        env' (if (and nm (.startsWith ^String nm "map->"))
               (let [ck (str (get node :ns) "/->" (.substring ^String nm 5))
                     shapes (get env :record-shapes)]
                 (if (contains? shapes ck) (assoc env :map->-ctor-key ck) env))
               env)]
    [:any (let [n (assoc-ir node :init (nth (infer (get node :init) tenv env') 1))]
            ;; evaluated metadata is code too (a :test fn): infer it like the init
            (if-let [me (get node :meta-expr)]
              (assoc-ir n :meta-expr (nth (infer me tenv env) 1))
              n))]))

;; A body whose throw a catch clause handles is a place where throwing can be
;; the point (thrown?, a probe), so the checker files its proven errors there as
;; warnings (:caught?, jolt.passes.types.check levels).
(defn- infer-try [node tenv env]
  (let [benv (if (get node :catch-body) (assoc env :caught? true) env)
        n (assoc-ir node :body (nth (infer (get node :body) tenv benv) 1))
        n (if (get node :catch-body) (assoc-ir n :catch-body (nth (infer (get node :catch-body) tenv env) 1)) n)
        n (if (get node :finally) (assoc-ir n :finally (nth (infer (get node :finally) tenv env) 1)) n)]
    [:any n]))

;; interop: infer the children (the default arm skips whole subtrees), and
;; stamp :target-type :str when the target PROVES a string — a local typed
;; :str by tenv, a str-ret call (str/name/subs/clojure.string fns), or a
;; param typed :str by the whole-program fixpoint. The back end then emits
;; the string native directly.
;;
;; Only when the analyzer stamped NOTHING. A hint is a user contract
;; inference won't second-guess, and the two stamps are not
;; interchangeable: `toString` and `hashCode` are in both the string and
;; the keyword emit table, so overwriting a :kw stamp with :str would emit
;; the string body for a keyword target — `(.toString k)` becoming the
;; identity instead of ":ns/name". Only reachable via a hint that is
;; already wrong, but "adds, never removes" has to be what the code does,
;; not just what it says.
;;
;; The stamp is also what the call's own ANSWER type is read off
;; (interop-ret-type): once the receiver is proven, the method name settles
;; what comes back, so (.trim s) types :str and (.length s) types :num
;; instead of the :any every interop result used to be. That is what lets a
;; chain — (.toUpperCase (.trim s)), or a let-bound (.substring s 1 2) —
;; prove its own receiver and drop the runtime string? test, and what puts
;; an interop result into the arithmetic the surrounding code does with it.
;; Unproven receiver, or a method not in the table, stays :any.
(defn- infer-host-call [node tenv env]
  (let [tr (infer (get node :target) tenv env)
        ars (mapv (fn [a] (infer a tenv env)) (get node :args))
        n (assoc-ir node :target (nth tr 1) :args (nds (get node :args) ars))
        tt (nth tr 0)
        n (if (some? (get n :target-type))
            n
            (cond (or (= :str tt) (= :str (decl-of tt))) (ann-ir n :target-type :str)
                  (or (= :kw tt) (= :kw (decl-of tt))) (ann-ir n :target-type :kw)
                  :else n))
        rt (interop-ret-type (get n :target-type) (get n :method))]
    [(if rt rt :any) n]))

;; The inline pass wraps a spliced body in :coerce to preserve the callee's
;; ^double/^long return coercion (passes/inline.clj, `rbody`). Without an arm
;; here that wrapper fell to :else, which answers :any and returns the node
;; UNWALKED — so nothing inside a spliced return-hinted fn was ever
;; annotated. Every record field read in such a body degraded from a slot
;; read to jolt-get and its arithmetic from the fl ops to the generic ones,
;; which made declaring ^double on a fn's return roughly halve the speed of
;; its inlined copies. A hint must never cost, so the body is inferred and
;; the node rebuilt around it; the coercion's own kind is what it answers.
;;
;; An array-kind coerce (a ^longs/^objects/... let init) is no number and
;; does not change its value, so it answers what its expr is. A CAST with
;; no numeric kind (:cast-fn jolt-char, the analyzer's cast table) answers
;; a char's type, :truthy, as a char literal does: answering its operand
;; typed (char 97) :num and (char d) :double, so number? folded to true
;; on a char and a char-holding record field took the unsafe fl ops.
(defn- infer-coerce [node tenv env]
  (let [r (infer (get node :expr) tenv env)
        k (get node :kind)]
    [(cond (= :double k) :double (= :long k) :num (= :float k) :num
           (get node :cast-fn) :truthy
           :else (nth r 0))
     (assoc-ir node :expr (nth r 1))]))

(defn- infer
  "Returns [type node'] — the inferred type of node and node with struct-safe
  :local references annotated :hint :struct. tenv maps in-scope local names to
  inferred types; env carries the inference config and this run's accumulators."
  [node tenv env]
  (case (get node :op)
    :const [(const-type (get node :val)) node]
    :local (infer-local node tenv env)
    :map (infer-map node tenv env)
    :vector (infer-items node tenv env mk-vec)
    :set (infer-items node tenv env mk-set)
    :if (infer-if node tenv env)
    :do (infer-do node tenv env)
    :throw [:any (assoc-ir node :expr (nth (infer (get node :expr) tenv env) 1))]
    :var (infer-var-value node env)
    :invoke (infer-invoke node tenv env)
    :let (infer-let node tenv env)
    :let-values
    (let [init (nd (infer (:init node) tenv env))
          [t body] (infer (:body node) (apply dissoc tenv (:names node)) env)]
      [t (assoc-ir node :init init :body body)])
    :loop (infer-loop node tenv env)
    :recur (infer-recur node tenv env)
    :fn (infer-fn node tenv env)
    :def (infer-def node tenv env)
    :try (infer-try node tenv env)
    :host-call (infer-host-call node tenv env)
    :coerce (infer-coerce node tenv env)
    ;; Anything with no arm above. Answering :any is right — this pass has no
    ;; opinion on the node's own type — but the node must still be WALKED, or
    ;; nothing inside it is annotated and every record read and every numeric op
    ;; in the subtree silently degrades to the generic path. That is not
    ;; hypothetical: it is what :coerce did before the arm above existed, and
    ;; :set-var, :set-field, :defmacro, :ffi-callable and :host-new all carry
    ;; child nodes and still land here. A missing arm should cost this pass its
    ;; opinion about one node, never the annotation of a whole subtree.
    [:any (map-ir-children (fn [c] (nth (infer c tenv env) 1)) node)]))

(defn- infer-top [node env] (nth (infer node {} env) 1))

;; ---------------------------------------------------------------------------
;; Success-type checking (RFC 0006). Reuse the inference above as a loose type
;; checker: flag a core-fn call ONLY when an argument's inferred type is
;; concrete AND lies in that op's error domain (the op provably throws on it).
;; Everything ambiguous — :any, :truthy (true/char/...), :nil — is accepted, so
;; there are no false positives. The table is curated to genuinely-throwing
;; cases; lenient ops ((get 5 :k) -> nil, (:k 5) -> nil) are NOT listed.

;; --- user-function error domains, opt-in -------------------------------------
(defn- all-any-env
  "tenv binding every param name to :any (the all-ambiguous baseline)."
  [params]
  (reduce (fn [e p] (assoc e p :any)) {} params))

(defn- isolated-diag-count
  "Count of diagnostics typing body under tenv produces. Runs under a SUB-ENV
  with its own diags cell, so this probe never leaks into the real report (the
  shared calls/escapes/guard cells are intentionally still threaded — they are
  not read here). Runs the same checking inference as check-form."
  [body tenv env]
  (let [sub (assoc env :diags (atom []))]
    (infer body tenv sub)
    (count @(get sub :diags))))

(defn- check-user-call
  "Strict mode: report a call to a registered user fn that provably throws —
  either a WRONG ARITY (the registered fn has one fixed arity, so a different
  arg count always throws) or an argument whose concrete type the body
  rejects. For the latter, re-check the body with ONLY that parameter bound to
  its arg type (others :any); a diagnostic the all-:any body did not already
  have means the argument alone is provably wrong. Monotonic — binding a
  concrete type can only ADD error-domain hits — so no false positive.
  Cycle-guarded (env's checking-set) so mutually recursive fns terminate."
  [key sig arg-types pos env]
  (let [cset (get env :checking-set)]
    (when (not (contains? @cset key))
      (let [prev @cset]
        (reset! cset (conj prev key))
        (let [params (:params sig)
              body (:body sig)
              npar (count params)
              nargs (count arg-types)
              memo (get env :diag-memo)]
          (if (not= npar nargs)
            ;; arity is provably wrong regardless of types — report and stop (the
            ;; per-arg type re-check would bind params positionally, meaningless
            ;; under a mismatch)
            (swap! (get env :diags) conj
                   {:op :user-call :type :arity :level :warn :pos pos
                    :msg (str "wrong number of args (" nargs ") passed to `"
                              (:name sig) "` (expected " npar ")")})
            ;; all-any-env is built once (was rebuilt per param), and each probe is
            ;; memoized by [key i argtype] so the same fn re-checked across call
            ;; sites in this form re-infers its body at most once per (param, type).
            (let [base-env (all-any-env params)
                  base (let [bk [:base key]]
                         (if (contains? @memo bk)
                           (get @memo bk)
                           (let [b (isolated-diag-count body base-env env)]
                             (swap! memo assoc bk b) b)))]
              (reduce
                (fn [_ i]
                  (let [at (nth arg-types i)]
                    (when (and (not= at :any) (not= at :truthy))
                      (let [mk [:arg key i at]
                            rejects (if (contains? @memo mk)
                                      (get @memo mk)
                                      (let [r (> (isolated-diag-count body (assoc base-env (nth params i) at) env) base)]
                                        (swap! memo assoc mk r) r))]
                        (when rejects
                          (swap! (get env :diags) conj
                                 {:op :user-call :argpos i :type (type-name at) :level :warn :pos pos
                                  :msg (str "argument " (inc i) " to `" (:name sig)
                                            "` is " (type-name at)
                                            ", which its body provably rejects")})))))
                  nil)
                nil (range npar)))))
        (reset! cset prev)))))

;; --- Inter-procedural driver API consumed by the back end -------------------
(defn set-rtenv!
  "Install the current return-type estimates (a map \"ns/name\" -> type) used to
  type call results during the fixpoint."
  [unit m] (swap! (:config unit) assoc :rtenv (or m {})))

;; install record-ctor shapes ("ns/->Name" -> [field-kw ...]), read by infer.
(defn set-record-shapes! [unit m] (swap! (:config unit) assoc :record-shapes (or m {})))
(defn set-protocol-methods! [unit m] (swap! (:config unit) assoc :protocol-methods (or m {})))

;; --- external type signature sidecars ---------------------------------------
;; An EDN file (JOLT_TYPE_SIGNATURES=path) can carry declarations for vars in
;; another compilation unit:
;;
;;   {:version 1
;;    :vars {"app.core/sq" {:arities {1 {:params [:double] :ret :double}}}
;;           "app.core/dist2" {:arities {1 {:params ["app.core/->Point"]}}}}}
;;
;; A param is :double/:long (numeric hint, coerced at entry) or a record ctor
;; key string (a declaration guarded by guard-declared-records, so a non-record
;; argument takes the generic body); :ret is :double/:long (return coercion and
;; a guarded call-site kind). Unsupported entries are ignored. The sidecar fills
;; gaps only: a source hint on the same slot wins.
(def ^:private signature-cache (atom nil))
(defn- normalize-sig-type [t]
  (cond (= t :double) :double (= t :long) :long (string? t) t :else nil))
(defn parse-type-signatures
  "Parse a sidecar EDN string into {\"ns/name\" {arity-count {:params [...] :ret ...}}}.
  Throws on malformed EDN or a missing :vars map."
  [s]
  (let [m (try (clojure.edn/read-string s)
               (catch :default e
                 (throw (ex-info (str "type signature file is not valid EDN: " (ex-message e))
                                 {:signatures-error true}))))]
    (when-not (map? m)
      (throw (ex-info "type signature file must be an EDN map with :vars" {:signatures-error true})))
    (let [vars (get m :vars)]
      (when-not (map? vars)
        (throw (ex-info "type signature file is missing a :vars map" {:signatures-error true})))
      (reduce (fn [out [k v]]
                (let [fqn (cond (string? k) k (symbol? k) (str k) :else nil)
                      arities (get v :arities)
                      arities (if (map? arities) arities
                                  (if (map? v) v {}))]
                  (if (nil? fqn)
                    out
                    (assoc out fqn
                           {:arities
                            (reduce (fn [am [arity spec]]
                                      (if (and (number? arity) (map? spec))
                                        (let [ps (get spec :params)
                                              ps (if (vector? ps)
                                                   (mapv normalize-sig-type ps)
                                                   nil)
                                              ret0 (normalize-sig-type (get spec :ret))
                                              ret (when (or (= ret0 :double) (= ret0 :long)) ret0)
                                              entry (cond-> {}
                                                      ps (assoc :params ps)
                                                      ret (assoc :ret ret))]
                                          (if (empty? entry) am (assoc am arity entry)))
                                        am))
                                    {} arities)}))))
              {} vars))))
(defn read-type-signature-file
  "Read and parse a sidecar EDN file at PATH."
  [path]
  (parse-type-signatures (slurp path)))
(defn- env-type-signatures []
  (let [path (jolt.host/getenv "JOLT_TYPE_SIGNATURES")]
    (if (or (nil? path) (= path "") (false? path))
      {}
      (let [c @signature-cache]
        (if (and c (= path (get c :path)))
          (get c :map)
          (let [m (read-type-signature-file path)]
            (reset! signature-cache {:path path :map m})
            m))))))
(defn set-type-signatures!
  "Install an external signature map on UNIT (replaces any file/env sidecar)."
  [unit m]
  (reset! (:type-signatures unit) (or m {})))

(defn- signature-record-type? [t]
  (and (string? t) (not (nil? t))))
(defn apply-type-signatures
  "Apply UNIT's external signature sidecar to NODE: record param declarations
  (:uphints, turned into guards by guard-declared-records), numeric param hints
  (:nhints), numeric return hints (:ret-nhint), and :num-ret on matching var
  refs so caller arithmetic gets the guarded return kind."
  [node unit]
  (let [sigs @(:type-signatures unit)]
    (if (empty? sigs)
      node
      (let [walk-vars (fn walk [n]
                        (let [n (map-ir-children walk n)]
                          (if (= :var (get n :op))
                            (let [k (str (get n :ns) "/" (get n :name))
                                  ret (reduce (fn [r spec] (or r (get spec :ret))) nil
                                              (vals (get (get sigs k) :arities)))]
                              (if (and ret (nil? (get n :num-ret)))
                                (assoc-ir n :num-ret ret)
                                n))
                            n)))
            node (walk-vars node)]
        (if (= :def (get node :op))
          (let [fqn (str (get node :ns) "/" (get node :name))
                arities (get (get sigs fqn) :arities)
                init (get node :init)]
            (if (and (map? arities) (= :fn (get init :op)))
              (assoc node :init
                     (assoc init :arities
                            (mapv (fn [a]
                                    (let [params (get a :params)
                                          spec (when (nil? (get a :rest))
                                                 (get arities (count params)))]
                                      (if (nil? spec)
                                        a
                                        (let [ptypes (or (get spec :params) [])
                                              nh0 (or (get a :nhints) [])
                                              uph0 (or (get a :uphints) [])
                                              ph0 (or (get a :phints) [])
                                              have (into #{} (map (fn [p] (nth p 0)))
                                                         (concat nh0 uph0 ph0))
                                              step (reduce
                                                     (fn [[nh uph] i]
                                                       (if (>= i (count params))
                                                         [nh uph]
                                                         (let [p (nth params i)
                                                               t (get ptypes i nil)
                                                               have-name? (contains? have p)]
                                                           (cond
                                                             (or have-name? (nil? t)) [nh uph]
                                                             (#{:double :long} t) [(conj nh [p t]) uph]
                                                             (signature-record-type? t) [nh (conj uph [p t])]
                                                             :else [nh uph]))))
                                                     [nh0 uph0]
                                                     (range (min (count params) (count ptypes))))
                                              nh (nth step 0)
                                              uph (nth step 1)
                                              a1 (cond-> a
                                                   (not= nh nh0) (assoc :nhints nh)
                                                   (not= uph uph0) (assoc :uphints uph))
                                              ret (get spec :ret)]
                                          (if (and ret (nil? (get a1 :ret-nhint)))
                                            (assoc a1 :ret-nhint ret)
                                            a1)))))
                                  (get init :arities))))
              node))
          node)))))

;; --- emit an external sidecar from the last whole-program inference run ------
(defn- signature-param-type [t shapes]
  (cond
    (= t :double) :double
    (= t :long) :long
    (and (map? t) (some? (get t :struct)) (not (nilable? t)) (some? (get t :type)))
    (let [tag (get t :type)]
      (reduce (fn [found k]
                (if (and (nil? found) (= tag (get (get shapes k) :type))) k found))
              nil (keys shapes)))
    :else nil))
(defn wp-signatures
  "Build a sidecar map from the last whole-program inference run on UNIT.
  Only concrete numeric/record param types and numeric return types are emitted;
  empty entries are omitted."
  [unit]
  (let [last @(:wp-last unit)]
    (if (nil? last)
      {:version 1 :vars {}}
      (let [sound? (:sound? last)
            shapes (or (get @(:config unit) :record-shapes) {})
            spec (if sound? (or (:spec last) {}) {})
            ptypes (if sound? (or (:ptypes last) {}) {})
            rets (reduce (fn [m e]
                           (if (and e (some? (get e :owner)) (some? (get e :ret)))
                             (assoc m (get e :owner) (get e :ret))
                             m))
                         {} (or (:memo last) []))
            vars (reduce (fn [out k]
                           (let [ps (get (get spec k) :params)
                                 pts (get ptypes k)
                                 pout (mapv (fn [i]
                                              (signature-param-type (get pts i nil) shapes))
                                            (range (count ps)))
                                 ret (let [r (get rets k)]
                                       (if (#{:double :long} r) r nil))
                                 has-param? (reduce (fn [hit x] (or hit (some? x))) false pout)]
                             (if (or has-param? (some? ret))
                               (assoc out k
                                      {:arities {(count ps)
                                                 (cond-> {:params pout}
                                                   ret (assoc :ret ret))}})
                               out)))
                         {} (keys spec))]
        {:version 1 :vars vars}))))
(defn wp-signatures-edn
  "The wp-signatures map as an EDN string."
  [unit]
  (pr-str (wp-signatures unit)))

(defn set-vtypes!
  "Install var VALUE types (a map \"ns/name\" -> type): fn vars are :truthy
  (non-nil), def vars carry their inferred init type."
  [unit m] (swap! (:config unit) assoc :vtypes (or m {})))

(defn reset-escapes! [unit] (reset! (:escapes unit) #{}))
(defn collected-escapes [unit] (vec @(:escapes unit)))

(defn check-form
  "Success-type check a single analyzed form (RFC 0006). Returns a vector of
  diagnostics [{:op :argpos :type :msg} ...] for provably-wrong calls; empty
  when nothing is provably wrong. Runs independently of specialization so it is
  usable in normal builds (the decoupled checking path).

  With strict? true, also reports calls to registered user functions whose
  concrete argument types provably make the body throw (opt-in,
  closed-world). user-sig-box accumulates registered defs across forms, so a
  def must precede its call — the same ordering RFC 0005 already assumes."
  ([unit node] (check-form unit node false))
  ([unit node strict?]
   ;; the check IS the inference: one walk that types and emits diagnostics into
   ;; this run's env. The optimization fixpoint runs with checking? false so it
   ;; stays silent. Self-bind the field-type box (this is a standalone entry, not
   ;; only reached under wp-infer!'s binding) so an untagged record field reads its
   ;; inferred type, not :any.
   (binding [*field-type-box* (:field-types unit)]
     (let [env (mk-env unit true strict?)]
       (infer node {} env)
       (vec @(get env :diags))))))

;; A check's :error diagnostics are a compile error. The first one is the
;; message and names the position; the rest are listed under it, so one compile
;; reports every call in the form that can never succeed.
(defn- pos-str [pos]
  (if (and pos (:line pos)) (str (:line pos) ":" (or (:column pos) "?") ": ") ""))

(defn raise-check-errors!
  "Throw the positioned :analyze/type-error for the :error-level entries of
  `diags` (a check-form result), if there are any; else nil."
  [diags]
  (let [errs (filterv (fn [d] (= :error (:level d))) diags)]
    (when (seq errs)
      (let [d (first errs)
            msg (apply str (:msg d)
                       (map (fn [e] (str "\n  also at " (pos-str (:pos e)) (:msg e))) (rest errs)))]
        (throw (ex-info msg (diagnostic-data :analyze/type-error (:pos d)
                                             {:jolt.error/errors
                                              (mapv (fn [e] (select-keys e [:op :argpos :type :msg :pos])) errs)})))))))

(defn infer-body
  "Type `body` under tenv (local-name -> type). Returns [ret-type node' calls],
  where calls is the [[\"ns/name\" [arg-types...]] ...] this body invokes (for
  propagating into callee param types). Also accumulates escapes (read with
  collected-escapes after a full sweep). With self-name/self-key, a recursive
  self-call or fn-level recur in `body` is collected under self-key too, so a
  self-recursive fn's params are constrained by its recursion, not just callers."
  ([unit body tenv] (infer-body unit body tenv nil nil nil))
  ([unit body tenv self-name self-key] (infer-body unit body tenv self-name self-key nil))
  ([unit body tenv self-name self-key self-params]
   ;; self-bind the field-type box so a caller outside wp-infer!'s dynamic extent
   ;; still reads inferred field types (a no-op re-bind when already under one).
   (binding [*field-type-box* (:field-types unit)]
     (let [env (assoc (mk-env unit false false)
                      :self-name self-name :self-key self-key :self-params self-params)
           r (infer body tenv env)]
       [(erase-decl (nth r 0)) (nth r 1) @(get env :calls)]))))

;; --- protocol-method return types -------------------------------------------
;; An impl is emitted as (register-(inline-)method TAG "Proto" "method" (fn ...)).
;; Its fn body's return type is one impl's contribution to the method's return; the
;; join over every impl is the method's return type (monomorphic when all agree).

(defn register-impl-invoke?
  "Recognize a register-inline-method / register-method invoke node whose first
  three args are const strings and whose fn arg is a fn literal. Returns
  [type-name proto method fn-node] or nil. The one shared predicate — the
  backend and both inference paths use it so the checks can't drift."
  [node]
  (let [f (:fn node) a (:args node)]
    (when (and (= :var (:op f)) (= "clojure.core" (:ns f))
               (#{"register-inline-method" "register-method"} (:name f))
               (= 4 (count a)))
      (let [[tc pc mc fc] a]
        (when (and (= :const (:op tc)) (string? (:val tc))
                   (= :const (:op pc)) (string? (:val pc))
                   (= :const (:op mc)) (string? (:val mc))
                   (= :fn (:op fc)))
          [(:val tc) (:val pc) (:val mc) fc])))))

(defn- impl-reg-ret [unit node]
  (when-some [[type-name proto method fnn] (register-impl-invoke? node)]
    (when (seq (get fnn :arities))
      (let [arity (first (get fnn :arities))
            rtype (inline-impl-receiver-type unit type-name (get arity :params))
            tenv (if rtype {(first (get arity :params)) rtype} {})]
        [(str proto "/" method)
         (nth (infer-body unit (get arity :body) tenv) 0)]))))

(defn- walk-pm-rets [unit node acc]
  (let [kr (impl-reg-ret unit node)
        acc (if kr (update acc (nth kr 0) (fn [t] (if t (join t (nth kr 1)) (nth kr 1)))) acc)]
    (reduce-ir-children (fn [a c] (walk-pm-rets unit c a)) acc node)))

(defn collect-pm-rets!
  "Scan the unit's nodes for protocol-method impl registrations and stash each
  method's joined impl-return type (record-shapes must already be installed)."
  [unit nodes]
  ;; walk-pm-rets -> impl-reg-ret reads field types (inline-impl-receiver-type /
  ;; infer-body); self-bind so this public entry is correct off any caller.
  (binding [*field-type-box* (:field-types unit)]
    (reset! (:pm-rets unit) (reduce (fn [acc n] (walk-pm-rets unit n acc)) {} nodes))))

;; --- inline method body receiver typing ------------------------------------
;; A defrecord/deftype inline method body reads its fields via (get this :field).
;; With the receiver param seeded as the record type, those reads resolve to
;; jrec-field-at (bare index) instead of jolt-get. The receiver-typed node is
;; spliced into the register-inline-method's fn arg so the backend emits the
;; fast-path body. See also collect-pm-rets! (return-type inference only).

(defn- inline-impl-receiver-type
  "Given the type-name string from args[0] of register-inline-method (e.g.
  \"Circle\") and the fn's param names, return the record type for seeding
  param 0, or nil if type-name is not a known record (e.g. a host type name
  from extend-type)."
  [unit type-name params]
  (when (and type-name (seq params))
    (let [shapes (get @(:config unit) :record-shapes)
          target (str "->" type-name)
          matches (filterv (fn [[k v]] (.endsWith k target)) shapes)]
      ;; only use suffix match when exactly one shape matches; zero or >1
      ;; is ambiguous (two same-named records in different namespaces) and
      ;; no seeding is safer than wrong seeding
      (when (= 1 (count matches))
        (let [ctor-key (key (first matches))]
          (record-type-from-entry (get shapes ctor-key) ctor-key type-depth shapes))))))

(defn- reinfer-impl-registration
  "The register-(inline-)method invoke `n` with every arity of its fn re-inferred
  under param 0 (the receiver) seeded as the record type, or nil when `n` is no
  such registration or its type name is no known record."
  [unit n]
  (when-some [[type-name _ _ fnn] (register-impl-invoke? n)]
    (when (seq (get fnn :arities))
      (let [rtype (inline-impl-receiver-type unit type-name
                     (get (first (get fnn :arities)) :params))
            env (mk-env unit false false)
            args (:args n)]
        (when rtype
          ;; re-infer every arity with param 0 seeded as record type
          (let [annotated (mapv (fn [arity]
                                  (let [params (get arity :params)
                                        tenv (if (seq params)
                                               {(first params) rtype} {})]
                                    (assoc arity :body
                                           (nth (infer (get arity :body) tenv env) 1))))
                                (get fnn :arities))]
            (assoc n :args (assoc args 3 (assoc fnn :arities annotated)))))))))

(defn reinfer-inline-method-bodies
  "Walk node and re-infer the fn bodies of register-inline-method and
  register-method invocations with param 0 (the receiver) seeded as the
  record type. This lets field reads in inline method bodies emit
  jrec-field-at (bare index) instead of jolt-get + keyword.
  Must be called after record-shapes are installed (set-record-shapes!).
  Skips host type names (no record shape). Returns the node with annotated
  fn bodies spliced into the invoke args."
  [unit node]
  ;; the receiver-type build + body infer read the unit's lean field types, so an
  ;; untagged record field a ctor site fills with a flonum reads :double and unboxes.
  (binding [*field-type-box* (:field-types unit)]
    (let [walk (fn walk [n]
                 (let [r (reinfer-impl-registration unit n)]
                   (if r r (map-ir-children walk n))))]
      (walk node))))

;; count :coerce :double nodes anywhere in a subtree (reduce-ir-children is one
;; level, so walk it). Used to tell whether contagion added a coercion the shared
;; (lean) path leaves out — the clone-worth-emitting signal.
(defn- count-coerce-double [node]
  (letfn [(walk [n]
            (let [self (if (and (= :coerce (get n :op)) (= :double (get n :kind))) 1 0)]
              (+ self (reduce-ir-children (fn [acc c] (+ acc (walk c))) 0 n))))]
    (walk node)))

(defn contagion-specialize-arity
  "Build a contagion-specialized clone of a protocol-method impl's fn `arity` for the
  receiver record `type-name`. Returns [specialized-arity eligible?].

  The receiver (param 0) is seeded as the record type with its :num fields surfaced
  (the unit rich field types, via *field-type-box*), so dbl-arith? contagions a :num field
  read that sits beside a proven :double operand — wrapping it in coerce :double,
  emitted as jolt->fl. That is the same machinery a genuine ^double field
  reaches; contagion is sound because Clojure double contagion makes the result a
  double regardless, so eagerly converting the :num operand is value-identical
  (the same rule dbl-arith? already encodes). A pure-:num expression (no proven :double operand)
  contagions nothing — dbl-arith? requires a :double sibling.

  eligible? is true only when contagion fired a site the shared (lean) path leaves
  generic — more coerce :double nodes than the lean receiver type yields — so a clone
  is emitted exactly when it recovers fl* the shared body lacks. Isolated from the
  shared fixpoint: it reads the rich field types, never the lean, so pm-rets
  and the ordinary impl body stay Option-A lean. Returns [arity false] when the
  receiver isn't a known record (a host type, or no record shape)."
  [unit arity type-name]
  ;; the lean field-types are the default the body infers read; the receiver TYPE is
  ;; built under the rich box so its :num fields surface for dbl-arith? contagion.
  (binding [*field-type-box* (:field-types unit)]
    (let [params (get arity :params)
          body (get arity :body)
          rich-rtype (binding [*field-type-box* (:rich-field-types unit)]
                       (inline-impl-receiver-type unit type-name params))]
      (if (not rich-rtype)
        [arity false false]
        (let [env (mk-env unit false false)
              rich-res (infer body (if (seq params) {(first params) rich-rtype} {}) env)
              rich-body (nth rich-res 1)
              rich-ret (nth rich-res 0)
              lean-rtype (inline-impl-receiver-type unit type-name params)
              lean-body (if lean-rtype
                          (nth (infer body (if (seq params) {(first params) lean-rtype} {}) env) 1)
                          body)]
          (if (> (count-coerce-double rich-body) (count-coerce-double lean-body))
            [(assoc arity :body rich-body) true (= :double rich-ret)]
            [arity false false]))))))

(defn reinfer-def
  "Re-run inference on a stashed :def's fn arity bodies with param types seeded
  (ptmap: param-name -> type), returning the def with annotated bodies. The back
  end emits the result directly (no further passes), so the param-typed lookups
  keep their specialization. Used by the inter-procedural recompile."
  [unit def-node ptmap]
  ;; the walk reads the unit's lean field types for untagged record fields.
  (binding [*field-type-box* (:field-types unit)]
   (let [fnode (get def-node :init)
        env (if (get @(:check-mode unit) :on)
              (mk-env unit true (get @(:check-mode unit) :strict))
              (mk-env unit false false))
        shapes (get env :record-shapes)]
    (if (= :fn (get fnode :op))
        (let [result (assoc def-node :init
                      (assoc fnode :arities
                             (mapv (fn [a]
                                     ;; seed declared record param hints (:phints, name ->
                                     ;; ctor-key) so a record param is typed even with no
                                     ;; inferred caller type — the open-world / cross-ns
                                     ;; case. An inferred type in ptmap wins (it's at least
                                     ;; as precise), so this only fills the gaps.
                                     (let [pt (reduce (fn [m pr]
                                                        (let [nm (nth pr 0)
                                                              e (get shapes (nth pr 1))]
                                                          (if (and e (not (contains? m nm)))
                                                            (assoc m nm (record-type-from-entry e (nth pr 1) type-depth shapes))
                                                            m)))
                                                      ptmap (get a :phints))]
                                       (assoc a :body (nth (infer (get a :body) pt env) 1))))
                                   (get fnode :arities))))]
          (when (get @(:check-mode unit) :on)
            (reset! (:last-diags unit) @(get env :diags)))
          result)
        def-node))))

;; --- whole-program param-type fixpoint --------------------------------------
;; Re-derive each app fn's param types from its call sites under closed world
;; (--opt), so a record type flows across fn boundaries: a ctor's return type
;; reaches a callee param ((check-tree (make-tree d)) -> node is a Node), and a
;; typed vector's element reaches a HOF closure's param (sum-area's reduce sees a
;; Circle). The back end then bare-indexes a field read and devirtualizes a
;; protocol call at those sites. Only single-fixed-arity fns are specialized;
;; anything called in value position (collected-escapes) keeps :any params —
;; its callers aren't all visible, so a concrete seed would be unsound.
(defn param-seeds-for
  "The param-name -> type seed map a top-level def should be reinferred with, or
  nil. Set by wp-infer!, read by run-passes during the final per-def emit."
  [unit k] (get @(:wp-seeds unit) k))

;; numeric refinement of the same fixpoint: params the closed-world join proved
;; are always flonums. Kept SEPARATE from the structural seeds — these don't reinfer
;; (field-read/devirt), they become synthetic ^double nhints (jolt.passes/inject-
;; wp-nhints) so the hint-directed pass unboxes the arithmetic.
(defn param-num-seeds-for
  "The param-name -> :double seed map for a def's hintless flonum params, or nil."
  [unit k] (get @(:wp-num-seeds unit) k))

;; var-key -> {:params [names] :body ir} for each single-fixed-arity fn def.
(defn- wp-specializable [nodes]
  (reduce (fn [m d]
            (let [f (get d :init)]
              (if (jolt.ir/single-fixed-arity-fn-def? d)
                (let [a (first (get f :arities))]
                  (assoc m (str (get d :ns) "/" (get d :name))
                         {:name (get d :name) :params (get a :params) :body (get a :body)}))
                m)))
          {} nodes))

(defn- wp-empty-ptypes [spec ks]
  (reduce (fn [m k] (assoc m k (vec (repeat (count (:params (get spec k))) nil)))) {} ks))

;; join one call's arg types into its (specializable) callee's param slots.
(defn- wp-accum [pt spec calls]
  (reduce (fn [pt2 c]
            (let [callee (nth c 0) args (nth c 1)]
              (if (contains? spec callee)
                (let [cur (get pt2 callee)]
                  (assoc pt2 callee
                         (vec (map-indexed
                                (fn [i t] (if (< i (count args)) (join t (nth args i)) t)) cur))))
                pt2)))
          pt calls))

;; JOLT_NO_WP_MEMO=1 disables the walk skip; the pass then walks every node
;; every pass and folds ctor ops straight into the unit accumulator, i.e. the
;; pre-memo pass. The memoized and unmemoized passes must produce identical
;; seeds/field types, so an A/B of the two over the same program is the
;; equivalence check.
(def ^:private wp-memo-off? (jolt.host/getenv "JOLT_NO_WP_MEMO"))

;; the keys whose current return types a walk can read (its collected call heads),
;; as a stable set.
(defn- wp-call-keys [calls]
  (reduce (fn [s c] (conj s (nth c 0))) (sorted-set) calls))

;; one fixpoint pass over every top-level node: a specializable def is typed
;; under the current param seeds (so a seeded record flows into the calls it
;; makes) and contributes its return type; any other form is typed only to
;; harvest its call sites and escapes. Returns {:rets :ptypes :memo :walked
;; :skipped}, with ptypes recomputed fresh each pass — :any is absorbing, so
;; accumulating across passes would pin a param at :any before its callers'
;; return types are known.
;;
;; A node's walk is a pure function of the node and the ambient inputs it reads:
;; its own param seeds and the return types of the keys its calls name (field
;; types, pm-rets, record shapes and *collect-self-rec?* are fixed for the whole
;; pass). The memo (threaded pass to pass) holds, per node, those inputs and the
;; walk's outputs, so a node whose inputs did not move since its last walk is
;; skipped and contributes the recorded ret/calls/joins/demote — the same values
;; a fresh walk would have produced. The pass therefore emits exactly the
;; all-node pass's outputs; it just stops re-walking the part of the graph the
;; last pass already settled, which is where the Jacobi iteration's redundant
;; work lives (a change reaches one more level of the call graph per pass).
(defn- wp-skippable?
  "Whether a node whose last walk recorded `old` can skip this pass: its seeds and
  every return type its walk read are unchanged since."
  [old seeds rets]
  (and (not wp-memo-off?) old (= seeds (:seeds old))
       (every? (fn [d] (= (get rets d) (get (:vals old) d))) (:deps old))))

;; fold one node's walk outputs (fresh or recorded) into the pass accumulator:
;; its return type under its key `rk` (nil for a non-specializable node) and its
;; calls' arg types into the callees' param slots. `counter` is :walked/:skipped.
(defn- wp-contribute [acc spec rk ret calls counter]
  (-> acc
      (update counter inc)
      (cond-> rk (assoc-in [:rets rk] ret))
      (update :ptypes wp-accum spec calls)))

;; type one node: a specializable def `s` under its param seeds, anything else
;; only to harvest its call sites and escapes. Its ctor-site ops land in `cells`.
(defn- wp-walk-node [unit node s k seeds cells]
  (binding [*wp-node-cells* cells]
    (if s
      (infer-body unit (:body s) (zipmap (:params s) seeds) (:name s) k (:params s))
      (infer-body unit node {}))))

;; the memo entry a fresh walk `r` of a node leaves for the next pass.
(defn- wp-memo-entry [old rets rk seeds r cells owner]
  (let [calls (nth r 2)
        deps (cond-> (into (or (:deps old) (sorted-set)) (wp-call-keys calls))
               rk (conj rk))]
    {:deps deps
     :vals (reduce (fn [m d] (assoc m d (get rets d))) {} deps)
     :seeds seeds :ret (when rk (nth r 0)) :calls calls :owner owner
     :join-ops @(nth cells 0) :demotes @(nth cells 1) :demote-info @(nth cells 2)}))

;; one node's step of wp-pass. ctx is {:unit :spec :ptypes :rets}.
(defn- wp-pass-node [ctx acc i node]
  (let [spec (:spec ctx) rets (:rets ctx)
        k (when (= :def (get node :op)) (str (get node :ns) "/" (get node :name)))
        s (and k (get spec k))
        seeds (when s (get (:ptypes ctx) k))
        rk (when s k)
        old (nth (:memo acc) i)]
    (if (wp-skippable? old seeds rets)
      (wp-contribute acc spec rk (:ret old) (:calls old) :skipped)
      (let [cells (when-not wp-memo-off? [(atom []) (atom []) (atom {})])
            r (wp-walk-node (:unit ctx) node s k seeds cells)
            acc (wp-contribute acc spec rk (nth r 0) (nth r 2) :walked)]
        (if wp-memo-off?
          acc
          (assoc-in acc [:memo i] (wp-memo-entry old rets rk seeds r cells k)))))))

(defn- wp-pass [unit nodes spec ks ptypes rets memo]
  ;; the unmemoized pass writes the unit accumulator as it walks (the pre-memo
  ;; pas), so each pass starts it empty; the memoized pass leaves the accumulator
  ;; alone and wp-replay-ctor-ops! rebuilds it once after convergence.
  (when wp-memo-off?
    (reset! (:wp-field-joins unit) {})
    (reset! (:wp-field-demote unit) #{})
    (reset! (:wp-demote-info unit) {}))
  (let [ctx {:unit unit :spec spec :ptypes ptypes :rets rets}]
    (reduce
      (fn [acc [i node]] (wp-pass-node ctx acc i node))
      {:rets {} :ptypes (wp-empty-ptypes spec ks) :memo memo :walked 0 :skipped 0}
      (map-indexed vector nodes))))

;; install the ctor ops the param fixpoint's last pass recorded for each node.
;; A node's ops are from its last walk; a node the last pass skipped had its
;; inputs unmoved since that walk, so the replay is exactly the accumulator an
;; all-node pass would have left — but folded once, after convergence, instead
;; of once per pass (the passes themselves no longer touch the accumulator, and
;; nothing reads it until the outer field loop does).
(defn- wp-replay-ctor-ops! [unit memo]
  (reset! (:wp-field-joins unit) {})
  (reset! (:wp-field-demote unit) #{})
  (reset! (:wp-demote-info unit) {})
  (doseq [m memo]
    (when m
      (doseq [[vk fields ats _pos] (:join-ops m)]
        (swap! (:wp-field-joins unit) join-ctor-args vk fields ats))
      (doseq [ck (:demotes m)] (swap! (:wp-field-demote unit) conj ck))
      (swap! (:wp-demote-info unit) merge (:demote-info m)))))

;; iterate ptypes/rets to a fixpoint with back-edge collection on or off. Returns
;; [converged? ptypes rets] so the caller can chain one phase into the next.
;; JOLT_WP_TRACE=1 prints one line per fixpoint iteration and field round, so a
;; build's whole-program cost can be read as walk counts rather than guessed.
;; jolt.host/getenv is referenced fully-qualified rather than :refer'd, and is
;; defined in rt.ss so that it resolves here: this def runs as the seed image
;; loads, ahead of loader.ss. See the note on jolt.passes/ir-validate?.
(def ^:private wp-trace? (jolt.host/getenv "JOLT_WP_TRACE"))
;; A Jacobi pass moves one call-graph hop per round, so a chain of N fns needs
;; up to N rounds. The old fixed cap of 16 stopped mid-chain and dropped every
;; seed; scale the cap with the node count (still bounded) and let wp-infer!
;; callers pass a lower one (tests, JOLT_WP_MAX_ROUNDS).
(def ^:dynamic *wp-round-cap* nil)
(defn- wp-round-cap [nodes]
  (if *wp-round-cap* *wp-round-cap* (max 16 (count nodes))))
(defn- wp-iterate [unit nodes spec ks ptypes0 rets0 self-rec?]
  ;; escapes accumulate across this fixpoint's passes. An escape is a static
  ;; property of the program (a var in value position, not a call head), so the
  ;; first (all-node) pass collects every one; a later pass that skips a node
  ;; must not drop the escapes that node's walk would have re-contributed.
  (reset-escapes! unit)
  (loop [iter 0 ptypes ptypes0 rets rets0 memo (vec (repeat (count nodes) nil))]
    (set-rtenv! unit (reduce (fn [m k] (let [v (get rets k)] (if (some? v) (assoc m k v) m))) {} ks))
    (let [pass (binding [*collect-self-rec?* self-rec?]
                 (wp-pass unit nodes spec ks ptypes rets memo))
          escaped (set (collected-escapes unit))
          new-ptypes (reduce (fn [m k]
                               (if (contains? escaped k)
                                 (assoc m k (vec (repeat (count (get m k)) :any))) m))
                             (:ptypes pass) ks)
          new-rets (:rets pass)
          converged? (and (= new-ptypes ptypes) (= new-rets rets))]
      (when wp-trace?
        (println (str "[wp] iter " iter (if self-rec? " main" " prime")
                      " nodes " (count nodes) " walked " (:walked pass) " skipped " (:skipped pass)
                      " specializable " (count ks)
                      (if converged? " converged" ""))))
      (if (or converged? (>= iter (wp-round-cap nodes)))
        [converged? new-ptypes new-rets (:memo pass)]
        (recur (inc iter) new-ptypes new-rets (:memo pass))))))

;; inner param-type fixpoint, run with the lean field types held FIXED by the caller.
;; returns [converged? ptypes]. The outer field-type loop in wp-infer! re-runs this
;; until field types stabilize, so the param fixpoint converges on its own each round
;; (folding field types into the SAME loop produced a ptypes<->rets 2-cycle).
;;
;; Two phases. PRIMING runs to a fixpoint with self-recursive back edges withheld,
;; so every fn is typed from its EXTERNAL callers (and their return types, which need
;; a round of their own to settle) alone. The MAIN phase then iterates the full
;; constraint set from that estimate. Both phases are needed: withholding for a single
;; pass isn't enough, because a callee's return type isn't known until the pass after
;; the one that inferred it.
;;
;; Priming makes this an OPTIMISTIC fixpoint, and it is sound for the usual reason:
;; a result is accepted only when the MAIN phase reproduces it, i.e. the recursive
;; argument types computed UNDER the assumed param types are within them. External
;; call sites are collected in both phases, so they anchor the induction over the call
;; tree and every value actually reaching the param is covered. Without priming, a
;; recursion whose argument is computed from the param (a tree walker recurring on a
;; child field) reads :any on pass 1 and, :any being absorbing, is pinned there.
(defn- wp-param-fixpoint [unit nodes spec ks]
  (let [primed (wp-iterate unit nodes spec ks (wp-empty-ptypes spec ks) {} false)
        main (wp-iterate unit nodes spec ks (nth primed 1) (nth primed 2) true)]
    [(nth main 0) (nth main 1) (nth main 3)]))

(defn- wp-pick-seeds
  "def-key -> {param-name -> type} for each specializable def's params whose
  converged type satisfies keep?."
  [spec ks seed-ptypes keep?]
  (reduce (fn [m k]
            (let [s (get spec k)
                  pm (reduce (fn [pm pr]
                               (let [nm (nth pr 0) t (nth pr 1)]
                                 (if (and t (keep? t)) (assoc pm nm t) pm)))
                             {} (map vector (:params s) (get seed-ptypes k)))]
              (if (seq pm) (assoc m k pm) m)))
          {} ks))

;; One round of wp-infer!'s outer field-type loop: run the (converging) param
;; fixpoint with `ftypes` installed as the lean field types, then derive the field
;; types from the converged pass's ctor-site joins. Returns {:param-converged?
;; :ft-stable? :sound? :ptypes :ftypes :rich-ftypes :memo :demote-info}.
(defn- wp-field-round [unit nodes spec ks ftypes]
  (reset! (:field-types unit) ftypes)
  (let [[param-converged? new-ptypes ctor-memo] (wp-param-fixpoint unit nodes spec ks)
        _ (when-not wp-memo-off? (wp-replay-ctor-ops! unit ctor-memo))
        escaped (set (collected-escapes unit))
        new-ftypes (derive-field-types unit @(:wp-field-joins unit) @(:wp-field-demote unit) escaped shallow-field-type)
        new-rich-ftypes (derive-field-types unit @(:wp-field-joins unit) @(:wp-field-demote unit) escaped shallow-field-type-rich)
        ft-stable? (= new-ftypes ftypes)]
    {:param-converged? param-converged? :ft-stable? ft-stable?
     :sound? (and param-converged? ft-stable?)
     :ptypes new-ptypes :ftypes new-ftypes :rich-ftypes new-rich-ftypes
     :memo ctor-memo :demote-info @(:wp-demote-info unit)}))

;; Install the outcome of the last field round on the unit; answers sound?.
(defn- wp-install-result! [unit nodes spec ks round]
  (let [sound? (:sound? round)
        new-ptypes (:ptypes round)
        seed-ptypes (if sound?
                      new-ptypes
                      (reduce (fn [m k] (assoc m k (vec (repeat (count (get m k)) :any))))
                              new-ptypes ks))]
    (reset! (:field-types unit) (if sound? (:ftypes round) {}))
    (reset! (:rich-field-types unit) (if sound? (:rich-ftypes round) {}))
    ;; re-derive the protocol-method return types now that field types
    ;; are known: an impl body that reads a field unboxes once the field
    ;; proves :double, so its joined return (the callers' pm-ret)
    ;; tightens from :any/:num to :double — that's what unboxes the caller.
    (when sound? (collect-pm-rets! unit nodes))
    ;; build both seed maps from the same converged ptypes: the
    ;; structural one (struct/vec, drives reinfer-def's field-read/
    ;; devirt) excludes :double; the numeric one keeps only :double.
    ;; A NILABLE record param is kept, and carries its :nilable flag all
    ;; the way through: its layout is proven, so field reads bare-index
    ;; via the nil-safe jrec-field-at (no keyword hash, no generic
    ;; dispatch) while a nil receiver still falls back to jolt-get. This
    ;; is the recursive-descent shape — a walker fed both a proven record
    ;; and its own nilable child field joins to record-or-nil, which is
    ;; exactly what a tree walk looks like. Nothing downstream may treat
    ;; it as non-nil: the direct accessor, some?/nil? folding, and devirt
    ;; all gate on (not (nilable? t)).
    (reset! (:wp-seeds unit) (wp-pick-seeds spec ks seed-ptypes (fn [t] (and (not= t :any) (not= t :double)))))
    (reset! (:wp-num-seeds unit) (wp-pick-seeds spec ks seed-ptypes (fn [t] (= t :double))))
    sound?))

(defn wp-infer!
  "Run the closed-world param-type fixpoint over the unit's analyzed top-level
  nodes and stash the resulting per-def seed maps (read via param-seeds-for).
  record-shapes / protocol-methods must already be installed. Idempotent — resets
  the seed box; called once per build before per-form emit. Optional opts:
  :max-rounds overrides the fixpoint cap (tests / JOLT_WP_MAX_ROUNDS)."
  ([unit nodes] (wp-infer! unit nodes nil))
  ([unit nodes opts]
  ;; the walk reads the unit's lean field types (reset per round below) for untagged
  ;; record fields; the box is the atom, so a reset each round is seen by the reads.
  (binding [*field-type-box* (:field-types unit)
            *wp-round-cap* (when opts (get opts :max-rounds))]
   (collect-pm-rets! unit nodes)
   (let [spec (wp-specializable nodes)
        ks (keys spec)]
    (try
      (reset! (:collecting-fields? unit) true)
      ;; OUTER loop over field types: run the (converging) param fixpoint with the
      ;; current field types installed, derive field types from the converged pass's
      ;; ctor-site joins, repeat until field types stabilize. Separating the loops
      ;; keeps the param fixpoint monotone (record-type-from-entry sees a fixed
      ;; lean field types each round); field types converge in ~2 rounds because a
      ;; record's ctor-arg join depends on the record TAG (intrinsic) not on field
      ;; types. Only when BOTH the param fixpoint AND field types have converged do we
      ;; trust the result — otherwise we widen every param to :any and drop field
      ;; types (a pre-fixpoint is more specific than the truth, so unsound to seed).
      (loop [ft-iter 0 ftypes {}]
        (let [round (wp-field-round unit nodes spec ks ftypes)]
          (when wp-trace?
            (println (str "[wp] field round " ft-iter " params-converged? " (:param-converged? round)
                          " fields-stable? " (:ft-stable? round) " field-types " (count (:ftypes round)))))
          (if (or (:sound? round) (>= ft-iter 8))
            (let [sound? (wp-install-result! unit nodes spec ks round)]
              (reset! (:wp-last unit)
                      {:sound? sound?
                       :param-converged? (:param-converged? round)
                       :ft-stable? (:ft-stable? round)
                       :ptypes (:ptypes round)
                       :ftypes (:ftypes round)
                       :memo (:memo round)
                       :escaped (set (collected-escapes unit))
                       :demote-info (:demote-info round)
                       :spec spec
                       :namespaces (set (map (fn [n] (get n :ns)) nodes))
                       :field-types (if sound? (:ftypes round) {})})
              sound?)
            (recur (inc ft-iter) (:ftypes round)))))
      (finally (reset! (:collecting-fields? unit) false)))))))

(defn wp-converged?
  "Whether the last whole-program inference on UNIT converged with trusted seeds.
  False when the last run hit its round cap and dropped every seed/field type."
  [unit]
  (boolean (:sound? @(:wp-last unit))))

;; --- why a slot stayed :any ------------------------------------------------
;; wp-infer! leaves its last round's seeds, call sites (owner/type/position),
;; ctor-site joins and demotion notes on the unit for wp-explain. The report is
;; built on demand, so ordinary compiles pay only for keeping those records.
(defn- wp-pos-str [pos]
  (if (and (map? pos) (some? (:line pos)))
    (str (or (:file pos) "<source>") ":" (:line pos) ":" (or (:column pos) 0))
    "<unknown position>"))
(defn- wp-type-str [t]
  (if (nil? t) "unknown" (str t)))
(defn- wp-fqn-ns [fqn]
  (let [i (.indexOf ^String fqn "/")]
    (if (>= i 0) (.substring ^String fqn 0 i) fqn)))
(defn- wp-site-lines [sites]
  (mapv (fn [s]
          (str "- " (:owner s) " at " (wp-pos-str (:pos s))
               (if (some? (:index s)) (str " arg " (inc (:index s))) "")
               " passes " (wp-type-str (:type s))))
        sites))
(defn- wp-call-sites
  [memo k]
  (reduce
    (fn [acc m]
      (if (nil? m)
        acc
        (reduce
          (fn [acc c]
            (if (= (nth c 0) k)
              (let [args (nth c 1)
                    pos (get c 2 nil)
                    owner (or (get m :owner) "<top-level>")]
                (reduce
                  (fn [acc i]
                    (conj acc {:index i :type (nth args i nil) :pos pos :owner owner}))
                  acc (range (count args))))
              acc))
          acc (or (get m :calls) []))))
    [] memo))
(defn- wp-field-sites
  [memo ctor-key field-idx]
  (reduce
    (fn [acc m]
      (if (nil? m)
        acc
        (reduce
          (fn [acc op]
            (let [ats (nth op 2)]
              (if (and (= (nth op 0) ctor-key) (< field-idx (count ats)))
                (conj acc {:type (nth ats field-idx nil) :pos (get op 3 nil)
                           :owner (or (get m :owner) "<top-level>")})
                acc)))
          acc (or (get m :join-ops) []))))
    [] memo))
(defn- wp-param-reasons [last k _i t sites]
  (let [types (distinct (map (fn [s] (:type s)) sites))
        any? (boolean (some (fn [x] (or (nil? x) (= x :any))) types))
        concrete (filter (fn [x] (and (some? x) (not= x :any))) types)]
    (cond
      (not (:sound? last))
      [(str "whole-program fixpoint did not converge (params=" (:param-converged? last)
            ", fields=" (:ft-stable? last) "); no seeds are trusted")]
      (contains? (:escaped last) k)
      ["the fn escapes (used as a value, not only called); its callers are unknown"]
      (empty? sites)
      ["no call site provides a type for this parameter"]
      (> (count concrete) 1)
      (concat [(str "conflicting call-site types" (if any? " (and an untyped value):" ":"))]
              (wp-site-lines sites))
      any?
      (concat ["an untyped value reaches the parameter:"]
              (wp-site-lines (filter (fn [s] (let [ty (:type s)] (or (nil? ty) (= ty :any)))) sites)))
      :else
      [(str "joined type " (wp-type-str t) " produced no seed")])))
(defn- wp-field-reasons [last unit ctor-key field-idx sites]
  (let [types (distinct (map (fn [s] (:type s)) sites))
        any? (boolean (some (fn [x] (or (nil? x) (= x :any))) types))
        concrete (filter (fn [x] (and (some? x) (not= x :any))) types)
        demoted (get (:demote-info last) ctor-key)]
    (cond
      (not (:sound? last))
      ["whole-program fixpoint did not converge; field types were dropped"]
      (contains? (:escaped last) ctor-key)
      ["record constructor escapes (used as a value); field types were dropped"]
      (some? demoted)
      [(str "field inference was demoted by " (:reason demoted)
            " at " (wp-pos-str (:pos demoted)) ". "
            "The record may be written through an untyped map.")]
      (empty? sites)
      ["no constructor sites in the program"]
      (> (count concrete) 1)
      (concat [(str "conflicting constructor-site arg types" (if any? " (and an untyped value):" ":"))]
              (wp-site-lines sites))
      any?
      (concat ["an untyped value reaches the field from:"] (wp-site-lines sites))
      :else
      (let [j (reduce (fn [a x] (join a x)) (first concrete) (rest concrete))]
        [(str "joined ctor-site type " (wp-type-str j)
              " is not kept in shallow field types (only :double, records and nilable concrete types are)")]))))

(defn wp-explain
  "Return a human-readable report of the last whole-program inference run on
  UNIT: seeded params and record fields, plus why each unseeded slot stayed
  :any (escaping fn/constructor, conflicting call sites with positions, a
  demoted constructor, no call sites, or a fixpoint that did not converge).
  Returns nil before wp-infer! has run."
  [unit]
  (when-let [last @(:wp-last unit)]
    (let [spec (or (:spec last) {})
          ftypes (or (:field-types last) {})
          memo (or (:memo last) [])
          shapes0 (or (get @(:config unit) :record-shapes) {})
          program-ns (or (:namespaces last) #{})
          used-ctors (reduce
                       (fn [acc m]
                         (if (nil? m)
                           acc
                           (reduce (fn [acc op] (conj acc (nth op 0)))
                                   acc (or (get m :join-ops) []))))
                       (into (set (keys (:demote-info last))) (:escaped last))
                       memo)
          record-shape? (fn [k]
                          (or (contains? program-ns (wp-fqn-ns k))
                              (contains? used-ctors k)))
          shapes (reduce-kv (fn [m k v] (if (record-shape? k) (assoc m k v) m))
                            {} shapes0)
          head (str "whole-program inference explain:\n"
                    "  converged: " (:sound? last)
                    " (params=" (:param-converged? last)
                    ", fields=" (:ft-stable? last) ")\n")
          lines (atom [head])]
      (swap! lines into
             (mapcat
               (fn [k]
                 (let [s (get spec k)
                       params (get s :params)
                       pv (get (:ptypes last) k)]
                   (mapcat
                     (fn [i]
                       (let [nm (nth params i)
                             t (get pv i nil)
                             seeded-t (or (get (get @(:wp-seeds unit) k) nm)
                                          (get (get @(:wp-num-seeds unit) k) nm))
                             seeded? (some? seeded-t)
                             sites (filter (fn [x] (= (:index x) i)) (wp-call-sites memo k))
                             base [(str "  def " k "\n    param " nm ": "
                                        (if seeded?
                                          (str (wp-type-str seeded-t) " (seeded)")
                                          ":any (no seed)")
                                        "\n")]]
                         (if seeded?
                           base
                           (into base
                                 (map (fn [r] (str "      " r "\n"))
                                      (wp-param-reasons last k i t sites))))))
                     (range (count params)))))
               (keys spec)))
      (swap! lines into
             (mapcat
               (fn [ctor-key]
                 (let [fields (get (get shapes ctor-key) :fields)
                       fmap (get ftypes ctor-key)]
                   (mapcat
                     (fn [i]
                       (let [fw (nth fields i)
                             t (get fmap fw nil)
                             sites (wp-field-sites memo ctor-key i)]
                         (if (and (some? t) (not= t :any))
                           [(str "  record " ctor-key "\n    field " fw ": "
                                 (wp-type-str t) " (inferred)\n")]
                           (into [(str "  record " ctor-key "\n    field " fw
                                        ": :any / no field type\n")]
                                 (map (fn [r] (str "      " r "\n"))
                                      (wp-field-reasons last unit ctor-key i sites))))))
                     (range (count fields)))))
               (keys shapes)))
      (reduce (fn [s line] (str s line)) "" @lines))))

;; Piggyback checking (jolt audit). In direct-link mode infer-top already runs
;; one inference pass for specialization; turning checking? on during it makes
;; the success checker nearly free there (no extra traversal — just the
;; per-call error-domain predicates). The back end sets the mode before
;; run-passes and reads take-diags! after. It checks the POST-optimization IR,
;; which matches what the optimized program actually evaluates (scalar-replace
;; only drops provably-pure code, an accepted opt-mode divergence).
(defn set-check-mode!
  "Enable/disable checking during the next run-passes inference (direct-link)."
  [unit on strict?] (reset! (:check-mode unit) {:on (if on true false) :strict (if strict? true false)}))
(defn take-diags!
  "Diagnostics accumulated by the last checking run-passes; clears the buffer."
  [unit] (let [d @(:last-diags unit)] (reset! (:last-diags unit) []) d))

(defn run-inference
  "Type-infer the optimized node (the inference walk specializes struct-safe
  lookups). When check mode is on (set-check-mode!), the same walk also emits
  success-type diagnostics, stashed for take-diags! to drain afterward. Pulled
  out of run-passes so the checking state stays private to this namespace."
  [unit opt]
  ;; the walk reads the unit's lean field types for untagged record fields.
  (binding [*field-type-box* (:field-types unit)]
    (if (get @(:check-mode unit) :on)
      (let [env (mk-env unit true (get @(:check-mode unit) :strict))
            r (infer-top opt env)]
        (reset! (:last-diags unit) @(get env :diags))
        r)
      (infer-top opt (mk-env unit false false)))))
