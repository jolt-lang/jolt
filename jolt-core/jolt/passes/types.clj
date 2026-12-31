(ns jolt.passes.types
  "Collection-type inference and success-type checking (RFC 0006).
  A forward, never-fails soft-typing pass (lattice top = :any) with constrained
  polymorphic summaries for local and closed-world direct calls
  (jolt.passes.types.summary). It types expressions and reuses the same walk as
  a loose success checker. The driver that propagates param types across the whole
  program is jolt.passes.types.whole. Weakly coupled to the IR-rewriting passes —
  shares the const-shape predicates (jolt.passes.fold)."
  (:require [jolt.ir :refer [once-captures reduce-ir-children map-ir-children coerce-node thread-bindings letrec?
                              assoc-ir ann-ir keep-mapped keep-bindings keep-pair]]
            [jolt.host :refer [inline-enabled? protocol-method-var? form-sym? form-list? form-vec?
                               form-map? form-set?]]
            [jolt.analyzer.diagnostics :refer [diagnostic-data]]
            [jolt.op-registry :as op-registry]
            [jolt.passes.fold :refer [const-fold scalar-const? kw-callee? get-callee?]]
            [jolt.passes.loop-vars :refer [settle]]
            [jolt.passes.outcomes :refer [bind unbind branches both either answered is-of]]
            [jolt.passes.types.annotations :refer [annotate-numeric-read str-prim-op]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.check :refer
             [check-invoke check-callee register-user-fn!]]
            [jolt.passes.types.lattice :refer
             [mk-vec mk-set mk-map mk-seq
              join-t join type-depth cap sfields struct-safe? field-type
              kinds-of from-kinds within-kinds? number-t? restrict
              boolean-t char-t symbol-t map-t fn-t object-t
              mark-struct num-ret-fns vector-ret-fns nilable? bottom?
              interop-ret-type decl decl-of erase-decl]]
            [jolt.passes.types.signatures :refer [signature core-fn core answer items-of cast-names callable]]
            [jolt.passes.types.colls :refer [edited]]
            [jolt.passes.types.records :refer
             [*field-type-box* record-type-from-entry record-t? map->-self-for-record?]]
            [jolt.passes.types.fields :refer [call-writes new-writes method-writes every-record]]
            [jolt.passes.types.program :refer [var-key dl-call-mark]]
            [jolt.passes.types.params :refer [rebound-params param-types arity-ret nhint-seeded-doubles]]
            [jolt.passes.types.impls :refer [method-impls register-impl-invoke?]]
            [jolt.passes.types.narrow :refer [class-on pure-node? refined]]
            [jolt.passes.types.constraint :as c]
            [jolt.passes.types.summary :as summary]))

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
;;   :pm-rets          "Proto/method"->arg count->join of its impls' return types, so a protocol-
;;                     method call types as that record when every impl returns the same
;;                     one (monomorphic). A disagreeing impl widens it to :any.
;;   :wp-seeds         per-def structural param seeds param-seeds-for reads.
;;   :wp-num-seeds     per-def :double param seeds param-num-seeds-for reads.
(defn new-unit
  "A fresh compilation-unit context (see the block comment above). The back end
  creates one per compilation and threads it through the pass API."
  []
  {:config (atom {:rtenv {} :vtypes {} :record-shapes {} :protocol-methods {}})
   :escapes (atom #{})
   :user-sigs (atom {})
   ;; var-key -> constrained summary of a closed-world fn def (wp-solve!)
   :fn-summaries (atom {})
   :last-diags (atom [])
   :check-mode (atom {:on false :strict false})
   :pm-rets (atom {})
   :wp-seeds (atom {})
   :wp-num-seeds (atom {})
   ;; whether the last wp-infer!/wp-explain! fixpoint converged (nil: none ran)
   :wp-converged? (atom nil)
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
;; :linked? is that a call will reach the fn its type was read from. In a build with
;; --no-direct-link a var can be given another, and the type is a claim, which an fl op
;; takes through a cast (flonum-read, cast-claims).
(defn- mk-env [unit checking? strict?]
  (let [c @(:config unit)]
    {:rtenv (get c :rtenv) :vtypes (get c :vtypes)
     :record-shapes (get c :record-shapes) :protocol-methods (get c :protocol-methods)
     :cstate (c/new-state)
     :checking? checking? :strict? strict? :linked? (inline-enabled? nil)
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
(defn- clone-double-ret? [unit [type-tag proto method]]
  (contains? @(:clone-double-ret unit) (str type-tag "|" proto "|" method)))

;; Predicate folding lives in jolt.passes.types.narrow; the host's run-infer gate
;; still reaches pred-on by name in this namespace.
(def ^:private pred-on jolt.passes.types.narrow/pred-on)

;; defined after infer but referenced from it (the rest of the checker lives in
;; jolt.passes.types.check, required above)
(declare isolated-diag-count)
(declare inline-impl-receiver-type)

;; M's entry for fnode's var, or nil. A source load checks each form on a unit
;; of its own, where these tables are empty: the key, a fresh string per call
;; node, is built only for a table that has entries.
(defn- var-entry [m fnode]
  (when (and m (pos? (count m))) (get m (var-key fnode))))
;; the summary a direct call to a local fn or a summarized def's var instantiates
(defn- callee-summary [tenv env fnode]
  (case (get fnode :op)
    :local (:fn-scheme (get tenv (get fnode :name)))
    :var (var-entry @(:fn-summaries (:unit env)) fnode)
    nil))
;; The protocol-method registry entry for a call through fnode's var, or nil.
;; The registry records what defprotocol declared, but the var can since have
;; been redefined -- a defmulti or defn over the name, or a fresh var after
;; ns-unmap -- and a call through it is then no protocol call at all.
(defn- protocol-method-of [env fnode]
  (let [pm (var-entry (get env :protocol-methods) fnode)]
    (when (and pm (some? (protocol-method-var? nil (get fnode :ns) (get fnode :name))))
      pm)))

;; a protocol-method call of N args types as its impls' joined return
;; (monomorphic): so (:ray (scatter m ..)) reads off a Ray. nil when unknown.
(defn- protocol-ret-type [fnode n env]
  (let [pm (protocol-method-of env fnode)
        pmr (when pm (get (get @(:pm-rets (:unit env)) (str (nth pm 0) "/" (nth pm 1))) n))]
    (when (and pmr (not= pmr :any)) pmr)))

;; What a call through a var answers: a record, what the fixpoint estimated of a user
;; fn or a protocol method, else what a library fn's signature says.
(defn- var-call-ret-type [c ats env]
  (let [fnode (:fnode c) n (:n c)
        shapes (get env :record-shapes)
        rs (var-entry shapes fnode)
        r (when-not rs (var-entry (get env :rtenv) fnode))]
    (cond
      ;; record ctor -> struct of declared shape; :shape
      ;; is the DECLARED field order the back end indexes by, :type
      ;; the record tag (devirt), and field types come from the
      ;; declared hints so nested records stay typed
      rs (record-type-from-entry rs (var-key fnode) type-depth shapes)
      r r
      :else (or (protocol-ret-type fnode n env)
                (edited (:cn c) (:args c) ats)
                (if-let [sig (:sig c)] (answer sig ats) :any)))))

;; Is NODE the local a fn literal's own name binds, in the def being typed for the
;; whole-program fixpoint? It names the same fn as the def's var does. A def that
;; rebinds that name is not typed (program/untyped-reason), so the name alone says so.
(defn- own-name? [node env]
  (and (= :local (get node :op)) (some? (get env :own-name))
       (= (get node :name) (get env :own-name))))

(defn- call-ret-type [c ats env]
  (let [fnode (:fnode c) op (get fnode :op)]
    (cond
      (= op :var) (var-call-ret-type c ats env)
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
      (and (get env :own-key) (own-name? fnode env))
      (let [r (get (get env :rtenv) (get env :own-key))] (if r r :any))
      :else :any)))


(declare infer)

;; infer (and infer-fn-seeded) return a [type node' facts] tuple — the result type,
;; the rewritten subtree, and what running it to its answer says of the locals it
;; mentions (jolt.passes.outcomes), nil or left out for nothing. A bare (nth r 0) or
;; (nth r 1) transposes silently and still type-checks, so name the projections; the
;; call-pattern code below is dense in them.
(defn- ty [r] (nth r 0))
(defn- nd [r] (nth r 1))
(defn- fs [r] (nth r 2 nil))

;; Every arm rebuilds its node through jolt.ir's assoc-ir (child slots, compared
;; by identity) and ann-ir (annotations, compared by value), so an arm whose
;; children all came back unchanged returns the node it was given (`make
;; iridentity`); nds is the child vector of results RS, ORIG when none changed.
(defn- nds [orig rs] (keep-mapped orig rs nd))

;; T, the type of an expression that evaluates RS first, unless one of those never
;; answers (lattice bottom?): then neither does the expression.
(defn- after [rs t]
  (let [n (count rs)]
    (loop [i 0]
      (cond (= i n) t
            (bottom? (ty (nth rs i))) (ty (nth rs i))
            :else (recur (inc i))))))
;; What FACTS and, by answering, each of RS say, up to one that never does. Two that
;; cannot both hold belong to code that always throws, where the first will do.
(defn- said
  ([rs] (said nil rs))
  ([facts rs]
   (let [n (count rs)]
     (loop [i 0 facts facts]
       (if (= i n)
         facts
         (let [r (nth rs i) f (fs r)
               facts (cond (nil? f) facts (nil? facts) f :else (or (both facts f) facts))]
           (if (bottom? (ty r)) facts (recur (inc i) facts))))))))
;; FACTS where the names NMS have gone out of scope
(defn- outside-of [facts nms] (if (empty? facts) facts (reduce dissoc facts nms)))
;; TENV for what runs once R has answered
(defn- learned [tenv r env]
  (let [f (fs r)]
    (if (nil? f) tenv (or (refined tenv f (get env :record-shapes)) tenv))))
;; NODES, each inferred by F, all evaluated before what they are parts of. A walk whose
;; node nobody compiles (check-form) types each knowing what those before it said, since
;; the whole throws whichever goes first. Specialized code must not count on the order.
(defn- infer-parts [f nodes tenv env]
  (if-not (get env :report-only?)
    (mapv (fn [n] (f n tenv env)) nodes)
    (loop [i 0 te tenv rs []]
      (if (< i (count nodes))
        (let [r (f (nth nodes i) te env)] (recur (inc i) (learned te r env) (conj rs r)))
        rs))))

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
;; a call or recur whose collection *collect-self-rec?* decides: the whole-program
;; fixpoint keeps such a walk's result only under the same flag (wp-memo-entry)
(defn- note-self-sensitive! [env]
  (when-let [a (get env :self-sensitive)] (reset! a true)))

;; Arg types for a self-recursive call. A same-position pass-through of the
;; enclosing param (arg i is the bare param i, which nothing in the body rebinds:
;; SELF-PARAMS has nil for one that something does) contributes nil — the join identity —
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
;; proven number (any numeric type, or an integer literal — all coercible to
;; double) and at least one operand is a proven flonum — so (* x 2) with x:double
;; is :double, and (* x y) with x:double y:num is :double (y coerced at emission).
;; A bare (* a b) with both :num stays :num (no flonum proof, no fl-op).
;; A ^long-hinted local is cast to a long at the use, whatever it holds
;; (jolt.passes.numeric dcast-args), so it is no flonum operand here.
(defn- dbl-arith? [ats argnodes]
  ;; every operand numeric (or an int literal), and one a double: one pass,
  ;; called on every arithmetic node the checker types
  (let [n (count ats)]
    (loop [i 0 dbl? false]
      (if (< i n)
        (let [t (nth ats i) d? (= :double t)]
          (if (and (or d? (= :num t) (int-lit-node? (nth argnodes i)) (number-t? t))
                   (not= :long (get (nth argnodes i) :dcast)))
            (recur (inc i) (or dbl? d?))
            false))
        dbl?))))
;; Whatever number the others are, an op of two or more operands answers a flonum when
;; one of them is, so (* x 1.5) is :double where nothing is known of x.
(defn- dbl-beside? [ats argnodes]
  (let [n (count ats)]
    (and (> n 1)
         (loop [i 0]
           (cond (= i n) false
                 (and (= :double (nth ats i)) (not= :long (get (nth argnodes i) :dcast))) true
                 :else (recur (inc i)))))))

;; HOFs that apply their fn arg to the ELEMENTS of a collection. :epos is which
;; param of the fn receives an element. reduce is
;; handled separately (its arity changes the coll position, and its closure
;; also takes an accumulator).
(def ^:private hof-table op-registry/hof-table)

(declare infer-fn-seeded)

;; --- :invoke call patterns ---------------------------------------------------
;; infer's :invoke arm splits the callee/args once, then dispatches by callee
;; shape to one of these. Each returns [type node']; all recurse through `infer`.

(def ^:private true-t (from-kinds (k/mask :true)))
(def ^:private false-t (from-kinds (k/mask :false)))
(def ^:private non-nil (k/without k/all k/nil-kind))
(def ^:private reduced-kind (k/mask :object))
(defn- const-type [v]
  (cond (number? v) (if (double? v) :double :num)   ; a flonum literal is :double
        (string? v) :str
        (keyword? v) :kw
        (nil? v) :nil        ; a record|nil branch types as a nilable record
        (boolean? v) (if v true-t false-t)
        (char? v) char-t
        :else :truthy))

(defn- infer-pred-fold
  "A type predicate over an arg whose type PROVES the answer answers just that, and
  over a side-effect-free one folds to it — eliminating the call, and (once
  const-fold runs after inference) collapsing any `if` it gates."
  [c tenv env]
  (let [node (:node c) args (:args c)
        class (when (= "instance-check" (:cn c)) (nth args 0))
        cr (when class (infer class tenv env))
        ar (infer (peek args) tenv env)
        rs (if cr [cr ar] [ar])
        v (if class (class-on class (ty ar) (get env :record-shapes)) (pred-on (:cn c) (ty ar)))]
    (if (and (some? v) (pure-node? (nd ar)))
      [(const-type v) {:op :const :val v}]
      [(after rs (if (some? v) (const-type v) boolean-t)) (assoc-ir node :args (nds args rs)) (said rs)])))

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
      [true-t {:op :const :val true}]
      [boolean-t node (said ars)])))

;; What the vars of a loop and the accumulator of a reduce closure settle at
;; (loop-vars/settle), and what a walk of their bodies leaves in env as it goes.
(def ^:private types-lattice
  {:join join :top :any :logs [:diags :calls :field-writes]})

;; Inits bind in order, as let's do: a later init sees the earlier loop var at its
;; init type. The vars shadow any same-named outer local: a loop that rebinds a
;; record-typed p must not keep the outer type (a bare slot read would miscompile).
;; A loop answers what its body does: a recur answers nothing (infer-recur), so that
;; is what its exits answer.
(defn- infer-loop [node tenv env]
  (let [binds (get node :bindings)
        names (mapv (fn [b] (nth b 0)) binds)
        [inits scope] (loop [i 0 te tenv acc []]
                        (if (< i (count binds))
                          (let [[nm init] (nth binds i) r (infer init te env)]
                            (recur (inc i) (bind (assoc (learned te r env) nm (ty r)) nm init) (conj acc r)))
                          [acc (reduce dissoc te names)]))
        walk (fn [types env]
               (let [recurs (atom [])
                     r (infer (get node :body) (unbind (into scope (map vector names types)) names)
                              (assoc env :in-loop? true :loop-recurs recurs))]
                 [[(ty r) (fs r)] (nd r) @recurs]))
        [_ [t facts] body] (settle types-lattice node (mapv ty inits) [scope] env walk)]
    [(after inits t)
     (assoc-ir node
               :bindings (keep-bindings binds (mapv (fn [nm r] [nm (nd r)]) names inits))
               :body body)
     (outside-of (said (conj inits [t body facts])) names)]))

;; The kinds of value that hold nothing under a keyword, so a lookup of one in them
;; answers what it does for a key that is not there.
(def ^:private keyless (k/without k/all k/keyed))

(defn- lookup-type
  "What reading KEY, a keyword, off an M of type T answers: (KEY m), or (KEY m d) for
  a D of type DT when DT is not nil."
  [t key dt]
  (let [none? (within-kinds? t keyless)
        ft (if none? :nil (field-type t key))]
    (cond
      (nil? dt) ft
      none? dt
      (nilable? t) (join ft dt)
      ;; a record has every field it lists, and a map a key whose value is never nil
      (contains? (sfields t) key)
      (if (or (some? (get t :shape)) (not (k/overlap? (kinds-of ft) k/nil-kind))) ft (join ft dt))
      (get t :closed) dt
      :else (join ft dt))))

;; NODE, of type RT, marked for the numeric pass when it is a flonum. That pass hands it
;; to an fl op as it is, so not where the type is a claim (mk-env :linked?).
(defn- flonum-read [node rt env] (if (get env :linked?) (annotate-numeric-read node rt) node))

(defn- infer-lookup
  "(:k m), (get m :k) and either with a default: the result is m's field type, and if m
  is a struct the subject is tagged so the back end drops the guard — this types
  nested access end to end (RFC 0005)."
  [node key tenv env]
  (let [args (get node :args) kw-head? (kw-callee? (get node :fn))
        rs (infer-parts infer args tenv env)
        mr (nth rs 0) mt (ty mr)
        dr (nth rs (if kw-head? 1 2) nil)
        rt (lookup-type mt key (when dr (ty dr)))
        subject (if (struct-safe? mt) (mark-struct (nd mr) mt) (nd mr))
        node' (assoc-ir node :args (keep-mapped args (assoc (mapv nd rs) 0 subject)))]
    ;; a flonum field read is a :double operand for the numeric pass (fl-ops); the
    ;; lookup itself still emits as a keyword/jrec-field-at read, this only feeds
    ;; its kind up so (* (:x v) (:x v)) over a ^double-fielded record unboxes.
    ;; A nilable flonum read carries :num-nilable too: the numeric pass propagates
    ;; it as maybe-double and only unboxes after a non-nil guard narrows it.
    [(after rs rt) (flonum-read node' rt env) (said rs)]))

;; success-type check of a call's arguments, whose types the walk just gave (jolt
;; audit), against the domains of the fn it names.
(defn- check-args! [c ats tenv env]
  (when (and (get env :checking?) (:sig c)) (check-invoke c ats tenv env)))
;; What a call of C says by answering, RS being its callee and arguments: the callee is a
;; function, and each argument of a kind it takes, going by the signature of a library fn
;; or SM, the summary of the program's own.
(defn- call-says [c sm rs tenv]
  (let [sig (or (:sig c) sm)
        callee (is-of tenv (:fnode c) (get callable :kinds) [nil (get (:node c) :pos)])]
    (said (if sig (both callee (answered tenv c sig)) callee) rs)))

;; A fn literal handed to a call may be run under a catching try the callee owns,
;; (throws? #(count :a)), so a proven error in its body is a :warn, as it is under a
;; lexically enclosing catching try (infer-try). So may one in a collection literal
;; handed to a call, (run! throws? [#(count :a)]): :handed? marks the walk of that
;; literal, and of no other node in it (part-env).
(defn- handed-env [node env]
  (case (get node :op)
    :fn (assoc env :caught? true)
    (:vector :set :map) (assoc env :handed? true)
    env))
(defn- infer-arg [a tenv env] (infer a tenv (handed-env a env)))
(defn- part-env
  "What gives each part of a collection literal the env it is walked in, for a literal
  walked in ENV."
  [env]
  (if (get env :handed?)
    (let [env (assoc env :handed? false)] (fn [part] (handed-env part env)))
    (constantly env)))

(defn- infer-reduce-hof
  "reduce with a fn-literal: seed the closure's accumulator (param 0) with the type it
  settles at and its element (param 1) with the collection's element type, so its
  body, and any calls it makes, see those types. The accumulator is the init, or the
  first element, only on the FIRST call and what the closure returned on every later
  one: seeding it from the init alone proved a nil init :nil and folded the
  (nil? acc) that tells the first call from the rest. A closure that may answer an
  object may answer a Reduced, and what one of those holds is not known."
  [c tenv env]
  (let [node (:node c) args (:args c) three (>= (:n c) 3)
        coll-r (infer-arg (nth args (if three 2 1)) tenv env)
        init-r (when three (infer-arg (nth args 1) tenv env))
        rs (if three [init-r coll-r] [coll-r])
        et (items-of (ty coll-r))
        f (nth args 0)
        ;; it is called once the arguments are there
        within (reduce (fn [te r] (learned te r env)) tenv rs)
        walk (fn [[acc-t] env]
               (let [r (infer-fn-seeded f {:seeds {0 acc-t 1 et}} within (assoc env :caught? true))
                     t (if (k/overlap? (kinds-of (ty r)) reduced-kind) :any (ty r))]
                 [t (nd r) [[t]]]))
        [[acc-t] _ f'] (settle types-lattice f [(if init-r (ty init-r) et)]
                               [within et] env walk)]
    (check-args! c (into [fn-t] (mapv ty rs)) tenv env)
    [(after rs acc-t)
     (assoc-ir node :args (keep-mapped args (into [f'] (mapv nd rs))))
     (call-says c nil rs tenv)]))

;; What CN, a HOF of hof-table, answers for a fn literal answering RET over elements
;; of type ET.
(defn- hof-ret-type [cn ret et]
  (case cn
    "mapv" (mk-vec ret)
    "filterv" (mk-vec et)
    "map" (mk-seq ret)
    ("filter" "remove") (mk-seq et)
    "keep" (mk-seq (or (restrict ret non-nil) :throws))
    "mapcat" (mk-seq (items-of ret))
    "run!" :nil
    :any))

(defn- infer-seq-hof
  "map/mapv/filter/... with a fn-literal: seed the fn's element param with the type of
  the collection's elements, which with what the fn answers types the result's.

  map/mapv/mapcat take one collection per fn parameter, so the rebuilt :args must
  carry EVERY collection — a fixed [f coll] pair would drop the rest and emit a
  call whose closure is then applied to too few elements. Only the first
  collection seeds the element type; the remaining parameters stay :any."
  [c tenv env]
  (let [node (:node c) cn (:cn c) args (:args c)
        coll-rs (mapv (fn [a] (infer-arg a tenv env)) (rest args))
        et (items-of (ty (nth coll-rs 0)))
        ;; it is called once the arguments are there
        within (reduce (fn [te r] (learned te r env)) tenv coll-rs)
        fn-r (infer-fn-seeded (nth args 0) {:seeds {(get (get hof-table cn) :epos) et}} within (assoc env :caught? true))]
    (check-args! c (into [fn-t] (mapv ty coll-rs)) tenv env)
    [(after coll-rs (cap (hof-ret-type cn (ty fn-r) et) type-depth))
     (assoc-ir node :args (keep-mapped args (into [(nd fn-r)] (mapv nd coll-rs))))
     (call-says c nil coll-rs tenv)]))

;; Record the record-field writes a NODE makes (jolt.passes.types.fields), each
;; followed by its site, {:call the callee :pos}, which only the report reads. WRITES-FN is called with the registered shapes,
;; and only while the whole-program fixpoint collects.
(defn- note-field-writes! [env node writes-fn]
  (when-let [cell (get env :field-writes)]
    (doseq [w (writes-fn (get env :record-shapes))]
      (swap! cell conj (conj w {:call (or (get node :fn) node) :pos (get node :pos)})))))
(defn- arg-tys [ares] (mapv (fn [r] (erase-decl (ty r))) ares))
(defn- note-call-writes! [node args ares env]
  (note-field-writes! env node
    ;; what a map->T body does to its own T is T's caller's doing: calling
    ;; map->T, or passing it, demotes the record. Its assoc of a computed key is
    ;; behind a case that takes the field keys out, so it writes no record's field
    (fn [shapes]
      (remove (fn [w]
                (let [x (nth w 1)]
                  (if (= every-record x)
                    (some? (get env :map->-ctor-key))
                    (and (string? x)
                       (or (= (get env :map->-ctor-key) x)
                           (map->-self-for-record? (get env :self-name) x))))))
              (call-writes (get node :fn) args (arg-tys ares) shapes)))))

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

(defn- call-shape
  "An :invoke node split once into the parts the call patterns dispatch on: the
  callee node, whether it is a var (:var?), its clojure.core name (:cn, else nil),
  its signature if it is a library fn with one (:sig), and the args and their count."
  [node]
  (let [fnode (get node :fn)
        iscall-var (= :var (get fnode :op))
        args (get node :args)]
    {:node node :fnode fnode :var? iscall-var
     :cn (core-fn fnode) :sig (signature fnode)
     :args args :n (count args)}))

;; The var-key of the fn a call names, or nil: through its var, or through the own
;; name of the def being typed, from inside a nested closure too.
(defn- callee-key [fnode env]
  (cond (= :var (get fnode :op)) (var-key fnode)
        (own-name? fnode env) (get env :own-key)
        :else nil))

;; Collect this call's arg types for whole-program param inference. A
;; self-recursive call (its own params in scope, so not one in a nested closure)
;; drops same-position pass-through args, so threading a param straight through
;; the recursion doesn't poison it to :any; the priming pass drops the whole back
;; edge.
(defn- collect-call-types! [c ares env]
  (when-let [k (callee-key (:fnode c) env)]
    (let [self? (= k (get env :self-key))]
      (when self? (note-self-sensitive! env))
      (when (or *collect-self-rec?* (not self?))
        (swap! (get env :calls) conj
               [k
                (if self?
                  (self-rec-argtys (:args c) ares (get env :self-params))
                  (arg-tys ares))
                (get (:node c) :pos)])))))

;; success-type check at this call, reusing the arg types just computed: library-fn
;; domains always, user-fn domains in strict mode.
(defn- check-call! [c ats callee-t tenv env]
  (when (get env :checking?)
    (check-args! c ats tenv env)
    (check-callee c callee-t tenv env)
    ;; a summarized callee is checked where its summary is instantiated
    (when (and (get env :strict?) (:var? c) (not (callee-summary nil env (:fnode c))))
      (let [k (var-key (:fnode c)) usig (get @(get env :user-sigs) k)]
        (when usig (summary/check-user-call isolated-diag-count k usig ats (get (:node c) :pos) env))))))

;; [type-tag proto method] when a protocol-method call `pm` can devirtualize, else nil.
;; Only a PROVEN-NON-NIL receiver devirtualizes. devirt resolves the impl
;; by the static tag and a direct-link site caches it, so a nilable receiver
;; would apply the record's impl to nil — where the JVM raises
;; IllegalArgumentException ("No implementation of method ... for class:
;; nil"). A nilable receiver keeps the PIC, which resolves per receiver; a
;; guard (some?/nil?) narrows it back to non-nil and devirt fires again.
(defn- devirt-target [pm n ats]
  (let [rtype (when (and pm (pos? n))
                (let [rt0 (nth ats 0)]
                  (when-not (nilable? rt0) (get rt0 :type))))]
    (when rtype [rtype (nth pm 0) (nth pm 1)])))

;; [type dl-token]: the call's result type, and the token of the def whose
;; stamped return type gave it, when one did (dl-call-mark). The call then
;; carries the token (:dl-link), and the back end links it to the procedure that
;; def made (jolt.backend-scheme.dl/call-target), so no later redefinition, nor
;; one racing this compile, can hand it a value of another type.
(defn- call-result-type [c ats maybe-dbl env]
  ;; flonum arithmetic yields a flonum — flows :double into a callee
  ;; param (and into the fixpoint's return type) so hintless double
  ;; code unboxes.
  (if maybe-dbl
    [:double nil]
    (let [t (call-ret-type c ats env)
          m (when (= t :any) (dl-call-mark c env))]
      (if m [(nth m 1) (nth m 0)] [t nil]))))

(defn- as-flonum [node] (assoc (coerce-node :double node) :dbl-widened true))
;; ARES, the arguments of the call C as inferred, with a cast on each that is only
;; claimed to be a flonum (mk-env :linked?), where the numeric pass may hand it to an fl
;; op: arithmetic, a comparison, a Math member. = min and max take any value as it is.
(def ^:private fl-ops (into #{"<" ">" "<=" ">=" "=="} dbl-arith-ops))
(defn- cast-claims [c ares env]
  (if (or (get env :linked?)
          (not (or (contains? fl-ops (:cn c)) (= "Math" (get (:fnode c) :class)))))
    ares
    (mapv (fn [r]
            (if (and (= :double (ty r)) (not (contains? #{:const :coerce} (get (nd r) :op))))
              (assoc r 1 (as-flonum (nd r)))
              r))
          ares)))

;; When dbl-arith? proves :double, wrap non-double operands in coerce
;; :double nodes so the numeric pass sees :double and emits fl-ops.
(defn- coerce-dbl-args [ares args]
  (mapv (fn [r a]
          (let [t (ty r)]
            (cond (int-lit-node? a)
                  (assoc a :val (double (get a :val)) :dbl-widened true)
                  (= t :double) (nd r)
                  (number-t? t) (as-flonum (nd r))
                  :else (nd r))))
        ares args))

;; The operands of a call dbl-arith? proves :double, coerced. (+ a b x) is
;; (+ (+ a b) x), so the operands before the first double, when more than one, stay
;; a call of their own: exact, as the JVM computes it, and coerced as one.
(defn- dbl-operand-nodes [node ares args]
  (let [k (count (take-while (fn [r] (not= :double (ty r))) ares))]
    (if (< k 2)
      (keep-mapped (get node :args) (coerce-dbl-args ares args))
      (let [inner (const-fold (assoc (select-keys node [:op :fn :pos :inline-chain])
                                     :args (mapv nd (subvec ares 0 k))))]
        (coerce-dbl-args (into [[:num inner]] (subvec ares k)) (into [inner] (subvec args k)))))))

;; stamp the rewritten call with what the back end reads: the def a stamped return type
;; links it to, a :double read (the numeric pass types arithmetic itself), the protocol
;; method it calls, the devirt target, and the string primitive a proven-string call
;; lowers to.
;; Annotate EVERY recognized protocol call with :proto/:method so the back
;; end can build a per-site inline cache even at a megamorphic site (where
;; the receiver joins to :any and devirt doesn't fire). A monomorphic
;; site additionally carries :devirt-type and takes the faster devirt path.
(defn- annotate-call-node [c ares node rt {:keys [dbl pm devirt dl-link]} env]
  (let [prim (when (:var? c) (str-prim-op (:cn c) (:n c) ares))]
    (cond-> node
      pm (ann-ir :proto (nth pm 0) :method (nth pm 1))
      dl-link (ann-ir :dl-link dl-link)
      (not dbl) (flonum-read rt env)
      devirt (ann-ir :devirt-type (nth devirt 0) :devirt-proto (nth devirt 1)
                     :devirt-method (nth devirt 2))
      prim (ann-ir :prim-op prim))))

;; What a call that happens leaves on record: its argument types for whole-program
;; inference, the fields it writes, what is wrong with it. What leaves the walk carries
;; no type variable (constraint/erase-vars).
(defn- note-call! [c args ares ats callee-t tenv env]
  (let [oares (if (get env :summary?) (mapv (fn [r] [(c/erase-vars (ty r)) (nd r)]) ares) ares)]
    (when-not (get env :checking?) (collect-call-types! c oares env))
    (note-call-writes! (:node c) args oares env)
    (check-call! c ats callee-t tenv env)))

;; The callee of the call C: [r type], r its inference, nil for a var. A var's type is its
;; value's from vtypes: a fn is :truthy, a def carries its inferred type.
(defn- infer-callee [c tenv env]
  (let [fnode (:fnode c)
        r (cond (:var? c) nil
                (own-name? fnode env) [:any fnode]   ; collected as a call, not an escape
                :else (infer fnode tenv env))]
    [r (if r (ty r) (var-entry (get env :vtypes) fnode))]))

;; How the call C is arithmetic that answers a flonum, given operands of the types ATS:
;; :fl when it can be an fl op (dbl-arith?), :generic when the generic op does
;; (dbl-beside?), or nil.
(defn- dbl-result [c ats]
  (when (contains? dbl-arith-ops (:cn c))
    (cond (dbl-arith? ats (:args c)) :fl
          (dbl-beside? ats (:args c)) :generic)))

(defn- infer-call
  "Everything else: type the args, collect the call (var callee) for whole-program
  inference, run the success-type check, and use the declared/estimated return type.
  A protocol-method call whose receiver (arg 0) is a known
  record type is annotated [type-tag proto method] for devirtualization — the back
  end looks up the impl at emit time and calls it directly, skipping the registry
  dispatch (~19x cheaper). `c` is the call-shape of the node."
  [c tenv env]
  (let [node (:node c) fnode (:fnode c) args (:args c)
        [fr callee-t] (infer-callee c tenv env)
        ares (cast-claims c (infer-parts infer-arg args tenv env) env)
        ats (mapv ty ares)
        ;; the empty type of a callee or argument that never answers: the call never
        ;; happens, so it says nothing of its callee and nothing is wrong with it
        rs (if fr (into [fr] ares) ares)
        dead (after rs nil)]
    (when-not dead (note-call! c args ares ats callee-t tenv env))
    (let [pm (when (and (:var? c) (pos? (:n c))) (protocol-method-of env fnode))
          devirt (devirt-target pm (:n c) ats)
          dbl (dbl-result c ats)
          [rt0 dl-link] (call-result-type c ats dbl env)
          ;; a direct call to a summarized fn: its summary instantiated at these
          ;; args. Not where a stamped return type links the call to a procedure
          ;; (dl-link), whose type is that procedure's.
          sm (when-not (or dead dbl dl-link) (callee-summary tenv env fnode))
          rt (cond
               ;; a devirt site whose contagion clone returns :double types its
               ;; return :double per-site — so a caller accumulator add over it
               ;; fires dbl-arith? and lowers to fl+. global pm-rets is untouched;
               ;; PIC/megamorphic sites (no rtype) never reach here.
               (and devirt (clone-double-ret? (:unit env) devirt)) :double
               sm (summary/call-result sm ats env node rt0)
               :else rt0)
          call (assoc-ir node :fn (if fr (nd fr) fnode)
                              :args (if (= :fl dbl) (dbl-operand-nodes node ares args) (nds args ares)))]
      [(or dead rt)
       (annotate-call-node c ares call rt {:dbl dbl :pm pm :devirt devirt :dl-link dl-link} env)
       (if dead (said rs) (call-says c sm rs tenv))])))

(defn- pred-fold-call? [c]
  (if (= "instance-check" (:cn c))
    (= (:n c) 2)
    (and (= (:n c) 1) (contains? k/predicates (:cn c)))))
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
  (let [c (call-shape node) fnode (:fnode c) n (:n c)]
    (cond
      (pred-fold-call? c) (infer-pred-fold c tenv env)
      (some? (get node :rec-guard)) (infer-rec-guard node tenv env)
      (and (kw-callee? fnode) (<= 1 n 2)) (infer-lookup node (get fnode :val) tenv env)
      (get-lookup-call? c) (infer-lookup node (get (nth (:args c) 1) :val) tenv env)
      (reduce-hof-call? c) (infer-reduce-hof c tenv env)
      (seq-hof-call? c) (infer-seq-hof c tenv env)
      :else (infer-call c tenv env))))

;; --- per-op arms of `infer` --------------------------------------------------
;; Each returns [type node'] like infer itself, which dispatches on :op to them.

;; The type of a :local the program hints, where inference knows no more of it than
;; its kinds, T0. :rec-hint is a DECLARED ^Record type the splicer moved off a
;; callee arity onto the local that replaced the param (inline.clj
;; try-inline). It fills in only where inference has nothing — the
;; inferred type is at least as precise, and the arity seed it stands
;; in for is a fallback too (types.clj reinfer-def).
(defn- hint-of [node env]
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
      ;; the string natives (lattice decl).
      ;;
      ;; :struct and :sb are deliberately absent: a :struct hint is
      ;; consumed by mark-struct/:shape at the lookup sites and has no
      ;; scalar to name here, and the lattice has no StringBuilder type.
      (= :str (get node :hint)) (decl :str)
      (= :kw (get node :hint)) (decl :kw)
      :else nil)))
(defn- hinted-type [hint t0]
  (let [t (if (nil? t0) :any (c/erase-vars t0))
        ks (kinds-of t) hinted (kinds-of (or (decl-of hint) hint))]
    (cond
      ;; more is known than the kinds, or enough to tell the hint right or wrong
      (or (not= t (from-kinds ks)) (not (k/overlap? ks hinted)) (k/within? ks hinted)) t
      (decl-of hint) (restrict hint ks)
      :else hint)))

;; A checking run (check-form) records no escapes and no call types: only the
;; whole-program fixpoint reads them, and on the compile check's long-lived unit
;; they would only accumulate.
(defn- note-escape! [env k]
  (when-not (get env :checking?) (swap! (get env :escapes) conj k)))

(defn- infer-local [node tenv env]
  ;; in value position a def's own name hands out the fn, as its var does
  (when (own-name? node env) (note-escape! env (get env :own-key)))
  (let [t0 (get tenv (get node :name) :any)
        hint (when (or (get node :rec-hint) (get node :hint)) (hint-of node env))
        t (cond ;; a summarized local fn in value position is just a fn
                (:fn-scheme t0) fn-t
                hint (hinted-type hint t0)
                :else (or t0 :any))]
    [t
     (cond
       ;; mark-struct, not a hand-rolled :hint/:shape pair: it also carries
       ;; :nilable, and :shape without :nilable is exactly the shape the back end
       ;; reads as "proven non-nil, take the direct slot accessor". A lookup site
       ;; re-marks its own subject, so this annotation is superseded there — but
       ;; the two must not be able to drift.
       (struct-safe? t) (mark-struct node t)
       :else (flonum-read node t env))]))

(defn- infer-map [node tenv env]
  (let [pairs (get node :pairs) env-of (part-env env)
        rs (infer-parts (fn [x te _] (infer x te (env-of x))) (reduce into [] pairs) tenv env)
        ;; F folded over each pair and what its key and its value came to
        over (fn [f init]
               (reduce (fn [acc i] (f acc (nth pairs i) (nth rs (* 2 i)) (nth rs (inc (* 2 i)))))
                       init (range (count pairs))))
        ;; a map whose keys the program spells has those and no others
        t (if (every? (fn [pr] (scalar-const? (nth pr 0))) pairs)
            (cap (mk-map (over (fn [m pr _ v] (assoc m (get (nth pr 0) :val) (erase-decl (ty v)))) {}))
                 type-depth)
            map-t)]
    [(after rs t)
     (assoc-ir node :pairs (keep-mapped pairs (over (fn [out pr k v] (conj out (keep-pair pr (nd k) (nd v)))) [])))
     (said rs)]))

;; a vector or set literal: its element type is the join of its items' types. An
;; empty one has no element, so what is put in it later is all it can hold.
(defn- infer-items [node tenv env]
  (let [mk (if (= :set (get node :op)) mk-set mk-vec) env-of (part-env env)
        irs (infer-parts (fn [x te _] (infer x te (env-of x))) (get node :items) tenv env)
        el (reduce join :throws (mapv ty irs))]
    [(after irs (cap (mk el) type-depth)) (assoc-ir node :items (nds (get node :items) irs)) (said irs)]))

;; An arm the test proves unreachable is never run, so nothing in it can be a
;; proven error: it is checked against a scratch diags cell. That is what lets
;; (let [x 5] (when (string? x) (count x))) and a macro's
;; (if (number? ~x) (inc ~x) (count ~x)) compile.
(defn- dead-arm-env [env] (assoc env :diags (atom [])))

;; What holds once an `if` has answered, or its test did and an arm goes on for ever:
;; what the arm that ran said, and the outcome that chose it. ON-TRUE and ON-FALSE are
;; what each outcome says and THN and ELS the arms' [type node' facts], nil for one that
;; never runs. One that throws goes no further, so says nothing here: after
;; (when-not (string? x) (throw e)) x is a string.
(defn- if-says [on-true on-false thn els]
  (let [arm (fn [facts r] (when-not (or (nil? r) (= :throws (ty r))) (both facts (or (fs r) {}))))]
    (either (arm on-true thn) (arm on-false els))))

(defn- infer-if [node tenv env]
  (let [test (get node :test) shapes (get env :record-shapes)
        tr (infer test tenv env)
        tenv (learned tenv tr env)
        [on-true on-false] (branches tenv test)
        ;; narrow a local in the proven branch
        then-tenv (refined tenv on-true shapes)
        else-tenv (refined tenv on-false shapes)
        ;; a test whose type says how it comes out picks its branch now: the
        ;; const-fold after inference drops the other one where the test has no
        ;; effect, so its type must not widen the if's. (if (seq? r) (… hash-map …) r)
        ;; on a proven record is how map destructuring starts, and joining the dead
        ;; branch's map lost the record type every field read after it needed.
        settled (pred-on "boolean" (ty tr))
        tn (if (and (some? settled) (not= :const (get (nd tr) :op)) (pure-node? (nd tr)))
             {:op :const :val settled}
             (nd tr))
        ;; an arm narrowing proves dead (refined's nil) is typed as one a
        ;; settled test leaves: its diagnostics dropped, its type not joined
        then-dead? (or (false? settled) (nil? then-tenv))
        else-dead? (or (true? settled) (nil? else-tenv))
        ;; an `if` a macro made, and nothing settles, chooses at run time (check level-at)
        env (if (and (get env :checking?) (get node :by-macro) (not (or then-dead? else-dead?)))
              (assoc env :chosen-by (get node :by-macro))
              env)
        thn (infer (get node :then) (or then-tenv tenv) (if then-dead? (dead-arm-env env) env))
        els (infer (get node :else) (or else-tenv tenv) (if else-dead? (dead-arm-env env) env))
        t (cond then-dead? (nth els 0)
                else-dead? (nth thn 0)
                :else (join (nth thn 0) (nth els 0)))]
    [(after [tr] t) (assoc-ir node :test tn :then (nth thn 1) :else (nth els 1))
     (said (if-says on-true on-false (when-not then-dead? thn) (when-not else-dead? els)) [tr])]))

(defn- infer-do [node tenv env]
  (let [ss (get node :statements)
        [rs te] (reduce (fn [[rs te] s] (let [r (infer s te env)] [(conj rs r) (learned te r env)]))
                        [[] tenv] ss)
        r (infer (get node :ret) te env)]
    [(after rs (ty r)) (assoc-ir node :statements (nds ss rs) :ret (nd r)) (said (conj rs r))]))

;; a :var reached HERE is in value position (an arg, a let init, ...), not
;; a call head — so the fn it names escapes and its params can't be inferred.
;; Its VALUE type comes from vtypes (a fn is :truthy, a def carries its
;; inferred type); unknown -> :any.
(defn- infer-var-value [node env]
  (note-escape! env (var-key node))
  [(let [vt (var-entry (get env :vtypes) node)] (if vt vt :any)) node])

;; What quoting FORM answers: the form itself.
(defn- quoted-type [form]
  (cond (form-sym? form) symbol-t
        (form-list? form) (mk-seq :any)
        (form-vec? form) (mk-vec :any)
        (form-map? form) map-t
        (form-set? form) (mk-set :any)
        :else :any))

;; A node that names a var. #'f hands out the var, and whoever holds it can call
;; the fn. A quoted qualified symbol can be resolved, ((resolve 'app/f) 3); a name
;; the program computes is not visible here.
(defn- infer-name [node env]
  (case (get node :op)
    :var (infer-var-value node env)
    :the-var (do (note-escape! env (var-key node)) [object-t node])
    :quote (do (when-not (get env :checking?)
                 (doseq [x (tree-seq coll? seq (get node :form))]
                   (when (and (symbol? x) (namespace x))
                     (note-escape! env (str (namespace x) "/" (name x))))))
               [(quoted-type (get node :form)) node])))

;; A plain let binds an eligible fn literal to its summary ({:fn-scheme s}), so
;; each direct call of the local instantiates it. A letfn's fns see each other
;; before they are typed, so they stay :any.
(defn- infer-let [node tenv env]
  (let [rec? (letrec? node)
        inits (atom [])
        res (thread-bindings node tenv identity
                             (fn [te nm _ [r init]]
                               (bind (assoc (if r (learned te r env) te) nm (or (when r (ty r)) :any)) nm init))
                             (fn [te init]
                               (if-let [b (when-not rec? (summary/build infer-fn-seeded init te env))]
                                 [(:node b) [[{:fn-scheme (:summary b)} (:node b)] init]]
                                 (let [ir (infer init te env)]
                                   (swap! inits conj ir)
                                   [(nd ir) [ir init]]))))
        br (infer (get node :body) (nth res 0) env)]
    [(after @inits (ty br))
     (assoc-ir node :bindings (keep-bindings (get node :bindings) (nth res 1)) :body (nd br))
     (outside-of (said (conj @inits br)) (map first (get node :bindings)))]))

(defn- infer-recur [node tenv env]
  (let [ares (infer-parts infer (get node :args) tenv env)]
    ;; a recur that targets the enclosing loop hands its arg types to that
    ;; loop's fixpoint (infer-loop)
    (when (get env :in-loop?) (swap! (get env :loop-recurs) conj (mapv ty ares)))
    ;; a fn-level recur (not inside a loop) rebinds the enclosing fn's params,
    ;; so its args constrain them like a self-call — collect under the fn key.
    (when (and (not (get env :in-loop?)) (get env :self-key)) (note-self-sensitive! env))
    (when (and *collect-self-rec?* (not (get env :in-loop?)) (get env :self-key))
      (swap! (get env :calls) conj
             [(get env :self-key) (self-rec-argtys (get node :args) ares (get env :self-params))
              (get node :pos)]))
    [(after ares :never) (assoc-ir node :args (nds (get node :args) ares)) (said ares)]))

(defn- infer-fn-arity [a node seeds rebound tenv env]
  (let [ptypes (param-types a seeds rebound (get env :record-shapes))
        ;; a (fn f [] …) self-reference shadows a same-named outer local; a fn's
        ;; own type is opaque to the lattice
        opaque (fn [te nm] (if nm (bind (assoc te nm :any) nm nil) te))
        pe (-> tenv (opaque (get node :name)) (opaque (get a :rest))
               (into ptypes) (unbind (get a :params)))
        _ (when (get env :checking?) (report-dead-hints! a node env))
        br (infer (get a :body) pe env)
        ret (arity-ret a (ty br))]
    [ret (nhint-seeded-doubles (assoc-ir a :body (nd br)) seeds ptypes ret) (fs br)]))

;; A closure inherits the enclosing tenv, so captured locals keep their types (a
;; reduce closure that calls (f captured-struct ...)); its own params shadow it.
(defn- infer-fn-seeded
  "Infer fn literal NODE, answering [ret-type node' facts], ret the join of its arities'
  types and facts what a run of its one arity says by answering, params included. OPTS
  :seeds gives the types of the params a caller passes, by index (a HOF's element or
  accumulator, a summary's type variables), of which a param the body rebinds takes none."
  [node {:keys [seeds]} tenv env]
  ;; a nested closure resets the self/loop context: its own recur/self-call
  ;; targets IT, not the enclosing whole-program def, so it must not collect
  ;; into that def's param key.
  (let [fenv (assoc env :self-name nil :self-key nil :self-params nil :in-loop? false :loop-recurs nil)
        rebound (when (some (fn [s] (and s (not= s :any))) (if (map? seeds) (vals seeds) seeds))
                  (rebound-params node))
        ;; A ^:once fn (a lazy-seq thunk) gives up its captures as it runs --
        ;; the JVM nulls them, and the back end empties the closure's box --
        ;; so a body that threw and runs again sees them nil. Whatever their
        ;; type outside, inside they may be nil, or (nil? v) folds to false
        ;; and the rerun takes the wrong branch. Captures unknown (a node a
        ;; pass built) widens every enclosing local. Two that held one value need
        ;; not both be nil, nor does a test's answer say what it did.
        tenv (if (get node :once)
               (let [tenv (dissoc tenv :known)]
                 (reduce (fn [e k] (if (contains? e k) (assoc e k (join-t :nil (get e k))) e))
                         tenv (or (once-captures node) (keys tenv))))
               tenv)
        arities (get node :arities)
        res (vec (map-indexed (fn [i a] (infer-fn-arity a node seeds (get rebound i) tenv fenv)) arities))]
    [(if (seq res) (reduce join (mapv (fn [r] (erase-decl (ty r))) res)) :any)
     (assoc-ir node :arities (nds arities res))
     (when (= 1 (count res)) (fs (nth res 0)))]))

(defn- infer-fn [node tenv env] [fn-t (nd (infer-fn-seeded node nil tenv env))])

;; Strict mode is the only reader of the user-fn registry, and the registry
;; lives on the unit: on the always-on compile check's long-lived unit,
;; registering every def would keep each fn body's IR for the process lifetime.
(defn- infer-def [node tenv env]
  (when (get env :strict?) (register-user-fn! node env))
  (let [nm (get node :name)
        ;; a defrecord emits (def map->Name (fn [m] (->Name (get m :f) ...)))
        ;; whose body is the untyped-map ctor path. Mark it so note-call-writes!
        ;; skips that template site (a CALLED/escaped map->Name demotes the
        ;; record separately — see jolt.passes.types.fields/derive-field-types), else a
        ;; never-called map-> would poison every field to :any.
        env' (if (and nm (.startsWith ^String nm "map->"))
               (let [ck (str (get node :ns) "/->" (.substring ^String nm 5))
                     shapes (get env :record-shapes)]
                 (if (contains? shapes ck) (assoc env :map->-ctor-key ck) env))
               env)
        ir (infer (get node :init) tenv (assoc env' :defining (var-key node)))
        n (assoc-ir node :init (nd ir))]
    ;; evaluated metadata is code too (a :test fn): infer it like the init
    [object-t (if-let [me (get node :meta-expr)] (assoc-ir n :meta-expr (nd (infer me tenv env))) n) (fs ir)]))

;; What a try answers is its body's value or its catch clauses'. A body whose throw a
;; catch clause handles is a place where throwing can be the point (thrown?, a
;; probe), so the checker files its proven errors there as warnings (:caught?,
;; jolt.passes.types.check levels).
;;
;; What comes after one knows only what both said, or what the one that did not throw did.
(defn- infer-try [node tenv env]
  (let [benv (if (get node :catch-body) (assoc env :caught? true) env)
        br (infer (get node :body) tenv benv)
        cr (when (get node :catch-body) (infer (get node :catch-body) tenv env))
        fr (when (get node :finally) (infer (get node :finally) tenv env))
        n (assoc-ir node :body (nd br))
        n (if cr (assoc-ir n :catch-body (nd cr)) n)
        n (if fr (assoc-ir n :finally (nd fr)) n)]
    [(after (if fr [fr] []) (if cr (join (ty br) (ty cr)) (ty br))) n
     (outside-of (said (if-says {} {} br cr) (if fr [fr] [])) [(get node :catch-sym)])]))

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
  (let [rs (infer-parts infer (into [(get node :target)] (get node :args)) tenv env)
        tr (nth rs 0) ars (subvec rs 1)
        n (assoc-ir node :target (nth tr 1) :args (nds (get node :args) ars))
        tt (nth tr 0)
        n (if (some? (get n :target-type))
            n
            (cond (or (= :str tt) (= :str (decl-of tt))) (ann-ir n :target-type :str)
                  (or (= :kw tt) (= :kw (decl-of tt))) (ann-ir n :target-type :kw)
                  :else n))
        rt (interop-ret-type (get n :target-type) (get n :method))]
    (note-field-writes! env node (fn [shapes]
                              (method-writes (get node :method) (get node :target) (get node :args)
                                             (arg-tys rs) shapes)))
    ;; a call through nil throws
    [(after rs (if rt rt :any)) n (said (is-of tenv (get node :target) non-nil nil) rs)]))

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
;; a character: answering its operand typed (char 97) :num and (char d)
;; :double, so number? folded to true on a char and a char-holding record
;; field took the unsafe fl ops.
(defn- infer-coerce [node tenv env]
  (let [r (infer (get node :expr) tenv env)
        k (get node :kind) cast (get cast-names (get node :cast-fn))
        c (when cast {:sig (get core cast) :fnode {:op :var :ns "clojure.core" :name cast}
                      :args [(get node :expr)] :node node})]
    (when cast (check-args! c [(ty r)] tenv env))
    [(after [r] (cond (= :double k) :double
                      (or (= :long k) (= :float k)) :num
                      cast char-t
                      :else (nth r 0)))
     (assoc-ir node :expr (nth r 1))
     (said (when cast (answered tenv c (:sig c))) [r])]))

;; A load-time value's expression runs once, as the unit loads, outside the fn,
;; loop and try it is written in and with none of their locals: it is inferred as a
;; form of its own, so what it calls and builds counts as any caller's does, and an
;; error in it is not one the try around the site catches.
(defn- infer-load-time-value [node env]
  (let [env (assoc env :self-name nil :self-key nil :self-params nil :own-name nil :own-key nil
                       :in-loop? false :loop-recurs nil :caught? false :chosen-by nil)]
    [:any (assoc-ir node :expr (nd (infer (get node :expr) {} env)))]))

;; (T. args...) constructs a record as (->T args...) does.
(defn- infer-host-new [node tenv env]
  (let [ares (infer-parts infer (get node :args) tenv env)]
    (note-field-writes! env node (fn [shapes] (new-writes (get node :class) (arg-tys ares) shapes)))
    [(after ares :any) (assoc-ir node :args (nds (get node :args) ares)) (said ares)]))

(defn- infer-interop [node tenv env]
  (if (= :host-new (get node :op)) (infer-host-new node tenv env) (infer-host-call node tenv env)))

;; A node with no arm in infer: its children walked, its own type :any. No rule here
;; says which of them run, so what they say of the locals is dropped.
(defn- infer-children [node tenv env]
  [:any (map-ir-children (fn [c] (nth (infer c tenv env) 1)) node)])

(defn- infer
  "Returns [type node' facts] — the inferred type of node, node with struct-safe
  :local references annotated :hint :struct, and what its answering says of the
  locals (jolt.passes.outcomes). tenv maps in-scope local names to inferred types;
  env carries the inference config and this run's accumulators."
  [node tenv env]
  (case (get node :op)
    :const [(const-type (get node :val)) node]
    :local (infer-local node tenv env)
    :map (infer-map node tenv env)
    (:vector :set) (infer-items node tenv env)
    :if (infer-if node tenv env)
    :do (infer-do node tenv env)
    :throw (let [r (infer (get node :expr) tenv env)]
             [(after [r] :throws) (assoc-ir node :expr (nd r))])
    :load-time-value (infer-load-time-value node env)
    (:var :the-var :quote) (infer-name node env)
    :invoke (infer-invoke node tenv env)
    :let (infer-let node tenv env)
    :let-values
    (let [ir (infer (:init node) tenv env) nms (:names node)
          br (infer (:body node) (unbind (apply dissoc (learned tenv ir env) nms) nms) env)]
      [(after [ir] (ty br)) (assoc-ir node :init (nd ir) :body (nd br))
       (said (fs ir) [[(ty br) (nd br) (outside-of (fs br) nms)]])])
    :loop (infer-loop node tenv env)
    :recur (infer-recur node tenv env)
    :fn (infer-fn node tenv env)
    :def (infer-def node tenv env)
    :try (infer-try node tenv env)
    (:host-call :host-new) (infer-interop node tenv env)
    :coerce (infer-coerce node tenv env)
    ;; Anything with no arm above. Answering :any is right — this pass has no
    ;; opinion on the node's own type — but the node must still be WALKED, or
    ;; nothing inside it is annotated and every record read and every numeric op
    ;; in the subtree silently degrades to the generic path. That is not
    ;; hypothetical: it is what :coerce did before the arm above existed, and
    ;; :set-var, :set-field, :defmacro and :ffi-callable all carry
    ;; child nodes and still land here. A missing arm should cost this pass its
    ;; opinion about one node, never the annotation of a whole subtree.
    (infer-children node tenv env)))

(defn- infer-top [node env] (nth (infer node {} env) 1))

;; ---------------------------------------------------------------------------
;; Success-type checking (RFC 0006). Reuse the inference above as a loose type
;; checker: flag a library-fn call ONLY when an argument's inferred type has no
;; value of a kind its position takes (jolt.passes.types.signatures), so the call
;; provably throws. Everything ambiguous is accepted, so there are no false
;; positives.

;; --- user-function error domains, opt-in -------------------------------------
(defn- isolated-diag-count
  "Count of diagnostics typing body under tenv produces. Runs under a SUB-ENV
  with its own diags cell, so this probe never leaks into the real report (the
  shared calls/escapes/guard cells are intentionally still threaded — they are
  not read here). Runs the same checking inference as check-form."
  [body tenv env]
  (let [sub (assoc env :diags (atom []) :nest nil :in-loop? false :loop-recurs nil)]
    (infer body tenv sub)
    (count @(get sub :diags))))

;; --- Inter-procedural driver API consumed by the back end -------------------
(defn set-rtenv!
  "Install the current return-type estimates (a map \"ns/name\" -> type) used to
  type call results during the fixpoint."
  [unit m] (swap! (:config unit) assoc :rtenv (or m {})))

;; install record-ctor shapes ("ns/->Name" -> [field-kw ...]), read by infer.
(defn set-record-shapes! [unit m] (swap! (:config unit) assoc :record-shapes (or m {})))
(defn set-protocol-methods! [unit m] (swap! (:config unit) assoc :protocol-methods (or m {})))

(defn set-vtypes!
  "Install var VALUE types (a map \"ns/name\" -> type): fn vars are :truthy
  (non-nil), def vars carry their inferred init type."
  [unit m] (swap! (:config unit) assoc :vtypes (or m {})))

;; Fns a call by a literal name can reach (the build's dce-wp-by-name): they
;; escape from the first pass on, as a #'f in the program would make them.
(def ^:dynamic *forced-escapes* #{})
(defn reset-escapes! [unit] (reset! (:escapes unit) *forced-escapes*))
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
     (let [env (assoc (mk-env unit true strict?) :report-only? true :linked? true)]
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
  where calls is the [[\"ns/name\" [arg-types...] pos] ...] this body invokes (for
  propagating into callee param types). Also accumulates escapes (read with
  collected-escapes after a full sweep). EXTRA joins the walk's env: a def's
  self-env, so a self-recursive fn's params are constrained by its recursion and
  not just its callers, and :field-writes, a cell for the record-field writes."
  ([unit body tenv] (infer-body unit body tenv nil))
  ([unit body tenv extra]
   ;; self-bind the field-type box so a caller outside wp-infer!'s dynamic extent
   ;; still reads inferred field types (a no-op re-bind when already under one).
   (binding [*field-type-box* (:field-types unit)]
     (let [env (merge (mk-env unit false false) extra)
           r (infer body tenv env)]
       [(erase-decl (nth r 0)) (nth r 1) @(get env :calls)]))))

;; --- protocol-method return types -------------------------------------------
;; An impl's body's return type is one contribution to what a call of the method
;; with that many args answers; the join over every impl of the method
;; (jolt.passes.types.impls) is the call's type (monomorphic when all agree).

(defn- impl-param-types
  "tenv for arity I of impl fn FNN: param 0, the receiver, is RTYPE unless the body
  rebinds it (REBOUND: rebound-params of the fn)."
  [fnn i rtype rebound]
  (let [p (first (get (nth (get fnn :arities) i) :params))]
    (if (and rtype p (not (contains? (nth rebound i) 0))) {p rtype} {})))

(defn- impl-rets
  "{arg count -> return type} of one impl of a method, or :any for a variadic one."
  [unit [type-name fnn]]
  (let [arities (get fnn :arities) rebound (rebound-params fnn)]
    (if (some :rest arities)
      :any
      (reduce-kv (fn [m i a]
                   (let [params (get a :params)
                         rtype (inline-impl-receiver-type unit type-name params)
                         tenv (impl-param-types fnn i rtype rebound)]
                     (assoc m (count params) (arity-ret a (nth (infer-body unit (get a :body) tenv) 0)))))
                 {} arities))))

(defn collect-pm-rets!
  "Scan the unit's nodes for protocol-method impls and stash each method's joined
  impl-return type by arg count (record-shapes must already be installed)."
  [unit nodes]
  ;; the impls' bodies read field types (inline-impl-receiver-type / infer-body);
  ;; self-bind so this public entry is correct off any caller.
  (binding [*field-type-box* (:field-types unit)]
    (reset! (:pm-rets unit)
            (reduce-kv (fn [m k impls]
                         (let [rets (mapv (fn [im] (impl-rets unit im)) impls)]
                           (if (some #{:any} rets) m (assoc m k (apply merge-with join rets)))))
                       {} (method-impls nodes)))))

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
            rebound (rebound-params fnn)
            env (mk-env unit false false)
            args (:args n)]
        (when rtype
          ;; re-infer every arity with param 0 seeded as record type
          (let [annotated (vec (map-indexed
                                 (fn [i arity]
                                   (assoc arity :body
                                          (nth (infer (get arity :body) (impl-param-types fnn i rtype rebound) env) 1)))
                                 (get fnn :arities)))]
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
          fnn {:op :fn :arities [arity]}
          tenv-of (fn [rtype] (impl-param-types fnn 0 rtype (rebound-params fnn)))
          body (get arity :body)
          rich-rtype (binding [*field-type-box* (:rich-field-types unit)]
                       (inline-impl-receiver-type unit type-name params))]
      (if (not rich-rtype)
        [arity false false]
        (let [env (mk-env unit false false)
              rich-res (infer body (tenv-of rich-rtype) env)
              rich-body (nth rich-res 1)
              rich-ret (nth rich-res 0)
              lean-rtype (inline-impl-receiver-type unit type-name params)
              lean-body (if lean-rtype
                          (nth (infer body (tenv-of lean-rtype) env) 1)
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

;; --- what the whole-program fixpoint leaves on the unit (jolt.passes.types.whole)
(defn summarize-defs!
  "Register the constrained summary of each def in SPEC on the unit."
  [unit nodes spec]
  (summary/collect-defs! mk-env infer-fn-seeded unit nodes spec))

(defn fn-summary-for
  "The closed-world constrained summary wp-infer! registered for var key K, or nil."
  [unit k]
  (get @(:fn-summaries unit) k))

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
