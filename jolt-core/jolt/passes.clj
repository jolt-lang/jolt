(ns jolt.passes
  "IR optimization passes (nanopass-lite) + the inference/checking
  driver. Façade over weakly-coupled namespaces, loaded with the compiler:

    jolt.passes.fold    — const-fold (always-on) + the shared const-shape predicate.
    jolt.passes.inline  — inline + flatten-lets + scalar-replace (direct-link only).
    jolt.passes.types   — type inference + success-type checking (RFC 0006).
    jolt.passes.types.whole — the whole-program driver over that inference.
    jolt.passes.types.defs  — what a program's definitions say of its calls.

  run-passes (below) is the single entry the back end applies to every analyzed
  form. The host reaches the checker (check-form, check-in-program, …) and the
  driver (wp-infer!, …) in those three directly, by var name.

  Portable Clojure: kernel-tier fns + seed primitives only."
  (:require [jolt.host :refer [inline-enabled? guarded-inline? inference-enabled? record-shapes protocol-methods
                               stash-inline! var-redefined? site-const-salt form-char? form-literal?]]
            [jolt.analyzer.tree :as tree]
            [jolt.passes.fold :refer [const-fold]]
            [jolt.passes.numeric :as numeric]
            [jolt.passes.inline :refer [inline-node flatten-lets scalar-replace direct-call-edges
                                        begin-growth-budget! end-growth-budget! guarded-candidate?
                                        number-psites]]
            [jolt.passes.loop-maps :refer [lower-fixed-map-loops]]
            [jolt.passes.string-loops :refer [lower-string-loops]]
            [jolt.passes.edit-chains :refer [fuse-edit-chains]]
            [jolt.passes.types :refer [run-inference reinfer-def
                                       set-record-shapes! set-protocol-methods!
                                       param-seeds-for param-num-seeds-for
                                       reinfer-inline-method-bodies]]
            [jolt.passes.types.narrow :refer [guard-declared-records]]
            [jolt.passes.returns :refer [def-return-type]]))

;; Cap on inline -> flatten -> scalar-replace -> const-fold iterations. Each pass
;; sets `dirty` when it rewrote something; the loop stops at a clean pass or here.
(def ^:private inline-fixpoint-cap 8)

;; A top-level defn the inline pass may splice: a single fixed arity (no rest),
;; and NOT opted out of the closed world. The pass itself checks body size +
;; closedness, so any such fn is stashable.
;;
;; The opt-out check is the same one the back end applies to direct-linking, and
;; it has to be, because splicing is the stronger commitment: a ^:redef def is
;; left var-routed so a later redefinition reaches its callers, and copying its
;; body into one of them defeats exactly that. Refused at the STASH rather than
;; at the splice site, so an opted-out fn never enters the graph the cycle walk
;; and the fixpoint traverse.
(defn- inline-eligible? [ctx node]
  (and (jolt.ir/single-fixed-arity-fn-def? node)
       (not (:held node))
       (not (jolt.ir/closed-world-opt-out? (:meta node)))
       ;; ...and not a var this program defines more than once. A stash is a
       ;; promise that the body a call site copies is the body that var will
       ;; have, and a second def breaks it for every caller compiled before it:
       ;;
       ;;   (defn greet [] "first")
       ;;   (defn call-it [] (greet))    ; splices "first" -- frozen
       ;;   (defn greet [] "second")
       ;;   (defn later [] (greet))      ; splices "second"
       ;;
       ;; One binary, two answers, and neither matches `jolt run` or the JVM
       ;; (both "second"). Direct-linking ALONE is fine here -- the two defs
       ;; both (set! jv$…$greet …) and the second wins -- so this is splicing
       ;; specifically, and refusing the stash converges on the direct-linked
       ;; call, i.e. last-def-wins (jolt-rtjm).
       ;;
       ;; Asked of the HOST, not of the forms seen so far, because the answer has
       ;; to be final before the first call site compiles: `jolt build` loads the
       ;; whole app from source before it emits any of it, so def-var! has
       ;; already seen both defs by the time run-passes reaches the first one.
       ;; (declare x) emits declare-var!, not def-var!, so a forward declaration
       ;; ahead of its real defn is not a redefinition and stays spliceable.
       (not (var-redefined? ctx (:ns node) (:name node)))))

;; Literals whose value has identity: one object per source site on the JVM, so
;; every copy of a stashed body must hand back the same one (rt.ss
;; jolt-site-const). A constant collection literal is one construction --
;; its elements are part of it, not sites of their own. A load-time value is
;; evaluated once already, and a body that holds one is never copied.
(defn- site-const? [n]
  (let [op (:op n)]
    (cond (= op :quote) (let [f (:form n)] (not (or (form-char? f) (form-literal? f))))
          (= op :regex) true
          (or (= op :vector) (= op :set) (= op :map)) (jolt.ir/const-coll-node? n)
          :else false)))
(defn- stamp-site-consts* [n prefix counter]
  (cond (or (not (map? n)) (= :load-time-value (:op n))) n
        (site-const? n) (assoc n :site-id (str prefix (let [k @counter] (swap! counter inc) k)))
        :else (jolt.ir/map-ir-children (fn [c] (stamp-site-consts* c prefix counter)) n)))
;; Stamp each identity-carrying literal in a def that is about to be stashed for
;; splicing. The def's own emission takes the stamped node too, so a call that
;; runs the fn and one that runs a spliced copy see the same object.
(defn- stamp-site-consts [node salt]
  (stamp-site-consts* node (str (:ns node) "/" (:name node) "#" salt ":")
                      (atom 0)))

(defn- stash-of [node]
  (let [a (first (:arities (:init node)))]
    ;; :phints are the declared ^Record param hints. They are a user DECLARATION,
    ;; not an inference result — types.clj seeds an arity from them precisely when
    ;; no caller type could be inferred — so a splice has to carry them for the
    ;; same reason it carries :nhints. The splicer puts them on the substituted
    ;; locals (try-inline rec-hint), since the copy has no arity to hang them on.
    ;; :ahints (^longs/^doubles/... params) are spliced like :nhints: each binds
    ;; once under a :coerce of its kind, which is how the numeric pass types an
    ;; array local whether it came from a let or a param.
    {:params (:params a) :body (:body a) :nhints (:nhints a) :phints (:phints a)
     :ahints (:ahints a) :wp-seeded (:wp-seeded a)
     :ret (:ret-nhint a)
     ;; a guarded splice's token: the one the def stamps its var with (nil
     ;; under direct-link, whose splices are unguarded)
     :token (:inline-token node)
     ;; the stash-graph edges splice-cycle-member? (inline.clj) walks to refuse
     ;; inlining a recursive cluster; computed once here, on the analyzed body.
     :calls (direct-call-edges (:body a))}))

(defn inject-wp-nhints
  "Merge the whole-program :double param seeds into a def's arity :nhints as
  synthetic ^double hints, so the numeric pass unboxes a hintless fn whose callers
  all pass flonums (the entry coercion jolt->fl is a no-op on a proven
  flonum). Only un-hinted params are added — an explicit hint wins. A no-op unless
  the closed-world fixpoint typed a param :double (param-num-seeds-for). :wp-seeded
  names them, since a cast on one answers as the JVM's boxed cast does (numeric)."
  [unit node]
  (let [seeds (when (= :def (:op node)) (param-num-seeds-for unit (str (:ns node) "/" (:name node))))
        f (:init node)]
    (if (and seeds (jolt.ir/single-fixed-arity-fn? f))
      (let [a (first (:arities f))
            have (into #{} (map first (:nhints a)))
            add (for [[p k] seeds :when (not (have p))] [p k])]
        (assoc node :init (assoc f :arities [(assoc a :nhints (vec (concat (:nhints a) add))
                                                   :wp-seeded (set (map first add)))])))
      node)))

;; Dev IR validation. When JOLT_IR_VALIDATE is set, run-passes checks the node
;; entering and the node leaving the pass pipeline against the jolt.ir schema and
;; prints any problem (unknown :op, missing required key) — a fast way to catch a
;; pass or analyzer producing malformed IR, which the TOTAL child-walk would
;; otherwise turn into a silent no-op. A form that reads a local nothing in it binds
;; is a problem too: a pass dropped a binding something still names, and the emitted
;; code would read a Scheme global. Off, and free, otherwise (read once at load).
;; jolt.host/getenv and jolt.ir/tree-problems (new on jolt.ir) are referenced
;; fully-qualified, not :refer'd. A qualified ref resolves against what the
;; compiling runtime has ALREADY loaded: a name it cannot see is not late-bound,
;; it is read as a class static (analyzer, analyze-symbol), which then raises at
;; every call. That is why jolt.host/getenv is defined in rt.ss and not beside
;; the loader's other process primitives — these defs run as the seed image
;; loads, which the runtime manifest does well before loader.ss (jolt#879).
(def ^:private ir-validate? (jolt.host/getenv "JOLT_IR_VALIDATE"))
;; JOLT_WP_TRACE=1 also reports each def whose inline fixpoint ran more than one
;; round (see jolt.passes.types.whole wp-trace?).
(def ^:private wp-trace? (jolt.host/getenv "JOLT_WP_TRACE"))
;; JOLT_PASS_TRACE=1 accumulates each run-passes phase's wall time and prints a
;; window sum every 500 timed phases, so where a build's per-form cost sits can
;; be read without a profiler (the phase names are the units below: :inline is
;; the fixpoint, :infer reinfer-def/run-inference, :pm-bodies the inline-method
;; body re-infers, :numeric numeric/annotate).
(def ^:private pass-trace? (jolt.host/getenv "JOLT_PASS_TRACE"))
(def ^:private pass-trace (atom {:n 0 :sums {}}))
(defn- pt [phase f]
  (if pass-trace?
    (let [t0 (System/nanoTime)
          v (f)
          dt (- (System/nanoTime) t0)
          st (swap! pass-trace (fn [st]
                                 (-> st (update :n inc)
                                     (update-in [:sums phase] (fnil + 0) dt))))]
      (when (zero? (mod (:n st) 500))
        (println (str "[passes] " (:n st) " phases "
                      (into (sorted-map) (map (fn [[k v]] [k (quot v 1000000)])) (:sums st))))
        (reset! pass-trace {:n 0 :sums {}}))
      v)
    (f)))
(defn- report-ir! [phase node]
  (run! (fn [p] (println (str "IR-VALIDATE [" phase "] " p)))
        (concat (jolt.ir/tree-problems node)
                (map (fn [nm] (str "local " nm " is read outside any binding of it"))
                     (tree/emitted-free-names node)))))

;; A ^Record hint the program wrote becomes a type test around the hinted
;; body (types/narrow.clj guard-declared-records): the inference that follows trusts
;; only what the test proves. Before the stash, so a spliced copy carries the
;; test with it. The dev path never types a hint, so it keeps the plain body.
;; A fn def the runtime spine compiles direct-linked gets the token its var is
;; stamped with as it runs, with the return type its body proves (rt.ss
;; jolt-dl-mark!, :dl-ret below), for the direct-linked callers compiled after
;; it. The salt is non-empty only on the spine (jolt.host/site-const-salt), and
;; inline-enabled? there means the form is direct-linked; a build's own
;; fixpoint types its calls.
(defn- with-dl-token [node ctx]
  (if (and (= :def (:op node)) (= :fn (:op (:init node))) (inline-enabled? ctx))
    (let [salt (site-const-salt ctx node)]
      (if (seq salt) (assoc node :dl-token (str (:ns node) "/" (:name node) salt)) node))
    node))

(defn- prepare-node [node ctx]
  (let [node (if (or (inline-enabled? ctx) (inference-enabled? ctx))
               (with-dl-token (guard-declared-records node (record-shapes ctx)) ctx)
               node)]
    (cond
      (not (= :def (:op node))) node
      (and (inline-enabled? ctx) (inline-eligible? ctx node))
      (stamp-site-consts node (site-const-salt ctx node))
      ;; Guarded (open-world) splicing stashes only a body small enough to
      ;; splice, so the spine keeps no IR it will never copy, and gives the def
      ;; the token its var is stamped with as it runs (rt.ss jolt-inline-mark!):
      ;; the guard of every copy compares against that stamp.
      (and (guarded-inline? ctx) (inline-eligible? ctx node) (guarded-candidate? node))
      (let [salt (site-const-salt ctx node)]
        (assoc (stamp-site-consts node salt)
               :inline-token (str (:ns node) "/" (:name node) salt)))
      :else node)))

;; stash an inline-eligible defn so later call sites can splice it (closed-world
;; optimization only). Done before optimizing, from the analyzed node.
;;
;; A def that is NOT eligible clears the entry rather than leaving it alone. The
;; stash table is process-global and shared across compilations on purpose (that
;; is what makes cross-namespace splicing work), so "no stash written" is not the
;; same as "no stash": a previous compilation in this process — the pass gates
;; compile many small programs in one — can have left one under the same fqn, and
;; a refusal that only declines to overwrite would splice it. Storing nil is the
;; removal: inline-ir hands it back as nil and try-inline treats that as no stash.
(defn- stash-def! [ctx node]
  (when (= :def (:op node))
    (cond
      (inline-enabled? ctx)
      (pt :stash (fn [] (stash-inline! ctx (:ns node) (:name node)
                                       (when (inline-eligible? ctx node) (stash-of node)))))
      ;; prepare-node gave a guarded candidate its token; any other def of the
      ;; name clears what an earlier def of it stashed
      (guarded-inline? ctx)
      (stash-inline! ctx (:ns node) (:name node)
                     (when (:inline-token node) (stash-of node))))))

(defn prepare-and-stash!
  "The first step of run-passes, and all it leaves for later forms: the node the
  passes start from, its body stashed for the call sites compiled after it. `jolt
  build` runs it alone for a form whose emission it takes from its cache."
  [node ctx]
  (let [node (prepare-node node ctx)]
    (stash-def! ctx node)
    node))

;; The inference tail both optimizing modes share, over the already-optimized node.
(defn- infer-optimized [unit opt]
  ;; a top-level def whose params the whole-program fixpoint typed gets
  ;; reinferred with those seeds (record types flow in from its callers);
  ;; everything else takes the ordinary per-form inference.
  (let [opt (pt :string-loops (fn [] (lower-string-loops opt unit)))
        seeds (when (= :def (:op opt)) (param-seeds-for unit (str (:ns opt) "/" (:name opt))))
        ir1 (pt :pm-bodies (fn [] (reinfer-inline-method-bodies unit opt)))
        ir2 (pt :infer (fn [] (if seeds (reinfer-def unit ir1 seeds) (run-inference unit ir1))))]
    ;; a final const-fold after inference propagates any predicate folded to a
    ;; constant, collapsing the `if` it gates to the taken branch; then inject
    ;; any whole-program :double param hints for the numeric pass.
    ;; Edit chains are fused last: an inferred struct base needs no guard.
    (pt :edit-chains (fn [] (fuse-edit-chains (inject-wp-nhints unit (const-fold ir2)))))))

;; A def with-dl-token marked carries the return type its body proves (:dl-ret),
;; which the back end stamps on its var; one that proves nothing is not stamped.
(defn- with-dl-ret [unit node]
  (if (:dl-token node)
    (if-let [t (def-return-type unit node)] (assoc node :dl-ret t) node)
    node))

;; Full inline + inference (optimize + direct-link).
(defn- optimize-inline [node ctx unit]
  ;; install the record-ctor shapes ONCE on the unit — the inline record fold and
  ;; the back end's direct-ctor emit read it from there (jolt.op-registry holds the
  ;; unit pointer), no separate registries. Protocol methods for devirtualization.
  (let [_ (pt :setup (fn [] (set-record-shapes! unit (record-shapes ctx))
                             (set-protocol-methods! unit (protocol-methods ctx))
                             (begin-growth-budget! node)))
        opt (pt :inline (fn [] (loop [i 0 n (const-fold node)]
                                (reset! (:dirty unit) false)
                                (let [n2 (const-fold (scalar-replace (flatten-lets (inline-node n ctx))))]
                                  (if (and @(:dirty unit) (< i inline-fixpoint-cap))
                                    (recur (inc i) n2)
                                    (do (when (and wp-trace? (pos? i))
                                          (println (str "[inline] " (:ns node) "/" (:name node) " rounds " (inc i))))
                                        n2))))))
        _ (pt :growth (fn [] (end-growth-budget!)))]
    (with-dl-ret unit (infer-optimized unit (pt :loop-fields (fn [] (lower-fixed-map-loops opt)))))))

;; Guarded inlining (the open-world spine, jolt.host/guarded-inline?): the same
;; inline fixpoint, each splice behind a test that the callee's var still holds
;; the fn its stash was taken from (jolt.passes.inline guarded-splice). No
;; inference: the spine never ran it, and nothing here is closed-world.
(defn- optimize-guarded [node ctx unit]
  (let [_ (begin-growth-budget! node)
        opt (loop [i 0 n (const-fold node)]
              (reset! (:dirty unit) false)
              (let [n2 (const-fold (scalar-replace (flatten-lets (inline-node n ctx))))]
                (if (and @(:dirty unit) (< i inline-fixpoint-cap))
                  (recur (inc i) n2)
                  n2)))]
    (end-growth-budget!)
    (pt :string-loops (fn [] (lower-string-loops opt unit)))))

;; Inference mode (release/optimize without direct-link): inference without
;; the inline fixpoint. Record shape + protocol caches are redefinition-safe.
(defn- optimize-inference [node ctx unit]
  (let [_ (pt :setup (fn [] (set-record-shapes! unit (record-shapes ctx))
                             (set-protocol-methods! unit (protocol-methods ctx))))
        opt (pt :fold (fn [] (const-fold node)))]
    (infer-optimized unit opt)))

(defn run-passes
  "All passes, in order. The back end applies this to every analyzed form.

  Three modes, determined by host-contract flags:

  **Full optimization** (passes on + direct-link):
    run inline + flatten + scalar-replace + const-fold to a capped fixpoint —
    inlining exposes map literals to lookups, scalar-replace collapses them,
    which may expose more — then a collection-type inference pass (optionally
    also emitting success diagnostics) that auto-drops the lookup guard where
    the type is proven. This is what every `jolt build` gets, release and --opt
    alike: inlining follows LINKAGE, because a spliced body is sound exactly
    when the callee's var cannot be redefined under it.

  **Inference mode** (passes on, dynamically linked):
    setup record/protocol shapes (redefinition-safe caches), then run const-fold,
    collection-type inference (with seeds if available), and numeric annotate —
    without inline/scalar. Reached by --no-direct-link (or :jolt/build
    {:direct-link false}), where every def stays redefinable and so cannot be
    spliced, but the type inference still holds.

  **Dev/normal** (passes off):
    const-fold + string-loop lowering + numeric annotate. --dev, and the runtime
    compile spine.

  numeric/annotate runs last in all branches (hint-directed fl*/fx* arithmetic);
  it benefits open builds too, so it is not gated on inlining.

  `unit` is the compilation-unit context (jolt.passes.types/new-unit): all inference/
  checking state is per-unit, not module-global. The 2-arg arity makes a fresh unit
  per call, inheriting the published backend's target and debug-locals policy;
  compile-eval calls the 3-arg arity with its current unit so every emit-session
  policy is shared. build/emit-image likewise share their whole-program-seeded unit
  across forms, so param-seeds-for reaches the seeds wp-infer! stashed."
  ;; Non-backend callers get fresh inference state while inheriting the published
  ;; target/debug policy. The backend passes its current unit explicitly, so all
  ;; emit-session policy and whole-program state stay on one unit.
  ([node ctx]
   (let [unit (jolt.passes.types/new-unit)]
     (when-some [current @jolt.op-registry/current-unit-box]
       (reset! (:target unit) @(:target current))
       (reset! (:debug-locals? unit) @(:debug-locals? current)))
     (run-passes node ctx unit)))
  ([node ctx unit]
  ;; INVARIANT (optimize/inference branches): the caller must have published `unit`
  ;; to the back end (set-emit-unit!) so it is @jolt.op-registry/current-unit-box.
  ;; set-record-shapes!/set-protocol-methods! and (:dirty unit) write THIS unit, but
  ;; the back end's direct-ctor emit and the inline pass read the current-unit-box —
  ;; they must be the same object, or the record fold + inline fixpoint silently
  ;; degrade. build/emit-image and the gates all publish then pass the same unit.
  (when ir-validate? (report-ir! "analyze" node))
  (let [node (prepare-and-stash! node ctx)
        ir (cond
             (inline-enabled? ctx) (optimize-inline node ctx unit)
             (inference-enabled? ctx) (optimize-inference node ctx unit)
             (guarded-inline? ctx) (pt :inline (fn [] (optimize-guarded node ctx unit)))
             ;; Dev/normal: const-fold + string loops + numeric only
             :else (pt :fold (fn [] (lower-string-loops (const-fold node) unit))))
        result (pt :numeric (fn [] (numeric/annotate ir)))
        ;; the open-world spine numbers protocol sites for the runtime
        ;; specializer (#1861, jolt.passes.inline number-psites); last, so
        ;; a site a splice copied in is numbered where it landed
        result (if (guarded-inline? ctx) (number-psites result ctx) result)]
    (when ir-validate? (report-ir! "passes" result))
    result)))
