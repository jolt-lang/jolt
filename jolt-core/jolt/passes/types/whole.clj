(ns jolt.passes.types.whole
  "The whole-program (closed-world) driver over the inference walk: iterate every
  app def's param and return types to a fixpoint, derive record field types from
  it, and leave the result on the unit for the per-def emit. `jolt build` runs it
  once per build, through wp-infer! or wp-explain!. The bookkeeping it is made of is
  jolt.passes.types.program's and the walk is jolt.passes.types'."
  (:require [jolt.passes.types :refer
             [infer-body set-rtenv! set-vtypes! reset-escapes! collected-escapes collect-pm-rets!
              summarize-defs! *collect-self-rec?* *forced-escapes*]]
            [jolt.passes.types.explain :as explain]
            [jolt.passes.types.fields :refer [literal-field-keys fold-writes every-record]]
            [jolt.passes.types.program :refer
             [var-key wp-specializable wp-empty-ptypes wp-find-entry self-env
              wp-contribute wp-memo-entry wp-pick-seeds]]
            [jolt.passes.types.records :refer
             [*field-type-box* *field-type-reads* derive-field-types hinted-field-types
              shallow-field-type shallow-field-type-rich]]))

;; --- whole-program param-type fixpoint --------------------------------------
;; Re-derive each app fn's param types from its call sites under closed world
;; (--opt), so a record type flows across fn boundaries: a ctor's return type
;; reaches a callee param ((check-tree (make-tree d)) -> node is a Node), and a
;; typed vector's element reaches a HOF closure's param (sum-area's reduce sees a
;; Circle). The back end then bare-indexes a field read and devirtualizes a
;; protocol call at those sites. Only single-fixed-arity fns are specialized;
;; anything called in value position (collected-escapes) keeps :any params —
;; its callers aren't all visible, so a concrete seed would be unsound.

;; type one node: a specializable def `s` under its param seeds, anything else
;; only to harvest its call sites and escapes. A def's evaluated metadata (a :test
;; fn) is code its body does not hold. Answers [r reads]: the walk's [ret node
;; calls] and what it read and wrote besides (wp-memo-entry): its field writes and
;; escapes, which it also adds to the unit's, and the field types it read.
(defn- wp-walk-node [unit node s k seeds]
  (let [writes (atom []) escapes (atom #{}) self-sensitive (atom false) fields (atom {})
        extra {:field-writes writes :escapes escapes :self-sensitive self-sensitive}
        r (binding [*field-type-reads* fields]
            (if s
              (let [r (infer-body unit (:body s) (zipmap (:params s) (map #(or % :any) seeds)) (merge (self-env s k) extra))]
                (if-let [me (get node :meta-expr)]
                  (update r 2 into (nth (infer-body unit me {} extra) 2))
                  r))
              (infer-body unit node {} extra)))]
    (swap! (:escapes unit) into @escapes)
    [r {:writes @writes :escapes @escapes :fields @fields
        :self-sensitive? @self-sensitive :self-rec? *collect-self-rec?*}]))

;; one node's step of wp-pass. ctx is {:unit :spec :ptypes :rets :ftypes}. A node
;; with an earlier walk under the same inputs contributes that walk's outputs and
;; its escapes; any other is walked, and the walk joins its history.
(defn- wp-pass-node [ctx acc i node]
  (let [spec (:spec ctx) rets (:rets ctx)
        k (when (= :def (get node :op)) (var-key node))
        s (and k (get spec k))
        seeds (when s (get (:ptypes ctx) k))
        rk (when s k)
        hist (nth (:hist acc) i)
        old (wp-find-entry hist seeds rets (:ftypes ctx) *collect-self-rec?*)]
    (if old
      (do (swap! (:escapes (:unit ctx)) into (:escapes old))
          (-> (wp-contribute acc spec rk (:ret old) (:calls old) :skipped)
              (assoc-in [:memo i] old)))
      (let [[r reads] (wp-walk-node (:unit ctx) node s k seeds)
            e (wp-memo-entry (first hist) rets rk seeds r reads)]
        (-> (wp-contribute acc spec rk (nth r 0) (nth r 2) :walked)
            (assoc-in [:memo i] e)
            (assoc-in [:hist i] (cons e hist)))))))

;; one fixpoint pass over every top-level node: a specializable def is typed
;; under the current param seeds (so a seeded record flows into the calls it
;; makes) and contributes its return type; any other form is typed only to
;; harvest its call sites and escapes. Returns {:rets :ptypes :memo :hist
;; :walked :skipped}, with ptypes recomputed fresh each pass — :any is absorbing,
;; so accumulating across passes would pin a param at :any before its callers'
;; return types are known. :memo is the entry each node contributed this pass.
;;
;; A node's walk is a pure function of the node and the inputs it reads: its own
;; param seeds, the return types of the keys its calls name, the lean field types
;; it looks up, and *collect-self-rec?* when it makes a self call (pm-rets and
;; record shapes are fixed for the whole solve). The history (:hist, threaded
;; through every pass, phase and field round of a solve) holds each node's walks
;; with those inputs and outputs, so a node with a walk under its current inputs
;; is skipped and contributes the recorded ret/calls/writes/escapes — the same
;; values a fresh walk would produce. Each pass therefore emits exactly the
;; all-node pass's outputs; it just stops re-walking what an earlier walk
;; settled: the part of the graph the last pass did not move (a change reaches
;; one more level of the call graph per pass), the main phase's replay of the
;; priming phase's walks for any node with no self call, and a field round's
;; replay of the last round's trajectory for any node that reads no changed
;; field type.
(defn- wp-pass [unit nodes spec ks ptypes rets hist]
  (let [ctx {:unit unit :spec spec :ptypes ptypes :rets rets :ftypes @(:field-types unit)}]
    (reduce
      (fn [acc [i node]] (wp-pass-node ctx acc i node))
      {:rets {} :ptypes (wp-empty-ptypes spec ks) :memo (vec (repeat (count nodes) nil))
       :hist hist :walked 0 :skipped 0}
      (map-indexed vector nodes))))

;; iterate ptypes/rets to a fixpoint with back-edge collection on or off, from
;; the start state [ptypes rets hist]. Returns [converged? ptypes rets memo hist]
;; so the caller can chain one phase into the next.
;; JOLT_WP_TRACE=1 prints one line per fixpoint iteration and field round, so a
;; build's whole-program cost can be read as walk counts rather than guessed.
;; jolt.host/getenv is referenced fully-qualified rather than :refer'd, and is
;; defined in rt.ss so that it resolves here: this def runs as the seed image
;; loads, ahead of loader.ss. See the note on jolt.passes/ir-validate?.
(def ^:private wp-trace? (jolt.host/getenv "JOLT_WP_TRACE"))
;; A Jacobi pass moves one call-graph hop per round, so a chain of N fns needs up
;; to N rounds, and a change a self-recursive head makes in the MAIN phase travels
;; down the chain through params and back up through return types: two hops per
;; node. A fixed cap stopped such a chain mid-way and dropped every seed. The
;; floor covers bounded lattice widening in a small graph. A caller may pin the cap
;; (:max-rounds, JOLT_WP_MAX_ROUNDS) to exercise the non-convergent path.
(def ^:dynamic ^:private *wp-round-cap* nil)
(defn- wp-round-cap [nodes]
  (or *wp-round-cap* (max 16 (* 2 (count nodes)))))
(defn- wp-iterate [unit nodes spec ks self-rec? [ptypes0 rets0 hist0]]
  ;; escapes accumulate across this fixpoint's passes: every node contributes
  ;; to the first pass, walked or replayed from an earlier phase or round with
  ;; its recorded escapes (wp-pass-node), so that pass collects every one.
  (reset-escapes! unit)
  ;; prev is the state one pass back: a pass that lands on it again is a 2-cycle,
  ;; which no further pass leaves, so the fixpoint stops there, unconverged
  (loop [iter 0 ptypes ptypes0 rets rets0 hist hist0 prev nil]
    (set-rtenv! unit (reduce (fn [m k]
                               (let [v (get rets k)]
                                 (if (and (some? v) (not (:rebindable? (get spec k)))) (assoc m k v) m)))
                             {} ks))
    (let [pass (binding [*collect-self-rec?* self-rec?]
                 (wp-pass unit nodes spec ks ptypes rets hist))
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
      (if (or converged? (>= iter (wp-round-cap nodes))
              (and prev (= new-ptypes (nth prev 0)) (= new-rets (nth prev 1))))
        [converged? new-ptypes new-rets (:memo pass) (:hist pass)]
        (recur (inc iter) new-ptypes new-rets (:hist pass) [ptypes rets])))))

;; inner param-type fixpoint, run with the lean field types held FIXED by the caller.
;; returns [converged? ptypes memo], the memo holding what each node's last walk
;; recorded: an all-node pass over the result would record the same, since a node is
;; skipped only while its inputs are unmoved. The outer field-type loop in wp-solve!
;; re-runs this until field types stabilize, so the param fixpoint converges on its own each round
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
(defn- wp-param-fixpoint [unit nodes spec ks hist]
  (let [primed (wp-iterate unit nodes spec ks false [(wp-empty-ptypes spec ks) {} hist])
        main (wp-iterate unit nodes spec ks true [(nth primed 1) (nth primed 2) (nth primed 4)])]
    [(nth main 0) (nth main 1) (nth main 3) (nth main 4)]))

;; One round of the outer field-type loop: run the (converging) param fixpoint with
;; `ftypes` installed as the lean field types, then derive the field types from the
;; field writes it recorded. `written` is the field keywords the program uses as
;; values, which no site's types account for. Returns {:param-converged?
;; :ft-stable? :sound? :ptypes :ftypes :rich-ftypes} and what they were derived
;; from, {:memo :escaped}.
(defn- wp-field-round [unit nodes spec ks written ftypes hist]
  (reset! (:field-types unit) ftypes)
  (let [[param-converged? new-ptypes memo hist] (wp-param-fixpoint unit nodes spec ks hist)
        {:keys [joins demotes]} (fold-writes (mapcat :writes memo))
        escaped (set (collected-escapes unit))
        demoted (into demotes written)
        joins (if (contains? demoted every-record) {} joins)
        shapes (get @(:config unit) :record-shapes)
        new-ftypes (derive-field-types shapes joins demoted escaped shallow-field-type)
        ft-stable? (= new-ftypes ftypes)]
    {:param-converged? param-converged? :ft-stable? ft-stable?
     :sound? (and param-converged? ft-stable?)
     :ptypes new-ptypes :ftypes new-ftypes
     :rich-ftypes (derive-field-types shapes joins demoted escaped shallow-field-type-rich)
     :memo memo :hist hist :escaped escaped}))

;; Install the outcome of the last field round on the unit.
(defn- wp-install-result! [unit nodes spec ks round]
  (let [sound? (:sound? round)
        new-ptypes (:ptypes round)
        seed-ptypes (if sound?
                      new-ptypes
                      (reduce (fn [m k] (assoc m k (vec (repeat (count (get m k)) :any))))
                              new-ptypes ks))]
    (reset! (:field-types unit) (if sound? (:ftypes round) {}))
    (reset! (:rich-field-types unit) (if sound? (:rich-ftypes round) {}))
    ;; An unconverged run leaves the per-form emit as if no fixpoint had run. The
    ;; return types its last pass installed (wp-iterate set-rtenv!) are a
    ;; pre-fixpoint estimate, narrower than the truth: a fn read as returning
    ;; :double there would unbox a result that can be anything.
    (when-not sound?
      (set-rtenv! unit {})
      (reset! (:pm-rets unit) {}))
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
    (reset! (:wp-num-seeds unit) (wp-pick-seeds spec ks seed-ptypes (fn [t] (= t :double))))))

(defn- round-cap-opt [opts]
  (let [cap (get opts :max-rounds)]
    (when-not (or (nil? cap) (and (integer? cap) (not (neg? cap))))
      (throw (ex-info ":max-rounds must be a non-negative integer" {:max-rounds cap})))
    cap))

(defn- wp-solve!
  "Type the program of NODES and install the result on UNIT (wp-infer!). Answers
  the last round and its inputs, which is what a report is made of. OPTS
  :max-rounds caps each param fixpoint phase's passes after its first."
  [unit nodes opts]
  ;; the walk reads the unit's lean field types (reset per round below) for untagged
  ;; record fields; the box is the atom, so a reset each round is seen by the reads.
  (binding [*field-type-box* (:field-types unit)
            *wp-round-cap* (round-cap-opt opts)
            *forced-escapes* (set (get opts :escapes))]
    ;; what an earlier run on this unit derived is no input to this one: its
    ;; return types and field types would type the pm-rets walk below
    (set-rtenv! unit {})
    (set-vtypes! unit {})
    (reset! (:field-types unit) {})
    (reset! (:rich-field-types unit) {})
    (reset! (:clone-double-ret unit) #{})
    (reset! (:wp-converged? unit) nil)
    (collect-pm-rets! unit nodes)
    (let [spec (wp-specializable nodes)
          ks (keys spec)
          shapes (get @(:config unit) :record-shapes)
          written (literal-field-keys nodes shapes)
          hinted (hinted-field-types shapes)]
      (summarize-defs! unit nodes spec)
      ;; OUTER loop over field types: run the (converging) param fixpoint with the
      ;; current field types installed, derive field types from the converged pass's
      ;; ctor-site joins, repeat until field types stabilize. Separating the loops
      ;; keeps the param fixpoint monotone (record-type-from-entry sees a fixed
      ;; lean field types each round); field types converge in ~2 rounds because a
      ;; record's ctor-arg join depends on the record TAG (intrinsic) not on field
      ;; types. Only when BOTH the param fixpoint AND field types have converged do we
      ;; trust the result — otherwise we widen every param to :any and drop field
      ;; types (a pre-fixpoint is more specific than the truth, so unsound to seed).
      ;; The first round takes the program's ^Record field hints for true. A hint the
      ;; writes refute can take another down with it, a record more per round.
      (loop [ft-iter 0 ftypes hinted hist (vec (repeat (count nodes) nil))]
        (let [round (wp-field-round unit nodes spec ks written ftypes hist)]
          (when wp-trace?
            (println (str "[wp] field round " ft-iter " params-converged? " (:param-converged? round)
                          " fields-stable? " (:ft-stable? round) " field-types " (count (:ftypes round)))))
          (if (or (:sound? round) (>= ft-iter (+ 8 (count hinted))))
            (do (wp-install-result! unit nodes spec ks round)
                (reset! (:wp-converged? unit) (boolean (:sound? round)))
                ;; summaries stand only beside a converged result, and only for
                ;; fns every use of which is a direct call
                (if (:sound? round)
                  (swap! (:fn-summaries unit) #(apply dissoc % (collected-escapes unit)))
                  (reset! (:fn-summaries unit) {}))
                (assoc round :nodes nodes :spec spec :shapes shapes :written written))
            (recur (inc ft-iter) (:ftypes round) (:hist round))))))))

(defn wp-infer!
  "Run the closed-world param-type fixpoint over the unit's analyzed top-level
  nodes and stash the resulting per-def seed maps (read via param-seeds-for).
  record-shapes / protocol-methods must already be installed. Idempotent — resets
  the seed box; called once per build before per-form emit. Answers whether the
  fixpoint converged: nothing is seeded when it did not. OPTS :max-rounds
  overrides the fixpoint's round cap."
  ([unit nodes] (wp-infer! unit nodes nil))
  ([unit nodes opts] (:sound? (wp-solve! unit nodes opts))))

(defn wp-explain!
  "wp-infer!, answering a report of the type each fn param and record field got,
  with the reason for each that got none (jolt.passes.types.explain)."
  ([unit nodes] (wp-explain! unit nodes nil))
  ([unit nodes opts] (explain/report (wp-solve! unit nodes opts))))

(defn wp-converged?
  "Whether the last wp-infer!/wp-explain! on UNIT converged; nil when none ran."
  [unit]
  @(:wp-converged? unit))
