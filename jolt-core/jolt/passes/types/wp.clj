(ns jolt.passes.types.wp
  "Bookkeeping for the whole-program param-type fixpoint (jolt.passes.types
  wp-infer!, which drives it): which defs are specializable, the param slots
  their callers' arg types join into, the per-node walk memo that lets a pass
  skip a node whose inputs did not move, the ctor-site ops replayed after
  convergence, and the seed maps picked from the converged types. Pure over
  the lattice and the unit's accumulators — no inference walk."
  (:require [jolt.ir :refer [single-fixed-arity-fn-def?]]
            [jolt.passes.types.lattice :refer [join]]
            [jolt.passes.types.records :refer [join-ctor-args]]))

;; var-key -> {:params [names] :body ir} for each single-fixed-arity fn def.
(defn wp-specializable [nodes]
  (reduce (fn [m d]
            (let [f (get d :init)]
              (if (single-fixed-arity-fn-def? d)
                (let [a (first (get f :arities))]
                  (assoc m (str (get d :ns) "/" (get d :name))
                         {:name (get d :name) :params (get a :params) :body (get a :body)}))
                m)))
          {} nodes))

(defn wp-empty-ptypes [spec ks]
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
(def wp-memo-off? (jolt.host/getenv "JOLT_NO_WP_MEMO"))

;; the keys whose current return types a walk can read (its collected call heads),
;; as a stable set.
(defn- wp-call-keys [calls]
  (reduce (fn [s c] (conj s (nth c 0))) (sorted-set) calls))

(defn wp-skippable?
  "Whether a node whose last walk recorded `old` can skip this pass: its seeds and
  every return type its walk read are unchanged since."
  [old seeds rets]
  (and (not wp-memo-off?) old (= seeds (:seeds old))
       (every? (fn [d] (= (get rets d) (get (:vals old) d))) (:deps old))))

;; fold one node's walk outputs (fresh or recorded) into the pass accumulator:
;; its return type under its key `rk` (nil for a non-specializable node) and its
;; calls' arg types into the callees' param slots. `counter` is :walked/:skipped.
(defn wp-contribute [acc spec rk ret calls counter]
  (-> acc
      (update counter inc)
      (cond-> rk (assoc-in [:rets rk] ret))
      (update :ptypes wp-accum spec calls)))

;; the memo entry a fresh walk `r` of a node leaves for the next pass.
(defn wp-memo-entry [old rets rk seeds r cells]
  (let [calls (nth r 2)
        deps (cond-> (into (or (:deps old) (sorted-set)) (wp-call-keys calls))
               rk (conj rk))]
    {:deps deps
     :vals (reduce (fn [m d] (assoc m d (get rets d))) {} deps)
     :seeds seeds :ret (when rk (nth r 0)) :calls calls
     :join-ops @(nth cells 0) :demotes @(nth cells 1)}))

;; install the ctor ops the param fixpoint's last pass recorded for each node.
;; A node's ops are from its last walk; a node the last pass skipped had its
;; inputs unmoved since that walk, so the replay is exactly the accumulator an
;; all-node pass would have left — but folded once, after convergence, instead
;; of once per pass (the passes themselves no longer touch the accumulator, and
;; nothing reads it until the outer field loop does).
(defn wp-replay-ctor-ops! [unit memo]
  (reset! (:wp-field-joins unit) {})
  (reset! (:wp-field-demote unit) #{})
  (doseq [m memo]
    (when m
      (doseq [[vk fields ats] (:join-ops m)]
        (swap! (:wp-field-joins unit) join-ctor-args vk fields ats))
      (doseq [ck (:demotes m)] (swap! (:wp-field-demote unit) conj ck)))))

(defn wp-pick-seeds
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
