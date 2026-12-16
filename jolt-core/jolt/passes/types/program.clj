(ns jolt.passes.types.program
  "Bookkeeping of the whole-program fixpoint (jolt.passes.types/wp-infer!): which
  defs it types, the param slots their callers fill, the memo that skips a node
  whose inputs did not move, and the seeds picked from the result. No inference
  walk here; jolt.passes.types drives it and folds each walk's outputs in."
  (:require [jolt.ir]
            [jolt.passes.types.lattice :refer [join]]))

(defn var-key
  "\"ns/name\" of a :var, :the-var or :def node."
  [node]
  (str (get node :ns) "/" (get node :name)))

;; the keys more than one top-level def gives a value: which definition a call
;; reaches depends on when it runs, so no one body types them.
(defn- wp-redefined [nodes]
  (second (reduce (fn [[seen dup] d]
                    (if (and (= :def (get d :op)) (get d :init))
                      (let [k (var-key d)]
                        (if (contains? seen k) [seen (conj dup k)] [(conj seen k) dup]))
                      [seen dup]))
                  [#{} #{}] nodes)))

;; var-key -> {:params [names] :body ir} for each single-fixed-arity fn def.
;; :rebindable? marks a ^:redef/^:dynamic one: its params are typed by its
;; callers as any fn's are, but a call to it can reach another fn, so its return
;; type says nothing about the call's.
(defn wp-specializable [nodes]
  (let [redefined (wp-redefined nodes)]
    (reduce (fn [m d]
              (if (and (jolt.ir/single-fixed-arity-fn-def? d)
                       (not (contains? redefined (var-key d))))
                (let [a (first (get (get d :init) :arities))]
                  (assoc m (var-key d)
                         {:name (get d :name) :params (get a :params) :body (get a :body)
                          :rebindable? (jolt.ir/closed-world-opt-out? (get d :meta))}))
                m))
            {} nodes)))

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
