(ns jolt.passes.types.program
  "Bookkeeping of the whole-program fixpoint (jolt.passes.types/wp-infer!): which
  defs it types, the param slots their callers fill, the memo that skips a node
  whose inputs did not move, and the seeds picked from the result. No inference
  walk here; jolt.passes.types drives it and folds each walk's outputs in."
  (:require [jolt.ir :refer [reduce-ir-children]]
            [jolt.host :refer [dl-mark]]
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

(defn- node-binds
  "The local names NODE itself binds."
  [node]
  (case (get node :op)
    (:let :loop) (map first (get node :bindings))
    :let-values (get node :names)
    :fn (cons (get node :name)
              (mapcat (fn [a] (cons (get a :rest) (get a :params))) (get node :arities)))
    :try [(get node :catch-sym)]
    nil))

(defn- bound-in
  "Every local name bound anywhere in NODE."
  [node]
  (letfn [(walk [acc n] (reduce-ir-children walk (into acc (node-binds n)) n))]
    (disj (walk #{} node) nil)))

(defn- untyped-reason
  "Why NODE, a def of a fn, gets no param types from its callers, or nil when it
  does: a body is typed as one fn under one name."
  [node redefined]
  (let [f (get node :init) arities (get f :arities) a (first arities) own (get f :name)]
    (cond
      (next arities) "it has several arities"
      (get a :rest) "it is variadic"
      (contains? redefined (var-key node)) "it is defined more than once"
      (and own (or (some #{own} (get a :params)) (contains? (bound-in (get a :body)) own)))
      "it binds a local of its own name"
      :else nil)))

(defn fn-defs
  "[[node reason] ...] for each def of a fn in NODES, in order; reason says why its
  params are not typed, nil when they are."
  [nodes]
  (let [redefined (wp-redefined nodes)]
    (keep (fn [d] (when (and (= :def (get d :op)) (= :fn (get (get d :init) :op)))
                    [d (untyped-reason d redefined)]))
          nodes)))

;; A call a runtime direct-linked form makes to a fn an earlier direct-linked def
;; stamped (jolt.host/dl-mark): [token type], the token naming that def and the
;; return type its body proved. Not the def being typed: its own var holds the
;; previous definition while it compiles.
(defn dl-call-mark [c env]
  (let [f (:fnode c)]
    (when (and (:var? c) (not= (var-key f) (get env :defining)))
      (dl-mark nil (get f :ns) (get f :name) (:n c)))))

;; what the walk of def K's body knows of the fn itself. :self-* is its own arity,
;; which a nested closure leaves (infer-fn); :own-* is the fn, whose name still
;; means it in there.
(defn self-env [s k]
  {:self-name (:name s) :self-key k :self-params (:self-params s)
   :own-name (:own-name s) :own-key k})

;; var-key -> {:params [names] :body ir} for each fn def typed from its callers.
;; :own-name is the name the fn literal binds to itself, if it has one.
;; :self-params is :params with nil for one the body rebinds, whose name in a
;; self-call may be another value. :rebindable? marks a ^:redef/^:dynamic def: its
;; params are typed by its callers as any fn's are, but a call to it can reach
;; another fn, so its return type says nothing about the call's.
(defn wp-specializable [nodes]
  (reduce (fn [m [d reason]]
            (if reason
              m
              (let [f (get d :init) a (first (get f :arities))
                    bound (bound-in (get a :body))]
                (assoc m (var-key d)
                       {:name (get d :name) :own-name (get f :name)
                        :params (get a :params) :body (get a :body)
                        :self-params (mapv (fn [p] (when-not (contains? bound p) p)) (get a :params))
                        :rebindable? (jolt.ir/closed-world-opt-out? (get d :meta))}))))
          {} (fn-defs nodes)))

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
;; every pass. The memoized and unmemoized passes must produce identical
;; seeds/field types, so an A/B of the two over the same program is the
;; equivalence check.
(def ^:private wp-memo-off? (jolt.host/getenv "JOLT_NO_WP_MEMO"))

;; the keys whose current return types a walk can read (its collected call heads),
;; as a stable set.
(defn- wp-call-keys [calls]
  (reduce (fn [s c] (conj s (nth c 0))) (sorted-set) calls))

(defn wp-entry-matches?
  "Whether the walk entry E (wp-memo-entry) stands for a walk of its node under
  the current inputs: the node's param SEEDS, the return types RETS, the lean
  field types FTYPES and whether self-recursive calls are collected (SELF-REC?).
  It does when every one of them that walk read is unchanged: its seeds, the
  return type of each key it calls, each field type it took from the box, and
  the flag, if any self call or recur consulted it."
  [e seeds rets ftypes self-rec?]
  (and (not wp-memo-off?) (= seeds (:seeds e))
       (or (not (:self-sensitive? e)) (= self-rec? (:self-rec? e)))
       (every? (fn [d] (= (get rets d) (get (:vals e) d))) (:deps e))
       (every? (fn [[fk v]] (= v (get-in ftypes fk))) (:fields e))))

(defn wp-find-entry
  "The entry in HIST, a node's walks newest first, that stands for a walk under
  the current inputs (wp-entry-matches?), or nil. A node's walks are kept across
  the fixpoint's phases and field rounds, so a round that replays the last one's
  trajectory re-walks only the nodes the changed field types reach."
  [hist seeds rets ftypes self-rec?]
  (some (fn [e] (when (wp-entry-matches? e seeds rets ftypes self-rec?) e)) hist))

;; fold one node's walk outputs (fresh or recorded) into the pass accumulator:
;; its return type under its key `rk` (nil for a non-specializable node) and its
;; calls' arg types into the callees' param slots. `counter` is :walked/:skipped.
(defn wp-contribute [acc spec rk ret calls counter]
  (-> acc
      (update counter inc)
      (cond-> rk (assoc-in [:rets rk] ret))
      (update :ptypes wp-accum spec calls)))

;; the entry a fresh walk `r` of a node leaves: what it read (seeds, the return
;; types of the keys it calls, field types, the self-rec flag if a self call
;; consulted it) and what it produced. `prev` is the node's latest earlier entry,
;; whose deps it keeps.
(defn wp-memo-entry [prev rets rk seeds r {:keys [writes escapes fields self-sensitive? self-rec?]}]
  (let [calls (nth r 2)
        deps (cond-> (into (or (:deps prev) (sorted-set)) (wp-call-keys calls))
               rk (conj rk))]
    {:deps deps
     :vals (reduce (fn [m d] (assoc m d (get rets d))) {} deps)
     :seeds seeds :fields fields
     :self-sensitive? self-sensitive? :self-rec? self-rec?
     :ret (when rk (nth r 0)) :calls calls
     :writes writes :escapes escapes}))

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
