(ns jolt.passes.edit-chains
  "Straight-line assoc chains on one map. (assoc (assoc m k1 v1) k2 v2)
  evaluates m, k1, v1, edits, then k2, v2 and edits again. When neither edit
  can run user code or throw, the operands may all run first and the pairs
  land in one multi-pair assoc, which on an array map copies once.

  That holds when every key is a distinct keyword, fixnum or char literal and
  the receiver is nil or a native map whose keys are scalars. A compile-time
  proof (facts/native-map-at, or an inferred struct type) makes the fused call
  unconditional. Otherwise jolt-edit-chain-safe? tests the receiver once at
  the chain's entry; on a miss each original step runs at its original place.
  Either way every operand is evaluated once, in source order."
  (:require [jolt.ir :as ir]
            [jolt.passes.facts :as facts]
            [jolt.passes.inline :refer [fresh]]))

(defn- unit [] @jolt.op-registry/current-unit-box)

;; jolt-assoc's single-copy clauses take up to four pairs.
(def ^:private max-group 4)

(defn- stable-key? [node]
  (and (= :const (:op node))
       (let [v (:val node)] (or (keyword? v) (char? v) (int? v)))))

(defn- assoc-step? [node]
  (and (= :assoc (facts/map-edit-op node))
       (every? stable-key? (take-nth 2 (rest (:args node))))))

(defn- chain
  "[base-path steps] for the assoc chain headed at path, steps innermost
  first as [node path]; nil unless it has two steps over distinct keys."
  [node path]
  (loop [n node p path steps ()]
    (if (assoc-step? n)
      (recur (first (:args n)) (conj p :args 0) (conj steps [n p]))
      (let [ks (mapcat (fn [[s _]] (map :val (take-nth 2 (rest (:args s))))) steps)]
        (when (and (>= (count steps) 2) (apply distinct? ks))
          [p (vec steps)])))))

(defn- proven-map? [facts base base-path]
  (or (= :struct (:hint base))
      (some? (facts/native-map-at facts base-path))))

(defn- local-names [names node]
  (let [names (case (:op node)
                :local (conj names (:name node))
                (:let :loop) (into names (map first (:bindings node)))
                :let-values (into names (:names node))
                names)]
    (ir/reduce-ir-children local-names names node)))

(defn- with-args [node args] (assoc node :args (vec args)))

(defn- grouped-assoc
  "One assoc per max-group pairs, nested in order, as head's call."
  [head m pairs]
  (reduce (fn [acc group] (with-args head (into [acc] cat group)))
          m (partition-all max-group pairs)))

(defn- fuse [head base steps proven? rewrite]
  (let [taken (local-names #{} head)
        fresh-name (fn [] (loop [nm (fresh "#edit")] (if (taken nm) (recur (fresh "#edit")) nm)))
        m (fresh-name)
        fast (when-not proven? (fresh-name))
        ;; jolt-edit-chain-safe? answers a Scheme boolean.
        fast? (when fast (assoc (ir/local fast) :scheme-bool true))
        last-i (dec (count steps))
        [binds pairs prev]
        (reduce
          (fn [[binds pairs prev] [i [step path]]]
            (let [step-pairs (mapv (fn [j [k v]]
                                     (let [nm (fresh-name)]
                                       [k v nm (into path [:args (+ 2 (* 2 j))])]))
                                   (range) (partition 2 (rest (:args step))))
                  binds (into binds (map (fn [[_ v nm vpath]] [nm (rewrite v vpath)])) step-pairs)
                  read-pairs (mapv (fn [[k _ nm]] [k (ir/local nm)]) step-pairs)
                  pairs (into pairs read-pairs)]
              (if (and fast (< i last-i))
                ;; The miss lane performs this step now, before the next
                ;; step's operands, exactly where the original did.
                (let [nm (fresh-name)
                      edit (with-args step (into [prev] cat read-pairs))]
                  [(conj binds [nm (ir/if-node fast? (ir/local m) edit)])
                   pairs (ir/local nm)])
                [binds pairs prev])))
          [[] [] (ir/local m)]
          (map-indexed vector steps))
        fused (grouped-assoc head (ir/local m) pairs)
        body (if fast
               (let [[last-step _] (peek steps)
                     last-pairs (subvec pairs (- (count pairs) (quot (dec (count (:args last-step))) 2)))]
                 (ir/if-node fast? fused
                             (with-args head (into [prev] cat last-pairs))))
               fused)
        guard (when fast
                (let [n (count pairs)
                      kw? (every? (comp keyword? :val first) pairs)]
                  [fast (assoc (ir/invoke (ir/host-ref "edit-chain-safe?")
                                          [(ir/local m) (ir/const n) (ir/const kw?)])
                               :runtime-call "jolt-edit-chain-safe?")]))]
    (ir/let-node (cond-> [[m base]] guard (conj guard) true (into binds)) body)))

(defn- rewrite [facts node path]
  (if-let [[base-path steps] (when (= :invoke (:op node)) (chain node path))]
    (let [base (get-in node (subvec base-path (count path)))
          proven? (proven-map? facts base base-path)]
      (fuse node (rewrite facts base base-path) steps proven? #(rewrite facts %1 %2)))
    (ir/map-ir-children-with-path #(rewrite facts %1 %2) node path)))

(defn fuse-edit-chains
  "Rewrite fusable assoc chains in node (see the ns doc)."
  [node]
  (let [u (unit)]
    (if (or @(:seed-mint? u) @(:debug-locals? u))
      node
      (rewrite (facts/body-facts u node) node []))))
