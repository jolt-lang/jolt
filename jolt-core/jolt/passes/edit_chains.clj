(ns jolt.passes.edit-chains
  "Straight-line edit chains on one map. (assoc (assoc m k1 v1) k2 v2)
  evaluates m, k1, v1, edits, then k2, v2 and edits again. When neither edit
  can run user code or throw, the operands may all run first and the edits
  land together: the pairs in one multi-pair assoc, which on an array map
  copies once, or sibling assoc-in paths under one descent of their shared
  prefix, which copies each ancestor once.

  That holds when every key is a keyword, fixnum or char and every map the
  chain edits is nil, an array map with room for its new keys, or (for
  assoc-in) a hash map whose stored keys beside the edited ones are stable
  too. A compile-time proof (facts/native-map-at, or an inferred struct type)
  makes a fused assoc unconditional. Otherwise one guard at the chain's entry
  tests the receivers, and on a miss each original step runs at its original
  place. Either way every operand is evaluated once, in source order.

  assoc-in is a var, so its guard also reads the root once at entry and
  requires the standard one. That is the JVM's order: the outer call's
  function is evaluated before the inner call's operands. A miss runs the
  original calls, which read the root again where they did."
  (:require [jolt.host :refer [seed-callable?]]
            [jolt.ir :as ir]
            [jolt.passes.facts :as facts]
            [jolt.passes.inline :refer [fresh]]))

(defn- unit [] @jolt.op-registry/current-unit-box)

;; jolt-assoc's single-copy clauses take up to four pairs.
(def ^:private max-group 4)
(def ^:private max-assoc-in-steps 8)
(def ^:private max-path 6)

(defn- stable-key? [node]
  (and (= :const (:op node))
       (let [v (:val node)] (or (keyword? v) (char? v) (int? v)))))

(defn- runtime [name args]
  (assoc (ir/invoke (ir/host-ref name) args) :runtime-call (str "jolt-" name)))

;; The edit helpers answer Scheme booleans.
(defn- scheme-bool [name] (assoc (ir/local name) :scheme-bool true))

(defn- core-invoke [nm args]
  (ir/invoke (ir/var-ref "clojure.core" nm) args))

(defn- local-names [names node]
  (let [names (case (:op node)
                :local (conj names (:name node))
                (:let :loop) (into names (map first (:bindings node)))
                :let-values (into names (:names node))
                names)]
    (ir/reduce-ir-children local-names names node)))

(defn- namer
  "Fresh local names that shadow nothing inside head."
  [head]
  (let [taken (local-names #{} head)]
    (fn [] (loop [nm (fresh "#edit")] (if (taken nm) (recur (fresh "#edit")) nm)))))

(defn- with-args [node args] (assoc node :args (vec args)))

(defn- lower
  "One chain as sequential bindings. Each step is {:values [[node path] ...]
  :call (fn [prev reads] node)}: its operands, bound in order, and its
  original call over the previous map and those reads. entry, given the base
  local, answers {:binds :ok} for the guard, or nil when the fused form is
  proven. fused builds the edited map from the guard's answer and every
  step's reads."
  [head base steps entry fused rewrite]
  (let [fresh-name (namer head)
        m (fresh-name)
        guard (when entry (entry (ir/local m) fresh-name))
        fast? (when guard (scheme-bool (:ok guard)))
        last-i (dec (count steps))
        [binds reads prev]
        (reduce
          (fn [[binds reads prev] [i {:keys [values call]}]]
            (let [named (mapv (fn [[v p]] [(fresh-name) (rewrite v p)]) values)
                  step-reads (mapv (comp ir/local first) named)
                  binds (into binds named)
                  reads (conj reads step-reads)]
              (if (and fast? (< i last-i))
                ;; The miss lane performs this step now, before the next
                ;; step's operands, exactly where the original did.
                (let [nm (fresh-name)]
                  [(conj binds [nm (ir/if-node fast? (ir/local m) (call prev step-reads))])
                   reads (ir/local nm)])
                [binds reads prev])))
          [[] [] (ir/local m)]
          (map-indexed vector steps))
        built (fused guard (ir/local m) reads)
        body (if fast?
               (ir/if-node fast? built ((:call (peek steps)) prev (peek reads)))
               built)]
    (ir/let-node (-> [[m base]] (into (:binds guard)) (into binds)) body)))

(defn- grouped-assoc
  "One assoc per max-group pairs, nested in order, as head's call."
  [head m pairs]
  (reduce (fn [acc group] (with-args head (into [acc] cat group)))
          m (partition-all max-group pairs)))

;; --- assoc ------------------------------------------------------------------

(defn- assoc-step? [node]
  (and (= :assoc (facts/map-edit-op node))
       (every? stable-key? (take-nth 2 (rest (:args node))))))

(defn- assoc-chain
  "Steps innermost first as [node path], and the base path, for the assoc
  chain headed at path; nil unless it has two steps over distinct keys."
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

(defn- fuse-assoc [head base steps proven? rewrite]
  (let [step-keys (mapv (fn [[step _]] (vec (take-nth 2 (rest (:args step))))) steps)
        all-keys (into [] cat step-keys)]
    (lower head base
           (mapv (fn [[step path] ks]
                   {:values (mapv (fn [j] [(nth (:args step) (+ 2 (* 2 j)))
                                           (into path [:args (+ 2 (* 2 j))])])
                                  (range (count ks)))
                    :call (fn [prev reads] (with-args step (into [prev] cat (map vector ks reads))))})
                 steps step-keys)
           (when-not proven?
             (fn [m fresh-name]
               (let [ok (fresh-name)
                     kw? (every? (comp keyword? :val) all-keys)]
                 {:ok ok
                  :binds [[ok (runtime "edit-chain-safe?"
                                       [m (ir/const (count all-keys)) (ir/const kw?)])]]})))
           (fn [_ m reads] (grouped-assoc head m (map vector all-keys (into [] cat reads))))
           rewrite)))

;; --- assoc-in ---------------------------------------------------------------

(defn- assoc-in-call? [node]
  (let [f (:fn node)]
    (and (= :invoke (:op node)) (= :var (:op f))
         (= "clojure.core" (:ns f)) (= "assoc-in" (:name f))
         (= 3 (count (:args node)))
         (not (or (:proto node) (:devirt-type node) (:prim-op node))))))

(defn- path-keys
  "The key nodes of a literal path: a vector of keyword, fixnum or char
  constants or locals, which evaluate with no effect and read the same value
  anywhere in a chain with no binder between its calls."
  [node]
  (let [ks (case (:op node)
             :vector (:items node)
             :const (when (vector? (:val node)) (mapv ir/const (:val node)))
             nil)]
    (when (and (seq ks) (<= (count ks) max-path)
               (every? #(or (stable-key? %) (= :local (:op %))) ks))
      (vec ks))))

(defn- same-key? [a b]
  (if (= :local (:op a))
    (and (= :local (:op b)) (= (:name a) (:name b)))
    (and (= :const (:op b)) (= (:val a) (:val b)))))

(defn- path-trie
  "The paths, each [keys step-index], as a trie. A map level is
  {:edges [[key child] ...]} in first-appearance order, the order the original
  edits would add new keys. The last level is {:entries [[key step-index] ...]},
  repeats included. Nil when a level with two edges has a local key, which
  could equal its sibling at run time."
  [paths]
  (if (= 1 (count (ffirst paths)))
    {:entries (mapv (fn [[ks i]] [(first ks) i]) paths)}
    (let [groups (reduce (fn [groups [ks i]]
                           (let [k (first ks)
                                 j (first (keep-indexed (fn [j [g]] (when (same-key? g k) j)) groups))]
                             (if j
                               (update-in groups [j 1] conj [(subvec ks 1) i])
                               (conj groups [k [[(subvec ks 1) i]]]))))
                         [] paths)]
      (when (or (= 1 (count groups)) (every? (comp stable-key? first) groups))
        (let [edges (mapv (fn [[k ps]] [k (path-trie ps)]) groups)]
          (when (every? second edges) {:edges edges}))))))

(defn- assoc-in-chain
  "Steps innermost first as [node path keys], and the base path, for nested
  assoc-in calls headed at path: two or more, with literal paths of one
  length that form a trie."
  [node path]
  (loop [n node p path steps ()]
    (let [ks (when (assoc-in-call? n) (path-keys (second (:args n))))]
      (if (and ks (< (count steps) max-assoc-in-steps))
        (recur (first (:args n)) (conj p :args 0) (conj steps [n p ks]))
        (when (and (>= (count steps) 2)
                   (apply = (map (comp count #(nth % 2)) steps)))
          (when-let [trie (path-trie (map-indexed (fn [i s] [(nth s 2) i]) steps))]
            [p (vec steps) trie]))))))

(defn- room
  "Whether level, nil or a native map, takes the edits of ks, n of them,
  with no user code: each distinct key tested against the same n."
  [level ks n]
  (let [distinct-ks (reduce (fn [out k] (if (some #(same-key? % k) out) out (conj out k))) [] ks)
        test (fn [k] (runtime "edit-key-safe?" [level k (ir/const n)]))]
    (reduce (fn [acc k] (ir/if-node (assoc acc :scheme-bool true) (test k) (ir/const false)))
            (test (first distinct-ks)) (rest distinct-ks))))

(defn- guard-level
  "Bindings that test level and, once it passed, read and test each child.
  Answers [binds ok shape], shape being the trie with each level's local."
  [fresh-name binds ok level trie]
  (let [checked (fn [binds test]
                  (let [ok' (fresh-name)]
                    [(conj binds [ok' (ir/if-node (scheme-bool ok) test (ir/const false))]) ok']))]
    (if-let [entries (:entries trie)]
      (let [[binds ok] (checked binds (room level (map first entries) (count entries)))]
        [binds ok {:level level :entries entries}])
      (let [edges (:edges trie)
            [binds ok] (checked binds (room level (map first edges) (count edges)))]
        (reduce (fn [[binds ok shape] [k child]]
                  ;; get runs only on a map that passed, so it reads natively.
                  (let [c (fresh-name)
                        binds (conj binds [c (ir/if-node (scheme-bool ok)
                                                         (core-invoke "get" [level k])
                                                         (ir/const nil))])
                        [binds ok child-shape] (guard-level fresh-name binds ok (ir/local c) child)]
                    [binds ok (update shape :edges conj [k child-shape])]))
                [binds ok {:level level :edges []}]
                edges)))))

(defn- assoc-in-entry
  "The guard: the standard root, then every map the paths reach, each read
  natively once its parent passed and tested for room for its edits."
  [root trie]
  (fn [m fresh-name]
    (let [ok0 (fresh-name)
          [binds ok shape] (guard-level fresh-name [[ok0 (runtime "assoc-in-root?" [root])]]
                                        ok0 m trie)]
      {:ok ok :binds binds :shape shape})))

(defn- assoc-in-build
  "assoc-in's own recursion over the maps the guard read: each map assoc'd
  its edited children, and a last-level map its edits in order."
  [{:keys [shape]} _ reads]
  (let [assoc-node (fn [args] (core-invoke "assoc" args))
        build (fn build [{:keys [level edges entries]}]
                (let [pairs (if entries
                              (map (fn [[k i]] [k (first (nth reads i))]) entries)
                              (map (fn [[k child]] [k (build child)]) edges))
                      ks (map first pairs)]
                  (if (and (every? stable-key? ks) (apply distinct? (map :val ks)))
                    (grouped-assoc (assoc-node []) level pairs)
                    (reduce (fn [acc [k v]] (assoc-node [acc k v])) level pairs))))]
    (build shape)))

(defn- fuse-assoc-in [head base steps trie rewrite]
  (when-let [link (let [l (seed-callable? nil "clojure.core" "assoc-in" 3)] (when (string? l) l))]
    (lower head base
           (mapv (fn [[step path]]
                   {:values [[(nth (:args step) 2) (into path [:args 2])]]
                    :call (fn [prev [v]] (with-args step [prev (nth (:args step) 1) v]))})
                 steps)
           (assoc-in-entry (assoc (:fn head) :loop-map-procedure link) trie)
           assoc-in-build
           rewrite)))

;; --- the pass ---------------------------------------------------------------

(defn- rewrite [facts node path]
  (let [recur-rewrite #(rewrite facts %1 %2)
        base-of (fn [base-path] (get-in node (subvec base-path (count path))))]
    (or (when (= :invoke (:op node))
          (or (when-let [[base-path steps] (assoc-chain node path)]
                (let [base (base-of base-path)]
                  (fuse-assoc node (rewrite facts base base-path) steps
                              (proven-map? facts base base-path) recur-rewrite)))
              (when-let [[base-path steps trie] (assoc-in-chain node path)]
                (fuse-assoc-in node (rewrite facts (base-of base-path) base-path)
                               steps trie recur-rewrite))))
        (ir/map-ir-children-with-path recur-rewrite node path))))

(defn fuse-edit-chains
  "Rewrite fusable assoc and assoc-in chains in node (see the ns doc)."
  [node]
  (let [u (unit)]
    (if (or @(:seed-mint? u) @(:debug-locals? u))
      node
      (rewrite (facts/body-facts u node) node []))))
