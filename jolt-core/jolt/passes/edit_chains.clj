(ns jolt.passes.edit-chains
  "Straight-line edit chains on one map, nested directly or threaded through
  single-use bindings of one non-letrec let. (assoc (assoc m k1 v1) k2 v2)
  evaluates m, k1, v1, edits, then k2, v2 and edits again. When no edit can
  run user code or throw, the edits may wait while later operands (and any
  unrelated let bindings between steps) run, and land together: assoc, dissoc
  and update steps on distinct keys as one multi-pair assoc and one multi-key
  dissoc, which on an array map copy once each, or sibling assoc-in paths
  under one descent of their shared prefix, which copies each ancestor once.

  An update's updater is user code, so it still runs at its step's place. Its
  argument is the base map's value for the key, since no earlier step of a
  chain over distinct keys touched it. update is a var, so a chain with one
  tests update's root at entry, like assoc-in's below. Within a let-threaded
  chain, update may appear only in the first slot's group so that entry read
  stays where unfused code reads it.

  Every such chain in a let fuses, interleaved ones included: each chain's
  bindings sit where its steps were. A linked run with a repeated key is cut
  into the longest segments over distinct keys that save a copy.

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
  "One chain as sequential bindings, in parts: {:entry binds :steps [binds
  ...] :result node}. :entry binds the base and the guard; each step's binds
  run at that step's own place, and :result is the edited map. A caller may
  put other bindings between the parts (see rewrite-let); as-let joins them.
  Each step is {:values [[node path] ...] :call (fn [prev reads] node) :fast
  (fn [m reads] node)}: its operands, bound in order; its original call over
  the previous map and those reads; and, optionally, a value the fused form
  needs computed at the step's own place (an updater's call). entry, given
  the base local, answers {:binds :ok} for the guard, or nil when the fused
  form is proven. fused builds the edited map from the guard's answer, the
  base and each step's {:reads :fast}."
  [head base steps entry fused rewrite]
  (let [fresh-name (namer head)
        m (fresh-name)
        guard (when entry (entry (ir/local m) fresh-name))
        fast? (when guard (scheme-bool (:ok guard)))
        last-i (dec (count steps))
        [step-binds reads prev]
        (reduce
          (fn [[step-binds reads prev] [i {:keys [values call fast]}]]
            (let [named (mapv (fn [[v p]] [(fresh-name) (rewrite v p)]) values)
                  step-reads (mapv (comp ir/local first) named)
                  binds named
                  fast-name (when fast (fresh-name))
                  binds (cond-> binds
                          fast (conj [fast-name (let [v (fast (ir/local m) step-reads)]
                                                  (if fast? (ir/if-node fast? v (ir/const nil)) v))]))
                  reads (conj reads {:reads step-reads :fast (some-> fast-name ir/local)})]
              (if (and fast? (< i last-i))
                ;; The miss lane performs this step now, before the next
                ;; step's operands, exactly where the original did.
                (let [nm (fresh-name)]
                  [(conj step-binds (conj binds [nm (ir/if-node fast? (ir/local m) (call prev step-reads))]))
                   reads (ir/local nm)])
                [(conj step-binds binds) reads prev])))
          [[] [] (ir/local m)]
          (map-indexed vector steps))
        built (fused guard (ir/local m) reads)]
    {:entry (into [[m base]] (:binds guard))
     :steps step-binds
     :result (if fast?
               (ir/if-node fast? built ((:call (peek steps)) prev (:reads (peek reads))))
               built)}))

(defn- as-let [{:keys [entry steps result]}]
  (ir/let-node (into entry cat steps) result))

(defn- grouped
  "One call of core function nm per max-group groups of args, nested in order."
  [nm m groups]
  (reduce (fn [acc group] (core-invoke nm (into [acc] cat group)))
          m (partition-all max-group groups)))

;; --- assoc, dissoc and update -----------------------------------------------

(defn- update-root [node]
  (let [link (seed-callable? nil "clojure.core" "update" (count (:args node)))]
    (when (string? link) (assoc (:fn node) :loop-map-procedure link))))

(defn- edit-step
  "{:op :keys} for an assoc, dissoc or update of literal keyword, fixnum or
  char keys, or nil. An update needs its root linked, to test it at entry."
  [node]
  (when-let [op (facts/map-edit-op node)]
    (let [args (:args node)
          ks (case op
               :assoc (take-nth 2 (rest args))
               :dissoc (rest args)
               :update [(second args)])]
      (when (and (seq ks) (every? stable-key? ks)
                 (or (not= op :update) (update-root node)))
        {:op op :keys (vec ks)}))))

(defn- copies
  "How many copies the fused form makes: one per max-group keys added, and
  one per max-group keys dissoc'd."
  [steps]
  (let [n (fn [pred] (count (mapcat (fn [[_ _ {:keys [op keys]}]] (when (pred op) keys)) steps)))
        groups (fn [k] (quot (+ k (dec max-group)) max-group))]
    (+ (groups (n #{:assoc :update})) (groups (n #{:dissoc})))))

(defn- unwind-edits [node path]
  (loop [n node p path steps ()]
    (if-let [step (edit-step n)]
      (recur (first (:args n)) (conj p :args 0) (conj steps [n p step]))
      [n p (vec steps)])))

(defn- valid-chain? [steps]
  (let [ks (mapcat (fn [[_ _ s]] (map :val (:keys s))) steps)]
    (and (>= (count steps) 2) (apply distinct? ks)
         (< (copies steps) (count steps)))))

(defn- edit-chain
  "Steps innermost first as [node path step], and the base path, for the
  edit chain headed at path; nil unless it has two steps over distinct keys
  and fusing saves a copy. A dissoc beside an assoc still copies twice."
  [node path]
  (let [[_ base-path steps] (unwind-edits node path)]
    (when (valid-chain? steps)
      [base-path steps])))

(defn- once
  "A thunk that calls f the first time and answers that value after."
  [f]
  (let [v (volatile! ::unset)]
    (fn [] (let [x @v] (if (= ::unset x) (vreset! v (f)) x)))))

(defn- proven-map? [facts base base-path]
  (or (= :struct (:hint base))
      (some? (facts/native-map-at (facts) base-path))))

(defn- chain-step
  "The lowering of one step. An update's updater runs at the step's place on
  the base map's value for its key: no earlier step touches that key."
  [[node path {:keys [op keys]}]]
  (let [args (:args node)
        operand (fn [i] [(nth args i) (into path [:args i])])]
    (case op
      :assoc {:values (mapv operand (range 2 (count args) 2))
              :call (fn [prev reads] (with-args node (into [prev] cat (map vector keys reads))))}
      :dissoc {:values []
               :call (fn [prev _] (with-args node (into [prev] keys)))}
      ;; A var updater reads its root with no effect, so it stays a call
      ;; head the emitter can open-code, as (inc x) is.
      :update (let [f (nth args 2)
                    var-f? (= :var (:op f))
                    first-value (if var-f? 3 2)]
                {:values (mapv operand (range first-value (count args)))
                 :call (fn [prev reads]
                         (with-args node (into [prev (first keys)] (if var-f? (cons f reads) reads))))
                 :fast (fn [m reads]
                         (let [[f extras] (if var-f? [f reads] [(first reads) (rest reads)])]
                           (ir/invoke f (into [(core-invoke "get" [m (first keys)])] extras))))}))))

(defn- fuse-edits
  "The fused form: every new value in step order through multi-pair assoc,
  then every dissoc'd key. Edits of distinct keys commute, so this is the
  chain's map, keys in the same order."
  [steps]
  (fn [_ m reads]
    (let [pairs (mapcat (fn [[_ _ {:keys [op keys]}] {r :reads f :fast}]
                          (case op
                            :assoc (map vector keys r)
                            :update [[(first keys) f]]
                            :dissoc nil))
                        steps reads)
          gone (mapcat (fn [[_ _ {:keys [op keys]}]] (when (= op :dissoc) keys)) steps)]
      (grouped "dissoc" (grouped "assoc" m pairs) (map vector gone)))))

(defn- fuse-chain [head base steps proven? rewrite]
  (let [added (mapcat (fn [[_ _ {:keys [op keys]}]] (when (not= op :dissoc) keys)) steps)
        roots (keep (fn [[node _ {:keys [op]}]] (when (= op :update) (update-root node))) steps)
        ;; The fused form adds every key before it drops any, so its peak
        ;; count can pass the array limit where the chain's never did, and
        ;; the result would be a hash map with another order. A proven map
        ;; of unknown size still needs the room test then.
        sized? (and proven? (or (empty? added) (not-any? (fn [[_ _ {:keys [op]}]] (= op :dissoc)) steps)))]
    (lower head base (mapv chain-step steps)
           (when-not (and sized? (empty? roots))
             (fn [m fresh-name]
               (let [ok (fresh-name)
                     receiver (if sized?
                                (ir/const true)
                                (runtime "edit-chain-safe?"
                                         [m (ir/const (count added))
                                          (ir/const (every? (comp keyword? :val) added))]))]
                 {:ok ok
                  ;; Every update step names the same var: one read suffices.
                  :binds [[ok (if-let [root (first roots)]
                                (ir/if-node (assoc (runtime "update-root?" [root]) :scheme-bool true)
                                            receiver (ir/const false))
                                receiver)]]})))
           (fuse-edits steps)
           rewrite)))

;; --- let-threaded chains ----------------------------------------------------

(defn- let-binder-slot [let-path binder]
  (let [n (count let-path)]
    (when (and (= (count binder) (+ n 3))
               (= :bindings (nth binder n))
               (= 0 (peek binder))
               (= let-path (subvec binder 0 n)))
      (nth binder (inc n)))))

(defn- link-prev
  "The earlier slot index in slots that this slot's edit group links to, or nil.
  An update step never links backward so its entry root check stays where the
  slot runs."
  [facts uses path slots unwound]
  (let [[base bp steps] unwound]
    (when (and (seq steps) (= :local (:op base))
               (not-any? #(= :update (:op (nth % 2))) steps))
      (let [binder (facts/binding-at (facts) bp)
            j (when binder (let-binder-slot path binder))]
        (when (and j (< j (count slots)) (= bp (get (uses) binder))
                   (seq (:steps (nth slots j))))
          j)))))

(defn- linked-runs
  "Every maximal run of slots linked by single-use bindings, in slot order.
  Each slot links to at most one later slot (its binding has one use), so
  the runs are disjoint."
  [slots]
  (let [next-of (into {} (keep (fn [{:keys [slot prev]}] (when prev [prev slot]))) slots)]
    (keep (fn [{:keys [slot prev]}]
            (when (and (nil? prev) (contains? next-of slot))
              (loop [s slot acc []]
                (let [acc (conj acc (nth slots s))]
                  (if-let [n (get next-of s)] (recur n acc) acc)))))
          slots)))

(defn- run-keys [run] (mapcat (fn [{:keys [steps]}] (mapcat (fn [[_ _ s]] (map :val (:keys s))) steps)) run))

(defn- segments
  "A run cut into fusable segments: from each start, the longest prefix whose
  keys are distinct and that saves a copy. A start with none moves on one
  slot. A segment after the first starts on the map an earlier slot's
  binding names, which that slot builds whether it fused or not."
  [run]
  (loop [run (vec run) out []]
    (if (< (count run) 2)
      out
      (let [distinct-n (loop [n 0 seen #{}]
                         (if (= n (count run))
                           n
                           (let [ks (run-keys [(nth run n)])]
                             (if (and (apply distinct? (or (seq ks) [nil])) (not-any? seen ks))
                               (recur (inc n) (into seen ks))
                               n))))
            n (first (filter #(valid-chain? (vec (mapcat :steps (subvec run 0 %))))
                             (range distinct-n 1 -1)))]
        (if n
          (recur (subvec run n) (conj out (subvec run 0 n)))
          (recur (subvec run 1) out))))))

(defn- let-chains
  "Every fusable single-use edit chain inside a non-letrec :let at path, as
  disjoint runs of slots. An update may appear only in a run's first slot;
  a later update starts a new run rather than linking to an earlier binding."
  [facts uses node path]
  (let [bindings (:bindings node)
        nb (count bindings)
        slots (reduce
                (fn [slots s]
                  (let [[expr epath] (if (< s nb)
                                       [(second (nth bindings s)) (conj path :bindings s 1)]
                                       [(:body node) (conj path :body)])
                        [base bp steps :as unwound] (unwind-edits expr epath)
                        prev (link-prev facts uses path slots unwound)]
                    (conj slots {:slot s :base base :base-path bp :steps steps :prev prev})))
                [] (range (inc nb)))]
    (mapcat segments (linked-runs slots))))

(defn- slot-binds
  "Each slot of run mapped to the fused chain's bindings that run there: the
  entry with the first slot, each step's with the slot that holds it."
  [run {:keys [entry steps]}]
  (let [counts (map (comp count :steps) run)
        groups (map (fn [start n] (into [] cat (subvec steps start (+ start n))))
                    (reductions + 0 counts) counts)]
    (zipmap (map :slot run)
            (cons (into entry (first groups)) (rest groups)))))

(defn- rewrite-let
  "Fuse every let-threaded chain in node. Each chain's bindings go where its
  steps were, so the let's other bindings, other chains' among them, keep
  their place between them; its result is bound to the name its last slot
  bound, or is the body."
  [facts uses node path recur-rewrite]
  (when (and (not (:letrec node)) (seq (:bindings node)))
    (when-let [runs (seq (let-chains facts uses node path))]
      (let [bindings (:bindings node)
            nb (count bindings)
            [placed ends]
            (reduce (fn [[placed ends] run]
                      (let [{:keys [base base-path]} (first run)
                            parts (fuse-chain node (recur-rewrite base base-path)
                                              (vec (mapcat :steps run))
                                              (proven-map? facts base base-path) recur-rewrite)]
                        [(merge placed (slot-binds run parts))
                         (assoc ends (:slot (peek run)) (:result parts))]))
                    [{} {}] runs)
            out-binds (into []
                            (mapcat (fn [i]
                                      (let [[nm init] (nth bindings i)]
                                        (if-let [binds (placed i)]
                                          (cond-> binds (ends i) (conj [nm (ends i)]))
                                          [[nm (recur-rewrite init (conj path :bindings i 1))]]))))
                            (range nb))]
        (if-let [body-binds (placed nb)]
          (assoc node :bindings (into out-binds body-binds) :body (ends nb))
          (assoc node :bindings out-binds
                      :body (recur-rewrite (:body node) (conj path :body))))))))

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
                              (map (fn [[k i]] [k (first (:reads (nth reads i)))]) entries)
                              (map (fn [[k child]] [k (build child)]) edges))
                      ks (map first pairs)]
                  (if (and (every? stable-key? ks) (apply distinct? (map :val ks)))
                    (grouped "assoc" level pairs)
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

(defn- rewrite [facts uses node path]
  (let [recur-rewrite #(rewrite facts uses %1 %2)
        base-of (fn [base-path] (get-in node (subvec base-path (count path))))]
    (or (case (:op node)
          :invoke
          (or (when-let [[base-path steps] (edit-chain node path)]
                (let [base (base-of base-path)]
                  (as-let (fuse-chain node (rewrite facts uses base base-path) steps
                                      (proven-map? facts base base-path) recur-rewrite))))
              (when-let [[base-path steps trie] (assoc-in-chain node path)]
                (some-> (fuse-assoc-in node (rewrite facts uses (base-of base-path) base-path)
                               steps trie recur-rewrite)
                        as-let)))
          :let (rewrite-let facts uses node path recur-rewrite)
          nil)
        (ir/map-ir-children-with-path recur-rewrite node path))))

(defn fuse-edit-chains
  "Rewrite fusable map edit and assoc-in chains in node (see the ns doc)."
  [node]
  (let [u (unit)]
    (if (or @(:seed-mint? u) @(:debug-locals? u))
      node
      ;; Facts are a whole-body analysis and most bodies hold no chain, so
      ;; they are computed the first time a found chain asks for them.
      ;; A memoizing thunk, not a delay: delays are not wired up on gambit,
      ;; and the compiler runs there too.
      (let [facts (once #(facts/body-facts u node))]
        (rewrite facts (once #(facts/single-uses (facts))) node [])))))
