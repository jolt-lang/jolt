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
  argument is the key's value before the step: the base map's for the key's
  first edit, else the value the update before it left, so updates of one
  key thread their value and land as one assoc. update is a var, so a chain
  with one tests update's root at entry, like assoc-in's below. In a
  let-threaded chain, a later slot's update reads the root where its slot
  runs, as the original does; if it changed there, the edits so far land and
  the original calls take over from that slot.

  Every such chain in a let fuses, interleaved ones included: each chain's
  bindings sit where its steps were. A linked run whose keys repeat other
  than through updates is cut into the longest segments that fuse and save a
  copy.

  cond-> threads its map the same way, through (if test (edit g ...) g)
  slots. A clause's test runs where it did and its edits land only if it
  held: the fused form passes each key a flag to assoc-when/dissoc-when.

  That holds when every key is a keyword, fixnum or char and every map the
  chain edits is nil, an array map with room for its new keys, or (for
  updates of one local key) a vector the key indexes, or (for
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

(defn- flag-steps
  "steps with each cond-> clause's edit carrying its clause's flag, a Scheme
  boolean local named by flags, and its original call skipped when that fails."
  [steps flags]
  (mapv (fn [{:keys [test] :as step}]
          (if test
            (let [flag (scheme-bool (flags (:path test)))]
              (-> step
                  (assoc :flag flag)
                  (update :call (fn [call]
                                  (fn [prev reads]
                                    (ir/if-node flag (call prev reads) prev))))))
            step))
        steps))

(defn- opens-clause?
  "Whether step i is the first edit of its cond-> clause."
  [steps i]
  (let [t (:test (nth steps i))]
    (and t (or (zero? i) (not= t (:test (nth steps (dec i))))))))

;; v in the fast lane, else nil; v alone when there is no miss lane.
(defn- in-lane [lane v] (if lane (ir/if-node lane v (ir/const nil)) v))

(defn- step-old
  "[node binds] for the value a :fast step's key holds before it: the value
  the key's previous step left, else a read of the base, bound once when a
  later step threads it. nil for a step with no :fast."
  [{:keys [fast key old]} {:keys [fresh-name m repeated]} cur lane]
  (cond (nil? fast) nil
        (cur key) [(cur key) []]
        (repeated key) (let [nm (fresh-name)]
                         [(ir/local nm) [[nm (in-lane lane (old (ir/local m)))]]])
        :else [(old (ir/local m)) []]))

(defn- step-binds
  "The bindings of step i, in order: its clause's test when it opens a later
  clause, its :check, its operands, its key's first read, its updater's call,
  and the miss lane's original call."
  [{:keys [m repeated test-bind steps]} i {:keys [test check fast key flag]}
   {:keys [lane lane' ok named step-reads old-node old-binds fast-name miss-name miss-call]}]
  (-> (if (and (opens-clause? steps i) (pos? i)) [(test-bind test)] [])
      (cond-> check (conj [ok (if lane
                                (ir/if-node lane (check) (ir/const false))
                                (check))]))
      (into named)
      (into old-binds)
      (cond-> fast
        (conj [fast-name (in-lane lane' (let [v (fast old-node step-reads)
                                              alt (if (repeated key) old-node (ir/const nil))]
                                          (if flag (ir/if-node flag v alt) v)))]))
      ;; The miss lane performs this step now, before the next step's
      ;; operands, exactly where the original did.
      (cond-> miss-name (conj [miss-name (ir/if-node lane' (ir/local m) miss-call)]))))

(defn- lower-step
  "lower's reduction over [i step]: the step's bindings, its reads for the
  fused form, the miss lane's map after it, the lane, and each :fast key's
  current value node."
  [{:keys [fresh-name m guard fused rewrite steps] :as ctx}
   {:keys [binds reads prev lane cur]}
   [i {:keys [values call fast key check flag] :as step}]]
  (let [ok (when check (fresh-name))
        ;; The edits so far land before the original call takes over at a
        ;; failed check.
        prev (if check
               (let [so-far (fused guard (ir/local m) reads)]
                 (if lane (ir/if-node lane so-far prev) so-far))
               prev)
        lane' (if check (scheme-bool ok) lane)
        named (mapv (fn [[v p]]
                      (let [v (rewrite v p)]
                        [(fresh-name) (if flag (ir/if-node flag v (ir/const nil)) v)]))
                    values)
        step-reads (mapv (comp ir/local first) named)
        [old-node old-binds] (step-old step ctx cur lane')
        fast-name (when fast (fresh-name))
        miss-name (when (and lane' (< i (dec (count steps)))) (fresh-name))]
    {:binds (conj binds (step-binds ctx i step
                                    {:lane lane :lane' lane' :ok ok :named named :step-reads step-reads
                                     :old-node old-node :old-binds old-binds
                                     :fast-name fast-name :miss-name miss-name
                                     :miss-call (when miss-name (call prev step-reads))}))
     :reads (conj reads {:reads step-reads :fast (some-> fast-name ir/local) :when flag
                         :key key :old old-node})
     :prev (if miss-name (ir/local miss-name) prev)
     :lane lane'
     :cur (if fast (assoc cur key (ir/local fast-name)) cur)}))

(defn- lower
  "One chain as sequential bindings, in parts: {:entry binds :steps [binds
  ...] :result node}. :entry binds the base and the guard; each step's binds
  run at that step's own place, and :result is the edited map. A caller may
  put other bindings between the parts (see rewrite-let); as-let joins them.

  Each step is a map of:
    :values  its operands, [[node path] ...], bound in order;
    :call    (fn [prev reads] node), its original call over the map before it;
    :fast    optional, (fn [old reads] node), a value the fused form needs
             computed at the step's own place (an updater's call), old being
             the step's :key's value before it;
    :key :old  with :fast, the key it edits and (fn [m] node) reading it;
    :check   optional, (fn [] node), a test the fast lane must pass at the
             step's place (a later slot's update root);
    :test    for a cond-> clause's edit, the clause's {:node :path}.
  entry, given the base local, answers {:binds :ok} for the guard, or nil
  when the fused form is proven. fused builds the edited map from the guard's
  answer, the base and a prefix of the steps' {:reads :fast :when :key :old},
  :when being the clause's flag.

  A clause's test is bound once, as a Scheme boolean, before the first
  operand of its clause's first edit; its edits' operands and updater calls
  run only when it held, and so does each edit in the miss lane. The first
  clause's test runs before the entry guard: the original evaluates it
  before the head of any edit, update's root among them.

  The lane is the guard's answer until a step with a :check: a check that
  fails there builds the edits so far, then runs that step's and every later
  step's original call. A key edited by more than one step threads its value
  through them; with a clause skipped it keeps the value it had."
  [head base steps entry fused rewrite]
  (let [fresh-name (namer head)
        m (fresh-name)
        flags (into {} (map (fn [p] [p (fresh-name)]))
                    (distinct (keep (comp :path :test) steps)))
        steps (flag-steps steps flags)
        guard (when entry (entry (ir/local m) fresh-name))
        ctx {:fresh-name fresh-name :m m :guard guard :fused fused :steps steps
             :repeated (into #{} (keep (fn [[k n]] (when (> n 1) k)))
                             (frequencies (keep :key steps)))
             :test-bind (fn [{:keys [node path]}]
                          [(flags path) (ir/if-node (rewrite node path) (ir/const true) (ir/const false))])
             :rewrite rewrite}
        {:keys [binds reads prev lane]}
        (reduce (partial lower-step ctx)
                {:binds [] :reads [] :prev (ir/local m) :cur {}
                 :lane (when guard (scheme-bool (:ok guard)))}
                (map-indexed vector steps))
        built (fused guard (ir/local m) reads)]
    {:entry (-> [[m base]]
                (cond-> (opens-clause? steps 0) (conj ((:test-bind ctx) (:test (first steps)))))
                (into (:binds guard)))
     :steps binds
     :result (if lane
               (ir/if-node lane built ((:call (peek steps)) prev (:reads (peek reads))))
               built)}))

(defn- as-let [{:keys [entry steps result]}]
  (ir/let-node (into entry cat steps) result))

(defn- grouped
  "One call of core function nm per max-group groups of args, nested in order.
  A runtime helper instead when nm is {:runtime name}."
  [nm m groups]
  (let [call (if (map? nm) #(runtime (:runtime nm) %) #(core-invoke nm %))]
    (reduce (fn [acc group] (call (into [acc] cat group)))
            m (partition-all max-group groups))))

;; --- assoc, dissoc and update -----------------------------------------------

(defn- update-root [node]
  (let [link (seed-callable? nil "clojure.core" "update" (count (:args node)))]
    (when (string? link) (assoc (:fn node) :loop-map-procedure link))))

(defn- edit-step
  "{:op :keys :ids} for an assoc, dissoc or update of literal keyword, fixnum
  or char keys, or nil. An update needs its root linked, to test it at entry.
  An update may also edit a local key. :ids names each key: [:const v] for a
  literal, [:local id] for a local, id from (local-id node path)."
  [node path local-id]
  (when-let [op (facts/map-edit-op node)]
    (let [args (:args node)
          ks (case op
               :assoc (take-nth 2 (rest args))
               :dissoc (rest args)
               :update [(second args)])
          local-key? (and (= op :update) (= :local (:op (first ks))))]
      (when (and (seq ks) (or local-key? (every? stable-key? ks))
                 (or (not= op :update) (update-root node)))
        {:op op :keys (vec ks)
         :ids (if local-key?
                [[:local (local-id (first ks) (into path [:args 1]))]]
                (mapv (fn [k] [:const (:val k)]) ks))}))))

(defn- local-key? [id] (= :local (first id)))

(defn- step-ids [steps] (mapcat (fn [[_ _ s]] (:ids s)) steps))

(defn- added-ids
  "The distinct keys the steps assoc or update, in first-edit order."
  [steps]
  (distinct (mapcat (fn [[_ _ {:keys [op ids]}]] (when (not= op :dissoc) ids)) steps)))

(defn- copies
  "How many copies the fused form makes: one per max-group keys added, and
  one per max-group keys dissoc'd."
  [steps]
  (let [groups (fn [k] (quot (+ k (dec max-group)) max-group))]
    (+ (groups (count (added-ids steps)))
       (groups (count (mapcat (fn [[_ _ {:keys [op ids]}]] (when (= op :dissoc) ids)) steps))))))

(defn- unwind-edits [node path local-id]
  (loop [n node p path steps ()]
    (if-let [step (edit-step n p local-id)]
      (recur (first (:args n)) (conj p :args 0) (conj steps [n p step]))
      [n p (vec steps)])))

(defn- keys-fuse?
  "Whether the steps' keys let them fuse: distinct, but for a key only
  update steps edit, whose updates then thread its value. A local key could
  equal any other key at run time, so it must be every step's key. A local
  id of nil (no facts) matches nothing."
  [steps]
  (let [ids (step-ids steps)
        by-id (group-by identity ids)]
    (and (not-any? #(and (local-key? %) (nil? (second %))) ids)
         (or (not-any? local-key? ids) (apply = ids))
         (every? (fn [[id occurrences]]
                   (or (= 1 (count occurrences))
                       (every? (fn [[_ _ {:keys [op ids]}]] (or (= :update op) (not (some #{id} ids))))
                               steps)))
                 by-id))))

(defn- valid-chain? [steps]
  (and (>= (count steps) 2) (keys-fuse? steps)
       (< (copies steps) (count steps))))

(defn- edit-chain
  "Steps innermost first as [node path step], and the base path, for the
  edit chain headed at path; nil unless it has two steps over distinct keys
  and fusing saves a copy. A dissoc beside an assoc still copies twice."
  [node path]
  ;; No binder sits between the calls of a nested chain, so one name is one
  ;; local throughout it.
  (let [[_ base-path steps] (unwind-edits node path (fn [k _] (:name k)))]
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
  its key's value before it: the base map's for the key's first edit, else
  the value the edit before it left. A step that opens a later let slot
  carries that slot's update root to :check."
  [[node path {:keys [op keys ids test root-check]}]]
  (let [args (:args node)
        operand (fn [i] [(nth args i) (into path [:args i])])]
    (cond->
     (case op
       :assoc {:values (mapv operand (range 2 (count args) 2))
               :call (fn [prev reads] (with-args node (into [prev] cat (map vector keys reads))))}
       :dissoc {:values []
                :call (fn [prev _] (with-args node (into [prev] keys)))}
       ;; A var updater reads its root with no effect, so it stays a call
       ;; head the emitter can open-code, as (inc x) is.
       :update (let [f (nth args 2)
                     var-f? (= :var (:op f))
                     first-value (if var-f? 3 2)
                     k (first keys)]
                 {:values (mapv operand (range first-value (count args)))
                  :call (fn [prev reads]
                          (with-args node (into [prev k] (if var-f? (cons f reads) reads))))
                  :key (first ids)
                  :old (fn [m] (core-invoke "get" [m k]))
                  :fast (fn [old reads]
                          (let [[f extras] (if var-f? [f reads] [(first reads) (rest reads)])]
                            (ir/invoke f (into [old] extras))))}))
      test (assoc :test test)
      root-check (assoc :check #(assoc (runtime "update-root?" [root-check]) :scheme-bool true)))))

(defn- any-of
  "A Scheme boolean node: whether any of the Scheme boolean nodes holds."
  [tests]
  (reduce (fn [acc t] (ir/if-node (assoc acc :scheme-bool true) (ir/const true) t))
          (first tests) (rest tests)))

(defn- fuse-edits
  "The fused form: every key's last value in first-edit order through
  multi-pair assoc, then every dissoc'd key. Edits of distinct keys commute,
  so this is the chain's map, keys in the same order. A key that only
  updates edit takes the value its last update left.

  A chain with cond-> clauses passes each key its flag, whether any edit of
  it ran (true outside any clause), to the -when helpers, which make the
  edits whose flag holds.

  A key updated more than once can end on the value it began with while a
  step between changed it. The chain then copied its map where the fused
  assoc answers it unchanged; jolt-edit-fresh copies it then. reads may be
  a prefix of the steps': the edits so far."
  [steps]
  (fn [_ m reads]
    (let [edits (mapcat (fn [[_ _ {:keys [op keys ids]}] {r :reads f :fast t :when}]
                          (map (fn [id k v] {:op op :id id :k k :v v :when t})
                               ids keys (case op :assoc r :update [f] :dissoc (repeat nil))))
                        steps reads)
          by-id (group-by :id edits)
          entries (map (fn [id]
                         (let [es (by-id id)]
                           {:id id :op (:op (first es)) :k (:k (first es)) :v (:v (peek es))
                            :when (when (every? :when es) (any-of (map :when es)))}))
                       (distinct (map :id edits)))
          flag (fn [e] (or (:when e) (ir/const true)))
          added (remove (comp #{:dissoc} :op) entries)
          gone (filter (comp #{:dissoc} :op) entries)
          built (if (some :when reads)
                  (grouped {:runtime "dissoc-when"}
                           (grouped {:runtime "assoc-when"} m (map (fn [e] [(flag e) (:k e) (:v e)]) added))
                           (map (fn [e] [(flag e) (:k e)]) gone))
                  (grouped "dissoc" (grouped "assoc" m (map (juxt :k :v) added)) (map (juxt :k) gone)))
          changes (for [read reads :when (and (:fast read) (< 1 (count (by-id (:key read)))))]
                    (ir/if-node (assoc (core-invoke "identical?" [(:fast read) (:old read)]) :scheme-bool true)
                                (ir/const false) (ir/const true)))]
      (if (seq changes)
        (runtime "edit-fresh" [built m (any-of changes)])
        built))))

(defn- fuse-chain [head base steps proven? rewrite]
  (let [added (added-ids steps)
        local-key (first (filter local-key? added))
        ;; update's root, read at entry by every update not in a later let
        ;; slot (those check it at their slot).
        roots (keep (fn [[node _ {:keys [op late]}]] (when (and (= op :update) (not late)) (update-root node)))
                    steps)
        ;; The fused form adds every key before it drops any, so its peak
        ;; count can pass the array limit where the chain's never did, and
        ;; the result would be a hash map with another order. A proven map
        ;; of unknown size still needs the room test then. A local key needs
        ;; its own test whatever the map. So does an integer, added or dropped:
        ;; beside a boxed number its lookup reads that number's value, which an
        ;; operand may change (collections.ss amap-index).
        key-of? (fn [pred] (fn [[kind v]] (and (= :const kind) (pred v))))
        kw? (every? (key-of? keyword?) (step-ids steps))
        sized? (and proven? (not local-key) (not-any? (key-of? integer?) (step-ids steps))
                    (or (empty? added) (not-any? (fn [[_ _ {:keys [op]}]] (= op :dissoc)) steps)))]
    (lower head base (mapv chain-step steps)
           (when-not (and sized? (empty? roots))
             (fn [m fresh-name]
               (let [ok (fresh-name)
                     receiver (cond
                                sized? (ir/const true)
                                local-key (runtime "edit-slot-safe?"
                                                   [m (first (:keys (nth (first steps) 2)))])
                                :else (runtime "edit-chain-safe?"
                                               [m (ir/const (count added))
                                                (ir/const kw?)]))]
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
  The earlier slot's binding must be used only here: by the edit, or by a
  cond-> clause's edit and its else branch."
  [facts uses path slots {:keys [base base-path steps else-path]}]
  (when (and (seq steps) (= :local (:op base)))
    (let [binder (facts/binding-at (facts) base-path)
          j (when binder (let-binder-slot path binder))]
      (when (and j (< j (count slots))
                 (= (cond-> #{base-path} else-path (conj else-path)) (get (uses) binder))
                 (seq (:steps (nth slots j))))
        j))))

(defn- unwind-slot
  "A let slot's expression as {:base :base-path :steps}: an edit chain, or a
  cond-> clause, (if test chain g) where chain edits the local g, plus its
  :else-path. Each of a clause's steps carries the clause's :test."
  [expr path local-id]
  (or (when (and (= :if (:op expr)) (= :local (:op (:else expr))))
        (let [[base bp steps] (unwind-edits (:then expr) (conj path :then) local-id)]
          (when (and (seq steps) (= :local (:op base)) (= (:name base) (:name (:else expr))))
            (let [test {:node (:test expr) :path (conj path :test)}]
              {:base base :base-path bp :else-path (conj path :else)
               :steps (mapv (fn [s] (assoc-in s [2 :test] test)) steps)}))))
      (let [[base bp steps] (unwind-edits expr path local-id)]
        {:base base :base-path bp :steps steps})))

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

(defn- run-steps
  "The steps of a run of slots. Steps of a slot after the first are :late:
  update's root is read where their slot runs, not at entry, so the first
  step of such a slot holding an update checks it there."
  [run]
  (into (vec (:steps (first run)))
        (mapcat (fn [{:keys [steps]}]
                  (let [root (some (fn [[node _ {:keys [op]}]] (when (= :update op) (update-root node)))
                                   steps)]
                    (map-indexed (fn [i step]
                                   (cond-> (assoc-in step [2 :late] true)
                                     (and root (zero? i)) (assoc-in [2 :root-check] root)))
                                 steps))))
        (rest run)))

(defn- segments
  "A run cut into fusable segments: from each start, the longest prefix whose
  steps make a valid chain. A start with none moves on one slot. A segment
  after the first starts on the map an earlier slot's binding names, which
  that slot builds whether it fused or not."
  [run]
  (loop [run (vec run) out []]
    (if (< (count run) 2)
      out
      (if-let [n (first (filter #(valid-chain? (run-steps (subvec run 0 %)))
                                (range (count run) 1 -1)))]
        (recur (subvec run n) (conj out (subvec run 0 n)))
        (recur (subvec run 1) out)))))

;; Whether a slot could link to an earlier one: its base is a local named by
;; the binding of an earlier slot that has steps. A cheap necessary condition
;; for link-prev, which resolves the local's binder through the body's facts.
(defn- linkable? [bindings slots {:keys [base steps]}]
  (and (seq steps) (= :local (:op base))
       (some (fn [e] (and (seq (:steps e)) (= (:name base) (first (nth bindings (:slot e))))))
             slots)))

(defn- let-chains
  "Every fusable single-use edit chain inside a non-letrec :let at path, as
  disjoint runs of slots. A local key is named by its binder, since a slot
  between two edits may rebind its name."
  [facts uses node path]
  (let [bindings (:bindings node)
        nb (count bindings)
        slots (reduce
                (fn [slots s]
                  (let [[expr epath] (if (< s nb)
                                       [(second (nth bindings s)) (conj path :bindings s 1)]
                                       [(:body node) (conj path :body)])
                        slot (unwind-slot expr epath (fn [_ p] (facts/binding-at (facts) p)))]
                    ;; a slot links only to an earlier one with steps of its
                    ;; own whose binding its base local names (link-prev), so
                    ;; without one it skips the binder lookup, which forces the
                    ;; whole body's facts
                    (conj slots (assoc slot :slot s
                                       :prev (when (linkable? bindings slots slot)
                                               (link-prev facts uses path slots slot))))))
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
                                              (run-steps run)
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

;; How many edit calls (an assoc, dissoc, update or assoc-in) node holds,
;; counting up to n. Every chain is two of them or more, nested or threaded
;; through a let, so a body with fewer has nothing to fuse -- most bodies --
;; and the rewrite, which rebuilds every node it passes, need not run.
(defn- edit-calls-up-to [n node]
  (let [seen (volatile! 0)
        walk (fn walk [_ c]
               (when (and (< @seen n) (= :invoke (:op c))
                          (or (facts/map-edit-op c) (assoc-in-call? c)))
                 (vswap! seen inc))
               (when (< @seen n) (ir/reduce-ir-children walk nil c))
               nil)]
    (walk nil node)
    @seen))

(defn fuse-edit-chains
  "Rewrite fusable map edit and assoc-in chains in node (see the ns doc)."
  [node]
  (let [u (unit)]
    (if (or @(:seed-mint? u) @(:debug-locals? u) (< (edit-calls-up-to 2 node) 2))
      node
      ;; Facts are a whole-body analysis and most bodies hold no chain, so
      ;; they are computed the first time a found chain asks for them.
      ;; A memoizing thunk, not a delay: delays are not wired up on gambit,
      ;; and the compiler runs there too.
      (let [facts (once #(facts/body-facts u node))]
        (rewrite facts (once #(facts/binder-uses (facts))) node [])))))
