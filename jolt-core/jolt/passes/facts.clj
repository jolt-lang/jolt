(ns jolt.passes.facts
  "Lexical bindings, value origins, and reachability for one IR body revision.

  Continuation policy, for every pass that consumes these facts: control is
  one-shot. jolt.continuations gives escapes only, and a raw Scheme call/cc
  reached through jolt.scheme that resumes a continuation more than once is
  unsupported. A rewrite must give the same values when a continuation is
  resumed again, but need not give the same object: whether two results are
  identical? across re-entry is not guaranteed. Ownership and confinement
  proofs need not treat an opaque call as a point a continuation resumes."
  (:require [jolt.analyzer.tree :refer [arity-params]]
            [jolt.host :as host]
            [jolt.ir :as ir]
            [jolt.op-registry :as ops]))

(def ^:private max-nodes 10000)
(def ^:private max-path-length 192)
(def ^:private max-origins 256)
(def ^:private unknown #{{:kind :unknown}})

(defn- site [kind path] #{{:kind kind :site path}})

(defn- incomplete! []
  (throw (ex-info "IR facts analysis incomplete" {::incomplete true})))

(defn- spend! [remaining]
  (when (neg? (swap! remaining dec)) (incomplete!)))

(defn- join-origins [left right]
  (let [joined (into left right)]
    (when (> (count joined) max-origins) (incomplete!))
    joined))

(defn- effect! [state kind origins]
  (swap! (:effects state) update kind (fnil into #{}) origins))

(defn- opaque! [state origins]
  (effect! state :opaque origins))

(defn- merge-effects! [state effects]
  (swap! (:effects state) #(merge-with into % effects)))

;; Scope maps printed names to [binder path, value origins, enclosing fn]. Neither the
;; bindings nor their uses are keyed by IR maps: two children can share the
;; very same node object after substitution and still be different occurrences.
(defn- bind-local! [state env name path kind origins]
  (swap! (:bindings state) assoc path {:name name :kind kind})
  (assoc env name [path origins (:fn-path state)]))

(declare walk)

(defn- note-capture! [state name binding]
  (when (and (:captures state) (not= (:fn-path state) (nth binding 2 nil)))
    (swap! (:captures state) assoc name
           {:binding (first binding) :origins (or (second binding) unknown)})))

(defn- native-local [name] {:kind :literal :site [:native-local name]})

(defn- walk-local [state node path env]
  (let [name (:name node)
        [binder origins :as binding] (get env name)]
    (note-capture! state name binding)
    (when binder (swap! (:uses state) assoc path binder))
    (or origins
        (when (and (nil? binding) (contains? (:native-locals state) name))
          #{(native-local name)})
        unknown)))

(defn- letrec-scope [state bindings path env]
  (reduce-kv
    (fn [env i [name init]]
      (let [p (conj path :bindings i)]
        ;; Letfn's procedure literals are known before walking any of their
        ;; bodies. Other letrec* initializer values may depend on initialization
        ;; order or a cycle, so leave their origins unknown.
        (bind-local! state env name (conj p 0) :letfn
                     (when (= :fn (:op init)) (site :allocation (conj p 1))))))
    env bindings))

(defn- walk-loop-body [state node path env]
  (let [binders (mapv #(conj path :bindings % 0) (range (count (:bindings node))))
        initializers (mapv #(conj path :bindings % 1) (range (count binders)))]
    (swap! (:loops state) assoc path {:binders binders :initializers initializers})
    (let [env (reduce-kv (fn [env i [name _]]
                          (let [binder (nth binders i)]
                            (assoc env name [binder (site :loop-slot binder) (:fn-path state)])))
                        env (:bindings node))]
      (walk state (:body node) (conj path :body) env {:loop path :binders binders}))))

(defn- walk-let [state node path env recur-params]
  (let [bindings (:bindings node)
        loop? (= :loop (:op node))
        recursive? (:letrec node)
        env (if recursive? (letrec-scope state bindings path env) env)
        body-env
        (reduce-kv
          (fn [env i [name init]]
            (let [p (conj path :bindings i)
                  origins (walk state init (conj p 1) env recur-params)]
              (when (and recursive? (not= :fn (:op init)))
                ;; Non-fn letrec slots lose provenance.
                (opaque! state origins))
              (if recursive?
                env
                (bind-local! state env name (conj p 0) (if loop? :loop :let) origins))))
          env bindings)]
    (if loop?
      (walk-loop-body state node path body-env)
      (walk state (:body node) (conj path :body) body-env recur-params))))

(defn- walk-arity [state arity path env operands]
  (let [fixed-count (count (:params arity))
        numeric-hints (into {} (:nhints arity))
        [arity-env params]
        (reduce-kv
          (fn [[env params] j name]
            (let [rest? (= j fixed-count)
                  binder (if rest? (conj path :rest) (conj path :params j))]
              [(bind-local! state env name binder (if rest? :rest :param)
                            ;; Entry coercion can replace the caller's value.
                            (if operands
                              (nth operands j)
                              (when-not (and (not rest?)
                                             (contains? #{:long :double} (get numeric-hints name)))
                                #{{:kind :argument :binding binder}})))
               (conj params binder)]))
          [env []] (arity-params arity))
        origins (walk state (:body arity) (conj path :body) arity-env {:binders params})]
    ;; Coercion may return its input, convert it, or name its class in a
    ;; cast exception. Preserve all three possibilities for downstream queries.
    (if (contains? #{:long :double} (:ret-nhint arity))
      (do (effect! state :representation origins)
          (join-origins origins unknown))
      origins)))

(defn- once-body-env [node env]
  ;; Match the emitter's capture box.
  ;; On a retry a slot may have been cleared to nil. Keep both the binder and
  ;; the original possibility, which can still flow out on the first call.
  (if (:once node)
    (reduce (fn [env name]
              (if-let [[binder origins owner] (get env name)]
                (assoc env name [binder (if origins (join-origins origins unknown) unknown) owner])
                env))
            env (ir/once-captures node))
    env))

(defn- walk-fn [state node path env]
  (let [origins (site :allocation path)
        inner (-> state
                  (assoc :fn-path path :captures (atom {}) :effects (atom {}))
                  (update :active-fns conj node))
        body-env (once-body-env node env)
        self-env (if-let [name (:name node)]
                   (bind-local! inner body-env name (conj path :name) :self origins)
                   body-env)
        returns (reduce-kv
                  (fn [returns i arity]
                    (join-origins returns
                                  (walk-arity inner arity (conj path :arities i) self-env nil)))
                  #{} (:arities node))]
    (swap! (:fn-targets state) assoc path {:fn node :env self-env})
    ;; The image's live names describe the spliced closure. A vector entry
    ;; carries literal data, with no lexical binding. The body walk also sees
    ;; captures in generated or rewritten IR without image registration.
    (doseq [name (or (:live-names node) (:free-names node)) :when (string? name)]
      (note-capture! inner name (get env name)))
    (let [captures @(:captures inner)]
      (doseq [name (keys captures)] (note-capture! state name (get env name)))
      (swap! (:closures state) assoc path
             {:captures captures :returns returns :effects @(:effects inner)
              :zero-arity? (and (ir/single-fixed-arity-fn? node)
                                (empty? (:params (first (:arities node)))))}))
    origins))

(defn- walk-try [state node path env recur-params]
  (let [normal (walk state (:body node) (conj path :body) env recur-params)
        caught (when-let [catch-body (:catch-body node)]
                 (let [env (if-let [name (:catch-sym node)]
                             (bind-local! state env name (conj path :catch-sym) :catch nil)
                             env)]
                   (walk state catch-body (conj path :catch-body) env recur-params)))]
    (when-let [finally (:finally node)]
      (walk state finally (conj path :finally) env recur-params))
    (join-origins normal caught)))

(defn- scalar-key?
  "Keys whose comparison cannot invoke user code when both keys qualify."
  [v]
  (or (keyword? v) (nil? v) (boolean? v) (string? v) (int? v)))

(defn- literal-key? [node]
  (and (= :const (:op node)) (scalar-key? (:val node))))

(defn- child-origins [state path]
  (get @(:origins state) path unknown))

(defn- container [state origin]
  (get @(:containers state) (:site origin)))

(defn- walk-collection [state node path]
  (let [kind (:op node)
        map? (= :map kind)
        items (if map? (:pairs node) (:items node))
        indexed? (= :vector kind)
        entries (reduce-kv
                  (fn [entries i item]
                    (let [p (conj path (if map? :pairs :items) i)
                          k (if map? (first item) item)
                          value (child-origins state (if map? (conj p 1) p))]
                      (if indexed?
                        (assoc entries i value)
                        (if (and entries (literal-key? k)
                                 (not (contains? entries (:val k))))
                          (assoc entries (:val k) value)
                          (reduced nil)))))
                  {} items)]
    (when (and (not indexed?) (nil? entries))
      ;; Hashing and equality can call out through keys or members. The
      ;; constructor itself never passes the value slots of a map to them.
      (dotimes [i (count items)]
        (opaque! state (child-origins state (if map? (conj path :pairs i 0)
                                               (conj path :items i))))))
    (let [children (ir/reduce-ir-children-with-path
                     (fn [acc _ p] (join-origins acc (child-origins state p)))
                     #{} node path)]
      (swap! (:containers state) assoc path {:kind kind :slots entries :children children}))
    (site (if (ir/const-coll-node? node) :literal :allocation) path)))

(defn- record-constructor [state node]
  (let [shape (get (:record-classes state) (:class node))]
    ;; Match the emitter's positional :host-new arm. Named Vars may instead
    ;; dispatch to a different function. Bare deftypes can override lookup.
    (when (and (string? (:class node)) (:record shape)
               (= (count (:fields shape)) (count (:args node)))
               (<= (count (:args node)) 6))
      shape)))

(defn- walk-record [state path shape args]
  (let [stored (mapv (fn [i origins]
                       (if (ir/field-cast-kinds (nth (:tags shape) i nil))
                         (join-origins origins unknown)
                         origins))
                     (range (count args)) args)
]
    (swap! (:containers state) assoc path
           {:kind :record :children (reduce join-origins #{} stored)})
    (site :allocation path)))

(defn- projection-slots [mode k kind slots]
  (case kind
    :vector (when (and (int? k) (<= 0 k 2147483647)) slots)
    (:map :set) (when (= mode :get) slots)
    nil))

(defn- projection [state mode receiver k fallback]
  (reduce
    (fn [result origin]
      (let [{:keys [kind slots]} (container state origin)
            table (projection-slots mode k kind slots)
            entry (find table k)]
        (if (and table (or entry fallback))
          (let [present? (some? entry)
                projected (if entry (val entry) fallback)]
            {:present? (when (or (nil? result) (= present? (:present? result))) present?)
             :origins (join-origins (:origins result #{}) projected)})
          (reduced nil))))
    nil receiver))

(defn- stable-map-site?
  "A map built here whose keys are all scalar literals. Editing it with a
  scalar literal key compares and hashes only those keys, so no user code
  runs, even when it grows past an array map."
  [state origin]
  (let [{:keys [kind slots stable?]} (container state origin)]
    (and (= :map kind) (or stable? (some? slots)))))

(defn- native-candidate?
  "Whether origin may be a native persistent map with scalar keys (see
  stable-map-site?). Maps built here are; edit
  results and loop slots are assumed so while walking and checked against
  their receivers and recurs afterwards (analyze-facts retries without an
  assumption that fails)."
  [state origin]
  (and (not (contains? (:non-native state) origin))
       (case (:kind origin)
         (:literal :allocation) (stable-map-site? state origin)
         (:edit :loop-slot) true
         :argument (contains? (:native-arguments state) (:binding origin))
         false)))

(defn- native-receiver? [state receiver]
  (when (and (seq receiver) (every? #(native-candidate? state %) receiver))
    (swap! (:assumed state) into receiver)
    true))

(defn- native-read
  "A literal scalar key read from a possibly native map with no proven slot.
  Such a get runs no user code. The value can be anything the map holds."
  [state path mode receiver-path k]
  (let [receiver (child-origins state receiver-path)]
    (when (and (= mode :get) (native-receiver? state receiver))
      (effect! state :read receiver)
      (swap! (:reads state) assoc path {:key k})
      unknown)))

(defn- projection-call [state path mode receiver-path key-node fallback]
  (when (literal-key? key-node)
    (let [k (:val key-node)]
      (if-let [answer (projection state mode (child-origins state receiver-path) k fallback)]
        (do (effect! state :read (child-origins state receiver-path))
            (when (some? (:present? answer))
              (swap! (:projections state) assoc path (assoc answer :key k)))
            (:origins answer))
        (native-read state path mode receiver-path k)))))

(defn- resolved-call? [node ns name n]
  (let [f (:fn node)]
    (and (= :invoke (:op node)) (= n (count (:args node)))
         (= :var (:op f)) (= ns (:ns f)) (= name (:name f))
         (not (or (:proto node) (:devirt-type node) (:prim-op node)))
         (not (host/protocol-call-key nil ns name n)))))

(defn- core-native-call? [node name n proc]
  (let [{:keys [arity call fixed]} (get ops/op-registry name)]
    (and (resolved-call? node "clojure.core" name n)
         (= proc (get fixed n call)) (or (nil? arity) (arity n)))))

(defn- intrinsic-call? [node name n]
  (let [{:keys [call fixed]} (get ops/op-registry name)]
    (core-native-call? node name n (get fixed n call))))

(defn map-edit-op
  "assoc and dissoc reach their intrinsics. update reads clojure.core's root,
  so a consumer has to guard that root before relying on the model."
  [node]
  (let [n (count (:args node))]
    (cond
      (intrinsic-call? node "assoc" n) :assoc
      (and (>= n 2) (intrinsic-call? node "dissoc" n)) :dissoc
      (and (>= n 3) (resolved-call? node "clojure.core" "update" n)) :update)))

(defn- edit-key-indices [op n]
  (case op
    :assoc (range 1 n 2)
    :dissoc (range 1 n)
    :update [1]))

(defn- map-edit
  "Model assoc, dissoc or update on a possibly native map as value flow. With
  scalar literal keys the edit runs no user code and cannot throw. The result
  stores the new values and may be the receiver itself on a no-op. update
  passes the old field and its extra operands to the updater, an opaque call
  that never sees the map. The reducer query alone admits a computed key."
  [state node path operands]
  (when-let [op (map-edit-op node)]
    (let [args (:args node)
          n (count args)
          receiver (nth operands 0)
          computed? (= path (:reducer-edit-path state))
          key-indices (edit-key-indices op n)]
      (when (and (or computed? (every? #(literal-key? (nth args %)) key-indices))
                 (native-receiver? state receiver))
        (effect! state :read receiver)
        (when computed? (doseq [i key-indices] (opaque! state (nth operands i))))
        (let [stored (case op
                       :assoc (reduce join-origins #{} (map #(nth operands %) (range 2 n 2)))
                       :dissoc #{}
                       ;; The updater's answer is stored; it can be anything.
                       :update (do (opaque! state (reduce join-origins #{} (subvec operands 2)))
                                   unknown))
              stored (if computed?
                       (reduce join-origins stored (map #(nth operands %) key-indices))
                       stored)]
          (swap! (:containers state) assoc path {:kind :edit :children stored})
          (swap! (:edits state) assoc path
                 {:op op :receiver receiver
                  :keys (when-not computed? (mapv #(:val (nth args %)) key-indices))})
          (join-origins receiver (site :edit path)))))))

(defn- fixed-clause [node n]
  (some (fn [a] (when (and (not (:rest a)) (= n (count (:params a)))) a))
        (:arities node)))

(defn- uncoerced? [arity]
  (and (not (:ret-nhint arity))
       (empty? (:nhints arity)) (empty? (:ahints arity)) (empty? (:phints arity))))

(defn- invoke-known
  "Walk a known callee's body at this call site, under :call-body. Not for a
  fn allocated during a call-body walk (target-path under :call-body): that
  fn literal was already walked where it is defined, inside the body being
  modeled, and walking it again at its call doubled the work for every level
  of nested fns that each call the next, until max-nodes gave up on the whole
  body. A fn defined outside, passed in or closed over (a higher-order
  helper's argument), is still followed."
  [state path target-path target operands]
  (let [callee (:fn target)
        arity (fixed-clause callee (count operands))]
    (when (and arity (uncoerced? arity) (not (:once callee))
               (not-any? #(= :call-body %) target-path)
               (not-any? #(identical? callee %) (:active-fns state)))
      (let [p (conj path :call-body)
            inner (-> state
                      (assoc :fn-path p :captures (atom {}))
                      (update :active-fns conj callee))]
        (walk-arity inner arity p (:env target) operands)))))

(defn- invoke-target-origins [state path callee n operands]
  (when (and (= 1 (count callee)) (= :allocation (:kind (first callee))))
    (let [target-path (:site (first callee))]
      (when-let [target (get @(:fn-targets state) target-path)]
        (or (invoke-known state path target-path target operands)
            ;; Existing capture flow for zero-arg once/coercing closures.
            (when-let [closure (when (zero? n) (get @(:closures state) target-path))]
              (when (and (:zero-arity? closure)
                         (not-any? #(identical? (:fn target) %) (:active-fns state)))
                (merge-effects! state (:effects closure))
                (:returns closure))))))))

(defn- invoke-core-origins [state path core args operands absent]
  (let [n (count args)
        arg (fn [i] (nth operands i))]
    (case core
      "identical?"
      (when (= n 2)
        (effect! state :identity (into (arg 0) (arg 1)))
        absent)
      "identity"
      (when (= n 1) (arg 0))
      ("not" "nil?" "some?")
      (when (= n 1)
        (effect! state :read (arg 0))
        absent)
      ("get" "nth")
      (when (<= 2 n 3)
        (let [get? (= core "get")
              fallback (if (> n 2) (arg 2) (when get? absent))]
          (projection-call state path (if get? :get :nth)
                           (conj path :args 0) (second args) fallback)))
      ("class" "type")
      (when (= n 1)
        (effect! state :representation (arg 0))
        nil)
      nil)))

(defn- invoke-literal-callee-origins [state path f args operands absent]
  (let [n (count args)
        op (:op f)]
    (case op
      :const
      (when (and (keyword? (:val f)) (<= 1 n 2))
        (projection-call state path :get (conj path :args 0) f
                         (if (> n 1) (nth operands 1) absent)))
      :map
      (when (<= 1 n 2)
        (projection-call state path :get (conj path :fn) (first args)
                         (if (> n 1) (nth operands 1) absent)))
      (:vector :set)
      (when (= n 1)
        (projection-call state path (if (= :vector op) :nth :get)
                         (conj path :fn) (first args) (when (= :set op) absent)))
      nil)))

(defn- invoke-origins [state node path operands]
  (when-not (or (:proto node) (:devirt-type node))
    (or
      (map-edit state node path operands)
      (let [f (:fn node)
            args (:args node)
            callee (child-origins state (conj path :fn))
            absent (site :literal path)
            core (when (and (= :var (:op f)) (= "clojure.core" (:ns f)))
                   (:name f))]
        (or (invoke-target-origins state path callee (count args) operands)
            ;; These exact call heads and arities lower directly to native ops.
            (when core (invoke-core-origins state path core args operands absent))
            (invoke-literal-callee-origins state path f args operands absent))))))

(defn- walk-invoke [state node path]
  (let [operands (mapv #(child-origins state (conj path :args %)) (range (count (:args node))))
        effects (atom {})
        inner (assoc state :effects effects)
        known (invoke-origins inner node path operands)
        returns (or known
                    (do (opaque! inner (reduce join-origins
                                               (child-origins state (conj path :fn))
                                               operands))
                        unknown))]
    (merge-effects! state @effects)
    (swap! (:calls state) assoc path {:args operands :effects @effects :returns returns
                                     :resolved? (some? known)})
    returns))

(defn- walk-recur [state path target n]
  (let [{:keys [loop binders]} target
        args (mapv #(conj path :args %) (range n))]
    (if loop
      (do (when-not (= n (count binders)) (incomplete!))
          ;; Every operand has already been walked in the old environment.
          (swap! (:recurs state) assoc path {:loop loop :args args})
          #{})
      (do (swap! (:recurrent state) into binders)
          (doseq [arg args] (opaque! state (child-origins state arg)))
          unknown))))

(defn- walk [state node path env recur-params]
  (when (> (count path) max-path-length) (incomplete!))
  (spend! (:remaining state))
  (let [op (:op node)
        origins
        (case op
          :local (walk-local state node path env)
          (:let :loop) (walk-let state node path env recur-params)
          :fn (walk-fn state node path env)
          :try (walk-try state node path env recur-params)
          ;; Multiple values from an unmodeled producer: the names are unknown.
          :let-values
          (let [init (walk state (:init node) (conj path :init) env recur-params)]
            (opaque! state init)
            (walk state (:body node) (conj path :body)
                  (reduce-kv (fn [env i name] (bind-local! state env name (conj path :names i) :values nil))
                             env (vec (:names node)))
                  recur-params))
          (let [child (fn [step] (child-origins state (conj path step)))
                opaque-children
                (fn []
                  (ir/reduce-ir-children-with-path
                    (fn [_ _ p] (opaque! state (child-origins state p))) nil node path)
                  unknown)]
            (when-not (contains? ir/node-ops op) (incomplete!))
            (ir/reduce-ir-children-with-path
              (fn [_ child p] (walk state child p env recur-params)) nil node path)
            (case op
              (:const :quote :regex) (site :literal path)
              ;; one value, made before this body runs and handed to every
              ;; evaluation of the site, in any call
              :load-time-value (do (opaque-children) (site :literal path))
              (:vector :map :set) (walk-collection state node path)
              :if (do (effect! state :read (child :test))
                      (join-origins (child :then) (child :else)))
              :do (child :ret)
              :invoke (walk-invoke state node path)
              :host-new (if-let [shape (record-constructor state node)]
                          (walk-record state path shape
                                       (mapv #(child-origins state (conj path :args %))
                                             (range (count (:args node)))))
                          (opaque-children))
              :recur (walk-recur state path recur-params (count (:args node)))
              ;; Stores, throws (including locally caught ones), host/FFI
              ;; calls, and any other unmodeled operation can leak their operands.
              (opaque-children))))]
    (swap! (:origins state) assoc path origins)
    origins))

(defn- captures-origins [closure]
  (reduce join-origins #{} (map :origins (vals (:captures closure)))))

(defn- reachable [roots edges remaining]
  (loop [seen roots pending (vec roots)]
    (if-let [origin (peek pending)]
      (let [_ (when remaining (spend! remaining))
            children (remove seen (get edges (:site origin)))]
        (recur (into seen children) (into (pop pending) children)))
      seen)))

(defn- transfer-origins [state]
  (reduce-kv
    (fn [transfers _ {:keys [loop args]}]
      (reduce-kv (fn [out i binder]
                   (update out binder (fnil join-origins #{})
                           (child-origins state (nth args i))))
                 transfers (get-in @(:loops state) [loop :binders])))
    {} @(:recurs state)))

(defn- header-origins [state transfers]
  (reduce-kv
    (fn [headers _ {:keys [binders initializers]}]
      (reduce-kv (fn [out i binder]
                   (assoc out binder (join-origins (child-origins state (nth initializers i))
                                                  (get transfers binder))))
                 headers binders))
    {} @(:loops state)))

(defn- intersect? [a b]
  (boolean (some #(contains? b %) a)))

(defn- walk-body [body record-classes remaining options]
  (let [state {:bindings (atom {}) :uses (atom {}) :origins (atom {})
               :recurrent (atom #{}) :remaining remaining
               :loops (atom {}) :recurs (atom {})
               :containers (atom {}) :closures (atom {}) :projections (atom {})
               :edits (atom {}) :reads (atom {}) :assumed (atom #{})
               :effects (atom {}) :calls (atom {}) :fn-targets (atom {}) :active-fns []
               :record-classes record-classes}
        state (merge state options)]
    ;; A caller-declared free local holds a native map literal: its contents
    ;; are not modeled, and it may be shared outside this body.
    (doseq [name (keys (:native-locals state))]
      (swap! (:containers state) assoc [:native-local name] {:kind :map :stable? true :children unknown}))
    (assoc state :result (walk state body [] {} nil))))

(defn- native-origins
  "The greatest set of origins that hold native maps: maps built here or
  declared by the caller, and edit results and loop slots whose receivers
  and incoming values are all in the set. It is an invariant every edit and
  recur preserves, so the largest such set is sound."
  [state aliases]
  (let [edits @(:edits state)
        deps (fn [o] (case (:kind o)
                       :edit (get-in edits [(:site o) :receiver])
                       :loop-slot (get aliases (:site o) unknown)
                       nil))
        base? (fn [o] (case (:kind o)
                        (:literal :allocation) (stable-map-site? state o)
                        :argument (contains? (:native-arguments state) (:binding o))
                        false))
        candidates (loop [seen #{}
                          pending (into (vec @(:assumed state))
                                        (map (fn [p] {:kind :edit :site p}))
                                        (keys edits))]
                     (if-let [o (peek pending)]
                       (if (contains? seen o)
                         (recur seen (pop pending))
                         (recur (conj seen o) (into (pop pending) (deps o))))
                       seen))]
    (loop [native candidates]
      (let [kept (into #{} (filter (fn [o] (or (base? o)
                                               (when-let [ds (deps o)]
                                                 (every? native ds)))))
                       native)]
        (if (= kept native) native (recur kept))))))

(defn- updater-contents
  "Each update hands its updater an old field: anything a receiver version
  holds. Those versions are the receiver origins and what flowed into them."
  [state aliases contained]
  (reduce-kv (fn [out _ {:keys [op receiver]}]
               (if (= op :update)
                 (reduce (fn [out o] (join-origins out (get contained (:site o) #{})))
                         out (reachable receiver aliases nil))
                 out))
             #{} @(:edits state)))

(defn- analyze-body [body record-classes options]
  (let [state (walk-body body record-classes (atom max-nodes) options)
        ;; Value flow into each loop slot, from its initializer and every
        ;; recur. These are distinct from aggregates' stored fields.
        aliases (header-origins state (transfer-origins state))
        closures @(:closures state)
        contained (into {}
                        (map (fn [[p c]] [p (captures-origins c)])) closures)
        contained (into contained (map (fn [[p c]] [p (:children c)])) @(:containers state))
        ;; Constructing a procedure captures values but doesn't run its body.
        ;; An exposed procedure could be invoked, leak its result, or publish
        ;; other values. Keep latent effects off the containment graph.
        flow-edges (merge-with join-origins contained aliases)
        edges (reduce-kv (fn [edges p c]
                           (update edges p join-origins
                                   (join-origins (:returns c) (get-in c [:effects :opaque]))))
                         flow-edges closures)
        native (native-origins state aliases)
        failed (into #{} (remove native) @(:assumed state))
        _ (when (seq failed) (throw (ex-info "IR facts retry" {::non-native failed})))
        immediate (update @(:effects state) :opaque (fnil join-origins #{})
                          (updater-contents state aliases contained))
        published (reachable (into (:result state) (get immediate :opaque)) edges nil)
        effects (reduce (fn [effects {:keys [site kind]}]
                          (if (= :allocation kind)
                            (merge-with into effects (get-in closures [site :effects]))
                            effects))
                        immediate published)
        opaque (reachable (get effects :opaque #{}) edges nil)
        identity-observed (reachable (get effects :identity #{}) aliases nil)
        representation-observed (reachable (get effects :representation #{}) aliases nil)]
    {:root (:root state) :bindings @(:bindings state) :uses @(:uses state)
     :origins @(:origins state) :recurrent @(:recurrent state)
     :edits @(:edits state) :reads @(:reads state) :native native
     :map-sites (into #{} (keep (fn [[p c]] (when (and (= :map (:kind c)) (or (:stable? c) (:slots c))) p)))
                      @(:containers state))
     :recurs @(:recurs state) :native-locals (:native-locals state)
     :calls @(:calls state) :aliases aliases :flow-edges flow-edges :escape-edges edges
     :contained contained :closures closures :projections @(:projections state)
     :published published :opaque opaque :identity identity-observed
     :representation representation-observed}))

(defn- analyze-facts [body shapes options]
  (let [classes (reduce (fn [classes shape]
                          (let [class (:type shape)]
                            ;; Dotted record names can share a runtime class
                            ;; tag. The matching constructor is ambiguous.
                            (assoc classes class (when-not (contains? classes class) shape))))
                        {} (vals shapes))]
    ;; An edit modeled on a receiver that turns out not to be a native map
    ;; ran user code the walk didn't record. Walk again treating it as opaque.
    (loop [non-native #{} attempts 0]
      (let [answer (try
                     (analyze-body body classes
                                   (assoc options :root body :non-native non-native))
                     (catch clojure.lang.ExceptionInfo e
                       (let [data (ex-data e)]
                         (cond
                           ;; Unsupported layouts and exhausted budgets can hide
                           ;; uses of even the sites we already walked.
                           (::incomplete data) {}
                           (::non-native data) data
                           :else (throw e)))))]
        (if-let [failed (::non-native answer)]
          (if (< attempts 8) (recur (into non-native failed) (inc attempts)) {})
          answer)))))

(defn body-facts
  "Return facts for body in the given compilation unit. Request again after
  rewriting IR. The unit caches only its latest root and record registry
  snapshot. Debug-local frames can publish any live
  local through a throwable, so instrumented bodies get conservative answers.
  All binding and site paths are relative to this snapshot. Include the
  enclosing fn/let/etc. to resolve its bindings."
  [unit body]
  (let [cache (:body-facts unit)
        shapes (:record-shapes @(:config unit))
        previous @cache]
    (cond
      @(:debug-locals? unit) {}
      (and previous (identical? body (nth previous 0)) (identical? shapes (nth previous 1)))
      (nth previous 2)
      :else
      (let [facts (analyze-facts body shapes {})]
        (reset! cache [body shapes facts])
        facts))))

(defn binding-at
  "The binder path for a local use, or nil. The :bindings table describes those
  binder paths. For an alias, query its initializer to find the source binder."
  [facts path]
  (get (:uses facts) path))

(defn binder-uses
  "Map each binder path captured by no closure to the set of its use paths,
  or nil when facts analysis was incomplete."
  [facts]
  (when (seq facts)
    (let [captured (into #{} (mapcat #(map :binding (vals (:captures %))))
                         (vals (:closures facts)))]
      (reduce (fn [acc [use-path binder]]
                (if (contains? captured binder)
                  acc
                  (update acc binder (fnil conj #{}) use-path)))
              {} (:uses facts)))))

(defn- unresolved-origin? [facts origin]
  (or (= :loop-slot (:kind origin))
      (contains? (:recurrent facts) (:binding origin))))

(defn- resolved-origins [facts origins]
  (if (some #(unresolved-origin? facts %) origins)
    (into #{} (map #(if (unresolved-origin? facts %) (first unknown) %)) origins)
    origins))

(defn call-summary-at
  "Summarize this invoke's fixed arity and operand origins, including effects
  of the selected body before normal return. :arguments is indexed by operand.
  Its sets describe possible :read, :identity, :representation, :publish
  (exposure during the call), :return-alias and :return-contains. Returning a
  closure or aggregate does not itself publish its contents. :unknown means
  the argument can have further effects or result flow. :resolved? says the
  immediate dispatch was modeled. Nested calls can still be opaque. Origins
  inside a called body use paths under :call-body at the invoke site.

  These facts concern value flow. A consumer must still preserve execution,
  including effects unrelated to these operands, evaluation order and throws.
  Returns nil for a missing site or incomplete analysis."
  [facts path]
  (when-let [{:keys [args effects returns resolved?]} (get (:calls facts) path)]
    (let [aliases (:aliases facts)
          observed (fn [kind] (reachable (get effects kind #{}) aliases nil))
          read (observed :read)
          identity (observed :identity)
          representation (observed :representation)
          published (reachable (get effects :opaque #{}) (:escape-edges facts) nil)
          returned (reachable returns aliases nil)
          retained (reachable (reduce (fn [out origin]
                                        (into out (get (:contained facts) (:site origin))))
                                      #{} returned)
                              (:flow-edges facts) nil)]
      {:arity (count args)
       :resolved? resolved?
       :returns (resolved-origins facts returns)
       :arguments (mapv (fn [origins]
                          (let [opaque? (intersect? origins published)]
                            (cond-> #{}
                              (intersect? origins read) (conj :read)
                              (intersect? origins identity) (conj :identity)
                              (intersect? origins representation) (conj :representation)
                              opaque? (conj :publish :unknown)
                              (contains? (resolved-origins facts origins) (first unknown)) (conj :unknown)
                              (intersect? origins returned) (conj :return-alias)
                              (intersect? origins retained) (conj :return-contains))))
                        args)})))

(defn origins-at
  "Possible origins at an expression path. :argument identifies an incoming
  formal, including the rest slot. :literal identifies a potentially shared
  literal or load-time value. :allocation identifies a constructor occurrence,
  which may produce many live objects across executions. Different origins
  can alias and no origin guarantees ownership. A singleton :unknown covers
  unresolved locals, unsupported values, coerced or recur-rebound formals, and
  analysis beyond budget."
  [facts path]
  (resolved-origins facts (get (:origins facts) path unknown)))

(defn projection-at
  "A proven lookup at the expression path, or nil. :present? describes the
  key or slot and :origins describes the normal result, including a default
  on a proven miss. The proof says nothing about effects of evaluating operands."
  [facts path]
  (when-let [answer (get (:projections facts) path)]
    (update answer :origins #(resolved-origins facts %))))

(defn contained-at
  "Direct possible contents of the construction at path, or nil for an
  unmodeled site. Includes keys and members as well as values. This describes
  the constructed value, with no guarantee about subsequent mutation."
  [facts path]
  (when-let [children (get (:contained facts) path)]
    (resolved-origins facts children)))

(defn captures-at
  "A closure site's captures by live name, with the binder path and origins
  of each capture. A name from outside the analyzed root has an unknown
  origin and no binder path. Image-only constant data has no live binding."
  [facts path]
  (when-let [closure (get (:closures facts) path)]
    (reduce-kv (fn [out name capture]
                 (assoc out name (update capture :origins #(resolved-origins facts %))))
               {} (:captures closure))))

(defn may-publish?
  "Whether a value at path may become reachable outside the analyzed body,
  or its origin is unresolved. This says nothing about who already owns it."
  [facts path]
  (boolean (some (fn [origin]
                   (or (= :unknown (:kind origin)) (contains? (:published facts) origin)))
                 (origins-at facts path))))

(defn confined?
  "True when every possible origin at path is a known allocation and none
  can become reachable outside this analyzed body. A nested closure's result
  can flow to its caller, or out of the body via an exposed closure."
  [facts path]
  (and (every? (fn [origin] (= :allocation (:kind origin))) (origins-at facts path))
       (not (may-publish? facts path))))

(defn observations-at
  "Possible local observations of the expression's origins. :identity and
  :representation describe recognized uses; :unknown covers opaque uses or
  unresolved provenance. Confinement alone does not rule out observation."
  [facts path]
  (reduce
    (fn [out origin]
      (cond-> out
        (or (= :unknown (:kind origin)) (contains? (:opaque facts) origin)) (conj :unknown)
        (contains? (:identity facts) origin) (conj :identity)
        (contains? (:representation facts) origin) (conj :representation)))
    #{} (origins-at facts path)))

;; --- Ownership --------------------------------------------------------------
;;
;; A version is one value of a map that a chain of edits threads through: a
;; loop slot, a reducer's accumulator, or the result of an edit of one. A
;; region owns its versions when nothing but that chain can see them: every
;; use is a literal-key read, the receiver of a modeled edit, plain flow
;; (a let, an if branch, a do's value), a recur, or the region's own value.
;; Anything else, such as a test, a statement, an operand, a capture or a
;; store, uses the version as an object. The proof is about object identity
;; and visibility, not representation; native-map-at answers that.

(defn- version-closure [facts seeds]
  (let [edits (:edits facts)]
    (loop [versions seeds]
      (let [more (reduce-kv (fn [out p {:keys [receiver]}]
                              (if (intersect? receiver out) (conj out {:kind :edit :site p}) out))
                            versions edits)]
        (if (= more versions) versions (recur more))))))

(defn- carries? [facts versions path]
  (intersect? (get (:origins facts) path) versions))

(defn- child-role [facts parent ppath cpath]
  (let [step (nth cpath (count ppath))]
    (case (:op parent)
      :let (if (or (= :body step) (not (:letrec parent))) :flow :object)
      ;; A nested loop's slot is a different variable.
      :loop (if (= :body step) :flow :object)
      :let-values (if (= :body step) :flow :object)
      :if (if (= :test step) :object :flow)
      :do (if (= :ret step) :flow :object)
      :invoke (if (and (= :args step) (= 0 (nth cpath (inc (count ppath)))))
                (cond (or (contains? (:projections facts) ppath)
                          (contains? (:reads facts) ppath)) :read
                      (contains? (:edits facts) ppath) :edit
                      :else :object)
                :object)
      :recur [:recur (get-in facts [:recurs ppath :loop]) (nth cpath (inc (count ppath)))]
      :object)))

(defn- captures-versions? [facts versions path]
  (or (some #(intersect? (:origins %) versions)
            (vals (get-in facts [:closures path :captures])))
      (some (fn [[p origins]]
              (and (> (count p) (count path)) (= path (subvec p 0 (count path)))
                   (intersect? origins versions)))
            (:origins facts))))

(defn- version-uses
  "Every use of versions inside the region at region-path, as {path role}, or
  nil when one uses a version as an object. The region's own value is :exit."
  [facts region-path versions]
  ;; nil marks a failed walk; the child fold carries it to the end.
  (letfn [(visit [uses node path]
            (cond
              (nil? uses) nil
              (contains? #{:fn :try :load-time-value} (:op node))
              (when-not (captures-versions? facts versions path) uses)
              :else
              (ir/reduce-ir-children-with-path
                (fn [uses child cpath]
                  (when uses
                    (if (carries? facts versions cpath)
                      (let [role (child-role facts node path cpath)]
                        (when-not (= :object role)
                          (visit (assoc uses cpath role) child cpath)))
                      (visit uses child cpath))))
                uses node path)))]
    (when-let [root (:root facts)]
      (visit (cond-> {} (carries? facts versions region-path) (assoc region-path :exit))
             (get-in root region-path) region-path))))

(defn- native? [facts origin]
  (or (contains? (:native facts) origin)
      (and (contains? #{:literal :allocation} (:kind origin))
           (contains? (:map-sites facts) (:site origin)))))

(defn native-map-at
  "Prove that the value at path is always a native persistent map whose keys
  are all scalars: built in this body with literal keys, declared by the
  caller, or an edit or loop slot only ever holding one. Returns {:origins ...}, or nil when a consumer must guard
  with pmap? at run time instead."
  [facts path]
  (let [origins (get (:origins facts) path)]
    (when (and (seq origins) (every? #(native? facts %) origins))
      {:origins origins})))

(defn- map-layout
  "The keyword keys of a native map literal, in order, when it is the only
  origin at path and fits an array map."
  [facts path]
  (let [origins (get (:origins facts) path)
        origin (first origins)]
    (when (and (= 1 (count origins)) (native? facts origin))
      (if-let [[_ name] (when (= :native-local (first (:site origin))) (:site origin))]
        (get (:native-locals facts) name)
        (let [node (get-in (:root facts) (:site origin))
              ks (map first (:pairs node))]
          (when (and (= :map (:op node)) (<= 1 (count ks) 8)
                     (every? #(and (= :const (:op %)) (keyword? (:val %))) ks)
                     (apply distinct? (map :val ks)))
            (mapv :val ks)))))))

(defn owned-at
  "Prove that the region at region-path owns the versions grown from seeds.
  Returns {:uses {path role} :edits {path edit} :reads {path read} :guard g}
  or nil. A role is :exit, :flow, :read, :edit, or [:recur loop-path index];
  the consumer decides which recurs and edit shapes it can lower. An edit
  is {:op :assoc|:dissoc|:update :keys [...]} (keys nil when computed). :guard
  is {:root [\"clojure.core\" \"update\"]} when an update was modeled: the
  model holds only while that root is the standard one.

  Versions are not proven native maps unless the seeds are; ask
  native-map-at. The proof assumes one-shot control (see the ns doc)."
  [facts region-path seeds]
  (when (every? #(native? facts %) seeds)
    (let [versions (version-closure facts seeds)]
      (when-let [uses (version-uses facts region-path versions)]
        (let [edits (into {} (keep (fn [[p role]]
                                     (when (= :edit role)
                                       (let [edit-path (pop (pop p))]
                                         [edit-path (dissoc (get (:edits facts) edit-path) :receiver)]))))
                          uses)
              ;; An edit of a version and of some other map is a merge the
              ;; chain can't own.
              mixed? (some (fn [[p _]] (not-every? versions (get-in facts [:edits p :receiver]))) edits)]
          (when-not mixed?
            {:uses uses :edits edits
             :reads (into {} (keep (fn [[p role]]
                                     (when (= :read role)
                                       (let [read-path (pop (pop p))]
                                         [read-path (get (:reads facts) read-path
                                                         (get (:projections facts) read-path))]))))
                          uses)
             :guard (when (some #(= :update (:op (val %))) edits)
                      {:root ["clojure.core" "update"]})}))))))

(defn loop-slot-proof
  "Prove that loop slot i of the loop at loop-path holds a private fixed-key
  array map: it starts as a keyword-keyed map literal, every version is
  owned by the loop body (see owned-at), and each recur carrying one feeds
  it back to the same slot. Adds :layout, the literal's keys in order.
  Fields, edit shapes and the update guard are the consumer's to check."
  [facts loop-path i]
  (let [binder (into loop-path [:bindings i 0])
        slot {:kind :loop-slot :site binder}]
    (when-let [layout (map-layout facts (into loop-path [:bindings i 1]))]
      (when-let [proof (owned-at facts loop-path #{slot})]
        (when (every? (fn [[_ role]]
                        (or (keyword? role)
                            (= role [:recur loop-path i])))
                      (:uses proof))
          (assoc proof :layout layout))))))

(defn region-facts
  "Facts for body with caller assumptions, uncached. :native-locals maps
  a free local's name to the keyword keys of the native map literal it is
  bound to outside body."
  [unit body options]
  (if @(:debug-locals? unit)
    {}
    (analyze-facts body (:record-shapes @(:config unit)) options)))

(defn- private-reducer-step? [callback edit-path]
  ;; The driver hands the step a map it built (the seed or a previous step's
  ;; answer), and the step's only use of it is the edit it returns. A key or
  ;; value that reads or retains the accumulator, even inside a closure, is
  ;; an object use. A no-op edit returning that same version is still owned.
  (let [param [:arities 0 :params 0]
        facts (analyze-facts callback {} {:reducer-edit-path edit-path
                                          :native-arguments #{param}})
        proof (owned-at facts edit-path #{{:kind :argument :binding param}})]
    (= {edit-path :exit (conj edit-path :args 0) :edit} (:uses proof))))

(defn reducer-confinement-at
  "Prove private intermediate accumulator versions at a reduce-kv call in
  this IR revision. Returns nil for unsupported calls (including reduce).
  The three-argument query and unknown frame modes return nil. Pass
  :opaque-accumulator-frames only if the consumer can establish, for the
  final executable, that neither old accumulators nor their replacement can
  be obtained through live or captured frames. This covers the driver and
  assoc as well as the callback, including indirect calls during hashing or
  equality and exceptions that retain a continuation. Re-entry follows the
  namespace's continuation policy. Debug-local emission is refused even
  with this assertion.

  For example, a closed compilation can establish the condition by keeping
  the relevant frames free of visible locals and excluding access through
  raw Scheme, native interop or any other continuation inspector on the
  paths that can run with the accumulator live. Chez --opt drops naming
  information but the native inspector can still read unnamed slots.
  Gambit's empty jolt.debug frames likewise say nothing about native slot
  access. Neither a host tag, the IR optimization mode, nor the settings of
  the compiler running this analysis certify later code generation. Carry
  the obligation through deferred/cross compilation and re-establish it
  before using the proof for different code or a different target.

  A proof identifies the :step assoc occurrence. :guard is nil for a source
  proven to be a native map, or specifies the host predicate pmap? on the
  evaluated third operand. This is the exact branch in jolt-reduce-kv,
  ahead of IKVReduce lookup. Map interfaces and type hints cannot prove it.
  The two call heads must reach the core intrinsics, which do not read a
  Var root. Calls through locals or other values have no such proof.

  Evaluate operands once in source order and fall back with those values
  on a failed guard. Treat the possibly pooled seed as immutable and
  return it on empty input. Preserve capture evaluation, pmap-kv-reduce
  visitation order, key/value evaluation, assoc behavior and exceptions
  without retrying a step. This callback can only return a map on normal
  completion. Callbacks returning Reduced are outside the proof. A builder
  must separately match persistent assoc's representation (including
  promotion, iteration order and metadata)."
  ([unit body path]
   (reducer-confinement-at unit body path nil))
  ([unit body path frame-access]
   (when (and (= :opaque-accumulator-frames frame-access) (not @(:debug-locals? unit)))
     (let [call (get-in body path)]
       (when (core-native-call? call "reduce-kv" 3 "jolt-reduce-kv")
         (let [[callback seed] (:args call)
               arity (first (:arities callback))
               edit-path [:arities 0 :body]
               edit (:body arity)]
           (when (and (= :map (:op seed)) (empty? (:pairs seed))
                      (ir/single-fixed-arity-fn? callback)
                      (= 3 (count (:params arity))) (uncoerced? arity)
                      (not (or (:name callback) (:once callback)))
                      (core-native-call? edit "assoc" 3 "jolt-assoc3")
                      (= :local (:op (get-in edit [:args 0])))
                      (private-reducer-step? callback edit-path))
             {:driver :native-map-reduce-kv
              :step (into (conj path :args 0) edit-path)
              :guard (when-not (or (= :map (:op (get-in body (conj path :args 2))))
                                   (native-map-at (body-facts unit body) (conj path :args 2)))
                       {:predicate "pmap?" :argument 2})})))))))
