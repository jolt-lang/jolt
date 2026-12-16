(ns jolt.passes.types.summary
  "Constrained function summaries and direct-call success checking."
  (:require [jolt.ir :as ir]
            [jolt.op-registry :as op-registry]
            [jolt.passes.types.check :refer [type-name not-number?]]
            [jolt.passes.types.constraint :as c]
            [jolt.passes.types.lattice :refer [join erase-decl struct-safe? mark-struct]]))

(defn- ty [r] (nth r 0))
(defn- nd [r] (nth r 1))
(defn- nds [orig rs] (ir/keep-mapped orig rs nd))

(defn infer-local [local-hint node tenv env]
  (let [binding (get tenv (get node :name))]
    (if (:fn-scheme binding)
      [:any node]
      (let [t (if (or (nil? binding) (= :any binding))
                (local-hint node binding env)
                binding)]
        [t (if (struct-safe? t) (mark-struct node t) node)]))))

(defn infer-seeded [infer node seeds tenv env]
  (let [res (mapv (fn [a]
                    (let [params (get a :params)
                          pe (reduce (fn [e i]
                                       (assoc e (nth params i)
                                              (let [s (get seeds i)] (if s s :any))))
                                     tenv (range (count params)))
                          pe (if (get a :rest) (assoc pe (get a :rest) :any) pe)
                          nh (reduce (fn [h i]
                                       (let [s (get seeds i)]
                                         (if (= s :double) (assoc h (nth params i) :double) h)))
                                     {} (range (count params)))
                          br (infer (get a :body) pe env)
                          ret-ty (ty br)]
                      [(ty br) (ir/ann-ir (ir/assoc-ir a :body (nd br)) :nhints
                                 (let [existing (into {} (get a :nhints))]
                                   (if (= ret-ty :double) (merge nh existing) existing)))]))
                  (get node :arities))
        rets (mapv (fn [r] (erase-decl (ty r))) res)
        ret (if (empty? rets) :any (reduce join (first rets) (rest rets)))]
    [ret (ir/assoc-ir node :arities (nds (get node :arities) res))]))

(defn infer-let [infer build-summary node tenv env]
  (let [binds (get node :bindings)
        recursive? (ir/letrec? node)
        initial (if recursive?
                  (reduce (fn [te b] (assoc te (nth b 0) :any)) tenv binds)
                  tenv)
        result (loop [i 0 te initial out []]
                 (if (< i (count binds))
                   (let [name (nth (nth binds i) 0)
                         init (nth (nth binds i) 1)
                         built (when-not recursive? (build-summary init te env))
                         inferred (when-not built (infer init te env))
                         summary (:summary built)
                         t (if summary {:fn-scheme summary}
                               (let [t (ty inferred)] (if (nil? t) :any t)))
                         init-node (if built (:node built) (nd inferred))]
                     (recur (inc i) (assoc te name t) (conj out [name init-node])))
                   [te out]))
        body (infer (get node :body) (nth result 0) env)]
    [(ty body)
     (ir/assoc-ir node :bindings (ir/keep-bindings binds (nth result 1)) :body (nd body))]))

(defn collect-requirements! [call arg-types env]
  (when (and (:summary? env) (not (:summary-conditional? env)) (:cn call)
             (contains? op-registry/num-arg-ops (:cn call))
             (not (and (= 1 (count arg-types))
                       (contains? op-registry/arg1-identity-ops (:cn call)))))
    (doseq [t arg-types]
      (let [argpos (get (:summary-params env) (:var t))]
        (when (some? argpos)
          (swap! (:requirements env) conj [t :num argpos]))))))

(defn- instantiate-summary [state summary]
  (c/instantiate state
                 {:forall (:forall summary)
                  :type {:arrow (:params summary) :ret (:ret summary)
                         :requires (:requires summary)}}))

(defn- report-rejection! [env pos argpos t fnode]
  (when (get env :checking?)
    (let [var? (= :var (get fnode :op))
          fname (str (get fnode :ns) "/" (get fnode :name))]
      (swap! (get env :diags) conj
             {:op (if var? :user-call :local-call) :argpos argpos :type (type-name t)
              :level (if (get env :caught?) :warn :error) :pos pos
              :msg (if var?
                     (str "argument " (inc argpos) " to `" fname "` is "
                          (type-name t) ", which its body provably rejects")
                     (str "argument " (inc argpos) " to a local function is "
                          (type-name t) ", which its body provably rejects"))}))))

(defn- precise-result [summary fallback]
  (if (nil? fallback)
    summary
    (let [joined (join summary fallback)]
      (cond (= joined fallback) summary
            (= joined summary) fallback
            :else summary))))

(defn call-result [summary args env pos fnode fallback]
  (let [state (get env :cstate)
        instantiated (instantiate-summary state summary)
        params (:arrow instantiated)]
    (if (not= (count params) (count args))
      :any
      (let [unified (mapv (fn [p a] (c/unify state p a)) params args)
            conflict (first (keep-indexed (fn [i u] (when (= :none u) i)) unified))]
        (if (some? conflict)
          (do (report-rejection! env pos conflict (nth args conflict) fnode) :none)
          (let [rejected (some (fn [[t domain argpos]]
                                 (let [actual (c/resolve-type state t)]
                                   (when (and (= :num domain) (not-number? actual))
                                     [argpos actual])))
                               (:requires instantiated))]
            (if rejected
              (do (report-rejection! env pos (nth rejected 0) (nth rejected 1) fnode) :none)
              (precise-result (c/ground state (:ret instantiated)) fallback))))))))

(defn- eligible-fn? [node allow-named?]
  (and (= :fn (get node :op))
       (or allow-named? (nil? (get node :name)))
       (not (get node :once))
       (= 1 (count (get node :arities)))
       (let [a (first (get node :arities))]
         (and (nil? (get a :rest))
              (nil? (get a :ret-nhint))
              (empty? (get a :nhints))
              (empty? (get a :ahints))
              (empty? (get a :phints))
              (empty? (get a :uphints))))))

(defn build
  ([infer-fn node tenv env] (build infer-fn node tenv env false))
  ([infer-fn node tenv env allow-named?]
   (when (eligible-fn? node allow-named?)
     (let [params (get (first (get node :arities)) :params)
           state (get env :cstate)
           vars (mapv (fn [_] (c/fresh-var state)) params)
           seeds (into {} (map-indexed (fn [i t] [i t]) vars))
           param-pos (into {} (map-indexed (fn [i t] [(:var t) i]) vars))
           requirements (atom [])
           sub (assoc env :summary? true :summary-params param-pos :requirements requirements)
           result (infer-fn node seeds tenv sub)
           generalized (c/generalize state tenv
                                     {:arrow vars :ret (nth result 0)
                                      :requires @requirements})
           t (:type generalized)]
       {:summary {:forall (:forall generalized)
                  :params (:arrow t)
                  :ret (:ret t)
                  :requires (:requires t)}
        :node (nth result 1)}))))

(defn- var-key [node]
  (str (get node :ns) "/" (get node :name)))

(defn collect-defs! [mk-env infer-fn unit nodes]
  (reset! (:fn-summaries unit) {})
  (let [counts (reduce (fn [m node]
                         (if (= :def (get node :op))
                           (update m (var-key node) (fnil inc 0))
                           m))
                       {} nodes)
        invalid (reduce (fn [s node]
                          (if (and (= :def (get node :op))
                                   (or (not= 1 (get counts (var-key node)))
                                       (get (get node :meta) :dynamic)
                                       (ir/closed-world-opt-out? (get node :meta))))
                            (conj s (var-key node))
                            s))
                        #{} nodes)]
    (reset! (:invalid-vars unit) invalid)
    (doseq [node nodes
            :when (and (= :def (get node :op))
                       (not (contains? invalid (var-key node))))]
      (let [env (mk-env unit false false)]
        (when-let [built (build infer-fn (get node :init) {} env true)]
          (swap! (:fn-summaries unit) assoc (var-key node) (:summary built)))))))

(defn- all-any-env [params]
  (reduce (fn [e p] (assoc e p :any)) {} params))

(defn check-user-call [infer-count key sig arg-types pos env]
  (let [cset (get env :checking-set)]
    (when (not (contains? @cset key))
      (let [prev @cset]
        (reset! cset (conj prev key))
        (let [params (:params sig)
              body (:body sig)
              npar (count params)
              nargs (count arg-types)
              memo (get env :diag-memo)]
          (if (not= npar nargs)
            (swap! (get env :diags) conj
                   {:op :user-call :type :arity :level :warn :pos pos
                    :msg (str "wrong number of args (" nargs ") passed to `"
                              (:name sig) "` (expected " npar ")")})
            (let [base-env (all-any-env params)
                  base (let [bk [:base key]]
                         (if (contains? @memo bk)
                           (get @memo bk)
                           (let [b (infer-count body base-env env)]
                             (swap! memo assoc bk b) b)))]
              (reduce
                (fn [_ i]
                  (let [at (nth arg-types i)]
                    (when (and (not= at :any) (not= at :truthy))
                      (let [mk [:arg key i at]
                            rejects (if (contains? @memo mk)
                                      (get @memo mk)
                                      (let [r (> (infer-count body (assoc base-env (nth params i) at) env) base)]
                                        (swap! memo assoc mk r) r))]
                        (when rejects
                          (swap! (get env :diags) conj
                                 {:op :user-call :argpos i :type (type-name at) :level :warn :pos pos
                                  :msg (str "argument " (inc i) " to `" (:name sig)
                                            "` is " (type-name at)
                                            ", which its body provably rejects")})))))
                  nil)
                nil (range npar)))))
        (reset! cset prev)))))
