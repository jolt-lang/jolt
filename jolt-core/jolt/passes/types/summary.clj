(ns jolt.passes.types.summary
  "Constrained function summaries for jolt.passes.types: what a fn literal
  returns in terms of its arguments' types, built once with a type variable per
  param and instantiated at each direct call, plus the requirements its body
  provably places on them. The inference walk calls in here; nothing here
  recurses into it except through the infer fn it is handed."
  (:require [jolt.ir :as ir]
            [jolt.op-registry :as op-registry]
            [jolt.passes.types.check :refer [type-name not-number?]]
            [jolt.passes.types.constraint :as c]
            [jolt.passes.types.lattice :refer [join erase-decl]]))

(defn- ty [r] (nth r 0))
(defn- nd [r] (nth r 1))
(defn- nds [orig rs] (ir/keep-mapped orig rs nd))

(defn infer-seeded
  "Infer a fn literal with params seeded by index (seeds: param-index -> type),
  other params :any, captured locals from tenv. Returns [ret-type node'], ret the
  join of the arities' tail types. A seeded :double param becomes a ^double
  nhint (a reduce accumulator over 0.0) so the numeric pass unboxes it."
  [infer node seeds tenv env]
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
                      [ret-ty (ir/ann-ir (ir/assoc-ir a :body (nd br)) :nhints
                                (let [existing (into {} (get a :nhints))]
                                  (if (= ret-ty :double) (merge nh existing) existing)))]))
                  (get node :arities))
        rets (mapv (fn [r] (erase-decl (ty r))) res)
        ret (if (empty? rets) :any (reduce join (first rets) (rest rets)))]
    [ret (ir/assoc-ir node :arities (nds (get node :arities) res))]))

;; A requirement is an argument a numeric op of the body is handed on every run
;; of the body that returns or throws past it: the op is not under a branch, a
;; nested fn, a catching try or a node this pass does not know
;; (:summary-conditional?), and the argument is the param itself.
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

;; Both types are sound for the call, so the one under the other is kept; of two
;; that do not compare, the summary's, which saw the arguments.
(defn- precise-result [summary fallback]
  (let [joined (join summary fallback)]
    (if (= joined summary) fallback summary)))

(defn call-result
  "The type of a direct call to a fn with SUMMARY given its ARG-TYPES, no less
  precise than FALLBACK (what the call types as without the summary). An
  argument the body provably rejects is reported, and the call keeps FALLBACK:
  the diagnostic is the finding, not a type for code past it."
  [summary arg-types env pos fnode fallback]
  ;; a caller's ^String is its own contract, and no proof for the callee
  (let [arg-types (mapv erase-decl arg-types)
        state (get env :cstate)
        instantiated (instantiate-summary state summary)
        params (:arrow instantiated)]
    (if (not= (count params) (count arg-types))
      fallback
      (let [unified (mapv (fn [p a] (c/unify state p a)) params arg-types)
            conflict (first (keep-indexed (fn [i u] (when (= :none u) i)) unified))
            rejected (if (some? conflict)
                       [conflict (nth arg-types conflict)]
                       (some (fn [[t domain argpos]]
                               (let [actual (c/resolve-type state t)]
                                 (when (and (= :num domain) (not-number? actual))
                                   [argpos actual])))
                             (:requires instantiated)))]
        (if rejected
          (do (report-rejection! env pos (nth rejected 0) (nth rejected 1) fnode) fallback)
          (precise-result (c/ground state (:ret instantiated)) fallback))))))

;; One fixed arity, no rest param and no hint of any kind: a hint is a contract
;; the body's emit relies on, which a summary over bare variables would not see.
;; A top-level defn names its fn (allow-named?); a named local fn can call
;; itself by that name, which its summary would not cover.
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
  "{:summary s :node node'} for an eligible fn literal NODE, or nil. The body is
  inferred with a fresh type variable per param, as a fn body of its own: the
  enclosing fn's self/loop context and branch state do not reach it (infer-fn)."
  ([infer-fn node tenv env] (build infer-fn node tenv env false))
  ([infer-fn node tenv env allow-named?]
   (when (eligible-fn? node allow-named?)
     (let [params (get (first (get node :arities)) :params)
           state (get env :cstate)
           vars (mapv (fn [_] (c/fresh-var state)) params)
           seeds (into {} (map-indexed (fn [i t] [i t]) vars))
           param-pos (into {} (map-indexed (fn [i t] [(:var t) i]) vars))
           requirements (atom [])
           sub (assoc env :summary? true :summary-conditional? false
                      :summary-params param-pos :requirements requirements
                      :self-name nil :self-key nil :self-params nil
                      :in-loop? false :loop-recurs nil)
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

(defn collect-defs!
  "Summarize each def in SPEC (jolt.passes.types.program/wp-specializable) whose
  var a call can only reach that body: not ^:redef/^:dynamic. MK-ENV makes a
  fresh walk env for the unit."
  [mk-env infer-fn unit nodes spec]
  (reset! (:fn-summaries unit) {})
  (doseq [node nodes
          :when (= :def (get node :op))
          :let [k (str (get node :ns) "/" (get node :name)) s (get spec k)]
          :when (and s (not (:rebindable? s)))]
    (when-let [built (build infer-fn (get node :init) {} (mk-env unit false false) true)]
      (swap! (:fn-summaries unit) assoc k (:summary built)))))

(defn- all-any-env [params]
  (reduce (fn [e p] (assoc e p :any)) {} params))

(defn check-user-call
  "Strict mode: report a call to a registered user fn that provably throws —
  either a WRONG ARITY (the registered fn has one fixed arity, so a different
  arg count always throws) or an argument whose concrete type the body
  rejects. For the latter, re-check the body with ONLY that parameter bound to
  its arg type (others :any); a diagnostic the all-:any body did not already
  have means the argument alone is provably wrong. Monotonic — binding a
  concrete type can only ADD error-domain hits — so no false positive.
  Cycle-guarded (env's checking-set) so mutually recursive fns terminate.
  INFER-COUNT types a body under a tenv and answers its diagnostic count."
  [infer-count key sig arg-types pos env]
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
            ;; arity is provably wrong regardless of types — report and stop (the
            ;; per-arg type re-check would bind params positionally, meaningless
            ;; under a mismatch)
            (swap! (get env :diags) conj
                   {:op :user-call :type :arity :level :warn :pos pos
                    :msg (str "wrong number of args (" nargs ") passed to `"
                              (:name sig) "` (expected " npar ")")})
            ;; each probe is memoized by [key i argtype] so the same fn re-checked
            ;; across call sites in this form re-infers its body at most once per
            ;; (param, type).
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
