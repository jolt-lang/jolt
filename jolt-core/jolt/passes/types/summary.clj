(ns jolt.passes.types.summary
  "Constrained function summaries for jolt.passes.types: what a fn literal
  returns in terms of its arguments' types, built once with a type variable per
  param and instantiated at each direct call, plus the kinds of value its body
  provably takes for each. The inference walk calls in here; nothing here
  recurses into it except through the infer fn it is handed."
  (:require [jolt.passes.types.check :refer [type-name outside? emit-diag!]]
            [jolt.passes.types.constraint :as c]
            [jolt.passes.loop-vars :refer [once-per-nest]]
            [jolt.passes.types.lattice :refer [join erase-decl]]))

(defn- instantiate-summary [state summary]
  (c/instantiate state
                 {:forall (:forall summary)
                  :type {:arrow (:params summary) :ret (:ret summary)}}))

(defn- report-rejection! [env node argpos t]
  (when (get env :checking?)
    (let [fnode (get node :fn) var? (= :var (get fnode :op))]
      (emit-diag! env :error node
                  {:op (if var? :user-call :local-call) :argpos argpos :type (type-name t)
                   :msg (str "argument " (inc argpos) " to "
                             (if var? (str "`" (get fnode :ns) "/" (get fnode :name) "`") "a local function")
                             " is " (type-name t) ", which its body provably rejects")}))))

;; Both types are sound for the call, so the one under the other is kept; of two
;; that do not compare, the summary's, which saw the arguments.
(defn- precise-result [summary fallback]
  (let [joined (join summary fallback)]
    (if (= joined summary) fallback summary)))

;; does a param taking what DOMAIN says, or anything for nil, take no value of type T?
(defn- refuses? [domain t] (and (some? domain) (outside? t (get domain :kinds))))

(defn call-result
  "The type of the call NODE, a direct one to a fn with SUMMARY, given its ARG-TYPES,
  no less precise than FALLBACK (what the call types as without the summary). An
  argument the body provably rejects is reported, and the call keeps FALLBACK:
  the diagnostic is the finding, not a type for code past it."
  [summary arg-types env node fallback]
  ;; a caller's ^String is its own contract, and no proof for the callee
  (let [arg-types (mapv erase-decl arg-types)
        state (get env :cstate)
        instantiated (instantiate-summary state summary)
        params (:arrow instantiated)]
    (if (not= (count params) (count arg-types))
      fallback
      (let [unified (mapv (fn [p a] (c/unify state p a)) params arg-types)
            rejected (first (keep-indexed
                              (fn [i t]
                                (when (or (= :none (nth unified i)) (refuses? (nth (:takes summary) i) t)) i))
                              arg-types))]
        (if (some? rejected)
          (do (report-rejection! env node rejected (nth arg-types rejected)) fallback)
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

;; What the body says of its params by answering (jolt.passes.outcomes) is what it
;; takes for them: a run handed anything else throws. Only a run that goes on for ever
;; need not get that far, and the facts of one already allow for it (types infer-if).
;; They hold of the first run through the body, so of the arguments, even for a param
;; that a recur rebinds.

(defn build
  "{:summary s :node node'} for an eligible fn literal NODE, or nil. The body is
  inferred with a fresh type variable per param; INFER-FN gives a param that a
  recur or self-call rebinds none. INFER-FN answers [ret-type node' facts]. A summary's
  :takes has a domain (jolt.passes.types.signatures) for each param, or nil."
  ([infer-fn node tenv env] (build infer-fn node tenv env false))
  ([infer-fn node tenv env allow-named?]
   (when (eligible-fn? node allow-named?)
     (let [params (get (first (get node :arities)) :params)
           state (get env :cstate)
           vars (once-per-nest env node #(mapv (fn [_] (c/fresh-var state)) params))
           [ret node' facts] (infer-fn node {:seeds vars} tenv (assoc env :summary? true))
           generalized (c/generalize state tenv {:arrow vars :ret ret})
           t (:type generalized)]
       {:summary {:forall (:forall generalized)
                  :params (:arrow t)
                  :ret (:ret t)
                  ;; of two params of one name the body sees the last
                  :takes (vec (map-indexed (fn [i p] (when-not (some #{p} (subvec params (inc i))) (get facts p)))
                                           params))}
        :node node'}))))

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
