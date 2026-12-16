(ns jolt.passes.types.signatures
  "External numeric and record declarations, and their closed-world emission."
  (:require [clojure.edn :as edn]
            [jolt.ir :refer [map-ir-children assoc-ir]]
            [jolt.passes.types.lattice :refer [nilable?]]))

(defn- signature-error
  [msg path extra cause]
  (throw (ex-info (str "type signature file" (when path (str " " path)) ": " msg)
                  (merge {:signatures-error true} extra (when path {:path path}))
                  cause)))

(defn- read-signature-edn [s path]
  (try (edn/read-string s)
       (catch :default e
         (signature-error (str "invalid EDN: " (ex-message e)) path {} e))))

(defn- normalize-sig-type [t]
  (cond (= t :double) :double (= t :long) :long (string? t) t :else nil))

(defn- normalize-arity-spec [spec]
  (let [ps (get spec :params)
        ps (when (vector? ps) (mapv normalize-sig-type ps))
        ret (normalize-sig-type (get spec :ret))
        ret (when (contains? #{:double :long} ret) ret)]
    (cond-> {}
      (some? ps) (assoc :params ps)
      ret (assoc :ret ret))))

(defn- normalize-arities [arities]
  (reduce (fn [out [arity spec]]
            (if (and (integer? arity) (not (neg? arity)) (map? spec))
              (let [entry (normalize-arity-spec spec)]
                (if (empty? entry) out (assoc out arity entry)))
              out))
          {} arities))

(defn- normalize-var [[k v]]
  (let [fqn (cond (string? k) k (symbol? k) (str k) :else nil)
        nested (get v :arities)
        arities (if (map? nested) nested (if (map? v) v {}))]
    (when fqn [fqn {:arities (normalize-arities arities)}])))

(defn- parse-sidecar [s path]
  (let [m (read-signature-edn s path)]
    (when-not (map? m)
      (signature-error "expected an EDN map with :version 1 and :vars" path {} nil))
    (when-not (= 1 (get m :version))
      (signature-error "expected :version 1" path {:version (get m :version)} nil))
    (when-not (map? (get m :vars))
      (signature-error "expected a :vars map" path {} nil))
    (reduce (fn [out entry]
              (if-let [[fqn v] (normalize-var entry)]
                (assoc out fqn v)
                out))
            {} (get m :vars))))

(defn parse-type-signatures
  "Parse S into {\"ns/name\" {:arities {arity-count {:params [...] :ret ...}}}}.
  Unsupported types and invalid arity entries are ignored; malformed documents
  and unsupported versions raise an exception with :signatures-error data."
  [s]
  (parse-sidecar s nil))

(defn read-type-signature-file
  "Read and parse the sidecar at PATH, retaining PATH and the original cause in
  any file or parse error."
  [path]
  (let [s (try (slurp path)
               (catch :default e
                 (signature-error (str "cannot read: " (ex-message e)) path {} e)))]
    (parse-sidecar s path)))

(defn env-type-signatures []
  (let [path (jolt.host/getenv "JOLT_TYPE_SIGNATURES")]
    (if (or (nil? path) (= path "") (false? path))
      {}
      (read-type-signature-file path))))

(defn set-type-signatures!
  "Install an external signature map on UNIT (replaces any file/env sidecar)."
  [unit m]
  (reset! (:type-signatures unit) (or m {})))

(defn- source-hint-names [a]
  (reduce (fn [out k]
            (into out (map (fn [p] (nth p 0))) (get a k)))
          #{}
          [:source-hints :nhints :uphints :phints :ahints :dead-hints]))

(defn- add-param-hint [[nh uph] p t]
  (cond
    (contains? #{:double :long} t) [(conj nh [p t]) uph]
    (string? t) [nh (conj uph [p t])]
    :else [nh uph]))

(defn- merge-param-hints [a ptypes]
  (let [params (get a :params)
        have (source-hint-names a)]
    (reduce (fn [[nh uph :as hints] i]
              (let [p (nth params i)
                    t (get ptypes i nil)]
                (if (or (contains? have p) (nil? t))
                  hints
                  (add-param-hint hints p t))))
            [(or (get a :nhints) []) (or (get a :uphints) [])]
            (range (min (count params) (count ptypes))))))

(defn- apply-arity-signature [a spec]
  (if (nil? spec)
    a
    (let [ptypes (or (get spec :params) [])
          nh0 (or (get a :nhints) [])
          uph0 (or (get a :uphints) [])
          [nh uph] (merge-param-hints a ptypes)
          a1 (cond-> a
               (not= nh nh0) (assoc :nhints nh)
               (not= uph uph0) (assoc :uphints uph))
          ret (get spec :ret)]
      (if (and ret (nil? (get a1 :ret-nhint)))
        (assoc a1 :ret-nhint ret)
        a1))))

(defn- apply-def-signature [node sigs]
  (let [fqn (str (get node :ns) "/" (get node :name))
        arities (get (get sigs fqn) :arities)
        init (get node :init)]
    (if (and (= :def (get node :op)) (map? arities) (= :fn (get init :op)))
      (assoc node :init
             (assoc init :arities
                    (mapv (fn [a]
                            (apply-arity-signature
                              a (when (nil? (get a :rest))
                                  (get arities (count (get a :params))))))
                          (get init :arities))))
      node)))

(defn- apply-invoke-return [node sigs]
  (let [f (get node :fn)]
    (if (and (= :invoke (get node :op))
             (= :var (get f :op))
             (nil? (get f :num-ret)))
      (let [k (str (get f :ns) "/" (get f :name))
            ret (get-in sigs [k :arities (count (get node :args)) :ret])]
        (if ret
          (assoc-ir node :fn (assoc-ir f :num-ret ret))
          node))
      node)))

(defn apply-type-signatures
  "Apply UNIT's sidecar to matching fixed arities and direct calls. Numeric hints
  use existing coercions; record params become guarded :uphints. Existing source
  hints win, and standalone var values receive no return declaration."
  [node unit]
  (let [sigs @(:type-signatures unit)]
    (if (empty? sigs)
      node
      (letfn [(walk [n]
                (apply-invoke-return (map-ir-children walk n) sigs))]
        (apply-def-signature (walk node) sigs)))))

(defn- signature-param-type [t shapes]
  (cond
    (= t :double) :double
    (= t :long) :long
    (and (map? t) (some? (get t :struct)) (not (nilable? t)) (some? (get t :type)))
    (let [tag (get t :type)]
      (reduce (fn [found k]
                (if (and (nil? found) (= tag (get (get shapes k) :type))) k found))
              nil (sort (keys shapes))))
    :else nil))

(defn- memo-rets [memo]
  (reduce (fn [m e]
            (if (and e (some? (get e :owner)) (some? (get e :ret)))
              (assoc m (get e :owner) (get e :ret))
              m))
          {} memo))

(defn- var-signature [k params ptypes rets shapes]
  (let [ps (get params k)
        pts (get ptypes k)
        pout (mapv (fn [i] (signature-param-type (get pts i nil) shapes))
                   (range (count ps)))
        r (get rets k)
        ret (when (contains? #{:double :long} r) r)
        has-param? (reduce (fn [hit x] (or hit (some? x))) false pout)]
    (when (or has-param? ret)
      [k {:arities
          (sorted-map (count ps)
                      (cond-> {:params pout}
                        ret (assoc :ret ret)))}])))

(defn wp-signatures
  "Build a canonical sidecar from the last sound whole-program inference run.
  Concrete numeric/record params and numeric returns are emitted; empty and
  non-converged runs produce an empty :vars map."
  [unit]
  (let [last @(:wp-last unit)]
    (if (or (nil? last) (not (:sound? last)))
      {:version 1 :vars (sorted-map)}
      (let [shapes (or (:record-shapes last) (get @(:config unit) :record-shapes) {})
            params (or (:params last)
                       (reduce-kv (fn [m k s] (assoc m k (:params s))) {} (:spec last)))
            ptypes (or (:ptypes last) {})
            rets (if (contains? last :rets) (:rets last) (memo-rets (or (:memo last) [])))
            rets (or rets {})]
        {:version 1
         :vars
         (reduce (fn [out k]
                   (if-let [[fqn v] (var-signature k params ptypes rets shapes)]
                     (assoc out fqn v)
                     out))
                 (sorted-map) (sort (keys params)))}))))

(defn wp-signatures-edn
  "The canonical wp-signatures map as an EDN string."
  [unit]
  (pr-str (wp-signatures unit)))
