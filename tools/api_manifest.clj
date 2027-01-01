(ns api-manifest
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk])
  (:import [java.lang.module ModuleFinder]
           [java.lang.reflect Modifier]
           [java.net URI]
           [java.nio.file FileSystems Files LinkOption]))

(def ^:private exported-packages
  (delay
    (into #{}
          (for [module (.findAll (ModuleFinder/ofSystem))
                export (.exports (.descriptor module))
                :when (not (.isQualified export))]
            [(.name (.descriptor module)) (.source export)]))))

(def ^:private jrt-filesystem
  (delay (FileSystems/getFileSystem (URI. "jrt:/"))))

(defn- package-name [class-name]
  (let [i (.lastIndexOf ^String class-name ".")]
    (if (neg? i) "" (subs class-name 0 i))))

(defn- jrt-class? [module-name class-name]
  (let [root (.getPath @jrt-filesystem (str "/modules/" module-name)
                       (make-array String 0))
        path (.resolve root (str (.replace ^String class-name "." "/") ".class"))]
    (Files/exists path (make-array LinkOption 0))))

(defn- official-class [class-name]
  (when (str/starts-with? class-name "java.")
    (let [class (try
                  (Class/forName class-name false (ClassLoader/getSystemClassLoader))
                  (catch Throwable _ nil))]
      (when (and class (Modifier/isPublic (.getModifiers class)))
        (let [module-name (.getName (.getModule class))]
          (when (and (contains? @exported-packages
                                [module-name (package-name class-name)])
                     (jrt-class? module-name class-name))
            class))))))

(defn- class-type-name [class]
  (.getTypeName ^Class class))

(defn- member-key [member]
  [(:kind member) (:name member) (:static? member) (:params member)])

(defn- member-sort-key [member]
  (conj (member-key member) (:return member) (:type member)))

(defn- deduplicate-members [members]
  (->> members
       (sort-by member-sort-key)
       (partition-by member-key)
       (mapv first)))

(defn- official-method [method]
  (when-not (or (.isBridge method) (.isSynthetic method))
    {:kind :method
     :name (.getName method)
     :static? (Modifier/isStatic (.getModifiers method))
     :varargs (.isVarArgs method)
     :params (mapv class-type-name (.getParameterTypes method))
     :return (class-type-name (.getReturnType method))}))

(defn- official-constructor [constructor]
  {:kind :constructor
   :name (.getName constructor)
   :static? false
   :varargs (.isVarArgs constructor)
   :params (mapv class-type-name (.getParameterTypes constructor))
   :return (.getName (.getDeclaringClass constructor))})

(defn- official-field [field]
  {:kind :field
   :name (.getName field)
   :static? (Modifier/isStatic (.getModifiers field))
   :params []
   :type (class-type-name (.getType field))})

(defn- jdk-api* [class-name]
  (when-let [class (official-class class-name)]
    (let [methods (concat (.getMethods class)
                          (when (.isInterface class) (.getMethods Object)))]
      {:name class-name
       :module (.getName (.getModule class))
       ;; only a subclass calls an abstract class's, so new has none to support
       :constructors (if (Modifier/isAbstract (.getModifiers class))
                       []
                       (deduplicate-members
                         (mapv official-constructor (.getConstructors class))))
       :fields (deduplicate-members (mapv official-field (.getFields class)))
       :methods (deduplicate-members
                  (into [] (keep official-method) methods))})))

(def jdk-api
  (memoize jdk-api*))

(def ^:private allowed-origins
  #{:registry :native :shared-default :inherited})

(def ^:private allowed-class-support #{:callable :type-only})
;; :unknown is an instance method the runtime inventory has no row for, on a class
;; whose dispatch it cannot list in full (:instance-dispatch :partial).
(def ^:private allowed-coverage-support #{:signature :arity :missing :unknown})
(def ^:private allowed-instance-dispatch #{:complete :partial})
(def ^:private allowed-reviews #{:reviewed :candidate :excluded :unreviewed})
(def ^:private allowed-precisions #{:signature :arity :mixed})

(defn- fail!
  ([message data] (throw (ex-info message data)))
  ([message class-name member-name data]
   (throw (ex-info message
                   (merge {:class class-name :name member-name} data)))))

(defn- non-empty-string? [value]
  (and (string? value) (not (str/blank? value))))

(defn- validate-jolt-metadata! [manifest final?]
  (let [{:keys [version revision jdk-baseline]} (:jolt manifest)]
    (when-not (non-empty-string? version)
      (fail! "Manifest requires a Jolt version" {:jolt (:jolt manifest)}))
    (when-not (and (string? revision) (re-matches #"[0-9a-fA-F]{40}" revision))
      (fail! "Manifest requires a full 40-hex Jolt revision" {:revision revision}))
    (when (and final? (not= 21 jdk-baseline))
      (fail! "Manifest requires JDK baseline 21" {:jdk-baseline jdk-baseline}))))

(defn- validate-unique! [rows key-fn data-fn message]
  (loop [rows rows seen #{}]
    (when-let [row (first rows)]
      (let [key (key-fn row)]
        (when (contains? seen key)
          (fail! message (data-fn row)))
        (recur (next rows) (conj seen key))))))

(defn- validate-arities! [class-name member-name member]
  (when-not (contains? allowed-precisions (:precision member))
    (fail! "Unknown member precision" class-name member-name
           {:precision (:precision member)}))
  (doseq [arity (:arities member)]
    (when-not (and (integer? arity) (not (neg? arity)))
      (fail! "Member arities must be non-negative integers"
             class-name member-name {:arity arity}))))

(defn- validate-optional-origin! [class-name member-name member]
  (when (and (contains? member :origin)
             (not (contains? allowed-origins (:origin member))))
    (fail! "Unknown member origin" class-name member-name
           {:origin (:origin member)})))

(defn- validate-runtime-class! [class]
  (let [class-name (:name class)]
    (when-not (contains? allowed-class-support (:support class))
      (fail! "Unknown class support" class-name class-name
             {:support (:support class)}))
    (when (and (contains? class :instance-dispatch)
               (not (contains? allowed-instance-dispatch (:instance-dispatch class))))
      (fail! "Unknown instance dispatch" class-name class-name
             {:instance-dispatch (:instance-dispatch class)}))
    (validate-unique! (:constructors class) (constantly :constructor)
                      (fn [_] {:class class-name :name class-name})
                      "Duplicate runtime constructor identity")
    (validate-unique! (filter #(= :constructor (:kind %)) (:extensions class))
                      (constantly :constructor)
                      (fn [_] {:class class-name :name class-name})
                      "Duplicate runtime constructor identity")
    (doseq [members [(:fields class) (filter #(= :field (:kind %)) (:extensions class))
                     (:methods class) (filter #(= :method (:kind %)) (:extensions class))]]
      (validate-unique! members (juxt :name :static?)
                        (fn [member]
                          {:class class-name :name (:name member)
                           :static? (:static? member)})
                        "Duplicate runtime class member identity"))
    (doseq [constructor (concat (:constructors class)
                                (filter #(= :constructor (:kind %))
                                        (:extensions class)))]
      (validate-optional-origin! class-name class-name constructor)
      (validate-arities! class-name class-name constructor))
    (doseq [field (concat (:fields class)
                          (filter #(= :field (:kind %)) (:extensions class)))]
      (validate-optional-origin! class-name (:name field) field))
    (doseq [method (concat (:methods class)
                           (filter #(= :method (:kind %)) (:extensions class)))]
      (let [method-name (:name method)]
        (when-not (non-empty-string? method-name)
          (fail! "Method name is required" class-name method-name {}))
        (when (str/includes? method-name "(")
          (fail! "Synthetic overload names are not public API"
                 class-name method-name {}))
        (when-not (contains? allowed-origins (:origin method))
          (fail! "Unknown method origin" class-name method-name
                 {:origin (:origin method)}))
        (validate-arities! class-name method-name method)))))

(defn- validate-namespace-vars! [namespaces]
  (doseq [namespace namespaces]
    (validate-unique! (:vars namespace) :name
                      (fn [var]
                        {:namespace (:name namespace) :var (:name var) :name (:name var)})
                      "Duplicate namespace var identity")))

(defn- validate-runtime-fragment! [fragment]
  (when-not (= 1 (:schema fragment))
    (fail! "Runtime fragment schema must be 1" {:schema (:schema fragment)}))
  (validate-jolt-metadata! fragment false)
  (when-not (non-empty-string? (:target fragment))
    (fail! "Runtime fragment requires a target" {:target (:target fragment)}))
  (validate-unique! (:classes fragment) :name
                    (fn [class] {:class (:name class) :name (:name class)})
                    "Duplicate class identity")
  (validate-unique! (:namespaces fragment) :name
                    #(select-keys % [:name])
                    "Duplicate namespace identity")
  (validate-namespace-vars! (:namespaces fragment))
  (doseq [class (:classes fragment)]
    (validate-runtime-class! class))
  fragment)

(defn- normalize-type [type-name]
  (if (and (string? type-name) (str/starts-with? type-name "["))
    (try
      (class-type-name
        (Class/forName type-name false (ClassLoader/getSystemClassLoader)))
      (catch Throwable _ type-name))
    type-name))

(defn- normalize-return [return-type]
  (if (nil? return-type) "void" (normalize-type return-type)))

(defn- exact-signature [class-name member signature]
  [(or (:name member) class-name) (boolean (:static? member))
   (mapv normalize-type (:params signature))
   (normalize-return (:return signature))])

(defn- official-signature [method]
  [(:name method) (:static? method) (:params method) (:return method)])

(defn- takes-rest-from? [member arity]
  (let [varargs-min (or (:varargs-min member)
                        (when (seq (:arities member)) (reduce min (:arities member))))]
    (and (:varargs member) (some? varargs-min) (>= arity varargs-min))))

(defn- names-arity? [member arity]
  (boolean (some #(= arity %) (:arities member))))

(defn- arity-supported? [member arity]
  (boolean (or (names-arity? member arity) (takes-rest-from? member arity))))

;; A procedure that takes any number of arguments may refuse all but a few of them, so
;; its arity shows that OFFICIAL is implemented only where the JDK's member has an
;; overload that takes any number too.
(defn- arity-proves? [member official official-members]
  (let [arity (count (:params official))]
    (or (names-arity? member arity)
        (and (takes-rest-from? member arity)
             (some #(and (:varargs %)
                         (= (:name official) (:name %))
                         (= (:static? official) (:static? %)))
                   official-members)))))

(defn- matching-runtime-members [official members]
  (filter #(and (= (:name official) (:name %))
                (= (:static? official) (:static? %)))
          members))

(defn- unique-official-signature? [official official-members]
  (= 1 (count (filter #(and (= (:name official) (:name %))
                            (= (:static? official) (:static? %))
                            (= (count (:params official)) (count (:params %))))
                      official-members))))

(defn- conservative-signature-evidence? [official runtime-members]
  (boolean
    (some (fn [member]
            (some (fn [signature]
                    (and (or (= :arity (:support signature))
                             (nil? (:return signature)))
                         (= (mapv normalize-type (:params signature))
                            (:params official))
                         (or (nil? (:return signature))
                             (= (normalize-return (:return signature))
                                (:return official)))))
                  (:signatures member)))
          runtime-members)))

(defn- callable-support [official official-members runtime-members exact-signatures]
  (let [callable? (some #(arity-supported? % (count (:params official)))
                        runtime-members)]
    (cond
      (contains? exact-signatures (official-signature official)) :signature
      (not callable?) :missing
      (conservative-signature-evidence? official runtime-members) :arity
      (and (unique-official-signature? official official-members)
           (some #(arity-proves? % official official-members) runtime-members)) :signature
      :else :arity)))

(defn- method-support [official official-methods class exact-signatures]
  (let [support (callable-support official official-methods
                                  (matching-runtime-members official (:methods class))
                                  exact-signatures)]
    (if (and (= :missing support)
             (not (:static? official))
             (= :partial (:instance-dispatch class)))
      :unknown
      support)))

(defn- constructor-support [official official-constructors runtime-constructors
                            exact-signatures]
  (callable-support official official-constructors runtime-constructors
                    exact-signatures))

(defn- field-support [official runtime-fields]
  (if (seq (matching-runtime-members official runtime-fields))
    :signature
    :missing))

(defn- coverage-row [class-name official support policy]
  (let [entry (get policy [class-name (:kind official) (:name official)
                           (:params official)])
        review (if (and (= :candidate (:review entry))
                        (= :signature support))
                 :reviewed
                 (or (:review entry) :unreviewed))]
    (-> (dissoc official :varargs)
        (assoc :class class-name :support support)
        (merge (select-keys entry [:reason :evidence]))
        (assoc :review review))))

(defn- validate-exact-signatures! [class-name members official-members]
  (let [official-signatures (into #{} (map official-signature) official-members)
        official-params (into #{}
                              (map (fn [member]
                                     [(:name member) (:static? member) (:params member)]))
                              official-members)]
    (doseq [member members
            signature (:signatures member)
            :let [member-name (or (:name member) class-name)
                  params [member-name (boolean (:static? member))
                          (mapv normalize-type (:params signature))]
                  exact (exact-signature class-name member signature)]]
      (when-not (contains? official-params params)
        (fail! "Exact signature is absent from JDK 21"
               class-name member-name {:signature signature}))
      (when (and (some? (:return signature))
                 (not (contains? official-signatures exact)))
        (fail! "Exact signature is absent from JDK 21"
               class-name member-name {:signature signature})))))

(defn- complete-exact-signatures [class-name members]
  (into #{}
        (keep (fn [[member signature]]
                (when (and (= :signature (:support signature))
                           (some? (:return signature)))
                  (exact-signature class-name member signature))))
        (for [member members
              signature (:signatures member)]
          [member signature])))

(defn- method-extension [official-methods method]
  (let [official-arities (into #{}
                               (comp (filter #(and (= (:name method) (:name %))
                                                   (= (:static? method) (:static? %))))
                                     (map #(count (:params %))))
                               official-methods)
        extra-arities (into [] (remove official-arities) (:arities method))]
    (when (or (empty? official-arities) (seq extra-arities))
      (assoc method :kind :method :arities (vec (sort extra-arities))))))

(defn- field-extension [official-fields field]
  (when-not (seq (matching-runtime-members field official-fields))
    (assoc field :kind :field)))

(defn- constructor-extension [official-constructors constructor]
  (let [official-arities (into #{} (map #(count (:params %))) official-constructors)
        extra-arities (into [] (remove official-arities) (:arities constructor))]
    (when (seq extra-arities)
      (assoc constructor :kind :constructor :arities (vec (sort extra-arities))))))

(defn- sort-signatures [signatures]
  (vec (sort-by (juxt :params :return :declaring-class :support
                      (comp pr-str :targets))
                signatures)))

(defn- canonical-class [class]
  (-> class
      (update :constructors
              #(mapv (fn [constructor]
                       (-> constructor
                           (update :arities (comp vec sort distinct))
                           (update :signatures sort-signatures)))
                     %))
      (update :fields #(vec (sort-by (juxt :name :static?) %)))
      (update :methods
              #(mapv (fn [method]
                       (-> method
                           (update :arities (comp vec sort distinct))
                           (update :signatures sort-signatures)))
                     (sort-by (juxt :name :static?) %)))))

(defn- official-signature-evidence [class-name official]
  {:declaring-class class-name
   :params (:params official)
   :return (:return official)
   :support :signature})

(defn- evidence-precision [member]
  (let [arities (:arities member)
        exact-arities (into #{}
                            (comp (filter #(and (= :signature (:support %))
                                                (some? (:return %))))
                                  (map #(count (:params %))))
                            (:signatures member))]
    (cond
      (empty? exact-arities) :arity
      (every? exact-arities arities) :signature
      :else :mixed)))

(defn- attach-signature-evidence [member evidence]
  (if (empty? evidence)
    member
    (let [member (update member :signatures
                         #(sort-signatures (vec (distinct (concat % evidence)))))]
      (assoc member :precision (evidence-precision member)))))

(defn- enrich-class [class policy]
  (when-let [official (jdk-api (:name class))]
    (let [class (canonical-class class)
          class-name (:name class)
          methods (:methods class)
          constructors (:constructors class)
          fields (:fields class)
          _ (validate-exact-signatures! class-name methods (:methods official))
          _ (validate-exact-signatures! class-name constructors
                                        (:constructors official))
          exact-signatures (complete-exact-signatures class-name methods)
          constructor-exact-signatures (complete-exact-signatures
                                         class-name constructors)
          method-supports (mapv #(method-support % (:methods official)
                                                 class exact-signatures)
                                (:methods official))
          constructor-supports (mapv #(constructor-support % (:constructors official)
                                                           constructors
                                                           constructor-exact-signatures)
                                     (:constructors official))
          promoted-methods (group-by (juxt :name :static?)
                                     (for [[official-method support]
                                           (map vector (:methods official) method-supports)
                                           :when (and (= :signature support)
                                                      (not (contains? exact-signatures
                                                                      (official-signature official-method))))]
                                       official-method))
          promoted-constructors (vec
                                  (for [[official-constructor support]
                                        (map vector (:constructors official) constructor-supports)
                                        :when (and (= :signature support)
                                                   (not (contains? constructor-exact-signatures
                                                                   (official-signature official-constructor))))]
                                    (official-signature-evidence class-name official-constructor)))
          methods (mapv (fn [method]
                          (attach-signature-evidence
                            method (map #(official-signature-evidence class-name %)
                                        (get promoted-methods [(:name method) (:static? method)]))))
                        methods)
          constructors (mapv #(attach-signature-evidence % promoted-constructors)
                             constructors)
          method-coverage (map #(coverage-row class-name %1 %2 policy)
                               (:methods official) method-supports)
          constructor-coverage (map #(coverage-row class-name %1 %2 policy)
                                    (:constructors official) constructor-supports)
          field-coverage (map #(coverage-row class-name %
                                              (field-support % fields)
                                              policy)
                              (:fields official))
          extensions (concat (keep #(method-extension (:methods official) %) methods)
                             (keep #(field-extension (:fields official) %) fields)
                             (keep #(constructor-extension (:constructors official) %)
                                   constructors))]
      {:class (assoc class
                     :methods methods
                     :constructors constructors
                     :module (:module official)
                     :extensions (vec (sort-by member-sort-key extensions)))
       :coverage (concat method-coverage constructor-coverage field-coverage)})))

(defn- canonical-namespace [namespace]
  (update namespace :vars #(vec (sort-by :name %))))

(defn- attach-target [target entry]
  (assoc entry :targets #{target}))

(defn- attach-call-target [target entry]
  (-> (attach-target target entry)
      (update :signatures #(mapv (partial attach-target target) %))))

(defn- canonical-target-fragment [fragment]
  (let [target (:target fragment)]
    (-> fragment
        (dissoc :target)
        (update :namespaces
                (fn [namespaces]
                  (mapv (fn [namespace]
                          (let [namespace (canonical-namespace namespace)]
                            (attach-target
                              target
                              (assoc namespace
                                     :vars (mapv #(attach-target target %)
                                                 (:vars namespace))))))
                        namespaces)))
        (update :classes
                (fn [classes]
                  (mapv (fn [class]
                          (let [class (canonical-class class)]
                            (attach-target
                              target
                              (assoc class
                                     :constructors (mapv #(attach-call-target target %)
                                                         (:constructors class))
                                     :fields (mapv #(attach-target target %)
                                                   (:fields class))
                                     :methods (mapv #(attach-call-target target %)
                                                    (:methods class))))))
                        classes))))))

(defn- entry-definition [entry]
  (walk/postwalk #(if (map? %) (dissoc % :targets) %) entry))

(defn- stable-base [group]
  (first (sort-by (comp pr-str entry-definition) group)))

(defn- merge-entries [entries identity-fn merge-definitions target-count]
  (mapv (fn [[_ group]]
          (let [providing-targets (into #{} (mapcat :targets) group)
                identical? (and (= target-count (count providing-targets))
                                (apply = (map entry-definition group)))]
            (assoc (merge-definitions group)
                   :targets (if identical? :all providing-targets))))
        (sort-by key (group-by identity-fn entries))))

(def ^:private origin-ranks
  {:shared-default 0 :native 1 :registry 2 :inherited 3})

(defn- merged-origin [members]
  (last (sort-by origin-ranks (keep :origin members))))

(defn- merge-signature-definitions [target-count group]
  (merge-entries (mapcat :signatures group)
                 (comp pr-str entry-definition)
                 (fn [rows] (stable-base rows))
                 target-count))

(defn- merge-call-definitions [target-count group]
  (let [arities (into #{} (mapcat :arities) group)
        signatures (merge-signature-definitions target-count group)
        exact-arities (into #{}
                            (comp (filter #(and (= :signature (:support %))
                                                (some? (:return %))))
                                  (map (comp count :params)))
                            signatures)
        precision-by-target (into (sorted-map)
                                  (for [member group
                                        target (:targets member)]
                                    [target (:precision member)]))
        precisions (set (vals precision-by-target))
        precision (cond
                    (empty? precisions) (if (empty? exact-arities) :arity :signature)
                    (= 1 (count precisions)) (first precisions)
                    :else :mixed)
        merged (assoc (stable-base group)
                      :arities (vec (sort arities))
                      :varargs (boolean (some :varargs group))
                      :precision precision
                      :precision-by-target precision-by-target
                      :signatures (sort-signatures (vec signatures)))
        varargs-mins (keep :varargs-min group)]
    (if (seq varargs-mins)
      (assoc merged :varargs-min (reduce min varargs-mins))
      merged)))

(defn- merge-method-definitions [target-count group]
  (assoc (merge-call-definitions target-count group) :origin (merged-origin group)))

(defn- merge-constructor-definitions [target-count group]
  (let [merged (dissoc (merge-call-definitions target-count group) :origin)]
    (if-let [origin (merged-origin group)]
      (assoc merged :origin origin)
      merged)))

(defn- merge-field-definitions [group]
  (let [merged (dissoc (stable-base group) :origin)]
    (if-let [origin (merged-origin group)]
      (assoc merged :origin origin)
      merged)))

(defn- merge-class-definitions [target-count group]
  (let [class-name (:name (first group))
        attributes (map #(dissoc % :support :constructors :fields :methods :targets)
                        group)]
    (when-not (apply = attributes)
      (fail! "Conflicting class metadata" class-name class-name
             {:targets (mapv :targets group)}))
    (assoc (stable-base group)
           :support (if (some #(= :callable (:support %)) group)
                      :callable
                      :type-only)
           :constructors (merge-entries (mapcat :constructors group)
                                        (constantly :constructor)
                                        (partial merge-constructor-definitions target-count)
                                        target-count)
           :fields (merge-entries (mapcat :fields group)
                                  (juxt :name :static?)
                                  merge-field-definitions target-count)
           :methods (merge-entries (mapcat :methods group)
                                   (juxt :name :static?)
                                   (partial merge-method-definitions target-count)
                                   target-count))))

(defn- merge-var-definitions [namespace-name group]
  (let [var-name (:name (first group))]
    (when-not (apply = (map entry-definition group))
      (throw (ex-info "Conflicting var metadata"
                      {:namespace namespace-name :var var-name :name var-name})))
    (stable-base group)))

(defn- merge-namespace-definitions [target-count group]
  (let [namespace-name (:name (first group))
        attributes (map #(dissoc % :vars :targets) group)]
    (when-not (apply = attributes)
      (throw (ex-info "Conflicting namespace metadata"
                      {:namespace namespace-name :name namespace-name})))
    (assoc (stable-base group)
           :vars (merge-entries (mapcat :vars group) :name
                                #(merge-var-definitions namespace-name %)
                                target-count))))

;; The default FileSystem and its paths are classes of the platform's own in the JDK,
;; and jolt names them as it does.
(defn- platform-class? [class-name]
  (str/starts-with? class-name "sun.nio.fs."))

(defn- listed-names [fragment]
  {:classes (into (sorted-set) (remove platform-class?) (map :name (:classes fragment)))
   :namespaces (into (sorted-set) (map :name) (:namespaces fragment))
   :vars (into (sorted-set)
               (for [namespace (:namespaces fragment), var (:vars namespace)]
                 (str (:name namespace) "/" (:name var))))})

(defn check-complete!
  "Refuse a runtime fragment that lists no classes, namespaces or vars, or lacks one
  that another target's has. Each is well formed, so the merge would take it and
  publish the target as missing what it lacks. A class that only some platforms have
  belongs in platform-class?."
  [fragments]
  (let [listed (map (juxt :target listed-names) fragments)]
    (doseq [kind [:classes :namespaces :vars]
            :let [everywhere (into (sorted-set) (mapcat #(get (second %) kind)) listed)]
            [target names] listed
            :let [here (get names kind)
                  missing (into [] (remove here) everywhere)]]
      (when (empty? here)
        (fail! (str "The runtime fragment lists no " (name kind)) {:target target}))
      (when (seq missing)
        (fail! (str "The runtime fragment lacks " (name kind) " other targets have: "
                    (str/join ", " (take 20 missing))
                    (when (< 20 (count missing)) (str " and " (- (count missing) 20) " more")))
               {:target target :missing missing})))))

(defn merge-runtime-fragments [fragments]
  (when-not (seq fragments)
    (fail! "At least one runtime fragment is required" {:fragment-count 0}))
  (let [fragments (mapv validate-runtime-fragment! fragments)
        targets (vec (sort (map :target fragments)))
        target-count (count targets)]
    (when-not (= target-count (count (distinct targets)))
      (fail! "Runtime fragment targets must be unique" {:targets targets}))
    (when-not (apply = (map #(dissoc (:jolt %) :build-id) fragments))
      (fail! "Runtime fragments have conflicting Jolt release metadata" {:targets targets}))
    (let [build-ids (into (sorted-map)
                          (map (fn [fragment]
                                 [(:target fragment) (get-in fragment [:jolt :build-id])]))
                          fragments)
          fragments (mapv canonical-target-fragment
                          (sort-by :target fragments))]
      {:schema 1
       :jolt (assoc (dissoc (:jolt (first fragments)) :build-id)
                    :build-ids build-ids)
       :targets targets
       :namespaces (merge-entries (mapcat :namespaces fragments) :name
                                  #(merge-namespace-definitions target-count %)
                                  target-count)
       :classes (merge-entries (mapcat :classes fragments) :name
                               #(merge-class-definitions target-count %)
                               target-count)})))

(declare validate-manifest!)

(defn- coverage-identity [row]
  [(:class row) (member-key row)])

(defn- combined-support [supports]
  (cond
    (every? #{:signature} supports) :signature
    (every? #{:missing} supports) :missing
    (some #{:missing} supports) :missing
    (some #{:unknown} supports) :unknown
    :else :arity))

(defn- combine-coverage-row [targets target-coverages official-row policy]
  (let [identity (coverage-identity official-row)
        support-by-target (into (sorted-map)
                                (map (fn [target]
                                       [target (or (:support (get-in target-coverages
                                                                     [target identity]))
                                                   :missing)]))
                                targets)
        support (combined-support (vals support-by-target))
        available (into #{}
                        (keep (fn [[target target-support]]
                                (when-not (#{:missing :unknown} target-support) target)))
                        support-by-target)
        official (select-keys official-row [:kind :name :static? :params :return :type])]
    (assoc (coverage-row (:class official-row) official support policy)
           :support-by-target support-by-target
           :targets (if (= (count targets) (count available)) :all available))))

(defn- merge-targeted-call [target-count collection-key target-classes base-member]
  (let [target-members (into (sorted-map)
                             (keep (fn [[target class]]
                                     (when-let [member (first (filter #(= (member-key base-member)
                                                                          (member-key %))
                                                                      (get class collection-key)))]
                                       [target member])))
                             target-classes)
        targeted-signatures (for [[target member] target-members
                                  signature (:signatures member)]
                              (attach-target target signature))
        signatures (merge-signature-definitions target-count
                                                [{:signatures targeted-signatures}])
        precision-by-target (into (sorted-map)
                                  (map (juxt key (comp :precision val)))
                                  target-members)
        precisions (set (vals precision-by-target))
        precision (if (= 1 (count precisions))
                    (first precisions)
                    (if (empty? precisions) (evidence-precision base-member) :mixed))]
    (assoc base-member
           :signatures (sort-signatures signatures)
           :precision precision
           :precision-by-target precision-by-target)))

(defn- merge-targeted-class [target-count target-classes base-class]
  (-> base-class
      (update :methods
              #(mapv (fn [method]
                       (merge-targeted-call target-count :methods target-classes method)) %))
      (update :constructors
              #(mapv (fn [constructor]
                       (merge-targeted-call target-count :constructors target-classes
                                            constructor)) %))))

(def ^:private divergence-source "test/conformance/known-divergences.edn")

(def ^:private divergence-catalog
  (delay
    (let [documented (:documented (edn/read-string (slurp divergence-source)))]
      {:mapping (edn/read-string (slurp (io/file "tools" "api-divergences.edn")))
       :entries (into {} (keep (fn [entry]
                                 (when-let [id (:id entry)]
                                   [id entry])))
                      documented)})))

(defn- divergence-metadata [revision id]
  (when-let [entry (get-in @divergence-catalog [:entries id])]
    (-> (select-keys entry [:id :category :behavior :jvm :jolt :note])
        (assoc :url (str "https://github.com/jolt-lang/jolt/blob/" revision
                         "/" divergence-source)))))

(defn- attach-divergences [revision class-name kind member]
  (let [ids (get-in @divergence-catalog [:mapping [class-name kind (:name member)]])
        divergences (into [] (keep #(divergence-metadata revision %))
                          (sort (if (sequential? ids) ids [ids])))]
    (if (seq divergences)
      (assoc member :divergences divergences)
      member)))

(defn- attach-class-divergences [revision class]
  (-> class
      (update :methods
              #(mapv (fn [method]
                       (attach-divergences revision (:name class) :method method)) %))))

(defn enrich-fragments [fragments policy]
  (let [fragment (merge-runtime-fragments fragments)
        targets (:targets fragment)
        target-count (count targets)
        enriched (into [] (keep #(enrich-class % policy)) (:classes fragment))
        target-enriched (into (sorted-map)
                              (for [fragment fragments
                                    :let [target (:target fragment)]]
                                [target
                                 (into {} (keep (fn [class]
                                                  (when-let [result (enrich-class class policy)]
                                                    [(:name class) result])))
                                       (:classes fragment))]))
        target-coverages (into {}
                               (map (fn [[target classes]]
                                      [target
                                       (into {}
                                             (for [[_ result] classes
                                                   row (:coverage result)]
                                               [(coverage-identity row) row]))]))
                               target-enriched)
        classes (mapv (fn [{:keys [class]}]
                        (let [target-classes (into (sorted-map)
                                                   (keep (fn [[target classes]]
                                                           (when-let [result (get classes (:name class))]
                                                             [target (:class result)])))
                                                   target-enriched)]
                          (merge-targeted-class target-count target-classes class)))
                      enriched)
        revision (get-in fragment [:jolt :revision])
        classes (mapv #(attach-class-divergences revision %) classes)
        coverage (for [row (mapcat :coverage enriched)
                       :let [combined (combine-coverage-row targets target-coverages row policy)]]
                   (attach-divergences revision (:class combined) (:kind combined) combined))
        manifest {:schema 1
                  :jolt (assoc (:jolt fragment) :jdk-baseline 21)
                  :namespaces (mapv canonical-namespace
                                    (sort-by :name (:namespaces fragment)))
                  :classes (vec (sort-by :name classes))
                  :coverage (vec (sort-by (juxt :class :kind :name :static? :params)
                                          coverage))
                  :targets targets}]
    (validate-manifest! manifest)))

(defn- reference-metadata
  "The metadata of each public var of a namespace this JVM's Clojure has, by name;
  nil for a namespace it has not."
  [namespace-name]
  (let [path (-> namespace-name (str/replace "-" "_") (str/replace "." "/"))]
    (when (some #(io/resource (str path %)) [".clj" ".cljc"])
      (require (symbol namespace-name))
      (into {} (map (fn [[var-name v]] [(name var-name) (meta v)]))
            (ns-publics (symbol namespace-name))))))

(defn reference-gaps
  "What Clojure documents of the manifest's vars and the manifest does not: one line
  for each :doc or :arglists that is missing."
  [manifest]
  (vec (for [namespace (:namespaces manifest)
             :let [reference (reference-metadata (:name namespace))]
             v (:vars namespace)
             k [:doc :arglists]
             :when (and (get-in reference [(:name v) k]) (not (get v k)))]
         (str (:name namespace) "/" (:name v) " has no " k))))

(defn check-documented!
  "Refuse a manifest with a var that Clojure documents and jolt does not. The docs of
  clojure.core are generated (tools/gen-core-docs.sh), and the generated file goes
  out of date when a var is added."
  [manifest]
  (when-let [gaps (seq (reference-gaps manifest))]
    (fail! (str "Clojure documents what jolt does not: " (str/join ", " gaps))
           {:gaps (vec gaps)})))

(defn undocumented-report [manifest]
  {:schema 1
   :vars (vec
           (sort-by (juxt :namespace :var)
                    (for [namespace (:namespaces manifest)
                          var (:vars namespace)
                          :when (nil? (:doc var))]
                      (cond-> {:namespace (:name namespace) :var (:name var)}
                        (:source var) (assoc :source (:source var))))))})

(defn validate-manifest! [manifest]
  (when-not (= 1 (:schema manifest))
    (fail! "Manifest schema must be 1" {:schema (:schema manifest)}))
  (validate-jolt-metadata! manifest true)
  (validate-unique! (:classes manifest) :name
                    (fn [class] {:class (:name class) :name (:name class)})
                    "Duplicate class identity")
  (validate-unique! (:namespaces manifest) :name
                    #(select-keys % [:name])
                    "Duplicate namespace identity")
  (validate-namespace-vars! (:namespaces manifest))
  (doseq [class (:classes manifest)]
    (when-not (non-empty-string? (:module class))
      (fail! "Official class requires a module" (:name class) (:name class) {}))
    (validate-runtime-class! class))
  (validate-unique! (:coverage manifest) (juxt :class member-key)
                    (fn [row] (select-keys row [:class :name :kind :params]))
                    "Duplicate official member identity")
  (doseq [row (:coverage manifest)]
    (when-not (contains? allowed-coverage-support (:support row))
      (fail! "Unknown coverage support" (:class row) (:name row)
             {:support (:support row)}))
    (when-not (contains? allowed-reviews (:review row))
      (fail! "Unknown coverage review" (:class row) (:name row)
             {:review (:review row)})))
  manifest)
