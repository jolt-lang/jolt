(ns api-manifest
  (:require [clojure.string :as str]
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
     :params (mapv class-type-name (.getParameterTypes method))
     :return (class-type-name (.getReturnType method))}))

(defn- official-constructor [constructor]
  {:kind :constructor
   :name (.getName constructor)
   :static? false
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
       :constructors (deduplicate-members
                       (mapv official-constructor (.getConstructors class)))
       :fields (deduplicate-members (mapv official-field (.getFields class)))
       :methods (deduplicate-members
                  (into [] (keep official-method) methods))})))

(def jdk-api
  (memoize jdk-api*))

(def ^:private allowed-origins
  #{:registry :native :shared-default :inherited})

(def ^:private allowed-class-support #{:callable :type-only})
(def ^:private allowed-coverage-support #{:signature :arity :missing})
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
    (when-not (non-empty-string? revision)
      (fail! "Manifest requires a Jolt revision" {:jolt (:jolt manifest)}))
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

(defn- arity-supported? [member arity]
  (let [arities (:arities member)]
    (boolean
      (or (some #(= arity %) arities)
          (and (:varargs member) (seq arities)
               (>= arity (reduce min arities)))))))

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
      (unique-official-signature? official official-members) :signature
      :else :arity)))

(defn- method-support [official official-methods runtime-methods exact-signatures]
  (callable-support official official-methods
                    (matching-runtime-members official runtime-methods)
                    exact-signatures))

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
    (-> (assoc official :class class-name :support support)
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
  (vec (sort-by (juxt :params :return :declaring-class) signatures)))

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
          method-coverage (map #(coverage-row class-name %
                                               (method-support
                                                 % (:methods official)
                                                 methods exact-signatures)
                                               policy)
                               (:methods official))
          constructor-coverage (map #(coverage-row class-name %
                                                    (constructor-support
                                                      % (:constructors official)
                                                      constructors
                                                      constructor-exact-signatures)
                                                    policy)
                                    (:constructors official))
          field-coverage (map #(coverage-row class-name %
                                              (field-support % fields)
                                              policy)
                              (:fields official))
          extensions (concat (keep #(method-extension (:methods official) %) methods)
                             (keep #(field-extension (:fields official) %) fields)
                             (keep #(constructor-extension (:constructors official) %)
                                   constructors))]
      {:class (assoc class
                     :module (:module official)
                     :extensions (vec (sort-by member-sort-key extensions)))
       :coverage (concat method-coverage constructor-coverage field-coverage)})))

(defn- canonical-namespace [namespace]
  (update namespace :vars #(vec (sort-by :name %))))

(defn- attach-target [target entry]
  (assoc entry :targets #{target}))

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
                                     :constructors (mapv #(attach-target target %)
                                                         (:constructors class))
                                     :fields (mapv #(attach-target target %)
                                                   (:fields class))
                                     :methods (mapv #(attach-target target %)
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

(defn- merge-call-definitions [group]
  (let [arities (into #{} (mapcat :arities) group)
        signatures (into #{} (mapcat :signatures) group)
        exact-arities (into #{}
                            (comp (filter #(= :signature (:support %)))
                                  (map (comp count :params)))
                            signatures)
        precision (cond
                    (empty? exact-arities) :arity
                    (every? exact-arities arities) :signature
                    :else :mixed)]
    (assoc (stable-base group)
           :arities (vec (sort arities))
           :varargs (boolean (some :varargs group))
           :precision precision
           :signatures (sort-signatures (vec signatures)))))

(defn- merge-method-definitions [group]
  (assoc (merge-call-definitions group) :origin (merged-origin group)))

(defn- merge-constructor-definitions [group]
  (let [merged (dissoc (merge-call-definitions group) :origin)]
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
                                        merge-constructor-definitions target-count)
           :fields (merge-entries (mapcat :fields group)
                                  (juxt :name :static?)
                                  merge-field-definitions target-count)
           :methods (merge-entries (mapcat :methods group)
                                   (juxt :name :static?)
                                   merge-method-definitions target-count))))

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

(defn merge-runtime-fragments [fragments]
  (when-not (seq fragments)
    (fail! "At least one runtime fragment is required" {:fragment-count 0}))
  (let [fragments (mapv validate-runtime-fragment! fragments)
        targets (vec (sort (map :target fragments)))
        target-count (count targets)]
    (when-not (= target-count (count (distinct targets)))
      (fail! "Runtime fragment targets must be unique" {:targets targets}))
    (when-not (apply = (map :jolt fragments))
      (fail! "Runtime fragments have conflicting Jolt metadata" {:targets targets}))
    (let [fragments (mapv canonical-target-fragment
                          (sort-by :target fragments))]
      {:schema 1
       :jolt (:jolt (first fragments))
       :targets targets
       :namespaces (merge-entries (mapcat :namespaces fragments) :name
                                  #(merge-namespace-definitions target-count %)
                                  target-count)
       :classes (merge-entries (mapcat :classes fragments) :name
                               #(merge-class-definitions target-count %)
                               target-count)})))

(declare validate-manifest!)

(defn enrich-fragments [fragments policy]
  (let [fragment (merge-runtime-fragments fragments)
        enriched (into [] (keep #(enrich-class % policy)) (:classes fragment))
        manifest {:schema 1
                  :jolt (assoc (:jolt fragment) :jdk-baseline 21)
                  :namespaces (mapv canonical-namespace
                                    (sort-by :name (:namespaces fragment)))
                  :classes (mapv :class (sort-by (comp :name :class) enriched))
                  :coverage (vec (sort-by (juxt :class :kind :name :static? :params)
                                          (mapcat :coverage enriched)))
                  :targets (:targets fragment)}]
    (validate-manifest! manifest)))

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
