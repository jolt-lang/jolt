(ns api-manifest-test
  (:require [api-manifest :as api]
            [clojure.test :refer [deftest is run-tests testing]]))

(defn runtime-method
  ([method-name arities]
   (runtime-method method-name false arities []))
  ([method-name static? arities signatures]
   {:name method-name
    :static? static?
    :arities arities
    :varargs false
    :precision (if (seq signatures) :signature :arity)
    :signatures signatures
    :origin :registry
    :targets :all}))

(defn runtime-class [class-name methods]
  {:name class-name
   :package (subs class-name 0 (.lastIndexOf class-name "."))
   :kind :class
   :support :callable
   :supers []
   :constructors []
   :fields []
   :methods methods})

(defn runtime-constructor
  ([arities] (runtime-constructor arities []))
  ([arities signatures]
   {:arities arities
    :varargs false
    :precision (if (seq signatures) :signature :arity)
    :signatures signatures
    :targets :all}))

(defn fragment [classes]
  {:schema 1
   :target "test"
   :jolt {:build-id "test-build"
          :version "v0.0.0"
          :revision "0123456789abcdef"}
   :namespaces []
   :classes classes})

(defn target-fragment [target classes namespaces]
  (assoc (fragment classes) :target target :namespaces namespaces))

(defn merged [fragments]
  (if-let [merge-fn (resolve 'api-manifest/merge-runtime-fragments)]
    (merge-fn fragments)
    (api/enrich-fragments fragments {})))

(defn class-in [manifest class-name]
  (first (filter #(= class-name (:name %)) (:classes manifest))))

(defn method-in [class method-name]
  (first (filter #(= method-name (:name %)) (:methods class))))

(defn available-on? [entry target]
  (or (= :all (:targets entry)) (contains? (:targets entry) target)))

(defn enriched [classes]
  (api/enrich-fragments [(fragment classes)] {}))

(defn coverage-row [manifest class-name method-name params]
  (first (filter #(and (= class-name (:class %))
                       (= :method (:kind %))
                       (= method-name (:name %))
                       (= params (:params %)))
                 (:coverage manifest))))

(defn thrown-data [f]
  (try
    (f)
    nil
    (catch clojure.lang.ExceptionInfo e
      (ex-data e))))

(deftest jdk-api-uses-public-exported-jdk-21-classes
  (let [string-api (api/jdk-api "java.lang.String")
        char-at (first (filter #(= "charAt" (:name %)) (:methods string-api)))
        join (first (filter #(and (= "join" (:name %))
                                  (= 2 (count (:params %))))
                            (:methods string-api)))]
    (is (= "java.base" (:module string-api)))
    (is (= ["int"] (:params char-at)))
    (is (= "char" (:return char-at)))
    (is (= ["java.lang.CharSequence" "java.lang.CharSequence[]"]
           (:params join)))
    (is (nil? (api/jdk-api "java.lang.AbstractStringBuilder")))
    (is (nil? (api/jdk-api "javax.swing.JButton")))))

(deftest dynamic-arity-supports-each-overload-independently
  (let [manifest (enriched [(runtime-class "java.util.ArrayList"
                                           [(runtime-method "remove" [1])])])]
    (is (= :arity (:support (coverage-row manifest "java.util.ArrayList"
                                          "remove" ["int"]))))
    (is (= :arity (:support (coverage-row manifest "java.util.ArrayList"
                                          "remove" ["java.lang.Object"]))))))

(deftest exact-signature-promotes-only-its-own-overload
  (let [signature {:declaring-class "java.util.ArrayList"
                   :params ["int"]
                   :return "java.lang.Object"}
        manifest (enriched [(runtime-class "java.util.ArrayList"
                                           [(runtime-method "remove" false [1]
                                                            [signature])])])]
    (is (= :signature (:support (coverage-row manifest "java.util.ArrayList"
                                              "remove" ["int"]))))
    (is (= :arity (:support (coverage-row manifest "java.util.ArrayList"
                                          "remove" ["java.lang.Object"]))))))

(deftest constructor-signatures-join-independently
  (let [signature {:declaring-class "java.util.ArrayList"
                   :params ["int"]
                   :return "java.util.ArrayList"}
        constructor (assoc (runtime-constructor [1] [signature]) :precision :mixed)
        class (assoc (runtime-class "java.util.ArrayList" [])
                     :constructors [constructor])
        manifest (enriched [class])
        rows (filter #(and (= "java.util.ArrayList" (:class %))
                           (= :constructor (:kind %)))
                     (:coverage manifest))]
    (is (= :signature (:support (first (filter #(= ["int"] (:params %)) rows)))))
    (is (= :arity (:support (first (filter #(= ["java.util.Collection"]
                                                 (:params %))
                                           rows)))))
    (is (= :missing (:support (first (filter #(= [] (:params %)) rows)))))))

(deftest invalid-constructor-signatures-are-rejected
  (let [signature {:declaring-class "java.util.ArrayList"
                   :params ["not.a.RealType"]
                   :return "java.util.ArrayList"}
        class (assoc (runtime-class "java.util.ArrayList" [])
                     :constructors [(runtime-constructor [1] [signature])])]
    (is (= {:class "java.util.ArrayList" :name "java.util.ArrayList"}
           (select-keys (thrown-data #(enriched [class])) [:class :name])))))

(deftest hash-map-remove-joins-both-official-signatures
  (let [signature {:declaring-class "java.util.HashMap"
                   :params ["java.lang.Object" "java.lang.Object"]
                   :return "boolean"}
        method (assoc (runtime-method "remove" false [1 2] [signature])
                      :precision :mixed)
        manifest (enriched [(runtime-class "java.util.HashMap" [method])])
        rows (filter #(and (= "java.util.HashMap" (:class %))
                           (= "remove" (:name %)))
                     (:coverage manifest))]
    (is (= 2 (count rows)))
    (is (= :arity (:support (coverage-row manifest "java.util.HashMap"
                                          "remove" ["java.lang.Object"]))))
    (is (= :signature (:support (coverage-row manifest "java.util.HashMap"
                                              "remove" ["java.lang.Object"
                                                        "java.lang.Object"]))))))

(deftest native-string-methods-match-official-jdk-methods
  (let [method (assoc (runtime-method "charAt" [1]) :origin :native)
        manifest (enriched [(runtime-class "java.lang.String" [method])])]
    (is (= :arity (:support (coverage-row manifest "java.lang.String"
                                          "charAt" ["int"]))))))

(deftest interfaces-include-inherited-object-signatures
  (let [signature {:declaring-class "java.lang.Object"
                   :params []
                   :return "java.lang.String"}
        method (runtime-method "toString" false [0] [signature])
        class (assoc (runtime-class "java.lang.ProcessHandle" [method])
                     :kind :interface)
        manifest (enriched [class])]
    (is (= :signature (:support (coverage-row manifest "java.lang.ProcessHandle"
                                              "toString" []))))))

(deftest incomplete-return-metadata-remains-arity-support
  (let [signature {:declaring-class "java.lang.String"
                   :params ["java.lang.String"]
                   :return nil}
        manifest (enriched [(runtime-class "java.lang.String"
                                           [(runtime-method "compareTo" false [1]
                                                            [signature])])])]
    (is (= :arity (:support (coverage-row manifest "java.lang.String"
                                          "compareTo" ["java.lang.String"]))))))

(deftest extensions-stay-separate-from-official-coverage
  (let [manifest (enriched [(runtime-class "java.lang.String"
                                           [(runtime-method "joltOnly" [0])])])]
    (is (= ["joltOnly"]
           (mapv :name (get-in manifest [:classes 0 :extensions]))))
    (is (nil? (coverage-row manifest "java.lang.String" "joltOnly" [])))))

(deftest non-jdk-runtime-classes-are-excluded
  (let [manifest (enriched [(runtime-class "clojure.core.ArrayChunk" [])
                            (runtime-class "java.lang.AbstractStringBuilder" [])
                            (runtime-class "java.lang.String" [])])]
    (is (= ["java.lang.String"] (mapv :name (:classes manifest))))))

(deftest invalid-runtime-identities-are-rejected
  (testing "duplicate classes"
    (let [class (runtime-class "java.lang.String" [])]
      (is (= {:class "java.lang.String" :name "java.lang.String"}
             (select-keys (thrown-data #(enriched [class class]))
                          [:class :name])))))
  (testing "negative arities"
    (is (= {:class "java.lang.String" :name "charAt"}
           (select-keys (thrown-data
                          #(enriched [(runtime-class "java.lang.String"
                                                     [(runtime-method "charAt" [-1])])]))
                        [:class :name]))))
  (testing "unknown origins"
    (let [method (assoc (runtime-method "charAt" [1]) :origin :mystery)]
      (is (= {:class "java.lang.String" :name "charAt"}
             (select-keys (thrown-data
                            #(enriched [(runtime-class "java.lang.String" [method])]))
                          [:class :name])))))
  (testing "synthetic overload names"
    (is (= {:class "java.lang.Math" :name "abs(int)"}
           (select-keys (thrown-data
                          #(enriched [(runtime-class "java.lang.Math"
                                                     [(runtime-method "abs(int)" true [1] [])])]))
                        [:class :name]))))
  (testing "exact signatures absent from JDK 21"
    (let [signature {:declaring-class "java.lang.String"
                     :params ["not.a.RealType"]
                     :return "char"}]
      (is (= {:class "java.lang.String" :name "charAt"}
             (select-keys (thrown-data
                            #(enriched [(runtime-class "java.lang.String"
                                                       [(runtime-method "charAt" false [1]
                                                                        [signature])])]))
                          [:class :name]))))))

(deftest constructor-and-field-origins-are-validated
  (testing "constructor origin"
    (let [constructor (assoc (runtime-constructor [0]) :origin :mystery)
          class (assoc (runtime-class "java.util.ArrayList" [])
                       :constructors [constructor])]
      (is (= {:class "java.util.ArrayList" :name "java.util.ArrayList"}
             (select-keys (thrown-data #(enriched [class])) [:class :name])))))
  (testing "field origin"
    (let [field {:name "CASE_INSENSITIVE_ORDER"
                 :static? true
                 :origin :mystery
                 :targets :all}
          class (assoc (runtime-class "java.lang.String" []) :fields [field])]
      (is (= {:class "java.lang.String" :name "CASE_INSENSITIVE_ORDER"}
             (select-keys (thrown-data #(enriched [class])) [:class :name]))))))

(deftest final-schema-validation
  (let [manifest (enriched [(runtime-class "java.lang.String"
                                           [(runtime-method "charAt" [1])])])]
    (is (= manifest (api/validate-manifest! manifest)))
    (is (= ["test"] (:targets manifest)))
    (is (= 21 (get-in manifest [:jolt :jdk-baseline])))
    (is (= "java.base" (get-in manifest [:classes 0 :module])))
    (testing "required metadata"
      (is (some? (thrown-data #(api/validate-manifest! (assoc manifest :schema 2)))))
      (is (some? (thrown-data #(api/validate-manifest!
                                 (assoc-in manifest [:jolt :version] "")))))
      (is (some? (thrown-data #(api/validate-manifest!
                                 (assoc-in manifest [:jolt :revision] nil)))))
      (is (some? (thrown-data #(api/validate-manifest!
                                 (assoc-in manifest [:jolt :jdk-baseline] 17))))))
    (testing "unique namespace identities"
      (let [duplicate (assoc manifest :namespaces [{:name "example.core" :vars []}
                                                   {:name "example.core" :vars []}])]
        (is (some? (thrown-data #(api/validate-manifest! duplicate))))))
    (testing "unique official member identities"
      (let [duplicate (update manifest :coverage conj (first (:coverage manifest)))]
        (is (some? (thrown-data #(api/validate-manifest! duplicate))))))
    (testing "allowed support and review values"
      (is (some? (thrown-data
                   #(api/validate-manifest!
                      (assoc-in manifest [:coverage 0 :support] :unknown)))))
      (is (some? (thrown-data
                   #(api/validate-manifest!
                      (assoc-in manifest [:coverage 0 :review] :unknown))))))))

(deftest extension-validation-uses-the-same-member-rules
  (let [manifest (enriched [(runtime-class "java.lang.String"
                                           [(runtime-method "joltOnly" [0])])])]
    (is (= {:class "java.lang.String" :name "joltOnly(int)"}
           (select-keys
             (thrown-data
               #(api/validate-manifest!
                  (assoc-in manifest [:classes 0 :extensions 0 :name]
                            "joltOnly(int)")))
             [:class :name])))
    (is (some? (thrown-data
                 #(api/validate-manifest!
                    (assoc-in manifest [:classes 0 :extensions 0 :arities]
                              [-1])))))))

(deftest merge-tracks-shared-and-platform-only-availability
  (let [namespace {:name "example.core"
                   :vars [{:name "join" :doc "Join values" :arglists '([coll])}]}
        shared (runtime-method "charAt" [1])
        linux-only (runtime-method "joltOnly" [0])
        linux (target-fragment "x86_64-linux"
                               [(runtime-class "java.lang.String" [shared linux-only])]
                               [namespace])
        mac (target-fragment "aarch64-macos"
                             [(runtime-class "java.lang.String" [shared])]
                             [namespace])
        windows (target-fragment "x86_64-windows"
                                 [(runtime-class "java.lang.String" [shared])]
                                 [namespace])
        merge-result (merged [linux mac windows])
        string-class (class-in merge-result "java.lang.String")
        manifest (api/enrich-fragments [linux mac windows] {})]
    (is (= ["aarch64-macos" "x86_64-linux" "x86_64-windows"]
           (:targets merge-result) (:targets manifest)))
    (is (= :all (:targets (method-in string-class "charAt"))))
    (is (= #{"x86_64-linux"} (:targets (method-in string-class "joltOnly"))))
    (is (not (available-on? (method-in string-class "joltOnly") "aarch64-macos")))
    (is (= :all (get-in merge-result [:namespaces 0 :targets])))
    (is (= :all (get-in merge-result [:namespaces 0 :vars 0 :targets])))))

(deftest merge-unions-arities-and-exact-rows-deterministically
  (let [one {:declaring-class "java.util.HashMap"
             :params ["java.lang.Object"]
             :return "java.lang.Object"}
        two {:declaring-class "java.util.HashMap"
             :params ["java.lang.Object" "java.lang.Object"]
             :return "boolean"}
        linux (target-fragment "x86_64-linux"
                               [(runtime-class "java.util.HashMap"
                                               [(runtime-method "remove" false [1] [one])])]
                               [])
        mac (target-fragment "aarch64-macos"
                             [(runtime-class "java.util.HashMap"
                                             [(runtime-method "remove" false [2] [two])])]
                             [])
        windows (target-fragment "x86_64-windows"
                                 [(runtime-class "java.util.HashMap"
                                                 [(runtime-method "remove" [1 2])])]
                                 [])
        fragments [linux mac windows]
        merge-result (merged fragments)
        method (method-in (class-in merge-result "java.util.HashMap") "remove")]
    (is (= [1 2] (:arities method)))
    (is (= #{one two} (set (:signatures method))))
    (is (= :signature (:precision method)))
    (is (= #{"x86_64-linux" "aarch64-macos" "x86_64-windows"}
           (:targets method)))
    (is (= merge-result (merged (reverse fragments))))
    (is (= (pr-str (api/enrich-fragments fragments {}))
           (pr-str (api/enrich-fragments (reverse fragments) {}))))))

(deftest merge-rejects-conflicting-var-metadata
  (let [var-with-doc (fn [doc] {:name "example.core"
                                :vars [{:name "join" :doc doc :arglists '([coll])}]})
        linux (target-fragment "x86_64-linux" [] [(var-with-doc "Linux doc")])
        mac (target-fragment "aarch64-macos" [] [(var-with-doc "macOS doc")])
        windows (target-fragment "x86_64-windows" [] [(var-with-doc "Linux doc")])]
    (is (= {:namespace "example.core" :var "join" :name "join"}
           (select-keys (thrown-data #(merged [linux mac windows]))
                        [:namespace :var :name])))))

(deftest enrichment-is-deterministic
  (let [classes [(runtime-class "java.util.HashMap"
                                [(runtime-method "remove" [1 2])])
                 (runtime-class "java.lang.String"
                                [(runtime-method "charAt" [1])])]]
    (is (= (enriched classes) (enriched classes)))))

(let [{:keys [fail error]} (run-tests 'api-manifest-test)]
  (when (pos? (+ fail error))
    (System/exit 1)))
