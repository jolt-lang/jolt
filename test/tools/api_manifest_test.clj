(ns api-manifest-test
  (:require [api-manifest :as api]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing]]
            [enrich-api-manifest :as enrich]))

(defn- call-precision [arities signatures]
  (let [exact-arities (into #{}
                            (comp (filter #(= :signature (:support %)))
                                  (map #(count (:params %))))
                            signatures)]
    (cond
      (empty? exact-arities) :arity
      (every? exact-arities arities) :signature
      :else :mixed)))

(defn- with-default-signature-evidence [signatures]
  (mapv #(merge {:support :signature} %) signatures))

(defn runtime-method
  ([method-name arities]
   (runtime-method method-name false arities []))
  ([method-name static? arities signatures]
   (let [signatures (with-default-signature-evidence signatures)]
     {:name method-name
      :static? static?
      :arities arities
      :varargs false
      :precision (call-precision arities signatures)
      :signatures signatures
      :origin :registry
      :targets :all})))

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
   (let [signatures (with-default-signature-evidence signatures)]
     {:arities arities
      :varargs false
      :precision (call-precision arities signatures)
      :signatures signatures
      :targets :all})))

(defn fragment [classes]
  {:schema 1
   :target "test"
   :jolt {:build-id "test-build"
          :version "v0.0.0"
          :revision "0123456789abcdef0123456789abcdef01234567"}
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

(defn enriched
  ([classes] (enriched classes {}))
  ([classes policy]
   (api/enrich-fragments [(fragment classes)] policy)))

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

(deftest unique-callable-method-promotes-to-exact-and-reviewed
  (let [manifest (enriched [(runtime-class "java.util.ArrayList"
                                           [(runtime-method "clone" [0])])]
                           {["java.util.ArrayList" :method "clone" []]
                            {:review :candidate}})
        row (coverage-row manifest "java.util.ArrayList" "clone" [])]
    (is (= :signature (:support row)))
    (is (= :reviewed (:review row)))
    (let [method (method-in (class-in manifest "java.util.ArrayList") "clone")]
      (is (= :signature (:precision method)))
      (is (= [{:declaring-class "java.util.ArrayList"
               :params []
               :return "java.lang.Object"
               :support :signature
               :targets :all}]
             (:signatures method))))))

(deftest same-arity-method-overloads-do-not-promote-from-callable-arity
  (let [policy {["java.util.ArrayList" :method "toArray"
                 ["java.util.function.IntFunction"]]
                {:review :candidate}}
        manifest (enriched [(runtime-class "java.util.ArrayList"
                                           [(runtime-method "toArray" [1])])]
                           policy)]
    (is (= {:support :arity :review :candidate}
           (select-keys (coverage-row manifest "java.util.ArrayList" "toArray"
                                      ["java.util.function.IntFunction"])
                        [:support :review])))
    (is (= :arity (:support (coverage-row manifest "java.util.ArrayList"
                                          "toArray" ["java.lang.Object[]"]))))))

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

(deftest unproven-overload-metadata-stays-arity-only-and-candidate
  (let [signature {:declaring-class "java.util.Collection"
                   :params ["java.util.function.IntFunction"]
                   :return "java.lang.Object[]"
                   :support :arity}
        policy {["java.util.ArrayList" :method "toArray"
                 ["java.util.function.IntFunction"]]
                {:review :candidate}}
        manifest (enriched [(runtime-class "java.util.ArrayList"
                                           [(runtime-method "toArray" false [0 1]
                                                            [signature])])]
                           policy)
        row (coverage-row manifest "java.util.ArrayList" "toArray"
                          ["java.util.function.IntFunction"])]
    (is (= :arity (:support row)))
    (is (= :candidate (:review row)))
    (is (= :mixed (:precision (method-in (class-in manifest "java.util.ArrayList")
                                         "toArray"))))
    (is (= [{:declaring-class "java.util.ArrayList"
             :params []
             :return "java.lang.Object[]"
             :support :signature
             :targets :all}
            (assoc signature :targets :all)]
           (:signatures (method-in (class-in manifest "java.util.ArrayList")
                                   "toArray"))))))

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

(deftest unique-constructor-promotes-but-same-arity-overloads-stay-conservative
  (let [class (assoc (runtime-class "java.util.ArrayList" [])
                     :constructors [(runtime-constructor [0 1])])
        manifest (enriched [class])
        rows (filter #(and (= "java.util.ArrayList" (:class %))
                           (= :constructor (:kind %)))
                     (:coverage manifest))]
    (is (= :signature (:support (first (filter #(= [] (:params %)) rows)))))
    (is (= :arity (:support (first (filter #(= ["int"] (:params %)) rows)))))
    (is (= :arity (:support (first (filter #(= ["java.util.Collection"]
                                                 (:params %))
                                           rows)))))
    (let [constructor (first (:constructors (class-in manifest "java.util.ArrayList")))]
      (is (= :mixed (:precision constructor)))
      (is (= [{:declaring-class "java.util.ArrayList"
               :params []
               :return "java.util.ArrayList"
               :support :signature
               :targets :all}]
             (:signatures constructor))))))

(deftest incomplete-constructor-return-metadata-remains-arity-support
  (let [signature {:declaring-class "java.util.ArrayList"
                   :params []
                   :return nil}
        class (assoc (runtime-class "java.util.ArrayList" [])
                     :constructors [(runtime-constructor [0] [signature])])
        manifest (enriched [class])
        rows (filter #(and (= "java.util.ArrayList" (:class %))
                           (= :constructor (:kind %)))
                     (:coverage manifest))]
    (is (= :arity (:support (first (filter #(= [] (:params %)) rows)))))))

(deftest unproven-constructor-metadata-remains-arity-only
  (let [signature {:declaring-class "java.util.ArrayList"
                   :params ["int"]
                   :return "java.util.ArrayList"
                   :support :arity}
        class (assoc (runtime-class "java.util.ArrayList" [])
                     :constructors [(runtime-constructor [1] [signature])])
        manifest (enriched [class])
        constructor (first (:constructors (class-in manifest "java.util.ArrayList")))
        rows (filter #(and (= "java.util.ArrayList" (:class %))
                           (= :constructor (:kind %)))
                     (:coverage manifest))]
    (is (= :arity (:precision constructor)))
    (is (= [(assoc signature :targets :all)] (:signatures constructor)))
    (is (= :arity (:support (first (filter #(= ["int"] (:params %)) rows)))))))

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
    (is (= :signature (:support (coverage-row manifest "java.util.HashMap"
                                              "remove" ["java.lang.Object"]))))
    (is (= :signature (:support (coverage-row manifest "java.util.HashMap"
                                              "remove" ["java.lang.Object"
                                                        "java.lang.Object"]))))))

(deftest native-string-methods-match-official-jdk-methods
  (let [method (assoc (runtime-method "charAt" [1]) :origin :native)
        manifest (enriched [(runtime-class "java.lang.String" [method])])]
    (is (= :signature (:support (coverage-row manifest "java.lang.String"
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

(deftest unlisted-methods-of-partial-dispatch-are-unknown
  (let [file (assoc (runtime-class "java.io.File" []) :instance-dispatch :partial)
        support (fn [manifest member params]
                  (:support (coverage-row manifest "java.io.File" member params)))
        manifest (enriched [file])]
    (is (= :unknown (support manifest "getName" [])))
    (is (= :missing (support manifest "listRoots" [])))
    (is (= :missing (support (enriched [(assoc file :instance-dispatch :complete)])
                             "getName" [])))
    (testing "a target that lacks the class outweighs one that cannot say"
      (let [both (api/enrich-fragments [(target-fragment "a" [file] [])
                                        (target-fragment "b" [file] [])] {})
            one (api/enrich-fragments [(target-fragment "a" [file] [])
                                       (target-fragment "b" [] [])] {})]
        (is (= :unknown (support both "getName" [])))
        (is (= #{} (:targets (coverage-row both "java.io.File" "getName" []))))
        (is (= :missing (support one "getName" [])))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown instance dispatch"
                          (enriched [(assoc file :instance-dispatch :some)])))))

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
      (doseq [revision [nil "unknown" "0123456789abcdef"
                        "0123456789abcdef0123456789abcdef0123456g"]]
        (is (= {:revision revision}
               (select-keys (thrown-data #(api/validate-manifest!
                                            (assoc-in manifest [:jolt :revision] revision)))
                            [:revision]))))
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
                      (assoc-in manifest [:coverage 0 :support] :mystery)))))
      (let [unknown (assoc-in manifest [:coverage 0 :support] :unknown)]
        (is (= unknown (api/validate-manifest! unknown))))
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
        common-class (runtime-class "java.lang.Object" [])
        linux (target-fragment "x86_64-linux"
                               [(runtime-class "java.lang.String" [shared linux-only])
                                (runtime-class "java.util.ArrayList" [])
                                common-class]
                               [namespace])
        mac (target-fragment "aarch64-macos"
                             [(runtime-class "java.lang.String" [shared]) common-class]
                             [namespace])
        windows (target-fragment "x86_64-windows"
                                 [(runtime-class "java.lang.String" [shared]) common-class]
                                 [namespace])
        merge-result (merged [linux mac windows])
        string-class (class-in merge-result "java.lang.String")
        linux-class (class-in merge-result "java.util.ArrayList")
        merged-common-class (class-in merge-result "java.lang.Object")
        manifest (api/enrich-fragments [linux mac windows] {})]
    (is (= ["aarch64-macos" "x86_64-linux" "x86_64-windows"]
           (:targets merge-result) (:targets manifest)))
    (is (= :all (:targets merged-common-class)))
    (is (= #{"aarch64-macos" "x86_64-linux" "x86_64-windows"}
           (:targets string-class)))
    (is (= #{"x86_64-linux"} (:targets linux-class)))
    (is (not (available-on? linux-class "aarch64-macos")))
    (is (= :all (:targets (method-in string-class "charAt"))))
    (is (= #{"x86_64-linux"} (:targets (method-in string-class "joltOnly"))))
    (is (not (available-on? (method-in string-class "joltOnly") "aarch64-macos")))
    (is (= :all (get-in merge-result [:namespaces 0 :targets])))
    (is (= :all (get-in merge-result [:namespaces 0 :vars 0 :targets])))))

(deftest merge-collapses-class-support-to-callable
  (let [class-with-support (fn [support]
                             (assoc (runtime-class "java.lang.String" []) :support support))
        linux (target-fragment "x86_64-linux" [(class-with-support :type-only)] [])
        mac (target-fragment "aarch64-macos" [(class-with-support :callable)] [])
        windows (target-fragment "x86_64-windows" [(class-with-support :type-only)] [])
        string-class (class-in (merged [linux mac windows]) "java.lang.String")]
    (is (= :callable (:support string-class)))))

(deftest merge-tracks-constructor-and-field-availability
  (let [shared-constructor (runtime-constructor [0])
        shared-field {:name "shared"
                      :static? true
                      :type "java.lang.String"
                      :origin :shared-default}
        linux-field {:name "linuxOnly"
                     :static? false
                     :type "java.lang.String"
                     :origin :registry}
        string-class (fn [fields]
                       (assoc (runtime-class "java.lang.String" [])
                              :constructors [shared-constructor]
                              :fields fields))
        linux (target-fragment "x86_64-linux"
                               [(string-class [shared-field linux-field])
                                (assoc (runtime-class "java.util.ArrayList" [])
                                       :constructors [(runtime-constructor [1])])]
                               [])
        mac (target-fragment "aarch64-macos"
                             [(string-class [shared-field])]
                             [])
        windows (target-fragment "x86_64-windows"
                                 [(string-class [shared-field])]
                                 [])
        merge-result (merged [linux mac windows])
        string-class (class-in merge-result "java.lang.String")
        linux-class (class-in merge-result "java.util.ArrayList")]
    (is (= :all (:targets (first (:constructors string-class)))))
    (is (= :all (:targets (first (filter #(= "shared" (:name %))
                                         (:fields string-class))))))
    (is (= #{"x86_64-linux"}
           (:targets (first (filter #(= "linuxOnly" (:name %))
                                    (:fields string-class))))))
    (is (= #{"x86_64-linux"}
           (:targets (first (:constructors linux-class)))))))

(deftest merge-unions-arities-and-exact-rows-deterministically
  (let [one {:declaring-class "java.util.HashMap"
             :params ["java.lang.Object"]
             :return "java.lang.Object"
             :support :signature}
        two {:declaring-class "java.util.HashMap"
             :params ["java.lang.Object" "java.lang.Object"]
             :return "boolean"
             :support :signature}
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
    (is (= [(assoc one :targets #{"x86_64-linux"})
            (assoc two :targets #{"aarch64-macos"})]
           (:signatures method)))
    (is (= :mixed (:precision method)))
    (is (= #{"x86_64-linux" "aarch64-macos" "x86_64-windows"}
           (:targets method)))
    (is (= merge-result (merged (reverse fragments))))
    (is (= (pr-str (api/enrich-fragments fragments {}))
           (pr-str (api/enrich-fragments (reverse fragments) {}))))))

(deftest merge-precision-uses-only-proven-signature-evidence
  (let [proven {:declaring-class "java.util.HashMap"
                :params ["java.lang.Object"]
                :return "java.lang.Object"
                :support :signature}
        unproven {:declaring-class "java.util.HashMap"
                  :params ["java.lang.Object" "java.lang.Object"]
                  :return "boolean"
                  :support :arity}
        linux (target-fragment "x86_64-linux"
                               [(runtime-class "java.util.HashMap"
                                               [(runtime-method "remove" false [1] [proven])])]
                               [])
        mac (target-fragment "aarch64-macos"
                             [(runtime-class "java.util.HashMap"
                                             [(runtime-method "remove" false [2] [unproven])])]
                             [])
        windows (target-fragment "x86_64-windows"
                                 [(runtime-class "java.util.HashMap"
                                                 [(runtime-method "remove" [1 2])])]
                                 [])
        fragments [linux mac windows]
        method (method-in (class-in (merged fragments) "java.util.HashMap") "remove")
        manifest (api/enrich-fragments fragments {})]
    (is (= :mixed (:precision method)))
    (is (= [(assoc proven :targets #{"x86_64-linux"})
            (assoc unproven :targets #{"aarch64-macos"})]
           (:signatures method)))
    (is (= {:support :missing
            :support-by-target {"aarch64-macos" :missing
                                "x86_64-linux" :signature
                                "x86_64-windows" :signature}}
           (select-keys (coverage-row manifest "java.util.HashMap"
                                      "remove" ["java.lang.Object"])
                        [:support :support-by-target])))
    (is (= {:support :missing
            :support-by-target {"aarch64-macos" :arity
                                "x86_64-linux" :missing
                                "x86_64-windows" :signature}}
           (select-keys (coverage-row manifest "java.util.HashMap"
                                      "remove" ["java.lang.Object" "java.lang.Object"])
                        [:support :support-by-target])))))

(deftest multi-fragment-cli-emits-byte-identical-edn
  (let [parent (doto (io/file "target" "api-manifest-tests") .mkdirs)
        directory (.toFile (java.nio.file.Files/createTempDirectory
                             (.toPath parent) "merge-cli-"
                             (make-array java.nio.file.attribute.FileAttribute 0)))
        string-methods [(runtime-method "charAt" [1])
                        (runtime-method "compareTo" [1])]
        array-methods [(runtime-method "clone" [0])
                       (runtime-method "remove" [1])]
        string-class (fn [methods] (runtime-class "java.lang.String" methods))
        array-class (fn [methods] (runtime-class "java.util.ArrayList" methods))
        alpha-vars [{:name "zeta" :doc "Zeta" :arglists '([x])}
                    {:name "alpha" :doc "Alpha" :arglists '([x])}]
        zeta-vars [{:name "join" :doc "Join" :arglists '([coll])}
                   {:name "apply" :doc "Apply" :arglists '([f coll])}]
        alpha (fn [vars] {:name "alpha.core" :vars vars})
        zeta (fn [vars] {:name "zeta.core" :vars vars})
        fragments [(target-fragment "x86_64-linux"
                                    [(string-class string-methods)
                                     (array-class array-methods)]
                                    [(zeta zeta-vars) (alpha alpha-vars)])
                   (target-fragment "aarch64-macos"
                                    [(array-class (vec (reverse array-methods)))
                                     (string-class (vec (reverse string-methods)))]
                                    [(alpha (vec (reverse alpha-vars)))
                                     (zeta (vec (reverse zeta-vars)))])
                   (target-fragment "x86_64-windows"
                                    [(string-class (vec (reverse string-methods)))
                                     (array-class (vec (reverse array-methods)))]
                                    [(zeta zeta-vars) (alpha alpha-vars)])]
        fragment-files (mapv #(io/file directory (str (:target %) ".edn")) fragments)
        forward (io/file directory "forward.edn")
        reversed (io/file directory "reversed.edn")]
    (try
      (doseq [[file fragment] (map vector fragment-files fragments)]
        (spit file (str (pr-str fragment) "\n")))
      (apply enrich/-main (.getPath forward) (map #(.getPath %) fragment-files))
      (apply enrich/-main (.getPath reversed)
             (reverse (map #(.getPath %) fragment-files)))
      (let [output (edn/read-string (slurp forward))]
        (is (= (slurp forward) (slurp reversed)))
        (is (= ["aarch64-macos" "x86_64-linux" "x86_64-windows"]
               (:targets output)))
        (is (= ["java.lang.String" "java.util.ArrayList"]
               (mapv :name (:classes output))))
        (is (= ["alpha.core" "zeta.core"] (mapv :name (:namespaces output))))
        (is (= ["alpha" "zeta"]
               (mapv :name (get-in output [:namespaces 0 :vars]))))
        (is (= ["apply" "join"]
               (mapv :name (get-in output [:namespaces 1 :vars]))))
        (is (= ["charAt" "compareTo"]
               (mapv :name (:methods (class-in output "java.lang.String")))))
        (is (= ["clone" "remove"]
               (mapv :name (:methods (class-in output "java.util.ArrayList"))))))
      (finally
        (doseq [file (reverse (file-seq directory))]
          (.delete file))))))

(deftest merge-rejects-conflicting-var-metadata
  (testing "docstrings"
    (let [var-with-doc (fn [doc] {:name "example.core"
                                  :vars [{:name "join" :doc doc :arglists '([coll])}]})
          linux (target-fragment "x86_64-linux" [] [(var-with-doc "Linux doc")])
          mac (target-fragment "aarch64-macos" [] [(var-with-doc "macOS doc")])
          windows (target-fragment "x86_64-windows" [] [(var-with-doc "Linux doc")])]
      (is (= {:namespace "example.core" :var "join" :name "join"}
             (select-keys (thrown-data #(merged [linux mac windows]))
                          [:namespace :var :name])))))
  (testing "arglists"
    (let [var-with-arglists (fn [arglists] {:name "example.core"
                                            :vars [{:name "join" :doc "Join values"
                                                    :arglists arglists}]})
          linux (target-fragment "x86_64-linux" [] [(var-with-arglists '([coll]))])
          mac (target-fragment "aarch64-macos" [] [(var-with-arglists '([coll & more]))])
          windows (target-fragment "x86_64-windows" [] [(var-with-arglists '([coll]))])]
      (is (= {:namespace "example.core" :var "join" :name "join"}
             (select-keys (thrown-data #(merged [linux mac windows]))
                          [:namespace :var :name]))))))

(deftest enrichment-is-deterministic
  (let [classes [(runtime-class "java.util.HashMap"
                                [(runtime-method "remove" [1 2])])
                 (runtime-class "java.lang.String"
                                [(runtime-method "charAt" [1])])]]
    (is (= (enriched classes) (enriched classes)))))

(def clone-candidate-policy
  {["java.util.ArrayList" :method "clone" []]
   {:review :candidate
    :reason "Match cloning support on sibling collection classes."
    :evidence ["Collection coherence review"]}})

(deftest unmentioned-official-signatures-default-to-unreviewed
  (let [manifest (enriched [(runtime-class "java.util.ArrayList" [])]
                           clone-candidate-policy)
        row (coverage-row manifest "java.util.ArrayList" "ensureCapacity" ["int"])]
    (is (= {:support :missing :review :unreviewed}
           (select-keys row [:support :review])))
    (is (not (contains? row :reason)))
    (is (not (contains? row :evidence)))))

(deftest missing-candidates-retain-their-disposition-and-rationale
  (let [manifest (enriched [(runtime-class "java.util.ArrayList" [])]
                           clone-candidate-policy)
        row (coverage-row manifest "java.util.ArrayList" "clone" [])]
    (is (= {:support :missing
            :review :candidate
            :reason "Match cloning support on sibling collection classes."
            :evidence ["Collection coherence review"]}
           (select-keys row [:support :review :reason :evidence])))))

(deftest only-exact-implementations-normalize-candidates-to-reviewed
  (let [signature {:declaring-class "java.util.ArrayList"
                   :params []
                   :return "java.lang.Object"}]
    (doseq [[support review method] [[:signature :reviewed (runtime-method "clone" [0])]
                                     [:signature :reviewed (runtime-method "clone" false [0]
                                                                           [signature])]]]
      (let [manifest (enriched [(runtime-class "java.util.ArrayList" [method])]
                               clone-candidate-policy)
            row (coverage-row manifest "java.util.ArrayList" "clone" [])]
        (is (= support (:support row)))
        (is (= {:review review
                :reason "Match cloning support on sibling collection classes."
                :evidence ["Collection coherence review"]}
               (select-keys row [:review :reason :evidence])))))))

(deftest exclusions-are-scoped-to-one-official-signature
  (let [reason "The conditional removal contract needs separate semantic review."
        policy {["java.util.ArrayList" :method "remove" ["java.lang.Object"]]
                {:review :excluded :reason reason}}
        manifest (enriched [(runtime-class "java.util.ArrayList"
                                           [(runtime-method "remove" [1])])]
                           policy)
        excluded (coverage-row manifest "java.util.ArrayList" "remove"
                               ["java.lang.Object"])
        other (coverage-row manifest "java.util.ArrayList" "remove" ["int"])]
    (is (= {:support :arity :review :excluded :reason reason}
           (select-keys excluded [:support :review :reason])))
    (is (= {:support :arity :review :unreviewed}
           (select-keys other [:support :review])))))

(deftest exact-and-arity-support-remain-separate-without-jdk-percentages
  (let [signature {:declaring-class "java.util.ArrayList"
                   :params []
                   :return "java.lang.Object"}
        methods [(runtime-method "clone" false [0] [signature])
                 (runtime-method "remove" [1])]
        manifest (enriched [(runtime-class "java.util.ArrayList" methods)])
        rows (filter #(contains? #{"clone" "remove"} (:name %))
                     (:coverage manifest))]
    (is (= {:signature 1 :arity 2}
           (frequencies (map :support rows))))
    (is (not-any? #(re-find #"percent" (name %)) (keys manifest)))))

(deftest seeded-policy-contains-only-reviewed-initial-candidates
  (let [policy (edn/read-string (slurp "tools/api-coverage-policy.edn"))
        expected-keys
        #{["java.util.Optional" :method "map" ["java.util.function.Function"]]
          ["java.util.Optional" :method "filter" ["java.util.function.Predicate"]]
          ["java.util.Optional" :method "flatMap" ["java.util.function.Function"]]
          ["java.util.Optional" :method "ifPresentOrElse"
           ["java.util.function.Consumer" "java.lang.Runnable"]]
          ["java.util.Optional" :method "or" ["java.util.function.Supplier"]]
          ["java.util.Optional" :method "orElseThrow" []]
          ["java.util.Optional" :method "orElseThrow"
           ["java.util.function.Supplier"]]
          ["java.util.Optional" :method "stream" []]
          ["java.lang.String" :method "transform" ["java.util.function.Function"]]
          ["java.lang.String" :method "indent" ["int"]]
          ["java.lang.String" :method "stripIndent" []]
          ["java.lang.String" :method "translateEscapes" []]
          ["java.lang.StringBuilder" :method "repeat" ["int" "int"]]
          ["java.lang.StringBuilder" :method "repeat"
           ["java.lang.CharSequence" "int"]]}]
    (is (= expected-keys (set (keys policy))))
    (doseq [[[class-name kind method-name params :as key] entry] policy]
      (is (= :candidate (:review entry)) (pr-str key))
      (is (string? (:reason entry)) (pr-str key))
      (is (not (str/blank? (:reason entry))) (pr-str key))
      (is (empty? (dissoc entry :review :reason :evidence)) (pr-str key))
      (is (some #(and (= kind (:kind %))
                      (= method-name (:name %))
                      (= params (:params %)))
                (:methods (api/jdk-api class-name)))
          (pr-str key)))))

(deftest pure-varargs-minimum-makes-official-overloads-callable
  (let [format-method (assoc (runtime-method "format" true [] []) :varargs true :varargs-min 1)
        as-list-method (assoc (runtime-method "asList" true [] []) :varargs true :varargs-min 0)
        format-manifest (enriched [(runtime-class "java.lang.String" [format-method])])
        arrays-manifest (enriched [(runtime-class "java.util.Arrays" [as-list-method])])]
    (is (= :signature
           (:support (coverage-row format-manifest "java.lang.String" "format"
                                   ["java.lang.String" "java.lang.Object[]"]))))
    (is (= :signature
           (:support (coverage-row format-manifest "java.lang.String" "format"
                                   ["java.util.Locale" "java.lang.String"
                                    "java.lang.Object[]"]))))
    (let [row (coverage-row arrays-manifest "java.util.Arrays" "asList" ["java.lang.Object[]"])]
      (is (= :signature (:support row)))
      (is (= #{:kind :name :static? :params :return :class :support :support-by-target :targets
               :review :divergences}
             (set (keys row)))))))

(defn- constructor-supports [manifest class-name]
  (into {} (comp (filter #(and (= class-name (:class %)) (= :constructor (:kind %))))
                 (map (juxt :params :support)))
        (:coverage manifest)))

(deftest a-rest-argument-proves-no-fixed-arity-overload
  (testing "a constructor that takes any arguments may refuse each of the JDK's"
    (let [open (assoc (runtime-constructor []) :varargs true :varargs-min 0)
          manifest (enriched [(assoc (runtime-class "java.nio.file.InvalidPathException" [])
                                     :constructors [open])])]
      (is (= {["java.lang.String" "java.lang.String" "int"] :arity
              ["java.lang.String" "java.lang.String"] :arity}
             (constructor-supports manifest "java.nio.file.InvalidPathException")))
      (is (= {:precision :arity :signatures []}
             (select-keys (first (:constructors (class-in manifest "java.nio.file.InvalidPathException")))
                          [:precision :signatures])))))
  (testing "nor does a method's, beside the arities it does name"
    (let [support (fn [member params]
                    (let [method (assoc (runtime-method member [0]) :varargs true :varargs-min 1)]
                      (:support (coverage-row (enriched [(runtime-class "java.util.ArrayList" [method])])
                                              "java.util.ArrayList" member params))))]
      (is (= :signature (support "clone" [])))
      (is (= :arity (support "ensureCapacity" ["int"])))))
  (testing "but where the JDK's takes any number, so does each arity it lists"
    (let [open #(assoc (runtime-method "of" true [] []) :varargs true :varargs-min 0)
          manifest (enriched [(runtime-class "java.util.List" [(open)])
                              (runtime-class "java.util.Map" [(open)])])
          pair ["java.lang.Object" "java.lang.Object"]]
      (is (= :signature (:support (coverage-row manifest "java.util.List" "of" pair))))
      (is (= :arity (:support (coverage-row manifest "java.util.Map" "of" pair)))))))

(deftest an-abstract-class-has-no-constructor-to-cover
  (let [manifest (enriched [(runtime-class "java.io.InputStream" [])
                            (assoc (runtime-class "java.io.StringReader" [])
                                   :constructors [(runtime-constructor [1])])])]
    (is (= {} (constructor-supports manifest "java.io.InputStream")))
    (is (= {["java.lang.String"] :signature}
           (constructor-supports manifest "java.io.StringReader")))))

(deftest curated-member-divergences-carry-identity-documentation-and-links
  (let [format-method (assoc (runtime-method "format" true [] []) :varargs true :varargs-min 1)
        as-list-method (assoc (runtime-method "asList" true [] []) :varargs true :varargs-min 0)
        format-manifest (enriched [(runtime-class "java.lang.String" [format-method])])
        arrays-manifest (enriched [(runtime-class "java.util.Arrays" [as-list-method])])
        format-row (coverage-row format-manifest "java.lang.String" "format"
                                 ["java.lang.String" "java.lang.Object[]"])
        divergence (first (:divergences format-row))]
    (is (= "java-varargs-loose-calls" (:id divergence)))
    (is (= "(String/format \"%s-%s\" \"a\" \"b\")" (:behavior divergence)))
    (is (= "throws ClassCastException (\"a\" taken as the Locale of format(Locale, String, Object...))"
           (:jvm divergence)))
    (is (= "\"a-b\"" (:jolt divergence)))
    (is (= (str "https://github.com/jolt-lang/jolt/blob/"
                "0123456789abcdef0123456789abcdef01234567/"
                "test/conformance/known-divergences.edn")
           (:url divergence)))
    (is (= [divergence]
           (:divergences (method-in (class-in format-manifest "java.lang.String") "format"))))
    (is (= ["java-varargs-loose-calls"]
           (map :id (:divergences
                      (coverage-row arrays-manifest "java.util.Arrays" "asList"
                                    ["java.lang.Object[]"])))))
    (let [mapping (edn/read-string (slurp "tools/api-divergences.edn"))
          documented (:documented (edn/read-string
                                    (slurp "test/conformance/known-divergences.edn")))
          ids (set (keep :id documented))]
      (is (contains? ids "java-varargs-loose-calls"))
      (doseq [[member id] mapping]
        (is (and (vector? member) (= 3 (count member))) (pr-str member))
        (is (contains? ids id) (pr-str member))))))

(deftest merge-preserves-build-ids-per-target
  (let [linux (assoc-in (target-fragment "x86_64-linux" [] []) [:jolt :build-id] "linux-build")
        mac (assoc-in (target-fragment "aarch64-macos" [] []) [:jolt :build-id] "mac-build")
        merge-result (merged [linux mac])]
    (is (= {"aarch64-macos" "mac-build" "x86_64-linux" "linux-build"}
           (get-in merge-result [:jolt :build-ids])))
    (is (= "v0.0.0" (get-in merge-result [:jolt :version])))
    (is (= "0123456789abcdef0123456789abcdef01234567"
           (get-in merge-result [:jolt :revision])))
    (is (= merge-result (merged [mac linux])))
    (is (some? (thrown-data #(merged [linux (assoc-in mac [:jolt :version] "v0.0.1")]))))))

(deftest mixed-target-exactness-stays-per-target
  (let [exact {:declaring-class "java.util.ArrayList"
               :params ["java.lang.Object"]
               :return "boolean"
               :support :signature}
        linux (target-fragment "x86_64-linux"
                               [(runtime-class "java.util.ArrayList"
                                               [(runtime-method "remove" false [1] [exact])])]
                               [])
        mac (target-fragment "aarch64-macos"
                             [(runtime-class "java.util.ArrayList"
                                             [(runtime-method "remove" [1])])]
                             [])
        fragments [linux mac]
        manifest (api/enrich-fragments fragments {})
        method (method-in (class-in manifest "java.util.ArrayList") "remove")
        signature (first (:signatures method))
        row (coverage-row manifest "java.util.ArrayList" "remove" ["java.lang.Object"])]
    (is (= #{"x86_64-linux"} (:targets signature)))
    (is (= :mixed (:precision method)))
    (is (= {"aarch64-macos" :arity "x86_64-linux" :signature}
           (:precision-by-target method)))
    (is (= :arity (:support row)))
    (is (= :all (:targets row)))
    (is (= {"aarch64-macos" :arity "x86_64-linux" :signature}
           (:support-by-target row)))
    (is (= :arity (:support (coverage-row manifest "java.util.ArrayList"
                                          "remove" ["int"]))))
    (is (= (pr-str manifest) (pr-str (api/enrich-fragments (reverse fragments) {}))))))

(deftest an-incomplete-fragment-is-refused
  (let [core {:name "example.core" :vars [{:name "join"} {:name "split"}]}
        extra {:name "example.extra" :vars [{:name "more"}]}
        string (runtime-class "java.lang.String" [])
        path (runtime-class "java.nio.file.Path" [])
        unix (runtime-class "sun.nio.fs.UnixPath" [])
        full (fn [target] (target-fragment target [string path] [core extra]))
        refusal (fn [& fragments]
                  (try (api/check-complete! fragments) nil
                       (catch clojure.lang.ExceptionInfo e
                         [(ex-message e) (ex-data e)])))]
    (testing "one that lists nothing"
      (is (= ["The runtime fragment lists no classes" {:target "b"}]
             (refusal (full "a") (assoc (full "b") :classes []))))
      (is (= ["The runtime fragment lists no namespaces" {:target "b"}]
             (refusal (full "a") (assoc (full "b") :namespaces []))))
      (is (= ["The runtime fragment lists no vars" {:target "b"}]
             (refusal (assoc (full "b") :namespaces [{:name "example.core" :vars []}])))))
    (testing "one short of what another target has"
      (is (= ["The runtime fragment lacks classes other targets have: java.nio.file.Path"
              {:target "b" :missing ["java.nio.file.Path"]}]
             (refusal (full "a") (update (full "b") :classes pop))))
      (is (= ["The runtime fragment lacks namespaces other targets have: example.extra"
              {:target "a" :missing ["example.extra"]}]
             (refusal (update (full "a") :namespaces pop) (full "b"))))
      (is (= ["The runtime fragment lacks vars other targets have: example.core/split"
              {:target "a" :missing ["example.core/split"]}]
             (refusal (update-in (full "a") [:namespaces 0 :vars] pop) (full "b")))))
    (testing "but not for the classes the JDK has per platform"
      (is (nil? (refusal (update (full "a") :classes conj unix) (full "b")))))
    (is (nil? (refusal (full "a") (full "b") (full "c"))))
    (is (nil? (refusal (full "a"))))))

(deftest the-command-refuses-an-incomplete-fragment
  (let [parent (doto (io/file "target" "api-manifest-tests") .mkdirs)
        directory (.toFile (java.nio.file.Files/createTempDirectory
                             (.toPath parent) "incomplete-"
                             (make-array java.nio.file.attribute.FileAttribute 0)))
        namespaces [{:name "example.core" :vars [{:name "join"}]}]
        files (mapv (fn [[target classes]]
                      (doto (io/file directory (str target ".edn"))
                        (spit (pr-str (target-fragment target classes namespaces)))))
                    [["a" [(runtime-class "java.lang.String" [])]] ["b" []]])
        output (io/file directory "jolt-api.edn")]
    (try
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"lists no classes"
                            (apply enrich/-main (.getPath output) (map #(.getPath %) files))))
      (is (not (.exists output)))
      (finally
        (doseq [file (reverse (file-seq directory))]
          (.delete file))))))

(deftest duplicate-runtime-vars-and-class-members-are-rejected-with-identity
  (testing "namespace vars"
    (let [namespace {:name "example.core"
                     :vars [{:name "join"} {:name "join"}]}
          error (thrown-data #(merged [(target-fragment "test" [] [namespace])]))]
      (is (= {:namespace "example.core" :var "join" :name "join"}
             (select-keys error [:namespace :var :name])))))
  (testing "methods"
    (let [class (runtime-class "java.lang.String"
                               [(runtime-method "charAt" [1])
                                (runtime-method "charAt" [1])])]
      (is (= {:class "java.lang.String" :name "charAt"}
             (select-keys (thrown-data #(enriched [class])) [:class :name])))))
  (testing "fields"
    (let [field {:name "CASE_INSENSITIVE_ORDER" :static? true :origin :registry}
          class (assoc (runtime-class "java.lang.String" []) :fields [field field])]
      (is (= {:class "java.lang.String" :name "CASE_INSENSITIVE_ORDER"}
             (select-keys (thrown-data #(enriched [class])) [:class :name])))))
  (testing "constructors"
    (let [class (assoc (runtime-class "java.util.ArrayList" [])
                       :constructors [(runtime-constructor [0])
                                      (runtime-constructor [0])])]
      (is (= {:class "java.util.ArrayList" :name "java.util.ArrayList"}
             (select-keys (thrown-data #(enriched [class])) [:class :name]))))))

(deftest undocumented-api-report-is-deterministic-and-does-not-filter-manifest-vars
  (let [parent (doto (io/file "target" "api-manifest-tests") .mkdirs)
        directory (.toFile (java.nio.file.Files/createTempDirectory
                             (.toPath parent) "undocumented-"
                             (make-array java.nio.file.attribute.FileAttribute 0)))
        namespace {:name "example.core"
                   :vars [{:name "zeta" :doc "Documented"}
                          {:name "alpha"}
                          {:name "middle" :doc nil}]}
        runtime (target-fragment "test" [(runtime-class "java.lang.String" [])] [namespace])
        fragment-file (io/file directory "runtime.edn")
        output (io/file directory "jolt-api.edn")
        report-file (io/file directory "undocumented-api.edn")]
    (try
      (spit fragment-file (str (pr-str runtime) "\n"))
      (enrich/-main (.getPath output) (.getPath fragment-file))
      (let [first-report (slurp report-file)
            manifest (edn/read-string (slurp output))
            report (edn/read-string first-report)]
        (is (= ["alpha" "middle" "zeta"]
               (mapv :name (get-in manifest [:namespaces 0 :vars]))))
        (is (= {:schema 1
                :vars [{:namespace "example.core" :var "alpha"}
                       {:namespace "example.core" :var "middle"}]}
               report))
        (enrich/-main (.getPath output) (.getPath fragment-file))
        (is (= first-report (slurp report-file))))
      (finally
        (doseq [file (reverse (file-seq directory))]
          (.delete file))))))

(deftest a-var-clojure-documents-has-its-docs
  (let [namespaces (fn [join]
                     [{:name "clojure.string"
                       :vars [join {:name "own-helper"} {:name "split" :doc "D" :arglists '([s re])}]}
                      ;; not one of Clojure's, so it has nothing to be compared with
                      {:name "example.core" :vars [{:name "join"}]}])
        gaps #(api/reference-gaps {:namespaces (namespaces %)})]
    (is (= ["clojure.string/join has no :doc" "clojure.string/join has no :arglists"]
           (gaps {:name "join"})))
    (is (= ["clojure.string/join has no :arglists"] (gaps {:name "join" :doc "D"})))
    (is (= [] (gaps {:name "join" :doc "D" :arglists '([coll])})))
    (testing "the command refuses a manifest without them"
      (let [parent (doto (io/file "target" "api-manifest-tests") .mkdirs)
            directory (.toFile (java.nio.file.Files/createTempDirectory
                                 (.toPath parent) "undocumented-core-"
                                 (make-array java.nio.file.attribute.FileAttribute 0)))
            fragment-file (io/file directory "runtime.edn")
            output (io/file directory "jolt-api.edn")]
        (try
          (spit fragment-file
                (pr-str (target-fragment "test" [(runtime-class "java.lang.String" [])]
                                         (namespaces {:name "join" :doc "D"}))))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"clojure.string/join has no :arglists"
                                (enrich/-main (.getPath output) (.getPath fragment-file))))
          (is (not (.exists output)))
          (finally
            (doseq [file (reverse (file-seq directory))]
              (.delete file))))))))

(let [{:keys [fail error]} (run-tests 'api-manifest-test)]
  (when (pos? (+ fail error))
    (System/exit 1)))
