(ns api-manifest-test
  (:require [clojure.test :refer [deftest is run-tests testing]]))

(defn class-entry [inventory fqn]
  (first (filter #(= fqn (:name %)) (:classes inventory))))

(defn method-entry [class method-name static?]
  (first (filter #(and (= method-name (:name %))
                       (= static? (:static? %)))
                 (:methods class))))

(defn signature-arities [method]
  (vec (sort (distinct (map #(count (:params %)) (:signatures method))))))

(defn exact-signature-arities [method]
  (vec (sort (distinct (map #(count (:params %))
                            (filter #(= :signature (:support %)) (:signatures method)))))))

(def inv (jolt.host/java-api-inventory))

(deftest canonical-java-runtime-inventory
  (testing "String native dispatch"
    (is (= [1] (:arities (method-entry (class-entry inv "java.lang.String") "charAt" false))))
    (is (= [0] (:arities (method-entry (class-entry inv "java.lang.String") "lines" false)))))
  (testing "inherited collection defaults and direct overloads"
    (is (= [1] (:arities (method-entry (class-entry inv "java.util.ArrayList") "indexOf" false))))
    (is (= [0 1] (:arities (method-entry (class-entry inv "java.util.ArrayList") "toArray" false))))
    (is (= [1 2] (:arities (method-entry (class-entry inv "java.util.HashMap") "remove" false)))))
  (testing "lazy host registration and native BigDecimal dispatch"
    (is (= [1 2] (:arities (method-entry (class-entry inv "java.lang.StringBuilder") "substring" false))))
    (is (= [1] (:arities (method-entry (class-entry inv "java.math.BigDecimal") "sqrt" false)))))
  (testing "statics, constructors, and hierarchy-only types"
    (is (= [1] (:arities (method-entry (class-entry inv "java.lang.Math") "abs" true))))
    (is (= [0 1] (-> (class-entry inv "java.util.ArrayList") :constructors first :arities)))
    (is (= :type-only (:support (class-entry inv "java.io.Serializable"))))
    (is (some #(and (= "PI" (:name %)) (:static? %))
              (:fields (class-entry inv "java.lang.Math")))))
  (testing "public method identities are unique and free of synthetic names"
    (let [rows (for [class (:classes inv)
                     method (:methods class)]
                 [(:name class) (:name method) (:static? method)])]
      (is (= (count rows) (count (distinct rows)))))
    (is (not-any? #(re-find #"\(int\)|\(reflect\)|\(d2f" (:name %))
                  (mapcat :methods (:classes inv)))))
  (testing "varargs and exact signatures stay distinct"
    (is (true? (:varargs (method-entry (class-entry inv "java.lang.String") "format" true))))
    (let [method (method-entry (class-entry inv "java.lang.Math") "abs" true)]
      (is (= :signature (:precision method)))
      (is (seq (:signatures method)))
      (is (= [1] (exact-signature-arities method)))
      (is (every? #(= :signature (:support %)) (:signatures method)))))
  (testing "resolved overload dispatch is signature evidence"
    (let [method (method-entry (class-entry inv "java.util.ArrayList") "toArray" false)]
      (is (= [0 1] (signature-arities method)))
      (is (= [1] (exact-signature-arities method)))
      (is (= :mixed (:precision method)))
      (is (= [[["[Ljava.lang.Object;"] :arity]
              [["java.util.function.IntFunction"] :signature]
              [[] :arity]]
             (mapv (juxt :params :support) (:signatures method)))))
    (is (every? #(= :arity (:precision %))
                (:constructors (class-entry inv "java.util.ArrayList")))))
  (testing "method precision accounts for every finite exported arity"
    (let [method (method-entry (class-entry inv "java.lang.String") "toLowerCase" false)]
      (is (= [0 1] (:arities method)))
      (is (= [0] (signature-arities method)))
      (is (= :mixed (:precision method))))
    (let [method (method-entry (class-entry inv "java.lang.Integer") "parseInt" true)]
      (is (= [1 2 4] (:arities method)))
      (is (= [1 2] (signature-arities method)))
      (is (= :mixed (:precision method))))
    (let [method (method-entry (class-entry inv "java.math.BigDecimal") "abs" false)]
      (is (= [0 1] (:arities method)))
      (is (= [1] (signature-arities method)))
      (is (= :mixed (:precision method))))
    (let [method (method-entry (class-entry inv "java.lang.String") "charAt" false)]
      (is (= :arity (:precision method)))
      (is (= [] (signature-arities method)))))
  (testing "universal Object dispatch is inventoried at its ownership boundary"
    (doseq [class-name ["java.lang.Object" "java.lang.String" "java.util.ArrayList"]]
      (let [class (class-entry inv class-name)]
        (is (= [0] (:arities (method-entry class "getClass" false))) class-name)
        (is (= [0] (:arities (method-entry class "hashCode" false))) class-name)
        (is (= [0] (:arities (method-entry class "toString" false))) class-name)
        (is (= [1] (:arities (method-entry class "equals" false))) class-name)
        (is (= [0 1 2] (:arities (method-entry class "wait" false))) class-name)
        (is (= [0] (:arities (method-entry class "notify" false))) class-name)
        (is (= [0] (:arities (method-entry class "notifyAll" false))) class-name))))
  (testing "Class and Throwable methods are not misattributed to String"
    (let [string-class (class-entry inv "java.lang.String")
          class-class (class-entry inv "java.lang.Class")
          throwable-class (class-entry inv "java.lang.Throwable")]
      (is (= [0] (:arities (method-entry class-class "getName" false))))
      (is (= [0] (:arities (method-entry class-class "isArray" false))))
      (is (= [0] (:arities (method-entry throwable-class "getMessage" false))))
      (is (= [0] (:arities (method-entry throwable-class "getLocalizedMessage" false))))
      (is (= [0] (:arities (method-entry throwable-class "getCause" false))))
      (is (= [0] (:arities (method-entry throwable-class "getStackTrace" false))))
      (is (= [0 1] (:arities (method-entry throwable-class "printStackTrace" false))))
      (doseq [method-name ["getName" "getCanonicalName" "getSimpleName" "isArray"
                           "getMessage" "getLocalizedMessage"]]
        (is (nil? (method-entry string-class method-name false)) method-name))))
  (testing "pure varargs exports its minimum callable arity"
    (is (= 1 (:varargs-min (method-entry (class-entry inv "java.lang.String") "format" true))))
    (is (= 1 (:varargs-min (method-entry (class-entry inv "java.lang.String") "join" true))))
    (is (= 0 (:varargs-min (method-entry (class-entry inv "java.util.Arrays") "asList" true))))
    (is (= 0 (:varargs-min (method-entry (class-entry inv "java.util.List") "of" true)))))
  (testing "an interface answers Object's methods, and they do not make it callable"
    (doseq [class-name ["java.util.List" "java.util.Map"]
            method-name ["getClass" "hashCode" "toString"]]
      (is (= [0] (:arities (method-entry (class-entry inv class-name) method-name false)))
          (str class-name " " method-name)))
    (is (= [] (:methods (class-entry inv "java.io.Serializable")))))
  (testing "a class whose dispatch arms are not listed says so"
    (is (= :complete (:instance-dispatch (class-entry inv "java.lang.String"))))
    (is (= :partial (:instance-dispatch (class-entry inv "java.io.File")))))
  (testing "generation is deterministic"
    (is (= inv (jolt.host/java-api-inventory)))))

(let [{:keys [fail error]} (run-tests 'api-manifest-test)]
  (when (pos? (+ fail error))
    (System/exit 1)))
