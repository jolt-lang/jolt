(ns api-runtime-test
  (:require [clojure.test :refer [deftest is run-tests testing]]))

(load-file "tools/gen-runtime-api.clj")

(defn namespace-entry [manifest ns-name]
  (first (filter #(= ns-name (:name %)) (:namespaces manifest))))

(defn var-entry [manifest ns-name var-name]
  (first (filter #(= var-name (:name %))
                 (:vars (namespace-entry manifest ns-name)))))

(deftest public-var-boundary
  (testing "ordinary namespaces retain their public vars"
    (is (gen-runtime-api/public-var? {} (with-meta 'join {:doc "doc"})))
    (is (gen-runtime-api/public-var? {} (with-meta 'undocumented {}))))
  (testing "private, no-doc, and registration vars stay internal"
    (is (not (gen-runtime-api/public-var? {} (with-meta 'hidden {:private true}))))
    (is (not (gen-runtime-api/public-var? {} (with-meta 'hidden {:no-doc true}))))
    (is (not (gen-runtime-api/public-var? {} (with-meta '__register-class! {})))))
  (testing "namespace metadata controls the boundary"
    (is (not (gen-runtime-api/public-var? {:jolt.api/internal true} (with-meta 'join {}))))
    (is (gen-runtime-api/public-var? {:jolt.api/var-policy :opt-in}
                                     (with-meta 'extend-class! {:jolt.api/public true})))
    (is (not (gen-runtime-api/public-var? {:jolt.api/var-policy :opt-in}
                                          (with-meta 'scheme-eval-string {}))))))

(deftest runtime-fragment
  (let [manifest (gen-runtime-api/runtime-manifest "test-target")
        join (var-entry manifest "clojure.string" "join")
        map-var (var-entry manifest "clojure.core" "map")
        second-var (var-entry manifest "clojure.core" "second")]
    (is (= 1 (:schema manifest)))
    (is (= "test-target" (:target manifest)))
    (is (= (jolt.host/build-id) (get-in manifest [:jolt :build-id])))
    (is (seq (get-in manifest [:jolt :version])))
    (is (seq (get-in manifest [:jolt :revision])))
    (is (seq (:classes manifest)))
    (is (= (sort (map :name (:namespaces manifest)))
           (map :name (:namespaces manifest))))
    (is (some? join))
    (is (some? (namespace-entry manifest "clojure.core")))
    (is (some? map-var))
    (is (seq (:arglists map-var)))
    (is (seq (:doc map-var)))
    (is (nil? (:source map-var)))
    (is (= "clojure/core/00-kernel.clj" (get-in second-var [:source :file])))
    (is (= "jolt-core/clojure/core/00-kernel.clj" (get-in second-var [:source :repo-file])))
    (is (some-> second-var (get-in [:source :line]) pos?))
    (is (seq (:arglists join)))
    (is (seq (:doc join)))
    (is (seq (get-in join [:source :file])))
    (is (= "stdlib/clojure/string.clj" (get-in join [:source :repo-file])))
    (is (pos? (get-in join [:source :line])))
    (is (some? (var-entry manifest "jolt.host" "extend-class!")))
    (is (nil? (var-entry manifest "jolt.host" "scheme-eval-string")))
    (is (nil? (var-entry manifest "jolt.host" "java-api-inventory")))
    (is (nil? (namespace-entry manifest "jolt.native.ast")))
    (is (nil? (namespace-entry manifest "jolt.analyzer")))
    (is (nil? (namespace-entry manifest "sci.impl.io")))
    (is (nil? (namespace-entry manifest "glojure.deps")))
    (is (= manifest (gen-runtime-api/runtime-manifest "test-target")))))

(let [{:keys [fail error]} (run-tests 'api-runtime-test)]
  (when (pos? (+ fail error))
    (System/exit 1)))
