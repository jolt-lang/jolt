(ns api-runtime-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is run-tests testing]]))

(load-file "tools/gen-runtime-api.clj")

(defn namespace-entry [manifest ns-name]
  (first (filter #(= ns-name (:name %)) (:namespaces manifest))))

(defn var-entry [manifest ns-name var-name]
  (first (filter #(= var-name (:name %))
                 (:vars (namespace-entry manifest ns-name)))))

(defn class-entry [manifest class-name]
  (first (filter #(= class-name (:name %)) (:classes manifest))))

(def expected-host-vars
  #{"add-shutdown-hook" "all-classes" "block-sigint" "build-id"
    "call-on-main-thread" "call-on-main-thread-async" "class-names" "extend-class!"
    "jolt-class-for" "park-until-interrupt" "ref-get" "ref-put!"
    "register-class-supers!" "register-enum!" "run-main-pump" "stop-main-pump"
    "table?" "tagged-table"
    "throwable-class-name"})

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

;; enrich_api_manifest.clj compares the docs of the other namespaces with Clojure's
;; own; core.async is not on its class path. These are the vars that core.async has
;; no docs for either.
(deftest core-async-documents-its-vars
  (require 'clojure.core.async)
  (is (= '[Mix Mult Mux Pub admix* do-alt fn-handler muxch* solo-mode* sub* tap* toggle*
           unmix* unmix-all* unsub* unsub-all* untap* untap-all*]
         (sort (for [[var-name v] (ns-publics 'clojure.core.async)
                     :when (and (gen-runtime-api/public-var? {} v) (not (:doc (meta v))))]
                 var-name))))
  (is (= '([port]) (:arglists (meta #'clojure.core.async/<!))))
  (is (= '([] [buf-or-n] [buf-or-n xform] [buf-or-n xform ex-handler])
         (:arglists (meta #'clojure.core.async/chan)))))

(deftest source-paths-are-spelled-as-in-the-repository
  (is (= "jolt-core/clojure/core/00-kernel.clj"
         (gen-runtime-api/repo-path "jolt-core\\clojure\\core\\00-kernel.clj")))
  (is (= "stdlib/clojure/string.clj"
         (gen-runtime-api/repo-path "stdlib/clojure/string.clj"))))

(deftest a-namespace-loaded-by-path-names-its-file-under-the-root
  (doseq [checkout ["/home/runner/work/jolt/jolt/" "D:\\a\\jolt\\jolt\\"]]
    (is (= "jolt/host.clj"
           (gen-runtime-api/root-relative-file (str checkout "stdlib/jolt/host.clj")
                                               "stdlib" "stdlib/jolt/host.clj"))))
  (is (= "clojure/string.clj"
         (gen-runtime-api/root-relative-file "clojure/string.clj"
                                             "stdlib" "stdlib/clojure/string.clj"))))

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
    (is (= {:file "jolt/host.clj" :repo-file "stdlib/jolt/host.clj"}
           (dissoc (:source (var-entry manifest "jolt.host" "extend-class!")) :line)))
    (is (= [] (->> (:namespaces manifest)
                   (mapcat :vars)
                   (keep #(get-in % [:source :repo-file]))
                   (distinct)
                   (remove #(.isFile (io/file %)))
                   (vec)))
        "every source link names a file in the repository")
    (is (nil? (var-entry manifest "jolt.host" "scheme-eval-string")))
    (is (nil? (var-entry manifest "jolt.host" "java-api-inventory")))
    (is (nil? (namespace-entry manifest "jolt.native.ast")))
    (is (nil? (namespace-entry manifest "jolt.analyzer")))
    (is (nil? (namespace-entry manifest "sci.impl.io")))
    (is (nil? (namespace-entry manifest "glojure.deps")))
    (is (= expected-host-vars
           (set (map :name (:vars (namespace-entry manifest "jolt.host"))))))
    (let [canonical (jolt.host/java-api-inventory)]
      (doseq [class-name ["java.lang.Math" "java.lang.String" "java.util.ArrayList"]]
        (is (= (class-entry canonical class-name)
               (class-entry manifest class-name))
            class-name)))
    (is (= manifest (gen-runtime-api/runtime-manifest "test-target")))))

(deftest source-precedence-uses-root-order-then-jolt-clj-cljc
  (let [parent (io/file "target" "api-runtime-source-precedence")
        root-one (io/file parent "one")
        root-two (io/file parent "two")
        roots [(str root-one) (str root-two)]
        file-for (fn [root extension]
                   (io/file root "api" (str "precedence_source" extension)))
        declaration (fn []
                      (first ((deref (var gen-runtime-api/namespace-declarations)))))]
    (try
      (doseq [root [root-one root-two]]
        (.mkdirs (io/file root "api"))
        (doseq [extension [".jolt" ".clj" ".cljc"]]
          (spit (file-for root extension) "(ns api.precedence-source)\n")))
      (with-redefs [jolt.host/source-roots (fn [] roots)
                    jolt.host/install-root? (fn [root] (some #(= root %) roots))
                    jolt.host/ns-source (fn [ns-symbol]
                                          (when (= 'api.precedence-source ns-symbol)
                                            "api/precedence_source.clj"))]
        (is (= (str root-one) (:root (declaration))))
        (is (.endsWith (:path (declaration)) ".jolt"))
        (.delete (file-for root-one ".jolt"))
        (is (= (str root-one) (:root (declaration))))
        (is (.endsWith (:path (declaration)) ".clj"))
        (.delete (file-for root-one ".clj"))
        (is (= (str root-one) (:root (declaration))))
        (is (.endsWith (:path (declaration)) ".cljc"))
        (.delete (file-for root-one ".cljc"))
        (is (= (str root-two) (:root (declaration))))
        (is (.endsWith (:path (declaration)) ".jolt")))
      (finally
        (doseq [file (reverse (file-seq parent))]
          (.delete file))))))

(let [{:keys [fail error]} (run-tests 'api-runtime-test)]
  (when (pos? (+ fail error))
    (System/exit 1)))
