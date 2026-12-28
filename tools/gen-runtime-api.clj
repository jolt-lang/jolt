(ns gen-runtime-api
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [jolt.reload.util :as util]))

(defn public-var? [ns-meta var]
  (let [m (meta var)
        var-name (str (or (:name m) var))]
    (boolean
      (and (not (:jolt.api/internal ns-meta))
           (not (:private m))
           (not (:no-doc m))
           (not (str/starts-with? var-name "__"))
           (if (= :opt-in (:jolt.api/var-policy ns-meta))
             (true? (:jolt.api/public m))
             true)))))

(defn- extension-order [file-name]
  (cond
    (str/ends-with? file-name ".jolt") 0
    (str/ends-with? file-name ".clj") 1
    (str/ends-with? file-name ".cljc") 2
    :else nil))

;; A source path as the repository spells it. File renders "\\" on Windows, and the
;; fragments of every target have to name the same file to merge.
(defn repo-path [path]
  (str/replace path "\\" "/"))

(defn- source-files [root-order root]
  (let [directory (io/file (if (= "jolt-core" root) "jolt-core/clojure" root))]
    (->> (file-seq directory)
         (filter #(.isFile %))
         (keep (fn [file]
                 (when-let [ext-order (extension-order (.getName file))]
                   {:root root
                    :root-order root-order
                    :ext-order ext-order
                    :file file
                    :path (repo-path (.getPath file))})))
         (sort-by :path))))

(defn- read-ns-form [file]
  (with-open [reader (util/file-reader file)]
    (loop []
      (let [form (util/read-form reader)]
        (cond
          (= :jolt.reload.util/eof form) nil
          (and (seq? form) (= 'ns (first form))) form
          :else (recur))))))

(defn- core-overlay-declaration [file-info]
  (when (and (= "jolt-core" (:root file-info))
             (str/starts-with? (:path file-info) "jolt-core/clojure/core/")
             (find-ns 'clojure.core))
    (assoc file-info
           :name "clojure.core"
           :ns-symbol 'clojure.core
           :ns-meta (meta (find-ns 'clojure.core)))))

(defn- namespace-declaration [file-info]
  (or
    (when-let [form (read-ns-form (:file file-info))]
      (let [ns-sym (second form)
            body (drop 2 form)
            doc (when (string? (first body)) (first body))
            attr (if doc (second body) (first body))
            ns-meta (merge (meta ns-sym)
                           (when (map? attr) attr)
                           (when doc {:doc doc}))]
        (assoc file-info
               :name (str ns-sym)
               :ns-symbol ns-sym
               :ns-meta ns-meta
               :line (:line (meta form)))))
    (core-overlay-declaration file-info)))

(defn- unloadable-namespaces []
  (let [manifest (io/file "host/chez/stdlib-fasl-manifest.txt")]
    (if (.isFile manifest)
      (->> (str/split-lines (slurp manifest))
           (filter #(str/starts-with? % "skip "))
           (map #(second (str/split % #" " 3)))
           (set))
      #{})))

(defn- namespace-declarations []
  (let [unloadable (unloadable-namespaces)
        roots (->> (jolt.host/source-roots)
                   (filter jolt.host/install-root?)
                   (map-indexed vector)
                   (mapcat (fn [[root-order root]]
                             (source-files root-order root))))]
    (->> roots
         (keep namespace-declaration)
         (remove #(contains? unloadable (:name %)))
         (filter #(or (find-ns (:ns-symbol %))
                      (jolt.host/ns-source (:ns-symbol %))))
         (group-by :name)
         (sort-by key)
         (mapv (fn [[_ candidates]]
                 (first (sort-by (juxt :root-order :ext-order :path) candidates)))))))

;; A var's file is named by its place under a source root. An opt-in namespace is
;; loaded by path (runtime-manifest), which names its vars by the checkout's
;; absolute path; that differs per runner, and the fragments have to agree.
(defn root-relative-file [file root path]
  (let [file (repo-path file)]
    (if (and root path (str/ends-with? file (str "/" path)))
      (subs path (inc (count root)))
      file)))

(defn- source-map [m root path]
  (let [file (some-> (:file m) (root-relative-file root path))]
    (cond-> {}
      file (assoc :file file)
      (and root file) (assoc :repo-file (str root "/" file))
      (:line m) (assoc :line (:line m)))))

(defn- var-entry [root path [sym var]]
  (let [m (meta var)
        source (source-map m root path)]
    (cond-> {:name (str sym)
             :macro (boolean (:macro m))
             :dynamic (boolean (:dynamic m))}
      (:doc m) (assoc :doc (:doc m))
      (:arglists m) (assoc :arglists (:arglists m))
      (seq source) (assoc :source source))))

(defn- namespace-entry [{:keys [name ns-symbol ns-meta root path line]}]
  (let [m (merge ns-meta (meta (find-ns ns-symbol)))
        vars (->> (ns-publics ns-symbol)
                  (filter #(public-var? m (val %)))
                  (sort-by (comp str key))
                  (mapv #(var-entry root path %)))]
    (cond-> {:name name :vars vars}
      (:doc m) (assoc :doc (:doc m))
      path (assoc :source (cond-> {:file path}
                            line (assoc :line line))))))

(defn- non-empty-string [s]
  (when (and (string? s) (pos? (count s))) s))

(defn- runtime-revision []
  (or (non-empty-string (System/getenv "JOLT_REVISION"))
      (non-empty-string (System/getenv "GITHUB_SHA"))
      (non-empty-string (str/trim (jolt.host/sh-out "git rev-parse HEAD")))
      (throw (ex-info "Could not determine a full Jolt source revision" {}))))

(defn runtime-manifest [target]
  (let [declarations (->> (namespace-declarations)
                          (remove #(-> % :ns-meta :jolt.api/internal))
                          (vec))]
    (doseq [{:keys [ns-symbol ns-meta]} declarations]
      (when-not (:jolt.api/var-policy ns-meta)
        (require ns-symbol)))
    (let [inventory (jolt.host/java-api-inventory)]
      (doseq [{:keys [ns-meta path]} declarations]
        (when (:jolt.api/var-policy ns-meta)
          (load-file path)))
      {:schema 1
       :target target
       :jolt {:build-id (jolt.host/build-id)
              :version (jolt.host/jolt-version)
              :revision (runtime-revision)}
       :namespaces (mapv namespace-entry declarations)
       :classes (:classes inventory)})))

(defn- -main [target output-edn]
  (let [output (io/file output-edn)]
    (when-let [parent (.getParentFile output)]
      (.mkdirs parent))
    (spit output (str (pr-str (runtime-manifest target)) "\n"))))

(when (seq *command-line-args*)
  (apply -main *command-line-args*))
