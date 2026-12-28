(ns blood-gate.runtime
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [cheshire.core :as json]
            [clojure.string :as str]))

(alias 'policy 'blood-gate.policy)

(def root (-> *file* fs/absolutize fs/parent fs/parent fs/parent))
(def source "experiments/blood-jolt")
(def flags ["build" "jolt.cli.main" "--opt" "3" "--lto" "thin"])

(defn command!
  "Bound subprocesses, including the microbenchmarks. Time to process exit
  is used only by the one-shot CLI group."
  [dir cmd & [env]]
  (let [opts {:cmd cmd :dir (str dir) :extra-env env :out :string :err :string
              :shutdown process/destroy-tree}
        start (System/nanoTime)
        p (process/process opts)
        result (deref p 600000 nil)
        elapsed (- (System/nanoTime) start)]
    (when-not result (process/destroy-tree p))
    (when-not (and result (zero? (:exit result)))
      (let [message (str (:err result) "\n" (:out result))]
        (throw (ex-info (str (first cmd) (if result " failed" " timed out"))
                        {:exit (:exit result) :command (take 2 cmd)
                         :diagnostic (subs message 0 (min 1200 (count message)))}))))
    (assoc result :ns elapsed)))

(defn output [dir & cmd] (str/trim (:out (command! dir (vec cmd)))))

(defn sha256 [path]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" %) (.digest digest (fs/read-all-bytes path))))))

(defn verify-pin! [{:keys [baseline tree]}]
  (policy/ensure! (every? #(and (string? %) (re-matches #"[0-9a-f]{40}" %)) [baseline tree])
                  "Pin the full baseline commit and tree IDs" {:baseline baseline :tree tree})
  (let [git (fn [spec]
              (try
                (output root "git" "rev-parse" "--verify" spec)
                (catch Exception e
                  (throw (ex-info "Cannot read the pinned Blood commit. Check the checkout history."
                                  {:baseline baseline :cause (ex-data e)} e)))))]
    (policy/ensure! (and (= baseline (git (str baseline "^{commit}")))
                         (= tree (git (str baseline "^{tree}"))))
                    "Baseline tree does not match the pinned commit" {:baseline baseline :tree tree})))

(defn prepare! [tmp config]
  (verify-pin! config)
  (let [tar (str (fs/path tmp "baseline.tar"))
        base (fs/create-dirs (fs/path tmp "baseline"))
        candidate (fs/create-dirs (fs/path tmp "candidate"))]
    ;; No Git worktree, reused VM store, or modifications to the developer's checkout.
    (command! root ["git" "archive" "--format=tar" "-o" tar (str (:baseline config) ":" source)])
    (command! base ["tar" "-xf" tar])
    (doseq [file ["package.blood" "package.lock"]]
      (fs/copy (fs/path root source file) (fs/path candidate file)))
    (fs/copy-tree (fs/path root source "src") (fs/path candidate "src"))
    {:baseline base :candidate candidate}))

(defn build! [tmp role dir]
  (let [exe (str (fs/path dir "jolt"))
        db (str (fs/path tmp (str "store-" (name role))))]
    (println "Building" (name role) (str/join " " flags))
    (flush)
    (command! dir (into ["blood" "--db" db] (concat flags ["-o" exe])))
    {:bin exe :db db :dir dir}))

(def guard-tests
  ["jolt_comp_edit_chain_fusion_and_fallbacks"
   "jolt_edit_guard_relocates_original_closure_across_vms"
   "jolt_jbc1_reserves_narrow_keyword_slots_across_protos"
   "jolt_wave2_owned_inplace_vector_arraymap_hamt_and_alloc_reduction"
   "jolt_rt_core_vector_fold_filters_and_terminal_lookups"
   "jolt_rt_core_numeric_fold_rechecks_helper_roots_and_captures"
   "jolt_jit_asm_code_pool_stats_and_epochs"])

(defn test-paths! [{:keys [dir db]}]
  (let [cmd (into ["blood" "--db" db "--json" "test" "--release" "--timeout" "60"]
                  (mapcat #(vector "-k" %) guard-tests))
        result (json/parse-string (:out (command! dir cmd)) true)
        names (mapv #(last (str/split (:name %) #"\.")) (:choices result))]
    (policy/ensure! (and (:ok result) (:release result)
                         (= (count guard-tests) (:passed result) (:picked result))
                         (= (set names) (set guard-tests)))
                    "Incomplete release guard tests" {:expected guard-tests :actual names})
    (println "Release guard tests passed:" (count names))
    names))

(defn runtimes! [tmp config chez guards?]
  (let [dirs (prepare! tmp config)
        versions (update-vals dirs #(output % "blood" "--version"))
        compiler (:candidate versions)
        chez-bin (some-> (fs/which chez) fs/absolutize str)]
    (policy/ensure! (and (apply = (vals versions))
                         (= (:compiler config) (second (str/split compiler #"\s+"))))
                    "Blood compiler differs from the pin" {:versions versions :required (:compiler config)})
    (policy/ensure! chez-bin "Chez Jolt executable unavailable" {:chez chez})
    (let [version (output root chez-bin "--version")
          _ (policy/ensure! (and (str/includes? (str/lower-case version) "jolt")
                                 (not (str/includes? (str/lower-case version) "blood")))
                            "Expected a Chez Jolt installation" {:version version})
          base (build! tmp :baseline (:baseline dirs))
          candidate (build! tmp :candidate (:candidate dirs))
          bins {:baseline (:bin base) :candidate (:bin candidate) :chez chez-bin}]
      {:bins bins
       :metadata
       {:compiler compiler :flags flags :chez version :os (output root "uname" "-smr")
        :head (output root "git" "rev-parse" "HEAD")
        :changes (output root "git" "status" "--porcelain" "--"
                         (str source "/src") (str source "/package.blood") (str source "/package.lock"))
        :sha256 (update-vals bins sha256)
        :guard-tests (when guards? (test-paths! candidate))}})))
