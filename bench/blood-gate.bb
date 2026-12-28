#!/usr/bin/env bb
;; See blood-gate/README.md for the measurement and promotion procedure.
(ns blood-gate
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def bench (fs/parent (fs/absolutize *file*)))
(doseq [script ["chez-gaps" "generated-project/profile-sweep"
                "generated-project/reload-bench" "generated-project/oracle"
                "blood-gate/policy" "blood-gate/runtime" "blood-gate/micro" "blood-gate/projects"]]
  (load-file (str (fs/path bench (str script ".bb")))))
(alias 'sweep 'generated-project.profile-sweep)
(alias 'policy 'blood-gate.policy)
(alias 'runtime 'blood-gate.runtime)
(alias 'micro 'blood-gate.micro)
(alias 'projects 'blood-gate.projects)

(def usage
  "Usage: bb bench/blood-gate.bb quick|full|stress [options]
  quick   44 cases and representative 20k profiles
  full    44 cases, all 16 profiles at 20k, 10k reloads and watch stream
  stress  all profiles, reloads and streams at 50k/seed 7 and 200k/seed 13

  --suite micro|profile|reload|watch|guards
  --case NAME          one case or cli|warm|gaps (implies --suite micro)
  --presets A,B,...    focus on named generated projects
  --lines SIZE         restrict the plan to one of its sizes, e.g. 200k
  --seed N             override project generation seed
  --chez BIN           installed Chez Jolt (default $CHEZ_JOLT or jolt)
  --out FILE.edn       raw samples, ratios, counters and verdict
  --list               show the selected workloads without building
  --help               show this help")

(def quick-presets
  ["calibrated" "macro-hater" "biz-maxxer" "defmethod-maxxer" "spa-reframe"
   "engine-datascript" "jolt-runtime-maxxer"])
(def reload-presets ["calibrated" "macro-maxxer" "reload-storm"])

(defn options [[mode & args]]
  (policy/ensure! (#{"quick" "full" "stress"} mode) usage {:mode mode})
  (loop [[a v & more :as remaining] args opts {:mode mode}]
    (cond
      (nil? a) opts
      (= "--list" a) (recur (rest remaining) (assoc opts :list true))
      :else
      (do
        (policy/ensure! (and (#{"--suite" "--case" "--presets" "--lines" "--seed" "--chez" "--out"} a)
                             (not (str/blank? v)) (not (str/starts-with? v "--")))
                        "Unknown option or missing value" {:option a})
        (let [k (keyword (subs a 2))
              value (case k :seed (parse-long v) :presets (str/split v #"," -1) v)]
          (policy/ensure! (and (some? value) (not (contains? opts k)))
                          "Invalid or repeated option" {:option a :value v})
          (recur more (assoc opts k value)))))))

(defn workloads [mode]
  (let [profiles (fn [lines seed presets tasks]
                   (for [p presets] {:preset p :lines lines :seed seed :tasks tasks}))]
    (case mode
      "quick" (profiles "20k" 42 quick-presets #{:guards :profile})
      "full" (concat (profiles "20k" 42 sweep/default-presets #{:guards :profile})
                     (profiles "10k" 42 reload-presets #{:guards :profile :reload})
                     (profiles "10k" 42 ["watch-chaos"] #{:watch}))
      "stress" (for [[lines seed watch] [["50k" 7 "macro-hater"] ["200k" 13 "biz-maxxer"]]
                     p sweep/default-presets]
                 {:preset p :lines lines :seed seed
                  :tasks (cond-> #{:guards :profile}
                           (some #{p} reload-presets) (conj :reload)
                           (= watch p) (conj :watch))}))))

(defn plan [{:keys [mode suite presets lines seed] :as opts} config]
  (let [focus? (or presets lines seed)
        micro? (or (:case opts) (= "micro" suite)
                   (and (nil? suite) (not focus?) (not= mode "stress")))
        suite (some-> suite keyword)
        cases (micro/selected (:checksums config) (:case opts))
        projects
        (when-not (or (:case opts) (= suite :micro))
          (for [spec (workloads mode)
                :let [p (:preset spec) size (:lines spec) s (or seed (:seed spec))]
                :when (and (or (nil? suite) ((:tasks spec) suite))
                           (or (nil? lines) (= lines size))
                           (or (nil? presets) (some #{p} presets)))]
            (assoc spec :seed s :id (str size "/" s "/" p)
                   :tasks (case suite nil (:tasks spec) :profile #{:profile :guards} #{suite}))))]
    (policy/ensure! (and (= 16 (count (distinct sweep/default-presets)))
                         (or (nil? suite) (#{:micro :profile :watch :reload :guards} suite))
                         (not (and micro? focus?))
                         (not (and (:case opts) suite (not= suite :micro)))
                         (or micro? (seq projects))
                         (or (nil? presets) (and (apply distinct? presets)
                                                (= (set presets) (set (map :preset projects))))))
                    "Empty, conflicting or unknown workload selection" opts)
    {:micro (when micro? cases) :projects (vec projects)}))

(defn print-row! [{:keys [id initial recheck status acceptance]}]
  (let [ratios (fn [s] (str/join "  " (for [[ref r] (:ratios s)]
                                        (format "%s %.4fx" (name ref) r))))]
    (printf "%-8s %-52s %s%s%s\n" (str/upper-case (name status)) id
            (ratios initial) (if recheck (str "  ->  " (ratios recheck)) "")
            (if acceptance (str "  " (:reason acceptance)) ""))))

(defn validate-coverage! [{:keys [micro projects]} groups counters]
  (let [expected (for [{:keys [id tasks]} projects task tasks :when (not= task :guards)]
                   (str (name task) "/" id))
        expected-counters (for [{:keys [id tasks]} projects :when (tasks :guards)] id)
        expected-cases (for [[group names] micro label names] (str "micro/" (name group) "/" label))
        micro? #(str/starts-with? (:id %) "micro/")]
    (doseq [[kind want got]
            [[:cases expected-cases (map :id (mapcat :rows (filter micro? groups)))]
             [:projects expected (map :id (remove micro? groups))]
             [:counters expected-counters (keys counters)]]]
      (policy/ensure! (= (frequencies want) (frequencies got)) "Incomplete gate run"
                      {:kind kind :expected (vec want) :actual (vec got)}))))

(defn run-plan! [ctx {:keys [micro projects] :as plan} record!]
  (let [accept (policy/exceptions ctx)
        groups (atom [])
        counters (atom {})
        submit! (fn [{:keys [project steps] :as job}]
                  (if-let [stats (:counters job)]
                    (swap! counters assoc (:id project) {:project project :samples stats})
                    (let [group (cond-> (policy/evaluate! job accept (count @groups))
                                  project (assoc :project project)
                                  steps (assoc :steps steps))]
                      (doseq [row (:rows group)] (print-row! row))
                      (flush)
                      (swap! groups conj group)))
                  (record! {:groups @groups :counters @counters}))]
    (when micro (micro/run-suite! ctx micro submit!))
    (doseq [spec projects] (projects/run-project! ctx spec submit!))
    (validate-coverage! plan @groups @counters)
    (let [rows (mapcat :rows @groups)
          counts (frequencies (map :status rows))
          status (if (:fail counts) :fail :pass)]
      (println "Gate" (name status) "-" (count rows) "rows" counts "-" (count @counters) "counter probes")
      (record! {:status status :counts counts})
      (if (= :pass status) 0 1))))

(defn save! [file report]
  ;; A long sweep may be inspected while running. Never expose half an EDN
  ;; record or leave a previous pass in place if setup or a later row fails.
  (let [tmp (fs/create-temp-file {:dir (fs/parent file) :prefix "gate-"})]
    (try
      (spit (str tmp) (pr-str report))
      (fs/move tmp file {:replace-existing true :atomic-move true})
      (finally (fs/delete-if-exists tmp)))))

(defn execute! [{:keys [mode out chez]} config plan]
  (let [file (fs/absolutize (or out (fs/path runtime/root "target/blood-jolt/gate" (str mode ".edn"))))
        report (atom {:status :running :mode mode :config config :plan plan
                      :budgets policy/budgets :chez-limit policy/chez-limit :settings projects/opts})
        record! (fn [data] (save! file (swap! report merge data)))]
    (policy/ensure! (not (fs/directory? file)) "Report path is a directory" {:path (str file)})
    (fs/create-dirs (fs/parent file))
    (println "Blood baseline" (:baseline config))
    (println "Report" (str file))
    (record! {})
    (try
      (fs/with-temp-dir [tmp {:prefix "blood-gate-"}]
        (let [guards? (some #((:tasks %) :guards) (:projects plan))
              {:keys [bins metadata]} (runtime/runtimes! tmp config (or chez (System/getenv "CHEZ_JOLT") "jolt") guards?)]
          (record! {:build metadata})
          (run-plan! (assoc config :bins bins :tmp tmp) plan record!)))
      (catch Exception e
        (record! {:status :error :error (ex-message e) :details (pr-str (ex-data e))})
        (throw e)))))

(defn exclusive-run! [opts config plan]
  ;; A file lock is released even on interruption. Prevent two local gates
  ;; from benchmarking one another's builds or overwriting the same report.
  (let [path (fs/path (System/getProperty "java.io.tmpdir")
                      (str "blood-gate-" (System/getProperty "user.name") ".lock"))]
    (with-open [channel (java.nio.channels.FileChannel/open
                         path (into-array java.nio.file.OpenOption
                                          [java.nio.file.StandardOpenOption/CREATE
                                           java.nio.file.StandardOpenOption/WRITE]))]
      (policy/ensure! (.tryLock channel) "Another Blood gate is running" {})
      (execute! opts config plan))))

(defn -main [args]
  (try
    (if (some #{"--help"} args)
      (do (println usage) 0)
      (let [opts (options args)
            config (edn/read-string (slurp (fs/file runtime/root "ci/blood-gate.edn")))
            plan (plan opts config)]
        (policy/exceptions config)
        (if (:list opts)
          (do (doseq [[g cases] (:micro plan)] (println (name g) (str/join ", " cases)))
              (doseq [{:keys [id tasks]} (:projects plan)] (println id (sort tasks)))
              0)
          (exclusive-run! opts config plan))))
    (catch Exception e
      (binding [*out* *err*] (println "Gate error:" (ex-message e) (pr-str (ex-data e))))
      2)))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  ;; The generated-project sessions use ProcessBuilder and inherit this
  ;; environment. Clear local runtime overrides once, for every suite.
  (let [overrides ["JOLT_NO_JIT" "JOLT_PROFILE_BOOT" "JOLT_CORE_IMAGE"
                   "JOLT_CACHE_DIR" "JOLT_AOT_CACHE" "JOLT_PWD" "JOLT_TRACE"]]
    (when (some #(System/getenv %) overrides)
      (process/exec {:env (apply dissoc (into {} (System/getenv)) overrides)
                     :cmd (into [(str (fs/which "bb")) *file*] *command-line-args*)})))
  (System/exit (-main *command-line-args*)))
