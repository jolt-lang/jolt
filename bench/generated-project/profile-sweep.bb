#!/usr/bin/env bb
;; Head-to-head Blood Jolt vs. Chez Jolt benchmark sweep across calibrated
;; Colorado-hunt-code workload profiles.
;;
;; Measures per profile (alternating runtime order each round, oracle-verified):
;;   1. Cold compile + load (empty JOLT_CACHE_DIR, JOLT_AOT_CACHE=1) + Peak RSS
;;   2. Warm AOT-cached load (populated JOLT_CACHE_DIR) + Peak RSS
;;   3. Warm steady-state execution (ms/iter, full workers+pipelines)
;;   4. Standalone large-collection workload.pipelines (ms/iter)
;;   5. Optional --reload incremental AOT-cache invalidation tiers
;;
;; Usage:
;;   bb bench/generated-project/profile-sweep.bb [OPTIONS]
(ns generated-project.profile-sweep
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def kit (fs/parent (fs/absolutize *file*)))
(def repo-root (fs/parent (fs/parent kit)))
(load-file (str (fs/path kit "profiles.bb")))
(alias 'prof 'generated-project.profiles)

(def mac? (str/starts-with? (str/lower-case (System/getProperty "os.name")) "mac"))

(def default-presets
  ["calibrated"
   "macro-hater"
   "macro-maxxer"
   "data-vegan"
   "data-maxxer"
   "compute-maxxer"
   "biz-maxxer"
   "proto-maxxer"
   "defmethod-maxxer"
   "spa-penpot"
   "spa-reframe"
   "dsl-malli"
   "engine-datascript"
   "reload-storm"
   "jolt-fibers"
   "jolt-runtime-maxxer"])

(def usage
  "Usage: bb bench/generated-project/profile-sweep.bb [OPTIONS]
  --blood BIN          Blood Jolt executable (default $BLOOD_JOLT or target/blood-jolt/jolt)
  --chez BIN           Chez Jolt executable (default $CHEZ_JOLT or jolt on PATH)
  --lines N            Target nonblank code lines per preset (default 20k)
  --seed N             Generation seed (default 42)
  --runs N             Alternating rounds per preset (default 3)
  --warmup N           Warmup runs inside each cold process before timing (default 2)
  --iters N            Iterations per timed warm execution batch (default 10)
  --pipe-iters N       Iterations per standalone pipelines timing batch (default 5)
  --presets A,B,...    Comma-separated names or expanded for all 8 new presets (default: original 16)
  --codes C1,C2,...    Comma-separated custom hunt codes (e.g. M3D3,P3U3J2)
  --reload             Also benchmark incremental JOLT_AOT_CACHE reload tiers
  --timeout SEC        Per-process timeout in seconds (default 180)
  --target-ratio R     Ratio threshold for flagging gaps (default 1.25)
  --strict             Exit nonzero if any preset errors or mismatches oracle
  --keep-dir DIR       Keep generated projects under DIR instead of a temp dir
  --out FILE.md        Write Markdown report to FILE.md
  --edn FILE.edn       Write raw EDN report to FILE.edn
  --help               Show this help")

(defn resolve-binary [path-or-name label]
  ;; fs/which can return the input unchanged for a relative executable.
  ;; Child processes run from the generated project, not the caller's cwd.
  (or (some-> (fs/which path-or-name) fs/absolutize str)
      (when (fs/exists? path-or-name) (str (fs/absolutize path-or-name)))
      (throw (ex-info (str label " executable unavailable: " path-or-name) {:path path-or-name}))))

(defn parse-args [args]
  (let [def-blood (or (System/getenv "BLOOD_JOLT") (str (fs/path repo-root "target/blood-jolt/jolt")))
        def-chez (or (System/getenv "CHEZ_JOLT") "jolt")]
    (loop [[a & more] args
           opts {:blood def-blood :chez def-chez :lines "20k" :seed "42"
                 :runs 3 :warmup 2 :iters 10 :pipe-iters 5
                 :presets nil :codes [] :reload false :timeout 180
                 :target-ratio 1.25 :strict false}]
      (case a
        nil (assoc opts
                   :blood (resolve-binary (:blood opts) "Blood Jolt")
                   :chez (resolve-binary (:chez opts) "Chez Jolt"))
        "--help" {:help true}
        "--blood" (recur (rest more) (assoc opts :blood (first more)))
        "--chez" (recur (rest more) (assoc opts :chez (first more)))
        "--lines" (recur (rest more) (assoc opts :lines (first more)))
        "--seed" (recur (rest more) (assoc opts :seed (first more)))
        "--runs" (recur (rest more) (assoc opts :runs (parse-long (first more))))
        "--warmup" (recur (rest more) (assoc opts :warmup (parse-long (first more))))
        "--iters" (recur (rest more) (assoc opts :iters (parse-long (first more))))
        "--pipe-iters" (recur (rest more) (assoc opts :pipe-iters (parse-long (first more))))
        "--presets" (let [selection (first more)]
                      (recur (rest more) (assoc opts :presets
                                                (if (= selection "expanded")
                                                  prof/expanded-presets
                                                  (vec (remove str/blank? (str/split selection #",")))))))
        "--codes" (recur (rest more) (update opts :codes into (remove str/blank? (str/split (first more) #","))))
        "--reload" (recur more (assoc opts :reload true))
        "--timeout" (recur (rest more) (assoc opts :timeout (parse-long (first more))))
        "--target-ratio" (recur (rest more) (assoc opts :target-ratio (parse-double (first more))))
        "--strict" (recur more (assoc opts :strict true))
        "--keep-dir" (recur (rest more) (assoc opts :keep-dir (str (fs/absolutize (first more)))))
        "--out" (recur (rest more) (assoc opts :out (str (fs/absolutize (first more)))))
        "--edn" (recur (rest more) (assoc opts :edn (str (fs/absolutize (first more)))))
        (throw (ex-info (str "Unknown argument: " a "\n" usage) {:arg a}))))))

(defn parse-rss-mb [err]
  (if mac?
    (when-let [[_ b] (re-find #"(\d+)\s+maximum resident set size" err)]
      (/ (double (parse-long b)) 1048576.0))
    (when-let [[_ kb] (re-find #"Maximum resident set size \(kbytes\):\s+(\d+)" err)]
      (/ (double (parse-long kb)) 1024.0))))

(defn median [xs]
  (when (seq xs)
    (let [s (vec (sort xs)) n (count s)]
      (if (odd? n) (nth s (quot n 2))
          (/ (+ (nth s (dec (quot n 2))) (nth s (quot n 2))) 2.0)))))

(defn geomean [xs]
  (let [pos (filter #(and (number? %) (pos? %)) xs)]
    (when (seq pos)
      (Math/exp (/ (reduce + 0.0 (map #(Math/log (double %)) pos)) (count pos))))))

(defn run-session
  "Run one persistent measure.clj process with JOLT_AOT_CACHE=1, returning
  load-ms, rss-mb, and per-command results. Untimed probes can also request
  the runtime's boot counters on stderr."
  [dir binary cache-dir commands timeout-sec & [profile-boot?]]
  (let [cmd (if mac?
              ["/usr/bin/time" "-l" binary "run" "measure.clj" "42" "1"]
              ["/usr/bin/time" "-v" binary "run" "measure.clj" "42" "1"])
        builder (ProcessBuilder. ^java.util.List cmd)
        _ (.directory builder (fs/file dir))
        env (.environment builder)
        _ (.put env "JOLT_CACHE_DIR" (str cache-dir))
        _ (.put env "JOLT_AOT_CACHE" "1")
        _ (when profile-boot? (.put env "JOLT_PROFILE_BOOT" "1"))
        t0 (System/nanoTime)
        proc (.start builder)
        err-fut (future (slurp (.getErrorStream proc)))
        ;; /usr/bin/time is the parent. Stop its Jolt child on failure too,
        ;; before the caller restores sources or removes the cache.
        stop! (fn [] (when (.isAlive proc)
                       (process/destroy-tree {:proc proc})
                       (.destroyForcibly proc)))
        work-fut
        (future
          (try
            (with-open [out (io/reader (.getInputStream proc))
                        in (io/writer (.getOutputStream proc))]
              (let [ready (.readLine out)
                    t-ready (System/nanoTime)]
                (when-not (= "workload-ready" ready)
                  (throw (ex-info (str "Exited before workload-ready (got " (pr-str ready) ")") {})))
                (let [outputs
                      (vec
                       (for [{:keys [send expect]} commands]
                         (do
                           (.write in (str send "\n"))
                           (.flush in)
                           (let [line (.readLine out)
                                 parsed (when line (edn/read-string line))]
                             (when-not (and (vector? parsed) (= 2 (count parsed)))
                               (throw (ex-info (str "Bad response for " (pr-str send) ": " (pr-str line)) {})))
                             (let [[ans dt] parsed]
                               (when (and (some? expect) (not= expect ans))
                                 (throw (ex-info (str "Checksum mismatch on " send)
                                                 {:expected expect :actual ans})))
                               {:cmd send :answer ans :ms (/ dt 1e6)})))))]
                  (.close in)
                  (let [exit (.waitFor proc)
                        err @err-fut]
                    (if (zero? exit)
                      (cond-> {:ok true :load-ms (/ (- t-ready t0) 1e6)
                               :rss-mb (or (parse-rss-mb err) 0.0) :outputs outputs}
                        profile-boot? (assoc :stderr err))
                      {:ok false
                       :error (str "Exit " exit ": " (str/trim (subs err 0 (min 350 (count err)))))})))))
            (catch Exception e
              (stop!)
              (let [err (try (deref err-fut 2000 "") (catch Exception _ ""))]
                {:ok false
                 :error (str (ex-message e)
                             (when (seq (ex-data e)) (str " " (pr-str (ex-data e))))
                             (when-not (str/blank? err)
                               (str " | stderr: " (str/trim (subs err 0 (min 280 (count err)))))))}))))
        res (deref work-fut (* 1000 timeout-sec) ::timeout)]
    (if (= ::timeout res)
      (do (stop!) (.waitFor proc)
          {:ok false :error (str "Timed out after " timeout-sec "s")})
      res)))

(defn measure-one-runtime [dir binary opts oracle-exp cache-dir]
  (let [{:keys [warmup iters pipe-iters timeout profile-boot?]} opts
        {:keys [exp-1 exp-N exp-work exp-pipe]} oracle-exp
        cold-cmds (concat
                   (repeat warmup {:send "run 42 1" :expect exp-1})
                   [{:send "gc" :expect :ok}
                    {:send (str "run 42 " iters) :expect exp-N}
                    {:send (str "workers 42 " iters) :expect exp-work}
                    {:send (str "pipelines 42 " pipe-iters) :expect exp-pipe}])
        cold (run-session dir binary cache-dir cold-cmds timeout profile-boot?)]
    (if-not (:ok cold)
      {:ok false :stage :cold :error (:error cold)}
      (let [outs (:outputs cold)
            n-out (count outs)
            exec-total-ms (:ms (nth outs (- n-out 3)))
            work-total-ms (:ms (nth outs (- n-out 2)))
            pipe-total-ms (:ms (nth outs (- n-out 1)))
            warm (run-session dir binary cache-dir [{:send "run 42 1" :expect exp-1}] timeout profile-boot?)]
        (if-not (:ok warm)
          {:ok false :stage :warm-cache :error (:error warm)}
          (cond-> {:ok true
                   :cold-ms (:load-ms cold)
                   :cold-rss-mb (:rss-mb cold)
                   :warm-cache-ms (:load-ms warm)
                   :warm-rss-mb (:rss-mb warm)
                   :exec-iter-ms (/ exec-total-ms (double iters))
                   :work-iter-ms (/ work-total-ms (double iters))
                   :pipe-iter-ms (/ pipe-total-ms (double pipe-iters))}
            profile-boot? (assoc :boot {:cold (:stderr cold) :warm (:stderr warm)})))))))

(defn summarize-samples [samples]
  (let [fail (first (remove :ok samples))]
    (if fail
      {:ok false :stage (:stage fail) :error (:error fail)}
      {:ok true
       :cold-ms (median (map :cold-ms samples))
       :cold-rss-mb (median (map :cold-rss-mb samples))
       :warm-cache-ms (median (map :warm-cache-ms samples))
       :warm-rss-mb (median (map :warm-rss-mb samples))
       :exec-iter-ms (median (map :exec-iter-ms samples))
       :work-iter-ms (median (map :work-iter-ms samples))
       :pipe-iter-ms (median (map :pipe-iter-ms samples))})))

(defn ratio [b c]
  (when (and (number? b) (number? c) (pos? c))
    (/ (double b) (double c))))

(defn delete-tree-safe! [p]
  (loop [tries 8]
    (let [ok? (try (fs/delete-tree p) true
                   (catch Exception _ false))]
      (when (and (not ok?) (pos? tries) (fs/exists? p))
        (Thread/sleep 50)
        (recur (dec tries))))))

(defn reload-result [path steps {:keys [exit err]}]
  ;; The child writes partial results before exiting on a failed edit. A
  ;; crash during setup may leave no file. Keep either failure in the row.
  (let [summary (when (fs/exists? path) (edn/read-string (slurp path)))
        expected (frequencies (map :tier steps))
        problem (some (fn [runtime]
                        (let [{:keys [errors tiers]} (get-in summary [:runtimes runtime])]
                          (cond
                            (seq errors) (str runtime " " (pr-str (first errors)))
                            (not= expected (update-vals tiers :count))
                            (str runtime " returned incomplete reload tiers"))))
                      ["blood" "chez"])]
    (cond
      (nil? summary) {:error (str "No reload summary (exit " exit ") " (str/trim (or err "")))}
      problem (assoc summary :error problem)
      (not (zero? exit)) (assoc summary :error (str "Reload exit " exit " " (str/trim (or err ""))))
      :else summary)))

(defn passed? [{:keys [blood chez reload]}]
  (and (:ok blood) (:ok chez) (nil? (:error reload))))

(defn measure-profile [opts root {:keys [label preset code]}]
  (let [dir (fs/path root label)
        gen-args (cond-> ["bb" (str (fs/path kit "generate.bb")) (str dir)
                          "--seed" (:seed opts) "--lines" (:lines opts)]
                   preset (into ["--preset" preset])
                   code (into ["--code" code]))
        _ (process/check (apply process/sh gen-args))
        manifest (edn/read-string (slurp (fs/file dir "manifest.edn")))
        hunt-code (:hunt-code manifest)
        loc (:code-lines manifest)
        oracle-exp {:exp-1 (parse-long (str/trim (:out (process/check (process/sh {:dir (str dir)} "bb" "oracle.bb" "42" "1")))))
                    :exp-N (parse-long (str/trim (:out (process/check (process/sh {:dir (str dir)} "bb" "oracle.bb" "42" (str (:iters opts)))))))
                    :exp-work (parse-long (str/trim (:out (process/check (process/sh {:dir (str dir)} "bb" "oracle.bb" "--workers" "42" (str (:iters opts)))))))
                    :exp-pipe (parse-long (str/trim (:out (process/check (process/sh {:dir (str dir)} "bb" "oracle.bb" "--pipelines" "42" (str (:pipe-iters opts)))))))}
        blood-samples (atom [])
        chez-samples (atom [])]
    (dotimes [rd (:runs opts)]
      (let [order (if (even? rd) [:blood :chez] [:chez :blood])]
        (doseq [which order]
          (when (every? :ok (if (= which :blood) @blood-samples @chez-samples))
            (let [cdir (fs/create-temp-dir {:prefix (str "jolt-sweep-" (name which) "-")})]
              (try
                (let [bin (if (= which :blood) (:blood opts) (:chez opts))
                      res (measure-one-runtime (str dir) bin opts oracle-exp cdir)]
                  (swap! (if (= which :blood) blood-samples chez-samples) conj res))
                (finally
                  (delete-tree-safe! cdir))))))))
    (let [b (summarize-samples @blood-samples)
          c (summarize-samples @chez-samples)
          reload-res (when (and (:reload opts) (:ok b) (:ok c) (fs/exists? (fs/path dir "reload-plan.edn")))
                       (let [out-edn (str (fs/path dir "reload-summary.edn"))
                             r (process/sh {:dir (str dir)}
                                           "bb" "reload-bench.bb"
                                           "--blood" (:blood opts) "--chez" (:chez opts)
                                           "--rounds" "1" "--timeout" (str (:timeout opts))
                                           "--out" out-edn)]
                         (reload-result out-edn (:steps (edn/read-string (slurp (fs/file dir "reload-plan.edn")))) r)))]
      (when-not (:keep-dir opts)
        (delete-tree-safe! dir))
      {:label label
       :code hunt-code
       :loc loc
       :workers (:worker-namespaces manifest)
       :blood b
       :chez c
       :ratios (when (and (:ok b) (:ok c))
                 {:cold (ratio (:cold-ms b) (:cold-ms c))
                  :warm-cache (ratio (:warm-cache-ms b) (:warm-cache-ms c))
                  :exec-iter (ratio (:exec-iter-ms b) (:exec-iter-ms c))
                  :work-iter (ratio (:work-iter-ms b) (:work-iter-ms c))
                  :pipe-iter (ratio (:pipe-iter-ms b) (:pipe-iter-ms c))
                  :rss (ratio (:cold-rss-mb b) (:cold-rss-mb c))})
       :reload reload-res})))

(defn fmt-pair [b c r]
  (if (and b c r)
    (format "%.1f / %.1f (**%.2fx**)" b c r)
    "—"))

(defn render-markdown [opts rows]
  (let [sb (StringBuilder.)
        thr (:target-ratio opts)
        ok-rows (filter passed? rows)
        bad-rows (remove passed? rows)]
    (.append sb (format "# Jolt Blood vs. Chez Profile Sweep (%s LOC, seed %s, %d runs, %d iters)\n\n"
                        (:lines opts) (:seed opts) (:runs opts) (:iters opts)))
    (.append sb (format "- **Blood:** `%s`\n- **Chez:** `%s`\n- **Target ratio:** `<= %.2fx` (Blood / Chez; lower is better for Blood)\n\n"
                        (:blood opts) (:chez opts) thr))
    (.append sb "| Profile | Hunt Code | LOC | Cold Load B/C (ms) | Warm Cache B/C (ms) | Workers/iter B/C (ms) | Pipelines/iter B/C (ms) | Total Exec/iter B/C (ms) | Peak RSS B/C (MB) |\n")
    (.append sb "|---|---|---:|---:|---:|---:|---:|---:|---:|\n")
    (doseq [{:keys [label code loc blood chez ratios]} rows]
      (if (and (:ok blood) (:ok chez))
        (.append sb (format "| `%s` | `%s` | %,d | %s | %s | %s | %s | %s | %.1f / %.1f (%.2fx) |\n"
                            label code loc
                            (fmt-pair (:cold-ms blood) (:cold-ms chez) (:cold ratios))
                            (fmt-pair (:warm-cache-ms blood) (:warm-cache-ms chez) (:warm-cache ratios))
                            (fmt-pair (:work-iter-ms blood) (:work-iter-ms chez) (:work-iter ratios))
                            (fmt-pair (:pipe-iter-ms blood) (:pipe-iter-ms chez) (:pipe-iter ratios))
                            (fmt-pair (:exec-iter-ms blood) (:exec-iter-ms chez) (:exec-iter ratios))
                            (:cold-rss-mb blood) (:cold-rss-mb chez) (or (:rss ratios) 0.0)))
        (.append sb (format "| `%s` | `%s` | %,d | %s | — | — | — | — | — |\n"
                            label code loc
                            (str (when-not (:ok blood) (str "BLOOD FAIL (" (name (:stage blood)) ") "))
                                 (when-not (:ok chez) (str "CHEZ FAIL (" (name (:stage chez)) ")")))))))
    (when (seq ok-rows)
      (.append sb (format "\n**Geomean Blood/Chez (%d/%d passed):** cold **%.2fx** | warm-cache **%.2fx** | workers/iter **%.2fx** | pipelines/iter **%.2fx** | total exec/iter **%.2fx** | RSS **%.2fx**\n"
                          (count ok-rows) (count rows)
                          (or (geomean (map #(get-in % [:ratios :cold]) ok-rows)) 0.0)
                          (or (geomean (map #(get-in % [:ratios :warm-cache]) ok-rows)) 0.0)
                          (or (geomean (map #(get-in % [:ratios :work-iter]) ok-rows)) 0.0)
                          (or (geomean (map #(get-in % [:ratios :pipe-iter]) ok-rows)) 0.0)
                          (or (geomean (map #(get-in % [:ratios :exec-iter]) ok-rows)) 0.0)
                          (or (geomean (map #(get-in % [:ratios :rss]) ok-rows)) 0.0))))
    (let [gaps (sort-by (comp - :ratio)
                        (for [r ok-rows
                              [metric k] [["cold-load" :cold] ["warm-cache" :warm-cache]
                                          ["workers/iter" :work-iter] ["pipelines/iter" :pipe-iter]
                                          ["exec/iter" :exec-iter]]
                              :let [rv (get-in r [:ratios k])]
                              :when (and rv (> rv thr))]
                          {:label (:label r) :code (:code r) :metric metric :ratio rv}))]
      (when (seq gaps)
        (.append sb (format "\n## Ranked Gaps (> %.2fx Chez)\n\n" thr))
        (doseq [{:keys [label code metric ratio]} (take 25 gaps)]
          (.append sb (format "- **%.2fx** `%s` (`%s`) — %s\n" ratio label code metric)))))
    (when (seq bad-rows)
      (.append sb "\n## Failures & Checksum Mismatches\n\n")
      (doseq [{:keys [label code blood chez reload]} bad-rows]
        (when-let [error (:error reload)]
          (.append sb (format "- **RELOAD** `%s` (`%s`) %s\n" label code error)))
        (when-not (:ok blood)
          (.append sb (format "- **BLOOD** `%s` (`%s`) [%s]: %s\n" label code (name (:stage blood)) (:error blood))))
        (when-not (:ok chez)
          (.append sb (format "- **CHEZ** `%s` (`%s`) [%s]: %s\n" label code (name (:stage chez)) (:error chez))))))
    (when (some :reload rows)
      (.append sb "\n## Incremental AOT-Cache Reload Tiers (Blood / Chez median ms)\n\n")
      (.append sb "| Profile | Cold | Warm-0 | Leaf body | Mid body | Hub body | Macro edit |\n")
      (.append sb "|---|---:|---:|---:|---:|---:|---:|\n")
      (doseq [{:keys [label reload]} ok-rows :when reload]
        (let [br (get-in reload [:runtimes "blood"])
              cr (get-in reload [:runtimes "chez"])
              cell (fn [t]
                     (let [bm (get-in br [:tiers t :median-ms])
                           cm (get-in cr [:tiers t :median-ms])]
                       (if (and bm cm) (format "%.0f/%.0f (%.2fx)" bm cm (/ bm (max 0.1 cm))) "—")))]
          (.append sb (format "| `%s` | %.0f/%.0f | %.0f/%.0f | %s | %s | %s | %s |\n"
                              label (:cold-ms br) (:cold-ms cr) (:warm-noop-ms br) (:warm-noop-ms cr)
                              (cell :leaf-body) (cell :mid-body) (cell :hub-body) (cell :macro-edit))))))
    (str sb)))

(defn -main [args]
  (let [opts (parse-args args)]
    (when (:help opts) (println usage) (System/exit 0))
    (let [targets (concat
                   (when (or (:presets opts) (empty? (:codes opts)))
                     (for [p (or (:presets opts) default-presets)]
                       {:label p :preset p}))
                   (for [c (:codes opts)]
                     {:label c :code c}))
          root (if (:keep-dir opts)
                 (do (fs/create-dirs (:keep-dir opts)) (fs/path (:keep-dir opts)))
                 (fs/create-temp-dir {:prefix "jolt-profile-sweep-"}))]
      (println (format "Blood: %s\nChez:  %s\nSweeping %d profiles (%s LOC, seed %s, %d runs, %d iters)..."
                       (:blood opts) (:chez opts) (count targets) (:lines opts) (:seed opts) (:runs opts) (:iters opts)))
      (flush)
      (try
        (let [rows
              (vec
               (for [t targets]
                 (let [r (measure-profile opts root t)
                       {:keys [label code blood chez ratios]} r]
                   (if (and (:ok blood) (:ok chez))
                     (printf "%-20s %-16s  cold=%6.0f/%6.0fms (%4.2fx)  cache=%5.0f/%5.0fms (%4.2fx)  work=%5.2f/%5.2fms (%4.2fx)  pipe=%5.2f/%5.2fms (%4.2fx)  exec=%5.2f/%5.2fms (%4.2fx)\n"
                             label code
                             (:cold-ms blood) (:cold-ms chez) (:cold ratios)
                             (:warm-cache-ms blood) (:warm-cache-ms chez) (:warm-cache ratios)
                             (:work-iter-ms blood) (:work-iter-ms chez) (:work-iter ratios)
                             (:pipe-iter-ms blood) (:pipe-iter-ms chez) (:pipe-iter ratios)
                             (:exec-iter-ms blood) (:exec-iter-ms chez) (:exec-iter ratios))
                     (printf "%-20s %-16s  ERROR: %s%s\n"
                             label code
                             (if-not (:ok blood) (str "blood[" (name (:stage blood)) "]=" (:error blood) " ") "")
                             (if-not (:ok chez) (str "chez[" (name (:stage chez)) "]=" (:error chez)) "")))
                   (when-let [error (get-in r [:reload :error])]
                     (println label "reload failed" error))
                   (flush)
                   r)))
              md (render-markdown opts rows)]
          (println)
          (println md)
          (when-let [out (:out opts)]
            (fs/create-dirs (fs/parent (fs/absolutize out)))
            (spit out md)
            (println "Wrote Markdown:" out))
          (when-let [edn-out (:edn opts)]
            (fs/create-dirs (fs/parent (fs/absolutize edn-out)))
            (spit edn-out (pr-str {:opts (dissoc opts :presets :codes) :rows rows}))
            (println "Wrote EDN:" edn-out))
          (when (and (:strict opts) (not-every? passed? rows))
            (System/exit 1)))
        (finally
          (when-not (:keep-dir opts)
            (delete-tree-safe! root)))))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (-main *command-line-args*))
