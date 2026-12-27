#!/usr/bin/env bb
;; Differential test runner for Blood Jolt vs Chez Jolt oracle.
;;
;; Modes:
;;   --mode corpus  Run test/chez/corpus.edn in fast batches with per-case fallback
;;   --mode chez    Run test/chez/*.clj standalone test scripts
;;   --mode root    Run test/*_test.clj root test scripts
;;
;; Examples:
;;   bb experiments/blood-jolt/scripts/run_jolt_tests.bb --binary target/release/jolt --mode corpus --limit 25
;;   bb experiments/blood-jolt/scripts/run_jolt_tests.bb --binary target/blood-jolt/jolt --oracle target/release/jolt --mode corpus --portability common --limit 200
;;   bb experiments/blood-jolt/scripts/run_jolt_tests.bb --binary target/release/jolt --mode chez --filter jolt-scheme-test
;;   bb experiments/blood-jolt/scripts/run_jolt_tests.bb --binary target/release/jolt --mode root --filter cli_shim

(ns run-jolt-tests
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def repo-root
  (str (fs/normalize (fs/path (fs/parent *file*) ".." ".." ".."))))

(def ^:private usage-text
  (str/join
   "\n"
   ["Usage: bb experiments/blood-jolt/scripts/run_jolt_tests.bb [OPTIONS]"
    ""
    "Options:"
    "  --mode corpus|chez|root       Test suite mode (default: corpus)"
    "  --binary PATH                 Target Jolt binary (default: target/blood-jolt/jolt)"
    "  --oracle PATH                 Optional oracle binary for side-by-side comparison"
    "  --portability common|jvm|all  Corpus portability filter (default: all)"
    "  --suite SUBSTR                Corpus :suite substring filter (case-insensitive)"
    "  --filter SUBSTR               Case label/suite or filename substring filter"
    "  --timeout-ms N                Per-batch / per-file timeout in ms (default: 30000)"
    "  --batch-size N                Corpus batch size (default: 25)"
    "  --limit N                     Max number of cases/files to run"
    "  --include-blocking            Include known blocking corpus cases (e.g. promise undelivered)"
    "  --verbose, -v                 Print every passing case/file"
    "  --help, -h                    Show this help"]))

(defn- die! [msg]
  (binding [*out* *err*]
    (println "error:" msg))
  (System/exit 2))

(defn- parse-long-opt [flag val]
  (try
    (let [n (Long/parseLong val)]
      (when (neg? n)
        (die! (str flag " must be non-negative, got: " val)))
      n)
    (catch Exception _
      (die! (str flag " expects an integer, got: " val)))))

(defn- parse-args [args]
  (loop [args args
         opts {:mode "corpus"
               :binary "target/blood-jolt/jolt"
               :oracle nil
               :portability "all"
               :suite nil
               :filter nil
               :timeout-ms 30000
               :batch-size 25
               :limit nil
               :include-blocking false
               :verbose false}]
    (if (empty? args)
      opts
      (let [[flag & more] args]
        (case flag
          ("--help" "-h")
          (do (println usage-text) (System/exit 0))

          ("--verbose" "-v")
          (recur more (assoc opts :verbose true))

          "--include-blocking"
          (recur more (assoc opts :include-blocking true))

          "--mode"
          (do (when (empty? more) (die! "--mode requires an argument"))
              (let [v (first more)]
                (when-not (#{"corpus" "chez" "root"} v)
                  (die! (str "invalid --mode: " v " (expected corpus, chez, or root)")))
                (recur (rest more) (assoc opts :mode v))))

          "--binary"
          (do (when (empty? more) (die! "--binary requires a path"))
              (recur (rest more) (assoc opts :binary (first more))))

          "--oracle"
          (do (when (empty? more) (die! "--oracle requires a path"))
              (recur (rest more) (assoc opts :oracle (first more))))

          "--portability"
          (do (when (empty? more) (die! "--portability requires common|jvm|all"))
              (let [v (first more)]
                (when-not (#{"common" "jvm" "all"} v)
                  (die! (str "invalid --portability: " v " (expected common, jvm, or all)")))
                (recur (rest more) (assoc opts :portability v))))

          "--suite"
          (do (when (empty? more) (die! "--suite requires a substring"))
              (recur (rest more) (assoc opts :suite (first more))))

          "--filter"
          (do (when (empty? more) (die! "--filter requires a substring"))
              (recur (rest more) (assoc opts :filter (first more))))

          "--timeout-ms"
          (do (when (empty? more) (die! "--timeout-ms requires milliseconds"))
              (recur (rest more) (assoc opts :timeout-ms (parse-long-opt flag (first more)))))

          "--batch-size"
          (do (when (empty? more) (die! "--batch-size requires an integer"))
              (let [n (parse-long-opt flag (first more))]
                (when (zero? n) (die! "--batch-size must be >= 1"))
                (recur (rest more) (assoc opts :batch-size n))))

          "--limit"
          (do (when (empty? more) (die! "--limit requires an integer"))
              (recur (rest more) (assoc opts :limit (parse-long-opt flag (first more)))))

          (die! (str "unknown option: " flag)))))))

(defn- resolve-binary [path]
  (let [p1 (fs/path path)
        p2 (fs/path repo-root path)]
    (cond
      (fs/exists? p1) (str (fs/absolutize p1))
      (fs/exists? p2) (str (fs/absolutize p2))
      :else (die! (str "binary not found: " path " (checked " p1 " and " p2 ")")))))

(defn- run-process
  "Run `cmd` with a hard timeout in milliseconds. Returns a map with
  :timed-out?, :exit, :out, :err, :duration-ms."
  [cmd {:keys [dir timeout-ms env]}]
  (let [t0 (System/nanoTime)
        proc (p/process cmd (cond-> {:dir (or dir repo-root)
                                     :out :string
                                     :err :string}
                              env (assoc :extra-env env)))
        res (deref proc timeout-ms ::timeout)
        dur-ms (long (/ (- (System/nanoTime) t0) 1000000))]
    (if (= res ::timeout)
      (do
        (try (p/destroy-tree proc) (catch Exception _))
        {:timed-out? true
         :exit nil
         :out ""
         :err (str "Timed out after " timeout-ms "ms")
         :duration-ms dur-ms})
      {:timed-out? false
       :exit (:exit res)
       :out (or (:out res) "")
       :err (or (:err res) "")
       :duration-ms dur-ms})))

(defn- trim-snippet [s max-len]
  (let [clean (-> (or s "")
                  (str/replace #"\r?\n" " ")
                  (str/replace #"\s+" " ")
                  str/trim)]
    (if (> (count clean) max-len)
      (str (subs clean 0 max-len) "...")
      clean)))

;; ---------------------------------------------------------------------------
;; Corpus mode (test/chez/corpus.edn)
;; ---------------------------------------------------------------------------

(def ^:private blocking-corpus-labels
  #{"promise undelivered"})

(def ^:private sentinel-prefix "__JOLT_CASE__ ")

(def ^:private batch-harness-preamble
  "(defn- __jolt-eq? [a b]
  (or (= a b)
      (and (number? a) (number? b) (not (== a a)) (not (== b b)))))

(defn- __jolt-run-case [idx actual-src expected-src throws?]
  (let [res
        (try
          (let [ns-sym (symbol (str \"jolt-corpus-case-\" idx))
                eval-in (fn [src]
                          (binding [*ns* (create-ns ns-sym)]
                            (clojure.core/refer-clojure)
                            (clojure.core/load-string src)))]
            (if throws?
              (let [outcome (try
                              (with-out-str (eval-in actual-src))
                              :returned
                              (catch Throwable _ :threw))]
                (if (= outcome :threw)
                  {:idx idx :status :pass}
                  {:idx idx :status :fail :want \":throws\" :got \"returned without throwing\"}))
              (let [av-box (atom nil)
                    ev-box (atom nil)
                    _ (with-out-str (reset! av-box (eval-in actual-src)))
                    _ (with-out-str (reset! ev-box (eval-in expected-src)))
                    av @av-box
                    ev @ev-box]
                (if (__jolt-eq? av ev)
                  {:idx idx :status :pass}
                  {:idx idx :status :fail :want (pr-str ev) :got (pr-str av)}))))
          (catch Throwable e
            {:idx idx :status :error :msg (str (or (ex-message e) e))}))]
    (println (str \"__JOLT_CASE__ \" (pr-str res)))
    (flush)))
")

(defn- build-batch-script [cases]
  (let [sb (StringBuilder. batch-harness-preamble)]
    (doseq [{:keys [idx actual expected]} cases]
      (let [throws? (= expected :throws)
            exp-str (if throws? "" (str expected))]
        (.append sb (str "(__jolt-run-case " idx " "
                         (pr-str (str actual)) " "
                         (pr-str exp-str) " "
                         (if throws? "true" "false") ")\n"))))
    (.append sb "(try (shutdown-agents) (catch Throwable _))\n")
    (str sb)))

(defn- build-direct-isolated-script
  "Direct single-case script that does not depend on `load-string` (fallback when
  a minimal target binary cannot run the `load-string` batch harness)."
  [{:keys [idx actual expected]}]
  (let [throws? (= expected :throws)]
    (if throws?
      (str "(let [__res (try (do " actual "\n) {:idx " idx " :status :fail :want \":throws\" :got \"returned without throwing\"}"
           " (catch Throwable _ {:idx " idx " :status :pass}))]\n"
           "  (println (str \"__JOLT_CASE__ \" (pr-str __res))))\n"
           "(try (shutdown-agents) (catch Throwable _))\n")
      (str "(let [__res (try"
           " (let [__av (do " actual "\n)"
           "        __ev (do " expected "\n)]"
           "   (if (or (= __av __ev) (and (number? __av) (number? __ev) (not (== __av __av)) (not (== __ev __ev))))"
           "     {:idx " idx " :status :pass}"
           "     {:idx " idx " :status :fail :want (pr-str __ev) :got (pr-str __av)}))"
           " (catch Throwable __e {:idx " idx " :status :error :msg (str (or (ex-message __e) __e))}))]\n"
           "  (println (str \"__JOLT_CASE__ \" (pr-str __res))))\n"
           "(try (shutdown-agents) (catch Throwable _))\n"))))

(defn- parse-sentinel-lines [stdout]
  (reduce
   (fn [acc line]
     (if (str/starts-with? line sentinel-prefix)
       (try
         (let [m (edn/read-string (subs line (count sentinel-prefix)))]
           (if (and (map? m) (integer? (:idx m)))
             (assoc acc (:idx m) m)
             acc))
         (catch Exception _ acc))
       acc))
   {}
   (str/split-lines (or stdout ""))))

(defn- run-corpus-single-isolated [binary tmp-dir case-item timeout-ms use-direct?]
  (let [idx (:idx case-item)
        script-file (str (fs/path tmp-dir (str "case-" idx ".clj")))
        src (if use-direct?
              (build-direct-isolated-script case-item)
              (build-batch-script [case-item]))
        _ (spit script-file src)
        proc-res (run-process [binary script-file] {:timeout-ms timeout-ms})]
    (if (:timed-out? proc-res)
      {:idx idx :status :timeout :msg (:err proc-res) :duration-ms (:duration-ms proc-res)}
      (let [parsed (get (parse-sentinel-lines (:out proc-res)) idx)]
        (cond
          parsed
          (assoc parsed :duration-ms (:duration-ms proc-res))

          ;; For a :throws row, a compile-time/read-time failure that exits non-zero
          ;; in direct mode still raised an error as expected.
          (and use-direct? (= :throws (:expected case-item)) (not (zero? (:exit proc-res))))
          {:idx idx :status :pass :duration-ms (:duration-ms proc-res)}

          ;; If load-string harness failed to emit a sentinel line, retry once with direct mode.
          (not use-direct?)
          (run-corpus-single-isolated binary tmp-dir case-item timeout-ms true)

          :else
          {:idx idx
           :status :error
           :msg (let [detail (trim-snippet (str (:err proc-res) " " (:out proc-res)) 220)]
                  (str "exit=" (:exit proc-res)
                       (when (seq detail) (str " " detail))))
           :duration-ms (:duration-ms proc-res)})))))

(defn- run-corpus-for-binary [binary cases {:keys [timeout-ms batch-size]}]
  (let [tmp-dir (fs/create-temp-dir {:prefix "jolt-corpus-runner-"})
        single-timeout (min timeout-ms 15000)]
    (try
      (let [results (atom {})
            batches (partition-all batch-size cases)]
        (doseq [[b-idx batch] (map-indexed vector batches)]
          (let [batch-vec (vec batch)
                batch-file (str (fs/path tmp-dir (str "batch-" b-idx ".clj")))
                _ (spit batch-file (build-batch-script batch-vec))
                proc-res (run-process [binary batch-file] {:timeout-ms timeout-ms})
                parsed (if (:timed-out? proc-res)
                         {}
                         (parse-sentinel-lines (:out proc-res)))
                batch-clean? (and (not (:timed-out? proc-res))
                                  (zero? (:exit proc-res))
                                  (= (count parsed) (count batch-vec)))
                ;; If the batch failed without emitting ANY sentinel lines, prefer direct
                ;; single-case scripts on fallback (handles minimal binaries without load-string).
                use-direct? (and (not (:timed-out? proc-res))
                                 (empty? parsed))]
            (doseq [c batch-vec]
              (let [idx (:idx c)
                    r (get parsed idx)]
                (if (and batch-clean? (= :pass (:status r)))
                  (swap! results assoc idx r)
                  ;; Re-run any missing or non-passing case in full process isolation
                  ;; so cross-case state or a sibling crash never produces a false failure.
                  (let [iso (run-corpus-single-isolated binary tmp-dir c single-timeout use-direct?)]
                    (swap! results assoc idx iso)))))))
        @results)
      (finally
        (try (fs/delete-tree tmp-dir) (catch Exception _))))))

(defn- load-corpus-cases [{:keys [portability suite filter limit include-blocking]}]
  (let [corpus-path (str (fs/path repo-root "test" "chez" "corpus.edn"))
        raw (edn/read-string (slurp corpus-path))
        suite-lc (some-> suite str/lower-case)
        filter-lc (some-> filter str/lower-case)
        indexed (map-indexed (fn [i row] (assoc row :idx i)) raw)
        skipped-blocking (atom 0)
        filtered
        (for [row indexed
              :let [p (:portability row)
                    s (or (:suite row) "")
                    l (or (:label row) "")
                    port-ok? (case portability
                               "all" true
                               "common" (= p :common)
                               "jvm" (= p :jvm))
                    suite-ok? (or (nil? suite-lc)
                                  (str/includes? (str/lower-case s) suite-lc))
                    filter-ok? (or (nil? filter-lc)
                                   (str/includes? (str/lower-case s) filter-lc)
                                   (str/includes? (str/lower-case l) filter-lc))]
              :when (and port-ok? suite-ok? filter-ok?)
              :when (if (and (not include-blocking) (blocking-corpus-labels l))
                      (do (swap! skipped-blocking inc) false)
                      true)]
          row)
        selected (if limit (vec (take limit filtered)) (vec filtered))]
    {:cases selected
     :total-corpus (count raw)
     :skipped-blocking @skipped-blocking}))

(defn- tally-statuses [cases result-map]
  (reduce
   (fn [acc {:keys [idx]}]
     (let [st (or (:status (get result-map idx)) :error)]
       (update acc st (fnil inc 0))))
   {:pass 0 :fail 0 :error 0 :timeout 0}
   cases))

(defn- run-corpus-mode [opts]
  (let [target-bin (resolve-binary (:binary opts))
        oracle-bin (some-> (:oracle opts) resolve-binary)
        {:keys [cases skipped-blocking]} (load-corpus-cases opts)
        t0 (System/nanoTime)]
    (when (empty? cases)
      (println "No corpus cases matched filters.")
      (System/exit 0))
    (println (format "Running %d corpus case(s) [portability=%s%s%s] with %s%s"
                     (count cases)
                     (:portability opts)
                     (if (:suite opts) (str " suite=" (:suite opts)) "")
                     (if (:filter opts) (str " filter=" (:filter opts)) "")
                     target-bin
                     (if oracle-bin (str " vs oracle " oracle-bin) "")))
    (let [target-res (run-corpus-for-binary target-bin cases opts)
          oracle-res (when oracle-bin (run-corpus-for-binary oracle-bin cases opts))
          elapsed-s (/ (- (System/nanoTime) t0) 1e9)
          counts (tally-statuses cases target-res)
          oracle-counts (when oracle-res (tally-statuses cases oracle-res))
          failures (filter #(not= :pass (:status (get target-res (:idx %)))) cases)
          divergences (when oracle-res
                        (filter (fn [{:keys [idx]}]
                                  (not= (:status (get target-res idx))
                                        (:status (get oracle-res idx))))
                                cases))]
      (when (:verbose opts)
        (doseq [{:keys [idx suite label]} cases]
          (let [r (get target-res idx)
                or-r (when oracle-res (get oracle-res idx))]
            (println (format "  %-7s #%d [%s] %s%s"
                             (str/upper-case (name (:status r)))
                             idx suite label
                             (if or-r (str " (oracle=" (str/upper-case (name (:status or-r))) ")") ""))))))
      (when (seq failures)
        (println "\nFailing / error / timeout cases:")
        (doseq [{:keys [idx suite label actual expected]} (take 50 failures)]
          (let [r (get target-res idx)
                or-r (when oracle-res (get oracle-res idx))]
            (println (format "  [%s] #%d %s :: %s%s"
                             (str/upper-case (name (:status r)))
                             idx suite label
                             (if or-r (str "  (oracle=" (str/upper-case (name (:status or-r))) ")") "")))
            (case (:status r)
              :fail (do (println "    want:" (trim-snippet (:want r) 180))
                        (println "    got: " (trim-snippet (:got r) 180)))
              :error (println "    err: " (trim-snippet (:msg r) 220))
              :timeout (println "    msg: " (:msg r))
              nil)
            (println "    expr:" (trim-snippet (str actual) 180))
            (when (= expected :throws)
              (println "    expected: :throws"))))
        (when (> (count failures) 50)
          (println (format "  ... and %d more failure(s)" (- (count failures) 50)))))
      (println (format "\nCORPUS SUMMARY (%.2fs): PASS=%d FAIL=%d ERROR=%d TIMEOUT=%d TOTAL=%d%s"
                       elapsed-s
                       (:pass counts) (:fail counts) (:error counts) (:timeout counts)
                       (count cases)
                       (if (pos? skipped-blocking) (str " SKIP=" skipped-blocking) "")))
      (when oracle-counts
        (println (format "ORACLE SUMMARY:       PASS=%d FAIL=%d ERROR=%d TIMEOUT=%d | DIVERGENCES=%d"
                         (:pass oracle-counts) (:fail oracle-counts)
                         (:error oracle-counts) (:timeout oracle-counts)
                         (count divergences))))
      (System/exit (if (zero? (+ (:fail counts) (:error counts) (:timeout counts))) 0 1)))))

;; ---------------------------------------------------------------------------
;; File-based modes: --mode chez (test/chez/*.clj) and --mode root (test/*_test.clj)
;; ---------------------------------------------------------------------------

(defn- detect-ok-markers
  "Extract literal `... OK` pass sentinels printed by a test script, if any."
  [file-path]
  (let [src (slurp file-path)
        matches (re-seq #"\"([A-Z0-9][A-Z0-9 _-]*\bOK)\"" src)]
    (vec (distinct (map second matches)))))

(defn- has-fail-marker? [output]
  (boolean
   (or (re-find #"(?m)^\s*FAIL\b" output)
       (re-find #"(?m)\bFAILED\b" output)
       (re-find #"(?m)\bFAILURE\b" output)
       (re-find #"(?m)\d+\s+failure\(s\)" output))))

(defn- evaluate-script-result [file-path proc-res]
  (if (:timed-out? proc-res)
    {:status :timeout
     :exit nil
     :duration-ms (:duration-ms proc-res)
     :detail (:err proc-res)}
    (let [exit (:exit proc-res)
          out (:out proc-res)
          err (:err proc-res)
          combined (str out "\n" err)
          ok-markers (detect-ok-markers file-path)
          matched-ok (some #(str/includes? out %) ok-markers)
          explicit-fail? (has-fail-marker? out)]
      (cond
        (not (zero? exit))
        {:status :error
         :exit exit
         :duration-ms (:duration-ms proc-res)
         :detail (trim-snippet (if (seq err) err out) 220)}

        ;; If the script defines explicit "... OK" sentinels, require one of them in stdout.
        (and (seq ok-markers) (not matched-ok))
        {:status :fail
         :exit exit
         :duration-ms (:duration-ms proc-res)
         :detail (str "missing pass marker " (pr-str ok-markers)
                      "; output: " (trim-snippet combined 180))}

        ;; Otherwise if no OK marker was expected, fail on explicit FAIL/FAILED markers.
        (and (empty? ok-markers) explicit-fail?)
        {:status :fail
         :exit exit
         :duration-ms (:duration-ms proc-res)
         :detail (str "failure marker in output: " (trim-snippet out 180))}

        :else
        {:status :pass
         :exit exit
         :duration-ms (:duration-ms proc-res)
         :marker (or matched-ok (when (zero? exit) "exit=0"))}))))

(defn- discover-script-files [mode {:keys [filter limit]}]
  (let [files (case mode
                "chez" (->> (fs/glob (fs/path repo-root "test" "chez") "*.clj")
                            (map str)
                            sort)
                "root" (->> (fs/glob (fs/path repo-root "test") "*_test.clj")
                            (map str)
                            sort))
        filter-lc (some-> filter str/lower-case)
        matched (if filter-lc
                  (clojure.core/filter
                   #(str/includes? (str/lower-case (str (fs/relativize repo-root %))) filter-lc)
                   files)
                  files)]
    (if limit
      (vec (take limit matched))
      (vec matched))))

(defn- run-script-file [binary file-path timeout-ms]
  ;; Pass bare script path so both Chez Jolt (`jolt FILE`) and Blood Jolt (`jolt FILE`)
  ;; execute it uniformly.
  (let [rel (str (fs/relativize repo-root file-path))
        proc-res (run-process [binary rel]
                              {:dir repo-root
                               :timeout-ms timeout-ms
                               :env {"JOLT_NO_USER_DEPS" "1"}})]
    (evaluate-script-result file-path proc-res)))

(defn- run-files-mode [mode opts]
  (let [target-bin (resolve-binary (:binary opts))
        oracle-bin (some-> (:oracle opts) resolve-binary)
        files (discover-script-files mode opts)
        t0 (System/nanoTime)]
    (when (empty? files)
      (println (str "No " mode " test files matched filters."))
      (System/exit 0))
    (println (format "Running %d %s test file(s) with %s%s"
                     (count files) mode target-bin
                     (if oracle-bin (str " vs oracle " oracle-bin) "")))
    (let [counts (atom {:pass 0 :fail 0 :error 0 :timeout 0})
          oracle-counts (atom {:pass 0 :fail 0 :error 0 :timeout 0})
          divergences (atom 0)
          failures (atom [])]
      (doseq [f files]
        (let [rel (str (fs/relativize repo-root f))
              t-res (run-script-file target-bin f (:timeout-ms opts))
              o-res (when oracle-bin (run-script-file oracle-bin f (:timeout-ms opts)))
              t-st (:status t-res)
              o-st (:status o-res)
              diff? (and o-res (or (not= t-st o-st) (not= (:exit t-res) (:exit o-res))))]
          (swap! counts update t-st (fnil inc 0))
          (when o-res
            (swap! oracle-counts update o-st (fnil inc 0))
            (when diff? (swap! divergences inc)))
          (when (or (not= :pass t-st) diff? (:verbose opts))
            (println (format "  %-7s %-45s %5dms%s%s"
                             (str/upper-case (name t-st))
                             rel
                             (:duration-ms t-res)
                             (if o-res
                               (format "  [oracle=%-7s %dms%s]"
                                       (str/upper-case (name o-st))
                                       (:duration-ms o-res)
                                       (if diff? " DIFF" ""))
                               "")
                             (if (and (not= :pass t-st) (:detail t-res))
                               (str "\n          " (:detail t-res))
                               ""))))
          (when (not= :pass t-st)
            (swap! failures conj {:file rel :target t-res :oracle o-res}))))
      (let [elapsed-s (/ (- (System/nanoTime) t0) 1e9)
            c @counts
            oc @oracle-counts]
        (println (format "\n%s SUMMARY (%.2fs): PASS=%d FAIL=%d ERROR=%d TIMEOUT=%d TOTAL=%d"
                         (str/upper-case mode)
                         elapsed-s
                         (:pass c) (:fail c) (:error c) (:timeout c)
                         (count files)))
        (when oracle-bin
          (println (format "ORACLE SUMMARY:     PASS=%d FAIL=%d ERROR=%d TIMEOUT=%d | DIVERGENCES=%d"
                           (:pass oc) (:fail oc) (:error oc) (:timeout oc) @divergences)))
        (System/exit (if (zero? (+ (:fail c) (:error c) (:timeout c))) 0 1))))))

;; ---------------------------------------------------------------------------
;; Main
;; ---------------------------------------------------------------------------

(let [opts (parse-args *command-line-args*)]
  (case (:mode opts)
    "corpus" (run-corpus-mode opts)
    "chez"   (run-files-mode "chez" opts)
    "root"   (run-files-mode "root" opts)))
