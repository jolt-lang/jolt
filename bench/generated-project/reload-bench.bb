#!/usr/bin/env bb
;; Replay a generated project's reload-plan.edn or watch-stream.edn against
;; Blood Jolt and/or Chez Jolt to benchmark incremental JOLT_AOT_CACHE=1
;; invalidation across leaf, mid, hub, macro, protocol, defmethod, const-table,
;; and pipeline edits. Restores every edited file & mtime on exit or interrupt.
;;
;; Usage:
;;   bb reload-bench.bb [PROJECT-DIR] [--blood BIN] [--chez BIN] [OPTIONS]
(ns generated-project.reload-bench
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.time Instant]))

(def usage
  "Usage: bb reload-bench.bb [PROJECT-DIR] [OPTIONS]
  --blood BINARY      Path to Blood Jolt binary
  --chez BINARY       Path to Chez Jolt binary
  --rounds N          Repetitions of reload-plan.edn (default 1)
  --watch-stream      Replay watch-stream.edn semantic edits + oracle checksum checks
  --timeout SEC       Per-invocation timeout in seconds (default 120)
  --out FILE          Write EDN summary to FILE
  --help              Show this help")

(defn parse-args [args]
  (loop [[a & more] args
         opts {:dir (str (fs/parent (fs/absolutize *file*)))
               :blood nil :chez nil :rounds 1 :watch-stream false :timeout 120 :out nil}]
    (cond
      (nil? a)
      (do
        (when-not (or (:blood opts) (:chez opts))
          (throw (ex-info (str "Provide at least one of --blood or --chez\n" usage) {})))
        opts)
      (= a "--help") {:help true}
      (= a "--watch-stream") (recur more (assoc opts :watch-stream true))
      (= a "--blood") (recur (rest more) (assoc opts :blood (str (fs/absolutize (first more)))))
      (= a "--chez") (recur (rest more) (assoc opts :chez (let [v (first more)]
                                                            (or (some-> (fs/which v) fs/absolutize str)
                                                                (str (fs/absolutize v))))))
      (= a "--rounds") (recur (rest more) (assoc opts :rounds (parse-long (first more))))
      (= a "--timeout") (recur (rest more) (assoc opts :timeout (parse-long (first more))))
      (= a "--out") (recur (rest more) (assoc opts :out (str (fs/absolutize (first more)))))
      (str/starts-with? a "-") (throw (ex-info (str "Unknown option: " a "\n" usage) {}))
      :else (recur more (assoc opts :dir (str (fs/absolutize a)))))))

(def mac? (str/includes? (System/getProperty "os.name") "Mac"))

(defn parse-rss-mb [err]
  (if mac?
    (when-let [[_ b] (re-find #"(\d+)\s+maximum resident set size" err)]
      (/ (double (parse-long b)) 1048576.0))
    (when-let [[_ kb] (re-find #"Maximum resident set size \(kbytes\):\s+(\d+)" err)]
      (/ (double (parse-long kb)) 1024.0))))

(defn expected-reader-error?
  "The generated broken form ends inside an unclosed parameter vector.
  A timeout, failed checksum, or crashed runtime is never a successful edit."
  [{:keys [exit-before-ready error]}]
  (and (= 1 exit-before-ready)
       (boolean (re-find #"(?i)\b(?:read/eof|EOF while reading|unexpected end of (?:input|file))\b"
                         (or error "")))))

(defn run-load-and-verify
  "Launch Jolt in measure.clj mode with JOLT_AOT_CACHE=1, measure wall time
  through workload-ready, run each [input iters] check (verifying against
  expected-map if provided), and return {:load-ms :rss-mb :results :ok :error}."
  [dir binary cache-dir checks timeout-sec]
  (let [cmd (if mac?
              ["/usr/bin/time" "-l" binary "run" "measure.clj" "42" "1"]
              ["/usr/bin/time" "-v" binary "run" "measure.clj" "42" "1"])
        builder (ProcessBuilder. ^java.util.List cmd)
        _ (.directory builder (fs/file dir))
        env (.environment builder)
        _ (.put env "JOLT_CACHE_DIR" (str cache-dir))
        _ (.put env "JOLT_AOT_CACHE" "1")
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
                  (throw (ex-info (str "Exited before workload-ready (got " (pr-str ready) ")")
                                  (cond-> {:ready ready}
                                    (nil? ready) (assoc :exit-before-ready (.waitFor proc))))))
                (let [res (into {}
                                (for [[inp iters exp] checks]
                                  (do
                                    (.write in (str "run " inp " " iters "\n"))
                                    (.flush in)
                                    (let [line (.readLine out)
                                          parsed (when line (edn/read-string line))]
                                      (when-not (and (vector? parsed) (= 2 (count parsed)))
                                        (throw (ex-info (str "Unexpected output: " (pr-str line)) {})))
                                      (let [[ans dt] parsed]
                                        (when (and (some? exp) (not= exp ans))
                                          (throw (ex-info "Checksum mismatch"
                                                          {:input [inp iters] :expected exp :actual ans})))
                                        [(str inp "," iters) {:answer ans :exec-ms (/ dt 1e6)}])))))]
                  (.close in)
                  (let [exit (.waitFor proc)
                        err @err-fut]
                    (if (zero? exit)
                      {:ok true
                       :load-ms (/ (- t-ready t0) 1e6)
                       :rss-mb (or (parse-rss-mb err) 0.0)
                       :results res}
                      {:ok false
                       :error (str "Exit " exit ": " (str/trim (subs err 0 (min 400 (count err)))))})))))
            (catch Exception e
              (stop!)
              (let [err (try (deref err-fut 2000 "") (catch Exception _ ""))]
                {:ok false
                 :exit-before-ready (:exit-before-ready (ex-data e))
                 :error (str (ex-message e)
                             (when (seq (ex-data e)) (str " " (pr-str (ex-data e))))
                             (when-not (str/blank? err)
                               (str " | stderr: " (str/trim (subs err 0 (min 300 (count err)))))))}))))
        res (deref work-fut (* 1000 timeout-sec) ::timeout)]
    (if (= ::timeout res)
      (do (stop!) (.waitFor proc)
          {:ok false :error (str "Timed out after " timeout-sec "s")})
      res)))

(defn apply-edit! [dir bump-sec {:keys [path op find replace append content]}]
  (let [fp (fs/path dir path)
        f (str fp)]
    (case op
      :replace (let [src (slurp f)
                     updated (str/replace-first src find replace)]
                 (when (= updated src)
                   (throw (ex-info "Edit target not found" {:path path :find (subs find 0 (min 120 (count find)))})))
                 (spit f updated))
      :append (spit f (str (slurp f) append))
      :write (spit f content))
    ;; Ensure mtime strictly advances beyond cached snapshot mtime.
    (fs/set-last-modified-time fp (.plusSeconds (Instant/now) (long bump-sec)))))

(defn median [xs]
  (let [v (vec (sort xs)) n (count v) h (quot n 2)]
    (if (odd? n) (v h) (/ (+ (v (dec h)) (v h)) 2.0))))

(defn with-restorable-files [dir paths f]
  (let [touched (distinct paths)
        originals (into {} (map (fn [p]
                                  (let [fp (fs/path dir p)]
                                    [p {:bytes (fs/read-all-bytes fp)
                                        :mtime (fs/last-modified-time fp)}]))
                                touched))
        restore! (fn []
                   (doseq [[p {:keys [bytes mtime]}] originals
                           :let [fp (fs/path dir p)]]
                     (fs/write-bytes fp bytes)
                     (fs/set-last-modified-time fp mtime)))
        hook (Thread. ^Runnable restore!)]
    (.addShutdownHook (Runtime/getRuntime) hook)
    (try
      (f restore!)
      (finally
        (restore!)
        (try (.removeShutdownHook (Runtime/getRuntime) hook)
             (catch IllegalStateException _))))))

(defn delete-tree-safe! [p]
  (loop [tries 8]
    (let [ok? (try (fs/delete-tree p) true
                   (catch Exception _ false))]
      (when (and (not ok?) (pos? tries) (fs/exists? p))
        (Thread/sleep 50)
        (recur (dec tries))))))

(defn copy-tree-safe! [src dst]
  (loop [tries 5]
    (let [ok? (try (delete-tree-safe! dst) (fs/copy-tree src dst) true
                   (catch Exception e
                     (if (pos? tries) false (throw e))))]
      (when-not ok?
        (Thread/sleep 100)
        (recur (dec tries))))))

;; An optional observer receives every edit before aggregation, including
;; errors. It may throw to stop a run immediately. The original summary and
;; file restoration semantics are the same with or without an observer.
(defn bench-reload-plan-for-bin [dir label binary plan rounds timeout-sec expected-42 & [observe!]]
  (let [steps (:steps plan)
        paths (mapcat #(map :path (:edits %)) steps)]
    (with-restorable-files dir paths
      (fn [restore!]
        (let [tmp (fs/create-temp-dir {:prefix (str "jolt-reload-" label "-")})]
          (try
            (let [cache-dir (fs/path tmp "cache")
                  cache-base (fs/path tmp "cache-base")
                  cold (run-load-and-verify dir binary cache-dir [[42 1 expected-42]] timeout-sec)
                  _ (when-not (:ok cold)
                      (throw (ex-info (str label " cold run failed: " (:error cold)) cold)))
                  warm (run-load-and-verify dir binary cache-dir [[42 1 expected-42]] timeout-sec)
                  _ (when-not (:ok warm)
                      (throw (ex-info (str label " warm run failed: " (:error warm)) warm)))
                  _ (copy-tree-safe! cache-dir cache-base)
                  results (atom [])
                  errors (atom [])]
              (dotimes [rd rounds]
                (restore!)
                (doseq [[idx step] (map-indexed vector steps)]
                  (copy-tree-safe! cache-base cache-dir)
                  (doseq [ed (:edits step)]
                    (let [ed' (case (:op ed)
                                :append (update ed :append #(str/replace % "{{ROUND}}" (str rd)))
                                :replace (update ed :replace #(str/replace % "{{ROUND}}" (str rd)))
                                ed)]
                      (apply-edit! dir (+ 2 idx (* 100 rd)) ed')))
                  (let [m (run-load-and-verify dir binary cache-dir [[42 1 expected-42]] timeout-sec)
                        row (merge {:tier (:tier step) :step idx :round rd}
                                   (if (:ok m)
                                     {:ms (:load-ms m) :rss-mb (:rss-mb m)}
                                     {:error (:error m)}))]
                    (when observe! (observe! row))
                    (swap! (if (:ok m) results errors) conj row))
                  (restore!)))
              (let [tiers (into (sorted-map)
                                (for [[tier rows] (sort-by key (group-by :tier @results))]
                                  [tier {:count (count rows)
                                         :median-ms (median (map :ms rows))
                                         :min-ms (apply min (map :ms rows))
                                         :max-ms (apply max (map :ms rows))
                                         :median-mb (median (map :rss-mb rows))}]))]
                {:runtime label
                 :cold-ms (:load-ms cold)
                 :cold-mb (:rss-mb cold)
                 :warm-noop-ms (:load-ms warm)
                 :warm-noop-mb (:rss-mb warm)
                 :tiers tiers
                 :errors @errors}))
            (finally
              (delete-tree-safe! tmp))))))))

(defn bench-watch-stream-for-bin [dir label binary stream timeout-sec & [observe!]]
  (let [steps (:steps stream)
        paths (mapcat #(map :path (:edits %)) steps)
        inputs (:inputs stream)
        init-checks (mapv (fn [[i n]] [i n (get (:initial-expected stream) (str i "," n))]) inputs)]
    (with-restorable-files dir paths
      (fn [_restore!]
        (let [tmp (fs/create-temp-dir {:prefix (str "jolt-wstream-" label "-")})]
          (try
            (let [cache-dir (fs/path tmp "cache")
                  init-res (run-load-and-verify dir binary cache-dir init-checks timeout-sec)
                  _ (when-not (:ok init-res)
                      (throw (ex-info (str label " initial watch-stream run failed: " (:error init-res)) init-res)))
                  rows (atom [])]
              (doseq [[idx step] (map-indexed vector steps)]
                (doseq [ed (:edits step)]
                  (apply-edit! dir (+ 2 (* 2 (inc idx))) ed))
                (let [checks (mapv (fn [[i n]] [i n (get (:expected step) (str i "," n))]) inputs)
                      r (run-load-and-verify dir binary cache-dir checks timeout-sec)
                      pass? (if (:expect-error step) (expected-reader-error? r) (:ok r))
                      row {:step idx :tier (:tier step) :desc (:desc step)
                           :expect-error (:expect-error step)
                           :pass? pass?
                           :load-ms (:load-ms r)
                           :error (when-not pass?
                                    (if (and (:expect-error step) (:ok r))
                                      "Expected syntax error, but run succeeded"
                                      (:error r)))}]
                  (when observe! (observe! (assoc row :rss-mb (:rss-mb r))))
                  (swap! rows conj row)))
              (let [all @rows
                    passed (count (filter :pass? all))
                    failed (vec (remove :pass? all))
                    ok-rows (filter #(and (:pass? %) (not (:expect-error %)) (:load-ms %)) all)
                    tiers (into (sorted-map)
                                (for [[tier rs] (sort-by key (group-by :tier ok-rows))]
                                  [tier {:count (count rs) :median-ms (median (map :load-ms rs))}]))]
                (cond-> {:runtime label
                         :initial-ms (:load-ms init-res)
                         :steps (count all)
                         :passed passed
                         :failed failed
                         :tiers tiers}
                  observe! (assoc :initial-mb (:rss-mb init-res)))))
            (finally
              (delete-tree-safe! tmp))))))))

(defn main [args]
  (let [opts (parse-args args)]
    (when (:help opts) (println usage) (System/exit 0))
    (let [{:keys [dir blood chez rounds watch-stream timeout out]} opts
          targets (cond-> []
                    blood (conj ["blood" blood])
                    chez (conj ["chez" chez]))]
      (if watch-stream
        (let [sf (fs/file dir "watch-stream.edn")]
          (when-not (fs/exists? sf)
            (throw (ex-info (str "Missing watch-stream.edn in " dir " (generate with --watch-steps N)") {})))
          (let [stream (edn/read-string (slurp sf))
                summaries (into {}
                                (for [[lbl bin] targets]
                                  (let [res (bench-watch-stream-for-bin dir lbl bin stream timeout)]
                                    (println (format "[%s] watch-stream (%s): %d/%d passed (init %.1f ms)"
                                                     lbl (:hunt-code stream) (:passed res) (:steps res) (:initial-ms res)))
                                    (doseq [f (:failed res)]
                                      (println (format "  FAIL step %d (%s): %s -> %s"
                                                       (:step f) (name (:tier f)) (:desc f) (:error f))))
                                    [lbl res])))]
            (when out (spit out (pr-str summaries)))
            (when (some #(seq (:failed %)) (vals summaries))
              (System/exit 1))))
        (let [pf (fs/file dir "reload-plan.edn")]
          (when-not (fs/exists? pf)
            (throw (ex-info (str "Missing reload-plan.edn in " dir " (generate with R1..R3)") {})))
          (let [plan (edn/read-string (slurp pf))
                expected-42 (parse-long (str/trim (:out (process/check (process/sh {:dir dir} "bb" "oracle.bb" "42" "1")))))
                summaries (into {}
                                (for [[lbl bin] targets]
                                  (let [res (bench-reload-plan-for-bin dir lbl bin plan rounds timeout expected-42)]
                                    (println (format "[%s] reload (%s, %d steps x %d): cold=%.1f ms (%.1f MB) | warm-0=%.1f ms (%.1f MB) | errors=%d"
                                                     lbl (:hunt-code plan) (count (:steps plan)) rounds
                                                     (:cold-ms res) (:cold-mb res) (:warm-noop-ms res) (:warm-noop-mb res)
                                                     (count (:errors res))))
                                    (doseq [[tier s] (:tiers res)]
                                      (println (format "  %-16s med=%7.1f ms  min=%7.1f ms  max=%7.1f ms  n=%d"
                                                       (name tier) (:median-ms s) (:min-ms s) (:max-ms s) (:count s))))
                                    (doseq [e (:errors res)]
                                      (println (format "  ERROR step %d (%s): %s" (:step e) (name (:tier e)) (:error e))))
                                    [lbl res])))]
            (when out (spit out (pr-str {:hunt-code (:hunt-code plan) :preset (:preset plan) :runtimes summaries})))
            (when (some #(seq (:errors %)) (vals summaries))
              (System/exit 1))))))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (main *command-line-args*))
