(ns jolt-fuzz.exec
  "Running a batch of forms through one runtime.

  Each runtime is a fresh process running runner.clj over the batch
  file, its stdout going to a file. A watchdog reads that file: a process that
  prints nothing new for stall-ms is killed, the form after its last line is
  recorded as a hang, and a new process resumes after it. A process that exits
  early marks the next form a crash the same way. So one bad form costs one
  restart, not the batch."
  (:require [babashka.process :as p]
            [babashka.fs :as fs]
            [clojure.string :as str]))

(defn env-or [k default] (or (System/getenv k) default))

(def here
  "This directory: FUZZ_HOME, set by `make fuzz`, else the working directory."
  (env-or "FUZZ_HOME" (System/getProperty "user.dir")))

(defn- required [k]
  (or (System/getenv k)
      (throw (ex-info (str k " is not set: run the fuzzer through `make fuzz`, which "
                           "finds the oracle JDK and Clojure pinned in "
                           "test/conformance/profile.edn") {:env k}))))

(def config
  (delay
    {:java (required "FUZZ_JAVA")
     :clojure-cp (required "FUZZ_CLOJURE_CP")
     :jolt (env-or "FUZZ_JOLT" "target/release/jolt")
     :runner (env-or "FUZZ_RUNNER" (str here "/runner.clj"))
     :stall-ms (parse-long (env-or "FUZZ_STALL_MS" "10000"))}))

(defn command [rt batch start]
  (let [config @config]
    (case rt
      :jvm [(:java config) "-Xmx1g" "-XX:+UseSerialGC"
            ;; the locale certify pins: zone names and the like render as en_US
            "-Duser.language=en" "-Duser.country=US" "-cp" (:clojure-cp config)
            "clojure.main" (:runner config) batch (str start)]
      :jolt [(:jolt config) (:runner config) batch (str start)])))

(def env-extra
  {:jvm {"JAVA_TOOL_OPTIONS" ""}
   :jolt {"JOLT_MAX_HEAP" "2g" "JOLT_NO_USER_DEPS" "1"}})

(defn- parse-lines [s]
  (into {}
        (keep (fn [line]
                (let [[i r] (str/split line #"\t" 2)]
                  (when (and r (re-matches #"\d+" i)) [(parse-long i) r]))))
        (str/split-lines s)))

(defn- run-from
  "Run rt over batch from index start. Answers {:results {i r} :stopped i-or-nil
  :why :hang|:crash|nil}: stopped is the first index that did not finish."
  [rt batch n start out-file]
  (let [proc (apply p/process {:out (fs/file out-file) :err (fs/file (str out-file ".err"))
                               :extra-env (env-extra rt)}
                    (command rt batch start))
        stall (:stall-ms @config)]
    (loop [last-size -1 last-change (System/currentTimeMillis)]
      (Thread/sleep 100)
      (let [size (fs/size out-file)
            now (System/currentTimeMillis)
            alive (.isAlive ^Process (:proc proc))
            changed (not= size last-size)]
        (cond
          (and alive (not changed) (> (- now last-change) stall))
          (do (p/destroy-tree proc) @proc
              (let [rs (parse-lines (slurp out-file))
                    done (if (seq rs) (inc (apply max (keys rs))) start)]
                {:results rs :stopped (when (< done n) done) :why :hang}))

          alive (recur size (if changed now last-change))

          :else
          (let [rs (parse-lines (slurp out-file))
                done (if (seq rs) (inc (apply max (keys rs))) start)]
            {:results rs :stopped (when (< done n) done) :why (when (< done n) :crash)}))))))

(defn run-batch
  "Results of every form in batch-file (n lines) on rt: {index result-string}.
  A form that hung renders \"!HANG\", one that killed the process \"!CRASH\"."
  [rt batch-file n work-dir]
  (loop [start 0 acc {} k 0]
    (let [out (str work-dir "/" (name rt) "-" k ".out")
          {:keys [results stopped why]} (run-from rt batch-file n start out)
          acc (merge acc results)]
      (if stopped
        (let [acc (assoc acc stopped (if (= why :hang) "!HANG" "!CRASH"))]
          (if (< (inc stopped) n) (recur (inc stopped) acc (inc k)) acc))
        acc))))
