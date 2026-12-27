#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(defn measure [project binary expected input iterations cache]
  (let [builder (ProcessBuilder. [binary "run" "measure.clj" input iterations])
        _ (.directory builder (fs/file project))
        _ (.redirectError builder java.lang.ProcessBuilder$Redirect/INHERIT)
        _ (.put (.environment builder) "JOLT_CACHE_DIR" (str cache))
        _ (.put (.environment builder) "JOLT_AOT_CACHE" "1")
        start (System/nanoTime)
        proc (.start builder)
        result (future
                 (with-open [out (io/reader (.getInputStream proc))
                             in (io/writer (.getOutputStream proc))]
                   (when-not (= "workload-ready" (.readLine out))
                     (throw (ex-info "Jolt exited before the workload was ready" {})))
                   (let [run-once (fn []
                                    (.write in "run\n")
                                    (.flush in)
                                    (let [[answer elapsed] (edn/read-string (or (.readLine out) "nil"))
                                          observed (System/nanoTime)]
                                      (when-not (and (= expected answer) (integer? elapsed) (<= 0 elapsed))
                                        (throw (ex-info "Unexpected benchmark result"
                                                        {:expected expected :actual answer :elapsed elapsed})))
                                      {:at observed :elapsed elapsed}))]
                     (let [first-run (run-once) repeat-run (run-once)]
                       (.close in)
                       (when-not (zero? (.waitFor proc))
                         (throw (ex-info "Jolt failed after producing a result" {})))
                       {:checksum expected
                        :first-result-ms (/ (- (:at first-run) start) 1e6)
                        :repeat-execution-ms (/ (:elapsed repeat-run) 1e6)}))))]
    (try
      (let [answer (deref result 300000 ::timeout)]
        (when (= ::timeout answer)
          (throw (ex-info "Timed out waiting for strict Jolt execution" {})))
        answer)
      (finally (.destroyForcibly proc) (.waitFor proc)))))

(let [[project executable input iterations & extra] *command-line-args*]
  (when (or (nil? executable) (seq extra))
    (throw (ex-info "Usage: bb bench/clj200k/check.bb PROJECT JOLT-BINARY [INPUT [ITERATIONS]]" {})))
  (let [input (or input "42")
        iterations (or iterations "1")
        project (fs/absolutize project)
        binary (str (fs/absolutize executable))
        expected (parse-long (str/trim (:out (p/shell {:dir (str project) :out :string}
                                                       "bb" "oracle.bb" input iterations))))]
    (fs/with-temp-dir [cache {}]
      (prn (measure project binary expected input iterations cache)))))
