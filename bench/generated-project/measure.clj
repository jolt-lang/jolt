(require '[clojure.string :as str]
         '[workload.main :as workload])

;; Load once. The parent stops its startup/load clock when "workload-ready" arrives.
;; Supported stdin commands:
;;   run                  -> run with CLI [input iterations], prints [checksum elapsed-ns]
;;   run INPUT ITERATIONS -> run with explicit args, prints [checksum elapsed-ns]
;;   pipelines [INPUT [ITERATIONS]] -> run workload.pipelines directly, prints [checksum elapsed-ns]
;;   workers [INPUT [ITERATIONS]]   -> run workers without pipelines, prints [checksum elapsed-ns]
;;   reload NS ...        -> (require 'NS :reload ...), prints [:ok elapsed-ns]
;;   gc                   -> (System/gc), prints [:ok elapsed-ns]
(let [[default-input default-iters] (workload/arguments *command-line-args*)]
  (println "workload-ready")
  (flush)
  (loop []
    (when-let [line (read-line)]
      (let [parts (vec (remove #(= "" %) (str/split (str/trim line) #"\s+")))
            cmd (first parts)]
        (case cmd
          "run"
          (let [inp (if (>= (count parts) 2) (Long/parseLong (nth parts 1)) default-input)
                its (if (>= (count parts) 3) (Long/parseLong (nth parts 2)) default-iters)
                t0 (System/nanoTime)
                ans (workload/run inp its)
                dt (- (System/nanoTime) t0)]
            (prn [ans dt])
            (flush))

          "pipelines"
          (let [inp (if (>= (count parts) 2) (Long/parseLong (nth parts 1)) default-input)
                its (if (>= (count parts) 3) (Long/parseLong (nth parts 2)) default-iters)
                t0 (System/nanoTime)
                ans (workload/run-pipelines inp its)
                dt (- (System/nanoTime) t0)]
            (prn [ans dt])
            (flush))

          "workers"
          (let [inp (if (>= (count parts) 2) (Long/parseLong (nth parts 1)) default-input)
                its (if (>= (count parts) 3) (Long/parseLong (nth parts 2)) default-iters)
                t0 (System/nanoTime)
                ans (workload/run-workers inp its)
                dt (- (System/nanoTime) t0)]
            (prn [ans dt])
            (flush))

          "reload"
          (let [nss (mapv symbol (rest parts))
                t0 (System/nanoTime)
                _ (doseq [ns-sym nss] (require ns-sym :reload))
                dt (- (System/nanoTime) t0)]
            (prn [:ok dt])
            (flush))

          "gc"
          (let [t0 (System/nanoTime)
                _ (System/gc)
                dt (- (System/nanoTime) t0)]
            (prn [:ok dt])
            (flush))

          (throw (ex-info (str "Unknown measure.clj command: " line) {:line line}))))
      (recur))))
