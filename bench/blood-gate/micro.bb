(ns blood-gate.micro
  (:require [babashka.fs :as fs]
            [clojure.string :as str]))

(alias 'gaps 'chez-gaps)
(alias 'policy 'blood-gate.policy)
(alias 'runtime 'blood-gate.runtime)

(def groups {:cli (mapv first gaps/cli-exprs)
             :warm (gaps/warm-labels)
             :gaps (mapv :id gaps/cases)})

(defn selected [checksums only]
  (let [labels (mapcat val groups)
        subset (into {} (for [[group names] groups
                              :let [keep (if (or (nil? only) (= only (name group)))
                                           names (filterv #{only} names))]
                              :when (seq keep)]
                          [group keep]))]
    (policy/ensure! (and (= 44 (count labels) (count checksums))
                         (= (set labels) (set (keys checksums)))
                         (every? integer? (vals checksums)))
                    "Microbenchmark inventory differs from the 44 checksums" {:groups groups})
    (policy/ensure! (seq subset) "Unknown microbenchmark" {:case only})
    subset))

(defn check! [checksums label value]
  (policy/ensure! (and (integer? value) (= value (checksums label)))
                  "Microbenchmark checksum mismatch"
                  {:case label :expected (checksums label) :actual value}))

(defn warm-samples [checksums out]
  (reduce (fn [samples line]
            (let [[_ label ns answer] (re-matches #"SAMPLE\|([^|]+)\|(\d+)\|(-?\d+)" line)]
              (policy/ensure! label "Malformed warm sample" {:line line})
              (check! checksums label (parse-long answer))
              (update samples label (fnil conj []) (parse-long ns))))
          {} (str/split-lines out)))

(defn invoke! [{:keys [bins tmp]} role args]
  (runtime/command! runtime/root (into [(bins role)] args)
                {"JOLT_CACHE_DIR" (str (fs/path tmp (str "micro-" (name role))))
                 "JOLT_AOT_CACHE" "1"}))

(defn cli-job [{:keys [checksums] :as ctx} label expr]
  {:id "micro/cli" :rounds 7 :metrics {label [:micro 1]}
   :measure (fn [role _]
              (let [{:keys [out ns]} (invoke! ctx role ["-e" expr])]
                (check! checksums label (parse-long (str/trim out)))
                {label [ns]}))})

(defn warm-job [{:keys [checksums] :as ctx} labels]
  {:id "micro/warm" :rounds 3
   :metrics (zipmap labels (repeat [:micro 5]))
   :measure (fn [role requested]
              (let [args (into [gaps/suite-path "--samples"] requested)]
                (warm-samples checksums (:out (invoke! ctx role args)))))})

(defn gap-job [{:keys [checksums] :as ctx} {:keys [id] :as c}]
  (let [args ["-e" (gaps/program c)]]
    {:id "micro/gaps" :rounds 3 :metrics {id [:micro gaps/sample-count]}
     :measure (fn [role _]
                (let [out (:out (invoke! ctx role args))
                      rows (gaps/timing-samples out)]
                  (policy/ensure! (= (count (str/split-lines out)) (count rows))
                                  "Malformed final-GC sample" {:case id :output out})
                  (doseq [[_ answer] rows] (check! checksums id answer))
                  {id (mapv first rows)}))}))

(defn run-suite! [ctx {:keys [cli warm gaps]} submit!]
  (doseq [[label expr] gaps/cli-exprs :when (some #{label} cli)]
    (let [job (cli-job ctx label expr)]
      ;; Prime separate caches and verify even the discarded CLI runs.
      (doseq [role [:baseline :candidate :chez]] ((:measure job) role [label]))
      (submit! job)))
  (when warm (submit! (warm-job ctx warm)))
  (doseq [c gaps/cases :when (some #{(:id c)} gaps)]
    (submit! (gap-job ctx c))))
