#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str])

(def cli-exprs
  [["trivial (+ 1 2)" "(+ 1 2)"]
   ["lazy range 10k"  "(reduce + (map inc (filter odd? (range 10000))))"]
   ["group-by 10k"    "(count (group-by #(mod % 17) (range 10000)))"]
   ["defn + fib 25"   "(do (defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (fib 25))"]
   ["regex re-seq 2k" "(count (re-seq #\"[a-z]+\" (apply str (repeat 2000 \"foo123bar456baz \"))))"]
   ["map build 10k"   "(count (reduce (fn [m i] (assoc m i (* i i))) {} (range 10000)))"]])

(defn parse-args [args]
  (loop [rest args
         opts {:only nil :cli? true :warm? true :pos []}]
    (if (empty? rest)
      opts
      (let [a (first rest)]
        (cond
          (= a "--only") (recur (nnext rest) (assoc opts :only (second rest)))
          (= a "--no-cli") (recur (next rest) (assoc opts :cli? false))
          (= a "--no-warm") (recur (next rest) (assoc opts :warm? false))
          (str/starts-with? a "--")
          (do (binding [*out* *err*]
                (println "Unknown option:" a)
                (println "Usage: bb bench/blood-jolt-expr/compare.bb [--only <substr>] [--no-cli] [--no-warm] [chez-bin] [blood-bin]"))
              (System/exit 2))
          :else (recur (next rest) (update opts :pos conj a)))))))

(defn common-repo-root []
  (let [r (p/shell {:out :string :err :string :continue true} "git rev-parse --git-common-dir")]
    (when (zero? (:exit r))
      (let [gdir (fs/absolutize (str/trim (:out r)))]
        (str (fs/parent gdir))))))

(defn resolve-bin [explicit rel-path]
  (cond
    explicit explicit
    (fs/exists? rel-path) (str (fs/absolutize rel-path))
    :else (when-let [root (common-repo-root)]
            (let [cand (str (fs/path root rel-path))]
              (when (fs/exists? cand) cand)))))

(defn median [xs]
  (let [s (sort xs)]
    (nth s (quot (count s) 2))))

(defn run-checked [cmd]
  (let [r (apply p/shell {:out :string :err :string :continue true} cmd)]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "Command failed (" (:exit r) "): " (str/join " " cmd))
                      {:stdout (:out r) :stderr (:err r)})))
    (:out r)))

(defn timed-ms [cmd]
  (let [t0 (System/nanoTime)
        r (apply p/shell {:out :string :err :string :continue true} cmd)
        ms (/ (- (System/nanoTime) t0) 1000000.0)]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "Command failed (" (:exit r) "): " (str/join " " cmd))
                      {:stdout (:out r) :stderr (:err r)})))
    ms))

(defn fmt-ms [x]
  (if (< x 1.0) (format "%.2f" x) (format "%.2f" x)))

(defn fmt-rel [chez blood]
  (let [r (/ blood chez)]
    (if (< r 1.0)
      (format "Blood %.2fx faster" (/ 1.0 r))
      (format "Chez %.2fx faster" r))))

(defn run-cli [chez blood only]
  (let [rows (cond->> cli-exprs
               only (filter (fn [[label _]] (str/includes? label only))))]
    (when (seq rows)
      (println "\n=== CATEGORY 1: ONE-SHOT CLI `-e` LATENCY (median of 7 runs, ms) ===")
      (println (format "%-22s | %9s | %9s | %s" "Expression" "Chez ms" "Blood ms" "Relative"))
      (println (str/join (repeat 70 "-")))
      (doseq [[label expr] rows]
        (let [oc (str/trim (run-checked [chez "-e" expr]))
              ob (str/trim (run-checked [blood "-e" expr]))]
          (when (not= oc ob)
            (throw (ex-info (str "CLI stdout mismatch on " label)
                            {:chez oc :blood ob})))
          (let [pairs (mapv (fn [_]
                              [(timed-ms [chez "-e" expr])
                               (timed-ms [blood "-e" expr])])
                            (range 7))
                mc (median (map first pairs))
                mb (median (map second pairs))]
            (println (format "%-22s | %9s | %9s | %s (out=%s)"
                             label (fmt-ms mc) (fmt-ms mb) (fmt-rel mc mb) oc))))))))

(defn parse-suite-out [out]
  (reduce (fn [acc line]
            (if (str/starts-with? line "BENCH|")
              (let [[_ label med best val] (str/split line #"\|" 5)]
                (conj acc {:label label
                           :med (Double/parseDouble med)
                           :best (Double/parseDouble best)
                           :val val}))
              acc))
          []
          (str/split-lines out)))

(defn run-warm [chez blood suite-path only]
  (let [c-cmd (cond-> [chez suite-path] only (conj only))
        b-cmd (cond-> [blood suite-path] only (conj only))
        c-rows (parse-suite-out (run-checked c-cmd))
        b-rows (parse-suite-out (run-checked b-cmd))
        b-map (into {} (map (juxt :label identity)) b-rows)]
    (when (empty? c-rows)
      (println (str "\n(no warm benchmarks matched filter " (pr-str only) ")"))
      (System/exit 0))
    (println "\n=== CATEGORY 2: IN-PROCESS WARM EXPRESSIONS (median of 5 runs, ms) ===")
    (println (format "%-28s | %9s | %9s | %-20s | %s" "Expression" "Chez ms" "Blood ms" "Relative" "Checksum"))
    (println (str/join (repeat 92 "-")))
    (let [ratios (atom [])
          counts (atom {:win 0 :near 0 :mid 0 :slow 0})]
      (doseq [{:keys [label med val]} c-rows]
        (let [br (get b-map label)]
          (when-not br
            (throw (ex-info (str "Missing Blood row for " label) {})))
          (when (not= val (:val br))
            (throw (ex-info (str "Checksum mismatch on " label)
                            {:chez val :blood (:val br)})))
          (let [ratio (/ (:med br) med)]
            (swap! ratios conj ratio)
            (swap! counts update
                   (cond (< ratio 1.0) :win
                         (<= ratio 1.5) :near
                         (<= ratio 3.0) :mid
                         :else :slow)
                   inc)
            (println (format "%-28s | %9s | %9s | %-20s | %s"
                             label (fmt-ms med) (fmt-ms (:med br))
                             (fmt-rel med (:med br)) val)))))
      (let [rs @ratios
            geomean (Math/exp (/ (reduce + 0.0 (map #(Math/log %) rs)) (count rs)))
            {:keys [win near mid slow]} @counts]
        (println (str/join (repeat 92 "-")))
        (println (format "Summary (%d rows): Blood faster=%d | <=1.5x=%d | <=3x=%d | >3x=%d | geomean Blood/Chez=%.2fx"
                         (count rs) win near mid slow geomean))))))

(let [{:keys [only cli? warm? pos]} (parse-args *command-line-args*)
      chez (resolve-bin (first pos) "target/release/jolt")
      blood (resolve-bin (second pos) "target/blood-jolt/jolt")
      script-dir (str (fs/parent (fs/absolutize *file*)))
      suite-path (str (fs/path script-dir "suite.clj"))]
  (when-not (and chez (fs/exists? chez))
    (binding [*out* *err*] (println "Chez Jolt binary not found:" chez))
    (System/exit 1))
  (when-not (and blood (fs/exists? blood))
    (binding [*out* *err*] (println "Blood Jolt binary not found:" blood))
    (System/exit 1))
  (println "Chez binary: " chez)
  (println "Blood binary:" blood)
  (when only (println "Filter:      " only))
  (when cli? (run-cli chez blood only))
  (when warm? (run-warm chez blood suite-path only)))
