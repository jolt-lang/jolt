#!/usr/bin/env bb
;; Blood Jolt vs Chez Jolt benchmarks. Run --help for selection and binaries.
(ns chez-gaps
  (:require [babashka.fs :as fs]
            [babashka.process :as proc]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def vector-setup '(def input (vec (range 256))))
(def reduction-setup
  (list 'do vector-setup '(defn plus-two [a b] (+ a b))))

;; Each job receives the batch index i. Its scalar result is consumed by the
;; outer sum. Fixture construction and compilation happen before warm-up.
(def cases
  [{:id "vector-reduce-add" :jobs 4096 :setup vector-setup
    :body '(reduce + i input)}
   {:id "vector-reduce-function" :jobs 4096 :setup reduction-setup
    :body '(reduce plus-two i input)}
   {:id "cons-chain" :jobs 8192
    :body '(loop [k 0 xs nil]
             (if (< k 256) (recur (inc k) (cons k xs))
                 (case (bit-and i 3)
                   0 (first xs) 1 (first (rest xs)) 2 (first (rest (rest xs)))
                   (first (rest (rest (rest xs)))))))}
   {:id "vector-equality" :jobs 10000
    :setup '(do (def lhs (vec (range 128)))
                (def rhs (mapv inc (range -1 127)))
                (def miss (assoc rhs 127 -1)))
    :body '(if (= lhs (if (even? i) rhs miss)) 1 0)}
   {:id "map-reduce-kv" :jobs 3000
    :setup '(def m (zipmap (range 128) (range 128)))
    :body '(reduce-kv (fn [acc k v] (+ acc k v)) i m)}
   {:id "vector-pop" :jobs 3000 :setup vector-setup
    :body '(loop [v input a i] (if (empty? v) a (recur (pop v) (+ a (peek v)))))}
   {:id "queue-drain" :jobs 3000
    :setup '(def q (into clojure.lang.PersistentQueue/EMPTY (range 128)))
    :body '(loop [xs q a i] (if (empty? xs) a (recur (pop xs) (+ a (peek xs)))))}
   {:id "vector-rseq" :jobs 3000 :setup vector-setup
    :body '(loop [s (rseq input) a i]
             (if s (recur (next s) (+ a (first s))) a))}
   {:id "persistent-set-disj" :jobs 2000
    :setup '(def original (set (range 128)))
    :body '(loop [k 0 s original]
             (if (< k 64)
               (recur (inc k) (disj s (+ (bit-and i 63) k)))
               (+ (count s) (if (contains? s 127) 1 0))))}
   {:id "vector-sort" :jobs 600
    :setup '(def shuffled (mapv (fn [k] (mod (* k 53) 127)) (range 127)))
    :body '(nth (sort shuffled) (bit-and i 63))}
   {:id "distinct-values" :jobs 1500
    :setup '(def repeated (mapv (fn [k] (mod (* k 17) 73)) (range 256)))
    :body '(count (distinct repeated))}
   {:id "string-case" :jobs 30000
    :setup '(do (require '[clojure.string :as str]) (def text (apply str (repeat 16 "AbCdEfGh"))))
    :body '(int (nth (str/upper-case text) (bit-and i 127)))}
   {:id "edn-read" :jobs 12000
    :setup '(do (require '[clojure.edn :as edn])
                (def payload "{:user [10 20 30 40], :ok true, :tags #{:a :b}}"))
    :body '(nth (:user (edn/read-string payload)) (bit-and i 3))}
   {:id "long-array-scan" :jobs 4096
    :setup '(def arr (long-array (range 256)))
    :body '(loop [k 0 a i] (if (< k 256) (recur (inc k) (+ a (aget arr k))) a))}
   {:id "bigint-remainder" :jobs 100000
    :setup '(def base 123456789123456789123456789N)
    :body '(long (rem (+ base i) 1009))}
   {:id "atom-swap" :jobs 200000
    :body '(let [a (atom i)] (swap! a inc) (swap! a + 2) @a)}
   {:id "metadata-roundtrip" :jobs 150000
    :setup '(def v [1 2 3])
    :body '(:id (meta (with-meta v {:id i})))}])

(defn usage []
  (println "Usage: bb bench/chez-gaps.bb [all | cli | warm | gaps | CASE | --list | --help]")
  (println "BLOOD_JOLT defaults to target/blood-jolt/jolt. CHEZ_JOLT defaults to jolt on PATH.")
  (println "cli includes startup, warm times expressions in-process, gaps includes a final GC.")
  (println "Use an exact name from --list to run one case."))

(def sample-count 5)
(defn program [{:keys [setup body jobs]}]
  (str "(do " (pr-str setup)
       " (defn work [] (loop [i 0 total 0] (if (< i " jobs
       ") (recur (inc i) (+ total " (pr-str body) ")) total)))"
       " (work) (System/gc)"
       " (dotimes [_ " sample-count "]"
       " (let [start (System/nanoTime) answer (work) _ (System/gc)]"
       " (println \"TIMING\" (- (System/nanoTime) start) answer))) nil)"))

(defn timing-samples [out]
  (keep #(when-let [[_ ns checksum] (re-matches #"TIMING (\d+) (-?\d+)" %)]
           [(parse-long ns) (parse-long checksum)])
        (str/split-lines out)))

(defn measurements [binary expression]
  (let [{:keys [exit out err]} (proc/shell {:out :string :err :string :continue true}
                                            binary "-e" expression)
        samples (timing-samples out)]
    (when (or (not (zero? exit)) (not= sample-count (count samples)))
      (throw (ex-info (str binary " exited " exit "\n" err "\n" out) {})))
    {:ms (/ (nth (sort (map first samples)) (quot sample-count 2)) 1e6)
     :checksums (map second samples)}))

(defn binaries []
  (let [repo (fs/parent (fs/parent (fs/canonicalize *file*)))
        paths [(or (System/getenv "BLOOD_JOLT") (str (fs/path repo "target/blood-jolt/jolt")))
               (or (System/getenv "CHEZ_JOLT") "jolt")]]
    (mapv (fn [path]
            (or (some-> (fs/which path) str)
                (throw (ex-info (str "Executable unavailable: " path ". See --help.") {}))))
          paths)))

(defn run-suite [blood chez selected]
  (println "\n=== WARM THROUGHPUT INCLUDING FINAL GC ===")
  (println "Five-sample medians, final GC included. Larger Blood/Chez means Chez is faster.")
  (println (format "%-24s %11s %11s %12s %16s" "case" "Blood ms" "Chez ms" "Blood/Chez" "checksum"))
  (let [ratios
        (for [[index {:keys [id] :as c}] (map-indexed vector selected)]
          (try
            (let [expression (program c)
                  order (if (even? index) [blood chez] [chez blood])
                  results (mapv #(measurements % expression) order)
                  [b h] (if (even? index) results (reverse results))
                  checks (concat (:checksums b) (:checksums h))]
              (when-not (apply = checks)
                (throw (ex-info (str "Checksum mismatch: " (vec checks)) {})))
              (println (format "%-24s %11.3f %11.3f %11.2fx %16d"
                               id (:ms b) (:ms h) (/ (:ms b) (:ms h)) (first checks)))
              (flush)
              (/ (:ms b) (:ms h)))
            (catch Exception e
              (throw (ex-info (str id ": " (ex-message e)) {})))))]
    (println (format "Summary (%d rows): geomean Blood/Chez=%.2fx"
                     (count ratios) (Math/exp (/ (reduce + (map #(Math/log %) ratios)) (count ratios)))))))

(def cli-exprs
  [["trivial (+ 1 2)" "(+ 1 2)"]
   ["lazy range 10k"  "(reduce + (map inc (filter odd? (range 10000))))"]
   ["group-by 10k"    "(count (group-by #(mod % 17) (range 10000)))"]
   ["defn + fib 25"   "(do (defn fib [n] (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))) (fib 25))"]
   ["regex re-seq 2k" "(count (re-seq #\"[a-z]+\" (apply str (repeat 2000 \"foo123bar456baz \"))))"]
   ["map build 10k"   "(count (reduce (fn [m i] (assoc m i (* i i))) {} (range 10000)))"]])

(defn median [xs]
  (let [s (sort xs)]
    (nth s (quot (count s) 2))))

(defn run-checked [cmd]
  (let [r (apply proc/shell {:out :string :err :string :continue true} cmd)]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "Command failed (" (:exit r) "): " (str/join " " cmd))
                      {:stdout (:out r) :stderr (:err r)})))
    (:out r)))

(defn timed-ms [cmd]
  (let [t0 (System/nanoTime)
        r (apply proc/shell {:out :string :err :string :continue true} cmd)
        ms (/ (- (System/nanoTime) t0) 1000000.0)]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "Command failed (" (:exit r) "): " (str/join " " cmd))
                      {:stdout (:out r) :stderr (:err r)})))
    ms))

(defn fmt-ms [x]
  (format "%.2f" x))

(defn fmt-rel [chez blood]
  (let [r (/ blood chez)]
    (if (< r 1.0)
      (format "Blood %.2fx faster" (/ 1.0 r))
      (format "Chez %.2fx faster" r))))

(defn run-cli [chez blood only]
  (let [rows (cond->> cli-exprs
               only (filter (fn [[label _]] (= label only))))]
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

(def suite-path
  (str (fs/path (fs/parent (fs/canonicalize *file*)) "blood-jolt-expr" "suite.clj")))

(defn warm-labels []
  (with-open [reader (java.io.PushbackReader. (io/reader suite-path))]
    (vec (for [form (take-while #(not= ::end %) (repeatedly #(read {:eof ::end} reader)))
               :when (and (seq? form) (= 'bench (first form)))]
           (second form)))))

(defn -main [[arg & extra]]
  (try
    (when (seq extra) (throw (ex-info "Expected one selection. See --help." {})))
    (if (= arg "--help")
      (usage)
      (let [selection (or arg "all")
            groups [["cli" (mapv first cli-exprs)]
                    ["warm" (warm-labels)]
                    ["gaps" (mapv :id cases)]]]
        (if (= selection "--list")
          (doseq [[group labels] groups]
            (println (str "[" group "]"))
            (doseq [label labels] (println label)))
          (let [matches (filter (fn [[group labels]]
                                  (or (= selection "all") (= selection group)
                                      (some #{selection} labels))) groups)]
            (when (empty? matches)
              (throw (ex-info (str "Unknown case or group: " selection ". Use --list.") {})))
            (let [[blood chez] (binaries)]
              (println "Blood:" blood " Chez:" chez)
              (doseq [[group labels] matches]
                (let [label (some #{selection} labels)]
                  (case group
                    "cli" (run-cli chez blood label)
                    "warm" (run-warm chez blood suite-path label)
                    "gaps" (run-suite blood chez (if label (filter #(= label (:id %)) cases) cases))))))))))
    (catch Exception e
      (binding [*out* *err*] (println (ex-message e)))
      (System/exit 1))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (-main *command-line-args*))
