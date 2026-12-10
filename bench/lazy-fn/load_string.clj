(ns lazy-fn-bench.load-string
  (:require [clojure.string :as str]
            [jolt.scheme]))

(def n (Integer/parseInt (or (System/getenv "LAZY_FN_N") "2000")))
(def hot-calls (Integer/parseInt (or (System/getenv "LAZY_FN_HOT_CALLS") "1001")))

(defn source-forms [prefix]
  (mapv (fn [i]
          (str "(defn " prefix i " [x] (let [y (+ x " i ")] "
               "(if (pos? y) (* y 2) (- y))))"))
        (range n)))

(defn expected [i x]
  (let [y (+ x i)]
    (if (pos? y) (* y 2) (- y))))

(defn elapsed [f]
  (let [t0 (System/nanoTime)
        value (f)]
    [value (- (System/nanoTime) t0)]))

;; bytes live after a full collection (Chez's own count, not whole segments)
(defn live-bytes []
  (jolt.scheme/eval-string
    "(begin (collect (collect-maximum-generation)) (collect (collect-maximum-generation)) (bytes-allocated))"))

(defn function-at [ns-name prefix i]
  (or (some-> (ns-resolve ns-name (symbol (str prefix i))) var-get)
      (throw (ex-info "missing generated function" {:ns ns-name :index i}))))

(defn check-answers [ns-name prefix]
  (loop [i 0 checksum 0]
    (if (= i n)
      checksum
      (let [f (function-at ns-name prefix i)
            a (f -7)
            b (f 41)
            ea (expected i -7)
            eb (expected i 41)]
        (when-not (and (= ea a) (= eb b))
          (throw (ex-info "incorrect generated function answer"
                          {:ns ns-name :index i :expected [ea eb] :actual [a b]})))
        (recur (inc i) (mod (+ checksum a b) 1000000007))))))

(def load-forms (source-forms "ls-"))
(def load-source (str "(ns lazy-fn-bench.loaded)\n" (str/join "\n" load-forms)))
(def memory-before (live-bytes))
(def load-result (elapsed #(load-string load-source)))
(def memory-after (live-bytes))
(def retained-bytes (- memory-after memory-before))
(def load-f (function-at 'lazy-fn-bench.loaded "ls-" 0))
(def first-result (elapsed #(load-f 41)))
(def second-result (elapsed #(load-f 41)))
(when-not (and (= (expected 0 41) (first first-result))
               (= (expected 0 41) (first second-result)))
  (throw (ex-info "incorrect load-string first/second call" {})))
(def load-checksum (check-answers 'lazy-fn-bench.loaded "ls-"))
(printf "LAZY-FN-LOAD-STRING n=%d load_nanos=%d first_nanos=%d second_nanos=%d retained_bytes=%d retained_bytes_per_fn=%.1f checksum=%d\n"
        n (second load-result) (second first-result) (second second-result)
        retained-bytes (/ (double retained-bytes) n) load-checksum)

(def repl-forms (source-forms "repl-"))
(create-ns 'lazy-fn-bench.repl)
(def repl-result
  (elapsed #(binding [*ns* (find-ns 'lazy-fn-bench.repl)]
              (doseq [form repl-forms]
                (eval (read-string form))))))
(def repl-f (function-at 'lazy-fn-bench.repl "repl-" 0))
(def repl-first-result (elapsed #(repl-f 41)))
(def repl-second-result (elapsed #(repl-f 41)))
(when-not (and (= (expected 0 41) (first repl-first-result))
               (= (expected 0 41) (first repl-second-result)))
  (throw (ex-info "incorrect REPL first/second call" {})))
(def repl-checksum (check-answers 'lazy-fn-bench.repl "repl-"))
(printf "LAZY-FN-REPL n=%d eval_nanos=%d first_nanos=%d second_nanos=%d checksum=%d\n"
        n (second repl-result) (second repl-first-result) (second repl-second-result)
        repl-checksum)

(defn tiered-up []
  (jolt.scheme/eval-string "(cdr (assq 'tiered-up (jolt-tier0-stats)))"))
(def tiered-before (tiered-up))
(dotimes [_ hot-calls] (repl-f 41))
(def tiered-after (tiered-up))
(when-not (> tiered-after tiered-before)
  (throw (ex-info "hot lazy function did not tier up"
                  {:before tiered-before :after tiered-after})))
(printf "LAZY-FN-TIERUP hot_calls=%d before=%d after=%d\n"
        hot-calls tiered-before tiered-after)
(printf "LAZY-FN-OK load_checksum=%d repl_checksum=%d\n"
        load-checksum repl-checksum)
