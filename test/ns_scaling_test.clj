;; A namespace's own alias and refer lookups must cost the same however many
;; OTHER namespaces the program has loaded.
;;
;; The alias and refer tables were one global table each, keyed by a
;; (namespace . name) pair, so ns-aliases, ns-refers and the AOT cache's
;; refer probe (loader.ss aot-ns-forwards-ref?) walked every namespace's entries
;; to find one namespace's. One call cost time linear in the program, and a
;; load that asks once per namespace cost time quadratic in it: 2000 ns-aliases
;; calls took 7.7ms beside 200 namespaces and 146ms beside 3200.
;;
;; The ratio is taken inside ONE process: the same calls timed before and after
;; 3000 more namespaces exist, each reading its fastest sample over the rounds
;; (see compile_scaling_test.clj for why both halves of that matter). Healthy it
;; reads about 1; the global tables read 16-19.

(ns ns-scaling-test
  (:require [clojure.walk]))

(def ^:private thread-mx (java.lang.management.ManagementFactory/getThreadMXBean))
(defn- cpu-ns [] (.getCurrentThreadCpuTime thread-mx))

(defn- add-nss! [from to]
  (doseq [i (range from to)]
    (binding [*ns* (create-ns (symbol (str "ns-scaling.n" i)))]
      (alias 's 'clojure.string)
      (alias 'w 'clojure.walk)
      (refer 'clojure.string :only '[join split blank?]))))

(def ^:private calls 2000)
(def ^:private rounds 7)

(defn- sample []
  (System/gc)
  (let [t (cpu-ns)]
    (dotimes [_ calls] (ns-aliases 'ns-scaling.n0))
    (- (cpu-ns) t)))

(defn- fastest [] (sample) (reduce min (repeatedly rounds sample)))

(def ^:private small 200)
(def ^:private large 3200)
(def ^:private max-ratio 4.0)

(defn- ratio []
  (add-nss! 0 small)
  (let [a (fastest)]
    (add-nss! small large)
    (/ (double (fastest)) (max 1.0 a))))

(defn -main [& _]
  (println "ns-scaling:")
  (let [r (ratio)
        ok (<= r max-ratio)]
    (println (format "  ns-aliases %d/%d nss  %.2f  %s" large small r
                     (if ok (format "(ceiling %.1f)" max-ratio)
                         (format "FAIL — over %.1f" max-ratio))))
    (println (if ok "ns-scaling: passed" "ns-scaling: FAILED"))
    (System/exit (if ok 0 1))))

(-main)
