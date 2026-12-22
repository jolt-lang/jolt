;; A continuation captured by user code running inside into, vec, mapv, set,
;; group-by, frequencies or a sorted map's conj (a mapping fn, a lazy seq's fn,
;; a self-reducing source's reduce, an edn :readers fn) and resumed later sees
;; the output as it was at capture time: after the call returned, and from
;; further along the same fold. These fold onto an immutable list whenever user
;; code can run, and build the result once at the end (seq.ss into-acc).
;; Transducer into is covered by trace-smoke.sh's re-entry builds.
(ns into-reentry-test (:require [jolt.scheme :as scheme] [clojure.edn :as edn]))

(def capture (scheme/proc "call/cc"))
(def fails (atom 0))

(defn check [label expected actual]
  (when-not (= expected actual)
    (swap! fails inc)
    (println "into-reentry FAIL:" label "expected" (pr-str expected) "got" (pr-str actual))))

;; capture at x=2, resume once after the build has returned
(defn after-return [build]
  (let [saved (atom nil) results (atom [])
        out (build (fn [x] (if (= x 2) (capture (fn [k] (reset! saved k) x)) x)))
        done (swap! results conj out)]
    (if (= 1 (count done)) (@saved 20) done)))

;; capture at x=2, resume it once from x=4 of the same fold
(defn mid-fold [build]
  (let [saved (atom nil) resumed (atom false)]
    (build (fn [x]
             (cond (= x 2) (capture (fn [k] (reset! saved k) x))
                   (and (= x 4) (compare-and-set! resumed false true)) (@saved 20)
                   :else x)))))

(def src [1 2 3 4 5])
(def kv (fn [f] (map (fn [x] [x (f x)]) src)))
(def long-kv (fn [f] (map (fn [x] [x (f x)]) (range 1 80))))
(def long-want (fn [v2] (into (sorted-map) (map (fn [x] [x (if (= x 2) v2 x)]) (range 1 80)))))

(doseq [[label build first second]
        [["into []"         #(into [] (map % src))               [1 2 3 4 5] [1 20 3 4 5]]
         ["into [0]"        #(into [0] (map % src))              [0 1 2 3 4 5] [0 1 20 3 4 5]]
         ["into #{}"        #(into #{} (map % src))              #{1 2 3 4 5} #{1 20 3 4 5}]
         ["into {}"         #(into {} (kv %))                    {1 1 2 2 3 3 4 4 5 5} {1 1 2 20 3 3 4 4 5 5}]
         ["into sorted-set" #(into (sorted-set) (map % src))     #{1 2 3 4 5} #{1 20 3 4 5}]
         ["into sorted-map" #(into (sorted-map) (long-kv %))     (long-want 2) (long-want 20)]
         ["into eduction"   #(into [] (eduction (map %) src))    [1 2 3 4 5] [1 20 3 4 5]]
         ["vec eduction"    #(vec (eduction (map %) src))        [1 2 3 4 5] [1 20 3 4 5]]
         ["vec lazy"        #(vec (map % src))                   [1 2 3 4 5] [1 20 3 4 5]]
         ["mapv"            #(mapv % src)                        [1 2 3 4 5] [1 20 3 4 5]]
         ["mapv keyword"    (fn [f] (mapv :k (map (fn [x] {:k (f x)}) src))) [1 2 3 4 5] [1 20 3 4 5]]
         ["set"             #(set (map % src))                   #{1 2 3 4 5} #{1 20 3 4 5}]
         ["group-by"        #(group-by even? (map % src))        {false [1 3 5] true [2 4]} {false [1 3 5] true [20 4]}]
         ["group-by key fn" (fn [f] (group-by f src))            {1 [1] 2 [2] 3 [3] 4 [4] 5 [5]} {1 [1] 20 [2] 3 [3] 4 [4] 5 [5]}]
         ["frequencies"     #(frequencies (map % src))           {1 1 2 1 3 1 4 1 5 1} {1 1 20 1 3 1 4 1 5 1}]
         ["frequencies eduction" #(frequencies (eduction (map %) src)) {1 1 2 1 3 1 4 1 5 1} {1 1 20 1 3 1 4 1 5 1}]
         ["conj sorted-map"  (fn [f] (apply conj (sorted-map) (long-kv f))) (long-want 2) (long-want 20)]
         ["edn :readers"    (fn [f] (edn/read-string {:readers {'n (fn [x] (f x))}}
                                                     "{:a #n 1 :b #n 2 :c #n 3 :d #n 4 :e #n 5}"))
          {:a 1 :b 2 :c 3 :d 4 :e 5} {:a 1 :b 20 :c 3 :d 4 :e 5}]]]
  (check (str label " after return") [first second]
         (try (after-return build) (catch Throwable e [:threw (ex-message e)])))
  (check (str label " mid-fold") second
         (try (mid-fold build) (catch Throwable e [:threw (ex-message e)]))))

(when (zero? @fails) (println "INTO-REENTRY OK"))
