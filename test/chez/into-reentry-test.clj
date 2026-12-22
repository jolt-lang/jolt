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

;; Code handed the accumulator (a source's own reduce gets it as init, a
;; transducer step as its acc) can use it as the JVM's transient: these folds
;; hand it a functional transient, whose ops answer new ones.
(defn reducible [g] (reify clojure.lang.IReduceInit (reduce [_ f init] (g f init))))
(def poke (reducible (fn [f t] (f (f (conj! t :a) :b) :c))))
(check "into: a reduce that conj!es into init" [:a :b :c] (into [] poke))
(check "into #{}: a reduce that conj!es into init" #{:a :b :c} (into #{} poke))
(check "vec: a reduce that conj!es into init" [:a :b :c] (vec poke))
(check "set: a reduce that conj!es into init" #{:a :b :c} (set poke))
(check "mapv: a reduce that conj!es into init" [:a "B" "C"] (mapv #(if (keyword? %) (.toUpperCase (name %)) %) poke))
(check "frequencies: a reduce that assoc!es a count into init" {:x 2.5}
       (frequencies (reducible (fn [f t] (f (assoc! t :x 1.5) :x)))))
(check "group-by: a reduce that assoc!es a bucket into init" {true [0 :k] false ["s"]}
       (group-by keyword? (reducible (fn [f t] (f (f (assoc! t true [0]) :k) "s")))))
(check "into: a reduce reads count and get through init" [:a 1 :a]
       (into [] (reducible (fn [f t] (let [t (conj! t :a)] (f (f t (count t)) (get t 0)))))))
(check "into with an xform whose step conj!es into acc" [:pre 1 :pre 2]
       (into [] (fn [rf] (fn ([a] (rf a)) ([a x] (rf (conj! a :pre) x)))) [1 2]))
(check "into with an xform whose step reads count" [0 1 2]
       (into [] (fn [rf] (fn ([a] (rf a)) ([a x] (rf a (count a))))) [5 5 5]))
(check "into {} with an xform whose step assoc!es" {:seen true 1 2}
       (into {} (fn [rf] (fn ([a] (rf a)) ([a x] (rf (assoc! a :seen true) x)))) [[1 2]]))
(check "the accumulator a source's reduce sees is a transient" [true]
       (into [] (reducible (fn [f t] (f t (instance? clojure.lang.ITransientCollection t))))))
(check "into (sorted-set) from a reduce gets the coll itself, as on the JVM" #{1 2}
       (into (sorted-set) (reducible (fn [f t] (f (f t 2) 1)))))

(when (zero? @fails) (println "INTO-REENTRY OK"))
