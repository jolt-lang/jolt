;; A continuation captured by user code running inside into or vec (a lazy
;; seq's mapping fn, a self-reducing source's reduce) and resumed later sees the
;; output as it was at capture time: after the call returned, and from further
;; along the same fold. into and vec fold onto an immutable list whenever the
;; source can run user code, and build the target once at the end (seq.ss
;; into-acc). Transducer into is covered by trace-smoke.sh's re-entry builds.
(ns into-reentry-test (:require [jolt.scheme :as scheme]))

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
         ["vec lazy"        #(vec (map % src))                   [1 2 3 4 5] [1 20 3 4 5]]]]
  (check (str label " after return") [first second] (after-return build))
  (check (str label " mid-fold") second (mid-fold build)))

(when (zero? @fails) (println "INTO-REENTRY OK"))
