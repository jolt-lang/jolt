;; A continuation captured by user code running inside into or vec (a lazy
;; seq's mapping fn, a self-reducing source's reduce) and resumed later sees the
;; output as it was at capture time: after the call returned, and from further
;; along the same fold. into and vec fold onto an immutable list whenever the
;; source can run user code, and build the target once at the end (seq.ss
;; into-acc). Transducer into is covered by trace-smoke.sh's re-entry builds.
(ns into-reentry-test (:require [jolt.scheme :as scheme]))

(def capture (scheme/proc "call/cc"))
(def fails (atom 0))

(defn subs* [s] (if (> (count s) 300) (str (subs s 0 300) "...") s))
(defn check [label expected actual]
  (when-not (= expected actual)
    (swap! fails inc)
    (println "into-reentry FAIL:" label "expected" (subs* (pr-str expected)) "got" (subs* (pr-str actual)))))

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

;; A map or set target flushes its gathered elements into a persistent coll
;; every batch (seq.ss into-acc-batch); a continuation captured before a flush
;; and resumed after one, or after the call returned, still sees its own state.
(def big 10000)
(defn big-mid-fold [build]
  (let [saved (atom nil) resumed (atom false)]
    (build (fn [x]
             (cond (= x 2) (capture (fn [k] (reset! saved k) x))
                   (and (= x 6000) (compare-and-set! resumed false true)) (@saved 20)
                   :else x)))))
(let [want1 (set (range big)) want2 (conj (disj (set (range big)) 2) 20)
      kv (fn [s] (into {} (map (fn [x] [x x])) s))]
  ;; mid-fold? is false where the user fn runs inside a lazy seq's realization:
  ;; escaping out of a chunk's realization and resuming an earlier continuation
  ;; ends the seq at that chunk (vec and doall too; bead jolt-pjrp), which is
  ;; the lazy seq's, not this fold's.
  (doseq [[label build first second mid-fold?]
          [["into #{} across a flush" #(into #{} (map % (range big))) want1 want2 false]
           ["into {} across a flush" #(into {} (map (fn [x] [x (% x)]) (range big)))
            (kv want1) (assoc (kv want1) 2 20) false]
           ["into #{} xform across a flush" #(into #{} (map %) (range big)) want1 want2 true]
           ["into {} xform across a flush" #(into {} (map (fn [x] [x (% x)])) (range big))
            (kv want1) (assoc (kv want1) 2 20) true]
           ["into #{} eduction across a flush" #(into #{} (eduction (map %) (range big))) want1 want2 true]]]
    (check (str label ", after return") [first second]
           (try (after-return build) (catch Throwable e [:threw (ex-message e)])))
    (when mid-fold?
      (check (str label ", mid-fold") second
             (try (big-mid-fold build) (catch Throwable e [:threw (ex-message e)]))))))

(when (zero? @fails) (println "INTO-REENTRY OK"))
