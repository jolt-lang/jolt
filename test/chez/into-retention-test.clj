;; A long lazy source of few distinct keys builds a map or set (into, set,
;; frequencies, zipmap) holding no more than the target and a bounded batch, as the
;; JVM's transient fold does: these folds gather what user code produces onto an
;; immutable list so a resumed continuation sees it as it was (seq.ss), and
;; flush that list into a persistent coll every batch. The fold's own fns sample
;; the live heap after a full collection as the source realizes.
(ns into-retention-test (:require [jolt.scheme :as scheme]))

(def collect (scheme/proc "collect"))
(def max-gen (scheme/proc "collect-maximum-generation"))
(def bytes-live (scheme/proc "bytes-allocated"))
(defn live-now [] (collect (max-gen)) (bytes-live))

(def n 2000000)
(def every 400000)
(def limit (* 12 1024 1024))
;; a sorted coll's batch is larger (host-table.ss sorted-pending)
(def sorted-limit (* 60 1024 1024))
(def fails (atom 0))

(defn retained [build]
  (let [peak (atom 0)
        base (live-now)
        sample (fn [x] (when (and (pos? x) (zero? (mod x every)))
                         (swap! peak max (- (live-now) base))))
        out (build (fn [x] (sample x) x))]
    [(count out) @peak]))

(doseq [[label build] [["into #{}"        (fn [g] (into #{} (map #(mod (g %) 10) (range n))))]
                       ["into {}"         (fn [g] (into {} (map (fn [x] [(mod (g x) 10) x]) (range n))))]
                       ["set"             (fn [g] (set (map #(mod (g %) 10) (range n))))]
                       ["frequencies"     (fn [g] (frequencies (map #(mod (g %) 10) (range n))))]
                       ["into sorted-map" (fn [g] (into (sorted-map) (map (fn [x] [(mod (g x) 10) x]) (range (* 2 n)))))]
                       ["zipmap"          (fn [g] (zipmap (map #(mod (g %) 10) (range n)) (range)))]
                       ["into #{} xform"  (fn [g] (into #{} (map #(mod (g %) 10)) (range n)))]
                       ["into #{} eduction" (fn [g] (into #{} (eduction (map #(mod (g %) 10)) (range n))))]
                       ["frequencies eduction" (fn [g] (frequencies (eduction (map #(mod (g %) 10)) (range n))))]]]
  (let [[cnt peak] (retained build)]
    (println (format "  %-22s %d keys, peak %.1f MB live over the start" label cnt (/ peak 1048576.0)))
    (when-not (and (= cnt 10) (< peak (if (= label "into sorted-map") sorted-limit limit)))
      (swap! fails inc)
      (println "into-retention FAIL:" label "count" cnt "peak bytes" peak))))

(when (zero? @fails) (println "INTO-RETENTION OK"))
