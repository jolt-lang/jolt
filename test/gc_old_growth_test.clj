;; The older generations' allowance, on a server-shaped workload: run by the
;; gcpolicy gate (Makefile) as `jolt run test/gc_old_growth_test.clj` with
;; JOLT_GC_TRIP_BYTES=16777216, so the nursery cannot hide the old generations.
;; Its own file because gc_policy_test.clj's 4m-ceiling invariant run sits
;; within KBs of the ceiling, and code added to that namespace moves it.
(ns gc-old-growth-test)

;; For the boot image: the older generations' allowance is sized from the
;; program's live set, not Chez's reading, which carries the static boot image no
;; collection frees. Counted, the allowance was the image's size plus live
;; (~90MB for a near-empty program, not the 64MB minimum), and a server whose
;; sessions outlive a few young collections piled that much dead data into the
;; oldest generation before a full collection ran. Each request makes garbage
;; and a session that lives for the next 20000; the heap is read every 500, and
;; the peak over the live set is the dead data plus at most a nursery.
(defn- sessions []
  (let [heap #(- (jolt.host/bytes-allocated) (jolt.host/static-memory-bytes))
        q (java.util.ArrayDeque.)
        peak (volatile! 0)]
    (System/gc)
    (println "allowance" (jolt.host/gc-old-growth-bytes))
    (dotimes [i 300000]
      (aget (long-array 4096) 0)
      (.addLast q (long-array 200))
      (when (> (.size q) 20000) (.removeFirst q))
      (when (zero? (rem i 500)) (vswap! peak max (heap))))
    (System/gc)
    (println "sessions" @peak (heap) (jolt.host/gc-trip-bytes) (.size q))))

(sessions)
