;; JOLT_GC_POLICY=chez (scheme-adapter-runtime.ss sa-gc-install-stock-collect!)
;; still wakes the Cleaner after a collection: its handler once ran the
;; collection without the wakeup every other handler has, so no Cleaner action
;; ran until something called System/gc. Run by `make cleaner` with
;; JOLT_GC_POLICY=chez. cli.ss installs no collector policy, so this does.
(ns cleaner-stock-policy-test
  (:require [jolt.scheme :as s])
  (:import [java.lang.ref Cleaner]))

(s/eval-string "(jolt-install-gc-policy!)")

(def fired (atom 0))

(let [c (Cleaner/create)]
  (dotimes [_ 20]
    (.register c (Object.) (reify Runnable (run [_] (swap! fired inc))))))

;; no System/gc: only the collections allocation brings on
(loop [i 0]
  (when (and (< i 300) (zero? @fired))
    (dotimes [_ 20000] (vec (range 20)))
    (Thread/sleep 5)
    (recur (inc i))))

(assert (pos? @fired) "no Cleaner action ran after the collections JOLT_GC_POLICY=chez scheduled")
(println "CLEANER-STOCK-POLICY OK" @fired)
