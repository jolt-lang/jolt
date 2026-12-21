;; Memory a burst made the heap hold goes back to the OS at the young
;; collections after it: run by the gcpolicy gate (Makefile) as `jolt run
;; test/gc_release_test.clj` with JOLT_GC_TRIP_BYTES=16777216. A request burst
;; is ~80MB that lives through a few young collections, then dies; the program
;; then churns with almost nothing live, as a server between bursts does. Chez
;; returned free memory only at a collection of its oldest generation, which
;; the policy runs when the heap in use doubles, so the total stayed at the
;; burst's peak (a web app held 195MB with 15MB in use).
;;
;; The burst is past the older generations' 64MB allowance, so a full
;; collection runs while it is still live. That collection used to move every
;; survivor into the oldest generation, which young collections never take: the
;; burst died there and stayed counted as in use, so nothing was released
;; either (sa-collect-full!). It is that large for a second reason too: what the
;; heap keeps after the young collections release is up to twice the heap in
;; use plus a nursery (sa-young-release?), so the burst has to be well past that
;; for half its peak to be a fair bound.
(ns gc-release-test)

(defn- total [] (.totalMemory (Runtime/getRuntime)))

(defn- churn [n]
  (dotimes [_ n] (aget (long-array 4096) 0)))

(defn- burst []
  (let [held (java.util.ArrayList.)]
    (dotimes [_ 80] (.add held (byte-array (* 1024 1024))))
    (churn 8000)
    (.size held)))

(burst)
(churn 20000)
(let [peak (total)]
  (churn 40000)
  (println "release" peak (total)))
