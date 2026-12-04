;; Memory a burst made the heap hold goes back to the OS at the young
;; collections after it: run by the gcpolicy gate (Makefile) as `jolt run
;; test/gc_release_test.clj` with JOLT_GC_TRIP_BYTES=16777216. A request burst
;; is ~50MB that lives through a few young collections and dies short of the
;; oldest generation (under the old generations' allowance, so no full
;; collection runs); the program then churns with almost nothing live, as a
;; server between bursts does. Chez
;; returned free memory only at a collection of its oldest generation, which
;; the policy runs when the heap in use doubles, so the total stayed at the
;; burst's peak (a web app held 195MB with 15MB in use).
(ns gc-release-test)

(defn- total [] (.totalMemory (Runtime/getRuntime)))

(defn- churn [n]
  (dotimes [_ n] (aget (long-array 4096) 0)))

(defn- burst []
  (let [held (java.util.ArrayList.)]
    (dotimes [_ 50] (.add held (byte-array (* 1024 1024))))
    (churn 8000)
    (.size held)))

(burst)
(churn 20000)
(let [peak (total)]
  (churn 40000)
  (println "release" peak (total)))
