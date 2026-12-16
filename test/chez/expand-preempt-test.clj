;; A fiber is not preempted while Chez expands code (rt.ss sa-expand-around!).
;; One preempted partway through the expansion of a macro faulted with an
;; invalid memory reference, and every in-process compile expands jolt's
;; macros. Run eval from 200 fibers at the 100-tick quantum, where an
;; unprotected expansion lost a share of them on every run.
;; Run: bin/jolt run test/chez/expand-preempt-test.clj, or
;; `make expandpreempt`; prints "EXPAND-PREEMPT-TEST OK", and exits nonzero on a
;; failure.
(ns expand-preempt-test)
(require '[jolt.fibers :as f])

(def n 200)
(def failures (atom []))

(defn- body [i]
  `(loop [i# 0 acc# 0] (if (< i# ~'n) (recur (inc i#) (+ acc# (* i# i#) ~i)) acc#)))

(defn- on-fibers [label thunks]
  (f/set-preempt-ticks! 100)
  (let [rs (try (frequencies (mapv f/join (mapv (fn [t] (f/spawn #(try (t) true (catch Throwable e (.getMessage e))))) thunks)))
                (finally (f/set-preempt-ticks! nil)))]
    (when-not (= rs {true n})
      (swap! failures conj (str label ": want " (pr-str {true n}) " got " (pr-str rs))))))

(on-fibers (str n " fibers eval-ing a fn at 100 ticks")
           (mapv (fn [i] #((eval `(fn [~'n] ~(body i))) 20000)) (range n)))

(if (empty? @failures)
  (do (println "EXPAND-PREEMPT-TEST OK") (flush) (System/exit 0))
  (do (doseq [x @failures] (println "FAIL:" x))
      (println "EXPAND-PREEMPT-TEST FAILED:" (count @failures))
      (flush)
      (System/exit 1)))
