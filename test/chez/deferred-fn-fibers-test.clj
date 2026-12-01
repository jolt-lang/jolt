;; A deferred fn def (rt.ss jolt-make-deferred-fn) compiles on its first call,
;; and that call can come from a fiber. A fiber preempted partway through the
;; compile let another fiber on the same carrier thread into the compiler: an
;; invalid memory reference, and so did compiling on several threads at once
;; (in source mode, which is how CI runs bin/jolt). Deferred compiles now run
;; one at a time under a counted lock (rt.ss deferred-fn-compile).
;; Run: JOLT_NO_DEVCACHE=1 bin/jolt run test/chez/deferred-fn-fibers-test.clj, or
;; `make deferredfn`; the dev boot image does not show the failure. It
;; prints "DEFERRED-FN-FIBERS-TEST OK", and exits nonzero on a failure.
(ns deferred-fn-fibers-test)
(require '[jolt.fibers :as f])

;; enough first calls at once that an unprotected compile fails nearly every run
(def n-fns 200)

;; N-FNS defs, each loaded but not yet called, so each fiber below makes the first
;; call to its own and compiles it. A loop long enough that the quantum keeps
;; expiring while the fibers run.
(doseq [i (range n-fns)]
  (eval `(defn ~(symbol (str "g" i)) [n#]
           (loop [i# 0 acc# 0] (if (< i# n#) (recur (inc i#) (+ acc# (* i# i#) ~i)) acc#)))))

(f/set-preempt-ticks! 100)
(let [fibs (mapv (fn [i]
                   (f/spawn #(try ((resolve (symbol (str "deferred-fn-fibers-test/g" i))) 20000)
                                  true
                                  (catch Throwable t (.getMessage t)))))
                 (range n-fns))
      rs (frequencies (mapv f/join fibs))]
  (f/set-preempt-ticks! nil)
  (if (= rs {true n-fns})
    (do (println "DEFERRED-FN-FIBERS-TEST OK") (flush) (System/exit 0))
    (do (println "FAIL:" n-fns "fibers first-calling deferred fns at 100 ticks: want"
                 (pr-str {true n-fns}) "got" (pr-str rs))
        (flush)
        (System/exit 1))))
