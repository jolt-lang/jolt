;; A fiber is not preempted while Chez expands code (rt.ss sa-expand-around!).
;; One preempted partway through the expansion of a macro faulted with an
;; invalid memory reference, and every in-process compile expands jolt's
;; macros: a plain eval run on fibers, and the first call of a fn def compiled
;; on its first call (rt.ss jolt-make-deferred-fn). Both are run here from 200
;; fibers at the 100-tick quantum, where an unprotected expansion lost a share
;; of them on every run. The hazard is worst on a macro's first expansions, so
;; each case runs in a process of its own, named by the argument.
;; Run: bin/jolt run test/chez/expand-preempt-test.clj eval|deferred, or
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

;; a plain eval of a fn form, compiled and called on each fiber
(defn- eval-case []
  (on-fibers (str n " fibers eval-ing a fn at 100 ticks")
             (mapv (fn [i] #((eval `(fn [~'n] ~(body i))) 20000)) (range n))))

;; defs loaded but not yet called, so each fiber's call compiles its own
(defn- deferred-case []
  (doseq [i (range n)]
    (eval `(defn ~(symbol (str "g" i)) [~'n] ~(body i))))
  (let [gs (mapv (fn [i] @(resolve (symbol (str "expand-preempt-test/g" i)))) (range n))]
    (on-fibers (str n " fibers first-calling deferred fns at 100 ticks")
               (mapv (fn [g] #(g 20000)) gs))))

(case (first *command-line-args*)
  "eval" (eval-case)
  "deferred" (deferred-case)
  (swap! failures conj (str "name a case, eval or deferred, not " (pr-str (first *command-line-args*)))))

(if (empty? @failures)
  (do (println "EXPAND-PREEMPT-TEST OK") (flush) (System/exit 0))
  (do (doseq [x @failures] (println "FAIL:" x))
      (println "EXPAND-PREEMPT-TEST FAILED:" (count @failures))
      (flush)
      (System/exit 1)))
