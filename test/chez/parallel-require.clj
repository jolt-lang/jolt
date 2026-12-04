;; test/chez/parallel-require.clj — one require of several unloaded namespaces.
;;
;; (:require [a] [b] [c] ...) loads its unloaded targets on the calling thread
;; and on worker threads (loader.ss ldr-preload-targets!). What the caller sees
;; has to be what it saw when it loaded them one after another, and two things
;; broke that:
;;
;;   A. A target that fails. The workers used to swallow the throw and leave it
;;      to a second, sequential load to raise again, so the failing namespace's
;;      top level ran twice, the targets after it were loaded anyway, and a
;;      second failing target's effects stood with its error never reported.
;;      Now each namespace runs at most once, the error that surfaces is the
;;      earliest failing target's in source order, and nothing after a failed
;;      target is started once the failure is known.
;;   B. Two targets fail, the later one first. The earlier one's error is still
;;      the one raised.
;;   C. A target that requires a namespace the CALLER is in the middle of
;;      loading (main requires [a] [b] [c]; a requires main). One thread treats
;;      that as re-entry and carries on. A worker saw a load held by another
;;      thread and waited for it, while that thread waited for the worker, and
;;      nothing noticed until the loader's 120 second watchdog. Covers a
;;      namespace further up the caller's stack and a target's own dependency
;;      reaching back as well.
;;   D. Two targets that require each other. The cycle has to be broken, and
;;      broken where one thread breaks it -- at the require that leads back to
;;      the EARLIER target -- whichever thread happens to wait first; broken at
;;      the other end, the earlier target runs on with its dependency
;;      half-defined. Both orders of arrival are forced, then left to race.
;;   E. A target that fans out again (its own ns form requires several), with
;;      its targets reaching back to the outer caller, to itself, and into a
;;      cycle with a sibling of the outer preload.
;;
;; Every scenario runs under a deadline of a few seconds: a stall is a failure
;; here, not a wait for the watchdog.
;;
;; The forced orders use gates in the loaded namespaces, which wait for another
;; target to reach a point. They only make sense while the targets really load
;; in parallel, so they are off (no wait) when JOLT_PARALLEL_REQUIRE turns the
;; preload off and when PARREQ_WARM is set -- smoke.sh's second pass over the
;; same AOT cache, where a cached target is loaded by the caller afterwards
;; rather than by a worker. Every property but "nothing later was started" is
;; checked in all three modes.
;;
;; Run: jolt run test/chez/parallel-require.clj  (wired into smoke.sh)

(ns parallel-require)

(defn- cause-message [e]
  (str (.getMessage (loop [t e] (if-let [c (ex-cause t)] (recur c) t)))))

(def tmp-root (str (System/getProperty "java.io.tmpdir") "/jolt-parreq-" (System/currentTimeMillis)))

(def preload-off?
  (contains? #{"0" "1" "false" "no" "off"}
             (some-> (System/getenv "JOLT_PARALLEL_REQUIRE") .toLowerCase)))
(def warm? (some? (System/getenv "PARREQ_WARM")))
(def gate-ms (if (or preload-off? warm?) 0 3000))
(def deadline-ms 10000)

;; How many times each generated namespace's top level ran.
(def runs (atom {}))
(defn ran! [nm] (swap! runs update nm (fnil inc 0)))
(defn- ran [nm] (get @runs nm 0))

(def flags (atom #{}))
(defn flag! [k] (swap! flags conj k))
;; Wait for another target to reach FLAG!, then a little longer so that what it
;; does next (raise, or start waiting on a load) has happened too.
(defn await-flag [k]
  (loop [waited 0]
    (cond (contains? @flags k) (Thread/sleep 100)
          (>= waited gate-ms) nil
          :else (do (Thread/sleep 2) (recur (+ waited 2))))))

(def written (atom []))
(defn- write-ns! [nm body]
  (let [rel (-> nm (.replace "." "/") (.replace "-" "_"))
        f (java.io.File. (str tmp-root "/" rel ".clj"))]
    (.mkdirs (.getParentFile f))
    (spit (str f) body)
    (swap! written conj f)))

(defn- src [nm requires & forms]
  (str "(ns " nm
       (when (seq requires)
         (str " (:require " (apply str (interpose " " (map #(str "[" % "]") requires))) ")"))
       ")\n"
       "(parallel-require/ran! \"" nm "\")\n"
       (apply str (map #(str % "\n") forms))))

(defn- def-ns! [nm requires & forms] (write-ns! nm (apply src nm requires forms)))

(defn- deref-timeout [f ms]
  (let [done (atom false) out (atom nil)]
    (future (reset! out (deref f)) (reset! done true))
    (loop [waited 0]
      (cond @done [:ok @out]
            (>= waited ms) [:timeout nil]
            :else (do (Thread/sleep 5) (recur (+ waited 5)))))))

;; Run F on a thread of its own under the deadline: [:ok value], [:err message]
;; or [:timeout nil].
(defn- attempt [f]
  (let [[s r] (deref-timeout (future (try [:ok (f)] (catch Throwable e [:err (cause-message e)])))
                             deadline-ms)]
    (if (= :timeout s) [:timeout nil] r)))

(defn- value-of [ns-name var-name]
  (some-> (find-ns (symbol ns-name)) (ns-resolve (symbol var-name)) deref))

(defn- more-than-once [names]
  (let [twice (filter #(> (ran %) 1) names)]
    (when (seq twice)
      [(str "top level ran more than once: "
            (pr-str (mapv (fn [n] [n (ran n)]) twice)))])))

(defn- not-once [names]
  (let [bad (remove #(= 1 (ran %)) names)]
    (when (seq bad)
      [(str "top level should have run exactly once: "
            (pr-str (mapv (fn [n] [n (ran n)]) bad)))])))

;; --- A: a failing target ------------------------------------------------------
;; e3 fails at once; e1, e2 and e4 are still loading when it does (the gate), so
;; with the default four threads nothing is free to take e5..e8 before the
;; failure is known, and none of them may start. e5 would fail too.
(defn- write-a! []
  (doseq [i [1 2 4]]
    (def-ns! (str "parreq.e.e" i) [] "(parallel-require/await-flag :e3-threw)" (str "(def v " i ")")))
  (def-ns! "parreq.e.e3" [] "(parallel-require/flag! :e3-threw)" "(throw (ex-info \"e3 boom\" {}))")
  (def-ns! "parreq.e.e5" [] "(throw (ex-info \"e5 boom\" {}))")
  (doseq [i [6 7 8]]
    (def-ns! (str "parreq.e.e" i) [] (str "(def v " i ")"))))

(defn- failing-target-failures []
  (let [names (mapv #(str "parreq.e.e" %) (range 1 9))
        r (attempt #(apply require (map (fn [n] [(symbol n)]) names)))
        later (subvec names 4)]
    (concat
      (cond
        (= :timeout (first r)) ["A: a require with a failing target hung"]
        (= :ok (first r)) ["A: a require whose third target throws returned normally"]
        (not (re-find #"e3 boom" (second r)))
        [(str "A: the error raised should be the first failing target's (e3 boom), got: "
              (second r))])
      (map #(str "A: " %) (more-than-once names))
      (map #(str "A: " %) (not-once (subvec names 0 3)))
      ;; only where the order is forced: a target that had already started when
      ;; e3 failed is allowed to finish
      (when-not warm?
        (let [started (filter #(pos? (ran %)) later)]
          (when (seq started)
            [(str "A: targets after the failing one were started after it failed: "
                  (pr-str (vec started)))]))))))

;; --- B: the later target fails first -----------------------------------------
(defn- write-b! []
  (def-ns! "parreq.f.f1" [] "(parallel-require/await-flag :f2-threw)" "(throw (ex-info \"f1 boom\" {}))")
  (def-ns! "parreq.f.f2" [] "(parallel-require/flag! :f2-threw)" "(throw (ex-info \"f2 boom\" {}))")
  (def-ns! "parreq.f.f3" [] "(def v 3)"))

(defn- first-failure-failures []
  (let [names ["parreq.f.f1" "parreq.f.f2" "parreq.f.f3"]
        r (attempt #(require '[parreq.f.f1] '[parreq.f.f2] '[parreq.f.f3]))]
    (concat
      (cond
        (= :timeout (first r)) ["B: a require with two failing targets hung"]
        (= :ok (first r)) ["B: a require whose first target throws returned normally"]
        (not (re-find #"f1 boom" (second r)))
        [(str "B: the error raised should be the earliest failing target's in source"
              " order (f1 boom), got: " (second r))])
      (map #(str "B: " %) (more-than-once names))
      (map #(str "B: " %) (not-once ["parreq.f.f1"])))))

;; --- C: targets that require what the caller is loading ----------------------
(defn- write-c! []
  (def-ns! "parreq.c.top" ["parreq.c.main"] "(def v parreq.c.main/v)")
  (def-ns! "parreq.c.main" ["parreq.c.a" "parreq.c.b" "parreq.c.c"]
           "(def v (+ parreq.c.a/v parreq.c.b/v parreq.c.c/v))")
  (def-ns! "parreq.c.a" ["parreq.c.main"] "(def v 1)")
  (def-ns! "parreq.c.b" ["parreq.c.top"] "(def v 2)")
  (def-ns! "parreq.c.c" ["parreq.c.d"] "(def v (+ 10 parreq.c.d/v))")
  (def-ns! "parreq.c.d" ["parreq.c.main" "parreq.c.top"] "(def v 4)"))

(defn- caller-cycle-failures []
  (let [names (mapv #(str "parreq.c." %) ["top" "main" "a" "b" "c" "d"])
        r (attempt #(require 'parreq.c.top))]
    (case (first r)
      :timeout [(str "C: targets that require a namespace their caller is loading did not"
                     " finish in " deadline-ms "ms; a worker is waiting on the thread that"
                     " waits for it")]
      :err [(str "C: a require cycle through the caller's load stack raised: " (second r))]
      (concat
        (map #(str "C: " %) (not-once names))
        (when-not (= 17 (value-of "parreq.c.top" "v"))
          [(str "C: expected parreq.c.top/v = 17, got " (pr-str (value-of "parreq.c.top" "v")))])))))

;; --- D: two targets that require each other ----------------------------------
;; a is the earlier target. One thread loads a, reaches its require of b, loads
;; b (whose require of a is the re-entry) to the end, and a then uses b/foo.
;; LATE says which of the two is held back until the other has gone ahead and
;; is waiting on it, so that each in turn is the one that closes the cycle.
(defn- write-d! [tag late]
  (let [p (str "parreq.s" tag)
        a (str p ".a") b (str p ".b")
        entered (fn [who] (str "(parallel-require/flag! :" tag who ")"))
        held (fn [who] (str "(parallel-require/await-flag :" tag who ")"))]
    (def-ns! (str p ".main") [a b] (str "(def v [" a "/x (" b "/foo)])"))
    (def-ns! a []
             (case late :a (held "b") :b (entered "a") "")
             (str "(require '[" b " :as b])")
             "(def x (b/foo))")
    (def-ns! b []
             (case late :a (entered "b") :b (held "a") "")
             (str "(require '" a ")")
             "(defn foo [] 42)")))

(def d-cases (concat [["a" :a] ["b" :b]] (map (fn [i] [(str "r" i) nil]) (range 6))))

(defn- sibling-cycle-failures []
  (mapcat
    (fn [[tag _]]
      (let [p (str "parreq.s" tag)
            r (attempt #(require (symbol (str p ".main"))))]
        (case (first r)
          :timeout [(str "D/" tag ": two targets that require each other did not finish in "
                         deadline-ms "ms")]
          :err [(str "D/" tag ": two targets that require each other raised: " (second r))]
          (concat
            (map #(str "D/" tag ": " %) (not-once [(str p ".main") (str p ".a") (str p ".b")]))
            (when-not (= [42 42] (value-of (str p ".main") "v"))
              [(str "D/" tag ": expected [42 42], got " (pr-str (value-of (str p ".main") "v")))])))))
    d-cases))

;; --- E: a target that fans out again -----------------------------------------
;; main requires [p q]. p requires [x y z]: x requires main (the outer caller),
;; y requires p (its own caller), z requires q, and q requires p. One thread
;; loads q inside z, with p part-loaded, and z then reads q/v.
(defn- write-e! [tag]
  (let [p (str "parreq.n" tag)
        n (fn [s] (str p "." s))]
    (def-ns! (n "main") [(n "p") (n "q")] (str "(def v [" (n "p") "/v " (n "q") "/v])"))
    (def-ns! (n "p") [(n "x") (n "y") (n "z")]
             (str "(def v (+ " (n "x") "/v " (n "y") "/v " (n "z") "/v))"))
    (def-ns! (n "x") [(n "main")] "(def v 1)")
    (def-ns! (n "y") [(n "p")] "(def v 2)")
    (def-ns! (n "z") [(n "q")] (str "(def v (+ 100 " (n "q") "/v))"))
    (def-ns! (n "q") [(n "p")] "(def v 7)")))

(def e-tags (map str (range 6)))

(defn- nested-failures []
  (mapcat
    (fn [tag]
      (let [p (str "parreq.n" tag)
            names (mapv #(str p "." %) ["main" "p" "q" "x" "y" "z"])
            r (attempt #(require (symbol (str p ".main"))))]
        (case (first r)
          :timeout [(str "E/" tag ": a nested fan-out with cycles did not finish in "
                         deadline-ms "ms")]
          :err [(str "E/" tag ": a nested fan-out with cycles raised: " (second r))]
          (concat
            (map #(str "E/" tag ": " %) (not-once names))
            (when-not (= [110 7] (value-of (str p ".main") "v"))
              [(str "E/" tag ": expected [110 7], got " (pr-str (value-of (str p ".main") "v")))])))))
    e-tags))

(defn- clean-up! []
  (doseq [f @written] (try (.delete f) (catch Throwable _ nil)))
  ;; the directories, deepest first
  (doseq [d (->> @written (map #(.getParentFile %)) distinct
                 (sort-by #(count (str %))) reverse)]
    (try (.delete d) (catch Throwable _ nil)))
  (try (.delete (java.io.File. (str tmp-root "/parreq"))) (catch Throwable _ nil))
  (try (.delete (java.io.File. tmp-root)) (catch Throwable _ nil)))

(defn -main []
  (write-a!)
  (write-b!)
  (write-c!)
  (doseq [[tag late] d-cases] (write-d! tag late))
  (doseq [tag e-tags] (write-e! tag))
  (jolt.host/set-source-roots! (vec (cons tmp-root (jolt.host/source-roots))))
  (let [failures (-> []
                     (into (failing-target-failures))
                     (into (first-failure-failures))
                     (into (caller-cycle-failures))
                     (into (sibling-cycle-failures))
                     (into (nested-failures)))]
    (clean-up!)
    (if (seq failures)
      (do (doseq [f failures] (println "FAIL:" f))
          (println "PARALLEL-REQUIRE FAILED")
          ;; a scenario that timed out left a load stuck; do not wait for it
          (System/exit 1))
      (println "PARALLEL-REQUIRE OK"
               (cond preload-off? "(preload off)" warm? "(warm cache)" :else "(gated)")
               "a failing target runs once and raises in source order, requires"
               "back into the caller's stack and between targets finish,"
               "nested fan-out finishes"))))

(-main)

(shutdown-agents)
