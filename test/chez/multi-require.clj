;; test/chez/multi-require.clj — one require of several unloaded namespaces.
;;
;; (:require [a] [b] [c] ...) loads its targets one after another, in the order
;; written, on the thread that asked: a namespace's top level has run to its
;; end before the next target starts. Loading them any other way shows, so each
;; scenario pins what the caller can see:
;;
;;   A. A target that fails. Its error is the one raised, every target before
;;      it ran once, and no target after it is started -- a later target that
;;      would fail too never gets to.
;;   B. Two targets fail. The earlier one's error is raised and the later one
;;      never runs.
;;   C. A target that requires a namespace the CALLER is in the middle of
;;      loading (main requires [a] [b] [c]; a requires main). That is re-entry:
;;      the require returns and the target carries on. Covers a namespace
;;      further up the caller's stack and a target's own dependency reaching
;;      back as well.
;;   D. Two targets that require each other. The cycle is broken at the require
;;      that leads back to the EARLIER target, so the later one runs to its end
;;      inside the earlier one and the earlier one can use it.
;;   E. A target that fans out again (its own ns form requires several), with
;;      its targets reaching back to the outer caller, to itself, and into a
;;      cycle with a sibling of the outer require.
;;
;; Every scenario also checks the ORDER the top levels ran in and that each ran
;; on the requiring thread.
;;
;; Run: jolt run test/chez/multi-require.clj  (wired into smoke.sh, which runs
;; it twice over one AOT cache: a namespace loaded from the cache must leave
;; what the same namespace compiled from source left). MULTIREQ_ROOT names the
;; directory the namespaces are written under, so both runs load the same files.

(ns multi-require)

(defn- cause-message [e]
  (str (.getMessage (loop [t e] (if-let [c (ex-cause t)] (recur c) t)))))

(def tmp-root
  (or (System/getenv "MULTIREQ_ROOT")
      (str (System/getProperty "java.io.tmpdir") "/jolt-multireq-" (System/currentTimeMillis))))

;; Each generated namespace's top level, in the order they ran, with the thread
;; it ran on.
(def trail (atom []))
(defn ran! [nm] (swap! trail conj [nm (Thread/currentThread)]))
(defn- ran [nm] (count (filter #(= nm (first %)) @trail)))
(defn- order-of [prefix]
  (mapv #(subs (first %) (count prefix)) (filter #(.startsWith ^String (first %) prefix) @trail)))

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
       "(multi-require/ran! \"" nm "\")\n"
       (apply str (map #(str % "\n") forms))))

(defn- def-ns! [nm requires & forms] (write-ns! nm (apply src nm requires forms)))

;; [:ok value] or [:err message]
(defn- attempt [f]
  (try [:ok (f)] (catch Throwable e [:err (cause-message e)])))

(defn- value-of [ns-name var-name]
  (some-> (find-ns (symbol ns-name)) (ns-resolve (symbol var-name)) deref))

(defn- order-failures [prefix want]
  (let [got (order-of prefix)]
    (when-not (= want got)
      [(str "top levels should have run in the order " (pr-str want) ", ran " (pr-str got))])))

(defn- thread-failures [prefix]
  (let [me (Thread/currentThread)
        other (remove #(identical? me (second %))
                      (filter #(.startsWith ^String (first %) prefix) @trail))]
    (when (seq other)
      [(str "top levels ran off the requiring thread: " (pr-str (mapv first other)))])))

;; --- A: a failing target ------------------------------------------------------
(defn- write-a! []
  (doseq [i [1 2 4 6 7 8]]
    (def-ns! (str "multireq.e.e" i) [] (str "(def v " i ")")))
  (def-ns! "multireq.e.e3" [] "(throw (ex-info \"e3 boom\" {}))")
  (def-ns! "multireq.e.e5" [] "(throw (ex-info \"e5 boom\" {}))"))

(defn- failing-target-failures []
  (let [names (mapv #(str "multireq.e.e" %) (range 1 9))
        r (attempt #(apply require (map (fn [n] [(symbol n)]) names)))]
    (map #(str "A: " %)
         (concat
           (cond
             (= :ok (first r)) ["a require whose third target throws returned normally"]
             (not (re-find #"e3 boom" (second r)))
             [(str "the error raised should be the first failing target's (e3 boom), got: "
                   (second r))])
           (order-failures "multireq.e." ["e1" "e2" "e3"])
           (thread-failures "multireq.e.")
           (when-not (= [1 2 nil] [(value-of "multireq.e.e1" "v") (value-of "multireq.e.e2" "v")
                                   (value-of "multireq.e.e4" "v")])
             ["the targets before the failing one should be loaded and the ones after it not"])))))

;; --- B: two failing targets ---------------------------------------------------
(defn- write-b! []
  (def-ns! "multireq.f.f1" [] "(throw (ex-info \"f1 boom\" {}))")
  (def-ns! "multireq.f.f2" [] "(throw (ex-info \"f2 boom\" {}))")
  (def-ns! "multireq.f.f3" [] "(def v 3)"))

(defn- first-failure-failures []
  (let [r (attempt #(require '[multireq.f.f1] '[multireq.f.f2] '[multireq.f.f3]))]
    (map #(str "B: " %)
         (concat
           (cond
             (= :ok (first r)) ["a require whose first target throws returned normally"]
             (not (re-find #"f1 boom" (second r)))
             [(str "the error raised should be the earliest failing target's in source"
                   " order (f1 boom), got: " (second r))])
           (order-failures "multireq.f." ["f1"])
           (thread-failures "multireq.f.")))))

;; --- C: targets that require what the caller is loading ----------------------
(defn- write-c! []
  (def-ns! "multireq.c.top" ["multireq.c.main"] "(def v multireq.c.main/v)")
  (def-ns! "multireq.c.main" ["multireq.c.a" "multireq.c.b" "multireq.c.c"]
           "(def v (+ multireq.c.a/v multireq.c.b/v multireq.c.c/v))")
  (def-ns! "multireq.c.a" ["multireq.c.main"] "(def v 1)")
  (def-ns! "multireq.c.b" ["multireq.c.top"] "(def v 2)")
  (def-ns! "multireq.c.c" ["multireq.c.d"] "(def v (+ 10 multireq.c.d/v))")
  (def-ns! "multireq.c.d" ["multireq.c.main" "multireq.c.top"] "(def v 4)"))

(defn- caller-cycle-failures []
  (let [r (attempt #(require 'multireq.c.top))]
    (map #(str "C: " %)
         (if (= :err (first r))
           [(str "a require cycle through the caller's load stack raised: " (second r))]
           (concat
             ;; a namespace's ran! follows its ns form, so each is recorded once
             ;; everything it requires has run
             (order-failures "multireq.c." ["a" "b" "d" "c" "main" "top"])
             (thread-failures "multireq.c.")
             (when-not (= 17 (value-of "multireq.c.top" "v"))
               [(str "expected multireq.c.top/v = 17, got " (pr-str (value-of "multireq.c.top" "v")))]))))))

;; --- D: two targets that require each other ----------------------------------
;; a is the earlier target. a reaches its require of b, b loads to its end (its
;; require of a is the re-entry), and a then uses b/foo.
(defn- write-d! []
  (def-ns! "multireq.s.main" ["multireq.s.a" "multireq.s.b"]
           "(def v [multireq.s.a/x (multireq.s.b/foo)])")
  (def-ns! "multireq.s.a" [] "(require '[multireq.s.b :as b])" "(def x (b/foo))")
  (def-ns! "multireq.s.b" [] "(require 'multireq.s.a)" "(defn foo [] 42)"))

(defn- sibling-cycle-failures []
  (let [r (attempt #(require 'multireq.s.main))]
    (map #(str "D: " %)
         (if (= :err (first r))
           [(str "two targets that require each other raised: " (second r))]
           (concat
             (order-failures "multireq.s." ["a" "b" "main"])
             (thread-failures "multireq.s.")
             (when-not (= [42 42] (value-of "multireq.s.main" "v"))
               [(str "expected [42 42], got " (pr-str (value-of "multireq.s.main" "v")))]))))))

;; --- E: a target that fans out again -----------------------------------------
;; main requires [p q]. p requires [x y z]: x requires main (the outer caller),
;; y requires p (its own caller), z requires q, and q requires p. q loads inside
;; z, with p part-loaded, and z then reads q/v.
(defn- write-e! []
  (let [n (fn [s] (str "multireq.n." s))]
    (def-ns! (n "main") [(n "p") (n "q")] (str "(def v [" (n "p") "/v " (n "q") "/v])"))
    (def-ns! (n "p") [(n "x") (n "y") (n "z")]
             (str "(def v (+ " (n "x") "/v " (n "y") "/v " (n "z") "/v))"))
    (def-ns! (n "x") [(n "main")] "(def v 1)")
    (def-ns! (n "y") [(n "p")] "(def v 2)")
    (def-ns! (n "z") [(n "q")] (str "(def v (+ 100 " (n "q") "/v))"))
    (def-ns! (n "q") [(n "p")] "(def v 7)")))

(defn- nested-failures []
  (let [r (attempt #(require 'multireq.n.main))]
    (map #(str "E: " %)
         (if (= :err (first r))
           [(str "a nested fan-out with cycles raised: " (second r))]
           (concat
             (order-failures "multireq.n." ["x" "y" "q" "z" "p" "main"])
             (thread-failures "multireq.n.")
             (when-not (= [110 7] (value-of "multireq.n.main" "v"))
               [(str "expected [110 7], got " (pr-str (value-of "multireq.n.main" "v")))]))))))

(defn- clean-up! []
  (doseq [f @written] (try (.delete f) (catch Throwable _ nil)))
  ;; the directories, deepest first
  (doseq [d (->> @written (map #(.getParentFile %)) distinct
                 (sort-by #(count (str %))) reverse)]
    (try (.delete d) (catch Throwable _ nil)))
  (try (.delete (java.io.File. (str tmp-root "/multireq"))) (catch Throwable _ nil))
  (try (.delete (java.io.File. tmp-root)) (catch Throwable _ nil)))

(defn -main []
  (write-a!)
  (write-b!)
  (write-c!)
  (write-d!)
  (write-e!)
  (jolt.host/set-source-roots! (vec (cons tmp-root (jolt.host/source-roots))))
  (let [failures (-> []
                     (into (failing-target-failures))
                     (into (first-failure-failures))
                     (into (caller-cycle-failures))
                     (into (sibling-cycle-failures))
                     (into (nested-failures)))]
    (when-not (System/getenv "MULTIREQ_ROOT") (clean-up!))
    (if (seq failures)
      (do (doseq [f failures] (println "FAIL:" f))
          (println "MULTI-REQUIRE FAILED")
          (System/exit 1))
      (println "MULTI-REQUIRE OK"
               "targets load in the order written on the requiring thread, a failing"
               "target stops the require where it failed, requires back into the"
               "caller's stack and between targets finish, nested fan-out finishes"))))

(-main)

(shutdown-agents)
