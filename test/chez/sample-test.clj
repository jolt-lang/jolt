;; jolt.profile sampling gate — the sampler over the per-thread tick scheduler.
;; hot spins three times as long as cold, both under driver, so their shares of
;; the samples are compared with each other rather than with a wall clock. They
;; alternate (sample_fixture.clj), so noise in the clock lands on both.
;; Run: bin/jolt run test/chez/sample-test.clj (smoke.sh greps "SAMPLE-TEST OK").
(ns sample-test
  (:require [clojure.string :as str]
            [jolt.profile :as prof]
            [jolt.scheme :as scm]))

(def failures (atom []))
(defn check [label got want]
  (when-not (= got want)
    (swap! failures conj (str label ": want " (pr-str want) " got " (pr-str got)))))

(load-file "test/chez/fixtures/sample_fixture.clj")
(def driver (resolve 'sample-fixture/driver))
(def hot (resolve 'sample-fixture/hot))
(def n 20000000)

(defn row [rows sym] (first (filter #(= sym (:fn %)) rows)))

(check "not sampling at start" (prof/sampling?) false)
;; A first run before sampling: it is what makes jolt compile hot, cold and spin
;; with the optimizer, and that compile (with the load of the optimizer's own
;; code) was 12-15% of the samples, close to the fifth the loop's share allows.
(driver (quot n 10))
(check "sample! starts" (prof/sample! {:interval-ms 1}) true)
(check "sampling after sample!" (prof/sampling?) true)
(driver (* 2 n))
(prof/stop-sampling!)
(check "stopped" (prof/sampling?) false)

(def counts (prof/sample-counts))

(def hot-row (row counts 'sample-fixture/hot))
(def cold-row (row counts 'sample-fixture/cold))
(def spin-row (row counts 'sample-fixture/spin))
(def driver-row (row counts 'sample-fixture/driver))

(check "every fn on the path has a row"
       (every? some? [hot-row cold-row spin-row driver-row]) true)
(check "the loop is where the time is spent"
       (> (:self-ms spin-row) (* 0.8 (reduce + (map :self-ms counts)))) true)
(let [h (:total-ms hot-row) c (:total-ms cold-row)]
  (check (str "hot takes about three times cold (" h " / " c ")")
         (< 2.0 (/ h (max c 0.001)) 4.5) true))
(check "driver's total covers both"
       (>= (+ (:total-ms driver-row) 0.001)
           (* 0.95 (+ (:total-ms hot-row) (:total-ms cold-row))))
       true)
(check "rows carry the fixture file"
       (str/ends-with? (str (:file spin-row)) "sample_fixture.clj") true)
(check "rows carry the def line" (:line spin-row) 3)
(check "rows count samples" (pos? (:samples spin-row)) true)
(check "rows sorted by self time"
       (= (map :self-ms counts) (sort > (map :self-ms counts))) true)

;; The loop makes no out-of-line call, so every sample stops it at its own
;; interrupt check. A kernel carrying jolt's patches gives that check the
;; position of the loop's jump back to its head (chez-patches/0014), so the
;; hottest line is inside the loop body, 4-6; a kernel without it reads it at
;; spin's def line, 3. test/chez/trap-source-probe.ss asks the kernel; CI's
;; kernels all carry the patch (JOLT_REQUIRE_LOCKFREE_CHEZ).
(def patched-kernel?
  (= "#t" (scm/eval-string
           "(begin (load \"test/chez/trap-source-probe.ss\")
                   (if (trap-check-has-source?) \"#t\" \"#f\"))")))
(def lines (prof/sample-lines))
(let [{:keys [file line fn]} (first lines)
      loop-body? (or patched-kernel? (= "1" (System/getenv "JOLT_REQUIRE_LOCKFREE_CHEZ")))]
  (check (str "the hottest line is in the loop's " (if loop-body? "body" "fn") " (" line ")")
         (and (str/ends-with? (str file) "sample_fixture.clj")
              (if loop-body? (<= 4 line 6) (<= 3 line 7))
              (= fn 'sample-fixture/spin))
         true))

;; the stacks, root first, as collapsed lines
(def folded (with-out-str (prof/write-folded *out*)))
(check "folded stacks run root to leaf"
       (boolean (some #(str/includes? % "sample-fixture/driver;sample-fixture/hot;sample-fixture/spin ")
                      (str/split-lines folded)))
       true)
(check "folded lines end in a weight"
       (every? #(re-matches #".* \d+" %) (str/split-lines folded)) true)

(def report (with-out-str (prof/sample-report)))
(check "report names the loop" (str/includes? report "sample-fixture/spin") true)

;; A loop whose arithmetic leaves the fixnum fast path stops in the generic +
;; its expansion calls out to, and that call reads at the arithmetic's own line,
;; 30, rather than at the defn's (jolt-1q1xz): under 5% at the def line, 27.
;; Without the macros' positions about a third of the samples read there.
(prof/sample! {:interval-ms 1})
((resolve 'sample-fixture/ratio-spin) 3000000)
(prof/stop-sampling!)
(let [ratio-lines (filter #(= 'sample-fixture/ratio-spin (:fn %)) (prof/sample-lines))
      at (fn [l] (reduce + 0 (map :samples (filter #(= l (:line %)) ratio-lines))))]
  (check (str "samples in ratio-spin read at the arithmetic's line ("
              (at 30) " at 30, " (at 31) " at 31, " (at 27) " at 27)")
         (and (pos? (at 30)) (< (* 20 (at 27)) (+ (at 27) (at 30) (at 31)))) true))

;; another thread is sampled too, as its own thread
(prof/sample! {:interval-ms 1})
@(future (hot n))
(prof/stop-sampling!)
(def main-id (.getId (Thread/currentThread)))
(check "a future's thread is sampled"
       (boolean (some (fn [s] (and (not= main-id (:thread s))
                                   (some #(= 'sample-fixture/hot (:fn %)) (:stack s))))
                      (prof/samples)))
       true)

;; sample! starts over
(prof/sample! {:interval-ms 1})
(prof/stop-sampling!)
(check "a new run drops the old samples" (row (prof/sample-counts) 'sample-fixture/cold) nil)

(let [{:keys [result counts]} (prof/with-sampling {:interval-ms 1} (hot n))]
  (check "with-sampling returns the result" result (inc (* 3 (* 7/2 n))))
  (check "with-sampling returns the counts"
         (boolean (some #(= 'sample-fixture/spin (:fn %)) counts)) true))
(check "with-sampling stops" (prof/sampling?) false)

;; Threads that exist before sample! join it, whatever they are doing by then.
;; Each run gives its thread a fn nothing else runs in that run, and sample! drops
;; the run before it.
(def cold (resolve 'sample-fixture/cold))
(defn sampled-fn? [sym] (boolean (row (prof/sample-counts) sym)))

(def stop-spin (atom false))
(def spinning
  (doto (Thread. (fn [] (while (not @stop-spin) (cold 200000))))
    (.setDaemon true) (.start)))
(Thread/sleep 50)
(prof/sample! {:interval-ms 1})
(Thread/sleep 300)
(prof/stop-sampling!)
(reset! stop-spin true)
(.join spinning)
(check "a thread running flat out when sampling starts joins"
       (sampled-fn? 'sample-fixture/cold) true)

(def parked-gate (promise))
(def parked
  (doto (Thread. (fn [] @parked-gate (hot n)))
    (.setDaemon true) (.start)))
(Thread/sleep 50)
(prof/sample! {:interval-ms 1})
(deliver parked-gate true)
(.join parked)
(prof/stop-sampling!)
(check "a thread parked when sampling starts joins when it wakes"
       (sampled-fn? 'sample-fixture/hot) true)

@(future 1)
(Thread/sleep 50)
(prof/sample! {:interval-ms 1})
@(future (driver n))
(prof/stop-sampling!)
(check "a pool thread idle when sampling starts joins"
       (sampled-fn? 'sample-fixture/driver) true)

;; A fn that ends in a call has no frame while the callee runs. Compiled under
;; :frames it keeps it, and so does code loaded while sample! runs with
;; :keep-frames.
;; A stack of nothing but runtime plumbing reads as {:fn [runtime]}, not a symbol.
(defn tail-fns [stacks]
  (set (keep (fn [{s :fn}] (when (and (symbol? s) (= "sample-tail-fixture" (namespace s))) (name s)))
             (mapcat :stack stacks))))
(defn sample-outer []
  (prof/sample! {:interval-ms 1})
  (dotimes [_ 5] ((resolve 'sample-tail-fixture/outer) (* 2 n)))
  (prof/stop-sampling!)
  (prof/samples))

(load-file "test/chez/fixtures/sample_tail_fixture.clj")
(check "plain compiled callers that end in a call are not on the stack"
       (tail-fns (sample-outer)) #{"leaf"})

(check "instrument! :frames" (prof/instrument! :frames) true)
(check "instrument-mode :frames" (prof/instrument-mode) :frames)
(load-file "test/chez/fixtures/sample_tail_fixture.clj")
(prof/instrument! false)
(check "instrument! false clears :frames" (prof/instrument-mode) nil)
(check "code compiled under :frames keeps its callers"
       (tail-fns (sample-outer)) #{"leaf" "middle" "outer"})
(check ":frames keeps a loop's speed: recur is still a jump"
       ((resolve 'sample-tail-fixture/leaf) 10) 29)

(load-file "test/chez/fixtures/sample_tail_fixture.clj")
(prof/sample! {:interval-ms 1 :keep-frames true})
(check "sample! :keep-frames compiles code loaded while it runs with frames"
       (prof/instrument-mode) :frames)
(load-file "test/chez/fixtures/sample_tail_fixture.clj")
(dotimes [_ 5] ((resolve 'sample-tail-fixture/outer) (* 2 n)))
(prof/stop-sampling!)
(check "stop-sampling! ends the :keep-frames compile" (prof/instrument-mode) nil)
(check "code loaded under sample! :keep-frames keeps its callers"
       (tail-fns (prof/samples)) #{"leaf" "middle" "outer"})

;; An anonymous fn reads as Clojure demunges its class, ns/def/fn--n, with its
;; def's file; a core one too, where the def has no file.
(prof/sample! {:interval-ms 1})
(dotimes [_ 5] ((resolve 'sample-tail-fixture/folder) n))
(prof/stop-sampling!)
(def anon-names (map (comp str :fn) (prof/sample-counts)))
(check "no fn reads as a mangled jfn$ name"
       (filter #(str/starts-with? % "jfn$") anon-names) [])
(let [r (first (filter #(re-matches #"sample-tail-fixture/folder/fn--\d+" (str (:fn %)))
                       (prof/sample-counts)))]
  (check "an anonymous fn is named ns/def/fn--n" (some? r) true)
  (check "an anonymous fn carries its def's file"
         (str/ends-with? (str (:file r)) "sample_tail_fixture.clj") true)
  (check "an anonymous fn carries its def's line" (:line r) 15))

;; A clojure.core fn the runtime defines as a Chez procedure (mapv) reads by
;; its var, not by the Scheme definition's bare name.
(defn mapv-work [n] (dotimes [_ n] (mapv (fn [x] (* x x)) (range 2000))))
(prof/sample! {:interval-ms 1})
(mapv-work 3000)
(prof/stop-sampling!)
(let [names (set (map (comp str :fn) (prof/sample-counts)))]
  (check "a runtime clojure.core fn reads as clojure.core/<name>"
         (contains? names "clojure.core/mapv") true)
  (check "a runtime clojure.core fn does not read by its bare Scheme name"
         (contains? names "mapv") false))

(if (empty? @failures)
  (println "SAMPLE-TEST OK")
  (do (doseq [f @failures] (println "FAIL:" f))
      (println "SAMPLE-TEST FAILED:" (count @failures))))
;; the future above leaves a pool thread behind, which the exit waits on for its
;; keep-alive, as the JVM's does
(shutdown-agents)
