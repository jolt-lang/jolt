#!/usr/bin/env bb
;; These tests use no clock, Blood compiler, network or installed Jolt binary.
(ns blood-gate.test
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is run-tests]]))

(load-file (str (fs/path (fs/parent (fs/parent (fs/absolutize *file*))) "blood-gate.bb")))
(alias 'gate 'blood-gate)
(alias 'policy 'blood-gate.policy)
(alias 'projects 'blood-gate.projects)
(alias 'micro 'blood-gate.micro)
(alias 'runtime 'blood-gate.runtime)
(alias 'reload 'generated-project.reload-bench)

(def config (edn/read-string (slurp (fs/file runtime/root "ci/blood-gate.edn"))))
(defn planned [& args] (gate/plan (gate/options args) config))
(defn quiet [f] (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)] (f)))

(deftest pinned-tree
  (with-redefs [runtime/output (fn [& args] (if (.endsWith (last args) "^{tree}")
                                              (:tree config) (:baseline config)))]
    (is (nil? (runtime/verify-pin! config)))
    (is (thrown? Exception (runtime/verify-pin! (assoc config :baseline "HEAD"))))
    (is (thrown? Exception (runtime/verify-pin! (assoc config :tree (:baseline config))))))
  (with-redefs [runtime/output (fn [& _] (throw (ex-info "missing" {})))]
    (is (thrown-with-msg? Exception #"checkout history" (runtime/verify-pin! config)))))

(deftest selections
  (let [quick (planned "quick") full (planned "full") stress (planned "stress")]
    (is (= {:cli 6 :warm 21 :gaps 17} (update-vals (:micro quick) count) (update-vals (:micro full) count)))
    (is (= 199 (reduce + (keep #(first (get-in config [:cache (:id %)])) (:projects quick)))))
    (is (= {"20k" 16 "10k" 4} (frequencies (map :lines (:projects full)))))
    (is (= {:guards 19 :profile 19 :watch 1 :reload 3} (frequencies (mapcat :tasks (:projects full)))))
    (is (= {["50k" 7] 16 ["200k" 13] 16}
           (frequencies (map (juxt :lines :seed) (:projects stress)))))
    (is (= ["200k/13/biz-maxxer"]
           (mapv :id (:projects (planned "stress" "--lines" "200k" "--suite" "watch")))))
    (is (= ["20k/7/calibrated"]
           (mapv :id (:projects (planned "quick" "--presets" "calibrated" "--seed" "7")))))
    (is (nil? (:micro (planned "quick" "--suite" "guards"))))
    (doseq [args [["full" "--case" "typo"] ["quick" "--suite" "watch"]
                  ["quick" "--presets" "calibrated,oops"] ["quick" "--suite" "micro" "--lines" "20k"]
                  ["quick" "--case" "cli" "--suite" "profile"] ["quick" "--presets" ""]
                  ["full" "--seed" "bad"] ["full" "--out"] ["full" "--unknown" "x"]]]
      (is (thrown? Exception (apply planned args)) (pr-str args)))
    (is (thrown? Exception (gate/validate-coverage! full [] {})))
    (is (thrown? Exception (micro/selected (dissoc (:checksums config) "fib 32") nil)))))

(defn sample-row [kind base cand chez accept]
  (let [job {:id "test" :rounds 3 :metrics {:row [kind 1]}
             :measure (fn [r _] {:row [({:baseline base :candidate cand :chez chez} r)]})}]
    (first (:rows (quiet #(policy/evaluate! job accept 0))))))

(deftest independent-ceilings
  (doseq [[kind [warn fail]] policy/budgets]
    (is (= :pass (:status (sample-row kind 1 warn 2 {}))))
    (is (= :warn (:status (sample-row kind 1 fail 2 {}))))
    (is (= [:baseline] (:confirmed (sample-row kind 1 (+ 0.00001 fail) 2 {})))))
  (is (= :pass (:status (sample-row :execution 125 125 100 {}))))
  (is (= [:chez] (:confirmed (sample-row :execution 125 125.00001 100 {}))))
  (is (= [:baseline :chez] (:confirmed (sample-row :load 100 200 100 {}))))
  (is (= {} (select-keys (get-in (sample-row :rss 100 100 1 {}) [:initial :ratios]) [:chez]))))

(deftest scoped-tradeoff
  (let [entry {:baseline (:baseline config) :row "test/row" :max-ratio 1.4 :reason "Reviewed change"}
        accepted #(policy/exceptions (assoc config :accept %))
        accept (accepted [entry])]
    (is (= :accepted (:status (sample-row :execution 100 120 200 accept))))
    (is (= [:chez] (:confirmed (sample-row :execution 100 130 100 accept))))
    (is (= [:baseline] (:confirmed (sample-row :execution 100 150 200 accept))))
    (is (= :fail (:status (sample-row :execution 100 120 200 (accepted [(assoc entry :row "test/other")])))))
    (doseq [invalid [[entry entry] [(assoc entry :baseline "old")] [(assoc entry :row "test/*")]
                     [(assoc entry :reason " ")] [(assoc entry :max-ratio ##Inf)]]]
      (is (thrown? Exception (accepted invalid))))))

(deftest focused-confirmation
  (let [calls (atom [])
        measure (fn [role ks]
                  (swap! calls conj [role (set ks)])
                  (select-keys {:steady [100] :spike [(if (and (= role :candidate) (<= (count @calls) 9))
                                                        118 100)]} ks))
        result (quiet #(policy/evaluate! {:id "a" :measure measure :rounds 3
                                          :metrics {:steady [:execution 1] :spike [:execution 1]}} {} 0))
        [steady spike] (:rows result)]
    (is (= [:pass :noise] (mapv :status [steady spike])))
    (is (= 15 (count @calls)))
    (is (= (reverse (first (:order result))) (second (:order result))))
    (is (= #{[:baseline #{:spike}] [:candidate #{:spike}]} (set (drop 9 @calls))))
    (is (= [[118] [118] [118]] (get-in spike [:initial :samples :candidate])))
    (is (= 1.0 (get-in spike [:recheck :ratios :baseline])))))

(deftest fail-closed
  (doseq [bad [{} {:k [0]} {:k [nil]} {:k [-1]} {:k [##NaN]} {:k [##Inf]} {:k [1 2]} {:k [1] :x [1]}]]
    (let [calls (atom 0)]
      (is (thrown? Exception (policy/evaluate! {:id "a" :metrics {:k [:micro 1]} :rounds 3
                                               :measure (fn [_ _] (swap! calls inc) bad)} {} 0)))
      (is (= 1 @calls))))
  (let [answers {"demo" 42}]
    (is (= {"demo" [101 102]} (micro/warm-samples answers "SAMPLE|demo|101|42\nSAMPLE|demo|102|42\n")))
    (doseq [out ["BENCH|demo|3|2|42" "SAMPLE|demo|1|7\nSAMPLE|demo|2|42" "SAMPLE|extra|1|42"]]
      (is (thrown? Exception (micro/warm-samples answers out))))))

(deftest deterministic-counters
  (let [cold "cache_hits=0 cache_misses=50 ns_count=50 total_allocs=1000 jit_compiled=100 jit_entries=40"
        probe {:cold (projects/boot-counters cold)
               :warm (projects/boot-counters (str "cache_hits=48 cache_misses=2 ns_count=50 "
                                                   "total_allocs=200 jit_compiled=98 jit_entries=5"))}
        check #(projects/check-counters! "macro-hater" [48 50] probe %)]
    (is (nil? (check probe)))
    (is (nil? (check (-> probe (assoc-in [:warm :total_allocs] 220)
                               (assoc-in [:cold :jit_compiled] 90)))))
    (is (thrown? Exception (projects/boot-counters "")))
    (is (thrown? Exception (projects/boot-counters (str cold " cache_hits=0"))))
    (is (thrown-with-msg? Exception #"JIT compilation" (check (assoc-in probe [:cold :jit_compiled] 89))))
    (is (thrown-with-msg? Exception #"allocations" (check (assoc-in probe [:warm :total_allocs] 221))))
    (doseq [[path value] [[[:warm :cache_hits] 12] [[:warm :ns_count] 49] [[:cold :cache_hits] 1]
                          [[:warm :jit_compiled] 80]]]
      (is (thrown? Exception (check (assoc-in probe path value)))))))

(def fake-answers {"42,1" 17 "0,1" 3})
(def stream
  {:inputs [[42 1] [0 1]] :initial-expected fake-answers
   :steps (mapv (fn [i tier] {:step i :tier tier :expect-error (= :syntax-error tier)
                              :expected fake-answers
                              :edits [{:op :append :path "demo" :append (str i)}]})
                (range) [:leaf :syntax-error :error-recovery :leaf :hub])})

(deftest plans-and-rechecks
  (is (nil? (projects/validate-plan! true stream 5)))
  (doseq [broken [(update stream :steps pop) (update stream :initial-expected dissoc "0,1")
                  (assoc-in stream [:steps 0 :expected "42,1"] nil)
                  (assoc-in stream [:steps 2 :tier] :leaf)
                  (assoc-in stream [:steps 2 :step] 3)]]
    (is (thrown? Exception (projects/validate-plan! true broken 5))))
  (is (= [0 3] (mapv :step (projects/replay-steps false (:steps stream) [:leaf]))))
  (is (= [0 1 2 3] (mapv :step (projects/replay-steps true (:steps stream) [:leaf]))))
  (is (= [0 1 2 3] (mapv :step (projects/replay-steps true (:steps stream) [:leaf-rss-mb]))))
  (let [metrics (projects/edit-metrics true (:steps stream))]
    (is (= [:reload 2] (:leaf metrics)))
    (is (= [:rss 2] (:leaf-rss-mb metrics)))
    (is (not (contains? metrics :syntax-error))))
  (fs/with-temp-dir [dir]
    (let [file (fs/file dir "demo")
          _ (spit file "initial")
          ctx {:id "test" :dir dir :bins {:candidate "jolt"}}
          calls (atom 0)
          replay #(projects/edit-samples ctx true stream :candidate [:leaf :leaf-rss-mb])]
      (with-redefs [reload/run-load-and-verify
                    (fn [_ _ _ checks _]
                      (is (= [[42 1 17] [0 1 3]] checks))
                      (if (= 3 (swap! calls inc))
                        {:ok false :exit-before-ready 1 :error "EOF while reading"}
                        {:ok true :load-ms @calls :rss-mb (* 2 @calls)}))]
        (is (= {:leaf [2 5] :leaf-rss-mb [4 10]} (replay)))
        (is (= "initial" (slurp file))))
      (reset! calls 0)
      (with-redefs [reload/run-load-and-verify
                    (fn [& _] (if (= 2 (swap! calls inc))
                                {:ok false :error "Checksum mismatch"}
                                {:ok true :load-ms 1}))]
        (is (thrown-with-msg? Exception #"Edit failed" (replay)))
        (is (= 2 @calls))
        (is (= "initial" (slurp file))))
      (with-redefs [reload/bench-watch-stream-for-bin (fn [& _] {:steps 4 :passed 4 :tiers {}})]
        (is (thrown? Exception (replay)))))))

(deftest end-to-end-exit-status
  ;; Exercise selection, run order, validation, decision, report and main.
  ;; Only the compiler and external CLI are replaced.
  (fs/with-temp-dir [tmp]
    (let [out (str (fs/path tmp "result.edn"))
          args ["quick" "--case" "trivial (+ 1 2)" "--out" out]
          run (fn [f]
                (let [attempt (atom 0)
                      exit (with-redefs [gate/exclusive-run! gate/execute!
                                         runtime/runtimes! (constantly {})
                                         micro/invoke! (fn [_ role _]
                                                         (if (= role :candidate)
                                                           (f (swap! attempt inc))
                                                           {:out "3\n" :ns 100}))]
                             (quiet #(gate/-main args)))
                      result (edn/read-string (slurp out))]
                  [exit (:status result) (get-in result [:groups 0 :rows 0 :status]) @attempt]))]
      (is (= [0 :pass :pass 8] (run (constantly {:out "3\n" :ns 100}))))
      (is (= [1 :fail :fail 15] (run (constantly {:out "3\n" :ns 130}))))
      (is (= [0 :pass :noise 15] (run (fn [n] {:out "3\n" :ns (if (<= n 8) 130 100)}))))
      (is (= [2 :error nil 1] (run (constantly {:out "4\n" :ns 100}))))
      (is (= [2 :error nil 2] (run (constantly {:out "3\n" :ns nil})))))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (let [{:keys [fail error]} (run-tests 'blood-gate.test)]
    (System/exit (if (zero? (+ fail error)) 0 1))))
