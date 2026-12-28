(ns blood-gate.projects
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(alias 'policy 'blood-gate.policy)
(alias 'runtime 'blood-gate.runtime)
(alias 'sweep 'generated-project.profile-sweep)
(alias 'prof 'generated-project.profiles)
(alias 'oracle 'generated-project.oracle)
(alias 'reload 'generated-project.reload-bench)

(def opts {:warmup 2 :iters 10 :pipe-iters 5 :timeout 300})
(def profile-metrics
  {:cold-ms [:load 1] :warm-cache-ms [:load 1]
   :exec-iter-ms [:execution 1] :work-iter-ms [:execution 1] :pipe-iter-ms [:execution 1]
   :cold-rss-mb [:rss 1] :warm-rss-mb [:rss 1]})
(def watch-steps 12)

(defn read-edn [dir file] (edn/read-string (slurp (fs/file dir file))))

(defn expectations [dir]
  (let [model (read-edn dir "model.edn")
        answers {:exp-1 (oracle/expected model 42 1)
                 :exp-N (oracle/expected model 42 (:iters opts))
                 :exp-work (oracle/expected-workers model 42 (:iters opts))
                 :exp-pipe (oracle/expected-pipelines model 42 (:pipe-iters opts))}]
    ;; The stock runner permits nil to mean "do not check".
    (policy/ensure! (every? integer? (vals answers)) "Missing oracle answer" answers)
    answers))

(defn generate! [dir {:keys [preset lines seed tasks]}]
  (runtime/command! runtime/root
                (cond-> ["bb" (str (fs/path sweep/kit "generate.bb")) (str dir)
                         "--preset" preset "--lines" lines "--seed" (str seed)]
                  (tasks :watch) (into ["--watch-steps" (str watch-steps) "--watch-errors"])))
  (let [m (read-edn dir "manifest.edn")
        g (:generator-options m)]
    (policy/ensure! (and (= preset (get-in m [:profile :preset])) (= seed (:seed g))
                         (= (:lines g) (* 1000 (parse-long (str/replace lines "k" ""))))
                         (pos-int? (:code-lines m)) (pos-int? (:worker-namespaces m)) (:pipelines g))
                    "Incomplete or mismatched generated workload" {:preset preset :options g})
    m))

(defn profile! [{:keys [dir bins expected id]} role probe?]
  (let [cache (fs/create-temp-dir {:prefix "blood-gate-cache-"})]
    (try
      (let [res (sweep/measure-one-runtime (str dir) (bins role)
                                          (assoc opts :profile-boot? probe?) expected cache)]
        (policy/ensure! (:ok res) "Generated workload failed"
                        {:project id :runtime role :failure res})
        res)
      (finally (sweep/delete-tree-safe! cache)))))

(defn profile-job [{:keys [id] :as ctx}]
  {:id (str "profile/" id) :rounds 3 :metrics profile-metrics
   :measure (fn [role requested]
              ;; Preserve warmups, GC and batch order even on a one-row recheck.
              (update-vals (select-keys (profile! ctx role false) requested) vector))})

(defn boot-counters [err]
  (let [fields (re-seq #"\b(ns_count|cache_hits|cache_misses|total_allocs|jit_compiled|jit_entries)=(\d+)\b"
                       err)
        counters (into {} (map (fn [[_ k v]] [(keyword k) (parse-long v)]) fields))]
    (policy/ensure! (and (= 6 (count fields) (count counters))
                         (every? nat-int? (vals counters))
                         (= (:ns_count counters) (+ (:cache_hits counters) (:cache_misses counters)))
                         (every? #(pos? (counters %)) [:ns_count :total_allocs :jit_compiled :jit_entries]))
                    "Incomplete boot counters or inactive JIT" counters)
    counters))

(defn check-counters! [id floor base cand]
  (let [n (get-in base [:cold :ns_count])
        hits (get-in base [:warm :cache_hits])]
    (doseq [probe [base cand]]
      (policy/ensure! (and (= n (get-in probe [:cold :ns_count]) (get-in probe [:warm :ns_count]))
                           (zero? (get-in probe [:cold :cache_hits]))
                           (>= (get-in probe [:warm :cache_hits]) hits)
                           (or (nil? floor) (and (= n (second floor)) (>= hits (first floor)))))
                      "AOT cache coverage changed" {:project id :floor floor :baseline base :actual probe}))
    (doseq [phase [:cold :warm]
            :let [b (base phase) c (cand phase)
                  context {:project id :phase phase :baseline b :candidate c}]]
      (policy/ensure! (<= (:total_allocs c) (* 1.10 (:total_allocs b)))
                      "VM allocations grew by more than 10%" context)
      (policy/ensure! (>= (:jit_compiled c) (* 0.90 (:jit_compiled b)))
                      "JIT compilation count fell by more than 10%" context))))

(defn probe! [{:keys [id cache] :as ctx}]
  ;; Profiling stays out of all timed launches.
  (let [probe #(update-vals (:boot (profile! ctx % true)) boot-counters)
        base (probe :baseline)
        cand (probe :candidate)]
    (check-counters! id (get cache id) base cand)
    (println "  Verified cache hits" (get-in cand [:warm :cache_hits]) "/"
             (get-in cand [:warm :ns_count]) "and JIT/allocation counters")
    {:baseline base :candidate cand}))

(defn validate-plan! [watch? plan n]
  (let [{:keys [steps inputs initial-expected]} plan]
    (policy/ensure! (and (pos-int? n) (= n (count steps)) (= (range n) (map :step steps))
                         (every? #(and (keyword? (:tier %)) (seq (:edits %))) steps))
                    "Missing or malformed edit plan" {:expected n :steps (mapv :tier steps)})
    (when-not watch?
      (policy/ensure! (not-any? :expect-error steps) "Reload steps must succeed" {}))
    (when watch?
      (policy/ensure!
       (and (= [[42 1] [0 1]] inputs)
            (every? #(and (= #{"42,1" "0,1"} (set (keys %))) (every? integer? (vals %)))
                    (cons initial-expected (map :expected steps)))
            (some :expect-error steps)
            (every? #(boolean? (:expect-error %)) steps)
            (every? (fn [{:keys [step expect-error]}]
                      (or (not expect-error)
                          (#{:error-recovery :macro-error-recovery} (:tier (get steps (inc step))))))
                    steps))
       "Incomplete watch oracle or missing error recovery" {:inputs inputs :tiers (mapv :tier steps)}))))

(defn rss-key [tier]
  (keyword (str (name tier) "-rss-mb")))

(defn replay-steps [watch? steps requested]
  ;; Reload edits are independent. Watch edits accumulate, so a recheck
  ;; must replay the prefix leading to the last requested observation.
  (let [tiers (set requested)
        needed (filterv (fn [{:keys [tier]}] (or (tiers tier) (tiers (rss-key tier)))) steps)]
    (if watch? (subvec steps 0 (if (seq needed) (inc (:step (peek needed))) 0)) needed)))

(defn edit-samples [{:keys [id dir bins expected]} watch? plan role requested]
  (let [steps (replay-steps watch? (:steps plan) requested)
        plan (assoc plan :steps steps)
        samples (atom [])
        observe! (fn [row]
                   (policy/ensure! (and (nil? (:error row)) (or (not watch?) (:pass? row)))
                                   "Edit failed" {:project id :runtime role :edit row})
                   (swap! samples conj row))
        summary (if watch?
                  (reload/bench-watch-stream-for-bin (str dir) (name role) (bins role)
                                                     plan (:timeout opts) observe!)
                  (reload/bench-reload-plan-for-bin (str dir) (name role) (bins role)
                                                    plan 1 (:timeout opts) (:exp-1 expected) observe!))
        timed (remove :expect-error @samples)
        counts (frequencies (map :tier (remove :expect-error steps)))]
    (policy/ensure! (and (= (range (count steps)) (map :step @samples))
                         (= (map :tier steps) (map :tier @samples))
                         (= counts (update-vals (:tiers summary) :count))
                         (if watch? (and (= (count steps) (:steps summary) (:passed summary))
                                         (empty? (:failed summary)))
                             (empty? (:errors summary))))
                    "Incomplete edit replay" {:project id :runtime role :summary summary :expected counts})
    (let [values (if watch?
                   {:initial-ms [(:initial-ms summary)] :initial-rss-mb [(:initial-mb summary)]}
                   {:cold-ms [(:cold-ms summary)] :cold-rss-mb [(:cold-mb summary)]
                    :warm-noop-ms [(:warm-noop-ms summary)] :warm-noop-rss-mb [(:warm-noop-mb summary)]})
          time-key (if watch? :load-ms :ms)]
      (select-keys
       (reduce (fn [m {:keys [tier rss-mb] :as r}]
                 (-> m (update tier (fnil conj []) (time-key r))
                     (update (rss-key tier) (fnil conj []) rss-mb)))
               values timed)
       requested))))

(defn edit-metrics [watch? steps]
  (let [loads (if watch?
                {:initial-ms [:load 1] :initial-rss-mb [:rss 1]}
                {:cold-ms [:load 1] :cold-rss-mb [:rss 1]
                 :warm-noop-ms [:load 1] :warm-noop-rss-mb [:rss 1]})]
    (reduce-kv (fn [m tier n] (assoc m tier [:reload n] (rss-key tier) [:rss n]))
               loads (frequencies (map :tier (remove :expect-error steps))))))

(defn edit-job [{:keys [id dir manifest preset expected] :as ctx} task]
  (let [watch? (= task :watch)
        plan (read-edn dir (if watch? "watch-stream.edn" "reload-plan.edn"))
        n (if watch? watch-steps
              (get-in (prof/resolve-profile {:preset preset}) [:reload :plan-steps]))
        steps (:steps plan)]
    (policy/ensure! (and (= n ((if watch? :watch-stream-steps :reload-plan-steps) manifest))
                         (= (:hunt-code manifest) (:hunt-code plan)) (= preset (:preset plan))
                         (or (not watch?) (= (:exp-1 expected) (get-in plan [:initial-expected "42,1"]))))
                    "Unexpected edit plan" {:project id :task task})
    (validate-plan! watch? plan n)
    {:id (str (name task) "/" id) :rounds 3
     :metrics (edit-metrics watch? steps)
     :steps (mapv #(select-keys % [:step :tier :expect-error :expected]) steps)
     :measure (partial edit-samples ctx watch? plan)}))

(defn run-project! [ctx {:keys [id tasks] :as spec} submit!]
  (let [dir (fs/create-temp-dir {:prefix "blood-gate-project-"})]
    (try
      (println "Generating" id (sort tasks))
      (flush)
      (let [manifest (generate! dir spec)
            env (merge ctx spec {:dir dir :manifest manifest :expected (expectations dir)})
            info (merge spec (select-keys manifest [:code-lines :worker-namespaces :hunt-code :generator-sha256])
                        {:expected (:expected env)})]
        (when (tasks :guards) (submit! {:project info :counters (probe! env)}))
        (when (tasks :profile) (submit! (assoc (profile-job env) :project info)))
        (doseq [task [:reload :watch] :when (tasks task)]
          (submit! (assoc (edit-job env task) :project info))))
      (finally (sweep/delete-tree-safe! dir)))))
