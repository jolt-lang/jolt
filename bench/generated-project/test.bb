#!/usr/bin/env bb
;; Self-test suite for bench/generated-project:
;;   - Hunt-code parsing, presets, overrides, and error handling
;;   - Byte-for-byte generation determinism
;;   - Every preset generates valid readable Clojure + runnable oracle.bb
;;   - Optional --chez BIN and/or --blood BIN end-to-end oracle parity across
;;     representative presets, AOT cache reuse, and watch-stream semantic edits.
(ns generated-project.test
  (:require [babashka.fs :as fs]
            [babashka.process :as process]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [edamame.core :as edamame]))

(def kit (fs/parent (fs/absolutize *file*)))
(load-file (str (fs/path kit "generate.bb")))
(load-file (str (fs/path kit "oracle.bb")))
(alias 'gen 'generated-project.generate)
(alias 'features 'generated-project.features)
(alias 'oracle 'generated-project.oracle)
(alias 'prof 'generated-project.profiles)
(load-file (str (fs/path kit "profile-sweep.bb")))
(alias 'sweep 'generated-project.profile-sweep)
(load-file (str (fs/path kit "reload-bench.bb")))
(alias 'reload 'generated-project.reload-bench)

(defn parse-args [args]
  (loop [[a & more] args opts {:chez nil :blood nil}]
    (case a
      nil opts
      "--chez" (recur (rest more) (assoc opts :chez (let [v (first more)]
                                                      (or (some-> (fs/which v) fs/absolutize str) (str (fs/absolutize v))))))
      "--blood" (recur (rest more) (assoc opts :blood (str (fs/absolutize (first more)))))
      (throw (ex-info (str "Unknown arg: " a) {:arg a})))))

(defn assert! [cond msg]
  (when-not cond
    (throw (ex-info (str "ASSERTION FAILED: " msg) {}))))

(defn sh-ok [& args]
  (:out (process/check (apply process/sh args))))

(defn tree-hashes [dir]
  (into (sorted-map)
        (for [p (fs/glob dir "**")
              :when (fs/regular-file? p)
              :let [rel (str (fs/relativize dir p))]]
          [rel (String. (fs/read-all-bytes p) "UTF-8")])))

(defn check-readable-clj [dir]
  (doseq [f (fs/glob (fs/path dir "src") "**.clj")]
    (edamame/parse-string-all (slurp (str f)) {:all true :auto-resolve name})))

(defn delete-tree-safe! [p]
  (loop [tries 8]
    (let [ok? (try (fs/delete-tree p) true
                   (catch Exception _ false))]
      (when (and (not ok?) (pos? tries) (fs/exists? p))
        (Thread/sleep 50)
        (recur (dec tries))))))

(defn check-kernels [tmp bins]
  ;; Include empty filters, a partial partition, early termination, odd/even
  ;; validation, repeated memoized inputs and both branches of the catch.
  (let [ids (sort (keys features/axis-calls))
        cases (for [id ids [x salt] [[0 1] [1 2] [42 3] [18 5] [500005 5] [1000002 997]]]
                [id x salt])
        file (fs/file tmp "kernels.clj")
        source (str (:source (gen/api-file ids {})) "\n"
                    (str/join "\n" (for [[id x salt] cases]
                                     (pr-str (list 'println (list (features/call-name id) x salt))))))]
    (spit file source)
    (doseq [bin bins]
      (let [proc (process/process {:cmd [bin (str file)] :dir (str tmp)
                                   :out :string :err :string :shutdown process/destroy-tree})
            result (deref proc 60000 nil)]
        (when-not result (process/destroy-tree proc))
        (assert! (= 0 (:exit result)) (str bin " kernel run failed: " (or (:err result) "timeout")))
        (let [answers (str/split-lines (:out result))]
          (assert! (= (count cases) (count answers)) (str bin " incomplete kernel results"))
          (doseq [[[id x salt] answer] (map vector cases answers)]
            (assert! (= (oracle/api-result id x salt) (parse-long answer))
                     (str bin " " id " " x " " salt " got " answer))))))))

(defn run-binary-check [dir bin expected-42-1 expected-7-3 expected-work expected-pipe]
  (let [cdir (fs/create-temp-dir {:prefix "jolt-test-cache-"})
        cold [{:send "run 42 1" :expect expected-42-1}
              {:send "run 7 3" :expect expected-7-3}
              {:send "workers 42 2" :expect expected-work}
              {:send "pipelines 42 2" :expect expected-pipe}]]
    (try
      (doseq [commands [cold [(first cold)]]]
        (let [res (sweep/run-session (str dir) bin cdir commands 60)]
          (assert! (:ok res) (str bin " failed in " dir " with " (:error res)))))
      (finally
        (delete-tree-safe! cdir)))))

(defn check-reload-result [dir]
  (doseq [error ["error[read/eof]: EOF while reading"
                 "unexpected end of input; expected a closing delimiter"]]
    (assert! (reload/expected-reader-error? {:exit-before-ready 1 :error error}) "reader failure")
    (assert! (not (reload/expected-reader-error? {:exit-before-ready 139 :error error})) "reader crash"))
  (doseq [result [{:ok true}
                  {:error "Checksum mismatch"}
                  {:error "Timed out after 5s"}
                  {:exit-before-ready 1 :error "Unknown namespace"}
                  {:error "EOF while reading the measurement response"}]]
    (assert! (not (reload/expected-reader-error? result)) "unexpected watch failure"))
  (let [path (str (fs/path dir "summary.edn"))
        runtime {:tiers {:leaf-body {:count 1}} :errors []}
        summary {:runtimes {"blood" runtime "chez" runtime}}
        passed? (fn [exit]
                  (sweep/passed? {:blood {:ok true} :chez {:ok true}
                                  :reload (sweep/reload-result path [{:tier :leaf-body}] {:exit exit})}))]
    (assert! (not (passed? 1)) "missing reload report")
    (spit path (pr-str summary))
    (assert! (passed? 0) "complete reload report")
    (assert! (not (passed? 1)) "reload subprocess failed")
    (spit path (pr-str (assoc-in summary [:runtimes "blood" :errors] [{:step 0 :error "mismatch"}])))
    (assert! (not (passed? 0)) "failed reload edit")
    (spit path (pr-str (assoc-in summary [:runtimes "chez" :tiers] {})))
    (assert! (not (passed? 0)) "missing reload tier")))

(defn -main [args]
  (let [{:keys [chez blood]} (parse-args args)]
    (println "1. Testing hunt-code parser & presets...")
    (assert! (= "M1D1B1P1U1G1R1" (:code (prof/resolve-profile {}))) "default baseline")
    (assert! (= "M2D2B2P2U3G2R3" (:code (prof/resolve-profile {:preset "spa-penpot"}))) "preset")
    (assert! (= "M0D2B2P2U0G2R3J2" (:code (prof/resolve-profile {:preset "spa-penpot" :code "M0U0J2"}))) "override")
    (assert! (= "M1D1B1P1U1G1R1J2" (:code (prof/resolve-profile {:preset "jolt-fibers"}))) "jolt preset")
    (assert! (= [:M :D :B :P :U :G :R :J :T :C :S :F :E :V] prof/axis-order)
             "canonical segment order")
    (assert! (= (set prof/axis-order) (set (keys prof/axis-meta))) "axis inventory")
    (assert! (= 26 (count prof/presets)) "preset inventory")
    (assert! (= 8 (count prof/expanded-presets)) "expanded sweep")
    (assert! (empty? (:extensions (prof/resolve-profile {:preset "calibrated"}))) "implicit mix")
    (assert! (= {:T 3 :C 3} (:extensions (prof/resolve-profile {:code "c3-t3"}))) "partial override")
    (assert! (= {:T 0 :F 2 :E 1}
                (:extensions (prof/resolve-profile {:preset "transducer-evangelist" :code "E1-T0"})))
             "explicit zero overrides preset")
    (doseq [level (range 4)]
      (let [pairs (map #(str (name %) level) prof/axis-order)
            segs (prof/parse-code (str/join "-" (reverse pairs)))]
        (assert! (= (apply str pairs) (prof/format-code segs)) "canonical 14-axis code")
        (assert! (every? #(seq (get-in prof/axis-meta [% :levels level :label])) prof/axis-order)
                 "missing level label")))
    (doseq [[preset {:keys [code]}] prof/presets]
      (assert! (= (prof/parse-code code) (prof/parse-code (:code (prof/resolve-profile {:preset preset}))))
               (str "preset round trip " preset)))
    (doseq [bad ["T1-T2" "C9" "F3E" "V-" "X3" "S0S1"]]
      (assert! (try (prof/parse-code bad) false (catch Exception _ true)) (str "reject invalid code " bad)))
    (assert! (try (prof/parse-code "Z1") false (catch Exception _ true)) "reject invalid axis")
    (assert! (try (prof/parse-code "M4") false (catch Exception _ true)) "reject invalid level")

    (fs/with-temp-dir [tmp {:prefix "jolt-gen-test-"}]
      (check-reload-result tmp)
      (println "2. Testing byte-for-byte determinism...")
      (doseq [preset ["dsl-malli" "the-unspeakable"]
              :let [d1 (fs/path tmp (str preset "-a"))
                    d2 (fs/path tmp (str preset "-b"))]]
        (sh-ok "bb" (str (fs/path kit "generate.bb")) (str d1) "--seed" "42" "--lines" "3k" "--preset" preset)
        (sh-ok "bb" (str (fs/path kit "generate.bb")) (str d2) "--seed" "42" "--lines" "3k" "--preset" preset)
        (assert! (= (tree-hashes d1) (tree-hashes d2)) "determinism mismatch"))

      (println (format "3. Testing generation, syntax & oracle across all %d presets..." (count prof/presets)))
      (doseq [preset (sort (keys prof/presets))]
        (let [d (fs/path tmp (str "preset-" preset))]
          (sh-ok "bb" (str (fs/path kit "generate.bb")) (str d) "--seed" "42" "--lines" "2k" "--preset" preset)
          (check-readable-clj d)
          (let [m (edn/read-string (slurp (fs/file d "manifest.edn")))
                methods (features/axis-methods (get-in m [:profile :segments]))]
            (doseq [method methods]
              (assert! (pos? (get-in m [:api-call-sites method] 0))
                       (str preset " has no live call to " method))))
          (let [o1 (parse-long (str/trim (sh-ok {:dir (str d)} "bb" "oracle.bb" "42" "1")))
                o2 (parse-long (str/trim (sh-ok {:dir (str d)} "bb" "oracle.bb" "7" "3")))
                op (parse-long (str/trim (sh-ok {:dir (str d)} "bb" "oracle.bb" "--pipelines" "42" "2")))]
            (assert! (and (<= 0 o1 1000002) (<= 0 o2 1000002) (<= 0 op 1000002))
                     (str "oracle bounds on " preset)))))

      (when (or chez blood)
        (check-kernels tmp (remove nil? [chez blood]))
        (let [test-presets (into ["calibrated" "macro-hater" "macro-maxxer" "data-maxxer"
                            "compute-maxxer" "biz-maxxer" "proto-maxxer" "defmethod-maxxer"
                            "spa-penpot" "dsl-malli" "engine-datascript"
                            "jolt-fibers" "jolt-runtime-maxxer"] prof/expanded-presets)]
          (println (format "4. End-to-end oracle + AOT-cache parity across %d presets..." (count test-presets)))
          (doseq [preset test-presets]
            (let [d (fs/path tmp (str "preset-" preset))
                  o1 (parse-long (str/trim (sh-ok {:dir (str d)} "bb" "oracle.bb" "42" "1")))
                  o2 (parse-long (str/trim (sh-ok {:dir (str d)} "bb" "oracle.bb" "7" "3")))
                  ow (parse-long (str/trim (sh-ok {:dir (str d)} "bb" "oracle.bb" "--workers" "42" "2")))
                  op (parse-long (str/trim (sh-ok {:dir (str d)} "bb" "oracle.bb" "--pipelines" "42" "2")))]
              (when chez
                (run-binary-check d chez o1 o2 ow op))
              (when blood
                (run-binary-check d blood o1 o2 ow op))
              (println (format "   OK %-20s (42,1=%d  7,3=%d  work=%d  pipe=%d)" preset o1 o2 ow op)))))

        (println "5. Testing watch-stream semantic mutations & AOT cache invalidation...")
        (let [d (fs/path tmp "wstream-check")]
          (sh-ok "bb" (str (fs/path kit "generate.bb")) (str d) "--seed" "42" "--lines" "3k"
                 "--preset" "watch-chaos" "--watch-steps" "8")
          (let [cmd (cond-> ["bb" (str (fs/path kit "reload-bench.bb")) (str d) "--watch-stream"]
                      blood (into ["--blood" blood])
                      chez (into ["--chez" chez]))]
            (print (apply sh-ok cmd)))))

      (println "ALL TESTS PASSED."))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (-main *command-line-args*))
