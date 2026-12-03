(ns jolt-fuzz.self-test
  "Self-tests of the fuzzer: make fuzzcheck.

  The pure parts (generation, normalization, classification, shrink
  candidates) are checked directly. The canonical rendering is checked end to
  end: the fixture forms must render identically on JVM Clojure and on jolt,
  or every comparison built on it is noise."
  (:require [jolt-fuzz.gen :as gen]
            [jolt-fuzz.compare :as cmp]
            [jolt-fuzz.shrink :as shrink]
            [jolt-fuzz.exec :as exec]
            [babashka.fs :as fs]
            [clojure.string :as str]))

(def failures (atom []))
(defmacro check [label expr]
  `(let [v# (try ~expr (catch Throwable t# t#))]
     (when-not (true? v#)
       (swap! failures conj [~label v#]))))

(defn- pure-checks []
  ;; generation: deterministic per seed, and every form reads back
  (check "same seed, same batch" (= (gen/batch 42 50) (gen/batch 42 50)))
  (check "different seeds differ" (not= (gen/batch 42 50) (gen/batch 43 50)))
  (check "every form reads" (every? #(some? (read-string %)) (gen/batch 7 300)))

  ;; normalization and buckets
  (check "identity hashes normalize" (= (cmp/normalize "clojure.lang.LazySeq@1f") "clojure.lang.LazySeq@H"))
  (check "BigInt suffix normalizes" (= (cmp/normalize "[1N 2]") "[1 2]"))
  (check "module suffix normalizes"
         (= (cmp/normalize "class A cannot be cast to class B (A and B are in module java.base of loader 'bootstrap')")
            "class A cannot be cast to class B"))
  (check "equal values agree" (nil? (cmp/bucket "[1 2]" "[1 2]")))
  (check "differing values" (= :value (cmp/bucket "1" "2")))
  (check "last-place double is ulp" (= :ulp (cmp/bucket "[0.07540943945664189]" "[0.07540943945664187]")))
  (check "jolt throw" (= :jolt-throws (cmp/bucket "1" "!THROW Exception Exception \"x\"")))
  (check "jvm throw" (= :jvm-throws (cmp/bucket "!THROW Exception Exception \"x\"" "1")))
  (check "same root class agrees"
         (nil? (cmp/bucket "!THROW A ArithmeticException \"a\"" "!THROW B ArithmeticException \"b\"")))
  (check "jolt hang" (= :jolt-hang (cmp/bucket "1" "!HANG")))
  (check "both hang agree" (nil? (cmp/bucket "!HANG" "!CRASH")))
  (check "overflow is documented"
         (= :overflow-promotes
            (:rule (cmp/classify "(inc 9223372036854775807)"
                                 "!THROW ArithmeticException ArithmeticException \"integer overflow\""
                                 "9223372036854775808"))))
  (check "a filed finding is known, not new"
         (let [c (cmp/classify "(bit-test 1 -5)" "true"
                               "!THROW ClassCastException ClassCastException \"x\"")]
           (and (nil? (:rule c)) (= :gh-2010-bit-index-mask (:known c)))))
  (check "an undocumented divergence has no rule"
         (let [c (cmp/classify "(f)" "1" "2")] (and (nil? (:rule c)) (nil? (:known c)))))

  ;; shrink candidates
  (let [cs (set (shrink/candidates '(inc (+ 1 2))))]
    (check "hoists a subform" (contains? cs '(+ 1 2)))
    (check "drops an argument" (contains? cs '(inc (+ 1))))
    (check "replaces with a literal" (contains? cs '(inc 0))))
  (check "drops a map entry" (contains? (set (shrink/candidates '(f {:a 1 :b 2}))) '(f {:b 2}))))

(defn- rendering-checks
  "The fixture renders alike on both runtimes."
  []
  (let [work (str (fs/create-temp-dir))
        batch (str exec/here "/fixtures/canon-agree.edn")
        n (count (remove str/blank? (str/split-lines (slurp batch))))
        jvm (exec/run-batch :jvm batch n work)
        jolt (exec/run-batch :jolt batch n work)]
    (check "fixture ran on the JVM" (= n (count jvm)))
    (check "fixture ran on jolt" (= n (count jolt)))
    (doseq [i (range n)]
      (check (str "fixture line " i " renders alike: " (jvm i) " / " (jolt i))
             (= (jvm i) (jolt i))))))

(defn -main []
  (pure-checks)
  (rendering-checks)
  (shutdown-agents)
  (if (seq @failures)
    (do (doseq [[l v] @failures]
          (println "FAIL:" l (if (instance? Throwable v) (ex-message v) (pr-str v))))
        (println (count @failures) "failure(s)")
        (System/exit 1))
    (do (println "all tests passed") (System/exit 0))))
