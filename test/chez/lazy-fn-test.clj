(ns lazy-fn-test)

(def failures (atom []))
(defn chk [label ok] (when-not ok (swap! failures conj label)))

(chk "lazy IR is a source-carrying leaf"
     (empty? (jolt.ir/node-problems
               {:op :lazy-fn :arities [] :src-form '(fn* [x] x) :reenv {}})))
(chk "lazy loading is enabled by its opt-in flag"
     (true? (jolt.host/lazy-fn-enabled?)))

(if (empty? @failures)
  (println "LAZY-FN OK")
  (doseq [f @failures] (println "FAIL:" f)))
