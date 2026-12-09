(ns lazy-fn-test)

(def failures (atom []))
(defn chk [label ok] (when-not ok (swap! failures conj label)))

(chk "lazy IR is a source-carrying leaf"
     (empty? (jolt.ir/node-problems
               {:op :lazy-fn :arities [] :src-form '(fn* [x] x) :reenv {}})))
(chk "lazy loading is enabled by its opt-in flag"
     (true? (jolt.host/lazy-fn-enabled?)))

(def validate-ctx (jolt.host/ctx-for-ns "lazy-fn-test"))
(def validate-env (@#'jolt.analyzer/empty-env))
(defn validate [form]
  (@#'jolt.analyzer/validate-in validate-ctx form validate-env []))
(defn error-kind [form]
  (try
    (validate form)
    nil
    (catch Throwable _ :load-error)))

(def macro-runs (atom 0))
(def macro-env-has-x (atom false))
(defmacro counted [x]
  (swap! macro-runs inc)
  x)
(defmacro env-probe [x]
  (reset! macro-env-has-x (contains? &env 'x))
  x)
(defmacro bad-macro [x]
  (throw (ex-info "bad macro" {:form x})))
(def full-analysis-source (atom nil))
(defmacro full-analysis-probe [x]
  (reset! full-analysis-source
          (:src-form (jolt.analyzer/analyze-in
                       validate-ctx '(fn* [y] y) validate-env [])))
  x)
(def top-analysis-source (atom nil))
(defmacro top-analysis-probe [x]
  (reset! top-analysis-source
          (:src-form (jolt.analyzer/analyze validate-ctx '(fn* [y] y))))
  x)

(chk "validation returns a lazy fn leaf"
     (= :lazy-fn (:op (validate '(fn* [x] (inc x))))))
(def counted-validation (validate '(fn* [x] (counted x))))
(chk "validation expands a macro once"
     (= 1 @macro-runs))
(chk "reading a validation result does not expand its macro again"
     (and (= :lazy-fn (:op counted-validation))
          (= '(fn* [x] (counted x)) (:src-form counted-validation))
          (= 1 @macro-runs)))
(chk "validation preserves lexical locals in macro env"
     (do (validate '(fn* [x] (env-probe x)))
         (true? @macro-env-has-x)))
(chk "validation rejects an unresolved symbol at load"
     (= :load-error (error-kind '(fn* [] missing-forward-reference))))
(chk "validation rejects a macro error at load"
     (= :load-error (error-kind '(fn* [x] (bad-macro x)))))
(chk "validation follows namespaced host interop"
     (= :lazy-fn (:op (validate '(fn* [x] (java.lang.String/valueOf x))))))
(chk "validation does not leak into reentrant full analysis"
     (do (validate '(fn* [x] (full-analysis-probe x)))
         (= '(fn* [y] y) @full-analysis-source)))
(chk "validation does not leak into reentrant top-level analysis"
     (do (validate '(fn* [x] (top-analysis-probe x)))
         (= '(fn* [y] y) @top-analysis-source)))
(chk "full analyze-in remains eager"
     (= :fn (:op (jolt.analyzer/analyze-in
                   validate-ctx '(fn* [x] (inc x)) validate-env []))))

(if (empty? @failures)
  (println "LAZY-FN OK")
  (doseq [f @failures] (println "FAIL:" f)))
