(ns lazy-fn-test)

(def failures (atom []))
(with-redefs [jolt.host/lazy-fn-enabled? (fn [] false)]
  (defn chk [label ok] (when-not ok (swap! failures conj label))))

(chk "lazy IR is a source-carrying leaf"
     (empty? (jolt.ir/node-problems
               {:op :lazy-fn :arities [] :src-form '(fn* [x] x) :reenv {}})))
(chk "lazy loading is enabled by its opt-in flag"
     (true? (jolt.host/lazy-fn-enabled?)))

(def validate-ctx (jolt.host/ctx-for-ns "lazy-fn-test"))
(def validate-env (@#'jolt.analyzer/empty-env))
(with-redefs [jolt.host/lazy-fn-enabled? (fn [] false)]
  (defn validate [form]
    (@#'jolt.analyzer/validate-in validate-ctx form validate-env [])))
(with-redefs [jolt.host/lazy-fn-enabled? (fn [] false)]
  (defn error-kind [form]
    (try
      (validate form)
      nil
      (catch Throwable _ :load-error))))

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

(with-redefs [jolt.host/lazy-fn-enabled? (fn [] false)]
  (defn analyze-top [form]
    (jolt.analyzer/analyze validate-ctx form)))
(def lazy-def-analysis (analyze-top '(def f (fn* [x] (inc x)))))
(chk "a direct top-level def initializer is lazy"
     (= :lazy-fn (get-in lazy-def-analysis [:init :op])))
(chk "a nested capturing fn remains eager"
     (= :fn (get-in (analyze-top '(let [n 1] (fn [x] (+ n x)))) [:body :op])))
(chk "a defmacro expander remains eager"
     (= :fn (:op (:fn (analyze-top '(defmacro expander [x] x))))))
(chk "a metadata-marked macro definition remains eager"
     (= :fn (get-in (analyze-top '(def ^:macro macro-f (fn* [x] x))) [:init :op])))
(chk "a native helper definition remains eager"
     (= :fn (get-in (analyze-top '(def ^{:jolt.native/helper true} native-f (fn* [x] x))) [:init :op])))
(chk "the lazy fn opt-out remains eager"
     (= :fn (with-redefs [jolt.host/lazy-fn-enabled? (fn [] false)]
              (get-in (analyze-top '(def eager-f (fn* [x] (inc x)))) [:init :op]))))
(chk "direct-linked definitions remain eager"
     (= :fn (binding [*compiler-options* {:direct-linking true}]
              (get-in (analyze-top '(def linked-f (fn* [x] (inc x)))) [:init :op]))))
(chk "an uncalled lazy definition rejects a forward reference at load"
     (= :load-error
        (try
          (analyze-top '(def uncalled-forward (fn* [] missing-lazy-forward)))
          nil
          (catch Throwable _ :load-error))))

(if (empty? @failures)
  (println "LAZY-FN OK")
  (doseq [f @failures] (println "FAIL:" f)))
