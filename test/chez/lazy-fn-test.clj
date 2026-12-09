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
    (binding [jolt.analyzer/*lazy-fn-analysis* true]
      (jolt.analyzer/analyze validate-ctx form))))
(def lazy-def-analysis (analyze-top '(def f (fn* [x] (inc x)))))
(chk "a direct top-level def initializer is lazy"
     (= :lazy-fn (get-in lazy-def-analysis [:init :op])))

(def retained-node (:init (analyze-top '(defn retained-f [x] (inc x)))))
(chk "a lazy defn retains its self name"
     (= "retained-f" (:name retained-node)))
(chk "a lazy defn retains its class"
     (= "lazy_fn_test$retained_f" (:class retained-node)))
(chk "a lazy defn retains its original post-expansion source"
     (= '(fn* retained-f [x] (inc x)) (:src-form retained-node)))
(chk "a lazy defn retains its def reenv and source coordinates"
     (let [reenv (:reenv retained-node)]
       (and (= "retained-f" (:def-name reenv))
            (contains? reenv :jolt.analyzer/file)
            (contains? reenv :jolt.analyzer/line-base))))
(def dynamic-binding-node
  (:init (binding [*unchecked-math* true]
           (analyze-top '(def dynamic-f (fn* [x] (inc x)))))))
(chk "a lazy defn retains definition-time compiler bindings"
     (and (true? (get (:compiler-bindings dynamic-binding-node) #'*unchecked-math*))
          (identical? *ns* (get (:compiler-bindings dynamic-binding-node) #'*ns*))
          (contains? (:compiler-bindings dynamic-binding-node) #'*assert*)
          (contains? (:compiler-bindings dynamic-binding-node) #'*compiler-options*)))
(chk "a lazy fn retains once metadata"
     (true? (:once (:init (analyze-top '(def once-f (^{:once true} fn* [x] x)))))))
(chk "a nested capturing fn remains eager"
     (= :fn (get-in (analyze-top '(let [n 1] (fn [x] (+ n x)))) [:body :op])))
(chk "a nested non-capturing fn in a direct initializer remains eager"
     (= :fn (get-in (analyze-top '(def direct-nested (fn* [] (fn* [y] y))))
                    [:init :arities 0 :body :op])))
(chk "eager direct-initializer analysis does not leak eligibility into a nested fn"
     (= :fn (get-in (analyze-top '(def eager-direct-nested
                                    (^{:jolt/same-objx true} fn* [] (fn* [y] y))))
                    [:init :arities 0 :body :op])))
(chk "a fn in an indirect def initializer remains eager"
     (= :fn (get-in (analyze-top '(def indirect-nested (identity (fn* [x] x))))
                    [:init :args 0 :op])))
(chk "build and single-stage AOT analysis remain eager without the runtime gate"
     (= :fn (get-in (jolt.analyzer/analyze
                      validate-ctx '(def build-aot-f (fn* [x] (inc x))))
                    [:init :op])))
(let [captured (jolt.host/call-with-capture
                 true
                 (fn [] (eval '(def captured-f (fn* [x] (inc x))))))]
  (chk "single-stage AOT capture analyzes and emits eagerly"
       (and (string? (first captured))
            (= 3 (eval '(captured-f 2))))))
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
(def forward-error
  (try
    (analyze-top '(def uncalled-forward (fn* [] missing-lazy-forward)))
    nil
    (catch Throwable e e)))
(chk "an uncalled lazy definition rejects the actual unresolved symbol at load"
     (and (= :analyze/unresolved-symbol (:jolt.error/kind (ex-data forward-error)))
          (= "Unable to resolve symbol: missing-lazy-forward in this context"
             (ex-message forward-error))))

(if (empty? @failures)
  (println "LAZY-FN OK")
  (doseq [f @failures] (println "FAIL:" f)))
