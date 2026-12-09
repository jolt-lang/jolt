(ns lazy-fn-test
  (:require [jolt.scheme]))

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

(defn analyze-top [form]
  (binding [jolt.analyzer/*lazy-fn-analysis* true]
    (jolt.analyzer/analyze validate-ctx form)))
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
(jolt.scheme/eval-string
  "(parameterize ((t0-compiled-only #t)) (jolt-compile-eval \"(defn compiled-lazy-f [x] (inc x))\" \"lazy-fn-test\"))")
(chk "compiled-only emission never receives a lazy fn"
     (= 42 (compiled-lazy-f 41)))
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

(load-string "(ns lazy-shadow-test) (defn f [] (get {:a 1} :a)) (defn get [url opts] [:shadow url opts])")
(chk "first-call analysis preserves load-time symbol resolution"
     (= 1 (lazy-shadow-test/f)))
(dotimes [_ 1001] (lazy-shadow-test/f))
(chk "hot-tier analysis preserves load-time symbol resolution"
     (= 1 (lazy-shadow-test/f)))

(reset! macro-runs 0)
(defn ^{:custom 42} f [x] (counted (inc x)))
(def original-wrapper f)
(defmacro counted [x]
  (throw (ex-info "counted was expanded again" {:form x})))
(chk "a fixed-arity lazy defn materializes on its first call"
     (= 42 (f 41)))
(chk "a lazy defn preserves its wrapper identity"
     (identical? original-wrapper f))
(chk "a lazy defn preserves its class"
     (= "lazy_fn_test$f" (.getName (class f))))
(chk "a lazy defn preserves its var metadata"
     (= 42 (:custom (meta #'f))))
(chk "first and repeated calls share the load-time macro expansion"
     (and (= 42 (f 41)) (= 1 @macro-runs)))

(defn variadic-f [x & xs] (reduce + x xs))
(chk "a variadic lazy defn materializes on its first call"
     (= 42 (variadic-f 40 1 1)))
(chk "a materialized variadic lazy defn retains apply registration"
     (= 42 (apply variadic-f 40 [1 1])))

(defn multi-f ([x] (inc x)) ([x y] (+ x y)))
(chk "a multi-arity lazy defn dispatches to each fixed arity"
     (= [42 42] [(multi-f 41) (multi-f 40 2)]))
(chk "a lazy defn rejects a missing fixed arity"
     (try (f) false (catch clojure.lang.ArityException _ true)))
(chk "a multi-arity lazy defn rejects an unprovided arity"
     (try (multi-f) false (catch clojure.lang.ArityException _ true)))

(defn self-f [x] (if (zero? x) 42 (self-f (dec x))))
(chk "a materialized lazy defn keeps its self-call binding"
     (= 42 (self-f 3)))

(binding [*unchecked-math* true]
  (eval '(defn dynamic-lazy-f [^long a] (+ a 1))))
(def dynamic-analysis-bindings (atom nil))
(def dynamic-result
  (let [original-analyze-in jolt.analyzer/analyze-in]
    (with-redefs [jolt.analyzer/analyze-in
                  (fn [ctx form reenv locals]
                    (reset! dynamic-analysis-bindings
                            [(ns-name *ns*) *unchecked-math*])
                    (original-analyze-in ctx form reenv locals))]
      (binding [*ns* (the-ns 'user) *unchecked-math* false]
        (dynamic-lazy-f Long/MAX_VALUE)))))
(chk "first-call analysis restores definition-time dynamic compiler state"
     (= Long/MIN_VALUE dynamic-result))
(chk "first-call analysis restores both namespace and unchecked-math bindings"
     (= ['lazy-fn-test true] @dynamic-analysis-bindings))

(def lazy-host-runs (atom 0))
(defmacro lazy-host-counted [x]
  (swap! lazy-host-runs inc)
  x)
(defn lazy-host-f []
  (lazy-host-counted (jolt.ffi/__layout [:struct [[:x :int32]]])))
(chk "a Tier-0-punting host form falls back and runs correctly"
     (map? (lazy-host-f)))
(chk "eager fallback replays the validation expansion exactly once"
     (= 1 @lazy-host-runs))

(def tiered-before
  (jolt.scheme/eval-string "(cdr (assq 'tiered-up (jolt-tier0-stats)))"))
(dotimes [_ 1001] (f 41))
(def tiered-after
  (jolt.scheme/eval-string "(cdr (assq 'tiered-up (jolt-tier0-stats)))"))
(chk "a materialized lazy defn still tiers up when hot"
     (> tiered-after tiered-before))
(chk "hot tier-up preserves the lazy wrapper and macro expansion"
     (and (identical? original-wrapper f) (= 42 (f 41)) (= 1 @macro-runs)))

(def concurrent-runs (atom 0))
(defmacro concurrent-counted [x]
  (swap! concurrent-runs inc)
  x)
(defn concurrent-f [x] (concurrent-counted (inc x)))
(def original-concurrent-wrapper concurrent-f)
(def concurrent-start (promise))
(def eight-first-call-futures
  (mapv (fn [_] (future @concurrent-start (concurrent-f 41))) (range 8)))
(deliver concurrent-start true)
(chk "eight concurrent first calls all return the original arguments' result"
     (= (repeat 8 42) (mapv deref eight-first-call-futures)))
(chk "concurrent first calls publish one identity-preserving wrapper"
     (identical? original-concurrent-wrapper concurrent-f))
(chk "concurrent first calls do not repeat macro execution"
     (= 1 @concurrent-runs))

(defn nested-factory [] (fn [x] (inc x)))
(def nested-value (nested-factory))
(chk "a lazy definition returns a working nested function"
     (= 42 (nested-value 41)))
(def nested-source-name
  (jolt.scheme/eval-string
    "(let ((r (image-fnsrc-hook (var-deref \"lazy-fn-test\" \"nested-value\")))) (and r (car r)))"))
(chk "a nested function keeps its per-definition source/class name"
     (= "jfn$lazy-fn-test/nested-factory$0" nested-source-name))

(defn escaping-self [] escaping-self)
(def original-escaping-wrapper escaping-self)
(chk "an escaping self-reference returns the original lazy wrapper"
     (identical? original-escaping-wrapper (escaping-self)))

(defn bad [x] (+ 1 (recur 0)))
(def bad-error (try (bad 0) nil (catch Throwable e e)))
(chk "first-call full analysis rejects a non-tail recur"
     (= :analyze/invalid-recur (:jolt.error/kind (ex-data bad-error))))
(chk "a first-call analysis error names the defining file and original line"
     (and (= (:file (meta #'bad)) (:jolt.error/file (ex-data bad-error)))
          (= (:line (meta #'bad)) (:jolt.error/line (ex-data bad-error)))))

(jolt.scheme/eval-string "(t0-stats-reset!)")
(defn uncalled-f [x] (inc x))
(chk "a cold wrong-arity call is rejected"
     (try (uncalled-f) false (catch clojure.lang.ArityException _ true)))
(def uncalled-cold-stats
  (jolt.scheme/eval-string
    "(let ((s (jolt-tier0-stats))) (jolt-vector (cdr (assq 'lazy-created s)) (cdr (assq 'lazy-materialized s))))"))
(chk "an uncalled definition is created but not materialized"
     (and (> (first uncalled-cold-stats) (second uncalled-cold-stats))
          (= [1 0] uncalled-cold-stats)))
(chk "the uncalled definition materializes"
     (= 42 (uncalled-f 41)))
(def uncalled-hot-stats
  (jolt.scheme/eval-string
    "(let ((s (jolt-tier0-stats))) (jolt-vector (cdr (assq 'lazy-created s)) (cdr (assq 'lazy-materialized s))))"))
(chk "first call balances the lazy creation and materialization counters"
     (and (= (first uncalled-hot-stats) (second uncalled-hot-stats))
          (= [1 1] uncalled-hot-stats)))

(jolt.scheme/eval-string
  "(let ((set-tf (var-deref \"jolt.backend-scheme\" \"set-trace-frames!\")))
     (dynamic-wind
       (lambda () (set-tf #t))
       (lambda () (jolt-compile-eval \"(do (defn traced-lazy-leaf [] 42) (defn traced-lazy-caller [] (traced-lazy-leaf)))\" \"lazy-fn-test\"))
       (lambda () (set-tf #f))))")
(chk "a traced lazy definition still executes its body"
     (= 42 (traced-lazy-caller)))
(chk "first-call materialization publishes traced body call sites"
     (true?
       (jolt.scheme/eval-string
         "(let ((cs (jolt-callsite-fn-callees \"lazy-fn-test/traced-lazy-caller\"))) (and cs (member \"lazy-fn-test/traced-lazy-leaf\" cs) #t))")))

(if (empty? @failures)
  (println "LAZY-FN OK")
  (doseq [f @failures] (println "FAIL:" f)))
