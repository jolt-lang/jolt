(ns lazy-fn-test
  (:require [jolt.scheme]))

(def failures (atom []))
(defn chk [label ok] (when-not ok (swap! failures conj label)))

(chk "lazy IR retains a fully analyzed fn"
     (empty? (jolt.ir/node-problems
               {:op :lazy-fn :fn {:op :fn :arities []}})))

(def analyze-ctx (jolt.host/ctx-for-ns "lazy-fn-test"))
(def analyze-env (@#'jolt.analyzer/empty-env))
(defn analyze-top [form]
  (binding [jolt.analyzer.lazy-fn/*lazy-fn-analysis* true]
    (jolt.analyzer/analyze analyze-ctx form)))
(defn error-kind [form]
  (try
    (analyze-top form)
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

(chk "lazy analysis stores complete body IR"
     (let [node (:init (analyze-top '(def f (fn* [x] (inc x)))))]
       (and (= :lazy-fn (:op node))
            (= :fn (get-in node [:fn :op]))
            (= :invoke (get-in node [:fn :arities 0 :body :op])))))
(def counted-analysis (analyze-top '(def counted-f (fn* [x] (counted x)))))
(chk "full lazy analysis expands a macro once"
     (= 1 @macro-runs))
(chk "reading retained full IR does not expand its macro again"
     (and (= :lazy-fn (get-in counted-analysis [:init :op]))
          (= '(fn* [x] (counted x)) (get-in counted-analysis [:init :fn :src-form]))
          (= 1 @macro-runs)))
(chk "full lazy analysis preserves lexical locals in macro env"
     (do (analyze-top '(def env-f (fn* [x] (env-probe x))))
         (true? @macro-env-has-x)))
(chk "full lazy analysis rejects an unresolved symbol at load"
     (= :load-error (error-kind '(def missing-f (fn* [] missing-forward-reference)))))
(chk "full lazy analysis rejects a macro error at load"
     (= :load-error (error-kind '(def bad-macro-f (fn* [x] (bad-macro x))))))
(chk "full lazy analysis follows namespaced host interop"
     (= :lazy-fn (:op (:init (analyze-top
                               '(def host-f (fn* [x] (java.lang.String/valueOf x))))))))
(chk "full analyze-in remains eager"
     (= :fn (:op (jolt.analyzer/analyze-in
                   analyze-ctx '(fn* [x] (inc x)) analyze-env []))))
(def lazy-def-analysis (analyze-top '(def f (fn* [x] (inc x)))))
(chk "a direct top-level def initializer is lazy"
     (= :lazy-fn (get-in lazy-def-analysis [:init :op])))

(def retained-lazy (:init (analyze-top '(defn retained-f [x] (inc x)))))
(def retained-node (:fn retained-lazy))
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
(chk "a lazy fn retains once metadata"
     (true? (get-in (analyze-top '(def once-f (^{:once true} fn* [x] x)))
                    [:init :fn :once])))
(chk "a nested capturing fn remains eager"
     (= :fn (get-in (analyze-top '(let [n 1] (fn [x] (+ n x)))) [:body :op])))
(chk "a nested non-capturing fn in a direct initializer remains eager"
     (= :fn (get-in (analyze-top '(def direct-nested (fn* [] (fn* [y] y))))
                    [:init :fn :arities 0 :body :op])))
(chk "eager direct-initializer analysis does not leak eligibility into a nested fn"
     (= :fn (get-in (analyze-top '(def eager-direct-nested
                                    (^{:jolt/same-objx true} fn* [] (fn* [y] y))))
                    [:init :arities 0 :body :op])))
(chk "a fn in an indirect def initializer remains eager"
     (= :fn (get-in (analyze-top '(def indirect-nested (identity (fn* [x] x))))
                    [:init :args 0 :op])))
(chk "build and single-stage AOT analysis remain eager without the runtime gate"
     (= :fn (get-in (jolt.analyzer/analyze
                      analyze-ctx '(def build-aot-f (fn* [x] (inc x))))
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
(chk "a definition analyzed outside the runtime Tier-0 spine is eager"
     (= :fn (get-in (jolt.analyzer/analyze analyze-ctx '(def eager-f (fn* [x] (inc x))))
                    [:init :op])))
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

(def shadow-warning (java.io.StringWriter.))
(binding [*err* shadow-warning]
  (load-string "(ns lazy-shadow-test) (defn f [] (get {:a 1} :a)) (defn get [url opts] [:shadow url opts])"))
(chk "the intentional shadowing warning is captured"
     (= 1 (count (re-seq #"WARNING: get already refers to:" (str shadow-warning)))))
(chk "retained IR preserves load-time symbol resolution"
     (= 1 (lazy-shadow-test/f)))
(dotimes [_ 1001] (lazy-shadow-test/f))
(chk "resolve-epoch fallback preserves the load-time result"
     (= 1 (lazy-shadow-test/f)))

(reset! macro-runs 0)
(defn ^{:custom 42} f [x] (counted (inc x)))
(def original-wrapper f)
(defmacro counted [x]
  (throw (ex-info "counted was expanded again" {:form x})))
(chk "first-call materialization uses retained IR without analyze-in"
     (with-redefs [jolt.analyzer/analyze-in
                   (fn [& _] (throw (ex-info "unexpected first-call analysis" {})))]
       (= 42 (f 41))))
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
(def dynamic-result
  (binding [*ns* (the-ns 'user) *unchecked-math* false]
    (dynamic-lazy-f Long/MAX_VALUE)))
(chk "retained IR preserves definition-time unchecked math"
     (= Long/MIN_VALUE dynamic-result))

(def lazy-host-runs (atom 0))
(defmacro lazy-host-counted [x]
  (swap! lazy-host-runs inc)
  x)
(defn lazy-host-f []
  (lazy-host-counted (jolt.ffi/__layout [:struct [[:x :int32]]])))
(chk "a Tier-0-punting host form falls back and runs correctly"
     (map? (lazy-host-f)))
(chk "eager compiled fallback expands the body macro exactly once"
     (= 1 @lazy-host-runs))

(def reify-analysis
  (:init (analyze-top '(defn lazy-reify-analysis []
                         (reify Object (toString [_] "ok"))))))
(chk "a load-time-value body is not eligible for lazy loading"
     (and (= :fn (:op reify-analysis))
          (letfn [(has-ltv? [node]
                    (or (= :load-time-value (:op node))
                        (jolt.ir/reduce-ir-children
                          (fn [found child] (or found (has-ltv? child)))
                          false node)))]
            (has-ltv? reify-analysis))))
(jolt.scheme/eval-string "(t0-stats-reset!)")
(defn lazy-reify-f [] (reify Object (toString [_] "ok")))
(def reify-tier0-stats
  (jolt.scheme/eval-string
    "(let ((s (jolt-tier0-stats))) (jolt-vector (cdr (assq 'lazy-created s)) (cdr (assq 'lazy-materialized s)) (cdr (assq 'punted s))))"))
(chk "a load-time reify layout executes on ordinary eager Tier-0"
     (and (= "ok" (str (lazy-reify-f)))
          (= [0 0 0] reify-tier0-stats)))

(def original-multi-wrapper multi-f)
(def tiered-before
  (jolt.scheme/eval-string "(cdr (assq 'tiered-up (jolt-tier0-stats)))"))
(dotimes [_ 1001] (multi-f 41))
(def tiered-after
  (jolt.scheme/eval-string "(cdr (assq 'tiered-up (jolt-tier0-stats)))"))
(chk "a materialized lazy defn still tiers up when hot"
     (> tiered-after tiered-before))
(chk "ordinary hot tier-up preserves the lazy wrapper"
     (identical? original-multi-wrapper multi-f))
(chk "a macro redefinition leaves the load-time result and wrapper intact"
     (and (identical? original-wrapper f) (= 42 (f 41)) (= 1 @macro-runs)))

(defn registry-source-record []
  (jolt.scheme/eval-string
    "(let ((r (srcreg-record-for-fqn \"lazy-fn-test/registry-source-f\")))
       (and r (jolt-vector (vector-ref r 0) (vector-ref r 1))))"))
(defn registry-source-tier []
  (jolt.scheme/eval-string
    "(let* ((v (var-deref \"lazy-fn-test\" \"registry-source-f\"))
            (s (and (wrapper-procedure? v) (t0-fn-data-spec (wrapper-procedure-data v))))
            (tier (and s (t0-fn-spec-tier s))))
       (and tier (jolt-vector (t0-tier-ns tier) (t0-tier-def-name tier))))"))
(defn registry-source-tiered? []
  (jolt.scheme/eval-string
    "(let* ((v (var-deref \"lazy-fn-test\" \"registry-source-f\"))
            (s (and (wrapper-procedure? v) (t0-fn-data-spec (wrapper-procedure-data v))))
            (tier (and s (t0-fn-spec-tier s))))
       (and tier (t0-tier-proc tier) #t))"))
(defn registry-source-f [x] (inc x))
(chk "a lazy direct def registers its fully qualified source before its first call"
     (= ["lazy-fn-test" "registry-source-f"] (registry-source-record)))
(chk "the source-registry fixture materializes correctly"
     (= 42 (registry-source-f 41)))
(chk "lazy materialization retains direct-definition tier metadata"
     (= ["lazy-fn-test" "registry-source-f"] (registry-source-tier)))
(chk "a lazy direct def retains its source registration after materialization"
     (= ["lazy-fn-test" "registry-source-f"] (registry-source-record)))
(dotimes [_ 1001] (registry-source-f 41))
(chk "the source-registry fixture tiers up"
     (true? (registry-source-tiered?)))
(chk "a lazy direct def retains its source registration after tier-up"
     (= ["lazy-fn-test" "registry-source-f"] (registry-source-record)))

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

(def bad-error
  (try
    (jolt.host/load-string "(ns lazy-bad-test)\n(defn bad [x] (+ 1 (recur 0)))"
                           "lazy-bad-test.clj")
    nil
    (catch Throwable e e)))
(chk "full lazy analysis rejects a non-tail recur at load"
     (= :analyze/invalid-recur (:jolt.error/kind (ex-data bad-error))))
(chk "the load-time analysis error retains its original source file"
     (= "lazy-bad-test.clj" (:jolt.error/file (ex-data bad-error))))
(chk "the load-time analysis error retains its original line"
     (= 2 (:jolt.error/line (ex-data bad-error))))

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

(defn lazy-site-stats []
  (jolt.scheme/eval-string
    "(let ((s (jolt-tier0-stats))) (jolt-vector (cdr (assq 'lazy-created s)) (cdr (assq 'lazy-materialized s))))"))

;; A body Tier-0 gives up on at its first call is compiled from the IR it was
;; analyzed to: the macro in it ran once, at load, and runs no more. Without
;; the fold pass, a body with a flonum literal is one Tier-0 cannot prepare.
(def fallback-runs (atom 0))
(defmacro fallback-counted [x]
  (swap! fallback-runs inc)
  x)
(lazy-site-stats) ; materialized before the count starts
(jolt.scheme/eval-string "(t0-stats-reset!)")
(defn fallback-f [x] (fallback-counted (* x 1.5)))
(def fallback-wrapper fallback-f)
(def fallback-result
  (try
    (jolt.scheme/eval-string "(set! t0-const-fold-fn #f)")
    (fallback-f 2)
    (finally
      (jolt.scheme/eval-string
        "(set! t0-const-fold-fn (var-deref \"jolt.passes.fold\" \"const-fold\"))"))))
(chk "a body Tier-0 punts on at its first call runs compiled"
     (and (= 3.0 fallback-result) (= 4.5 (fallback-f 3))))
(chk "the compiled fallback keeps the wrapper, its class and the load-time expansion"
     (and (identical? fallback-wrapper fallback-f)
          (= "lazy_fn_test$fallback_f" (.getName (class fallback-f)))
          (= 1 @fallback-runs)))
(chk "the compiled fallback counts as the site's materialization"
     (= [1 1] (lazy-site-stats)))

;; An uncalled lazy defn keeps its IR compact and its source packed, not the
;; reader's forms: this one held ~8 KB with them and its expansion log, ~2.5 KB
;; without (the shapes a first site makes count here too).
(defn compact-f [x] (let [y (+ x 7)] (if (pos? y) (* y 2) (- y))))
(def compact-site-bytes
  (jolt.scheme/eval-string
    "(let* ((p (wrapper-procedure-procedure (var-deref \"lazy-fn-test\" \"compact-f\")))
            (ip (inspect/object p))
            (site (let loop ((i 0))
                    (let ((v (((ip 'ref i) 'ref) 'value)))
                      (if (t0-lazy-site? v) v (loop (+ i 1)))))))
       (compute-size (t0-lazy-site-node site) 0))"))
(chk "an uncalled lazy defn keeps no reader forms nor expansion log"
     (< compact-site-bytes 4000))
(chk "the compact body materializes correctly"
     (= [16 7] [(compact-f 1) (compact-f -14)]))

;; A deferred body resolves the vars its namespace had when it was loaded, as
;; the eager compile did: removing the namespace before the first call leaves
;; the fn calling what it named (JVM: the fn holds its vars).
(load-string "(ns lazy-fn-test.gone) (defn- helper [x] (* 10 x)) (defn api [x] (helper x)) (defn hot [n] (loop [i 0 acc 0] (if (< i n) (recur (inc i) (+ acc (helper i))) acc)))")
(in-ns 'lazy-fn-test)
(def gone-api (resolve 'lazy-fn-test.gone/api))
(def gone-hot (resolve 'lazy-fn-test.gone/hot))
(def gone-api-fn @gone-api)
(def gone-hot-fn @gone-hot)
(remove-ns 'lazy-fn-test.gone)
(create-ns 'lazy-fn-test.gone)
(chk "a deferred body resolves the vars its namespace had at load"
     (= [40 49500] [(gone-api-fn 4) (gone-hot-fn 100)]))

;; The success-type check still sees a deferred body as it loads: a call that
;; can never succeed is a compile error at the defn, not at its first call.
(chk "a deferred body is type-checked as it loads"
     (try (load-string "(defn lazy-fn-tyerr [] (+ \"s\" 1))") false
          (catch Exception e (= :analyze/type-error (:jolt.error/kind (ex-data e))))))

(if (empty? @failures)
  (println "LAZY-FN OK")
  (doseq [f @failures] (println "FAIL:" f)))

;; the concurrent first calls ran on futures: let the process exit now
(shutdown-agents)
