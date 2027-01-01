;;   Portions of this file are from Clojure's src/clj/clojure/test.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

; Jolt Standard Library: clojure.test
;
; Clojure's clojure.test. A report's position comes from the `is` form, where the
; reference walks the stack for it.
;
; Also exposes the counter/registry API the internal clojure-test-suite harness
; uses (reset-report!, run-registered, n-pass/n-fail/n-error, failures), so this
; is a drop-in superset. That API is ^:no-doc, which keeps it out of the reference.

(ns clojure.test
  (:require [clojure.string :as str]
            [clojure.template :as temp]
            [clojure.stacktrace :as stack]))

;; --- state -----------------------------------------------------------------

(def ^:no-doc counters (atom {:test 0 :pass 0 :fail 0 :error 0 :fails []}))
(def ^:no-doc jolt-report counters)                ;; alias used by the suite harness
(def ^:no-doc ctx-stack (atom []))
(def ^:no-doc registry (atom []))                ;; [{:name sym :fn thunk}]

;; clojure.test/*testing-vars* — the stack of vars under test. Real clojure.test
;; binds it around each test var; test.check's default reporter reads it, so a
;; defspec run through its :test metadata doesn't blow up on an unbound var.
(def ^:dynamic *testing-vars* (list))
(def ^:dynamic *report-counters* nil)
;; The ref run-tests / test-ns bound for the run in progress. A result counts
;; toward jolt's process-wide tally only while *report-counters* is this ref (or
;; unbound): a caller that binds *report-counters* to a ref of its own, as
;; test.check's suite does to capture one test var's results, keeps them private.
(def ^:dynamic ^:private *run-counters* nil)
;; the stack of testing strings, innermost first — bindable like the JVM's
;; (test.chuck rebinds it around its property reports).
(def ^:dynamic *testing-contexts* (list))

;; The assertion's source position, stashed by the `is` macro from (meta &form).
;; The reference computes :file/:line with a stack walk in do-report; jolt has no
;; walk, so `is` reads the reader metadata (line/column always, :file when the
;; form came from a required file) and do-report merges it into :fail/:error maps.
(def ^:dynamic ^:no-doc *report-pos* nil)

;; Where test reporting goes. A library that captures test output binds this and
;; wraps its printing in with-test-out — test.check's clojure-test integration
;; does exactly that — so everything this namespace prints goes through it too.
(def ^:dynamic *test-out* *out*)

(defmacro with-test-out
  "Runs body with *out* bound to the value of *test-out*."
  [& body]
  `(binding [*out* *test-out*] ~@body))

(defonce ^:dynamic
  ^{:doc "True by default.  If set to false, no test functions will
   be created by deftest, set-test, or with-test.  Use this to omit
   tests when compiling or loading production code."
    :added "1.1"}
  *load-tests* true)

(def ^:dynamic
 ^{:doc "The maximum depth of stack traces to print when an Exception
  is thrown during a test.  Defaults to nil, which means print the
  complete stack trace."
   :added "1.1"}
 *stack-trace-depth* nil)

(defn ^:no-doc reset-report! []
  (reset! counters {:test 0 :pass 0 :fail 0 :error 0 :fails []})
  (reset! ctx-stack [])
  (reset! registry [])
  (doseq [n (all-ns)
          :let [m (meta n)]
          :when (or (::once-fixtures m) (::each-fixtures m))]
    (alter-meta! n dissoc ::once-fixtures ::each-fixtures)))

(defn- ctx-str []
  (if (seq *testing-contexts*)
    (str/join " " (reverse *testing-contexts*))
    (str/join " " @ctx-stack)))

;; Message of a thrown value: ex-info's message, else a raw host condition's text
;; (ex-message is nil for those), else its printed form — so a crash is never
;; reported with a blank message.
(defn ^:no-doc err-text [e]
  (or (ex-message e)
      (jolt.host/condition-message e)
      (str e)))

(defn- report-value [v]
  ;; A throwable renders through its own toString, like the reference's
  ;; :error report — "clojure.lang.ExceptionInfo: boom {}", not the class token
  ;; followed by the message. jolt cannot print the frames underneath it (tail
  ;; calls leave none), which is the documented part of this divergence.
  (if (instance? Throwable v)
    (str v)
    (pr-str v)))

(defn- report-line [m]
  (str (:message m)
       (when (contains? m :expected) (str " expected: " (pr-str (:expected m))))
       (when (contains? m :actual) (str " actual: " (report-value (:actual m))))))

(defn testing-contexts-str
  "Returns a string representation of the current test context, innermost last."
  []
  (str/join " " (reverse *testing-contexts*)))

(defn source-file-name
  "Base name of the file being compiled, or nil outside a file load. The
  reference gets this off a stack frame; jolt reads *file*, which the loader
  binds to the full path."
  []
  (when-let [v (resolve '*file*)]
    (when-let [f (deref v)]
      (when (string? f)
        ;; the path renders with "\\" on Windows, where "/" may appear too
        (let [i (max (or (str/last-index-of f "/") -1)
                     (if (= "\\" java.io.File/separator) (or (str/last-index-of f "\\") -1) -1))]
          (if (neg? i) f (subs f (inc i))))))))

(defn file-position
  "Returns a vector [filename line-number] for the nth call up the
  stack.

  Deprecated in 1.2: The information needed for test reporting is
  now on :file and :line keys in the result map. Jolt's stack traces
  may hold fewer frames than the JVM's, and a frame it lacks reads
  [nil nil]."
  {:added "1.0"
   :deprecated "1.2"}
  [n]
  (let [s (nth (.getStackTrace (new java.lang.Throwable)) n nil)]
    [(when s (.getFileName s)) (when s (.getLineNumber s))]))

(defn testing-vars-str
  "Returns a string representation of the current test: the names in
  *testing-vars* as a list, then the source file and line of the assertion."
  [m]
  (let [{:keys [file line]} m]
    (str (reverse (map (fn [v] (or (:name (meta v)) (:name v))) *testing-vars*))
         " (" file ":" line ")")))

(def ^:dynamic *initial-report-counters* {:test 0, :pass 0, :fail 0, :error 0})

;; The reference's report methods bump *report-counters* and nothing else; jolt's
;; also feed a process-wide atom that the harnesses read through n-pass/n-fail/
;; failures. Keeping those separate is what stops a count landing twice: the
;; report methods call bump-counters! (ref only) and then inc-pass!/fail!/err!
;; (atom only).
(defn- bump-counters! [k]
  (when *report-counters*
    (dosync (commute *report-counters* update k (fnil inc 0)))))

(defn- global-tally? []
  (or (nil? *report-counters*) (identical? *report-counters* *run-counters*)))

(defn inc-report-counter
  "Bump a counter by key: *report-counters* when bound, as the reference does,
  and jolt's process-wide tally unless the caller bound a ref of its own."
  [k]
  (bump-counters! k)
  (when (global-tally?)
    (swap! counters update k (fnil inc 0))))

(defn ^:no-doc inc-pass! [] (when (global-tally?) (swap! counters update :pass inc)))
(defn ^:no-doc fail! [m]
  (let [line (str (ctx-str) (when (or (seq *testing-contexts*) (seq @ctx-stack)) " ") "FAIL: " (report-line m))]
    (when (global-tally?)
      (swap! counters (fn [r] (-> r (update :fail inc) (update :fails conj line)))))
    (with-test-out
      (println "\nFAIL in" (testing-vars-str m))
      (when (seq *testing-contexts*) (println (testing-contexts-str)))
      (when-let [message (:message m)] (println message))
      (println "expected:" (pr-str (:expected m)))
      (println "  actual:" (pr-str (:actual m))))))
(defn ^:no-doc err! [m]
  (let [line (str (ctx-str) (when (or (seq *testing-contexts*) (seq @ctx-stack)) " ") "ERROR: " (report-line m))]
    (when (global-tally?)
      (swap! counters (fn [r] (-> r (update :error inc) (update :fails conj line)))))
    (with-test-out
      (println "\nERROR in" (testing-vars-str m))
      (when (seq *testing-contexts*) (println (testing-contexts-str)))
      (when-let [message (:message m)] (println message))
      (println "expected:" (pr-str (:expected m)))
      (print "  actual: ")
      (let [actual (:actual m)]
        (if (instance? Throwable actual)
          (stack/print-cause-trace actual *stack-trace-depth*)
          (prn actual))))))

(defn ^:no-doc n-pass [] (:pass @counters))
(defn ^:no-doc n-fail [] (:fail @counters))
(defn ^:no-doc n-error [] (:error @counters))
(defn ^:no-doc failures [] (:fails @counters))


;; clojure.test/report multimethod. Every line the runner prints goes through
;; it, with the reference's methods as the defaults, so a runner that adds or
;; rebinds methods (kaocha, eftest, CIDER) owns the output.
;;
;; ^:dynamic like the reference's: a suite that installs its own reporter for the
;; duration of a run rebinds this rather than adding methods (test.check's
;; clojure-test suite does, and so does every TAP/JUnit reporter).
(defmulti
  ^{:doc "Generic reporting function, may be overridden to plug in
   different report formats (e.g., TAP, JUnit).  Assertions such as
   'is' call 'report' to indicate results.  The argument given to
   'report' will be a map with a :type key."
    :dynamic true
    :added "1.1"}
  report :type)
(defmethod report :default [m]
  (with-test-out (prn m)))

;; do-report routes a {:type …} report map through the report multimethod — the
;; seam clojure.test assertions emit through. The built-in :pass/:fail/:error
;; methods feed jolt's counters; a library can add report types (test.check's
;; ::trial/::shrunk/::complete) and they dispatch here.
;; A Throwable in :actual (an assertion that threw) renders as its class and
;; message rather than as printed data — pr-str of a condition says nothing
;; about what went wrong.

(defmethod report :pass [_m] (bump-counters! :pass) (inc-pass!))
(defmethod report :fail [m] (bump-counters! :fail) (fail! m))
(defmethod report :error [m] (bump-counters! :error) (err! m))
(defn do-report
  "Add source position to a test result and call report. The reference walks
  the stack for :file/:line; jolt's `is` macro stashes the assertion's position
  (from (meta &form)) in *report-pos*, merged here for :fail/:error reports."
  [m]
  (report
   (case (:type m)
     ;; the reference merges {:file :line} under every :fail and :error, nil when
     ;; it finds no frame, so a reporter can read both keys off any of them
     :fail (merge {:file nil :line nil} *report-pos* m)
     ;; an :error's position is the throwable's top frame, as the reference's
     (:error) (merge {:file nil :line nil}
                     (let [a (:actual m)
                           s (when (instance? Throwable a) (first (.getStackTrace a)))]
                       (if s
                         {:file (.getFileName s) :line (.getLineNumber s)}
                         *report-pos*))
                     m)
     m)))

;; --- assertions ------------------------------------------------------------

(defn get-possibly-unbound-var
  "Like var-get but returns nil if the var is unbound."
  {:added "1.1"}
  [v]
  (try (var-get v) (catch Throwable _ nil)))

(defn function?
  "Returns true if argument is a function or a symbol that resolves to
  a function (not a macro)."
  {:added "1.1"}
  [x]
  (if (symbol? x)
    (when-let [v (resolve x)]
      (when-let [value (get-possibly-unbound-var v)]
        (and (fn? value) (not (:macro (meta v))))))
    (fn? x)))

(defn assert-predicate
  "Returns generic assertion code for any functional predicate.  The
  'expected' argument to 'report' will contains the original form, the
  'actual' argument will contain the form with all its sub-forms
  evaluated.  If the predicate returns false, the 'actual' form will
  be wrapped in (not...)."
  {:added "1.1"}
  [msg form]
  (let [args (rest form)
        pred (first form)]
    `(let [values# (list ~@args)
           result# (apply ~pred values#)]
       (if result#
         (do-report {:type :pass, :message ~msg,
                     :expected '~form, :actual (cons '~pred values#)})
         (do-report {:type :fail, :message ~msg,
                     :expected '~form, :actual (list '~'not (cons '~pred values#))}))
       result#)))

(defn assert-any
  "Returns generic assertion code for any test, including macros, Java
  method calls, or isolated symbols."
  {:added "1.1"}
  [msg form]
  `(let [value# ~form]
     (if value#
       (do-report {:type :pass, :message ~msg,
                   :expected '~form, :actual value#})
       (do-report {:type :fail, :message ~msg,
                   :expected '~form, :actual value#}))
     value#))

;; `is` expands to what the assert-expr method of the form's head returns. A library
;; adds a kind of assertion with (defmethod assert-expr 'my-pred [msg form] <code>).
(defn- assertion-kind [_msg form]
  (cond
    (nil? form) :always-fail
    (seq? form) (first form)
    :else :default))
(defmulti assert-expr assertion-kind)

(defmethod assert-expr :always-fail [msg _form]
  `(do-report {:type :fail, :message ~msg}))

(defmethod assert-expr :default [msg form]
  (if (and (sequential? form) (function? (first form)))
    (assert-predicate msg form)
    (assert-any msg form)))

(defmethod assert-expr 'instance? [msg form]
  `(let [klass# ~(nth form 1)
         object# ~(nth form 2)]
     (let [result# (instance? klass# object#)]
       (if result#
         (do-report {:type :pass, :message ~msg,
                     :expected '~form, :actual (class object#)})
         (do-report {:type :fail, :message ~msg,
                     :expected '~form, :actual (class object#)}))
       result#)))

(defmethod assert-expr 'thrown? [msg form]
  (let [klass (second form)
        body (nthnext form 2)]
    `(try ~@body
          (do-report {:type :fail, :message ~msg,
                      :expected '~form, :actual nil})
          (catch ~klass e#
            (do-report {:type :pass, :message ~msg,
                        :expected '~form, :actual e#})
            e#))))

(defmethod assert-expr 'thrown-with-msg? [msg form]
  (let [klass (nth form 1)
        re (nth form 2)
        body (nthnext form 3)]
    `(try ~@body
          (do-report {:type :fail, :message ~msg, :expected '~form, :actual nil})
          (catch ~klass e#
            (let [m# (.getMessage e#)]
              (if (re-find ~re m#)
                (do-report {:type :pass, :message ~msg,
                            :expected '~form, :actual e#})
                (do-report {:type :fail, :message ~msg,
                            :expected '~form, :actual e#})))
            e#))))

;; A method that is not one of these is a program's code, and it runs while a file
;; that uses it compiles: the compiled copy of that file depends on what it does.
(def ^:private own-methods (set (vals (methods assert-expr))))

(defmacro try-expr
  "Used by the 'is' macro to catch unexpected exceptions.
  You don't call this."
  {:added "1.1"}
  [msg form]
  (when-not (contains? own-methods (get-method assert-expr (assertion-kind msg form)))
    (jolt.host/note-user-code!))
  `(try ~(assert-expr msg form)
        (catch Throwable t#
          (do-report {:type :error, :message ~msg,
                      :expected '~form, :actual t#}))))

(defmacro is
  "Generic assertion macro.  'form' is any predicate test.
  'msg' is an optional message to attach to the assertion.

  Example: (is (= 4 (+ 2 2)) \"Two plus two should be 4\")

  Special forms:

  (is (thrown? c body)) checks that an instance of c is thrown from
  body, fails if not; then returns the thing thrown.

  (is (thrown-with-msg? c re body)) checks that an instance of c is
  thrown AND that the message on the exception matches (with
  re-find) the regular expression re."
  {:added "1.1"}
  ([form] `(is ~form nil))
  ([form msg]
   ;; The reader stamps :line/:column on the form; the file comes from *file*,
   ;; reduced to its base name because that is what the reference prints and what
   ;; tooling matches on (test.check asserts #"\(clojure_test_test\.cljc:\d+\)$").
   ;;
   ;; A form with no :line (built by code, or read by read-string, which stamps
   ;; none) takes the line being compiled, Compiler/LINE: the reference's frame
   ;; for such a form carries that line too, as eval compiles it at the
   ;; enclosing position.
   (let [line (or (:line (meta &form))
                  (let [l @clojure.lang.Compiler/LINE] (when (pos? l) l)))
         pos (assoc (if line {:line line} {})
                    :file (source-file-name))]
     `(binding [*report-pos* ~pos]
        (try-expr ~msg ~form)))))

(defmacro testing
  "Adds a new string to the list of testing contexts.  May be nested,
  but must occur inside a test function (deftest)."
  {:added "1.1"}
  [string & body]
  `(binding [*testing-contexts* (conj *testing-contexts* ~string)]
     ~@body))

;; deftest records itself here. A reload must REPLACE the entry for a namespace's
;; test name rather than add a second one. clojure.test on the JVM discovers
;; tests through var metadata, so redefining the var replaces the test; this
;; registry is a different design and needs the same answer, because
;; reload-and-run is the whole point of a live image.
;;
;; Appending made a reloaded namespace run its tests once more per reload, and
;; report the extra runs as extra tests. The count going up is the harmless half.
;; The other half is that a test run twice in one invocation reads as a pass if
;; EITHER run passed, and the reload loop is exactly where someone is chasing a
;; flake (jolt#1096).
;;
;; A replaced entry keeps its POSITION, so reloading does not reorder a
;; namespace's tests against each other.
(defn register-test!
  "Add the test f as ns-sym/name, replacing any entry already registered under
  that namespace and name. deftest calls this; a tool that interns test vars
  itself can too."
  [ns-sym name f]
  (swap! registry
         (fn [r]
           (let [entry {:name name :ns ns-sym :fn f}
                 i (first (keep-indexed
                           (fn [i t] (when (and (= name (:name t)) (= ns-sym (:ns t))) i))
                           r))]
             (if i (assoc r i entry) (conj r entry)))))
  nil)

(defn- def-test-form
  "The (def ...) deftest and deftest- expand to, shaped like clojure.test's: the
  var's VALUE runs it as a test through test-var and the body lives in :test.
  So a test-ns-hook that calls its tests by name, (defn test-ns-hook [] (a) (b)),
  counts each one, brackets it in begin/end-test-var, and reports an uncaught
  throw as an :error instead of losing the rest of the run.

  The thunk is a NAMED fn only so the def registers its source: a stack read
  (test.check's reporter walks one for an assertion's file:line) then maps the
  body's frame, which lives in the def's metadata, back to this file."
  [name body extra-meta]
  `(do
     (def ~(vary-meta name merge extra-meta {:test `(fn [] ~@body)})
       (fn ~name [] (clojure.test/test-var (var ~name))))
     (clojure.test/register-test! (clojure.core/ns-name clojure.core/*ns*)
                                  '~name (:test (meta (var ~name))))
     (var ~name)))

(defmacro deftest
  "Defines a test function with no arguments.  Test functions may call
  other tests, so tests may be composed.  If you compose tests, you
  should also define a function named test-ns-hook; run-tests will
  call test-ns-hook instead of testing all vars.

  Note: Actually, the test body goes in the :test metadata on the var,
  and the real function (the value of the var) calls test-var on
  itself.

  When *load-tests* is false, deftest is ignored."
  {:added "1.1"}
  [name & body]
  (when *load-tests*
    (def-test-form name body nil)))

(defmacro deftest-
  "Like deftest but creates a private var."
  {:added "1.1"}
  [name & body]
  (when *load-tests*
    (def-test-form name body {:private true})))

(defmacro with-test
  "Takes any definition form (that returns a Var) as the first argument.
  Remaining body goes in the :test metadata function for that Var.

  When *load-tests* is false, only evaluates the definition, ignoring
  the tests."
  {:added "1.1"}
  [definition & body]
  (if *load-tests*
    `(doto ~definition (alter-meta! assoc :test (fn [] ~@body)))
    definition))

(defmacro set-test
  "Sets the :test metadata of an existing var to a fn with the given body. Does
  not change the var's value. Ignored when *load-tests* is false."
  [name & body]
  (when *load-tests*
    `(alter-meta! (var ~name) assoc :test (fn [] ~@body))))

;; Template substitution (not let-binding), so argv symbols substitute inside
;; quote and nested forms: (are [x] (special-symbol? 'x) if def) tests 'if.
(defmacro are
  "Checks multiple assertions with a template expression.
  See clojure.template/do-template for an explanation of
  templates.

  Example: (are [x y] (= x y)
                2 (+ 1 1)
                4 (* 2 2))
  Expands to:
           (do (is (= 2 (+ 1 1)))
               (is (= 4 (* 2 2))))

  Note: This breaks some reporting features, such as line numbers."
  {:added "1.1"}
  [argv expr & args]
  (if (or (and (empty? argv) (empty? args))
          (and (pos? (count argv))
               (pos? (count args))
               (zero? (mod (count args) (count argv)))))
    `(clojure.template/do-template ~argv (clojure.test/is ~expr) ~@args)
    (throw (IllegalArgumentException.
            "The number of args doesn't match are's argv."))))

;; --- fixtures + run --------------------------------------------------------

;; A namespace's fixtures live in its metadata, where a runner that calls the tests
;; itself (kaocha, eftest, cider-nrepl) reads them.
(defn- add-ns-meta [key coll]
  (alter-meta! *ns* assoc key coll))

(defmulti use-fixtures
  "Wrap test runs in a fixture function to perform setup and
  teardown. Using a fixture-type of :each wraps every test
  individually, while :once wraps the whole run in a single function."
  {:added "1.1"}
  (fn [fixture-type & _args] fixture-type))

(defmethod use-fixtures :each [_fixture-type & args]
  (add-ns-meta ::each-fixtures args))

(defmethod use-fixtures :once [_fixture-type & args]
  (add-ns-meta ::once-fixtures args))

(defn compose-fixtures
  "Composes two fixture functions into one that combines their behavior."
  [f1 f2]
  (fn [g] (f1 (fn [] (f2 g)))))

(defn join-fixtures
  "Composes a collection of fixtures, in order. Always returns a valid fixture
  function, even for an empty collection."
  [fixtures]
  (reduce compose-fixtures (fn [f] (f)) fixtures))

(defn- fixture
  "The namespace N's fixtures under KEY as one."
  [n key]
  (join-fixtures (get (meta n) key)))

(defn- run-one [t]
  ((fixture (find-ns (:ns t)) ::each-fixtures)
    (fn []
      ;; bind *testing-vars* the way test-var does, so a failure inside a
      ;; registry-run test still names it in the "FAIL in (name)" header. It must
      ;; be the real VAR: test.check's reporter reads this stack and treats the
      ;; entries as vars, so a stand-in map fails as "cannot be cast to Named".
      ;; A test whose var no longer resolves leaves the stack alone.
      (let [v (try (ns-resolve (:ns t) (:name t)) (catch Throwable _ nil))]
        (binding [*testing-vars* (if v (conj *testing-vars* v) *testing-vars*)]
          (when v (do-report {:type :begin-test-var :var v}))
          (inc-report-counter :test)
          (try
            ((:fn t))
            (catch Throwable e
              (do-report {:type :error
                          :message "Uncaught exception, not in assertion."
                          :expected nil :actual e})))
          (when v (do-report {:type :end-test-var :var v})))))))

;; A registered test still counts only while its var carries :test metadata.
;; clojure.test discovers tests by scanning vars for that key, so removing it is
;; how tooling DESELECTS a test — the Cognitect test-runner's -v/-i/-e options
;; dissoc :test from every var that doesn't match and restore it afterwards.
;; Running straight from the registry ignored that, so those options silently
;; selected nothing and every test ran. A var that no longer resolves is kept:
;; the registry is the only record of it, and dropping it would lose a test.
(defn- selected? [t]
  (let [v (try (ns-resolve (:ns t) (:name t)) (catch Throwable _ nil))]
    (or (nil? v) (some? (:test (meta v))))))

;; Run the registered tests grouped by namespace (registration order preserved
;; within each ns), each group wrapped in its ns's :once fixtures. ns-set nil
;; means all.
(defn- run-selected [ns-set]
  (let [ts (filter selected?
                   (if ns-set (filter (fn [t] (contains? ns-set (:ns t))) @registry) @registry))
        ;; grouped once: re-filtering the whole list per namespace made the
        ;; loop O(namespaces x tests) before a single body ran. distinct keeps
        ;; the namespace ORDER (group-by's map order does not survive >8 keys),
        ;; and group-by keeps registration order within each group.
        by-ns (group-by :ns ts)]
    (doseq [n (distinct (map :ns ts))]
      ((fixture (find-ns n) ::once-fixtures)
        (fn [] (doseq [t (get by-ns n)] (run-one t))))))
  nil)

(defn ^:no-doc run-registered [] (run-selected nil))

;; A namespace's test-ns-hook, which test-ns calls instead of testing its vars.
(defn- ns-hook [ns-sym]
  (when (find-ns ns-sym)
    (find-var (symbol (str ns-sym) "test-ns-hook"))))

(declare test-ns)

;; (run-tests 'ns1 'ns2 …) runs only those namespaces' tests, like clojure.test,
;; and (run-tests) is (run-tests *ns*). run-registered runs everything registered.
;; The summary is the namespaces' counters summed, as the reference's
;; (apply merge-with + (map test-ns namespaces)); the process-wide counters stay
;; cumulative for the n-pass/n-fail harness API. test-ns throws "No namespace: x
;; found" for one that never loaded, after the namespaces ahead of it have run
;; and with no summary, as the JVM does.
(defn run-tests
  "Runs all tests in the given namespaces; prints results.
  Defaults to current namespace if none given.  Returns a map
  summarizing test results."
  ([] (run-tests *ns*))
  ([& nses]
   (let [summary (assoc (apply merge-with + (map test-ns nses))
                        :type :summary)]
     (do-report summary)
     summary)))

;; The reference's report methods, line for line.
(defmethod report :summary [m]
  (with-test-out
    (println "\nRan" (:test m) "tests containing"
             (+ (:pass m) (:fail m) (:error m)) "assertions.")
    (println (:fail m) "failures," (:error m) "errors.")))

(defmethod report :begin-test-ns [m]
  (with-test-out
    (println "\nTesting" (ns-name (:ns m)))))

;; Ignore these message types:
(defmethod report :end-test-ns [_m])
(defmethod report :begin-test-var [_m])
(defmethod report :end-test-var [_m])

;; --- var-level API (clojure.test parity) -------------------------------------


(defn test-var
  "If v has a function in its :test metadata, calls that function,
  with *testing-vars* bound to (conj *testing-vars* v)."
  {:dynamic true, :added "1.1"}
  [v]
  (when-let [t (:test (meta v))]
    (binding [*testing-vars* (conj *testing-vars* v)]
      (do-report {:type :begin-test-var :var v})
      (inc-report-counter :test)
      (try
        (t)
        (catch Throwable e
          (do-report {:type :error
                      :message "Uncaught exception, not in assertion."
                      :expected nil :actual e})))
      (do-report {:type :end-test-var :var v}))))

(defn test-vars
  "Groups vars by their namespace and runs test-var on them with
  appropriate fixtures applied."
  {:added "1.6"}
  [vars]
  (doseq [[n vars] (group-by (comp :ns meta) vars)]
    (let [each (fixture n ::each-fixtures)]
      ((fixture n ::once-fixtures)
       (fn []
         (doseq [v vars]
           (when (:test (meta v))
             (each (fn [] (test-var v))))))))))

(defmacro run-test
  "Runs a single test.

  Because the intent is to run a single test, there is no check for the namespace test-ns-hook."
  [test-symbol]
  (let [test-var (resolve test-symbol)]
    (cond
      (nil? test-var)
      (binding [*out* *err*]
        (println "Unable to resolve" test-symbol "to a test function."))

      (not (-> test-var meta :test))
      (binding [*out* *err*]
        (println test-symbol "is not a test."))

      :else
      `(clojure.test/run-test-var (var ~(symbol (str (ns-name (:ns (meta test-var))))
                                                (str (:name (meta test-var)))))))))

(defn run-test-var
  "Runs the tests for a single Var, with fixtures executed around the test, and
  summary output after."
  [v]
  (let [rc (ref *initial-report-counters*)]
    (binding [*report-counters* rc
              *run-counters* rc]
      (let [ns-obj (-> v meta :ns)
            summary (do
                      (do-report {:type :begin-test-ns :ns ns-obj})
                      (test-vars [v])
                      (do-report {:type :end-test-ns :ns ns-obj})
                      (assoc @rc :type :summary))]
        (do-report summary)
        summary))))

(defn successful?
  "True when the test summary reports no failures and no errors."
  [summary]
  (and (zero? (:fail summary 0)) (zero? (:error summary 0))))

(defn test-all-vars
  "Calls test-vars on every var interned in the namespace, with fixtures."
  [n]
  (test-vars (vals (ns-interns (if (symbol? n) n (ns-name n))))))

(defn test-ns
  "If the namespace defines test-ns-hook, calls that; otherwise tests every var in
  it. Counts go to a ref bound for the call, whose contents are returned."
  [n]
  (let [ns-sym (ns-name (the-ns n))
        rc (ref *initial-report-counters*)]
    (binding [*report-counters* rc
              *run-counters* rc]
      (do-report {:type :begin-test-ns :ns (find-ns ns-sym)})
      (if-let [hook (ns-hook ns-sym)]
        ((var-get hook))
        (test-all-vars ns-sym))
      (do-report {:type :end-test-ns :ns (find-ns ns-sym)}))
    @rc))

(defn run-all-tests
  "Runs the tests in every loaded namespace, or in those whose name matches re."
  ([] (apply run-tests (map ns-name (all-ns))))
  ([re] (apply run-tests (filter (fn [n] (re-matches re (name n)))
                                 (map ns-name (all-ns))))))
