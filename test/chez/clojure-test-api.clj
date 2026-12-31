;; clojure.test public-surface gate: the vars that are not `is`/`deftest` but that
;; real suites and test runners reach for. Every expectation here is reference
;; clojure.test behavior, checked against `clojure -M` on the same inputs.
;;
;; Kept separate from clojure-test.clj (which gates the assertion/report/fixture
;; machinery) so a missing var reads as a missing var. Prints the
;; `CLOJURE-TEST-API OK` / `FAIL` sentinel smoke.sh greps.
(ns clojure-test-api
  (:require [clojure.test :as t :refer [deftest is]]
            [clojure.string :as str]))

(def ^:private fails (atom []))
(def ^:private passes (atom 0))

(defn- ok= [got want label]
  (if (= got want)
    (swap! passes inc)
    (swap! fails conj (str label ": want " (pr-str want) " got " (pr-str got)))))

;; --- *test-out* / with-test-out --------------------------------------------------
;; A reporter that captures test output binds *test-out*; everything clojure.test
;; prints must go through it. This is what test.check's clojure-test integration
;; needs (with-test-out*).
(ok= (let [sw (java.io.StringWriter.)]
       (binding [t/*test-out* sw] (t/with-test-out (print "captured")))
       (str sw))
     "captured"
     "with-test-out binds *out* to *test-out*")

(deftest ^:private api-failing-test
  (is (= 1 2)))

;; the FAIL line clojure.test prints for a failing assertion goes to *test-out*
(ok= (let [sw (java.io.StringWriter.)]
       (binding [t/*test-out* sw] (t/test-var #'api-failing-test))
       (boolean (str/includes? (str sw) "FAIL")))
     true
     "a failure report is written to *test-out*")

;; --- report is ^:dynamic ---------------------------------------------------------
;; A suite that installs its own reporter for the duration of a run rebinds report
;; rather than adding methods. test.check's clojure-test suite does; so does any
;; TAP/JUnit reporter.
(ok= (let [got (atom nil)]
       [(binding [t/report (fn [_] (reset! got :seen))] (t/do-report {:type :pass}) @got)
        (some? (:dynamic (meta #'t/report)))])
     [:seen true]
     "clojure.test/report is dynamic and rebindable")

;; --- successful? -----------------------------------------------------------------
(ok= [(t/successful? {:test 1 :pass 1 :fail 0 :error 0})
      (t/successful? {:test 1 :pass 0 :fail 1 :error 0})
      (t/successful? {:test 1 :pass 0 :fail 0 :error 1})
      (t/successful? {})]
     [true false false true]
     "successful? is (and (zero? fail) (zero? error)), absent keys count as zero")

;; --- compose-fixtures / join-fixtures --------------------------------------------
(ok= (let [log (atom [])
           f1 (fn [g] (swap! log conj :f1-in) (g) (swap! log conj :f1-out))
           f2 (fn [g] (swap! log conj :f2-in) (g) (swap! log conj :f2-out))]
       ((t/compose-fixtures f1 f2) (fn [] (swap! log conj :body)))
       @log)
     [:f1-in :f2-in :body :f2-out :f1-out]
     "compose-fixtures nests f2 inside f1")

(ok= (let [log (atom [])
           mk (fn [k] (fn [g] (swap! log conj k) (g)))]
       ((t/join-fixtures [(mk :a) (mk :b) (mk :c)]) (fn [] (swap! log conj :body)))
       @log)
     [:a :b :c :body]
     "join-fixtures composes in order")

(ok= (let [ran (atom false)]
       ((t/join-fixtures []) (fn [] (reset! ran true)))
       @ran)
     true
     "join-fixtures of nothing is still a valid fixture")

;; --- function? / get-possibly-unbound-var ----------------------------------------
(def ^:private a-value 42)
(defn- a-fn [] 1)

(ok= [(t/function? inc) (t/function? 'inc) (t/function? 'when) (t/function? 42)
      (t/function? 'clojure-test-api/a-fn) (t/function? 'clojure-test-api/a-value)]
     [true true false false true false]
     "function? sees through a symbol but rejects a macro")

(ok= (t/get-possibly-unbound-var #'a-value) 42
     "get-possibly-unbound-var is var-get for a bound var")

;; --- testing-vars-str / testing-contexts-str -------------------------------------
(ok= (binding [t/*testing-vars* (list #'a-fn)]
       (t/testing-vars-str {:file "f.clj" :line 7}))
     "(a-fn) (f.clj:7)"
     "testing-vars-str renders the var names then file:line")

(ok= (t/testing (str "outer") (t/testing "inner" (t/testing-contexts-str)))
     "outer inner"
     "testing-contexts-str joins outermost first")

;; --- assert-predicate / assert-any / try-expr ------------------------------------
;; The building blocks a library uses to write its own assert-expr method. Each
;; returns FORMS, so check that evaluating them reports the right way.
(defmethod t/assert-expr 'api-pred? [msg form]
  (t/assert-predicate msg form))
(defmethod t/assert-expr 'api-any [msg form]
  (t/assert-any msg form))

(defn- tally-of [f]
  (let [before {:pass (t/n-pass) :fail (t/n-fail) :error (t/n-error)}]
    (binding [t/*test-out* (java.io.StringWriter.)] (f))
    {:pass (- (t/n-pass) (:pass before))
     :fail (- (t/n-fail) (:fail before))
     :error (- (t/n-error) (:error before))}))

(defn- api-pred? [a b] (= a b))
(defmacro api-any [x] `(identity ~x))

(ok= (tally-of #(is (api-pred? 1 1))) {:pass 1 :fail 0 :error 0}
     "assert-predicate passes when the predicate holds")
(ok= (tally-of #(is (api-pred? 1 2))) {:pass 0 :fail 1 :error 0}
     "assert-predicate fails when it does not")
(ok= (tally-of #(is (api-any true))) {:pass 1 :fail 0 :error 0}
     "assert-any passes on a truthy value")
(ok= (tally-of #(is (api-any nil))) {:pass 0 :fail 1 :error 0}
     "assert-any fails on nil")
(ok= (tally-of #(t/try-expr "msg" (api-pred? 1 (throw (ex-info "boom" {})))))
     {:pass 0 :fail 0 :error 1}
     "try-expr turns an unexpected throw into an :error report")

;; --- *load-tests* ----------------------------------------------------------------
;; With *load-tests* false, deftest / with-test / set-test create nothing. The
;; binding has to be in place while the form is MACROEXPANDED, hence eval.
(ok= (binding [t/*load-tests* false]
       (eval '(do (clojure.test/deftest api-not-created (clojure.test/is false))
                  (some? (resolve 'api-not-created)))))
     false
     "*load-tests* false suppresses deftest")

;; --- set-test / deftest- ---------------------------------------------------------
(defn- settable [] :v)
(t/set-test settable (is (= :v (settable))))
(ok= (some? (:test (meta #'settable))) true
     "set-test attaches a :test fn without changing the var's value")
(ok= (settable) :v "set-test leaves the value alone")

(t/deftest- api-private-test (is true))
(ok= (:private (meta #'api-private-test)) true "deftest- marks the var private")

;; --- test-ns / test-all-vars / run-test-var --------------------------------------
;; test-ns returns the counters of a ref bound for that namespace, like the
;; reference: {:test :pass :fail :error}, with no :type.
(let [s (binding [t/*test-out* (java.io.StringWriter.)]
          (t/test-ns 'clojure-test-api))]
  (ok= (contains? s :type) false "test-ns returns the namespace's counters, no :type")
  (ok= (and (pos? (:test s)) (pos? (:fail s))) true
       "test-ns counts this namespace's tests, including the deliberately failing one"))

(ok= (let [before (t/n-pass)]
       (binding [t/*test-out* (java.io.StringWriter.)] (t/run-test-var #'api-private-test))
       (- (t/n-pass) before))
     1
     "run-test-var runs one var's test")

;; --- the report-counter vars a reporter reads ------------------------------------
;; test.check and test.chuck bind and read these around their own reporting.
(ok= t/*initial-report-counters* {:test 0 :pass 0 :fail 0 :error 0}
     "*initial-report-counters* is the zeroed summary")
(ok= (binding [t/*report-counters* (ref t/*initial-report-counters*)]
       (some? t/*report-counters*))
     true
     "*report-counters* is bindable")
(ok= (let [before (t/n-pass)]
       (t/inc-report-counter :pass)
       (- (t/n-pass) before))
     1
     "inc-report-counter bumps a counter by key")
(ok= (t/testing "a" (t/testing "b" (vec t/*testing-contexts*))) ["b" "a"]
     "*testing-contexts* stacks innermost first")

(deftest ^:private api-two-assertions (is true) (is true))

(ok= (let [before (t/n-pass)]
       (binding [t/*test-out* (java.io.StringWriter.)] (t/test-vars [#'api-two-assertions]))
       (- (t/n-pass) before))
     2
     "test-vars runs each var's :test fn")

(ok= (let [before (t/n-pass)]
       (binding [t/*test-out* (java.io.StringWriter.)] (t/run-test api-two-assertions))
       (- (t/n-pass) before))
     2
     "run-test takes the var by name")

;; --- the registry replaces on redefine -------------------------------------
;; deftest used to append unconditionally, so reloading a test namespace in a
;; live image ran its tests once more per reload and reported the extra runs as
;; extra tests (jolt#1096). Re-evaluating a deftest form is the same code path a
;; reload takes, so that is what these drive. Reference clojure.test cannot grow
;; here at all: it finds tests through var metadata, so redefining the var
;; replaces the test — checked against `clojure -M` on the same input.

(def ^:private redef-runs (atom []))

(deftest api-redefined (swap! redef-runs conj :first))
(deftest api-redefined (swap! redef-runs conj :second))

(let [entries (filter (fn [e] (= (quote api-redefined) (:name e))) @t/registry)]
  (ok= (count entries) 1
       "a redefined deftest replaces its registry entry rather than adding one")
  ;; and the entry must carry the NEW body — replacing with the stale thunk
  ;; would be just as wrong as appending, and invisible to a count.
  (reset! redef-runs [])
  ((:fn (first entries)))
  (ok= @redef-runs [:second]
       "the replacement registers the new body, not the original"))

;; a replaced entry keeps its position, so a reload does not reorder a
;; namespace's tests against each other
(deftest api-order-first (is true))
(deftest api-order-second (is true))
(deftest api-order-first (is true))
(ok= (->> @t/registry
          (filter (fn [e] (contains? #{(quote api-order-first) (quote api-order-second)}
                                     (:name e))))
          (mapv :name))
     [(quote api-order-first) (quote api-order-second)]
     "replacing an entry keeps its position in the registry")

;; the entry is keyed by namespace AND name, so the same test name in two
;; namespaces stays two tests. Driven through register-test! directly rather
;; than with in-ns gymnastics; the registry is saved and restored around it.
(let [saved @t/registry]
  (t/register-test! (quote reg-probe-a) (quote shared) (fn [] nil))
  (t/register-test! (quote reg-probe-b) (quote shared) (fn [] nil))
  (ok= (count (filter (fn [e] (= (quote shared) (:name e))) @t/registry)) 2
       "the same test name in two namespaces is two entries")
  (t/register-test! (quote reg-probe-a) (quote shared) (fn [] nil))
  (ok= (count (filter (fn [e] (= (quote shared) (:name e))) @t/registry)) 2
       "re-registering one of them replaces only that namespace's entry")
  (reset! t/registry saved))

;; --- (is (thrown? ...)) answers the thing thrown ----------------------------
;; `is`'s own docstring states it: "checks that an instance of c is thrown from
;; body, fails if not; then returns the thing thrown". It used to answer
;; do-report's value instead -- the counters map on a pass -- so binding the
;; result and asserting on it silently stopped asserting (jolt#1091). Every
;; expectation here was read off JVM Clojure 1.12.
;;
;; quiet? runs an assertion with the report swallowed, so these do not print
;; into the gate's output; the pass/fail counters still move and are checked.
(defn- quiet? [f] (binding [t/*test-out* (java.io.StringWriter.)] (f)))

(ok= (quiet? (fn [] (instance? clojure.lang.ExceptionInfo
                               (is (thrown? clojure.lang.ExceptionInfo
                                            (throw (ex-info "boom" {:a 1})))))))
     true
     "thrown? answers the exception, not the counters")

;; the shape the issue is about, and the reason it matters: on a counters map
;; ex-message is nil, so the inner assertion compared nil to a string and tested
;; nothing at all.
(ok= (quiet? (fn [] (let [ex (is (thrown? clojure.lang.ExceptionInfo
                                          (throw (ex-info "boom" {:a 1}))))]
                      [(ex-message ex) (ex-data ex)])))
     ["boom" {:a 1}]
     "the bound exception carries its message and data")

(ok= (quiet? (fn [] (instance? clojure.lang.ExceptionInfo
                               (is (thrown-with-msg? clojure.lang.ExceptionInfo #"boom"
                                                     (throw (ex-info "boom" {})))))))
     true
     "thrown-with-msg? answers the exception too")

;; a subclass matches and still answers the exception
(ok= (quiet? (fn [] (instance? clojure.lang.ExceptionInfo
                               (is (thrown? RuntimeException (throw (ex-info "sub" {})))))))
     true
     "a subclass match answers the exception")

;; nil when nothing matching the CLASS was thrown, which is the JVM's answer.
;; Worth pinning: answering the exception here would be a fresh divergence
;; rather than a fix, since the JVM's catch names the expected class and a
;; mismatch never reaches it.
(ok= (quiet? (fn [] (is (thrown? clojure.lang.ExceptionInfo :nothing-thrown))))
     nil
     "nothing thrown answers nil")
(ok= (quiet? (fn [] (is (thrown? java.io.IOException (throw (ex-info "wrong class" {}))))))
     nil
     "a non-matching class answers nil")
(ok= (quiet? (fn [] (is (thrown-with-msg? java.io.IOException #"boom"
                                          (throw (ex-info "boom" {}))))))
     nil
     "thrown-with-msg? of a non-matching class answers nil")
;; ...but a matching class with a non-matching message answers the exception:
;; the JVM's e# follows the message test inside the class's own catch.
(ok= (quiet? (fn [] (instance? clojure.lang.ExceptionInfo
                               (is (thrown-with-msg? clojure.lang.ExceptionInfo #"nope"
                                                     (throw (ex-info "boom" {})))))))
     true
     "a non-matching message still answers the exception")

;; the value changed; the reporting must not have
(ok= (let [p (t/n-pass) f (t/n-fail)]
       (quiet? (fn []
                 (is (thrown? clojure.lang.ExceptionInfo (throw (ex-info "x" {}))))
                 (is (thrown-with-msg? clojure.lang.ExceptionInfo #"x" (throw (ex-info "x" {}))))
                 (is (thrown? clojure.lang.ExceptionInfo :nothing-thrown))))
       [(- (t/n-pass) p) (- (t/n-fail) f)])
     [2 1]
     "two passes and one fail still counted as before")

;; --- a captured run keeps its own tally ----------------------------------------
;; test.check's clojure-test suite runs one test var with *report-counters* bound
;; to a fresh ref and report rebound to a recorder, then asserts on both. The
;; results belong to that ref alone: they must not reach the enclosing run's
;; summary or jolt's process-wide tally. Expectations read off JVM Clojure 1.12.
(deftest ^:private api-throws (throw (ex-info "terrible" {})))

(defn- capture [v]
  (let [reports (atom [])
        r0 t/report
        before [(t/n-pass) (t/n-fail) (t/n-error)]]
    (binding [t/*report-counters* (ref t/*initial-report-counters*)
              t/*test-out* (java.io.StringWriter.)
              t/report (fn [m] (swap! reports conj (:type m)) (r0 m))]
      (t/test-var v)
      {:counters @t/*report-counters*
       :types @reports
       :global (mapv - [(t/n-pass) (t/n-fail) (t/n-error)] before)})))

(ok= (capture #'api-failing-test)
     {:counters {:test 1 :pass 0 :fail 1 :error 0}
      :types [:begin-test-var :fail :end-test-var]
      :global [0 0 0]}
     "a failure lands in the bound ref, not the process-wide tally")
(ok= (capture #'api-throws)
     {:counters {:test 1 :pass 0 :fail 0 :error 1}
      :types [:begin-test-var :error :end-test-var]
      :global [0 0 0]}
     "an uncaught throw is reported through report and counted as an error")

(deftest ^:private api-captures-inside
  (is (= 1 (:fail (:counters (capture #'api-failing-test))))))
(ok= (binding [t/*test-out* (java.io.StringWriter.)
               t/*report-counters* (ref t/*initial-report-counters*)]
       (t/test-vars [#'api-captures-inside])
       @t/*report-counters*)
     {:test 1 :pass 1 :fail 0 :error 0}
     "a capture nested in a run does not leak into the run's tally")

;; --- test-ns-hook ----------------------------------------------------------------
;; When a namespace defines test-ns-hook, run-tests and test-ns call it INSTEAD of
;; running every test in the namespace (test.check's own suite uses it to keep
;; its deliberately failing defspecs out of the run).
(let [hns (create-ns 'api-hook-ns)
      ran (atom [])
      saved @t/registry]
  (intern hns (with-meta 'skipped {:test (fn [] (swap! ran conj :skipped))}) nil)
  (intern hns (with-meta 'kept {:test (fn [] (swap! ran conj :kept) (is true))}) nil)
  (intern hns 'test-ns-hook (fn [] (t/test-vars [(ns-resolve hns 'kept)])))
  ;; a deftest-registered test in the namespace is skipped by the hook too
  (t/register-test! 'api-hook-ns 'registered (fn [] (swap! ran conj :registered)))
  (let [s (quiet? (fn [] (t/run-tests 'api-hook-ns)))]
    (ok= [@ran s] [[:kept] {:type :summary :test 1 :pass 1 :fail 0 :error 0}]
         "run-tests calls test-ns-hook instead of running every test"))
  (reset! ran [])
  (let [s (quiet? (fn [] (t/test-ns 'api-hook-ns)))]
    (ok= [@ran s] [[:kept] {:test 1 :pass 1 :fail 0 :error 0}]
         "test-ns calls test-ns-hook and returns that namespace's counters"))
  (reset! t/registry saved))

;; --- deftest's shape: calling the test fn runs it AS a test ---------------------
;; clojure.test's deftest defines the var as (fn [] (test-var (var name))) and puts
;; the body in :test, so the canonical hook (defn test-ns-hook [] (a) (b)) counts
;; each test, brackets it in begin/end-test-var, and turns an uncaught throw into
;; an :error so the tests after it still run. Expectations read off JVM Clojure
;; 1.12 on the same namespace.
(defn- report-trace [f]
  (let [rs (atom []) r0 t/report]
    (binding [t/report (fn [m]
                         (swap! rs conj (if (#{:begin-test-var :end-test-var} (:type m))
                                          [(:type m) (symbol (name (:name (meta (:var m)))))]
                                          (:type m)))
                         (binding [t/*test-out* (java.io.StringWriter.)] (r0 m)))]
      [(f) @rs])))

(ns api-hook-direct (:require [clojure.test :refer [deftest is]]))
(deftest ta (is true))
(deftest tb (throw (ex-info "boom" {})))
(deftest tc (is true) (is true))
(defn test-ns-hook [] (ta) (tb) (tc))

(ns api-fixture-ns (:require [clojure.test :as t :refer [deftest is]]))
(def each-calls (atom 0))
(t/use-fixtures :each (fn [f] (swap! each-calls inc) (f)))
(deftest one (is true))
(defn plain [] 1)

(ns clojure-test-api)

(def ^:private hook-trace
  [{:test 3 :pass 3 :fail 0 :error 1 :type :summary}
   [:begin-test-ns
    [:begin-test-var 'ta] :pass [:end-test-var 'ta]
    [:begin-test-var 'tb] :error [:end-test-var 'tb]
    [:begin-test-var 'tc] :pass :pass [:end-test-var 'tc]
    :end-test-ns :summary]])

(ok= (report-trace (fn [] (t/run-tests 'api-hook-direct)))
     hook-trace
     "a hook calling deftest fns runs each through test-var")

;; no-arg run-tests is (run-tests *ns*): it honors that namespace's hook too
(ok= (report-trace (fn [] (binding [*ns* (the-ns 'api-hook-direct)] (t/run-tests))))
     hook-trace
     "(run-tests) runs *ns* through the same path, hook included")

(ok= [(fn? api-hook-direct/ta)
      (fn? (:test (meta #'api-hook-direct/ta)))
      (= api-hook-direct/ta (:test (meta #'api-hook-direct/ta)))]
     [true true false]
     "deftest's var value is a test-var thunk, its body lives in :test")

(ok= (report-trace (fn [] (binding [t/*report-counters* (ref t/*initial-report-counters*)]
                            (api-hook-direct/ta)
                            @t/*report-counters*)))
     [{:test 1 :pass 1 :fail 0 :error 0}
      [[:begin-test-var 'ta] :pass [:end-test-var 'ta]]]
     "calling a deftest directly reports it as a test")

(ok= (let [v (t/deftest- api-private-t (is true))] [(:private (meta v)) (fn? @v)])
     [true true]
     "deftest- is private and keeps the thunk")

;; :each fixtures wrap test vars only, like clojure.test's (when (:test (meta v)) …)
(ok= (binding [t/*test-out* (java.io.StringWriter.)]
       (t/test-vars [#'api-fixture-ns/one #'api-fixture-ns/plain])
       @api-fixture-ns/each-calls)
     1
     "test-vars runs :each fixtures only around test vars")

;; --- what each kind of assertion reports -----------------------------------------
;; `is` expands through assert-expr whatever the form's head, so the built-in kinds
;; are methods a library can call, replace or wrap, and each reports one event.
(defn- plain [x]
  (cond (instance? Throwable x) [(class x) (ex-message x)]
        (instance? java.util.regex.Pattern x) (str x)
        (seq? x) (map plain x)
        :else x))
(defmacro ^:private reported
  "FORM's value and the events it reports, less where they are from."
  [form]
  `(let [evs# (atom [])
         v# (binding [t/report (fn [m#] (swap! evs# conj (update-vals (dissoc m# :file :line) plain)) :ret)]
              ~form)]
     (into [(plain v#)] @evs#)))
(defn- lt? [a b] (< a b))
(defmacro ^:private lt-macro [a b] `(< ~a ~b))

(ok= (reported (is (lt? (+ 1 2) 2) "why"))
     [false {:type :fail :message "why" :expected '(lt? (+ 1 2) 2) :actual '(not (lt? 3 2))}]
     "a failed call of any function shows its arguments' values")
(ok= (reported (is (lt? 1 (+ 1 1))))
     [true {:type :pass :message nil :expected '(lt? 1 (+ 1 1)) :actual '(lt? 1 2)}]
     "...and so does one that passes")
(ok= (reported (is (lt-macro 3 2)))
     [false {:type :fail :message nil :expected '(lt-macro 3 2) :actual false}]
     "a macro call shows its value")
(ok= (let [m {:k nil}] (reported (is (:k m))))
     [nil {:type :fail :message nil :expected '(:k m) :actual nil}]
     "a keyword call shows its value")
(ok= (reported (is nil "why")) [:ret {:type :fail :message "why"}]
     "nil always fails")
(ok= (reported (is (instance? clojure.lang.IFn$LL "s")))
     [false {:type :fail :message nil :expected '(instance? clojure.lang.IFn$LL "s") :actual String}]
     "instance? shows the value's class, and takes the interface of a primitive fn")
(ok= (reported (is (instance? String (inc 1))))
     [false {:type :fail :message nil :expected '(instance? String (inc 1)) :actual Long}]
     "instance? shows the class")
(ok= (reported (is (thrown? ArithmeticException (inc 1)) "why"))
     [:ret {:type :fail :message "why" :expected '(thrown? ArithmeticException (inc 1)) :actual nil}]
     "thrown? of a body that throws nothing keeps the message it was given")
(ok= (reported (is (thrown? ArithmeticException (throw (RuntimeException. "other")))))
     [:ret {:type :error :message nil :expected '(thrown? ArithmeticException (throw (RuntimeException. "other")))
            :actual [RuntimeException "other"]}]
     "thrown? of a body that throws something else is an error")
(ok= (reported (is (thrown-with-msg? ArithmeticException #"zero" (/ 1 0))))
     [[ArithmeticException "Divide by zero"]
      {:type :pass :message nil :expected (list 'thrown-with-msg? 'ArithmeticException "zero" '(/ 1 0))
       :actual [ArithmeticException "Divide by zero"]}]
     "thrown-with-msg? that matches")
(ok= (reported (is (thrown-with-msg? ArithmeticException #"nope" (/ 1 0)) "why"))
     [[ArithmeticException "Divide by zero"]
      {:type :fail :message "why" :expected (list 'thrown-with-msg? 'ArithmeticException "nope" '(/ 1 0))
       :actual [ArithmeticException "Divide by zero"]}]
     "thrown-with-msg? of another message keeps the message it was given")
(ok= (reported (is (thrown-with-msg? ArithmeticException #"x" (throw (RuntimeException. "x")))))
     [:ret {:type :error :message nil
            :expected (list 'thrown-with-msg? 'ArithmeticException "x" '(throw (RuntimeException. "x")))
            :actual [RuntimeException "x"]}]
     "thrown-with-msg? of another class is an error")
(ok= (reported (is (lt? 1 (throw (RuntimeException. "arg")))))
     [:ret {:type :error :message nil :expected '(lt? 1 (throw (RuntimeException. "arg")))
            :actual [RuntimeException "arg"]}]
     "an argument that throws is an error")
(ok= (reported (t/try-expr "why" (thrown? ArithmeticException (/ 1 0))))
     [[ArithmeticException "Divide by zero"]
      {:type :pass :message "why" :expected '(thrown? ArithmeticException (/ 1 0))
       :actual [ArithmeticException "Divide by zero"]}]
     "try-expr takes the built-in kinds")
(ok= (every? (methods t/assert-expr) [:always-fail :default 'instance? 'thrown? 'thrown-with-msg?]) true
     "the built-in kinds are assert-expr methods")

;; --- fixtures ----------------------------------------------------------------------
;; use-fixtures keeps a namespace's fixtures in its metadata, where a runner that
;; calls the tests itself (kaocha, eftest, cider-nrepl) reads them.
(ns api-fixtures (:require [clojure.test :as t :refer [deftest is]]))
(def ran (atom []))
(defn around [k] (fn [f] (swap! ran conj [k :in]) (f) (swap! ran conj [k :out])))
(t/use-fixtures :once (around :once))
(t/use-fixtures :each (around :a) (around :b))
(deftest one (swap! ran conj :one) (is true))

(ns clojure-test-api)
(defn- fixtures-ran [f] (reset! api-fixtures/ran []) (quiet? f) @api-fixtures/ran)
(def ^:private around-one
  [[:once :in] [:a :in] [:b :in] :one [:b :out] [:a :out] [:once :out]])

(ok= (fixtures-ran (fn [] (t/run-tests 'api-fixtures))) around-one
     "run-tests runs a namespace's fixtures")
(ok= (fixtures-ran (fn [] (let [m (meta (the-ns 'api-fixtures))]
                            ((t/join-fixtures (::t/once-fixtures m))
                             (fn [] ((t/join-fixtures (::t/each-fixtures m))
                                     (fn [] ((:test (meta #'api-fixtures/one))))))))))
     around-one
     "a runner finds them in the namespace's metadata")
(alter-meta! (the-ns 'api-fixtures) assoc ::t/once-fixtures nil ::t/each-fixtures [(api-fixtures/around :mine)])
(ok= (fixtures-ran (fn [] (t/test-vars [#'api-fixtures/one]))) [[:mine :in] :one [:mine :out]]
     "...and can put its own there")
(ok= (try (t/use-fixtures :sometimes identity) (catch IllegalArgumentException e (ex-message e)))
     "No method in multimethod 'use-fixtures' for dispatch value: :sometimes"
     "a kind of fixture nothing defines is an error")
(defmethod t/use-fixtures ::counted [kind & fixtures] [kind (count fixtures)])
(ok= (t/use-fixtures ::counted identity identity) [::counted 2]
     "a library can add a kind of fixture")
(ok= (let [seen (atom [])]
       (binding [t/test-var (fn [v] (swap! seen conj v))]
         (t/test-vars [#'api-fixtures/one]))
       (= @seen [#'api-fixtures/one]))
     true
     "test-var can be rebound for a run")

(let [n @passes f @fails]
  (doseq [m f] (println "clojure-test-api FAIL " m))
  (println "CLOJURE-TEST-API-RESULT pass" n "fail" (count f))
  (println (if (zero? (count f)) "CLOJURE-TEST-API OK" "CLOJURE-TEST-API FAIL"))
  (flush))
