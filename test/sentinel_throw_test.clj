(ns sentinel-throw-test
  (:require [jolt.scheme :as scm]))

;; Regression & soundness tests for jolt.backend-scheme.sentinel (lexical
;; sentinel-throw lowering). Run with JOLT_TIERUP_THRESHOLD=1 (and with
;; JOLT_TRACE=1) so every test exercises the compiled Chez emission rather than
;; the Tier-0 interpreter.

(def my-sentinel (Exception. "sentinel"))
(def mutable-sentinel (Exception. "orig"))
(def my-error    (Error. "fatal-error"))
(def kw-sentinel :stop-sentinel)
(def ^:dynamic *dyn-var* :outer)

(defn dynamic-thrower [] (throw my-sentinel))

(deftype Bomb []
  Object
  (equals [_ _] (throw my-sentinel))
  (toString [_] (throw my-sentinel))
  clojure.lang.ILookup
  (valAt [_ _] (throw my-sentinel))
  (valAt [_ _ _] (throw my-sentinel)))

(defn check-many [label expected f]
  (dotimes [i 1500]
    (let [actual (f)]
      (when-not (= expected actual)
        (throw (ex-info (str "FAIL [" label "] iter " (inc i)
                             ": expected " (pr-str expected)
                             ", got " (pr-str actual))
                        {:label label :expected expected :actual actual}))))))

;; 1. Core lexical & dynamic behavior
(defn f-basic [x]
  (try
    (if (= x 1) :one (throw my-sentinel))
    (catch Exception e
      (if (identical? e my-sentinel) :fallback (throw e)))))

(defn f-nontail [bad?]
  (try
    (+ 10 (if bad? (throw my-sentinel) 5))
    (catch Exception e
      (if (identical? e my-sentinel) :rescued (throw e)))))

(defn f-mixed [mode]
  (try
    (cond
      (= mode :lex) (throw my-sentinel)
      (= mode :dyn) (dynamic-thrower)
      :else :ok)
    (catch Exception e
      (if (identical? e my-sentinel) :caught (throw e)))))

(defn f-nested-same [a b]
  (try
    (if (= a 1)
      (try
        (if (= b 1) :both (throw my-sentinel))
        (catch Exception e
          (if (identical? e my-sentinel) :only-a (throw e))))
      (throw my-sentinel))
    (catch Exception e
      (if (identical? e my-sentinel) :neither (throw e)))))

(defn f-real-oob []
  (try
    (try
      (let [v []]
        (if (= (nth v 0) :x) :hit (throw my-sentinel)))
      (catch Exception e
        (if (identical? e my-sentinel) :wrong (throw e))))
    :no-throw
    (catch IndexOutOfBoundsException _ :oob)))

(defn f-error-not-exception []
  (try
    (try
      (throw my-error)
      (catch Exception e
        (if (identical? e my-error) :wrong (throw e))))
    :no-throw
    (catch Error _ :propagated-error)))

(defn f-error-as-throwable []
  (try
    (throw my-error)
    (catch Throwable e
      (if (identical? e my-error) :caught-throwable (throw e)))))

(defn f-throw-nil-under-throwable []
  (let [s nil]
    (try
      (throw s)
      (catch Throwable e
        (if (identical? e s) :matched-nil (throw e))))))

(defn f-shadowed-local []
  (let [s (Exception. "outer")]
    (try
      (try
        (let [s (Exception. "inner-different")]
          (throw s))
        (catch Exception e
          (if (identical? e s) :wrong-matched-outer (throw e))))
      (catch Exception e
        (.getMessage e)))))

(defn f-binding-finally []
  (let [fin-ran (atom false)]
    (try
      (binding [*dyn-var* :inner]
        (try
          (throw my-sentinel)
          (finally (reset! fin-ran true))))
      (catch Exception e
        (if (identical? e my-sentinel) [*dyn-var* @fin-ran] (throw e))))))

(defn f-opaque-inner []
  (try
    (try
      (throw my-sentinel)
      (catch Exception _ :inner-caught))
    (catch Exception e
      (if (identical? e my-sentinel) :wrong-outer (throw e)))))

(defn f-nested-fn-boundary []
  (let [f (try
            (fn [] (throw my-sentinel))
            (catch Exception e
              (if (identical? e my-sentinel) :wrong (throw e))))]
    (try (f) :no-throw (catch Exception e (if (identical? e my-sentinel) :escaped-fn :other)))))

;; 2. Adversarial soundness cases (lazy-seq, deftype dispatch, IIFE, non-throwable broad catch)
(defn adv-lazy-first [xs]
  (try (first xs)
       (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

(defn adv-lazy-seq [xs]
  (try (if (seq xs) :some (throw my-sentinel))
       (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

(defn adv-bomb-eq [b]
  (try (= b 1)
       (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

(defn adv-bomb-str [b]
  (try (str b)
       (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

(defn adv-bomb-get [b]
  (try (get b :k)
       (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

(defn adv-iife-bare []
  (try ((fn [] (throw my-sentinel)))
       (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

(defn adv-iife-if [c]
  (try (if c ((fn [] (throw my-sentinel))) (throw my-sentinel))
       (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

(defn adv-keyword-sentinel [x]
  (try (if (pos? x) :body (throw kw-sentinel))
       (catch Exception e (if (identical? e kw-sentinel) :handled (throw e)))))

;; Minor #4: var mutated by an intervening finally between throw and catch
(defn adv-finally-mutates-var []
  (let [orig (Exception. "orig")]
    (alter-var-root #'mutable-sentinel (constantly orig))
    (try
      (try
        (try
          (throw mutable-sentinel)
          (finally
            (alter-var-root #'mutable-sentinel (constantly (Exception. "changed")))))
        (catch Exception e
          (if (identical? e mutable-sentinel) :wrong-matched (throw e))))
      (catch Exception e
        (if (identical? e orig) :rethrew-orig :wrong-other)))))

;; Medium #2: handler throwing must not inject a spurious `_sh$N` frame into stack trace
(defn f-handler-throws [x]
  (try
    (if (= x 1) :ok (throw my-sentinel))
    (catch Exception e
      (if (identical? e my-sentinel)
        (throw (ex-info "from-handler" {}))
        (throw e)))))

(defn f-caller-of-handler-throws [x]
  (f-handler-throws x))

(defn check-no-sh-frame! []
  (dotimes [_ 5]
    (try
      (f-caller-of-handler-throws 2)
      (assert false "Expected ex-info from handler")
      (catch Exception e
        (let [frames (mapv str (.getStackTrace e))]
          (assert (not (some #(.contains ^String % "_sh$") frames))
                  (str "Spurious _sh$ frame in stack trace: " (pr-str frames))))))))

;; A nested catch whose name shadows the sentinel local: its throw is a
;; different exception and must not take the outer try's fast path.
(defn f-catch-rebinds-sentinel []
  (let [s (Exception. "outer")]
    (try
      (try (throw (Exception. "inner"))
           (catch Exception s (throw s)))
      (catch Exception e
        (if (identical? e s) :wrong (.getMessage e))))))

;; reify and letfn bodies are fn boundaries: the try's continuation is gone
;; by the time they run (reify) or they may run elsewhere (letfn).
(defn f-reify-escapes []
  (let [r (try (reify Object (toString [_] (throw my-sentinel)))
               (catch Exception e (if (identical? e my-sentinel) :wrong (throw e))))]
    (try (str r) (catch Exception e (if (identical? e my-sentinel) :escaped :other)))))

(defn f-letfn [x]
  (try
    (letfn [(g [] (throw my-sentinel))] (if x (g) :no))
    (catch Exception e (if (identical? e my-sentinel) :handled (throw e)))))

;; The inner handler rethrows the sentinel: it runs inside the outer try.
(defn f-handler-rethrows-outer [x]
  (try
    (try (if x (throw my-sentinel) :a)
         (catch Exception e (if (identical? e my-sentinel) (throw my-sentinel) (throw e))))
    (catch Exception e (if (identical? e my-sentinel) :outer (throw e)))))

;; The nested catches are the shape core.match emits around sequence tests and
;; guards. A guard or action may also throw the sentinel through a call.
(defn f-match-guard [pred action xs]
  (try
    (if (and (sequential? xs) (seq xs))
      (try
        (let [x (first xs)]
          (if (and (pred x) (empty? (rest xs)))
            (action x)
            (throw my-sentinel)))
        (catch Exception e
          (if (identical? e my-sentinel) (throw my-sentinel) (throw e))))
      (throw my-sentinel))
    (catch Exception e
      (if (identical? e my-sentinel) [:fallback xs] (throw e)))))

(defn check-match-guard! []
  (let [failure (Exception. "sentinel")
        fail    (fn [_] (throw failure))
        fatal   (fn [_] (throw my-error))]
    (dotimes [_ 10]
      (assert (= :hit (f-match-guard int? (constantly :hit) '(1))))
      (assert (= [:fallback '(:x)] (f-match-guard int? fail '(:x))))
      (assert (= [:fallback '(1 2)] (f-match-guard int? fail '(1 2))))
      (assert (= [:fallback nil] (f-match-guard fail fail nil)))
      (assert (= [:fallback '(1)]
                 (f-match-guard (fn [_] (throw my-sentinel)) fail '(1))))
      (assert (= [:fallback '(1)]
                 (f-match-guard int? (fn [_] (throw my-sentinel)) '(1))))
      (assert (identical? failure
                          (try (f-match-guard fail identity '(1)) nil (catch Exception e e))))
      (assert (identical? my-error
                          (try (f-match-guard int? fatal '(1)) nil (catch Error e e)))))))

;; A local sentinel jumping out through a finally still runs the finally.
(defn f-local-through-finally []
  (let [s (Exception. "x") log (atom [])]
    [(try
       (try (throw s) (finally (swap! log conj :fin)))
       (catch Exception e (if (identical? e s) :caught (throw e))))
     @log]))

;; load-time-value's expression is hoisted to run as the unit loads, outside
;; the try: a throw in it is an ordinary throw, never a jump to the try's
;; escape continuation, which does not exist there. The emission is checked
;; because eval runs such a form in the tier-0 interpreter.
(defn check-load-time-value! []
  (let [ctx  (scm/call "make-analyze-ctx" "sentinel-throw-test")
        s    ((scm/proc "jolt-ce-emit")
              ((scm/proc "jolt-ce-run-passes")
               ((scm/proc "jolt-ce-analyze") ctx
                '(fn* [x]
                   (try (if x
                          (jolt.host/load-time-value (throw my-sentinel))
                          (throw my-sentinel))
                        (catch Exception e
                          (if (identical? e my-sentinel) :caught (throw e))))))
               ctx))
        i    (.indexOf ^String s "(_ltv$")
        ltv  (when (>= i 0) (subs s i (.indexOf ^String s "(letrec" (int i))))]
    (assert ltv (str "expected a hoisted load-time-value in: " s))
    (assert (.contains ^String s "jolt-lex-bt") "expected the direct throw to be lowered")
    (assert (not (.contains ^String ltv "jolt-lex-bt"))
            (str "load-time-value throw jumps to an out-of-scope continuation: " ltv))
    (println "PASS load-time-value throw")))

;; 3. Emission & linear code-size checks
(defn check-emission-and-linearity! []
  (let [ctx     (scm/call "make-analyze-ctx" "sentinel-throw-test")
        analyze (scm/proc "jolt-ce-analyze")
        passes  (scm/proc "jolt-ce-run-passes")
        emit    (scm/proc "jolt-ce-emit")
        compile-str (fn [form] (emit (passes (analyze ctx form) ctx)))
        mk-nest (fn [depth]
                  (let [body (reduce (fn [acc _]
                                       `(try
                                          (if (dynamic-thrower) :hit (throw my-sentinel))
                                          (catch Exception e#
                                            (if (identical? e# my-sentinel)
                                              ~acc
                                              (throw e#)))))
                                     :base
                                     (range depth))]
                    (list 'fn* [] body)))
        s2 (compile-str (mk-nest 2))
        s8 (compile-str (mk-nest 8))
        ratio (/ (double (count s8)) (double (count s2)))]
    (assert (.contains s2 "jolt-lex-bt") "Expected lexical sentinel lowering (jolt-lex-bt) in emitted Scheme")
    (assert (not (re-find #"\(_gk\$\d+ jolt-lex-bt\)" s2))
            "A tail-position mismatch should return through its guard without an escape")
    (assert (< ratio 6.0)
            (format "Expected linear emitted size across nesting depth (d2=%d d8=%d ratio=%.2fx)"
                    (count s2) (count s8) ratio))
    (printf "PASS emission & linearity (d2=%d d8=%d ratio=%.2fx)\n"
            (count s2) (count s8) ratio)))

;; Run everything
(check-many "basic hit"            :one              #(f-basic 1))
(check-many "basic escape"         :fallback         #(f-basic 2))
(check-many "nontail normal"       15                #(f-nontail false))
(check-many "nontail escape"       :rescued          #(f-nontail true))
(check-many "mixed normal"         :ok               #(f-mixed :ok))
(check-many "mixed lexical"        :caught           #(f-mixed :lex))
(check-many "mixed dynamic"        :caught           #(f-mixed :dyn))
(check-many "nested both"          :both             #(f-nested-same 1 1))
(check-many "nested only-a"        :only-a           #(f-nested-same 1 2))
(check-many "nested neither"       :neither          #(f-nested-same 2 1))
(check-many "real OOB propagates"  :oob              #(f-real-oob))
(check-many "Error not Exception"  :propagated-error #(f-error-not-exception))
(check-many "Error as Throwable"   :caught-throwable #(f-error-as-throwable))
(check-many "throw nil parity"     :matched-nil      #(f-throw-nil-under-throwable))
(check-many "shadowed local"       "inner-different" #(f-shadowed-local))
(check-many "binding/finally"      [:outer true]     #(f-binding-finally))
(check-many "opaque inner catch"   :inner-caught     #(f-opaque-inner))
(check-many "nested fn boundary"   :escaped-fn       #(f-nested-fn-boundary))

(check-many "catch rebinds sentinel" "inner"         #(f-catch-rebinds-sentinel))
(check-many "reify escapes"          :escaped        #(f-reify-escapes))
(check-many "letfn"                  :handled        #(f-letfn true))
(check-many "handler rethrows outer" :outer          #(f-handler-rethrows-outer true))
(check-many "local through finally"  [:caught [:fin]] #(f-local-through-finally))
(check-match-guard!)

(let [bomb (Bomb.)]
  (check-many "adv lazy-seq first"    :handled #(adv-lazy-first (lazy-seq (throw my-sentinel))))
  (check-many "adv lazy-seq seq"      :handled #(adv-lazy-seq (lazy-seq (throw my-sentinel))))
  (check-many "adv deftype equals"    :handled #(adv-bomb-eq bomb))
  (check-many "adv deftype str"       :handled #(adv-bomb-str bomb))
  (check-many "adv deftype valAt"     :handled #(adv-bomb-get bomb))
  (check-many "adv IIFE bare"         :handled #(adv-iife-bare))
  (check-many "adv IIFE in if"        :handled #(adv-iife-if true))
  (check-many "adv keyword sentinel"  :handled #(adv-keyword-sentinel -1))
  (check-many "adv finally var mut"   :rethrew-orig #(adv-finally-mutates-var)))

(check-no-sh-frame!)
(check-load-time-value!)
(check-emission-and-linearity!)
(println "ALL SENTINEL-THROW TESTS PASSED!")
