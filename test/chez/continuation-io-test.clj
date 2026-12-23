;; A multi-shot continuation (jolt.scheme's call/cc) resumed after the I/O it
;; was captured in has moved on (stdlib/jolt/scheme.clj, MULTI-SHOT
;; CONTINUATIONS). clojure.data.json's readers refuse a key-fn or value-fn that
;; returns again after the read went on, both the native string parser
;; (json.ss) and data.json's own reader (json.clj, which read over a stream and
;; read-str with :bigdec take), whether the read went on, returned or threw;
;; callbacks that return once, nested or not, are untouched, and one that
;; captured and threw out of the read without returning resumes as the read
;; would have. A lazy seq whose realization a continuation escaped ends at
;; that chunk when walked again, as the JVM's does after the fn throws.
(ns continuation-io-test
  (:require [jolt.scheme :as scheme] [clojure.data.json :as json]))

(def capture (scheme/proc "call/cc"))
(def fails (atom 0))
(defn check [label expected actual]
  (when-not (= expected actual)
    (swap! fails inc)
    (println "continuation-io FAIL:" label "expected" (pr-str expected) "got" (pr-str actual))))

(defn refused [f]
  (try (f) :not-refused
       (catch IllegalStateException e
         (if (re-find #"cannot be resumed" (ex-message e)) :refused [:other (ex-message e)]))
       (catch Throwable e [:threw (class e) (ex-message e)])))

;; capture in the callback for key :b, resume once after the read returned
(defn after-return [read-with]
  (let [saved (atom nil) n (atom 0)
        out (read-with (fn [k] (if (= k :b) (capture (fn [c] (reset! saved c) k)) k)))]
    (if (= 1 (swap! n inc)) (@saved :b) out)))

;; capture in the callback for :b, resume once from the callback for :d
(defn mid-read [read-with]
  (let [saved (atom nil) resumed (atom false)]
    (read-with (fn [k]
                 (cond (= k :b) (capture (fn [c] (reset! saved c) k))
                       (and (= k :d) (compare-and-set! resumed false true)) (@saved :b)
                       :else k)))))

(def text "{\"a\": 1, \"b\": {\"x\": [1, 2]}, \"c\": 3, \"d\": {\"y\": 4}, \"e\": 5}")
(def want {:a 1 :b {:x [1 2]} :c 3 :d {:y 4} :e 5})

(doseq [[label read-with]
        [["read-str key-fn" (fn [g] (json/read-str text :key-fn (comp g keyword)))]
         ["read-str value-fn" (fn [g] (json/read-str text :key-fn keyword :value-fn (fn [k v] (g k) v)))]
         ["read-str :bigdec key-fn" (fn [g] (json/read-str text :bigdec true :key-fn (comp g keyword)))]
         ["read-str :bigdec value-fn" (fn [g] (json/read-str text :bigdec true :key-fn keyword
                                                             :value-fn (fn [k v] (g k) v)))]
         ["read key-fn" (fn [g] (json/read (java.io.StringReader. text) :key-fn (comp g keyword)))]
         ["read value-fn" (fn [g] (json/read (java.io.StringReader. text) :key-fn keyword
                                             :value-fn (fn [k v] (g k) v)))]]]
  (check (str label ", returning once") want (read-with identity))
  (check (str label ", resumed after return") :refused (refused #(after-return read-with)))
  (check (str label ", resumed mid-read") :refused (refused #(mid-read read-with))))

;; the read fails on its own after the "b" callback returned, and the caller
;; catches that; resuming the callback is refused, not read on past the bad
;; token
(defn after-error [read-with]
  (let [saved (atom nil) n (atom 0)
        out (try (read-with (fn [k] (if (= k "b") (capture (fn [c] (reset! saved c) k)) k)))
                 (catch IllegalStateException e (throw e))
                 (catch Exception e :parse-error))]
    (cond (and @saved (= 1 (swap! n inc))) (@saved "b")
          (= out :parse-error) (throw (IllegalStateException. "cannot be resumed (repeated parse error)"))
          :else out)))

(doseq [[label read-with]
        [["read-str key-fn" (fn [t g] (json/read-str t :key-fn g))]
         ["read-str value-fn" (fn [t g] (json/read-str t :value-fn (fn [k v] (g k) v)))]
         ["read-str :bigdec key-fn" (fn [t g] (json/read-str t :bigdec true :key-fn g))]
         ["read-str :bigdec value-fn" (fn [t g] (json/read-str t :bigdec true :value-fn (fn [k v] (g k) v)))]
         ["read key-fn" (fn [t g] (json/read (java.io.StringReader. t) :key-fn g))]
         ["read value-fn" (fn [t g] (json/read (java.io.StringReader. t) :value-fn (fn [k v] (g k) v)))]]
        t ["{\"b\":x 2,\"c\":3}" "{\"a\":[1,2],\"b\":x[7],\"c\":3}" "[{\"b\":tru 7},8]"
           "{\"b\":2 ;,\"c\":3}" "{\"b\":1"]]
  ;; refused, or (where the error came before the input moved past the
  ;; callback) the same parse error again: never data
  (let [r (refused #(after-error (fn [g] (read-with t g))))]
    (check (str label ", resumed after a parse error in " t) true
           (= r :refused))))

;; a callback that captures and then throws out of the read never returned, and
;; the input has not moved past it: resuming it carries on as the read would
;; have, with what it is resumed with
(defn restarted [read-with]
  (let [saved (atom nil) n (atom 0)
        out (try (read-with (fn [k] (if (= k "b") (capture (fn [c] (reset! saved c) (throw (ex-info "stop" {})))) k)))
                 (catch clojure.lang.ExceptionInfo e :stopped))]
    (if (= 1 (swap! n inc)) (@saved "b!") out)))
(doseq [[label read-with want]
        [["read-str key-fn" (fn [g] (json/read-str "{\"a\":1,\"b\":2,\"c\":3}" :key-fn g)) {"a" 1 "b!" 2 "c" 3}]
         ["read-str :bigdec key-fn" (fn [g] (json/read-str "{\"a\":1,\"b\":2,\"c\":3}" :bigdec true :key-fn g))
          {"a" 1 "b!" 2 "c" 3}]
         ["read key-fn" (fn [g] (json/read (java.io.StringReader. "{\"a\":1,\"b\":2,\"c\":3}") :key-fn g))
          {"a" 1 "b!" 2 "c" 3}]
         ["read value-fn" (fn [g] (json/read (java.io.StringReader. "{\"a\":1,\"b\":2,\"c\":3}")
                                             :value-fn (fn [k v] (let [r (g k)] (if (= k "b") [r v] v)))))
          {"a" 1 "b" ["b!" 2] "c" 3}]
         ["read-str value-fn" (fn [g] (json/read-str "{\"a\":1,\"b\":2,\"c\":3}"
                                                     :value-fn (fn [k v] (let [r (g k)] (if (= k "b") [r v] v)))))
          {"a" 1 "b" ["b!" 2] "c" 3}]]]
  (check (str label ", captured then thrown out of, resumed") want
         (try (restarted read-with) (catch Throwable e [:threw (ex-message e)]))))

;; nested objects call the inner callbacks between an outer key-fn and its
;; value-fn: a read that resumes nothing is never refused
(check "nested callbacks, read-str"
       {"A" {"B" {"C" 2}} "D" [{"E" 3}]}
       (json/read-str "{\"a\": {\"b\": {\"c\": 1}}, \"d\": [{\"e\": 2}]}"
                      :key-fn clojure.string/upper-case :value-fn (fn [k v] (if (number? v) (inc v) v))))
(check "nested callbacks, read"
       {"A" {"B" {"C" 2}} "D" [{"E" 3}]}
       (json/read (java.io.StringReader. "{\"a\": {\"b\": {\"c\": 1}}, \"d\": [{\"e\": 2}]}")
                  :key-fn clojure.string/upper-case :value-fn (fn [k v] (if (number? v) (inc v) v))))

;; an escape out of a chunk's realization, then a resume from earlier in the
;; walk: the seq ends at the abandoned chunk (5984..6015), 5983 elements on
(let [saved (atom nil) resumed (atom false)
      r (vec (map (fn [x]
                    (cond (= x 2) (capture (fn [k] (reset! saved k) x))
                          (and (= x 6000) (compare-and-set! resumed false true)) (@saved 20)
                          :else x))
                  (range 10000)))]
  (check "a lazy seq resumed past an escaped chunk ends at it" [5984 20 5983] [(count r) (nth r 2) (peek r)]))

(when (zero? @fails) (println "CONTINUATION-IO OK"))
