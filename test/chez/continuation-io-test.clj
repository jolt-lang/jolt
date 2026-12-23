;; A multi-shot continuation (jolt.scheme's call/cc) resumed after the I/O it
;; was captured in has moved on (stdlib/jolt/scheme.clj, MULTI-SHOT
;; CONTINUATIONS). clojure.data.json's readers refuse a key-fn or value-fn that
;; returns again after the read went on, both the native string parser
;; (json.ss) and data.json's own reader (json.clj, which read over a stream and
;; read-str with :bigdec take); callbacks that return once, nested or not,
;; are untouched. A lazy seq whose realization a continuation escaped ends at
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
