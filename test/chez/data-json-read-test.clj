(ns data-json-read-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is run-tests testing]])
  (:import [java.io EOFException]))

(defn keep-value [_ value] value)

(deftest callback-order
  (let [calls (atom [])
        key-fn (fn [key]
                 (swap! calls conj [:key key])
                 (keyword key))
        value-fn (fn [key value]
                   (swap! calls conj [:value key value])
                   (if (= key :n) (inc value) value))]
    (is (= [{:outer [0 {:n 2} false] :tail nil}]
           (json/read-str "[{\"outer\":[0,{\"n\":1},false],\"tail\":null}]"
                          :key-fn key-fn :value-fn value-fn)))
    (is (= [[:key "outer"] [:key "n"] [:value :n 1]
            [:value :outer [0 {:n 2} false]] [:key "tail"] [:value :tail nil]]
           @calls)))
  (let [keys-seen (atom [])]
    (is (= [{"a" 1} {"a" 2}]
           (json/read-str "[{\"a\":1},{\"a\":2}]"
                          :value-fn (fn [key value]
                                      (swap! keys-seen conj key)
                                      value))))
    (is (= ["a" "a"] @keys-seen))
    (is (not (apply identical? @keys-seen)))))

(deftest omit-and-replace-entries
  (let [value-fn (fn omit-zeros [_ value]
                   (if (= value 0) omit-zeros value))]
    (is (= {:a 2 :b false :c nil}
           (json/read-str "{\"a\":1,\"a\":0,\"b\":false,\"c\":null,\"a\":2,\"d\":0}"
                          :key-fn keyword :value-fn value-fn)))
    (is (= {"a" 1} (json/read-str "{\"a\":1,\"a\":0}" :value-fn value-fn)))
    (is (= {} (json/read-str "{\"a\":0,}" :value-fn value-fn)))
    (is (thrown-with-msg? Exception #"empty entry"
                          (json/read-str "{\"a\":1,}" :value-fn value-fn))))
  (testing "Callable collections and equality with the callback"
    (is (= {"a" 7 "b" 2}
           (json/read-str "{\"a\":1,\"b\":2}" :value-fn {"a" 7})))
    (is (= {} (json/read-str "{\"outer\":{\"a\":1}}" :value-fn {"a" 1}))))
  (is (= {nil [nil 1]}
         (json/read-str "{\"a\":1}" :key-fn {} :value-fn vector)))
  (let [value-fn (fn omit-zero [_ value] (if (= 0 value) omit-zero value))]
    (is (= (zipmap (range 10) (range 1 11))
           (json/read-str (str "{\"0\":1,\"1\":2,\"2\":3,\"3\":4,\"4\":5,"
                               "\"5\":6,\"6\":7,\"7\":8,\"8\":9,\"9\":10,\"9\":0}")
                          :key-fn parse-long :value-fn value-fn)))))

(deftest callback-errors
  (let [failure (ex-info "callback failed" {:cause :callback})
        fail! (fn [& _] (throw failure))
        caught (fn [input options]
                 (try (json/read-str input options)
                      (catch Exception e e)))]
    (is (identical? failure (caught "{\"a\":?}" {:key-fn fail! :value-fn keep-value})))
    (is (identical? failure (caught "{\"a\":1,?" {:value-fn fail!})))
    (is (= "JSON error (missing `:` in object)"
           (ex-message (caught "{\"a\" 1}" {:key-fn fail! :value-fn fail!}))))
    (is (= "JSON error (expected true)"
           (ex-message (caught "{\"a\":tru}" {:value-fn fail!}))))
    (testing "the reader's missing-colon error wins over a key-fn with no value-fn"
      (is (= "JSON error (missing `:` in object)"
             (ex-message (caught "{\"a\" 1}" {:key-fn fail!}))))
      (is (= "JSON error (missing `:` in object)"
             (ex-message (caught "{\"a\"" {:key-fn fail!})))))
    (testing "a literal true key-fn is not a fn, with or without a value-fn"
      (is (instance? ClassCastException (caught "{\"a\":1}" {:key-fn true})))
      (is (instance? ClassCastException
                     (caught "{\"a\":1}" {:key-fn true :value-fn keep-value}))))))

(deftest eof-and-options
  (is (thrown-with-msg? EOFException #"end-of-file"
                        (json/read-str " \t" :value-fn keep-value)))
  (is (thrown-with-msg? EOFException #"EOF in object"
                        (json/read-str "{\"a\":1" :value-fn keep-value :eof-error? false)))
  (is (= :eof (json/read-str " \t" {:value-fn keep-value :eof-error? false :eof-value :eof})))
  (is (= {"a" true} (json/read-str "{\"a\":true} extra" :value-fn keep-value)))
  (is (= ["  extra" {:a 2}]
         (json/read-str "{\"a\":1}  extra"
                        :key-fn keyword :value-fn (fn [_ v] (inc v))
                        :extra-data-fn (fn [value reader] [(slurp reader) value]))))
  (is (= {:n 1.25M}
         (json/read-str "{\"n\":1.25}" :key-fn keyword :bigdec true
                        :value-fn (fn [_ value]
                                    (is (instance? java.math.BigDecimal value))
                                    value))))
  (is (= {"a" 1} (json/read-str "{\"a\":1}" :key-fn false :value-fn keep-value)))
  (is (= {"a" 1} (json/read-str "{\"a\":1}" :key-fn false)))
  (is (= {"a" 1} (json/read-str "{\"a\":1}" :value-fn nil)))
  (is (= {:a 1} (json/read-str "{\"a\":1}" :key-fn keyword :value-fn false))))

(let [{:keys [fail error]} (run-tests 'data-json-read-test)]
  (when (pos? (+ fail error))
    (System/exit 1)))
