;; clojure.core.protocols' reduce protocols called directly: what coll-reduce,
;; kv-reduce and internal-reduce answer for values that do not implement them
;; themselves. reduce and reduce-kv consulting a type's own impl are corpus rows
;; ("reduce / core.protocols" and "reduce / a type's own impl"). Every
;; expectation below was captured from reference Clojure 1.12.8, and the file
;; prints the same CORE-PROTOCOLS OK there.
(ns core-protocols-test
  (:require [clojure.core.protocols :as p]))

(def failures (atom 0))

(defn check [label got want]
  (if (= got want)
    true
    (do (swap! failures inc)
        (println "core-protocols FAIL:" label "\n  want" (pr-str want) "\n  got " (pr-str got))
        false)))

(check "coll-reduce over values with no impl of their own"
       [(p/coll-reduce [1 2 3] +) (p/coll-reduce [1 2 3] + 10) (p/coll-reduce nil +) (p/coll-reduce nil + 5)
        (p/coll-reduce "ab" str) (p/coll-reduce {:a 1} conj []) (p/coll-reduce (range 4) + 10)
        (p/coll-reduce (eduction (map inc) [1 2]) +) (p/coll-reduce (java.util.ArrayList. [1 2]) +)]
       [6 16 0 5 "ab" [[:a 1]] 16 5 3])
(check "coll-reduce stops at a Reduced f returns, not at a Reduced element"
       [(p/coll-reduce [(reduced 1) 2] (fn [a x] x)) (p/coll-reduce [1 2 3] (fn [a x] (reduced x)) 0)]
       [2 1])
(check "kv-reduce over values with no impl of their own"
       [(p/kv-reduce {:a 1} (fn [a k v] (+ a v)) 0) (p/kv-reduce nil + 7) (p/kv-reduce [5 6] (fn [a k v] (+ a v)) 0)
        (p/kv-reduce (sorted-map 1 2) (fn [a k v] (+ a k v)) 0)]
       [1 7 11 3])
(check "internal-reduce walks a seq, stopping at a Reduced f returns"
       [(p/internal-reduce (seq [1 2 3]) + 0) (p/internal-reduce nil + 3)
        (p/internal-reduce (seq [(reduced 1) 2]) (fn [a x] x) 0)
        (p/internal-reduce (seq [1 2 3]) (fn [a x] (if (= x 2) (reduced :stop) x)) 0)]
       [6 3 1 :stop])
(check "every value satisfies the reduce protocols"
       [(satisfies? p/CollReduce [1]) (satisfies? p/CollReduce nil) (satisfies? p/IKVReduce {})
        (satisfies? p/IKVReduce nil) (satisfies? p/InternalReduce (seq [1]))]
       [true true true true true])

(deftype Own [] p/CollReduce (coll-reduce [_ f] :two) (coll-reduce [_ f v] [:three v]))
(defrecord Rec [a])
(extend-protocol p/CollReduce Rec (coll-reduce ([c f] :rtwo) ([c f v] [:rthree v])))
(check "a type's own impl answers the protocol and reduce alike"
       [(p/coll-reduce (Own.) +) (p/coll-reduce (Own.) + 0) (reduce + (Own.)) (reduce + 0 (Own.))
        (p/kv-reduce (->Rec 2) (fn [a k v] (conj a k)) []) (reduce-kv (fn [a k v] (conj a k)) [] (->Rec 2))]
       [:two [:three 0] :two [:three 0] [:rthree []] [:rthree []]])

;; CollReduce's and IKVReduce's defaults ask no protocol, so an impl may hand its
;; own value back to one
(defrecord Deleg [a])
(def object-coll-reduce (get-in p/CollReduce [:impls Object :coll-reduce]))
(def object-kv-reduce (get-in p/IKVReduce [:impls Object :kv-reduce]))
(when object-coll-reduce
  (extend Deleg
    p/CollReduce {:coll-reduce (fn ([c f] (object-coll-reduce c f)) ([c f v] (object-coll-reduce c f v)))}
    p/IKVReduce {:kv-reduce (fn [c f v] (object-kv-reduce c f v))})
  (check "an impl that calls the default for its own value"
         [(reduce conj [] (->Deleg 1)) (reduce (fn [a x] x) (->Deleg 1)) (reduce-kv (fn [a k v] (conj a k v)) [] (->Deleg 1))]
         [[[:a 1]] [:a 1] [:a 1]]))

(if (zero? @failures)
  (println "CORE-PROTOCOLS OK")
  (println "CORE-PROTOCOLS FAIL:" @failures "failure(s)"))
