(ns jolt.passes.types.annotations
  "Pure IR annotations derived from inferred call and result types."
  (:require [jolt.ir :refer [ann-ir]]
            [jolt.passes.types.lattice :refer [nilable? strip-nilable]]))

(defn annotate-numeric-read
  "NODE, a read or call of type RT, marked with what the numeric pass takes from
  it: :num-read :double for a flonum, and :num-nilable beside it for a flonum or
  nil. MAYBE-DBL is arithmetic, which that pass types on its own."
  [node rt maybe-dbl]
  (cond
    maybe-dbl node
    ;; an earlier pass may have proven less
    (= rt :double) (ann-ir (if (get node :num-nilable) (dissoc node :num-nilable) node)
                           :num-read :double)
    (and (nilable? rt) (= :double (strip-nilable rt)))
    (ann-ir node :num-read :double :num-nilable true)
    :else node))

;; The Chez primitive a clojure.core call over PROVEN-string operands lowers to,
;; or nil for "keep the generic call". This is the collection lattice reaching an
;; emit site: until now :str/:vec/:phm were computed and then read by nothing but
;; the checker, and only :struct ever changed what was emitted.
;;
;; count on a string: jolt-count runs four failed type tests (pvec/pmap/pset)
;; before it reaches its string? arm. str on strings: a var-deref, a jolt-invoke
;; and str's own render loop, to concatenate.
;;
;; The targets are the nil-tolerant jolt-str-* natives, NOT string-length and
;; string-append directly, because a :str can come from a DECLARED ^String hint and
;; a hint is not a nil proof — while (count nil) is 0 and (str nil) is "". Same rule
;; as :nilable on the struct path: where nil is possible, keep the nil-safe form.
;;
;; str needs EVERY argument proven, and stops at three arguments: past that the
;; enumerated natives would be a family with no end, and str's own loop is fine. At
;; ONE argument str is the identity on a string, which is const-fold's business.
;;
;; Deliberately NOT here: nth and get over a proven vector. pvec? is already the
;; FIRST arm of jolt-nth, so a specialization would save one type test and cost a
;; second emit path.
(defn str-prim-op [cn n ares]
  (let [all-str? (and (pos? n) (every? (fn [r] (= :str (nth r 0))) ares))]
    (cond
      (and (= cn "count") (= n 1) all-str?) "jolt-str-count"
      (and (= cn "str") (= n 2) all-str?) "jolt-str-cat2"
      (and (= cn "str") (= n 3) all-str?) "jolt-str-cat3"
      :else nil)))
