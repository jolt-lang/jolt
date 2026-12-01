;   Copyright (c) Rich Hickey. All rights reserved.
;   The use and distribution terms for this software are covered by the
;   Eclipse Public License 1.0 (http://opensource.org/licenses/eclipse-1.0.php)
;   which can be found in the file epl-v10.html at the root of this distribution.

;; Ported from clojure.data (Stuart Halloway). As in the reference, partitioning
;; and diffing dispatch through the EqualityPartition and Diff protocols, so a
;; deftype or defrecord that implements them (datahike's DB does) supplies its
;; own answer. jolt's collections report java.util.Set/List/Map ancestry and a
;; record reports java.util.Map, so the host-type extensions below cover them.
(ns clojure.data
  "Non-core data functions."
  (:require [clojure.set :as set]))

(declare diff)

(defn- atom-diff [a b]
  (if (= a b) [nil nil a] [a b nil]))

;; Convert an associative-by-numeric-index collection into an equivalent vector,
;; with nil for any missing keys.
(defn- vectorize [m]
  (when (seq m)
    (reduce
     (fn [result [k v]] (assoc result k v))
     (vec (repeat (apply max (keys m)) nil))
     m)))

(defn- diff-associative-key
  "Diff associative things a and b, comparing only the key k."
  [a b k]
  (let [va (get a k)
        vb (get b k)
        [a* b* ab] (diff va vb)
        in-a (contains? a k)
        in-b (contains? b k)
        same (and in-a in-b
                  (or (not (nil? ab))
                      (and (nil? va) (nil? vb))))]
    [(when (and in-a (or (not (nil? a*)) (not same))) {k a*})
     (when (and in-b (or (not (nil? b*)) (not same))) {k b*})
     (when same {k ab})]))

(defn- diff-associative
  "Diff associative things a and b, comparing only keys in ks."
  [a b ks]
  (reduce
   (fn [diff1 diff2] (doall (map merge diff1 diff2)))
   [nil nil nil]
   (map (partial diff-associative-key a b) ks)))

(defn- diff-sequential [a b]
  (vec (mapv vectorize (diff-associative
                        (if (vector? a) a (vec a))
                        (if (vector? b) b (vec b))
                        (range (max (count a) (count b)))))))

;; Implementation detail. Subject to change.
(defprotocol ^{:added "1.3"} EqualityPartition
  "Implementation detail. Subject to change."
  (^{:added "1.3"} equality-partition [obj] "Implementation detail. Subject to change."))

;; Implementation detail. Subject to change.
(defprotocol ^{:added "1.3"} Diff
  "Implementation detail. Subject to change."
  (^{:added "1.3"} diff-similar [a b] "Implementation detail. Subject to change."))

(defn- array? [x] (.isArray (class x)))

(extend-protocol EqualityPartition
  nil
  (equality-partition [x] :atom)

  java.util.Set
  (equality-partition [x] :set)

  java.util.List
  (equality-partition [x] :sequential)

  java.util.Map
  (equality-partition [x] :map)

  Object
  (equality-partition [x] (if (array? x) :sequential :atom)))

(defn- as-set-value [s] (if (set? s) s (into #{} s)))

(extend-protocol Diff
  java.util.Set
  (diff-similar [a b]
    (let [aval (as-set-value a)
          bval (as-set-value b)]
      [(not-empty (set/difference aval bval))
       (not-empty (set/difference bval aval))
       (not-empty (set/intersection aval bval))]))

  java.util.List
  (diff-similar [a b]
    (diff-sequential a b))

  java.util.Map
  (diff-similar [a b]
    (diff-associative a b (set/union (keys a) (keys b))))

  Object
  (diff-similar [a b]
    ((if (array? a) diff-sequential atom-diff) a b))

  nil
  (diff-similar [a b]
    (atom-diff a b)))

(defn diff
  "Recursively compares a and b, returning a tuple of
  [things-only-in-a things-only-in-b things-in-both].
  Comparison rules:

  * For equal a and b, return [nil nil a].
  * Maps are subdiffed where keys match and values differ.
  * Sets are never subdiffed.
  * All sequential things are treated as associative collections
    by their indexes, with results returned as vectors.
  * Everything else (including strings!) is treated as
    an atom and compared for equality."
  [a b]
  (if (= a b)
    [nil nil a]
    (if (= (equality-partition a) (equality-partition b))
      (diff-similar a b)
      (atom-diff a b))))
