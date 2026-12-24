(ns ec.hub)

(defprotocol Shape (area [s]) (label [s]))

(defrecord Sq [side] Shape (area [_] (* side side)) (label [_] :sq))
(defrecord Pt [^double x ^double y])

;; small enough to splice into its callers
(defn bump [n] (+ n 11))
(defn bump2 [n] (bump (bump n)))

;; these call themselves, so they are never spliced: a caller sees their linkage,
;; arity and return type only
(defn walk [n] (if (pos? n) (conj (walk (dec n)) n) []))
(defn scale [n] (if (> n 100) (scale (- n 1)) (* 2.0 (double n))))
(defn pair [a b] (if (pos? a) (pair (dec a) b) [a b]))

(defn knob [n] (+ n 1))

(defn total [xs k]
  (loop [xs (seq xs) acc 0]
    (if xs (recur (next xs) (+ acc (* k (first xs)))) acc)))

;; what callers in other namespaces pass decides how these read a record's
;; fields and multiply
(defn field-sum [p n] (if (pos? n) (field-sum p (dec n)) (+ (:x p) (:y p))))
(defn half [x n] (if (pos? n) (half x (dec n)) (* x 0.5)))
