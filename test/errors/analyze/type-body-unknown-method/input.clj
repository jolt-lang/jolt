(ns input)

(defprotocol Shape
  (area [this])
  (scale [this k]))

(defrecord Square [side]
  Shape
  (area [_] (* side side))
  (scale [_] nil))
