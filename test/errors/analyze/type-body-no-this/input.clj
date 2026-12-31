(ns input)

(defprotocol Shape
  (area [this]))

(def unit
  (reify Shape
    (area [] 1)))
