(ns input)

(deftype Point [x y]
  (norm [_] (+ x y)))
