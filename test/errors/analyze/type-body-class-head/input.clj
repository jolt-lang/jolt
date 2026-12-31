(ns input)

(deftype Name [s]
  String
  (toString [_] s))
