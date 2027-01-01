(ns input)

(defn words [s]
  (re-seq #"(\w+" s))
