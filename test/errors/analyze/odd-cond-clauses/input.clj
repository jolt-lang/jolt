(ns input)

(defn sign [n]
  (cond (neg? n) :negative
        (zero? n) :zero
        (pos? n)))
