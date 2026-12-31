(ns input)

(defn sign [n]
  (cond (neg? n) :negative
        (pos? n) :positive
        :zero))
