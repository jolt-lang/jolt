(ns input)

(defmacro doubled [body]
  `(fn* [n] (* 2 ~body)))

(def twice
  (doubled 21))
