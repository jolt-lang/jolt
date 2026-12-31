(ns input)

(defrecord Point [x y])

;; The name is the class: (Point. x y) or (->Point x y) makes one.
(defn -main []
  (Point 1 2))
