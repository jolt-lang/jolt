(ns typesig.core)

(defrecord Point [^double x ^double y])

(defn hot [x]
  (* x x))

(defn dist2 [p]
  (+ (* (:x p) (:x p)) (* (:y p) (:y p))))

(defn -main [& _]
  (println (hot 2.5))
  (println (+ (hot 3.0) 1.0))
  (println (dist2 (->Point 3.0 4.0))))
