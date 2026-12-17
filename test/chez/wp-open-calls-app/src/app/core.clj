(ns app.core)

;; hot's only plain calls pass a double. The others reach it with a long.
(defn ^:redef hot [x] (* x x))
(defn rd [x] (list 'app.core/hot (inc x)))
(defn tagged [] #my/hot 3)

;; r returns a double until it is redefined.
(defn ^:redef r [x] (* x 1.5))
(defn use-r [] (+ (r 1.0) (r 1.0)))

(defn -main [& _]
  (println (hot 3.0))
  (println (#'hot 3))
  (println (mapv #'hot [1 2]))
  (println (tagged))
  (println (use-r))
  (println (with-redefs [r (fn [_] 3)] (use-r))))
