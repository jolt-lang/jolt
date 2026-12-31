(ns app.by-name)

;; A load-time value that finds hot by a name the build cannot read: what it hands out
;; is called with a long, so no param is typed from the calls the build does see.
(defn hot [x] (* x x))
(defn found [] (jolt.host/load-time-value (resolve (symbol "app.by-name" (str "h" "ot")))))

(defn -main [& _]
  (println (hot 3.0))
  (println ((found) 3)))
