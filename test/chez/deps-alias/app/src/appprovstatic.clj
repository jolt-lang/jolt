(ns appprovstatic
  "A claimed static is the first member referenced.")

(defn -main [& _]
  (println java.util.TimeZone/PROVMEMBER (.getProvmemberName (java.util.TimeZone/getTimeZone "UTC"))))
