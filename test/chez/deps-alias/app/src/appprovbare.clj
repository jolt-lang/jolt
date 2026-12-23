(ns appprovbare
  "A claimed static on a runtime class that has no statics of its own.")

(defn -main [& _]
  (println java.lang.StringBuilder/PMSB))
