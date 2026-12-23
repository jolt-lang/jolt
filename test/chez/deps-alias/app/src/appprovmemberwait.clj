(ns appprovmemberwait
  "Threads that miss a claimed member together, whose provider then fails to
   load: one gets the install namespace's error, and the ones that waited for
   the load are told it failed.")

(defn -main [& _]
  (let [tz (java.util.TimeZone/getTimeZone "UTC")
        go (promise)
        calls (doall (repeatedly 6 #(future @go
                                            (try (.getPmFailName tz) "no error"
                                                 (catch Exception e (ex-message e))))))]
    (deliver go true)
    (println (count (filter #(re-find #"No matching" @%) calls)) "ordinary misses")
    (shutdown-agents)))
