(ns appprovmember
  "Calls members a dependency claims on the runtime's java.util.TimeZone, with
   nothing requiring the dependency.")

(defn- attempt [f] (try (f) (catch Exception e (ex-message e))))

(defn -main [& _]
  (let [tz (java.util.TimeZone/getTimeZone "UTC")]
    (println (attempt #(.getProvmemberName tz)))
    (println (attempt #(.getProvmemberName ^java.util.TimeZone tz "!")))
    (println (attempt #(identity java.util.TimeZone/PROVMEMBER)))
    (println (attempt #(.getNeverName tz)))
    (println (attempt #(.getNeverName tz)))))
