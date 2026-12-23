(ns appprovmemberfail
  "Calls members claimed by a dependency that fails to load, twice each. The
   first call sees the install namespace's own error.")

(defn- attempt [f]
  (try (f) "no error"
       (catch Exception e
         (let [m (ex-message e)]
           (cond (clojure.string/includes? m "failed to load") "failed-to-load"
                 (clojure.string/includes? m "provmemberfail/install") "install-error"
                 :else m)))))

(defn -main [& _]
  (let [tz (java.util.TimeZone/getTimeZone "UTC")]
    (println (attempt #(.getPmFailName tz)))
    (println (attempt #(.getPmFailName tz)))
    (println (attempt #(identity java.util.TimeZone/PMFAIL)))
    (println (attempt #(identity java.util.TimeZone/PMFAIL)))))
