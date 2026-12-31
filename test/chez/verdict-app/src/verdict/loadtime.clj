;; Build-smoke fixture for the compiler verdict: -main never calls `unreached`, but
;; the load-time value in it runs as the namespace loads, so this eval needs the
;; compiler. `helper` evals in its body, which nothing runs.
(ns verdict.loadtime)

(defn unreached [] (jolt.host/load-time-value (eval (list '+ 40 2))))
(defn helper [form] (eval form))

(defn -main [& _]
  (println "VERDICT-LOADTIME ok"))
