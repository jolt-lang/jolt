(ns app.core)

;; The command line calls -main as well as the program does, with strings: a -main
;; the program only calls with numbers is not typed by that call. Run with 9, prints
;; what Clojure on the JVM does.

(defn -main [port]
  (if (number? port)
    (println "number" (inc port))
    (do (println "string" (inc (parse-long port)))
        (-main 8080))))
