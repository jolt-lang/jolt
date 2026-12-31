;; A delay that failed throws the same exception on every deref, and the report
;; names the call in its body that threw.
(defn parse-port [s]
  (inc (throw (ex-info "not a port" {:port s}))))

(defn read-config [s]
  {:port (parse-port s)})

(def config (delay (read-config "x")))

(try @config (catch Exception _ nil))

(println (:port @config))
