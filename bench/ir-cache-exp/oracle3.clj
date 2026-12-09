(def answers (read-string (slurp (System/getenv "ANS"))))
(def misses (atom 0))
(defn- ans [k f] (if (contains? answers k) (get answers k) (do (swap! misses inc) (f))))
(let [v #'jolt.host/protocol-call-key f @v]
  (alter-var-root v (constantly (fn [ctx ns nm nargs] (ans [:pck ns nm nargs] #(f ctx ns nm nargs))))))
(let [v #'jolt.host/record-field-kw? f @v]
  (alter-var-root v (constantly (fn [kw] (ans [:rfk kw] #(f kw))))))
(jolt.host/scheme-eval-string (str "(ce-irx-replay-stream! \"" (System/getenv "IMG") "\" \"" (System/getenv "MM") "\")"))
(println "oracle misses" @misses)
