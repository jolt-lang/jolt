(ns irrec)
(def answers (atom {}))
(def conflicts (atom 0))
(defn- rec! [k r] (swap! answers (fn [m] (when (and (contains? m k) (not= (get m k) r)) (swap! conflicts inc)) (assoc m k r))) r)
(let [v #'jolt.host/protocol-call-key f @v]
  (alter-var-root v (constantly (fn [ctx ns nm nargs] (rec! [:pck ns nm nargs] (f ctx ns nm nargs))))))
(let [v #'jolt.host/record-field-kw? f @v]
  (alter-var-root v (constantly (fn [kw] (rec! [:rfk kw] (f kw))))))
(defn save [path] (spit path (pr-str @answers)) (println "IRREC answers" (count @answers) "conflicts" @conflicts))
