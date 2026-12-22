(ns app.core)

;; A computed key stored onto a value the inference can't tell is a record: no field
;; type holds once the program has such a write. The method reads :x typed from the
;; constructor calls, all of them flonums, and ran an fl op over the string. Prints
;; what Clojure on the JVM does.

(defprotocol P (go [this]))
(defrecord R [x] P (go [this] (* x 2.0)))

(defn put [m k v] (assoc m k v))
(defn strs [r] (reduce-kv (fn [m k v] (assoc m k (str v))) r r))
(defn answer [r] (try (go r) (catch Throwable e (symbol (.getSimpleName (class e))))))

(def a (atom (->R 1.5)))

(defn -main [& _]
  (println (answer @a))
  (println (answer (put @a (keyword "x") 3)))
  (println (answer (put @a (keyword "x") "s")))
  (println (answer (put @a (keyword "x") nil)))
  (println (answer (strs @a))))
