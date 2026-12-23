(ns ec.warn)

(defn caught [] (try (inc "one") (catch Exception _ :caught)))
