(ns ec.warn)

(defn caught [] (try (inc "one") (catch Exception _ :caught)))

;; a core fn the call links to, while core's var allows it
(defn tag [m] (vary-meta m assoc :tag 1))
