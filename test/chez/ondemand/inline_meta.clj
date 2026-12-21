(ns ondemand.inline-meta)

(defn plain [x] x)
(alter-meta! (var plain) assoc :inline (fn [x] (list `vector :inlined x)))
(defn caller [v] (plain v))

(println "inline" (caller 1) (plain 2))

(definline sq [x] `(* ~x ~x))
(println "definline" (sq 4) (fn? (:inline (meta (var sq)))))

(defn gated [x] x)
(alter-meta! (var gated) assoc :inline (fn [x] (list `vector :gated x)) :inline-arities #{1})
(println "gated"
         (gated :ok)
         (try (gated 1 2) (catch Throwable e (.getSimpleName (class e)))))
