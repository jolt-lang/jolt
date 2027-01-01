(ns app.core)

;; hot is only ever reached with a flonum from -main. dead is pruned by
;; --tree-shake; if it still feeds whole-program inference, the long it passes
;; widens hot's param x to any number and stops the body unboxing to fl*.
(defn hot [x]
  (* x x))

(defn dead []
  (hot 3))

(defn -main [& _]
  (println (hot 3.0)))
