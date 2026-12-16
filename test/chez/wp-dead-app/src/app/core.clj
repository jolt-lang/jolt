(ns app.core)

;; hot is only ever reached with a flonum from -main. dead is pruned by
;; --tree-shake; if it still feeds whole-program inference, its string call
;; widens hot's param x to :any and stops the body unboxing to fl*.
(defn hot [x]
  (* x x))

(defn dead []
  (hot "not-a-number"))

(defn -main [& _]
  (println (hot 3.0)))
