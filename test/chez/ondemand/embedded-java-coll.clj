;; A java.util collection embedded in code is a copy of it, quoted or not: the
;; constant does not follow later changes to the object it was made from (#2240).
(def a (java.util.ArrayList. [1 2]))
(def quoted (eval (list 'fn [] (list 'quote a))))
(def nested (eval (list 'fn [] (list 'quote [a]))))
(def bare (eval (list 'fn [] a)))
;; called once first: on-demand compiles a fn's body, and so makes its constants,
;; at the first call
(quoted) (nested) (bare)
(.add a 3)
(println (vec (quoted)) (vec (first (nested))) (vec (bare)) (vec a))
(println (identical? (quoted) (quoted)) (identical? a (quoted)) (class (quoted)))
(defmacro hm [] (java.util.LinkedHashMap. {:k 1}))
(println (get (hm) :k) (class (hm)))
;; what the compiler refuses to embed is refused here too
(println (mapv (fn [x] (try (eval (list 'quote x)) :embedded (catch Throwable _ :refused)))
               [(java.util.concurrent.PriorityBlockingQueue. [2 1]) (java.util.Stack.) (StringBuilder. "x")]))
