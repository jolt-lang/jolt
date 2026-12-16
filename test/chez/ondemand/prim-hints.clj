;; Primitive hints coerce: on a param, on the arglist (the return), on a let
;; binding. The on-demand evaluator punts whatever carries one.
(defn a ^long [a b] (+ a b))
(defn b [^long a b] (+ a b))
(defn c [^double a b] (+ a b))
(defn d ^double [a b] (+ a b))
(defn e [^String a b] (+ a b))
(def f (fn ^long [^long a] a))
(defn g ([^long x] (g x 1)) ([x y] (+ x y)))
(println (a 1.5 2) (b 1.5 2) (c 1 2) (d 1 2) (e 1.5 2) (f 2.7) (g 1.5))
(println (let [^double x 2.5] x) ((fn [y] (let [^double z y] z)) 3))
