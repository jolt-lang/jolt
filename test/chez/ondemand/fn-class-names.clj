;; A fn names its class as the compiler names it: ns$def for a def's fn,
;; enclosing$name__N for a named or nested fn, ns$evalN$fn__N at top level.
(defn bar [] (fn inner [x] x))
(defn baz [] (fn [x] x))
(def q (fn [y] y))
(println (class (bar)) (class (baz)) (class q) (class bar) (class (fn [] 1)))
(println (pr-str ((fn [] (fn named [] 1)))) (str (bar)))
(println (try ((bar)) (catch Exception ex (ex-message ex))))
(defmacro mm [] nil)
(defn loc [] (let [f (fn [] 1)] f))
(println (class @(var mm)) (class (loc)) (class (let [g (fn [] 1)] g)))
