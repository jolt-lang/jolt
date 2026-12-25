;; A fn names its class as the compiler names it: ns$def for a def's fn,
;; enclosing$name__N for a named or nested fn, ns$evalN$fn__N at top level.
(defn bar [] (fn inner [x] x))
(defn baz [] (fn [x] x))
(def q (fn [y] y))
(println (class (bar)) (class (baz)) (class q) (class bar) (class (fn [] 1)))
;; Object identity hashes differ across launches. Compare the class names
;; and the printed representation around each hash.
(defn stable [s] (clojure.string/replace s #"(0x|@)[0-9a-f]+" "$1HASH"))
(println (stable (pr-str ((fn [] (fn named [] 1))))) (stable (str (bar))))
(println (try ((bar)) (catch Exception ex (ex-message ex))))
(defmacro mm [] nil)
(defn loc [] (let [f (fn [] 1)] f))
(println (class @(var mm)) (class (loc)) (class (let [g (fn [] 1)] g)))
;; Two forms with a literal at the same place in each have a class each, though
;; lines are counted from the form's first.
(def in-a {:f (fn [x] 1) :r (reify Runnable (run [_] 1))})
(def in-b {:f (fn [x] 2) :r (reify Comparable (compareTo [_ o] 0))})
(defonce in-c {:f (fn nm [x] 3)})
(println (= (class (:f in-a)) (class (:f in-b))) (= (class (:r in-a)) (class (:r in-b)))
         (instance? Runnable (:r in-b)))
(println (class (:f in-a)) (class (:f in-b)) (class (:f in-c)))
