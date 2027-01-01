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
;; A reify names its class after the code it sits in, and so does a fn in a type's
;; method, whose class is the type's.
(defprotocol Named (nm [_]))
(defn in-fn [] (reify Named (nm [_] 1)))
(defn in-fn-fn [] (fn [] (reify Named (nm [_] 1))))
(deftype OfType [a] Named (nm [_] [(fn [] 1) (reify Named (nm [_] 2)) (fn [] (reify Named (nm [_] 3)))]))
(defrecord OfRecord [a] Named (nm [_] [(fn [] 1) (reify Named (nm [_] 2))]))
(defn in-reify [] (reify Named (nm [_] (reify Named (nm [_] (fn [] 1))))))
(println (class (in-fn)) (class ((in-fn-fn))) (class (reify Named (nm [_] 1))))
(println (mapv class (nm (->OfType 1))) (class ((nth (nm (->OfType 1)) 2))) (mapv class (nm (->OfRecord 1))))
(println (class (nm (in-reify))) (class (nm (nm (in-reify)))) (= (class (in-fn)) (class (in-fn))))
