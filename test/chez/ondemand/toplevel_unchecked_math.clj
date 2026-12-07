(ns ondemand.toplevel-unchecked-math)

;; Top-level *unchecked-math* forces top-level arithmetic punts to the analyzer.
(set! *unchecked-math* true)

(def a (+ 10 20))
(def b (* 6 7))
(def c (- 100 58))
(def d (inc 41))
(def e (dec 43))
(def f (unchecked-add-int 15 27))
(def g (unchecked-multiply-int 6 7))

(set! *unchecked-math* false)

(println "unchecked-top" a b c d e f g)
