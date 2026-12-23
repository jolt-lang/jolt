(ns ec.help)

;; run while ec.macros' step expands
(defn step-form [x] (list 'clojure.core/+ x 7))
