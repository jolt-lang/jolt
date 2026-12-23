(ns ec.macros
  (:require [ec.help :as help]))

(defmacro step [x] (help/step-form x))

;; the two quoted forms are one object, so one constant
(defmacro twice "Both results of FORM, and FORM twice." [form]
  (let [a (apply list form) b a]
    `[~form ~form '~a '~b]))
