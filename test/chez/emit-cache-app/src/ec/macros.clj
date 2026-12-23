(ns ec.macros
  (:require [ec.help :as help]))

(defmacro step [x] (help/step-form x))

(defmacro twice "Both results of FORM." [form]
  `[~form ~form '~form])
