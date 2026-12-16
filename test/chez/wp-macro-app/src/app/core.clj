(ns app.core
  {:custom (app.hot/hot "metadata")}
  (:require [app.hot :refer [hot]]))

;; The expander vars are retained through #' and invoked with &form/&env. Their
;; alien string calls, and the ns reset-meta call above, must constrain hot even
;; though expanders and namespace metadata use distinct final-emission paths.

(defmacro retained-macro []
  (hot "macro")
  nil)

(definline retained-inline []
  (hot "inline")
  nil)

(defn run []
  (println (hot 3.0))
  ((deref #'retained-macro) nil nil)
  ((deref #'retained-inline) nil nil)
  (println :done))
