(ns app.main
  ;; Load app.hot before app.core's evaluated namespace metadata is analyzed.
  (:require [app.hot]
            [app.core]))

(defn -main [& _]
  (app.core/run))
