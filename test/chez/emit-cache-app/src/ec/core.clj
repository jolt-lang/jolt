(ns ec.core
  (:require [ec.hub :as hub]
            [ec.mid :as mid]
            [ec.warn :as warn])
  (:gen-class))

(defn report [n]
  [(mid/use-inline n) (mid/use-ret n) (mid/use-field 1.0) (mid/use-proto n)
   (mid/use-knob n) (mid/use-walk n) (mid/use-core {:k n}) (mid/quoted n)
   (hub/total [1 2 3] n) (mid/use-label (hub/->Sq n)) (mid/use-pair n) (warn/caught)
   (meta (warn/tag [n])) (mid/use-sum n) (mid/use-half n)])

(defn -main [& _] (prn (report 3)))
