;; Uses one.lib's macros from a namespace with a Rec, an Ifc and a Typ of its own.
(ns app.user
  (:require [one.lib :as one] [two.my-lib]))

(defrecord Rec [mine])
(definterface Ifc (other [x]))
(defprotocol Q (q [x]))
(extend-protocol Q Object (q [_] :obj))
(one/extend-rec Q q)
(one/defsub Sub)

(defn run []
  (println "macro new" (one/make 1) (one/make-new 1) (one/create {:a 1}))
  (println "macro class" (one/classes) (one/rec? (one/rec)) (one/rec? (Rec. 1)) (one/ifc? (one/rec))
           (one/ifc? (reify Ifc (other [_ x] x))) (let [r (one/rec)] (one/hinted r)))
  (println "macro extend" (q (one/rec)) (q (Rec. 1)))
  (println "macro reify" (.im (one/reifying) 1) (instance? one.lib.Ifc (one/reifying)) (instance? Ifc (one/reifying)))
  (println "macro type" (.im (->Sub 1) 2) (instance? one.lib.Ifc (->Sub 1)) (.getName Sub))
  (println "eval" (one/eval-here '[(Rec. 1 2) (instance? Rec (Rec. 1 2)) (.getName Rec)])
           (binding [*ns* (the-ns 'two.my-lib)] (eval '(Rec. 7 8 9)))))
