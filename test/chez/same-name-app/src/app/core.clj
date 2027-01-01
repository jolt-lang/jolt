;; A class name means what its namespace maps it to, whichever namespace of the
;; program has defined a type of that simple name last. Reference Clojure prints
;; the same lines.
(ns app.core
  (:require [one.lib :as one] [two.my-lib :as two] [app.user :as user])
  (:import (one.lib Rec Ifc) (two.my_lib Typ) (java.sql Date)))

(defprotocol Q (q [x]) (fields [x]))
(extend-type Rec Q (q [_] :rec) (fields [x] [(:b x) (.-b x)]))
(extend-type two.my_lib.Rec Q (q [_] :two-rec) (fields [x] [(:b x) (.-b x)]))
(extend-protocol Q
  Typ (q [_] :two-typ)
  Ifc (q [_] :ifc)
  Object (q [_] :obj)
  Date (q [_] :sql-date)
  java.util.Date (q [_] :util-date))

(defrecord Holder [^Rec r])
(defn hinted [^Rec x] [(:b x) (.-b x)])
(defn hinted-two [^two.my_lib.Rec x] [(:b x) (.-b x)])
(defn held [^Holder h] (:b (:r h)))

(defn -main [& _]
  (println "new" (Rec. 1 2) (new Rec 1 2) (Rec/create {:a 1}) (one.lib.Rec. 1 2) (two.my_lib.Rec. 1 2 3) (Rec/getBasis))
  (println "names" (.getName Rec) (.getName Ifc) (.getName Typ) (.getName one.lib.P) (.getSimpleName Rec) (.getName Date))
  (println "instance?" (instance? Rec (one/rec)) (instance? Rec (two/rec))
           (instance? Ifc (one/rec)) (instance? Ifc (two/rec)) (instance? Ifc (one/reified)) (instance? Ifc (two/reified))
           (instance? one.lib.P (one/rec)) (instance? one.lib.P (two/rec)))
  (println "q" (map q [(one/rec) (two/rec) (one/->Typ 1) (two/->Typ 1) (one/reified) (two/reified)
                       (Date. 0) (java.util.Date. 0) 1]))
  (println "own" (one/pm (one/rec)) (two/pm (two/rec)) (one/pm (one/->Typ 1)) (two/pm (Typ. 2)))
  (println "reify" (.im (reify Ifc (im [_ x] x)) 5) (instance? two.my_lib.Ifc (reify Ifc (im [_ x] x))))
  (println "extends?" (extends? Q Rec) (extends? Q one.lib.Typ) (extends? Q Ifc) (extends? Q two.my_lib.Ifc))
  (println "class" (Class/forName "one.lib.Rec") (Class/forName "two.my_lib.Ifc") (class (Date. 0)))
  (println "read" (= (one/rec) (read-string "#one.lib.Rec{:a 1 :b 2}")) (read-string "#two.my_lib.Rec[1 2 3]"))
  (println "hint" (hinted (one/rec)) (hinted-two (two/rec)) (fields (one/rec)) (fields (two/rec))
           (held (->Holder (one/rec))) (one/held (one/->Holder (one/rec))) (two/held (two/->Holder (two/rec))))
  (user/run))
