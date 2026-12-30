(ns drtest.main
  (:require drtest.reader))
;; a *data-readers* entry added at runtime, holding the reader FUNCTION rather
;; than a symbol naming it — the shape the JVM's own table uses. The load path
;; used to hand the analyzer (#<procedure> 'form) and die there.
;; set!, not alter-var-root: a load binds the var, as Compiler.load does.
(set! *data-readers*
      (assoc *data-readers*
             'fnr/code  (fn [_] (list '+ 1 2))
             'fnr/value (fn [s] (str s "-value"))
             ;; the reader fn gets the values the reader builds, as on the JVM:
             ;; a BigDecimal, a set and a Date, not jolt's reader forms
             'fnr/classes (fn [xs] (mapv (fn [x] (.getName (class x))) xs))))
(defn -main [& _]
  (println #code [:ignored])
  (println (read-string "#my/rev \"hello\""))
  (println #fnr/code [:ignored])
  (println #fnr/value "shout")
  (println #fnr/classes [1M #{1} #inst "2020"]))
