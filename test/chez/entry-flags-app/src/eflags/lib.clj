(ns eflags.lib)

;; The vars clojure.main binds can be set! at a file's top level, and hold for the rest
;; of the program. A root changed there shows in -main in a binary, whose namespaces run
;; at its start as a jar's do; clojure.main's binding hides it.
(set! *print-length* 3)
(alter-var-root #'*print-level* (constantly 2))
(def seen [*print-length* (str *ns*)])
