(ns app.readers)
(defn reverse-str [s] (apply str (reverse s)))
;; PROGRAMMATIC registration: NOT in any data_readers file. The reader reaches the
;; *data-readers* map the build bakes only through this alter-var-root at load time.
(alter-var-root (var clojure.core/*data-readers*) assoc 'prog/rev (var reverse-str))
