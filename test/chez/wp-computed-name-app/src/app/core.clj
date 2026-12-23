(ns app.core)

;; hot's only plain call passes a double. Every other call reaches it with a
;; long, through a name the build cannot read (jolt#2365).
(defn hot [x] (* x x))
(defn nm [] (str "h" "ot"))

(defn -main [& _]
  (println (hot 3.0))
  (println ((resolve (symbol "app.core" (nm))) 3))
  (println ((ns-resolve 'app.core (symbol (nm))) 3))
  (println ((get (ns-publics 'app.core) (symbol (nm))) 3))
  (println (eval (list (symbol "app.core" (nm)) 3)))
  (println (load-string (str "(app.core/" (nm) " 3)")))
  (println (clojure.lang.Compiler/eval (list (symbol "app.core" (nm)) 3)))
  (println ((clojure.lang.Var/find (symbol "app.core" (nm))) 3)))
