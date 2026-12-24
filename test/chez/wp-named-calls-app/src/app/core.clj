(ns app.core
  (:require [app.lib :as lib :refer [referred renamed] :rename {renamed local}]))

;; Every plain call passes a double. Each fn but cool is also called with a long
;; through a literal name, which the build reads, so only those stay untyped
;; (jolt#2365).
(defn cool [x] (* x x))
(defn found [x] (* x x))
(defn deep [x] (* x x))
(defn go [] ((resolve 'app.core/deep) 3))

(defn -main [& _]
  (println (cool 3.0) (found 3.0) (deep 3.0)
           (lib/aliased 3.0) (referred 3.0) (local 3.0))
  (println ((ns-resolve 'app.core 'lib/aliased) 3)
           ((ns-resolve 'app.core 'referred) 3)
           ((ns-resolve 'app.core 'local) 3)
           ((clojure.lang.Var/find 'app.core/found) 3)
           ((.findInternedVar (the-ns 'app.core) 'found) 3)
           ((resolve 'app.core/go))))
