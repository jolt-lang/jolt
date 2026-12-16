(ns app.hot)

(defn ^:redef hot [x]
  (if (number? x) (* x x) x))
