;; Defs the program replaces through a var it has as a value: the call that gives it another
;; fn does not name it.
(ns app.by-value)

(def log (atom []))
(defmacro defn-large [nm params & body]
  `(defn ~nm ~params ~@(repeat 12 `(swap! log conj ~(first params))) (reset! log []) ~@body))

(defn-large a-double [n] (* 1.5 (double n)))
(defn-large a-string [n] (str "ab" n))
(defn-large sum [n] (+ 1.0 (* 2.0 (a-double n))))
(defn-large text [n] (let [s (a-string n)] [(string? s) (count s)]))
(defn-large contents [f] (let [s (slurp f)] [(string? s) (nil? s)]))
(def halved-var (def halved (fn [n] (reset! log [n]) (reset! log []) (* 0.5 (double n)))))
(defn-large halves [n] (+ 1.0 (* 2.0 (halved n))))

(defmacro row [label form]
  `(println ~label (try (pr-str ~form) (catch Throwable e# (.getSimpleName (class e#))))))
(defn rows []
  (row "sum" (sum 1)) (row "text" (text 1)) (row "contents" (contents "deps.edn")) (row "halves" (halves 1)))

(defn -main [& _]
  (rows)
  (doseq [v [#'a-double #'a-string halved-var (resolve 'clojure.core/slurp)]]
    (alter-var-root v (constantly (constantly {:a 1}))))
  (rows))
