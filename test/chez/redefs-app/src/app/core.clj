;; Defs the program replaces while it runs. A build knows what each of these fns
;; answers, but not once with-redefs or alter-var-root holds its var: a call has to
;; answer what the new fn does. Each fn is too large to splice into its callers, whose
;; copy would keep the first definition.
(ns app.core)

(defrecord P [^double x ^double y])
(defrecord Q [s])
(defrecord Wide [a b c d e f g h])
(defprotocol Shape (area [s]))
(extend-type P Shape (area [p] (* (:x p) (:y p))))
(extend-type Q Shape (area [q] (:s q)))

(def log (atom []))
(defmacro defn-large [nm params & body]
  `(defn ~nm ~params ~@(repeat 12 `(swap! log conj ~(first params))) (reset! log []) ~@body))

(defn-large a-record [n] (->P 1.5 n))
(defn-large a-string [n] (str "ab" n))
(defn-large a-vector [n] [n 2 3])
(defn-large a-double [n] (* 1.5 (double n)))
(defn-large halves [n] (if (< n 1.0) [1.5] (conj (halves (/ n 2.0)) n)))
(defn-large by-name [n] (* 2.5 (double n)))
(defn-large hinted ^double [n] (* 1.5 (double n)))

(defn-large field [n] (:y (a-record n)))
(defn-large kinds [n] (let [p (a-record n)] [(record? p) (nil? p) (instance? P p) (if p 1 2)]))
(defn-large area-of [n] (area (a-record n)))
(defn-large text [n] (let [s (a-string n)] [(string? s) (nil? s) (count s)]))
(defn-large items [n] (let [v (a-vector n)] [(vector? v) (count v)]))
(defn-large sum [n] (+ 1.0 (* 2.0 (a-double n))))
(defn-large named [n] (+ 1.0 (* 2.0 (by-name n))))
(defn-large of-hinted [n] (+ 1.0 (* 2.0 (hinted n))))
(defn-large made [n] (let [p (->P 1.0 n)] [(record? p) (:x p)]))
(defn-large made-wide [n] (let [w (->Wide n 2 3 4 5 6 7 8)] [(record? w) (:h w)]))
(defn-large contents [f] (let [s (slurp f)] [(string? s) (nil? s)]))

(defmacro row [label form]
  `(println ~label (try (pr-str ~form) (catch Throwable e# (.getSimpleName (class e#))))))

(defn replaced [label v]
  (println (str "-- " label))
  (with-redefs [a-record (constantly v)]
    (row "field" (field 2.5)) (row "kinds" (kinds 2.5)) (row "area" (area-of 2.5)))
  (with-redefs [a-string (constantly v)] (row "text" (text 1)))
  (with-redefs [a-vector (constantly v)] (row "items" (items 1)))
  (with-redefs [a-double (constantly v)] (row "sum" (sum 1)))
  (with-redefs [->P (fn [_ _] v)] (row "made" (made 1.0)))
  (with-redefs [->Wide (fn [& _] v)] (row "made-wide" (made-wide 1)))
  (with-redefs [slurp (constantly v)] (row "contents" (contents "deps.edn"))))

(defn -main [& _]
  (row "field" (field 2.5)) (row "kinds" (kinds 2.5)) (row "area" (area-of 2.5))
  (row "text" (text 1)) (row "items" (items 1)) (row "sum" (sum 1))
  (row "made" (made 1.0)) (row "made-wide" (made-wide 1))
  (replaced "nil" nil)
  (replaced "a map" {:x 1 :y "z"})
  (replaced "another record" (->Q "abcdefgh"))
  (println "-- by other means")
  (with-redefs [area (constantly :flat)] (row "area" (area-of 2.5)))
  (with-redefs [hinted (constantly "x")] (row "of-hinted" (of-hinted 1)))
  (alter-var-root #'halves (fn [f] (fn [n] (if (< n 2.0) nil (f n)))))
  (row "halves" (halves 8.0))
  (alter-var-root (resolve 'app.core/by-name) (constantly (constantly "x")))
  (row "named" (named 1)))
