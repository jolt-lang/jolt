(ns app.core)

;; What a load-time value's expression calls, builds and returns. It runs as the
;; namespace loads, whether or not anything calls the fn it is in, and reaches the
;; same fns, record fields and protocol methods as the code around it, all of which
;; the rest of the program gives a double. Typed without it, a built binary answers
;; something else, throws or crashes; shaken without it, it lacks what the expression
;; calls. Prints ok, or a line per wrong answer.

(def failures (atom 0))
(defmacro check [label want e]
  `(let [got# (try ~e (catch Throwable ex# (symbol (.getSimpleName (class ex#)))))]
     (when-not (= ~want got#)
       (swap! failures inc)
       (println ~label "want" (pr-str ~want) "got" (pr-str got#)))))

;; --- a fn's param, and the fields read through it -------------------------------
(defrecord D [x y])
(defn area [d]
  (loop [i 0 acc 0.0]
    (if (< i 3) (recur (inc i) (+ acc (* (:x d) (:y d)))) acc)))
(defn string-area []
  (jolt.host/load-time-value
    (try (area (->D "abcdefgh" 1.0)) (catch Throwable e (symbol (.getSimpleName (class e)))))))
(defn long-area [] (jolt.host/load-time-value (area (->D 7 3))))
(defn ratio-area [] (jolt.host/load-time-value (area (->D 1/2 3))))

(defn show [x] (loop [i 0 acc ""] (if (< i 2) (recur (inc i) (str acc x ";")) acc)))
(defn show-long [] (jolt.host/load-time-value (show 4)))

(defrecord P [a b])
(defrecord Q [z a b])
(defn geta [p] (loop [i 0 acc nil] (if (< i 2) (recur (inc i) (:a p)) acc)))
(defn geta-other [] (jolt.host/load-time-value (geta (->Q 10 20 30))))
(defn geta-map [] (jolt.host/load-time-value (geta {:a 7})))

(defn params []
  (check :double 18.0 (area (->D 3.0 2.0)))
  (check :string 'ClassCastException (string-area))
  (check :long 63.0 (long-area))
  (check :ratio 4.5 (ratio-area))
  (check :show ["1.5;1.5;" "4;4;"] [(show 1.5) (show-long)])
  (check :field [1 20 7] [(geta (->P 1 2)) (geta-other) (geta-map)]))

;; --- a record only a load-time value builds -------------------------------------
(defrecord W [w])
(defn twice [^W x] (* (:w x) 2))
(defn long-w [] (jolt.host/load-time-value (->W 3)))
(defn fields []
  (check :built [3.0 6] [(twice (->W 1.5)) (twice (long-w))]))

;; --- an impl of a protocol method -----------------------------------------------
(defprotocol Shape (extent [s]))
(defrecord Sq [a] Shape (extent [_] (* (double a) (double a))))
(defrecord Ci [r] Shape (extent [_] (* 3.0 (double r))))
(defn wide [] (jolt.host/load-time-value (reify Shape (extent [_] "wide"))))
(defn total [shapes]
  (loop [i 0 acc 0.0]
    (if (< i (count shapes)) (recur (inc i) (+ acc (extent (nth shapes i)))) acc)))
(defn impls []
  (check :impl 7.0 (total [(->Sq 2) (->Ci 1)]))
  (check :reified 'ClassCastException (total [(->Sq 2) (wide)])))

;; --- what only the expression calls ---------------------------------------------
(defn table [n] (vec (range n)))
(defn look [i] (nth (jolt.host/load-time-value (table 10)) i))

;; --- one value, however many copies of the code around it -----------------------
(def made (atom 0))
(defn counted [^P p]
  (let [c (jolt.host/load-time-value (do (swap! made inc) (atom 0)))]
    [(:a p) (swap! c inc)]))
(defn values-made []
  (check :table 3 (look 3))
  (check :once [[1 1] [5 2] 1] [(counted (->P 1 2)) (counted {:a 5}) @made]))

(defn -main [& _]
  (params)
  (fields)
  (impls)
  (values-made)
  (println (if (zero? @failures) "ok" (str @failures " wrong"))))
