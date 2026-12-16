;; A recur a macro from outside clojure.core hides still recurs onto its loop or
;; arity: the branch holding it compiles with its `if`, so a punt in it (here
;; the ^long local) takes the whole arity to the compiler rather than wrapping
;; the branch in a fn the recur would target instead.
(defmacro again [& xs] `(recur ~@xs))
(defn sum-down [n acc] (if (pos? n) (let [^long k n] (again (dec k) (+ acc k))) acc))
(defn squares [n]
  (loop [i 0 acc []]
    (if (< i n) (let [^long x (* i i)] (again (inc i) (conj acc x))) acc)))
(println (sum-down 10 0) (squares 5))

;; A recur in a catch has no target. It is the compiler's tail-position error,
;; never a recur onto the fn the punted catch body is compiled in (which looped
;; forever) nor a complaint about that fn's argument count.
(println
  (try (eval '(do (defn retry [i]
                    (try (if (< i 3) (throw (Exception. "x")) i)
                         (catch Exception e (recur (inc i)))))
                  (retry 0)))
       :no-error
       (catch Throwable t (or (ex-message (or (ex-cause t) t)) :error))))
