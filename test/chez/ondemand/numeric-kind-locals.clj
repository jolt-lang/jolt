;; A local the compiler types from its init (a float, a cast, arithmetic over
;; one, a literal-init loop counter) keeps its primitive semantics on demand,
;; wherever it is used: in a lazy branch, in a catch, or in a closure.
(defmacro e [x] `(try ~x (catch Throwable t# (str "ERR " (ex-message t#)))))
(defn let-double [] [(e (let [d 1.0] (/ d 0))) (e (let [d (Math/sqrt 4)] (/ d 0)))
                     (e (let [d 1.0 f d] (/ f 0))) (e (let [d (* 1.0 2)] (/ d 0)))])
(defn cast-of-local [] (e (let [d 2.5] (int (* d 1e10)))))
(defn loop-counter [] (e (loop [i 1 n 0] (if (< n 70) (recur (* i 2) (inc n)) i))))
(defn in-branch [x] (let [d 1.0] (if x (e (/ d 0)) :no)))
(defn in-catch [] (let [d 1.0] (try (throw (ex-info "x" {})) (catch Exception _ (e (/ d 0))))))
(defn in-closure [] (let [d 1.0] ((fn [] (e (/ d 0))))))
(defn demoted [] (loop [i 0 n 0] (if (< n 3) (recur (+ i 0.5) (inc n)) i)))
(defn plain-max [] (let [d (max 1.0 5)] (e (/ d 0))))
(println (let-double) (cast-of-local) (loop-counter) (in-branch true) (in-catch)
         (in-closure) (demoted) (plain-max))
