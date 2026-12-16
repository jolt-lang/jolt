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
;; ...and so does one typed through a form around the double, by what the fn or
;; host call it comes from answers, or read inside a set literal.
(defn dret ^double [] 1.0)
(def ^:const kd 1.0)
(defmacro one [] 1.0)
(def c true)
(defn typed-inits []
  [(e (let [d (if c 1.0 2.0)] (/ d 0))) (e (let [d (do (str c) 1.0)] (/ d 0)))
   (e (let [d (let [y 1.0] y)] (/ d 0))) (e (let [d (dret)] (/ d 0)))
   (e (let [d (Double/parseDouble "1.0")] (/ d 0))) (e (let [d (max 1.0 2.0)] (/ d 0)))
   (e (let [a (double-array [1.0]) d (aget a 0)] (/ d 0))) (e (let [d kd] (/ d 0)))
   (e (let [d (one)] (/ d 0))) (e (int (let [d 1e10] d)))])
(defn typed-operands []
  [(e (/ (if c 1.0 2.0) 0)) (e (/ (dret) 0)) (e (/ (Double/parseDouble "1.0") 0))
   (e (/ kd 0)) (e (/ (one) 0)) (e (/ (max 1.0 2.0) 0))])
(defn in-set [] (let [d 1.0] (if c #{(e (/ d 0))} :no)))
(defn boxed [x] (if (double? x) (e (/ x 0)) :no))
(println (typed-inits) (typed-operands) (in-set) (boxed 1.0))
