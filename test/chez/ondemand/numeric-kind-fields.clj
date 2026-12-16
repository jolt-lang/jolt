;; A read of a deftype's primitive field is that primitive to the compiler, so
;; division by zero through one answers as it does there: (.x r), (.-x r),
;; (. r x), a local bound to one, and a method's own mutable field.
(defmacro e [x] `(try ~x (catch Throwable t# (.getMessage t#))))
(defprotocol P (go [_]) (go-long [_]))
(defrecord R [^double x ^long n y])
(deftype M [^:unsynchronized-mutable ^double x ^:unsynchronized-mutable ^long n]
  P (go [_] (/ x 0)) (go-long [_] (quot n 0)))
(defn reads [^R r]
  [(e (/ (.x r) 0)) (e (/ (.-x r) 0)) (e (/ (. r x) 0)) (e (/ (. r -x) 0))
   (e (let [d (.x r)] (/ d 0))) (e (/ (.y r) 0)) (e (/ (:x r) 0))])
(defn long-reads [^R r]
  [(e (quot (.n r) 0)) (e (rem (.-n r) 0)) (e (let [n (.n r)] (quot n 0))) (e (quot (.y r) 0))])
(defn untyped [r] [(e (/ (.x r) 0)) (e (quot (.n r) 0))])
(println (reads (R. 1 2 3.0)) (long-reads (R. 1 2 3)) (untyped (R. 1 2 3))
         (e (go (M. 1 2))) (e (go-long (M. 1 2))))
