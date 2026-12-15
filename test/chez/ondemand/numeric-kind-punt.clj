;; An operand the compiler types by its form picks the JVM's primitive overload;
;; on demand, such a call goes to the compiler so both paths answer alike.
(defmacro e [x] `(try ~x (catch Throwable t# (str "ERR " (ex-message t#)))))
(defn div-lit [] [(e (/ 1.0 0.0)) (e (/ ##Inf 0)) (e (/ (Math/sqrt 4) 0))])
(defn cast-lit [] [(e (byte 127.000001)) (e (short -32768.000001)) (e (int 2.147483647000001E9))])
(defn long-mul [x] (e (* (long x) 3)))
(defn boxed [a b] (e (/ a b)))
(println (div-lit) (cast-lit) (long-mul -4611686018427387904) (boxed 1.0 0.0))
