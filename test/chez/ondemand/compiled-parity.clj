;; What the compiler does with a call, a hint, a literal or a defn's own name
;; holds on demand as well.
(ns ondemand.compiled-parity)
(defmacro e [& x] `(try ~@x (catch Throwable t# (str "ERR " (.getSimpleName (class t#)) " " (ex-message t#)))))

;; a defn's self-call goes through its var
(defn fact [n] (if (< n 2) 1 (* n (fact (dec n)))))
(defn pick ([] (pick 1)) ([x] [:orig x]))
(def calls (atom 0))
(defn fib [n] (swap! calls inc) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(println "self-call" (fact 5) (with-redefs [fact (constantly 10)] (fact 5))
         (let [f fact] (with-redefs [fact (constantly 10)] (f 5)))
         (let [p pick] (with-redefs [pick (fn [x] [:new x])] (p))))
(alter-var-root #'fib memoize)
(println "memoized recursion" (fib 60) @calls)

;; a primitive return hint coerces
(defn ^long trunc [x] x)
(defn ^double widen [x] x)
(defn arglist-ret ^long [x] x)
(println "return hints" (trunc 18446744073709551621N) (trunc 2.7) (widen 5) (arglist-ret 2.7))

;; a rest seq reaches a punted arity unwalked
(defn lazy-rest [& xs] (+ (* (long 2) 3) (first xs)))
(println "infinite rest" (apply lazy-rest 1 (range)))

;; overloads and literals the compiler checks
(println "arities" (e (eval '(fn ([x] 1) ([y] 2)))) (e (eval '(fn ([x y] 1) ([& y] 2))))
         (e (eval '(fn ([& x] 1) ([a & y] 2)))))
(defn one [] 1)
(println "duplicate keys" (e {(one) :a 1 :b}) (e {(one) :a 1 :b 3 4 5 6}) (e #{(one) 1}))
(defn const-vec [] ['a 1 {:k #{:s}}])
(println "one constant" (identical? (const-vec) (const-vec)))
(defn hidden-params {:x 1} [&form &env a] a)
(println "arglists" (:arglists (meta #'hidden-params)))

;; ^:const is its value at the reference
(def ^:const CR 13)
(defn cr [] CR)
(cr)
(alter-var-root #'CR inc)
(println "const" (cr) CR)

;; a static overload or a method of a known receiver takes the resolved call
(println "statics" (e (Float/isInfinite (double (identity 1e39)))) (e (Math/abs (identity \a)))
         (Character/isLetter 97) (e (Math/round (identity 1))))
(defn crc [off] (e (.update (java.util.zip.CRC32.) (byte-array 3) off 1)))
(defn hinted [^java.util.zip.CRC32 c off] (let [k (fn [] (e (.update c (byte-array 3) off 1)))] (k)))
(println "instance" (crc 2147483648) (hinted (java.util.zip.CRC32.) 2147483648)
         (e (throw (ex-info "x" {})) (catch Exception x (e (.addSuppressed x "s")))))
(let [^java.util.function.Predicate p even? ^java.util.function.Predicate q pos?]
  (println "adapted fns" (.test (.negate p) 2) (.test (.and p q) -2)))
(println "array hints" (e ((fn [^ints a] (alength a)) nil)) (e (let [^longs a nil] (aget a 0))))

;; a macro may return a fn
(defn maker [] (fn [x] (+ x 100)))
(defmacro live [] (maker))
(println "live fn" ((live) 5))
