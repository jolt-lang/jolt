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

;; an argument's type picks the overload
(defn shown [x] (let [s (str x)] (if (re-find #"^\[C@" s) :object s)))
(defn append-any [x] (shown (.append (StringBuilder.) x)))
(defn append-chars [^chars x] (shown (.append (StringBuffer.) x)))
(defn remove-any [^java.util.List l x] [(.remove l x) (vec l)])
(println "overloads" (append-any (char-array "ok")) (append-chars (char-array "ok")) (append-any nil) (e (append-chars nil))
         (shown (.append (StringBuilder.) ^Object (identity (char-array "ok"))))
         (shown (String/valueOf (identity (char-array "ok")))) (shown (String/valueOf (char-array "ok")))
         (e (String/valueOf ^chars (identity nil))) (e (String/valueOf nil))
         (e (.write (java.io.StringWriter.) ^chars (identity nil)))
         (remove-any (java.util.ArrayList. [1 8]) 1) (let [l (java.util.ArrayList. [1 8])] (.remove l 1) (vec l)))
(defn value-of-any [x] (String/valueOf x))
(defn printed [x] (let [b (java.io.ByteArrayOutputStream.)] (.print (java.io.PrintStream. b) x) (shown b)))
(println "chars of unknown type" (shown (value-of-any (char-array "ok"))) (printed (char-array "ok")) (printed nil)
         (let [f #(.append ^StringBuilder % %2)] (shown (f (StringBuilder.) (char-array "ok")))))

;; ...and so does what a local's init is: the class or the array that a let, a doto, an
;; if, a tagged call, another local or a host method answers
(defn same [x] x)
(defn ^java.util.List tagged-list [] (java.util.ArrayList. [5 1 0]))
(defn tagged-chars ^chars [& _] (char-array "ok"))
(def ^java.util.List var-list (java.util.ArrayList. [5 1 0]))
(defn doto-list [] (let [l (doto (java.util.ArrayList.) (.add 5) (.add 1) (.add 0))] (.remove l 0) (vec l)))
(defn if-list [c] (let [l (if c (java.util.ArrayList. [5 1 0]) nil)] (.remove l 0) (vec l)))
(defn when-list [c] (when-let [l (when c (java.util.ArrayList. [5 1 0]))] (.remove l 0) (vec l)))
(defn call-list [] (let [l (tagged-list)] (.remove l 0) (vec l)))
(defn var-list-2 [] (let [l var-list] (.add l 7) (.remove l 0) (vec l)))
(defn alias-list [] (let [l (java.util.ArrayList. [5 1 0]) m l] (.remove m 0) (vec l)))
(defn host-list [] (let [l (java.util.Collections/synchronizedList (java.util.ArrayList. [5 1 0]))] (.remove l 0) (vec l)))
(defn sub-list [] (let [l (.subList (java.util.ArrayList. [5 1 0]) 0 3)] (.remove l 0) (vec l)))
(defn plain-list [x] (let [l (same x) m (if x l nil)] (.remove l 0) (.remove m 1) (vec l)))
(println "list locals" (doto-list) (if-list 1) (when-list 1) (call-list) (var-list-2) (alias-list) (host-list) (sub-list)
         (plain-list (java.util.ArrayList. [5 1 0])))
(defn branch-list [c] (let [l (doto (java.util.ArrayList.) (.add 5) (.add 0))] (if c (do (.remove l 0) (vec l)) :no)))
(defn fn-list [] (let [l (doto (java.util.ArrayList.) (.add 5) (.add 0)) f (fn [] (.remove l 0) (vec l))] (f)))
(defn catch-list [] (let [l (tagged-list)] (try (throw (Exception. "x")) (catch Exception _ (.remove l 0) (vec l)))))
(println "in code compiled apart" (branch-list 1) (fn-list) (catch-list))
;; ...where a local may hold an array, or has no class, by what its init's branches have
(defmacro put [sb x] `(.append ~sb ~x))
(defn chars-apart [cs c]
  [(let [x (if c cs (char-array "ok"))] ((fn [] (shown (.append (StringBuilder.) x)))))
   (let [x (if c cs (char-array "ok"))] (try (throw (Exception. "x")) (catch Exception _ (shown (.append (StringBuilder.) x)))))
   (let [x (if c cs (char-array "ok"))] (if c (shown (.append (StringBuilder.) x)) :no))
   (let [x (or cs (char-array "ok"))] ((fn [] (shown (String/valueOf x)))))
   (let [x (do (char-array "ok") cs)] ((fn [] (fn [] x) (shown (.append (StringBuffer.) x)))))
   (let [x (if c (char-array "ok") nil)] ((fn [] (shown (.append (StringBuilder.) x)))))
   (let [x (if c nil (char-array "ok"))] ((fn [] (e (.append (StringBuilder.) x)))))
   (let [x (java.util.Arrays/copyOf cs 2)] ((fn [] (shown (.append (StringBuilder.) x)))))
   (let [x (java.util.Arrays/copyOf ^chars cs 2)] ((fn [] (shown (.append (StringBuilder.) x)))))
   (let [x (if c cs (char-array "ok"))] ((fn [] (shown (.. (StringBuilder.) (append x))))))
   (let [x (if c cs (char-array "ok"))] ((fn [] (shown (. (StringBuilder.) append x)))))
   (let [x (if c cs (char-array "ok"))] ((fn [] (shown (put (StringBuilder.) x)))))])
(println "arrays in code compiled apart" (chars-apart (char-array "ok") 1))
(defn chars-locals [cs s]
  [(shown (.append (StringBuilder.) ^chars (same cs)))
   (let [x ^chars (same cs)] (shown (.append (StringBuffer.) x)))
   (let [x (char-array "ok") y x] (String/valueOf y))
   (let [x (if s (char-array "ok") nil)] (String/valueOf x))
   (let [x (doto (char-array "ok") (aset 0 \x))] (shown (.append (StringBuilder.) x)))
   (let [x (cond s (char-array "ok") :else (char-array "no"))] (String/valueOf x))
   (let [x (tagged-chars 1 2)] (String/valueOf x))
   (let [t (subs s 1) x (.toCharArray t)] (String/valueOf x))
   (let [x (.toCharArray s)] (shown (String/valueOf x)))
   (let [x (same cs) y x] (shown (String/valueOf y)))
   (let [x (if s cs nil)] (shown (.append (StringBuilder.) x)))
   (let [n (.trim ^String s) x (or n "z")] (shown (.append (StringBuilder.) x)))
   (shown (.append (StringBuilder.) ^String (same s)))
   (e (.append (StringBuilder.) ^String (same cs)))])
(println "array locals" (chars-locals (char-array "ok") "xok"))
(println "a builder's class" (let [sb (doto (StringBuilder.) (.append "a"))] (.append sb (same (char-array "ok"))) (subs (str sb) 0 3)))

;; a tag written as a call is evaluated, one that is a name is not
(def ^{:tag 'String} quoted-tag "x")
(def ^{:tag (symbol "String")} computed-tag "x")
(def ^String/1 array-tag (into-array ["x"]))
(println "tags" (:tag (meta #'quoted-tag)) (:tag (meta #'computed-tag)) (:tag (meta #'array-tag)))

;; a macro may return a fn
(defn maker [] (fn [x] (+ x 100)))
(defmacro live [] (maker))
(println "live fn" ((live) 5))

(println "new in a let" (let [e (new Exception "m")] (.getMessage e)))

;; code the compiler takes may see more locals than a fn has params
(defn many [x]
  (let [v0 (+ x 0) v1 (+ x 1) v2 (+ x 2) v3 (+ x 3) v4 (+ x 4) v5 (+ x 5) v6 (+ x 6) v7 (+ x 7) v8 (+ x 8) v9 (+ x 9) v10 (+ x 10) v11 (+ x 11) v12 (+ x 12) v13 (+ x 13) v14 (+ x 14) v15 (+ x 15) v16 (+ x 16) v17 (+ x 17) v18 (+ x 18) v19 (+ x 19) v20 (+ x 20) v21 (+ x 21) v22 (+ x 22) v23 (+ x 23) v24 (+ x 24) v25 (+ x 25) v26 (+ x 26) v27 (+ x 27) v28 (+ x 28) v29 (+ x 29) v30 (+ x 30) v31 (+ x 31) v32 (+ x 32) v33 (+ x 33) v34 (+ x 34) v35 (+ x 35) v36 (+ x 36) v37 (+ x 37) v38 (+ x 38) v39 (+ x 39) v40 (+ x 40) v41 (+ x 41) v42 (+ x 42) v43 (+ x 43) v44 (+ x 44)]
    [(if (pos? x) (* (long v0) 2 v44 v21) 0)
     ((fn [^long k] (+ k v1 v19 v20 v40)) 3)
     (try (throw (ex-info "m" {})) (catch Exception e (* (long v3) v39 (count (ex-message e)))))]))
(println "many locals" (many 2))

;; a fn literal's metadata is the fn's
(defn tagged [y] ^{:y y} (fn [x] (+ x y)))
(println "fn metadata" (meta (tagged 2)) ((tagged 2) 3) (meta ^:b #(inc %)) (meta (fn [] 1)))
