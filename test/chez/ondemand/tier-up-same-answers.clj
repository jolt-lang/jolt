;; Code whose answer once changed at the call that tiers an arity up, or that
;; only the on-demand path got wrong. Each runs past the threshold.
(defn answers [f] (distinct (map (fn [_] (try (f) (catch Throwable t (or (ex-message t) (str (class t)))))) (range 150))))

;; a local bound to a long cast is a primitive long to what is done with it
(defn square [x] (let [y (long x)] (* y y)))
(defn up [x] (let [y (long x)] (inc y)))
(defn second-hand [x] (let [y (long x) z y] (if (pos? z) (+ z 1) z)))
(defn ups [x] (loop [y (long x)] (if (pos? y) (recur (inc y)) y)))
(println (answers #(square Long/MAX_VALUE)) (answers #(up Long/MAX_VALUE))
         (answers #(second-hand Long/MAX_VALUE)) (answers #(ups (- Long/MAX_VALUE 3))))

;; a recur in the expansion of a macro a threading macro is given
(defmacro step [x] `(let [y# ~x] (recur (dec y#))))
(defn down [x] (if (pos? x) (-> x step) :done))
(println (answers #(down 5)))

;; a var that became a macro after the call to it compiled stays a call
(defn nested-macro [x] (defmacro mq [y] `(* 2 ~y)) (mq x))
(declare later)
(defn calls-later [x] (later x))
(println (count (answers #(nested-macro 4))))
(println (try (calls-later 1) (catch Throwable _ :unbound)))
(defmacro later [y] `(* 2 ~y))
(println (count (answers #(calls-later 4))))

;; a set literal's elements run in the set's order, in a fn, a let or a when
(defn t [x] (print x "") x)
(defn small [] #{(t 5) (t 6)})
(defn four [] #{(t :a) (t :b) (t :c) (t :d)})
(println (count (distinct (map (fn [_] (with-out-str (small) (four))) (range 150)))))
(small) (four) (println)
(let [a 1] #{(t a) (t 6) (t 7)}) (when true #{(t 5) (t 6)}) (println)

;; a receiver that is not what its hint says is refused at every call
(println (answers #((fn [^String s] (.toString s)) 42)) (count (answers #((fn [^String s] (.length s)) 42)))
         (answers #((fn [^clojure.lang.Keyword k] (.equals k 1)) 42)))

;; a throw in a top-level def's value names the call that raised it
(defn where [s] (try (load-string s) (catch Throwable e [(str (class e)) (ex-data e) (str (class (ex-cause e)))])))
(println (try (eval '(def ek (inc @(atom nil)))) (catch Throwable t [(str (class t)) (str (class (ex-cause t)))])))
(run! #(println (where %))
      ["(def a 1)\n\n (def ek-d1 (/ 1 0))" "(def b (let [x 1]\n  (/ x 0)))" "(def c [(inc 1)\n (if true (dec @(atom nil)))])"
       "(def d (+ 1\n (when true\n  (throw (ex-info \"x\" {})))))" "(def e (first (rest [1 (deref @(atom nil))])))"
       "(def f (loop [i 0]\n (if (< i 3) (recur (inc i)) (/ i 0))))" "(defonce g (/ 1 0))" "(do (def h 1) (/ h 0))"])

;; deref, which deciding a tier-up calls, replaced by a fn that tiers up
(def orig deref)
(alter-var-root #'deref (fn [f] (fn ([x] (f x)) ([x a b] (f x a b)))))
(def a (atom 1))
(dotimes [_ 200] @a)
(println :deref @a)
(alter-var-root #'deref (constantly orig))
