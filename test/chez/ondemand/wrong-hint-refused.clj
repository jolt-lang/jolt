;; A hint that contradicts its local's primitive initializer is a compile error,
;; which on-demand leaves to the compiler; a hint over anything else runs here.
(defmacro refused [form]
  `(try (eval '~form) (catch Throwable t# (.getMessage (or (.getCause t#) t#)))))
(defrecord R [^double x])
(defn ^double half [] 0.5)
(defn name-of [] "n")
(println (refused (let [^String s (.x (R. 1))] s)))
(println (refused (let [^String s (.length "abc")] s)))
(println (refused (let [^String s (count "abc")] s)))
(println (refused (let [^String s 1.5] s)))
(println (refused (let [n (count "abc") ^String s n] s)))
(println (refused (let [^String s (nil? 1)] s)))
(println (refused (let [^long n (.x (R. 1))] n)))
(println (refused (loop [a (.isEmpty "s") k 0] (if (< k 2) (recur false (inc k)) a))))
(println (let [^String s (name-of) ^String t "t" ^StringBuilder b (StringBuilder. "b")] (str s t b)))
