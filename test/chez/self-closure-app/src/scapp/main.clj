;; A fn that returns itself is identical to the value its var holds, in a built
;; binary too, whose units are vfasl images (chez-patches/0018). The last value
;; counts the calls a memoized recursion makes: a root write still reaches it.
(ns scapp.main)

(def g (fn self [x] (if x self 1)))
(def calls (atom 0))
(defn fib [n] (swap! calls inc) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

(defn -main [& _]
  (alter-var-root #'fib memoize)
  (prn (identical? g (g true)) (get {g :hit} (g true)) (fib 20) @calls))
