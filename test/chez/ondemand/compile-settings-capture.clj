;; Regression test for finding 4: compile-time settings (*unchecked-math*,
;; *ns*, *file*, *assert*, *allow-unresolved-vars*) must be captured at
;; fn/branch/catch definition time rather than read from the first caller.

(ns od-cap-a)

;; 1. *unchecked-math* captured at definition time
(set! *unchecked-math* true)
(defn wrap-unchecked [x] (inc x))
(defn wrap-unchecked-branch [flag x] (if flag (inc x) 0))
(defn wrap-unchecked-catch [x]
  (try
    (/ 1 x)
    (catch ArithmeticException _ (inc Long/MAX_VALUE))))
(set! *unchecked-math* false)

(defn wrap-checked [x] (inc x))

;; 2. *ns* captured at definition time for lazy macro expansion
(defmacro here [] (str (ns-name *ns*)))
(defn where-fn [] (here))
(defn where-branch [flag] (if flag (here) :no))
(defn where-catch []
  (try
    (/ 1 0)
    (catch ArithmeticException _ (here))))

;; 3. *file* captured at definition time for lazy macro expansion
(defmacro macro-file [] *file*)
(def expected-file *file*)
(defn file-fn [] [(macro-file) *file*])
(defn file-branch [flag] (if flag [(macro-file) *file*] :no))
(defn file-catch []
  (try
    (/ 1 0)
    (catch ArithmeticException _ [(macro-file) *file*])))

;; 4. *assert* captured at definition time
(set! *assert* false)
(defn elided-assert [] (assert false "should be elided") :elided)
(set! *assert* true)

;; 5. *allow-unresolved-vars* captured at definition time
(binding [*allow-unresolved-vars* true]
  (eval '(defn late-ref [] late-var-defined-later)))
(def late-var-defined-later :resolved-late)

(ns od-cap-b)

(println :unchecked-fn (od-cap-a/wrap-unchecked Long/MAX_VALUE))
(println :unchecked-branch (od-cap-a/wrap-unchecked-branch true Long/MAX_VALUE))
(println :unchecked-catch (od-cap-a/wrap-unchecked-catch 0))
(set! *unchecked-math* true)
(println :checked-under-unchecked
         (try
           (od-cap-a/wrap-checked Long/MAX_VALUE)
           (catch ArithmeticException _ :overflow)))
(set! *unchecked-math* false)

(println :macro-ns (od-cap-a/where-fn) (od-cap-a/where-branch true) (od-cap-a/where-catch) (ns-name *ns*))

(binding [*file* "other.clj"]
  (let [[mf1 rf1] (od-cap-a/file-fn)
        [mf2 rf2] (od-cap-a/file-branch true)
        [mf3 rf3] (od-cap-a/file-catch)]
    (println :macro-file
             (= mf1 od-cap-a/expected-file)
             (= mf2 od-cap-a/expected-file)
             (= mf3 od-cap-a/expected-file)
             (not= mf1 "other.clj")
             [rf1 rf2 rf3])))

(println :assert (od-cap-a/elided-assert))
(println :allow-unresolved (od-cap-a/late-ref))
