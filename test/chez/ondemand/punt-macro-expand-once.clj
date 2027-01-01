;; Regression test for finding 9: punted forms must not macro-expand twice.

(def n (atom 0))

(defmacro m [& body]
  (swap! n inc)
  `(let [] ~@body))

(defmacro m-outer [& body]
  (swap! n inc)
  `(m ~@body))

(defmacro m-do [a b]
  (swap! n inc)
  `(do ~a ~b))

(set! *unchecked-math* true)

;; 1. Top-level macro around punting arithmetic (+1)
(def r1 (m (+ 1 2)))

;; 2. Macro inside a defn body around punting arithmetic (+1)
(defn f [x] (m (+ x 1)))
(def r2 (f 10))

;; 3. Two macros inside a single let where the second punts (+2)
(def r3 (let [a (m 1)] (m (+ a 2))))

;; 4. Macro inside a lazy if branch that punts (+1)
(defn br [x] (if (pos? x) (m (+ x 1)) 0))
(def r4 (br 5))

;; 5. Macro inside a lazy catch body that punts (+1)
(defn ct [x] (try (/ 1 x) (catch ArithmeticException _ (m (+ x 1)))))
(def r5 (ct 0))

;; 6. Chained top-level macro (+2)
(def r6 (m-outer (+ 3 4)))

;; 7. Top-level macro expanding to do whose second form expands & punts (+2)
(def r7 (m-do (def side-a 1) (m (+ side-a 5))))

;; 8. Macro with a set literal inside a fast-pathed let that later punts (+1)
(defmacro m-set [s]
  (swap! n inc)
  (count s))
(def r8 (let [a (m-set #{1 2})] (+ a 3)))

(println r1 r2 r3 r4 r5 r6 r7 r8 @n)

;; 9. A macro that throws runs once too, and it is the compiler that reports it.
(defmacro m-throw [& _]
  (swap! n inc)
  (throw (ex-info "no" {})))
(defn raised [form]
  (let [before @n
        e (try (eval form) (catch Throwable e e))]
    [(- @n before) (.getSimpleName (class e)) (some-> (ex-cause e) ex-message)]))
(println (raised '(m-throw)) (raised '(do 1 (m-throw))) (raised '(m-outer (m-throw)))
         (raised '(let [x 1] (m-throw x))) (raised '[1 (m-throw)]) (raised '(def r9 (m-throw))))
