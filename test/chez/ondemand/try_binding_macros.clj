(ns ondemand.try-binding-macros)

;; try / catch / finally: no-throw, specific catch, multi-catch, finally on all paths.
(let [log (atom [])]
  (let [r1 (try
             (swap! log conj :t1-body)
             :ok1
             (catch Exception _
               (swap! log conj :t1-catch)
               :bad)
             (finally
               (swap! log conj :t1-fin)))
        r2 (try
             (swap! log conj :t2-body)
             (throw (ex-info "boom" {:code 42}))
             (catch IllegalArgumentException _
               (swap! log conj :t2-iae)
               :iae)
             (catch clojure.lang.ExceptionInfo e
               (swap! log conj [:t2-exinfo (:code (ex-data e))])
               (:code (ex-data e)))
             (finally
               (swap! log conj :t2-fin)))
        r3 (try
             (try
               (throw (ex-info "outer" {:k :v}))
               (finally
                 (swap! log conj :t3-inner-fin)))
             (catch Exception e
               (swap! log conj :t3-outer-catch)
               (ex-message e)))]
    (println "try" r1 r2 r3 @log)))

;; Dynamic binding: nested binding, set!, lazy fn reading dynamic var, bound-fn.
(def ^:dynamic *scale* 1)
(def ^:dynamic *bias* 0)

(defn transform [x] (+ (* x *scale*) *bias*))

(println "dyn-default" (transform 5))
(let [captured (binding [*scale* 10 *bias* 3]
                 (let [a (transform 5)]
                   (set! *bias* 7)
                   (let [b (transform 5)
                         f (bound-fn [y] (transform y))]
                     (println "dyn-bound" a b)
                     f)))]
  (println "dyn-after" (transform 5) (captured 5)))

;; Macro using &env and &form.
(defmacro inspect-site [sym expr]
  (let [local? (contains? &env sym)
        argc (count &form)
        head-name (name (first &form))
        m (meta &form)]
    `{:local? ~local?
      :argc ~argc
      :head ~head-name
      :tag ~(:site-tag m)
      :val ~expr}))

(defn use-macro [x]
  [(let [y 10] ^{:site-tag :in-let} (inspect-site y (+ x y)))
   ^{:site-tag :no-let} (inspect-site z (+ x 1))])

(println "macro" (use-macro 5))
