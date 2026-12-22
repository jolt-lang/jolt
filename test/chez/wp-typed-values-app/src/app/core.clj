(ns app.core)

;; What a built binary answers where whole-program inference types a value: each
;; check runs a typed path and says what Clojure on the JVM answers, or throws.
;; Getting the type wrong here is an fl op over a string or nil, which answers
;; garbage or crashes the process. Prints ok, or a line per wrong answer.

(def failures (atom 0))
(defmacro check [label want e]
  `(let [got# (try ~e (catch Throwable ex# (symbol (.getSimpleName (class ex#)))))]
     (when-not (= ~want got#)
       (swap! failures inc)
       (println ~label "want" (pr-str ~want) "got" (pr-str got#)))))

(def n (atom 1))

;; --- every way to store to a field ------------------------------------------
;; GO reads the field in a method body, typed from the constructor calls alone.
;; ->R is called with a flonum, so a write the inference misses leaves the read
;; an fl op over whatever was written. No write here may reach a record of unknown
;; type: that drops every field's type (wp-open-writes-app) and tests nothing.
(defmacro defboxed [r p go f]
  `(do (defprotocol ~p (~go [this#]))
       (defrecord ~r [~f] ~p (~go [this#] (* ~f 2.0)))))

(defboxed RAssoc PAssoc go-assoc fa)
(defboxed RAssoc2 PAssoc2 go-assoc2 fa2)
(defboxed RUpdate PUpdate go-update fu)
(defboxed RSwap PSwap go-swap fs)
(defboxed RIn PIn go-in fi)
(defboxed RKey PKey go-key fk)
(defboxed RUpdateKey PUpdateKey go-update-key fuk)
(defboxed RApply PApply go-apply fap)
(defboxed RReduce PReduce go-reduce fr)
(defboxed RMerge PMerge go-merge fm)
(defboxed RMergeLit PMergeLit go-merge-lit fml)
(defboxed RInto PInto go-into fin)
(defboxed RDot PDot go-dot fd)
(defboxed RNew PNew go-new fn1)
(defboxed RMap PMap go-map fmp)
(defboxed RMapVar PMapVar go-map-var fmv)
(defboxed RCreate PCreate go-create fc)
(defboxed RQuote PQuote go-quote fq)
(defboxed RKept PKept go-kept fkp)

(defn field-writes []
  (check :assoc 6.0 (go-assoc (assoc (->RAssoc 1.5) :fa 3)))
  (check :assoc-pairs 'ClassCastException (go-assoc2 (assoc (->RAssoc2 1.5) :zz 1 :fa2 "s")))
  (check :update 'ClassCastException (go-update (update (->RUpdate 1.5) :fu str)))
  (check :swap 6.0 (go-swap @(doto (atom (->RSwap 1.5)) (swap! assoc :fs 3))))
  (check :assoc-in 6.0 (go-in (assoc-in (->RIn 1.5) [:fi] 3)))
  (check :computed-key 6.0 (go-key (assoc (->RKey 1.5) (keyword "fk") 3)))
  (check :update-computed 'ClassCastException
         (go-update-key (update (->RUpdateKey 1.5) (keyword "fuk") str)))
  (check :apply 6.0 (go-apply (apply assoc (->RApply 1.5) [(keyword "fap") 3])))
  (check :reduce 6.0 (go-reduce (reduce conj (->RReduce 1.5) [[(keyword "fr") 3]])))
  (check :merge 6.0 (go-merge (merge (->RMerge 1.5) {(keyword "fm") 3})))
  (check :merge-literal 6.0 (go-merge-lit (merge (->RMergeLit 1.5) {:fml 3})))
  (check :into-nil 'NullPointerException (go-into (into (->RInto 1.5) {:fin nil})))
  (check :interop-assoc 6.0 (go-dot (.assoc ^clojure.lang.Associative (->RDot 1.5) :fd 3)))
  (check :new [3.0 6.0] [(go-new (->RNew 1.5)) (go-new (RNew. 3))])
  (check :map-> [3.0 6.0] [(go-map (->RMap 1.5)) (go-map (first (map map->RMap [{:fmp 3}])))])
  (check :map->var [3.0 6.0] [(go-map-var (->RMapVar 1.5)) (go-map-var (#'map->RMapVar {(keyword "fmv") 3}))])
  (check :create [3.0 6.0] [(go-create (->RCreate 1.5)) (go-create (RCreate/create {(keyword "fc") 3}))])
  (check :quoted [3.0 6.0] [(go-quote (->RQuote 1.5)) (go-quote '#app.core.RQuote{:fq 3})])
  ;; stored as a flonum every time, so this one stays typed
  (check :kept 5.0 (go-kept (assoc (->RKept 1.5) :fkp 2.5 :other "s"))))

;; --- a field that holds a double or nil -------------------------------------
(defrecord Opt [v])
(defn opt [x] (if (pos? x) (->Opt 1.5) (->Opt nil)))
(defn opt-some [o] (let [v (:v o)] (if (some? v) (* v 2.0) :none)))
(defn opt-number [o] (let [v (:v o)] (if (number? v) (* v 2.0) :none)))
(defn opt-div [o] (let [v (:v o)] (if v (/ v 0) :none)))
(defn opt-div-nil [o] (let [v (:v o)] (if (nil? v) :none (/ v 0))))
(defn opt-or-div [o] (/ (or (:v o) 1.0) 0))
(defn opt-hinted [o] (let [^double v (:v o)] (if v (/ v 0) :none)))
(defn opt-unguarded [o] (* (:v o) 2.0))
(defn opt-long [o] (let [^long v (:v o)] (if v (+ v 1) :none)))
(defn opt-loop [o] (loop [i 0 v (:v o)] (if (and v (< i 3)) (recur (inc i) (* v 2.0)) v)))

(defn nilable-reads []
  (let [some-o (opt @n) none (opt (- @n))]
    (check :some? [3.0 :none] [(opt-some some-o) (opt-some none)])
    (check :number? [3.0 :none] [(opt-number some-o) (opt-number none)])
    ;; a field read is an Object on the JVM, so the division is boxed and raises
    (check :boxed-div 'ArithmeticException (opt-div some-o))
    (check :boxed-div-nil? 'ArithmeticException (opt-div-nil some-o))
    (check :boxed-div-or 'ArithmeticException (opt-or-div none))
    (check :boxed-div-inlined 'ArithmeticException (opt-div (->Opt 1.5)))
    ;; a ^double local is unboxed at each use
    (check :hinted-div [##Inf :none] [(opt-hinted some-o) (opt-hinted none)])
    (check :hinted-long [2 :none] [(opt-long some-o) (opt-long none)])
    (check :unguarded 'NullPointerException (opt-unguarded none))
    (check :loop [12.0 nil] [(opt-loop some-o) (opt-loop none)])))

;; --- an element that is not there -------------------------------------------

(defn elements []
  (check :first :none (let [x (first (filterv (fn [x] (pos? x)) [-1.0]))] (if (nil? x) :none x)))
  (check :peek 'NullPointerException (* 2.0 (peek (filterv (fn [x] (pos? x)) [-1.0]))))
  (check :second :none (let [x (second [1.0])] (if (nil? x) :none x)))
  (check :nth-default :none (let [x (nth [1.0 2.0] 5 nil)] (if (nil? x) :none x)))
  (check :nth-default-type 'ClassCastException (* 2.0 (nth [1.0 2.0] 5 :zz)))
  (check :destructured :none (let [[a b] [1.0]] (if (nil? b) :none b)))
  (check :nth 4.0 (* 2.0 (nth [1.0 2.0] 1))))

;; --- what a ^double field holds ---------------------------------------------
(defrecord Dbl [^double w])
(defn dbl-cmp [x] (:w (->Dbl (< 1.0 (double x)))))
(defn double-fields []
  (check :widened "1.0" (str (:w (->Dbl 1))))
  (check :widened-local "1.0" (let [d (->Dbl @n)] (str (:w d))))
  (check :comparison 'ClassCastException (dbl-cmp @n))
  (check :nil 'NullPointerException (:w (->Dbl nil))))

;; --- what a fn passes itself --------------------------------------------------
;; Each is called with a flonum and then hands itself a string.
(defn self-shadow [x n]
  (if (string? x) (count x) (if (= n 0) (* x 2.0) (let [x (str "s" n)] (self-shadow x 0)))))
(defn self-recur [x n]
  (if (= n 0) (* x 2.0) (let [x (str "s" n)] (recur x 0))))
(def self-named
  (fn g [x n] (if (string? x) (count x) (if (= n 0) (* x 2.0) (g (str "s" n) 0)))))
(def self-value
  (fn g [x n] (if (string? x) (count x) (if (= n 0) (* x 2.0) (first (map g [(str "s" n)] [0]))))))
(def self-nested
  (fn g [x n] (if (string? x) (count x) (if (= n 0) (* x 2.0) ((fn [] (g (str "s" n) 0)))))))
(defn self-calls []
  (check :shadow [3.0 2] [(self-shadow 1.5 0) (self-shadow 1.5 1)])
  (check :recur 'ClassCastException [(self-recur 1.5 0) (self-recur 1.5 1)])
  (check :named [3.0 2] [(self-named 1.5 0) (self-named 1.5 1)])
  (check :value [3.0 2] [(self-value 1.5 0) (self-value 1.5 1)])
  (check :nested [3.0 2] [(self-nested 1.5 0) (self-nested 1.5 1)]))

;; --- a lazy body that threw, forced again --------------------------------------
;; The first run gives up each capture at its last use. The JVM nulls the ones it
;; holds as objects and keeps the primitives.
(def runs (atom 0))
(defn boom! [] (when (odd? (swap! runs inc)) (throw (ex-info "x" {}))))
(defmacro rerun [e]
  `(let [s# ~e]
     (reset! runs 0)
     (try (first s#) (catch clojure.lang.ExceptionInfo _# nil))
     (first s#)))
(defn lazy-prim [] (let [v (* 1.5 @n)] (lazy-seq (let [r (* v 2.0)] (boom!) [r]))))
(defn lazy-hinted [^double v] (lazy-seq (let [r (* v 2.0)] (boom!) [r])))
(defn lazy-cast [o] (let [v (double (:v o))] (lazy-seq (let [r (* v 2.0)] (boom!) [r]))))
(defn lazy-count [c] (let [k (count c)] (lazy-seq (let [r (inc k)] (boom!) [r]))))
(defn lazy-boxed [o] (let [v (:v o)] (lazy-seq (let [r (* v 2.0)] (boom!) [r]))))
(defn lazy-let [o] (let [^double v (:v o)] (lazy-seq (let [r (* v 2.0)] (boom!) [r]))))
(defn lazy-obj [c] (lazy-seq (let [r (nil? c)] (boom!) [r])))
(defn lazy-after [c] (lazy-seq (boom!) [(count c)]))
(defn pick [f] (if (pos? @n) f nil))

(defmacro check-rerun
  "E's call inlined, and through a value, where it isn't."
  [label want [f & args]]
  `(do (check ~label ~want (rerun (~f ~@args)))
       (check [~label :called] ~want (rerun ((pick ~f) ~@args)))))

(defn reruns []
  (check-rerun :lazy-prim 3.0 (lazy-prim))
  (check-rerun :lazy-hinted 3.0 (lazy-hinted 1.5))
  (check-rerun :lazy-cast 3.0 (lazy-cast (opt @n)))
  (check-rerun :lazy-count 3 (lazy-count [1 2]))
  (check-rerun :lazy-boxed 'NullPointerException (lazy-boxed (opt @n)))
  (check-rerun :lazy-let 'NullPointerException (lazy-let (opt @n)))
  (check-rerun :lazy-obj true (lazy-obj [1 2]))
  (check-rerun :lazy-after 2 (lazy-after [1 2])))

(defn -main [& _]
  (self-calls)
  (reruns)
  (field-writes)
  (nilable-reads)
  (elements)
  (double-fields)
  (println (if (zero? @failures) "ok" "failed")))
