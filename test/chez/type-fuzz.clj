;; Random programs, checked against what inference says of them.
;; Loaded form by form by test/chez/type-fuzz-test.ss.
;;
;; A program is one expression over literals, core fns, closures, loops, tries and
;; type tests, most of its arguments of a kind the callee takes and a few not. Locals
;; are handed to one call after another, so what one takes says what the next gets.
;; Three things have to hold of each:
;;
;;   - its value is of the type inferred for it
;;   - a call the checker calls an :error did not return
;;   - compiled with inference's folds and specializations it answers the same
;;
;; A program with definitions is a few fns, records, protocols and values, and then an
;; expression that uses them. The first two hold of every form of it when it is checked by
;; what the program defines, as `jolt build` does (jolt.passes.types.defs).
;;
;; Program I of a run is a function of I alone, so a failure is reproduced by its
;; number.

(ns type-fuzz
  (:require [clojure.string :as str]
            [jolt.passes.types :as types]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :as lat]))

;; --- a random choice ------------------------------------------------------------
(def ^:private state (atom 1))
(defn- roll
  "A number below N."
  [n]
  (let [s (swap! state (fn [s] (mod (+ (* s 1103515245) 12345) 2147483648)))]
    (mod (quot s 65536) n)))
(defn- pick [xs] (nth xs (roll (count xs))))
(defn- chance? [percent] (< (roll 100) percent))

;; --- programs -------------------------------------------------------------------
;; A call is (CALL id f args…): its own line in the source, by which a diagnostic
;; names it, and a call of chk around it in the run.
(def ^:private call-id (atom 0))
(defn- call [f & args] (list* 'CALL (swap! call-id inc) f args))
(defn- step
  "A step of a -> macro that calls one of FS."
  [fs]
  (list (list 'fn ['v] (call (pick fs) 'v))))

(def ^:private literals
  '{:num [0 1 2 -1 1.5 0.5 1/2 2.0 3] :int [0 1 2 3] :str ["" "a" "12"] :kw [:a :b :c] :bool [true false]
    :nil [nil] :sym ['s] :char [\a]
    :vec [[] [1 2] ["a" :b] [1.5 nil] [[:a 1]]] :seq [() '(1 2) '("a")] :set [#{} #{1 2} #{:a}]
    :map [{} {:a 1} {:a "s" :b 2} {:b nil} {:a {:b 1}} {"a" 1}]})
(def ^:private kinds [:num :num :str :kw :bool :nil :vec :seq :set :map :sym :char])
(def ^:private colls [:vec :seq :set :map :vec])

;; what a call answers -> [f & the kinds of its arguments]
(def ^:private calls
  '{:num [[inc :num] [dec :num] [+ :num :num] [+ :num :num :num] [- :num :num] [- :num] [* :num :num] [/ :num :num]
          [min :num :num] [max :num :num] [quot :num :int] [rem :num :int] [mod :num :int] [abs :num] [+ :any] [* :num]
          [count :coll] [count :str] [long :num] [double :num] [int :num] [float :num] [bit-and :int :int]
          [reduce + 0 :vec] [reduce + :vec] [compare :num :num] [num :num] [parse-long :str] [max-key count :str :str]]
    :int [[count :coll] [inc :int] [bit-or :int :int] [long :num] [quot :int 2]]
    :str [[str :any] [str :any :any] [subs :str 0] [name :kw] [name :sym] [pr-str :any] [clojure.string/upper-case :str]
          [clojure.string/join "," :coll] [clojure.string/trim :str] [str] [clojure.string/replace :str "a" "b"]]
    :kw [[keyword :str] [keyword :any] [keyword "n" :str]]
    :bool [[nil? :any] [some? :any] [string? :any] [number? :any] [vector? :any] [map? :any] [seq? :any] [keyword? :any]
           [fn? :any] [coll? :any] [double? :any] [integer? :any] [set? :any] [boolean? :any] [char? :any] [ifn? :any]
           [= :any :any] [< :num :num] [<= :num :num :num] [not :any] [boolean :any] [contains? :map :kw] [empty? :coll]
           [even? :int] [zero? :num] [pos? :num] [every? :fn :coll] [not= :any :any] [true? :any] [sequential? :any]]
    :vec [[vec :coll] [conj :vec :any] [mapv :fn :coll] [vector :any :any] [subvec :vec 0] [into [] :coll] [into :vec :coll]
          [filterv :fn :coll] [assoc :vec 0 :any] [pop :vec] [clojure.string/split :str #"a"] [vector] [mapv :fn :vec :vec]]
    :seq [[map :fn :coll] [filter :fn :coll] [seq :coll] [rest :coll] [next :coll] [reverse :coll] [cons :any :coll]
          [concat :coll :coll] [take :int :coll] [keys :map] [vals :map] [list :any :any] [remove :fn :coll]
          [keep :fn :coll] [mapcat :fn :coll] [interpose :any :coll] [partition 2 :coll] [sort :vec] [range :int]
          [repeat 2 :any] [distinct :coll] [drop 1 :coll] [seq :str] [conj :seq :any]]
    :map [[assoc :map :kw :any] [assoc nil :kw :any] [dissoc :map :kw] [merge :map :map] [merge :map nil :map]
          [update :map :kw :fn] [into {} :map] [assoc-in :map [:a :b] :any] [zipmap :coll :coll] [select-keys :map [:a]]
          [hash-map :kw :any] [group-by :fn :coll] [conj :map :map] [update :map :kw inc] [update :map :kw str]
          [update-in :map [:a :b] :fn] [frequencies :coll] [conj :map [:a 1]]]
    :set [[set :coll] [conj :set :any] [hash-set :any] [disj :set :any] [into #{} :coll]]
    :fn [[comp :fn :fn] [partial + :num] [constantly :any] [identity :fn]]
    :any [[first :coll] [last :coll] [nth :vec 0] [nth :vec 0 :any] [get :map :kw] [get :map :kw :any] [:a :map] [:b :map :any]
          [:a :any] [peek :vec] [identity :any] [u :any] [u :any] [some :fn :coll] [reduce :fn2 :any :coll] [reduce :fn2 :coll]
          [get-in :map [:a :b]] [second :coll] [deref (atom :any)] [find :map :kw] [not-empty :coll] [:a (first :coll)]
          [apply :fn (list :any)] [first :str] [get :vec 0] [get :any :kw] [reduce-kv :fn3 :any :map] [run! :fn :coll]]})

(def ^:private preds
  '[nil? some? string? number? vector? map? seq? keyword? fn? coll? double? integer? set? boolean? char? symbol?
    ifn? sequential? associative? true? false? float? list? not boolean map-entry? ident?])
(def ^:private names '[x y z])

;; What the definitions before the form being made give it to call, as in `calls`. One that
;; could call itself, or a fn that calls it, might never end.
(def ^:private defined (atom []))
(defn- pick-defined [percent] (when (and (seq @defined) (chance? percent)) (pick @defined)))
(defn- miscounted
  "SPECS, or now and then one more or fewer."
  [specs]
  (case (roll 24) 0 (conj (vec specs) :any) 1 (butlast specs) specs))

(declare gen)
(defn- gen-arg
  "An argument of a spec: a kind, a form with kinds in it, or a constant."
  [spec depth env]
  (cond (= :coll spec) (gen (pick colls) depth env)
        (and (keyword? spec) (or (contains? calls spec) (contains? literals spec) (= :fn2 spec) (= :fn3 spec)))
        (gen (if (chance? 6) (pick kinds) spec) depth env)
        (seq? spec) (cons (first spec) (map (fn [s] (gen-arg s depth env)) (rest spec)))
        :else spec))
(defn- gen-call [kind depth env]
  (let [[f & specs :as own] (pick-defined 45)
        [f & specs] (if own (cons f (miscounted specs)) (pick (get calls (if (contains? calls kind) kind :any))))]
    (apply call f (map (fn [s] (gen-arg s depth env)) specs))))

(def ^:private every-call (into [] cat (vals calls)))
(def ^:private asks-for
  '{:num number? :int integer? :str string? :kw keyword? :vec vector? :seq seq? :map map? :set set? :coll coll? :fn fn?})
(defn- use-of
  "A call that takes the local X, of a library fn or, now and then, of X, and half the
  time only when X is of the kind it takes."
  [x depth env]
  (let [[f & specs] (or (pick-defined 40) (pick every-call))
        slots (into [] (keep-indexed (fn [i s] (when (keyword? s) i))) specs)]
    (if (or (empty? slots) (chance? 5))
      (call x (gen :any depth env))
      (let [at (pick slots) test (get asks-for (nth specs at))
            used (apply call f (map-indexed (fn [i s] (if (= i at) x (gen-arg s depth env))) specs))]
        (if (and test (chance? 60)) (list 'when (list test x) used) used)))))
(defn- try-use
  "A use of the local X that may not happen, or not get to its end."
  [x depth env]
  (let [used (use-of x depth env)]
    (case (roll 4)
      0 (list 'try used '(catch Throwable _ nil))
      1 (list 'let ['w (list 'fn [] used)] 'w)
      2 (list 'when (list 'u (pick [true false])) used)
      3 (list 'try used (list 'catch 'Throwable '_ (use-of x depth env))))))

(def ^:private classes
  '[String Number clojure.lang.Keyword Long Double clojure.lang.IPersistentMap clojure.lang.ISeq clojure.lang.IFn
    Boolean CharSequence java.util.List java.util.Map clojure.lang.Sequential clojure.lang.IPersistentCollection
    clojure.lang.Associative clojure.lang.Named clojure.lang.Symbol Character Object java.util.Date])
(def ^:private constants '[1 "a" :a nil 1.5 true false \a 's [1 2] '(1 2) {:a 1} #{1 2} []])

(defn- a-local [env] (when (seq env) (pick env)))
(defn- gen-test
  "A test, of a local more often than not."
  [depth env]
  (let [x (a-local env) again (fn [] (gen-test (dec depth) env))]
    (if (or (nil? x) (chance? 15))
      (gen (pick [:bool :any]) (dec depth) env)
      (case (roll (if (pos? depth) 19 11))
        (0 1 2 3) (list (pick preds) x)
        4 x
        5 (list* '= (if (chance? 70) [x (pick constants)] [(pick constants) x]))
        (6 7) (list 'instance? (pick classes) x)
        8 (list (pick '[#{:a 1} #{nil "a"} #{[1 2] 1.5}]) x)
        9 (list 'contains? (pick '[#{:a 1} #{nil "a"} #{[1 2] 1.5}]) x)
        10 (pick [(list :a x) (list 'get x :a) (list 'identical? x (pick [:a nil]))])
        11 (list 'not (again))
        12 (list 'and (again) (again))
        13 (list 'or (again) (again))
        14 (list 'if (again) (again) (again))
        15 (list 'do x (again))
        16 (list 'let [(pick '[t x y]) (again)] (pick (conj env 't)))
        (17 18) (use-of x 0 env)))))

(defn- gen-fn [n kind depth env]
  (let [ps (vec (take n (if (chance? 50) '[x y z] '[z x y])))]
    (list 'fn ps (gen kind (dec depth) (into env ps)))))

(defn- gen-form
  "A special form answering KIND."
  [kind depth env]
  (let [d (dec depth) x (pick names) sub (fn [k e] (gen k d e))]
    (case (roll 35)
      (0 1 2 3) (list 'if (gen-test d env) (sub kind env) (sub kind env))
      (4 5) (list 'let [x (sub (pick (conj kinds :any :any)) env)] (sub kind (conj env x)))
      6 (list 'do (sub :any env) (sub kind env))
      7 (list 'when (gen-test d env) (sub kind env))
      8 (list 'or (sub kind env) (sub kind env))
      9 (list 'and (gen-test d env) (sub kind env))
      10 (list 'cond (gen-test d env) (sub kind env) (gen-test d env) (sub kind env) :else (sub kind env))
      11 (concat (list 'case (or (a-local env) (sub :any env)) :a (sub kind env) 1 (sub kind env) "a" (sub kind env))
                 (when (chance? 60) [(sub kind env)]))
      (12 13) (list 'loop [x (sub kind env) 'i 0]
                    (list 'if '(< i 3) (list 'recur (sub (if (chance? 85) kind :any) (conj env x)) '(inc i))
                          (sub kind (conj env x))))
      14 (list 'try (sub kind env) (list 'catch 'Throwable 'e (sub kind env)))
      15 (list 'try (sub kind env) (list 'finally (sub :any env)))
      16 (call (gen-fn 1 kind d env) (sub :any env))
      17 (list 'let ['f (gen-fn 1 kind d env)] (call 'f (sub :any env)))
      18 (list (pick '[if-let if-some]) [x (sub :any env)] (sub kind (conj env x)) (sub kind env))
      19 (list 'if (gen-test d env) (sub kind env) '(throw (ex-info "x" {})))
      (20 21) (let [e (conj env 't)]
                (list 'let ['t (gen-test d env)] (list 'if (pick ['t 't (list 'not 't)]) (sub kind e) (sub kind e))))
      22 (list 'let [x (or (a-local env) (sub :any env))]
               (list 'if (gen-test d (conj env x)) (sub kind (conj env x)) (sub kind (conj env x))))
      23 (list 'cond-> (or (a-local env) (sub :any env)) (gen-test d env) (step '[identity str vector count inc])
               (gen-test d env) (step '[identity str first]))
      24 (let [[f as] (pick [['= constants] ['instance? classes] ['identical? [:a nil true]]])]
           (concat (list 'condp f (or (a-local env) (sub :any env)) (pick as) (sub kind env))
                   (when (chance? 70) [(sub kind env)])))
      25 (list (pick '[some-> some->>]) (sub :any env) (step '[identity vector str first]) (step '[count inc str vector]))
      26 (list (pick '[when-let when-some]) [x (sub :any env)] (sub kind (conj env x)))
      (27 28 29) (let [l (a-local env)] (list 'do (if l (use-of l d env) (sub :any env)) (sub kind env)))
      (30 31) (let [l (or (a-local env) (pick [1 "a" [1 2] {:a 1}]))]
                (list 'let [x (sub :any env) 'w (use-of x (min d 1) (conj env x)) 'v l]
                      (sub kind (into env [x 'w 'v]))))
      (32 33 34) (let [l (or (a-local env) x) e (conj env l)
                       steps (list (try-use l (min d 1) e) (use-of l (min d 1) e) (sub kind e))]
                   (if (some #{l} env)
                     (cons 'do steps)
                     (list* 'let [l (list 'u (gen (pick kinds) 0 env))] steps))))))

(defn- gen-items [n depth env] (map (fn [_] (gen (pick kinds) (dec depth) env)) (range n)))
(defn- gen
  "An expression meant to answer KIND, with the locals ENV in scope."
  [kind depth env]
  (cond
    (= :fn2 kind) (gen-fn 2 :any depth env)
    (= :fn3 kind) (gen-fn 3 :any depth env)
    (and (= :fn kind) (or (not (pos? depth)) (chance? 85)))
    (if (chance? 20) (pick '[inc str identity first count keyword]) (gen-fn 1 (pick [:any :num :bool :str]) depth env))
    (and (seq env) (chance? 30)) (pick env)
    (not (pos? depth)) (pick (get literals kind (get literals (pick kinds))))
    (chance? 45) (gen-form kind depth env)
    (and (= :map kind) (chance? 40))
    (zipmap (take (inc (roll 2)) [:a :b]) (gen-items 2 depth env))
    (and (= :vec kind) (chance? 30)) (vec (gen-items (roll 3) depth env))
    :else (gen-call kind depth env)))

(defn- start-program! [i]
  (reset! state (+ 7919 (* 104729 i)))
  (dotimes [_ 3] (roll 2))
  (reset! call-id 0)
  (reset! defined []))
(defn program [i]
  (start-program! i)
  (gen (pick (conj kinds :any :any)) (+ 2 (roll 4)) []))

;; --- programs with definitions --------------------------------------------------------
;; Each of these makes one form, of the Ith of a program, with the names VALS of the values
;; defined before it: [form, what it gives to call, the name of a value or nil].
(defn- numbered [prefix i] (symbol (str prefix i)))
(defn- a-body [ps vals] (gen (pick (conj kinds :any :any)) (+ 1 (roll 2)) (into (vec vals) ps)))
(defn- made
  "FORM with every part of it made, out of what is defined now."
  [form]
  (dorun (tree-seq coll? seq form))
  form)
(defn- a-fn [i vals]
  (let [nm (numbered "f" i) [k1 k2] (repeatedly 2 (fn [] (pick kinds)))]
    (case (roll 10)
      (0 1 2) [(list 'defn nm '[x] (a-body '[x] vals)) [[nm k1]]]
      (3 4) [(list 'defn nm '[x y] (a-body '[x y] vals)) [[nm k1 k2]]]
      5 [(list 'defn nm (list '[x] (a-body '[x] vals)) (list '[x y] (a-body '[x y] vals))) [[nm k1] [nm k1 k2]]]
      6 [(list 'defn nm '[x & z] (a-body '[x z] vals)) [[nm k1] [nm k1 k2 :any]]]
      7 [(list 'defn nm [(symbol (pick ["^double x" "^long x" "^String x"])) 'y] (a-body '[x y] vals)) [[nm :num k2]]]
      ;; one that calls itself, or goes round
      8 [(list 'defn nm '[x y] (list 'if '(< y 2) (call nm (a-body '[x y] vals) '(inc y)) (a-body '[x y] vals)))
         [[nm k1 :int]]]
      9 [(list 'defn nm '[x y] (list 'if '(< y 2) (list 'recur (a-body '[x y] vals) '(inc y)) (a-body '[x y] vals)))
         [[nm k1 :int]]])))
(defn- a-type [i _]
  (let [nm (numbered "R" i) factory (symbol (str "->" nm)) ctor (symbol (str nm "."))
        hint (pick ["b" "^double b" "^long b"])]
    [(list (pick '[defrecord defrecord deftype]) nm ['a (symbol hint)])
     [[factory :any :num] [ctor :any :num] [:a (list factory :any :num)]]]))
(def ^:private class-kind
  '{String :str Number :num Long :int clojure.lang.Keyword :kw clojure.lang.IPersistentMap :map Object :any nil :nil
    java.util.List :vec clojure.lang.Sequential :seq clojure.lang.IFn :fn Character :char Boolean :bool
    clojure.lang.Named :sym})
(defn- a-protocol [i vals]
  (let [nm (numbered "P" i) m (numbered "m" i) made (map first (filter (fn [[f]] (str/starts-with? (str f) "->")) @defined))
        classes (distinct (repeatedly (+ 1 (roll 3)) (fn [] (pick (vec (keys class-kind))))))
        impl (fn [] (if (chance? 50)
                      (list m (list '[s] (a-body '[s] vals)) (list '[s y] (a-body '[s y] vals)))
                      (list m '[s] (a-body '[s] vals))))
        own (when (and (seq made) (chance? 50)) (symbol (subs (str (pick (vec made))) 2)))]
    [(list 'do (list 'defprotocol nm (list m '[s] '[s y]))
           (concat (list 'extend-protocol nm) (mapcat (fn [c] [c (impl)]) (if own (conj classes own) classes))))
     (into (if own [[m (list (symbol (str "->" own)) :any :num)]] [])
           (mapcat (fn [c] (let [k (get class-kind c)] [[m k] [m k :any]]))) classes)]))
(defn- a-value [i vals]
  (let [nm (numbered "v" i) k (pick kinds)]
    [(list 'def nm (if (chance? 60) (pick (get literals k)) (gen k 1 (vec vals)))) [] nm]))
(defn- a-replacement
  "A form that gives one of the fns defined before it another."
  [_ _]
  (if-let [fns (seq (filter (fn [[f]] (str/starts-with? (str f) "f")) @defined))]
    (let [f (first (pick (vec fns))) had @defined]
      (reset! defined [])               ; the others may call the one it replaces
      (let [body (made (a-body '[z] []))]
        (reset! defined had)
        [(list 'alter-var-root (list 'var f) (list 'fn '[_] (list 'fn '[& z] body))) []]))
    ['(do nil) []]))
(defn program-with-definitions
  "The forms of program I, the last one an expression."
  [i]
  (start-program! i)
  (loop [j 0 forms [] vals []]
    (if (< j (+ 2 (roll 4)))
      (let [make (case (roll 12) (0 1 2 3 4 5) a-fn (6 7) a-type (8 9) a-protocol 10 a-value 11 (if (chance? 40) a-replacement a-value))
            [form gives value] (make j vals)]
        (made form)
        (swap! defined into gives)
        (recur (inc j) (conj forms form) (if value (conj vals value) vals)))
      (conj forms (gen (pick (conj kinds :any :any)) (+ 2 (roll 2)) vals)))))

;; --- its two texts ----------------------------------------------------------------
(defn- quoted-literal? [form] (and (seq? form) (= 'quote (first form))))
(defn- render [form on-call]
  (let [again (fn [f] (render f on-call)) joined (fn [fs] (str/join " " (map again fs)))]
    (cond
      (quoted-literal? form) (pr-str form)
      (and (seq? form) (= 'CALL (first form))) (on-call (second form) (str "(" (joined (drop 2 form)) ")"))
      (seq? form) (str "(" (joined form) ")")
      (vector? form) (str "[" (joined form) "]")
      (map? form) (str "{" (str/join ", " (map (fn [[k v]] (str (again k) " " (again v))) form)) "}")
      :else (pr-str form))))
(defn- ids-in-order [form]
  (cond (quoted-literal? form) []
        (and (seq? form) (= 'CALL (first form))) (into [(second form)] (mapcat ids-in-order) (drop 2 form))
        (map? form) (into [] (mapcat (fn [[k v]] (into (ids-in-order k) (ids-in-order v)))) form)
        (coll? form) (into [] (mapcat ids-in-order) form)
        :else []))
(defn plain [form] (render form (fn [_ call] (str "\n" call))))
(defn traced [form] (render form (fn [id call] (str "(chk " id " " call ")"))))

;; --- running it ---------------------------------------------------------------------
;; The calls of a run that returned, and whether one made a string of an object, whose
;; text differs from run to run.
(def returned (atom #{}))
(def printed-object? (atom false))
(defn chk [id v]
  (swap! returned conj id)
  (when (and (string? v) (str/includes? v "@")) (reset! printed-object? true))
  v)
(defn start! [] (reset! returned #{}) (reset! printed-object? false))
(defn u "Its argument, which the compiler knows nothing of." [x] x)
(defn shown [v] (str/replace (pr-str v) #"#object\[[^\]]*\]" "#object"))
(defn text-of
  "The text the expression SRC is run as: its value as [:ok v shown], read to the end, or
  [:threw]."
  [src]
  (str "(try (let [v " src "] [:ok v (shown v)]) (catch Throwable _ [:threw]))"))

;; --- what must hold -------------------------------------------------------------------
(defn- kind-of [v]
  (cond (nil? v) :nil (false? v) :false (true? v) :true (double? v) :double (number? v) :number
        (char? v) :char (string? v) :string (keyword? v) :keyword (symbol? v) :symbol
        (vector? v) :vector (seq? v) :seq (record? v) :record (map? v) :map (set? v) :set (fn? v) :fn :else :object))
(defn fits? [v t]
  (cond
    (= :any t) true
    (lat/bottom? t) false
    (not (k/overlap? (k/mask (kind-of v)) (lat/kinds-of t))) false
    (nil? v) true
    (lat/nilable? t) (fits? v (lat/strip-nilable t))
    (lat/vec-type? t) (every? (fn [x] (fits? x (lat/velem t))) v)
    (lat/set-type? t) (every? (fn [x] (fits? x (lat/selem t))) v)
    (:type t) (and (= (:type t) (.getName (class v)))
                   (or (not (record? v)) (every? (fn [[f ft]] (fits? (get v f) ft)) (lat/sfields t))))
    (lat/struct-type? t) (and (every? (fn [[f ft]] (fits? (get v f) ft)) (lat/sfields t))
                              (or (not (:closed t)) (every? (fn [f] (contains? (lat/sfields t) f)) (keys v))))
    :else true))

(defn- verdict-in
  "The inferred type of the analyzed form NODE, and the lines its :error diagnostics are
  on, by what UNIT knows. EXTRA joins the walk's env."
  [unit node extra]
  (let [diags (atom [])
        [t] (types/infer-body unit node {} (assoc extra :checking? true :diags diags))]
    [t (into #{} (keep (fn [d] (when (= :error (:level d)) (or (:line (:pos d)) 0)))) @diags)]))
(def ^:private unit (types/new-unit))
(defn verdict [node] (verdict-in unit node {}))
(defn- flagged-calls
  "The ids of the calls of FORM on LINES."
  [form lines]
  (let [order (vec (ids-in-order form))]
    (into #{} (keep (fn [line] (nth order (- line 2) nil))) lines)))
(defn problems
  "What is wrong with the claims [T LINES] about FORM, whose run answered OUT and whose
  optimized run OPT."
  [form [t lines] ids out opt]
  (let [flagged (flagged-calls form lines)]
    (cond-> []
      (and (= :ok (first out)) (not (fits? (nth out 1) t)))
      (conj (str "its value " (nth out 2) " is not of type " (pr-str t)))
      (some ids flagged)
      (conj (str "a call said to always throw returned: line " (pr-str (sort lines))))
      (and (= :ok (first out)) (not @printed-object?) (not= (nth out 2) (nth opt 2 :threw)))
      (conj (str "it answers " (nth out 2) ", and optimized " (nth opt 2 "throws"))))))
(defn problems-with-definitions
  "What is wrong with what PROGRAM (jolt.passes.types.defs program-unit), made of the
  analyzed NODES, says of the FORMS they are of, whose run answered OUT:
  [problems, how many calls it says always throw, the type of the last form]."
  [program forms nodes ids out]
  (let [verdicts (mapv (fn [node] (verdict-in program node {:report-only? true})) nodes)
        flagged (into #{} (mapcat (fn [form [_ lines]] (flagged-calls form lines)) forms verdicts))
        [t] (peek verdicts) wrong (filter ids flagged)]
    [(cond-> []
       (and (= :ok (first out)) (not (fits? (nth out 1) t)))
       (conj (str "its value " (nth out 2) " is not of type " (pr-str t)))
       (seq wrong)
       (conj (str "calls said to always throw returned: "
                  (str/join ", " (for [form forms id (filter (set wrong) (ids-in-order form))]
                                   (first (str/split-lines (str/replace (pr-str (first (filter (fn [x] (and (seq? x) (= 'CALL (first x)) (= id (second x))))
                                                                                               (tree-seq coll? seq form))))
                                                                        #"CALL \d+ " ""))))))))
     (count flagged) t]))
