(ns jolt.passes.types.check
  "Success-type checking (RFC 0006): a call with an argument that can be none of the
  kinds its position takes (jolt.passes.types.signatures) is certain to throw. The
  diagnostics such a call gets, and the registry of user fn signatures. Pure over
  inferred types plus the run's `env` cells, with no inference, so the inferencer
  (jolt.passes.types) and these rules can't perturb each other. The inferencer calls
  these during its walk; the infer-coupled user call probes (re-inference) stay in
  the inferencer."
  (:require [clojure.string :as str]
            [jolt.host :refer [var-redefined?]]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer [kinds-of nilable? strip-nilable decl-of]]
            [jolt.passes.types.signatures :refer [domain-at callable]]))

;; --- naming a type for a message -----------------------------------------------
(def ^:private kind-names
  {(k/mask :nil) "nil" (k/mask :false) "false" (k/mask :true) "true" k/bools "a boolean"
   (k/mask :double) "a double" (k/mask :number) "a number" k/numbers "a number"
   (k/mask :char) "a character" (k/mask :string) "a string" (k/mask :keyword) "a keyword"
   (k/mask :symbol) "a symbol" (k/mask :vector) "a vector" (k/mask :seq) "a seq"
   (k/mask :map) "a map" (k/mask :set) "a set" (k/mask :fn) "a function"
   (k/mask :record) "a record" (k/mask :object) "an object"})
(defn- listed [conjunction names]
  (if (next names)
    (str (str/join ", " (butlast names)) " " conjunction " " (last names))
    (first names)))
(defn- kinds-name
  "Kinds M as a person names them: by the ones it lacks when those are few."
  [m]
  (let [has (mapv kind-names (k/parts m)) lacks (mapv kind-names (k/parts (k/without k/all m)))]
    (cond (empty? lacks) "anything"
          (and (= 1 (count lacks)) (next has)) (str "not " (first lacks))
          (and (= 2 (count lacks)) (< 2 (count has))) (str "neither " (listed "nor" lacks))
          :else (listed "or" has))))
(def ^:private record-kind (k/mask :record))
(defn type-name
  "Render an inferred type for an error message."
  [t]
  (let [base (strip-nilable t) tag (get base :type)]
    (if tag
      (str (if (nilable? t) "nil or " "")
           (if (k/within? (kinds-of base) record-kind) "a record of type " "an instance of ") tag)
      (kinds-name (kinds-of t)))))

;; --- levels -------------------------------------------------------------------
;; Every diagnostic carries a :level, which is what the compiler does with it:
;;
;;   :error  the call can never succeed. Its argument is PROVEN (a literal, a
;;           value a proven op returned, a local a type test narrowed) to be of
;;           kinds the op throws on, so wherever it is reached it throws, and the
;;           compile fails. No hint, var root or caller assumption feeds an
;;           :error: the check runs on a fresh unit, where every var and user
;;           fn is :any.
;;   :warn   a likely mistake that can still have a valid runtime reason: the
;;           wrong type is only DECLARED (a ^String hint the value may not
;;           honour), a NaN operand would let min/max answer without throwing,
;;           a protocol the op goes through can be extended to the argument, or
;;           the call sits inside a try that catches what it throws (a thrown?
;;           assertion, a probe for the exception).
;;   :lint   not a mistake at all, only advice (a dead type hint), printed only
;;           under JOLT_CHECK.
;;
;; Each domain is checked against the runtime by `make rettype`: every call it
;; calls an :error has to throw on representative values.

(defn- arg-desc
  "The argument as written, for a message: a local's name or a literal, else nil. A
  literal its own kind names (nil, true) is left out."
  [node]
  (case (get node :op)
    :local (str "`" (get node :name) "`")
    :const (let [v (get node :val)]
             (when (or (string? v) (keyword? v) (number? v) (char? v)) (pr-str v)))
    nil))

(defn- arg-phrase [i node]
  (let [d (arg-desc node)]
    (str "argument " (inc i) (if d (str " (" d ")") ""))))

;; Could this argument be ##NaN? Only a number can, and a literal says which it is.
(defn- maybe-nan? [node t]
  (and (k/overlap? (kinds-of t) k/numbers)
       (not (and (= :const (get node :op)) (number? (get node :val))
                 (== (get node :val) (get node :val))))))

(defn- emit-diag! [env level m]
  (swap! (get env :diags) conj (assoc m :level level)))

;; A proven violation inside a catching try is someone testing for the throw.
(defn proven-level [env] (if (get env :caught?) :warn :error))

(defn- nan-beside? [sig i args arg-types]
  (and (get sig :nan?)
       (boolean (some (fn [j] (and (not= j i) (maybe-nan? (nth args j) (nth arg-types j))))
                      (range (count args))))))

;; Does a value of type T have to be of a kind that is not in mask TAKES? One of no
;; kind at all belongs to code that never answers.
(defn outside? [t takes]
  (let [ks (kinds-of t)] (not (or (k/overlap? ks takes) (zero? ks)))))

(defn- finding
  "What is wrong with argument I of a call of the fn SIG describes, given the DOMAIN of
  its position: [level, the type at fault, what to say of the argument], or nil."
  [sig domain args arg-types i env]
  (let [t (nth arg-types i) dt (decl-of t) takes (get domain :kinds)]
    (cond
      (outside? t takes)
      (let [is (str " is " (type-name t) ", so this ")]
        (cond
          (nan-beside? sig i args arg-types)
          [:warn t (str is "throws unless another argument is NaN")]
          (get domain :unless)
          [:warn t (str is "call throws unless " (get domain :unless) " is extended to it")]
          :else [(proven-level env) t (str is "call always throws")]))
      (and dt (outside? dt takes))
      [:warn dt (str " is hinted as " (type-name dt) "; if the hint is right this call always throws")]
      :else nil)))

(defn- fn-name [fnode]
  (let [n (get fnode :ns) nm (get fnode :name)] (if (= "clojure.core" n) nm (str n "/" nm))))

(defn check-invoke
  "Conj a leveled diagnostic (see levels above) into env's diags cell for each
  argument of a call of the library fn FNODE names, whose signature is SIG, that is of
  no kind its position takes. ARG-TYPES is the vector of inferred argument types; POS
  is the call form's source offset, carried into each diagnostic. A program that
  defines the fn anew takes what it likes."
  [sig fnode args arg-types pos env]
  (let [n (count args)]
    (loop [i 0]
      (when (< i n)
        (let [domain (domain-at sig i n)
              [level t is] (when domain (finding sig domain args arg-types i env))]
          (when (and level (not (var-redefined? nil (get fnode :ns) (get fnode :name))))
            (emit-diag! env level
                        {:op (get fnode :name) :argpos i :type (type-name t) :pos pos
                         :msg (str "`" (fn-name fnode) "` requires " (get domain :need) ", but "
                                   (arg-phrase i (nth args i)) is)})))
        (recur (inc i))))))

(defn check-callee
  "Calling a value proven not to be a function: :error (or :warn when caught)."
  [callee-node callee-t pos env]
  (when (outside? callee-t (get callable :kinds))
    (emit-diag! env (proven-level env)
                {:op :call :type (type-name callee-t) :pos pos
                 :msg (str "cannot call " (type-name callee-t)
                           (let [d (arg-desc callee-node)] (if d (str " " d) ""))
                           " as a function, so this call always throws")})))

(defn register-user-fn!
  "Record a (def name (fn [params] body)) — single fixed arity, not redefinable —
  for later user-fn call checking. Redefinable/dynamic and multi/variadic fns are
  skipped (their body is not a stable requirement)."
  [node env]
  (let [init (get node :init)
        m (get node :meta)
        redefable (and m (or (get m :redef) (get m :dynamic)))]
    (when (and (not redefable) (jolt.ir/single-fixed-arity-fn? init))
      (let [ar (first (get init :arities))]
        (swap! (get env :user-sigs) assoc
               (str (get node :ns) "/" (get node :name))
               {:name (get node :name)
                :params (get ar :params) :body (get ar :body)})))))
