(ns jolt.passes.types.check
  "Success-type checking (RFC 0006): a call with an argument that can be none of the
  kinds its position takes (jolt.passes.types.signatures) is certain to throw. The
  diagnostics such a call gets, and the registry of user fn signatures. Pure over
  inferred types plus the run's `env` cells, with no inference, so the inferencer
  (jolt.passes.types) and these rules can't perturb each other. The inferencer calls
  these during its walk; the infer-coupled user call probes (re-inference) stay in
  the inferencer."
  (:require [clojure.string :as str]
            [jolt.passes.outcomes :refer [taken-by]]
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
;;   :lint   not a mistake at all, only advice (a dead type hint, or a call a macro
;;           made, see level-at), printed only under JOLT_CHECK.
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

;; A proven violation inside a catching try is someone testing for the throw. A macro can
;; ask at run time what it was handed, and call a fn of its choosing on the rest: one that
;; logs an exception or a format string makes (if (instance? Throwable x) (format 42)
;; (format x 42)) of a call that is right when x is a string. So a call a macro made
;; (:by-macro, analyzer made-from), in an arm of an `if` it made of the same form and that
;; nothing settles (:chosen-by, jolt.passes.types infer-if), is no mistake of the program.
(defn- level-at [level env node]
  (let [made (get node :by-macro)]
    (cond (and made (= made (get env :chosen-by))) :lint
          (and (= :error level) (get env :caught?)) :warn
          :else level)))
(defn emit-diag!
  "Conj the diagnostic M, of LEVEL but for where its call NODE stands (level-at), into
  env's diags cell."
  [env level node m]
  (let [made (get node :by-macro)]
    (swap! (get env :diags) conj
           (assoc m :level (level-at level env node)
                    :pos (or (get node :pos) (when (map? made) made))))))

(defn- nan-beside? [sig i args arg-types]
  (and (get sig :nan?)
       (boolean (some (fn [j] (and (not= j i) (maybe-nan? (nth args j) (nth arg-types j))))
                      (range (count args))))))

;; Does a value of type T have to be of a kind that is not in mask TAKES? One of no
;; kind at all belongs to code that never answers.
(defn outside? [t takes]
  (let [ks (kinds-of t)] (not (or (k/overlap? ks takes) (zero? ks)))))

(defn- fn-name [fnode]
  (let [n (get fnode :ns) nm (get fnode :name)]
    (if (or (nil? n) (= "clojure.core" n)) nm (str n "/" nm))))

;; What a local's type comes from, when that is an earlier call it was handed to, which
;; can be some way from the one at fault.
(defn- whence [node tenv]
  (when-let [[fnode pos] (when (= :local (get node :op)) (taken-by tenv (get node :name)))]
    (when-let [line (get pos :line)]
      (str " (line " line (if fnode (str " passes it to `" (fn-name fnode) "`)") " calls it)")))))

(defn- finding
  "What is wrong with argument I of the call C, given the DOMAIN of its position: [level,
  the type at fault, what to say of the argument], or nil."
  [{:keys [sig args]} domain arg-types i tenv]
  (let [t (nth arg-types i) dt (decl-of t) takes (get domain :kinds)]
    (cond
      (outside? t takes)
      (let [is (str " is " (type-name t) (whence (nth args i) tenv) ", so this ")]
        (cond
          (nan-beside? sig i args arg-types)
          [:warn t (str is "throws unless another argument is NaN")]
          (get domain :unless)
          [:warn t (str is "call throws unless " (get domain :unless) " is extended to it")]
          :else [:error t (str is "call always throws")]))
      (and dt (outside? dt takes))
      [:warn dt (str " is hinted as " (type-name dt) "; if the hint is right this call always throws")]
      :else nil)))

(defn check-invoke
  "Conj a leveled diagnostic (see levels above) into env's diags cell for each argument
  of the call C that is of no kind its position takes. C is {:sig :fnode :args :node}:
  the signature of the library fn, the node naming it, its arguments and the call.
  ARG-TYPES is the vector of inferred argument types, and TENV what is known of the
  locals there."
  [{:keys [sig fnode args node] :as c} arg-types tenv env]
  (let [n (count args)]
    (loop [i 0]
      (when (< i n)
        (let [domain (domain-at sig i n)
              [level t is :as found] (when domain (finding c domain arg-types i tenv))]
          (when found
            (emit-diag! env level node
                        {:op (get fnode :name) :argpos i :type (type-name t)
                         :msg (str "`" (fn-name fnode) "` requires " (get domain :need) ", but "
                                   (arg-phrase i (nth args i)) is)})))
        (recur (inc i))))))

(defn check-callee
  "The call C of a value proven not to be a function: :error (or :warn when caught)."
  [{:keys [fnode node]} callee-t tenv env]
  (when (outside? callee-t (get callable :kinds))
    (emit-diag! env :error node
                {:op :call :type (type-name callee-t)
                 :msg (str "cannot call " (type-name callee-t)
                           (let [d (arg-desc fnode)] (if d (str " " d) "")) (whence fnode tenv)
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
