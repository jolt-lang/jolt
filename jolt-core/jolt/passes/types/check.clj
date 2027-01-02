(ns jolt.passes.types.check
  "Success-type checking (RFC 0006): a call with an argument that can be none of the
  kinds its position takes (jolt.passes.types.signatures), or with more or fewer of them
  than any arity of the fn takes, is certain to throw. The diagnostics such a call gets.
  Pure over inferred types plus the run's `env` cells, with no inference, so the
  inferencer (jolt.passes.types), which calls these during its walk, and these rules
  can't perturb each other."
  (:require [clojure.string :as str]
            [jolt.analyzer.diagnostics :refer [diagnostic-data]]
            [jolt.ir :refer [written-at]]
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
(defn- lacking
  "Kinds M by the few it lacks, or nil when those are not so few."
  [m]
  (let [has (count (k/parts m)) lacks (mapv kind-names (k/parts (k/without k/all m)))]
    (case (count lacks)
      1 (when (< 1 has) (str "not " (first lacks)))
      2 (when (< 2 has) (str "neither " (listed "nor" lacks)))
      nil)))
(defn- kinds-name
  "Kinds M as a person names them."
  [m]
  (cond (= m k/all) "anything"
        (lacking m) (lacking m)
        :else (listed "or" (mapv kind-names (k/parts m)))))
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
;;           compile fails. No hint and nothing a caller is assumed to pass
;;           feeds an :error. Nor does what a var holds, but for the check of a
;;           whole program, which has all its definitions
;;           (jolt.passes.types.defs): a form checked by itself takes each var
;;           to hold anything.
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

(defn- fn-name [fnode]
  (let [n (get fnode :ns) nm (get fnode :name)]
    (if (or (nil? n) (= "clojure.core" n)) nm (str n "/" nm))))

(defn- arg-desc
  "The argument as written, for a message: the name of a local or a var, or a literal,
  else nil. A literal its own kind names (nil, true) is left out."
  [node]
  (case (get node :op)
    (:local :var) (str "`" (fn-name node) "`")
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
  (swap! (get env :diags) conj (assoc m :level (level-at level env node) :pos (written-at node))))

(defn- nan-beside? [sig i args arg-types]
  (and (get sig :nan?)
       (boolean (some (fn [j] (and (not= j i) (maybe-nan? (nth args j) (nth arg-types j))))
                      (range (count args))))))

;; --- domains ------------------------------------------------------------------
;; What a fn of the program takes for a param is a domain too. It comes from what the body
;; does with it (jolt.passes.outcomes fact->domain), so it has no :need, but
;;   :says   the kinds of value it was of once a call has answered
;;   :by     the call in the body that refuses what is not in :kinds
;; and one of a protocol method, which is for values of the types that implement it
;; (jolt.passes.types.defs), has
;;   :types  [mask tags]: the kinds any value of which does, and the records and deftypes
;;           whose own do, by tag, the other kinds of :kinds being theirs
(defn outside?
  "Does a value of type T have to be one that DOMAIN has not? One of no kind at all belongs
  to code that never answers."
  [t {:keys [kinds types]}]
  (let [ks (kinds-of t)]
    (cond (zero? ks) false
          (not (k/overlap? ks kinds)) true
          (nil? types) false
          :else (let [[others tags] types tag (get (strip-nilable t) :type)]
                  (and (some? tag) (not (contains? tags tag)) (not (k/overlap? ks others)))))))

(defn- need-of
  "What DOMAIN asks for, for a message: what the call it comes from asks, where the body
  adds nothing to that."
  [{:keys [need says by]}]
  (let [from (nth by 2 nil)]
    (cond (some? need) need
          (and from (= says (get from :says (get from :kinds)))) (need-of from)
          (lacking says) (str "a value that is " (lacking says))
          :else (kinds-name says))))

(defn- reason
  "Why a value has to be of some kind, by the BY of the fact that says so, in parentheses and
  seen from a call at POS, or nil. What a BY names is the fn that took it, or the method it
  was the target of, {:op :host-call}, or a hint: {:op :hint} on a param and {:op :field} on
  a record's field."
  [[what at] pos]
  (let [line (get at :line) file (get at :file)
        why (case (get what :op)
              :hint (str "it is hinted ^" (get what :name))
              :field (str "the field `" (get what :name) "` is ^" (get what :hint))
              (when line
                (str (if (and file (not= file (get pos :file))) (str file ":") "line ") line
                     (case (get what :op)
                       nil " calls it"
                       :host-call (str " calls its `." (get what :method) "`")
                       (str " passes it to `" (fn-name what) "`")))))]
    (when why (str " (" why ")"))))

;; What a local's type comes from, when that is an earlier call it was handed to, which
;; can be some way from the one at fault.
(defn- whence [node at tenv]
  (when (= :local (get node :op)) (reason (taken-by tenv (get node :name)) (written-at at))))

(defn- finding
  "What is wrong with argument I of the call C, given the DOMAIN of its position: [level,
  the type at fault, what to say of the argument], or nil."
  [{:keys [sig args node]} domain arg-types i tenv]
  (let [t (nth arg-types i) dt (decl-of t)]
    (cond
      (outside? t domain)
      (let [is (str " is " (type-name t) (whence (nth args i) node tenv) ", so this ")]
        (cond
          (nan-beside? sig i args arg-types)
          [:warn t (str is "throws unless another argument is NaN")]
          (get domain :unless)
          [:warn t (str is "call throws unless " (get domain :unless) " is extended to it")]
          :else [:error t (str is "call always throws")]))
      (and dt (outside? dt domain))
      [:warn dt (str " is hinted as " (type-name dt) "; if the hint is right this call always throws")]
      :else nil)))

(defn- callee-name [fnode] (if-let [nm (fn-name fnode)] (str "`" nm "`") "this function"))
(defn check-invoke
  "Conj a leveled diagnostic (see levels above) into env's diags cell for each argument
  of the call C that its position does not take. C is {:sig :fnode :args :node}: the
  signature of the fn, or the :takes of one of the program's own, the node naming it, its
  arguments and the call. ARG-TYPES is the vector of inferred argument types, and TENV
  what is known of the locals there."
  [{:keys [sig fnode args node] :as c} arg-types tenv env]
  (let [n (count args)]
    (loop [i 0]
      (when (< i n)
        (let [domain (domain-at sig i n)
              [level t is :as found] (when (get domain :kinds) (finding c domain arg-types i tenv))]
          (when found
            (emit-diag! env level node
                        {:op (get fnode :name) :argpos i :type (type-name t)
                         :msg (str (callee-name fnode) " requires " (need-of domain)
                                   (reason (get domain :by) (written-at node)) ", but "
                                   (arg-phrase i (nth args i)) is)})))
        (recur (inc i))))))

(defn- counts-name
  "How many arguments a fn of ARITIES takes, for a message. One with :unsaid is there for
  the compiler's use."
  [arities]
  (let [arities (remove :unsaid arities)
        takes (fn [more? as] (map (fn [a] (count (get a :params))) (filter (fn [a] (= more? (some? (get a :rest)))) as)))
        least (first (takes true arities))]
    (listed "or" (concat (map str (sort (remove (fn [n] (and least (>= n least))) (takes false arities))))
                         (when least [(str "at least " least)])))))
(defn check-arity
  "The call C, {:fnode :args :node}, of a fn with ARITIES, none of which takes so many
  arguments."
  [{:keys [fnode args node]} arities env]
  (emit-diag! env :error node
              {:op (get fnode :name) :type :arity
               :msg (str "wrong number of args (" (count args) ") passed to " (callee-name fnode)
                         ", which takes " (counts-name arities) ", so this call always throws")}))

(defn check-callee
  "The call C of a value proven not to be a function: :error (or :warn when caught)."
  [{:keys [fnode node]} callee-t tenv env]
  (when (outside? callee-t callable)
    (emit-diag! env :error node
                {:op :call :type (type-name callee-t)
                 :msg (str "cannot call " (type-name callee-t)
                           (let [d (arg-desc fnode)] (if d (str " " d) "")) (whence fnode node tenv)
                           " as a function, so this call always throws")})))
;; The libc functions C declares with an ellipsis that programs bind most, by how many
;; named arguments come before it.
(def ^:private c-variadics
  {"ioctl" 2 "fcntl" 2 "open" 2 "openat" 3 "sem_open" 2 "semctl" 3 "prctl" 1 "syscall" 1
   "printf" 1 "fprintf" 2 "dprintf" 2 "sprintf" 2 "snprintf" 3 "asprintf" 2 "syslog" 2
   "scanf" 1 "fscanf" 2 "sscanf" 2 "execl" 2 "execlp" 2 "execle" 2})
(defn- variadic-marker-index [argtypes]
  (let [n (count argtypes)]
    (loop [i 0]
      (when (< i n)
        (let [t (nth argtypes i)]
          (if (or (= t "&") (= t "varargs"))
            i
            (recur (inc i))))))))

(defn- c-binding-msg [csym named argtypes]
  (let [passed (count argtypes)
        vi (variadic-marker-index argtypes)
        noun (if (= 1 named) " argument" " arguments")
        after (if (= 1 named) "" (str " " named))]
    (cond
      (and (nil? vi) (< named passed))
      (str "C's `" csym "` is variadic after " named noun
           ", but this binding passes " passed
           " with no :& after the first" after
           ", so on Apple arm64 C reads the rest from the wrong place")
      (and (some? vi) (not= vi named))
      (str "C's `" csym "` is variadic after " named noun
           ", but this binding puts :& after " vi
           ", so on Apple arm64 C reads the arguments from the wrong place")
      :else nil)))

(defn check-c-binding
  "The C binding NODE, when it passes a variadic function more than its named arguments
  with no :& after them, or puts :& at the wrong argument count. It works where C passes
  both kinds alike, so it only warns."
  [node env]
  (let [csym (get node :csym)
        named (get c-variadics csym)]
    (when-let [msg (and named (c-binding-msg csym named (get node :argtypes)))]
      (emit-diag! env :warn node {:op csym :type :variadic :msg msg}))))

;; A check's :error diagnostics are a compile error. The first one is the
;; message and names the position; the rest are listed under it, so one compile
;; reports every call in the form that can never succeed.
(defn- pos-str [pos]
  (if (and pos (:line pos)) (str (:line pos) ":" (or (:column pos) "?") ": ") ""))

(defn raise-check-errors!
  "Throw the positioned :analyze/type-error for the :error-level entries of
  `diags` (a check-form result), if there are any; else nil."
  [diags]
  (let [errs (filterv (fn [d] (= :error (:level d))) diags)]
    (when (seq errs)
      (let [d (first errs)
            msg (apply str (:msg d)
                       (map (fn [e] (str "\n  also at " (pos-str (:pos e)) (:msg e))) (rest errs)))]
        (throw (ex-info msg (diagnostic-data :analyze/type-error (:pos d)
                                             {:jolt.error/errors
                                              (mapv (fn [e] (select-keys e [:op :argpos :type :msg :pos])) errs)})))))))
