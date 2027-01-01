(ns jolt.backend-scheme.interop
  "Host method calls — .m on a target and its args — for the Scheme back end: the direct
  forms for a receiver proven a string, keyword or string builder, the
  per-site caches for field reads and small calls, and the generic
  record-method-dispatch fallback."
  (:require [clojure.string :as str]
            [jolt.backend-scheme.names :refer [chez-str-lit]]
            [jolt.backend-scheme.session :refer [expression-text? fresh-label target var-cache? with-operands]]
            [jolt.backend-scheme.hoist :refer [*const-pool* hoist-const-per-site]]))

;; Host interop methods with a Chez RT shim (rt.ss jolt-host-call). A `.method`
;; call on any other method routes to record-method-dispatch (a reify/record
;; protocol method).
(def ^:private supported-host-methods #{"isDirectory" "listFiles"})

;; Direct emission for (.m target arg*) whose target the compiler takes for a string
;; (:target-type :str, stamped by the analyzer from a ^String hint or a string
;; literal); hinted-receiver-emit tests a hint. Emits the jolt-string-method arm's body inline — no
;; record-method-dispatch arm walk, no jolt-vector rest-args allocation
;; (~65-150ns/call on the honeysql interop path). Fixed arities only; any other
;; method or arity falls back to the generic dispatch (identical result).
;; Chez-only: these natives live in java/natives-str.ss, which the Gambit boot
;; excludes — a :gambit target keeps the generic path (checked at the emit site).
;; One deliberate edge divergence: a nil/non-string prefix on startsWith/endsWith
;; routes to str-starts-with?/str-ends-with?, which throw the JVM's NPE/CCE
;; instead of the generic arm's Scheme type error.
;;
;; The table maps method -> argument count -> a fn of the emitted target and
;; arguments. Each argument is spliced exactly once (they are raw expressions
;; here, not temporaries: a second splice would evaluate the argument twice).
;; The jolt-str-* natives (java/natives-str.ss) are the SAME procedures the
;; generic jolt-string-method arm calls, so the hinted and unhinted paths cannot
;; drift.
(def ^:private string-direct-forms
  {"length"              {0 (fn [t] (str "(string-length " t ")"))}
   "toString"            {0 (fn [t] t)}
   "isEmpty"             {0 (fn [t] (str "(fx=? (string-length " t ") 0)"))}
   "toUpperCase"         {0 (fn [t] (str "(string-upcase " t ")"))
                          1 (fn [t a] (str "(jolt-str-upcase-in " t " " a ")"))}
   "toLowerCase"         {0 (fn [t] (str "(string-downcase " t ")"))
                          1 (fn [t a] (str "(jolt-str-downcase-in " t " " a ")"))}
   "trim"                {0 (fn [t] (str "(str-trim " t ")"))}
   "hashCode"            {0 (fn [t] (str "(java-string-hash " t ")"))}
   "charAt"              {1 (fn [t a] (str "(jolt-char-at/i " t " " a ")"))}
   ;; a literal target becomes a case over its characters (rt.ss str-index-of-any/i)
   "indexOf"             {1 (fn [t a] (str "(str-index-of-any/i " t " " a ")"))
                          2 (fn [t a from] (str "(str-index-of-any " t " " a " (jolt->idx " from "))"))}
   "startsWith"          {1 (fn [t a] (str "(str-starts-with? " t " " a ")"))}
   "endsWith"            {1 (fn [t a] (str "(str-ends-with? " t " " a ")"))}
   "contains"            {1 (fn [t a] (str "(fx>=? (str-index-of " t " (str-needle " a ") 0) 0)"))}
   "concat"              {1 (fn [t a] (str "(string-append " t " " a ")"))}
   "substring"           {1 (fn [t a] (str "(jolt-str-substring-from " t " " a ")"))
                          2 (fn [t a b] (str "(jolt-substr " t " (jolt->idx " a ") (jolt->idx " b "))"))}
   "replace"             {2 (fn [t a b] (str "(str-replace-literal " t " (str-needle " a ") (str-needle " b "))"))}
   "equals"              {1 (fn [t a] (str "(jolt-str-equals? " t " " a ")"))}
   "equalsIgnoreCase"    {1 (fn [t a] (str "(jolt-str-equals-ci? " t " " a ")"))}
   "compareTo"           {1 (fn [t a] (str "(jolt-str-compare " t " " a ")"))}
   "compareToIgnoreCase" {1 (fn [t a] (str "(jolt-str-compare-ci " t " " a ")"))}
   "isBlank"             {0 (fn [t] (str "(jolt-str-blank? " t ")"))}
   "repeat"              {1 (fn [t a] (str "(jolt-str-repeat " t " " a ")"))}
   "codePointAt"         {1 (fn [t a] (str "(jolt-str-code-point-at " t " " a ")"))}
   "lastIndexOf"         {1 (fn [t a] (str "(jolt-str-last-index-of " t " " a ")"))}
   "strip"               {0 (fn [t] (str "(jolt-str-strip " t " #t #t)"))}
   "stripLeading"        {0 (fn [t] (str "(jolt-str-strip " t " #t #f)"))}
   "stripTrailing"       {0 (fn [t] (str "(jolt-str-strip " t " #f #t)"))}
   "toCharArray"         {0 (fn [t] (str "(jolt-str-to-char-array " t ")"))}
   "getBytes"            {0 (fn [t] (str "(jolt-str-get-bytes " t " \"utf-8\")"))
                          1 (fn [t a] (str "(jolt-str-get-bytes " t " " a ")"))}
   "matches"             {1 (fn [t a] (str "(jolt-str-matches? " t " " a ")"))}
   "replaceAll"          {2 (fn [t a b] (str "(jolt-str-replace-all " t " " a " " b ")"))}
   "replaceFirst"        {2 (fn [t a b] (str "(jolt-str-replace-first " t " " a " " b ")"))}
   "split"               {1 (fn [t a] (str "(jolt-str-split " t " " a " 0)"))
                          2 (fn [t a b] (str "(jolt-str-split " t " " a " " b ")"))}
   "subSequence"         {2 (fn [t a b] (str "(jolt-str-sub-sequence " t " " a " " b ")"))}
   "intern"              {0 (fn [t] (str "(jolt-str-intern " t ")"))}
   "regionMatches"       {4 (fn [t a b c d] (str "(jolt-str-region-matches4 " t " " a " " b " " c " " d ")"))
                          5 (fn [t a b c d e] (str "(jolt-str-region-matches5 " t " " a " " b " " c " " d " " e ")"))}})

;; The String methods with no form above, by argument count: the generic arm, reached
;; without a look at what the receiver is.
(def ^:private string-named-methods
  {"chars" #{0} "codePoints" #{0} "lines" #{0}
   "startsWith" #{2} "lastIndexOf" #{2} "formatted" #{1} "contentEquals" #{1}
   "codePointBefore" #{1} "codePointCount" #{2} "offsetByCodePoints" #{2} "getChars" #{4}})
(defn- string-named-emit [m t args]
  (when (contains? (get string-named-methods m) (count args))
    (str "(jolt-string-method " (chez-str-lit m) " " t " (list " (str/join " " args) "))")))

;; The emitted form for method m applied to target t and the emitted args, from
;; one of the tables above; nil when the table has no form for that arity.
(defn- direct-form [table m t args]
  (when-let [emit-form (get (get table m) (count args))]
    (apply emit-form t args)))

(defn- string-direct-emit [m t args]
  (direct-form string-direct-forms m t args))

;; Direct emission for (.m target …) whose target the compiler takes for a keyword
;; (:target-type :kw, from a ^clojure.lang.Keyword hint or a keyword literal).
;; Mirrors the keyword arm of record-method-dispatch (records-dispatch.ss)
;; method-for-method, body-for-body — no dispatch walk, no rest-args vector.
;; Chez-only, guarded at the emit site like the string path.
;;
;; `t` is spliced MORE THAN ONCE by sym, toString and hashCode: it is an identifier or
;; a constant (hinted-receiver-emit binds anything else).
;;
;; honeysql's kw->sym is the shape that motivated this, and jolt reaches it:
;; honeysql orders its conditional #?(:bb … :clj (.sym ^Keyword k)) with :bb
;; first at all three of its .sym sites, and jolt stopped matching :bb in #893.
;; Also fires for code that writes .sym unconditionally or puts :clj first.
(def ^:private keyword-direct-forms
  {"sym"          {0 (fn [t] (str "(jolt-symbol (keyword-t-ns " t ") (keyword-t-name " t "))"))}
   "getName"      {0 (fn [t] (str "(keyword-t-name " t ")"))}
   "getNamespace" {0 (fn [t] (str "(or (keyword-t-ns " t ") jolt-nil)"))}
   "toString"     {0 (fn [t] (str "(string-append \":\" (if (keyword-t-ns " t ") (string-append (keyword-t-ns " t ") \"/\") \"\") (keyword-t-name " t "))"))}
   "hashCode"     {0 (fn [t] (str "(jolt-s32 (+ (java-symbol-hash (keyword-t-name " t ") (keyword-t-ns " t ")) #x9e3779b9))"))}
   "equals"       {1 (fn [t a] (str "(eq? " t " " a ")"))}})

(defn- keyword-direct-emit [m t args]
  (direct-form keyword-direct-forms m t args))

;; Direct emission for (.m target …) whose target the compiler takes for a
;; StringBuilder (:target-type :sb — a ^StringBuilder tag or a local bound to
;; (StringBuilder.)). This is the most expensive interop shape
;; jolt had: a jhost method call hashes the tag STRING to find the method table,
;; hashes the method name to find the handler, converts the jolt-vector of rest
;; args back to a list for `apply`, and hands them to a shim lambda that takes a
;; further rest list — 270 ns for a 0-arg method and 500 ns for (.append sb "a"),
;; where sb-append! itself is three vector-set!s.
;;
;; Bodies match host-static-methods.ss's own accessors exactly, so a mixed program
;; that reaches the generic path for an untyped target sees identical behavior. In
;; particular append RETURNS THE BUILDER (the JVM's fluent contract, which is what
;; makes (-> sb (.append a) (.append b)) work), so `t` is spliced twice, as in the
;; keyword table.
;;
;; append's 3-arg (x, start, end) form and setLength/insert/delete are left to the
;; generic path: they are not hot and the range checks are worth more than the
;; nanoseconds.
;;
;; The 1-arg body renders its argument with the converter the table's own append rows
;; call: by name sb-piece, which takes a char[] for its characters, and for a call
;; resolved to one overload (ENTRY) that one's.
;; LOCKED? is a StringBuffer (:sbuf): the same forms over the primitives that take
;; the buffer's monitor, since the JDK's StringBuffer methods are synchronized.
(def ^:private sb-pieces {"append(Object)" "sb-object-piece" "append([C)" "sb-chars-piece"})
(defn- sb-direct-emit [m entry argc t args locked?]
  (let [a0 (first args)
        [app st len ch] (if locked?
                          ["sb-append*!" "sb-str*" "sb-length*" "sb-char-at*"]
                          ["sb-append!" "sb-str" "sb-length/i" "sb-char-at"])]
    (cond
      (= m "append")    (when (= argc 1)
                          (str "(begin (" app " " t " (" (get sb-pieces entry "sb-piece") " " a0 ")) " t ")"))
      (= m "toString")  (when (= argc 0) (str "(" st " " t ")"))
      (= m "length")    (when (= argc 0) (str "(->num (" len " " t "))"))
      (= m "isEmpty")   (when (= argc 0) (str "(fx=? (" len " " t ") 0)"))
      (= m "charAt")    (when (= argc 1) (str "(" ch " " t " " a0 ")"))
      :else nil)))

;; (.method target arg*) as a Scheme form. A node carrying :sited-target /
;; :sited-args (the tail-site emission in emit*) uses those already-bound temps
;; instead of emitting the receiver and args itself.
;; A call on an unproven receiver with up to three arguments and a plain name
;; goes through a per-site cache (host-static.ss jolt-host-site-callN): a host
;; object's method is then one tag test away, with no argument vector, and any
;; other receiver takes record-method-dispatch as before. Needs the def's
;; constant pool for the site's box, as the field-read site does.
(defn- host-site-emit [t m args]
  (when (and (<= (count args) 3) (not (str/starts-with? m "-"))
             *const-pool* (var-cache?))
    (str "(jolt-host-site-call" (count args) " " (hoist-const-per-site "(jolt-host-site-make)")
         " " t " " (chez-str-lit m)
         (apply str (map #(str " " %) args)) ")")))

;; The generic path: the receiver's own record or reify method.
(defn- method-dispatch-emit [t m args]
  (str "(record-method-dispatch " t " " (chez-str-lit m)
       " (jolt-vector" (if (empty? args) "" (str " " (str/join " " args))) "))"))
;; What a :target-type stands for: the test of a value, the class, and the direct form
;; of a method of it (m, the overload the call resolved to or nil, receiver, args), or
;; nil. The builders' primitives test the record themselves, so there the call only asks
;; for nil.
(def ^:private direct-receivers
  {:str ["string?" "java.lang.String"
         (fn [m _ t args] (or (string-direct-emit m t args) (string-named-emit m t args)))]
   :kw ["keyword-t?" "clojure.lang.Keyword" (fn [m _ t args] (keyword-direct-emit m t args))]
   :sb ["jolt-some?" "java.lang.StringBuilder" (fn [m entry t args] (sb-direct-emit m entry (count args) t args false))]
   :sbuf ["jolt-some?" "java.lang.StringBuffer" (fn [m entry t args] (sb-direct-emit m entry (count args) t args true))]})
;; The methods in those forms that a class or interface above declares, with the test a
;; receiver of the direct form passes: the JVM casts to the declarer, so a value the hint
;; is wrong about has the method too, by name.
(def ^:private inherited-direct
  {[:kw "equals"] ["java.lang.Object" "keyword-t?"]
   [:sb "isEmpty"] ["java.lang.CharSequence" "jhost?"]
   [:sbuf "isEmpty"] ["java.lang.CharSequence" "jhost?"]})
;; EMIT of the emitted operands ES, each an identifier or a constant: one that is not is
;; bound to a name first, in order. PREFIX i names the i-th.
(defn- with-simple-operands [prefix es emit]
  (let [bs (vec (map-indexed (fn [i e]
                               (if (or (expression-text? e) (str/starts-with? e "\""))
                                 [(fresh-label (prefix i)) e]
                                 [e nil]))
                             es))
        binds (str/join " " (keep (fn [[l e]] (when e (str "(" l " " e ")"))) bs))]
    (when-let [call (emit (mapv first bs))]
      (if (= "" binds) call (str "(let* (" binds ") " call ")")))))
;; The checked call of the direct FORM of M, on an operand receiver TT and operands AS.
(defn- hinted-call-emit [node m [ok? cls form] tt as]
  (when-let [f (form m (:entry node) tt as)]
    (let [local (if (= :local (:op (:target node))) (:name (:target node)) "target")
          [ok? cls f] (if-let [[declarer direct?] (get inherited-direct [(:target-type node) m])]
                        ["jolt-some?" declarer
                         (str "(if (" direct? " " tt ") " f " " (method-dispatch-emit tt m as) ")")]
                        [ok? cls f])]
      (str "(jolt-hinted-call/i " ok? " " tt " " cls " " m " " (chez-str-lit local)
           " (" (str/join " " as) ") " f ")"))))
;; The direct form of a call whose receiver has a :target-type, or nil. A literal is
;; what it is. Any other receiver may be nil, or no more than a hint says it is, and is
;; tested once it and the arguments are evaluated (rt.ss jolt-hinted-call/i).
(defn- hinted-receiver-emit [node m t args]
  (when-let [[_ _ form :as receiver] (get direct-receivers (:target-type node))]
    (if (= :const (:op (:target node)))
      (form m (:entry node) t args)
      (with-simple-operands (fn [i] (if (zero? i) "_ht$" "_ha$")) (into [t] args)
        (fn [[tt & as]] (hinted-call-emit node m receiver tt (vec as)))))))

;; A call resolved to the overload ENTRY of M, a row of the receiver's own
;; (host-static.ss host-overload-name), of one to four arguments. Outside a
;; def's pool there is nowhere to keep a site, so the call makes its own.
(defn- overload-site-emit [t m entry args]
  (let [site "(jolt-host-site-make)"]
    (str "(jolt-host-overload-site-call" (count args) " "
         (if (and *const-pool* (var-cache?)) (hoist-const-per-site site) site)
         " " t " " (chez-str-lit entry) " " (chez-str-lit m)
         (apply str (map #(str " " %) args)) ")")))
;; ...and one the analyzer cannot tell the overload of (:int-entry): that row for
;; an integer, the method by name for anything else.
(defn- int-overload-emit [t m entry a]
  (let [tt (fresh-label "_ht$")
        x (fresh-label "_ha$")]
    (str "(let* ((" tt " " t ") (" x " " a ")) (if (fixnum? " x ") "
         (overload-site-emit tt m entry [x]) " "
         (or (host-site-emit tt m [x]) (method-dispatch-emit tt m [x])) "))")))

;; An UNPROVEN receiver whose method has a string or keyword
;; direct form: test the receiver's type at the site and take
;; that form, with the generic dispatch as the slow arm — the
;; same open-code-the-fast-case shape the bit ops use. Strings
;; and keywords are what library code calls .length/.charAt/
;; .getName on without a hint, and the generic walk cost
;; 60-135 ns per call against 3-11 for the direct form. The
;; receiver and args are bound once, in order, so nothing is
;; evaluated twice and the direct forms may splice `t` freely.
;; A receiver of any other type behaves exactly as before.
(defn- unproven-receiver-emit [node m t args]
  (let [tt (fresh-label "_ht$")
        as (mapv (fn [_] (fresh-label "_ha$")) args)
        sd (string-direct-emit m tt as)
        kd (keyword-direct-emit m tt as)
        generic (or (host-site-emit tt m as) (method-dispatch-emit tt m as))]
    (if (or sd kd)
      (with-operands node (str "(" tt " " t ")" (apply str (map (fn [a e] (str " (" a " " e ")")) as args)))
        (str "(cond"
             (when sd (str " ((string? " tt ") " sd ")"))
             (when kd (str " ((keyword-t? " tt ") " kd ")"))
             " (else " generic "))"))
      (or (host-site-emit t m args) (method-dispatch-emit t m args)))))

;; A resolved call's argument casts. The JVM compiles a call whose receiver class
;; it knows against one method's parameters, casting each argument there, so a
;; wrong argument fails with the checkcast's message (or the unboxing's, for a
;; primitive parameter); an unresolved call reaches the method through the
;; Reflector, which casts differently. The analyzer puts the chosen method's
;; parameter classes on the node (:arg-casts, from the runtime's signature table,
;; records-interop.ss), so the method's own check is only ever reached by a call
;; nobody resolved and is the Reflector's. A parameter of a class with a
;; one-test predicate tests inline and calls the helper only to fail; nil
;; passes, as it does a checkcast. An int or long parameter unboxes; another
;; primitive is left to the method. Both targets: the helpers are in the runtime
;; file the two hosts share.
(def ^:private checkcast-preds
  {"java.lang.String" "string?" "java.lang.Long" "fixnum?" "java.lang.Double" "flonum?"
   "java.math.BigDecimal" "jbigdec?"})
(def ^:private unbox-entries {"int" "jolt-unbox-int" "long" "jolt-unbox-long" "char" "jolt-unbox-char"})
(defn- checkcast-emit [cls e]
  (let [lit (chez-str-lit cls)]
    (if-let [p (get checkcast-preds cls)]
      (let [v (fresh-label "_cc$")]
        (str "(let ((" v " " e ")) (if (" p " " v ") " v " (jolt-checkcast " lit " " v ")))"))
      (str "(jolt-checkcast " lit " " e ")"))))
(def ^:private array-kinds
  {"[B" "byte" "[I" "int" "[J" "long" "[D" "double" "[F" "float" "[C" "char" "[S" "short" "[Z" "boolean"
   "[Ljava.lang.Object;" "object"})
(defn- arg-cast-emit [p a]
  (cond (or (nil? p) (= p "java.lang.Object")) a
        (get array-kinds p) (str "(jolt-checkcast-kind '" (get array-kinds p) " " (chez-str-lit p) " " a ")")
        (or (str/includes? p ".") (str/starts-with? p "[")) (checkcast-emit p a)
        ;; an int or long literal in range is already the unboxed value
        (and (#{"int" "long"} p) (re-matches #"-?[0-9]{1,9}" a)) a
        (get unbox-entries p) (str "(" (get unbox-entries p) " " a ")")
        ;; a double unboxes inline when it already is one
        (= p "double") (let [v (fresh-label "_ud$")]
                         (str "(let ((" v " " a ")) (if (flonum? " v ") " v " (jolt-unbox-double " v ")))"))
        :else a))
(defn- cast-args [node args]
  (let [ps (:arg-casts node)]
    (if (and (seq ps) (= (count ps) (count args)))
      (mapv arg-cast-emit ps args)
      args)))
;; The call K builds over the receiver T (nil for a static call) and ARGS, with
;; the arguments cast. The JVM casts them left to right after evaluating the
;; receiver, so with two or more casts, which one fails first is fixed by binding
;; the receiver and the cast arguments in order rather than leaving them to
;; operand order. A node marked :order? (its operands' effects are observable)
;; is bound in order the same way, with or without casts.
(defn cast-call [node t args k]
  (let [cs (cast-args node args)]
    (if (and (not (:order? node)) (< (count (filter true? (map not= cs args))) 2))
      (k t cs)
      (let [tt (when t (fresh-label "_ct$"))
            as (mapv (fn [_] (fresh-label "_ca$")) cs)]
        (with-operands node (str (when t (str "(" tt " " t ")"))
                                 (apply str (map (fn [a e] (str " (" a " " e ")")) as cs)))
          (k tt as))))))

;; EMIT lowers the receiver and arguments when the node does not carry them
;; already bound (the back end's own emit: this namespace sits below it).
(declare host-call-emit*)
(defn host-call-emit [emit node]
  (let [m (:method node)
        chez? (not= :gambit (target))
        t (or (:sited-target node) (emit (:target node)))
        args (or (:sited-args node) (map emit (:args node)))]
    (cast-call node t args (fn [t args] (host-call-emit* node m chez? t args)))))
(defn- host-call-emit* [node m chez? t args]
  (let [direct (when chez? (hinted-receiver-emit node m t args))]
    (cond
      direct direct
      ;; the Gambit host has neither the lists nor the arrays these rows are about
      (and chez? (:entry node)) (overload-site-emit t m (:entry node) args)
      (and chez? (:int-entry node)) (int-overload-emit t m (:int-entry node) (first args))
      (supported-host-methods m)
      (str "(jolt-host-call " (chez-str-lit m) " " t
           (if (empty? args) "" (str " " (str/join " " args))) ")")
      ;; (.-name x): a field read. The site caches the record type it last read
      ;; and that type's slot (records-dispatch.ss jrec-field-site-ref); any
      ;; other receiver takes record-method-dispatch as below.
      (and chez? (empty? args) (str/starts-with? m "-") (> (count m) 1)
           *const-pool* (var-cache?))
      (str "(jrec-field-site-ref/i " (hoist-const-per-site "(jrec-field-site-make)") " "
           t " " (chez-str-lit m) ")")
      chez? (unproven-receiver-emit node m t args)
      :else (method-dispatch-emit t m args))))


