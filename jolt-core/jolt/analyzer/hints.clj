(ns jolt.analyzer.hints
  "Type hints as the analyzer reads them: the JVM primitive-boolean typing a recur
  is checked against, the ^tag readers for bindings and params (struct, string,
  keyword, StringBuilder, numeric and array kinds), functional-interface
  adaptation of a hinted let binding, fn parameter-vector parsing, and the
  arglist return hint. Reads forms and analyzed nodes; never analyzes."
  (:require [jolt.host :refer [form-sym? form-sym-name form-sym-ns form-sym-meta
                               form-coll-meta form-list? form-vec? form-elements
                               record-type? record-ctor-key resolve-global
                               resolve-class-hint method-return-class
                               method-param-classes method-overload-entry
                               method-instance-overload-entry method-sig-registered?
                               method-call-class method-undecided? method-undecided-entry
                               field-read-prim field-read? final-field? deftype-var-class]]
            [jolt.analyzer.diagnostics :refer [analysis-error analysis-error-iae]]
            [jolt.analyzer.interop :refer [array-class-dims array-class-name]]
            [jolt.ir :refer [invoke const coerce-node host-static]]))

;; --- the JVM's primitive boolean loop locals --------------------------------
;; The reference compiler gives a loop local the JVM type of its init, and a local
;; whose init is a primitive boolean -- (nil? x), (= a b), (< a b), (zero? n),
;; (instance? C x), (boolean x) all inline to one -- rejects a recur argument that
;; is not also a primitive boolean: "recur arg for primitive local: x is not
;; matching primitive, had: java.lang.Boolean, needed: boolean" for a literal
;; false. (A long or double local is re-analyzed boxed instead; only these fail.)
;; jolt has no primitive locals and ran such a loop. It now refuses exactly where
;; the JVM certainly does: the local's init is one of those inlines, and the
;; argument is certainly not a primitive boolean -- a literal, or a call to a var
;; that does not inline to one, which the JVM always types as an Object. Anything
;; it cannot type the same way (a host call, a branch) is let through, so this
;; never refuses a loop the JVM compiles.
(def ^:private jvm-boolean-inlines
  {"nil?" 1 "zero?" 1 "pos?" 1 "neg?" 1 "boolean" 1
   "identical?" 2 "=" 2 "==" 2 "<" 2 "<=" 2 ">" 2 ">=" 2})
(defn jvm-boolean-prim? [node env]
  (case (:op node)
    :local (= :boolean (get (:jprims env) (:name node)))
    :invoke (let [f (:fn node)]
              (and (= :var (:op f)) (= "clojure.core" (str (:ns f)))
                   (let [nm (str (:name f)) n (count (:args node))]
                     (or (= n (get jvm-boolean-inlines nm))
                         ;; (instance? C x) with a class as written: an InstanceOfExpr
                         (and (= "instance-check" nm) (= 2 n)
                              (= :var (:op (first (:args node)))))))))
    false))
;; The JVM class of a literal, as a ConstantExpr types it; :null for nil.
(defn- const-jvm-class [v]
  (cond (nil? v) :null
        (boolean? v) "java.lang.Boolean"
        (int? v) "long"
        (double? v) "double"
        (string? v) "java.lang.String"
        (keyword? v) "clojure.lang.Keyword"
        (char? v) "java.lang.Character"
        :else nil))

;; The var a :var node names, or nil. What is read off it is in the namespace
;; cache's surface (loader.ss aot-var-types): find-var would count as a program's
;; own compile-time read.
(defn- node-var [node] (jolt.host/var-of (str (:ns node)) (str (:name node))))
(defn- var-meta [node] (meta (node-var node)))
;; a call to a var that does not inline to a primitive: an Object, or the
;; var's :tag
(defn- invoke-jvm-class [f]
  (when (= :var (:op f))
    (let [tag (:tag (var-meta f))]
      (cond (nil? tag) "Object"
            ;; the reference evaluates a tag written in a metadata
            ;; map, so core's are classes: (defn not {:tag Boolean})
            (class? tag) (.getName tag)
            (and (symbol? tag) (nil? (namespace tag))
                 (contains? #{"Boolean" "String" "Long" "Object" "Number" "Integer"} (name tag)))
            (str "java.lang." (name tag))
            :else (str tag)))))

;; IfExpr: typed when both branches are and agree, or one is nil and the
;; other not primitive; reported as the then branch's class, else the else's
(defn- if-jvm-class [t e]
  (when (and t e)
    (cond (= t e) t
          (and (= t :null) (not (contains? #{"boolean" "long" "double"} e))) e
          (and (= e :null) (not (contains? #{"boolean" "long" "double"} t))) t
          ;; branches that disagree leave the if untyped: an Object
          :else "Object")))

;; The JVM class of an expression as the reference compiler types it -- "boolean"
;; for a primitive boolean, :null for a nil literal (typed, but with no class) --
;; or nil when jolt cannot type it the same way. Only what decides a recur into a
;; primitive boolean local.
(declare jvm-type)
(defn- jvm-class [ctx node env]
  (if (jvm-boolean-prim? node env)
    "boolean"
    (case (:op node)
      :const (const-jvm-class (:val node))
      :if (if-jvm-class (jvm-class ctx (:then node) env) (jvm-class ctx (:else node) env))
      ;; a method call, a field read, a local: what the JVM types it as, when
      ;; jolt knows; a call it does not type is the var's tag
      (let [t (jvm-type ctx node env)]
        (cond (= t "null") :null
              (string? t) t
              (= :invoke (:op node)) (invoke-jvm-class (:fn node)))))))
;; The class the reference reports for an argument that is certainly NOT a
;; primitive boolean, or nil when it is one or cannot be typed as the JVM would.
;; A nil literal is left alone: the reference's own message has no class for it.
(defn- jvm-non-boolean-class [ctx node env]
  (let [c (jvm-class ctx node env)]
    (when (and (string? c) (not= c "boolean")) c)))

;; A ^long or ^double fn parameter is a primitive local on the JVM too, and a
;; recur into it must pass that primitive (an int or a float widens): anything
;; else is the same compile error. Unlike a loop local it is not re-analyzed
;; boxed. Only a literal is judged, the one argument jolt certainly types as the
;; reference does. A nil literal is left to the coercion below: the reference
;; has no class to report for it.
(defn- jvm-non-prim-class [node kind]
  (when (= :const (:op node))
    (let [c (const-jvm-class (:val node))]
      (when (and (string? c) (not= c (name kind))) c))))

;; A recur onto a ^boolean loop local must pass something that can be a boolean,
;; and one onto a ^long or ^double fn parameter that primitive; the reference
;; rejects an argument that provably is not at compile time. :recur-prims holds
;; each recur slot's primitive, :recur-locals its name.
(defn- check-recur-prims! [ctx env args]
  (doseq [[i prim] (map-indexed vector (:recur-prims env))
          :when prim
          :let [had (if (= :boolean prim)
                      (jvm-non-boolean-class ctx (nth args i) env)
                      (jvm-non-prim-class (nth args i) prim))]
          :when had]
    (analysis-error :analyze/invalid-recur
                    (str " recur arg for primitive local: "
                         (nth (:recur-locals env) i)
                         " is not matching primitive, had: " had
                         ", needed: " (name prim)))))

;; The recur's arguments, checked, and each one bound for a ^long/^double fn
;; parameter (:recur-nkinds) coerced as the parameter was on entry (the bare
;; :coerce an inlined typed param gets: a test and no call for a value already
;; of the kind). The body's arithmetic over the param is unchecked on the
;; strength of that entry coercion, so a recur that rebound it to anything else
;; ran fl ops on a fixnum: a ClassCastException interpreted, an invalid memory
;; reference once the fn was compiled. A literal of the kind needs no test.
(defn recur-prim-args [ctx env args]
  (check-recur-prims! ctx env args)
  (let [nkinds (:recur-nkinds env)]
    (if (some some? nkinds)
      (mapv (fn [k arg]
              (if (and k (not (and (= :const (:op arg))
                                   (= (name k) (const-jvm-class (:val arg))))))
                (coerce-node k arg)
                arg))
            nkinds args)
      args)))

;; Type hints. The reader keeps ^hint metadata on the binding symbol.
;; Two hints resolve to the :struct fast path (a constant-keyword lookup skips
;; the :jolt/type guard and emits a bare get): ^:struct (a plain struct/record
;; map) and ^TypeName where TypeName is a defrecord/deftype (its instances are
;; tagged :jolt/deftype, not :jolt/type, so a raw get is correct). ^String
;; resolves to :str (the :host-call direct string-native path, str-target-type
;; below), and ^clojure.lang.Keyword to :kw (the keyword arm of the same path).
;; Every other hint (^long, ...) parses and is ignored, as before.
;;
;; Both new values are inert to the struct machinery: every consumer that ACTS on
;; a hint equality-checks :struct (backend_scheme.clj's field-access and 1-arg
;; lookup sites). The one consumer that does not is passes/inline.clj, which
;; tests truthiness — but only to copy a hint from an inlined call onto the local
;; it was bound to, which is propagation, not interpretation, and is what a :str
;; or :kw hint wants anyway.
(defn- simple-tag-name [t]
  (cond (form-sym? t) (when-not (form-sym-ns t) (form-sym-name t))
        (symbol? t) (when-not (namespace t) (name t))
        (string? t) t
        :else nil))
(defn- str-tag? [t]
  (let [s (simple-tag-name t)]
    (or (= s "String") (= s "java.lang.String"))))
(defn- kw-tag? [t]
  (let [s (simple-tag-name t)]
    (or (= s "Keyword") (= s "clojure.lang.Keyword"))))
;; :sb is StringBuilder and :sbuf StringBuffer. Both take the direct-emit path,
;; but a StringBuffer is synchronized, as on the JDK, so its direct forms are the
;; locking primitives (sb-append*! / sb-str* ...) where a StringBuilder's are the
;; unsynchronized ones.
(defn- sb-tag? [t]
  (let [s (simple-tag-name t)]
    (or (= s "StringBuilder") (= s "java.lang.StringBuilder"))))
(defn- sbuf-tag? [t]
  (let [s (simple-tag-name t)]
    (or (= s "StringBuffer") (= s "java.lang.StringBuffer"))))
(defn hint-of [ctx sym]
  (let [m (form-sym-meta sym)]
    (cond
      (nil? m) nil
      (get m :struct) :struct
      :else (let [t (get m :tag)]
              (cond (and t (record-type? ctx t)) :struct
                    (str-tag? t) :str
                    (kw-tag? t) :kw
                    (sb-tag? t) :sb
                    (sbuf-tag? t) :sbuf
                    :else nil)))))

;; A hint the INIT proves rather than the programmer writes. (StringBuilder.) can
;; only ever produce a StringBuilder, so a local bound directly to one is proven
;; :sb with nothing in the source — which matters because nobody writes
;; ^StringBuilder on `(let [sb (StringBuilder.)] …)`, and that let is how every
;; string-building loop in Clojure is shaped (honeysql's join, data.json's reader,
;; clojure.pprint). Deliberately just the direct case: a constructor call in the
;; binding position, no flow analysis, no reassignment to worry about since a let
;; local is immutable.
(defn init-proves-hint [init]
  (when (= :host-new (get init :op))
    (cond (sb-tag? (get init :class)) :sb
          (sbuf-tag? (get init :class)) :sbuf)))
(defn add-hint [env nm h]
  (if h (assoc env :hints (assoc (:hints env) nm h)) env))

;; --- the receiver class a host call is resolved against ----------------------
;; The JVM compiler resolves (.m x args) to one method when it knows x's class,
;; and then casts each argument to the parameter's class with a checkcast; when
;; it does not, the Reflector finds the method at run time and Class.cast does
;; it. The two raise ClassCastException in different words, so jolt carries the
;; class the compiler would know onto the :host-call (:target-class), and the
;; back end emits the cast where the JVM would have one. The sources are the
;; compiler's: a tag on the target or on the local it reads, the class of a let
;; or loop init (a constructor, a literal, another such local, a call to a var
;; tagged with a class), a catch binding's class. A tag naming no class jolt
;; knows, or a primitive, gives nil (never resolve-class-hint's false, which
;; reads as a type to a caller that asks nil?).
;; An array's tag, ^chars or ^char/1, is its JVM class name, "[C" (^"[C" is that
;; name already). The reference reads the one-word tags ahead of any class of that
;; name (Compiler.maybeSpecialTag).
(def ^:private array-tags
  {"doubles" "[D" "floats" "[F" "longs" "[J" "ints" "[I" "shorts" "[S" "bytes" "[B"
   "chars" "[C" "booleans" "[Z" "objects" "[Ljava.lang.Object;"})
(defn- array-word-tag? [tag]
  (and (form-sym? tag) (nil? (form-sym-ns tag)) (contains? array-tags (form-sym-name tag))))
(defn- array-tag-class [ctx tag]
  (let [sym-ns (cond (form-sym? tag) (form-sym-ns tag)
                     (symbol? tag) (namespace tag)
                     :else nil)
        nm (cond (form-sym? tag) (form-sym-name tag)
                 (symbol? tag) (name tag)
                 (string? tag) tag
                 :else nil)]
    (cond sym-ns (when-not (contains? array-tags sym-ns)
                   (when-let [dims (array-class-dims nm)]
                     (array-class-name ctx sym-ns dims)))
          nm (get array-tags nm)
          :else nil)))
(defn tag-class [ctx tag]
  ;; a var's :tag, which def evaluates, may be the Class
  (let [tag (if (class? tag) (.getName tag) tag)]
    (or (array-tag-class ctx tag)
        (when-let [nm (simple-tag-name tag)]
          (let [r (resolve-global ctx (symbol nm))]
            (cond (= :class (:kind r)) (:name r)
                  ;; a deftype's name is a var here, and so is an import of it
                  (= :var (:kind r)) (or (deftype-var-class (:ns r) (:name r))
                                         (resolve-class-hint nm) nil)
                  :else (or (resolve-class-hint nm) nil)))))))
;; A def's metadata M with its ^Type tag as the name of the class it means in this
;; namespace at def time, as the JVM compiler reads it (^String -> java.lang.String,
;; ^Rec -> the ns's own); a hint that names none, and an array's word, pass as the
;; symbol they are. The analyzer (def-meta-expr) turns a name into the Class at run
;; time, since the JVM stores the Class itself in var meta. A tag written as a string
;; is a constant like any other: it is quoted, to tell it from a name.
(defn def-tag-meta [ctx m]
  (let [tag (get m :tag)
        cls (when (and tag (not (array-word-tag? tag))) (tag-class ctx tag))]
    (cond (string? tag) (assoc m :tag (list 'quote tag))
          cls (assoc m :tag cls)
          :else m)))
(defn sym-tag-class [ctx sym]
  (let [m (form-sym-meta sym)] (when m (tag-class ctx (get m :tag)))))
(declare node-jclass reflect-arg-classes var-ref-jtype tag-jtype)
;; A call's types, memoized by the node's identity for one top-level analysis
;; (analyzer.clj binds it): a call is typed from its arguments' types, asked
;; once per enclosing call each way (node-jclass, jvm-type, the reflect check),
;; so nested calls unmemoized cost exponential time in their depth. A node is
;; only ever typed in the env it was analyzed in.
(def ^:dynamic *jmemo* nil)
(defn- memo [k node f]
  (if-let [m *jmemo*]
    (let [h (jolt.host/identity-hash node)
          hit (some #(when (identical? (nth % 0) node) %) (get-in @m [k h]))]
      (if hit
        (nth hit 1)
        (let [v (f)] (vswap! m update-in [k h] (fnil conj []) [node v]) v)))
    (f)))
(defn jmemo [] (volatile! {}))
(def ^:private jvm-prims #{"long" "double" "boolean" "int" "float" "char" "short" "byte"})
;; An argument's type as the JVM compiler matches it against a method's
;; parameters: node-jclass's, else the one jvm-type gives it ("long" for 1,
;; "double" for (* x 2.0), "null" for nil). A primitive's ^tag counts as well:
;; (.remove l ^long x) is the overload that takes an int, and the call unboxes x.
;; arg-jclass is that where jolt can say it, and nil, an Object to the compiler,
;; where it cannot.
(defn- arg-jtype [ctx node env]
  (or (:jtag node) (node-jclass ctx node env) (jvm-type ctx node env)))
(defn- arg-jclass [ctx node env]
  (let [t (arg-jtype ctx node env)] (when (string? t) t)))
;; The class a host method's result has: the runtime's signature table
;; (jolt.host/method-return-class) decides from the receiver class and the
;; arguments' classes, as the JVM compiler picks the method it compiles against,
;; and a method it does not have may have the class of its result alone
;; (jolt.host/method-call-class). A primitive result is left out: node-jclass types
;; no primitive. So is an Object, which resolves nothing.
(defn- call-return-class [ctx cls method static? args env]
  (when cls
    (let [r (method-return-class cls method static? (mapv #(arg-jclass ctx % env) args))
          c (if (string? r) r (method-call-class cls method static? (count args)))]
      (when (and (string? c) (not (jvm-prims c)) (not= c "java.lang.Object")) c))))
;; The head a refusal names, as the reference's CompilerException does: the
;; call's symbol as written, or "." for the dot form. Built only on the error.
(defn- refusal-symbol [head]
  (cond (string? head) (symbol head)
        (form-sym? head) (if (form-sym-ns head)
                           (symbol (form-sym-ns head) (form-sym-name head))
                           (symbol (form-sym-name head)))
        :else nil))
;; A call the JVM compiler types as a primitive double or float, as the
;; signature table says (jvm-type): the call carries :jvm-prim-ret, and the
;; numeric pass gives it that kind, so (/ (Math/ulp x) 0) is the double division
;; whatever the method. Asked only of a call whose class the table knows, and of a
;; read of a deftype's primitive field. One typed as a primitive integer carries
;; :jvm-long-call, which only says how quot and rem by zero raise: jolt's
;; integers promote, so its arithmetic stays generic.
(defn stamp-prim-ret [ctx node env]
  (case (jvm-type ctx node env)
    "double" (assoc node :jvm-prim-ret :double)
    "float" (assoc node :jvm-prim-ret :float)
    ("long" "int" "short" "byte") (assoc node :jvm-long-call true)
    node))
;; A deftype method's read of its own mutable field, (__deftype-mutable-slot this
;; :f i n): a primitive local to the JVM when the field has a primitive hint. An
;; immutable field's read is bound to a local carrying the hint instead.
(defn- mutable-slot-read? [f]
  (and (= :var (:op f)) (= "__deftype-mutable-slot" (:name f)) (= "clojure.core" (:ns f))))
;; The member name a constructor's signatures are filed under.
(def ^:private ctor-member "<init>")
;; Argument types as classes, nil for one jolt cannot say
(defn- known-classes [types] (mapv #(when (string? %) %) types))
;; A static call resolves as an instance call does (host-call-resolution): the
;; runtime's signature table picks the method as the JVM compiler does, and refuses
;; as it does when the arguments fit two overloads equally well (String/join ","
;; nil). One it resolves to a single overload casts and unboxes its arguments
;; (:arg-casts), and calls the overload's own member when the runtime registers one
;; for it (String.valueOf(char[]) refusing a nil the shim named valueOf would
;; print). HEAD is the call's head form (or "."), named by a refusal.
(defn static-invoke [ctx f args env head]
  (let [cls (when (= :host-static (:op f)) (tag-class ctx (:class f)))
        ts (when cls (mapv #(arg-jtype ctx % env) args))
        ps (when cls (method-param-classes cls (:member f) (known-classes ts) true))]
    (when (true? ps)
      (analysis-error-iae :analyze/ambiguous-method
                          (str "More than one matching method found: "
                               (if (= ctor-member (:member f)) cls (:member f)))
                          (refusal-symbol head)))
    (if (some? ps)
      (let [entry (method-overload-entry cls (:member f) ts)]
        (stamp-prim-ret ctx (assoc (invoke (if (string? entry) (assoc f :entry entry) f) args)
                                   :arg-casts (vec ps))
                        env))
      ;; no overload fits: the Reflector's member when the runtime has one
      ;; (records-interop.ss register-reflect-entry!)
      (let [rcs (when cls (reflect-arg-classes ctx args env))
            entry (when rcs (method-overload-entry cls (:member f) rcs))]
        (cond-> (invoke (if (string? entry) (assoc f :entry entry) f) args)
          (mutable-slot-read? f) (as-> n (stamp-prim-ret ctx n env)))))))
;; (Class. args*) as the call of the one constructor its arguments' classes pick,
;; when the runtime has a member for that one (records-interop.ss
;; register-ctor-sig!): a shim's constructor tells its overloads apart by the
;; value it gets, which says nothing of a nil under a hint or a SortedMap passed
;; as a Map. nil for any other constructor call.
(defn ctor-invoke [ctx class args env]
  (let [cls (tag-class ctx class)]
    (when (and cls (method-sig-registered? cls ctor-member true (count args)))
      (let [call (static-invoke ctx (host-static cls ctor-member) args env "new")]
        (when (:entry (:fn call)) call)))))
;; The class of a constant: a constant collection is the JVM's ConstantExpr,
;; typed by its concrete class.
(defn- const-jclass [v]
  (cond (string? v) "java.lang.String" (keyword? v) "clojure.lang.Keyword"
        (vector? v) "clojure.lang.PersistentVector"
        (set? v) "clojure.lang.PersistentHashSet" :else nil))
;; (jolt.host/static-member "C" "m") with constant arguments
(defn- static-member-call? [f args]
  (and (= :var (:op f)) (= "jolt.host" (str (:ns f))) (= "static-member" (str (:name f)))
       (every? #(= :const (:op %)) args)))
;; The :tag of the arglist a call of the var F with N arguments picks, or nil: the
;; first one that fits, a variadic one once its fixed parameters are given
;; (Compiler.sigTag).
(defn- arglist-tag [f n]
  (when (= :var (:op f))
    (let [fits? (fn [sig]
                  (when (vector? sig)
                    (or (= n (count sig))
                        (let [fixed (count (take-while #(not= '& %) sig))]
                          (<= fixed (min n (dec (count sig))))))))]
      (:tag (meta (first (filter fits? (:arglists (var-meta f)))))))))
(defn- invoke-jclass [ctx node env]
  (let [f (:fn node)]
    (cond
      (= :host-static (:op f))
      (call-return-class ctx (tag-class ctx (:class f)) (:member f) true (:args node) env)
      ;; (Class/member) with no arguments: a static field or a no-arg static
      ;; method, decided at run time (jolt.host/static-member)
      (static-member-call? f (:args node))
      (let [[c m] (map :val (:args node))]
        (when (and (string? c) (string? m)) (call-return-class ctx (tag-class ctx c) m true [] env)))
      :else
      ;; the arglist's tag at this arity, else the var's
      (if-let [t (arglist-tag f (count (:args node)))]
        (let [j (tag-jtype ctx t)] (when (and (string? j) (not (jvm-prims j))) j))
        (let [c (invoke-jvm-class f)]
          (when (and (string? c) (not= c "Object")) (tag-class ctx c)))))))
;; IfExpr: both branches typed, and the same class, or one null and the other
;; not a primitive; the then branch's class unless it is null. A primitive
;; result is left untyped here, as node-jclass types no primitive.
(defn- if-jclass [t e]
  (when (and t e)
    (let [c (cond (= t e) t
                  (and (= t "null") (not (jvm-prims e))) e
                  (and (= e "null") (not (jvm-prims t))) t)]
      (when-not (jvm-prims c) c))))
;; The class the JVM compiler gives an expression, "null" for one it types as
;; null (a nil literal, or a let, do or if that ends in one), or nil.
;; A collection literal's class: one with an element computed at run time is a
;; VectorExpr/SetExpr/MapExpr, typed by its interface; all-constant elements make
;; it the reader's own value, a ConstantExpr (a map of up to eight entries an
;; array map).
(defn- coll-literal-jclass [node]
  (let [const? #(= :const (:op %))]
    (case (:op node)
      :vector (if (every? const? (:items node))
                "clojure.lang.PersistentVector" "clojure.lang.IPersistentVector")
      :set (if (every? const? (:items node))
             "clojure.lang.PersistentHashSet" "clojure.lang.IPersistentSet")
      :map (if (every? (fn [[k v]] (and (const? k) (const? v))) (:pairs node))
             (if (<= (count (:pairs node)) 8)
               "clojure.lang.PersistentArrayMap" "clojure.lang.PersistentHashMap")
             "clojure.lang.IPersistentMap"))))
;; LetExpr is its body's class, so ENV has the let's own locals as their inits make them:
;; a local's ^tag is on its init (locals.clj bind-local), and the same names may mean
;; other locals in ENV.
(defn- let-jclasses [ctx node env]
  (reduce (fn [e [nm init]]
            (let [c (node-jclass ctx init e)]
              (update e :jclasses #(if c (assoc % nm c) (dissoc % nm)))))
          env (:bindings node)))
;; A var's class :tag; a primitive one leaves the value the box it was.
(defn- var-jclass [ctx node]
  (let [t (var-ref-jtype ctx node)] (when (string? t) t)))
(defn node-jclass [ctx node env]
  (if-let [t (:jtag node)]
    (when-not (or (keyword? t) (jvm-prims t)) t)
    (case (:op node)
      :local (get (:jclasses env) (:name node))
      :host-new (tag-class ctx (:class node))
      :var (var-jclass ctx node)
      :const (if (nil? (:val node)) "null" (const-jclass (:val node)))
      :let (memo :nj node #(node-jclass ctx (:body node) (let-jclasses ctx node env)))
      :if (if-jclass (arg-jclass ctx (:then node) env) (arg-jclass ctx (:else node) env))
      (:vector :set :map) (coll-literal-jclass node)
      ;; a fn is its AFunction, which 1.12 adapts to a functional interface
      :fn "clojure.lang.AFunction"
      :quote (when (form-list? (:form node)) "clojure.lang.PersistentList")
      :bigdec "java.math.BigDecimal"
      :do (node-jclass ctx (:ret node) env)
      :host-call (memo :nj node #(call-return-class ctx (:target-class node) (:method node) false
                                                  (:args node) env))
      :host-static (call-return-class ctx (tag-class ctx (:class node)) (:member node) true [] env)
      :invoke (memo :nj node #(invoke-jclass ctx node env))
      nil)))
;; The :tag written on a call's target form, or nil.
(defn- target-tag [raw]
  (let [m (cond (form-sym? raw) (form-sym-meta raw)
                (form-list? raw) (form-coll-meta raw)
                :else nil)]
    (when (map? m) (get m :tag))))
;; The class a (.method target ...) call's target has: its ^Tag, else what the
;; analyzed target node is known to be.
(defn host-call-target-class [ctx raw target env]
  (let [tag (target-tag raw)]
    (if tag
      (tag-class ctx tag)
      (let [c (node-jclass ctx target env)] (when-not (= c "null") c)))))
;; The arguments' types for picking a method: as jvm-type gives them, or what the
;; ^[...] on the method's symbol says, _ there leaving one as it is.
(defn- host-call-arg-types [ctx args ptags env]
  (let [ptags (when (= (count ptags) (count args)) ptags)]
    (vec (map-indexed (fn [i a]
                        (let [t (get ptags i)]
                          (if (and t (not= "_" (str t)))
                            (tag-jtype ctx t)
                            (arg-jtype ctx a env))))
                      args))))
;; A resolution goes to ENTRY, an overload that is not the method by name
;; (records-interop.ss method-instance-overload-entry): the receiver's own row for it,
;; "remove(int)", or the jolt.host procedure the call goes through.
(defn- with-overload [resolution method entry]
  (if (string? entry)
    (let [row (str method "(") n (count row)
          own? (and (> (count entry) n) (= row (subs entry 0 n)))]
      (assoc resolution (if own? :entry :host-fn) entry))
    resolution))
;; How a (.method target args*) call resolves, as the JVM compiler resolves it from
;; the classes it knows. :cls is the target's class; :casts the parameter classes
;; the arguments are cast to; :entry or :host-fn the overload, when the call has one to
;; go to (with-overload). :int-entry is the row an integer takes when jolt cannot say
;; which overload that is (method-undecided-entry). HEAD is the symbol of the qualified
;; form, (^[param-tags] Class/.method target args*), else nil.
(defn host-call-resolution [ctx raw target method args env head]
  (let [qcls (when head (form-sym-ns head))
        ptags (when head (get (form-sym-meta head) :param-tags))
        cls (or (when qcls (tag-class ctx (symbol qcls)))
                (host-call-target-class ctx raw target env))
        undecided? (method-undecided? method (count args))
        types (when (or cls undecided?) (host-call-arg-types ctx args ptags env))
        casts (when cls (method-param-classes cls method (known-classes types)))]
    ;; (.m x ...) is (. x m ...) to the reference, which names the dot
    (when (true? casts)
      (analysis-error-iae :analyze/ambiguous-method
                          (str "More than one matching method found: " method)
                          (symbol ".")))
    (let [t (cond cls cls
                  (or qcls (target-tag raw)) :unknown
                  undecided? (jvm-type ctx target env))
          maybe (when undecided? (method-undecided-entry t method types))]
      (if (string? maybe)
        {:cls cls :int-entry maybe}
        (with-overload {:cls cls :casts (when casts (vec casts))} method
          (when casts (method-instance-overload-entry cls method types)))))))
;; (set! (.f obj) v), RAW the target's form and OBJ its node, MEMBER "f" or "-f". A
;; field the target's class declares without a mutability hint is final, and
;; assigning it fails whenever it runs, so it is refused here.
(defn set-field-node [ctx raw obj member val-node env]
  (let [field (if (= \- (first member)) (subs member 1) member)
        cls (host-call-target-class ctx raw obj env)]
    (when (and cls (final-field? cls field))
      (analysis-error :analyze/invalid-set (str "Cannot assign to non-mutable: " field)))
    {:op :set-field :obj obj :field field :val val-node}))
;; A let or loop local's class from its init: a nil gives the local the null
;; type, which picks an overload as the literal would (String/valueOf of such a
;; local is the char[] one).
(defn init-jclass [ctx init env] (node-jclass ctx init env))
(defn add-jclass [env nm c]
  (if c (assoc env :jclasses (assoc (:jclasses env) nm c)) env))

;; --- the JVM type of an argument ---------------------------------------------
;; What the JVM compiler types an expression as when it picks a method for it:
;; a class, a primitive ("double" for (* x 2.0)), "null", nil for an Object, or
;; :unknown when jolt cannot say what the JVM would. A static call no overload
;; fits reaches the Reflector on the JVM, which picks by the arguments' runtime
;; classes; it takes the Reflector's member here (reflect-arg-classes) unless
;; an argument is :unknown, since the JVM may have typed that one a primitive
;; and resolved the call statically ((Float/valueOf d) for a double d).
;; Where the JVM compiler leaves an expression an Object, so does this.
(def ^:private cast-jtypes
  {"jolt-double" "double" "jolt-long-cast" "long" "jolt-int-cast" "int"
   "jolt-float" "float" "jolt-byte-cast" "byte" "jolt-short-cast" "short"
   "jolt-char" "char" "jolt-unchecked-long" "long" "jolt-unchecked-int" "int"
   "jolt-unchecked-float" "float"})
;; clojure.core fns the JVM compiler inlines to a clojure.lang.Numbers static:
;; at two arguments, folded left past two, and at one
(def ^:private numbers-nary
  {"+" "add" "+'" "addP" "-" "minus" "-'" "minusP" "*" "multiply" "*'" "multiplyP"
   "/" "divide" "max" "max" "min" "min"})
(def ^:private numbers-binary
  {"quot" "quotient" "rem" "remainder" "unchecked-add" "unchecked_add"
   "unchecked-subtract" "unchecked_minus" "unchecked-multiply" "unchecked_multiply"})
(def ^:private numbers-unary
  {"-" "minus" "-'" "minusP" "inc" "inc" "inc'" "incP" "dec" "dec" "dec'" "decP"
   "abs" "abs" "unchecked-inc" "unchecked_inc" "unchecked-dec" "unchecked_dec"
   "unchecked-negate" "unchecked_minus"})
;; the other inlines whose result the JVM types the same whatever the arguments:
;; name -> {arity type}
(def ^:private core-inline-jtypes
  (merge
   (zipmap ["count" "alength"] (repeat {1 "int"}))
   (zipmap ["compare"] (repeat {2 "int"}))
   (zipmap ["unchecked-add-int" "unchecked-subtract-int" "unchecked-multiply-int"
            "unchecked-divide-int" "unchecked-remainder-int"] (repeat {2 "int"}))
   (zipmap ["unchecked-inc-int" "unchecked-dec-int" "unchecked-negate-int" "int"
            "unchecked-int"] (repeat {1 "int"}))
   (zipmap ["double" "unchecked-double"] (repeat {1 "double"}))
   (zipmap ["float" "unchecked-float"] (repeat {1 "float"}))
   (zipmap ["long" "unchecked-long" "bit-not"] (repeat {1 "long"}))
   (zipmap ["bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"] (repeat {2 "long"}))
   (zipmap ["char" "unchecked-char"] (repeat {1 "char"}))
   (zipmap ["byte" "unchecked-byte"] (repeat {1 "byte"}))
   (zipmap ["short" "unchecked-short"] (repeat {1 "short"}))
   (zipmap ["boolean" "NaN?" "infinite?" "reduced?" "zero?" "pos?" "neg?" "nil?"] (repeat {1 "boolean"}))
   (zipmap ["=" "==" "<" "<=" ">" ">=" "identical?"] (repeat {2 "boolean"}))
   {"num" {1 "java.lang.Number"}}
   ;; the primitive array constructors inline to Numbers.double_array and its
   ;; kin, which return the typed array: (aget (double-array xs) i) is a double
   (into {} (map (fn [[nm c]] [nm {1 c 2 c}])
                 [["double-array" "[D"] ["float-array" "[F"] ["long-array" "[J"]
                  ["int-array" "[I"] ["short-array" "[S"] ["byte-array" "[B"]
                  ["char-array" "[C"] ["boolean-array" "[Z"]]))
   ;; ...as do object-array and the casts, (chars x)
   {"object-array" {1 "[Ljava.lang.Object;"}}
   (into {} (map (fn [[nm c]] [nm {1 c}]) (dissoc array-tags "objects")))))
(def ^:private bit-nary #{"bit-and" "bit-or" "bit-xor" "bit-and-not"})
(def ^:private array-components
  {"[D" "double" "[F" "float" "[J" "long" "[I" "int" "[S" "short" "[B" "byte"
   "[C" "char" "[Z" "boolean"})

;; any keyword: :unknown or a recur
(defn- some-unknown? [ts] (some keyword? ts))
;; A ^tag: a primitive's name, a class jolt resolves, or :unknown. A list is no tag,
;; nil: the compiler evaluates no metadata but a def's, so ^{:tag 'String} x is (quote
;; String).
(defn- tag-jtype [ctx tag]
  (let [s (simple-tag-name tag)]
    (cond (jvm-prims s) s
          (form-list? tag) nil
          (or (and (form-sym? tag) (form-sym-ns tag))
              (and (symbol? tag) (namespace tag))) (tag-class ctx tag)
          :else (or (tag-class ctx tag) :unknown))))
;; The node of a form, or of a local's init, written with the metadata M: a ^tag in it
;; is what the JVM compiler types that as.
(defn jtag-node [ctx node m]
  (let [t (when (map? m) (get m :tag))] (if t (assoc node :jtag (tag-jtype ctx t)) node)))
;; Numbers.<m> at these argument types, as getMatchingParams picks it; no
;; overload fitting is a reflective call, an Object.
(defn- numbers-jtype [m ts]
  (if (some-unknown? ts)
    :unknown
    (let [r (method-return-class "clojure.lang.Numbers" m true ts)] (when (string? r) r))))
;; A method call's result: the one overload the arguments pick and the class it
;; returns; a reflective call (registered overloads, none fitting) is an Object;
;; a method the signature table does not have is the class recorded for its result
;; alone, whatever the arguments; without one, or with a primitive result the table
;; does not record, it is :unknown.
(defn- method-jtype [cls method static? ts]
  (let [c (method-call-class cls method static? (count ts))]
    (cond (string? c) (when (not= c "java.lang.Object") c)
          (some-unknown? ts) :unknown
          :else (let [ps (method-param-classes cls method ts static?)]
                  (cond (true? ps) :unknown
                        (some? ps) (let [r (method-return-class cls method static? ts)]
                                     (if (string? r) r :unknown))
                        (method-sig-registered? cls method static? (count ts)) nil
                        :else :unknown)))))
(defn- args-jtypes [ctx args env] (mapv #(jvm-type ctx % env) args))
;; A helper jolt's own macros expand to has no JVM expansion to compare, but for two: a
;; field read in its type's own method body is its primitive, or an Object, and doseq's
;; element is IChunk.nth's result in the reference's expansion.
(defn- core-helper-jtype [ctx nm args env]
  (cond
    (or (= nm "__deftype-slot") (= nm "__deftype-mutable-slot"))
    (let [cls (node-jclass ctx (first args) env) k (:val (second args))]
      (if (and cls (keyword? k)) (field-read-prim cls (str "-" (name k))) :unknown))
    (= nm "__chunk-nth") nil
    (or (= "__" (subs nm 0 (min 2 (count nm))))
        (:private (meta (find-var (symbol "clojure.core" nm)))))
    :unknown
    :else nil))
(defn- core-invoke-jtype [ctx node nm args env]
  (let [n (count args)
        ts #(args-jtypes ctx args env)]
    (cond
      (and (>= n 2) (numbers-nary nm))
      (let [[a b & more] (ts) m (numbers-nary nm)]
        (reduce (fn [t x] (numbers-jtype m [t x])) (numbers-jtype m [a b]) more))
      (and (= n 2) (numbers-binary nm)) (numbers-jtype (numbers-binary nm) (ts))
      (and (= n 1) (numbers-unary nm)) (numbers-jtype (numbers-unary nm) (ts))
      (and (>= n 2) (bit-nary nm)) "long"
      (get-in core-inline-jtypes [nm n]) (get-in core-inline-jtypes [nm n])
      (jvm-boolean-prim? node env) "boolean"
      ;; RT.aget: the component of an array the compiler knows, else reflective
      (and (= nm "aget") (= n 2))
      (let [a (jvm-type ctx (first args) env)]
        (if (keyword? a) :unknown (get array-components a)))
      ;; RT.aclone: the array type the compiler knows it copies
      (and (= nm "aclone") (= n 1))
      (let [a (jvm-type ctx (first args) env)]
        (cond (keyword? a) :unknown
              (get array-components a) a
              (and a (= "[" (subs a 0 1))) "[Ljava.lang.Object;"))
      :else (core-helper-jtype ctx nm args env))))
;; InvokeExpr of a var: the arglist's :tag at this arity (a ^double arglist is
;; a primitive invoke), else the var's :tag (node-jclass has the class ones).
(defn- var-invoke-jtype [ctx f n]
  (let [ns (str (:ns f))]
    (if (= "jolt." (subs ns 0 (min 5 (count ns))))
      :unknown
      (let [st (arglist-tag f n)
            t (when st (tag-jtype ctx st))
            vt (invoke-jvm-class f)]
        (cond t t
              (or (nil? vt) (= vt "Object")) nil
              :else :unknown)))))
;; (Class/member) with no arguments: the field's or no-arg method's type, a
;; primitive included ((System/currentTimeMillis) is a long)
(defn- static-jtype [ctx c m arg-types]
  (let [cls (when (and (string? c) (string? m)) (tag-class ctx c))]
    (if cls (method-jtype cls m true arg-types) :unknown)))
(defn- static-member-jtype [ctx args]
  (let [[c m] (map :val args)] (static-jtype ctx c m [])))
(defn- invoke-jtype [ctx node env]
  (let [f (:fn node) args (:args node)]
    (case (:op f)
      :var (cond (static-member-call? f args) (static-member-jtype ctx args)
                 (= "clojure.core" (str (:ns f))) (core-invoke-jtype ctx node (str (:name f)) args env)
                 :else (var-invoke-jtype ctx f (count args)))
      :host-static (static-jtype ctx (:class f) (:member f) (args-jtypes ctx args env))
      ;; a local, a keyword, a fn: an InvokeExpr with no tag
      nil)))
(defn- host-call-jtype [ctx node env]
  (let [t (or (:target-class node) (jvm-type ctx (:target node) env))]
    (cond (keyword? t) :unknown
          ;; untyped, null or primitive: reflective, an Object
          (or (nil? t) (= t "null") (jvm-prims t)) nil
          ;; a field of a deftype is its primitive, or an Object
          (and (empty? (:args node)) (field-read? t (:method node)))
          (field-read-prim t (:method node))
          :else (method-jtype t (:method node) false (args-jtypes ctx (:args node) env)))))
;; IfExpr: both branches typed, and the same, or one null and the other not a
;; primitive; a recur branch takes the other's type. Anything else is an Object.
(defn- if-jtype [t e]
  (cond (= t :recur) e
        (= e :recur) t
        (or (keyword? t) (keyword? e)) :unknown
        (and (string? t) (string? e))
        (cond (= t e) t
              (and (= t "null") (not (jvm-prims e))) e
              (and (= e "null") (not (jvm-prims t))) t)
        :else nil))
;; What a local's binding records in :jlocals (analyzer analyze-bindings): its
;; tag's type, or its init to type when asked, memoized.
(defn binding-jlocal [ctx bsym init env]
  (let [m (form-sym-meta bsym) tag (when m (get m :tag))]
    (or (when tag (tag-jtype ctx tag)) {:init init :env env :memo (volatile! nil)})))
(defn add-jlocal [env nm j] (assoc env :jlocals (assoc (:jlocals env) nm j)))
(defn- local-jtype [ctx nm env]
  (let [j (get (:jlocals env) nm)
        t (cond (string? j) j
                (keyword? j) j
                (:tag j) (do (when-let [s (:seen j)] (vreset! s true)) (:tag j))
                (map? j) (let [v (:memo j)]
                           (or @v (vreset! v (let [t (jvm-type ctx (:init j) (:env j))]
                                              (if (nil? t) :object t))))))]
    (if (= t :object) nil t)))
(defn- var-ref-jtype [ctx node]
  (let [v (node-var node)
        tag (:tag (meta v))]
    (cond (nil? v) :unknown
          (nil? tag) nil
          :else (let [t (tag-jtype ctx tag)] (when-not (jvm-prims t) t)))))
;; A call's type: its class where jolt knows one, else what its var or method says, a
;; primitive included. An inline to a primitive boolean comes ahead of its var's
;; ^Boolean tag.
(defn- invoke-type [ctx node env]
  (if (jvm-boolean-prim? node env)
    "boolean"
    (or (node-jclass ctx node env) (invoke-jtype ctx node env))))
(defn- const-jtype [v]
  (let [c (const-jvm-class v)]
    (cond (= :null c) "null" (string? c) c :else (const-jclass v))))
;; A form written with a ^tag has the tag's type, :jtag on its node (analyzer.clj
;; jtag-node). A primitive's leaves the value the box it was, so it types the form
;; as an argument only (arg-jtype).
(defn jvm-type [ctx node env]
  (if-let [t (:jtag node)]
    (if (jvm-prims t) :unknown t)
    (case (:op node)
      :local (or (get (:jclasses env) (:name node)) (local-jtype ctx (:name node) env))
      ;; VarExpr: an Object, or the var's class :tag. Never a primitive: a var
      ;; holds a boxed value, so a ^double var still reaches a call boxed.
      :var (var-ref-jtype ctx node)
      :const (const-jtype (:val node))
      :if (if-jtype (jvm-type ctx (:then node) env) (jvm-type ctx (:else node) env))
      :do (jvm-type ctx (:ret node) env)
      :let (jvm-type ctx (:body node)
                     (reduce (fn [e [nm init]]
                               (add-jlocal (update e :jclasses dissoc nm) nm
                                           {:init init :env e :memo (volatile! nil)}))
                             env (:bindings node)))
      :coerce (if-let [c (:cast-fn node)] (get cast-jtypes c :unknown) (jvm-type ctx (:expr node) env))
      :invoke (memo :jt node #(invoke-type ctx node env))
      :host-call (memo :jt node #(host-call-jtype ctx node env))
      ;; a static field, System/out
      :host-static (static-jtype ctx (:class node) (:member node) [])
      :recur :recur
      ;; a loop or try as an argument compiles as a call to a fn: an Object
      (:loop :try :fn :throw) nil
      (:vector :set :map :quote :bigdec) (node-jclass ctx node env)
      ;; the JVM knows the class even when jolt's table does not
      :host-new (or (node-jclass ctx node env) :unknown)
      :unknown)))
;; The classes a static call no overload fits reflects on, a primitive as its
;; box and an Object or a null as an Object, or nil when an argument's type is
;; :unknown.
(def ^:private jvm-boxes
  {"long" "java.lang.Long" "double" "java.lang.Double" "int" "java.lang.Integer"
   "float" "java.lang.Float" "char" "java.lang.Character" "boolean" "java.lang.Boolean"
   "short" "java.lang.Short" "byte" "java.lang.Byte"})
(defn- reflect-arg-classes [ctx args env]
  (let [ts (mapv #(arg-jtype ctx % env) args)]
    (when-not (some #(#{:unknown :recur} %) ts)
      (mapv #(cond (or (nil? %) (= % "null")) "java.lang.Object" (jvm-prims %) (get jvm-boxes %)
                   :else %) ts))))

;; --- loop locals the JVM types a primitive ------------------------------------
;; LetExpr compiles a loop whose local starts as a primitive long or double (an
;; int or float init widened) with that local primitive, and, when a recur
;; passes it something that is not (an Object, a double for a long), compiles
;; the loop again with it boxed, a Number, until no recur mismatches. jolt does
;; the same for the typing above: ANALYZE (the body under an env) runs with the
;; locals primitive, and again with the mismatched ones Numbers, only when the
;; body asked a local's type. note-recur! records each recur's argument types.
(def ^:private loop-prims {"long" "long" "int" "long" "double" "double" "float" "double"})
(def ^:private recur-fits
  {"long" #{"long" "int" "short" "char" "byte"} "double" #{"double" "float"}})
(defn note-recur! [ctx env args]
  (let [[target cell] (:jloop env)]
    (when (and cell (= target (:recur env)))
      (vswap! cell conj (fn [] (mapv #(jvm-type ctx % env) args))))))
;; The candidates some recur passes a mismatched type for, added to BOXED: one
;; it cannot type stays :unknown, any other mismatch boxes it as a Number.
(defn- recur-mismatches [boxed cands recur-types]
  (reduce (fn [m ts]
            (reduce (fn [m [i nm p]]
                      (let [t (nth ts i)]
                        (cond (contains? m nm) m
                              (keyword? t) (assoc m nm :unknown)
                              (contains? (recur-fits p) t) m
                              :else (assoc m nm "java.lang.Number"))))
                    m cands))
          boxed recur-types))
(defn loop-body [ctx names env analyze]
  (let [cands (keep-indexed
               (fn [i nm]
                 (when (map? (get (:jlocals env) nm))
                   (when-let [p (loop-prims (local-jtype ctx nm env))] [i nm p])))
               names)]
    (if (empty? cands)
      (analyze env)
      (loop [boxed {}]
        (let [seen (volatile! false) recurs (volatile! [])
              e (reduce (fn [e [_ nm p]] (add-jlocal e nm (or (get boxed nm) {:tag p :seen seen})))
                        (assoc env :jloop [(:recur env) recurs]) cands)
              node (analyze e)
              m (if @seen (recur-mismatches boxed cands (map #(%) @recurs)) boxed)]
          (if (= m boxed) node (recur m)))))))

;; The resolved record ctor-key ("ns/->Name") for a ^Type param hint, or nil.
;; Unlike hint-of (which collapses any record hint to the coarse :struct guard-
;; skip marker), this carries the SPECIFIC record type — cross-namespace aware —
;; so the inference can seed the param's type and read its fields shaped/typed,
;; not just :any (the lever for a typed multi-namespace program without whole-
;; program inference).
;; A ^Record tag on a parameter -> the record's ctor key, else nil.
(defn- phint-of [ctx sym]
  (let [m (form-sym-meta sym)]
    (when m (let [t (get m :tag)] (when t (record-ctor-key ctx t))))))
;; ...and whether that hint is a PROOF: only the `this` defrecord puts on an
;; inline method is (dispatch reaches the method with nothing else). A hint the
;; program wrote is a declaration -- Clojure's (:x p) answers a map's :x whatever
;; p is hinted -- so it must not type the param on its own.
(defn- phint-proven? [sym]
  (let [m (form-sym-meta sym)] (and m (true? (get m :jolt/proven)))))

;; A ^long / ^double tag -> :long / :double, else nil. The tag is a string on the
;; data reader; tolerate a symbol from macroexpansion too.
(defn tag->nkind [t]
  (let [s (simple-tag-name t)]
    (cond (= s "double") :double (= s "long") :long :else nil)))

;; A primitive numeric hint on a BINDING symbol. Drives the fl*/fx* fast path
;; (jolt.passes.numeric).
;;
;; ^int joins ^long here, and only here. jolt has no 32-bit integer — an int and a
;; long are the same value — so a ^int binding is a fixnum promise exactly as a
;; ^long one is, and honouring it lights up ported JVM code (60-gvec.clj is written
;; entirely in ^int indices) that until now paid generic arithmetic for a hint the
;; compiler dropped. The RETURN path (tag->nkind, used by with-ret-nhint and
;; arglist-ret-nkind) deliberately does NOT take it: a ^int return would coerce
;; through jolt->fx-ret and WRAP to 64 bits, and a wrap is a value change, where a
;; parameter coercion only refuses a value that was never an int to begin with.
;;
;; Divergence: reference Clojure supports only long and double primitive
;; parameters, so ^int on a param is an inert type tag there and coerces nothing.
;; Here it range-checks (and refuses a char, per RT.longCast(Object)). Recorded in
;; test/conformance/known-divergences.edn.
(defn- tag->pnkind [t]
  (let [s (simple-tag-name t)]
    (if (= s "int") :long (tag->nkind t))))
(defn- nhint-of [ctx sym]
  (let [m (form-sym-meta sym)] (when m (tag->pnkind (get m :tag)))))

;; A let/loop binding with a primitive numeric :tag whose init the JVM compiles
;; to a primitive -- a long or double literal, a primitive local, an inline or a
;; method with a primitive result -- answers the kind it is cast to at the
;; binding: :long for long/int/short/byte, :double for double/float. The JVM
;; refuses every such binding ("Can't type hint a local with a primitive
;; initializer"); jolt allows a hint that agrees with the init, and casts once, so
;; every use of the local sees the cast value (known-divergences.edn). Only what jvm-type types as the
;; reference does counts; an init it cannot type is an Object there, whose hint
;; casts at each arithmetic use instead (binding-unbox-kind).
(def ^:private prim-tag-kinds
  {"long" :long "int" :long "short" :long "byte" :long "double" :double "float" :double})
;; Any other tag over such an init -- the other kind (^long over a double), a
;; class, ^char, ^boolean, a name that resolves to nothing -- answers :refuse: the
;; hint is wrong, and the analyzer refuses the binding as the JVM does.
;; A let/loop local with a primitive hint over an Object init is not primitive
;; there, though jvm-type answers its hint: :pcasts holds false for it
;; (binding-pcast).
(defn- boxed-hinted-local? [init env]
  (and (= :local (:op init)) (false? (get (:pcasts env) (:name init)))))
;; What :pcasts holds for a tagged let/loop local: the kind its primitive init is
;; cast to (PK: prim-init-cast-kind), true for a deftype method's local over a
;; field declared primitive, which is one to the JVM, else false. An untagged
;; local has none.
(defn binding-pcast [bsym pk]
  (let [m (form-sym-meta bsym)]
    (when (get m :tag) (or pk (true? (get m :jolt/prim-field))))))
;; Does the JVM emit NODE as a primitive boolean? As jvm-type, but a local only
;; when its init is one: a ^boolean hint does not unbox what it names.
(defn- emits-boolean? [ctx node env]
  (case (:op node)
    :local (or (= :boolean (get (:jprims env) (:name node)))
               (let [j (get (:jlocals env) (:name node))]
                 (and (map? j) (contains? j :init) (emits-boolean? ctx (:init j) (:env j)))))
    :if (and (emits-boolean? ctx (:then node) env) (emits-boolean? ctx (:else node) env))
    (:invoke :host-call) (= "boolean" (jvm-type ctx node env))
    false))
;; :boolean for each of a loop's locals NAMES that is a primitive boolean, else nil
(defn loop-boolean-prims [ctx names env]
  (mapv (fn [nm] (when (emits-boolean? ctx {:op :local :name nm} env) :boolean)) names))
(defn prim-init-cast-kind [ctx bsym init env]
  (when (form-sym? bsym)
    (let [t (get (form-sym-meta bsym) :tag)
          jt (when (and (some? t) (not (boxed-hinted-local? init env))) (jvm-type ctx init env))]
      (when (contains? jvm-prims jt)
        (let [k (get prim-tag-kinds (simple-tag-name t))]
          (cond (and k (= k (get prim-tag-kinds jt))) k
                ;; a ^boolean or ^char field of the type whose method this is, bound
                ;; by the type macro: the class file reads it with no local between
                (true? (get (form-sym-meta bsym) :jolt/prim-field)) nil
                :else :refuse))))))

;; (long v) / (double v) of a primitive init: the cast's own value when the init
;; is a literal it accepts, else the cast, to run (and raise) as (long v) does.
;; :refuse throws the JVM's compile error (prim-init-cast-kind).
(defn prim-cast-node [kind init]
  (when (= kind :refuse)
    (let [msg "Can't type hint a local with a primitive initializer"]
      (throw (ex-info msg {:jolt.error/kind :analyze/invalid-binding}
                      (UnsupportedOperationException. msg)))))
  (let [v (when (= :const (:op init)) (:val init))
        folded (when (number? v)
                 (try (if (= kind :long) (long v) (double v)) (catch Throwable _ nil)))]
    (if (some? folded)
      (const folded)
      (coerce-node kind init (if (= kind :long) "jolt-long-cast" "jolt-double")))))

;; The primitive a let/loop binding's reads unbox to, :double or :long, or nil.
;; On the JVM a ^double or ^long hint on such a local does not convert the value
;; it holds -- (str x), (identity x) and (class x) see what the init answered --
;; but each primitive arithmetic use unboxes it (RT.doubleCast / RT.longCast of
;; an Object). A binding with no tag whose init is exactly such a local takes
;; that local's class (LocalBinding.getJavaClass falls back to the init's), so
;; (let [y x] (* y y)) unboxes too. The analyzer marks every reference that
;; resolves to THIS binding (:dcast <kind> on the :local node), so a later
;; unhinted rebinding of the name is not cast and a later binding's init that
;; reads it is; jolt.passes.numeric casts the marked uses (dcast-args).
(defn binding-unbox-kind [ctx bsym init]
  (when (form-sym? bsym)
    (if (some? (get (form-sym-meta bsym) :tag))
      (let [k (nhint-of ctx bsym)] (when (or (= k :double) (= k :long)) k))
      (when (= :local (get init :op)) (get init :dcast)))))

;; A primitive ARRAY hint on a param. Drives the aget/aset fast paths
;; (jolt.passes.numeric):
;;
;;   :doubles  the UNBOXED flvector-ref/-set! path — a double array's backing
;;             is a Chez flvector, so an element reads back a proven :double.
;;   :floats   the same flvector path, but an element is a Float: it reads back
;;             :float (the double an fl op takes, a jfloat anywhere else) and a
;;             store rounds to single precision.
;;   :longs :ints :bytes :objects :chars :shorts :booleans
;;             the kind's own backing (fxvector/bytevector/vector/string) read direct, but
;;             no result type (it can widen past a fixnum) and no jolt-nth walk.
;; Every spelling of the tag counts: ^"[Ljava.lang.Object;" is how tools.reader hints
;; its pushback buffer.
(def ^:private akind-of-class
  {"[D" :doubles "[F" :floats "[J" :longs "[I" :ints "[B" :bytes
   "[Ljava.lang.Object;" :objects "[C" :chars "[S" :shorts "[Z" :booleans})
(defn ahint-of [ctx sym]
  (when-let [t (get (form-sym-meta sym) :tag)]
    (get akind-of-class (or (array-tag-class ctx t) t))))

;; A PRIMITIVE tag jolt parses and then acts on nowhere. The hint surface is
;; invisible from the source — ^double is a load-bearing contract and ^float is
;; decoration, and the two look identical — so the JOLT_CHECK lint reports these,
;; and jolt.passes.types turns each into a located warning.
;;
;; Only primitives. A tag like ^Object, ^java.util.List or
;; ^clojure.lang.IFn is inert on the JVM too — it is documentation, the programmer
;; knows it, and reporting it would bury the real finding in noise. A ^Foo naming a
;; record that is not registered is excluded for a different reason: the record can
;; be defined later or in another namespace, so "unknown here" is not "wrong".
(def ^:private inert-prim-tags #{"float" "boolean" "char" "byte" "short"})
(defn- dead-hint-of [ctx sym]
  (let [m (form-sym-meta sym)
        s (when m (simple-tag-name (get m :tag)))]
    (when (and s (contains? inert-prim-tags s)) s)))

;; Push a numeric return hint (from ^double/^long on a defn's name) onto each arity
;; of its fn, so the back end coerces the body's value to that kind on return —
;; making the hint a contract a caller's arithmetic can trust.
(defn with-ret-nhint [node kind]
  (if (and kind (= :fn (:op node)))
    (assoc node :arities (mapv (fn [a] (if (:ret-nhint a) a (assoc a :ret-nhint kind)))
                               (:arities node)))
    node))

;; New locals shadow what the env knew about the same names. Each table is
;; rebuilt only when it holds one of them: an update per table copied the whole
;; env (and assoc'd an absent table as nil) at every binding.
(defn drop-shadowed [env names]
  (reduce (fn [e k]
            (let [m (get e k)]
              (if (and m (some (fn [n] (contains? m n)) names))
                (assoc e k (reduce dissoc m names))
                e)))
          env [:hints :dcasts :pcasts :jclasses :jlocals :jprims :places]))

;; ---- functional-interface coercion of a hinted let binding (Clojure 1.12) ---
;; (let [^java.util.function.Predicate p even?] (.test p 2)): a binding hinted
;; with a functional interface adapts a fn init to that interface, as the JVM's
;; FISupport.maybeEmitFIAdapter does — only when the value is an IFn and not
;; already an instance of the interface. The adapter's method returns the fn's
;; result converted to the method's return type the way the JVM's FnInvokers do:
;; a boolean return is a Boolean CAST, a numeric one the RT cast (2.7 -> 2).
;; Runnable, Callable and Comparator are absent: a fn already is one of each.
;; Each entry: interface -> [method arity return].
(def ^:private fi-interfaces
  {"java.util.function.Function" ["apply" 1 :obj]
   "java.util.function.BiFunction" ["apply" 2 :obj]
   "java.util.function.UnaryOperator" ["apply" 1 :obj]
   "java.util.function.BinaryOperator" ["apply" 2 :obj]
   "java.util.function.IntFunction" ["apply" 1 :obj]
   "java.util.function.LongFunction" ["apply" 1 :obj]
   "java.util.function.DoubleFunction" ["apply" 1 :obj]
   "java.util.function.Predicate" ["test" 1 :bool]
   "java.util.function.BiPredicate" ["test" 2 :bool]
   "java.util.function.IntPredicate" ["test" 1 :bool]
   "java.util.function.LongPredicate" ["test" 1 :bool]
   "java.util.function.DoublePredicate" ["test" 1 :bool]
   "java.util.function.Consumer" ["accept" 1 :void]
   "java.util.function.BiConsumer" ["accept" 2 :void]
   "java.util.function.IntConsumer" ["accept" 1 :void]
   "java.util.function.LongConsumer" ["accept" 1 :void]
   "java.util.function.DoubleConsumer" ["accept" 1 :void]
   "java.util.function.ObjIntConsumer" ["accept" 2 :void]
   "java.util.function.ObjLongConsumer" ["accept" 2 :void]
   "java.util.function.ObjDoubleConsumer" ["accept" 2 :void]
   "java.util.function.Supplier" ["get" 0 :obj]
   "java.util.function.BooleanSupplier" ["getAsBoolean" 0 :bool]
   "java.util.function.IntSupplier" ["getAsInt" 0 :int]
   "java.util.function.LongSupplier" ["getAsLong" 0 :long]
   "java.util.function.DoubleSupplier" ["getAsDouble" 0 :double]
   "java.util.function.ToIntFunction" ["applyAsInt" 1 :int]
   "java.util.function.ToLongFunction" ["applyAsLong" 1 :long]
   "java.util.function.ToDoubleFunction" ["applyAsDouble" 1 :double]
   "java.util.function.ToIntBiFunction" ["applyAsInt" 2 :int]
   "java.util.function.ToLongBiFunction" ["applyAsLong" 2 :long]
   "java.util.function.ToDoubleBiFunction" ["applyAsDouble" 2 :double]
   "java.util.function.IntUnaryOperator" ["applyAsInt" 1 :int]
   "java.util.function.LongUnaryOperator" ["applyAsLong" 1 :long]
   "java.util.function.DoubleUnaryOperator" ["applyAsDouble" 1 :double]
   "java.util.function.IntBinaryOperator" ["applyAsInt" 2 :int]
   "java.util.function.LongBinaryOperator" ["applyAsLong" 2 :long]
   "java.util.function.DoubleBinaryOperator" ["applyAsDouble" 2 :double]
   "java.util.function.IntToLongFunction" ["applyAsLong" 1 :long]
   "java.util.function.IntToDoubleFunction" ["applyAsDouble" 1 :double]
   "java.util.function.LongToIntFunction" ["applyAsInt" 1 :int]
   "java.util.function.LongToDoubleFunction" ["applyAsDouble" 1 :double]
   "java.util.function.DoubleToIntFunction" ["applyAsInt" 1 :int]
   "java.util.function.DoubleToLongFunction" ["applyAsLong" 1 :long]
   "java.io.FileFilter" ["accept" 1 :bool]
   "java.io.FilenameFilter" ["accept" 2 :bool]})

;; The functional interface a binding's ^tag names, as its FQN, or nil. The tag is
;; written the way any class is: fully qualified, or a name an :import maps.
(defn fi-tag-class [ctx bsym]
  (let [tag (get (form-sym-meta bsym) :tag)
        nm (cond (form-sym? tag) (if (form-sym-ns tag) nil (form-sym-name tag))
                 (string? tag) tag
                 :else nil)]
    (when nm
      (if (contains? fi-interfaces nm)
        nm
        (let [r (resolve-global ctx (symbol nm))
              fqn (if (= :class (:kind r)) (:name r) (resolve-class-hint nm))]
          (when (contains? fi-interfaces fqn) fqn))))))

(defn fi-adapt-form [fqn init]
  (let [[mname arity ret] (get fi-interfaces fqn)
        v (symbol "fi__value")
        ps (mapv #(symbol (str "a" % "__fi")) (range arity))
        call (apply list v ps)
        r (symbol "fi__ret")
        ;; a primitive return unboxes the fn's answer, so nil is the JVM's
        ;; NullPointerException before any conversion
        unbox (fn [conv]
                (list 'let* [r call]
                      (list 'if (list (symbol "clojure.core" "nil?") r)
                            (list 'throw (list 'new (symbol "java.lang.NullPointerException")))
                            (conv r))))
        body (case ret
               ;; the JVM CASTS to Boolean (no truthiness): a non-boolean raises
               :bool (unbox #(list (symbol "clojure.core" "cast") (symbol "java.lang.Boolean") %))
               :int (unbox #(list (symbol "clojure.core" "int") %))
               :long (unbox #(list (symbol "clojure.core" "long") %))
               :double (unbox #(list (symbol "clojure.core" "double") %))
               :void (list 'do call nil)
               call)
        iface (symbol fqn)]
    ;; An IFn that is not already an instance gets the adapter; anything else is
    ;; checked by the cast the JVM's checkcast is — nil and an instance pass, any
    ;; other value is a ClassCastException.
    (list 'let* [v init]
          (list 'if (list 'if (list (symbol "clojure.core" "ifn?") v)
                          (list 'if (list (symbol "clojure.core" "instance?") iface v) false true)
                          false)
                (list (symbol "clojure.core" "reify") iface
                      (list (symbol mname) (into [(symbol "fi__this")] ps) body))
                (list (symbol "clojure.core" "cast") iface v)))))

(defn- conj-hint [acc k nm h]
  (if h (update acc k conj [nm h]) acc))

;; One fixed parameter: its uniquified name, and each hint it carries filed under its kind.
(defn- add-param [ctx acc nm p]
  (let [h (hint-of ctx p) ph (phint-of ctx p)
        nh (nhint-of ctx p) ah (ahint-of ctx p) dh (dead-hint-of ctx p)
        proven? (and ph (phint-proven? p))]
    (-> (update acc :fixed conj nm)
        (conj-hint :hints nm h)
        (conj-hint :phints nm (when proven? ph))
        (conj-hint :uphints nm (when (and ph (not proven?)) ph))
        (conj-hint :nhints nm nh)
        (conj-hint :ahints nm ah)
        (conj-hint :dhints nm dh)
        (conj-hint :jclasses nm (or (:jolt/this-type (form-sym-meta p)) (sym-tag-class ctx p)))
        ;; a local of code on demand, passed in, that has a type here only when the
        ;; code is compiled whole (ondemand.ss od-local->param)
        (conj-hint :jlocals nm (let [m (form-sym-meta p) t (when m (get m :tag))]
                                 (cond t (tag-jtype ctx t)
                                       (get m :jolt/unknown-type) :unknown))))))

;; A param's name; a macro's (fn [x] ...) under a syntax-quote has a qualified one.
(defn- param-name [p]
  (when-not (form-sym? p)
    (analysis-error :analyze/invalid-fn-parameters "fn params must be Symbols"))
  (when (form-sym-ns p)
    (analysis-error :analyze/invalid-fn-parameters
                    (str "Can't use qualified name as parameter: " (form-sym-ns p) "/" (form-sym-name p))))
  (form-sym-name p))

;; The name after the & at I, which ends the list.
(defn- rest-param-name [pvec i]
  (let [[r extra] (mapv param-name (subvec pvec (inc i)))]
    (cond
      (or (nil? r) (= "&" r) (= "&" extra))
      (analysis-error :analyze/invalid-fn-parameters "Invalid parameter list")
      extra
      (analysis-error :analyze/invalid-fn-parameters "Unexpected parameter")
      :else r)))

(defn parse-params
  ;; :hints is a vector of [name hint] pairs (vector, not a map, so the caller
  ;; folds it with a plain reduce — no reduce-over-map in the kernel subset).
  ;; :phints is the parallel vector of [name ctor-key] for PROVEN record param
  ;; hints, carrying the specific type for the inference to seed; :uphints is the
  ;; same for the hints a program wrote, which the optimizing passes turn into a
  ;; type test on the param (jolt.passes.types guard-declared-records).
  ;; When uniquify-fn is given, duplicate parameter names are renamed BEFORE
  ;; filing hints so a hint on a shadowed slot (e.g. [^double _ _]) stays on
  ;; that slot instead of leaking onto the shadowing parameter.
  ([ctx pvec] (parse-params ctx pvec nil))
  ([ctx pvec uniquify-fn]
   (let [[psyms raw-names rst]
         (loop [i 0 ps [] nms []]
           (if (< i (count pvec))
             (let [p (nth pvec i) nm (param-name p)]
               (if (= "&" nm)
                 [ps nms (rest-param-name pvec i)]
                 (recur (inc i) (conj ps p) (conj nms nm))))
             [ps nms nil]))
         fixed (if uniquify-fn (uniquify-fn raw-names rst) raw-names)]
     (reduce-kv (fn [acc i p] (add-param ctx acc (nth fixed i) p))
                {:fixed [] :rest rst :hints [] :phints [] :uphints [] :nhints []
                 :ahints [] :dhints [] :jclasses [] :jlocals []}
                psyms))))

;; A reader that lowers ^meta on a collection to a runtime (with-meta <coll> <meta>)
;; form (the Chez data reader) wraps an arglist vector carrying a return-type hint
;; (^bytes [b] / ^String [x y]). Unwrap to the underlying vector so fn parsing sees
;; the params — the hint is ignored at runtime. Only the (with-meta <vec> _) shape
;; matches, so a real arity clause (head is a vector) and a
;; meta-on-vector arglist pass through unchanged.
(defn strip-arglist-meta [form]
  (if (form-list? form)
    (let [es (vec (form-elements form))]
      (if (and (= 3 (count es))
               (form-sym? (first es))
               (= "with-meta" (form-sym-name (first es)))
               (form-vec? (nth es 1)))
        (nth es 1)
        form))
    form))

;; A ^long/^double on the ARGLIST VECTOR declares that arity's primitive return
;; type — (fn ^long [x] x) and (defn f ^long [x] x) both mean it, and the
;; reference honors both. jolt read the tag only off a defn's NAME, so the
;; arglist spelling was dropped and ((fn ^long [x] x) 18446744073709551616N)
;; answered 2^64 where the reference answers 0. strip-arglist-meta above throws
;; the hint away for parsing, which is right — the params are what fn parsing
;; needs — but the kind has to be read off the ORIGINAL form first.
;;
;; Both reader shapes are covered: the vector carries its metadata directly, and
;; a reader that lowers ^meta on a collection to (with-meta <vec> <meta>) puts it
;; in the third element. A non-numeric tag (^String [x]) still yields nil, so
;; class hints on an arglist stay ignored exactly as before.
;; A fn* form's name; for a defn's fn (^:jolt/defn on the name) the var
;; [ns name dynamic?] it is the root of; and the name its arities bind to the fn
;; itself, which a defn's do not. The reference's defn leaves its fn unnamed, so a
;; self-call in the body resolves through the var: with-redefs, alter-var-root
;; (memoize) and a re-def all reach the recursion.
(defn fn-name+defn-var [ns items named dynamic?]
  (let [s (when named (nth items 1))
        nm (when named (form-sym-name s))
        m (when named (form-sym-meta s))
        dv (when (and (map? m) (get m :jolt/defn)) [ns nm (boolean dynamic?)])]
    [nm dv (when-not dv nm)]))

;; The name of the var a top-level fn form is for, on the head symbol of the fn a
;; build makes of a defmacro (compile-eval.ss ce-defmacro->fn); nil on any other.
(defn baked-def-name [form]
  (when (form-list? form)
    (let [h (first (form-elements form))]
      (when (form-sym? h) (:jolt/def-name (form-sym-meta h))))))

;; An arglist's own metadata, written directly or as the (with-meta [...] m)
;; form a macro leaves when it attaches it.
(defn arglist-meta [form]
  (let [m (cond
            (form-vec? form) (form-coll-meta form)
            (form-list? form)
            (let [es (vec (form-elements form))]
              (when (and (= 3 (count es))
                         (form-sym? (first es))
                         (= "with-meta" (form-sym-name (first es)))
                         (form-vec? (nth es 1)))
                (nth es 2)))
            :else nil)]
    (when (map? m) m)))

(defn arglist-ret-nkind [form]
  (when-let [m (arglist-meta form)] (tag->nkind (get m :tag))))

;; A deftype/defrecord/reify method's arglist, marked by those macros. The
;; reference compiles one as a method of the class (NewInstanceMethod), which has
;; no MAX_POSITIONAL_ARITY limit, unlike a fn.
(defn arglist-type-method? [form]
  (boolean (get (arglist-meta form) :jolt/type-method)))

;; The compile-time proof that a :host-call's target is a string, driving the
;; backend's direct string-native emission (no record-method-dispatch walk, no
;; jolt-vector rest-args). Three sources: the target's own ^String tag, a ^String
;; let/param binding the target reads through (:hint :str from hint-of), and a
;; string literal. NOT inferred types — this is the hint seam; widening it to the
;; :str lattice value is the follow-up.
(defn str-target-type [raw target]
  (when (or (and (form-sym? raw) (str-tag? (get (form-sym-meta raw) :tag)))
            (= :str (:hint target))
            (and (= :const (:op target)) (string? (:val target))))
    :str))

;; Same seam for keywords. Sources mirror str-target-type: the ^Keyword tag, a
;; :kw-hinted binding, or a keyword literal. honeysql's
;; (.sym ^clojure.lang.Keyword k) is the shape this was written for and jolt
;; reaches it: honeysql orders its conditional #?(:bb … :clj (.sym …)) with :bb
;; first at all three sites, and jolt stopped matching :bb in #893. See
;; keyword-direct-emit.
(defn kw-target-type [raw target]
  (when (or (and (form-sym? raw) (kw-tag? (get (form-sym-meta raw) :tag)))
            (= :kw (:hint target))
            (and (= :const (:op target)) (keyword? (:val target))))
    :kw))

;; And for StringBuilder, the one that pays for itself the most: a jhost method
;; call is the most expensive interop shape jolt has — the tag's method table is
;; found by hashing the tag STRING, the method by hashing its name, the rest args
;; arrive as a jolt-vector and are converted back to a list for `apply`, and the
;; shim lambda takes them as a further rest list. Measured 270 ns for a 0-arg
;; StringBuilder method and 500 ns for (.append sb "a"), against 20 ns on the JVM.
;; Sources are the ^StringBuilder tag and a :sb-hinted binding — which
;; init-proves-hint supplies for (let [sb (StringBuilder.)] …) with nothing written
;; in the source. Both give an IDENTIFIER as the emitted target, which sb-direct-emit
;; requires: its append arm splices the target twice, once to append and once to
;; return (the JVM's fluent contract).
;;
;; A constructor directly in target position, (.append (StringBuilder.) x), is
;; deliberately NOT a source even though it proves the type just as well. It is an
;; expression, so the second splice would run it again and append to a fresh
;; builder — the gate caught exactly that, answering "" for
;; (.toString (.append (StringBuilder.) "lit")). Binding the target to a temporary
;; here would fix it, but nothing writes that shape and the generic path already
;; handles it correctly.
(defn sb-target-type [raw target]
  (let [tag (when (form-sym? raw) (get (form-sym-meta raw) :tag))]
    (cond (or (sb-tag? tag) (= :sb (:hint target))) :sb
          (or (sbuf-tag? tag) (= :sbuf (:hint target))) :sbuf)))

;; The member (.m target) reads when it is a field of the target's class CLS: "-m",
;; so that it reads the field as the JVM's compiled read does, whatever a protocol
;; was extended to the type since, and through the site's cached slot rather than a
;; method call by name. Any other member as written.
(defn field-read-member [cls member args]
  (if (and cls (empty? args) (not= "-" (subs member 0 1)) (field-read? cls member))
    (str "-" member)
    member))
;; The :host-call node for (.m target args*), resolved as RESOLUTION says
;; (host-call-resolution), before stamp-prim-ret types it.
(defn host-call-node [hname raw target args {:keys [cls casts entry int-entry]}]
  (cond-> {:op :host-call
           :method (subs hname 1)
           :target target
           :args args}
    (str-target-type raw target) (assoc :target-type :str)
    (kw-target-type raw target) (assoc :target-type :kw)
    (sb-target-type raw target) (assoc :target-type (sb-target-type raw target))
    cls (assoc :target-class cls)
    casts (assoc :arg-casts casts)
    entry (assoc :entry entry)
    int-entry (assoc :int-entry int-entry)))
