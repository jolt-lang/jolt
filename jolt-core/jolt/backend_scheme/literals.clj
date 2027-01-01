(ns jolt.backend-scheme.literals
  "Literal data for the Scheme back end: a constant scalar as the Scheme literal
  that reads back to it, and quoted data — raw reader forms and plain jolt
  values alike — as the constructor calls that rebuild it, hash-consed when a
  quote pool is bound."
  (:require [clojure.string :as str]
            [jolt.host
             :refer [form-sym? form-sym-name form-sym-ns form-sym-meta form-list? form-vec? form-map? form-set? form-char? form-literal? form-elements form-vec-items form-map-pairs form-set-items form-char-code form-regex? form-regex-source form-inst? form-inst-source form-uuid? form-uuid-source form-bigdec? form-bigdec-source form-class-value? form-class-value-name form-coll-meta
                     form-bigdec-value? form-bigdec-value-source form-inst-value? form-inst-value-source
                     form-uuid-value? form-uuid-value-source form-float-value? form-float-value-double]]
            [jolt.ir :as ir]
            [jolt.backend-scheme.names :refer [chez-str-lit]]
            [jolt.backend-scheme.calls :refer [ordered-call row-orderer]]
            [jolt.backend-scheme.hoist :refer [hoist-coll-literal hoist-const hoist-const-for
                                               hoist-const-per-site hoisted-line-text site-const
                                               unique-keyword-key-literal?]]))

(defn emit-const [v]
  (cond
    (nil? v) "jolt-nil"
    (boolean? v) (if v "#t" "#f")
    ;; Numeric tower: emit a literal Chez re-reads as the SAME number, via the
    ;; host's own writer (jolt.host/chez-number-literal) — NOT jolt's str, whose
    ;; rendering follows the reference printer (bigint N suffix, E exponents)
    ;; and is not Chez-readable. ##Inf/##-Inf/##NaN -> Chez's flonum literals.
    (number? v) (cond
                  (= v ##Inf) "+inf.0"
                  (= v ##-Inf) "-inf.0"
                  (not= v v) "+nan.0"
                  :else (jolt.host/chez-number-literal v))
    (string? v) (chez-str-lit v)
    ;; keyword literal -> (keyword ns name), hoisted to a per-def constant so the
    ;; intern lookup runs once per def rather than at every use site — a keyword
    ;; in a hot path ((:left node), a cond's :else, a map key) was re-interned on
    ;; every evaluation, ~25% of the cost of a keyword-keyed lookup.
    (keyword? v) (hoist-const
                   (if-let [kns (namespace v)]
                     (str "(keyword " (chez-str-lit kns) " " (chez-str-lit (name v)) ")")
                     (str "(keyword #f " (chez-str-lit (name v)) ")")))
    ;; char literal -> (integer->char <codepoint>). Get the codepoint via the host
    ;; contract (form-char-code), NOT (get v :ch): on Chez (the self-hosted spine)
    ;; a char is a native char, so a struct-field read returns nil and would emit
    ;; (integer->char) with no arg.
    (form-char? v) (str "(integer->char " (form-char-code v) ")")
    :else (throw (ex-info (str "emit-const: unsupported literal " (pr-str v)) {}))))

;; Quoted literals. A :quote node's :form is the RAW reader form;
;; reconstruct each as the matching Chez RT constructor — the runtime value of a
;; quote is just that literal data. The form is walked via the jolt.host form-*
;; contract (the portable seam the analyzer uses), NOT host-native predicates, so
;; this stays host-neutral — the contract walks the host's reader forms.
(declare emit-quoted quoted-same? quoted-same-coll?)

;; --- large literals -----------------------------------------------------------
;; Chez reads and compiles a call on a stack as deep as its argument list is
;; long, so a literal of a million elements rendered as one constructor call
;; overflowed the stack limit (#2433). Past rows-limit the elements go out in
;; rows of at most that many, the rows in rows of their own, and the constructor
;; that takes them as a list is handed (jolt-rows depth tree) (collections.ss):
;; no call has more than rows-limit arguments, however large the literal.
(def ^:private rows-limit 512)
;; spelled out, so each runtime name appears as itself (deadhost)
(def ^:private list-ctors
  {"jolt-list" "list->jolt-list"
   "jolt-vector" "list->jolt-vector"
   "jolt-hash-map" "kvs->jolt-hash-map"
   "jolt-hash-map-checked" "kvs->jolt-hash-map-checked"
   "jolt-hash-set" "list->jolt-hash-set"
   "jolt-hash-set-checked" "list->jolt-hash-set-checked"})
(defn- rows-text [args]
  (loop [depth 0 args args]
    (let [rows (mapv #(str "(vector " (str/join " " %) ")") (partition-all rows-limit args))]
      (if (= 1 (count rows))
        (str "(jolt-rows " depth " " (nth rows 0) ")")
        (recur (inc depth) rows)))))
(defn- large-ctor-call
  "The text of CTOR applied to the texts ARGS in rows, or nil when they are few
  enough for a plain call or CTOR has no list-taking twin."
  [ctor args]
  (when (> (bounded-count (inc rows-limit) args) rows-limit)
    (when-let [f (get list-ctors ctor)]
      (str "(" f " " (rows-text args) ")"))))
;; Elements whose evaluation order shows are let*-bound in source order, and Chez
;; compiles one long let* in time quadratic in its length. So a large literal of
;; those is cut into rows of ordered-row-size, each a thunk with a let* of its
;; own that Chez compiles as its own procedure; jolt-run-rows (collections.ss)
;; calls them in order.
(def ^:private ordered-row-size 32)
(defn- large-ordered-call
  "As large-ctor-call, for ARGS evaluated in order. ORDER-ROW takes the start and
  end index of a row and a fn of its operand texts, and answers the row's text
  with the operands bound in order."
  [ctor args order-row]
  (let [n (count args)]
    (when (> n rows-limit)
      (when-let [f (get list-ctors ctor)]
        (str "(" f " (jolt-run-rows "
             (rows-text (mapv (fn [i]
                                (str "(lambda () "
                                     (order-row i (min n (+ i ordered-row-size))
                                                (fn [strs] (str "(vector " (str/join " " strs) ")")))
                                     ")"))
                              (range 0 n ordered-row-size)))
             "))")))))
(defn ordered-literal
  "The text of CTOR applied to the vector STRS, the emitted texts of vector NODES,
  with the elements evaluated left to right: in rows when there are many."
  [ctor nodes strs]
  (or (when-let [order-row (row-orderer nodes strs)]
        (large-ordered-call ctor strs order-row))
      (ordered-call nil nodes strs
        (fn [strs]
          (or (large-ctor-call ctor strs)
              (str "(" ctor (if (empty? strs) "" (str " " (str/join " " strs))) ")"))))))
(defn- quoted-call [ctor args]
  (or (large-ctor-call ctor args)
      (str "(" ctor " " (str/join " " args) ")")))

;; --- sharing the quoted constructions ----------------------------------------
;; emit-quoted renders a form as the constructor calls that rebuild it, and it
;; renders a SUBTREE every time it meets one. That is fine for a lone quoted datum
;; and quadratic for the fnsrc registrations, which are the one caller that emits
;; forms NESTED INSIDE EACH OTHER: every anon fn registers its whole source form,
;; and an anon fn written inside another one is part of both, so a chain of depth
;; N emits O(N^2) text. The CPS pass in clojure.core.async builds exactly that
;; chain — one closure per park site — and a 240-park go body emitted 5.4 MB of
;; registrations, which analyze/emit/Chez then each paid for in proportion.
;;
;; So the pool hash-conses: a construction is emitted once, bound to a name, and
;; every later occurrence of the same construction is that name. Because a child's
;; construction is interned before its parent's is built, the parent is assembled
;; out of NAMES and costs O(its own arity) rather than O(its subtree) — which is
;; what turns the total linear. It also collapses the repetition inside one form
;; (every (jolt-symbol #f "x") in a body is now one object).
;;
;; Sharing the VALUES is sound because these are immutable constructions: symbols,
;; persistent collections and literals. It is the same argument hoist-const makes,
;; and the values reaching image-register-fn-form! are equal to the ones it got
;; before, structurally and by every observation the image writer makes of them.
;;
;; nil pool (every other caller, and every system namespace) is the identity: the
;; construction is returned inline, byte for byte as before, so the seed mint and
;; the core overlay are untouched.
(def ^:dynamic *quote-pool* nil)

;; Rows already emitted, as [src-form binding-name]. Interning alone made the TEXT
;; linear but left the WALK quadratic: assembling a parent's construction still
;; descended through the nested literal it contains, all the way to the leaves,
;; only to rediscover constructions the pool already had. This stops the descent —
;; a sub-form that IS an already-emitted literal is that literal's binding name.
;;
;; Matched by IDENTITY, which is exact here and costs a pointer compare: analyze-fn
;; hands a literal's :src-form back as the very object nested inside its parent's
;; :src-form. Equality would be the obvious alternative and is the wrong tool — a
;; jolt seq does not cache its hash, so asking whether two forms are equal walks
;; the subtree this exists to avoid walking. A miss (a form the analyzer had to
;; rebuild) just descends as before.
(def ^:dynamic *quote-shared* nil)

(defn- q-shared-name [form]
  (when-let [rows *quote-shared*]
    (loop [i 0]
      (when (< i (count rows))
        (let [r (nth rows i)]
          (if (identical? (nth r 0) form) (nth r 1) (recur (inc i))))))))

(defn- q-intern
  "The text to use at a USE SITE for a construction: the construction itself with
  no pool, else a binding name, recording the construction once."
  [expr]
  (let [pool *quote-pool*]
    (if (nil? pool)
      expr
      (or (get (:by-expr @pool) expr)
          (let [nm (str "_q$" (count (:order @pool)))]
            (swap! pool (fn [p] (-> p
                                    (assoc-in [:by-expr expr] nm)
                                    (update :order conj [nm expr]))))
            nm)))))

;; Both sorted renderings below order by EMITTED TEXT, because a set and a map
;; value have no source order and the host hash order is not stable across Chez
;; versions (jolt-8479). A pooled subterm renders as a binding name handed out in
;; traversal order — i.e. in host-hash order — so sorting those would reintroduce
;; exactly the instability the sort exists to remove. Emit the items unpooled, sort
;; the real text, and intern only the finished construction.
(defn- emit-quoted-map [pairs]
  ;; pairs: a jolt vector of [k-form v-form] pairs (form-map-pairs)
  (q-intern
   (quoted-call "jolt-hash-map"
                (mapcat (fn [p] [(emit-quoted (nth p 0)) (emit-quoted (nth p 1))]) pairs))))
(defn- emit-quoted-map-value [m]
  ;; A jolt map VALUE (def/symbol metadata is a value, not a reader form). (keys m)
  ;; iterates in host-hash order, which is not stable across Chez versions, so emit
  ;; the pairs sorted by their emitted Scheme text — keeps the seed byte-fixed
  ;; regardless of the host hash (jolt-8479).
  (let [pairs (binding [*quote-pool* nil]
                (vec (sort (map (fn [k] (str (emit-quoted k) " " (emit-quoted (get m k)))) (keys m)))))]
    (q-intern (quoted-call "jolt-hash-map" pairs))))
;; A quoted symbol, carrying its reader metadata (^:foo bar) so (meta 'x) sees it.
(defn- emit-quoted-sym [form]
  (let [m (form-sym-meta form) sns (form-sym-ns form) nm (form-sym-name form)]
    (q-intern
     (if (and m (pos? (count m)))
       (str "(jolt-symbol/meta " (if sns (chez-str-lit sns) "#f") " " (chez-str-lit nm) " "
            (emit-quoted m) ")")
       (str "(jolt-symbol " (if sns (chez-str-lit sns) "#f") " " (chez-str-lit nm) ")")))))

;; sort items by emitted text: a set has no source order, and host-hash order
;; is not stable across Chez versions (jolt-8479) — so the items are emitted
;; unpooled, or the sort would be over binding names handed out in that same
;; unstable order. See the pool comment above.
(defn- emit-quoted-set [items]
  (q-intern (quoted-call "jolt-hash-set"
                         (binding [*quote-pool* nil]
                           (vec (sort (map emit-quoted items)))))))

;; The reader forms whose value the reader builds from a source string. None
;; is interned: each is a construction from its own literal text.
(defn- emit-quoted-sourced [form]
  (cond
    ;; a quoted #"…" regex value -> reconstruct it (same as the :regex IR leaf).
    (form-regex? form) (str "(jolt-regex " (chez-str-lit (form-regex-source form)) ")")
    ;; quoted #inst / #uuid literals construct their value, like the JVM reader
    ;; (which builds the Date/UUID at read time, so a quoted/macro form carries the
    ;; value, not the raw tagged form). Same emit as the :inst / :uuid IR leaves.
    (form-inst? form) (str "(jolt-inst-from-string " (chez-str-lit (form-inst-source form)) ")")
    ;; a Class value inside quoted structure (a macro spliced (resolve 'C) under
    ;; a quote) reconstructs through the interner, like #inst/#uuid.
    (form-class-value? form) (str "(jolt-class-for " (chez-str-lit (form-class-value-name form)) ")")
    ;; ...and so does a deftype's or defrecord's, which its name holds as a
    ;; procedure: read from its var, as the analyzer does for one quoted alone, so
    ;; it is the same object, or by name when no var holds it any more
    (jolt.host/class-object? form)
    (let [plan (jolt.host/embed-plan form)]
      (if (= :var (:kind plan))
        (str "(var-deref " (chez-str-lit (:ns plan)) " " (chez-str-lit (:name plan)) ")")
        (str "(jolt-class-for " (chez-str-lit (form-class-value-name form)) ")")))
    ;; ...and so do a Var and a namespace, by name
    (jolt.host/form-var-value? form)
    (str "(jolt-var " (chez-str-lit (jolt.host/form-var-value-ns form)) " "
         (chez-str-lit (jolt.host/form-var-value-name form)) ")")
    (jolt.host/form-ns-value? form) (str "(intern-ns! " (chez-str-lit (jolt.host/form-ns-value-name form)) ")")
    (form-uuid? form) (str "(jolt-uuid-from-string " (chez-str-lit (form-uuid-source form)) ")")
    ;; ...and a quoted 1.5M builds its BigDecimal the same way (the :bigdec IR
    ;; leaf's emit). Without this arm the raw reader form went out as the datum:
    ;; (first '[1.5M]) was an opaque object printing as #bigdec "1.5", = to
    ;; nothing, and (eval '(+ 1.5M 1)) could not compile it.
    (form-bigdec? form) (str "(jolt-bigdec-from-string " (chez-str-lit (form-bigdec-source form)) ")")
    ;; ...and the VALUES themselves: a macro's 1M/#inst/#uuid argument is the
    ;; value the reader builds (host-contract.ss hc-literal-form->value), so a
    ;; quote it lands under holds one, as does a quote a macro builds around a
    ;; value it computed. Each rebuilds from its canonical text, as the analyzer's
    ;; value leaves do; a Float, which has no literal, through its cast.
    (form-bigdec-value? form) (str "(jolt-bigdec-from-string " (chez-str-lit (form-bigdec-value-source form)) ")")
    (form-inst-value? form) (str "(jolt-inst-from-string " (chez-str-lit (form-inst-value-source form)) ")")
    (form-uuid-value? form) (str "(jolt-uuid-from-string " (chez-str-lit (form-uuid-value-source form)) ")")
    (form-float-value? form) (str "(jolt-float " (emit-const (form-float-value-double form)) ")")
    :else nil))

;; a quoted custom #tag with no registered reader -> a tagged-literal value
;; (Clojure's reader builds a TaggedLiteral), not the raw reader map. The tag is
;; stored as a :#name keyword; strip the leading # to the bare symbol.
;; stored as a :#name / :#ns/name keyword; form-tag-name is the tag as written,
;; and a qualified one is a QUALIFIED symbol (a quoted #foo/bar used to come
;; back as the bare symbol named "foo/bar").
(defn- emit-quoted-tagged [form]
  (let [tsym (get form :tag-sym)
        [tns tn] (if (form-sym? tsym)
                   [(form-sym-ns tsym) (form-sym-name tsym)]
                   (let [tag (jolt.host/form-tag-name form)
                         i (str/index-of tag "/")]
                     (if (and i (pos? i))
                       [(subs tag 0 i) (subs tag (inc i))]
                       [nil tag])))
        tm (get form :tag-meta)
        sym (if (and tm (pos? (count tm)))
              (str "(jolt-symbol/meta " (if tns (chez-str-lit tns) "#f") " "
                   (chez-str-lit tn) " " (emit-quoted tm) ")")
              (str "(jolt-symbol " (if tns (chez-str-lit tns) "#f") " "
                   (chez-str-lit tn) ")"))]
    (q-intern (str "(jolt-tagged-literal " sym " " (emit-quoted (get form :form)) ")"))))

;; A record value (a #ns.Rec{...} literal the reader built, quoted or not) is
;; rebuilt through its type's map->Rec from its fields and extension keys, the
;; record's metadata around it. The tag's namespace is the one as written, which
;; is where defrecord interned the factory.
(defn- emit-quoted-record [form tag]
  (let [i (str/last-index-of tag ".")
        ctor (str "((var-deref " (chez-str-lit (subs tag 0 i)) " "
                  (chez-str-lit (str "map->" (subs tag (inc i)))) ") "
                  (emit-quoted-map-value (into {} form)) ")")
        m (meta form)]
    (q-intern (if (seq m) (str "(jolt-with-meta " ctor " " (emit-quoted m) ")") ctor))))

;; A deftype instance is rebuilt through its type's ->T from its field values in
;; declaration order, as the JVM compiler emits an IType constant through its
;; constructor.
(defn- emit-quoted-deftype [form tag]
  (let [i (str/last-index-of tag ".")]
    (q-intern (str "((var-deref " (chez-str-lit (subs tag 0 i)) " "
                   (chez-str-lit (str "->" (subs tag (inc i)))) ")"
                   (apply str (map #(str " " (emit-quoted %)) (jolt.host/deftype-value-fields form)))
                   ")"))))

;; A value a data reader made is made again by calling the reader on the form it
;; was given.
(defn- emit-quoted-reader-value [form]
  (when-let [[rns rname inner] (jolt.host/reader-value-call form)]
    (q-intern (str "((var-deref " (chez-str-lit rns) " " (chez-str-lit rname) ") "
                   (emit-quoted inner) ")"))))

;; A java.util collection is a new one of its class holding the same elements,
;; which is what the JVM compiler makes of one: it embeds the object as its
;; print-dup text, #=(java.util.ArrayList. [1 2]). The text names no live object,
;; so it caches and builds like any other constant. Not interned: two of these in
;; one form are two mutable objects. A map is filled by put, which keeps a
;; LinkedHashMap's order.
(defn- emit-quoted-java-coll [form class]
  (let [items (map emit-quoted (jolt.host/java-coll-value-items form))]
    (if (jolt.host/java-coll-value-map? form)
      (let [m (str "(host-new " (chez-str-lit class) ")")]
        (if (> (bounded-count (inc rows-limit) items) rows-limit)
          (str "(jolt-java-map-fill-kvs! " m " " (rows-text items) ")")
          (str "(jolt-java-map-fill! " m " " (str/join " " items) ")")))
      (str "(host-new " (chez-str-lit class) " " (quoted-call "jolt-vector" items) ")"))))

;; plain jolt VALUES (metadata maps and anything nested in them), after the
;; reader forms: a record and a tagged literal first, since both are maps too.
(defn- emit-quoted-value [form]
  (cond
    (jolt.host/record-value-tag form) (emit-quoted-record form (jolt.host/record-value-tag form))
    (jolt.host/deftype-value-tag form) (emit-quoted-deftype form (jolt.host/deftype-value-tag form))
    (jolt.host/java-coll-value-class form) (emit-quoted-java-coll form (jolt.host/java-coll-value-class form))
    (and (map? form) (= :jolt/tagged (get form :jolt/type))) (emit-quoted-tagged form)
    (map? form) (emit-quoted-map-value form)
    (vector? form) (q-intern (quoted-call "jolt-vector" (map emit-quoted form)))
    (set? form) (emit-quoted-set form)
    (seq? form) (q-intern (quoted-call "jolt-list" (map emit-quoted form)))
    :else (throw (ex-info (str "emit-quoted: unsupported quoted form " (pr-str form)) {}))))

;; emit-quoted reconstructs both raw reader forms (from :quote) AND plain jolt
;; values (def/symbol :meta). Reader forms are walked via the jolt.host form-*
;; contract; the native-predicate branches (emit-quoted-value) catch genuine
;; jolt collection VALUES. The form-* branches come first so a reader form (a
;; host-native struct/array that a native predicate might also match) is always
;; handled as a form.
;; True while emitting the datum of a (quote ...): its collections keep their
;; metadata, as the reference's ConstantExpr emits the quoted value whole -- a
;; list its reader :line/:column, any collection the metadata a ^{...} gave it,
;; nested ones included. A list's :file is the one key dropped: jolt's reader
;; stamps it on list forms for its own positions and the reference's reader
;; never does. Every other caller (the fn source registrations) renders the
;; bare structure, unchanged.
(def ^:dynamic *quote-meta* false)

(defn- quoted-coll-meta [form]
  (when *quote-meta*
    (let [m (form-coll-meta form)
          m (when (map? m) (if (form-list? form) (dissoc m :file) m))]
      (when (seq m) m))))

;; CTOR (construction text, or a pooled name) with FORM's quoted metadata
;; around it, as text; CTOR itself when there is none.
(defn- quoted-meta-text [form ctor]
  (if-let [m (quoted-coll-meta form)]
    (let [l (get m :line) c (get m :column)]
      (if (and (= 2 (count m)) (int? l) (int? c))
        ;; the reader's own position, which nearly every quoted list carries:
        ;; one runtime call that builds {:line l :column c}, rather than a map
        ;; literal emitted (pairs sorted, keys re-emitted) once per list --
        ;; that doubled the compile time of a quoted form (natives-meta.ss)
        (str "(jolt-with-pos " ctor " " (hoisted-line-text l) " " c ")")
        (str "(jolt-with-meta " ctor " " (emit-quoted m) ")")))
    ctor))
;; A list or vector's construction. One carrying only the reader's position --
;; nearly every quoted list -- uses the constructor's position-taking twin,
;; (jolt-list-pos line column item ...) (natives-meta.ss): the same one call
;; with two more fixnums, where a wrapper call per list made Chez compile one
;; more application per list and an `is` quotes a whole nested form. Any other
;; metadata wraps the construction (quoted-meta-text).
;; The reader's position and nothing else, read off the raw metadata without
;; building the :file-less copy quoted-coll-meta makes -- asked of every list.
(defn- quoted-pos-only [form]
  (when *quote-meta*
    (let [m (form-coll-meta form)]
      (when (map? m)
        (let [l (get m :line) c (get m :column)]
          (when (and (int? l) (int? c)
                     (= (count m) (if (and (form-list? form) (contains? m :file)) 3 2)))
            [l c]))))))

(defn- quoted-ctor-text [form ctor items]
  (let [args (map emit-quoted items)
        large (large-ctor-call ctor args)
        pos (when-not large (quoted-pos-only form))
        body (when-not large (str/join " " args))]
    (if pos
      ;; spelled out, so each runtime name appears as itself (deadhost)
      (str "(" (if (= ctor "jolt-list") "jolt-list-pos" "jolt-vector-pos")
           " " (hoisted-line-text (nth pos 0)) " " (nth pos 1) " " body ")")
      ;; byte-identical to the rendering before positions, the bare one included
      (quoted-meta-text form (or large (str "(" ctor " " body ")"))))))
;; A set or map arrives already pooled (its sorted rendering interns itself);
;; its metadata, when it has any, is one more pooled construction around it.
(defn- with-quoted-meta [form ctor]
  (let [t (quoted-meta-text form ctor)]
    (if (identical? t ctor) ctor (q-intern t))))

(defn emit-quoted-positioned
  "emit-quoted for the datum of a (quote ...), keeping its collections' reader
  metadata as the reference's ConstantExpr does."
  [form]
  (binding [*quote-meta* true] (emit-quoted form)))

(defn emit-quoted [form]
  (cond
    (or (form-char? form) (form-literal? form)) (emit-const form)
    (form-sym? form) (emit-quoted-sym form)
    (form-set? form) (with-quoted-meta form (emit-quoted-set (form-set-items form)))
    ;; a fn literal is a list, so this is the only branch that has to ask
    (form-list? form)
    (or (q-shared-name form)
        (q-intern (quoted-ctor-text form "jolt-list" (form-elements form))))
    (form-vec? form) (q-intern (quoted-ctor-text form "jolt-vector" (form-vec-items form)))
    (form-map? form) (with-quoted-meta form (emit-quoted-map (form-map-pairs form)))
    :else (or (emit-quoted-reader-value form) (emit-quoted-sourced form) (emit-quoted-value form))))


;; Whether A and B quote to the same construction: (= (emit-quoted a)
;; (emit-quoted b)) with no pool and no quote metadata bound, but walked
;; together and not rendered. Lists, vectors and reader maps compare item by
;; item, taking emit-quoted's own branch on each side; anything else compares
;; its emitted text, which for a leaf is short. It can answer false where the
;; texts agree (a reader list against a seq value, both "(jolt-list ...)"),
;; never true where they differ. The fn-source registration check
;; (fnsrc.clj fnsrc-row-src) asks it once per fn literal; rendering both sides
;; to text made a chain of N nested literals cost O(N^3).
(defn- quoted-branch [form]
  (cond
    (or (form-char? form) (form-literal? form) (form-sym? form) (form-set? form)) :text
    (form-list? form) :list
    (form-vec? form) :vec
    (form-map? form) :map
    :else :text))
(defn- quoted-items-same? [xs ys]
  (and (= (count xs) (count ys))
       (loop [xs (seq xs) ys (seq ys)]
         (cond (nil? xs) true
               (quoted-same? (first xs) (first ys)) (recur (next xs) (next ys))
               :else false))))
;; A symbol with no metadata quotes to its namespace and name alone.
(defn- bare-sym? [x]
  (and (form-sym? x) (let [m (form-sym-meta x)] (or (nil? m) (zero? (count m))))))
(defn quoted-same? [a b]
  (if (and (bare-sym? a) (bare-sym? b))
    (and (= (form-sym-name a) (form-sym-name b)) (= (form-sym-ns a) (form-sym-ns b)))
    (quoted-same-coll? a b)))
(defn- quoted-same-coll? [a b]
  (let [ka (quoted-branch a)]
    (and (= ka (quoted-branch b))
         (case ka
           :list (quoted-items-same? (form-elements a) (form-elements b))
           :vec (quoted-items-same? (form-vec-items a) (form-vec-items b))
           :map (quoted-items-same? (mapcat identity (form-map-pairs a))
                                    (mapcat identity (form-map-pairs b)))
           (= (emit-quoted a) (emit-quoted b))))))

;; Collection literals (vector, set, map) evaluated left-to-right and hoisted
;; when constant.
(defn- emit-ordered [emit ctor nodes]
  (ordered-literal ctor (vec nodes) (mapv emit nodes)))

(defn- emit-map-literal [emit node]
  (let [kvs (mapcat (fn [p] [(nth p 0) (nth p 1)]) (:pairs node))]
    (if (unique-keyword-key-literal? node)
      (ordered-call node kvs (mapv emit kvs)
        (fn [strs] (str "(amap-slots->pmap (vector " (str/join " " strs) "))")))
      (emit-ordered emit
                    (if (ir/distinct-const-keys? (map first (:pairs node)))
                      "jolt-hash-map"
                      "jolt-hash-map-checked")
                    kvs))))

(defn emit-coll-literal [emit node]
  (let [s (case (:op node)
            :vector (emit-ordered emit "jolt-vector" (:items node))
            :set (emit-ordered emit
                               (if (ir/distinct-const-keys? (:items node))
                                 "jolt-hash-set"
                                 "jolt-hash-set-checked")
                               (:items node))
            :map (emit-map-literal emit node))]
    (hoist-coll-literal node s)))

;; Literal data the reader built: quoted forms, and the regex, #inst, #uuid,
;; bigdec and namespace leaves.
(defn emit-data-node [node]
  (case (:op node)
    :quote (let [f (:form node)
                 s (emit-quoted-positioned f)]
             (if (or (form-char? f) (form-literal? f))
               s
               (hoist-const-for f (site-const node s))))
    :regex (hoist-const-per-site (site-const node (str "(jolt-regex " (chez-str-lit (:source node)) ")")))
    :inst (str "(jolt-inst-from-string " (chez-str-lit (:source node)) ")")
    :uuid (str "(jolt-uuid-from-string " (chez-str-lit (:source node)) ")")
    :bigdec (str "(jolt-bigdec-from-string " (chez-str-lit (:source node)) ")")
    :the-ns (str "(intern-ns! " (chez-str-lit (:name node)) ")")))
