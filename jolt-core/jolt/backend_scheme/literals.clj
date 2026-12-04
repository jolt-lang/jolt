(ns jolt.backend-scheme.literals
  "Literal data for the Scheme back end: a constant scalar as the Scheme literal
  that reads back to it, and quoted data — raw reader forms and plain jolt
  values alike — as the constructor calls that rebuild it, hash-consed when a
  quote pool is bound."
  (:require [clojure.string :as str]
            [jolt.host
             :refer [form-sym? form-sym-name form-sym-ns form-sym-meta form-list? form-vec? form-map? form-set? form-char? form-literal? form-elements form-vec-items form-map-pairs form-set-items form-char-code form-regex? form-regex-source form-inst? form-inst-source form-uuid? form-uuid-source form-bigdec? form-bigdec-source form-class-value? form-class-value-name form-coll-meta]]
            [jolt.ir :refer [distinct-const-keys?]]
            [jolt.backend-scheme.names :refer [chez-str-lit]]
            [jolt.backend-scheme.hoist :refer [hoist-const unique-keyword-key-literal? *const-pool*]]))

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
   (str "(jolt-hash-map "
        (str/join " " (mapcat (fn [p] [(emit-quoted (nth p 0)) (emit-quoted (nth p 1))]) pairs))
        ")")))
(defn- emit-quoted-map-value [m]
  ;; A jolt map VALUE (def/symbol metadata is a value, not a reader form). (keys m)
  ;; iterates in host-hash order, which is not stable across Chez versions, so emit
  ;; the pairs sorted by their emitted Scheme text — keeps the seed byte-fixed
  ;; regardless of the host hash (jolt-8479).
  (let [pairs (binding [*quote-pool* nil]
                (vec (sort (map (fn [k] (str (emit-quoted k) " " (emit-quoted (get m k)))) (keys m)))))]
    (q-intern (str "(jolt-hash-map " (str/join " " pairs) ")"))))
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
  (q-intern (str "(jolt-hash-set "
                 (str/join " " (binding [*quote-pool* nil]
                                 (vec (sort (map emit-quoted items)))))
                 ")")))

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
    (form-uuid? form) (str "(jolt-uuid-from-string " (chez-str-lit (form-uuid-source form)) ")")
    ;; ...and a quoted 1.5M builds its BigDecimal the same way (the :bigdec IR
    ;; leaf's emit). Without this arm the raw reader form went out as the datum:
    ;; (first '[1.5M]) was an opaque object printing as #bigdec "1.5", = to
    ;; nothing, and (eval '(+ 1.5M 1)) could not compile it.
    (form-bigdec? form) (str "(jolt-bigdec-from-string " (chez-str-lit (form-bigdec-source form)) ")")
    :else nil))

;; a quoted custom #tag with no registered reader -> a tagged-literal value
;; (Clojure's reader builds a TaggedLiteral), not the raw reader map. The tag is
;; stored as a :#name keyword; strip the leading # to the bare symbol.
;; stored as a :#name / :#ns/name keyword; form-tag-name is the tag as written,
;; and a qualified one is a QUALIFIED symbol (a quoted #foo/bar used to come
;; back as the bare symbol named "foo/bar").
(defn- emit-quoted-tagged [form]
  (let [tag (jolt.host/form-tag-name form)
        i (str/index-of tag "/")
        tns (when i (subs tag 0 i))
        tn (if i (subs tag (inc i)) tag)]
    (q-intern (str "(jolt-tagged-literal (jolt-symbol " (if tns (chez-str-lit tns) "#f") " "
                   (chez-str-lit tn) ") " (emit-quoted (get form :form)) ")"))))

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

;; plain jolt VALUES (metadata maps and anything nested in them), after the
;; reader forms: a record and a tagged literal first, since both are maps too.
(defn- emit-quoted-value [form]
  (cond
    (jolt.host/record-value-tag form) (emit-quoted-record form (jolt.host/record-value-tag form))
    (jolt.host/deftype-value-tag form) (emit-quoted-deftype form (jolt.host/deftype-value-tag form))
    (and (map? form) (= :jolt/tagged (get form :jolt/type))) (emit-quoted-tagged form)
    (map? form) (emit-quoted-map-value form)
    (vector? form) (q-intern (str "(jolt-vector " (str/join " " (map emit-quoted form)) ")"))
    (set? form) (emit-quoted-set form)
    (seq? form) (q-intern (str "(jolt-list " (str/join " " (map emit-quoted form)) ")"))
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
        (str "(jolt-with-pos " ctor " " l " " c ")")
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
  (let [pos (quoted-pos-only form)
        body (str/join " " (map emit-quoted items))]
    (if pos
      ;; spelled out, so each runtime name appears as itself (deadhost)
      (str "(" (if (= ctor "jolt-list") "jolt-list-pos" "jolt-vector-pos")
           " " (nth pos 0) " " (nth pos 1) " " body ")")
      ;; byte-identical to the rendering before positions, the bare one included
      (quoted-meta-text form (str "(" ctor " " body ")")))))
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
    :else (or (emit-quoted-sourced form) (emit-quoted-value form))))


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

;; --- lazy metadata descriptors (rt.ss def-var-lazy-meta!) -------------------
;; Constant def metadata encoded as one quoted Scheme datum built on first read.
;; See host/chez/rt.ss lazy-meta-decode for the inverse encoding.
(def ^:dynamic *desc-ns* nil)

(def ^:private desc-common-kws
  #{"arglists" "line" "column" "file" "private" "doc" "dynamic" "macro" "tag"
    "added" "static" "inline" "const" "test" "ns" "name" "deprecated" "no-doc"
    "redef" "once" "protocol"})

(defn- desc-kw-name-ok? [nm]
  (or (contains? desc-common-kws nm)
      (let [n (count nm)
            first-ok (fn [c] (let [i (int c)]
                               (or (and (>= i 97) (<= i 122)) (and (>= i 65) (<= i 90))
                                   (contains? #{\* \! \? \< \> \= \_} c))))
            rest-ok (fn [c] (let [i (int c)]
                              (or (first-ok c) (and (>= i 48) (<= i 57))
                                  (contains? #{\- \+ \. \/} c))))]
        (and (pos? n) (first-ok (nth nm 0)) (every? rest-ok (subs nm 1))))))

(defn- desc-str-or-f [s] (if s (chez-str-lit s) "#f"))

(defn- desc-tagged [tag body] (str "(" tag " " body ")"))

(defn- desc-const [v]
  (cond
    (nil? v) "()"
    (keyword? v) (let [kns (namespace v) nm (name v)]
                   (if (and (nil? kns) (desc-kw-name-ok? nm))
                     nm
                     (desc-tagged "k" (str (desc-str-or-f kns) " " (chez-str-lit nm)))))
    (form-char? v) (str "#\\x" (format "%x" (form-char-code v)))
    (boolean? v) (if v "#t" "#f")
    (string? v) (chez-str-lit v)
    (and (number? v)
         (not (jolt.host/form-float-value? v))
         (not (jolt.host/form-bigdec-value? v))) (emit-const v)
    :else nil))

(defn- desc-all [f xs]
  (loop [xs (seq xs) acc []]
    (if xs
      (when-let [e (f (first xs))] (recur (next xs) (conj acc e)))
      acc)))

(defn- desc-coll [tag f xs]
  (when-let [es (desc-all f xs)]
    (str "(" tag (apply str (map (fn [e] (str " " e)) es)) ")")))

(declare form-desc)

(defn- with-desc-meta [form d]
  (when d
    (if-let [m (quoted-coll-meta form)]
      (when-let [md (form-desc m)]
        (desc-tagged "wm" (str d " " md)))
      d)))

(defn- sym-desc [form]
  (let [m (form-sym-meta form) sns (form-sym-ns form) nm (form-sym-name form)]
    (if (and m (pos? (count m)))
      (when-let [md (form-desc m)]
        (desc-tagged "ym" (str (desc-str-or-f sns) " " (chez-str-lit nm) " " md)))
      (if sns
        (str "#(" (chez-str-lit sns) " " (chez-str-lit nm) ")")
        (str "#(" (chez-str-lit nm) ")")))))

(defn- desc-sorted [items text-of]
  (binding [*quote-pool* nil *const-pool* nil]
    (map second (sort-by first (map (fn [x] [(text-of x) x]) items)))))

(defn form-desc [form]
  (cond
    (or (form-char? form) (form-literal? form)) (desc-const form)
    (form-sym? form) (sym-desc form)
    (form-set? form) (with-desc-meta form (desc-coll "s" form-desc (desc-sorted (form-set-items form) emit-quoted)))
    (form-list? form) (with-desc-meta form (desc-coll "l" form-desc (form-elements form)))
    (form-vec? form) (with-desc-meta form (desc-coll "v" form-desc (form-vec-items form)))
    (form-map? form) (with-desc-meta form
                       (desc-coll "m" form-desc
                                  (mapcat (fn [p] [(nth p 0) (nth p 1)]) (form-map-pairs form))))
    (emit-quoted-sourced form) nil
    (jolt.host/record-value-tag form) nil
    (and (map? form) (= :jolt/tagged (get form :jolt/type))) nil
    (map? form) (desc-coll "m" form-desc
                           (mapcat identity
                                   (desc-sorted (map (fn [k] [k (get form k)]) (keys form))
                                                (fn [p] (str (emit-quoted (nth p 0)) " "
                                                             (emit-quoted (nth p 1)))))))
    (vector? form) (desc-coll "v" form-desc form)
    (set? form) (desc-coll "s" form-desc (desc-sorted form emit-quoted))
    (seq? form) (desc-coll "l" form-desc form)
    :else nil))

(defn node-desc [n]
  (when-not (:site-id n)
    (case (:op n)
      :const (desc-const (:val n))
      :quote (binding [*quote-meta* true] (form-desc (:form n)))
      :the-var (desc-tagged "var" (str (if (= (:ns n) *desc-ns*) "#t" (chez-str-lit (:ns n)))
                                       " " (chez-str-lit (:name n))))
      :vector (desc-coll "v" node-desc (:items n))
      :set (when (distinct-const-keys? (:items n)) (desc-coll "s" node-desc (:items n)))
      :map (let [kvs (mapcat (fn [p] [(nth p 0) (nth p 1)]) (:pairs n))]
             (cond (unique-keyword-key-literal? n) (desc-coll "am" node-desc kvs)
                   (distinct-const-keys? (map first (:pairs n))) (desc-coll "m" node-desc kvs)
                   :else nil))
      nil)))

(defn desc-ns-file [ns ext]
  (str (str/replace (str/replace ns "." "/") "-" "_") ext))

(defn- desc-digits? [s]
  (and (pos? (count s))
       (every? (fn [c] (let [i (int c)] (and (>= i 48) (<= i 57)))) s)))

(defn- desc-top [ns tag es]
  (let [n (count es)
        tail? (and (>= n 6)
                   (= (nth es (- n 6)) "line") (= (nth es (- n 4)) "column")
                   (= (nth es (- n 2)) "file")
                   (desc-digits? (nth es (- n 5))) (desc-digits? (nth es (- n 3)))
                   (str/starts-with? (nth es (- n 1)) "\""))
        body (fn [xs] (apply str (map (fn [e] (str " " e)) xs)))]
    (if tail?
      (let [f (nth es (- n 1))
            f (cond (= f (chez-str-lit (desc-ns-file ns ".clj"))) "#t"
                    (= f (chez-str-lit (desc-ns-file ns ".cljc"))) "c"
                    :else f)]
        (str "(" tag (body (subvec es 0 (- n 6))) " . #(" (nth es (- n 5)) " "
             (nth es (- n 3)) " " f "))"))
      (str "(" tag (body es) ")"))))

(defn meta-desc [ns meta-expr meta]
  (binding [*desc-ns* ns]
    (if meta-expr
      (let [n meta-expr]
        (when (and (= :map (:op n)) (not (:site-id n)))
          (let [kvs (mapcat (fn [p] [(nth p 0) (nth p 1)]) (:pairs n))
                tag (cond (unique-keyword-key-literal? n) "am"
                          (distinct-const-keys? (map first (:pairs n))) "m"
                          :else nil)]
            (when tag
              (when-let [es (desc-all node-desc kvs)] (desc-top ns tag es))))))
      (cond
        (form-map? meta)
        (when-let [es (desc-all form-desc (mapcat (fn [p] [(nth p 0) (nth p 1)]) (form-map-pairs meta)))]
          (desc-top ns "m" es))
        (and (map? meta) (not= :jolt/tagged (get meta :jolt/type))
             (not (jolt.host/record-value-tag meta)))
        (when-let [es (desc-all form-desc
                                (mapcat identity
                                        (desc-sorted (map (fn [k] [k (get meta k)]) (keys meta))
                                                     (fn [p] (str (emit-quoted (nth p 0)) " "
                                                                  (emit-quoted (nth p 1)))))))]
          (desc-top ns "m" es))
        :else nil))))
