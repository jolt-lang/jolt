;;   Portions of this file are from Clojure's src/clj/clojure/core.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

;; clojure.core — collection tier. Pure, eager fns expressed as compositions of
;; already-frozen core primitives (reduce/assoc/get/conj/filter/vec/count/>=).
;; No host internals, no laziness, no macros — so they compile cleanly and stay
;; redefinable. Loaded after the seq tier; self-hosted in compile mode.
;;
;; Same migration rule as the seq tier (see 10-seq.clj): not in core-renames, no
;; internal callers, not used by the self-hosted compiler.

;; Tiny leaves first — fns below in this tier (and 25-sorted) use them.
(defn some? [x] (not (nil? x)))

(defn identity [x] x)

(defn constantly [x] (fn [& args] x))

;; neg? throws on non-numbers via <, as Clojure's Numbers.isNeg does.
(defn neg? [x] (< x 0))

;; even?/odd? stay host primitives: (filter even? ...) is idiomatic-hot and the
;; overlay versions cost an extra call layer per element (seq-pipe bench 4x).

;; Variadic bit ops — canonical Clojure arities folding the binary host op
;; (__bit-* seams). 2-arg call sites still compile to the native op via
;; the backend's native-ops table, so the binary fast path is unchanged.
(defn bit-and
  ([x y] (__bit-and x y))
  ([x y & more] (reduce __bit-and (__bit-and x y) more)))

(defn bit-or
  ([x y] (__bit-or x y))
  ([x y & more] (reduce __bit-or (__bit-or x y) more)))

(defn bit-xor
  ([x y] (__bit-xor x y))
  ([x y & more] (reduce __bit-xor (__bit-xor x y) more)))

(defn bit-and-not
  ([x y] (__bit-and-not x y))
  ([x y & more] (reduce __bit-and-not (__bit-and-not x y) more)))

;; The printing family, over two host seams: __write (push a string to *out*)
;; and __pr-str1 (render ONE value readably). The renderer itself stays host —
;; it's representation-coupled (pvec/phm/phs/sorted internals) and shared with
;; the hot str. print uses str semantics (unreadable), pr/pr-str readable;
;; println/prn append the newline. Defined this early because printf and the
;; print-str family below call them. (print-method as a real multimethod is a
;; separate project.)
;; One value, the common call, renders straight through: the variadic loop's
;; seq walk and string copies cost about as much as rendering a small value.
(defn pr-str
  ([] "")
  ([x] (__pr-str1 x))
  ([x & more]
   (loop [out (__pr-str1 x) s (seq more)]
     (if s
       (recur (str out " " (__pr-str1 (first s))) (next s))
       out))))

;; Each argument is its own write, and the space between two is an
;; (.append *out* \space) — the calls the reference's pr makes, which a Writer
;; bound to *out* sees one by one. The newline is an append too.
(defn pr [& xs]
  (loop [s (seq xs)]
    (when s
      (__pr-out (first s))
      (let [n (next s)]
        (when n (__append \space) (recur n)))))
  nil)

(defn prn [& xs] (apply pr xs) (__append "\n") (when *flush-on-newline* (flush)) nil)

;; print renders each arg non-readably (strings/chars unquoted) like str — except
;; nil, which prints as "nil" (str yields ""). Only the top-level arg needs the
;; guard; nil nested in a collection already renders as "nil" via the collection
;; printer.
;; print renders non-readably (__print1): a nested string is raw, unlike str/pr
;; which quote it. (print ["x"]) => [x], (str ["x"]) => ["x"].
;; Written piece by piece like pr; a character is appended, as the reference's
;; print-method for Character does when not printing readably (*print-dup*
;; makes it readable, so __print-out takes it then).
(defn print [& xs]
  (loop [s (seq xs)]
    (when s
      (let [x (first s)]
        (if (and (char? x) (not *print-dup*)) (__append x) (__print-out x)))
      (let [n (next s)]
        (when n (__append \space) (recur n)))))
  nil)

;; *flush-on-newline* is true by default, as on the JVM: a line-terminated write
;; reaches the writer under *out* rather than sitting in its buffer. That is what
;; makes (println …) through an OutputStreamWriter arrive at the stream beneath it.
(defn println [& xs] (apply print xs) (__append "\n") (when *flush-on-newline* (flush)) nil)

;; Transient accumulation (canonical JVM form): assoc! into a native-backed
;; scratch table per element, then persistent! bulk-builds the HAMT once —
;; instead of a fresh persistent assoc (full trie-path rebuild) per element.
;; A transient map canonicalizes collection keys (it is canon-keyed, like a
;; PHM), so counting/grouping by collection value still works across map reps.
(defn frequencies [coll]
  (persistent!
    (reduce (fn [counts x] (assoc! counts x (inc (get counts x 0)))) (transient {}) coll)))

;; Buckets are transient vectors, not persistent ones: the JVM form rebuilds the
;; bucket's persistent vector per element (conj (get ret k []) x), an O(log n)
;; trie path-rebuild + alloc per element — so a coarse grouping (few large
;; buckets) is bound on that conj, not the map build. Push onto a per-bucket
;; native array (O(1)) instead, then bulk-build the persistent map ONCE.
;; Distinct keys are recorded in a side vector so the buckets can be frozen in
;; place (no second map rebuild). A bucket's FIRST element is stored as a cheap
;; persistent [x]; only the second element promotes it to a transient — so an
;; all-singletons grouping pays no transient alloc, while any bucket that
;; actually grows rides the O(1) push. A key not equal to itself (##NaN) misses
;; on every lookup, so each occurrence gets its own [x] entry, as on the JVM;
;; the freeze pass misses on it too (nil), and its bucket is already persistent.
(defn group-by [f coll]
  (let [tm (transient {})
        ks (reduce (fn [ks x]
                     (let [k (f x)
                           b (get tm k)]
                       (if (nil? b)
                         (do (assoc! tm k [x]) (conj! ks k))
                         (if (vector? b)
                           (do (assoc! tm k (conj! (transient b) x)) ks)
                           (do (conj! b x) ks)))))
                   (transient []) coll)]
    (reduce (fn [_ k]
              (let [b (get tm k)]
                (if (or (nil? b) (vector? b)) nil (assoc! tm k (persistent! b)))))
            nil (persistent! ks))
    (persistent! tm)))

(defn not-empty [coll]
  (when (seq coll) coll))

(defn filterv [pred coll]
  (vec (filter pred coll)))

;; Greatest/least x by (k x). Canonical Clojure multi-arity: the first pair uses
;; strict < / > and the fold uses <= / >= — this exact ordering reproduces the
;; JVM IEEE-754 NaN behavior (e.g. (min-key identity 1 ##NaN) => ##NaN). > / <
;; throw on non-numbers, as Clojure does.
(defn max-key
  ([k x] x)
  ([k x y] (if (> (k x) (k y)) x y))
  ([k x y & more]
   (let [kx (k x) ky (k y)
         v (if (> kx ky) x y)
         kv (if (> kx ky) kx ky)]
     (loop [v v kv kv more more]
       (if (seq more)
         (let [w (first more) kw (k w)]
           (if (>= kw kv) (recur w kw (next more)) (recur v kv (next more))))
         v)))))

(defn min-key
  ([k x] x)
  ([k x y] (if (< (k x) (k y)) x y))
  ([k x y & more]
   (let [kx (k x) ky (k y)
         v (if (< kx ky) x y)
         kv (if (< kx ky) kx ky)]
     (loop [v v kv kv more more]
       (if (seq more)
         (let [w (first more) kw (k w)]
           (if (<= kw kv) (recur w kw (next more)) (recur v kv (next more))))
         v)))))

;; Function combinators (pure HOFs).
;; Fixed arities matching JVM clojure.core/juxt so 1-3 fn juxtapositions and
;; 0-3 arg calls avoid rest-seq, inner closure, mapv, transient, and apply.
(defn juxt
  ([f]
   (fn
     ([] [(f)])
     ([x] [(f x)])
     ([x y] [(f x y)])
     ([x y z] [(f x y z)])
     ([x y z & args] [(apply f x y z args)])))
  ([f g]
   (fn
     ([] [(f) (g)])
     ([x] [(f x) (g x)])
     ([x y] [(f x y) (g x y)])
     ([x y z] [(f x y z) (g x y z)])
     ([x y z & args] [(apply f x y z args) (apply g x y z args)])))
  ([f g h]
   (fn
     ([] [(f) (g) (h)])
     ([x] [(f x) (g x) (h x)])
     ([x y] [(f x y) (g x y) (h x y)])
     ([x y z] [(f x y z) (g x y z) (h x y z)])
     ([x y z & args] [(apply f x y z args) (apply g x y z args) (apply h x y z args)])))
  ([f g h & fs]
   (let [fs (cons f (cons g (cons h fs)))]
     (fn
       ([] (reduce (fn [acc f] (conj acc (f))) [] fs))
       ([x] (reduce (fn [acc f] (conj acc (f x))) [] fs))
       ([x y] (reduce (fn [acc f] (conj acc (f x y))) [] fs))
       ([x y z] (reduce (fn [acc f] (conj acc (f x y z))) [] fs))
       ([x y z & args] (reduce (fn [acc f] (conj acc (apply f x y z args))) [] fs))))))

;; The reference's every-pred and some-fn test predicates in a fixed order: for
;; the leading arities each predicate over every argument, (p1 x) (p1 y) (p2 x)
;; (p2 y); for the rest args each argument over every predicate. every-pa? and
;; some-pa are those and/or chains over a predicate list and an argument list,
;; in that order and short-circuiting where they do. some-pa answers as the or
;; does: the first truthy value, or else the last falsy one (false stays false).
(defn- every-pa? [ps args]
  (every? (fn [p] (every? p args)) ps))
(defn- some-pa [ps args]
  (loop [ps (seq ps) r nil]
    (if ps
      (let [p (first ps)
            v (loop [as (seq args) r r]
                (if as
                  (let [v (p (first as))] (if v v (recur (next as) v)))
                  r))]
        (if v v (recur (next ps) v)))
      r)))

;; The reference's every-pred, arity for arity: at least one predicate, each
;; returned fn named ep1/ep2/ep3/epn (its class, clojure.core$every_pred$ep1__N),
;; and the predicates tested in the same order.
(defn every-pred
  ([p]
     (fn ep1
       ([] true)
       ([x] (boolean (p x)))
       ([x y] (every-pa? [p] [x y]))
       ([x y z] (every-pa? [p] [x y z]))
       ([x y z & args] (boolean (and (ep1 x y z)
                                     (every? p args))))))
  ([p1 p2]
     (fn ep2
       ([] true)
       ([x] (every-pa? [p1 p2] [x]))
       ([x y] (every-pa? [p1 p2] [x y]))
       ([x y z] (every-pa? [p1 p2] [x y z]))
       ([x y z & args] (boolean (and (ep2 x y z)
                                     (every? #(every-pa? [p1 p2] [%]) args))))))
  ([p1 p2 p3]
     (fn ep3
       ([] true)
       ([x] (every-pa? [p1 p2 p3] [x]))
       ([x y] (every-pa? [p1 p2 p3] [x y]))
       ([x y z] (every-pa? [p1 p2 p3] [x y z]))
       ([x y z & args] (boolean (and (ep3 x y z)
                                     (every? #(every-pa? [p1 p2 p3] [%]) args))))))
  ([p1 p2 p3 & ps]
     (let [ps (cons p1 (cons p2 (cons p3 ps)))]
       (fn epn
         ([] true)
         ([x] (every? #(% x) ps))
         ([x y] (every-pa? ps [x y]))
         ([x y z] (every-pa? ps [x y z]))
         ([x y z & args] (boolean (and (epn x y z)
                                       (every? #(every? % args) ps))))))))

;; Expressed over reduce+reduced (like every?) so a chunked source drives reduce's
;; index loop. Returns the first truthy (pred x), or nil; reduced short-circuits on
;; the first match, keeping it lazy over infinite seqs.
(defn some [pred coll]
  (reduce (fn [_ x] (let [v (pred x)] (if v (reduced v) nil))) nil coll))

;; The reference's some-fn, arity for arity: each returned fn named
;; sp1/sp2/sp3/spn (its class, clojure.core$some_fn$sp1__N), the predicates tested
;; in the same order, and a no-match result the last predicate's own falsy value.
(defn some-fn
  ([p]
     (fn sp1
       ([] nil)
       ([x] (p x))
       ([x y] (some-pa [p] [x y]))
       ([x y z] (some-pa [p] [x y z]))
       ([x y z & args] (or (sp1 x y z)
                           (some p args)))))
  ([p1 p2]
     (fn sp2
       ([] nil)
       ([x] (some-pa [p1 p2] [x]))
       ([x y] (some-pa [p1 p2] [x y]))
       ([x y z] (some-pa [p1 p2] [x y z]))
       ([x y z & args] (or (sp2 x y z)
                           (some #(some-pa [p1 p2] [%]) args)))))
  ([p1 p2 p3]
     (fn sp3
       ([] nil)
       ([x] (some-pa [p1 p2 p3] [x]))
       ([x y] (some-pa [p1 p2 p3] [x y]))
       ([x y z] (some-pa [p1 p2 p3] [x y z]))
       ([x y z & args] (or (sp3 x y z)
                           (some #(some-pa [p1 p2 p3] [%]) args)))))
  ([p1 p2 p3 & ps]
     (let [ps (cons p1 (cons p2 (cons p3 ps)))]
       (fn spn
         ([] nil)
         ([x] (some #(% x) ps))
         ([x y] (some #(some-pa [%] [x y]) ps))
         ([x y z] (some #(some-pa [%] [x y z]) ps))
         ([x y z & args] (or (spn x y z)
                             (some #(some % args) ps)))))))

(defn not-any? [pred coll] (not (some pred coll)))

(defn not-every? [pred coll] (not (every? pred coll)))

(defn split-at [n coll] [(take n coll) (drop n coll)])

(defn split-with [pred coll] [(take-while pred coll) (drop-while pred coll)])

(defn qualified-keyword? [x] (and (keyword? x) (some? (namespace x))))
(defn simple-keyword? [x] (and (keyword? x) (nil? (namespace x))))
(defn qualified-symbol? [x] (and (symbol? x) (some? (namespace x))))
(defn simple-symbol? [x] (and (symbol? x) (nil? (namespace x))))

(defn ident? [x] (or (keyword? x) (symbol? x)))

(defn qualified-ident? [x] (or (qualified-symbol? x) (qualified-keyword? x)))

(defn simple-ident? [x] (or (simple-symbol? x) (simple-keyword? x)))

;; Numeric-tower predicates over the Chez tower (jolt has exact ints, ratios, and
;; flonums). ratio? = exact non-integer; rational? = exact (int or ratio). Built on
;; the jolt.host tower tests so they lower to the same code the native shims did.
;; decimal?/integer?/float?/int?/double? stay native (bigdec-extended or on the
;; compiler emit/inference path) — see predicates.ss.
(defn ratio? [x]
  (and (number? x) (jolt.host/exact? x) (jolt.host/rational-type? x) (not (integer? x))))
(defn rational? [x]
  (or (and (number? x) (jolt.host/exact? x)) (decimal? x)))
;; A Class value is what (class x) returns — a host class object. Record/type
;; ctor fns and name strings are not classes.
(defn class? [x] (if (jolt.host/class-object? x) true false))
;; list?: a list-marked cseq node or the empty list (). A lazy/vector-backed seq,
;; (rest list), (seq coll), (map …) are seqs but not lists. Not extended like
;; map?/set?/seq?, so it migrates cleanly.
(defn list? [x] (if (jolt.host/list? x) true false))
;; int? (22-coll), counted? (below) and interpose (40-lazy) are defined later.
(declare int? counted? interpose)
(defn nat-int? [x] (and (int? x) (>= x 0)))
(defn neg-int? [x] (and (int? x) (neg? x)))
(defn pos-int? [x] (and (int? x) (pos? x)))

(defn replicate [n x] (map (fn [_] x) (range n)))

;; Returns a seq (JVM does), nil when n<=0 or coll is empty.
(defn take-last [n coll]
  (let [c (vec coll) len (count c)]
    (when (and (pos? len) (pos? n)) (seq (subvec c (max 0 (- len n)))))))

;; The JVM definition: a lazy seq (() when empty), not a vector.
(defn drop-last
  ([coll] (drop-last 1 coll))
  ([n coll] (map (fn [x _] x) coll (drop n coll))))

(defn distinct?
  ([x] true)
  ([x y] (not (= x y)))
  ([x y & more]
   (if (not (= x y))
     (loop [s #{x y} xs more]
       (if xs
         (let [x (first xs)]
           (if (contains? s x) false (recur (conj s x) (next xs))))
         true))
     false)))

;; A vector input maps to a vector (eager); any other coll to a lazy seq — JVM
;; replace is type-preserving, not vector-always.
(defn replace
  ;; the transducer arity, as the reference's: map over the lookup
  ([smap] (map (fn [x] (get smap x x))))
  ([smap coll]
   (if (vector? coll)
     (mapv (fn [x] (get smap x x)) coll)
     (map (fn [x] (get smap x x)) coll))))

(defn bounded-count [n coll]
  (if (jolt.host/counted? coll)
    (count coll)
    (loop [i 0 s (seq coll)]
      (if (and s (< i n)) (recur (inc i) (next s)) i))))

;; the reducing fn returns proc's result, so a Reduced from proc short-circuits
(defn run! [proc coll] (reduce (fn [_ x] (proc x)) nil coll) nil)

(defn completing
  ([f] (completing f identity))
  ([f cf] (fn ([] (f)) ([x] (cf x)) ([x y] (f x y)))))

;; A double or float is Math/abs of its double value, as the reference's
;; DoubleOps answers: positive zero for -0.0, and a Double for a Float.
(defn abs [x]
  (if (float? x)
    (Math/abs (double x))
    (if (neg? x) (- 0 x) x)))

(defn NaN? [x]
  (if (number? x) (not (== x x)) (throw (ClassCastException. "NaN? requires a number"))))

;; No distinct host object / undefined types on Jolt.
(defn object? [x] false)
(defn undefined? [x] false)

(defn keyword-identical? [a b] (= a b))

;; Clojure 1.9: true for ANY argument incl. nil (used as a spec predicate).
(defn any? [x] true)

;; printf: print (no newline) the formatted string to *out*.
(defn printf [fmt & args] (print (apply format fmt args)))

;; bound?: every var has a root value. (jolt vars store the root in :root;
;; a nil-valued root reads as unbound — documented divergence.)
(defn bound? [& vars]
  (every? (fn [v] (some? (get v :root))) vars))

;; Run f with a frame of dynamic bindings installed; restore on exit.
(defn with-bindings* [binding-map f & args]
  (push-thread-bindings binding-map)
  (try
    (apply f args)
    (finally (pop-thread-bindings))))

;; Capture the CURRENT thread bindings; the returned fn re-installs them
;; around every call (binding conveyance — Clojure's bound-fn*).
(defn bound-fn* [f]
  (let [bs (get-thread-bindings)]
    (fn [& args] (apply with-bindings* bs f args))))

(defn thread-bound? [& vars]
  (every? (fn [v] (__thread-bound? v)) vars))

;; key/val of a non-entry: the reference casts to Map$Entry, so nil is a
;; NullPointerException and anything else a ClassCastException.
(defn- entry-cast-throw [e]
  (throw (if (nil? e)
           ;; Named, not empty: an empty message reports as
           ;; "Unhandled exception (NullPointerException): " and stops, leaving
           ;; out the one fact the reader needs.
           (NullPointerException. "nil where a java.util.Map$Entry is required")
           (ClassCastException. (str "class " (.getName (class e)) " cannot be cast to class java.util.Map$Entry")))))
(defn key [e] (if (map-entry? e) (nth e 0) (entry-cast-throw e)))
(defn val [e] (if (map-entry? e) (nth e 1) (entry-cast-throw e)))

;; --- Ad-hoc hierarchies (stage 3) — Clojure's canonical pure-map port. -----
;; A hierarchy is {:parents {tag #{parents}} :ancestors {tag #{all}}
;; :descendants {tag #{all}}}. The 3-arity forms are PURE; the 1/2-arity forms
;; operate on the private global hierarchy atom. Multimethod dispatch
;; (evaluator defmulti-setup) calls isa? through the interned var.
;;
;; Ported from clojure.core with the reference's argument assertions and throw
;; contracts intact — bad shapes throw exactly where they do there (a non-map h
;; fails on the (parent-map tag) call, invalid tags fail the asserts). The class
;; arms answer through the host class graph (jolt.host/class-* seams).

(defn make-hierarchy []
  {:parents {} :descendants {} :ancestors {}})

(def ^:private global-hierarchy (atom (make-hierarchy)))

(defn- hier-assert [ok form]
  (when-not ok (throw (new AssertionError (str "Assert failed: " form)))))

;; a hierarchy tag naming a class — a class value, or the name string of a class
;; the host graph models (jolt classes are their name strings).
(defn- class-tag? [tag] (if (jolt.host/class-value? tag) true false))

(defn isa?
  ([child parent] (isa? (deref global-hierarchy) child parent))
  ([h child parent]
   (let [anc (get h :ancestors)]
    (or (= child parent)
        ;; JVM class assignability (Object root + modeled clojure.lang/java.* ancestry),
        ;; so a class-keyed multimethod / (isa? (class x) C) dispatches like the JVM.
        (jolt.host/class-isa? child parent)
        (contains? (get anc child #{}) parent)
        ;; a hierarchy relationship established on one of a class's supers. None
        ;; can be when the hierarchy derives nothing, as the global one usually
        ;; doesn't: print-method's lookup asks this of every class it sees.
        (and (seq anc)
             (class-tag? child)
             (some (fn [s] (contains? (get anc s #{}) parent))
                   (jolt.host/class-supers child)))
        (and (vector? parent) (vector? child)
             (= (count parent) (count child))
             (loop [ret true i 0]
               (if (or (not ret) (= i (count parent)))
                 ret
                 (recur (isa? h (nth child i) (nth parent i)) (inc i)))))))))

(defn parents
  ([tag] (parents (deref global-hierarchy) tag))
  ([h tag] (not-empty
            (let [tp (get (get h :parents) tag)]
              (if (class-tag? tag)
                (into (set (jolt.host/class-bases tag)) tp)
                tp)))))

(defn ancestors
  ([tag] (ancestors (deref global-hierarchy) tag))
  ([h tag] (not-empty
            (let [ta (get (get h :ancestors) tag)]
              (if (class-tag? tag)
                ;; the class's own ancestry plus hierarchy relationships derived
                ;; on the class or any of its supers
                (let [superclasses (set (jolt.host/class-supers tag))]
                  (reduce into superclasses
                          (cons ta (map (fn [s] (get (get h :ancestors) s))
                                        superclasses))))
                ta)))))

(defn descendants
  ([tag] (descendants (deref global-hierarchy) tag))
  ([h tag] (if (class-tag? tag)
             (throw (new UnsupportedOperationException "Can't get descendants of classes"))
             (not-empty (get (get h :descendants) tag)))))

(defn derive
  ([tag parent]
   (hier-assert (namespace parent) "(namespace parent)")
   (hier-assert (or (class-tag? tag)
                    (and (or (keyword? tag) (symbol? tag)) (namespace tag)))
                "(or (class? tag) (and (instance? clojure.lang.Named tag) (namespace tag)))")
   (swap! global-hierarchy derive tag parent) nil)
  ([h tag parent]
   (hier-assert (not= tag parent) "(not= tag parent)")
   (hier-assert (or (class-tag? tag) (keyword? tag) (symbol? tag))
                "(or (class? tag) (instance? clojure.lang.Named tag))")
   (hier-assert (or (keyword? parent) (symbol? parent))
                "(instance? clojure.lang.Named parent)")
   (let [tp (get h :parents)
         td (get h :descendants)
         ta (get h :ancestors)
         tf (fn [m source sources target targets]
              (reduce (fn [ret k]
                        (assoc ret k
                               (reduce conj (get targets k #{})
                                       (cons target (targets target)))))
                      m (cons source (sources source))))]
     (or
      (when-not (contains? (tp tag) parent)
        (when (contains? (ta tag) parent)
          (throw (new Exception (str tag " already has " parent " as ancestor"))))
        (when (contains? (ta parent) tag)
          (throw (new Exception (str "Cyclic derivation: " parent " has " tag " as ancestor"))))
        {:parents (assoc tp tag (conj (get tp tag #{}) parent))
         :ancestors (tf ta tag td parent ta)
         :descendants (tf td parent ta tag td)})
      h))))

(defn underive
  ([tag parent] (swap! global-hierarchy underive tag parent) nil)
  ([h tag parent]
   (let [parent-map (get h :parents)
         childs-parents (if (parent-map tag)
                          (disj (parent-map tag) parent)
                          #{})
         new-parents (if (not-empty childs-parents)
                       (assoc parent-map tag childs-parents)
                       (dissoc parent-map tag))
         deriv-seq (mapcat (fn [e] (cons (key e) (interpose (key e) (val e))))
                           (seq new-parents))]
     (if (contains? (parent-map tag) parent)
       (reduce (fn [p [t pr]] (derive p t pr))
               (make-hierarchy) (partition 2 deriv-seq))
       h))))

;; --- pure-over-core leaves expressed off the host primitives -----------------

;; Representation predicates over the overlay's own predicates.
(defn sequential? [x] (or (vector? x) (seq? x)))
(defn associative? [x] (or (map? x) (vector? x)))
(defn counted? [x]
  ;; a String is not Counted on the JVM (count works via CharSequence, not O(1))
  (or (vector? x) (map? x) (set? x) (list? x)))
(defn indexed? [x] (vector? x))
;; sorted? is defined by the next tier (25-sorted) — declared here so this
;; tier compiles (forward references are analysis errors).
(declare sorted?)

(defn reversible? [x] (or (vector? x) (sorted? x)))
(defn seqable? [x]
  (if (or (nil? x) (coll? x) (string? x) (jolt.host/array-value? x)) true false))

;; direct identity checks, not (or (true? x) (false? x)): the seed compiles with
;; var-cache off, so those were two per-call name-resolved var calls each doing a
;; mixed-type = through the arm walk — boolean? on a keyword measured 801ns
;; against the JVM's 8. identical? lowers to eq?.
(defn boolean? [x] (or (identical? true x) (identical? false x)))
(defn double? [x] (and (number? x) (not (integer? x))))
(defn float? [x] (double? x))
(defn infinite? [x] (and (number? x) (or (= x ##Inf) (= x ##-Inf))))

;; qualified-/simple- keyword?/symbol? moved above qualified-ident? (forward
;; references are analysis errors).


;; realized?: defined on the pending types only (delay/lazy-seq/future read
;; Tagged-value predicates. The constructors (atom/volatile!/...) are host
;; primitives, but every tagged value carries its kind under :jolt/type (records
;; under :jolt/deftype), reachable via get — which is nil on non-tables — so the
;; predicates are pure over get.
(defn atom? [x]               (= (get x :jolt/type) :jolt/atom))
(defn volatile? [x]           (= (get x :jolt/type) :jolt/volatile))
(defn reader-conditional? [x] (= (get x :jolt/type) :jolt/reader-conditional))
(defn tagged-literal? [x]     (= (get x :jolt/type) :jolt/tagged-literal))
(defn record? [x]             (some? (get x :jolt/deftype)))
(defn uuid? [x]               (= (get x :jolt/type) :jolt/uuid))
(defn char? [x]               (= (get x :jolt/type) :jolt/char))

;; their realization slot; promises/atoms always-realized), error otherwise.
(defn realized? [x]
  (cond
    (delay? x) (boolean (get x :realized))
    (future? x) (boolean (get x :cached))
    (= :jolt/lazy-seq (get x :jolt/type)) (boolean (get x :realized))
    (atom? x) true
    ;; name the class, never the value — an error message must not render an
    ;; arbitrary (possibly infinite) argument.
    :else (throw (ClassCastException. (str "realized? not supported on: " (class x))))))

(defn force [x] (if (delay? x) (deref x) x))

;; pop: vectors drop the last element, lists/seqs the first; empty pops throw.
(defn pop [coll]
  (cond
    (nil? coll) nil
    (vector? coll)
      (if (zero? (count coll)) (throw (IllegalStateException. "Can't pop empty vector"))
        ;; the pop primitive, NOT subvec: subvec stamps its result as a
        ;; SubVector (issue #629), and popping a plain vector must answer a
        ;; plain vector — jolt.host/pop preserves the input's class and meta.
        (jolt.host/pop coll))
    (seq? coll)
      (if (nil? (seq coll)) (throw (IllegalStateException. "Can't pop empty list"))
        (rest coll))
    :else (throw (ClassCastException. (str "pop not supported on: " coll)))))

;; doall/dorun: realization boundaries. dorun walks (optionally at most n
;; steps); doall walks then returns coll.
(defn dorun
  ([coll]
   (loop [s (seq coll)]
     (when s (recur (next s)))))
  ([n coll]
   (loop [n n s (seq coll)]
     (when (and s (pos? n)) (recur (dec n) (next s))))))

(defn doall
  ([coll] (dorun coll) coll)
  ([n coll] (dorun n coll) coll))

;; spread: (spread [1 2 [3 4]]) => (1 2 3 4) — list*'s variadic helper
;; (private in Clojure).
(defn- spread [arglist]
  (cond
    (nil? arglist) nil
    (nil? (next arglist)) (seq (first arglist))
    :else (cons (first arglist) (spread (next arglist)))))

;; list*: cons the leading args onto the final seq argument.
(defn list*
  ([args] (seq args))
  ([a args] (cons a args))
  ([a b args] (cons a (cons b args)))
  ([a b c args] (cons a (cons b (cons c args))))
  ([a b c d & more]
   (cons a (cons b (cons c (cons d (spread more)))))))

;; print-str family: print/println/prn into a captured *out*.
(defn print-str [& xs] (__with-out-str (fn* [] (apply print xs))))
(defn println-str [& xs] (__with-out-str (fn* [] (apply println xs))))
(defn prn-str [& xs] (__with-out-str (fn* [] (apply prn xs))))

