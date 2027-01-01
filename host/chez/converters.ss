;; converters + string ops — host-coupled natives def-var!'d into clojure.core,
;; resolved in prelude mode. Loaded last (after jolt-pr-str), since `str` reuses
;; the printer. int/long truncate toward zero to an exact integer; compare returns
;; an exact -1/0/1; double yields a flonum.

;; str rendering for the value types not handled by the fast arms below. A host
;; shim loaded later (records, host-table, inst-time, …) registers an arm with
;; register-str-render! instead of set!-wrapping jolt-str-render-one — the arms
;; are type-disjoint, so the full behavior is the base arms here plus the
;; registry, gathered in one place rather than scattered across a set! chain.
;; Newest registration is checked first (matches the old outermost-wins order).
(define str-render-registry '())   ; list of (pred . render), checked front-to-back
(define (register-str-render! pred render)
  (pr-arm-reject-fast-type! 'register-str-render! pred)
  (set! str-render-registry (cons (cons pred render) str-render-registry)))

;; A rendering decided by WHICH object v is, ahead of the registry walk: the
;; string, or #f. The registry is newest-first and linear, so a type whose arm
;; was registered early pays for every arm after it; this answers by a pointer
;; test before any of them. The java layer's enum model installs it.
(define str-render-by-identity (lambda (v) #f))
(define (set-str-render-by-identity! f) (set! str-render-by-identity f))

;; str: nil -> "", string raw, char bare (not \c), regex -> raw source, a
;; registered host type via its arm, else the printer (which renders collections
;; with readable elements).
(define (jolt-str-render-one v)
  (cond
    ((jolt-nil? v) "")
    ((string? v) v)
    ((char? v) (string v))
    ((regex-t? v) (regex-t-source v))
    ;; str/print render the infinities and NaN long-form (Clojure .toString),
    ;; unlike the -e printer's inf/-inf/nan.
    ((and (flonum? v) (fl= v +inf.0)) "Infinity")
    ((and (flonum? v) (fl= v -inf.0)) "-Infinity")
    ((and (flonum? v) (not (fl= v v))) "NaN")
    ;; a symbol stringifies to its name (JVM Symbol.toString returns the interned
    ;; name), so (str sym) of a no-ns symbol is the SAME string object the symbol
    ;; holds — code that compares those by identity (core.logic's non-unique lvar
    ;; equality) depends on it.
    ((symbol-t? v)
     (let ((ns (symbol-t-ns v)))
       (if (or (not ns) (jolt-nil? ns))
           (symbol-t-name v)
           (string-append ns "/" (symbol-t-name v)))))
    ;; a keyword and a fixnum are the next most common str operands after
    ;; strings (a keyword's name in a key, a count in a message), and both
    ;; used to reach the full printer below: 78 ns for (str s :k). Rendered
    ;; here exactly as the printer does — the keyword form is the one
    ;; keyword-direct-emit (backend) spells for .toString.
    ((keyword-t? v)
     (let ((ns (keyword-t-ns v)))
       (if ns
           (string-append ":" ns "/" (keyword-t-name v))
           (string-append ":" (keyword-t-name v)))))
    ((fixnum? v) (jolt-fixnum->string v))
    ;; numbers and booleans reach the printer without an arm ever claiming them
    ;; (pr-fast-type?, rt.ss); the cases above already cover the rest of that set.
    ((pr-fast-type? v) (jolt-pr-str v))
    ((str-render-by-identity v))
    (else
     (let loop ((rs (print-arms-for 2 str-render-registry v)))
       (cond
         ((null? rs) (jolt-pr-str v))
         (((caar rs) v) ((cdar rs) v))
         (else (loop (cdr rs))))))))
;; print/println render via the SAME readable renderer as pr, with string/char
;; quoting off: the JVM's print is (binding [*print-readably* nil] (pr ...)).
;; jolt-pr-readable already consults *print-readably* for strings (printing.ss)
;; and chars (jolt-char->string) at every nesting depth, so overriding it here
;; makes (print ["s" \a 2M]) render [s a 2M] while numbers, regexes, uuids and
;; the infinities keep their readable form — one renderer, not a per-type print
;; registry. nil renders "nil" via the readable base. The override is a virtual
;; register (rt.ss), not a thread binding: two ~1ns vreg writes per value instead
;; of a pmap alloc + fold + two thread-parameter writes. Saved/restored so
;; nesting composes, inside dynamic-wind so an un-restored override cannot leak
;; non-readable rendering into every later pr in this thread if the renderer
;; throws.
(define (jolt-print-one v)
  ;; masked at its far edge (locks.ss), so an interrupt cannot leave the thread
  ;; printing non-readably. The restore is a store, so the plain after-thunk.
  (let ((prev (virtual-register jolt-vreg-print-readably)) (lv (jolt-locks-held)))
    (jolt-locks-enter!)
    (dynamic-wind
      (lambda () (set-virtual-register! jolt-vreg-print-readably #f))
      (jolt-masked-body (lambda () (jolt-pr-readable v)))
      (jolt-masked-after lv (set-virtual-register! jolt-vreg-print-readably prev)))))
;; seq.ss jolt-cast-throw for core fns written in Clojure: (cast-throw x "java.lang.Class" npe).
(def-var! "jolt.host" "cast-throw" jolt-cast-throw)
(def-var! "clojure.core" "__print1" jolt-print-one)

;; str: a top-level string/scalar renders as jolt-str-render-one (raw string,
;; "Infinity"…), but a COLLECTION renders as its readable form — nested strings
;; are QUOTED ((str ["x"]) => "[\"x\"]"), matching the JVM (a collection's
;; toString is readable). jolt-pr-readable resolves at call time.
;; A host type whose own toString must win over the rendering below — set by
;; records-dispatch.ss for a deftype/record that declares one. Returns the string, or #f to
;; fall through. Kept as one hook rather than a registry arm because the arms are
;; only reached for values no branch here claims, and a record is claimed.
(define str-tostring-hook #f)
(define (set-str-tostring-hook! f) (set! str-tostring-hook f))
;; A collection's rendering: readable, unless the java layer replaces it with one
;; that follows *print-dup* (io-streams.ss).
(define str-coll-render (lambda (v) (jolt-pr-readable v)))
(define (set-str-coll-render! f) (set! str-coll-render f))
(define (jolt-str-one v)
  (let ((own (and str-tostring-hook (str-tostring-hook v))))
    (cond
      ((string? own) own)
      ((or (pvec? v) (pmap? v) (pset? v) (cseq? v) (empty-list-t? v) (jolt-lazyseq? v))
       (str-coll-render v))
      (else (jolt-str-render-one v)))))
;; A string renders as itself. jolt-str-one asks the toString hook first, but
;; that hook only ever answers for a record, so a string can skip
;; it and the type cond behind it: strings are most of what str is handed.
(define (jolt-str-piece v) (if (string? v) v (jolt-str-one v)))
;; String.valueOf(Object): "null" for nil, else its toString. The java layer
;; renders a value through this or jolt-str-piece ("" for nil), never through
;; jolt-str-render-one, whose collections print as print does, strings bare
;; (the strrender gate).
(define (java-string-of v)
  (cond ((string? v) v) ((fixnum? v) (jolt-fixnum->string v)) ((jolt-nil? v) "null") (else (jolt-str-one v))))
;; Fixed entries for two and three arguments — the arities library code
;; actually writes — build the result in one string-append with no rest list,
;; no accumulator and no reverse. The variadic entry keeps its shape. Measured
;; 56 ns against string-append's 1 ns for (str s "!") before this.
;; Is X a surrogate unit (values.ss jsurr)? A string, nearly every str argument,
;; answers with one inline type test.
(define-syntax str-unit?
  (syntax-rules () ((_ x) (let ((v x)) (and (not (string? v)) (jsurr? v))))))
;; The strings of a list as one. string-append takes them as arguments, on the
;; stack, and works through them recursively: a few million, from (apply str xs) or
;; a str/replace with as many matches, passed the stack limit (rt.ss
;; jolt-install-stack-limit!). A long list is copied piece by piece instead.
(define (strings-append strs)
  (let count ((l strs) (n 0) (len 0))
    (cond ((pair? l) (count (cdr l) (fx+ n 1) (fx+ len (string-length (car l)))))
          ((fx<? n 1000) (apply string-append strs))
          (else (let ((out (make-string len)))
                  (let copy ((l strs) (at 0))
                    (if (null? l)
                        out
                        (let ((m (string-length (car l))))
                          (sa-string-copy-range! out at (car l) 0 m)
                          (copy (cdr l) (fx+ at m))))))))))
(define jolt-str
  (case-lambda
    (() "")
    ;; single arg returns its rendering directly (no string-append copy), so
    ;; (str sym) hands back the symbol's own name string — JVM (str x) is
    ;; x.toString(), and core.logic's non-unique lvar equality compares those by
    ;; identity.
    ((a) (jolt-str-one a))                ; a lone unit renders U+FFFD itself
    ;; A surrogate unit argument (a (char 0xD83D)) joins with the one after it:
    ;; only a unit can start a pair, so the test is on every argument but the
    ;; last, behind string? so a string argument pays one inline type test.
    ((a b) (if (str-unit? a)
               (jolt-str-units (list a b))
               (string-append (jolt-str-piece a) (jolt-str-piece b))))
    ((a b c) (if (or (str-unit? a) (str-unit? b))
                 (jolt-str-units (list a b c))
                 (string-append (jolt-str-piece a) (jolt-str-piece b) (jolt-str-piece c))))
    ((a b c . rest)
     (if (or (str-unit? a) (str-unit? b) (str-unit? c))
         (jolt-str-units (cons a (cons b (cons c rest))))
         (let loop ((xs rest) (acc (list (jolt-str-piece c) (jolt-str-piece b) (jolt-str-piece a))))
           (cond
             ((null? xs) (strings-append (reverse acc)))
             ((str-unit? (car xs)) (jolt-str-units (cons a (cons b (cons c rest)))))
             (else (loop (cdr xs) (cons (jolt-str-piece (car xs)) acc)))))))))
;; str over arguments among which are surrogate units: a high unit directly
;; followed by a low one is the astral character they spell; any other unit is
;; U+FFFD (its str-render, surrogates.ss), since a jolt string holds code points.
(define (jolt-str-units xs)
  (let loop ((xs xs) (acc '()))
    (cond
      ((null? xs) (strings-append (reverse acc)))
      ((and (jsurr-high? (car xs)) (pair? (cdr xs)) (jsurr-low? (cadr xs)))
       (loop (cddr xs)
             (cons (string (surrogates->char (jsurr-unit (car xs)) (jsurr-unit (cadr xs)))) acc)))
      (else (loop (cdr xs) (cons (jolt-str-piece (car xs)) acc))))))

;; jolt indices are flonums; substring etc. need exact ints. A fixnum is already
;; one — this sits on the proven-string .charAt/.substring path, so it must not
;; call anything for the common case. Anything else is the int/long parameter
;; cast a host method's argument takes (jnum->exact): a double goes through
;; RT.longCast, so NaN is 0 and an infinity is the JVM's "Value out of range"
;; rather than Chez's exact error.
(define (jolt->idx n) (if (fixnum? n) n (jnum->exact n)))
;; String.charAt and every CharSequence charAt over a string's characters
;; (StringBuilder reads its buffer through the same check): an index outside
;; [0, length) is the JVM's StringIndexOutOfBoundsException with its message,
;; not Chez's string-ref error.
(define (char-index-oob i n)
  (index-int-check! i)                  ; an int parameter: RT.intCast first
  (throw-jvm 'StringIndexOutOfBoundsException
             (string-append "Index " (number->string i) " out of bounds for length "
                            (number->string n))))

;; The bounds every (offset, len) region shares, reported the way the JVM reports
;; them: the half-open range that was asked for, against the length there was.
;; WHO is the exception class, which the JDK picks per call site and jolt follows
;; — StringBuilder.append(char[],off,len) raises the plain IndexOutOfBounds,
;; .insert and String.valueOf the StringIndexOutOfBounds that extends it.
(define (jvm-range-check who len off end)
  ;; generic comparisons, not fx: an offset a caller got wrong can be any integer,
  ;; and a bignum must report as the out-of-range index it is rather than fault
  ;; inside a fixnum primitive
  (when (or (< off 0) (> off end) (> end len))
    (throw-jvm who
               (string-append "Range [" (number->string off) ", " (number->string end)
                              ") out of bounds for length " (number->string len)))))

;; An in-range fixnum index -- every (.charAt s i) a scanner makes -- reads
;; before the jolt->idx coercion, which is an out-of-line call (7.6 -> ~3 ns).
(define (jolt-char-at s i)
  (if (and (fixnum? i) (fx>=? i 0) (fx<? i (string-length s)))
      (string-ref s i)
      (jolt-char-at-coerced s i)))
(define (jolt-char-at-coerced s i)
  (let ((i (jolt->idx i)))
    (if (and (fixnum? i) (fx>=? i 0) (fx<? i (string-length s)))
        (string-ref s i)
        (char-index-oob i (string-length s)))))

;; Chez's `substring` walks the span a character at a time; allocating the result
;; and asking for the block move is ~3.7x faster for the spans a parser, a reader
;; or a splitter cuts. Measured on Chez 10.4.1 / x86_64, 2048 chars out of 4300:
;; `substring` 4.27us, `(make-string n)` + `string-copy!` 1.17us — and the
;; make-string alone is 1.29us of that, so the copy itself is free and what the
;; primitive spends is the per-character loop. Out of range is String.substring's
;; StringIndexOutOfBoundsException, with its message. The copy goes through the
;; adapter's sa-string-copy-range! rather than a raw string-copy!: this file is
;; shared with the Gambit host, whose R7RS string-copy! takes the same five
;; arguments in the opposite direction.
(define (jolt-substr s start end)
  (if (and (fixnum? start) (fixnum? end)
           (fx>=? start 0) (fx<=? start end) (fx<=? end (string-length s)))
      (let ((d (make-string (fx- end start))))
        (sa-string-copy-range! d 0 s start end)
        d)
      (begin
        (index-int-check! start)
        (index-int-check! end)
        (jvm-range-check 'StringIndexOutOfBoundsException (string-length s) start end)
        (substring s start end))))

;; clojure.string/escape. Invoke cmap once per character, but keep each run
;; of unchanged text as one piece. Joining the raw replacements with str's
;; renderer also lets adjacent surrogate Character values form a pair.
(define (str-escape-by input cmap)
  (let* ((s (jolt-need-string input)) (n (string-length s)))
    (define (save-span start end pieces)
      (if (fx=? start end) pieces (cons (substring s start end) pieces)))
    (let loop ((i 0) (start 0) (pieces '()))
      (if (fx=? i n)
          (if (null? pieces)
              (string-copy s)
              (let ((parts (reverse (save-span start n pieces))))
                (if (for-all string? parts) (strings-append parts) (jolt-str-units parts))))
          (let ((rep (jolt-invoke1 cmap (string-ref s i))) (next (fx+ i 1)))
            (if (jolt-truthy? rep)
                (loop next next (cons rep (save-span start i pieces)))
                (loop next start pieces)))))))
(def-var! "clojure.core" "__str-escape-by" str-escape-by)

;; case-lambda, not `. end`: a rest-arg list allocated on every call is most of
;; what a one-character (subs txt i (inc i)) costs, and a parser does that per
;; input position.
;; A nil s answers nil, as clojure.string's fns do (nil-punning; the JVM
;; throws NullPointerException, a :permissive divergence). The indices are not
;; looked at then, as (get nil k) does not look at k.
;; An int parameter of a String method, which RT.intCast reads.
(define (subs-idx n)
  (cond ((fixnum? n) n)
        ((or (number? n) (jfloat? n) (jolt-num-slow? n)) (jolt->idx n))
        (else (jolt-nth-index-throw n))))
(define jolt-subs
  (case-lambda
    ((s start)
     (if (jolt-nil? s)
         jolt-nil
         (let ((s (jolt-need-string s)))
           (jolt-substr s (subs-idx start) (string-length s)))))
    ((s start end)
     (if (jolt-nil? s)
         jolt-nil
         (let ((s (jolt-need-string s)))
           (jolt-substr s (subs-idx start) (subs-idx end)))))))

;; natives-array.ss supplies the backing vector of a reference array for vec
;; and sort. Hosts without that shim take the usual seq path.
(define ref-array-backing (lambda (coll) #f))

;; vec: a pvec from any seqable. A vector comes back as itself minus its
;; metadata — clojure.core/vec's (with-meta coll nil) — so it is a copy only when
;; it carried some. A map entry is the exception: MapEntry is not IObj, so vec
;; takes LazilyPersistentVector.create's path there and answers a plain
;; PersistentVector of the two slots. The entry is a pvec of kind #t here, and
;; used to come back as itself — still a MapEntry to `class` and `instance?`.
;; A vec built from a non-vector is a fresh one even when empty, as
;; LazilyPersistentVector.create's is on the JVM, so only the literal [] and
;; (vector) are the shared empty vector: (identical? (vec nil) []) is false there.
(define (jolt-vec coll)
  (cond
    ((jolt-nil? coll) (make-pvec (vector)))
    ((pvec? coll)
     (cond ((eq? (pvec-ent coll) #t) (pvec-with-ent coll #f))
           ((eq? (pvec-meta coll) jolt-nil) coll)
           (else (coll-with-meta coll jolt-nil))))
    ((string? coll) (make-pvec (list->vector (string->list coll))))
    ;; JVM vec can share a short Object[] as its tail. Keep jolt's snapshot
    ;; semantics by copying before make-pvec retains that tail. For longer
    ;; arrays pv-build-trie already copies every chunk.
    ((ref-array-backing coll)
     => (lambda (v)
          (make-pvec (if (fx<=? (vector-length v) pv-width) (sa-vector-copy v) v))))
    ;; a source that drives its own reduce (IReduce/IReduceInit deftype or
    ;; reify) builds the vector by reduction, like LazilyPersistentVector. As
    ;; PersistentVector.create(IReduceInit) does, the vector is the transient the
    ;; reduction conjoined into, whatever the reduce answers: an eduction ending
    ;; in halt-when answers the halting value, and vec still gets the elements.
    ;; The reduce is user code, which is handed the accumulator and can capture
    ;; a continuation, so it is a fun transient (seq.ss), which every op leaves
    ;; as it was: resuming sees the elements as they were. The last one the fold
    ;; built stands in for the JVM's transient when the reduce answers something
    ;; else.
    ((iface-method coll "reduce" 3)
     (let* ((fm (make-fun-mat fun-items->pvec empty-pvec #f #f))
            (step (fun-step fm into-fun-identity jolt-conj!))
            (init (make-fun-pending fm))
            (last init)
            (r (jolt-reduce (lambda (acc x) (let ((a (step acc x))) (set! last a) a)) init coll)))
       (jolt-persistent!
        (cond ((fun-transient? r) r)
              ((and (jolt-reduced? r) (fun-transient? (jolt-reduced-val r))) (jolt-reduced-val r))
              (else last)))))
    ((cseqn? coll) (make-pvec (cseqn->vector coll)))
    ((or (cseq? coll) (jolt-lazyseq? coll)) (runs->pvec (seq-gather-runs (jolt-seq coll))))
    ;; an Iterable that is no ISeq gives its iterator's elements
    ;; (records-dispatch.ss), as LazilyPersistentVector.create reads them
    ((and (not (jolt-seq? coll)) (or (iterable->list coll) (type->array-list coll)))
     => (lambda (xs) (make-pvec (list->vector xs))))
    (else (check-to-array coll)
          (make-pvec (list->vector (or (and jolt-reduce-elems-hook (jolt-reduce-elems-hook coll))
                                       (seq->list coll)))))))
;; RT.toArray's refusal, which vec and to-array make of a value they cannot walk.
(define (check-to-array coll)
  (unless (or (pvec? coll) (cseq? coll) (jolt-lazyseq? coll) (pmap? coll) (pset? coll) (string? coll)
              (jolt-nil? coll) (jolt-truthy? (jolt-invoke1 (var-deref "clojure.core" "seqable?") coll)))
    (to-array-refuse coll)))
(define (to-array-refuse coll)
  (throw-jvm (quote RuntimeException)
             (string-append "Unable to convert: class " (jolt-class-label coll) " to Object[]")))

;; The one-argument string spelling splits on the FIRST slash, except at
;; either end: this is that slash's index, or #f. A macro, and each caller
;; applies its own interner, so (keyword "x") still calls keyword directly: a split procedure
;; that took the interner cost every one-argument string keyword ~1.5ns, and
;; binding it to a local ~0.5ns. Gambit expands syntax-rules without hygiene,
;; so the operand is evaluated, once, before the macro binds a name of its own.
(define-syntax keyword-split-index
  (syntax-rules ()
    ((_ str)
     (let ((a str))
       (let loop ((i 0))
         (cond ((>= i (string-length a)) #f)
               ((char=? (string-ref a i) #\/) (and (> i 0) (< i (- (string-length a) 1)) i))
               (else (loop (+ i 1)))))))))

;; Per-arity clauses: a rest list cost every (keyword ...) call an allocation
;; and two length walks, which showed in symbol->keyword loops.
(define jolt-keyword
  (case-lambda
    ((a)
       (cond
         ((jolt-nil? a) jolt-nil)
         ((keyword? a) a)
         ;; a 1-arg string splits on the FIRST "/" into ns/name:
         ;; (keyword "x/y") => :x/y with ns "x" — destructure's {:keys [x/y]} builds
         ;; the key this way, so without the split the namespaced key never matches.
         ((string? a)
          (let ((si (keyword-split-index a)))
            (if si
                (keyword (substring a 0 si) (substring a (+ si 1) (string-length a)))
                (keyword #f a))))
         ((jolt-symbol? a)
          (let ((ns (symbol-t-ns a)))
            (keyword (if (or (jolt-nil? ns) (not ns) (eq? ns '())) #f ns) (symbol-t-name a))))
         (else jolt-nil)))
    ;; #f is the runtime's own "no namespace" (what keyword-t-ns and symbol-t-ns
    ;; hold), so host callers pass it straight through, as the one-arg arm does.
    ((ns name)
     (keyword (cond ((string? ns) ns)
                    ((or (jolt-nil? ns) (not ns)) #f)
                    (else (jolt-cast-throw ns "java.lang.String")))
              (if (string? name) name
                  (jolt-cast-throw name "java.lang.String" (jolt-null-invoke "String.hashCode()" "this.name")))))
    (args (jolt-arity-error-name "clojure.core/keyword" (length args)))))

;; A case-lambda, not (. args): symbol is called per token by tools.reader and
;; rewrite-clj, and the rest list plus two length calls were most of a call.
;; A string's symbol is built unpooled (values.ss jolt-symbol/unpooled).
(define jolt-symbol-new
  (case-lambda
    ((a)
       (cond
         ((jolt-symbol? a) a)
         ;; (symbol "ns/name") splits the namespace at the FIRST "/" (JVM
         ;; Symbol.intern), so (namespace (symbol "foo/bar/baz")) => "foo" with
         ;; name "bar/baz". A lone "/" or a leading slash has no namespace. The
         ;; no-ns sentinel is #f — matches emit's quoted-symbol lowering
         ;; (jolt-symbol #f "x"), so (= 'x (symbol "x")) holds (jolt= compares
         ;; ns with strict equal?).
         ((string? a)
          (let ((slen (string-length a)))
            (if (string=? a "/")
                (jolt-symbol #f "/")
                (let loop ((i 1))
                  (cond ((fx>=? i slen) (jolt-symbol/unpooled #f a))
                        ((char=? (string-ref a i) #\/)
                         (jolt-symbol/unpooled (substring a 0 i) (substring a (fx+ i 1) slen)))
                        (else (loop (fx+ i 1))))))))
         ((keyword? a) (jolt-symbol (keyword-t-ns a) (keyword-t-name a)))
         ;; (symbol a-var) -> the var's qualified symbol (clojure.spec.alpha/->sym).
         ((var-cell? a) (jolt-symbol (var-cell-ns a) (var-cell-name a)))
         (else (throw-jvm (quote IllegalArgumentException) "no conversion to symbol"))))
    ;; (symbol ns name): a nil namespace is the no-ns sentinel #f (NOT jolt-nil),
    ;; so (symbol nil "x") equals (symbol "x") and the reader literal 'x — jolt=
    ;; compares ns with strict equal?, so a jolt-nil ns would differ from #f.
    ((ns nm)
     (begin
       (unless (or (jolt-nil? ns) (string? ns)) (jolt-cast-throw ns "java.lang.String"))
       (unless (string? nm) (jolt-cast-throw nm "java.lang.String"))
       (jolt-symbol/unpooled (if (jolt-nil? ns) #f ns) nm)))
    (args (jolt-arity-error-name "clojure.core/symbol" (length args)))))

;; A 60-bit hash of every character of S, two 30-bit lanes in one pass: FNV-1a
;; and a multiply-add. The traced path asks twice for the same text (the marker
;; table's name, then the compile cache's path), so the last answer is kept,
;; keyed by the string object itself; one pair, replaced whole, so a reader on
;; another thread sees a matching pair or none.
(define jolt-text-hash-memo (cons #f 0))
(define (jolt-text-hash60 s)
  (let ((m jolt-text-hash-memo))
    (if (eq? (car m) s)
        (cdr m)
        (let ((h (jolt-text-hash60* s)))
          (set! jolt-text-hash-memo (cons s h))
          h))))
;; A and B pass 2^29, so fx ops would raise on a 32-bit Chez (tpb32l): generic
;; ones, which stay fixnum on a 64-bit host (every value is under 2^62) and cost
;; about 13% on a long text. Not hasheq.ss's width ops: Gambit includes this file
;; and has no define-width-op.
(define (jolt-text-hash60* s)
  (let ((n (string-length s)))
    (let loop ((i 0) (a 2166136261) (b 7))
      (if (fx=? i n)
          (+ (* (bitwise-and a #x3FFFFFFF) (expt 2 30)) b)
          (let ((c (char->integer (string-ref s i))))
            (loop (fx+ i 1)
                  (bitwise-and (* (bitwise-xor a c) 16777619) #xFFFFFFFF)
                  (bitwise-and (+ (* b 31) c) #x3FFFFFFF)))))))
;; --- per-form name frames -----------------------------------------------------
;; While a top-level form compiles to run (compile-eval.ss jolt-analyze-emit-form,
;; and the loaders' re-read of a form whose read minted names), every counter
;; whose numbers reach the emitted text draws from a frame seeded from that form
;; instead of from its process-wide counter. The same form then emits the same
;; text however many names the process minted before it, which is what lets a
;; compile be cached on its text. The frame lives in a thread parameter bound by
;; parameterize, so concurrent compiles each keep their own, and a fiber's is
;; rebound when it resumes. A thread started during the compile has none and draws
;; from the process counters.
;;
;; Slots: 0 gensym, 1 #() params, 2 read-time syntax-quote, 3 compile-time
;; syntax-quote, 4 analyzer locals, 5 a namespace's anon fn literals (registered
;; names, so unique per form), 6 back-end labels, 7 inline renames (both lexical,
;; so from 0).
(define jolt-name-frame (sa-make-fresh-parameter #f))
(define (make-jolt-name-frame base)
  (let ((v (make-vector 8 0)) (q (expt 2 18)))
    (vector-set! v 0 base)
    (vector-set! v 1 (+ base q))
    (vector-set! v 2 (+ base (* 2 q)))
    (vector-set! v 3 (+ base (* 3 q)))
    (vector-set! v 4 base)
    (vector-set! v 5 base)
    v))
;; The next number from SLOT of this thread's frame, or #f outside one.
(define (jolt-name-frame-next! slot)
  (let ((f (jolt-name-frame)))
    (and f
         (let ((n (+ (vector-ref f slot) 1)))
           (vector-set! f slot n)
           n))))

;; The number of the next fn literal in the def KEY ("ns/name"), or #f where
;; nothing counts them (compile-eval.ss installs the count). A def evaluated again
;; in one load goes on from the earlier one's numbers: a registration is keyed by
;; the literal's name, so a second literal of the same name took the first one's
;; class, and its source in a saved image.
(define jolt-def-literal-next! (lambda (key) #f))
(define (set-jolt-def-literal-next! f) (set! jolt-def-literal-next! f))

;; gensym: per-process counter. The bump and the read are ONE step — a bare
;; (set! c (+ c 1)) followed by a read of c is a read-modify-write, and two
;; threads that interleave in it draw the same number, which is the one thing
;; gensym promises they cannot. Macros expand on whatever thread is compiling and
;; namespaces load in parallel, so this is reachable, and it is the same defect
;; the analyzer's gen-name has an atomic swap! for.
(define jolt-gensym-counter 0)
(define jolt-gensym-mutex (make-mutex))
(define (jolt-gensym . prefix)
  (let ((p (if (null? prefix) "G__" (car prefix)))
        (n (or (jolt-name-frame-next! 0)
               (jolt-with-mutex jolt-gensym-mutex
                 (set! jolt-gensym-counter (+ jolt-gensym-counter 1))
                 jolt-gensym-counter))))
    (jolt-symbol #f
                 (string-append (if (string? p) p (jolt-str-render-one p))
                                (number->string n)))))

;; a numeric type outside Chez's tower converts through this hook (bigdec).
(define (jolt-double-slow x) (jolt-num-cast-throw x))
;; RT.doubleCast(Object), ((Number) x).doubleValue(): a char is no Number, so
;; double and float refuse it where the integer casts take its code point.
(define (jolt-double x)
  (cond ((number? x) (exact->inexact x))
        ((jfloat? x) (jfloat-fl x))
        ((jolt-nil? x)
         (jolt-cast-throw x "java.lang.Number" (jolt-null-invoke "java.lang.Number.doubleValue()" "x")))
        (else (jolt-double-slow x))))

;; compare: 3-way, returns an EXACT integer (= JVM compare -> int).
;; A long, BigInt or Ratio meeting a double compares as two doubles, as
;; Numbers.compare does (seq.ss jolt-real-cmp-args, #2282).
(define (jolt-cmp3* x y) (cond ((< x y) -1) ((> x y) 1) (else 0)))
(define (jolt-cmp3 x y) (jolt-real-cmp-args x y jolt-cmp3*))
;; String.compareTo: the difference of the first UTF-16 units that differ, else
;; the difference of the lengths in UTF-16 units -- a magnitude, which compare
;; hands back as is ((compare "ab" "abcd") is -2). A Chez char is a code point,
;; so a supplementary one compares as its surrogate pair: "\uD83D\uDE00" sorts
;; before "\uFFFF" on the JVM, where code-point order puts it after.
(define (utf16-hi n) (if (fx<? n #x10000) n (fx+ #xD800 (fxsra (fx- n #x10000) 10))))
(define (utf16-lo n) (fx+ #xDC00 (fxand (fx- n #x10000) #x3FF)))
;; the UTF-16 length of s[i..n); i and n are within s
(define (utf16-units-from s i n)
  (let loop ((i i) (k 0))
    (if (sa-ufx=? i n) k
        (loop (sa-ufx+ i 1) (if (fx<? (char->integer (sa-ustring-ref s i)) #x10000) (sa-ufx+ k 1) (sa-ufx+ k 2))))))
;; The scan is unchecked: i only climbs from 0 while it is below both lengths.
;; It is compare's hottest string loop, and Chez's string<? -- which it replaced
;; -- is compiled unchecked too.
(define (jolt-strcmp a b)
  (let ((la (string-length a)) (lb (string-length b)))
    (let loop ((i 0))
      (if (or (sa-ufx=? i la) (sa-ufx=? i lb))
          (sa-ufx- (utf16-units-from a i la) (utf16-units-from b i lb))
          (let ((x (char->integer (sa-ustring-ref a i))) (y (char->integer (sa-ustring-ref b i))))
            (cond ((sa-ufx=? x y) (loop (sa-ufx+ i 1)))
                  ;; below the supplementary range a char is its one UTF-16 unit
                  ((and (fx<? x #x10000) (fx<? y #x10000)) (sa-ufx- x y))
                  ;; two distinct chars share a high unit only as surrogate pairs
                  ((fx=? (utf16-hi x) (utf16-hi y)) (fx- (utf16-lo x) (utf16-lo y)))
                  (else (fx- (utf16-hi x) (utf16-hi y)))))))))
(define (jolt-ns-or-f n) (if (or (jolt-nil? n) (not n) (eq? n '())) #f n))
;; Symbol.compareTo (Keyword.compareTo is its symbol's): no namespace sorts
;; before any namespace, then the namespaces' String.compareTo, then the names'
(define (jolt-named-cmp ans aname bns bname)
  (cond ((not ans) (if bns -1 (jolt-strcmp aname bname)))
        ((not bns) 1)
        (else (let ((r (jolt-strcmp ans bns))) (if (fx=? r 0) (jolt-strcmp aname bname) r)))))
;; compare returns an EXACT integer, what the JVM's compare answers: -1/0/1 for
;; numbers, booleans and a vector length, and the compareTo difference for
;; strings, symbols, keywords and chars.
;; A host shim registers a type's ordering via register-compare-arm! (cf.
;; register-eq-arm!): an arm is (pred . handler) on (a b); the arm applies when
;; pred holds (typically either arg is the type) and handler returns -1/0/1.
;; Arms are the last resort before the "cannot compare" error, so a library can
;; make its own values Comparable without editing this file.
;; Only the SAME-TYPE pairs are subject to the invariant. jolt-compare's nil
;; clauses are single-sided — (compare nil x) is -1 for every x — so the fast
;; path answering them is correct for any type, and the usual
;; either-arg-is-my-type predicate stays legal even though it matches them. Same
;; distinction register-eq-arm! makes for its identity clause.
(define (compare-fast-probes)
  (list (cons 0 1) (cons "a" "b") (cons (keyword #f "a") (keyword #f "b"))
        (cons (jolt-symbol #f "a") (jolt-symbol #f "b")) (cons #t #f)
        (cons #\a #\b) (cons (probe-pvec) (probe-pvec))))
(define (compare-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who
                           (lambda (probe) (pred (car probe) (cdr probe)))
                           (compare-fast-probes)
                           "the jolt-compare same-type fast path"))
(define jolt-compare-arms '())
;; What compare does once no arm answers: Util.compare's own last step, which on
;; this host is the ClassCastException until host-class.ss can ask the class
;; model whether the value is Comparable (it installs that answer here, over
;; jolt-compare-incomparable, which stays the refusal it falls back to).
(define (jolt-compare-incomparable a b)
  (cond
    ;; Util.compare takes a Number pair through Numbers.compare, so the second
    ;; is cast to Number; everything else is ((Comparable) a).compareTo(b),
    ;; which casts b to the class a compares itself with
    ((or (number? a) (jfloat? a) (jolt-num-slow? a)) (jolt-cast-throw b "java.lang.Number"))
    ((pvec? a) (jolt-cast-throw b "clojure.lang.IPersistentVector"))
    ((or (string? a) (keyword? a) (symbol-t? a) (char? a) (boolean? a) (comparable-class? a))
     (jolt-cast-throw b (compare-to-class a)))
    (else (jolt-cast-throw a "java.lang.Comparable"))))
;; The same refusal for a comparison a library registers (jolt.time's).
(def-var! "jolt.host" "compare-refuse" (lambda (a b) (jolt-compare-incomparable a b)))
;; Both answered by the class model (java/host-class.ss).
(define (comparable-class? x) #f)
(define (compare-to-class x) (jolt-class-label x))
(define jolt-compare-miss jolt-compare-incomparable)
(define (register-compare-arm! pred handler)
  (compare-arm-reject-fast-type! 'register-compare-arm! pred)
  (set! jolt-compare-arms (cons (cons pred handler) jolt-compare-arms)))
(define (jolt-compare a b)
  (cond
    ;; Util.compare answers 0 for two identical references FIRST, before it asks
    ;; for Comparable at all — so a value with no ordering still compares to
    ;; itself, and a collection holding one sorts. Ordering is only ever
    ;; consulted for two DISTINCT values, and comparing a value to itself under
    ;; any ordering is 0 anyway, so this decides nothing the arms below would
    ;; have decided differently. Numbers are not excluded the way jolt=2's
    ;; identity clause excludes them: 0 is the right answer for a number
    ;; compared to itself, NaN included (Double.compareTo says NaN equals
    ;; itself), so interning cannot make it wrong.
    ((eq? a b) 0)
    ;; Fixnum fast path: (eq? a b) already handled equality, so two fixnums
    ;; here are distinct and one unchecked compare answers -1 or 1.
    ((and (fixnum? a) (fixnum? b)) (if (sa-ufx<? a b) -1 1))
    ((jolt-nil? a) (if (jolt-nil? b) 0 -1))
    ((jolt-nil? b) 1)
    ((and (string? a) (string? b)) (jolt-strcmp a b))
    ((and (pvec? a) (pvec? b))
     (let ((la (pvec-cnt a)) (lb (pvec-cnt b)))
       (if (not (sa-ufx=? la lb))
           (if (sa-ufx<? la lb) -1 1)
           (let ((ta (pvec-tail a)) (tb (pvec-tail b)))
             (if (and (sa-ufx=? la (vector-length ta))
                      (sa-ufx=? lb (vector-length tb)))
                 ;; tail-only vectors (all vectors <= 32 elems, e.g. juxt keys & MapEntries)
                 (let loop ((i 0))
                   (if (sa-ufx=? i la)
                       0
                       (let ((ea (sa-uvector-ref ta i)) (eb (sa-uvector-ref tb i)))
                         (cond ((eq? ea eb) (loop (sa-ufx+ i 1)))
                               ((and (fixnum? ea) (fixnum? eb)) (if (sa-ufx<? ea eb) -1 1))
                               (else (let ((r (jolt-compare ea eb)))
                                       (if (eq? r 0) (loop (sa-ufx+ i 1)) r)))))))
                 (let loop ((i 0))
                   (if (sa-ufx=? i la)
                       0
                       (let ((ea (pvec-nth-in-range a i)) (eb (pvec-nth-in-range b i)))
                         (cond ((eq? ea eb) (loop (sa-ufx+ i 1)))
                               ((and (fixnum? ea) (fixnum? eb)) (if (sa-ufx<? ea eb) -1 1))
                               (else (let ((r (jolt-compare ea eb)))
                                       (if (eq? r 0) (loop (sa-ufx+ i 1)) r))))))))))))
    ;; keywords order like symbols (Keyword.compareTo -> Symbol.compareTo);
    ;; keyword-t-ns is always #f or a string.
    ((and (keyword-t? a) (keyword-t? b))
     (jolt-named-cmp (keyword-t-ns a) (keyword-t-name a) (keyword-t-ns b) (keyword-t-name b)))
    ((and (flonum? a) (flonum? b)) (cond ((fl< a b) -1) ((fl> a b) 1) (else 0)))
    ((and (number? a) (number? b)) (jolt-cmp3 a b))
    ((and (symbol-t? a) (symbol-t? b))
     (jolt-named-cmp (jolt-ns-or-f (symbol-t-ns a)) (symbol-t-name a) (jolt-ns-or-f (symbol-t-ns b)) (symbol-t-name b)))
    ((and (boolean? a) (boolean? b)) (if (eq? a #f) -1 1))
    ;; Character.compareTo is the difference of the two chars
    ((and (char? a) (char? b)) (sa-ufx- (char->integer a) (char->integer b)))
    ;; Numbers.compare, for a number of any kind (seq.ss register-num-kind!)
    ((and (jolt-number? a) (jolt-number? b)) (jolt-num-cmp a b))
    (else (let loop ((as jolt-compare-arms))
            (cond ((null? as) (jolt-compare-miss a b))
                  (((caar as) a b) ((cdar as) a b))
                  (else (loop (cdr as))))))))

(def-var! "clojure.core" "str" jolt-str)
(def-var! "clojure.core" "subs" jolt-subs)
(def-var! "clojure.core" "vec" jolt-vec)
(def-var! "clojure.core" "keyword" jolt-keyword)
(def-var! "clojure.core" "symbol" jolt-symbol-new)
(def-var! "clojure.core" "gensym" jolt-gensym)
;; --- checked narrow casts (RT.byteCast/shortCast/intCast/longCast/charCast) --
;; RT has two overloads for a double and they disagree, so jolt has two entries.
;; RT.byteCast(Object) is what the var and an operand held boxed reach: it goes
;; through longCast, so NaN is 0, the value truncates BEFORE the narrow check
;; ((byte (identity 127.9)) is 127) and past a long the message says long. That
;; is jolt-byte-cast and its siblings. RT.byteCast(double) is what a primitive
;; operand reaches: it checks the raw value and refuses NaN ((byte 127.9) and
;; (byte ##NaN) throw). That is jolt-byte-cast-prim and its siblings, which the
;; back end calls for a double the JVM would hold primitive (:prim-arg, set by
;; jolt.passes.numeric). An out-of-range value is IllegalArgumentException
;; "Value out of range for <type>: x"; int and long take NaN as 0 on both.
;; A non-numeric operand is the usual ClassCastException. Numeric types outside
;; Chez's tower truncate through a hook the shim extends (BigDecimal).
(define (jolt-cast-range-throw name x)
  (jolt-throw (jolt-host-throwable
               "java.lang.IllegalArgumentException"
               (string-append "Value out of range for " name ": " (jolt-str x)))))
(define (jolt-cast-truncate-slow x) (jolt-num-cast-throw x))
;; Number.longValue (BITS 64) or intValue (32) of a number outside the tower, which
;; the unchecked casts, an array element and a string's key read; the caller keeps
;; the low BITS.
(define (jolt-integral-value-slow x bits) (jolt-cast-truncate-slow x))
;; The number a case of int constants looks X up by (00-syntax.clj case-ints?): the
;; intValue of an object that is a Number, where X is = to it, and X itself if it is a
;; number here. nil, which no such case has, for anything else.
(define (jolt-case-int x)
  (cond ((number? x) x)
        ((jolt-number? x)
         (let ((i (jolt-unchecked-int x)))
           (if (jolt=2 x i) i jolt-nil)))
        (else jolt-nil)))
;; private, as doseq's helpers are: only case's expansion names it
(def-var! "clojure.core" "__case-int" jolt-case-int)
(set-var-meta! "clojure.core" "__case-int" (jolt-hash-map (keyword #f "private") #t))
(def-var! "jolt.host" "case-int" jolt-case-int)
;; RT.longCast of such a number, which the checked casts and an index go through, reads
;; its doubleValue: past 2^53 a BigDecimal rounds, and past the long range the refusal
;; names the double or, at 2^63, the answer is Long/MAX_VALUE.
(define (jolt-long-cast-slow x) (jolt-long-of-double (jolt-double x)))
;; A double that has passed its cast's own checks (not NaN, inside the type's
;; range) still has to become an exact integer, and `exact` of `truncate` is two
;; generic calls on a flonum: 23 of the 27 us a (long d) still cost on a 32-bit
;; pb target after the flonum-bounds fix below, 15 of 31 ns on an M1 Pro.
;; flonum->fixnum truncates toward zero in one primitive, but it raises outside
;; the fixnum range, so the range test comes first. The upper bound is
;; EXCLUSIVE: on 61-bit fixnums (fixnum->flonum (most-positive-fixnum)) rounds
;; up to 2^60, which flonum->fixnum rejects, while every double below 2^60
;; truncates to a fixnum; on 30-bit fixnums the bound is 2^29 exactly, so the
;; same test is right on both widths. The Gambit host supplies flonum->fixnum
;; and the two fixnum limits from prelude-shims.ss.
(define jolt-fixnum-flo-lo (fixnum->flonum (most-negative-fixnum)))
(define jolt-fixnum-flo-hi (fl+ (fixnum->flonum (most-positive-fixnum)) 1.0))
(define (jolt-flonum->integer x)
  (if (and (fl>= x jolt-fixnum-flo-lo) (fl< x jolt-fixnum-flo-hi))
      (flonum->fixnum x)
      (exact (truncate x))))
;; The cast windows: for an operand the compiler has PROVEN a double, the back
;; end emits the cast's window test and flonum->fixnum in place, calling the
;; cast above only outside the window (NaN fails both compares, so it reaches
;; the cast and stays 0). Each window is INCLUSIVE and is a subset of what the
;; cast accepts unchanged AND of what truncates to a fixnum on the running
;; target, which is why they are computed here, at load, from this target's
;; own limits: the compiling host's fixnum width is not the target's. The long
;; window's top is fx-hi minus 255: on 61-bit fixnums 2^60 minus 256 is the
;; largest double below 2^60 (doubles there are multiples of 256), on 30-bit
;; fixnums 2^29 minus 256 is 255 values short of the limit, which take the
;; cast. int clamps to the long window (its bounds exceed 30-bit fixnums);
;; short and byte fit every width; char stops below the surrogate block, so
;; a surrogate or astral code point takes jolt-char. A function of the limits,
;; so numeric-test.ss can check both widths on one host.
(define (jolt-cast-windows fx-lo fx-hi)
  (let ((long-lo (fixnum->flonum fx-lo))
        (long-hi (fixnum->flonum (- fx-hi 255))))
    (vector long-lo long-hi
            (flmax -2147483648.0 long-lo) (flmin 2147483647.0 long-hi)
            -32768.0 32767.0
            -128.0 127.0
            0.0 55295.0)))
(define jolt-cast-window-vector (jolt-cast-windows (most-negative-fixnum) (most-positive-fixnum)))
(define jolt-cast-lo-long (vector-ref jolt-cast-window-vector 0))
(define jolt-cast-hi-long (vector-ref jolt-cast-window-vector 1))
(define jolt-cast-lo-int (vector-ref jolt-cast-window-vector 2))
(define jolt-cast-hi-int (vector-ref jolt-cast-window-vector 3))
(define jolt-cast-lo-short (vector-ref jolt-cast-window-vector 4))
(define jolt-cast-hi-short (vector-ref jolt-cast-window-vector 5))
(define jolt-cast-lo-byte (vector-ref jolt-cast-window-vector 6))
(define jolt-cast-hi-byte (vector-ref jolt-cast-window-vector 7))
(define jolt-cast-lo-char (vector-ref jolt-cast-window-vector 8))
(define jolt-cast-hi-char (vector-ref jolt-cast-window-vector 9))
;; The double branch, on its own so its compares stay flonum-vs-flonum. flo/fhi
;; are the type's bounds as flonums: the exact LONG bounds (+-2^63) are bignums
;; on every Chez (61-bit fixnums on 64-bit, 30-bit on 32-bit), and a
;; flonum-vs-bignum compare is generic arithmetic; through this path a (long x)
;; on a double cost 135 us on the Wii. A double range-checks ITSELF, before
;; truncation, as RT.longCast(double) and RT.intCast(double) do: NaN casts to 0,
;; an infinity fails the compare. For long the upper bound as a double is 2^63
;; (2^63-1 is not representable) and an accepted 2^63 saturates to hi, as Java's
;; (long) conversion does. An accepted value then converts through
;; jolt-flonum->integer above.
(define (jolt-checked-flonum-cast name hi flo fhi x)
  (cond ((nan? x) 0)
        ((or (< x flo) (> x fhi)) (jolt-cast-range-throw name x))
        ((= x fhi) hi)
        (else (jolt-flonum->integer x))))
(define (jolt-long-of-double x)
  (jolt-checked-flonum-cast "long" 9223372036854775807 -9223372036854775808.0 9223372036854775808.0 x))
;; RT.byteCast(double) and its short and char siblings: the raw value against the
;; type's bounds. NaN fails both compares, which is how it throws here and not in
;; jolt-checked-flonum-cast. RT.byteCast(float) answers the same way, naming the
;; float rather than the double it widens to.
(define (jolt-narrow-double-prim name flo fhi x)
  (let ((d (if (jfloat? x) (jfloat-fl x) x)))
    (if (and (fl>= d flo) (fl<= d fhi))
        (jolt-flonum->integer d)
        (jolt-cast-range-throw name x))))
(define (jolt-checked-cast name lo hi x)
  (let ((n (cond ((flonum? x) (jolt-long-of-double x))
                 ((jfloat? x) (jolt-long-of-double (jfloat-fl x)))
                 ((char? x) (char->integer x))
                 ((jsurr? x) (jsurr-unit x))
                 ((and (number? x) (exact? x)) (truncate x))
                 ((jolt-nil? x)
                  (jolt-cast-throw x "java.lang.Number"
                                   (jolt-null-invoke (if (string=? name "char")
                                                         "java.lang.Number.longValue()"
                                                         "java.lang.Number.doubleValue()")
                                                     "x")))
                 ;; RT.charCast reads longValue, the others longCast
                 ((string=? name "char") (jolt-integral-value-slow x 64))
                 (else (jolt-long-cast-slow x)))))
    (cond ((and (>= n lo) (<= n hi)) n)
          ;; RT.longCast takes a Ratio through its BigInteger, so the refusal
          ;; names the truncation; byte and short name the ratio itself
          ((and (equal? name "long") (number? x) (exact? x) (not (integer? x)))
           (jolt-cast-range-throw name n))
          (else (jolt-cast-range-throw name x)))))
;; A fixnum is what these casts are handed almost every time they are called —
;; (long (.length s)), (int i) in a loop — and it is already the answer, so each
;; cast checks for one before entering the generic path above. That path is not
;; slow by accident: `truncate` is a generic procedure call, and for the LONG
;; bounds in particular Chez's fixnums are 61-bit, so +-2^63 are BIGNUMS and the
;; two range compares are fixnum-vs-bignum generic arithmetic on every single call.
;; Measured 44.7 ns for one (unchecked-int i) against 2.7 ns on the JVM, which is
;; ~100 ns per character in a hinted .charAt loop — honeysql's alphanumeric? was
;; 30x the JVM almost entirely because of this.
;;
;; The bound tests use the fx forms, valid because `fixnum?` has already answered
;; and every bound here is itself a fixnum on a 61-bit tower. LONG needs no test
;; at all: every Chez fixnum fits a 64-bit long by construction.
;; A double takes jolt-checked-flonum-cast above, which compares flonums against
;; flonum bounds; only an exact operand of jolt-long-cast still meets the bignum
;; bounds, and it is rarely hit.
(define (jolt-byte-cast x)
  (if (and (fixnum? x) (fx>=? x -128) (fx<=? x 127))
      x
      (jolt-checked-cast "byte" -128 127 x)))
(define (jolt-byte-cast-prim x) (jolt-narrow-double-prim "byte" -128.0 127.0 x))
(define (jolt-short-cast x)
  (if (and (fixnum? x) (fx>=? x -32768) (fx<=? x 32767))
      x
      (jolt-checked-cast "short" -32768 32767 x)))
(define (jolt-short-cast-prim x) (jolt-narrow-double-prim "short" -32768.0 32767.0 x))
;; `int` is the one checked cast whose overflow is NOT an
;; IllegalArgumentException. Clojure routes the integer case through
;; Numbers.throwIntOverflow, so (int 2147483648) is an ArithmeticException
;; "integer overflow" while (int 2.5e9) keeps the IAE that RT.intCast(double)
;; raises for itself. byte/short/long use the IAE for both kinds of input, which
;; is why only this one needs the split. jolt threw the IAE for both. A boxed
;; double reaches that integer case through longCast, so it splits the same way:
;; (int (identity 2.5e9)) is the overflow and (int 2.5e9) the IAE.
(define (jolt-int-overflow-throw)
  (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException"
                                   "integer overflow")))
(define (jolt-int-cast x)
  (cond
    ((and (fixnum? x) (fx>=? x -2147483648) (fx<=? x 2147483647)) x)
    (else
     (let ((n (cond ((flonum? x) (jolt-long-of-double x))
                    ((jfloat? x) (jolt-long-of-double (jfloat-fl x)))
                    ((char? x) (char->integer x))
                    ((jsurr? x) (jsurr-unit x))
                    ((and (number? x) (exact? x)) (truncate x))
                    ;; a number outside the tower has the hook; anything else is cast
                    ;; to Character
                    ((jolt-num-kind x) (jolt-long-cast-slow x))
                    (else (jolt-int-cast-throw x)))))
       ;; RT.intCast(Object) narrows through longCast first, so a value past
       ;; the long range (a BigInt, a ratio truncating past it) is longCast's
       ;; IllegalArgumentException naming the truncated value, not the overflow.
       (cond ((and (>= n -2147483648) (<= n 2147483647)) n)
             ((and (>= n -9223372036854775808) (<= n 9223372036854775807))
              (jolt-int-overflow-throw))
             (else (jolt-cast-range-throw "long" n)))))))
(define (jolt-int-cast-prim x)
  (if (jfloat? x)
      (let ((d (jfloat-fl x)))
        (cond ((nan? d) 0)
              ((or (fl< d -2147483648.0) (fl> d 2147483647.0)) (jolt-cast-range-throw "int" x))
              (else (jolt-flonum->integer d))))
      (jolt-checked-flonum-cast "int" 2147483647 -2147483648.0 2147483647.0 x)))
(define (jolt-long-cast x)
  (cond ((fixnum? x) x)
        ((flonum? x) (jolt-long-of-double x))
        (else (jolt-checked-cast "long" -9223372036854775808 9223372036854775807 x))))
;; A double has one answer on both paths; RT.longCast(float) names the float.
(define (jolt-long-cast-prim x)
  (if (jfloat? x)
      (let ((d (jfloat-fl x)))
        (cond ((nan? d) 0)
              ((or (fl< d -9223372036854775808.0) (fl>= d 9223372036854775808.0)) (jolt-cast-range-throw "long" x))
              (else (jolt-flonum->integer d))))
      (jolt-long-of-double x)))
(def-var! "clojure.core" "int" jolt-int-cast)
(def-var! "clojure.core" "long" jolt-long-cast)
(def-var! "clojure.core" "byte" jolt-byte-cast)
(def-var! "clojure.core" "short" jolt-short-cast)
;; char: pass a char through; a code point must be a Unicode SCALAR VALUE.
;; jolt's strings are code-point indexed — (first "\x1f603;") hands back one char
;; whose int is 128515 — so the cast has to accept the whole range or it cannot
;; rebuild a char the string layer just produced. That is wider than the JVM's
;; 16-bit char, which is the project's position when the two models differ: match
;; where possible, otherwise be a superset. A surrogate is not a scalar value, so
;; no Chez char holds one; (char #xD83D) is the surrogate code-unit value instead
;; (values.ss jsurr), which a StringBuilder, str or a Writer pairs with the low
;; unit after it — the JVM's way of spelling an astral character in chars (#1455).
;; RT.charCast(Object) truncates a boxed double first, so -0.5 is \u0000 and NaN
;; is too, but says char, not long, when the double is past the range.
(define (jolt-code-point->char n)
  (if (and (>= n #xD800) (<= n #xDFFF))
      (jolt-surrogate n)
      (integer->char n)))
(define (jolt-char x)
  (cond
    ((char? x) x)
    ((jsurr? x) x)
    ((or (flonum? x) (jfloat? x))
     (let ((d (if (jfloat? x) (jfloat-fl x) x)))
       (cond ((nan? d) (integer->char 0))
             ((or (fl<= d -1.0) (fl>= d 1114112.0)) (jolt-cast-range-throw "char" x))
             (else (jolt-code-point->char (jolt-flonum->integer d))))))
    (else (jolt-code-point->char (jolt-checked-cast "char" 0 #x10FFFF x)))))
(define (jolt-char-prim x)
  (jolt-code-point->char (jolt-narrow-double-prim "char" 0.0 1114111.0 x)))
(def-var! "clojure.core" "char" jolt-char)
;; unchecked-long: truncate + wrap to 64 bits (RT.uncheckedLongCast — a float
;; infinity saturates, NaN is 0). unchecked-int wraps and sign-folds to 32.
;; Same fixnum-first shape as the checked casts above, and for the same reason —
;; see their comment. A fixnum already IS its own 64-bit wrap, so the long form
;; returns it untouched; the int form still has to sign-fold a fixnum wider than
;; 32 bits, which fxand/fx- do without leaving the fixnum domain because
;; #xffffffff is itself a fixnum here.
(define (jolt-unchecked-long x)
  (cond ((fixnum? x) x)
        ;; RT.uncheckedLongCast(Object) is ((Number) x).longValue(): a Character
        ;; is not a Number there, so (unchecked-long \a) raises. Only the INT
        ;; cast has a char overload — (unchecked-long (unchecked-int c)) is the
        ;; idiom, and it still works. jolt used to answer 97 here (found by the
        ;; JVM certification of the new corpus rows).
        ((char? x) (jolt-num-cast-throw x))
        ((jolt-nil? x)
         (jolt-cast-throw x "java.lang.Number" (jolt-null-invoke "java.lang.Number.longValue()" "x")))
        ;; an exact integer wraps (long narrowing); a double SATURATES (Java's
        ;; double->long conversion clamps at the bounds, NaN is 0).
        ((and (number? x) (exact? x)) (jolt-wrap64 (truncate x)))
        ;; Flonum bounds, so the clamp is flonum-vs-flonum (the exact bounds are
        ;; bignums on every Chez); an infinity clamps through the same compares.
        ((flonum? x) (jolt-unchecked-long-of-double x))
        ;; Float.longValue() is the same clamp on the float's value; the
        ;; generic truncate below would wrap 2^64 (an infinity) to 0.
        ((jfloat? x) (jolt-unchecked-long-of-double (jfloat-fl x)))
        (else (jolt-wrap64 (jolt-integral-value-slow x 64)))))
(define (jolt-unchecked-long-of-double x)
  (cond ((nan? x) 0)
        ((>= x 9223372036854775808.0) 9223372036854775807)
        ((<= x -9223372036854775808.0) -9223372036854775808)
        (else (jolt-flonum->integer x))))
(define (jolt-unchecked-int x)
  (cond
    ((fixnum? x)
     (if (and (fx>=? x -2147483648) (fx<=? x 2147483647))
         x
         (let ((i (fxand x #xffffffff)))
           (if (fx>=? i #x80000000) (fx- i #x100000000) i))))
    ;; a char's code point is a Unicode scalar value, so it is always inside the
    ;; int range and needs no fold — see jolt-char on why jolt's are up to
    ;; #x10FFFF rather than the JVM's 16 bits.
    ((char? x) (char->integer x))
    ((jsurr? x) (jsurr-unit x))
    ;; double->int and float->int clamp like Java; flonum bounds keep the
    ;; compares cheap
    ((or (flonum? x) (jfloat? x))
     (let ((x (if (jfloat? x) (jfloat-fl x) x)))
       (cond ((nan? x) 0)
             ((>= x 2147483648.0) 2147483647)
             ((<= x -2147483648.0) -2147483648)
             (else (jolt-flonum->integer x)))))
    ((not (or (number? x) (jolt-num-slow? x))) (jolt-int-cast-throw x))
    (else
     (let ((i (bitwise-and (if (number? x) (jolt-unchecked-long x) (jolt-integral-value-slow x 32))
                           #xffffffff)))
       (if (>= i #x80000000) (- i #x100000000) i)))))
(def-var! "clojure.core" "unchecked-long" jolt-unchecked-long)
(def-var! "clojure.core" "unchecked-int" jolt-unchecked-int)
(def-var! "clojure.core" "double" jolt-double)
;; float: a jfloat holding the nearest single-precision value (flsingle;
;; Gambit's is an f32vector store in prelude-shims.ss), as the JVM's float
;; holds: (double (float 0.3)) is 0.30000001192092896 and (float
;; Double/MIN_VALUE) is 0.0. The cast range-checks against Float/MAX_VALUE
;; first, like RT.floatCast (an infinity is out of range; NaN passes).
;;
;; jolt-float->flonum is the cast's value as the double it widens to: what an
;; arithmetic operand needs, so a typed (* (float x) 2.0) never builds the
;; jfloat (jolt.passes.numeric's :float kind).
(define fl-float-max 3.4028234663852886e38)
(define (jolt-float->flonum x)
  (if (jfloat? x)
      (jfloat-fl x)
      (let ((d (jolt-double x)))
        (if (and (not (nan? d)) (or (< d (- fl-float-max)) (> d fl-float-max)))
            (jolt-cast-range-throw "float" x)
            (flsingle d)))))
(define (jolt-float x) (if (jfloat? x) x (make-jfloat (jolt-float->flonum x))))
;; RT.floatCast(long), which the JVM calls for an operand it holds primitive: the
;; long rounds once, where the Object overload rounds its double (java/math.ss).
(define (jolt-float-prim->flonum x)
  (if (and (number? x) (exact? x) (integer? x)) (exact->single x) (jolt-float->flonum x)))
(define (jolt-float-prim x) (make-jfloat (jolt-float-prim->flonum x)))
(def-var! "clojure.core" "float" jolt-float)
;; unchecked-float is Number.floatValue: no range check, so a value past
;; Float/MAX_VALUE is an infinity. An integer rounds once, from its own value, as
;; the JVM's l2f does (java/math.ss); a Ratio rounds its double, as Ratio's own
;; method does. jolt-float-slow answers for a number outside Chez's tower, whose
;; double is what is rounded unless a shim says otherwise (java/bigdec.ss).
(define (jolt-float-slow x) (flsingle (jolt-double x)))
(define (jolt-unchecked-float->flonum x)
  (cond ((flonum? x) (flsingle x))
        ((jfloat? x) (jfloat-fl x))
        ((number? x) (if (and (exact? x) (integer? x)) (exact->single x) (flsingle (exact->inexact x))))
        ((jolt-nil? x)
         (jolt-cast-throw x "java.lang.Number" (jolt-null-invoke "java.lang.Number.floatValue()" "x")))
        (else (jolt-float-slow x))))
(define (jolt-unchecked-float x)
  (if (jfloat? x) x (make-jfloat (jolt-unchecked-float->flonum x))))
(def-var! "clojure.core" "unchecked-float" jolt-unchecked-float)
;; numerator/denominator: jolt ratios are Chez exact rationals; a non-ratio is
;; the JVM's Ratio cast failure.
(define (jolt-ratio-part name f)
  (lambda (x)
    (if (and (number? x) (exact? x) (rational? x) (not (integer? x)))
        (f x)
        (jolt-cast-throw x "clojure.lang.Ratio"
                         (string-append "Cannot read field \"" name "\" because \"r\" is null")))))
(def-var! "clojure.core" "numerator" (jolt-ratio-part "numerator" numerator))
(def-var! "clojure.core" "denominator" (jolt-ratio-part "denominator" denominator))
(def-var! "clojure.core" "compare" jolt-compare)

;; ---- String.repeat, Java whitespace and String.strip, shared with the Gambit host
(define (jolt-str-repeat s n)
  (let ((n (jolt->idx n)))
    (when (fx<? n 0)
      (throw-jvm 'IllegalArgumentException (string-append "count is negative: " (number->string n))))
    ;; an empty string repeats to itself whatever the count: without the test
    ;; (.repeat "" 1000000000) copied nothing a billion times, 7 s
    (let ((m (string-length s)))
      (if (or (fx=? n 0) (fx=? m 0)) ""
          (let ((out (make-string (fx* n m))))
            (let rep ((i 0) (at 0))
              (if (fx=? i n)
                  out
                  (begin (sa-string-copy-range! out at s 0 m) (rep (fx+ i 1) (fx+ at m))))))))))
;; U+001C..U+001F (the file/group/record/unit separators) are whitespace to Java but
;; carry no Unicode White_Space property, so char-whitespace? alone misses them.
;; U+0085 (NEL) has White_Space but is a control character to Java, so it's out.
;; Character/isWhitespace uses this too.
(define (java-whitespace? c)
  (cond ((char<=? c #\space)
         (or (char=? c #\space) (char<=? #\tab c #\return) (char>=? c #\x1C)))
        ((char<? c #\x85) #f)
        (else (and (not (memv c '(#\x85 #\xA0 #\x2007 #\x202F))) (char-whitespace? c)))))
;; String.strip / stripLeading / stripTrailing: Java whitespace off either end.
(define (str-strip s left? right?)
  (let ((len (string-length s)))
    (let scan-l ((i 0))
      (cond ((fx=? i len) "")
            ((and left? (java-whitespace? (string-ref s i))) (scan-l (fx+ i 1)))
            (else (let scan-r ((j (fx- len 1)))
                    (if (and right? (fx>? j i) (java-whitespace? (string-ref s j)))
                        (scan-r (fx- j 1))
                        (substring s i (fx+ j 1)))))))))
