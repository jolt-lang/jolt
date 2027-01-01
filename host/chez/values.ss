;; Jolt value model on Chez Scheme.
;;
;; The irreducible value layer the self-hosted RT rests on. Maps Clojure's value
;; types onto Chez natives where possible, and adds records only where Chez lacks
;; a distinct type (nil sentinel, keywords, ns-bearing symbols). Loaded into an
;; env that has already (import (chezscheme)).
;;
;; Design notes:
;; - nil is a UNIQUE sentinel, distinct from #f and '() (the classic Lisp-on-Lisp
;;   trap). jolt false -> Chez #f, jolt true -> #t.
;; - Chez's numeric tower IS Clojure's: long->exact integer, double->flonum,
;;   ratio->exact rational, bigint->bignum. Clojure `=` is exactness-aware:
;;   (= 1 1.0) is FALSE.

;; --- nil ---------------------------------------------------------------------
(define-record-type jolt-nil-t (fields) (nongenerative jolt-nil-v1))

;; A java.lang.Float. Chez has one flonum, but a Float is not a Double: it
;; prints Float.toString's digits ((float 0.1) is 0.1, its double value
;; 0.10000000149011612), classes as java.lang.Float and hashes as
;; Float.hashCode. So a float is a value of its own holding the single-precision
;; value as a flonum, and arithmetic widens it to a double as the JVM does:
;; converters.ss makes one, float.ss registers it with the numeric tower, the
;; printer, = and hash. Defined here, ahead of every file whose numeric helpers
;; take one, because record ops are open-coded and none may name it earlier.
(define-record-type jfloat (fields fl) (nongenerative chez-jfloat-v1))
;; A Float as the double it widens to; anything else unchanged.
(define (jfloat-unbox x) (if (jfloat? x) (jfloat-fl x) x))

;; A UTF-16 SURROGATE CODE UNIT as a value: what (char 0xD83D) is, and what a
;; char[] holds for each half of an astral character it was given as units
;; (#1454). jolt strings hold code points and every string index counts them, so
;; a Chez char cannot be half a pair. A JVM char can, and library code depends on
;; it: data.json decodes \uD83D\uDE00 one unit at a time and appends each to a
;; StringBuilder. So a surrogate exists as a value OUTSIDE a string (char?, a
;; java.lang.Character, int gives its unit back), and every place that joins
;; text pairs a high unit with the low unit after it into the one scalar. A unit
;; left unpaired in finished text is U+FFFD, the replacement the JDK's own UTF-8
;; encoder writes for one. surrogates.ss registers it with class/pr/str/hash.
;;
;; All 2048 are made here, once, so (char n) is always the same object: = and
;; identical? need no arm, and no two threads can race to intern one.
(define-record-type jsurr (fields unit) (nongenerative chez-jsurr-v1))
(define jsurr-units
  (let ((v (make-vector 2048 #f)))
    (do ((i 0 (fx+ i 1))) ((fx=? i 2048) v)
      (vector-set! v i (make-jsurr (fx+ #xD800 i))))))
(define (jolt-surrogate n) (vector-ref jsurr-units (fx- n #xD800)))
(define (jsurr-high? x) (and (jsurr? x) (fx<? (jsurr-unit x) #xDC00)))
(define (jsurr-low? x) (and (jsurr? x) (fx>=? (jsurr-unit x) #xDC00)))
;; The scalar a high and a low unit (fixnums) spell.
(define (surrogates->char hi lo)
  (integer->char (fx+ #x10000 (fx+ (fxarithmetic-shift-left (fx- hi #xD800) 10)
                                   (fx- lo #xDC00)))))
;; The text of a char[] that starts with the low half of a pair or ends with the high
;; half of one: LEAD and TRAIL are those units (a fixnum, or #f), TEXT all between them.
;; What a builder or a stream takes joins LEAD to the unit that came before, and TRAIL
;; to the one that comes next.
(define-record-type torn-text (fields lead text trail) (nongenerative chez-torn-text-v1))
;; The two units of an astral character (code point > #xFFFF), as fixnums.
(define (astral-high-unit cp) (fx+ #xD800 (fxarithmetic-shift-right (fx- cp #x10000) 10)))
(define (astral-low-unit cp) (fx+ #xDC00 (fxand (fx- cp #x10000) #x3FF)))
;; A char or a unit as its 16-bit-or-wider code: the int (int c) answers.
(define (char-or-unit->integer x) (if (char? x) (char->integer x) (jsurr-unit x)))
(define jolt-replacement-char (integer->char #xFFFD))
(define jolt-replacement-string (string jolt-replacement-char))

;; Has a second OS thread ever been started? #f until the first fork-thread
;; (lazy-bridge.ss shadows it to flip this), never #f again. The lock-free
;; paths that are only unsafe under real concurrency — a lazy node's first
;; force (seq.ss), the metadata table's read (natives-meta.ss) — skip their
;; fences and claims while it is #f. Defined here, in the first shared file,
;; because seq.ss and natives-meta.ss load long before lazy-bridge.ss and read
;; it as soon as they run.
(define jolt-mt? #f)
;; X, a value just built, ready to be put in a slot other threads read without a
;; lock: what it holds is visible before the slot can answer it.
(define (jolt-published x)
  (when jolt-mt? (memory-order-release))
  x)
(define (jolt-mark-mt!) (set! jolt-mt? #t))

;; (jolt-catch-when (e (test result ...) ...) body ...) is guard for clauses that
;; may all decline. Each test runs where the exception was raised, before
;; anything has unwound; the first that holds unwinds to here and runs its
;; results in this expression's own context, and an exception no test takes goes
;; on from where it was raised to the next handler out. guard unwinds before it
;; tests, and goes back into the raise to hand on what it declines: every
;; dynamic-wind on the way is entered and left once more, so a program's finally
;; runs twice, a namespace load finds itself entered again, and a lock taken
;; outside its wind is released by a thread that no longer holds it. A test only
;; looks: what the body had set up still stands around it. A clause that takes
;; everything is guard's (make guardcheck).
(define-syntax jolt-catch-when
  (syntax-rules ()
    ((_ (e (test result ...) ...) body ...)
     ((sa-call-with-escape-continuation
        (lambda (jcw-k)
          (with-exception-handler
            (lambda (e)
              (cond (test (jcw-k (lambda () result ...))) ...
                    (else (raise-continuable e))))
            (lambda ()
              (let ((jcw-v (let () body ...))) (lambda () jcw-v))))))))))

;; A fixnum's decimal text. Chez's number->string is (format "~d" x): the
;; general formatter, ~230 ns for a fixnum, and its control-string cache sits
;; under one process-wide mutex, so eight threads rendering integers ran 17x
;; slower per thread than one. str, the printer and Long/toString render a
;; fixnum through this; a bignum still goes to number->string. The most
;; negative fixnum has no fixnum magnitude, so it is the one value rendered
;; through number->string.
(define (jolt-fixnum->string n)
  (if (fx=? n 0)
      "0"
      (let* ((neg? (fx<? n 0))
             (m (if neg? (- n) n)))           ; generic: the most negative fixnum's
        (if (not (fixnum? m))                 ; magnitude is not a fixnum
            (number->string n)
            (let* ((len (if neg? (fx+ 1 (fx-decimal-length m)) (fx-decimal-length m)))
                   (s (make-string len #\-)))
              (fx-fill-digits! s m len)
              s)))))

(define jolt-nil (make-jolt-nil-t))
;; SPLICED, not called. Chez compiles each top-level form on its own -- verified:
;; (define (f x) (fx+ x 1)) (define (g y) (f y)) in one compiled file, then
;; (set! f ...) after load, still changes what g returns -- so a plain (define
;; (jolt-nil? x) ...) here is an out-of-line call from every one of the thousands
;; of sites the emitter writes, and from the whole runtime besides. Measured per
;; check at optimize-level 2: 2.78ns called, 1.25ns spliced.
;;
;; Value position keeps an ordinary <name>-fn procedure and names it explicitly:
;; op-registry's :value entry for the op, and every host reference that hands the
;; predicate around rather than calling it. These are plain syntax-rules macros
;; with NO identifier clause on purpose. Chez would accept a variable transformer
;; (syntax-case with an (identifier? #'id) arm) and Gambit will not -- "Macro name
;; can't be used as a variable" -- so a bare use has to be a compile error on both
;; hosts rather than working on one. That is also what makes the -fn sweep
;; verifiable: a missed value-position use fails the build, it does not silently
;; keep the old cost.
;; An arity the inline arm does not cover falls through to the procedure, so a
;; wrong-arity use raises exactly what it raised before.
;;
;; An arm that uses its operand twice binds it first (jolt-truthy? below), so the
;; argument expression is still evaluated exactly once. The operand is the
;; binding's init, evaluated outside its scope, so it cannot be captured even on
;; Gambit, whose syntax-rules is not hygienic. The single-use arms splice the
;; expression directly.
(define (jolt-nil?-fn x) (jolt-nil-t? x))
(define-syntax jolt-nil?
  (syntax-rules ()
    ((_ e) (jolt-nil-t? e))
    ((_ e ...) (jolt-nil?-fn e ...))))

(define (jolt-some?-fn x) (not (jolt-nil-t? x)))
(define-syntax jolt-some?
  (syntax-rules ()
    ((_ e) (not (jolt-nil-t? e)))
    ((_ e ...) (jolt-some?-fn e ...))))

;; --- collection record layouts -------------------------------------------------
;; The records behind jolt's collections are defined HERE, in the first shared
;; file, rather than beside their operations. A generated predicate or accessor
;; is open-coded only in forms compiled after its definition
;; (scheme-adapter-runtime.ss define-record-type), and jolt=, jolt-hash and
;; hasheq.ss dispatch on every one of these types before collections.ss, seq.ss,
;; records.ss and lazy-bridge.ss load. A reference compiled earlier still works,
;; through the variable, but as a call on every arm. test/chez/record-inline-
;; test.ss pins the order: the dispatch files name no record op defined in a
;; file that loads after them. The constructors that fill defaults (mk-pvec,
;; make-pmap, make-pset, fresh-empty-list, make-jrec) stay with the operations.
;;
;; Every layout below travels raw in a state image, so each is image-format
;; surface: a field change is a new nongenerative tag plus a legacy arm in
;; state-image.ss.

;; persistent vector (collections.ss): cnt elements in a 32-way trie (root,
;; height = shift bits) plus a tail chunk; `ent` is the vector's kind (plain /
;; map entry / subvec); `hasheq` caches the structural hash (0 = unset); `meta`
;; is the vector's metadata, jolt-nil or a map -- PersistentVector's _meta.
;; natives-meta.ss owns every read and write of the meta slot (it is written
;; only on an instance nobody else holds yet; see coll-meta-set! there).
;; chez-pvec-v3 (no meta slot) restores through state-image.ss's legacy arm.
(define-record-type (pvec %mk-pvec pvec?)
  (fields cnt shift root tail ent (mutable hasheq) (mutable meta)) (nongenerative chez-pvec-v4))

;; The hasheq slot of a vector, map, set or record holds both of its hashes, as the
;; reference caches _hasheq and _hash: 0, its hasheq, or once its hashCode has been asked
;; for (natives-misc.ss jolt-java-hashcode) the pair (hasheq . hashCode), whose car is 0
;; until the hasheq is known too. Few are asked for both, so a lookup that reads the slot
;; itself tests for a fixnum and leaves the pair to the function behind it.
(define (hash-slot-hasheq c) (if (pair? c) (car c) c))
(define (hash-slot-hashcode c) (and (pair? c) (cdr c)))
(define (hash-slot-pair hasheq hashcode)
  (let ((p (cons hasheq hashcode)))
    ;; its fields before the store that lets another thread see it
    (when jolt-mt? (memory-order-release))
    p))
;; what to store in place of C, to add one of the two
(define (hash-slot-with-hasheq c h) (if (pair? c) (hash-slot-pair h (cdr c)) h))
(define (hash-slot-with-hashcode c h) (hash-slot-pair (hash-slot-hasheq c) h))

;; persistent map (collections.ss): `root` is a slot vector in array mode or an
;; hnode in hash mode, `cnt` the entry count, `hasheq` the cached hash, `meta`
;; the map's metadata (natives-meta.ss owns the slot, as for pvec). The two
;; previous generations (chez-pmap-v5: root cnt hasheq; chez-pmap-v4: root cnt
;; order hasheq all-kw, a trie root plus an order list) restore through
;; state-image.ss's legacy arm.
(define-record-type (pmap %mk-pmap pmap?)
  (fields root cnt (mutable hasheq) (mutable meta)) (nongenerative chez-pmap-v6))

;; persistent set (collections.ss): `m` is the backing hash-mode pmap; `hasheq`
;; and `meta` as for pvec/pmap. chez-pset-v2 (no meta slot) restores through
;; state-image.ss's legacy arm.
(define-record-type (pset %mk-pset pset?)
  (fields m (mutable hasheq) (mutable meta)) (nongenerative chez-pset-v3))

;; seq cell (seq.ss): the head; the tail, ONE published word (slot 1, see seq.ss
;; seq-tail-realized?, which a claim compare-and-swaps); the cell's kind (sk-* in
;; seq.ss); and its metadata, jolt-nil or a map -- the reference's Cons carries
;; _meta too (natives-meta.ss owns the slot; written only on a cell nobody else
;; holds yet). Four fields, 48 bytes: the reference's Cons is 32, and this was 80
;; -- a forced? mirror for the image, a claim lock and three chunk fields on every
;; cell of every seq, which writ's prover allocated half a terabyte of.
;; A cell that walks a vector or a chunk is the cseqv subtype, carrying cvec, ci
;; and crest (cseq-cvec and co. answer #f / 0 for a plain cell). chez-cseq-v7
;; (head tail forced? kind cvec ci crest lock meta) and chez-cseq-v6 restore
;; through state-image.ss's legacy arm.
(define-record-type cseq
  (fields head (mutable tail) kind (mutable meta))
  (nongenerative chez-cseq-v8))
(define-record-type (cseqv make-cseqv cseqv?)
  (parent cseq) (fields cvec ci crest)
  (nongenerative chez-cseqv-v1) (sealed #t))
;; A cell that knows how many elements it heads is the cseqn subtype, carrying
;; cnt (this cell included): a PersistentList node (PersistentList._count), a
;; StringSeq / ArraySeq / APersistentVector$RSeq cell (their count() is the
;; backing length less the index), and any chain built whole from a Scheme list.
;; jolt-count answers it in O(1) and seq=? compares two of them by count before
;; walking. One more field costs nothing in Chez: a cseq is 40 bytes of fields and
;; header padded to 48, and a cseqn fills that padding. A cell whose tail is lazy
;; or unknown (a Cons, a lazy seq's cell) is never one -- its length is not known
;; without walking.
(define-record-type (cseqn make-cseqn cseqn?)
  (parent cseq) (fields cnt)
  (nongenerative chez-cseqn-v1) (sealed #t))
;; Macros, so they inline as the record accessors they replace did: several sit
;; on the step of every vector walk.
(define-syntax cseq-cvec (syntax-rules () ((_ s) (let ((x s)) (and (cseqv? x) (cseqv-cvec x))))))
(define-syntax cseq-ci (syntax-rules () ((_ s) (let ((x s)) (if (cseqv? x) (cseqv-ci x) 0)))))
(define-syntax cseq-crest (syntax-rules () ((_ s) (let ((x s)) (and (cseqv? x) (cseqv-crest x))))))

;; The empty seq (Clojure's empty list ()), distinct from nil. Its one field is
;; its metadata, jolt-nil or a map (EmptyList extends Obj): a metadata-bearing ()
;; -- an `empty`/`pop`/`with-meta` result -- is a fresh instance, so the shared
;; jolt-empty-list (seq.ss) never carries any. A fielded record is also what
;; keeps Chez from interning every () into one object. natives-meta.ss owns the
;; slot; empty-list-v2 restores through state-image.ss's legacy arm.
(define-record-type empty-list-t (fields (mutable meta)) (nongenerative empty-list-v3))

;; deferred seq node (lazy-bridge.ss): `thunk` is the node's ONE published word
;; (the thunk until the node is forced, then the seq, the next node, or -- from an
;; older image -- a lazyseq-fail); `val` what to run again if a force is cut short
;; (lazyseq-take-call!), cleared once the answer is published; `lock` the claim
;; lock (slot 2, lazy-bridge.ss jolt-lazyseq-lock-index); `meta` is LazySeq's
;; _meta (natives-meta.ss owns the slot; written only on a node nobody else holds
;; yet). jolt-lazyseq-v3 (thunk val realized? error? lock meta: two mirrors of the
;; word, written for the image on every force) and v2 restore through
;; state-image.ss's legacy arm.
(define-record-type jolt-lazyseq
  (fields (mutable thunk) (mutable val) (mutable lock) (mutable meta))
  (nongenerative jolt-lazyseq-v4))

;; deftype/defrecord instance base (records.ss): `desc` the type descriptor,
;; `ext` the extension map, `hasheq` the defrecord __hasheq slot generalized to
;; the family -- 0 = unset; a defrecord caches its structural hash here, a plain
;; deftype its identity hash, and a type with a declared hasheq/hashCode never
;; fills it (records-coll.ss jrec-hasheq-slow); `meta` the instance's metadata,
;; jolt-nil for none -- a record's IObj _meta, the slot the collections have
;; (natives-meta.ss owns it, and writes it only on an instance nobody else holds
;; yet). It used to live in the weak identity side table, where attaching it cost
;; ~500 ns a record (a weak-table insert under a lock) and every record that had
;; any was a weak entry for the collector: rewrite-clj attaches position meta to
;; every node it reads (#1713). The fielded children jrec1..8 and the spill type
;; jrec* (records.ss define-jrec-family) inherit these four fields, so desc-keyed
;; dispatch stays uniform across the family. chez-jrec-v5 (no meta) and older
;; restore through state-image.ss's legacy jrec arm.
(define-record-type (jrec make-jrec0 jrec?)
  (fields (immutable desc) (immutable ext) (mutable hasheq) (mutable meta))
  (nongenerative chez-jrec-v6))

;; transient collection wrapper (transients.ss): defined here so jolt-transient?
;; is open-coded in collections.ss (jolt-get-dispatch) and seq.ss without a
;; forward-reference call.
(define-record-type jolt-transient
  (fields kind (mutable buf) (mutable n) (mutable active) (mutable ord))
  (nongenerative jolt-transient-v3))

;; --- the exit-only-cleanup marker --------------------------------------------
;; A fiber park is a continuation escape that is NOT an exit — the computation
;; resumes where it left off. try/finally lowers to dynamic-wind, so its
;; after-thunk fires on that escape and would run the cleanup mid-operation: a
;; with-open closing a file that is still in use, a lock released while still
;; held.
;;
;; This procedure is the MARK that says so. The back end emits it as the `in`
;; thunk of every finally's dynamic-wind (backend_scheme/sentinel.clj emit-standard-try), and a
;; park drops exactly the winders whose `in` is eq? to it before escaping
;; (fibers.ss jolt-park-winders), so those after-thunks never run on a park.
;; The identity is the whole mechanism, so it must stay ONE shared top-level
;; procedure: a fresh (lambda () #f) per site would compare unequal and the
;; finally would run mid-park again.
;;
;; It has to be a marker and not a record-type test, because Chez tags every
;; dynamic-wind alike: with-mutex is a plain `winder` too, and loader.ss's
;; ldr-wait-for-load! deliberately relies on with-mutex releasing its lock on a
;; park and re-acquiring it on resume. Dropping winders by type would leave a
;; parked fiber holding the loader mutex.
;;
;; The body is never reached for its value — a finally has no before-thunk — so
;; #f is arbitrary.
;;
;; A host dynamic-wind whose after-thunk frees or closes something its body still
;; uses takes the mark too, whatever the body is: a time slice can end anywhere
;; outside a counted lock, so any body can be left and resumed.
(define jolt-finally-in (lambda () #f))

;; The older seam, still used by HOST dynamic-winds that want exit-only cleanup
;; but cannot use the marker because they need a real before-thunk of their own
;; (loader.ss load-namespace*). Emitted code no longer consults it. The Chez
;; fiber scheduler installs the real one (per-carrier, off a virtual register);
;; on a host with no fibers it stays #f. It must NOT be true for any escape
;; other than a park — an interrupt abort is a real exit and its cleanup has to
;; run.
(define jolt-park-unwinding?-hook (lambda () #f))
(define (jolt-park-unwinding?) (jolt-park-unwinding?-hook))

;; The hot one: every `if` whose test is not provably a Scheme boolean goes
;; through this, 2395 sites in a trivial app's emitted source before any of the
;; runtime's own. See jolt-nil? above for why it is a macro.
(define (jolt-truthy?-fn x) (not (or (jolt-nil-t? x) (eq? x #f))))
(define-syntax jolt-truthy?
  (syntax-rules ()
    ((_ e) (let ((v e)) (not (or (jolt-nil-t? v) (eq? v #f)))))
    ((_ e ...) (jolt-truthy?-fn e ...))))

;; --- keywords: interned so identity works; optional namespace ----------------
(define-record-type keyword-t (fields ns name khash) (nongenerative keyword-v1))
;; Grow-only open-addressed tables holding keyword-t directly, split into bare
;; (ns = #f) and namespaced (ns is a string) tables so neither hit path
;; allocates (no combined "ns\0name" string-append) and neither takes a lock.
;;
;; Interning has to be ATOMIC, and for a harder reason than the other side-tables
;; in the runtime: keyword equality IS identity (jolt=2-base answers keywords with
;; eq?, which is what makes (:k m) a pointer compare). Two threads racing the same
;; NEW name each got their own keyword-t, and from then on (= :foo :foo) was false
;; between them — with the hashes still agreeing, since khash is derived from
;; ns/name, so a map lookup found the right bucket and then failed the equality
;; check and answered nil. 8 threads interning 4000 fresh names split 64 of them,
;; and (get {:kw-0 42} :kw-0) across the split came back nil.
;;
;; Concurrency: all writes (inserts and doublings) are serialized under
;; keyword-table-mu, publish every new keyword-t or resized backing vector behind
;; memory-order-release, and never delete or overwrite an occupied slot. Unlocked
;; readers snapshot the current vector and walk linear probes: a hit returns the
;; canonical keyword-t (valid even against an older snapshot, since keywords are
;; immortal); a miss (#f slot) re-checks under keyword-table-mu against the
;; current vector before creating and publishing a new keyword-t.
;; The lock is a leaf: compute-keyword-hasheq is pure arithmetic.
(define keyword-table-mu (make-mutex))
(define keyword-vec-bare (make-vector 1024 #f))
(define keyword-cnt-bare 0)
(define keyword-vec-ns (make-vector 256 #f))
(define keyword-cnt-ns 0)

;; Portable 28-bit string hash (stays inside 30-bit signed fixnums on 32-bit
;; hosts: (h & #x3FFFFF) << 5 + h <= #x17FFFFDF < 2^29, and char <= #x10FFFF).
;; Cold helpers (resize / lookup) share these; the hot path in `keyword`
;; inlines the loop directly so neither bare nor namespaced hits pay any
;; out-of-line Scheme calls.
(define (kw-str-hash s seed)
  (let ((n (string-length s)))
    (let loop ((i 0) (h seed))
      (if (sa-ufx<? i n)
          (let ((h1 (sa-ufx+ (sa-ufxsll (sa-ufxand h #x3FFFFF) 5) h)))
            (loop (sa-ufx+ i 1)
                  (sa-ufxand (sa-ufxxor h1 (char->integer (sa-ustring-ref s i))) #x0FFFFFFF)))
          h))))
(define (kw-hash-bare name)
  (let ((h (kw-str-hash name 5381)))
    (sa-ufxxor h (sa-ufxsra h 14))))
(define (kw-hash-ns ns name)
  (let* ((h0 (kw-str-hash ns 5381))
         (h (kw-str-hash name (sa-ufxand (sa-ufxxor (sa-ufx+ h0 1) #x5A5A5A5) #x0FFFFFFF))))
    (sa-ufxxor h (sa-ufxsra h 14))))
(define (kw-probe-bare vec name h)
  (let ((mask (sa-ufx- (vector-length vec) 1))
        (nlen (string-length name)))
    (let loop ((idx (sa-ufxand h mask)))
      (let ((kw (sa-uvector-ref vec idx)))
        (cond ((not kw) #f)
              ((let ((kn (keyword-t-name kw)))
                 (or (eq? kn name)
                     (and (sa-ufx=? (string-length kn) nlen) (string=? kn name))))
               kw)
              (else (loop (sa-ufxand (sa-ufx+ idx 1) mask))))))))
(define (kw-probe-ns vec ns name h)
  (let ((mask (sa-ufx- (vector-length vec) 1))
        (nslen (string-length ns))
        (nlen (string-length name)))
    (let loop ((idx (sa-ufxand h mask)))
      (let ((kw (sa-uvector-ref vec idx)))
        (cond ((not kw) #f)
              ((and (let ((kn (keyword-t-name kw)))
                      (or (eq? kn name)
                          (and (sa-ufx=? (string-length kn) nlen) (string=? kn name))))
                    (let ((kns (keyword-t-ns kw)))
                      (or (eq? kns ns)
                          (and (sa-ufx=? (string-length kns) nslen) (string=? kns ns)))))
               kw)
              (else (loop (sa-ufxand (sa-ufx+ idx 1) mask))))))))
(define (kw-table-put-bare! kw h)
  (let* ((vec keyword-vec-bare)
         (cap (vector-length vec))
         (cnt (fx+ keyword-cnt-bare 1)))
    (if (fx>=? (fx* cnt 2) cap)
        (let* ((ncap (fx* cap 2))
               (nmask (fx- ncap 1))
               (nvec (make-vector ncap #f)))
          (let copy ((i 0))
            (when (fx<? i cap)
              (let ((old (vector-ref vec i)))
                (when old
                  (let ins ((idx (fxand (kw-hash-bare (keyword-t-name old)) nmask)))
                    (if (vector-ref nvec idx)
                        (ins (fxand (fx+ idx 1) nmask))
                        (vector-set! nvec idx old)))))
              (copy (fx+ i 1))))
          (let ins ((idx (fxand h nmask)))
            (if (vector-ref nvec idx)
                (ins (fxand (fx+ idx 1) nmask))
                (vector-set! nvec idx kw)))
          (set! keyword-cnt-bare cnt)
          (memory-order-release)
          (set! keyword-vec-bare nvec))
        (let ((mask (fx- cap 1)))
          (let ins ((idx (fxand h mask)))
            (if (vector-ref vec idx)
                (ins (fxand (fx+ idx 1) mask))
                (begin
                  (set! keyword-cnt-bare cnt)
                  (memory-order-release)
                  (vector-set! vec idx kw))))))))
(define (kw-table-put-ns! kw h)
  (let* ((vec keyword-vec-ns)
         (cap (vector-length vec))
         (cnt (fx+ keyword-cnt-ns 1)))
    (if (fx>=? (fx* cnt 2) cap)
        (let* ((ncap (fx* cap 2))
               (nmask (fx- ncap 1))
               (nvec (make-vector ncap #f)))
          (let copy ((i 0))
            (when (fx<? i cap)
              (let ((old (vector-ref vec i)))
                (when old
                  (let ins ((idx (fxand (kw-hash-ns (keyword-t-ns old) (keyword-t-name old)) nmask)))
                    (if (vector-ref nvec idx)
                        (ins (fxand (fx+ idx 1) nmask))
                        (vector-set! nvec idx old)))))
              (copy (fx+ i 1))))
          (let ins ((idx (fxand h nmask)))
            (if (vector-ref nvec idx)
                (ins (fxand (fx+ idx 1) nmask))
                (vector-set! nvec idx kw)))
          (set! keyword-cnt-ns cnt)
          (memory-order-release)
          (set! keyword-vec-ns nvec))
        (let ((mask (fx- cap 1)))
          (let ins ((idx (fxand h mask)))
            (if (vector-ref vec idx)
                (ins (fxand (fx+ idx 1) mask))
                (begin
                  (set! keyword-cnt-ns cnt)
                  (memory-order-release)
                  (vector-set! vec idx kw))))))))
(define (keyword-intern-ns-slow ns name h)
  (jolt-with-mutex keyword-table-mu
    (or (kw-probe-ns keyword-vec-ns ns name h)
        (let ((kw (make-keyword-t ns name (compute-keyword-hasheq ns name))))
          (kw-table-put-ns! kw h)
          kw))))
(define (keyword-intern-bare-slow name h)
  (jolt-with-mutex keyword-table-mu
    (or (kw-probe-bare keyword-vec-bare name h)
        (let ((kw (make-keyword-t #f name (compute-keyword-hasheq #f name))))
          (kw-table-put-bare! kw h)
          kw))))
(define (keyword-lookup ns name)
  (if ns
      (kw-probe-ns keyword-vec-ns ns name (kw-hash-ns ns name))
      (kw-probe-bare keyword-vec-bare name (kw-hash-bare name))))
(define (keyword-intern-entries)
  (jolt-with-mutex keyword-table-mu
    (let ((acc '()))
      (define (gather-vec vec)
        (let ((n (vector-length vec)))
          (let loop ((i 0))
            (when (fx<? i n)
              (let ((kw (vector-ref vec i)))
                (when kw (set! acc (cons kw acc))))
              (loop (fx+ i 1))))))
      (gather-vec keyword-vec-bare)
      (gather-vec keyword-vec-ns)
      acc)))
(define (keyword ns name)
  (if ns
      (let* ((nslen (string-length ns))
             (nlen (string-length name))
             (h (let loop ((i 0) (acc 5381))
                  (if (sa-ufx<? i nslen)
                      (loop (sa-ufx+ i 1)
                            (sa-ufxand (sa-ufxxor (sa-ufx+ (sa-ufxsll (sa-ufxand acc #x3FFFFF) 5) acc)
                                                  (char->integer (sa-ustring-ref ns i)))
                                       #x0FFFFFFF))
                      (let loop2 ((j 0) (acc (sa-ufxand (sa-ufxxor (sa-ufx+ acc 1) #x5A5A5A5) #x0FFFFFFF)))
                        (if (sa-ufx<? j nlen)
                            (loop2 (sa-ufx+ j 1)
                                   (sa-ufxand (sa-ufxxor (sa-ufx+ (sa-ufxsll (sa-ufxand acc #x3FFFFF) 5) acc)
                                                         (char->integer (sa-ustring-ref name j)))
                                              #x0FFFFFFF))
                            (sa-ufxxor acc (sa-ufxsra acc 14)))))))
             (vec keyword-vec-ns)
             (mask (sa-ufx- (vector-length vec) 1)))
        (let probe ((idx (sa-ufxand h mask)))
          (let ((kw (sa-uvector-ref vec idx)))
            (cond ((not kw) (keyword-intern-ns-slow ns name h))
                  ((and (let ((kn (keyword-t-name kw)))
                          (or (eq? kn name)
                              (and (sa-ufx=? (string-length kn) nlen) (string=? kn name))))
                        (let ((kns (keyword-t-ns kw)))
                          (or (eq? kns ns)
                              (and (sa-ufx=? (string-length kns) nslen) (string=? kns ns)))))
                   kw)
                  (else (probe (sa-ufxand (sa-ufx+ idx 1) mask)))))))
      (let* ((nlen (string-length name))
             (h (let loop ((j 0) (acc 5381))
                  (if (sa-ufx<? j nlen)
                      (loop (sa-ufx+ j 1)
                            (sa-ufxand (sa-ufxxor (sa-ufx+ (sa-ufxsll (sa-ufxand acc #x3FFFFF) 5) acc)
                                                  (char->integer (sa-ustring-ref name j)))
                                       #x0FFFFFFF))
                      (sa-ufxxor acc (sa-ufxsra acc 14)))))
             (vec keyword-vec-bare)
             (mask (sa-ufx- (vector-length vec) 1)))
        (let probe ((idx (sa-ufxand h mask)))
          (let ((kw (sa-uvector-ref vec idx)))
            (cond ((not kw) (keyword-intern-bare-slow name h))
                  ((let ((kn (keyword-t-name kw)))
                     (or (eq? kn name)
                         (and (sa-ufx=? (string-length kn) nlen) (string=? kn name))))
                   kw)
                  (else (probe (sa-ufxand (sa-ufx+ idx 1) mask)))))))))
(define (keyword? x) (keyword-t? x))

;; --- symbols: ns + name + meta; NOT interned (meta varies), = by ns/name ------
;; The ns/name STRINGS are pooled (like JVM Symbol.intern, which .intern()s them):
;; two separately-read `?a` symbols share one name-string object, so code that
;; compares symbol names by identity (core.logic's non-unique lvar equality, via
;; (str sym)) behaves like the JVM.
;; Same double-check as the keyword tables above. A lost update here is milder —
;; the pool is about STRING identity, and two objects for one name only means the
;; JVM-parity property this exists for stops holding for that name — but it is the
;; same unlocked check-then-set on the same kind of table, reached from every
;; thread that reads a symbol, and the miss path is just as cold.
;;
;;
;; The pool's VALUE is a 2-slot CELL — the canonical string plus a memo slot for
;; its murmur hash — rather than the string itself, and each symbol keeps a pointer
;; to its name's cell (symbol-t-ncell below). That is what makes a freshly built
;; symbol cheap to hash: the murmur over a given name happens once per process, not
;; once per symbol built from it. See symbol-t's comment for why per-object caching
;; alone left the hot shape slow.
;;
;; The memo slot is MUTABLE and starts #f, because hasheq.ss loads after this file
;; and there is no murmur to call while values.ss is still loading. symstr-mhash!
;; (hasheq.ss) is its only writer. Two threads racing compute the same value from
;; the same immutable string, so the loser's store is a no-op — the same benign-race
;; argument as khash below, and the reason the memo needs no lock while the
;; identity-conferring string slot does.
;;
;; The pool is an EPHEMERON table keyed by the canonical string itself, so an
;; entry lasts exactly as long as something outside the pool holds that string:
;; a symbol (its name slot, and its ncell, whose car is the key), or a caller
;; that kept (name sym). While one does, every symbol built from that name gets
;; the same string and cell, so identity is what it was with a strong table.
;; Once none does, no one can compare against the old string, and the next
;; symbol of that name pools a fresh one and re-memos its hash. A strong table
;; kept every name a process ever hashed: each gensym added an entry for good,
;; which is unbounded growth for a program that keeps evaluating generated code.
;; Ephemeron rather than weak, because the value (the cell) points at the key.
;; The table compares a collected entry's key, #!bwp, as well, so the hash and
;; the equivalence take any object.
(define (symbol-pool-hash s) (if (string? s) (string-hash s) 0))
(define (symbol-pool=? a b) (and (string? a) (string? b) (string=? a b)))
(define symbol-string-pool (make-ephemeron-hashtable symbol-pool-hash symbol-pool=?))
(define symbol-string-pool-mu (make-mutex))
(define (make-symstr s) (cons s #f))
(define (symstr-str c) (car c))
(define (symstr-mhash c) (cdr c))                   ; murmur3-hash-unencoded-chars
(define (symstr-mhash-set! c h) (set-cdr! c h))
;; Identity front cache over the pool probe. The pool is keyed by CONTENT
;; (string-hash + string=? per probe), but the hot caller hands over the SAME
;; string object every time: (symbol (name k)) — honeysql's format-dsl does it
;; 92 times per format call — reads the keyword's stored name string, and
;; keywords are interned, so that object is immortal and repeats forever. An
;; eq table turns those probes into a pointer lookup.
;;
;; PER-THREAD (a thread parameter), because a Chez hashtable does not survive
;; concurrent writers; each thread's cache converges on the same cells since
;; the pool underneath is the single source of truth — the values-test
;; cross-thread row pins that.
;;
;; BOUNDED and STRONG, cleared on overflow — deliberately NOT a weak table. A
;; weak entry per one-shot string is scanned by every collection, and a
;; fresh-name workload builds exactly that: the thread-safety gate's 16x40k
;; unique names put ~640k weak entries across the per-thread tables and the
;; GC ground to a halt (measured: the 120s gate at 59 CPU-minutes and
;; climbing). A strong table capped at 2048 entries pins at most 2048 short
;; strings per thread, and clear-on-overflow makes churn amortized O(1) with
;; nothing for the collector to scan. The hot population (keyword-name
;; objects, ~100 per workload) never reaches the cap.
;;
;; The per-thread slot is a VIRTUAL REGISTER, as the hasheq caches' is (hasheq.ss
;; slot 5): a fresh thread starts every one at fixnum 0, so each thread builds a
;; table of its own. Two threads on one would corrupt it. Slot 8 is registered in
;; rt.ss's slot table.
(define symcell-front-cap 2048)
(define jolt-vreg-symcell-cache 8)
(define (intern-symbol-cell-slow s)
  (or (hashtable-ref symbol-string-pool s #f)
      (jolt-with-mutex symbol-string-pool-mu
        (or (hashtable-ref symbol-string-pool s #f)
            (let ((c (make-symstr s)))
              (hashtable-set! symbol-string-pool s c)
              c)))))
(define (intern-symbol-cell s)
  (let ((cache (let ((c (virtual-register jolt-vreg-symcell-cache)))
                 (if (eq? c 0)
                     (let ((t (make-eq-hashtable symcell-front-cap)))
                       (set-virtual-register! jolt-vreg-symcell-cache t)
                       t)
                     c))))
    (or (hashtable-ref cache s #f)
        (let ((c (intern-symbol-cell-slow s)))
          (when (fx>=? (hashtable-size cache) symcell-front-cap)
            (hashtable-clear! cache))
          (hashtable-set! cache s c)
          c))))
(define (intern-symbol-string s)
  (if (string? s) (symstr-str (intern-symbol-cell s)) s))
;; khash caches this symbol's hasheq, the way keyword-t-khash does for keywords,
;; and ncell is the NAME's pool cell — the same one the pool holds, kept here so
;; hashing this symbol never has to look the name up again.
;;
;; khash is MUTABLE and lazily filled (#f until first hashed) rather than computed
;; in the constructor: symbols are built during boot and by the reader, before
;; hasheq.ss is loaded at all, so there is no hash function to call here yet.
;; Filled by symbol-hasheq (hasheq.ss), which is the only writer. Filling it
;; eagerly instead was measured and was WORSE: it turns the load-order problem into
;; an indirect call through a hook that Chez cannot inline, and it charges every
;; symbol for a hash whether or not anything hashes it — (kw->sym k) x92 with the
;; symbols discarded got 12.1 -> 13.5 us. Lazy plus ncell beats both, because ncell
;; is what made the lazy path cheap (47 ns -> 10 ns).
;;
;; ncell is where the per-NAME memoization lives, and it is the point of this
;; whole arrangement. khash alone caches per SYMBOL OBJECT, which does nothing for
;; the shape that matters most — (get m (symbol (name k))), a symbol built for one
;; lookup and dropped — because each call gets a fresh object and re-murmurs a name
;; the process has already hashed thousands of times. The name STRING is the thing
;; that repeats, so that is what the hash hangs off.
;;
;; There is deliberately no cell for the ns. Its contribution is a
;; java-string-hashcode (14.7 ns, not the 45.8 ns murmur), it is paid once per
;; symbol object because khash then covers it, and unqualified symbols — the whole
;; hot population here — skip it entirely. A sixth field on every symbol in the
;; image is not worth that.
;;
;; Two threads hashing one shared symbol both compute the same value from the same
;; immutable ns/name and write it, so the race is benign — the same argument
;; keyword interning cannot make (where identity is the equality) and the reason
;; this can be a plain field instead of a lock. What it replaces is a per-thread
;; weak-eq hashtable keyed by the symbol object, which for the common
;; freshly-allocated-symbol-used-once pattern missed AND inserted on every single
;; lookup: (get m (symbol "x")) grew that table once per call.
(define-record-type symbol-t (fields ns name meta (mutable khash) ncell)
  (nongenerative symbol-v3))

(define (make-symbol-t/pooled ns name meta)
  (if (string? name)
      (let ((nc (intern-symbol-cell name)))
        (make-symbol-t (intern-symbol-string ns) (symstr-str nc) meta #f nc))
      ;; a non-string name cannot be pooled, so it has no cell and hashes the slow
      ;; way through compute-symbol-hasheq.
      (make-symbol-t (intern-symbol-string ns) name meta #f #f)))
(define (jolt-symbol ns name) (make-symbol-t/pooled ns name jolt-nil))
(define (jolt-symbol/meta ns name meta) (make-symbol-t/pooled ns name meta))
;; jolt-symbol of strings cut from a text just now, as the reader makes them: the front
;; cache knows a string by identity, and has never seen these. NS is #f or a string.
(define (jolt-symbol/cut ns name)
  (let ((nc (intern-symbol-cell-slow name)))
    (make-symbol-t (and ns (symstr-str (intern-symbol-cell-slow ns))) (symstr-str nc) jolt-nil #f nc)))
;; A symbol clojure.core/symbol builds at run time from strings (#1713). Its
;; strings are NOT pooled. The JVM's Symbol.intern does not .intern() them
;; either: only a class file's literals are interned, so (identical? (name
;; (symbol s)) (name (symbol s))) is false there, while two quoted '?a share
;; a name, which jolt-symbol keeps. Pooling cost tools.reader ~95 ns per
;; symbol it read: a front-cache miss and insert, then the pool probe, for a
;; string made a moment before and never seen again. Equality falls back to
;; string=? (jolt=2-sym), and the hash finds the name's memo cell when the
;; symbol is first hashed (hasheq.ss symbol-hasheq). NS is #f or a string.
(define (jolt-symbol/unpooled ns name) (make-symbol-t ns name jolt-nil #f #f))

;; ns/name identical means the hasheq is identical, so a symbol rebuilt only to
;; change its metadata inherits the cache instead of recomputing it. with-meta on
;; a symbol used as a map key is otherwise a guaranteed miss.
(define (symbol-t-with-meta s m)
  (make-symbol-t (symbol-t-ns s) (symbol-t-name s) m
                 (symbol-t-khash s) (symbol-t-ncell s)))
(define (jolt-symbol? x) (symbol-t? x))

;; chars/strings: Chez natives (strings treated immutable).

;; --- fast-path invariant for the arm registries ------------------------------
;; jolt=2, jolt-hash and the printers all answer their commonest types before
;; walking their arms. The correctness condition is that NO registered arm may
;; claim one of those, or the fast path would silently skip it. That is enforced
;; here at registration rather than left to a comment, so a shim registering a
;; too-broad predicate fails loudly at the point of registration instead of
;; being quietly ignored at some later call.
;;
;; Each registry passes its OWN probes: the fast paths are not the same set, and
;; a guard wider than the fast path it protects would reject arms that are
;; perfectly legal. jolt-hash, for one, walks the arms for chars, symbols,
;; flonums and bignums, all of which the printer answers directly.
;; A probe whose type is not constructible yet, as a 0-or-1 element list to
;; splice in. Registries load in rt.ss order but so do the types they probe —
;; transients.ss registers a get arm before records.ss defines make-jrec — and a
;; probe that cannot be built is simply one this registration is not checked
;; against, which is strictly better than failing to boot.
(define (probe-if-available thunk)
  (guard (e (#t '())) (list (thunk))))

(define (reject-fast-type-claim! who claims? probes what)
  (for-each
   (lambda (probe)
     ;; A predicate that throws on an unexpected type is not claiming it.
     (when (guard (e (#t #f)) (and (claims? probe) #t))
       (error who
              (string-append
               "arm predicate matches a runtime-owned value type, which " what
               " answers without consulting the arms. Narrow the predicate to "
               "the type this arm actually owns.")
              probe)))
   probes))

;; --- jolt equality (Clojure =) — scalars + collections ----------------------
;; A host shim registers a type's equality via register-eq-arm! instead of
;; set!-wrapping jolt=2 (cf. register-hash-arm!). An arm is (pred . handler), both
;; (a b): the arm applies when pred holds (typically either arg is the type), and
;; handler returns the #t/#f result. Arms are checked before the base scalar/coll
;; cases; the entry is stable.
;;
;; The pairs a fast path answers without consulting the arms are subject to the
;; invariant: jolt=2's fixnum/flonum clauses, and pmap-fast-get's (collections.ss)
;; direct eq?/string=? compares on keyword and string keys — an arm claiming those
;; types would be silently skipped by map lookups (hash-fast-probes already guards
;; the same types for the jolt-hash fast path). jolt=2's third fast clause —
;; (eq? a b) on a non-number — legitimately short-circuits every type including
;; records, so the usual either-arg-is-my-type predicate stays legal even though
;; it matches those. Probes pair DISTINCT values so they land on the value
;; clauses rather than that identity one.
;; A thunk (like hash-fast-probes): (keyword …) needs compute-keyword-hasheq,
;; defined in hasheq.ss which loads after this file — the probes are evaluated
;; at registration time, when the whole runtime is loaded.
(define (eq-fast-probes)
  (append
   (list (cons 0 1) (cons 1.5 2.5)
         (cons (keyword #f "a") (keyword #f "b"))
         (cons (jolt-symbol #f "a") (jolt-symbol #f "b"))
         (cons "s1" "s2")
         ;; Two base scalars of DIFFERENT kinds, and nil against anything, are
         ;; answered ahead of the walk too (jolt=2's base-scalar clause), so an
         ;; arm that would claim such a pair is refused for the same reason. The
         ;; JVM's Util.equiv has no extension point here either: a Keyword is
         ;; never equal to a String, a Long never to a Double, nil only to nil.
         ;; The number pairs cover the exactness-aware number clause that moved
         ;; up with them (bignum and ratio pairs used to reach the arms).
         (cons (keyword #f "a") "a") (cons "a" (jolt-symbol #f "a"))
         (cons (keyword #f "a") (jolt-vector 1)) (cons (keyword #f "a") car)
         (cons (keyword #f "a") jolt-nil) (cons jolt-nil 0) (cons jolt-nil "s")
         (cons 1 2.5) (cons #t (keyword #f "a")) (cons #\a "a") (cons 0 #f)
         (cons (expt 2 70) (expt 2 71)) (cons 1/2 1/3) (cons #\a #\b) (cons #t #f)
         ;; jolt's own collection types, now answered ahead of the walk. All
         ;; pairs that jolt=2 hoists must be probed — a hoisted type missing from
         ;; here is one whose arms register happily and are then silently dead.
         (cons (jolt-vector 1) (jolt-vector 2))
         (cons (make-jolt-lazyseq (lambda () jolt-nil) jolt-nil #f jolt-nil)
               (make-jolt-lazyseq (lambda () jolt-nil) jolt-nil #f jolt-nil))
         (cons (jolt-hash-map (keyword #f "a") 1) (jolt-hash-map (keyword #f "a") 2))
         (cons (jolt-hash-set 1) (jolt-hash-set 2))
         ;; ...and each of the three against a base scalar, either order
         (cons (jolt-vector 1) "s") (cons (keyword #f "a") (jolt-vector 1))
         (cons (jolt-hash-map (keyword #f "a") 1) 0) (cons #\a (jolt-hash-map (keyword #f "a") 1))
         (cons (jolt-hash-set 1) (jolt-symbol #f "a")) (cons #t (jolt-hash-set 1))
         ;; procedures: fn equality is identity, answered ahead of the walk (a
         ;; collision-bucket compare of fn-keyed map keys paid the whole arm
         ;; walk per entry) — so no arm may claim one.
         (cons car cdr)
         ;; ...and against a base scalar or jolt's own collections, either order
         (cons car 0) (cons 1.5 car) (cons car "s") (cons #\a car) (cons car #t)
         (cons (jolt-symbol #f "a") car) (cons car (jolt-vector 1)) (cons (jolt-vector 1) car)
         (cons car (jolt-hash-map (keyword #f "a") 1)) (cons (jolt-hash-map (keyword #f "a") 1) car)
         (cons car (jolt-hash-set 1)) (cons (jolt-hash-set 1) car))
   ;; two jrecs (jolt=2's jrec-pair=? clause). records.ss builds the probe after
   ;; the earliest arms register; those are checked by the dispatch-caches unit
   ;; row after boot instead (probe-if-available).
   (probe-if-available (lambda () (cons jrec-fast-type-probe jrec-fast-type-probe)))
   ;; two classes, and a class against a base scalar either way (jolt=2's class
   ;; clauses). Built once class-model.ss has installed the predicate; the arms
   ;; registered before that are checked by the dispatch-caches unit row.
   (class-value-eq-probes)
   ;; two vars (jolt=2's var clause), once rt.ss has installed the predicate
   (var-value-eq-probes)))
;; Is x a var? #f until rt.ss, which defines var cells after this file, installs
;; var-cell? and the ns/name equality (vars.ss's rule) here
;; (jolt-var-value-install!), with two cells for the probes, so jolt=2 answers
;; a pair of vars ahead of its arm walk. Arms that registered before the install
;; are checked against the new probes then.
(define jolt-var-value? (lambda (x) #f))
(define jolt-var=? (lambda (a b) #f))
(define jolt-var-probe-values '())
(define (var-value-eq-probes)
  (let ((vs jolt-var-probe-values))
    (if (null? vs) '() (list (cons (car vs) (cadr vs))))))
(define (jolt-var-value-install! pred same? a b)
  (set! jolt-var-probe-values (list a b))
  (set! jolt-var=? same?)
  (set! jolt-var-value? pred)
  (for-each (lambda (arm)
              (reject-fast-type-claim! 'jolt-var-value-install!
                                       (lambda (p) ((car arm) (car p) (cdr p)))
                                       (var-value-eq-probes) "the jolt=2 var clause"))
            jolt-eq-arms))
(define (class-value-eq-probes)
  (let ((cs jolt-class-probe-values))
    (if (null? cs)
        '()
        (let ((a (car cs)) (b (cadr cs)))
          (list (cons a b) (cons a "s") (cons 0 b) (cons a car) (cons cdr b))))))
(define (eq-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who
                           (lambda (probe) (pred (car probe) (cdr probe)))
                           (eq-fast-probes)
                           "the jolt=2 / pmap-fast-get fast paths"))
(define jolt-eq-arms '())
(define (register-eq-arm! pred handler)
  (eq-arm-reject-fast-type! 'register-eq-arm! pred)
  (set! jolt-eq-arms (cons (cons pred handler) jolt-eq-arms)))
;; At the END of the walk, for a family of rare values (the arms run newest first).
(define (register-eq-arm-last! pred handler)
  (eq-arm-reject-fast-type! 'register-eq-arm-last! pred)
  (set! jolt-eq-arms (append jolt-eq-arms (list (cons pred handler)))))
;; To the FRONT, the registered arm of HANDLER, for a family whose arm would else be asked
;; after those of rarer kinds that load later.
(define (eq-arm-first! handler)
  (let ((arm (find (lambda (arm) (eq? (cdr arm) handler)) jolt-eq-arms)))
    (set! jolt-eq-arms (cons arm (remq arm jolt-eq-arms)))))
;; Is x a java.lang.Class value? #f until class-model.ss, which loads after
;; this file, installs its jclass? here (jolt-class-value-install!). jolt=2 and
;; jolt-hash answer a class ahead of their arm walks through it.
;; The two classes the fast-path probes use come with the predicate, so this file
;; never looks a class up itself.
(define jolt-class-value? (lambda (x) #f))
(define jolt-class-compare (lambda (c x) 'walk))
(define jolt-class-probe-values '())
(define (jolt-class-value-install! pred compare a b)
  (set! jolt-class-probe-values (list a b))
  (set! jolt-class-compare compare)
  (set! jolt-class-value? pred))
(define (jolt=2-base a b)
  (cond
    ((and (jolt-nil? a) (jolt-nil? b)) #t)
    ((or  (jolt-nil? a) (jolt-nil? b)) #f)
    ((and (number? a) (number? b))                 ; exactness-aware
     (and (eq? (exact? a) (exact? b)) (= a b)))
    ((and (keyword-t? a) (keyword-t? b)) (eq? a b)) ; interned
    ((and (symbol-t? a) (symbol-t? b))
     (and (equal? (symbol-t-ns a) (symbol-t-ns b))
          (string=? (symbol-t-name a) (symbol-t-name b))))
    ((and (char? a) (char? b)) (char=? a b))
    ((and (string? a) (string? b)) (string=? a b))
    ((and (boolean? a) (boolean? b)) (eq? a b))
    ;; Two jolt vectors take the chunked leaf-run compare in jolt-coll=? — it
    ;; walks both leaf arrays in lockstep instead of allocating a seq cell per
    ;; element. A pvec IS jolt-sequential?, so this MUST precede the sequential
    ;; arm below or it is unreachable and every vector compare pays the seq walk
    ;; (measured 5.1 us against 0.19 us on the JVM for two 20-element vectors).
    ((and (pvec? a) (pvec? b)) (jolt-coll=? a b))
    ;; sequential (vector / list / lazy seq) compare element-wise, cross-type:
    ;; (= [1 2 3] (list 1 2 3)) is true. Forward to seq.ss (loaded by rt.ss).
    ((and (jolt-sequential? a) (jolt-sequential? b)) (seq=? a b))
    ((or (jolt-sequential? a) (jolt-sequential? b)) #f)
    ;; other collections (map/set): forward to collections.ss.
    ((and (jolt-coll? a) (jolt-coll? b)) (jolt-coll=? a b))
    (else (eq? a b))))
;; The symbol clause is a FAST PATH, not just a hoist of jolt=2-base's own arm.
;; Symbols are the one scalar jolt allocates fresh on a hot lookup path — a
;; keyword-to-symbol conversion feeding (get m sym) — so every such compare used
;; to walk the whole jolt-eq-arms registry and then four cond clauses before
;; reaching the symbol arm, at 177 ns against 11 ns for the equivalent keyword.
;;
;; eq? first on each half, then string=?: intern-symbol-cell pools the ns and
;; name strings, so the eq? hits for any two symbols read or built through
;; jolt-symbol, which is the whole population in practice. The string=? is not a
;; formality. A symbol whose name is not a string never entered the pool at all
;; (see make-symbol-t/pooled), and a caller that reaches make-symbol-t directly
;; bypasses it too, so eq? alone would answer #f for two symbols that are equal.
;; So the fast case is a pointer compare and the correct case is still a compare
;; of the contents.
;; X is a value whose = against a base scalar (base-scalar? below) Util.equiv
;; settles by kind, with nothing to ask: a base scalar itself, or one of jolt's
;; own vector, map and set types, whose equiv is false against anything that is
;; not a collection. A deftype, a reify, a host object, a fn is NOT here: those
;; are what the arm registry asks (#1769). Syntax so jolt=2/i (rt.ss) tests it
;; inline; X must be a variable. Every pair it settles is in eq-fast-probes.
(define-syntax eq-kind-settled?
  (syntax-rules ()
    ((_ x) (or (fixnum? x) (jolt-nil? x) (keyword-t? x) (string? x) (char? x)
               (boolean? x) (symbol-t? x) (number? x) (pvec? x) (pmap? x) (pset? x)))))
(define (jolt=2 a b)
  (cond ((and (fixnum? a) (fixnum? b)) (= a b))
        ((and (flonum? a) (flonum? b)) (= a b))
        ;; a Float NaN is unequal to itself, as a double NaN is (the clause above):
        ;; a jfloat is a box, so identity alone would call it equal
        ((and (eq? a b) (not (number? a))) (not (and (jfloat? a) (nan? (jfloat-fl a)))))
        ;; Two keywords, and two strings, answer HERE rather than after the arm
        ;; walk. Both pairs are already in eq-fast-probes, so the registry REFUSES
        ;; an arm that would claim them (eq-arm-reject-fast-type!) — that guard is
        ;; what makes answering early safe, and it is the same reason pmap-fast-get
        ;; may compare keyword and string keys directly.
        ;;
        ;; Without these, only the EQUAL case was fast (the eq? clause above catches
        ;; two interned keywords, and jolt=2-base's own clauses sat behind the
        ;; walk). Every UNEQUAL keyword or string compare paid one predicate call
        ;; per registered arm — and the registry grows as libraries load, so the
        ;; cost is invisible on a bare runtime and grows with the program. It is
        ;; also the comparison a map lookup makes on a key miss, so it is on the
        ;; path of every get/assoc that does not hit. Measured on honeysql, whose
        ;; clause walk is all keyword compares: (= :abc :abd) 1.035 -> 0.130 us
        ;; once its own libraries had registered their arms.
        ((and (keyword-t? a) (keyword-t? b)) (eq? a b))  ; interned; eq? settled it above
        ((and (string? a) (string? b)) (string=? a b))
        ;; Chars are immediates, so once eq? has failed they differ. No arm may claim
        ;; a char pair (eq-fast-probes).
        ((and (char? a) (char? b)) #f)
        ((and (symbol-t? a) (symbol-t? b))
         (let ((nsa (symbol-t-ns a)) (nsb (symbol-t-ns b))
               (na (symbol-t-name a)) (nb (symbol-t-name b)))
           (and (or (eq? nsa nsb)
                    (and (string? nsa) (string? nsb) (string=? nsa nsb)))
                (or (eq? na nb) (string=? na nb)))))
        ;; Jolt's OWN collection types answer here too, for the same reason the
        ;; keyword and string clauses do: a compare of two vectors or two maps
        ;; otherwise pays one predicate call per registered arm, and the registry
        ;; GROWS as libraries load. Loading jolt-lang/time (whose __register-eq!
        ;; arm predicate is a Clojure fn called through jolt-invoke) made
        ;; (= v20 v20) 44% slower and `hash` of a 2-entry map 8.4x slower, purely
        ;; from the walk. All three pairs are in eq-fast-probes, so the registry
        ;; REFUSES an arm claiming them — that guard is what makes answering here
        ;; safe, and values-test asserts each of the three separately so a probe
        ;; set losing one cannot go unnoticed. Narrow on purpose: only
        ;; pvec/pmap/pset, never jolt-map? (whose own arms let host types
        ;; masquerade as maps) and never records.
        ((and (pvec? a) (pvec? b)) (jolt-coll=? a b))
        ((and (pmap? a) (pmap? b)) (jolt-coll=? a b))
        ((and (pset? a) (pset? b)) (jolt-coll=? a b))
        ;; Lazy group keys compare by sequence contents (see eq-fast-probes).
        ((and (jolt-lazyseq? a) (jolt-lazyseq? b)) (seq=? a b))
        ;; fn equality is identity (the eq? clause above already answered the
        ;; EQUAL case); answering the unequal case here keeps a fn-keyed map's
        ;; bucket scan off the arm walk. The pair is in eq-fast-probes.
        ((and (procedure? a) (procedure? b)) #f)
        ;; ...and a fn is never equal to a base scalar or to jolt's own vector,
        ;; map or set: no collection's equiv accepts one. data.json asks
        ;; (= value-fn v) of every map entry it writes. The pairs are in
        ;; eq-fast-probes.
        ((and (procedure? a) (or (base-scalar? b) (pvec? b) (pmap? b) (pset? b))) #f)
        ((and (procedure? b) (or (base-scalar? a) (pvec? a) (pmap? a) (pset? a))) #f)
        ;; two vars: the same ns and name (vars.ss). Every binding frame is a
        ;; map keyed by vars, so without this an unequal pair paid the arm walk
        ;; in every (binding ...) and in every frame a dynamic read looked
        ;; through (44x a keyword compare). The pair is in eq-fast-probes once
        ;; rt.ss installs the predicate.
        ((and (jolt-var-value? a) (jolt-var-value? b)) (jolt-var=? a b))
        ;; two deftype/record values: the record arm's own decision, answered
        ;; ahead of the walk it sat at the end of (records-coll.ss jrec-equiv=?,
        ;; loads later — runtime forward ref). The pair is in eq-fast-probes.
        ((and (jrec? a) (jrec? b)) (jrec-equiv=? a b))
        ;; Two classes, by class-model.ss's rule (by name; a retired one only to
        ;; itself), and a class against a base scalar, never equal (Class.equals
        ;; is identity). A handler table keyed by class (Fressian's writer, a
        ;; multimethod's) asks this per entry, and the walk has ~28 arms ahead of
        ;; a class's, more per library loaded.
        ;; jolt-class-value? answers #f until class-model.ss installs jclass?, so
        ;; jolt=2 can run during boot, before classes exist. jolt-class-compare
        ;; (class-model.ss jclass-compare) gives the class arms' answer for a
        ;; class against another class, a procedure or a base scalar, and 'walk
        ;; for anything else. Those pairs are in eq-fast-probes.
        ((jolt-class-value? a) (let ((r (jolt-class-compare a b)))
                                 (if (eq? r 'walk) (jolt=2-walk a b) r)))
        ((jolt-class-value? b) (let ((r (jolt-class-compare b a)))
                                 (if (eq? r 'walk) (jolt=2-walk a b) r)))
        ;; one of jolt's own vector, map or set types against a base scalar, in
        ;; either order: Util.equiv asks the collection's equiv, which is false
        ;; against a non-collection, so nothing else is asked. (= v "s") used
        ;; to walk every arm to reach jolt=2-base's sequential clause. The pairs
        ;; are in eq-fast-probes.
        ((and (or (pvec? a) (pmap? a) (pset? a)) (base-scalar? b)) #f)
        ((and (or (pvec? b) (pmap? b) (pset? b)) (base-scalar? a)) #f)
        ;; nil is equal only to nil (the eq? clause above answered that pair),
        ;; and two base scalars of different kinds are never equal. Both used to
        ;; reach jolt=2-base only AFTER every registered arm had been asked —
        ;; 145-240 ns per miss with 17 arms in a bare runtime, more per library
        ;; loaded — and `case` lowers to a chain of exactly these compares, so
        ;; a keyword case fed a symbol paid that per clause. Sound because the
        ;; JVM's Util.equiv has no extension point for a base-vs-base pair: it
        ;; goes straight to k1.equals(k2), and Keyword/Symbol/String/Character/
        ;; Boolean equality is by kind. Numbers keep the exactness-aware
        ;; compare of jolt=2-base. Every pair answered here is in
        ;; eq-fast-probes, so the registry refuses an arm that would claim one.
        ;; nil on the LEFT is Util.equiv's k1 == null: false without asking k2.
        ;; nil on the right is k1.equiv(nil) when k1 is a collection and
        ;; k1.equals(nil) otherwise, so a deftype or a reify that declares its
        ;; own equality answers for itself (#1769); every other type's equals
        ;; is false against null.
        ((jolt-nil? a) #f)
        ((jolt-nil? b) (cond ((jrec? a) (jrec-equiv=? a b))
                             ((reify-declares-eq? a) (reify-equiv=? a b))
                             (else #f)))
        ;; A keyword equals only itself (Keyword.equals is identity, and the eq?
        ;; clause above answered that), unless the other operand is a type
        ;; whose own equiv Util.equiv asks when it is a collection: a deftype
        ;; or a reify (#1769). Anything else -- a host object (a Class token, a
        ;; stream), one of jolt's own collections, a fn -- is never equal to a
        ;; keyword. A multimethod table keyed by both classes and keywords
        ;; compares the two kinds on every bucket collision, and each compare
        ;; walked every registered arm (about 1 us). The pairs are probed
        ;; (eq-fast-probes here, the jhost one by the dispatch-caches unit row
        ;; after boot), so no arm may claim one. reify-declares-eq? is defined
        ;; in records-dispatch.ss, which loads later: a runtime forward ref.
        ((and (keyword-t? a) (not (jrec? b)) (not (reify-declares-eq? b))) #f)
        ;; jolt-host-object? is a procedure host-static.ss defines over its
        ;; jhost record: a forward reference to a record op is refused here
        ;; (record-inline-test), a call resolved at run time is not.
        ((and (keyword-t? b) (jolt-host-object? a)) #f)
        ((and (base-scalar? a) (base-scalar? b))
         (cond ((and (number? a) (number? b)) (and (eq? (exact? a) (exact? b)) (= a b)))
               ((and (char? a) (char? b)) (char=? a b))
               ((and (boolean? a) (boolean? b)) (eq? a b))
               (else #f)))
        (else (jolt=2-walk a b))))
;; A type's own equals or equiv answers ahead of the arms, where Util.equiv asks it: an
;; arm claims every pair with a value of its type on either side, and says false for a
;; deftype whose equals says true. Both tests are record tests for any other pair
;; (records-coll.ss and records-dispatch.ss, which load later: runtime forward refs).
(define (jolt=2-walk a b)
  (cond ((reify-decides-eq? a b) (reify-equiv=? a b))
        ((jrec-decides-eq? a b) (jrec-equiv=? a b))
        (else (let loop ((as jolt-eq-arms))
                (cond ((null? as) (jolt=2-base a b))
                      (((caar as) a b) ((cdar as) a b))
                      (else (loop (cdr as))))))))
;; the scalar kinds whose equality the JVM decides by kind: nil, Number, Keyword,
;; Symbol, String, Character, Boolean. Records, host types and collections are
;; NOT here — those are what the arm registry exists for.
(define (base-scalar? x)
  (or (number? x) (keyword-t? x) (string? x) (symbol-t? x) (char? x) (boolean? x)
      (jolt-nil? x)))
(define (jolt= a . rest)
  (let loop ((a a) (rest rest))
    (cond ((null? rest) #t)
          ((jolt=2 a (car rest)) (loop (car rest) (cdr rest)))
          (else #f))))

;; --- jolt hash — consistent with jolt= (for the HAMT) -----------------------
;; A host shim (records, host-table, inst-time, …) registers its type's hash via
;; register-hash-arm! instead of set!-wrapping jolt-hash — the arms are disjoint
;; types, checked before the base cases, so the full behavior is gathered here plus
;; the registry rather than scattered across a set! chain (cf. register-str-render!).
;; Narrower than the printer's set: nil, keywords, symbols, fixnums, booleans,
;; strings, chars, procedures, jolt's collections, defrecords and classes are
;; answered before the arm walk, so flonums, bignums and ratios still reach the
;; arms and an arm claiming one of those is legal.
;; Built on demand, not at load: interning a keyword needs hasheq.ss, which
;; rt.ss loads after this file. Every arm registers later still.
;;
;; Do two = values always hash alike? Among Chez's numbers, strings, keywords,
;; symbols, chars, BigDecimals, plain defrecords and jolt's vectors, seqs, hash maps and
;; hash sets they do. Elsewhere the JVM does not promise it: a Float and the Double it equals,
;; an ArrayList and the vector it equals, an AtomicLong and its value, a deftype whose
;; equals says more than its hashCode all hash apart, and so may a sorted map or set,
;; whose = asks its comparator, and the hash set it equals ((sorted-set 1) and #{1.0},
;; host-table.ss sorted-hash). hasheq-agrees? is #t until a value of such a type is
;; hashed; from then on = may not infer inequality from two hashes (hasheq-rejects?,
;; collections.ss). A collection's cached hash was made by hashing its elements, so the
;; flag is down before any cache it matters to is filled.
(define hasheq-agrees? #t)
(define (hasheq-may-disagree!)
  (when hasheq-agrees?
    (set! hasheq-agrees? #f)
    ;; neither this store nor that of a cached hash, a fixnum, has a fence of its own;
    ;; hasheq-rejects? has the acquire this one goes with
    (memory-order-release)))
;; a type of a later file whose = values all hash alike says so here (java/bigdec.ss)
(define hash-follows-equality? (lambda (x) #f))
(define (register-hash-follows-equality! pred)
  (let ((others hash-follows-equality?))
    (set! hash-follows-equality? (lambda (x) (or (pred x) (others x))))))
;; what the arm walks of jolt-hash and jolt-hasheq are about to hash (sorted-hash,
;; host-table.ss, speaks for a sorted collection). The flag comes first: once it is down
;; there is nothing to ask of X.
(define (note-hashed! x)
  (when hasheq-agrees?
    (unless (or (number? x) (hash-follows-equality? x) (jolt-symbol? x) (jolt-sequential? x)
                (jolt-coll? x) (jrec? x))
      (hasheq-may-disagree!))))
(define (hash-fast-probes)
  (append
   (list jolt-nil (keyword #f "k") (jolt-symbol #f "s") 0 "s" #\c #t #f
         ;; as in eq-fast-probes: every type jolt-hash / jolt-hasheq answers
         ;; ahead of the walk, sets included. Procedures hash by identity
         ;; (procedure-hasheq, hasheq.ss) ahead of the walk too.
         (jolt-vector 1) (jolt-hash-map (keyword #f "k") 1) (jolt-hash-set 1)
         car)
   ;; a jrec answers via its hasheq slot ahead of the walk. records.ss loads
   ;; after several arm registrants, and a probe that cannot be built is one
   ;; those registrations are not checked against (probe-if-available).
   (probe-if-available (lambda () jrec-fast-type-probe))
   ;; a class (jolt-hash's class clause)
   (map car (class-value-eq-probes))))
(define (hash-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who pred (hash-fast-probes) "the jolt-hash fast path"))
(define jolt-hash-arms '())
(define (register-hash-arm! pred handler)
  (hash-arm-reject-fast-type! 'register-hash-arm! pred)
  (set! jolt-hash-arms (cons (cons pred handler) jolt-hash-arms)))
;; At the END of the walk, for a family of rare values (the arms run newest first).
(define (register-hash-arm-last! pred handler)
  (hash-arm-reject-fast-type! 'register-hash-arm-last! pred)
  (set! jolt-hash-arms (append jolt-hash-arms (list (cons pred handler)))))
(define (jolt-hash-base x)
  ;; Delegate to jolt-hasheq for all scalars; sequential/coll handled by
  ;; seq-hash / jolt-coll-hash which now use the Murmur3 mixers from hasheq.ss.
  ;; Only jolt-hash calls this, once its arms have all passed on x, and x is none
  ;; of the types jolt-hasheq answers ahead of its walks (jolt-hash answered
  ;; those, and the sequentials above). So jolt-hasheq's route for x is its own
  ;; arms, then jolt-hash-arms again, then the fallback: the second walk of
  ;; jolt-hash-arms is skipped here, as it can only miss again. It was a third
  ;; of the hash of a host object no arm claims ((hash (Object.))).
  (cond
    ((jolt-sequential? x) (seq-hash x))
    ((jolt-coll? x) (jolt-coll-hash x))
    (else (let loop ((as jolt-hasheq-arms))
            (cond ((null? as) (jolt-hasheq-fallback x))
                  (((caar as) x) ((cdar as) x))
                  (else (loop (cdr as))))))))
(define (jolt-hash x)
  ;; Fast path for common types: skip the arm walk entirely.
  (cond ((jolt-nil? x) 0)
        ((keyword-t? x) (keyword-t-khash x))
        ((symbol-t? x) (jolt-hasheq x))
        ((fixnum? x) (jolt-hasheq x))
        ((boolean? x) (if x 1231 1237))
        ((string? x) (jolt-hasheq x))
        ((char? x) (jolt-hasheq x))
        ;; identity hasheq (hasheq.ss loads later; resolved at call time), in
        ;; hash-fast-probes so no arm may claim a procedure.
        ((procedure? x) (jolt-hasheq x))
        ;; Collections answer before the walk for the same reason (see jolt=2).
        ;; This one is the worse of the two: a pmap already CACHES its hasheq, so
        ;; the arm walk was the entire cost of a repeat `hash` of a map, and it is
        ;; paid again per nested collection. Routing matches jolt-hash-base
        ;; exactly — a pvec is jolt-sequential?, and seq-hash and jolt-coll-hash's
        ;; pvec arm are both (hash-ordered (jolt-seq x)) — so hash VALUES are
        ;; unchanged and the HAMT keeps working.
        ;; pvec-hasheq-cached (hasheq.ss, loads later — runtime forward ref like
        ;; seq-hash below): cached-field read, leaf-run compute on a miss. Same
        ;; hash VALUES as the seq walk, so the HAMT keeps working.
        ((pvec? x) (pvec-hasheq-cached x))
        ((pmap? x) (jolt-coll-hash x))
        ((pset? x) (jolt-coll-hash x))
        ;; jrec: hasheq slot read, slow-path dispatch on 0 (records-coll.ss,
        ;; loads later — runtime forward ref like the collection clauses).
        ((jrec? x) (jrec-hasheq-fast x))
        ;; a class: its name's hash (class-model.ss jclass-hash), ahead of the
        ;; ~28 arms it used to sit behind (see the class clause in jolt=2). In
        ;; hash-fast-probes, so no arm may claim one.
        ((jolt-class-value? x) (jclass-hash x))
        (else (note-hashed! x)
              (let loop ((as jolt-hash-arms))
                (cond ((null? as) (jolt-hash-base x))
                      (((caar as) x) ((cdar as) x))
                      (else (loop (cdr as))))))))

;; A multimethod (multimethods.ss holds everything that works on one). The type
;; is defined here, ahead of seq.ss, so the fixed-arity invokes there test a
;; multifn with the open-coded predicate (#1713): a multifn reached through a
;; var is not a procedure, and a call to it used to fall through to the
;; variadic jolt-invoke. A record op named before its type is defined compiles
;; as a variable call instead (the recordinline gate).
(define-record-type jolt-multifn
  (fields name dispatch-fn methods default hierarchy prefers
          cache (mutable cache-epoch) (mutable cache-hier) (mutable icache))
  (nongenerative jolt-multifn-v3))

;; --- unit line bases ----------------------------------------------------------
;; A form compiled on the runtime load path emits its lines relative to the
;; line it starts on (jolt.backend-scheme.session *unit-line-base*), so its text
;; does not change when an edit above it moves it. jolt-emit-line-base is that
;; line while the back end emits it (jolt.host/emit-line-base); the loaded code
;; reads jolt-unit-line-base back as it runs, which the load binds around the
;; unit (compile-eval.ss) or, in a namespace cache file that replays the units,
;; sets with a statement written ahead of each one.
(define jolt-emit-line-base (sa-make-fresh-parameter #f))
(define jolt-unit-line-base (sa-make-fresh-parameter #f))
;; (top-level form . its number, or until that is asked for the load's count) beside jolt-emit-line-base: what
;; tells apart the generated classes of two forms that lines counted from their
;; own first line do not (jolt.host/emit-form-hash; jolt.analyzer.objx objx-pos-id).
(define jolt-emit-form (sa-make-fresh-parameter #f))
;; The form's hash and which of the load's equal forms it is, in one number: two
;; (reify P …) entries alike to the letter are two classes. compile-eval.ss, which
;; counts them, installs it.
(define jolt-emit-form-number (lambda (form counts) (jolt-hash form)))
(define (set-jolt-emit-form-number! f) (set! jolt-emit-form-number f))
(define (jolt-emit-form-hash)
  (let ((u (jolt-emit-form)))
    (if u
        (begin
          (unless (number? (cdr u)) (set-cdr! u (jolt-emit-form-number (car u) (cdr u))))
          (cdr u))
        jolt-nil)))
;; A cache file's (jolt-unit-line-base-set! N) statements replace the base for
;; the units after them, so whatever loads one must give them a frame to set it
;; in, or the base outlives the file and the caller's own relative lines resolve
;; against it. with-unit-line-base-frame is that frame, and a set outside one
;; raises instead of leaking.
(define jolt-unit-line-frame (sa-make-fresh-parameter #f))
(define-syntax with-unit-line-base-frame
  (syntax-rules ()
    ((_ body ...) (parameterize ((jolt-unit-line-base (jolt-unit-line-base))
                                 (jolt-unit-line-frame #t))
                    body ...))))
(define (jolt-unit-line-base-set! b)
  (unless (jolt-unit-line-frame)
    (error 'jolt-unit-line-base-set! "no line-base frame open (with-unit-line-base-frame)" b))
  (jolt-unit-line-base b))
;; A relative line in the text is the offset plus this flag (2^40, past any
;; real line), so a reader can tell it from an absolute one; jolt-unit-line
;; resolves it against the base bound as the unit runs.
(define jolt-line-rel-flag 1099511627776)
(define (jolt-unit-line-rel? l) (and (fixnum? l) (>= l jolt-line-rel-flag)))
(define (jolt-unit-line l)
  (if (jolt-unit-line-rel? l)
      (+ (or (jolt-unit-line-base) 0) (- l jolt-line-rel-flag))
      l))
