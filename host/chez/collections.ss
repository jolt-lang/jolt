;; persistent collections on the Chez RT.
;;
;; The vector / map / set the emitted programs construct from literals and
;; operate on via the lowered leaf ops (conj/get/nth/count/assoc/...). Loaded by
;; rt.ss after values.ss; jolt=2 / jolt-hash (values.ss) call into the
;; jolt-coll? / jolt-coll=? / jolt-coll-hash hooks defined here (forward refs,
;; resolved at run time — nothing is CALLED during load).
;;
;; The persistent vector is a copy-on-write Scheme vector and the map/set are a
;; bitmap HAMT. They live in Scheme; correctness, not perf, is the gate.

;; ============================================================================
;; small immutable-vector helpers
;; ============================================================================
;; No copy here is a checked Scheme loop: the runtime compiles at
;; optimize-level 2, where such a loop pays a type and bounds check per element
;; (a 64-slot copy measured 390ns). Whole vectors, computed ranges, and appends
;; (a node update, vec-copy-range, vec-append2) are the target's block copy
;; INTO A FRESH vector (sa-vector-copy / sa-subvector / sa-vector-append): no
;; initializing fill and no write barrier per slot, 19ns for 32 slots against
;; 82 for the unchecked loop below and 86 for Chez's vector-copy!, which is
;; that same barriered loop. vec-remove2 block-copies the longer surviving side
;; with sa-subvector and fills only the shorter side (at most half the slots,
;; none at the ends). HAMT insertion likewise aligns the longer side with a
;; bulk copy and only moves the remaining slots individually. Never a bare
;; vector-copy: the vendored irregex redefines that name at top level as a
;; one-argument loop.
(define (vec-copy-range v start end) (sa-subvector v start end))
;; slots 0..n-1 of v into out, unchecked: out was just made at least n long
(define (vec-fill-prefix! out v n)
  (let loop ((j 0))
    (when (sa-ufx<? j n)
      (sa-uvector-set! out j (sa-uvector-ref v j))
      (loop (sa-ufx+ j 1)))))
;; functional update at index i. The node widths that dominate -- a full node and
;; the short paths of a small map -- are built by a constructor of that width,
;; which skips the block copy's setup (5 to 17 ns a node); any other width is one
;; block copy.
(define-syntax vec-copy-slots
  (syntax-rules ()
    ((_ v j ...) (vector (sa-uvector-ref v j) ...))))
(define (vec-set v i x)
  (let ((out (case (vector-length v)
               ((1) (vec-copy-slots v 0))
               ((2) (vec-copy-slots v 0 1))
               ((4) (vec-copy-slots v 0 1 2 3))
               ((32) (vec-copy-slots v 0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15
                                      16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31))
               (else (sa-vector-copy v)))))
    (vector-set! out i x)
    out))
;; Constant read-only pad vectors for sa-vector-append: appending a non-empty
;; vector to a pad avoids allocating a throwaway tail vector while keeping
;; sa-vector-append's unbarriered block copy. Callers MUST guard (fx=? n 0)
;; so sa-vector-append always receives a non-empty prefix and returns a fresh
;; vector; never mutate a pad vector.
(define vec-pad-1 (vector #f))
(define vec-pad-2 (vector #f #f))
(define vec-pad-3 (vector #f #f #f))
(define vec-pad-4 (vector #f #f #f #f))
(define vec-pad-6 (vector #f #f #f #f #f #f))
(define vec-pad-8 (vector #f #f #f #f #f #f #f #f))
;; the two below serve the array-mode map's k/v slot vector (and vec-remove2
;; also drops entries from HAMT nodes)
(define (vec-append2 v k x)           ; copy of v with k and x appended
  (let ((n (vector-length v)))
    (if (fx=? n 0)
        (vector k x)
        (let ((out (sa-vector-append v vec-pad-2)))
          (sa-uvector-set! out n k)
          (sa-uvector-set! out (sa-ufx+ n 1) x)
          out))))
(define (vec-remove2 v i)             ; copy of v with slots i and i+1 dropped
  (let* ((n (vector-length v)) (m (fx- n 2)))
    (if (fx<=? (fx+ i i) m)
        (let ((out (sa-subvector v 2 n)))
          (when (fx>? i 0) (vec-fill-prefix! out v i))
          out)
        (let ((out (sa-subvector v 0 m)))
          (let loop ((j (fx+ i 2)))
            (when (sa-ufx<? j n)
              (sa-uvector-set! out (sa-ufx- j 2) (sa-uvector-ref v j))
              (loop (sa-ufx+ j 1))))
          out))))

;; ============================================================================
;; persistent vector — 32-way trie + tail (Clojure's PersistentVector)
;; ============================================================================
;; cnt elements live in a trie of 32-wide nodes (root, height = shift bits) plus a
;; trailing `tail` chunk of 1..32. conj appends to the tail and, when it fills,
;; pushes it into the trie by path-copy — so conj is O(1) amortized and a linear
;; build is O(n), not the O(n^2) of a flat copy-on-write array. nth/assoc/pop are
;; O(log32 n). Trie nodes are Scheme vectors holding only their live children
;; (grown left-to-right), so a node's length is its child count.
;;
;; `ent` #t marks a MAP ENTRY (the [k v] pair seq'd out of a map). An entry has 2
;; elements (all in the tail), equals its [k v] vector and walks like one, and is
;; both vector? (Clojure's MapEntry implements IPersistentVector) and map-entry?.
;; Modifying an entry (conj/assoc/pop) yields a plain vector (ent #f).
;;
;; make-pvec and pvec-v keep the old flat-vector API: make-pvec builds a trie from
;; a Scheme vector (every existing caller still passes one) and pvec-v materializes
;; it back, so only this file's internals change.
(define pv-bits 5)
(define pv-width 32)
(define pv-mask 31)
(define pv-empty-node (vector))
;;
;; The pvec record (cnt shift root tail ent hasheq meta, chez-pvec-v4) is
;; defined in values.ss with the other collection layouts, ahead of every
;; dispatcher; mk-pvec fills the hasheq and meta defaults.
(define (mk-pvec cnt shift root tail ent)
  (%mk-pvec cnt shift root tail ent 0 jolt-nil))

;; `ent` is the vector's KIND, not just the entry flag: #f = plain vector,
;; #t = map entry (above), 'subvec = a subvec view (class
;; clojure.lang.APersistentVector$SubVector — issue #629). One shared
;; representation; only the class answer and its jch tags differ. Readers must
;; test the kind explicitly, never truthiness.
;;
;; The kind a modifying op's result carries: an entry decays to a plain vector
;; (documented above), a subvec stays a subvec — the JVM's SubVector answers
;; cons/assocN/pop with a SubVector.
(define (pv-derived-ent p) (let ((e (pvec-ent p))) (if (eq? e #t) #f e)))
;; same structure, same cached hash, a different kind and no metadata (a subvec
;; is a fresh nil-meta view, RT.subvec's; an entry never carries any)
(define (pvec-with-ent p e)
  (if (eq? (pvec-ent p) e)
      p
      (%mk-pvec (pvec-cnt p) (pvec-shift p) (pvec-root p) (pvec-tail p) e (pvec-hasheq p) jolt-nil)))
;; the public subvec stamp: a non-empty slice is a SubVector; an empty one is
;; RT.subvec's PersistentVector.EMPTY, so it stays plain
(define (pvec-as-subvec r)
  (if (and (pvec? r) (fx>? (pvec-cnt r) 0)) (pvec-with-ent r 'subvec) r))

;; trailing helpers over Scheme vectors used by the trie
(define (vec-snoc v x)                 ; copy v with x appended
  (let ((n (vector-length v)))
    (if (fx=? n 0)
        (vector x)
        (let ((out (sa-vector-append v vec-pad-1)))
          (sa-uvector-set! out n x)
          out))))
(define (vec-drop-last v) (vec-copy-range v 0 (fx- (vector-length v) 1)))
(define (vec-take v n) (vec-copy-range v 0 n))
(define (vec-set-or-snoc v i x)        ; replace index i, or append when i = length
  (let ((n (vector-length v))) (if (fx<? i n) (vec-set v i x) (vec-snoc v x))))


;; --- RRB relaxed nodes -------------------------------------------------------
;; catvec/slice (below) produce RELAXED branch nodes: children needn't be full,
;; so radix addressing gives way to a size-table search. A relaxed node is a
;; dedicated record — a regular branch is a Scheme vector of children and a leaf
;; is a chunk of ELEMENTS (which can themselves be Scheme vectors), so a record
;; is the only representation whose discrimination is total: rrbnode? and
;; vector? are disjoint, and a value is only ever treated as a node at level>0.
;; sizes are CUMULATIVE subtree counts (sizes[k] = elements in children 0..k).
;;
;; Invariants:
;;  - a pvec whose root is a plain vector is a CLASSIC PersistentVector trie
;;    (full 32-wide leaves, 32-aligned tailoff) — every pre-RRB invariant holds
;;    and every pre-RRB code path runs unchanged;
;;  - a pvec whose root is an rrbnode may be arbitrary: the size tables are
;;    authoritative and the tail is the last 0..32 elements (tailoff is
;;    cnt - tail length, NOT the aligned formula);
;;  - inside an RRB trie a plain-vector branch means LEFTWISE DENSE (all but
;;    the last child fully dense), so radix addressing on a subtree-relative
;;    index is valid from that node down.
(define-record-type rrbnode (fields sizes children) (nongenerative chez-rrbnode-v1))

;; first child whose cumulative size exceeds i (linear over <=32 slots)
(define (rrb-find-child sizes i)
  (let loop ((k 0))
    (if (fx<=? (vector-ref sizes k) i) (loop (fx+ k 1)) k)))

(define (pv-tailoff-of p) (fx- (pvec-cnt p) (vector-length (pvec-tail p))))

;; leaf resolution: the chunk holding index i and i's offset within it. The
;; classic trie keeps its radix descent (one rrbnode? test per level is the only
;; added cost); a relaxed node switches to its size table and subtree-relative
;; addressing from there down. At level 0 the low 5 bits are the offset for
;; both absolute (classic) and relative (leftwise-dense subtree) indices.
(define (pv-leaf-for p i)
  (let ((tailoff (pv-tailoff-of p)))
    (if (fx>=? i tailoff)
        (values (pvec-tail p) (fx- i tailoff))
        (let loop ((node (pvec-root p)) (level (pvec-shift p)) (i i))
          (cond
            ((fx=? level 0) (values node (fxand i pv-mask)))
            ((rrbnode? node)
             ;; a relaxed node below dense ancestors receives an unmasked index;
             ;; its in-subtree part is the low level+5 bits (dense ancestors are
             ;; aligned), and masking a subtree-relative index is the identity.
             (let* ((i (fxand i (fx- (fxsll 1 (fx+ level pv-bits)) 1)))
                    (sizes (rrbnode-sizes node))
                    (k (rrb-find-child sizes i))
                    (sub (if (fx=? k 0) i (fx- i (vector-ref sizes (fx- k 1))))))
               (loop (vector-ref (rrbnode-children node) k) (fx- level pv-bits) sub)))
            (else (loop (vector-ref node (fxand (fxsra i level) pv-mask))
                        (fx- level pv-bits) i)))))))
;; The element at index i below the tail offset, from NODE at LEVEL down (i is
;; still the vector's own index): pv-leaf-for's descent ending in the read, so
;; no leaf and offset come back as two values. The shift and mask are the
;; literals pv-bits and pv-mask hold (5 and 31), so the loop doesn't reload them
;; as top-level variables. The relaxed level is pv-leaf-for's.
;; pvec-nth-in-range's inline dense descent hands over to it when it meets a
;; relaxed node.
(define (pv-trie-ref-from node level i)
  (let loop ((node node) (level level) (i i))
    (cond
      ((fx=? level 0) (vector-ref node (fxand i 31)))
      ((vector? node) (loop (vector-ref node (fxand (fxsra i level) 31)) (fx- level 5) i))
      (else
       (let* ((i (fxand i (fx- (fxsll 1 (fx+ level pv-bits)) 1)))
              (sizes (rrbnode-sizes node))
              (k (rrb-find-child sizes i))
              (sub (if (fx=? k 0) i (fx- i (vector-ref sizes (fx- k 1))))))
         (loop (vector-ref (rrbnode-children node) k) (fx- level pv-bits) sub))))))
;; the 32-chunk Scheme vector holding index i (the tail or a trie leaf)
(define (pv-chunk-for p i)
  (let-values (((chunk off) (pv-leaf-for p i))) chunk))

;; jolt models every number as a double, so vector indices arrive as flonums —
;; coerce an integer-valued index to a Scheme fixnum before bounds math.
;; A double index is RT.intCast's longCast first (jolt-long-of-double): NaN is
;; 0 and an infinity is "Value out of range for long", not Chez's exact error.
;; An index that is no number is the JVM's failed cast.
(define (->idx i) (if (fixnum? i) i (idx-of-nonfixnum i)))
(define (idx-of-nonfixnum i)
  (cond ((flonum? i) (jolt-long-of-double i))
        ((number? i) (if (integer? i) i (truncate i)))
        ((jfloat? i) (jolt-long-of-double (jfloat-fl i)))
        ((jolt-num-slow? i) (jolt-long-cast-slow i))
        (else (jolt-nth-index-throw i))))
;; An int-indexed op (nth, aget, aset, subs, subvec, .charAt) takes its index
;; through RT.intCast on the JVM before it looks at the collection: longCast
;; (a double or bignum past the long range is IllegalArgumentException "Value
;; out of range for long: x"), then Math.toIntExact (outside the int range is
;; ArithmeticException "integer overflow"). No collection holds 2^31 elements,
;; so every such index is out of bounds too, and the check lives on the
;; out-of-bounds branches: an in-range read never pays for it. Returns when the
;; index fits an int, for the caller's own bounds error.
;;
;; The KEYED ops are the other half: get, contains?, find, a vector invoked as
;; a fn, assoc and assoc! read a key with Number.intValue, which keeps the low
;; 32 bits instead of refusing, so (get [:a :b] 4294967297) is :b on the JVM.
;; A vector takes only an integer key (Util.isInteger: a double is no index);
;; a string or array takes any Number, a double truncated the way (int) casts.
;; Number.intValue of an exact integer: its low 32 bits, signed.
(define (int32-low n)
  (let ((m (bitwise-and n #xFFFFFFFF)))
    (if (>= m #x80000000) (- m #x100000000) m)))
;; A vector's key as an index, or #f for a key that is not an integer.
(define (vec-key-index k)
  (cond ((fixnum? k) (if (and (fx>=? k -2147483648) (fx<=? k 2147483647)) k (int32-low k)))
        ((and (number? k) (exact? k) (integer? k)) (int32-low k))
        (else #f)))
;; A string's or array's key as an index (RT.getFrom/contains), or #f for a key
;; that is not a Number: Number.intValue. A double's is Java's (int) cast, where
;; NaN is 0 and past the int range it saturates; a Float's and a Ratio's go through
;; the double; a BigDecimal's is the low 32 bits of its integer part.
(define (num-key-index k)
  (cond ((vec-key-index k))
        ((flonum? k)
         (cond ((not (fl= k k)) 0)
               ((fl>= k 2147483647.0) 2147483647)
               ((fl<= k -2147483648.0) -2147483648)
               (else (exact (fltruncate k)))))
        ((number? k) (num-key-index (inexact k)))
        ((jfloat? k) (num-key-index (jfloat-fl k)))
        ((jolt-num-slow? k) (int32-low (jolt-integral-value-slow k 32)))
        (else #f)))
(define (index-int-check! i)
  (cond ((fixnum? i)
         (unless (and (fx>=? i -2147483648) (fx<=? i 2147483647))
           (throw-jvm 'ArithmeticException "integer overflow")))
        ((flonum? i)
         (cond ((or (fl> i 9.223372036854775807e18) (fl< i -9.223372036854775808e18))
                (throw-jvm 'IllegalArgumentException
                           (string-append "Value out of range for long: " (jolt-str-render-one i))))
              ((or (fl>= i 2147483648.0) (fl<= i -2147483649.0))
               (throw-jvm 'ArithmeticException "integer overflow"))))
        ((and (number? i) (exact? i) (integer? i))
         (if (and (>= i -9223372036854775808) (<= i 9223372036854775807))
             (throw-jvm 'ArithmeticException "integer overflow")
             (throw-jvm 'IllegalArgumentException
                        (string-append "Value out of range for long: " (number->string i)))))))
(define (pvec-count p) (pvec-cnt p))
;; jolt-nth's throwing pvec read as its own entry: the base definition's pvec
;; arm and the fast path hoisted in front of the set! wrapper chain
;; (natives-array.ss, the outermost link) share this ONE copy. The nil-index
;; raise and ->idx coercion lived in jolt-nth ahead of type dispatch; a
;; hoisted pvec case never reaches them, so both happen here, inlined — this
;; is the hot read, every call frame in front of pv-leaf-for costs.
;; The tail is tested HERE, before pv-leaf-for: every vector of 32 or fewer
;; elements is all tail, and a tail index is one subtraction and a vector-ref,
;; where pv-leaf-for's two-value return through let-values costs 9 of the 13 ns
;; a small-vector nth used to take.
;;
;; A macro, not a procedure: every read of a vector element in the runtime
;; (nth, get, a vector called as a fn, peek, the transient and queue reads)
;; comes through here, and as a call it was one more frame between the caller
;; and a vector-ref -- with three of them chained on a plain (nth v i). The
;; dense trie descent is inline too (a 1000-element vector is one level below
;; the root); only a relaxed (RRB) node makes a call. P and I are each
;; evaluated once.
(sa-define-sourced-syntax pvec-nth-in-range
  (syntax-rules ()
    ((_ p0 i0)
     (let* ((p p0) (i i0) (tail (pvec-tail p)) (tailoff (fx- (pvec-cnt p) (vector-length tail))))
       (if (fx>=? i tailoff)
           (vector-ref tail (fx- i tailoff))
           (let descend ((node (pvec-root p)) (level (pvec-shift p)))
             (cond ((fx=? level 0) (vector-ref node (fxand i 31)))
                   ((vector? node) (descend (vector-ref node (fxand (fxsra i level) 31)) (fx- level 5)))
                   (else (pv-trie-ref-from node level i)))))))))
;; pvec-nth-in-range for an index the source spells as a constant, which is nearly
;; always destructuring: the tail read is still inline, and it is the whole of a
;; vector of 32 or fewer, but the trie descent is a call. A fn that takes a
;; vector apart has one of these per name, and the descent, never taken, was most
;; of what Chez compiled for it (malli.impl.util/-every-pred). P and I are each
;; evaluated once.
(sa-define-sourced-syntax pvec-nth-const/i
  (syntax-rules ()
    ((_ p0 i0)
     (let* ((p p0) (i i0) (tail (pvec-tail p)) (tailoff (fx- (pvec-cnt p) (vector-length tail))))
       (if (fx>=? i tailoff)
           (vector-ref tail (fx- i tailoff))
           (pv-trie-ref-from (pvec-root p) (pvec-shift p) i))))))
;; (pvec-ref-or p i miss): the element at I when I is a fixnum inside P's range,
;; else MISS, evaluated only then. The in-range read every hot vector path opens
;; with, so the fast case is one inline test and the slow case keeps each
;; caller's own semantics (a throw, a default, a coercion).
(define-syntax pvec-ref-or
  (syntax-rules ()
    ((_ p0 i0 miss)
     (let ((p p0) (i i0))
       (if (and (fixnum? i) (fx>=? i 0) (fx<? i (pvec-cnt p)))
           (pvec-nth-in-range p i)
           miss)))))
(define (pvec-nth! p i)
  (pvec-ref-or p i
    (let ((i (->idx i)))
      (if (and (fixnum? i) (fx>=? i 0) (fx<? i (pvec-cnt p)))
          (pvec-nth-in-range p i)
          (begin
            (index-int-check! i)
            (jolt-throw (jolt-host-throwable "java.lang.IndexOutOfBoundsException" jolt-nil)))))))
(define (pvec-nth-d p i d)
  (let ((i (->idx i)))
    (if (and (fixnum? i) (fx>=? i 0) (fx<? i (pvec-cnt p)))
        (pvec-nth-in-range p i)
        d)))
;; get over a vector (APersistentVector.valAt): an in-range fixnum is the
;; common key and reads directly; anything else goes through intValue.
(define (pvec-get p k d)
  (if (and (fixnum? k) (fx>=? k 0) (fx<? k (pvec-cnt p)))
      (pvec-nth-in-range p k)
      (let ((j (vec-key-index k)))
        (if (and j (fx>=? j 0) (fx<? j (pvec-cnt p))) (pvec-nth-in-range p j) d))))
;; A vector called as a fn, assoc'd, or assoc!'d takes an integer key by
;; intValue and refuses any other (APersistentVector.invoke / assoc).
(define (pvec-key-index! k)
  (or (vec-key-index k) (throw-jvm 'IllegalArgumentException "Key must be integer")))
;; ([:a :b] k) with a literal vector in call position (backend :coll kind)
(define (jolt-vec-invoke1 v k) (pvec-nth! v (pvec-key-index! k)))
;; nth's notFound arity over a vector: RT.intCast refuses the index first.
(define (pvec-nth-cast-d p i d)
  (let ((i (->idx i)))
    (if (and (fixnum? i) (fx>=? i 0) (fx<? i (pvec-cnt p)))
        (pvec-nth-in-range p i)
        (begin (index-int-check! i) d))))

;; new-path: wrap a node in single-child nodes up `level` bits.
(define (pv-new-path level node)
  (if (fx=? level 0) node (vector (pv-new-path (fx- level pv-bits) node))))
;; push a full tail chunk into the trie under `parent` at `level`.
(define (pv-push-tail cnt level parent tail-node)
  (let ((subidx (fxand (fxsra (fx- cnt 1) level) pv-mask)))
    (if (fx=? level pv-bits)
        (vec-set-or-snoc parent subidx tail-node)
        (let ((child (and (fx<? subidx (vector-length parent)) (vector-ref parent subidx))))
          (vec-set-or-snoc parent subidx
            (if child (pv-push-tail cnt (fx- level pv-bits) child tail-node)
                      (pv-new-path (fx- level pv-bits) tail-node)))))))
(define (pvec-conj p x)
  (let ((cnt (pvec-cnt p)) (shift (pvec-shift p)))
    (cond
      ((fx<? (vector-length (pvec-tail p)) pv-width)
       ;; room in the tail (classic and RRB alike)
       (mk-pvec (fx+ cnt 1) shift (pvec-root p) (vec-snoc (pvec-tail p) x) (pv-derived-ent p)))
      ((rrbnode? (pvec-root p))
       ;; tail full under a relaxed root: push it down the rightmost spine
       (let* ((tail-node (pvec-tail p))
              (pushed (rrb-push-leaf (pvec-root p) shift tail-node)))
         (if pushed
             ;; rrb-mk-node gives back a plain vector when the children's
             ;; offsets line up, though its last child may still be relaxed
             ;; (a slice one past a trie boundary): a plain root promises a
             ;; classic trie, so the root stays relaxed
             (mk-pvec (fx+ cnt 1) shift (rrb-force-relaxed pushed shift) (vector x) (pv-derived-ent p))
             (let ((trie-cnt (fx- cnt pv-width)))   ; count already in the trie
               (mk-pvec (fx+ cnt 1) (fx+ shift pv-bits)
                        (make-rrbnode (vector trie-cnt cnt)
                                      (vector (pvec-root p) (pv-new-path shift tail-node)))
                        (vector x) (pv-derived-ent p))))))
      (else
       ;; tail full: push it into the classic trie, start a fresh tail
       (let ((tail-node (pvec-tail p)))
         (if (fx>? (fxsra cnt pv-bits) (fxsll 1 shift))
             ;; root overflow: grow the trie a level
             (mk-pvec (fx+ cnt 1) (fx+ shift pv-bits)
                      (vector (pvec-root p) (pv-new-path shift tail-node))
                      (vector x) (pv-derived-ent p))
             (mk-pvec (fx+ cnt 1) shift
                      (pv-push-tail cnt shift (pvec-root p) tail-node)
                      (vector x) (pv-derived-ent p))))))))

(define (pv-assoc-trie level node i x)
  (cond
    ((fx=? level 0) (vec-set node (fxand i pv-mask) x))
    ((rrbnode? node)
     (let* ((i (fxand i (fx- (fxsll 1 (fx+ level pv-bits)) 1)))   ; see pv-leaf-for
            (sizes (rrbnode-sizes node))
            (k (rrb-find-child sizes i))
            (sub (if (fx=? k 0) i (fx- i (vector-ref sizes (fx- k 1)))))
            (children (rrbnode-children node)))
       (make-rrbnode sizes
                     (vec-set children k
                              (pv-assoc-trie (fx- level pv-bits) (vector-ref children k) sub x)))))
    (else
     (let ((subidx (fxand (fxsra i level) pv-mask)))
       (vec-set node subidx (pv-assoc-trie (fx- level pv-bits) (vector-ref node subidx) i x))))))
(define (pvec-assoc p i x)            ; i in [0,count]; =count appends
  (let ((i (->idx i)) (cnt (pvec-cnt p)))
    (cond
      ((fx=? i cnt) (pvec-conj p x))
      ((and (fx>=? i 0) (fx<? i cnt))
       (let ((tailoff (pv-tailoff-of p)))
         (if (fx>=? i tailoff)
             (mk-pvec cnt (pvec-shift p) (pvec-root p)
                      (vec-set (pvec-tail p) (fx- i tailoff) x) (pv-derived-ent p))
             (mk-pvec cnt (pvec-shift p)
                      (pv-assoc-trie (pvec-shift p) (pvec-root p) i x) (pvec-tail p) (pv-derived-ent p)))))
      (else (jolt-throw (jolt-host-throwable "java.lang.IndexOutOfBoundsException" jolt-nil))))))
(define (pvec-peek p)
  (let ((n (pvec-cnt p)))
    (if (fx=? n 0) jolt-nil (pvec-nth-in-range p (fx- n 1)))))
;; pop the last trie chunk back into the tail; #f means the subtree emptied.
(define (pv-pop-tail cnt level node)
  (let ((subidx (fxand (fxsra (fx- cnt 2) level) pv-mask)))
    (cond
      ((fx>? level pv-bits)
       (let ((newchild (pv-pop-tail cnt (fx- level pv-bits) (vector-ref node subidx))))
         (cond ((and (not newchild) (fx=? subidx 0)) #f)
               (newchild (vec-set node subidx newchild))
               (else (vec-take node subidx)))))
      ((fx=? subidx 0) #f)
      (else (vec-take node subidx)))))
(define (pvec-pop p)
  (let ((cnt (pvec-cnt p)) (shift (pvec-shift p)))
    (cond
      ((fx=? cnt 0) (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException" "Can't pop empty vector")))
      ((fx=? cnt 1) empty-pvec)
      ((fx>? (vector-length (pvec-tail p)) 1)
       (mk-pvec (fx- cnt 1) shift (pvec-root p) (vec-drop-last (pvec-tail p)) (pv-derived-ent p)))
      ((rrbnode? (pvec-root p))
       ;; relaxed trie: pop is a slice — O(log n) via the take machinery —
       ;; built with the kind the popped vector carries
       (pvec-slice/ent p 0 (fx- cnt 1) (pv-derived-ent p)))
      (else
       (let* ((new-tail (pv-chunk-for p (fx- cnt 2)))
              (popped (pv-pop-tail cnt shift (pvec-root p)))
              (new-root (or popped pv-empty-node)))
         (if (and (fx>? shift pv-bits) (fx<? (vector-length new-root) 2))
             (mk-pvec (fx- cnt 1) (fx- shift pv-bits)
                      (if (fx=? 0 (vector-length new-root)) pv-empty-node (vector-ref new-root 0))
                      new-tail (pv-derived-ent p))
             (mk-pvec (fx- cnt 1) shift new-root new-tail (pv-derived-ent p))))))))

(define empty-pvec (mk-pvec 0 pv-bits pv-empty-node (vector) #f))
;; build a trie pvec from a flat Scheme vector (the public constructor).
;;
;; Past the tail the trie is assembled BOTTOM-UP: the leaves are 32-element
;; copies straight out of the source, each branch level groups the level below
;; by 32, and the last 1..32 elements are the tail. That is exactly the shape
;; conj would have produced one element at a time (dense-prefix branches, a
;; partial last child at every level, the root growing a level per 32 children)
;; — the transient gate pins the two equal at every boundary — but conj copied
;; the tail on every element, so a 26k-element build allocated 5.5 MB for
;; 210 KB of leaves and took 1 ms; this is ~12 bytes per element. vec, (apply
;; vector …), mapv, into [] (persistent! hands its buffer here) and
;; jolt-vector with many arguments all end in this call.
;; The branches over a vector of full leaves -> (values root shift).
(define (pv-build-branches leaves)
  (let loop ((nodes leaves) (shift pv-bits))
    (if (fx<=? (vector-length nodes) pv-width)
        (values nodes shift)
        (let* ((m (vector-length nodes))
               (k (fxsra (fx+ m pv-mask) pv-bits))
               (parents (make-vector k)))
          (do ((j 0 (fx+ j 1))) ((fx=? j k))
            (vector-set! parents j
              (vec-copy-range nodes (fxsll j pv-bits) (fxmin m (fxsll (fx+ j 1) pv-bits)))))
          (loop parents (fx+ shift pv-bits))))))
(define (pv-build-trie v n)          ; n > pv-width -> (values root shift tail)
  (let* ((tail-len (fx+ 1 (fxand (fx- n 1) pv-mask)))
         (trie-n (fx- n tail-len))
         (tail (vec-copy-range v trie-n n))
         (nleaves (fxsra trie-n pv-bits))
         (leaves (make-vector nleaves)))
    (do ((i 0 (fx+ i 1))) ((fx=? i nleaves))
      (vector-set! leaves i (vec-copy-range v (fxsll i pv-bits) (fxsll (fx+ i 1) pv-bits))))
    (let-values (((root shift) (pv-build-branches leaves)))
      (values root shift tail))))
(define make-pvec
  (case-lambda
    ((v) (make-pvec v #f))
    ((v ent)
     (let ((n (vector-length v)))
       (if (fx<=? n pv-width)
           (mk-pvec n pv-bits pv-empty-node v ent)   ; fits in the tail
           (let-values (((root shift tail) (pv-build-trie v n)))
             (mk-pvec n shift root tail ent)))))))
;; materialize the trie back to a flat Scheme vector (compatibility for callers
;; that read the backing array — all one-shot conversions, not hot loops).
(define (pvec-v p)
  (let ((cnt (pvec-cnt p)))
    (cond
      ((fx=? cnt 0) '#())
      ((fx=? cnt (vector-length (pvec-tail p)))
       (sa-vector-copy (pvec-tail p)))
      (else
       (let ((out (make-vector cnt)))
         (let loop ((i 0))
           (if (fx<? i cnt)
               (let-values (((chunk off) (pv-leaf-for p i)))
                 (let ((run (fxmin (fx- (vector-length chunk) off) (fx- cnt i))))
                   (let cloop ((j 0))
                     (if (fx<? j run)
                         (begin (vector-set! out (fx+ i j) (vector-ref chunk (fx+ off j))) (cloop (fx+ j 1)))
                         (loop (fx+ i run))))))
               out)))))))
;; The small arities build the backing vector directly: a vector literal with a
;; non-constant element ([k v], [x y z]) compiles to a call here, and the
;; variadic form paid a rest list, its length and a copy out of it for each one.
;; No elements is the one shared empty vector, as the JVM's PersistentVector.EMPTY
;; is: the literal [] compiles to (jolt-vector), so (identical? [] []) and
;; (identical? [] (pop [1])) hold, as they already do for {}, #{} and ().
(define jolt-vector
  (case-lambda
    (() empty-pvec)
    ((a) (mk-pvec 1 pv-bits pv-empty-node (vector a) #f))
    ((a b) (mk-pvec 2 pv-bits pv-empty-node (vector a b) #f))
    ((a b c) (mk-pvec 3 pv-bits pv-empty-node (vector a b c) #f))
    ((a b c d) (mk-pvec 4 pv-bits pv-empty-node (vector a b c d) #f))
    (xs (make-pvec (list->vector xs)))))
(define (list->jolt-vector xs) (if (null? xs) empty-pvec (make-pvec (list->vector xs))))
(define (make-map-entry k v) (make-pvec (vector k v) #t))
(define (jolt-map-entry? x) (and (pvec? x) (eq? (pvec-ent x) #t)))
;; A HOST java.util.Map$Entry (a TreeMap$Entry, an AbstractMap$SimpleImmutableEntry)
;; as (key . value), or #f for anything else. jolt-map-entry? above stays the
;; clojure.lang.MapEntry question; this one is what nth, conj onto a map and
;; clojure.core/map-entry? also accept, as RT.nth and APersistentMap.cons accept
;; any Map.Entry. A deftype, reify or proxy of Map$Entry is one too, and is asked by
;; its own getKey and getValue, so jolt-host-entry? and jolt-host-entry-ref (0 the key,
;; 1 the value) are for a caller that wants less than both. The java layer
;; (java/jutil-colls.ss) set!s the three.
(define jolt-host-entry (lambda (x) #f))
(define jolt-host-entry? (lambda (x) #f))
(define jolt-host-entry-ref (lambda (x i) jolt-nil))
;; Any Map.Entry, a persistent map's included, as (key . value), or #f.
(define (map-entry-kv x)
  (if (jolt-map-entry? x)
      (cons (pvec-nth-d x 0 jolt-nil) (pvec-nth-d x 1 jolt-nil))
      (jolt-host-entry x)))
(define (jolt-subvec-view? x) (and (pvec? x) (eq? (pvec-ent x) (quote subvec))))

;; ============================================================================
;; RRB concat / slice — O(log n) pvec-catvec and pvec-slice
;;
;; The concat/rebalance plan, size-table search, and take/drop node surgery are
;; ported from Racket's treelist (racket/collects/racket/treelist.rkt),
;; Copyright (c) PLT Design Inc. and contributors, used under the MIT License
;; (licenses/MIT-racket.txt), adapted to this file's node shapes: leaves are element chunks,
;; regular branches are Scheme vectors, relaxed branches are rrbnode records,
;; and the vector keeps Clojure's tail (treelist has none; the tail seam
;; follows clojure/core.rrb-vector, with L'orange's RRB thesis arbitrating).
;; Levels are in SHIFT BITS like the rest of this file: leaves at 0, a node's
;; children one pv-bits step down.
;; ============================================================================

;; children of a slot, viewing a leaf as a chunk of "children" (its elements)
(define (rrb-slot-children n) (if (rrbnode? n) (rrbnode-children n) n))
(define (rrb-nslots n) (vector-length (rrb-slot-children n)))
(define (rrb-first-child n) (vector-ref (rrb-slot-children n) 0))
(define (rrb-last-child n)
  (let ((cs (rrb-slot-children n))) (vector-ref cs (fx- (vector-length cs) 1))))

(define (vec-append a b)
  (let* ((na (vector-length a)) (nb (vector-length b)) (out (make-vector (fx+ na nb))))
    (let loop ((i 0)) (when (fx<? i na) (vector-set! out i (vector-ref a i)) (loop (fx+ i 1))))
    (let loop ((i 0)) (when (fx<? i nb) (vector-set! out (fx+ na i) (vector-ref b i)) (loop (fx+ i 1))))
    out))
(define (vec-drop-first v) (vec-copy-range v 1 (vector-length v)))

;; elements in a subtree
(define (rrb-subtree-count node level)
  (cond
    ((fx=? level 0) (vector-length node))
    ((rrbnode? node)
     (let ((sizes (rrbnode-sizes node))) (vector-ref sizes (fx- (vector-length sizes) 1))))
    (else
     ;; leftwise dense: all but the last child are full for their level
     (fx+ (fxsll (fx- (vector-length node) 1) level)
          (rrb-subtree-count (rrb-last-child node) (fx- level pv-bits))))))

;; build a branch at `level` from a children vector: leftwise-dense children
;; stay a plain radix-addressed vector, anything else gets a size table.
(define (rrb-mk-node children level)
  (if (fx=? level 0)
      children
      (let* ((n (vector-length children))
             (sizes (make-vector n))
             (mask (fx- (fxsll 1 level) 1)))
        (let loop ((i 0) (sum 0) (dense? #t))
          (if (fx<? i n)
              (let ((new-sum (fx+ sum (rrb-subtree-count (vector-ref children i) (fx- level pv-bits)))))
                (vector-set! sizes i new-sum)
                (loop (fx+ i 1) new-sum (and dense? (fx=? 0 (fxand sum mask)))))
              (if dense? children (make-rrbnode sizes children)))))))

;; push a full 32-wide tail leaf down the rightmost spine of a relaxed trie;
;; #f when every node on the spine is full (caller grows the root).
(define (rrb-push-leaf node level leaf)
  (cond
    ((fx=? level pv-bits)
     (if (fx<? (rrb-nslots node) pv-width)
         (rrb-mk-node (vec-snoc (rrb-slot-children node) leaf) level)
         #f))
    (else
     (let* ((cs (rrb-slot-children node)) (n (vector-length cs))
            (pushed (and (fx>? n 0)
                         (rrb-push-leaf (vector-ref cs (fx- n 1)) (fx- level pv-bits) leaf))))
       (cond
         (pushed (rrb-mk-node (vec-set cs (fx- n 1) pushed) level))
         ((fx<? n pv-width)
          (rrb-mk-node (vec-snoc cs (pv-new-path (fx- level pv-bits) leaf)) level))
         (else #f))))))

;; --- concat ------------------------------------------------------------------
(define (rrb-merge-nodes left center-slots right)
  (vec-append (if left (vec-drop-last (rrb-slot-children left)) (vector))
              (vec-append center-slots
                          (if right (vec-drop-first (rrb-slot-children right)) (vector)))))

;; redistribution plan over slots that temporarily exceed 32 children:
;; #f when already within ceil(count/32)+2 slots (the RRB search-step bound).
(define (rrb-concat-plan slots)
  (let* ((n (vector-length slots))
         (plan (make-vector n))
         (child-count (let loop ((i 0) (c 0))
                        (if (fx<? i n)
                            (let ((sz (rrb-nslots (vector-ref slots i))))
                              (vector-set! plan i sz)
                              (loop (fx+ i 1) (fx+ c sz)))
                            c)))
         (optimal (fxquotient (fx+ child-count pv-width -1) pv-width))
         (target (fx+ optimal 2)))
    (if (fx>=? target n) #f (rrb-distribute plan target n))))

(define (rrb-distribute plan target count)
  (let loop ((count count) (node-idx 0))
    (if (fx>=? target count)
        (vec-take plan count)
        (let* ((init-i (let short ((i node-idx))
                         (if (fx<? (vector-ref plan i) (fx- pv-width 1)) i (short (fx+ i 1)))))
               (i (let dist ((i init-i) (r (vector-ref plan init-i)))
                    (if (fx=? r 0)
                        i
                        (let ((min-size (fxmin (fx+ r (vector-ref plan (fx+ i 1))) pv-width)))
                          (vector-set! plan i min-size)
                          (dist (fx+ i 1)
                                (fx- (fx+ r (vector-ref plan (fx+ i 1))) min-size)))))))
          ;; one slot was absorbed: close the gap
          (let move ((j i))
            (when (fx<? j (fx- count 1))
              (vector-set! plan j (vector-ref plan (fx+ j 1))) (move (fx+ j 1))))
          (loop (fx- count 1) (fxmax 0 (fx- i 1)))))))

(define (rrb-exec-plan slots plan sl)     ; sl = the slots' own level
  (if (not plan)
      slots
      (let* ((ns (vector-length slots))
             (flat-size (let loop ((i 0) (s 0))
                          (if (fx<? i ns) (loop (fx+ i 1) (fx+ s (rrb-nslots (vector-ref slots i)))) s)))
             (flat (make-vector flat-size)))
        (let fill ((i 0) (k 0))
          (when (fx<? i ns)
            (let* ((cs (rrb-slot-children (vector-ref slots i))) (n (vector-length cs)))
              (let cp ((j 0)) (when (fx<? j n) (vector-set! flat (fx+ k j) (vector-ref cs j)) (cp (fx+ j 1))))
              (fill (fx+ i 1) (fx+ k n)))))
        (let* ((np (vector-length plan)) (out (make-vector np)))
          (let build ((i 0) (sum 0))
            (if (fx<? i np)
                (let ((w (vector-ref plan i)))
                  (vector-set! out i (rrb-mk-node (vec-copy-range flat sum (fx+ sum w)) sl))
                  (build (fx+ i 1) (fx+ sum w)))
                out))))))

;; merge `left`'s children (but its last), `center`'s, and `right`'s (but its
;; first) into <=32-slot nodes; -> (values node level), growing a level when
;; the redistributed slots still exceed one node.
(define (rrb-rebalance left center right level level-c)
  (let* ((sl (fx- level pv-bits))
         (center-slots (if (fx<? level-c level) (vector center) (rrb-slot-children center)))
         (all-slots (rrb-merge-nodes left center-slots right))
         (plan (rrb-concat-plan all-slots))
         (slots (rrb-exec-plan all-slots plan sl)))
    (if (fx<=? (vector-length slots) pv-width)
        (values (rrb-mk-node slots level) level)
        (let ((nl (vec-take slots pv-width))
              (nr (vec-copy-range slots pv-width (vector-length slots))))
          (values (rrb-mk-node (vector (rrb-mk-node nl level) (rrb-mk-node nr level))
                               (fx+ level pv-bits))
                  (fx+ level pv-bits))))))

;; concatenate two subtrees; -> (values node level)
(define (rrb-concat-subtree left ls right rs)
  (cond
    ((fx>? ls rs)
     (let-values (((mid ml) (rrb-concat-subtree (rrb-last-child left) (fx- ls pv-bits) right rs)))
       (rrb-rebalance left mid #f ls ml)))
    ((fx<? ls rs)
     (let-values (((mid ml) (rrb-concat-subtree left ls (rrb-first-child right) (fx- rs pv-bits))))
       (rrb-rebalance #f mid right rs ml)))
    ((fx=? ls 0)
     (if (fx<=? (fx+ (vector-length left) (vector-length right)) pv-width)
         (values (vec-append left right) 0)
         (values (rrb-mk-node (vector left right) pv-bits) pv-bits)))
    (else
     (let-values (((mid ml) (rrb-concat-subtree (rrb-last-child left) (fx- ls pv-bits)
                                                (rrb-first-child right) (fx- rs pv-bits))))
       (rrb-rebalance left mid right ls ml)))))

;; --- take / drop -------------------------------------------------------------
;; keep elements [0, i] of the subtree (i relative, inclusive)
(define (rrb-take-node node level i)
  (cond
    ((fx=? level 0) (vec-take node (fx+ (fxand i pv-mask) 1)))
    ((rrbnode? node)
     (let* ((i (fxand i (fx- (fxsll 1 (fx+ level pv-bits)) 1)))   ; see pv-leaf-for
            (sizes (rrbnode-sizes node))
            (k (rrb-find-child sizes i))
            (sub (if (fx=? k 0) i (fx- i (vector-ref sizes (fx- k 1)))))
            (children (rrbnode-children node))
            (new-child (rrb-take-node (vector-ref children k) (fx- level pv-bits) sub))
            (new-children (vec-take children (fx+ k 1))))
       (vector-set! new-children k new-child)
       (if (fx=? (vector-length new-children) 1)
           new-children                       ; a single child radix-addresses as slot 0
           (let ((new-sizes (vec-take sizes (fx+ k 1))))
             (vector-set! new-sizes k (fx+ i 1))
             (make-rrbnode new-sizes new-children)))))
    (else
     (let* ((k (fxand (fxsra i level) pv-mask))
            (new-child (rrb-take-node (vector-ref node k) (fx- level pv-bits) i))
            (new-children (vec-take node (fx+ k 1))))
       (vector-set! new-children k new-child)
       new-children))))                       ; prefix children untouched => stays leftwise dense

;; drop the first i elements of the subtree (i relative)
(define (rrb-drop-node node level i)
  (cond
    ((fx=? level 0) (vec-copy-range node (fxand i pv-mask) (vector-length node)))
    ((rrbnode? node)
     (let* ((i (fxand i (fx- (fxsll 1 (fx+ level pv-bits)) 1)))   ; see pv-leaf-for
            (sizes (rrbnode-sizes node))
            (k (rrb-find-child sizes i))
            (sub (if (fx=? k 0) i (fx- i (vector-ref sizes (fx- k 1)))))
            (children (rrbnode-children node))
            (new-child (rrb-drop-node (vector-ref children k) (fx- level pv-bits) sub))
            (new-children (vec-copy-range children k (vector-length children))))
       (vector-set! new-children 0 new-child)
       (if (fx=? (vector-length new-children) 1)
           new-children
           (let* ((old-len (vector-length sizes))
                  (new-len (fx- old-len k))
                  (new-sizes (make-vector new-len)))
             (let loop ((j 0))
               (when (fx<? j new-len)
                 (vector-set! new-sizes j (fx- (vector-ref sizes (fx+ k j)) i))
                 (loop (fx+ j 1))))
             (make-rrbnode new-sizes new-children)))))
    (else
     (let* ((k (fxand (fxsra i level) pv-mask))
            (new-child (rrb-drop-node (vector-ref node k) (fx- level pv-bits) i))
            (new-children (vec-copy-range node k (vector-length node)))
            (new-len (vector-length new-children)))
       (vector-set! new-children 0 new-child)
       (if (fx=? new-len 1)
           new-children
           (let ((size0 (rrb-subtree-count new-child (fx- level pv-bits)))
                 (step (fxsll 1 level)))
             (if (fx=? size0 step)
                 new-children                 ; dropped whole subtrees: still leftwise dense
                 (let ((new-sizes (make-vector new-len)))
                   (let loop ((j 0))
                     (when (fx<? j (fx- new-len 1))
                       (vector-set! new-sizes j (fx+ size0 (fx* j step)))
                       (loop (fx+ j 1))))
                   (vector-set! new-sizes (fx- new-len 1)
                                (fx+ size0 (fx* (fx- new-len 2) step)
                                     (rrb-subtree-count (vector-ref new-children (fx- new-len 1))
                                                        (fx- level pv-bits))))
                   (make-rrbnode new-sizes new-children)))))))))

;; collapse single-child levels; -> (values node level)
(define (rrb-squash node level)
  (if (and (fx>? level 0) (fx=? (rrb-nslots node) 1))
      (rrb-squash (rrb-first-child node) (fx- level pv-bits))
      (values node level)))

;; --- pvec boundary -----------------------------------------------------------
;; the whole vector (tail folded in) as one subtree; -> (values root level)
(define (pvec->rrb-tree p)
  (let ((tail (pvec-tail p)) (tailoff (pv-tailoff-of p)))
    (cond
      ((fx=? tailoff 0) (values tail 0))
      ((fx=? (vector-length tail) 0) (values (pvec-root p) (pvec-shift p)))
      (else (rrb-concat-subtree (pvec-root p) (pvec-shift p) tail 0)))))

;; is this subtree a full classic trie (32-aligned count, plain rightmost
;; spine)? Plain multi-child nodes are leftwise dense by construction, so a
;; plain spine + aligned total means every leaf is full and radix-addressed.
(define (rrb-classic-tree? node level cnt)
  (and (fx=? 0 (fxand cnt pv-mask))
       (let spine ((n node) (l level))
         (cond ((fx=? l 0) #t)
               ((rrbnode? n) #f)
               (else (spine (rrb-last-child n) (fx- l pv-bits)))))))

;; classic emission: pull the rightmost leaf back out as the tail so every
;; classic invariant (tail 1..32, aligned tailoff, full leaves) holds.
(define (rrb-tree->classic-pvec root level cnt)
  (let* ((new-tail (let last ((n root) (l level))
                     (if (fx=? l 0) n (last (rrb-last-child n) (fx- l pv-bits)))))
         (popped (pv-pop-tail cnt level root))
         (new-root (or popped pv-empty-node)))
    (if (and (fx>? level pv-bits) (fx<? (vector-length new-root) 2))
        (mk-pvec cnt (fx- level pv-bits)
                 (if (fx=? 0 (vector-length new-root)) pv-empty-node (vector-ref new-root 0))
                 new-tail #f)
        (mk-pvec cnt level new-root new-tail #f))))

;; force a size table onto a plain (leftwise-dense) root: a plain-rooted pvec
;; promises the FULL classic invariants, which a partial last leaf breaks.
(define (rrb-force-relaxed root level)
  (if (rrbnode? root)
      root
      (let* ((n (vector-length root)) (sizes (make-vector n)))
        (let loop ((i 0) (sum 0))
          (if (fx<? i n)
              (let ((s (fx+ sum (rrb-subtree-count (vector-ref root i) (fx- level pv-bits)))))
                (vector-set! sizes i s) (loop (fx+ i 1) s))
              (make-rrbnode sizes root))))))

(define (rrb-tree->pvec root level cnt)
  (cond
    ((fx=? cnt 0) empty-pvec)
    ((fx=? level 0) (mk-pvec cnt pv-bits pv-empty-node root #f))   ; bare leaf: tail-only
    ((rrb-classic-tree? root level cnt) (rrb-tree->classic-pvec root level cnt))
    (else (mk-pvec cnt level (rrb-force-relaxed root level) (vector) #f))))

;; --- public entry points -----------------------------------------------------
(define (pvec-copy-into! out at p)
  (let ((cnt (pvec-cnt p)))
    (let loop ((i 0))
      (when (fx<? i cnt)
        (let-values (((chunk off) (pv-leaf-for p i)))
          (let ((run (fxmin (fx- (vector-length chunk) off) (fx- cnt i))))
            (sa-vector-copy-range! out (fx+ at i) chunk off (fx+ off run))
            (loop (fx+ i run))))))))

;; O(log n) structural concatenation
(define (pvec-catvec a b)
  (let ((ca (pvec-cnt a)) (cb (pvec-cnt b)))
    (cond
      ((fx=? ca 0) b)
      ((fx=? cb 0) a)
      ((fx<=? (fx+ ca cb) pv-width)
       (let ((out (make-vector (fx+ ca cb))))
         (pvec-copy-into! out 0 a)
         (pvec-copy-into! out ca b)
         (mk-pvec (fx+ ca cb) pv-bits pv-empty-node out #f)))
      (else
       (let*-values (((ra la) (pvec->rrb-tree a))
                     ((rb lb) (pvec->rrb-tree b))
                     ((root level) (rrb-concat-subtree ra la rb lb)))
         (rrb-tree->pvec root level (fx+ ca cb)))))))

;; O(log n) structural slice [start, end), unstamped: a plain vector, the
;; kind pop and the rrb-vector overlay want. pvec-slice/ent, after jolt-pop
;; further down, builds the slice with a given kind. It sits there rather than
;; here because the release build compiles everything as one file and code
;; added here, ahead of jolt-count, moved the fastpathratio hashset-count row
;; over its ceiling.
(define (pvec-slice p start end) (pvec-slice/ent p start end #f))

;; ============================================================================
;; bitmap HAMT — keys hashed by jolt-hash, leaves compared by jolt=
;; ============================================================================
;; A node has two bitmaps over its 32 hash fragments, never sharing a bit:
;; `dmap` marks the fragments holding an entry, `nmap` those holding a branch
;; (an hnode, or an hcoll collision bucket). The array holds the entries first,
;; key and value in two slots each in fragment order, then the branches, one
;; slot each, in fragment order from the END back:
;;
;;   #(k0 v0 k1 v1 ... kd-1 vd-1  bn-1 ... b1 b0)      d = |dmap|, n = |nmap|
;;
;; so an entry's key slot is 2 x (entries below it) and a branch's slot is
;; len - 1 - (branches below it): one popcount either way, where branches
;; stored forward would need the entry count too on every level of a lookup.
;;
;; The storage is CHAMP's (Steindorfer & Vinju); the ORDER is not. A walk visits
;; the fragments ascending over both bitmaps, an entry or a branch's entries in
;; place of each, which is the reference's BitmapIndexedNode order and so the
;; JVM's iteration order. The bitmaps say which region a fragment is in, so
;; nothing reads a slot to learn its kind; an entry costs two slots and no
;; object (chez-hnode-v1 held a (key . value) pair per slot); a branch costs one
;; slot, so the dense upper nodes of a big map copy no more than they did
;; before. A bucket holds its entries as an alist in insertion order, which is
;; also its iteration order (HashCollisionNode's array order).
;;
;; chez-hnode-v1 tries in an old image restore through state-image.ss hnode-v1->hnode.
(define-record-type hnode (fields dmap nmap arr) (nongenerative chez-hnode-v2) (sealed #t))
(define-record-type hcoll (fields hash alist) (nongenerative chez-hcoll-v1))
(define empty-hnode (make-hnode 0 0 (vector)))
(define hmask #xFFFFFFFF)                ; 32-bit unsigned hash window (JVM int range)
(define max-shift 30)                     ; 7 levels × 5 bits = 35 > 32; last level shift 30

;; A hash and a node bitmap each span all 32 bits, so on a 32-bit Chez (tpb32l)
;; they are bignums, not fixnums — see hasheq.ss's define-width-op for the width
;; invariant and why the arm is chosen at expand time. These are the SAFE fx
;; forms on the wide path, as they have always been: the bitmap arithmetic is
;; not the measured inner chain the hash engine's #3% forms were tuned for, and
;; a checked op here fails loudly rather than corrupting a node.
(define-width-op hamt=?       fx=?        =)
(define-width-op hamt-sub     fx-         -)
(define-width-op hamt-and     fxand       bitwise-and)
(define-width-op hamt-ior     fxior       bitwise-ior)
(define-width-op hamt-not     fxnot       bitwise-not)
(define-width-op hamt-sll     fxsll       bitwise-arithmetic-shift-left)
(define-width-op hamt-sra     fxsra       bitwise-arithmetic-shift-right)
(define-width-op hamt-popcount fxbit-count bitwise-bit-count)

;; The runtime fixnum? test stays, on both arms: an extension type can return a
;; bignum here via equal-hash whatever the machine's width is, and that case has
;; to reach bitwise-and even on a 64-bit build. hamt-and covers the other half —
;; on a 32-bit machine an ORDINARY int hash is a bignum too, so the test is not
;; the only thing keeping fxand off a non-fixnum there.
(define (key-hash k)
  (cond
    ((fixnum? k) (murmur3-hash-fixnum-u32 k))
    ((keyword-t? k) (hamt-and (keyword-t-khash k) hmask))
    ((string? k) (hamt-and (string-hasheq k) hmask))
    ((char? k) (char->integer k))  ; Character.hashCode, also in hash-fast-probes
    ((pvec? k) (hamt-and (pvec-hasheq-cached k) hmask))
    ((pmap? k) (hamt-and (pmap-hasheq-cached k) hmask))
    (else
     (let ((h (jolt-hasheq k)))
       (if (fixnum? h) (hamt-and h hmask) (bitwise-and h hmask))))))
;; Macros: every level of every lookup, insert and removal runs them, and as
;; procedures they were out-of-line calls a level -- most of a set lookup's cost
;; once the key is hashed (a cache-resident two-level lookup took 37 ns).
(define-syntax hamt-chunk
  (syntax-rules () ((_ h shift) (hamt-and (hamt-sra h shift) 31))))
(define-syntax hamt-bitpos
  (syntax-rules () ((_ h shift) (hamt-sll 1 (hamt-chunk h shift)))))
;; how many of map's bits lie below bit: an entry's or a branch's index
(define-syntax hamt-arr-index
  (syntax-rules () ((_ bm bit) (hamt-popcount (hamt-and bm (hamt-sub bit 1))))))
(define (chunk h shift) (hamt-chunk h shift))
;; slot of the branch for `bit` in a node array arr with branch map nm
(define-syntax hamt-branch-slot
  (syntax-rules () ((_ arr nm bit) (fx- (fx- (vector-length arr) 1) (hamt-arr-index nm bit)))))
;; In a node of 32 branches every chunk is present and there are no
;; entries. Branches are stored in reverse order, so no popcount is needed.
(define-syntax hamt-child-slot
  (syntax-rules ()
    ((_ arr nm bit h shift)
     (if (hamt=? nm hmask) (fx- 31 (hamt-chunk h shift)) (hamt-branch-slot arr nm bit)))))

;; the lowest set bit of a nonzero map
(define-syntax hamt-low-bit
  (syntax-rules () ((_ bits) (let ((b bits)) (hamt-and b (hamt-sub 0 b))))))
;; The walks' per-fragment steps, unchecked (capability-unchecked): their
;; operands are a node's own bitmaps and bits taken from them, so on the wide
;; path each is a fixnum by construction, and the narrow path is the generic op
;; as above. A walk takes the low bit of what is left, tests it against dmap and
;; clears it: three of these per entry, where the checked forms cost a walk a
;; quarter more than the v1 layout's pair test.
(define-width-op hamt-uand    sa-ufxand   bitwise-and)
(define-width-op hamt-uxor    sa-ufxxor   bitwise-xor)
(define-width-op hamt-usub    sa-ufx-     -)
(define-width-op hamt-u=?     sa-ufx=?    =)
(define-syntax hamt-ulow-bit
  (syntax-rules () ((_ bits) (let ((b bits)) (hamt-uand b (hamt-usub 0 b))))))
;; is `low` (one bit of the walk) an entry of the node with entry map dm?
(define-syntax hamt-uentry?
  (syntax-rules () ((_ dm low) (not (hamt-u=? 0 (hamt-uand dm low))))))

;; --- node array edits ----------------------------------------------------------
;; i is a slot index: an entry's key slot (2d) or a branch's slot. Each edit
;; allocates one result vector. A bulk append or slice copies into fresh
;; storage without a write barrier per slot. Move only the misaligned runs
;; with vec-move!, whose bounds come from the two node bitmaps.
(define-syntax vec-move!               ; out[at..] <- v[from, to), unchecked
  (syntax-rules ()
    ((_ out at v from to)
     (let ((o out) (src v) (e to) (d (fx- at from)))
       (let loop ((k from))
         (when (sa-ufx<? k e)
           (sa-uvector-set! o (sa-ufx+ k d) (sa-uvector-ref src k))
           (loop (sa-ufx+ k 1))))))))
(define (vec-insert2 v i k x)          ; copy of v with k, x spliced in at i
  ;; Copy the longer side at its final offset with the bulk append.
  ;; A zero-length source must not hand the shared padding back to us.
  (let ((n (vector-length v)))
    (if (fx=? n 0)
        (vector k x)
        (let* ((front? (fx<? (fx+ i i) n))
               (out (if front? (sa-vector-append vec-pad-2 v)
                               (sa-vector-append v vec-pad-2))))
          (if front?
              (vec-move! out 0 v 0 i)
              (vec-move! out (fx+ i 2) v i n))
          (sa-uvector-set! out i k)
          (sa-uvector-set! out (sa-ufx+ i 1) x)
          out))))
(define (vec-remove1 v j)              ; copy of v with slot j dropped
  (let* ((n (vector-length v)) (out (make-vector (fx- n 1))))
    (vec-move! out 0 v 0 j)
    (vec-move! out j v (fx+ j 1) n)
    out))
;; the entry at key slot i becomes the branch b, which lands just before
;; slot j of the ORIGINAL array (i < j): the pair leaves the entry region and b
;; joins the branch region
(define (vec-entry->branch v i j b)
  ;; The prefix stays at 0, the suffix moves left one. Bulk-copy the
  ;; longer of them. Only the middle needs a two-slot shift.
  (let* ((n (vector-length v)) (prefix? (fx>=? i (fx- n j)))
         (out (if prefix? (sa-subvector v 0 (fx- n 1)) (sa-subvector v 1 n))))
    (if prefix?
        (vec-move! out (fx- j 1) v j n)
        (vec-move! out 0 v 0 i))
    (vec-move! out i v (fx+ i 2) j)
    (sa-uvector-set! out (sa-ufx- j 2) b)
    out))
;; the branch at slot j becomes the entry k, x at key slot i (i < j)
(define (vec-branch->entry v j i k x)
  (let* ((n (vector-length v)) (out (make-vector (fx+ n 1))))
    (vec-move! out 0 v 0 i)
    (vector-set! out i k) (vector-set! out (fx+ i 1) x)
    (vec-move! out (fx+ i 2) v i j)
    (vec-move! out (fx+ j 2) v (fx+ j 1) n)
    out))

;; jolt= alist ops (for hash-collision buckets)
(define (assoc-by same? k al)
  (cond ((null? al) #f)
        ((same? (caar al) k) (car al))
        (else (assoc-by same? k (cdr al)))))
(define (assoc-jolt k al) (assoc-by jolt=2 k al))
;; Replacing a key's value KEEPS the key already stored, dropping the equal one
;; assoc was handed (JVM PersistentHashMap.assoc only clones the value slot). The
;; two are jolt=, but only the stored one carries the metadata that seq/keys/find
;; hand back.
(define (alist-replace entry v al)
  (if (eq? (car al) entry) (cons (cons (car entry) v) (cdr al))
      (cons (car al) (alist-replace entry v (cdr al)))))
(define (alist-remove entry al)
  (if (eq? (car al) entry) (cdr al)
      (cons (car al) (alist-remove entry (cdr al)))))
;; A bucket keeps nil FIRST. The JVM holds a nil key outside the trie and seqs it
;; ahead of everything, so the hash-0 bucket nil shares with 0, "" and 0.0 lists
;; it before them whatever order they arrived in; the others keep insertion order,
;; as HashCollisionNode appends.
(define (bucket-add al k v)
  (if (jolt-nil? k) (cons (cons k v) al) (append al (list (cons k v)))))
;; A transient removal, as HashCollisionNode.without(edit, ...) does it: the
;; bucket's last entry moves into the hole. Removing nil keeps the order, since the
;; JVM's transient only clears its hasNull flag; nil sits first, so the last entry
;; that moves is never nil.
(define (alist-remove-swap entry al)
  (if (jolt-nil? (car entry))
      (alist-remove entry al)
      (let ((last (list-ref al (fx- (length al) 1))))
        (if (eq? last entry)
            (alist-remove entry al)
            (let loop ((al al))
              (cond ((eq? (car al) entry) (cons last (loop (cdr al))))
                    ((null? (cdr al)) '())      ; the moved last entry
                    (else (cons (car al) (loop (cdr al))))))))))

;; Two entries that collided at the level above, as the branch that replaces
;; the old one: a node at `shift` (descending while their fragments agree), or a
;; bucket when the full hashes are equal / the hash is exhausted.
(define (split-leaf shift ek ev h k v)
  (split-hashed-leaves shift (key-hash ek) ek ev h k v))
(define (split-hashed-leaves shift eh ek ev h k v)
  (if (or (fx>? shift max-shift) (hamt=? eh h))
      (make-hcoll h (bucket-add (list (cons ek ev)) k v))
      (let ((ei (hamt-chunk eh shift)) (ni (hamt-chunk h shift)))
        (if (fx=? ei ni)
            (make-hnode 0 (hamt-sll 1 ei) (vector (split-hashed-leaves (fx+ shift 5) eh ek ev h k v)))
            (make-hnode (hamt-ior (hamt-sll 1 ei) (hamt-sll 1 ni)) 0
                        (if (fx<? ei ni) (vector ek ev k v) (vector k v ek ev)))))))

;; A key whose hash differs from a bucket's, landing on the bucket's slot: the
;; bucket moves down into a new node at `shift` beside the entry, as
;; HashCollisionNode.assoc nests itself in a BitmapIndexedNode. Appending the key
;; to the bucket instead still answered lookups (a bucket is scanned whole) but
;; put the key where no hash order does, and a later bucket edit compares the
;; bucket's hash. Two different 32-bit hashes part by shift 30, so this ends.
(define (nest-bucket shift b h k v)
  (let ((bi (hamt-chunk (hcoll-hash b) shift)) (ni (hamt-chunk h shift)))
    (if (fx=? bi ni)
        (make-hnode 0 (hamt-sll 1 bi) (vector (nest-bucket (fx+ shift 5) b h k v)))
        (make-hnode (hamt-sll 1 ni) (hamt-sll 1 bi) (vector k v b)))))

;; Answers the node ITSELF when the key is present with that very value — the
;; reference's `if(val == valOrNode) return this` — so pmap-assoc can hand the
;; caller's map back untouched (the eq? test at the root), the way both
;; PersistentArrayMap.assoc and PersistentHashMap.assoc do.
(define (node-assoc node shift h k v added)
  (node-assoc-by node shift h k v added jolt=2 key-hash))
(define (node-assoc-by node shift h k v added same? stored-hash)
  (let* ((bit (hamt-bitpos h shift)) (dm (hnode-dmap node)) (nm (hnode-nmap node))
         (arr (hnode-arr node)))
    (cond
      ((not (hamt=? 0 (hamt-and dm bit)))
       (let* ((i (fx* 2 (hamt-arr-index dm bit))) (ks (vector-ref arr i)))
         (if (same? ks k)
             ;; replace: the entry keeps ITS key, not the equal one handed in
             (let ((j (fx+ i 1)))
               (if (eq? (vector-ref arr j) v) node (make-hnode dm nm (vec-set arr j v))))
             (let ((b (split-hashed-leaves (fx+ shift 5) (stored-hash ks) ks (vector-ref arr (fx+ i 1)) h k v)))
               (set-box! added #t)
               (make-hnode (hamt-and dm (hamt-not bit)) (hamt-ior nm bit)
                           (vec-entry->branch arr i (fx+ (hamt-branch-slot arr nm bit) 1) b))))))
      ((not (hamt=? 0 (hamt-and nm bit)))
       (let* ((j (hamt-branch-slot arr nm bit)) (b (vector-ref arr j)))
         (cond
           ((hnode? b)
            (let ((nb (node-assoc-by b (fx+ shift 5) h k v added same? stored-hash)))
              (if (eq? nb b) node (make-hnode dm nm (vec-set arr j nb)))))
           ((not (hamt=? h (hcoll-hash b)))
            (set-box! added #t)
            (make-hnode dm nm (vec-set arr j (nest-bucket (fx+ shift 5) b h k v))))
           (else
            (let* ((al (hcoll-alist b)) (p (assoc-by same? k al)))
              (cond ((not p)
                     (set-box! added #t)
                     (make-hnode dm nm (vec-set arr j (make-hcoll (hcoll-hash b) (bucket-add al k v)))))
                    ((eq? (cdr p) v) node)
                    (else (make-hnode dm nm (vec-set arr j (make-hcoll (hcoll-hash b) (alist-replace p v al)))))))))))
      (else
       (set-box! added #t)
       (make-hnode (hamt-ior dm bit) nm (vec-insert2 arr (fx* 2 (hamt-arr-index dm bit)) k v))))))

;; Callback-free keys whose equality is eq?/fx=?/char=? and whose hash never
;; invokes user code. Inlined as a portable syntax-rules macro (cf. jolt-nil?
;; in values.ss) so pset-conj, multi-pair assoc/dissoc, transients.ss, and
;; assoc-in.ss share one definition with no out-of-line call overhead.
(define-syntax stable-hamt-key?
  (syntax-rules ()
    ((_ k) (let ((x k)) (or (keyword-t? x) (fixnum? x) (char? x))))))

(define (node-get node shift h k default)
  (let* ((bit (hamt-bitpos h shift)) (dm (hnode-dmap node)))
    (if (not (hamt=? 0 (hamt-and dm bit)))
        (let* ((arr (hnode-arr node)) (i (fx* 2 (hamt-arr-index dm bit))))
          (if (jolt=2 (vector-ref arr i) k) (vector-ref arr (fx+ i 1)) default))
        (let ((nm (hnode-nmap node)))
          (if (hamt=? 0 (hamt-and nm bit))
              default
              (let ((b (let ((arr (hnode-arr node))) (vector-ref arr (hamt-branch-slot arr nm bit)))))
                (if (hnode? b)
                    (node-get b (fx+ shift 5) h k default)
                    (let ((p (assoc-jolt k (hcoll-alist b)))) (if p (cdr p) default)))))))))

;; node-get, but answering with the stored (key . value) — #f when the key is
;; absent. The car is the key the map HOLDS, which is what `find` must put in
;; its entry (see pmap-entry-at). A bucket's pair is its own; an entry's is
;; made here.
(define (node-entry node shift h k)
  (let* ((bit (hamt-bitpos h shift)) (dm (hnode-dmap node)))
    (if (not (hamt=? 0 (hamt-and dm bit)))
        (let* ((arr (hnode-arr node)) (i (fx* 2 (hamt-arr-index dm bit))) (ks (vector-ref arr i)))
          (and (jolt=2 ks k) (cons ks (vector-ref arr (fx+ i 1)))))
        (let ((nm (hnode-nmap node)))
          (and (not (hamt=? 0 (hamt-and nm bit)))
               (let ((b (let ((arr (hnode-arr node))) (vector-ref arr (hamt-branch-slot arr nm bit)))))
                 (if (hnode? b)
                     (node-entry b (fx+ shift 5) h k)
                     (assoc-jolt k (hcoll-alist b)))))))))

;; BUCKET-REMOVE takes an entry out of a collision bucket's alist: alist-remove
;; for a persistent map, alist-remove-swap for a transient's edits (transients.ss
;; runs its first few through here rather than through enode-dissoc!).
(define (node-dissoc node shift h k removed)
  (node-dissoc-by node shift h k removed jolt=2 alist-remove))
(define (node-dissoc-by node shift h k removed same? bucket-remove)
  (let* ((bit (hamt-bitpos h shift)) (dm (hnode-dmap node)) (nm (hnode-nmap node))
         (arr (hnode-arr node)))
    (cond
      ((not (hamt=? 0 (hamt-and dm bit)))
       (let ((i (fx* 2 (hamt-arr-index dm bit))))
         (if (same? (vector-ref arr i) k)
             (begin (set-box! removed #t)
                    (make-hnode (hamt-and dm (hamt-not bit)) nm (vec-remove2 arr i)))
             node)))
      ((not (hamt=? 0 (hamt-and nm bit)))
       (let* ((j (hamt-branch-slot arr nm bit)) (b (vector-ref arr j)))
         (if (hnode? b)
             ;; A branch the removal empties is dropped from this node, as the
             ;; reference's BitmapIndexedNode.without drops a null child. Left in
             ;; place, emptied branches pile up at the front of a map drained in
             ;; iteration order, and every later seq/first has to step over them.
             (let ((nb (node-dissoc-by b (fx+ shift 5) h k removed same? bucket-remove)))
               (cond ((eq? nb b) node)
                     ((and (hamt=? 0 (hnode-dmap nb)) (hamt=? 0 (hnode-nmap nb)))
                      (make-hnode dm (hamt-and nm (hamt-not bit)) (vec-remove1 arr j)))
                     (else (make-hnode dm nm (vec-set arr j nb)))))
             (let ((entry (assoc-by same? k (hcoll-alist b))))
               (if (not entry) node
                   (let ((nal (bucket-remove entry (hcoll-alist b))))
                     (set-box! removed #t)
                     (cond ((null? nal) (make-hnode dm (hamt-and nm (hamt-not bit)) (vec-remove1 arr j)))
                           ;; one entry left: it moves back into the entry region
                           ((null? (cdr nal))
                            (make-hnode (hamt-ior dm bit) (hamt-and nm (hamt-not bit))
                                        (vec-branch->entry arr j (fx* 2 (hamt-arr-index dm bit)) (caar nal) (cdar nal))))
                           (else (make-hnode dm nm (vec-set arr j (make-hcoll (hcoll-hash b) nal)))))))))))
      (else node))))

;; --- walks in iteration order ----------------------------------------------------
;; Fragments ascending over dmap|nmap: `di` is the next entry's slot (counting
;; up) and `ni` the next branch's (counting down from the end), each advanced
;; by the region the fragment is in. A node
;; with no branches (most leaves) is its entries in slot order.
(define (node-fold-fwd node proc acc)
  (let* ((dm (hnode-dmap node)) (nm (hnode-nmap node)) (arr (hnode-arr node))
         (base (fx* 2 (hamt-popcount dm))))
    (if (hamt-u=? 0 nm)
        (let run ((i 0) (acc acc))
          (if (fx=? i base) acc (run (fx+ i 2) (proc (vector-ref arr i) (vector-ref arr (fx+ i 1)) acc))))
        (let loop ((rem (hamt-ior dm nm)) (di 0) (ni (fx- (vector-length arr) 1)) (acc acc))
          (if (hamt-u=? 0 rem)
              acc
              (let ((low (hamt-ulow-bit rem)))
                (if (hamt-uentry? dm low)
                    (loop (hamt-uxor rem low) (fx+ di 2) ni (proc (vector-ref arr di) (vector-ref arr (fx+ di 1)) acc))
                    (let ((b (vector-ref arr ni)))
                      (loop (hamt-uxor rem low) di (fx- ni 1)
                            (if (hnode? b)
                                (node-fold-fwd b proc acc)
                                (fold-left (lambda (a p) (proc (car p) (cdr p) a)) acc (hcoll-alist b))))))))))))
;; (proc k v acc) over every entry in REVERSE iteration order, so a consing
;; caller ends up with a list in iteration order (pmap-fold's idiom). The visit
;; of a fragment comes after the rest of its node's: recursion depth is at most
;; 32 per node.
(define (node-fold node proc acc)
  (let* ((dm (hnode-dmap node)) (nm (hnode-nmap node)) (arr (hnode-arr node))
         (base (fx* 2 (hamt-popcount dm))))
    (if (hamt-u=? 0 nm)
        (let run ((i (fx- base 2)) (acc acc))
          (if (fx<? i 0) acc (run (fx- i 2) (proc (vector-ref arr i) (vector-ref arr (fx+ i 1)) acc))))
        (let loop ((rem (hamt-ior dm nm)) (di 0) (ni (fx- (vector-length arr) 1)))
          (if (hamt-u=? 0 rem)
              acc
              (let ((low (hamt-ulow-bit rem)))
                (if (hamt-uentry? dm low)
                    (proc (vector-ref arr di) (vector-ref arr (fx+ di 1)) (loop (hamt-uxor rem low) (fx+ di 2) ni))
                    (let ((after (loop (hamt-uxor rem low) di (fx- ni 1))) (b (vector-ref arr ni)))
                      (if (hnode? b)
                          (node-fold b proc after)
                          (fold-right (lambda (p a) (proc (car p) (cdr p) a)) after (hcoll-alist b)))))))))))


;; ============================================================================
;; editable HAMT nodes — reachable only from a live transient
;; ============================================================================
;; A transient claims a node by copying it into an `enode` and then writes into
;; that copy in place, so building through a transient stops path-copying the
;; trie per entry.
;;
;; PersistentHashMap.java does this by giving every node an edit token and
;; mutating when the token matches. jolt cannot: `hnode`'s layout is
;; image-format surface. state-image.ss keeps a CLEAN pmap by pointer and only
;; rebuilds it when a key or value had to be substituted, so an ordinary map's
;; whole node tree is fasl-written raw — a dumped map's bytes contain
;; `chez-hnode-v2`. Adding a field to it stops released images restoring.
;;
;; So the editable node is a separate type, and "is this node mine?" is just
;; `enode?` — no token needed. That is a stronger guarantee than the JVM's: an
;; enode is only ever reachable from the transient that created it (claiming
;; COPIES, and persistent! freezes every enode back into an hnode), so two
;; transients can never share one. The immutable node functions above therefore
;; never see an enode, and nothing on the persistent map path changes.
;;
;; Editable nodes have one slot per five-bit hash fragment, the layout the
;; transient writes in place. A free slot holds #f. Every other slot is a
;; branch (an enode, an hnode or an hcoll) or an entry as a (key . value) pair,
;; including entries with false or nil keys and values -- the chez-hnode-v1
;; layout, which costs a pair per entry written but keeps an editable node at
;; 32 slots: a node of key/value slot pairs would be 64, and a build claims an
;; editable node for every node it reaches. Tracking dmap and nmap separately
;; (matching hnode) lets enode-freeze skip its first bitmap-scanning pass and
;; freeze leaf nodes in a single unchecked pass over dm.
(define-record-type enode (fields (mutable dm) (mutable nm) arr) (nongenerative chez-enode-v4) (sealed #t))
(define enode-width 32)

(define (enode-empty) (make-enode 0 0 (make-vector enode-width #f)))

;; With low = bits - 1, (low & ~bits) has a one in every position
;; below the lowest occupied slot. Its population count is that slot's index.
;; (bits & low) then clears the slot for the next iteration.
(define-syntax hamt-lowest-slot
  (syntax-rules () ((_ bits low) (hamt-popcount (hamt-and low (hamt-not bits))))))

;; Spread the source's entries (each as a pair) and branches into their
;; fragment slots. Only this node is copied; its branches remain shared until
;; the next write reaches them.
(define (hnode->enode nd)
  (let* ((dm (hnode-dmap nd)) (nm (hnode-nmap nd)) (src (hnode-arr nd))
         (out (make-vector enode-width #f)))
    (let dloop ((bits dm) (di 0))
      (unless (hamt-u=? 0 bits)
        (let ((below (hamt-usub bits 1)))
          (sa-uvector-set! out (hamt-lowest-slot bits below)
                           (cons (sa-uvector-ref src di) (sa-uvector-ref src (sa-ufx+ di 1))))
          (dloop (hamt-uand bits below) (sa-ufx+ di 2)))))
    (let nloop ((bits nm) (ni (sa-ufx- (vector-length src) 1)))
      (unless (hamt-u=? 0 bits)
        (let ((below (hamt-usub bits 1)))
          (sa-uvector-set! out (hamt-lowest-slot bits below) (sa-uvector-ref src ni))
          (nloop (hamt-uand bits below) (sa-ufx- ni 1)))))
    (make-enode dm nm out)))
(define (enode-claim nd) (if (enode? nd) nd (hnode->enode nd)))

;; Fast key equality for editable HAMT nodes: handles the scalar types whose
;; equality is settled by kind (eq-fast-probes) inline, falling back to jolt=2.
(define-syntax enode-key=?
  (syntax-rules ()
    ((_ ck k)
     (let ((a ck) (b k))
       (cond ((fixnum? b) (and (fixnum? a) (fx=? a b)))
             ((keyword-t? b) (eq? a b))
             ((string? b) (or (eq? a b) (and (string? a) (string=? a b))))
             ((char? b) (eq? a b))
             (else (jolt=2 a b)))))))

;; The caller owns nd. Return #t when this write adds a key.
;; Every (key . val) pair stored in an enode is freshly owned by that enode
;; (hnode->enode, enode-assoc!, enode-inc!, and enode-dissoc!'s bucket-collapse
;; all cons a fresh pair, and enode-freeze unpacks pairs into flat hnode vectors),
;; so updating cdr in place keeps the stored key and never mutates a persistent map.
(define (enode-assoc! nd shift h k v)
  (let loop ((nd nd) (shift shift))
    (let* ((i (hamt-chunk h shift)) (arr (enode-arr nd)) (child (sa-uvector-ref arr i)))
      (cond
        ((not child)
         (sa-uvector-set! arr i (cons k v))
         (enode-dm-set! nd (hamt-ior (enode-dm nd) (hamt-sll 1 i)))
         #t)
        ((pair? child)
         (let ((ck (car child)))
           (if (enode-key=? ck k)
               (begin (set-cdr! child v) #f)
               (let ((bit (hamt-sll 1 i)))
                 (sa-uvector-set! arr i (split-leaf (fx+ shift 5) ck (cdr child) h k v))
                 (enode-dm-set! nd (hamt-and (enode-dm nd) (hamt-not bit)))
                 (enode-nm-set! nd (hamt-ior (enode-nm nd) bit))
                 #t))))
        ((enode? child) (loop child (fx+ shift 5)))
        ((hnode? child)
         (let ((c (hnode->enode child)))
           (sa-uvector-set! arr i c)
           (loop c (fx+ shift 5))))
        ((not (hamt=? h (hcoll-hash child)))
         (sa-uvector-set! arr i (nest-bucket (fx+ shift 5) child h k v))
         #t)
        ;; collisions are rare, so the bucket stays immutable and is replaced
        (else
         (let* ((al (hcoll-alist child)) (existing (assoc-jolt k al)))
           (sa-uvector-set! arr i
             (make-hcoll (hcoll-hash child)
               (if existing (alist-replace existing v al) (bucket-add al k v))))
           (not existing)))))))

;; One more than a count frequencies stored. A fixnum takes the inline add, which
;; still promotes past the fixnum range; anything else goes to jolt-inc, which
;; throws as inc does. The slot is not always a count frequencies wrote: a
;; reducible's own reduce is handed the accumulating transient and can assoc!
;; any value into it, and an unchecked add on that value made a corrupt object.
(define-syntax freq-count-inc
  (syntax-rules ()
    ((_ e) (let ((c e)) (if (fixnum? c) (+ c 1) (jolt-inc c))))))

;; Single-pass frequency increment in an owned enode: increments an existing
;; key's count in place (no pair alloc) or inserts (k . 1). Returns #t when k
;; was newly inserted, #f when an existing entry was incremented.
(define (enode-inc! nd shift h k)
  (let loop ((nd nd) (shift shift))
    (let* ((i (hamt-chunk h shift)) (arr (enode-arr nd)) (child (sa-uvector-ref arr i)))
      (cond
        ((pair? child)
         (let ((ck (car child)))
           (if (enode-key=? ck k)
               (begin (set-cdr! child (freq-count-inc (cdr child))) #f)
               (let ((bit (hamt-sll 1 i)))
                 (sa-uvector-set! arr i (split-leaf (fx+ shift 5) ck (cdr child) h k 1))
                 (enode-dm-set! nd (hamt-and (enode-dm nd) (hamt-not bit)))
                 (enode-nm-set! nd (hamt-ior (enode-nm nd) bit))
                 #t))))
        ((enode? child) (loop child (fx+ shift 5)))
        ((not child)
         (sa-uvector-set! arr i (cons k 1))
         (enode-dm-set! nd (hamt-ior (enode-dm nd) (hamt-sll 1 i)))
         #t)
        ((hnode? child)
         (let ((c (hnode->enode child)))
           (sa-uvector-set! arr i c)
           (loop c (fx+ shift 5))))
        ((not (hamt=? h (hcoll-hash child)))
         (sa-uvector-set! arr i (nest-bucket (fx+ shift 5) child h k 1))
         #t)
        (else
         (let* ((al (hcoll-alist child)) (existing (assoc-jolt k al)))
           (if existing
               (begin
                 (sa-uvector-set! arr i
                   (make-hcoll (hcoll-hash child)
                     (alist-replace existing (freq-count-inc (cdr existing)) al)))
                 #f)
               (begin
                 (sa-uvector-set! arr i
                   (make-hcoll (hcoll-hash child) (bucket-add al k 1)))
                 #t))))))))

;; Mirrors node-dissoc, including dropping an interior node the removal empties,
;; except in a bucket, where the transient's swap-the-last-entry-in removal applies
;; (alist-remove-swap).
(define (enode-dissoc! nd shift h k removed)
  (let* ((i (hamt-chunk h shift)) (arr (enode-arr nd)) (child (vector-ref arr i)))
    (define (drop-entry!)
      (vector-set! arr i #f)
      (enode-dm-set! nd (hamt-and (enode-dm nd) (hamt-not (hamt-sll 1 i)))))
    (define (drop-branch!)
      (vector-set! arr i #f)
      (enode-nm-set! nd (hamt-and (enode-nm nd) (hamt-not (hamt-sll 1 i)))))
    (cond
      ((not child) #f)
      ((pair? child) (when (jolt=2 (car child) k) (set-box! removed #t) (drop-entry!)))
      ((or (enode? child) (hnode? child))
       (let ((c (enode-claim child)))
         (vector-set! arr i c)
         (enode-dissoc! c (fx+ shift 5) h k removed)
         (when (and (hamt=? 0 (enode-dm c)) (hamt=? 0 (enode-nm c))) (drop-branch!))))
      (else
       (let ((entry (assoc-jolt k (hcoll-alist child))))
         (when entry
           (set-box! removed #t)
           (let ((al (alist-remove-swap entry (hcoll-alist child))))
             (cond ((null? al) (drop-branch!))
                   ;; Fresh pair: hcoll's pair may be shared with a persistent map,
                   ;; while every pair in an enode must be exclusively owned.
                   ((null? (cdr al))
                    (let ((bit (hamt-sll 1 i)))
                      (vector-set! arr i (cons (caar al) (cdar al)))
                      (enode-nm-set! nd (hamt-and (enode-nm nd) (hamt-not bit)))
                      (enode-dm-set! nd (hamt-ior (enode-dm nd) bit))))
                   (else (vector-set! arr i (make-hcoll (hcoll-hash child) al)))))))))))

;; Reads work over a MIXED tree: the part the transient has written to is
;; enodes, everything else is still the source map's hnodes. This is on the hot
;; path for read-heavy transient code (group-by does one get per element), so
;; the cases are ordered by frequency: an entry is a pair and nothing else here
;; is, and an unclaimed subtree hands off to node-get, which carries no enode
;; tests at all.
(define (enode-get nd shift h k default)
  (let loop ((nd nd) (shift shift))
    (if (enode? nd)
        (let ((child (sa-uvector-ref (enode-arr nd) (hamt-chunk h shift))))
          (cond ((pair? child) (if (enode-key=? (car child) k) (cdr child) default))
                ((not child) default)
                ((enode? child) (loop child (fx+ shift 5)))
                ((hcoll? child) (let ((p (assoc-jolt k (hcoll-alist child)))) (if p (cdr p) default)))
                (else (node-get child (fx+ shift 5) h k default))))
        (node-get nd shift h k default))))

;; Freeze an edited tree: every enode becomes an hnode holding exactly its used
;; fragments, entries unpacked into key/value slots. An hnode subtree was never
;; claimed, so it is already immutable and is kept BY POINTER — that is the
;; structural sharing with the map the transient started from. Cost is
;; O(claimed nodes), not O(entries).
(define (enode-freeze nd)
  (if (enode? nd)
      (let* ((dm (enode-dm nd)) (nm (enode-nm nd)) (arr (enode-arr nd)))
        (cond
          ((hamt-u=? 0 nm)
           (if (hamt-u=? 0 dm)
               empty-hnode
               (let ((out (make-vector (sa-ufxsll (hamt-popcount dm) 1))))
                 (let loop ((bits dm) (di 0))
                   (if (hamt-u=? 0 bits)
                       (make-hnode dm 0 out)
                       (let* ((below (hamt-usub bits 1))
                              (x (sa-uvector-ref arr (hamt-lowest-slot bits below))))
                         (sa-uvector-set! out di (car x))
                         (sa-uvector-set! out (sa-ufx+ di 1) (cdr x))
                         (loop (hamt-uand bits below) (sa-ufx+ di 2))))))))
          ((hamt-u=? 0 dm)
           (let* ((cnt (hamt-popcount nm))
                  (out (make-vector cnt)))
             (let loop ((bits nm) (ni (sa-ufx- cnt 1)))
               (if (hamt-u=? 0 bits)
                   (make-hnode 0 nm out)
                   (let* ((below (hamt-usub bits 1))
                          (x (sa-uvector-ref arr (hamt-lowest-slot bits below))))
                     (sa-uvector-set! out ni (enode-freeze x))
                     (loop (hamt-uand bits below) (sa-ufx- ni 1)))))))
          (else
           (let* ((dc (hamt-popcount dm))
                  (nc (hamt-popcount nm))
                  (len (sa-ufx+ (sa-ufxsll dc 1) nc))
                  (out (make-vector len)))
             (let dloop ((bits dm) (di 0))
               (unless (hamt-u=? 0 bits)
                 (let* ((below (hamt-usub bits 1))
                        (x (sa-uvector-ref arr (hamt-lowest-slot bits below))))
                   (sa-uvector-set! out di (car x))
                   (sa-uvector-set! out (sa-ufx+ di 1) (cdr x))
                   (dloop (hamt-uand bits below) (sa-ufx+ di 2)))))
             (let nloop ((bits nm) (ni (sa-ufx- len 1)))
               (unless (hamt-u=? 0 bits)
                 (let* ((below (hamt-usub bits 1))
                        (x (sa-uvector-ref arr (hamt-lowest-slot bits below))))
                   (sa-uvector-set! out ni (enode-freeze x))
                   (nloop (hamt-uand bits below) (sa-ufx- ni 1)))))
             (make-hnode dm nm out)))))
      nd))

;; ============================================================================
;; persistent map / set over the HAMT
;; ============================================================================
;; A map is one of two representations behind one record type, told apart by
;; its root — an hnode is the trie, anything else the slot vector (the test is
;; hnode?, never vector?: a target may represent records as vectors):
;;
;;   ARRAY mode — root is a Scheme vector of alternating key/value slots
;;     #(k0 v0 k1 v1 ...) in INSERTION order (Clojure's PersistentArrayMap).
;;     Lookup is a linear scan specialized on the probe key's kind; assoc and
;;     dissoc copy the vector. That is the whole structure: a 3-entry map is a
;;     record and a 6-slot vector, where a trie-backed small map was a record,
;;     a node, a leaf pair per entry and an order list on top.
;;   HASH mode — root is an hnode, the bitmap HAMT above (PersistentHashMap).
;;
;; The mode is observable only through iteration order and (class m): equality
;; and hashing fold over the entries order-independently. A map moves from
;; array to hash mode when assoc would grow it past the thresholds below, and
;; never back (PersistentHashMap.without does not demote).
;;
;; The pmap record (root cnt hasheq meta, chez-pmap-v6) is defined in values.ss
;; with the other collection layouts; make-pmap fills the hasheq and meta
;; defaults.
(define (make-pmap root cnt) (%mk-pmap root cnt 0 jolt-nil))
(define (pmap-array? m) (not (hnode? (pmap-root m))))
(define amap-no-slots (vector))
(define empty-pmap (make-pmap amap-no-slots 0))            ; {} = the shared empty array map
(define (fresh-empty-pmap) (make-pmap amap-no-slots 0))   ; an empty result a caller may attach meta to
(define empty-pmap-hash (make-pmap empty-hnode 0))        ; hash-order backing (sets)
(define pmap-absent (list 'absent))    ; unique missing-key sentinel
;; PersistentArrayMap thresholds: assoc of a new key promotes to hash mode once
;; the map holds 8 entries (HASHTABLE_THRESHOLD = 16 array slots), unless the
;; ADDED key is a keyword, which rides array mode to 64 entries
;; (KW_HASHTABLE_THRESHOLD = 128 slots). Only the new key's type is consulted —
;; PersistentArrayMap.assoc's isKW check — so a keyword assoc'd onto an 8-entry
;; string-keyed array map keeps it in array mode.
(define array-map-limit 8)
(define array-map-limit-kw 64)
;; Single source of truth for the array-map promotion predicate, inlined as a
;; portable syntax-rules macro across collections.ss, transients.ss, and assoc-in.ss.
(define-syntax pmap-array-keep?
  (syntax-rules ()
    ((_ cnt k)
     (let ((c cnt) (x k))
       (or (fx<? c array-map-limit)
           (and (keyword-t? x) (fx<? c array-map-limit-kw)))))))

;; --- the slot vector ----------------------------------------------------------
;; Slot index of k among the first n slots of arr, or -1. The compare is chosen
;; ONCE from the probe key's kind (Util.equivPred), not per slot: a keyword is
;; interned, so identity is its equality and no other kind of key equals one;
;; a fixnum equals a fixnum (5 and 5.0 differ, a bignum never normalizes
;; into fixnum range) and a number outside Chez's tower that says so (an
;; AtomicLong holding it); a string only a string; a symbol only a symbol with the
;; same name and namespace (the name first — it discriminates). A record
;; checks for keys with its own descriptor. Other pairs take jolt=2.
;; n is passed rather than read so a transient's buffer, which carries
;; spare capacity, scans only its used slots.
;;
;; The loops are unchecked (sa-u*): n <= the vector's length is the caller's
;; invariant — a map passes the length itself, a transient its used count,
;; which never exceeds the buffer — and i steps from 0 by 2, so every
;; vector-ref is in range and every fixnum op stays fixnum. Checked, the same
;; scan of a 64-keyword map costs 3x (92 -> 33ns at the last slot).
;; Whether X is a number of another kind than Chez's. The kinds a key usually is
;; come first: they are a tag test each, jolt-num-slow? a call.
(define-syntax amap-boxed-key?
  (syntax-rules ()
    ((_ x) (not (or (fixnum? x) (keyword-t? x) (string? x) (symbol-t? x) (not (jolt-num-slow? x)))))))
(define (amap-index arr n k)
  (cond
    ((keyword-t? k)
     (let lp ((i 0))
       (cond ((sa-ufx>=? i n) -1)
             ((eq? (sa-uvector-ref arr i) k) i)
             (else (lp (sa-ufx+ i 2))))))
    ((fixnum? k)
     (let lp ((i 0))
       (cond ((sa-ufx>=? i n) -1)
             ((let ((x (sa-uvector-ref arr i)))
                (if (fixnum? x) (sa-ufx=? x k) (and (amap-boxed-key? x) (jolt=2 x k))))
              i)
             (else (lp (sa-ufx+ i 2))))))
    ((string? k)
     (let lp ((i 0))
       (cond ((sa-ufx>=? i n) -1)
             ((let ((x (sa-uvector-ref arr i))) (and (string? x) (string=? x k))) i)
             (else (lp (sa-ufx+ i 2))))))
    ;; A char key fell to the generic jolt=2 arm, which is what a SCANNER keyed on
    ;; a set of characters does per input position — #{\space \tab \newline} and
    ;; friends are how Clojure spells a character class. A char is an immediate, so
    ;; char=? is a single comparison, and the arm measured ~2.4x off the generic
    ;; one for a six-element set.
    ((char? k)
     (let lp ((i 0))
       (cond ((sa-ufx>=? i n) -1)
             ((let ((x (sa-uvector-ref arr i))) (and (char? x) (char=? x k))) i)
             (else (lp (sa-ufx+ i 2))))))
    ((symbol-t? k)
     (let* ((kn (symbol-t-name k)) (kl (string-length kn)) (kns (symbol-t-ns k)))
       (let lp ((i 0))
         (cond ((sa-ufx>=? i n) -1)
               ((let ((x (sa-uvector-ref arr i)))
                  (and (symbol-t? x)
                       (let ((xn (symbol-t-name x)))
                         (or (eq? xn kn)
                             (and (fx=? (string-length xn) kl) (string=? xn kn))))
                       (let ((xns (symbol-t-ns x)))
                         (or (eq? xns kns)
                             (and (string? xns) (string? kns) (string=? xns kns))))))
                i)
               (else (lp (sa-ufx+ i 2)))))))
    ((jrec? k) (amap-jrec-index arr n k))
    (else
     (let lp ((i 0))
       (cond ((sa-ufx>=? i n) -1)
             ((jolt=2 (sa-uvector-ref arr i) k) i)
             (else (lp (sa-ufx+ i 2))))))))
(define (amap-get arr k d)
  (let ((i (amap-index arr (vector-length arr) k)))
    (if (fx<? i 0) d (vector-ref arr (fx+ i 1)))))
;; Slots from a k v k v ... list of n pairs. A repeated key keeps its first
;; position and takes the LAST value (createAsIfByAssoc), so the result can be
;; shorter than 2n.
(define (amap-from-kvs kvs n)
  (let ((arr (make-vector (fx* 2 n))))
    (let loop ((kvs kvs) (used 0))
      (if (null? kvs)
          (if (fx=? used (vector-length arr)) arr (vec-copy-range arr 0 used))
          ;; used < 2n while pairs remain (at most one slot pair per list pair)
          (let* ((k (car kvs)) (v (cadr kvs)) (i (amap-index arr used k)))
            (if (fx>=? i 0)
                (begin (sa-uvector-set! arr (sa-ufx+ i 1) v) (loop (cddr kvs) used))
                (begin (sa-uvector-set! arr used k) (sa-uvector-set! arr (sa-ufx+ used 1) v)
                       (loop (cddr kvs) (sa-ufx+ used 2)))))))))
(define (amap-slots->pmap arr) (make-pmap arr (fxsra (vector-length arr) 1)))
;; array -> hash: the slots become a trie, returning (values root cnt).
;; Most array maps have distinct keys, but (PersistentArrayMap. Object[])
;; can hold duplicate slots whose count drops on promotion to a HAMT.
(define (amap->hnode arr)
  (let ((n (vector-length arr)) (added (box #f)))
    (let loop ((i 0) (root empty-hnode) (cnt 0))
      (if (fx>=? i n)
          (values root cnt)
          (let ((k (vector-ref arr i)))
            (set-box! added #f)
            (let ((r (node-assoc root 0 (key-hash k) k (vector-ref arr (fx+ i 1)) added)))
              (loop (fx+ i 2) r (if (unbox added) (fx+ cnt 1) cnt))))))))

;; --- assoc / dissoc -----------------------------------------------------------
;; growth rule (PersistentArrayMap.assoc): a new key appends to the slots while
;; the map may stay in array mode; otherwise the slots become a trie first and
;; the key goes in there. Replacing a key keeps its position. Assoc of the value
;; already held is the map itself, in both modes.
;; Callback-free scalar keys only: pmap-update-step relies on that guarantee.
(define-syntax pmap-fast-key-hash
  (syntax-rules ()
    ((_ k0)
     (let ((k k0))
       (cond ((keyword-t? k) (let ((h (keyword-t-khash k))) (and (fixnum? h) (hamt-and h hmask))))
             ((fixnum? k) (let ((h (murmur3-hash-fixnum-u32 k))) (and (fixnum? h) h)))
             ((string? k) (let ((h (string-hasheq k))) (and (fixnum? h) (hamt-and h hmask))))
             ((symbol-t? k) (let ((h (symbol-hasheq k))) (and (fixnum? h) (hamt-and h hmask))))
             ((char? k) (char->integer k))
             (else #f))))))
;; A vector or map can run user code when hashed or compared. Plain get and assoc
;; can still use the flattened descent: they do both at the same points as
;; node-get and node-assoc. Keep update on its two-pass path for such keys.
(define-syntax pmap-probe-hash
  (syntax-rules ()
    ((_ k0)
     (let ((k k0))
       (or (pmap-fast-key-hash k)
           (cond ((pvec? k)
                  (let ((h (pvec-hasheq k)))
                    (hamt-and (if (and (fixnum? h) (not (fx=? h 0))) h (pvec-hasheq-cached k)) hmask)))
                 ((pmap? k) (hamt-and (pmap-hasheq-cached k) hmask))
                 (else #f)))))))

;; Both operands are vectors. Reject different cached hashes before looking
;; at the tails, exactly as for ordinary collection equality.
(define-syntax pvec-equal?
  (syntax-rules ()
    ((_ a b)
     (and (not (hasheq-rejects? (pvec-hasheq a) (pvec-hasheq b)))
          (fx=? (pvec-cnt a) (pvec-cnt b))
          (pvec-contents=? a b (pvec-cnt a))))))
(define-syntax pmap-fast-key=?
  (syntax-rules ()
    ((_ ck0 k0)
     (let ((ck ck0) (k k0))
       (cond ((keyword-t? ck) (and (keyword-t? k) (eq? ck k)))
             ((fixnum? ck) (and (fixnum? k) (fx=? ck k)))
             ((string? ck) (and (string? k) (string=? ck k)))
             ((char? ck) (eq? ck k))
             ((and (pvec? ck) (pvec? k)) (or (eq? ck k) (pvec-equal? ck k)))
             (else (jolt=2 ck k)))))))

(define (pmap-hash-write-result m root r added)
  (cond ((unbox added) (make-pmap r (fx+ (pmap-cnt m) 1)))
        ((eq? r root) m)
        (else (make-pmap r (pmap-cnt m)))))
;; Flattened hash-mode assoc returns (values new-node added?) instead of
;; allocating a box per assoc.
(define (pmap-hash-assoc-fast m root h k v)
  (let-values (((r added?)
                (let lp ((node root) (shift 0))
                  (let* ((bit (hamt-bitpos h shift))
                         (dm (hnode-dmap node))
                         (nm (hnode-nmap node))
                         (arr (hnode-arr node)))
                    (cond
                      ((not (hamt=? 0 (hamt-and dm bit)))
                       (let* ((i (fx* 2 (hamt-arr-index dm bit)))
                              (ck (sa-uvector-ref arr i)))
                         (if (pmap-fast-key=? ck k)
                             (let ((j (sa-ufx+ i 1)))
                               (if (eq? (sa-uvector-ref arr j) v)
                                   (values node #f)
                                   (values (make-hnode dm nm (vec-set arr j v)) #f)))
                             (let ((b (split-hashed-leaves (fx+ shift 5) (key-hash ck) ck
                                                           (sa-uvector-ref arr (sa-ufx+ i 1)) h k v)))
                               (values (make-hnode (hamt-and dm (hamt-not bit)) (hamt-ior nm bit)
                                                   (vec-entry->branch arr i (fx+ (hamt-branch-slot arr nm bit) 1) b))
                                       #t)))))
                      ((not (hamt=? 0 (hamt-and nm bit)))
                       (let* ((j (hamt-child-slot arr nm bit h shift))
                              (b (sa-uvector-ref arr j)))
                         (cond
                           ((hnode? b)
                            (let-values (((nb added?) (lp b (fx+ shift 5))))
                              (if (eq? nb b)
                                  (values node #f)
                                  (values (make-hnode dm nm (vec-set arr j nb)) added?))))
                           ((not (hamt=? h (hcoll-hash b)))
                            (values (make-hnode dm nm (vec-set arr j (nest-bucket (fx+ shift 5) b h k v))) #t))
                           (else
                            (let* ((al (hcoll-alist b)) (p (assoc-jolt k al)))
                              (cond ((not p)
                                     (values (make-hnode dm nm (vec-set arr j (make-hcoll (hcoll-hash b) (bucket-add al k v)))) #t))
                                    ((eq? (cdr p) v) (values node #f))
                                    (else (values (make-hnode dm nm (vec-set arr j (make-hcoll (hcoll-hash b) (alist-replace p v al)))) #f))))))))
                      (else
                       (values (make-hnode (hamt-ior dm bit) nm (vec-insert2 arr (fx* 2 (hamt-arr-index dm bit)) k v)) #t)))))))
    (cond (added? (make-pmap r (fx+ (pmap-cnt m) 1)))
          ((eq? r root) m)
          (else (make-pmap r (pmap-cnt m))))))
(define (pmap-hash-assoc m root k v)
  (let ((h (pmap-probe-hash k)))
    (if h
        (pmap-hash-assoc-fast m root h k v)
        (let* ((added (box #f)) (r (node-assoc root 0 (key-hash k) k v added)))
          (pmap-hash-write-result m root r added)))))

(define (pmap-array-assoc-at m root i k v)
  (cond ((fx>=? i 0)
         (if (eq? (sa-uvector-ref root (sa-ufx+ i 1)) v)
             m
             (make-pmap (if (sa-ufx=? (vector-length root) 2)
                            (vector (sa-uvector-ref root 0) v)
                            (vec-set root (sa-ufx+ i 1) v))
                        (pmap-cnt m))))
        ((pmap-array-keep? (pmap-cnt m) k)
         (make-pmap (vec-append2 root k v) (fx+ (pmap-cnt m) 1)))
        (else (let-values (((hroot hcnt) (amap->hnode root)))
                (pmap-hash-assoc (make-pmap hroot hcnt) hroot k v)))))

(define (pmap-assoc m k v)
  (let ((root (pmap-root m)))
    (if (hnode? root)
        (pmap-hash-assoc m root k v)
        (pmap-array-assoc-at m root (amap-index root (vector-length root) k) k v))))
;; force-hash insert for rebuilding a map whose final mode is already decided
;; (hash-map ctor, a set's backing map).
(define (pmap-put-hash m k v)
  (let* ((added (box #f)) (r (node-assoc (pmap-root m) 0 (key-hash k) k v added)))
    (make-pmap r (if (unbox added) (fx+ (pmap-cnt m) 1) (pmap-cnt m)))))
(define (pmap-dissoc m k)
  (let ((root (pmap-root m)))
    (if (hnode? root)
        (let* ((removed (box #f)) (r (node-dissoc root 0 (key-hash k) k removed)))
          (if (unbox removed) (make-pmap r (fx- (pmap-cnt m) 1)) m))
        (let ((i (amap-index root (vector-length root) k)))
          (cond ((fx<? i 0) m)
                ;; the reference answers empty() — a fresh empty, since the caller
                ;; may carry the source's metadata onto it (never onto the shared {})
                ((fx=? (vector-length root) 2) (fresh-empty-pmap))
                (else (make-pmap (vec-remove2 root i) (fx- (pmap-cnt m) 1))))))))

;; --- lookup -------------------------------------------------------------------
(define (pmap-get m k default)
  (let ((root (pmap-root m)))
    (if (hnode? root)
        (node-get root 0 (key-hash k) k default)
        (amap-get root k default))))
;; The lookup the emitter and jolt-get route through. Array mode scans its
;; slots — the keyword scan is inline here, being the shape (:k m) lowers to.
;; Hash mode shares its key hashing and comparison with pmap-hash-assoc.
(define (pmap-fast-get m k d)
  (let ((root (pmap-root m)))
    (cond
      ((not (hnode? root))
       (if (keyword-t? k)
           ;; unchecked like amap-index: n is the vector's own length, i steps
           ;; from 0 by 2, and slot i+1 exists whenever slot i holds a key
           (let ((n (vector-length root)))
             (let lp ((i 0))
               (cond ((sa-ufx>=? i n) d)
                     ((eq? (sa-uvector-ref root i) k) (sa-uvector-ref root (sa-ufx+ i 1)))
                     (else (lp (sa-ufx+ i 2))))))
           (amap-get root k d)))
      (else
       (let ((h (pmap-probe-hash k)))
         (if h
             (let lp ((node root) (shift 0))
               (let* ((bit (hamt-bitpos h shift))
                      (dm (hnode-dmap node)))
                 (if (not (hamt=? 0 (hamt-and dm bit)))
                     (let* ((arr (hnode-arr node))
                            (i (fx* 2 (hamt-arr-index dm bit)))
                            (ck (vector-ref arr i)))
                       (if (pmap-fast-key=? ck k)
                           (vector-ref arr (fx+ i 1))
                           d))
                     (let ((nm (hnode-nmap node)))
                       (if (hamt=? 0 (hamt-and nm bit))
                           d
                           (let* ((arr (hnode-arr node))
                                  (b (sa-uvector-ref arr (hamt-child-slot arr nm bit h shift))))
                             (if (hnode? b)
                                 (lp b (fx+ shift 5))
                                 (let ((p (assoc-jolt k (hcoll-alist b)))) (if p (cdr p) d)))))))))
             (node-get root 0 (key-hash k) k d)))))))
;; the stored (key . value) pair, or #f — `find` builds its entry from this so the
;; entry's key is the map's own key object, not the equal one probed with.
(define (pmap-entry-at m k)
  (let ((root (pmap-root m)))
    (if (hnode? root)
        (node-entry root 0 (key-hash k) k)
        (let ((i (amap-index root (vector-length root) k)))
          (and (fx>=? i 0) (cons (vector-ref root i) (vector-ref root (fx+ i 1))))))))
;; pmap-fast-get's descent (flattened, key compare specialized), which no value
;; can answer with pmap-absent
(define (pmap-contains? m k)
  (not (eq? pmap-absent (pmap-fast-get m k pmap-absent))))

;; --- folds --------------------------------------------------------------------
;; The universal fold idiom across the runtime is `(pmap-fold m (lambda (k v a)
;; (cons ... a)) '())`, which accumulates in REVERSE visitation order. So that this
;; reconstructs the map's INSERTION order, pmap-fold visits an array-mode map's
;; slots from the last pair to the first; a hash-mode map visits HAMT order (its
;; iteration order is unspecified, so reverse-of-HAMT is equivalent and matches
;; prior behaviour). Use pmap-fold-fwd when building a value directly in
;; iteration order.
(define (pmap-fold m proc acc)
  (let ((root (pmap-root m)))
    (if (hnode? root)
        (node-fold root proc acc)
        (let loop ((i (fx- (vector-length root) 2)) (acc acc))
          (if (fx<? i 0) acc
              (loop (fx- i 2) (proc (sa-uvector-ref root i) (sa-uvector-ref root (sa-ufx+ i 1)) acc)))))))
;; visit entries in iteration (insertion) order — for code that builds a new map /
;; ordered value directly rather than via cons-accumulation.
(define (pmap-fold-fwd m proc acc)
  (let ((root (pmap-root m)))
    (if (hnode? root)
        (node-fold-fwd root proc acc)
        (let ((n (vector-length root)))
          (let loop ((i 0) (acc acc))
            (if (sa-ufx>=? i n) acc
                (loop (sa-ufx+ i 2) (proc (sa-uvector-ref root i) (sa-uvector-ref root (sa-ufx+ i 1)) acc))))))))

;; --- constructors -------------------------------------------------------------
;; map LITERAL ctor ({...}): RT.map/canBePAM — array map up to 8 entries, up to
;; 64 when every entry PAST the eighth is keyword-keyed (the first 8 slots may
;; hold any key type). Decided on the entries as written, the way the reference
;; reads init.length before building: a literal whose computed keys collapse
;; onto each other still lands in the mode its shape chose. Repeated keys keep
;; the first position and the last value (the reader has already refused a
;; literal that repeats a key).
(define (pam-literal-kvs? kvs n)       ; n = pair count
  (or (fx<=? n array-map-limit)
      (and (fx<=? n array-map-limit-kw)
           (let loop ((kvs (list-tail kvs (fx* 2 array-map-limit))))
             (or (null? kvs) (and (keyword-t? (car kvs)) (loop (cddr kvs))))))))
(define (hash-from-kvs kvs)
  (let loop ((m empty-pmap-hash) (kvs kvs))
    (if (null? kvs) m (loop (pmap-put-hash m (car kvs) (cadr kvs)) (cddr kvs)))))
;; KVS is an odd list, its last key without a value
(define (odd-kvs-error kvs)
  (throw-jvm (quote IllegalArgumentException)
             (string-append "No value supplied for key: "
                            (java-string-of (list-ref kvs (fx- (length kvs) 1))))))
;; array-map's own: PersistentArrayMap writes the key with str, so nil is empty
(define (odd-array-map-kvs-error kvs)
  (if (jolt-nil? (list-ref kvs (fx- (length kvs) 1)))
      (throw-jvm (quote IllegalArgumentException) "No value supplied for key: ")
      (odd-kvs-error kvs)))
;; map, in order and with no stack by the element: Chez's map is not a loop.
(define (map-flat f xs)
  (let loop ((xs xs) (acc '()))
    (if (null? xs) (reverse acc) (loop (cdr xs) (cons (f (car xs)) acc)))))
;; hashtable-entries' two vectors as (key . value) pairs, likewise
(define (vectors->alist ks vs)
  (let loop ((i (fx- (vector-length ks) 1)) (acc '()))
    (if (fx<? i 0) acc (loop (fx- i 1) (cons (cons (vector-ref ks i) (vector-ref vs i)) acc)))))
;; The elements of a large literal, as a list: the back end renders one as TREE,
;; vectors of rows DEPTH levels above the rows of elements, so that no call has an
;; argument for every element (literals.clj rows-text). The constructors that take
;; the list are the list->jolt-... and kvs->jolt-... ones. Stack by the depth only.
(define (jolt-rows depth tree)
  (let walk ((d depth) (row tree) (acc '()))
    (let loop ((i (fx- (vector-length row) 1)) (acc acc))
      (cond ((fx<? i 0) acc)
            ((fx=? d 0) (loop (fx- i 1) (cons (vector-ref row i) acc)))
            (else (loop (fx- i 1) (walk (fx- d 1) (vector-ref row i) acc)))))))
(define (kvs->jolt-hash-map kvs)
  (let ((n2 (length kvs)))
    (when (fxodd? n2) (odd-kvs-error kvs))
    (let ((n (fxsra n2 1)))
      (if (pam-literal-kvs? kvs n)
          (amap-slots->pmap (amap-from-kvs kvs n))
          (hash-from-kvs kvs)))))
;; The elements of a large literal whose elements must evaluate in order: THUNKS
;; each evaluate a row of them and answer it as a vector (literals.clj
;; large-ordered-call).
(define (jolt-run-rows thunks)
  (let loop ((ts thunks) (acc '()))
    (if (null? ts)
        (reverse acc)
        (let* ((row ((car ts))) (n (vector-length row)))
          (let fill ((i 0) (acc acc))
            (if (fx=? i n) (loop (cdr ts) acc) (fill (fx+ i 1) (cons (vector-ref row i) acc))))))))
;; The one- and two-entry shapes are fixed arities so a dynamic literal of that
;; size ({:a x :b y}, the commonest) builds without a rest list.
(define jolt-hash-map
  (case-lambda
    (() empty-pmap)
    ((k v) (make-pmap (vector k v) 1))
    ((k1 v1 k2 v2)
     (if (jolt=2 k1 k2) (make-pmap (vector k1 v2) 1) (make-pmap (vector k1 v1 k2 v2) 2)))
    (kvs (kvs->jolt-hash-map kvs))))
;; array-map ctor: insertion-ordered (PersistentArrayMap, createAsIfByAssoc).
;; Never promotes — an explicit array-map stays an array map at any size.
(define (jolt-array-map-build kvs)
  (let ((n2 (length kvs)))
    (when (fxodd? n2) (odd-array-map-kvs-error kvs))
    (if (fx=? n2 0) empty-pmap (amap-slots->pmap (amap-from-kvs kvs (fxsra n2 1))))))
;; hash-map-build: CL function hash-map — always hash-ordered (JVM PersistentHashMap).
(define (jolt-hash-map-build kvs)
  (when (fxodd? (length kvs)) (odd-kvs-error kvs))
  ;; (hash-map) with no entries is {} on the JVM, an array map
  (if (null? kvs) empty-pmap (hash-from-kvs kvs)))

;; The pset record (m hasheq meta, chez-pset-v3) is defined in values.ss with
;; the other collection layouts; make-pset fills the hasheq and meta defaults.
(define (make-pset m) (%mk-pset m 0 jolt-nil))
;; sets are ALWAYS hash-ordered (JVM PersistentHashSet), backed by pmap in hash mode.
(define empty-pset (make-pset empty-pmap-hash))   ; sets are ALWAYS hash-ordered (JVM PersistentHashSet)

;; A set's private backing map has no user metadata. Its slot can carry a
;; proof established on writes without changing either image record layout.
;; Maps recovered from unverified sources start without the proof. A stable
;; member has immutable hashing and equality, which is reflexive and never
;; calls extensions even when compared with another kind of stable member.
(define stable-set-marker (list 'stable-set))
(define (stable-set-map? m)
  (or (eq? (pmap-meta m) stable-set-marker) (fxzero? (pmap-cnt m))))
(define (make-proved-pset m stable?) ; m is a fresh private backing map
  ;; Write the slot either way: a proof must never ride along on a map
  ;; derived from a proved one, whatever pmap-assoc does with meta.
  (pmap-meta-set! m (if stable? stable-set-marker jolt-nil))
  (make-pset m))
(define (pset-conj s e)
  (let ((m (pset-m s)))
    ;; as on the JVM an empty set is not asked, so E is hashed once
    (if (and (fx>? (pmap-cnt m) 0) (pmap-contains? m e)) s
        (let ((next (pmap-assoc m e e)))
          (if (eq? m next) (make-pset next)
              (make-proved-pset next (and (stable-set-map? m) (stable-hamt-key? e))))))))
;; a miss answers s itself, as PersistentHashSet.disjoin does (and pset-conj on a
;; hit): no allocation, and (identical? s (disj s x)) is how a caller sees the miss
(define (pset-disj s e)
  (let* ((m (pset-m s)) (next (pmap-dissoc m e)))
    (if (eq? next m) s
        (begin
          (when (eq? (pmap-meta m) stable-set-marker)
            (pmap-meta-set! next stable-set-marker))
          (make-pset next)))))
(define (pset-contains? s e) (pmap-contains? (pset-m s) e))
;; A lookup answers with the element the set HOLDS, not with the equal probe key
;; it was handed — only the stored one carries the element's metadata, and callers
;; read it (farolero's return-from derefs (:on-stack? (meta block))). pset-conj
;; stores each element as both key and value, so the backing map's value IS that
;; element.
(define (pset-get s e default)
  (if (fx=? (pmap-cnt (pset-m s)) 0)
      default
      (pmap-get (pset-m s) e default)))
(define (pset-count s) (pmap-cnt (pset-m s)))
(define (pset-fold s proc acc) (pmap-fold (pset-m s) (lambda (k v a) (proc k a)) acc))
;; Fold over the stored (element . lookup-value) PAIRS. The two are normally the
;; same element, but a transient conj! of an element equal to one already in keeps
;; the old key and stores the new value (JVM ATransientSet.conj = impl.assoc(v,v)),
;; and persistent! carries that split through — so (seq s) yields the first and
;; (get s k) the second. Anything that REBUILDS a set element-by-element loses the
;; split and silently collapses get onto seq's element; the image walker rebuilds,
;; hence these two.
(define (pset-fold-pairs s proc acc) (pmap-fold (pset-m s) proc acc))
(define (pset-from-pairs pairs)   ; pairs: list of (key . lookup-value)
  (make-pset (fold-left (lambda (m p) (pmap-put-hash m (car p) (cdr p))) empty-pmap-hash pairs)))
(define (jolt-hash-set . xs) (list->jolt-hash-set xs))
(define (list->jolt-hash-set xs) (let loop ((s empty-pset) (xs xs)) (if (null? xs) s (loop (pset-conj s (car xs)) (cdr xs)))))

;; Trie subtraction is valid only after both maps are proved stable. Pointer
;; identity is no proof of membership for a NaN or collection holding one.
;; Unknown members can also run code during the baseline's hashing or equality.
;; In either case we must decline before bypassing any lookup or deletion.
;;
;; The walk reads the node layout directly (an entry bitmap and a branch
;; bitmap, see hnode above). A fragment's result is #f (nothing left), an entry
;; as a (key . value) pair, or a branch (an hnode or hcoll).
(define (hnode-empty? nd)
  (and (hamt=? 0 (hnode-dmap nd)) (hamt=? 0 (hnode-nmap nd))))

;; Checking at most the 32 aligned root fragments can reject independently
;; built sets before walking either trie. Entry identity alone is a weak
;; predictor, so only a shared branch node counts.
(define (shared-set-root-child? left right)
  (let ((lnm (hnode-nmap left)) (rnm (hnode-nmap right))
        (la (hnode-arr left)) (ra (hnode-arr right)))
    (let loop ((bits (hamt-and lnm rnm)))
      (and (not (hamt=? bits 0))
           (let* ((bit (hamt-low-bit bits))
                  (child (vector-ref la (hamt-branch-slot la lnm bit))))
             (or (and (hnode? child)
                      (eq? child (vector-ref ra (hamt-branch-slot ra rnm bit))))
                 (loop (hamt-sub bits bit))))))))

;; No cached size on an hnode. Count only retained branches, without copying
;; them or visiting any descendants of discarded shared nodes.
(define (set-child-size child)
  (cond ((hnode? child)
         (let* ((arr (hnode-arr child)) (base (fx* 2 (hamt-popcount (hnode-dmap child)))))
           (let loop ((i (fx- (vector-length arr) 1)) (n (hamt-popcount (hnode-dmap child))))
             (if (fx<? i base) n
                 (loop (fx- i 1) (fx+ n (set-child-size (vector-ref arr i))))))))
        ((hcoll? child) (length (hcoll-alist child)))
        (else 1)))

;; is k in the branch b (an hnode one level down, or a bucket)?
(define (set-branch-contains? b shift k)
  (if (hnode? b)
      (node-entry b shift (key-hash k) k)
      (assoc-jolt k (hcoll-alist b))))

;; a bucket minus the keys `contains?` answers for; one survivor becomes an entry
(define (set-bucket-difference left contains?)
  (let loop ((entries (hcoll-alist left)) (kept '()) (n 0) (changed? #f))
    (cond
      ((null? entries)
       (values (cond ((not changed?) left)
                     ((fxzero? n) #f)
                     ((fx=? n 1) (car kept))
                     (else (make-hcoll (hcoll-hash left) (reverse kept))))
               n))
      ((contains? (caar entries))
       (loop (cdr entries) kept n #t))
      (else
       (loop (cdr entries) (cons (car entries) kept) (fx+ n 1) changed?)))))

;; A node branch minus a few keys (the other side's entry or bucket here). A
;; bucket may contain distinct hashes with the same prefix, so each key uses
;; its own hash; stop once the branch is exhausted.
(define (set-branch-difference left keys shift)
  (let ((removed (box #f)))
    (let loop ((node left) (keys keys))
      (cond ((hnode-empty? node) (values #f 0))
            ((null? keys) (values node (set-child-size node)))
            (else (loop (node-dissoc node shift (key-hash (car keys)) (car keys) removed)
                        (cdr keys)))))))

;; left branch lb against right branch rb, both one level down (at shift)
(define (set-child-difference lb rb shift)
  (cond ((eq? lb rb) (values #f 0))
        ((hnode? lb)
         (if (hnode? rb)
             (set-node-difference lb rb shift)
             (set-branch-difference lb (map car (hcoll-alist rb)) shift)))
        (else (set-bucket-difference lb (lambda (k) (set-branch-contains? rb shift k))))))

(define (set-node-difference left right shift)
  (let* ((ldm (hnode-dmap left)) (lnm (hnode-nmap left)) (la (hnode-arr left))
         (rdm (hnode-dmap right)) (rnm (hnode-nmap right)) (ra (hnode-arr right))
         (down (fx+ shift 5)))
    (if (hamt=? 0 (hamt-and (hamt-ior ldm lnm) (hamt-ior rdm rnm)))
        (values left (set-child-size left))
        ;; ents: kept entries' slots, reversed; brs: kept branches, highest
        ;; fragment first (the order they sit in the array)
        (let loop ((rem (hamt-ior ldm lnm)) (di 0) (ni (fx- (vector-length la) 1))
                   (dm 0) (nm 0) (ents '()) (brs '()) (n 0) (changed? #f))
          (if (hamt=? 0 rem)
              (values (cond ((not changed?) left)
                            ((and (hamt=? 0 dm) (hamt=? 0 nm)) #f)
                            (else (make-hnode dm nm (list->vector (append (reverse ents) brs)))))
                      n)
              (let* ((bit (hamt-low-bit rem)) (rest (hamt-and rem (hamt-sub rem 1))))
                (define (keep-result kept size di ni changed?)
                  (cond ((not kept) (loop rest di ni dm nm ents brs n #t))
                        ((pair? kept)
                         (loop rest di ni (hamt-ior dm bit) nm (cons (cdr kept) (cons (car kept) ents))
                               brs (fx+ n size) changed?))
                        (else (loop rest di ni dm (hamt-ior nm bit) ents (cons kept brs)
                                    (fx+ n size) changed?))))
                (if (not (hamt=? 0 (hamt-and ldm bit)))
                    ;; left holds an entry here
                    (let* ((lk (vector-ref la di)) (lv (vector-ref la (fx+ di 1)))
                           (gone? (cond ((not (hamt=? 0 (hamt-and rdm bit)))
                                         (jolt=2 lk (vector-ref ra (fx* 2 (hamt-arr-index rdm bit)))))
                                        ((not (hamt=? 0 (hamt-and rnm bit)))
                                         (set-branch-contains? (vector-ref ra (hamt-branch-slot ra rnm bit)) down lk))
                                        (else #f))))
                      (if gone?
                          (loop rest (fx+ di 2) ni dm nm ents brs n #t)
                          (loop rest (fx+ di 2) ni (hamt-ior dm bit) nm (cons lv (cons lk ents)) brs (fx+ n 1) changed?)))
                    ;; left holds a branch here
                    (let ((lb (vector-ref la ni)))
                      (let-values (((kept size)
                                    (cond ((not (hamt=? 0 (hamt-and rdm bit)))
                                           (let ((rk (vector-ref ra (fx* 2 (hamt-arr-index rdm bit)))))
                                             (if (hnode? lb)
                                                 (set-branch-difference lb (list rk) down)
                                                 (set-bucket-difference lb (lambda (k) (jolt=2 k rk))))))
                                          ((not (hamt=? 0 (hamt-and rnm bit)))
                                           (set-child-difference lb (vector-ref ra (hamt-branch-slot ra rnm bit)) down))
                                          (else (values lb (set-child-size lb))))))
                        (keep-result kept size di (fx- ni 1) (or changed? (not (eq? kept lb)))))))))))))

(define (jolt-try-set-difference s1 s2 drop-member)
  ;; Compare the actual callback selected by the caller against the host's
  ;; built-in procedure. Looking up the Var's root here would miss bindings.
  (if (and (eq? drop-member jolt-disj) (pset? s1) (pset? s2))
      (let* ((m1 (pset-m s1)) (m2 (pset-m s2))
             (l (pmap-root m1)) (r (pmap-root m2))
             (n1 (pmap-cnt m1)) (n2 (pmap-cnt m2)))
        (cond
          ((and (eq? l r) (stable-set-map? m1) (stable-set-map? m2))
           (if (fxzero? n1) s1
               (meta-carry s1 (make-pset (make-pmap empty-hnode 0)))))
          ;; Keep work proportional to the side the right reduction walks.
          ;; A much larger left side can leave a large result to count.
          ((and (fx>=? n2 32) (fx<=? n2 n1) (fx<=? (fx- n1 n2) (fxquotient n2 2))
                (stable-set-map? m1) (stable-set-map? m2) (shared-set-root-child? l r))
           (let-values (((root n) (set-node-difference l r 0)))
             (if (eq? root l) s1
                 (meta-carry s1 (make-proved-pset (make-pmap (or root empty-hnode) n) #t)))))
          (else jolt-nil)))
      jolt-nil))

;; A literal whose keys or elements are not all distinct constants is built
;; through these: the JVM builds it with createWithCheck, so keys that turn out
;; equal at run time throw IllegalArgumentException naming one of them. An array
;; map takes each key and looks for it further on, so it names the first key that
;; comes again; a set or a hash map adds them in turn (LATER? #t), so it names
;; the first element an earlier one equals: [a b b a] is a for one, b for the other.
;; ((let [x 1 y 1] #{x y}) is "Duplicate key: 1".) The check is a count compare;
;; only a literal that did collapse pays for finding the key.
(define (literal-duplicate-key xs stride later?)
  (define (in? k ys stop)
    (and (not (eq? ys stop)) (or (jolt=2 k (car ys)) (in? k (list-tail ys stride) stop))))
  (let loop ((ys xs))
    (if (if later? (in? (car ys) xs ys) (in? (car ys) (list-tail ys stride) '()))
        (throw-jvm (quote IllegalArgumentException)
                   (string-append "Duplicate key: " (java-string-of (car ys))))
        (loop (list-tail ys stride)))))
(define (kvs->jolt-hash-map-checked kvs)
  (let ((n2 (length kvs)))
    (when (fxodd? n2) (odd-kvs-error kvs))
    (let* ((n (fxsra n2 1))
           (array? (pam-literal-kvs? kvs n))
           (m (if array?
                  (amap-slots->pmap (amap-from-kvs kvs n))
                  (hash-from-kvs kvs))))
      (if (fx=? (pmap-cnt m) n) m (literal-duplicate-key kvs 2 (not array?))))))
(define jolt-hash-map-checked
  (case-lambda
    ((k1 v1 k2 v2)
     (if (jolt=2 k1 k2)
         (literal-duplicate-key (list k1 v1 k2 v2) 2 #f)
         (make-pmap (vector k1 v1 k2 v2) 2)))
    (kvs (kvs->jolt-hash-map-checked kvs))))
(define (jolt-hash-set-checked . xs) (list->jolt-hash-set-checked xs))
;; A small set literal often fits entirely in the root. In data.csv the
;; separator and quote are locals, so the writer builds such a set per cell.
;; Distinct root bits prove distinct keys. Remember each bit on the stack,
;; then fill the one fresh array in hash order on the way back. Only inspect
;; keys whose hash cannot call user code, so a retry repeats no effects.
(define (literal-set-root xs dm)
  (cond
    ((null? xs) (make-hnode dm 0 (make-vector (fx* 2 (hamt-popcount dm)))))
    ((stable-hamt-key? (car xs))
     (let* ((k (car xs)) (bit (hamt-bitpos (key-hash k) 0)))
       (and (hamt=? 0 (hamt-and dm bit))
            (let ((root (literal-set-root (cdr xs) (hamt-ior dm bit))))
              (when root
                (let ((arr (hnode-arr root))
                      (i (fx* 2 (hamt-arr-index (hnode-dmap root) bit))))
                  (vector-set! arr i k)
                  (vector-set! arr (fx+ i 1) k)))
              root))))
    (else #f)))
(define (list->jolt-hash-set-checked xs)
  (let ((root (and (pair? xs) (literal-set-root xs 0))))
    (if root
        (make-proved-pset (make-pmap root (hamt-popcount (hnode-dmap root))) #t)
        (let loop ((s empty-pset) (ys xs) (n 0))
          (if (null? ys)
              (if (fx=? (pset-count s) n) s (literal-duplicate-key xs 1 #t))
              (loop (pset-conj s (car ys)) (cdr ys) (fx+ n 1)))))))

;; ============================================================================
;; leaf ops the emitter lowers core/clojure fns to (mirrors native-ops)
;; ============================================================================
;; ---- conj arms: host types register here instead of set!-wrapping jolt-conj1 ----
(define jolt-conj1-arms '())
(define (register-conj-arm! pred handler)
  (set! jolt-conj1-arms (cons (cons pred handler) jolt-conj1-arms)))

;; (f k v acc) over every entry of `x`, in x's own seq order. Each element must be
;; a map entry (a MapEntry or a host Map$Entry) — the JVM casts to
;; java.util.Map$Entry here and this reports the same failure.
;; jolt-seq / seq-first / seq-more live in seq.ss, which rt.ss loads after this
;; file; forward references resolved at call time (cf. jolt-get-dispatch).
(define (fold-map-entries x f acc)
  (let loop ((s (jolt-seq x)) (acc acc))
    (if (jolt-nil? s)
        acc
        (let ((e (seq-first s)))
          (cond
            ;; a MapEntry, not any pair: each element is cast to Map$Entry, so a
            ;; plain [k v] vector here is the ClassCastException
            ((jolt-map-entry? e)
             (loop (seq-step s) (f (pvec-nth-d e 0 jolt-nil) (pvec-nth-d e 1 jolt-nil) acc)))
            ((jolt-host-entry e)
             => (lambda (kv) (loop (seq-step s) (f (car kv) (cdr kv) acc))))
            ;; the cast lets null through and getKey fails on it
            ((jolt-nil? e)
             (throw-jvm (quote NullPointerException) "nil where a java.util.Map$Entry is required"))
            (else
              (jolt-throw
               (jolt-host-throwable
                "java.lang.ClassCastException"
                (string-append "class " (guard (c (#t "?")) (jolt-class-label e))
                               " cannot be cast to class java.util.Map$Entry")))))))))
(define (conj-map-entries m x) (fold-map-entries x (lambda (k v acc) (pmap-assoc acc k v)) m))

(define (jolt-conj1 coll x)
  (cond ((pvec? coll) (pvec-conj coll x))   ; nil is a valid vector/set element
        ((pset? coll) (pset-conj coll x))
        ;; a list/seq conjs by PREPENDING (seq.ss: cseq / empty-list). conj onto a
        ;; list stays a list, conj onto a lazy/realized seq yields a seq cell (a
        ;; Cons) — list?-preserving.
        ((cseq? coll) (if (cseq-list? coll) (cseq-list x coll) (cseq-realized x coll)))
        ((empty-list-t? coll) (cseq-list x jolt-nil))
        ;; conj onto a map takes a map ENTRY, a [k v] pair, or anything that seqs
        ;; INTO entries — which is what makes a record, a sorted map, another
        ;; native map and a bare seq of entries all work, since each of those seqs
        ;; into entries. Same shape as the JVM's APersistentMap.cons: the entry and
        ;; vector cases, then RT.seq and assoc each entry in turn. Asking "does it
        ;; seq into entries" rather than "is it one of the map types I know" is
        ;; what keeps conj from disagreeing with map? about what a map is: a record
        ;; answers true to map? and used to be rejected here.
        ((pmap? coll)
         (cond ((jolt-nil? x) coll)                                   ; (conj m nil) = m
               ;; onto an empty map the answer IS x, as a map without x's own
               ;; metadata: (merge nil m) is (conj {} m), once per symbol tools.reader
               ;; reads. The caller carries coll's metadata (meta-carry-conj).
               ;; Only where assoc'ing x's entries in turn builds the same kind of
               ;; map in the same order: both hashed, or both arrays small enough
               ;; that no assoc promotes (an empty hash map stays hashed, and a big
               ;; array map promotes on the JVM)
               ((and (pmap? x) (fx=? 0 (pmap-cnt coll)) (eq? (pmap-meta x) jolt-nil)
                     (if (pmap-array? coll)
                         (and (pmap-array? x) (fx<=? (pmap-cnt x) array-map-limit))
                         (not (pmap-array? x))))
                x)
               ((pmap? x) (pmap-fold-fwd x (lambda (k v m) (pmap-assoc m k v)) coll))   ; fast path, same rule
               ;; a vector on the right is one ENTRY, so it must be a pair — never
               ;; a sequence of entries. The JVM says so by name.
               ((pvec? x)
                (if (fx=? 2 (pvec-count x))
                    (pmap-assoc coll (pvec-nth-d x 0 jolt-nil) (pvec-nth-d x 1 jolt-nil))
                    (throw-jvm (quote IllegalArgumentException) "Vector arg to map conj must be a pair")))
               ((jolt-host-entry x) => (lambda (kv) (pmap-assoc coll (car kv) (cdr kv))))
               ;; jolt-seq raises the JVM's own "Don't know how to create ISeq
               ;; from: X" for a value that is not seqable at all.
               (else (conj-map-entries coll x))))
        ;; a plain defrecord answers from its slots ahead of the arm walk
        ;; (records-coll.ss jrec-plain?, loaded later — resolved at call time;
        ;; jrec? first so nothing reaches it before a record can exist)
        ((and (jrec? coll) (jrec-plain? coll)) (jrec-plain-conj coll x))
        (else (let loop ((as jolt-conj1-arms))
                (cond ((null? as)
                       (cond ((rec-coll-method coll "cons") => (lambda (m) (jolt-invoke m coll x)))
                             ((reify-coll-method coll "clojure.lang.IPersistentCollection" "cons")
                              => (lambda (m) (jolt-invoke m coll x)))
                             (else (iface-refuse coll "clojure.lang.IPersistentCollection" "cons"))))
                      (((caar as) coll) ((cdar as) coll x))
                      (else (loop (cdr as))))))))
;; (conj) -> []; (conj nil a b ...) builds a list (conj prepending -> (b a)).
;; Multi-arg conj (2 and 3 elements, the common multi-arg call shapes)
;; takes a single-copy fast path on persistent vectors when the tail has room,
;; using sa-vector-append (block copy, no zero-fill or barriered loop) and
;; preserving pv-derived-ent (MapEntry decays to plain vector, SubVector stays
;; subvec) and pvec-meta directly. Also ships a 1-element clause for
;; value-position callers (swap!/update). Non-vector receivers and tail-full
;; vectors fall back through chained jolt-conj1 / pvec-conj with a single
;; meta-carry-conj (identical to the variadic fold-left).
;; (conj-fold f acc x ...) is the left fold (f (f acc x1) x2) ...
(define-syntax conj-fold
  (syntax-rules ()
    ((_ f acc) acc)
    ((_ f acc x rest ...) (conj-fold f (f acc x) rest ...))))
;; store x ... into out from slot i on
(define-syntax conj-put!
  (syntax-rules ()
    ((_ out i) (if #f #f))
    ((_ out i x rest ...)
     (begin (sa-uvector-set! out i x) (conj-put! out (sa-ufx+ i 1) rest ...)))))
;; One body for the 2- and 3-element clauses: n is the element count and pad
;; the n-slot pad vector.
(define-syntax conj-many
  (syntax-rules ()
    ((_ coll n pad x ...)
     (if (pvec? coll)
         (let* ((tail (pvec-tail coll)) (tl (vector-length tail)))
           (if (fx<=? tl (fx- 32 n))
               (%mk-pvec (fx+ (pvec-cnt coll) n) (pvec-shift coll) (pvec-root coll)
                         (if (fx=? tl 0)
                             (vector x ...)
                             (let ((out (sa-vector-append tail pad)))
                               (conj-put! out tl x ...)
                               out))
                         (pv-derived-ent coll) 0 (pvec-meta coll))
               (meta-carry-conj coll (conj-fold pvec-conj coll x ...))))
         (if (jolt-nil? coll)
             (conj-fold jolt-conj1 jolt-empty-list x ...)
             (meta-carry-conj coll (conj-fold jolt-conj1 coll x ...)))))))
(define jolt-conj
  (case-lambda
    ((coll a b) (conj-many coll 2 vec-pad-2 a b))
    ((coll x)
     (if (jolt-nil? coll)
         (jolt-conj1 jolt-empty-list x)
         (meta-carry-conj coll (jolt-conj1 coll x))))
    ((coll a b c) (conj-many coll 3 vec-pad-3 a b c))
    ((coll) coll)
    (() (jolt-vector))
    ((coll . xs)
     (if (jolt-nil? coll)
         (fold-left jolt-conj1 jolt-empty-list xs)
         (meta-carry-conj coll (fold-left jolt-conj1 coll xs))))))
(define jolt-conj2 (lambda (coll x)
  (if (jolt-nil? coll)
      (jolt-conj1 jolt-empty-list x)
      (meta-carry-conj coll (jolt-conj1 coll x)))))

;; A host shim registers a type's get via register-get-arm! (handler: (coll k d) ->
;; value) instead of set!-wrapping jolt-get — disjoint coll types, checked before the
;; base map/set/vec/string cases (cf. register-hash-arm!).
;; Shared probe values for the collection fast paths. Built on demand, not at
;; load: jolt-empty-list and list->cseq come from seq.ss and make-jrec from
;; records.ss, both of which rt.ss loads after this file. Every arm registers
;; later still. See reject-fast-type-claim! (values.ss) for why each registry
;; passes its own subset rather than sharing one list — jolt-get answers records
;; but not strings, count/empty/seq answer strings but not records.
(define (probe-pvec) (jolt-vector))
(define (probe-pmap) (jolt-hash-map))
(define (probe-pset) empty-pset)
(define (probe-cseq) (list->cseq (list 1)))
;; Spliced, not listed: records.ss builds jrec-fast-type-probe well after
;; transients.ss has already registered a get arm, so before that point there is
;; simply no record to probe against.
(define (probe-jrecs)
  (probe-if-available (lambda () jrec-fast-type-probe)))
(define (probe-transients)
  (probe-if-available (lambda () (jolt-transient-new empty-pmap))))

(define (get-fast-probes)
  (append (list (probe-pmap) (probe-pvec) (probe-pset) "s" jolt-nil (keyword #f "k") 1 1.5)
          (probe-jrecs)
          (probe-transients)))
(define (get-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who pred (get-fast-probes) "the jolt-get fast path"))
(define jolt-get-arms '())
(define (register-get-arm! pred handler)
  (get-arm-reject-fast-type! 'register-get-arm! pred)
  (set! jolt-get-arms (cons (cons pred handler) jolt-get-arms)))
;; At the END of the walk: for a family of rare values whose arm should not add
;; its predicate to every common one's lookup (the arms run newest first).
(define (register-get-arm-last! pred handler)
  (get-arm-reject-fast-type! 'register-get-arm-last! pred)
  (set! jolt-get-arms (append jolt-get-arms (list (cons pred handler)))))
(define (jolt-get-base coll k d)
  (cond ((pmap? coll) (pmap-get coll k d))
        ((pset? coll) (pset-get coll k d))
        ((pvec? coll) (pvec-get coll k d))
        ((string? coll) (let ((i (num-key-index k)))
                          (if (and i (fx>=? i 0) (fx<? i (string-length coll))) (string-ref coll i) d)))
        (else d)))
;; A keyword-invoke SITE's cell: the slot index its key was last found at in
;; an array-mode map. Every map one literal builds is record-shaped — the same
;; key sits at the same slot — so the site's next lookup is one eq? and one
;; vector-ref instead of amap-index's scan (2 ns against 6-11 for ten keys), the
;; shape of a monomorphic inline cache with the slot standing in for the hidden
;; class. It only ever shortcuts a HIT: a different map at the site, or the key
;; at another slot, misses the eq? and takes the scan, which re-primes the cell.
;; The cell is a fixnum in a one-slot vector, hoisted once per site by the
;; emitter (backend_scheme.clj, the :keyword ifn kind); a racing write from
;; another thread is a fixnum either way, so the worst concurrent outcome is a
;; miss. A hash-mode map, a record, nil and every other receiver keep jolt-get's
;; path, so what the site answers is exactly what jolt-get answers.
;; Slots 1 and 2 are the record half of the site, Clojure's KeywordLookupSite.
;; An entry is (descriptor . field-slot) for a record type that answers k from a
;; field, or #(descriptor) for one that has no field for it (the extension map
;; and the type's own lookup answer then, without scanning the fields again; a
;; pair would be taken for a field's slot by Chez's open-coded hit, rt.ss
;; jolt-kw-get-site/i, which tests pair?). Slot 1 is the first type the site
;; saw, read by that open-coded hit; slot 2 holds up to jolt-kw-site-poly more,
;; as an immutable vector of entries, or #t once the site has seen more types
;; than that. Clojure's callsites do the same: a chain of up to 8 class checks,
;; then the plain RT.get.
;;
;; Slot 1 used to be REPLACED on every miss, so a site that alternated between
;; two record types re-primed on each call -- a field-index scan, a cons and a
;; store -- and answered (:x r) in 68 ns against 4 for one type and 34 for no
;; cache at all. Now a miss adds an entry until the site is megamorphic, where
;; it stops caching and allocating and answers through jrec-ref. Entries are
;; replaced whole, never mutated, so a racing reader never pairs one type's
;; descriptor with another's slot; a racing writer can drop an entry, which is
;; one more miss. Only a defrecord's slot is cached: a record's field-first
;; lookup is fixed for the life of its descriptor (a redefinition makes a new
;; descriptor, which misses), and a bare deftype has no field-first lookup at
;; all (records.ss jrec-ref).
(define jolt-kw-site-poly 3)
(define (jolt-kw-site) (make-vector 3 0))
(define (jolt-kw-entries-add x e)
  (let* ((n (vector-length x)) (v (make-vector (fx+ n 1) e)))
    (do ((j 0 (fx+ j 1))) ((fx=? j n) v) (vector-set! v j (vector-ref x j)))))
(define (jolt-kw-rec-get m k site d)
  (let* ((desc (jrec-desc m))
         (n (vector-length site))
         (c (if (fx>? n 1) (vector-ref site 1) 0)))
    ;; the hit tests are spelled out, not shared helpers: two calls were 4 ns
    ;; on an absent-key hit
    (cond
      ((and (pair? c) (eq? (car c) desc)) (jrec-field-ref m (cdr c)))
      ((and (vector? c) (eq? (vector-ref c 0) desc)) (jrec-ref-slow m k d))
      (else
        (let ((x (if (fx>? n 2) (vector-ref site 2) 0)))
          (let scan ((j 0))
            (cond
              ((and (vector? x) (fx<? j (vector-length x)))
               (let ((e (vector-ref x j)))
                 (cond ((pair? e) (if (eq? (car e) desc) (jrec-field-ref m (cdr e)) (scan (fx+ j 1))))
                       ((eq? (vector-ref e 0) desc) (jrec-ref-slow m k d))
                       (else (scan (fx+ j 1))))))
              ;; megamorphic: the record's own lookup, nothing remembered
              ((eq? x #t) (jrec-ref m k d))
              (else
               (let* ((rec? (jrec-record? m))
                      (i (and rec? (jrec-field-index m k))))
                 (when (and (fx>? n 1) rec? (not (eq? k jolt-deftype-kw)))
                   (let ((e (if i (cons desc i) (vector desc))))
                     (cond ((eqv? c 0) (vector-set! site 1 e))
                           ((fx<=? n 2))
                           ((eqv? x 0) (vector-set! site 2 (vector e)))
                           ((fx<? (vector-length x) jolt-kw-site-poly)
                            (vector-set! site 2 (jolt-kw-entries-add x e)))
                           (else (vector-set! site 2 #t)))))
                 ;; a key no field holds: the record's own lookup, not the
                 ;; whole get dispatch again
                 (if i (jrec-field-ref m i) (jrec-ref m k d)))))))))))
(define (jolt-kw-get-site* m k site d)
  (if (pmap? m)
      (let ((root (pmap-root m)))
        (if (hnode? root)
            (pmap-fast-get m k d)
            (let ((i (sa-uvector-ref site 0)) (n (vector-length root)))
              (if (and (fx<? i n) (eq? (sa-uvector-ref root i) k))
                  (sa-uvector-ref root (sa-ufx+ i 1))
                  ;; unchecked like amap-index: i steps by 2 below n, and slot
                  ;; i+1 exists whenever slot i holds a key
                  (let lp ((j 0))
                    (cond ((sa-ufx>=? j n) d)
                          ((eq? (sa-uvector-ref root j) k)
                           (sa-uvector-set! site 0 j)
                           (sa-uvector-ref root (sa-ufx+ j 1)))
                          (else (lp (sa-ufx+ j 2)))))))))
      (if (jrec? m) (jolt-kw-rec-get m k site d) (jolt-get-dispatch m k d))))
(define jolt-kw-get-site
  (case-lambda
    ((m k site) (jolt-kw-get-site* m k site jolt-nil))
    ((m k site d)
     (if (and (eq? d jolt-nil) (not (pmap? m)))
         (jolt-kw-get-nil-default m k site)
         (jolt-kw-get-site* m k site d)))))

;; jrec? / jrec-ref live in records.ss (loaded later); these are forward references
;; resolved at call time. Check concrete types first, then records, then arms.
(define (jolt-get-dispatch coll k d)
  (cond ((pmap? coll) (pmap-fast-get coll k d))
        ;; (get nil k) is the default, and a keyword or a get on a nil map is
        ;; common (rewrite-clj's (:delimiter context) on a top-level form's nil
        ;; context): it walked every registered arm first, 90 ns against the
        ;; JVM's 6 (#1713). No arm may claim nil (get-fast-probes).
        ((eq? coll jolt-nil) d)
        ((pvec? coll) (pvec-get coll k d))
        ((pset? coll) (pset-get coll k d))
        ((jrec? coll) (jrec-ref coll k d))
        ;; a string answers here, not after every registered arm's predicate:
        ;; no arm may claim one (get-fast-probes), so the order is free
        ((string? coll) (jolt-get-base coll k d))
        ;; transients (t-get in transients.ss, loaded later): answered here
        ;; instead of walking every registered arm (no arm may claim one).
        ((jolt-transient? coll) (t-get coll k d))
        ;; a keyword or a number is not a lookup on either host (RT.getFrom
        ;; answers null), and a type checker asks one for a field it lacks on
        ;; every node ((get :long :vec), types/lattice.clj): answered here, not
        ;; after every arm's predicate. No arm may claim one (get-fast-probes).
        ((or (keyword? coll) (fixnum? coll) (flonum? coll)) d)
        (else (let loop ((as jolt-get-arms))
                (cond ((null? as) (jolt-get-base coll k d))
                      (((caar as) coll) ((cdar as) coll k d))
                      (else (loop (cdr as))))))))
(define jolt-get
  (case-lambda
    ;; pmap is the dominant receiver: keep its path to one call (the arm holds
    ;; the pmap? test inline; everything else pays jolt-get-dispatch's walk).
    ((coll k)
     (if (pmap? coll) (pmap-fast-get coll k jolt-nil) (jolt-get-dispatch coll k jolt-nil)))
    ;; a nil default given is still a default: a type's own valAt sees which of
    ;; the two was called (records-dispatch.ss)
    ((coll k d)
     (cond ((pmap? coll) (pmap-fast-get coll k d))
           ((and (eq? d jolt-nil) (not (pvec? coll))) (jolt-get-nil-default coll k))
           (else (jolt-get-dispatch coll k d))))))

;; A deftype implementing a clojure.lang collection interface (Indexed/Counted/
;; Associative/ILookup/ISeq/IPersistentCollection) carries the interface method
;; as an inline impl; the core collection fns fall back to it. find-method-any-
;; protocol / jolt-invoke load later — resolved at call time.
(define (rec-coll-method coll name)
  (and (jrec? coll) (jrec-method coll name)))

;; COLL has no METHOD of IFACE, which the op calls: a type that declares the
;; interface left the method abstract, any other is a failed cast to it.
(define (iface-refuse coll iface method)
  (when (declares-iface? coll iface) (abstract-method-throw coll method))
  (jolt-throw (jolt-host-throwable "java.lang.ClassCastException"
                (string-append "class " (guard (e (#t "?")) (jolt-class-label coll))
                               " cannot be cast to class " iface))))

;; RT.nth / RT.count word their refusal off getClass().getSimpleName(), not the
;; canonical name — "Keyword", not "clojure.lang.Keyword"; "core$inc", not
;; "clojure.core$inc" (a fn class is top level, so only the package is stripped),
;; and "SubList", not "AbstractList$SubList" (a nested class).
;; hsc-simple-name (java/class-model.ss) is that rule, resolved at call time
;; the way jolt-class-name below it already is. A type that declares the interface
;; (Counted, Indexed) without the method WHO is called on it, abstract.
(define (unsupported-on-type who coll)
  (when (declares-iface? coll (if (string=? who "count") "clojure.lang.Counted" "clojure.lang.Indexed"))
    (abstract-method-throw coll who))
  (throw-jvm (quote UnsupportedOperationException)
             (string-append who " not supported on this type: "
                            (hsc-simple-name (jolt-class-label coll)))))
;; RT.nthFrom reads a RandomAccess List by the list's own get, whatever type it
;; is: a deftype, a reify or a proxy that says it is one (self-random-access?,
;; records-coll.ss). jolt's own java.util Lists never get this far:
;; java/host-static-classes.ss.
;; Installed by java/host-static.ss so collections.ss does not forward-reference
;; jhost record ops (recordinline) or record-method-dispatch (parkcheck).
(define jolt-host-list-get (lambda (d i) (jolt-nth d i)))
;; A proxy that leaves get to the List it extends is read through its delegate.
(define (list-get coll i)
  (cond ((iface-method coll "get" 2) => (lambda (m) (jolt-invoke m coll i)))
        ((reify-delegate coll)
         => (lambda (d)
              (cond ((iface-method d "get" 2) => (lambda (m) (jolt-invoke m d i)))
                    (else (jolt-host-list-get d i)))))
        (else (abstract-method-throw coll "get"))))
;; RT.nthFrom casts a RandomAccess to List: a RandomAccess that does not also
;; implement List is a ClassCastException, not an abstract get().
(define (random-access-list! coll)
  (if (rd-instance-of? "java.util.List" coll)
      coll
      (jolt-checkcast "java.util.List" coll)))
(define (list-size coll)
  (cond ((iface-method coll "size" #f) => (lambda (m) (jnum->exact (jolt-invoke m coll))))
        (else (jolt-count coll))))
(define jolt-nth
  (case-lambda
     ((coll i0)
      (let ((i (->idx i0)))
        (cond ((pvec? coll) (pvec-nth! coll i))
              ;; pvec is the dominant receiver (every vector destructure lowers to nth);
              ;; keep it first so a destructure pays one call, not the walk below.
              ;; Every other receiver casts the index first, as RT.intCast does.
              ((begin (index-int-check! i) #f) #f)
              ((jolt-nil? coll) jolt-nil)          ; RT.nth(nil, i) is nil at any index
              ((string? coll) (if (and (fx>=? i 0) (fx<? i (string-length coll))) (string-ref coll i)
                                  (jolt-throw (jolt-host-throwable "java.lang.StringIndexOutOfBoundsException"
                                                                   (string-append "Index " (number->string i)
                                                                                  " out of bounds for length "
                                                                                  (number->string (string-length coll)))))))
              ((or (cseq? coll) (empty-list-t? coll)) (seq-nth coll i #f jolt-nil))
              ((iface-method coll "nth" #f) => (lambda (m) (jolt-invoke m coll i)))
              ;; RT.nth reads a CharSequence by charAt once Indexed has missed —
              ;; own-charseq-method (records-coll.ss) resolves at call time.
              ((own-charseq-method coll "charAt") => (lambda (m) (jolt-invoke m coll i)))
              ((self-random-access? coll) (list-get (random-access-list! coll) i))
              ;; RT.nthFrom reads a Map.Entry: 0 is the key, 1 the value
              ((jolt-host-entry? coll)
               (case i ((0 1) (jolt-host-entry-ref coll i))
                 (else (throw-jvm 'IndexOutOfBoundsException jolt-nil))))
              ;; RT.nthFrom walks the seq of any other Sequential (a queue, an
              ;; eduction)
              ((or (jolt-sequential? coll) (self-sequential? coll)) (seq-nth coll i #f jolt-nil))
              (else (unsupported-on-type "nth" coll)))))
    ((coll i0 d)
     (let ((i (->idx i0)))
       (cond ((pvec? coll) (pvec-nth-cast-d coll i d))
             ;; notFound answers an out-of-range index, not one RT.intCast refuses
             ((begin (index-int-check! i) #f) #f)
             ((jolt-nil? coll) d)                 ; RT.nth(nil, i, notFound) is notFound
             ;; so is a negative index on anything but an Indexed type, before
             ;; RT.nthFrom looks at the type: (nth {:a 1} -1 :nf) is :nf, and a
             ;; lazy seq is not realized
             ((and (fx<? i 0) (not (iface-method coll "nth" #f))) d)
             ((string? coll) (if (and (fx>=? i 0) (fx<? i (string-length coll))) (string-ref coll i) d))
             ((or (cseq? coll) (empty-list-t? coll)) (seq-nth coll i #t d))
             ((iface-method coll "nth" #f) => (lambda (m) (jolt-invoke m coll i d)))
             ((own-charseq-method coll "charAt")
              => (lambda (m) (let ((n (jolt-count coll)))
                               (if (and (fx>=? i 0) (fx<? i n)) (jolt-invoke m coll i) d))))
             ((self-random-access? coll)
              (let ((coll (random-access-list! coll)))
                (if (fx<? i (list-size coll)) (list-get coll i) d)))
             ((jolt-host-entry? coll)
              (case i ((0 1) (jolt-host-entry-ref coll i)) (else d)))
             ((or (jolt-sequential? coll) (self-sequential? coll)) (seq-nth coll i #t d))
             ;; NOT (else d). RT.nth's notFound answers an out-of-range INDEX on a
             ;; type that HAS nth; a type with no nth raises here exactly as it does
             ;; in the two-arity above. Returning d instead turned "you cannot index
             ;; this" into "there is nothing at index 0" — which is how a vector
             ;; destructure of a set bound nil, and (distinct #{1 2 3}) answered
             ;; (nil 3 2), silently, instead of raising.
             (else (unsupported-on-type "nth" coll)))))))
;; The definition above, before the set! wraps that later files put around
;; jolt-nth: the outermost wrap (natives-array.ss) sends a string straight here,
;; since no wrap in between intercepts one.
(define jolt-nth-base jolt-nth)

;; a count is an exact integer (JVM parity: count returns a long). jolt= is
;; exactness-aware, so this must be exact to match an exact integer literal:
;; (= 2 (count m)) -> 2 vs exact 2 -> true.
;; Arm registry for host-type count extensions (lazyseq, sorted, queue, array, etc.)
;; A host shim registers its type's count via register-count-arm! instead of
;; set!-wrapping jolt-count (cf. register-hash-arm!). Arms dispatch newest-
;; registration-first, matching the precedence the set! chains had. The builtin
;; types stay inline in jolt-count itself, so the arm walk only runs for
;; extension types. jolt-seq / jolt-empty? / jolt-conj1 / jolt-nth /
;; jolt-contains? still use set! chains — migrate them to this registry the
;; same way when touched (each needs its own bench guard; seq is the hottest).
(define (count-fast-probes)
  (list (probe-pvec) (probe-pmap) (probe-pset) "s" jolt-nil jolt-empty-list (probe-cseq)))
(define (count-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who pred (count-fast-probes) "the jolt-count fast path"))
(define jolt-count-arms '())
(define (register-count-arm! pred handler)
  (count-arm-reject-fast-type! 'register-count-arm! pred)
  (set! jolt-count-arms (cons (cons pred handler) jolt-count-arms)))
;; At the END of the walk: for a family of rare values whose arm should not add
;; its predicate to every common one's lookup (the arms run newest first).
(define (register-count-arm-last! pred handler)
  (count-arm-reject-fast-type! 'register-count-arm-last! pred)
  (set! jolt-count-arms (append jolt-count-arms (list (cons pred handler)))))
;; What answers a host object's count ahead of that walk, or #f for any other value, as
;; jolt-seq-host-first does for seq (seq.ss). A host runtime sets it.
(define jolt-count-host-first (lambda (x) #f))
(define (set-jolt-count-host-first! f) (set! jolt-count-host-first f))
(define (jolt-count-base coll)
  ;; arms exhausted: a deftype/record counts through its declared method.
  (cond ((rec-coll-method coll "count") => (lambda (m) (jolt-invoke m coll)))
        ((jolt-host-entry? coll) 2)
        (else (unsupported-on-type "count" coll))))
(define (jolt-count coll)
  (cond ((pvec? coll) (pvec-count coll))
        ((pmap? coll) (pmap-cnt coll))
        ((pset? coll) (pset-count coll))
        ((string? coll) (string-length coll))
        ((or (jolt-nil? coll) (empty-list-t? coll)) 0)
        ;; A vector-backed cell knows how many elements remain without walking
        ;; them: its backing vector's count less its own index. The JVM says the
        ;; same thing by having PersistentVector$ChunkedSeq implement Counted,
        ;; and RT.countFrom stops the moment it reaches a Counted cell —
        ;; `if(s instanceof Counted) return i + s.count()` — which is why the
        ;; walk below mirrors that shape rather than testing only the head: a
        ;; cons onto a vector seq gives plain cells in front of a countable one,
        ;; and those few steps should still end in the O(1) answer.
        ;;
        ;; Walking instead made (count (seq v)) linear where the reference is
        ;; constant: 18.8ms against 166ns over a million elements.
        ;;
        ;; Only the crest-#f shape answers at once. A ChunkedCons (crest set) is
        ;; a standalone chunk followed by an arbitrary, possibly lazy rest, so its
        ;; length is not known without forcing — ChunkedCons is deliberately not
        ;; Counted on the JVM either.
        ;;
        ;; A counted cell (cseqn: a list node, a string/array/reverse-vector seq)
        ;; answers the same way -- PersistentList._count, StringSeq's and RSeq's
        ;; index arithmetic. A ChunkedCons is passed a whole chunk at a time, its
        ;; rest taken as the chunk's crest; for a range's chunk whose rest is not
        ;; built yet that rest is counted from its bounds (range-rest-count), so
        ;; (count (range n)) is O(1) as LongRange's is.
        ((cseq? coll)
         (let loop ((s coll) (n 0))
           (cond ((jolt-nil? s) n)
                 ((cseqn? s) (fx+ n (cseqn-cnt s)))
                 ((cseqv? s)
                  (let ((m (fx+ n (fx- (pvec-count (cseqv-cvec s)) (cseqv-ci s))))
                        (cr (cseqv-crest s)))
                    (if cr
                        (let ((k (range-rest-count cr)))
                          (if k (+ m k) (loop (jolt-seq cr) m)))
                        m)))
                 (else (loop (seq-step s) (fx+ n 1))))))
        ;; a plain defrecord answers from its slots ahead of the arm walk
        ;; (records-coll.ss jrec-plain?, loaded later — resolved at call time;
        ;; jrec? first so nothing reaches it before a record can exist)
        ((and (jrec? coll) (jrec-plain? coll)) (jrec-plain-count coll))
        ((jolt-count-host-first coll) => (lambda (n) n))
        (else (let loop ((as jolt-count-arms))
                (cond ((null? as) (jolt-count-base coll))
                      (((caar as) coll) ((cdar as) coll))
                      (else (loop (cdr as))))))))

(define (jolt-assoc1 coll k v)
  (cond ((pmap? coll) (pmap-assoc coll k v))
        ((pvec? coll) (pvec-assoc coll (pvec-key-index! k) v))
        ((jolt-nil? coll) (pmap-assoc empty-pmap k v))
        ((reify-coll-method coll "clojure.lang.Associative" "assoc") => (lambda (m) (jolt-invoke m coll k v)))
        (else (iface-refuse coll "clojure.lang.Associative" "assoc"))))
(define (jolt-assoc-fb2 coll k1 v1 k2 v2)
  (meta-carry coll (jolt-assoc1 (jolt-assoc1 coll k1 v1) k2 v2)))
(define (jolt-assoc-fb3 coll k1 v1 k2 v2 k3 v3)
  (meta-carry coll (jolt-assoc1 (jolt-assoc1 (jolt-assoc1 coll k1 v1) k2 v2) k3 v3)))
(define (jolt-assoc-fb4 coll k1 v1 k2 v2 k3 v3 k4 v4)
  (meta-carry coll
    (jolt-assoc1 (jolt-assoc1 (jolt-assoc1 (jolt-assoc1 coll k1 v1) k2 v2) k3 v3) k4 v4)))

;; Multi-pair assoc (2..4 pairs) takes a single-allocation fast path on
;; non-promoting array-mode maps with callback-free keys (keyword, fixnum,
;; char), and builds directly for nil with those same keys. Ordered by
;; call-site frequency: 2-pair, 3-pair, 4-pair, 1-pair (value position such
;; as swap!/update; direct 1-pair calls already emit jolt-assoc3), variadic.
;; Indexed by diff = new key count in 1..4 (diff = 0 takes sa-vector-copy).
(define amap-pad-table (vector #f vec-pad-2 vec-pad-4 vec-pad-6 vec-pad-8))
;; syntax-rules helpers shared by multi-pair assoc and multi-key dissoc. The
;; helpers recurse over a flat k rest ... tail; amap-assoc-pairs itself matches
;; (i k v) ... triples. Both forms load under Gambit's syntax-rules (the
;; gambit gates boot this file).
(define-syntax amap-key-in?
  (syntax-rules ()
    ((_ rk) #f)
    ((_ rk k rest ...) (or (eq? rk k) (amap-key-in? rk rest ...)))))
(define-syntax amap-all-stable?
  (syntax-rules ()
    ((_) #t)
    ((_ k rest ...) (and (stable-hamt-key? k) (amap-all-stable? rest ...)))))
;; Whether a key of ROOT is a boxed number, which an integer may equal though it is
;; not eq? to it (amap-index). The multi-key scans below find their keys by eq?, so a
;; scan for an integer asks this of each slot that holds none of its keys, and
;; leaves such a map to FALLBACK, which takes a key at a time.
(define (amap-boxed-keys? root)
  (let ((n (vector-length root)))
    (let lp ((i 0))
      (and (sa-ufx<? i n)
           (or (let ((x (sa-uvector-ref root i))) (amap-boxed-key? x)) (lp (sa-ufx+ i 2)))))))
(define-syntax amap-assoc-counts
  (syntax-rules ()
    ((_ keep? c prev () fallback body) body)
    ((_ keep? c (prev ...) ((i k v) rest ...) fallback body)
     (if (or (sa-ufx>=? i 0)
             (and (not (amap-key-in? k prev ...))
                  (or (not keep?) (pmap-array-keep? c k))))
         (let ((c (if (sa-ufx<? i 0) (sa-ufx+ c 1) c)))
           (amap-assoc-counts keep? c (k prev ...) (rest ...) fallback body))
         fallback))))
(define-syntax amap-put-all!
  (syntax-rules ()
    ((_ out p) (if #f #f))
    ((_ out p (i k v) rest ...)
     (let ((p (if (sa-ufx>=? i 0)
                  (begin (sa-uvector-set! out (sa-ufx+ i 1) v) p)
                  (begin (sa-uvector-set! out p k)
                         (sa-uvector-set! out (sa-ufx+ p 1) v)
                         (sa-ufx+ p 2)))))
       (amap-put-all! out p rest ...)))))
;; One slot of the scan below, IDX, whose key is RK: LP goes on to the next with the
;; index of the key RK is noted, or MISS answers when it is none of them.
(define-syntax amap-scan-slot
  (syntax-rules ()
    ((_ lp idx rk (i ...) () miss) miss)
    ((_ lp idx rk (i ...) ((j k) rest ...) miss)
     (if (eq? rk k)
         (let ((j (if (sa-ufx<? j 0) idx j))) (lp (sa-ufx+ idx 2) i ...))
         (amap-scan-slot lp idx rk (i ...) (rest ...) miss)))))
;; (i k v) ...: i names the scan variable holding k's slot index (-1 if absent).
;; The edit of ROOT, an array-mode map's slots, in one pass. INT? is a literal, #t
;; when a key is an integer: the loop is expanded once for each, so a map of
;; keywords pays nothing for the test integers need.
(define-syntax amap-assoc-slots
  (syntax-rules ()
    ((_ int? coll root fallback (i k v) ...)
     (let ((n (vector-length root)) (cnt (pmap-cnt coll)))
       (let lp ((idx 0) (i -1) ...)
         (if (sa-ufx<? idx n)
             (let ((rk (sa-uvector-ref root idx)))
               (amap-scan-slot lp idx rk (i ...) ((i k) ...)
                 (if (and int? (amap-boxed-key? rk))
                     fallback
                     (lp (sa-ufx+ idx 2) i ...))))
             (if (and (sa-ufx>=? i 0) ...)
                 (if (and (eq? (sa-uvector-ref root (sa-ufx+ i 1)) v) ...)
                     coll
                     (let ((out (sa-vector-copy root)))
                       (sa-uvector-set! out (sa-ufx+ i 1) v) ...
                       (%mk-pmap out cnt 0 (pmap-meta coll))))
                 (let ((c cnt))
                   (amap-assoc-counts #t c () ((i k v) ...) fallback
                     (let* ((diff (sa-ufx- c cnt))
                            (out (if (sa-ufx=? n 0)
                                     (make-vector (sa-ufx+ diff diff))
                                     (sa-vector-append root (sa-uvector-ref amap-pad-table diff)))))
                       (amap-put-all! out n (i k v) ...)
                       (%mk-pmap out c 0 (pmap-meta coll))))))))))))
(define-syntax amap-assoc-pairs
  (syntax-rules ()
    ((_ coll fallback nil-vec (i k v) ...)
     (cond
       ((pmap? coll)
        (let ((root (pmap-root coll)))
          (cond ((or (hnode? root) (not (amap-all-stable? k ...))) fallback)
                ((or (fixnum? k) ...) (amap-assoc-slots #t coll root fallback (i k v) ...))
                (else (amap-assoc-slots #f coll root fallback (i k v) ...)))))
       ((and (jolt-nil? coll) (stable-hamt-key? k) ...)
        (let ((c 0))
          (amap-assoc-counts #f c () ((-1 k v) ...) fallback
            (make-pmap nil-vec c))))
       (else fallback)))))

(define jolt-assoc
  (case-lambda
    ((coll k1 v1 k2 v2)
     (amap-assoc-pairs coll (jolt-assoc-fb2 coll k1 v1 k2 v2) (vector k1 v1 k2 v2)
       (i1 k1 v1) (i2 k2 v2)))
    ((coll k1 v1 k2 v2 k3 v3)
     (amap-assoc-pairs coll (jolt-assoc-fb3 coll k1 v1 k2 v2 k3 v3) (vector k1 v1 k2 v2 k3 v3)
       (i1 k1 v1) (i2 k2 v2) (i3 k3 v3)))
    ((coll k1 v1 k2 v2 k3 v3 k4 v4)
     (amap-assoc-pairs coll (jolt-assoc-fb4 coll k1 v1 k2 v2 k3 v3 k4 v4) (vector k1 v1 k2 v2 k3 v3 k4 v4)
       (i1 k1 v1) (i2 k2 v2) (i3 k3 v3) (i4 k4 v4)))
    ((coll k v) (jolt-assoc3 coll k v))
    ((coll)
     (jolt-arity-error-name "clojure.core/assoc" 1))
    ((coll k)
     (jolt-arity-error-name "clojure.core/assoc" 2))
    ((coll . kvs)
     (meta-carry coll
       (let loop ((coll coll) (kvs kvs))
         (cond ((null? kvs) coll)
               ((null? (cdr kvs))
                (throw-jvm (quote IllegalArgumentException)
                           "assoc expects even number of arguments after map/vector, found odd number"))
               (else (loop (jolt-assoc1 coll (car kvs) (cadr kvs)) (cddr kvs)))))))))
(define (jolt-assoc3 coll k v)
  (cond
    ((pmap? coll)
     (let ((r (pmap-assoc coll k v)) (mt (pmap-meta coll)))
       (if (or (eq? mt jolt-nil) (eq? r coll))
           r
           (%mk-pmap (pmap-root r) (pmap-cnt r) 0 mt))))
    ;; a record's assoc keeps its meta in the copy, and a deftype's own assoc
    ;; answers what it answers, as RT.assoc does on the JVM: no meta-carry, and
    ;; none of the wrappers ahead of the record arm (records-coll.ss jrec-assoc1)
    ((jrec? coll) (jrec-assoc1 coll k v))
    (else (meta-carry coll (jolt-assoc1 coll k v)))))

;; The edits of a fused cond-> chain (jolt.passes.edit-chains), each behind
;; its clause's test: (jolt-assoc-when m t1 k1 v1 ...) and (jolt-dissoc-when
;; m t1 k1 ...), one to four of them, each t a Scheme boolean. The edits whose
;; test held go, in source order, to the one-edit entry when there is one of
;; them, else to the fixed arity of jolt-assoc or jolt-dissoc that takes them
;; all, so the answer is the one those give. None held answers m itself, as
;; the chain whose every clause was skipped does. (n ...) counts the edits
;; kept so far, one * each.
(define-syntax edit-when
  (syntax-rules ()
    ((_ f f1 m () ()) m)
    ((_ f f1 m (acc ...) (n)) (f1 m acc ...))
    ((_ f f1 m (acc ...) (n ...)) (f m acc ...))
    ((_ f f1 m (acc ...) (n ...) (t x ...) rest ...)
     (if t
         (edit-when f f1 m (acc ... x ...) (n ... *) rest ...)
         (edit-when f f1 m (acc ...) (n ...) rest ...)))))
(define jolt-assoc-when
  (case-lambda
    ((m t1 k1 v1 t2 k2 v2)
     (edit-when jolt-assoc jolt-assoc3 m () () (t1 k1 v1) (t2 k2 v2)))
    ((m t1 k1 v1 t2 k2 v2 t3 k3 v3)
     (edit-when jolt-assoc jolt-assoc3 m () () (t1 k1 v1) (t2 k2 v2) (t3 k3 v3)))
    ((m t1 k1 v1 t2 k2 v2 t3 k3 v3 t4 k4 v4)
     (edit-when jolt-assoc jolt-assoc3 m () () (t1 k1 v1) (t2 k2 v2) (t3 k3 v3) (t4 k4 v4)))
    ((m t1 k1 v1) (if t1 (jolt-assoc3 m k1 v1) m))))
(define jolt-dissoc-when
  (case-lambda
    ((m t1 k1 t2 k2)
     (edit-when jolt-dissoc jolt-dissoc2 m () () (t1 k1) (t2 k2)))
    ((m t1 k1 t2 k2 t3 k3)
     (edit-when jolt-dissoc jolt-dissoc2 m () () (t1 k1) (t2 k2) (t3 k3)))
    ((m t1 k1 t2 k2 t3 k3 t4 k4)
     (edit-when jolt-dissoc jolt-dissoc2 m () () (t1 k1) (t2 k2) (t3 k3) (t4 k4)))
    ((m t1 k1) (if t1 (jolt-dissoc2 m k1) m))))

;; Single-descent persistent associative update at key K:
;; binds OLD-VAR to the current value at K (or jolt-nil if absent), evaluates
;; COMPUTE-EXPR to obtain the new value, and writes it back in one array scan
;; or one HAMT descent for pmap with a fast callback-free key (keyword, fixnum,
;; string, symbol, char), direct 1-entry map for nil, and jolt-get + jolt-assoc3
;; for all other receivers/keys (pvec, defrecord, sorted map, exotic keys).
(define-syntax pmap-update-step
  (syntax-rules ()
    ((_ m-expr k-expr old-var compute-expr)
     (let ((m m-expr) (k k-expr))
       (cond
         ((pmap? m)
          (let ((root (pmap-root m)))
            (if (not (hnode? root))
                (if (or (keyword-t? k) (fixnum? k) (string? k) (char? k) (symbol-t? k))
                    (let* ((len (vector-length root))
                           (i (if (keyword-t? k)
                                  (let lp ((j 0))
                                    (cond ((sa-ufx>=? j len) -1)
                                          ((eq? (sa-uvector-ref root j) k) j)
                                          (else (lp (sa-ufx+ j 2)))))
                                  (amap-index root len k)))
                           (old-var (if (sa-ufx>=? i 0) (sa-uvector-ref root (sa-ufx+ i 1)) jolt-nil))
                           (nv compute-expr))
                      (cond
                        ((sa-ufx>=? i 0)
                         (if (eq? old-var nv)
                             m
                             (%mk-pmap (if (sa-ufx=? len 2)
                                           (vector (sa-uvector-ref root 0) nv)
                                           (vec-set root (sa-ufx+ i 1) nv))
                                       (pmap-cnt m) 0 (pmap-meta m))))
                        ((pmap-array-keep? (pmap-cnt m) k)
                         (%mk-pmap (vec-append2 root k nv) (fx+ (pmap-cnt m) 1) 0 (pmap-meta m)))
                        (else
                         (let-values (((hroot hcnt) (amap->hnode root)))
                           (let ((r (pmap-hash-assoc (make-pmap hroot hcnt) hroot k nv))
                                 (mt (pmap-meta m)))
                             (if (eq? mt jolt-nil) r (%mk-pmap (pmap-root r) (pmap-cnt r) 0 mt)))))))
                    (let* ((old-var (amap-get root k jolt-nil))
                           (nv compute-expr))
                      (jolt-assoc3 m k nv)))
                (let ((h (pmap-fast-key-hash k)))
                  (if h
                      (let-values (((r added?)
                                    (let lp ((node root) (shift 0))
                                      (let* ((bit (hamt-bitpos h shift))
                                             (dm (hnode-dmap node))
                                             (nm (hnode-nmap node))
                                             (arr (hnode-arr node)))
                                        (cond
                                          ((not (hamt=? 0 (hamt-and dm bit)))
                                           (let* ((i (fx* 2 (hamt-arr-index dm bit)))
                                                  (ck (sa-uvector-ref arr i)))
                                             (if (pmap-fast-key=? ck k)
                                                 (let* ((j (sa-ufx+ i 1))
                                                        (old-var (sa-uvector-ref arr j))
                                                        (nv compute-expr))
                                                   (if (eq? old-var nv)
                                                       (values node #f)
                                                       (values (make-hnode dm nm (vec-set arr j nv)) #f)))
                                                 (let* ((old-var jolt-nil)
                                                        (nv compute-expr)
                                                        (b (split-hashed-leaves (fx+ shift 5) (key-hash ck) ck
                                                                                (sa-uvector-ref arr (sa-ufx+ i 1)) h k nv)))
                                                   (values (make-hnode (hamt-and dm (hamt-not bit)) (hamt-ior nm bit)
                                                                       (vec-entry->branch arr i (fx+ (hamt-branch-slot arr nm bit) 1) b))
                                                           #t)))))
                                          ((not (hamt=? 0 (hamt-and nm bit)))
                                           (let* ((j (hamt-branch-slot arr nm bit))
                                                  (b (sa-uvector-ref arr j)))
                                             (cond
                                               ((hnode? b)
                                                (let-values (((nb added?) (lp b (fx+ shift 5))))
                                                  (if (eq? nb b)
                                                      (values node #f)
                                                      (values (make-hnode dm nm (vec-set arr j nb)) added?))))
                                               ((not (hamt=? h (hcoll-hash b)))
                                                (let* ((old-var jolt-nil) (nv compute-expr))
                                                  (values (make-hnode dm nm (vec-set arr j (nest-bucket (fx+ shift 5) b h k nv))) #t)))
                                               (else
                                                (let* ((al (hcoll-alist b)) (p (assoc-jolt k al)))
                                                  (if (not p)
                                                      (let* ((old-var jolt-nil) (nv compute-expr))
                                                        (values (make-hnode dm nm (vec-set arr j (make-hcoll (hcoll-hash b) (bucket-add al k nv)))) #t))
                                                      (let* ((old-var (cdr p)) (nv compute-expr))
                                                        (if (eq? old-var nv)
                                                            (values node #f)
                                                            (values (make-hnode dm nm (vec-set arr j (make-hcoll (hcoll-hash b) (alist-replace p nv al)))) #f)))))))))
                                          (else
                                           (let* ((old-var jolt-nil) (nv compute-expr))
                                             (values (make-hnode (hamt-ior dm bit) nm (vec-insert2 arr (fx* 2 (hamt-arr-index dm bit)) k nv)) #t))))))))
                        (cond (added? (%mk-pmap r (fx+ (pmap-cnt m) 1) 0 (pmap-meta m)))
                              ((eq? r root) m)
                              (else (%mk-pmap r (pmap-cnt m) 0 (pmap-meta m)))))
                      (let* ((old-var (node-get root 0 (key-hash k) k jolt-nil))
                             (nv compute-expr))
                        (jolt-assoc3 m k nv)))))))
         ((jolt-nil? m)
          (let* ((old-var jolt-nil) (nv compute-expr))
            (make-pmap (vector k nv) 1)))
         (else
          (let* ((old-var (jolt-get m k jolt-nil)) (nv compute-expr))
            (jolt-assoc3 m k nv))))))))
;; The entry test of a fused assoc chain (jolt.passes.edit-chains). The chain
;; runs all of its operands before its edits, which is unobservable only when
;; the edits run no user code: the receiver is nil, or an array-mode map that
;; N new stable keys can't push past the array limit. Lookups there compare
;; stable keys by eq?, but for an integer beside a boxed number, whose value it
;; reads (amap-index): a proxy's longValue, or an atomic an operand has yet to
;; change. Promotion would hash every stored key.
(define (jolt-edit-chain-safe? m n kw?)
  (or (jolt-nil? m)
      (and (pmap? m) (not (hnode? (pmap-root m)))
           (or kw? (not (amap-boxed-keys? (pmap-root m))))
           (fx<=? (fx+ (pmap-cnt m) n) (if kw? array-map-limit-kw array-map-limit)))))

;; The entry test of a fused chain of updates of one local key k (jolt.passes.
;; edit-chains): reading and assoc'ing k runs no user code and cannot throw.
;; m is nil or a map that takes k (jolt-edit-key-safe?, below), or a vector
;; and k an index in [0, count] (assoc at count appends, and then the next
;; update reads the value it appended).
(define (jolt-edit-slot-safe? m k)
  (or (and (pvec? m) (fixnum? k) (fx>=? k 0) (fx<=? k (pvec-cnt m)))
      (jolt-edit-key-safe? m k 1)))

;; A fused chain that updated one key more than once assoc's its last value
;; once. When that is the value the key began with, the assoc answers m
;; itself, but the chain copied m if a step between changed the value: then
;; answer a copy, as the chain does. Only a map's assoc answers its receiver.
(define (jolt-edit-fresh r m changed?)
  (if (and changed? (eq? r m) (pmap? m))
      (%mk-pmap (pmap-root m) (pmap-cnt m) 0 (pmap-meta m))
      r))

;; Whether a hash-mode lookup or insert of a key hashing to h compares with,
;; or rehashes beside, only stable stored keys. A bucket is compared whole
;; whatever its hash (node-get), so all its keys must be stable.
(define (hnode-edit-safe? node shift h)
  (let* ((bit (hamt-bitpos h shift)) (dm (hnode-dmap node)) (arr (hnode-arr node)))
    (if (not (hamt=? 0 (hamt-and dm bit)))
        (stable-hamt-key? (vector-ref arr (fx* 2 (hamt-arr-index dm bit))))
        (let ((nm (hnode-nmap node)))
          (or (hamt=? 0 (hamt-and nm bit))
              (let ((b (vector-ref arr (hamt-branch-slot arr nm bit))))
                (if (hnode? b)
                    (hnode-edit-safe? b (fx+ shift 5) h)
                    (let loop ((es (hcoll-alist b)))
                      (or (null? es) (and (stable-hamt-key? (caar es)) (loop (cdr es))))))))))))

;; Whether reading k from m and assoc'ing it there, among n new keys, runs no
;; user code: k is stable, and m is nil, an array map with room for n more
;; keys of k's kind, or a hash map whose keys beside k's slot are stable.
;; Every key of one map is tested with the same n, so the strictest limit
;; holds for all of them.
(define (jolt-edit-key-safe? m k n)
  (and (stable-hamt-key? k)
       (or (jolt-nil? m)
           (and (pmap? m)
                (let ((root (pmap-root m)))
                  (if (hnode? root)
                      (hnode-edit-safe? root 0 (key-hash k))
                      (and (fx<=? (fx+ (pmap-cnt m) n)
                                  (if (keyword-t? k) array-map-limit-kw array-map-limit))
                           (not (and (fixnum? k) (amap-boxed-keys? root))))))))))

(define (jolt-dissoc-throw coll)
  (iface-refuse coll "clojure.lang.IPersistentMap" "without"))
;; ---- dissoc arms: a map that is no native one registers here ----
;; (register-dissoc-arm! mine? handler): (handler coll ks) answers for a receiver
;; MINE? accepts, ks a list of at least one key. Asked only once the receiver is
;; known to be no native map, so a type more costs those nothing.
(define jolt-dissoc-arms '())
(define (register-dissoc-arm! mine? handler)
  (set! jolt-dissoc-arms (cons (cons mine? handler) jolt-dissoc-arms)))
;; dissoc of a receiver that is no native map: its arm, or a reify of
;; IPersistentMap through its own without, a key at a time, and the rest is the cast.
(define (jolt-dissoc-other coll ks)
  (let loop ((as jolt-dissoc-arms))
    (cond ((pair? as)
           (if ((caar as) coll) ((cdar as) coll ks) (loop (cdr as))))
          ((reify-coll-method coll "clojure.lang.IPersistentMap" "without")
           => (lambda (m) (fold-left jolt-dissoc2 (jolt-invoke m coll (car ks)) (cdr ks))))
          (else (jolt-dissoc-throw coll)))))
;; Multi-key dissoc (2..4 keys, the common multi-key call shapes) takes
;; a single-allocation order-preserving block-copy fast path on array-mode pmaps
;; with callback-free keys (keyword, fixnum, char). Duplicate keys in a batch
;; are handled without extra cases because every slot in root is distinct.
;; Returns the identical? receiver when no key is present and a fresh empty
;; pmap carrying metadata when all entries are removed. Non-stable keys and
;; hash-mode pmaps fall back through chained pmap-dissoc with one meta-carry.
;; 2..4-key body: one scan counts hit slots and records first/last hit; then
;; the longer untouched end (prefix before first, or suffix after last) is
;; block-copied via sa-subvector and only the remaining span is compacted.
;; FALLBACK is the chained pmap-dissoc for hash-mode maps, non-stable keys and an
;; integer beside a boxed number; INT? is amap-assoc-slots'.
;; Track whether any target key matches more than once in ROOT; if so, ROOT
;; holds duplicate keys (e.g. from PersistentArrayMap(Object[])) and we fall
;; back to chained single-key dissoc so each key arg removes one occurrence.
(define-syntax amap-dissoc-scan
  (syntax-rules ()
    ((_ lp i rk hits first last bail (s ...) () miss) miss)
    ((_ lp i rk hits first last bail (s ...) ((f k) rest ...) miss)
     (if (eq? rk k)
         (if f
             bail
             (let ((f #t))
               (lp (sa-ufx+ i 2) (sa-ufx+ hits 1) (if (fx<? first 0) i first) i s ...)))
         (amap-dissoc-scan lp i rk hits first last bail (s ...) (rest ...) miss)))))
(define-syntax amap-dissoc-slots
  (syntax-rules ()
    ((_ int? coll root fallback (seen k) ...)
     (let ((n (vector-length root)) (cnt (pmap-cnt coll)))
       (let lp ((i 0) (hits 0) (first -1) (last -1) (seen #f) ...)
         (if (sa-ufx<? i n)
             (let ((rk (sa-uvector-ref root i)))
               (amap-dissoc-scan lp i rk hits first last (meta-carry coll fallback) (seen ...) ((seen k) ...)
                 (if (and int? (amap-boxed-key? rk))
                     (meta-carry coll fallback)
                     (lp (sa-ufx+ i 2) hits first last seen ...))))
             (cond
               ((fx=? hits 0) coll)
               ((fx=? hits cnt) (%mk-pmap amap-no-slots 0 0 (pmap-meta coll)))
               ((fx=? hits 1) (%mk-pmap (vec-remove2 root first) (fx- cnt 1) 0 (pmap-meta coll)))
               (else
                (let* ((shift (fx* 2 hits))
                       (prefix? (fx>=? first (fx- n (fx+ last 2))))
                       (out (if prefix?
                                (sa-subvector root 0 (fx- n shift))
                                (let ((out (sa-subvector root shift n)))
                                  (when (fx>? first 0) (vec-fill-prefix! out root first))
                                  out)))
                       (limit (if prefix? n last)))
                  (let cp ((s (sa-ufx+ first 2)) (d first))
                    (when (sa-ufx<? s limit)
                      (let ((rk (sa-uvector-ref root s)))
                        (if (amap-key-in? rk k ...)
                            (cp (sa-ufx+ s 2) d)
                            (begin
                              (sa-uvector-set! out d rk)
                              (sa-uvector-set! out (sa-ufx+ d 1) (sa-uvector-ref root (sa-ufx+ s 1)))
                              (cp (sa-ufx+ s 2) (sa-ufx+ d 2)))))))
                  (%mk-pmap out (fx- cnt hits) 0 (pmap-meta coll)))))))))))
(define-syntax amap-dissoc-keys
  (syntax-rules ()
    ((_ coll fallback (s k) ...)
     (cond
       ((pmap? coll)
        (let ((root (pmap-root coll)))
          (cond ((or (hnode? root) (not (amap-all-stable? k ...))) (meta-carry coll fallback))
                ((or (fixnum? k) ...) (amap-dissoc-slots #t coll root fallback (s k) ...))
                (else (amap-dissoc-slots #f coll root fallback (s k) ...)))))
       ((jolt-nil? coll) jolt-nil)
       (else (jolt-dissoc-other coll (list k ...)))))))
(define jolt-dissoc
  (case-lambda
    ((coll k1 k2)
     (amap-dissoc-keys coll (pmap-dissoc (pmap-dissoc coll k1) k2) (s1 k1) (s2 k2)))
    ((coll k1 k2 k3)
     (amap-dissoc-keys coll (pmap-dissoc (pmap-dissoc (pmap-dissoc coll k1) k2) k3) (s1 k1) (s2 k2) (s3 k3)))
    ((coll k1 k2 k3 k4)
     (amap-dissoc-keys coll
       (pmap-dissoc (pmap-dissoc (pmap-dissoc (pmap-dissoc coll k1) k2) k3) k4) (s1 k1) (s2 k2) (s3 k3) (s4 k4)))
    ((coll k)
     (cond ((pmap? coll) (meta-carry coll (pmap-dissoc coll k)))
           ((jolt-nil? coll) jolt-nil)
           (else (jolt-dissoc-other coll (list k)))))
    ((coll) coll)   ; whatever it is: ([map] map)
    ((coll . ks)
     (cond ((jolt-nil? coll) jolt-nil)
           ((pmap? coll) (meta-carry coll (fold-left pmap-dissoc coll ks)))
           (else (jolt-dissoc-other coll ks))))))
(define jolt-dissoc2 (lambda (coll k)
  (cond ((jolt-nil? coll) jolt-nil)
        ((pmap? coll) (meta-carry coll (pmap-dissoc coll k)))
        (else (jolt-dissoc-other coll (list k))))))

(define (jolt-contains? coll k)
  (cond ((pmap? coll) (pmap-contains? coll k))
        ((pset? coll) (pset-contains? coll k))
        ((pvec? coll) (let ((j (vec-key-index k))) (and j (fx>=? j 0) (fx<? j (pvec-count coll)))))
        ((jolt-nil? coll) #f)
        ;; a plain defrecord answers from its slots ahead of the arm walk
        ;; (records-coll.ss jrec-plain?, loaded later — resolved at call time;
        ;; jrec? first so nothing reaches it before a record can exist)
        ((and (jrec? coll) (jrec-plain? coll)) (jrec-has? coll k))
        ;; a string supports contains? by INDEX only (RT.contains: CharSequence +
        ;; Number key); any other key — or any unsupported type — is the JVM's
        ;; IllegalArgumentException.
        ((string? coll)
         (let ((j (num-key-index k)))
           (if j
               (and (fx>=? j 0) (fx<? j (string-length coll)))
               (jolt-throw (jolt-host-throwable
                            "java.lang.IllegalArgumentException"
                            "contains? not supported on type: java.lang.String")))))
        ((or (cseq? coll) (empty-list-t? coll) (number? coll) (boolean? coll)
             (keyword? coll) (jolt-symbol? coll) (char? coll))
         (jolt-throw (jolt-host-throwable
                      "java.lang.IllegalArgumentException"
                      (string-append "contains? not supported on type: "
                                     (guard (e (#t "?")) (jolt-class-label coll))))))
        ;; any type with no contains arm (lazy seqs, fns, atoms, …) is not
        ;; associative: throw like the eager-seq branch above, not a silent false.
        (else (let loop ((as jolt-contains-arms))
                (cond ((null? as)
                       (let ((m (reify-contains-method coll)))
                         (cond (m (jolt-truthy? (jolt-invoke m coll k)))
                               ((declares-iface? coll "clojure.lang.Associative")
                                (abstract-method-throw coll "containsKey"))
                               (else
                                (jolt-throw (jolt-host-throwable
                                  "java.lang.IllegalArgumentException"
                                  (string-append "contains? not supported on type: "
                                                 (guard (e (#t "?")) (jolt-class-label coll)))))))))
                      (((caar as) coll) ((cdar as) coll k))
                      (else (loop (cdr as))))))))

;; ---- contains? arms: host types register here instead of set!-wrapping jolt-contains? ---
;; Widest of the four: contains? not only answers the collection types, it THROWS
;; for the scalars (a number, boolean, keyword, symbol or char is not
;; associative) before any arm is consulted. An arm claiming one of those would
;; never run.
(define (contains-fast-probes)
  (append (list (probe-pmap) (probe-pset) (probe-pvec) jolt-nil "s"
                (probe-cseq) jolt-empty-list 0 #t #f
                (keyword #f "k") (jolt-symbol #f "s") #\a)
          (probe-jrecs)))
(define (contains-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who pred (contains-fast-probes) "the jolt-contains? fast path"))
(define jolt-contains-arms '())
(define (register-contains-arm! pred handler)
  (contains-arm-reject-fast-type! 'register-contains-arm! pred)
  (set! jolt-contains-arms (cons (cons pred handler) jolt-contains-arms)))
;; At the END of the walk: for a family of rare values whose arm should not add
;; its predicate to every common one's lookup (the arms run newest first).
(define (register-contains-arm-last! pred handler)
  (contains-arm-reject-fast-type! 'register-contains-arm-last! pred)
  (set! jolt-contains-arms (append jolt-contains-arms (list (cons pred handler)))))

;; ---- empty? arms: host types register here instead of set!-wrapping jolt-empty? ---
;; Arms dispatch newest-registration-first, matching the set!-chain precedence.
;; The built-in types stay inline; arms checked before the seq-based fallback.
(define (empty-fast-probes)
  (list jolt-nil (probe-pvec) (probe-pmap) (probe-pset) "s" jolt-empty-list (probe-cseq)))
(define (empty-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who pred (empty-fast-probes) "the jolt-empty? fast path"))
(define jolt-empty-arms '())
(define (register-empty-arm! pred handler)
  (empty-arm-reject-fast-type! 'register-empty-arm! pred)
  (set! jolt-empty-arms (cons (cons pred handler) jolt-empty-arms)))

(define (jolt-empty? coll)
  (cond ((jolt-nil? coll) #t)
        ((pvec? coll) (fx=? 0 (pvec-count coll)))
        ((pmap? coll) (fx=? 0 (pmap-cnt coll)))
        ((pset? coll) (fx=? 0 (pset-count coll)))
        ((string? coll) (fx=? 0 (string-length coll)))
        ((empty-list-t? coll) #t)
        ((cseq? coll) #f)                            ; a cseq is non-empty by construction
        ;; a plain defrecord answers from its slots ahead of the arm walk
        ;; (records-coll.ss jrec-plain?, loaded later — resolved at call time;
        ;; jrec? first so nothing reaches it before a record can exist)
        ((and (jrec? coll) (jrec-plain? coll)) (jrec-plain-empty? coll))
        ;; arm dispatch before the general seq-based fallback
        (else (let loop ((as jolt-empty-arms))
                (cond ((null? as)
                       ;; a Counted is asked its count, anything else its seq
                       (if (if (jrec? coll)
                               (jrec-type-isa? coll "clojure.lang.Counted")
                               (jolt-counted? coll))
                           (eqv? 0 (jolt-count coll))
                           (jolt-nil? (jolt-seq coll))))
                      (((caar as) coll) ((cdar as) coll))
                      (else (loop (cdr as))))))))

(define (jolt-peek coll)
  (cond ((pvec? coll) (pvec-peek coll))
        ;; list peek = first; a non-list seq (range, a rest chain) is not an
        ;; IPersistentStack on the JVM
        ((and (cseq? coll) (cseq-list? coll)) (jolt-first coll))
        ((empty-list-t? coll) (jolt-first coll))
        ((jolt-nil? coll) jolt-nil)
        ((reify-coll-method coll "clojure.lang.IPersistentStack" "peek") => (lambda (m) (jolt-invoke m coll)))
        (else (iface-refuse coll "clojure.lang.IPersistentStack" "peek"))))
(define (jolt-pop coll)
  (cond ((jolt-nil? coll) jolt-nil)                                 ; RT.pop(nil) is nil
        ((pvec? coll) (meta-carry coll (pvec-pop coll)))
        ;; PersistentList.pop answers its rest as it stands: EMPTY.withMeta(meta())
        ;; when that rest is empty, otherwise the shared tail node with the tail's
        ;; own meta. Carrying onto the shared tail would change (rest l) too.
        ((and (cseq? coll) (cseq-list? coll))
         (let ((r (jolt-rest coll))) (if (empty-list-t? r) (meta-carry coll r) r)))
        ((empty-list-t? coll) (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException" "Can't pop empty list")))
        ((reify-coll-method coll "clojure.lang.IPersistentStack" "pop") => (lambda (m) (jolt-invoke m coll)))
        (else (iface-refuse coll "clojure.lang.IPersistentStack" "pop"))))

;; O(log n) structural slice [start, end) whose result carries the kind `ent`
;; (#f for a plain vector; pvec-slice, by the RRB concat code, passes #f). The
;; kind is set in the same allocation, so subvec's 'subvec stamp no longer
;; costs a second record (slice then as-subvec was 192 B for a one-element
;; subvec of a two-element vector). The full range is p itself whatever ent
;; asks for: the caller stamps that case.
(define (pvec-slice/ent p start end ent)
  (let ((start (->idx start)) (end (->idx end)) (cnt (pvec-cnt p)))
    (cond
      ((or (not (fixnum? start)) (not (fixnum? end))
           (fx<? start 0) (fx>? end cnt) (fx>? start end))
       (jolt-throw (jolt-host-throwable "java.lang.IndexOutOfBoundsException" jolt-nil)))
      ((and (fx=? start 0) (fx=? end cnt)) p)
      ((fx=? start end) empty-pvec)
      ((fx>=? start (fx- cnt (vector-length (pvec-tail p))))
       ;; the window lies in the tail (always, for 32 or fewer elements): one
       ;; block copy instead of a leaf lookup and a checked store per element
       (let ((toff (pv-tailoff-of p)))
         (mk-pvec (fx- end start) pv-bits pv-empty-node
                  (sa-subvector (pvec-tail p) (fx- start toff) (fx- end toff)) ent)))
      ((fx<=? (fx- end start) pv-width)
       ;; small windows flatten to a tail-only classic vector, a block copy
       ;; per leaf run
       (let* ((n (fx- end start)) (out (make-vector n)))
         (let loop ((i start))
           (when (fx<? i end)
             (let-values (((chunk off) (pv-leaf-for p i)))
               (let ((run (fxmin (fx- (vector-length chunk) off) (fx- end i))))
                 (sa-vector-copy-range! out (fx- i start) chunk off (fx+ off run))
                 (loop (fx+ i run))))))
         (mk-pvec n pv-bits pv-empty-node out ent)))
      (else
       ;; past 32 elements the trie work dominates the one extra record a
       ;; stamp costs, so the built vector is re-stamped rather than threading
       ;; ent through every rrb-tree->pvec emitter
       (let-values (((root level) (pvec->rrb-tree p)))
         (let*-values (((root level) (if (fx=? end cnt)
                                         (values root level)
                                         (let ((r (rrb-take-node root level (fx- end 1))))
                                           (rrb-squash r level))))
                       ((root level) (if (fx=? start 0)
                                         (values root level)
                                         (let ((r (rrb-drop-node root level start)))
                                           (rrb-squash r level)))))
           (let ((r (rrb-tree->pvec root level (fx- end start))))
             (if ent (pvec-with-ent r ent) r))))))))

;; ============================================================================
;; equality / hash hooks called from values.ss (jolt=2 / jolt-hash)
;; ============================================================================
(define (jolt-coll? x) (or (pvec? x) (pmap? x) (pset? x)))
;; Hash fast-reject. Two colls whose CACHED hasheqs differ cannot be =, so answer
;; #f without walking -- as long as no value has been hashed whose type lets two
;; = values hash apart (hasheq-agrees?, values.ss). Only ever consults hashes both
;; sides already paid for: an unset side (0) skips straight to the structural walk,
;; so nothing ever computes a hash just to compare. Equal hashes prove nothing and
;; fall through.
(define (hasheq-rejects? ha hb)
  (if (and (fixnum? ha) (fixnum? hb))
      (and (not (fx=? ha 0)) (not (fx=? hb 0))
           (not (fx=? ha hb))
           ;; The flag as it was once the two hashes were cached: without the acquire
           ;; (hasheq-may-disagree! has its release) a thread could load both hashes and a
           ;; flag from before them.
           (begin (when jolt-mt? (memory-order-acquire)) hasheq-agrees?))
      ;; a slot that holds the hashCode too (values.ss hash-slot-hasheq)
      (and (or (pair? ha) (pair? hb))
           (hasheq-rejects? (hash-slot-hasheq ha) (hash-slot-hasheq hb)))))

;; Compare tail-only vectors without two leaf lookups. Relaxed trees can
;; have partial leaves, so test the storage, not a count threshold.
(define (pvec-contents=? a b n)
  (let ((ta (pvec-tail a)) (tb (pvec-tail b)))
    (if (and (fx=? n (vector-length ta)) (fx=? n (vector-length tb)))
        (let loop ((i 0))
          (or (fx=? i n)
              (and (jolt=2 (vector-ref ta i) (vector-ref tb i))
                   (loop (fx+ i 1)))))
        ;; The two leaves need not align. Advance by the shorter run.
        (let loop ((i 0))
          (if (fx=? i n) #t
              (let*-values (((ca oa) (pv-leaf-for a i))
                            ((cb ob) (pv-leaf-for b i)))
                (let ((run (fxmin (fx- (vector-length ca) oa)
                                  (fx- (vector-length cb) ob)
                                  (fx- n i))))
                  (let cloop ((j 0))
                    (if (fx>=? j run) (loop (fx+ i run))
                        ;; jolt=2, not the variadic jolt=: the latter conses a
                        ;; rest list on EVERY element compare.
                        (and (jolt=2 (vector-ref ca (fx+ oa j)) (vector-ref cb (fx+ ob j)))
                             (cloop (fx+ j 1))))))))))))

(define (jolt-coll=? a b)
  (cond
    ((and (pvec? a) (pvec? b)) (pvec-equal? a b))
    ((and (pmap? a) (pmap? b))
     (if (hasheq-rejects? (pmap-hasheq a) (pmap-hasheq b))
         #f
         (and (fx=? (pmap-cnt a) (pmap-cnt b))
              (let ((ra (pmap-root a)) (rb (pmap-root b)))
                (if (not (or (hnode? ra) (hnode? rb)))
                    ;; two slot vectors: look each of a's keys up in b's slots
                    ;; directly — no closure per entry, the typed scan for the key
                    (let ((n (vector-length ra)) (nb (vector-length rb)))
                      (let loop ((i 0))
                        (or (fx>=? i n)
                            (let ((j (amap-index rb nb (vector-ref ra i))))
                              (and (fx>=? j 0)
                                   (jolt=2 (vector-ref ra (fx+ i 1)) (vector-ref rb (fx+ j 1)))
                                   (loop (fx+ i 2)))))))
                    ;; the forward fold: equality needs no order, and it is the walk
                    ;; that runs as a loop rather than recursing per fragment
                    (pmap-fold-fwd a (lambda (k v ok) (and ok (jolt=2 (pmap-fast-get b k pmap-absent) v))) #t))))))
    ((and (pset? a) (pset? b))
     (if (hasheq-rejects? (pset-hasheq a) (pset-hasheq b))
         #f
         (and (fx=? (pset-count a) (pset-count b))
              (pset-fold a (lambda (e ok) (and ok (pset-contains? b e))) #t))))
    (else #f)))
(define (pmap-entry-hash-sum root)
  (if (hnode? root)
      (node-fold root (lambda (k v acc) (add32 acc (entry-hasheq k v))) 0)
      ;; Match pmap-fold's last-to-first order, including any hash callbacks.
      (let loop ((i (fx- (vector-length root) 2)) (acc 0))
        (if (fx<? i 0) acc
            (loop (fx- i 2) (add32 acc (entry-hasheq (sa-uvector-ref root i)
                                                      (sa-uvector-ref root (sa-ufx+ i 1)))))))))
(define (pmap-hasheq-cached x)
  (let ((c (hash-slot-hasheq (pmap-hasheq x))))
    (if (not (= 0 c)) c
        (let ((h (mix-coll-hash (pmap-entry-hash-sum (pmap-root x)) (pmap-cnt x))))
          (pmap-hasheq-set! x (hash-slot-with-hasheq (pmap-hasheq x) h))
          h))))

(define (jolt-coll-hash x)
  (cond
    ;; cached + leaf-run (hasheq.ss, runtime forward ref like hash-ordered)
    ((pvec? x) (pvec-hasheq-cached x))
    ;; maps hash as hashUnordered of entries; each entry contributes hash-ordered of [k v]
    ;; (APersistentMap.mapHasheq = Murmur3.hashUnordered, MapEntry.hasheq = ordered [k v])
    ((pmap? x) (pmap-hasheq-cached x))
    ;; sets hash as hashUnordered of elements
    ((pset? x)
     (let ((c (hash-slot-hasheq (pset-hasheq x))))
       (if (not (= 0 c)) c
           (let ((h (mix-coll-hash
                     (pset-fold x (lambda (e acc) (add32 acc (jolt-hasheq e))) 0)
                     (pset-count x))))
             (pset-hasheq-set! x (hash-slot-with-hasheq (pset-hasheq x) h))
             h))))
    (else (equal-hash x))))
