;; natives-array.ss — Java-style mutable arrays for the Chez host.
;;
;; A jolt-array wraps a Chez mutable vector + a `kind` tag (for bytes?). The array
;; CONSTRUCTORS are native (they build the backing); the overlay's aget/aset/alength
;; are pure over count / nth / jolt.host/ref-put!, so we extend those dispatchers
;; to see a jolt-array (backed by a Chez vector). Loaded after host-table.ss (ref-put!),
;; transients.ss, seq.ss (the dispatchers it chains).

(define-record-type (jolt-array %make-jolt-array jolt-array?)
  (fields (mutable vec) kind) (nongenerative jolt-array-v1))
;; Every array is built here, so this is where a large long or double backing is
;; pinned (na-pin-large!). The size test is inline rather than a record protocol
;; or a call: either made building a small array ~15% dearer.
(define (make-jolt-array vec kind)
  (let ((a (%make-jolt-array vec kind)))
    (when (if (fxvector? vec)
              (fx>=? (fxvector-length vec) 8192)
              (and (flvector? vec) (fx>=? (flvector-length vec) 8192)))
      (na-pin-large! a vec))
    a))

;; An array's kind is one of the eight primitive symbols, 'object for an
;; Object[], or — for any other reference array — its COMPONENT class's JVM name
;; as a string: "java.lang.String" for a String[], "[I" for an int[][] (whose
;; elements are int[]s). The kind field always held a symbol, so a string there
;; changes no layout; every reader below takes a non-primitive kind to be a
;; reference array, which is what a typed reference array is on the JVM.
(define na-prim-kinds '(int long short double float boolean byte char))
(define (na-ref-kind? k) (or (eq? k 'object) (string? k)))
;; A String[]'s kind. The constructors hand out this one string (na-name-kind is
;; seeded with it, na-head-kind answers it), so the store check's common case is
;; an eq?; a kind spelled elsewhere still matches by string=?.
(define na-string-kind "java.lang.String")

;; na-kind-class-name (the JVM array class name for a kind) is protocols.ss's,
;; which the class tags of an array need on every host.
(define (na-array-class-name arr) (na-kind-class-name (jolt-array-kind arr)))

;; An array has no toString of its own, so str is Object.toString: the class name
;; and the identity hash ("[J@1b6d3586"). With no str arm it fell through to the
;; printer and came back as the whole #object[...] form.
(register-str-render! jolt-array?
  (lambda (a) (string-append (na-array-class-name a) "@" (jolt-identity-hex a))))


;; …and the matching seq flavor. The JVM gives an array's seq its own class per
;; element type (ArraySeq$ArraySeq_int for an int[], plain ArraySeq for an
;; Object[]), so the seq arm below labels the chain from the array's kind exactly
;; the way na-array-class-name labels the array itself.
(define (na-seq-kind arr)
  (case (jolt-array-kind arr)
    ((int) sk-array-int) ((long) sk-array-long) ((short) sk-array-short)
    ((double) sk-array-double) ((float) sk-array-float) ((boolean) sk-array-bool)
    ((byte) sk-array-byte) ((char) sk-array-char)
    (else sk-array-seq)))

;; The primitive classes' names (Integer/TYPE is the class named "int"), each with the
;; backing kind of its arrays.
(define na-prim-type-kinds
  '(("int" . int) ("long" . long) ("short" . short) ("double" . double)
    ("float" . float) ("boolean" . boolean) ("byte" . byte) ("char" . char)))
;; The array kind of T, the element type into-array or make-array was handed. A
;; reference type is its component class name (see na-kind-class-name), taken through
;; the interner so a simple name and a deftype's registered spelling land on the one
;; JVM name its values report; Object is the plain 'object kind. An interface
;; definterface makes is a map here, not a class, and any reference type will do for
;; it. Nothing else is a type: a string is no class name. The last answer is kept, a
;; pair replaced whole: a loop making arrays asks about one class, and a class never
;; changes its kind.
(define na-type-memo (cons (list 'none) #f))
(define (na-type-kind t)
  (let ((m na-type-memo))
    (if (eq? t (car m))
        (cdr m)
        (let ((k (cond ((jclass? t) (na-name-kind (jclass-name t)))
                       ((pmap? t) 'object)
                       (else (jolt-cast-throw t "java.lang.Class" jolt-nil)))))
          (let ((e (cons t k)))
            (memory-order-release)
            (set! na-type-memo e))
          k))))
;; A class NAME's array kind. The JVM spelling is jch-munge-segments of the name,
;; a pure function of the string, so each name's answer is computed once: every
;; into-array / make-array asks, and the munge walk cost them 2x. Reads are the
;; bare hashtable-ref; only a first-ever name takes the lock to publish.
(define na-name-kind-tbl (make-hashtable string-hash string=?))
(define na-name-kind-mu (make-mutex))
(hashtable-set! na-name-kind-tbl na-string-kind na-string-kind)
(define (na-name-kind n)
  (or (hashtable-ref na-name-kind-tbl n #f)
      (if (string=? n "void")
          (throw-jvm 'IllegalArgumentException jolt-nil)
          (let* ((hit (assoc n na-prim-type-kinds))
                 (k (if hit
                        (cdr hit)
                        (let ((jvm (jch-jvm-spelling n)))
                          (if (or (string=? jvm "java.lang.Object") (string=? jvm "Object")) 'object jvm)))))
            (jolt-with-mutex na-name-kind-mu
              (or (hashtable-ref na-name-kind-tbl n #f)
                  (let ((t (hashtable-copy na-name-kind-tbl #t)))
                    (hashtable-set! t n k)
                    (memory-order-release)
                    (set! na-name-kind-tbl t)
                    k)))))))
;; The kind of an array whose elements are arrays of KIND — make-array's outer
;; dimensions, and (class (make-array String 1 1)) is String[][].
(define (na-array-of-kind k) (na-kind-class-name k))
;; The JVM's zero for an element kind: an int/long/short/byte array reads 0 (not
;; 0.0), a double/float 0.0, a boolean false, a char NUL, a reference array nil.
(define (na-zero-of kind)
  (case kind
    ((int long short byte) 0)
    ((double float) 0.0)
    ((boolean) #f)
    ((char) #\nul)
    (else jolt-nil)))

;; An index as RT.intCast(Object) reads it: ->idx (collections.ss), which takes any
;; Number, and a Character's code. What is left past the int range is the caller's to
;; refuse (index-int-check!, on its out-of-bounds branch).
(define (na-idx i)
  (cond ((fixnum? i) i)
        ((char? i) (char->integer i))
        ((na-number? i) (->idx i))
        (else (jolt-int-cast-throw i))))
;; An index of java.lang.reflect.Array's get and set and their typed siblings, which
;; nth of an array, the vars aget and aset, and aset-int's family come to. J has been
;; cast to an int before the call, with ->idx: reflection casts to Number, so it takes
;; no Character. One out of range is refused with no message.
(define (na-reflect-index a j)
  (if (and (>= j 0) (< j (ja-len a)))
      j
      (begin (index-int-check! j)
             (jolt-throw (jolt-host-throwable "java.lang.ArrayIndexOutOfBoundsException" jolt-nil)))))
;; A constructor's size, (double-array n) and its siblings: Numbers.T_array
;; reads it with Number.intValue, which keeps the low 32 bits of an integer and
;; saturates a double, so (double-array 4294967296) is empty and
;; (double-array Long/MAX_VALUE) is NegativeArraySizeException -1 on the JVM.
;; jolt took the whole value and tried to allocate it (an OutOfMemoryError, or
;; make-flvector's own error past its length limit).
(define (na-size n) (or (num-key-index n) (na-idx n)))

;; The character a value denotes when it is STORED into a char array, or #f when
;; no character does — the test that decides whether a char array can keep its
;; string backing. A character is itself; an integer is the char it denotes,
;; which is aset-char's own rule on the JVM ((aset-char chars 0 65) puts \A
;; there). Reference Clojure's generic (aset chars 0 65) is an
;; IllegalArgumentException rather than that store, and (char-array [65]) a
;; ClassCastException; jolt accepts both as the character, here as it already
;; did in the char-array constructor, and this keeps the two spellings agreeing.
;;
;; A LONE SURROGATE (#xD800-#xDFFF) answers #f, and that is the one real gap
;; between the two representations. A JVM char is a UTF-16 CODE UNIT, so half a
;; surrogate pair is a legal char[] element; a Chez string holds Unicode SCALAR
;; values and integer->char refuses exactly that range. So an array that is
;; handed one falls back to a boxed vector (ja-promote-chars!) and goes on
;; holding the raw integer, which is what it did before char arrays had a string
;; backing. Nothing regresses — that case simply does not get the fast backing.
(define (na-char-scalar? n)
  (and (fixnum? n) (fx<=? 0 n #x10FFFF) (not (fx<=? #xD800 n #xDFFF))))
(define (na-char-of v)
  (cond ((char? v) v)
        ((na-char-scalar? v) (integer->char v))
        ;; a non-fixnum real truncates toward zero first, which is what the char
        ;; array constructor has always done with one ((char-array [65.0]) is
        ;; (\A)); a bignum or an out-of-range value answers #f and boxes.
        ((and (number? v) (real? v))
         (let ((n (guard (e (#t #f)) (exact (truncate v)))))
           (and (na-char-scalar? n) (integer->char n))))
        (else #f)))

;; --- backings ---------------------------------------------------------------
;; An element kind picks the Chez vector type that holds its elements UNBOXED:
;;
;;   double / float      flvector     (unboxed flonums)
;;   int / long / short   fxvector     (unboxed fixnums)
;;   byte                bytevector   (one signed byte per element)
;;   char / boolean / object          a boxed Chez vector
;;
;; The unboxed backings are not a memory saving alone — a bytevector is 8x
;; smaller than a vector of the same bytes, and the GC walks neither an fxvector
;; nor a bytevector at all, so a large numeric array stops being traced work on
;; every collection.
;;
;; EVERY accessor below dispatches on the BACKING, never on the kind, and a boxed
;; vector is a valid backing for any kind. That is what makes two things work:
;; the WIDENING below (ja-promote! — an int/long array handed a bignum swaps its
;; fxvector for a boxed vector and keeps going), and an array restored from an
;; image written before this change (a vector-backed byte array reads and writes
;; exactly as it did).
(define (na-fl-kind? k) (or (eq? k 'double) (eq? k 'float)))
;; int/long/short — the kinds whose elements are JVM integers, so a fixnum holds
;; one whenever jolt's own numeric tower keeps it a fixnum.
(define (na-fx-kind? k) (or (eq? k 'int) (eq? k 'long) (eq? k 'short)))

;; --- element access ---------------------------------------------------------
;; ja-ref / ja-set! / ja-len and the rest take the ARRAY, not the backing:
;; ja-set! may REPLACE the backing (the widening below), which needs the record
;; to write through. The two ja-backing-* here take the backing their caller
;; already read.
;;
;; MACROS, not procedures: these two are the innermost thing an element access
;; does, and at optimize-level 2 a call does not inline — a procedure here cost
;; ~2ns of an 8ns proven-^longs aget, which is the whole point of that path.
;;
;; The remaining tag test is what transparent widening costs: an int/long array is
;; an fxvector until a bignum store swaps in a boxed vector, so the read has to
;; ask which it is holding — about 1ns on a hinted aget, against a major
;; collection over a live 20M-element array falling from 45ms to 0.4ms because
;; the collector no longer walks it. (A ^doubles read still asks nothing: its
;; flvector is a promise that kind can keep.) fxvector is tested FIRST because
;; the hinted numeric read is the one that exists to be in a tight loop —
;; ^objects, whose backing is always a vector, pays the extra test instead.
(define-syntax ja-backing-len
  (syntax-rules ()
    ((_ b) (let ((v b))
             (cond ((fxvector? v) (fxvector-length v))
                   ((vector? v) (vector-length v))
                   ((string? v) (string-length v))
                   ((bytevector? v) (bytevector-length v))
                   (else (flvector-length v)))))))
(define (ja-len a) (ja-backing-len (jolt-array-vec a)))
;; alength in call position (op registry): an array's length. nil is 0, as
;; (count nil) is: array reads pun nil like collection reads (aget nil is nil,
;; aclone nil is nil). The JVM raises NullPointerException; a :permissive
;; divergence in known-divergences.edn. A write (aset) on nil still raises.
;; Anything else that is not an array (a vector, string, map, list) is the
;; IllegalArgumentException the JVM's reflective RT.alength call raises. It used
;; to answer jolt-count, so code relying on alength to reject a non-array got a
;; plausible number instead (#1677). Every jolt array is a jolt-array record.
(define (jolt-alength a)
  (cond ((jolt-array? a) (ja-len a))
        ((jolt-nil? a) 0)
        (else (throw-jvm 'IllegalArgumentException
                         "No matching method alength found taking 1 args"))))
;; A reference array of component class cls (a JVM name string) over the
;; elements of xs, a Scheme list or any seqable. The interop methods the JVM
;; answers with a typed array (getStackTrace, File.list, Class.getInterfaces...)
;; return one, so alength and .isArray see an array there as they do on the JVM.
;; host/gambit/rt-core.ss has its own, a vector: that host has no arrays.
(define (jolt-ref-array xs cls)
  (make-jolt-array (list->vector (if (list? xs) xs (seq->list xs))) cls))
;; (alength a) through array hint H (the numeric pass's :v-alength): the cast
;; the hint makes (array-hints.ss), so nil does not pun as the unhinted
;; jolt-alength does, and an array of another kind or a non-array is the
;; ClassCastException.
(define (jolt-valength a h)
  (with-array-cast (a h 'length)
    (let ((v (jolt-array-vec a)))
      (if (vector? v) (vector-length v) (ja-len a)))))
;; An out-of-range index on the generic aget/aset path throws the typed JVM
;; exception with the JVM message. The proven ^doubles fast path (jolt-flaget/
;; jolt-flaset below) and the unboxed jolt-vaget/jolt-vaset skip this pre-check —
;; they rely on the backing primitive's own range check, and its condition
;; classifies at inspection time instead (host-faults.ss array-index-whos).
(define (na-oob-throw i n)
  (index-int-check! i)                  ; RT.intCast refuses it first (collections.ss)
  (jolt-throw (jolt-host-throwable "java.lang.ArrayIndexOutOfBoundsException"
                                   (format "Index ~a out of bounds for length ~a" i n))))
;; The bounds test takes the BACKING its caller already read: jolt-array-vec is a
;; checked record accessor (a type test per call), and reading it once per access
;; rather than once per helper is worth ~10% of an untyped aget.
(define (ja-check v i)
  (unless (and (fixnum? i) (fx>=? i 0) (fx<? i (ja-backing-len v)))
    (if (jolt-nil? i)
        (jolt-int-cast-throw i)
        (na-oob-throw i (ja-backing-len v)))))
(define-syntax ja-backing-ref
  (syntax-rules ()
    ((_ b k) (let ((v b) (i k))
               (cond ((fxvector? v) (fxvector-ref v i))
                     ((vector? v) (vector-ref v i))
                     ((string? v) (string-ref v i))
                     ((bytevector? v) (bytevector-s8-ref v i))
                     (else (flvector-ref v i)))))))
(define (ja-ref a i)
  (let ((v (jolt-array-vec a)))
    (ja-check v i)
    (let ((x (ja-backing-ref v i)))
      (if (flonum? x) (na-fl-elem a x) x))))
;; An element of a double or float array, as the array answers it: a float[]
;; element is a java.lang.Float (a jfloat over the flonum the flvector holds).
(define (na-fl-elem a x) (if (eq? (jolt-array-kind a) 'float) (make-jfloat x) x))
;; Widen an fxvector backing to a boxed vector, in place, and answer the new one.
;; THE one place an array's representation changes after construction: jolt's
;; integers promote to bignums past Chez's 2^60 fixnum ceiling (that is the whole
;; numeric model — see test/conformance/known-divergences.edn), so a long array
;; handed Long/MAX_VALUE has to keep it. Rather than refuse the store or lose the
;; value, the array widens once and behaves exactly as it did before this change.
;; Rare by construction: nothing that fits in a JVM int can trigger it.
(define (ja-promote! a)
  (let* ((v (jolt-array-vec a)) (n (fxvector-length v)) (w (make-vector n 0)))
    (do ((i 0 (fx+ i 1))) ((fx=? i n)) (vector-set! w i (fxvector-ref v i)))
    (jolt-array-vec-set! a w)
    ;; the fxvector is garbage now; a pin would hold it for the array's life
    (when (na-large-backing? v) (sa-unpin-for-owner! a))
    w))
;; The char backing's counterpart to ja-promote!, and it exists for the same
;; reason: a Chez string holds CHARACTERS, and jolt cannot stop a program from
;; storing something else in a char[]. The JVM cannot either — (aset chars 0 65)
;; compiles, because 65 is an int and int->char is a widening store — so this is
;; not a corner the type system rules out. A char store keeps the string; anything
;; else swaps in a boxed vector and the array behaves exactly as it did before
;; char arrays got a string backing.
;;
;; An INTEGER is the common non-char store and is NOT promoted: it is the JVM's
;; own char store, so it is narrowed to the character it denotes and the string
;; backing is kept. Promotion is for values a char[] could never hold on the JVM
;; at all (nil, a string, a record), which jolt tolerates rather than refuses.
(define (ja-promote-chars! a)
  (let* ((v (jolt-array-vec a)) (n (string-length v)) (w (make-vector n #\nul)))
    (do ((i 0 (fx+ i 1))) ((fx=? i n)) (vector-set! w i (string-ref v i)))
    (jolt-array-vec-set! a w)
    w))
(define (ja-set! a i x)
  (let ((v (jolt-array-vec a)))
    (ja-check v i)
    (cond ((vector? v) (vector-set! v i x))
          ((string? v)
           (if (char? x)
               (string-set! v i x)
               (let ((c (na-char-of x)))
                 (if c (string-set! v i c) (vector-set! (ja-promote-chars! a) i x)))))
          ((fxvector? v)
           (if (fixnum? x) (fxvector-set! v i x) (vector-set! (ja-promote! a) i x)))
          ;; -128..127, whatever magnitude the caller spelled: na-byte-of is the
          ;; one narrowing seam and bytevector-s8-set! would refuse anything else.
          ;; A value already in range is stored as it is — the common case, and
          ;; na-byte-of's truncate/mask/fold is three operations to answer itself.
          ((bytevector? v)
           (bytevector-s8-set! v i (if (and (fixnum? x) (fx<=? -128 x 127)) x (na-byte-of x))))
          (else (flvector-set! v i (if (flonum? x) x (jolt-double x)))))))
;; Element-wise equality over two arrays — java.util.Arrays/equals. Same backing
;; type on both sides is one `equal?` over the backing (a bytevector or fxvector
;; comparison is a block compare); a promoted array meeting an unpromoted one is
;; the mixed case, and takes the element walk rather than answering #f on a
;; representation difference the caller cannot see.
(define (ja-equal? a b)
  (let ((va (jolt-array-vec a)) (vb (jolt-array-vec b)))
    (if (or (and (vector? va) (vector? vb))
            (and (fxvector? va) (fxvector? vb))
            (and (string? va) (string? vb))
            (and (bytevector? va) (bytevector? vb))
            (and (flvector? va) (flvector? vb)))
        (equal? va vb)
        (let ((n (ja-backing-len va)))
          (and (fx=? n (ja-backing-len vb))
               (let loop ((i 0))
                 (or (fx=? i n)
                     (and (equal? (ja-backing-ref va i) (ja-backing-ref vb i))
                          (loop (fx+ i 1))))))))))
(define (ja->list a)
  (let ((v (jolt-array-vec a)))
    (cond ((vector? v) (vector->list v))
          ((fxvector? v) (fxvector->list v))
          ((string? v) (string->list v))
          ((flvector? v) (let loop ((i (fx- (flvector-length v) 1)) (acc '()))
                           (if (fx<? i 0) acc (loop (fx- i 1) (cons (na-fl-elem a (flvector-ref v i)) acc)))))
          (else (let loop ((i (fx- (ja-backing-len v) 1)) (acc '()))
                  (if (fx<? i 0) acc (loop (fx- i 1) (cons (ja-backing-ref v i) acc))))))))
;; ---- char[] as characters ---------------------------------------------------
;; A char[] is its CHARACTERS to every JVM overload that takes one — Writer.write,
;; PrintStream.print, StringBuilder.append/insert, String.valueOf — where a
;; rendering would put "#object[[C]" in the buffer. These are the one conversion
;; all of those arms share (writer-piece in host-static-classes.ss, sb-piece in
;; string-builder.ss, String/valueOf in host-static-methods.ss).
;;
;; A char array's backing IS a Chez string, so a region is one block copy of its
;; bytes rather than a walk — which is what keeps (.append sb buf 0 65536) off
;; the element-at-a-time path. The boxed-vector arm is the older promoted
;; backing, where an element may be an int the JVM would widen to a char.
;; char-array-arg? and char-array-chunk's bounds report (jvm-range-check) are
;; string-builder.ss's, the shared file every target loads.
(define (char-array-region x off cnt)
  (let ((v (jolt-array-vec x)))
    (cond
      ((and (string? v) (fx=? off 0) (fx=? cnt (string-length v))) (string-copy v))
      ((string? v)
       (let ((out (make-string cnt)))
         (sa-string-copy-range! out 0 v off (fx+ off cnt))
         out))
      ;; A boxed backing may hold surrogate units (a jsurr, or the raw int of
      ;; one): a high unit and the low one after it are the astral character
      ;; they spell, and a unit left unpaired is U+FFFD (values.ss).
      (else
       (let loop ((i 0) (acc '()))
         (if (fx=? i cnt)
             (list->string (reverse acc))
             (let ((u (char-elem->unit (ja-ref x (fx+ off i)))))
               (cond
                 ((char? u) (loop (fx+ i 1) (cons u acc)))
                 ((and (fx<? u #xDC00) (fx<? (fx+ i 1) cnt)
                       (let ((v (char-elem->unit (ja-ref x (fx+ off i 1)))))
                         (and (fixnum? v) (fx>=? v #xDC00) v)))
                  => (lambda (lo) (loop (fx+ i 2) (cons (surrogates->char u lo) acc))))
                 (else (loop (fx+ i 1) (cons jolt-replacement-char acc)))))))))))
;; A char[] element as a char, or as the fixnum of the surrogate unit it is.
(define (char-elem->unit c)
  (cond ((char? c) c)
        ((jsurr? c) (jsurr-unit c))
        (else (let ((n (jnum->exact c)))
                (if (and (fixnum? n) (fx>=? n #xD800) (fx<=? n #xDFFF)) n (integer->char n))))))
(define (char-array->string x) (char-array-region x 0 (ja-len x)))
;; The region for a builder or a stream, which joins a half of a pair at either end to
;; what it is given before or after: a string, or a torn-text (values.ss).
(define (char-array-piece x off cnt)
  (if (or (string? (jolt-array-vec x)) (fx=? cnt 0))
      (char-array-region x off cnt)
      (let* ((unit (lambda (i) (let ((u (char-elem->unit (ja-ref x i)))) (and (fixnum? u) u))))
             (first (unit off)) (last (unit (fx+ off (fx- cnt 1))))
             (lead (and first (fx>=? first #xDC00) first))
             (trail (and last (fx<? last #xDC00) last)))
        (if (or lead trail)
            (let ((from (if lead (fx+ off 1) off)) (to (fx- (fx+ off cnt) (if trail 1 0))))
              (make-torn-text lead (char-array-region x from (fx- to from)) trail))
            (char-array-region x off cnt)))))
(define (char-array-chunk x off cnt who)
  (jvm-range-check who (ja-len x) off (+ off cnt))
  (char-array-piece x off cnt))
;; A fresh byte backing of N bytes, all FILL. From 64KB up it is one the collector
;; never copies (sa-make-large-bytevector): copied, a live 8MB byte array cost a
;; full collection ~1ms instead of ~100us, depending only on where its segments
;; landed (#1225). Below that a copy costs microseconds, and pinning small ones
;; would only fragment the heap.
(define na-large-bytes 65536)
(define (na-new-bytes n fill)
  ;; < not fx<?: a size past the fixnum range must reach make-bytevector's own error
  (if (< n na-large-bytes)
      (make-bytevector n fill)
      (let ((bv (sa-make-large-bytevector n)))
        (unless (fx=? fill 0) (bytevector-fill! bv fill))
        bv)))
;; A long, int or double array's backing (an fxvector or flvector) of 64KB and up
;; is pinned to its array for the array's life (sa-pin-for-owner!), for the reason
;; a byte array of that size is immobile: Chez has no immobile fxvector or flvector
;; to allocate instead, and a mobile one in a mostly free chunk is copied at every
;; full collection -- a 64KB fxvector in a bare Chez heap is, every time (#1227). A
;; huge one (2MB up) is pinned by Chez itself only when it took fresh segments.
;; Pinning instead of a bytevector backing keeps the typed-array hot paths on
;; fxvector and flvector ops.
;; 8192 elements is na-large-bytes of 8-byte slots, written out in make-jolt-array.
(define (na-large-backing? v)
  (or (and (fxvector? v) (fx>=? (fxvector-length v) 8192))
      (and (flvector? v) (fx>=? (flvector-length v) 8192))))
(define (na-pin-large! a v) (sa-pin-for-owner! a v))
(define (na-bytes-copy bv)
  (let ((n (bytevector-length bv)))
    (if (fx<? n na-large-bytes)
        (bytevector-copy bv)
        (let ((r (sa-make-large-bytevector n)))
          (bytevector-copy! bv 0 r 0 n)
          r))))
;; A fresh backing holding the same elements — aclone's copy, and the one
;; java.util.Arrays hands its copyOf results.
(define (ja-copy a)
  (let ((v (jolt-array-vec a)))
    (cond ((vector? v) (vector-copy v))
          ((fxvector? v) (fxvector-copy v))
          ((string? v) (string-copy v))
          ((bytevector? v) (na-bytes-copy v))
          (else (let* ((n (flvector-length v)) (r (make-flvector n 0.0)))
                  (do ((i 0 (fx+ i 1))) ((fx=? i n) r) (flvector-set! r i (flvector-ref v i))))))))
;; --- building a backing -----------------------------------------------------
;; An init value the kind's unboxed backing cannot hold — a bignum for an
;; fxvector, anything non-numeric — starts the array boxed rather than raising:
;; same rule as promotion, decided once at construction.
;; A negative length is the JVM's NegativeArraySizeException with the length as
;; its message, as (double-array -1) raises there, rather than the Chez
;; constructor's "-1 is not a valid flvector length" surfacing as a
;; ClassCastException.
(define (na-check-length n)
  (when (< n 0) (throw-jvm 'NegativeArraySizeException (number->string n))))
(define (na-make-backing n kind init)
  (let ((n (exact n)) (init (na-elem-of kind init)))
    (na-check-length n)
    (cond ((na-fl-kind? kind) (make-flvector n init))
          ((na-fx-kind? kind) (if (fixnum? init) (make-fxvector n init) (make-vector n init)))
          ((eq? kind 'byte) (na-new-bytes n (na-byte-of init)))
          ;; A char array is a Chez STRING: the elements are characters and a
          ;; string is the carrier that holds them unboxed, exactly as an
          ;; fxvector holds an int array's. It also removes a conversion at
          ;; every seam a char[] actually meets — a reader fills one straight
          ;; from the port, (String. chars) is a substring of it — where a
          ;; boxed vector made each of those a per-character copy. An init the
          ;; backing cannot hold starts the array boxed, the same rule the
          ;; fxvector arm above follows.
          ((eq? kind 'char) (let ((c (na-char-of init)))
                              (if c (make-string n c) (make-vector n init))))
          (else (make-vector n init)))))
;; The one way elements become a backing: WALK is called with a PUT that takes one
;; element and answers #f once LIMIT of them are in (#f: no limit). They go straight
;; into the kind's own backing, which starts at CAP and doubles, so an array costs
;; about its own size to build and no stack. It went through three lists of the
;; elements, the last made by Chez's recursive map: (byte-array (repeat 8388608 b))
;; took ~400MB and a stack 8 million frames deep. An element the unboxed backing
;; cannot hold (a bignum among longs, a surrogate among chars) moves the array to a
;; plain vector, as does a kind with no unboxed backing. With a LIMIT the slots left
;; over hold DEFAULT.
(define (na-fill kind limit cap default walk)
  (let ((coerced? (or (na-coerced-kind? kind) (eq? kind 'char)))
        (buf (and (or (na-fl-kind? kind) (na-fx-kind? kind) (eq? kind 'byte) (eq? kind 'char))
                  (na-make-backing (or limit (fxmax cap 1)) kind default)))
        (boxed '())                     ; newest first, once there is no BUF
        (i 0))
    (define (resized n)
      (let ((b (na-make-backing n kind default)) (m (fxmin i n)))
        (cond ((flvector? buf) (flvector-copy! buf 0 b 0 m))
              ((fxvector? buf) (fxvector-copy! buf 0 b 0 m))
              ((bytevector? buf) (bytevector-copy! buf 0 b 0 m))
              (else (sa-string-copy-range! b 0 buf 0 m)))
        b))
    (define (store! x)
      (cond ((flvector? buf) (flvector-set! buf i x) #t)
            ((fxvector? buf) (and (fixnum? x) (begin (fxvector-set! buf i x) #t)))
            ;; narrowed on the way in, so the seq of a byte array agrees with what
            ;; a raw-byte consumer reads out of it
            ((bytevector? buf) (bytevector-s8-set! buf i (na-byte-of x)) #t)
            (else (and (char? x) (begin (string-set! buf i x) #t)))))
    (walk (lambda (x0)
            (and (not (eqv? i limit))
                 (let ((x (if coerced? (na-elem-of kind x0) x0)))
                   (when (and buf (fx=? i (ja-backing-len buf))) (set! buf (resized (fx* 2 i))))
                   (unless (and buf (store! x))
                     (when buf
                       (do ((k 0 (fx+ k 1))) ((fx=? k i))
                         (set! boxed (cons (ja-backing-ref buf k) boxed)))
                       (set! buf #f))
                     (set! boxed (cons x boxed)))
                   (set! i (fx+ i 1))
                   #t))))
    (cond ((not buf)
           (let ((v (make-vector (or limit i) default)))
             (do ((k (fx- i 1) (fx- k 1)) (l boxed (cdr l))) ((null? l) v)
               (vector-set! v k (car l)))))
          ((or limit (fx=? i (ja-backing-len buf))) buf)
          (else (resized i)))))
(define (na-kind-default kind)
  (cond ((na-fl-kind? kind) 0.0) ((eq? kind 'char) #\nul) ((eq? kind 'boolean) #f)
        ((na-ref-kind? kind) jolt-nil) (else 0)))
;; Each element of the seqable X to PUT, until it answers #f. A vector's run is
;; walked in place, as seq->list does.
(define (na-walk-seq x put)
  (let loop ((s (jolt-seq x)))
    (cond ((jolt-nil? s) #t)
          ((and (cseqv? s) (cseqv-cvec s))
           (let* ((v (cseqv-cvec s)) (cr (cseqv-crest s)) (n (pvec-count v)))
             (let run ((i (cseqv-ci s)))
               (cond ((fx<? i n) (and (put (pvec-nth-in-range v i)) (run (fx+ i 1))))
                     (cr (loop (jolt-seq cr)))
                     (else #t)))))
          (else (and (put (seq-first s)) (loop (seq-step s)))))))
(define (na-seq->backing x kind)
  (cond ((na-ref-kind? kind) (list->vector (seq->list x)))
        ((eq? kind 'boolean)
         (let ((v (list->vector (seq->list x))))
           (do ((i 0 (fx+ i 1))) ((fx=? i (vector-length v)) v)
             (unless (boolean? (vector-ref v i)) (na-elem-refuse kind (vector-ref v i))))))
        (else (na-fill kind #f 8 (na-kind-default kind) (lambda (put) (na-walk-seq x put))))))

;; Copy n elements from SRC at soff into DST at doff — the region move behind
;; System/arraycopy, a ByteBuffer bulk get/put and a heap slice. Two bytevector
;; backings are one block move (memmove-shaped, so an overlapping region inside
;; one byte array is correct without the backwards walk). The element-wise
;; fallback walks backwards for a forward overlap in the same backing.
(define (ja-copy-range! src soff dst doff n)
  (let ((sv (jolt-array-vec src)) (dv (jolt-array-vec dst)))
    (cond
      ((and (bytevector? sv) (bytevector? dv)) (bytevector-copy! sv soff dv doff n))
      ;; Two unboxed backings of one kind are a block move too: no element is
      ;; converted between them, and flvector-copy! / fxvector-copy! handle an
      ;; overlap as memmove does. Element by element through ja-ref/ja-set! a
      ;; double cost ~15ns and a boxed flonum. Different kinds (a long-array
      ;; into an int-array) still take the walk, which narrows.
      ((and (flvector? sv) (flvector? dv) (eq? (jolt-array-kind src) (jolt-array-kind dst)))
       (flvector-copy! sv soff dv doff n))
      ((and (fxvector? sv) (fxvector? dv) (eq? (jolt-array-kind src) (jolt-array-kind dst)))
       (fxvector-copy! sv soff dv doff n))
      ;; string-copy! is specified to act as if through a temporary, so an
      ;; overlapping region inside one char array is correct without the
      ;; descending walk below — the same reason the bytevector arm is here.
      ((and (string? sv) (string? dv)) (sa-string-copy-range! dv doff sv soff (+ soff n)))
      ;; Plain Object[] has a vector backing and accepts every reference.
      ((and (eq? (jolt-array-kind src) 'object) (eq? (jolt-array-kind dst) 'object))
       (vector-copy! sv soff dv doff n))
      ((and (eq? sv dv) (< soff doff))
       (let loop ((i (- n 1)))
         (when (>= i 0) (ja-set! dst (+ doff i) (ja-ref src (+ soff i))) (loop (- i 1)))))
      (else
       (let loop ((i 0))
         (when (< i n) (ja-set! dst (+ doff i) (ja-ref src (+ soff i))) (loop (+ i 1))))))))

;; --- the raw-bytes seam ------------------------------------------------------
;; A byte array and a Chez bytevector now hold their bytes the same way, so the
;; bridge in both directions is a block copy where it used to be an element loop
;; with a sign fold per byte. Both directions COPY: a bytevector handed to
;; na-bv->bytearray usually belongs to the caller (a port read buffer), and
;; na-bytearray->bv's result travels to decoders that must not see later writes.
;;
;; A boxed backing (a promoted array, or one restored from an older image) still
;; takes the loop — hence the pair of arms rather than a bare bytevector-copy.
(define (ja-bytes->bv! a off bv bvoff n)   ; byte array -> bytevector
  (let ((v (jolt-array-vec a)))
    (if (bytevector? v)
        (bytevector-copy! v off bv bvoff n)
        (do ((i 0 (fx+ i 1))) ((fx=? i n))
          (bytevector-s8-set! bv (fx+ bvoff i) (na-byte-of (ja-backing-ref v (fx+ off i))))))))
(define (ja-bv->bytes! bv bvoff a off n)   ; bytevector -> byte array
  (let ((v (jolt-array-vec a)))
    (if (bytevector? v)
        (bytevector-copy! bv bvoff v off n)
        (do ((i 0 (fx+ i 1))) ((fx=? i n))
          (vector-set! v (fx+ off i) (na-u8->byte (bytevector-u8-ref bv (fx+ bvoff i))))))))

;; --- the java.nio buffer seam ------------------------------------------------
;; java/byte-buffer.ss is shared with Gambit, which has no arrays; these are the
;; array operations it asks the host for (rt-core.ss answers them there).
;;
;; A heap ByteBuffer reads and writes the OCTETS of the byte array it wraps, so
;; a write through either is visible to the other. A byte array restored from an
;; image older than the bytevector backing still holds a boxed vector; it moves
;; onto a bytevector here, once, which every ja-* accessor reads the same way.
(define (nb-host-bytes a)
  (and (jolt-array? a) (eq? (jolt-array-kind a) 'byte)
       (let ((v (jolt-array-vec a)))
         (if (bytevector? v)
             v
             (let ((bv (make-bytevector (vector-length v))))
               (do ((i 0 (fx+ i 1))) ((fx=? i (vector-length v)))
                 (bytevector-s8-set! bv i (na-byte-of (vector-ref v i))))
               (jolt-array-vec-set! a bv)
               bv)))))
(define (nb-host-new-bytes n) (make-jolt-array (na-new-bytes n 0) 'byte))
(define (nb-host-array? a kind) (and (jolt-array? a) (eq? (jolt-array-kind a) kind)))
(define (nb-host-array-len a) (ja-len a))
(define (nb-host-array-ref a i) (ja-ref a i))
(define (nb-host-array-set! a i v) (ja-set! a i v))
;; One char of a char array: a string backing (every char array that only ever
;; held chars) is one string-ref/-set!; anything else takes ja-ref/ja-set!,
;; which also raises the out-of-range index.
(define (nb-host-char-ref a i)
  (let ((v (jolt-array-vec a)))
    (if (and (string? v) (fixnum? i) (fx>=? i 0) (fx<? i (string-length v)))
        (string-ref v i)
        (ja-ref a i))))
(define (nb-host-char-set! a i c)
  (let ((v (jolt-array-vec a)))
    (if (and (string? v) (char? c) (fixnum? i) (fx>=? i 0) (fx<? i (string-length v)))
        (string-set! v i c)
        (ja-set! a i c))))
(define (nb-host-char-string a)          ; the string a char array holds, or #f
  (let ((v (jolt-array-vec a))) (and (string? v) v)))
(define (nb-host-chars->string a from to)   ; a char array's [from, to) as a string
  (let ((v (jolt-array-vec a)))
    (if (string? v)
        (substring v from to)
        (char-array-region a from (fx- to from)))))
(define (nb-host-new-array kind n)
  (make-jolt-array (na-make-backing n kind (case kind ((float double) 0.0) ((char) #\nul) (else 0))) kind))

;; A byte array's elements are signed-byte-folded by na-fill, the same
;; coercion aset applies through na-elem-of — so (into-array Byte/TYPE …) stores
;; bytes rather than whatever magnitude it was handed.
;; (T-array coll) from a vector or another array has a count and indexed
;; elements, so a double/float/long/int/short array is filled straight from
;; them, coercing each element on the way in. The general route builds the seq,
;; drains it to a list, maps a second list of coerced elements and only then
;; fills — 3x the walk for a vector, and ~60ns an element for an array, whose seq
;; steps through the generic first/next. The answer is the one the general route
;; packs: an flvector for the float kinds; an fxvector for the integer kinds while
;; every coerced element is a fixnum, and otherwise #f, so a value that needs the
;; boxed backing goes the general way and is decided there.
;; The two indexed sources, walked as (walk src (i e) body): BODY runs per
;; element with I its index and E the element, and answers #f to stop the walk,
;; which then answers #f; a finished walk answers #t. A vector is walked a leaf
;; at a time — one descent per 32 elements, not one per element.
(define-syntax na-walk-pvec
  (syntax-rules ()
    ((_ p0 (i e) body)
     (let* ((p p0) (n (pvec-count p)))
       (let chunk ((base 0))
         (if (fx>=? base n)
             #t
             (let-values (((c off) (pv-leaf-for p base)))
               (let ((m (fxmin (fx- (vector-length c) off) (fx- n base))))
                 (let run ((j 0))
                   (cond ((fx=? j m) (chunk (fx+ base m)))
                         ((let ((i (fx+ base j)) (e (vector-ref c (fx+ off j)))) body)
                          (run (fx+ j 1)))
                         (else #f)))))))))))
(define-syntax na-walk-backing
  (syntax-rules ()
    ((_ v0 (i e) body)
     (let* ((v v0) (n (ja-backing-len v)))
       (let run ((i 0))
         (cond ((fx=? i n) #t)
               ((let ((e (ja-backing-ref v i))) body) (run (fx+ i 1)))
               (else #f)))))))

(define-syntax na-indexed-backing
  (syntax-rules ()
    ((_ n0 kind0 walk src)
     (let ((n n0) (kind kind0))
       (cond
         ((na-fl-kind? kind)
          ;; A double element into a double array is stored as it is; asking
          ;; na-elem-of (a case over the kinds) per element was half the fill.
          (let ((fv (make-flvector n 0.0)) (dbl? (eq? kind 'double)))
            (walk src (i e)
                  (begin (flvector-set! fv i (if (and dbl? (flonum? e)) e (na-elem-of kind e)))
                         #t))
            fv))
         ((na-fx-kind? kind)
          (let ((xv (make-fxvector n 0)))
            (and (walk src (i e)
                       (let ((x (na-elem-of kind e)))
                         (and (fixnum? x) (begin (fxvector-set! xv i x) #t))))
                 xv)))
         ((eq? kind 'byte)
          (let ((bv (na-new-bytes n 0)))
            (walk src (i e) (begin (bytevector-s8-set! bv i (na-byte-of e)) #t))
            bv))
         ((eq? kind 'char)
          (let ((st (make-string n)))
            (and (walk src (i e)
                       (let ((c (na-elem-of 'char e))) (and (char? c) (begin (string-set! st i c) #t))))
                 st)))
         (else #f))))))

(define (na-from-indexed x kind)
  (and (or (na-fl-kind? kind) (na-fx-kind? kind) (eq? kind 'byte) (eq? kind 'char))
       (cond
         ((pvec? x) (na-indexed-backing (pvec-count x) kind na-walk-pvec x))
         ((jolt-array? x)
          (let ((v (jolt-array-vec x)))
            (na-indexed-backing (ja-backing-len v) kind na-walk-backing v)))
         (else #f))))

(define (na-from-seq x kind)
  ;; pvec-v returns a fresh flat copy, including for tail-only vectors.
  (make-jolt-array (or (and (eq? kind 'object) (pvec? x) (pvec-v x))
                       (na-from-indexed x kind)
                       (na-seq->backing x kind))
                   kind))

;; (T-array size init) has TWO forms on the JVM, and Numbers.T_array picks between
;; them with an instanceof: an init that is the element's own scalar type fills
;; every slot, and ANYTHING ELSE is a seq that fills a PREFIX, the tail staying at
;; the element default. jolt only ever had the first, so (int-array 3 [1 2]) built
;; three slots each holding the vector [1 2] instead of [1 2 0] — an int array whose
;; elements are not ints. na-scalar-init? is that instanceof, per kind: Number for
;; the numeric kinds, Character for char, Boolean for boolean.
;;
;; 'object is deliberately exempt and keeps the fill it has always done: the JVM
;; gives object-array no 2-arity at all (it raises ArityException), so there is no
;; reference behaviour to match and nothing to be wrong about — narrowing it to a
;; prefix fill would be jolt inventing a second rule, not adopting the JVM's.
(define (na-scalar-init? kind v)
  (cond ((na-ref-kind? kind) #t)
        ((eq? kind 'char) (char? v))
        ((eq? kind 'boolean) (boolean? v))
        (else (na-number? v))))

;; The seq form. Filled by na-fill, as the (T-array coll) constructor is, so byte
;; narrowing, the choice of backing and the boxing fallback are decided in one place.
;; No more than N elements are taken: the init may have no end.
;;
;; A nil init seqs to nothing, which lands on an all-default array: that is the
;; JVM's answer too (RT.seq(null) is null, so its fill loop runs zero times).
(define (na-init-prefix-backing n kind init default)
  (let ((n (exact n)))
    (na-check-length n)
    (na-fill kind n n default (lambda (put) (na-walk-seq init put)))))

;; (T-array size) | (T-array size init) | (T-array seq)
(define (na-num-array a rest init kind)
  (if (na-number? a)
      (if (and (pair? rest) (not (na-scalar-init? kind (car rest))))
          (make-jolt-array (na-init-prefix-backing (na-size a) kind (car rest) init) kind)
          (make-jolt-array (na-make-backing (na-size a) kind (if (pair? rest) (car rest) init)) kind))
      (na-from-seq a kind)))

;; numeric tower: array element defaults / narrowed bytes / count are
;; EXACT integers (= JVM byte/short/int), matching exact integer literals.

;; A byte-array element is a SIGNED byte, -128..127, like the JVM's byte[]: a value
;; above 127 reads negative, so (neg? b), a (bit-and b 0xff) mask, and arithmetic
;; over a high byte all behave as they do on the JVM. na-byte-of is the ONE place a
;; value entering a byte array is narrowed — Byte.byteValue() semantics: truncate
;; toward zero (the JVM's d2i, not floor — (byte-array [-1.9]) is -1, not -2), take
;; the low 8 bits, fold the sign bit. na-bytearray->bv masks back to 0..255 at the
;; raw-byte seam, so the two carriers round-trip byte-exactly.
(define (na-u8->byte b) (if (fx<? b 128) b (fx- b 256)))
;; The fixnum arm is the same answer by a shorter route, not a second rule: a
;; fixnum IS its own (exact (truncate v)), so all that is left of the general
;; case is the mask and the fold. Worth splitting because the general case spends
;; three GENERIC (bignum-capable) operations to discover that — 14.5ns — and every
;; door into a byte array comes through here: into-array, Arrays/fill,
;; na-fill, and the untyped aset.
(define (na-byte-of v)
  (if (fixnum? v)
      (na-u8->byte (fxand v #xff))
      (na-integral-of 'byte v 8)))

;; What a value becomes when it is STORED in a primitive array: Number's
;; xxxValue, which is how Numbers.T_array fills one from a seq or an init and how
;; the JVM narrows a primitive. An int[] holds (int) of what it is given — 1.7 is
;; 1, 1/2 is 0, 1.5M is 1 — a double saturates at the int range first, and a
;; short[] or byte[] keeps the low bits of that; a long[] wraps a bignum to 64
;; bits; a double[] holds the double value and a float[] the nearest float.
;; A value that is no number is refused, and so is anything but a char in a
;; char[] or a boolean in a boolean[]: with the cast T_array makes of an element
;; here, and with aset's own refusal where aset stores (na-store-elem).
(define (na-coerced-kind? kind) (memq kind '(int long short byte double float boolean)))
(define (na-elem-of kind v)
  (case kind
    ((int) (if (and (fixnum? v) (fx<=? -2147483648 v 2147483647)) v (na-integral-of kind v 32)))
    ((long) (if (fixnum? v) v (na-integral-of kind v 64)))
    ((short) (if (and (fixnum? v) (fx<=? -32768 v 32767)) v (na-integral-of kind v 16)))
    ((byte) (if (and (fixnum? v) (fx<=? -128 v 127)) v (na-byte-of v)))
    ((double) (if (flonum? v) v (na-double-of kind v)))
    ((float) (cond ((flonum? v) (flsingle v))
                   ((fixnum? v) (exact->single v))
                   ((na-number? v) (jolt-unchecked-float->flonum v))
                   (else (na-elem-refuse kind v))))
    ((boolean) (if (boolean? v) v (na-elem-refuse kind v)))
    ((char) (if (na-char-elem? v) v (na-elem-refuse kind v)))
    (else v)))
(define (na-char-elem? v) (or (char? v) (jsurr? v)))
(define (na-number? v) (or (number? v) (jfloat? v) (jolt-num-slow? v)))
(define (na-double-of kind v)
  (cond ((fixnum? v) (fixnum->flonum v))
        ((na-number? v) (jolt-double v))
        (else (na-elem-refuse kind v))))
;; Can an array of primitive KIND hold V at all? True of every reference kind.
(define (na-elem-ok? kind v)
  (case kind
    ((int long short byte double float) (na-number? v))
    ((boolean) (boolean? v))
    ((char) (na-char-elem? v))
    (else #t)))
(define (na-elem-refuse kind v)
  (let ((to (case kind
              ((boolean) "java.lang.Boolean")
              ((char) "java.lang.Character")
              (else "java.lang.Number"))))
    (jolt-cast-throw v to
                     (string-append "Cannot invoke \"" to "." (symbol->string kind)
                                    "Value()\" because the return value of "
                                    "\"clojure.lang.ISeq.first()\" is null"))))
;; What aset stores: V as the element kind holds it, or the refusal of a call no
;; overload of RT.aset takes.
;; The element a kind is usually handed is taken first, in one test.
(define (na-store-elem kind v)
  (case kind
    ((long) (if (fixnum? v) v (na-store-elem-slow kind v)))
    ((double) (if (flonum? v) v (na-store-elem-slow kind v)))
    ((byte) (if (and (fixnum? v) (fx<=? -128 v 127)) v (na-store-elem-slow kind v)))
    ((int) (if (and (fixnum? v) (fx<=? -2147483648 v 2147483647)) v (na-store-elem-slow kind v)))
    ((char) (if (char? v) v (na-store-elem-slow kind v)))
    ((boolean) (if (boolean? v) v (na-store-elem-slow kind v)))
    ((short float) (na-store-elem-slow kind v))
    (else v)))
(define (na-store-elem-slow kind v)
  (if (na-elem-ok? kind v) (na-elem-of kind v) (na-no-aset)))
;; java.lang.reflect.Array.set's refusal of V for a primitive array of KIND.
(define (na-check-reflective! kind v)
  (unless (na-elem-ok? kind v)
    (throw-jvm 'IllegalArgumentException
               (if (jolt-nil? v) jolt-nil "argument type mismatch"))))
(define (na-no-aset)
  (throw-jvm 'IllegalArgumentException "No matching method aset found taking 3 args"))
;; Can java.lang.reflect.Array store a value of primitive type FROM in an array of
;; kind TO, or read an element of kind FROM as a TO? As its own type, and as one it
;; widens to.
(define (na-widens? from to)
  (or (eq? from to)
      (and (memq to (case from
                      ((byte) '(short int long float double))
                      ((short char) '(int long float double))
                      ((int) '(long float double))
                      ((long) '(float double))
                      ((float) '(double))
                      (else '())))
           #t)))
(define (na-check-widens! from to)
  (unless (na-widens? from to)
    (throw-jvm 'IllegalArgumentException "argument type mismatch")))
;; V widened to TO.
(define (na-widen v to)
  (let ((v (if (and (na-char-elem? v) (not (eq? to 'char))) (char-or-unit->integer v) v)))
    (case to
      ((double) (jolt-double v))
      ((float) (jolt-float v))
      (else v))))
;; What java.lang.reflect.Array.set stores in a primitive array of KIND for V, where a
;; char widens to a wider number, or its refusal.
(define (na-reflective-elem kind v)
  (let ((v (if (and (na-char-elem? v) (na-widens? 'char kind)) (na-widen v kind) v)))
    (na-check-reflective! kind v)
    v))
;; The kind of ARR, for a member that takes a primitive array only.
(define (na-prim-kind arr)
  (cond ((jolt-nil? arr) (throw-jvm 'NullPointerException jolt-nil))
        ((not (jolt-array? arr)) (throw-jvm 'IllegalArgumentException "Argument is not an array"))
        ((na-ref-kind? (jolt-array-kind arr))
         (throw-jvm 'IllegalArgumentException "Argument is not an array of primitive type"))
        (else (jolt-array-kind arr))))
;; The checked cast to primitive type KIND of a boxed value: (int v), (byte v) and
;; the others, which aset-int's family and into-array with a type put V through.
;; (int v) of a boxed double goes through longCast first, so one past the int range is
;; the ArithmeticException "integer overflow", not the IllegalArgumentException a
;; primitive (int 1e10) raises.
(define (na-checked-cast kind)
  (case kind
    ((int) (lambda (v) (jolt-int-cast (if (flonum? v) (jolt-long-cast v) v))))
    ((long) jolt-long-cast)
    ((short) jolt-short-cast)
    ((byte) jolt-byte-cast)
    ((double) jolt-double)
    ((float) jolt-float)
    ((char) jolt-char)
    (else jolt-boolean)))
;; Two's-complement BITS-wide fold of an exact integer.
(define (na-wrap n bits)
  (let ((m (bitwise-bit-field n 0 bits)))
    (if (bitwise-bit-set? m (- bits 1)) (- m (expt 2 bits)) m)))
;; The JLS narrowing of a double: NaN is 0, a long saturates at 64 bits, and an
;; int and anything narrower saturates at 32 before keeping its low bits.
(define (na-double->integral d bits)
  (if (nan? d)
      0
      (let ((w (if (= bits 64) 64 32)))
        (na-wrap (cond ((>= d (expt 2.0 (- w 1))) (- (expt 2 (- w 1)) 1))
                       ((<= d (- (expt 2.0 (- w 1)))) (- (expt 2 (- w 1))))
                       (else (exact (truncate d))))
                 bits))))
(define (na-integral-of kind v bits)
  (cond ((and (number? v) (exact? v)) (na-wrap (if (integer? v) v (truncate v)) bits))
        ((flonum? v) (na-double->integral v bits))
        ((jfloat? v) (na-double->integral (jfloat-fl v) bits))
        ;; BigDecimal.intValue/longValue: truncate, then the low bits
        ((jolt-num-slow? v) (na-wrap (jolt-integral-value-slow v (if (= bits 64) 64 32)) bits))
        (else (na-elem-refuse kind v))))

;; --- constructors -----------------------------------------------------------
(define na-object-array
  (case-lambda
    ((a)
     (cond ;; The generic path narrows larger numeric sizes through Number.intValue.
     ((and (fixnum? a) (fx<=? 0 a 2147483647)) (%make-jolt-array (make-vector a jolt-nil) 'object))
           ((pvec? a) (%make-jolt-array (pvec-v a) 'object))
           (else (na-num-array a '() jolt-nil 'object))))
    ((a . rest) (na-num-array a rest jolt-nil 'object))))
;; integer kinds default to exact 0 (JVM int/long/short 0 -> "0", not "0.0").
(define (na-int-array a . rest)     (na-num-array a rest 0 'int))
(define (na-long-array a . rest)    (na-num-array a rest 0 'long))
(define (na-short-array a . rest)   (na-num-array a rest 0 'short))
(define (na-double-array a . rest)  (na-num-array a rest 0.0 'double))
(define (na-float-array a . rest)   (na-num-array a rest 0.0 'float))
(define (na-boolean-array a . rest) (na-num-array a rest #f 'boolean))
;; char-array is a real 'char array (instance? "[C"), seqing as chars via the
;; dispatchers below — io/reader (extended here) and str/slurp consume the seq.
(define (na-char-array a . rest)
  (cond
    ;; .toCharArray is now a COPY OF THE STRING, not a walk over it: the backing
    ;; and the source are the same representation, so one string-copy replaces a
    ;; character-at-a-time fill (and, before that, a cons per character plus a
    ;; second walk over the list).
    ((string? a) (make-jolt-array (string-copy a) 'char))
    ;; (char-array n) — make-string rather than make-vector. This is the whole of
    ;; the ~140x allocation gap: a boxed vector of n characters is n POINTERS the
    ;; collector must trace on every major GC, while a string of n characters is
    ;; a flat, untraced block half the size. It still initializes every element
    ;; (Chez has no lazily-zeroed allocation the way the JVM's new char[n] gets
    ;; zero pages from the OS), so parity is not the claim — but the cost falls
    ;; to what filling a string costs.
    ;; The init went unread until jolt-6g1: every sibling constructor threaded
    ;; `rest` through na-num-array and this one dropped it on the floor, so
    ;; (char-array 3 \.) answered three NULs. It takes the same route as the others
    ;; now, which also gives it the seq form ((char-array 3 "ab") is [\a \b \nul]).
    ;; The 1-arg case is unchanged and still bottoms out in (make-string n #\nul)
    ;; — na-make-backing's char arm — so the flat, untraced backing described
    ;; above is what it still allocates.
    ((na-number? a) (na-num-array a rest #\nul 'char))
    ;; (char-array coll) casts each element to Character. A surrogate unit (a
    ;; jsurr) is a char[] element on the JVM but no Chez char, so an array
    ;; holding one takes the boxed backing, as ja-set! promotes to for the same
    ;; store.
    (else
     (na-from-seq a 'char))))
;; Chez bytevector -> jolt byte-array. The inbound half of the raw-bytes seam:
;; every producer of a byte-array from raw bytes — .getBytes, stream reads,
;; Files/readAllBytes, Base64, FFI — funnels through here. One block copy now
;; that the two carriers agree on representation; the copy stays because the
;; caller's bytevector is usually a buffer it goes on writing into.
(define (na-bv->bytearray bv) (make-jolt-array (na-bytes-copy bv) 'byte))
;; (byte-array n [init]) | (byte-array coll). Also coerces the host's OTHER byte
;; carrier — a Chez bytevector (what the charset encoders produce) — and a string's
;; UTF-8 bytes, so bytevector and byte-array interconvert across interop seams.
(define (na-byte-array a . rest)
  (cond
    ;; na-num-array, not na-make-backing directly: byte-array keeps its own cond
    ;; for the bytevector/string doors below, but the size+init door is the same
    ;; one every other constructor uses and needs the same seq form — before
    ;; jolt-6g1 (byte-array 3 [1 2]) died in na-byte-of trying to narrow the vector
    ;; itself to a byte, where the JVM answers [1 2 0]. An out-of-range scalar
    ;; still narrows exactly as before (na-make-backing's byte arm).
    ((na-number? a) (na-num-array a rest 0 'byte))
    ((bytevector? a) (na-bv->bytearray a))
    ((string? a) (na-bv->bytearray (string->utf8 a)))
    (else (na-from-seq a 'byte))))
;; jolt byte-array -> Chez bytevector (for String decode / utf8->string), the
;; outbound half of the same seam.
(define (na-bytearray->bv arr)
  (let* ((n (ja-len arr)) (bv (make-bytevector n)))
    (ja-bytes->bv! arr 0 bv 0 n)
    bv))
;; (make-array len) | (make-array type len & more-dims). Each extra dimension is
;; an array of the inner arrays, as Array.newInstance(type, dims...) builds: the
;; outer kind is the inner array's class, so (make-array String 2 3) is a
;; String[][] of two String[3]s. Every dimension is cast to an int before the first
;; array is made.
(define (na-dimension n)
  (let ((n (na-idx n))) (index-int-check! n) n))
(define (na-make-array a . rest)
  (when (and (na-number? a) (pair? rest)) (jolt-cast-throw a "java.lang.Class"))
  (let* ((typed? (not (na-number? a)))
         (_ (when (and typed? (null? rest))
              (throw-jvm 'ArityException "Wrong number of args (1) passed to: clojure.core/make-array")))
         (kind (if typed? (na-type-kind a) 'object))
         (dims (map na-dimension (if typed? rest (list a)))))
    (let build ((kind kind) (dims dims))
      (if (null? (cdr dims))
          (make-jolt-array (na-make-backing (car dims) kind (na-zero-of kind)) kind)
          (let* ((n (car dims)) (v (begin (na-check-length n) (make-vector n))))
            (do ((i 0 (fx+ i 1))) ((fx=? i n))
              (vector-set! v i (build kind (cdr dims))))
            (make-jolt-array v (let wrap ((k kind) (n (length (cdr dims))))
                                 (if (fx=? n 0) k (wrap (na-array-of-kind k) (fx- n 1))))))))))
;; Does what is known of the last store let one of V into an array of KIND? It is
;; the check's hit path spelled inline, since three calls deep it cost a String[]
;; store a third of its time: a String into a String[] (eq? on the kind the
;; constructors hand out), nil, or the value's class matching the last yes the slow
;; path kept (na-store-memo). A miss is not a no: it goes on to na-ref-store-check!,
;; which asks the class model.
(define na-store-memo (vector #f #f))
(define-syntax na-store-key-fast
  (syntax-rules ()
    ((_ x) (cond ((flonum? x) 'flonum) ((fixnum? x) 'fixnum) ((string? x) 'string)
                 ((jrec? x) (jrec-desc x))
                 (else (instance-kind-key x))))))
(define-syntax na-store-ok-fast?
  (syntax-rules ()
    ((_ kind v)
     (let ((k kind) (x v))
       (or (and (string? x) (eq? k na-string-kind))
           (let ((m na-store-memo))
             ;; the memo is always the two-slot vector built here, so the
             ;; reads skip vector-ref's type and bounds checks
             (and (eq? (sa-uvector-ref m 0) k) (eq? (sa-uvector-ref m 1) (na-store-key-fast x))))
           (jolt-nil? x))))))
;; (into-array coll) | (into-array type coll). The typed form honors its element
;; type, so (into-array Integer/TYPE …) is an int[] and (into-array String …) a
;; String[]. The untyped form takes the class of the first element, as
;; RT.seqToTypedArray does ((into-array ["a"]) is a String[]; an empty or
;; nil-headed seq is an Object[]).
;;
;; Each element is checked against the component class as Array.set checks it,
;; and one that cannot be stored is the JVM's IllegalArgumentException "array
;; element type mismatch". The check is na-ref-storable?'s, so it refuses only
;; what the class model can definitely place outside the component class. Into an
;; array of int, short, byte, char or float RT.seqToTypedArray casts each element
;; instead, so one out of range is refused by the cast.
(define (na-check-elements! kind xs)
  (for-each (lambda (x)
              (unless (or (na-store-ok-fast? kind x) (na-ref-storable? kind x))
                (throw-jvm 'IllegalArgumentException "array element type mismatch")))
            xs))
(define (na-ref-array-of kind x)
  (let ((xs (seq->list (jolt-seq x))))
    (when (string? kind) (na-check-elements! kind xs))
    (make-jolt-array (list->vector xs) kind)))
;; The array kind the untyped into-array takes from its first element: the
;; common heads by their Scheme type (the class arms cost more than the array),
;; anything else through its class name.
(define (na-head-kind head)
  (cond ((jolt-nil? head) 'object)
        ((fixnum? head) "java.lang.Long")
        ((string? head) na-string-kind)
        ((keyword-t? head) "clojure.lang.Keyword")
        ((flonum? head) "java.lang.Double")
        ((symbol-t? head) "clojure.lang.Symbol")
        ((char? head) "java.lang.Character")
        ((boolean? head) "java.lang.Boolean")
        (else (let ((n (jolt-class-name head)))
                ;; a boxed head names its wrapper class, never a primitive kind
                (let ((k (if (string? n) (na-name-kind n) 'object)))
                  (if (na-ref-kind? k) k 'object))))))
(define (na-into-array a . rest)
  (if (pair? rest)
      (let ((kind (na-type-kind a)))
        (if (na-ref-kind? kind)
            (na-ref-array-of kind (car rest))
            (let* ((xs (seq->list (jolt-seq (car rest))))
                   (elem (if (memq kind '(int short byte char float))
                             (na-checked-cast kind)
                             (lambda (x) (na-reflective-elem kind x)))))
              (make-jolt-array (na-fill kind #f (length xs) (na-kind-default kind)
                                        (lambda (put) (for-each (lambda (x) (put (elem x))) xs)))
                               kind))))
      (let* ((xs (seq->list (jolt-seq a)))
             (kind (if (null? xs) 'object (na-head-kind (car xs)))))
        ;; The rest of the seq is checked against the head's class only when that
        ;; class is one of the final value classes jolt names by Scheme type — a
        ;; head named through the class arms is jolt's report of its class, and a
        ;; more specific report than the JVM's would refuse elements the JVM takes.
        (when (and (string? kind) (na-head-checked? (car xs)))
          (na-check-elements! kind (cdr xs)))
        ;; a reference array's backing is a plain vector (na-fill's, with no typed buffer)
        (make-jolt-array (list->vector xs) kind))))
(define (na-head-checked? h)
  (or (fixnum? h) (string? h) (keyword-t? h) (flonum? h) (symbol-t? h) (char? h) (boolean? h)
      (jfloat? h)))
;; An Object[] (any reference array) is its own to-array, as RT.toArray hands
;; one back uncopied; anything else is copied into a fresh Object[].
(define (na-to-array coll)
  (cond ((and (jolt-array? coll) (na-ref-kind? (jolt-array-kind coll))) coll)
        ((type->array-list coll) => (lambda (xs) (make-jolt-array (list->vector xs) 'object)))
        (else (check-to-array coll) (na-from-seq coll 'object))))
;; vec copies from this backing, sort and sort-by write back to it.
(set! ref-array-backing
  (lambda (coll)
    (and (jolt-array? coll) (na-ref-kind? (jolt-array-kind coll))
         (let ((v (jolt-array-vec coll))) (and (vector? v) v)))))
;; aclone of nil is nil, an array read punning nil like alength and aget (the
;; JVM raises NullPointerException; :permissive in known-divergences.edn).
(define (na-aclone arr)
  (cond ((jolt-array? arr) (make-jolt-array (ja-copy arr) (jolt-array-kind arr)))
        ((jolt-nil? arr) jolt-nil)
        (else (throw-jvm 'IllegalArgumentException "No matching method aclone found taking 1 args"))))
;; (aclone a) through array hint H (the numeric pass's :v-aclone): the hint's
;; cast, then the copy.
(define (jolt-vaclone a h)
  (with-array-cast (a h 'clone)
    (make-jolt-array (ja-copy a) (jolt-array-kind a))))

;; --- typed aset (return the stored value) -----------------------------------
;; aset-int and its siblings are clojure.core's def-aset: the value goes through
;; the checked cast of its type ((aset-int a 0 1e10) is out of range, as (int
;; 1e10) is) and the call returns the value it was handed, not the stored one.
;; The store is java.lang.reflect.Array.setInt and its siblings, which take only
;; a primitive array, of their own type or one it widens to: a reference array
;; (Object[], String[]) or no array at all is their IllegalArgumentException, raised
;; after the index and the value are cast, in that order.
;; More indices walk down through aget first, def-aset's second arity.
(define (na-typed-aset from)
  (let ((cast (na-checked-cast from)))
    (letrec ((store
              (case-lambda
                ((arr i v)
                 (let* ((k (->idx i)) (x (cast v)) (kind (na-prim-kind arr))
                        (j (na-reflect-index arr k)))
                   (na-check-widens! from kind)
                   (na-array-set! arr j (na-widen x kind))
                   v))
                ((arr i i2 . more) (apply store (jolt-aget arr i) i2 more)))))
      store)))
(define na-aset-int     (na-typed-aset 'int))
(define na-aset-long    (na-typed-aset 'long))
(define na-aset-short   (na-typed-aset 'short))
(define na-aset-byte    (na-typed-aset 'byte))
(define na-aset-double  (na-typed-aset 'double))
(define na-aset-float   (na-typed-aset 'float))
(define na-aset-char    (na-typed-aset 'char))
(define na-aset-boolean (na-typed-aset 'boolean))
;; Array.getInt and its siblings: an element widened to the type they name.
(define (na-typed-aget to)
  (lambda (arr i)
    (let* ((k (->idx i)) (kind (na-prim-kind arr)) (j (na-reflect-index arr k)))
      (na-check-widens! kind to)
      (na-widen (ja-ref arr j) to))))

;; --- coercions (identity on arrays; byte/short are masked scalar casts) ------
;; (bytes nil) is nil, as the other array casts and the JVM's cast are
(define (na-bytes x)
  (cond ((and (jolt-array? x) (eq? (jolt-array-kind x) 'byte)) x)
        ((jolt-nil? x) jolt-nil)
        (else (na-byte-array x))))
(define (na-bytes? x) (and (jolt-array? x) (eq? (jolt-array-kind x) 'byte)))
(define (na-identity x) x)
(define (na-byte x) (jolt-byte-cast x))
(define (na-short x) (jolt-short-cast x))

;; (The chunked-seq builder API — chunk-buffer / chunk-append / chunk /
;; chunk-cons and the accessor bindings — lives in natives-transduce.ss: it is
;; seq machinery, not arrays, and that file is shared with the Gambit boot.)

;; --- extend the collection dispatchers to see a jolt-array ------------------
(register-count-arm! jolt-array? (lambda (c) (ja-len c)))
;; An array's seq is clojure.lang.ArraySeq: O(1) to make, each element read on
;; demand, counted from its index. Walking the whole backing into a list first
;; made (first big-array) or (take 4 bytes) allocate ~100 bytes per element of
;; the array (#1548). Same shape as str->seq (seq.ss); the tail is one more
;; ArraySeq of the same flavor. A cell's head is the array itself, under an
;; sk-array-cells kind: cseq-first (seq.ss) reads the array on every first, at the
;; length less the cell's count, so a later aset is seen by any cell at that index,
;; as the JVM's is.
(define (arr->seq a i)
  (let ((n (ja-len a)))
    (if (fx>=? i n) jolt-nil
        (make-cseqn a (make-lazy-src lz-array-seq a i) (na-cells-kind a) jolt-nil (fx- n i)))))
(define (na-cells-kind a) (fx+ (na-seq-kind a) (fx- sk-array-cells-seq sk-array-seq)))
(define lz-array-seq
  (register-lazy-src! 'array-seq (lambda (a i) (arr->seq a (fx+ i 1)))))
(define (array-cells-index a cnt) (fx- (ja-len a) cnt))
;; reduce over an array seq from the cell with CNT left: the elements straight off
;; the array, a full fold under seq.ss's reduce contract, as reduce-seq's own
;; loop is
(define (array-seq-reduce f acc a cnt)
  (let ((direct? (procedure? f)))
    (let rec ((acc acc) (i (array-cells-index a cnt)))
      (if (fx>=? i (ja-len a))
          acc
          (let ((r (reduce-step direct? f acc (ja-ref a i))))
            (if (jolt-reduced? r) (jolt-reduced-val r) (rec r (fx+ i 1))))))))
;; some over an array seq from the cell with CNT left: hoist vector backing and
;; length out of the loop and invoke pred directly (no wrapper closure or
;; jolt-reduced? check per element). Non-vector backings (fxvector, char string)
;; can promote in place if pred mutates the array during traversal, so re-read
;; jolt-array-vec on each step for those.
(define (array-seq-some pred a cnt)
  (let* ((v (jolt-array-vec a))
         (n (ja-backing-len v))
         (start (fx- n cnt)))
    (if (vector? v)
        (let loop ((i start))
          (if (fx>=? i n)
              jolt-nil
              (let ((r (jolt-invoke1 pred (vector-ref v i))))
                (if (jolt-truthy? r) r (loop (fx+ i 1))))))
        (let loop ((i start))
          (if (fx>=? i n)
              jolt-nil
              (let* ((cur (jolt-array-vec a))
                     (x (ja-backing-ref cur i))
                     (r (jolt-invoke1 pred (if (flonum? x) (na-fl-elem a x) x))))
                (if (jolt-truthy? r) r (loop (fx+ i 1)))))))))
;; first's read: in range by construction (a cell's count is 1..length), so the
;; backing is read once and indexed without ja-ref's bounds check
(define (array-cells-first a cnt)
  (let* ((v (jolt-array-vec a)) (x (ja-backing-ref v (fx- (ja-backing-len v) cnt))))
    (if (flonum? x) (na-fl-elem a x) x)))
(set-array-cells-ops! array-cells-first array-seq-reduce array-seq-some)
(register-seq-arm! jolt-array? (lambda (c) (arr->seq c 0)))
(define %na-nth jolt-nth)
;; RT.nth tests Indexed first and returns; this is the OUTERMOST jolt-nth
;; wrapper (natives-array loads last of the set! chain), so a pvec receiver
;; here would otherwise pay for the jolt-array?, al/sb shim, lazyseq and
;; transient probes plus three chained calls before reaching the base pvec
;; arm. pvec first; pvec-nth!/pvec-nth-d are the same shared reads the base
;; definition's own pvec arms call, so semantics move nowhere. pvec is
;; disjoint from every type the chain below intercepts (each is its own
;; record type), so reordering cannot shadow them. A string goes straight to
;; the base definition too: none of the wraps between intercepts one, and their
;; probes were most of what nth on a string cost.
;;
;; The in-range fixnum read of either is answered right here, with no further
;; call: (nth v i) in a loop, and a reader walking a string by index
;; (tools.reader's string-reader), are this case and nothing else. Anything
;; else -- nil, a flonum or out-of-range index, a notFound -- takes the reads
;; the definitions below own, so every refusal is still theirs.
(define-syntax string-ref-or
  (syntax-rules ()
    ((_ s0 i0 miss)
     (let ((s s0) (i i0))
       (if (and (fixnum? i) (fx>=? i 0) (fx<? i (string-length s))) (string-ref s i) miss)))))
;; A byte or long array at an in-range fixnum index is read right here, as
;; jolt-vaget reads a hinted one, rather than through na-idx, ja-ref and ja-check:
;; three calls a byte scan paid per element (#2177). Anything else -- another
;; backing, a flonum index, an index out of range -- still takes ja-ref, which
;; owns the coercion and the exceptions.
(define-syntax ja-ref-fx-or
  (syntax-rules ()
    ((_ a0 i0 miss)
     (let* ((a a0) (i i0) (v (jolt-array-vec a)))
       (cond ((bytevector? v) (if (fx<? -1 i (bytevector-length v)) (bytevector-s8-ref v i) miss))
             ((fxvector? v) (if (fx<? -1 i (fxvector-length v)) (fxvector-ref v i) miss))
             (else miss))))))
;; nth of an array goes through java.lang.reflect.Array on the JVM.
(define (ja-nth a i) (ja-ref a (na-reflect-index a (->idx i))))
;; (aget a i), untyped: RT.aget, whose index is RT.intCast's. A vector or a string
;; is read as nth reads it (known-divergences.edn).
(define (jolt-aget a i)
  (if (jolt-array? a)
      (if (fixnum? i) (ja-ref-fx-or a i (ja-ref a i)) (ja-ref a (na-idx i)))
      (jolt-nth a i)))
(set! jolt-nth
  (case-lambda
    ((c i)   (cond ((pvec? c) (pvec-ref-or c i (pvec-nth! c i)))
                   ((string? c) (string-ref-or c i (jolt-nth-base c i)))
                   ((jolt-array? c)
                    (if (fixnum? i) (ja-ref-fx-or c i (ja-nth c i)) (ja-nth c i)))
                   (else (%na-nth c i))))
    ((c i d) (if (pvec? c)
                 (pvec-ref-or c i (pvec-nth-cast-d c i d))
                 (if (string? c) (string-ref-or c i (jolt-nth-base c i d)) (if (jolt-array? c)
                     (let ((j (->idx i)))
                       (if (and (>= j 0) (< j (ja-len c))) (ja-ref c j) (begin (index-int-check! j) d)))
                     (%na-nth c i d)))))))
(def-var! "jolt.host" "array-value?" (lambda (x) (if (jolt-array? x) #t jolt-nil)))
;; jolt-get on arrays stays as a set!-wrap rather than register-get-arm! because
;; the arm dispatch (collections.ss jolt-get-dispatch) already handles the common
;; pmap/pvec/pset cases BEFORE it reaches the arm loop — and jolt-array? extends
;; jolt-nth (not jolt-get directly). The set!-wrap here REUSES jolt-nth (which
;; itself has a count-arm registry) so arrays get the same nth semantics without
;; re-entering the get arm loop. This is the documented fast-path exception.
(define %na-get jolt-get)
;; The outermost jolt-get wrapper: map, vector and string receivers are answered
;; here, calling what the wrapped definition's own arms call (jolt-get-dispatch).
;; All three callees are in get-fast-probes, so no registered get arm may claim
;; one of those types. A vector's or a string's in-range fixnum key is read
;; inline, as nth's is.
(set! jolt-get
  (case-lambda
    ((c k)   (cond ((pmap? c) (pmap-fast-get c k jolt-nil))
                   ((pvec? c) (pvec-ref-or c k (pvec-get c k jolt-nil)))
                   ((string? c) (string-ref-or c k (jolt-get-base c k jolt-nil)))
                   ((jolt-array? c) (ja-get c k jolt-nil))
                   ((jolt-transient? c) (t-get c k jolt-nil))
                   (else (%na-get c k))))
    ((c k d) (cond ((pmap? c) (pmap-fast-get c k d))
                   ((pvec? c) (pvec-ref-or c k (pvec-get c k d)))
                   ((string? c) (string-ref-or c k (jolt-get-base c k d)))
                   ((jolt-array? c) (ja-get c k d))
                   ((jolt-transient? c) (t-get c k d))
                   (else (%na-get c k d))))))
;; get on an array is RT.getFrom's: any Number key, by intValue; anything else
;; is the default.
(define (ja-get c k d)
  (let ((j (num-key-index k)))
    (if (and j (fx>=? j 0) (fx<? j (ja-len c))) (ja-ref c j) d)))
;; contains? on an array, as on a string: a Number key by intValue (RT.contains).
(register-contains-arm! jolt-array?
  (lambda (c k)
    (let ((j (num-key-index k)))
      (if j
          (and (fx>=? j 0) (fx<? j (ja-len c)))
          (throw-jvm 'IllegalArgumentException
                     (string-append "contains? not supported on type: "
                                    (guard (e (#t "?")) (jolt-class-label c))))))))
;; aset (overlay) writes through jolt.host/ref-put! — mutate the slot, return arr.
;; count/nth/seq/get above are NATIVE-OPS (inlined at call sites), so aget/alength/
;; array-seq/vec already use the set!-extended globals; ref-put! is a host var
;; (var-deref'd), so re-assert its cell to the array-aware closure.
;; THE array write seam: the aset overlay, jolt-aset3, and any jolt.host/ref-put!
;; on an array all land here. Narrows the value to the element kind (na-elem-of) and
;; answers what was actually stored, so aset's return agrees with a following aget.
;; The index takes the fixnum-first route jolt-vaget/jolt-flaget take: (exact
;; (na-idx k)) on a fixnum is two procedure calls to answer k itself, 9ns of an
;; untyped store.
;;
;; A typed reference array (a kind that is a STRING, see na-prim-kinds) checks
;; what it is handed against its component class, as the JVM's aastore does:
;; na-ref-store-check! below. A primitive or Object[] kind is a symbol, so
;; neither pays more than the string? test.
(define (na-array-set! a k v)
  (let ((kind (jolt-array-kind a))
        (j (if (fixnum? k) k (na-idx k))))
    (if (string? kind)
        ;; A typed reference array has its own arm: no narrowing to do (its
        ;; na-elem-of is the identity, reached after six kind compares) and a
        ;; plain-vector backing, so a checked store is one vector-set! — which is
        ;; what pays for the check.
        (let ((bk (jolt-array-vec a)))
          (unless (na-store-ok-fast? kind v) (na-ref-store-check! a j kind v))
          (if (and (vector? bk) (fixnum? j) (fx<? -1 j (vector-length bk)))
              (vector-set! bk j v)
              (ja-set! a j v))
          v)
        (let ((sv (na-store-elem kind v)))
          (ja-set! a j sv)
          (if (eq? kind 'float) (make-jfloat sv) sv)))))
;; The same store through reflection — the aset VAR (apply aset …, the
;; multi-index form) and java.lang.reflect.Array/set — which the JVM routes
;; through Array.set, whose refusal is the IllegalArgumentException "array
;; element type mismatch" rather than aastore's ArrayStoreException. The index is
;; cast first; then a primitive array refuses nil, the index its bounds, and the
;; element type what it cannot hold.
(define (na-array-set-reflective! a k v)
  (let ((kind (jolt-array-kind a)) (j (->idx k)))
    (when (jolt-nil? v) (na-check-reflective! kind v))
    (let ((j (na-reflect-index a j)))
      (if (string? kind)
          (begin
            (unless (na-ref-storable? kind v)
              (throw-jvm 'IllegalArgumentException "array element type mismatch"))
            (ja-set! a j v)
            v)
          (na-array-set! a j (na-reflective-elem kind v))))))

;; --- the component-class check of a typed reference array --------------------
;; Can a typed reference array whose component class is KIND (a JVM class name)
;; hold V? nil always; a String in a String[] is the one-compare common case.
;; Everything else asks the class model, and the rule is that ONLY A DEFINITE NO
;; refuses: the value's class and the component class must both be classes the
;; graph models exactly, and neither instance? nor the graph's ancestry may
;; place the value under the component. A class the model does not know, or a
;; value whose class jolt cannot name, is stored — the check must never refuse
;; an array the JVM would fill.
(define (na-ref-storable? kind v)
  (or (jolt-nil? v)
      (and (string? v) (or (eq? kind na-string-kind) (string=? kind na-string-kind)))
      (na-ref-storable-slow? kind v)))
;; The refusal of a store at index J of array A: a bad index still raises its own
;; ArrayIndexOutOfBoundsException first, as aastore checks the bounds before the
;; type.
(define (na-ref-store-check! a j kind v)
  (unless (na-ref-storable? kind v)
    (ja-check (jolt-array-vec a) j)
    (throw-jvm 'ArrayStoreException (jolt-class-label v))))
(define (na-ref-storable-slow? kind v)
  (if (char=? (string-ref kind 0) #\[)
      ;; an array of arrays: only an array, and one whose class is assignable
      (and (jolt-array? v) (na-array-class-assignable? (na-array-class-name v) kind))
      ;; The answer is a function of the kind and the value's class, so the last
      ;; yes is kept under instance?'s own memo key for the value (its class-name
      ;; constant, or a record's descriptor): a loop filling a Number[] with
      ;; doubles asks the class model once, not per store. One entry, replaced
      ;; whole; only a yes is kept, so a stale entry can only let a store in.
      (let ((key (na-store-key-fast v)) (m na-store-memo))
        (if (and key (eq? (vector-ref m 0) kind) (eq? (vector-ref m 1) key))
            #t
            (let ((ok (or (instance-check kind v)
                          (na-num-collapsed? kind v)
                          (let ((cn (jolt-class-name v)))
                            (or (not (string? cn)) (na-class-assignable? cn kind))))))
              (when (and ok key)
                (let ((e (vector kind key)))
                  (memory-order-release)
                  (set! na-store-memo e)))
              ok)))))
;; The memo key (na-store-key-fast): the three commonest values by their Scheme
;; type, each exactly one class (a fixnum is a Long, a flonum a Double), anything
;; else by instance?'s key, which is #f for a value whose class can vary per
;; instance — never kept.
;; jolt keeps fewer number representations than the JVM: every exact integer in
;; long range is one fixnum, whether it came from (byte 1), (int 1), a
;; BigInteger or a Long. So an exact integer is never refused by an integral
;; wrapper class — jolt cannot tell that the JVM would have refused it. A Float
;; is its own type (a jfloat: (float x), a float[] read and every float-returning
;; method answer one), so a flonum is a Double and a Float[] refuses it.
(define (na-num-collapsed? kind v)
  (and (number? v) (exact? v) (integer? v)
       (member kind '("java.lang.Long" "java.lang.Integer" "java.lang.Short" "java.lang.Byte"
                      "java.math.BigInteger" "clojure.lang.BigInt"))))
;; Is class FROM assignable to class TO, as far as the model can say? Unknown to
;; the model on either side reads as yes, by the rule above.
(define (na-class-assignable? from to)
  (or (string=? from to)
      (string=? to "java.lang.Object")
      (not (jch-known-exact? from))
      (not (jch-known-exact? to))
      (jch-isa? from to)))
;; Array class names ("[I", "[Ljava.lang.String;", "[[D"): assignable when equal,
;; to Object[] from any reference array, or component-wise between two arrays of
;; references (String[][] to Object[][], String[] to CharSequence[]).
(define (na-array-class-assignable? from to)
  (or (string=? from to)
      (let ((fl (string-length from)) (tl (string-length to)))
        (and (fx>? fl 1) (fx>? tl 1)
             (let ((f (string-ref from 1)) (t (string-ref to 1)))
               (cond ((and (char=? t #\L) (string=? to "[Ljava.lang.Object;"))
                      (or (char=? f #\L) (char=? f #\[)))
                     ((and (char=? f #\[) (char=? t #\[))
                      (na-array-class-assignable? (substring from 1 fl) (substring to 1 tl)))
                     ((and (char=? f #\L) (char=? t #\L))
                      (na-class-assignable? (substring from 2 (fx- fl 1)) (substring to 2 (fx- tl 1))))
                     (else #f)))))))
;; The kind's name as HotSpot's arraycopy messages print an element class:
;; Object[]'s is java.lang.Object, an array component its binary name.
(define (na-kind-element-name kind)
  (if (string? kind) kind "java.lang.Object"))

(define %na-ref-put! jolt-ref-put!)
;; A write has nothing to pun: aset on nil is the JVM's NullPointerException. The
;; core var writes an array here.
(set! jolt-ref-put!
  (lambda (t k v)
    (cond ((jolt-array? t) (na-array-set-reflective! t k v) t)
          ((jolt-nil? t)
           (throw-jvm 'NullPointerException "Cannot store to array because the array is null"))
          ((htable? t) (%na-ref-put! t k v))
          (else (throw-jvm 'IllegalArgumentException "Argument is not an array")))))
(def-var! "jolt.host" "ref-put!" jolt-ref-put!)
;; native-op target for the 1-dim (aset arr i v): write through the array-aware
;; seam and return the stored value (JVM aset returns the val, not the array).
(define (jolt-aset3 a i v)
  (cond ((jolt-array? a) (na-array-set! a i v))
        ((or (jolt-nil? a) (htable? a)) (jolt-ref-put! a i v) v)
        (else (na-no-aset))))
;; unboxed read target for (aget ^doubles a i): direct flvector-ref on the backing,
;; skipping jolt-nth's case-lambda + jolt-array?/flvector? dispatch. Emitted only
;; when jolt.passes.numeric proved the array is a ^doubles/^floats (flvector) param.
;; The index takes a fixnum?-first fast path: a proven-:long loop counter is always
;; a fixnum, and the (na-idx i) coercion (two procedure calls) was the
;; dominant per-access cost in the hot loop. Non-fixnum indices (flonum/bignum/
;; ratio) keep the coercing path unchanged; out-of-range still raises via
;; flvector-ref's range check (the array bounds contract).
;; The backing flvector of a ^doubles or ^floats PARAM or let local, bound once
;; where it is bound by the back end so a loop over the array indexes the
;; flvector directly instead of casting on every aget/aset (bench/arrays
;; 225 -> 145 ms in a Chez probe of the emitted loop). The cast is the hint's
;; (array-hints.ss), but it may not raise here: the JVM casts where the body
;; uses the array, so (defn f [^doubles a] 1) answers 1 for nil or "x". A value
;; the hint does not fit binds as an array-cast-miss, which no flvector op
;; takes, and the read through it faults, worded from the miss.
(define (jolt-array-vec-of a h)
  (if (array-cast-fits? a h)
      (jolt-array-vec a)
      (make-array-cast-miss a h)))
;; (aget ^doubles a i) / (aget ^floats a i) where the index is not proven a
;; long: the double the array holds
;; (the back end makes a ^floats read's Float when one is wanted).
(define (jolt-flaget a i h)
  (with-array-cast (a h 'load)
    (flvector-ref (jolt-array-vec a) (if (fixnum? i) i (na-idx i)))))
;; (aset ^doubles a i v) / (aset ^floats a i v) where the inline store does not
;; apply: the value as a double, single precision for a float[], stored and
;; answered (the JVM's aset answers what it stored). Same fixnum-first index.
(define (jolt-flaset a i v h)
  (with-array-cast (a h 'store)
    (let* ((d (cond ((flonum? v) v) ((na-number? v) (jolt-double v)) (else (na-no-aset))))
           (fv (if (eq? h 'float) (flsingle d) d)))
      (flvector-set! (jolt-array-vec a) (if (fixnum? i) i (na-idx i)) fv) fv)))

;; The NON-flvector counterparts, for (aget ^longs a i) / (aset ^ints a i v) /
;; (aget ^bytes a i) / (aget ^objects a i). What they skip is the DISPATCH: an
;; untyped (aget a i) lowers to jolt-nth, which nil-checks the index, coerces it,
;; and then walks pvec?/string?/cseq?/rec-coll-method before it reaches the array
;; arm. What they cannot skip is the backing test — a long array is an fxvector
;; until a bignum store promotes it (ja-promote!), so the read has to ask.
;;
;; No result-type promise, unlike the flvector pair: an fxvector element IS a
;; fixnum, but a promoted array's is whatever integer was stored, so an element
;; is still not provably one and the numeric pass must not type it :long.
;;
;; 'byte reads here but writes through jolt-baset below: its elements are signed
;; 8-bit, and a store has to narrow to that range and answer what it stored,
;; neither of which this pair does. Reads need neither — the narrowing already
;; happened at the store.
;;
;; The unboxed backings need no index pre-check: their own range check IS the
;; array bounds contract here, exactly as on the ^doubles path, and host-faults.ss
;; classifies an fxvector/bytevector-s8 condition as an
;; ArrayIndexOutOfBoundsException.
;;
;; A BOXED backing is the exception, and it has to pre-check. A plain Chez vector
;; is what the runtime uses for everything, so vector-ref's range condition
;; carries nothing to tell an array apart by and cannot join that list — which
;; left (aget ^objects a oob) raising the PARENT IndexOutOfBoundsException while
;; the same read without the hint raised the array class. A hint must not decide
;; which exception a program catches. The pre-check is one fixnum compare, ~0.4ns
;; of a 5.6ns read: 4% of what the hint buys (an untyped read of the same loop is
;; 2.4x slower than the checked hinted one), which is the right side of that
;; trade. It is on the boxed arm only, so ^longs/^bytes/^doubles pay nothing.
(define (jolt-vaget a i h)
  (with-array-cast (a h 'load)
    (let ((v (jolt-array-vec a)))
      (if (and (vector? v) (fixnum? i) (fx<? -1 i (vector-length v)))
          (sa-uvector-ref v i)
          (let ((j (if (fixnum? i) i (na-idx i))))
            (cond ((fxvector? v) (fxvector-ref v j))
                  ((vector? v) (if (and (fixnum? j) (fx<? -1 j (vector-length v)))
                                   (vector-ref v j)
                                   (na-oob-throw j (vector-length v))))
                  ((bytevector? v) (bytevector-s8-ref v j))
                  ;; A char array has a STRING backing. Take the checked generic path
                  ;; rather than a raw string-ref, whose range condition host-faults.ss
                  ;; cannot tell from any other string operation's.
                  ((string? v) (ja-ref a j))
                  (else (flvector-ref v j))))))))
;; The store narrows to the array's kind first, as the untyped aset does
;; (na-elem-of): an ^ints store of 3000000000 keeps its low 32 bits and an
;; ^longs store of 1.5 is 1, rather than the hint letting the raw value in. It
;; answers what it stored, as the JVM's aset does.
;; A fixnum already in the kind's range is the common store and goes straight
;; in; an fxvector backs only long, int and short.
(define (jolt-vaset a i v h)
  (with-array-cast (a h 'store)
    (let ((bk (jolt-array-vec a)) (k (jolt-array-kind a)))
      (cond
        ((and (eq? k 'object) (fixnum? i) (fx<? -1 i (vector-length bk)))
         (sa-uvector-set! bk i v) v)
        ((and (fixnum? v) (fxvector? bk) (fixnum? i)
              (or (eq? k 'long)
                  (if (eq? k 'int) (fx<=? -2147483648 v 2147483647) (fx<=? -32768 v 32767))))
         (fxvector-set! bk i v) v)
        ;; a typed reference array (its kind is a string, its backing a plain vector)
        ;; and a value it is known to take. nil passes that test whatever the array, so
        ;; the kind is asked too.
        ((and (string? k) (na-store-ok-fast? k v) (fixnum? i) (fx<? -1 i (vector-length bk)))
         (sa-uvector-set! bk i v) v)
        (else (jolt-vaset-coerce a bk i v))))))
(define (jolt-vaset-coerce a bk i v)
  (let* ((j (if (fixnum? i) i (na-idx i)))
         (kind (jolt-array-kind a))
         ;; ^objects over a typed reference array checks as the untyped aset
         ;; does, and skips na-elem-of, the identity on any reference kind
         (x (if (string? kind)
                (begin (unless (na-store-ok-fast? kind v) (na-ref-store-check! a j kind v)) v)
                (na-store-elem kind v))))
    (cond ((fxvector? bk)
           (if (fixnum? x) (fxvector-set! bk j x) (vector-set! (ja-promote! a) j x)))
          ((vector? bk)
           (if (and (fixnum? j) (fx<? -1 j (vector-length bk)))
               (vector-set! bk j x)
               (na-oob-throw j (vector-length bk))))
          ;; a string-backed char array — see jolt-vaget
          (else (ja-set! a j x)))
    x))

;; (aset ^bytes a i v) — the byte kind's own store target, split from jolt-vaset
;; rather than folded into it because a byte array is the one kind whose store
;; NARROWS: na-elem-of folds the value to signed 8 bits and na-array-set! answers
;; what was actually stored, so a helper that returned its argument the way
;; jolt-vaset does would disagree with the following aget.
;;
;; What it skips is the generic seam's walk to the same bytevector-s8-set!:
;; jolt-aset3's array test, the kind read and the eq? on it, na-byte-of's
;; truncate/exact/bitwise-and over the numeric tower, the index coercion, then
;; ja-set!'s SECOND read of the backing, ja-check, and a four-way cond — ~34ns of
;; a 40ns store, against 7ns here.
;;
;; The guard is the whole contract. A fixnum already inside -128..127 is what
;; na-byte-of answers for it (mask to 0..255, fold the high half back), so storing
;; it directly is the same value by a shorter route. Everything else — a flonum, a
;; bignum, a value out of range, a non-fixnum index, a byte array whose backing an
;; older image left boxed — falls to na-array-set!. That fallback is not a slow path bolted on for this
;; helper; it is the generic seam every unhinted aset takes, which is why the
;; narrowing contract here is exactly the one it has always had.
;;
;; No index pre-check: bytevector-s8-set!'s own range check IS the array bounds
;; contract here, as on the ^longs and ^doubles paths, and host-faults.ss already
;; classifies a bytevector-s8-set! condition as an ArrayIndexOutOfBoundsException.
;; Anything but a byte[] is refused first by the hint's cast (array-hints.ss),
;; as in jolt-vaget/jolt-vaset.
(define (jolt-baset a i v h)
  (with-array-cast (a h 'store)
    (let ((bk (jolt-array-vec a)))
      (if (and (bytevector? bk) (fixnum? i) (fixnum? v) (fx<=? -128 v 127))
          (begin (bytevector-s8-set! bk i v) v)
          (na-array-set! a i v)))))

;; A range condition escaping jolt-flaget/jolt-flaset IS the array bounds error
;; on the proven ^doubles path (a typed pre-check there costs ~1ns/access, ~11%
;; on an array-walking loop; wrapping in guard costs ~30ns/call). The catch
;; boundary turns that raw condition into a
;; java.lang.ArrayIndexOutOfBoundsException by its who field (host-faults.ss
;; array-index-whos), so a typed catch dispatches precisely through the
;; exception hierarchy and an unrelated class does not match.

;; --- array identity: type / class / instance? recognize arrays ---------------
;; (type arr) / (class arr) -> the JVM array class name; (class …) delegates to
;; (jolt-type …) for arrays, so extending jolt-type covers both.
(register-type-arm! jolt-array? (lambda (x) (na-array-class-name x)))

;; instance? over an array class token ([I, [C, …). An array token reaches us as
;; a string ("[C", from (Class/forName "[C")) — the dispatcher leaves it a string
;; (non-array string tokens are already normalized to symbols there); decide it
;; here, deferring everything else.
(register-instance-check-arm!
  (lambda (type-sym val)
    (let ((tname (cond ((string? type-sym) type-sym)
                       ((symbol-t? type-sym) (symbol-t-name type-sym))
                       ((jclass? type-sym) (jclass-name type-sym))
                       (else #f))))
      (cond ((and tname (> (string-length tname) 0) (char=? (string-ref tname 0) #\[))
             (and (jolt-array? val) (jclass-name-assignable? tname (na-array-class-name val))))
            ;; ...and an array is a Cloneable and a Serializable, as on the JVM
            ;; (class-model.ss array-super-names): a constant test, with no
            ;; array class name built and no graph walked
            ((and tname (jolt-array? val) (member tname array-super-names)) #t)
            (else 'pass)))))

;; instance?'s per-kind memo for an array and a bare (Object.) (records-interop.ss
;; set-instance-kind-extra!): a primitive or Object[] array by its kind symbol, a
;; bare Object by one key of its own. A reference array of another component
;; is no library's either, but goes unkeyed: its kind is a class-name string.
(define na-plain-object-kind (string-copy "java.lang.Object (bare)"))
(define (na-plain-object? x) (and (jhost? x) (string=? (jhost-tag x) "object")))
(set-instance-kind-extra!
  (lambda (x)
    (cond ((jolt-array? x) (let ((k (jolt-array-kind x))) (and (symbol? k) k)))
          ((na-plain-object? x) na-plain-object-kind)
          (else #f)))
  (lambda (x) (or (jolt-array? x) (na-plain-object? x)))
  ;; a library class arm claiming one would change what the memo keeps
  ;; (host-class.ss ref-kind-probes)
  (lambda () (list (make-jolt-array (make-bytevector 1 0) 'byte) (make-jhost "object" (vector)))))

;; --- bind into clojure.core -------------------------------------------------
(for-each (lambda (p) (def-var! "clojure.core" (car p) (cdr p)))
  (list
    (cons "object-array" na-object-array) (cons "int-array" na-int-array)
    (cons "long-array" na-long-array) (cons "short-array" na-short-array)
    (cons "double-array" na-double-array) (cons "float-array" na-float-array)
    (cons "boolean-array" na-boolean-array)
    (cons "byte-array" na-byte-array) (cons "char-array" na-char-array)
    (cons "array?" (lambda (x) (jolt-array? x)))
    (cons "make-array" na-make-array)
    (cons "into-array" na-into-array) (cons "to-array" na-to-array) (cons "aclone" na-aclone)
    (cons "aset-int" na-aset-int) (cons "aset-long" na-aset-long)
    (cons "aset-short" na-aset-short) (cons "aset-double" na-aset-double)
    (cons "aset-float" na-aset-float) (cons "aset-char" na-aset-char)
    (cons "aset-boolean" na-aset-boolean) (cons "aset-byte" na-aset-byte)
    (cons "bytes" na-bytes) (cons "bytes?" na-bytes?)
    (cons "booleans" na-identity) (cons "ints" na-identity) (cons "longs" na-identity)
    (cons "shorts" na-identity) (cons "doubles" na-identity) (cons "floats" na-identity)
    (cons "chars" na-identity) (cons "byte" na-byte) (cons "short" na-short)))

;; --- clojure.java.io/copy ---------------------------------------------------
;; Copy src -> dst, JVM-style. Raw bytes (byte-array / bytevector / string) and a
;; jhost reader write in one shot; any other source (a stream shim with a .read
;; method, e.g. jolt-lang/http-client's ByteArrayInputStream) drains via .read
;; into a byte-array buffer and .write to dst — both reached through method
;; dispatch, so a library's tagged-table streams work without the host knowing
;; their layout. Lives here (not io.ss) because io.ss loads before byte-array.
(define (jolt-io-copy src dst . _opts)
  (define (write-all! bytes)
    (record-method-dispatch dst "write" (list->cseq (list bytes 0 (ja-len bytes)))))
  (cond
    ((or (bytevector? src) (string? src)
         (and (jolt-array? src) (eq? (jolt-array-kind src) 'byte)))
     (write-all! (na-byte-array src)))
    ((and (jhost? src) (or (string=? (jhost-tag src) "string-reader")
                           (pushback-reader-tag? (jhost-tag src))))
     (write-all! (na-byte-array (drain-reader src))))
    (else
     (let ((buf (na-byte-array 8192)))
       (let loop ()
         (let ((n (record-method-dispatch src "read" (list->cseq (list buf 0 8192)))))
           (when (and (number? n) (> (jnum->exact n) 0))
             (record-method-dispatch dst "write" (list->cseq (list buf 0 n)))
             (loop)))))))
  jolt-nil)
(def-var! "clojure.java.io" "copy" jolt-io-copy)

;; java.lang.reflect.Array — allocation and element access over an array whose
;; component type is named rather than written literally. This is not the
;; reflection API in any deep sense: newInstance with a concrete component type
;; is what make-array already does, and malli's own :cljs branch spells the same
;; call (object-array capacity). Like make-array, the component type
;; selects nothing here — jolt's arrays are object-kinded unless built by a typed
;; constructor — so a primitive component gives an object array of that length.
(define (na-need-array x)
  (cond ((jolt-array? x) x)
        ((jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil))
        (else (throw-jvm 'IllegalArgumentException "Argument is not an array"))))
;; Array.setInt and its siblings answer nothing.
(define (na-static-set store)
  (lambda (arr i v) (store arr i v) jolt-nil))
(let ((statics
       (list
        ;; newInstance(Class, int) and newInstance(Class, int...)
        (cons "newInstance" (lambda (component len)
                              (apply na-make-array component
                                     (if (jolt-array? len) (seq->list (jolt-seq len)) (list len)))))
        (cons "getLength" (lambda (arr) (->num (ja-len (na-need-array arr)))))
        (cons "get" (lambda (arr i) (ja-nth (na-need-array arr) i)))
        (cons "set" (lambda (arr i v) (na-array-set-reflective! (na-need-array arr) i v) jolt-nil))
        (cons "getBoolean" (na-typed-aget 'boolean)) (cons "setBoolean" (na-static-set na-aset-boolean))
        (cons "getByte" (na-typed-aget 'byte))       (cons "setByte" (na-static-set na-aset-byte))
        (cons "getChar" (na-typed-aget 'char))       (cons "setChar" (na-static-set na-aset-char))
        (cons "getShort" (na-typed-aget 'short))     (cons "setShort" (na-static-set na-aset-short))
        (cons "getInt" (na-typed-aget 'int))         (cons "setInt" (na-static-set na-aset-int))
        (cons "getLong" (na-typed-aget 'long))       (cons "setLong" (na-static-set na-aset-long))
        (cons "getFloat" (na-typed-aget 'float))     (cons "setFloat" (na-static-set na-aset-float))
        (cons "getDouble" (na-typed-aget 'double))   (cons "setDouble" (na-static-set na-aset-double)))))
  (register-class-statics! "Array" statics)
  (register-class-statics! "java.lang.reflect.Array" statics))

;; RT.EMPTY_ARRAY is a single zero-length Object[], including through reflection.
(let ((fields (list (cons "EMPTY_ARRAY" (na-object-array 0)))))
  (register-class-statics! "RT" fields)
  (register-class-statics! "clojure.lang.RT" fields))

;; java.lang.reflect.Field over the modeled class registry: getDeclaredFields on
;; a Class naming a deftype/defrecord returns its declared fields, each
;; answering getName / setAccessible / get — the reflective field walk
;; (fireworks' datatype->map) works because the model already holds the field
;; list in the type's descriptor.
;;
;; "<modifiers> <type> <declaring-class>.<name>" for a field, and the same with a
;; "(params)" tail for a method — the two shapes java.lang.reflect's own toString
;; prints, spelled once. jmod-string (java/host-static-classes.ss) names the
;; modifier bits exactly as Modifier/toString does.
(define (jreflect-member-str mods type cls nm params)
  (let ((ms (jmod-string mods)))
    (string-append (if (string=? ms "") "" (string-append ms " "))
                   type " " cls "." nm
                   (if params (string-append "(" params ")") ""))))

(define (reflect-field-name self) (vector-ref (jhost-state self) 0))
;; The field's NAME as the JVM reports it: a record's field keys are keywords, and
;; Field.getName has no leading colon. getDeclaredField used to match against
;; jolt-str-piece instead, which renders :x as ":x", so a lookup by the name
;; getDeclaredFields had just reported could never hit and every field on every
;; record raised NoSuchFieldException. One helper now answers for both, with the
;; class file's spelling: the field a-b is a_b.
(define (reflect-key-name k) (class-munge-name (if (keyword? k) (keyword-t-name k) (jolt-str-piece k))))
;; What the type declares of the field: a primitive hint is its type, any other field is an
;; Object, and one with no mutability hint is public and final. A mutable one is
;; package-private; which of them are volatile is not kept.
(define (reflect-field-cls self) (vector-ref (jhost-state self) 1))
(define (reflect-field-decl self) (chez-type-field (reflect-field-cls self) (reflect-key-name (reflect-field-name self))))
(define (reflect-field-type self) (let ((d (reflect-field-decl self))) (or (and d (cadr d)) "java.lang.Object")))
(define (reflect-field-public? self) (let ((d (reflect-field-decl self))) (or (not d) (cadddr d))))
(define (reflect-field-modifiers self) (if (reflect-field-public? self) 17 0))
(register-host-methods! "reflect-field"
  (list (cons "getName" (lambda (self) (reflect-key-name (reflect-field-name self))))
        (cons "setAccessible" (lambda (self v) jolt-nil))
        ;; the declaring class travels with the field so a caller can ask where it
        ;; came from, as clojure.reflect's field->map does
        (cons "getDeclaringClass" (lambda (self) (jolt-class-for (reflect-field-cls self))))
        (cons "getType" (lambda (self) (jolt-class-for (reflect-field-type self))))
        (cons "getModifiers" (lambda (self) (->num (reflect-field-modifiers self))))
        ;; the slot itself: a deftype is no map, and get would ask a valAt it declares
        (cons "get" (lambda (self obj)
                      (cond ((and (jrec? obj) (string=? (jrec-rtag obj) (reflect-field-cls self))
                                  (jrec-field-index obj (reflect-field-name self)))
                             => (lambda (i) (jrec-field-ref obj i)))
                            ((jolt-nil? obj) (throw-jvm 'NullPointerException (jolt-null-invoke "Object.getClass()" "obj")))
                            (else (throw-jvm 'IllegalArgumentException
                                             (string-append "Can not get " (if (reflect-field-public? self) "final " "")
                                                            (reflect-field-type self) " field " (reflect-field-cls self)
                                                            "." (reflect-key-name (reflect-field-name self))
                                                            " on " (jclass-jvm-name (jolt-class obj))))))))
        ;; the JVM's shape, "public final java.lang.Object user.Foo.a"
        (cons "toString"
              (lambda (self)
                (jreflect-member-str (reflect-field-modifiers self) (reflect-field-type self) (reflect-field-cls self)
                                     (reflect-key-name (reflect-field-name self)) #f)))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "reflect-field")))
                      (lambda (x) (record-method-dispatch x "toString" jolt-nil)))
;; --- reflective STATIC fields -------------------------------------------------
;; class name + field name -> a thunk returning the field's value. Class.getDeclared
;; Field consults this before the deftype/defrecord descriptor, so a host-modeled
;; static field is registered as DATA rather than as another string comparison
;; inside getDeclaredField. clojure.lang.Keyword/table (below) is the first entry;
;; the next library that reads a static reflectively adds a row, not a branch.
(define static-field-tbl (make-hashtable string-hash string=?))
(define (static-field-key cls nm) (string-append cls "/" nm))
(define (register-static-field! cls nm getter)
  (hashtable-set! static-field-tbl (static-field-key cls nm) getter)
  jolt-nil)
(define (lookup-static-field cls nm) (hashtable-ref static-field-tbl (static-field-key cls nm) #f))
;; The names registered here FOR one class, so getDeclaredFields can report them
;; alongside the class's other fields. The table is keyed "Class/field" because
;; the lookup is by pair; a listing has to take the scan.
(define (static-field-names-of cls)
  (let ((prefix (string-append cls "/"))
        (ks (hashtable-keys static-field-tbl)))
    (let loop ((i 0) (acc '()))
      (cond ((fx=? i (vector-length ks)) (reverse acc))
            ((let ((k (vector-ref ks i)))
               (and (fx>=? (string-length k) (string-length prefix))
                    (string=? (substring k 0 (string-length prefix)) prefix)
                    (substring k (string-length prefix) (string-length k))))
             => (lambda (nm) (loop (fx+ i 1) (cons nm acc))))
            (else (loop (fx+ i 1) acc))))))
;; One host type serves every registered static: it carries the class/field names
;; (so getName / toString read correctly) plus the getter.
(register-host-methods! "static-field"
  (list (cons "setAccessible" (lambda (self v) jolt-nil))
        (cons "get" (lambda (self obj) ((vector-ref (jhost-state self) 2))))
        (cons "getName" (lambda (self) (vector-ref (jhost-state self) 1)))
        (cons "getDeclaringClass" (lambda (self) (jolt-class-for (vector-ref (jhost-state self) 0))))
        (cons "getType" (lambda (self) (jolt-class-for "java.lang.Object")))
        ;; public static final — the shape every static jolt models is registered
        ;; in, and the flags clojure.reflect turns into #{:public :static :final}.
        ;; A caller filtering members by :static (typedclojure's static-members
        ;; does) sees nothing at all without this, since the default was 1.
        (cons "getModifiers" (lambda (self) (->num 25)))
        (cons "toString"
              (lambda (self)
                (jreflect-member-str 25 "java.lang.Object"
                                     (vector-ref (jhost-state self) 0)
                                     (vector-ref (jhost-state self) 1) #f)))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "static-field")))
                      (lambda (x) (record-method-dispatch x "toString" jolt-nil)))

;; Snapshot of the keyword intern tables as a jolt map of symbol -> keyword,
;; the way the JVM's clojure.lang.Keyword.table reads (its Reference values are
;; irrelevant to consumers, which only iterate the keys).
(define (keyword-intern-table-map)
  (let ((acc '()))
    (for-each
      (lambda (kw)
        (set! acc (cons (jolt-symbol (keyword-t-ns kw) (keyword-t-name kw)) (cons kw acc))))
      (keyword-intern-entries))
    (apply jolt-hash-map acc)))
;; clojure.lang.Keyword.table — compliment's keyword source reads it reflectively.
(register-static-field! "clojure.lang.Keyword" "table" keyword-intern-table-map)
;; --- the class-statics registry as MEMBERS -------------------------------------
;; class-statics-tbl (java/host-static.ss) holds a class's statics with one rule:
;; a procedure is a static METHOD, anything else a static FIELD's value. That is
;; the same split reflection asks for, so the registry answers both halves of
;; Class.getDeclaredFields / getDeclaredMethods for every host class jolt models —
;; Long/MAX_VALUE, System/out, Math/floor, clojure.lang.RT/REQUIRE_LOCK. Before
;; this, a host class reported no members at all and every reflective lookup on
;; one raised, which is what a caller with a NoSuchFieldException handler could not
;; tell apart from a field that genuinely is not there.
;;
;; Answers (name . value) pairs of one half or the other: a Method member needs the
;; procedure as well as the name, and pairing them here is one table walk instead
;; of a walk plus a lookup per hit.
(define (class-static-members cls want-methods?)
  ;; reflection reads the registries a lazy host shim fills when it loads
  (lazy-shims-class! cls)
  (let ((h (lookup-class class-statics-tbl cls)))
    (if (not h) '()
        (let-values (((ks vs) (hashtable-entries h)))
          (let loop ((i 0) (acc '()))
            (cond ((fx=? i (vector-length ks)) (reverse acc))
                  ((eq? want-methods? (and (procedure? (vector-ref vs i)) #t))
                   (loop (fx+ i 1) (cons (cons (vector-ref ks i) (vector-ref vs i)) acc)))
                  (else (loop (fx+ i 1) acc))))))))
;; A Field over a registered static: the getter goes back through host-static-ref
;; rather than closing over the value, so a mutable static cell (Compiler/LINE)
;; reads its CURRENT value the way the JVM's Field.get does.
(define (class-static-field-obj cls nm)
  (make-jhost "static-field" (vector cls nm (lambda () (host-static-ref cls nm)))))
;; Does cls register nm as a static FIELD — present, and not a procedure? A field
;; may hold a falsy value (Boolean/FALSE is #f), so a bare hashtable-ref result
;; cannot answer this; the miss marker host-static.ss already has is what can.
(define (class-static-field? cls nm)
  (let ((h (lookup-class class-statics-tbl cls)))
    (and h (let ((v (hashtable-ref h nm host-static-miss)))
             (and (not (eq? v host-static-miss)) (not (procedure? v)))))))

;; The class CLS's fields, a program type's and the registered statics.
(define (class-field-list cls)
  (let ((desc (hashtable-ref chez-tag-desc cls #f)))
    (append (if desc
                (map (lambda (k) (make-jhost "reflect-field" (vector k cls)))
                     (vector->list (jrdesc-fkeys desc)))
                '())
            (map (lambda (nm) (make-jhost "static-field" (vector cls nm (lookup-static-field cls nm))))
                 (static-field-names-of cls))
            (map (lambda (p) (class-static-field-obj cls (car p))) (class-static-members cls #f)))))
(define (public-field? f) (or (not (string=? (jhost-tag f) "reflect-field")) (reflect-field-public? f)))
(define (field-array fs) (make-jolt-array (list->vector fs) "java.lang.reflect.Field"))
(register-host-methods! "class"
  (list (cons "getDeclaredFields" (lambda (self) (field-array (class-field-list (jclass-name self)))))
        (cons "getDeclaredField"
              (lambda (self name)
                (cond ((lookup-static-field (jclass-name self) name)
                       => (lambda (getter)
                            (make-jhost "static-field"
                                        (vector (jclass-name self) name getter))))
                      ((let ((desc (hashtable-ref chez-tag-desc (jclass-name self) #f)))
                         (and desc
                              (find (lambda (k) (string=? (reflect-key-name k) name))
                                    (vector->list (jrdesc-fkeys desc)))))
                       => (lambda (k) (make-jhost "reflect-field" (vector k (jclass-name self)))))
                      ((class-static-field? (jclass-name self) name)
                       (class-static-field-obj (jclass-name self) name))
                      (else (throw-jvm 'NoSuchFieldException name)))))
        ;; getFields / getField are the public-member spellings, so a mutable field is in
        ;; neither. jolt's member sets are already flat per type (there is no separate
        ;; inherited set to add).
        (cons "getFields"
              (lambda (self) (field-array (filter public-field? (class-field-list (jclass-name self))))))
        (cons "getField"
              (lambda (self name)
                (let ((f (record-method-dispatch self "getDeclaredField" (list->cseq (list name)))))
                  (if (public-field? f) f (throw-jvm 'NoSuchFieldException name)))))
        ;; --- methods ----------------------------------------------------------
        ;; Every method jolt's registries record for this class: the protocol
        ;; registry's (whichever protocol or interface declares it), the host shim
        ;; table's for a class a jhost tag models, and the class-statics table's
        ;; procedures as static methods. A class jolt models by other means answers
        ;; with whatever of those it has rather than guessing at the JVM's full set
        ;; (recorded divergence :reflection-member-model) — String's instance
        ;; methods are a `cond` in java/natives-str.ss, not data anything can
        ;; enumerate, so String reports its statics and nothing else.
        (cons "getDeclaredMethods" (lambda (self) (class-method-array self)))
        (cons "getMethods" (lambda (self) (class-method-array self)))
        ;; getMethod / getDeclaredMethod: the JVM selects an overload by parameter
        ;; TYPES, which jolt knows for the methods of the program's interfaces; any
        ;; other it selects by parameter COUNT. NoSuchMethodException when nothing
        ;; matches — the exception the callers that ask this way are already catching.
        (cons "getDeclaredMethod" (lambda (self name . params) (class-find-method self name params)))
        (cons "getMethod" (lambda (self name . params) (class-find-method self name params)))
        (cons "getConstructor" (lambda (self . params) (class-find-ctor self params)))
        (cons "getDeclaredConstructor" (lambda (self . params) (class-find-ctor self params)))))

;; The names of the classes a reflective lookup was asked for. Java spells these
;; (String, Class...) so from Clojure the types arrive as ONE array — the usual
;; (into-array Class [...]) — but a caller may also spell them out, and nil is the
;; no-argument case either way.
(define (jreflect-wanted params)
  (map (lambda (c) (cond ((jclass? c) (jclass-jvm-name c)) ((jolt-nil? c) "null") (else (jolt-str-piece c))))
       (cond ((not (and (pair? params) (null? (cdr params)))) params)
             ((jolt-nil? (car params)) '())
             ((jolt-array? (car params)) (ja->list (car params)))
             ((or (pvec? (car params)) (cseq? (car params))) (seq->list (jolt-seq (car params))))
             (else params))))
(define (throw-no-such-method cls name want)
  (throw-jvm 'NoSuchMethodException (string-append (jclass-name cls) "." name "(" (jreflect-param-str want) ")")))
(define (class-find-method cls name params)
  (let* ((want (jreflect-wanted params))
         (ms (ja->list (class-method-array cls)))
         (named (filter (lambda (m) (string=? (reflect-method-name m) name)) ms))
         (counted (filter (lambda (m) (not (reflect-method-declared m))) named)))
    (or (find (lambda (m) (equal? want (cdr (reflect-method-classes m)))) named)
        (find (lambda (m) (fx=? (length want) (reflect-method-arity m))) counted)
        ;; Parameter counts are a FLOOR, not a signature: most registered statics
        ;; are (lambda args …) and report 0, so an exact-count miss is far more
        ;; often jolt not knowing the arity than the method not existing. Such a
        ;; name therefore answers with its member rather than raising — the caller
        ;; gets the method it asked for, with the parameter types jolt has for
        ;; everything (Object).
        (and (pair? counted) (car counted))
        (throw-no-such-method cls name want))))
(define (class-find-ctor cls params)
  (let ((want (jreflect-wanted params))
        (cs (seq->list (jolt-seq (class-constructors cls)))))
    (or (find (lambda (c) (= (length want) (jnum->exact (vector-ref (jhost-state c) 1)))) cs)
        (throw-no-such-method cls "<init>" want))))

;; java.lang.reflect.Method, enough of one to name it, say where it was declared,
;; and call it.
(define (reflect-method-cls self) (vector-ref (jhost-state self) 0))
(define (reflect-method-name self) (vector-ref (jhost-state self) 1))
(define (reflect-method-fn self) (vector-ref (jhost-state self) 2))
;; A STATIC method's impl takes exactly its arguments; an instance method's takes
;; `this` first. The flag is what tells the two apart everywhere it matters —
;; the parameter count, the modifiers, and whether invoke passes the target — so
;; it travels in the member itself rather than being re-derived per call site.
(define (reflect-method-static? self) (vector-ref (jhost-state self) 3))
;; Lowest arity the impl accepts, less the leading `this` for an instance method —
;; the JVM's parameter count for the same method.
(define (reflect-method-param-count f static?)
  (if (procedure? f)
      (let ((mask (procedure-arity-mask f))
            (drop (if static? 0 1)))
        (let loop ((k (if static? 0 1)))
          (cond ((fx>? k 24) 0)
                ((bitwise-bit-set? mask k) (fx- k drop))
                (else (loop (fx+ k 1))))))
      0))
;; The names of the classes an interface of the program's declares for its method, (result
;; param ...), or #f: jolt's registries carry no signature for any other.
(define (reflect-method-declared self) (vector-ref (jhost-state self) 4))
(define (reflect-method-arity self)
  (let ((classes (reflect-method-declared self)))
    (if classes
        (fx- (length classes) 1)
        (reflect-method-param-count (reflect-method-fn self) (reflect-method-static? self)))))
;; The names of any method's classes: one that declares none takes Objects, as many as its
;; proc does, and answers one.
(define (reflect-method-classes self)
  (or (reflect-method-declared self) (object-classes (fx+ (reflect-method-arity self) 1))))
;; The classes of these names. Most are Object, which is looked up once.
(define (reflect-named-classes names)
  (let ((object (jolt-class-for object-class-name)))
    (map (lambda (n) (if (eq? n object-class-name) object (jolt-class-for n))) names)))
;; public, plus static for a class-statics entry (the bit clojure.reflect renders as :static
;; and every "is this a static method" filter reads) and abstract for an interface's.
(define (reflect-method-modifiers self)
  (cond ((reflect-method-static? self) 9) ((reflect-method-fn self) 1) (else 1025)))
(register-host-methods! "reflect-method"
  (list (cons "getName" (lambda (self) (reflect-method-name self)))
        (cons "getDeclaringClass" (lambda (self) (jolt-class-for (reflect-method-cls self))))
        (cons "setAccessible" (lambda (self v) jolt-nil))
        (cons "getParameterCount" (lambda (self) (->num (reflect-method-arity self))))
        (cons "getParameterTypes"
              (lambda (self)
                (make-jolt-array (list->vector (reflect-named-classes (cdr (reflect-method-classes self))))
                                 "java.lang.Class")))
        (cons "getReturnType"
              (lambda (self)
                (let ((classes (reflect-method-declared self)))
                  (jolt-class-for (if classes (car classes) object-class-name)))))
        ;; no throws clause is known
        (cons "getExceptionTypes" (lambda (self) (make-jolt-array (vector) "java.lang.Class")))
        (cons "getModifiers" (lambda (self) (->num (reflect-method-modifiers self))))
        ;; Method.invoke(obj, Object... args) — from Clojure the varargs arrive as
        ;; one array, so a lone trailing array IS the argument list and gets
        ;; splatted. A lone nil is the EMPTY argument list: sci.impl.reflector's
        ;; box-args answers nil for a method with no parameters, and the JVM's
        ;; Method.invoke treats a null array as none either (it would raise). A
        ;; caller spelling out arguments passes them straight through.
        (cons "invoke"
              (lambda (self target . args)
                (let ((as (reflect-varargs args)) (f (reflect-method-fn self)))
                  (cond ((not f) (record-method-dispatch target (reflect-method-name self) (list->cseq as)))
                        ((reflect-method-static? self) (apply f as))
                        (else (apply f target as))))))
        ;; AccessibleObject.canAccess: jolt's members carry no accessibility
        ;; state, and every method it reports is public, so a reflective caller
        ;; that asks (SCI's interpreter is one) is allowed through.
        (cons "canAccess" (lambda (self target) #t))
        (cons "toString"
              (lambda (self)
                (let ((types (map jclass-type-name (reflect-named-classes (reflect-method-classes self)))))
                  (jreflect-member-str (reflect-method-modifiers self) (car types)
                                       (reflect-method-cls self) (reflect-method-name self)
                                       (jreflect-param-str (cdr types))))))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "reflect-method")))
                      (lambda (x) (record-method-dispatch x "toString" jolt-nil)))
;; The type's registered methods as a Method[]. type-registry is
;; tag -> (proto -> (method-name -> fn)); a name declared by two protocols
;; surfaces once per declaration, as it does on the JVM for two interfaces.
(define (class-method-array cls)
  (lazy-shims-class! (jclass-name cls))
  (lazy-shims-statics! (jclass-name cls))
  (let* ((nm (jclass-name cls))
         (fqn (jch-fqn-of-simple nm))
         (ti (or (hashtable-ref type-registry nm #f)
                 (hashtable-ref type-registry fqn #f)))
         (acc '()))
    ;; not a row of another overload, NAME(parameters) (host-static.ss
    ;; host-overload-name): NAME has one of its own
    (define (add! owner name f static? classes)
      (unless (overload-row-name? name)
        (set! acc (cons (make-jhost "reflect-method" (vector owner name f static? classes)) acc))))
    ;; The protocol registry's methods — but only the ones the type DECLARES, and one
    ;; of an interface of the program's once for each count of arguments it has there.
    ;; An extend/extend-type/extend-protocol implementation is filed in the same
    ;; registry and is not a member of the class: the JVM's extend writes the
    ;; protocol's method table and leaves the class alone, so reflection over a
    ;; type that was merely extended reports nothing new (and never either of
    ;; the bookkeeping marks jolt files beside those methods).
    (when ti
      (let-values (((protos impls) (hashtable-entries ti)))
        (vector-for-each
         (lambda (proto pi)
           (unless (extend-impl-table? pi)
             (let-values (((declared) (program-iface-methods proto))
                          ((names fns) (hashtable-entries pi)))
               (vector-for-each
                (lambda (n f)
                  (let ((m (class-munge-name n)))
                    (unless (or (string=? n extend-mark) (string=? n inline-mark)
                                ;; written munged, and filed in the protocol's spelling too
                                (and (not (string=? m n)) (hashtable-contains? pi m)))
                      (let ((ms (filter (lambda (d) (string=? (car d) m)) declared)))
                        (if (null? ms)
                            (add! nm n f #f #f)
                            (for-each (lambda (d) (add! nm m f #f (cdr d))) ms))))))
                names fns))))
         protos impls)))
    ;; the methods an interface of the program's declares, a definterface's or a protocol's:
    ;; they have no code, and a call of one is a call of its name
    (for-each (lambda (m) (add! nm (car m) #f #f (cdr m))) (program-iface-methods nm))
    ;; the shim's instance methods, for a class a jhost tag models. Two tags can
    ;; name one class, so both are walked; a name registered under both surfaces
    ;; twice, as an interface method inherited twice does on the JVM. A tag's
    ;; entries include what it inherits (derive-host-methods!), an override once,
    ;; as getMethods lists a superclass's public methods on the JVM.
    (for-each
     (lambda (tag)
       (for-each (lambda (e) (add! nm (car e) (cdr e) #f #f)) (host-method-entries tag)))
     (jhost-tags-for-fqn fqn))
    (for-each (lambda (p) (add! nm (car p) (cdr p) #t #f)) (class-static-members nm #t))
    (make-jolt-array (list->vector (reverse acc)) "java.lang.reflect.Method")))

;; ---- Reflector/getMethods (SCI's reflective lookup) -------------------------
;; SCI's interpreter (sci.impl.reflector) resolves a method call by asking
;; clojure.lang.Reflector/getMethods for the members matching (name, arity,
;; static?) and then invoking the one it got. jolt records members as data for a
;; protocol's methods, a jhost tag's shims and a class's statics — those answer
;; with the real member. String and the collections model their methods as a
;; cond over the receiver, so nothing enumerates them: those (and any name the
;; class does not have, which dispatch reports at the call the way every other
;; jolt interop miss does) answer with a stand-in that carries the dispatch
;; RULE instead of a proc. The rule takes any count, so the one asked for is given.
(define (make-dispatch-method cls-name method-name arity static?)
  (make-jhost
   "reflect-method"
   (vector cls-name method-name
           (if static?
               (lambda args (apply host-static-call cls-name method-name args))
               (lambda (self . args)
                 (record-method-dispatch self method-name (list->cseq args))))
           static? (object-classes (fx+ arity 1)))))

(define (reflect-get-methods cls arity method-name static?)
  (let* ((want (jnum->exact arity))
         (name (jolt-str-piece method-name))
         (stat? (if (or (eq? static? #f) (jolt-nil? static?)) #f #t))
         (ms (filter (lambda (m)
                       (and (string=? (reflect-method-name m) name)
                            (fx=? want (reflect-method-arity m))
                            (eq? stat? (reflect-method-static? m))))
                     (ja->list (class-method-array cls)))))
    ;; A java.util.List, which is what SCI's caller destructures (.size/.get).
    (make-arraylist (list (if (pair? ms)
                              (car ms)
                              (make-dispatch-method (jclass-name cls) name want stat?))))))

(register-class-statics!
 "clojure.lang.Reflector"
 (list (cons "getMethods" reflect-get-methods)))

;; --- native regions (stdlib/jolt/native) ------------------------------------
;; A region call (the backend's :native-region lowering) passes each argument
;; through one of these before C runs, so a linked region and a JIT'd one see
;; the same coerced values and fail the same way. A ^long or
;; ^double parameter converts as clojure.core/long and double do; a ^boolean
;; one must be a boolean; a ^doubles one must be a double-array whose backing
;; is still an flvector. jolt widens a double-array's backing to a plain vector
;; when a non-number is stored into it, and C reads the argument as raw flvector
;; memory, so that case is refused here rather than read.
(define (jolt-native-arg-long x) (if (fixnum? x) x (jolt-long-cast x)))
(define (jolt-native-arg-double x) (if (flonum? x) x (jolt-double x)))
;; What a refused argument is, for the message: its class, or nil.
(define (jolt-native-arg-what x)
  (if (jolt-nil? x) "nil" (jolt-class-label x)))
(define (jolt-native-arg-bool x)
  (if (boolean? x)
      x
      (throw-jvm 'ClassCastException
                 (string-append "native region: a ^boolean parameter got "
                                (jolt-native-arg-what x)))))
;; Each array check answers the backing it tested, which the call site hands C:
;; read once, since another thread's store can widen the array's backing to a
;; plain vector, and a second read after the check would pass that to C.
(define (jolt-native-arg-doubles a)
  (if (not (and (jolt-array? a) (eq? (jolt-array-kind a) 'double)))
      (throw-jvm 'ClassCastException
                 (string-append "native region: a ^doubles parameter got "
                                (jolt-native-arg-what a)))
      (let ((v (jolt-array-vec a)))
        (if (flvector? v)
            v
            (throw-jvm 'IllegalArgumentException
                       "native region: this double-array holds a value that is not a double")))))
;; A ^longs parameter: a long-array still backed by an fxvector, which C reads
;; and writes as fixnums. jolt widens the backing to a plain vector once a value
;; leaves the fixnum range (or a non-number is stored); that array is refused.
(define (jolt-native-arg-longs a)
  (if (not (and (jolt-array? a) (eq? (jolt-array-kind a) 'long)))
      (throw-jvm 'ClassCastException
                 (string-append "native region: a ^longs parameter got "
                                (jolt-native-arg-what a)))
      (let ((v (jolt-array-vec a)))
        (if (fxvector? v)
            v
            (throw-jvm 'IllegalArgumentException
                       "native region: this long-array holds a value outside the fixnum range")))))
;; A ^bytes parameter: a byte-array, whose backing is always a bytevector of
;; signed bytes, which C reads in place and never writes.
(define (jolt-native-arg-bytes a)
  (let ((v (and (jolt-array? a) (eq? (jolt-array-kind a) 'byte) (jolt-array-vec a))))
    (if (bytevector? v)
        v
        (throw-jvm 'ClassCastException
                   (string-append "native region: a ^bytes parameter got "
                                  (jolt-native-arg-what a))))))
;; An owned array result arrives as the region's malloc'd buffer PTR, which the
;; stub copies into a fresh Scheme array and frees. Until the copy has freed
;; it, a failure (the Scheme heap out of room for the array) frees it first.
(define (jolt-native-holding ptr free thunk)
  (guard (e (#t (free ptr) (raise e))) (thunk)))
;; An owned double-array result: C copies the buffer in and frees it.
(define (jolt-native-wrap-doubles n ptr copy-out free)
  (let ((fv (jolt-native-holding ptr free (lambda () (make-flvector n)))))
    (copy-out fv ptr n)
    (make-jolt-array fv 'double)))
;; An owned long-array result: C fills an fxvector and frees its buffer, or,
;; when a value is past the fixnum range, answers that index and leaves the
;; buffer; the array is then built through jolt's own store, which widens.
(define (jolt-native-wrap-longs n ptr copy-out elem free)
  (let* ((fx (jolt-native-holding ptr free (lambda () (make-fxvector n 0))))
         (bad (copy-out fx ptr n)))
    (if (fx= bad -1)
        (make-jolt-array fx 'long)
        (let ((a (jolt-native-holding ptr free
                   (lambda ()
                     (let ((a (na-long-array n)))
                       (do ((i 0 (fx+ i 1))) ((fx= i n)) (jolt-aset3 a i (elem ptr i)))
                       a)))))
          (free ptr)
          a))))

;; Every region whose call site has loaded, sym -> C source, for jolt build to
;; compile and link and for the JIT. Registered when the site's top-level form
;; loads, so a build served from the AOT cache sees the same set as one that
;; macroexpanded. Kept for the life of the process, as the JIT's code is: a
;; program that makes regions at runtime (native-fn) holds each distinct one.
;; The table answers a lookup; the list keeps the order they loaded in. The C is
;; kept compressed: a region's is 10 KB of text, a Scheme string four times that,
;; and most of it the prelude every region repeats.
(define jolt-native-regions '())
(define jolt-native-region-table (make-hashtable string-hash string=?))
(define jolt-native-regions-mutex (make-mutex))
;; A name is a hash of the C, so the same name with other C is a collision:
;; raised, since the second region would otherwise run the first one's code.
(define (jolt-native-pack src) (bytevector-compress (string->utf8 src)))
(define (jolt-native-unpack bv) (utf8->string (bytevector-uncompress bv)))
(define (jolt-native-register! sym src)
  (let* ((packed (jolt-native-pack src))
         (clash
         (jolt-with-mutex jolt-native-regions-mutex
           (let ((had (hashtable-ref jolt-native-region-table sym #f)))
             (cond
               ((not had)
                (hashtable-set! jolt-native-region-table sym packed)
                (set! jolt-native-regions (cons sym jolt-native-regions))
                #f)
               (else (not (bytevector=? had packed))))))))
    (when clash
      (throw-jvm 'IllegalStateException
                 (string-append "native region " sym
                                ": another region's C has the same name (a hash collision);"
                                " change either region")))))
(define (jolt-native-region-names)
  (jolt-with-mutex jolt-native-regions-mutex (reverse jolt-native-regions)))
(define (jolt-native-source sym)
  (let ((packed (jolt-with-mutex jolt-native-regions-mutex
                  (hashtable-ref jolt-native-region-table sym #f))))
    (and packed (jolt-native-unpack packed))))
(define (jolt-native-registered)
  (map (lambda (sym) (cons sym (jolt-native-source sym))) (jolt-native-region-names)))

;; --- the JIT ------------------------------------------------------------------
;; A region not linked into this process (the REPL, jolt run, the build process
;; itself) is compiled here by MIR's C compiler (host/chez/stub/jolt_mir.c), from
;; the same C a build links, the first time its call site loads. The release
;; jolt links MIR in, as jolt build --jit does into a binary (and a build with no C
;; compiler). A source checkout runs on a Chez without it, so its entry script
;; (cli-tail.ss) names the library make mirlib built.
(define jolt-mir-library #f)
(define (jolt-mir-library! path) (set! jolt-mir-library path))

;; What this process is: 'jolt itself, or a binary jolt build made, whose launcher
;; says which kind: 'jit can make regions as it runs, 'linked cannot, though MIR
;; may still compile the regions it was built with.
(define jolt-native-process 'jolt)
(define (jolt-native-built! jit?) (set! jolt-native-process (if jit? 'jit 'linked)))

;; #(compile lookup error resolver-entry cpu-features feature-name) once MIR is
;; found, 'none when it is not
(define jolt-mir-procs #f)
(define jolt-mir-mutex (make-mutex))
(define (jolt-mir-find!)
  (unless (sa-foreign-entry? "jolt_mir_compile")
    (when (and jolt-mir-library (file-exists? jolt-mir-library))
      (guard (e (#t #f)) (sa-load-shared-object jolt-mir-library))))
  (if (sa-foreign-entry? "jolt_mir_compile")
      ;; by address, not by name: a named foreign reference is a load-time
      ;; relocation on Windows, which aborts the boot when the symbol is absent
      (vector (sa-foreign-procedure (sa-foreign-entry-address "jolt_mir_compile") (string uptr) uptr)
              (sa-foreign-procedure (sa-foreign-entry-address "jolt_mir_lookup") (uptr string) uptr)
              (sa-foreign-procedure (sa-foreign-entry-address "jolt_mir_error") () string)
              ;; java/ffi.ss, which loads after this file and before any region runs
              (jolt-mir-resolver-entry)
              (sa-foreign-procedure (sa-foreign-entry-address "jolt_mir_cpu_features") () integer-64)
              (sa-foreign-procedure (sa-foreign-entry-address "jolt_mir_feature_name") (integer-64) string))
      'none))

;; base sym -> MIR module address, or a string: why the region has no code
;; here. A failure is kept with the library set it failed against
;; (jolt-mir-libraries): a region whose C calls a defextern no library defined
;; yet compiles again once ffi/load-library (or a :jolt/native) has opened
;; another, rather than failing for the rest of the process.
(define jolt-mir-modules (make-hashtable string-hash string=?))
(define jolt-mir-failed-at (make-hashtable string-hash string=?))

;; How many native libraries this process has opened (java/ffi.ss, which loads
;; after this file): the set only grows, so its size says when it changed.
(define (jolt-mir-libraries)
  (length (or (vector-ref ffi-native-handles 0) '())))

(define (jolt-mir-module base)
  (jolt-with-mutex jolt-mir-mutex
    (let ((had (hashtable-ref jolt-mir-modules base #f)))
      (if (and had (not (and (string? had)
                             (not (eqv? (hashtable-ref jolt-mir-failed-at base #f)
                                        (jolt-mir-libraries))))))
          had
          (let ((libs (jolt-mir-libraries))
                (m (jolt-mir-compile base)))
            (hashtable-set! jolt-mir-modules base m)
            (if (string? m)
                (hashtable-set! jolt-mir-failed-at base libs)
                (hashtable-delete! jolt-mir-failed-at base))
            m)))))

(define (jolt-mir-compile base)
  (let ((src (jolt-native-source base)))
    (if src
        (jolt-mir-compile-source src)
        "its C source was never registered")))

;; SRC, C, compiled by MIR: the module, whose functions jolt-mir-lookup finds,
;; or a string, why there is none. MIR's compiler, its error and where the next
;; region's code goes are statics (jolt_mir.c), so this takes the lock whoever
;; calls it; the native gate (test/chez/native-test.clj) does so directly.
(define (jolt-mir-compile-source src)
  (jolt-with-mutex jolt-mir-mutex
    (unless jolt-mir-procs (set! jolt-mir-procs (jolt-mir-find!)))
    (if (eq? jolt-mir-procs 'none)
        (string-append "it is not linked into this binary, and this process has no JIT"
                       (cond
                         ((not (eq? jolt-native-process 'jolt)) " (jolt build --jit links one in)")
                         (jolt-mir-library
                          (string-append " (make mirlib builds " jolt-mir-library ")"))
                         (else " (this jolt was built without MIR)")))
        ;; interrupts off across the call: the resolver re-enters Scheme with C
        ;; frames on the stack, where no fiber may switch out
        (let ((m (begin (disable-interrupts)
                        (let ((m ((vector-ref jolt-mir-procs 0) src (vector-ref jolt-mir-procs 3))))
                          (enable-interrupts)
                          m))))
          (if (eqv? m 0)
              (string-append "the JIT could not compile it: " ((vector-ref jolt-mir-procs 2)))
              m)))))

;; The address of the function NAME in MODULE, or #f.
(define (jolt-mir-lookup m name)
  (let ((p ((vector-ref jolt-mir-procs 1) m name)))
    (and (not (eqv? p 0)) p)))

;; The C entry's address: linked into this process (a jolt build binary), else
;; JIT-compiled, else #f, when the call site raises jolt-native-unavailable.
;; Resolved once per site, when its top-level form loads.
(define (jolt-native-entry sym)
  (cond
    ((sa-foreign-entry? sym) (sa-foreign-entry-address sym))
    ((< (string-length sym) 19) #f)
    (else
     (let ((m (jolt-mir-module (substring sym 0 19))))
       (and (not (string? m)) (jolt-mir-lookup m sym))))))

(define (jolt-mir-present?)
  (jolt-with-mutex jolt-mir-mutex
    (unless jolt-mir-procs (set! jolt-mir-procs (jolt-mir-find!)))
    (not (eq? jolt-mir-procs 'none))))

;; jolt.native/jit?: whether this process can make a region: it has MIR, and is
;; not a binary built without --jit, which lacks what checks and compiles one.
(define (jolt-native-jit?)
  (and (not (eq? jolt-native-process 'linked)) (jolt-mir-present?)))

;; The fn behind jolt.native/native-fn, (make params body ns). It lives in a
;; namespace of its own, which sets it here as it loads, because it evals: a
;; binary that reaches it keeps jolt's compiler, some 11 MB, and only a --jit one
;; has a use for it. jolt loads the namespace on the first call; jolt build
;; bakes it into a --jit binary.
(define jolt-native-maker #f)
(define (jolt-native-set-maker! f) (set! jolt-native-maker f))
(define (jolt-native-get-maker)
  (unless jolt-native-maker (load-namespace "jolt.native.make"))
  jolt-native-maker)

;; jolt.native/cpu-features: the C macro of each CPU feature the JIT defines
;; when it compiles a region here (jolt_mir.c), as a jolt vector of strings;
;; empty without a JIT.
(define (jolt-native-cpu-features)
  (if (jolt-mir-present?)
      (let ((bits ((vector-ref jolt-mir-procs 4))) (name (vector-ref jolt-mir-procs 5)))
        (make-pvec
         (list->vector
          (let loop ((k 0) (acc '()))
            (let ((m (name k)))
              (cond ((not m) (reverse acc))
                    ((logbit? k bits) (loop (+ k 1) (cons m acc)))
                    (else (loop (+ k 1) acc))))))))
      (make-pvec (vector))))

;; A region call whose entry did not resolve.
(define (jolt-native-unavailable sym)
  (let ((m (jolt-with-mutex jolt-mir-mutex (hashtable-ref jolt-mir-modules sym #f))))
    (throw-jvm 'UnsupportedOperationException
               (string-append "native region " sym " has no native code here: "
                              (if (string? m) m "its entry did not resolve")))))

;; jolt.native/linked-regions: each loaded region as [sym how], how being
;; "linked" (compiled into this binary), "jit" (compiled in this process), or
;; nil, as a jolt vector of vectors (a Scheme list does not cross into jolt as
;; a seq).
(define (jolt-native-linked)
  (make-pvec (list->vector
              (map (lambda (sym)
                     (make-pvec (vector sym
                                        (cond ((sa-foreign-entry? sym) "linked")
                                              ((jolt-native-entry sym) "jit")
                                              (else jolt-nil)))))
                   (jolt-native-region-names)))))

;; The cast a resolved call emits on an array parameter (records-interop.ss). An array of
;; any reference type is an Object[].
(set! jolt-checkcast-kind
  (lambda (kind to x)
    (if (and (jolt-array? x)
             (let ((k (jolt-array-kind x))) (or (eq? k kind) (and (eq? kind 'object) (string? k)))))
        x
        (jolt-checkcast to x))))
