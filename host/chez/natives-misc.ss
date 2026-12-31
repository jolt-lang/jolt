;; misc scalar natives — UUID, tagged-literal, bigint, and the hash API. (format /
;; printf moved to natives-format.ss.)
;;
;; Loaded after the printers (pr-str of a uuid is #uuid "…") and converters
;; (jolt-str-render-one for %s / str of a uuid).

;; --- UUID --------------------------------------------------------------------
;; A uuid stores its 128 bits as two signed 64-bit exact integers (matching
;; java.util.UUID's mostSigBits / leastSigBits), plus a lazily formatted and
;; cached canonical 36-char lowercase string (#f until str/pr-str needs it, or
;; reused on parse when the input is already canonical lowercase). str -> the
;; bare string; pr-str -> #uuid "…"; not map?/coll?.
(define-record-type juuid (fields msb lsb (mutable str)) (nongenerative chez-juuid-v2))
(define (jolt-uuid-pred? x) (juuid? x))

(define hexd "0123456789abcdef")

(define (uuid-write-hex4! cs p w)
  (string-set! cs p         (string-ref hexd (fxand (fxarithmetic-shift-right w 12) 15)))
  (string-set! cs (fx+ p 1) (string-ref hexd (fxand (fxarithmetic-shift-right w 8) 15)))
  (string-set! cs (fx+ p 2) (string-ref hexd (fxand (fxarithmetic-shift-right w 4) 15)))
  (string-set! cs (fx+ p 3) (string-ref hexd (fxand w 15))))

(define (uuid-format-halves msb lsb)
  (let ((cs (make-string 36)))
    (uuid-write-hex4! cs 0  (bitwise-and (bitwise-arithmetic-shift-right msb 48) #xFFFF))
    (uuid-write-hex4! cs 4  (bitwise-and (bitwise-arithmetic-shift-right msb 32) #xFFFF))
    (string-set! cs 8 #\-)
    (uuid-write-hex4! cs 9  (bitwise-and (bitwise-arithmetic-shift-right msb 16) #xFFFF))
    (string-set! cs 13 #\-)
    (uuid-write-hex4! cs 14 (bitwise-and msb #xFFFF))
    (string-set! cs 18 #\-)
    (uuid-write-hex4! cs 19 (bitwise-and (bitwise-arithmetic-shift-right lsb 48) #xFFFF))
    (string-set! cs 23 #\-)
    (uuid-write-hex4! cs 24 (bitwise-and (bitwise-arithmetic-shift-right lsb 32) #xFFFF))
    (uuid-write-hex4! cs 28 (bitwise-and (bitwise-arithmetic-shift-right lsb 16) #xFFFF))
    (uuid-write-hex4! cs 32 (bitwise-and lsb #xFFFF))
    cs))

;; Canonical 36-char lowercase string, formatted lazily and cached on the record.
;; Benign race under concurrent callers: uuid-format-halves is pure and produces
;; an identical immutable string; a single slot store publishes it.
(define (juuid-s u)
  (or (juuid-str u)
      (let ((s (uuid-format-halves (juuid-msb u) (juuid-lsb u))))
        (juuid-str-set! u s)
        s)))

;; Pack four 16-bit unsigned chunks (most-significant first) into a signed 64-bit
;; exact integer in [-2^63, 2^63 - 1]. Portable across 30-bit and 61-bit fixnums.
(define (uuid-pack-s64 w0 w1 w2 w3)
  (let ((hi (if (fx>=? w0 #x8000) (fx- w0 #x10000) w0)))
    (bitwise-ior (bitwise-arithmetic-shift-left hi 48)
                 (bitwise-arithmetic-shift-left w1 32)
                 (bitwise-arithmetic-shift-left w2 16)
                 w3)))

;; v4 from 16 bytes of OS entropy (jolt-random-bytes), NOT from the seeded PRNG:
;; v4 UUIDs get used as session ids and reset tokens, where a guessable value is a
;; forgeable one. RFC 4122 then overwrites 6 of the 128 bits — version 4 in the
;; high nibble of byte 6, variant 10 in the top two bits of byte 8 — leaving 122
;; random bits. Chez installs a zero-allocation buffered fast path over this
;; binding in rt.ss; Gambit uses this portable definition directly.
(define (jolt-random-uuid)
  (let* ((b (jolt-random-bytes 16))
         (b6 (fxior (fxand (bytevector-u8-ref b 6) #x0f) #x40))
         (b8 (fxior (fxand (bytevector-u8-ref b 8) #x3f) #x80))
         (msb (uuid-pack-s64
                (fxior (fxarithmetic-shift-left (bytevector-u8-ref b 0) 8) (bytevector-u8-ref b 1))
                (fxior (fxarithmetic-shift-left (bytevector-u8-ref b 2) 8) (bytevector-u8-ref b 3))
                (fxior (fxarithmetic-shift-left (bytevector-u8-ref b 4) 8) (bytevector-u8-ref b 5))
                (fxior (fxarithmetic-shift-left b6 8) (bytevector-u8-ref b 7))))
         (lsb (uuid-pack-s64
                (fxior (fxarithmetic-shift-left b8 8) (bytevector-u8-ref b 9))
                (fxior (fxarithmetic-shift-left (bytevector-u8-ref b 10) 8) (bytevector-u8-ref b 11))
                (fxior (fxarithmetic-shift-left (bytevector-u8-ref b 12) 8) (bytevector-u8-ref b 13))
                (fxior (fxarithmetic-shift-left (bytevector-u8-ref b 14) 8) (bytevector-u8-ref b 15)))))
    (make-juuid msb lsb #f)))

(define (hex-char? c) (or (and (char>=? c #\0) (char<=? c #\9))
                          (and (char>=? c #\a) (char<=? c #\f))
                          (and (char>=? c #\A) (char<=? c #\F))))
(define (uuid-hexv c)
  (cond ((and (char>=? c #\0) (char<=? c #\9)) (fx- (char->integer c) 48))
        ((and (char>=? c #\a) (char<=? c #\f)) (fx- (char->integer c) 87))
        (else (fx- (char->integer c) 55))))

;; ASCII 0..127 -> hex nibble 0..15, with bit 4 (#x10) set for uppercase A..F; -1 otherwise.
(define uuid-hex-lut
  (let ((v (make-vector 128 -1)))
    (let loop ((i 0))
      (when (fx<? i 10)
        (vector-set! v (fx+ 48 i) i)
        (loop (fx+ i 1))))
    (let loop ((i 0))
      (when (fx<? i 6)
        (vector-set! v (fx+ 97 i) (fx+ 10 i))
        (vector-set! v (fx+ 65 i) (fx+ 26 i))
        (loop (fx+ i 1))))
    v))

(define (uuid-hex-at s i)
  (let ((cp (char->integer (string-ref s i))))
    (if (fx<? cp 128) (vector-ref uuid-hex-lut cp) -1)))

;; Parse 4 hex chars at p..p+3 in one pass; returns -1 on any non-hex char,
;; else a fixnum with bits 0..15 = 16-bit value and bit 16 = uppercase seen.
(define (uuid-hex4-tagged s p)
  (let* ((d0 (uuid-hex-at s p))
         (d1 (uuid-hex-at s (fx+ p 1)))
         (d2 (uuid-hex-at s (fx+ p 2)))
         (d3 (uuid-hex-at s (fx+ p 3)))
         (fl (fxior d0 d1 d2 d3)))
    (if (fx<? fl 0)
        -1
        (fxior (if (fx=? (fxand fl 16) 0) 0 #x10000)
               (fxarithmetic-shift-left (fxand d0 15) 12)
               (fxarithmetic-shift-left (fxand d1 15) 8)
               (fxarithmetic-shift-left (fxand d2 15) 4)
               (fxand d3 15)))))

;; Validate canonical 8-4-4-4-12 shape and build juuid in one pass, or #f.
;; Already-lowercase inputs reuse s as the cached string slot (zero extra string
;; allocation); uppercase inputs leave str #f so juuid-s lazily formats lowercase.
(define (uuid-try-parse-canonical s)
  (and (string? s) (fx=? (string-length s) 36)
       (char=? (string-ref s 8) #\-) (char=? (string-ref s 13) #\-)
       (char=? (string-ref s 18) #\-) (char=? (string-ref s 23) #\-)
       (let* ((t0 (uuid-hex4-tagged s 0))  (t1 (uuid-hex4-tagged s 4))
              (t2 (uuid-hex4-tagged s 9))  (t3 (uuid-hex4-tagged s 14))
              (t4 (uuid-hex4-tagged s 19)) (t5 (uuid-hex4-tagged s 24))
              (t6 (uuid-hex4-tagged s 28)) (t7 (uuid-hex4-tagged s 32))
              (all (fxior t0 t1 t2 t3 t4 t5 t6 t7)))
         (and (fx>=? all 0)
              (make-juuid
                (uuid-pack-s64 (fxand t0 #xFFFF) (fxand t1 #xFFFF)
                               (fxand t2 #xFFFF) (fxand t3 #xFFFF))
                (uuid-pack-s64 (fxand t4 #xFFFF) (fxand t5 #xFFFF)
                               (fxand t6 #xFFFF) (fxand t7 #xFFFF))
                (if (fx=? (fxand all #x10000) 0) s #f))))))

;; #uuid literal -> a uuid value (the emitter lowers the :uuid node to this), and
;; the uuid entry of default-data-readers: UUID/fromString of a string.
(define (jolt-uuid-from-string s)
  (unless (string? s)
    (throw-jvm (quote IllegalArgumentException) "#uuid data reader expected string"))
  (uuid-from-string-jvm s))

;; parse-uuid: UUID/fromString, with nil for a string it refuses and an error on a
;; non-string.
(define (jolt-parse-uuid s)
  (if (string? s)
      (let ((u (uuid-parse s))) (if (string? u) jolt-nil u))
      (jolt-cast-throw s "java.lang.String" (jolt-null-invoke "String.length()" "name"))))

;; uuid? / random-uuid / parse-uuid are OVERLAY fns (they read :jolt/type), so
;; the prelude would clobber a def-var! here — they're asserted in post-prelude.ss.

;; --- java.util.UUID bit views ------------------------------------------------
;; msb and lsb are stored directly as SIGNED 64-bit exact integers, matching the
;; JVM's two-long view: compareTo orders by signed msb then lsb, so a uuid with
;; the high bit set sorts FIRST — before the nil uuid (UUID.compareTo). The
;; instance method surface over these lives with the ctors in java/io.ss.
(define (uuid-cmp a b)
  (let ((ma (juuid-msb a)) (mb (juuid-msb b)))
    (cond ((< ma mb) -1) ((> ma mb) 1)
          (else (let ((la (juuid-lsb a)) (lb (juuid-lsb b)))
                  (cond ((< la lb) -1) ((> la lb) 1) (else 0)))))))
;; a uuid is Comparable — compare / sort / sorted colls agree with .compareTo.
;; java.util.UUID's own parse and 2-long construction (UUID/fromString, (UUID.
;; msb lsb)), here so both hosts register the statics over one definition.
(define (uuid-split-dashes s)
  (let ((len (string-length s)))
    (let loop ((i 0) (start 0) (acc '()))
      (cond ((fx=? i len) (reverse (cons (substring s start len) acc)))
            ((char=? (string-ref s i) #\-)
             (loop (fx+ i 1) (fx+ i 1) (cons (substring s start i) acc)))
            (else (loop (fx+ i 1) start acc))))))
;; UUID.fromString's grammar past the canonical shape: at most 36 characters, five
;; groups of hex digits, each a non-negative long masked to its width. The uuid,
;; or the message of the JDK's IllegalArgumentException.
(define (uuid-parse s)
  (define (part-u p)                    ; a group's value, or #f
    (let ((n (string-length p)))
      (and (fx<=? 1 n 36)
           (let loop ((i 0) (acc 0))
             (if (fx=? i n)
                 (and (<= acc #x7FFFFFFFFFFFFFFF) acc)
                 (let ((c (string-ref p i)))
                   (and (hex-char? c)
                        (loop (fx+ i 1) (+ (* acc 16) (uuid-hexv c))))))))))
  (or (uuid-try-parse-canonical s)
      (if (fx>? (string-length s) 36)
          "UUID string too large"
          (let ((ps (map part-u (uuid-split-dashes s))))
            (if (and (= (length ps) 5) (for-all values ps))
                (apply (lambda (p0 p1 p2 p3 p4)
                         (uuid-from-halves
                          (bitwise-ior (bitwise-arithmetic-shift-left (bitwise-and p0 #xFFFFFFFF) 32)
                                       (bitwise-arithmetic-shift-left (bitwise-and p1 #xFFFF) 16)
                                       (bitwise-and p2 #xFFFF))
                          (bitwise-ior (bitwise-arithmetic-shift-left (bitwise-and p3 #xFFFF) 48)
                                       (bitwise-and p4 #xFFFFFFFFFFFF))))
                       ps)
                (string-append "Invalid UUID string: " s))))))
(define (uuid-from-string-jvm s0)
  (when (jolt-nil? s0)
    (throw-jvm (quote NullPointerException) "Cannot invoke \"String.length()\" because \"name\" is null"))
  (let ((u (uuid-parse (jolt-str-render-one s0))))
    (if (string? u) (throw-jvm (quote IllegalArgumentException) u) u)))
(define (uuid-norm-s64 n)
  (if (fixnum? n)
      n
      (let ((e (if (and (integer? n) (exact? n)) n (jnum->exact n))))
        (if (and (>= e -9223372036854775808) (<= e 9223372036854775807))
            e
            (let ((u (bitwise-and e #xFFFFFFFFFFFFFFFF)))
              (if (>= u #x8000000000000000) (- u #x10000000000000000) u))))))
(define (uuid-from-halves msb lsb)
  (make-juuid (uuid-norm-s64 msb) (uuid-norm-s64 lsb) #f))
(register-compare-arm! (lambda (a b) (and (juuid? a) (juuid? b)))
                       (lambda (a b) (uuid-cmp a b)))

;; str of a uuid -> the bare 36-char string; pr-str -> #uuid "…".
(register-str-render! juuid? juuid-s)
(define (juuid-pr u) (string-append "#uuid \"" (juuid-s u) "\""))
(register-pr-arm! juuid? juuid-pr)
;; two uuids are = iff same 128 bits.
(register-eq-arm! (lambda (a b) (or (juuid? a) (juuid? b)))
                  (lambda (a b)
                    (and (juuid? a) (juuid? b)
                         (= (juuid-msb a) (juuid-msb b))
                         (= (juuid-lsb a) (juuid-lsb b)))))
;; and hash as UUID.hashCode, which is what Util.hasheq answers for one: the
;; equal-hash fallback gave every uuid the same hash (#1313).
(define (uuid-hashcode u)
  (let* ((hilo (bitwise-xor (juuid-msb u) (juuid-lsb u)))
         (x (bitwise-and (bitwise-xor (bitwise-arithmetic-shift-right hilo 32) hilo)
                         #xFFFFFFFF)))
    (if (>= x #x80000000) (- x #x100000000) x)))
(register-hash-arm! juuid? uuid-hashcode)

;; --- bigint / biginteger -----------------------------------------------------
;; JVM bigint/biginteger coerce: string → parsed integer, double/float →
;; truncated integer, ratio → quotient, integer → exact integer. A double goes
;; through BigDecimal.valueOf, i.e. its shortest decimal string, not its binary
;; value: (bigint 1e30) is 10^30, not 1000000000000000019884624838656. Chez's
;; number->string is the shortest round-trip form, as Double.toString is.
;; BigDecimal.valueOf(double) parses Double.toString, so NaN and the infinities fail
;; on their first letter (or on the one after the sign).
(define (jolt-bigdec-nonfinite-throw x)
  (throw-jvm 'NumberFormatException
             (string-append "Character " (if (nan? x) "N" "I")
                            " is neither a decimal digit number, decimal point, nor \"e\" notation exponential mark.")))
(define (jolt-bigint x)
  (cond ((string? x) (parse-int-or-throw x 10 "big"))
        ((jfloat? x) (jolt-bigint (jfloat-fl x)))
        ((flonum? x)
         (if (or (finite? x) (zero? x))
             (truncate (string->number (string-append "#e" (number->string x)) 10))
             (jolt-bigdec-nonfinite-throw x)))
        ((number? x) (inexact->exact (truncate x)))
        ;; a number outside the tower truncates toward zero, as
        ;; BigDecimal.toBigInteger does: (bigint -2.5M) is -2
        ((jolt-num-slow? x) (jolt-cast-truncate-slow x))
        ;; (BigInteger. x) is what clojure.core/bigint falls through to, and a
        ;; null is taken as the String it might be
        ((jolt-nil? x) (throw-jvm 'NullPointerException (jolt-null-invoke "String.length()" "val")))
        (else (throw-jvm 'IllegalArgumentException
                         "No matching ctor found for class java.math.BigInteger"))))
(def-var! "clojure.core" "bigint" jolt-bigint)
(def-var! "clojure.core" "biginteger" jolt-bigint)

;; --- tagged-literal ----------------------------------------------------------
;; (tagged-literal tag form): a tagged value with :tag / :form. tagged-literal? is
;; overlay (reads :jolt/type) so it's overridden in post-prelude.ss.
(define-record-type jtagged (fields tag form) (nongenerative chez-jtagged-v1))
(define (jolt-tagged-literal tag form) (make-jtagged tag form))
(define (jolt-tagged-literal-pred? x) (jtagged? x))
(define kw-tl-tag (keyword #f "tag"))
(define kw-tl-form (keyword #f "form"))
(register-get-arm! jtagged?
  (lambda (coll k d)
    (cond ((jolt=2 k kw-tl-tag) (jtagged-tag coll))
          ((jolt=2 k kw-tl-form) (jtagged-form coll))
          (else d))))
(define (jtagged-pr t) (string-append "#" (jolt-pr-str (jtagged-tag t)) " " (jolt-pr-readable (jtagged-form t))))
(register-pr-arm! jtagged? jtagged-pr)
;; Number.equals: the same boxed class and value. jolt's classes follow the value
;; (a flonum is a Double, an exact integer a Long or a BigInt by range, any other
;; exact a Ratio), so same kind and = is the test. Double.equals compares
;; doubleToLongBits: every NaN equals every NaN, 0.0 is not -0.0.
(define (java-number-equals? n o)
  (and (number? o)
       (cond ((flonum? n) (and (flonum? o) (if (= n n) (eqv? n o) (not (= o o)))))
             ((exact? n) (and (exact? o) (eq? (integer? n) (integer? o)) (= n o)))
             (else (eqv? n o)))))
;; Objects.equals: a's own .equals, null-safe — the seam java.util.Objects, an
;; Optional's and a tagged literal's equality share, and the key test of every
;; java.util map and set. The common keys answer here directly, without the host
;; method table, whose by-name walk made a HashMap of keyword or vector keys
;; several times slower: a keyword's .equals is identity, a boolean's is too
;; here, a symbol's and a character's are =, and a persistent collection's is
;; records-dispatch.ss jolt-dot-equals (no deftype can stand in for one).
(define (objects-equals? a b)
  (cond ((eq? a b) #t)
        ((jolt-nil? a) #f)
        ((number? a) (java-number-equals? a b))
        ((string? a) (and (string? b) (string=? a b)))
        ((or (keyword-t? a) (boolean? a)) #f)
        ((symbol-t? a) (jolt=2 a b))
        ((char? a) (and (char? b) (char=? a b)))
        ((or (pvec? a) (pmap? a) (pset? a) (cseq? a) (empty-list-t? a))
         (jolt-dot-equals a b))
        (else (jolt-truthy? (record-method-dispatch a "equals" (jolt-list b))))))
;; two tagged literals are = iff tag and form are .equals, as TaggedLiteral.equals
;; is (so 1.0 and (float 1.0) forms differ, where = would call them equal) — they
;; work as map keys / set members. The hash is TaggedLiteral.hashCode,
;; 31 * hash(tag) + hash(form) over the Java hashCodes, which agree with .equals.
(register-eq-arm! (lambda (a b) (or (jtagged? a) (jtagged? b)))
                  (lambda (a b) (and (jtagged? a) (jtagged? b)
                                     (objects-equals? (jtagged-tag a) (jtagged-tag b))
                                     (objects-equals? (jtagged-form a) (jtagged-form b)))))
(register-hash-arm! jtagged?
  (lambda (t) (i32 (+ (* 31 (jolt-java-hashcode (jtagged-tag t)))
                      (jolt-java-hashcode (jtagged-form t))))))
(def-var! "clojure.core" "tagged-literal" jolt-tagged-literal)
;; tagged-literal? is OVERLAY (reads :jolt/type) — asserted in post-prelude.ss.

;; --- hash family (JVM-compatible via hasheq.ss) ------------------------------
;; Object.hashCode parity: Java's specified String hash and Clojure's Symbol hash
;; (Util.hashCombine), so (.hashCode s) / (.hashCode sym) match the JVM. 32-bit int.
;; Read by natives-str.ss (String.hashCode) and by the keyword/symbol arms in
;; records-dispatch.ss — a shared file, which is why these live here and not in
;; the java/ tree the Gambit boot excludes.
(define (jolt-u32 x) (bitwise-and x #xFFFFFFFF))
(define (jolt-s32 x) (let ((m (jolt-u32 x))) (if (>= m #x80000000) (- m #x100000000) m)))
;; String.hashCode is over UTF-16 units, so an astral char adds both halves.
(define (java-string-hash s) (java-string-hashcode s))   ; hasheq.ss
;; in fixnums where they hold the sum, whose terms are below 2^38
(define (java-hash-combine seed hash)
  (if (fixnum? #xFFFFFFFFFF)
      (let* ((su (fxand seed #xFFFFFFFF))
             (signed (fx- (fxxor su #x80000000) #x80000000))
             (add (fx+ (fx+ (fxand hash #xFFFFFFFF) #x9e3779b9) (fx+ (fx* su 64) (fxsra signed 2)))))
        (fx- (fxxor (fxxor su (fxand add #xFFFFFFFF)) #x80000000) #x80000000))
      (let* ((su (jolt-u32 seed))
             (sl (bitwise-arithmetic-shift-left su 6))
             (sr (bitwise-arithmetic-shift-right (jolt-s32 su) 2))
             (add (+ (jolt-u32 hash) #x9e3779b9 sl sr)))
        (jolt-s32 (bitwise-xor su (jolt-u32 add))))))
(define (java-symbol-hash name ns)
  (java-hash-combine (java-string-hash name) (if ns (java-string-hash ns) 0)))
;; Keyword.hashCode() is sym.hashCode() + 0x9e3779b9: the JAVA hash of the symbol, not
;; the hasheq a keyword holds.
(define (java-keyword-hash k)
  (jolt-s32 (+ (java-symbol-hash (keyword-t-name k) (keyword-t-ns k)) #x9e3779b9)))

;; Number.hashCode: Long's (int)(v ^ v>>>32) inside long range (BigInt's too —
;; it hashes its long part the same way), the BigInteger hash outside it,
;; Double's over doubleToLongBits (one canonical NaN), Ratio's numerator ^
;; denominator. Not the hasheq clojure.core/hash answers for a number.
(define (jolt-java-number-hashcode n)
  (cond ((and (fixnum? n) (<= 0 n 2147483647)) n)
        ((flonum? n)
         (let ((bits (if (= n n) (double-to-raw-bits n) #x7ff8000000000000)))
           (i32 (bitwise-xor bits (bitwise-arithmetic-shift-right bits 32)))))
        ((and (exact? n) (integer? n))
         (if (and (>= n -9223372036854775808) (<= n 9223372036854775807))
             (let ((u (bitwise-and n #xFFFFFFFFFFFFFFFF)))
               (i32 (bitwise-xor u (bitwise-arithmetic-shift-right u 32))))
             (big-integer-hashcode n)))
        ((exact? n) (i32 (bitwise-xor (big-integer-hashcode (numerator n))
                                      (big-integer-hashcode (denominator n)))))
        (else (jolt-hash n))))

;; Java .hashCode() for a collection (java.util.Map/Set/List semantics), NOT the
;; Murmur3 hasheq that clojure.core/hash uses. A library computing .hashCode on its
;; own collection type (flatland's OrderedMap via APersistentMap/mapHash, OrderedSet
;; summing element .hashCodes) must agree with jolt's builtins, so map/set/vector
;; .hashCode go here. Recursive: a nested collection element hashes the same way; a
;; scalar routes to its own .hashCode. Every fold accumulates in a 32-bit int, as
;; APersistentMap.mapHash / APersistentSet.hashCode / List.hashCode do. A vector, map,
;; set or record keeps the answer beside its hasheq, as the reference's _hash does.
(define-syntax java-hash-kept
  (syntax-rules ()
    ((_ x slot slot-set! compute)
     (or (hash-slot-hashcode (slot x))
         (let ((h compute))
           (slot-set! x (hash-slot-with-hashcode (slot x) h))
           h)))))
(define (jolt-java-hashcode x)
  (cond
    ((jolt-nil? x) 0)
    ((string? x) (java-string-hashcode x))
    ((number? x) (jolt-java-number-hashcode x))
    ((keyword-t? x) (java-keyword-hash x))
    ((symbol-t? x) (java-symbol-hash (symbol-t-name x) (symbol-t-ns x)))
    ((pvec? x) (java-hash-kept x pvec-hasheq pvec-hasheq-set! (pvec-java-hash x)))
    ((pmap? x)
     (java-hash-kept x pmap-hasheq pmap-hasheq-set!
       (pmap-fold x (lambda (k v a)
                      (i32 (+ a (bitwise-xor (jolt-java-hashcode k) (jolt-java-hashcode v))))) 0)))
    ((pset? x)
     (java-hash-kept x pset-hasheq pset-hasheq-set!
       (pset-fold x (lambda (e a) (if (jolt-nil? e) a (i32 (+ a (jolt-java-hashcode e))))) 0)))
    ;; a sorted coll is a Map / Set too. Without this arm it fell to the else
    ;; clause, whose record-method-dispatch "hashCode" comes straight back here.
    ((htable-sorted-map? x)
     (sc-tree-fold-kv (scoll-tree x)
                      (lambda (k v a) (i32 (+ a (bitwise-xor (jolt-java-hashcode k) (jolt-java-hashcode v)))))
                      0))
    ((htable-sorted-set? x)
     (sc-tree-fold-kv (scoll-tree x)
                      (lambda (k v a) (i32 (+ a (jolt-java-hashcode k)))) 0))
    ((or (cseq? x) (empty-list-t? x) (jolt-lazyseq? x))
     (seq-hash-refuse-unbounded! (jolt-seq x))
     ;; a long one's is remembered for it; a short one's costs less than looking it up
     (let loop ((s (jolt-seq x)) (i 0) (h 1))
       (cond ((jolt-nil? s) h)
             ((fx=? i 16) (seq-hashcode-cached x (lambda () (seq-java-hash s h))))
             (else (loop (seq-step s) (fx+ i 1)
                         (i32 (+ (* 31 h) (jolt-java-hashcode (seq-first s)))))))))
    ;; a jrec is jolt-map? (so dot-coll?) — route it here directly, NOT through
    ;; record-method-dispatch, which would re-enter the .hashCode arm and loop. A
    ;; declared hashCode governs (flatland's types via APersistentMap/mapHash);
    ;; else a record's is APersistentMap.mapHash over its entries, as defrecord's
    ;; hashCode is, and a deftype's is Object.hashCode, its identity. Both used
    ;; to answer the record hasheq.
    ;; One whose slot holds a hashCode has declared none.
    ((jrec? x) (or (hash-slot-hashcode (jrec-hasheq x))
                   (let ((m (jrec-method-arity x "hashCode" 1)))
                     (if m
                         (call-declared-hash m x)
                         (java-hash-kept x jrec-hasheq jrec-hasheq-set!
                           (if (jrec-record? x)
                               (fold-left (lambda (a e)
                                            (i32 (+ a (bitwise-xor (jolt-java-hashcode (car e))
                                                                   (jolt-java-hashcode (cdr e))))))
                                          0 (jrec-entry-pairs x))
                               (jolt-identity-hasheq x)))))))
    ;; any other sequential coll (a PersistentQueue) is a java.util.List
    ((jolt-sequential? x) (seq-java-hash (jolt-seq x) 1))
    (else (record-method-dispatch x "hashCode" jolt-nil))))
;; List.hashCode from H on, over what is left of a seq
(define (seq-java-hash s h)
  (if (jolt-nil? s) h
      (seq-java-hash (seq-step s) (i32 (+ (* 31 h) (jolt-java-hashcode (seq-first s)))))))
(define (pvec-java-hash p)
  (let ((n (pvec-cnt p)))
    (define (over leaf from to h)
      (if (fx=? from to) h
          (over leaf (fx+ from 1) to (i32 (+ (* 31 h) (jolt-java-hashcode (vector-ref leaf from)))))))
    (if (fx=? n (vector-length (pvec-tail p)))
        (over (pvec-tail p) 0 n 1)
        (let loop ((i 0) (h 1))
          (if (fx=? i n) h
              (let-values (((leaf off) (pv-leaf-for p i)))
                (let ((run (fxmin (fx- (vector-length leaf) off) (fx- n i))))
                  (loop (fx+ i run) (over leaf off (fx+ off run) h)))))))))
(def-var! "jolt.host" "java-hashcode" jolt-java-hashcode)

;; Replaces the old 24-bit masked hash with JVM Murmur3 hasheq.
(define (nm-hash x) (jolt-hasheq x))
;; clojure.core/hash-combine (core_deftype.clj) is
;;   (Util/hashCombine x (Util/hash y))
;; — the first argument is a seed the caller already has as an int, the second is
;; a VALUE that gets hashed on the way in. Passing y through raw made
;; (hash-combine 0 "a") throw out of bitwise-and instead of hashing, so any
;; ported library folding hash-combine over values (compliment hashes the
;; classpath strings that way) died on the first non-integer.
(define (nm-hash-combine seed x) (hash-combine seed (jolt-java-hashcode x)))
(define (nm-hash-ordered-coll coll) (hash-ordered (jolt-seq coll)))
(define (nm-hash-unordered-coll coll) (hash-unordered (jolt-seq coll)))
(define (nm-mix-collection-hash hash-basis count) (mix-coll-hash hash-basis count))
(def-var! "clojure.core" "hash" nm-hash)
(def-var! "clojure.core" "hash-combine" nm-hash-combine)
(def-var! "clojure.core" "hash-ordered-coll" nm-hash-ordered-coll)
(def-var! "clojure.core" "mix-collection-hash" nm-mix-collection-hash)
(def-var! "clojure.core" "hash-unordered-coll" nm-hash-unordered-coll)
