;; host-static-classes-extra.ss — lazy self-contained host classes extracted
;; from host-static-classes.ss: StringTokenizer, StringJoiner,
;; java.lang.reflect.Modifier, Arrays (asList/compare/mismatch/toString/binarySearch),
;; SplittableRandom, and ThreadLocalRandom.
;; Loaded on first reference (lazy-shims.ss) after host-static-classes.ss.


;; ---- StringTokenizer --------------------------------------------------------
;; state: a vector #(tokens-list pos)
(define (st-tokenize s delims)
  (let ((dset (string->list delims)))
    (let loop ((chars (string->list s)) (cur '()) (toks '()))
      (cond ((null? chars) (reverse (if (null? cur) toks (cons (list->string (reverse cur)) toks))))
            ((memv (car chars) dset)
             (loop (cdr chars) '() (if (null? cur) toks (cons (list->string (reverse cur)) toks))))
            (else (loop (cdr chars) (cons (car chars) cur) toks))))))
;; state: #(token-VECTOR pos) — length/list-ref per token made a full drain
;; O(tokens^2); a vector makes every method O(1).
(define (st-toks self) (vector-ref (jhost-state self) 0))
(define (st-pos self) (vector-ref (jhost-state self) 1))
(define (st-next! self)
  (let ((toks (st-toks self)) (p (st-pos self)))
    (if (fx<? p (vector-length toks))
        (begin (vector-set! (jhost-state self) 1 (fx+ p 1)) (vector-ref toks p))
        (jolt-throw (jolt-host-throwable "java.util.NoSuchElementException" "no more tokens")))))
(define (st-more? self) (fx<? (st-pos self) (vector-length (st-toks self))))

;; ---- StringJoiner -----------------------------------------------------------
;; state: #(delimiter prefix suffix empty-value parts-reversed count body-length)
;; editscript's :clj string patch (sreplace-character) builds its result through
;; one, a part per edit, so add is O(1) (a cons, plus a running body length that
;; makes length O(1) as on the JDK) and toString fills ONE preallocated string
;; back to front from the reversed parts -- no intermediate strings and no
;; apply over a list as long as the edit script.
;; empty-value is #f until setEmptyValue; until then an empty joiner renders
;; prefix+suffix, as the JDK does.
(define (sj-arg x) (java-string-of x))
;; a constructor or setEmptyValue argument: Objects.requireNonNull's NPE for nil
(define (sj-required x what)
  (if (eq? x jolt-nil)
      (throw-jvm 'NullPointerException (string-append "The " what " must not be null"))
      (sj-arg x)))
(define-syntax sj-st (syntax-rules () ((_ self i) (vector-ref (jhost-state self) i))))
(define (sj-count self) (sj-st self 5))
;; delimiters + parts, without prefix/suffix
(define (sj-body-length self)
  (let ((n (sj-count self)))
    (if (fx=? n 0)
        0
        (fx+ (sj-st self 6) (fx* (fx- n 1) (string-length (sj-st self 0)))))))
(define (sj-empty-value? self) (and (fx=? (sj-count self) 0) (sj-st self 3)))
(define (sj-length self)
  (or (and (sj-empty-value? self) (string-length (sj-st self 3)))
      (fx+ (string-length (sj-st self 1)) (sj-body-length self)
           (string-length (sj-st self 2)))))
;; Copy the body into OUT ending at index END, back to front.
(define (sj-fill-body! self out end)
  (let ((delim (sj-st self 0)) (dl (string-length (sj-st self 0))))
    (let loop ((ps (sj-st self 4)) (end end))
      (unless (null? ps)
        (let* ((p (car ps)) (pl (string-length p)) (at (fx- end pl)))
          (sa-string-copy-range! out at p 0 pl)
          (unless (null? (cdr ps))
            (sa-string-copy-range! out (fx- at dl) delim 0 dl)
            (loop (cdr ps) (fx- at dl))))))))
(define (sj-body self)
  (let* ((n (sj-body-length self)) (out (make-string n)))
    (sj-fill-body! self out n)
    out))
(define (sj-render self)
  (if (sj-empty-value? self)
      (sj-st self 3)
      (let* ((pre (sj-st self 1)) (suf (sj-st self 2))
             (total (sj-length self)) (out (make-string total))
             (sl (string-length suf)))
        (sa-string-copy-range! out 0 pre 0 (string-length pre))
        (sj-fill-body! self out (fx- total sl))
        (sa-string-copy-range! out (fx- total sl) suf 0 sl)
        out)))
(define (sj-add! self x)
  (let ((st (jhost-state self)) (s (sj-arg (jolt-checkcast "java.lang.CharSequence" x))))
    (vector-set! st 4 (cons s (vector-ref st 4)))
    (vector-set! st 5 (fx+ (vector-ref st 5) 1))
    (vector-set! st 6 (fx+ (vector-ref st 6) (string-length s)))
    self))
(define (sj-make delim prefix suffix)
  (make-jhost "string-joiner"
    (vector (sj-required delim "delimiter") (sj-required prefix "prefix")
            (sj-required suffix "suffix") #f '() 0 0)))

;; --- Arrays.asList ----------------------------------------------------------
;; A fixed-size List VIEW of the array: .set writes the array and aset shows
;; through the list, and add/remove raise UnsupportedOperationException, as
;; java.util.Arrays$ArrayList does. The view shares the array's backing vector
;; in ArrayList's state layout — #(backing count head) — so the ArrayList
;; accessors read it unchanged. A reference array's backing is a plain vector
;; and is never replaced (only fxvector and string backings promote), so the
;; view cannot detach from its array.
;;
;; asList is varargs: an Object[] is the list's array, and loose elements get a
;; fresh one, the looseness String/format already has.
;; A lone nil is the null array the JVM's asList(T...) is handed, so it raises
;; NullPointerException (it used to be a one-element list of nil).
(define (arrays-as-list . args)
  (when (and (pair? args) (null? (cdr args)) (jolt-nil? (car args)))
    (throw-jvm 'NullPointerException "Cannot read the array length because \"array\" is null"))
  (let ((arr (if (and (= 1 (length args)) (jolt-array? (car args))
                      (na-ref-kind? (jolt-array-kind (car args))))
                 (car args)
                 (make-jolt-array (list->vector args) 'object))))
    (make-jhost "arrays-aslist" (vector (jolt-array-vec arr) (ja-len arr) 0))))
(define arrays-aslist-methods
  (let ((read-only (lambda (name) (cdr (assoc name arraylist-methods)))))
    (append
      (map (lambda (n) (cons n (read-only n)))
           '("get" "set" "size" "isEmpty" "contains" "toArray" "iterator"))
      (list (cons "getFirst" al-first) (cons "getLast" al-last))
      (map (lambda (e) (cons (car e) (host-arity-of (cdr e) #t aslist-unsupported)))
           '(("add" 1 2) ("addAll" 1 2) ("remove" 1) ("clear" 0)
             ("addFirst" 1) ("addLast" 1) ("removeFirst" 0) ("removeLast" 0))))))
(define (arrays-sign n) (cond ((< n 0) -1) ((> n 0) 1) (else 0)))
;; Double.compare: -0.0 before 0.0, NaN after everything and equal to itself.
(define (arrays-fl-compare x y)
  (cond ((fl<? x y) -1)
        ((fl>? x y) 1)
        ((eqv? x y) 0)
        ((flnan? x) (if (flnan? y) 0 1))
        ((flnan? y) -1)
        ((eqv? x -0.0) -1)              ; x is -0.0, y is 0.0
        (else 1)))
(define (arrays-elem-compare kind x y unsigned?)
  (case kind
    ((byte) (if unsigned? (fx- (fxand x 255) (fxand y 255)) (fx- x y)))
    ((short) (if unsigned? (fx- (fxand x #xFFFF) (fxand y #xFFFF)) (fx- x y)))
    ((char) (fx- (char->integer x) (char->integer y)))
    ((int) (arrays-sign (if unsigned? (- (logand x #xFFFFFFFF) (logand y #xFFFFFFFF)) (- x y))))
    ((long) (arrays-sign (if unsigned?
                             (- (logand x #xFFFFFFFFFFFFFFFF) (logand y #xFFFFFFFFFFFFFFFF))
                             (- x y))))
    ((boolean) (cond ((eq? x y) 0) (x 1) (else -1)))
    ((double float) (arrays-fl-compare x y))
    (else (cond ((eq? x y) 0)
                ((jolt-nil? x) -1)
                ((jolt-nil? y) 1)
                (else (jnum->exact (jolt-compare x y)))))))
;; The two ranges' elements are equal as mismatch reads them: a primitive by its
;; bits (so NaN matches NaN and -0.0 does not match 0.0), a reference element by
;; equals.
(define (arrays-elem-same? kind x y)
  (if (na-ref-kind? kind) (objects-equals? x y) (eqv? x y)))
(define (arrays-backing a) (jolt-array-vec a))
;; An element as its backing holds it: a float[] element stays a flonum, so the
;; double compare reads it directly.
(define (arrays-backing-ref v i)
  (cond ((fxvector? v) (fxvector-ref v i))
        ((vector? v) (vector-ref v i))
        ((string? v) (string-ref v i))
        ((bytevector? v) (bytevector-s8-ref v i))
        (else (flvector-ref v i))))
(define (arrays-compare-range a af at b bf bt unsigned?)
  (let ((kind (jolt-array-kind a)) (va (arrays-backing a)) (vb (arrays-backing b))
        (n (min (- at af) (- bt bf))))
    (let loop ((i 0))
      (if (= i n)
          (- (- at af) (- bt bf))
          (let ((c (arrays-elem-compare kind (arrays-backing-ref va (+ af i)) (arrays-backing-ref vb (+ bf i))
                                        unsigned?)))
            (if (eqv? c 0) (loop (+ i 1)) c))))))
(define (arrays-mismatch-range a af at b bf bt)
  (let ((kind (jolt-array-kind a)) (va (arrays-backing a)) (vb (arrays-backing b))
        (la (- at af)) (lb (- bt bf)))
    (let ((n (min la lb)))
      (let loop ((i 0))
        (cond ((= i n) (if (= la lb) -1 n))
              ((arrays-elem-same? kind (arrays-backing-ref va (+ af i)) (arrays-backing-ref vb (+ bf i)))
               (loop (+ i 1)))
              (else i))))))
;; The two-array forms accept null arrays (null before any array); the range
;; forms do not.
(define (arrays-compare-entry unsigned?)
  (case-lambda
    ((a b)
     (cond ((eq? a b) 0)
           ((jolt-nil? a) -1)
           ((jolt-nil? b) 1)
           (else (arrays-compare-range a 0 (ja-len a) b 0 (ja-len b) unsigned?))))
    ((a af at b bf bt)
     (let ((af (jnum->exact af)) (at (jnum->exact at)) (bf (jnum->exact bf)) (bt (jnum->exact bt)))
       (arrays-range-check! a af at "a")
       (arrays-range-check! b bf bt "b")
       (arrays-compare-range a af at b bf bt unsigned?)))))
;; compareUnsigned exists for the integral arrays only, as on the JVM.
(define (arrays-unsigned-check! a)
  (unless (or (jolt-nil? a) (memq (jolt-array-kind a) '(byte short int long)))
    (throw-jvm 'IllegalArgumentException "No matching field or method: java.util.Arrays/compareUnsigned")))
(define arrays-compare (arrays-compare-entry #f))
(define arrays-compare-unsigned
  (let ((f (arrays-compare-entry #t)))
    (case-lambda
      ((a b) (arrays-unsigned-check! a) (arrays-unsigned-check! b) (f a b))
      ((a af at b bf bt) (arrays-unsigned-check! a) (arrays-unsigned-check! b) (f a af at b bf bt)))))
(define arrays-mismatch
  (case-lambda
    ((a b)
     (when (jolt-nil? a) (arrays-null-array "a"))
     (when (jolt-nil? b) (arrays-null-array "b"))
     (arrays-mismatch-range a 0 (ja-len a) b 0 (ja-len b)))
    ((a af at b bf bt)
     (let ((af (jnum->exact af)) (at (jnum->exact at)) (bf (jnum->exact bf)) (bt (jnum->exact bt)))
       (arrays-range-check! a af at "a")
       (arrays-range-check! b bf bt "b")
       (arrays-mismatch-range a af at b bf bt)))))
;; --- Arrays.toString / deepToString ----------------------------------------
;; "[a, b]": the elements comma-separated, "null" for a nil array or element.
(define (arrays-join-strings parts)
  (string-append "[" (jolt-str-join-comma parts) "]"))
(define (arrays-to-string a)
  (if (jolt-nil? a) "null"
      (arrays-join-strings
       (map-flat java-string-of (ja->list a)))))
;; deepToString descends into nested arrays: a reference array as deepToString,
;; a primitive one as toString, and an array already being rendered (one that
;; contains itself) as "[...]".
(define (arrays-deep-to-string a)
  (let walk ((a a) (seen '()))
    (if (jolt-nil? a) "null"
        (arrays-join-strings
         (map-flat (lambda (x)
                (cond ((jolt-nil? x) "null")
                      ((not (jolt-array? x)) (jolt-str-piece x))
                      ((not (na-ref-kind? (jolt-array-kind x))) (arrays-to-string x))
                      ((memq x seen) "[...]")
                      (else (walk x (cons a seen)))))
              (ja->list a))))))

;; --- Arrays.binarySearch ----------------------------------------------------
;; The JDK's binarySearch0 over [from, to): the index of KEY, else -(insertion
;; point + 1). A primitive array compares as its element type's compare does
;; (a double by Double.compare's order, the key first narrowed to the element
;; type as the overload's parameter is); a reference array by compareTo, or by
;; the comparator given (nil is natural order).
(define (arrays-binary-search a from to key cmp)
  (let* ((kind (jolt-array-kind a))
         (key (if (na-ref-kind? kind) key (na-elem-of kind key)))
         ;; a primitive element read off the backing, as compare reads it (a
         ;; float[] element stays the flonum the double order takes)
         (ref (if (na-ref-kind? kind)
                  (lambda (i) (ja-ref a i))
                  (let ((v (arrays-backing a))) (lambda (i) (arrays-backing-ref v i)))))
         (c (cond ((not (na-ref-kind? kind))
                   (lambda (x) (arrays-elem-compare kind x key #f)))
                  ((jolt-nil? cmp) (lambda (x) (jnum->exact (jolt-compare x key))))
                  (else (let ((f (jolt-comparator->cmp cmp)))
                          (lambda (x) (jnum->exact (f x key))))))))
    (let loop ((low from) (high (- to 1)))
      (if (> low high)
          (- (+ low 1))
          (let* ((mid (quotient (+ low high) 2)) (r (c (ref mid))))
            (cond ((< r 0) (loop (+ mid 1) high))
                  ((> r 0) (loop low (- mid 1)))
                  (else mid)))))))
(define arrays-binary-search-static
  (case-lambda
    ((a key)
     (when (jolt-nil? a) (arrays-null-array "a"))
     (arrays-elem-arg-check! a key "binarySearch" 2)
     (arrays-binary-search a 0 (ja-len a) key jolt-nil))
    ((a key cmp)
     (when (jolt-nil? a) (arrays-null-array "a"))
     (arrays-binary-search a 0 (ja-len a) key cmp))
    ((a from to key)
     (arrays-elem-arg-check! a key "binarySearch" 4)
     (let ((f (jnum->exact from)) (t (jnum->exact to)))
       (arrays-range-check! a f t "a")
       (arrays-binary-search a f t key jolt-nil)))
    ((a from to key cmp)
     (let ((f (jnum->exact from)) (t (jnum->exact to)))
       (arrays-range-check! a f t "a")
       (arrays-binary-search a f t key cmp)))))

;; --- java.util.SplittableRandom ------------------------------------------------
(define sr-golden #x9e3779b97f4a7c15)
(define (sr-xorshift z n) (bitwise-xor z (bitwise-arithmetic-shift-right z n)))
(define (sr-mix64 z)
  (let* ((z (sr-u64 (* (sr-xorshift z 30) #xbf58476d1ce4e5b9)))
         (z (sr-u64 (* (sr-xorshift z 27) #x94d049bb133111eb))))
    (sr-xorshift z 31)))
(define (sr-mix32 z)
  (let ((z (sr-u64 (* (sr-xorshift z 33) #x62a9d9ed799705f5))))
    (sr-s32 (bitwise-arithmetic-shift-right (sr-u64 (* (sr-xorshift z 28) #xcb24d0a5c88c35b3)) 32))))
(define (sr-mix-gamma z)
  (let* ((z (sr-u64 (* (sr-xorshift z 33) #xff51afd7ed558ccd)))
         (z (sr-u64 (* (sr-xorshift z 33) #xc4ceb9fe1a85ec53)))
         (z (bitwise-ior (sr-xorshift z 33) 1)))
    (if (< (bitwise-bit-count (sr-xorshift z 1)) 24)
        (bitwise-xor z #xaaaaaaaaaaaaaaaa)
        z)))
(define (make-splittable-random seed gamma)
  (make-jhost "splittable-random" (vector (sr-u64 seed) gamma)))
(define (sr-next-seed! st)
  (let ((s (sr-u64 (+ (vector-ref st 0) (vector-ref st 1)))))
    (vector-set! st 0 s)
    s))
(define (sr-next-long st) (sr-s64 (sr-mix64 (sr-next-seed! st))))
(define (sr-next-int st) (sr-mix32 (sr-next-seed! st)))
(define (sr-next-double st)
  (* (bitwise-arithmetic-shift-right (sr-mix64 (sr-next-seed! st)) 11) (expt 2.0 -53)))
;; Math.nextDown: the largest double below d, for a bounded nextDouble that
;; rounded up to its bound. Both zeros step to -Double/MIN_VALUE.
(define (sr-next-down d)
  (if (= d 0.0)
      -4.9406564584124654e-324
      (let ((bv (make-bytevector 8)))
        (bytevector-ieee-double-set! bv 0 d (endianness little))
        (let ((bits (bytevector-s64-ref bv 0 (endianness little))))
          (bytevector-s64-set! bv 0 (if (> d 0.0) (- bits 1) (+ bits 1)) (endianness little))
          (bytevector-ieee-double-ref bv 0 (endianness little))))))
;; RandomSupport.boundedNextLong / boundedNextInt: rejection sampling written with
;; the JVM's wrapping arithmetic, so the draws consumed match the JDK's.
(define (sr-bounded-long st origin bound)
  (let ((r (sr-next-long st)))
    (let* ((n (sr-s64 (- bound origin))) (m (sr-s64 (- n 1))))
      (cond
        ((= 0 (bitwise-and n m)) (sr-s64 (+ (bitwise-and r m) origin)))
        ((> n 0)
         (let loop ((u (bitwise-arithmetic-shift-right (sr-u64 r) 1)))
           (let ((r (remainder u n)))
             (if (< (sr-s64 (- (+ u m) r)) 0)
                 (loop (bitwise-arithmetic-shift-right (sr-u64 (sr-next-long st)) 1))
                 (sr-s64 (+ r origin))))))
        (else
         (let loop ((r r))
           (if (or (< r origin) (>= r bound)) (loop (sr-next-long st)) r)))))))
(define (sr-bounded-int st origin bound) (bounded-int sr-next-int st origin bound))

;; --- java.util.concurrent.ThreadLocalRandom ------------------------------------
;; One shared instance, as on the JDK, whose draws come from the calling thread's
;; own SplitMix64 state (the generator above), seeded on the thread's first draw.
;; Bounded draws go through the same RandomSupport rejection sampling as
;; SplittableRandom, in exact integers, so a nextLong range past 2^53 is drawn
;; exactly. setSeed is UnsupportedOperationException, as on the JDK.
;; The state lives in this thread's ThreadLocal table (tl-table, vreg slot 10)
;; under a key of its own, NOT in a thread parameter: a forked thread inherits a
;; parameter's value, so a thread started after its parent drew would share the
;; parent's state vector and both would advance it unsynchronized.
(define tlr-state-key (list 'tlr-state))
(define (tlr-st)
  (let ((tbl (tl-table)))
    (or (hashtable-ref tbl tlr-state-key #f)
        (let* ((s (jolt-random #x10000000000000000))
               (st (vector (sr-u64 (sr-mix64 s)) (sr-mix-gamma (sr-u64 (+ s sr-golden))))))
          (hashtable-set! tbl tlr-state-key st)
          st))))
(define tlr-instance (make-jhost "thread-local-random" #f))
;; Math.nextDown for a float
(define (tlr-float-next-down f)
  (if (= f 0.0)
      (- (expt 2.0 -149))
      (let ((bv (make-bytevector 4)))
        (bytevector-ieee-single-set! bv 0 f (endianness little))
        (let ((bits (bytevector-s32-ref bv 0 (endianness little))))
          (bytevector-s32-set! bv 0 (if (> f 0.0) (- bits 1) (+ bits 1)) (endianness little))
          (bytevector-ieee-single-ref bv 0 (endianness little))))))
(define (tlr-next-float st)
  (* (bitwise-arithmetic-shift-right (bitwise-and (sr-next-int st) #xFFFFFFFF) 8) (expt 2.0 -24)))
;; the polar method over the thread's doubles: one value per call
(define (tlr-next-gaussian st)
  (let loop ()
    (let* ((v1 (- (* 2.0 (sr-next-double st)) 1.0))
           (v2 (- (* 2.0 (sr-next-double st)) 1.0))
           (s (+ (* v1 v1) (* v2 v2))))
      (if (or (>= s 1.0) (= s 0.0))
          (loop)
          (* v1 (sqrt (/ (* -2.0 (log s)) s)))))))
(define (tlr-stream kind draw args)
  ;; ints/longs/doubles: () unlimited, (size), (origin bound), (size origin bound)
  (let* ((cls (case kind
                ((int) "java.util.stream.IntStream")
                ((long) "java.util.stream.LongStream")
                (else "java.util.stream.DoubleStream")))
         (n (length args))
         (size (and (odd? n) (sr-long-arg (car args))))
         (range (cond ((= n 2) args) ((= n 3) (cdr args)) (else '()))))
    (when (and size (< size 0))
      (throw-jvm 'IllegalArgumentException "size must be non-negative"))
    (unless (null? range)
      ;; the range is checked when the stream is made, not on its first draw
      (draw range))
    (let ((s (host-static-call cls "generate" (lambda () (draw range)))))
      (if size (record-method-dispatch s "limit" (list->cseq (list size))) s))))
(define (tlr-next-int . a)
  (let ((st (tlr-st)))
    (cond ((null? a) (sr-next-int st))
          ((null? (cdr a)) (let ((b (sr-int-arg (car a)))) (sr-check-bound b) (sr-bounded-int st 0 b)))
          (else (let ((o (sr-int-arg (car a))) (b (sr-int-arg (cadr a))))
                  (sr-check-range o b) (sr-bounded-int st o b))))))
(define (tlr-next-long . a)
  (let ((st (tlr-st)))
    (cond ((null? a) (sr-next-long st))
          ((null? (cdr a)) (let ((b (sr-long-arg (car a)))) (sr-check-bound b) (sr-bounded-long st 0 b)))
          (else (let ((o (sr-long-arg (car a))) (b (sr-long-arg (cadr a))))
                  (sr-check-range o b) (sr-bounded-long st o b))))))
(define (tlr-next-double . a)
  (let ((st (tlr-st)))
    (cond
      ((null? a) (sr-next-double st))
      ((null? (cdr a))
       (let ((b (inexact (car a))))
         (unless (and (> b 0.0) (< b +inf.0))
           (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
         (let ((r (* (sr-next-double st) b))) (if (>= r b) (sr-next-down b) r))))
      (else
       (let ((o (inexact (car a))) (b (inexact (cadr a))))
         (unless (and (finite? o) (finite? b) (< o b))
           (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
         (let* ((d (sr-next-double st))
                (r (if (< (- b o) +inf.0)
                       (+ (* d (- b o)) o)
                       (let ((ho (* 0.5 o))) (* (+ (* d (- (* 0.5 b) ho)) ho) 2.0)))))
           (if (>= r b) (sr-next-down b) r)))))))

;; ---- registrations --------------------------------------------------------
(register-class-ctor! "StringTokenizer"
  (lambda (s . delims) (make-jhost "string-tokenizer"
    (vector (list->vector
             (st-tokenize (jolt-str-piece s)
                       (if (null? delims) " \t\n\r\f" (car delims)))) 0))))
(register-host-methods! "string-tokenizer"
  (list (cons "hasMoreTokens" st-more?)
        (cons "countTokens" (lambda (self) (->num (fx- (vector-length (st-toks self)) (st-pos self)))))
        (cons "nextToken" st-next!)
        ;; StringTokenizer implements java.util.Enumeration — enumeration-seq drives
        ;; it through these, so alias them onto the token methods.
        (cons "hasMoreElements" st-more?)
        (cons "nextElement" st-next!)))
(register-class-ctor! "StringJoiner"
  (case-lambda
    ((delim) (sj-make delim "" ""))
    ((delim prefix suffix) (sj-make delim prefix suffix))))
(register-host-methods! "string-joiner"
  (list (cons "add" sj-add!)
        (cons "toString" sj-render)
        (cons "length" (lambda (self) (->num (sj-length self))))
        (cons "setEmptyValue"
              (lambda (self v) (vector-set! (jhost-state self) 3 (sj-required v "empty value")) self))
        ;; merge adds OTHER's joined parts, without its prefix/suffix, as one
        ;; element -- and nothing at all when other has no parts
        (cons "merge"
              (lambda (self other)
                (when (eq? other jolt-nil) (throw-jvm 'NullPointerException jolt-nil))
                (if (fx>? (sj-count other) 0) (sj-add! self (sj-body other)) self)))))
(register-class-statics! "java.lang.reflect.Modifier"
  (list (cons "PUBLIC" (->num 1)) (cons "PRIVATE" (->num 2)) (cons "PROTECTED" (->num 4))
        (cons "STATIC" (->num 8)) (cons "FINAL" (->num 16)) (cons "SYNCHRONIZED" (->num 32))
        (cons "VOLATILE" (->num 64)) (cons "TRANSIENT" (->num 128)) (cons "NATIVE" (->num 256))
        (cons "INTERFACE" (->num 512)) (cons "ABSTRACT" (->num 1024)) (cons "STRICT" (->num 2048))
        (cons "isPublic" (lambda (m) (mod-bit? m 1)))
        (cons "isPrivate" (lambda (m) (mod-bit? m 2)))
        (cons "isProtected" (lambda (m) (mod-bit? m 4)))
        (cons "isStatic" (lambda (m) (mod-bit? m 8)))
        (cons "isFinal" (lambda (m) (mod-bit? m 16)))
        (cons "isSynchronized" (lambda (m) (mod-bit? m 32)))
        (cons "isVolatile" (lambda (m) (mod-bit? m 64)))
        (cons "isTransient" (lambda (m) (mod-bit? m 128)))
        (cons "isNative" (lambda (m) (mod-bit? m 256)))
        (cons "isInterface" (lambda (m) (mod-bit? m 512)))
        (cons "isAbstract" (lambda (m) (mod-bit? m 1024)))
        (cons "isStrict" (lambda (m) (mod-bit? m 2048)))
        ;; Modifier.toString lists the set bits in the JLS's canonical order.
        (cons "toString" jmod-string)))
(register-host-methods! "arrays-aslist" arrays-aslist-methods)
(register-jutil-coll! "arrays-aslist" 'ralist al->list)

(let ((arrays-extra-statics
       (list
         (cons "compare" arrays-compare)
         (cons "compareUnsigned" arrays-compare-unsigned)
         (cons "mismatch" arrays-mismatch)
         (cons "toString" arrays-to-string)
         (cons "deepToString" arrays-deep-to-string)
         (cons "binarySearch" arrays-binary-search-static)
         (cons "asList" arrays-as-list))))
  (register-class-statics! "Arrays" arrays-extra-statics)
  (register-class-statics! "java.util.Arrays" arrays-extra-statics))


(for-each
  (lambda (nm)
    (register-class-ctor! nm
      (lambda args
        (if (pair? args)
            (make-splittable-random (sr-long-arg (car args)) sr-golden)
            ;; the JDK seeds a no-arg instance from a shared generator; jolt-random
            ;; is seeded per process and per thread, which serves the same purpose
            (let ((s (jolt-random #x10000000000000000)))
              (make-splittable-random (sr-mix64 s) (sr-mix-gamma (sr-u64 (+ s sr-golden)))))))))
  '("SplittableRandom" "java.util.SplittableRandom"))
(register-host-methods! "splittable-random"
  (list
    (cons "split" (lambda (self)
                    (let* ((st (jhost-state self))
                           (seed (sr-next-long st)))
                      (make-splittable-random seed (sr-mix-gamma (sr-next-seed! st))))))
    (cons "nextLong" (lambda (self . a)
                       (let ((st (jhost-state self)))
                         (cond
                           ((null? a) (sr-next-long st))
                           ((null? (cdr a))
                            (let ((b (sr-long-arg (car a))))
                              (sr-check-bound b)
                              (sr-bounded-long st 0 b)))
                           (else
                            (let ((o (sr-long-arg (car a))) (b (sr-long-arg (cadr a))))
                              (sr-check-range o b)
                              (sr-bounded-long st o b)))))))
    (cons "nextInt" (lambda (self . a)
                      (let ((st (jhost-state self)))
                        (cond
                          ((null? a) (sr-next-int st))
                          ((null? (cdr a))
                           (let ((b (sr-int-arg (car a))))
                             (sr-check-bound b)
                             (sr-bounded-int st 0 b)))
                          (else
                           (let ((o (sr-int-arg (car a))) (b (sr-int-arg (cadr a))))
                             (sr-check-range o b)
                             (sr-bounded-int st o b)))))))
    (cons "nextDouble" (lambda (self . a)
                         (let ((st (jhost-state self)))
                           (cond
                             ((null? a) (sr-next-double st))
                             ((null? (cdr a))
                              (let ((b (inexact (car a))))
                                (unless (and (> b 0.0) (< b +inf.0))
                                  (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
                                (let ((r (* (sr-next-double st) b)))
                                  (if (>= r b) (sr-next-down b) r))))
                             (else
                              ;; RandomSupport.checkRange + boundedNextDouble: both
                              ;; ends finite, and a span that overflows to Infinity
                              ;; is drawn at half scale and doubled back
                              (let ((o (inexact (car a))) (b (inexact (cadr a))))
                                (unless (and (finite? o) (finite? b) (< o b))
                                  (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
                                (let* ((d (sr-next-double st))
                                       (r (if (< (- b o) +inf.0)
                                              (+ (* d (- b o)) o)
                                              (let ((ho (* 0.5 o)))
                                                (* (+ (* d (- (* 0.5 b) ho)) ho) 2.0)))))
                                  (if (>= r b) (sr-next-down b) r))))))))
    (cons "nextBoolean" (lambda (self) (< (sr-next-int (jhost-state self)) 0)))))
(register-class-statics! "java.util.concurrent.ThreadLocalRandom"
  (list (cons "current" (lambda () tlr-instance))))
(register-host-methods! "thread-local-random"
  (list
    (cons "nextInt" (lambda (self . a) (apply tlr-next-int a)))
    (cons "nextLong" (lambda (self . a) (apply tlr-next-long a)))
    (cons "nextDouble" (lambda (self . a) (apply tlr-next-double a)))
    (cons "nextBoolean" (lambda (self) (< (sr-next-int (tlr-st)) 0)))
    (cons "nextFloat"
          (lambda (self . a)
            (let ((st (tlr-st)))
              (make-jfloat
                (cond
                  ((null? a) (tlr-next-float st))
                  ((null? (cdr a))
                   (let ((b (flsingle (inexact (jfloat-unbox (car a))))))
                     (unless (and (> b 0.0) (< b +inf.0))
                       (throw-jvm 'IllegalArgumentException "bound must be finite and positive"))
                     (let ((r (flsingle (* (tlr-next-float st) b))))
                       (if (>= r b) (tlr-float-next-down b) r))))
                  (else
                   (let ((o (flsingle (inexact (jfloat-unbox (car a)))))
                         (b (flsingle (inexact (jfloat-unbox (cadr a))))))
                     (unless (and (finite? o) (finite? b) (< o b))
                       (throw-jvm 'IllegalArgumentException "bound must be greater than origin"))
                     (let ((r (flsingle (+ (flsingle (* (tlr-next-float st) (flsingle (- b o)))) o))))
                       (if (>= r b) (tlr-float-next-down b) r)))))))))
    (cons "nextGaussian"
          (lambda (self . a)
            (let ((g (tlr-next-gaussian (tlr-st))))
              (if (null? a)
                  g
                  (let ((mean (inexact (jfloat-unbox (car a)))) (sd (inexact (jfloat-unbox (cadr a)))))
                    (when (< sd 0.0)
                      (throw-jvm 'IllegalArgumentException "standard deviation must be non-negative"))
                    (+ mean (* sd g)))))))
    (cons "nextBytes"
          (lambda (self ba)
            (let ((n (ja-len ba)) (st (tlr-st)))
              (let loop ((i 0))
                (when (fx<? i n)
                  (let inner ((rnd (sr-next-int st)) (k (min (fx- n i) 4)) (i i))
                    (if (fx=? k 0) (loop i)
                        (begin (ja-set! ba i (na-byte-of (bitwise-and rnd #xff)))
                               (inner (bitwise-arithmetic-shift-right rnd 8) (fx- k 1) (fx+ i 1)))))))
              jolt-nil)))
    (cons "ints" (lambda (self . a) (tlr-stream 'int (lambda (r) (apply tlr-next-int r)) a)))
    (cons "longs" (lambda (self . a) (tlr-stream 'long (lambda (r) (apply tlr-next-long r)) a)))
    (cons "doubles" (lambda (self . a) (tlr-stream 'double (lambda (r) (apply tlr-next-double r)) a)))
    (cons "setSeed" (lambda (self seed) (throw-jvm 'UnsupportedOperationException jolt-nil)))))
