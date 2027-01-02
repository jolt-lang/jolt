;; records-gambit.ss — GENERATED from host/chez/{records,records-coll,
;; protocols,records-dispatch}.ss by host/gambit/gen-records.ss (make
;; gambitgen). Do not edit; regenerate when any of the four changes. The
;; define-jrec-family transformer is expansion-phase-hostile on Gambit;
;; its uses are pre-expanded here.

(define-syntax jrec-prim-coerce
  (syntax-rules ()
    ((_ kind v)
     (let ((k kind))
       (cond
         ((not k) v)
         ((eq? k #t) (jolt-rec-dbl v))
         ((eq? k 'long) (if (fixnum? v) v (jolt->fx v)))
         (else (k v)))))))

(define-syntax jrec-prim-fits?
  (syntax-rules ()
    ((_ kind v)
     (let ((k kind))
       (cond
         ((not k) #t)
         ((eq? k #t) (flonum? v))
         ((eq? k 'long) (fixnum? v))
         (else #f))))))

(define-syntax jrec-flag-coerce
  (syntax-rules ()
    ((_ flags i v)
     (let ((fs flags))
       (jrec-prim-coerce
         (and fs (fx< i (vector-length fs)) (vector-ref fs i))
         v)))))

(define-record-type (jrdesc make-jrdesc-rec jrdesc?)
  (fields tag fkeys index (mutable ptable))
  (nongenerative chez-jrdesc-v3))

(define (make-jrdesc tag fkey-list)
  (let ((index (make-eq-hashtable)))
    (let loop ((ks fkey-list) (i 0))
      (unless (null? ks)
        (hashtable-set! index (car ks) i)
        (loop (cdr ks) (+ i 1))))
    (make-jrdesc-rec tag (list->vector fkey-list) index #f)))

(define (jrdesc-nfields d) (vector-length (jrdesc-fkeys d)))

;; (define-syntax define-jrec-family ...) — pre-expanded below

;; expansion of (define-jrec-family 8 32)
(define-record-type (jrec1 make-jrec1 jrec1?)
  (parent jrec)
  (fields (mutable f0))
  (nongenerative chez-jrec1v3))

(define-record-type (jrec2 make-jrec2 jrec2?)
  (parent jrec)
  (fields (mutable f0) (mutable f1))
  (nongenerative chez-jrec2v3))

(define-record-type (jrec3 make-jrec3 jrec3?)
  (parent jrec)
  (fields (mutable f0) (mutable f1) (mutable f2))
  (nongenerative chez-jrec3v3))

(define-record-type (jrec4 make-jrec4 jrec4?)
  (parent jrec)
  (fields (mutable f0) (mutable f1) (mutable f2) (mutable f3))
  (nongenerative chez-jrec4v3))

(define-record-type (jrec5 make-jrec5 jrec5?)
  (parent jrec)
  (fields (mutable f0) (mutable f1) (mutable f2) (mutable f3)
    (mutable f4))
  (nongenerative chez-jrec5v3))

(define-record-type (jrec6 make-jrec6 jrec6?)
  (parent jrec)
  (fields (mutable f0) (mutable f1) (mutable f2) (mutable f3)
    (mutable f4) (mutable f5))
  (nongenerative chez-jrec6v3))

(define-record-type (jrec7 make-jrec7 jrec7?)
  (parent jrec)
  (fields (mutable f0) (mutable f1) (mutable f2) (mutable f3)
    (mutable f4) (mutable f5) (mutable f6))
  (nongenerative chez-jrec7v3))

(define-record-type (jrec8 make-jrec8 jrec8?)
  (parent jrec)
  (fields (mutable f0) (mutable f1) (mutable f2) (mutable f3)
    (mutable f4) (mutable f5) (mutable f6) (mutable f7))
  (nongenerative chez-jrec8v3))

(define-record-type (jrec* make-jrec* jrec*?)
  (parent jrec)
  (fields (mutable vals))
  (nongenerative chez-jrecsp-v3))

(define jrec-inline-max 8)

(define (jrec-nfields r)
  (cond
    ((jrec1? r) 1)
    ((jrec2? r) 2)
    ((jrec3? r) 3)
    ((jrec4? r) 4)
    ((jrec5? r) 5)
    ((jrec6? r) 6)
    ((jrec7? r) 7)
    ((jrec8? r) 8)
    ((jrec*? r) (vector-length (jrec*-vals r)))
    (else 0)))

(define (jrec-field-ref r i)
  (case (jrdesc-nfields (jrec-desc r))
    ((1)
     (case i
       ((0) (jrec1-f0 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    ((2)
     (case i
       ((0) (jrec2-f0 r))
       ((1) (jrec2-f1 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    ((3)
     (case i
       ((0) (jrec3-f0 r))
       ((1) (jrec3-f1 r))
       ((2) (jrec3-f2 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    ((4)
     (case i
       ((0) (jrec4-f0 r))
       ((1) (jrec4-f1 r))
       ((2) (jrec4-f2 r))
       ((3) (jrec4-f3 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    ((5)
     (case i
       ((0) (jrec5-f0 r))
       ((1) (jrec5-f1 r))
       ((2) (jrec5-f2 r))
       ((3) (jrec5-f3 r))
       ((4) (jrec5-f4 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    ((6)
     (case i
       ((0) (jrec6-f0 r))
       ((1) (jrec6-f1 r))
       ((2) (jrec6-f2 r))
       ((3) (jrec6-f3 r))
       ((4) (jrec6-f4 r))
       ((5) (jrec6-f5 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    ((7)
     (case i
       ((0) (jrec7-f0 r))
       ((1) (jrec7-f1 r))
       ((2) (jrec7-f2 r))
       ((3) (jrec7-f3 r))
       ((4) (jrec7-f4 r))
       ((5) (jrec7-f5 r))
       ((6) (jrec7-f6 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    ((8)
     (case i
       ((0) (jrec8-f0 r))
       ((1) (jrec8-f1 r))
       ((2) (jrec8-f2 r))
       ((3) (jrec8-f3 r))
       ((4) (jrec8-f4 r))
       ((5) (jrec8-f5 r))
       ((6) (jrec8-f6 r))
       ((7) (jrec8-f7 r))
       (else (error 'jrec-field-ref "index out of range" i))))
    (else
     (if (jrec*? r)
         (vector-ref (jrec*-vals r) i)
         (error 'jrec-field-ref "not a fielded record" r)))))

(define (jrec-field-ref/u r i) (jrec-field-ref r i))

(define (jrec-field-set! r i v)
  (cond
    ((jrec1? r)
     (case i
       ((0) (jrec1-f0-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec2? r)
     (case i
       ((0) (jrec2-f0-set! r v))
       ((1) (jrec2-f1-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec3? r)
     (case i
       ((0) (jrec3-f0-set! r v))
       ((1) (jrec3-f1-set! r v))
       ((2) (jrec3-f2-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec4? r)
     (case i
       ((0) (jrec4-f0-set! r v))
       ((1) (jrec4-f1-set! r v))
       ((2) (jrec4-f2-set! r v))
       ((3) (jrec4-f3-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec5? r)
     (case i
       ((0) (jrec5-f0-set! r v))
       ((1) (jrec5-f1-set! r v))
       ((2) (jrec5-f2-set! r v))
       ((3) (jrec5-f3-set! r v))
       ((4) (jrec5-f4-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec6? r)
     (case i
       ((0) (jrec6-f0-set! r v))
       ((1) (jrec6-f1-set! r v))
       ((2) (jrec6-f2-set! r v))
       ((3) (jrec6-f3-set! r v))
       ((4) (jrec6-f4-set! r v))
       ((5) (jrec6-f5-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec7? r)
     (case i
       ((0) (jrec7-f0-set! r v))
       ((1) (jrec7-f1-set! r v))
       ((2) (jrec7-f2-set! r v))
       ((3) (jrec7-f3-set! r v))
       ((4) (jrec7-f4-set! r v))
       ((5) (jrec7-f5-set! r v))
       ((6) (jrec7-f6-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec8? r)
     (case i
       ((0) (jrec8-f0-set! r v))
       ((1) (jrec8-f1-set! r v))
       ((2) (jrec8-f2-set! r v))
       ((3) (jrec8-f3-set! r v))
       ((4) (jrec8-f4-set! r v))
       ((5) (jrec8-f5-set! r v))
       ((6) (jrec8-f6-set! r v))
       ((7) (jrec8-f7-set! r v))
       (else (error 'jrec-field-set! "index out of range" i))))
    ((jrec*? r) (vector-set! (jrec*-vals r) i v))
    (else (error 'jrec-field-set! "not a fielded record" r))))

(define (jrec-field-at r i k)
  (cond
    ((jrec1? r)
     (case i ((0) (jrec1-f0 r)) (else (jolt-get r k))))
    ((jrec2? r)
     (case i
       ((0) (jrec2-f0 r))
       ((1) (jrec2-f1 r))
       (else (jolt-get r k))))
    ((jrec3? r)
     (case i
       ((0) (jrec3-f0 r))
       ((1) (jrec3-f1 r))
       ((2) (jrec3-f2 r))
       (else (jolt-get r k))))
    ((jrec4? r)
     (case i
       ((0) (jrec4-f0 r))
       ((1) (jrec4-f1 r))
       ((2) (jrec4-f2 r))
       ((3) (jrec4-f3 r))
       (else (jolt-get r k))))
    ((jrec5? r)
     (case i
       ((0) (jrec5-f0 r))
       ((1) (jrec5-f1 r))
       ((2) (jrec5-f2 r))
       ((3) (jrec5-f3 r))
       ((4) (jrec5-f4 r))
       (else (jolt-get r k))))
    ((jrec6? r)
     (case i
       ((0) (jrec6-f0 r))
       ((1) (jrec6-f1 r))
       ((2) (jrec6-f2 r))
       ((3) (jrec6-f3 r))
       ((4) (jrec6-f4 r))
       ((5) (jrec6-f5 r))
       (else (jolt-get r k))))
    ((jrec7? r)
     (case i
       ((0) (jrec7-f0 r))
       ((1) (jrec7-f1 r))
       ((2) (jrec7-f2 r))
       ((3) (jrec7-f3 r))
       ((4) (jrec7-f4 r))
       ((5) (jrec7-f5 r))
       ((6) (jrec7-f6 r))
       (else (jolt-get r k))))
    ((jrec8? r)
     (case i
       ((0) (jrec8-f0 r))
       ((1) (jrec8-f1 r))
       ((2) (jrec8-f2 r))
       ((3) (jrec8-f3 r))
       ((4) (jrec8-f4 r))
       ((5) (jrec8-f5 r))
       ((6) (jrec8-f6 r))
       ((7) (jrec8-f7 r))
       (else (jolt-get r k))))
    ((jrec*? r)
     (if (fx< i (vector-length (jrec*-vals r)))
         (vector-ref (jrec*-vals r) i)
         (jolt-get r k)))
    (else (jolt-get r k))))

(define jrec-ctor-vec
  (vector make-jrec0 make-jrec1 make-jrec2 make-jrec3
    make-jrec4 make-jrec5 make-jrec6 make-jrec7 make-jrec8))

(define (make-jrec-from-existing src ov ov-val ext)
  (let ((desc (jrec-desc src)) (meta (jrec-meta src)))
    (case (jrdesc-nfields desc)
      ((0) (make-jrec0 desc ext 0 meta))
      ((1)
       (make-jrec1 desc ext 0 meta
         (if (eq? ov 0) ov-val (jrec1-f0 src))))
      ((2)
       (make-jrec2 desc ext 0 meta
         (if (eq? ov 0) ov-val (jrec2-f0 src))
         (if (eq? ov 1) ov-val (jrec2-f1 src))))
      ((3)
       (make-jrec3 desc ext 0 meta (if (eq? ov 0) ov-val (jrec3-f0 src))
         (if (eq? ov 1) ov-val (jrec3-f1 src))
         (if (eq? ov 2) ov-val (jrec3-f2 src))))
      ((4)
       (make-jrec4 desc ext 0 meta (if (eq? ov 0) ov-val (jrec4-f0 src))
         (if (eq? ov 1) ov-val (jrec4-f1 src))
         (if (eq? ov 2) ov-val (jrec4-f2 src))
         (if (eq? ov 3) ov-val (jrec4-f3 src))))
      ((5)
       (make-jrec5 desc ext 0 meta (if (eq? ov 0) ov-val (jrec5-f0 src))
         (if (eq? ov 1) ov-val (jrec5-f1 src))
         (if (eq? ov 2) ov-val (jrec5-f2 src))
         (if (eq? ov 3) ov-val (jrec5-f3 src))
         (if (eq? ov 4) ov-val (jrec5-f4 src))))
      ((6)
       (make-jrec6 desc ext 0 meta (if (eq? ov 0) ov-val (jrec6-f0 src))
         (if (eq? ov 1) ov-val (jrec6-f1 src))
         (if (eq? ov 2) ov-val (jrec6-f2 src))
         (if (eq? ov 3) ov-val (jrec6-f3 src))
         (if (eq? ov 4) ov-val (jrec6-f4 src))
         (if (eq? ov 5) ov-val (jrec6-f5 src))))
      ((7)
       (make-jrec7 desc ext 0 meta (if (eq? ov 0) ov-val (jrec7-f0 src))
         (if (eq? ov 1) ov-val (jrec7-f1 src))
         (if (eq? ov 2) ov-val (jrec7-f2 src))
         (if (eq? ov 3) ov-val (jrec7-f3 src))
         (if (eq? ov 4) ov-val (jrec7-f4 src))
         (if (eq? ov 5) ov-val (jrec7-f5 src))
         (if (eq? ov 6) ov-val (jrec7-f6 src))))
      ((8)
       (make-jrec8 desc ext 0 meta (if (eq? ov 0) ov-val (jrec8-f0 src))
         (if (eq? ov 1) ov-val (jrec8-f1 src))
         (if (eq? ov 2) ov-val (jrec8-f2 src))
         (if (eq? ov 3) ov-val (jrec8-f3 src))
         (if (eq? ov 4) ov-val (jrec8-f4 src))
         (if (eq? ov 5) ov-val (jrec8-f5 src))
         (if (eq? ov 6) ov-val (jrec8-f6 src))
         (if (eq? ov 7) ov-val (jrec8-f7 src))))
      (else
       (let ((nv (jrec-vec-copy (jrec*-vals src))))
         (when ov (vector-set! nv ov ov-val))
         (make-jrec* desc ext 0 meta nv))))))

(define (jrec-copy src)
  (let ((desc (jrec-desc src)))
    (case (jrdesc-nfields desc)
      ((0)
       (make-jrec0
         desc
         (jrec-ext src)
         (jrec-hasheq src)
         (jrec-meta src)))
      ((1)
       (make-jrec1 desc (jrec-ext src) (jrec-hasheq src)
         (jrec-meta src) (jrec1-f0 src)))
      ((2)
       (make-jrec2 desc (jrec-ext src) (jrec-hasheq src)
         (jrec-meta src) (jrec2-f0 src) (jrec2-f1 src)))
      ((3)
       (make-jrec3 desc (jrec-ext src) (jrec-hasheq src)
         (jrec-meta src) (jrec3-f0 src) (jrec3-f1 src)
         (jrec3-f2 src)))
      ((4)
       (make-jrec4 desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)
         (jrec4-f0 src) (jrec4-f1 src) (jrec4-f2 src)
         (jrec4-f3 src)))
      ((5)
       (make-jrec5 desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)
         (jrec5-f0 src) (jrec5-f1 src) (jrec5-f2 src) (jrec5-f3 src)
         (jrec5-f4 src)))
      ((6)
       (make-jrec6 desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)
         (jrec6-f0 src) (jrec6-f1 src) (jrec6-f2 src) (jrec6-f3 src)
         (jrec6-f4 src) (jrec6-f5 src)))
      ((7)
       (make-jrec7 desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)
         (jrec7-f0 src) (jrec7-f1 src) (jrec7-f2 src) (jrec7-f3 src)
         (jrec7-f4 src) (jrec7-f5 src) (jrec7-f6 src)))
      ((8)
       (make-jrec8 desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)
         (jrec8-f0 src) (jrec8-f1 src) (jrec8-f2 src) (jrec8-f3 src)
         (jrec8-f4 src) (jrec8-f5 src) (jrec8-f6 src)
         (jrec8-f7 src)))
      (else
       (make-jrec* desc (jrec-ext src) (jrec-hasheq src)
         (jrec-meta src) (jrec*-vals src))))))

(define (make-jrec-wide desc vals ext)
  (let ((n (vector-length vals)))
    (make-jrec* desc ext 0 jolt-nil vals)))

(define (jrec-wide-ctor n desc co slow) (case n (else #f)))

(define (make-jrec desc vals ext)
  (let ((n (vector-length vals)))
    (if (fx<= n 8)
        (apply (vector-ref jrec-ctor-vec n) desc ext 0 jolt-nil
          (vector->list vals))
        (make-jrec-wide desc vals ext))))

(define jrec-fast-type-probe
  (make-jrec 'fast-type-probe (vector) jolt-nil))

(define (jrec-tag r) (jrdesc-tag (jrec-desc r)))

(define (jrec-pic-desc x) (and (jrec? x) (jrec-desc x)))

(define rec-tbl-mu (make-mutex))

(define chez-record-type-tbl
  (make-hashtable string-hash string=?))

(define (jrec-record?-uncached x)
  (and (jrec? x)
       (hashtable-ref chez-record-type-tbl (jrec-rtag x) #f)
       #t))

(define (jrec-record? x)
  (and (jrec? x) (vector-ref (jrdesc-ifc-of x) 3)))

(define chez-deftype-tag-set
  (make-hashtable string-hash string=?))

(define chez-simple-name-tag
  (make-hashtable string-hash string=?))

(define (chez-deftype-simple->tag nm)
  (hashtable-ref chez-simple-name-tag nm #f))

(define chez-tag-desc (make-hashtable string-hash string=?))

(define retired-tag-marker "$jolt-retired$")

(define retired-desc-box (box #f))

(define retired-tag-next 0)

(define (jrdesc-rtag d)
  (let ((t (unbox retired-desc-box)))
    (or (and t (hashtable-ref t d #f)) (jrdesc-tag d))))

(define (jrdesc-retired? d)
  (let ((t (unbox retired-desc-box)))
    (and t (hashtable-ref t d #f) #t)))

(define (jrec-rtag r) (jrdesc-rtag (jrec-desc r)))

(define (jrec-retired? r)
  (and (jrec? r) (jrdesc-retired? (jrec-desc r))))

(define (retire-desc! d)
  (let ((rtag (string-append
                (jrdesc-tag d)
                retired-tag-marker
                (number->string retired-tag-next))))
    (set! retired-tag-next (fx+ retired-tag-next 1))
    (let ((t (if (unbox retired-desc-box)
                 (hashtable-copy (unbox retired-desc-box) #t)
                 (make-weak-eq-hashtable))))
      (hashtable-set! t d rtag)
      (set-box! retired-desc-box t))
    rtag))

(define (retired-descs)
  (let ((t (unbox retired-desc-box)))
    (if t
        (let-values (((ks vs) (hashtable-entries t)))
          (let loop ((i 0) (acc '()))
            (if (fx=? i (vector-length ks))
                acc
                (loop
                  (fx+ i 1)
                  (cons (cons (vector-ref ks i) (vector-ref vs i)) acc)))))
        '())))

(define (jrec-collection? x)
  (and (jrec? x)
       (or (jrec-record? x)
           (jrec-type-isa? x "clojure.lang.IPersistentCollection"))
       #t))

(define (jrec-maplike? x)
  (and (jrec? x)
       (or (jrec-record? x)
           (jrec-type-isa? x "clojure.lang.IPersistentMap"))
       #t))

(define jolt-deftype-kw (keyword "jolt" "deftype"))

(define jrec-absent (list 'jrec-absent))

(define chez-record-shapes-tbl
  (make-hashtable string-hash string=?))

(define chez-redefined-type-tbl
  (make-hashtable string-hash string=?))

(define chez-protocol-methods-tbl
  (make-hashtable string-hash string=?))

(define chez-record-prim-tbl
  (make-hashtable string-hash string=?))

(define (chez-field-prim-kind t)
  (and (string? t)
       (cond
         ((string=? t "double") #t)
         ((string=? t "long") 'long)
         ((assoc t jolt-field-casts) => cdr)
         (else #f))))

(define (field-number v)
  (if (or (char? v) (jsurr? v)) (jolt-num-cast-throw v) v))

(define (jolt-rec-int v) (jolt-int-cast (field-number v)))

(define (jolt-rec-short v)
  (jolt-short-cast (field-number v)))

(define (jolt-rec-byte v) (jolt-byte-cast (field-number v)))

(define (jolt-rec-float v) (jolt-float (field-number v)))

(define (jolt-rec-char v)
  (if (jolt-char-pred? v)
      v
      (jolt-cast-throw
        v
        "java.lang.Character"
        (jolt-null-invoke "java.lang.Character.charValue()" "x"))))

(define (jolt-rec-boolean v)
  (if (boolean? v)
      v
      (jolt-cast-throw
        v
        "java.lang.Boolean"
        (jolt-null-invoke "java.lang.Boolean.booleanValue()" "x"))))

(define jolt-field-casts
  (list (cons "int" jolt-rec-int) (cons "short" jolt-rec-short)
    (cons "byte" jolt-rec-byte) (cons "float" jolt-rec-float)
    (cons "char" jolt-rec-char)
    (cons "boolean" jolt-rec-boolean)))

(define chez-type-fields-tbl
  (make-hashtable string-hash string=?))

(define (chez-type-fields cls)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-ref chez-type-fields-tbl cls '())))

(define (chez-type-field cls nm)
  (let ((es (chez-type-fields cls)))
    (or (assoc nm es)
        (and (pair? es)
             (let ((m (class-munge-name nm)))
               (find
                 (lambda (e) (string=? (class-munge-name (car e)) m))
                 es))))))

(define (chez-prim-tag? t)
  (and (string? t)
       (member
         t
         '("double" "long" "float" "int" "short" "byte" "char"
            "boolean"))
       #t))

(define chez-prim-field-names-tbl
  (make-hashtable string-hash string=?))

(define (chez-prim-field-name-prims nm)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-ref chez-prim-field-names-tbl nm '())))

(define (chez-field-read cls member)
  (let* ((dash? (and (fx>? (string-length member) 1)
                     (char=? (string-ref member 0) #\-)))
         (nm (if dash?
                 (substring member 1 (string-length member))
                 member))
         (e (chez-type-field cls nm)))
    (and e (or dash? (not (caddr e))) e)))

(define (chez-final-field? cls nm)
  (let ((e (chez-type-field cls nm))) (and e (cadddr e))))

(define (jolt-rec-dbl a) (if (flonum? a) a (jolt->fl a)))

(define chez-record-fields-tbl
  (make-hashtable string-hash string=?))

(define chez-record-field-kw-tbl (make-eq-hashtable))

(define (chez-record-field-kws-add! fks)
  (for-each
    (lambda (kw)
      (hashtable-set! chez-record-field-kw-tbl kw #t))
    fks))

(define (chez-record-field-kw? kw)
  (jolt-with-mutex
    rec-tbl-mu
    (and (hashtable-ref chez-record-field-kw-tbl kw #f) #t)))

(define chez-infer-map-mu (make-mutex))

(define chez-infer-registry-gen 0)

(define chez-record-shapes-memo #f)

(define chez-protocol-methods-memo #f)

(define (chez-infer-registry-bump!)
  (jolt-with-mutex
    chez-infer-map-mu
    (set! chez-infer-registry-gen
      (fx+ chez-infer-registry-gen 1))
    (set! chez-record-shapes-memo #f)
    (set! chez-protocol-methods-memo #f)))

(define (declare-type-fields! type-tag field-kws field-tags
         field-muts methods)
  (let ((fields (map (lambda (k t m)
                       (let ((nm (keyword-t-name k)))
                         (list
                           nm
                           (and (chez-prim-tag? t) t)
                           (and (member nm methods) #t)
                           (not (jolt-truthy? m)))))
                     field-kws
                     field-tags
                     field-muts)))
    (jolt-with-mutex
      rec-tbl-mu
      (hashtable-set! chez-type-fields-tbl type-tag fields)
      (for-each
        (lambda (e)
          (when (cadr e)
            (let ((seen (hashtable-ref
                          chez-prim-field-names-tbl
                          (car e)
                          '())))
              (unless (member (cadr e) seen)
                (hashtable-set!
                  chez-prim-field-names-tbl
                  (car e)
                  (cons (cadr e) seen))))))
        fields))))

(define (register-record-shape! ctor-key field-kws
         field-tags type-tag)
  (jolt-with-mutex rec-tbl-mu
    (hashtable-set!
      chez-record-shapes-tbl
      ctor-key
      (vector field-kws field-tags type-tag))
    (hashtable-set! chez-record-fields-tbl type-tag field-kws)
    (hashtable-set!
      chez-record-prim-tbl
      type-tag
      (list->vector (map chez-field-prim-kind field-tags)))
    (when (hashtable-ref chez-record-type-tbl type-tag #f)
      (chez-record-field-kws-add! field-kws)))
  (chez-infer-registry-bump!))

(define (chez-shape-simple-name s)
  (let loop ((i (- (string-length s) 1)))
    (cond
      ((< i 0) s)
      ((or (char=? (string-ref s i) #\.)
           (char=? (string-ref s i) #\/))
       (substring s (+ i 1) (string-length s)))
      (else (loop (- i 1))))))

(define (chez-ctor-key-of-tag tag)
  (let* ((simple (chez-shape-simple-name tag))
         (i (fx- (string-length tag) (string-length simple) 1)))
    (and (fx>? i 0)
         (string-append (substring tag 0 i) "/->" simple))))

(define (chez-find-ctor-key name ns)
  (define (known k)
    (and k (hashtable-ref chez-record-shapes-tbl k #f) k))
  (or (known
        (chez-ctor-key-of-tag
          (or (deftype-tag-of-name name)
              (ns-class-name ns name)
              name)))
      (known (string-append ns "/->" name))))

(define (chez-resolve-field-tag tag owner-ns)
  (cond
    ((or (not tag) (jolt-nil-t? tag)) jolt-nil)
    ((string=? tag "num") "num")
    ((chez-prim-tag? tag) tag)
    ((or (string=? tag "String")
         (string=? tag "java.lang.String"))
     "str")
    ((or (string=? tag "Keyword")
         (string=? tag "clojure.lang.Keyword"))
     "kw")
    (else (or (chez-find-ctor-key tag owner-ns) jolt-nil))))

(define (chez-ctor-key-ns k)
  (let loop ((i 0))
    (cond
      ((>= i (string-length k)) k)
      ((char=? (string-ref k i) #\/) (substring k 0 i))
      (else (loop (+ i 1))))))

(define chez-record-shapes-exclude-ns
  (sa-make-process-parameter
    #f
    "a build takes over the process, and its emit workers read it"))

(define (chez-record-shapes-map-build)
  (let ((kw-fields (keyword #f "fields"))
        (kw-tags (keyword #f "tags"))
        (kw-type (keyword #f "type"))
        (kw-record (keyword #f "record"))
        (kw-lazy (keyword #f "lazy"))
        (excl (chez-record-shapes-exclude-ns))
        (out (jolt-hash-map)))
    (let-values (((ks vs)
                  (jolt-with-mutex
                    rec-tbl-mu
                    (let-values (((a b)
                                  (hashtable-entries
                                    chez-record-shapes-tbl)))
                      (values a b)))))
      (vector-for-each
        (lambda (k v)
          (let* ((fields (vector-ref v 0))
                 (tags (vector-ref v 1))
                 (type-tag (vector-ref v 2))
                 (owner-ns (chez-ctor-key-ns k))
                 (rtags (map (lambda (t)
                               (chez-resolve-field-tag t owner-ns))
                             tags)))
            (unless (hashtable-ref chez-redefined-type-tbl type-tag #f)
              (set! out
                (jolt-assoc
                  out
                  k
                  (let* ((m (jolt-hash-map kw-fields (apply jolt-vector fields) kw-tags
                              (apply jolt-vector rtags) kw-type type-tag))
                         (m (if (hashtable-ref
                                  chez-record-type-tbl
                                  type-tag
                                  #f)
                                (jolt-assoc m kw-record #t)
                                m)))
                    (if (and excl (hashtable-ref excl owner-ns #f))
                        (jolt-assoc m kw-lazy #t)
                        m)))))))
        ks
        vs))
    out))

(define (chez-protocol-methods-map-build)
  (let ((out (jolt-hash-map)))
    (let-values (((ks vs)
                  (jolt-with-mutex
                    rec-tbl-mu
                    (let-values (((a b)
                                  (hashtable-entries
                                    chez-protocol-methods-tbl)))
                      (values a b)))))
      (vector-for-each
        (lambda (k v)
          (set! out (jolt-assoc out k (jolt-vector (car v) (cdr v)))))
        ks
        vs))
    out))

(define (chez-record-shapes-map)
  (if (chez-record-shapes-exclude-ns)
      (chez-record-shapes-map-build)
      (let ((gen chez-infer-registry-gen))
        (let ((memo chez-record-shapes-memo))
          (if (and memo (fx=? (car memo) gen))
              (cdr memo)
              (let ((m (chez-record-shapes-map-build)))
                (jolt-with-mutex
                  chez-infer-map-mu
                  (when (fx=? chez-infer-registry-gen gen)
                    (set! chez-record-shapes-memo (cons gen m))))
                m))))))

(define (chez-protocol-methods-map)
  (let ((gen chez-infer-registry-gen))
    (let ((memo chez-protocol-methods-memo))
      (if (and memo (fx=? (car memo) gen))
          (cdr memo)
          (let ((m (chez-protocol-methods-map-build)))
            (jolt-with-mutex
              chez-infer-map-mu
              (when (fx=? chez-infer-registry-gen gen)
                (set! chez-protocol-methods-memo (cons gen m))))
            m)))))

(define (jrec-fkey-scan fk k)
  (let ((n (vector-length fk)))
    (let loop ((i 0))
      (cond
        ((fx=? i n) #f)
        ((eq? (vector-ref fk i) k) i)
        (else (loop (fx+ i 1)))))))

(define (jrec-field-index r k)
  (let* ((d (jrec-desc r)) (fk (jrdesc-fkeys d)))
    (if (fx<=? (vector-length fk) 8)
        (jrec-fkey-scan fk k)
        (hashtable-ref (jrdesc-index d) k #f))))

(define (jrec-member-field r k)
  (if (jrec-field-index r k)
      k
      (let ((m (class-munge-name (keyword-t-name k)))
            (fkeys (jrdesc-fkeys (jrec-desc r))))
        (let loop ((i 0))
          (cond
            ((fx=? i (vector-length fkeys)) #f)
            ((string=?
               (class-munge-name (keyword-t-name (vector-ref fkeys i)))
               m)
             (vector-ref fkeys i))
            (else (loop (fx+ i 1))))))))

(define (jrec-vec-copy v)
  (let* ((n (vector-length v)) (out (make-vector n)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! out i (vector-ref v i))
        (loop (+ i 1))))
    out))

(define (jrec-ext-pairs ext)
  (let loop ((s (jolt-seq ext)) (acc '()))
    (if (jolt-nil? s)
        (reverse acc)
        (let ((e (seq-first s)))
          (loop
            (seq-step s)
            (cons (cons (jolt-nth e 0) (jolt-nth e 1)) acc))))))

(define (jrec-entry-pairs r)
  (let ((fkeys (jrdesc-fkeys (jrec-desc r)))
        (ext (jrec-ext r)))
    (let loop ((i (fx- (jrec-nfields r) 1))
               (acc (if (jolt-nil? ext) '() (jrec-ext-pairs ext))))
      (if (fx<? i 0)
          acc
          (loop
            (fx- i 1)
            (cons
              (cons (vector-ref fkeys i) (jrec-field-ref r i))
              acc))))))

(define (jrec-lookup r k d)
  (if (eq? k jolt-deftype-kw)
      (jrec-tag r)
      (let ((i (jrec-field-index r k)))
        (if i
            (jrec-field-ref r i)
            (let ((ext (jrec-ext r)))
              (if (jolt-nil? ext)
                  d
                  (let ((v (jolt-get ext k jrec-absent)))
                    (if (eq? v jrec-absent) d v))))))))

(define (jrec-has? r k)
  (and (not (eq? k jolt-deftype-kw))
       (or (and (jrec-field-index r k) #t)
           (let ((ext (jrec-ext r)))
             (and (not (jolt-nil? ext))
                  (not (eq? jrec-absent (jolt-get ext k jrec-absent))))))))

(define (jrec-call-valat va coll k d)
  (let ((m3 (car va)) (m2 (cdr va)))
    (if (and m2 (jolt-nil? d))
        (jolt-invoke m2 coll k)
        (if m3 (jolt-invoke m3 coll k d) (jolt-invoke m2 coll k)))))

(define-syntax jrdesc-ifc/i
  (syntax-rules ()
    ((_ x0)
     (let* ((x x0) (l jrdesc-ifc-last))
       (if (and (eq? (car l) (jrec-desc x))
                (fx=?
                  (vector-ref (cdr l) 0)
                  (fx+ jch-graph-epoch jolt-proto-epoch)))
           (cdr l)
           (jrdesc-ifc-of x))))))

(define jrec-ref-rec-desc #f)

(define (jrec-ref coll k d)
  (let ((desc (jrec-desc coll)))
    (if (or (eq? desc jrec-ref-rec-desc)
            (let ((ifc (jrdesc-ifc/i coll)))
              (if (vector-ref ifc 3)
                  (begin (set! jrec-ref-rec-desc desc) #t)
                  (vector-ref ifc 17))))
        (if (eq? k jolt-deftype-kw)
            (jrec-tag coll)
            (let ((i (jrec-field-index coll k)))
              (if i (jrec-field-ref coll i) (jrec-ref-slow coll k d))))
        (jrec-ref-slow coll k d))))

(define (jrec-ref-slow coll k d)
  (let* ((ext (jrec-ext coll))
         (v (if (jolt-nil? ext)
                jrec-absent
                (jolt-get ext k jrec-absent))))
    (if (eq? v jrec-absent)
        (let ((lookup (vector-ref (jrdesc-ifc/i coll) 6)))
          (cond
            ((not lookup) d)
            ((pair? lookup) (jrec-call-valat lookup coll k d))
            (else (lookup coll k d))))
        v)))

(define (jrec-field r k) (jrec-lookup r k jolt-nil))

(def-var! "clojure.core" "__deftype-field" jrec-field)

(define (no-field-to-set inst k)
  (if (jolt-nil? inst)
      (throw-jvm
        'NullPointerException
        "Cannot invoke \"Object.getClass()\" because \"target\" is null")
      (throw-jvm
        'IllegalArgumentException
        (string-append
          "No matching field found: "
          (class-munge-name
            (if (keyword-t? k) (keyword-t-name k) (jolt-final-str k)))
          " for class "
          (jolt-class-label inst)))))

(define (jolt-set-field! inst k v)
  (if (jrec? inst)
      (let ((i (let ((k2 (and (keyword-t? k)
                              (jrec-member-field inst k))))
                 (and k2 (jrec-field-index inst k2)))))
        (when (and i
                   (chez-final-field? (jrec-rtag inst) (keyword-t-name k)))
          (throw-jvm
            'IllegalAccessException
            (string-append "Can not set final "
              (or (cadr
                    (chez-type-field (jrec-rtag inst) (keyword-t-name k)))
                  "java.lang.Object")
              " field " (jolt-class-label inst) "."
              (class-munge-name (keyword-t-name k)) " to "
              (if (jolt-nil? v) "null value" (jolt-class-label v)))))
        (if i
            (let ((v2 (jrec-flag-coerce
                        (vector-ref (jrdesc-ifc-of inst) 15)
                        i
                        v)))
              (jrec-field-set! inst i v2)
              v2)
            (no-field-to-set inst k)))
      (if (let ((kn (cond
                      ((string? k) k)
                      ((keyword-t? k) (keyword-t-name k))
                      (else #f))))
            (and kn (string=? kn "__methodImplCache")))
          v
          (no-field-to-set inst k))))

(define (jolt-set-own-field! site inst k v)
  (let ((c (unbox site)))
    (if (and c (jrec? inst) (eq? (jrec-desc inst) (car c)))
        (let* ((i (cdr c))
               (v2 (jrec-flag-coerce
                     (vector-ref (jrdesc-ifc-of inst) 15)
                     i
                     v)))
          (jrec-field-set! inst i v2)
          v2)
        (let ((r (jolt-set-field! inst k v)))
          (when (and (jrec? inst) (keyword-t? k))
            (let ((k2 (jrec-member-field inst k)))
              (when k2
                (set-box!
                  site
                  (cons (jrec-desc inst) (jrec-field-index inst k2))))))
          r))))

(define (jrec-ext=? ea eb)
  (cond
    ((and (jolt-nil? ea) (jolt-nil? eb)) #t)
    ((or (jolt-nil? ea) (jolt-nil? eb)) #f)
    (else (jolt=2 ea eb))))

(define (jrec=? a b)
  (let ((da (jrec-desc a)) (db (jrec-desc b)))
    (and (or (eq? da db)
             (string=? (jrdesc-rtag da) (jrdesc-rtag db)))
         (let ((n (jrdesc-nfields da)))
           (and (or (eq? da db) (fx=? n (jrdesc-nfields db)))
                (let loop ((i 0))
                  (or (fx=? i n)
                      (and (let ((x (jrec-field-ref/u a i))
                                 (y (jrec-field-ref/u b i)))
                             (or (and (eq? x y)
                                      (or (fixnum? x)
                                          (keyword? x)
                                          (jolt-nil? x)))
                                 (jolt=2 x y)))
                           (loop (fx+ i 1)))))))
         (jrec-ext=? (jrec-ext a) (jrec-ext b)))))

(define jrdesc-class-hash-tbl (make-weak-eq-hashtable))

(define jrdesc-class-hash-mu (box #f))

(define (jrdesc-hash-parts d)
  (or (sa-with-spin-lock
        jrdesc-class-hash-mu
        (hashtable-ref jrdesc-class-hash-tbl d #f))
      (let* ((fkeys (jrdesc-fkeys d))
             (n (vector-length fkeys))
             (v (make-vector (fx+ n 1))))
        (vector-set! v 0 (compute-symbol-hasheq #f (jrdesc-tag d)))
        (do ((i 0 (fx+ i 1)))
            ((fx=? i n))
          (vector-set!
            v
            (fx+ i 1)
            (entry-key-part (vector-ref fkeys i))))
        (sa-with-spin-lock
          jrdesc-class-hash-mu
          (hashtable-set! jrdesc-class-hash-tbl d v))
        v)))

(define (jrec-hash r)
  (let* ((parts (jrdesc-hash-parts (jrec-desc r)))
         (n (jrec-nfields r))
         (fsum (let loop ((i 0) (acc 0))
                 (if (fx=? i n)
                     acc
                     (loop
                       (fx+ i 1)
                       (add32
                         acc
                         (entry-hasheq/kpart
                           (vector-ref parts (fx+ i 1))
                           (jrec-field-ref/u r i)))))))
         (ext (jrec-ext r))
         (map-hash (if (jolt-nil? ext)
                       (mix-coll-hash fsum n)
                       (mix-coll-hash
                         (pmap-fold
                           ext
                           (lambda (k v a) (add32 a (entry-hasheq k v)))
                           fsum)
                         (fx+ n (pmap-cnt ext))))))
    (i32 (bitwise-xor (vector-ref parts 0) map-hash))))

(define (jrec-coll-print-shape r)
  (vector-ref (jrdesc-ifc-of r) 1))

(define (jrec-coll-pr r shape readable?)
  (cond
    ((and (memq shape '(jmap jvec jlist jset))
          (not (jolt-pr-readable?)))
     (jolt-object-repr r readable?))
    ((jolt-print-hash?) "#")
    (else
     (with-deeper-print
       (if (memq shape '(map jmap))
           (string-append
             "{"
             (jolt-str-join-comma
               (jolt-limited-list-strs
                 (map (lambda (e)
                        (string-append
                          (jolt-pr-readable (jolt-nth e 0))
                          " "
                          (jolt-pr-readable (jolt-nth e 1))))
                      (if (eq? shape 'jmap)
                          (seq->list
                            (jolt-seq
                              (record-method-dispatch
                                r
                                "entrySet"
                                jolt-nil)))
                          (seq->list r)))))
             "}")
           (let ((body (jolt-str-join
                         (jolt-limited-seq-strs
                           (jolt-seq r)
                           jolt-pr-readable))))
             (case shape
               ((seq jlist) (string-append "(" body ")"))
               ((vec jvec) (string-append "[" body "]"))
               (else (string-append "#{" body "}")))))))))

(define (jrec-pr r readable?)
  (cond
    ((jrec-coll-print-shape r) =>
     (lambda (shape) (jrec-coll-pr r shape readable?)))
    ((or (jrec-record? r)
         (not (hashtable-ref chez-deftype-tag-set (jrec-tag r) #f)))
     (jrec-field-pr r))
    ((rec-coll-method r "deref")
     (let ((port (open-output-string)))
       (deref-print-to! port r jrec-deref-print-state readable?)
       (get-output-string port)))
    (else (jolt-object-repr r readable?))))

(define (jrec-deref-print-state r)
  (let ((realized (rec-coll-method r "isRealized")))
    (if (and realized
             (not (jolt-truthy? (jolt-invoke realized r))))
        (cons "pending" jolt-nil)
        (guard (e (#t (cons "failed" (jolt-unwrap-throw e))))
          (cons
            "ready"
            (jolt-invoke (rec-coll-method r "deref") r))))))

(define (jrec-field-pr r)
  (string-append
    "#"
    (jch-jvm-spelling (jrec-tag r))
    (if (jolt-print-hash?)
        "#"
        (with-deeper-print (jrec-field-body r)))))

(define (jrec-field-body r)
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r)))
         (n (vector-length fkeys))
         (entry-strs (let loop ((i 0) (acc '()))
                       (if (= i n)
                           (let ((ext (jrec-ext r)))
                             (reverse
                               (if (jolt-nil? ext)
                                   acc
                                   (fold-left
                                     (lambda (a p)
                                       (cons
                                         (string-append
                                           (jolt-pr-readable (car p))
                                           " "
                                           (jolt-pr-readable (cdr p)))
                                         a))
                                     acc
                                     (jrec-ext-pairs ext)))))
                           (loop
                             (+ i 1)
                             (cons
                               (string-append
                                 (jolt-pr-readable (vector-ref fkeys i))
                                 " "
                                 (jolt-pr-readable (jrec-field-ref r i)))
                               acc))))))
    (string-append
      "{"
      (jolt-str-join-comma (jolt-limited-list-strs entry-strs))
      "}")))

(define (jrec-coll-pr-to! p r shape readable?)
  (cond
    ((and (memq shape '(jmap jvec jlist jset))
          (not (jolt-pr-readable?)))
     (put-string p (jolt-object-repr r readable?)))
    ((jolt-print-hash?) (put-string p "#"))
    (else
     (with-deeper-print
       (case shape
         ((jmap)
          (pr-entries-to!*
            p
            (jolt-seq (record-method-dispatch r "entrySet" jolt-nil))
            #f))
         ((map) (pr-entries-to!* p (jolt-seq r) #f))
         ((seq jlist) (pr-elements-to! p (jolt-seq r) "(" ")"))
         ((vec jvec) (pr-elements-to! p (jolt-seq r) "[" "]"))
         (else (pr-elements-to! p (jolt-seq r) "#{" "}")))))))

(define (jrec-field-ext-to! p ps start lim)
  (let loop ((ps ps) (i start))
    (cond
      ((null? ps))
      ((pr-past-limit? lim i)
       (unless (fx=? i 0) (put-string p ", "))
       (put-string p "..."))
      (else
       (unless (fx=? i 0) (put-string p ", "))
       (pr-to! p (caar ps))
       (put-string p " ")
       (pr-to! p (cdar ps))
       (loop (cdr ps) (fx+ i 1))))))

(define (jrec-field-pr-to! p r)
  (put-string p "#")
  (put-string p (jch-jvm-spelling (jrec-tag r)))
  (if (jolt-print-hash?)
      (put-string p "#")
      (with-deeper-print
        (let* ((fkeys (jrdesc-fkeys (jrec-desc r)))
               (n (vector-length fkeys))
               (lim (jolt-print-length)))
          (put-string p "{")
          (let loop ((i 0))
            (cond
              ((fx=? i n)
               (let ((ext (jrec-ext r)))
                 (unless (jolt-nil? ext)
                   (jrec-field-ext-to! p (jrec-ext-pairs ext) i lim))))
              ((pr-past-limit? lim i)
               (unless (fx=? i 0) (put-string p ", "))
               (put-string p "..."))
              (else
               (unless (fx=? i 0) (put-string p ", "))
               (pr-to! p (vector-ref fkeys i))
               (put-string p " ")
               (pr-to! p (jrec-field-ref r i))
               (loop (fx+ i 1)))))
          (put-string p "}")))))

(define (jrec-pr-to! p r readable?)
  (cond
    ((jrec-coll-print-shape r) =>
     (lambda (shape) (jrec-coll-pr-to! p r shape readable?)))
    ((or (jrec-record? r)
         (not (hashtable-ref chez-deftype-tag-set (jrec-tag r) #f)))
     (jrec-field-pr-to! p r))
    ((rec-coll-method r "deref")
     (deref-print-to! p r jrec-deref-print-state readable?))
    (else (put-string p (jolt-object-repr r readable?)))))

(define-record-type jreify
  (fields methods protos delegate (mutable cname) meta layout
    env)
  (nongenerative chez-jreify-v5))

(register-code-value! jreify?)

(define-syntax jrec-methods
  (syntax-rules () ((_ x) (vector-ref (jrdesc-ifc/i x) 12))))

(define-syntax methods-equiv
  (syntax-rules () ((_ ms) (vector-ref ms 0))))

(define-syntax methods-equals
  (syntax-rules () ((_ ms) (vector-ref ms 1))))

(define-syntax methods-ipc?
  (syntax-rules () ((_ ms) (vector-ref ms 2))))

(define-syntax methods-list?
  (syntax-rules () ((_ ms) (vector-ref ms 3))))

(define-syntax methods-map?
  (syntax-rules () ((_ ms) (vector-ref ms 4))))

(define-syntax methods-set?
  (syntax-rules () ((_ ms) (vector-ref ms 5))))

(define-syntax methods-hash
  (syntax-rules () ((_ ms) (vector-ref ms 6))))

(define-syntax methods-seq
  (syntax-rules () ((_ ms) (vector-ref ms 7))))

(define-syntax methods-peek
  (syntax-rules () ((_ ms) (vector-ref ms 8))))

(define-syntax methods-pop
  (syntax-rules () ((_ ms) (vector-ref ms 9))))

(define-syntax methods-assoc
  (syntax-rules () ((_ ms) (vector-ref ms 10))))

(define-syntax methods-tostring
  (syntax-rules () ((_ ms) (vector-ref ms 11))))

(define (jrec-same-type=? x y)
  (let* ((ifc (jrdesc-ifc/i x)) (ms (vector-ref ifc 12)))
    (cond
      ((or (methods-equiv ms) (methods-equals ms)) =>
       (lambda (m)
         (if (jolt-truthy? (jolt-site-kept (m x y))) #t #f)))
      (else (and (vector-ref ifc 3) (jrec=? x y))))))

(define (amap-jrec-index arr n k)
  (let ((d (jrec-desc k)))
    (let lp ((i 0))
      (if (fx>=? i n)
          -1
          (let ((x (vector-ref arr i)))
            (cond
              ((eq? x k) i)
              ((if (and (jrec? x) (eq? d (jrec-desc x)))
                   (jrec-same-type=? x k)
                   (jolt=2 x k))
               i)
              (else (lp (fx+ i 2)))))))))

(define (jrec-equiv=? a b)
  (let ((ia (and (jrec? a) (jrdesc-ifc/i a))))
    (if (and ia (vector-ref ia 14) (jrec? b))
        (and (or (eq? (jrec-desc a) (jrec-desc b)) (jrec-record? b))
             (jrec=? a b))
        (jrec-equiv=?-walk a ia b))))

(define (jrec-decides-eq? a b)
  (or (jrec? a)
      (and (jrec? b)
           (methods-ipc? (jrec-methods b))
           (not (jrec-eq-other-coll? a)))))

(define (jrec-equiv=?-walk a ia b)
  (let* ((ib (and (jrec? b)
                  (if (and ia (eq? (jrec-desc a) (jrec-desc b)))
                      ia
                      (jrdesc-ifc-of b)))))
    (cond
      ((if ia
           (methods-ipc? (vector-ref ia 12))
           (jrec-eq-other-coll? a))
       (jrec-ipc-equiv a ia b ib))
      ((if ib
           (methods-ipc? (vector-ref ib 12))
           (jrec-eq-other-coll? b))
       (jrec-ipc-equiv b ib a ia))
      (ia (jrec-equals a ia b ib))
      (else #f))))

(define (jrec-eq-other-coll? x)
  (or (jolt-sequential? x) (jolt-lazyseq? x) (jolt-coll? x)))

(define (jrec-ipc-equiv x ix o io)
  (cond
    ((not ix)
     (let ((po (vector-ref io 12)))
       (cond
         ((or (jolt-sequential? x) (jolt-lazyseq? x))
          (and (methods-list? po) (seq=? x o)))
         ((jolt-map? x)
          (and (methods-map? po)
               (= (jolt-count x) (jolt-count o))
               (let loop ((s (jolt-seq x)))
                 (or (jolt-nil? s)
                     (let* ((e (jolt-first s)) (k (jolt-nth e 0 jolt-nil)))
                       (and (jolt-truthy? (jolt-contains? o k))
                            (jolt=2
                              (jolt-nth e 1 jolt-nil)
                              (jolt-get o k jolt-nil))
                            (loop (jolt-next s))))))))
         ((or (jolt-set? x) (htable-sorted-set? x))
          (and (methods-set? po)
               (= (jolt-count x) (jolt-count o))
               (let loop ((s (jolt-seq o)))
                 (or (jolt-nil? s)
                     (and (jolt-truthy? (jolt-contains? x (jolt-first s)))
                          (loop (jolt-next s)))))))
         (else #f))))
    ((methods-equiv (vector-ref ix 12)) =>
     (lambda (m)
       (if (jolt-truthy? (jolt-site-kept (m x o))) #t #f)))
    (else (jrec-equals x ix o io))))

(define (jrec-equals x ix o io)
  (cond
    ((methods-equals (vector-ref ix 12)) =>
     (lambda (m)
       (if (jolt-truthy? (jolt-site-kept (m x o))) #t #f)))
    ((vector-ref ix 3) (and io (vector-ref io 3) (jrec=? x o)))
    (else (eq? x o))))

(register-eq-arm!
  (lambda (a b) (not (eq? (jrec? a) (jrec? b))))
  jrec-equiv=?)

(define (jrec-hasheq-slow x)
  (let ((ifc (jrdesc-ifc/i x)))
    (unless (vector-ref ifc 14) (hasheq-may-disagree!))
    (cond
      ((methods-hash (vector-ref ifc 12)) =>
       (lambda (m) (declared-hash-int (jolt-site-kept (m x)))))
      (else
       (let ((h (if (vector-ref ifc 3)
                    (jrec-hash x)
                    (jolt-identity-hasheq x))))
         (jrec-hasheq-set!
           x
           (hash-slot-with-hasheq (jrec-hasheq x) h))
         h)))))

(define (jrec-hasheq-fast x)
  (let ((h (hash-slot-hasheq (jrec-hasheq x))))
    (if (eqv? h 0) (jrec-hasheq-slow x) h)))

(define jrec-cl rec-coll-method)

(define (jrec-declares? x interface)
  (and (jrec? x) (jch-isa? (jrec-rtag x) interface)))

(define jrdesc-ifc-tbl (make-weak-eq-hashtable))

(define jrdesc-ifc-mutex (make-mutex))

(define (jrdesc-ifc d) (hashtable-ref jrdesc-ifc-tbl d #f))

(define (jrdesc-ifc-set! d v)
  (jolt-with-mutex
    jrdesc-ifc-mutex
    (hashtable-set! jrdesc-ifc-tbl d v)))

(define-syntax jrdesc-ifc-epoch
  (syntax-rules ()
    ((_) (fx+ jch-graph-epoch jolt-proto-epoch))))

(define core-method-ifaces
  (let ((t (make-hashtable string-hash string=?)))
    (for-each
      (lambda (row)
        (for-each
          (lambda (name) (hashtable-set! t name (cdr row)))
          (car row)))
      '((("count") "clojure.lang.Counted")
        (("seq") "clojure.lang.Seqable")
        (("first" "next" "more") "clojure.lang.ISeq")
        (("cons" "empty" "equiv")
          "clojure.lang.IPersistentCollection")
        (("hasheq") "clojure.lang.IHashEq")
        (("valAt") "clojure.lang.ILookup")
        (("nth") "clojure.lang.Indexed")
        (("peek" "pop") "clojure.lang.IPersistentStack")
        (("rseq") "clojure.lang.Reversible")
        (("assoc") "clojure.lang.Associative")
        (("entryAt")
          "clojure.lang.Associative"
          "clojure.lang.ITransientAssociative2")
        (("assocEx" "without") "clojure.lang.IPersistentMap")
        (("disjoin") "clojure.lang.IPersistentSet")
        (("contains")
          "clojure.lang.IPersistentSet"
          "java.util.Set"
          "clojure.lang.ITransientSet")
        (("containsKey")
          "clojure.lang.Associative"
          "java.util.Map"
          "clojure.lang.ITransientAssociative2")
        (("asTransient") "clojure.lang.IEditableCollection")
        (("reduce") "clojure.lang.IReduceInit")
        (("kvreduce") "clojure.lang.IKVReduce")
        (("invoke" "applyTo") "clojure.lang.IFn")
        (("deref")
          "clojure.lang.IDeref"
          "clojure.lang.IBlockingDeref")
        (("isRealized") "clojure.lang.IPending")
        (("meta") "clojure.lang.IMeta")
        (("withMeta") "clojure.lang.IObj")
        (("iterator") "java.lang.Iterable")
        (("hasNext") "java.util.Iterator")
        (("size") "java.util.Collection" "java.util.Map")
        (("isEmpty" "containsValue" "keySet" "values" "entrySet")
          "java.util.Map")
        (("length" "charAt") "java.lang.CharSequence")
        (("compareTo") "java.lang.Comparable")
        (("compare") "java.util.Comparator")
        (("getName" "getNamespace") "clojure.lang.Named")
        (("chunkedFirst" "chunkedMore" "chunkedNext")
          "clojure.lang.IChunkedSeq")
        (("getData") "clojure.lang.IExceptionInfo")))
    t))

(define (abstract-core-method name argc isa?)
  (and (exists
         (lambda (i)
           (and (if argc
                    (iface-abstract-method? i name (fx- argc 1))
                    (pair?
                      (row-arities
                        (hashtable-ref iface-abstract-methods i " ")
                        name)))
                (isa? i)))
         (hashtable-ref core-method-ifaces name '()))
       (lambda (x . _) (abstract-method-throw x name))))

(define (rtag-method rtag name argc)
  (let ((es (tmi-entries rtag name)))
    (and (pair? es)
         (let ((ifaces (hashtable-ref core-method-ifaces name #f)))
           (define (pick ok?)
             (let ((e (find
                        (lambda (e)
                          (and (or (not argc) (proc-accepts? (cdr e) argc))
                               (ok? (car e))))
                        es)))
               (and e (cdr e))))
           (if ifaces
               (or (pick (lambda (head) (head-in-ifaces? head ifaces)))
                   (and (tag-declares-iface? rtag ifaces)
                        (pick (lambda (head) #t))))
               (pick (lambda (head) #t)))))))

(define (head-in-ifaces? head ifaces)
  (and (not (proto-key-qualified? head))
       (or (exists (lambda (i) (jch-isa? head i)) ifaces)
           (not (jch-known? head)))))

(define (rtag-core-method rtag name argc)
  (or (rtag-method rtag name argc)
      (abstract-core-method
        name
        argc
        (lambda (i)
          (and (tag-declares-iface? rtag (list i))
               (not (and (hashtable-ref chez-record-type-tbl rtag #f)
                         (exists
                           (lambda (r) (jch-isa? r i))
                           record-ifaces))))))))

(define (tag-lookup rtag)
  (define (is? iface)
    (or (jch-isa? rtag iface)
        (tag-declares-iface? rtag (list iface))))
  (define (own name argc)
    (find-method-any-protocol-arity rtag name argc))
  (let ((m3 (rtag-method rtag "valAt" 3))
        (m2 (rtag-method rtag "valAt" 2)))
    (cond
      ((or m3 m2) (cons m3 m2))
      ((is? "clojure.lang.ILookup")
       (lambda (x k d) (abstract-method-throw x "valAt")))
      (else (lookup-from is? own)))))

(define (lookup-from is? own)
  (define (through member)
    (let ((get (own "get" 2)) (has? (own member 2)))
      (lambda (x k d)
        (cond
          ((and (not (jolt-nil? d))
                (not (jolt-truthy?
                       (if has?
                           (jolt-invoke has? x k)
                           (abstract-method-throw x member)))))
           d)
          (get (jolt-invoke get x k))
          (else (abstract-method-throw x "get"))))))
  (cond
    ((is? "java.util.Map") (through "containsKey"))
    ((or (is? "clojure.lang.IPersistentSet")
         (is? "clojure.lang.ITransientSet"))
     (through "contains"))
    (else #f)))

(define (coll-print-shape is?)
  (cond
    ((is? "clojure.lang.ISeq") 'seq)
    ((is? "clojure.lang.IPersistentVector") 'vec)
    ((is? "clojure.lang.IPersistentSet") 'set)
    ((is? "clojure.lang.IPersistentMap") 'map)
    ((is? "java.util.Map") 'jmap)
    ((is? "java.util.RandomAccess") 'jvec)
    ((is? "java.util.List") 'jlist)
    ((is? "java.util.Set") 'jset)
    (else #f)))

(define (jrdesc-derive-ifc d record?)
  (let ((tag (jrdesc-tag d))
        (rtag (jrdesc-rtag d))
        (epoch (let ((e (jrdesc-ifc-epoch))) (epoch-read-fence) e)))
    (vector epoch
      (and (not record?)
           (coll-print-shape (lambda (iface) (jch-isa? rtag iface))))
      (jch-isa? rtag "java.lang.CharSequence") record?
      (and (not record?)
           (tag-declares-iface? rtag jrec-coll-ifaces))
      (make-weak-eq-hashtable)
      (if record?
          (let ((m3 (rtag-method rtag "valAt" 3))
                (m2 (rtag-method rtag "valAt" 2)))
            (and (or m3 m2) (cons m3 m2)))
          (tag-lookup rtag))
      (make-weak-eq-hashtable) (make-weak-eq-hashtable)
      (make-weak-eq-hashtable) (make-weak-eq-hashtable)
      (make-weak-eq-hashtable)
      (let ((equiv (rtag-core-method rtag "equiv" 2)))
        (vector equiv (rtag-method rtag "equals" 2)
          (and (or record?
                   equiv
                   (jch-isa? rtag "clojure.lang.IPersistentCollection"))
               #t)
          (and (not record?)
               (or (jch-isa? rtag "clojure.lang.Sequential")
                   (jch-isa? rtag "java.util.List"))
               #t)
          (and (jch-isa? rtag "java.util.Map")
               (or (not (jch-isa? rtag "clojure.lang.IPersistentMap"))
                   (jch-isa? rtag "clojure.lang.MapEquivalence"))
               #t)
          (and (jch-isa? rtag "java.util.Set") #t)
          (or (rtag-core-method rtag "hasheq" 1)
              (rtag-method rtag "hashCode" 1))
          (rtag-method rtag "seq" 1) (rtag-method rtag "peek" 1)
          (rtag-method rtag "pop" 1) (rtag-method rtag "assoc" 3)
          (rtag-method rtag "toString" 1)))
      (make-weak-eq-hashtable)
      (and record?
           (not (jch-isa? rtag "java.lang.CharSequence"))
           (not (exists
                  (lambda (nm) (rtag-method rtag nm #f))
                  jrec-map-method-names))
           (not (exists
                  (lambda (p) (find-protocol-method rtag (car p) (cdr p)))
                  jrec-reduce-protocols)))
      (hashtable-ref chez-record-prim-tbl tag #f)
      (let ((m (rtag-core-method rtag "meta" 1))
            (w (rtag-core-method rtag "withMeta" 2)))
        (and (or m w) (cons m w)))
      (or record?
          (not (hashtable-ref chez-deftype-tag-set tag #f))))))

(define jrdesc-ifc-last (cons #f #f))

(define jrdesc-ifc-prev jrdesc-ifc-last)

(define (jrdesc-ifc-of x)
  (let ((d (jrec-desc x))
        (l jrdesc-ifc-last)
        (p jrdesc-ifc-prev))
    (cond
      ((and (eq? (car l) d)
            (fx=? (vector-ref (cdr l) 0) (jrdesc-ifc-epoch)))
       (cdr l))
      ((and (eq? (car p) d)
            (fx=? (vector-ref (cdr p) 0) (jrdesc-ifc-epoch)))
       (cdr p))
      (else
       (let* ((c (jrdesc-ifc d))
              (v (if (and c (fx=? (vector-ref c 0) (jrdesc-ifc-epoch)))
                     c
                     (let ((fresh (jrdesc-derive-ifc
                                    d
                                    (jrec-record?-uncached x))))
                       (memory-order-release)
                       (jrdesc-ifc-set! d fresh)
                       fresh))))
         (set! jrdesc-ifc-prev l)
         (let ((pair (cons d v)))
           (memory-order-release)
           (set! jrdesc-ifc-last pair))
         v)))))

(define jrec-map-method-names
  '("count" "containsKey" "contains" "assoc" "assocEx" "without"
    "seq" "cons" "empty" "valAt" "get" "entryAt" "equiv"
    "equals" "hasheq" "hashCode" "kvreduce" "reduce" "iterator"
    "nth" "peek" "pop" "first" "next" "more" "length" "charAt"
    "size" "isEmpty" "containsValue" "keySet" "values"
    "entrySet"))

(define jrec-reduce-protocols
  '(("clojure.core.protocols/CollReduce" . "coll-reduce")
     ("clojure.core.protocols/IKVReduce" . "kv-reduce")))

(define (jrec-plain? x)
  (and (jrec? x) (vector-ref (jrdesc-ifc/i x) 14)))

(define-syntax jrec-iobj/i
  (syntax-rules ()
    ((_ x0) (vector-ref (jrdesc-ifc/i x0) 16))))

(define (jrec-method x method)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 7))
         (hit (hashtable-ref t method 'none)))
    (if (eq? hit 'none)
        (let ((m (rtag-core-method (jrec-rtag x) method #f)))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (hashtable-set! t method m))
          m)
        hit)))

(define (jrec-method/args x method nargs)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 5))
         (hit (assv nargs (hashtable-ref t method '()))))
    (if hit
        (cdr hit)
        (let ((m (or (rtag-method (jrec-rtag x) method nargs)
                     (and iface-default-hook
                          (iface-default-hook x method (fx- nargs 1)))
                     (rtag-core-method (jrec-rtag x) method nargs))))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (let ((cur (hashtable-ref t method '())))
              (unless (assv nargs cur)
                (let ((next (cons (cons nargs m) cur)))
                  (memory-order-release)
                  (hashtable-set! t method next)))))
          m))))

(define (jrec-proto-method x proto method)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 7))
         (hit (hashtable-ref t proto 'none)))
    (if (eq? hit 'none)
        (let* ((desc (jrec-desc x))
               (m (or (find-protocol-method-desc desc proto method)
                      (find-protocol-method
                        (jrdesc-rtag desc)
                        proto
                        method))))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (hashtable-set! t proto m))
          m)
        hit)))

(define (jrec-type-isa? x iface)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 11))
         (hit (hashtable-ref t iface 'none)))
    (if (eq? hit 'none)
        (let* ((rtag (jrec-rtag x))
               (ans (or (jrec-declares-class? rtag iface)
                        (jch-isa? rtag iface))))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (hashtable-set! t iface ans))
          ans)
        hit)))

(define (jrec-dash-field-index x method)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 13))
         (hit (hashtable-ref t method 'none)))
    (if (eq? hit 'none)
        (let ((i (and (fx>? (string-length method) 1)
                      (char=? (string-ref method 0) #\-)
                      (jrec-field-index
                        x
                        (keyword
                          #f
                          (substring method 1 (string-length method)))))))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (hashtable-set! t method i))
          i)
        hit)))

(define (jrec-method-arity x method nargs)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 9))
         (hit (assv nargs (hashtable-ref t method '()))))
    (if hit
        (cdr hit)
        (let* ((own (find-method-any-protocol-arity
                      (jrec-rtag x)
                      method
                      nargs))
               (m (or own
                      (and iface-default-hook
                           (iface-default-hook x method (fx- nargs 1))))))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (let ((cur (hashtable-ref t method '())))
              (unless (assv nargs cur)
                (let ((next (cons (cons nargs m) cur)))
                  (memory-order-release)
                  (hashtable-set! t method next)))))
          m))))

(define (own-charseq? x)
  (cond
    ((jrec? x) (vector-ref (jrdesc-ifc-of x) 2))
    ((jreify? x) (reify-isa? x "java.lang.CharSequence"))
    (else #f)))

(define (own-charseq-method x name)
  (and (own-charseq? x) (iface-method x name #f)))

(define (own-charseq->seq x)
  (let ((n (->idx
             (jolt-invoke (own-charseq-method x "length") x)))
        (charat (own-charseq-method x "charAt")))
    (let build ((i 0))
      (if (fx>=? i n)
          jolt-nil
          (cseq-lazy
            (jolt-invoke charat x i)
            (lambda () (build (fx+ i 1))))))))

(define (own-charseq->string x)
  (cond
    ((own-charseq-method x "toString") =>
     (lambda (m) (jolt-need-str (jolt-invoke m x))))
    ((own-charseq? x)
     (list->string (seq->list (own-charseq->seq x))))
    (else #f)))

(define jrec-coll-ifaces
  '("clojure.lang.Seqable"
     "clojure.lang.Counted"
     "clojure.lang.ILookup"
     "clojure.lang.Reversible"
     "clojure.lang.Sorted"))

(define (tag-declares-iface? tag ifaces)
  (let ((ti (hashtable-ref type-registry tag #f)))
    (and ti
         (let ((ks (jolt-with-mutex rec-tbl-mu (hashtable-keys ti))))
           (let loop ((i (fx- (vector-length ks) 1)))
             (and (fx>=? i 0)
                  (or (let ((k (vector-ref ks i)))
                        (and (not (proto-key-qualified? k))
                             (exists (lambda (w) (jch-isa? k w)) ifaces)))
                      (loop (fx- i 1)))))))))

(define (jrec-declares-coll-iface? x)
  (and (jrec? x) (vector-ref (jrdesc-ifc-of x) 4)))

(define (iface-method v method nargs)
  (cond
    ((jrec? v)
     (if nargs
         (jrec-method/args v method nargs)
         (jrec-method v method)))
    ((jreify? v)
     (or (reify-core-method v method)
         (and abstract-class-method-hook
              (string=? method "iterator")
              (abstract-class-method-hook v method))))
    (else #f)))

(define (jrec-field-count coll)
  (+ (jrec-nfields coll)
     (let ((ext (jrec-ext coll)))
       (if (jolt-nil? ext) 0 (jolt-count ext)))))

(define (jrec-plain-count r)
  (let ((ext (jrec-ext r)))
    (fx+ (jrdesc-nfields (jrec-desc r))
         (if (jolt-nil? ext) 0 (jolt-count ext)))))

(define (count-from x)
  (define (is? iface)
    (if (jrec? x)
        (jrec-type-isa? x iface)
        (reify-isa? x iface)))
  (cond
    ((is? "clojure.lang.IPersistentCollection") count-by-seq)
    ((is? "java.lang.CharSequence")
     (iface-method x "length" #f))
    ((or (is? "java.util.Collection") (is? "java.util.Map"))
     (iface-method x "size" #f))
    ((is? "java.util.Map$Entry") count-of-entry)
    (else #f)))

(define (count-by-seq x)
  (let loop ((s (if (self-iseq? x) x (jolt-seq x))) (n 0))
    (if (and (self-iseq? s)
             (not (if (jrec? s)
                      (jrec-cl s "count")
                      (reify-core-method s "count"))))
        (loop (self-iseq-next s) (fx+ n 1))
        (+ n (jolt-count s)))))

(define (count-of-entry x) 2)

(register-count-arm!
  (lambda (coll)
    (or (and (jrec? coll) (not (jrec-plain? coll)))
        (jolt-transient? coll)))
  (lambda (coll)
    (cond
      ((jolt-transient? coll) (t-count coll))
      ((jrec-cl coll "count") =>
       (lambda (m) (jolt-invoke m coll)))
      (else
       (let ((ifc (jrdesc-ifc-of coll)))
         (cond
           ((vector-ref ifc 17) (jrec-field-count coll))
           ((count-from coll) => (lambda (m) (jolt-invoke m coll)))
           (else
            (throw-jvm
              'UnsupportedOperationException
              (string-append
                "count not supported on this type: "
                (chez-shape-simple-name (jrec-tag coll)))))))))))

(register-contains-arm!
  (lambda (coll) (jrec-cl coll "containsKey"))
  (lambda (coll k)
    (if (jolt-truthy?
          (jolt-invoke (jrec-cl coll "containsKey") coll k))
        #t
        #f)))

(register-contains-arm!
  (lambda (coll)
    (and (jrec? coll)
         (jrec-cl coll "contains")
         (not (jrec-cl coll "containsKey"))))
  (lambda (coll k)
    (if (jolt-truthy?
          (jolt-invoke (jrec-cl coll "contains") coll k))
        #t
        #f)))

(register-contains-arm!
  (lambda (coll)
    (and (jrec? coll)
         (vector-ref (jrdesc-ifc-of coll) 17)
         (not (jrec-plain? coll))
         (not (jrec-cl coll "containsKey"))
         (not (jrec-cl coll "contains"))))
  (lambda (coll k) (jrec-has? coll k)))

(register-contains-arm! jolt-transient? t-contains?)

(define (vector-compare-to n ith o)
  (let ((m (jnum->exact (jolt-count o))))
    (cond
      ((< n m) -1)
      ((> n m) 1)
      (else
       (let loop ((i 0))
         (if (fx=? i n)
             0
             (let ((c (jolt-compare (ith i) (jolt-nth o i))))
               (if (eqv? c 0) (loop (fx+ i 1)) c))))))))

(define (pvec-compare-to v o)
  (vector-compare-to
    (pvec-cnt v)
    (lambda (i) (pvec-nth-in-range v i))
    o))

(register-empty-arm!
  jolt-transient?
  (lambda (t) (zero? (t-count t))))

(define %r-jolt-nth jolt-nth)

(set! jolt-nth
  (case-lambda
    ((coll i)
     (if (jolt-transient? coll)
         (begin
           (jolt-trans-check coll "nth")
           (if (eq? (jolt-transient-kind coll) 'vec)
               (let ((idx (->idx i)))
                 (if (tvec-in-bounds? coll idx)
                     (tvec-ref coll idx)
                     (begin
                       (index-int-check! idx)
                       (throw-jvm 'IndexOutOfBoundsException jolt-nil))))
               (%r-jolt-nth
                 (if (eq? (jolt-transient-kind coll) 'fun)
                     (fun-coll! coll)
                     (jolt-transient-buf coll))
                 i)))
         (%r-jolt-nth coll i)))
    ((coll i d)
     (if (jolt-transient? coll)
         (if (eq? (jolt-transient-kind coll) 'vec)
             (let ((idx (->idx i)))
               (if (tvec-in-bounds? coll idx)
                   (tvec-ref coll idx)
                   (begin (index-int-check! idx) d)))
             (%r-jolt-nth
               (if (eq? (jolt-transient-kind coll) 'fun)
                   (fun-coll! coll)
                   (jolt-transient-buf coll))
               i
               d))
         (%r-jolt-nth coll i d)))))

(define %r-jolt-assoc1 jolt-assoc1)

(define (jrec-assoc1 coll k v)
  (let ((ifc (jrdesc-ifc/i coll)))
    (cond
      ((methods-assoc (vector-ref ifc 12)) =>
       (lambda (m) (m coll k v)))
      ((not (jrec-record? coll)) (%r-jolt-assoc1 coll k v))
      (else
       (let ((i (and (keyword? k) (jrec-field-index coll k))))
         (if i
             (let ((v2 (jrec-flag-coerce (vector-ref ifc 15) i v)))
               (make-jrec-from-existing coll i v2 (jrec-ext coll)))
             (let ((ext (jrec-ext coll)))
               (make-jrec-from-existing
                 coll
                 #f
                 #f
                 (%r-jolt-assoc1
                   (if (jolt-nil? ext) empty-pmap ext)
                   k
                   v)))))))))

(set! jolt-assoc1
  (lambda (coll k v)
    (if (jrec? coll)
        (jrec-assoc1 coll k v)
        (%r-jolt-assoc1 coll k v))))

(define (jrec->map-without r drop-k)
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r)))
         (n (vector-length fkeys))
         (ext (jrec-ext r))
         (total (if (jolt-nil? ext) n (+ n (jolt-count ext)))))
    (if (> total 8)
        (jolt-hash-map-build
          (let loop ((i (- n 1))
                     (acc (if (jolt-nil? ext)
                              '()
                              (fold-right
                                (lambda (p acc)
                                  (cons (car p) (cons (cdr p) acc)))
                                '()
                                (jrec-ext-pairs ext)))))
            (if (< i 0)
                acc
                (let ((fk (vector-ref fkeys i)))
                  (loop
                    (- i 1)
                    (if (eq? fk drop-k)
                        acc
                        (cons fk (cons (jrec-field-ref r i) acc))))))))
        (jrec->amap-without r drop-k fkeys n))))

(define (jrec->amap-without r drop-k fkeys n)
  (let ()
    (let loop ((i 0) (m empty-pmap))
      (if (= i n)
          (let ((ext (jrec-ext r)))
            (if (jolt-nil? ext)
                m
                (fold-left
                  (lambda (mm p) (%r-jolt-assoc1 mm (car p) (cdr p)))
                  m
                  (jrec-ext-pairs ext))))
          (let ((fk (vector-ref fkeys i)))
            (loop
              (+ i 1)
              (if (eq? fk drop-k)
                  m
                  (%r-jolt-assoc1 m fk (jrec-field-ref r i)))))))))

(define %r-jolt-dissoc2 jolt-dissoc2)

(define-syntax jrec-dissoc-rec
  (syntax-rules ()
    ((_ coll k absent)
     (let ((i (and (keyword-t? k) (jrec-field-index coll k))))
       (if i
           (let ((m (jrec-meta coll)) (r (jrec->map-without coll k)))
             (if (eq? m jolt-nil) r (meta-attach r m)))
           (let ((ext (jrec-ext coll)))
             (if (eq? ext jolt-nil)
                 absent
                 (let ((ne (%r-jolt-dissoc2 ext k)))
                   (make-jrec-from-existing
                     coll
                     #f
                     #f
                     (if (= 0 (jolt-count ne)) jolt-nil ne))))))))))

(define (jrec-dissoc-step coll k)
  (if (jrec? coll)
      (jrec-dissoc-rec coll k coll)
      (%r-jolt-dissoc2 coll k)))

(define (jrec-dissoc1 coll k)
  (jrec-dissoc-rec coll k (jrec-copy coll)))

(define (jrec-dissoc-fold coll ks)
  (if (null? ks)
      coll
      (let ((r (fold-left jrec-dissoc-step coll ks)))
        (if (eq? r coll) (jrec-copy coll) r))))

(define (jrec-dissoc-many coll ks)
  (cond
    ((jrec-plain? coll) (jrec-dissoc-fold coll ks))
    ((jrec-cl coll "without") =>
     (lambda (m)
       (fold-left
         jolt-dissoc2
         (jolt-invoke m coll (car ks))
         (cdr ks))))
    ((jrec-record? coll) (jrec-dissoc-fold coll ks))
    (else (jolt-dissoc-throw coll))))

(register-dissoc-arm! jrec? jrec-dissoc-many)

(set! jolt-dissoc2
  (lambda (coll k)
    (if (jrec? coll)
        (let ((ifc (jrdesc-ifc-of coll)))
          (cond
            ((vector-ref ifc 14)
             (jrec-dissoc-rec coll k (jrec-copy coll)))
            ((jrec-cl coll "without") =>
             (lambda (m) (jolt-invoke m coll k)))
            ((vector-ref ifc 3) (jrec-dissoc1 coll k))
            (else (jolt-dissoc-throw coll))))
        (%r-jolt-dissoc2 coll k))))

(define %r-jolt-keys jolt-keys)

(set! jolt-keys
  (lambda (m)
    (cond
      ((jrec-plain? m)
       (list->cseq
         (jrec-plain-fold m (lambda (k v acc) (cons k acc)))))
      ((jrec? m) (entry-seq-part m 0 sk-key-seq))
      (else (%r-jolt-keys m)))))

(define %r-jolt-vals jolt-vals)

(set! jolt-vals
  (lambda (m)
    (cond
      ((jrec-plain? m)
       (list->cseq
         (jrec-plain-fold m (lambda (k v acc) (cons v acc)))))
      ((jrec? m) (entry-seq-part m 1 sk-val-seq))
      (else (%r-jolt-vals m)))))

(define (jrec-plain-fold r step)
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r)))
         (ext (jrec-ext r))
         (tail (if (jolt-nil? ext)
                   '()
                   (fold-right
                     (lambda (p acc) (step (car p) (cdr p) acc))
                     '()
                     (jrec-ext-pairs ext)))))
    (let loop ((i (fx- (vector-length fkeys) 1)) (acc tail))
      (if (fx<? i 0)
          acc
          (loop
            (fx- i 1)
            (step (vector-ref fkeys i) (jrec-field-ref r i) acc))))))

(define (jrec-plain-entries r)
  (jrec-plain-fold
    r
    (lambda (k v acc) (cons (make-map-entry k v) acc))))

(define (jrec-plain-kv-reduce r f init)
  (let* ((step (kv-step f))
         (fkeys (jrdesc-fkeys (jrec-desc r)))
         (n (vector-length fkeys)))
    (let loop ((i 0) (acc init))
      (if (fx=? i n)
          (let ((ext (jrec-ext r)))
            (cond
              ((jolt-nil? ext) acc)
              ((pmap? ext) (pmap-kv-reduce ext step acc))
              (else
               (let eloop ((ps (jrec-ext-pairs ext)) (acc acc))
                 (if (null? ps)
                     acc
                     (let ((x (step acc (caar ps) (cdar ps))))
                       (if (jolt-reduced? x) x (eloop (cdr ps) x))))))))
          (let ((x (step
                     acc
                     (vector-ref fkeys i)
                     (jrec-field-ref r i))))
            (if (jolt-reduced? x) x (loop (fx+ i 1) x)))))))

(define (jrec-conj-entry c e)
  (cond
    ((pvec? e) (jolt-assoc1 c (jolt-nth e 0) (jolt-nth e 1)))
    ((jolt-host-entry e) =>
     (lambda (kv) (jolt-assoc1 c (car kv) (cdr kv))))
    (else
     (jolt-throw
       (jolt-host-throwable
         "java.lang.ClassCastException"
         (string-append
           "class "
           (guard (x (#t "?")) (jolt-class-label e))
           " cannot be cast to class java.util.Map$Entry"))))))

(define (jrec-plain-conj coll x)
  (cond
    ((pmap? x)
     (pmap-fold-fwd x (lambda (k v c) (jolt-assoc1 c k v)) coll))
    ((jolt-nil? x) coll)
    ((or (pvec? x) (jolt-host-entry? x))
     (jrec-conj-entry coll x))
    (else
     (let loop ((s (jolt-seq x)) (c coll))
       (if (jolt-nil? s)
           c
           (loop (seq-step s) (jrec-conj-entry c (seq-first s))))))))

(define (jrec-plain-empty? r)
  (and (fx=? 0 (jrdesc-nfields (jrec-desc r)))
       (let ((ext (jrec-ext r)))
         (or (jolt-nil? ext) (fx=? 0 (jolt-count ext))))))

(define (jrec-entry-list r)
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r)))
         (n (vector-length fkeys)))
    (let loop ((i 0) (acc '()))
      (if (= i n)
          (let ((ext (jrec-ext r)))
            (append
              (reverse acc)
              (if (jolt-nil? ext)
                  '()
                  (map (lambda (p) (make-map-entry (car p) (cdr p)))
                       (jrec-ext-pairs ext)))))
          (loop
            (+ i 1)
            (cons
              (make-map-entry (vector-ref fkeys i) (jrec-field-ref r i))
              acc))))))

(register-seq-arm!
  (lambda (x)
    (and (jrec? x)
         (not (jrec-record? x))
         (jrec-type-isa? x "clojure.lang.Seqable")))
  (lambda (x) (abstract-method-throw x "seq")))

(register-seq-arm! own-charseq? own-charseq->seq)

(register-seq-arm!
  (lambda (x) (and (jrec-record? x) (not (jrec-plain? x))))
  (lambda (x) (list->cseq (jrec-entry-list x))))

(define (self-iseq-method x name)
  (cond
    ((jrec? x) (jrec-method-arity x name 1))
    ((jreify? x) (reify-method-ref x name))
    (else #f)))

(define (self-iseq? x)
  (cond
    ((jrec? x)
     (and (not (jrec-record? x))
          (jrec-type-isa? x "clojure.lang.ISeq")
          #t))
    ((jreify? x) (reify-isa? x "clojure.lang.ISeq"))
    (else #f)))

(define (self-sequential? x)
  (cond
    ((jrec? x)
     (and (jrec-type-isa? x "clojure.lang.Sequential") #t))
    ((jreify? x)
     (and (reify-isa? x "clojure.lang.Sequential") #t))
    (else #f)))

(define (self-random-access? x)
  (and (or (jrec? x) (jreify? x))
       (rd-instance-of? "java.util.RandomAccess" x)))

(define (reify-coll-method x iface name)
  (and (jreify? x)
       (reify-isa? x iface)
       (or (reify-method-ref x name)
           (and abstract-class-method-hook
                (abstract-class-method-hook x name))
           (lambda (self . _)
             (if (jreify-proxy? self)
                 (throw-jvm 'UnsupportedOperationException name)
                 (abstract-method-throw self name))))))

(define (own-iface-method x iface name nargs)
  (if (jrec? x)
      (and (jrec-type-isa? x iface)
           (or (jrec-method-arity x name nargs)
               (lambda (self . _) (abstract-method-throw self name))))
      (reify-coll-method x iface name)))

(define (reify-contains-method x)
  (and (jreify? x)
       (or (reify-coll-method
             x
             "clojure.lang.Associative"
             "containsKey")
           (reify-coll-method
             x
             "clojure.lang.IPersistentSet"
             "contains")
           (reify-coll-method x "java.util.Map" "containsKey")
           (reify-coll-method x "java.util.Set" "contains")
           (reify-coll-method
             x
             "clojure.lang.ITransientSet"
             "contains")
           (reify-coll-method
             x
             "clojure.lang.ITransientAssociative2"
             "containsKey"))))

(define (self-iseq-first x)
  (let ((m (self-iseq-method x "first")))
    (if m (jolt-invoke m x) (abstract-method-throw x "first"))))

(define (self-iseq-rest x)
  (cond
    ((self-iseq-method x "more") =>
     (lambda (m) (jolt-invoke m x)))
    ((self-iseq-method x "next") =>
     (lambda (m)
       (let ((n (jolt-invoke m x)))
         (if (jolt-nil? n) jolt-empty-list n))))
    (else (abstract-method-throw x "more"))))

(define (self-iseq-next x)
  (cond
    ((self-iseq-method x "next") =>
     (lambda (m)
       (let ((n (jolt-invoke m x)))
         (cond
           ((or (jolt-nil? n) (empty-list-t? n)) jolt-nil)
           ((or (self-iseq? n) (cseq? n)) n)
           (else (jolt-seq n))))))
    ((self-iseq-method x "more") =>
     (lambda (m) (jolt-seq (jolt-invoke m x))))
    (else (abstract-method-throw x "next"))))

(define (self-seq-arm x)
  (let ((r (if (jrec? x)
               (jolt-site-kept ((jrec-seq-method x) x))
               (jolt-invoke (self-iseq-method x "seq") x))))
    (cond
      ((jolt-nil? r) jolt-nil)
      ((self-iseq? r) r)
      (else (jolt-seq r)))))

(define (jrec-seq-method x)
  (and (jrec? x) (methods-seq (jrec-methods x))))

(register-conj-arm!
  (lambda (coll) (jrec-cl coll "cons"))
  (lambda (coll x)
    (jolt-invoke (jrec-cl coll "cons") coll x)))

(register-conj-arm!
  (lambda (coll)
    (and (jrec-record? coll)
         (not (jrec-plain? coll))
         (not (jrec-cl coll "cons"))))
  jrec-plain-conj)

(define %r-jolt-peek jolt-peek)

(set! jolt-peek
  (lambda (coll)
    (cond
      ((and (jrec? coll) (methods-peek (jrec-methods coll))) =>
       (lambda (m) (m coll)))
      (else (%r-jolt-peek coll)))))

(define %r-jolt-pop jolt-pop)

(set! jolt-pop
  (lambda (coll)
    (cond
      ((and (jrec? coll) (methods-pop (jrec-methods coll))) =>
       (lambda (m) (m coll)))
      (else (%r-jolt-pop coll)))))

(define jrec-enum-constant? (lambda (x) #f))

(define (set-jrec-enum-constant-test! f)
  (set! jrec-enum-constant? f))

(let ((pred (lambda (x)
              (and (jrec? x) (not (jrec-enum-constant? x))))))
  (register-pr-str-arm! pred (lambda (x) (jrec-pr x #f)))
  (register-pr-readable-arm! pred (lambda (x) (jrec-pr x #t)))
  (register-pr-stream-arm!
    pred
    (lambda (p x) (jrec-pr-to! p x (jolt-pr-readable?)))))

(register-map-pred-arm! jrec-maplike?)

(def-var! "clojure.core" "map?" jolt-map?)

(def-var!
  "clojure.core"
  "coll?"
  (lambda (x) (or (jrec-collection? x) (jolt-coll-pred? x))))

(define proto-kw-jtype (keyword "jolt" "type"))

(define proto-kw-protocol (keyword "jolt" "protocol"))

(define proto-kw-name (keyword #f "name"))

(define (jolt-protocol-value? v)
  (and (pmap? v)
       (eq? (jolt-get v proto-kw-jtype jolt-nil)
            proto-kw-protocol)))

(define (protocol-value-key v)
  (and (jolt-protocol-value? v)
       (let ((n (jolt-get v proto-kw-name jolt-nil)))
         (cond
           ((symbol-t? n) (symbol-t-name n))
           ((string? n) n)
           (else #f)))))

(define (proto-str-index s ch)
  (let ((n (string-length s)))
    (let loop ((i 0))
      (cond
        ((fx=? i n) #f)
        ((char=? (string-ref s i) ch) i)
        (else (loop (fx+ i 1)))))))

(define (proto-iface-name key)
  (let ((i (proto-str-index key #\/)))
    (cond
      (i
       (jch-munge-segments
         (string-append
           (substring key 0 i)
           "."
           (substring key (fx+ i 1) (string-length key)))))
      ((string=? key "Object") "java.lang.Object")
      ((hashtable-ref jch-program-ifaces key #f) key)
      (else (jch-munge-segments key)))))

(define (proto-key-qualified? key)
  (and (proto-str-index key #\/) #t))

(define proto-iface-keys
  (make-hashtable string-hash string=?))

(define (register-protocol-iface! key)
  (let ((iface (proto-iface-name key)))
    (jolt-with-mutex
      rec-tbl-mu
      (hashtable-set! proto-iface-keys iface key))
    (jch-register-program-iface! iface)))

(define (protocol-key-of-iface name)
  (or (hashtable-ref proto-iface-keys name #f)
      (hashtable-ref
        proto-iface-keys
        (jch-munge-ns-part name)
        #f)))

(define (proto-class-match? key qname)
  (let ((ki (proto-iface-name key))
        (qi (proto-iface-name qname)))
    (or (string=? ki qi)
        (and (or (not (dotted-name? ki)) (not (dotted-name? qi)))
             (string=? (jch-last-segment ki) (jch-last-segment qi))))))

(define (class-value-name v)
  (and (jclass? v) (jclass-name v)))

(define (ns-mapped-var ns name)
  (let* ((own (var-cell-lookup ns name))
         (cell (if (and own (var-cell-defined? own))
                   own
                   (let ((r (chez-resolve-refer ns name)))
                     (and r (var-cell-lookup (car r) (cdr r)))))))
    (and cell (var-cell-defined? cell) cell)))

(define (ns-name-class ns name)
  (let* ((cell (ns-mapped-var ns name))
         (c (and cell (class-value-name (var-cell-root cell)))))
    (and c
         (or (not (string=? (var-cell-ns cell) "clojure.core"))
             (and (string=? ns "clojure.core") (jch-program-class? c)))
         c)))

(define (ns-class-name ns name)
  (let ((c (ns-name-class ns name)))
    (and c
         (or (string=? name c) (string=? name (jch-import-name c)))
         c)))

(define (ns-value-name? ns name)
  (let ((cell (ns-mapped-var ns name)))
    (and cell
         (not (string=? (var-cell-ns cell) "clojure.core"))
         (not (ns-class-name ns name)))))

(define (jch-string-has-underscore? s)
  (let loop ((i (fx- (string-length s) 1)))
    (and (fx>=? i 0)
         (or (char=? (string-ref s i) #\_) (loop (fx- i 1))))))

(define (deftype-tag-of-name nm)
  (if (hashtable-ref chez-deftype-tag-set nm #f)
      nm
      (and (jch-string-has-underscore? nm)
           (let ((c (jch-registered-name nm)))
             (and c (hashtable-ref chez-deftype-tag-set c #f) c)))))

(define type-registry (make-hashtable string-hash string=?))

(define type-method-index
  (make-hashtable string-hash string=?))

(define (tmi-add! type-tag proto method fn)
  (let* ((mi (or (hashtable-ref type-method-index type-tag #f)
                 (let ((h (make-hashtable string-hash string=?)))
                   (hashtable-set! type-method-index type-tag h)
                   h)))
         (entries (hashtable-ref mi method '())))
    (hashtable-set!
      mi
      method
      (if (assoc proto entries)
          (map (lambda (p)
                 (if (string=? (car p) proto) (cons proto fn) p))
               entries)
          (append entries (list (cons proto fn)))))))

(define (tmi-drop! type-tag proto methods)
  (let ((mi (hashtable-ref type-method-index type-tag #f)))
    (when mi
      (for-each
        (lambda (m)
          (let ((es (remp
                      (lambda (p) (string=? (car p) proto))
                      (hashtable-ref mi m '()))))
            (if (null? es)
                (hashtable-delete! mi m)
                (hashtable-set! mi m es))))
        methods))))

(define (tmi-entries type-tag method)
  (let ((mi (hashtable-ref type-method-index type-tag #f)))
    (if mi (hashtable-ref mi method '()) '())))

(define (type-method-names type-tag)
  (let ((mi (hashtable-ref type-method-index type-tag #f)))
    (if mi
        (vector->list
          (jolt-with-mutex rec-tbl-mu (hashtable-keys mi)))
        '())))

(define retire-class-token-hook (lambda (tag old-desc) #f))

(define (retire-class-token! tag old-desc)
  (retire-class-token-hook tag old-desc))

(define (retire-type-desc! tag old-desc)
  (retire-class-token! tag old-desc)
  (jolt-resolve-epoch-bump!)
  (jolt-with-mutex rec-tbl-mu (hashtable-set! chez-redefined-type-tbl tag #t)
    (let ((rtag (retire-desc! old-desc))
          (ti (hashtable-ref type-registry tag #f))
          (mi (hashtable-ref type-method-index tag #f)))
      (when ti (hashtable-set! type-registry rtag ti))
      (when mi (hashtable-set! type-method-index rtag mi))
      (when (hashtable-ref chez-record-type-tbl tag #f)
        (hashtable-set! chez-record-type-tbl rtag #t)
        (hashtable-delete! chez-record-type-tbl tag)))
    (hashtable-delete! type-registry tag)
    (hashtable-delete! type-method-index tag)
    (jolt-with-mutex
      type-class-memo-mu
      (hashtable-delete! type-class-memo tag))
    (hashtable-delete! clone-registry tag)
    (registry-changed!/locked))
  (jch-set-supers!
    (jrdesc-rtag old-desc)
    (jch-direct-supers tag))
  (chez-infer-registry-bump!))

(define (prune-type-registry! keep?)
  (vector-for-each
    (lambda (k)
      (unless (keep? k)
        (hashtable-delete! type-registry k)
        (hashtable-delete! type-method-index k)))
    (hashtable-keys type-registry))
  (vector-for-each
    (lambda (k)
      (unless (keep? k) (hashtable-delete! type-method-index k)))
    (hashtable-keys type-method-index))
  (vector-for-each
    (lambda (k)
      (unless (keep? k) (hashtable-delete! type-class-memo k)))
    (hashtable-keys type-class-memo))
  (jolt-with-mutex rec-tbl-mu (registry-changed!/locked))
  (chez-infer-registry-bump!))

(define jolt-proto-epoch 0)

(define (registry-changed!/locked)
  (epoch-bump-fence)
  (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1)))

(define-syntax registry-epoch
  (syntax-rules ()
    ((_) (let ((e jolt-proto-epoch)) (epoch-read-fence) e))))

(define proto-method-keys
  (make-hashtable string-hash string=?))

(define pm-key-eq-cache (make-weak-eq-hashtable))

(define pm-key-eq-mu (make-mutex))

(define (intern-pm-key proto method)
  (let* ((inner (hashtable-ref pm-key-eq-cache proto #f))
         (k (and inner (hashtable-ref inner method #f))))
    (or k
        (let ((k (intern-pm-key-by-name proto method)))
          (jolt-with-mutex
            pm-key-eq-mu
            (let ((t (or (hashtable-ref pm-key-eq-cache proto #f)
                         (let ((t (make-weak-eq-hashtable)))
                           (hashtable-set! pm-key-eq-cache proto t)
                           t))))
              (hashtable-set! t method k)))
          k))))

(define (pm-key-name proto method)
  (string-append proto (string (integer->char 0)) method))

(define (intern-pm-key-by-name proto method)
  (let* ((s (pm-key-name proto method))
         (k (hashtable-ref proto-method-keys s #f)))
    (or k
        (jolt-with-mutex
          rec-tbl-mu
          (or (hashtable-ref proto-method-keys s #f)
              (let ((nk pm-key-next))
                (set! pm-key-next (fx+ pm-key-next 1))
                (hashtable-set! proto-method-keys s nk)
                nk))))))

(define pm-key-next 0)

(define (find-protocol-method-desc desc proto method)
  (let ((pt (jrdesc-ptable desc))
        (id (intern-pm-key proto method)))
    (and pt (fx< id (vector-length pt)) (vector-ref pt id))))

(define protocol-fn-tbl
  (make-hashtable string-hash string=?))

(define (register-protocol-fn! ns nm f)
  (jolt-with-mutex
    rec-tbl-mu
    (let ((key (string-append ns "/" nm)))
      (hashtable-set! protocol-fn-tbl key f)
      (let* ((pm (hashtable-ref chez-protocol-methods-tbl key #f))
             (g (and pm (hashtable-ref defined-protocols (car pm) #f))))
        (when g (hashtable-set! protocol-fn-gens f g)))))
  jolt-nil)

(define (protocol-fn-of ns nm)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-ref
      protocol-fn-tbl
      (string-append ns "/" nm)
      #f)))

(define protocol-impl-hook (lambda (proto method fn) #f))

(define (protocol-impl-procedure proto method f)
  (cond
    ((procedure? f) f)
    ((jolt-nil? f)
     (lambda (obj . args)
       (protocol-miss-throw proto method obj)))
    (else
     (case-lambda
       ((a) (jolt-invoke1 f a))
       ((a b) (jolt-invoke2 f a b))
       ((a . more) (apply jolt-invoke f a more))))))

(define (register-protocol-method type-tag proto method
         impl)
  (file-impls! type-tag proto (list (cons method impl)) #f
    #f))

(define (file-impls! type-tag proto impls extend? whole?)
  (for-each
    (lambda (p) (protocol-impl-hook proto (car p) (cdr p)))
    impls)
  (let ((fns (map (lambda (p)
                    (protocol-impl-procedure proto (car p) (cdr p)))
                  impls))
        (ids (map (lambda (p) (intern-pm-key proto (car p)))
                  impls)))
    (for-each
      (lambda (f) (note-reduce-impl! type-tag proto f))
      fns)
    (jolt-with-mutex
      rec-tbl-mu
      (let* ((ti (or (hashtable-ref type-registry type-tag #f)
                     (let ((h (make-hashtable string-hash string=?)))
                       (hashtable-set! type-registry type-tag h)
                       h)))
             (old (hashtable-ref ti proto #f))
             (own? (or (not extend?)
                       (not (proto-key-qualified? proto))
                       (and old (hashtable-ref old inline-mark #f) #t)))
             (gone (if (and whole? old (not own?))
                       (impl-table-methods old)
                       '()))
             (pi (if (and old (null? gone))
                     old
                     (make-hashtable string-hash string=?))))
        (for-each
          (lambda (p f) (hashtable-set! pi (car p) f))
          impls
          fns)
        (when extend? (hashtable-set! pi extend-mark #t))
        (unless (eq? pi old) (hashtable-set! ti proto pi))
        (forget-impls!/locked type-tag proto gone)
        (for-each
          (lambda (p f)
            (if (and own? (not (jolt-nil? (cdr p))))
                (tmi-add! type-tag proto (car p) f)
                (tmi-drop! type-tag proto (list (car p)))))
          impls
          fns)
        (let ((desc (hashtable-ref chez-tag-desc type-tag #f)))
          (when desc
            (jrdesc-ptable-write!/locked desc (map cons ids fns))))
        (drop-clones!/locked type-tag proto (map car impls))
        (registry-changed!/locked)))
    (chez-infer-registry-bump!)))

(define (known-pm-key proto method)
  (hashtable-ref
    proto-method-keys
    (pm-key-name proto method)
    #f))

(define (forget-impls!/locked type-tag proto methods)
  (when (pair? methods)
    (tmi-drop! type-tag proto methods)
    (let ((desc (hashtable-ref chez-tag-desc type-tag #f)))
      (when desc
        (jrdesc-ptable-write!/locked
          desc
          (map (lambda (m) (cons (known-pm-key proto m) #f))
               methods))))
    (drop-clones!/locked type-tag proto methods)))

(define (jrdesc-ptable-write!/locked desc slots)
  (let* ((old (or (jrdesc-ptable desc) '#()))
         (new (make-vector
                (fold-left
                  (lambda (n s) (fxmax n (fx+ (car s) 1)))
                  (vector-length old)
                  slots)
                #f)))
    (let loop ((i 0))
      (when (fx<? i (vector-length old))
        (vector-set! new i (vector-ref old i))
        (loop (fx+ i 1))))
    (for-each
      (lambda (s) (vector-set! new (car s) (cdr s)))
      slots)
    (when jolt-mt? (memory-order-release))
    (jrdesc-ptable-set! desc new)))

(define (impl-table type-tag proto)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (and ti (hashtable-ref ti proto #f))))

(define (impl-table-methods pi)
  (remp
    (lambda (k)
      (or (string=? k extend-mark) (string=? k inline-mark)))
    (vector->list (hashtable-keys pi))))

(define (find-protocol-method type-tag proto method)
  (let ((pi (impl-table type-tag proto)))
    (and pi (hashtable-ref pi method #f))))

(define (find-tags-method tags proto method)
  (let loop ((ts tags))
    (and (pair? ts)
         (let ((pi (impl-table (car ts) proto)))
           (if pi (hashtable-ref pi method #f) (loop (cdr ts)))))))

(define extend-mark "__jolt_extend__")

(define inline-mark "__jolt_inline__")

(define (extend-impl-table? pi)
  (and pi
       (hashtable-ref pi extend-mark #f)
       (not (hashtable-ref pi inline-mark #f))
       #t))

(define (find-method-any-protocol type-tag method)
  (let ((entries (tmi-entries type-tag method)))
    (and (pair? entries) (cdar entries))))

(define (proc-accepts? f n)
  (and (procedure? f)
       (bitwise-bit-set? (procedure-arity-mask f) n)))

(define (find-method-any-protocol-arity type-tag method
         nargs)
  (let loop ((es (tmi-entries type-tag method)))
    (cond
      ((not (pair? es)) #f)
      ((proc-accepts? (cdar es) nargs) (cdar es))
      (else (loop (cdr es))))))

(define (type-satisfies? type-tag proto)
  (and (impl-table type-tag proto) #t))

(define (type-implements-class?-uncached type-tag qname)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (define (declared? k)
      (let ((pi (hashtable-ref ti k #f)))
        (and pi (not (extend-impl-table? pi)))))
    (and ti
         (or (declared? qname)
             (let* ((ks (jolt-with-mutex rec-tbl-mu (hashtable-keys ti)))
                    (n (vector-length ks)))
               (let loop ((i 0))
                 (and (fx< i n)
                      (or (let ((k (vector-ref ks i)))
                            (and (declared? k)
                                 (proto-class-match? k qname)))
                          (loop (fx+ i 1))))))))))

(define type-class-memo
  (make-hashtable string-hash string=?))

(define type-class-memo-mu (make-mutex))

(define (type-implements-class? type-tag qname)
  (let* ((epoch (jrdesc-ifc-epoch))
         (inner (hashtable-ref type-class-memo type-tag #f))
         (hit (and inner (hashtable-ref inner qname #f))))
    (if (and hit (fx=? (car hit) epoch))
        (cdr hit)
        (let ((v (type-implements-class?-uncached type-tag qname)))
          (jolt-with-mutex
            type-class-memo-mu
            (let ((i2 (or (hashtable-ref type-class-memo type-tag #f)
                          (let ((h (make-hashtable string-hash string=?)))
                            (hashtable-set! type-class-memo type-tag h)
                            h))))
              (hashtable-set! i2 qname (cons epoch v))))
          v))))

(def-var!
  "jolt.host"
  "jrec-method?"
  (lambda (v name) (if (iface-method v name #f) #t #f)))

(define jreify-tags-memo (make-weak-eq-hashtable))

(define (jreify-host-tags obj)
  (let* ((c (reify-class-name obj))
         (key (or c (jreify-protos obj)))
         (e (hashtable-ref jreify-tags-memo key #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((epoch jch-graph-epoch)
               (own (if (and c (jreify-proxy? obj))
                        "clojure.lang.IProxy"
                        "clojure.lang.IObj"))
               (base (jreify-delegate obj))
               (tags (jch-spell-tags
                       (jch-linearize
                         (append
                           (map proto-iface-name (jreify-protos obj))
                           (if base
                               (filter dotted-name? (value-host-tags base))
                               '())
                           (list own)))))
               (tags (if c (cons c tags) tags)))
          (jolt-with-mutex
            jch-cache-mutex
            (when (fx= epoch jch-graph-epoch)
              (hashtable-set! jreify-tags-memo key (cons epoch tags))))
          tags))))

(define jch-tags-plus-cache
  (make-hashtable string-hash string=?))

(define (jch-tags-plus name extra)
  (let ((e (hashtable-ref jch-tags-plus-cache name #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((epoch jch-graph-epoch)
               (ts (jch-tags name))
               (result (if (or (null? ts) (null? (cdr ts)))
                           (append ts extra)
                           (cons
                             (car ts)
                             (cons (cadr ts) (append extra (cddr ts)))))))
          (jolt-with-mutex
            jch-cache-mutex
            (when (fx= epoch jch-graph-epoch)
              (hashtable-set!
                jch-tags-plus-cache
                name
                (cons epoch result))))
          result))))

(define (graph-owned-tags? tags)
  (and (pair? tags)
       (let ((head (car tags)))
         (or (eq? tags (jch-tags head))
             (let ((e (hashtable-ref jch-tags-plus-cache head #f)))
               (and e (eq? tags (cdr e))))
             (let ((e (hashtable-ref fn-class-tags-tbl head #f)))
               (and e (eq? tags (cdr e))))
             (let ((e (hashtable-ref lib-class-tags-tbl head #f)))
               (and e (eq? tags (vector-ref e 2))))
             (jolt-with-mutex
               jch-cache-mutex
               (let ((e (hashtable-ref jreify-tags-memo head #f)))
                 (and e (eq? tags (cdr e)))))))))

(define fn-class-tags-tbl
  (make-hashtable string-hash string=?))

(define (fn-class-tags cls)
  (let ((e (hashtable-ref fn-class-tags-tbl cls #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((ge (jch-epoch))
               (tags (cons cls (jch-tags "clojure.lang.AFunction"))))
          (jolt-with-mutex
            jch-cache-mutex
            (hashtable-set! fn-class-tags-tbl cls (cons ge tags)))
          tags))))

(define lib-class-tags-tbl
  (make-hashtable string-hash string=?))

(define (lib-class-tags cls names)
  (let ((e (hashtable-ref lib-class-tags-tbl cls #f)))
    (if (and e
             (fx= (vector-ref e 0) jch-graph-epoch)
             (let ((had (vector-ref e 1)))
               (or (eq? had names) (jolt=2 had names))))
        (vector-ref e 2)
        (let* ((ge jch-graph-epoch)
               (tags (lib-class-tags-of cls (seq->list (jolt-seq names)))))
          (jolt-with-mutex
            jch-cache-mutex
            (hashtable-set!
              lib-class-tags-tbl
              cls
              (vector ge names tags)))
          tags))))

(define (lib-class-tags-of cls names)
  (define (lacking tags)
    (remp (lambda (n) (member n tags)) names))
  (if (null? (lacking (jch-tags cls)))
      (jch-tags cls)
      (let* ((supers (jch-linearize
                       (append
                         (jch-direct-supers cls)
                         (filter dotted-name? names))))
             (tags (jch-spell-tags
                     (if (string=? cls "java.lang.Object")
                         supers
                         (cons cls (remove-name cls supers)))))
             (bare (lacking tags)))
        (if (null? bare)
            tags
            (append (remove-name "Object" tags) bare '("Object"))))))

(define (remove-name name names)
  (remp (lambda (n) (string=? n name)) names))

(define vht-cache (cons -1 #f))

(define (vht-refresh!)
  (let ((epoch jch-graph-epoch) (v (make-vector 22 #f)))
    (vector-set! v 20 (make-vector sk-count #f))
    (jolt-with-mutex
      jch-cache-mutex
      (if (fx= epoch jch-graph-epoch)
          (if (fx= (car vht-cache) epoch)
              (cdr vht-cache)
              (begin (set! vht-cache (cons epoch v)) v))
          v))))

(define-syntax vht-slot
  (syntax-rules ()
    ((_ bv idx expr)
     (or (vector-ref bv idx)
         (let ((t expr)) (vector-set! bv idx t) t)))))

(define (value-host-tags obj)
  (let* ((c vht-cache)
         (bv (if (fx= (car c) jch-graph-epoch)
                 (cdr c)
                 (vht-refresh!))))
    (cond
      ((flonum? obj)
       (vht-slot bv 0 (jch-tags "java.lang.Double")))
      ((jfloat? obj) (vht-slot bv 1 (jch-tags "java.lang.Float")))
      ((and (number? obj) (exact? obj) (not (integer? obj)))
       (vht-slot bv 2 (jch-tags "clojure.lang.Ratio")))
      ((and (number? obj) (exact? obj) (integer? obj))
       (if (jolt-bigint-print? obj)
           (vht-slot
             bv
             3
             (jch-tags-plus
               "clojure.lang.BigInt"
               '("java.math.BigInteger" "BigInteger")))
           (vht-slot
             bv
             4
             (jch-tags-plus
               "java.lang.Long"
               '("java.lang.Integer" "Integer")))))
      ((number? obj)
       (vht-slot bv 5 (jch-tags "java.lang.Number")))
      ((string? obj)
       (vht-slot bv 6 (jch-tags "java.lang.String")))
      ((boolean? obj)
       (vht-slot bv 7 (jch-tags "java.lang.Boolean")))
      ((or (char? obj) (jsurr? obj))
       (vht-slot bv 8 (jch-tags "java.lang.Character")))
      ((keyword? obj)
       (vht-slot bv 9 (jch-tags "clojure.lang.Keyword")))
      ((jolt-symbol? obj)
       (vht-slot bv 10 (jch-tags "clojure.lang.Symbol")))
      ((jolt-map-entry? obj)
       (vht-slot bv 11 (jch-tags "clojure.lang.MapEntry")))
      ((jolt-subvec-view? obj)
       (vht-slot
         bv
         12
         (jch-tags "clojure.lang.APersistentVector$SubVector")))
      ((pvec? obj)
       (vht-slot bv 13 (jch-tags "clojure.lang.PersistentVector")))
      ((pmap? obj)
       (if (pmap-array? obj)
           (vht-slot
             bv
             14
             (jch-tags "clojure.lang.PersistentArrayMap"))
           (vht-slot
             bv
             15
             (jch-tags "clojure.lang.PersistentHashMap"))))
      ((pset? obj)
       (vht-slot
         bv
         16
         (jch-tags "clojure.lang.PersistentHashSet")))
      ((cseq? obj)
       (let* ((k (cseq-kind obj))
              (cv (vector-ref bv 20))
              (ts (vector-ref cv k)))
         (or ts
             (let ((t (jch-tags (cseq-class-name obj))))
               (vector-set! cv k t)
               t))))
      ((empty-list-t? obj)
       (vht-slot
         bv
         17
         (jch-tags "clojure.lang.PersistentList$EmptyList")))
      ((jolt-lazyseq? obj)
       (vht-slot bv 18 (jch-tags "clojure.lang.LazySeq")))
      ((var-cell? obj)
       (vht-slot bv 19 (jch-tags "clojure.lang.Var")))
      ((jclass? obj)
       (vht-slot bv 21 (jch-tags "java.lang.Class")))
      ((and (procedure? obj)
            (or (procedure-class-name-hook obj)
                (let ((p (or (hashtable-ref proc-name-tbl obj #f)
                             (and jolt-mt? (proc-name-of obj)))))
                  (and p (var-fn-class-name (car p) (cdr p)))))) =>
       fn-class-tags)
      ((and (jhost? obj) (jhost-value-tags (jhost-tag obj))) =>
       (lambda (tags) tags))
      ((jolt-array? obj)
       (let* ((k (jolt-array-kind obj))
              (name (na-kind-class-name k)))
         (if (string? k)
             (jch-tags-plus name '("[Ljava.lang.Object;"))
             (jch-tags name))))
      ((regex-t? obj) (jch-tags "java.util.regex.Pattern"))
      ((matcher-t? obj) (jch-tags "java.util.regex.Matcher"))
      ((juuid? obj) (jch-tags "java.util.UUID"))
      ((jinst? obj)
       (jch-tags
         (if (jts? obj) "java.sql.Timestamp" "java.util.Date")))
      ((jbigdec? obj) (jch-tags "java.math.BigDecimal"))
      ((procedure? obj) (jch-tags "clojure.lang.AFunction"))
      ((jolt-nil? obj) '("nil"))
      ((jreify? obj) (jreify-host-tags obj))
      ((jrec? obj) (jch-tags (jrec-rtag obj)))
      ((jolt-ex-info-record? obj)
       (jch-tags (jolt-ex-info-record-class-name obj)))
      ((jolt-atom? obj) (jch-tags "clojure.lang.Atom"))
      ((jns? obj) (jch-tags "clojure.lang.Namespace"))
      ((let ((n (jolt-class-name obj)))
         (and (string? n) (jch-known-exact? n) n)) =>
       jch-tags)
      (else '("Object")))))

(define (jrec-assoc-entries r ext)
  (let loop ((s (jolt-seq ext)) (r r))
    (if (jolt-nil? s)
        r
        (let ((e (seq-first s)))
          (loop
            (seq-step s)
            (jolt-assoc r (jolt-nth e 0) (jolt-nth e 1)))))))

(define-syntax jrec-fixed-ctor
  (syntax-rules ()
    ((_ mk desc co slow (a ...) (i ...))
     (case-lambda
       ((a ...)
        (if (or (not co)
                (and (jrec-prim-fits? (vector-ref co i) a) ...))
            (mk desc jolt-nil 0 jolt-nil a ...)
            (mk desc jolt-nil 0 jolt-nil
                (jrec-prim-coerce (vector-ref co i) a) ...)))
       (args (slow args))))))

(define (jolt-fn? x)
  (or (procedure? x)
      (own-type-declares? "clojure.lang.Fn" x)))

(def-var! "clojure.core" "fn?" jolt-fn?)

(define (type-ctor-takes? tag n)
  (let* ((d (hashtable-ref chez-tag-desc tag #f))
         (nf (if d (jrdesc-nfields d) -1)))
    (or (fx=? n nf)
        (and (fx=? n (fx+ nf 2))
             (hashtable-ref chez-record-type-tbl tag #f)
             #t))))

(define (jrec-of-args desc flags args)
  (let* ((nf (jrdesc-nfields desc))
         (v (make-vector nf jolt-nil)))
    (let loop ((as args) (i 0))
      (if (or (null? as) (fx=? i nf))
          (make-jrec desc v jolt-nil)
          (let ((a (car as)))
            (vector-set! v i (jrec-flag-coerce flags i a))
            (loop (cdr as) (+ i 1)))))))

(define (type-ctor desc flags other)
  (let* ((nf (jrdesc-nfields desc))
         (slow (lambda (args)
                 (if (fx=? (length args) nf)
                     (jrec-of-args desc flags args)
                     (other args))))
         (co (and (exists (lambda (x) x) (vector->list flags))
                  (let ((v (make-vector nf #f)))
                    (do ((i 0 (fx+ i 1)))
                        ((fx=? i (fxmin nf (vector-length flags))) v)
                      (vector-set! v i (vector-ref flags i)))))))
    (case nf
      ((0)
       (lambda args
         (if (null? args)
             (make-jrec0 desc jolt-nil 0 jolt-nil)
             (slow args))))
      ((1) (jrec-fixed-ctor make-jrec1 desc co slow (a0) (0)))
      ((2)
       (jrec-fixed-ctor make-jrec2 desc co slow (a0 a1) (0 1)))
      ((3)
       (jrec-fixed-ctor make-jrec3 desc co slow (a0 a1 a2)
         (0 1 2)))
      ((4)
       (jrec-fixed-ctor make-jrec4 desc co slow (a0 a1 a2 a3)
         (0 1 2 3)))
      ((5)
       (jrec-fixed-ctor make-jrec5 desc co slow (a0 a1 a2 a3 a4)
         (0 1 2 3 4)))
      ((6)
       (jrec-fixed-ctor make-jrec6 desc co slow (a0 a1 a2 a3 a4 a5)
         (0 1 2 3 4 5)))
      ((7)
       (jrec-fixed-ctor make-jrec7 desc co slow
         (a0 a1 a2 a3 a4 a5 a6) (0 1 2 3 4 5 6)))
      ((8)
       (jrec-fixed-ctor make-jrec8 desc co slow
         (a0 a1 a2 a3 a4 a5 a6 a7) (0 1 2 3 4 5 6 7)))
      (else
       (or (jrec-wide-ctor nf desc co slow)
           (lambda args (slow args)))))))

(define (type-factory-arity-error tag prefix args)
  (let ((nm (jch-import-name tag)))
    (jolt-arity-error-name
      (string-append
        (substring
          tag
          0
          (fx- (string-length tag) (string-length nm) 1))
        "/"
        prefix
        nm)
      (length args))))

(define type-factories-tbl
  (make-hashtable string-hash string=?))

(define (deftype-factory c)
  (let* ((tag (jclass-name c))
         (f (type-ctor
              (hashtable-ref chez-tag-desc tag #f)
              (hashtable-ref chez-record-prim-tbl tag #f)
              (lambda (args) (type-factory-arity-error tag "->" args)))))
    (jolt-with-mutex
      rec-tbl-mu
      (hashtable-set! type-factories-tbl tag f))
    f))

(define (make-deftype-class . args)
  (jolt-class-for (apply define-deftype! args)))

(define (make-deftype-ctor . args)
  (hashtable-ref
    class-ctors-tbl
    (apply define-deftype! args)
    #f))

(define (define-deftype! name-sym field-kws . rest-args)
  (let* ((tag (string-append
                (chez-current-ns)
                "."
                (symbol-t-name name-sym)))
         (kws (seq->list field-kws))
         (field-tags (if (pair? rest-args)
                         (seq->list (car rest-args))
                         '()))
         (prim-flags (list->vector
                       (map chez-field-prim-kind field-tags)))
         (desc (make-jrdesc tag kws))
         (nf (length kws))
         (ctor (type-ctor
                 desc
                 prim-flags
                 (lambda (args)
                   (if (type-ctor-takes? tag (length args))
                       (let* ((r (jrec-of-args desc prim-flags args))
                              (m (list-ref args nf))
                              (ext (list-ref args (+ nf 1)))
                              (r (if (jolt-nil? ext)
                                     r
                                     (jrec-assoc-entries r ext))))
                         (if (jolt-nil? m) r (jolt-with-meta r m)))
                       (type-factory-arity-error tag "->" args))))))
    (let ((old-desc (hashtable-ref chez-tag-desc tag #f)))
      (when old-desc (retire-type-desc! tag old-desc)))
    (jolt-with-mutex
      rec-tbl-mu
      (hashtable-set! chez-tag-desc tag desc))
    (jolt-with-mutex
      rec-tbl-mu
      (hashtable-set! chez-deftype-tag-set tag #t)
      (hashtable-set!
        chez-simple-name-tag
        (symbol-t-name name-sym)
        tag))
    (class-ctor-set! tag ctor)
    (jch-set-supers! tag '("clojure.lang.IType"))
    (let* ((metas (if (and (pair? rest-args)
                           (pair? (cdr rest-args))
                           (pair? (cddr rest-args)))
                      (seq->list (caddr rest-args))
                      '()))
           (basis (apply
                    jolt-vector
                    (let loop ((ks kws) (ms metas))
                      (if (null? ks)
                          '()
                          (let ((s (jolt-symbol
                                     #f
                                     (keyword-t-name (car ks))))
                                (m (if (pair? ms) (car ms) jolt-nil)))
                            (cons
                              (if (jolt-nil? m) s (jolt-with-meta s m))
                              (loop
                                (cdr ks)
                                (if (pair? ms) (cdr ms) '())))))))))
      (user-type-statics-merge!
        tag
        (list (cons "getBasis" (lambda () basis)))))
    (register-record-shape!
      (string-append
        (chez-current-ns)
        "/->"
        (symbol-t-name name-sym))
      kws
      field-tags
      tag)
    (let ((arg (lambda (i)
                 (if (fx>? (length rest-args) i)
                     (seq->list (list-ref rest-args i))
                     '())))
          (pad (lambda (xs d)
                 (let loop ((ks kws) (xs xs))
                   (cond
                     ((null? ks) '())
                     ((null? xs) (cons d (loop (cdr ks) '())))
                     (else (cons (car xs) (loop (cdr ks) (cdr xs)))))))))
      (declare-type-fields! tag kws (pad field-tags jolt-nil)
        (pad (arg 1) #t) (arg 3)))
    tag))

(define (make-protocol name-str methods . rest)
  (let* ((sigs (if (null? rest) (jolt-hash-map) (car rest)))
         (rest2 (if (null? rest) '() (cdr rest)))
         (doc (if (null? rest2) jolt-nil (car rest2)))
         (rest3 (if (null? rest2) '() (cdr rest2)))
         (method-map (if (null? rest3) (jolt-hash-map) (car rest3)))
         (base (jolt-hash-map proto-kw-jtype proto-kw-protocol proto-kw-name
                 (jolt-symbol jolt-nil name-str) (keyword #f "methods")
                 methods (keyword #f "sigs") sigs (keyword #f "method-map")
                 method-map)))
    (if (jolt-nil? doc)
        base
        (jolt-assoc base (keyword #f "doc") doc))))

(define defined-protocols
  (make-hashtable string-hash string=?))

(define (protocol-gen proto)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-ref defined-protocols proto #f)))

(define (register-protocol-methods! proto-name method-names)
  (let ((old-gen (jolt-with-mutex
                   rec-tbl-mu
                   (let ((g (hashtable-ref
                              defined-protocols
                              proto-name
                              #f)))
                     (hashtable-set!
                       defined-protocols
                       proto-name
                       (if g (fx+ g 1) 0))
                     g))))
    (when old-gen
      (jolt-resolve-epoch-bump!)
      (forget-protocol-declarations! proto-name old-gen)))
  (let ((ns (chez-current-ns)))
    (for-each
      (lambda (mn)
        (let ((m (if (symbol-t? mn) (symbol-t-name mn) mn)))
          (jolt-with-mutex
            rec-tbl-mu
            (hashtable-set!
              chez-protocol-methods-tbl
              (string-append ns "/" m)
              (cons proto-name m)))))
      (seq->list method-names)))
  (register-protocol-iface! proto-name)
  (chez-infer-registry-bump!)
  jolt-nil)

(define (forget-protocol-declarations! proto gen)
  (forget-protocol-tables!
    proto
    gen
    (lambda (pi) (hashtable-ref pi inline-mark #f))))

(define (forget-protocol-tables! proto gen drop?)
  (let ((dropped '()))
    (jolt-with-mutex
      rec-tbl-mu
      (vector-for-each
        (lambda (tag)
          (let ((pi (impl-table tag proto)))
            (when (and pi (drop? pi))
              (let ((methods (impl-table-methods pi)))
                (hashtable-delete!
                  (hashtable-ref type-registry tag #f)
                  proto)
                (tmi-drop! tag proto methods)
                (jolt-with-mutex
                  type-class-memo-mu
                  (hashtable-delete! type-class-memo tag))
                (drop-clones!/locked tag proto methods)
                (set! dropped
                  (cons (cons tag (cons pi methods)) dropped))))))
        (hashtable-keys type-registry)))
    (let ((retired (retired-descs))
          (iface (proto-iface-name proto)))
      (for-each
        (lambda (e)
          (let* ((tag (car e))
                 (table (cadr e))
                 (methods (cddr e))
                 (desc (or (hashtable-ref chez-tag-desc tag #f)
                           (let loop ((rs retired))
                             (cond
                               ((null? rs) #f)
                               ((string=? (cdar rs) tag) (caar rs))
                               (else (loop (cdr rs))))))))
            (when (and desc (hashtable-ref table inline-mark #f))
              (save-declared-impls! desc proto gen table))
            (when (and desc (jrdesc-ptable desc))
              (jolt-with-mutex
                rec-tbl-mu
                (jrdesc-ptable-write!/locked
                  desc
                  (map (lambda (m) (cons (known-pm-key proto m) #f))
                       methods))))
            (when desc
              (let ((supers (jch-direct-supers tag)))
                (when (member iface supers)
                  (jch-set-supers!
                    tag
                    (let loop ((ss supers) (acc '()))
                      (cond
                        ((null? ss) (reverse acc))
                        ((string=? (car ss) iface) (loop (cdr ss) acc))
                        (else (loop (cdr ss) (cons (car ss) acc)))))))))))
        dropped))
    (forget-reify-protocol! proto gen)
    (jolt-with-mutex rec-tbl-mu (registry-changed!/locked))
    (chez-infer-registry-bump!)))

(define (protocol-fresh-def! pkey pname)
  (let ((c (var-cell-lookup
             (chez-current-ns)
             (if (symbol-t? pname) (symbol-t-name pname) pname)))
        (gen (protocol-gen pkey)))
    (when (and gen
               (not (and c (not (jolt-var-unbound? (var-cell-root c))))))
      (forget-protocol-tables!
        pkey
        gen
        (lambda (pi) (not (hashtable-ref pi inline-mark #f))))))
  jolt-nil)

(define declared-impls-by-gen (make-weak-eq-hashtable))

(define (save-declared-impls! desc proto gen table)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-set!
      declared-impls-by-gen
      desc
      (cons
        (cons (cons proto gen) table)
        (hashtable-ref declared-impls-by-gen desc '())))))

(define (dropped-method desc name nargs)
  (jolt-with-mutex
    rec-tbl-mu
    (let loop ((es (hashtable-ref
                     declared-impls-by-gen
                     desc
                     '())))
      (cond
        ((null? es) #f)
        ((let ((f (hashtable-ref (cdar es) name #f)))
           (and (proc-accepts? f nargs) f)))
        (else (loop (cdr es)))))))

(define protocol-fn-gens (make-weak-eq-hashtable))

(define (protocol-fn-gen f)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-ref protocol-fn-gens f #f)))

(define (protocol-direct-impl/site proto-name method-name
         obj shim)
  (let ((g (and shim (protocol-fn-gen shim)))
        (cur (protocol-gen proto-name)))
    (if (and g cur (fx<? g cur))
        (cond
          ((jrec? obj)
           (let ((e (jolt-with-mutex
                      rec-tbl-mu
                      (let loop ((es (hashtable-ref
                                       declared-impls-by-gen
                                       (jrec-desc obj)
                                       '())))
                        (cond
                          ((null? es) #f)
                          ((and (string=? (caaar es) proto-name)
                                (fx=? (cdaar es) g))
                           (cdar es))
                          (else (loop (cdr es))))))))
             (and e (hashtable-ref e method-name #f))))
          ((jreify? obj)
           (and (reify-proto-retired-at? obj proto-name g)
                (reify-method-ref obj method-name)))
          (else #f))
        (protocol-direct-impl proto-name method-name obj))))

(define (na-kind-class-name k)
  (case k
    ((int) "[I")
    ((long) "[J")
    ((short) "[S")
    ((double) "[D")
    ((float) "[F")
    ((boolean) "[Z")
    ((byte) "[B")
    ((char) "[C")
    (else
     (cond
       ((not (string? k)) "[Ljava.lang.Object;")
       ((char=? (string-ref k 0) #\[) (string-append "[" k))
       (else (string-append "[L" k ";"))))))

(define bare-host-class-names
  (let ((h (make-hashtable string-hash string=?)))
    (for-each
      (lambda (n) (hashtable-set! h n #t))
      '("Ratio" "BigInt" "Keyword" "Symbol" "Named" "Fn" "IFn" "AFn"
        "Var" "IDeref" "PersistentVector" "APersistentVector"
        "IPersistentVector" "PersistentArrayMap" "APersistentMap"
        "IPersistentMap" "PersistentHashSet" "APersistentSet"
        "IPersistentSet" "ASeq" "ISeq" "IPersistentCollection"
        "Associative" "Sequential" "PersistentList"
        "IPersistentList" "IPersistentStack" "Map" "List" "Set"
        "Collection" "URI" "UUID" "Date" "Timestamp" "Pattern"
        "Matcher" "MatchResult" "ByteBuffer" "Instant" "Duration"
        "Period" "LocalDate" "LocalTime" "LocalDateTime"
        "ZonedDateTime" "OffsetDateTime" "OffsetTime" "ZoneId"
        "ZoneOffset" "Clock" "Year" "YearMonth" "Month" "DayOfWeek"
        "ChronoUnit" "ChronoField" "TemporalAmount" "TemporalUnit"
        "TemporalField" "Reader" "Writer" "StringReader"
        "PushbackReader" "BufferedReader" "FilterReader"
        "InputStream" "OutputStream"))
    h))

(define (canonical-host-tag type-name)
  (cond
    ((or (string=? type-name "Object")
         (string=? type-name "java.lang.Object"))
     "Object")
    ((string=? type-name "nil") type-name)
    ((or (dotted-name? type-name)
         (jch-array-class-name? type-name)
         (str-has-dollar? type-name))
     type-name)
    ((jolt-default-import-fqn type-name))
    ((and (hashtable-ref chez-simple-name-tag type-name #f)
          (not (hashtable-ref bare-host-class-names type-name #f)))
     #f)
    (else
     (let ((fqn (jch-fqn-of-simple type-name)))
       (and (not (string=? fqn type-name)) fqn)))))

(define (class-tag-in ns name)
  (canonical-host-tag
    (or (deftype-tag-of-name name)
        (and (not (dotted-name? name)) (ns-name-class ns name))
        name)))

(define (extend-tag type-name)
  (or (class-tag-in (chez-current-ns) type-name)
      (hashtable-ref chez-simple-name-tag type-name #f)
      (throw-jvm
        'IllegalArgumentException
        (string-append "Unable to resolve classname: " type-name))))

(define (register-extension! type-name proto-name . methods)
  (file-impls! (extend-tag type-name) proto-name
    (let loop ((ms methods))
      (if (null? ms)
          '()
          (cons (cons (car ms) (cadr ms)) (loop (cddr ms)))))
    #t #t)
  jolt-nil)

(define (drop-extension! type-name proto-name)
  (let ((tag (extend-tag type-name)))
    (jolt-with-mutex
      rec-tbl-mu
      (let ((old (impl-table tag proto-name)))
        (when (extend-impl-table? old)
          (hashtable-delete!
            (hashtable-ref type-registry tag #f)
            proto-name)
          (forget-impls!/locked
            tag
            proto-name
            (impl-table-methods old))
          (registry-changed!/locked)))))
  (chez-infer-registry-bump!)
  jolt-nil)

(define (register-method type-name proto-name method-name
         fn)
  (file-impls! (extend-tag type-name) proto-name
    (list (cons method-name fn)) #t #f)
  jolt-nil)

(define (impl-head-key name)
  (cond
    ((proto-key-qualified? name) name)
    ((class-tag-in (chez-current-ns) name))
    (else
     (string-append
       (jch-munge-segments (chez-current-ns))
       "."
       name))))

(define (named-type-tag type-name)
  (if (dotted-name? type-name)
      type-name
      (string-append (chez-current-ns) "." type-name)))

(define (register-inline-method type-name proto-name
         method-name fn)
  (register-protocol-method
    (named-type-tag type-name)
    (impl-head-key proto-name)
    method-name
    fn)
  jolt-nil)

(define (register-inline-protocol! type-name proto-name)
  (let ((tag (named-type-tag type-name))
        (key (impl-head-key proto-name)))
    (jolt-with-mutex
      rec-tbl-mu
      (let ((ti (or (hashtable-ref type-registry tag #f)
                    (let ((h (make-hashtable string-hash string=?)))
                      (hashtable-set! type-registry tag h)
                      h))))
        (unless (hashtable-ref ti key #f)
          (hashtable-set!
            ti
            key
            (make-hashtable string-hash string=?)))
        (hashtable-set! (hashtable-ref ti key #f) inline-mark #t)
        (registry-changed!/locked)))
    (let ((iface (proto-iface-name key)))
      (jch-declare-interface! iface)
      (jch-register-supers! tag (list iface))))
  jolt-nil)

(define (abstract-method-throw obj method-name)
  (jolt-throw
    (if (jreify-proxy? obj)
        (jolt-host-throwable
          "java.lang.UnsupportedOperationException"
          method-name)
        (jolt-host-throwable
          "java.lang.AbstractMethodError"
          (string-append "Method " (jolt-class-label obj) "/"
            (class-munge-name method-name) "() is abstract")))))

(define (object-member? name argc)
  (or (and (fx=? argc 0)
           (member
             name
             '("hashCode" "toString" "getClass" "notify" "notifyAll"
                "wait"))
           #t)
      (and (fx=? argc 1) (string=? name "equals"))))

(define (row-index row sub i)
  (let* ((m (string-length sub))
         (end (fx- (string-length row) m)))
    (let loop ((i i))
      (and (fx<=? i end)
           (if (let same? ((j 0))
                 (or (fx=? j m)
                     (and (char=?
                            (string-ref row (fx+ i j))
                            (string-ref sub j))
                          (same? (fx+ j 1)))))
               i
               (loop (fx+ i 1)))))))

(define (row-has? row name argc)
  (and row
       (row-index
         row
         (string-append " " name "/" (number->string argc) " ")
         0)
       #t))

(define (row-arities row name)
  (let ((head (string-append " " name "/")))
    (let loop ((i 0))
      (let ((at (row-index row head i)))
        (if at
            (let* ((from (fx+ at (string-length head)))
                   (to (row-index row " " from)))
              (cons (string->number (substring row from to)) (loop to)))
            '())))))

(define (row-split row sep)
  (let loop ((i 0))
    (let ((end (row-index row sep i)))
      (if end
          (cons
            (substring row i end)
            (loop (fx+ end (string-length sep))))
          (list (substring row i (string-length row)))))))

(define (row-methods row)
  (let loop ((i 1) (acc '()))
    (let ((end (and (fx<? i (string-length row))
                    (row-index row " " i))))
      (if end
          (let ((slash (row-index row "/" i)))
            (loop
              (fx+ end 1)
              (cons
                (cons
                  (substring row i slash)
                  (string->number (substring row (fx+ slash 1) end)))
                acc)))
          (reverse acc)))))

(define program-iface-rows
  (make-hashtable string-hash string=?))

(define (declare-iface-methods! iface row classes)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-set! iface-abstract-methods iface row)
    (hashtable-set!
      program-iface-rows
      iface
      (cons row classes))))

(define (iface-abstract-method? iface name argc)
  (row-has?
    (hashtable-ref iface-abstract-methods iface #f)
    name
    argc))

(define (protocol-of-key key)
  (let* ((i (proto-str-index key #\/))
         (cell (var-cell-lookup
                 (substring key 0 i)
                 (substring key (fx+ i 1) (string-length key))))
         (v (and cell (var-cell-root cell))))
    (and v (jolt-protocol-value? v) v)))

(define (protocol-sigs protocol)
  (if protocol
      (seq->list
        (jolt-seq (jolt-get protocol (keyword #f "sigs") jolt-nil)))
      '()))

(define (sig-name sig) (keyword-t-name (jolt-nth sig 0)))

(define (sig-counts sig)
  (map (lambda (args) (fx- (jolt-count args) 1))
       (seq->list
         (jolt-seq
           (jolt-get
             (jolt-nth sig 1)
             (keyword #f "arglists")
             jolt-nil)))))

(define (protocol-method key name)
  (let* ((m (class-munge-name name))
         (sig (find
                (lambda (sig)
                  (string=? m (class-munge-name (sig-name sig))))
                (protocol-sigs (protocol-of-key key)))))
    (and sig (cons (sig-name sig) (sig-counts sig)))))

(define object-class-name "java.lang.Object")

(define (object-classes n) (make-list n object-class-name))

(define declared-methods-memo
  (make-hashtable string-hash string=?))

(define (declared-methods key)
  (let* ((protocol? (proto-key-qualified? key))
         (source (if protocol?
                     (protocol-of-key key)
                     (hashtable-ref program-iface-rows key #f)))
         (kept (and source
                    (jolt-with-mutex
                      rec-tbl-mu
                      (hashtable-ref declared-methods-memo key #f)))))
    (cond
      ((not source) '())
      ((and kept (eq? (car kept) source)) (cdr kept))
      (else
       (let ((methods (if protocol?
                          (protocol-declared-methods source)
                          (definterface-methods source))))
         (jolt-with-mutex
           rec-tbl-mu
           (hashtable-set!
             declared-methods-memo
             key
             (cons source methods)))
         methods)))))

(define (protocol-declared-methods protocol)
  (apply
    append
    (map (lambda (sig)
           (let ((nm (class-munge-name (sig-name sig))))
             (map (lambda (n) (cons nm (object-classes (fx+ n 1))))
                  (sig-counts sig))))
         (protocol-sigs protocol))))

(define (definterface-methods declared)
  (let ((methods (row-methods (car declared)))
        (classes (cdr declared)))
    (if (jolt-nil? classes)
        (map (lambda (m)
               (cons (car m) (object-classes (fx+ (cdr m) 1))))
             methods)
        (map (lambda (m cs) (cons (car m) (row-split cs ",")))
             methods
             (row-split classes " ")))))

(define (program-iface-methods iface)
  (declared-methods (or (protocol-key-of-iface iface) iface)))

(define (protocol-abstract-method? key name argc)
  (let ((m (protocol-method key name)))
    (and m (memv argc (cdr m)) #t)))

(define (abstract-in-any? keys name argc)
  (and (not (object-member? name argc))
       (exists
         (lambda (k)
           (if (proto-key-qualified? k)
               (protocol-abstract-method? k name argc)
               (iface-abstract-method? k name argc)))
         keys)))

(define record-ifaces
  '("clojure.lang.IHashEq"
     "clojure.lang.IKeywordLookup"
     "clojure.lang.IObj"
     "clojure.lang.IPersistentMap"
     "java.util.Map"))

(define (tag-declared-ifaces tag)
  (let ((ti (hashtable-ref type-registry tag #f)))
    (if ti
        (filter
          (lambda (k)
            (let ((pi (hashtable-ref ti k #f)))
              (and pi (hashtable-ref pi inline-mark #f))))
          (vector->list
            (jolt-with-mutex rec-tbl-mu (hashtable-keys ti))))
        '())))

(define (tag-abstract-method? tag name argc)
  (let ((record? (hashtable-ref chez-record-type-tbl tag #f)))
    (and (not (and record? (record-class-method name argc)))
         (abstract-in-any?
           (if record?
               (append record-ifaces (tag-declared-ifaces tag))
               (tag-declared-ifaces tag))
           name
           argc))))

(define (abstract-method? obj name argc)
  (cond
    ((jrec? obj)
     (tag-abstract-method? (jrec-rtag obj) name argc))
    ((jreify? obj)
     (abstract-in-any?
       (filter
         (lambda (p) (not (reify-proto-retired? obj p)))
         (jreify-protos obj))
       name
       argc))
    (else #f)))

(define (declares-iface? obj iface)
  (cond
    ((jrec? obj)
     (and (not (jrec-record? obj)) (jrec-type-isa? obj iface)))
    ((jreify? obj) (reify-isa? obj iface))
    (else #f)))

(define (declares-protocol? obj key)
  (cond
    ((jrec? obj)
     (let ((pi (impl-table (jrec-rtag obj) key)))
       (and pi (hashtable-ref pi inline-mark #f) #t)))
    ((jreify? obj)
     (and (member key (jreify-protos obj))
          (not (reify-proto-retired? obj key))))
    (else #f)))

(define object-overridables
  " clone/0 equals/1 finalize/0 hashCode/0 toString/0 ")

(define object-finals
  " getClass/0 notify/0 notifyAll/0 wait/0 wait/1 wait/2 ")

(define (key-method-counts key name)
  (cond
    ((string=? key "Object")
     (cons '() (row-arities object-overridables name)))
    ((proto-key-qualified? key)
     (list
       (cond ((protocol-method key name) => cdr) (else '()))))
    ((hashtable-ref iface-abstract-methods key #f) =>
     (lambda (row)
       (cons
         (row-arities row name)
         (row-arities
           (hashtable-ref iface-default-methods key " ")
           name))))
    (else #f)))

(define (distinct-counts counts)
  (let loop ((cs (list-sort < counts)))
    (cond
      ((or (null? cs) (null? (cdr cs))) cs)
      ((fx=? (car cs) (cadr cs)) (loop (cdr cs)))
      (else (cons (car cs) (loop (cdr cs)))))))

(define (beneath-program-iface? heads name)
  (exists
    (lambda (h)
      (and (or (proto-key-qualified? (car h))
               (hashtable-ref jch-program-ifaces (car h) #f))
           (member name (cdr h))))
    heads))

(define (type-body-plan heads methods record?)
  (define (rows v)
    (map (lambda (r) (seq->list (jolt-seq r)))
         (seq->list (jolt-seq v))))
  (define (without xs ys) (remp (lambda (x) (memv x ys)) xs))
  (let* ((heads (rows heads))
         (own (if (jolt-truthy? record?) record-ifaces '()))
         (keys (cons "Object" (append own (map car heads)))))
    (let loop ((ms (rows methods)) (missing '()) (extra '()))
      (cond
        ((null? ms)
         (jolt-vector
           jolt-nil
           (apply jolt-vector missing)
           (apply jolt-vector extra)))
        (else
         (let* ((name (class-munge-name (caar ms)))
                (given (cdar ms))
                (counts (map (lambda (k) (key-method-counts k name)) keys))
                (known (filter values counts))
                (abstract (apply append (map car known)))
                (defaults (apply append (map cdr known)))
                (undeclared (without given (append abstract defaults))))
           (if (and (pair? undeclared)
                    (for-all values counts)
                    (or (beneath-program-iface? heads (caar ms))
                        (exists
                          (lambda (n)
                            (memv n (row-arities object-finals name)))
                          undeclared)))
               (jolt-vector
                 (string-append
                   "Can't define method not in interfaces: "
                   name)
                 (jolt-vector)
                 (jolt-vector))
               (let ((left (without
                             (without
                               (distinct-counts abstract)
                               (append given defaults))
                             (apply
                               append
                               (map (lambda (k)
                                      (car (key-method-counts k name)))
                                    own)))))
                 (loop
                   (cdr ms)
                   (if (null? left)
                       missing
                       (cons (apply jolt-vector (caar ms) left) missing))
                   (append (extra-filings heads (caar ms)) extra))))))))))

(define (extra-filings heads written)
  (fold-left
    (lambda (acc h)
      (let ((m (and (proto-key-qualified? (car h))
                    (protocol-method (car h) written))))
        (if (and m (not (member (car m) (cdr h))))
            (cons (jolt-vector (car h) (car m) written) acc)
            acc)))
    '()
    heads))

(def-var! "jolt.host" "type-body-plan" type-body-plan)

(def-var!
  "jolt.host"
  "hinted-interface-methods"
  (lambda (keys)
    (let ((ks (seq->list (jolt-seq keys))))
      (if (exists
            (lambda (k)
              (let ((declared (hashtable-ref program-iface-rows k #f)))
                (and declared (not (jolt-nil? (cdr declared))))))
            ks)
          (list->cseq
            (map (lambda (m) (apply jolt-vector m))
                 (apply append (map program-iface-methods ks))))
          jolt-nil))))

(def-var!
  "jolt.host"
  "final-class-name"
  (lambda (key)
    (if (jch-final? key) (jch-jvm-spelling key) jolt-nil)))

(def-var!
  "clojure.core"
  "__abstract-method"
  abstract-method-throw)

(define (protocol-miss-throw proto-name method-name obj)
  (when (declares-protocol? obj proto-name)
    (abstract-method-throw obj method-name))
  (throw-jvm
    'IllegalArgumentException
    (string-append "No implementation of method: :" method-name
      " of protocol: #'" proto-name " found for class: "
      (if (jolt-nil? obj)
          "nil"
          (let ((n (guard (e (#t #f)) (jolt-class-label obj))))
            (if (string? n) n "?"))))))

(define proto-host-kind-count (fx+ 16 sk-count))

(define-syntax proto-host-kind
  (syntax-rules ()
    ((_ x)
     (let ((v x))
       (cond
         ((string? v) 0)
         ((pvec? v)
          (cond
            ((jolt-map-entry? v) 2)
            ((jolt-subvec-view? v) 3)
            (else 4)))
         ((cseq? v) (fx+ 16 (cseq-kind v)))
         ((keyword? v) 1)
         ((jolt-nil? v) 10)
         ((pmap? v) (if (pmap-array? v) 5 6))
         ((jolt-lazyseq? v) 8)
         ((fixnum? v) 13)
         ((jolt-symbol? v) 11)
         ((boolean? v) 12)
         ((empty-list-t? v) 9)
         ((pset? v) 7)
         ((flonum? v) 14)
         ((char? v) 15)
         (else #f))))))

(define proto-host-vtables (make-vector 64 #f))

(define (proto-host-vtable-ref pm-key obj)
  (let ((hk (proto-host-kind obj)))
    (and hk
         (let ((tbl proto-host-vtables))
           (and (fx< pm-key (vector-length tbl))
                (let ((e (vector-ref tbl pm-key)))
                  (and e
                       (fx= (vector-ref e 0) jolt-proto-epoch)
                       (fx= (vector-ref e 1) jch-graph-epoch)
                       (vector-ref (vector-ref e 2) hk))))))))

(define (proto-host-vtable-set! pm-key hk pe ge f)
  (when (procedure? f)
    (jolt-with-mutex
      jch-cache-mutex
      (when (and (fx= pe jolt-proto-epoch)
                 (fx= ge jch-graph-epoch))
        (let* ((tbl proto-host-vtables)
               (len (vector-length tbl))
               (tbl (if (fx< pm-key len)
                        tbl
                        (let* ((nlen (fxmax (fx+ pm-key 16) (fx+ len len)))
                               (nv (make-vector nlen #f)))
                          (let loop ((i 0))
                            (when (fx< i len)
                              (vector-set! nv i (vector-ref tbl i))
                              (loop (fx+ i 1))))
                          (when jolt-mt? (memory-order-release))
                          (set! proto-host-vtables nv)
                          nv)))
               (e (vector-ref tbl pm-key)))
          (if (and e
                   (fx= (vector-ref e 0) pe)
                   (fx= (vector-ref e 1) ge))
              (begin
                (when jolt-mt? (memory-order-release))
                (vector-set! (vector-ref e 2) hk f))
              (let ((v (make-vector proto-host-kind-count #f)))
                (vector-set! v hk f)
                (let ((ne (vector pe ge v)))
                  (when jolt-mt? (memory-order-release))
                  (vector-set! tbl pm-key ne)))))))))

(define resolve-memo (make-eq-hashtable))

(define (resolve-by-host-tags proto-name method-name obj
         tags)
  (let* ((k (intern-pm-key proto-name method-name))
         (inner (hashtable-ref resolve-memo k #f))
         (e (and inner (hashtable-ref inner tags #f))))
    (if (and e
             (fx= (vector-ref e 0) jolt-proto-epoch)
             (fx= (vector-ref e 1) jch-graph-epoch))
        (let ((f (vector-ref e 2)) (hk (proto-host-kind obj)))
          (when hk
            (proto-host-vtable-set! k hk (vector-ref e 0)
              (vector-ref e 1) f))
          f)
        (let* ((ge jch-graph-epoch)
               (pe (registry-epoch))
               (f (find-tags-method tags proto-name method-name)))
          (unless f (protocol-miss-throw proto-name method-name obj))
          (let ((hk (proto-host-kind obj)))
            (when hk (proto-host-vtable-set! k hk pe ge f)))
          (when (graph-owned-tags? tags)
            (jolt-with-mutex
              jch-cache-mutex
              (when (and (fx= pe jolt-proto-epoch)
                         (fx= ge jch-graph-epoch))
                (let ((t (or (hashtable-ref resolve-memo k #f)
                             (let ((t (make-weak-eq-hashtable)))
                               (hashtable-set! resolve-memo k t)
                               t))))
                  (hashtable-set! t tags (vector pe ge f))))))
          f))))

(define (protocol-resolve proto-name method-name obj)
  (cond
    ((and (jrec? obj)
          (find-protocol-method-desc
            (jrec-desc obj)
            proto-name
            method-name)))
    ((jreify? obj)
     (or (if (declares-protocol? obj proto-name)
             (let ((f (reify-method-ref obj method-name)))
               (when (and f (jreify-layout obj))
                 (reify-vtable-set!
                   (jreify-layout obj)
                   (intern-pm-key proto-name method-name)
                   f))
               f)
             (find-tags-method
               (value-host-tags obj)
               proto-name
               method-name))
         (protocol-miss-throw proto-name method-name obj)))
    (else
     (let ((k (intern-pm-key proto-name method-name)))
       (or (proto-host-vtable-ref k obj)
           (resolve-by-host-tags
             proto-name
             method-name
             obj
             (value-host-tags obj)))))))

(define reduce-internal-ext? #f)

(define reduce-host-ext? #f)

(define reduce-core-loading? #t)

(define reduce-seq-impls '())

(define reduce-core-impls '())

(define reduce-protocols
  '("clojure.core.protocols/CollReduce"
     "clojure.core.protocols/InternalReduce"
     "clojure.core.protocols/IKVReduce"))

(define (note-reduce-impl! type-tag proto fn)
  (when (member proto reduce-protocols)
    (cond
      (reduce-core-loading?
       (if (and (string=?
                  proto
                  "clojure.core.protocols/CollReduce")
                (member
                  type-tag
                  '("Object"
                     "clojure.lang.ASeq"
                     "clojure.lang.LazySeq"
                     "clojure.lang.PersistentVector")))
           (set! reduce-seq-impls (cons fn reduce-seq-impls))
           (set! reduce-core-impls (cons fn reduce-core-impls))))
      (else
       (when (and type-tag
                  (not (hashtable-ref chez-deftype-tag-set type-tag #f)))
         (set! reduce-host-ext? #t))
       (cond
         ((string=? proto "clojure.core.protocols/IKVReduce")
          (set! jolt-reduce-kv-ext kv-reduce-ext))
         (else
          (when (string=?
                  proto
                  "clojure.core.protocols/InternalReduce")
            (set! reduce-internal-ext? #t))
          (set! jolt-reduce-ext coll-reduce-ext)))
       (let ((cv (make-vector reduce-kinds #f))
             (kv (make-vector reduce-kinds #f)))
         (when jolt-mt? (memory-order-release))
         (set! coll-reduce-verdicts cv)
         (set! kv-reduce-verdicts kv))))))

(def-var!
  "clojure.core"
  "__core-reduce-impls-done!"
  (lambda () (set! reduce-core-loading? #f) jolt-nil))

(define (reduce-impl-for proto method v any?)
  (or (cond
        ((jrec? v) (jrec-proto-method v proto method))
        ((jreify? v)
         (and (member proto (jreify-protos v))
              (not (reify-proto-retired? v proto))
              (reify-method-ref v method)))
        (else #f))
      (and any? (protocol-resolve proto method v))))

(define reduce-kinds (fx+ 7 sk-count))

(define coll-reduce-verdicts (make-vector reduce-kinds #f))

(define kv-reduce-verdicts (make-vector reduce-kinds #f))

(define-syntax reduce-kind
  (syntax-rules ()
    ((_ x)
     (cond
       ((cseq? x) (fx+ 7 (cseq-kind x)))
       ((pmap? x) (if (pmap-array? x) 0 1))
       ((pset? x) 2)
       ((jolt-lazyseq? x) 3)
       ((string? x) 4)
       ((empty-list-t? x) 5)
       ((jolt-nil? x) 6)
       (else #f)))))

(define-syntax reduce-verdict
  (syntax-rules ()
    ((_ verdicts resolve coll)
     (let ((k (reduce-kind coll))
           (vs verdicts)
           (epochs (fx+ jolt-proto-epoch jch-graph-epoch)))
       (if (not k)
           (resolve coll)
           (let ((e (vector-ref vs k)))
             (if (and e (fx=? (car e) epochs))
                 (cdr e)
                 (begin
                   (epoch-read-fence)
                   (reduce-verdict-add! vs k epochs (resolve coll))))))))))

(define (reduce-verdict-add! vs k epochs m)
  (let ((e (cons epochs m)))
    (when jolt-mt? (memory-order-release))
    (vector-set! vs k e)
    m))

(define (coll-reduce-ext coll)
  (reduce-verdict
    coll-reduce-verdicts
    coll-reduce-resolve
    coll))

(define (kv-reduce-ext coll)
  (reduce-verdict kv-reduce-verdicts kv-reduce-resolve coll))

(define (coll-reduce-resolve coll)
  (and (not (pvec? coll))
       (let ((m (reduce-impl-for
                  "clojure.core.protocols/CollReduce"
                  "coll-reduce"
                  coll
                  (or reduce-host-ext?
                      (and reduce-internal-ext?
                           (or (jrec? coll) (jreify? coll)))))))
         (cond
           ((memq m reduce-seq-impls)
            (and reduce-internal-ext? seq-reduce-internal))
           ((memq m reduce-core-impls) #f)
           (else m)))))

(define seq-reduce-internal
  (let ((run (lambda (s f init)
               (jolt-invoke
                 (protocol-resolve
                   "clojure.core.protocols/InternalReduce"
                   "internal-reduce"
                   s)
                 s
                 f
                 init))))
    (case-lambda
      ((coll f)
       (let ((s (jolt-seq coll)))
         (if (jolt-nil? s)
             (jolt-invoke f)
             (run (jolt-seq (seq-more s)) f (seq-first s)))))
      ((coll f init) (run (jolt-seq coll) f init)))))

(define (kv-reduce-resolve coll)
  (and (not (pmap? coll))
       (not (pvec? coll))
       (let ((m (reduce-impl-for
                  "clojure.core.protocols/IKVReduce"
                  "kv-reduce"
                  coll
                  reduce-host-ext?)))
         (and (not (memq m reduce-core-impls)) m))))

(def-var!
  "clojure.core"
  "__reduce-seq"
  (lambda (f init s) (reduce-seq f init (jolt-seq s))))

(def-var! "clojure.core" "__reduce1" jolt-reduce1)

(def-var! "clojure.core" "__reduce-kv1" jolt-reduce-kv1)

(def-var!
  "clojure.core"
  "__seq-reduce"
  (case-lambda
    ((coll f)
     (if reduce-internal-ext?
         (seq-reduce-internal coll f)
         (jolt-reduce1 f coll)))
    ((coll f init)
     (if reduce-internal-ext?
         (seq-reduce-internal coll f init)
         (jolt-reduce1 f init coll)))))

(def-var!
  "clojure.core"
  "__reduces-itself?"
  (lambda (coll)
    (and (or (iface-method coll "reduce" 3)
             (user-coll-reduce coll)
             (iterable-type? coll))
         #t)))

(define (protocol-dispatch1 proto-name method-name obj)
  ((protocol-resolve proto-name method-name obj) obj))

(define (protocol-dispatch2 proto-name method-name obj a)
  ((protocol-resolve proto-name method-name obj) obj a))

(define (protocol-dispatch3 proto-name method-name obj a b)
  ((protocol-resolve proto-name method-name obj) obj a b))

(define (protocol-dispatch4 proto-name method-name obj a b
         c)
  ((protocol-resolve proto-name method-name obj) obj a b c))

(define (protocol-dispatch5 proto-name method-name obj a b c
         d)
  ((protocol-resolve proto-name method-name obj) obj a b c d))

(define (protocol-dispatch proto-name method-name obj
         rest-args)
  (let ((rest (if (jolt-nil? rest-args)
                  '()
                  (seq->list rest-args))))
    (apply
      (protocol-resolve proto-name method-name obj)
      obj
      rest)))

(define (protocol-direct-impl proto-name method-name obj)
  (and (declares-protocol? obj proto-name)
       (or (if (jrec? obj)
               (find-protocol-method
                 (jrec-rtag obj)
                 proto-name
                 method-name)
               (reify-method-ref obj method-name))
           (lambda (self . args)
             (protocol-miss-throw proto-name method-name self)))))

(define (protocol-resolve-meta proto-name method-name
         meta-sym obj)
  (or (protocol-direct-impl proto-name method-name obj)
      (let ((m (jolt-meta obj)))
        (and (not (jolt-nil? m))
             (let ((f (jolt-get m meta-sym)))
               (and f (not (jolt-nil? f)) f))))
      (protocol-resolve proto-name method-name obj)))

(define jolt-pic-n 4)

(define jolt-pic-empty
  (let ((v (make-vector (+ (* jolt-pic-n 2) 1) #f)))
    (vector-set! v (* jolt-pic-n 2) -1)
    v))

(define (jolt-pic-add v d proto method obj)
  (let* ((e (registry-epoch))
         (top (* jolt-pic-n 2))
         (current? (eqv? (vector-ref v top) e)))
    (if (and current? (vector-ref v (fx- top 2)))
        (protocol-resolve proto method obj)
        (let ((f (protocol-resolve proto method obj))
              (nv (make-vector (fx+ top 1) #f)))
          (vector-set! nv 0 d)
          (vector-set! nv 1 f)
          (when current?
            (let loop ((i 2))
              (when (fx< i top)
                (vector-set! nv i (vector-ref v (fx- i 2)))
                (loop (fx+ i 1)))))
          (vector-set! nv top e)
          (when jolt-mt? (memory-order-release))
          nv))))

(define (devirt-resolve type-tag proto-name method-name obj)
  (or (find-protocol-method type-tag proto-name method-name)
      (protocol-resolve proto-name method-name obj)))

(define (devirt-cell resolve type-tag proto-name method-name
         obj)
  (let* ((e (registry-epoch))
         (c (cons e (resolve type-tag proto-name method-name obj))))
    (when jolt-mt? (memory-order-release))
    c))

(define clone-registry
  (make-hashtable string-hash string=?))

(define (register-clone type-tag proto method fn)
  (jolt-with-mutex
    rec-tbl-mu
    (let* ((ti (or (hashtable-ref clone-registry type-tag #f)
                   (let ((h (make-hashtable string-hash string=?)))
                     (hashtable-set! clone-registry type-tag h)
                     h)))
           (pi (or (hashtable-ref ti proto #f)
                   (let ((h (make-hashtable string-hash string=?)))
                     (hashtable-set! ti proto h)
                     h))))
      (hashtable-set! pi method fn)
      jolt-nil)))

(define (register-clone* type-name proto method fn)
  (register-clone (named-type-tag type-name) proto method fn))

(define (find-clone type-tag proto method)
  (let ((ti (hashtable-ref clone-registry type-tag #f)))
    (and ti
         (let ((pi (hashtable-ref ti proto #f)))
           (and pi (hashtable-ref pi method #f))))))

(define (drop-clones!/locked type-tag proto methods)
  (let* ((ti (hashtable-ref clone-registry type-tag #f))
         (pi (and ti (hashtable-ref ti proto #f))))
    (when pi
      (for-each (lambda (m) (hashtable-delete! pi m)) methods))))

(define (devirt-resolve-fl type-tag proto-name method-name
         obj)
  (or (find-clone type-tag proto-name method-name)
      (devirt-resolve type-tag proto-name method-name obj)))

(define (jrec-comparable-method v)
  (and (jrec? v) (jrec-method v "compareTo")))

(register-compare-arm!
  (lambda (a b) (and (jrec-comparable-method a) #t))
  (lambda (a b)
    (jnum->exact (jolt-invoke (jrec-comparable-method a) a b))))

(define-record-type jiterator
  (fields (mutable cur))
  (nongenerative jolt-iterator-v1))

(define (rd-collection-iterator obj)
  (if (pvec? obj)
      (let ((n (pvec-cnt obj)))
        (if (fx> n 0)
            (make-jiterator (cons 0 obj))
            (make-jiterator jolt-nil)))
      (make-jiterator (jolt-seq obj))))

(define (jiterator-as-seq obj)
  (let ((c (jiterator-cur obj)))
    (if (pair? c)
        (let ((i (car c)) (v (cdr c)))
          (if (fx< i (pvec-cnt v))
              (cseq-vec (pvec-nth-in-range v i) v i sk-chunked-seq)
              jolt-nil))
        (jolt-seq c))))

(register-seq-arm! jiterator? jiterator-as-seq)

(define iterator-seq-fills '())

(define (register-iterator-seq-fill! tags fill next)
  (for-each
    (lambda (t)
      (set! iterator-seq-fills
        (cons (list t fill next) iterator-seq-fills)))
    tags))

(define (iterator-seq-method it name)
  (or (cond
        ((jhost? it) (host-method-ref (jhost-tag it) name))
        ((fx=?
           (caar method-dispatch-arms)
           arm-priority-user-override)
         #f)
        ((jreify? it)
         (let ((m (reify-method-ref it name)))
           (and (proc-accepts? m 1) m)))
        (else (and (jrec? it) (jrec-method-arity it name 1))))
      (lambda (self)
        (record-method-dispatch self name (jolt-vector)))))

(define (iterator-seq-chunk v more)
  (let ((chunk (make-pvec v)))
    (let loop ((i (fx- (vector-length v) 1)) (next #f))
      (let ((c (make-cseqv (vector-ref v i) next sk-chunked-cons
                 jolt-nil chunk i more)))
        (if (fx=? i 0) c (loop (fx- i 1) c))))))

(define (jolt-iterator-seq it)
  (cond
    ((jiterator? it) (jiterator-as-seq it))
    ((not (or (jhost? it) (jreify? it) (jrec? it)))
     (jolt-seq it))
    (else
     (let* ((has-next? (iterator-seq-method it "hasNext"))
            (next (iterator-seq-method it "next"))
            (fill (let ((e (and (jhost? it)
                                (assoc
                                  (jhost-tag it)
                                  iterator-seq-fills))))
                    (and e (eq? (caddr e) next) (cadr e)))))
       (let chunks ()
         (if (jolt-truthy? (has-next? it))
             (jolt-make-lazy-seq
               (lambda ()
                 (let* ((buf (make-vector 32))
                        (n (or (and fill (fill it buf))
                               (let loop ((n 0))
                                 (if (and (jolt-truthy? (has-next? it))
                                          (fx<? n 32))
                                     (begin
                                       (vector-set! buf n (next it))
                                       (loop (fx+ n 1)))
                                     n))))
                        (more (chunks)))
                   (if (fx=? n 0)
                       more
                       (iterator-seq-chunk
                         (if (fx=? n 32) buf (sa-subvector buf 0 n))
                         more)))))
             jolt-nil))))))

(def-var! "clojure.core" "iterator-seq" jolt-iterator-seq)

(define (condition->message-string c)
  (if (message-condition? c)
      (let* ((m (condition-message c))
             (irr (if (irritants-condition? c)
                      (condition-irritants c)
                      '()))
             (irr (if (list? irr) irr '()))
             (who (and (who-condition? c) (condition-who c)))
             (text (if (string? m)
                       (condition-template-fill m irr)
                       (with-output-to-string (lambda () (display m))))))
        (cond
          ((symbol? who)
           (string-append (symbol->string who) ": " text))
          ((string? who) (string-append who ": " text))
          (else text)))
      (with-output-to-string (lambda () (display-condition c)))))

(define (condition-directive m i)
  (let* ((n (string-length m))
         (j (if (and (fx<? (fx+ i 1) n)
                     (char=? (string-ref m (fx+ i 1)) #\:))
                (fx+ i 2)
                (fx+ i 1)))
         (d (and (fx<? j n) (char-downcase (string-ref m j)))))
    (cond
      ((memv d '(#\s #\a)) (cons (fx+ j 1) d))
      ((eqv? d #\~) (cons (fx+ j 1) #\~))
      (else (cons (fx+ j 1) #f)))))

(define (condition-append-irritants s irr)
  (let loop ((xs irr) (acc s))
    (if (null? xs)
        acc
        (loop
          (cdr xs)
          (string-append
            acc
            " "
            (condition-irritant-string (car xs) #t))))))

(define (condition-template-fill m irr)
  (let ((n (string-length m)))
    (let scan ((i 0) (simple? #t))
      (cond
        ((fx>=? i n)
         (if simple?
             (condition-fill-simple m irr)
             (guard (e (#t (condition-append-irritants m irr)))
               (apply format m irr))))
        ((char=? (string-ref m i) #\~)
         (let ((d (condition-directive m i)))
           (scan (car d) (and simple? (cdr d) #t))))
        (else (scan (fx+ i 1) simple?))))))

(define (condition-irritant-string x readable?)
  (let ((s (if readable?
               (jolt-pr-readable x)
               (jolt-str-render-one x))))
    (if (string=? s "#object[:object]")
        (with-output-to-string (lambda () (write x)))
        s)))

(define (condition-fill-simple m irr)
  (let ((n (string-length m)))
    (let loop ((i 0) (start 0) (irr irr) (acc '()))
      (cond
        ((fx>=? i n)
         (condition-append-irritants
           (apply
             string-append
             (reverse (cons (substring m start n) acc)))
           irr))
        ((char=? (string-ref m i) #\~)
         (let* ((d (condition-directive m i))
                (next (car d))
                (kind (cdr d))
                (acc (cons (substring m start i) acc)))
           (cond
             ((eqv? kind #\~) (loop next next irr (cons "~" acc)))
             ((null? irr) (loop next next irr acc))
             (else
              (loop
                next
                next
                (cdr irr)
                (cons
                  (condition-irritant-string
                    (car irr)
                    (not (eqv? kind #\a)))
                  acc))))))
        (else (loop (fx+ i 1) start irr acc))))))

(def-var!
  "jolt.host"
  "condition-message"
  (lambda (c)
    (if (condition? c) (condition->message-string c) jolt-nil)))

(define (rd-persistent-list? obj)
  (or (pvec? obj)
      (cseq? obj)
      (empty-list-t? obj)
      (jolt-lazyseq? obj)))

(define (rd-persistent-set? obj)
  (or (pset? obj) (htable-sorted-set? obj)))

(define (rd-persistent-coll? obj)
  (or (rd-persistent-list? obj) (rd-persistent-set? obj)))

(define (rd-coll-last obj)
  (if (pvec? obj)
      (jolt-nth obj (fx- (jolt-count obj) 1))
      (let loop ((s (jolt-seq obj)))
        (let ((n (seq-step s)))
          (if (jolt-nil? n) (seq-first s) (loop n))))))

(define rd-collection-mutators
  '(("add" 1) ("addAll" 1) ("clear" 0) ("remove" 1)
     ("removeAll" 1) ("removeIf" 1) ("retainAll" 1)))

(define rd-list-mutators
  '(("add" 2) ("addAll" 2) ("set" 2) ("addFirst" 1) ("addLast" 1)
     ("removeFirst" 0) ("removeLast" 0) ("replaceAll" 1)
     ("sort" 1)))

(define (rd-mutator-in? table name argc)
  (let loop ((t table))
    (cond
      ((null? t) #f)
      ((and (string=? (caar t) name) (fx=? (cadar t) argc)) #t)
      (else (loop (cdr t))))))

(define (rd-coll-mutator? obj name argc)
  (or (and (or (rd-persistent-coll? obj)
               (eq? (dot-coll-kind obj) 'queue))
           (rd-mutator-in? rd-collection-mutators name argc))
      (and (rd-persistent-list? obj)
           (rd-mutator-in? rd-list-mutators name argc))))

(define (rd-var-meta obj)
  (let ((m (var-cell-meta obj)))
    (and m (not (jolt-nil? m)) m)))

(define (rd-var-meta-get obj key)
  (let ((m (rd-var-meta obj)))
    (if m (jolt-get m (keyword #f key) jolt-nil) jolt-nil)))

(define (rd-var-meta-flag? obj key)
  (jolt-truthy? (rd-var-meta-get obj key)))

(define (rd-args->list x)
  (let ((s (jolt-seq x)))
    (if (jolt-nil? s) '() (seq->list s))))

(define (rd-iref-method name argc)
  (cond
    ((string=? name "addWatch")
     (and (fx=? argc 2) jolt-add-watch))
    ((string=? name "removeWatch")
     (and (fx=? argc 1) jolt-remove-watch))
    ((string=? name "getWatches")
     (and (fx=? argc 0) jolt-get-watches))
    ((string=? name "notifyWatches")
     (and (fx=? argc 2) jolt-notify-watches))
    ((string=? name "setValidator")
     (and (fx=? argc 1) jolt-set-validator!))
    ((string=? name "getValidator")
     (and (fx=? argc 0) jolt-get-validator))
    (else #f)))

(define (rd-ireference-method name argc)
  (cond
    ((string=? name "alterMeta")
     (and (fx=? argc 2) rd-alter-meta))
    ((string=? name "resetMeta")
     (and (fx=? argc 1) jolt-reset-meta!))
    (else #f)))

(define (rd-alter-meta obj f args)
  (apply jolt-alter-meta! obj f (rd-args->list args)))

(define rd-extra-deref-hook #f)

(define (set-rd-extra-deref-hook! f)
  (set! rd-extra-deref-hook f))

(define (rd-deref-kind x)
  (cond
    ((or (jolt-atom? x)
         (jolt-ref? x)
         (jvol? x)
         (jolt-reduced? x))
     'ideref)
    (rd-extra-deref-hook (rd-extra-deref-hook x))
    (else #f)))

(define (rd-derefable? x) (and (rd-deref-kind x) #t))

(define rd-realized-hook #f)

(define (set-rd-realized-hook! f) (set! rd-realized-hook f))

(define (rd-realized x)
  (and rd-realized-hook
       (let ((r (rd-realized-hook x)))
         (and (boolean? r) (list r)))))

(define (rd-blocking-derefable? x)
  (eq? 'iblocking (rd-deref-kind x)))

(define (rd-ideref-method x name argc)
  (cond
    ((string=? name "deref")
     (and (or (fx=? argc 0)
              (and (fx=? argc 2) (rd-blocking-derefable? x)))
          jolt-deref))
    ((string=? name "get") (and (fx=? argc 0) jolt-deref))
    ((string=? name "getAsBoolean")
     (and (fx=? argc 0) rd-deref-as-boolean))
    ((string=? name "getAsInt")
     (and (fx=? argc 0) rd-deref-as-int))
    ((string=? name "getAsLong")
     (and (fx=? argc 0) rd-deref-as-long))
    ((string=? name "getAsDouble")
     (and (fx=? argc 0) rd-deref-as-double))
    (else #f)))

(define (rd-deref-as-boolean x)
  (jolt-boolean (jolt-deref x)))

(define (rd-deref-as-int x) (jolt-int-cast (jolt-deref x)))

(define (rd-deref-as-long x)
  (jolt-long-cast (jolt-deref x)))

(define (rd-deref-as-double x) (jolt-double (jolt-deref x)))

(define (own-deref-method x argc)
  (let ((m (iface-method x "deref" argc)))
    (and m
         (or (not (procedure? m))
             (bitwise-bit-set? (procedure-arity-mask m) argc))
         m)))

(define (rd-atom-method name argc)
  (cond
    ((string=? name "swap")
     (and (memv argc '(1 2 3 4)) rd-atom-swap))
    ((string=? name "swapVals")
     (and (memv argc '(1 2 3 4)) rd-atom-swap-vals))
    ((string=? name "reset") (and (fx=? argc 1) jolt-reset!))
    ((string=? name "resetVals")
     (and (fx=? argc 1) jolt-reset-vals!))
    ((string=? name "compareAndSet")
     (and (fx=? argc 2) jolt-compare-and-set!))
    (else #f)))

(define (rd-spread-tail args)
  (if (fx=? (length args) 4)
      (cons
        (car args)
        (cons
          (cadr args)
          (cons (caddr args) (rd-args->list (cadddr args)))))
      args))

(define (rd-atom-swap a . args)
  (apply jolt-swap! a (rd-spread-tail args)))

(define (rd-atom-swap-vals a . args)
  (apply jolt-swap-vals! a (rd-spread-tail args)))

(define (rd-ref-method name argc)
  (cond
    ((string=? name "set") (and (fx=? argc 1) jolt-ref-set))
    ((string=? name "compareTo")
     (and (fx=? argc 1) rd-ref-compare-to))
    ((string=? name "invoke") rd-ref-invoke)
    ((or (string=? name "call") (string=? name "run"))
     (and (fx=? argc 0) rd-ref-invoke))
    ((string=? name "alter") (and (fx=? argc 2) rd-ref-alter))
    ((string=? name "commute")
     (and (fx=? argc 2) rd-ref-commute))
    ((string=? name "touch") (and (fx=? argc 0) rd-ref-touch))
    ((string=? name "getMinHistory")
     (and (fx=? argc 0) jolt-ref-min-history))
    ((string=? name "setMinHistory")
     (and (fx=? argc 1) jolt-ref-min-history))
    ((string=? name "getMaxHistory")
     (and (fx=? argc 0) jolt-ref-max-history))
    ((string=? name "setMaxHistory")
     (and (fx=? argc 1) jolt-ref-max-history))
    ((string=? name "getHistoryCount")
     (and (fx=? argc 0) jolt-ref-history-count))
    ((string=? name "trimHistory")
     (and (fx=? argc 0) rd-ref-trim-history))
    (else #f)))

(define (rd-ref-alter r f args)
  (apply jolt-alter r f (rd-args->list args)))

(define (rd-ref-commute r f args)
  (apply jolt-commute r f (rd-args->list args)))

(define (rd-ref-invoke r . args) (apply jolt-invoke r args))

(define (rd-ref-compare-to r x)
  (cond
    ((jolt-ref? x) (jolt-ref-compare r x))
    ((jolt-nil? x)
     (jolt-throw
       (jolt-host-throwable
         "java.lang.NullPointerException"
         jolt-nil)))
    (else (jolt-cast-throw x "clojure.lang.Ref"))))

(define (rd-ref-touch r) (jolt-ensure r) jolt-nil)

(define (rd-ref-trim-history r) jolt-nil)

(define (rd-multifn-method obj method-name rest)
  (cond
    ((string=? method-name "addMethod")
     (jolt-with-mutex
       mm-tbl-mu
       (hashtable-set!
         (jolt-multifn-methods obj)
         (car rest)
         (cadr rest))
       (mm-epoch-bump!))
     obj)
    ((string=? method-name "removeMethod")
     (jolt-with-mutex
       mm-tbl-mu
       (hashtable-delete! (jolt-multifn-methods obj) (car rest))
       (mm-epoch-bump!))
     obj)
    ((string=? method-name "getMethod")
     (or (hashtable-ref (jolt-multifn-methods obj) (car rest) #f)
         jolt-nil))
    ((and (null? rest) (string=? method-name "getMethodTable"))
     (let* ((tbl (jolt-multifn-methods obj))
            (kv (jolt-with-mutex
                  mm-tbl-mu
                  (let-values (((ks vs) (hashtable-entries tbl)))
                    (cons ks vs))))
            (ks (car kv))
            (vs (cdr kv)))
       (let loop ((i 0) (m (jolt-hash-map)))
         (if (fx>=? i (vector-length ks))
             m
             (loop
               (fx+ i 1)
               (jolt-assoc1 m (vector-ref ks i) (vector-ref vs i)))))))
    ((and (null? rest) (string=? method-name "toString"))
     (jolt-str-render-one obj))
    (else (dispatch-miss obj method-name rest))))

(define record-class-methods
  (make-hashtable string-hash string=?))

(for-each
  (lambda (e)
    (hashtable-set!
      record-class-methods
      (car e)
      (cons
        (cdr e)
        (hashtable-ref record-class-methods (car e) '()))))
  (let ((value-at (lambda (r k) (jolt-get r k jolt-nil)))
        (count (lambda (r) (jolt-count r)))
        (refuse (lambda (r . _)
                  (throw-jvm 'UnsupportedOperationException jolt-nil))))
    (list (cons* "valAt" 1 value-at)
     (cons* "valAt" 2 (lambda (r k d) (jolt-get r k d)))
     (cons* "assoc" 2 (lambda (r k v) (jolt-assoc1 r k v)))
     (cons* "without" 1 (lambda (r k) (jolt-dissoc r k)))
     (cons*
       "containsKey"
       1
       (lambda (r k) (jolt-truthy? (jolt-contains? r k))))
     (cons*
       "entryAt"
       1
       (lambda (r k)
         (if (jolt-truthy? (jolt-contains? r k))
             (make-map-entry k (value-at r k))
             jolt-nil)))
     (cons* "cons" 1 (lambda (r x) (jolt-conj1 r x)))
     (cons* "equiv" 1 (lambda (r x) (jolt= r x)))
     (cons* "count" 0 count)
     (cons* "seq" 0 (lambda (r) (jolt-seq r)))
     (cons*
       "empty"
       0
       (lambda (r)
         (throw-jvm
           'UnsupportedOperationException
           (string-append
             "Can't create empty: "
             (jolt-class-label r)))))
     (cons* "iterator" 0 (lambda (r) (rd-collection-iterator r)))
     (cons* "hasheq" 0 (lambda (r) (jolt-hasheq r)))
     (cons* "meta" 0 (lambda (r) (jolt-meta r)))
     (cons* "withMeta" 1 (lambda (r m) (jolt-with-meta r m)))
     (cons* "size" 0 count)
     (cons* "isEmpty" 0 (lambda (r) (eqv? 0 (jolt-count r))))
     (cons* "get" 1 value-at)
     (cons*
       "containsValue"
       1
       (lambda (r v)
         (and (jolt-truthy? v)
              (exists
                (lambda (x) (jolt= v x))
                (seq->list (jolt-vals r))))))
     (cons*
       "keySet"
       0
       (lambda (r)
         (apply jolt-hash-set (seq->list (jolt-keys r)))))
     (cons* "values" 0 (lambda (r) (jolt-vals r)))
     (cons*
       "entrySet"
       0
       (lambda (r) (apply jolt-hash-set (seq->list (jolt-seq r)))))
     (cons* "getLookupThunk" 1 (lambda (r k) jolt-nil))
     (cons* "put" 2 refuse) (cons* "remove" 1 refuse)
     (cons* "putAll" 1 refuse) (cons* "clear" 0 refuse))))

(define (record-class-method name argc)
  (cond
    ((assv argc (hashtable-ref record-class-methods name '())) =>
     cdr)
    (else #f)))

(define (jrec-dot-method x name nargs)
  (or (jrec-method-arity x name nargs)
      (and (jrec-record? x)
           (record-class-method name (fx- nargs 1)))))

(define (rd-jrec-method obj name rest)
  (let ((nargs (fx+ 1 (length rest))))
    (cond
      ((jrec-dot-method obj name nargs) =>
       (lambda (f) (invoke-declared-method f obj name rest)))
      ((and (null? rest) (jrec-bare-field obj name)) =>
       (lambda (k) (jrec-lookup obj k jolt-nil)))
      ((and (null? rest) (string=? name "toString"))
       (jolt-str-one obj))
      ((and (null? rest) (string=? name "hashCode"))
       (jolt-java-hashcode obj))
      ((and (fx=? nargs 2) (string=? name "equals"))
       (if (jrec-record? obj)
           (jolt-dot-equals obj (car rest))
           (eq? obj (car rest))))
      ((dropped-method (jrec-desc obj) name nargs) =>
       (lambda (f) (apply jolt-invoke f obj rest)))
      (else (dispatch-miss obj name rest)))))

(define (proxy-class-method? obj name argc)
  (or (jreify-delegate obj)
      (let ((name (class-munge-name name)))
        (exists
          (lambda (key)
            (let ((counts (key-method-counts key name)))
              (or (not counts)
                  (memv argc (car counts))
                  (memv argc (cdr counts)))))
          (jreify-protos obj)))))

(define (rd-reify-method obj method-name rest rest-args)
  (let ((f (reify-method-ref obj method-name))
        (d (jreify-delegate obj))
        (proxy? (jreify-proxy? obj)))
    (cond
      ((and f
            (or (proc-accepts? f (fx+ 1 (length rest)))
                (and proxy?
                     (proxy-class-method? obj method-name (length rest)))))
       (invoke-declared-method f obj method-name rest))
      ((and (not proxy?)
            (null? rest)
            (string=? method-name "meta"))
       (jolt-meta obj))
      ((and (not proxy?)
            (pair? rest)
            (null? (cdr rest))
            (string=? method-name "withMeta"))
       (jolt-with-meta obj (car rest)))
      ((and d (null? rest) (string=? method-name "toString"))
       (let* ((s (record-method-dispatch d method-name rest-args))
              (cn (jolt-class-label d))
              (generic (and (string? cn) (string-append cn "@"))))
         (if (and generic
                  (string? s)
                  (>= (string-length s) (string-length generic))
                  (string=?
                    (substring s 0 (string-length generic))
                    generic))
             (string-append
               (jolt-class-label obj)
               "@"
               (jolt-identity-hex obj))
             s)))
      (d (record-method-dispatch d method-name rest-args))
      ((and abstract-class-method-hook
            (abstract-class-method-hook obj method-name)) =>
       (lambda (m) (apply m obj rest)))
      (else (dispatch-miss obj method-name rest)))))

(define (rd-iterator-has-next? obj)
  (let ((c (jiterator-cur obj)))
    (cond
      ((pair? c) (fx< (car c) (pvec-cnt (cdr c))))
      ((cseq? c) #t)
      ((or (jolt-nil? c) (empty-list-t? c)) #f)
      (else
       (let ((s (jolt-seq c)))
         (jiterator-cur-set! obj s)
         (not (jolt-nil? s)))))))

(define (rd-iterator-next obj)
  (let ((c (jiterator-cur obj)))
    (cond
      ((pair? c)
       (let ((i (car c)) (v (cdr c)))
         (if (fx< i (pvec-cnt v))
             (let ((el (pvec-nth-in-range v i)))
               (set-car! c (fx+ i 1))
               el)
             (throw-jvm 'NoSuchElementException jolt-nil))))
      ((cseq? c)
       (let ((v (cseq-first c)) (t (cseq-tail c)))
         (jiterator-cur-set!
           obj
           (cond
             ((cseq? t) t)
             ((jolt-nil? t) jolt-nil)
             ((jolt-lazyseq? t) t)
             ((empty-list-t? t) jolt-nil)
             ((cseq-cvec c) (cseq-cvec-more c #f))
             (else (jolt-rest c))))
         v))
      ((or (jolt-nil? c) (empty-list-t? c))
       (throw-jvm 'NoSuchElementException jolt-nil))
      (else
       (let ((s (jolt-seq c)))
         (if (jolt-nil? s)
             (begin
               (jiterator-cur-set! obj jolt-nil)
               (throw-jvm 'NoSuchElementException jolt-nil))
             (let ((v (jolt-first s)))
               (jiterator-cur-set! obj (jolt-rest s))
               v)))))))

(define (rd-iterator-method obj method-name rest)
  (cond
    ((string=? method-name "hasNext")
     (rd-iterator-has-next? obj))
    ((string=? method-name "next") (rd-iterator-next obj))
    ((and (string=? method-name "remove") (null? rest))
     (throw-jvm 'UnsupportedOperationException jolt-nil))
    ((and (string=? method-name "forEachRemaining")
          (pair? rest))
     (let ((f (car rest)))
       (let loop ()
         (if (rd-iterator-has-next? obj)
             (begin
               (jolt-fi-call f "accept" (rd-iterator-next obj))
               (loop))
             jolt-nil))))
    (else (dispatch-miss obj method-name rest))))

(define (rd-keyword-method obj method-name rest)
  (cond
    ((and (null? rest)
          (or (string=? method-name "sym")
              (string=? method-name "-sym")))
     (jolt-symbol (keyword-t-ns obj) (keyword-t-name obj)))
    ((and (null? rest) (string=? method-name "getName"))
     (keyword-t-name obj))
    ((and (null? rest) (string=? method-name "getNamespace"))
     (or (keyword-t-ns obj) jolt-nil))
    ((and (null? rest) (string=? method-name "toString"))
     (string-append
       ":"
       (if (keyword-t-ns obj)
           (string-append (keyword-t-ns obj) "/")
           "")
       (keyword-t-name obj)))
    ((and (null? rest) (string=? method-name "hashCode"))
     (java-keyword-hash obj))
    ((and (pair? rest)
          (null? (cdr rest))
          (string=? method-name "equals"))
     (eq? obj (car rest)))
    ((and (string=? method-name "compareTo")
          (pair? rest)
          (null? (cdr rest)))
     (rd-own-kind-compare
       obj
       (car rest)
       keyword-t?
       "clojure.lang.Keyword"))
    ((string=? method-name "invoke")
     (apply jolt-invoke obj rest))
    ((and (string=? method-name "applyTo")
          (pair? rest)
          (null? (cdr rest)))
     (apply jolt-invoke obj (seq->list (jolt-seq (car rest)))))
    (else (dispatch-miss obj method-name rest))))

(define (jolt-receiver-cast-fail x cls)
  (if (jolt-nil? x)
      (throw-jvm 'NullPointerException jolt-nil)
      (jolt-checkcast-fail x cls)))

(define (rd-own-kind-compare obj o own? cls)
  (if (own? o)
      (jolt-compare obj o)
      (jolt-receiver-cast-fail o cls)))

(define (rd-symbol-method obj method-name rest)
  (cond
    ((and (null? rest) (string=? method-name "getName"))
     (symbol-t-name obj))
    ((and (null? rest) (string=? method-name "getNamespace"))
     (or (symbol-t-ns obj) jolt-nil))
    ((and (null? rest) (string=? method-name "toString"))
     (string-append
       (if (symbol-t-ns obj)
           (string-append (symbol-t-ns obj) "/")
           "")
       (symbol-t-name obj)))
    ((and (pair? rest)
          (null? (cdr rest))
          (string=? method-name "equals"))
     (jolt=2 obj (car rest)))
    ((and (null? rest) (string=? method-name "hashCode"))
     (java-symbol-hash (symbol-t-name obj) (symbol-t-ns obj)))
    ((and (string=? method-name "compareTo")
          (pair? rest)
          (null? (cdr rest)))
     (rd-own-kind-compare
       obj
       (car rest)
       symbol-t?
       "clojure.lang.Symbol"))
    ((string=? method-name "invoke")
     (apply jolt-invoke obj rest))
    ((and (string=? method-name "applyTo")
          (pair? rest)
          (null? (cdr rest)))
     (apply jolt-invoke obj (seq->list (jolt-seq (car rest)))))
    (else (dispatch-miss obj method-name rest))))

(define (rd-namespace-method obj method-name rest)
  (cond
    ((and (null? rest)
          (member method-name '("name" "-name" "getName")))
     (jolt-symbol #f (jns-name obj)))
    ((and (null? rest) (string=? method-name "toString"))
     (jns-name obj))
    ((and (string=? method-name "findInternedVar")
          (pair? rest)
          (null? (cdr rest)))
     (let* ((sym (car rest))
            (c (and (symbol-t? sym)
                    (not (symbol-t-ns sym))
                    (var-cell-lookup (jns-name obj) (symbol-t-name sym)))))
       (if (and c
                (var-cell-defined? c)
                (not (ns-cell-class-mapping? c)))
           c
           jolt-nil)))
    (else (dispatch-miss obj method-name rest))))

(define (rd-var-method obj method-name rest)
  (cond
    ((and (null? rest)
          (or (string=? method-name "ns")
              (string=? method-name "-ns")))
     (intern-ns! (var-cell-ns obj)))
    ((and (null? rest)
          (or (string=? method-name "sym")
              (string=? method-name "-sym")))
     (jolt-symbol #f (var-cell-name obj)))
    ((and (null? rest) (string=? method-name "toSymbol"))
     (jolt-symbol (var-cell-ns obj) (var-cell-name obj)))
    ((and (null? rest) (string=? method-name "toString"))
     (string-append
       "#'"
       (var-cell-ns obj)
       "/"
       (var-cell-name obj)))
    ((begin
       (when (eq? (var-cell-dyn-bound? obj) 'lazy)
         (jolt-force-lazy-cell! obj))
       #f)
     #f)
    ((and (null? rest) (string=? method-name "getRawRoot"))
     (var-cell-root obj))
    ((string=? method-name "invoke")
     (apply jolt-invoke obj rest))
    ((and (string=? method-name "applyTo")
          (pair? rest)
          (null? (cdr rest)))
     (apply jolt-invoke obj (seq->list (jolt-seq (car rest)))))
    ((and (null? rest) (string=? method-name "isMacro"))
     (var-cell-macro? obj))
    ((and (null? rest) (string=? method-name "isBound"))
     (jolt-var-bound-one? obj))
    ((and (null? rest) (string=? method-name "hasRoot"))
     (not (jolt-var-unbound? (var-cell-root obj))))
    ((and (null? rest) (string=? method-name "isDynamic"))
     (var-cell-dynamic? obj))
    ((and (null? rest) (string=? method-name "isPublic"))
     (not (rd-var-meta-flag? obj "private")))
    ((and (null? rest) (string=? method-name "getTag"))
     (rd-var-meta-get obj "tag"))
    ((and (null? rest)
          (or (string=? method-name "deref")
              (string=? method-name "get")))
     (var-cell-deref obj))
    ((and (string=? method-name "getThreadBinding")
          (null? rest))
     (jolt-var-thread-binding obj))
    ((and (string=? method-name "setDynamic")
          (or (null? rest) (null? (cdr rest))))
     (var-cell-dynamic?-set!
       obj
       (if (pair? rest) (jolt-truthy? (car rest)) #t))
     obj)
    ((and (null? rest) (string=? method-name "setMacro"))
     (jolt-alter-meta! obj jolt-assoc jolt-kw-var-macro #t)
     jolt-nil)
    ((and (string=? method-name "bindRoot")
          (pair? rest)
          (null? (cdr rest)))
     (jolt-alter-var-root obj (lambda (_) (car rest)))
     (var-cell-macro-flag! obj #f)
     (when (rd-var-meta obj)
       (jolt-alter-meta! obj jolt-dissoc2 jolt-kw-var-macro))
     jolt-nil)
    ((and (string=? method-name "alterRoot")
          (fx=? (length rest) 2))
     (apply
       jolt-alter-var-root
       obj
       (car rest)
       (rd-args->list (cadr rest))))
    ((and (string=? method-name "unbindRoot") (null? rest))
     (var-root-set!
       obj
       (make-jolt-var-unbound
         (var-cell-ns obj)
         (var-cell-name obj)))
     jolt-nil)
    ((and (string=? method-name "set")
          (pair? rest)
          (null? (cdr rest)))
     (jolt-set-var! obj (car rest)))
    ((and (string=? method-name "fn") (null? rest))
     (let ((v (var-cell-deref obj)))
       (if (jolt-ifn-value? v)
           v
           (jolt-throw
             (jolt-host-throwable
               "java.lang.ClassCastException"
               (string-append
                 "class "
                 (guard (c (#t "?")) (jolt-class-label v))
                 " cannot be cast to class clojure.lang.IFn"))))))
    (else (dispatch-miss obj method-name rest))))

(define (rd-char-method obj method-name rest)
  (cond
    ((and (null? rest) (string=? method-name "toString"))
     (string obj))
    ((and (null? rest) (string=? method-name "charValue")) obj)
    ((and (null? rest) (string=? method-name "hashCode"))
     (char->integer obj))
    ((and (pair? rest)
          (null? (cdr rest))
          (string=? method-name "equals"))
     (and (char? (car rest)) (char=? obj (car rest))))
    ((and (string=? method-name "compareTo")
          (pair? rest)
          (null? (cdr rest)))
     (let ((o (car rest)))
       (cond
         ((or (char? o) (jsurr? o))
          (- (char->integer obj) (char-or-unit->integer o)))
         (else (jolt-compare-to-fail o "java.lang.Character")))))
    (else (dispatch-miss obj method-name rest))))

(define (rd-boolean-method obj method-name rest)
  (cond
    ((and (string=? method-name "booleanValue") (null? rest))
     obj)
    ((and (null? rest) (string=? method-name "toString"))
     (jolt-str-one obj))
    ((and (null? rest) (string=? method-name "hashCode"))
     (jolt-hash obj))
    ((and (pair? rest)
          (null? (cdr rest))
          (string=? method-name "equals"))
     (eq? obj (car rest)))
    ((and (string=? method-name "compareTo")
          (pair? rest)
          (null? (cdr rest)))
     (if (boolean? (car rest))
         (jolt-compare obj (car rest))
         (jolt-compare-to-fail (car rest) "java.lang.Boolean")))
    (else (dispatch-miss obj method-name rest))))

(define (rd-vector-compare-to v o)
  (cond
    ((pvec? o) (jolt-compare v o))
    ((user-vector? o) (pvec-compare-to v o))
    ((jolt-nil? o)
     (throw-jvm
       'NullPointerException
       (jolt-null-invoke
         "clojure.lang.IPersistentVector.count()"
         "v")))
    (else
     (jolt-cast-throw o "clojure.lang.IPersistentVector"))))

(define (rd-coll-mutator-call obj method-name rest)
  (jutil-check-bulk-arg! method-name rest)
  (let ((empty? (jolt-nil? (jolt-seq obj))))
    (cond
      ((string=? method-name "removeIf")
       (jutil-need-arg (car rest))
       (if (and (not empty?)
                (let loop ((s (jolt-seq obj)))
                  (and (not (jolt-nil? s))
                       (or (jolt-truthy?
                             (jolt-fi-call
                               (car rest)
                               "test"
                               (seq-first s)))
                           (loop (seq-step s))))))
           (throw-jvm 'UnsupportedOperationException jolt-nil)
           #f))
      ((string=? method-name "replaceAll")
       (jutil-need-arg (car rest))
       (if empty?
           jolt-nil
           (throw-jvm 'UnsupportedOperationException jolt-nil)))
      ((not empty?)
       (throw-jvm 'UnsupportedOperationException jolt-nil))
      ((or (string=? method-name "removeFirst")
           (string=? method-name "removeLast"))
       (throw-jvm 'NoSuchElementException jolt-nil))
      ((string=? method-name "sort") jolt-nil)
      (else
       (throw-jvm 'UnsupportedOperationException jolt-nil)))))

(define (rd-util-equals? a b)
  (or (eq? a b) (objects-equals? a b)))

(define (rd-java-sequential? x)
  (or (pvec? x)
      (cseq? x)
      (empty-list-t? x)
      (jolt-lazyseq? x)
      (rd-instance-of? "clojure.lang.Sequential" x)))

(define (rd-java-list? x)
  (or (jutil-list? x)
      (rd-java-sequential? x)
      (rd-java-kind? x '(ralist list) "java.util.List")))

(define (rd-java-kind? x kinds cname)
  (if (jhost? x)
      (and (memq (jutil-any-kind x) kinds) #t)
      (rd-instance-of? cname x)))

(define (jolt-dot-equals obj o)
  (cond
    ((htable-sorted? obj)
     (sc-cce-false (lambda () (rd-coll-equals? obj o))))
    ((and (pvec? obj)
          (or (jrec? o) (jreify? o))
          (not (user-vector? o))
          (rd-instance-of? "java.util.List" o))
     (and (eqv? (jolt-java-hashcode o) (jolt-java-hashcode obj))
          (rd-coll-equals? obj o)))
    (else (rd-coll-equals? obj o))))

(define (abstract-coll-equals? obj o)
  (let* ((map? (rd-java-map? obj)) (asked (if map? o obj)))
    (define (same?)
      (or (and (jutil-sorted? obj)
               (jutil-sorted? o)
               (jutil-listed-alike? obj o))
          (if map?
              (rd-same-entries? obj o rd-util-equals?)
              (rd-same-members? obj o))))
    (and (if map? (rd-java-map? o) (rd-java-set? o))
         (let ((n (jutil-size obj)))
           (and (= n (jutil-size o))
                (or (eqv? n 0)
                    (if (or (pmap? asked) (pset? asked))
                        (same?)
                        (false-on-throw
                          '("java.lang.ClassCastException"
                             "java.lang.NullPointerException")
                          same?))))))))

(define (abstract-list-equals? v o)
  (and (or (pvec? o)
           (rd-java-kind? o '(ralist list) "java.util.List"))
       (rd-coll-equals? v o)))

(define (rd-coll-equals? obj o)
  (cond
    ((or (jrec-record? obj)
         (pmap? obj)
         (htable-sorted-map? obj)
         (and (jhost? obj) (rd-java-map? obj)))
     (and (rd-java-map? o)
          (= (jolt-count obj) (jolt-count o))
          (rd-same-entries? obj o rd-util-equals?)))
    ((or (pset? obj)
         (htable-sorted-set? obj)
         (and (jhost? obj) (rd-java-set? obj)))
     (and (rd-java-set? o)
          (= (jolt-count obj) (jolt-count o))
          (rd-same-members? obj o)))
    ((and (pvec? obj) (pvec? o))
     (let ((n (jolt-count obj)))
       (and (= n (jolt-count o))
            (let loop ((i 0))
              (or (= i n)
                  (and (rd-util-equals? (jolt-nth obj i) (jolt-nth o i))
                       (loop (+ i 1))))))))
    ((or (pvec? obj)
         (cseq? obj)
         (empty-list-t? obj)
         (jolt-lazyseq? obj)
         (jolt-queue? obj)
         (and (jhost? obj)
              (rd-java-kind? obj '(ralist list) "java.util.List")))
     (and (if (jolt-queue? obj)
              (rd-java-sequential? o)
              (rd-java-list? o))
          (let loop ((a (jolt-seq obj)) (b (jolt-seq o)))
            (cond
              ((jolt-nil? a) (jolt-nil? b))
              ((jolt-nil? b) #f)
              (else
               (and (rd-util-equals? (jolt-first a) (jolt-first b))
                    (loop (jolt-next a) (jolt-next b))))))))
    (else (if (jolt= obj o) #t #f))))

(define (rd-java-map? x)
  (or (pmap? x)
      (htable-sorted-map? x)
      (rd-java-kind? x '(map) "java.util.Map")))

(define (rd-java-set? x)
  (or (pset? x)
      (htable-sorted-set? x)
      (rd-java-kind? x '(set entries) "java.util.Set")))

(define (rd-set-has? set x)
  (rd-set-holds? jolt-contains? set x))

(define (rd-set-holds? has? set x)
  (or (jolt-truthy? (has? set x))
      (and (flonum? x)
           (not (= x x))
           (let loop ((s (jolt-seq set)))
             (and (not (jolt-nil? s))
                  (or (eq? (jolt-first s) x) (loop (jolt-next s))))))))

(define (rd-same-members? set o)
  (let ((has? (rd-op-for
                set
                jolt-contains-arms
                jolt-contains?)))
    (rd-every? (lambda (x) (rd-set-holds? has? set x)) o)))

(define (rd-same-entries? m o same?)
  (let ((ref (rd-op-for o jolt-get-arms jolt-get)))
    (rd-every?
      (lambda (e)
        (rd-maps-to? ref o (jolt-nth e 0 jolt-nil)
          (jolt-nth e 1 jolt-nil) same?))
      m)))

(define (rd-op-for coll arms op)
  (let ((arm (and (jhost? coll)
                  (find (lambda (arm) ((car arm) coll)) arms))))
    (if arm (cdr arm) op)))

(define (rd-every? pred c)
  (if (jutil-any-kind c)
      (for-all pred (jutil-coll-elems c))
      (let loop ((s (jolt-seq c)))
        (or (jolt-nil? s)
            (and (pred (jolt-first s)) (loop (jolt-next s)))))))

(define rd-no-value (list 'no-value))

(define (rd-maps-to? ref o k v same?)
  (if (or (jrec? o) (jreify? o))
      (and (jolt-truthy? (jolt-contains? o k))
           (same? v (jolt-get o k jolt-nil)))
      (let ((w (ref o k rd-no-value)))
        (and (not (eq? w rd-no-value)) (same? v w)))))

(define (jrec-bare-field obj name)
  (let ((k (jrec-member-field obj (keyword #f name))))
    (and k
         (not (class-nullary-method? (jrec-rtag obj) name))
         k)))

(define (record-method-dispatch-base obj method-name
         rest-args)
  (let ((rest (method-rest-args->list rest-args)))
    (cond
      ((jolt-multifn? obj)
       (rd-multifn-method obj method-name rest))
      ((jrec? obj) (rd-jrec-method obj method-name rest))
      ((jreify? obj) =>
       (lambda (_)
         (rd-reify-method obj method-name rest rest-args)))
      ((string? obj) (jolt-string-method method-name obj rest))
      ((jiterator? obj) (rd-iterator-method obj method-name rest))
      ((and (null? rest) (string=? method-name "iterator"))
       (rd-collection-iterator obj))
      ((keyword-t? obj) (rd-keyword-method obj method-name rest))
      ((symbol-t? obj) (rd-symbol-method obj method-name rest))
      ((and (or (var-cell? obj) (jolt-builtin-ireference? obj))
            (rd-ireference-method method-name (length rest))) =>
       (lambda (f) (apply f obj rest)))
      ((jns? obj) (rd-namespace-method obj method-name rest))
      ((and (jolt-iref-watchable? obj)
            (rd-iref-method method-name (length rest))) =>
       (lambda (f) (apply f obj rest)))
      ((and (jolt-atom? obj)
            (rd-atom-method method-name (length rest))) =>
       (lambda (f) (apply f obj rest)))
      ((and (jolt-ref? obj)
            (rd-ref-method method-name (length rest))) =>
       (lambda (f) (apply f obj rest)))
      ((and (jvol? obj)
            (string=? method-name "reset")
            (fx=? (length rest) 1))
       (jolt-vreset! obj (car rest)))
      ((and (rd-derefable? obj)
            (rd-ideref-method obj method-name (length rest))) =>
       (lambda (f) (apply f obj rest)))
      ((var-cell? obj) (rd-var-method obj method-name rest))
      ((condition? obj)
       (cond
         ((throwable-method obj method-name rest) => car)
         (else (dispatch-miss obj method-name rest))))
      ((char? obj) (rd-char-method obj method-name rest))
      ((boolean? obj) (rd-boolean-method obj method-name rest))
      ((and (string=? method-name "getFirst")
            (rd-persistent-list? obj))
       (let ((s (jolt-seq obj)))
         (if (jolt-nil? s)
             (throw-jvm 'NoSuchElementException jolt-nil)
             (seq-first s))))
      ((and (string=? method-name "getLast")
            (rd-persistent-list? obj))
       (if (jolt-nil? (jolt-seq obj))
           (throw-jvm 'NoSuchElementException jolt-nil)
           (rd-coll-last obj)))
      ((and (string=? method-name "reversed")
            (rd-persistent-list? obj))
       (let ((items (reverse (seq->list (jolt-seq obj)))))
         (cond
           ((pvec? obj) (apply jolt-vector items))
           ((null? items) jolt-empty-list)
           (else (list->cseq items)))))
      ((rd-coll-mutator? obj method-name (length rest))
       (rd-coll-mutator-call obj method-name rest))
      ((and (null? rest) (string=? method-name "toString"))
       (jolt-str-one obj))
      ((and (null? rest) (string=? method-name "hashCode"))
       (if (or (cseq? obj) (empty-list-t? obj) (jolt-lazyseq? obj))
           (jolt-java-hashcode obj)
           (jolt-hash obj)))
      ((and (pair? rest)
            (null? (cdr rest))
            (string=? method-name "equals"))
       (jolt-dot-equals obj (car rest)))
      ((and (null? rest)
            (string=? method-name "isRealized")
            (rd-realized obj)) =>
       car)
      ((string=? method-name "__methodImplCache") jolt-nil)
      (else (dispatch-miss obj method-name rest)))))

(define class-ext-fallback-hook #f)

(define (set-class-ext-fallback-hook! f)
  (set! class-ext-fallback-hook f))

(define abstract-class-method-hook #f)

(define (set-abstract-class-method-hook! f)
  (set! abstract-class-method-hook f))

(define iface-default-hook #f)

(define (set-iface-default-hook! f)
  (set! iface-default-hook f))

(define enum-method-hook #f)

(define (set-enum-method-hook! f) (set! enum-method-hook f))

(define (object-method-fallback method-name)
  (define (of-arity argc f)
    (lambda (o . args)
      (if (fx=? (length args) argc)
          (apply f o args)
          (no-method-throw method-name o (length args)))))
  (cond
    ((string=? method-name "hashCode")
     (of-arity 0 (lambda (o) (->num (jolt-identity-hasheq o)))))
    ((string=? method-name "equals")
     (of-arity 1 (lambda (o x) (eq? o x))))
    ((string=? method-name "toString")
     (of-arity
       0
       (lambda (o)
         (string-append
           (jolt-class-label o)
           "@"
           (jolt-identity-hex o)))))
    ((string=? method-name "getClass")
     (of-arity 0 (lambda (o) (jolt-class o))))
    (else #f)))

(define (respelled-method obj name nargs)
  (let* ((munged (class-munge-name name))
         (nm (find
               (lambda (n)
                 (and (not (string=? n name))
                      (string=? (class-munge-name n) munged)))
               (cond
                 ((jrec? obj) (type-method-names (jrec-rtag obj)))
                 ((jreify? obj) (reify-method-names obj))
                 (else '()))))
         (f (and nm
                 (if (jrec? obj)
                     (find-method-any-protocol-arity
                       (jrec-rtag obj)
                       nm
                       (fx+ nargs 1))
                     (reify-method-ref obj nm)))))
    (and f (proc-accepts? f (fx+ nargs 1)) f)))

(define value-class-methods
  (list
    (list
      "meta"
      0
      "clojure.lang.IMeta"
      (lambda (o) (jolt-meta o)))
    (list
      "withMeta"
      1
      "clojure.lang.IObj"
      (lambda (o m) (jolt-with-meta o m)))
    (list
      "alterMeta"
      2
      "clojure.lang.IReference"
      (lambda (o f args)
        (apply jolt-alter-meta! o f (rd-args->list args))))
    (list
      "resetMeta"
      1
      "clojure.lang.IReference"
      (lambda (o m) (jolt-reset-meta! o m)))
    (list
      "hasheq"
      0
      "clojure.lang.IHashEq"
      (lambda (o) (jolt-hasheq o)))
    (list
      "drop"
      1
      "clojure.lang.IDrop"
      (lambda (o n) (jolt-nthnext o n)))
    (list
      "keyIterator"
      0
      "clojure.lang.IMapIterable"
      (lambda (o) (rd-collection-iterator (jolt-keys o))))
    (list
      "valIterator"
      0
      "clojure.lang.IMapIterable"
      (lambda (o) (rd-collection-iterator (jolt-vals o))))
    (list
      "call"
      0
      "clojure.lang.AFn"
      (lambda (o) (jolt-invoke o)))
    (list
      "run"
      0
      "clojure.lang.AFn"
      (lambda (o) (jolt-invoke o) jolt-nil))))

(define (value-class-method obj name argc)
  (let ((row (assoc name value-class-methods)))
    (and row
         (fx=? argc (cadr row))
         (not (jrec? obj))
         (not (jreify? obj))
         (jolt-truthy? (instance-check (caddr row) obj))
         (cadddr row))))

(define (dispatch-miss obj method-name args)
  (let ((d (or (and enum-method-hook
                    (enum-method-hook obj method-name (length args)))
               (and iface-default-hook
                    (iface-default-hook obj method-name (length args))))))
    (if d
        (apply d obj args)
        (let ((f (and class-ext-fallback-hook
                      (class-ext-fallback-hook obj method-name))))
          (cond
            (f (apply jolt-invoke f obj args))
            ((lazy-shims-method! method-name)
             (record-method-dispatch
               obj
               method-name
               (apply jolt-vector args)))
            ((lib-method-autoload-key obj method-name) =>
             (lambda (key)
               (parameterize ((lib-member-retrying key))
                 (record-method-dispatch
                   obj
                   method-name
                   (apply jolt-vector args)))))
            ((value-class-method obj method-name (length args)) =>
             (lambda (m) (apply m obj args)))
            ((and (not (jolt-nil? obj))
                  (object-method-fallback method-name)) =>
             (lambda (m) (apply m obj args)))
            ((respelled-method obj method-name (length args)) =>
             (lambda (m) (apply jolt-invoke m obj args)))
            ((abstract-method? obj method-name (length args))
             (abstract-method-throw obj method-name))
            (else (no-method-throw method-name obj (length args))))))))

(define (no-method-throw method-name obj . maybe-argc)
  (let* ((argc (if (null? maybe-argc) 0 (car maybe-argc)))
         (dashed? (and (> (string-length method-name) 1)
                       (char=? (string-ref method-name 0) #\-)))
         (bare (if dashed?
                   (substring method-name 1 (string-length method-name))
                   method-name)))
    (cond
      ((jolt-nil? obj)
       (throw-jvm
         'NullPointerException
         (string-append
           (if (and dashed? (fx=? argc 0))
               "Cannot read field \""
               "Cannot invoke \"")
           (if (fx=? argc 0) bare method-name)
           "\" because the target is null")))
      ((fx=? argc 0)
       (throw-jvm
         'IllegalArgumentException
         (string-append
           "No matching field found: "
           (class-munge-name bare)
           " for class "
           (guard (e (#t "?")) (jolt-class-label obj)))))
      (else
       (throw-jvm
         'IllegalArgumentException
         (string-append "No matching method " (class-munge-name method-name)
           " found taking " (number->string argc) " args for class "
           (guard (e (#t "?")) (jolt-class-label obj))))))))

(define (fi-lambda? f)
  (and (jhost? f)
       (let ((t (jhost-tag f)))
         (and (string? t)
              (fx>? (string-length t) 10)
              (char=? (string-ref t 0) #\f)
              (char=? (string-ref t 2) #\-)
              (char=? (string-ref t 9) #\:)
              (string=? (substring t 0 10) "fi-lambda:")))))

(define (fi-lambda-proc f) (vector-ref (jhost-state f) 0))

(define jolt-fi-call
  (case-lambda
    ((f method)
     (cond
       ((procedure? f) (jolt-invoke f))
       ((iface-method f method 1)
        (record-method-dispatch f method jolt-nil))
       ((fi-lambda? f) ((fi-lambda-proc f)))
       (else (jolt-invoke f))))
    ((f method a)
     (cond
       ((procedure? f) (jolt-invoke1 f a))
       ((iface-method f method 2)
        (record-method-dispatch f method (list->cseq (list a))))
       ((fi-lambda? f) ((fi-lambda-proc f) a))
       (else (jolt-invoke1 f a))))
    ((f method a b)
     (cond
       ((procedure? f) (jolt-invoke2 f a b))
       ((iface-method f method 3)
        (record-method-dispatch f method (list->cseq (list a b))))
       ((fi-lambda? f) ((fi-lambda-proc f) a b))
       (else (jolt-invoke2 f a b))))
    ((f method . args)
     (cond
       ((procedure? f) (apply jolt-invoke f args))
       ((iface-method f method (fx+ 1 (length args)))
        (record-method-dispatch
          f
          method
          (if (null? args) jolt-nil (list->cseq args))))
       ((fi-lambda? f) (apply (fi-lambda-proc f) args))
       (else (apply jolt-invoke f args))))))

(define (rd-instance-of? cname x)
  (and (not (procedure? x))
       (jolt-truthy? (instance-check cname x))))

(define (rd-ifn? f)
  (or (procedure? f)
      (keyword? f)
      (jolt-map? f)
      (jolt-set? f)
      (jolt-vector? f)
      (and (not (jolt-nil? f))
           (jch-isa? (jolt-cast-class-name f) "clojure.lang.IFn"))))

(define (rd-consumer-arg? f)
  (or (procedure? f)
      (rd-instance-of? "java.util.function.Consumer" f)
      (rd-ifn? f)))

(define (rd-for-each-elements obj f)
  (let loop ((s (jolt-seq obj)))
    (if (jolt-nil? s)
        (list jolt-nil)
        (begin
          (jolt-fi-call f "accept" (seq-first s))
          (loop (seq-step s))))))

(define (rd-for-each-entries obj f)
  (let loop ((s (jolt-seq obj)))
    (if (jolt-nil? s)
        (list jolt-nil)
        (let ((e (seq-first s)))
          (jolt-fi-call f "accept" (jolt-nth e 0) (jolt-nth e 1))
          (loop (seq-step s))))))

(define (jolt-map-for-each m f)
  (unless (or (jolt-nil? f)
              (rd-ifn? f)
              (rd-instance-of? "java.util.function.BiConsumer" f))
    (jolt-checkcast-fail f "java.util.function.BiConsumer"))
  (cond
    ((and (jolt-map? m) (not (jolt-nil? m)))
     (when (jolt-nil? f)
       (throw-jvm 'NullPointerException jolt-nil))
     (car (rd-for-each-entries m f)))
    (else
     (record-method-dispatch
       m
       "forEach"
       (list->cseq (list f))))))

(define rd-map-mutators
  '(("put" 2) ("putAll" 1) ("clear" 0) ("remove" 1)))

(define rd-map-default-names
  '(("getOrDefault" 2) ("containsValue" 1) ("remove" 2) ("putIfAbsent" 2)
     ("replace" 2) ("replace" 3) ("replaceAll" 1) ("compute" 2)
     ("computeIfAbsent" 2) ("computeIfPresent" 2) ("merge" 3)))

(define rd-to-array-into-hook #f)

(define rd-map-default-hook #f)

(define rd-list-iterator-hook #f)

(define rd-sub-list-hook #f)

(define (set-rd-coll-hooks! to-array map-default
         list-iterator sub-list)
  (set! rd-list-iterator-hook list-iterator)
  (set! rd-sub-list-hook sub-list)
  (set! rd-to-array-into-hook to-array)
  (set! rd-map-default-hook map-default))

(def-var! "jolt.host" "map-for-each" jolt-map-for-each)

(define dot-coll-kind-arms '())

(define (register-dot-coll-kind! pred kind)
  (set! dot-coll-kind-arms
    (cons (cons pred kind) dot-coll-kind-arms)))

(define (dot-coll-kind obj)
  (cond
    ((jrec? obj) #f)
    ((jolt-vector? obj) 'vec)
    ((pmap? obj) 'map)
    ((pset? obj) 'set)
    ((empty-list-t? obj) 'empty-list)
    ((cseq? obj) (if (cseq-list? obj) 'list 'seq))
    ((jolt-lazyseq? obj) 'lazy)
    ((htable-sorted-map? obj) 'smap)
    ((htable-sorted-set? obj) 'sset)
    (else
     (let loop ((as dot-coll-kind-arms))
       (cond
         ((null? as) #f)
         (((caar as) obj) (cdar as))
         (else (loop (cdr as))))))))

(define dck-seq '(list empty-list seq lazy))

(define dck-list '(vec list empty-list seq lazy))

(define dck-stack '(vec list empty-list queue))

(define dck-assoc '(vec map smap))

(define dck-coll
  '(vec set sset list empty-list seq lazy queue))

(define dck-all (cons* 'map 'smap dck-coll))

(define-syntax dot-coll-kind-fast
  (syntax-rules ()
    ((_ obj)
     (cond
       ((pvec? obj) 'vec)
       ((pmap? obj) 'map)
       ((pset? obj) 'set)
       (else (dot-coll-kind obj))))))

(define-syntax dot-coll-has!
  (syntax-rules ()
    ((_ obj name args kinds)
     (let ((k (dot-coll-kind-fast obj)))
       (when (and k (not (memq k kinds)))
         (no-method-throw name obj (length args)))))))

(define-syntax dot-coll-builtin!
  (syntax-rules ()
    ((_ obj name args kinds)
     (let ((k (dot-coll-kind-fast obj)))
       (cond
         ((not k) #f)
         ((memq k kinds) #t)
         (else (no-method-throw name obj (length args))))))))

(define (dot-coll-core name . args)
  (apply jolt-invoke (var-deref "clojure.core" name) args))

(define-syntax dot-is?
  (syntax-rules ()
    ((_ name n s c ...)
     (and (or (fx=? n c) ...) (string=? name s)))))

(define (dot-coll-method obj name args)
  (dot-coll-method/n obj name args (length args)))

(define (dot-coll-method/n obj name args n)
  (cond
    ((dot-is? name n "count" 0) (list (jolt-count obj)))
    ((dot-is? name n "seq" 0) (list (jolt-seq obj)))
    ((dot-is? name n "iterator" 0)
     (list (rd-collection-iterator obj)))
    ((dot-is? name n "nth" 1 2)
     (dot-coll-has! obj name args '(vec))
     (list (apply jolt-nth obj args)))
    ((dot-is? name n "get" 1)
     (let ((k (dot-coll-kind-fast obj)))
       (cond
         ((eq? k 'queue) (no-method-throw name obj (length args)))
         ((memq k dck-list) (list (jolt-nth obj (car args))))
         (else (list (apply jolt-get obj args))))))
    ((dot-is? name n "valAt" 1 2)
     (dot-coll-has! obj name args dck-assoc)
     (list (apply jolt-get obj args)))
    ((dot-is? name n "containsKey" 1)
     (dot-coll-has! obj name args dck-assoc)
     (list (jolt-contains? obj (car args))))
    ((dot-is? name n "contains" 1)
     (dot-coll-has! obj name args dck-coll)
     (list
       (cond
         ((pset? obj) (rd-set-has? obj (car args)))
         ((htable-sorted-set? obj) (jolt-contains? obj (car args)))
         (else (if (dot-coll-index-of obj (car args) #f) #t #f)))))
    ((dot-is? name n "size" 0) (list (jolt-count obj)))
    ((dot-is? name n "isEmpty" 0) (list (jolt-empty? obj)))
    ((dot-is? name n "forEach" 1)
     (let ((f (car args)))
       (cond
         ((jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
         ((rd-consumer-arg? f) (rd-for-each-elements obj f))
         ((and (jolt-map? obj)
               (rd-instance-of? "java.util.function.BiConsumer" f))
          (rd-for-each-entries obj f))
         ((jolt-map? obj) (no-method-throw name obj 1))
         (else
          (jolt-reflect-cast-fail f "java.util.function.Consumer")))))
    ((dot-is? name n "hashCode" 0)
     (list (jolt-java-hashcode obj)))
    ((dot-is? name n "cons" 1)
     (list (jolt-conj obj (car args))))
    ((or (dot-is? name n "assoc" 2) (dot-is? name n "assocN" 2))
     (dot-coll-has!
       obj
       name
       args
       (if (string=? name "assoc") dck-assoc '(vec)))
     (list (jolt-assoc obj (car args) (cadr args))))
    ((dot-is? name n "assocEx" 2)
     (dot-coll-has! obj name args '(map smap))
     (if (jolt-truthy? (jolt-contains? obj (car args)))
         (throw-jvm 'RuntimeException "Key already present")
         (list (jolt-assoc obj (car args) (cadr args)))))
    ((dot-is? name n "without" 1)
     (dot-coll-has! obj name args '(map smap))
     (list (jolt-dissoc obj (car args))))
    ((dot-is? name n "disjoin" 1)
     (dot-coll-has! obj name args '(set sset))
     (list (jolt-disj obj (car args))))
    ((dot-is? name n "pop" 0)
     (dot-coll-has! obj name args dck-stack)
     (list (jolt-pop obj)))
    ((dot-is? name n "peek" 0)
     (dot-coll-has! obj name args dck-stack)
     (list (jolt-peek obj)))
    ((dot-is? name n "equiv" 1)
     (list (if (jolt= obj (car args)) #t #f)))
    ((dot-is? name n "asTransient" 0)
     (dot-coll-has! obj name args '(vec map set))
     (list (jolt-transient-new obj)))
    ((dot-is? name n "meta" 0) (list (jolt-meta obj)))
    ((dot-is? name n "withMeta" 1)
     (list (jolt-with-meta obj (car args))))
    ((and (fx=? n 0)
          (jolt-map-entry? obj)
          (or (string=? name "key") (string=? name "getKey")))
     (list (jolt-nth obj 0)))
    ((and (fx=? n 0)
          (jolt-map-entry? obj)
          (or (string=? name "val") (string=? name "getValue")))
     (list (jolt-nth obj 1)))
    ((and (jolt-map? obj)
          (or (dot-is? name n "keySet" 0)
              (dot-is? name n "values" 0)
              (dot-is? name n "entrySet" 0)))
     (list (persistent-map-view obj name)))
    ((and (dot-is? name n "spliterator" 0)
          persistent-spliterator-hook)
     (list (persistent-spliterator-hook obj)))
    ((dot-is? name n "reduce" 1 2)
     (unless (rd-instance-of?
               (if (pair? (cdr args))
                   "clojure.lang.IReduceInit"
                   "clojure.lang.IReduce")
               obj)
       (no-method-throw name obj n))
     (list
       (if (pair? (cdr args))
           (jolt-reduce (car args) (cadr args) obj)
           (jolt-reduce (car args) obj))))
    ((dot-is? name n "entryAt" 1)
     (dot-coll-has! obj name args dck-assoc)
     (list (dot-coll-core "find" obj (car args))))
    ((and (dot-is? name n "setValue" 1) (jolt-map-entry? obj))
     (throw-jvm 'UnsupportedOperationException jolt-nil))
    ((or (dot-is? name n "indexOf" 1)
         (dot-is? name n "lastIndexOf" 1))
     (and (dot-coll-builtin! obj name args dck-list)
          (list
            (or (dot-coll-index-of
                  obj
                  (car args)
                  (string=? name "lastIndexOf"))
                -1))))
    ((dot-is? name n "subList" 2)
     (and (dot-coll-builtin! obj name args dck-list)
          (list
            (if (and rd-sub-list-hook (not (pvec? obj)))
                (rd-sub-list-hook
                  obj
                  (jolt-lazyseq? obj)
                  (car args)
                  (cadr args))
                (dot-coll-core
                  "subvec"
                  (if (pvec? obj) obj (dot-coll-core "vec" obj))
                  (car args)
                  (cadr args))))))
    ((dot-is? name n "toArray" 0 1)
     (and (dot-coll-builtin! obj name args dck-coll)
          (list
            (if (or (null? args) (not rd-to-array-into-hook))
                (dot-coll-core "to-array" obj)
                (rd-to-array-into-hook obj (car args))))))
    ((and (jolt-map? obj)
          (rd-mutator-in? rd-map-mutators name n))
     (throw-jvm 'UnsupportedOperationException jolt-nil))
    ((and rd-map-default-hook
          (jolt-map? obj)
          (rd-mutator-in? rd-map-default-names name n))
     (list (apply (rd-map-default-hook name n) obj args)))
    ((dot-is? name n "empty" 0)
     (and (dot-coll-builtin! obj name args dck-all)
          (list (dot-coll-core "empty" obj))))
    ((dot-is? name n "hasheq" 0) (list (jolt-hasheq obj)))
    ((dot-is? name n "kvreduce" 2)
     (and (dot-coll-builtin! obj name args dck-assoc)
          (list (jolt-reduce-kv (car args) (cadr args) obj))))
    ((dot-is? name n "first" 0)
     (and (dot-coll-builtin! obj name args dck-seq)
          (list (jolt-first obj))))
    ((dot-is? name n "next" 0)
     (and (dot-coll-builtin! obj name args dck-seq)
          (list (jolt-next obj))))
    ((dot-is? name n "more" 0)
     (and (dot-coll-builtin! obj name args dck-seq)
          (list (jolt-rest obj))))
    ((dot-is? name n "rseq" 0)
     (and (dot-coll-builtin! obj name args '(vec sset smap))
          (list (jolt-rseq obj))))
    ((dot-is? name n "containsAll" 1)
     (and (dot-coll-builtin! obj name args dck-coll)
          (list (dot-coll-contains-all? obj (car args)))))
    ((and (dot-is? name n "listIterator" 0 1)
          rd-list-iterator-hook)
     (and (dot-coll-builtin! obj name args dck-list)
          (list
            (rd-list-iterator-hook obj (dot-coll-kind-fast obj) args))))
    ((dot-is? name n "compareTo" 1)
     (and (dot-coll-builtin! obj name args '(vec))
          (list (rd-vector-compare-to obj (car args)))))
    (else #f)))

(define (dot-coll-index-of coll x last?)
  (let loop ((s (jolt-seq coll)) (i 0) (found #f))
    (cond
      ((jolt-nil? s) found)
      ((let ((e (seq-first s))) (or (eq? e x) (jolt=2 e x)))
       (if last? (loop (seq-step s) (fx+ i 1) i) i))
      (else (loop (seq-step s) (fx+ i 1) found)))))

(define (dot-coll-contains-all? coll c)
  (jutil-need-coll c)
  (let ((queue? (eq? (dot-coll-kind-fast coll) 'queue)))
    (define (has? x)
      (cond
        ((pset? coll) (rd-set-has? coll x))
        ((htable-sorted-set? coll)
         (jolt-truthy? (jolt-contains? coll x)))
        (else (dot-coll-index-of coll x #f))))
    (let loop ((s (jolt-seq c)))
      (cond
        ((jolt-nil? s) (not queue?))
        ((has? (seq-first s)) (or queue? (loop (seq-step s))))
        (else (and queue? (loop (seq-step s))))))))

(define method-dispatch-arms '())

(define (register-method-arm! priority arm)
  (set! method-dispatch-arms
    (let ins ((as method-dispatch-arms))
      (cond
        ((null? as) (list (cons priority arm)))
        ((< priority (caar as)) (cons (cons priority arm) as))
        (else (cons (car as) (ins (cdr as))))))))

(define arm-priority-user-override 1)

(define arm-priority-getclass 5)

(define arm-priority-monitor 5)

(define arm-priority-string 6)

(define arm-priority-regex 7)

(define arm-priority-dotform 30)

(define arm-priority-date 40)

(define arm-priority-file 41)

(define arm-priority-htable 43)

(define arm-priority-host-type 44)

(define arm-priority-agent 45)

(define arm-priority-bigdec 46)

(define arm-priority-float 47)

(define (record-method-dispatch obj method-name rest-args)
  (when (jolt-nil? obj)
    (no-method-throw
      method-name
      obj
      (if (jolt-nil? rest-args) 0 (jolt-count rest-args))))
  (cond
    ((and (jrec? obj)
          (not (fx=?
                 (caar method-dispatch-arms)
                 arm-priority-user-override))
          (method-rest-args-empty? rest-args)
          (jrec-dash-field-index obj method-name)) =>
     (lambda (slot) (jrec-field-ref obj slot)))
    (else
     (let loop ((as method-dispatch-arms))
       (if (null? as)
           (record-method-dispatch-base obj method-name rest-args)
           (let ((r ((cdar as) obj method-name rest-args)))
             (if (eq? r 'pass) (loop (cdr as)) r)))))))

(define (jrec-field-site-make) (box #f))

(define (jrec-own-field site obj k)
  (let ((c (unbox site)))
    (if (and c (jrec? obj) (eq? (jrec-desc obj) (car c)))
        (jrec-field-ref obj (cdr c))
        (let ((slot (and (jrec? obj)
                         (not (eq? k jolt-deftype-kw))
                         (jrec-field-index obj k))))
          (if slot
              (begin
                (set-box! site (cons (jrec-desc obj) slot))
                (jrec-field-ref obj slot))
              (jrec-field obj k))))))

(define (jrec-own-slot-layout? obj k i n)
  (and (jrec? obj)
       (not (eq? k jolt-deftype-kw))
       (fx=? (jrdesc-nfields (jrec-desc obj)) n)
       (eqv? (jrec-field-index obj k) i)))

(define (jrec-self-site-fill! site obj layout)
  (let ((len (vector-length layout)))
    (let loop ((j 0))
      (cond
        ((fx=? j len) (set-box! site (jrec-desc obj)) #t)
        ((jrec-own-slot-layout?
           obj
           (vector-ref layout j)
           (vector-ref layout (fx+ j 1))
           (vector-ref layout (fx+ j 2)))
         (loop (fx+ j 3)))
        (else #f)))))

(define (jrec-own-slot-miss site obj k i n)
  (if (jrec-own-slot-layout? obj k i n)
      (begin
        (set-box! site (jrec-desc obj))
        (jrec-field-ref obj i))
      (jrec-field obj k)))

(define (jrec-own-slot-set-miss! site obj k i n v)
  (let ((c (unbox site)))
    (cond
      ((and (pair? c) (jrec? obj) (eq? (jrec-desc obj) (car c)))
       (jrec-own-slot-store! obj i (cdr c) v))
      ((jrec-own-slot-layout? obj k i n)
       (let* ((flags (vector-ref (jrdesc-ifc-of obj) 15))
              (kind (and flags
                         (fx< i (vector-length flags))
                         (vector-ref flags i))))
         (set-box!
           site
           (if kind (cons (jrec-desc obj) kind) (jrec-desc obj)))
         (jrec-own-slot-store! obj i kind v)))
      (else (jolt-set-field! obj k v)))))

(define (jrec-own-slot-store! obj i kind v)
  (let ((v2 (jrec-prim-coerce kind v)))
    (jrec-field-set! obj i v2)
    v2))

(define (jrec-slot-read obj k i n) (jrec-field obj k))

(define (jrec-slot-write! obj k i n v)
  (jolt-set-field! obj k v))

(def-var! "clojure.core" "__deftype-slot" jrec-slot-read)

(def-var!
  "clojure.core"
  "__deftype-mutable-slot"
  jrec-slot-read)

(def-var!
  "clojure.core"
  "__deftype-slot-set!"
  jrec-slot-write!)

(define (jrec-field-place obj i)
  (if (fx<=? (jrdesc-nfields (jrec-desc obj)) jrec-inline-max)
      (fx+ 4 i)
      (fx- -1 i)))

(define (jrec-place-ref o p)
  (jrec-field-ref o (if (fx<? p 0) (fx- -1 p) (fx- p 4))))

(define (jrec-field-site-ref site obj method-name)
  (let ((c (unbox site)))
    (if (and c
             (jrec? obj)
             (eq? (jrec-desc obj) (car c))
             (not (fx=?
                    (caar method-dispatch-arms)
                    arm-priority-user-override)))
        (jrec-place-ref obj (cdr c))
        (let ((slot (and (jrec? obj)
                         (not (fx=?
                                (caar method-dispatch-arms)
                                arm-priority-user-override))
                         (jrec-dash-field-index obj method-name))))
          (if slot
              (begin
                (set-box!
                  site
                  (cons (jrec-desc obj) (jrec-field-place obj slot)))
                (jrec-field-ref obj slot))
              (record-method-dispatch obj method-name (jolt-vector)))))))

(define (method-rest-args->list rest-args)
  (cond
    ((jolt-nil? rest-args) '())
    ((and (pvec? rest-args)
          (fx=?
            (pvec-cnt rest-args)
            (vector-length (pvec-tail rest-args))))
     (vector->list (pvec-tail rest-args)))
    (else (seq->list rest-args))))

(define (method-rest-args-empty? rest-args)
  (cond
    ((jolt-nil? rest-args) #t)
    ((pvec? rest-args) (fx=? 0 (pvec-cnt rest-args)))
    (else (jolt-nil? (jolt-seq rest-args)))))

(register-method-arm!
  arm-priority-string
  (lambda (obj method-name rest-args)
    (if (string? obj)
        (jolt-string-method
          method-name
          obj
          (method-rest-args->list rest-args))
        'pass)))

(register-method-arm!
  arm-priority-getclass
  (lambda (obj method-name rest-args)
    (if (and (string=? method-name "getClass")
             (method-rest-args-empty? rest-args))
        (jolt-class obj)
        'pass)))

(define (declared-hash-method? name)
  (or (string=? name "hashCode") (string=? name "hasheq")))

(define (invoke-declared-method f obj name rest)
  (if (and (null? rest) (declared-hash-method? name))
      (call-declared-hash f obj)
      (apply jolt-invoke f obj rest)))

(set-str-tostring-hook!
  (lambda (v)
    (cond
      ((and (jrec? v) (methods-tostring (jrec-methods v))) =>
       (lambda (f)
         (if (fx=?
               (caar method-dispatch-arms)
               arm-priority-user-override)
             (record-method-dispatch v "toString" jolt-nil)
             (f v))))
      (else #f))))

(define reify-method-slot-memo-cap 32)

(define (reify-method-slot-miss slots name)
  (let ((i (hashtable-ref (vector-ref slots 0) name #f))
        (memo (vector-ref slots 1)))
    (jolt-with-mutex
      reify-shape-mu
      (when (fx<?
              (hashtable-size memo)
              reify-method-slot-memo-cap)
        (hashtable-set! memo name i)))
    i))

(define (reify-method-ref obj name)
  (and (jreify? obj)
       (let* ((m (jreify-methods obj))
              (site? (vector? (car m)))
              (slots (if site? (car m) (jreify-env obj)))
              (i (hashtable-ref (vector-ref slots 1) name 'uncached))
              (i (if (eq? i 'uncached)
                     (reify-method-slot-miss slots name)
                     i)))
         (cond
           (i (vector-ref (cdr m) i))
           (site? #f)
           (else (reify-inherited-hook obj name))))))

(define (reify-method-names obj)
  (let ((slots (car (jreify-methods obj))))
    (vector->list
      (hashtable-keys
        (if (vector? slots) (vector-ref slots 0) slots)))))

(define (reify-core-method x name)
  (let* ((m (jreify-methods x))
         (slots (if (vector? (car m)) (car m) (jreify-env x)))
         (memo (vector-ref slots 2))
         (i (if (eqv? (car memo) jch-graph-epoch)
                (hashtable-ref (cdr memo) name 'uncached)
                'uncached))
         (i (if (eq? i 'uncached)
                (reify-core-slot-miss x slots name)
                i)))
    (cond
      ((fixnum? i) (vector-ref (cdr m) i))
      ((eq? i 'inherited) (reify-inherited-hook x name))
      (else i))))

(define (reify-core-slot-miss x slots name)
  (let* ((epoch (jch-epoch))
         (i (hashtable-ref (vector-ref slots 0) name #f))
         (i (cond
              ((or i (not (vector? (car (jreify-methods x)))))
               (and (reify-implements-core? x name) (or i 'inherited)))
              (else
               (abstract-core-method
                 name
                 #f
                 (lambda (i) (reify-isa? x i)))))))
    (jolt-with-mutex
      reify-shape-mu
      (when (not (eqv? (car (vector-ref slots 2)) epoch))
        (let ((fresh (cons epoch (make-weak-eq-hashtable))))
          (memory-order-release)
          (vector-set! slots 2 fresh)))
      (let ((memo (cdr (vector-ref slots 2))))
        (when (fx<?
                (hashtable-size memo)
                reify-method-slot-memo-cap)
          (hashtable-set! memo name i))))
    i))

(define (reify-implements-core? x name)
  (let ((ifaces (hashtable-ref core-method-ifaces name #f)))
    (or (not ifaces)
        (exists (lambda (i) (reify-isa? x i)) ifaces)
        (exists
          (lambda (p)
            (and (not (proto-key-qualified? p)) (not (jch-known? p))))
          (jreify-protos x)))))

(define reify-inherited-hook (lambda (obj name) #f))

(define (set-reify-inherited-hook! f)
  (set! reify-inherited-hook f))

(define (reify-isa? x iface)
  (let ((d (reify-declares-class? (jreify-protos x) iface)))
    (cond
      ((eq? d #t) #t)
      ((and d (not (jreify-proxy? x))) #t)
      (else (reify-class-isa? x iface)))))

(define (reify-delegate obj)
  (and (jreify? obj) (jreify-delegate obj)))

(define (jreify-proxy? x)
  (and (jreify? x)
       (or (and (jreify-delegate x) #t)
           (and (not (vector? (car (jreify-methods x))))
                (reify-class-isa? x "clojure.lang.IProxy")))))

(define (reify-declared-hash x)
  (or (reify-core-method x "hasheq")
      (reify-method-ref x "hashCode")))

(register-hash-arm!
  (lambda (x) (and (jreify? x) (reify-declared-hash x) #t))
  (lambda (x) (call-declared-hash (reify-declared-hash x) x)))

(define (eq-ipc? x)
  (jolt-truthy?
    (jolt-invoke1 (var-deref "clojure.core" "coll?") x)))

(define (coll-equiv-reify=? c r)
  (if (jrec? c)
      (jrec-equiv=? c r)
      (if (reify-in-order? r)
          (and (or (jolt-sequential? c) (jolt-lazyseq? c))
               (seq=? c r))
          (reify-has-elements? c r))))

(define (reify-in-order? x)
  (or (self-sequential? x) (reify-isa? x "java.util.List")))

(define (reify-has-elements? c r)
  (let ((isa? (lambda (iface) (reify-isa? r iface)))
        (ask (lambda (m of-base . args)
               (let ((f (or (reify-method-ref r m)
                            (and abstract-class-method-hook
                                 (abstract-class-method-hook r m)))))
                 (cond
                   (f (apply jolt-invoke f r args))
                   ((reify-delegate r) =>
                    (lambda (d) (apply of-base d args)))
                   (else (throw-jvm 'AbstractMethodError m)))))))
    (and (cond
           ((jolt-set? c) (isa? "java.util.Set"))
           ((jolt-map? c)
            (and (isa? "java.util.Map")
                 (or (not (isa? "clojure.lang.IPersistentMap"))
                     (isa? "clojure.lang.MapEquivalence"))))
           (else #f))
         (eqv? (jnum->exact (ask "size" jolt-count)) (jolt-count c))
         (for-all
           (if (jolt-set? c)
               (lambda (x)
                 (jolt-truthy? (ask "contains" jolt-contains? x)))
               (lambda (e)
                 (and (jolt-truthy?
                        (ask "containsKey" jolt-contains? (jolt-nth e 0)))
                      (jolt=2
                        (jolt-nth e 1)
                        (ask "get" jolt-get (jolt-nth e 0))))))
           (seq->list (jolt-seq c))))))

(define (own-equiv x)
  (and (jreify? x) (reify-core-method x "equiv")))

(define (reify-equiv=? a b)
  (cond
    ((eq? a b) #t)
    ((jolt-nil? a) #f)
    ((own-equiv a) =>
     (lambda (ea) (jolt-truthy? (jolt-invoke ea a b))))
    ((and (not (jreify? a)) (eq-ipc? a))
     (coll-equiv-reify=? a b))
    ((own-equiv b) =>
     (lambda (eb) (jolt-truthy? (jolt-invoke eb b a))))
    ((and (not (jreify? b)) (eq-ipc? b))
     (coll-equiv-reify=? b a))
    ((reify-method-ref a "equals") =>
     (lambda (m) (jolt-truthy? (jolt-invoke m a b))))
    ((jrec? a) (jrec-equiv=? a b))
    ((and (jreify? a)
          abstract-class-method-hook
          (abstract-class-method-hook a "equals")) =>
     (lambda (m) (jolt-truthy? (jolt-invoke m a b))))
    (else #f)))

(define (reify-declares-eq? x)
  (and (jreify? x)
       (or (reify-method-ref x "equals")
           (own-equiv x)
           (reify-in-order? x)
           (reify-isa? x "java.util.Set")
           (reify-isa? x "java.util.Map"))
       #t))

(register-eq-arm!
  (lambda (a b)
    (or (reify-declares-eq? a) (reify-declares-eq? b)))
  reify-equiv=?)

(define (reify-decides-eq? a b)
  (or (reify-declares-eq? a)
      (and (reify-declares-eq? b)
           (or (jrec? a) (and (own-equiv b) (not (eq-ipc? a)))))))

(define (user-vector? x)
  (or (and (jrec? x)
           (jrec-type-isa? x "clojure.lang.IPersistentVector"))
      (and (jreify? x)
           (reify-isa? x "clojure.lang.IPersistentVector"))))

(register-compare-arm!
  (lambda (a b) (and (pvec? a) (user-vector? b)))
  pvec-compare-to)

(register-get-arm!
  jreify?
  (lambda (coll k d)
    (cond
      ((reify-core-method coll "valAt") =>
       (lambda (m)
         (if (and (jolt-nil? d) (proc-accepts? m 2))
             (jolt-invoke m coll k)
             (jolt-invoke m coll k d))))
      ((reify-lookup coll) => (lambda (f) (f coll k d)))
      ((declares-iface? coll "clojure.lang.ILookup")
       (abstract-method-throw coll "valAt"))
      (else d))))

(define (reify-lookup x)
  (define (own name argc)
    (or (reify-method-ref x name)
        (and abstract-class-method-hook
             (abstract-class-method-hook x name))))
  (and (or (not (jreify-proxy? x)) (own "get" 2))
       (lookup-from (lambda (iface) (reify-isa? x iface)) own)))

(define (jolt-kw-get-nil-default m k site)
  (if (or (jreify? m) (and (jrec? m) (not (jrec-record? m))))
      (jolt-get-nil-default m k)
      (jolt-kw-get-site* m k site jolt-nil)))

(define (jolt-get-nil-default coll k)
  (let ((m (cond
             ((jrec? coll)
              (let* ((ifc (jrdesc-ifc-of coll)) (va (vector-ref ifc 6)))
                (and (pair? va) (not (vector-ref ifc 3)) (car va))))
             ((jreify? coll)
              (let ((m (reify-core-method coll "valAt")))
                (and m (proc-accepts? m 3) m)))
             (else #f))))
    (if m
        (jolt-invoke m coll k jolt-nil)
        (jolt-get-dispatch coll k jolt-nil))))

(define (reify-proto-names proto-names)
  (intern-reify-protos
    (map (lambda (p) (if (symbol-t? p) (symbol-t-name p) p))
         (if (and (pair? proto-names)
                  (null? (cdr proto-names))
                  (jolt-coll-pred? (car proto-names)))
             (seq->list (car proto-names))
             proto-names))))

(define (make-reified-delegating methods-map delegate
         proto-names)
  (make-reified-delegating/protos
    methods-map
    delegate
    (reify-proto-names proto-names)))

(define (make-reified-delegating/protos methods-map delegate
         protos)
  (let* ((ks (seq->list (jolt-keys methods-map)))
         (slots (proxy-slots protos ks))
         (named (vector-ref slots 0)))
    (make-jreify
      (cons
        (if delegate (hashtable-copy named) named)
        (list->vector
          (map (lambda (k) (jolt-get methods-map k jolt-nil)) ks)))
      protos delegate #f jolt-nil #f slots)))

(define proxy-slots-memo (make-weak-eq-hashtable))

(define proxy-slots-memo-cap 8)

(define (proxy-slots protos ks)
  (define (same? as bs)
    (cond
      ((null? as) (null? bs))
      ((null? bs) #f)
      (else
       (and (or (eq? (car as) (car bs)) (equal? (car as) (car bs)))
            (same? (cdr as) (cdr bs))))))
  (let loop ((es (hashtable-ref proxy-slots-memo protos '())))
    (cond
      ((null? es)
       (let ((slots (make-reify-slots
                      (map (lambda (k)
                             (if (keyword? k) (keyword-t-name k) k))
                           ks))))
         (jolt-with-mutex
           reify-shape-mu
           (let ((es (hashtable-ref proxy-slots-memo protos '())))
             (when (fx<? (length es) proxy-slots-memo-cap)
               (hashtable-set!
                 proxy-slots-memo
                 protos
                 (cons (cons ks slots) es)))))
         slots))
      ((same? (caar es) ks) (cdar es))
      (else (loop (cdr es))))))

(define (make-reify-slots names)
  (let ((named (make-hashtable string-hash string=?)))
    (let loop ((ns names) (i 0))
      (unless (null? ns)
        (hashtable-set! named (car ns) i)
        (loop (cdr ns) (fx+ i 1))))
    (vector named (make-weak-eq-hashtable) (cons #f #f))))

(define reify-shape-memo (make-weak-eq-hashtable))

(define reify-shape-mu (make-mutex))

(define (reify-shape-layout shape)
  (or (hashtable-ref reify-shape-memo shape #f)
      (let* ((names (seq->list (jolt-nth shape 0)))
             (slots (make-reify-slots names))
             (protos (reify-proto-names (seq->list (jolt-nth shape 1))))
             (layout (vector slots protos
                       (and (fx>? (jolt-count shape) 2) (jolt-nth shape 2))
                       #f names)))
        (when (vector-ref layout 2)
          (reify-class-graph-hook (vector-ref layout 2) protos))
        (jolt-with-mutex
          reify-shape-mu
          (hashtable-set! reify-shape-memo shape layout)
          (hashtable-set! reify-site-protos slots protos))
        layout)))

(def-var!
  "jolt.host"
  "reify-site-shape"
  (lambda (shape) (reify-shape-layout shape)))

(define reify-site-protos (make-weak-eq-hashtable))

(define reify-site-layouts (make-ephemeron-eq-hashtable))

(define reify-retired-box (box #f))

(define (reify-retired-entries obj)
  (let ((t (unbox reify-retired-box)))
    (if (and t (jreify? obj))
        (hashtable-ref t (car (jreify-methods obj)) '())
        '())))

(define (reify-retired-protos obj)
  (map car (reify-retired-entries obj)))

(define (reify-proto-retired-at? obj proto gen)
  (and (member (cons proto gen) (reify-retired-entries obj))
       #t))

(define (reify-proto-retired? obj proto)
  (and (unbox reify-retired-box)
       (member proto (reify-retired-protos obj))
       #t))

(define (forget-reify-protocol! proto gen)
  (jolt-with-mutex
    reify-shape-mu
    (let-values (((sites protos)
                  (hashtable-entries reify-site-protos)))
      (let ((t #f))
        (do ((i 0 (fx+ i 1)))
            ((fx=? i (vector-length sites)))
          (let ((slots (vector-ref sites i))
                (ps (vector-ref protos i)))
            (when (member proto ps)
              (unless t
                (set! t
                  (if (unbox reify-retired-box)
                      (hashtable-copy (unbox reify-retired-box) #t)
                      (make-weak-eq-hashtable))))
              (let ((cur (hashtable-ref t slots '())))
                (unless (assoc proto cur)
                  (hashtable-set! t slots (cons (cons proto gen) cur))))
              (let ((cl (hashtable-ref reify-site-layouts slots #f)))
                (when cl
                  (when jolt-mt? (memory-order-release))
                  (vector-set! cl 6 #f))))))
        (when t (set-box! reify-retired-box t))))))

(define proxy-class-name-hook (lambda (x) #f))

(define (reify-class-name x)
  (and (jreify? x)
       (let ((c (jreify-cname x)))
         (cond
           ((string? c) c)
           ((vector? c) (proxy-class-name-hook x))
           (else #f)))))

(define persistent-spliterator-hook #f)

(define persistent-map-view
  (lambda (m name)
    (cond
      ((string=? name "keySet")
       (apply jolt-hash-set (seq->list (jolt-keys m))))
      ((string=? name "values")
       (apply jolt-vector (seq->list (jolt-vals m))))
      ((jolt-nil? (jolt-seq m)) jolt-empty-list)
      (else (jolt-seq m)))))

(define reify-class-graph-hook (lambda (name ifaces) #f))

(define (make-reified-at shape . fns)
  (let ((layout (if (vector? shape)
                    shape
                    (reify-shape-layout shape))))
    (unless (vector-ref layout 3)
      (jolt-with-mutex
        reify-shape-mu
        (unless (vector-ref layout 3)
          (for-each
            (lambda (m fn)
              (for-each
                (lambda (p)
                  (protocol-impl-hook p m fn)
                  (note-reduce-impl! #f p fn))
                (vector-ref layout 1)))
            (vector-ref layout 4)
            fns)
          (memory-order-release)
          (vector-set! layout 3 #t))))
    (make-jreify (cons (vector-ref layout 0) (list->vector fns))
      (vector-ref layout 1) #f (vector-ref layout 2) jolt-nil #f
      #f)))

(define (reify-site-layout-closed shape shared-fns)
  (let* ((base (if (vector? shape)
                   shape
                   (reify-shape-layout shape)))
         (slots (vector-ref base 0))
         (protos (vector-ref base 1))
         (cname (vector-ref base 2))
         (names (vector-ref base 4))
         (clayout (vector slots protos cname #f names
                    (cons slots shared-fns) #f)))
    (jolt-with-mutex
      reify-shape-mu
      (hashtable-set! reify-site-layouts slots clayout))
    clayout))

(define (reify-note-impls! layout)
  (jolt-with-mutex
    reify-shape-mu
    (unless (vector-ref layout 3)
      (let ((fns (cdr (vector-ref layout 5)))
            (protos (vector-ref layout 1)))
        (let loop ((ns (vector-ref layout 4)) (i 0))
          (unless (null? ns)
            (let ((m (car ns)) (fn (vector-ref fns i)))
              (for-each
                (lambda (p)
                  (protocol-impl-hook p m fn)
                  (note-reduce-impl! #f p fn))
                protos))
            (loop (cdr ns) (fx+ i 1)))))
      (memory-order-release)
      (vector-set! layout 3 #t))))

(define (make-reified-closed layout env)
  (unless (vector-ref layout 3) (reify-note-impls! layout))
  (make-jreify (vector-ref layout 5) (vector-ref layout 1) #f
    (vector-ref layout 2) jolt-nil layout env))

(define (reify-vtable-set! layout pm-key f)
  (jolt-with-mutex
    reify-shape-mu
    (let ((slots (vector-ref layout 0))
          (t (unbox reify-retired-box)))
      (unless (or (and t (pair? (hashtable-ref t slots '())))
                  (let ((vt (vector-ref layout 6)))
                    (and vt
                         (fx<? pm-key (vector-length vt))
                         (eq? (vector-ref vt pm-key) f))))
        (let* ((old (or (vector-ref layout 6) '#()))
               (olen (vector-length old))
               (new (if (fx<? pm-key olen)
                        (sa-vector-copy old)
                        (let ((v (make-vector
                                   (fxmax (fx+ pm-key 1) (fx+ olen olen))
                                   #f)))
                          (let loop ((i 0))
                            (when (fx<? i olen)
                              (vector-set! v i (vector-ref old i))
                              (loop (fx+ i 1))))
                          v))))
          (vector-set! new pm-key f)
          (when jolt-mt? (memory-order-release))
          (vector-set! layout 6 new))))))

(define reify-protos-table
  (make-hashtable equal-hash equal?))

(define (intern-reify-protos ps)
  (or (hashtable-ref reify-protos-table ps #f)
      (jolt-with-mutex
        jch-cache-mutex
        (or (hashtable-ref reify-protos-table ps #f)
            (begin (hashtable-set! reify-protos-table ps ps) ps)))))

(define (make-reified methods-map . proto-names)
  (make-reified-delegating methods-map #f proto-names))

(define (iface-prefers-seq? v)
  (or (jrec-declares-coll-iface? v)
      (and (iface-method v "seq" #f) #t)))

(define (iface-iterator-obj v)
  (and (or (jrec? v) (jreify? v))
       (not (iface-prefers-seq? v))
       (iface-method v "iterator" #f)))

(define (iface-iterator-cursor v)
  (and (or (jrec? v) (jreify? v))
       (not (iface-prefers-seq? v))
       (iface-method v "hasNext" #f)))

(define (iterator-cursor->seq it)
  (jolt-make-lazy-seq
    (lambda ()
      (if (jolt-truthy?
            (record-method-dispatch it "hasNext" jolt-nil))
          (let ((v (record-method-dispatch it "next" jolt-nil)))
            (jolt-cons v (iterator-cursor->seq it)))
          jolt-nil))))

(register-seq-arm!
  (lambda (x)
    (and (jreify? x) (reify-core-method x "seq") #t))
  self-seq-arm)

(define (reify-print-shape x)
  (and (jreify? x)
       (coll-print-shape (lambda (iface) (reify-isa? x iface)))))

(register-pr-str-arm!
  reify-print-shape
  (lambda (x) (jrec-coll-pr x (reify-print-shape x) #f)))

(register-pr-readable-arm!
  reify-print-shape
  (lambda (x) (jrec-coll-pr x (reify-print-shape x) #t)))

(register-pr-stream-arm!
  reify-print-shape
  (lambda (p x)
    (jrec-coll-pr-to!
      p
      x
      (reify-print-shape x)
      (jolt-pr-readable?))))

(register-count-arm!
  (lambda (x)
    (and (jreify? x) (reify-core-method x "count") #t))
  (lambda (x)
    (jnum->exact
      (jolt-invoke (reify-core-method x "count") x))))

(register-seq-arm!
  iface-iterator-cursor
  (lambda (x) (jolt-seq (iterator-cursor->seq x))))

(register-seq-arm!
  (lambda (x)
    (and (iface-iterator-obj x)
         (not (iface-iterator-cursor x))))
  (lambda (x)
    (jolt-seq (record-method-dispatch x "iterator" jolt-nil))))

(define (declared-type-isa? x c)
  (if (jrec? x) (jrec-type-isa? x c) (reify-isa? x c)))

(define (iface-map-entries? v)
  (and (or (jrec? v) (jreify? v))
       (not (iface-prefers-seq? v))
       (not (iface-method v "iterator" #f))
       (iface-method v "entrySet" #f)
       (declared-type-isa? v "java.util.Map")))

(register-seq-arm!
  iface-map-entries?
  (lambda (x)
    (jolt-seq (record-method-dispatch x "entrySet" jolt-nil))))

(define iterable-class-name "java.lang.Iterable")

(define (iterable-type? x)
  (cond
    ((jrec? x)
     (and (not (jrec-record? x))
          (iface-method x "iterator" 1)
          (jrec-type-isa? x iterable-class-name)))
    ((jreify? x)
     (and (iface-method x "iterator" 1)
          (reify-isa? x iterable-class-name)))
    (else #f)))

(define (iterable-iterator x)
  (and (iterable-type? x)
       (record-method-dispatch x "iterator" jolt-nil)))

(define (iter-seq coll)
  (let ((it (iterable-iterator coll)))
    (cond
      ((not it) (jolt-seq coll))
      ((jiterator? it) (jiterator-as-seq it))
      (else (jolt-seq (iterator-cursor->seq it))))))

(def-var! "jolt.host" "iter-seq" iter-seq)

(define (iterable-stepper x)
  (let ((it (iterable-iterator x)))
    (cond
      ((not it) #f)
      ((jiterator? it)
       (lambda ()
         (if (rd-iterator-has-next? it)
             (rd-iterator-next it)
             reduce-iter-done)))
      (else
       (let ((has? (iterator-seq-method it "hasNext"))
             (next (iterator-seq-method it "next")))
         (lambda ()
           (if (jolt-truthy? (has? it))
               (next it)
               reduce-iter-done)))))))

(set! jolt-reduce-iter-hook iterable-stepper)

(define (iterable->list x)
  (let ((step (iterable-stepper x)))
    (and step
         (let loop ((acc '()))
           (let ((v (step)))
             (if (eq? v reduce-iter-done)
                 (reverse acc)
                 (loop (cons v acc))))))))

(define (type->array-list x)
  (and (or (and (jrec? x) (not (jrec-record? x))) (jreify? x))
       (cond
         ((declared-type-isa? x "java.util.Collection")
          (seq->list
            (jolt-seq (record-method-dispatch x "toArray" jolt-nil))))
         ((iterable->list x))
         ((declared-type-isa? x "java.util.Map")
          (seq->list
            (jolt-seq (record-method-dispatch x "entrySet" jolt-nil))))
         (else (to-array-refuse x)))))

(define (seq-walk-source coll)
  (cond
    ((and (pvec? coll) (not jolt-reduce-ext)) coll)
    ((or (jrec? coll) (jreify? coll) (user-coll-reduce coll))
     (jolt-seq coll))
    (else coll)))

(def-var! "jolt.host" "seq-walk-source" seq-walk-source)

(def-var!
  "jolt.host"
  "set-source"
  (lambda (coll)
    (if (iface-method coll "reduce" 3)
        coll
        (seq-walk-source coll))))

(define (iface-seqable? v)
  (and (or (jrec? v) (jreify? v))
       (or (own-charseq? v)
           (and (iface-method v "seq" #f) #t)
           (and (iface-method v "iterator" #f) #t)
           (iface-map-entries? v))))

(define (jolt-satisfies? proto obj)
  (if (and (jrec? obj) (pmap? proto))
      (let* ((t (vector-ref (jrdesc-ifc-of obj) 10))
             (hit (hashtable-ref t proto 'none)))
        (if (eq? hit 'none)
            (let ((ans (jolt-satisfies-protocol? proto obj)))
              (jolt-with-mutex
                jrdesc-ifc-mutex
                (hashtable-set! t proto ans))
              ans)
            hit))
      (if (jclass? proto)
          (if (instance-check proto obj) #t #f)
          (jolt-satisfies-protocol? proto obj))))

(define kw-proto-name (keyword #f "name"))

(define (jolt-satisfies-protocol? proto obj)
  (let* ((pn (jolt-get proto kw-proto-name jolt-nil))
         (pn-str (if (symbol-t? pn) (symbol-t-name pn) pn)))
    (unless (string? pn-str)
      (throw-jvm
        'IllegalArgumentException
        (string-append
          "satisfies? expects a protocol, got: "
          (cond
            ((jclass? proto) (jclass-name proto))
            ((jolt-nil? proto) "nil")
            (else (jolt-final-str proto))))))
    (cond
      ((and (jreify? obj) (not (jreify-delegate obj)))
       (reify-satisfies? obj pn-str))
      ((jrec? obj) (jrec-satisfies? obj pn-str))
      (else (jolt-satisfies-walk obj pn-str)))))

(define (jrec-satisfies? obj pn-str)
  (let* ((t (vector-ref (jrdesc-ifc-of obj) 10))
         (hit (hashtable-ref t pn-str 'none)))
    (if (eq? hit 'none)
        (let ((ans (and (jolt-satisfies-walk obj pn-str) #t)))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (hashtable-set! t pn-str ans))
          ans)
        hit)))

(define reify-satisfies-memo (make-weak-eq-hashtable))

(define reify-satisfies-mu (make-mutex))

(define (reify-satisfies? obj pn-str)
  (let* ((protos (jreify-protos obj))
         (epoch (fx+ jolt-proto-epoch jch-graph-epoch))
         (inner (hashtable-ref reify-satisfies-memo protos #f))
         (e (and inner (hashtable-ref inner pn-str #f))))
    (cond
      ((and (unbox reify-retired-box)
            (pair? (reify-retired-entries obj)))
       (and (jolt-satisfies-walk obj pn-str) #t))
      ((and e (fx= (car e) epoch)) (cdr e))
      (else
       (epoch-read-fence)
       (let ((ans (and (jolt-satisfies-walk obj pn-str) #t)))
         (jolt-with-mutex
           reify-satisfies-mu
           (let ((t (or (hashtable-ref reify-satisfies-memo protos #f)
                        (let ((t (make-weak-eq-hashtable)))
                          (memory-order-release)
                          (hashtable-set! reify-satisfies-memo protos t)
                          t)))
                 (cell (cons epoch ans)))
             (memory-order-release)
             (hashtable-set! t pn-str cell)))
         ans)))))

(define (jolt-satisfies-walk obj pn-str)
  (or (cond
        ((jrec? obj)
         (and (type-satisfies? (jrec-rtag obj) pn-str) #t))
        ((jreify? obj)
         (and (memp
                (lambda (p)
                  (or (string=? p pn-str) (proto-class-match? p pn-str)))
                (jreify-protos obj))
              (not (reify-proto-retired? obj pn-str))
              #t))
        (else #f))
      (let* ((tags (value-host-tags obj))
             (memo (satisfies-memo-ref pn-str tags)))
        (if memo
            (vector-ref memo 2)
            (let* ((ge jch-graph-epoch)
                   (pe (registry-epoch))
                   (ans (let loop ((tags tags))
                          (cond
                            ((null? tags) #f)
                            ((type-satisfies? (car tags) pn-str) #t)
                            (else (loop (cdr tags)))))))
              (satisfies-memo-set! pn-str tags pe ge ans)
              ans)))))

(define satisfies-memo
  (make-hashtable string-hash string=?))

(define (satisfies-memo-ref pn tags)
  (let ((inner (hashtable-ref satisfies-memo pn #f)))
    (and inner
         (let ((e (hashtable-ref inner tags #f)))
           (and e
                (fx= (vector-ref e 0) jolt-proto-epoch)
                (fx= (vector-ref e 1) jch-graph-epoch)
                e)))))

(define (satisfies-memo-set! pn tags pe ge ans)
  (when (graph-owned-tags? tags)
    (jolt-with-mutex
      jch-cache-mutex
      (when (and (fx= pe jolt-proto-epoch)
                 (fx= ge jch-graph-epoch))
        (let ((inner (or (hashtable-ref satisfies-memo pn #f)
                         (let ((t (make-weak-eq-hashtable)))
                           (hashtable-set! satisfies-memo pn t)
                           t))))
          (hashtable-set! inner tags (vector pe ge ans)))))))

(define (last-dot s)
  (let loop ((i (- (string-length s) 1)))
    (cond
      ((< i 0) s)
      ((char=? (string-ref s i) #\.)
       (substring s (+ i 1) (string-length s)))
      (else (loop (- i 1))))))

(define (memp pred lst)
  (cond
    ((null? lst) #f)
    ((pred (car lst)) lst)
    (else (memp pred (cdr lst)))))

(define (extenders proto)
  (let* ((pn (jolt-get proto kw-proto-name jolt-nil))
         (pn-str (if (symbol-t? pn) (symbol-t-name pn) pn))
         (retired (retired-descs))
         (out '()))
    (vector-for-each
      (lambda (tag)
        (let ((ti (hashtable-ref type-registry tag #f)))
          (when (and ti (string? pn-str))
            (let ((pi (hashtable-ref ti pn-str #f)))
              (when (and pi (hashtable-ref pi extend-mark #f))
                (let ((r (let loop ((rs retired))
                           (cond
                             ((null? rs) #f)
                             ((string=? (cdar rs) tag) (caar rs))
                             (else (loop (cdr rs)))))))
                  (set! out
                    (cons
                      (cond
                        (r (jolt-retired-class-token r))
                        ((string=? tag "nil") jolt-nil)
                        (else (jolt-class-for (proto-iface-name tag))))
                      out))))))))
      (jolt-with-mutex rec-tbl-mu (hashtable-keys type-registry)))
    (if (null? out) jolt-nil (list->cseq out))))

(register-str-render!
  jrec?
  (lambda (v)
    (let ((f (methods-tostring (jrec-methods v))))
      (if f
          (f v)
          (string-append
            (jolt-class-label v)
            "@"
            (jolt-hex32 (jolt-java-hashcode v)))))))

(register-str-render!
  (lambda (v) (and (reify-method-ref v "toString") #t))
  (lambda (v)
    (jolt-invoke (reify-method-ref v "toString") v)))

(def-var!
  "clojure.core"
  "make-deftype-ctor"
  make-deftype-ctor)

(def-var!
  "clojure.core"
  "make-deftype-class"
  make-deftype-class)

(def-var! "clojure.core" "deftype-factory" deftype-factory)

(define (register-record-tag! tag)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-set! chez-record-type-tbl tag #t)
    (let ((fks (hashtable-ref chez-record-fields-tbl tag #f)))
      (when fks (chez-record-field-kws-add! fks))))
  (chez-infer-registry-bump!)
  (jch-set-supers!
    tag
    (append
      (filter
        (lambda (s) (not (string=? s "clojure.lang.IType")))
        (jch-direct-supers tag))
      '("clojure.lang.IRecord" "clojure.lang.IObj" "clojure.lang.IPersistentMap"
         "java.util.Map" "clojure.lang.IHashEq"
         "clojure.lang.IKeywordLookup" "java.io.Serializable"))))

(define (register-record-type! name-sym)
  (let ((tag (string-append
               (chez-current-ns)
               "."
               (symbol-t-name name-sym))))
    (register-record-tag! tag)
    (when (hashtable-ref class-ctors-tbl tag #f)
      (let ((make (record-map-maker tag)))
        (user-type-statics-merge!
          tag
          (list
            (cons
              "create"
              (lambda (m)
                (unless (pmap? m)
                  (jolt-checkcast "clojure.lang.IPersistentMap" m)
                  (when (jolt-nil? m)
                    (throw-jvm
                      'NullPointerException
                      "Cannot invoke \"clojure.lang.IPersistentMap.valAt(Object, Object)\" because \"<parameter1>\" is null")))
                (make m))))))))
  jolt-nil)

(define (record-with-rest rec m found)
  (if (eqv? found (jolt-count m))
      rec
      (let* ((keep (lambda (k v ext)
                     (if (and (keyword-t? k) (jrec-field-index rec k))
                         ext
                         (jolt-assoc ext k v))))
             (ext (if (pmap? m)
                      (pmap-fold-fwd m keep empty-pmap)
                      (fold-left
                        (lambda (ext k) (keep k (jolt-get m k) ext))
                        empty-pmap
                        (seq->list (jolt-seq (jolt-keys m)))))))
        (if (eqv? 0 (jolt-count ext))
            rec
            (make-jrec-from-existing rec #f #f ext)))))

(define-syntax record-of-map
  (syntax-rules ()
    ((_ ctor kws (v i) ...)
     (lambda (m)
       (let* ((v (jolt-get m (vector-ref kws i) jrec-absent)) ...)
         (record-with-rest
           (ctor (if (eq? v jrec-absent) jolt-nil v) ...)
           m
           (fx+ (if (eq? v jrec-absent) 0 1) ...)))))))

(define (record-map-maker tag)
  (let* ((ctor (hashtable-ref class-ctors-tbl tag #f))
         (kws (list->vector
                (hashtable-ref chez-record-fields-tbl tag '())))
         (n (vector-length kws)))
    (case n
      ((1) (record-of-map ctor kws (a 0)))
      ((2) (record-of-map ctor kws (a 0) (b 1)))
      ((3) (record-of-map ctor kws (a 0) (b 1) (c 2)))
      ((4) (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3)))
      ((5) (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4)))
      ((6)
       (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4)
         (f 5)))
      ((7)
       (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4) (f 5)
         (g 6)))
      ((8)
       (record-of-map ctor kws (a 0) (b 1) (c 2) (d 3) (e 4) (f 5)
         (g 6) (h 7)))
      (else
       (lambda (m)
         (let loop ((i 0) (vals '()) (found 0))
           (if (fx<? i n)
               (let ((v (jolt-get m (vector-ref kws i) jrec-absent)))
                 (if (eq? v jrec-absent)
                     (loop (fx+ i 1) (cons jolt-nil vals) found)
                     (loop (fx+ i 1) (cons v vals) (fx+ found 1))))
               (record-with-rest
                 (apply ctor (reverse vals))
                 m
                 found))))))))

(define (record-map-factory c)
  (let* ((tag (jclass-name c)) (make (record-map-maker tag)))
    (case-lambda
      ((m)
       (make
         (if (or (pmap? m) (jolt-map? m))
             m
             (jolt-invoke2
               (var-deref "clojure.core" "into")
               empty-pmap
               m))))
      (args (type-factory-arity-error tag "map->" args)))))

(def-var!
  "clojure.core"
  "record-map-factory"
  record-map-factory)

(def-var!
  "clojure.core"
  "register-record-type!"
  register-record-type!)

(def-var! "clojure.core" "make-protocol" make-protocol)

(def-var!
  "clojure.core"
  "register-protocol-methods!"
  register-protocol-methods!)

(def-var!
  "clojure.core"
  "protocol-fresh-def!"
  protocol-fresh-def!)

(def-var!
  "clojure.core"
  "register-protocol-fn!"
  register-protocol-fn!)

(def-var! "clojure.core" "register-method" register-method)

(def-var!
  "clojure.core"
  "register-extension!"
  register-extension!)

(def-var! "clojure.core" "drop-extension!" drop-extension!)

(def-var!
  "clojure.core"
  "register-inline-method"
  register-inline-method)

(def-var!
  "clojure.core"
  "register-inline-protocol!"
  register-inline-protocol!)

(def-var! "jolt.host" "set-field!" jolt-set-field!)

(def-var!
  "clojure.core"
  "protocol-dispatch"
  (lambda (pn mn obj rest)
    (protocol-dispatch pn mn obj rest)))

(def-var!
  "clojure.core"
  "protocol-dispatch1"
  (lambda (pn mn obj) (protocol-dispatch1 pn mn obj)))

(def-var!
  "clojure.core"
  "protocol-dispatch2"
  (lambda (pn mn obj a) (protocol-dispatch2 pn mn obj a)))

(def-var!
  "clojure.core"
  "protocol-dispatch3"
  (lambda (pn mn obj a b) (protocol-dispatch3 pn mn obj a b)))

(def-var!
  "clojure.core"
  "protocol-dispatch4"
  (lambda (pn mn obj a b c)
    (protocol-dispatch4 pn mn obj a b c)))

(def-var!
  "clojure.core"
  "protocol-dispatch5"
  (lambda (pn mn obj a b c d)
    (protocol-dispatch5 pn mn obj a b c d)))

(def-var!
  "clojure.core"
  "protocol-resolve-meta"
  (lambda (pn mn msym obj)
    (protocol-resolve-meta pn mn msym obj)))

(def-var! "clojure.core" "satisfies?" jolt-satisfies?)

(def-var! "clojure.core" "extenders" extenders)

(def-var!
  "jolt.host"
  "type-satisfies?"
  (lambda (name proto)
    (let ((tag (or (class-tag-in (chez-current-ns) name) name)))
      (or (type-satisfies? tag proto)
          (jch-isa? tag (proto-iface-name proto))))))

(def-var!
  "jolt.host"
  "rec-type?"
  (lambda args
    (let loop ((as args))
      (or (null? as)
          (let ((d (jrec-pic-desc (car as))))
            (and d
                 (string=? (jrdesc-rtag d) (cadr as))
                 (loop (cddr as))))))))

(define (protocol-key-of sym)
  (or (and (symbol-t? sym)
           (or (let ((v (jolt-resolve sym)))
                 (and (var-cell? v)
                      (let ((r (var-cell-root v)))
                        (or (protocol-value-key r)
                            (let ((cn (class-value-name r)))
                              (and cn (protocol-key-of-iface cn)))))))
               (and (not (symbol-t-ns sym))
                    (dotted-name? (symbol-t-name sym))
                    (protocol-key-of-iface (symbol-t-name sym)))))
      jolt-nil))

(def-var! "jolt.host" "protocol-key-of" protocol-key-of)

(define (class-tag-of sym)
  (or (if (symbol-t-ns sym)
          (let* ((v (jolt-resolve sym))
                 (c (and (var-cell? v)
                         (class-value-name (var-cell-root v)))))
            (and c (canonical-host-tag c)))
          (class-tag-in (chez-current-ns) (symbol-t-name sym)))
      (symbol-t-name sym)))

(def-var! "jolt.host" "class-tag-of" class-tag-of)

(define (make-interface-class nm row classes)
  (let ((iface (string-append
                 (jch-munge-segments (chez-current-ns))
                 "."
                 nm)))
    (jch-register-program-iface! iface)
    (declare-iface-methods! iface row classes)
    (let ((c (jolt-class-for iface)))
      (def-var! (chez-current-ns) nm c)
      c)))

(def-var!
  "clojure.core"
  "make-interface-class"
  make-interface-class)

(def-var!
  "clojure.core"
  "make-reified"
  (lambda (mm . rest) (apply make-reified mm rest)))

(def-var! "clojure.core" "make-reified-at" make-reified-at)

(def-var!
  "clojure.core"
  "record-method-dispatch"
  (lambda (obj m rest) (record-method-dispatch obj m rest)))

