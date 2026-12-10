;; records-gambit.ss — GENERATED from host/chez/{records,records-coll,
;; protocols,records-dispatch}.ss by host/gambit/gen-records.ss (make
;; gambitgen). Do not edit; regenerate when any of the four changes. The
;; define-jrec-family transformer is expansion-phase-hostile on Gambit;
;; its uses are pre-expanded here.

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
      ((9)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8)))))
      ((10)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9)))))
      ((11)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10)))))
      ((12)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11)))))
      ((13)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
           (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12)))))
      ((14)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
           (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
           (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13)))))
      ((15)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
           (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
           (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
           (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14)))))
      ((16)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
           (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
           (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
           (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
           (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15)))))
      ((17)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
           (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
           (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
           (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
           (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
           (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16)))))
      ((18)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
           (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
           (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
           (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
           (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
           (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
           (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17)))))
      ((19)
       (make-jrec* desc ext 0 meta
         (vector (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
           (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
           (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
           (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
           (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
           (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
           (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
           (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
           (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
           (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
           (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
           (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
           (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
           (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
           (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
           (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
           (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
           (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
           (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18)))))
      ((20)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19)))))
      ((21)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20)))))
      ((22)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21)))))
      ((23)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22)))))
      ((24)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23)))))
      ((25)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24)))))
      ((26)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24))
          (if (eq? ov 25) ov-val (vector-ref (jrec*-vals src) 25)))))
      ((27)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24))
          (if (eq? ov 25) ov-val (vector-ref (jrec*-vals src) 25))
          (if (eq? ov 26) ov-val (vector-ref (jrec*-vals src) 26)))))
      ((28)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24))
          (if (eq? ov 25) ov-val (vector-ref (jrec*-vals src) 25))
          (if (eq? ov 26) ov-val (vector-ref (jrec*-vals src) 26))
          (if (eq? ov 27) ov-val (vector-ref (jrec*-vals src) 27)))))
      ((29)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24))
          (if (eq? ov 25) ov-val (vector-ref (jrec*-vals src) 25))
          (if (eq? ov 26) ov-val (vector-ref (jrec*-vals src) 26))
          (if (eq? ov 27) ov-val (vector-ref (jrec*-vals src) 27))
          (if (eq? ov 28) ov-val (vector-ref (jrec*-vals src) 28)))))
      ((30)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24))
          (if (eq? ov 25) ov-val (vector-ref (jrec*-vals src) 25))
          (if (eq? ov 26) ov-val (vector-ref (jrec*-vals src) 26))
          (if (eq? ov 27) ov-val (vector-ref (jrec*-vals src) 27))
          (if (eq? ov 28) ov-val (vector-ref (jrec*-vals src) 28))
          (if (eq? ov 29) ov-val (vector-ref (jrec*-vals src) 29)))))
      ((31)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24))
          (if (eq? ov 25) ov-val (vector-ref (jrec*-vals src) 25))
          (if (eq? ov 26) ov-val (vector-ref (jrec*-vals src) 26))
          (if (eq? ov 27) ov-val (vector-ref (jrec*-vals src) 27))
          (if (eq? ov 28) ov-val (vector-ref (jrec*-vals src) 28))
          (if (eq? ov 29) ov-val (vector-ref (jrec*-vals src) 29))
          (if (eq? ov 30) ov-val (vector-ref (jrec*-vals src) 30)))))
      ((32)
       (make-jrec* desc ext 0 meta
         (vector
          (if (eq? ov 0) ov-val (vector-ref (jrec*-vals src) 0))
          (if (eq? ov 1) ov-val (vector-ref (jrec*-vals src) 1))
          (if (eq? ov 2) ov-val (vector-ref (jrec*-vals src) 2))
          (if (eq? ov 3) ov-val (vector-ref (jrec*-vals src) 3))
          (if (eq? ov 4) ov-val (vector-ref (jrec*-vals src) 4))
          (if (eq? ov 5) ov-val (vector-ref (jrec*-vals src) 5))
          (if (eq? ov 6) ov-val (vector-ref (jrec*-vals src) 6))
          (if (eq? ov 7) ov-val (vector-ref (jrec*-vals src) 7))
          (if (eq? ov 8) ov-val (vector-ref (jrec*-vals src) 8))
          (if (eq? ov 9) ov-val (vector-ref (jrec*-vals src) 9))
          (if (eq? ov 10) ov-val (vector-ref (jrec*-vals src) 10))
          (if (eq? ov 11) ov-val (vector-ref (jrec*-vals src) 11))
          (if (eq? ov 12) ov-val (vector-ref (jrec*-vals src) 12))
          (if (eq? ov 13) ov-val (vector-ref (jrec*-vals src) 13))
          (if (eq? ov 14) ov-val (vector-ref (jrec*-vals src) 14))
          (if (eq? ov 15) ov-val (vector-ref (jrec*-vals src) 15))
          (if (eq? ov 16) ov-val (vector-ref (jrec*-vals src) 16))
          (if (eq? ov 17) ov-val (vector-ref (jrec*-vals src) 17))
          (if (eq? ov 18) ov-val (vector-ref (jrec*-vals src) 18))
          (if (eq? ov 19) ov-val (vector-ref (jrec*-vals src) 19))
          (if (eq? ov 20) ov-val (vector-ref (jrec*-vals src) 20))
          (if (eq? ov 21) ov-val (vector-ref (jrec*-vals src) 21))
          (if (eq? ov 22) ov-val (vector-ref (jrec*-vals src) 22))
          (if (eq? ov 23) ov-val (vector-ref (jrec*-vals src) 23))
          (if (eq? ov 24) ov-val (vector-ref (jrec*-vals src) 24))
          (if (eq? ov 25) ov-val (vector-ref (jrec*-vals src) 25))
          (if (eq? ov 26) ov-val (vector-ref (jrec*-vals src) 26))
          (if (eq? ov 27) ov-val (vector-ref (jrec*-vals src) 27))
          (if (eq? ov 28) ov-val (vector-ref (jrec*-vals src) 28))
          (if (eq? ov 29) ov-val (vector-ref (jrec*-vals src) 29))
          (if (eq? ov 30) ov-val (vector-ref (jrec*-vals src) 30))
          (if (eq? ov 31) ov-val (vector-ref (jrec*-vals src) 31)))))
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

(define (jrec-wide-ctor n desc co slow)
  (case n
    ((9)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8))))
         (args (slow args)))))
    ((10)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9))))
         (args (slow args)))))
    ((11)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10))))
         (args (slow args)))))
    ((12)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11))))
         (args (slow args)))))
    ((13)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
              (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12))))
         (args (slow args)))))
    ((14)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
              (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
              (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13))))
         (args (slow args)))))
    ((15)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
              (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
              (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
              (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14))))
         (args (slow args)))))
    ((16)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
              (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
              (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
              (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
              (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15))))
         (args (slow args)))))
    ((17)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
              (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
              (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
              (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
              (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
              (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16))))
         (args (slow args)))))
    ((18)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
              (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
              (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
              (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
              (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
              (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
              (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17))))
         (args (slow args)))))
    ((19)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
              (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
              (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
              (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
              (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
              (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
              (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
              (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
              (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
              (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
              (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
              (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
              (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
              (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
              (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
              (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
              (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
              (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
              (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18))))
         (args (slow args)))))
    ((20)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19))))
         (args (slow args)))))
    ((21)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20))))
         (args (slow args)))))
    ((22)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21))))
         (args (slow args)))))
    ((23)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22))))
         (args (slow args)))))
    ((24)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23))))
         (args (slow args)))))
    ((25)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24))))
         (args (slow args)))))
    ((26)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24 a25)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24)
             (if (and co (vector-ref co 25)) (jolt-rec-dbl a25) a25))))
         (args (slow args)))))
    ((27)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24 a25 a26)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24)
             (if (and co (vector-ref co 25)) (jolt-rec-dbl a25) a25)
             (if (and co (vector-ref co 26)) (jolt-rec-dbl a26) a26))))
         (args (slow args)))))
    ((28)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24)
             (if (and co (vector-ref co 25)) (jolt-rec-dbl a25) a25)
             (if (and co (vector-ref co 26)) (jolt-rec-dbl a26) a26)
             (if (and co (vector-ref co 27)) (jolt-rec-dbl a27) a27))))
         (args (slow args)))))
    ((29)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27 a28)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24)
             (if (and co (vector-ref co 25)) (jolt-rec-dbl a25) a25)
             (if (and co (vector-ref co 26)) (jolt-rec-dbl a26) a26)
             (if (and co (vector-ref co 27)) (jolt-rec-dbl a27) a27)
             (if (and co (vector-ref co 28)) (jolt-rec-dbl a28) a28))))
         (args (slow args)))))
    ((30)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27 a28 a29)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24)
             (if (and co (vector-ref co 25)) (jolt-rec-dbl a25) a25)
             (if (and co (vector-ref co 26)) (jolt-rec-dbl a26) a26)
             (if (and co (vector-ref co 27)) (jolt-rec-dbl a27) a27)
             (if (and co (vector-ref co 28)) (jolt-rec-dbl a28) a28)
             (if (and co (vector-ref co 29)) (jolt-rec-dbl a29) a29))))
         (args (slow args)))))
    ((31)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27 a28 a29 a30)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24)
             (if (and co (vector-ref co 25)) (jolt-rec-dbl a25) a25)
             (if (and co (vector-ref co 26)) (jolt-rec-dbl a26) a26)
             (if (and co (vector-ref co 27)) (jolt-rec-dbl a27) a27)
             (if (and co (vector-ref co 28)) (jolt-rec-dbl a28) a28)
             (if (and co (vector-ref co 29)) (jolt-rec-dbl a29) a29)
             (if (and co (vector-ref co 30)) (jolt-rec-dbl a30) a30))))
         (args (slow args)))))
    ((32)
     (let ((rtd #f))
       (case-lambda
         ((a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
           a17 a18 a19 a20 a21 a22 a23 a24 a25 a26 a27 a28 a29 a30 a31)
          (make-jrec* desc jolt-nil 0 jolt-nil
            (vector (if (and co (vector-ref co 0)) (jolt-rec-dbl a0) a0)
             (if (and co (vector-ref co 1)) (jolt-rec-dbl a1) a1)
             (if (and co (vector-ref co 2)) (jolt-rec-dbl a2) a2)
             (if (and co (vector-ref co 3)) (jolt-rec-dbl a3) a3)
             (if (and co (vector-ref co 4)) (jolt-rec-dbl a4) a4)
             (if (and co (vector-ref co 5)) (jolt-rec-dbl a5) a5)
             (if (and co (vector-ref co 6)) (jolt-rec-dbl a6) a6)
             (if (and co (vector-ref co 7)) (jolt-rec-dbl a7) a7)
             (if (and co (vector-ref co 8)) (jolt-rec-dbl a8) a8)
             (if (and co (vector-ref co 9)) (jolt-rec-dbl a9) a9)
             (if (and co (vector-ref co 10)) (jolt-rec-dbl a10) a10)
             (if (and co (vector-ref co 11)) (jolt-rec-dbl a11) a11)
             (if (and co (vector-ref co 12)) (jolt-rec-dbl a12) a12)
             (if (and co (vector-ref co 13)) (jolt-rec-dbl a13) a13)
             (if (and co (vector-ref co 14)) (jolt-rec-dbl a14) a14)
             (if (and co (vector-ref co 15)) (jolt-rec-dbl a15) a15)
             (if (and co (vector-ref co 16)) (jolt-rec-dbl a16) a16)
             (if (and co (vector-ref co 17)) (jolt-rec-dbl a17) a17)
             (if (and co (vector-ref co 18)) (jolt-rec-dbl a18) a18)
             (if (and co (vector-ref co 19)) (jolt-rec-dbl a19) a19)
             (if (and co (vector-ref co 20)) (jolt-rec-dbl a20) a20)
             (if (and co (vector-ref co 21)) (jolt-rec-dbl a21) a21)
             (if (and co (vector-ref co 22)) (jolt-rec-dbl a22) a22)
             (if (and co (vector-ref co 23)) (jolt-rec-dbl a23) a23)
             (if (and co (vector-ref co 24)) (jolt-rec-dbl a24) a24)
             (if (and co (vector-ref co 25)) (jolt-rec-dbl a25) a25)
             (if (and co (vector-ref co 26)) (jolt-rec-dbl a26) a26)
             (if (and co (vector-ref co 27)) (jolt-rec-dbl a27) a27)
             (if (and co (vector-ref co 28)) (jolt-rec-dbl a28) a28)
             (if (and co (vector-ref co 29)) (jolt-rec-dbl a29) a29)
             (if (and co (vector-ref co 30)) (jolt-rec-dbl a30) a30)
             (if (and co (vector-ref co 31)) (jolt-rec-dbl a31) a31))))
         (args (slow args)))))
    (else #f)))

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
       (hashtable-ref chez-record-type-tbl (jrec-tag x) #f)
       #t))

(define (jrec-record? x)
  (and (jrec? x) (vector-ref (jrdesc-ifc-of x) 3)))

(define chez-deftype-tag-set
  (make-hashtable string-hash string=?))

(define chez-deftype-ctor-tag-box
  (box (make-weak-eq-hashtable)))

(define chez-deftype-ctor-tag-mu (make-mutex))

(define (deftype-ctor-tag p)
  (hashtable-ref (unbox chez-deftype-ctor-tag-box) p #f))

(define (deftype-ctor-tag-set! ctor tag)
  (jolt-identity-hasheq-seed! ctor (jolt-hash tag))
  (jolt-with-mutex
    chez-deftype-ctor-tag-mu
    (let ((t (hashtable-copy
               (unbox chez-deftype-ctor-tag-box)
               #t)))
      (hashtable-set! t ctor tag)
      (set-box! chez-deftype-ctor-tag-box t))))

(define (mm-dispatch-val-canon dval)
  (let ((tag (and (procedure? dval) (deftype-ctor-tag dval))))
    (if tag (jolt-class-for tag) dval)))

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
           (let ((tag (jrec-rtag x)))
             (or (find-method-any-protocol tag "cons")
                 (find-method-any-protocol tag "first"))))
       #t))

(define (jrec-maplike? x)
  (and (jrec? x)
       (or (jrec-record? x)
           (find-method-any-protocol (jrec-rtag x) "without"))
       #t))

(define jolt-deftype-kw (keyword "jolt" "deftype"))

(define jrec-absent (list 'jrec-absent))

(define chez-record-shapes-tbl
  (make-hashtable string-hash string=?))

(define chez-protocol-methods-tbl
  (make-hashtable string-hash string=?))

(define chez-record-dbl-tbl
  (make-hashtable string-hash string=?))

(define (chez-double-tag? t)
  (and (string? t) (string=? t "double")))

(define (jolt-rec-dbl a)
  (if (and (number? a) (not (flonum? a)))
      (exact->inexact a)
      a))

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

(define (register-record-shape! ctor-key field-kws
         field-tags type-tag)
  (jolt-with-mutex rec-tbl-mu
    (hashtable-set!
      chez-record-shapes-tbl
      ctor-key
      (vector field-kws field-tags type-tag))
    (hashtable-set! chez-record-fields-tbl type-tag field-kws)
    (hashtable-set!
      chez-record-dbl-tbl
      type-tag
      (list->vector (map chez-double-tag? field-tags)))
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

(define (chez-resolve-field-tag tag by-name owner-ns)
  (cond
    ((or (not tag) (jolt-nil-t? tag)) jolt-nil)
    ((string=? tag "num") "num")
    ((string=? tag "double") "double")
    ((string=? tag "long") "num")
    ((or (string=? tag "String")
         (string=? tag "java.lang.String"))
     "str")
    ((or (string=? tag "Keyword")
         (string=? tag "clojure.lang.Keyword"))
     "kw")
    (else
     (let* ((simple (chez-shape-simple-name tag))
            (qualified? (not (string=? simple tag)))
            (ck (or (and qualified? (hashtable-ref by-name tag #f))
                    (hashtable-ref
                      by-name
                      (string-append owner-ns "." simple)
                      #f)
                    (hashtable-ref by-name simple #f))))
       (if ck ck jolt-nil)))))

(define (chez-ctor-key-ns k)
  (let loop ((i 0))
    (cond
      ((>= i (string-length k)) k)
      ((char=? (string-ref k i) #\/) (substring k 0 i))
      (else (loop (+ i 1))))))

(define (chez-record-shapes-map-build)
  (let ((by-name (make-hashtable string-hash string=?))
        (kw-fields (keyword #f "fields"))
        (kw-tags (keyword #f "tags"))
        (kw-type (keyword #f "type"))
        (kw-record (keyword #f "record"))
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
          (let ((type-tag (vector-ref v 2)))
            (hashtable-set! by-name type-tag k)
            (hashtable-set!
              by-name
              (chez-shape-simple-name type-tag)
              k)))
        ks
        vs)
      (vector-for-each
        (lambda (k v)
          (let* ((fields (vector-ref v 0))
                 (tags (vector-ref v 1))
                 (type-tag (vector-ref v 2))
                 (owner-ns (chez-ctor-key-ns k))
                 (rtags (map (lambda (t)
                               (chez-resolve-field-tag t by-name owner-ns))
                             tags)))
            (unless (chez-type-owns-lookup? type-tag)
              (set! out
                (jolt-assoc
                  out
                  k
                  (let ((m (jolt-hash-map kw-fields (apply jolt-vector fields) kw-tags
                             (apply jolt-vector rtags) kw-type type-tag)))
                    (if (hashtable-ref chez-record-type-tbl type-tag #f)
                        (jolt-assoc m kw-record #t)
                        m)))))))
        ks
        vs))
    out))

(define (chez-find-ctor-key name ns)
  (let* ((simple (chez-shape-simple-name name))
         (target (string-append "->" simple))
         (preferred (string-append ns "/->" simple)))
    (if (hashtable-ref chez-record-shapes-tbl preferred #f)
        preferred
        (let loop ((ks (vector->list
                         (jolt-with-mutex
                           rec-tbl-mu
                           (hashtable-keys chez-record-shapes-tbl)))))
          (cond
            ((null? ks) #f)
            ((string=? (chez-shape-simple-name (car ks)) target)
             (car ks))
            (else (loop (cdr ks))))))))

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
  (let ((gen chez-infer-registry-gen))
    (let ((memo chez-record-shapes-memo))
      (if (and memo (fx=? (car memo) gen))
          (cdr memo)
          (let ((m (chez-record-shapes-map-build)))
            (jolt-with-mutex
              chez-infer-map-mu
              (when (fx=? chez-infer-registry-gen gen)
                (set! chez-record-shapes-memo (cons gen m))))
            m)))))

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
        (let ((i (hashtable-ref (jrdesc-index d) k #f)))
          (and i (if (fx<? i 0) (fx- -1 i) i))))))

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

(define (jrec-get-index r k)
  (let* ((d (jrec-desc r)) (fk (jrdesc-fkeys d)))
    (if (and (not jrdesc-masked-any?)
             (fx<=? (vector-length fk) 8))
        (jrec-fkey-scan fk k)
        (let ((i (hashtable-ref (jrdesc-index d) k #f)))
          (and i (fx>=? i 0) i)))))

(define (chez-type-owns-lookup? tag)
  (and (find-method-any-protocol tag "valAt")
       (not (hashtable-ref chez-record-type-tbl tag #f))
       #t))

(define jrdesc-masked-any? #f)

(define (jrdesc-mask-fields! desc)
  (set! jrdesc-masked-any? #t)
  (let ((idx (jrdesc-index desc)))
    (vector-for-each
      (lambda (k)
        (let ((i (hashtable-ref idx k #f)))
          (when (and i (fx>=? i 0))
            (hashtable-set! idx k (fx- -1 i)))))
      (jrdesc-fkeys desc))))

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
            (jolt-seq (seq-more s))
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

(define (jrec-declared-valat r)
  (vector-ref (jrdesc-ifc-of r) 6))

(define (jrec-call-valat va coll k d)
  (let ((m3 (car va)) (m2 (cdr va)))
    (if (and m2 (jolt-nil? d))
        (jolt-invoke m2 coll k)
        (if m3 (jolt-invoke m3 coll k d) (jolt-invoke m2 coll k)))))

(define (jrec-ref coll k d)
  (if (eq? k jolt-deftype-kw)
      (jrec-tag coll)
      (let ((i (jrec-get-index coll k)))
        (if i (jrec-field-ref coll i) (jrec-ref-slow coll k d)))))

(define (jrec-ref-slow coll k d)
  (let* ((ext (jrec-ext coll))
         (v (if (jolt-nil? ext)
                jrec-absent
                (jolt-get ext k jrec-absent))))
    (if (eq? v jrec-absent)
        (cond
          ((jrec-plain? coll) d)
          ((jrec-declared-valat coll) =>
           (lambda (va) (jrec-call-valat va coll k d)))
          ((find-method-any-protocol (jrec-rtag coll) "valAt") =>
           (lambda (m) (jolt-invoke m coll k d)))
          ((find-method-any-protocol (jrec-rtag coll) "get") =>
           (lambda (m)
             (let ((r (jolt-invoke m coll k))) (if (jolt-nil? r) d r))))
          (else d))
        v)))

(define (jrec-field r k) (jrec-lookup r k jolt-nil))

(def-var! "clojure.core" "__deftype-field" jrec-field)

(define (jolt-set-field! inst k v)
  (if (jrec? inst)
      (let ((i (let ((k2 (and (keyword-t? k)
                              (jrec-member-field inst k))))
                 (and k2 (jrec-field-index inst k2)))))
        (if i
            (let* ((flags (vector-ref (jrdesc-ifc-of inst) 15))
                   (v2 (if (and flags
                                (fx< i (vector-length flags))
                                (vector-ref flags i)
                                (number? v)
                                (not (flonum? v)))
                           (exact->inexact v)
                           v)))
              (jrec-field-set! inst i v2)
              v2)
            (throw-jvm
              'IllegalArgumentException
              (string-append
                "set! of an unknown field: "
                (jolt-final-str k)))))
      (if (let ((kn (cond
                      ((string? k) k)
                      ((keyword-t? k) (keyword-t-name k))
                      (else #f))))
            (and kn (string=? kn "__methodImplCache")))
          v
          (throw-jvm
            'IllegalArgumentException
            "set! of a field on a non-record"))))

(define (jolt-set-own-field! site inst k v)
  (let ((c (unbox site)))
    (if (and c (jrec? inst) (eq? (jrec-desc inst) (car c)))
        (let* ((i (cdr c))
               (flags (vector-ref (jrdesc-ifc-of inst) 15))
               (v2 (if (and flags
                            (fx< i (vector-length flags))
                            (vector-ref flags i)
                            (number? v)
                            (not (flonum? v)))
                       (exact->inexact v)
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

(define (jrdesc-class-hash d)
  (vector-ref (jrdesc-hash-parts d) 0))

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

(define (jrec-equiv=? a b)
  (let ((ia (and (jrec? a) (jrdesc-ifc-of a))))
    (if (and ia (vector-ref ia 14) (jrec? b))
        (and (or (eq? (jrec-desc a) (jrec-desc b)) (jrec-record? b))
             (jrec=? a b))
        (jrec-equiv=?-walk a ia b))))

(define (jrec-equiv=?-walk a ia b)
  (let* ((ib (and (jrec? b)
                  (if (and ia (eq? (jrec-desc a) (jrec-desc b)))
                      ia
                      (jrdesc-ifc-of b)))))
    (cond
      ((if ia
           (vector-ref (vector-ref ia 12) 2)
           (jrec-eq-other-coll? a))
       (jrec-ipc-equiv a ia b ib))
      ((if ib
           (vector-ref (vector-ref ib 12) 2)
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
          (and (vector-ref po 3) (seq=? x o)))
         ((jolt-map? x)
          (and (vector-ref po 4)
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
          (and (vector-ref po 5)
               (= (jolt-count x) (jolt-count o))
               (let loop ((s (jolt-seq o)))
                 (or (jolt-nil? s)
                     (and (jolt-truthy? (jolt-contains? x (jolt-first s)))
                          (loop (jolt-next s)))))))
         (else #f))))
    ((vector-ref (vector-ref ix 12) 0) =>
     (lambda (m) (if (jolt-truthy? (jolt-invoke m x o)) #t #f)))
    (else (jrec-equals x ix o io))))

(define (jrec-equals x ix o io)
  (cond
    ((vector-ref (vector-ref ix 12) 1) =>
     (lambda (m) (if (jolt-truthy? (jolt-invoke m x o)) #t #f)))
    ((vector-ref ix 3) (and io (vector-ref io 3) (jrec=? x o)))
    (else (eq? x o))))

(register-eq-arm!
  (lambda (a b) (not (eq? (jrec? a) (jrec? b))))
  jrec-equiv=?)

(define (jrec-hasheq-slow x)
  (cond
    ((jrec-plain? x)
     (let ((h (jrec-hash x))) (jrec-hasheq-set! x h) h))
    ((jrec-cl x "hasheq") =>
     (lambda (m) (call-declared-hash m x)))
    ((jrec-cl x "hashCode") =>
     (lambda (m) (call-declared-hash m x)))
    ((jrec-record? x)
     (let ((h (jrec-hash x))) (jrec-hasheq-set! x h) h))
    (else
     (let ((h (jolt-identity-hasheq x)))
       (jrec-hasheq-set! x h)
       h))))

(define (jrec-hasheq-fast x)
  (let ((h (jrec-hasheq x)))
    (if (eqv? h 0) (jrec-hasheq-slow x) h)))

(define jrec-cl rec-coll-method)

(define (jrec-declares? x interface)
  (and (jrec? x) (jch-isa? (jrec-tag x) interface)))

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

(define (jrdesc-derive-ifc d record?)
  (let ((tag (jrdesc-tag d))
        (rtag (jrdesc-rtag d))
        (epoch (jrdesc-ifc-epoch)))
    (vector epoch
      (and (not record?)
           (cond
             ((jch-isa? tag "clojure.lang.ISeq") 'seq)
             ((jch-isa? tag "clojure.lang.IPersistentVector") 'vec)
             ((jch-isa? tag "clojure.lang.IPersistentSet") 'set)
             ((jch-isa? tag "clojure.lang.IPersistentMap") 'map)
             ((jch-isa? tag "java.util.Map") 'jmap)
             ((jch-isa? tag "java.util.RandomAccess") 'jvec)
             ((jch-isa? tag "java.util.List") 'jlist)
             ((jch-isa? tag "java.util.Set") 'jset)
             (else #f)))
      (jch-isa? tag "java.lang.CharSequence") record?
      (and (not record?) (tag-declares-coll-iface? rtag))
      (and (not record?) (tag-declares-sequential? rtag))
      (and (not record?)
           (let ((m3 (find-method-any-protocol-arity rtag "valAt" 3))
                 (m2 (find-method-any-protocol-arity rtag "valAt" 2)))
             (let ((m3 (and m3 (proc-accepts? m3 3) m3))
                   (m2 (and m2 (proc-accepts? m2 2) m2)))
               (and (or m3 m2) (cons m3 m2)))))
      (make-weak-eq-hashtable) (make-weak-eq-hashtable)
      (make-weak-eq-hashtable) (make-weak-eq-hashtable)
      (make-weak-eq-hashtable)
      (let ((equiv (find-method-any-protocol rtag "equiv")))
        (vector equiv (find-method-any-protocol rtag "equals")
          (and (or record?
                   equiv
                   (jch-isa? tag "clojure.lang.IPersistentCollection"))
               #t)
          (and (not record?)
               (or (tag-declares-sequential? rtag)
                   (jch-isa? tag "java.util.List"))
               #t)
          (and (jch-isa? tag "java.util.Map")
               (or (not (jch-isa? tag "clojure.lang.IPersistentMap"))
                   (jch-isa? tag "clojure.lang.MapEquivalence"))
               #t)
          (and (jch-isa? tag "java.util.Set") #t)))
      (make-weak-eq-hashtable)
      (and record?
           (not (jch-isa? tag "java.lang.CharSequence"))
           (not (exists
                  (lambda (nm) (find-method-any-protocol rtag nm))
                  jrec-map-method-names)))
      (hashtable-ref chez-record-dbl-tbl tag #f)
      (let ((m (find-method-any-protocol rtag "meta"))
            (w (find-method-any-protocol rtag "withMeta")))
        (and (or m w) (cons m w))))))

(define jrdesc-ifc-last (cons #f #f))

(define (jrdesc-ifc-of x)
  (let ((d (jrec-desc x)) (l jrdesc-ifc-last))
    (if (and (eq? (car l) d)
             (fx=? (vector-ref (cdr l) 0) (jrdesc-ifc-epoch)))
        (cdr l)
        (let ((c (jrdesc-ifc d)))
          (if (and c (fx=? (vector-ref c 0) (jrdesc-ifc-epoch)))
              (begin (set! jrdesc-ifc-last (cons d c)) c)
              (let ((fresh (jrdesc-derive-ifc
                             d
                             (jrec-record?-uncached x))))
                (jrdesc-ifc-set! d fresh)
                (set! jrdesc-ifc-last (cons d fresh))
                fresh))))))

(define jrec-map-method-names
  '("count" "containsKey" "contains" "assoc" "assocEx" "without"
    "seq" "cons" "empty" "valAt" "get" "entryAt" "equiv"
    "equals" "hasheq" "hashCode" "kvreduce" "reduce" "iterator"
    "nth" "peek" "pop" "first" "next" "more" "length" "charAt"
    "size" "isEmpty" "containsValue" "keySet" "values"
    "entrySet"))

(define (jrec-plain? x)
  (and (jrec? x) (vector-ref (jrdesc-ifc-of x) 14)))

(define-syntax jrec-iobj/i
  (syntax-rules ()
    ((_ x0)
     (let* ((x x0) (l jrdesc-ifc-last))
       (vector-ref
         (if (and (eq? (car l) (jrec-desc x))
                  (fx=?
                    (vector-ref (cdr l) 0)
                    (fx+ jch-graph-epoch jolt-proto-epoch)))
             (cdr l)
             (jrdesc-ifc-of x))
         16)))))

(define (jrec-method x method)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 7))
         (hit (hashtable-ref t method 'none)))
    (if (eq? hit 'none)
        (let ((m (find-method-any-protocol (jrec-rtag x) method)))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (hashtable-set! t method m))
          m)
        hit)))

(define (jrec-type-isa? x iface)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 11))
         (hit (hashtable-ref t iface 'none)))
    (if (eq? hit 'none)
        (let* ((tag (jrec-tag x))
               (ans (or (jrec-declares-class? (jrec-rtag x) iface)
                        (and (not (retired-own-class? iface x))
                             (jch-isa? tag iface)))))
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
        (let ((m (find-method-any-protocol-arity
                   (jrec-rtag x)
                   method
                   nargs)))
          (jolt-with-mutex
            jrdesc-ifc-mutex
            (hashtable-set!
              t
              method
              (cons (cons nargs m) (hashtable-ref t method '()))))
          m))))

(define (jrec-charseq? x)
  (and (jrec? x) (vector-ref (jrdesc-ifc-of x) 2)))

(define (jrec-charseq-method x name)
  (and (jrec-charseq? x) (jrec-cl x name)))

(define (jrec-charseq-length-method x)
  (or (jrec-cl x "length")
      (jrec-abstract-method-error x "length")))

(define (jrec-charseq->seq x len charat)
  (let ((n (->idx (jolt-invoke len x))))
    (let build ((i 0))
      (if (fx>=? i n)
          jolt-nil
          (cseq-lazy
            (jolt-invoke charat x i)
            (lambda () (build (fx+ i 1))))))))

(define (jrec-charseq->string x)
  (cond
    ((jrec-charseq-method x "toString") =>
     (lambda (m) (jolt-need-str (jolt-invoke m x))))
    ((jrec-charseq-method x "charAt") =>
     (lambda (m)
       (list->string
         (seq->list
           (jrec-charseq->seq x (jrec-charseq-length-method x) m)))))
    (else #f)))

(define jrec-coll-iface-names
  '("IPersistentCollection" "IPersistentMap" "IPersistentVector" "IPersistentSet"
     "IPersistentStack" "IPersistentList" "ISeq" "Seqable"
     "Indexed" "Counted" "Associative" "ILookup" "Reversible"
     "Sorted"))

(define (tag-declares-coll-iface? tag)
  (let ((ti (hashtable-ref type-registry tag #f)))
    (and ti
         (let loop ((ps (vector->list
                          (jolt-with-mutex
                            rec-tbl-mu
                            (hashtable-keys ti)))))
           (cond
             ((null? ps) #f)
             ((member (jch-last-segment (car ps)) jrec-coll-iface-names)
              #t)
             (else (loop (cdr ps))))))))

(define (jrec-declares-coll-iface? x)
  (and (jrec? x) (vector-ref (jrdesc-ifc-of x) 4)))

(define (tag-declares-sequential? tag)
  (let ((ti (hashtable-ref type-registry tag #f)))
    (and ti
         (let loop ((ps (vector->list
                          (jolt-with-mutex
                            rec-tbl-mu
                            (hashtable-keys ti)))))
           (cond
             ((null? ps) #f)
             ((string=? (jch-last-segment (car ps)) "Sequential") #t)
             (else (loop (cdr ps))))))))

(define (jrec-abstract-method-error x method)
  (jolt-throw
    (jolt-host-throwable
      "java.lang.AbstractMethodError"
      (string-append "Method " (jrec-tag x) "/" method
        "() is abstract"))))

(define (iface-method v method nargs)
  (cond
    ((jrec? v)
     (if nargs
         (jrec-method-arity v method nargs)
         (jrec-method v method)))
    ((jreify? v)
     (or (reify-method-ref v method)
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
           ((vector-ref ifc 3) (jrec-field-count coll))
           ((vector-ref ifc 4)
            (if (and (jrec-type-isa?
                       coll
                       "clojure.lang.IPersistentCollection")
                     (not (jrec-type-isa? coll "clojure.lang.Counted")))
                (jolt-count (jolt-seq coll))
                (jrec-abstract-method-error coll "count")))
           ((vector-ref ifc 2)
            (jolt-invoke (jrec-charseq-length-method coll) coll))
           (else (jrec-field-count coll))))))))

(register-contains-arm!
  (lambda (coll) (jrec-cl coll "containsKey"))
  (lambda (coll k)
    (if (jolt-truthy?
          (jolt-invoke (jrec-cl coll "containsKey") coll k))
        #t
        #f)))

(register-contains-arm!
  (lambda (coll) (and (jrec? coll) (jrec-cl coll "contains")))
  (lambda (coll k)
    (if (jolt-truthy?
          (jolt-invoke (jrec-cl coll "contains") coll k))
        #t
        #f)))

(register-contains-arm!
  (lambda (coll)
    (and (jrec? coll)
         (not (jrec-plain? coll))
         (not (jrec-cl coll "containsKey"))
         (not (jrec-cl coll "contains"))))
  (lambda (coll k) (jrec-has? coll k)))

(register-contains-arm! jolt-transient? t-contains?)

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
               (%r-jolt-nth (jolt-transient-buf coll) i)))
         (%r-jolt-nth coll i)))
    ((coll i d)
     (if (jolt-transient? coll)
         (if (eq? (jolt-transient-kind coll) 'vec)
             (let ((idx (->idx i)))
               (if (tvec-in-bounds? coll idx)
                   (tvec-ref coll idx)
                   (begin (index-int-check! idx) d)))
             (%r-jolt-nth (jolt-transient-buf coll) i d))
         (%r-jolt-nth coll i d)))))

(define %r-jolt-assoc1 jolt-assoc1)

(define (jrec-assoc1 coll k v)
  (let ((ifc (jrdesc-ifc-of coll)))
    (cond
      ((and (not (vector-ref ifc 14)) (jrec-cl coll "assoc")) =>
       (lambda (m) (jolt-invoke m coll k v)))
      (else
       (let ((i (and (keyword? k) (jrec-field-index coll k))))
         (if i
             (let ((v2 (let ((flags (vector-ref ifc 15)))
                         (if (and flags
                                  (fx< i (vector-length flags))
                                  (vector-ref flags i)
                                  (number? v)
                                  (not (flonum? v)))
                             (exact->inexact v)
                             v))))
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

(define %r-jolt-dissoc jolt-dissoc)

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
       (fold-left (lambda (c k) (jolt-invoke m c k)) coll ks)))
    ((jrec-record? coll) (jrec-dissoc-fold coll ks))
    (else (jolt-dissoc-throw coll))))

(set! jolt-dissoc
  (dissoc-override jrec? jrec-dissoc-many %r-jolt-dissoc))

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

(define (jrec-seq-col m which)
  (let loop ((s (jolt-seq m)) (acc '()))
    (if (jolt-nil? s)
        (list->cseq (reverse acc))
        (loop
          (jolt-seq (seq-more s))
          (cons (jolt-nth (seq-first s) which) acc)))))

(define %r-jolt-keys jolt-keys)

(set! jolt-keys
  (lambda (m)
    (cond
      ((jrec-plain? m)
       (list->cseq
         (jrec-plain-fold m (lambda (k v acc) (cons k acc)))))
      ((jrec? m) (jrec-seq-col m 0))
      (else (%r-jolt-keys m)))))

(define %r-jolt-vals jolt-vals)

(set! jolt-vals
  (lambda (m)
    (cond
      ((jrec-plain? m)
       (list->cseq
         (jrec-plain-fold m (lambda (k v acc) (cons v acc)))))
      ((jrec? m) (jrec-seq-col m 1))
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
      (cond
        ((jolt-reduced? acc) acc)
        ((fx=? i n)
         (let ((ext (jrec-ext r)))
           (cond
             ((jolt-nil? ext) acc)
             ((pmap? ext) (pmap-kv-reduce ext step acc))
             (else
              (let eloop ((ps (jrec-ext-pairs ext)) (acc acc))
                (if (or (null? ps) (jolt-reduced? acc))
                    acc
                    (eloop (cdr ps) (step acc (caar ps) (cdar ps)))))))))
        (else
         (loop
           (fx+ i 1)
           (step acc (vector-ref fkeys i) (jrec-field-ref r i))))))))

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
           (guard (x (#t "?")) (jolt-class-name e))
           " cannot be cast to class java.util.Map$Entry"))))))

(define (jrec-plain-conj coll x)
  (cond
    ((pmap? x)
     (pmap-fold-fwd x (lambda (k v c) (jolt-assoc1 c k v)) coll))
    ((jolt-nil? x) coll)
    ((or (pvec? x) (jolt-host-entry x))
     (jrec-conj-entry coll x))
    (else
     (let loop ((s (jolt-seq x)) (c coll))
       (if (jolt-nil? s)
           c
           (loop
             (jolt-seq (seq-more s))
             (jrec-conj-entry c (seq-first s))))))))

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
  (lambda (x) (and (jrec? x) (jrec-declares-coll-iface? x)))
  (lambda (x) (jrec-abstract-method-error x "seq")))

(register-seq-arm!
  (lambda (x) (jrec-charseq-method x "charAt"))
  (lambda (x)
    (jrec-charseq->seq
      x
      (jrec-charseq-length-method x)
      (jrec-cl x "charAt"))))

(register-seq-arm!
  (lambda (x) (and (jrec-record? x) (not (jrec-plain? x))))
  (lambda (x) (list->cseq (jrec-entry-list x))))

(define (self-seq-method x name)
  (cond
    ((jrec? x) (jrec-cl x name))
    ((jreify? x) (reify-method-ref x name))
    (else #f)))

(define (jrec-iseq->cseq x)
  (define (step s first-m next-m more-m)
    (jolt-make-lazy-seq
      (lambda ()
        (let ((tail (cond
                      (next-m (jolt-invoke next-m s))
                      (more-m
                       (let ((r (jolt-invoke more-m s)))
                         (if (jolt-nil? (jolt-seq r)) jolt-nil r)))
                      (else jolt-nil))))
          (jolt-cons
            (jolt-invoke first-m s)
            (cond
              ((jolt-nil? tail) jolt-nil)
              ((and (jrec? tail)
                    (jrec? s)
                    (eq? (jrec-tag tail) (jrec-tag s)))
               (step tail first-m next-m more-m))
              ((and (jreify? tail)
                    (self-seq-method tail "first")
                    (jolt-seq? tail))
               (step
                 tail
                 (self-seq-method tail "first")
                 (self-seq-method tail "next")
                 (self-seq-method tail "more")))
              (else (jolt-seq tail))))))))
  (let ((first-m (self-seq-method x "first")))
    (if first-m
        (jolt-seq
          (step
            x
            first-m
            (self-seq-method x "next")
            (self-seq-method x "more")))
        (jrec-abstract-method-error x "first"))))

(define (self-seq-arm x)
  (let ((r (jolt-invoke (self-seq-method x "seq") x)))
    (if (eq? r x) (jrec-iseq->cseq x) (jolt-seq r))))

(register-seq-arm!
  (lambda (x) (jrec-cl x "seq"))
  self-seq-arm)

(register-conj-arm!
  (lambda (coll) (jrec-cl coll "cons"))
  (lambda (coll x)
    (jolt-invoke (jrec-cl coll "cons") coll x)))

(register-conj-arm!
  (lambda (coll)
    (and (jrec? coll)
         (not (jrec-plain? coll))
         (not (jrec-cl coll "cons"))))
  jrec-plain-conj)

(register-empty-arm!
  (lambda (coll)
    (and (jrec-collection? coll) (not (jrec-plain? coll))))
  (lambda (coll) (jolt-nil? (jolt-seq coll))))

(define %r-jolt-peek jolt-peek)

(set! jolt-peek
  (lambda (coll)
    (cond
      ((jrec-cl coll "peek") => (lambda (m) (jolt-invoke m coll)))
      (else (%r-jolt-peek coll)))))

(define %r-jolt-pop jolt-pop)

(set! jolt-pop
  (lambda (coll)
    (cond
      ((jrec-cl coll "pop") => (lambda (m) (jolt-invoke m coll)))
      (else (%r-jolt-pop coll)))))

(define jrec-enum-constant? (lambda (x) #f))

(define (set-jrec-enum-constant-test! f)
  (set! jrec-enum-constant? f))

(let ((pred (lambda (x)
              (and (jrec? x) (not (jrec-enum-constant? x))))))
  (register-pr-str-arm! pred (lambda (x) (jrec-pr x #f)))
  (register-pr-readable-arm!
    pred
    (lambda (x) (jrec-pr x #t))))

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
    (jch-munge-segments
      (if i
          (string-append
            (substring key 0 i)
            "."
            (substring key (fx+ i 1) (string-length key)))
          key))))

(define (proto-key-qualified? key)
  (and (proto-str-index key #\/) #t))

(define (dotted-name? s) (and (proto-str-index s #\.) #t))

(define (proto-class-match? key qname)
  (let ((ki (proto-iface-name key))
        (qi (proto-iface-name qname)))
    (or (string=? ki qi)
        (and (or (not (dotted-name? ki)) (not (dotted-name? qi)))
             (string=? (jch-last-segment ki) (jch-last-segment qi))))))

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

(define (tmi-entries type-tag method)
  (let ((mi (hashtable-ref type-method-index type-tag #f)))
    (if mi (hashtable-ref mi method '()) '())))

(define retire-class-token-hook (lambda (tag old-desc) #f))

(define (retire-class-token! tag old-desc)
  (retire-class-token-hook tag old-desc))

(define (retire-type-desc! tag old-desc)
  (retire-class-token! tag old-desc)
  (jolt-resolve-epoch-bump!)
  (jolt-with-mutex rec-tbl-mu (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
    (let ((rtag (retire-desc! old-desc))
          (ti (hashtable-ref type-registry tag #f))
          (mi (hashtable-ref type-method-index tag #f)))
      (when ti (hashtable-set! type-registry rtag ti))
      (when mi (hashtable-set! type-method-index rtag mi)))
    (hashtable-delete! type-registry tag)
    (hashtable-delete! type-method-index tag)
    (hashtable-delete! type-class-memo tag)
    (hashtable-delete! clone-registry tag))
  (chez-infer-registry-bump!))

(define (prune-type-registry! keep?)
  (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
  (chez-infer-registry-bump!)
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
    (hashtable-keys type-class-memo)))

(define jolt-proto-epoch 0)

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

(define (intern-pm-key-by-name proto method)
  (let* ((s (string-append
              proto
              (string (integer->char 0))
              method))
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

(define (register-protocol-method type-tag proto method fn)
  (protocol-impl-hook proto method fn)
  (jolt-with-mutex
    rec-tbl-mu
    (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
    (let* ((ti (or (hashtable-ref type-registry type-tag #f)
                   (let ((h (make-hashtable string-hash string=?)))
                     (hashtable-set! type-registry type-tag h)
                     h)))
           (pi (or (hashtable-ref ti proto #f)
                   (let ((h (make-hashtable string-hash string=?)))
                     (hashtable-set! ti proto h)
                     h))))
      (hashtable-set! pi method fn)
      (tmi-add! type-tag proto method fn)))
  (let ((desc (hashtable-ref chez-tag-desc type-tag #f)))
    (when desc
      (let ((k (intern-pm-key proto method)))
        (jolt-with-mutex
          rec-tbl-mu
          (let* ((old (or (jrdesc-ptable desc) '#()))
                 (n (fxmax (vector-length old) (fx+ k 1)))
                 (new (make-vector n #f)))
            (vector-for-each
              (let ((i 0))
                (lambda (x) (vector-set! new i x) (set! i (fx+ i 1))))
              old)
            (vector-set! new k fn)
            (when jolt-mt? (memory-order-release))
            (jrdesc-ptable-set! desc new))))
      (when (and (string=? method "valAt")
                 (chez-type-owns-lookup? type-tag))
        (jrdesc-mask-fields! desc))))
  (remove-clone! type-tag proto method)
  (chez-infer-registry-bump!)
  (if #f #f))

(define (find-protocol-method type-tag proto method)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (and ti
         (let ((pi (hashtable-ref ti proto #f)))
           (and pi (hashtable-ref pi method #f))))))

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
  (let ((entries (tmi-entries type-tag method)))
    (and (pair? entries)
         (let loop ((es entries))
           (cond
             ((null? es) (cdar entries))
             ((proc-accepts? (cdar es) nargs) (cdar es))
             (else (loop (cdr es))))))))

(define (type-satisfies? type-tag proto)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (and ti (hashtable-ref ti proto #f) #t)))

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
  (lambda (v name)
    (cond
      ((jrec? v)
       (if (find-method-any-protocol (jrec-rtag v) name) #t #f))
      ((jreify? v) (if (reify-method-ref v name) #t #f))
      (else #f))))

(set-str-tostring-hook!
  (lambda (v)
    (and (jrec? v)
         (find-method-any-protocol (jrec-rtag v) "toString")
         (record-method-dispatch v "toString" jolt-nil))))

(define jrec-record-iface-tags
  '("IRecord" "clojure.lang.IRecord" "IPersistentMap"
     "clojure.lang.IPersistentMap" "APersistentMap" "Associative"
     "ILookup" "Seqable" "Counted" "IPersistentCollection" "IObj"
     "IMeta" "Map" "java.util.Map" "Iterable"
     "java.lang.Iterable" "Object"))

(define (jch-tags-sans-object ts)
  (if (null? (cdr ts))
      '()
      (cons (car ts) (jch-tags-sans-object (cdr ts)))))

(define jreify-tags-memo (make-weak-eq-hashtable))

(define (jreify-host-tags obj)
  (let ((tags (jreify-protos-host-tags obj))
        (c (reify-class-name obj)))
    (if c (cons c tags) tags)))

(define (jreify-protos-host-tags obj)
  (let* ((ps (jreify-protos obj))
         (e (hashtable-ref jreify-tags-memo ps #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((epoch jch-graph-epoch)
               (tags (jreify-protos-tags ps)))
          (jolt-with-mutex
            jch-cache-mutex
            (when (fx= epoch jch-graph-epoch)
              (hashtable-set! jreify-tags-memo ps (cons epoch tags))))
          tags))))

(define (jreify-protos-tags protos)
  (let loop ((ps protos) (acc '()))
    (if (null? ps)
        (reverse (cons "Object" acc))
        (let inner ((ts (jch-tags (proto-iface-name (car ps))))
                    (acc acc))
          (if (null? ts)
              (loop (cdr ps) acc)
              (inner
                (cdr ts)
                (let ((t (car ts)))
                  (if (or (string=? t "Object") (member t acc))
                      acc
                      (cons t acc)))))))))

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
               (and e (eq? tags (cdr e))))))))

(define fn-class-tags-tbl
  (make-hashtable string-hash string=?))

(define (fn-class-tags cls)
  (let ((e (hashtable-ref fn-class-tags-tbl cls #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((ge jch-graph-epoch)
               (tags (cons cls (jch-tags "clojure.lang.AFunction"))))
          (jolt-with-mutex
            jch-cache-mutex
            (hashtable-set! fn-class-tags-tbl cls (cons ge tags)))
          tags))))

(define (value-host-tags obj)
  (cond
    ((flonum? obj) (jch-tags "java.lang.Double"))
    ((jfloat? obj) (jch-tags "java.lang.Float"))
    ((and (number? obj) (exact? obj) (not (integer? obj)))
     (jch-tags "clojure.lang.Ratio"))
    ((and (number? obj) (exact? obj) (integer? obj))
     (if (jolt-bigint-print? obj)
         (jch-tags-plus
           "clojure.lang.BigInt"
           '("java.math.BigInteger" "BigInteger"))
         (jch-tags-plus
           "java.lang.Long"
           '("java.lang.Integer" "Integer"))))
    ((number? obj) (jch-tags "java.lang.Number"))
    ((string? obj) (jch-tags "java.lang.String"))
    ((boolean? obj) (jch-tags "java.lang.Boolean"))
    ((or (char? obj) (jsurr? obj))
     (jch-tags "java.lang.Character"))
    ((keyword? obj) (jch-tags "clojure.lang.Keyword"))
    ((jolt-symbol? obj) (jch-tags "clojure.lang.Symbol"))
    ((jolt-map-entry? obj) (jch-tags "clojure.lang.MapEntry"))
    ((jolt-subvec-view? obj)
     (jch-tags "clojure.lang.APersistentVector$SubVector"))
    ((pvec? obj) (jch-tags "clojure.lang.PersistentVector"))
    ((pmap? obj)
     (if (pmap-array? obj)
         (jch-tags "clojure.lang.PersistentArrayMap")
         (jch-tags "clojure.lang.PersistentHashMap")))
    ((pset? obj) (jch-tags "clojure.lang.PersistentHashSet"))
    ((cseq? obj) (jch-tags (cseq-class-name obj)))
    ((empty-list-t? obj)
     (jch-tags "clojure.lang.PersistentList$EmptyList"))
    ((jolt-lazyseq? obj) (jch-tags "clojure.lang.LazySeq"))
    ((var-cell? obj) (jch-tags "clojure.lang.Var"))
    ((jclass? obj) '("Class" "java.lang.Class" "Object"))
    ((and (procedure? obj) (deftype-ctor-tag obj))
     '("Class" "java.lang.Class" "Object"))
    ((and (procedure? obj)
          (or (procedure-class-name-hook obj)
              (let ((p (hashtable-ref proc-name-tbl obj #f)))
                (and p (var-fn-class-name (car p) (cdr p)))))) =>
     fn-class-tags)
    ((and (jhost? obj) (jhost-value-tags (jhost-tag obj))) =>
     (lambda (tags) tags))
    ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'byte))
     '("[B" "Object"))
    ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'char))
     '("[C" "Object"))
    ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'int))
     '("[I" "Object"))
    ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'long))
     '("[J" "Object"))
    ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'double))
     '("[D" "Object"))
    ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'short))
     '("[S" "Object"))
    ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'float))
     '("[F" "Object"))
    ((and (jolt-array? obj)
          (eq? (jolt-array-kind obj) 'boolean))
     '("[Z" "Object"))
    ((jolt-array? obj)
     (let ((k (jolt-array-kind obj)))
       (if (string? k)
           (list (na-kind-class-name k) "[Ljava.lang.Object;" "Object")
           '("[Ljava.lang.Object;" "Object"))))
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
    ((jrec-record? obj)
     (let* ((tag (jrec-tag obj)) (extra (cddr (jch-tags tag))))
       (cons
         (jrec-rtag obj)
         (if (null? (cdr extra))
             jrec-record-iface-tags
             (append
               (jch-tags-sans-object extra)
               jrec-record-iface-tags)))))
    ((jrec? obj)
     (let ((tag (jrec-tag obj)))
       (cons (jrec-rtag obj) (cddr (jch-tags tag)))))
    ((jolt-ex-info-record? obj)
     (jch-tags (jolt-ex-info-record-class-name obj)))
    ((jolt-atom? obj) (jch-tags "clojure.lang.Atom"))
    ((jns? obj) (jch-tags "clojure.lang.Namespace"))
    ((let ((n (jolt-class-name obj)))
       (and (string? n) (jch-known-exact? n) n)) =>
     jch-tags)
    (else '("Object"))))

(define (jrec-assoc-entries r ext)
  (let loop ((s (jolt-seq ext)) (r r))
    (if (jolt-nil? s)
        r
        (let ((e (seq-first s)))
          (loop
            (jolt-seq (seq-more s))
            (jolt-assoc r (jolt-nth e 0) (jolt-nth e 1)))))))

(define-syntax jrec-fixed-ctor
  (syntax-rules ()
    ((_ mk desc co slow (a ...) (i ...))
     (case-lambda
       ((a ...)
        (mk desc jolt-nil 0 jolt-nil
            (if (and co (vector-ref co i)) (jolt-rec-dbl a) a) ...))
       (args (slow args))))))

(define (make-deftype-ctor name-sym field-kws . rest-args)
  (let* ((tag (string-append
                (chez-current-ns)
                "."
                (symbol-t-name name-sym)))
         (kws (seq->list field-kws))
         (field-tags (if (pair? rest-args)
                         (seq->list (car rest-args))
                         '()))
         (dbl-flags (list->vector (map chez-double-tag? field-tags)))
         (ndbl (vector-length dbl-flags))
         (desc (make-jrdesc tag kws))
         (_ (let ((old-desc (hashtable-ref chez-tag-desc tag #f)))
              (when old-desc (retire-type-desc! tag old-desc))))
         (_ (jolt-with-mutex
              rec-tbl-mu
              (hashtable-set! chez-tag-desc tag desc)))
         (_ (when (chez-type-owns-lookup? tag)
              (jrdesc-mask-fields! desc)))
         (nf (length kws))
         (ctor-name (string-append
                      (chez-current-ns)
                      "/->"
                      (symbol-t-name name-sym)))
         (build (lambda (args)
                  (let ((v (make-vector nf jolt-nil)))
                    (let loop ((as args) (i 0))
                      (if (or (null? as) (fx=? i nf))
                          (make-jrec desc v jolt-nil)
                          (let ((a (car as)))
                            (vector-set!
                              v
                              i
                              (if (and (fx< i ndbl)
                                       (vector-ref dbl-flags i))
                                  (jolt-rec-dbl a)
                                  a))
                            (loop (cdr as) (+ i 1))))))))
         (slow (lambda (args)
                 (let ((n (length args)))
                   (cond
                     ((= n nf) (build args))
                     ((and (= n (+ nf 2))
                           (hashtable-ref chez-record-type-tbl tag #f))
                      (let* ((r (build args))
                             (m (list-ref args nf))
                             (ext (list-ref args (+ nf 1)))
                             (r (if (jolt-nil? ext)
                                    r
                                    (jrec-assoc-entries r ext))))
                        (if (jolt-nil? m) r (jolt-with-meta r m))))
                     (else
                      (throw-jvm
                        'ArityException
                        (string-append
                          "Wrong number of args ("
                          (jvm-arity-count n)
                          ") passed to: "
                          ctor-name)))))))
         (co (and (exists (lambda (x) x) (vector->list dbl-flags))
                  (let ((v (make-vector nf #f)))
                    (do ((i 0 (fx+ i 1)))
                        ((fx=? i (fxmin nf ndbl)) v)
                      (vector-set! v i (vector-ref dbl-flags i))))))
         (ctor (case nf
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
                  (jrec-fixed-ctor make-jrec6 desc co slow
                    (a0 a1 a2 a3 a4 a5) (0 1 2 3 4 5)))
                 ((7)
                  (jrec-fixed-ctor make-jrec7 desc co slow
                    (a0 a1 a2 a3 a4 a5 a6) (0 1 2 3 4 5 6)))
                 ((8)
                  (jrec-fixed-ctor make-jrec8 desc co slow
                    (a0 a1 a2 a3 a4 a5 a6 a7) (0 1 2 3 4 5 6 7)))
                 (else
                  (or (jrec-wide-ctor nf desc co slow)
                      (lambda args (slow args)))))))
    (class-ctor-set! tag ctor)
    (when (and (not (lazy-shims-provides?
                      (symbol-t-name name-sym)))
               (let ((cur (hashtable-ref
                            class-ctors-tbl
                            (symbol-t-name name-sym)
                            #f)))
                 (or (not cur) (deftype-ctor-tag cur))))
      (class-ctor-set! (symbol-t-name name-sym) ctor))
    (jolt-with-mutex
      rec-tbl-mu
      (hashtable-set! chez-deftype-tag-set tag #t)
      (hashtable-set!
        chez-simple-name-tag
        (symbol-t-name name-sym)
        tag))
    (jch-set-supers! tag '("clojure.lang.IType"))
    (deftype-ctor-tag-set! ctor tag)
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
    ctor))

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
  (chez-infer-registry-bump!)
  jolt-nil)

(define (vector-copy/jolt v)
  (let* ((n (vector-length v)) (new (make-vector n #f)))
    (let loop ((i 0))
      (if (fx=? i n)
          new
          (begin
            (vector-set! new i (vector-ref v i))
            (loop (fx+ i 1)))))))

(define (forget-protocol-declarations! proto gen)
  (forget-protocol-tables!
    proto
    gen
    (lambda (pi) (hashtable-ref pi inline-mark #f))))

(define (forget-protocol-tables! proto gen drop?)
  (let ((dropped '()))
    (jolt-with-mutex
      rec-tbl-mu
      (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
      (vector-for-each
        (lambda (tag)
          (let* ((ti (hashtable-ref type-registry tag #f))
                 (pi (and ti (hashtable-ref ti proto #f))))
            (when (and pi (drop? pi))
              (let ((methods (let loop ((ks (vector->list
                                              (hashtable-keys pi)))
                                        (acc '()))
                               (cond
                                 ((null? ks) acc)
                                 ((or (string=? (car ks) extend-mark)
                                      (string=? (car ks) inline-mark))
                                  (loop (cdr ks) acc))
                                 (else
                                  (loop (cdr ks) (cons (car ks) acc)))))))
                (hashtable-delete! ti proto)
                (let ((mi (hashtable-ref type-method-index tag #f)))
                  (when mi
                    (for-each
                      (lambda (m)
                        (let ((es (let loop ((es (hashtable-ref mi m '()))
                                             (acc '()))
                                    (cond
                                      ((null? es) (reverse acc))
                                      ((string=? (caar es) proto)
                                       (loop (cdr es) acc))
                                      (else
                                       (loop
                                         (cdr es)
                                         (cons (car es) acc)))))))
                          (if (null? es)
                              (hashtable-delete! mi m)
                              (hashtable-set! mi m es))))
                      methods)))
                (hashtable-delete! type-class-memo tag)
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
                               (else (loop (cdr rs)))))))
                 (ids (map (lambda (m) (intern-pm-key-by-name proto m))
                           methods)))
            (when (and desc (hashtable-ref table inline-mark #f))
              (save-declared-impls! desc proto gen table))
            (when desc
              (jolt-with-mutex
                rec-tbl-mu
                (let ((pt (jrdesc-ptable desc)))
                  (when pt
                    (let ((new (vector-copy/jolt pt)))
                      (for-each
                        (lambda (id)
                          (when (fx< id (vector-length new))
                            (vector-set! new id #f)))
                        ids)
                      (when jolt-mt? (memory-order-release))
                      (jrdesc-ptable-set! desc new))))))
            (for-each (lambda (m) (remove-clone! tag proto m)) methods)
            (when (hashtable-ref chez-tag-desc tag #f)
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

(define host-type-set
  (let ((h (make-hashtable string-hash string=?)))
    (for-each
      (lambda (n) (hashtable-set! h n #t))
      '("Long" "Integer" "Number" "Double" "Ratio" "BigInt"
        "BigInteger" "String" "CharSequence" "Boolean" "Character"
        "Keyword" "Symbol" "Named" "Object" "nil" "Fn" "IFn" "AFn"
        "URI" "Var" "IDeref" "PersistentVector" "APersistentVector"
        "IPersistentVector" "PersistentArrayMap" "APersistentMap"
        "IPersistentMap" "PersistentHashSet" "APersistentSet"
        "IPersistentSet" "ASeq" "ISeq" "IPersistentCollection"
        "Associative" "Sequential" "PersistentList"
        "IPersistentList" "IPersistentStack" "Map" "java.util.Map"
        "List" "java.util.List" "Set" "java.util.Set" "Collection"
        "java.util.Collection" "Iterable" "java.lang.Iterable"
        "UUID" "BigDecimal" "Date" "Timestamp" "Instant"
        "java.sql.Date" "Pattern" "java.util.regex.Pattern"
        "Matcher" "java.util.regex.Matcher" "MatchResult"
        "java.util.regex.MatchResult" "Duration" "Period"
        "LocalDate" "LocalTime" "LocalDateTime" "ZonedDateTime"
        "OffsetDateTime" "OffsetTime" "ZoneId" "ZoneOffset" "Clock"
        "Year" "YearMonth" "Month" "DayOfWeek" "ChronoUnit"
        "ChronoField" "TemporalAmount" "TemporalUnit"
        "TemporalField" "ByteBuffer" "java.nio.ByteBuffer" "[B" "[C"
        "[I" "[J" "[D" "[S" "[F" "[Z" "[Ljava.lang.Object;" "Reader"
        "java.io.Reader" "Writer" "java.io.Writer" "StringReader"
        "java.io.StringReader" "PushbackReader"
        "java.io.PushbackReader" "BufferedReader"
        "java.io.BufferedReader" "FilterReader"
        "java.io.FilterReader" "InputStream" "java.io.InputStream"
        "OutputStream" "java.io.OutputStream"))
    h))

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

(define (strip-prefix s p)
  (let ((pl (string-length p)))
    (and (> (string-length s) pl)
         (string=? (substring s 0 pl) p)
         (substring s pl (string-length s)))))

(define (canonical-host-tag type-name)
  (let ((base (or (strip-prefix type-name "java.lang.")
                  (strip-prefix type-name "java.util.regex.")
                  (strip-prefix type-name "java.util.")
                  (strip-prefix type-name "java.net.")
                  (strip-prefix type-name "java.math.")
                  (strip-prefix type-name "java.time.")
                  (strip-prefix type-name "clojure.lang.")
                  type-name)))
    (cond
      ((let loop ((i 0))
         (cond
           ((fx>=? i (string-length type-name)) #f)
           ((char=? (string-ref type-name i) #\$) #t)
           (else (loop (fx+ i 1)))))
       type-name)
      ((hashtable-ref host-type-set base #f) base)
      ((and (not (hashtable-ref
                   chez-simple-name-tag
                   type-name
                   #f))
            (not (hashtable-ref chez-deftype-tag-set type-name #f))
            (if (dotted-name? type-name)
                (or (jch-known-exact? type-name)
                    (and (not (string=? base type-name))
                         (jch-known? base)))
                (jch-known? type-name)))
       (jch-last-segment type-name))
      ((dotted-name? type-name) type-name)
      ((and (fx>? (string-length type-name) 1)
            (char=? (string-ref type-name 0) #\[))
       type-name)
      (else #f))))

(define (mark-extend! tag proto-name)
  (jolt-with-mutex
    rec-tbl-mu
    (let ((ti (hashtable-ref type-registry tag #f)))
      (when ti
        (let ((pi (hashtable-ref ti proto-name #f)))
          (when pi (hashtable-set! pi extend-mark #t)))))))

(define (jch-string-has-underscore? s)
  (let loop ((i (fx- (string-length s) 1)))
    (and (fx>=? i 0)
         (or (char=? (string-ref s i) #\_) (loop (fx- i 1))))))

(define (deftype-tag-for-jvm-name type-name)
  (and (jch-string-has-underscore? type-name)
       (not (hashtable-ref chez-deftype-tag-set type-name #f))
       (let ((c (jch-registered-name type-name)))
         (and c
              (not (string=? c type-name))
              (hashtable-ref chez-deftype-tag-set c #f)
              c))))

(define (ns-mapped-class-tag type-name)
  (let ((cell (var-cell-lookup (chez-current-ns) type-name)))
    (and cell
         (let ((v (var-cell-root cell)))
           (and (jclass? v) (jclass-name v))))))

(define (register-method type-name proto-name method-name
         fn)
  (let* ((type-name (or (deftype-tag-for-jvm-name type-name)
                        type-name))
         (host (canonical-host-tag type-name))
         (local (string-append (chez-current-ns) "." type-name))
         (tag (cond
                (host host)
                ((hashtable-ref chez-deftype-tag-set local #f) local)
                ((hashtable-ref chez-deftype-tag-set type-name #f)
                 type-name)
                ((ns-mapped-class-tag type-name))
                ((hashtable-ref chez-simple-name-tag type-name #f))
                (else
                 (throw-jvm
                   'IllegalArgumentException
                   (string-append
                     "Unable to resolve classname: "
                     type-name))))))
    (register-protocol-method tag proto-name method-name fn)
    (mark-extend! tag proto-name)
    jolt-nil))

(define (register-inline-method type-name proto-name
         method-name fn)
  (register-protocol-method
    (string-append (chez-current-ns) "." type-name)
    proto-name
    method-name
    fn)
  jolt-nil)

(define (register-inline-protocol! type-name proto-name)
  (let ((tag (string-append (chez-current-ns) "." type-name)))
    (jolt-with-mutex
      rec-tbl-mu
      (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
      (let ((ti (or (hashtable-ref type-registry tag #f)
                    (let ((h (make-hashtable string-hash string=?)))
                      (hashtable-set! type-registry tag h)
                      h))))
        (unless (hashtable-ref ti proto-name #f)
          (hashtable-set!
            ti
            proto-name
            (make-hashtable string-hash string=?)))
        (hashtable-set!
          (hashtable-ref ti proto-name #f)
          inline-mark
          #t))))
  (let ((iface (cond
                 ((proto-key-qualified? proto-name)
                  (proto-iface-name proto-name))
                 ((dotted-name? proto-name) proto-name)
                 (else
                  (let ((fqn (jch-fqn-of-simple proto-name)))
                    (if (string=? fqn proto-name)
                        (string-append
                          (jch-munge-segments (chez-current-ns))
                          "."
                          proto-name)
                        fqn))))))
    (jch-mark-interface! iface)
    (jch-register-supers!
      (string-append (chez-current-ns) "." type-name)
      (list iface)))
  jolt-nil)

(define (protocol-miss-throw proto-name method-name obj)
  (throw-jvm
    'IllegalArgumentException
    (string-append "No implementation of method: :" method-name
      " of protocol: #'" proto-name " found for class: "
      (if (jolt-nil? obj)
          "nil"
          (let ((n (guard (e (#t #f)) (jolt-class-name obj))))
            (if (string? n) n "?"))))))

(define resolve-memo (make-eq-hashtable))

(define (resolve-by-host-tags proto-name method-name obj
         tags)
  (let* ((k (intern-pm-key proto-name method-name))
         (inner (hashtable-ref resolve-memo k #f))
         (e (and inner (hashtable-ref inner tags #f))))
    (if (and e
             (fx= (vector-ref e 0) jolt-proto-epoch)
             (fx= (vector-ref e 1) jch-graph-epoch))
        (vector-ref e 2)
        (let* ((pe jolt-proto-epoch)
               (ge jch-graph-epoch)
               (f (let loop ((ts tags))
                    (cond
                      ((null? ts) #f)
                      ((find-protocol-method
                         (car ts)
                         proto-name
                         method-name))
                      (else (loop (cdr ts)))))))
          (unless f (protocol-miss-throw proto-name method-name obj))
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
          (let* ((desc (jrec-desc obj))
                 (f (find-protocol-method-desc
                      desc
                      proto-name
                      method-name)))
            (or f
                (find-protocol-method
                  (jrdesc-rtag desc)
                  proto-name
                  method-name)))))
    ((jreify? obj) =>
     (lambda (_)
       (or (and (not (reify-proto-retired? obj proto-name))
                (reify-method-ref obj method-name))
           (let loop ((tags (value-host-tags obj)))
             (cond
               ((null? tags)
                (protocol-miss-throw proto-name method-name obj))
               ((find-protocol-method (car tags) proto-name method-name))
               (else (loop (cdr tags))))))))
    (else
     (resolve-by-host-tags
       proto-name
       method-name
       obj
       (value-host-tags obj)))))

(define (protocol-dispatch1 proto-name method-name obj)
  ((protocol-resolve proto-name method-name obj) obj))

(define (protocol-dispatch2 proto-name method-name obj a)
  ((protocol-resolve proto-name method-name obj) obj a))

(define (protocol-dispatch3 proto-name method-name obj a b)
  ((protocol-resolve proto-name method-name obj) obj a b))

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
  (cond
    ((jrec? obj)
     (let* ((tag (jrdesc-rtag (jrec-desc obj)))
            (ti (hashtable-ref type-registry tag #f))
            (pi (and ti (hashtable-ref ti proto-name #f))))
       (and pi
            (not (extend-impl-table? pi))
            (hashtable-ref pi method-name #f))))
    ((jreify? obj)
     (and (member proto-name (jreify-protos obj))
          (not (reify-proto-retired? obj proto-name))
          (reify-method-ref obj method-name)))
    (else #f)))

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
  (let* ((e jolt-proto-epoch)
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
  (register-clone
    (string-append (chez-current-ns) "." type-name)
    proto
    method
    fn))

(define (find-clone type-tag proto method)
  (let ((ti (hashtable-ref clone-registry type-tag #f)))
    (and ti
         (let ((pi (hashtable-ref ti proto #f)))
           (and pi (hashtable-ref pi method #f))))))

(define (remove-clone! type-tag proto method)
  (jolt-with-mutex
    rec-tbl-mu
    (let ((ti (hashtable-ref clone-registry type-tag #f)))
      (when ti
        (let ((pi (hashtable-ref ti proto #f)))
          (when pi (hashtable-delete! pi method)))))))

(define (devirt-resolve-fl type-tag proto-name method-name
         obj)
  (or (find-clone type-tag proto-name method-name)
      (devirt-resolve type-tag proto-name method-name obj)))

(define (jrec-comparable-method v)
  (and (jrec? v)
       (find-method-any-protocol (jrec-rtag v) "compareTo")))

(register-compare-arm!
  (lambda (a b) (and (jrec-comparable-method a) #t))
  (lambda (a b)
    (jnum->exact (jolt-invoke (jrec-comparable-method a) a b))))

(define-record-type jiterator
  (fields (mutable cur))
  (nongenerative jolt-iterator-v1))

(register-seq-arm! jiterator? jiterator-cur)

(define iterator-seq-fills '())

(define (register-iterator-seq-fill! tags fill next)
  (for-each
    (lambda (t)
      (set! iterator-seq-fills
        (cons (list t fill next) iterator-seq-fills)))
    tags))

(define (iterator-seq-method it name)
  (or (and (jhost? it) (host-method-ref (jhost-tag it) name))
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
    ((jiterator? it) (jolt-seq (jiterator-cur it)))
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

(define rd-class-method-hook #f)

(define (set-rd-class-method-hook! f)
  (set! rd-class-method-hook f))

(define (rd-java-list? obj)
  (or (pvec? obj)
      (cseq? obj)
      (empty-list-t? obj)
      (jolt-lazyseq? obj)))

(define (rd-java-set? obj)
  (or (pset? obj) (htable-sorted-set? obj)))

(define (rd-persistent-coll? obj)
  (or (rd-java-list? obj) (rd-java-set? obj)))

(define (rd-coll-last obj)
  (if (pvec? obj)
      (jolt-nth obj (fx- (jolt-count obj) 1))
      (let loop ((s (jolt-seq obj)))
        (let ((n (jolt-seq (seq-more s))))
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
  (or (and (rd-persistent-coll? obj)
           (rd-mutator-in? rd-collection-mutators name argc))
      (and (rd-java-list? obj)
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

(define (rd-ref-touch r) (jolt-ensure r) jolt-nil)

(define (rd-ref-trim-history r) jolt-nil)

(define (rd-type-token-method obj tag method-name rest)
  (let ((hit (and rd-class-method-hook
                  (rd-class-method-hook tag method-name rest))))
    (if (pair? hit)
        (car hit)
        (let ((jvm (jch-jvm-spelling tag)))
          (cond
            ((or (string=? method-name "getName")
                 (string=? method-name "getCanonicalName")
                 (string=? method-name "getTypeName"))
             jvm)
            ((string=? method-name "getSimpleName") (last-dot jvm))
            ((string=? method-name "toString")
             (string-append "class " jvm))
            (else (dispatch-miss obj method-name rest)))))))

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
    ((string=? method-name "getMethodTable")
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
    ((string=? method-name "toString")
     (jolt-str-render-one obj))
    (else (dispatch-miss obj method-name rest))))

(define (rd-record-map-method obj method-name rest)
  (cond
    ((string=? method-name "valAt")
     (if (null? (cdr rest))
         (jolt-get obj (car rest) jolt-nil)
         (jolt-get obj (car rest) (cadr rest))))
    ((string=? method-name "assoc")
     (jolt-assoc1 obj (car rest) (cadr rest)))
    ((string=? method-name "without")
     (jolt-dissoc obj (car rest)))
    ((string=? method-name "containsKey")
     (if (jolt-truthy? (jolt-contains? obj (car rest))) #t #f))
    ((string=? method-name "cons") (jolt-conj1 obj (car rest)))
    ((string=? method-name "count") (jolt-count obj))
    ((string=? method-name "seq") (jolt-seq obj))
    ((string=? method-name "equiv")
     (if (jolt= obj (car rest)) #t #f))
    ((string=? method-name "entryAt")
     (if (jolt-truthy? (jolt-contains? obj (car rest)))
         (make-map-entry
           (car rest)
           (jolt-get obj (car rest) jolt-nil))
         jolt-nil))
    (else jolt-nil)))

(define (rd-reify-method obj method-name rest rest-args)
  (let ((f (reify-method-ref obj method-name))
        (d (jreify-delegate obj)))
    (cond
      (f (invoke-declared-method f obj method-name rest))
      ((and d (null? rest) (string=? method-name "toString"))
       (let* ((s (record-method-dispatch d method-name rest-args))
              (cn (jolt-class-name d))
              (generic (and (string? cn) (string-append cn "@"))))
         (if (and generic
                  (string? s)
                  (>= (string-length s) (string-length generic))
                  (string=?
                    (substring s 0 (string-length generic))
                    generic))
             (string-append
               (jolt-class-name obj)
               "@"
               (jolt-identity-hex obj))
             s)))
      (d (record-method-dispatch d method-name rest-args))
      ((and abstract-class-method-hook
            (abstract-class-method-hook obj method-name)) =>
       (lambda (m) (apply m obj rest)))
      (else (dispatch-miss obj method-name rest)))))

(define (rd-iterator-method obj method-name rest)
  (cond
    ((string=? method-name "hasNext")
     (not (jolt-nil? (jolt-seq (jiterator-cur obj)))))
    ((string=? method-name "next")
     (let ((s (jolt-seq (jiterator-cur obj))))
       (if (jolt-nil? s)
           (throw-jvm 'NoSuchElementException "iterator exhausted")
           (let ((v (jolt-first s)))
             (jiterator-cur-set! obj (jolt-rest s))
             v))))
    ((and (string=? method-name "forEachRemaining")
          (pair? rest))
     (let loop ()
       (let ((s (jolt-seq (jiterator-cur obj))))
         (if (jolt-nil? s)
             jolt-nil
             (begin
               (jiterator-cur-set! obj (jolt-rest s))
               (jolt-fi-call (car rest) "accept" (jolt-first s))
               (loop))))))
    (else (dispatch-miss obj method-name rest))))

(define (rd-keyword-method obj method-name rest)
  (cond
    ((string=? method-name "sym")
     (jolt-symbol (keyword-t-ns obj) (keyword-t-name obj)))
    ((string=? method-name "getName") (keyword-t-name obj))
    ((string=? method-name "getNamespace")
     (or (keyword-t-ns obj) jolt-nil))
    ((string=? method-name "toString")
     (string-append
       ":"
       (if (keyword-t-ns obj)
           (string-append (keyword-t-ns obj) "/")
           "")
       (keyword-t-name obj)))
    ((string=? method-name "hashCode")
     (jolt-s32
       (+ (java-symbol-hash
            (keyword-t-name obj)
            (keyword-t-ns obj))
          2654435769)))
    ((string=? method-name "equals")
     (and (pair? rest) (eq? obj (car rest))))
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

(define (rd-own-kind-compare obj o own? cls)
  (cond
    ((own? o) (jolt-compare obj o))
    ((jolt-nil? o) (throw-jvm 'NullPointerException jolt-nil))
    (else (jolt-checkcast-fail o cls))))

(define (rd-symbol-method obj method-name rest)
  (cond
    ((string=? method-name "getName") (symbol-t-name obj))
    ((string=? method-name "getNamespace")
     (or (symbol-t-ns obj) jolt-nil))
    ((string=? method-name "toString")
     (string-append
       (if (symbol-t-ns obj)
           (string-append (symbol-t-ns obj) "/")
           "")
       (symbol-t-name obj)))
    ((string=? method-name "equals")
     (and (pair? rest) (jolt=2 obj (car rest))))
    ((string=? method-name "hashCode")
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
    ((or (string=? method-name "name")
         (string=? method-name "getName"))
     (jolt-symbol #f (jns-name obj)))
    ((string=? method-name "toString") (jns-name obj))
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
    ((or (string=? method-name "ns")
         (string=? method-name "-ns"))
     (intern-ns! (var-cell-ns obj)))
    ((or (string=? method-name "sym")
         (string=? method-name "-sym"))
     (jolt-symbol #f (var-cell-name obj)))
    ((string=? method-name "toSymbol")
     (jolt-symbol (var-cell-ns obj) (var-cell-name obj)))
    ((string=? method-name "toString")
     (string-append
       "#'"
       (var-cell-ns obj)
       "/"
       (var-cell-name obj)))
    ((string=? method-name "getRawRoot") (var-cell-root obj))
    ((string=? method-name "invoke")
     (apply jolt-invoke obj rest))
    ((and (string=? method-name "applyTo")
          (pair? rest)
          (null? (cdr rest)))
     (apply jolt-invoke obj (seq->list (jolt-seq (car rest)))))
    ((string=? method-name "isMacro") (var-cell-macro? obj))
    ((string=? method-name "isBound") (jolt-var-bound-one? obj))
    ((string=? method-name "hasRoot")
     (not (jolt-var-unbound? (var-cell-root obj))))
    ((string=? method-name "isDynamic") (var-cell-dynamic? obj))
    ((string=? method-name "isPublic")
     (not (rd-var-meta-flag? obj "private")))
    ((string=? method-name "getTag")
     (rd-var-meta-get obj "tag"))
    ((or (string=? method-name "deref")
         (string=? method-name "get"))
     (var-cell-deref obj))
    ((and (string=? method-name "getThreadBinding")
          (null? rest))
     (jolt-var-thread-binding obj))
    ((string=? method-name "setDynamic")
     (var-cell-dynamic?-set!
       obj
       (if (pair? rest) (jolt-truthy? (car rest)) #t))
     obj)
    ((string=? method-name "setMacro")
     (var-cell-macro?-set! obj #t)
     (var-cell-meta-set!
       obj
       (jolt-assoc
         (or (rd-var-meta obj) (jolt-hash-map))
         jolt-kw-var-macro
         #t))
     jolt-nil)
    ((string=? method-name "bindRoot")
     (jolt-alter-var-root obj (lambda (_) (car rest)))
     (var-cell-macro?-set! obj #f)
     (let ((m (rd-var-meta obj)))
       (when m
         (var-cell-meta-set!
           obj
           (jolt-dissoc2 m jolt-kw-var-macro))))
     jolt-nil)
    ((string=? method-name "alterRoot")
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
    ((and (string=? method-name "set") (pair? rest))
     (jolt-set-var! obj (car rest)))
    ((and (string=? method-name "fn") (null? rest))
     (let ((v (var-cell-deref obj)))
       (if (jolt-truthy?
             (jolt-invoke1 (var-deref "clojure.core" "ifn?") v))
           v
           (jolt-throw
             (jolt-host-throwable
               "java.lang.ClassCastException"
               (string-append
                 "class "
                 (guard (c (#t "?")) (jolt-class-name v))
                 " cannot be cast to class clojure.lang.IFn"))))))
    (else (dispatch-miss obj method-name rest))))

(define (rd-char-method obj method-name rest)
  (cond
    ((string=? method-name "toString") (string obj))
    ((string=? method-name "charValue") obj)
    ((string=? method-name "hashCode") (char->integer obj))
    ((string=? method-name "equals")
     (and (pair? rest)
          (char? (car rest))
          (char=? obj (car rest))))
    ((and (string=? method-name "compareTo")
          (pair? rest)
          (null? (cdr rest)))
     (let ((o (car rest)))
       (cond
         ((or (char? o) (jsurr? o))
          (- (char->integer obj) (char-or-unit->integer o)))
         (else (jolt-compare-to-fail o "java.lang.Character")))))
    (else (dispatch-miss obj method-name rest))))

(define (rd-coll-mutator-call obj method-name rest)
  (let ((empty? (jolt-nil? (jolt-seq obj))))
    (cond
      ((string=? method-name "removeIf")
       (if (and (not empty?)
                (let loop ((s (jolt-seq obj)))
                  (and (not (jolt-nil? s))
                       (or (jolt-truthy?
                             (jolt-fi-call
                               (car rest)
                               "test"
                               (seq-first s)))
                           (loop (jolt-seq (seq-more s)))))))
           (throw-jvm 'UnsupportedOperationException "")
           #f))
      ((not empty?) (throw-jvm 'UnsupportedOperationException ""))
      ((or (string=? method-name "removeFirst")
           (string=? method-name "removeLast"))
       (throw-jvm 'NoSuchElementException ""))
      ((or (string=? method-name "replaceAll")
           (string=? method-name "sort"))
       jolt-nil)
      (else (throw-jvm 'UnsupportedOperationException "")))))

(define (jolt-dot-equals obj o)
  (if (and (or (jrec-record? obj) (jrec-record? o))
           (rd-java-map? obj)
           (rd-java-map? o))
      (rd-map-equals? obj o)
      (if (jolt= obj o) #t #f)))

(define (rd-java-map? x)
  (jolt-truthy?
    (instance-check (jolt-symbol #f "java.util.Map") x)))

(define (rd-map-equals? m o)
  (and (= (jolt-count m) (jolt-count o))
       (let loop ((s (jolt-seq m)))
         (or (jolt-nil? s)
             (let* ((e (jolt-first s)) (k (jolt-nth e 0 jolt-nil)))
               (and (jolt-truthy? (jolt-contains? o k))
                    (jolt=2
                      (jolt-nth e 1 jolt-nil)
                      (jolt-get o k jolt-nil))
                    (loop (jolt-next s))))))))

(define (record-method-dispatch-base obj method-name
         rest-args)
  (let ((rest (method-rest-args->list rest-args)))
    (cond
      ((and (procedure? obj) (deftype-ctor-tag obj)) =>
       (lambda (tag)
         (rd-type-token-method obj tag method-name rest)))
      ((jolt-multifn? obj)
       (rd-multifn-method obj method-name rest))
      ((and (jrec? obj)
            (jrec-method-arity obj method-name (+ 1 (length rest)))) =>
       (lambda (f)
         (invoke-declared-method f obj method-name rest)))
      ((and (jrec? obj)
            (null? rest)
            (jrec-member-field obj (keyword #f method-name))) =>
       (lambda (k) (jrec-lookup obj k jolt-nil)))
      ((and (jrec-record? obj)
            (member
              method-name
              '("valAt" "assoc" "without" "containsKey" "cons" "count"
                 "seq" "equiv" "entryAt" "empty")))
       (rd-record-map-method obj method-name rest))
      ((jreify? obj) =>
       (lambda (_)
         (rd-reify-method obj method-name rest rest-args)))
      ((string? obj) (jolt-string-method method-name obj rest))
      ((jiterator? obj) (rd-iterator-method obj method-name rest))
      ((string=? method-name "iterator")
       (make-jiterator (jolt-seq obj)))
      ((keyword-t? obj) (rd-keyword-method obj method-name rest))
      ((symbol-t? obj) (rd-symbol-method obj method-name rest))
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
      ((and (string=? method-name "getFirst") (rd-java-list? obj))
       (let ((s (jolt-seq obj)))
         (if (jolt-nil? s)
             (throw-jvm 'NoSuchElementException "")
             (seq-first s))))
      ((and (string=? method-name "getLast") (rd-java-list? obj))
       (if (jolt-nil? (jolt-seq obj))
           (throw-jvm 'NoSuchElementException "")
           (rd-coll-last obj)))
      ((and (string=? method-name "reversed") (rd-java-list? obj))
       (let ((items (reverse (seq->list (jolt-seq obj)))))
         (if (pvec? obj)
             (apply jolt-vector items)
             (list->cseq items))))
      ((rd-coll-mutator? obj method-name (length rest))
       (rd-coll-mutator-call obj method-name rest))
      ((string=? method-name "toString") (jolt-str-one obj))
      ((string=? method-name "hashCode")
       (if (or (cseq? obj) (empty-list-t? obj) (jolt-lazyseq? obj))
           (jolt-java-hashcode obj)
           (jolt-hash obj)))
      ((string=? method-name "equals")
       (and (pair? rest) (jolt-dot-equals obj (car rest))))
      ((string=? method-name "__methodImplCache") jolt-nil)
      ((jrec? obj)
       (let ((boxed (dot-coll-method obj method-name rest)))
         (if boxed
             (car boxed)
             (dispatch-miss obj method-name rest))))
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
           "Cannot invoke \""
           method-name
           "\" because the target is null")))
      ((fx=? argc 0)
       (throw-jvm
         'IllegalArgumentException
         (string-append
           "No matching field found: "
           (class-munge-name bare)
           " for class "
           (guard (e (#t "?")) (jolt-class-name obj)))))
      (else
       (throw-jvm
         'IllegalArgumentException
         (string-append "No matching method " (class-munge-name method-name)
           " found taking " (number->string argc) " args for class "
           (guard (e (#t "?")) (jolt-class-name obj))))))))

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
          (loop (jolt-seq (seq-more s)))))))

(define (rd-for-each-entries obj f)
  (let loop ((s (jolt-seq obj)))
    (if (jolt-nil? s)
        (list jolt-nil)
        (let ((e (seq-first s)))
          (jolt-fi-call f "accept" (jolt-nth e 0) (jolt-nth e 1))
          (loop (jolt-seq (seq-more s)))))))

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

(define (set-rd-coll-hooks! to-array map-default)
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

(define (dot-coll-method obj name args)
  (cond
    ((string=? name "count") (list (jolt-count obj)))
    ((and (string=? name "seq") (null? args))
     (list (jolt-seq obj)))
    ((string=? name "nth")
     (dot-coll-has! obj name args '(vec))
     (list (apply jolt-nth obj args)))
    ((string=? name "get")
     (let ((k (dot-coll-kind-fast obj)))
       (cond
         ((eq? k 'queue) (no-method-throw name obj (length args)))
         ((memq k dck-list) (list (jolt-nth obj (car args))))
         (else (list (apply jolt-get obj args))))))
    ((string=? name "valAt")
     (dot-coll-has! obj name args dck-assoc)
     (list (apply jolt-get obj args)))
    ((string=? name "containsKey")
     (dot-coll-has! obj name args dck-assoc)
     (list (jolt-contains? obj (car args))))
    ((and (string=? name "contains")
          (or (dot-coll-kind-fast obj)
              (rd-instance-of? "java.util.Collection" obj)))
     (dot-coll-has! obj name args dck-coll)
     (list
       (if (or (pset? obj) (htable-sorted-set? obj))
           (jolt-contains? obj (car args))
           (if (dot-coll-index-of obj (car args) #f) #t #f))))
    ((string=? name "size") (list (jolt-count obj)))
    ((string=? name "isEmpty") (list (jolt-empty? obj)))
    ((string=? name "forEach")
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
    ((string=? name "hashCode") (list (jolt-java-hashcode obj)))
    ((string=? name "cons") (list (jolt-conj obj (car args))))
    ((or (string=? name "assoc") (string=? name "assocN"))
     (dot-coll-has!
       obj
       name
       args
       (if (string=? name "assoc") dck-assoc '(vec)))
     (list (jolt-assoc obj (car args) (cadr args))))
    ((string=? name "without")
     (dot-coll-has! obj name args '(map smap))
     (list (jolt-dissoc obj (car args))))
    ((string=? name "disjoin")
     (dot-coll-has! obj name args '(set sset))
     (list (jolt-disj obj (car args))))
    ((string=? name "pop")
     (dot-coll-has! obj name args dck-stack)
     (list (jolt-pop obj)))
    ((string=? name "peek")
     (dot-coll-has! obj name args dck-stack)
     (list (jolt-peek obj)))
    ((string=? name "equiv")
     (list (if (jolt= obj (car args)) #t #f)))
    ((string=? name "asTransient")
     (list (jolt-transient-new obj)))
    ((string=? name "meta") (list (jolt-meta obj)))
    ((string=? name "withMeta")
     (list (jolt-with-meta obj (car args))))
    ((and (jolt-map-entry? obj)
          (or (string=? name "key") (string=? name "getKey")))
     (list (jolt-nth obj 0)))
    ((and (jolt-map-entry? obj)
          (or (string=? name "val") (string=? name "getValue")))
     (list (jolt-nth obj 1)))
    ((and (jolt-map? obj) (string=? name "keySet"))
     (list (apply jolt-hash-set (seq->list (jolt-keys obj)))))
    ((and (jolt-map? obj) (string=? name "values"))
     (list (apply jolt-vector (seq->list (jolt-vals obj)))))
    ((and (jolt-map? obj)
          (string=? name "entrySet")
          (jrec-record? obj))
     (list (apply jolt-hash-set (seq->list (jolt-seq obj)))))
    ((and (jolt-map? obj) (string=? name "entrySet"))
     (list (jolt-seq obj)))
    ((string=? name "iterator")
     (list (make-jiterator (jolt-seq obj))))
    ((and (string=? name "spliterator")
          persistent-spliterator-hook)
     (list (persistent-spliterator-hook obj)))
    ((string=? name "reduce")
     (when (and (dot-coll-kind-fast obj)
                (not (rd-instance-of?
                       (if (pair? (cdr args))
                           "clojure.lang.IReduceInit"
                           "clojure.lang.IReduce")
                       obj)))
       (no-method-throw name obj (length args)))
     (list
       (if (pair? (cdr args))
           (jolt-reduce (car args) (cadr args) obj)
           (jolt-reduce (car args) obj))))
    ((string=? name "entryAt")
     (dot-coll-has! obj name args dck-assoc)
     (list (dot-coll-core "find" obj (car args))))
    ((or (string=? name "indexOf")
         (string=? name "lastIndexOf"))
     (and (dot-coll-builtin! obj name args dck-list)
          (list
            (or (dot-coll-index-of
                  obj
                  (car args)
                  (string=? name "lastIndexOf"))
                -1))))
    ((string=? name "toArray")
     (and (dot-coll-builtin! obj name args dck-coll)
          (list
            (if (or (null? args) (not rd-to-array-into-hook))
                (dot-coll-core "to-array" obj)
                (rd-to-array-into-hook obj (car args))))))
    ((and (jolt-map? obj)
          (rd-mutator-in? rd-map-mutators name (length args)))
     (throw-jvm 'UnsupportedOperationException jolt-nil))
    ((and rd-map-default-hook
          (jolt-map? obj)
          (rd-mutator-in? rd-map-default-names name (length args)))
     (list
       (apply (rd-map-default-hook name (length args)) obj args)))
    ((string=? name "empty")
     (and (dot-coll-builtin! obj name args dck-all)
          (list (dot-coll-core "empty" obj))))
    ((string=? name "hasheq") (list (jolt-hasheq obj)))
    ((string=? name "kvreduce")
     (and (dot-coll-builtin! obj name args dck-assoc)
          (list (jolt-reduce-kv (car args) (cadr args) obj))))
    ((string=? name "first")
     (and (dot-coll-builtin! obj name args dck-seq)
          (list (jolt-first obj))))
    ((string=? name "next")
     (and (dot-coll-builtin! obj name args dck-seq)
          (list (jolt-next obj))))
    ((string=? name "more")
     (and (dot-coll-builtin! obj name args dck-seq)
          (list (jolt-rest obj))))
    ((string=? name "rseq")
     (and (dot-coll-builtin! obj name args '(vec sset smap))
          (list (jolt-rseq obj))))
    (else #f)))

(define (dot-coll-index-of coll x last?)
  (let loop ((s (jolt-seq coll)) (i 0) (found #f))
    (cond
      ((jolt-nil? s) found)
      ((jolt=2 (seq-first s) x)
       (if last? (loop (jolt-seq (seq-more s)) (fx+ i 1) i) i))
      (else (loop (jolt-seq (seq-more s)) (fx+ i 1) found)))))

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
       (jrec-own-slot-store! obj i #t v))
      ((jrec-own-slot-layout? obj k i n)
       (let* ((flags (vector-ref (jrdesc-ifc-of obj) 15))
              (dbl? (and flags
                         (fx< i (vector-length flags))
                         (vector-ref flags i)
                         #t)))
         (set-box!
           site
           (if dbl? (cons (jrec-desc obj) #t) (jrec-desc obj)))
         (jrec-own-slot-store! obj i dbl? v)))
      (else (jolt-set-field! obj k v)))))

(define (jrec-own-slot-store! obj i dbl? v)
  (let ((v2 (if (and dbl? (number? v) (not (flonum? v)))
                (exact->inexact v)
                v)))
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
    (if (string=? method-name "getClass")
        (jolt-class obj)
        'pass)))

(define (invoke-declared-method f obj name rest)
  (if (and (null? rest)
           (or (string=? name "hashCode") (string=? name "hasheq")))
      (call-declared-hash f obj)
      (apply jolt-invoke f obj rest)))

(define-record-type jreify
  (fields methods protos delegate (mutable cname))
  (nongenerative chez-jreify-v3))

(register-code-value! jreify?)

(define (reify-method-ref obj name)
  (and (jreify? obj)
       (let* ((m (jreify-methods obj))
              (i (hashtable-ref (car m) name #f)))
         (and i (vector-ref (cdr m) i)))))

(define (reify-delegate obj)
  (and (jreify? obj) (jreify-delegate obj)))

(define (reify-declared-hash x)
  (or (reify-method-ref x "hasheq")
      (reify-method-ref x "hashCode")))

(register-hash-arm!
  (lambda (x) (and (jreify? x) (reify-declared-hash x) #t))
  (lambda (x) (call-declared-hash (reify-declared-hash x) x)))

(define (eq-ipc? x)
  (jolt-truthy?
    (jolt-invoke1 (var-deref "clojure.core" "coll?") x)))

(define (reify-equiv=? a b)
  (cond
    ((eq? a b) #t)
    ((jolt-nil? a) #f)
    ((reify-method-ref a "equiv") =>
     (lambda (ea) (jolt-truthy? (jolt-invoke ea a b))))
    ((and (not (jreify? a)) (eq-ipc? a))
     (and (jrec? a) (jrec-equiv=? a b)))
    ((reify-method-ref b "equiv") =>
     (lambda (eb) (jolt-truthy? (jolt-invoke eb b a))))
    ((and (not (jreify? b)) (eq-ipc? b))
     (and (jrec? b) (jrec-equiv=? b a)))
    ((reify-method-ref a "equals") =>
     (lambda (m) (jolt-truthy? (jolt-invoke m a b))))
    ((jrec? a) (jrec-equiv=? a b))
    (else #f)))

(define (reify-declares-eq? x)
  (and (jreify? x)
       (or (reify-method-ref x "equals")
           (reify-method-ref x "equiv"))
       #t))

(register-eq-arm!
  (lambda (a b)
    (or (reify-declares-eq? a) (reify-declares-eq? b)))
  reify-equiv=?)

(register-get-arm!
  jreify?
  (lambda (coll k d)
    (let ((m (reify-method-ref coll "valAt")))
      (cond
        (m
         (if (and (jolt-nil? d) (proc-accepts? m 2))
             (jolt-invoke m coll k)
             (jolt-invoke m coll k d)))
        ((and (reify-method-ref coll "get")
              (reify-declares-class?
                (jreify-protos coll)
                "java.util.Map"))
         (let ((g (reify-method-ref coll "get"))
               (ck (or (reify-method-ref coll "containsKey")
                       (and abstract-class-method-hook
                            (abstract-class-method-hook
                              coll
                              "containsKey")))))
           (if ck
               (if (jolt-truthy? (jolt-invoke ck coll k))
                   (jolt-invoke g coll k)
                   d)
               (let ((v (jolt-invoke g coll k))) (if (jolt-nil? v) d v)))))
        ((and abstract-class-method-hook
              (abstract-class-method-hook coll "containsKey")) =>
         (lambda (ck)
           (if (jolt-truthy? (ck coll k))
               (record-method-dispatch coll "get" (list->cseq (list k)))
               d)))
        (else d)))))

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
         (slots (make-hashtable string-hash string=?))
         (fns (make-vector (length ks))))
    (let loop ((ks ks) (i 0))
      (unless (null? ks)
        (let ((p (car ks)))
          (hashtable-set!
            slots
            (if (keyword? p) (keyword-t-name p) p)
            i)
          (vector-set! fns i (jolt-get methods-map p jolt-nil))
          (loop (cdr ks) (fx+ i 1)))))
    (make-jreify (cons slots fns) protos delegate #f)))

(define reify-shape-memo (make-weak-eq-hashtable))

(define reify-shape-mu (make-mutex))

(define (reify-shape-layout shape)
  (or (hashtable-ref reify-shape-memo shape #f)
      (let* ((names (seq->list (jolt-nth shape 0)))
             (slots (make-hashtable string-hash string=?))
             (protos (reify-proto-names (seq->list (jolt-nth shape 1))))
             (layout (vector slots protos
                       (and (fx>? (jolt-count shape) 2) (jolt-nth shape 2))
                       #f names)))
        (let loop ((ns names) (i 0))
          (unless (null? ns)
            (hashtable-set! slots (car ns) i)
            (loop (cdr ns) (fx+ i 1))))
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
                  (hashtable-set! t slots (cons (cons proto gen) cur)))))))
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

(define reify-class-graph-hook (lambda (name ifaces) #f))

(define (make-reified-at shape . fns)
  (let ((layout (if (vector? shape)
                    shape
                    (reify-shape-layout shape))))
    (unless (vector-ref layout 3)
      (vector-set! layout 3 #t)
      (for-each
        (lambda (m fn)
          (for-each
            (lambda (p) (protocol-impl-hook p m fn))
            (vector-ref layout 1)))
        (vector-ref layout 4)
        fns))
    (make-jreify
      (cons (vector-ref layout 0) (list->vector fns))
      (vector-ref layout 1)
      #f
      (vector-ref layout 2))))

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
  (lambda (x) (and (jreify? x) (reify-method-ref x "seq") #t))
  self-seq-arm)

(register-count-arm!
  (lambda (x)
    (and (jreify? x) (reify-method-ref x "count") #t))
  (lambda (x)
    (jnum->exact (jolt-invoke (reify-method-ref x "count") x))))

(register-seq-arm!
  iface-iterator-cursor
  (lambda (x) (jolt-seq (iterator-cursor->seq x))))

(register-seq-arm!
  (lambda (x)
    (and (iface-iterator-obj x)
         (not (iface-iterator-cursor x))))
  (lambda (x)
    (jolt-seq (record-method-dispatch x "iterator" jolt-nil))))

(define (iface-seqable? v)
  (and (or (jrec? v) (jreify? v))
       (or (and (iface-method v "seq" #f) #t)
           (and (iface-method v "iterator" #f) #t))))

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
       (let ((ans (and (jolt-satisfies-walk obj pn-str) #t)))
         (jolt-with-mutex
           reify-satisfies-mu
           (let ((t (or (hashtable-ref reify-satisfies-memo protos #f)
                        (let ((t (make-weak-eq-hashtable)))
                          (hashtable-set! reify-satisfies-memo protos t)
                          t))))
             (hashtable-set! t pn-str (cons epoch ans))))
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
            (let* ((pe jolt-proto-epoch)
                   (ge jch-graph-epoch)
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
          (when ti
            (let ((pi (hashtable-ref ti pn-str #f)))
              (when (and pi (hashtable-ref pi extend-mark #f))
                (let ((r (let loop ((rs retired))
                           (cond
                             ((null? rs) #f)
                             ((string=? (cdar rs) tag) (caar rs))
                             (else (loop (cdr rs)))))))
                  (set! out
                    (cons
                      (if r
                          (jolt-retired-class-token r)
                          (jolt-symbol jolt-nil tag))
                      out))))))))
      (jolt-with-mutex rec-tbl-mu (hashtable-keys type-registry)))
    (if (null? out) jolt-nil (list->cseq out))))

(register-str-render!
  jrec?
  (lambda (v)
    (let ((f (find-method-any-protocol
               (jrec-rtag v)
               "toString")))
      (if f
          (jolt-invoke f v)
          (string-append
            (jolt-class-name v)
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

(define (register-record-tag! tag)
  (jolt-with-mutex
    rec-tbl-mu
    (hashtable-set! chez-record-type-tbl tag #t)
    (let ((fks (hashtable-ref chez-record-fields-tbl tag #f)))
      (when fks (chez-record-field-kws-add! fks))))
  (chez-infer-registry-bump!)
  (let ((protos (filter
                  (lambda (s) (not (string=? s "clojure.lang.IType")))
                  (jch-direct-supers tag))))
    (jch-set-supers!
      tag
      (append
        protos
        '("clojure.lang.IRecord" "clojure.lang.IObj" "clojure.lang.IPersistentMap"
           "java.util.Map" "clojure.lang.IHashEq"
           "java.io.Serializable")))))

(define (register-record-type! name-sym)
  (let ((tag (string-append
               (chez-current-ns)
               "."
               (symbol-t-name name-sym))))
    (jolt-with-mutex
      rec-tbl-mu
      (hashtable-set! chez-record-type-tbl tag #t)
      (let ((fks (hashtable-ref chez-record-fields-tbl tag #f)))
        (when fks (chez-record-field-kws-add! fks))))
    (chez-infer-registry-bump!)
    (let ((protos (filter
                    (lambda (s) (not (string=? s "clojure.lang.IType")))
                    (jch-direct-supers tag))))
      (jch-set-supers!
        tag
        (append
          protos
          '("clojure.lang.IRecord" "clojure.lang.IObj" "clojure.lang.IPersistentMap"
             "java.util.Map" "clojure.lang.IHashEq"
             "java.io.Serializable"))))
    (let ((ctor (hashtable-ref class-ctors-tbl tag #f))
          (shape (hashtable-ref
                   chez-record-shapes-tbl
                   (string-append
                     (chez-current-ns)
                     "/->"
                     (symbol-t-name name-sym))
                   #f)))
      (when (and ctor shape)
        (user-type-statics-merge!
          tag
          (list
            (cons
              "create"
              (lambda (m)
                (let ((kws (vector-ref shape 0)))
                  (let loop ((rec (apply
                                    ctor
                                    (map (lambda (k) (jolt-get m k)) kws)))
                             (ks (seq->list (jolt-seq (jolt-keys m)))))
                    (cond
                      ((null? ks) rec)
                      ((member (car ks) kws) (loop rec (cdr ks)))
                      (else
                       (loop
                         (jolt-assoc rec (car ks) (jolt-get m (car ks)))
                         (cdr ks)))))))))))))
  jolt-nil)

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
  "protocol-resolve-meta"
  (lambda (pn mn msym obj)
    (protocol-resolve-meta pn mn msym obj)))

(def-var! "clojure.core" "satisfies?" jolt-satisfies?)

(def-var! "clojure.core" "extenders" extenders)

(def-var!
  "jolt.host"
  "type-satisfies?"
  (lambda (type-tag proto)
    (type-satisfies?
      (or (deftype-tag-for-jvm-name type-tag) type-tag)
      proto)))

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

(def-var!
  "jolt.host"
  "protocol-key-of"
  (lambda (sym)
    (or (and (symbol-t? sym)
             (let ((v (jolt-resolve sym)))
               (and (var-cell? v) (protocol-value-key (var-cell-root v)))))
        (and (symbol-t? sym)
             (not (symbol-t-ns sym))
             (let* ((nm (symbol-t-name sym))
                    (n (string-length nm))
                    (i (let loop ((k (- n 1)))
                         (cond
                           ((< k 1) #f)
                           ((char=? (string-ref nm k) #\.) k)
                           (else (loop (- k 1)))))))
               (and i
                    (< (+ i 1) n)
                    (let* ((ns-part (list->string
                                      (map (lambda (c)
                                             (if (char=? c #\_) #\- c))
                                           (string->list
                                             (substring nm 0 i)))))
                           (name-part (substring nm (+ i 1) n))
                           (cell (var-cell-lookup ns-part name-part)))
                      (and cell
                           (protocol-value-key (var-cell-root cell)))))))
        jolt-nil)))

(def-var!
  "clojure.core"
  "make-reified"
  (lambda (mm . rest) (apply make-reified mm rest)))

(def-var! "clojure.core" "make-reified-at" make-reified-at)

(def-var!
  "clojure.core"
  "record-method-dispatch"
  (lambda (obj m rest) (record-method-dispatch obj m rest)))

