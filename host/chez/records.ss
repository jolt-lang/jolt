;; records.ss — the jrec layout: the value representation shared by
;; deftype/defrecord, its type/shape registries, equality/hash, and printing.
;;
;; A record is a `jrec`: a shared per-type descriptor + field values inline in
;; declared order, plus an extension map for any non-field keys assoc'd on
;; (jolt-nil when there are none — the common case). This lays fields out like a
;; native struct: construction allocates one heap object, and a field read is a
;; direct slot, not a list scan. It is map?/coll?, equal to another jrec of the
;; same type with equal fields (never equal to a plain map), and prints as
;; #ns.Name{...}. (get r :jolt/deftype) on a defrecord returns the tag, so the
;; overlay record? predicate works unchanged. Only a defrecord is a map: a bare
;; deftype has no key lookup but the one it declares (jrec-ref).
;;
;; The deftype/defrecord + defprotocol/extend-type subsystem spans four files,
;; loaded in this order (rt.ss) — form order across them is load-bearing:
;;   records.ss          — this file: layout, registries, equality/hash, print
;;   records-coll.ss     — jrec arms on the collection dispatchers
;;   protocols.ss        — protocol registry, resolution, dispatch caches
;;   records-dispatch.ss — .method interop dispatch, reify, def-var! surface
;;
;; Loaded after collections/seq/values/converters/printing/transients/multimethods
;; (the dispatchers the arms wrap + chez-current-ns).

;; Defined above the jrec family, whose wide constructor uses them.
;; V as a field of KIND (chez-field-prim-kind) holds it. A ^long field takes
;; RT.longCast, as a ^long parameter does.
(define-syntax jrec-prim-coerce
  (syntax-rules ()
    ((_ kind v)
     (let ((k kind))
       (cond ((not k) v)
             ((eq? k #t) (jolt-rec-dbl v))
             ((fixnum? v) v)
             (else (jolt->fx v)))))))
;; Whether V is already what a field of KIND holds.
(define-syntax jrec-prim-fits?
  (syntax-rules ()
    ((_ kind v)
     (let ((k kind))
       (cond ((not k) #t) ((eq? k #t) (flonum? v)) (else (fixnum? v)))))))
(define-syntax jrec-flag-coerce
  (syntax-rules ()
    ((_ flags i v)
     (let ((fs flags))
       (jrec-prim-coerce (and fs (fx< i (vector-length fs)) (vector-ref fs i)) v)))))

;; The per-type descriptor: built once at deftype/defrecord definition and shared
;; by every instance. Holds the tag, the field keywords in declared order, an
;; eq?-keyed keyword->index table (field keys are interned, so identity lookup),
;; and a per-type protocol-method cache: an eq?-hashtable keyed by an INTERNED
;; (proto . method) identity -> impl fn (populated lazily/mirrored from the
;; string-keyed type-registry at register time). protocol-resolve's record branch
;; reads it with one field read + one eq?-ref instead of recomputing the tag and
;; protocol-resolution reads it with one field read + one eq?-ref instead of
;; recomputing the tag and walking three nested string tables. ptable is #f
;; (uninitialized) until the first register-protocol-method for this desc; a
;; stale (pre-redef) descriptor has its ptable set to #f explicitly so lookups
;; fall back to the string registry. See register-protocol-method / protocol-resolve.
;; The FIELD LIST IS FROZEN: a jrec rides raw in a jolt.image dump and carries its
;; descriptor with it, so a released image holding any record stops restoring the
;; moment this layout changes (the same trap jolt-ref-v1 sprang in v0.6.5).
;; test/chez/fixtures/image-v0.6.8-record.image is the tripwire. Per-type derived
;; state goes in jrdesc-ifc-tbl instead — see jrdesc-ifc-of.
(define-record-type (jrdesc make-jrdesc-rec jrdesc?)
  (fields tag fkeys index (mutable ptable))
  (nongenerative chez-jrdesc-v3))
(define (make-jrdesc tag fkey-list)
  (let ((index (make-eq-hashtable)))
    (let loop ((ks fkey-list) (i 0))
      (unless (null? ks) (hashtable-set! index (car ks) i) (loop (cdr ks) (+ i 1))))
    (make-jrdesc-rec tag (list->vector fkey-list) index #f)))
;; declared field count of a descriptor (== the record's arity: a desc is built from
;; the same field list as its ctor). jrec-field-ref dispatches on this fixnum so Chez
;; compiles the case to a jump/binary search instead of an arity-predicate chain.
(define (jrdesc-nfields d) (vector-length (jrdesc-fkeys d)))
;; An instance: the shared descriptor + an extension map (jolt-nil unless
;; non-field keys have been assoc'd on) + the field values INLINE in the record,
;; at any width, as a JVM deftype class holds one real field per declared field.
;; Up to eight fields the types are declared here, jrec1..jrec8, each a child of
;; jrec carrying desc+ext+hasheq+meta as inherited fields. A wider type's record
;; type is made when the first type of that width is defined (jrec-wide-rtd), a
;; child of jrec with the same four fields first, so field I of a record of any
;; width is record slot 4 + I. One heap object per record, and a field read is a
;; direct slot. jrec-desc/jrec-ext are inherited accessors, so every child
;; answers them — desc-keyed dispatch/PIC stays uniform.
;;
;; The Gambit host (gen-records.ss expands this use with a trailing `gambit`)
;; cannot make a record type at run time, so there a type wider than eight keeps
;; its fields in a value vector, jrec* (desc+ext+hasheq+meta + vals): two heap
;; objects, a vector indirection per read.
;;
;; WIDE-N bounds the fixed-arity code generated for wide types on Chez: the
;; constructor's positional arity, assoc's copy, jrec-copy. A type wider than
;; that still gets one inline record, built through apply over a list, as the
;; JVM's positional factory takes a type past twenty fields through `& overage`.
(define-syntax define-jrec-family
  (lambda (x)
    (syntax-case x ()
      ((_ max-n wide-n . host-opt)
       (let ((tid (car (syntax->list x))) (mn (syntax->datum #'max-n))
             (wn (syntax->datum #'wide-n))
             (gambit? (equal? (syntax->datum #'host-opt) '(gambit))))
         (define (range lo hi)
           (let loop ((i hi) (acc '())) (if (< i lo) acc (loop (- i 1) (cons i acc)))))
         (define (sym fmt . args) (string->symbol (apply format #f fmt args)))
         (define (fsym i) (sym "f~a" i))
         (define (asym i) (sym "a~a" i))
         (define (pred k) (sym "jrec~a?" k))
         (define (rtname k) (sym "jrec~a" k))
         (define (mkname k) (sym "make-jrec~a" k))
         (define (ngname k) (sym "chez-jrec~av3" k))
         (define (acc k i) (sym "jrec~a-f~a" k i))
         (define (mut k i) (sym "jrec~a-f~a-set!" k i))
         (define (fsyms k) (map fsym (range 0 (- k 1))))
         ;; the per-width clauses past MN: Chez only. Gambit's spill copy, ctor and
         ;; vector build take a value vector at any width, so its wide types go
         ;; through the else arms and the variadic ctor.
         (define wide-ks (if gambit? '() (range (+ mn 1) wn)))
         ;; The base type jrec (desc ext hasheq meta) is defined in values.ss,
         ;; ahead of the dispatchers that test jrec?; the children inherit its
         ;; four fields. make-jrecN is the raw ctor, so every call passes the
         ;; hasheq slot's 0 and the meta slot's jolt-nil explicitly — a ctor
         ;; protocol would keep the old arity but
         ;; costs two closure hops per construction (measured 40 -> 64 ns). The
         ;; slot makes the family's layout image surface: every nongenerative
         ;; tag bumps with it, and state-image.ss reads older images through a
         ;; legacy arm.
         (define (child-def k)
           `(define-record-type (,(rtname k) ,(mkname k) ,(pred k))
              (parent jrec)
              (fields ,@(map (lambda (f) `(mutable ,f)) (fsyms k)))
              (nongenerative ,(ngname k))))
         ;; --- the wide layout, per host ---------------------------------------
         ;; Chez: the record type of width N, made once per process under its
         ;; nongenerative uid chez-jrecw<N>-v1 (so an image's records restore
         ;; into it), parent jrec. Published copy-on-write in a vector the
         ;; reader indexes without a lock; a miss takes the mutex and looks
         ;; again. Those uids are image surface, like the declared family's.
         (define wide-defs
           (if gambit?
               '((define-record-type (jrec* make-jrec* jrec*?)
                   (parent jrec) (fields (mutable vals)) (nongenerative chez-jrecsp-v3)))
               '((define jrec-wide-rtd-vec (make-vector 0 #f))
                 (define jrec-wide-mu (make-mutex))
                 (define (jrec-wide-rtd-make n)
                   (make-record-type-descriptor
                     (string->symbol (format "jrec~a" n)) (record-type-descriptor jrec)
                     (string->symbol (format "chez-jrecw~a-v1" n)) #f #f
                     (let ((v (make-vector n)))
                       (do ((i 0 (fx+ i 1))) ((fx=? i n) v)
                         (vector-set! v i (list 'mutable (string->symbol (format "f~a" i))))))))
                 (define (jrec-wide-rtd n)
                   (let ((v jrec-wide-rtd-vec))
                     (or (and (fx<? n (vector-length v)) (vector-ref v n))
                         (jolt-with-mutex jrec-wide-mu
                           (let ((v jrec-wide-rtd-vec))
                             (or (and (fx<? n (vector-length v)) (vector-ref v n))
                                 (let ((r (jrec-wide-rtd-make n))
                                       (nv (make-vector (fxmax (fx+ n 1) (vector-length v)) #f)))
                                   (do ((i 0 (fx+ i 1))) ((fx=? i (vector-length v)))
                                     (vector-set! nv i (vector-ref v i)))
                                   (vector-set! nv n r)
                                   (memory-order-release)
                                   (set! jrec-wide-rtd-vec nv)
                                   r)))))))
                 ;; a wide record from its field values in a list, past WIDE-N
                 (define (jrec-wide-make/list rtd desc ext hasheq meta fields)
                   (apply sa-record-proc rtd desc ext hasheq meta fields))
                 ;; RTD's own fields read back in order, for that same path
                 (define (jrec-wide-fields/list src n ov ov-val)
                   (let loop ((i (fx- n 1)) (acc '()))
                     (if (fx<? i 0) acc
                         (loop (fx- i 1)
                               (cons (if (eqv? ov i) ov-val (sa-record-slot src (fx+ 4 i))) acc))))))))
         ;; jrec-inline-max: the widest type whose fields sit in record slots
         ;; (records-dispatch.ss jrec-field-place reads it)
         (define inline-max-def
           `(define jrec-inline-max ,(if gambit? mn (most-positive-fixnum))))
         ;; On Chez every width sits in record slots 4.., so the field ops are
         ;; one descriptor read and one slot access at any width, where a
         ;; per-width cond of family predicates cost 6-8 ns a call (a record
         ;; compare reads every field twice). A descriptor is only ever given to
         ;; records of its own type's layout, so its field count bounds the
         ;; slot. Gambit keeps the family accessors and the jrec* spill.
         (define nfields-def
           (if gambit?
               `(define (jrec-nfields r)
                  (cond ,@(map (lambda (k) `((,(pred k) r) ,k)) (range 1 mn))
                        ((jrec*? r) (vector-length (jrec*-vals r)))
                        (else 0)))
               '(define (jrec-nfields r)
                  (if (jrec? r) (jrdesc-nfields (jrec-desc r)) 0))))
          (define (ref-case k)
            `((,k)
              (case i
                ,@(map (lambda (i) `((,i) (,(acc k i) r))) (range 0 (- k 1)))
                (else (error 'jrec-field-ref "index out of range" i)))))
          (define fieldref-def
            (if gambit?
                `(define (jrec-field-ref r i)
                   (case (jrdesc-nfields (jrec-desc r))
                     ,@(map ref-case (range 1 mn))
                     (else (if (jrec*? r) (vector-ref (jrec*-vals r) i)
                               (error 'jrec-field-ref "not a fielded record" r)))))
                '(define (jrec-field-ref r i)
                   (if (and (fixnum? i) (fx<? -1 i (jrdesc-nfields (jrec-desc r))))
                       (sa-record-slot r (fx+ 4 i))
                       (error 'jrec-field-ref "index out of range" i)))))
          ;; jrec-field-ref/u: field I of R where the caller has already bounded
          ;; I by R's descriptor (a loop to its field count). Unchecked on Chez.
          (define fieldref-u-def
            (if gambit?
                '(define (jrec-field-ref/u r i) (jrec-field-ref r i))
                '(define-syntax jrec-field-ref/u
                   (syntax-rules () ((_ r i) (sa-record-slot r (fx+ 4 i)))))))
         (define (set-branch k)
           `((,(pred k) r)
             (case i
               ,@(map (lambda (i) `((,i) (,(mut k i) r v))) (range 0 (- k 1)))
               (else (error 'jrec-field-set! "index out of range" i)))))
         (define fieldset-def
           (if gambit?
               `(define (jrec-field-set! r i v)
                  (cond ,@(map set-branch (range 1 mn))
                        ((jrec*? r) (vector-set! (jrec*-vals r) i v))
                        (else (error 'jrec-field-set! "not a fielded record" r))))
               '(define (jrec-field-set! r i v)
                  (if (and (jrec? r) (fixnum? i) (fx<? -1 i (jrdesc-nfields (jrec-desc r))))
                      (sa-record-slot-set! r (fx+ 4 i) v)
                      (error 'jrec-field-set! "not a fielded record" r)))))
         (define (fieldat-branch k)
           `((,(pred k) r)
             (case i
               ,@(map (lambda (i) `((,i) (,(acc k i) r))) (range 0 (- k 1)))
               (else (jolt-get r k)))))
         (define fieldat-def
           (if gambit?
               `(define (jrec-field-at r i k)
                  (cond ,@(map fieldat-branch (range 1 mn))
                        ((jrec*? r) (if (fx< i (vector-length (jrec*-vals r)))
                                        (vector-ref (jrec*-vals r) i) (jolt-get r k)))
                        (else (jolt-get r k))))
               ;; jrec? proves the descriptor slot, and a record's descriptor is
               ;; always a jrdesc, so both are read in place: through the jrdesc-nfields
               ;; call every (:f r) cost a frame and 60 instructions (binary-trees 1.2x)
               '(define (jrec-field-at r i k)
                  (if (and (jrec? r) (fixnum? i)
                           (fx<? -1 i (vector-length (sa-record-slot (sa-record-slot r 0) 1))))
                      (sa-record-slot r (fx+ 4 i))
                      (jolt-get r k)))))
          (define ctor-vec-def
            `(define jrec-ctor-vec (vector ,@(map mkname (range 0 mn)))))
          ;; a wide record of K fields, field J from (FIELD J): Chez allocates the
          ;; width's record type with $record, inline at any width; Gambit fills
          ;; a jrec*'s value vector
          (define (wide-alloc k rtd desc ext hasheq meta field)
            (if gambit?
                `(make-jrec* ,desc ,ext ,hasheq ,meta (vector ,@(map field (range 0 (- k 1)))))
                `(sa-record ,rtd ,desc ,ext ,hasheq ,meta ,@(map field (range 0 (- k 1))))))
          (define (wide-slot k src j)
            (if gambit? `(vector-ref (jrec*-vals ,src) ,j) `(sa-record-slot ,src ,(+ 4 j))))
          ;; make-jrec-from-existing: build a fresh jrec of SRC's type sharing its
          ;; descriptor, with EXT and field values copied straight from SRC's inline
          ;; slots (direct reads — no intermediate field vector, no vector->list, no
          ;; rest-list allocation). When OV is a fixnum field index that one slot takes
          ;; OV-VAL instead (the assoc path's changed field); OV #f copies every field
          ;; verbatim (dissoc / meta-copy). A wide record's type is SRC's own.
          ;; A field of the declared family is read unchecked on Chez, as a wide
          ;; one is: the descriptor's field count already fixed SRC's type, and
          ;; at optimize-level 2 each jrecN-fI tests it again (eight tests in an
          ;; eight-field copy, a third of an assoc).
          (define (narrow-slot k src j)
            (if gambit? `(,(acc k j) ,src) `(sa-record-slot ,src ,(+ 4 j))))
          (define (fromexisting-clause k)
            `((,k) (,(mkname k) desc ext 0 meta
                    ,@(map (lambda (j) `(if (eq? ov ,j) ov-val ,(narrow-slot k 'src j)))
                           (range 0 (- k 1))))))
          (define (fromexisting-wide k)
            `((,k) ,(wide-alloc k '(record-rtd src) 'desc 'ext 0 'meta
                                (lambda (j) `(if (eq? ov ,j) ov-val ,(wide-slot k 'src j))))))
          (define fromexisting-def
            `(define (make-jrec-from-existing src ov ov-val ext)
               (let ((desc (jrec-desc src)) (meta (jrec-meta src)))
                 (case (jrdesc-nfields desc)
                   ((0) (make-jrec0 desc ext 0 meta))
                   ,@(map fromexisting-clause (range 1 mn))
                   ,@(map fromexisting-wide wide-ks)
                   (else
                    ,(if gambit?
                         '(let ((nv (jrec-vec-copy (jrec*-vals src))))
                            (when ov (vector-set! nv ov ov-val))
                            (make-jrec* desc ext 0 meta nv))
                         '(jrec-wide-make/list (record-rtd src) desc ext 0 meta
                            (jrec-wide-fields/list src (jrdesc-nfields desc) ov ov-val))))))))
          ;; jrec-copy: a fresh record equal to SRC in every slot, its cached
          ;; hasheq included (equal contents hash alike). Only for a defrecord,
          ;; whose fields never change: the Gambit spill copy shares the vals vector.
          (define (copy-clause k)
            `((,k) (,(mkname k) desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)
                    ,@(map (lambda (j) (narrow-slot k 'src j)) (range 0 (- k 1))))))
          (define (copy-wide k)
            `((,k) ,(wide-alloc k '(record-rtd src) 'desc '(jrec-ext src) '(jrec-hasheq src)
                                '(jrec-meta src) (lambda (j) (wide-slot k 'src j)))))
          (define copy-def
            `(define (jrec-copy src)
               (let ((desc (jrec-desc src)))
                 (case (jrdesc-nfields desc)
                   ((0) (make-jrec0 desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)))
                   ,@(map copy-clause (range 1 mn))
                   ,@(map copy-wide wide-ks)
                   (else
                    ,(if gambit?
                         '(make-jrec* desc (jrec-ext src) (jrec-hasheq src) (jrec-meta src)
                                      (jrec*-vals src))
                         '(jrec-wide-make/list (record-rtd src) desc (jrec-ext src)
                            (jrec-hasheq src) (jrec-meta src)
                            (jrec-wide-fields/list src (jrdesc-nfields desc) #f #f))))))))
          ;; make-jrec-wide: a record of more than MN fields from a field vector
          ;; (make-jrec's wide arm)
          (define (fromvec-wide k)
            `((,k) ,(wide-alloc k '(jrec-wide-rtd n) 'desc 'ext 0 'jolt-nil
                                (lambda (j) `(vector-ref vals ,j)))))
          (define fromvec-def
            `(define (make-jrec-wide desc vals ext)
               (let ((n (vector-length vals)))
                 ,(if gambit?
                      '(make-jrec* desc ext 0 jolt-nil vals)
                      `(case n
                         ,@(map fromvec-wide wide-ks)
                         (else (jrec-wide-make/list (jrec-wide-rtd n) desc ext 0 jolt-nil
                                                    (vector->list vals))))))))
          ;; jrec-wide-ctor: the positional constructor of a type of N > MN
          ;; fields, as make-deftype-ctor's jrec-fixed-ctor is for the declared
          ;; family: one allocation at the positional arity. A value a ^double or
          ;; ^long field (CO) has to cast goes to SLOW, as does every other arity. #f past WIDE-N,
          ;; where the variadic path builds the record.
          (define (widector-clause k)
            (let ((as (map asym (range 0 (- k 1)))))
              `((,k)
                (let ((rtd ,(if gambit? #f `(jrec-wide-rtd ,k))))
                  (case-lambda
                    (,as (if (or (not co)
                                 (and ,@(map (lambda (j) `(jrec-prim-fits? (vector-ref co ,j) ,(asym j)))
                                             (range 0 (- k 1)))))
                             ,(wide-alloc k 'rtd 'desc 'jolt-nil 0 'jolt-nil asym)
                             (slow (list ,@as))))
                    (args (slow args)))))))
          (define widector-def
            `(define (jrec-wide-ctor n desc co slow)
               (case n
                 ,@(map widector-clause wide-ks)
                 (else #f))))
          (datum->syntax tid
            `(begin ,@(map child-def (range 1 mn))
                    ,@wide-defs
                    ,inline-max-def
                    ,nfields-def ,fieldref-def ,fieldref-u-def ,fieldset-def ,fieldat-def
                    ,ctor-vec-def ,fromexisting-def ,copy-def ,fromvec-def ,widector-def)))))))
(define-jrec-family 8 32)
;; compatibility ctor (desc vals-vector ext): dispatches to the native per-arity
;; ctor. The hot ctor paths (make-deftype-ctor / backend inline emission) build
;; the native ctor directly; this remains for meta-copy and callers still holding
;; a field vector.
(define (make-jrec desc vals ext)
  (let ((n (vector-length vals)))
    (if (fx<= n 8)
        (apply (vector-ref jrec-ctor-vec n) desc ext 0 jolt-nil (vector->list vals))
        (make-jrec-wide desc vals ext))))
;; One throwaway record, built here at load and reused, for the arm registries to
;; probe a candidate predicate against (reject-fast-type-claim!, values.ss).
;; Built ONCE rather than per registration: registrations also happen at runtime,
;; as user code defines records, and calling make-jrec from that context resolves
;; differently. collections.ss reaches it through probe-if-available, since it
;; loads before this file and the earliest arms register before it too.
(define jrec-fast-type-probe (make-jrec 'fast-type-probe (vector) jolt-nil))

(define (jrec-tag r) (jrdesc-tag (jrec-desc r)))
;; descriptor or #f — the dispatch key the inline cache eq?-scans. #f for a
;; non-record so a PIC site (and protocol-resolve's record branch) cheaply falls
;; through to the value-host-tags path without a separate type test.
(define (jrec-pic-desc x) (and (jrec? x) (jrec-desc x)))

;; defrecord vs deftype: a defrecord IS a map (map?/seq/keys/assoc over its
;; fields); a bare deftype is an opaque object with only its declared interfaces,
;; never a map (Clojure semantics). defrecord registers its type tag here; the
;; default jrec-as-map behaviour (map?/record?/field-seq) is gated on it, while
;; method dispatch (a deftype implementing ISeq/Counted/…) stays open to any jrec.
;; rec-tbl-mu serializes every MUTATION of the type/protocol/shape/clone tables
;; below, every WHOLE-TABLE scan of them, and the jolt-proto-epoch bump. Single-key
;; reads stay unlocked, on the split rt.ss spells out for var-table: these are
;; strong general hashtables, so an unlocked reader walks consistent structure and
;; the worst it sees is a stale miss. That is the point — find-protocol-method is
;; three probes on the protocol-DISPATCH path, and a mutex there would sit on
;; every protocol call in the program.
;;
;; The writers are deftype / defrecord / defprotocol / extend-type, which look
;; like load-time work but are not: extend-type inside a fn, an nREPL session, and
;; SCI all run them at any time from any thread. Three things went wrong without
;; this. The nested registries are built check-then-create, so two threads
;; extending different protocols on one type each made their own inner table and
;; one impl vanished with it. jolt-proto-epoch is a read-modify-write, so a lost
;; bump leaves a per-site inline cache tagged current while serving a superseded
;; impl. And find-method-any-protocol walks (hashtable-keys ti), which under a
;; concurrent registration returns trailing FILL slots — a hashtable-ref on 0
;; against a #f inner table, i.e. a crash on the dispatch path.
(define rec-tbl-mu (make-mutex))

(define chez-record-type-tbl (make-hashtable string-hash string=?))
;; The string-keyed lookup. jrec-record? answers from the per-type cache instead
;; (jrdesc-ifc-of), which is what derives its value; this is the one that reads the
;; table, so nothing recurses. Keyed by the REGISTRY tag (jrec-rtag): a
;; redefinition moves the flag to the retired descriptor's tag
;; (protocols.ss retire-type-desc!), so a defrecord's old instances stay records
;; and a deftype that takes the name over is not one.
(define (jrec-record?-uncached x)
  (and (jrec? x) (hashtable-ref chez-record-type-tbl (jrec-rtag x) #f) #t))
(define (jrec-record? x) (and (jrec? x) (vector-ref (jrdesc-ifc-of x) 3)))
;; every deftype/defrecord tag, and a simple-name -> tag index. An extend-protocol
;; in a DIFFERENT ns names the type bare (it is :import-ed), so register-method
;; resolves "Raw" to its real tag "a.util.Raw" here instead of prepending the
;; calling ns. The local ns is preferred, so a same-named local type still wins.
(define chez-deftype-tag-set (make-hashtable string-hash string=?))
;; ctor procedure -> its class tag: the type NAME var holds the ctor (a jolt-ism;
;; the JVM resolves it to the class), so class-key maps the ctor back to the
;; class for (ancestors TypeName) / (isa? x TypeName) / derive on the type.
;; COPY-ON-WRITE, because this one is read-mostly and write-almost-never: it is
;; written once per deftype/defrecord DEFINITION and read on multimethod dispatch
;; (mm-dispatch-val-canon), the class-tag chain and the interop path. A weak-eq
;; table cannot be read unlocked while another thread writes it — Chez's eq
;; adjust! relinks live cells in place with $set-tlc-next! (s/library.ss) and the
;; reader is unsafe primitive code, so a resize concurrent with a lookup hangs or
;; faults. But a mutex on THIS read path would sit on dispatch.
;;
;; So the writer copies under the lock and swaps the box; a reader unboxes once
;; and walks a table nobody will ever mutate again. The copy is O(number of
;; deftypes) and happens only at definition time. The GC's own rehash of a weak
;; table is not a factor: it stops the world.
(define chez-deftype-ctor-tag-box (box (make-weak-eq-hashtable)))
(define chez-deftype-ctor-tag-mu (make-mutex))
(define (deftype-ctor-tag p) (hashtable-ref (unbox chez-deftype-ctor-tag-box) p #f))
(define (deftype-ctor-tag-set! ctor tag)
  ;; The token is = to its Class (host-static-classes.ss), so pin its identity
  ;; hash to the class NAME's hash before anything can ask — =/hash have to agree
  ;; or a map keyed by one spelling answers nil for the other.
  (jolt-identity-hasheq-seed! ctor (jolt-hash tag))
  (jolt-with-mutex chez-deftype-ctor-tag-mu
    (let ((t (hashtable-copy (unbox chez-deftype-ctor-tag-box) #t)))  ; copy is weak too
      (hashtable-set! t ctor tag)
      (set-box! chez-deftype-ctor-tag-box t))))
;; A deftype/defrecord name used as a multimethod DISPATCH VALUE evaluates to its
;; class token (a procedure). A table files it under the type's Class, as the JVM
;; does: the class is = to the token with the same hash, so (get (methods f)
;; SomeType) finds it, and it stays apart from a string dispatch value spelled
;; like the class name. A (class x) or __type-tag dispatch value reaches it as an
;; exact key or through isa?, which takes the tag string for its class. Any
;; non-deftype dispatch value passes through unchanged. Called from
;; multimethods.ss (forward-referenced; records.ss loads after it but before any
;; user defmethod runs; jolt-class-for is the java layer's, loaded by then too).
(define (mm-dispatch-val-canon dval)
  (let ((tag (and (procedure? dval) (deftype-ctor-tag dval))))
    (if tag (jolt-class-for tag) dval)))
(define chez-simple-name-tag (make-hashtable string-hash string=?))
;; simple deftype/defrecord name -> its "ns.Name" tag, or #f. Used by the analyzer
;; (host-contract.ss) to resolve a bare class name to its class-name string.
(define (chez-deftype-simple->tag nm) (hashtable-ref chez-simple-name-tag nm #f))
;; type-tag STRING -> the shared jrdesc for that type (set at deftype/defrecord
;; ctor construction). Strong: a desc lives as long as any instance does (every
;; instance references it), so this never outlives the type. string=? because the
;; tag strings registered by extend-type/inline-method are fresh allocations, not
;; the ctor's exact object — equal tags must match. register-protocol-method
;; mirrors an impl into desc's ptable through this index so protocol-resolve's
;; record branch can resolve by descriptor identity.
(define chez-tag-desc (make-hashtable string-hash string=?))
;; ---- retired descriptors: a redefined type's old class ------------------------
;; Re-evaluating a deftype/defrecord makes a NEW class on the JVM. Instances built
;; before keep the old class: they are not instance? of the new one, their class is
;; not = to it, a record of the old class is not = to one of the new, and protocol
;; dispatch on them answers what the OLD class implemented -- its own inline
;; methods and the extend-type impls filed against it -- never what is extended
;; onto the new class afterwards.
;;
;; jolt keys a type's impls by its tag string, which the new definition takes over.
;; So a redefinition RETIRES the old descriptor: its impls move from the tag to a
;; registry tag of its own (TAG$jolt-retired$N) and this table maps the old
;; descriptor to it. Everything that asks the registry about an instance asks it
;; under jrec-rtag; what presents the type (its name, its print form, its hash)
;; still reads the real tag.
;;
;; Copy-on-write, like chez-deftype-ctor-tag-box: read on dispatch paths, written
;; only by a redefinition. #f until the first one, so a program that never
;; redefines a type pays one unbox per question.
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
(define (jrec-retired? r) (and (jrec? r) (jrdesc-retired? (jrec-desc r))))
;; Mint D's registry tag and record D as retired. Caller holds rec-tbl-mu.
(define (retire-desc! d)
  (let ((rtag (string-append (jrdesc-tag d) retired-tag-marker (number->string retired-tag-next))))
    (set! retired-tag-next (fx+ retired-tag-next 1))
    (let ((t (if (unbox retired-desc-box)
                 (hashtable-copy (unbox retired-desc-box) #t)
                 (make-weak-eq-hashtable))))
      (hashtable-set! t d rtag)
      (set-box! retired-desc-box t))
    rtag))
;; Every retired descriptor with its registry tag, as a list of pairs.
(define (retired-descs)
  (let ((t (unbox retired-desc-box)))
    (if t
        (let-values (((ks vs) (hashtable-entries t)))
          (let loop ((i 0) (acc '()))
            (if (fx=? i (vector-length ks)) acc
                (loop (fx+ i 1) (cons (cons (vector-ref ks i) (vector-ref vs i)) acc)))))
        '())))
;; a jrec that is coll?: a record, or a deftype that declares IPersistentCollection or
;; an interface extending it. ILookup, Indexed, Counted or Seqable alone make none, and
;; neither does a method some other interface or protocol calls cons. jrec-type-isa? is
;; defined later; resolved at call time.
(define (jrec-collection? x)
  (and (jrec? x)
       (or (jrec-record? x) (jrec-type-isa? x "clojure.lang.IPersistentCollection"))
       #t))
;; a jrec that is map?: a record, or a deftype that declares IPersistentMap
;; (clojure.core.cache's caches do).
(define (jrec-maplike? x)
  (and (jrec? x)
       (or (jrec-record? x) (jrec-type-isa? x "clojure.lang.IPersistentMap"))
       #t))
(define jolt-deftype-kw (keyword "jolt" "deftype"))
;; unique present-vs-absent sentinel for extension-map lookups (so a present nil
;; in the extension map is distinguished from a genuine miss).
(define jrec-absent (list 'jrec-absent))

;; --- whole-program inference registries -------------------------------------
;; Populated at definition/load time (deftype/defrecord and defprotocol forms run
;; before `jolt build` re-emits), read by the inference driver to seed record and
;; protocol-method types across fn boundaries. A no-op for the runtime itself; the
;; tables just accumulate. jolt.host/record-shapes and /protocol-methods (host-
;; contract.ss) materialize them into the shape jolt.passes.types expects.

;; ctor-key "ns/->Name" -> (vector field-kw-list field-tag-list type-tag).
;; field-tag-list parallels the fields: "num", a record simple-name string, or #f.
(define chez-record-shapes-tbl (make-hashtable string-hash string=?))
;; method var-key "ns/method" -> (cons proto-name method-name).
(define chez-protocol-methods-tbl (make-hashtable string-hash string=?))
;; type-tag "ns.Name" -> #(kind ...), the cast each field's hint asks of a value
;; stored in it (jrec-prim-coerce): #t for ^double, long for ^long, #f for none.
;; The ctor, assoc and set! apply it (JVM primitive-field semantics, and what makes
;; reading the field back as :double or :num sound).
(define chez-record-prim-tbl (make-hashtable string-hash string=?))
(define (chez-field-prim-kind t)
  (and (string? t)
       (cond ((string=? t "double") #t) ((string=? t "long") 'long) (else #f))))
;; What the compiler knows of a type's fields, type-tag "ns.Name" -> a list of
;; (field-name prim method? final?), one per field. prim is its primitive hint or
;; #f: on the JVM such a field is a primitive field, so the compiler types a read
;; of it that primitive. method? says the type also has a no-arg method of that
;; name, which is what (.f x) then calls; (.-f x) still reads the field. final? is
;; a field with no mutability hint, which set! refuses.
(define chez-type-fields-tbl (make-hashtable string-hash string=?))
(define (chez-type-field cls nm)
  (let ((es (jolt-with-mutex rec-tbl-mu (hashtable-ref chez-type-fields-tbl cls '()))))
    (or (assoc nm es)
        ;; another spelling of it: (.my_field x), as jrec-member-field
        (and (pair? es)
             (let ((m (class-munge-name nm)))
               (find (lambda (e) (string=? (class-munge-name (car e)) m)) es))))))
(define (chez-prim-tag? t)
  (and (string? t)
       (member t '("double" "long" "float" "int" "short" "byte" "char" "boolean"))
       #t))
;; field-name -> the primitives any type has declared a field of that name with:
;; the on-demand compiler asks it of a read whose receiver it has not typed.
(define chez-prim-field-names-tbl (make-hashtable string-hash string=?))
(define (chez-prim-field-name-prims nm)
  (jolt-with-mutex rec-tbl-mu (hashtable-ref chez-prim-field-names-tbl nm '())))
;; CLS's field that MEMBER ("f", or "-f" as (.-f x) spells it) reads, as its
;; chez-type-fields-tbl entry, or #f: not a field, or a method answers the read.
(define (chez-field-read cls member)
  (let* ((dash? (and (fx>? (string-length member) 1) (char=? (string-ref member 0) #\-)))
         (nm (if dash? (substring member 1 (string-length member)) member))
         (e (chez-type-field cls nm)))
    (and e
         (or dash? (not (caddr e)))
         e)))
(define (chez-final-field? cls nm)
  (let ((e (chez-type-field cls nm))) (and e (cadddr e))))
;; The ^double field coercion, as one procedure: the JVM's field is a primitive
;; double, so a Number is stored as its doubleValue, nil is a
;; NullPointerException and anything else a ClassCastException. A compiled read
;; of the field is typed :double and runs unchecked fl ops on it, so every write
;; has to come through here: a nil or a string let through used to make
;; (+ 1.0 (:x r)) answer garbage or read wild memory in a built binary.
;;
;; It is a named procedure because it has several callers: make-deftype-ctor
;; (protocols.ss), assoc and set!, and the back end's inlined make-jrecN
;; emission, which splices it by name.
;; The "jolt-" prefix keeps munge-name from letting a user local shadow it.
(define (jolt-rec-dbl a)
  (if (flonum? a) a (jolt->fl a)))

;; type-tag "ns.Name" -> the declared field keywords, in order. The shapes table
;; above is keyed by ctor-key, which the reflection surface does not have: it is
;; handed a class and has to answer what that class declares.
(define chez-record-fields-tbl (make-hashtable string-hash string=?))

;; declared field keywords of every defrecord (not deftype), kept current
;; incrementally so the emitter's kw-site-head (#1713) can test membership in
;; O(1) without materializing chez-record-shapes-map on every registration.
;; Append-only: a field dropped by redefining a record stays listed (safe; at
;; worst a non-record receiver pays the inline guard before falling back).
;; Holds rec-tbl-mu on reads because this is an eq-hashtable rather than a
;; strong general table, so concurrent rehashes are not safe to read unlocked.
(define chez-record-field-kw-tbl (make-eq-hashtable))
(define (chez-record-field-kws-add! fks)
  (for-each (lambda (kw) (hashtable-set! chez-record-field-kw-tbl kw #t)) fks))
(define (chez-record-field-kw? kw)
  (jolt-with-mutex rec-tbl-mu
    (and (hashtable-ref chez-record-field-kw-tbl kw #f) #t)))

;; --- inference-registry materialization cache ---------------------------------
;; chez-record-shapes-map / chez-protocol-methods-map walk the registries above
;; and rebuild a whole jolt map on every call. jolt.passes/run-passes calls BOTH
;; once per emitted top-level form — 441us + 173us measured against kmet's 153
;; records / 124 methods, ~615us a form, ~4.8s of a build whose 7750 forms are
;; emitted. The registries only change when a type or protocol is DEFINED, so a
;; cached map is served until the next registration.
;;
;; Every writer clears the cache under chez-infer-map-mu, and the reader
;; re-checks the generation after building, so a registration racing a read can
;; never publish a map that predates it. The reader never holds
;; chez-infer-map-mu while scanning the tables, so a writer holding rec-tbl-mu
;; can take chez-infer-map-mu without a lock-order cycle. A miss on the race just
;; rebuilds next call — the same work the uncached version did every call.
;; register-record-type! bumps too, though it mutates another table: the shapes
;; map's :record flag reads the defrecord-type registry, so a change there
;; changes the materialized map.
(define chez-infer-map-mu (make-mutex))
(define chez-infer-registry-gen 0)
(define chez-record-shapes-memo #f)      ; (generation . map) or #f
(define chez-protocol-methods-memo #f)
(define (chez-infer-registry-bump!)
  (jolt-with-mutex chez-infer-map-mu
    (set! chez-infer-registry-gen (fx+ chez-infer-registry-gen 1))
    (set! chez-record-shapes-memo #f)
    (set! chez-protocol-methods-memo #f)))

;; Record a type's fields (chez-type-fields-tbl): when its deftype is expanded, for
;; the methods compiled with it, and when its constructor is made, for code
;; compiled against a type that was loaded rather than expanded. The lists are
;; parallel, a tag nil for an unhinted field; METHODS names the fields the type has
;; a no-arg method for.
(define (declare-type-fields! type-tag field-kws field-tags field-muts methods)
  (let ((fields (map (lambda (k t m)
                       (let ((nm (keyword-t-name k)))
                         (list nm (and (chez-prim-tag? t) t) (and (member nm methods) #t)
                               (not (jolt-truthy? m)))))
                     field-kws field-tags field-muts)))
    (jolt-with-mutex rec-tbl-mu
      (hashtable-set! chez-type-fields-tbl type-tag fields)
      (for-each (lambda (e)
                  (when (cadr e)
                    (let ((seen (hashtable-ref chez-prim-field-names-tbl (car e) '())))
                      (unless (member (cadr e) seen)
                        (hashtable-set! chez-prim-field-names-tbl (car e) (cons (cadr e) seen))))))
                fields))))
(define (register-record-shape! ctor-key field-kws field-tags type-tag)
  (jolt-with-mutex rec-tbl-mu
    (hashtable-set! chez-record-shapes-tbl ctor-key
                    (vector field-kws field-tags type-tag))
    (hashtable-set! chez-record-fields-tbl type-tag field-kws)
    (hashtable-set! chez-record-prim-tbl type-tag
                    (list->vector (map chez-field-prim-kind field-tags)))
    (when (hashtable-ref chez-record-type-tbl type-tag #f)
      (chez-record-field-kws-add! field-kws)))
  (chez-infer-registry-bump!))

;; Coerce ^double fields to flonums in-place on a freshly-built field vector.
;; simple name of a dotted/slashed string: the segment after the last . or /.
(define (chez-shape-simple-name s)
  (let loop ((i (- (string-length s) 1)))
    (cond ((< i 0) s)
          ((or (char=? (string-ref s i) #\.) (char=? (string-ref s i) #\/))
           (substring s (+ i 1) (string-length s)))
          (else (loop (- i 1))))))

;; resolve a field's declared type tag to what jolt.passes.types wants: "num"
;; passes through; a record name (simple "Vec3" or qualified "ns.Vec3") resolves
;; to its ctor-key (so the field reads back as that record); anything else -> nil.
;; Resolution order: the tag as written (a qualified "ns.Vec3" hits its exact
;; entry), then the owner namespace's record of that simple name (two namespaces
;; can each define a Node — a simple ^Node means the local one), then any record
;; with that simple name (imported/cross-ns).
(define (chez-resolve-field-tag tag by-name owner-ns)
  (cond ((or (not tag) (jolt-nil-t? tag)) jolt-nil)
        ((string=? tag "num") "num")
        ((string=? tag "double") "double")   ; a ^double field reads back as a flonum
        ;; The scalar tags a declared field can carry, normalized to the short
        ;; names jolt.passes.types/field-type-from-tag keys on. They resolve HERE,
        ;; ahead of the record-name lookup below, so a record that happens to be
        ;; named String cannot shadow the scalar reading.
        ;;
        ;; The passes type a ^long field :num (jolt.passes.types.records): the
        ;; lattice has no :long scalar. The tag stays "long" because the inlined
        ;; ctor casts by it.
        ((string=? tag "long") "long")
        ((or (string=? tag "String") (string=? tag "java.lang.String")) "str")
        ((or (string=? tag "Keyword") (string=? tag "clojure.lang.Keyword")) "kw")
        (else (let* ((simple (chez-shape-simple-name tag))
                     (qualified? (not (string=? simple tag)))
                     (ck (or (and qualified? (hashtable-ref by-name tag #f))
                             (hashtable-ref by-name (string-append owner-ns "." simple) #f)
                             (hashtable-ref by-name simple #f))))
                (if ck ck jolt-nil)))))

;; namespace part of a ctor-key "ns/->Name" (up to the /).
(define (chez-ctor-key-ns k)
  (let loop ((i 0))
    (cond ((>= i (string-length k)) k)
          ((char=? (string-ref k i) #\/) (substring k 0 i))
          (else (loop (+ i 1))))))

;; materialize chez-record-shapes-tbl into "ns/->Name" -> {:fields :tags :type},
;; the shape record-type-from-entry consumes, plus :record true for a defrecord:
;; a deftype has a shape too, and what a record? or seq? on one answers depends
;; on which it is (the passes fold both — types.clj pred-on). :record is also
;; what makes (:field x) a slot read to the passes: a deftype has no key lookup
;; of its own (jrec-ref), so its struct type carries no keyword-visible fields
;; (jolt.passes.types.records record-type-from-entry) and the (:k (->T …)) fold
;; and the let-struct elimination skip it (jolt.passes.inline). Built fresh; chez-record-shapes-map
;; below serves it from the generation cache.
(define (chez-record-shapes-map-build)
  (let ((by-name (make-hashtable string-hash string=?))
        (kw-fields (keyword #f "fields")) (kw-tags (keyword #f "tags")) (kw-type (keyword #f "type"))
        (kw-record (keyword #f "record"))
        (out (jolt-hash-map)))
    ;; index the full type tag "ns.Name" AND the simple record name -> ctor-key
    ;; for nested-field-tag resolution (qualified entries are unambiguous; the
    ;; simple entry is the cross-ns fallback and may be overwritten on collision).
    (let-values (((ks vs) (jolt-with-mutex rec-tbl-mu
                            (let-values (((a b) (hashtable-entries chez-record-shapes-tbl)))
                              (values a b)))))
      (vector-for-each
        (lambda (k v)
          (let ((type-tag (vector-ref v 2)))
            (hashtable-set! by-name type-tag k)
            (hashtable-set! by-name (chez-shape-simple-name type-tag) k)))
        ks vs)
      (vector-for-each
        (lambda (k v)
          (let* ((fields (vector-ref v 0)) (tags (vector-ref v 1)) (type-tag (vector-ref v 2))
                 (owner-ns (chez-ctor-key-ns k))
                 (rtags (map (lambda (t) (chez-resolve-field-tag t by-name owner-ns)) tags)))
            (set! out (jolt-assoc out k
                                  (let ((m (jolt-hash-map kw-fields (apply jolt-vector fields)
                                                          kw-tags   (apply jolt-vector rtags)
                                                          kw-type   type-tag)))
                                    (if (hashtable-ref chez-record-type-tbl type-tag #f)
                                        (jolt-assoc m kw-record #t)
                                        m))))))
        ks vs))
    out))

;; resolve a record TYPE name (a ^Type param hint's tag) to the ctor-key
;; "ns/->Name" the inference seeds with. Prefer the ctor in `ns` (the compile ns);
;; else any registered record with that simple name (cross-ns / imported). #f if
;; the name isn't a record type (so a ^double/^String hint resolves to nil).
(define (chez-find-ctor-key name ns)
  (let* ((simple (chez-shape-simple-name name))
         (target (string-append "->" simple))
         (preferred (string-append ns "/->" simple)))
    (if (hashtable-ref chez-record-shapes-tbl preferred #f)
        preferred
        (let loop ((ks (vector->list (jolt-with-mutex rec-tbl-mu (hashtable-keys chez-record-shapes-tbl)))))
          (cond ((null? ks) #f)
                ((string=? (chez-shape-simple-name (car ks)) target) (car ks))
                (else (loop (cdr ks))))))))

;; materialize chez-protocol-methods-tbl into "ns/method" -> [proto method].
;; Built fresh; chez-protocol-methods-map below serves it from the generation cache.
(define (chez-protocol-methods-map-build)
  (let ((out (jolt-hash-map)))
    (let-values (((ks vs) (jolt-with-mutex rec-tbl-mu
                            (let-values (((a b) (hashtable-entries chez-protocol-methods-tbl)))
                              (values a b)))))
      (vector-for-each
        (lambda (k v) (set! out (jolt-assoc out k (jolt-vector (car v) (cdr v)))))
        ks vs))
    out))

;; Serve the shapes map from the generation cache, rebuilding only after a
;; registration moved the generation. The generation is re-read after the build:
;; a writer that bumped while the build was in flight leaves the generation
;; different, and the fresh map is used for this call but not published, so the
;; next call rebuilds against the newer registries instead of installing a
;; pre-registration snapshot. See the cache block above.
(define (chez-record-shapes-map)
  (let ((gen chez-infer-registry-gen))
    (let ((memo chez-record-shapes-memo))
      (if (and memo (fx=? (car memo) gen))
          (cdr memo)
          (let ((m (chez-record-shapes-map-build)))
            (jolt-with-mutex chez-infer-map-mu
              (when (fx=? chez-infer-registry-gen gen)
                (set! chez-record-shapes-memo (cons gen m))))
            m)))))

(define (chez-protocol-methods-map)
  (let ((gen chez-infer-registry-gen))
    (let ((memo chez-protocol-methods-memo))
      (if (and memo (fx=? (car memo) gen))
          (cdr memo)
          (let ((m (chez-protocol-methods-map-build)))
            (jolt-with-mutex chez-infer-map-mu
              (when (fx=? chez-infer-registry-gen gen)
                (set! chez-protocol-methods-memo (cons gen m))))
            m)))))

;; Field keys are interned keywords, so for a record of up to 8 fields an eq?
;; scan of the declared key vector finds the slot faster than the eq-hashtable
;; probe does (the vector is in slot order, so the position IS the index) —
;; Clojure's valAt is the same idea, a case on keyword identity. The table stays
;; the answer for a wider record.
(define (jrec-fkey-scan fk k)
  (let ((n (vector-length fk)))
    (let loop ((i 0))
      (cond ((fx=? i n) #f)
            ((eq? (vector-ref fk i) k) i)
            (else (loop (fx+ i 1)))))))
;; index of a declared field key, or #f (only an interned keyword can be one).
(define (jrec-field-index r k)
  (let* ((d (jrec-desc r)) (fk (jrdesc-fkeys d)))
    (if (fx<=? (vector-length fk) 8)
        (jrec-fkey-scan fk k)
        (hashtable-ref (jrdesc-index d) k #f))))
;; The declared slot an interop member name K (a keyword) reads or sets, as its
;; keyword, or #f. The JVM compiler munges a member name before the reflector
;; looks, and a slot's Java field is its own munged name, so two spellings that
;; munge alike name one slot: (.-processed_count r) reads [processed-count],
;; (.-my-field r) reads [my_field], (.-ready_QMARK_ r) reads [ready?]. The
;; spelling as written is tried first, so a read that matches never munges.
;; Only the interop field paths go through this; a keyword read stays exact, as
;; on the JVM ((:processed_count r) is nil). class-munge-name
;; (java/host-class.ss) loads after this file and is resolved at call time.
(define (jrec-member-field r k)
  (if (jrec-field-index r k)
      k
      (let ((m (class-munge-name (keyword-t-name k)))
            (fkeys (jrdesc-fkeys (jrec-desc r))))
        (let loop ((i 0))
          (cond ((fx=? i (vector-length fkeys)) #f)
                ((string=? (class-munge-name (keyword-t-name (vector-ref fkeys i))) m)
                 (vector-ref fkeys i))
                (else (loop (fx+ i 1))))))))
;; a vector-copy that doesn't depend on the optional rnrs vector-copy being present.
(define (jrec-vec-copy v)
  (let* ((n (vector-length v)) (out (make-vector n)))
    (let loop ((i 0)) (when (< i n) (vector-set! out i (vector-ref v i)) (loop (+ i 1))))
    out))
;; extension-map entries as an (k . v) alist in iteration order.
(define (jrec-ext-pairs ext)
  (let loop ((s (jolt-seq ext)) (acc '()))
    (if (jolt-nil? s) (reverse acc)
        (let ((e (seq-first s)))
          (loop (seq-step s) (cons (cons (jolt-nth e 0) (jolt-nth e 1)) acc))))))

;; every entry, fields then extension map, as an (k . v) alist
(define (jrec-entry-pairs r)
  (let ((fkeys (jrdesc-fkeys (jrec-desc r))) (ext (jrec-ext r)))
    (let loop ((i (fx- (jrec-nfields r) 1))
               (acc (if (jolt-nil? ext) '() (jrec-ext-pairs ext))))
      (if (fx<? i 0) acc
          (loop (fx- i 1) (cons (cons (vector-ref fkeys i) (jrec-field-ref r i)) acc))))))

;; lookup with default d: a declared field reads index+vector-ref (a present nil
;; returns nil), then the extension map, then d.
(define (jrec-lookup r k d)
  (if (eq? k jolt-deftype-kw)
      (jrec-tag r)
      (let ((i (jrec-field-index r k)))
        (if i (jrec-field-ref r i)
            (let ((ext (jrec-ext r)))
              (if (jolt-nil? ext) d
                  (let ((v (jolt-get ext k jrec-absent)))
                    (if (eq? v jrec-absent) d v))))))))
(define (jrec-has? r k)
  (and (not (eq? k jolt-deftype-kw))
       (or (and (jrec-field-index r k) #t)
           (let ((ext (jrec-ext r)))
             (and (not (jolt-nil? ext))
                  (not (eq? jrec-absent (jolt-get ext k jrec-absent))))))))
;; The get path. Only a defrecord has a field-first key lookup: the JVM gives a
;; bare deftype none, so a deftype answers every key -- a field's name, and
;; :jolt/deftype, included -- through what it declares (a valAt, a set's get), and
;; a key it declares nothing for is the default: (:f t) is nil, (get t :f :nf)
;; :nf. Reading the slot first handed back whatever the slot held where valAt was
;; there to transform it -- typed.clojure keeps a lazy thunk in one and forces it
;; in valAt, so (:variances tfn) came back as the raw thunk -- and gave a type
;; that declares nothing a map's reads its fields were never published through.
;; A defrecord declaring a valAt anyway (the JVM will not compile one) keeps its
;; fields first. The record test costs a defrecord's get one eq? (jrec-ref).
;;
;; jrec-lookup, NOT this, is the declared-slot read: it is what .-field and the
;; deftype macro's own field bindings go through, so a valAt body reading its
;; fields does not re-enter itself.
;;
;; Which arity: the JVM's RT.get calls valAt(k) for (get x k) and valAt(k, nf)
;; for (get x k nf). A nil D here is (get x k) or (:k x), so it picks the 2-arity
;; when the type declares one; an explicit (get x k nil) does not come this way
;; (records-dispatch.ss jolt-get-nil-default).
(define (jrec-call-valat va coll k d)
  (let ((m3 (car va)) (m2 (cdr va)))
    (if (and m2 (jolt-nil? d))
        (jolt-invoke m2 coll k)
        (if m3 (jolt-invoke m3 coll k d) (jolt-invoke m2 coll k)))))
;; A jrec's derived vector (records-coll.ss jrdesc-ifc-of) with that procedure's
;; last-descriptor hit open-coded: through jrdesc-ifc-of a hit is two procedure
;; calls (~5 ns), which the get path below would pay on every record read
;; (#1713). The epoch is records-coll.ss jrdesc-ifc-epoch, spelled out because
;; that syntax is defined after this file. A miss is jrdesc-ifc-of's whole path.
(define-syntax jrdesc-ifc/i
  (syntax-rules ()
    ((_ x0)
     (let* ((x x0) (l jrdesc-ifc-last))
       (if (and (eq? (car l) (jrec-desc x))
                (fx=? (vector-ref (cdr l) 0) (fx+ jch-graph-epoch jolt-proto-epoch)))
           (cdr l)
           (jrdesc-ifc-of x))))))
;; The last descriptor jrec-ref found to be a defrecord's (slot 3 of the derived
;; vector). A descriptor only ever becomes a record's -- register-record-type!
;; runs after the deftype ctor made it, and a redefinition moves the flag to the
;; old descriptor's registry tag rather than dropping it (jrec-record?-uncached)
;; -- so a hit needs no epoch: one eq? where the derived vector's own hit
;; is three top-level reads and an add, ~4 ns on every (get rec k). Replaced
;; whole by a racing writer, so a reader sees one record's descriptor or another.
;; Slot 17 also keys an unknown type's fields (an image's instance whose code is
;; not loaded); that is not cached, since loading the code can turn it off.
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
;; Everything the field slots did not answer: the extension map, then the type's
;; own lookup. A deftype arrives here for every key, its own field names too,
;; which is the point.
(define (jrec-ref-slow coll k d)
  (let* ((ext (jrec-ext coll))
         (v (if (jolt-nil? ext) jrec-absent (jolt-get ext k jrec-absent))))
    (if (eq? v jrec-absent)
        (let ((ifc (jrdesc-ifc/i coll)))
          (cond ;; a plain defrecord (records-coll.ss jrec-plain?, slot 14)
                ;; declares no valAt and no get, so a key its fields and
                ;; extension map miss is the default: (:missing rec) asked the
                ;; type's method table for both by name on every call, 155 ns
                ;; against the JVM's 14
                ((vector-ref ifc 14) d)
                ;; slot 6: a declared valAt, as (3-arity . 2-arity)
                ((vector-ref ifc 6)
                 => (lambda (va) (jrec-call-valat va coll k d)))
                ;; a defrecord that declares a valAt anyway (the JVM refuses to
                ;; compile one, but jolt has always allowed it): its fields come
                ;; first (jrec-ref), so this only answers keys they miss.
                ((find-method-any-protocol (jrec-rtag coll) "valAt")
                 => (lambda (m) (jolt-invoke m coll k d)))
                ;; a deftype implementing clojure.lang.IPersistentSet.get
                ;; (get returns the element when present, else nil) — a
                ;; membership lookup, so (get an-ordered-set k) works.
                ((find-method-any-protocol (jrec-rtag coll) "get")
                 => (lambda (m) (let ((r (jolt-invoke m coll k))) (if (jolt-nil? r) d r))))
                ;; an ILookup that does not define it (jrec-type-isa? keeps its
                ;; answer per type: a miss on any deftype asks)
                ((declares-iface? coll "clojure.lang.ILookup") (abstract-method-throw coll "valAt"))
                (else d)))
        v)))

;; The declared-slot read the deftype macro binds each immutable field with, and
;; the clojure.core/__deftype-field op the backend lowers that to. It is
;; jrec-lookup, i.e. deliberately NOT the get path: a method body reading its own
;; fields must not go through a valAt the same type declares, or every method
;; entry re-enters that valAt and allocates without bound. Reaching the slot
;; directly is also cheaper than the (get inst :field) it replaces, which walked
;; jolt-get's type cascade to arrive at the same place.
(define (jrec-field r k) (jrec-lookup r k jolt-nil))
(def-var! "clojure.core" "__deftype-field" jrec-field)

;; mutate a deftype's mutable field in place: fields are mutable slots, so
;; jrec-field-set! updates the field. (set! field v) inside a method lowers to
;; this; returns v, as set! does.
(define (no-field-to-set inst k)
  (if (jolt-nil? inst)
      (throw-jvm (quote NullPointerException) "Cannot invoke \"Object.getClass()\" because \"target\" is null")
      (throw-jvm (quote IllegalArgumentException)
        (string-append "No matching field found: "
                       (class-munge-name (if (keyword-t? k) (keyword-t-name k) (jolt-final-str k)))
                       " for class " (jolt-class-label inst)))))
(define (jolt-set-field! inst k v)
  (if (jrec? inst)
      (let ((i (let ((k2 (and (keyword-t? k) (jrec-member-field inst k))))
                 (and k2 (jrec-field-index inst k2)))))
        (when (and i (chez-final-field? (jrec-rtag inst) (keyword-t-name k)))
          (throw-jvm (quote IllegalAccessException)
            (string-append "Can not set final "
                           (or (cadr (chez-type-field (jrec-rtag inst) (keyword-t-name k))) "java.lang.Object")
                           " field " (jolt-class-label inst) "." (class-munge-name (keyword-t-name k)) " to "
                           (if (jolt-nil? v) "null value" (jolt-class-label v)))))
        ;; slot 15 of the descriptor's derived vector caches the chez-record-prim-tbl entry
        (if i (let ((v2 (jrec-flag-coerce (vector-ref (jrdesc-ifc-of inst) 15) i v)))
                (jrec-field-set! inst i v2) v2)
            (no-field-to-set inst k)))
      ;; (set! (.__methodImplCache f) …) on a plain fn: jolt has no protocol-method
      ;; cache, so this is a harmless no-op (the paired read is nil). See the
      ;; __methodImplCache method arm — schema's fn instrumentation drives both.
      (if (let ((kn (cond ((string? k) k) ((keyword-t? k) (keyword-t-name k)) (else #f))))
            (and kn (string=? kn "__methodImplCache")))
          v
          (no-field-to-set inst k))))
;; (set! field v) with a per-site cache: the slot jolt-set-field! resolved, keyed
;; on the descriptor (its field keys never change; each deftype evaluation makes
;; a new one). The field's cast is still read per call. Any other receiver
;; takes jolt-set-field!, which also owns every error.
(define (jolt-set-own-field! site inst k v)
  (let ((c (unbox site)))
    (if (and c (jrec? inst) (eq? (jrec-desc inst) (car c)))
        (let* ((i (cdr c))
               (v2 (jrec-flag-coerce (vector-ref (jrdesc-ifc-of inst) 15) i v)))
          (jrec-field-set! inst i v2) v2)
        (let ((r (jolt-set-field! inst k v)))
          ;; it returned, so inst is a jrec and k named a slot
          (when (and (jrec? inst) (keyword-t? k))
            (let ((k2 (jrec-member-field inst k)))
              (when k2 (set-box! site (cons (jrec-desc inst) (jrec-field-index inst k2))))))
          r))))
(define (jrec-ext=? ea eb)
  (cond ((and (jolt-nil? ea) (jolt-nil? eb)) #t)
        ((or (jolt-nil? ea) (jolt-nil? eb)) #f)
        (else (jolt=2 ea eb))))
(define (jrec=? a b)
  (let ((da (jrec-desc a)) (db (jrec-desc b)))
    ;; the registry tags: a redefined type's old instance is of another class
    ;; than the new definition's, and = between the two is false (records.ss
    ;; jrdesc-rtag)
    (and (or (eq? da db) (string=? (jrdesc-rtag da) (jrdesc-rtag db)))
         ;; one descriptor is one field count; only a redefinition's old and new
         ;; descriptors (same tag) can differ
         (let ((n (jrdesc-nfields da)))
           (and (or (eq? da db) (fx=? n (jrdesc-nfields db)))
                (let loop ((i 0))
                  (or (fx=? i n)
                      (and (let ((x (jrec-field-ref/u a i)) (y (jrec-field-ref/u b i)))
                             ;; the same fixnum, keyword or nil is equal without
                             ;; the call (eq? alone is not =: a NaN is eq? to itself)
                             (or (and (eq? x y) (or (fixnum? x) (keyword? x) (jolt-nil? x)))
                                 (jolt=2 x y)))
                           (loop (fx+ i 1)))))))
         (jrec-ext=? (jrec-ext a) (jrec-ext b)))))
;; What a record's hash needs that depends only on its TYPE, computed once per
;; descriptor: slot 0 the class-hash half (a murmur over the type tag, which
;; every hash used to recompute by walking the tag's characters), slot 1+i the
;; key half of field i's entry hash (hasheq.ss entry-key-part), so a field costs
;; its value's hash and one mix. A symbol's hasheq is cached by identity for the
;; same reason (symbol-hasheq, hasheq.ss). Weak, so a redefined type's descriptor
;; stays collectable; no epoch guard because a descriptor's tag and fields never
;; change.
(define jrdesc-class-hash-tbl (make-weak-eq-hashtable))
;; Both the read and the write take the lock: a weak table's resize relinks the
;; cells a reader is walking, so an unlocked read can fault (seq.ss's
;; variadic-fixed-arity-tbl, same lock for the same reason).
(define jrdesc-class-hash-mu (box #f))
(define (jrdesc-hash-parts d)
  (or (sa-with-spin-lock jrdesc-class-hash-mu (hashtable-ref jrdesc-class-hash-tbl d #f))
      (let* ((fkeys (jrdesc-fkeys d))
             (n (vector-length fkeys))
             (v (make-vector (fx+ n 1))))
        (vector-set! v 0 (compute-symbol-hasheq #f (jrdesc-tag d)))
        (do ((i 0 (fx+ i 1))) ((fx=? i n))
          (vector-set! v (fx+ i 1) (entry-key-part (vector-ref fkeys i))))
        (sa-with-spin-lock jrdesc-class-hash-mu (hashtable-set! jrdesc-class-hash-tbl d v))
        v)))
(define (jrec-hash r)
  ;; JVM defrecord hasheq: (bit-xor class-hash map-hasheq)
  ;; class-hash = (hash classname-symbol).
  ;; Jolt symbols store qualified names as a single flat string (e.g. "user.Point")
  ;; with ns=#f, so class-hash = compute-symbol-hasheq(#f, tag).
  ;; map-hasheq = Murmur3.hashUnordered over fields+ext entries
  (let* ((parts (jrdesc-hash-parts (jrec-desc r)))
         (n (jrec-nfields r))
         (fsum (let loop ((i 0) (acc 0))
                 (if (fx=? i n)
                     acc
                     (loop (fx+ i 1)
                           (add32 acc (entry-hasheq/kpart (vector-ref parts (fx+ i 1))
                                                          (jrec-field-ref/u r i)))))))
         (ext (jrec-ext r))
         (map-hash (if (jolt-nil? ext)
                       (mix-coll-hash fsum n)
                       (mix-coll-hash
                        (pmap-fold ext (lambda (k v a) (add32 a (entry-hasheq k v))) fsum)
                        (fx+ n (pmap-cnt ext))))))
    (i32 (bitwise-xor (vector-ref parts 0) map-hash))))
;; A non-record deftype that declares a collection interface prints in THAT
;; collection's shape, which is how print-method dispatches on the JVM: ISeq as
;; (…), IPersistentVector as […], IPersistentSet as #{…}, IPersistentMap as
;; {k v, …}. The shape is derived per type by jrdesc-derive-ifc, which is where the
;; precedence and the choice of these four are explained; a defrecord keeps its
;; #ns.Name{…} form.
;;
;; Elements render through jolt-pr-readable, so print / println reach this too
;; (with *print-readably* off) rather than a type's toString, again as on the JVM.
(define (jrec-coll-print-shape r) (vector-ref (jrdesc-ifc-of r) 1))
;; The java.util arms print the collection only under *print-readably*, as
;; core_print's do; print and println write the #object form instead.
(define (jrec-coll-pr r shape readable?)
  (cond
    ((and (memq shape '(jmap jvec jlist jset)) (not (jolt-pr-readable?)))
     (jolt-object-repr r readable?))
    ((jolt-print-hash?) "#")
    (else
      (with-deeper-print
        (if (memq shape '(map jmap))
            ;; a map's seq yields entries; render each as "k v" and comma-join, in
            ;; the order the type's own seq produced them (the JVM prints an
            ;; insertion-ordered map-like deftype in that order too). A
            ;; java.util.Map that is not a Clojure map is seq'd through its
            ;; entrySet, as RT.seq does.
            (string-append "{"
              (jolt-str-join-comma
                (jolt-limited-list-strs
                  (map (lambda (e) (string-append (jolt-pr-readable (jolt-nth e 0)) " "
                                                  (jolt-pr-readable (jolt-nth e 1))))
                       (if (eq? shape 'jmap)
                           (seq->list (jolt-seq (record-method-dispatch r "entrySet" jolt-nil)))
                           (seq->list r)))))
              "}")
            (let ((body (jolt-str-join (jolt-limited-seq-strs (jolt-seq r) jolt-pr-readable))))
              (case shape
                ((seq jlist) (string-append "(" body ")"))
                ((vec jvec) (string-append "[" body "]"))
                (else (string-append "#{" body "}")))))))))
;; A defrecord prints #ns.Name{:k v, :k v}. A plain deftype is an Object to
;; print-method on the JVM, so it prints the #object form over its toString,
;; identity hash included, and one that implements IDeref prints its
;; deref-as-map the way an atom does (jolt-jon4). READABLE? is pr's against
;; print's, which only the #object content's quoting depends on.
(define (jrec-pr r readable?)
  (cond
    ((jrec-coll-print-shape r) => (lambda (shape) (jrec-coll-pr r shape readable?)))
    ;; a type this process never defined (an instance that came in through an
    ;; image, its code not loaded) cannot say whether it was a defrecord or a
    ;; deftype; it keeps the field form rather than guess
    ((or (jrec-record? r) (not (hashtable-ref chez-deftype-tag-set (jrec-tag r) #f))) (jrec-field-pr r))
    ((rec-coll-method r "deref")
     (let ((port (open-output-string)))
       (deref-print-to! port r jrec-deref-print-state readable?)
       (get-output-string port)))
    (else (jolt-object-repr r readable?))))
;; clojure.core/deref-as-map: an IPending that is not realized is :pending with
;; no value; a deref that throws is :failed with the throwable.
(define (jrec-deref-print-state r)
  (let ((realized (rec-coll-method r "isRealized")))
    (if (and realized (not (jolt-truthy? (jolt-invoke realized r))))
        (cons "pending" jolt-nil)
        (guard (e (#t (cons "failed" (jolt-unwrap-throw e))))
          (cons "ready" (jolt-invoke (rec-coll-method r "deref") r))))))
(define (jrec-field-pr r)
  ;; the JVM spelling of the tag (my_app.core.Foo for a type in my-app.core):
  ;; what the JVM's reader resolves a record literal by, and what its own
  ;; printer writes. jolt's reader takes either spelling (reader.ss).
  ;; The map part obeys *print-level* / *print-length* like any map — the JVM
  ;; writes #tag then print-map, so a level past the limit is #tag#.
  (string-append "#" (jch-jvm-spelling (jrec-tag r))
                 (if (jolt-print-hash?) "#" (with-deeper-print (jrec-field-body r)))))
(define (jrec-field-body r)
  ;; one "k v" string per entry, joined once: the extension map is unbounded
  ;; (any non-field key assoc'd on lands there), and appending each entry to a
  ;; growing accumulator is quadratic in the entry count.
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r)))
         (n (vector-length fkeys))
         (entry-strs
          (let loop ((i 0) (acc '()))
            (if (= i n)
                (let ((ext (jrec-ext r)))
                  (reverse
                   (if (jolt-nil? ext) acc
                       (fold-left (lambda (a p)
                                    (cons (string-append (jolt-pr-readable (car p)) " "
                                                         (jolt-pr-readable (cdr p)))
                                          a))
                                  acc (jrec-ext-pairs ext)))))
                (loop (+ i 1)
                      (cons (string-append (jolt-pr-readable (vector-ref fkeys i)) " "
                                           (jolt-pr-readable (jrec-field-ref r i)))
                            acc))))))
    (string-append "{" (jolt-str-join-comma (jolt-limited-list-strs entry-strs)) "}")))
;; Streaming counterparts for records, deftypes and collection reifies so
;; *print-length* stops before rendering trailing fields and Writers receive
;; per-token writes.
(define (jrec-coll-pr-to! p r shape readable?)
  (cond
    ((and (memq shape '(jmap jvec jlist jset)) (not (jolt-pr-readable?)))
     (put-string p (jolt-object-repr r readable?)))
    ((jolt-print-hash?) (put-string p "#"))
    (else
      (with-deeper-print
        (case shape
          ((jmap) (pr-entries-to!* p (jolt-seq (record-method-dispatch r "entrySet" jolt-nil)) #f))
          ((map)  (pr-entries-to!* p (jolt-seq r) #f))
          ((seq jlist) (pr-elements-to! p (jolt-seq r) "(" ")"))
          ((vec jvec)  (pr-elements-to! p (jolt-seq r) "[" "]"))
          (else        (pr-elements-to! p (jolt-seq r) "#{" "}")))))))
(define (jrec-field-ext-to! p ps start lim)
  (let loop ((ps ps) (i start))
    (cond ((null? ps))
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
                 (unless (jolt-nil? ext) (jrec-field-ext-to! p (jrec-ext-pairs ext) i lim))))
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
    ((jrec-coll-print-shape r) => (lambda (shape) (jrec-coll-pr-to! p r shape readable?)))
    ((or (jrec-record? r) (not (hashtable-ref chez-deftype-tag-set (jrec-tag r) #f))) (jrec-field-pr-to! p r))
    ((rec-coll-method r "deref") (deref-print-to! p r jrec-deref-print-state readable?))
    (else (put-string p (jolt-object-repr r readable?)))))
