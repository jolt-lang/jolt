;; records-coll.ss — the jrec arms on the collection dispatchers: equality/hash,
;; count/contains?/seq/conj/assoc/dissoc/keys/vals/nth/peek/pop, plus the
;; per-descriptor derived-interface cache (jrdesc-ifc-of) they read.
;;
;; Loaded after records.ss (the jrec layout) and before protocols.ss /
;; records-dispatch.ss. Form order across the four records files is
;; load-bearing: arms dispatch newest-first, so registration order here is
;; dispatch precedence.

;; ---- extend the collection dispatchers with a jrec arm ----------------------
;; Equality with a jrec on either side is clojure.lang.Util/equiv, step for step:
;; the LEFT side's equiv when it is an IPersistentCollection, else the right
;; side's, else the left side's equals.
;;   - a deftype's equiv is the one it declares (core.cache's caches equiv to
;;     their backing map, so (= cache {…}) holds); a defrecord's is field-wise
;;     jrec=? against the same record type, so a record is never = a plain map.
;;   - a jolt collection's equiv against a jrec: a sequential one compares
;;     element-wise with a type that declares clojure.lang.Sequential (the JVM's
;;     `instanceof Sequential` test, which is why (= [2 3] (eduction (map inc)
;;     [1 2])) holds in either order); a map or set never equals one. It does NOT
;;     ask the jrec's equiv: (= {:a 1} cache) is false on the JVM.
;;   - equals is the declared Object.equals (core.logic's LVar keys its
;;     substitutions on id, ignoring metadata, so structural jrec=? would be
;;     wrong), a defrecord's field-wise compare, or IDENTITY — two equal-field
;;     plain deftypes are not =, and neither are two that declare only Sequential.
;;
;; Two jrecs are answered from jolt=2 ahead of the arm walk (values.ss), and the pair is
;; in eq-fast-probes, so no arm may claim one. The walk starts with the mixed pairs a
;; jrec decides (jrec-decides-eq?), so no arm for the other side's type takes them
;; either. The arm here has what is left: the jrec is on the right, and the left side is
;; a jolt collection, or equal to nothing but itself.

;; The slots of slot 12, by name. A METHODS vector goes with one derivation:
;; read it afresh for each call, since an equals can extend a protocol.
(define-syntax jrec-methods (syntax-rules () ((_ x) (vector-ref (jrdesc-ifc/i x) 12))))
(define-syntax methods-equiv (syntax-rules () ((_ ms) (vector-ref ms 0))))
(define-syntax methods-equals (syntax-rules () ((_ ms) (vector-ref ms 1))))
(define-syntax methods-ipc? (syntax-rules () ((_ ms) (vector-ref ms 2))))
(define-syntax methods-list? (syntax-rules () ((_ ms) (vector-ref ms 3))))
(define-syntax methods-map? (syntax-rules () ((_ ms) (vector-ref ms 4))))
(define-syntax methods-set? (syntax-rules () ((_ ms) (vector-ref ms 5))))
(define-syntax methods-hash (syntax-rules () ((_ ms) (vector-ref ms 6))))
(define-syntax methods-seq (syntax-rules () ((_ ms) (vector-ref ms 7))))
(define-syntax methods-peek (syntax-rules () ((_ ms) (vector-ref ms 8))))
(define-syntax methods-pop (syntax-rules () ((_ ms) (vector-ref ms 9))))
(define-syntax methods-assoc (syntax-rules () ((_ ms) (vector-ref ms 10))))
(define-syntax methods-tostring (syntax-rules () ((_ ms) (vector-ref ms 11))))

;; For two instances of one type the right side cannot contribute an
;; equiv the left lacks. The caller already ruled out identity. Read the
;; current descriptor on every comparison: an equals can extend a protocol.
(define (jrec-same-type=? x y)
  (let* ((ifc (jrdesc-ifc/i x)) (ms (vector-ref ifc 12)))
    (cond ((or (methods-equiv ms) (methods-equals ms))
           => (lambda (m) (if (jolt-truthy? (jolt-site-kept (m x y))) #t #f)))
          (else (and (vector-ref ifc 3) (jrec=? x y))))))
;; Array maps compare the stored key on the left, in slot order. Keep
;; jolt=2 on mixed pairs (including collection equivalence and custom arms).
(define (amap-jrec-index arr n k)
  (let ((d (jrec-desc k)))
    (let lp ((i 0))
      (if (fx>=? i n) -1
          (let ((x (vector-ref arr i)))
            (cond ((eq? x k) i)
                  ((if (and (jrec? x) (eq? d (jrec-desc x)))
                       (jrec-same-type=? x k)
                       (jolt=2 x k)) i)
                  (else (lp (fx+ i 2)))))))))
(define (jrec-equiv=? a b)
  (let ((ia (and (jrec? a) (jrdesc-ifc/i a))))
    (if (and ia (vector-ref ia 14) (jrec? b))
        ;; what the walk below answers for a plain record on the left — its
        ;; equiv is the generated field-wise one, against a record of the same
        ;; type — without deriving the other side's interface vector
        (and (or (eq? (jrec-desc a) (jrec-desc b)) (jrec-record? b)) (jrec=? a b))
        (jrec-equiv=?-walk a ia b))))
;; Is it a jrec's own rule that answers A and B, which are not both jrecs? On the left
;; always; on the right when it is an IPersistentCollection and the left side is none.
(define (jrec-decides-eq? a b)
  (or (jrec? a)
      (and (jrec? b) (methods-ipc? (jrec-methods b)) (not (jrec-eq-other-coll? a)))))
(define (jrec-equiv=?-walk a ia b)
  (let* ((ib (and (jrec? b)
                  (if (and ia (eq? (jrec-desc a) (jrec-desc b))) ia (jrdesc-ifc-of b)))))
    (cond ((if ia (methods-ipc? (vector-ref ia 12)) (jrec-eq-other-coll? a))
           (jrec-ipc-equiv a ia b ib))
          ((if ib (methods-ipc? (vector-ref ib 12)) (jrec-eq-other-coll? b))
           (jrec-ipc-equiv b ib a ia))
          (ia (jrec-equals a ia b ib))
          (else #f))))
;; the other side is one of jolt's own collections (it is not a jrec, and no
;; library arm claimed the pair)
(define (jrec-eq-other-coll? x)
  (or (jolt-sequential? x) (jolt-lazyseq? x) (jolt-coll? x)))
;; x.equiv(o); IX is #f when x is a jolt collection (o is a jrec then), and the
;; collection's own equiv decides by what o is: APersistentVector/ASeq compare
;; element-wise with a Sequential or java.util.List, APersistentMap entry by
;; entry with a java.util.Map it accepts, APersistentSet member by member with a
;; java.util.Set.
(define (jrec-ipc-equiv x ix o io)
  (cond ((not ix)
         (let ((po (vector-ref io 12)))
           (cond ((or (jolt-sequential? x) (jolt-lazyseq? x))
                  (and (methods-list? po) (seq=? x o)))
                 ((jolt-map? x)
                  (and (methods-map? po)
                       (= (jolt-count x) (jolt-count o))
                       (let loop ((s (jolt-seq x)))
                         (or (jolt-nil? s)
                             (let* ((e (jolt-first s)) (k (jolt-nth e 0 jolt-nil)))
                               (and (jolt-truthy? (jolt-contains? o k))
                                    (jolt=2 (jolt-nth e 1 jolt-nil) (jolt-get o k jolt-nil))
                                    (loop (jolt-next s))))))))
                 ((or (jolt-set? x) (htable-sorted-set? x))
                  (and (methods-set? po)
                       (= (jolt-count x) (jolt-count o))
                       (let loop ((s (jolt-seq o)))
                         (or (jolt-nil? s)
                             (and (jolt-truthy? (jolt-contains? x (jolt-first s)))
                                  (loop (jolt-next s)))))))
                 (else #f))))
        ((methods-equiv (vector-ref ix 12))
         => (lambda (m) (if (jolt-truthy? (jolt-site-kept (m x o))) #t #f)))
        (else (jrec-equals x ix o io))))
;; x.equals(o)
(define (jrec-equals x ix o io)
  (cond ((methods-equals (vector-ref ix 12))
         => (lambda (m) (if (jolt-truthy? (jolt-site-kept (m x o))) #t #f)))
        ((vector-ref ix 3) (and io (vector-ref io 3) (jrec=? x o)))
        (else (eq? x o))))
(register-eq-arm! (lambda (a b) (not (eq? (jrec? a) (jrec? b)))) jrec-equiv=?)
;; jrec hashing is a fast clause in jolt-hash / jolt-hasheq (a jrec probe in
;; hash-fast-probes keeps any arm from claiming one), field-first: the hasheq
;; slot answers a repeat hash in one read. 0 = unset routes here.
;;   - a declared hasheq governs the value hash (clojure.core/hash is IHashEq
;;     first, so (hash a-record) == (hash an-equal-map) for flatland's types),
;;     then a declared hashCode; both are consulted on EVERY call — the JVM
;;     does not cache custom methods, and one may read mutable state — so
;;     these types never fill the slot.
;;   - a defrecord caches its structural hash in the slot (the __hasheq field);
;;     a plain deftype caches its identity hash there (Object.hashCode), each
;;     paired with the matching equality above so the hash/eq contract holds.
;;
;; The slot is the cache because the jrec LAYOUT is image-format surface — adding
;; a field means bumping every family tag — so there is nowhere else to put it.
;; A type with a declared hasheq/hashCode never fills it with that one. It is written
;; with no lock: racing writers compute the same value (a structural hash is
;; deterministic, and the identity table answers one id per object), so a double store
;; is benign, and one that loses the other hash (values.ss hash-slot-hasheq) has it
;; computed again. The slot never travels — the image dump starts it
;; unset (state-image.ss), the way the JVM marks __hasheq transient.
;; Only a plain record's equality is sure to follow its hash (values.ss hasheq-agrees?).
(define (jrec-hasheq-slow x)
  (let ((ifc (jrdesc-ifc/i x)))
    (unless (vector-ref ifc 14) (hasheq-may-disagree!))
    (cond ((methods-hash (vector-ref ifc 12))
           => (lambda (m) (declared-hash-int (jolt-site-kept (m x)))))
          (else
           (let ((h (if (vector-ref ifc 3) (jrec-hash x) (jolt-identity-hasheq x))))
             (jrec-hasheq-set! x (hash-slot-with-hasheq (jrec-hasheq x) h))
             h)))))
(define (jrec-hasheq-fast x)
  (let ((h (hash-slot-hasheq (jrec-hasheq x))))
    (if (eqv? h 0) (jrec-hasheq-slow x) h)))
;; get on a jrec: a real field reads raw (so a deftype method's own field bindings,
;; compiled to (get inst :field), never recurse); a NON-field key on a deftype that
;; implements clojure.lang.ILookup routes to its valAt (core.match's pattern types
;; compute ::tag in valAt), else the default.
;; jrec is the hottest get target (every record field read), so jolt-get-dispatch
;; (collections.ss) checks jrec? directly and calls jrec-ref before the arm walk.
;; There is NO get-arm registration for jrec: jolt-get-arms has exactly one
;; consumer — the else branch of that same cond — so an arm on jrec? could never
;; run. register-get-arm! now rejects one at registration rather than accepting a
;; handler it would silently never call.
;; A jrec is a defrecord (map of fields) by default, BUT a deftype that
;; implements a clojure.lang collection interface carries the op as an inline
;; method — prefer that method, else fall back to the field/map behavior. (jrec-cl
;; finds the method; find-method-any-protocol / jolt-invoke resolve at call time.)
;; Same lookup as collections.ss rec-coll-method — one definition, aliased here.
(define jrec-cl rec-coll-method)

;; Does this deftype/record implement INTERFACE, directly or through one of the
;; interfaces it declares? register-inline-protocol! files each declared interface
;; as a super of the type's own tag in the class graph, so the graph answers
;; transitively and by either spelling: a type declaring
;; clojure.lang.IPersistentVector is an Associative and a Sequential too, exactly
;; as instanceof is on the JVM.
(define (jrec-declares? x interface)
  (and (jrec? x) (jch-isa? (jrec-rtag x) interface)))

;; Everything about a type that follows from its DECLARED interfaces, derived once
;; per descriptor: is it a defrecord, does it declare a collection interface, which
;; collection shape does it print in, is it a CharSequence. These sit on hot paths —
;; every count of a record, every print of one — where the per-value cost is real:
;; asking the class graph each time cost 1.25x on (count deftype), and
;; jrec-declares-coll-iface? allocated a fresh key list on every call.
;;
;; Revalidated against the two epochs that between them cover every way the answers
;; can change: the class graph's (a deftype's interfaces land AFTER its descriptor
;; exists) and the protocol registry's (extend-type can add one later). Both only
;; increase, so their sum increases whenever either does and one compare suffices.
;;
;; Held in a table keyed BY the descriptor rather than in a field OF it: the
;; descriptor's layout is image-format surface (see make-jrdesc), and a table read
;; costs 2 ns more than a field read (4.97 vs 2.86 ns, Chez 10.4.1) — nothing next
;; to the 200 ns count path it saves. Weak, so a redefined type's descriptor is
;; still collectable. A miss inserts under the mutex; reads stay lock-free, which
;; a Chez hashtable survives (writer-vs-writer is what corrupts one).
(define jrdesc-ifc-tbl (make-weak-eq-hashtable))
(define jrdesc-ifc-mutex (make-mutex))
(define (jrdesc-ifc d) (hashtable-ref jrdesc-ifc-tbl d #f))
(define (jrdesc-ifc-set! d v) (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! jrdesc-ifc-tbl d v)))
;; A macro, not a procedure: every record op's derived-vector hit compares it,
;; and the call was a third of that hit (9 ns, #1713). Two global reads.
(define-syntax jrdesc-ifc-epoch
  (syntax-rules () ((_) (fx+ jch-graph-epoch jolt-proto-epoch))))
;; ---- the methods a core fn calls --------------------------------------------
;; A core fn calls a method of a host interface: (count x) is Counted.count. What a
;; protocol of the program's calls count is another method: (.count x) finds it, and
;; (count x) must not. So a name core fns look up stands for the interfaces it is
;; called through, and a type has the method when it implements one of those. This is
;; the one list of them. A name that is not here is one every class has (equals,
;; hashCode, toString), or its caller has asked for the interface.
(define core-method-ifaces
  (let ((t (make-hashtable string-hash string=?)))
    (for-each
      (lambda (row) (for-each (lambda (name) (hashtable-set! t name (cdr row))) (car row)))
      '((("count") "clojure.lang.Counted")
        (("seq") "clojure.lang.Seqable")
        (("first" "next" "more") "clojure.lang.ISeq")
        (("cons" "empty" "equiv") "clojure.lang.IPersistentCollection")
        (("hasheq") "clojure.lang.IHashEq")
        (("valAt") "clojure.lang.ILookup")
        (("nth") "clojure.lang.Indexed")
        (("peek" "pop") "clojure.lang.IPersistentStack")
        (("rseq") "clojure.lang.Reversible")
        (("assoc") "clojure.lang.Associative")
        (("entryAt") "clojure.lang.Associative" "clojure.lang.ITransientAssociative2")
        (("assocEx" "without") "clojure.lang.IPersistentMap")
        (("disjoin") "clojure.lang.IPersistentSet")
        (("contains") "clojure.lang.IPersistentSet" "java.util.Set" "clojure.lang.ITransientSet")
        (("containsKey") "clojure.lang.Associative" "java.util.Map" "clojure.lang.ITransientAssociative2")
        (("asTransient") "clojure.lang.IEditableCollection")
        (("reduce") "clojure.lang.IReduceInit")
        (("kvreduce") "clojure.lang.IKVReduce")
        (("invoke" "applyTo") "clojure.lang.IFn")
        (("deref") "clojure.lang.IDeref" "clojure.lang.IBlockingDeref")
        (("isRealized") "clojure.lang.IPending")
        (("meta") "clojure.lang.IMeta")
        (("withMeta") "clojure.lang.IObj")
        (("iterator") "java.lang.Iterable")
        (("hasNext") "java.util.Iterator")
        (("size") "java.util.Collection" "java.util.Map")
        (("isEmpty" "containsValue" "keySet" "values" "entrySet") "java.util.Map")
        (("length" "charAt") "java.lang.CharSequence")
        (("compareTo") "java.lang.Comparable")
        (("compare") "java.util.Comparator")
        (("getName" "getNamespace") "clojure.lang.Named")
        (("chunkedFirst" "chunkedMore" "chunkedNext") "clojure.lang.IChunkedSeq")
        (("getData") "clojure.lang.IExceptionInfo")))
    t))
;; The type or reify X is one of NAME's interfaces for ISA? and leaves NAME out at ARGC
;; arguments (#f for any): what a core fn that calls it raises, as a procedure, else #f.
(define (abstract-core-method name argc isa?)
  (and (exists (lambda (i)
                 (and (if argc
                          (iface-abstract-method? i name (fx- argc 1))
                          (pair? (row-arities (hashtable-ref iface-abstract-methods i " ") name)))
                      (isa? i)))
               (hashtable-ref core-method-ifaces name '()))
       (lambda (x . _) (abstract-method-throw x name))))
;; The method NAME, called with ARGC arguments counting the receiver (any number for
;; #f), that a core fn finds on the type filed under RTAG, or #f. The one written
;; under a head that is such an interface, or that jolt has no model of and so could
;; be; else, as a class has one method of a name and arity whatever head it stands
;; under, any of a type that implements the interface.
(define (rtag-method rtag name argc)
  (let ((es (tmi-entries rtag name)))
    (and (pair? es)
         (let ((ifaces (hashtable-ref core-method-ifaces name #f)))
           (define (pick ok?)
             (let ((e (find (lambda (e) (and (or (not argc) (proc-accepts? (cdr e) argc)) (ok? (car e)))) es)))
               (and e (cdr e))))
           (if ifaces
               (or (pick (lambda (head) (head-in-ifaces? head ifaces)))
                   (and (tag-declares-iface? rtag ifaces) (pick (lambda (head) #t))))
               (pick (lambda (head) #t)))))))
(define (head-in-ifaces? head ifaces)
  (and (not (proto-key-qualified? head))
       (or (exists (lambda (i) (jch-isa? head i)) ifaces) (not (jch-known? head)))))
;; ...or one that raises, for a method the type's interface declares and the type leaves
;; out. A defrecord's class has the map's methods itself.
(define (rtag-core-method rtag name argc)
  (or (rtag-method rtag name argc)
      (abstract-core-method name argc
        (lambda (i)
          (and (tag-declares-iface? rtag (list i))
               (not (and (hashtable-ref chez-record-type-tbl rtag #f)
                         (exists (lambda (r) (jch-isa? r i)) record-ifaces))))))))
;; ...as a collection's lookup, what get and a keyword call ask a type that is no
;; defrecord (RT.get): ILookup.valAt, as (3-arity . 2-arity), else a procedure of the
;; type, the key and a default which goes through java.util.Map or a set, else #f, a
;; type with no lookup. One whose method the interface leaves abstract raises that.
(define (tag-lookup rtag)
  (define (is? iface) (or (jch-isa? rtag iface) (tag-declares-iface? rtag (list iface))))
  (define (own name argc) (find-method-any-protocol-arity rtag name argc))
  (let ((m3 (rtag-method rtag "valAt" 3)) (m2 (rtag-method rtag "valAt" 2)))
    (cond ((or m3 m2) (cons m3 m2))
          ((is? "clojure.lang.ILookup") (lambda (x k d) (abstract-method-throw x "valAt")))
          (else (lookup-from is? own)))))
;; RT.getFrom of what is no ILookup: that procedure, for what IS? says is a
;; java.util.Map or a set, over the methods OWN finds by name and arity, else #f. nil
;; for no default is get's, which asks for the key alone.
(define (lookup-from is? own)
  (define (through member)
    (let ((get (own "get" 2)) (has? (own member 2)))
      (lambda (x k d)
        (cond ((and (not (jolt-nil? d))
                    (not (jolt-truthy? (if has? (jolt-invoke has? x k) (abstract-method-throw x member)))))
               d)
              (get (jolt-invoke get x k))
              (else (abstract-method-throw x "get"))))))
  (cond ((is? "java.util.Map") (through "containsKey"))
        ((or (is? "clojure.lang.IPersistentSet") (is? "clojure.lang.ITransientSet")) (through "contains"))
        (else #f)))
;; The collection shape a type or reify prints in (records.ss jrec-coll-pr), told by
;; IS?, which says whether it is an instance of an interface.
;; The shape order is the JVM's print-method precedence, verified against it: ISeq
;; outranks IPersistentVector / IPersistentSet / IPersistentMap, and IRecord
;; outranks IPersistentMap (prefer-method), so a defrecord has no shape at all.
;; Exactly these four have a print-method there — a type declaring only
;; IPersistentList or IPersistentCollection falls through to #object[…], so neither
;; is listed.
(define (coll-print-shape is?)
  (cond ((is? "clojure.lang.ISeq") 'seq)
        ((is? "clojure.lang.IPersistentVector") 'vec)
        ((is? "clojure.lang.IPersistentSet") 'set)
        ((is? "clojure.lang.IPersistentMap") 'map)
        ;; print-method's java.util arms: one that is a java.util.Map prints as a
        ;; map, over its entrySet; a RandomAccess one as [..] (preferred over
        ;; List), a List as (..) and a Set as #{..}, over its seq
        ((is? "java.util.Map") 'jmap)
        ((is? "java.util.RandomAccess") 'jvec)
        ((is? "java.util.List") 'jlist)
        ((is? "java.util.Set") 'jset)
        (else #f)))
;; The epoch is read BEFORE the graph is asked, and deliberately not inline in the
;; vector: Chez evaluates arguments right to left, so an inline read would happen
;; last and stamp answers derived from the OLD graph with the epoch of the new one
;; — a stale entry that revalidation could never catch. Reading it first can only
;; understamp, which costs one re-derivation.
(define (jrdesc-derive-ifc d record?)
  ;; RTAG is the class: its place in the class graph and where its impls are filed.
  ;; It differs from the name TAG for a redefined type's old instances (records.ss
  ;; jrdesc-rtag)
  (let ((tag (jrdesc-tag d))
        (rtag (jrdesc-rtag d))
        (epoch (let ((e (jrdesc-ifc-epoch))) (epoch-read-fence) e)))
    (vector epoch
            (and (not record?) (coll-print-shape (lambda (iface) (jch-isa? rtag iface))))
            (jch-isa? rtag "java.lang.CharSequence")
            record?
            (and (not record?) (tag-declares-iface? rtag jrec-coll-ifaces))
            ;; slot 5: jrec-method/args' answers, method name -> ((nargs . method) ...)
            (make-weak-eq-hashtable)
            ;; slot 6: what looks a key up in an instance, the type's fields apart
            ;; (tag-lookup). The JVM gives a bare deftype no key lookup of its
            ;; own, so a declared valAt IS the lookup and answers for every key --
            ;; a field-named one included, which is the whole point when the slot
            ;; holds something valAt is there to transform (typed.clojure keeps a
            ;; lazy thunk in one and forces it here). A defrecord keeps its
            ;; generated field-first lookup: the JVM will not compile one that
            ;; declares another valAt, and jolt asks it for the other keys.
            ;; Derived here, so the get path pays the vector-ref it already pays
            ;; for the flags above rather than two string hashes per lookup.
            (if record?
                (let ((m3 (rtag-method rtag "valAt" 3)) (m2 (rtag-method rtag "valAt" 2)))
                  (and (or m3 m2) (cons m3 m2)))
                (tag-lookup rtag))
            ;; slot 7: the type's declared impl per method NAME (jrec-method),
            ;; filled on first ask. Here, and not a table of its own, so it is
            ;; retired with the rest of this vector when either epoch moves.
            (make-weak-eq-hashtable)
            ;; slot 8: instance?'s own-type answer per class NAME
            ;; (jrec-declares-class?, records-interop.ss), keyed eq? like slot 7.
            (make-weak-eq-hashtable)
            ;; slot 9: jrec-method-arity's answers, method name -> ((nargs . impl) …)
            (make-weak-eq-hashtable)
            ;; slot 10: satisfies?'s answer per protocol NAME (records-dispatch.ss)
            (make-weak-eq-hashtable)
            ;; slot 11: jrec-type-isa?'s answer per interface NAME
            (make-weak-eq-hashtable)
            ;; slot 12: the methods the core fns call on every use, and what
            ;; equality asks of the type, read through the methods-* names above.
            ;; Only the callable is kept, never an answer: each can read mutable
            ;; state. The type is an IPersistentCollection when it is a defrecord
            ;; or has an equiv impl, which an extend-type can add without a
            ;; class-graph edge. The three after it are what a jolt collection's
            ;; own equiv asks of the other side (jrec-ipc-equiv): is it a
            ;; java.util.List or Sequential, a java.util.Map that is not an
            ;; IPersistentMap or also declares MapEquivalence
            ;; (APersistentMap.equiv's test — flatland's ordered map passes it, a
            ;; defrecord does not), a java.util.Set.
            (let ((equiv (rtag-core-method rtag "equiv" 2)))
              (vector equiv
                      (rtag-method rtag "equals" 2)
                      (and (or record? equiv (jch-isa? rtag "clojure.lang.IPersistentCollection")) #t)
                      (and (not record?)
                           (or (jch-isa? rtag "clojure.lang.Sequential") (jch-isa? rtag "java.util.List")) #t)
                      (and (jch-isa? rtag "java.util.Map")
                           (or (not (jch-isa? rtag "clojure.lang.IPersistentMap"))
                               (jch-isa? rtag "clojure.lang.MapEquivalence"))
                           #t)
                      (and (jch-isa? rtag "java.util.Set") #t)
                      (or (rtag-core-method rtag "hasheq" 1) (rtag-method rtag "hashCode" 1))
                      (rtag-method rtag "seq" 1)
                      (rtag-method rtag "peek" 1)
                      (rtag-method rtag "pop" 1)
                      (rtag-method rtag "assoc" 3)
                      (rtag-method rtag "toString" 1)))
            ;; slot 13: jrec-dash-field-index's answers, "-name" -> slot or #f
            (make-weak-eq-hashtable)
            ;; slot 14: a PLAIN record — see jrec-plain? below
            (and record?
                 (not (jch-isa? rtag "java.lang.CharSequence"))
                 (not (exists (lambda (nm) (rtag-method rtag nm #f)) jrec-map-method-names))
                 (not (exists (lambda (p) (find-protocol-method rtag (car p) (cdr p)))
                              jrec-reduce-protocols)))
            ;; slot 15: the type's field casts (chez-record-prim-tbl), or
            ;; #f — what assoc casts a replaced field by, read here rather than
            ;; through a string-keyed lookup on every assoc
            (hashtable-ref chez-record-prim-tbl tag #f)
            ;; slot 16: the type's own IObj, as (meta-impl . withMeta-impl), or
            ;; #f when it declares neither -- what meta and with-meta ask on
            ;; every call (natives-meta.ss, through jrec-iobj/i), so a record that keeps its
            ;; meta in the slot answers with one vector-ref instead of two
            ;; by-name lookups. Not the plain flag: a type is plain only when
            ;; it declares none of a long list of names (rewrite-clj's nodes
            ;; declare a protocol method named length, which is CharSequence's).
            (let ((m (rtag-core-method rtag "meta" 1)) (w (rtag-core-method rtag "withMeta" 2)))
              (and (or m w) (cons m w)))
            ;; slot 17: the fields are keys -- a defrecord, or a type this
            ;; process never defined (an instance that came in through an
            ;; image, its code not loaded), which cannot say which it was and
            ;; keeps the field form, as jrec-pr prints it. A deftype has no key
            ;; lookup of its own (records.ss jrec-ref). The deftype ctor indexes
            ;; the tag just before jch-set-supers!, whose epoch bump re-derives.
            (or record? (not (hashtable-ref chez-deftype-tag-set tag #f))))))
;; The derived vector of the descriptor asked last, as (desc . vector). Every
;; record op opens with jrdesc-ifc-of, and a weak-table probe is most of what a
;; plain record's count or contains? costs; a loop over one record type asks the
;; same descriptor every time. The pair is replaced whole, never mutated, so a
;; racing reader sees either the old pair or the new one, both consistent; the
;; epoch is still checked on the vector, so a hit can never outlive a change.
;; Keep the previous pair too. Alternating between a user collection and
;; its keys would otherwise allocate a pair on every switch. Both slots
;; check the epoch, and a hit in the second slot needs no writes.
(define jrdesc-ifc-last (cons #f #f))
(define jrdesc-ifc-prev jrdesc-ifc-last)
(define (jrdesc-ifc-of x)
  (let ((d (jrec-desc x)) (l jrdesc-ifc-last) (p jrdesc-ifc-prev))
    (cond ((and (eq? (car l) d) (fx=? (vector-ref (cdr l) 0) (jrdesc-ifc-epoch))) (cdr l))
          ((and (eq? (car p) d) (fx=? (vector-ref (cdr p) 0) (jrdesc-ifc-epoch))) (cdr p))
          (else
           (let* ((c (jrdesc-ifc d))
                  (v (if (and c (fx=? (vector-ref c 0) (jrdesc-ifc-epoch))) c
                         (let ((fresh (jrdesc-derive-ifc d (jrec-record?-uncached x))))
                           (memory-order-release)
                           (jrdesc-ifc-set! d fresh)
                           fresh))))
             (set! jrdesc-ifc-prev l)
             (let ((pair (cons d v)))
               (memory-order-release)
               (set! jrdesc-ifc-last pair))
             v)))))
;; A PLAIN record is a defrecord that declares none of the methods the generic
;; collection ops consult on a record — no count, containsKey, assoc, seq, valAt,
;; equiv, hasheq, kvreduce, reduce, iterator… of its own, under any protocol or
;; interface — and is not a CharSequence. That is nearly every defrecord, and for
;; it the map behaviour is fixed: its fields in declared order, then the
;; extension map. Clojure's defrecord compiles exactly that behaviour into the
;; class, so count/containsKey/valAt/assoc are direct methods there; here the
;; core dispatchers (count, contains?, seq, empty?, conj, assoc, dissoc,
;; keys/vals, reduce-kv, reduce, into, =, hash) test this flag BEFORE their arm
;; walk and answer from the slots, instead of walking every host arm and then
;; asking the type's method table by name (a string-keyed lookup per method,
;; several per op). Anything that is not plain — a deftype, a record overriding
;; one of these — keeps the arm walk unchanged.
;;
;; coll-reduce and kv-reduce are clojure.core.protocols' CollReduce and
;; IKVReduce: a record with its own impl reduces through it (seq.ss
;; user-coll-reduce), so none of the plain record shortcuts may answer for it.
;;
;; Sound because no arm but this file's own claims a plain record (the
;; records-coll arms below exclude one explicitly, and recfast-test.ss asserts
;; every registry is clear of it), so answering ahead of the walk cannot preempt
;; anything. Revalidated with the rest of the derived vector: an extend-type that
;; adds one of these methods later bumps the protocol epoch, and the type stops
;; being plain on its next op.
(define jrec-map-method-names
  '("count" "containsKey" "contains" "assoc" "assocEx" "without" "seq" "cons"
    "empty" "valAt" "get" "entryAt" "equiv" "equals" "hasheq" "hashCode"
    "kvreduce" "reduce" "iterator" "nth" "peek" "pop" "first" "next" "more"
    "length" "charAt" "size" "isEmpty" "containsValue" "keySet" "values" "entrySet"))
;; the protocols a reduction asks, declared by the type or extended to it
(define jrec-reduce-protocols
  '(("clojure.core.protocols/CollReduce" . "coll-reduce")
    ("clojure.core.protocols/IKVReduce" . "kv-reduce")))
(define (jrec-plain? x) (and (jrec? x) (vector-ref (jrdesc-ifc/i x) 14)))
;; A record's own IObj impls (slot 16): (meta . withMeta), either #f, or #f,
;; through records.ss jrdesc-ifc/i, the derived vector's open-coded
;; last-descriptor hit (#1713): meta and with-meta ask it for every record.
(define-syntax jrec-iobj/i
  (syntax-rules ()
    ((_ x0) (vector-ref (jrdesc-ifc/i x0) 16))))
;; The method a core fn calls on a record or type by the name METHOD (rtag-method), or
;; #f. Every collection op on a record asks this first — equality asks it for equiv and
;; equals on both operands, hashing for hasheq and hashCode, meta/assoc/nth/count
;; each for their own — and rtag-method answers from string-keyed tables per call.
;; core.logic keys its substitution maps on LVars, which declare
;; equals and hashCode, so every map probe paid four such lookups per key compared.
;; Keyed eq? on the name: callers pass literals, so a repeat is one eq?-ref; a
;; name spelled by a different string object just fills its own entry.
(define (jrec-method x method)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 7))
         (hit (hashtable-ref t method 'none)))
    (if (eq? hit 'none)
        (let ((m (rtag-core-method (jrec-rtag x) method #f)))
          (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! t method m))
          m)
        hit)))
;; ...and by its arity too, NARGS counting the receiver (slot 5): the type's own
;; method, else the default its interface has, else what raises for an abstract one.
(define (jrec-method/args x method nargs)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 5))
         (hit (assv nargs (hashtable-ref t method '()))))
    (if hit
        (cdr hit)
        (let ((m (or (rtag-method (jrec-rtag x) method nargs)
                     (and iface-default-hook (iface-default-hook x method (fx- nargs 1)))
                     (rtag-core-method (jrec-rtag x) method nargs))))
          (jolt-with-mutex jrdesc-ifc-mutex
            (hashtable-set! t method (cons (cons nargs m) (hashtable-ref t method '()))))
          m))))
;; The impl X's type gives METHOD of the protocol PROTO, declared or extended, or #f.
;; Kept beside jrec-method's answers, under PROTO, which is no method's name; a
;; protocol asked for two methods would need a key of its own for each.
(define (jrec-proto-method x proto method)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 7))
         (hit (hashtable-ref t proto 'none)))
    (if (eq? hit 'none)
        (let* ((desc (jrec-desc x))
               (m (or (find-protocol-method-desc desc proto method)
                      (find-protocol-method (jrdesc-rtag desc) proto method))))
          (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! t proto m))
          m)
        hit)))
;; Does a record TYPE implement IFACE — its own tag, an interface or protocol it
;; declares, or their ancestry in the class graph? The question map?/coll?/
;; vector?/… ask of a deftype, answered from the type alone and memoized per type
;; (slot 11, keyed eq? on the literal interface name).
;;
;; It must NOT be instance?: instance? consults the library arms, and a library's
;; value-tags arm (__register-class!) is a predicate over arbitrary values that
;; may well call map? — which asked instance? of the same deftype, which asked the
;; arm again: an unbounded recursion that hung any (satisfies? P x) or
;; (instance? P x) on such a value once a library had registered one.
(define (jrec-type-isa? x iface)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 11))
         (hit (hashtable-ref t iface 'none)))
    (if (eq? hit 'none)
        (let* ((rtag (jrec-rtag x))
               (ans (or (jrec-declares-class? rtag iface) (jch-isa? rtag iface))))
          (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! t iface ans))
          ans)
        hit)))
;; The declared slot a (.-name x) field read names, or #f: METHOD is the dashed
;; name the call site passes as a literal, so a repeat is one eq?-ref (slot 13)
;; where the read built the undashed substring, interned it as a keyword and
;; looked that up per call — ~70 ns of a deftype equals that reads the other
;; instance's field, which every map probe keyed on such a type runs.
(define (jrec-dash-field-index x method)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 13))
         (hit (hashtable-ref t method 'none)))
    (if (eq? hit 'none)
        (let ((i (and (fx>? (string-length method) 1)
                      (char=? (string-ref method 0) #\-)
                      (jrec-field-index x (keyword #f (substring method 1 (string-length method)))))))
          (jolt-with-mutex jrdesc-ifc-mutex (hashtable-set! t method i))
          i)
        hit)))
;; The method a dot call (.METHOD x ...) finds, by the name and the arity (NARGS counts
;; the receiver) under whatever head, a protocol of the program's included. Cached and
;; keyed as jrec-method is; find-method-any-protocol-arity
;; decides, then an interface's default method of that arity (Map.remove(k, v), of
;; a type that writes remove(k)).
(define (jrec-method-arity x method nargs)
  (let* ((t (vector-ref (jrdesc-ifc-of x) 9))
         (hit (assv nargs (hashtable-ref t method '()))))
    (if hit
        (cdr hit)
        (let* ((own (find-method-any-protocol-arity (jrec-rtag x) method nargs))
               (m (or own (and iface-default-hook (iface-default-hook x method (fx- nargs 1))))))
          (jolt-with-mutex jrdesc-ifc-mutex
            (hashtable-set! t method (cons (cons nargs m) (hashtable-ref t method '()))))
          m))))

;; A CharSequence is not a collection, but three of RT's entry points name one
;; anyway — RT.count is its length, RT.seq walks its characters, RT.nth reads one
;; by index. A deftype or reify presenting a WINDOW over a string (instaparse's
;; Segment) relies on all three. The cached flag is checked BEFORE the method lookup, not
;; after: these sit on the count path, where find-method-any-protocol has to walk
;; the type's protocol tables, and asking it first cost 1.26x on (count deftype).
;; A type that is not a CharSequence now pays a vector-ref and a fixnum compare.
(define (own-charseq? x)
  (cond ((jrec? x) (vector-ref (jrdesc-ifc-of x) 2))
        ((jreify? x) (reify-isa? x "java.lang.CharSequence"))
        (else #f)))
;; length and charAt are there for each: one that leaves them out has what raises.
(define (own-charseq-method x name)
  (and (own-charseq? x) (iface-method x name #f)))
;; The characters of a CharSequence type, lazily, through length + charAt —
;; the pair the interface guarantees, and what StringSeq reads on the JVM. Not
;; via toString: a seq must not depend on a method seq does not use.
(define (own-charseq->seq x)
  (let ((n (->idx (jolt-invoke (own-charseq-method x "length") x)))
        (charat (own-charseq-method x "charAt")))
    (let build ((i 0))
      (if (fx>=? i n)
          jolt-nil
          (cseq-lazy (jolt-invoke charat x i) (lambda () (build (fx+ i 1))))))))
;; The content of a CharSequence type as one string, for the callers that need
;; a whole string rather than a walk (the regex entry points). toString is what the
;; interface guarantees and what a window type implements, so prefer it; a type
;; that declares the interface without one is assembled from charAt. #f when the
;; value is no CharSequence type at all.
(define (own-charseq->string x)
  (cond ((own-charseq-method x "toString")
         => (lambda (m) (jolt-need-str (jolt-invoke m x))))
        ((own-charseq? x) (list->string (seq->list (own-charseq->seq x))))
        (else #f)))

;; A deftype that DECLARES a clojure.lang collection interface but leaves one of
;; its methods unimplemented throws AbstractMethodError when a core fn reaches
;; for it, like the JVM — it must not fall back to the bare-deftype
;; fields-as-map behavior (fireworks renders such types by catching this).
;; Records are exempt: defrecord generates the full map implementation.
;;
;; The roots of those interfaces: every other one extends one of them.
(define jrec-coll-ifaces
  '("clojure.lang.Seqable" "clojure.lang.Counted" "clojure.lang.ILookup"
    "clojure.lang.Reversible" "clojure.lang.Sorted"))
;; Does the type tagged TAG declare one of IFACES, or an interface that extends one?
;; An interface filed by extend-type counts as declared. Keyed by TAG so
;; jrdesc-derive-ifc can compute it once per type; the walk builds a key list,
;; which is why answering it per call was worth caching.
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
;; iface-method: the single deftype/reify interface-method lookup. Returns the
;; impl fn for METHOD of a host interface that V (a deftype/record OR a reify)
;; implements (core-method-ifaces), or #f. NARGS
;; (including `this`) selects the matching arity for a deftype; #f means any
;; arity. Core fns route interface dispatch through this instead of each
;; re-deriving jrec-vs-reify lookup and arity handling.
(define (iface-method v method nargs)
  (cond ((jrec? v)
         (if nargs (jrec-method/args v method nargs) (jrec-method v method)))
        ;; a reify answers the methods it writes. Its iterator may also be one an
        ;; abstract class it declares supplies (a proxy over java.util.AbstractList
        ;; inherits one), which is what the seqable check asks; any other
        ;; inherited member is asked for by calling it (an abstract class's table
        ;; also holds stubs for what it leaves abstract, which are no answer here)
        ((jreify? v) (or (reify-core-method v method)
                         (and abstract-class-method-hook (string=? method "iterator")
                              (abstract-class-method-hook v method))))
        (else #f)))
;; a record counts its declared fields plus anything assoc'd on beyond them
(define (jrec-field-count coll)
  (+ (jrec-nfields coll)
     (let ((ext (jrec-ext coll))) (if (jolt-nil? ext) 0 (jolt-count ext)))))
(define (jrec-plain-count r)
  (let ((ext (jrec-ext r)))
    (fx+ (jrdesc-nfields (jrec-desc r)) (if (jolt-nil? ext) 0 (jolt-count ext)))))
;; RT.countFrom of a type or reify that is no Counted, as a procedure of it, else #f: an
;; IPersistentCollection by walking its seq, a CharSequence by its length, a
;; java.util.Collection or Map by its size, and a Map$Entry is 2.
(define (count-from x)
  (define (is? iface) (if (jrec? x) (jrec-type-isa? x iface) (reify-isa? x iface)))
  (cond ((is? "clojure.lang.IPersistentCollection") count-by-seq)
        ((is? "java.lang.CharSequence") (iface-method x "length" #f))
        ((or (is? "java.util.Collection") (is? "java.util.Map")) (iface-method x "size" #f))
        ((is? "java.util.Map$Entry") count-of-entry)
        (else #f)))
;; By next alone: a first may be dear, or throw. What counts itself says how many are left.
(define (count-by-seq x)
  (let loop ((s (if (self-iseq? x) x (jolt-seq x))) (n 0))
    (if (and (self-iseq? s) (not (if (jrec? s) (jrec-cl s "count") (reify-core-method s "count"))))
        (loop (self-iseq-next s) (fx+ n 1))
        (+ n (jolt-count s)))))
(define (count-of-entry x) 2)
(register-count-arm! (lambda (coll) (or (and (jrec? coll) (not (jrec-plain? coll)))
                                        (jolt-transient? coll)))
  (lambda (coll)
    (cond
      ((jolt-transient? coll) (t-count coll))
      ((jrec-cl coll "count") => (lambda (m) (jolt-invoke m coll)))
      ;; One cached read answers the rest. A defrecord IS a map of its fields, and
      ;; is the common case here, so it is settled before anything else.
      (else
       (let ((ifc (jrdesc-ifc-of coll)))
         (cond
           ;; slot 17: a defrecord, or a type this process never defined
           ((vector-ref ifc 17) (jrec-field-count coll))
           ((count-from coll) => (lambda (m) (jolt-invoke m coll)))
           ;; a deftype that is none of those has no count
           (else (throw-jvm 'UnsupportedOperationException
                            (string-append "count not supported on this type: "
                                           (chez-shape-simple-name (jrec-tag coll)))))))))))
;; contains?: a deftype implementing Associative/containsKey (e.g. core.cache's
;; caches) answers through that; a plain defrecord checks its fields.
(register-contains-arm! (lambda (coll) (jrec-cl coll "containsKey"))
  (lambda (coll k) (if (jolt-truthy? (jolt-invoke (jrec-cl coll "containsKey") coll k)) #t #f)))
;; a deftype implementing clojure.lang.IPersistentSet/Set.contains (a set-like type
;; has membership, not keys) — (contains? an-ordered-set k) routes to it. RT.contains
;; asks for an Associative first: a vector type has both, and its contains is
;; java.util.Collection's, which looks for a value.
(register-contains-arm! (lambda (coll) (and (jrec? coll) (jrec-cl coll "contains")
                                            (not (jrec-cl coll "containsKey"))))
  (lambda (coll k) (if (jolt-truthy? (jolt-invoke (jrec-cl coll "contains") coll k)) #t #f)))
;; a defrecord (no containsKey/contains of its own) checks its fields; guarded so
;; the containsKey- and contains-method arms above (registered first, checked
;; after this one in the newest-first walk) win for a deftype that declares
;; either — else contains?/find on a map-like (OrderedMap: containsKey) or set-like
;; (OrderedSet: contains) deftype reads field presence, not the type's membership.
;; A deftype that declares neither is no Associative and no Set: contains? throws
;; IllegalArgumentException, as RT.contains does.
(register-contains-arm! (lambda (coll) (and (jrec? coll)
                                            (vector-ref (jrdesc-ifc-of coll) 17)
                                            (not (jrec-plain? coll))
                                            (not (jrec-cl coll "containsKey"))
                                            (not (jrec-cl coll "contains"))))
  (lambda (coll k) (jrec-has? coll k)))
(register-contains-arm! jolt-transient? t-contains?)
;; APersistentVector.compareTo: a vector of N elements, which ITH reads, against any
;; IPersistentVector, by the counts and then the elements. compare's own vector clause
;; is for two of jolt's; here O is a deftype or reify that declares the interface.
(define (vector-compare-to n ith o)
  (let ((m (jnum->exact (jolt-count o))))
    (cond ((< n m) -1)
          ((> n m) 1)
          (else (let loop ((i 0))
                  (if (fx=? i n)
                      0
                      (let ((c (jolt-compare (ith i) (jolt-nth o i))))
                        (if (eqv? c 0) (loop (fx+ i 1)) c))))))))
(define (pvec-compare-to v o)
  (vector-compare-to (pvec-cnt v) (lambda (i) (pvec-nth-in-range v i)) o))
;; empty?: a transient is empty when its count is 0 (transients gained empty?/
;; bounded-count support in Clojure 1.12). Without this arm empty? fell through to
;; (jolt-seq coll), which throws on a transient.
(register-empty-arm! jolt-transient? (lambda (t) (zero? (t-count t))))
;; nth: transient unwrapping (vec→direct buf access, other→fallback), then original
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
                      (begin (index-int-check! idx) (throw-jvm 'IndexOutOfBoundsException jolt-nil))))
                (%r-jolt-nth (if (eq? (jolt-transient-kind coll) 'fun) (fun-coll! coll) (jolt-transient-buf coll)) i)))
          (%r-jolt-nth coll i)))
    ((coll i d)
     (if (jolt-transient? coll)
         (if (eq? (jolt-transient-kind coll) 'vec)
             (let ((idx (->idx i)))
               (if (tvec-in-bounds? coll idx) (tvec-ref coll idx) (begin (index-int-check! idx) d)))
             (%r-jolt-nth (if (eq? (jolt-transient-kind coll) 'fun) (fun-coll! coll) (jolt-transient-buf coll)) i d))
         (%r-jolt-nth coll i d)))))
;; assoc: replacing a declared field copies the record with that one slot
;; changed; any other key grows the extension map (the fields are shared).
;; jrec-assoc1 is a record's whole assoc, meta kept by the copy itself, so
;; collections.ss jolt-assoc3 calls it straight for a record (resolved at call
;; time: this file loads after it), past the wrappers and meta-carry.
(define %r-jolt-assoc1 jolt-assoc1)
(define (jrec-assoc1 coll k v)
      (let ((ifc (jrdesc-ifc/i coll)))
        (cond ((methods-assoc (vector-ref ifc 12))
               => (lambda (m) (m coll k v)))
              ;; Lookup on a deftype does not make it an Associative.
              ((not (jrec-record? coll)) (%r-jolt-assoc1 coll k v))
              (else
               (let ((i (and (keyword? k) (jrec-field-index coll k))))
                 (if i
                     (let ((v2 (jrec-flag-coerce (vector-ref ifc 15) i v)))
                       (make-jrec-from-existing coll i v2 (jrec-ext coll)))
                     (let ((ext (jrec-ext coll)))
                       (make-jrec-from-existing coll #f #f
                                  (%r-jolt-assoc1 (if (jolt-nil? ext) empty-pmap ext) k v)))))))))
(set! jolt-assoc1 (lambda (coll k v)
  (if (jrec? coll) (jrec-assoc1 coll k v) (%r-jolt-assoc1 coll k v))))
;; dissoc: a deftype implementing IPersistentMap/without answers through it.
;; Removing a declared field downgrades a plain record to a map (JVM parity); an
;; extension key drops from the ext map (normalized back to jolt-nil when empty).
;; Any other key still answers a NEW record, as defrecord's without does
;; (new R(fields, __meta, not-empty(dissoc __extmap k))): (identical? r (dissoc
;; r :absent)) is false on the JVM.
;; defrecord's without builds (into {} this) and then dissocs: into goes through a
;; transient, so a record of more than 8 entries (fields plus ext keys) becomes a
;; hash map, whatever its keys, on 1.12 and 1.13 alike. Fewer stay an array map.
(define (jrec->map-without r drop-k)
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r))) (n (vector-length fkeys))
         (ext (jrec-ext r))
         (total (if (jolt-nil? ext) n (+ n (jolt-count ext)))))
    (if (> total 8)
        (jolt-hash-map-build
          (let loop ((i (- n 1))
                     (acc (if (jolt-nil? ext)
                              '()
                              (fold-right (lambda (p acc) (cons (car p) (cons (cdr p) acc)))
                                          '() (jrec-ext-pairs ext)))))
            (if (< i 0)
                acc
                (let ((fk (vector-ref fkeys i)))
                  (loop (- i 1)
                        (if (eq? fk drop-k) acc (cons fk (cons (jrec-field-ref r i) acc))))))))
        (jrec->amap-without r drop-k fkeys n))))
(define (jrec->amap-without r drop-k fkeys n)
  (let ()
    (let loop ((i 0) (m empty-pmap))
      (if (= i n)
          (let ((ext (jrec-ext r)))
            (if (jolt-nil? ext) m
                (fold-left (lambda (mm p) (%r-jolt-assoc1 mm (car p) (cdr p))) m (jrec-ext-pairs ext))))
          (let ((fk (vector-ref fkeys i)))
            (loop (+ i 1) (if (eq? fk drop-k) m (%r-jolt-assoc1 m fk (jrec-field-ref r i)))))))))
(define %r-jolt-dissoc2 jolt-dissoc2)
;; One key's step, keeping the record's metadata on what it answers -- the
;; record, or the map a field's removal downgrades it to -- as defrecord's
;; without does on the JVM. ABSENT is what an absent key on a record with no
;; extension map answers: the record itself while folding several keys (the
;; fold copies once at the end), a jrec-copy for one key -- the new record the
;; JVM's without builds.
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
                   (make-jrec-from-existing coll #f #f
                                            (if (= 0 (jolt-count ne)) jolt-nil ne))))))))))
(define (jrec-dissoc-step coll k)
  (if (jrec? coll)
      (jrec-dissoc-rec coll k coll)
      (%r-jolt-dissoc2 coll k)))           ; an earlier declared-field dissoc downgraded it
(define (jrec-dissoc1 coll k) (jrec-dissoc-rec coll k (jrec-copy coll)))
(define (jrec-dissoc-fold coll ks)
  (if (null? ks)
      coll
      (let ((r (fold-left jrec-dissoc-step coll ks)))
        (if (eq? r coll) (jrec-copy coll) r))))
(define (jrec-dissoc-many coll ks)
  (cond ((jrec-plain? coll) (jrec-dissoc-fold coll ks))
        ;; the first key alone: what the type's without answers may be another map
        ((jrec-cl coll "without")
         => (lambda (m) (fold-left jolt-dissoc2 (jolt-invoke m coll (car ks)) (cdr ks))))
        ((jrec-record? coll) (jrec-dissoc-fold coll ks))
        (else (jolt-dissoc-throw coll))))
(register-dissoc-arm! jrec? jrec-dissoc-many)
(set! jolt-dissoc2
  (lambda (coll k)
    (if (jrec? coll)
        (let ((ifc (jrdesc-ifc-of coll)))
          (cond ((vector-ref ifc 14) (jrec-dissoc-rec coll k (jrec-copy coll)))   ; plain record
                ((jrec-cl coll "without") => (lambda (m) (jolt-invoke m coll k)))
                ((vector-ref ifc 3) (jrec-dissoc1 coll k))                          ; record
                ;; a deftype without IPersistentMap is no map: the JVM's dissoc
                ;; casts and throws, a declared field's name or not
                (else (jolt-dissoc-throw coll))))
        (%r-jolt-dissoc2 coll k))))
;; keys/vals over a jrec read its entry seq (jolt-seq is method-first, so a
;; map-like deftype delegates to its Seqable; a defrecord's seq is its fields, so
;; the result is unchanged for records).
(define %r-jolt-keys jolt-keys)
(set! jolt-keys (lambda (m) (cond ((jrec-plain? m) (list->cseq (jrec-plain-fold m (lambda (k v acc) (cons k acc)))))
                                   ((jrec? m) (entry-seq-part m 0 sk-key-seq))
                                   (else (%r-jolt-keys m)))))
(define %r-jolt-vals jolt-vals)
(set! jolt-vals (lambda (m) (cond ((jrec-plain? m) (list->cseq (jrec-plain-fold m (lambda (k v acc) (cons v acc)))))
                                   ((jrec? m) (entry-seq-part m 1 sk-val-seq))
                                   (else (%r-jolt-vals m)))))
;; A plain record's entries, as a right fold: STEP is called (k v acc) from the
;; LAST entry back to the first, so consing builds the entries in seq order —
;; the declared fields, then the extension map in its own order — with no
;; reverse and no intermediate pair list.
(define (jrec-plain-fold r step)
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r)))
         (ext (jrec-ext r))
         (tail (if (jolt-nil? ext)
                   '()
                   (fold-right (lambda (p acc) (step (car p) (cdr p) acc)) '() (jrec-ext-pairs ext)))))
    (let loop ((i (fx- (vector-length fkeys) 1)) (acc tail))
      (if (fx<? i 0)
          acc
          (loop (fx- i 1) (step (vector-ref fkeys i) (jrec-field-ref r i) acc))))))
(define (jrec-plain-entries r)
  (jrec-plain-fold r (lambda (k v acc) (cons (make-map-entry k v) acc))))
;; reduce-kv over a plain record: the fields in declared order, then the
;; extension map, stopping at a reduced step. A partial fold (seq.ss's reduce
;; contract): the Reduced comes back wrapped and jolt-reduce-kv unwraps it.
(define (jrec-plain-kv-reduce r f init)
  (let* ((step (kv-step f))
         (fkeys (jrdesc-fkeys (jrec-desc r)))
         (n (vector-length fkeys)))
    (let loop ((i 0) (acc init))
      (if (fx=? i n)
          (let ((ext (jrec-ext r)))
            (cond ((jolt-nil? ext) acc)
                  ((pmap? ext) (pmap-kv-reduce ext step acc))
                  (else (let eloop ((ps (jrec-ext-pairs ext)) (acc acc))
                          (if (null? ps)
                              acc
                              (let ((x (step acc (caar ps) (cdar ps))))
                                (if (jolt-reduced? x) x (eloop (cdr ps) x))))))))
          (let ((x (step acc (vector-ref fkeys i) (jrec-field-ref r i))))
            (if (jolt-reduced? x) x (loop (fx+ i 1) x)))))))
;; conj onto a record, as defrecord's cons (imap-cons) does it: a map entry or
;; a vector assocs its first two elements, nil leaves the record as it is, and
;; anything else seqs into entries assoc'd in turn — any map (a sorted one, a
;; record), or a seq of entries. A native map folds directly, the same rule. The
;; plain-record path and the conj arm below both answer through this.
(define (jrec-conj-entry c e)
  (cond ((pvec? e) (jolt-assoc1 c (jolt-nth e 0) (jolt-nth e 1)))
        ((jolt-host-entry e) => (lambda (kv) (jolt-assoc1 c (car kv) (cdr kv))))
        (else (jolt-throw
               (jolt-host-throwable
                "java.lang.ClassCastException"
                (string-append "class " (guard (x (#t "?")) (jolt-class-label e))
                               " cannot be cast to class java.util.Map$Entry"))))))
(define (jrec-plain-conj coll x)
  (cond ((pmap? x) (pmap-fold-fwd x (lambda (k v c) (jolt-assoc1 c k v)) coll))
        ((jolt-nil? x) coll)
        ((or (pvec? x) (jolt-host-entry? x)) (jrec-conj-entry coll x))
        (else (let loop ((s (jolt-seq x)) (c coll))
                (if (jolt-nil? s)
                    c
                    (loop (seq-step s) (jrec-conj-entry c (seq-first s))))))))
(define (jrec-plain-empty? r)
  (and (fx=? 0 (jrdesc-nfields (jrec-desc r)))
       (let ((ext (jrec-ext r))) (or (jolt-nil? ext) (fx=? 0 (jolt-count ext))))))
;; a record's seq is its field map-entries in declared order, then any extensions.
(define (jrec-entry-list r)
  (let* ((fkeys (jrdesc-fkeys (jrec-desc r))) (n (vector-length fkeys)))
    (let loop ((i 0) (acc '()))
      (if (= i n)
          (let ((ext (jrec-ext r)))
            (append (reverse acc)
                    (if (jolt-nil? ext) '()
                        (map (lambda (p) (make-map-entry (car p) (cdr p))) (jrec-ext-pairs ext)))))
          (loop (+ i 1) (cons (make-map-entry (vector-ref fkeys i) (jrec-field-ref r i)) acc))))))
;; seq over a jrec stays METHOD-first: a declared seq wins, a defrecord seqs its
;; entries, a deftype that declares a collection interface without implementing
;; seq is an abstract-method error, and anything else falls through to jolt-seq's
;; "Don't know how to create ISeq from" — the JVM answer for a type that is not
;; Seqable, whatever its field count. Deciding emptiness from the jrec's own field
;; count instead would answer for the WRAPPER rather than the collection: a
;; deftype holding a backing map has one field, so it would never read as empty.
;; Arms dispatch newest-first. A declared seq (registered in post-prelude.ss)
;; wins, then a record's entries, then the characters of a CharSequence,
;; then the abstract-method error. That is RT.seqFrom's order — Seqable first,
;; CharSequence after it, and everything else an IllegalArgumentException — which
;; is why the error arm is registered FIRST and reached LAST. Only the names that
;; imply Seqable would beat CharSequence there; Counted or Indexed alone do not,
;; and a type with neither a Seqable nor a CharSequence is an
;; IllegalArgumentException.
(register-seq-arm! (lambda (x) (and (jrec? x) (not (jrec-record? x)) (jrec-type-isa? x "clojure.lang.Seqable")))
  (lambda (x) (abstract-method-throw x "seq")))
(register-seq-arm! own-charseq? own-charseq->seq)
(register-seq-arm! (lambda (x) (and (jrec-record? x) (not (jrec-plain? x))))
  (lambda (x) (list->cseq (jrec-entry-list x))))
;; A deftype or reify that IS a seq (clojure.lang.ISeq) stays itself when seqed
;; or walked, as on the JVM: RT.seq calls Seqable.seq() once and returns the
;; ISeq answer as it is, and first/rest/next dispatch to the type's own first/
;; more/next methods. A type whose seq method answers a fresh equivalent seq
;; object (a view of itself) therefore terminates after one seq call, and
;; (identical? s (seq s)) / (class (rest s)) hold for the type. The helpers
;; below are shared with seq.ss (seq-first/seq-more/seq-step, jolt-first/rest/
;; next). Its methods are read by name: an ISeq's class has one of each.
(define (self-iseq-method x name)
  (cond ((jrec? x) (jrec-method-arity x name 1))
        ((jreify? x) (reify-method-ref x name))
        (else #f)))
(define (self-iseq? x)
  (cond ((jrec? x)
         (and (not (jrec-record? x))
              (jrec-type-isa? x "clojure.lang.ISeq")
              #t))
        ((jreify? x)
         (reify-isa? x "clojure.lang.ISeq"))
        (else #f)))
;; A deftype, record or reify that is clojure.lang.Sequential: what nth and a
;; destructure walk by its seq, and sequential?'s answer for one.
(define (self-sequential? x)
  (cond ((jrec? x) (and (jrec-type-isa? x "clojure.lang.Sequential") #t))
        ((jreify? x)
         (and (reify-isa? x "clojure.lang.Sequential")
              #t))
        (else #f)))
;; One that is a java.util.RandomAccess, which nth asks ahead of Map.Entry and
;; Sequential: a lazy seq, or anything else that cannot be, pays no instance walk.
(define (self-random-access? x)
  (and (or (jrec? x) (jreify? x)) (rd-instance-of? "java.util.RandomAccess" x)))
;; The method NAME of a reify or proxy that is an IFACE (a persistent collection
;; interface), for the core fn that calls it on one: conj asks cons, assoc assoc,
;; and so on. #f for anything that is no IFACE, which the caller refuses. One
;; that is an IFACE and does not write NAME answers what an abstract class it
;; extends supplies, else a fn raising the JVM's error for the missing method.
;; Asked last, after every native kind and registered arm.
(define (reify-coll-method x iface name)
  (and (jreify? x)
       (reify-isa? x iface)
       (or (reify-method-ref x name)
           (and abstract-class-method-hook (abstract-class-method-hook x name))
           (lambda (self . _)
             (if (jreify-proxy? self)
                 (throw-jvm 'UnsupportedOperationException name)
                 (abstract-method-throw self name))))))
;; The same of a deftype or a reify, by NAME at NARGS arguments, the receiver counted.
(define (own-iface-method x iface name nargs)
  (if (jrec? x)
      (and (jrec-type-isa? x iface)
           (or (jrec-method-arity x name nargs) (lambda (self . _) (abstract-method-throw self name))))
      (reify-coll-method x iface name)))
;; What RT.contains calls on a reify, in its order.
(define (reify-contains-method x)
  (and (jreify? x)
       (or (reify-coll-method x "clojure.lang.Associative" "containsKey")
           (reify-coll-method x "clojure.lang.IPersistentSet" "contains")
           (reify-coll-method x "java.util.Map" "containsKey")
           (reify-coll-method x "java.util.Set" "contains")
           (reify-coll-method x "clojure.lang.ITransientSet" "contains")
           (reify-coll-method x "clojure.lang.ITransientAssociative2" "containsKey"))))
(define (self-iseq-first x)
  (let ((m (self-iseq-method x "first")))
    (if m (jolt-invoke m x) (abstract-method-throw x "first"))))
;; more()/next(): prefer the type's own method, synthesize an empty rest / nil
;; from the other when only one is declared. An answer that is itself an ISeq
;; stays as it is (its class is observable); nil/() normalize for next.
(define (self-iseq-rest x)
  (cond ((self-iseq-method x "more") => (lambda (m) (jolt-invoke m x)))
        ((self-iseq-method x "next")
         => (lambda (m) (let ((n (jolt-invoke m x))) (if (jolt-nil? n) jolt-empty-list n))))
        (else (abstract-method-throw x "more"))))
(define (self-iseq-next x)
  (cond ((self-iseq-method x "next")
         => (lambda (m)
              (let ((n (jolt-invoke m x)))
                (cond ((or (jolt-nil? n) (empty-list-t? n)) jolt-nil)
                      ((or (self-iseq? n) (cseq? n)) n)
                      (else (jolt-seq n))))))
        ;; next() synthesized from more() is (seq (more)): an empty ISeq answer
        ;; must still end the walk, so it is asked for its seq, once.
        ((self-iseq-method x "more") => (lambda (m) (jolt-seq (jolt-invoke m x))))
        (else (abstract-method-throw x "next"))))
;; Convert to a cseq walk for operations that need a canonical cell (count,
;; reduce over a type without its own reduce, etc). A reify's methods are
;; closures of the instance, so each cell of a reify seq reads its own.
(define (jrec-iseq->cseq x)
  (define (step s first-m next-m more-m)
    (jolt-make-lazy-seq
      (lambda ()
        (let ((tail (cond (next-m (jolt-invoke next-m s))
                          (more-m (let ((r (jolt-invoke more-m s)))
                                    (if (jolt-nil? (jolt-seq r)) jolt-nil r)))
                          (else jolt-nil))))
          (jolt-cons (jolt-invoke first-m s)
                     (cond ((jolt-nil? tail) jolt-nil)
                           ((and (jrec? tail) (jrec? s) (eq? (jrec-tag tail) (jrec-tag s)))
                            (step tail first-m next-m more-m))
                           ;; walked here, not through jolt-seq: that would force
                           ;; the tail's first cell, and its tail's, eagerly
                           ((and (jreify? tail) (self-iseq-method tail "first") (jolt-seq? tail))
                            (step tail (self-iseq-method tail "first")
                                  (self-iseq-method tail "next") (self-iseq-method tail "more")))
                           (else (jolt-seq tail))))))))
  (let ((first-m (self-iseq-method x "first")))
    (if first-m
        (jolt-seq (step x first-m (self-iseq-method x "next") (self-iseq-method x "more")))
        (abstract-method-throw x "first"))))
;; RT.seqFrom: one seq() call, then its answer as-is when it is already an
;; ISeq (a fresh view included); nil stays nil; any other seqable is coerced as
;; before. Asking jolt-seq on the answer here was the re-entry that hung #2385.
(define (self-seq-arm x)
  (let ((r (if (jrec? x)
               (jolt-site-kept ((jrec-seq-method x) x))
               (jolt-invoke (self-iseq-method x "seq") x))))
    (cond ((jolt-nil? r) jolt-nil)
          ((self-iseq? r) r)
          (else (jolt-seq r)))))
;; This also serves empty? on a deftype. Its fallback already tests
;; (nil? (seq coll)), so there is no need to look up cons or first here.
(define (jrec-seq-method x) (and (jrec? x) (methods-seq (jrec-methods x))))

(register-conj-arm! (lambda (coll) (jrec-cl coll "cons"))
  (lambda (coll x) (jolt-invoke (jrec-cl coll "cons") coll x)))
;; A defrecord (no IPersistentCollection.cons of its own) conjs a [k v] pair or
;; map. Guarded to skip a deftype that declares its own cons — that method wins
;; (registered above but checked after this newer arm), so the guard preserves the
;; deftype's collection semantics (flatland.ordered's OrderedSet conjs a scalar).
;; A deftype with neither is no collection: conj throws, as on the JVM.
(register-conj-arm! (lambda (coll) (and (jrec-record? coll) (not (jrec-plain? coll)) (not (jrec-cl coll "cons"))))
  jrec-plain-conj)
;; peek/pop on a deftype implementing IPersistentStack (data.priority-map, which
;; core.cache's LRU/LU caches lean on) dispatch to its methods.
(define %r-jolt-peek jolt-peek)
(set! jolt-peek (lambda (coll)
  (cond ((and (jrec? coll) (methods-peek (jrec-methods coll)))
         => (lambda (m) (m coll)))
        (else (%r-jolt-peek coll)))))
(define %r-jolt-pop jolt-pop)
(set! jolt-pop (lambda (coll)
  (cond ((and (jrec? coll) (methods-pop (jrec-methods coll)))
         => (lambda (m) (m coll)))
        (else (%r-jolt-pop coll)))))
;; A record that is an enum constant (java/enums.ss register-enum!) prints as
;; the JVM prints an enum constant, through the #object fallback; the enum model
;; installs the test, which answers #f until a record constant is declared.
(define jrec-enum-constant? (lambda (x) #f))
(define (set-jrec-enum-constant-test! f) (set! jrec-enum-constant? f))
(let ((pred (lambda (x) (and (jrec? x) (not (jrec-enum-constant? x))))))
  (register-pr-str-arm! pred (lambda (x) (jrec-pr x #f)))
  (register-pr-readable-arm! pred (lambda (x) (jrec-pr x #t))))

;; only a defrecord is a map (Clojure: a record IS an associative map); a bare
;; deftype is not. coll? additionally covers a deftype implementing a collection
;; interface. predicates.ss vars hold a snapshot, so re-def-var! after extending.
(register-map-pred-arm! jrec-maplike?)
(def-var! "clojure.core" "map?" jolt-map?)
(def-var! "clojure.core" "coll?" (lambda (x) (or (jrec-collection? x) (jolt-coll-pred? x))))
