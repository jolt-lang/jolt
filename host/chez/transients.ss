;; transients — mutable backing per collection kind, snapshotted to the immutable
;; collection on persistent!. conj!/assoc!/dissoc!/disj!/pop! mutate in place
;; (amortized O(1)); persistent! converts back to a pvec / pmap / pset once.
;;
;;   vec : the SOURCE pvec as a shared, untouched base (in `ord`) + a growable
;;         Scheme vector of the elements conj!ed past it + the total count `n`.
;;         Creating the transient is O(1) like the JVM's TransientVector, so
;;         (into big-v small-xs) costs the xs, not the whole of big-v; conj! is
;;         O(1) amortized and persistent! appends the buffer onto the base a
;;         32-chunk at a time. assoc!/pop! inside the base are O(log32 n)
;;         persistent ops on it. A source that fits in one tail chunk is
;;         copied into the buffer outright (base #f).
;;   map : an EDITABLE HAMT (collections.ss enode) sharing the source map's root
;;         — short updates to a populated trie copy persistent paths. Longer
;;         runs claim nodes and mutate them in place. An
;;         array-mode map rides a k/v slot buffer instead; see below.
;;   set : the same editable HAMT, each element stored as both key and value, so
;;         a lookup answers with the stored element (which carries the metadata)
;;         and not the equal key it was probed with — the JVM's
;;         ITransientMap-of-val->val.
;;
;; Those three are what is IEditableCollection on the JVM, with a deftype that
;; declares it; anything else (a list, a seq, a record, a sorted collection) is
;; refused as there.
;;
;; get/count/contains?/nth see THROUGH a transient (frequencies/group-by read a
;; transient map; a transient is callable). vector? on a transient is false (it's
;; this record, not a pvec), which group-by relies on. Loaded after collections.ss
;; (persistent ops + key-hash) and converters.ss.

;; A transient MAP has two modes, and `buf` says which: a HAMT root (an enode
;; or a compact hnode) means HASH mode; anything else is the k/v slot buffer
;; of ARRAY mode, copied from the source with spare capacity. (The
;; test is on the node types, never vector?: a target may represent records
;; as vectors.) In both `n` is the entry count (array mode uses slots 0 .. 2n-1). A
;; transient SET is always hash mode, like PersistentHashSet. For a vector `n`
;; is the element count and `ord` the base pvec (or #f). A hash transient uses
;; `ord` for the remaining compact edits, or #f for editable nodes.
;; `active` is #f after persistent!, #t for a live transient, or the stable-set
;; marker for a live set whose members have callback-free hashing and equality.
;;
;; Array mode promotes to hash mode when a new key would grow the map past its
;; CAPACITY — TransientArrayMap's rule: max(8 entries, the source map's size),
;; fixed at creation and consulted regardless of the key's type (the keyword
;; extension is the persistent assoc path only, so (into {} kw-pairs) gives a
;; hash map at 9 entries like the JVM). Promotion is ONE-WAY, like
;; TransientArrayMap -> TransientHashMap. Deciding lazily at persistent! from
;; the final count instead let a transient that grew past the limit and shrank
;; back come down an array map, where the JVM gives a hash map.
;; The jolt-transient record (jolt-transient-v3) is defined in values.ss so
;; jolt-transient? is open-coded in collections.ss and seq.ss.

(define tvec-min-cap 8)
;; A few compact copies avoid expanding and freezing a 32-slot spine for short
;; updates. Bound their cost on long runs. Builds from empty start editable.
(define thash-compact-edits 8)
(define (thash-new kind root n active)
  (make-jolt-transient kind root n active (and (fx>? n 0) thash-compact-edits)))

(define (jolt-transient-new coll)
  (cond
    ((and (pvec? coll) (not (jolt-map-entry? coll)))
     (let ((cnt (pvec-cnt coll)))
       (if (fx<=? cnt pv-width)
           (let ((buf (make-vector (fxmax tvec-min-cap cnt) jolt-nil)))
             (unless (fx=? cnt 0)
               (sa-vector-copy-range! buf 0 (pvec-v coll) 0 cnt))
             (make-jolt-transient 'vec buf cnt #t #f))
           (make-jolt-transient 'vec (make-vector tvec-min-cap jolt-nil) cnt #t coll))))
    ((pmap? coll)
     ;; The source's mode rides along. An array-mode map's slots are copied
     ;; into a buffer of max(16, its own length) slots and it comes back an
     ;; array map; a hash-mode map hands its ROOT straight over — nothing is
     ;; copied until the first edit.
     (let ((root (pmap-root coll)))
       (if (hnode? root)
           (thash-new 'map root (pmap-cnt coll) #t)
           (let* ((len (vector-length root))
                  (buf (make-vector (fxmax (fx* 2 array-map-limit) len) #f)))
             (sa-vector-copy-range! buf 0 root 0 len)
             (make-jolt-transient 'map buf (pmap-cnt coll) #t #f)))))
    ;; A set stores each element as both key and value, so a lookup answers with
    ;; the element the set HOLDS rather than the equal key it was probed with
    ;; (JVM TransientHashSet is likewise an ITransientMap of val->val), and
    ;; conj! of an equal element keeps the stored key while overwriting the
    ;; value — which is what enode-assoc!'s leaf replace does.
    ((pset? coll)
     (let ((m (pset-m coll)))
       (thash-new 'set (pmap-root m) (pmap-cnt m)
         (if (stable-set-map? m) stable-set-marker #t))))
    ;; a deftype/reify implementing clojure.lang.IEditableCollection.asTransient
    ;; (flatland's OrderedMap/OrderedSet) returns its OWN transient type, which
    ;; drives its declared ITransient* methods.
    ((user-trans-method coll "clojure.lang.IEditableCollection" "asTransient")
     => (lambda (m) (jolt-invoke m coll)))
    (else
     (jolt-cast-throw coll "clojure.lang.IEditableCollection"
                      (jolt-null-invoke "clojure.lang.IEditableCollection.asTransient()" "coll")))))

(define-syntax thash-count-add!
  (syntax-rules ()
    ((_ t delta) (jolt-transient-n-set! t (fx+ (jolt-transient-n t) delta)))))

;; A user equality/hash method may edit this transient. Rebase on its current
;; root in that case, retaining callback results keyed by stored-key identity.
;; A collision bucket can compare several keys before one of them reenters.
(define (thash-edit-compact! t root h k v put?)
  (let ((compared '()) (hashed '()))
    (let retry ((root root) (old-comparisons '()) (old-hashes '()))
      (define (same? stored probe)
        (let ((hit (assq stored old-comparisons)))
          (if hit (cdr hit)
              (let ((answer (jolt=2 stored probe)))
                (set! compared (cons (cons stored answer) compared))
                answer))))
      (define (stored-hash stored)
        (let ((hit (assq stored old-hashes)))
          (if hit (cdr hit)
              (let ((answer (key-hash stored)))
                (set! hashed (cons (cons stored answer) hashed))
                answer))))
      (let* ((changed (box #f))
             (next (if put? (node-assoc-by root 0 h k v changed same? stored-hash)
                       (node-dissoc-by root 0 h k changed same? alist-remove-swap)))
             (current (jolt-transient-buf t)))
        (if (eq? root current)
            (let ((left (jolt-transient-ord t)))
              (jolt-transient-buf-set! t next)
              (jolt-transient-ord-set! t (and left (fx>? left 1) (fx- left 1)))
              (when (unbox changed) (thash-count-add! t (if put? 1 -1))))
            ;; Nested writes may have exhausted the compact budget. Snapshot
            ;; that edited spine so a further callback also changes the root.
            (let ((latest (enode-freeze current)))
              (jolt-transient-buf-set! t latest)
              (retry latest compared hashed)))))))

(define (thash-put! t k v)
  (let* ((h (key-hash k)) (root (jolt-transient-buf t)))
    (cond
      ((enode? root)
       (when (enode-assoc! root 0 h k v) (thash-count-add! t 1)))
      ((jolt-transient-ord t) (thash-edit-compact! t root h k v #t))
      ;; First write to an empty hash transient: build a 1-entry hnode directly
      ;; so 1-element sets/maps never allocate a 32-slot enode or run enode-freeze.
      ;; A subsequent write promotes the 1-entry hnode to an editable enode.
      ((eq? root empty-hnode)
       (jolt-transient-buf-set! t (make-hnode (hamt-sll 1 (hamt-chunk h 0)) 0 (vector k v)))
       (jolt-transient-n-set! t 1))
      (else
       (let ((editable (hnode->enode root)))
         (jolt-transient-buf-set! t editable)
         (when (enode-assoc! editable 0 h k v) (thash-count-add! t 1)))))))

(define (tset-put! t x)
  ;; Drop proof before hashing an unknown key, whose callback can reenter t.
  ;; An unproved transient stays unproved, even if that write is a no-op.
  (when (and (eq? (jolt-transient-active t) stable-set-marker) (not (stable-hamt-key? x)))
    (jolt-transient-active-set! t #t))
  (thash-put! t x x))

(define (thash-del! t k)
  (let* ((h (key-hash k)) (root (jolt-transient-buf t)))
    (if (jolt-transient-ord t)
        (thash-edit-compact! t root h k #f #f)
        (let ((editable (enode-claim root)) (removed (box #f)))
          (jolt-transient-buf-set! t editable)
          (enode-dissoc! editable 0 h k removed)
          (when (unbox removed) (thash-count-add! t -1))))))
(define (thash-get t k d) (enode-get (jolt-transient-buf t) 0 (key-hash k) k d))

;; --- array mode, and the one-way promotion out of it -------------------------
(define (tmap-array? t)
  (let ((b (jolt-transient-buf t))) (not (or (enode? b) (hnode? b)))))
(define (jolt-transient-array-map? t)
  (case (jolt-transient-kind t)
    ((map) (tmap-array? t))
    ((fun) (let ((c (fun-coll! t))) (and (pmap? c) (pmap-array? c))))
    (else #f)))
;; the used slots of an array-mode buffer -> an editable root; `n` stays the
;; entry count, the keys are distinct already
(define (tmap-promote! t)
  (let ((buf (jolt-transient-buf t)) (len (fx* 2 (jolt-transient-n t)))
        (root (enode-empty)))
    (let loop ((i 0))
      (when (fx<? i len)
        (let ((k (vector-ref buf i)))
          (enode-assoc! root 0 (key-hash k) k (vector-ref buf (fx+ i 1))))
        (loop (fx+ i 2))))
    (jolt-transient-buf-set! t root)))

;; map put/delete: hash mode goes straight to the HAMT; array mode writes the
;; slot buffer in place — a held key takes the new value, a new key appends
;; while the buffer has room, and one that does not fit promotes first.
(define (tmap-put! t k v)
  (let ((buf (jolt-transient-buf t)))
    (if (or (enode? buf) (hnode? buf))
        (thash-put! t k v)
        (let* ((n (jolt-transient-n t)) (len (sa-ufxsll n 1))
               (i (amap-index buf len k)))
          (cond
            ((fx>=? i 0) (sa-uvector-set! buf (sa-ufx+ i 1) v))
            ((fx<? len (vector-length buf))
             (sa-uvector-set! buf len k) (sa-uvector-set! buf (sa-ufx+ len 1) v)
             (jolt-transient-n-set! t (sa-ufx+ n 1)))
            (else (tmap-promote! t) (thash-put! t k v)))))))

;; The compiler's confined builder starts with an empty array map. Its owner
;; supplies an upper bound on the final count and relinquishes it at freeze.
;; The buffer has room through the *persistent* keyword threshold, but the
;; type of each new key still determines when promotion happens.
(define (pmap-builder-new max-count)
  (make-jolt-transient 'map
    (make-vector (fx* 2 (fxmin max-count array-map-limit-kw)) #f) 0 #t #f))
(define (pmap-builder-put! t k v)
  (if (tmap-array? t)
      (let* ((buf (jolt-transient-buf t)) (n (jolt-transient-n t)) (len (fx* 2 n))
             (i (amap-index buf len k)))
        (cond
          ((fx>=? i 0) (vector-set! buf (fx+ i 1) v))
          ((pmap-array-keep? n k)
           (vector-set! buf len k)
           (vector-set! buf (fx+ len 1) v)
           (jolt-transient-n-set! t (fx+ n 1)))
          (else (tmap-promote! t) (thash-put! t k v))))
      (thash-put! t k v)))
;; TransientArrayMap.doWithout moves the LAST entry into the removed slot (array
;; compaction), so removal is order-visible.
(define (tmap-del! t k)
  (if (tmap-array? t)
      (let* ((buf (jolt-transient-buf t)) (n (jolt-transient-n t))
             (i (amap-index buf (fx* 2 n) k)))
        (when (fx>=? i 0)
          (let ((last (fx* 2 (fx- n 1))))
            (vector-set! buf i (vector-ref buf last))
            (vector-set! buf (fx+ i 1) (vector-ref buf (fx+ last 1)))
            (vector-set! buf last #f)
            (vector-set! buf (fx+ last 1) #f)
            (jolt-transient-n-set! t (fx- n 1)))))
      (thash-del! t k)))

;; What each op casts its receiver to, and the method a nil one is asked for.
(define trans-op-ifaces
  '(("persistent!" "clojure.lang.ITransientCollection" "persistent()" "coll")
    ("conj!" "clojure.lang.ITransientCollection" "conj(Object)" "coll")
    ("assoc!" "clojure.lang.ITransientAssociative" "assoc(Object, Object)" "coll")
    ("dissoc!" "clojure.lang.ITransientMap" "without(Object)" "map")
    ("disj!" "clojure.lang.ITransientSet" "disjoin(Object)" "set")
    ("pop!" "clojure.lang.ITransientVector" "pop()" "coll")))
(define (jolt-trans-cast-throw t who)
  (let ((e (assoc who trans-op-ifaces)))
    (jolt-cast-throw t (cadr e)
                     (jolt-null-invoke (string-append (cadr e) "." (caddr e)) (cadddr e)))))
(define (jolt-trans-check t who)
  (unless (jolt-transient? t) (jolt-trans-cast-throw t who))
  (unless (jolt-transient-active t)
    (jolt-throw (jolt-host-throwable "java.lang.IllegalAccessError"
                  (string-append who ": transient used after persistent!")))))

;; --- persistent! : snapshot back to the immutable collection -----------------
;; A deftype or reify implementing the clojure.lang.ITransient* interfaces (flatland's
;; TransientOrderedMap/Set) is no jolt-transient: a transient op takes it when it
;; declares IFACE, the interface the op casts to on the JVM, and runs its method NAME.
;; A persistent collection type has methods of the same names (assoc, without, pop) and
;; is refused. jrec?, jreify? and what follows them are forward refs bound by call time.
(define (user-trans-method t iface name)
  (cond ((jrec? t) (and (jrec-type-isa? t iface) (jrec-method t name)))
        ((jreify? t) (and (reify-isa? t iface) (reify-method-ref t name)))
        (else #f)))

(define (jolt-persistent! t)
  (cond
    ;; a fun transient (seq.ss) is never closed: a resumed fold can finish again
    ((and (jolt-transient? t) (eq? (jolt-transient-kind t) 'fun))
     (if (fun-pending? t) (fun-pending-value t) (jolt-transient-buf t)))
    ((jolt-transient? t)
     (let ((active (jolt-transient-active t)))
       (unless active
         (jolt-throw (jolt-host-throwable "java.lang.IllegalAccessError"
                       "persistent!: transient used after persistent!")))
       (jolt-transient-active-set! t #f)
       (case (jolt-transient-kind t)
         ((vec)
          (let ((buf (jolt-transient-buf t)) (cnt (jolt-transient-n t)) (base (jolt-transient-ord t)))
            (cond
              ;; based: the buffered tail goes onto the shared trie; the result is a
              ;; plain vector without the source's metadata or kind (the JVM's
              ;; persistent() builds a fresh PersistentVector, meta null)
              (base
               (pvec-append-plain base buf (fx- cnt (pvec-cnt base))))
              ;; exact fit: hand off the buffer (no other reference exists, and the
              ;; transient is now inactive so it can't mutate it). Else trim to size —
              ;; a pvec's backing length must equal its count.
              ((fx=? cnt (vector-length buf)) (make-pvec buf))
              (else (make-pvec (vec-copy-range buf 0 cnt))))))
         ((map)
          (let ((buf (jolt-transient-buf t)) (n (jolt-transient-n t)))
            (cond
              ((enode? buf) (make-pmap (enode-freeze buf) n))
              ((hnode? buf) (make-pmap buf n))
              ;; still in array mode, so an array map is what it is — no threshold
              ;; check here any more: promotion already happened at write time.
              ;; Exact fit hands the buffer off (the transient is inactive now);
              ;; else the used slots are trimmed into the map's own vector.
              (else
               (make-pmap (if (fx=? (sa-ufxsll n 1) (vector-length buf)) buf (vec-copy-range buf 0 (sa-ufxsll n 1))) n)))))
         ;; The element/lookup-value split survives because the tree already holds it:
         ;; conj! of an element equal to one present keeps the stored key and
         ;; overwrites the value, so seq yields the first element and get the second.
         ((set)
          (let ((buf (jolt-transient-buf t)))
            (make-proved-pset (make-pmap (if (enode? buf) (enode-freeze buf) buf) (jolt-transient-n t))
                              (eq? active stable-set-marker)))))))
    ((user-trans-method t "clojure.lang.ITransientCollection" "persistent") => (lambda (m) (jolt-invoke m t)))
    (else (jolt-trans-check t "persistent!"))))

;; --- in-place mutation -------------------------------------------------------
;; A transient vector's index space: [0, off) is the base pvec, [off, n) the
;; buffer from slot 0.
(define (tvec-off t) (let ((base (jolt-transient-ord t))) (if base (pvec-cnt base) 0)))
(define (tvec-ref t i)                   ; i already in bounds
  (let ((off (tvec-off t)))
    (if (fx<? i off)
        (pvec-nth-in-range (jolt-transient-ord t) i)
        (vector-ref (jolt-transient-buf t) (fx- i off)))))
(define (tvec-ensure! t need)            ; grow capacity to >= need by doubling
  (let ((buf (jolt-transient-buf t)))
    (when (fx>? need (vector-length buf))
      (let* ((ncap (let grow ((c (fxmax tvec-min-cap (vector-length buf)))) (if (fx>=? c need) c (grow (fx* 2 c)))))
             (nbuf (make-vector ncap jolt-nil)))
        (sa-vector-copy-range! nbuf 0 buf 0 (fx- (jolt-transient-n t) (tvec-off t)))
        (jolt-transient-buf-set! t nbuf)))))
(define (tvec-conj1! t x)
  (let* ((cnt (jolt-transient-n t))
         (base (jolt-transient-ord t))
         (idx (if base (sa-ufx- cnt (pvec-cnt base)) cnt))
         (buf (jolt-transient-buf t)))
    (if (sa-ufx<? idx (vector-length buf))
        (begin
          (sa-uvector-set! buf idx x)
          (jolt-transient-n-set! t (sa-ufx+ cnt 1)))
        (begin
          (tvec-ensure! t (fx+ idx 1))
          (vector-set! (jolt-transient-buf t) idx x)
          (jolt-transient-n-set! t (fx+ cnt 1))))))

;; (reduce conj! t v) appends every element of a persistent vector. Keep the
;; shared base in place and reserve space once after the already buffered tail.
(define (tvec-append-pvec! t v)
  (let* ((cnt (jolt-transient-n t)) (used (fx- cnt (tvec-off t))) (n (pvec-cnt v)))
    (tvec-ensure! t (fx+ used n))
    (pvec-copy-into! (jolt-transient-buf t) used v)
    (jolt-transient-n-set! t (fx+ cnt n))
    t))

(define (tvec-assoc1! t i x)
  (let ((i (pvec-key-index! i)) (cnt (jolt-transient-n t)) (off (tvec-off t)))
    (cond ((and (fixnum? i) (fx>=? i 0) (fx<? i off))
           (jolt-transient-ord-set! t (pvec-assoc (jolt-transient-ord t) i x)))
          ((and (fixnum? i) (fx>=? i off) (fx<? i cnt)) (vector-set! (jolt-transient-buf t) (fx- i off) x))
          ((and (fixnum? i) (fx=? i cnt)) (tvec-conj1! t x))
          (else (throw-jvm (quote IndexOutOfBoundsException) jolt-nil)))))
(define (tvec-pop1! t)
  (let ((cnt (jolt-transient-n t)))
    (cond ((fx=? cnt 0) (throw-jvm (quote IllegalStateException) "Can't pop empty vector"))
          ;; nothing buffered: the last element is the base's
          ((fx=? cnt (tvec-off t)) (jolt-transient-ord-set! t (pvec-pop (jolt-transient-ord t))))
          (else (vector-set! (jolt-transient-buf t) (fx- (fx- cnt (tvec-off t)) 1) jolt-nil)))
    (jolt-transient-n-set! t (fx- cnt 1))))
;; p with buf[0, k) appended: top the tail up to a full chunk in one copy, and
;; let pvec-conj push it into the trie (one path copy per 32 elements) — never
;; the per-element tail copy a conj loop would pay.
(define (pvec-append-flat p buf k)
  (let loop ((p p) (i 0))
    (if (fx=? i k)
        p
        (let* ((tail (pvec-tail p)) (tl (vector-length tail)))
          (if (fx<? tl pv-width)
              (let* ((m (fxmin (fx- pv-width tl) (fx- k i))) (nt (make-vector (fx+ tl m))))
                (sa-vector-copy-range! nt 0 tail 0 tl)
                (sa-vector-copy-range! nt tl buf i (fx+ i m))
                (loop (mk-pvec (fx+ (pvec-cnt p) m) (pvec-shift p) (pvec-root p) nt (pv-derived-ent p))
                      (fx+ i m)))
              (loop (pvec-conj p (vector-ref buf i)) (fx+ i 1)))))))
;; ...as a plain vector, without P's kind or metadata
(define (pvec-append-plain p buf k)
  (let ((p (pvec-append-flat p buf k)))
    (%mk-pvec (pvec-cnt p) (pvec-shift p) (pvec-root p) (pvec-tail p) #f 0 jolt-nil)))
;; conj! onto a transient map: a [k v] pair (vector/map-entry), a whole map, or
;; anything that seqs into entries.
(define (tmap-conj-entry! t x)
  (cond
    ((jolt-nil? x) #t)
    ;; a vector is one entry, so it must be a pair — the persistent conj's rule
    ((pvec? x)
     (unless (fx=? 2 (pvec-count x))
       (throw-jvm 'IllegalArgumentException "Vector arg to map conj must be a pair"))
     (let ((tail (pvec-tail x)))
       (if (fx=? 2 (vector-length tail))
           (tmap-put! t (vector-ref tail 0) (vector-ref tail 1))
           (tmap-put! t (pvec-nth-in-range x 0) (pvec-nth-in-range x 1)))))
    ((pmap? x) (pmap-fold-fwd x (lambda (k v acc) (tmap-put! t k v) acc) 0))
    ((jolt-host-entry x) => (lambda (kv) (tmap-put! t (car kv) (cdr kv))))
    ;; anything else seqs into entries, as ATransientMap.conj walks RT.seq
    (else (fold-map-entries x (lambda (k v acc) (tmap-put! t k v) acc) 0))))

(define-syntax define-pvec-inserter
  (syntax-rules ()
    ((_ (name t v x) insert!)
     (define (name t v)
       (let ((n (pvec-cnt v)))
         (let outer ((i 0))
           (if (fx=? i n) t
               (let-values (((leaf off) (pv-leaf-for v i)))
                 (let* ((run (fxmin (fx- n i) (fx- (vector-length leaf) off)))
                        (end (fx+ off run)))
                   (let inner ((j off))
                     (if (fx=? j end)
                         (outer (fx+ i run))
                         (let ((x (vector-ref leaf j)))
                           ;; User hash/equality code can retire t during a write.
                           (jolt-site-kept (begin (jolt-trans-check t "conj!") insert!))
                           (inner (fx+ j 1))))))))))))))

(define-pvec-inserter (tmap-conj-pvec! t v x) (tmap-conj-entry! t x))
(define-pvec-inserter (tset-conj-pvec! t v x) (tset-put! t x))

(define (transient-pvec-inserter t)
  (and (jolt-transient? t) (jolt-transient-active t)
       (case (jolt-transient-kind t)
         ((vec) tvec-append-pvec!)
         ((map) tmap-conj-pvec!)
         ((set) tset-conj-pvec!)
         (else #f))))

;; (conj!) -> fresh transient vector; (conj! coll) -> the 1-arity transducer-
;; completion identity (JVM: no transient check). (conj! t x ...) mutates t.
;;
;; The two-argument call is every transient build's hot call — (reduce conj!
;; (transient []) coll), into, and the core fns written that way — and a single
;; `. args` signature charged each of them a rest list before doing anything
;; (32 of the 85 bytes a 26k-element build allocated per element). It is a fixed
;; clause now, with the one-element body the variadic clause folds over.
(define (jolt-conj-one! t x)
  (cond
    ((jolt-transient? t)
     (unless (jolt-transient-active t)
       (jolt-throw (jolt-host-throwable "java.lang.IllegalAccessError"
                     "conj!: transient used after persistent!")))
     (case (jolt-transient-kind t)
       ((vec) (tvec-conj1! t x) t)
       ((set) (tset-put! t x) t)
       ((map) (tmap-conj-entry! t x) t)
       ((fun) (fun-conj t x))))
    ((user-trans-method t "clojure.lang.ITransientCollection" "conj") => (lambda (m) (jolt-invoke m t x)))
    (else (jolt-trans-check t "conj!") t)))
(define jolt-conj!
  (case-lambda
    (() (jolt-transient-new (jolt-vector)))
    ((t) t)
    ((t x) (jolt-conj-one! t x))
    ((t . xs) (fold-left jolt-conj-one! t xs))))

;; assoc! is variadic. JVM: a complete first key/val pair present (>=3 kvs) with a
;; trailing lone key fills nil; a lone key alone (1 kv) is a wrong-arity throw.
;; Fast fixed clauses for 3-arg (assoc! t k v) and 5-arg (assoc! t k1 v1 k2 v2)
;; avoid rest-list allocation and length/assoc-pad checks on the hot path.
(define (assoc-pad kvs) (if (and (>= (length kvs) 3) (odd? (length kvs))) (append kvs (list jolt-nil)) kvs))
(define (jolt-assoc-one! t k v)
  (cond
    ((jolt-transient? t)
     (unless (jolt-transient-active t)
       (jolt-throw (jolt-host-throwable "java.lang.IllegalAccessError"
                     "assoc!: transient used after persistent!")))
     (case (jolt-transient-kind t)
       ((map) (tmap-put! t k v) t)
       ((vec) (tvec-assoc1! t k v) t)
       ((fun) (fun-shape-check t "assoc!" 'map 'vec) (make-fun-transient (jolt-assoc (fun-coll! t) k v)))
       (else (jolt-trans-cast-throw t "assoc!"))))
    ((user-trans-method t "clojure.lang.ITransientAssociative" "assoc") => (lambda (m) (jolt-invoke m t k v)))
    (else (jolt-trans-check t "assoc!") t)))
(define jolt-assoc!
  (case-lambda
    ((t)
     (throw-jvm (quote ArityException) "Wrong number of args (1) passed to: clojure.core/assoc!"))
    ((t k v) (jolt-assoc-one! t k v))
    ((t k1 v1 k2 v2) (jolt-assoc-one! (jolt-assoc-one! t k1 v1) k2 v2))
    ((t . kvs0)
     (cond
       ((user-trans-method t "clojure.lang.ITransientAssociative" "assoc")
        (let ((kvs (assoc-pad kvs0)))
          (when (odd? (length kvs))
            (throw-jvm (quote IllegalArgumentException) "assoc!: no value supplied for key"))
          (let lp ((acc t) (xs kvs))
            (if (null? xs) acc (lp (jolt-assoc-one! acc (car xs) (cadr xs)) (cddr xs))))))
       (else
        (jolt-trans-check t "assoc!")
        (let ((kvs (assoc-pad kvs0)))
          (when (odd? (length kvs))
            (throw-jvm (quote ArityException)
                       (string-append "Wrong number of args (" (jvm-arity-count (fx+ 1 (length kvs0)))
                                      ") passed to: clojure.core/assoc!")))
          (case (jolt-transient-kind t)
            ((map) (let lp ((xs kvs)) (unless (null? xs) (tmap-put! t (car xs) (cadr xs)) (lp (cddr xs)))) t)
            ((vec) (let lp ((xs kvs)) (unless (null? xs) (tvec-assoc1! t (car xs) (cadr xs)) (lp (cddr xs)))) t)
            ((fun) (fun-shape-check t "assoc!" 'map 'vec) (make-fun-transient (apply jolt-assoc (fun-coll! t) kvs)))
            (else (jolt-trans-cast-throw t "assoc!")))))))))
;; A fun transient's op builds its coll, so one its shape has no such op for is
;; refused first, naming the transient's class as the JVM's cast does.
(define (fun-shape-check t who . shapes)
  (unless (memq (jolt-transient-shape t) shapes) (jolt-trans-cast-throw t who)))
(define (jolt-dissoc-one! t k)
  (cond
    ((jolt-transient? t)
     (jolt-trans-check t "dissoc!")
     (case (jolt-transient-kind t)
       ((map) (tmap-del! t k) t)
       ((fun) (fun-shape-check t "dissoc!" 'map) (make-fun-transient (jolt-dissoc (fun-coll! t) k)))
       (else (jolt-trans-cast-throw t "dissoc!"))))
    ((user-trans-method t "clojure.lang.ITransientMap" "without") => (lambda (m) (jolt-invoke m t k)))
    (else (jolt-trans-check t "dissoc!") t)))
(define (jolt-dissoc! t . ks)
  (cond
    ((null? ks)
     (throw-jvm (quote ArityException) "Wrong number of args (1) passed to: clojure.core/dissoc!"))
    ((user-trans-method t "clojure.lang.ITransientMap" "without")
     (fold-left jolt-dissoc-one! t ks))
    (else
  (jolt-trans-check t "dissoc!")
  (case (jolt-transient-kind t)
    ((map) (for-each (lambda (k) (tmap-del! t k)) ks) t)
    ((fun) (fun-shape-check t "dissoc!" 'map) (make-fun-transient (apply jolt-dissoc (fun-coll! t) ks)))
    (else (jolt-trans-cast-throw t "dissoc!"))))))
(define (jolt-disj-one! t x)
  (cond
    ((jolt-transient? t)
     (jolt-trans-check t "disj!")
     (case (jolt-transient-kind t)
       ((set) (thash-del! t x) t)
       ((fun) (fun-shape-check t "disj!" 'set) (make-fun-transient (jolt-disj (fun-coll! t) x)))
       (else (jolt-trans-cast-throw t "disj!"))))
    ((user-trans-method t "clojure.lang.ITransientSet" "disjoin") => (lambda (m) (jolt-invoke m t x)))
    (else (jolt-trans-check t "disj!") t)))
(define (jolt-disj! t . xs)
  (cond
    ((user-trans-method t "clojure.lang.ITransientSet" "disjoin")
     (fold-left jolt-disj-one! t xs))
    (else
  (jolt-trans-check t "disj!")
  (case (jolt-transient-kind t)
    ((set) (for-each (lambda (x) (thash-del! t x)) xs) t)
    ((fun) (fun-shape-check t "disj!" 'set) (make-fun-transient (apply jolt-disj (fun-coll! t) xs)))
    (else (jolt-trans-cast-throw t "disj!"))))))
(define (jolt-pop! t)
  (cond
    ((user-trans-method t "clojure.lang.ITransientVector" "pop") => (lambda (m) (jolt-invoke m t)))
    (else
  (jolt-trans-check t "pop!")
  (case (jolt-transient-kind t)
    ((vec) (tvec-pop1! t) t)
    ((fun) (fun-shape-check t "pop!" 'vec) (make-fun-transient (jolt-pop (fun-coll! t))))
    (else (jolt-trans-cast-throw t "pop!"))))))

;; persistent disj over sets (pset-disj already exists in collections.ss).
(define (jolt-disj s . xs)
  ;; (disj nil ...) is nil on the JVM (disj is otherwise set-only).
  (if (jolt-nil? s)
      jolt-nil
      (cond
        ((pset? s)
         (meta-carry s
           (let loop ((s s) (xs xs)) (if (null? xs) s (loop (pset-disj s (car xs)) (cdr xs))))))
        ;; a deftype implementing clojure.lang.IPersistentSet.disjoin (flatland's
        ;; OrderedSet) disjoins through its own method. jrec?/jrec-cl are forward
        ;; refs to records.ss (loaded after this file, bound by call time).
        ((and (jrec? s) (jrec-cl s "disjoin"))
         => (lambda (m) (meta-carry s (fold-left (lambda (acc x) (jolt-invoke m acc x)) s xs))))
        ;; ...and a reify of it; what its disjoin answers takes the next key
        ((null? xs) s)
        ((reify-coll-method s "clojure.lang.IPersistentSet" "disjoin")
         => (lambda (m) (fold-left (lambda (acc x) (jolt-disj acc x)) (jolt-invoke m s (car xs)) (cdr xs))))
        (else
         (iface-refuse s "clojure.lang.IPersistentSet" "disjoin")))))

;; --- see-through accessors ---------------------------------------------------
(define t-absent (list 'transient-absent))   ; unique missing-key sentinel
(define (tvec-in-bounds? t i) (and (fixnum? i) (fx>=? i 0) (fx<? i (jolt-transient-n t))))
(define (t-get t k d) (t-lookup t k d "get"))
(define (t-lookup t k d who)
  (jolt-trans-check t who)
  (case (jolt-transient-kind t)
    ((vec) (let ((i (vec-key-index k))) (if (and i (tvec-in-bounds? t i)) (tvec-ref t i) d)))
    ((map) (if (tmap-array? t)
               (let* ((buf (jolt-transient-buf t)) (i (amap-index buf (fx* 2 (jolt-transient-n t)) k)))
                 (if (fx<? i 0) d (vector-ref buf (fx+ i 1))))
               (thash-get t k d)))
    ;; the stored VALUE is the element the set holds, so this hands that back
    ;; rather than the equal key it was probed with
    ((set) (thash-get t k d))
    ((fun) (jolt-get (fun-coll! t) k d))))
(define (t-count t)
  (jolt-trans-check t "count")
  (if (eq? (jolt-transient-kind t) 'fun)
      (jolt-count (fun-coll! t))
      (jolt-transient-n t)))
(define (t-contains? t k)
  (jolt-trans-check t "contains?")
  (case (jolt-transient-kind t)
    ((vec) (let ((i (vec-key-index k))) (and i (tvec-in-bounds? t i))))
    ((map) (if (tmap-array? t)
               (fx>=? (amap-index (jolt-transient-buf t) (fx* 2 (jolt-transient-n t)) k) 0)
               (not (eq? t-absent (thash-get t k t-absent)))))
    ((set) (not (eq? t-absent (thash-get t k t-absent))))
    ((fun) (jolt-contains? (fun-coll! t) k))))

;; jolt-get handles jolt-transient? directly in collections.ss (jolt-get-dispatch)
;; and java/natives-array.ss, so no get-arm registration is needed here.
;; count/contains?/nth wrappers live in records-coll.ss (loaded later).

;; --- single-pass native frequencies ------------------------------------------
;; Counts occurrences of each distinct item in coll into a fresh transient map
;; (array mode up to array-map-limit entries, one-way promotion to editable HAMT)
;; with a single hash and HAMT descent per element, incrementing owned entry
;; pairs in place, and walking pvec leaves / chunked seqs directly.
(define (tmap-freq-inc! t k)
  (let ((buf (jolt-transient-buf t)))
    (if (enode? buf)
        (when (enode-inc! buf 0 (key-hash k) k) (thash-count-add! t 1))
        (let* ((n (jolt-transient-n t)) (len (fx* 2 n))
               (i (amap-index buf len k)))
          (cond
            ((fx>=? i 0)
             (let ((vslot (sa-ufx+ i 1)))
               (sa-uvector-set! buf vslot (freq-count-inc (sa-uvector-ref buf vslot)))))
            ((fx<? len (vector-length buf))
             (sa-uvector-set! buf len k)
             (sa-uvector-set! buf (sa-ufx+ len 1) 1)
             (jolt-transient-n-set! t (fx+ n 1)))
            (else
             (tmap-promote! t)
             (when (enode-inc! (jolt-transient-buf t) 0 (key-hash k) k)
               (thash-count-add! t 1))))))))

(define (freq-leaf! t leaf off end)
  (let ((buf (jolt-transient-buf t)))
    (if (enode? buf)
        (let inner ((j off) (added 0))
          (if (sa-ufx>=? j end)
              (unless (fx=? added 0) (thash-count-add! t added))
              (let ((k (sa-uvector-ref leaf j)))
                (if (enode-inc! buf 0 (key-hash k) k)
                    (inner (sa-ufx+ j 1) (sa-ufx+ added 1))
                    (inner (sa-ufx+ j 1) added)))))
        (let inner ((j off))
          (unless (sa-ufx>=? j end)
            (tmap-freq-inc! t (sa-uvector-ref leaf j))
            (let ((nbuf (jolt-transient-buf t)))
              (if (enode? nbuf)
                  (let hash-tail ((j2 (sa-ufx+ j 1)) (added 0))
                    (if (sa-ufx>=? j2 end)
                        (unless (fx=? added 0) (thash-count-add! t added))
                        (let ((k2 (sa-uvector-ref leaf j2)))
                          (if (enode-inc! nbuf 0 (key-hash k2) k2)
                              (hash-tail (sa-ufx+ j2 1) (sa-ufx+ added 1))
                              (hash-tail (sa-ufx+ j2 1) added)))))
                  (inner (sa-ufx+ j 1)))))))))

(define (freq-pvec! t v start n)
  (let ((tail (pvec-tail v)))
    (if (fx=? n (vector-length tail))
        (freq-leaf! t tail start n)
        (let outer ((i start))
          (when (fx<? i n)
            (let-values (((leaf off) (pv-leaf-for v i)))
              (let ((run (fxmin (fx- n i) (fx- (vector-length leaf) off))))
                (freq-leaf! t leaf off (fx+ off run))
                (outer (fx+ i run)))))))))

;; A lazy source runs user code as it realizes, which can capture a
;; continuation, so it is gathered first (seq.ss gather-fold) and counted
;; after, into a transient of the count's own: one made before the fold would be
;; the same object to a resumed fold, after persistent! closed it.
;; It is gathered in batches (gather-fold), each counted onto the counts so far,
;; so it holds no more than the counts and a batch, as the JVM's fold does.
;; A transient to count onto COUNTS. One over a hash-mode map holds its
;; persistent root until the first edit, which the count's own ops (enode-inc!)
;; do not take: they get an editable copy of the top node here instead, whose
;; entry pairs are fresh and whose children are copied as a count walks down.
(define (freq-transient counts)
  (let* ((t (jolt-transient-new counts)) (b (jolt-transient-buf t)))
    (when (hnode? b) (jolt-transient-buf-set! t (hnode->enode b)))
    t))
(define (frequencies-runs-fold counts runs)
  (let ((t (freq-transient counts)))
    (for-each (lambda (r)
                (cond ((seq-run? r) (freq-pvec! t (seq-run-v r) (seq-run-i r) (pvec-cnt (seq-run-v r))))
                      ((leaf-run? r) (freq-leaf! t (leaf-run-v r) 0 pv-width))
                      (else (tmap-freq-inc! t r))))
              runs)
    (jolt-persistent! t)))
(define (frequencies-gathered coll) (gather-fold coll empty-pmap fun-limit #f frequencies-runs-fold))
(define frequencies-fun-mat
  (make-fun-mat (lambda (counts runs) (frequencies-runs-fold counts (reverse runs)))
                empty-pmap fun-batch #f))
(define (jolt-frequencies coll)
  (if (jolt-nil? coll)
      (fresh-empty-pmap)
      (let ((t (jolt-transient-new empty-pmap)))
        (cond
          ((pvec? coll)
           (freq-pvec! t coll 0 (pvec-cnt coll))
           (jolt-persistent! t))
          ((and (string? coll) (not (user-coll-reduce coll)))
           (let ((n (string-length coll)))
             (let loop ((i 0))
               (when (fx<? i n)
                 (tmap-freq-inc! t (sa-ustring-ref coll i))
                 (loop (fx+ i 1)))))
           (jolt-persistent! t))
          ((and (jrec? coll) (jrec-plain? coll) (not (user-coll-reduce coll)))
           (let loop ((xs (jrec-plain-entries coll)))
             (unless (null? xs)
               (tmap-freq-inc! t (car xs))
               (loop (cdr xs))))
           (jolt-persistent! t))
          ;; a source that drives its own reduce, by IReduceInit or by its own
          ;; CollReduce impl (seq.ss user-coll-reduce), as reduce does: that
          ;; reduce is user code, handed the accumulator, so it folds onto a
          ;; fun transient (seq.ss), pushing x, and as the JVM's does, (assoc!
          ;; counts x (inc (get counts x 0))), once the reduce has touched it
          ((self-reducing? coll)
           (fun-fold coll frequencies-fun-mat (lambda (x) x)
                     (lambda (acc x) (jolt-assoc! acc x (jolt-n-inc (jolt-get acc x 0))))))
          ((and jolt-reduce-iter-hook (jolt-reduce-iter-hook coll))
           => (lambda (step)
                (let loop ()
                  (let ((x (step)))
                    (unless (eq? x reduce-iter-done)
                      (tmap-freq-inc! t x)
                      (loop))))
                (jolt-persistent! t)))
          ((and jolt-reduce-elems-hook (jolt-reduce-elems-hook coll))
           => (lambda (xs)
                (let loop ((xs xs))
                  (unless (null? xs)
                    (tmap-freq-inc! t (car xs))
                    (loop (cdr xs))))
                (jolt-persistent! t)))
          ;; a realized seq walks in place; any other (a lazy one) is gathered
          ((not (into-inert-source? coll)) (frequencies-gathered coll))
          (else
           (let loop ((s (jolt-seq coll)))
             (cond
               ((jolt-nil? s) (jolt-persistent! t))
               ((and (cseq? s) (cseq-cvec s))
                (let ((cv (cseq-cvec s)))
                  (freq-pvec! t cv (cseq-ci s) (pvec-cnt cv))
                  (let ((cr (cseq-crest s)))
                    (if cr (loop (jolt-seq cr)) (jolt-persistent! t)))))
               ((and (cseq? s) (array-cells-kind? (cseq-kind s)))
                (array-cells-reduce (lambda (acc x) (tmap-freq-inc! t x) acc) t (cseq-head s) (cseqn-cnt s))
                (jolt-persistent! t))
               (else
                (tmap-freq-inc! t (seq-first s))
                (loop (seq-step s))))))))))

(def-var! "jolt.host" "frequencies" jolt-frequencies)

;; Is this transient key-addressable — the JVM's ITransientAssociative2, which is
;; what RT.find accepts alongside Associative? A transient map or vector is; a
;; transient SET is not (find on one throws).
(def-var! "jolt.host" "transient-associative?"
  (lambda (t)
    (and (jolt-transient? t)
         (and (memq (jolt-transient-shape t) '(vec map)) #t))))

(def-var! "clojure.core" "transient" jolt-transient-new)
(def-var! "clojure.core" "transient?" jolt-transient?)
(def-var! "clojure.core" "persistent!" jolt-persistent!)
(def-var! "clojure.core" "conj!" jolt-conj!)
(def-var! "clojure.core" "assoc!" jolt-assoc!)
(def-var! "clojure.core" "dissoc!" jolt-dissoc!)
(def-var! "clojure.core" "disj!" jolt-disj!)
(def-var! "clojure.core" "pop!" jolt-pop!)
(def-var! "clojure.core" "disj" jolt-disj)
