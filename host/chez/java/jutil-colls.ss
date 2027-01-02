;; jutil-colls.ss — what makes a mutable java.util collection shim a
;; java.util.Map / Set / List to the rest of the runtime: = against the
;; persistent collections, hash, pr and str, reduce-kv, seqable?. Shared by
;; every target. Each shim registers its tag here with its KIND and a procedure
;; listing its live elements in iteration order; nothing below knows how a shim
;; stores them. host-static-classes.ss registers HashMap / HashSet / the
;; ArrayList family, tree-map.ss the TreeMap and TreeSet views.
;;
;; The JVM answers these questions from the interfaces, not the classes, which
;; is why one registry serves them all:
;;   - APersistentMap/Set/Vector.equiv accept any java.util.Map/Set/List, and a
;;     java.util collection's own equals accepts a persistent one, so (= hm {..})
;;     holds from both sides. Only a List is sequential: an ArrayDeque is a
;;     Collection and compares by identity.
;;   - hash of a non-IHashEq object is its hashCode, the java.util contract
;;     (Map: sum of key^value, Set: sum, List: 31*h+e), NOT the hasheq of the
;;     equal persistent collection.
;;   - pr prints a Map as a map literal, a Set as #{}, a RandomAccess List as
;;     [], any other List as (); print (readably false) and anything else is
;;     #object[class toString]; str is toString — {k=v, …} or [a, b].
;;
;; Needs the jhost record and register-host-methods! (host-static.ss on Chez,
;; host/gambit/host-statics.ss), the arm registries (values.ss, printing.ss,
;; converters.ss) and jolt-java-hashcode (natives-misc.ss). Loads before
;; host-static-classes.ss, which registers into it.

;; ---- a collection argument ----------------------------------------------------
;; java.util's bulk methods (addAll, containsAll, removeAll, retainAll, putAll)
;; read the collection they are given before anything else, so a null one is a
;; NullPointerException even on an empty receiver. jolt-seq of nil is empty, which
;; made (.retainAll s nil) clear s, and it reads a map, a string and an array, which
;; are no Collection: a method that takes a collection reads it through
;; jutil-arg-elems, or checks it with jutil-need-coll when it only asks it
;; questions, and one that takes a Map reads its entries through
;; jutil-map-arg-elems. jutil-elems->arg makes such an argument of a list of
;; elements (list->cseq of none is nil).
(define (jutil-need-arg x) (when (jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil)))
(define (jutil-need-instance x cls)
  (jutil-need-arg x)
  (jutil-checkcast cls x))
;; jolt-checkcast to the class a literal CLS names, for a parameter that may be null: the
;; answer for a shim is a look at its tag's entry.
(define (jutil-checkcast cls x)
  (if (jutil-shim-isa? x cls) x (jolt-checkcast cls x)))
(define (jutil-need-coll c)
  (unless (or (pvec? c) (cseq? c) (pset? c)) (jutil-need-instance c "java.util.Collection")))
(define (jutil-arg-elems c) (jutil-need-coll c) (seq->list (jolt-seq c)))
(define (jutil-map-arg-elems m)
  (unless (pmap? m) (jutil-need-instance m "java.util.Map"))
  (seq->list (jolt-seq m)))
;; A method that takes a function reads it first too, on an empty receiver as on any
;; other. ROWS of a method table, with that check in front of each such method.
(define (jutil-fn-rows rows)
  (map (lambda (r)
         (let ((name (car r)) (f (cdr r)))
           (cons name
                 (cond ((member name '("forEach" "replaceAll" "removeIf"))
                        (lambda (self g) (jutil-need-arg g) (f self g)))
                       ((member name '("computeIfAbsent" "computeIfPresent" "compute"))
                        (lambda (self k g) (jutil-need-arg g) (f self k g)))
                       ((string=? name "merge")
                        (lambda (self k v g) (jutil-need-arg g) (f self k v g)))
                       (else f)))))
       rows))
;; Collection.contains on any argument collection, as the JDK calls it: through
;; the argument's own contains, so a TreeSet's comparator, a HashSet's hash or a
;; program's class decides.
(define (cd-has? c x)
  (cond ((pset? c) (jolt-contains? c x))
        ;; their contains, without the dispatch on its name
        ((or (pvec? c) (cseq? c)) (and (dot-coll-index-of c x #f) #t))
        (else (jolt-truthy? (record-method-dispatch c "contains" (list->cseq (list x)))))))
;; The same question as a procedure of X, for removeAll and retainAll, which put it to C
;; for one element after another. A list looks through its elements each time. While those
;; are all plain values, on which every kind of equality here agrees, a table of them,
;; made once, gives its answer.
(define (cd-asker c) (cd-asker/ended c #f))
;; ENDED? says that all of C has been read, so a lazy one can be again
(define (cd-asker/ended c ended?)
  (let ((t (cd-plain-table c ended?)))
    (cond (t (lambda (x) (if (cd-plain? x) (hashtable-contains? t x) (cd-has? c x))))
          ((pvec? c) (let ((es (seq->list (jolt-seq c))))
                       (lambda (x) (exists (lambda (e) (or (eq? e x) (jolt=2 e x))) es))))
          (else (lambda (x) (cd-has? c x))))))
(define (cd-plain? x)
  (or (fixnum? x) (string? x) (keyword-t? x) (symbol-t? x) (char? x) (boolean? x) (jolt-nil? x)))
;; the java lists that look through elements of their own
(define cd-list-tags '("arraylist" "linkedlist" "arrays-aslist" "jx-vector" "jx-stack" "jx-cow-list"))
(define (cd-plain-table c ended?)
  (and (cond ((jhost? c) (member (jhost-tag c) cd-list-tags))
             ((or (jrec? c) (jreify? c)) #f)
             (else (or (pvec? c) (cseqn? c) (and ended? (or (cseq? c) (jolt-lazyseq? c))))))
       (> (jolt-count c) 8)
       (let ((t (make-hashtable jolt-hash jolt=2)))
         (let loop ((s (jolt-seq c)))
           (cond ((jolt-nil? s) t)
                 ((cd-plain? (seq-first s)) (hashtable-set! t (seq-first s) #t) (loop (seq-step s)))
                 (else #f))))))
;; AbstractCollection.retainAll for a collection that lists its elements (XS) and takes
;; one out by REMOVE!: each that C does not contain goes.
(define (jutil-retain-all! c remove! xs)
  (jutil-need-coll c)
  (let ((has? (cd-asker c)))
    (jutil-remove-those! (lambda (x) (not (has? x))) remove! xs)))
(define (jutil-remove-those! doomed? remove! xs)
  (fold-left (lambda (changed x) (if (doomed? x) (begin (remove! x) #t) changed)) #f xs))
;; AbstractSet.removeAll for one of SIZE elements, REMOVE! answering whether its argument
;; was there. From a set larger than C goes each element C gives, by the set's own
;; equality; otherwise C is asked about each of the set's, which ELEMS lists.
(define (jutil-set-remove-all! size c remove! elems)
  (jutil-need-coll c)
  (if (> size (jnum->exact (record-method-dispatch c "size" jolt-nil)))
      (fold-left (lambda (changed x) (or (remove! x) changed)) #f (jutil-arg-elems c))
      (jutil-remove-those! (cd-asker/ended c #t) remove! (elems))))
;; What a call by name of a bulk method checks of its last argument before the
;; method runs, so one that refuses every change still refuses a map as an
;; argument first. A null one is the method's own to refuse.
(define (jutil-check-bulk-arg! name args)
  (when (pair? args)
    (let ((c (list-ref args (fx- (length args) 1))))
      (unless (jolt-nil? c)
        (cond ((member name '("addAll" "containsAll" "removeAll" "retainAll")) (jutil-need-coll c))
              ((string=? name "putAll") (jutil-need-instance c "java.util.Map")))))))
;; the method NAME of a collection that refuses to change
(define (jutil-refusal name)
  (lambda (self . args)
    (jutil-check-bulk-arg! name args)
    (throw-jvm 'UnsupportedOperationException jolt-nil)))
;; a Collection's addAll, where a List has addAll(int, Collection) as well
(define jutil-refuse-add-all
  (let ((refuse (jutil-refusal "addAll"))) (lambda (self c) (refuse self c))))
(define (jutil-elems->arg xs) (if (null? xs) jolt-empty-list (list->cseq xs)))
;; AbstractCollection.addAll on a view whose add refuses: false for no elements
(define (jutil-view-add-all self c)
  (and (pair? (jutil-arg-elems c)) (throw-jvm 'UnsupportedOperationException jolt-nil)))

;; ---- the registry -------------------------------------------------------------
;; tag -> #(kind elems own walk supers). kind is one of
;;   map     java.util.Map; elems answers map entries
;;   set     java.util.Set
;;   entries a Map's entrySet: a Set whose members are map entries, which
;;           hash and print the way Map.Entry does (k^v, k=v)
;;   ralist  a RandomAccess java.util.List (ArrayList, Arrays$ArrayList)
;;   list    any other java.util.List (LinkedList)
;;   coll    a Collection that is none of those (ArrayDeque): str only
;; The Map$Entry host objects below share the table under the kind entry, so
;; =, hash and str each walk ONE arm for every java.util host value — the arm
;; walk is paid by every value no fast path claims (a uuid's hash, an atom's =).
(define jutil-colls-tbl (make-hashtable string-hash string=?))
;; OWN is #f, or (equals . hash) for a class that does not compare as its kind does: an
;; IdentityHashMap, its views and its entries compare by reference (jutil-coll-views.ss),
;; a CheckedQueue as its queue (jutil-checked.ss). WALK is #f, or what answers the
;; elements (seq x) hands out as a walk (walk-on, below), for a class that need not
;; read them all to begin (register-jutil-walk!). SUPERS are the names jutil-shim-isa? has
;; said yes to.
(define (register-jutil-coll! tag kind elems)
  (hashtable-set! jutil-colls-tbl tag (vector kind elems #f #f '()))
  ;; the tag may have been asked already and remembered as no collection
  (set! jutil-tag-cache (cons #f #f))
  ;; and the print walks narrowed by tag ask jutil-any-kind (host-static.ss)
  (print-arms-invalidate!)
  (register-host-methods! tag (jutil-object-methods kind)))
;; The last tag looked up, as one (tag-object . entry) pair: a pair is published
;; by a single reference write, so a racing reader sees the old pair or the new
;; one, never half of either. A pr or = over a run of the same shim then skips
;; the string hash, which is most of what the arm costs.
(define jutil-tag-cache (cons #f #f))
(define (jutil-tag-entry x)
  (and (jhost? x)
       (let ((tag (jhost-tag x)) (c jutil-tag-cache))
         (if (eq? (car c) tag)
             (cdr c)
             (let ((e (hashtable-ref jutil-colls-tbl tag #f)))
               (set! jutil-tag-cache (cons tag e))
               e)))))
(define (jutil-any-kind x)
  (let ((e (jutil-tag-entry x))) (and e (vector-ref e 0))))
;; Is X a shim registered here whose class, which its tag alone names, is a CLS? CLS is a
;; literal, kept by identity, so a tag's entry keeps one for each place that asks. #f is no
;; answer for a value that is no such shim.
(define (jutil-shim-isa? x cls)
  (let ((e (jutil-tag-entry x)))
    (and e
         (or (and (memq cls (vector-ref e 4)) #t)
             (let ((fqn (jhost-fqn (jhost-tag x))))
               (and fqn (jch-isa? fqn cls)
                    (begin (vector-set! e 4 (cons cls (vector-ref e 4))) #t)))))))
(define (register-jutil-own-equality! tag equals hash)
  (vector-set! (hashtable-ref jutil-colls-tbl tag #f) 2 (cons equals hash)))
(define (register-jutil-walk! tag walk)
  (vector-set! (hashtable-ref jutil-colls-tbl tag #f) 3 walk))
(define (jutil-walk-of x) (let ((e (jutil-tag-entry x))) (and e (vector-ref e 3))))
(define (jutil-own-equality x)
  (let ((e (jutil-tag-entry x))) (and e (vector-ref e 2))))
;; the collection kind, or #f — never entry
(define (jutil-coll-kind x)
  (let ((k (jutil-any-kind x))) (and k (not (eq? k 'entry)) k)))
;; a java.util.Collection, as the collection constructors take one
(define ctor-collection-sym (jolt-symbol #f "java.util.Collection"))
(define (ctor-collection? x)
  (or (pvec? x) (cseq? x) (jolt-lazyseq? x) (pset? x)
      (let ((k (jutil-coll-kind x)))
        (if k
            (not (eq? k 'map))
            (jolt-truthy? (instance-check ctor-collection-sym x))))))
;; a java.util.Map, as the map constructors take one
(define ctor-map-sym (jolt-symbol #f "java.util.Map"))
(define (ctor-map? x)
  (or (pmap? x) (eq? (jutil-coll-kind x) 'map) (jolt-truthy? (instance-check ctor-map-sym x))))
(define (jutil-coll-elems x) ((vector-ref (jutil-tag-entry x) 1) x))
;; Map.merge refuses a nil value and a nil function before it looks at the map
(define (check-merge-args! v f)
  (when (or (jolt-nil? v) (jolt-nil? f)) (throw-jvm 'NullPointerException jolt-nil)))
;; a shim the JVM compares by contents (everything but a bare Collection)
(define (jutil-equiv-coll? x)
  (let ((k (jutil-coll-kind x))) (and k (not (eq? k 'coll)))))
;; what the = and hash arms claim: a content-compared shim, an entry, or a bare
;; Collection with an equality of its own
(define (jutil-equiv-value? x)
  (let ((k (jutil-any-kind x))) (and k (or (not (eq? k 'coll)) (jutil-own-equality x)) #t)))
;; Iterable on the JVM: seq, seqable?, reduce walk it. post-prelude's seqable?
;; consults this.
(define (jhost-seqable-shim? x) (and (jutil-coll-kind x) #t))

;; ---- equality -----------------------------------------------------------------
;; the persistent collection with a shim's contents
(define (jutil-coll->persistent x)
  (case (jutil-coll-kind x)
    ((map) (fold-left (lambda (m e) (pmap-assoc m (jolt-nth e 0) (jolt-nth e 1)))
                      empty-pmap (jutil-coll-elems x)))
    ((set entries) (fold-left pset-conj empty-pset (jutil-coll-elems x)))
    ((ralist list) (apply jolt-vector (jutil-coll-elems x)))
    (else x)))
;; A Collections/unmodifiable* or synchronized* one leaves hashCode, toString and, but for
;; an entry set, equals to the collection it wraps. (ask X F) calls F with that one, holding
;; the wrapper's lock if it has one; the hook, which jutil-views.ss sets, answers the ASK of
;; such an X and #f for any other value.
(define jutil-wrapper-ask (lambda (x) #f))
;; Util.equiv: a shim is no IPersistentCollection, so a persistent collection on either
;; side is asked for its equiv, and only two shims compare by the left one's equals.
(define (jutil-equals? a b)
  (let ((kind (jutil-any-kind a)))
    (cond ((or (eq? kind 'entry) (eq? (jutil-any-kind b) 'entry)) (jutil-entry-equals? a b))
          ((eq? kind #f) (persistent-equiv-shim? a b))
          ((jutil-persistent? b) (persistent-equiv-shim? b a))
          ((eq? kind 'coll) (and (jutil-own-equality a) (jutil-java-equals? a b)))
          (else (jutil-java-equals? a b)))))
(define (jutil-persistent? x)
  (and (not (jhost? x)) (or (jolt-coll? x) (jolt-sequential? x) (jolt-lazyseq? x) (jolt-queue? x))))
;; P.equiv of the shim X, for any P that is none. A map of jolt's looks its keys up in X
;; and a set of jolt's X's members in itself. A tree may refuse one with a throw, which
;; answers no when P is sorted, as it does for .equals.
(define (persistent-equiv-shim? p x)
  (let ((kind (jutil-coll-kind x)))
    (define (same?)
      (and (= (jolt-count p) (jolt-count x))
           (if (eq? kind 'map) (rd-same-entries? p x jolt=2) (rd-same-members? p x))))
    (cond ((eq? kind 'coll) #f)
          ((case kind ((map) (pmap? p)) ((set entries) (pset? p)) (else #f)) (same?))
          ((case kind ((map) (htable-sorted-map? p)) ((set entries) (htable-sorted-set? p)) (else #f))
           (sc-cce-false same?))
          (else (persistent-equiv-contents? p (lambda () (jutil-coll->persistent x)))))))
;; P.equiv of a java.util value, for any P that is none. A persistent one asks it for just
;; what the persistent collection with its CONTENTS holds: a Map's entries, a Set's
;; members, a List's elements in order. That collection is no java.util value, so the
;; re-dispatch cannot come back here. PersistentQueue.equiv wants a Sequential, which no
;; java.util.List is.
(define (persistent-equiv-contents? p contents)
  (and (jutil-persistent? p) (not (jolt-queue? p)) (jolt=2 p (contents))))
;; A shim's own .equals is Object.equals, not =: AbstractList/Set/Map.equals
;; compare elements and values with Objects.equals, under which a Double equals
;; another by bits (abstract-list-equals? and its neighbours, records-dispatch.ss).
;; ConcurrentHashMap.equals lets a refused lookup throw.
(define (jutil-java-equals? a b)
  (let ((kind (jutil-any-kind a)))
    (cond ((jutil-own-equality a) => (lambda (own) (and ((car own) a b) #t)))
          ((eq? kind 'entry) (jutil-entry-java-equals? a b))
          ((and (not (eq? kind 'entries)) (jutil-wrapper-ask a))
           => (lambda (ask) (or (eq? a b) (ask a (lambda (c) (rd-util-equals? c b))))))
          ((memq kind '(ralist list))
           (if (jutil-list? b)
               (jutil-listed-alike? a b)
               (abstract-list-equals? (jutil-coll->persistent a) b)))
          ((and (eq? kind 'map) (string=? (jhost-tag a) "chm")) (jolt-dot-equals a b))
          (else (abstract-coll-equals? a b)))))
(define (jutil-list? x) (and (memq (jutil-any-kind x) '(ralist list)) #t))
(define-jhost-tag-pred (jutil-sorted? t)
  (let ((c (jhost-fqn t)))
    (and c (or (jch-isa? c "java.util.SortedMap") (jch-isa? c "java.util.SortedSet")) #t)))
;; jolt-count, which asks a dozen other arms before a tree's
(define (jutil-size x) (if (tm-view? x) (v-size x) (jolt-count x)))
;; Do A and B, two maps, two sets or two lists, list Objects.equals elements in one order?
(define (jutil-listed-alike? a b)
  (let ((same? (if (eq? (jutil-any-kind a) 'map)
                   (lambda (x y) (and (rd-util-equals? (jutil-ek x) (jutil-ek y))
                                      (rd-util-equals? (jutil-ev x) (jutil-ev y))))
                   rd-util-equals?)))
    (let loop ((as (jutil-coll-elems a)) (bs (jutil-coll-elems b)))
      (cond ((null? as) (null? bs))
            ((null? bs) #f)
            (else (and (same? (car as) (car bs)) (loop (cdr as) (cdr bs))))))))
;; A shim is no IPersistentCollection, so Util.equiv asks a record, deftype or
;; reify opposite one for its answer when it is on the left (its equiv when it is
;; a collection, else its equals), and when it is a collection on the right
;; (pcequiv). Those pairs belong to that type's own arm. Taking them here
;; converted the shim to a persistent collection first, so a deftype whose equals
;; says true, or a collection type's equiv, was never asked.
(define (jutil-user-type? x) (or (jrec? x) (jreify? x)))
(register-eq-arm! (lambda (a b) (or (and (jhost? a) (jutil-equiv-value? a)
                                         (not (and (jutil-user-type? b) (eq-ipc? b))))
                                    (and (jhost? b) (jutil-equiv-value? b)
                                         (not (jutil-user-type? a)))))
                  jutil-equals?)

;; ---- hashCode -----------------------------------------------------------------
(define (jutil-hash-code x)
  (let ((te (jutil-tag-entry x)))
    (cond ((vector-ref te 2) => (lambda (own) ((cdr own) x)))
          ((jutil-wrapper-ask x) => (lambda (ask) (ask x jutil-wrapped-hash)))
          (else (jutil-contents-hash x te)))))
;; the hashCode of what a wrapper holds, a shim's without the dispatch on its name
(define (jutil-wrapped-hash c)
  (if (and (jhost? c) (jutil-equiv-value? c)) (jutil-hash-code c) (jolt-java-hashcode c)))
(define (jutil-contents-hash x te)
  (define (elems) ((vector-ref te 1) x))
  (case (vector-ref te 0)
    ((entry) (jutil-entry-hash x))
    ((map entries) (fold-left (lambda (h e)
                        (i32 (+ h (bitwise-xor (jolt-java-hashcode (jolt-nth e 0))
                                               (jolt-java-hashcode (jolt-nth e 1))))))
                      0 (elems)))
    ((set) (fold-left (lambda (h e) (i32 (+ h (jolt-java-hashcode e)))) 0 (elems)))
    (else (fold-left (lambda (h e) (i32 (+ (* 31 h) (jolt-java-hashcode e)))) 1 (elems)))))
;; jhost? is asked inline: this arm sits in the walk every unclaimed value's
;; hash pays (a uuid's, a record's), so a non-host value must leave in one test.
(register-hash-arm! (lambda (x) (and (jhost? x) (jutil-equiv-value? x))) jutil-hash-code)

;; ---- toString -----------------------------------------------------------------
;; String.valueOf of each element: null is "null", a collection holding itself
;; renders "(this Map)" / "(this Collection)" instead of recursing forever.
(define (jutil-elem-string self x)
  (cond ((eq? x self) (if (eq? (jutil-coll-kind self) 'map) "(this Map)" "(this Collection)"))
        ((string? x) x)
        ((jolt-nil? x) "null")
        (else (jolt-str-one x))))
(define (jutil-ek e) (if (pvec? e) (pvec-nth-d e 0 jolt-nil) (jolt-nth e 0)))
(define (jutil-ev e) (if (pvec? e) (pvec-nth-d e 1 jolt-nil) (jolt-nth e 1)))
(define (jutil-entry-string self e)
  (string-append (jutil-elem-string self (jutil-ek e)) "=" (jutil-elem-string self (jutil-ev e))))
(define (jutil-to-string x)
  (cond ((jutil-wrapper-ask x) => (lambda (ask) (ask x jolt-str-one)))
        (else (jutil-contents-string x))))
(define (jutil-contents-string x)
  (let* ((te (jutil-tag-entry x)) (kind (vector-ref te 0)))
    (case kind
      ((entry) (jutil-entry-string-of x))
      ((map) (string-append "{"
               (jolt-str-join-comma (map-flat (lambda (e) (jutil-entry-string x e)) ((vector-ref te 1) x)))
               "}"))
      (else (string-append "["
              (jolt-str-join-comma
                ;; a persistent map's entry is a vector and prints as one
                (map-flat (if (eq? kind 'entries)
                              (lambda (e) (if (pvec? e) (jutil-elem-string x e) (jutil-entry-string x e)))
                              (lambda (e) (jutil-elem-string x e)))
                          ((vector-ref te 1) x)))
              "]")))))
(register-str-render! jutil-any-kind jutil-to-string)

;; ---- pr -----------------------------------------------------------------------
;; The readable printer's map/set/list shapes, honoring *print-length* and
;; *print-level* like the persistent ones. A java.util.Map does not lift a shared
;; namespace (print-map, not the IPersistentMap method). Printed with
;; *print-readably* off — print / println — the JVM falls back to #object, which
;; is jolt-object-repr over the toString above.
(define (jutil-pr x)
  (if (not (jolt-pr-readable?))
      (jolt-object-repr x #f)
      (let* ((te (jutil-tag-entry x)) (kind (vector-ref te 0)))
        (if (jolt-print-hash?) "#"
            (with-deeper-print
              (let ((xs ((vector-ref te 1) x)))
                (case kind
                  ((map) (string-append "{"
                           (jolt-str-join-comma
                             (jutil-limited-strs xs
                               (lambda (e) (string-append (jolt-pr-readable (jutil-ek e)) " "
                                                          (jolt-pr-readable (jutil-ev e))))))
                           "}"))
                  ((set entries) (string-append "#{" (jolt-str-join (jutil-limited-strs xs jolt-pr-readable)) "}"))
                  ((ralist) (string-append "[" (jolt-str-join (jutil-limited-strs xs jolt-pr-readable)) "]"))
                  (else (string-append "(" (jolt-str-join (jutil-limited-strs xs jolt-pr-readable)) ")")))))))))
;; render at most *print-length* of a list, then "..."
(define (jutil-limited-strs xs render)
  (let ((lim (jolt-print-length)))
    (let loop ((xs xs) (i 0) (acc '()))
      (cond ((null? xs) (reverse acc))
            ((and lim (fx>=? i lim)) (reverse (cons "..." acc)))
            (else (loop (cdr xs) (fx+ i 1) (cons (render (car xs)) acc)))))))
(define (jutil-pr-to! p x)
  (if (not (jolt-pr-readable?))
      (put-string p (jolt-object-repr x #f))
      (let* ((te (jutil-tag-entry x)) (kind (vector-ref te 0)))
        (if (jolt-print-hash?)
            (put-string p "#")
            (with-deeper-print
              (let ((xs ((vector-ref te 1) x)))
                (case kind
                  ((map) (pr-list-entries-to! p xs jutil-ek jutil-ev))
                  ((set entries) (pr-list-elements-to! p xs "#{" "}"))
                  ((ralist) (pr-list-elements-to! p xs "[" "]"))
                  (else (pr-list-elements-to! p xs "(" ")")))))))))
(register-pr-readable-arm! jutil-equiv-coll? jutil-pr)
(register-pr-stream-arm! jutil-equiv-coll? jutil-pr-to!)

;; ---- rebuilding one as code ----------------------------------------------------
;; The shims a collection embedded in code (eval of a form holding one, or a
;; macro returning one) is rebuilt through: those whose class has a public
;; constructor taking a Collection or Map, the ones the JVM can embed. A view, an
;; Arrays/asList or an unmodifiable wrapper has no such constructor and is
;; refused there too. A sorted one comes back in natural order, as on the JVM.
;; Tags, not classes: naming the class of a shim that loads on first reference
;; here would count as a use of it (tools/lazy-shims-gen.ss, rule eager-name).
(define jutil-rebuild-tags
  '("arraylist" "linkedlist" "arraydeque" "jx-vector" "jx-priority-queue"
    "jx-pbq" "jx-clq" "jx-cld" "lbq" "lbd" "jx-cow-list" "jx-cow-set"
    "hashset" "linkedhashset" "treeset" "jx-csls"
    "hashmap" "linkedhashmap" "treemap" "jx-cslm" "jx-hashtable"
    "jx-weak-hashmap" "jx-identity-hashmap" "chm"))
(define (jutil-rebuild-class x)
  (and (jutil-coll-kind x)
       (member (jhost-tag x) jutil-rebuild-tags)
       (hashtable-ref jhost-tag->fqn (jhost-tag x) #f)))
;; the elements to rebuild it from, a map's entries flattened to k v k v
(define (jutil-rebuild-items x)
  (let ((xs (jutil-coll-elems x)))
    (if (eq? (jutil-coll-kind x) 'map)
        (let loop ((xs xs) (acc '()))
          (if (null? xs) (reverse acc)
              (loop (cdr xs) (cons (jutil-ev (car xs)) (cons (jutil-ek (car xs)) acc)))))
        xs)))
;; emitted by literals.clj emit-quoted-java-coll
;; (in rows, past the size it renders as one call: jolt-rows)
(define (jolt-java-map-fill! m . kvs) (jolt-java-map-fill-kvs! m kvs))
(define (jolt-java-map-fill-kvs! m kvs)
  (let loop ((kvs kvs))
    (if (null? kvs) m
        (begin (record-method-dispatch m "put" (jolt-list (car kvs) (cadr kvs)))
               (loop (cddr kvs))))))
;; what that emitted code answers, for the on-demand analyzer (ondemand.ss):
;; a new collection of x's class, each element through quoted
(define (jutil-rebuild x quoted)
  (let ((class (jutil-rebuild-class x)) (items (map-flat quoted (jutil-rebuild-items x))))
    (if (eq? (jutil-coll-kind x) 'map)
        (jolt-java-map-fill-kvs! (host-new class) items)
        (host-new class (list->jolt-vector items)))))

;; ---- reduce-kv ----------------------------------------------------------------
;; IKVReduce is extended to java.util.Map: (reduce-kv f init a-HashMap) walks its
;; entries (seq.ss consults this hook before refusing the value).
(set! jolt-reduce-kv-entries
  (lambda (x) (and (eq? (jutil-coll-kind x) 'map) (jutil-coll-elems x))))

;; ---- the Object methods every registered shim answers --------------------------
(define (jutil-object-methods kind)
  (cons (cons "toString" (lambda (self) (jutil-to-string self)))
        ;; a Collection that is neither a List, a Set nor a Map keeps Object's
        ;; identity equals and hashCode, as AbstractCollection does
        (if (eq? kind 'coll)
            (list (cons "equals" (lambda (self o) (eq? self o)))
                  (cons "hashCode" (lambda (self) (jolt-identity-hasheq self))))
            (list (cons "equals" (lambda (self o) (jutil-java-equals? self o)))
                  (cons "hashCode" (lambda (self) (jutil-hash-code self)))))))

;; ---- a proxy over a shim ---------------------------------------------------------
;; A proxy over a java.util collection is that collection to count, seq, get and
;; contains?, which reach it through the methods the JVM's RT does — size,
;; containsKey / contains, get — so an override in the proxy body answers.
(define (proxy-coll-kind x)
  (let ((d (and (jreify? x) (jreify-delegate x))))
    (and d (jutil-coll-kind d))))
(define (proxy-call x m . args) (record-method-dispatch x m (if (null? args) jolt-nil (list->cseq args))))
(register-count-arm! proxy-coll-kind (lambda (x) (jnum->exact (proxy-call x "size"))))
(register-seq-arm! proxy-coll-kind (lambda (x) (jolt-seq (jreify-delegate x))))
;; RT.get asks containsKey only where there is a default to give
(register-get-arm! (lambda (x) (eq? (proxy-coll-kind x) 'map))
  (lambda (x k d)
    (if (or (jolt-nil? d) (jolt-truthy? (proxy-call x "containsKey" k))) (proxy-call x "get" k) d)))
(register-contains-arm! (lambda (x) (memq (proxy-coll-kind x) '(map set)))
  (lambda (x k) (jolt-truthy? (proxy-call x (if (eq? (proxy-coll-kind x) 'map) "containsKey" "contains") k))))
;; …and to =, hash, str and pr, which on the JVM reach it through the
;; collection's own equals / hashCode / toString and print-method's
;; java.util.Map / Set / List arms (jolt-iad8f). hash and str call the proxy's
;; method, so an override answers; = and pr read the elements the proxy's seq
;; hands out. A Collection that is none of those (ArrayDeque) keeps identity.
(define (proxy-equiv-kind x)
  (let ((k (proxy-coll-kind x))) (and k (not (eq? k 'coll)) k)))
(define (proxy-plain x) (if (proxy-equiv-kind x) (jreify-delegate x) x))
(register-eq-arm-last! (lambda (a b) (or (proxy-equiv-kind a) (proxy-equiv-kind b)))
  (lambda (a b) (jutil-equals? (proxy-plain a) (proxy-plain b))))
(register-hash-arm-last! proxy-equiv-kind
  (lambda (x) (jnum->exact (proxy-call x "hashCode"))))
(register-str-render! proxy-coll-kind (lambda (x) (proxy-call x "toString")))
(register-pr-readable-arm! proxy-equiv-kind
  (lambda (x) (if (jolt-pr-readable?) (jutil-pr (jreify-delegate x)) (jolt-object-repr x #f))))
(register-pr-stream-arm! proxy-equiv-kind
  (lambda (p x) (if (jolt-pr-readable?) (jutil-pr-to! p (jreify-delegate x)) (put-string p (jolt-object-repr x #f)))))

;; A base whose own methods call one a subclass overrides — LinkedHashMap's put
;; asking removeEldestEntry — is told which proxy stands over it, so that call
;; reaches the override as the JVM's virtual dispatch would. tag -> (base proxy)
(define proxy-attach-hooks '())
(define (proxy-attach-hook! tag f) (set! proxy-attach-hooks (cons (cons tag f) proxy-attach-hooks)))
(define (proxy-attach! base p)
  (when (jhost? base)
    (let ((h (assoc (jhost-tag base) proxy-attach-hooks)))
      (when h ((cdr h) base p)))))

;; ---- modCount ----------------------------------------------------------------
;; A collection that counts structural changes (the ArrayList family, the
;; HashMap / LinkedHashMap / TreeMap families and the sets and views over them)
;; registers how to read the count, so the code they share — an iterator,
;; subList, the spliterators, a stream's source — can watch any of them the same
;; way. A view registers its backing map's count. jutil-modcount answers the
;; count, or #f for a collection that keeps none.
(define jutil-modcount-tbl (make-hashtable string-hash string=?))
(define (register-modcount! tag f)
  (hashtable-set! jutil-modcount-tbl tag f)
  (set! jutil-modcount-cache (cons #f #f)))
;; the last tag looked up and its reader, as jutil-tag-cache keeps an entry: a walk asks
;; after each element
(define jutil-modcount-cache (cons #f #f))
(define (jutil-modcount-reader x)
  (and (jhost? x)
       (let ((tag (jhost-tag x)) (c jutil-modcount-cache))
         (if (eq? (car c) tag)
             (cdr c)
             (let ((f (hashtable-ref jutil-modcount-tbl tag #f)))
               (set! jutil-modcount-cache (cons tag f))
               f)))))
(define (jutil-modcount x)
  (let ((f (jutil-modcount-reader x))) (and f (f x))))
(define (jutil-cme!) (throw-jvm 'ConcurrentModificationException jolt-nil))

;; ---- a map's views, made once ---------------------------------------------------
;; A HashMap, TreeMap, LinkedHashMap, EnumMap, … hands out ONE keySet, values and
;; entrySet view and answers it again on every later call (the JDK keeps each in
;; a field), so (identical? (.keySet m) (.keySet m)) and a values view's
;; identity equals hold. (jutil-view m slot make) is the view in SLOT of M,
;; made by MAKE the first time: slot 0 the key set, 1 values, 2 the entry set,
;; 3 the descending map. The table is an ephemeron one, so a view (which holds
;; its map) does not keep the map alive; writes take the mutex, reads do not.
(define jutil-views-tbl (make-ephemeron-eq-hashtable))
(define jutil-views-mu (make-mutex))
(define (jutil-view m slot make)
  (let ((v (hashtable-ref jutil-views-tbl m #f)))
    (or (and v (vector-ref v slot))
        (let ((x (make)))
          (jolt-with-mutex jutil-views-mu
            (let ((v (or (hashtable-ref jutil-views-tbl m #f)
                         (let ((v (make-vector 4 #f))) (hashtable-set! jutil-views-tbl m v) v))))
              (or (vector-ref v slot) (begin (vector-set! v slot x) x))))))))

;; ---- a walk, read as it goes ---------------------------------------------------------
;; What a seq or an iterator has still to hand out: a list whose tail, where a run of
;; it ends and more follows, is a procedure answering the rest, never an empty one.
;; Starting to walk a collection then costs a run of it, so a loop that asks a queue or a
;; map for its first element each time round is not quadratic. (walk-on x) is X with its
;; front read; walk-rest the cdr of one, so.
(define walk-run 32)
(define (walk-on x) (if (procedure? x) (walk-on (x)) x))
(define-syntax walk-rest
  (syntax-rules () ((_ xs) (let ((r (cdr xs))) (if (procedure? r) (walk-on r) r)))))
(define (walk->list x)
  (let loop ((xs (walk-on x)) (acc '()))
    (if (null? xs) (reverse acc) (loop (walk-rest xs) (cons (car xs) acc)))))
;; what F answers of each, a run at a time; one it answers walk-skip for is left out
(define walk-skip (list 'skip))
(define (walk-project f x)
  (let run ((x x))
    (let loop ((xs (walk-on x)) (room walk-run))
      (cond ((null? xs) xs)
            ((or (procedure? xs) (fx=? room 0)) (lambda () (run xs)))
            (else (let ((y (f (car xs))))
                    (if (eq? y walk-skip)
                        (loop (walk-rest xs) room)
                        (cons y (loop (cdr xs) (fx- room 1))))))))))
;; the elements of FRONT, then those of REAR, which has them last first
(define (walk-queue front rear)
  (if (null? rear)
      front
      (let run ((xs front) (rear rear))
        (let loop ((xs xs) (rear rear) (room walk-run))
          (cond ((null? xs) (if (null? rear) '() (loop (reverse rear) '() room)))
                ((fx=? room 0) (lambda () (run xs rear)))
                (else (cons (car xs) (loop (cdr xs) rear (fx- room 1)))))))))
;; (walk-index (j i n) [check] x): X of each index J from I up to N, CHECK made as a
;; run begins
(define-syntax walk-index
  (syntax-rules ()
    ((_ (j i n) x) (walk-index (j i n) (void) x))
    ((_ (j i n) check x)
     (let ((to n))
       (let run ((from i))
         check
         (let ((e (fxmin to (fx+ from walk-run))))
           (let loop ((j (fx- e 1)) (acc (if (fx=? e to) '() (lambda () (run e)))))
             (if (fx<? j from) acc (loop (fx- j 1) (cons x acc))))))))))
;; (walk-nodes (n node) x next back): X of NODE, of the node after it and so on, N each of
;; them, NEXT the one after N or #f and BACK the one before it. A run is found going on and
;; listed coming back.
(define-syntax walk-nodes
  (syntax-rules ()
    ((_ (n node) x next back)
     (let run ((first node))
       (if first
           (let ahead ((n first) (room (fx- walk-run 1)))
             (let ((after next))
               (if (and after (fx>? room 0))
                   (ahead after (fx- room 1))
                   (let list-back ((n n) (acc (if after (lambda () (run after)) '())))
                     (let ((acc (cons x acc)))
                       (if (eq? n first) acc (list-back back acc)))))))
           '())))))
;; the elements of the shim X, as (seq x) hands them out
(define (jutil-coll-walk x) (let ((w (jutil-walk-of x))) (if w (w x) (seq->list (jolt-seq x)))))

;; ---- an Iterator whose remove writes through ---------------------------------------
;; (make-jutil-iterator tag items remove! [project]): walks ITEMS, a walk begun
;; when the iterator is made; next() answers (project item) and remove() hands
;; the last item to REMOVE!, once — a second remove, or one before any next, is
;; the JDK's IllegalStateException. An item is whatever identifies an element to
;; its collection (an EnumMap's slot index, say). Each tag is one JDK iterator
;; class (classes follow tags); register-jutil-iterator! declares one.
;;
;; (make-jutil-ff-iterator tag items remove! project mcv mci) is the fail-fast one
;; HashMap$HashIterator and LinkedHashMap$LinkedHashIterator are: it remembers
;; the modCount its collection keeps in slot MCI of the vector MCV (the hash
;; table's state, a LinkedHashMap's chain), and next checks it before anything
;; else (then the end),
;; remove checks it after the IllegalStateException and takes the new count
;; after removing. hasNext never checks. ITEMS is what the live walk hands out for as
;; long as the count holds, and next throws the first time it does not
;; (tools/failfast-model.pl checks the protocol).
;; State: #(remaining last remove! project mcv mci expected), REMAINING a walk whose
;; front is read; mcv is #f for an iterator that watches no count.
(define jutil-iterator-none (list 'none))
(define (jutil-identity x) x)
(define (make-jutil-iterator tag items remove! . project)
  (make-jhost tag (vector (walk-on items) jutil-iterator-none remove!
                          (if (pair? project) (jutil-project-slot (car project)) #f) #f 0 0)))
(define (make-jutil-ff-iterator tag items remove! project mcv mci)
  (make-jhost tag (vector (walk-on items) jutil-iterator-none remove! (jutil-project-slot project) mcv mci (vector-ref mcv mci))))
;; slot 3 holds #f for the identity projection, which next then skips calling
(define (jutil-project-slot p) (if (eq? p jutil-identity) #f p))
(define-syntax jutil-project
  (syntax-rules ()
    ((_ st x) (let ((p (sa-uvector-ref st 3))) (if p (p x) x)))))
;; is the count still the one expected (always, for one that watches none);
;; inline, as next pays it per element. Unchecked reads (sa-uvector-ref): ST is
;; the 7-slot vector the two constructors above build, and slot MCI of MCV is
;; the count's slot in a state its collection's constructor sized for it (2 of
;; a HashMap / HashSet state, 5 of a LinkedHashMap chain).
(define-syntax jutil-iterator-current?
  (syntax-rules ()
    ((_ st) (let ((v (sa-uvector-ref st 4)))
              (or (not v) (fx=? (sa-uvector-ref st 6) (sa-uvector-ref v (sa-uvector-ref st 5))))))))
(define (jutil-iterator-next self)
  (let* ((st (jhost-state self)) (xs (sa-uvector-ref st 0)))
    (unless (jutil-iterator-current? st) (jutil-cme!))
    (when (null? xs) (throw-jvm 'NoSuchElementException jolt-nil))
    (let ((x (car xs)))
      (sa-uvector-set! st 0 (walk-rest xs))
      (sa-uvector-set! st 1 x)
      (jutil-project st x))))
(define jutil-iterator-methods
  (list (cons "hasNext" (lambda (self) (pair? (vector-ref (jhost-state self) 0))))
        (cons "next" jutil-iterator-next)
        (cons "remove" (lambda (self)
                         (let* ((st (jhost-state self)) (x (vector-ref st 1)))
                           (when (eq? x jutil-iterator-none) (throw-jvm 'IllegalStateException jolt-nil))
                           (unless (jutil-iterator-current? st) (jutil-cme!))
                           (vector-set! st 1 jutil-iterator-none)
                           ((vector-ref st 2) x)
                           (let ((v (vector-ref st 4)))
                             (when v (vector-set! st 6 (vector-ref v (vector-ref st 5)))))
                           jolt-nil)))
        ;; Iterator's default: hasNext and next until the end, so a change the
        ;; action makes is caught at the next element
        (cons "forEachRemaining" (lambda (self f)
                                   (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
                                   (let loop ()
                                     (when (pair? (vector-ref (jhost-state self) 0))
                                       (jolt-fi-call f "accept" (jutil-iterator-next self))
                                       (loop)))
                                   jolt-nil))))
(define jutil-iterator-tags '())
(define (jutil-iterator? x) (and (jhost? x) (member (jhost-tag x) jutil-iterator-tags) #t))
;; iterator-seq's chunk: up to 32 nexts at once; a count that moved is the
;; loop's to report
(define (jutil-iterator-fill it buf)
  (let* ((st (jhost-state it)) (project (or (vector-ref st 3) jutil-identity)))
    (and (jutil-iterator-current? st)
         (let loop ((j 0) (xs (vector-ref st 0)) (last (vector-ref st 1)))
           (if (or (fx=? j 32) (null? xs))
               (begin (vector-set! st 0 xs) (vector-set! st 1 last) j)
               (begin (vector-set! buf j (project (car xs)))
                      (loop (fx+ j 1) (walk-rest xs) (car xs))))))))
(define (register-jutil-iterator! tag)
  (set! jutil-iterator-tags (cons tag jutil-iterator-tags))
  (register-host-methods! tag jutil-iterator-methods)
  (register-iterator-seq-fill! (list tag) jutil-iterator-fill jutil-iterator-next))
;; (seq it): what the iterator has not handed out yet
(register-seq-arm! jutil-iterator?
  (lambda (it)
    (let ((st (jhost-state it)))
      (if (null? (vector-ref st 0)) jolt-nil (list->cseq (map (or (vector-ref st 3) jutil-identity) (walk->list (vector-ref st 0))))))))

;; (jutil-ff-seq coll xs): (seq coll) over XS, a walk of the elements COLL's
;; fail-fast iterator hands out, 32 at a time as RT.chunkIteratorSeq realizes them:
;; the first chunk now (a jolt seq is realized at its head), each later one when the
;; walk reaches it — a ConcurrentModificationException then if COLL's modCount
;; has moved since the seq was made, as the iterator's next would raise.
(define (jutil-ff-seq coll xs) (jutil-ff-seq/mc coll xs (jutil-modcount-reader coll)))
;; …with the count's reader MC (#f for none) supplied by a caller that knows it
(define (jutil-ff-seq/mc coll xs mc)
  (let ((e (and mc (mc coll))))
    ;; 32 cells; the 32nd's tail, when more follow, is read when the walk asks
    ;; for it. Plain cells: (seq coll) is no chunked seq on the JVM (it is the
    ;; LazySeq over RT.chunkIteratorSeq).
    (define (chunk xs)
      (let loop ((xs (walk-on xs)) (i 1))
        (if (null? xs)
            jolt-nil
            (let ((rest (cdr xs)))
              (if (and (fx=? i 32) (not (null? rest)))
                  (cseq-lazy (car xs)
                             (lambda () (jutil-ff-check coll mc e) (chunk rest)))
                  (cseq-realized (car xs) (loop (if (procedure? rest) (walk-on rest) rest) (fx+ i 1))))))))
    (chunk xs)))
(define (jutil-ff-check coll mc e) (when (and mc (not (eqv? e (mc coll)))) (jutil-cme!)))
;; The first true answer F gives of those elements, or #f: the same reads and the same
;; checks, without the cells.
(define (jutil-ff-some f coll xs)
  (let* ((mc (jutil-modcount-reader coll)) (e (and mc (mc coll))))
    (let loop ((xs (walk-on xs)) (i 1))
      (and (pair? xs)
           (or (f (car xs))
               (let ((rest (cdr xs)) (last? (fx=? i 32)))
                 (when (and last? (not (null? rest))) (jutil-ff-check coll mc e))
                 (loop (if (procedure? rest) (walk-on rest) rest) (if last? 1 (fx+ i 1)))))))))

;; ---- the default Collection walks over a fail-fast iterator ----------------------
;; Iterable.forEach and Collection.removeIf as the JDK's defaults run them: one
;; iterator, hasNext / next per element, removeIf removing through it. A change
;; the action makes is the next next()'s ConcurrentModificationException.
(define (jutil-walk-for-each it f)
  (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
  (let ((next (host-method-ref (jhost-tag it) "next")) (has? (host-method-ref (jhost-tag it) "hasNext")))
    (let loop () (when (has? it) (jolt-fi-call f "accept" (next it)) (loop))))
  jolt-nil)
(define (jutil-walk-remove-if it pred)
  (when (jolt-nil? pred) (throw-jvm 'NullPointerException jolt-nil))
  (let ((next (host-method-ref (jhost-tag it) "next")) (has? (host-method-ref (jhost-tag it) "hasNext"))
        (rm (host-method-ref (jhost-tag it) "remove")))
    (let loop ((removed #f))
      (if (has? it)
          (if (jolt-truthy? (jolt-fi-call pred "test" (next it)))
              (begin (rm it) (loop #t))
              (loop removed))
          removed))))

;; ---- java.util.Map$Entry host objects ----------------------------------------------
;; An entry a java.util shim hands out (TreeMap$Entry, SimpleImmutableEntry)
;; registers its tag with a procedure answering its (key . value). That is what
;; makes it a Map.Entry to the rest of the runtime: map-entry?, key / val, nth
;; and destructuring, count, conj onto a map (collections.ss jolt-host-entry),
;; = against another Map.Entry by key and value (and never against a vector:
;; a MapEntry's equiv wants a List), hash as Map.Entry.hashCode (k ^ v), and
;; str as k=v. pr is the #object form over that toString, as on the JVM.
(define (register-jutil-entry! tag kv)
  (hashtable-set! jutil-colls-tbl tag (vector 'entry kv #f #f '()))
  (register-host-methods! tag
    (list (cons "getKey" (lambda (self) (car (kv self))))
          (cons "getValue" (lambda (self) (cdr (kv self))))
          (cons "toString" (lambda (self) (jutil-entry-string-of self)))
          (cons "equals" (lambda (self o) (jutil-java-equals? self o)))
          (cons "hashCode" (lambda (self) (jutil-hash-code self))))))
(define (jutil-entry? x) (eq? (jutil-any-kind x) 'entry))
;; A deftype, reify or proxy that is a java.util.Map$Entry; anything else is no
;; instance without the walk.
(define (jutil-entry-instance? x)
  (and (or (jrec? x) (jreify? x)) (rd-instance-of? "java.util.Map$Entry" x)))
(define (jutil-entry-ref x i)
  (let ((e (jutil-tag-entry x)))
    (if e
        (let ((kv ((vector-ref e 1) x))) (if (eqv? i 0) (car kv) (cdr kv)))
        (record-method-dispatch x (if (eqv? i 0) "getKey" "getValue") jolt-nil))))
(define (jutil-entry-kv x)
  (let ((e (jutil-tag-entry x)))
    (cond (e (and (eq? (vector-ref e 0) 'entry) ((vector-ref e 1) x)))
          ((jutil-entry-instance? x)
           (let ((k (jutil-entry-ref x 0))) (cons k (jutil-entry-ref x 1))))
          (else #f))))
(set! jolt-host-entry jutil-entry-kv)
(set! jolt-host-entry? (lambda (x) (or (jutil-entry? x) (jutil-entry-instance? x))))
(set! jolt-host-entry-ref jutil-entry-ref)
(define (jutil-entry-string-of x)
  (if (and (jhost? x) (string=? (jhost-tag x) "jx-unmod-entry"))
      ;; the text of the entry it wraps (jutil-views.ss): a persistent map's is a vector's
      (jutil-elem-string x (vector-ref (jhost-state x) 0))
      (let ((kv (jutil-entry-kv x)))
        (string-append (jutil-elem-string x (car kv)) "=" (jutil-elem-string x (cdr kv))))))
(define (jutil-entry-equals? a b)
  (and (jutil-entry-kv a) (jutil-entry-kv b) (jutil-java-equals? a b)))
;; Map.Entry.equals: any Map.Entry (a persistent map entry included) whose key
;; and value are Objects.equals to this one's
(define (jutil-entry-java-equals? a b)
  (let ((ka (jutil-entry-kv a)) (kb (map-entry-kv b)))
    (and ka kb (objects-equals? (car ka) (car kb)) (objects-equals? (cdr ka) (cdr kb)) #t)))
(define (jutil-entry-hash x)
  (let ((kv (jutil-entry-kv x)))
    (i32 (bitwise-xor (jolt-java-hashcode (car kv)) (jolt-java-hashcode (cdr kv))))))
(register-count-arm! jutil-entry? (lambda (x) 2))
;; map-entry? is (instance? java.util.Map$Entry x) on the JVM
(def-var! "clojure.core" "map-entry?"
  (lambda (x) (or (jolt-map-entry? x) (jolt-host-entry? x))))

;; ---- host Comparator objects -------------------------------------------------------
;; The comparator seam (natives-seq.ss jolt-comparator-fn) asks whether a value
;; is a shim object whose tag registers a `compare` method — a Comparator held
;; by the host (String/CASE_INSENSITIVE_ORDER, Comparator/reverseOrder) rather
;; than by a deftype/reify. Both targets carry jhost, so both answer it.
(set! jhost-compare-method?
  (lambda (x)
    (and (jhost? x) (host-method-ref (jhost-tag x) "compare") #t)))
