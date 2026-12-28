;; jutil-checked.ss — java.util.Collections.checked*: views that refuse an element,
;; key or value of the wrong class as it goes in.
;;
;; A checked view reads through to the collection it wraps, as an unmodifiable one
;; does (jutil-views.ss, whose registry and helpers these use), and puts every
;; element it is given through Class.isInstance first: a ClassCastException, with
;; the collection untouched. nil passes, as null does. What the JDK leaves
;; unchecked is unchecked here: what is already in the backing collection, a
;; write made to it directly, and the value Map.merge puts under a new key.
;;
;; Only the methods the JDK's classes define are here. The rest are the interface
;; defaults (coll-defaults.ss), which reach the view through these -- addFirst
;; through add, removeAll of an entry set through its iterator -- so a default
;; that writes is checked too.
;;
;; State: a collection's is #(inner type), a map's #(inner key-type value-type).

(define (jxk-type w) (vector-ref (jhost-state w) 1))
(define (jxk-vtype w) (vector-ref (jhost-state w) 2))

(define (jxk-check type x what)
  (if (or (jolt-nil? x) (instance-check type x))
      x
      (throw-jvm 'ClassCastException
                 (string-append "Attempt to insert " (jolt-str-piece (jolt-class x)) what (jolt-str-piece type)))))
(define (jxk-elem w x) (jxk-check (jxk-type w) x " element into collection with element type "))
(define (jxk-key w k) (jxk-check (jxk-type w) k " key into map with key type "))
(define (jxk-value type v) (jxk-check type v " value into map with value type "))
;; every one before any goes in, from one reading of C: C may be changing
(define (jxk-elems w c)
  (when (jolt-nil? c)
    (throw-jvm 'NullPointerException
               "Cannot invoke \"java.util.Collection.toArray(Object[])\" because \"coll\" is null"))
  (make-arraylist (map (lambda (x) (jxk-elem w x)) (jx-seq-list c))))

(define (jxk-fwd w m . args) (jx-call (jxw-inner w) m args))
;; NAMES as methods that only ask the wrapped collection: (name argc ...)
(define (jxk-forwards names)
  (map (lambda (n)
         (cons (car n) (host-arity-of (cdr n) #t (lambda (self . args) (jx-call (jxw-inner self) (car n) args)))))
       names))
;; ...and as ones whose answer is a view too: WRAP takes the view and the answer
(define (jxk-wrapping wrap names)
  (map (lambda (n)
         (cons (car n) (host-arity-of (cdr n) #t
                         (lambda (self . args) (wrap self (jx-call (jxw-inner self) (car n) args))))))
       names))
(define (jxk-same self inner) (make-jhost (jhost-tag self) (vector inner (jxk-type self))))
(define (jxk-same-map self inner) (make-jhost (jhost-tag self) (vector inner (jxk-type self) (jxk-vtype self))))

;; ---- iterators and entries ------------------------------------------------------------
;; state #(iterator type); a plain iterator and an entry set's have nothing to
;; check on the way in, a ListIterator its set and add
(define (jxk-iter tag it type) (make-jhost tag (vector it type)))
(define jxk-iter-methods (jxk-forwards '(("hasNext" 0) ("next" 0) ("remove" 0) ("forEachRemaining" 1))))
(define (jxk-iter-rest w) (jx-unmod-iter-rest (jxw-inner w)))
(define (jxk-register-iter! tag fqn iface methods rest)
  (jx-class! tag fqn (list iface))
  (register-host-methods! tag (append jxk-iter-methods methods))
  (jx-register! tag 'iter rest #f #f #f))
(jxk-register-iter! "jx-checked-iter" "java.util.Collections$CheckedCollection$1" "java.util.Iterator" '() jxk-iter-rest)
(jxk-register-iter! "jx-checked-listiter" "java.util.Collections$CheckedList$1" "java.util.ListIterator"
  (append (jxk-forwards '(("hasPrevious" 0) ("previous" 0) ("nextIndex" 0) ("previousIndex" 0)))
          (map (lambda (m) (cons m (lambda (self x) (jxk-fwd self m (jxk-elem self x)) jolt-nil))) '("set" "add")))
  jxk-iter-rest)

;; an entry whose setValue is checked: state #(entry value-type)
(define (jxk-entry e type) (if (jolt-nil? e) e (make-jhost "jx-checked-entry" (vector e type))))
(jx-class! "jx-checked-entry" "java.util.Collections$CheckedMap$CheckedEntrySet$CheckedEntry" '("java.util.Map$Entry"))
(register-jutil-entry! "jx-checked-entry"
  (lambda (self) (let ((e (jxw-inner self))) (cons (jolt-nth e 0) (jolt-nth e 1)))))
(register-host-methods! "jx-checked-entry"
  (list (cons "setValue" (lambda (self v) (jxk-fwd self "setValue" (jxk-value (jxk-type self) v))))))
(define (jxk-entries es type) (map (lambda (e) (jxk-entry e type)) es))
(jxk-register-iter! "jx-checked-entry-iter" "java.util.Collections$CheckedMap$CheckedEntrySet$1" "java.util.Iterator"
  (list (cons "next" (lambda (self) (jxk-entry (jxk-fwd self "next") (jxk-type self))))
        (cons "forEachRemaining"
              (lambda (self f)
                (jxk-fwd self "forEachRemaining" (lambda (e) (jolt-fi-call f "accept" (jxk-entry e (jxk-type self))))))))
  (lambda (self) (jxk-entries (jxk-iter-rest self) (jxk-type self))))

;; ---- the collections ------------------------------------------------------------------
(define jxk-coll-methods
  (append
    (jxk-forwards '(("size" 0) ("isEmpty" 0) ("contains" 1) ("containsAll" 1) ("removeAll" 1) ("retainAll" 1)
                    ("removeIf" 1) ("clear" 0) ("toArray" 0 1) ("forEach" 1)))
    (list (cons "iterator" (lambda (self) (jxk-iter "jx-checked-iter" (jxk-fwd self "iterator") (jxk-type self))))
          (cons "remove" (lambda (self x) (jx-remove-object (jxw-inner self) x)))
          (cons "add" (lambda (self x) (jxk-fwd self "add" (jxk-elem self x))))
          (cons "addAll" (lambda (self c) (jxk-fwd self "addAll" (jxk-elems self c)))))))
(define jxk-queue-methods
  (append
    (jxk-forwards '(("peek" 0) ("poll" 0) ("element" 0) ("equals" 1) ("hashCode" 0)))
    (list (cons "remove" (case-lambda ((self) (jxk-fwd self "remove"))
                                      ((self x) (jx-remove-object (jxw-inner self) x))))
          (cons "offer" (lambda (self x) (jxk-fwd self "offer" (jxk-elem self x)))))))
(define jxk-list-methods
  (append
    (jxk-forwards '(("get" 1) ("remove" 1) ("indexOf" 1) ("lastIndexOf" 1) ("sort" 1)))
    (jx-reversed-by "jx-reverse-list")
    (jxk-wrapping jxk-same '(("subList" 2)))
    (list (cons "add" (case-lambda ((self x) (jxk-fwd self "add" (jxk-elem self x)))
                                   ((self i x) (jxk-fwd self "add" i (jxk-elem self x)))))
          (cons "addAll" (case-lambda ((self c) (jxk-fwd self "addAll" (jxk-elems self c)))
                                      ((self i c) (jxk-fwd self "addAll" i (jxk-elems self c)))))
          (cons "set" (lambda (self i x) (jxk-fwd self "set" i (jxk-elem self x))))
          (cons "listIterator"
                (case-lambda
                  ((self) (jxk-iter "jx-checked-listiter" (jxk-fwd self "listIterator" 0) (jxk-type self)))
                  ((self i) (jxk-iter "jx-checked-listiter" (jxk-fwd self "listIterator" i) (jxk-type self)))))
          ;; each result as it is made, so the ones before a refused one are in
          (cons "replaceAll"
                (lambda (self f)
                  (cd-non-nil! f)
                  (jxk-fwd self "replaceAll" (lambda (x) (jxk-elem self (jolt-fi-call f "apply" x)))))))))
;; SortedSet's SequencedCollection defaults: the ends of the set, which nothing
;; can be put at. reversed is a ReverseOrderSortedSetView, a class of its own; here
;; it is the checked view, under that class, of the backing set reversed.
(define jxk-ends-methods
  (append
    (jxk-forwards '(("comparator" 0) ("first" 0) ("last" 0) ("getFirst" 0) ("getLast" 0) ("removeFirst" 0) ("removeLast" 0)))
    (map (lambda (m) (cons m (lambda (self x) (jx-uoe)))) '("addFirst" "addLast"))))
(define (jxk-reversed-under tag inner-method)
  (list (cons "reversed" (lambda (self)
                           (let ((st (vector-copy (jhost-state self))))
                             (vector-set! st 0 (jxk-fwd self inner-method))
                             (make-jhost tag st))))))
(define jxk-sortedset-methods
  (append jxk-ends-methods
          (jxk-wrapping jxk-same '(("headSet" 1) ("tailSet" 1) ("subSet" 2)))
          (jxk-reversed-under "jx-checked-rev-sortedset" "descendingSet")))
(define jxk-navset-methods
  (append
    jxk-ends-methods
    (jxk-forwards '(("lower" 1) ("floor" 1) ("ceiling" 1) ("higher" 1)
                    ("pollFirst" 0) ("pollLast" 0)))
    (jxk-wrapping jxk-same '(("headSet" 1 2) ("tailSet" 1 2) ("subSet" 2 4) ("descendingSet" 0)))
    ;; NavigableSet.reversed is its descendingSet
    (list (cons "reversed" (lambda (self) (jxk-same self (jxk-fwd self "descendingSet"))))
          (cons "descendingIterator"
                (lambda (self) (jxk-iter "jx-checked-iter" (jxk-fwd self "descendingIterator") (jxk-type self)))))))

;; ---- the maps ---------------------------------------------------------------------------
(define (jxk-pair! w k v) (jxk-key w k) (jxk-value (jxk-vtype w) v))
;; a remapping function whose result is checked, with the key it goes under
(define (jxk-remap w f)
  (cd-non-nil! f)
  (lambda (k v) (let ((nv (jolt-fi-call f "apply" k v))) (jxk-pair! w k nv) nv)))
(define jxk-map-methods
  (append
    (jxk-forwards '(("size" 0) ("isEmpty" 0) ("containsKey" 1) ("containsValue" 1) ("get" 1) ("remove" 1 2) ("clear" 0)
                    ("keySet" 0) ("values" 0) ("forEach" 1)))
    (list
      (cons "entrySet" (lambda (self) (make-jhost "jx-checked-entryset" (vector (jxk-fwd self "entrySet") (jxk-vtype self)))))
      (cons "put" (lambda (self k v) (jxk-pair! self k v) (jxk-fwd self "put" k v)))
      (cons "putAll" (lambda (self m)
                       (when (jolt-nil? m)
                         (throw-jvm 'NullPointerException "Cannot invoke \"java.util.Map.entrySet()\" because \"t\" is null"))
                       ;; all of them, then all of them in
                       (let ((kvs (map (lambda (e) (cons (jolt-nth e 0) (jolt-nth e 1))) (jx-seq-list m))))
                         (for-each (lambda (kv) (jxk-pair! self (car kv) (cdr kv))) kvs)
                         (for-each (lambda (kv) (jxk-fwd self "put" (car kv) (cdr kv))) kvs)
                         jolt-nil)))
      (cons "putIfAbsent" (lambda (self k v) (jxk-pair! self k v) (jxk-fwd self "putIfAbsent" k v)))
      (cons "replace" (case-lambda
                        ((self k v) (jxk-pair! self k v) (jxk-fwd self "replace" k v))
                        ((self k old v) (jxk-pair! self k v) (jxk-fwd self "replace" k old v))))
      (cons "replaceAll" (lambda (self f) (jxk-fwd self "replaceAll" (jxk-remap self f))))
      (cons "compute" (lambda (self k f) (jxk-fwd self "compute" k (jxk-remap self f))))
      (cons "computeIfPresent" (lambda (self k f) (jxk-fwd self "computeIfPresent" k (jxk-remap self f))))
      (cons "computeIfAbsent"
            (lambda (self k f)
              (cd-non-nil! f)
              (jxk-fwd self "computeIfAbsent" k
                       (lambda (k) (let ((v (jolt-fi-call f "apply" k))) (jxk-pair! self k v) v)))))
      (cons "merge"
            (lambda (self k v f)
              (cd-non-nil! f)
              (jxk-fwd self "merge" k v
                       (lambda (a b) (jxk-value (jxk-vtype self) (jolt-fi-call f "apply" a b)))))))))
;; SortedMap's own and SequencedMap's defaults; an entry a default hands out is a
;; copy, with no setValue to check
(define jxk-seqmap-methods
  (append
    (jxk-forwards '(("comparator" 0) ("firstKey" 0) ("lastKey" 0) ("sequencedKeySet" 0) ("sequencedValues" 0)))
    (jxk-wrapping (lambda (self s) (make-jhost "jx-checked-entryset" (vector s (jxk-vtype self)))) '(("sequencedEntrySet" 0)))
    (map (lambda (m) (cons m (lambda (self k v) (jx-uoe)))) '("putFirst" "putLast"))))
(define jxk-sortedmap-methods
  (append jxk-seqmap-methods
          (jxk-forwards '(("firstEntry" 0) ("lastEntry" 0) ("pollFirstEntry" 0) ("pollLastEntry" 0)))
          (jxk-wrapping jxk-same-map '(("headMap" 1) ("tailMap" 1) ("subMap" 2)))
          (jxk-reversed-under "jx-checked-rev-sortedmap" "descendingMap")))
(define jxk-navmap-methods
  (append
    jxk-seqmap-methods
    (jxk-forwards '(("lowerKey" 1) ("floorKey" 1) ("ceilingKey" 1) ("higherKey" 1)))
    (jxk-wrapping jxk-same-map '(("headMap" 1 2) ("tailMap" 1 2) ("subMap" 2 4) ("descendingMap" 0)))
    (jxk-wrapping (lambda (self e) (jxk-entry e (jxk-vtype self)))
                  '(("lowerEntry" 1) ("floorEntry" 1) ("ceilingEntry" 1) ("higherEntry" 1) ("firstEntry" 0) ("lastEntry" 0)
                    ("pollFirstEntry" 0) ("pollLastEntry" 0)))
    (jxk-wrapping (lambda (self s) (make-jhost "jx-checked-navset" (vector s (jxk-type self))))
                  '(("navigableKeySet" 0) ("descendingKeySet" 0)))
    (list (cons "keySet" (lambda (self) (make-jhost "jx-checked-navset" (vector (jxk-fwd self "navigableKeySet") (jxk-type self)))))
          ;; NavigableMap.reversed is its descendingMap
          (cons "reversed" (lambda (self) (jxk-same-map self (jxk-fwd self "descendingMap")))))))

;; ---- the classes --------------------------------------------------------------------------
(define (jxk-map-elems w) (jxk-entries (jx-seq-list (jxk-fwd w "entrySet")) (jxk-vtype w)))
(define jxk-classes
  `(("jx-checked-coll" coll "CheckedCollection" ("java.util.Collection" "java.io.Serializable") ,jxk-coll-methods)
    ("jx-checked-queue" coll "CheckedQueue" ("CheckedCollection" "java.util.Queue" "java.io.Serializable")
     ,jxk-coll-methods ,jxk-queue-methods)
    ("jx-checked-set" set "CheckedSet" ("CheckedCollection" "java.util.Set" "java.io.Serializable") ,jxk-coll-methods)
    ("jx-checked-sortedset" set "CheckedSortedSet" ("CheckedSet" "java.util.SortedSet" "java.io.Serializable")
     ,jxk-coll-methods ,jxk-sortedset-methods)
    ("jx-checked-navset" set "CheckedNavigableSet" ("CheckedSortedSet" "java.util.NavigableSet" "java.io.Serializable")
     ,jxk-coll-methods ,jxk-navset-methods)
    ("jx-checked-list" list "CheckedList" ("CheckedCollection" "java.util.List") ,jxk-coll-methods ,jxk-list-methods)
    ("jx-checked-ralist" ralist "CheckedRandomAccessList" ("CheckedList" "java.util.RandomAccess")
     ,jxk-coll-methods ,jxk-list-methods)
    ("jx-checked-map" map "CheckedMap" ("java.util.Map" "java.io.Serializable") ,jxk-map-methods)
    ("jx-checked-sortedmap" map "CheckedSortedMap" ("CheckedMap" "java.util.SortedMap" "java.io.Serializable")
     ,jxk-map-methods ,jxk-sortedmap-methods)
    ("jx-checked-navmap" map "CheckedNavigableMap" ("CheckedSortedMap" "java.util.NavigableMap" "java.io.Serializable")
     ,jxk-map-methods ,jxk-navmap-methods)
    ("jx-checked-rev-sortedset" set "java.util.ReverseOrderSortedSetView" ("java.util.SortedSet")
     ,jxk-coll-methods ,jxk-sortedset-methods ,(jxk-reversed-under "jx-checked-sortedset" "descendingSet"))
    ("jx-checked-rev-sortedmap" map "java.util.ReverseOrderSortedMapView" ("java.util.SortedMap")
     ,jxk-map-methods ,jxk-sortedmap-methods ,(jxk-reversed-under "jx-checked-sortedmap" "descendingMap"))))
(define (jxk-fqn n) (if (memv #\. (string->list n)) n (string-append "java.util.Collections$" n)))
(for-each
  (lambda (c)
    (let ((tag (car c)) (kind (cadr c)))
      (jx-class! tag (jxk-fqn (caddr c)) (map jxk-fqn (cadddr c)))
      (jx-register! tag kind (if (eq? kind 'map) jxk-map-elems jxw-elems) jxw-count
                    (and (memq kind '(map set)) jxw-contains) (and (eq? kind 'map) jxw-get))
      ;; after the registry's own toString / equals / hashCode, which these replace
      (for-each (lambda (ms) (register-host-methods! tag ms)) (cddddr c))))
  jxk-classes)
;; a checked map's entry set: its members' setValue is checked, and it takes no
;; new ones. State #(entry-set value-type).
(define (jxk-entryset-elems s) (jxk-entries (jxw-elems s) (jxk-type s)))
(define (jxk-entry-arg? x) (or (jolt-map-entry? x) (jutil-entry? x)))
(jx-class! "jx-checked-entryset" "java.util.Collections$CheckedMap$CheckedEntrySet" '("java.util.Set"))
(jx-register! "jx-checked-entryset" 'entries jxk-entryset-elems jxw-count jxw-contains #f)
(register-host-methods! "jx-checked-entryset"
  (append
    (jxk-forwards '(("size" 0) ("isEmpty" 0) ("clear" 0)))
    (list (cons "add" (lambda (self x) (jx-uoe)))
          (cons "addAll" (lambda (self c) (jx-uoe)))
          (cons "contains" (lambda (self x) (and (jxk-entry-arg? x) (jxk-fwd self "contains" x))))
          (cons "remove" (lambda (self x) (and (jxk-entry-arg? x) (jxk-fwd self "remove" x))))
          (cons "iterator" (lambda (self) (jxk-iter "jx-checked-entry-iter" (jxk-fwd self "iterator") (jxk-type self)))))))

;; ---- the statics ---------------------------------------------------------------------------
(define (jxk-static iface tag-of)
  (lambda (c type)
    (jolt-checkcast iface c)
    (jolt-checkcast "java.lang.Class" type)
    (when (jolt-nil? c) (throw-jvm 'NullPointerException "c"))
    (when (jolt-nil? type) (throw-jvm 'NullPointerException "type"))
    (make-jhost (tag-of c) (vector c type))))
(define (jxk-map-static iface tag)
  (lambda (m ktype vtype)
    (jolt-checkcast iface m)
    (jolt-checkcast "java.lang.Class" ktype)
    (jolt-checkcast "java.lang.Class" vtype)
    (when (or (jolt-nil? m) (jolt-nil? ktype) (jolt-nil? vtype)) (jx-npe))
    (make-jhost tag (vector m ktype vtype))))
(define (jxk-always tag) (lambda (c) tag))
(register-class-statics! "java.util.Collections"
  (list (cons "checkedCollection" (jxk-static "java.util.Collection" (jxk-always "jx-checked-coll")))
        (cons "checkedQueue" (jxk-static "java.util.Queue" (jxk-always "jx-checked-queue")))
        (cons "checkedSet" (jxk-static "java.util.Set" (jxk-always "jx-checked-set")))
        (cons "checkedSortedSet" (jxk-static "java.util.SortedSet" (jxk-always "jx-checked-sortedset")))
        (cons "checkedNavigableSet" (jxk-static "java.util.NavigableSet" (jxk-always "jx-checked-navset")))
        (cons "checkedList"
              (jxk-static "java.util.List"
                          (lambda (c) (if (eq? (jx-list-family c) 'ralist) "jx-checked-ralist" "jx-checked-list"))))
        (cons "checkedMap" (jxk-map-static "java.util.Map" "jx-checked-map"))
        (cons "checkedSortedMap" (jxk-map-static "java.util.SortedMap" "jx-checked-sortedmap"))
        (cons "checkedNavigableMap" (jxk-map-static "java.util.NavigableMap" "jx-checked-navmap"))))
