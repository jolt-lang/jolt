;; Proxies over clojure.lang.APersistentVector and APersistentSet.
;;
;; (proxy [clojure.lang.APersistentVector] [] (count [] …) (nth [i] …)) extends
;; the class on the JVM: the body writes some methods and inherits the rest of
;; APersistentVector.java, which are written here over the proxy's own count and
;; nth. A set's go to the map its constructor takes. An inherited method is one
;; of the reify's (reify-method-ref's last answer, records-dispatch.ss), so
;; clojure.core reaches it as it does a written one, and (.m p) does too.
;;
;; A name the body writes hides every arity of the class's, as the class Clojure's
;; proxy generates does. A method the class leaves abstract raises what that
;; class raises: UnsupportedOperationException naming it.

(define apc-tables (make-hashtable string-hash string=?))   ; class -> (name -> proc)
;; INVOKE is apart from the rows: AFn's other arities raise ArityException.
(define (register-inherited-methods! class invoke rows)
  (let ((h (make-hashtable string-hash string=?)))
    (hashtable-set! h "invoke" invoke)
    (for-each (lambda (p) (hashtable-set! h (car p) (cdr p))) (abs-by-arity rows))
    (hashtable-set! apc-tables class h)))
;; Memoized by the proxy's interned protos list, as apm-proxy? is.
(define apc-memo (make-weak-eq-hashtable))
(define apc-mu (make-mutex))
(define (apc-table protos)
  (let ((t (hashtable-ref apc-memo protos 'none)))
    (if (eq? t 'none)
        ;; the first name alone can be a class
        (let ((t (and (pair? protos) (hashtable-ref apc-tables (proxy-fqn (car protos)) #f))))
          (jolt-with-mutex apc-mu (hashtable-set! apc-memo protos t))
          t)
        t)))
(set-reify-inherited-hook!
  (lambda (obj name)
    (let ((t (apc-table (jreify-protos obj)))) (and t (hashtable-ref t name #f)))))

(define (apc-call self name . args) (apply jolt-invoke (reify-method-ref self name) self args))
(define (apc-count self) (jnum->exact (apc-call self "count")))

;; The classes keep two ints per instance, _hash and _hasheq. Store them beside
;; the proxy's methods, never in the shared class table. Only inherited methods
;; consult them: an override runs on every call. Zero is the JVM's cache miss.
(define apc-hashes-key "/hashes")
(define (apc-hashes self)
  ;; The low-level make-reified entry skips the proxy constructor. Keep its
  ;; uncached behavior if given the same class name.
  (or (reify-method-ref self apc-hashes-key) (vector 0 0)))
(define (apc-cached-hash slot compute)
  (lambda (self)
    (let* ((hashes (apc-hashes self))
           (h (vector-ref hashes slot)))
      (if (fxzero? h)
          (let ((h (compute self)))
            (vector-set! hashes slot h)
            h)
          h))))

;; The generic reify hash arm resolves the method twice. Read the inherited
;; hasheq directly on a hit. Only the inherited method ever fills this slot.
(register-hash-arm!
  (lambda (x) (and (jreify? x) (not (pair? (car (jreify-methods x))))
                   (apc-table (jreify-protos x))))
  (lambda (x)
    (let ((h (vector-ref (apc-hashes x) 1)))
      (if (fxzero? h) (call-declared-hash (reify-method-ref x "hasheq") x) h))))

(define (apc-uoe name argc) (list name argc (lambda _ (throw-jvm 'UnsupportedOperationException jolt-nil))))
(define (apc-render open self close)
  (string-append open (jolt-str-join-sep (map jolt-pr-readable (seq->list (apc-call self "seq"))) " ") close))
;; java.util.Collection, read-only, over count and seq
(define apc-collection-rows
  (list
    (list "size" 0 (lambda (self) (apc-call self "count")))
    (list "isEmpty" 0 (lambda (self) (eqv? 0 (apc-count self))))
    (list "containsAll" 1
          (lambda (self c)
            (for-all (lambda (x) (jolt-truthy? (apc-call self "contains" x))) (seq->list (jolt-seq c)))))
    (list "toArray" 0 (lambda (self) (cd-to-array (seq->list (apc-call self "seq")) '())))
    (list "toArray" 1 (lambda (self a) (cd-to-array (seq->list (apc-call self "seq")) (list a))))
    (apc-uoe "add" 1) (apc-uoe "remove" 1) (apc-uoe "addAll" 1) (apc-uoe "clear" 0)
    (apc-uoe "retainAll" 1) (apc-uoe "removeAll" 1)))

;; ---- APersistentVector -------------------------------------------------------
(define (apv-index k) (and (number? k) (exact? k) (integer? k) k))    ; Util.isInteger
(define (apv-key k)
  (or (apv-index k) (throw-jvm 'IllegalArgumentException "Key must be integer")))
(define (apv-in? self i) (and (>= i 0) (< i (apc-count self))))
(define (apv-nth self i) (apc-call self "nth" (->num i)))
(define (apv-val-at self k d)
  (let ((i (apv-index k))) (if (and i (apv-in? self i)) (apv-nth self i) d)))
;; APersistentVector$Seq and $RSeq read an element as the walk reaches it
(define (apv-seq self i)
  (if (< i (apc-count self))
      (cseq-lazy (apv-nth self i) (lambda () (apv-seq self (fx+ i 1))))
      jolt-nil))
(define (apv-rseq self i)
  (if (fx>=? i 0)
      (cseq-lazy (apv-nth self i) (lambda () (apv-rseq self (fx- i 1))))
      jolt-nil))
;; Walk nth from the front, as both methods do, without building a vector.
(define (apv-hash self hasheq?)
  (let ((count (reify-method-ref self "count"))
        (nth (reify-method-ref self "nth")))
    (let loop ((i 0) (h 1))
      (if (fx<? i (jnum->exact (jolt-invoke1 count self)))
          (let* ((x (jolt-invoke2 nth self i))
                 (v (if hasheq? (jolt-hasheq x) (jolt-java-hashcode x))))
            (loop (fx+ i 1) (i32 (+ (* 31 h) v))))
          (if hasheq? (mix-coll-hash h i) h)))))
;; doEquals / doEquiv: a vector, a List or a Sequential with the same elements
(define (apv-equal? self o same?)
  (or (eq? self o)
      (and (or (apm-instance? "clojure.lang.IPersistentVector" o)
               (apm-instance? "java.util.List" o)
               (apm-instance? "clojure.lang.Sequential" o))
           (let ((n (apc-count self)))
             (let loop ((i 0) (s (jolt-seq o)))
               (cond ((jolt-nil? s) (fx=? i n))
                     ((fx=? i n) #f)
                     ((same? (apv-nth self i) (jolt-first s)) (loop (fx+ i 1) (jolt-next s)))
                     (else #f)))))))
(define (apv-index-of self x from step)
  (let ((n (apc-count self)))
    (let loop ((i from))
      (cond ((or (fx<? i 0) (fx>=? i n)) -1)
            ((jolt=2 (apv-nth self i) x) i)
            (else (loop (fx+ i step)))))))
(define (apv-compare self o)
  (unless (apm-instance? "clojure.lang.IPersistentVector" o)
    (jolt-cast-throw o "clojure.lang.IPersistentVector"))
  (let ((n (apc-count self)) (m (jnum->exact (jolt-count o))))
    (cond ((< n m) -1)
          ((> n m) 1)
          (else (let loop ((i 0))
                  (if (fx=? i n)
                      0
                      (let ((c (jolt-compare (apv-nth self i) (jolt-nth o i))))
                        (if (eqv? c 0) (loop (fx+ i 1)) c))))))))
(register-inherited-methods! "clojure.lang.APersistentVector"
  (lambda (self . args)
    (jolt-check-arity-1 (compiler-demunge (jolt-class-label self)) (length args))
    (apv-nth self (apv-key (car args))))
  (append
    (list
      (abs-stub "count" 0) (abs-stub "nth" 1) (abs-stub "cons" 1) (abs-stub "assocN" 2)
      (abs-stub "empty" 0) (abs-stub "pop" 0)
      (list "nth" 2 (lambda (self i d)
                      (let ((i (jnum->exact i))) (if (apv-in? self i) (apv-nth self i) d))))
      (list "toString" 0 (lambda (self) (apc-render "[" self "]")))
      (list "seq" 0 (lambda (self) (apv-seq self 0)))
      (list "rseq" 0 (lambda (self) (apv-rseq self (fx- (apc-count self) 1))))
      (list "equals" 1 (lambda (self o) (apv-equal? self o objects-equals?)))
      (list "equiv" 1 (lambda (self o) (apv-equal? self o jolt=2)))
      (list "hashCode" 0 (apc-cached-hash 0 (lambda (self) (apv-hash self #f))))
      (list "hasheq" 0 (apc-cached-hash 1 (lambda (self) (apv-hash self #t))))
      (list "get" 1 (lambda (self i) (apc-call self "nth" i)))
      (list "indexOf" 1 (lambda (self x) (->num (apv-index-of self x 0 1))))
      (list "lastIndexOf" 1 (lambda (self x) (->num (apv-index-of self x (fx- (apc-count self) 1) -1))))
      (list "contains" 1 (lambda (self x) (fx>=? (apv-index-of self x 0 1) 0)))
      (list "subList" 2 (lambda (self from to) (jolt-subvec self from to)))
      (apc-uoe "set" 2) (apc-uoe "add" 2) (apc-uoe "addAll" 2)
      (list "iterator" 0 (lambda (self) (make-jiterator (apv-seq self 0))))
      (list "peek" 0 (lambda (self)
                       (let ((n (apc-count self))) (if (> n 0) (apv-nth self (- n 1)) jolt-nil))))
      (list "containsKey" 1 (lambda (self k) (let ((i (apv-index k))) (and i (apv-in? self i)))))
      (list "entryAt" 1 (lambda (self k)
                          (let ((i (apv-index k)))
                            (if (and i (apv-in? self i)) (make-map-entry k (apv-nth self i)) jolt-nil))))
      (list "assoc" 2 (lambda (self k v) (apc-call self "assocN" (->num (apv-key k)) v)))
      (list "valAt" 1 (lambda (self k) (apc-call self "valAt" k jolt-nil)))
      (list "valAt" 2 apv-val-at)
      (list "length" 0 (lambda (self) (apc-call self "count")))
      (list "compareTo" 1 apv-compare))
    apc-collection-rows
    ;; List's and Collection's defaults: iterator, listIterator, forEach, stream …
    abs-list-rows))
(define (apv-proxy? x)
  (and (jreify? x) (not (jreify-delegate x))
       (let ((t (apc-table (jreify-protos x))))
         (and t (eq? t (hashtable-ref apc-tables "clojure.lang.APersistentVector" #f))))))
(register-compare-arm! (lambda (a b) (and (or (apv-proxy? a) (apv-proxy? b))
                                          (apm-instance? "clojure.lang.IPersistentVector" a)))
  (lambda (a b)
    (if (jreify? a)
        (jnum->exact (apc-call a "compareTo" b))
        (- (apv-compare b a)))))

;; ---- APersistentSet ----------------------------------------------------------
;; The constructor's one argument, the map the class keeps its elements in, is
;; held as a method no body can name (make-proxy, proxy.ss).
(define aps-impl-key "clojure.lang.APersistentSet/impl")
(define (aps-impl self)
  (let ((m (reify-method-ref self aps-impl-key)))
    (if (jolt-nil? m) (throw-jvm 'NullPointerException jolt-nil) m)))
(define (aps-keys self) (jolt-keys (reify-method-ref self aps-impl-key)))
(set! proxy-ctor-methods-hook
  (lambda (names args)
    (let ((class (and (pair? names) (proxy-fqn (car names)))))
      (cond ((equal? class "clojure.lang.APersistentVector")
             (list (cons apc-hashes-key (vector 0 0))))
            ((equal? class "clojure.lang.APersistentSet")
             (unless (and (pair? args) (null? (cdr args))
                          (or (jolt-nil? (car args)) (apm-instance? "clojure.lang.IPersistentMap" (car args))))
               (throw-jvm 'IllegalArgumentException
                          "No matching ctor found for class clojure.lang.APersistentSet"))
             (list (cons aps-impl-key (car args)) (cons apc-hashes-key (vector 0 0))))
            (else '())))))
;; setEquals asks for each of the other's elements, equiv too
(define (aps-equal? self o)
  (or (eq? self o)
      (and (apm-instance? "java.util.Set" o)
           (eqv? (jnum->exact (jolt-count o)) (apc-count self))
           (for-all (lambda (x) (jolt-truthy? (apc-call self "contains" x))) (seq->list (jolt-seq o))))))
;; APersistentSet.hashCode walks seq, whereas Murmur3.hashUnordered asks for
;; the iterator. A proxy can implement them independently.
(define (aps-hashcode self)
  (let loop ((s (jolt-seq (apc-call self "seq"))) (h 0))
    (if (jolt-nil? s) h
        (let ((v (jolt-java-hashcode (seq-first s))))
          (loop (seq-step s) (add32 h v))))))
(define (aps-hasheq self)
  ;; Consume the iterator itself: iterator-seq leaves a jiterator unadvanced.
  (let* ((it (apc-call self "iterator"))
         (more? (if (jiterator? it) rd-iterator-has-next? (iterator-seq-method it "hasNext")))
         (next (if (jiterator? it) rd-iterator-next (iterator-seq-method it "next"))))
    (let loop ((n 0) (h 0))
      (if (jolt-truthy? (more? it))
          (loop (fx+ n 1) (add32 h (jolt-hasheq (next it))))
          (mix-coll-hash h n)))))
(register-inherited-methods! "clojure.lang.APersistentSet"
  (lambda (self . args)
    (jolt-check-arity-1 (compiler-demunge (jolt-class-label self)) (length args))
    (apc-call self "get" (car args)))
  (append
    (list
      (abs-stub "cons" 1) (abs-stub "disjoin" 1) (abs-stub "empty" 0)
      (list "toString" 0 (lambda (self) (apc-render "#{" self "}")))
      (list "contains" 1 (lambda (self k) (jolt-truthy? (jolt-contains? (aps-impl self) k))))
      (list "get" 1 (lambda (self k) (jolt-get (aps-impl self) k)))
      (list "count" 0 (lambda (self) (jolt-count (aps-impl self))))
      (list "seq" 0 aps-keys)
      (list "iterator" 0 (lambda (self) (make-jiterator (jolt-keys (aps-impl self)))))
      (list "equals" 1 aps-equal?)
      (list "equiv" 1 aps-equal?)
      (list "hashCode" 0 (apc-cached-hash 0 aps-hashcode))
      (list "hasheq" 0 (apc-cached-hash 1 aps-hasheq)))
    apc-collection-rows
    abs-set-rows))
