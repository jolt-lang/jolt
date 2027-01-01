;; A proxy over clojure.lang.APersistentMap.
;;
;; (proxy [clojure.lang.APersistentMap] [] (count [] …) (seq [] …) (valAt …) …)
;; extends the class on the JVM. The body writes IPersistentMap's abstract
;; methods and inherits the rest of APersistentMap.java: equality and hashing
;; over seq, conj through assoc, invoke through valAt, toString through the
;; printer, and the read-only java.util.Map view. jolt has no constructor for an
;; abstract class, so the proxy is a bare reify of the class's name. As with
;; java.util's abstract classes (jutil-coll-views.ss), the table registered
;; below IS the inheritance. Each method runs against the proxy, so its calls
;; back into count / seq / valAt / assoc reach the proxy's own.
;;
;; The arms after it make the proxy the map it is to clojure.core: count,
;; contains?, assoc, dissoc, conj, empty, =, hash, str, pr, calling it, and
;; map? (which associative?, counted? and ifn? derive from). get, seq, keys and
;; vals already reach a reify's written valAt and seq.
;;
;; One departure: keySet / values / entrySet are snapshots built from seq, where
;; the JVM's are live views over iterator(). A proxy that writes seq and not
;; iterator gets an answer here where the JVM raises UnsupportedOperationException.

(define apm-class "clojure.lang.APersistentMap")

;; A reify (no base instance) whose declared classes include APersistentMap.
;; Memoized by the reify's interned protos list, as abs-proxy-kind is.
(define apm-kind-memo (make-weak-eq-hashtable))
(define apm-kind-mu (make-mutex))
(define (apm-proxy? x)
  (and (jreify? x) (not (jreify-delegate x))
       (let* ((ps (jreify-protos x))
              (k (hashtable-ref apm-kind-memo ps 'none)))
         (if (eq? k 'none)
             (let ((k (and (member apm-class (jreify-host-tags x)) #t)))
               (jolt-with-mutex apm-kind-mu (hashtable-set! apm-kind-memo ps k))
               k)
             k))))

;; a method of the proxy by name: the one it writes, else the table's below.
;; Called directly, not through record-method-dispatch, which answers a
;; collection-named member (.count, .containsKey) of a reify through clojure.core
;; -- whose arms below land back here.
(define (apm-call self name . args)
  (cond ((reify-method-ref self name) => (lambda (m) (apply jolt-invoke m self args)))
        ((abstract-class-method self name) => (lambda (m) (apply m self args)))
        (else (record-method-dispatch self name (if (null? args) jolt-nil (list->cseq args))))))
(define (apm-entries self) (seq->list (jolt-seq (apm-call self "seq"))))
(define (apm-entry-kv e)
  (or (map-entry-kv e)
      (throw-jvm 'ClassCastException
                 (string-append "class " (jolt-class-label e) " cannot be cast to class java.util.Map$Entry"))))
(define (apm-as-map self)
  (fold-left (lambda (m e) (let ((kv (apm-entry-kv e))) (jolt-assoc m (car kv) (cdr kv))))
             (jolt-hash-map) (apm-entries self)))
(define (apm-uoe . _) (throw-jvm 'UnsupportedOperationException jolt-nil))
(define (apm-instance? cls x) (jolt-truthy? (instance-check (jolt-symbol #f cls) x)))

;; APersistentMap.cons: an entry or a [k v] pair is one assoc; anything else is
;; seq'd and each of its entries assoc'd in turn. Only the first assoc is
;; necessarily the proxy's own: what it returns is whatever map assoc made.
(define (apm-cons self o)
  (cond ((jolt-host-entry o) => (lambda (kv) (jolt-assoc1 self (car kv) (cdr kv))))
        ((pvec? o)
         (unless (eqv? (pvec-count o) 2)
           (throw-jvm 'IllegalArgumentException "Vector arg to map conj must be a pair"))
         (jolt-assoc1 self (jolt-nth o 0) (jolt-nth o 1)))
        (else (fold-left (lambda (m e) (let ((kv (apm-entry-kv e))) (jolt-assoc1 m (car kv) (cdr kv))))
                         self (seq->list (jolt-seq o))))))

;; APersistentMap.mapEquals (equals, Util.equals on the values) and equiv
;; (Util.equiv, and an IPersistentMap without MapEquivalence, such as a record,
;; is never equivalent).
(define (apm-equal? self o same?)
  (cond ((eq? self o) #t)
        ((not (apm-instance? "java.util.Map" o)) #f)
        ((not (eqv? (jolt-count o) (jnum->exact (apm-call self "count")))) #f)
        (else (for-all (lambda (e)
                         (let ((kv (apm-entry-kv e)))
                           (and (jolt-contains? o (car kv))
                                (same? (cdr kv) (jolt-get o (car kv))))))
                       (apm-entries self)))))
(define (apm-equiv self o)
  (and (not (and (apm-instance? "clojure.lang.IPersistentMap" o)
                 (not (apm-instance? "clojure.lang.MapEquivalence" o))))
       (apm-equal? self o jolt=2)))

;; RT.printString: a map's printed form, in the proxy's own seq order
(define (apm-render self elem)
  (string-append "{"
                 (jolt-str-join-sep (map (lambda (e) (let ((kv (apm-entry-kv e)))
                                                       (string-append (elem (car kv)) " " (elem (cdr kv)))))
                                         (apm-entries self))
                                    ", ")
                 "}"))

(define (apm-stub name argc)
  ;; an abstract method the proxy does not write: Clojure's proxy raises UOE
  (list name argc (lambda (self . _) (throw-jvm 'UnsupportedOperationException name))))
(define apm-rows
  (list
    ;; IPersistentMap's abstract methods. iterator is left out: the seqable
    ;; check asks the table for one, and a stub there would shadow a written seq.
    (apm-stub "count" 0) (apm-stub "seq" 0) (apm-stub "valAt" 1) (apm-stub "valAt" 2)
    (apm-stub "entryAt" 1) (apm-stub "containsKey" 1) (apm-stub "assoc" 2)
    (apm-stub "assocEx" 2) (apm-stub "without" 1) (apm-stub "empty" 0)
    ;; what APersistentMap writes
    (list "toString" 0 (lambda (self) (apm-render self jolt-pr-readable)))
    (list "cons" 1 apm-cons)
    (list "equals" 1 (lambda (self o) (apm-equal? self o objects-equals?)))
    (list "equiv" 1 apm-equiv)
    (list "hashCode" 0 (lambda (self) (->num (jolt-java-hashcode (apm-as-map self)))))
    (list "hasheq" 0 (lambda (self) (jolt-hash (apm-as-map self))))
    (list "invoke" 1 (lambda (self k) (apm-call self "valAt" k)))
    (list "invoke" 2 (lambda (self k nf) (apm-call self "valAt" k nf)))
    ;; java.util.Map, read-only
    (list "get" 1 (lambda (self k) (apm-call self "valAt" k)))
    (list "size" 0 (lambda (self) (apm-call self "count")))
    (list "isEmpty" 0 (lambda (self) (eqv? 0 (jnum->exact (apm-call self "count")))))
    (list "containsValue" 1 (lambda (self v)
                              (and (exists (lambda (e) (objects-equals? v (cdr (apm-entry-kv e))))
                                           (apm-entries self))
                                   #t)))
    (list "keySet" 0 (lambda (self) (apply jolt-hash-set (map (lambda (e) (car (apm-entry-kv e))) (apm-entries self)))))
    (list "values" 0 (lambda (self) (list->cseq (map (lambda (e) (cdr (apm-entry-kv e))) (apm-entries self)))))
    (list "entrySet" 0 (lambda (self) (apply jolt-hash-set (apm-entries self))))
    (list "clear" 0 apm-uoe)
    (list "put" 2 apm-uoe)
    (list "putAll" 1 apm-uoe)
    (list "remove" 1 apm-uoe)))
(register-abstract-methods! apm-class (abs-by-arity apm-rows))
(register-abstract-methods! "APersistentMap" (abs-by-arity apm-rows))

;; ---- clojure.core over the proxy ---------------------------------------------
(register-count-arm! apm-proxy? (lambda (x) (jnum->exact (apm-call x "count"))))
(register-contains-arm! apm-proxy? (lambda (x k) (jolt-truthy? (apm-call x "containsKey" k))))
(register-conj-arm! apm-proxy? (lambda (x o) (apm-call x "cons" o)))
(register-empty-coll-arm! apm-proxy? (lambda (x) (apm-call x "empty")))
(register-invoke-arm! apm-proxy? (lambda (f args) (apply apm-call f "invoke" args)))
(register-eq-arm-last! (lambda (a b) (or (apm-proxy? a) (apm-proxy? b)))
  (lambda (a b) (if (apm-proxy? a) (apm-equiv a b) (apm-equiv b a))))
;; not -last: once map? is true, jolt-hasheq's fallback asks a map for .hasheq,
;; which the interop table answers with jolt-hasheq again
(register-hash-arm! apm-proxy? (lambda (x) (jnum->exact (apm-call x "hasheq"))))
(register-str-render! apm-proxy? (lambda (x) (apm-call x "toString")))
(register-pr-str-arm! apm-proxy? (lambda (x) (apm-render x jolt-pr-str)))
(register-pr-readable-arm! apm-proxy? (lambda (x) (apm-render x jolt-pr-readable)))
(register-pr-stream-arm! apm-proxy?
  (lambda (p x)
    (if (jolt-print-hash?)
        (put-string p "#")
        (with-deeper-print (pr-entries-to! p (jolt-seq (apm-call x "seq")))))))
(register-map-pred-arm! apm-proxy?)
(def-var! "clojure.core" "map?" jolt-map?)

(define %apm-assoc1 jolt-assoc1)
(set! jolt-assoc1 (lambda (coll k v)
  (if (apm-proxy? coll) (apm-call coll "assoc" k v) (%apm-assoc1 coll k v))))
;; dissoc: the first key is the proxy's own without; what that returns takes the rest
(define (apm-dissoc-many coll ks)
  (fold-left (lambda (m k) (if (apm-proxy? m) (apm-call m "without" k) (jolt-dissoc2 m k))) coll ks))
(define %apm-dissoc jolt-dissoc)
(set! jolt-dissoc (dissoc-override apm-proxy? apm-dissoc-many %apm-dissoc))
(define %apm-dissoc2 jolt-dissoc2)
(set! jolt-dissoc2 (lambda (coll k)
  (if (apm-proxy? coll) (apm-call coll "without" k) (%apm-dissoc2 coll k))))
;; get is valAt(k), or valAt(k, notFound) given a default, as RT.get asks an
;; ILookup. An explicit nil default is jolt-get-nil-default's.
(register-get-arm! apm-proxy?
  (lambda (x k d)
    (if (jolt-nil? d) (apm-call x "valAt" k) (apm-call x "valAt" k d))))

;; (.method proxy …): the proxy's own method, else what APersistentMap writes,
;; ahead of the dot-form arm. That arm takes any map? receiver and answers
;; collection-named members through clojure.core, so (.empty p) would be the
;; generic empty and (.hashCode p) would come back through hasheq's map path.
(define arm-priority-apm 28)
(register-method-arm! arm-priority-apm
  (lambda (obj name rest)
    (if (apm-proxy? obj)
        (let ((args (method-rest-args->list rest)))
          (cond ((reify-method-ref obj name) => (lambda (m) (apply jolt-invoke m obj args)))
                ((abstract-class-method obj name) => (lambda (m) (apply m obj args)))
                (else 'pass)))
        'pass)))
