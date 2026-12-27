;; A host-object method call site caches what the host-type arm resolved.
;;
;; An unhinted (.size q) on a jhost (a queue, an executor, a ByteBuffer…) walked
;; every arm ahead of the host-type arm, each answering 'pass, then hashed the
;; tag and the method name: ~120 ns before .size read one slot, and an argument
;; vector per call. The site (host-static.ss jolt-host-site-call0..3) keeps the
;; tag and procedure the host-type arm resolved, and answers a later call on that
;; tag directly. It fills only when that arm is the one that answered, and a hit
;; also requires the arm list and the method tables to be the ones it filled
;; under, so a new arm or a re-registered method is seen at once.
;;   chez --script test/chez/jhost-method-site-test.ss
(import (chezscheme))
(load "host/chez/rt.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (failure thunk)
  (guard (e (#t (record-method-dispatch (jolt-unwrap-throw e) "getMessage" jolt-nil))) (thunk) #f))

(define lbq (make-abq* "lbq" lbq-unbounded-capacity))
(define abq (make-abq* "abq" 4))
(record-method-dispatch lbq "offer" (jolt-vector 1))
(record-method-dispatch lbq "offer" (jolt-vector 2))

(printf "== a cached call answers what dispatch answers ==\n")
(define s-size (jolt-host-site-make))
(ok "first call (fills)" (= 2 (jolt-host-site-call0 s-size lbq "size")))
(ok "second call (hit)" (= 2 (jolt-host-site-call0 s-size lbq "size")))
(ok "the site filled" (unbox s-size))
(define s-peek (jolt-host-site-make))
(ok "a 0-arg method returning an element" (= 1 (jolt-host-site-call0 s-peek lbq "peek")))
(define s-offer (jolt-host-site-make))
(ok "a 1-arg method" (eq? #t (jolt-host-site-call1 s-offer abq "offer" 9)))
(ok "and again on the cached site" (eq? #t (jolt-host-site-call1 s-offer abq "offer" 8)))
(ok "which really enqueued" (= 2 (record-method-dispatch abq "size" jolt-nil)))

(printf "\n== one site, many receivers ==\n")
(define s-poly (jolt-host-site-make))
(ok "lbq" (= 2 (jolt-host-site-call0 s-poly lbq "size")))
(ok "abq through the same site" (= 2 (jolt-host-site-call0 s-poly abq "size")))
(ok "a string through the same site" (= 3 (jolt-host-site-call0 s-poly "abc" "length")))
(ok "lbq again" (= 2 (jolt-host-site-call0 s-poly lbq "size")))
(ok "nil is the dispatcher's NullPointerException"
    (equal? (failure (lambda () (jolt-host-site-call0 s-poly jolt-nil "size")))
            (failure (lambda () (record-method-dispatch jolt-nil "size" jolt-nil)))))
(define s-arity (jolt-host-site-make))
(ok "a wrong arity is the dispatcher's miss"
    (let ((m (failure (lambda () (jolt-host-site-call1 s-arity lbq "size" 1)))))
      (and m (equal? m (failure (lambda () (record-method-dispatch lbq "size" (jolt-vector 1))))))))
(ok "and leaves the site empty" (not (unbox s-arity)))

(printf "\n== a cached site sees what is registered after it ==\n")
(define s-redef (jolt-host-site-make))
(jolt-host-site-call0 s-redef lbq "isEmpty")
(jolt-host-site-call0 s-redef lbq "isEmpty")
(register-host-methods! "abq" (list (cons "isEmpty" (lambda (self) 'replaced))))
(ok "a re-registered method answers at a filled site"
    (eq? 'replaced (jolt-host-site-call0 s-redef lbq "isEmpty")))

(printf "\n== a hit allocates nothing ==\n")
(define fresh (make-abq* "lbq" lbq-unbounded-capacity))
(define s-alloc (jolt-host-site-make))
(define n 200000)
(define (bytes-per thunk)
  (thunk)
  (let ((b0 (sstats-bytes (statistics))))
    (do ((i 0 (fx+ i 1))) ((fx= i n)) (thunk))
    (quotient (- (sstats-bytes (statistics)) b0) n)))
(define size-bytes (bytes-per (lambda () (jolt-host-site-call0 s-alloc fresh "size"))))
(printf "bytes per cached (.size q): ~a\n" size-bytes)
(ok "a cached 0-arg call allocates nothing beyond the method" (= size-bytes 0))

(printf "\n== declared methods on a deftype ==\n")
(define node-tag "user.SiteNode")
(define node-desc (make-jrdesc node-tag (list (keyword #f "label") (keyword #f "cost"))))
(define node-a (make-jrec2 node-desc jolt-nil 0 jolt-nil "a" 4000000000))
(define node-b (make-jrec2 node-desc jolt-nil 0 jolt-nil "b" 4294967297))
(define s-hash (jolt-host-site-make))
(define s-heq (jolt-host-site-make))
(define (node-hash x) (jolt-host-site-call0 s-hash x "hashCode"))
(define (node-heq x) (jolt-host-site-call0 s-heq x "hasheq"))
(ok "without a declaration hashCode keeps its identity fallback"
    (and (= (node-hash node-a) (jolt-identity-hasheq node-a)) (not (unbox s-hash))))
(ok "no toString declaration" (not (str-tostring-hook node-a)))
(register-protocol-method node-tag "Object" "toString" (lambda (x) (jrec2-f0 x)))
(register-protocol-method node-tag "Object" "hashCode" (lambda (x) (jrec2-f1 x)))
(register-protocol-method node-tag "clojure.lang.IHashEq" "hasheq" (lambda (x) (jrec2-f1 x)))
(register-protocol-method node-tag "Other" "hashCode" (lambda (x arg) arg))
(ok "a same-named method with arguments keeps its result intact"
    (= 4000000000 (jolt-host-site-call1 (jolt-host-site-make) node-a "hashCode" 4000000000)))
(ok "str sees a new declaration and reads each receiver"
    (and (equal? "a" (jolt-str node-a)) (equal? "b" (jolt-str node-b))))
(ok "hashCode narrows to int on both fill and hit"
    (and (= -294967296 (node-hash node-a)) (unbox s-hash) (= 1 (node-hash node-b))))
(ok "hasheq narrows to int on both fill and hit"
    (and (= 1 (node-heq node-b)) (unbox s-heq) (= -294967296 (node-heq node-a))))
(ok "a warm str and hashCode allocate nothing beyond their methods"
    (zero? (bytes-per (lambda () (jolt-str node-a) (node-hash node-a)))))
(register-protocol-method node-tag "Object" "toString" (lambda (x) "changed"))
(register-protocol-method node-tag "Object" "hashCode" (lambda (x) 42))
(ok "replacing the methods invalidates both caches"
    (and (equal? "changed" (jolt-str node-a)) (= 42 (node-hash node-a))))

(printf "\n== persistent collection methods ==\n")
(define s-val (jolt-host-site-make))
(define k (keyword #f "k"))
(define m (jolt-hash-map k 42 jolt-nil #f "nil" jolt-nil))
(define (lookup obj key) (jolt-host-site-call1 s-val obj "valAt" key))
(ok "a map lookup fills the site" (and (= 42 (lookup m k)) (unbox s-val)))
(ok "a missing key returns nil" (jolt-nil? (lookup m "missing")))
(ok "a stored nil returns nil" (jolt-nil? (lookup m "nil")))
(ok "a nil key can map to false" (eq? #f (lookup m jolt-nil)))
(ok "a different map supplies its own value" (= 7 (lookup (jolt-hash-map k 7) k)))
(ok "a vector at the same site still indexes" (= 9 (lookup (jolt-vector 9) 0)))
(ok "a set at the same site still rejects valAt"
    (let* ((s (jolt-hash-set k)) (msg (failure (lambda () (lookup s k)))))
      (and msg (equal? msg (failure (lambda () (record-method-dispatch s "valAt" (jolt-vector k))))))))
(ok "a different one-argument map method still dispatches"
    (eq? #t (jolt-host-site-call1 (jolt-host-site-make) m "containsKey" k)))
(define s-default (jolt-host-site-make))
(ok "valAt with a default fills the site and distinguishes missing keys"
    (and (= 8 (jolt-host-site-call2 s-default m "valAt" "missing" 8))
         (jolt-nil? (jolt-host-site-call2 s-default m "valAt" "nil" 8))
         (unbox s-default)))
(define s-assoc (jolt-host-site-make))
(ok "assoc fills the site and updates the requested map"
    (and (= 9 (jolt-get (jolt-host-site-call2 s-assoc m "assoc" k 9) k))
         (= 5 (jolt-get (jolt-host-site-call2 s-assoc m "assoc" k 5) k))
         (= 42 (jolt-get m k))
         (unbox s-assoc)))
(define v (jolt-vector jolt-nil #f))
(define s-count (jolt-host-site-make))
(define s-nth (jolt-host-site-make))
(define s-nth-default (jolt-host-site-make))
(define (at obj i) (jolt-host-site-call1 s-nth obj "nth" i))
(ok "vector count fills the site and reads the current receiver"
    (and (= 2 (jolt-host-site-call0 s-count v "count")) (unbox s-count)
         (= 1 (jolt-host-site-call0 s-count (jolt-vector 0) "count"))
         (= 3 (jolt-host-site-call0 s-count m "count"))))
(ok "vector nth fills the site and preserves nil and false"
    (and (jolt-nil? (at v 0)) (unbox s-nth) (eq? #f (at v 1))))
(ok "cached nth keeps the bounds exception"
    (guard (e (#t (string=? "java.lang.IndexOutOfBoundsException" (jolt-class-name (jolt-unwrap-throw e)))))
      (at v 2) #f))
(ok "nth with a default distinguishes a missing index from a stored nil"
    (and (= 42 (jolt-host-site-call2 s-nth-default v "nth" 2 42)) (unbox s-nth-default)
         (jolt-nil? (jolt-host-site-call2 s-nth-default v "nth" 0 42))))
(ok "a cached vector nth allocates no argument vector" (= 0 (bytes-per (lambda () (at v 1)))))
(define s-cons (jolt-host-site-make))
(ok "cons fills the site and appends to the vector"
    (and (jolt= (jolt-host-site-call1 s-cons v "cons" 9) (jolt-vector jolt-nil #f 9))
         (jolt= (jolt-host-site-call1 s-cons v "cons" 5) (jolt-vector jolt-nil #f 5))
         (unbox s-cons)))
(ok "cons at the same site still prepends to a list"
    (jolt= (jolt-host-site-call1 s-cons (jolt-list 1) "cons" 2) (jolt-list 2 1)))
(define s-iter (jolt-host-site-make))
(define s-has (jolt-host-site-make))
(define s-next (jolt-host-site-make))
(define it (jolt-host-site-call0 s-iter v "iterator"))
(define (has-next obj) (jolt-host-site-call0 s-has obj "hasNext"))
(define (next-value obj) (jolt-host-site-call0 s-next obj "next"))
(ok "the vector iterator fills the site and starts at the first element"
    (let* ((available (has-next it)) (value (next-value it)))
      (and available (jolt-nil? value) (unbox s-iter) (unbox s-has) (unbox s-next))))
(ok "cached calls see the current cursor and preserve false"
    (and (has-next it) (eq? #f (next-value it)) (eq? #f (has-next it))))
(ok "next on an exhausted iterator keeps the dispatcher's exception"
    (let ((msg (failure (lambda () (next-value it)))))
      (and msg (equal? msg (failure (lambda () (record-method-dispatch it "next" jolt-nil)))))))
(ok "a second vector iterator has an independent cursor"
    (let ((other (jolt-host-site-call0 s-iter v "iterator")))
      (and (has-next other) (jolt-nil? (next-value other)) (eq? #f (has-next it)))))
(define val-bytes (bytes-per (lambda () (lookup m k))))
(printf "bytes per cached (.valAt m k): ~a\n" val-bytes)
(ok "a cached keyword lookup allocates nothing" (= val-bytes 0))

(printf "\n== a (.f x) that reads a deftype's field ==\n")
(define hs-ctor (make-deftype-ctor (jolt-symbol #f "HsT")
                                   (jolt-vector (keyword #f "e") (keyword #f "f"))
                                   (jolt-vector jolt-nil jolt-nil)))
(define hs (jolt-invoke hs-ctor 1 'held))
(define s-field (jolt-host-site-make))
(ok "a field read answers the field" (eq? 'held (jolt-host-site-call0 s-field hs "f")))
(ok "and fills the site" (unbox s-field))
(define field-walks 0)
(define walk-base record-method-dispatch-base)
(set! record-method-dispatch-base
  (lambda args (set! field-walks (+ 1 field-walks)) (apply walk-base args)))
(ok "a filled site reads without the by-name walk"
    (and (eq? 'held (jolt-host-site-call0 s-field hs "f")) (= 0 field-walks)))
(set! record-method-dispatch-base walk-base)
(define s-field-bytes (bytes-per (lambda () (jolt-host-site-call0 s-field hs "f"))))
(ok "and allocates nothing" (= 0 s-field-bytes))
(ok "a name that is no field still misses"
    (equal? (failure (lambda () (jolt-host-site-call0 (jolt-host-site-make) hs "zz")))
            (failure (lambda () (record-method-dispatch hs "zz" jolt-nil)))))

(printf "\n== earlier dispatch arms keep precedence ==\n")
(define original-method-arms method-dispatch-arms)
(define s-arm (jolt-host-site-make))
(jolt-host-site-call0 s-arm lbq "size")
(register-method-arm! 3
  (lambda (obj name rest)
    (cond ((and (eq? obj node-b) (string=? name "hashCode")) #f)
          ((and (eq? obj lbq) (string=? name "size")) 'from-arm)
          ((and (pvec? obj) (string=? name "cons") (eqv? (jolt-nth rest 0 #f) 5)) 'from-arm)
          (else 'pass))))
(ok "a pass on one receiver cannot hide an earlier arm on another of the same type"
    (and (= 42 (node-hash node-a)) (eq? #f (node-hash node-b))))
(ok "an arm registered ahead of host-type answers at a filled site"
    (eq? 'from-arm (jolt-host-site-call0 s-arm lbq "size")))
(ok "ordinary dispatch lets the earlier arm answer vector cons"
    (eq? 'from-arm (record-method-dispatch v "cons" (jolt-vector 5))))
(ok "the new arm answers at a previously filled vector site"
    (eq? 'from-arm (jolt-host-site-call1 s-cons v "cons" 5)))
(define s-cons-cold (jolt-host-site-make))
(ok "the new arm answers at a cold vector site"
    (eq? 'from-arm (jolt-host-site-call1 s-cons-cold v "cons" 5)))
(ok "the arm can pass on another argument of the same type"
    (jolt= (jolt-host-site-call1 s-cons-cold v "cons" 9) (jolt-vector jolt-nil #f 9)))
(ok "a passed call does not bypass the arm on subsequent calls"
    (eq? 'from-arm (jolt-host-site-call1 s-cons-cold v "cons" 5)))
(set! method-dispatch-arms original-method-arms)

;; through the var, as a program reaches it: class-extensions.ss loads on first
;; use (lazy-shims.ss), so its own definitions are not there before this
((var-deref "jolt.host" "extend-class!") (jolt-class-name m)
  (jolt-hash-map (keyword #f "override") #t
                 (keyword #f "methods") (jolt-hash-map "valAt" (lambda (obj key) 'overridden))))
(ok "a later override wins at the filled site" (eq? 'overridden (lookup m k)))

(printf "\n~a checks, ~a failed\n" total fails)
(exit (if (zero? fails) 0 1))
