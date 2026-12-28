(define (api-kw name) (keyword #f name))
(define (api-map . kvs) (apply jolt-hash-map kvs))
(define (api-vec xs) (apply jolt-vector xs))

(define (api-package name)
  (let loop ((i (fx- (string-length name) 1)))
    (cond ((fx<? i 0) "")
          ((char=? (string-ref name i) #\.) (substring name 0 i))
          (else (loop (fx- i 1))))))

(define (api-public-member-name name)
  (let loop ((i 0))
    (cond ((fx=? i (string-length name)) name)
          ((char=? (string-ref name i) #\() (substring name 0 i))
          (else (loop (fx+ i 1))))))

(define (api-mask-fixed-arities mask limit)
  (let loop ((m mask) (n 0) (acc '()))
    (cond ((or (zero? m) (and limit (fx>=? n limit))) (reverse acc))
          ((bitwise-bit-set? m 0)
           (loop (bitwise-arithmetic-shift-right m 1) (fx+ n 1) (cons n acc)))
          (else (loop (bitwise-arithmetic-shift-right m 1) (fx+ n 1) acc)))))

(define (api-varargs-minimum mask)
  (let ((missing (bitwise-not mask)))
    (let loop ((m missing) (n 0))
      (cond ((zero? m) n)
            ((bitwise-bit-set? m 0)
             (loop (bitwise-arithmetic-shift-right m 1) (fx+ n 1)))
            (else n)))))

(define (api-mask-shape mask self?)
  (let* ((offset (if self? 1 0))
         (shift (lambda (ns)
                  (let loop ((xs ns) (acc '()))
                    (cond ((null? xs) (reverse acc))
                          ((fx>=? (car xs) offset)
                           (loop (cdr xs) (cons (fx- (car xs) offset) acc)))
                          (else (loop (cdr xs) acc)))))))
    (if (fx>=? mask 0)
        (list (shift (api-mask-fixed-arities mask #f)) #f #f)
        (let ((minimum (api-varargs-minimum mask)))
          (list (shift (api-mask-fixed-arities mask minimum)) #t
                (max 0 (fx- minimum offset)))))))

(define (api-procedure-shape f self?)
  (api-mask-shape (procedure-arity-mask f) self?))

(define (api-declared-shape row)
  (if (and row (pair? row) (eq? (car row) 'varargs))
      (list '() #t #f)
      (list (or row '()) #f #f)))

(define (api-origin-rank origin)
  (case origin
    ((shared-default) 0)
    ((native) 1)
    ((registry) 2)
    (else 3)))

(define (api-union-numbers a b)
  (let loop ((xs b) (acc a))
    (if (null? xs)
        acc
        (loop (cdr xs) (if (memv (car xs) acc) acc (cons (car xs) acc))))))

(define (api-varargs-minimum-merge a b)
  (cond ((not a) b)
        ((not b) a)
        (else (min a b))))

(define (api-method-add! methods name static? origin arities varargs varargs-min)
  (let* ((name (api-public-member-name name))
         (key (cons name static?))
         (current (hashtable-ref methods key #f)))
    (if current
        (begin
          (when (> (api-origin-rank origin) (api-origin-rank (vector-ref current 2)))
            (vector-set! current 2 origin))
          (vector-set! current 3 (api-union-numbers (vector-ref current 3) arities))
          (vector-set! current 4 (or (vector-ref current 4) varargs))
          (vector-set! current 5 (api-varargs-minimum-merge (vector-ref current 5)
                                                            varargs-min)))
        (hashtable-set! methods key (vector name static? origin arities varargs varargs-min)))))

(define (api-add-shape! methods name static? origin shape)
  (api-method-add! methods name static? origin (car shape) (cadr shape) (caddr shape)))

(define (api-add-procedure! methods name static? origin f self? declared)
  (api-add-shape! methods name static? origin (api-procedure-shape f self?))
  (api-add-shape! methods name static? origin (api-declared-shape declared)))

(define (api-static-member-table class)
  (lookup-class class-statics-tbl class))

(define (api-add-static-members! methods class)
  (let ((h (api-static-member-table class)))
    (when h
      (let-values (((names values) (hashtable-entries h)))
        (vector-for-each
          (lambda (name f)
            (when (procedure? f)
              (let* ((public-name (api-public-member-name name))
                     (declared (hashtable-ref host-static-arities
                                 (string-append (short-class-name class) "/" public-name) #f)))
                (api-add-procedure! methods name #t 'registry f #f declared))))
          names values)))))

(define (api-add-host-methods! methods class)
  (for-each
    (lambda (tag)
      (for-each
        (lambda (entry)
          (let* ((name (car entry))
                 (declared (hashtable-ref host-method-arities
                             (string-append tag "/" (api-public-member-name name)) #f)))
            (api-add-procedure! methods name #f 'registry (cdr entry) #t declared)))
        (host-method-entries tag)))
    (list-sort string<? (jhost-tags-for-fqn class))))

(define (api-add-default-table! methods class table)
  (for-each
    (lambda (owner)
      (for-each
        (lambda (entry)
          (api-method-add! methods (car entry) #f 'shared-default (list (cadr entry)) #f #f))
        (hashtable-ref table owner '())))
    (cons class (jch-closure class))))

(define (api-add-object-methods! methods class)
  (for-each
    (lambda (row)
      (api-method-add! methods (car row) #f
                       (if (string=? class "java.lang.Object") 'registry 'inherited)
                       (cdr row) #f #f))
    object-method-arities))

(define (api-add-class-methods! methods class)
  (when (string=? class "java.lang.Class")
    (for-each
      (lambda (entry)
        (let* ((name (car entry))
               (declared (hashtable-ref host-method-arities
                           (string-append "class/" (api-public-member-name name)) #f)))
          (api-add-procedure! methods name #f 'registry (cdr entry) #t declared)))
      (host-method-entries "class"))))

(define (api-add-throwable-methods! methods class)
  (when (jch-isa? class "java.lang.Throwable")
    (for-each
      (lambda (row)
        (api-method-add! methods (car row) #f
                         (if (string=? class "java.lang.Throwable") 'registry 'inherited)
                         (cdr row) #f #f))
      throwable-method-arities)))

(define (api-add-native-methods! methods class)
  (cond
    ((string=? class "java.lang.String")
     (let-values (((names masks) (hashtable-entries jolt-string-method-arities)))
       (vector-for-each
         (lambda (name mask)
           (when (not (assoc name jolt-string-delegated-method-arities))
             (api-add-shape! methods name #f 'native (api-mask-shape mask #f))))
         names masks)))
    ((string=? class "java.math.BigDecimal")
     (let-values (((names procs) (hashtable-entries jbd-instance-tbl)))
       (vector-for-each
         (lambda (name f)
           (api-add-procedure! methods name #f 'native f #t #f))
         names procs)))))

(define (api-method-signatures class name static?)
  (let ((rows (filter
                (lambda (row)
                  (and (eq? static? (vector-ref row 1))
                       (if static?
                           (string=? class (vector-ref row 0))
                           (jch-isa? class (vector-ref row 0)))))
                (hashtable-ref method-sigs-tbl name '()))))
    (list-sort
      (lambda (a b)
        (let ((ap (format "~s" (vector-ref a 2)))
              (bp (format "~s" (vector-ref b 2))))
          (or (string<? ap bp)
              (and (string=? ap bp)
                   (string<? (vector-ref a 0) (vector-ref b 0))))))
      (sig-collapse-overrides rows))))

(define (api-proven-signature? class name static? origin row)
  (or static?
      (eq? origin 'native)
      (jolt-truthy?
        (method-instance-overload-entry class name (api-vec (vector-ref row 2))))))

(define (api-signature-map class name static? origin row)
  (api-map (api-kw "declaring-class") (vector-ref row 0)
           (api-kw "params") (api-vec (vector-ref row 2))
           (api-kw "return") (let ((ret (vector-ref row 3))) (if ret ret jolt-nil))
           (api-kw "support") (api-kw (if (api-proven-signature? class name static? origin row)
                                        "signature" "arity"))))

(define (api-method-map class state)
  (let* ((name (vector-ref state 0))
         (static? (vector-ref state 1))
         (origin (vector-ref state 2))
         (signatures (api-method-signatures class name static?))
         (arities (list-sort < (vector-ref state 3)))
         (exact-arities
           (map (lambda (row) (length (vector-ref row 2)))
                (filter (lambda (row) (api-proven-signature? class name static? origin row))
                        signatures)))
         (precision (cond ((null? exact-arities) "arity")
                          ((for-all (lambda (arity) (memv arity exact-arities)) arities) "signature")
                          (else "mixed"))))
    (apply api-map
      (append
        (list (api-kw "name") name
              (api-kw "static?") static?
              (api-kw "arities") (api-vec arities)
              (api-kw "varargs") (vector-ref state 4)
              (api-kw "precision") (api-kw precision)
              (api-kw "signatures") (api-vec (map (lambda (row)
                                                    (api-signature-map class name static? origin row))
                                                  signatures))
              (api-kw "origin") (api-kw (symbol->string origin))
              (api-kw "targets") (api-kw "all"))
        (if (vector-ref state 5)
            (list (api-kw "varargs-min") (vector-ref state 5))
            '())))))

(define (api-methods class)
  (let ((methods (make-hashtable equal-hash equal?)))
    (api-add-class-methods! methods class)
    (api-add-throwable-methods! methods class)
    (api-add-static-members! methods class)
    (api-add-host-methods! methods class)
    (api-add-default-table! methods class cd-default-tbl)
    (api-add-default-table! methods class fi-default-tbl)
    (api-add-native-methods! methods class)
    ;; Every value answers Object's methods, whatever interface it is called
    ;; through. An interface with no member of its own stays type-only: these are
    ;; no evidence that jolt models it.
    (when (or (not (jch-interface? class)) (fx>? (hashtable-size methods) 0)
              (api-static-member-table class))
      (api-add-object-methods! methods class))
    (let ((states (vector->list (hashtable-values methods))))
      (api-vec
        (map (lambda (state) (api-method-map class state))
             (list-sort
               (lambda (a b)
                 (let ((an (vector-ref a 0)) (bn (vector-ref b 0)))
                   (or (string<? an bn)
                       (and (string=? an bn)
                            (not (vector-ref a 1))
                            (vector-ref b 1)))))
               states))))))

(define (api-fields class)
  (let ((h (api-static-member-table class)))
    (if (not h)
        (api-vec '())
        (let-values (((names values) (hashtable-entries h)))
          (let loop ((i 0) (acc '()))
            (if (fx=? i (vector-length names))
                (api-vec
                  (map (lambda (name)
                         (api-map (api-kw "name") name
                                  (api-kw "static?") #t
                                  (api-kw "targets") (api-kw "all")))
                       (list-sort string<? acc)))
                (loop (fx+ i 1)
                      (if (procedure? (vector-ref values i))
                          acc
                          (cons (vector-ref names i) acc)))))))))

(define (api-constructors class)
  (let ((ctor (lookup-class class-ctors-tbl class)))
    (if (procedure? ctor)
        (let ((shape (api-procedure-shape ctor #f)))
          (api-vec
            (list (apply api-map
                    (append
                      (list (api-kw "arities") (api-vec (list-sort < (car shape)))
                            (api-kw "varargs") (cadr shape)
                            (api-kw "precision") (api-kw "arity")
                            (api-kw "signatures") (api-vec '())
                            (api-kw "targets") (api-kw "all"))
                      (if (caddr shape)
                          (list (api-kw "varargs-min") (caddr shape))
                          '()))))))
        (api-vec '()))))

;; The classes whose instance methods the tables above list in full. The rest can
;; also answer one from a dispatch arm (register-method-arm!: File, the boxed
;; numbers, Date, streams), and an arm is a procedure that names no methods, so for
;; them a method with no row is unlisted, which is weaker than unsupported.
(define api-complete-instance-dispatch
  '("java.lang.String" "java.math.BigDecimal"))

(define (api-class-entry class)
  (let* ((constructors (api-constructors class))
         (fields (api-fields class))
         (methods (api-methods class))
         (callable? (or (fx>? (jolt-count constructors) 0)
                        (fx>? (jolt-count fields) 0)
                        (fx>? (jolt-count methods) 0))))
    (api-map (api-kw "name") class
             (api-kw "package") (api-package class)
             (api-kw "kind") (api-kw (cond ((jch-interface? class) "interface")
                                           ((jch-enum? class) "enum")
                                           (else "class")))
             (api-kw "support") (api-kw (if callable? "callable" "type-only"))
             (api-kw "instance-dispatch")
             (api-kw (if (member class api-complete-instance-dispatch) "complete" "partial"))
             (api-kw "supers") (api-vec (list-sort string<? (jch-direct-supers class)))
             (api-kw "constructors") constructors
             (api-kw "fields") fields
             (api-kw "methods") methods)))

(define (java-api-inventory)
  (lazy-shims-load-all!)
  (api-map (api-kw "classes") (api-vec (map api-class-entry (jolt-class-names)))))

(def-var! "jolt.host" "java-api-inventory" java-api-inventory)
