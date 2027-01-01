;; table-lock-check.ss — every runtime hashtable that is written while the program
;; runs is written under one lock.
;;
;; A Chez hashtable is not thread-safe. Two threads writing one at once lose entries,
;; or link a bucket chain into a cycle that no thread walking it leaves; the damage
;; shows up later, as a hang or a fault in the collector that names no table. A
;; program can write any of the runtime's tables from two threads, so each needs a
;; mutex, and the same one at every write.
;;
;; WHAT IT DOES. The runtime's files are read as data, from the (load ...) and
;; (lazy-load ...) forms of the roots below. For each table bound at top level, or by a
;; let around a top-level closure, it collects the writes made inside procedures and
;; the locks held at each:
;;
;;   - the lock forms around it: jolt-with-mutex, sa-with-spin-lock, a macro whose
;;     template is one of them (with-variadic-tbl), and a call that runs its argument
;;     under a lock (host-registry-write!, jolt-lock-wait);
;;   - a jolt-lock! before it in the same body, up to its jolt-unlock!, or in the test
;;     of the when or if it stands in;
;;   - what every caller of the enclosing definition holds, to a fixpoint. That is how
;;     a .../locked helper passes, and stops passing when a caller without the lock is
;;     added. A definition used as a value can be called from anywhere, and so can one
;;     the compiler names, so nothing is held on their behalf.
;;
;; A procedure that is handed a table and writes it is a write where it is called. Code
;; at the top level of a file runs at boot, before there is a second thread, and in a
;; file that loads on first use (lazy-load) under lazy-shims-mu.
;;
;; A table whose writes share no lock is reported, and so is a read outside that lock of
;; a table keyed by identity: a resize relinks the cells the reader is walking, so it
;; misses a key that is there. A miss that is looked up again under the lock is safe,
;; unless something is deleted from the table: that clears the link of the deleted cell,
;; and a reader standing on the cell faults. (A read of a table with a hash function of
;; its own answers stale or missing, never wrong, so those are often made without the
;; lock on purpose.)
;;
;; The arm of an if that runs while jolt-mt? is false has the process to itself, as boot has.
;;
;; A top-level vector of tables is one table by the vector's name, and a vector of
;; mutexes one lock: that both are taken at the same index is not checked.
;;
;; What it cannot see: a table kept in a record, a box, a list or another vector, or
;; chosen by an expression.
;;
;; A line of the allowlist excuses one definition's use of one table, with the reason:
;;   <table> <definition> <reason>
;; A line that excuses nothing is stale and fails, so fixing a site means updating it.
;;
;;   sh host/chez/table-lock-check.sh          check against the allowlist
;;   sh host/chez/table-lock-check.sh --all    name the lock of every table
;;
;; The script first runs this over test/chez/fixtures/table-locks (--fixture), where the
;; name of each table says whether it has to be reported.
(import (chezscheme))
(include "host/chez/gate-scan-lib.ss")

(define args (cdr (command-line)))
(define allowlist-file "host/chez/table-lock-allowlist.txt")
(define fixture (and (member "--fixture" args) "test/chez/fixtures/table-locks"))
(define roots (if fixture (list (string-append fixture "/runtime.ss")) '("host/chez/rt.ss" "host/chez/cli.ss")))
(define compiler-root (or fixture "jolt-core/jolt"))    ; what emits calls of the runtime

(define writers
  '(hashtable-set! hashtable-update! hashtable-cell
    eq-hashtable-set! eq-hashtable-update! eq-hashtable-cell
    symbol-hashtable-set! symbol-hashtable-update! symbol-hashtable-cell))
(define deleters
  '(hashtable-delete! hashtable-clear! eq-hashtable-delete! symbol-hashtable-delete!))
(define readers                                 ; hashtable-size reads a field, no cells
  '(hashtable-ref hashtable-contains? hashtable-ref-cell hashtable-keys hashtable-values
    hashtable-entries hashtable-cells hashtable-copy
    eq-hashtable-ref eq-hashtable-contains? eq-hashtable-try-atomic-cell))
(define identity-makers
  '(make-eq-hashtable make-eqv-hashtable make-weak-eq-hashtable make-weak-eqv-hashtable
    make-ephemeron-eq-hashtable make-ephemeron-eqv-hashtable))
(define makers (append '(make-hashtable make-weak-hashtable make-ephemeron-hashtable) identity-makers))
;; the locks a form takes for its body, (form LOCK body …); macros over them are added
(define lock-forms '(jolt-with-mutex sa-with-spin-lock with-mutex))
(define lock-macros (make-eq-hashtable))        ; macro -> the lock it takes
;; calls whose procedure argument runs before they return
(define runs-its-argument
  '(for-each map vector-for-each vector-map filter remp partition find exists for-all fold-left
    fold-right apply sort list-sort vector-sort call-with-values assp memp hashtable-for-each
    call-with-string-output-port dynamic-wind))

;; --- the runtime's files, in load order ------------------------------------
(define files '())                              ; (path . lazy?), newest first
(define forms-of (make-hashtable string-hash string=?))
(define (note-file! path lazy?)
  (unless (assoc path files)
    (set! files (cons (cons path lazy?) files))
    (let ((forms (gs-read-forms path)))
      (hashtable-set! forms-of path forms)
      (for-each (lambda (f) (note-loads! f lazy?)) forms))))
(define (note-loads! f lazy?)
  (when (and (pair? f) (list? f))
    (case (car f)
      ((load include) (when (and (pair? (cdr f)) (string? (cadr f)) (file-exists? (cadr f)))
                        (note-file! (cadr f) lazy?)))
      ((lazy-load) (when (and (pair? (cdr f)) (string? (cadr f))) (note-file! (cadr f) #t)))
      ((begin when unless if) (for-each (lambda (g) (note-loads! g lazy?)) (cdr f))))))
(for-each (lambda (r) (note-file! r #f)) roots)
(set! files (reverse files))

(define (maker? x)
  (and (pair? x) (memq (car x) makers) #t))
(define (shard? x)                              ; (vector-ref NAME i)
  (and (pair? x) (eq? (car x) 'vector-ref) (list? x) (= 3 (length x)) (symbol? (cadr x))))

(define (gather-symbols x)
  (cond ((symbol? x) (list x))
        ((pair? x) (append (gather-symbols (car x)) (gather-symbols (cdr x))))
        (else '())))

;; --- definitions -----------------------------------------------------------
;; name -> its file, for procedures, vectors and tables; a table also keeps its maker
(define procs (make-eq-hashtable))
(define vectors (make-eq-hashtable))
(define tables (make-eq-hashtable))
(define (note-shards! x path)                   ; (vector-set! VECTOR i (MAKER …)) in X
  (when (and (pair? x) (list? x))
    (if (and (eq? (car x) 'vector-set!) (= 4 (length x)) (maker? (cadddr x))
             (symbol? (cadr x)) (hashtable-ref vectors (cadr x) #f))
        (hashtable-set! tables (cadr x) (cons path (car (cadddr x))))
        (for-each (lambda (y) (note-shards! y path)) x))))
(define (procedure-form? x)
  (and (pair? x)
       (or (memq (car x) '(lambda case-lambda))
           (and (memq (car x) '(let let* letrec letrec*)) (pair? (cddr x)) (list? x)
                (procedure-form? (car (reverse x)))))))
(define (each-top-form proc)                    ; (proc form path lazy?)
  (for-each
    (lambda (pl)
      (let walk ((fs (hashtable-ref forms-of (car pl) '())))
        (for-each (lambda (f)
                    (if (and (pair? f) (eq? (car f) 'begin) (list? f))
                        (walk (cdr f))
                        (proc f (car pl) (cdr pl))))
                  fs)))
    files))
(each-top-form
  (lambda (f path lazy?)
    (when (and (pair? f) (list? f) (pair? (cdr f)))
      (case (car f)
        ((define)
         (cond ((pair? (cadr f)) (hashtable-set! procs (car (cadr f)) path))
               ((and (pair? (cddr f)) (maker? (caddr f)))
                (hashtable-set! tables (cadr f) (cons path (car (caddr f)))))
               ((and (pair? (cddr f)) (pair? (caddr f)) (eq? 'make-vector (car (caddr f))))
                (hashtable-set! vectors (cadr f) path))
               ((and (pair? (cddr f)) (procedure-form? (caddr f))) (hashtable-set! procs (cadr f) path))))
        ((define-syntax)
         ;; (syntax-rules () ((_ body …) (LOCK-FORM lock body …)))
         (let ((r (and (pair? (cddr f)) (caddr f))))
           (when (and (pair? r) (eq? (car r) 'syntax-rules) (list? r) (= (length r) 3))
             (let ((template (cadr (caddr r))))
               (when (and (pair? template) (memq (car template) lock-forms) (symbol? (cadr template))
                          (not (memq (cadr template) (gather-symbols (cdr (car (caddr r)))))))
                 (hashtable-set! lock-macros (cadr f) (cadr template)))))))
        (else (note-shards! f path))))))

;; --- the walk --------------------------------------------------------------
;; calls: (callee . (caller . locks)); touches: (table caller path locks op)
;; where caller is #f at a file's top level and locks is 'boot or a list.
(define calls (make-eq-hashtable))
(define touches '())
(define (note-call! callee caller locks)
  (hashtable-update! calls callee (lambda (l) (cons (cons caller locks) l)) '()))
(define (note-touch! table caller path locks op)
  (set! touches (cons (list table caller path locks op) touches)))
;; A lock is a top-level name, or (param . i) for the I-th parameter of the definition
;; being read; one held in a record or a local names no lock a table's writers share.
(define (lock-named l env)
  (if (shard? l)
      (lock-named (cadr l) env)
      (and (symbol? l)
           (let ((b (assq l env)))
             (cond ((not b) l)
                   ((and (pair? (cdr b)) (eq? 'param (cadr b))) (cons 'param (cdddr b)))
                   ((and (pair? (cdr b)) (eq? 'lock (cadr b))) (cddr b))
                   (else #f))))))
(define (holding locks l env)
  (let ((l (lock-named l env)))
    (if (or (eq? locks 'boot) (not l) (member l locks)) locks (cons l locks))))
(define (releasing locks l env)
  (let ((l (lock-named l env)))
    (if (or (eq? locks 'boot) (not l)) locks (remove l locks))))

;; ENV: names bound locally, which hide a global. (name) is any value; (name table . t)
;; stands for the table T, (name lock . m) for a lock of the vector M;
;; (name param p . i) is the I-th parameter of the definition P,
;; and (name kept p . i) the same inside a closure P makes, which runs after P is done;
;; (name local formals body env) is a procedure of the body's own, read where it is
;; called, with the locks held there.
(define (bind names env) (append (map list names) env))
(define (formals->names f)
  (cond ((null? f) '()) ((symbol? f) (list f)) ((pair? f) (append (formals->names (car f)) (formals->names (cdr f)))) (else '())))
(define (kind-of x env)                         ; what a name stands for, as an env entry has it
  (if (shard? x)
      (kind-of (cadr x) env)
      (and (symbol? x)
           (let ((b (assq x env)))
             (if b (cdr b) (and (hashtable-ref tables x #f) (cons 'table x)))))))
(define (table-kind? k) (and (pair? k) (memq (car k) '(table param kept)) #t))
(define (keep-params env)
  (map (lambda (b) (if (and (pair? (cdr b)) (eq? 'param (cadr b))) (cons* (car b) 'kept (cddr b)) b)) env))
(define param-touches (make-eq-hashtable))      ; definition -> ((index locks . op) ...)
;; definition -> ((index arguments . locks) ...), and (index . escapes) for one that is
;; kept or handed on, which may be called later from anywhere
(define param-calls (make-eq-hashtable))
(define escapes? #f)                            ; looked for once the calls are known
(define (note-param! table p what)
  (unless (member what (hashtable-ref table p '()))
    (set! grew? #t)
    (hashtable-update! table p (lambda (l) (cons what l)) '())))
(define (at-the-call theirs args env)           ; a callee's locks, its parameters replaced
  (filter values
    (map (lambda (l) (if (pair? l)
                         (and (< (cdr l) (length args)) (lock-named (list-ref args (cdr l)) env))
                         l))
         theirs)))
(define (both a b) (if (eq? a 'boot) a (append (filter (lambda (l) (not (member l b))) a) b)))
(define grew? #f)
(define (touch! k caller locks op)              ; a read or write of what K stands for
  (if (eq? 'table (car k))
      (note-touch! (cdr k) caller current-path locks op)
      (note-param! param-touches (cadr k)
                   (cons* (cddr k) (cond ((eq? 'kept (car k)) 'later) ((eq? locks 'boot) '()) (else locks)) op))))

(define current-path #f)
(define current-def #f)                         ; the name a let-bound table is reported under
(define (walk-body fs env locks caller proc?)
  ;; internal defines are names of the body's own
  (let* ((defines (filter (lambda (f) (and (pair? f) (eq? (car f) 'define) (pair? (cdr f)))) fs))
         (env (bind (map (lambda (f) (let ((t (cadr f))) (if (pair? t) (car t) t))) defines) env)))
    (for-each
      (lambda (f)
        (when (and (pair? (cadr f)) (symbol? (car (cadr f))))
          (set-cdr! (assq (car (cadr f)) env) (list 'local (cdr (cadr f)) (cddr f) env))))
      defines)
    (let loop ((fs fs) (locks locks))
      (when (pair? fs)
        (let ((f (car fs)))
          (walk f env locks caller proc?)
          (loop (cdr fs)
                (cond ((and (pair? f) (memq (car f) '(jolt-lock! mutex-acquire)) (pair? (cdr f)))
                       (holding locks (cadr f) env))
                      ((and (pair? f) (memq (car f) '(jolt-unlock! mutex-release)) (pair? (cdr f)))
                       (releasing locks (cadr f) env))
                      (else locks))))))))
(define (locks-taken-by x)                      ; what a (lambda () (jolt-lock! m)) leaves held
  (if (and (pair? x) (eq? (car x) 'lambda) (list? x))
      (fold-left (lambda (acc f) (if (and (pair? f) (memq (car f) '(jolt-lock! mutex-acquire)) (symbol? (cadr f)))
                                     (cons (cadr f) acc) acc))
                 '() (cddr x))
      '()))
(define (walk-quasi x env locks caller proc?)
  (when (pair? x)
    (if (memq (car x) '(unquote unquote-splicing))
        (walk-all (cdr x) env locks caller proc?)
        (begin (walk-quasi (car x) env locks caller proc?) (walk-quasi (cdr x) env locks caller proc?)))))
(define (walk-all xs env locks caller proc?)
  (let loop ((xs xs))
    (cond ((pair? xs) (walk (car xs) env locks caller proc?) (loop (cdr xs)))
          ((null? xs) (void))
          (else (walk xs env locks caller proc?)))))
(define walking '())                            ; the local procedures being read, for recursion
(define (walk-local k locks caller)             ; a call of a body's own procedure
  (unless (memq k walking)
    (let ((outer walking))
      (set! walking (cons k walking))
      (walk-body (caddr k) (bind (formals->names (cadr k)) (cadddr k)) locks caller #t)
      (set! walking outer))))
(define (reference x env locks caller)          ; a name used as a value
  (let ((b (assq x env)))
    (cond (b (when (pair? (cdr b))
               (case (cadr b)
                 ((local) (walk-local (cdr b) '() caller))
                 ((param kept) (when escapes? (note-param! param-calls (caddr b) (cons (cdddr b) 'escapes)))))))
          ((hashtable-ref procs x #f) (note-call! x #f '())))))
(define (walk-lambda formals body env locks caller)
  ;; a procedure not seen to run here runs later, whatever is held now
  (walk-body body (bind (formals->names formals) (keep-params env)) '() caller #t))
(define (hold-all locks ls env) (fold-left (lambda (acc l) (holding acc l env)) locks ls))
;; F called where it stands with N arguments, #f for a number not known
(define (takes? formals n)
  (or (not n) (let loop ((f formals) (n n)) (if (pair? f) (and (> n 0) (loop (cdr f) (- n 1))) (or (symbol? f) (= n 0))))))
(define (walk-now f n env locks caller proc?)
  (cond ((and (pair? f) (eq? (car f) 'lambda) (list? f))
         (when (takes? (cadr f) n)
           (walk-body (cddr f) (bind (formals->names (cadr f)) env) locks caller #t)))
        ((and (pair? f) (eq? (car f) 'case-lambda) (list? f))
         (for-each (lambda (c)
                     (when (takes? (car c) n)
                       (walk-body (cdr c) (bind (formals->names (car c)) env) locks caller #t)))
                   (cdr f)))
        ((and (symbol? f) (assq f env))
         => (lambda (b)
              (when (pair? (cdr b))
                (case (cadr b)
                  ((local) (walk-local (cdr b) locks caller))
                  ((kept) (note-param! param-calls (caddr b) (cons (cdddr b) 'escapes)))
                  ((param) (note-param! param-calls (caddr b) (cons* (cdddr b) n (if (eq? locks 'boot) '() locks))))))))
        ((and (symbol? f) (hashtable-ref procs f #f)) (note-call! f caller locks))
        (else (walk f env locks caller proc?))))
(define (tried-locks test)                      ; the locks a true TEST has taken
  (cond ((not (pair? test)) '())
        ((and (memq (car test) '(jolt-lock! mutex-acquire)) (symbol? (cadr test))) (list (cadr test)))
        ((and (eq? (car test) 'and) (list? test)) (apply append (map tried-locks (cdr test))))
        (else '())))
(define (walk x env locks caller proc?)
  (cond
    ((symbol? x) (reference x env locks caller))
    ((not (pair? x)) (void))
    ((not (list? x)) (walk (car x) env locks caller proc?) (walk (cdr x) env locks caller proc?))
    ((and (symbol? (car x)) (assq (car x) env))
     (walk-now (car x) (length (cdr x)) env locks caller proc?)
     (walk-all (cdr x) env locks caller proc?))
    (else
     (case (car x)
       ((quote define-syntax let-syntax letrec-syntax define-record-type) (void))
       ((quasiquote) (walk-quasi (cdr x) env locks caller proc?))
       ((lambda) (when (pair? (cdr x)) (walk-lambda (cadr x) (cddr x) env locks caller)))
       ((case-lambda) (for-each (lambda (c) (when (pair? c) (walk-lambda (car c) (cdr c) env locks caller))) (cdr x)))
       ((define)
        ;; a procedure is read where it is called
        (unless (pair? (cadr x)) (walk-all (cddr x) env locks caller proc?)))
       ((let let* letrec letrec* let-values let*-values)
        (let* ((named? (and (pair? (cdr x)) (symbol? (cadr x))))
               (bs (if named? (caddr x) (cadr x)))
               (body (if named? (cdddr x) (cddr x)))
               (sequential? (memq (car x) '(let* let*-values letrec letrec*))))
          (let loop ((bs (if (list? bs) bs '())) (inner env))
            (if (pair? bs)
                (let* ((b (car bs)) (init (and (pair? b) (pair? (cdr b)) (cadr b))) (name (and (pair? b) (car b))))
                  (cond ((and (symbol? name) (maker? init) (not proc?))
                         ;; made once, and shared by every call of the closures in the body
                         (let ((full (string->symbol (format "~a/~a" (or current-def (gs-base current-path)) name))))
                           (hashtable-set! tables full (cons current-path (car init)))
                           (loop (cdr bs) (cons (cons* name 'table full) inner))))
                        ((and (symbol? name) (table-kind? (kind-of init (if sequential? inner env))))
                         (loop (cdr bs) (cons (cons name (kind-of init (if sequential? inner env))) inner)))
                        ((and (symbol? name) (shard? init) (hashtable-ref vectors (cadr init) #f)
                              (not (assq (cadr init) (if sequential? inner env))))
                         (loop (cdr bs) (cons (cons* name 'lock (cadr init)) inner)))
                        ((and (symbol? name) (pair? init) (eq? (car init) 'lambda) (list? init))
                         (let ((b (list name 'local (cadr init) (cddr init) (if sequential? inner env))))
                           (when (memq (car x) '(letrec letrec*)) (set-car! (cddddr b) (cons b inner)))
                           (loop (cdr bs) (cons b inner))))
                        (else
                         (walk init (if sequential? inner env) locks caller proc?)
                         (loop (cdr bs) (bind (formals->names name) inner)))))
                (walk-body body (if named? (bind (list (cadr x)) inner) inner)
                           locks caller proc?)))))
       ((do)
        (let ((inner (bind (map car (cadr x)) env)))
          (for-each (lambda (b) (walk (cadr b) env locks caller proc?)
                                (when (pair? (cddr b)) (walk (caddr b) inner locks caller proc?)))
                    (cadr x))
          (walk-all (caddr x) inner locks caller proc?)
          (walk-body (cdddr x) inner locks caller proc?)))
       ((case)
        (walk (cadr x) env locks caller proc?)
        (for-each (lambda (c) (when (pair? c) (walk-body (if (eq? (cadr c) '=>) (cddr c) (cdr c)) env locks caller proc?))) (cddr x)))
       ((cond) (for-each (lambda (c) (when (pair? c)
                                       (unless (eq? (car c) 'else) (walk (car c) env locks caller proc?))
                                       (walk-body (if (and (pair? (cdr c)) (eq? (cadr c) '=>)) (cddr c) (cdr c)) env locks caller proc?)))
                         (cdr x)))
       ((guard)
        (let ((inner (bind (list (car (cadr x))) env)))
          (for-each (lambda (c) (when (pair? c) (walk-all (if (eq? (car c) 'else) (cdr c) c) inner locks caller proc?))) (cdr (cadr x)))
          (walk-body (cddr x) env locks caller proc?)))
       ((begin) (walk-body (cdr x) env locks caller proc?))
       ((parameterize fluid-let)
        (for-each (lambda (b) (walk-all b env locks caller proc?)) (cadr x))
        (walk-body (cddr x) env locks caller proc?))
       ((when unless)
        (walk (cadr x) env locks caller proc?)
        (walk-body (cddr x) env (if (eq? (car x) 'when) (hold-all locks (tried-locks (cadr x)) env) locks) caller proc?))
       ((if)
        (walk (cadr x) env locks caller proc?)
        (walk (caddr x) env (if (equal? '(not jolt-mt?) (cadr x)) 'boot (hold-all locks (tried-locks (cadr x)) env))
              caller proc?)
        (walk-all (cdddr x) env (if (eq? 'jolt-mt? (cadr x)) 'boot locks) caller proc?))
       ((dynamic-wind)
        (let ((held (locks-taken-by (cadr x))))
          (walk-now (cadr x) 0 env locks caller proc?)
          (walk-now (caddr x) 0 env (hold-all locks held env) caller proc?)
          (for-each (lambda (f) (walk-now f 0 env locks caller proc?)) (cdddr x))))
       (else (walk-form x env locks caller proc?))))))
(define (gs-base path)
  (let loop ((i (string-length path)))
    (cond ((or (= i 0) (char=? (string-ref path (- i 1)) #\/)) (substring path i (string-length path)))
          (else (loop (- i 1))))))
(define (procedure-argument? a k env)
  (if (pair? a)
      (memq (car a) '(lambda case-lambda))
      (or (and (pair? k) (memq (car k) '(local param kept)))
          (and (symbol? a) (not (assq a env)) (hashtable-ref procs a #f)))))
(define (walk-form x env locks caller proc?)
  (let ((head (car x)))
    (cond
      ((and (memq head lock-forms) (pair? (cdr x)))
       (walk (cadr x) env locks caller proc?)
       (walk-body (cddr x) env (holding locks (cadr x) env) caller proc?))
      ((and (symbol? head) (hashtable-ref lock-macros head #f))
       => (lambda (l) (walk-body (cdr x) env (holding locks l env) caller proc?)))
      (else
       (let ((op (cond ((memq head writers) 'write) ((memq head deleters) 'delete) ((memq head readers) 'read) (else #f)))
             (k (and (pair? (cdr x)) (kind-of (cadr x) env))))
         (when (and op (table-kind? k)) (touch! k caller locks op)))
       (let ((known? (and (symbol? head) (hashtable-ref procs head #f) #t)) (args (cdr x)))
         (cond (known? (note-call! head caller locks))
               ((not (symbol? head)) (walk-now head (length args) env locks caller proc?)))
         (let loop ((as args) (i 0))
           (when (pair? as)
             (let* ((a (car as)) (k (kind-of a env))
                    (touched (if known? (filter (lambda (t) (eqv? i (car t))) (hashtable-ref param-touches head '())) '()))
                    (called (if known? (filter (lambda (t) (eqv? i (car t))) (hashtable-ref param-calls head '())) '())))
               (cond
                 ;; a table handed to a procedure that reads or writes its parameter
                 ((and (table-kind? k) (pair? touched))
                  (for-each (lambda (t)
                              (touch! k caller (if (eq? 'later (cadr t)) '() (both locks (at-the-call (cadr t) args env))) (cddr t)))
                            touched))
                 ;; a procedure handed to one that calls its parameter
                 ((and (pair? called) (procedure-argument? a k env))
                  (for-each (lambda (t)
                              (if (eq? 'escapes (cdr t))
                                  (walk-now a #f (keep-params env) '() caller proc?)
                                  (walk-now a (cadr t) env (both locks (at-the-call (cddr t) args env)) caller proc?)))
                            called))
                 ((memq head runs-its-argument) (walk-now a #f env locks caller proc?))
                 (else (walk a env locks caller proc?))))
             (loop (cdr as) (+ i 1)))))))))

(define (walk-definition name formals body)
  (walk-body body
             (let loop ((fs formals) (i 0))
               (cond ((pair? fs) (cons (cons* (car fs) 'param name i) (loop (cdr fs) (+ i 1))))
                     ((symbol? fs) (list (list fs)))
                     (else '())))
             '() name #t))
;; the procedures the compiler's sources name outside comments, which compiled code calls
(define emitted
  (let ((found (make-eq-hashtable)))
    (define (delimiter? c) (or (char-whitespace? c) (memv c '(#\( #\) #\[ #\] #\{ #\} #\' #\` #\~ #\@ #\,))))
    (define (note! text start end)
      (when (< start end)
        (let ((nm (string->symbol (substring text start end))))
          (when (hashtable-ref procs nm #f) (hashtable-set! found nm #t)))))
    (gs-walk-files compiler-root
      (lambda (path)
        (when (gs-string-suffix? ".clj" path)
          (let* ((text (gs-slurp path)) (n (string-length text)))
            (let loop ((i 0) (start 0) (string? #f))
              (when (< i n)
                (let ((c (string-ref text i)))
                  (cond ((char=? c #\\) (loop (+ i 2) start string?))
                        ((char=? c #\") (note! text start i) (loop (+ i 1) (+ i 1) (not string?)))
                        ((and (char=? c #\;) (not string?))
                         (note! text start i)
                         (let eol ((i i)) (if (or (>= i n) (char=? (string-ref text i) #\newline)) (loop i i #f) (eol (+ i 1)))))
                        ((delimiter? c) (note! text start i) (loop (+ i 1) (+ i 1) string?))
                        (else (loop (+ i 1) start string?))))))))))
    (vector->list (hashtable-keys found))))
(define (read-everything!)
  (set! calls (make-eq-hashtable))
  (set! touches '())
  (set! grew? #f)
  (for-each (lambda (p) (note-call! p #f '())) emitted)
  (each-top-form
    (lambda (f path lazy?)
      (set! current-path path)
      (let ((boot (if lazy? '(lazy-shims-mu) 'boot)))
        (cond
          ((and (pair? f) (eq? (car f) 'define) (pair? (cdr f)))
           (let ((name (if (pair? (cadr f)) (car (cadr f)) (cadr f))))
             (set! current-def name)
             (cond ((pair? (cadr f)) (walk-definition name (cdr (cadr f)) (cddr f)))
                   ((not (pair? (cddr f))) (void))
                   ((and (pair? (caddr f)) (eq? 'lambda (car (caddr f))))
                    (walk-definition name (cadr (caddr f)) (cddr (caddr f))))
                   ((and (pair? (caddr f)) (eq? 'case-lambda (car (caddr f))))
                    (for-each (lambda (c) (walk-definition name (car c) (cdr c))) (cdr (caddr f))))
                   ((procedure-form? (caddr f)) (walk (caddr f) '() boot name #f))
                   (else (walk-all (cddr f) '() boot #f #f)))))
          ((and (pair? f) (eq? (car f) 'define-syntax))
           ;; what a template calls is called wherever the macro is used
           (for-each (lambda (s) (when (hashtable-ref procs s #f) (note-call! s #f '()))) (gather-symbols (cddr f))))
          (else (set! current-def #f) (walk f '() boot #f #f))))))
  (when grew? (read-everything!)))
(read-everything!)
(set! escapes? #t)
(read-everything!)

;; --- what each definition's callers all hold -------------------------------
;; 'any until a call says otherwise; a greatest fixpoint, so mutual recursion between
;; helpers that are only ever entered with the lock keeps it.
(define entry (make-eq-hashtable))
(define (meet a b)                              ; 'any and 'boot hold every lock
  (cond ((memq a '(any boot)) b) ((memq b '(any boot)) a)
        (else (filter (lambda (l) (member l b)) a))))
(define (join a b)
  (cond ((memq a '(any boot)) a) ((memq b '(any boot)) b)
        (else (both a b))))
(define (entry-of p)
  (cond ((not p) '())
        ((hashtable-ref calls p #f) (hashtable-ref entry p 'any))
        (else '())))                            ; called by nothing here: from anywhere
(let settle ()
  (let ((changed? #f))
    (vector-for-each
      (lambda (p)
        (let ((now (fold-left (lambda (acc c)
                                (meet acc (let ((locks (cdr c)))
                                            (cond ((eq? locks 'boot) 'boot)
                                                  ((car c) (join locks (entry-of (car c))))
                                                  (else locks)))))
                              'any (hashtable-ref calls p '()))))
          (unless (equal? now (hashtable-ref entry p 'any))
            (hashtable-set! entry p now) (set! changed? #t))))
      (hashtable-keys calls))
    (when changed? (settle))))

;; --- the report ------------------------------------------------------------
(define (held t)                                ; the locks at a touch
  (let ((caller (cadr t)) (locks (cadddr t)))
    (cond ((eq? locks 'boot) 'boot) (caller (join locks (entry-of caller))) (else locks))))
(define (op-of t) (car (cddddr t)))
(define (at-boot? t) (eq? 'boot (held t)))
(define (writes? t) (and (memq (op-of t) '(write delete)) (not (at-boot? t))))
(define by-table (make-eq-hashtable))
(for-each (lambda (t) (hashtable-update! by-table (car t) (lambda (l) (cons t l)) '())) touches)
(define (common ts) (fold-left (lambda (acc t) (meet acc (held t))) 'any ts))
(define (sym<? a b) (string<? (symbol->string a) (symbol->string b)))
(define names (sort sym<? (vector->list (hashtable-keys tables))))
(define (definition-of t) (or (cadr t) 'toplevel))
(define (where t) (format "~a (~a)" (definition-of t) (gs-base (caddr t))))
(define (distinct l) (let loop ((l l) (acc '())) (if (null? l) (reverse acc) (loop (cdr l) (if (member (car l) acc) acc (cons (car l) acc))))))
(define (lock-text l) (if (null? l) "nothing" (format "~a" l)))

(define allowed                                 ; ((table . definition) ...)
  (if (file-exists? allowlist-file)
      (let ((p (open-input-file allowlist-file)))
        (let loop ((acc '()))
          (let ((line (get-line p)))
            (cond ((eof-object? line) (close-port p) (reverse acc))
                  ((or (string=? line "") (char=? #\; (string-ref line 0))) (loop acc))
                  (else (let* ((in (open-input-string line)) (table (read in)) (definition (read in)) (reason (get-line in)))
                          (when (or (eof-object? reason) (eof-object? definition))
                            (printf "~a: no reason given: ~a\n" allowlist-file line) (exit 1))
                          (loop (cons (cons table definition) acc))))))))
      '()))

;; a definition that also touches the table with LOCK held, or calls one that does,
;; settles a miss there
(define (looks-again? t ts lock)
  (exists (lambda (u)
            (and (pair? (meet (held u) lock))
                 (if (cadr t)
                     (or (eq? (cadr t) (cadr u)) (and (cadr u) (assq (cadr t) (hashtable-ref calls (cadr u) '())) #t))
                     (and (not (cadr u)) (equal? (caddr t) (caddr u))))))
          ts))
;; the findings of table NAME with the lines of ALLOWED: ((kind . places) ...)
(define (findings-of name allowed)
  (define (excused? t) (member (cons name (definition-of t)) allowed))
  (let* ((ts (filter (lambda (t) (not (excused? t))) (reverse (hashtable-ref by-table name '()))))
         (ws (filter writes? ts))
         (deletes? (exists (lambda (t) (eq? 'delete (op-of t))) ws))
         (lock (common ws)))
    (cond ((null? ws) '())
          ((null? lock)
           (list (cons 'write (distinct (map (lambda (t) (format "~a holds ~a" (where t) (lock-text (held t)))) ws)))))
          ((memq (cdr (hashtable-ref tables name #f)) identity-makers)
           (let ((rs (filter (lambda (t) (and (eq? 'read (op-of t)) (not (at-boot? t)) (null? (meet (held t) lock))
                                              (or deletes? (not (looks-again? t ts lock))))) ts)))
             (if (null? rs) '()
                 (list (cons 'read (distinct (map (lambda (t) (format "~a holds ~a, the writes ~a" (where t) (lock-text (held t)) lock)) rs)))))))
          (else '()))))

(when fixture
  (let* ((reported? (lambda (nm) (pair? (findings-of nm '()))))
         (bad? (lambda (nm) (char=? #\b (string-ref (symbol->string nm) 0))))
         (wrong (filter (lambda (nm) (not (eq? (bad? nm) (reported? nm)))) names))
         (unseen (filter (lambda (nm) (not (hashtable-ref tables nm #f))) (vector->list (hashtable-keys vectors)))))
    (for-each (lambda (nm)
                (printf (if (bad? nm)
                            "FAIL: table-lock-check.ss no longer reports ~a (~a)\n"
                            "FAIL: table-lock-check.ss reports ~a (~a), which is safe\n")
                        nm fixture))
              wrong)
    (when (null? names) (printf "FAIL: no tables read from ~a\n" fixture))
    (unless (equal? unseen '(shard-mutexes))
      (printf "FAIL: table-lock-check.ss does not see the tables in the vectors of ~a: ~a\n" fixture unseen))
    (exit (if (and (pair? names) (null? wrong) (equal? unseen '(shard-mutexes))) 0 1))))
(when (member "--all" args)
  (for-each
    (lambda (name)
      (let ((ws (filter writes? (hashtable-ref by-table name '()))))
        (printf "~a (~a): ~a\n" name (gs-base (car (hashtable-ref tables name #f)))
                (cond ((null? ws) "no write seen outside boot") ((null? (common ws)) "no lock of its own") (else (common ws))))))
    names))
(define fails 0)
(for-each
  (lambda (name)
    (for-each
      (lambda (f)
        (set! fails (+ fails 1))
        (printf (if (eq? 'write (car f))
                    "FAIL: ~a is written from more than one thread with no lock its writers share\n"
                    "FAIL: ~a is keyed by identity and read outside the lock of its writers\n")
                name)
        (for-each (lambda (l) (printf "    ~a\n" l)) (cdr f)))
      (findings-of name allowed)))
  names)
(for-each
  (lambda (a)
    (when (equal? (findings-of (car a) allowed) (findings-of (car a) (remove a allowed)))
      (set! fails (+ fails 1))
      (printf "FAIL: stale line in ~a: ~a ~a\n" allowlist-file (car a) (cdr a))))
  allowed)
(printf "table-lock check: ~a tables in ~a files, ~a excused, ~a failure(s)\n"
        (length names) (length files) (length allowed) fails)
(exit (if (= fails 0) 0 1))
