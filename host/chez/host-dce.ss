;; host-dce.ss — closed-world reachability over the Scheme host half (jolt-e9v.1).
;;
;; dce.ss shakes the clojure.core prelude, but the runtime half it is spliced into
;; — rt.ss and the ~100 host files it inlines (interop shims, regex engines, the
;; reader, loader, zip, nio, …) — used to ship whole: a closed-world hello world
;; carried ~4MB of host Scheme source it never calls, all of it resident, since a
;; boot image is decompressed into the heap in full. Stalin's rule applies here as
;; it does to Clojure defs: library code is program code, keep only what the
;; program reaches.
;;
;; The unit is one top-level form of runtime.ss, which is emitted as plain text and
;; read back here with Chez's reader. Three kinds:
;;   PRUNABLE — (define name …), (define-syntax name …), or a begin of only those,
;;              whose value can be computed without effects (a lambda, a literal,
;;              a call to a known-pure constructor; see hdce-pure?). Emitted only
;;              when one of its names is reached.
;;   GATED    — a registration into a host table keyed by name (a class, a member,
;;              a jolt var): kept when one of its key strings appears in kept code.
;;              def-var! is gated on its var NAME alone (its ns is everywhere).
;;   ROOT     — everything else: it runs at boot, so it is kept, and what it
;;              references is reached.
;; A reference is ANY symbol token or string literal in a kept form, quoted or
;; not, so a lookup by quoted name (sa-baked-global 'x) or by string (jolt-var
;; "ns" "x", a member name the dispatcher matches) keeps its target. A symbol
;; reaches defines only; a string reaches gated forms AND the define of that
;; name (a (string->symbol "x") lookup). Not symbol -> gated: the Scheme symbol
;; `name` is no reference to the Clojure var jolt.host/name, and bridging the two
;; kept every def-var! whose name a Scheme identifier happens to spell (name,
;; null?, first, …). Clojure code reaches a var by its name STRING (jolt-var,
;; var-deref); a direct-linked def is a jv$ symbol, which is a define. Both the
;; app half's files and every kept form feed the same sets, to a fixpoint.
;;
;; Sound only where nothing names a host binding at run time from data the build
;; cannot see: the caller runs it only for a closed-world build that shook its
;; core without a bail and dropped the compiler. jolt.scheme/proc and
;; jolt.scheme/call resolve a top-level Scheme name from a string: a literal
;; name keeps its define (str! -> sym!), and a name computed at run time can
;; miss, which the lookup reports as "no top-level Scheme binding".

;; Top-level heads whose form registers into a name-keyed host table. Each is
;; gated on the strings of its FIRST argument, the registration's subject: the
;; class (or host tag) it describes. Not every string it carries — a method
;; named "finish" or a superclass named "java.io.InputStream" appearing in kept
;; code says nothing about whether THIS class is reached, and keying on them kept
;; whole class families alive. A host tag is spelled where its objects are made,
;; (make-jhost "zip-file" …), so the tag reaches its methods exactly when a
;; constructor is kept. A type-keyed registration (register-hash-arm!, the
;; print arms, …) is matched by predicate, not name, so it is not here and stays
;; a root.
(define hdce-gated-heads
  '(jch-register-supers! jch-mark-interface! jch-mark-abstract!
    register-method-sig! register-method-params! register-overload-entry!))

;; Calls whose result is a fresh value and that do nothing else: a define whose
;; init is built only from these (and literals, lambdas, references) has no
;; effect to lose when it is dropped.
(define hdce-pure-heads
  '(lambda case-lambda quote quasiquote
    sa-make-process-parameter make-hashtable make-eq-hashtable make-eqv-hashtable
    make-weak-eq-hashtable make-mutex make-condition make-record-type-descriptor
    make-record-constructor-descriptor record-constructor record-predicate
    record-accessor record-mutator
    list cons vector box string make-string make-vector make-bytevector
    list->vector vector->list string->list list->string string-append
    string->symbol symbol->string string->utf8 utf8->string string-length
    gensym keyword jolt-keyword jolt-symbol jolt-list jolt-vector jolt-hash-map
    jolt-hash-set char->integer integer->char + - * / fx+ fx- fx* fxsll
    expt exact inexact not eq? equal?))

(define (hdce-pure? x)
  (cond
    ((symbol? x) #t)
    ((pair? x)
     (let ((h (car x)))
       (cond ((memq h '(quote quasiquote)) #t)
             ((memq h '(lambda case-lambda)) #t)
             ((and (symbol? h) (memq h hdce-pure-heads))
              (and (list? (cdr x)) (for-all hdce-pure? (cdr x))))
             ((memq h '(let let*))
              (and (pair? (cdr x)) (list? (cadr x))
                   (for-all (lambda (b) (and (pair? b) (pair? (cdr b)) (hdce-pure? (cadr b)))) (cadr x))
                   (for-all hdce-pure? (cddr x))))
             (else #f))))
    (else #t)))  ; literals: strings, numbers, chars, booleans, vectors

;; The names a prunable form defines, or #f when the form is not prunable.
(define (hdce-define-names form)
  (and (pair? form)
       (case (car form)
         ((define)
          (and (pair? (cdr form))
               (let ((target (cadr form)))
                 (cond
                   ((pair? target) (and (symbol? (car target)) (list (car target))))
                   ((symbol? target)
                    (and (not (eq? target 'jolt-boot-segment-break))
                         (or (null? (cddr form))
                             (and (pair? (cddr form)) (hdce-pure? (caddr form))))
                         (list target)))
                   (else #f)))))
         ((define-syntax)
          (and (pair? (cdr form)) (symbol? (cadr form)) (list (cadr form))))
         ((begin)
          (and (list? (cdr form)) (pair? (cdr form))
               (let loop ((fs (cdr form)) (acc '()))
                 (if (null? fs)
                     acc
                     (let ((ns (hdce-define-names (car fs))))
                       (and ns (loop (cdr fs) (append ns acc))))))))
         (else #f))))

;; Every symbol and string in X, into SYMS and STRS (eq / string tables).
(define (hdce-collect! x syms strs)
  (let walk ((x x))
    (cond ((symbol? x) (hashtable-set! syms x #t))
          ((string? x) (hashtable-set! strs x #t))
          ((pair? x) (walk (car x)) (walk (cdr x)))
          ((vector? x) (vector-for-each walk x))
          ((box? x) (walk (unbox x)))
          (else #f))))

(define (hdce-strings x)
  (let ((h (make-hashtable string-hash string=?)) (s (make-eq-hashtable)))
    (hdce-collect! x s h)
    (vector->list (hashtable-keys h))))

;; The top-level forms of SRC as (datum start end) — start..end the form's text,
;; any comment before it included, so the kept text is the original verbatim.
(define (hdce-read-forms src)
  (let ((p (open-string-input-port src)))
    (let loop ((acc '()) (start 0))
      (let ((d (read p)))
        (if (eof-object? d)
            (reverse acc)
            (let ((end (port-position p)))
              (loop (cons (list d start end) acc) end)))))))

;; Registrations of a class's STATIC members, constructors and enum constants.
;; Those are invoked only through interop syntax — (Math/abs x), (File. p),
;; Thread$State/NEW — and the back end spells every such site with the class
;; name as a string, (host-static-proc-site/i k "Math" "abs" 1): so they are
;; gated on strings from CLOJURE-emitted code alone (see hdce-mark!), not on a
;; runtime table that merely names the class. class-of, the printer and the
;; instance? tables spell nearly every class jolt models, and counting those
;; mentions kept every class's statics, and through them most of the host.
;; Keyed by SHORT class name: a site spells the class as its source does, "Math"
;; or "java.lang.Math", and the tables answer both.
(define hdce-interop-heads
  '(register-class-statics! register-static-rows! register-static-method!
    register-class-ctor! reg-ctor! register-abstract-methods!))
;; register-enum-class! is not among them: besides the class's statics it gives
;; the constants their Enum behaviour (name, ordinal, compareTo, the #object
;; print form), and a constant reaches a program without its class being named,
;; (.getState thread), (Comparator/naturalOrder). So it is a root.

(define (hdce-short-name s)
  (let loop ((i (fx- (string-length s) 1)))
    (cond ((fx<? i 0) s)
          ((char=? (string-ref s i) #\.) (substring s (fx+ i 1) (string-length s)))
          (else (loop (fx- i 1))))))

;; A host object's instance methods live in a table keyed by its TAG, and its
;; tag is fixed where it is made, (make-jhost "zip-file" …): dispatch reads it
;; back off the object, (host-method-ref (jhost-tag x) name). So a tag's table is
;; needed exactly when something that MAKES such an object is kept — not when a
;; dispatcher merely names the tag, as the instance?/class-of tables name all of
;; them. Tag triggers are the strings of kept forms that make an object or reach
;; a table by a literal tag: those naming make-jhost (or make-jstream, the one with a
;; lock, stream-lock.ss), the table entry points, or
;; a constructor helper (a define that calls make-jhost, or another helper, with
;; a computed tag — its callers spell the tag). alias-/derive-host-methods! read
;; their parent's table at boot and fail without it, so their strings count too.
(define hdce-tag-heads
  '(register-host-methods! alias-host-methods! derive-host-methods! guard-stream-methods!
    register-held-method!))
(define hdce-tag-syms
  '(make-jhost make-jstream host-method-ref host-method-behind host-method-entries host-methods-tbl
    host-methods-parent alias-host-methods! derive-host-methods!))
(define (hdce-tag-helpers units)
  (let ((h (make-eq-hashtable)))
    (for-each (lambda (s) (hashtable-set! h s #t)) '(make-jhost make-jstream))
    (let loop ()
      (let ((grew #f))
        (for-each
          (lambda (u)
            (when (and (eq? (hdce-unit-kind u) 'prune)
                       (not (hashtable-ref h (car (hdce-unit-keys u)) #f)))
              (when (let walk ((x (hdce-unit-form u)))
                      (and (pair? x)
                           (or (and (symbol? (car x)) (hashtable-ref h (car x) #f)
                                    (pair? (cdr x)) (not (string? (cadr x))))
                               (walk (car x)) (walk (cdr x)))))
                (for-each (lambda (n) (hashtable-set! h n #t)) (hdce-unit-keys u))
                (set! grew #t))))
          units)
        (when grew (loop))))
    (for-each (lambda (s) (hashtable-set! h s #t)) hdce-tag-syms)
    h))

;; A tag computed by a call, (make-jhost (atomic-array-tag kind) …): the tag
;; strings live in that function's body, not in the constructor's callers. The
;; functions named in the tag position of a tag-making call, by symbol; when one
;; of them is kept its strings are tag triggers.
(define (hdce-tag-sources units tag-syms)
  (let ((h (make-eq-hashtable)))
    (for-each
      (lambda (u)
        (let walk ((x (hdce-unit-form u)))
          (when (pair? x)
            (when (and (symbol? (car x)) (hashtable-ref tag-syms (car x) #f)
                       (pair? (cdr x)) (pair? (cadr x)) (symbol? (car (cadr x))))
              (hashtable-set! h (car (cadr x)) #t))
            (walk (car x)) (walk (cdr x)))))
      units)
    h))

;; A unit: #(kind datum start end names-or-keys kept?)
;;   kind: prune | gated | interop | var | tag | root
;; A var unit is a (def-var! "ns" "name" v), its keys the pair (ns . name).
(define (hdce-unit form start end)
  (let ((names (hdce-define-names form)))
    (cond
      (names (vector 'prune form start end names #f))
      ((and (pair? form) (eq? (car form) 'def-var!)
            (pair? (cdr form)) (string? (cadr form))
            (pair? (cddr form)) (string? (caddr form)))
       (vector 'var form start end (cons (cadr form) (caddr form)) #f))
      ((and (pair? form) (memq (car form) hdce-interop-heads) (pair? (cdr form)))
       (let ((keys (map hdce-short-name (hdce-strings (cadr form)))))
         (vector (if (null? keys) 'root 'interop) form start end keys #f)))
      ((and (pair? form) (memq (car form) hdce-tag-heads) (pair? (cdr form)) (string? (cadr form)))
       (vector 'tag form start end (list (cadr form)) #f))
      ((and (pair? form) (memq (car form) hdce-gated-heads) (pair? (cdr form)))
       (let ((keys (hdce-strings (cadr form))))
         (vector (if (null? keys) 'root 'gated) form start end keys #f)))
      ;; a row of a name-keyed table: (hashtable-set! T "key" v)
      ((and (pair? form) (eq? (car form) 'hashtable-set!) (list? form) (= (length form) 4)
            (symbol? (cadr form)) (string? (caddr form)))
       (vector 'gated form start end (list (caddr form)) #f))
      ;; (let ((members (list …))) (register-class-statics! "Files" members)):
      ;; a registration whose rows are bound first. With effect-free bindings it
      ;; is the registration it wraps, when every body form is one of one kind.
      ((and (pair? form) (memq (car form) '(let let*)) (list? form) (>= (length form) 3)
            (list? (cadr form))
            (for-all (lambda (b) (and (pair? b) (pair? (cdr b)) (hdce-pure? (cadr b)))) (cadr form)))
       (let ((inner (map (lambda (f) (hdce-unit f start end)) (cddr form))))
         (if (and (memq (hdce-unit-kind (car inner)) '(interop tag gated))
                  (for-all (lambda (u) (eq? (hdce-unit-kind u) (hdce-unit-kind (car inner)))) inner))
             (vector (hdce-unit-kind (car inner)) form start end
                     (apply append (map hdce-unit-keys inner)) #f)
             (vector 'root form start end '() #f))))
      (else (vector 'root form start end '() #f)))))
(define (hdce-unit-kind u) (vector-ref u 0))
(define (hdce-unit-form u) (vector-ref u 1))
(define (hdce-unit-keys u) (vector-ref u 4))
(define (hdce-unit-kept? u) (vector-ref u 5))

;; Runtime forms that reach the static/constructor tables by a literal class name
;; themselves (io.ss reads clojure.lang.RT's statics): their strings count as
;; interop references, like the Clojure side's.
;; The entry points by name, not a prefix: host-static-arity-rows is a TABLE
;; spelling every static member jolt has, and counting it as a call site kept
;; every static row.
(define hdce-interop-syms
  '(class-statics-tbl class-ctors-tbl
    host-new host-new* host-new-ctor host-static-call host-static-ref host-static-ref*
    host-static-resolve host-static-proc-site host-static-ref-site
    host-static-proc-site/i host-static-ref-site/i host-new-site/i host-new-site-ctor/i
    nio-files-call nio-files-provider-call nio-provider-op))
(define (hdce-interop-sym? s) (and (memq s hdce-interop-syms) #t))

;; Clojure vars are reached by NAME STRING, and the back end always spells a
;; reference with both halves in one call, (jolt-var "clojure.core" "intern"), so
;; a def-var! is kept only by a form holding its ns AND its name. Its name alone
;; is not enough: "intern" is also a String method the interop arms spell, and
;; "name", "spit", "null?" are everywhere. The one other shape is a runtime
;; helper that fixes the ns and takes the name, (define (clj f) (var-deref
;; "clojure.core" f)), whose callers spell only (clj "map"): every define whose
;; body looks a var up with a literal ns and a computed name is such a helper,
;; and a form naming it reaches that ns's vars by any string it holds. A lookup
;; whose ns is computed too is the resolve machinery, which the core shake has
;; already refused to run under (dce-bail-refs).
(define hdce-var-lookups '(jolt-var var-cell-lookup var-deref))
(define (hdce-var-helpers units)
  (let ((h (make-eq-hashtable)))
    (for-each
      (lambda (u)
        (when (eq? (hdce-unit-kind u) 'prune)
          (let walk ((x (hdce-unit-form u)))
            (when (pair? x)
              (when (and (memq (car x) hdce-var-lookups) (list? x) (= (length x) 3)
                         (string? (cadr x)) (not (string? (caddr x))))
                (for-each (lambda (n) (hashtable-update! h n (lambda (l) (cons (cadr x) l)) '()))
                          (hdce-unit-keys u)))
              (walk (car x)) (walk (cdr x))))))
      units)
    h))

;; --- per-member tables ----------------------------------------------------------
;; A kept registration keeps its tag's or class's whole member table, and each row
;; names the procedure behind one method, usually a define of its own that holds
;; the code: (register-host-methods! "zip-file" (list (cons "close" zfile-close)
;; …)). A method is called by its name, which the call site spells as a string,
;; (.close z) or (host-method-ref tag "close"), so a row is needed only when its
;; name is: rows of a literal member table are deferred until their name turns up
;; in kept code, and a kept registration that lost rows is re-emitted without
;; them. A row whose name is computed, (cons (string-append "get" nm) …), is not
;; a literal row and stays.
;;
;; Reflection answers rows whatever the program spells: getMethods lists them,
;; getMethod and the Reflector look one up by a name built at run time. Every
;; way to it is a row of its own, on the "class" tag or a reflection class's
;; statics, named by a reflection method; such a row is kept only when
;; Clojure-emitted code spells a reflection name, which keeps every row of every
;; table (release-all). Not on a runtime spelling: "getMethod" there is
;; MultiFn's, and keeping Class.getMethod on it reached the enumerator. The
;; runtime's own enumerations (host-method-entries) only COPY a tag's rows to a
;; derived tag at boot, and a copy of the surviving rows is what the derived
;; tag's callers need — they spell the same names. The class list
;; (jolt.host/class-names, all-classes) answers every class and tag
;; registered, so reaching it keeps those registrations too.
(define hdce-member-heads '(register-host-methods! derive-host-methods! register-class-statics!))
(define hdce-release-syms '(jolt-class-names))
(define hdce-release-all-units-syms '(jolt-class-names))
(define hdce-reflect-names
  '("getMethod" "getMethods" "getDeclaredMethod" "getDeclaredMethods"
    "getField" "getFields" "getDeclaredField" "getDeclaredFields"
    "invokeInstanceMethod" "invokeStaticMethod" "invokeNoArgInstanceMember"
    "invokeInstanceMember" "getStaticField" "setStaticField" "class-names" "all-classes"))

;; A row with a literal name whose value is code — a lambda, a procedure's name,
;; a call that builds one. Not a string, number or quoted datum: a table of
;; those is data keyed by a name (a content type, a charset, a format), and the
;; name it is looked up by can be one a runtime value picks.
(define (hdce-member-row? x)
  (and (pair? x) (eq? (car x) 'cons) (list? x) (= (length x) 3) (string? (cadr x))
       (let ((v (caddr x)))
         (or (symbol? v) (and (pair? v) (not (memq (car v) '(quote quasiquote))))))))
;; A list of (cons NAME PROC) rows, at least one with a literal name. A row
;; whose name is computed is walked and kept like any other code.
(define (hdce-member-table? x)
  (and (pair? x) (eq? (car x) 'list) (list? (cdr x)) (pair? (cdr x))
       (for-all (lambda (e) (and (pair? e) (eq? (car e) 'cons))) (cdr x))
       (exists hdce-member-row? (cdr x))))
;; Accumulators of member chunks: a variable a name-keyed table is loaded from,
;; (for-each (lambda (p) (hashtable-set! H (car p) (cdr p))) (apply append
;; (reverse ACC))), Files' statics being assembled that way across nio-file.ss.
;; Set by hdce-shake! before marking.
(define hdce-member-accums '())
(define (hdce-find-member-accums datums)
  (let ((acc '()))
    (for-each
      (lambda (d)
        (let walk ((x d))
          (when (pair? x)
            (when (and (eq? (car x) 'for-each) (list? x) (= (length x) 3)
                       (let ((f (cadr x)))
                         (and (pair? f) (eq? (car f) 'lambda) (equal? (cadr f) '(p))
                              (list? f) (= (length f) 3)
                              (let ((b (caddr f)))
                                (and (pair? b) (eq? (car b) 'hashtable-set!) (list? b) (= (length b) 4)
                                     (equal? (caddr b) '(car p)) (equal? (cadddr b) '(cdr p))))))
                       (let ((l (caddr x)))
                         (and (pair? l) (eq? (car l) 'apply) (list? l) (= (length l) 3)
                              (eq? (cadr l) 'append))))
              (let ((a (caddr (caddr x))))
                (cond ((symbol? a) (set! acc (cons a acc)))
                      ((and (pair? a) (eq? (car a) 'reverse) (pair? (cdr a)) (symbol? (cadr a)))
                       (set! acc (cons (cadr a) acc))))))
            (walk (car x)) (walk (cdr x)))))
      datums)
    acc))

;; Defines of member rows loaded into a name-keyed member table elsewhere,
;; (for-each (lambda (p) (hashtable-set! TABLE (car p) (cdr p))) VAR). Named
;; tables only, with whether their members are static: the same load shape fills
;; tables keyed by class name (class-hint-table), whose rows a runtime-computed
;; name looks up and which must stay whole.
(define hdce-member-load-tables '((nio-files-table . #t) (jbd-instance-tbl . #f)))
(define hdce-member-defines '())   ; ((var . static?) …), set by hdce-shake!
(define (hdce-find-member-defines datums)
  (let ((acc '()))
    (for-each
      (lambda (d)
        (let walk ((x d))
          (when (pair? x)
            (when (and (eq? (car x) 'for-each) (list? x) (= (length x) 3) (symbol? (caddr x))
                       (let ((f (cadr x)))
                         (and (pair? f) (eq? (car f) 'lambda) (list? f) (= (length f) 3)
                              (equal? (cadr f) '(p))
                              (let ((b (caddr f)))
                                (and (pair? b) (eq? (car b) 'hashtable-set!) (list? b) (= (length b) 4)
                                     (assq (cadr b) hdce-member-load-tables)
                                     (equal? (caddr b) '(car p)) (equal? (cadddr b) '(cdr p)))))))
              (set! acc (cons (cons (caddr x) (cdr (assq (cadr (caddr (cadr x))) hdce-member-load-tables)))
                              acc)))
            (walk (car x)) (walk (cdr x)))))
      datums)
    acc))
(define (hdce-member-define? form)
  (and (pair? form) (eq? (car form) 'define) (list? form) (= (length form) 3)
       (symbol? (cadr form)) (assq (cadr form) hdce-member-defines)
       (hdce-member-table? (caddr form))))

;; Where a member table's rows go. A registration; or a let that binds tables
;; and only hands them to a registration, to a for-each registering them under
;; several tags, (for-each (lambda (t) (register-host-methods! t rows)) tags), or
;; to a member accumulator, (set! ACC (cons rows ACC)).
(define (hdce-member-sink? f vars)
  (and (pair? f)
       (or (memq (car f) hdce-member-heads)
           (and (eq? (car f) 'for-each) (list? f) (= (length f) 3)
                (let ((l (cadr f)))
                  (and (pair? l) (eq? (car l) 'lambda) (list? l) (= (length l) 3)
                       (pair? (cadr l)) (null? (cdadr l))
                       (pair? (caddr l)) (memq (car (caddr l)) hdce-member-heads))))
           (and (eq? (car f) 'set!) (list? f) (= (length f) 3)
                (memq (cadr f) hdce-member-accums)
                (let ((v (caddr f)))
                  (and (pair? v) (eq? (car v) 'cons) (list? v) (= (length v) 3)
                       (memq (cadr v) vars) (eq? (caddr v) (cadr f))))))))
(define (hdce-member-form? form)
  (and (pair? form)
       (or (memq (car form) hdce-member-heads)
           (hdce-member-define? form)
           ;; (set! ACC (cons (list (cons "name" proc) …) ACC))
           (and (eq? (car form) 'set!) (list? form) (= (length form) 3)
                (memq (cadr form) hdce-member-accums)
                (let ((v (caddr form)))
                  (and (pair? v) (eq? (car v) 'cons) (list? v) (= (length v) 3)
                       (hdce-member-table? (cadr v)) (eq? (caddr v) (cadr form)))))
           (and (memq (car form) '(let let*)) (list? form) (>= (length form) 3)
                (list? (cadr form))
                (let ((vars (map (lambda (b) (and (pair? b) (car b))) (cadr form))))
                  (for-all (lambda (f) (hdce-member-sink? f vars)) (cddr form)))))))

;; Are FORM's rows a class's STATIC members? Then, like the class-level interop
;; registrations, a row is needed only when Clojure-emitted code spells its name
;; (a static site, (host-static-proc-site/i k "Files" "delete" 1)) or a runtime
;; form that calls statics by name does ((nio-files-call "delete" …)): not on any
;; string, since "delete", "get", "size" are instance methods everywhere. The
;; member accumulators assemble Files' statics.
(define (hdce-static-member-form? form)
  (if (hdce-member-define? form)
      (cdr (assq (cadr form) hdce-member-defines))
      (hdce-static-member-form?* form)))
(define (hdce-static-member-form?* form)
  (let has? ((x form))
    (and (pair? x)
         (or (eq? (car x) 'register-class-statics!)
             (and (eq? (car x) 'set!) (pair? (cdr x)) (memq (cadr x) hdce-member-accums) #t)
             (has? (car x)) (has? (cdr x))))))

;; The same rule for the dispatchers that ARE code: a method arm written as a
;; cond on the method's name, ((string=? method "matches") …), one clause per
;; method, String's arms among them (and with them the regex engine). A clause
;; whose test only compares the dispatch variable with literal names is needed
;; only when one of its names is spelled. By the variable's name: method,
;; method-name and mname are what jolt's host dispatch calls the name it was
;; handed; name, nm and k also name fields, charsets and keys, which a runtime
;; value can pick.
(define hdce-method-vars '(method method-name mname))
(define (hdce-name-test x)          ; the literal names X tests, or #f
  (and (pair? x) (list? x)
       (case (car x)
         ((string=? equal?)
          (and (= (length x) 3) (memq (cadr x) hdce-method-vars) (string? (caddr x))
               (list (caddr x))))
         ((or)
          (and (pair? (cdr x))
               (let loop ((ts (cdr x)) (acc '()))
                 (if (null? ts) acc
                     (let ((n (hdce-name-test (car ts)))) (and n (loop (cdr ts) (append n acc))))))))
         (else #f))))
(define (hdce-method-clause? c)
  (and (pair? c) (hdce-name-test (car c)) #t))
(define (hdce-method-cond? x)
  (and (pair? x) (eq? (car x) 'cond) (list? (cdr x)) (exists hdce-method-clause? (cdr x))))

;; hdce-collect!, but each literal member row of a registration, and each method
;; clause of a cond, goes to DEFER! as (names expr) instead of being walked.
;; The app half is never rewritten, so nothing in it may be deferred: its text
;; stays whole and every reference in it has to be walked.
(define (hdce-collect-app! x syms strs defer!) (hdce-collect! x syms strs))
(define (hdce-collect-deferring! x syms strs defer!)
  (let ((members? (hdce-member-form? x)))
    (let walk ((x x))
      (cond ((and members? (hdce-member-table? x))
             (for-each (lambda (row)
                         (if (hdce-member-row? row)
                             (defer! (list (cadr row)) (caddr row) #f)
                             (walk row)))
                       (cdr x)))
            ((hdce-method-cond? x)
             (for-each (lambda (c)
                         (if (hdce-method-clause? c)
                             (defer! (hdce-name-test (car c)) (cdr c) #t)
                             (walk c)))
                       (cdr x)))
            ((pair? x) (walk (car x)) (walk (cdr x)))
            ((symbol? x) (hashtable-set! syms x #t))
            ((string? x) (hashtable-set! strs x #t))
            ((vector? x) (vector-for-each walk x))
            (else #f)))))

;; X without the member rows and method clauses KEEP? refuses (KEEP? takes the
;; names and whether it is a clause).
(define (hdce-filter-members x keep? members?)
  (let f ((x x))
    (cond ((and members? (hdce-member-table? x))
           (cons 'list (map f (filter (lambda (row) (or (not (hdce-member-row? row))
                                                        (keep? (list (cadr row)) #f)))
                                      (cdr x)))))
          ((hdce-method-cond? x)
           (let ((cs (filter (lambda (c) (or (not (hdce-method-clause? c))
                                             (keep? (hdce-name-test (car c)) #t)))
                             (cdr x))))
             ;; (cond) is not a form: every clause dropped leaves no value
             (if (null? cs) '(if #f #f) (cons 'cond (map f cs)))))
          ((pair? x) (cons (f (car x)) (f (cdr x))))
          (else x))))
(define (hdce-drops-members? x keep? members?)
  (let d ((x x))
    (cond ((and members? (hdce-member-table? x))
           (or (exists (lambda (row) (and (hdce-member-row? row) (not (keep? (list (cadr row)) #f))))
                       (cdr x))
               (exists d (cdr x))))
          ((hdce-method-cond? x)
           (or (exists (lambda (c) (and (hdce-method-clause? c)
                                        (not (keep? (hdce-name-test (car c)) #t))))
                       (cdr x))
               (exists d (cdr x))))
          ((pair? x) (or (d (car x)) (d (cdr x))))
          (else #f))))

;; Mark the reachable units. ROOT-DATUMS are the app half's forms (every symbol
;; and string in them is a reference, and an interop one). CORE? says whether a
;; runtime unit is part of the spliced clojure.core: Clojure-emitted, so its
;; strings are interop references too.
(define hdce-trace #f)   ; an eq table unit -> (from-unit . ref) when debugging
(define (hdce-mark! units root-datums core?)
  (let ((cur #f)
        (by-name (make-eq-hashtable))                    ; symbol -> prune units
        (by-key (make-hashtable string-hash string=?))    ; string -> gated units
        (by-iop (make-hashtable string-hash string=?))    ; short class -> interop units
        (by-var (make-hashtable string-hash string=?))    ; var name -> var units
        (helpers (hdce-var-helpers units))                ; helper symbol -> its nss
        (by-tag (make-hashtable string-hash string=?))    ; host tag -> tag units
        (tag-syms (hdce-tag-helpers units))               ; symbols whose forms spell tags
        (tag-srcs #f)                                     ; fns whose bodies spell tags
        (seen-tag (make-hashtable string-hash string=?))
        (seen-sym (make-eq-hashtable))
        (seen-str (make-hashtable string-hash string=?))
        (seen-iop (make-hashtable string-hash string=?))
        (deferred (make-hashtable string-hash string=?))  ; member name -> queue entries
        (deferred-static (make-hashtable string-hash string=?)) ; static member rows
        (seen-static (make-hashtable string-hash string=?)) ; names an interop site spells
        (seen-method (make-hashtable string-hash string=?)) ; names code (not metadata) spells
        (all-members? #f)                                 ; an enumeration was reached
        (queue '()))                                      ; #(interop? datum unit)
    (define (index! tbl k u) (hashtable-update! tbl k (lambda (l) (cons u l)) '()))
;; A ROW named by a reflection method waits for release-all; a method CLAUSE
    ;; of the same name is an ordinary arm (MultiFn's getMethod) and follows the
    ;; plain rule.
    (define (keep-row? names static? clause?)
      (or all-members?
          (exists (lambda (n)
                    (and (hashtable-ref (if static? seen-static seen-method) n #f)
                         (or clause? (not (member n hdce-reflect-names)))))
                  names)))
    (set! tag-srcs (hdce-tag-sources units tag-syms))
    (for-each
      (lambda (u)
        (case (hdce-unit-kind u)
          ((prune) (for-each (lambda (n) (index! by-name n u)) (hdce-unit-keys u)))
          ((gated) (for-each (lambda (k) (index! by-key k u)) (hdce-unit-keys u)))
          ((interop) (for-each (lambda (k) (index! by-iop k u)) (hdce-unit-keys u)))
          ((var) (index! by-var (cdr (hdce-unit-keys u)) u))
          ((tag) (for-each (lambda (k) (index! by-tag k u)) (hdce-unit-keys u)))))
      units)
    (letrec ((keep! (lambda (u)
                      (unless (hdce-unit-kept? u)
                        (vector-set! u 5 #t)
                        (set! queue (cons (vector (core? u) (hdce-unit-form u) u) queue)))))
             (keep-by! (lambda (u ref)
                         (when (and hdce-trace (not (hdce-unit-kept? u)))
                           (hashtable-set! hdce-trace u (cons cur ref)))
                         (keep! u)))
             (release-all! (lambda ()
                             (when (and hdce-trace (not all-members?))
                               (hashtable-set! hdce-trace 'release-all cur))
                             (unless all-members?
                               (set! all-members? #t)
                               (vector-for-each (lambda (l) (set! queue (append l queue)))
                                                (hashtable-values deferred))
                               (vector-for-each (lambda (l) (set! queue (append l queue)))
                                                (hashtable-values deferred-static))
                               (hashtable-clear! deferred)
                               (hashtable-clear! deferred-static))))
             (sym! (lambda (s)
                     (unless (hashtable-ref seen-sym s #f)
                       (hashtable-set! seen-sym s #t)
                       (when (memq s hdce-release-syms)
                         (when (and hdce-trace (not all-members?)) (hashtable-set! hdce-trace 'release-why s))
                         (release-all!))
                       (when (memq s hdce-release-all-units-syms)
                         (for-each (lambda (u) (when (memq (hdce-unit-kind u) '(interop tag))
                                                 (keep-by! u s)))
                                   units))
                       (for-each (lambda (u) (keep-by! u s)) (hashtable-ref by-name s '())))))
             (str! (lambda (s)
                     (unless (hashtable-ref seen-str s #f)
                       (hashtable-set! seen-str s #t)
                       (for-each (lambda (u) (keep-by! u s)) (hashtable-ref by-key s '()))
                       (sym! (string->symbol s)))))
             ;; a method name spelled by code: releases the rows and clauses
             ;; filed under it
             (meth! (lambda (s)
                      (unless (hashtable-ref seen-method s #f)
                        (hashtable-set! seen-method s #t)
                        (when hdce-trace (hashtable-set! hdce-trace (string->symbol (string-append "method:" s)) cur))
                        (let ((rows (hashtable-ref deferred s '())))
                          (unless (null? rows)
                            (hashtable-delete! deferred s)
                            (set! queue (append rows queue)))))))
             (iop! (lambda (s)
                     (unless (hashtable-ref seen-static s #f)
                       (hashtable-set! seen-static s #t)
                       (when hdce-trace (hashtable-set! hdce-trace (string->symbol (string-append "static:" s)) cur))
                       (unless (member s hdce-reflect-names)
                         (let ((rows (hashtable-ref deferred-static s '())))
                           (unless (null? rows)
                             (hashtable-delete! deferred-static s)
                             (set! queue (append rows queue))))))
                     (let ((k (hdce-short-name s)))
                       (unless (hashtable-ref seen-iop k #f)
                         (hashtable-set! seen-iop k #t)
                         (for-each (lambda (u) (keep-by! u s)) (hashtable-ref by-iop k '())))))))
      (for-each (lambda (u) (when (eq? (hdce-unit-kind u) 'root) (keep! u))) units)
      (set! queue (append (map (lambda (d) (vector #t d 'app)) root-datums) queue))
      (let loop ()
        (unless (null? queue)
          (let ((x (car queue)))
            (set! queue (cdr queue))
            (set! cur (vector-ref x 2))
            (let ((syms (make-eq-hashtable)) (strs (make-hashtable string-hash string=?)))
              ((if (vector? (vector-ref x 2)) hdce-collect-deferring! hdce-collect-app!)
                (vector-ref x 1) syms strs
                (lambda (names expr clause?)
                  (let ((e (vector (vector-ref x 0) expr (vector-ref x 2)))
                        (static? (and (not clause?) (hdce-static-member-form? (vector-ref x 1))))
                        (reflect? (and (not clause?)
                                       (exists (lambda (n) (member n hdce-reflect-names)) names))))
                    (cond ((or all-members? (keep-row? names static? clause?))
                           (set! queue (cons e queue)))
                          ;; a reflection row waits for release-all alone
                          (reflect?
                           (hashtable-update! deferred "\x0;reflect" (lambda (l) (cons e l)) '()))
                          (else
                           ;; filed under every name; whichever turns up first
                           ;; releases it (a released entry walks once more at
                           ;; worst, which adds nothing)
                           (for-each (lambda (n)
                                       (hashtable-update! (if static? deferred-static deferred) n
                                                          (lambda (l) (cons e l)) '()))
                                     names))))))
              (let ((sv (hashtable-keys syms)) (tv (hashtable-keys strs)))
                (vector-for-each sym! sv)
                (vector-for-each str! tv)
                ;; A gated registration is metadata about a class — its method
                ;; signatures, its supertypes, a table row — and naming a method
                ;; there calls nothing: String's signature rows spell
                ;; "replaceAll", which kept the regex engine for every program.
                (unless (and (vector? (vector-ref x 2)) (eq? (hdce-unit-kind (vector-ref x 2)) 'gated)
                             (eq? (vector-ref x 1) (hdce-unit-form (vector-ref x 2))))
                  (vector-for-each meth! tv))
                (when (or (exists (lambda (y) (hashtable-ref tag-syms y #f)) (vector->list sv))
                          (let ((u (vector-ref x 2)))
                            (and (vector? u) (eq? (hdce-unit-kind u) 'prune)
                                 (exists (lambda (n) (hashtable-ref tag-srcs n #f)) (hdce-unit-keys u)))))
                  (vector-for-each
                    (lambda (t)
                      (unless (hashtable-ref seen-tag t #f)
                        (hashtable-set! seen-tag t #t)
                        (for-each (lambda (u) (keep-by! u t)) (hashtable-ref by-tag t '()))))
                    tv))
                ;; vars: this form's strings name vars in the nss it spells and
                ;; the nss of the helpers it calls
                (let ((helper-nss (apply append (map (lambda (y) (hashtable-ref helpers y '()))
                                                     (vector->list sv)))))
                  (vector-for-each
                    (lambda (t)
                      (for-each (lambda (u)
                                  (let ((ns (car (hdce-unit-keys u))))
                                    (when (or (hashtable-ref strs ns #f) (member ns helper-nss))
                                      (keep-by! u t))))
                                (hashtable-ref by-var t '())))
                    tv))
                (when (or (vector-ref x 0) (exists hdce-interop-sym? (vector->list sv)))
                  (vector-for-each iop! tv))
                ;; a reflection call the PROGRAM makes; the runtime spells these
                ;; names as ordinary methods too (MultiFn.getMethod)
                (when (and (vector-ref x 0) (exists (lambda (n) (hashtable-ref strs n #f)) hdce-reflect-names))
                  (when (and hdce-trace (not all-members?)) (hashtable-set! hdce-trace 'release-why 'reflect-name))
                  (release-all!)))))
          (loop)))
      ;; which member rows and clauses survive
      keep-row?)))

;; The run-time lookups by a name the graph cannot see. Class/forName and ClassLoader.loadClass resolve a class from a string:
;; every static and constructor stays (all-interop).
(define (hdce-app-strings root-datums)
  (let ((syms (make-eq-hashtable)) (strs (make-hashtable string-hash string=?)))
    (for-each (lambda (d) (hdce-collect! d syms strs)) root-datums)
    strs))
;; jolt.host/scheme-proc (jolt.scheme/proc, jolt.scheme/call) looks a
;; top-level binding up by the name it is handed, and needs no refusal: the
;; names programs hand it are literals ("string->utf8"), and every string kept
;; code spells already keeps the define of that name (str! -> sym!). A name
;; computed at run time can miss; the lookup then throws "no top-level Scheme
;; binding: NAME", the named failure a primitive the Clojure shake dropped
;; gives too.
(define (hdce-all-interop? strs)
  (or (hashtable-ref strs "forName" #f) (hashtable-ref strs "loadClass" #f)))

;; The spliced clojure.core sits between the profile marks the runtime emitter
;; writes around the 'prelude entry (bld-emit-runtime): after the one naming
;; (set-chez-ns! "clojure.core"), up to "runtime prelude".
(define (hdce-mark-label form)
  (and (pair? form) (eq? (car form) 'jolt-startup-profile-mark!)
       (pair? (cdr form)) (string? (cadr form)) (cadr form)))
(define (hdce-core-region units)
  (let ((h (make-eq-hashtable)))
    (let loop ((us units) (in? #f))
      (unless (null? us)
        (let* ((u (car us)) (l (hdce-mark-label (hdce-unit-form u))))
          (cond
            ((and l (string=? l "runtime (set-chez-ns! \"clojure.core\")")) (loop (cdr us) #t))
            ((and l (string=? l "runtime prelude")) (loop (cdr us) #f))
            (else (when in? (hashtable-set! h u #t)) (loop (cdr us) in?))))))
    h))

(define (hdce-read-file path)
  (let ((p (open-input-file path)))
    (let ((s (get-string-all p))) (close-port p) (if (eof-object? s) "" s))))

;; A re-emitted form, as Chez reads it back: #3%car reads as ($primitive 3 car)
;; and writes as #3%car, quote forms as 'x. Fresh line before and after, so it
;; cannot run into a neighbour's trailing comment.
(define (hdce-write-datum d)
  (let-values (((port get) (open-string-output-port)))
    (parameterize ((print-graph #f) (print-gensym #t) (print-radix 10)
                   (print-level #f) (print-length #f) (print-vector-length #f)
                   (print-brackets #f))
      (put-string port "\n")
      (write d port)
      (put-string port "\n"))
    (get)))

;; Shake RT-PATH in place against the app half in APP-PATHS. Answers
;; (kept-units total-units kept-bytes total-bytes).
(define (hdce-shake! rt-path app-paths)
  (let* ((app-datums (apply append (map (lambda (p) (map car (hdce-read-forms (hdce-read-file p))))
                                        app-paths)))
         (app-strs (hdce-app-strings app-datums)))
    (let* ((src (hdce-read-file rt-path))
               (forms (hdce-read-forms src))
               (_ (set! hdce-member-accums (hdce-find-member-accums (map car forms))))
               (_ (set! hdce-member-defines (hdce-find-member-defines (map car forms))))
               (units (map (lambda (f) (apply hdce-unit f)) forms))
               (core (hdce-core-region units))
               (all? (hdce-all-interop? app-strs)))
          (define keep-row?
            (hdce-mark! units app-datums
                        (lambda (u) (or all? (hashtable-ref core u #f)))))
          (let ((out (open-output-file rt-path 'replace)))
            (let loop ((us units) (k 0) (kb 0))
              (if (null? us)
                  (begin
                    (put-string out "\n")
                    (close-port out)
                    (list k (length units) kb (string-length src)))
                  (let ((u (car us)))
                    (if (hdce-unit-kept? u)
                        (let* ((f (hdce-unit-form u))
                               (members? (hdce-member-form? f))
                               (keep? (let ((static? (and members? (hdce-static-member-form? f))))
                                        (lambda (names clause?)
                                          (keep-row? names (and (not clause?) static?) clause?))))
                               (text (if (hdce-drops-members? f keep? members?)
                                         (hdce-write-datum (hdce-filter-members f keep? members?))
                                         (substring src (vector-ref u 2) (vector-ref u 3)))))
                          (put-string out text)
                          (loop (cdr us) (+ k 1) (+ kb (string-length text))))
                        ;; a dropped form leaves its trailing newline so the
                        ;; next form's leading comment still starts a line
                        (begin (put-string out "\n") (loop (cdr us) k kb))))))))))
