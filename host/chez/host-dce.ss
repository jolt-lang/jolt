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
;; core without a bail and dropped the compiler, and hdce-shake! refuses (keeps
;; everything) when the program reaches jolt.scheme/proc, which resolves any
;; top-level Scheme name from a runtime string.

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
    register-method-sig! register-method-params!))

;; Calls whose result is a fresh value and that do nothing else: a define whose
;; init is built only from these (and literals, lambdas, references) has no
;; effect to lose when it is dropped.
(define hdce-pure-heads
  '(lambda case-lambda quote quasiquote
    make-parameter make-hashtable make-eq-hashtable make-eqv-hashtable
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
    register-class-ctor! reg-ctor! register-enum-class! register-abstract-methods!))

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
;; a table by a literal tag: those naming make-jhost, the table entry points, or
;; a constructor helper (a define that calls make-jhost, or another helper, with
;; a computed tag — its callers spell the tag). alias-/derive-host-methods! read
;; their parent's table at boot and fail without it, so their strings count too.
(define hdce-tag-heads '(register-host-methods! alias-host-methods! derive-host-methods!))
(define hdce-tag-syms
  '(make-jhost host-method-ref host-method-entries host-methods-tbl host-methods-parent
    alias-host-methods! derive-host-methods!))
(define (hdce-tag-helpers units)
  (let ((h (make-eq-hashtable)))
    (for-each (lambda (s) (hashtable-set! h s #t)) '(make-jhost))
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
(define (hdce-interop-sym? s)
  (or (memq s '(class-statics-tbl class-ctors-tbl))
      (let ((n (symbol->string s)))
        (or (and (fx>=? (string-length n) 11) (string=? (substring n 0 11) "host-static"))
            (and (fx>=? (string-length n) 8) (string=? (substring n 0 8) "host-new"))))))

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
        (seen-tag (make-hashtable string-hash string=?))
        (seen-sym (make-eq-hashtable))
        (seen-str (make-hashtable string-hash string=?))
        (seen-iop (make-hashtable string-hash string=?))
        (queue '()))                                      ; (interop? . datum)
    (define (index! tbl k u) (hashtable-update! tbl k (lambda (l) (cons u l)) '()))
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
             (sym! (lambda (s)
                     (unless (hashtable-ref seen-sym s #f)
                       (hashtable-set! seen-sym s #t)
                       (for-each (lambda (u) (keep-by! u s)) (hashtable-ref by-name s '())))))
             (str! (lambda (s)
                     (unless (hashtable-ref seen-str s #f)
                       (hashtable-set! seen-str s #t)
                       (for-each (lambda (u) (keep-by! u s)) (hashtable-ref by-key s '()))
                       (sym! (string->symbol s)))))
             (iop! (lambda (s)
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
              (hdce-collect! (vector-ref x 1) syms strs)
              (let ((sv (hashtable-keys syms)) (tv (hashtable-keys strs)))
                (vector-for-each sym! sv)
                (vector-for-each str! tv)
                (when (exists (lambda (y) (hashtable-ref tag-syms y #f)) (vector->list sv))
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
                  (vector-for-each iop! tv)))))
          (loop))))))

;; The run-time lookups by a name the graph cannot see. jolt.scheme/proc
;; resolves any top-level Scheme binding from a string: refuse outright.
;; Class/forName and ClassLoader.loadClass resolve a class from a string:
;; every static and constructor stays (all-interop).
(define (hdce-app-strings root-datums)
  (let ((syms (make-eq-hashtable)) (strs (make-hashtable string-hash string=?)))
    (for-each (lambda (d) (hdce-collect! d syms strs)) root-datums)
    strs))
(define (hdce-refuses? strs) (hashtable-ref strs "scheme-proc" #f))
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

;; Shake RT-PATH in place against the app half in APP-PATHS. Answers
;; (kept-units total-units kept-bytes total-bytes), or #f when it refused.
(define (hdce-shake! rt-path app-paths)
  (let* ((app-datums (apply append (map (lambda (p) (map car (hdce-read-forms (hdce-read-file p))))
                                        app-paths)))
         (app-strs (hdce-app-strings app-datums)))
    (if (hdce-refuses? app-strs)
        #f
        (let* ((src (hdce-read-file rt-path))
               (units (map (lambda (f) (apply hdce-unit f)) (hdce-read-forms src)))
               (core (hdce-core-region units))
               (all? (hdce-all-interop? app-strs)))
          (hdce-mark! units app-datums
                      (lambda (u) (or all? (hashtable-ref core u #f))))
          (let ((out (open-output-file rt-path 'replace)))
            (let loop ((us units) (k 0) (kb 0))
              (if (null? us)
                  (begin
                    (put-string out "\n")
                    (close-port out)
                    (list k (length units) kb (string-length src)))
                  (let ((u (car us)))
                    (if (hdce-unit-kept? u)
                        (let ((text (substring src (vector-ref u 2) (vector-ref u 3))))
                          (put-string out text)
                          (loop (cdr us) (+ k 1) (+ kb (string-length text))))
                        ;; a dropped form leaves its trailing newline so the
                        ;; next form's leading comment still starts a line
                        (begin (put-string out "\n") (loop (cdr us) k kb)))))))))))
