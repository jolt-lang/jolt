;; syntax-rules-hygiene.ss — fresh names for the locals a syntax-rules
;; template binds, on the Gambit target. Included FIRST by prelude-shims.ss, so
;; every define-syntax in the unit (prelude-shims.ss onward, the spliced
;; host/chez files, irregex, the seed) expands through it.
;;
;; WHY: Gambit's syntax-rules is unhygienic by design (lib/_syntax-rules-xform.scm,
;; "an unhygienic version of the (syntax-rules ...) form"; its syntax-case is the
;; same). host/chez macros are written for Chez, where hygiene renames a name the
;; template binds. Spliced into this unit they are right only while no operand
;; mentions that name:
;;
;;   (define-syntax my-or2 (syntax-rules () ((_ a b) (let ((t a)) (if t t b)))))
;;   (let ((t 5)) (my-or2 #f t))   ; Chez 5; plain Gambit #f — the operand's t
;;                                 ; reads the macro's t
;;
;; HOW: a template's binders become extra pattern variables of an inner macro,
;; and a procedural front macro passes a fresh uninterned symbol for each on every
;; expansion. Gambit's own matcher then substitutes binders and operands in ONE
;; pass, and it never re-reads an operand, so a t the caller wrote stays the
;; caller's:
;;
;;   (##define-syntax %hyg:my-or2
;;     (syntax-rules () ((_ (t) a b) (let ((t a)) (if t t b)))))
;;   (##define-macro (my-or2 . args)
;;     (##cons '%hyg:my-or2 (##cons (##cons (##gensym 't) '()) args)))
;;
;; It is Clojure's x# auto-gensym, applied to every binder without being asked.
;; A macro whose templates bind nothing is passed to ##define-syntax untouched.
;;
;; WHAT COUNTS AS A BINDER: a symbol, other than a pattern variable or literal,
;; in a binding position of let, let*, letrec, letrec* (and named let), lambda,
;; case-lambda, do, let-values, let*-values, receive, guard, or a define inside
;; a body. A define at the template's top level (or inside a top-level begin)
;; makes a global, which code outside the template may name, so it is never
;; renamed. A call to another macro that binds one of ITS operands (amap-put-all!
;; rebinds the name passed as its p) is matched against that macro's rules, and
;; a symbol the call passes in a binding position is a binder too. Which pattern
;; variables a macro binds is recorded as it is defined, so it is known to every
;; template defined after it.
;;
;; WHAT IT DOES NOT FIX: shadowing in the other direction — a local at the call
;; site with the same name as a global the template calls (number?, a helper).
;; Emitted code cannot hit it: on the Gambit target the back end renames every
;; local the user named (names.clj munge-name). Hand-written host code can, as
;; it could before this file.
;;
;; IT REFUSES, at definition time, a template it would rename wrongly: one that
;; uses a name it binds outside that binding (renaming every occurrence would
;; break the free one), or inside quoted data, or inside a nested syntax-rules;
;; a call to a binding macro whose binding operands it cannot locate; and a
;; binding macro defined after a template that calls it. Each is a fix in the
;; template, not here.
;;
;; The transformer keeps its helpers local and calls no global the unit
;; redefines (##gensym, not gensym; ##raise-error-exception, not the error
;; prelude-shims.ss and rt-core.ss replace): under gsi the unit's own top-level
;; defines run between expansions, so a redefined global would change the
;; expander halfway through the boot.

(##define-macro (define-syntax name xf)
  ;; A transformer must be a lambda expression, so what one expansion learns
  ;; for the next lives in a global of the expander's environment.
  (let* ((state-var (##make-global-var '%%jolt-syntax-rules-hygiene))
         (state (let ((s (##global-var-ref state-var)))
                  (if (##unbound? s) (vector '() '() '()) s)))
         (binding-macros (vector-ref state 0)) ; ((name rule ...) ...), rule = #(pattern lits binding-pvars)
         (macro-names (vector-ref state 1))    ; every name defined through here
         (called-early (vector-ref state 2)))  ; ((head . caller) ...): heads a template called before a macro of that name existed

    (define (memq* x l) (cond ((not (pair? l)) #f) ((eq? x (car l)) l) (else (memq* x (cdr l)))))
    (define (assq* x l) (cond ((not (pair? l)) #f) ((eq? x (car (car l))) (car l)) (else (assq* x (cdr l)))))
    (define (adjoin x l) (if (memq* x l) l (cons x l)))
    (define (union a b) (if (pair? a) (union (cdr a) (adjoin (car a) b)) b))
    (define (minus a b) (cond ((not (pair? a)) '()) ((memq* (car a) b) (minus (cdr a) b)) (else (cons (car a) (minus (cdr a) b)))))
    (define (each f l) (if (pair? l) (begin (f (car l)) (each f (cdr l)))))
    (define (map1 f l) (if (pair? l) (cons (f (car l)) (map1 f (cdr l))) '()))
    (define (pair-count l) (if (pair? l) (+ 1 (pair-count (cdr l))) 0))
    (define (special? s) (or (eq? s '...) (eq? s '_)))
    (define (fail who msg . irritants)
      (##raise-error-exception
       (##string-append "define-syntax " (##symbol->string who) " (Gambit hygiene shim, "
                        "host/gambit/syntax-rules-hygiene.ss): " msg)
       irritants))

    ;; every symbol in a formals spec, a binding list's name slot, or a value a
    ;; binding pattern variable matched
    (define (formals-syms f)
      (cond ((symbol? f) (if (special? f) '() (list f)))
            ((pair? f) (union (formals-syms (car f)) (formals-syms (cdr f))))
            ((vector? f) (formals-syms (vector->list f)))
            (else '())))

    (define (pattern-vars pat lits)
      (cond ((symbol? pat) (if (or (special? pat) (memq* pat lits)) '() (list pat)))
            ((pair? pat) (union (pattern-vars (car pat) lits) (pattern-vars (cdr pat) lits)))
            ((vector? pat) (pattern-vars (vector->list pat) lits))
            (else '())))

    ;; ---- matching a template's call against another macro's rules -------
    ;; Returns an alist of (pattern-var . matched-value), one entry per match at
    ;; any ellipsis depth, or #f.
    (define (match pat x lits acc)
      (cond ((not acc) #f)
            ((symbol? pat)
             (cond ((memq* pat lits) (and (eq? x pat) acc))
                   ((eq? pat '_) acc)
                   (else (cons (cons pat x) acc))))
            ((and (pair? pat) (pair? (cdr pat)) (eq? (car (cdr pat)) '...))
             (let ((rest (cdr (cdr pat))))
               (let loop ((x x) (k (- (pair-count x) (pair-count rest))) (acc acc))
                 (cond ((< k 0) #f)
                       ((= k 0) (match rest x lits acc))
                       (else (loop (cdr x) (- k 1) (match (car pat) (car x) lits acc)))))))
            ((pair? pat) (and (pair? x) (match (cdr pat) (cdr x) lits (match (car pat) (car x) lits acc))))
            ((null? pat) (and (null? x) acc))
            ((vector? pat) (and (vector? x) (match (vector->list pat) (vector->list x) lits acc)))
            (else (and (equal? pat x) acc))))

    ;; A template call can carry its own ellipses ((rest ...) stands for any
    ;; number of elements). Each `x ...` among the operands, or one level inside
    ;; an operand, is tried as one copy, then as none; deeper ones stay as
    ;; written (a pattern variable matched there just sees a `...` symbol,
    ;; which formals-syms skips).
    (define (cross heads tails)
      (let loop ((hs heads) (acc '()))
        (if (pair? hs)
            (loop (cdr hs) (append2 acc (map1 (lambda (t) (cons (car hs) t)) tails)))
            acc)))
    (define (append2 a b) (if (pair? a) (cons (car a) (append2 (cdr a) b)) b))
    (define (ellipsis-choices x depth)
      (cond ((or (not (pair? x)) (= depth 0)) (list x))
            ((and (pair? (cdr x)) (eq? (car (cdr x)) '...))
             (let ((tails (ellipsis-choices (cdr (cdr x)) depth)))
               (append2 (cross (ellipsis-choices (car x) (- depth 1)) tails) tails)))
            (else
             (cross (ellipsis-choices (car x) (- depth 1)) (ellipsis-choices (cdr x) depth)))))

    ;; the symbols a call to binding macro `rules` passes in a binding position
    (define (call-binders who form rules)
      (let try-forms ((forms (ellipsis-choices (cdr form) 2)))
        (if (not (pair? forms))
            (fail who "cannot tell which operands this call to a binding macro binds" form)
            (let try-rules ((rs rules))
              (if (not (pair? rs))
                  (try-forms (cdr forms))
                  (let* ((r (car rs))
                         (pat (vector-ref r 0))
                         (m (match (if (pair? pat) (cdr pat) '()) (car forms) (vector-ref r 1) '())))
                    (if m
                        (let collect ((m m) (acc '()))
                          (cond ((not (pair? m)) acc)
                                ((memq* (car (car m)) (vector-ref r 2))
                                 (collect (cdr m) (union (formals-syms (cdr (car m))) acc)))
                                (else (collect (cdr m) acc))))
                        (try-rules (cdr rs)))))))))

    ;; ---- the template walker --------------------------------------------
    ;; (walk t env top?) returns every symbol t puts in a binding position.
    ;; With `renamed` non-empty it also refuses an occurrence of a renamed name
    ;; that no binding of it encloses (env), or that sits in quoted data.
    (define who #f)
    (define pvars '())
    (define renamed '())
    (define heads '())

    (define (ref s env)
      (if (and (memq* s renamed) (not (memq* s env)))
          (fail who "the template uses a name it binds outside that binding, so renaming every occurrence would break the free one; rename the local" s)))
    (define (quoted x)
      (cond ((symbol? x)
             (if (memq* x renamed)
                 (fail who "the template binds a name that also appears in quoted data or a nested macro definition; rename the local" x)))
            ((pair? x) (quoted (car x)) (quoted (cdr x)))
            ((vector? x) (quoted (vector->list x)))))
    (define (quasi x env depth)
      (cond ((and (pair? x) (memq* (car x) '(unquote unquote-splicing)) (pair? (cdr x)))
             (if (= depth 0) (walk (car (cdr x)) env #f) (quasi (cdr x) env (- depth 1))))
            ((and (pair? x) (eq? (car x) 'quasiquote) (pair? (cdr x)))
             (quasi (cdr x) env (+ depth 1)))
            ((pair? x) (union (quasi (car x) env depth) (quasi (cdr x) env depth)))
            ((vector? x) (quasi (vector->list x) env depth))
            (else (quoted x) '())))

    (define (walk-list xs env top?)
      (let loop ((xs xs) (acc '()))
        (cond ((pair? xs) (loop (cdr xs) (union (walk (car xs) env top?) acc)))
              ((null? xs) acc)
              (else (union (walk xs env top?) acc)))))

    ;; names a body's own defines bind (in scope for the whole body)
    (define (body-defines forms)
      (let loop ((fs forms) (acc '()))
        (cond ((not (pair? fs)) acc)
              ((and (pair? (car fs)) (eq? (car (car fs)) 'begin))
               (loop (cdr fs) (union (body-defines (cdr (car fs))) acc)))
              ((and (pair? (car fs)) (eq? (car (car fs)) 'define) (pair? (cdr (car fs))))
               (let ((target (car (cdr (car fs)))))
                 (let head ((t target))
                   (cond ((pair? t) (head (car t)))
                         ((and (symbol? t) (not (special? t))) (loop (cdr fs) (adjoin t acc)))
                         (else (loop (cdr fs) acc))))))
              (else (loop (cdr fs) acc)))))
    (define (walk-body forms env)
      (let ((defs (body-defines forms)))
        (union defs (walk-list forms (union defs env) #f))))

    ;; a let-style binding list: ((name init) ...), items possibly followed by
    ;; `...` or replaced by a pattern variable standing for a whole binding
    (define (binding-list? l)
      (cond ((null? l) #t)
            ((not (pair? l)) #f)
            ((or (eq? (car l) '...) (memq* (car l) pvars)) (binding-list? (cdr l)))
            ((and (pair? (car l)) (symbol? (car (car l)))) (binding-list? (cdr l)))
            (else #f)))
    (define (binding-names l)
      (let loop ((l l) (acc '()))
        (cond ((not (pair? l)) (reverse acc))
              ((and (pair? (car l)) (symbol? (car (car l))) (not (special? (car (car l)))))
               (loop (cdr l) (cons (car (car l)) acc)))
              (else (loop (cdr l) acc)))))
    (define (binding-inits l)
      (let loop ((l l) (acc '()))
        (cond ((not (pair? l)) (reverse acc))
              ((pair? (car l)) (loop (cdr l) (cons (cdr (car l)) acc)))
              (else (loop (cdr l) acc)))))

    (define (walk-let t env)
      ;; (let name bindings body ...) when the second element is a symbol and a
      ;; binding list follows; a pattern variable there followed by a body
      ;; stands for the whole binding list
      (let* ((kind (car t))
             (named (and (symbol? (car (cdr t))) (pair? (cdr (cdr t)))
                         (binding-list? (car (cdr (cdr t))))
                         (car (cdr t))))
             (bl (cond (named (car (cdr (cdr t))))
                       ((symbol? (car (cdr t))) '())
                       (else (car (cdr t)))))
             (body (if named (cdr (cdr (cdr t))) (cdr (cdr t))))
             (names (binding-names bl))
             (inits (binding-inits bl))
             (inner (union names (if named (adjoin named env) env))))
        (union (if named (list named) '())
          (union names
            (union
              (cond ((eq? kind 'let) (walk-list inits env #f))
                    ((eq? kind 'let*)
                     (let loop ((ns names) (is inits) (e env) (acc '()))
                       (if (pair? is)
                           (loop (if (pair? ns) (cdr ns) ns) (cdr is)
                                 (if (pair? ns) (adjoin (car ns) e) e)
                                 (union (walk-list (car is) e #f) acc))
                           acc)))
                    (else (walk-list inits inner #f)))
              (walk-body body inner))))))

    (define (walk t env top?)
      (cond
        ((symbol? t) (ref t env) '())
        ((vector? t) (quoted t) '())
        ((not (pair? t)) '())
        (else
         (let ((h (car t)) (args (cdr t)))
           (cond
             ((memq* h pvars) (walk-list t env #f))
             ((eq? h 'quote) (quoted args) '())
             ((eq? h 'quasiquote) (quasi args env 0))
             ((memq* h '(syntax-rules syntax-case er-macro-transformer)) (quoted args) '())
             ((and (memq* h '(let let* letrec letrec*)) (pair? args)) (walk-let t env))
             ((and (eq? h 'lambda) (pair? args))
              (let ((vs (formals-syms (car args))))
                (union vs (walk-body (cdr args) (union vs env)))))
             ((eq? h 'case-lambda)
              (walk-list
                (map1 (lambda (c) (if (pair? c) (cons 'lambda c) c)) args) env #f))
             ((and (eq? h 'do) (pair? args) (pair? (cdr args)))
              (let* ((specs (car args))
                     (vs (binding-names specs))
                     (inner (union vs env)))
                ;; binding-inits gives each spec's (init step): the init sees
                ;; the outer scope, the step the loop variables
                (union vs
                  (union (walk-list (map1 (lambda (i) (if (pair? i) (car i) '())) (binding-inits specs)) env #f)
                    (union (let steps ((is (binding-inits specs)) (acc '()))
                             (if (pair? is)
                                 (steps (cdr is) (union (if (pair? (car is)) (walk-list (cdr (car is)) inner #f) '()) acc))
                                 acc))
                      (walk-list (cdr args) inner #f))))))
             ((and (memq* h '(let-values let*-values)) (pair? args))
              (let loop ((bl (car args)) (e env) (vs '()) (acc '()))
                (if (pair? bl)
                    (let* ((b (car bl))
                           (fs (if (pair? b) (formals-syms (car b)) '()))
                           (init-env (if (eq? h 'let*-values) e env)))
                      (loop (cdr bl) (union fs e) (union fs vs)
                            (union (if (pair? b) (walk-list (cdr b) init-env #f) '()) acc)))
                    (union vs (union acc (walk-body (cdr args) (union vs env)))))))
             ((and (eq? h 'receive) (pair? args) (pair? (cdr args)))
              (let ((vs (formals-syms (car args))))
                (union vs (union (walk (car (cdr args)) env #f)
                                 (walk-body (cdr (cdr args)) (union vs env))))))
             ((and (eq? h 'guard) (pair? args) (pair? (car args)))
              (let* ((v (car (car args)))
                     (vs (if (and (symbol? v) (not (special? v))) (list v) '())))
                (union vs (union (walk-list (cdr (car args)) (union vs env) #f)
                                 (walk-body (cdr args) env)))))
             ((and (eq? h 'define) (pair? args))
              (let ((target (car args)))
                (if (pair? target)
                    ;; (define (f . formals) body ...), curried heads included
                    (let* ((all (formals-syms target))
                           (f (let head ((t target)) (if (pair? t) (head (car t)) t)))
                           (vs (if top? (minus all (list f)) all)))
                      (union vs (walk-body (cdr args) (union all env))))
                    (union (if (or top? (not (symbol? target)) (special? target)) '() (list target))
                           (walk-list (cdr args) (adjoin target env) #f)))))
             ((eq? h 'begin) (walk-list args env top?))
             ((and (symbol? h) (assq* h binding-macros))
              => (lambda (entry)
                   (let ((bound (call-binders who t (cdr entry))))
                     (union bound (walk-list args (union bound env) #f)))))
             (else
              ;; a head no macro is named yet, unless a local of the template
              ;; (a named let's loop) is what it calls
              (if (and (symbol? h) (not (special? h)) (not (memq* h macro-names)) (not (memq* h env)))
                  (set! heads (adjoin h heads)))
              (walk-list t env #f)))))))

    (define (template-binders rule lits)
      (set! pvars (pattern-vars (if (pair? (car rule)) (cdr (car rule)) '()) lits))
      (set! renamed '())
      (walk (car (cdr rule)) '() #t))

    (define (check-template rule lits bs)
      (set! pvars (pattern-vars (if (pair? (car rule)) (cdr (car rule)) '()) lits))
      (set! renamed (minus bs pvars))
      (walk (car (cdr rule)) '() #t)
      (set! renamed '()))

    (let ((result
      (if (not (and (symbol? name) (pair? xf) (eq? (car xf) 'syntax-rules)
                    (pair? (cdr xf)) (list? (car (cdr xf)))))
          `(##define-syntax ,name ,xf)
          (let* ((lits (car (cdr xf)))
                 (rules (let keep ((rs (cdr (cdr xf))))
                          (cond ((not (pair? rs)) '())
                                ((and (pair? (car rs)) (pair? (cdr (car rs)))) (cons (car rs) (keep (cdr rs))))
                                (else (keep (cdr rs)))))))
            (set! who name)
            (set! heads '())
            (let* ((per-rule (map1 (lambda (r) (template-binders r lits)) rules))
                   (rule-pvars (map1 (lambda (r) (pattern-vars (if (pair? (car r)) (cdr (car r)) '()) lits)) rules))
                   ;; binders the template introduces: not pattern vars, literals or ellipses
                   (bs (let loop ((ps per-rule) (pvs rule-pvars) (acc '()))
                         (if (pair? ps)
                             (loop (cdr ps) (cdr pvs) (union (minus (minus (car ps) (car pvs)) lits) acc))
                             (reverse acc))))
                   ;; pattern variables each rule puts in a binding position
                   (binds (let loop ((rs rules) (ps per-rule) (pvs rule-pvars) (acc '()))
                            (if (pair? rs)
                                (loop (cdr rs) (cdr ps) (cdr pvs)
                                      (cons (vector (car (car rs)) lits
                                                    (let keep ((l (car ps)))
                                                      (cond ((not (pair? l)) '())
                                                            ((memq* (car l) (car pvs)) (cons (car l) (keep (cdr l))))
                                                            (else (keep (cdr l))))))
                                            acc))
                                (reverse acc))))
                   (binding-macro? (let any ((b binds)) (and (pair? b) (or (pair? (vector-ref (car b) 2)) (any (cdr b)))))))
              (if (pair? bs)
                  (each (lambda (r) (check-template r lits bs)) rules))
              (if binding-macro?
                  (let ((early (assq* name called-early)))
                    (if early
                        (fail name (##string-append
                                    "binds an operand, but the template of " (##symbol->string (cdr early))
                                    " calls it and was defined first, so its binders were read without knowing; "
                                    "define this macro before that one")))
                    (set! binding-macros (cons (cons name binds) binding-macros))))
              (set! macro-names (adjoin name macro-names))
              (each (lambda (h) (if (not (assq* h called-early)) (set! called-early (cons (cons h name) called-early))))
                    heads)
              (if (not (pair? bs))
                  `(##define-syntax ,name ,xf)
                  (let ((inner (##string->symbol (##string-append "%hyg:" (##symbol->string name)))))
                    `(begin
                       (##define-syntax ,inner
                         (syntax-rules ,lits
                           ,@(let rewrite ((rs rules) (pvs rule-pvars))
                               (if (pair? rs)
                                   ;; a binder that is THIS rule's pattern variable
                                   ;; keeps meaning the operand: its slot is a dummy
                                   (let ((slots (map1 (lambda (b) (if (memq* b (car pvs)) (##gensym b) b)) bs))
                                         (pat (car (car rs))))
                                     (cons (list (cons '_ (cons slots (if (pair? pat) (cdr pat) '_)))
                                                 (car (cdr (car rs))))
                                           (rewrite (cdr rs) (cdr pvs))))
                                   '()))))
                       (##define-macro (,name . args)
                         (##cons ',inner
                                 (##cons ,(let build ((l bs))
                                            (if (pair? l)
                                                `(##cons (##gensym ',(car l)) ,(build (cdr l)))
                                                ''()))
                                         args)))))))))))
      (##global-var-set! state-var (vector binding-macros macro-names called-early))
      result)))
