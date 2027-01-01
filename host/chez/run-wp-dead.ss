;; run-wp-dead.ss — which forms whole-program inference types a program from.
;;
;; A --tree-shake build types it from the code the binary can run, so a dropped
;; def's calls do not widen a live param (dce-wp-reachable-nodes), and checks
;; that choice against the program it emitted (dce-wp-covers?).
;;
;;   chez --script host/chez/run-wp-dead.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
(load "host/chez/dce.ss")
(load "host/chez/loader.ss")

(define analyze              (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!   (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!            (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define param-num-seeds-for  (var-deref "jolt.passes.types" "param-num-seeds-for"))
(define inject-wp-nhints     (var-deref "jolt.passes" "inject-wp-nhints"))
(define annotate             (var-deref "jolt.passes.numeric" "annotate"))
(define emit                 (var-deref "jolt.backend-scheme" "emit"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)

(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (reachable nodes . opts)
  (dce-wp-reachable-nodes nodes '() (if (pair? opts) (car opts) '()) "user/-main"
                          (if (and (pair? opts) (pair? (cdr opts))) (cadr opts) '())))
(define (hot-seeded? nodes)
  (wp-infer! U (apply jolt-vector nodes))
  (jolt-truthy? (param-num-seeds-for U "user/hot")))

(set-record-shapes! U (jolt-hash-map))
(set-protocol-methods! U (jolt-hash-map))

;; --- a dead caller does not widen the live param --------------------------------
(define hot   (anode "(def hot (fn [x] (* x x)))"))
(define dead  (anode "(def dead (fn [] (hot \"not-a-number\")))"))
(define main1 (anode "(def -main (fn [] (hot 3.0)))"))
(gate-check "typed from every form, the dead caller suppresses hot's seed"
            (hot-seeded? (list hot dead main1)) #f)
(define kept (reachable (list hot dead main1)))
(gate-check "the dead def is left out" (equal? kept (list hot main1)) #t)
(gate-check "hot's param is :double without it" (hot-seeded? kept) #t)
(gate-check "hot's body unboxes to fl*" (gate-sub? (emit (annotate (inject-wp-nhints U hot))) "fl*") #t)

(define side (anode "(hot 4.0)"))
(gate-check "a top-level non-def form is a root"
            (equal? (reachable (list hot dead main1 side)) (list hot main1 side)) #t)

;; --- dynamic resolution -----------------------------------------------------------
(define lookup (anode "(def lookup (fn [n] (resolve n)))"))
(define main2  (anode "(def -main (fn [] (lookup (read-line)) (hot 3.0)))"))
(define all2   (list hot dead lookup main2))
(gate-check "reachable dynamic resolution keeps every form" (eq? (reachable all2) all2) #t)
(gate-check "unreachable dynamic resolution does not"
            (equal? (reachable (list hot dead lookup main1)) (list hot main1)) #t)
(gate-check "nor does one :allow-dynamic vouches for"
            (equal? (reachable all2 '() '("user/lookup")) (list hot lookup main2)) #t)
(gate-check "a core fn that resolves keeps every form"
            (let ((all (list hot dead main1)))
              (eq? all (reachable all (list (dce-rec #f "clojure.core/*" '("clojure.core/resolve") "")))))
            #t)

;; --- the emitted program is checked against the choice ------------------------------
(define (rec fqn refs . runs) (apply dce-rec #f fqn refs "" runs))
(define (covers? records) (dce-wp-covers? kept '() records "user/-main" '()))
(gate-check "covered" (covers? (list (rec "user/-main" '("user/hot")) (rec "user/hot" '()) (rec "user/dead" '("user/hot")))) #t)
(gate-check "a reference only the emitted code has is seen"
            (covers? (list (rec "user/-main" '("user/dead")) (rec "user/dead" '("user/hot")))) #f)
(gate-check "so is a dynamic resolution"
            (covers? (list (rec "user/-main" '("clojure.core/resolve")))) #f)
;; A spliced callee is kept for its frame, and never called; what it references is
;; kept with it, and a def whose init runs code runs at load.
(hc-mark-spliced! #f "user" "helper")
(gate-check "a kept spliced callee does not run"
            (covers? (list (rec "user/-main" '()) (rec "user/helper" '("user/t")) (rec "user/t" '()))) #t)
(gate-check "the init of a def it references does"
            (covers? (list (rec "user/-main" '()) (rec "user/helper" '("user/t")) (rec "user/t" '("user/hot") #t))) #f)
(inline-forget-namespaces! '("user"))
(gate-check "a new emission forgets the last one's splices" (inline-spliced-fqns) '())

;; --- callers the fixpoint cannot see ---------------------------------------------------
;; Each can pass hot anything, so no numeric seed.
(for-each
  (lambda (src) (gate-check (string-append "hot escapes through " src)
                            (hot-seeded? (list hot main1 (anode src))) #f))
  '("(def g (fn [] ((var hot) 3)))"
    "(def g (fn [] ((resolve 'user/hot) 3)))"
    "(def g (fn [] (map resolve '[user/hot])))"))
(gate-check "hot defined twice is not typed"
            (hot-seeded? (list hot (anode "(def hot (fn [y] (+ y y)))") main1)) #f)

;; A ^:redef fn's return type says nothing about what a call to it returns.
(define (use-seeded? r)
  (let* ((r (anode r)) (main (anode "(def -main (fn [] (hot (r 1.0))))")))
    (hot-seeded? (list r hot main))))
(gate-check "a closed fn's return type reaches its callers" (use-seeded? "(def r (fn [x] (* x 1.5)))") #t)
(gate-check "a ^:redef fn's does not" (use-seeded? "(def ^:redef r (fn [x] (* x 1.5)))") #f)
(gate-check "a ^:dynamic fn's does not" (use-seeded? "(def ^:dynamic r (fn [x] (* x 1.5)))") #f)

;; --- calls by name (jolt#2365) ---------------------------------------------------
;; A literal name escapes the fns it can name; a name built at run time, code run
;; from data, or the fn as a value seeds nothing; a call in a def nothing reaches
;; counts for neither. BY-NAME answers which of the program's fns escape, but for -main,
;; which does from every program.
(define (by-name main-src . more)
  (let ((nodes (append (list (anode "(def hot (fn [x] (* x x)))")
                             (anode "(def cool (fn [x] (* x 2)))")
                             (anode main-src))
                       (map anode more))))
    (let-values (((open escapes) (dce-wp-by-name nodes '() '() "user/-main")))
      (list (and open #t)
            (list-sort string<?
              (filter (lambda (e) (and (member e (fold-left dce-def-keys '() nodes))
                                       (not (string=? e "user/-main"))))
                      escapes))))))
(gate-check "by-name: a name built at run time opens the program"
            (by-name "(def -main (fn [] ((resolve (symbol \"user\" \"hot\")) 3)))") '(#t ()))
(gate-check "by-name: a literal qualified name escapes that fn"
            (by-name "(def -main (fn [] ((resolve 'user/hot) 3)))") '(#f ("user/hot")))
(gate-check "by-name: ns-resolve of a literal ns and name"
            (by-name "(def -main (fn [] ((ns-resolve 'user 'hot) 3)))") '(#f ("user/hot")))
(gate-check "by-name: an unqualified literal escapes every fn of that name"
            (by-name "(def -main (fn [] ((resolve 'cool) 3)))") '(#f ("user/cool")))
(gate-check "by-name: ns-publics of a literal ns escapes its fns"
            (by-name "(def -main (fn [] (ns-publics 'user)))") '(#f ("user/cool" "user/hot")))
(gate-check "by-name: ns-publics of another ns escapes none of these"
            (by-name "(def -main (fn [] (ns-publics 'clojure.string)))") '(#f ()))
(gate-check "by-name: eval opens the program, whatever the code"
            (by-name "(def -main (fn [] (eval '(user/hot 3))))") '(#t ()))
(gate-check "by-name: so does load-string"
            (by-name "(def -main (fn [] (load-string \"(user/hot 3)\")))") '(#t ()))
(gate-check "by-name: and Compiler/eval"
            (by-name "(def -main (fn [f] (clojure.lang.Compiler/eval f)))") '(#t ()))
(gate-check "by-name: Var/find is find-var"
            (list (by-name "(def -main (fn [s] (clojure.lang.Var/find s)))")
                  (by-name "(def -main (fn [] (clojure.lang.Var/find 'user/hot)))"))
            '((#t ()) (#f ("user/hot"))))
(gate-check "by-name: a literal name escapes a library's fns too"
            (map (lambda (src)
                   (let-values (((open escapes) (dce-wp-by-name (list (anode src)) '() '() "user/-main")))
                     (list-sort string<? escapes)))
                 '("(def -main (fn [] (resolve 'clojure.core/slurp)))"
                   "(def -main (fn [] (resolve 'upper-case)))"
                   "(def -main (fn [] (slurp (clojure.string/upper-case \"f\"))))"))
            '(("clojure.core/slurp" "user/-main") ("clojure.string/upper-case" "user/-main") ("user/-main")))
(gate-check "by-name: .findInternedVar is ns-resolve"
            (list (by-name "(def -main (fn [n s] (.findInternedVar n s)))")
                  (by-name "(def -main (fn [n] (.findInternedVar n 'hot)))"))
            '((#t ()) (#f ("user/hot"))))
(gate-check "by-name: ns-resolve needs only the name to be literal"
            (by-name "(def -main (fn [n] ((ns-resolve n 'hot) 3)))") '(#f ("user/hot")))
(gate-check "by-name: a require of a computed name opens the program"
            (list (by-name "(def -main (fn [s] (require s)))")
                  (by-name "(def -main (fn [s] (apply require s)))")
                  (by-name "(def -main (fn [] (require 'clojure.set)))"))
            '((#t ()) (#t ()) (#f ())))
(gate-check "by-name: a call of what .findInternedVar answers is judged by its name"
            (by-name "(def -main (fn [n] ((.findInternedVar n 'hot) 3)))") '(#f ("user/hot")))
;; The launcher calls -main with the argv, whatever else does.
(gate-check "by-name: the entry -main escapes"
            (let-values (((open escapes) (dce-wp-by-name (list hot main1) '() '() "user/-main")))
              (list open escapes))
            '(#f ("user/-main")))
;; A qualifier may be an alias, and a bare name a :rename.
(chez-register-alias! "some.ns" "al" "user")
(chez-register-refer! "some.ns" "warm" "user" "hot" #t)
(gate-check "by-name: an aliased name escapes the fn it stands for"
            (by-name "(def -main (fn [] ((resolve 'al/hot) 3)))") '(#f ("user/hot")))
(gate-check "by-name: a qualifier the build does not know matches on the name"
            (by-name "(def -main (fn [] ((resolve 'made.later/hot) 3)))") '(#f ("user/hot")))
(gate-check "by-name: another namespace's fn of that name is not this one"
            (by-name "(def -main (fn [] ((resolve 'clojure.string/hot) 3)))") '(#f ()))
(gate-check "by-name: a renamed refer escapes the fn it stands for"
            (by-name "(def -main (fn [] ((resolve 'warm) 3)))") '(#f ("user/hot")))
(gate-check "by-name: a def inside a do is one too"
            (by-name "(def -main (fn [] ((resolve 'inner) 3)))" "(do (def inner (fn [x] x)))")
            '(#f ("user/inner")))
;; A def only a literal name reaches runs, so its own calls count; its literal-name
;; escape stays in escapes even when the program opens, so bld-held-marker holds it.
(gate-check "by-name: a computed resolve in a fn reached by name opens the program"
            (by-name "(def -main (fn [] ((resolve 'go) \"hot\")))"
                     "(def go (fn [s] ((resolve (symbol s)) 3)))") '(#t ("user/go")))
(gate-check "by-name: a literal one in it escapes what it names"
            (by-name "(def -main (fn [] ((resolve 'go))))"
                     "(def go (fn [] ((resolve 'hot) 3)))") '(#f ("user/go" "user/hot")))
(gate-check "by-name: a prelude def that runs code opens the program"
            (let-values (((open escapes)
                          (dce-wp-by-name (list (anode "(def -main (fn [] (clojure.main/repl)))")) '()
                                          (list (dce-rec #f "clojure.main/repl" '("clojure.core/eval") ""))
                                          "user/-main")))
              open)
            '("clojure.main/repl" . "clojure.core/eval"))
(gate-check "by-name: every bail ref is decided"
            (filter (lambda (r) (not (dce-wp-by-name-kind r))) dce-bail-refs) '())
(gate-check "by-name: resolve as a value opens the program"
            (by-name "(def -main (fn [] (map resolve ['user/hot])))") '(#t ()))
(gate-check "by-name: all-ns hands out no var"
            (by-name "(def -main (fn [] (count (all-ns))))") '(#f ()))
(gate-check "by-name: a dead def's computed resolve counts for nothing"
            (by-name "(def -main (fn [] (hot 3.0)))"
                     "(def dead (fn [s] ((resolve s) 3)))") '(#f ()))

(gate-summary "wp-dead")
