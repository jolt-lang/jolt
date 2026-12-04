;; host-dce-test.ss — the host-half shake's reachability rules (host/chez/host-dce.ss).
;;
;; Each case writes a tiny runtime.ss and app half, shakes it, and checks which
;; top-level forms survive. The rules pinned here are the ones that decide
;; soundness: what counts as a reference, which registrations a string can keep,
;; and when the shake refuses. Needs no runtime boot.
;;
;;   chez --script test/chez/host-dce-test.ss
(import (chezscheme))
(load "host/chez/host-dce.ss")

(define fails 0)
(define total 0)
(define (check label actual expected)
  (set! total (+ total 1))
  (unless (equal? actual expected)
    (set! fails (+ fails 1))
    (printf "  FAIL ~a: got ~s expected ~s\n" label actual expected)))

(define dir
  (let ((d (format "/tmp/host-dce-test-~a" (random 1000000000))))
    (mkdir d) d))
(define (write-file! path s)
  (let ((p (open-output-file path 'replace))) (put-string p s) (close-port p)))

;; Shake RUNTIME against APP (both Scheme source text). Answers the defined or
;; head names of the forms kept, in order, or 'refused.
(define (shake runtime app)
  (let ((rt (string-append dir "/runtime.ss")) (ap (string-append dir "/app.ss")))
    (write-file! rt runtime)
    (write-file! ap app)
    (if (hdce-shake! rt (list ap))
        (map (lambda (f)
               (let ((d (car f)))
                 (cond ((and (pair? d) (memq (car d) '(define define-syntax)))
                        (if (pair? (cadr d)) (caadr d) (cadr d)))
                       ((pair? d) (car d))
                       (else d))))
             (hdce-read-forms (hdce-read-file rt)))
        'refused)))
(define (kept? name runtime app)
  (let ((r (shake runtime app))) (and (list? r) (memq name r) #t)))

;; --- defines ------------------------------------------------------------------
(define rt1 "(define (a) (b))\n(define (b) 1)\n(define (dead) (b))\n")
(check "app-referenced define kept" (kept? 'a rt1 "(a)") #t)
(check "transitively referenced define kept" (kept? 'b rt1 "(a)") #t)
(check "unreferenced define dropped" (kept? 'dead rt1 "(a)") #f)
(check "a quoted symbol is a reference" (kept? 'dead rt1 "(top-level-value 'dead)") #t)
(check "a string naming a define is a reference" (kept? 'dead rt1 "(string->symbol \"dead\")") #t)
(check "a define whose init has effects is a root"
       (kept? 'reg "(define reg (register-something!))\n" "") #t)
(check "a define of a pure constructor is prunable"
       (kept? 't "(define t (make-hashtable string-hash string=?))\n" "") #f)
(check "a root's references are kept"
       (kept? 'b "(define (b) 1)\n(b)\n" "") #t)
(check "segment breaks always stay"
       (kept? 'jolt-boot-segment-break "(define jolt-boot-segment-break '$install-library-entry)\n" "") #t)
(check "an unreferenced macro is dropped" (kept? 'm "(define-syntax m (lambda (x) 1))\n" "") #f)

;; --- jolt vars: the ns AND the name ----------------------------------------------
(define rtv "(def-var! \"jolt.host\" \"intern\" (lambda () 1))\n(define (s) \"intern\")\n")
(check "a var reached by (jolt-var ns name) is kept"
       (kept? 'def-var! rtv "(jolt-var \"jolt.host\" \"intern\")") #t)
(check "the name alone (a method called intern) does not keep the var"
       (kept? 'def-var! rtv "(s)") #f)
(check "the Scheme symbol of the same spelling does not keep the var"
       (kept? 'def-var! "(def-var! \"jolt.host\" \"name\" 1)\n" "(name x)") #f)
(check "a helper with a fixed ns reaches its ns's vars by name"
       (kept? 'def-var!
              "(def-var! \"clojure.core\" \"map\" 1)\n(define (clj f) (var-deref \"clojure.core\" f))\n"
              "(clj \"map\")")
       #t)

;; --- interop registrations: Clojure-spelled strings only ---------------------------
(define rti (string-append
             "(register-class-statics! \"java.lang.Math\" (list (cons \"abs\" (lambda (x) x))))\n"
             "(define (class-name-of x) (case x ((1) \"java.lang.Math\")))\n"
             "(class-name-of 1)\n"))
(check "a static site keeps its class's statics (short name)"
       (kept? 'register-class-statics! rti "(host-static-proc-site/i k \"Math\" \"abs\" 1)") #t)
(check "a runtime table naming the class does not"
       (kept? 'register-class-statics! rti "") #f)
(check "Class/forName keeps every class's statics"
       (kept? 'register-class-statics! rti "(f \"forName\")") #t)
(check "a runtime form reading the statics table by literal keeps the class"
       (kept? 'register-class-statics!
              (string-append rti "(hashtable-ref class-statics-tbl \"java.lang.Math\" #f)\n") "")
       #t)
(check "a let-wrapped registration is gated like the bare one"
       (kept? 'let "(let ((m (list (cons \"x\" (lambda () 1))))) (register-class-statics! \"Files\" m))\n" "")
       #f)

;; --- host tags: kept by what makes the object -------------------------------------
(define rtt (string-append
             "(register-host-methods! \"zip-file\" (list (cons \"close\" (lambda (s) s))))\n"
             "(define (open-zip p) (make-jhost \"zip-file\" p))\n"
             "(define (kind x) (case x ((1) \"zip-file\")))\n"
             "(kind 1)\n"))
(check "a kept constructor keeps its tag's methods" (kept? 'register-host-methods! rtt "(open-zip 1)") #t)
(check "a dispatcher naming the tag does not" (kept? 'register-host-methods! rtt "") #f)
(check "a constructor helper's callers spell the tag"
       (kept? 'register-host-methods!
              (string-append
               "(register-host-methods! \"uri\" (list))\n"
               "(define (mk tag st) (make-jhost tag st))\n"
               "(define (make-uri s) (mk \"uri\" s))\n")
              "(make-uri 1)")
       #t)
(check "a derived tag keeps its parent's table"
       (kept? 'register-host-methods!
              (string-append
               "(register-host-methods! \"zip-file\" (list))\n"
               "(derive-host-methods! \"jar-file\" \"zip-file\" (list))\n"
               "(define (open-jar p) (make-jhost \"jar-file\" p))\n")
              "(open-jar 1)")
       #t)

;; --- refusal -----------------------------------------------------------------------
(check "jolt.scheme/proc refuses the shake"
       (shake rt1 "(jolt-var \"jolt.host\" \"scheme-proc\")") 'refused)

(for-each (lambda (f) (delete-file (string-append dir "/" f))) (directory-list dir))
(delete-directory dir)
(if (= fails 0)
    (begin (printf "host-dce gate: ~a/~a passed\n" total total) (exit 0))
    (begin (printf "host-dce gate: ~a/~a passed (~a failed)\n" (- total fails) total fails) (exit 1)))
