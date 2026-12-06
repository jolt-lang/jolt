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
(check "a tag computed by a call keeps the tag its function spells"
       (kept? 'register-host-methods!
              (string-append
               "(register-host-methods! \"atomic-long-array\" (list))\n"
               "(define (arr-tag k) (if (eq? k 'long) \"atomic-long-array\" \"atomic-integer-array\"))\n"
               "(define (make-arr k n) (make-jhost (arr-tag k) n))\n"
               "(define (new-long-arr n) (make-arr 'long n))\n")
              "(new-long-arr 3)")
       #t)
(check "an enum registration is a root: its constants reach code that never names the class"
       (kept? 'register-enum-class! "(register-enum-class! \"java.lang.Thread$State\" (list))\n" "")
       #t)
(check "a method cond whose every clause is dropped still reads"
       (begin
         (shake (string-append
                 "(register-host-methods! \"t\" (list))\n"
                 "(define (open-t p) (make-jhost \"t\" p))\n"
                 "(define (disp x method) (cond ((string=? method \"frob\") 1)))\n"
                 "(disp 1 \"q\")\n")
                "(open-t 1)")
         (let* ((txt (hdce-read-file (string-append dir "/runtime.ss")))
                (forms (map car (hdce-read-forms txt))))
           (and (exists (lambda (f) (and (pair? f) (eq? (car f) 'define) (equal? (cadr f) '(disp x method))))
                        forms)
                (not (exists (lambda (f) (let walk ((f f))
                                           (and (pair? f) (or (equal? f '(cond)) (walk (car f)) (walk (cdr f))))))
                             forms)))))
       #t)
(check "a derived tag keeps its parent's table"
       (kept? 'register-host-methods!
              (string-append
               "(register-host-methods! \"zip-file\" (list))\n"
               "(derive-host-methods! \"jar-file\" \"zip-file\" (list))\n"
               "(define (open-jar p) (make-jhost \"jar-file\" p))\n")
              "(open-jar 1)")
       #t)

;; --- member rows and method clauses ---------------------------------------------------
;; Shake and answer the text of the runtime that survives, for row-level checks.
(define (shaken-text runtime app)
  (let ((rt (string-append dir "/runtime.ss")) (ap (string-append dir "/app.ss")))
    (write-file! rt runtime)
    (write-file! ap app)
    (hdce-shake! rt (list ap))
    (hdce-read-file rt)))
(define (has? text sub)
  (let ((n (string-length text)) (m (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i m) n) #f)
            ((string=? (substring text i (+ i m)) sub) #t)
            (else (loop (+ i 1)))))))

(define rtm (string-append
             "(define (zclose s) 1)\n(define (zentries s) 2)\n"
             "(register-host-methods! \"zip-file\" (list (cons \"close\" zclose) (cons \"entries\" zentries)))\n"
             "(define (open-zip p) (make-jhost \"zip-file\" p))\n"))
(check "a row whose method is called is kept"
       (has? (shaken-text rtm "(open-zip 1) (host-call z \"close\")") "zclose") #t)
(check "a row whose method is never spelled is dropped, with its procedure"
       (has? (shaken-text rtm "(open-zip 1) (host-call z \"close\")") "zentries") #f)
(check "a row with a computed name is kept"
       (has? (shaken-text (string-append
                           "(define (g s) 1)\n"
                           "(register-host-methods! \"t\" (list (cons (string-append \"get\" \"X\") g) (cons \"y\" g)))\n"
                           "(define (mk) (make-jhost \"t\" 0))\n")
                          "(mk)")
             "string-append")
       #t)
(check "a metadata registration spelling the name does not keep the row"
       (has? (shaken-text (string-append rtm "(register-method-sig! \"zip-file\" \"entries\" #f '() #f)\n")
                          "(open-zip 1) (f \"zip-file\")")
             "zentries")
       #f)

(define rts (string-append
             "(define (fdel p) 1)\n(define (fsize p) 2)\n"
             "(register-class-statics! \"Files\" (list (cons \"delete\" fdel) (cons \"size\" fsize)))\n"))
(check "a static row is kept by a static site"
       (has? (shaken-text rts "(host-static-proc-site/i k \"Files\" \"size\" 1)") "fsize") #t)
;; in the runtime: the app half is Clojure-emitted, and there any spelling may be
;; a static site's
(check "a static row is not kept by a runtime instance call of the same name"
       (has? (shaken-text (string-append rts "(define (sb-del s) (host-call s \"delete\"))\n(sb-del 1)\n")
                          "(host-static-proc-site/i k \"Files\" \"size\" 1)")
             "fdel")
       #f)
(check "a runtime Files call by name keeps the static row"
       (has? (shaken-text (string-append rts "(define (rm p) (nio-files-call \"delete\" p))\n")
                          "(host-static-proc-site/i k \"Files\" \"size\" 1) (rm 1)")
             "fdel")
       #t)

(define rtr (string-append
             "(define (reflect-all c) 1)\n(define (cls-name c) 2)\n"
             "(register-host-methods! \"class\" (list (cons \"getMethods\" reflect-all) (cons \"getName\" cls-name)))\n"
             "(define (mk-class) (make-jhost \"class\" 0))\n"
             "(define (multifn-get m) (dispatch m \"getMethods\"))\n"))
(check "a runtime spelling of a reflection name does not keep the reflection row"
       (has? (shaken-text rtr "(mk-class) (multifn-get 1)") "reflect-all") #f)
(check "the program spelling a reflection name keeps every row"
       (has? (shaken-text rtr "(mk-class) (call c \"getMethods\")") "cls-name") #t)

(define rtc (string-append
             "(define (re-replace s) 1)\n(define (str-len s) 2)\n"
             "(define (string-arms method s)\n"
             "  (cond ((string=? method \"length\") (str-len s))\n"
             "        ((or (string=? method \"replaceAll\") (string=? method \"replaceFirst\")) (re-replace s))\n"
             "        (else (miss s method))))\n"))
(check "a method clause whose name is spelled is kept"
       (has? (shaken-text rtc "(string-arms m s) (call s \"length\")") "str-len") #t)
(check "a method clause whose names are never spelled is dropped, with what it calls"
       (has? (shaken-text rtc "(string-arms m s) (call s \"length\")") "re-replace") #f)
(check "a method clause is kept by any one of its names"
       (has? (shaken-text rtc "(string-arms m s) (call s \"replaceFirst\")") "re-replace") #t)
(check "the cond's other clauses stay"
       (has? (shaken-text rtc "(string-arms m s)") "miss") #t)

(check "the class list keeps every class registration"
       (kept? 'register-class-statics!
              (string-append rti "(define (jolt-class-names) 1)\n")
              "(jolt-class-names)")
       #t)

(check "a method clause named like a reflection method follows the plain rule"
       (has? (shaken-text (string-append
                           "(define (mf-get m) 1)\n"
                           "(define (multifn-arms method-name m) (cond ((string=? method-name \"getMethod\") (mf-get m)) (else 0)))\n"
                           "(define (use m) (multifn-arms \"getMethod\" m))\n")
                          "(use 1)")
             "mf-get")
       #t)
(check "the app half is never deferred into (its text stays whole)"
       (kept? 'helper "(define (helper) 1)\n"
              "(define (arms method) (cond ((string=? method \"never\") (helper)) (else 0)))")
       #t)
(check "a data table of strings is not a member table"
       (has? (shaken-text (string-append
                           "(register-host-methods! \"t\" (list (cons \"a\" \"text/a\") (cons \"b\" \"text/b\")))\n"
                           "(define (mk) (make-jhost \"t\" 0))\n")
                          "(mk)")
             "text/b")
       #t)

;; --- jolt.scheme ---------------------------------------------------------------------
(check "jolt.scheme/proc keeps the define its literal names"
       (shake rt1 "(jolt-var \"jolt.host\" \"scheme-proc\") (f \"dead\")")
       '(b dead))

(for-each (lambda (f) (delete-file (string-append dir "/" f))) (directory-list dir))
(delete-directory dir)
(if (= fails 0)
    (begin (printf "host-dce gate: ~a/~a passed\n" total total) (exit 0))
    (begin (printf "host-dce gate: ~a/~a passed (~a failed)\n" (- total fails) total fails) (exit 1)))
