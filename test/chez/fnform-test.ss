;; fnform-test.ss — R1 (bead jolt-hqpn): unique anon-fn letrec names +
;; source-form registration. A user-ns anon literal must be registered under a
;; deterministic jfn$<ns>/<def>$<n> name, that name must be what Chez's
;; inspector reports for the live closure ((io 'code) 'name), and the registry
;; must carry {form, ns, free-names}. Covers a literal inside a map, a nested
;; literal, a variadic literal, a literal capturing a local ONLY through a
;; nested literal, and the shadow case (fn [x] (+ y (let [y 1] y))). A
;; clojure.core-produced closure (partial) must NOT be jfn$-named (system gate).
;;   chez --script test/chez/fnform-test.ss
(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred) (set! total (+ total 1)) (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define (string-prefix? s pre)
  (let ((n (string-length s)) (m (string-length pre)))
    (and (>= n m) (string=? (substring s 0 m) pre))))

;; Compile+eval a Clojure source string in a namespace — the runtime eval path a
;; REPL-defined form goes through — returning the value.
(define (jolt-eval src ns)
  (jolt-compile-eval-form (jolt-ce-read src) ns))

;; The procedure name Chez's inspector reports, or #f for an unnamed procedure.
(define (closure-name c)
  (guard (e (#t #f))
    (let ((io (inspect/object c)))
      (let ((code (guard (e (#t #f)) (io 'code))))
        (and code (guard (e (#t #f)) (code 'name)))))))

;; A jolt vector's elements as a Scheme list.
(define (jvec->list v)
  (let loop ((s (jolt-seq v)) (acc '()))
    (if (jolt-nil? s) (reverse acc)
        (loop (seq-more s) (cons (seq-first s) acc)))))

(define (reg-ns name)
  (let ((e (image-fn-form-lookup name))) (and e (vector-ref e 1))))
(define (reg-frees name)
  (let ((e (image-fn-form-lookup name))) (and e (jvec->list (vector-ref e 2)))))
(define (reg-form-head name)
  (let ((e (image-fn-form-lookup name)))
    (and e (let ((s (jolt-seq (vector-ref e 0))))
             (and (not (jolt-nil? s)) (symbol-t-name (seq-first s)))))))

;; --- fixture: load a small app ns through the runtime eval path ---
(jolt-eval "(def config {:handler (fn [x] (* x 2)) :nested (fn [y] (fn [z] (+ y z)))})" "app")
(jolt-eval "(def v2 {:f (fn [a & more] (apply + a more))})" "app")
(jolt-eval "(def captured (let [base 10] (fn [x] (let [inner (fn [n] (+ n base))] (inner x)))))" "app")
(jolt-eval "(def shadowed (let [y 100] (fn [x] (+ y (let [y 1] y)))))" "app")
(jolt-eval "(def p (partial + 1))" "app")

;; --- registry: one entry per literal, name -> {form, ns, free-names} ---
(ok "config$0 registered with ns" (string=? (reg-ns "jfn$app/config$0") "app"))
(ok "config$0 form is an fn* form" (string=? (reg-form-head "jfn$app/config$0") "fn*"))
(ok "config$0 free-names empty" (equal? (reg-frees "jfn$app/config$0") '()))
(ok "config$1 (outer nested literal) registered"
    (and (string=? (reg-ns "jfn$app/config$1") "app")
         (equal? (reg-frees "jfn$app/config$1") '())))
(ok "config$2 (inner literal) free-names = y"
    (equal? (reg-frees "jfn$app/config$2") '("y")))
(ok "v2$0 (variadic) registered"
    (and (string=? (reg-ns "jfn$app/v2$0") "app")
         (equal? (reg-frees "jfn$app/v2$0") '())))
(ok "captured$0 free-names = base (captured only through the nested literal)"
    (equal? (reg-frees "jfn$app/captured$0") '("base")))
(ok "captured$1 free-names = base"
    (equal? (reg-frees "jfn$app/captured$1") '("base")))
(ok "shadowed$0 free-names = y (shadow case)"
    (equal? (reg-frees "jfn$app/shadowed$0") '("y")))

;; --- the live closure's inspector name equals the registered name ---
(define cfg (var-deref "app" "config"))
(define kh (keyword #f "handler"))
(define kn (keyword #f "nested"))
(ok "handler closure name" (string=? (closure-name (jolt-get cfg kh jolt-nil)) "jfn$app/config$0"))
(ok "nested closure name" (string=? (closure-name (jolt-get cfg kn jolt-nil)) "jfn$app/config$1"))
(ok "inner closure name" (string=? (closure-name ((jolt-get cfg kn jolt-nil) 3)) "jfn$app/config$2"))
(define v2 (var-deref "app" "v2"))
(define kf (keyword #f "f"))
(ok "variadic closure name" (string=? (closure-name (jolt-get v2 kf jolt-nil)) "jfn$app/v2$0"))
(ok "captured closure name" (string=? (closure-name (var-deref "app" "captured")) "jfn$app/captured$0"))
(ok "shadowed closure name" (string=? (closure-name (var-deref "app" "shadowed")) "jfn$app/shadowed$0"))

;; --- the closures still work (the letrec wrapper changed nothing) ---
(ok "handler calls" (eqv? ((jolt-get cfg kh jolt-nil) 5) 10))
(ok "nested calls" (eqv? (((jolt-get cfg kn jolt-nil) 3) 4) 7))
(ok "variadic calls" (eqv? ((jolt-get v2 kf jolt-nil) 1 2 3) 6))
(ok "captured calls" (eqv? ((var-deref "app" "captured") 7) 17))
(ok "shadowed calls" (eqv? ((var-deref "app" "shadowed") 2) 101))

;; A compiled literal has one variadic arity across all its closures. The
;; mask alone cannot tell [x] + [x y & more] apart from [x & more].
(jolt-eval "(defn make-rest [v]
              (fn ([x] (+ x v)) ([x y & more] [v x y (first more)])))" "app")
(let* ((factory (var-deref "app" "make-rest")) (a (factory 1)) (b (factory 2)))
  (ok "distinct captures share code, not a closure"
      (and (not (eq? a b)) (eq? (sa-procedure-code a) (sa-procedure-code b))
           (not (hashtable-contains? variadic-fixed-arity-tbl a))
           (not (hashtable-contains? variadic-fixed-arity-tbl b))))
  (collect)
  (ok "live closures keep their code's arity through GC"
      (and (eqv? 2 (variadic-fixed-arity-of a)) (eqv? 2 (variadic-fixed-arity-of b))
           (eqv? 4 (jolt-apply a (jolt-vector 3)))
           (equal? '(2 3 4 5) (jvec->list (jolt-apply b (jolt-vector 3 4 5)))))))
(ok "apply hands the variadic arity a lazy rest"
    (equal? '(9 1 2 3)
            (jvec->list
              (jolt-eval "(apply (make-rest 9) 1 2
                            (lazy-seq (cons 3 (cons 4 (lazy-seq (throw (Exception. \"too far\")))))))" "app"))))
(ok "apply passes short and long prefixes in order, with the rest intact"
    (jolt-eval "(every? #(= [1 2 3 4 5 6] (apply % 1 [2 3 4 5 6]))
                  [(fn [& r] r)
                   (fn [x & r] (cons x r))
                   (fn [x y & r] (concat [x y] r))
                   (fn [x y z & r] (concat [x y z] r))
                   (fn [x y z w & r] (concat [x y z w] r))])" "app"))
;; Hand-written wrappers may have the same code but different fixed counts. Defined at
;; top level, so that each call answers a closure of the one lambda.
(define (rest-wrapper x) (lambda args (cons x args)))
(define (rest-wrapper2 x) (lambda args (cons args x)))
(let ((a (rest-wrapper 1)) (b (rest-wrapper 2)) (c (rest-wrapper 3)))
  (ok "wrappers share code" (eq? (sa-procedure-code a) (sa-procedure-code b)))
  (jolt-register-variadic! 0 a)
  (jolt-register-variadic! 2 b)
  (ok "per-instance registrations stay separate"
      (and (eqv? (variadic-fixed-arity-of a) 0) (eqv? (variadic-fixed-arity-of b) 2)
           (not (variadic-fixed-arity-of c))))
  (jolt-register-variadic-literal! 1 c)
  (ok "...and beside a count registered for the code"
      (and (eqv? (variadic-fixed-arity-of a) 0) (eqv? (variadic-fixed-arity-of b) 2)
           (eqv? (variadic-fixed-arity-of c) 1))))
(let* ((a (jolt-register-variadic-literal! 1 (rest-wrapper2 1)))
       (b (jolt-register-variadic! 3 (rest-wrapper2 2))))
  (ok "...whichever was first"
      (and (eqv? (variadic-fixed-arity-of a) 1) (eqv? (variadic-fixed-arity-of b) 3))))
(let ((f (jolt-fnil values 0)))
  (ok "an fnil closure answers by its code"
      (and (eqv? (variadic-fixed-arity-of f) 3)
           (not (hashtable-contains? variadic-fixed-arity-tbl f)))))

;; --- clojure.core's own literals are registered too ---
;; They used to be excluded, so the seed prelude would stay byte-identical across
;; a mint -- and the consequence was that a closure core made (partial, comp, a
;; lazy seq from an overlay fn) could not be written to a state image at all.
;; Now core carries its source like any other namespace: the closure partial
;; returns is a registered literal, with a name and a registration to match.
(define pn (closure-name (var-deref "app" "p")))
(ok "a partial closure IS named" (and pn (string-prefix? pn "jfn$")))
(ok "...and its name resolves to a registration" (vector? (image-fn-form-lookup pn)))


;; a macro can splice a LIVE value into a fn body. A namespace or a var has a
;; rendering, by name, so the literal is registered...
(jolt-eval "(defmacro spliced-ns-fn [] (list 'fn '[x] (list 'str 'x *ns* (var clojure.core/inc))))" "app")
(jolt-eval "(def spliced {:f (spliced-ns-fn)})" "app")
(define spl-f (jolt-get (var-deref "app" "spliced") (keyword #f "f") jolt-nil))
(ok "a spliced namespace and var compile and run"
    (equal? (jolt-invoke spl-f "pfx ") "pfx app#'clojure.core/inc"))
(ok "...and their literal is registered"
    (let ((nm (closure-name spl-f)))
      (and nm (vector? (image-fn-form-lookup nm)))))
;; ...where emit-quoted has none for a fn, so that literal compiles UNREGISTERED
;; instead of failing the compilation (the Selmer regression)
(jolt-eval "(defmacro spliced-fn-fn [] (list 'fn '[x] (list inc 'x)))" "app")
(jolt-eval "(def spliced2 {:f (spliced-fn-fn)})" "app")
(define spl2-f (jolt-get (var-deref "app" "spliced2") (keyword #f "f") jolt-nil))
(ok "spliced-live-value literal compiles and runs" (eqv? (jolt-invoke spl2-f 1) 2))
(ok "spliced-live-value literal is unregistered (skipped, not fatal)"
    (let ((nm (closure-name spl2-f)))
      (or (not nm) (not (image-fn-form-lookup nm)))))

;; --- registrations are SOURCE TEXT, parsed on the first lookup -------------
;; The emitted registration carries the literal's source as text, wrapped in
;; (image-fn-form-src "…"): a UTF-8 bytevector constant in the compiled runtime
;; -- one byte per character, where a Chez string is four and the quoted
;; construction this replaces was a let* of allocations run at every process
;; start. The registry parses the text the first time a lookup asks for it.
(define (emit-src ns str)   ; the emitted Scheme text of one top-level form
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx ns)))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))
(define (has? s sub)
  (let ((ns (string-length s)) (nsub (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i nsub) ns) #f)
            ((string=? (substring s i (+ i nsub)) sub) #t)
            (else (loop (+ i 1)))))))
;; the raw table slot, untouched by any parse lookup
(define (raw-form name)
  (let ((e (fn-form-ref name))) (and e (vector-ref e 0))))

(let ((e (emit-src "app" "(def lazy1 {:f (fn [x] (* x 2))})")))
  (ok "a registration is emitted as source text"
      (has? e "(image-register-fn-form! \"jfn$app/lazy1$0\" (image-fn-form-src \"(fn* [x] (* x 2))\") \"app\" (jolt-vector )"))
  ;; ...followed by the class the literal compiles into (no live-names, no
  ;; maker: #f #f), which (class f) reports
  (ok "...carrying the literal's JVM class"
      (has? e "(jolt-vector ) #f #f \"app$fn__"))
  (ok "...and builds no quoted structure at load" (not (has? e "(jolt-symbol "))))
(let ((e (emit-src "app" "(def lazy2 {:a (fn [x] x) :b (fn [y] y)})")))
  (ok "several literals register as sibling calls, no let* header"
      (and (has? e "(begin (image-register-fn-form! \"jfn$app/lazy2$0\"")
           (has? e " (image-register-fn-form! \"jfn$app/lazy2$1\"")
           (not (has? e "(let* ((_q$")))))
(jolt-eval "(def lazy1 {:f (fn [x] (* x 2))})" "app")
(ok "before the first lookup the slot holds the bytes" (bytevector? (raw-form "jfn$app/lazy1$0")))
(ok "the first lookup parses the form" (string=? (reg-form-head "jfn$app/lazy1$0") "fn*"))
(ok "...and caches it in the slot" (not (bytevector? (raw-form "jfn$app/lazy1$0"))))
(ok "the parsed form carries no reader position"
    (let ((form (vector-ref (image-fn-form-lookup "jfn$app/lazy1$0") 0)))
      (jolt-nil? (jolt-get (jolt-meta form) (keyword #f "line") jolt-nil))))

;; Round-trip fidelity: the text reads back to the SAME construction the
;; registration used to carry (emit-quoted, the image writer's view of a form),
;; for every literal kind a fn body can hold. The back end checks exactly this
;; before it emits text, so a form that fails here would fall back instead; the
;; rows pin that the common kinds never do.
(define emit-quoted (var-deref "jolt.backend-scheme" "emit-quoted"))
(define fnsrc-src (var-deref "jolt.backend-scheme" "fnsrc-src"))
(define (quoted-text f) (jolt-invoke1 emit-quoted f))
(define (round-trips? src)
  (let* ((f (jolt-ce-read src))
         (t (jolt-invoke1 fnsrc-src f))
         (back (image-fn-form-parse t)))
    (string=? (quoted-text back) (quoted-text f))))
(for-each
  (lambda (src) (ok (string-append "source round-trips: " src) (round-trips? src)))
  (list "(fn* [^long n ^String s] (/ (+ n 1/2) 2))"
        "(fn* [] [##Inf ##-Inf ##NaN 1.5 -2 12345678901234567890 1.0E10 -0.0 0])"
        "(fn* [] [\\a \\newline \\space \\tab \\( \\\\ \\u00e9])"
        "(fn* [] [\"a\\\"b\\nc\\\\d\\t\\u00e9\" :k :ns/k nil true false])"
        "(fn* [] [#{3 1 2} {:b 2 :a 1} (quote sym) (quote ns/sym) () (1 2) [1 [2]]])"
        "(fn* [] {:a 1 :b 2 :c 3 :d 4 :e 5 :f 6 :g 7 :h 8 :i 9 :j 10})"
        "(fn* [] [#\"a\\\\d\\\"\" #inst \"2020-01-02T00:00:00Z\" #uuid \"3b241101-e2bb-4255-8caf-4136c566a962\" 1.5M #foo/bar [1 2]])"
        "(fn* [x] (fn* [y] (fn* [z] (+ x y z))))"
        "(fn* [^{:tag long :foo true} n] (let [x (quote ^:kw q)] n))"
        "(fn* [] (clojure.core// 1 2))"
        "(fn* [] (.foo Foo. a.b/c))"))

;; A form with no source rendering (a macro spliced a live class value into the
;; body) still registers, through the quoted construction it always used -- as
;; a form, never as text.
(jolt-eval "(defmacro cls-fn [] (list 'fn '[x] (list 'instance? String 'x)))" "app")
(let ((e (emit-src "app" "(def clsf {:f (cls-fn)})")))
  (ok "an unrenderable literal falls back to the quoted construction"
      (and (has? e "(let* ((_q$0") (has? e "(jolt-class-for "))))
(jolt-eval "(def clsf {:f (cls-fn)})" "app")
(ok "...and registers a form, not text"
    (and (vector? (image-fn-form-lookup "jfn$app/clsf$0"))
         (not (bytevector? (raw-form "jfn$app/clsf$0")))))

;; The minted seed carries every core literal as text: no quoted construction
;; is left in it.
(define (file-has? path sub)
  (has? (call-with-port (open-input-file path) get-string-all) sub))
(ok "the seed prelude registers every literal as source text"
    (not (file-has? "host/chez/seed/prelude.ss" "(let* ((_q$0")))
(ok "the seed image registers every literal as source text"
    (not (file-has? "host/chez/seed/image.ss" "(let* ((_q$0")))


;; --- direct-link: a top-level do splices per statement, and each statement
;; inherits the namespace. The direct-link arm re-enters emit-top-form per
;; statement, and a statement carries no :ns of its own -- rebound to nil,
;; every fn literal in a non-def statement (a deftype method body, a defmethod's
;; fn) was emitted unnamed and unregistered, and a reify instance holding one
;; refused to dump.
(jolt-eval "(def dl-holder (atom nil))" "app")
((var-deref "jolt.backend-scheme" "set-direct-link!") #t)
(define dl-closure
  (guard (e (#t ((var-deref "jolt.backend-scheme" "set-direct-link!") #f) (raise e)))
    (jolt-eval "(do (reset! dl-holder (fn [x] (+ x 1))) @dl-holder)" "app")))
((var-deref "jolt.backend-scheme" "set-direct-link!") #f)
(ok "do-spliced literal is named under direct-link"
    (string-prefix? (or (closure-name dl-closure) "") "jfn$app/$"))
(ok "do-spliced literal is registered"
    (and (closure-name dl-closure) (image-fn-form-lookup (closure-name dl-closure)) #t))

;; --- non-def literals: the counter is per NAMESPACE, not per top-level form.
;; Per form, every deftype method body and every defmethod in a namespace was
;; jfn$<ns>/$0 and the registrations overwrote each other -- an image restore
;; of one such closure came back with the LAST form's source.
(define anon-a (jolt-eval "(let [f (fn [x] (* x 2))] f)" "app2"))
(define anon-b (jolt-eval "(let [f (fn [x] (* x 3))] f)" "app2"))
(ok "two top-level forms' literals have distinct names"
    (and (closure-name anon-a) (closure-name anon-b)
         (not (string=? (closure-name anon-a) (closure-name anon-b)))))
(ok "...and both registrations survive"
    (and (closure-name anon-a) (closure-name anon-b)
         (image-fn-form-lookup (closure-name anon-a))
         (image-fn-form-lookup (closure-name anon-b))
         (string=? (reg-form-head (closure-name anon-a)) "fn*")
         #t))

;; --- the label's separators cannot be forged by a name's own characters.
;; The name is jfn$<ns>/<def>$<n>: munge-chars never emits a `/`, and the
;; reader never lets one into a namespace or def name, so the `/` is
;; unambiguous. A `$` is not: it also starts an escape ($$ for a literal `$`,
;; $U..$ for a control char), so with `$` as the separator ns "a$" + def "c"
;; and ns "a" + def "$c" were both jfn$a$$$c$0 and the second registration
;; overwrote the first. Rows use the runtime eval path with the ns handed in
;; directly, since that is how an unusual ns name reaches the emitter.
(define (reg-form-text name)
  (let ((e (image-fn-form-lookup name))) (and e (jolt-pr-str (vector-ref e 0)))))
(define (closure-of ns nm) (var-deref ns nm))
(jolt-eval "(def c (let [f (fn [x] (* x 10))] f))" "a$")
(jolt-eval "(def $c (let [f (fn [x] (* x 20))] f))" "a")
(ok "a `$` in a namespace name cannot forge the ns/def separator"
    (let ((n1 (closure-name (closure-of "a$" "c")))
          (n2 (closure-name (closure-of "a" "$c"))))
      (and n1 n2 (not (string=? n1 n2)))))
(ok "...and both registrations survive with their own source"
    (and (has? (or (reg-form-text (closure-name (closure-of "a$" "c"))) "") "10")
         (has? (or (reg-form-text (closure-name (closure-of "a" "$c"))) "") "20")))
(jolt-eval "(def $c (let [f (fn [x] (* x 30))] f))" "x\x01;")
(jolt-eval "(def c (let [f (fn [x] (* x 40))] f))" "x\x01;$")
(ok "a control char + `$` in a namespace name cannot forge it either"
    (let ((n1 (closure-name (closure-of "x\x01;" "$c")))
          (n2 (closure-name (closure-of "x\x01;$" "c"))))
      (and n1 n2 (not (string=? n1 n2))
           (has? (or (reg-form-text n1) "") "30")
           (has? (or (reg-form-text n2) "") "40"))))
(ok "the label is munge-chars over the fqn, not a plain-text substitution"
    (string=? (or (closure-name (closure-of "a$" "c")) "") "jfn$a$$/c$0"))

;; --- a NAMED inner literal is keyed by its scope, not by its name alone.
;; Bound under <name>$jf<n> with the counter per def, `mapi` in def a and
;; `mapi` in def b (or in two namespaces) both registered as mapi$jf0, and
;; an image restore of a's closure came back with b's source. The label is
;; now jfn$<ns>/<def>$<n>/<name>: the anon label plus the name, so the
;; registry key is unique and a backtrace still knows what the user called it.
(jolt-eval "(def a (let [mapi (fn mapi [x] (* x 2))] mapi))" "app")
(jolt-eval "(def b (let [mapi (fn mapi [x] (* x 3))] mapi))" "app")
(jolt-eval "(def a (let [mapi (fn mapi [x] (* x 4))] mapi))" "app.other")
(ok "same-named inner fns in two defs have distinct names"
    (let ((n1 (closure-name (closure-of "app" "a")))
          (n2 (closure-name (closure-of "app" "b"))))
      (and n1 n2 (not (string=? n1 n2)))))
(ok "...and in two namespaces"
    (let ((n1 (closure-name (closure-of "app" "a")))
          (n3 (closure-name (closure-of "app.other" "a"))))
      (and n1 n3 (not (string=? n1 n3)))))
(ok "each keeps its own registration"
    (and (has? (or (reg-form-text (closure-name (closure-of "app" "a"))) "") "(* x 2)")
         (has? (or (reg-form-text (closure-name (closure-of "app" "b"))) "") "(* x 3)")
         (has? (or (reg-form-text (closure-name (closure-of "app.other" "a"))) "") "(* x 4)")))
(ok "a named inner literal's label is the anon label plus its name"
    (string=? (or (closure-name (closure-of "app" "a")) "") "jfn$app/a$0/mapi"))
;; The runtime eval path used to bind a named inner literal under <ns>/<name>
;; and register nothing, so the closure dumped from a build but refused from
;; a `jolt run` session. Registration is the same on both paths now.
(ok "a named inner literal is registered on the runtime eval path"
    (string=? (or (reg-form-head "jfn$app/a$0/mapi") "") "fn*"))
(let ((e (emit-src "app" "(def a (let [mapi (fn mapi [x] (* x 2))] mapi))")))
  (ok "...and the emitted text registers it under the same label"
      (has? e "(image-register-fn-form! \"jfn$app/a$0/mapi\"")))
;; A def's DIRECT named init is the var's root: it is not a literal to
;; register, and its frame keeps the <ns>/<name> the source registry keys on.
(jolt-eval "(defn direct [x] (inc x))" "app")
(ok "a def's direct named init still binds under ns/name"
    (string=? (or (closure-name (closure-of "app" "direct")) "") "app/direct"))
(ok "...and is not registered as a literal" (not (image-fn-form-lookup "app/direct")))
;; A backtrace shows the named literal as <ns>/<def>/<name>, the way
;; clojure.stacktrace demunges user$f$mapi__12; the counter is a compiler
;; artifact. An anonymous literal's label reads as Clojure demunges the class the
;; JVM compiles it into (ns$def$fn__n -> ns/def/fn--n).
(ok "display: named literal" (string=? (srcreg-display-name "jfn$app/a$0/mapi") "app/a/mapi"))
(ok "display: named literal outside a def" (string=? (srcreg-display-name "jfn$app/$0/f") "app/f"))
(ok "display: anon literal" (string=? (srcreg-display-name "jfn$app/a$0") "app/a/fn--0"))
(ok "display: anon literal outside a def" (string=? (srcreg-display-name "jfn$app/$12") "app/fn--12"))
(ok "display: anon literal's parts are demunged" (string=? (srcreg-display-name "jfn$a$$b/c$P$3") "a$b/c'/fn--3"))
(ok "display: a user name is left alone" (string=? (srcreg-display-name "jfn") "jfn"))
;; the inline splicer alpha-renames a named literal inside a spliced callee
;; (step-boom -> step-boom__il22); that artifact is stripped from the label too
(ok "display: splicer rename stripped from the name part"
    (string=? (srcreg-display-name "jfn$app.core/-main$0/step-boom__il22") "app.core/-main/step-boom"))
(ok "display: splicer rename stripped from a bare frame" (string=? (srcreg-display-name "step-boom__il7") "step-boom"))

;; --- a runtime eval's literals last as long as their code ----------------------
;; clojure.core/eval in a loop mints a fresh name per literal per call. A strong
;; registry kept every one of them, and the code its maker holds, for good; the
;; registration of a closure still alive must survive, and the code a load
;; compiled keeps its registration whether or not anything still holds it.
(define core-eval (var-deref "clojure.core" "eval"))
(define (full-collect) (collect (collect-maximum-generation)) (collect (collect-maximum-generation)))
(define (tbl-size sym) (if (top-level-bound? sym) (hashtable-size (top-level-value sym)) 0))
(define (registered-count)
  (apply + (map tbl-size '(fn-form-tbl fn-form-tbl/w fn-pos-tbl fn-pos-tbl/w))))
(define (eval-fresh-literal! i)
  (set-chez-ns! "app")
  (core-eval (jolt-ce-read (string-append "(let [k " (number->string i) "] (fn [x] (+ x k)))"))))
(define held (eval-fresh-literal! -1))
(define held-name (closure-name held))
(define held-class (fn-literal-class held))
(full-collect)
(let ((before (registered-count)))
  (let loop ((i 0)) (when (< i 300) (eval-fresh-literal! i) (loop (+ i 1))))
  (full-collect)
  (ok "eval'd literals nothing holds are not kept registered"
      (< (- (registered-count) before) 30)))
(ok "a held eval'd closure is still registered"
    (and (string? held-name) (image-fn-form-lookup held-name) #t))
(ok "...and still reports its class"
    (and (string? held-class) (equal? held-class (fn-literal-class held))))
(ok "...and still runs" (eqv? (held 1) 0))
(full-collect)
(ok "a load's registration stays with no closure held"
    (and (image-fn-form-lookup "jfn$app/config$0") #t))

;; A literal registered again moves from the transient tables to the strong ones,
;; and its closures stay registered at every moment of that: an unlocked lookup
;; that straddles the move sees the entry in neither table, and (class f) would
;; memoize the miss.
(define race-n 40000)
(define race-names
  (let ((v (make-vector race-n)))
    (do ((i 0 (+ i 1))) ((= i race-n) v)
      (vector-set! v i (symbol->string (string->symbol (string-append "jfn$race/f$" (number->string i))))))))
(define (race-register! nm)
  (image-register-fn-form! nm (image-fn-form-src "(fn* [x] x)") "race" (jolt-vector) #f #f "race$f"))
(jolt-with-fn-forms-transient #t
  (lambda () (vector-for-each race-register! race-names)))
(define race-at 0)
(define race-misses 0)
(define race-done? #f)
(define race-mu (make-mutex))
(define race-cv (make-condition))
(fork-thread
  (lambda ()
    (let loop ()
      (let ((i race-at))
        (when (< i race-n)
          (unless (fn-literal-class-of-name (vector-ref race-names i))
            (set! race-misses (+ race-misses 1)))
          (loop))))
    (with-mutex race-mu (set! race-done? #t) (condition-signal race-cv))))
(do ((i 0 (+ i 1))) ((= i race-n))
  (set! race-at i)
  (race-register! (vector-ref race-names i)))
(set! race-at race-n)
(with-mutex race-mu (let wait () (unless race-done? (condition-wait race-cv race-mu) (wait))))
(ok "a literal registered again is never seen unregistered" (= race-misses 0))
(ok "...and ends in the strong table"
    (begin
      (fn-reg-flush!)
      (and (hashtable-ref fn-form-tbl (vector-ref race-names 0) #f)
           (not (hashtable-contains? fn-form-tbl/w (vector-ref race-names 0))))))

(printf "\nfnform gate: ~a/~a passed\n" (- total fails) total)
(exit (if (> fails 0) 1 0))
