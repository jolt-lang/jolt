;; deferred-fn-test.ss — a top-level fn def compiled on its first call (#1820).
;; With defer-fns? on, the back end marks the init of a root fn def
;; (jolt-deferrable-fn MASK VFIXED INIT) (lambda.clj emit-def-fn-init),
;; and the runtime's in-process eval makes the var's value a stand-in that
;; compiles INIT when it is first called (rt.ss jolt-make-deferred-fn). Pins:
;;   - which defs are marked, and the arity facts the mark carries;
;;   - that a marked def really is left uncompiled until its first call, which is
;;     the point, and that nothing observable differs before or after;
;;   - the defs that must NOT be deferred, and the modes that turn it off.
;;   chez --script test/chez/deferred-fn-test.ss
(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred) (set! total (+ total 1)) (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

(define (jolt-eval src ns) (jolt-compile-eval-form (jolt-ce-read src) ns))
(define (emit-src ns str)
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx ns)))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))
(define (has? s sub)
  (let ((ns (string-length s)) (nsub (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i nsub) ns) #f)
            ((string=? (substring s i (+ i nsub)) sub) #t)
            (else (loop (+ i 1)))))))
(define (marked? ns src) (has? (emit-src ns src) "(jolt-deferrable-fn "))
(define (set-defer! on) ((var-deref "jolt.backend-scheme" "set-defer-fns!") on))

;; a var's value is a stand-in still waiting for its first call
(define (pending? v)
  (and (wrapper-procedure? v)
       (deferred-fn? (wrapper-procedure-data v))
       (deferred-fn-code (wrapper-procedure-data v))
       #t))
(define (compiled? v)
  (and (wrapper-procedure? v)
       (deferred-fn? (wrapper-procedure-data v))
       (not (deferred-fn-code (wrapper-procedure-data v)))))
(define (root ns name) (var-deref ns name))
;; what a thunk throws, as the JVM's Throwable.toString would print it
(define (throw-text thunk)
  (guard (e (#t (let ((t (jolt-throwable-tostring (jolt-unwrap-throw e))))
                  (if (string? t) t "?"))))
    (thunk)
    #f))

(set-defer! #t)

;; --- the mark and its arity facts -------------------------------------------
(ok "a fixed-arity defn is marked with its mask"
    (has? (emit-src "dfa" "(defn f1 [x] x)") "(jolt-deferrable-fn 2 #f "))
(ok "a variadic defn: every count from its fixed one, and that fixed count"
    (has? (emit-src "dfa" "(defn f2 [a & r] r)") "(jolt-deferrable-fn -2 1 "))
(ok "a multi-arity defn ORs its arities"
    (has? (emit-src "dfa" "(defn f3 ([] 0) ([a b] a) ([a b c & r] r))") "(jolt-deferrable-fn -3 3 "))
(ok "(def f (fn ...)) is marked too" (marked? "dfa" "(def f4 (fn [x] x))"))

;; --- what is not marked ------------------------------------------------------
(ok "not a fn" (not (marked? "dfa" "(def n1 42)")))
(ok "a fn made by a call" (not (marked? "dfa" "(def n2 (comp inc inc))")))
(ok "a def under a let: its init closes over the local"
    (not (marked? "dfa" "(let [k 1] (defn n3 [] k))")))
(ok "a fn that hands out its own name"
    (not (marked? "dfa" "(defn n4 [] n4)")))
(ok "...including from a nested fn"
    (not (marked? "dfa" "(defn n5 [] (fn [] n5))")))
(ok "...and as a call ARGUMENT, not the callee"
    (not (marked? "dfa" "(defn n6 [x] (if x (n6 nil) (map n6 [])))")))
(ok "...and calling itself from a nested fn, which captures it"
    (not (marked? "dfa" "(defn n9 [n] (lazy-seq (cons n (n9 (inc n)))))")))
(ok "calling itself by name is fine" (marked? "dfa" "(defn y1 [n] (if (pos? n) (y1 (dec n)) n))"))
(ok "a defmacro is not deferred" (not (marked? "dfa" "(defmacro n7 [x] x)")))
(set-defer! #f)
(ok "nothing is marked with defer-fns? off" (not (marked? "dfa" "(defn n8 [x] x)")))
(set-defer! #t)

;; --- a marked def compiles on its first call --------------------------------
(jolt-eval "(defn add1 [x] (inc x))" "dfr")
(define add1 (root "dfr" "add1"))
(ok "loaded, not yet compiled" (pending? add1))
(ok "its arity mask is the compiled fn's, before it exists"
    (= (procedure-arity-mask add1) 2))
(ok "the first call answers" (eqv? (jolt-invoke add1 41) 42))
(ok "...and compiled it" (compiled? add1))
(ok "the var still holds the same object" (eq? add1 (root "dfr" "add1")))
(ok "later calls answer" (eqv? (add1 1) 2))
(ok "a compiled stand-in reports its body's code name"
    (equal? (sa-procedure-code-name add1) "dfr/add1"))
(jolt-eval "(defn never [x] (str \"never\" x))" "dfr")
(ok "a def nothing calls is never compiled" (pending? (root "dfr" "never")))

;; looking inside a stand-in (the sa-procedure-* seam) compiles it, and sees
;; the eagerly compiled fn's code
(jolt-eval "(defn looked [x] (+ x 1))" "dfr")
(ok "a pending stand-in reports its body's code name"
    (equal? (sa-procedure-code-name (root "dfr" "looked")) "dfr/looked"))
(ok "...which compiled it" (compiled? (root "dfr" "looked")))
(ok "any other procedure is its own body"
    (let ((p (lambda (x) x))) (eq? (jolt-procedure-body p) p)))

;; a throw from a deferred fn is the throw the eagerly compiled fn makes: a
;; wrong-arity first call, and an error inside the body
(jolt-eval "(defn two [a b] [a b])" "dfr")
(jolt-eval "(defn boom [m] (inc (:k m)))" "dfr")
(set-defer! #f)
(jolt-eval "(defn two [a b] [a b])" "dfe")
(jolt-eval "(defn boom [m] (inc (:k m)))" "dfe")
(set-defer! #t)
(ok "the eager twins are not deferred" (not (wrapper-procedure? (root "dfe" "two"))))
(let ((d (throw-text (lambda () (jolt-invoke (root "dfr" "two") 1))))
      (e (throw-text (lambda () (jolt-invoke (root "dfe" "two") 1)))))
  (ok "a wrong-arity first call throws what the eager fn throws"
      (and d (has? d "Wrong number of args") (equal? (has? d "two") (has? e "two")))))
(let ((d (throw-text (lambda () (jolt-eval "(boom {})" "dfr"))))
      (e (throw-text (lambda () (jolt-eval "(boom {})" "dfe")))))
  (ok "a throw from a deferred body is the eager fn's throw" (and d (equal? d e))))

;; the def's hoisted constants are bound as it loads, deferred or not: a
;; protocol call site snapshots its protocol there, so a fn first called after
;; the protocol is redefined still dispatches through the one it loaded against
(define (protocol-redef ns)
  (jolt-eval "(defprotocol P (m [x]))" ns)
  (jolt-eval "(defrecord R [] P (m [_] :rec))" ns)
  (jolt-eval "(defn c [x] (m x))" ns)
  (jolt-eval "(defprotocol P (m [x]))" ns)
  (guard (e (#t 'threw)) (jolt-eval "(c (->R))" ns)))
(set-defer! #f)
(define eager-redef (protocol-redef "dfpe"))
(set-defer! #t)
(define deferred-redef (protocol-redef "dfpd"))
(ok "the protocol site was deferred" (wrapper-procedure? (root "dfpd" "c")))
(ok "a site's constants are bound when the def loads, not on its first call"
    (and (not (eq? eager-redef 'threw)) (jolt= deferred-redef eager-redef)))

;; apply hands a variadic fn its rest as a seq, unrealized: the stand-in is
;; registered as variadic before it is ever called
(jolt-eval "(defn firsts [& xs] (take 3 xs))" "dfr")
(ok "variadic stand-in registered before its first call"
    (and (pending? (root "dfr" "firsts"))
         (eqv? (variadic-fixed-arity-of (root "dfr" "firsts")) 0)))
(ok "apply over an infinite seq does not realize it"
    (jolt= (jolt-eval "(vec (apply firsts (range)))" "dfr")
           (jolt-eval "[0 1 2]" "dfr")))

;; identity and metadata are the var's object's, as for any def
(jolt-eval "(defn ^{:doc \"d\"} documented [x] x)" "dfr")
(ok "var metadata intact"
    (equal? (jolt-eval "(:doc (meta #'documented))" "dfr") "d"))
(ok "two defs of the same source are two objects"
    (begin (jolt-eval "(defn same1 [x] x)" "dfr") (jolt-eval "(defn same2 [x] x)" "dfr")
           (not (eq? (root "dfr" "same1") (root "dfr" "same2")))))
(jolt-eval "(defn me [] me)" "dfr")
(ok "a fn that returns itself is that var's value (it is not deferred)"
    (eq? (jolt-invoke (root "dfr" "me")) (root "dfr" "me")))

;; --- concurrent first calls --------------------------------------------------
;; every thread gets the right answer, and the stand-in ends up compiled once
(jolt-eval "(defn sq [x] (* x x))" "dfr")
(define sq (root "dfr" "sq"))
(define results (make-vector 8 #f))
(define threads
  (map (lambda (i) (fork-thread (lambda () (vector-set! results i (sq i))))) (iota 8)))
(let wait () (unless (for-all (lambda (i) (vector-ref results i)) (iota 8)) (sleep (make-time 'time-duration 1000000 0)) (wait)))
(ok "concurrent first calls all answer"
    (equal? (vector->list results) (map (lambda (i) (* i i)) (iota 8))))
(ok "...and leave it compiled" (compiled? sq))

;; --- glue is interpreted; a closure or a loop is compiled -------------------
;; Once a root fn def is a stand-in, what is left of most top-level forms runs
;; once and keeps nothing, so jolt-eval-top-form hands it to Chez's interpreter
;; (rt.ss). A form that makes a closure it keeps, or that loops, is compiled as
;; before: interpreted, a loop ran 50-75x slower.
(define (compiled-form? ns src)
  (let ((compile? (box #f)))
    (dfi-walk (read (open-input-string (emit-src ns src))) compile?)
    (unbox compile?)))
(define loop-src "(loop [i 0 acc 0] (if (< i 5000000) (recur (inc i) (+ acc (bit-and i 7))) acc))")
(ok "a def of a constant is interpreted" (not (compiled-form? "dfl" "(def k {:a [1 2] :b \"s\"})")))
(ok "a defn is interpreted: its body waits for the first call"
    (not (compiled-form? "dfl" "(defn plus1 [x] (inc x))")))
(ok "a def whose init makes a closure is compiled"
    (compiled-form? "dfl" "(def twice-inc (comp inc (fn [x] (* 2 x))))"))
(ok "a def whose init loops is compiled"
    (compiled-form? "dfl" (string-append "(def at-top " loop-src ")")))
(ok "a top-level dotimes is compiled" (compiled-form? "dfl" "(dotimes [i 3] (bit-and i 3))"))
(ok "a top-level doseq is compiled" (compiled-form? "dfl" "(doseq [i [1 2 3]] (bit-and i 3))"))
;; either evaluator binds the same value and raises the same error; the
;; instrumenting mode is the one that compiles every form
(define (both-ways thunk)
  (let ((interpreted (thunk)))
    (sa-profile-instrument! #t)
    (let ((compiled (guard (e (#t (sa-profile-instrument! #f) (raise e))) (thunk))))
      (sa-profile-instrument! #f)
      (cons interpreted compiled))))
(let ((r (both-ways (lambda () (jolt-eval "(def k {:a [1 2] :b \"s\"})" "dfl") (root "dfl" "k")))))
  (ok "an interpreted def binds what a compiled one binds"
      (and (jolt= (car r) (cdr r))
           (jolt= (car r) (jolt-eval "{:a [1 2] :b \"s\"}" "dfl")))))
(let ((r (both-ways (lambda () (throw-text (lambda () (jolt-eval "(def bad (/ 1 0))" "dfl")))))))
  (ok "an interpreted form raises what a compiled one raises"
      (and (string? (car r)) (equal? (car r) (cdr r)))))
;; and the loop really is compiled: a def whose init loops costs what the same
;; loop costs inside a fn. The bound leaves an order of magnitude either way.
(define (ms thunk) (let ((t0 (real-time))) (thunk) (- (real-time) t0)))
(define (best-ms thunk) (min (ms thunk) (ms thunk) (ms thunk)))
(jolt-eval (string-append "(defn in-fn [] " loop-src ")") "dfl")
(jolt-eval "(in-fn)" "dfl")
(let ((fn-ms (best-ms (lambda () (jolt-eval "(in-fn)" "dfl"))))
      (def-ms (best-ms (lambda () (jolt-eval (string-append "(def at-top " loop-src ")") "dfl"))))
      (dotimes-ms (best-ms (lambda () (jolt-eval "(dotimes [i 5000000] (bit-and i 3))" "dfl")))))
  (ok "a def whose init loops runs compiled"
      (and (eqv? (root "dfl" "at-top") (jolt-eval "(in-fn)" "dfl"))
           (< def-ms (+ 60 (* 8 fn-ms)))))
  (ok "a top-level dotimes runs compiled" (< dotimes-ms (+ 60 (* 8 fn-ms)))))

;; --- anon fn names do not depend on which fn is called first ----------------
;; A fn literal takes its jfn$ns/$N number when its form is emitted, as the form
;; loads, so a backtrace names the same literal whichever method the program
;; calls first, and the same with deferral on as with it off.
(define (method-names ns order)
  (jolt-eval "(defmulti mm :t)" ns)
  (jolt-eval "(defmethod mm :a [m] (mapv (fn [x] x) [m]))" ns)
  (jolt-eval "(defmethod mm :b [m] m)" ns)
  (jolt-eval "(defn after [m] (mapv (fn [x] x) [m]))" ns)
  (let ((nm (lambda (k) (cons k (sa-procedure-code-name
                                 (jolt-eval (string-append "(get (methods mm) " k ")") ns))))))
    (let ((names (map nm order)))
      (list (cdr (assoc ":a" names)) (cdr (assoc ":b" names))
            (throw-text (lambda () (jolt-eval "(after 1)" ns)))
            (sa-procedure-code-name (jolt-eval "(first (after (fn [y] y)))" ns))))))
(set-defer! #f)
(define eager-names (method-names "dfn" '(":a" ":b")))
(set-defer! #t)
(jolt-eval "(remove-ns 'dfn)" "user")
((var-deref "jolt.backend-scheme" "seed-fnsrc-ns-counter!") "dfn" 0)
(define deferred-names (method-names "dfn" '(":b" ":a")))
(ok "a method's fn is $0, the literal inside it $1, the next method's $2"
    (and (equal? (car eager-names) "jfn$dfn/$0") (equal? (cadr eager-names) "jfn$dfn/$2")))
(ok "...with deferral on, whichever is called first" (equal? deferred-names eager-names))

;; --- a first call does not run jolt's compiler -------------------------------
;; What waits for a fn's first call is the Scheme compile of code already
;; emitted. A first call made while clojure.core fns the analyzer and emitter
;; run on are redefined answers as a later call does, and a fn defined before a
;; root is rewritten and first called after it answers what its twin, compiled
;; before the write, answers.
(define (def-n! ns prefix n)
  (do ((i 0 (+ i 1))) ((= i n))
    (jolt-eval (string-append "(defn " prefix (number->string i) " [x] (let [a (+ x " (number->string i)
                              ") b (str a)] (if (> (count b) 1) [a b] (vec (map inc [a])))))")
               ns)))
(def-n! "dfo" "p" 12)
(jolt-eval "(defn late [c] [(first c) (peek c) (reduce + c)])" "dfo")
(jolt-eval "(defn early [c] [(first c) (peek c) (reduce + c)])" "dfo")
(jolt-eval "(early [1 2])" "dfo")
(ok "a defn waits for its first call"
    (and (pending? (root "dfo" "p0")) (pending? (root "dfo" "late")) (compiled? (root "dfo" "early"))))
(ok "a first call under with-redefs of compiler-used core fns answers"
    (jolt= (jolt-eval "(with-redefs [clojure.core/mapv (fn [& _] (throw (ex-info \"poisoned mapv\" {})))
                                     clojure.core/assoc (fn [& _] (throw (ex-info \"poisoned assoc\" {})))
                                     clojure.core/update (fn [& _] (throw (ex-info \"poisoned update\" {})))]
                         [(p0 1) (p11 1)])" "dfo")
           (jolt-eval "[[2] [12 \"12\"]]" "dfo")))
(ok "...and it compiled there" (and (compiled? (root "dfo" "p0")) (pending? (root "dfo" "p1"))))
(define (rewrite-root! ns name)
  (let* ((cell (jolt-var ns name)) (old (var-cell-root cell)))
    (jolt-eval (string-append "(alter-var-root #'" ns "/" name " (fn [f] (fn [& _] :patched)))") "dfo")
    (lambda () (var-root-set! cell old))))
(let* ((undo (map (lambda (nm) (rewrite-root! "clojure.core" nm)) '("first" "peek" "reduce")))
       (still-waiting (pending? (root "dfo" "late")))
       (late (jolt-eval "(late [1 2])" "dfo"))
       (early (jolt-eval "(early [1 2])" "dfo"))
       (p1 (jolt-eval "(p1 1)" "dfo")))
  (for-each (lambda (u) (u)) undo)
  (ok "a root write leaves a waiting fn waiting" still-waiting)
  (ok "a fn first called after a root write answers what its compiled twin answers" (jolt= late early))
  (ok "...and a waiting fn that does not use the root is untouched" (jolt= p1 (jolt-eval "[3]" "dfo")))
  (ok "...and both follow the roots written back"
      (and (jolt= (jolt-eval "(late [1 2])" "dfo") (jolt-eval "(early [1 2])" "dfo"))
           (jolt= (jolt-eval "(early [1 2])" "dfo") (jolt-eval "[1 2 3]" "dfo")))))

;; --- where deferral does not apply ------------------------------------------
;; the text the AOT cache compiles as a file: the mark is the identity macro
(let ((txt (emit-src "dfc" "(defn filed [x] (* 3 x))")))
  (eval (read (open-input-string txt)) (interaction-environment))
  (ok "compiled as text, the mark is INIT itself"
      (let ((v (root "dfc" "filed")))
        (and (procedure? v) (not (wrapper-procedure? v)) (eqv? (v 2) 6)))))
;; under jolt.profile instrumentation, code compiles as it loads
(sa-profile-instrument! #t)
(jolt-eval "(defn counted [x] x)" "dfi")
(sa-profile-instrument! #f)
(ok "nothing is deferred while instrumenting"
    (not (wrapper-procedure? (root "dfi" "counted"))))

(printf "deferred-fn: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))
