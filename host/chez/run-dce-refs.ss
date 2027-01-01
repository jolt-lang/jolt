;; run-dce-refs.ss — DCE reference-collection gate (dce.ss).
;;
;; App-form ref collection must union an IR walk (dce-collect-refs over :var/
;; :the-var nodes) with a text scan (dce-sexp-refs) of the emitted Scheme, so a
;; literal (var-deref "ns" "nm") spliced into an emitted form by a macro — with no
;; corresponding :var IR node — still roots its target. The IR walk alone misses it;
;; the prelude path (dce-blob-records) already scans text, and dce-app-refs mirrors
;; that for app records. This gate pins both halves and the gap between them.
;;
;;   chez --script host/chez/run-dce-refs.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
(load "host/chez/dce.ss")
;; load the full stdlib so var-cell-lookup resolves every bail/compile-ref
(load "host/chez/loader.ss")
;; java/ffi.ss is not in the gate boot: the bare-varargs compile entry it defines
;; (jolt.host/ffi-varargs-compile) is a dce-compile-ref the existence gate must
;; find, as every other jolt driver that has ffi does.
(load "host/chez/java/ffi.ss")

(define analyze (var-deref "jolt.analyzer" "analyze"))

(define (has? x lst) (if (member x lst) #t #f))

;; an IR node with NO :var/:the-var child (a plain constant) — its emitted scheme
;; carries no var reference, so the IR walk finds nothing.
(define ir (analyze (make-analyze-ctx "app.core") (jolt-ce-read "42")))
(gate-check "constant IR has no var refs" (dce-collect-refs '() ir) '())

;; the same form's emitted scheme, but carrying a literal string-keyed var-deref
;; spliced in (as a macro might emit raw scheme). The IR walk misses it; the text
;; scan and the union both catch it.
(define str "(begin (var-deref \"app.core\" \"target\"))")
(gate-check "IR-only misses string-keyed var-deref" (has? "app.core/target" (dce-collect-refs '() ir)) #f)
(gate-check "text scan catches string-keyed var-deref" (has? "app.core/target" (dce-sexp-refs-str str)) #t)
(gate-check "union (dce-app-refs) roots the target" (has? "app.core/target" (dce-app-refs ir str)) #t)

;; jolt-var (the #'x / cached var form) is caught the same way.
(define str2 "(jolt-var \"app.core\" \"other\")")
(gate-check "union catches jolt-var form" (has? "app.core/other" (dce-app-refs ir str2)) #t)

;; a normal :var node is still caught by the IR walk (regression guard) — the union
;; is additive, not a replacement.
(define ir2 (analyze (make-analyze-ctx "user") (jolt-ce-read "(clojure.core/inc)")))
(gate-check ":var node caught by IR walk" (has? "clojure.core/inc" (dce-collect-refs '() ir2)) #t)

;; a string-keyed var-deref whose args are NOT literals (computed) is intentionally
;; not matched — a static graph can't follow a runtime-resolved name.
(define str3 "(var-deref (f) (g))")
(gate-check "computed var-deref args not matched" (dce-sexp-refs-str str3) '())

;; a var-cell-lookup literal (the host shim's native form for looking up a var cell
;; by ns + name) is caught the same as var-deref and jolt-var.
(define str4 "(var-cell-lookup \"app.core\" \"target\")")
(gate-check "text scan catches var-cell-lookup literal" (has? "app.core/target" (dce-sexp-refs-str str4)) #t)
(gate-check "union catches var-cell-lookup form" (has? "app.core/target" (dce-app-refs ir str4)) #t)

;; Boot-time identity guards can miss when the shaker omits a Var. The
;; optional capture neither creates a cell nor turns a non-procedure root
;; into a match. A normal lookup of that same Var remains visible to the scan.
(let* ((ns "dce.gate")
       (name "guard-target")
       (optional "(capture-optional-guard-procedure \"dce.gate\" \"guard-target\")")
       (missing (capture-optional-guard-procedure ns name)))
  (gate-check "optional capture isn't a root" (dce-sexp-refs-str optional) '())
  (gate-check "optional capture leaves the Var absent" (var-cell-lookup ns name) #f)
  (gate-check "missing capture does not match false" (eq? missing #f) #f)
  (let* ((cell (jolt-var ns name))
         (unbound (var-cell-root cell)))
    (gate-check "unbound capture does not match the unbound root"
                (eq? (capture-optional-guard-procedure ns name) unbound) #f)
    (def-var! ns name list)
    (let ((standard (capture-optional-guard-procedure ns name)))
      (gate-check "present capture matches the original procedure" (eq? standard list) #t)
      (var-root-set! cell #f)
      (gate-check "a rebound root misses the captured procedure"
                  (eq? standard (var-cell-root cell)) #f)
      (gate-check "optional capture of a non-procedure root does not match it"
                  (eq? (capture-optional-guard-procedure ns name) #f) #f)))
  (let ((both (string-append "(begin " optional " (var-cell-lookup \"dce.gate\" \"guard-target\"))")))
    (gate-check "the runtime scan catches a mandatory lookup beside an optional one"
                (dce-sexp-refs (read (open-input-string both)) '()) '("dce.gate/guard-target"))))

;; --- dce-runtime-core-roots guard -------------------------------------------
;; A runtime .ss shim that references a clojure.core fn by name (a literal
;; var-deref, jolt-var or var-cell-lookup) is invisible to the app IR
;; graph, so the named fn must survive the prelude shake — i.e. be a root in
;; dce-runtime-core-roots — or a tree-shaken app silently ships a prunable var
;; the shim dereferences at runtime. Scan the runtime shims (everything under
;; host/chez except the test drivers run-*.ss, the build/cli entry build*.ss /
;; bootstrap.ss / emit-image.ss, and the seed compiler) and assert every
;; clojure.core FN reference (dynamic vars, names starting with *, are never
;; pruned and are excluded) is rooted. A new shim reference that isn't rooted
;; fails this gate instead of shipping a shakeable root.
;; capture-optional-guard-procedure in post-prelude.ss explicitly tolerates
;; absence. Its callers' ordinary dispatch still needs the linked Var, which
;; is visible in the app's emitted Scheme.
(define (dce-shim-files)
  (let ((skip? (lambda (f)
                 (or (and (fx>? (string-length f) 4)
                          (string=? (substring f 0 4) "run-"))
                     (string=? f "corpus-built.ss")   ; corpus test driver helper
                     (string=? f "dce.ss")            ; this gate's own machinery
                     (string=? f "emit-image.ss")     ; compiler-image emitter
                     (and (fx>? (string-length f) 5)
                          (string=? (substring f 0 5) "build"))
                     (string=? f "bootstrap.ss")))))
    (let loop-top ((fs (directory-list "host/chez")) (acc '()))
      (cond
        ((null? fs)
         (let loop-java ((js (directory-list "host/chez/java")) (a acc))
           (cond ((null? js) (reverse a))
                 ((string=? (substring (car js) (- (string-length (car js)) 3) (string-length (car js))) ".ss")
                  (loop-java (cdr js) (cons (string-append "host/chez/java/" (car js)) a)))
                 (else (loop-java (cdr js) a)))))
        ((and (fx>? (string-length (car fs)) 3)
              (string=? (substring (car fs) (- (string-length (car fs)) 3) (string-length (car fs))) ".ss")
              (not (skip? (car fs))))
         (loop-top (cdr fs) (cons (string-append "host/chez/" (car fs)) acc)))
        (else (loop-top (cdr fs) acc))))))

;; the clojure.core/ FN names (not dynamic vars) a shim references by name.
(define (dce-shim-core-fn-refs path)
  (let ((p (open-input-file path)))
    (let loop ((acc '()))
      (let ((form (read p)))
        (cond ((eof-object? form) (close-port p) acc)
              (else (loop (dce-sexp-refs form acc))))))))

(let ((rooted (make-hashtable string-hash string=?)))
  (for-each (lambda (r) (hashtable-set! rooted r #t)) dce-runtime-core-roots)
  (let loop-files ((files (dce-shim-files)))
    (unless (null? files)
      (let loop-refs ((refs (dce-shim-core-fn-refs (car files))))
        (cond
          ((null? refs) (loop-files (cdr files)))
          ;; only clojure.core fns (dynamic vars — names beginning with * — are
          ;; never pruned and don't need rooting). "clojure.core/" is 13 chars.
          ((and (fx>? (string-length (car refs)) 13)
                (string=? (substring (car refs) 0 13) "clojure.core/")
                (not (char=? (string-ref (car refs) 13) #\*)))
           (gate-check (string-append "core-root: " (car refs) " (" (car files) ")")
                  (hashtable-ref rooted (car refs) #f) #t)
           (loop-refs (cdr refs)))
           (else (loop-refs (cdr refs))))))))

;; --- dce-reachable: closure correctness + linear scaling ---------------------
;; Correctness on a small graph with a diamond (a->b->d, a->c->d) and a back edge
;; (d->a): every node reached once, and the cycle terminates instead of looping.
(let ((edges (make-hashtable string-hash string=?)))
  (hashtable-set! edges "a" '("b" "c"))
  (hashtable-set! edges "b" '("d"))
  (hashtable-set! edges "c" '("d"))
  (hashtable-set! edges "d" '("a"))
  (let ((r (dce-reachable edges '("a"))))
    (gate-check "reachable: diamond+cycle closure" (hashtable-size r) 4)
    (gate-check "reachable: leaf node reached" (hashtable-ref r "d" #f) #t))
  (let ((r2 (dce-reachable edges '("d" "zz"))))
    (gate-check "reachable: root without edges still reached" (hashtable-ref r2 "zz" #f) #t)
    (gate-check "reachable: cycle back-edge closure" (hashtable-size r2) 5)))

;; Scaling: the walk must stay O(V+E) — in particular, INDEPENDENT of the live
;; work-list length. A wide graph (root -> V children, each child -> sink) keeps
;; V entries on the work list; a chain of 2V nodes keeps ~1. Node and edge
;; counts are comparable, so a correct walk costs the same on both (ratio ~1,
;; and cache/GC pressure cancels out — a plain 1x-vs-4x size ratio measured
;; 6-8x here from memory effects alone). A bad rewrite that copies the
;; REMAINING work per visit is O(work-list^2): ~V^2/2 copies on the wide graph
;; and nothing extra on the chain, so the ratio explodes (~250x at this V).
;; V is small enough that a REGRESSED walk (~112M copies) still finishes and
;; fails rather than hanging the gate.
(define (dce-gate-wide-graph v)
  (let ((edges (make-hashtable string-hash string=?)))
    (hashtable-set! edges "root"
      (let loop ((i 0) (acc '()))
        (if (fx=? i v) acc (loop (fx+ i 1) (cons (string-append "c" (number->string i)) acc)))))
    (let loop ((i 0))
      (unless (fx=? i v)
        (hashtable-set! edges (string-append "c" (number->string i)) (list "sink"))
        (loop (fx+ i 1))))
    edges))
(define (dce-gate-chain-graph n)
  (let ((edges (make-hashtable string-hash string=?)))
    (let loop ((i 0))
      (unless (fx=? i n)
        (hashtable-set! edges (string-append "c" (number->string i))
                        (list (string-append "c" (number->string (fx+ i 1)))))
        (loop (fx+ i 1))))
    edges))
;; Timed as test/complexity_test.clj times its rows. The two arms alternate, one
;; sample of each per round with the order swapped every round, so a busy stretch
;; lands on both instead of on one arm's whole best-of block (this took best-of-3
;; of the wide walk and then best-of-3 of the chain). Each arm is judged on its
;; fastest sample over all rounds, since interference only ever makes a walk
;; slower; each round starts from a full collection (sa-gc-collect, the
;; adapter's portable System.gc); a sample is one walk of 2-7ms on the nanosecond
;; clock; and a miss is measured once more before it counts. There is no
;; fail-on-sight threshold: the work-list-copying walk reads ~250 on the
;; re-measure too.
(define (dce-gate-walk-ns edges root)
  (let ((t0 (sa-monotonic-ns)))
    (dce-reachable edges (list root))
    (- (sa-monotonic-ns) t0)))
(define (dce-gate-wide/chain wide chain)
  (let loop ((i 0) (tw +inf.0) (tc +inf.0))
    (if (fx=? i 7)
        (list (/ tw 1e6) (/ tc 1e6) (/ tw (max tc 1.0)))
        (begin
          (sa-gc-collect)
          (if (even? i)
              (let* ((a (dce-gate-walk-ns wide "root")) (b (dce-gate-walk-ns chain "c0")))
                (loop (fx+ i 1) (min tw a) (min tc b)))
              (let* ((b (dce-gate-walk-ns chain "c0")) (a (dce-gate-walk-ns wide "root")))
                (loop (fx+ i 1) (min tw a) (min tc b))))))))
(let* ((v1 15000)
       (wide (dce-gate-wide-graph v1))          ; v1+2 nodes, work list ~v1 deep
       (chain (dce-gate-chain-graph (* 2 v1)))) ; 2*v1+1 nodes, work list ~1 deep
  ;; the closures are right before their cost is judged (and this warms both)
  (gate-check "reachable: wide closure size" (hashtable-size (dce-reachable wide '("root"))) (+ v1 2))
  (gate-check "reachable: chain closure size" (hashtable-size (dce-reachable chain '("c0"))) (+ (* 2 v1) 1))
  (let* ((m1 (dce-gate-wide/chain wide chain))
         (m (if (<= (caddr m1) 5.0)
                m1
                (begin (printf "dce-reachable work-list independence: ratio ~,2f over 5, measuring again\n" (caddr m1))
                       (dce-gate-wide/chain wide chain)))))
    (printf "dce-reachable work-list independence: wide ~,2fms, chain ~,2fms, ratio ~,2f (independent ~~1, work-list-copying ~~250, ceiling 5)\n"
            (car m) (cadr m) (caddr m))
    (gate-check "reachable: cost independent of work-list depth" (<= (caddr m) 5.0) #t)))

;; --- dce-def-var-form: which prelude records are prunable ---------------------
;; A def whose value holds an anonymous fn literal is minted with its source
;; registration first, (begin (let* …) (def-var-with-meta! …)); it is a prunable
;; def under that name like a bare def-var! is. Anything else stays a keep form:
;; a defrecord's several defs under one begin (one record, several fqns), a
;; def-var-plain! group, and a side-effecting top-level form.
(let ((bare '(def-var! "app.core" "f" 1))
      (meta '(def-var-with-meta! "clojure.repl" "find-doc" (lambda (x) x) (jolt-hash-map)))
      (registered '(begin (let* ((_q$0 (jolt-symbol #f "fn*")))
                            (image-register-fn-form! "jfn$clojure.repl/find-doc$0" _q$0 "clojure.repl" (jolt-vector)))
                          (def-var-with-meta! "clojure.repl" "find-doc" (lambda (x) x) (jolt-hash-map))))
      (record-group '(begin (begin (def-var-plain! "clojure.pprint" "nl-t" 1)
                                   (def-var-plain! "clojure.pprint" "->nl-t" 2))
                            (def-var-with-meta! "clojure.pprint" "make-nl-t" 3 (jolt-hash-map))
                            (def-var-with-meta! "clojure.pprint" "nl-t?" 4 (jolt-hash-map))))
      (side-effect '(jolt-invoke4 (var-deref "clojure.core" "attach-core-doc-meta!") "clojure.repl" "special-doc" jolt-nil jolt-nil)))
  (gate-check "def-var-form: bare def-var! is its own def" (dce-def-var-form bare) bare)
  (gate-check "def-var-form: bare def-var-with-meta! is its own def" (dce-def-var-form meta) meta)
  (gate-check "def-var-form: registration then def is the def"
              (dce-def-var-form registered) (caddr registered))
  (gate-check "def-var-form: a defrecord group is not one def" (dce-def-var-form record-group) #f)
  (gate-check "def-var-form: a side-effecting form is not a def" (dce-def-var-form side-effect) #f)
  (gate-check "def-var-form: guard-unwrapped registration form"
              (dce-def-var-form (dce-unwrap (list 'guard '(e (#t #f)) registered)))
              (caddr registered)))

;; Registrations are emitted as sibling calls ahead of the def -- one per
;; literal, no let* header -- in both the var-routed and the linked mint; a
;; literal with no source rendering keeps the let* construction next to them.
(let ((flat '(begin (image-register-fn-form! "jfn$app/f$0" (image-fn-form-src "(fn* [x] x)") "app" (jolt-vector))
                    (image-register-fn-form! "jfn$app/f$1" (image-fn-form-src "(fn* [y] y)") "app" (jolt-vector))
                    (def-var-with-meta! "app" "f" (lambda (x) x) (jolt-hash-map))))
      (linked '(begin (image-register-fn-form! "jfn$app/g$0" (image-fn-form-src "(fn* [x] x)") "app" (jolt-vector))
                      (define jv$app/g (lambda (x) x))
                      (def-var-linked! "app" "g" (quote jv$app/g) jv$app/g (lambda (v) (set! jv$app/g v)) (jolt-hash-map))
                      (jolt-register-variadic! 1 jv$app/g)))
      (mixed '(begin (image-register-fn-form! "jfn$app/h$0" (image-fn-form-src "(fn* [x] x)") "app" (jolt-vector))
                     (let* ((_q$0 (jolt-symbol #f "fn*")))
                       (image-register-fn-form! "jfn$app/h$1" _q$0 "app" (jolt-vector)))
                     (def-var-with-meta! "app" "h" (lambda (x) x) (jolt-hash-map)))))
  (gate-check "def-var-form: sibling registrations then def is the def"
              (dce-def-var-form flat) (list-ref flat 3))
  (gate-check "def-var-form: sibling registration then linked def is the def"
              (dce-def-var-form linked) (list-ref linked 3))
  (gate-check "def-var-form: text and constructed registrations mix"
              (dce-def-var-form mixed) (list-ref mixed 3)))

;; --- dce-bail-refs / dce-compile-refs existence gate -------------------------
;; Every name in the hand-maintained bail/compile lists must resolve to a runtime
;; binding. A stale entry (one that no longer exists in the runtime) fails here
;; instead of silently widening the bail set — the static graph treats an unknown
;; bail name as "everything is reachable" and drops no code, but the list rot is
;; invisible. This gate makes it visible.
;;
;; Known-unimplemented core vars referenced in the bail/compile lists that don't
;; yet have a runtime def-var! are allowlisted — they still widen the bail set
;; correctly (an unknown name in the graph acts as "keep everything"), but the
;; existence check skips them so a planned-but-unbuilt var doesn't fail the gate.
(define dce-gate-allowlist (make-hashtable string-hash string=?))
(for-each (lambda (n) (hashtable-set! dce-gate-allowlist n #t))
          '("clojure.core/load-reader"))
(let ((missing (lambda (lst label)
                  (let loop ((ns lst) (bad '()))
                    (if (null? ns) bad
                        (let* ((name (car ns))
                               (slash (let loop2 ((i 0))
                                        (if (char=? (string-ref name i) #\/) i
                                            (loop2 (+ i 1))))))
                          (if (or (hashtable-ref dce-gate-allowlist name #f)
                                  (var-cell-lookup (substring name 0 slash)
                                                   (substring name (+ slash 1)
                                                              (string-length name))))
                              (loop (cdr ns) bad)
                              (loop (cdr ns) (cons name bad)))))))))
  (for-each (lambda (n) (gate-check (string-append "bail-ref exists: " n) #f #t))
            (missing dce-bail-refs "bail-refs"))
  (for-each (lambda (n) (gate-check (string-append "compile-ref exists: " n) #f #t))
            (missing dce-compile-refs "compile-refs")))

;; --- spliced callees: kept for frame identity, not roots of the bail scan ----
;; The inline pass records every callee it spliced (hc-mark-spliced!), and the
;; shake keeps those defs so an inlined frame still maps back to ns/name. They are
;; not reachable code — every call site is a copy — so a spliced helper that
;; resolves a var by name must not bail the shake, while a def nothing reaches
;; is still pruned and everything a kept callee names stays defined.
(let* ((rec (lambda (fqn refs) (dce-rec #f fqn refs (string-append "(" fqn ")"))))
       (app (list (rec "gate.app/-main" '("gate.app/live"))
                  (rec "gate.app/live" '())
                  ;; spliced everywhere it was called, so no record references it
                  (rec "gate.app/walker" '("clojure.core/resolve" "gate.app/named-by-walker"))
                  (rec "gate.app/named-by-walker" '())
                  (rec "gate.app/dead" '()))))
  (hc-mark-spliced! #f "gate.app" "walker")
  (let-values (((core-strs app-strs drop-compiler?) (dce-shake '() app "gate.app/-main" '())))
    (gate-check "spliced: a spliced resolve caller does not bail the shake" (and core-strs #t) #t)
    (gate-check "spliced: the compiler image is dropped" drop-compiler? #t)
    (gate-check "spliced: the entry and what it reaches are kept"
                (and (member "(gate.app/-main)" app-strs) (member "(gate.app/live)" app-strs) #t) #t)
    (gate-check "spliced: the spliced callee is kept for frame identity"
                (and (member "(gate.app/walker)" app-strs) #t) #t)
    (gate-check "spliced: what the kept callee names stays defined"
                (and (member "(gate.app/named-by-walker)" app-strs) #t) #t)
    (gate-check "spliced: an unreferenced def is still pruned"
                (and (member "(gate.app/dead)" app-strs) #t) #f))
  ;; the same graph with the walker genuinely reachable bails as before
  (let-values (((core-strs app-strs drop-compiler?)
                (dce-shake '() (cons (rec "gate.app/-main" '("gate.app/walker")) (cdr app)) "gate.app/-main" '())))
    (gate-check "spliced: a reachable resolve caller still bails" core-strs #f)))

;; --- :allow-dynamic: a vouched-for def is not a bail --------------------------
;; deps.edn :jolt/tree-shake {:allow-dynamic [ns/name …]} names the defs whose
;; runtime var lookups the author asserts never run in a built binary (or name
;; only vars the graph keeps anyway). An allowed def is skipped by the bail scan
;; and by the compiler-needed scan — a site vouched never to run needs no
;; compiler — but nothing is kept on its behalf: it is pruned or kept exactly as
;; reachability says, and what it names stays defined when it is kept.
;; (The block above marked gate.app/walker spliced, and that mark is process-
;; global; none of the records here is named walker, so it does not reach in.)
(let* ((rec (lambda (fqn refs) (dce-rec #f fqn refs (string-append "(" fqn ")"))))
       (app (list (rec "gate.app/-main" '("gate.app/res"))
                  (rec "gate.app/res" '("clojure.core/resolve" "gate.app/named-by-res"))
                  (rec "gate.app/named-by-res" '())
                  (rec "gate.app/dead" '()))))
  ;; the empty allow list is today's behaviour: a reachable resolve caller bails
  (let-values (((core-strs app-strs drop-compiler?) (dce-shake '() app "gate.app/-main" '())))
    (gate-check "allow: a reachable resolve caller bails with an empty allow list" core-strs #f)
    (gate-check "allow: that bail keeps the compiler image" drop-compiler? #f))
  (let-values (((core-strs app-strs drop-compiler?) (dce-shake '() app "gate.app/-main" '("gate.app/res"))))
    (gate-check "allow: an allowed resolve caller does not bail" (and core-strs #t) #t)
    (gate-check "allow: the compiler image is dropped" drop-compiler? #t)
    (gate-check "allow: the allowed def is kept because it is reachable"
                (and (member "(gate.app/res)" app-strs) #t) #t)
    (gate-check "allow: what the allowed def names stays defined"
                (and (member "(gate.app/named-by-res)" app-strs) #t) #t)
    (gate-check "allow: an unreferenced def is still pruned"
                (and (member "(gate.app/dead)" app-strs) #t) #f))
  ;; an allowed def that is NOT reachable is pruned like any other def
  (let-values (((core-strs app-strs drop-compiler?)
                (dce-shake '() (cons (rec "gate.app/-main" '()) (cdr app)) "gate.app/-main" '("gate.app/res"))))
    (gate-check "allow: an unreachable allowed def is pruned, not kept"
                (and (member "(gate.app/res)" app-strs) #t) #f))
  ;; a second, non-allowed reachable caller still bails, and the hint names it
  ;; alone. Its resolve ref is listed twice, as dce-app-refs' IR+text union
  ;; produces in a real build, and must print once.
  (let* ((app2 (cons (rec "gate.app/-main" '("gate.app/res" "gate.app/lookup"))
                     (cons (rec "gate.app/lookup" '("clojure.core/resolve" "clojure.core/resolve")) (cdr app))))
         (got-core #t) (got-drop #t)
         (out (with-output-to-string
                (lambda ()
                  (let-values (((core-strs app-strs drop-compiler?)
                                (dce-shake '() app2 "gate.app/-main" '("gate.app/res"))))
                    (set! got-core core-strs)
                    (set! got-drop drop-compiler?))))))
    (gate-check "allow: a non-allowed reachable caller still bails" got-core #f)
    (gate-check "allow: a non-allowed bail keeps the compiler image" got-drop #f)
    (gate-check "allow: the bail lists the non-allowed caller"
                (gate-sub? out "  gate.app/lookup -> clojure.core/resolve\n") #t)
    (gate-check "allow: a ref counted twice in one record is listed once"
                (gate-sub? out "resolve\n  gate.app/lookup -> clojure.core/resolve\n") #f)
    (gate-check "allow: the bail does not list the allowed def"
                (gate-sub? out "gate.app/res ->") #f)
    (gate-check "allow: the hint is the paste-ready deps.edn key"
                (gate-sub? out "  :jolt/tree-shake {:allow-dynamic [gate.app/lookup]}\n") #t))
  ;; two non-allowed bailing defs join the hint space-separated, in record order
  (let ((out (with-output-to-string
               (lambda ()
                 (dce-shake '() (list (rec "gate.app/-main" '("gate.app/a" "gate.app/b"))
                                      (rec "gate.app/a" '("clojure.core/resolve"))
                                      (rec "gate.app/b" '("clojure.core/ns-resolve")))
                            "gate.app/-main" '())))))
    (gate-check "allow: the hint names every bailing def, space-joined in record order"
                (gate-sub? out "  :jolt/tree-shake {:allow-dynamic [gate.app/a gate.app/b]}\n") #t))
  ;; an allowed caller of a ref that RUNS the compiler (eval) still bails: the
  ;; key vouches for a resolution the graph cannot follow, and the compiler
  ;; image is direct-linked against the whole core, so it cannot run over a
  ;; shaken one (an allowed eval used to shake, and its eval died on a pruned
  ;; core def inside the compiler). The hint offers no entry for it either.
  (let* ((got-core 'unset) (got-drop 'unset)
         (out (with-output-to-string
                (lambda ()
                  (let-values (((core-strs app-strs drop-compiler?)
                                (dce-shake '() (list (rec "gate.app/-main" '("gate.app/ev"))
                                                     (rec "gate.app/ev" '("clojure.core/eval")))
                                           "gate.app/-main" '("gate.app/ev"))))
                    (set! got-core core-strs)
                    (set! got-drop drop-compiler?))))))
    (gate-check "allow: an allowed eval caller still bails" got-core #f)
    (gate-check "allow: ...and keeps the compiler image" got-drop #f)
    (gate-check "allow: the bail names the eval" (gate-sub? out "  gate.app/ev -> clojure.core/eval\n") #t)
    (gate-check "allow: ...and offers no allow entry for it" (gate-sub? out ":allow-dynamic [") #f))
  ;; a top-level non-def form has no fqn and cannot be allowed by name: no hint
  (let ((out (with-output-to-string
               (lambda ()
                 (dce-shake '() (list (dce-rec #t #f '("clojure.core/resolve") "(resolve-at-load)")
                                      (rec "gate.app/-main" '()))
                            "gate.app/-main" '())))))
    (gate-check "allow: a <form> bail lists the form" (gate-sub? out "  <form> -> clojure.core/resolve\n") #t)
    (gate-check "allow: a <form> bail prints no hint" (gate-sub? out ":jolt/tree-shake") #f))
  ;; an app's top-level form says which namespace it is in, so a refusal can be
  ;; traced to its source (ring-core's cookies once read only as <form>)
  (let ((out (with-output-to-string
               (lambda ()
                 (dce-shake '() (list (dce-rec-kept-in '("clojure.core/eval") "(eval-at-load)" "gate.lib")
                                      (rec "gate.app/-main" '()))
                            "gate.app/-main" '())))))
    (gate-check "a top-level form's bail names its namespace"
                (gate-sub? out "  <a top-level form in gate.lib> -> clojure.core/eval\n") #t)))

;; --- :allow-dynamic covers a vouched def's computed require ------------------
;; spec.gen's dynaload is a (require (symbol ns)) followed by a resolve, in one
;; def. The require is a load from source at run time (jolt.host/load-namespace,
;; a bail ref AND a compile ref), and a vouch that spared the resolve but not the
;; load bailed again on the very key its hint had printed -- every spec app hit
;; it. The vouch is one assertion for both refs: the site never runs in the
;; binary, or names only what the build baked. So an allowed def's computed load
;; is spared the bail and the compiler scan, like its resolve; eval and the other
;; compile refs stay unvouchable (the block above). And the hint never names a
;; def whose bail includes a ref no key can cover: the key would not proceed.
(let* ((rec (lambda (fqn refs) (dce-rec #f fqn refs (string-append "(" fqn ")"))))
       (dl (list (rec "gate.app/-main" '("gate.app/dynaload"))
                 (rec "gate.app/dynaload" '("jolt.host/load-namespace" "clojure.core/resolve")))))
  ;; unvouched: bails on both refs, and the hint offers the def -- a key covers it
  (let* ((got-core 'unset) (got-drop 'unset)
         (out (with-output-to-string
                (lambda ()
                  (let-values (((core-strs app-strs drop-compiler?)
                                (dce-shake '() dl "gate.app/-main" '())))
                    (set! got-core core-strs)
                    (set! got-drop drop-compiler?))))))
    (gate-check "dynload: an unvouched computed require bails" got-core #f)
    (gate-check "dynload: ...and keeps the compiler image" got-drop #f)
    (gate-check "dynload: the bail lists the load"
                (gate-sub? out "  gate.app/dynaload -> jolt.host/load-namespace\n") #t)
    (gate-check "dynload: the bail lists the resolve"
                (gate-sub? out "  gate.app/dynaload -> clojure.core/resolve\n") #t)
    (gate-check "dynload: the hint offers the def"
                (gate-sub? out "  :jolt/tree-shake {:allow-dynamic [gate.app/dynaload]}\n") #t))
  ;; vouched: shakes and drops the compiler -- the load is asserted never to run
  (let-values (((core-strs app-strs drop-compiler?)
                (dce-shake '() dl "gate.app/-main" '("gate.app/dynaload"))))
    (gate-check "dynload: a vouched computed require does not bail" (and core-strs #t) #t)
    (gate-check "dynload: ...and drops the compiler image" drop-compiler? #t)
    (gate-check "dynload: the vouched def is kept because it is reachable"
                (and (member "(gate.app/dynaload)" app-strs) #t) #t))
  ;; the verdict every build runs agrees with the shake
  (gate-check "dynload: the verdict drops the compiler for a vouched computed require"
              (dce-needs-compiler? '() dl "gate.app/-main" '("gate.app/dynaload")) #f)
  (gate-check "dynload: ...and keeps it for an unvouched one"
              (dce-needs-compiler? '() dl "gate.app/-main" '()) #t)
  ;; a def that resolves AND evals: the hint used to offer it on the strength of
  ;; the resolve, and the key it printed could not proceed. No hint at all.
  (let* ((ev (list (rec "gate.app/-main" '("gate.app/both"))
                   (rec "gate.app/both" '("clojure.core/resolve" "clojure.core/eval"))))
         (out (with-output-to-string
                (lambda () (dce-shake '() ev "gate.app/-main" '())))))
    (gate-check "dynload: a def that resolves AND evals is listed for both"
                (and (gate-sub? out "  gate.app/both -> clojure.core/resolve\n")
                     (gate-sub? out "  gate.app/both -> clojure.core/eval\n")) #t)
    (gate-check "dynload: ...and gets no hint, since no key would proceed"
                (gate-sub? out ":allow-dynamic [") #f)))

;; --- a bare varargs FFI binding names its compile entry ----------------------
;; jolt.ffi/foreign-fn with a BARE :& lowers to direct Scheme calls that no :var
;; names, so dce-collect-refs reads the :ffi-fn node itself: the host entry that
;; compiles a foreign-procedure at the call goes into the record's refs, and the
;; verdict keeps the compiler for it (petite cannot compile one). A declared
;; tail compiles ahead of time and must not be flagged.
(let ((refs-of (lambda (src)
                 (dce-collect-refs '() (analyze (make-analyze-ctx "user") (jolt-ce-read src))))))
  (gate-check "ffi: a bare :& binding refs jolt.host/ffi-varargs-compile"
              (and (member "jolt.host/ffi-varargs-compile"
                           (refs-of "(jolt.ffi/__cfn \"open\" [:string :int :&] :int)"))
                   #t)
              #t)
  (gate-check "ffi: a declared tail is compiled ahead and is not flagged"
              (and (member "jolt.host/ffi-varargs-compile"
                           (refs-of "(jolt.ffi/__cfn \"printf\" [:string :& :int] :int)"))
                   #t)
              #f))

;; --- a require by a computed name is a load from source ----------------------
;; (require 'a.b) and an ns form's clauses name constants the build walks into the
;; binary, so the call no-ops at startup; (require (symbol nm)) names a namespace
;; the build never saw and loads it from source at run time -- the compiler, and
;; code the graph cannot follow. dce-collect-refs reads the :invoke node and
;; adds the host entry that does the loading; both lists carry it. `compile`
;; recompiles unconditionally and is one whatever its argument.
(let ((refs-of (lambda (src)
                 (dce-collect-refs '() (analyze (make-analyze-ctx "user") (jolt-ce-read src)))))
      (dyn "jolt.host/load-namespace"))
  (gate-check "dynamic load: (require (symbol nm)) refs jolt.host/load-namespace"
              (and (member dyn (refs-of "(fn [nm] (require (symbol nm)))")) #t) #t)
  (gate-check "dynamic load: a quoted spec with a computed flag is dynamic too"
              (and (member dyn (refs-of "(fn [f] (require 'a.b f))")) #t) #t)
  (gate-check "dynamic load: (use (symbol nm)) is one"
              (and (member dyn (refs-of "(fn [nm] (use (symbol nm)))")) #t) #t)
  (gate-check "dynamic load: (compile 'a.b) is one whatever its argument"
              (and (member dyn (refs-of "(fn [] (compile 'a.b))")) #t) #t)
  (gate-check "dynamic load: require handed on as a value -- (apply require specs) -- is one"
              (and (member dyn (refs-of "(fn [specs] (apply require specs))")) #t) #t)
  (gate-check "dynamic load: (run! require nss) is one"
              (and (member dyn (refs-of "(fn [nss] (run! require nss))")) #t) #t)
  (gate-check "dynamic load: a static require's callee is still counted as itself"
              (and (member "clojure.core/require" (refs-of "(fn [] (require 'a.b))")) #t) #t)
  (gate-check "dynamic load: (require 'a.b) is baked, not flagged"
              (and (member dyn (refs-of "(fn [] (require 'a.b))")) #t) #f)
  (gate-check "dynamic load: an ns form's clauses are baked, not flagged"
              (and (member dyn (refs-of "(ns gate.x (:require [clojure.string :as str] [clojure.set]))")) #t) #f)
  (gate-check "dynamic load: (require '[a.b :as c] :reload) is baked, not flagged"
              (and (member dyn (refs-of "(fn [] (require '[a.b :as c] :reload))")) #t) #f)
  (gate-check "dynamic load: the ref is in the bail list" (and (member dyn dce-bail-refs) #t) #t)
  (gate-check "dynamic load: the ref is in the compile list" (and (member dyn dce-compile-refs) #t) #t))

;; --- the default build's verdict roots every def whose init RUNS at load -----
;; Nothing is pruned there, so (def x (eval …)) needs the compiler whether or
;; not -main reaches x; a defn's init is a fn literal and only binds, so an
;; unreached defn that evals in its BODY does not keep it -- reached, it does.
(let ((needs? (lambda (recs) (dce-needs-compiler? '() recs "gate.app/-main" '()))))
  (gate-check "verdict: an unreached def whose init evals keeps the compiler"
              (needs? (list (dce-rec #f "gate.app/-main" '() "" #f)
                            (dce-rec #f "gate.app/compiled" '("clojure.core/eval") "" #t)))
              #t)
  (gate-check "verdict: an unreached defn that evals in its body does not"
              (needs? (list (dce-rec #f "gate.app/-main" '() "" #f)
                            (dce-rec #f "gate.app/helper" '("clojure.core/eval") "" #f)))
              #f)
  (gate-check "verdict: ...reached from -main, it does"
              (needs? (list (dce-rec #f "gate.app/-main" '("gate.app/helper") "" #f)
                            (dce-rec #f "gate.app/helper" '("clojure.core/eval") "" #f)))
              #t)
  ;; the load-time values of such a defn do run
  (gate-check "verdict: an unreached defn whose load-time value evals keeps it"
              (needs? (list (dce-rec #f "gate.app/-main" '() "" #f)
                            (dce-rec #f "gate.app/helper" '("clojure.core/eval") "" '("clojure.core/eval"))))
              #t)
  (gate-check "verdict: ...so does one that calls a defn that evals"
              (needs? (list (dce-rec #f "gate.app/-main" '() "" #f)
                            (dce-rec #f "gate.app/made" '("gate.app/helper") "" '("gate.app/helper"))
                            (dce-rec #f "gate.app/helper" '("clojure.core/eval") "" #f)))
              #t)
  (gate-check "verdict: ...but not one that evals only beside it"
              (needs? (list (dce-rec #f "gate.app/-main" '() "" #f)
                            (dce-rec #f "gate.app/helper" '("clojure.core/eval" "gate.app/table") "" '("gate.app/table"))
                            (dce-rec #f "gate.app/table" '() "" #f)))
              #f))

;; --- namespace-gated top-level forms ------------------------------------------
;; The prelude carries clojure.pprint, clojure.set, clojure.main ... beside
;; clojure.core. A namespace's top-level forms (defmethods, declares, fn-form
;; registrations) run when it loads, so the shake keeps them only when the
;; namespace is live: required by the app (an "ns:" ref), or holding a def the
;; graph reaches. Kept as roots unconditionally, they kept 227 of pprint's 245
;; defs in a hello app.
(let* ((rec (lambda (fqn refs) (dce-rec #f fqn refs (string-append "(" fqn ")"))))
       (opt (list (dce-rec-gated '("gate.opt/helper") "(gate.opt-effect)" "gate.opt")
                  (rec "gate.opt/helper" '())
                  (rec "gate.opt/api" '("gate.opt/helper"))))
       (strs (lambda (app) (let-values (((core-strs app-strs dc) (dce-shake opt app "gate.app/-main" '())))
                             core-strs))))
  (let ((core (strs (list (rec "gate.app/-main" '())))))
    (gate-check "gated: an unloaded namespace's top-level form is dropped"
                (and (member "(gate.opt-effect)" core) #t) #f)
    (gate-check "gated: ...and so is what only it referenced"
                (and (member "(gate.opt/helper)" core) #t) #f))
  (let ((core (strs (list (rec "gate.app/-main" '("gate.opt/api"))))))
    (gate-check "gated: reaching a def makes its namespace live (form kept)"
                (and (member "(gate.opt-effect)" core) #t) #t)
    (gate-check "gated: ...and the live form's references are roots"
                (and (member "(gate.opt/helper)" core) #t) #t))
  (let ((core (strs (list (rec "gate.app/-main" '()) (dce-rec #t #f '("ns:gate.opt") "(require-it)")))))
    (gate-check "gated: a required namespace is live without any def reached"
                (and (member "(gate.opt-effect)" core) #t) #t)))

;; A static (require 'x.y) names its namespaces as ns: refs, so a namespace the
;; code requires at run time keeps its load effects.
(let ((req (analyze (make-analyze-ctx "app.core")
                    (jolt-ce-read "(fn [] (require '[clojure.pprint :as pp]))"))))
  (gate-check "a static require yields an ns: ref"
              (has? "ns:clojure.pprint" (dce-collect-refs '() req)) #t))

;; Prelude forms: a def is prunable by its var, a form whose only effect is one
;; var's metadata or declaration goes with that var, a namespace's other forms
;; are gated on it, and clojure.core's are always kept.
(let ((cls (lambda (src) (let ((r (dce-blob-form-record (with-input-from-string src read))))
                           (list (dce-rec-keep? r) (dce-rec-fqn r) (dce-rec-gate-ns r))))))
  (gate-check "prelude: doc metadata goes with its var"
              (cls "(guard (e (#t #f)) (jv$clojure.core/attach-core-doc-meta! \"clojure.core\" \"frequencies\" \"doc\" (jolt-list)))")
              '(#f "clojure.core/frequencies" #f))
  ;; the shape the seed mints it in: the linked call through a local
  (gate-check "prelude: doc metadata through a linked-call local goes with its var"
              (cls "(guard (e (#t #f)) (let ((_lp$1 jv$clojure.core/attach-core-doc-meta!) (_la$2 \"clojure.core\") (_la$3 \"frequencies\") (_la$4 \"doc\") (_la$5 (jolt-list))) (if (#3%procedure? _lp$1) (_lp$1 _la$2 _la$3 _la$4 _la$5 jolt-nil) (jolt-invoke _lp$1 _la$2 _la$3 _la$4 _la$5 jolt-nil))))")
              '(#f "clojure.core/frequencies" #f))
  (gate-check "prelude: a linked call of another var stays clojure.core's own effect"
              (cls "(guard (e (#t #f)) (let ((_lp$1 jv$clojure.core/println) (_la$2 \"clojure.core\") (_la$3 \"frequencies\")) (if (#3%procedure? _lp$1) (_lp$1 _la$2 _la$3) (jolt-invoke _lp$1 _la$2 _la$3))))")
              '(#t #f #f))
  (gate-check "prelude: a declare with its meta goes with its var"
              (cls "(guard (e (#t #f)) (begin (set-var-meta! \"clojure.pprint\" \"emit-nl\" (jolt-hash-map)) (declare-var! \"clojure.pprint\" \"emit-nl\")))")
              '(#f "clojure.pprint/emit-nl" #f))
  (gate-check "prelude: another namespace's top-level form is gated on it"
              (cls "(guard (e (#t #f)) (begin (image-register-fn-form! \"jfn$clojure.pprint/$9\" (image-fn-form-src \"(fn* [x] x)\") \"clojure.pprint\" (jolt-vector)) (jolt-invoke2 (var-deref \"clojure.core\" \"x\") 1 2)))")
              '(#t #f "clojure.pprint"))
  (gate-check "prelude: a form reaching into one other namespace is gated on it"
              (cls "(guard (e (#t #f)) (let* ((a (var-deref \"clojure.core\" \"alter-var-root\")) (b (jolt-var \"clojure.pprint\" \"*print-pprint-dispatch*\")) (c (var-deref \"clojure.pprint\" \"simple-dispatch\"))) (jolt-invoke2 a b c)))")
              '(#t #f "clojure.pprint"))
  (gate-check "prelude: clojure.core's top-level form is always kept"
              (cls "(guard (e (#t #f)) (jolt-invoke2 (var-deref \"clojure.core\" \"__import\") 1 2))")
              '(#t #f #f)))

;; Evaluated metadata runs when its def does, so an eval there needs the compiler
;; even when nothing reaches the def (a built binary died at boot without it).
(let ((runs? (lambda (src) (dce-def-init-runs? (analyze (make-analyze-ctx "app.core") (jolt-ce-read src))))))
  (gate-check "init-runs: a call in a def's metadata" (runs? "(def ^{:v (eval '(+ 1 2))} y 1)") #t)
  (gate-check "init-runs: a call nested in it" (runs? "(def ^{:v [1 {:k (eval '(+ 1 2))}]} y 1)") #t)
  (gate-check "init-runs: a fn in it only binds" (runs? "(def ^{:test (fn [] (eval 1))} y 1)") #f)
  (gate-check "init-runs: nor does a type tag" (runs? "(def ^String y (fn [] 1))") #f))

;; What a def runs at load: #t for all of it, else what its fns' load-time values name.
(let ((loads (lambda (src) (dce-def-load-refs (analyze (make-analyze-ctx "app.core") (jolt-ce-read src))))))
  (gate-check "load-refs: a fn literal runs nothing" (loads "(def f (fn [x] (eval x)))") #f)
  (gate-check "load-refs: an init that runs is all of it"
              (loads "(def f (map (fn [] (jolt.host/load-time-value (rand))) nil))") #t)
  (gate-check "load-refs: a load-time value's refs, not its fn's"
              (loads "(def f (fn [x] (eval x) (fn [] (jolt.host/load-time-value (rand)))))")
              '("clojure.core/rand")))

;; --- dce-runtime-gated-roots ----------------------------------------------------
;; The dce-runtime-core-roots guard, for every other namespace: a shim reference
;; to a def of one must be a listed root, or the def may be pruned under it.
;; Exempt: the compiler's namespaces, kept or dropped whole with its image;
;; jolt.host and clojure.java.io, defined by the shims themselves; jolt.profile,
;; which the CLI loads before it looks; and dynamic vars, as above.
(define (shim-ref-exempt? ref)
  (let ((ns (dce-fqn-ns ref)))
    (or (not ns)
        (and (member ns '("clojure.core" "jolt.host" "clojure.java.io" "jolt.profile" "jolt.main"
                          "jolt.ir" "jolt.op-registry")) #t)
        (exists (lambda (pre) (bld-prefix-of? pre ns)) '("jolt.analyzer" "jolt.backend-scheme" "jolt.passes"))
        (char=? (string-ref ref (+ (string-length ns) 1)) #\*))))
(define (bld-prefix-of? pre s)
  (and (>= (string-length s) (string-length pre))
       (string=? pre (substring s 0 (string-length pre)))))
;; async.ss calls a Handler's fns through (fh-call "name" ...), which names no ns.
(define (fh-call-refs path)
  (let ((p (open-input-file path)))
    (let loop ((acc '()))
      (let ((form (read p)))
        (if (eof-object? form)
            (begin (close-port p) acc)
            (loop (let walk ((x form) (acc acc))
                    (if (pair? x)
                        (walk (cdr x)
                              (walk (car x)
                                    (if (and (eq? (car x) 'fh-call) (pair? (cdr x)) (string? (cadr x)))
                                        (cons (string-append "clojure.core.async.impl.protocols/" (cadr x)) acc)
                                        acc)))
                        acc))))))))
(let ((rooted (make-hashtable string-hash string=?)) (used (make-hashtable string-hash string=?)))
  (for-each (lambda (e) (for-each (lambda (r) (hashtable-set! rooted r #t)) (cdr e)))
            dce-runtime-gated-roots)
  (for-each
    (lambda (file)
      (for-each
        (lambda (ref)
          (unless (shim-ref-exempt? ref)
            (hashtable-set! used ref #t)
            (gate-check (string-append "gated-root: " ref " (" file ")")
                        (hashtable-ref rooted ref #f) #t)))
        (append (dce-shim-core-fn-refs file) (fh-call-refs file))))
    (dce-shim-files))
  (gate-check "gated-root: the scan sees the poller, port and Handler calls"
              (filter (lambda (r) (not (hashtable-ref used r #f)))
                      '("jolt.io-poller/cancel!" "clojure.core.async/__custom-put!!"
                        "clojure.core.async.impl.protocols/__claim-handler"))
              '()))

;; The JVM spellings of a call by name count as the clojure.core fn (dce-host-by-name).
(let ((refs (lambda (src) (dce-collect-refs '() (analyze (make-analyze-ctx "app.core") (jolt-ce-read src))))))
  (gate-check "host spelling: Compiler/eval is eval"
              (has? "clojure.core/eval" (refs "(clojure.lang.Compiler/eval 1)")) #t)
  (gate-check "host spelling: Var/find is find-var"
              (has? "clojure.core/find-var" (refs "(clojure.lang.Var/find 'a/b)")) #t)
  (gate-check "host spelling: Var/intern is intern"
              (has? "clojure.core/intern" (refs "(clojure.lang.Var/intern 'a 'b)")) #t)
  (gate-check "host spelling: .findInternedVar is ns-resolve, and its target is walked"
              (let ((r (refs "(.findInternedVar (find-ns 'a) 'b)")))
                (list (has? "clojure.core/ns-resolve" r) (has? "clojure.core/find-ns" r))) '(#t #t)))

;; A program that reaches only wait-ready (as jolt.socket does) keeps cancel!,
;; forget! and what they call, since process.ss calls them by name once
;; wait-ready is bound. A program that never reaches the poller keeps none of it.
(let* ((rec (lambda (fqn refs) (dce-rec #f fqn refs (string-append "(" fqn ")"))))
       (poller (list (rec "jolt.io-poller/wait-ready" '())
                     (rec "jolt.io-poller/cancel!" '("jolt.io-poller/cancel-table!"))
                     (rec "jolt.io-poller/cancel-table!" '())
                     (rec "jolt.io-poller/forget!" '())
                     (rec "jolt.io-poller/unused" '())))
       (kept (lambda (main-refs)
               (let-values (((core-strs app-strs dc)
                             (dce-shake '() (cons (rec "gate.app/-main" main-refs) poller)
                                        "gate.app/-main" '())))
                 app-strs)))
       (kept? (lambda (strs fqn) (and (member (string-append "(" fqn ")") strs) #t))))
  (let ((strs (kept '("jolt.io-poller/wait-ready"))))
    (gate-check "gated-root: reaching wait-ready keeps cancel!"
                (kept? strs "jolt.io-poller/cancel!") #t)
    (gate-check "gated-root: ...and what cancel! calls"
                (kept? strs "jolt.io-poller/cancel-table!") #t)
    (gate-check "gated-root: ...and forget!"
                (kept? strs "jolt.io-poller/forget!") #t)
    (gate-check "gated-root: ...but not a poller def nothing names"
                (kept? strs "jolt.io-poller/unused") #f))
  (gate-check "gated-root: a program that never reaches the poller keeps none of it"
              (kept? (kept '()) "jolt.io-poller/cancel!") #f))

(gate-summary "dce-refs")

