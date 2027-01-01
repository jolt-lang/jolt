;; Random programs against type inference: see test/chez/type-fuzz.clj. Run:
;;   chez --script test/chez/type-fuzz-test.ss
;; TYPE_FUZZ_FROM and TYPE_FUZZ_COUNT choose the programs, by number.

(import (chezscheme))
(load "host/chez/gate-boot.ss")
;; the check is run by hand, so that a call it rejects can be run too
(set! jolt-check-off? #t)

(define (load-forms path ns)
  (let* ((src (call-with-input-file path get-string-all)) (n (string-length src)))
    (let loop ((i 0))
      (let skip ((i i))
        (cond ((>= i n) (void))
              ((char-whitespace? (string-ref src i)) (skip (+ i 1)))
              ((char=? (string-ref src i) #\;)
               (let eol ((j i)) (if (or (>= j n) (char=? (string-ref src j) #\newline)) (skip j) (eol (+ j 1)))))
              (else
               (let-values (((f j) (rdr-read-form src i n)))
                 (jolt-compile-eval (substring src i j) ns)
                 (loop j))))))))
(load-forms "test/chez/type-fuzz.clj" "type-fuzz")
(define (fz nm) (var-deref "type-fuzz" nm))
(define analyze (var-deref "jolt.analyzer" "analyze"))
(define deref (var-deref "clojure.core" "deref"))
(define (env-number nm default) (let ((v (getenv nm))) (or (and v (string->number v)) default)))
(define from (env-number "TYPE_FUZZ_FROM" 0))
(define n (env-number "TYPE_FUZZ_COUNT" 400))

;; What the expression SRC answers (type-fuzz/text-of), or #f when it does not compile:
;; what it throws as it runs, it answers with.
(define (run src optimize?)
  (set-optimize! optimize?)
  (let ((v (guard (e (#t #f)) (jolt-compile-eval ((fz "text-of") src) "type-fuzz"))))
    (set-optimize! #f)
    v))

(define fails 0) (define answered 0) (define flagged 0) (define typed 0) (define skipped 0)
(define (check-program i form src claims)
  ((fz "start!"))
  (let ((out (run ((fz "traced") form) #f)))
    (if (not out)
        (set! skipped (+ skipped 1))
        (let* ((ids (deref (fz "returned")))
               (ps ((fz "problems") form claims ids out (or (run src #t) (jolt-vector (keyword #f "threw"))))))
          (when (= 3 (jolt-count out)) (set! answered (+ answered 1)))
          (when (> (jolt-count (jolt-nth claims 1)) 0) (set! flagged (+ flagged 1)))
          (unless (eq? (keyword #f "any") (jolt-nth claims 0)) (set! typed (+ typed 1)))
          (when (> (jolt-count ps) 0)
            (set! fails (+ fails 1))
            (printf "FAIL program ~a:~a\n" i src)
            (do ((j 0 (+ j 1))) ((= j (jolt-count ps))) (printf "  ~a\n" (jolt-nth ps j))))))))
(do ((i from (+ i 1))) ((= i (+ from n)))
  (let* ((form ((fz "program") i))
         (src ((fz "plain") form))
         ;; a program no Clojure compiles, such as a recur that changes a primitive
         ;; loop local's type, says nothing
         (node (guard (e (#t #f)) (analyze (make-analyze-ctx "type-fuzz") (jolt-ce-read src)))))
    (if node
        (check-program i form src ((fz "verdict") node))
        (set! skipped (+ skipped 1)))))

(printf "type-fuzz: ~a programs, ~a answer, ~a typed, ~a with a call that always throws, ~a do not compile, ~a wrong\n"
        n answered typed flagged skipped fails)

;; --- programs with definitions -----------------------------------------------------
(define program-unit (var-deref "jolt.passes.types.defs" "program-unit"))
(define held-vars (var-deref "jolt.passes.types.program" "held-vars"))
(define mark-held (var-deref "jolt.passes.types.program" "mark-held"))
(define protocol-methods (var-deref "jolt.host" "protocol-methods"))
(define dn (env-number "TYPE_FUZZ_DEFS" (quotient n 2)))
(define d-answered 0) (define d-flagged 0) (define d-skipped 0) (define d-fails 0)
;; Program I in a namespace of its own: each definition run as it is reached, and then the
;; expression. One whose definitions do not load is not a program.
(define (check-definitions i)
  (let* ((forms (seq->list (jolt-seq ((fz "program-with-definitions") i))))
         (ns (string-append "fuzzed.p" (number->string i)))
         (defs (list-head forms (- (length forms) 1)))
         (srcs (map (fz "plain") forms)))
    ((fz "start!"))
    (let* ((loaded? (guard (e (#t #f))
                      (jolt-compile-eval (string-append "(ns " ns ")") "user")
                      (jolt-compile-eval "(refer 'type-fuzz :only '[chk u shown])" ns)
                      (for-each (lambda (form) (jolt-compile-eval ((fz "traced") form) ns)) defs)
                      #t))
           (out (and loaded?
                     (guard (e (#t #f))
                       (jolt-compile-eval ((fz "text-of") ((fz "traced") (list-ref forms (length defs)))) ns))))
           (ids (deref (fz "returned")))
           (nodes (and out
                       (guard (e (#t #f))
                         (map (lambda (src) (analyze (make-analyze-ctx ns) (jolt-ce-read src))) srcs)))))
      (if (not nodes)
          (set! d-skipped (+ d-skipped 1))
          (let* ((held (held-vars (apply jolt-vector nodes) (jolt-vector) #f))
                 (nodes (apply jolt-vector (map (lambda (node) (mark-held held node)) nodes)))
                 (program (program-unit (chez-record-shapes-map) (protocol-methods #f) nodes))
                 (r ((fz "problems-with-definitions") program (apply jolt-vector forms) nodes ids out))
                 (ps (jolt-nth r 0)))
            (when (= 3 (jolt-count out)) (set! d-answered (+ d-answered 1)))
            (when (> (jolt-nth r 1) 0) (set! d-flagged (+ d-flagged 1)))
            (when (> (jolt-count ps) 0)
              (set! d-fails (+ d-fails 1))
              (printf "FAIL program with definitions ~a:\n" i)
              (for-each (lambda (src) (printf "~a\n" src)) srcs)
              (do ((j 0 (+ j 1))) ((= j (jolt-count ps))) (printf "  ~a\n" (jolt-nth ps j)))))))))
(do ((i from (+ i 1))) ((= i (+ from dn))) (check-definitions i))
(printf "type-fuzz: ~a programs with definitions, ~a answer, ~a with a call that always throws, ~a do not load, ~a wrong\n"
        dn d-answered d-flagged d-skipped d-fails)
;; a generator whose programs all throw, or are all :any, would test nothing
(define (enough what count least)
  (or (> count least)
      (begin (printf "FAIL only ~a ~a, of ~a programs: the generator tests too little\n" count what n) #f)))
(define tests-enough?
  (let* ((a (enough "answer" answered (quotient n 5)))
         (t (enough "are typed" typed (quotient n 2)))
         (f (enough "have a call that always throws" flagged (quotient n 40)))
         (c (enough "compile" (- n skipped) (- n (quotient n 10) 1)))
         (da (enough "programs with definitions answer" d-answered (quotient dn 8)))
         (df (enough "programs with definitions have a call that always throws" d-flagged (quotient dn 10))))
    (and a t f c da df)))
(exit (if (and (= 0 fails d-fails) tests-enough?) 0 1))
