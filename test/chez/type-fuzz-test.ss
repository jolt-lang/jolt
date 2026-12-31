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
;; a generator whose programs all throw, or are all :any, would test nothing
(define (enough what count least)
  (or (> count least)
      (begin (printf "FAIL only ~a ~a, of ~a programs: the generator tests too little\n" count what n) #f)))
(define tests-enough?
  (let* ((a (enough "answer" answered (quotient n 4)))
         (t (enough "are typed" typed (quotient n 2)))
         (f (enough "have a call that always throws" flagged (quotient n 40)))
         (c (enough "compile" (- n skipped) (- n (quotient n 10) 1))))
    (and a t f c)))
(exit (if (and (= 0 fails) tests-enough?) 0 1))
