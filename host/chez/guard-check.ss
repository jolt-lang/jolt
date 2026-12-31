;; guard-check.ss — a guard whose clauses can all decline.
;;
;; Chez tests a guard's clauses after it has unwound to the guard, and when none
;; matches it goes back into the raise to hand the exception on. Every
;; dynamic-wind in between is entered and left once more: a program's finally
;; runs twice, a namespace load finds itself entered again, a mutex taken
;; outside its wind is released by a thread that does not hold it.
;; jolt-catch-when (values.ss) tests at the raise, before anything unwinds, and
;; leaves an exception it declines where it was. A guard that catches everything
;; never goes back.
;;
;; Checked: every guard in the handwritten host files ends in an else or #t
;; clause, and so does every guard the runtime writes as text (a string in those
;; files, or a line of the Clojure half of the compiler).
(import (chezscheme))
(include "host/chez/gate-scan-lib.ss")

(define failures 0)
(define guards 0)
(define (fail! path line what)
  (set! failures (+ failures 1))
  (printf "  FAIL: ~a:~a ~a\n" path line what))

(define (runtime-file? path)
  (and (gs-string-suffix? ".ss" path)
       (not (gs-string-contains? path "/seed/"))
       (not (gs-string-contains? path "/stub/"))
       (not (gs-string-suffix? "-test.ss" path))
       (not (gs-string-suffix? "/guard-check.ss" path))))

(define (index-of s sub from)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i from))
      (cond ((> (+ i m) n) #f)
            ((string=? sub (substring s i (+ i m))) i)
            (else (loop (+ i 1)))))))

(define (line-at text pos)
  (let loop ((i 0) (line 1))
    (if (>= i pos) line
        (loop (+ i 1) (if (char=? (string-ref text i) #\newline) (+ line 1) line)))))

;; A guard written as text: something after "(guard (" catches everything.
(define (text-guard-ok? s)
  (let ((at (index-of s "(guard (" 0)))
    (or (not at) (index-of s "(#t" at) (index-of s "(else" at))))

(define (expr x) (if (annotation? x) (annotation-expression x) x))
(define (strip x)
  (cond ((annotation? x) (annotation-stripped x))
        ((pair? x) (cons (strip (car x)) (strip (cdr x))))
        (else x)))
(define (catch-all? clause) (and (pair? clause) (memq (car clause) '(else #t)) #t))
;; (guard (e clause ...) body ...). A procedure or variable that happens to be
;; called guard is told apart by what follows the name: clauses are all lists.
(define (guard-spec e)
  (and (eq? (expr (car e)) 'guard) (pair? (cdr e))
       (let ((spec (strip (cadr e))))
         (and (list? spec) (pair? spec) (symbol? (car spec)) (andmap pair? (cdr spec))
              (pair? (cddr e))
              spec))))

(define (check-file path)
  (let* ((text (gs-normalize-gambit-sharps (gs-slurp path)))
         (ip (open-input-string text))
         (sfd (make-source-file-descriptor path (open-bytevector-input-port (string->utf8 text)))))
    (define (line-of x) (line-at text (source-object-bfp (annotation-source x))))
    (define (visit x line)
      (let ((e (expr x)) (line (if (annotation? x) (lambda () (line-of x)) line)))
        (cond
          ((pair? e)
           (let ((spec (guard-spec e)))
             (when spec
               (set! guards (+ guards 1))
               (unless (and (pair? (cdr spec)) (catch-all? (car (reverse spec))))
                 (fail! path (line) "guard with no else clause; use jolt-catch-when"))))
           (let loop ((e e))
             (cond ((pair? e) (visit (car e) line) (loop (expr (cdr e))))
                   ((vector? e) (visit e line)))))
          ((vector? e) (vector-for-each (lambda (y) (visit y line)) e))
          ((string? e)
           (unless (text-guard-ok? e)
             (fail! path (line) "emitted guard with no else clause"))))))
    (let loop ((bfp 0))
      (let-values (((x bfp) (get-datum/annotations ip sfd bfp)))
        (unless (eof-object? x)
          (visit x (lambda () 1))
          (loop bfp))))))

(define (check-clojure-file path)
  (let ((text (gs-slurp path)))
    (let loop ((start 0) (line 1))
      (let* ((end (or (index-of text "\n" start) (string-length text)))
             (s (substring text start end)))
        (when (index-of s "(guard (" 0) (set! guards (+ guards 1)))
        (unless (text-guard-ok? s)
          (fail! path line "emitted guard with no else clause"))
        (when (< end (string-length text)) (loop (+ end 1) (+ line 1)))))))

(for-each
  (lambda (dir) (gs-walk-files dir (lambda (p) (when (runtime-file? p) (check-file p)))))
  '("host/chez" "host/gambit"))
(gs-walk-files "jolt-core"
  (lambda (p) (when (gs-string-suffix? ".clj" p) (check-clojure-file p))))

(cond
  ((< guards 500)
   (printf "guard check: found only ~a guards; the scan is not reading the runtime\n" guards)
   (exit 1))
  ((> failures 0) (exit 1))
  (else (printf "OK: ~a guards, each with an else clause\n" guards) (exit 0)))
