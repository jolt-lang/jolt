;; Every name the runtime's Scheme refers to is defined by something it loads.
;;   chez --script test/chez/unbound-names-test.ss
;;
;; Chez compiles a reference to a name nothing defines, and it raises only when
;; it runs. In a branch only Windows or macOS takes, no Linux gate runs it:
;; proc-win-open-redirect lost a constant in v0.8.36 and every process jolt.exe
;; started with a redirect failed, git for a :git/tag dependency among them.
;;
;; Each file is expanded over the booted runtime. The expander renames locals to
;; gensyms, so a plain symbol left outside a quote is a top-level reference.

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define scheme-files
  (let ((dir (lambda (d) (map (lambda (f) (string-append d "/" f))
                              (filter (lambda (f) (string=? (path-extension f) "ss")) (list-sort string<? (directory-list d)))))))
    (append (dir "host/chez") (dir "host/chez/java"))))
(define (read-forms file)
  (call-with-input-file file
    (lambda (p) (let loop ((acc '())) (let ((x (read p))) (if (eof-object? x) (reverse acc) (loop (cons x acc))))))))
(define (loads-of file)
  (let ((acc '()))
    (let walk ((x (read-forms file)))
      (when (pair? x)
        (if (and (memq (car x) '(load include)) (pair? (cdr x)) (string? (cadr x)))
            (set! acc (cons (cadr x) acc))
            (begin (walk (car x)) (walk (cdr x))))))
    acc))
(define lazy-files
  (let ((acc '()))
    (let walk ((x (read-forms "host/chez/lazy-shims-index.ss")))
      (cond ((pair? x) (walk (car x)) (walk (cdr x)))
            ((vector? x) (vector-for-each walk x))
            ((and (string? x) (member x scheme-files) (not (member x acc))) (set! acc (cons x acc)))))
    (reverse acc)))
(for-each load lazy-files)
;; what a jolt process can load: the CLI's files, theirs, and the lazy ones
(define runtime-files
  (let loop ((todo (cons* "host/chez/cli.ss" "host/chez/rt.ss" lazy-files)) (seen '()))
    (cond ((null? todo) (reverse seen))
          ((or (member (car todo) seen) (not (member (car todo) scheme-files))) (loop (cdr todo) seen))
          (else (loop (append (loads-of (car todo)) (cdr todo)) (cons (car todo) seen))))))

;; The keywords an expansion is written in (top-level-syntax? says yes to any
;; name, so it cannot tell). A definition is a set! by now.
(define core-forms '(begin case-lambda if lambda let letrec letrec* set!))
(define defined (make-eq-hashtable))
(define refs '())                      ; (file . name), once per file
(define (walk! seen file x)
  (cond
    ((pair? x)
     (case (car x)
       ((quote $primitive) (void))
       ;; (_ conventions entry-expression argument-types result-type)
       (($foreign-procedure $foreign-callable) (walk! seen file (caddr x)))
       (else
        (when (and (eq? (car x) 'set!) (symbol? (cadr x))) (hashtable-set! defined (cadr x) #t))
        (let loop ((x x))
          (cond ((pair? x) (walk! seen file (car x)) (loop (cdr x)))
                ((not (null? x)) (walk! seen file x)))))))
    ((and (symbol? x) (not (gensym? x)) (not (memq x core-forms)) (not (hashtable-ref seen x #f)))
     (hashtable-set! seen x #t)
     (set! refs (cons (cons file x) refs)))))
(define forms 0)
;; asked before anything is expanded: expanding a record definition again unbinds
;; the names the loaded one gave
(define bound-at-boot
  (let ((t (make-eq-hashtable)))
    (for-each (lambda (s) (when (top-level-bound? s) (hashtable-set! t s #t))) (oblist))
    t))
(for-each
  (lambda (file)
    (let ((seen (make-eq-hashtable)))
      (for-each (lambda (form)
                  (unless (and (pair? form) (memq (car form) '(load import)))
                    (set! forms (fx+ forms 1))
                    (walk! seen file (expand form))))
                (read-forms file))))
  runtime-files)
(define missing
  (filter (lambda (r) (not (or (hashtable-ref bound-at-boot (cdr r) #f) (hashtable-ref defined (cdr r) #f))))
          refs))

(for-each (lambda (m) (printf "FAIL: ~a refers to ~a, which nothing defines\n" (car m) (cdr m))) (reverse missing))
(printf "unbound names: ~a files, ~a forms, ~a missing\n" (length runtime-files) forms (length missing))
;; a scan that read next to nothing passes too
(when (or (pair? missing) (< (length runtime-files) 60)) (exit 1))
