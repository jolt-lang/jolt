;; (trap-check-has-source?): whether this Chez gives a loop's interrupt check
;; a source position, which is what chez-patches/0014 adds. It compiles a loop
;; read annotated and looks for a return point Chez made itself (no sexpr)
;; that carries one. Loaded by test/chez/loop-source-test.ss and
;; test/chez/sample-test.clj, so each asks about the patch it needs.
(define (trap-check-has-source?)
  (define (field rec name)
    (let loop ((rtd (record-rtd rec)))
      (and rtd
           (let find ((ns (vector->list (record-type-field-names rtd))) (i 0))
             (cond ((null? ns) (loop (record-type-parent rtd)))
                   ((eq? (car ns) name) ((record-accessor rtd i) rec))
                   (else (find (cdr ns) (+ i 1))))))))
  (let* ((scm "(lambda (n) (let l ((i 0)) (if (fx< i n) (l (fx+ i 1)) i)))")
         (sfd (make-source-file-descriptor "trap-source-probe"
                                           (open-bytevector-input-port (string->utf8 scm))))
         (d (call-with-values
             (lambda () (get-datum/annotations (open-string-input-port scm) sfd 0))
             (lambda (a p) a)))
         (f (parameterize ((generate-inspector-information #t)
                           (generate-procedure-source-information #f)
                           (generate-interrupt-trap #t))
              (compile d)))
         (info (#%$code-info (#%$closure-code f)))
         (rpis (and info (field info 'rpis))))
    (and (vector? rpis)
         (exists (lambda (r) (and (not (field r 'sexpr)) (field r 'src) #t))
                 (vector->list rpis)))))
