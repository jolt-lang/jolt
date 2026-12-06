;; shorten-js.ss — rename the long generated identifiers in a gsc js bundle.
;;
;; Run on CHEZ (make gambitweb does this after gsc):
;;   chez --script host/gambit/shorten-js.ss IN.js OUT.js
;;
;; gsc names every continuation block after its procedure and every constant
;; after its module: _bb12_jolt_2d_assoc_2d_in, _cst20598__repl_2d_main. The
;; bundle holds about 450,000 distinct ones and they are a third of its bytes.
;; Each becomes $ plus a base-36 counter. Only names of those two shapes are
;; touched, and each is renamed everywhere it occurs, so the program is the same
;; one; the Gambit runtime's own names (_aa4, _n, _r) are already short.
;;
;; Measured on the full profile: 77 MB -> 50 MB raw, 8.1 MB -> 7.2 MB gzipped,
;; 4.4 MB brotli.

(import (chezscheme))

(define args (command-line-arguments))
(unless (= (length args) 2)
  (display "usage: shorten-js.ss IN.js OUT.js\n")
  (exit 1))

(define in (open-input-file (car args)))
(define out (open-output-file (cadr args) 'replace))

(define (word-char? c)
  (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_) (char=? c #\$)))

;; _bb<digits>_<rest> or _cst<digits>__<rest>, rest non-empty
(define (generated-name? s)
  (define n (string-length s))
  (define (digits-then i sep)
    (let loop ((j i))
      (cond ((and (< j n) (char-numeric? (string-ref s j))) (loop (+ j 1)))
            ((= j i) #f)
            (else (let ((k (+ j (string-length sep))))
                    (and (< k n)
                         (string=? (substring s j k) sep)))))))
  (cond ((and (> n 3) (string=? (substring s 0 3) "_bb")) (digits-then 3 "_"))
        ((and (> n 4) (string=? (substring s 0 4) "_cst")) (digits-then 4 "__"))
        (else #f)))

(define names (make-hashtable string-hash string=?))
(define counter 0)

(define (short-name s)
  (or (hashtable-ref names s #f)
      (let ((v (string-append "$" (number->string counter 36))))
        (set! counter (+ counter 1))
        (hashtable-set! names s v)
        v)))

;; Stream: copy non-word characters through; collect each word and rename it if
;; it has a generated shape. A word starts only after a non-word character, so
;; the tail of a longer identifier is never mistaken for a name.
(let loop ((word '()))
  (let ((c (read-char in)))
    (cond
      ((and (not (eof-object? c)) (word-char? c))
       (loop (cons c word)))
      (else
       (unless (null? word)
         (let ((w (list->string (reverse word))))
           (put-string out (if (generated-name? w) (short-name w) w))))
       (unless (eof-object? c)
         (write-char c out)
         (loop '()))))))

(close-port in)
(close-port out)
(display (string-append "shorten-js: renamed " (number->string counter)
                        " identifiers\n"))
