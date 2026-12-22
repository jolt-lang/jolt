;; scanner.ss — java.util.Scanner (JDK 21 Scanner.java), lazy-loaded.
;;
;; A Scanner is a text buffer, a position in it, and a source it refills from.
;; Every operation is a decision over buffer[pos..]: skip the delimiters, find
;; where the token ends, find the line separator. A decision that ran into the
;; end of the buffer while the source still has input is not final -- the
;; delimiter run may go on, the token may be longer, a \r may be the first half
;; of \r\n -- so the buffer is refilled and the decision retaken. That is the
;; JDK's hitEnd/needInput protocol, and it is what keeps a Scanner over
;; System/in interactive: it reads only as far as the answer needs, never the
;; whole stream up front.
;;
;; The source is a Reader whatever was passed in. A String is the whole buffer
;; and no source. An InputStream is wrapped in an InputStreamReader (with the
;; charset the constructor named), a File or Path opened as a FileInputStream
;; first, and any Reader (a jolt reader, *in*, a reify) is read through its own
;; read(char[],int,int), so the Scanner never reaches past a reader's buffering.
;;
;; Every search runs from the scan position with the buffer's start as its
;; origin (irx-search-from, regex.ss), as Matcher.find(from) does: irregex's own
;; start argument is also where \A and ^ anchor, so a delimiter of \A, the usual
;; way to read a whole input as one token, matched again at every position.
;;
;; The delimiter is 'ws for the default \p{javaWhitespace}+, scanned a char at a
;; time with java-whitespace?, or a regex for useDelimiter. Numbers follow the
;; JDK's US-locale grammar: an optional sign, digits in the radix with optional
;; "," grouping, then Integer.parseInt & co. on the separator-free digits, whose
;; NumberFormatException message becomes the InputMismatchException's.

;; state #(buf pos source eof? delim radix closed? last-match)
;;   buf     the text read so far that is still reachable (consumed text is
;;           dropped from the front now and then; see sc-compact!)
;;   source  a Reader, or #f once EOF is reached or for a String source
;;   delim   'ws or a regex-t
;;   last-match  the matcher of the last successful findInLine / next(pattern) /
;;           skip, which .match returns, or #f
(define-syntax sc-st (syntax-rules () ((_ self i) (vector-ref (jhost-state self) i))))
(define-syntax sc-set! (syntax-rules () ((_ self i v) (vector-set! (jhost-state self) i v))))
(define (sc-buf self) (sc-st self 0))
(define (sc-pos self) (sc-st self 1))
(define (sc-eof? self) (sc-st self 3))
(define (sc-delim self) (sc-st self 4))
(define (sc-radix self) (sc-st self 5))

(define scanner-default-delimiter "\\p{javaWhitespace}+")
(define scanner-chunk 1024)

(define (sc-ensure-open self)
  (when (sc-st self 6) (throw-jvm 'IllegalStateException "Scanner closed")))

;; Read one more chunk from the source onto the buffer; #f at EOF. A chunk asks
;; for at least as much as is still unread, so a token or line that spans many
;; reads doubles the buffer each time, as the JDK's makeSpace does: each refill
;; copies the unread text and each retry rescans it, and fixed-size chunks made
;; a long line quadratic (800k chars took 1.4 s). A Reader answers what it has,
;; so asking for more does not wait for more.
(define (sc-fill! self)
  (let ((src (sc-st self 2)))
    (if (not src)
        (begin (sc-set! self 3 #t) #f)
        (let* ((want (fxmax scanner-chunk (fx- (string-length (sc-buf self)) (sc-pos self))))
               (arr (make-jolt-array (make-string want) 'char))
               (n (jnum->exact (record-method-dispatch src "read"
                                 (list->cseq (list arr 0 want))))))
          (cond
            ((and (fixnum? n) (fx>? n 0))
             (sc-compact! self)
             (sc-set! self 0 (string-append (sc-buf self) (char-array-region arr 0 n)))
             #t)
            ((eqv? n 0) #t)                ; a Reader may answer 0; ask again
            (else (sc-set! self 2 #f) (sc-set! self 3 #t) #f))))))

;; Drop the consumed front once it is most of the buffer, so a long scan keeps
;; the buffer near the size of what is still unread.
(define (sc-compact! self)
  (let ((p (sc-pos self)) (b (sc-buf self)))
    (when (and (fx>? p 4096) (fx>? (fx* p 2) (string-length b)))
      (sc-set! self 0 (substring b p (string-length b)))
      (sc-set! self 1 0))))

;; One more chunk unless the source is already done; #t when text arrived.
(define (sc-more! self) (and (not (sc-eof? self)) (sc-fill! self)))

;; --- delimiters ----------------------------------------------------------------
;; The end of the delimiter run starting at I (I itself when none), or #f when
;; the run reaches the end of the buffer and more input could extend it.
(define (sc-delim-end self i)
  (let* ((b (sc-buf self)) (n (string-length b)) (d (sc-delim self)))
    (if (eq? d 'ws)
        (let loop ((j i))
          (cond ((fx<? j n) (if (java-whitespace? (string-ref b j)) (loop (fx+ j 1)) j))
                ((sc-eof? self) j)
                (else #f)))
        (let ((m (irx-search-from (regex-t-irx d) b i)))
          (cond ((not (and m (fx=? (irregex-match-start-index m 0) i)))
                 (if (or (fx<? i n) (sc-eof? self)) i #f))
                ((and (fx=? (irregex-match-end-index m 0) n) (not (sc-eof? self))) #f)
                (else (irregex-match-end-index m 0)))))))

;; Where the token starting at I ends: the start of the next delimiter (at least
;; one char on, so an empty-matching delimiter still makes progress), or #f when
;; none is in the buffer and more input could hold one.
(define (sc-token-end self i)
  (let* ((b (sc-buf self)) (n (string-length b)) (d (sc-delim self)))
    (if (eq? d 'ws)
        (let loop ((j i))
          (cond ((fx<? j n) (if (java-whitespace? (string-ref b j)) j (loop (fx+ j 1))))
                ((sc-eof? self) n)
                (else #f)))
        (let ((irx (regex-t-irx d)))
          (let find ((from i))
            (let ((m (and (fx<=? from n) (irx-search-from irx b from))))
              (cond ((not m) (if (sc-eof? self) n #f))
                    ((and (fx=? (irregex-match-end-index m 0) i) (fx<? from n)) (find (fx+ from 1)))
                    (else (irregex-match-start-index m 0)))))))))

;; The next token without consuming it: (values start end), or (values #f #f)
;; when the input holds no more tokens.
(define (sc-peek-token self)
  (sc-ensure-open self)
  (let retry ()
    (let ((s (sc-delim-end self (sc-pos self))))
      (cond
        ((not s) (sc-more! self) (retry))
        ((fx=? s (string-length (sc-buf self)))
         (if (sc-more! self) (retry) (values #f #f)))
        (else
         (let ((e (sc-token-end self s)))
           (if e (values s e) (begin (sc-more! self) (retry)))))))))

;; JDK throwFor: NoSuchElementException when the input is exhausted, else the
;; token is there but the wrong shape — InputMismatchException.
(define (sc-no-token) (jolt-throw (jolt-host-throwable/nil-cause "java.util.NoSuchElementException" jolt-nil)))
(define (sc-mismatch msg) (jolt-throw (jolt-host-throwable/nil-cause "java.util.InputMismatchException" msg)))

(define (sc-token self)
  (let-values (((s e) (sc-peek-token self)))
    (if s (substring (sc-buf self) s e) #f)))
(define (sc-take! self)
  (let-values (((s e) (sc-peek-token self)))
    (unless s (sc-no-token))
    (sc-set! self 1 e)
    (sc-set! self 7 #f)
    (substring (sc-buf self) s e)))

;; Read the next token through PARSE, which answers the value or a mismatch
;; message string (#f for none) -- consumed only when it parsed.
(define (sc-next-as self parse)
  (let-values (((s e) (sc-peek-token self)))
    (unless s (sc-no-token))
    (let ((v (parse (substring (sc-buf self) s e))))
      (if (or (string? v) (not v))
          (sc-mismatch (or v jolt-nil))
          (begin (sc-set! self 1 e) (sc-set! self 7 #f) (car v))))))
(define (sc-has-as? self parse)
  (let ((t (sc-token self)))
    (and t (let ((v (parse t))) (pair? v)))))

;; --- number grammar ---------------------------------------------------------------
(define (sc-digit? c radix)
  (let ((v (cond ((char<=? #\0 c #\9) (fx- (char->integer c) 48))
                 ((char<=? #\a (char-downcase c) #\z) (fx+ 10 (fx- (char->integer (char-downcase c)) 97)))
                 (else 99))))
    (fx<? v radix)))
;; The numeral at [i, n): plain digits, or 1-3 digits, the first not 0, then
;; ",ddd" groups (the JDK's groupedNumeral). Answers the index past it, or #f
;; when there is none.
(define (sc-numeral-end t i n radix)
  (let digits ((j i))
    (if (and (fx<? j n) (sc-digit? (string-ref t j) radix))
        (digits (fx+ j 1))
        (cond ((fx=? j i) #f)
              ((and (fx<? j n) (char=? (string-ref t j) #\,) (fx<=? (fx- j i) 3)
                    (not (char=? (string-ref t i) #\0)))
               (let group ((k j))
                 (if (and (fx<=? (fx+ k 4) n) (char=? (string-ref t k) #\,)
                          (sc-digit? (string-ref t (fx+ k 1)) radix)
                          (sc-digit? (string-ref t (fx+ k 2)) radix)
                          (sc-digit? (string-ref t (fx+ k 3)) radix))
                     (group (fx+ k 4))
                     (and (fx>? k j) k))))
              (else j)))))
(define (sc-strip-groups t) (list->string (remv #\, (string->list t))))
(define (sc-sign-end t n)
  (if (and (fx>? n 0) (memv (string-ref t 0) '(#\+ #\-))) 1 0))

;; An integer token of TYPE ("byte" … "long", "big") in RADIX: (value) or a
;; message / #f, as sc-next-as wants.
(define (sc-parse-int type radix)
  (lambda (t)
    (let* ((n (string-length t)) (i (sc-sign-end t n)) (e (sc-numeral-end t i n radix)))
      (if (and e (fx=? e n))
          (let* ((digits (sc-strip-groups t))
                 (v (java-int-parse digits radix (cadr (assoc type java-int-types))
                                    (caddr (assoc type java-int-types)))))
            (if (symbol? v) (java-int-error-message digits radix type v) (list v)))
          #f))))

;; A decimal token: [+-]? (numeral (. digits*)? | . digits+) ([eE][+-]?digits)?,
;; or NaN / Infinity when SPECIALS? (nextDouble, not nextBigDecimal).
(define (sc-decimal-shape? t specials?)
  (let* ((n (string-length t)) (i (sc-sign-end t n)))
    (define (digits-end j) (let loop ((k j)) (if (and (fx<? k n) (char-numeric? (string-ref t k))) (loop (fx+ k 1)) k)))
    (define (exponent-ok? j)
      (or (fx=? j n)
          (and (memv (string-ref t j) '(#\e #\E))
               (let* ((k (fx+ j 1))
                      (k (if (and (fx<? k n) (memv (string-ref t k) '(#\+ #\-))) (fx+ k 1) k))
                      (e (digits-end k)))
                 (and (fx>? e k) (fx=? e n))))))
    (cond
      ((and specials? (member (substring t i n) '("NaN" "Infinity"))) #t)
      ((sc-numeral-end t i n 10)
       => (lambda (j)
            (if (and (fx<? j n) (char=? (string-ref t j) #\.))
                (exponent-ok? (digits-end (fx+ j 1)))
                (exponent-ok? j))))
      ((and (fx<? i n) (char=? (string-ref t i) #\.))
       (let ((e (digits-end (fx+ i 1)))) (and (fx>? e (fx+ i 1)) (exponent-ok? e))))
      (else #f))))
(define (sc-parse-double t)
  (and (sc-decimal-shape? t #t)
       (let ((v (parse-double-str (sc-strip-groups t)))) (and v (list v)))))
;; Float.parseFloat: the token rounded once to a float, past its range an
;; infinity (natives-num.ss java-float-parse)
(define (sc-parse-float t)
  (and (sc-decimal-shape? t #t)
       (let ((v (java-float-parse (sc-strip-groups t)))) (and v (list (make-jfloat v))))))
(define (sc-parse-bigdec t)
  (and (sc-decimal-shape? t #f)
       (list (host-new "BigDecimal" (sc-strip-groups t)))))
(define (sc-parse-big radix)
  (let ((p (sc-parse-int "big" radix)))
    (lambda (t)
      (let ((v (p t)))
        (if (pair? v) (list (host-new "BigInteger" (sc-strip-groups t) radix)) v)))))
(define (sc-parse-bool t)
  (cond ((string-ci=? t "true") (list #t))
        ((string-ci=? t "false") (list #f))
        (else #f)))

;; A reader with an optional radix argument: nextInt() and nextInt(radix).
(define (sc-radix-method f)
  (case-lambda
    ((self) (f self (sc-radix self)))
    ((self radix) (f self (jnum->exact radix)))))

;; --- patterns ----------------------------------------------------------------------
(define (sc-pattern p) (if (regex-t? p) p (jolt-re-pattern p)))
;; Does regex P match the WHOLE of token T? (hasNext(pattern) / next(pattern))
;; A full match, Matcher.matches(): "a|ab" matches "ab", though its leftmost
;; search hit is "a".
(define (sc-token-matches? p t)
  (irregex-match (regex-t-irx p) t))
;; A matcher over S whose last match is P's first match at or after FROM — what
;; .match hands back.
(define (sc-matcher-at p s from)
  (let ((m (jolt-re-matcher p s)))
    (and (jolt-matcher-find-from m from) m)))

;; --- lines -------------------------------------------------------------------------
(define (sc-line-sep? c) (memv c '(#\newline #\return #\x2028 #\x2029 #\x85)))
;; From I: (values line-end sep-end), or (values #f #f) when the buffer does not
;; yet decide where this line ends.
(define (sc-line-bounds self i)
  (let* ((b (sc-buf self)) (n (string-length b)))
    (let loop ((j i))
      (cond
        ((fx=? j n) (if (sc-eof? self) (values n n) (values #f #f)))
        ((char=? (string-ref b j) #\return)
         (cond ((fx<? (fx+ j 1) n)
                (values j (if (char=? (string-ref b (fx+ j 1)) #\newline) (fx+ j 2) (fx+ j 1))))
               ((sc-eof? self) (values j (fx+ j 1)))
               (else (values #f #f))))
        ((sc-line-sep? (string-ref b j)) (values j (fx+ j 1)))
        (else (loop (fx+ j 1)))))))
(define (sc-line self)
  (let retry ()
    (let-values (((le se) (sc-line-bounds self (sc-pos self))))
      (if le (values le se) (begin (sc-more! self) (retry))))))
(define (sc-has-line? self)
  (sc-ensure-open self)
  (or (fx<? (sc-pos self) (string-length (sc-buf self)))
      (and (sc-more! self) (sc-has-line? self))))
(define (sc-next-line self)
  (unless (sc-has-line? self)
    (jolt-throw (jolt-host-throwable/nil-cause "java.util.NoSuchElementException" "No line found")))
  (let-values (((le se) (sc-line self)))
    (let ((s (substring (sc-buf self) (sc-pos self) le)))
      (sc-set! self 1 se)
      (sc-set! self 7 #f)
      s)))

;; findInLine: P's first match between the position and the end of this line;
;; consumed through the match. #f (nil) when none, the position unchanged.
(define (sc-find-in-line self p)
  (sc-ensure-open self)
  (let ((p (sc-pattern p)))
    (let-values (((le se) (sc-line self)))
      (let* ((b (sc-buf self)) (pos (sc-pos self))
             ;; at a line separator the horizon is 0, and findInLine answers
             ;; null without searching (it would read 0 as no horizon)
             (m (and (fx<? pos le) (irx-search-from (regex-t-irx p) b pos 0 le #f))))
        (if m
            (let ((e (irregex-match-end-index m 0)))
              (sc-set! self 7 (sc-matcher-at p (substring b 0 le) (irregex-match-start-index m 0)))
              (sc-set! self 1 e)
              (irregex-match-substring m 0))
            (begin (sc-set! self 7 #f) jolt-nil))))))

;; skip: P anchored at the position, delimiters included; NoSuchElementException
;; when it does not match there. As the JDK's, more input is read only when the
;; attempt reached the end of the buffer (Matcher.hitEnd): (skip "\r\n|\n")
;; after "5\n" is settled by the "\n" it has, so an interactive stdin loop does
;; not wait for the next line.
(define (sc-skip! self p)
  (sc-ensure-open self)
  (let ((p (sc-pattern p)))
    (let retry ()
      (let* ((b (sc-buf self)) (n (string-length b)) (pos (sc-pos self)))
        (let-values (((m hit-end?) (sc-looking-at p b pos n)))
          (cond
            ((and hit-end? (not (sc-eof? self)) (sc-more! self)) (retry))
            (m
             (sc-set! self 7 (sc-matcher-at p b pos))
             (sc-set! self 1 (irregex-match-end-index m 0))
             self)
            (else (sc-no-token))))))))
;; P anchored at POS of B[.. N), Matcher.lookingAt: (values match-or-#f hit-end?).
;; P is compiled once more with a leading bos, which irregex tries at POS alone,
;; over a chunker that notes the matcher asking for input past N.
(define sc-anchored (make-weak-eq-hashtable))
(define (sc-anchored-irx p)
  (or (hashtable-ref sc-anchored p #f)
      (let* ((entry (regex-parsed-entry (regex-t-source p)))
             (sre (list 'seq 'bos (vector-ref entry 1)))
             (opts (vector-ref entry 2))
             (irx (irx-finish! sre
                               (if (vector-ref entry 3)
                                   (apply irregex sre 'backtrack opts)
                                   (apply irregex sre opts))
                               opts)))
        (hashtable-set! sc-anchored p irx)
        irx)))
(define (sc-looking-at p b pos n)
  (let* ((irx (sc-anchored-irx p))
         (hit #f)
         (cnk (make-irregex-chunker (lambda (c) (set! hit #t) #f)
                                    car cadr caddr
                                    (lambda (c1 s c2 e) (substring (car c1) s e))))
         (src (list b pos n))
         (matches (irregex-new-matches irx)))
    (irregex-match-chunker-set! matches cnk)
    (let ((m (irregex-search/matches irx cnk (cons src pos) src pos matches)))
      (values m hit))))

;; --- construction ------------------------------------------------------------------
(define (sc-class-isa? x name)
  (let ((cls (guard (e (#t #f)) (jolt-class-name x))))
    (and (string? cls) (jch-isa? cls name))))
(define (sc-stream-reader in rest)
  (apply host-new "InputStreamReader" in rest))
;; The Reader a constructor argument reads through, or #f for a String.
(define (sc-source x rest)
  (cond
    ((string? x) #f)
    ((jolt-nil? x) (throw-jvm 'NullPointerException "source"))
    ((sc-class-isa? x "java.lang.Readable") x)
    ((sc-class-isa? x "java.io.Reader") x)
    ((sc-class-isa? x "java.io.InputStream") (sc-stream-reader x rest))
    ((sc-class-isa? x "java.io.File") (sc-stream-reader (host-new "FileInputStream" x) rest))
    ((sc-class-isa? x "java.nio.file.Path")
     (sc-stream-reader (host-new "FileInputStream" (record-method-dispatch x "toFile" jolt-nil)) rest))
    (else (throw-jvm 'IllegalArgumentException
                     (string-append "No matching java.util.Scanner constructor for "
                                    (jolt-str-render-one (jolt-class-label x)))))))
(define (make-scanner x . rest)
  (make-jhost "scanner"
              (vector (if (string? x) (string-copy x) "") 0 (sc-source x rest) (string? x)
                      'ws 10 #f #f)))

(define (sc-set-delim! self d)
  (sc-set! self 4 (cond ((regex-t? d) (if (string=? (regex-t-source d) scanner-default-delimiter) 'ws d))
                        ((equal? d scanner-default-delimiter) 'ws)
                        (else (jolt-re-pattern d))))
  self)

(define (sc-close! self)
  (unless (sc-st self 6)
    (let ((src (sc-st self 2)))
      (sc-set! self 6 #t)
      (sc-set! self 2 #f)
      (when src (record-method-dispatch src "close" jolt-nil))))
  jolt-nil)

;; tokens(): read as the stream is consumed, so (.limit (.tokens sc) 2) over
;; System/in or a socket answers after two tokens instead of reading to EOF.
(define (sc-tokens self)
  (sc-ensure-open self)
  (make-stream 'ref
    (let loop ()
      (jolt-make-lazy-seq
        (lambda ()
          (let ((t (sc-token self)))
            (if t
                (begin (sc-take! self) (jolt-cons t (loop)))
                jolt-nil)))))))

(define (sc-int-methods name type)
  (list (cons (string-append "next" name)
              (sc-radix-method (lambda (self radix) (sc-next-as self (sc-parse-int type radix)))))
        (cons (string-append "hasNext" name)
              (sc-radix-method (lambda (self radix) (sc-has-as? self (sc-parse-int type radix)))))))

(register-host-methods! "scanner"
  (append
   (list
    (cons "hasNext"
          (case-lambda
            ((self) (and (sc-token self) #t))
            ((self p) (let ((t (sc-token self))) (and t (sc-token-matches? (sc-pattern p) t) #t)))))
    (cons "next"
          (case-lambda
            ((self) (sc-take! self))
            ((self p)
             (let ((p (sc-pattern p)))
               (let-values (((s e) (sc-peek-token self)))
                 (unless s (sc-no-token))
                 (let ((t (substring (sc-buf self) s e)))
                   (unless (sc-token-matches? p t) (sc-mismatch jolt-nil))
                   (sc-set! self 7 (sc-matcher-at p (sc-buf self) s))
                   (sc-set! self 1 e)
                   t))))))
    (cons "hasNextLine" (lambda (self) (sc-has-line? self)))
    (cons "nextLine" sc-next-line)
    (cons "nextDouble" (lambda (self) (sc-next-as self sc-parse-double)))
    (cons "hasNextDouble" (lambda (self) (sc-has-as? self sc-parse-double)))
    (cons "nextFloat" (lambda (self) (sc-next-as self sc-parse-float)))
    (cons "hasNextFloat" (lambda (self) (sc-has-as? self sc-parse-float)))
    (cons "nextBigDecimal" (lambda (self) (sc-next-as self sc-parse-bigdec)))
    (cons "hasNextBigDecimal" (lambda (self) (sc-has-as? self sc-parse-bigdec)))
    (cons "nextBigInteger" (sc-radix-method (lambda (self radix) (sc-next-as self (sc-parse-big radix)))))
    (cons "hasNextBigInteger" (sc-radix-method (lambda (self radix) (sc-has-as? self (sc-parse-big radix)))))
    (cons "nextBoolean" (lambda (self) (sc-next-as self sc-parse-bool)))
    (cons "hasNextBoolean" (lambda (self) (sc-has-as? self sc-parse-bool)))
    (cons "findInLine" sc-find-in-line)
    (cons "skip" sc-skip!)
    (cons "match" (lambda (self)
                    (or (sc-st self 7)
                        (throw-jvm 'IllegalStateException "No match result available"))))
    (cons "useDelimiter" sc-set-delim!)
    (cons "delimiter" (lambda (self)
                        (let ((d (sc-delim self)))
                          (if (eq? d 'ws) (jolt-regex scanner-default-delimiter) d))))
    (cons "useRadix" (lambda (self r)
                       (let ((r (jnum->exact r)))
                         (when (or (< r 2) (> r 36))
                           (throw-jvm 'IllegalArgumentException (string-append "radix:" (number->string r))))
                         (sc-set! self 5 r)
                         self)))
    (cons "radix" (lambda (self) (sc-radix self)))
    (cons "reset" (lambda (self) (sc-set! self 4 'ws) (sc-set! self 5 10) self))
    (cons "tokens" sc-tokens)
    (cons "close" sc-close!)
    (cons "ioException" (lambda (self) jolt-nil))
    (cons "remove" (lambda (self) (throw-jvm 'UnsupportedOperationException jolt-nil))))
   (sc-int-methods "Int" "int")
   (sc-int-methods "Long" "long")
   (sc-int-methods "Short" "short")
   (sc-int-methods "Byte" "byte")))

(hashtable-set! jhost-tag->fqn "scanner" "java.util.Scanner")
(jch-register-supers! "java.util.Scanner" '("java.util.Iterator" "java.io.Closeable"))
(register-class-ctor! "Scanner" make-scanner)
(register-class-ctor! "java.util.Scanner" make-scanner)
