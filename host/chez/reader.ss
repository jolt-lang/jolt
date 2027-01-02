;; Chez-side Clojure data reader.
;;
;; The data half of runtime read/eval: a recursive-descent reader that parses
;; ONE Clojure form off a string and produces jolt runtime values. Three host
;; seams hang off it:
;;   read-string       a string -> its first form
;;   rdr-read-off      a stream -> its next form: java.io's readers (java/io.ss), and
;;   the text reader   what *in* is over (jolt-core/clojure/core/50-io.clj)
;; clojure.edn is Clojure over these (stdlib/clojure/edn.clj).
;;
;; Form shapes:
;;   sets     -> {:jolt/type :jolt/set :value [...]}        (a FORM, not a set)
;;   #tag frm -> {:jolt/type :jolt/tagged :tag :#tag :form ...}  (NO data reader)
;;   #"src"   -> {:jolt/type :jolt/tagged :tag :regex :form "src"}
;;   'x  `x  ~x  ~@x  @x  -> (quote x)/(syntax-quote x)/(unquote x)/
;;                            (unquote-splicing x)/(clojure.core/deref x)
;;   ^meta sym -> symbol carrying meta ({:tag "Name"} | {:kw true} | the map)
;; read-string of blank / comment-only input is nil (the documented seed wart),
;; NOT an EOF throw.

;; Reader forms reuse these interned keywords for their tag structure.
(define rdr-kw-jolt-type (keyword "jolt" "type"))
(define rdr-kw-jolt-set  (keyword "jolt" "set"))
(define rdr-kw-jolt-tagged (keyword "jolt" "tagged"))
(define rdr-kw-value (keyword #f "value"))
(define rdr-kw-tag   (keyword #f "tag"))
(define rdr-kw-param-tags (keyword #f "param-tags"))
(define rdr-kw-form  (keyword #f "form"))
(define rdr-kw-bigdec (keyword #f "bigdec"))
(define rdr-kw-inst (keyword #f "#inst"))
(define rdr-kw-uuid (keyword #f "#uuid"))
(define rdr-kw-regex (keyword #f "regex"))
(define rdr-kw-map-ns (keyword #f "map-ns"))
(define rdr-kw-tag-meta (keyword #f "tag-meta"))
(define rdr-kw-tag-meta-settled (keyword #f "tag-meta-settled"))
(define rdr-kw-tag-sym (keyword #f "tag-sym"))

;; A unique sentinel meaning "no form here" (EOF, or a close delimiter that the
;; caller — read-seq — must consume). Never a legal jolt value, so unambiguous.
(define rdr-eof (list 'reader-eof))
(define (rdr-eof? x) (eq? x rdr-eof))

;; What a read of one form answers when it has forms left over, which whatever reads next
;; takes before the text (LispReader's pendingForms). A #?@(...) is its ITEMS alone, OWN #f.
;; A reader macro that took its form from one answers the form it made as OWN and the rest
;; as ITEMS; #_ makes none, rdr-eof. Never a legal jolt value.
(define-record-type rdr-splice-t (fields own items) (nongenerative rdr-splice-v2))

;; The JVM's reader asks Character/isWhitespace, and takes a comma for blank.
(define (rdr-ws? c)
  (or (char=? c #\space) (char=? c #\,)
      (and (not (char<=? #\- c #\~)) (java-whitespace? c))))

;; `'` (apostrophe) is a NON-terminating macro char in Clojure (isTerminatingMacro
;; is false for it), so it's a valid symbol constituent after the first char:
;; inc'/+'/foo' read as single symbols. A LEADING ' still dispatches as quote
;; (handled before token reading begins). Omit it from the terminator set.
;; Asked of every character of a token, so ASCII has a table.
(define rdr-ascii-terminators
  (let ((t (make-vector 128 #f)))
    (do ((n 0 (fx+ n 1))) ((fx=? n 128) t)
      (let ((c (integer->char n)))
        (when (or (rdr-ws? c) (memv c '(#\( #\) #\[ #\] #\{ #\} #\" #\; #\@ #\^ #\` #\~ #\\)))
          (vector-set! t n #t))))))
(define (rdr-terminator? c)
  (let ((n (char->integer c)))
    (if (fx<? n 128) (vector-ref rdr-ascii-terminators n) (rdr-ws? c))))

;; @ ` ~ end a token above because they are reader MACRO characters in source.
;; EDN has no macros for them at all, and Clojure's EdnReader goes further: they
;; are NON-CONSTITUENT, refused wherever a token could hold one rather than
;; quietly ending it. That difference is load-bearing — a token terminator makes
;; "garbage!@" read as `garbage!` with the rest of the input dropped on the
;; floor, where the reference throws (#905). Only the edn seam consults this;
;; source reading keeps the terminator behavior.
(define (rdr-nonconstituent? c)
  (or (char=? c #\@) (char=? c #\`) (char=? c #\~)))

;; The JVM reader's isMacro: every character with a reader macro of its own,
;; which is the terminator set's macros plus ' % and #. A numeric escape in a
;; string stops at one of these (or whitespace, or the end) without an error.
(define (rdr-macro-char? c)
  (and (memv c '(#\" #\; #\' #\@ #\^ #\` #\~ #\( #\) #\[ #\] #\{ #\} #\\ #\% #\#)) #t))

(define (rdr-digit? c) (and (char>=? c #\0) (char<=? c #\9)))
;; Java's Character.isDigit(char): ASCII 0-9 or any BMP Unicode Nd digit.
;; Used where LispReader / EdnReader / StringReader call Character.isDigit
;; (leading digit of a number token, octal string escape start).
(define (rdr-java-digit? c)
  (or (rdr-digit? c)
      (and (fx>=? (char->integer c) 128) (java-digit-value c 10) #t)))
(define (rdr-octal? c) (and (char>=? c #\0) (char<=? c #\7)))

;; JVM RT.list: () is EmptyList, (a) is a 1-element PersistentList, and
;; (a b ...) is Cons cells ending in a 1-element PersistentList (so list? is
;; false on 2+ element reader-macro forms like 'x, @x, #'x, #(), `x).
(define (rdr-rt-list2 a b)
  (make-cseq a (make-cseqn b jolt-nil sk-list jolt-nil 1) sk-cons jolt-nil))
(define (rdr-rt-list3 a b c)
  (make-cseq a (make-cseq b (make-cseqn c jolt-nil sk-list jolt-nil 1) sk-cons jolt-nil) sk-cons jolt-nil))
(define (rdr-rt-list xs)
  (cond ((null? xs) jolt-empty-list)
        ((null? (cdr xs)) (make-cseqn (car xs) jolt-nil sk-list jolt-nil 1))
        (else (make-cseq (car xs) (rdr-rt-list (cdr xs)) sk-cons jolt-nil))))
(define (rdr-all-digits? s from to)
  (and (> to from)
       (let loop ((i from))
         (cond ((>= i to) #t)
               ((rdr-digit? (string-ref s i)) (loop (+ i 1)))
               (else #f)))))
;; every char of s in [from,to) is an octal digit (and the span is non-empty).
(define (rdr-all-octal? s from to)
  (and (fx<? from to)
       (let loop ((i from)) (cond ((fx=? i to) #t) ((rdr-octal? (string-ref s i)) (loop (fx+ i 1))) (else #f)))))

;; Advance past whitespace, commas, and ;-to-end-of-line comments.
;; What the read under way is of: #f for source text, #t for data, or, for data off a
;; stream and for clojure.edn, an origin (rdr-make-origin), which carries whatever else
;; such a read needs: a read loop pays for the binding per form, so one has to do, and
;; that one is a cell.
;; A value per thread, this and the two below: with one value shared by every
;; thread an edn read on one put every other thread's reader into edn mode for
;; its duration, and a #$ interpolation dropped the positions off the lists
;; another thread was loading just then.
(define rdr-data-read (sa-make-fresh-cell #f))
;; EDN strict mode (clojure.edn): auto-resolved keywords are invalid. What is here is how
;; a tagged element is made, a procedure of its tag's symbol and the element.
(define (rdr-edn-mode) (let ((o (rdr-data-read))) (and (vector? o) (vector-ref o 13))))
;; Scan mode: reading source BEFORE any namespace is loaded (the build's
;; require scanner). An auto keyword whose alias isn't registered yet can't
;; resolve — in scan mode keep the alias text as the keyword's ns instead of
;; erroring; the scanner only extracts require clauses and discards every
;; other form, so the placeholder value is never observed.
(define rdr-scan-mode (sa-make-fresh-parameter #f))
;; Suppress the :line/:column/:file metadata a list form carries. Set while
;; reading a form out of a string that is NOT the source being read — the
;; ~(…) inside a #$ interpolation, whose offsets are into the string literal.
;; Attaching them would report line 1 of the real file for a throw inside the
;; interpolated form, and would thrash rdr-line-col-at's per-string cursor back
;; and forth between the two strings. With no position of its own the form
;; inherits the enclosing form's, which is the right answer.
(define rdr-suppress-pos (sa-make-fresh-parameter #f))

(define (rdr-skip-ws s i end)
  (let loop ((i i))
    (cond
      ((>= i end) i)
      ((rdr-ws? (string-ref s i)) (loop (+ i 1)))
      ((char=? (string-ref s i) #\;)
       (let eol ((j (+ i 1)))
         (if (or (>= j end) (char=? (string-ref s j) #\newline)
                 (char=? (string-ref s j) #\return))
             (loop j)
             (eol (+ j 1)))))
      (else i))))

;; --- numbers ----------------------------------------------------------------
;; A token is a number iff it (after an optional sign) starts with a digit and
;; parses. Ratios and big-N/M decimals use all-double rendering
;; for division; ints/bignums stay exact (Chez's tower IS Clojure's).
(define (rdr-string-index-char str c)
  (let ((n (string-length str)))
    (let loop ((i 0))
      (cond ((>= i n) #f)
            ((char=? (string-ref str i) c) i)
            (else (loop (+ i 1)))))))

;; Numeric tower (JVM parity): integer literals read as exact integers (= Long/
;; BigInt, arbitrary precision), a/b ratios as exact rationals (= Ratio), and
;; decimal/exponent literals as flonums (= double).
;; --- digit separators: 1_000_000 (issue #389) --------------------------------
;; A jolt superset: the JVM reader raises "Invalid number" on every token below,
;; so nothing that reads today changes meaning. Only a token that ALREADY starts
;; like a number is affected — a leading underscore is still an ordinary symbol
;; (_1 reads as the symbol _1 here exactly as on the JVM), because that decision
;; is made before this runs.
;;
;; The rule is Java's, which is the one someone writing 1_000_000 expects: an
;; underscore must sit BETWEEN TWO DIGITS of the literal. Never at either end,
;; never against the sign, the 0x / NrDDD radix marker, the decimal point, the
;; exponent marker, the ratio slash, or the N/M suffix. Being looser would be
;; easier — strip every underscore and let the parse decide — but that accepts
;; 0x_FF, 1e_5 and 2r_10, which reads as a second, stranger divergence to
;; explain. One rule, matching the language jolt models, is cheaper to document
;; than three special cases.
;;
;; "Digit" is per literal kind, so the marker characters are located FIRST and
;; excluded by position rather than by character class: r IS a digit in base 36
;; (36rR_Z is legal) and e IS a hex digit (0x1e_5 is legal), so a rule phrased
;; over characters alone gets both wrong.
(define (rdr-digit-sep-marker-positions body blen)
  ;; Positions in BODY that are structural markers, not digits: the x of a 0x
  ;; prefix, the r of a radix literal, and a trailing N/M suffix. The decimal
  ;; point, exponent marker, sign and slash are handled by the alphanumeric
  ;; test itself — none of them is alphanumeric except e/E, which is only a
  ;; marker when the token has no hex or radix prefix.
  ;; The x is found past any underscores after the 0, so 0_x52 puts its
  ;; underscore against the marker and is refused like 0x_52.
  (let* ((hex? (and (>= blen 2) (char=? (string-ref body 0) #\0)
                    (let skip ((k 1))
                      (cond ((>= k blen) #f)
                            ((char=? (string-ref body k) #\_) (skip (+ k 1)))
                            ((let ((c (string-ref body k))) (or (char=? c #\x) (char=? c #\X))) k)
                            (else #f)))))
         (ri (and (not hex?)
                  (let loop ((i 0))
                    (cond ((>= i blen) #f)
                          ((let ((c (string-ref body i)))
                             (or (char=? c #\r) (char=? c #\R)))
                           i)
                          (else (loop (+ i 1)))))))
         (acc '()))
    (when hex? (set! acc (cons hex? acc)))
    (when (and ri (> ri 0)) (set! acc (cons ri acc)))
    ;; A trailing N (bigint) or M (bigdecimal) is a suffix, not a digit.
    (when (> blen 0)
      (let ((c (string-ref body (- blen 1))))
        (when (or (char=? c #\N) (char=? c #\M))
          (set! acc (cons (- blen 1) acc)))))
    ;; e/E is the exponent marker only in a plain decimal literal; in hex and in
    ;; base>14 radix literals it is a digit.
    (when (and (not hex?) (not ri))
      (let loop ((i 0))
        (when (< i blen)
          (let ((c (string-ref body i)))
            (when (or (char=? c #\e) (char=? c #\E)) (set! acc (cons i acc))))
          (loop (+ i 1)))))
    acc))

(define (rdr-digit-sep-alnum? c)
  (or (and (char>=? c #\0) (char<=? c #\9))
      (and (char>=? c #\a) (char<=? c #\z))
      (and (char>=? c #\A) (char<=? c #\Z))))

;; TOK with its underscores removed, or #f when any of them is misplaced. #f
;; reaches the caller's "starts like a number but does not parse" arm, which
;; raises NumberFormatException naming the original token — the same answer the
;; JVM gives, which is what a misplaced separator deserves.
(define (rdr-strip-digit-separators tok)
  (let* ((len (string-length tok))
         (c0 (string-ref tok 0))
         (start (if (or (char=? c0 #\+) (char=? c0 #\-)) 1 0))
         (body (substring tok start len))
         (blen (string-length body))
         (markers (rdr-digit-sep-marker-positions body blen)))
    (let loop ((i 0) (acc '()))
      (cond
        ((>= i blen)
         (string-append (substring tok 0 start)
                        (list->string (reverse acc))))
        ((char=? (string-ref body i) #\_)
         ;; The RUN of underscores starting here must be between two digits —
         ;; 5_______2 is legal, the same as 5_2 (JLS 3.10.1). So look past the
         ;; rest of the run for the right-hand neighbour rather than requiring
         ;; the very next character to be a digit.
         (let scan ((j i))
           (cond
             ((and (< j blen) (char=? (string-ref body j) #\_)) (scan (+ j 1)))
             (else
              ;; Both neighbours must exist, be alphanumeric, and not be one of
              ;; this literal's structural markers.
              (and (> i 0) (< j blen)
                   (rdr-digit-sep-alnum? (string-ref body (- i 1)))
                   (rdr-digit-sep-alnum? (string-ref body j))
                   (not (memv (- i 1) markers))
                   (not (memv j markers))
                   (loop j acc))))))
        (else (loop (+ i 1) (cons (string-ref body i) acc)))))))

(define (rdr-has-digit-separator? tok)
  (let ((n (string-length tok)))
    (let loop ((i 0))
      (cond ((>= i n) #f)
            ((char=? (string-ref tok i) #\_) #t)
            (else (loop (+ i 1)))))))

;; NOT in EDN. edn is an interchange format with a published grammar, and its
;; integers are [+-]?(0|[1-9][0-9]*)N? — no separators. jolt's PRINTER never
;; emits one (numbers print canonically), so jolt-written edn stays portable
;; either way; what accepting them would add is the other direction, a
;; hand-written deps.edn or config that reads here and fails in tools.deps or
;; any other edn reader. That is the trap edn strict mode already exists to
;; prevent — it is why #(), #= and auto-resolved keywords are refused too — so
;; a separator is refused with it, and the divergence stays confined to source
;; jolt reads for itself.
;; The separator retry, for a token that ALREADY failed to parse and already
;; looks like a number. It is deliberately NOT part of rdr-try-number: that runs
;; on every token in every source file, and a symbol fails the ordinary parse
;; too, so hanging the retry off failure alone made every symbol in the file pay
;; a parameter read and a scan of its own name to discover it is not a number.
;; Measured on a 2593-line file: 7.06 ms/read became 7.22.
;;
;; rdr-token->value already knows which failures are numeric-looking, so the
;; retry sits in that arm — on the path whose only other outcome is raising
;; "Invalid number". Nothing that reads today reaches it.
(define (rdr-try-separated-number tok)
  (and (not (rdr-edn-mode))
       (rdr-has-digit-separator? tok)
       (let ((stripped (rdr-strip-digit-separators tok)))
         (and stripped (rdr-try-number-raw stripped)))))

(define (rdr-try-number tok)
  (rdr-try-number-raw tok))

(define (rdr-try-number-raw tok)
  (let ((len (string-length tok)))
    (and (> len 0)
         (let* ((c0 (string-ref tok 0))
                (signed (or (char=? c0 #\+) (char=? c0 #\-)))
                (start (if signed 1 0)))
           (and (> len start)
                (rdr-digit? (string-ref tok start))
                (rdr-number-body tok start signed c0))))))

;; parse DDD in base `radix` (2..36); #f on a bad digit. Scheme string->number only
;; does radix 2/8/10/16, so Clojure's NrDDD (e.g. 36rZ) needs a manual parse.
(define (rdr-parse-radix digits radix)
  (let ((len (string-length digits)))
    (and (> len 0)
         (let loop ((i 0) (acc 0))
           (if (>= i len)
               acc
               (let* ((c (char-downcase (string-ref digits i)))
                      (d (cond ((and (char>=? c #\0) (char<=? c #\9)) (- (char->integer c) 48))
                               ((and (char>=? c #\a) (char<=? c #\z)) (+ 10 (- (char->integer c) 97)))
                               (else #f))))
                 (and d (< d radix) (loop (+ i 1) (+ (* acc radix) d)))))))))

;; Are the first N characters of BODY, which starts with a digit, digits with an optional
;; fraction and exponent, as in the JVM's floatPat? string->number takes more: Scheme's
;; other exponent markers (1d2), a mantissa width (1|2), a complex number (1+0i).
(define (rdr-float-text? body n)
  (define (digits k) (if (and (fx<? k n) (rdr-digit? (string-ref body k))) (digits (fx+ k 1)) k))
  (define (at? k c1 c2)
    (and (fx<? k n) (let ((c (string-ref body k))) (or (char=? c c1) (char=? c c2)))))
  (let* ((k (digits 0))
         (k (if (at? k #\. #\.) (digits (fx+ k 1)) k)))
    (or (fx=? k n)
        (and (at? k #\e #\E)
             (let* ((from (if (at? (fx+ k 1) #\+ #\-) (fx+ k 2) (fx+ k 1)))
                    (end (digits from)))
               (and (fx>? end from) (fx=? end n)))))))
;; What a ratio over 0 parses to: rdr-token->value, which has the token's place,
;; raises it.
(define rdr-zero-denominator (list 'zero-denominator))
(define (rdr-number-body tok start signed sign-ch)
  (let* ((sign (if (and signed (char=? sign-ch #\-)) -1 1))
         (len (string-length tok))
         (body (substring tok start len))
         (blen (string-length body))
         (slash (rdr-string-index-char body #\/)))
    (cond
      ;; ratio a/b -> exact rational (= JVM Ratio); reduces to an exact integer
      ;; when d divides n. Both parts must be plain digit runs (1/-1 is an
      ;; invalid token); a zero denominator is the JVM's divide error.
      (slash
       (let ((ns (substring body 0 slash))
             (ds (substring body (+ slash 1) blen)))
         (and (rdr-all-digits? ns 0 (string-length ns))
              (rdr-all-digits? ds 0 (string-length ds))
              (let ((n (string->number ns)) (d (string->number ds)))
                (if (= d 0) rdr-zero-denominator (* sign (/ n d)))))))
       ;; hex 0x..
       ((and (>= blen 2) (char=? (string-ref body 0) #\0)
             (or (char=? (string-ref body 1) #\x) (char=? (string-ref body 1) #\X)))
        (let* ((raw (substring body 2 blen))
               (raw-len (string-length raw))
               (has-bigint (and (> raw-len 0) (char=? (string-ref raw (- raw-len 1)) #\N)))
               (digits (if has-bigint (substring raw 0 (- raw-len 1)) raw))
               ;; hex digits and nothing else: Chez's string->number would
               ;; take 1F. as a double and a sign or slash as well (0x1F. is
               ;; an invalid number on the JVM)
               (h (and (fx>? (string-length digits) 0)
                       (let loop ((k 0))
                         (or (fx=? k (string-length digits))
                             (and (rdr-hexdigit (string-ref digits k)) (loop (fx+ k 1)))))
                       (string->number digits 16))))
          (and h (* sign h))))
      ;; radix NrDDD (Clojure 2r1010 / 16rFF / 36rZ): N in decimal, DDD in base N
       ((let ((ri (or (rdr-string-index-char body #\r) (rdr-string-index-char body #\R))))
          (and ri (> ri 0) (< (+ ri 1) blen) ri))
        => (lambda (ri)
             (let* ((raw (substring body (+ ri 1) blen))
                    (raw-len (string-length raw))
                    ;; the base is [1-9][0-9]? as in the JVM's intPat, so 010r10
                    ;; and 1e1r1 are invalid numbers, not base 8 and 10.0
                    (radix (and (<= ri 2)
                                (not (char=? (string-ref body 0) #\0))
                                (rdr-all-digits? body 0 ri)
                                (string->number (substring body 0 ri))))
                    ;; A trailing N is jolt's no-op bigint suffix (2r1010N, a
                    ;; superset: the JVM raises) only where N is not a digit. From
                    ;; base 24 up it is digit 23, and the JVM reads 36rN as 23 and
                    ;; 36r1N as 59, so it stays part of the number there.
                    (has-bigint (and (> raw-len 0) (char=? (string-ref raw (- raw-len 1)) #\N)
                                     (integer? radix) (< radix 24)))
                    (digits (if has-bigint (substring raw 0 (- raw-len 1)) raw)))
               (and radix (integer? radix) (>= radix 2) (<= radix 36)
                    (let ((v (rdr-parse-radix digits radix)))
                      (and v (* sign v)))))))
      ;; octal 0NNN, optionally with a bigint N suffix: a leading 0 followed by
      ;; octal digits (Clojure reads 042 as 34 and 0177N as octal 127, not the
      ;; decimal that the N-suffix branch below would otherwise produce). "0"
      ;; alone, 0x.., 0r.. and a float "0.5" are handled elsewhere or fall through.
      ((and (>= blen 2) (char=? (string-ref body 0) #\0)
            (let ((end (if (char=? (string-ref body (- blen 1)) #\N) (- blen 1) blen)))
              (and (> end 1) (rdr-all-octal? body 1 end) end)))
       => (lambda (end)
            (let ((o (rdr-parse-radix (substring body 1 end) 8))) (and o (* sign o)))))
      ;; a leading zero on a plain multi-digit integer is invalid (the octal
      ;; branch above accepted real octals; 08/09 match the JVM's trailing
      ;; "invalid number" alternative)
      ;; 08N as well: intPat's 0[0-9]+ alternative takes the N suffix too
      ((and (>= blen 2) (char=? (string-ref body 0) #\0)
            (rdr-all-digits? body 1 (if (char=? (string-ref body (- blen 1)) #\N) (- blen 1) blen)))
       #f)
      ;; bigint suffix N — must be an exact integer (reject floats like 1e2N)
      ((and (> blen 1) (char=? (string-ref body (- blen 1)) #\N))
       (and (rdr-all-digits? body 0 (- blen 1))
            (* sign (string->number (substring body 0 (- blen 1))))))
      ;; bigdecimal suffix M -> a :bigdec form carrying the numeric text; the back
      ;; end lowers it to a runtime jbigdec.
      ((and (> blen 1) (char=? (string-ref body (- blen 1)) #\M))
       (and (rdr-float-text? body (- blen 1))
            (rdr-make-tagged (keyword #f "bigdec") (substring tok 0 (- len 1)))))
      ;; keep exactness: "42" -> exact int, "3.14"/"1e3" -> flonum; tok carries its own sign
      (else (and (rdr-float-text? body blen) (string->number tok))))))

;; --- string / char literals -------------------------------------------------
(define (rdr-hex->int s i n)            ; n hex digits at i -> (values int j)
  (let loop ((k 0) (acc 0) (j i))
    (if (= k n)
        (values acc j)
        (let ((d (and (< j (string-length s)) (java-digit-value (string-ref s j) 16))))
          ;; a non-hex digit or a run shorter than n is a reader error with the
          ;; source position (ex-info), not a raw Chez "bad hex digit" condition.
          (if d
              (loop (+ k 1) (+ (* acc 16) d) (+ j 1))
              (rdr-error-at s (if (< j (string-length s)) j i) (+ j 1) #f
                            "Invalid unicode escape (expected hex digits)"))))))

(define (rdr-hexdigit c)                 ; hex digit value, or #f if not a hex char
  (cond ((and (char>=? c #\0) (char<=? c #\9)) (- (char->integer c) 48))
        ((and (char>=? c #\a) (char<=? c #\f)) (+ 10 (- (char->integer c) 97)))
        ((and (char>=? c #\A) (char<=? c #\F)) (+ 10 (- (char->integer c) 65)))
        (else #f)))

;; The character at I inside a literal, and the index past it. Code, and a read
;; that counts lines, come through a LineNumberingPushbackReader on the JVM, which
;; hands the reader a \r or \r\n as one \n; any other data read has the \r itself.
(define (rdr-literal-char s i end)
  (let ((c (string-ref s i)))
    (if (and (char=? c #\return) (or (not (rdr-data-read)) (rdr-numbering)))
        (values #\newline
                (if (and (< (+ i 1) end) (char=? (string-ref s (+ i 1)) #\newline)) (+ i 2) (+ i 1)))
        (values c (+ i 1)))))

;; opening quote already consumed; read to the closing quote, processing escapes.
(define (rdr-read-string-lit s i end)
  (let loop ((i i) (acc '()))
    (when (>= i end) (rdr-eof-error s i "EOF while reading string"))
    (let ((c (string-ref s i)))
      (cond
        ((char=? c #\") (values (list->string (reverse acc)) (+ i 1)))
        ((char=? c #\\)
         (when (>= (+ i 1) end) (rdr-eof-error s i "EOF while reading string"))
         (let ((e (string-ref s (+ i 1))))
           (case e
             ((#\n) (loop (+ i 2) (cons #\newline acc)))
             ((#\t) (loop (+ i 2) (cons #\tab acc)))
             ((#\r) (loop (+ i 2) (cons #\return acc)))
             ((#\\) (loop (+ i 2) (cons #\\ acc)))
             ((#\") (loop (+ i 2) (cons #\" acc)))
             ((#\b) (loop (+ i 2) (cons #\backspace acc)))
             ((#\f) (loop (+ i 2) (cons #\page acc)))
             ((#\u)
               ;; the first character after \u has to be a hex digit (Character.digit);
               ;; at the end of input the JVM reads -1 and names it as the char U+FFFF
               (let ((c1 (if (< (+ i 2) end) (string-ref s (+ i 2)) (integer->char #xFFFF))))
                 (unless (java-digit-value c1 16)
                   (rdr-error-at s i (+ i 3) #f (string-append "Invalid unicode escape: \\u" (string c1)))))
               (let-values (((cp j) (rdr-string-escape-digits s i (+ i 2) end 16 4 #t)))
                 ;; A \u escape is a UTF-16 code unit. jolt chars are Unicode scalars,
                 ;; so combine a high+low surrogate pair into the one scalar char.
                 ;; Lone surrogates have no scalar — throw Invalid character constant
                 ;; (JVM-visible divergence, bead jolt-445k.34).
                 (cond
                    ((and (fx>=? cp #xD800) (fx<=? cp #xDBFF)
                          (fx<? (fx+ j 5) end)
                          (char=? (string-ref s j) #\\) (char=? (string-ref s (fx+ j 1)) #\u))
                    (let-values (((lo k) (rdr-hex->int s (+ j 2) 4)))
                      (if (and (fx>=? lo #xDC00) (fx<=? lo #xDFFF))
                          (loop k (cons (integer->char
                                         (fx+ #x10000 (fx* (fx- cp #xD800) 1024) (fx- lo #xDC00))) acc))
                          (rdr-error-at s i k #f "Invalid character constant: \\u escape not followed by low surrogate"))))
                   ((and (fx>=? cp #xD800) (fx<=? cp #xDFFF))
                    (rdr-error-at s i j #f "Invalid character constant: lone surrogate \\u escape"))
                   (else (loop j (cons (integer->char cp) acc))))))
             ;; octal escape \ooo: 1-3 digits (Clojure's \0..\377), so \000 is one
             ;; null char, not \0 + literal "00". Any Character.isDigit char starts one, as
             ;; on the JVM, which then rejects the digits that are not octal.
             (else
              (unless (rdr-java-digit? e)
                (rdr-error-at s i (+ i 2) #f (string-append "Unsupported escape character: \\" (string e))))
              (let-values (((val j) (rdr-string-escape-digits s i (+ i 1) end 8 3 #f)))
                (when (> val 255)
                  (rdr-error-at s i j #f "Octal escape sequence must be in range [0, 377]."))
                (loop j (cons (integer->char val) acc)))))))
        ((char=? c #\return)
         (let-values (((c j) (rdr-literal-char s i end))) (loop j (cons c acc))))
        (else (loop (+ i 1) (cons c acc)))))))

;; LispReader.readUnicodeChar over a stream: up to N digits in BASE from index K
;; (the escape's backslash is at I). A run ends early at the end of input,
;; whitespace or a macro character — an error only when EXACT (a \u escape takes
;; all four) — and any other non-digit is an invalid digit. -> (values code j).
(define (rdr-string-escape-digits s i k end base n exact?)
  (let loop ((j k) (cnt 0) (acc 0))
    (let ((c (and (< j end) (< cnt n) (string-ref s j))))
      (cond
        ((or (not c) (rdr-ws? c) (and (> cnt 0) (rdr-macro-char? c)))
         (when (and exact? (< cnt n))
           (rdr-stop-at! s j #t)
           (rdr-raise s i "java.lang.IllegalArgumentException"
                            (keyword "read" "invalid-unicode")
                            (string-append "Invalid character length: " (number->string cnt)
                                           ", should be: " (number->string n))))
         (values acc j))
        (else
         (let ((d (java-digit-value c base)))
           (unless d
             (rdr-stop-at! s (+ j 1) #f)
             (rdr-raise s i "java.lang.IllegalArgumentException"
                              (keyword "read" "invalid-unicode")
                              (string-append "Invalid digit: " (string c))))
           (loop (+ j 1) (+ cnt 1) (+ (* acc base) d))))))))

;; backslash already consumed; read a Clojure character literal.
(define (rdr-read-char s i end start)
  (when (>= i end) (rdr-eof-error s i "EOF while reading character"))
  ;; CharacterReader reads a whole token after the backslash: its first
  ;; character whatever it is, then up to whitespace or a terminating macro. A
  ;; one-character token is that character and a longer one must be a name, so
  ;; \12 and \a-b are refused whole rather than read as \1 2 and \a -b.
  (let-values (((c0 past) (rdr-literal-char s i end)))
    (let loop ((j past))
      (if (and (< j end) (not (rdr-terminator? (string-ref s j))))
          (loop (+ j 1))
          (begin
            ;; The character name is a token too, so in edn it may not run
            ;; into an @ ` or ~ — \a@ is a constituent error there, not the
            ;; character \a with the rest of the input dropped. (A literal
            ;; \@ is still fine: the reference checks the name's FIRST
            ;; character only when a form starts there, never after \.)
            (when (and (< j end) (rdr-nonconstituent? (string-ref s j)) (rdr-edn-mode))
              (rdr-error-class s j "java.lang.RuntimeException"
                               (keyword "read" "invalid-constituent")
                               (string-append "Invalid constituent character: "
                                              (string (string-ref s j)))))
            (if (= j past)
                (values c0 j)
                (values (rdr-named-char (string-append (string c0) (substring s past j)) s start j)
                        j)))))))

;; The digits of a \u / \o character name after its letter, in BASE; a
;; non-digit is the JVM's IllegalArgumentException, named by that character.
(define (rdr-char-token-digits name s start j base)
  (let loop ((k 1) (acc 0))
    (if (= k (string-length name))
        acc
        (let* ((c (string-ref name k)) (d (java-digit-value c base)))
          (unless d
            (rdr-char-name-error s start j "java.lang.IllegalArgumentException"
                             (keyword "read" "invalid-unicode")
                             (string-append "Invalid digit: " (string c))))
          (loop (+ k 1) (+ (* acc base) d))))))

;; START is the backslash's own index, threaded from the dispatch so every
;; raise below names the literal that was written, and J the end of its name. A character name is parsed out
;; of the source and then judged, so without it these are the reader's only errors
;; that know what is wrong and not where.
(define (rdr-named-char name s start j)
  (cond
    ((string=? name "newline") #\newline)
    ((string=? name "space") #\space)
    ((string=? name "tab") #\tab)
    ((string=? name "return") #\return)
    ((string=? name "backspace") #\backspace)
    ((string=? name "formfeed") #\page)
    ;; LispReader.CharacterReader: the length is judged before the digits, and
    ;; a surrogate is refused by the code it names, in lowercase hex.
    ((char=? (string-ref name 0) #\u)
     (unless (= (string-length name) 5)
       (rdr-char-name-error s start j "java.lang.IllegalArgumentException"
                        (keyword "read" "invalid-unicode")
                        (string-append "Invalid unicode character: \\" name)))
     (let ((cp (rdr-char-token-digits name s start j 16)))
       (when (and (>= cp #xD800) (<= cp #xDFFF))
         (rdr-char-name-error s start j "java.lang.RuntimeException" (keyword "read" "invalid-unicode")
                         (string-append "Invalid character constant: \\u" (string-downcase (number->string cp 16)))))
       (integer->char cp)))
    ((char=? (string-ref name 0) #\o)
     (let ((len (- (string-length name) 1)))
       (when (> len 3)
         (rdr-char-name-error s start j "java.lang.RuntimeException" (keyword "read" "invalid-character")
                         (string-append "Invalid octal escape sequence length: "
                                        (number->string len))))
       (let ((v (rdr-char-token-digits name s start j 8)))
         (when (> v 255)
           (rdr-char-name-error s start j "java.lang.RuntimeException" (keyword "read" "invalid-character")
                           "Octal escape sequence must be in range [0, 377]."))
         (integer->char v))))
    (else (rdr-char-name-error s start j "java.lang.RuntimeException" (keyword "read" "invalid-character")
                          (string-append "Unsupported character: \\" name)))))
;; judged with the whole name read
(define (rdr-char-name-error s start j class kind msg)
  (rdr-stop-at! s j #t)
  (rdr-raise s start class kind msg))

;; --- token (symbol / keyword / number / nil|true|false) ---------------------
;; Two entry points, differing only in EDN mode. rdr-read-token-lead is the main
;; form dispatch's, the one call site where the JVM would have chosen readNumber
;; — on a digit, or a sign directly in front of one. readNumber has no
;; non-constituent check (it stops at whitespace or a macro char and nothing
;; else), so an `@` there lands INSIDE the token and the failure is worded
;; "Invalid number: 1@". Every other caller — keyword, #tag, ##, #:ns — reads a
;; plain token, where the same `@` is a constituent error.
(define (rdr-read-token s i end) (rdr-read-token* s i end #f))
(define (rdr-read-token-lead s i end) (rdr-read-token* s i end #t))

(define (rdr-read-token* s i end numeric?)
  (if (and numeric? (rdr-number-lead? s i end))
      (rdr-read-number-token s i end)
      (rdr-read-token-run s i end numeric?)))

;; readNumber's own loop: a number ends at whitespace or at any macro character,
;; where a symbol ends only at a terminating one. LispReader's macros add % # and
;; ', so 1# reads as 1 and then a dispatch, and [1%] as [1 %]. EdnReader's table
;; has # and neither of the others.
(define (rdr-number-stop? c)
  (or (char=? c #\#)
      (and (or (char=? c #\%) (char=? c #\')) (not (rdr-edn-mode)))))
(define (rdr-read-number-token s i end)
  (let loop ((j i))
    (if (and (< j end)
             (let ((c (string-ref s j)))
               (not (or (rdr-terminator? c) (rdr-number-stop? c)))))
        (loop (+ j 1))
        (if (and (< j end) (rdr-nonconstituent? (string-ref s j)) (rdr-edn-mode))
            (rdr-token-nonconstituent s i j end #t)
            (values (substring s i j) j)))))

(define (rdr-read-token-run s i end numeric?)
  (let loop ((j i))
    (if (and (< j end) (not (rdr-terminator? (string-ref s j))))
        (loop (+ j 1))
        ;; The character class is checked before the parameter: source reading
        ;; pays three char compares on the token's last character and nothing
        ;; else, and a token ends at whitespace or a close delimiter almost
        ;; always.
        (if (and (< j end) (rdr-nonconstituent? (string-ref s j)) (rdr-edn-mode))
            (rdr-token-nonconstituent s i j end numeric?)
            (values (substring s i j) j)))))

;; The edn arm: the scan stopped on @ ` or ~. J is that character's index, I the
;; token's start.
(define (rdr-token-nonconstituent s i j end numeric?)
  (if (and numeric? (rdr-number-lead? s i end))
      ;; readNumber's loop, which the non-constituent never interrupts: take it
      ;; into the token and let rdr-token->value report the whole run as an
      ;; invalid number.
      (let loop ((k j))
        (if (and (< k end)
                 (let ((c (string-ref s k)))
                   (or (rdr-nonconstituent? c)
                       (not (or (rdr-terminator? c) (rdr-number-stop? c))))))
            (loop (+ k 1))
            (values (substring s i k) k)))
      (rdr-error-class s j "java.lang.RuntimeException"
                       (keyword "read" "invalid-constituent")
                       (string-append "Invalid constituent character: "
                                      (string (string-ref s j))))))

;; The JVM's number dispatch: a Character.isDigit char, or a sign with one behind it.
(define (rdr-number-lead? s i end)
  (and (< i end)
       (let ((c (string-ref s i)))
         (or (rdr-java-digit? c)
             (and (or (char=? c #\+) (char=? c #\-))
                  (< (+ i 1) end)
                  (rdr-java-digit? (string-ref s (+ i 1))))))))

;; split a "ns/name" token on the FIRST slash (a lone "/" is name "/")
(define (rdr-sym-parts tok)
  (let ((slash (rdr-string-index-char tok #\/)))
    (if (or (not slash) (= (string-length tok) 1) (= slash 0))
        (values #f tok)
        (values (substring tok 0 slash) (substring tok (+ slash 1) (string-length tok))))))

(define (rdr-numeric-lead? tok)
  (let ((len (string-length tok)))
    (and (> len 0)
         (let ((c0 (string-ref tok 0)))
           (or (rdr-java-digit? c0)
               (and (or (char=? c0 #\+) (char=? c0 #\-)) (> len 1)
                    (rdr-java-digit? (string-ref tok 1))))))))
;; I is the token's own start. A token is scanned whole and then judged, so the
;; judgement happens with the source still in hand — which is why these take it
;; rather than escaping bare for something further out to label.
(define (rdr-invalid-token s i tok)
  (rdr-error-class s i "java.lang.RuntimeException"
                   (keyword "read" "invalid-token")
                   (string-append "Invalid token: " tok)))
;; LispReader's and EdnReader's matchSymbol refuse three colon shapes in a
;; token T (a keyword's T keeps its leading colon(s)): a name ending in ':'
;; (:abc:, abc:), a '::' anywhere past the first character (:a::b, a::b), and a
;; namespace ending in ':', where the namespace is everything before the LAST
;; '/' -- the JVM's pattern is greedy there, so a:/b/c reads and a/b:/c does
;; not -- or before the '/' that is the name in ns//. A colon inside a name is
;; fine (:a:b, a/:b).
(define (rdr-colon-invalid? t)
  (let ((len (string-length t)))
    (and (> len 1)
         (or (char=? (string-ref t (- len 1)) #\:)
             (let loop ((k 1))
               (and (< (+ k 1) len)
                    (or (and (char=? (string-ref t k) #\:) (char=? (string-ref t (+ k 1)) #\:))
                        (loop (+ k 1)))))
             (let last ((k (- len 1)))
               (cond ((<= k 0) #f)
                     ((not (char=? (string-ref t k) #\/)) (last (- k 1)))
                     ;; ns//: the namespace ends at the slash before the name
                     ((= k (- len 1))
                      (and (>= k 2) (char=? (string-ref t (- k 1)) #\/)
                           (char=? (string-ref t (- k 2)) #\:)))
                     (else (char=? (string-ref t (- k 1)) #\:))))))))
;; symbolPat's name part is [\D&&[^/]][^/]*, so with a namespace in front a
;; keyword's name after the last slash may not start with a digit: :a/1 is an
;; invalid token, and :ns// keeps its name "/" and passes. A symbol is spared
;; by 1.12's array class syntax, which reads String/1 and a/1 alike.
(define (rdr-digit-name? t)
  (let loop ((k (- (string-length t) 1)))
    (cond ((< k 1) #f)
          ((char=? (string-ref t k) #\/)
           (and (< (+ k 1) (string-length t)) (rdr-digit? (string-ref t (+ k 1)))))
          (else (loop (- k 1))))))
(define (rdr-token->value tok s i)
  (let ((n (rdr-try-number tok)))
    (cond
      ((eq? n rdr-zero-denominator)
       (rdr-stop-past! s i)
       (rdr-literal-at s i (keyword "read" "invalid-number")
                       (lambda () (throw-jvm 'ArithmeticException "Divide by zero"))))
      (n n)
      ;; a token that starts like a number but doesn't parse as one is an
      ;; invalid number (1a, 08, 0x2g, 2r2), never a symbol — like the JVM.
      ;; Except that a digit separator (1_000_000) lands here too, so the
      ;; retry goes in front of the raise: this is the only arm it can help,
      ;; and putting it anywhere earlier taxes tokens that can never benefit.
      ((rdr-numeric-lead? tok)
       (or (rdr-try-separated-number tok)
           (rdr-error-class s i "java.lang.NumberFormatException"
                            (keyword "read" "invalid-number")
                            (string-append "Invalid number: " tok))))
      ((string=? tok "nil") jolt-nil)
      ((string=? tok "true") #t)
      ((string=? tok "false") #f)
      (else
       (let ((len (string-length tok)))
         ;; Array-class symbol (Clojure 1.12): LispReader's matchSymbol falls
         ;; through from symbolPat to arraySymbolPat, ([\D&&[^/:]].*)/([1-9]),
         ;; whenever the last '/' is followed by one ASCII digit 1-9. It splits
         ;; at that LAST '/' and bypasses symbolPat's colon checks, so a/b/3 ->
         ;; ["a/b" "3"], x//3 -> ["x/" "3"], and a/::b/3 -> ["a/::b" "3"].
         (cond
           ((rdr-array-name? tok)
            (when (and (char=? (string-ref tok 0) #\%) (rdr-anon-discards))
              (rdr-error-class s i "java.lang.IllegalStateException" (keyword "read" "invalid-syntax")
                               "arg literal must be %, %& or %integer"))
            (jolt-symbol/cut (substring tok 0 (fx- len 2)) (substring tok (fx- len 1) len)))
           (else
            ;; a lone "/" is the division symbol, and "ns//" names it in a
            ;; namespace (clojure.core//); otherwise a leading or trailing slash
            ;; leaves an empty ns/name part — an invalid token.
            (when (and (> len 1)
                       (or (char=? (string-ref tok 0) #\/)
                           (and (char=? (string-ref tok (- len 1)) #\/)
                                (not (and (> len 2) (char=? (string-ref tok (- len 2)) #\/))))))
              (rdr-invalid-token s i tok))
            (when (rdr-colon-invalid? tok) (rdr-invalid-token s i tok))
            (let-values (((ns name) (rdr-sym-parts tok)))
              (when (and ns (rdr-digit-name? tok))
                (rdr-invalid-token s i tok))
              (when (and (char=? (string-ref tok 0) #\%) (rdr-anon-discards) (not (rdr-pct-index tok)))
                (rdr-error-class s i "java.lang.IllegalStateException" (keyword "read" "invalid-syntax")
                                 "arg literal must be %, %& or %integer"))
              (jolt-symbol/cut ns name)))))))))
;; Component/N, one ASCII digit 1-9 after the last '/', is the class of an array
;; to every reader but edn's: LispReader's arraySymbolPat ([\D&&[^/:]].*)/([1-9]).
(define (rdr-array-name? t)
  (let ((n (string-length t)))
    (and (not (rdr-edn-mode))
         (fx>=? n 3)
         (let ((c0 (string-ref t 0)))
           (and (not (rdr-digit? c0))
                (not (char=? c0 #\/))
                (not (char=? c0 #\:))))
         (char=? (string-ref t (fx- n 2)) #\/)
         (char<=? #\1 (string-ref t (fx- n 1)) #\9))))

;; --- collections ------------------------------------------------------------
;; Read forms until the close delimiter; returns (values reversed?-no list j).
(define (rdr-read-seq s start end close)
  (let loop ((i start) (acc '()))
    (let ((i (rdr-skip-ws s i end)))
      (cond
        ((>= i end) (rdr-eof-error s i (rdr-starting-at s start "EOF while reading")))
        ((char=? (string-ref s i) close) (values (reverse acc) (+ i 1)))
        (else
         (let-values (((form j) (rdr-read-form s i end)))
           (cond
             ;; A close delimiter that is not the one this collection is waiting
             ;; for comes back UNCONSUMED (j = i). Treating that as a discard
             ;; re-reads the same character forever, so a file with a mismatched
             ;; delimiter hung the loader instead of failing: the only symptom was
             ;; that loading never returned, which reads as a hang, not a syntax
             ;; error. Any no-progress result is an error here, reported at its
             ;; position like the JVM's.
             ((and (rdr-eof? form) (= j i))
              (rdr-unmatched-error s i))
             ((rdr-eof? form) (loop j acc))   ; a #_ discard or no-match #? — re-check at j
             ((rdr-splice-t? form)
              (let ((own (rdr-splice-t-own form)))
                (loop j (append (reverse (rdr-splice-t-items form))
                                (if (or (not own) (rdr-eof? own)) acc (cons own acc))))))
             (else (loop j (cons form acc))))))))))
;; The form that a reader macro at AT takes: the first of PENDING, the forms left over by the
;; one before it, or the next in S from K. -> (values form j pending)
(define (rdr-take-form s at k end pending)
  (if (pair? pending)
      (values (car pending) k (cdr pending))
      (let-values (((form j) (rdr-read-form s k end)))
        (cond
          ((rdr-eof? form) (rdr-missing-form s at j))
          ((not (rdr-splice-t? form)) (values form j '()))
          ((let ((own (rdr-splice-t-own form))) (and own (not (rdr-eof? own)) own))
           => (lambda (own) (values own j (rdr-splice-t-items form))))
          (else (rdr-take-form s at j end (rdr-splice-t-items form)))))))
;; What a reader macro answers for the FORM it made: OWN of a splice when PENDING are left.
(define (rdr-made form j pending)
  (values (if (null? pending) form (make-rdr-splice-t form pending)) j))

;; Map literals must preserve SOURCE key order so the analyzer emits the value
;; expressions in source order (Clojure guarantees left-to-right map-literal eval).
;; A pmap is hash-ordered, so record each reader-built map's (k1 v1 k2 v2 ...) form
;; sequence in a weak side-table the host contract's form-map-pairs consults.
;; Both reader side-tables are weak-eq, and a weak-eq table cannot be read
;; unlocked while another thread writes it: Chez's eq adjust! relinks live cells
;; in place with $set-tlc-next! (s/library.ss) while a reader may be walking them,
;; and the reader is unsafe primitive code, so a resize concurrent with a lookup
;; hangs or faults. Two threads reading source at once is ordinary here (an nREPL
;; session evaluating while the loader requires, two requires in flight), so both
;; go through one mutex.
;;
;; A mutex and not copy-on-write, unlike records.ss's ctor-tag table: this one is
;; WRITTEN once per map literal read, so copying per write would be quadratic in
;; the size of the source being read. The lock is noise against the read + analyze
;; it sits inside.
(define rdr-side-mu (make-mutex))
(define rdr-map-order (make-weak-eq-hashtable))
(define (rdr-map-order-ref m) (jolt-with-mutex rdr-side-mu (hashtable-ref rdr-map-order m #f)))
(define (rdr-map-order-set! m es) (jolt-with-mutex rdr-side-mu (hashtable-set! rdr-map-order m es)))
;; Where an #inst or #uuid literal of source stands: its tagged form -> (line . column).
;; The compiler judges the text (host-contract.ss hc-read-literal), once it is known that
;; no data reader of the program's own takes it, and reports a bad one there.
(define rdr-literal-pos (make-weak-eq-hashtable))
(define (rdr-literal-pos-ref x) (jolt-with-mutex rdr-side-mu (hashtable-ref rdr-literal-pos x #f)))
(define (rdr-literal-pos-set! x pos) (jolt-with-mutex rdr-side-mu (hashtable-set! rdr-literal-pos x pos)))
(define (rdr-make-map es)
  ;; An odd literal is the READER's error, reported here rather than left to the
  ;; map constructor. Deferring to it gave "odd number of map literal entries"
  ;; from collections.ss — a message about a constructor argument, carrying no
  ;; kind and no position, so the report pointed at the top of the file. The
  ;; reference names the literal: "Map literal must contain an even number of
  ;; forms". rdr-at at the call site turns the position in.
  (when (and (not (rdr-scan-mode)) (odd? (length es)))
    (rdr-error-here* "java.lang.RuntimeException"
                     (keyword "read" "odd-entries-in-map")
                     "Map literal must contain an even number of forms"))
  (rdr-check-distinct! es cddr)
  (let ((m (apply jolt-hash-map es)))
    (when (pair? es) (rdr-map-order-set! m es))
    m))

;; The JVM reader rejects a duplicate key of a map and a duplicate element of a set before
;; it builds either (createWithCheck), so `#{1 1}` is a read error, not a one-element set:
;; XS holds them, each at the head of what NEXT answers. They are compared as read, two
;; symbols distinct and two equal lists not, and by their values: one that a data reader
;; makes is compared once it has, when the collection is made of the values
;; (rdr-form->data).
;;
;; Never in scan mode. There an auto keyword whose alias can't resolve yet keeps
;; the ALIAS TEXT as its namespace, so `#{::o/x :o/x}` reads as two copies of
;; :o/x — a collision that exists only in the placeholder, since at load those are
;; :app.other/x and :o/x. The scanner discards every form but the require clauses,
;; so checking there rejects a program that is perfectly good; it is why a build
;; of exactly that set literal failed while the namespace loaded fine.
(define (rdr-check-distinct! xs next)
  (unless (rdr-scan-mode)
    (let loop ((l xs) (seen empty-pset))
      (when (pair? l)
        (let ((v (rdr-judged (car l))))
          (when (jolt-truthy? (jolt-contains? seen v))
            ;; an array map's check names the first key that comes again, any other the first
            ;; that has come before
            (let ((x (car (if (and (eq? next cddr) (fx<=? (length xs) 16)) (rdr-first-again xs next) l))))
              (rdr-error-here* "java.lang.IllegalArgumentException"
                               (keyword "read" "duplicate-key")
                               (string-append "Duplicate key: " (java-string-of (rdr-form->data x))))))
          (loop (next l) (if (eq? v rdr-eof) seen (pset-conj seen v))))))))
(define (rdr-first-again l next)
  (let ((v (rdr-judged (car l))))
    (let again? ((m (next l)))
      (cond ((null? m) (rdr-first-again (next l) next))
            ((and (not (eq? v rdr-eof)) (jolt= v (rdr-judged (car m)))) l)
            (else (again? (next m)))))))
;; What a key or an element X is compared as: its value, or rdr-eof while a data reader has
;; still to make that. ##NaN is one object in the reference, and so equal to itself here.
(define rdr-nan (list 'nan))
(define (rdr-judged x)
  (cond
    ((or (keyword? x) (symbol-t? x) (string? x) (fixnum? x)) x)
    ((flonum? x) (if (= x x) x rdr-nan))
    ((rdr-tagged-form? x)
     (let ((tag (jolt-get x rdr-kw-tag)))
       (cond ((eq? tag rdr-kw-bigdec) (rdr-form->data x))
             ;; in source it stays a literal, whose error is the compiler's to report
             ((and (not (rdr-data-read)) (memq tag rdr-built-in-tags) (not (rdr-data-reader tag)))
              (guard (e (#t rdr-eof)) (rdr-form->data x)))
             (else rdr-eof))))
    ((rdr-set-form? x)
     (if (rdr-settled? (jolt-get x rdr-kw-value)) (rdr-form->data x) rdr-eof))
    ((or (pmap? x) (pvec? x) (cseq? x)) (if (rdr-settled? x) (rdr-form->data x) rdr-eof))
    (else x)))
(define rdr-built-in-tags (list rdr-kw-inst rdr-kw-uuid))
;; Has the form X, metadata and all, no tag in it that a data reader is still to make the
;; value of? A BigDecimal's is the reader's own. Set literals, record ctor calls, and
;; syntax-quote forms still require rdr-form->data lowering so are never already settled.
(define (rdr-settled? x)
  (define (all? xs) (or (null? xs) (and (rdr-settled? (car xs)) (all? (cdr xs)))))
  (define (entries m) (pmap-fold m (lambda (k v a) (cons k (cons v a))) '()))
  (and (cond
         ((rdr-tagged-form? x) (eq? (jolt-get x rdr-kw-tag) rdr-kw-bigdec))
         ((rdr-set-form? x) #f)
         ((rdr-ctor-call? x) #f)
         ((and (cseq? x) (rdr-marker? x "syntax-quote") (not (rdr-edn-mode))) #f)
         ((pvec? x) (all? (vector->list (pvec-v x))))
         ((pmap? x) (all? (entries x)))
         ((cseq? x) (all? (seq->list x)))
         (else #t))
       (or (not (rdr-meta-carrier? x))
           (let ((m (jolt-meta x))) (or (not (pmap? m)) (all? (entries m)))))))
(define (rdr-make-set elems)
  (rdr-check-distinct! elems cdr)
  (jolt-hash-map rdr-kw-jolt-type rdr-kw-jolt-set
                 rdr-kw-value (apply jolt-vector elems)))

(define (rdr-make-tagged tag form)
  (jolt-hash-map rdr-kw-jolt-type rdr-kw-jolt-tagged
                 rdr-kw-tag tag rdr-kw-form form))

;; --- metadata ---------------------------------------------------------------
(define (rdr-meta-map m)
  (cond
    ((keyword? m) (jolt-hash-map m #t))
    ;; ^Type -> {:tag Type} with the SYMBOL (Clojure parity — core.match's
    ;; array-tag and other libs look the tag up as a symbol; jolt's tag consumers
    ;; tolerate a symbol). ^"Type" keeps the string.
    ((symbol-t? m) (jolt-hash-map rdr-kw-tag m))
    ((string? m) (jolt-hash-map rdr-kw-tag m))
    ;; ^[long String] -> {:param-tags [long String]} (Clojure 1.12)
    ;; EdnReader has no vector branch: ^[...] there is the read error below.
    ((and (pvec? m) (not (rdr-edn-mode))) (jolt-hash-map rdr-kw-param-tags m))
    ((and (pmap? m) (not (rdr-set-form? m)) (not (rdr-tagged-form? m))) m)
    ((rdr-scan-mode) (jolt-hash-map rdr-kw-tag m))
    (else (rdr-error-here* "java.lang.IllegalArgumentException"
                           (keyword "read" "invalid-metadata")
                           (if (rdr-edn-mode)
                               "Metadata must be Symbol,Keyword,String or Map"
                               "Metadata must be Symbol,Keyword,String,Vector or Map")))))

(define (rdr-merge-meta old new)
  (if (pmap? old)
      (pmap-fold-fwd new (lambda (k v acc) (jolt-assoc1 acc k v)) old)
      new))

;; Read and validate the metadata form right after reading it, before the
;; target form is read: MetaReader judges the first before reading the second. A tagged
;; one is judged by what its reader makes.
(define (rdr-meta-read s i mform j)
  (if (or (keyword? mform) (symbol-t? mform))
      (rdr-meta-map mform)
      (rdr-at s i j
        (lambda ()
          (rdr-meta-map (if (and (rdr-tagged-form? mform) (not (rdr-scan-mode)))
                            (or (rdr-put-off) (rdr-form->data mform))
                            mform))))))
;; Whether a target takes metadata: MetaReader asks instanceof IMeta, so a var or an
;; atom does. A BigDecimal and a regex are tagged forms here, not yet their values, and so
;; are an #inst and a #uuid in source text; any other tag's value is judged when its reader
;; has made it (rdr-form->data, loader.ss ldr-apply-readers).
(define (rdr-meta-attachable? x)
  (cond
    ((rdr-tagged-form? x)
     (let ((tag (jolt-get x rdr-kw-tag)))
       (not (or (eq? tag rdr-kw-bigdec) (eq? tag rdr-kw-regex)
                (and (memq tag rdr-built-in-tags)
                     (not (rdr-data-read)) (not (rdr-scan-mode)) (not (rdr-data-reader tag)))))))
    ((or (symbol-t? x) (cseq? x) (pmap? x) (pset? x) (empty-list-t? x)) #t)
    ((pvec? x) (not (jolt-map-entry? x)))
    (else (jolt-truthy? (instance-check "clojure.lang.IMeta" x)))))
;; ^meta target: the ^ at I, the validated metadata map, and the target read
;; through K.
(define (rdr-meta-form s i pos meta target k)
  (unless (rdr-meta-attachable? target)
    (rdr-stop-at! s k 'token)
    (when (rdr-tagged-form? target) (rdr-form->data target))   ; its own error comes first
    (rdr-raise s i "java.lang.IllegalArgumentException" (keyword "read" "invalid-metadata")
               "Metadata can only be applied to IMetas"))
  (rdr-attach-meta target (rdr-caret-meta pos target meta)))
(define (rdr-attach-meta target meta)
  (cond
    ((symbol-t? target)
     ;; symbol-t-with-meta (values.ss): carries the khash over, since ns/name are
     ;; unchanged and only the metadata differs.
     (symbol-t-with-meta target (rdr-merge-meta (symbol-t-meta target) meta)))
    ;; a var or an atom (#=, a tag's reader) is an IReference: its metadata is
    ;; replaced. That takes its monitor, so like the #= or the tag's reader that made
    ;; it the call can park, and goes through the var as theirs do.
    ((or (var-cell? target) (jolt-builtin-ireference? target))
     (jolt-invoke (var-deref "clojure.core" "reset-meta!") target meta)
     target)
    ;; Lists/vectors/maps/sets attach metadata to the value itself, as Clojure's
    ;; reader does. Reading DATA (read-string, edn) then preserves it. A list form
    ;; is code: ^Type (expr) is a compile-time hint on the FORM, read off the form
    ;; for :tag and discarded at runtime (a hint on an evaluated form is dropped).
    ;; A vector/map/set LITERAL keeps it as a runtime value: the analyzer re-emits a
    ;; (with-meta form meta) for a meta-carrying collection literal in code, so
    ;; (meta ^{:tag :int} [1 2]) / ^:foo {} still works.
    (else
     ;; Merge onto any metadata the target already carries (a list form picks up
     ;; :line/:column first, then ^meta folds its keys on top).
     (let* ((old (jolt-meta target))
            (merged (rdr-merge-meta (if (jolt-nil? old) jolt-nil old) meta))
            (c (jolt-with-meta target merged)))
       ;; jolt-with-meta copies a pmap, giving it a fresh identity the rdr-map-order
       ;; side-table (source key order for left-to-right map-literal eval) loses —
       ;; carry the order entry over to the copy.
       (let ((order (and (pmap? target) (rdr-map-order-ref target))))
         (when order (rdr-map-order-set! c order)))
       ;; same for the record-literal ctor mark (^:foo #ns.Type[1] copies the form),
       ;; and for where a tagged form ended.
       (when (rdr-ctor-call? target) (rdr-mark-ctor-form c))
       (if (rdr-tagged-form? target) (rdr-copied-tag target c) c)))))

;; --- source position --------------------------------------------------------
;; List forms (code) carry 1-based :line/:column, plus :file when the compiler
;; bound rdr-source-file. read-string leaves the file unset. The analyzer reads
;; this back via jolt.host/form-position to stamp :pos on call nodes; macros and
;; (meta (read-string "(…)")) see it too.
(define rdr-source-file (sa-make-fresh-parameter #f))
;; The NAME a position carries for the file being read, which is not always its
;; path. A namespace a require found on a root is named by its classpath name
;; ("mylib/where.clj"), as on the JVM, whatever the root's spelling ("./src",
;; an absolute path, a jar), so the :file a def carries is the same wherever the
;; project sits. The path stays the reader's file: what identifies the file being
;; walked (rt.ss var-def-ordinals) is where it is. The loader installs the
;; mapping (loader.ss ldr-source-name); without a loader the name is the path.
(define rdr-file-name-of (lambda (f) f))
(define (set-rdr-file-name-of! proc) (set! rdr-file-name-of proc))
(define rdr-kw-line   (keyword #f "line"))
(define rdr-kw-column (keyword #f "column"))
(define rdr-kw-file   (keyword #f "file"))

;; Does a line end at index K of S (length N)? At \n, \r and \r\n, as the JVM's
;; LineNumberReader counts them: the \r of a \r\n is not the end of its line.
(define-syntax rdr-line-end-at?
  (syntax-rules ()
    ((_ s k n)
     (let ((c (string-ref s k)))
       (or (char=? c #\newline)
           (and (char=? c #\return)
                (not (and (fx<? (fx+ k 1) n) (char=? (string-ref s (fx+ k 1)) #\newline)))))))))

;; Forms are read left-to-right, so the indices queried are non-decreasing within
;; one source string — keep a cursor and count newlines only over the delta
;; (O(n) total, not O(n^2)). A different string or a backward index resets it.
(define rdr-pos-cursor (sa-make-fresh-parameter #f))   ; #f | (vector s i line col)
;; The cursor at the start of S: line 1, column 1, unless S is a piece of a longer text,
;; which rdr-piece then holds the start of in the same way.
(define rdr-piece (sa-make-fresh-parameter #f))
(define (rdr-text-start s)
  (let ((p (rdr-piece)))
    (if (and p (eq? (vector-ref p 0) s)) p (vector s 0 1 1))))
(define (rdr-line-col-at s i)
  (let* ((n (string-length s))
         (cur (rdr-pos-cursor))
         (from (if (and (vector? cur) (eq? (vector-ref cur 0) s) (fx<=? (vector-ref cur 1) i))
                   cur
                   (rdr-text-start s))))
    (let loop ((k (vector-ref from 1)) (line (vector-ref from 2)) (col (vector-ref from 3)))
      (if (fx>=? k i)
          (begin (rdr-pos-cursor (vector s k line col)) (values line col))
          (if (rdr-line-end-at? s k n)
              (loop (fx+ k 1) (fx+ line 1) 1)
              (loop (fx+ k 1) line (fx+ col 1)))))))

(define (rdr-pos-meta line col)
  (let ((f (rdr-file-name)))
    (if f
        (jolt-hash-map rdr-kw-line line rdr-kw-column col rdr-kw-file f)
        (jolt-hash-map rdr-kw-line line rdr-kw-column col))))

;; A read diagnostic, shaped like the analyzer's: the message alone, and the KIND
;; plus position, as flat :jolt.error/* keys. Three things follow from that.
;;
;; The position is no longer glued onto the message text. It used to read
;; "msg (file:line:col)" while the reporter printed its own "at file:line:col"
;; line underneath, and the two disagreed — an unmatched delimiter said 2:20 in
;; the message and 2:1 on the at line, because only one of them was the token's.
;;
;; The reporter suppresses the backtrace for anything carrying a kind, so
;; read errors stop printing ten frames of rdr-read-form / rdr-read-seq internals
;; that name nothing a reader can act on.
;;
;; And the kind is registered in test/conformance/error-kinds.edn like every
;; other, so `make errorkinds` covers the reader too.
(define rdr-kw-err-kind (keyword "jolt.error" "kind"))
(define rdr-kw-err-type (keyword "jolt.error" "type"))
(define rdr-kw-err-line (keyword "jolt.error" "line"))
(define rdr-kw-err-column (keyword "jolt.error" "column"))
(define rdr-kw-err-file (keyword "jolt.error" "file"))
(define rdr-kw-read-error (keyword #f "read-error"))
;; The reference's keys, carried beside jolt's so clojure.main/ex-triage (and
;; what is built on it) reads a read error's phase and position under the
;; names it knows. The reference wraps the cause in a CompilerException with
;; these; jolt puts them on the one throwable. Its :clojure.error/source is
;; the file when there is one and ABSENT otherwise, as the reference's is for a
;; read with no path (Compiler.load over a string binds none): a sentinel there
;; leaked into a REPL's loc through ex-triage's :read-source merge, which takes
;; the read error's keys as they are.
(define rdr-kw-ref-phase (keyword "clojure.error" "phase"))
(define rdr-kw-ref-line (keyword "clojure.error" "line"))
(define rdr-kw-ref-column (keyword "clojure.error" "column"))
(define rdr-kw-ref-source (keyword "clojure.error" "source"))
(define rdr-kw-read-source (keyword #f "read-source"))

;; A read of DATA (rdr-data-read) — read-string, edn, a Reader's read — as against the SOURCE
;; the loader, load-string, -e and the mint read. Two things differ for data,
;; and the one seam binds both so a new data entry cannot get one without the
;; other. The string is not the file being loaded, so the reader's file is off
;; (rdr-file-name): a (read-string s) a loaded file's own code ran at runtime came
;; back tagged :file "app.clj", and a read error carried a position into the string
;; rendered against app.clj's lines. And a read error carries no
;; :clojure.error/phase, because the phase is the CONSUMER's, not the reader's:
;; the reference's read-string raises a bare RuntimeException that ex-triage
;; files under :execution — the program's own error — and only Compiler.load
;; and clojure.main/repl, reading source, wrap one under :read-source. The
;; position keys stay on either kind of read.
;; The name of the file being read, or #f.
(define (rdr-file-name)
  (and (not (rdr-data-read))
       (let ((p (rdr-source-file))) (and p (rdr-file-name-of p)))))
;; Whether a list form carries :line/:column. The reference's LispReader stamps
;; them only when its reader counts lines: a LineNumberingPushbackReader (a REPL,
;; Compiler.load over a file or a string, with-in-str) does, and read-string,
;; clojure.edn and a read off a plain PushbackReader do not -- (meta (read-string
;; "(a)")) is nil there. So a source read (rdr-data-read #f) and a line-numbering
;; one (the origin vector) stamp, and any other data read does not, unless its
;; caller is reading source text through the data seam (rdr-data-pos, the
;; compile-eval spine's jolt-ce-read) and wants the positions a Compiler.load of
;; that text would give.
(define rdr-data-pos (sa-make-fresh-parameter #f))
(define (rdr-stamps-pos?)
  (and (not (rdr-suppress-pos))
       ;; clojure.edn's reader stamps none, off a line-numbering reader too
       (or (not (rdr-data-read)) (and (rdr-numbering) (not (rdr-edn-mode))) (rdr-data-pos))
       #t))
(define (rdr-call-as-data thunk) (rdr-reading #t thunk))
;; THUNK with DATA for rdr-data-read: a parameterize, which costs twice this.
(define (rdr-reading data thunk)
  (let ((outer (rdr-data-read)))
    (dynamic-wind (lambda () (rdr-data-read data)) thunk (lambda () (rdr-data-read outer)))))
;; Run THUNK, code of the program's that a read calls: a #= form, the reader of a tag,
;; the constructor of a record. No read is under way for that code, nor for a thread it
;; starts, so what it reads or loads has none of this read's options.
(define (rdr-call-program thunk)
  (let ((data? (rdr-data-read)))
    (cond
      ((or (rdr-scan-mode) (rdr-suppress-pos) (rdr-data-pos) (rdr-disallow-read-eval)
           (rdr-anon-discards) (rdr-keep-tags) (rdr-read-cond-preserve) (pair? (rdr-read-features)))
       (parameterize ((rdr-data-read #f)
                      (rdr-source-file (if data? #f (rdr-source-file)))
                      (rdr-scan-mode #f) (rdr-suppress-pos #f) (rdr-disallow-read-eval #f)
                      (rdr-data-pos #f) (rdr-anon-discards #f) (rdr-keep-tags #f)
                      (rdr-read-cond-preserve #f) (rdr-read-features '()))
         (thunk)))
      ;; data that the code of a file being loaded reads: one read with no option
      ((and data? (rdr-source-file))
       (parameterize ((rdr-data-read #f) (rdr-source-file #f)) (thunk)))
      (data? (rdr-reading #f thunk))
      (else (thunk)))))
(define (rdr-phase-keys m)
  (if (rdr-data-read) m (jolt-assoc m rdr-kw-ref-phase rdr-kw-read-source)))

;; One FLAT namespaced shape. Namespacing, not nesting, is what keeps these from
;; colliding with the thrower's own ex-data (which the analyzer preserves), so
;; there is no wrapper map and no second copy of the position to drift out of
;; step with the first. The reference spells its own the same way
;; (:clojure.error/line) — and those keys ride along, see above.
(define (rdr-diagnostic-data kind line col)
  (let* ((f (rdr-file-name))
         (m (rdr-phase-keys
             (jolt-hash-map rdr-kw-err-kind kind
                            rdr-kw-err-type rdr-kw-read-error
                            rdr-kw-err-line line
                            rdr-kw-err-column col
                            rdr-kw-ref-line line
                            rdr-kw-ref-column col))))
    (if f (jolt-assoc (jolt-assoc m rdr-kw-err-file f) rdr-kw-ref-source f) m)))

;; A read diagnostic keeps a JVM throwable CLASS. Every read error has one a
;; program can catch — an invalid number is a NumberFormatException on both
;; runtimes, a duplicate key an IllegalArgumentException, and everything else
;; the reader raises itself (EOF, an unmatched delimiter, a bad escape) a plain
;; RuntimeException — and an ExceptionInfo in their place broke every
;; (catch RuntimeException …) that tells a read error from an ex-info one.
;;
;; make-jolt-ex-info-record directly, NOT jolt-host-throwable: that helper's
;; optional third argument is the CAUSE, not the data (the record's fields are
;; class-name message cause data error-offset), so passing the diagnostic there
;; files it as a cause and leaves data nil.
;;
;; Each error also says where the reader stood when it gave up, which is where a
;; stream it was reading is left (rdr-stop below): rdr-error-class takes that to be
;; past the token or delimiter at I, and a site that had read further, or less, says
;; so with rdr-error-at, or rdr-stop-at! and rdr-raise.
(define (rdr-error-class s i class kind msg)
  (rdr-stop-past! s i)
  (rdr-raise s i class kind msg))
(define (rdr-error-at s i k peek? msg)
  (rdr-stop-at! s k peek?)
  (rdr-raise s i "java.lang.RuntimeException" (keyword "read" "invalid-syntax") msg))
(define (rdr-raise s i class kind msg)
  (let-values (((line col) (rdr-line-col-at s i)))
    (jolt-throw (make-jolt-ex-info-record
                 class msg jolt-nil (rdr-diagnostic-data kind line col) 0))))

(define (rdr-error-kind s i kind msg)
  (rdr-error-class s i "java.lang.RuntimeException" kind msg))

;; The kindless spelling, kept so the 37 existing call sites read unchanged while
;; they are given kinds one at a time.
(define (rdr-error s i msg)
  (rdr-error-kind s i (keyword "read" "invalid-syntax") msg))

;; The input ended inside a form, and has all been read.
(define rdr-kw-eof-kind (keyword "read" "eof"))
(define (rdr-eof-error s i msg)
  (rdr-stop-at! s (string-length s) #t)
  (rdr-raise s i "java.lang.RuntimeException" rdr-kw-eof-kind msg))
(define (rdr-unmatched-error s i)
  (rdr-error s i (string-append "Unmatched delimiter: " (string (string-ref s i)))))
;; A form was required after index I and rdr-read-form answered rdr-eof at J: the
;; input ended, or a close delimiter stands there, which is not the end of input.
;; Taking it for one threw away the rest of a stream (rdr-stop) and told a REPL to wait for more.
(define (rdr-missing-form s i j)
  (if (and (< j (string-length s)) (memv (string-ref s j) '(#\) #\] #\})))
      (rdr-unmatched-error s j)
      (rdr-eof-error s i "EOF while reading")))

;; Raise a read diagnostic that has NO position. Only rdr-make-map and
;; rdr-make-set need this: they take an element LIST, and are also called by the
;; #(…) rewriter and the namespaced-map reader, which have no index into the
;; source to hand them. Everything else that judges a token does so with the
;; source still in hand and raises positioned (rdr-error-kind / rdr-error-class).
;; rdr-at, at the two collection-literal call sites, gives these one as it
;; escapes.
;;
;; CLASS is the throwable class, kept because a duplicate map key is an
;; IllegalArgumentException on both runtimes, and turning it into an ExceptionInfo
;; to carry a kind would break every (catch IllegalArgumentException ...) around a
;; read.
(define (rdr-error-here* class kind msg)
  ;; make-jolt-ex-info-record directly, NOT jolt-host-throwable: that helper's
  ;; optional third argument is the CAUSE, not the data (the record's fields are
  ;; class-name message cause data error-offset), so passing the diagnostic there
  ;; silently filed it as a cause and left data nil — the report kept falling back
  ;; to the top-level position with no kind at all.
  (jolt-throw (make-jolt-ex-info-record
               class msg jolt-nil
               (rdr-phase-keys
                (jolt-hash-map rdr-kw-err-kind kind
                               rdr-kw-err-type rdr-kw-read-error))
               0)))

;; Run THUNK, and if it raises a read diagnostic with no position, fill in the one
;; at index I, the reader standing at K (rdr-stop). Used at the collection-literal
;; and metadata sites only — catching captures
;; a continuation on every call, so paying it per map and per set is a different
;; proposition from paying it per keyword, and the token readers thread the index
;; instead.
(define (rdr-at s i k thunk)
  (jolt-catch-when (e ((rdr-positionless-read-error? e)
                       (rdr-stop-at! s k 'token)
                       (rdr-throw-at s i (jolt-unwrap-throw e) (rdr-read-error-kind e))))
    (thunk)))
;; The throwable V as a read error of KIND at index I. The CLASS is carried over, not
;; rebuilt as an ExceptionInfo, and so is what its accessors answer (.getIndex): adding a
;; position must not change what a catch clause matches or finds.
(define (rdr-throw-at s i v kind)
  (let-values (((line col) (rdr-line-col-at s i)))
    (jolt-throw (make-jolt-ex-info-record
                 (jolt-ex-info-record-class-name v) (jolt-ex-info-record-message v)
                 (jolt-ex-info-record-cause v) (rdr-diagnostic-data kind line col)
                 (jolt-ex-info-record-error-offset v)))))
;; The value that MAKE builds of the literal at index I. One it refuses, a pattern that does
;; not compile, is a read error there when it is in source; a read of data throws what MAKE
;; does, as the JVM's read-string does.
(define (rdr-literal-at s i kind make)
  (if (rdr-data-read)
      (make)
      (jolt-catch-when (e ((jolt-ex-info-record? (jolt-unwrap-throw e))
                           (rdr-throw-at s i (jolt-unwrap-throw e) kind)))
        (make))))

(define (rdr-read-error-of e)
  (let ((v (jolt-unwrap-throw e)))
    (and (jolt-ex-info-record? v)
         (let ((d (jolt-ex-info-record-data v)))
           (and (pmap? d)
                (eq? (jolt-get d rdr-kw-err-type jolt-nil) rdr-kw-read-error)
                d)))))

(define (rdr-positionless-read-error? e)
  (let ((d (rdr-read-error-of e)))
    (and d (jolt-nil? (jolt-get d rdr-kw-err-line jolt-nil)))))

(define (rdr-read-error-kind e)
  (let ((d (rdr-read-error-of e)))
    (if d (jolt-get d rdr-kw-err-kind jolt-nil) jolt-nil)))

;; ^meta on a list: LispReader's MetaReader takes the position where the ^
;; stands, before it reads the metadata, and gives the list THAT :line/:column
;; unless the metadata names its own -- so (meta '^:foo (a)) has the caret's
;; column, and '^{:line 99} (a) keeps line 99. Only when the read stamps
;; positions at all (rdr-stamps-pos?). Taken before the metadata and target are
;; read, so rdr-line-col-at's cursor keeps walking forward.
;; EdnReader, whose lists carry no position of their own, gives them the caret's too.
(define (rdr-caret-pos s i)
  (and (or (rdr-stamps-pos?) (and (rdr-numbering) (not (rdr-suppress-pos))))
       (let-values (((line col) (rdr-form-line-col s i))) (cons line col))))
(define (rdr-caret-meta pos target meta)
  (if (and pos (pmap? meta) (or (cseq? target) (empty-list-t? target) (jolt-lazyseq? target)))
      (jolt-assoc (jolt-assoc meta rdr-kw-line (jolt-get meta rdr-kw-line (car pos)))
                  rdr-kw-column (jolt-get meta rdr-kw-column (cdr pos)))
      meta))
(define (rdr-attach-pos lst line col)
  (if (empty-list-t? lst)            ; () is interned, can't carry meta (= Clojure)
      lst
      (rdr-attach-meta lst (rdr-pos-meta line col))))

;; --- # dispatch -------------------------------------------------------------
;; #(...) anonymous fn shorthand: % -> p1, %N -> pN, %& -> rest. The
;; fixed arity is the MAX positional used (Clojure: #(do %2 %&) -> [p1 p2 & rest]).
;; Param names carry a trailing "#" so a #() inside a syntax-quote still reads them
;; as auto-gensyms.
;; The bump and the read are one step, like every other name counter in the
;; runtime: unlocked, two threads reading a form at once draw the same number and
;; the "#" auto-gensym these mint is no longer unique. See jolt-gensym.
(define rdr-anon-counter 0)
(define rdr-name-counter-mutex (make-mutex))
(define (rdr-anon-gensym)
  (jolt-symbol #f (string-append "p__"
                                 (number->string
                                  (or (jolt-name-frame-next! 1)
                                      (jolt-with-mutex rdr-name-counter-mutex
                                        (set! rdr-anon-counter (+ rdr-anon-counter 1))
                                        rdr-anon-counter)))
                                 "#")))
;; % ->1, %& ->'rest, %N ->N, any other name ->#f. The reference's ArgReader matches
;; %(?:(&)|([1-9][0-9]*))? and raises on anything else (CLJ-2813), so in a #() the tokens
;; %a, %0 and %01 are errors rather than plain symbols (rdr-token->value).
(define (rdr-pct-index nm)
  (let ((n (string-length nm)))
    (cond ((not (and (fx>? n 0) (char=? (string-ref nm 0) #\%))) #f)
          ((fx=? n 1) 1)
          ((string=? nm "%&") 'rest)
          ((and (char<=? #\1 (string-ref nm 1) #\9)
                (let loop ((k 2))
                  (or (fx=? k n) (and (rdr-digit? (string-ref nm k)) (loop (fx+ k 1))))))
           (string->number (substring nm 1 n)))
          (else #f))))
(define (rdr-anon-set? f) (and (pmap? f) (eq? (jolt-get f rdr-kw-jolt-type) rdr-kw-jolt-set)))
;; ArgReader registers a % when it reads one, wherever that is, so the scan
;; walks what the reader keeps beside the form as well: the metadata of a
;; collection or symbol (^{:k %} []) and the form inside a preserved #?.
;; Discarded #_ forms are scanned by rdr-read-anon-fn.
(define (rdr-anon-scan-meta-map m max-box rest-box)
  (when (pmap? m)
    (pmap-fold-fwd m (lambda (k v acc)
                       (rdr-anon-scan k max-box rest-box)
                       (rdr-anon-scan v max-box rest-box)
                       acc)
                   #f)))
(define (rdr-anon-scan-meta f max-box rest-box)
  (rdr-anon-scan-meta-map (jolt-meta f) max-box rest-box))
(define (rdr-tagged-pct-sym f)
  (let ((tag (jolt-get f rdr-kw-tag)))
    (and (rdr-data-tag? tag)
         (let ((nm (keyword-t-name tag)))
           (and (fx>? (string-length nm) 1)
                (char=? (string-ref nm 1) #\%)
                (let ((sym (rdr-tagged-sym f)))
                  (and (not (symbol-t-ns sym))
                       (rdr-pct-index (symbol-t-name sym))
                       sym)))))))
(define (rdr-anon-scan f max-box rest-box)
  (when (or (symbol-t? f) (pvec? f) (cseq? f) (empty-list-t? f) (pmap? f))
    (rdr-anon-scan-meta f max-box rest-box))
  (cond
    ((symbol-t? f)
     (let ((idx (and (not (symbol-t-ns f)) (rdr-pct-index (symbol-t-name f)))))
       (cond ((eq? idx 'rest) (set-box! rest-box #t))
             ((and idx (> idx (unbox max-box))) (set-box! max-box idx)))))
    ((or (pvec? f) (cseq? f) (empty-list-t? f))
     (for-each (lambda (x) (rdr-anon-scan x max-box rest-box)) (seq->list f)))
    ((rdr-anon-set? f)
     (for-each (lambda (x) (rdr-anon-scan x max-box rest-box)) (seq->list (jolt-get f rdr-kw-value))))
    ((rdr-tagged-form? f)
     (let ((psym (rdr-tagged-pct-sym f)))
       (when psym (rdr-anon-scan psym max-box rest-box)))
     (unless (eq? (jolt-get f rdr-kw-tag-meta-settled) #t)
       (rdr-anon-scan-meta-map (jolt-get f rdr-kw-tag-meta) max-box rest-box))
     (rdr-anon-scan (jolt-get f rdr-kw-form) max-box rest-box))
    ((jtagged? f)
     (rdr-anon-scan (jtagged-tag f) max-box rest-box)
     (rdr-anon-scan (jtagged-form f) max-box rest-box))
    ((pmap? f)
     (for-each (lambda (x) (rdr-anon-scan x max-box rest-box)) (or (rdr-map-order-ref f) '())))
    ((jolt-reader-conditional-record? f)
     (rdr-anon-scan (jolt-reader-conditional-record-form f) max-box rest-box))))
;; rdr-anon-replace REBUILDS every collection it walks, and a rebuilt collection
;; is a fresh object — so all reader metadata on a nested literal was dropped.
;; #() therefore stripped ^meta from every vector/map/set in its body at any
;; depth, which is how #((fn ^long [x] x) v) lost its return hint: the ^long
;; lives on the arglist VECTOR, and that vector got rebuilt. (meta ^{:a 1} [1 2])
;; read nil inside #() and {:a 1} outside it. The name a % becomes is no copy of it
;; either, and takes its ^String the same way.
;;
;; Carry the metadata across as a FORM — unlike rdr-carry-meta, which converts it
;; to data for a value position; here the body is still code to be analyzed. A
;; pmap copy loses its rdr-map-order side-table entry (source key order for
;; left-to-right literal eval), so carry that too, the way the ^meta reader does.
(define (rdr-anon-keep-meta src dst slots rest-sym)
  (let ((m (rdr-anon-replace-meta (jolt-meta src) slots rest-sym)))
    (if (jolt-nil? m)
        dst
        (let ((c (jolt-with-meta dst m)))
          (let ((order (and (pmap? dst) (rdr-map-order-ref dst))))
            (when order (rdr-map-order-set! c order)))
          (if (rdr-tagged-form? dst) (rdr-copied-tag dst c) c)))))

;; The metadata with its keys and values replaced; the same map when none held a %.
(define (rdr-anon-replace-meta m slots rest-sym)
  (if (pmap? m)
      (let ((order (rdr-map-order-ref m)))
        (if order
            (let ((kvs (map (lambda (x) (rdr-anon-replace x slots rest-sym)) order)))
              (if (for-all eq? kvs order) m (rdr-make-map kvs)))
            (let ((changed #f))
              (let ((kvs (pmap-fold-fwd m
                           (lambda (k v acc)
                             (let ((k2 (rdr-anon-replace k slots rest-sym))
                                   (v2 (rdr-anon-replace v slots rest-sym)))
                               (when (or (not (eq? k2 k)) (not (eq? v2 v))) (set! changed #t))
                               (cons v2 (cons k2 acc))))
                           '())))
                (if changed (apply jolt-hash-map (reverse kvs)) m)))))
      m))
(define (rdr-anon-replace f slots rest-sym)
  (cond
    ((symbol-t? f)
     (let ((idx (and (not (symbol-t-ns f)) (rdr-pct-index (symbol-t-name f)))))
       (cond ((eq? idx 'rest) (rdr-anon-keep-meta f rest-sym slots rest-sym))
             (idx (rdr-anon-keep-meta f (vector-ref slots (- idx 1)) slots rest-sym))
             (else
              (let* ((m (symbol-t-meta f)) (m2 (rdr-anon-replace-meta m slots rest-sym)))
                (if (eq? m m2) f (symbol-t-with-meta f m2)))))))
    ((pvec? f)
     (rdr-anon-keep-meta f (apply jolt-vector (map (lambda (x) (rdr-anon-replace x slots rest-sym)) (seq->list f))) slots rest-sym))
    ((or (cseq? f) (empty-list-t? f))
     (let ((items (map (lambda (x) (rdr-anon-replace x slots rest-sym)) (seq->list f))))
       (rdr-anon-keep-meta f
                           (if (and (cseq? f) (not (cseq-list? f)))
                               (rdr-rt-list items)
                               (apply jolt-list items))
                           slots rest-sym)))
    ((rdr-anon-set? f)
     (rdr-anon-keep-meta f (rdr-make-set (map (lambda (x) (rdr-anon-replace x slots rest-sym)) (seq->list (jolt-get f rdr-kw-value)))) slots rest-sym))
    ((rdr-tagged-form? f)
     (let* ((psym (rdr-tagged-pct-sym f))
            (psym2 (and psym (rdr-anon-replace psym slots rest-sym)))
            (tm (jolt-get f rdr-kw-tag-meta))
            (tm2 (if (and (pmap? tm) (not (eq? (jolt-get f rdr-kw-tag-meta-settled) #t)))
                     (rdr-anon-replace-meta tm slots rest-sym)
                     tm))
            (v (jolt-get f rdr-kw-form))
            (v2 (rdr-anon-replace v slots rest-sym))
            (dst (if (and (not psym2) (eq? tm2 tm) (eq? v2 v))
                     f
                     (let* ((d (if psym2
                                   (jolt-assoc1 f rdr-kw-tag
                                                (keyword #f (string-append "#" (symbol-t-name psym2))))
                                   f))
                            (d (if (eq? v2 v) d (jolt-assoc1 d rdr-kw-form v2)))
                            (d (if (eq? tm2 tm) d (jolt-assoc1 d rdr-kw-tag-meta tm2))))
                       (rdr-copied-tag f d)))))
       (rdr-anon-keep-meta f dst slots rest-sym)))
    ((jtagged? f)
     (jolt-tagged-literal (rdr-anon-replace (jtagged-tag f) slots rest-sym)
                          (rdr-anon-replace (jtagged-form f) slots rest-sym)))
    ((pmap? f)
     (let ((kv (rdr-map-order-ref f)))
       (rdr-anon-keep-meta f (if kv (rdr-make-map (map (lambda (x) (rdr-anon-replace x slots rest-sym)) kv)) f) slots rest-sym)))
    ((jolt-reader-conditional-record? f)
     (make-jolt-reader-conditional-record
      (rdr-anon-replace (jolt-reader-conditional-record-form f) slots rest-sym)
      (jolt-reader-conditional-record-splicing? f)))
    (else f)))
;; The forms #_ and the branches of a #? not taken discard inside the #() body being
;; read, newest first, or #f outside one. A discarded % still counts, as on the JVM:
;; #(vector %1 #_%&) takes any number of args.
(define rdr-anon-discards (sa-make-fresh-parameter #f))
(define (rdr-note-discard! form)
  (let ((ds (rdr-anon-discards)))
    (when ds (set-box! ds (cons form (unbox ds))))))
(define (rdr-read-anon-fn s i end)       ; i at the '(' after '#'
  (let*-values (((discards) (box '()))
                ((form j) (parameterize ((rdr-anon-discards discards)) (rdr-read-form s i end))))
    (let ((max-box (box 0)) (rest-box (box #f)))
      (rdr-anon-scan form max-box rest-box)
      (for-each (lambda (d) (rdr-anon-scan d max-box rest-box)) (unbox discards))
      (let* ((n (unbox max-box))
             (slots (make-vector n)))
        (let loop ((k 0)) (when (< k n) (vector-set! slots k (rdr-anon-gensym)) (loop (+ k 1))))
        (let* ((rest-sym (if (unbox rest-box) (rdr-anon-gensym) #f))
               (body (rdr-anon-replace form slots rest-sym))
               (params (append (vector->list slots)
                               (if rest-sym (list (jolt-symbol #f "&") rest-sym) '()))))
          (values (rdr-rt-list3 (jolt-symbol #f "fn*") (apply jolt-vector params) body) j))))))

;; reader conditionals: jolt's feature set is {:jolt :clj :default}; the FIRST
;; clause whose feature key is in the set wins (clause order, like Clojure).
;; jolt is a Clojure/JVM-compatible host — it emulates clojure.lang.* and java.*
;; interop — so it reads the :clj branch of a .cljc library (the JVM code path
;; its host shims target), not the :cljs one. A library overrides that with a
;; :jolt branch placed before :clj.
;;
;; :bb is deliberately NOT in the set (issue #893). 0.7.10 through 0.8.5 had it,
;; on the theory that a :bb branch solves the same non-JVM problems jolt has.
;; It does not: a :bb branch is written for babashka's host model, and where
;; that model differs from jolt's the branch is simply wrong here. Measured on
;; the checkouts this repo gates: claxon and aws-api write
;; #?(:bb [cheshire.core] :clj [clojure.data.json]) and jolt has no cheshire, so
;; matching :bb turned a working library into a load failure; lasertag's :bb
;; branches assert sci.impl.fns classnames and babashka's class-as-symbol
;; hierarchies; tick's assert babashka's English-only locale rendering; malli
;; and markdown-clj gate assertions away that jolt passes; the cts suite's :bb
;; branches hid 89 assertions and two ##NaN divergences. Everything a :bb branch
;; avoids on babashka — LazilyPersistentVector, PersistentArrayMap/createWithCheck,
;; Util/hashCombine, java.nio's DirectoryStream, reflection — jolt shims.
(define rdr-features '("jolt" "clj" "default"))
;; The two read options a caller can pass read-string or read, as the JVM's
;; reader takes them (rdr-call-with-read-opts below). :features adds names to
;; the platform's for that one read, so a tool reading .cljc source for another
;; platform can take that platform's branch: #?(:cljs 2 :clj 1) with #{:cljs}
;; reads 2, as it does on the JVM, since the first branch whose feature is on
;; wins. :read-cond :preserve hands each #? and #?@ back unresolved, as a
;; reader-conditional of its list.
(define rdr-read-features (sa-make-fresh-parameter '()))
(define rdr-read-cond-preserve (sa-make-fresh-parameter #f))
(define (rdr-feature? kw)
  (and (keyword? kw) (jolt-nil? (let ((n (keyword-t-ns kw))) (if n n jolt-nil)))
       (let ((name (keyword-t-name kw)))
         (and (or (member name rdr-features) (member name (rdr-read-features))) #t))))
(define rdr-reserved-features (list (keyword #f "else") (keyword #f "none")))
;; LispReader.ConditionalReader: the body is a LIST, found after an optional @
;; and whitespace, and a feature that matches must be followed by its form. A
;; feature that does not match may end the list — the reference discards the
;; form after it, finds the close, and stops.
(define (rdr-read-reader-cond s i end)   ; i is past the '?'
  (when (>= i end) (rdr-eof-error s i "EOF while reading character"))
  (let* ((splice (char=? (string-ref s i) #\@))
         (start (let skip ((k (if splice (+ i 1) i)))
                  (if (and (< k end) (rdr-ws? (string-ref s k))) (skip (+ k 1)) k))))
    (when (>= start end) (rdr-eof-error s start "EOF while reading character"))
    (unless (char=? (string-ref s start) #\()
      (rdr-error-at s start (+ start 1) #f "read-cond body must be a list"))
    (if (rdr-read-cond-preserve)
        (let-values (((form j) (parameterize ((rdr-keep-tags #t)) (rdr-read-form s start end))))
          (values (make-jolt-reader-conditional-record (rdr-form->data form) splice) j))
        (rdr-read-branches s start end splice))))
;; The form of the first branch whose feature is on, in the list at START, or rdr-eof when
;; there is none. Each feature is checked up to that one. The form of a feature that is off,
;; and all there is after the form taken, is read for its end alone.
(define (rdr-read-branches s start end splice)
  (define open (+ start 1))
  (define (skip i pending)
    (let-values (((form j pending) (parameterize ((rdr-keep-tags #t)) (rdr-next-in s open i end #\) pending))))
      (unless (rdr-eof? form) (rdr-note-discard! form))
      (values form j pending)))
  (let features ((i open) (pending '()))
    (let-values (((feature j pending) (rdr-next-in s open i end #\) pending)))
      (define (refuse msg) (rdr-error-at s start j 'token msg))
      (cond
        ((rdr-eof? feature) (values rdr-eof j))
        ((memq feature rdr-reserved-features)
         (refuse (string-append "Feature name " (jolt-pr-str feature) " is reserved.")))
        ((not (keyword? feature))
         (refuse (string-append "Feature should be a keyword: " (java-string-of (rdr-form->data feature)))))
        ((not (rdr-feature? feature))
         (let-values (((form k pending) (skip j pending)))
           (if (rdr-eof? form) (values rdr-eof k) (features k pending))))
        (else
         (let-values (((form k pending) (rdr-next-in s open j end #\) pending)))
           (when (rdr-eof? form)
             (let ((line (rdr-numbered-line s open)))
               (rdr-error-at s start k #f
                             (if line
                                 (string-append "read-cond starting on line " (number->string line)
                                                " requires an even number of forms")
                                 "read-cond requires an even number of forms."))))
           (let finish ((k k) (pending pending))
             (let-values (((extra k pending) (skip k pending)))
               (cond ((not (rdr-eof? extra)) (finish k pending))
                     (splice (values (rdr-splice-of s start k form) k))
                     (else (values form k)))))))))))
;; The next form of the list at OPEN that CLOSE ends, from I, or rdr-eof at its end
;; -> (values form j pending), PENDING as rdr-take-form has it.
(define (rdr-next-in s open i end close pending)
  (let ((i (if (pair? pending) i (rdr-skip-ws s i end))))
    (cond
      ((pair? pending) (values (car pending) i (cdr pending)))
      ((>= i end) (rdr-eof-error s i (rdr-starting-at s open "EOF while reading")))
      ((char=? (string-ref s i) close) (values rdr-eof (+ i 1) '()))
      (else
       (let-values (((form j) (rdr-read-form s i end)))
         (cond
           ((and (rdr-eof? form) (= j i)) (rdr-unmatched-error s i))
           ((rdr-eof? form) (rdr-next-in s open j end close '()))   ; what was left out was the last
           ((not (rdr-splice-t? form)) (values form j '()))
           ((let ((own (rdr-splice-t-own form))) (and own (not (rdr-eof? own)) own))
            => (lambda (own) (values own j (rdr-splice-t-items form))))
           (else (rdr-next-in s open j end close (rdr-splice-t-items form)))))))))
;; The splice of V, what a #?@ has for this platform, which has to be a list.
(define (rdr-splice-of s start j v)
  (let ((v (if (rdr-tagged-form? v) (or (rdr-put-off) (rdr-form->data v)) v)))
    (if (or (pvec? v) (cseq? v) (empty-list-t? v) (jolt-lazyseq? v))
        (make-rdr-splice-t #f (seq->list v))
        (rdr-error-at s start j #f "Spliced form list in read-cond-splicing must implement java.util.List"))))
;; Set over a branch that is not taken, where LispReader binds *suppress-read*, and over a
;; conditional that is preserved: a tag there reads as a tagged literal, and neither its
;; reader nor a record's constructor runs.
(define rdr-keep-tags (sa-make-fresh-parameter #f))

(define (rdr-string-rindex-char str c)
  (let loop ((i (- (string-length str) 1)))
    (cond ((< i 0) #f) ((char=? (string-ref str i) c) i) (else (loop (- i 1))))))

;; A record/type literal tag (#ns.Type{..} / #ns.Type[..]) is any tag SYM whose name has
;; a dot: Clojure routes those to a constructor instead of a data reader. One in the
;; namespace (#my.app/tag) makes none.
(define (rdr-record-tag? sym) (and (rdr-string-rindex-char (symbol-t-name sym) #\.) #t))

;; Is v a factory-call form the reader itself built for a #ns.Type{...}/[...]
;; literal? Recorded by identity in a weak side-table, NOT recognized by the head
;; symbol's name: ordinary code calls a qualified ->name too ((u/->long n) in
;; jolt.time), and the data path applies a ctor form, so a name test would try to
;; apply an unbound var at read time.
(define rdr-ctor-forms (make-weak-eq-hashtable))   ; under rdr-side-mu, see above
(define (rdr-mark-ctor-form v) (jolt-with-mutex rdr-side-mu (hashtable-set! rdr-ctor-forms v #t)) v)
(define (rdr-ctor-call? v)
  (and (cseq? v) (jolt-with-mutex rdr-side-mu (hashtable-ref rdr-ctor-forms v #f)) #t))
;; A #= result is a value, not a form: inside a record literal it is quoted whole
;; rather than walked as data, so a map built by #=(…/create {…}) holding a
;; value that does not evaluate to itself (a Float) arrives as it was read.
;; Only the collections rdr-datafy would walk are recorded.
(define rdr-eval-results (make-weak-eq-hashtable))   ; under rdr-side-mu
(define (rdr-mark-eval-result v)
  (when (or (pmap? v) (pvec? v) (cseq? v))
    (jolt-with-mutex rdr-side-mu (hashtable-set! rdr-eval-results v #t)))
  v)
(define (rdr-eval-result? v)
  (and (or (pmap? v) (pvec? v) (cseq? v))
       (jolt-with-mutex rdr-side-mu (hashtable-ref rdr-eval-results v #f))))

;; Is v a tagged-literal pmap (#inst/#uuid/#regex/#bigdec at read time)?
(define (rdr-tagged-form? v)
  (and (pmap? v) (eq? (jolt-get v rdr-kw-jolt-type) rdr-kw-jolt-tagged)))

;; Recursively datafy a VALUE inside a record literal: quote plain data (symbols,
;; data lists), keep nested record-ctor calls and value-constructors evaluating.
(define (rdr-datafy v)
  (cond
   ((rdr-ctor-call? v) v)               ; nested record ctor — keep evaluating
   ((rdr-eval-result? v) (jolt-list (jolt-symbol #f "quote") v))  ; a #= value
   ((rdr-tagged-form? v) v)             ; #inst/#uuid/#regex/#bigdec — keep
   ((and (pmap? v) (eq? (jolt-get v rdr-kw-jolt-type) rdr-kw-jolt-set)) v)  ; #{…} set — keep
   ((pmap? v)
    (let ((kv (rdr-map-order-ref v)))
      (if kv
          (rdr-make-map
           (let loop ((kvs kv))
             (if (null? kvs) '()
                 (cons (car kvs)
                       (cons (rdr-datafy (cadr kvs))
                             (loop (cddr kvs)))))))
          (apply jolt-hash-map
                 (pmap-fold v (lambda (k val a)
                                (cons k (cons (rdr-datafy val) a)))
                            '())))))
   ((pvec? v)
    (apply jolt-list
           (jolt-symbol "clojure.core" "vector")
           (map-flat rdr-datafy (vector->list (pvec-v v)))))
   ((or (cseq? v) (empty-list-t? v))
    (apply jolt-list
           (jolt-symbol "clojure.core" "list")
           (map-flat rdr-datafy (seq->list v))))
   ((or (keyword? v) (string? v) (number? v) (boolean? v) (jolt-nil? v) (char? v))
    v)                                   ; self-evaluating — as-is
   (else
    (jolt-list (jolt-symbol #f "quote") v)))) ; symbol or other — quote it

;; The JVM's CtorReader builds a record literal at READ time, so a quoted one, one
;; inside quoted data, a macro's argument and a syntax-quoted one are all the
;; record itself. Do the same whenever the record type is loaded when the literal
;; is read, which is the JVM's own precondition: the literal is then a record
;; value, and the analyzer compiles a record value as a constant (a quoted one,
;; literals.clj emit-quoted-record). Anything else keeps the constructor-call
;; form below, which is right for an unquoted literal: the build's scan reads
;; before any namespace is loaded, a deftype has no map->T to rebuild a constant
;; from, and a field holding a literal of a type not loaded yet cannot be built.
;; Answers (list record) or #f.
(define (rdr-bound-fn ns name)
  (let ((c (var-cell-lookup ns name)))
    (and c (let ((v (var-cell-root c))) (and (procedure? v) v)))))
(define (rdr-holds-ctor-call? v)
  (cond ((rdr-ctor-call? v) #t)
        ((pvec? v) (exists rdr-holds-ctor-call? (vector->list (pvec-v v))))
        ((pmap? v) (pmap-fold v (lambda (k x a) (or a (rdr-holds-ctor-call? k)
                                                      (rdr-holds-ctor-call? x)))
                              #f))
        ((cseq? v) (exists rdr-holds-ctor-call? (seq->list v)))
        (else #f)))
(define (rdr-record-literal-value cls form)
  (and (not (rdr-scan-mode)) (not (rdr-edn-mode))
       (not (rdr-holds-ctor-call? form))
       (host-class-known? cls)
       (begin
         (when (rdr-map-form? form) (rdr-record-check-keys form))
         (list (rdr-construct cls (rdr-form->data form))))))
;; The instance of the class CLS that the value V of a literal makes, as CtorReader does:
;; a vector goes through the constructor of that many arguments, any class's
;; (#java.util.Date[0] is a Date), and a map, a record too, through the static create,
;; which only a record has.
(define (rdr-construct cls v)
  (define (refuse class msg) (jolt-throw (jolt-host-throwable class msg)))
  (cond
    ((not (host-class-known? cls)) (refuse "java.lang.ClassNotFoundException" cls))
    ((pvec? v)
     (let* ((vals (vector->list (pvec-v v))) (n (length vals)) (ctor (host-ctor-for cls n)))
       (if ctor
           (rdr-call-program (lambda () (apply ctor vals)))
           (refuse "java.lang.RuntimeException"
                   (string-append "Unexpected number of constructor arguments to class "
                                  (jch-jvm-spelling cls) ": got " (number->string n))))))
    ((jolt-map? v)
     (let-values (((ns simple) (rdr-class-parts cls)))
       (let ((mapf (rdr-bound-fn ns (string-append "map->" simple))))
         (if mapf
             (rdr-call-program (lambda () (mapf v)))
             (refuse "java.lang.IllegalArgumentException"
                     "No matching method create found taking 1 args")))))
    (else (rdr-unreadable-record cls))))
(define (rdr-unreadable-record cls)
  (jolt-throw (jolt-host-throwable "java.lang.RuntimeException"
                (string-append "Unreadable constructor form starting with \"#" (jch-jvm-spelling cls) "\""))))
(define (rdr-class-parts cls)
  (let ((di (rdr-string-rindex-char cls #\.)))
    (values (substring cls 0 di) (substring cls (fx+ di 1) (string-length cls)))))

;; A record literal's keys are keywords: CtorReader refuses any other key
;; before it builds anything, where map->T would take "a" as an extra key.
(define (rdr-record-check-keys form)
  (let loop ((kv (or (rdr-map-order-ref form) '())))
    (when (pair? kv)
      (unless (keyword? (car kv))
        (jolt-throw (jolt-host-throwable "java.lang.RuntimeException"
                     (string-append "Unreadable defrecord form: key must be of type clojure.lang.Keyword, got "
                                    (jolt-str-piece (car kv))))))
      (when (pair? (cdr kv)) (loop (cddr kv))))))

;; #a.b.C{..} -> (a.b/map->C {:keys (datafy vals)...})
;; #a.b.C[..] -> (a.b/->C  (datafy val)...).  The factory call compiles like any
;; invoke; defrecord interns map->C/->C in the type's ns.
(define (rdr-record-ctor-form tok form)
  ;; The JVM's reader resolves the CLASS the literal names, and the JVM spelling
  ;; of a type in a dashed namespace is munged (#my_app.core.Foo{…} — what the
  ;; JVM printed it as). The class graph maps that back to the registered name,
  ;; whose namespace holds the factory; a name it does not know (the type's ns
  ;; not loaded yet) is taken as written.
  (let ((cls (or (jch-registered-name tok) tok)))
    ;; code may come to have the class before it runs; data is refused here, as on the JVM
    (when (and (rdr-data-read) (not (rdr-data-pos)) (not (host-class-known? cls))) (rdr-class-named cls))
    (let-values (((value) (rdr-record-literal-value cls form))
                 ((ns simple) (rdr-class-parts cls)))
      (cond
        (value (car value))
        ((rdr-map-form? form)
         (unless (rdr-scan-mode) (rdr-record-check-keys form))
         (rdr-mark-ctor-form
          (jolt-list (jolt-symbol ns (string-append "map->" simple))
                     (rdr-datafy form))))
        ((pvec? form)
         (rdr-mark-ctor-form
          (apply jolt-list (jolt-symbol ns (string-append "->" simple))
                 (map-flat rdr-datafy (vector->list (pvec-v form))))))
        ((or (rdr-scan-mode) (host-class-known? cls)) (rdr-unreadable-record cls))
        (else (rdr-class-named cls))))))

;; #:ns{…} namespaced map literal: a bare keyword/symbol key gets `ns`, a `:_/x`
;; key is un-namespaced, an already-qualified key stays. #::{…} uses the current
;; ns; #::alias{…} resolves the alias.
(define (rdr-nsmap-key mapns k)
  (cond
    ((keyword? k)
     (let ((kns (keyword-t-ns k)) (kn (keyword-t-name k)))
       (cond ((and (string? kns) (string=? kns "_")) (keyword #f kn))
             (kns k)
             (else (keyword mapns kn)))))
    ((symbol-t? k)
     (let ((kns (symbol-t-ns k)) (kn (symbol-t-name k)))
       (cond ((and (string? kns) (string=? kns "_")) (jolt-symbol #f kn))
             (kns k)
             (else (jolt-symbol mapns kn)))))
    ;; what a data reader is still to make
    ((rdr-tagged-form? k) (rdr-copied-tag k (jolt-assoc1 k rdr-kw-map-ns mapns)))
    (else k)))
;; V, made of the tagged form X, as the key that X is.
(define (rdr-tagged-value x v)
  (let ((mapns (jolt-get x rdr-kw-map-ns)))
    (if (jolt-nil? mapns) v (rdr-nsmap-key mapns v))))
(define (rdr-nsmap-kvs mapns es)
  (cond ((null? es) '())
        ((null? (cdr es)) es)
        (else (cons (rdr-nsmap-key mapns (car es))
                    (cons (cadr es) (rdr-nsmap-kvs mapns (cddr es)))))))
;; Run any data readers inside X (or its metadata) when X is read directly as a
;; tag, map namespace, or ## symbolic name rather than kept as a form. During a
;; speculative stream look (rdr-look), put it off and answer FALLBACK so the look
;; defers user code until the whole form has arrived.
(define rdr-later-sym (jolt-symbol #f " jolt.later "))
(define (rdr-settle-head x fallback)
  (cond
    ((rdr-keep-tags) x)
    ((and (symbol-t? x) (not (pmap? (symbol-t-meta x)))) x)
    ((rdr-settled? x) x)
    ((or (rdr-scan-mode) (rdr-put-off)) fallback)
    (else (rdr-form->data x))))
;; #:ns{…}, #::alias{…} and #::{…}, I just past the first colon. LispReader's reads the
;; namespace as a form like any other, and judges it once it has seen the { of the map.
;; Blank text or a { where the namespace would be is none at all, which #:: alone goes without.
(define (rdr-read-ns-map s i end)
  (let* ((auto? (and (< i end) (char=? (string-ref s i) #\:)))
         (i (if auto? (+ i 1) i))
         (blank? (and (< i end) (rdr-ws? (string-ref s i))))
         (none? (or blank? (and (< i end) (char=? (string-ref s i) #\{))))
         (nowhere "Namespaced map must specify a namespace"))
    (when (and blank? (not auto?)) (rdr-error-at s i i #t nowhere))
    (let*-values (((ns j pending) (if none? (values jolt-nil i '()) (rdr-take-form s i i end '())))
                  ((ns) (if none? ns (begin (rdr-note-discard! ns) (rdr-settle-head ns rdr-later-sym)))))
      (rdr-read-nsmap-body s j end (if blank? nowhere "Namespaced map must specify a map") pending
        (lambda (k)
          (cond
            ((and auto? (jolt-nil? ns)) (rdr-current-ns s i))
            ((not (and (symbol-t? ns) (not (symbol-t-ns ns)))) (rdr-bad-map-ns s i k #f ns))
            ((not auto?) (symbol-t-name ns))
            ((eq? ns rdr-later-sym) (symbol-t-name ns))
            ((let ((r (rdr-resolver)) (nm (symbol-t-name ns)))
               (if r (rdr-resolver-alias r nm) (chez-resolve-alias (chez-current-ns) nm))))
            ;; a scan reads a file's forms before its ns form has made the aliases, and
            ;; looks at no key
            ((rdr-scan-mode) (symbol-t-name ns))
            (else (rdr-error-at s i k #f (string-append "Unknown auto-resolved namespace alias: "
                                                        (symbol-t-name ns))))))))))
;; EdnReader's judges the namespace, which it has to have, before it looks for the map.
(define (rdr-read-edn-ns-map s i end)
  (let-values (((ns j) (rdr-read-form s i end)))
    (when (rdr-eof? ns) (rdr-missing-form s i j))
    (let ((ns (rdr-settle-head ns rdr-later-sym)))
      (unless (and (symbol-t? ns) (not (symbol-t-ns ns))) (rdr-bad-map-ns s i j 'token ns))
      (rdr-read-nsmap-body s j end "Namespaced map must specify a map" '()
                           (lambda (k) (symbol-t-name ns))))))
(define (rdr-bad-map-ns s i j peek? ns)
  (rdr-error-at s i j peek? (string-append "Namespaced map must specify a valid namespace: "
                                            (java-string-of (rdr-form->data ns)))))
;; The map that starts at J, or past the blank text there, FORMS its first entries. (NS-OF
;; k) answers the namespace of its keys, K the place past its {.
(define (rdr-read-nsmap-body s j end missing forms ns-of)
  (let ((k (let skip ((k j)) (if (and (< k end) (rdr-ws? (string-ref s k))) (skip (+ k 1)) k))))
    (unless (and (< k end) (char=? (string-ref s k) #\{))
      (rdr-error-at s k (+ k 1) (>= k end) missing))
    (let*-values (((ns) (ns-of (+ k 1)))
                  ((more next) (rdr-read-seq s (+ k 1) end #\}))
                  ((es) (append forms more)))
      (when (and (not (rdr-scan-mode)) (odd? (length es)))
        (rdr-error-at s k next #f "Namespaced map literal must contain an even number of forms"))
      (values (rdr-at s k next (lambda () (rdr-make-map (rdr-nsmap-kvs ns es)))) next))))
;; The current namespace, or the one *reader-resolver* says is, whose .name LispReader reads.
(define (rdr-current-ns s i)
  (let ((r (rdr-resolver)))
    (if r
        (or (rdr-resolver-current-ns r)
            (rdr-error-class s i "java.lang.NullPointerException" (keyword "read" "invalid-syntax")
                             "Cannot read field \"name\" because the return value of \"clojure.lang.LispReader$Resolver.currentNS()\" is null"))
        (chez-current-ns))))

;; *read-eval* gate for #= — the cell is captured lazily (the var is def'd
;; after this file loads) and the value read per use, so a
;; (binding [*read-eval* false] (read-string ...)) holds.
(define rdr-read-eval-cell #f)
(define (rdr-read-eval)
  (unless rdr-read-eval-cell
    (set! rdr-read-eval-cell (jolt-var "clojure.core" "*read-eval*")))
  (jolt-var-get rdr-read-eval-cell))
(define rdr-disallow-read-eval (sa-make-fresh-parameter #f))
(define (rdr-read-eval?) (and (not (rdr-disallow-read-eval)) (jolt-truthy? (rdr-read-eval))))
;; Asked by read and read-string before they take anything: :unknown refuses every read.
;; A load and a REPL's reads bind the var to true over it, and clojure.edn never asks.
(define rdr-kw-unknown (keyword #f "unknown"))
(define (rdr-check-read-eval)
  (when (eq? (rdr-read-eval) rdr-kw-unknown)
    (rdr-error-here* "java.lang.RuntimeException" (keyword "read" "invalid-syntax")
                     "Reading disallowed - *read-eval* bound to :unknown")))
;; What #=FORM reads as, as LispReader's EvalReader has it, I the index of the =. A symbol
;; is the class of that name. A list calls what its head names with the forms after it as
;; they were read, which are not evaluated: a static method (pkg.Class/member …), a
;; constructor (pkg.Class. …) or a var; (var ns/name) is the var itself.
(define (rdr-eval-value s i form)
  (define (symbol x) (unless (symbol-t? x)
                       (jolt-cast-throw x "clojure.lang.Symbol"
                                        (jolt-null-invoke "clojure.lang.Symbol.equals(Object)" "fs")))
                     x)
  (define (refuse class msg) (rdr-raise s i class (keyword "read" "invalid-syntax") msg))
  (cond
    ((symbol-t? form) (rdr-class-named (jolt-str-piece form)))
    ((or (cseq? form) (empty-list-t? form))
     (let* ((items (seq->list form))
            (head (symbol (if (null? items) jolt-nil (car items))))
            (ns (and (string? (symbol-t-ns head)) (symbol-t-ns head)))
            (name (symbol-t-name head)) (end (fx- (string-length name) 1))
            (args (map-flat rdr-form->data (cdr items))))
       (cond
         ((and (not ns) (string=? name "var"))
          (let ((v (symbol (if (null? args) jolt-nil (car args)))))
            (unless (string? (symbol-t-ns v))
              (throw-jvm 'NullPointerException (jolt-null-invoke "String.hashCode()" "this.name")))
            (jolt-var (symbol-t-ns v) (symbol-t-name v))))
         ((char=? (string-ref name end) #\.)
          (let ((cls (substring name 0 end)))
            ;; a fn's own class, which *print-dup* writes, is one host-new alone knows
            (unless (rdr-string-rindex-char cls #\$) (rdr-class-named cls))
            (rdr-call-program (lambda () (apply host-new cls args)))))
         ((and ns (not (chez-resolve-alias (chez-current-ns) ns)) (not (chez-ns-exists? ns)))
          (rdr-class-named ns)
          (rdr-call-program (lambda () (apply host-static-call ns name args))))
         (else
          (let ((v (jolt-resolve-1 head)))
            (when (or (jolt-nil? v) (ns-cell-class-mapping? v))
              (refuse "java.lang.RuntimeException" (string-append "Can't resolve " (jolt-str-piece head))))
            (rdr-call-program (lambda () (apply jolt-invoke v args))))))))
    (else (refuse "java.lang.IllegalArgumentException" "Unsupported #= form"))))
;; The class of the name NM, as Class.forName has it: a full name, of a class there is.
(define (rdr-class-named nm)
  (if (and (rdr-string-rindex-char nm #\.) (or (host-class-known? nm) (jch-registered-name nm)))
      (jolt-class-for nm)
      (jolt-throw (jolt-host-throwable "java.lang.ClassNotFoundException" nm))))

;; *suppress-read*: LispReader's CtorReader answers a TaggedLiteral for every
;; #sym form while it is set, a record literal included, so a tool that reads
;; source without loading it (clj-reload, jolt.reload) is not refused a
;; #my.Rec{…} it never meant to construct.
(define rdr-suppress-read-cell #f)
(define (rdr-suppress-read?)
  (unless rdr-suppress-read-cell
    (set! rdr-suppress-read-cell (jolt-var "clojure.core" "*suppress-read*")))
  (let ((v (jolt-var-get rdr-suppress-read-cell)))
    (and v (not (jolt-nil? v)) (not (eq? v #f)))))

;; *reader-resolver*: a clojure.lang.LispReader$Resolver reify. While one is
;; bound, auto-resolved keywords and #:: maps ask it for the namespace instead
;; of the current ns and its aliases, as LispReader does — currentNS for ::k
;; and #::{}, resolveAlias for ::a/k and #::a{}, nil from resolveAlias being an
;; unknown alias. Never consulted in edn mode, which has no :: at all.
;; Syntax-quote does not consult it (the JVM's resolveVar/resolveClass arms).
(define rdr-resolver-cell #f)
(define (rdr-resolver)
  (and (not (rdr-edn-mode))
       (begin
         (unless rdr-resolver-cell
           (set! rdr-resolver-cell (jolt-var "clojure.core" "*reader-resolver*")))
         (let ((v (jolt-var-get rdr-resolver-cell)))
           (and v (not (jolt-nil? v)) v)))))
(define (rdr-resolver-call r method . args)
  (let ((m (reify-method-ref r method)))
    (unless m
      (rdr-error-here* "java.lang.RuntimeException" (keyword "read" "invalid-syntax")
                       (string-append "*reader-resolver* does not implement " method)))
    (rdr-call-program (lambda () (apply jolt-invoke m r args)))))
;; the namespace NAME the resolver answered, #f for nil
(define (rdr-resolver-ns v) (and (symbol-t? v) (symbol-t-name v)))
(define (rdr-resolver-current-ns r) (rdr-resolver-ns (rdr-resolver-call r "currentNS")))
(define (rdr-resolver-alias r alias)
  (rdr-resolver-ns (rdr-resolver-call r "resolveAlias" (jolt-symbol #f alias))))

;; --- user reader macros -----------------------------------------------------
;; Clojure's dispatch table is closed: after a `#`, the reader claims a fixed set
;; of characters, a letter starts a data-reader tag, and everything else is a read
;; error ("No dispatch macro for: $"). jolt owns its reader, so the punctuation
;; half of that table is open here — a program registers a reader for one
;; character and `#<c>` from then on reads through it. It is the seam the two
;; things Clojure never shipped both need: string interpolation (`#$"…"` below)
;; and user-defined reader macros. See stdlib/jolt/reader.clj.
;;
;; Two tiers, the same shape as jolt.host/extend-class!:
;;   form tier  (fn [form]) -> form         the next form is read normally and the
;;                                          registered fn rewrites it
;;   raw  tier  (fn [src i]) -> [form j]    the fn reads the SOURCE itself, from
;;                                          index i, and says where it stopped
;; The raw tier is for a literal whose body is not Clojure data (a raw string, a
;; heredoc); the form tier covers everything else. Either way a registration is
;; a runtime call and jolt reads a file one top-level form at a time, so a file
;; can register a macro and use it below — and `jolt build` loads the app from
;; source before it scans it, so a build reads what a run reads.
;;
;; A character the reader itself claims can never be registered, and neither can
;; a letter or a digit — those begin a data-reader tag, so a `#s` reader would
;; silently swallow every `#some/tag`. Registration throws on both rather than
;; shadowing.
;;
;; The table is an immutable alist swapped whole under a mutex. Reads happen on
;; every `#` in every file jolt reads and take no lock: a reader sees either the
;; old list or the new one, where a Chez hashtable read while another thread
;; writes it faults in the collector.
(define rdr-dispatch-mu (make-mutex))
(define rdr-dispatch-macros '())        ; ((char raw? . fn) …) — swapped, never mutated

(define (rdr-dispatch-macro-ref c)
  (let ((tbl rdr-dispatch-macros))      ; one read of the pointer, then work off it
    (and (pair? tbl) (assv c tbl))))

;; the characters rdr-read-dispatch handles itself, above the registry clause
(define rdr-dispatch-builtins '(#\{ #\( #\" #\_ #\! #\' #\^ #\# #\= #\? #\:))
(define (rdr-dispatch-char-ok? c)
  (and (char? c)
       (not (memv c rdr-dispatch-builtins))
       (not (char-alphabetic? c))       ; a data-reader tag's first character
       (not (char-numeric? c))
       (not (rdr-ws? c))                ; whitespace and the comma the reader skips
       (not (memv c '(#\; #\\ #\) #\] #\}))))) ; comment, char literal, closers

(define (rdr-dispatch-reject c why)
  (jolt-throw (jolt-ex-info (string-append "cannot register a reader macro on #"
                                           (if (char? c) (string c) (jolt-pr-str c))
                                           ": " why)
                            (jolt-hash-map (keyword #f "char") c))))

(define (rdr-set-dispatch-macro! c fn raw?)
  (unless (char? c) (rdr-dispatch-reject c "not a character"))
  (when (memv c rdr-dispatch-builtins) (rdr-dispatch-reject c "the reader claims it"))
  (unless (rdr-dispatch-char-ok? c)
    (rdr-dispatch-reject c "only punctuation can carry one (a letter or digit starts a #tag)"))
  (unless (procedure? fn)
    (jolt-throw (jolt-ex-info "a reader macro must be a function" (jolt-hash-map))))
  (jolt-with-mutex rdr-dispatch-mu
    (set! rdr-dispatch-macros
          (cons (cons c (cons (and (jolt-truthy? raw?) #t) fn))
                (filter (lambda (e) (not (eqv? (car e) c))) rdr-dispatch-macros))))
  jolt-nil)

(define (rdr-remove-dispatch-macro! c)
  (jolt-with-mutex rdr-dispatch-mu
    (set! rdr-dispatch-macros (filter (lambda (e) (not (eqv? (car e) c))) rdr-dispatch-macros)))
  jolt-nil)

;; {char fn} of what is registered — the tier is not in it: a caller re-registers
;; with the tier it wants rather than reading one back out.
(define (rdr-dispatch-macro-map)
  (let loop ((es rdr-dispatch-macros) (acc '()))
    (if (null? es)
        (apply jolt-hash-map acc)
        (loop (cdr es) (cons (caar es) (cons (cddr (car es)) acc))))))

;; Apply a registered reader macro. i points AT the dispatch character.
(define (rdr-apply-dispatch-macro entry s i end)
  (let ((c (car entry)) (raw? (cadr entry)) (fn (cddr entry)))
    (if raw?
        (let ((res (jolt-invoke fn s (+ i 1))))
          (unless (and (pvec? res) (= 2 (vector-length (pvec-v res))))
            (rdr-error s i (string-append "reader macro #" (string c)
                                          " must return [form end-index]")))
          (let ((j (vector-ref (pvec-v res) 1)))
            ;; the index has to move forward and stay inside the input, or the
            ;; read loop above either spins on the same character forever or
            ;; indexes past the end of the string.
            (unless (and (integer? j) (exact? j) (>= j (+ i 1)) (<= j end))
              (rdr-error s i (string-append "reader macro #" (string c)
                                            " returned an out-of-range end-index: "
                                            (jolt-pr-str j))))
            (values (vector-ref (pvec-v res) 0) j)))
        (let-values (((form j pending) (rdr-take-form s i (+ i 1) end '())))
          (rdr-made (if (eq? fn rdr-interpolate) ; this reader's own, under the read's options
                        (rdr-interpolate form)
                        (or (rdr-put-off) (rdr-call-program (lambda () (jolt-invoke fn form)))))
                    j pending)))))

;; --- #$"…" — string interpolation -------------------------------------------
;; clojure.core.strint's ~{form} / ~(form) markers, applied to a string LITERAL
;; at read time:
;;
;;   #$"a ~{x} b ~(inc x)"  ->  (clojure.core/str "a " x " b " (inc x))
;;
;; A string with no marker reads as itself, so #$"plain" IS "plain" and costs
;; nothing at runtime. A `~` that is not followed by `{` or `(` is literal, as in
;; strint; a literal `~{` is written `~{"~{"}`.
;;
;; This is registered through the table above rather than wired into
;; rdr-read-dispatch directly, so (jolt.reader/dispatch-macros) lists it and
;; jolt.reader/remove-dispatch-macro! takes it back off like any other.
(define (rdr-interp-error msg str)
  (jolt-throw (jolt-ex-info (string-append msg ": " (jolt-pr-str str)) (jolt-hash-map))))

(define (rdr-interp-parts str)
  (let ((n (string-length str)))
    (let loop ((i 0) (lit '()) (parts '()))
      (let ((flush (lambda (ps) (if (null? lit) ps (cons (list->string (reverse lit)) ps)))))
        (cond
          ((>= i n) (reverse (flush parts)))
          ((and (char=? (string-ref str i) #\~) (< (+ i 1) n)
                (memv (string-ref str (+ i 1)) '(#\{ #\()))
           (let ((brace? (char=? (string-ref str (+ i 1)) #\{)))
             ;; ~{x} delimits the form with the brace; ~(f x) IS the form, so the
             ;; read starts on the paren and consumes its own closer.
             (let-values (((form j) (parameterize ((rdr-suppress-pos #t))
                                      (rdr-read-form str (if brace? (+ i 2) (+ i 1)) n))))
               (when (rdr-eof? form)
                 (rdr-interp-error "EOF in an interpolated form" str))
               (when (rdr-splice-t? form)
                 (rdr-interp-error "a #?@ in an interpolated form" str))
               (let ((k (if brace?
                            (let ((k (rdr-skip-ws str j n)))
                              (unless (and (< k n) (char=? (string-ref str k) #\}))
                                (rdr-interp-error "unterminated ~{…} in an interpolated string" str))
                              (+ k 1))
                            j)))
                 (loop k '() (cons form (flush parts)))))))
          (else (loop (+ i 1) (cons (string-ref str i) lit) parts)))))))

(define (rdr-interp-check! str)
  (unless (string? str)
    (jolt-throw (jolt-ex-info (string-append "string interpolation reads a string literal, got "
                                             (jolt-pr-str str))
                              (jolt-hash-map)))))

;; the literal-and-form parts, in source order — what clojure.core.strint's <<
;; splices into its own (str …) so the macro and the reader macro share one
;; implementation of the ~{} / ~() grammar.
(define (rdr-interpolate-parts str)
  (rdr-interp-check! str)
  (apply jolt-vector (rdr-interp-parts str)))

(define (rdr-interpolate str)
  (rdr-interp-check! str)
  (let ((parts (rdr-interp-parts str)))
    (cond
      ((null? parts) "")
      ((and (null? (cdr parts)) (string? (car parts))) (car parts))
      (else (apply jolt-list (jolt-symbol "clojure.core" "str") parts)))))

(rdr-set-dispatch-macro! #\$ rdr-interpolate #f)

;; EDN's dispatch table is CLOSED, and much smaller than the source reader's:
;; #{ #_ #^ #< #: ## and a tagged literal (#name, a LETTER) are all of it. Every
;; character the clojure reader adds on top — #( #" #' #? #! #= and any macro a
;; library registered — is "No dispatch macro for: X" there. One gate rather than
;; a guard per arm, so a dispatch character added later is refused in edn by
;; default instead of leaking in unnoticed (#905 was this, one arm at a time).
(define (rdr-edn-dispatch-char? c)
  (or (memv c '(#\{ #\_ #\^ #\< #\: #\#))
      (char-alphabetic? c)))

(define (rdr-read-dispatch s i end)      ; i points just past the '#'
  (when (>= i end) (rdr-eof-error s i "EOF while reading character"))
  (let ((c (string-ref s i)))
    (when (and (rdr-edn-mode) (not (rdr-edn-dispatch-char? c)))
      (rdr-error-at s i (+ i 1) #f (string-append "No dispatch macro for: " (string c))))
    (cond
      ((char=? c #\{)                    ; #{...} set
       (let-values (((elems j) (rdr-read-seq s (+ i 1) end #\})))
         ;; i is the literal's own start, which is the only place that knows it:
         ;; rdr-make-set takes elements, not source, and is shared with the #(…)
         ;; rewriter, which has none. See rdr-at.
         (values (rdr-at s i j (lambda () (rdr-make-set elems))) j)))
      ((char=? c #\()                    ; #(...) anonymous fn shorthand
       (rdr-read-anon-fn s i end))
      ((char=? c #\")                    ; #"..." -> a regex VALUE (Clojure parity:
       ;; the reader constructs the Pattern, so a macro gets a regex, not a form).
       ;; The analyzer compiles a regex value to the same :regex IR leaf via its
       ;; source string.
       (let-values (((src j) (rdr-read-regex s (+ i 1) end)))
         (rdr-stop-at! s j #f)           ; the pattern may not compile
         (values (rdr-literal-at s (- i 1) (keyword "read" "invalid-regex")
                                 (lambda () (jolt-re-pattern src)))
                 j)))
      ((char=? c #\_)                    ; #_ discard the next form
        (let-values (((d j pending) (rdr-take-form s i (+ i 1) end '())))
          ;; what is discarded is read like the rest: its tags' readers run, and what they
          ;; refuse throws
          (when (and (rdr-data-read) (not (rdr-settled? d)) (not (rdr-put-off))) (rdr-form->data d))
          (rdr-note-discard! d)
          (cond ((pair? pending) (rdr-made rdr-eof j pending))
                (else (rdr-pass! s (- i 1) j)
                      (rdr-read-form s j end)))))
       ((char=? c #\!)                    ; #! shebang line comment — skip to EOL
        ;; a clojure-reader extension only; the edn gate above rejects it there
        (let eol ((j (+ i 1)))
          (if (or (>= j end) (char=? (string-ref s j) #\newline)
                  (char=? (string-ref s j) #\return))
              (rdr-read-form s j end)
              (eol (+ j 1)))))
      ((char=? c #\<)                    ; #<…> is unreadable by construction: it is
       ;; what a Java toString prints, and neither reader will take it back.
       ;; Reported as the tagged literal "#<" running to EOF before.
       (rdr-error-at s i (+ i 1) #f "Unreadable form"))
      ((char=? c #\')                    ; #'x var-quote -> (var x)
       (rdr-wrap s (+ i 1) end (jolt-symbol #f "var")))
      ((char=? c #\^)                    ; #^meta — deprecated metadata syntax = ^meta
       (rdr-read-caret s (fx- i 1) (rdr-caret-pos s i) (+ i 1) end))
      ((char=? c #\#)                    ; ## symbolic value: ##Inf / ##-Inf / ##NaN
       ;; the reference reads a whole FORM here, so what follows ## may be any
       ;; form, and only a symbol can name a symbolic value
       (let*-values (((o j pending) (rdr-take-form s (- i 1) (+ i 1) end '()))
                     ((o) (begin (rdr-note-discard! o) (rdr-settle-head o (jolt-symbol #f "Inf")))))
         (let ((name (and (symbol-t? o) (not (symbol-t-ns o)) (symbol-t-name o))))
           (rdr-made
             (cond ((equal? name "Inf") +inf.0)
                   ((equal? name "-Inf") -inf.0)
                   ((equal? name "NaN") +nan.0)
                   ((symbol-t? o)
                    (rdr-error-at s (+ i 1) j 'token (string-append "Unknown symbolic value: ##"
                                                        (jolt-str-render-one o))))
                   (else
                    (rdr-error-at s (+ i 1) j 'token (string-append "Invalid token: ##"
                                                        (jolt-str-piece o)))))
             j pending))))
      ((char=? c #\=)                    ; #=form, for its value (rdr-eval-value)
       ;; EDN has no = dispatch; the gate above rejects it there.
       (unless (rdr-read-eval?)
         (rdr-error-at s i (+ i 1) #f "EvalReader not allowed when *read-eval* is false."))
       (let-values (((form j pending) (rdr-take-form s i (+ i 1) end '())))
         (rdr-made (or (rdr-put-off)
                       (begin
                         (note-compile-input! #f)
                         (rdr-stop-at! s j 'token)     ; what it calls may throw
                         (rdr-mark-eval-result (rdr-eval-value s i form))))
                   j pending)))
      ;; #?(...) / #?@(...) reader conditional. One with no branch for this
      ;; platform reads as nothing, so the read goes on to the next form, as #_
      ;; does above: LispReader's ConditionalReader answers its no-op marker and
      ;; every caller reads again. Answering end of input instead ended a
      ;; top-level read there: (read-string {:read-cond :allow} "#?(:cljs 2) x")
      ;; threw EOF where the JVM reads x. A collection already skipped it.
      ((char=? c #\?)
       (let-values (((form j) (rdr-read-reader-cond s (+ i 1) end)))
         (if (rdr-eof? form)
             (begin
               (rdr-pass! s (- i 1) j)
               (rdr-read-form s j end))
             (values form j))))
      ((char=? c #\:)                    ; #:ns{...} namespaced map literal
       ((if (rdr-edn-mode) rdr-read-edn-ns-map rdr-read-ns-map) s (+ i 1) end))
      ;; a registered reader macro (see the table above). EDN has a closed
      ;; grammar and no user extension point, so clojure.edn never consults it —
      ;; a #$ there stays the unreadable tag it already was.
      ((and (not (rdr-edn-mode)) (rdr-dispatch-macro-ref c))
       => (lambda (entry) (rdr-apply-dispatch-macro entry s i end)))
      (else                              ; #tag form -> tagged {:tag :#tag :form ...}
       ;; the tag is a form like any other, which has to be a symbol
       (let*-values (((pos) (and (rdr-stamps-pos?)
                                 (let-values (((line col) (rdr-form-line-col s (- i 1))))
                                   (cons line col))))
                     ((raw-tag j pending) (rdr-take-form s i i end '()))
                     ((tag-from-reader?) (not (symbol-t? raw-tag)))
                     ((tag) (if tag-from-reader?
                                (begin
                                  (rdr-note-discard! raw-tag)
                                  (rdr-settle-head raw-tag rdr-later-sym))
                                raw-tag)))
         (unless (symbol-t? tag) (rdr-error-at s i j 'token "Reader tag must be a symbol"))
         (let-values (((form k pending) (rdr-take-form s j j end pending)))
           (rdr-made (rdr-tagged s i k pos tag form tag-from-reader?) k pending)))))))
;; The FORM ending at K under TAG, whose # stood at POS and before I.
(define (rdr-tagged s i k pos tag form tag-settled?)
  (cond
    ((rdr-keep-tags) (jolt-tagged-literal (if tag-settled? tag (rdr-form->data tag)) (rdr-form->data form)))
    ;; #ns.Type{..}/[..], a record literal. EDN passes dotted tags to its data readers
    ;; just like any other tag.
    ((and (rdr-record-tag? tag) (not (rdr-edn-mode)) (not (rdr-suppress-read?)))
     (unless tag-settled? (rdr-note-discard! tag))
     (let ((settled (if tag-settled? tag (rdr-settle-head tag rdr-later-sym))))
       (if (eq? settled rdr-later-sym)
           rdr-later-sym
           (begin
             ;; It runs the type's factory, so it is code execution at read time and the JVM's
             ;; CtorReader refuses it under *read-eval* false, as #= is.
             (unless (rdr-read-eval?)
               (rdr-error-at s i k 'token "Record construction syntax can only be used when *read-eval* == true"))
             (or (rdr-put-off)
                 (begin
                   (rdr-stop-at! s k 'token)
                   (rdr-record-ctor-form (jolt-str-piece tag) form)))))))
    (else
     (let* ((name (jolt-str-piece tag))
            (tm (symbol-t-meta tag))
            (x (rdr-make-tagged (keyword #f (string-append "#" name)) form))
            (x (if (rdr-tag-needs-sym? tag)
                   (jolt-assoc1 x rdr-kw-tag-sym (if (pmap? tm) (symbol-t-with-meta tag jolt-nil) tag))
                   x))
            (x (if (pmap? tm)
                   (let ((x (jolt-assoc1 x rdr-kw-tag-meta tm)))
                     (if tag-settled? (jolt-assoc1 x rdr-kw-tag-meta-settled #t) x))
                   x)))
       (when (and pos (member name '("inst" "uuid"))) (rdr-literal-pos-set! x pos))
       (rdr-note-tag! s x k)))))

;; regex literal source: raw chars to the closing quote; \" is an escaped quote,
;; every other backslash sequence is kept verbatim (regex engine semantics).
(define (rdr-read-regex s i end)
  (let loop ((i i) (acc '()))
    (when (>= i end) (rdr-eof-error s i "EOF while reading regex"))
    (let ((c (string-ref s i)))
      (cond
        ((char=? c #\") (values (list->string (reverse acc)) (+ i 1)))
        ;; \" delimits without ending the literal, and the pattern SOURCE keeps
        ;; the backslash — (pr-str #"a\"b") round-trips as #"a\"b" like the JVM.
        ((char=? c #\\)
         (when (>= (+ i 1) end) (rdr-eof-error s i "EOF while reading regex"))
         (let-values (((c j) (rdr-literal-char s (+ i 1) end))) (loop j (cons c (cons #\\ acc)))))
        (else (let-values (((c j) (rdr-literal-char s i end))) (loop j (cons c acc))))))))

;; --- keyword ----------------------------------------------------------------
(define (rdr-read-keyword s i end start) ; i points just past the leading ':',
                                         ; start at the ':' itself
  ;; ::kw is auto-resolved against the current ns: ::name -> current-ns/name,
  ;; ::alias/name -> the alias's target ns / name (Clojure's reader semantics).
  (let ((auto? (and (< i end) (char=? (string-ref s i) #\:))))
    (let ((i (if auto? (+ i 1) i)))
      (let-values (((tok j) (rdr-read-token s i end)))
        (let ((len (string-length tok)))
          ;; ":" and "::" alone, a leading or trailing slash (a name of exactly
          ;; "/" is fine, :ns//), a token that STARTS with ':' (:::foo — the
          ;; leading colon(s) are already consumed, and a keyword name can't begin
          ;; with a colon, though :foo:bar is fine mid-name), the colon shapes
          ;; rdr-colon-invalid? names (:abc:, :a::b, :a:/b), or an auto-resolved
          ;; keyword in edn (no resolution context) are invalid tokens.
          (when (or (= len 0)
                    (char=? (string-ref tok 0) #\:)
                    (rdr-colon-invalid? (string-append (if auto? "::" ":") tok))
                    (rdr-digit-name? tok)
                    (and (> len 1) (char=? (string-ref tok 0) #\/))
                    (and (> len 1) (char=? (string-ref tok (- len 1)) #\/)
                         (not (and (> len 2) (char=? (string-ref tok (- len 2)) #\/)))))
            (rdr-invalid-token s start (string-append (if auto? "::" ":") tok)))
          (when (and auto? (rdr-edn-mode))
            (rdr-invalid-token s start (string-append "::" tok))))
        (let-values (((ns name) (rdr-sym-parts tok)))
          (if auto?
              (let* ((r (rdr-resolver))
                     (rns (if (string? ns)
                              (let ((a (if r (rdr-resolver-alias r ns)
                                           (chez-resolve-alias (chez-current-ns) ns))))
                                (cond (a a)
                                      ((rdr-scan-mode) ns)
                                      (else (rdr-invalid-token s start (string-append "::" tok)))))
                              ;; a resolver answering nil for currentNS leaves
                              ;; ::k unresolvable, as LispReader has it
                              (if r
                                  (or (rdr-resolver-current-ns r)
                                      (rdr-invalid-token s start (string-append "::" tok)))
                                  (chez-current-ns)))))
                (values (keyword rns name) j))
              (values (keyword ns name) j)))))))

;; --- the main dispatch ------------------------------------------------------
;; Returns (values form j). form is rdr-eof at end-of-input or at an unconsumed
;; close delimiter (read-seq consumes the close itself).
(define (rdr-read-form s i end)
  (let ((i (rdr-skip-ws s i end)))
    (if (>= i end)
        (values rdr-eof i)
        (let ((c (string-ref s i)))
          (cond
            ;; The position is taken BEFORE the children are read. rdr-line-col-at's
            ;; cursor only walks forward, and the children ask for later indices, so
            ;; asking afterwards sent it back to the start of the string on every
            ;; list holding a list: quadratic over any real source file.
            ((char=? c #\()
             (let ((pos (and (rdr-stamps-pos?)
                             (let-values (((line col) (rdr-form-line-col s i)))
                               (cons line col)))))
               (let-values (((es j) (rdr-read-seq s (+ i 1) end #\))))
                 (let ((lst (apply jolt-list es)))
                   (values (if pos (rdr-attach-pos lst (car pos) (cdr pos)) lst)
                           j)))))
            ((char=? c #\[) (let-values (((es j) (rdr-read-seq s (+ i 1) end #\])))
                              (values (apply jolt-vector es) j)))
            ((char=? c #\{) (let-values (((es j) (rdr-read-seq s (+ i 1) end #\})))
                              (values (rdr-at s i j (lambda () (rdr-make-map es))) j)))
            ((or (char=? c #\)) (char=? c #\]) (char=? c #\}))
             (values rdr-eof i))         ; unconsumed close — read-seq handles it
            ;; No guard around these: each raises positioned from the inside.
            ;; A string literal already reports at the offending escape, and the
            ;; character and keyword readers take i — the sigil's own index — so
            ;; theirs report at the literal. Catching a positionless raise on its
            ;; way out instead would cost a continuation capture per keyword,
            ;; string and character literal read, to serve the one that fails.
            ((char=? c #\") (rdr-read-string-lit s (+ i 1) end))
            ((char=? c #\\) (rdr-read-char s (+ i 1) end i))
            ((char=? c #\:) (rdr-read-keyword s (+ i 1) end i))
            ((char=? c #\#) (rdr-read-dispatch s (+ i 1) end))
            ;; ' is a reader macro in SOURCE only. EdnReader has no quote at all
            ;; and does not terminate a token on it either, so "'foo" there is
            ;; the symbol named 'foo — reading (quote foo) invented a form edn
            ;; cannot express, exactly like the @ ` ~ arm below.
            ((and (char=? c #\') (not (rdr-edn-mode)))
             (rdr-wrap s (+ i 1) end (jolt-symbol #f "quote")))
            ;; EDN, before the three arms below claim these as reader macros:
            ;; ` @ ~ are non-constituent there, and one where a form should start
            ;; is the reference's "Invalid leading character" (see
            ;; rdr-nonconstituent?). Reading it as a deref/quote form instead
            ;; invented a value edn cannot express.
            ((and (rdr-nonconstituent? c) (rdr-edn-mode))
             (rdr-error-class s i "java.lang.RuntimeException"
                              (keyword "read" "invalid-constituent")
                              (string-append "Invalid leading character: " (string c))))
            ;; syntax-quote of a self-evaluating literal collapses to the literal at
            ;; READ time (Clojure's reader), so nested backticks over a literal are
            ;; inert: ``42 reads as 42, ```"meow" as "meow".
            ;;
            ;; The marker is clojure.core-QUALIFIED, for the same reason ~ and ~@
            ;; below are: it is a name jolt invents, and a bare one would reserve
            ;; `syntax-quote` against every program that wants it. The JVM has no
            ;; special form of this name (its reader expands ` outright), so a var
            ;; or local called syntax-quote is legal there and must stay legal here
            ;; — edamame names its own resolver that and :refers it in.
            ((char=? c #\`)
             (let-values (((form j pending) (rdr-take-form s i (+ i 1) end '())))
               (rdr-made (cond ((rdr-sq-literal? form) form)
                               ((or (jolt-nil? form) (boolean? form)) (rdr-rt-list2 (jolt-symbol #f "quote") form))
                               (else (rdr-rt-list2 (jolt-symbol "clojure.core" "syntax-quote") form)))
                         j pending)))
            ((char=? c #\@) (rdr-wrap s (+ i 1) end (jolt-symbol "clojure.core" "deref")))
            ;; ~ / ~@ read as clojure.core/unquote(-splicing), like the JVM reader —
            ;; so code that inspects pattern/template data (core.logic's defne) sees
            ;; the qualified symbol it expects.
            ;; ~ looks at the next character for an @ first, so ~ at the end of
            ;; input is a character EOF on the JVM
            ((and (char=? c #\~) (>= (+ i 1) end))
             (rdr-eof-error s (+ i 1) "EOF while reading character"))
            ((char=? c #\~)
             (if (and (< (+ i 1) end) (char=? (string-ref s (+ i 1)) #\@))
                 (rdr-wrap s (+ i 2) end (jolt-symbol "clojure.core" "unquote-splicing"))
                 (rdr-wrap s (+ i 1) end (jolt-symbol "clojure.core" "unquote"))))
            ((char=? c #\^) (rdr-read-caret s i (rdr-caret-pos s i) (+ i 1) end))
            (else
             (let-values (((tok j) (rdr-read-token-lead s i end)))
               (values (rdr-token->value tok s i) j))))))))

;; wrap the next form in a 2-element RT.list (Cons + 1-elem PersistentList)
(define (rdr-wrap s i end head)
  (let-values (((form j pending) (rdr-take-form s i i end '())))
    (rdr-made (rdr-rt-list2 head form) j pending)))
;; ^meta target, from K past the ^; AT is where it starts, POS its position.
(define (rdr-read-caret s at pos k end)
  (let*-values (((mform j pending) (rdr-take-form s at k end '()))
                ((meta) (rdr-meta-read s at mform j))
                ((target k pending) (rdr-take-form s at j end pending)))
    (rdr-made (rdr-meta-form s at pos meta target k) k pending)))

;; --- form -> data -----------------------------------------------------------
;; read-string/read return DATA, so set literal FORMS ({:jolt/type :jolt/set
;; :value [...]}) become real sets, recursing through maps/vectors/lists. The
;; COMPILER reads via rdr-read-form and keeps the set FORM (the analyzer lowers
;; it), so this conversion runs only on the data seams. Structural sharing keeps
;; identity (and the rdr-map-order entry + metadata) for any branch with no set.
(define (rdr-set-form? x)
  (and (pmap? x) (eq? (jolt-get x rdr-kw-jolt-type) rdr-kw-jolt-set)
       (not (jolt-nil? (jolt-get x rdr-kw-value)))))
(define (rdr-map-form? x)
  (and (pmap? x) (not (rdr-set-form? x)) (not (rdr-tagged-form? x))))

(define (rdr-conv-each xs)         ; (values converted-list changed?)
  (let loop ((xs xs) (acc '()) (changed #f))
    (if (null? xs)
        (values (reverse acc) changed)
        (let ((c (rdr-form->data (car xs))))
          (loop (cdr xs) (cons c acc) (or changed (not (eq? c (car xs)))))))))

;; carry the reader metadata, converting its nested forms too — a set/tagged
;; literal inside a ^{…} map (^{:k #{…}}) must become a value like the rest of
;; the data, not stay the tagged set-form.
;; Only a form the reader built carries reader metadata. A #= result is any
;; value, and a var or an atom answers meta without taking any (IMeta, not IObj):
;; it is handed on as it is.
(define (rdr-meta-carrier? x)
  (or (symbol-t? x) (pvec? x) (pmap? x) (pset? x) (cseq? x) (empty-list-t? x) (jrec? x)))
(define (rdr-carry-meta src dst)
  (let ((m (if (rdr-meta-carrier? src) (jolt-meta src) jolt-nil)))
    (if (jolt-nil? m) dst (jolt-with-meta dst (rdr-form->data m)))))

;; the bare tag SYMBOL for a :#name / :#ns/name reader keyword (strip the leading
;; #, split a qualified tag on the first / past index 0). *default-data-reader-fn* receives it.
(define (rdr-tag->symbol tag)
  (let* ((nm (keyword-t-name tag))
         (bare (if (and (> (string-length nm) 0) (char=? (string-ref nm 0) #\#))
                   (substring nm 1 (string-length nm)) nm))
         (len (string-length bare)))
    (let loop ((i 1))
      (cond ((>= i len) (jolt-symbol #f bare))
            ((char=? (string-ref bare i) #\/)
             (jolt-symbol (substring bare 0 i) (substring bare (+ i 1) len)))
            (else (loop (+ i 1)))))))
;; Does TAG need :tag-sym stored alongside :tag because splitting (str tag) on its
;; first '/' past index 0 would not recover its ns and name (e.g. array-class tags
;; like a/b/3, x//3, or a symbol returned by a nested data reader)?
(define (rdr-tag-needs-sym? tag)
  (let ((sns (symbol-t-ns tag)) (snm (symbol-t-name tag)))
    (if (string? sns)
        (or (fx=? (string-length sns) 0) (and (rdr-string-index-char sns #\/) #t))
        (let ((len (string-length snm)))
          (let loop ((k 1))
            (and (fx<? k len)
                 (or (char=? (string-ref snm k) #\/) (loop (fx+ k 1)))))))))
;; The bare tag symbol for tagged form X: its explicit :tag-sym when stored,
;; else split from its :tag keyword.
(define (rdr-tagged-sym x)
  (let ((ts (jolt-get x rdr-kw-tag-sym)))
    (if (symbol-t? ts) ts (rdr-tag->symbol (jolt-get x rdr-kw-tag)))))
;; The tag symbol for TAG (a symbol or :#... keyword), carrying TM when the tag
;; itself had reader metadata (# ^:m tag ...).
(define (rdr-tag-symbol tag tm)
  (let ((sym (if (symbol-t? tag) tag (rdr-tag->symbol tag))))
    (if (pmap? tm) (symbol-t-with-meta sym tm) sym)))
;; What *data-readers* has for the tag symbol SYM (or keyword :#time/date), or #f.
;; The table's values are vars (loader.ss load-data-readers!), or whatever the program
;; put there; the JVM casts one to IFn and calls it, so callers jolt-invoke what they get.
(define rdr-data-readers-cell #f)
(define (rdr-data-reader-sym sym)
  (unless rdr-data-readers-cell
    (set! rdr-data-readers-cell (jolt-var "clojure.core" "*data-readers*")))
  (rdr-reader-var-value rdr-data-readers-cell
    (lambda (table)
      (and (not (eq? table empty-pmap))
           (rdr-non-nil (jolt-get table sym jolt-nil))))))
(define (rdr-data-reader tag)
  (and (rdr-data-tag? tag) (rdr-data-reader-sym (rdr-tag->symbol tag))))
(define (rdr-data-tag? tag)              ; not one of the reader's own (:regex, :bigdec)
  (and (keyword? tag)
       (let ((nm (keyword-t-name tag)))
         (and (fx>? (string-length nm) 0) (char=? (string-ref nm 0) #\#)))))
(define (rdr-non-nil v) (and (not (jolt-nil? v)) (or v (jolt-invoke v))))  ; a call refuses false
;; (F value) of the var of CELL, or #f where that is nil or not defined yet
(define (rdr-reader-var-value cell f)
  (let ((v (jolt-var-get cell)))
    (and (not (jolt-nil? v)) (not (jolt-var-unbound? v)) (f v))))
;; *default-data-reader-fn*, called with the tag and the value for a tag that has no
;; reader, or #f when nil.
(define rdr-default-reader-cell #f)
(define (rdr-default-data-reader-fn)
  (unless rdr-default-reader-cell
    (set! rdr-default-reader-cell (jolt-var "clojure.core" "*default-data-reader-fn*")))
  (rdr-reader-var-value rdr-default-reader-cell values))

;; --- the text of an #inst ----------------------------------------------------
(define (rdr-2dig s i)
  (and (fx<? (fx+ i 1) (string-length s))
       (let ((a (string-ref s i)) (b (string-ref s (fx+ i 1))))
         (and (rdr-digit? a) (rdr-digit? b) (fx+ (fx* 10 (rdr-digit-value a)) (rdr-digit-value b))))))
(define (rdr-digit-value c) (fx- (char->integer c) 48))
(define (rdr-leap? y) (and (= 0 (modulo y 4)) (or (not (= 0 (modulo y 100))) (= 0 (modulo y 400)))))
;; What clojure.instant reads: yyyy[-MM[-dd[Thh[:mm[:ss[.f+]]]]]] with Z, ±hh:mm or
;; nothing after whichever field is the last, so "2020Z", "2020-01-01-05:00" and even
;; "2020-05:00" (2020 at -05:00, not May) read. Its value is that of (K year month day
;; hours minutes seconds milliseconds offset-seconds). Throws what clojure.instant does for
;; a text of another shape and, once the shape is right, for a field out of its range.
;; WIDE? also takes the years of a Date that it does not, "12345" and "-0001".
(define (rdr-inst-fields s wide? k)
  (define len (string-length s))
  (define (fail msg) (jolt-throw (jolt-host-throwable "java.lang.RuntimeException" msg)))
  (define (syntax) (fail (string-append "Unrecognized date/time syntax: " s)))
  (define (verify ok? test) (unless ok? (fail (string-append "failed: " test))))
  (define (at? i c) (and (fx<? i len) (char=? (string-ref s i) c)))
  ;; the two digits after SEP at I, or #f when the fields stop before it, as they do at
  ;; an offset: the ':' is what tells "-05:00" from a "-05" field
  (define (field i sep)
    (and (at? i sep)
         (let ((n (or (rdr-2dig s (fx+ i 1)) (syntax))))
           (and (not (and (char=? sep #\-) (at? (fx+ i 3) #\:))) n))))
  ;; the year is read, up to I
  (define (from-year y i)
    (let* ((mo (field i #\-))
           (d (and mo (field (fx+ i 3) #\-)))
           (h (and d (field (fx+ i 6) #\T)))
           (mi (and h (field (fx+ i 9) #\:)))
           (se (and mi (field (fx+ i 12) #\:)))
           (i (fx+ i (cond (se 15) (mi 12) (h 9) (d 6) (mo 3) (else 0)))))
      (if (and se (at? i #\.))
          (let loop ((j (fx+ i 1)) (ms 0) (unit 100))
            (cond ((and (fx<? j len) (rdr-digit? (string-ref s j)))
                   (loop (fx+ j 1) (fx+ ms (fx* unit (rdr-digit-value (string-ref s j)))) (fxquotient unit 10)))
                  ((fx=? j (fx+ i 1)) (syntax))
                  (else (from-offset j y mo d h mi se ms))))
          (from-offset i y mo d h mi se 0))))
  (define (from-offset i y mo d h mi se ms)
    (let* ((c (and (fx<? i len) (string-ref s i)))
           (signed? (and c (or (char=? c #\-) (char=? c #\+))))
           (oh (and signed? (rdr-2dig s (fx+ i 1))))
           (om (and oh (at? (fx+ i 3) #\:) (rdr-2dig s (fx+ i 4)))))
      (unless (or (not c)
                  (fx=? len (cond (om (fx+ i 6)) ((char=? c #\Z) (fx+ i 1)) (else -1))))
        (syntax))
      (when mo (verify (and (fx<=? 1 mo) (fx<=? mo 12)) "(<= 1 months 12)"))
      (when d
        (verify (and (fx<=? 1 d)
                     (or (fx<=? d 28)
                         (fx<=? d (case mo ((2) (if (rdr-leap? y) 29 28)) ((4 6 9 11) 30) (else 31)))))
                "(<= 1 days (days-in-month months (leap-year? years)))"))
      (when h (verify (fx<=? h 23) "(<= 0 hours 23)"))
      (when mi (verify (fx<=? mi 59) "(<= 0 minutes 59)"))
      (when se (verify (fx<=? se (if (fx=? mi 59) 60 59)) "(<= 0 seconds (if (= minutes 59) 60 59))"))
      (when om
        (verify (fx<=? oh 23) "(<= 0 offset-hours 23)")
        (verify (fx<=? om 59) "(<= 0 offset-minutes 59)"))
      (k y (or mo 1) (or d 1) (or h 0) (or mi 0) (or se 0) ms
         (if om (fx* (if (char=? c #\-) -60 60) (fx+ (fx* 60 oh) om)) 0))))
  (if wide?
      (let ((start (if (at? 0 #\-) 1 0)))
        (let loop ((i start) (y 0))
          (cond ((and (fx<? i len) (rdr-digit? (string-ref s i)))
                 (loop (fx+ i 1) (+ (* 10 y) (rdr-digit-value (string-ref s i)))))
                ((fx<? (fx- i start) 4) (syntax))
                (else (from-year (if (fx=? start 1) (- y) y) i)))))
      (let ((c (rdr-2dig s 0)) (y (rdr-2dig s 2)))
        (if (and c y) (from-year (fx+ (fx* 100 c) y) 4) (syntax)))))

;; The value of a built-in tag's element, or of an M literal's digits.
(define (rdr-built-in-value tag x)
  (cond ((eq? tag rdr-kw-bigdec) (jolt-bigdec-from-string x))
        ((eq? tag rdr-kw-uuid) (jolt-uuid-from-string x))
        (else (jolt-read-inst x))))
;; read-string / read data seam: construct the value for a #tag literal. #inst,
;; #uuid and #"regex" are built in; any other tag is applied from *data-readers*,
;; then *default-data-reader-fn*. An unregistered tag with no default handler stays
;; a tagged FORM (lenient — clojure.edn raises instead).
(define (rdr-construct-tag tag inner tm tsym)
  (cond
    ;; the reader's own forms, not #tags: a regex, and an M literal by its numeric text
    ((eq? tag rdr-kw-regex) (jolt-re-pattern inner))
    ((eq? tag rdr-kw-bigdec) (rdr-built-in-value tag inner))
    ((rdr-edn-mode) => (lambda (make) (rdr-call-program (lambda () (make (rdr-tag-symbol tsym tm) inner)))))
    ;; *suppress-read*: LispReader's CtorReader answers a TaggedLiteral for
    ;; every #tag without consulting a reader, #inst and #uuid included.
    ((rdr-suppress-read?) (jolt-tagged-literal (rdr-tag-symbol tsym tm) inner))
    ;; *data-readers* comes first, for #inst and #uuid too
    ((and (rdr-data-tag? tag) (rdr-data-reader-sym tsym))
     => (lambda (rdr) (rdr-call-program (lambda () (jolt-invoke rdr inner)))))
    ((memq tag rdr-built-in-tags) (rdr-built-in-value tag inner))
    ((rdr-default-data-reader-fn)
     => (lambda (dfn) (rdr-call-program (lambda () (jolt-invoke dfn (rdr-tag-symbol tsym tm) inner)))))
    ;; no reader for the tag: a proper tagged-literal value, like Clojure's
    ;; *default-data-reader-fn* (tagged-literal), so tagged-literal? / :tag / :form /
    ;; printing all work — not the internal reader form.
    (else (jolt-tagged-literal (rdr-tag-symbol tsym tm) inner))))

;; --- syntax-quote lowering for the data path ---------------------------------
;; Expands `(syntax-quote FORM)` to the JVM-compatible seq/concat/list form at
;; read time, so read-string / read return the same data as clojure.core's reader.
;; Symbol resolution uses the current *ns* (chez-current-ns), auto-gensym sharing
;; is stable within one backquote, and the output is DATA (not construction IR).
;; Self-evaluating literals collapse at read time (line ~778 already does this
;; for the top-level backquote, this handles nested backquotes on non-literals).

(define rdr-sq-gensym-counter 0)
(define (rdr-sq-gensym base)
  (jolt-symbol #f (string-append base "__"
                                 (number->string
                                  (or (jolt-name-frame-next! 2)
                                      (jolt-with-mutex rdr-name-counter-mutex
                                        (set! rdr-sq-gensym-counter (fx+ rdr-sq-gensym-counter 1))
                                        rdr-sq-gensym-counter)))
                                 "__auto__")))  ; the reference's x__N__auto__

;; special forms / interop heads stay bare in backquote, like the JVM reader
;; The one list of names a syntax-quote leaves BARE (not namespace-qualified):
;; the special-form heads. Shared by the data path (rdr-sq-symbol) and the compile
;; path (host-contract.ss hc-sq-symbol), so a special added here is honored by both
;; `read-string and a compiled `.
;; NOT here: the names of the reader's markers, syntax-quote, unquote and
;; unquote-splicing. They are no special forms, so each qualifies like any other
;; symbol; a marker is written with its namespace already.
(define jsq-specials
  '("quote" "do" "if" "def"
    "fn*" "let*" "loop*" "recur" "throw" "try" "set!" "var" "new" "."
    "&" "catch" "finally" "case*" "letfn*" "monitor-enter" "monitor-exit"
    "reify*" "deftype*"))
;; ...as a set, since every bare symbol of every template is looked up in it
(define jsq-special-set
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (n) (hashtable-set! h n #t)) jsq-specials)
    h))

;; The one syntax-quote symbol resolver, shared by both paths. `cns` is the
;; namespace to resolve against (the compile ns / the current ns); `gensym-fn`
;; makes a fresh auto-gensym for a trailing-# symbol (each path keeps its own
;; counter, so a compiled ` and a read-string ` don't share gensym numbers).
;; Resolution order (Clojure): a foo# auto-gensym; a bare special/interop/class
;; token; the ns's own interned var; a :refer'd name (SOURCE ns) — BEFORE the
;; implicit clojure.core, so an explicit :refer shadows core; then clojure.core
;; unless the name is :refer-clojure-excluded or ns-unmapped; else qualify to cns.
(define (jsq-class-symbol cell)
  ;; A var holding a Class object is jolt's model of an import, and of the name of
  ;; a type its namespace defines — syntax-quote renders it as the class's FQN
  ;; (ns=nil), like the JVM.
  (and (var-cell? cell)
       (let ((v (var-cell-root cell)))
         (and (jclass? v) (jolt-symbol #f (jclass-jvm-name v))))))

;; The symbol `Base. reads as: Base's class FQN plus the dot when Base names a
;; class (jsq-class-symbol, a deftype included), else SYM unchanged.
(define (jsq-ctor-symbol cns sym base)
  (if (or (fx=? (string-length base) 0)
          (char=? (string-ref base (fx- (string-length base) 1)) #\#)
          (rdr-string-index-char base #\.))
      sym
      (let ((c (jsq-class-name cns base)))
        (if c (jolt-symbol #f (string-append c ".")) sym))))

;; clojure.core's own var for NM, as the implicit fallback sees it from another
;; namespace. jolt maps hundreds of JDK classes in clojure.core for its own code,
;; but a namespace on the JVM imports only RT.DEFAULT_IMPORTS, java.lang and four
;; classes outside it, so a class there counts only when it is one of those:
;; `File and `Locale/x stay unresolved, as on the JVM, where `String still names
;; java.lang.String and `BigDecimal java.math.BigDecimal.
(define jsq-default-imports
  '("java.math.BigInteger" "java.math.BigDecimal"
    "java.util.concurrent.Callable" "clojure.lang.Compiler"))
(define (jsq-core-cell nm)
  (let ((cell (var-cell-lookup "clojure.core" nm)))
    (and cell
         (let ((v (var-cell-root cell)))
           (or (not (jclass? v))
               (let ((jvm (jclass-jvm-name v)))
                 (or (string=? jvm (string-append "java.lang." nm))
                     (and (member jvm jsq-default-imports) #t)))))
         cell)))
;; LispReader's resolveSymbol returns a symbol whose name holds a '.' past its
;; first character as written, namespace and all: foo.bar is taken for a class
;; and s/String. is left alone rather than having its alias expanded.
(define (jsq-dotted-name? nm)
  (let ((d (rdr-string-index-char nm #\.))) (and d (fx>? d 0))))

(define (jsq-resolve-symbol cns sym gsmap gensym-fn)
  (let ((sns (symbol-t-ns sym)) (nm (symbol-t-name sym)))
    (if (or (jolt-nil? sns) (null? sns) (not sns))
        (cond
          ((and (fx>? (string-length nm) 0)
                (char=? (string-ref nm (fx- (string-length nm) 1)) #\#))
           (or (hashtable-ref gsmap nm #f)
               (let ((g (gensym-fn (substring nm 0 (fx- (string-length nm) 1)))))
                 (hashtable-set! gsmap nm g) g)))
          ((hashtable-ref jsq-special-set nm #f) sym)
          ((fx=? (string-length nm) 0) (jolt-symbol cns nm))
          ;; Class. names its class's constructor: LispReader resolves the name
          ;; before the dot and keeps only that symbol's NAME, so a class (an
          ;; import, java.lang, a deftype) becomes its FQN and anything else --
          ;; a var, an unresolved name, the "." of ".." -- stays as written.
          ((char=? (string-ref nm (fx- (string-length nm) 1)) #\.)
           (jsq-ctor-symbol cns sym (substring nm 0 (fx- (string-length nm) 1))))
          ;; a .-leading name (.method, .-field, and the .. macro) is quoted
          ;; as written, never qualified
          ((char=? (string-ref nm 0) #\.) sym)
          ((jsq-dotted-name? nm) sym)         ; foo.bar, a class token as written
          ((var-cell-lookup cns nm)                              ; the ns's own var
           => (lambda (cell) (or (jsq-class-symbol cell) (jolt-symbol cns nm))))
          ((chez-resolve-refer cns nm)                             ; a :refer'd name
           => (lambda (ref)
                (let ((cell (var-cell-lookup (car ref) (cdr ref))))
                  (or (jsq-class-symbol cell)
                      (jolt-symbol (car ref) (cdr ref))))))
          ((and (not (chez-core-excluded? cns nm))                 ; else clojure.core,
                (not (chez-refer-unmapped? cns nm))
                (jsq-core-cell nm))                                ; unless excluded/unmapped
           => (lambda (cell) (or (jsq-class-symbol cell) (jolt-symbol "clojure.core" nm))))
          (else (jolt-symbol cns nm)))                             ; else the ns itself
        ;; qualified: a namespace part naming a class qualifies to the class's
        ;; FQN -- ahead of an alias of the same name, as in LispReader -- an :as
        ;; alias to its target ns, and anything else stays as written.
        (cond ((jsq-class-name cns sns) => (lambda (fqn) (jolt-symbol fqn nm)))
              ((jsq-dotted-name? nm) sym)
              ((chez-resolve-alias cns sns) => (lambda (target) (jolt-symbol target nm)))
              (else sym)))))

;; The FQN of the class a simple name maps to in CNS (an import, a java.lang
;; class, a deftype/defrecord), else #f: the class mappings jsq-resolve-symbol
;; consults for a bare name, in its order, without its other arms.
(define (jsq-class-name cns name)
  (and (fx>? (string-length name) 0)
       (not (rdr-string-index-char name #\.))
       (let ((sym (cond ((var-cell-lookup cns name) => jsq-class-symbol)
                        ((chez-resolve-refer cns name)
                         => (lambda (ref) (jsq-class-symbol (var-cell-lookup (car ref) (cdr ref)))))
                        ((and (not (chez-core-excluded? cns name))
                              (not (chez-refer-unmapped? cns name)))
                         (let ((cell (jsq-core-cell name))) (and cell (jsq-class-symbol cell))))
                        (else #f))))
         (and sym (symbol-t-name sym)))))

;; Is FORM a list headed by clojure.core's NM, which is how the reader writes a `, a ~ and
;; a ~@? One a macro made of a template with map or for, a lazy seq, is too. The bare names
;; are the program's: `(unquote x) is a list of two symbols, as on the JVM.
(define (rdr-marker? form nm)
  (and (or (cseq? form) (jolt-lazyseq? form))
       (let ((h (jolt-first form)))
         (and (symbol-t? h) (string=? (symbol-t-name h) nm)
              (equal? (symbol-t-ns h) "clojure.core")))))
;; What the marker stands before, nil when a typed one has nothing.
(define (rdr-marked form) (jolt-first (jolt-next form)))
(define (rdr-splice-outside-list)
  (throw-jvm 'IllegalStateException "splice not in list"))

;; What syntaxQuote passes through bare: keywords, numbers, characters and
;; strings. nil, true and false are quoted, as LispReader quotes them.
(define (rdr-sq-literal? x)
  (or (jolt-number? x) (string? x) (keyword? x) (char? x)))

;; data path: resolve against the current ns, via the shared resolver.
(define (rdr-sq-symbol sym gsmap)
  (jsq-resolve-symbol (chez-current-ns) sym gsmap rdr-sq-gensym))

;; Metadata of its own wraps the lowered form in with-meta, its map lowered as a
;; template, exactly as the compile path's hc-sq-lower does (see there for why a
;; position or an ~unquote gets none): `(^:once fn* []) keeps the ^:once, as on
;; the JVM.
(define (rdr-sq-lower form0 gsmap)
  (let* ((form (if (rdr-tagged-form? form0) (rdr-form->data form0) form0))   ; 1.5M, #tag: its value
         (out (rdr-sq-lower-bare form gsmap))
         (m (if (and (or (symbol-t? form) (cseq? form) (pvec? form) (pmap? form))
                     (not (rdr-marker? form "unquote")))
                (jolt-meta form) jolt-nil))
         (m (if (jolt-nil? m) m (jolt-dissoc m rdr-kw-file))))
    (if (or (jolt-nil? m)
            (zero? (jolt-count (jolt-dissoc m rdr-kw-line rdr-kw-column))))
        out
        (rdr-rt-list3 (jolt-symbol "clojure.core" "with-meta") out (rdr-sq-lower m gsmap)))))

(define (rdr-sq-lower-bare form gsmap)
  (cond
    ((rdr-marker? form "unquote") (rdr-marked form))
    ((rdr-marker? form "unquote-splicing") (rdr-splice-outside-list))
    ((rdr-sq-literal? form) form)
    ((symbol-t? form)
     (rdr-rt-list2 (jolt-symbol #f "quote")
                   (rdr-sq-symbol form gsmap)))
    ((rdr-ctor-call? form) form)         ; a record literal: a value, as on the JVM
    ;; `() is (clojure.core/list) => (), NOT (clojure.core/list ()) => (()).
    ((empty-list-t? form)
     (jolt-list (jolt-symbol "clojure.core" "list")))
    ((cseq? form)
     (if (rdr-marker? form "syntax-quote")
         ;; nested backquote: lower it first (with a fresh gsmap — auto-gensyms in
         ;; the nested backquote are independent), then reprocess the result through
         ;; the outer lowering.
         (rdr-sq-lower (rdr-syntax-quote-lower (rdr-marked form)) gsmap)
         (rdr-rt-list2 (jolt-symbol "clojure.core" "seq")
                       (rdr-rt-list (cons (jolt-symbol "clojure.core" "concat")
                                          (map (lambda (it) (rdr-sq-lower-part it gsmap))
                                               (seq->list form)))))))
    ((pvec? form)
     (rdr-rt-list3 (jolt-symbol "clojure.core" "apply")
                   (jolt-symbol "clojure.core" "vector")
                   (rdr-rt-list2 (jolt-symbol "clojure.core" "seq")
                                 (rdr-rt-list (cons (jolt-symbol "clojure.core" "concat")
                                                    (map (lambda (it) (rdr-sq-lower-part it gsmap))
                                                         (vector->list (pvec-v form))))))))
    ((rdr-set-form? form)
     (let ((items (jolt-get form rdr-kw-value)))
       (rdr-rt-list3 (jolt-symbol "clojure.core" "apply")
                     (jolt-symbol "clojure.core" "hash-set")
                     (rdr-rt-list2 (jolt-symbol "clojure.core" "seq")
                                   (rdr-rt-list (cons (jolt-symbol "clojure.core" "concat")
                                                      (map (lambda (it) (rdr-sq-lower-part it gsmap))
                                                           (vector->list (pvec-v items)))))))))
    ((pmap? form)
     (let ((order (rdr-map-order-ref form)))
       (let ((pairs (if order
                        (let r ((xs order) (acc '()))
                          (if (null? xs) (reverse acc)
                              (r (cddr xs) (cons (list (car xs) (cadr xs)) acc))))
                        (let r ((xs (pmap-fold form (lambda (k v a) (cons k (cons v a))) '()))
                                (acc '()))
                          (if (null? xs) (reverse acc)
                              (r (cddr xs) (cons (list (car xs) (cadr xs)) acc)))))))
         (rdr-rt-list3 (jolt-symbol "clojure.core" "apply")
                       (jolt-symbol "clojure.core" "hash-map")
                       (rdr-rt-list2 (jolt-symbol "clojure.core" "seq")
                                     (rdr-rt-list (cons (jolt-symbol "clojure.core" "concat")
                                                        (let loop ((ps pairs) (acc '()))
                                                          (if (null? ps) (reverse acc)
                                                              (loop (cdr ps)
                                                                    (cons (rdr-sq-lower-part (cadar ps) gsmap)
                                                                          (cons (rdr-sq-lower-part (caar ps) gsmap)
                                                                                acc))))))))))))
    (else
     (rdr-rt-list2 (jolt-symbol #f "quote") form))))

(define (rdr-sq-lower-part item gsmap)
  (if (rdr-marker? item "unquote-splicing")
      (rdr-marked item)
      (rdr-rt-list2 (jolt-symbol "clojure.core" "list")
                    (rdr-sq-lower item gsmap))))

(define (rdr-syntax-quote-lower form)
  (rdr-sq-lower form (make-hashtable string-hash string=?)))

;; rdr-un-datafy: reverse rdr-datafy. (quote x) → x, (clojure.core/vector ...)
;; → vector, (clojure.core/list ...) → list. pmap args (from jolt-hash-map) are
;; already real values and returned as-is.
(define (rdr-un-datafy x)
  (cond
   ((pmap? x) x)
   ((cseq? x)
    (let ((lst (seq->list x)))
      (if (null? lst) x
          (let ((h (car lst)))
            (cond
             ((and (symbol-t? h) (string=? (symbol-t-name h) "quote")
                   (pair? (cdr lst)) (null? (cddr lst)))
              (cadr lst))
             ((and (symbol-t? h) (string=? (symbol-t-name h) "vector")
                   (let ((ns (symbol-t-ns h)))
                     (and ns (string=? ns "clojure.core"))))
              (apply jolt-vector (map rdr-un-datafy (cdr lst))))
             ((and (symbol-t? h) (string=? (symbol-t-name h) "list")
                   (let ((ns (symbol-t-ns h)))
                     (and ns (string=? ns "clojure.core"))))
              (apply jolt-list (map rdr-un-datafy (cdr lst))))
             (else (rdr-form->data x)))))))
   (else x)))

;; rdr-form->data*: convert the VALUE structure (set/tagged/nested forms). The
;; wrapper below adds the metadata, so the unchanged branches return x bare.
(define (rdr-form->data* x)
  (cond
    ((and (cseq? x) (rdr-marker? x "syntax-quote") (not (rdr-edn-mode)))
     ;; Lower (syntax-quote FORM) to JVM-compatible data and convert the result.
     (rdr-form->data (rdr-syntax-quote-lower (rdr-marked x))))
    ((rdr-tagged-form? x)
     (let* ((tm0 (jolt-get x rdr-kw-tag-meta))
            ;; Metadata written on the tag symbol is read (and its nested tags run)
            ;; before the tagged form itself, as LispReader's CtorReader reads the tag first.
            (tm (if (pmap? tm0)
                    (if (eq? (jolt-get x rdr-kw-tag-meta-settled) #t) tm0 (rdr-form->data tm0))
                    jolt-nil))
            (inner (rdr-form->data (jolt-get x rdr-kw-form)))
            (tsym (rdr-tagged-sym x)))
       (rdr-tagged-value x
         (rdr-reading-tag x (lambda () (rdr-construct-tag (jolt-get x rdr-kw-tag) inner tm tsym))))))
    ((rdr-set-form? x)
     (let-values (((items changed) (rdr-conv-each (vector->list (pvec-v (jolt-get x rdr-kw-value))))))
       (when changed (rdr-check-distinct! items cdr))
       (let loop ((xs items) (s empty-pset))
         (if (null? xs) s (loop (cdr xs) (pset-conj s (car xs)))))))
    ((pvec? x)
     (let-values (((items changed) (rdr-conv-each (vector->list (pvec-v x)))))
       (if changed (apply jolt-vector items) x)))
    ((pmap? x)
     (let ((order (rdr-map-order-ref x)))
       (if order
           (let-values (((kvs changed) (rdr-conv-each order)))
             (if changed (rdr-make-map kvs) x))
            (let-values (((kvs changed)
                          (rdr-conv-each (pmap-fold x (lambda (k v a) (cons k (cons v a))) '()))))
              (if changed (apply jolt-hash-map kvs) x)))))
     ((cseq? x)
      (if (rdr-ctor-call? x)
          ;; a record literal kept as its call, (ns/->T x ...) or (ns/map->T m),
          ;; that is now read as data
          (let* ((lst (seq->list x))
                 (args (map rdr-un-datafy (cdr lst)))
                 (ns (symbol-t-ns (car lst))) (factory (symbol-t-name (car lst)))
                 (map? (char=? (string-ref factory 0) #\m)))
            (rdr-construct (string-append ns "." (substring factory (if map? 5 2) (string-length factory)))
                           (if map? (car args) (apply jolt-vector args))))
          (let-values (((items changed) (rdr-conv-each (seq->list x))))
            (if changed (if (cseq-list? x) (apply jolt-list items) (rdr-rt-list items)) x))))
     (else x)))
;; Read DATA always carries metadata, converting its nested forms too — Clojure's
;; reader reads a ^{…} map with the same read() as any value, so a set/tagged
;; literal in metadata is a value, not a form. Carry it whether or not the value
;; itself changed (a set-form in the metadata of an otherwise-unchanged value).
(define (rdr-form->data x)
  (let ((v (rdr-form->data* x)) (m (if (rdr-meta-carrier? x) (jolt-meta x) jolt-nil)))
    (cond ((jolt-nil? m) v)
          ((rdr-tagged-form? x) (rdr-meta-onto v (rdr-form->data m)))
          ((not (rdr-meta-attachable? v)) (rdr-not-imeta-throw))
          (else (jolt-with-meta v (rdr-form->data m))))))
;; ^M #tag form: M goes on V, what the tag's reader made, over any of V's own
(define (rdr-meta-onto v m)
  (if (rdr-meta-attachable? v) (rdr-attach-meta v m) (rdr-not-imeta-throw)))
(define (rdr-not-imeta-throw)
  (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                   "Metadata can only be applied to IMetas")))

;; --- the two host seams -----------------------------------------------------
;; a top-level read: a stray close delimiter is unmatched (read-seq consumes the
;; close of an open collection; anything reaching here is unbalanced input).
(define (rdr-read-top s i end)
  (let-values (((form j) (rdr-read-form s i end)))
    ;; through rdr-error, so the report names the file and the line:col of the
    ;; delimiter itself. The loader reads every top-level form through here, and
    ;; "Unmatched delimiter: )" pointing at 1:1 of a 600-line file says only that
    ;; the file is unbalanced somewhere. Tested after the read: what comes before
    ;; the delimiter can be a #_ discard or a #? with no branch taken.
    (when (and (rdr-eof? form) (< j end)) (rdr-unmatched-error s j))
    (if (rdr-splice-t? form)
        ;; there is nothing here for the forms left over to go into
        (let ((own (rdr-splice-t-own form)))
          (cond ((not own)
                 (rdr-error-at s (rdr-skip-ws s i end) j #f
                               "Reader conditional splicing not allowed at the top level."))
                ((rdr-eof? own) (rdr-read-top s j end))
                (else (values own j))))
        (values form j))))

;; clojure.core/read-string: first form, or nil for blank / comment-only input
;; (parse-string wart, matched deliberately). jolt-read-form-raw keeps set FORMS
;; for the compiler spine (compile-eval); the data seam converts them to sets.
(define (jolt-read-form-raw s)
  (let ((form (rdr-read-top-data s)))
    (if (rdr-eof? form) jolt-nil form)))
;; The first form of s, or rdr-eof — the sentinel keeps end of input apart from
;; a form that IS nil. A DATA read (rdr-call-as-data): the reader's file is off
;; and the error carries no phase. The file paths read through rdr-read-top
;; (loader.ss, emit-image.ss ei-read-all) and load-string (compile-eval.ss) are
;; source.
(define (rdr-read-top-data s)
  (rdr-call-as-data
   (lambda ()
     (let-values (((form j) (rdr-read-top s 0 (string-length s))))
       form))))

;; clojure.edn/read-string: MAKE is how a tagged element is made (rdr-edn-mode), and
;; EOF-VALUE answers the end of the input unless EOF-ERROR? makes that an error.
(define (jolt-read-edn-string s make eof-error? eof-value)
  (unless (string? s)
    (jolt-cast-throw s "java.lang.String" (jolt-null-invoke "String.length()" "s")))
  (rdr-under (rdr-make-origin #f 0 #f #f #f #f) (rdr-edn-maker make)
    (lambda ()
      (let-values (((form j) (rdr-read-raw s 0 #f (jolt-truthy? eof-error?))))
        (if (rdr-eof? form) eof-value (rdr-form->value form))))))
(define (rdr-edn-maker make) (lambda (tag x) (jolt-invoke make tag x)))
(def-var! "clojure.core" "__read-edn-string" jolt-read-edn-string)
;; Run THUNK with an opts map's :features and :read-cond in force for the reads
;; it makes: :features (keywords, added to the platform's) and :read-cond
;; :preserve. :read-cond :allow, or none, resolves #? as every read here does;
;; jolt reads a #? without :read-cond too, where the JVM refuses it.
(define rdr-kw-features (keyword #f "features"))
(define rdr-kw-read-cond (keyword #f "read-cond"))
(define rdr-kw-preserve (keyword #f "preserve"))
(define (rdr-call-with-read-opts opts thunk)
  (if (pmap? opts)
      (let ((fs (jolt-get opts rdr-kw-features))
            (rc (jolt-get opts rdr-kw-read-cond)))
        (if (and (jolt-nil? fs) (not (eq? rc rdr-kw-preserve))
                 (null? (rdr-read-features)) (not (rdr-read-cond-preserve)))
            (thunk)                      ; there is nothing to bind, as in {:eof x}
            (parameterize ((rdr-read-features
                             (if (jolt-nil? fs)
                                 '()
                                 ;; a branch's feature is a plain keyword
                                 ;; (rdr-feature?), and the JVM compares features
                                 ;; by equality, so only a plain keyword can match
                                 (let loop ((ks (seq->list (jolt-seq fs))) (acc '()))
                                   (cond
                                     ((null? ks) acc)
                                     ((and (keyword? (car ks))
                                           (let ((n (keyword-t-ns (car ks)))) (or (not n) (jolt-nil? n))))
                                      (loop (cdr ks) (cons (keyword-t-name (car ks)) acc)))
                                     (else (loop (cdr ks) acc))))))
                           (rdr-read-cond-preserve (eq? rc rdr-kw-preserve)))
              (thunk))))
      (thunk)))
;; read-string: the 1-arity returns nil at end of input (the documented seed
;; wart, src 18); the (opts s) arity is the reference's, where :eof sets the
;; end-of-input value and its ABSENCE makes end of input an error, and :features
;; and :read-cond apply as rdr-call-with-read-opts says. malli's generator-ast
;; suite calls this arity.
(define rdr-kw-eof (keyword #f "eof"))
(define jolt-read-string
  (case-lambda
    ((s) (rdr-check-read-eval)
         (let ((form (jolt-read-form-raw
                       (if (string? s) s
                           (jolt-cast-throw s "java.lang.String" (jolt-null-invoke "String.length()" "s"))))))
           (if (jolt-nil? form) form (rdr-form->data form))))
    ((opts s)
     (rdr-check-read-eval)
     (let ((form (if (jolt-nil? s) rdr-eof
                     (rdr-call-with-read-opts opts (lambda () (rdr-read-top-data s))))))
       (cond ((not (rdr-eof? form)) (rdr-form->data form))
             ((and (pmap? opts) (jolt-contains? opts rdr-kw-eof))
              (jolt-get opts rdr-kw-eof))
             (else
              (let ((s (if (string? s) s "")))
                (rdr-call-as-data
                 (lambda () (rdr-eof-error s (string-length s) "EOF while reading"))))))))))

;; --- reading for a LineNumberingPushbackReader ------------------------------
;; A read from a clojure.lang.LineNumberingPushbackReader (a REPL's *in*,
;; with-in-str, tools.reader's source readers) is the one read where the
;; reference's reader knows lines. An unclosed collection names the line it
;; opened on ("EOF while reading, starting at line 2"), and LispReader.read wraps
;; ANY error in a LispReader$ReaderException whose message is the cause's
;; toString and whose ex-data is the reader's own line and column
;; (EdnReader$ReaderException the same, with no data). Everywhere else the
;; reference raises the bare error, and so does this reader.
;;
;; The reader here works over a string, so a line-numbering read hands it an
;; ORIGIN: the string, an index into it, and the stream's counters at that index
;; — #(s index line column skip-lf pending cached-origin-position stop peek? tags
;; put-off passed taken edn-mode). Every line and column is derived from the text past the origin.
;;
;; A read off a stream that counts no lines has one too, its counters #f, for what
;; the read leaves in it: where the reader stood when it gave up (rdr-stop), and, for
;; one that only looks, what it put off, passed and has taken (rdr-look).
;;
;; clojure.edn/read-string, of a string and no stream, has one without a string, for its
;; edn mode alone.
(define (rdr-make-origin s i line col skip-lf pending)
  (vector s i line col skip-lf pending #f #f #f #f #f i '() #f))
(define (rdr-numbering)
  (let ((d (rdr-data-read))) (and (vector? d) (vector-ref d 2) d)))

;; --- where a failed read leaves its stream ----------------------------------
;; The reference's reader takes characters one at a time, so what it raises an
;; error over is what it had read, and the stream stands just past that: past the
;; delimiter, the token or the whole collection. An error here says so in the
;; origin before it is raised (rdr-error-class), when it is about the origin's own
;; string; one that is not the reader's, a data reader or #= throwing, leaves what
;; the step before it said.
;;
;; PEEK? is whether the reader had read the character at K too and pushed it back,
;; as it does to end a token: it counts a newline there, or the end of input. The
;; symbol token stands for "when what ends at K is a token".
(define (rdr-stop-at! s k peek?)
  (let ((o (rdr-data-read)))
    (when (and (vector? o) (eq? (vector-ref o 0) s))
      (vector-set! o 7 (fxmin k (string-length s)))
      (vector-set! o 8 (if (eq? peek? 'token) (rdr-token-end? s (vector-ref o 1) k) peek?)))))
;; The reference runs a tag's data reader as soon as it has read the tagged form.
;; Here they run once the top-level form is read, so the origin keeps where each
;; tagged form V ended (TAGS, an eq hashtable), and one that throws stops there.
(define (rdr-note-tag! s v k)
  (let ((o (rdr-data-read)))
    ;; one in a string that is not the origin's, the code of an interpolation, has no place
    ;; in it, and is noted all the same: rdr-look asks whether there was a tag
    (when (and (vector? o) (vector-ref o 0)) (rdr-tag-ends-at! v (and (eq? (vector-ref o 0) s) k)))
    v))
(define (rdr-tag-ends-at! v k)
  (let ((o (rdr-data-read)))
    (unless (vector-ref o 9) (vector-set! o 9 (make-eq-hashtable)))
    (hashtable-set! (vector-ref o 9) v k)))
;; TO, a copy of the tagged form FROM, stands where that does.
(define (rdr-copied-tag from to)
  (let ((end (rdr-tag-end from)) (pos (rdr-literal-pos-ref from)))
    (when end (rdr-tag-ends-at! to end))
    (when pos (rdr-literal-pos-set! to pos))
    to))
(define (rdr-tag-end v)
  (let ((o (rdr-data-read)))
    (and (vector? o) (vector-ref o 9) (hashtable-ref (vector-ref o 9) v #f))))
(define (rdr-reading-tag v construct)
  (let ((o (rdr-data-read)) (k (rdr-tag-end v)))
    (if k
        (let ((stop (vector-ref o 7)) (peek? (vector-ref o 8)))
          (rdr-stop-at! (vector-ref o 0) k 'token)
          (let ((x (construct)))
            (vector-set! o 7 stop)
            (vector-set! o 8 peek?)
            x))
        (construct))))
;; ...past the delimiter at I, or the token that starts there.
(define (rdr-stop-past! s i)
  (let ((n (string-length s)))
    (if (or (fx>=? i n) (rdr-terminator? (string-ref s i)))
        (rdr-stop-at! s (fx+ i 1) #f)
        (let ((number? (rdr-number-lead? s i n)))
          (let loop ((j (fx+ i 1)))
            (if (or (fx>=? j n)
                    (let ((c (string-ref s j)))
                      (or (rdr-terminator? c) (and number? (rdr-number-stop? c)))))
                (rdr-stop-at! s j #t)
                (loop (fx+ j 1))))))))
;; -> (values k peek?): the origin itself for an error that said nothing.
(define (rdr-stop o)
  (if (vector-ref o 7)
      (values (vector-ref o 7) (vector-ref o 8))
      (values (vector-ref o 1) #f)))
;; Does the form of s that ends just before K, read from I, end in a token (a
;; symbol, number, keyword or character)? Any other ends in its own delimiter,
;; which a character can also be: \) and \" have the backslash of their own, where
;; one that ends a string's escape is itself escaped.
(define (rdr-token-end? s i k)
  (and (fx>? k i)
       (or (let odd ((j (fx- k 2)) (odd? #f))
             (if (and (fx>=? j i) (char=? (string-ref s j) #\\)) (odd (fx- j 1) (not odd?)) odd?))
           (not (let ((c (string-ref s (fx- k 1))))
                  (or (memv c '(#\) #\] #\} #\")) (rdr-ws? c)))))))

;; The counters after reading s[a, b) the way LineNumberingPushbackReader counts:
;; its LineNumberReader folds \r, \n and \r\n to one \n and ends a line for each
;; (skip-lf marks the \n of a \r\n, already counted); a newline puts the column
;; back to 1 and anything else moves it on. PENDING is JDK 21's end-of-input rule:
;; the stream ending after anything but a line terminator ends one more line.
(define (lnpr-advance s a b line col skip-lf pending)
  (let loop ((k a) (line line) (col col) (skip-lf skip-lf) (pending pending))
    (if (fx>=? k b)
        (values line col skip-lf pending)
        (let ((c (string-ref s k)))
          (cond
            ((and skip-lf (char=? c #\newline)) (loop (fx+ k 1) line col #f #f))
            ((or (char=? c #\newline) (char=? c #\return))
             (loop (fx+ k 1) (fx+ line 1) 1 (char=? c #\return) #f))
            (else (loop (fx+ k 1) line (fx+ col 1) #f #t)))))))

(define (rdr-origin-advance o k)
  (lnpr-advance (vector-ref o 0) (vector-ref o 1) (fxmax k (vector-ref o 1))
                (vector-ref o 2) (vector-ref o 3) (vector-ref o 4) (vector-ref o 5)))

;; The line the reference's reader stood on after reading the character before
;; index K of s, when it is one that numbers lines: the stream's, or for source
;; (Compiler.load reads it through such a reader) the text's own. #f for any other
;; read, and for a nested read of some other string.
(define (rdr-numbered-line s k)
  (if (rdr-data-read)
      (let ((o (rdr-numbering)))
        (and o (eq? (vector-ref o 0) s)
             (let-values (((line col skip-lf pending) (rdr-origin-advance o k))) line)))
      (let-values (((line col) (rdr-line-col-at s k))) line)))

;; The :line/:column a form read at index I carries. From a line-numbering
;; reader that is the STREAM's position, as LispReader takes it from the reader's
;; own counters — so a form re-read under a setLineNumber (clojure.main/
;; renumbering-read) keeps the line it came from. Otherwise it is the string's.
;;
;; The origin's own string position is looked up once per read, BEFORE any form
;; position, and kept in the origin: rdr-line-col-at's cursor only walks forward,
;; and asking for the origin after a later index sent it back to the start of the
;; string on every read — quadratic over a with-in-str read loop (make ioscaling).
(define (rdr-origin-string-pos o s)
  (or (vector-ref o 6)
      ;; the \n owed to a \r read before the origin is the end of a line counted already
      (let* ((i (vector-ref o 1))
             (i (if (and (vector-ref o 4) (fx<? i (string-length s)) (char=? (string-ref s i) #\newline))
                    (fx+ i 1)
                    i))
             (p (if (fx=? i 0)
                    (cons 1 1)
                    (let-values (((l0 c0) (rdr-line-col-at s i))) (cons l0 c0)))))
        (vector-set! o 6 p)
        p)))
(define (rdr-form-line-col s i)
  (let ((o (rdr-numbering)))
    (if (and o (eq? (vector-ref o 0) s))
        (let* ((p (rdr-origin-string-pos o s)) (l0 (car p)) (c0 (cdr p)))
          (let-values (((line col) (rdr-line-col-at s i)))
            (values (+ (vector-ref o 2) (- line l0))
                    (if (= line l0) (+ (vector-ref o 3) (- col c0)) col))))
        (rdr-line-col-at s i))))

;; START is just past a collection's open delimiter.
(define (rdr-starting-at s start msg)
  (let ((line (rdr-numbered-line s start)))
    (if line (string-append msg ", starting at line " (number->string line)) msg)))

;; Where the stream stands for the ReaderException, as (values line column).
(define (rdr-numbered-position o)
  (let-values (((k peek?) (rdr-stop o)))
    (let ((s (vector-ref o 0)))
      (let-values (((line col skip-lf pending) (rdr-origin-advance o k)))
        (cond ((not peek?) (values line col))
              ((fx>=? k (string-length s)) (values (if pending (+ line 1) line) 1))
              ((memv (string-ref s k) '(#\newline #\return)) (values (+ line 1) 0))
              (else (values line col)))))))

(define rdr-kw-clj-line (keyword "clojure.error" "line"))
(define rdr-kw-clj-column (keyword "clojure.error" "column"))
;; LispReader$ReaderException(line, column, cause): its message is the cause's
;; toString, "java.lang.RuntimeException: EOF while reading".
(define (rdr-reader-exception o e edn?)
  (let-values (((line col) (rdr-numbered-position o)))
    (let ((v (jolt-unwrap-throw e)))
      (make-jolt-ex-info-record
       (if edn? "clojure.lang.EdnReader$ReaderException" "clojure.lang.LispReader$ReaderException")
       (jolt-str-render-one v)
       v
       (if edn? jolt-nil (jolt-hash-map rdr-kw-clj-line line rdr-kw-clj-column col))
       0))))

;; The data of the read error E is — bare, or the cause of a ReaderException — or #f.
(define (rdr-error-data e)
  (let ((v (jolt-unwrap-throw e)))
    (rdr-read-error-of
      (if (and (jolt-ex-info-record? v)
               (member (jolt-ex-info-record-class-name v)
                       '("clojure.lang.LispReader$ReaderException"
                         "clojure.lang.EdnReader$ReaderException")))
          (jolt-ex-info-record-cause v)
          v))))
(define (rdr-eof-error? e)
  (let ((d (rdr-error-data e)))
    (and d (eq? (jolt-get d rdr-kw-err-kind jolt-nil) rdr-kw-eof-kind))))

;; THUNK as a read of data under the origin O; as clojure.edn's when EDN is rdr-edn-mode's
;; procedure, and not #f.
(define (rdr-under o edn thunk)
  (vector-set! o 13 edn)
  (rdr-reading o thunk))
;; Run THUNK, a read under the origin (O) answers. A read error that leaves it is first
;; given to STAND!, as (stand! o k peek?), for the stream to be left where the read
;; stopped (rdr-stop); off a reader that counts lines it goes on as a ReaderException.
;; with-exception-handler, not guard: a guard captures a continuation on every read,
;; which a read loop pays per form whether anything fails or not. The handler runs
;; where the error was raised, and raises the wrapper from there.
(define (rdr-call-standing o stand! edn thunk)
  (with-exception-handler
    (lambda (e)
      (when (or (jolt-throw-condition? e) (error? e) (violation? e))
        (let ((o (o)))
          (let-values (((k peek?) (rdr-stop o))) (stand! o k peek?))
          (when (vector-ref o 2) (jolt-throw (rdr-reader-exception o e edn)))))
      (raise-continuable e))
    thunk))

;; The first form of S from I on, its tags and sets still forms, or rdr-eof, which
;; EOF-ERROR? makes "EOF while reading" -> (values form j). DATA is what rdr-data-read
;; holds: an origin is left standing past the form.
(define (rdr-read-raw s i data eof-error?)
  (let ((end (string-length s)) (o (and (vector? data) data)))
    (when (and o (vector-ref o 2)) (rdr-origin-string-pos o s))
    (let-values (((form j) (rdr-read-top s i end)))
      ;; the form is read; a data reader that throws says where (rdr-reading-tag)
      (when o (vector-set! o 7 j) (vector-set! o 8 (rdr-token-end? s i j)))
      (when (and eof-error? (rdr-eof? form)) (rdr-eof-error s end "EOF while reading"))
      (values form j))))
;; The value of a raw FORM. A scalar has nothing to make.
(define (rdr-scalar? form)
  (or (fixnum? form) (string? form) (keyword? form) (jolt-nil? form) (char? form)
      (boolean? form) (flonum? form)
      (and (symbol-t? form) (not (pmap? (symbol-t-meta form))))))
(define (rdr-form->value form) (if (rdr-scalar? form) form (rdr-form->data form)))
;; --- a read that only looks ---------------------------------------------------
;; Whether a text that is still arriving holds a whole form is found by reading it, and
;; a read that may be done again must not run the program's code: what a #= or a record
;; literal, or a tag in what a #_ discards, would run is put off. A keyword stands in
;; for its value, each another one so that no two are a duplicate key, and the count of
;; them in the origin says that the form has still to be read for good.
(define (rdr-put-off)
  (let ((o (rdr-data-read)))
    (and (vector? o) (fixnum? (vector-ref o 10))
         (let ((n (fx+ (vector-ref o 10) 1)))
           (vector-set! o 10 n)
           (keyword "jolt.reader" (string-append "later" (number->string n)))))))
(define (rdr-put-off? o) (let ((n (vector-ref o 10))) (and (fixnum? n) (fx>? n 0))))
;; What a look has passed at its top level -- blank text, a #_ and its form, a #? with no
;; branch for this platform -- the next one need not read again, unless it put something
;; off. The # stands at I, and what it began ends at J.
(define (rdr-pass! s i j)
  (let ((o (rdr-data-read)))
    (when (and (vector? o) (eqv? (vector-ref o 10) 0) (eq? (vector-ref o 0) s))
      (let ((from (rdr-skip-ws s (vector-ref o 11) i)))
        (vector-set! o 11 (if (fx=? from i) j from))))))
;; The first form of O's text, raw as rdr-read-raw has it, rdr-eof when there is none, or
;; rdr-again when only a read that runs the program's code can tell. MORE? says the text
;; may go on: then the answer is rdr-more when it ends before a form does, or right after
;; a token. VALUE? asks for the form's value, which a form with no tag in it has without
;; the program's code: the origin says so (rdr-looked-value?).
(define rdr-more (list 'more))
(define rdr-again (list 'again))
(define (rdr-look o more? edn eof-error? value?)
  (let ((s (vector-ref o 0)) (i (vector-ref o 1)) (made #f))
    (define (look)
      (let-values (((form j) (rdr-read-raw s i o (and eof-error? (not more?)))))
        (cond ((and more? (fx=? j (string-length s))
                    (or (rdr-eof? form) (vector-ref o 8)))
               rdr-more)
              ((rdr-put-off? o) rdr-again)
              ((or (not value?) (rdr-eof? form) (vector-ref o 9)) form)
              (else (let ((v (rdr-form->value form))) (set! made 'made) v)))))
    (vector-set! o 7 #f)
    (vector-set! o 8 #f)
    (vector-set! o 9 #f)
    (vector-set! o 10 0)
    (vector-set! o 11 i)
    (let ((form
            (rdr-under o edn
              (lambda ()
                (if more?
                    (jolt-catch-when (e ((rdr-eof-error? e) rdr-more)
                                        ((rdr-put-off? o) rdr-again))
                      (look))
                    (look))))))
      (vector-set! o 10 made)
      form)))
(define (rdr-looked-value? o) (eq? (vector-ref o 10) 'made))
;; Run LOOK, which looks at the text of the origin (O) answers and -> (values form o), as
;; rdr-call-standing runs a read. An error after something was put off says nothing about
;; the text: a read that runs the program's code will tell.
(define (rdr-call-looking o stand! edn look)
  (sa-call-with-escape-continuation
    (lambda (k)
      (rdr-call-standing o
        (lambda (o at peek?)
          (when (rdr-put-off? o) (vector-set! o 10 #f) (k rdr-again o))
          (stand! o at peek?))
        edn look))))
;; The value of the FORM a look at O found, which is where the program's code runs, once.
(define (rdr-look-value form o stand! edn eof-error?)
  (define (value o read)
    (rdr-call-standing (lambda () o) stand! edn
      (lambda () (rdr-under o edn (lambda () (rdr-form->value (read)))))))
  (cond
    ((eq? form rdr-again)
     (let ((s (vector-ref o 0)) (i (vector-ref o 1)))
       (let ((o (rdr-make-origin s i (vector-ref o 2) (vector-ref o 3) (vector-ref o 4) (vector-ref o 5))))
         (value o (lambda ()
                    (let-values (((form j) (rdr-read-raw s i o eof-error?)))
                      form))))))
    (else (value o (lambda () form)))))

;; The look for a form off a stream, which is left standing past it: START is rdr-read-off's.
;; -> #(form o k stand! unmoved?), FORM as rdr-look has it.
(define (rdr-look-off start edn eof-error? value?)
  (let-values (((o more! waits? stand! unmoved?) (start)))
    (let*-values (((form o)
                   (if more!
                       (rdr-arrive o more! waits? stand! edn eof-error? value?)
                       (rdr-call-looking (lambda () o) stand! edn
                         (lambda () (values (rdr-look o #f edn eof-error? value?) o)))))
                  ((k peek?) (if (rdr-eof? form)
                                 (values (string-length (vector-ref o 0)) #t)
                                 (rdr-stop o))))
      (stand! o k peek?)
      (vector form o k stand! unmoved?))))
;; ONE form off a stream, as data. LOCKED runs a thunk with the stream to itself: START,
;; the look for the form, and what leaves the stream standing past it. A value that runs the
;; program's code is made after that, as that code may well wait for another thread that reads.
;;
;; START -> (values o more! waits? stand! unmoved?): the first three are rdr-arrive's, or O
;; has all of the text and MORE! is #f. (STAND! o k peek?) leaves the stream at K (rdr-stop),
;; whether it has done so before or not: a value that raises takes the stream back to where
;; the JVM's reader would have stopped, unless something has read on (UNMOVED?). EDN is
;; rdr-under's; EOF-ERROR? makes the end of the input an error. RESULT is called with the
;; value, whether there was one, and the origin and index that rdr-taken answers the text for.
(define (rdr-read-off locked start edn eof-error? result)
  (unless edn (rdr-check-read-eval))
  (let* ((found (locked (lambda () (rdr-look-off start edn eof-error? #t))))
         (form (vector-ref found 0)) (o (vector-ref found 1)) (k (vector-ref found 2)))
    (cond
      ((rdr-eof? form) (result jolt-nil #f o k))
      ((rdr-looked-value? o) (result form #t o k))
      (else
       (let ((stand! (vector-ref found 3)) (unmoved? (vector-ref found 4)))
         (result (rdr-look-value form o
                                 (lambda (o k peek?)
                                   (locked (lambda () (when (unmoved?) (stand! o k peek?)))))
                                 edn eof-error?)
                 #t o k))))))

;; --- the reader-extension seam (stdlib/jolt/reader.clj wraps these) ----------
;; raw? picks the tier: #f hands the fn the next FORM, #t hands it the source
;; string and the index just past the dispatch character.
(def-var! "jolt.host" "set-dispatch-macro!" rdr-set-dispatch-macro!)
(def-var! "jolt.host" "remove-dispatch-macro!" rdr-remove-dispatch-macro!)
(def-var! "jolt.host" "dispatch-macros" rdr-dispatch-macro-map)
;; the ~{}/~() split behind #$, so clojure.core.strint's << expands through
;; exactly the same grammar instead of a second copy of it.
(def-var! "jolt.host" "interpolate-parts" rdr-interpolate-parts)
(def-var! "clojure.core" "read-string" jolt-read-string)

;; --- a form that is still arriving ---------------------------------------------
;; A read off standard input or a Reader of the program's has to take its text a piece at
;; a time, and no more of it than the form needs, since waiting for more may never end. A
;; small scan of the pieces says when to look for a whole form (rdr-look): once a bracket
;; or a string has closed, or a token ended, outside of any bracket. It knows nothing of
;; the text a dispatch macro of the program's reads, so where the next piece would have to
;; be waited for a line that holds code is looked at as well: every one while the text is
;; short, and past ARRIVING-SMALL when it has doubled, since a look reads it all again.
(define arriving-small 4096)
;; Moves Z over S from FROM on. Z is #(depth mode whole? code?): how deep in brackets the
;; text leaves off, and in what: code, a token, a comment, a string, right after a # that
;; starts something, or right after the backslash of a character (escape) or in a string;
;; whether a form may have ended, and whether there was code at all, since the two were
;; last cleared.
(define (arriving-scan! z s from)
  (let ((end (string-length s)))
    (let loop ((k from) (depth (vector-ref z 0)) (mode (vector-ref z 1))
               (whole? (vector-ref z 2)) (code? (vector-ref z 3)))
      (define (code c whole?)
        (case c
          ((#\( #\[ #\{) (loop (fx+ k 1) (fx+ depth 1) 'code whole? #t))
          ((#\) #\] #\}) (loop (fx+ k 1) (fx- depth 1) 'code (or whole? (fx<=? depth 1)) #t))
          ((#\") (loop (fx+ k 1) depth 'string whole? #t))
          ((#\\) (loop (fx+ k 1) depth 'escape whole? #t))
          ((#\#) (loop (fx+ k 1) depth 'hash whole? #t))
          ((#\' #\@ #\^ #\` #\~) (loop (fx+ k 1) depth 'code whole? #t))
          ((#\;) (loop (fx+ k 1) depth 'comment whole? code?))
          (else (if (rdr-ws? c)
                    (loop (fx+ k 1) depth 'code whole? code?)
                    (loop (fx+ k 1) depth 'token whole? #t)))))
      (if (fx>=? k end)
          (begin (vector-set! z 0 depth) (vector-set! z 1 mode)
                 (vector-set! z 2 whole?) (vector-set! z 3 code?))
          (let ((c (string-ref s k)))
            (case mode
              ((code) (code c whole?))
              ((token) (if (rdr-terminator? c)
                           (code c (or whole? (fx<=? depth 0)))
                           (loop (fx+ k 1) depth 'token whole? code?)))
              ((hash) (case c
                        ((#\!) (loop (fx+ k 1) depth 'comment whole? code?))
                        ((#\_ #\= #\?) (loop (fx+ k 1) depth 'code whole? code?))
                        ((#\#) (loop (fx+ k 1) depth 'token whole? code?))
                        (else (code c whole?))))
              ((string) (case c
                          ((#\") (loop (fx+ k 1) depth 'code (or whole? (fx<=? depth 0)) code?))
                          ((#\\) (loop (fx+ k 1) depth 'string-escape whole? code?))
                          (else (loop (fx+ k 1) depth 'string whole? code?))))
              ((string-escape) (loop (fx+ k 1) depth 'string whole? code?))
              ((escape) (loop (fx+ k 1) depth 'token whole? code?))
              (else (loop (fx+ k 1) depth (if (memv c '(#\newline #\return)) 'code 'comment)
                          whole? code?))))))))

;; O past what a look at it has passed, which it keeps the text of (rdr-taken).
(define (rdr-origin-drop! o)
  (let ((i (vector-ref o 1)) (k (vector-ref o 11)))
    (when (fx>? k i)
      (when (vector-ref o 2)
        (let-values (((line col skip-lf pending) (rdr-origin-advance o k)))
          (vector-set! o 2 line) (vector-set! o 3 col)
          (vector-set! o 4 skip-lf) (vector-set! o 5 pending)
          (vector-set! o 6 #f)))
      (vector-set! o 12 (cons (substring (vector-ref o 0) i k) (vector-ref o 12)))
      (vector-set! o 1 k))))
;; An origin like O with PIECES, the newest first, after the text O has left. It stands at
;; the end of it all.
(define (rdr-origin-grow o pieces)
  (let* ((s (vector-ref o 0))
         (t (string-join-back (append pieces (list (substring s (vector-ref o 1) (string-length s))))))
         (g (rdr-make-origin t 0 (vector-ref o 2) (vector-ref o 3) (vector-ref o 4) (vector-ref o 5))))
    (vector-set! g 7 (string-length t))
    (vector-set! g 12 (vector-ref o 12))
    g))
;; The strings of L, which are in the order last to first, as one.
(define (string-join-back l)
  (if (and (pair? l) (null? (cdr l)))
      (car l)
      (let* ((n (let sum ((l l) (n 0)) (if (null? l) n (sum (cdr l) (fx+ n (string-length (car l)))))))
             (out (make-string n)))
        (let next ((l l) (end n))
          (if (null? l)
              out
              (let* ((s (car l)) (start (fx- end (string-length s))))
                (let copy ((k 0))
                  (when (fx<? k (string-length s))
                    (string-set! out (fx+ start k) (string-ref s k))
                    (copy (fx+ k 1))))
                (next (cdr l) start)))))))
;; What the read that O is of took of its stream, up to K.
(define (rdr-taken o k)
  (string-join-back (cons (substring (vector-ref o 0) (vector-ref o 1) k) (vector-ref o 12))))
(define (rdr-taken-before o)
  (let sum ((l (vector-ref o 12)) (n 0))
    (if (null? l) n (sum (cdr l) (fx+ n (string-length (car l)))))))

;; The first form in the text of O and what MORE! adds to it: MORE! answers the next piece,
;; not empty, or #f at the end. -> (values form o), FORM as rdr-look has it and O the origin
;; it was found under. WAITS? answers whether the next piece would have to be waited for.
;; The rest are rdr-look's and rdr-call-standing's; a MORE! that raises leaves the stream
;; past all there was.
(define (rdr-arrive o more! waits? stand! edn eof-error? value?)
  (define scan (vector 0 'code #f #f))
  (define fresh? #t)
  (define pieces '())
  (define len 0)
  (define (look more?) (rdr-look o more? edn eof-error? value?))
  (define (left) (fx- (string-length (vector-ref o 0)) (vector-ref o 1)))
  (define (gathered)
    (unless (null? pieces)
      (set! o (rdr-origin-grow o pieces))
      (set! pieces '())
      (set! len 0))
    o)
  (define (try)
    (let ((form (if (fx=? (left) 0) rdr-more (look #t))))
      (cond
        ((not (eq? form rdr-more)) (values form o))
        (else
         (when (vector-ref o 11) (rdr-origin-drop! o))
         (vector-set! o 7 (string-length (vector-ref o 0)))
         (vector-set! o 8 #f)
         (when fresh? (set! fresh? #f) (arriving-scan! scan (vector-ref o 0) (vector-ref o 1)))
         (vector-set! scan 2 #f)
         (vector-set! scan 3 #f)
         (gather)))))
  (define (gather)
    (let ((piece (more!)))
      (cond
        ((not piece) (gathered) (let ((form (look #f))) (values form o)))
        (else
         (set! pieces (cons piece pieces))
         (set! len (fx+ len (string-length piece)))
         (arriving-scan! scan piece 0)
         (cond ((or (vector-ref scan 2) (line-to-look-at? piece)) (gathered) (try))
               (else (gather)))))))
  (define (line-to-look-at? piece)
    (and (vector-ref scan 3)
         (memv (string-ref piece (fx- (string-length piece) 1)) '(#\newline #\return))
         (or (fx<? (fx+ (left) len) arriving-small) (fx>=? len (left)))
         (waits?)))
  (rdr-call-looking gathered stand! edn try))

;; Text as a java.io.LineNumberReader hands it over, each \r and \r\n a \n: the
;; string itself when it has no \r.
(define (fold-line-endings s)
  (let ((n (string-length s)))
    (let find ((k 0))
      (cond
        ((fx=? k n) s)
        ((not (char=? (string-ref s k) #\return)) (find (fx+ k 1)))
        (else
         (let ((out (make-string n)))
           (let loop ((k 0) (j 0))
             (if (fx=? k n)
                 (substring out 0 j)
                 (let ((c (string-ref s k)))
                   (string-set! out j (if (char=? c #\return) #\newline c))
                   (loop (if (and (char=? c #\return) (fx<? (fx+ k 1) n)
                                  (char=? (string-ref s (fx+ k 1)) #\newline))
                             (fx+ k 2)
                             (fx+ k 1))
                         (fx+ j 1)))))))))))
;; java.lang.String.trim: strips every char at or below U+0020 from both ends.
;; read+string trims the text it returns with it.
(define (jstring-trim s)
  (let* ((n (string-length s))
         (a (let loop ((k 0)) (if (and (fx<? k n) (char<=? (string-ref s k) #\space)) (loop (fx+ k 1)) k)))
         (b (let loop ((k n)) (if (and (fx>? k a) (char<=? (string-ref s (fx- k 1)) #\space)) (loop (fx- k 1)) k))))
    (substring s a b)))

;; --- the reader *in* is ---------------------------------------------------------
;; Standard input and with-in-str's string alike: 50-io.clj's *in* is a thin reify over
;; one of these. A JVM *in* is a LineNumberingPushbackReader, one pushed-back character
;; above a LineNumberReader that folds \r, \n and \r\n to one \n, and this is one over text
;; it holds. Its state:
;;   text, pos   what is held, as it came, \r and all, and how far that has been read
;;   ahead       what is known of the next character, or #f:
;;               lf      it may be the \n of a \r\n whose \r a character read has folded:
;;                       passed over, but handed on by a bulk read, which folds nothing
;;               line    the same after a readLine, and passed over by any read
;;               peeked  it is in the pushback: read, its line end folded, and unread
;;   pushed      the code of another character that is, one the program unread, or #f
;;   start? was-start?   atLineStart, and what an unread puts it back to
;;   line col skip-lf pending   lnpr-advance's counters, as they stand at the character
;;               AT, which POS may have left behind: they are moved on when they are needed
;;   capture     the strings read since captureString, the newest first, or #f
;;   stdin?      more text comes from standard input: from its three seams, the next line
;;               without its end, the characters that have arrived, and whether some have
;; What reads or moves it runs under its monitor, which a fiber parks for: a line, a form
;; or a character goes to one thread whole. A form's data readers, and its #=, run once
;; that is over, as the program's code may well wait for another thread that reads.
(define-record-type txr
  (fields (mutable text) (mutable pos) (mutable ahead) (mutable pushed)
          (mutable start?) (mutable was-start?) (mutable closed?)
          (mutable line) (mutable col) (mutable skip-lf) (mutable pending) (mutable at)
          (mutable capture) stdin? monitor)
  (nongenerative jolt-text-reader-v1))
(define (make-text-reader s stdin?)
  (make-txr s 0 #f #f #t #t #f 1 1 #f #f 0 #f stdin? (make-lazy-monitor)))
;; Nothing but another thread can come between, and a string's reader calls no code that
;; could start the first.
(define-syntax txr-locked
  (syntax-rules ()
    ((_ t e1 e2 ...)
     (if (or jolt-mt? (txr-stdin? t))
         (jolt-call-with-monitor (txr-monitor t) (lambda () e1 e2 ...))
         (let () e1 e2 ...)))))
(define (txr-throw-io msg) (jolt-throw (jolt-host-throwable "java.io.IOException" msg)))
(define (txr-open! t) (when (txr-closed? t) (txr-throw-io "Stream closed")))
(define (txr-peeked? t) (eq? (txr-ahead t) 'peeked))
(define (txr-owes-lf? t) (or (eq? (txr-ahead t) 'lf) (eq? (txr-ahead t) 'line)))
(define (txr-fold c) (if (char=? c #\return) #\newline c))
;; The code an unread is given, as a char or an int: the JVM keeps 16 bits of one, and
;; here, where a char is a whole code point, any that is one stays whole.
(define (txr-code x)
  (if (number? x)
      (let ((n (jnum->exact x)))
        (if (and (fixnum? n) (fx<=? 0 n #x10FFFF)) n (bitwise-and n #xffff)))
      (char-or-unit->integer x)))
;; ...as text, which can't hold half of a surrogate pair
(define (txr-code-string n)
  (string (integer->char (if (fx<=? #xD800 n #xDFFF) #xFFFD n))))

;; the seams of standard input, late: the host defines them after this file, and a
;; program may rebind them
(define txr-seam-line (jolt-var "clojure.core" "__stdin-read-line"))
(define txr-seam-chunk (jolt-var "clojure.core" "__stdin-read-chunk"))
(define txr-seam-ready (jolt-var "clojure.core" "__stdin-ready?"))
(define (txr-seam v)
  (let ((x (jolt-invoke (jolt-var-get v))))
    (if (jolt-nil? x) #f x)))
;; More text after what is held, all of which has been read. -> is there any?
(define (txr-fill! t)
  (let ((more (and (txr-stdin? t) (txr-seam txr-seam-chunk))))
    (when more
      (txr-count! t)
      (txr-text-set! t more)
      (txr-pos-set! t 0)
      (txr-at-set! t 0))
    (and more #t)))

;; The counters, moved on to where the reading is.
(define (txr-count! t)
  (let ((at (txr-at t)) (p (txr-pos t)))
    (when (fx<? at p)
      (let-values (((line col skip-lf pending)
                    (lnpr-advance (txr-text t) at p (txr-line t) (txr-col t) (txr-skip-lf t) (txr-pending t))))
        (txr-line-set! t line)
        (txr-col-set! t col)
        (txr-skip-lf-set! t skip-lf)
        (txr-pending-set! t pending)
        (txr-at-set! t p)))))
;; The end of the input ends the line it is in, once.
(define (txr-end-line! t)
  (txr-count! t)
  (when (txr-pending t)
    (txr-line-set! t (+ (txr-line t) 1))
    (txr-pending-set! t #f)))
;; -> (values line column): a peeked character's line end is counted, and its column not.
(define (txr-position t)
  (txr-count! t)
  (if (txr-peeked? t)
      (let*-values (((p) (txr-pos t))
                    ((line col skip-lf pending)
                     (lnpr-advance (txr-text t) p (fx+ p 1) (txr-line t) (txr-col t) (txr-skip-lf t) #f)))
        (values line (- col 1)))
      (values (txr-line t) (txr-col t))))

(define (txr-capture! t s)
  (when (txr-capture t) (txr-capture-set! t (cons s (txr-capture t)))))
(define (txr-captured t) (string-join-back (txr-capture t)))
;; ...without its last character, which an unread takes back
(define (txr-uncapture! t)
  (when (txr-capture t)
    (let* ((s (txr-captured t)) (n (string-length s)))
      (when (fx=? n 0)
        (jolt-throw (jolt-host-throwable "java.lang.StringIndexOutOfBoundsException" "Index -1 out of bounds for length 0")))
      (txr-capture-set! t (list (substring s 0 (fx- n 1)))))))

(define (txr-now-start! t start?)
  (txr-was-start?-set! t (txr-start? t))
  (txr-start?-set! t start?))
;; The code of the next character, folded, or #f at the end of the input.
(define (txr-next! t)
  (let ((pushed (txr-pushed t)))
    (if pushed
        (begin
          (txr-pushed-set! t #f)
          (txr-col-set! t (if (fx=? pushed 10) 1 (+ (txr-col t) 1)))
          pushed)
        (let loop ()
          (let ((s (txr-text t)) (p (txr-pos t)))
            (cond
              ((fx<? p (string-length s))
               (let ((c (string-ref s p)))
                 (txr-pos-set! t (fx+ p 1))
                 (cond
                   ((and (char=? c #\newline) (txr-owes-lf? t)) (txr-ahead-set! t #f) (loop))
                   ((char=? c #\return) (txr-ahead-set! t 'lf) 10)
                   (else (txr-ahead-set! t #f) (char->integer c)))))
              ((txr-fill! t) (loop))
              (else (txr-end-line! t) (txr-col-set! t 1) #f)))))))
;; read()
(define (txr-read-char t)
  (txr-locked t
    (txr-open! t)
    (let ((c (txr-next! t)))
      (txr-now-start! t (or (not c) (fx=? c 10)))
      (when (and c (txr-capture t)) (txr-capture! t (txr-code-string c)))
      (or c -1))))

;; unread(int), of a code. The character just read is the usual one, and that is a step back.
(define (txr-room! t n)
  (when (fx>? (fx+ n (if (or (txr-pushed t) (txr-peeked? t)) 1 0)) 1)
    (txr-throw-io "Pushback buffer overflow")))
(define (txr-unread-char! t c)
  (txr-locked t
    (txr-open! t)
    (txr-room! t 1)
    (let ((p (txr-pos t)))
      (cond
        ((and (fx<? (txr-at t) p)
              (fx=? c (char->integer (txr-fold (string-ref (txr-text t) (fx- p 1))))))
         (txr-pos-set! t (fx- p 1))
         (txr-ahead-set! t 'peeked))
        (else
         (txr-count! t)
         (txr-col-set! t (- (txr-col t) 1))
         (txr-pushed-set! t c))))
    (txr-start?-set! t (txr-was-start? t))
    (txr-uncapture! t)
    jolt-nil))
;; unread(char[]) is PushbackReader's own, which knows of no column, line start or capture.
(define (txr-unread-text! t s)
  (txr-locked t
    (txr-open! t)
    (txr-room! t (string-length s))
    (txr-count! t)
    (when (fx=? (string-length s) 1) (txr-pushed-set! t (char->integer (string-ref s 0))))
    jolt-nil))

;; readLine(): the first character is read as read() does, the rest by the
;; LineNumberReader below the pushback.
(define (txr-read-line t)
  (txr-locked t
    (txr-open! t)
    (let ((pushed (txr-pushed t)) (held (fx- (string-length (txr-text t)) (txr-pos t))))
      (if (and (txr-stdin? t) (not pushed) (not (txr-ahead t)) (fx=? held 0))
          (txr-stdin-line! t)
          (let ((c (txr-next! t)))
            (cond
              ((not c) (txr-now-start! t #t) jolt-nil)
              ((fx=? c 10) (txr-now-start! t #t) (txr-capture! t "\n") "")
              (else (txr-rest-of-line! t c pushed))))))))
;; ...with nothing held: the line as standard input's seam has it.
(define (txr-stdin-line! t)
  (let ((line (txr-seam txr-seam-line)))
    (cond
      ((not line) (txr-now-start! t #t) (txr-end-line! t) (txr-col-set! t 1) jolt-nil)
      ((string=? line "") (txr-now-start! t #t) (txr-line-over! t) (txr-capture! t "\n") "")
      ;; an empty line that a \r ends comes with its end, whose \r alone has been read
      ((bare-cr-line? line)
       (txr-now-start! t #t)
       (txr-count! t)
       (txr-text-set! t line)
       (txr-at-set! t 0)
       (txr-pos-set! t 1)
       (txr-ahead-set! t 'lf)
       (txr-capture! t "\n")
       "")
      (else
       (txr-line-over! t)
       (txr-was-start?-set! t #f)
       (txr-start?-set! t #t)
       (txr-capture! t line)
       (txr-capture! t "\n")
       line))))
;; A line that was never held has been read.
(define (txr-line-over! t)
  (txr-count! t)
  (txr-line-set! t (+ (txr-line t) 1))
  (txr-col-set! t 1)
  (txr-skip-lf-set! t #f)
  (txr-pending-set! t #f))
;; The line that starts with C, just read, which was PUSHED or is the last of the text.
(define (txr-rest-of-line! t c pushed)
  (when (and pushed (txr-owes-lf? t))
    (when (and (or (fx<? (txr-pos t) (string-length (txr-text t))) (txr-fill! t))
               (char=? (string-ref (txr-text t) (txr-pos t)) #\newline))
      (txr-pos-set! t (fx+ (txr-pos t) 1)))
    (txr-ahead-set! t #f))
  (let* ((s (txr-text t)) (n (string-length s)) (from (txr-pos t))
         (e (let loop ((e from))
              (if (or (fx=? e n) (memv (string-ref s e) '(#\newline #\return))) e (loop (fx+ e 1)))))
         (head (if pushed
                   (string-append (txr-code-string c) (substring s from e))
                   (substring s (fx- from 1) e)))
         (more (and (fx=? e n) (txr-stdin? t) (txr-seam txr-seam-line)))
         (line (if (and more (not (bare-cr-line? more))) (string-append head more) head)))
    (cond
      ((fx<? e n)
       (let* ((cr? (char=? (string-ref s e) #\return))
              (lf? (and cr? (fx<? (fx+ e 1) n) (char=? (string-ref s (fx+ e 1)) #\newline))))
         (txr-pos-set! t (fx+ e (if lf? 2 1)))
         (when (and cr? (not lf?)) (txr-ahead-set! t 'line))
         (txr-count! t)))
      (else
       (txr-pos-set! t n)
       (cond
         (more (txr-line-over! t)
               (when (string=? more "\r") (txr-ahead-set! t 'line)))
         (else (txr-end-line! t) (txr-col-set! t 1)))))
    (txr-was-start?-set! t #f)
    (txr-start?-set! t #t)
    ;; readLine is nil for what is left when nothing is
    (txr-capture! t (string-append line (if (and (fx=? from n) (not more)) "null\n" "\n")))
    line))
;; Standard input's seam has the end with an empty line that a \r ends.
(define (bare-cr-line? line) (and (fx>? (string-length line) 0) (char=? (string-ref line 0) #\return)))

;; What the bulk reads take: up to N characters, #f at the end of the input. The first is
;; waited for, and the rest are what is held. A line is counted, and a column is not.
(define (txr-take! t n)
  (let ((pushed (txr-pushed t)))
    (cond
      (pushed
       (txr-pushed-set! t #f)
       (string-append (txr-code-string pushed) (txr-take-after! t (- n 1))))
      ((txr-peeked? t)
       (let-values (((line col) (txr-position t)))
         (let ((c (string-ref (txr-text t) (txr-pos t))))
           (txr-pos-set! t (fx+ (txr-pos t) 1))
           (txr-count! t)
           (txr-col-set! t col)
           (txr-ahead-set! t (and (char=? c #\return) 'lf))
           (string-append (string (txr-fold c)) (txr-take-after! t (- n 1))))))
      (else
       (let loop ()
         (let ((s (txr-take-held! t n)))
           (cond ((fx>? (string-length s) 0) s)
                 ((txr-fill! t) (loop))
                 (else (txr-end-line! t) #f))))))))
;; ...after one that was pushed back: a string found at its end has ended its line.
(define (txr-take-after! t n)
  (let ((s (txr-take-held! t n)))
    (when (and (> n 0) (string=? s "") (not (txr-stdin? t))) (txr-end-line! t))
    s))
(define (txr-take-held! t n)
  (let ((s (txr-text t)) (col (begin (txr-count! t) (txr-col t))))
    (when (and (eq? (txr-ahead t) 'line) (fx<? (txr-pos t) (string-length s)))
      (when (char=? (string-ref s (txr-pos t)) #\newline) (txr-pos-set! t (fx+ (txr-pos t) 1)))
      (txr-ahead-set! t #f))
    (let* ((p (txr-pos t)) (e (fx+ p (min n (fx- (string-length s) p)))))
      (when (fx<? p e)
        (txr-pos-set! t e)
        (txr-ahead-set! t (and (char=? (string-ref s (fx- e 1)) #\return) 'lf)))
      (txr-count! t)
      (txr-col-set! t col)
      (substring s p e))))
;; read(char[]) and what is made of it, N > 0
(define (txr-read-text t n)
  (txr-locked t (txr-open! t) (or (txr-take! t n) jolt-nil)))
(define (txr-skip t n)
  (let ((n (jnum->exact n)))
    (when (< n 0) (throw-jvm 'IllegalArgumentException "skip value is negative"))
    (txr-locked t
      (txr-open! t)
      (let loop ((left n))
        (let ((s (and (> left 0) (txr-take! t (min left 8192)))))
          (if s (loop (- left (string-length s))) (- n left)))))))

;; ready() and close() do not wait for a read that is waiting, so they take no lock:
;; the one looks at what was held a moment ago, and the other sets a flag.
(define (txr-ready? t)
  (txr-open! t)
  (or (not (txr-stdin? t))
      (and (txr-pushed t) #t)
      (let ((s (txr-text t)) (p (txr-pos t)))
        (or (fx<? (if (and (txr-owes-lf? t) (fx<? p (string-length s)) (char=? (string-ref s p) #\newline))
                      (fx+ p 1)
                      p)
                  (string-length s))
            (and (txr-seam txr-seam-ready) #t)))))

;; --- its forms
;; What a form read reads: an origin for the text left, a pushed character put in front.
;; That one was counted by whoever read it: it moves the column on, unless it is a \n.
(define (txr-origin t)
  (let ((s (txr-text t)) (p (txr-pos t)) (pushed (txr-pushed t)))
    (txr-count! t)
    (let ((p (if (and (txr-owes-lf? t) (fx<? p (string-length s)) (char=? (string-ref s p) #\newline))
                 (fx+ p 1)
                 p)))
      (if pushed
          (rdr-make-origin (string-append (if (fx=? pushed 13) " " (txr-code-string pushed))
                                          (substring s p (string-length s)))
                           0
                           (if (fx=? pushed 10) (- (txr-line t) 1) (txr-line t))
                           (txr-col t) #f (txr-pending t))
          (rdr-make-origin s p (txr-line t) (txr-col t) (txr-skip-lf t) (txr-pending t))))))
;; ...and what it takes when that does not do, passing over the \n of a \r\n that is read.
(define (txr-more! t)
  (and (txr-stdin? t)
       (let ((lf? (and (txr-owes-lf? t) (fx=? (txr-pos t) (string-length (txr-text t))))))
         (define (more!)
           (let ((s (txr-seam txr-seam-chunk)))
             (cond
               ((not (and s lf?)) s)
               ((char=? (string-ref s 0) #\newline)
                (set! lf? #f)
                (if (fx=? (string-length s) 1) (more!) (substring s 1 (string-length s))))
               (else (set! lf? #f) s))))
         more!)))
;; A read under O leaves T at K, having seen the character there when PEEK?.
(define (txr-stand! t o k peek?)
  (let* ((s (vector-ref o 0)) (i (vector-ref o 1)) (n (string-length s)) (end? (and peek? (fx=? k n))))
    (txr-text-set! t s)
    (txr-at-set! t i)
    (txr-line-set! t (vector-ref o 2))
    (txr-col-set! t (vector-ref o 3))
    (txr-skip-lf-set! t (vector-ref o 4))
    (txr-pending-set! t (vector-ref o 5))
    (txr-pos-set! t k)
    (txr-pushed-set! t #f)
    (txr-ahead-set! t (cond ((and peek? (fx<? k n)) 'peeked)
                            ((and (fx>? k i) (char=? (string-ref s (fx- k 1)) #\return)) 'lf)
                            (else #f)))
    (txr-was-start?-set! t (and (not peek?) (fx>? k (fx+ i 1))
                                (memv (string-ref s (fx- k 2)) '(#\newline #\return))
                                #t))
    (txr-start?-set! t end?)
    (when end? (txr-end-line! t) (txr-col-set! t 1))
    (when (txr-capture t) (txr-capture! t (fold-line-endings (rdr-taken o k))))))
;; One form off T: RESULT is called with its value, whether there was one, and, when TEXT?,
;; what the read took, as read+string has it: with captureString before the read, and
;; getString after it. EDN and EOF-ERROR? are rdr-read-off's.
(define (txr-read t edn eof-error? text? result)
  (rdr-read-off (lambda (thunk) (txr-locked t (thunk)))
                (lambda () (txr-start-look t edn (if text? '() (txr-capture t))))
                edn eof-error?
    (lambda (v found? o k)
      (when text? (txr-capture-set! t #f))
      (result v found? (if text? (jstring-trim (fold-line-endings (rdr-taken o k))) "")))))
;; What rdr-read-off's START answers for a look at T, CAPTURED being what captureString has
;; kept before it.
(define (txr-start-look t edn captured)
  (define stood '())
  (when (txr-closed? t)
    (jolt-throw (rdr-reader-exception (txr-origin t)
                                      (jolt-host-throwable "java.io.IOException" "Stream closed") edn)))
  (values (txr-origin t) (txr-more! t) (lambda () (not (txr-seam txr-seam-ready)))
          (lambda (o k peek?)
            (txr-capture-set! t captured)
            (txr-stand! t o k peek?)
            (set! stood (txr-place t)))
          (lambda () (for-all eqv? stood (txr-place t)))))
;; What moves when T is read.
(define (txr-place t) (list (txr-text t) (txr-at t) (txr-pos t) (txr-ahead t) (txr-pushed t)))
;; Take the blank text T stands before. An owed \n is part of it.
(define (txr-skip-blank! t)
  (let ((c (txr-read-char t)))
    (cond ((eqv? c -1) (void))
          ((rdr-ws? (integer->char c)) (txr-skip-blank! t))
          (else (txr-unread-char! t c)))))
;; The next form off T as text for the compiler to read, or nil when there is no other:
;; [text line column error], where LINE and COLUMN are the text's in the stream and ERROR
;; is nil or the exception of a form that does not read. T is left where a read of the form
;; leaves it, past the blank text after it when BLANK?.
;; WAITING is nil or a function called each time the rest of a form has to be waited for.
(define (txr-read-source t blank? waiting)
  (define text "")
  (define (start)
    (let-values (((o more! waits? stand! unmoved?) (txr-start-look t #f (txr-capture t))))
      (values o
              (and more! (lambda ()
                           (when (and (not (jolt-nil? waiting)) (waits?)) (jolt-invoke waiting))
                           (more!)))
              waits?
              (lambda (o k peek?) (set! text (rdr-taken o k)) (stand! o k peek?))
              unmoved?)))
  (define at #f)
  (define found #f)
  (define error
    (txr-locked t
      (txr-skip-blank! t)
      (set! at (txr-origin t))
      (let ((e (jolt-catch-when (e ((rdr-error-data e) e))
                 (set! found (rdr-look-off start #f #f #f))
                 #f)))
        (when (jolt-truthy? blank?) (txr-skip-blank! t))
        e)))
  (cond ((and found (rdr-eof? (vector-ref found 0))) jolt-nil)
        (else (jolt-vector text (vector-ref at 2) (vector-ref at 3)
                           (if error (txr-source-error error text at) jolt-nil)))))
;; The exception that TEXT raises when it is read as source, its positions counted on from
;; the origin AT. E is what the look for its form raised.
(define (txr-source-error e text at)
  (jolt-unwrap-throw
    (guard (again (#t again))
      (parameterize ((rdr-piece (vector text 0 (vector-ref at 2) (vector-ref at 3)))
                     (rdr-source-file #f))       ; it is no file's
        (rdr-read-top text 0 (string-length text)))
      e)))

(define (txr-read-form t eof-error? eof-value)
  (txr-read t #f (jolt-truthy? eof-error?) #f (lambda (v found? text) (if found? v eof-value))))
(define (txr-read-edn t make eof-error? eof-value)   ; jolt-read-edn-string's MAKE
  (txr-read t (rdr-edn-maker make) (jolt-truthy? eof-error?) #f
            (lambda (v found? text) (if found? v eof-value))))
(define (txr-read+string t eof-error? eof-value)
  (txr-read t #f (jolt-truthy? eof-error?) #t
            (lambda (v found? text) (jolt-vector (if found? v eof-value) text))))
(define (txr-get-string! t)
  (if (txr-capture t)
      (let ((s (txr-captured t))) (txr-capture-set! t #f) s)
      jolt-nil))

;; A reader of standard input that has read nothing yet. *in* is over the first one made
;; (50-io.clj), which is txr-of-stdin.
(define txr-of-stdin #f)
(def-var! "clojure.core" "__stdin-reader"
  (lambda ()
    (let ((t (make-text-reader "" #t)))
      (unless txr-of-stdin (set! txr-of-stdin t))
      t)))
(def-var! "clojure.core" "__text-reader"
  (lambda (s)
    (make-text-reader (if (string? s) s (jolt-cast-throw s "java.lang.String" (jolt-null-invoke "String.length()" "s")))
                      #f)))
(def-var! "clojure.core" "__text-read-source" txr-read-source)
(def-var! "clojure.core" "__text-read-char" txr-read-char)
(def-var! "clojure.core" "__text-unread"
  (lambda (t c)
    (when (jolt-nil? c)
      (throw-jvm 'NullPointerException "Cannot read the array length because \"cbuf\" is null"))
    (txr-unread-char! t (txr-code c))))
(def-var! "clojure.core" "__text-read-line" txr-read-line)
(def-var! "clojure.core" "__text-read-form" txr-read-form)
(def-var! "clojure.core" "__text-read-edn" txr-read-edn)
(def-var! "clojure.core" "__text-read+string" txr-read+string)
(def-var! "clojure.core" "__text-skip" txr-skip)
(def-var! "clojure.core" "__text-ready?" txr-ready?)
(def-var! "clojure.core" "__text-close" (lambda (t) (txr-closed?-set! t #t) jolt-nil))
(def-var! "clojure.core" "__text-line-start?" txr-start?)
(def-var! "clojure.core" "__text-line"
  (lambda (t) (txr-locked t (let-values (((line col) (txr-position t))) line))))
(def-var! "clojure.core" "__text-column"
  (lambda (t) (txr-locked t (let-values (((line col) (txr-position t))) col))))
;; the next getLineNumber answers N, whatever has been read and unread
(def-var! "clojure.core" "__text-set-line"
  (lambda (t n)
    (txr-locked t
      (let-values (((line col) (txr-position t)))
        (txr-line-set! t (+ (txr-line t) (- (jnum->exact n) line)))
        jolt-nil))))
(def-var! "clojure.core" "__text-capture" (lambda (t) (txr-capture-set! t '()) jolt-nil))
(def-var! "clojure.core" "__text-get-string" (lambda (t) (txr-locked t (txr-get-string! t))))
