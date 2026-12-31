;; Chez-side Clojure data reader.
;;
;; The data half of runtime read/eval: a recursive-descent reader that parses
;; ONE Clojure form off a string and produces jolt runtime values. Two host
;; seams hang off it:
;;   read-string  : string -> first form (clojure.core seam, src 772)
;;   __parse-next : string -> [form rest] | nil  (the *in* family seam, src 801)
;; read / read+string / with-in-str / line-seq / clojure.edn are Clojure over
;; these (jolt-core/clojure/core/50-io.clj, stdlib/clojure/edn.clj).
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

;; A unique sentinel meaning "no form here" (EOF, or a close delimiter that the
;; caller — read-seq — must consume). Never a legal jolt value, so unambiguous.
(define rdr-eof (list 'reader-eof))
(define (rdr-eof? x) (eq? x rdr-eof))

;; A splicing reader conditional #?@(...) yields this wrapper; the enclosing
;; sequence reader splices its items in place (never a legal jolt value).
(define-record-type rdr-splice-t (fields items) (nongenerative rdr-splice-v1))

(define (rdr-ws? c)
  (or (char-whitespace? c) (char=? c #\,)))

;; `'` (apostrophe) is a NON-terminating macro char in Clojure (isTerminatingMacro
;; is false for it), so it's a valid symbol constituent after the first char:
;; inc'/+'/foo' read as single symbols. A LEADING ' still dispatches as quote
;; (handled before token reading begins). Omit it from the terminator set.
(define (rdr-terminator? c)
  (or (rdr-ws? c)
      (memv c '(#\( #\) #\[ #\] #\{ #\} #\" #\; #\@ #\^ #\` #\~ #\\))))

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
(define (rdr-octal? c) (and (char>=? c #\0) (char<=? c #\7)))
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
;; EDN strict mode (clojure.edn): auto-resolved keywords are invalid, and each
;; discarded (#_) form is handed to rdr-discard-cb so the edn layer validates
;; its tagged elements through :readers/:default like the JVM.
;; Thread parameters, these and the two below: a plain parameter is one value
;; shared by every thread, so an edn read on one thread put every other
;; thread's reader into edn mode for its duration, and a #$ interpolation
;; dropped the positions off the lists another thread was loading just then.
(define rdr-edn-mode (sa-make-fresh-parameter #f))
(define rdr-discard-cb (sa-make-fresh-parameter #f))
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
       (let ((n (string->number (substring body 0 (- blen 1)))))
         (and n (exact? n) (integer? n) (* sign n))))
      ;; bigdecimal suffix M -> a :bigdec form carrying the numeric text; the back
      ;; end lowers it to a runtime jbigdec.
      ((and (> blen 1) (char=? (string-ref body (- blen 1)) #\M))
       (let ((n (string->number (substring body 0 (- blen 1)))))
         (and n (real? n)
              (rdr-make-tagged (keyword #f "bigdec") (substring tok 0 (- len 1))))))
      (else
       (let ((n (string->number tok)))   ; tok carries its own sign
         ;; keep exactness: "42" -> exact int, "3.14"/"1e3" -> flonum.
         (and (number? n) (real? n) n))))))

;; --- string / char literals -------------------------------------------------
(define (rdr-hex->int s i n)            ; n hex digits at i -> (values int j)
  (let loop ((k 0) (acc 0) (j i))
    (if (= k n)
        (values acc j)
        (let ((d (and (< j (string-length s)) (rdr-hexdigit (string-ref s j)))))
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
               ;; the first character after \u has to be a hex digit; at the end
               ;; of input the JVM reads -1 and names it as the char U+FFFF
               (let ((c1 (if (< (+ i 2) end) (string-ref s (+ i 2)) (integer->char #xFFFF))))
                 (unless (rdr-hexdigit c1)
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
             ;; null char, not \0 + literal "00". Any decimal digit starts one, as
             ;; on the JVM, which then rejects the digits that are not octal.
             (else
              (unless (char-numeric? e)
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
         (let ((d (rdr-hexdigit c)))
           (unless (and d (< d base))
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
    (let loop ((j (+ i 1)))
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
            (if (= j (+ i 1))
                (values c0 j)
                (values (rdr-named-char (substring s i j) s start) j)))))))

;; The digits of a \u / \o character name after its letter, in BASE; a
;; non-digit is the JVM's IllegalArgumentException, named by that character.
(define (rdr-char-token-digits name s start base)
  (let loop ((k 1) (acc 0))
    (if (= k (string-length name))
        acc
        (let* ((c (string-ref name k)) (d (rdr-hexdigit c)))
          (unless (and d (< d base))
            (rdr-char-name-error name s start "java.lang.IllegalArgumentException"
                             (keyword "read" "invalid-unicode")
                             (string-append "Invalid digit: " (string c))))
          (loop (+ k 1) (+ (* acc base) d))))))

;; START is the backslash's own index, threaded from the dispatch so every
;; raise below names the literal that was written. A character name is parsed out
;; of the source and then judged, so without it these are the reader's only errors
;; that know what is wrong and not where.
(define (rdr-named-char name s start)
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
       (rdr-char-name-error name s start "java.lang.IllegalArgumentException"
                        (keyword "read" "invalid-unicode")
                        (string-append "Invalid unicode character: \\" name)))
     (let ((cp (rdr-char-token-digits name s start 16)))
       (when (and (>= cp #xD800) (<= cp #xDFFF))
         (rdr-char-name-error name s start "java.lang.RuntimeException" (keyword "read" "invalid-unicode")
                         (string-append "Invalid character constant: \\u" (string-downcase (number->string cp 16)))))
       (integer->char cp)))
    ((char=? (string-ref name 0) #\o)
     (let ((len (- (string-length name) 1)))
       (when (> len 3)
         (rdr-char-name-error name s start "java.lang.RuntimeException" (keyword "read" "invalid-character")
                         (string-append "Invalid octal escape sequence length: "
                                        (number->string len))))
       (let ((v (rdr-char-token-digits name s start 8)))
         (when (> v 255)
           (rdr-char-name-error name s start "java.lang.RuntimeException" (keyword "read" "invalid-character")
                           "Octal escape sequence must be in range [0, 377]."))
         (integer->char v))))
    (else (rdr-char-name-error name s start "java.lang.RuntimeException" (keyword "read" "invalid-character")
                          (string-append "Unsupported character: \\" name)))))
;; judged with the whole name read
(define (rdr-char-name-error name s start class kind msg)
  (rdr-stop-at! s (+ start 1 (string-length name)) #t)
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
                   (or (rdr-nonconstituent? c) (not (rdr-terminator? c)))))
            (loop (+ k 1))
            (values (substring s i k) k)))
      (rdr-error-class s j "java.lang.RuntimeException"
                       (keyword "read" "invalid-constituent")
                       (string-append "Invalid constituent character: "
                                      (string (string-ref s j))))))

;; The JVM's number dispatch: a digit, or a sign with a digit behind it.
(define (rdr-number-lead? s i end)
  (and (< i end)
       (let ((c (string-ref s i)))
         (or (rdr-digit? c)
             (and (or (char=? c #\+) (char=? c #\-))
                  (< (+ i 1) end)
                  (rdr-digit? (string-ref s (+ i 1))))))))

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
           (or (rdr-digit? c0)
               (and (or (char=? c0 #\+) (char=? c0 #\-)) (> len 1)
                    (rdr-digit? (string-ref tok 1))))))))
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
       (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" "Divide by zero")))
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
         ;; a lone "/" is the division symbol, and "ns//" names it in a
         ;; namespace (clojure.core//); otherwise a leading or trailing slash
         ;; leaves an empty ns/name part — an invalid token.
         (when (and (> len 1)
                    (or (char=? (string-ref tok 0) #\/)
                        (and (char=? (string-ref tok (- len 1)) #\/)
                             (not (and (> len 2) (char=? (string-ref tok (- len 2)) #\/))))))
           (rdr-invalid-token s i tok))
         (when (rdr-colon-invalid? tok) (rdr-invalid-token s i tok))
         (let-values (((ns name) (rdr-sym-parts tok))) (jolt-symbol ns name)))))))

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
             ((rdr-splice-t? form)            ; #?@ — splice the matched collection's items
              (loop j (append (reverse (rdr-splice-t-items form)) acc)))
             (else (loop j (cons form acc))))))))))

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
  ;; the JVM reader rejects duplicate literal keys before building the map.
  (let dupchk ((kvs (and (not (rdr-scan-mode)) es)) (seen empty-pset))
    (when (and (pair? kvs) (pair? (cdr kvs)))
      (let ((k (car kvs)))
        (when (jolt-truthy? (jolt-contains? seen k))
          (rdr-error-here* "java.lang.IllegalArgumentException"
                           (keyword "read" "duplicate-key")
                           (string-append "Duplicate key: " (java-string-of k))))
        (dupchk (cddr kvs) (pset-conj seen k)))))
  (let ((m (apply jolt-hash-map es)))
    (when (pair? es) (rdr-map-order-set! m es))
    m))

;; Same guard as rdr-make-map, for the same reason: the JVM reader rejects a
;; duplicate literal element before building the set (PersistentHashSet
;; .createWithCheck), so `#{1 1}` is a read error, not a one-element set. Only the
;; DATA path checked here, in rdr-form->data, so `#{1 1}` read as data threw while
;; the same literal compiled in a source file quietly became #{1} — and a build,
;; which re-reads every file as data to scan its requires, then failed on a file
;; that had loaded fine. Elements are compared as read, like the JVM: two symbols
;; are distinct, two equal lists are not.
;;
;; Never in scan mode. There an auto keyword whose alias can't resolve yet keeps
;; the ALIAS TEXT as its namespace, so `#{::o/x :o/x}` reads as two copies of
;; :o/x — a collision that exists only in the placeholder, since at load those are
;; :app.other/x and :o/x. The scanner discards every form but the require clauses,
;; so checking there rejects a program that is perfectly good; it is why a build
;; of exactly that set literal failed while the namespace loaded fine.
(define (rdr-make-set elems)
  (let dupchk ((xs (and (not (rdr-scan-mode)) elems)) (seen empty-pset))
    (when (pair? xs)
      (when (jolt-truthy? (jolt-contains? seen (car xs)))
        (rdr-error-here* "java.lang.IllegalArgumentException"
                         (keyword "read" "duplicate-key")
                         (string-append "Duplicate key: " (java-string-of (car xs)))))
      (dupchk (cdr xs) (pset-conj seen (car xs)))))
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
;; target form is read: MetaReader judges the first before reading the second.
(define (rdr-meta-read s i mform j)
  (if (or (keyword? mform) (symbol-t? mform))
      (rdr-meta-map mform)
      (rdr-at s i j (lambda () (rdr-meta-map mform)))))
;; Whether a target takes metadata: MetaReader asks instanceof IMeta, so a var or an
;; atom does. A BigDecimal and a regex are tagged forms here, not yet their values; any
;; other tag's value is judged when its reader has made it (rdr-form->data).
(define (rdr-meta-attachable? x)
  (cond
    ((rdr-tagged-form? x)
     (let ((tag (jolt-get x rdr-kw-tag)))
       (not (or (eq? tag (keyword #f "bigdec")) (eq? tag (keyword #f "regex"))))))
    ((or (symbol-t? x) (cseq? x) (pmap? x) (pset? x) (empty-list-t? x)) #t)
    ((pvec? x) (not (jolt-map-entry? x)))
    (else (jolt-truthy? (instance-check "clojure.lang.IMeta" x)))))
;; ^meta target: the ^ at I, the validated metadata map, and the target read
;; through K.
(define (rdr-meta-form s i pos meta target k)
  (unless (rdr-meta-attachable? target)
    (rdr-stop-at! s k 'token)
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
       ;; same for the record-literal ctor mark (^:foo #ns.Type[1] copies the form).
       (when (rdr-ctor-call? target) (rdr-mark-ctor-form c))
       c))))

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
(define (rdr-line-col-at s i)
  (let* ((n (string-length s))
         (cur (rdr-pos-cursor))
         (reuse (and (vector? cur) (eq? (vector-ref cur 0) s)
                     (fx<=? (vector-ref cur 1) i)))
         (k0 (if reuse (vector-ref cur 1) 0))
         (l0 (if reuse (vector-ref cur 2) 1))
         (c0 (if reuse (vector-ref cur 3) 1)))
    (let loop ((k k0) (line l0) (col c0))
      (if (fx>=? k i)
          (begin (rdr-pos-cursor (vector s k line col)) (values line col))
          (if (rdr-line-end-at? s k n)
              (loop (fx+ k 1) (fx+ line 1) 1)
              (loop (fx+ k 1) line (fx+ col 1)))))))

(define (rdr-pos-meta line col)
  (let ((f (let ((p (rdr-source-file))) (and p (rdr-file-name-of p)))))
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

;; A read of DATA — read-string, edn, a Reader's read — as against the SOURCE
;; the loader, load-string, -e and the mint read. Two things differ for data,
;; and the one seam binds both so a new data entry cannot get one without the
;; other. The string is not the file being loaded, so the reader's file is off:
;; a (read-string s) a loaded file's own code ran at runtime came back tagged
;; :file "app.clj", and a read error carried a position into the string
;; rendered against app.clj's lines. And a read error carries no
;; :clojure.error/phase, because the phase is the CONSUMER's, not the reader's:
;; the reference's read-string raises a bare RuntimeException that ex-triage
;; files under :execution — the program's own error — and only Compiler.load
;; and clojure.main/repl, reading source, wrap one under :read-source. The
;; position keys stay on either kind of read.
(define rdr-data-read (sa-make-fresh-parameter #f))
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
(define (rdr-call-as-data thunk)
  (parameterize ((rdr-source-file #f) (rdr-data-read #t)) (thunk)))
(define (rdr-phase-keys m)
  (if (rdr-data-read) m (jolt-assoc m rdr-kw-ref-phase rdr-kw-read-source)))

;; One FLAT namespaced shape. Namespacing, not nesting, is what keeps these from
;; colliding with the thrower's own ex-data (which the analyzer preserves), so
;; there is no wrapper map and no second copy of the position to drift out of
;; step with the first. The reference spells its own the same way
;; (:clojure.error/line) — and those keys ride along, see above.
(define (rdr-diagnostic-data kind line col)
  (let* ((f (let ((p (rdr-source-file))) (and p (rdr-file-name-of p))))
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
                       (let-values (((line col) (rdr-line-col-at s i)))
                         (let ((v (jolt-unwrap-throw e)))
                           ;; The CLASS is carried over, not rebuilt as an ExceptionInfo:
                           ;; adding a position must not change what a catch clause matches.
                           (jolt-throw
                            (make-jolt-ex-info-record
                             (jolt-ex-info-record-class-name v)
                             (jolt-ex-info-record-message v)
                             (jolt-ex-info-record-cause v)
                             (rdr-diagnostic-data (rdr-read-error-kind e) line col)
                             0))))))
    (thunk)))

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
;; % ->1, %& ->'rest, %N ->N, any other %-token ->'bad, a non-% name ->#f. The
;; reference's ArgReader matches %(?:(&)|([1-9][0-9]*))? and raises on anything
;; else (CLJ-2813), so %a, %0 and %01 are errors rather than plain symbols.
(define (rdr-pct-index nm)
  (let ((n (string-length nm)))
    (cond ((not (and (fx>? n 0) (char=? (string-ref nm 0) #\%))) #f)
          ((fx=? n 1) 1)
          ((string=? nm "%&") 'rest)
          ((and (char<=? #\1 (string-ref nm 1) #\9)
                (let loop ((k 2))
                  (or (fx=? k n) (and (char-numeric? (string-ref nm k)) (loop (fx+ k 1))))))
           (string->number (substring nm 1 n)))
          (else 'bad))))
(define (rdr-anon-set? f) (and (pmap? f) (eq? (jolt-get f rdr-kw-jolt-type) rdr-kw-jolt-set)))
;; ArgReader registers a % when it reads one, wherever that is, so the scan
;; walks what the reader keeps beside the form as well: the metadata of a
;; collection or symbol (^{:k %} []) and the form inside a preserved #?.
;; Discarded #_ forms are scanned by rdr-read-anon-fn.
(define (rdr-anon-scan-meta f max-box rest-box)
  (let ((m (jolt-meta f)))
    (when (pmap? m)
      (pmap-fold-fwd m (lambda (k v acc) (rdr-anon-scan v max-box rest-box) acc) #f))))
(define (rdr-anon-scan f max-box rest-box)
  (when (or (symbol-t? f) (pvec? f) (cseq? f) (pmap? f))
    (rdr-anon-scan-meta f max-box rest-box))
  (cond
    ((symbol-t? f)
     (let ((idx (and (not (symbol-t-ns f)) (rdr-pct-index (symbol-t-name f)))))
       (cond ((eq? idx 'bad) (set-box! rest-box 'bad))
             ((eq? idx 'rest) (unless (eq? (unbox rest-box) 'bad) (set-box! rest-box #t)))
             ((and idx (> idx (unbox max-box))) (set-box! max-box idx)))))
    ((or (pvec? f) (cseq? f) (empty-list-t? f))
     (for-each (lambda (x) (rdr-anon-scan x max-box rest-box)) (seq->list f)))
    ((rdr-anon-set? f)
     (for-each (lambda (x) (rdr-anon-scan x max-box rest-box)) (seq->list (jolt-get f rdr-kw-value))))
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
          c))))

;; The metadata with its values replaced; the same map when none held a %.
(define (rdr-anon-replace-meta m slots rest-sym)
  (if (pmap? m)
      (pmap-fold-fwd m (lambda (k v acc)
                         (let ((v2 (rdr-anon-replace v slots rest-sym)))
                           (if (eq? v2 v) acc (jolt-assoc1 acc k v2))))
                     m)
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
     (rdr-anon-keep-meta f (apply jolt-list (map (lambda (x) (rdr-anon-replace x slots rest-sym)) (seq->list f))) slots rest-sym))
    ((rdr-anon-set? f)
     (rdr-anon-keep-meta f (rdr-make-set (map (lambda (x) (rdr-anon-replace x slots rest-sym)) (seq->list (jolt-get f rdr-kw-value)))) slots rest-sym))
    ((pmap? f)
     (let ((kv (rdr-map-order-ref f)))
       (rdr-anon-keep-meta f (if kv (rdr-make-map (map (lambda (x) (rdr-anon-replace x slots rest-sym)) kv)) f) slots rest-sym)))
    ((jolt-reader-conditional-record? f)
     (make-jolt-reader-conditional-record
      (rdr-anon-replace (jolt-reader-conditional-record-form f) slots rest-sym)
      (jolt-reader-conditional-record-splicing? f)))
    (else f)))
;; The forms #_ discards inside the #() body being read, newest first, or #f
;; outside one. A discarded % still counts, as on the JVM: #(vector %1 #_%&)
;; takes any number of args.
(define rdr-anon-discards (sa-make-fresh-parameter #f))
(define (rdr-read-anon-fn s i end)       ; i at the '(' after '#'
  (let*-values (((discards) (box '()))
                ((form j) (parameterize ((rdr-anon-discards discards)) (rdr-read-form s i end))))
    (let ((max-box (box 0)) (rest-box (box #f)))
      (rdr-anon-scan form max-box rest-box)
      (for-each (lambda (d) (rdr-anon-scan d max-box rest-box)) (unbox discards))
      (when (eq? (unbox rest-box) 'bad)
        (rdr-stop-at! s j #f)
        (rdr-raise s i "java.lang.IllegalStateException" (keyword "read" "invalid-syntax")
                         "arg literal must be %, %& or %integer"))
      (let* ((n (unbox max-box))
             (slots (make-vector n)))
        (let loop ((k 0)) (when (< k n) (vector-set! slots k (rdr-anon-gensym)) (loop (+ k 1))))
        (let* ((rest-sym (if (unbox rest-box) (rdr-anon-gensym) #f))
               (body (rdr-anon-replace form slots rest-sym))
               (params (append (vector->list slots)
                               (if rest-sym (list (jolt-symbol #f "&") rest-sym) '()))))
          (values (jolt-list (jolt-symbol #f "fn*") (apply jolt-vector params) body) j))))))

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
    (let-values (((form j) (rdr-read-form s start end)))
      (if (rdr-read-cond-preserve)
          (values (make-jolt-reader-conditional-record (rdr-form->data form) splice) j)
      (let ((items (seq->list form)))
        (let loop ((xs items))
          (cond ((null? xs) (values rdr-eof j))  ; no match -> discard
                ((memq (car xs) rdr-reserved-features)
                 (rdr-error-at s start j #f (string-append "Feature name " (jolt-pr-str (car xs))
                                                   " is reserved.")))
                ((and (null? (cdr xs)) (rdr-feature? (car xs)))
                 (let ((line (rdr-numbered-line s (+ start 1))))
                   (rdr-error-at s start j #f
                              (if line
                                  (string-append "read-cond starting on line " (number->string line)
                                                 " requires an even number of forms")
                                  "read-cond requires an even number of forms."))))
                ((null? (cdr xs)) (values rdr-eof j))
                ((rdr-feature? (car xs))
                 (if splice
                     ;; #?@ — the matched value is a collection whose ITEMS splice
                     ;; into the enclosing sequence (read-seq expands the wrapper).
                     (let ((v (cadr xs)))
                       (values (make-rdr-splice-t
                                 (cond ((pvec? v) (seq->list v))
                                       ((or (cseq? v) (empty-list-t? v)) (seq->list v))
                                       (else (list v))))
                               j))
                     (values (cadr xs) j)))
                (else (loop (cddr xs))))))))))

(define (rdr-string-rindex-char str c)
  (let loop ((i (- (string-length str) 1)))
    (cond ((< i 0) #f) ((char=? (string-ref str i) c) i) (else (loop (- i 1))))))

;; A record/type literal tag (#ns.Type{..} / #ns.Type[..]) is any tag containing
;; a dot — Clojure routes those to a constructor instead of a data reader.
(define (rdr-record-tag? tok) (and (rdr-string-rindex-char tok #\.) #t))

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
       (or (pmap? form) (pvec? form))
       (not (rdr-holds-ctor-call? form))
       (host-class-known? cls)
       (list (rdr-construct cls (if (pmap? form)
                                    (rdr-form->data form)
                                    (map-flat rdr-form->data (vector->list (pvec-v form))))))))
;; The instance of the class CLS that a literal's values make, as CtorReader does:
;; a list of them goes through the constructor of that many arguments, any class's
;; (#java.util.Date[0] is a Date), and a map through the static create, which only
;; a record has.
(define (rdr-construct cls vals)
  (cond
    ((not (host-class-known? cls)) (jolt-throw (jolt-host-throwable "java.lang.ClassNotFoundException" cls)))
    ((pmap? vals)
     (let-values (((ns simple) (rdr-class-parts cls)))
       (let ((mapf (rdr-bound-fn ns (string-append "map->" simple))))
         (if mapf
             (mapf vals)
             (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                              "No matching method create found taking 1 args"))))))
    (else
     (let* ((n (length vals)) (ctor (host-ctor-for cls n)))
       (if ctor
           (apply ctor vals)
           (jolt-throw (jolt-host-throwable "java.lang.RuntimeException"
                         (string-append "Unexpected number of constructor arguments to class "
                                        (jch-jvm-spelling cls) ": got " (number->string n)))))))))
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
  (let* ((cls (or (jch-registered-name tok) tok))
         (value (begin (when (and (pmap? form) (not (rdr-scan-mode))) (rdr-record-check-keys form))
                       (rdr-record-literal-value cls form))))
    (let-values (((ns simple) (rdr-class-parts cls)))
      (cond
        (value (car value))
        ((pmap? form)
         (rdr-mark-ctor-form
          (jolt-list (jolt-symbol ns (string-append "map->" simple))
                     (rdr-datafy form))))
        ((pvec? form)
         (rdr-mark-ctor-form
          (apply jolt-list (jolt-symbol ns (string-append "->" simple))
                 (map-flat rdr-datafy (vector->list (pvec-v form))))))
        (else (jolt-throw (jolt-ex-info
                           (string-append "Unreadable constructor form: #" tok)
                           empty-pmap)))))))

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
    (else k)))
(define (rdr-nsmap-kvs mapns es)
  (cond ((null? es) '())
        ((null? (cdr es)) es)
        (else (cons (rdr-nsmap-key mapns (car es))
                    (cons (cadr es) (rdr-nsmap-kvs mapns (cddr es)))))))
(define (rdr-simple-symbol-token? tok s i)
  (guard (e (#t #f))
    (let ((v (rdr-token->value tok s i)))
      (and (symbol-t? v) (not (symbol-t-ns v))))))
(define (rdr-read-ns-map s i end)        ; i points just past "#:"
  (let* ((auto? (and (< i end) (char=? (string-ref s i) #\:)))
         (i2 (if auto? (+ i 1) i))
         ;; Reader whitespace (a comma included) directly after the prefix means
         ;; no namespace token was written at all. Only `#::` may still reach a
         ;; map from there, naming the current namespace.
         (spaced? (and (< i2 end) (rdr-ws? (string-ref s i2)))))
    ;; The namespace is a token, not every byte up to the opening brace.
    ;; Whitespace may separate that token from the map; anything else at the
    ;; boundary is an error rather than part of the namespace or a non-map
    ;; payload borrowing a later opening brace.
    (let-values (((nstok j) (rdr-read-token s i2 end)))
      (when (and spaced? (not auto?))
        (rdr-error-at s i2 i2 #t "Namespaced map must specify a namespace"))
      ;; nothing at all after #: or #:: — the reference reads a namespace FORM
      ;; there and meets the end of input
      (when (and (string=? nstok "") (>= j end))
        (rdr-eof-error s j "EOF while reading"))
      ;; The reference READS the namespace (LispReader NamespaceMapReader) before
      ;; it looks for the map or judges the namespace, so a token the reader
      ;; refuses fails as itself: #:a:{} is "Invalid token: a:", not a bad
      ;; namespace. rdr-simple-symbol-token? below swallows that error, so the
      ;; token is read here first, unguarded.
      (unless (string=? nstok "")
        (rdr-token->value nstok s i2))
      (let skip-boundary ((k j))
        (cond
          ((and (< k end) (rdr-ws? (string-ref s k)))
           (skip-boundary (+ k 1)))
          ((or (>= k end) (not (char=? (string-ref s k) #\{)))
           ;; A comment is a reader macro rather than whitespace at this exact
           ;; boundary on the JVM, so do not use rdr-skip-ws (which skips it).
           ;; A missing map is also reported BEFORE the namespace token is
           ;; judged, which is the order the JVM reports these two in.
           (rdr-error-at s k (+ k 1) #f (if spaced?
                                            "Namespaced map must specify a namespace"
                                            "Namespaced map must specify a map")))
          (else
           ;; Both prefix forms require a simple, unqualified symbol here; only
           ;; the auto form may leave the token out, naming the current ns.
           ;; The JVM renders the offending namespace the way Java prints the
           ;; object it read, so an absent one reads as "null" there and as
           ;; "nil" here. Reading a TOKEN rather than a whole form is what
           ;; makes a non-map payload fail closed, and it is why the two
           ;; cannot agree on every degenerate spelling (`#:"s"{}` names the
           ;; string on the JVM and no token at all here) — so report the
           ;; value jolt actually has rather than imitate Java's printer.
           (when (if (string=? nstok "")
                     (not auto?)
                     (not (rdr-simple-symbol-token? nstok s i2)))
             (rdr-error-at s i2 (+ k 1) #f (string-append "Namespaced map must specify a valid namespace: "
                                            (if (string=? nstok "") "nil" nstok))))
           (let ((mapns (if auto?
                            (if (string=? nstok "")
                                (let ((r (rdr-resolver)))
                                  (if r
                                      ;; LispReader reads currentNS().name, so a
                                      ;; resolver answering nil is an NPE there
                                      (or (rdr-resolver-current-ns r)
                                          (rdr-error-class s i2 "java.lang.NullPointerException"
                                                           (keyword "read" "invalid-syntax")
                                                           "Cannot read field \"name\" because the return value of \"clojure.lang.LispReader$Resolver.currentNS()\" is null"))
                                      (chez-current-ns)))
                                (let ((a (let ((r (rdr-resolver)))
                                           (if r (rdr-resolver-alias r nstok)
                                               (chez-resolve-alias (chez-current-ns) nstok)))))
                                  (cond (a a)
                                        ;; The build's require/class-provider scans
                                        ;; read every top-level form before the ns
                                        ;; declaration has installed its aliases.
                                        ;; Preserve the alias spelling just as the
                                        ;; ::alias/keyword reader does below; scan
                                        ;; mode discards the value after extracting
                                        ;; dependency names.
                                        ((rdr-scan-mode) nstok)
                                        (else
                                         (rdr-error-at s i2 (+ k 1) #f (string-append
                                                          "Unknown auto-resolved namespace alias: " nstok))))))
                            nstok)))
             (let-values (((es next) (rdr-read-seq s (+ k 1) end #\})))
               (when (and (not (rdr-scan-mode)) (odd? (length es)))
                 (rdr-error-at s k next #f "Namespaced map literal must contain an even number of forms"))
               (values (rdr-at s k next (lambda () (rdr-make-map (rdr-nsmap-kvs mapns es)))) next)))))))))

;; *read-eval* gate for #= — the cell is captured lazily (the var is def'd
;; after this file loads) and the value read per use, so a
;; (binding [*read-eval* false] (read-string ...)) holds.
(define rdr-read-eval-cell #f)
(define (rdr-read-eval?)
  (unless rdr-read-eval-cell
    (set! rdr-read-eval-cell (jolt-var "clojure.core" "*read-eval*")))
  (let ((v (jolt-var-get rdr-read-eval-cell)))
    (and v (not (jolt-nil? v)))))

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
    (apply jolt-invoke m r args)))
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
        (let-values (((form j) (rdr-read-form s (+ i 1) end)))
          (when (rdr-eof? form) (rdr-missing-form s i j))
          (values (jolt-invoke fn form) j)))))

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
         (values (jolt-re-pattern src) j)))
      ((char=? c #\_)                    ; #_ discard the next form
        (let-values (((d j) (rdr-read-form s (+ i 1) end)))
          (when (rdr-eof? d) (rdr-missing-form s i j))
          ;; edn validates the discarded element (its tags go through the same
          ;; :readers/:default pipeline; an unreadable one throws)
          (let ((cb (rdr-discard-cb)))
            (when cb (jolt-invoke cb d)))
          (let ((ds (rdr-anon-discards)))
            (when ds (set-box! ds (cons d (unbox ds)))))
          (rdr-read-form s j end)))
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
       (let ((start (fx- i 1))
             (pos (rdr-caret-pos s i)))
         (let-values (((mform j) (rdr-read-form s (+ i 1) end)))
           (when (rdr-eof? mform) (rdr-missing-form s start j))
           (let ((meta (rdr-meta-read s start mform j)))
             (let-values (((target k) (rdr-read-form s j end)))
               (when (rdr-eof? target) (rdr-missing-form s j k))
               (values (rdr-meta-form s start pos meta target k) k))))))
      ((char=? c #\#)                    ; ## symbolic value: ##Inf / ##-Inf / ##NaN
       ;; the reference reads a whole FORM here, so what follows ## may be any
       ;; form, and only a symbol can name a symbolic value
       (let-values (((o j) (rdr-read-form s (+ i 1) end)))
         (when (rdr-eof? o) (rdr-missing-form s (- i 1) j))
         (let ((name (and (symbol-t? o) (not (symbol-t-ns o)) (symbol-t-name o))))
           (values (cond ((equal? name "Inf") +inf.0)
                         ((equal? name "-Inf") -inf.0)
                         ((equal? name "NaN") +nan.0)
                         ((symbol-t? o)
                          (rdr-error-at s (+ i 1) j 'token (string-append "Unknown symbolic value: ##"
                                                              (jolt-str-render-one o))))
                         (else
                          (rdr-error-at s (+ i 1) j 'token (string-append "Invalid token: ##"
                                                              (jolt-str-piece o)))))
                   j))))
      ((char=? c #\=)                    ; #=form read-eval: evaluate at READ time
       ;; The clojure reader's EvalReader, gated by *read-eval* (clj-uuid
       ;; computes its bit masks with #=). EDN has no = dispatch. The var cell
       ;; and the eval entry point live in later-loaded files; both resolve at
       ;; call time, and by the time user source is read the runtime is up.
       ;; EDN has no = dispatch; the gate above rejects it there.
       (unless (rdr-read-eval?)
         (rdr-error-at s i (+ i 1) #f "EvalReader not allowed when *read-eval* is false."))
       (let-values (((form j) (rdr-read-form s (+ i 1) end)))
         (when (rdr-eof? form) (rdr-missing-form s i j))
         (note-compile-input! #f)
         (rdr-stop-at! s j 'token)       ; the form is run here, and may throw
         (values (rdr-mark-eval-result (jolt-compile-eval-form form (chez-current-ns))) j)))
      ;; #?(...) / #?@(...) reader conditional. One with no branch for this
      ;; platform reads as nothing, so the read goes on to the next form, as #_
      ;; does above: LispReader's ConditionalReader answers its no-op marker and
      ;; every caller reads again. Answering end of input instead ended a
      ;; top-level read there: (read-string {:read-cond :allow} "#?(:cljs 2) x")
      ;; threw EOF where the JVM reads x. A collection already skipped it.
      ((char=? c #\?)
       (let-values (((form j) (rdr-read-reader-cond s (+ i 1) end)))
         (if (rdr-eof? form)
             (rdr-read-form s j end)
             (values form j))))
      ((char=? c #\:)                    ; #:ns{...} namespaced map literal
       (rdr-read-ns-map s (+ i 1) end))
      ;; a registered reader macro (see the table above). EDN has a closed
      ;; grammar and no user extension point, so clojure.edn never consults it —
      ;; a #$ there stays the unreadable tag it already was.
      ((and (not (rdr-edn-mode)) (rdr-dispatch-macro-ref c))
       => (lambda (entry) (rdr-apply-dispatch-macro entry s i end)))
      (else                              ; #tag form -> tagged {:tag :#tag :form ...}
       (let*-values (((tok j) (rdr-read-token s i end))
                     ((pos) (and (member tok '("inst" "uuid")) (rdr-stamps-pos?)
                                 (let-values (((line col) (rdr-form-line-col s (- i 1))))
                                   (cons line col)))))
         (let-values (((form k) (rdr-read-form s j end)))
           (when (rdr-eof? form) (rdr-missing-form s j k))
           ;; A record literal runs the type's factory, so it is code execution
           ;; at read time and the JVM's CtorReader refuses it under
           ;; *read-eval* false, as #= is refused above. Without this, a read
           ;; that promised not to run the source called a loaded ns/map->T.
           (when (and (rdr-record-tag? tok) (not (rdr-edn-mode)) (not (rdr-read-eval?))
                      (not (rdr-suppress-read?)))
             (rdr-error-at s i k 'token "Record construction syntax can only be used when *read-eval* == true"))
           (if (and (rdr-record-tag? tok) (not (rdr-edn-mode)) (not (rdr-suppress-read?)))
               ;; #ns.Type{..}/[..] source record literal. EDN passes dotted
               ;; tags to its data readers just like any other tag.
               (begin
                 (rdr-stop-at! s k 'token)
                 (values (rdr-record-ctor-form tok form) k))
               (let ((x (rdr-make-tagged (keyword #f (string-append "#" tok)) form)))
                 (when pos (rdr-literal-pos-set! x pos))
                 (values (rdr-note-tag! s x k) k)))))))))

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
             (let-values (((form j) (rdr-read-form s (+ i 1) end)))
               (when (rdr-eof? form) (rdr-missing-form s i j))
               (values (if (rdr-self-eval-literal? form)
                           form
                           (jolt-list (jolt-symbol "clojure.core" "syntax-quote") form))
                       j)))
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
            ((char=? c #\^)
             (let ((pos (rdr-caret-pos s i)))
               (let-values (((mform j) (rdr-read-form s (+ i 1) end)))
                 (when (rdr-eof? mform) (rdr-missing-form s i j))
                 (let ((meta (rdr-meta-read s i mform j)))
                   (let-values (((target k) (rdr-read-form s j end)))
                     (when (rdr-eof? target) (rdr-missing-form s i k))
                     (values (rdr-meta-form s i pos meta target k) k))))))
            (else
             (let-values (((tok j) (rdr-read-token-lead s i end)))
               (values (rdr-token->value tok s i) j))))))))

;; wrap the next form in a 2-element list (READER-MACRO form)
;; self-evaluating literals (NOT symbols/collections) — syntax-quote passes these
;; through unchanged, collapsed at read time.
(define (rdr-self-eval-literal? x)
  (or (jolt-nil? x) (boolean? x) (number? x) (string? x) (keyword? x) (char? x)))

(define (rdr-wrap s i end head)
  (let-values (((form j) (rdr-read-form s i end)))
    (when (rdr-eof? form) (rdr-missing-form s i j))
    (values (jolt-list head form) j)))

;; --- form -> data -----------------------------------------------------------
;; read-string/read return DATA, so set literal FORMS ({:jolt/type :jolt/set
;; :value [...]}) become real sets, recursing through maps/vectors/lists. The
;; COMPILER reads via rdr-read-form and keeps the set FORM (the analyzer lowers
;; it), so this conversion runs only on the data seams. Structural sharing keeps
;; identity (and the rdr-map-order entry + metadata) for any branch with no set.
(define (rdr-set-form? x)
  (and (pmap? x) (eq? (jolt-get x rdr-kw-jolt-type) rdr-kw-jolt-set)
       (not (jolt-nil? (jolt-get x rdr-kw-value)))))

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

;; tag keyword (:#time/date) -> its *data-readers* reader fn, or #f. The fn's
;; namespace must already be loaded (the loader requires them when a project's
;; data_readers.{clj,cljc} registers a tag).
(define (rdr-data-reader-fn tag)
  (and (keyword? tag)
       (let ((nm (keyword-t-name tag)))
         (and (> (string-length nm) 0) (char=? (string-ref nm 0) #\#)
              (let* ((bare (substring nm 1 (string-length nm)))
                     (slash (let loop ((i 0))
                              (cond ((>= i (string-length bare)) #f)
                                    ((char=? (string-ref bare i) #\/) i)
                                    (else (loop (+ i 1))))))
                     (sym (if slash
                              (jolt-symbol (substring bare 0 slash) (substring bare (+ slash 1) (string-length bare)))
                              (jolt-symbol #f bare)))
                     (dr (var-deref "clojure.core" "*data-readers*"))
                     (v (and (pmap? dr) (jolt-get dr sym))))
                ;; *data-readers* maps a tag to a var or a fn (JVM). A fn value is
                ;; applied as-is; a var yields its root fn; a qualified symbol is
                ;; resolved to its var, as before.
                (cond
                  ((or (not v) (jolt-nil? v)) #f)
                  ((procedure? v) v)
                  ((var-cell? v) (let ((fn (var-cell-root v))) (and (procedure? fn) fn)))
                  ((and (symbol-t? v) (not (jolt-nil? (symbol-t-ns v))))
                   (guard (e (#t #f))
                     (let ((fn (var-deref (symbol-t-ns v) (symbol-t-name v))))
                       (and (procedure? fn) fn))))
                  (else #f)))))))
;; the bare tag SYMBOL for a :#name / :#ns/name reader keyword (strip the leading
;; #, split a qualified tag on /). *default-data-reader-fn* receives it.
(define (rdr-tag->symbol tag)
  (let* ((nm (keyword-t-name tag))
         (bare (if (and (> (string-length nm) 0) (char=? (string-ref nm 0) #\#))
                   (substring nm 1 (string-length nm)) nm)))
    (let loop ((i 0))
      (cond ((>= i (string-length bare)) (jolt-symbol #f bare))
            ((char=? (string-ref bare i) #\/)
             (jolt-symbol (substring bare 0 i) (substring bare (+ i 1) (string-length bare))))
            (else (loop (+ i 1)))))))
;; *default-data-reader-fn* — a (fn [tag value]) consulted for an unregistered
;; tag, or #f when unset/nil. Honors a `binding` (var-deref reads the stack).
(define (rdr-default-data-reader-fn)
  (guard (e (#t #f))
    (let ((v (var-deref "clojure.core" "*default-data-reader-fn*")))
      (and (not (jolt-nil? v)) (procedure? v) v))))

;; --- the text of an #inst ----------------------------------------------------
;; What clojure.instant reads: yyyy[-MM[-dd[Thh[:mm[:ss[.f+]]]]]] with Z, ±hh:mm or
;; nothing after whichever field is the last.
(define (rdr-2dig s i)
  (and (< (+ i 1) (string-length s))
       (rdr-digit? (string-ref s i)) (rdr-digit? (string-ref s (+ i 1)))
       (+ (* 10 (- (char->integer (string-ref s i)) 48))
          (- (char->integer (string-ref s (+ i 1))) 48))))
(define (rdr-leap? y) (and (= 0 (modulo y 4)) (or (not (= 0 (modulo y 100))) (= 0 (modulo y 400)))))
;; An offset (Z or ±hh:mm) starts at I. One may follow ANY field, so "2020Z",
;; "2020-01-01-05:00" and even "2020-05:00" (2020 at -05:00, not May) read; the ':'
;; is what tells "-05:00" from a "-05" field.
(define (rdr-inst-offset-at? s i)
  (let ((len (string-length s)))
    (and (< i len)
         (let ((c (string-ref s i)))
           (or (char=? c #\Z)
               (and (or (char=? c #\+) (char=? c #\-))
                    (rdr-2dig s (+ i 1))
                    (< (+ i 3) len) (char=? (string-ref s (+ i 3)) #\:)))))))
;; Throws what clojure.instant does for a text of another shape and, once the shape is
;; right, for a field out of its range.
(define (rdr-validate-inst! s)
  (define len (string-length s))
  (define (fail msg) (jolt-throw (jolt-host-throwable "java.lang.RuntimeException" msg)))
  (define (syntax) (fail (string-append "Unrecognized date/time syntax: " s)))
  (define (verify ok? test) (unless ok? (fail (string-append "failed: " test))))
  ;; the two digits after SEP at I, or #f when the fields stop before it
  (define (field i sep)
    (and (< i len) (not (rdr-inst-offset-at? s i))
         (or (and (char=? (string-ref s i) sep) (rdr-2dig s (+ i 1))) (syntax))))
  ;; past the digits at I, of which there has to be one
  (define (digits-end i)
    (let loop ((j i))
      (cond ((and (< j len) (rdr-digit? (string-ref s j))) (loop (+ j 1)))
            ((= j i) (syntax))
            (else j))))
  (unless (and (>= len 4) (rdr-all-digits? s 0 4)) (syntax))
  (let* ((y (string->number (substring s 0 4)))
         (mo (field 4 #\-))
         (d (and mo (field 7 #\-)))
         (h (and d (field 10 #\T)))
         (mi (and h (field 13 #\:)))
         (se (and mi (field 16 #\:)))
         (i (cond (se (if (and (< 19 len) (char=? (string-ref s 19) #\.)) (digits-end 20) 19))
                  (mi 16) (h 13) (d 10) (mo 7) (else 4)))
         (signed? (and (< i len) (memv (string-ref s i) '(#\+ #\-)) #t))
         (oh (and signed? (rdr-2dig s (+ i 1))))
         (om (and signed? (rdr-2dig s (+ i 4)))))
    (unless (or (= i len)
                (if signed?
                    (and oh om (char=? (string-ref s (+ i 3)) #\:) (= (+ i 6) len))
                    (and (char=? (string-ref s i) #\Z) (= (+ i 1) len))))
      (syntax))
    (when mo (verify (<= 1 mo 12) "(<= 1 months 12)"))
    (when d
      (verify (<= 1 d (vector-ref (if (rdr-leap? y)
                                      '#(31 29 31 30 31 30 31 31 30 31 30 31)
                                      '#(31 28 31 30 31 30 31 31 30 31 30 31))
                                  (- mo 1)))
              "(<= 1 days (days-in-month months (leap-year? years)))"))
    (when h (verify (<= h 23) "(<= 0 hours 23)"))
    (when mi (verify (<= mi 59) "(<= 0 minutes 59)"))
    (when se (verify (<= se (if (= mi 59) 60 59)) "(<= 0 seconds (if (= minutes 59) 60 59))"))
    (when oh (verify (<= oh 23) "(<= 0 offset-hours 23)"))
    (when om (verify (<= om 59) "(<= 0 offset-minutes 59)"))))

;; read-string / read data seam: construct the value for a #tag literal. #inst,
;; #uuid and #"regex" are built in; any other tag is applied from *data-readers*,
;; then *default-data-reader-fn*. An unregistered tag with no default handler stays
;; a tagged FORM (lenient — clojure.edn raises instead).
(define (rdr-construct-tag tag inner)
  (cond
    ;; *suppress-read*: LispReader's CtorReader answers a TaggedLiteral for
    ;; every #tag without consulting a reader, #inst and #uuid included. The
    ;; regex and bigdec tags are the reader's own internal forms, not #tags.
    ((and (not (rdr-edn-mode)) (rdr-suppress-read?)
          (let ((nm (keyword-t-name tag)))
            (and (fx>? (string-length nm) 0) (char=? (string-ref nm 0) #\#))))
     (jolt-tagged-literal (rdr-tag->symbol tag) inner))
    ((eq? tag (keyword #f "regex")) (jolt-re-pattern inner))
    ;; the M-literal form: construct the BigDecimal from its numeric text
    ((eq? tag (keyword #f "bigdec")) (jolt-bigdec-from-string inner))
    ;; *data-readers* comes first, for #inst and #uuid too
    ((rdr-data-reader-fn tag) => (lambda (fn) (jolt-invoke fn inner)))
    ((eq? tag (keyword #f "#inst"))
     (when (string? inner) (rdr-validate-inst! inner))
     (jolt-inst-from-string inner))
    ((eq? tag (keyword #f "#uuid"))
     (jolt-uuid-from-string inner))
    ((rdr-default-data-reader-fn) => (lambda (dfn) (jolt-invoke dfn (rdr-tag->symbol tag) inner)))
    ;; no reader for the tag: a proper tagged-literal value, like Clojure's
    ;; *default-data-reader-fn* (tagged-literal), so tagged-literal? / :tag / :form /
    ;; printing all work — not the internal reader form. clojure.edn reads raw forms
    ;; via __read-form-raw, so its :readers/:default path is unaffected.
    (else (jolt-tagged-literal (rdr-tag->symbol tag) inner))))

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
;; the special-form heads plus the reader-macro markers. Shared by the data path
;; (rdr-sq-symbol) and the compile path (host-contract.ss hc-sq-symbol), so a
;; special added here is honored by both `read-string and a compiled `.
;; NOT here: "syntax-quote". It names no Clojure special form, so `syntax-quote
;; qualifies to the current ns like any other symbol; jolt's own ` marker is
;; already clojure.core-qualified and so is never a candidate for qualification.
(define jsq-specials
  '("quote" "unquote" "unquote-splicing" "do" "if" "def"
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
  ;; A var holding a Class object is jolt's model of an import — syntax-quote
  ;; renders it as the class's FQN (ns=nil), like the JVM. A deftype/defrecord
  ;; name is the var of that name holding the type's class token, which
  ;; renders as its class name (munged, as (class x) reports it): the JVM maps
  ;; the name to the class itself.
  (and (var-cell? cell)
       (let ((v (var-cell-root cell)))
         (cond ((jclass? v) (jolt-symbol #f (jclass-jvm-name v)))
               ((and (procedure? v) (deftype-ctor-tag v))
                => (lambda (tag)
                     (let ((i (rdr-string-rindex-char tag #\.)))
                       (and i
                            (string=? (substring tag (fx+ i 1) (string-length tag))
                                      (var-cell-name cell))
                            (let ((c (jolt-class-for tag)))
                              (and (jclass? c) (jolt-symbol #f (jclass-jvm-name c))))))))
               (else #f)))))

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

(define (rdr-sq-head-is? x nm)
  (and (cseq? x)
       (let ((h (seq-first x)))
         (and (symbol-t? h) (string=? (symbol-t-name h) nm)
              (let ((ns (symbol-t-ns h)))
                (or (jolt-nil? ns) (null? ns) (not ns)
                    (and (string? ns) (string=? ns "clojure.core"))))))))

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
                     (not (rdr-sq-head-is? form "unquote")))
                (jolt-meta form) jolt-nil))
         (m (if (jolt-nil? m) m (jolt-dissoc m rdr-kw-file))))
    (if (or (jolt-nil? m)
            (zero? (jolt-count (jolt-dissoc m rdr-kw-line rdr-kw-column))))
        out
        (jolt-list (jolt-symbol "clojure.core" "with-meta") out (rdr-sq-lower m gsmap)))))

(define (rdr-sq-lower-bare form gsmap)
  (cond
    ((rdr-sq-head-is? form "unquote")
     (seq-first (seq-more form)))
    ((rdr-sq-head-is? form "unquote-splicing")
     (jolt-throw (jolt-ex-info "~@ used outside of a list or vector in syntax-quote"
                               empty-pmap)))
    ((rdr-sq-literal? form) form)
    ((symbol-t? form)
     (jolt-list (jolt-symbol #f "quote")
                (rdr-sq-symbol form gsmap)))
    ((rdr-ctor-call? form) form)         ; a record literal: a value, as on the JVM
    ;; `() is (clojure.core/list) => (), NOT (clojure.core/list ()) => (()).
    ((empty-list-t? form)
     (jolt-list (jolt-symbol "clojure.core" "list")))
    ((cseq? form)
     (if (rdr-syntax-quote-form? form)
         ;; nested backquote: lower it first (with a fresh gsmap — auto-gensyms in
         ;; the nested backquote are independent), then reprocess the result through
         ;; the outer lowering.
         (rdr-sq-lower (rdr-syntax-quote-lower (seq-first (seq-more form))) gsmap)
         (jolt-list (jolt-symbol "clojure.core" "seq")
                    (apply jolt-list (jolt-symbol "clojure.core" "concat")
                           (map (lambda (it) (rdr-sq-lower-part it gsmap))
                                (seq->list form))))))
    ((pvec? form)
     (jolt-list (jolt-symbol "clojure.core" "apply")
                (jolt-symbol "clojure.core" "vector")
                (jolt-list (jolt-symbol "clojure.core" "seq")
                           (apply jolt-list (jolt-symbol "clojure.core" "concat")
                                  (map (lambda (it) (rdr-sq-lower-part it gsmap))
                                       (vector->list (pvec-v form)))))))
    ((rdr-set-form? form)
     (let ((items (jolt-get form rdr-kw-value)))
       (jolt-list (jolt-symbol "clojure.core" "apply")
                  (jolt-symbol "clojure.core" "hash-set")
                  (jolt-list (jolt-symbol "clojure.core" "seq")
                             (apply jolt-list (jolt-symbol "clojure.core" "concat")
                                    (map (lambda (it) (rdr-sq-lower-part it gsmap))
                                         (vector->list (pvec-v items))))))))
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
         (jolt-list (jolt-symbol "clojure.core" "apply")
                    (jolt-symbol "clojure.core" "hash-map")
                     (jolt-list (jolt-symbol "clojure.core" "seq")
                                (apply jolt-list (jolt-symbol "clojure.core" "concat")
                                       (let loop ((ps pairs) (acc '()))
                                         (if (null? ps) (reverse acc)
                                             (loop (cdr ps)
                                                   (cons (rdr-sq-lower-part (cadar ps) gsmap)
                                                         (cons (rdr-sq-lower-part (caar ps) gsmap)
                                                               acc)))))))))))
    (else
     (jolt-list (jolt-symbol #f "quote") form))))

(define (rdr-sq-lower-part item gsmap)
  (if (rdr-sq-head-is? item "unquote-splicing")
      (seq-first (seq-more item))
      (jolt-list (jolt-symbol "clojure.core" "list")
                 (rdr-sq-lower item gsmap))))

(define (rdr-syntax-quote-lower form)
  (rdr-sq-lower form (make-hashtable string-hash string=?)))

;; Check if a cseq form is (clojure.core/syntax-quote ...) — the raw form the
;; reader emits for `. The qualification is the point: a BARE (syntax-quote x) is
;; an ordinary call to whatever the program means by that name, not a marker.
(define (rdr-syntax-quote-form? x)
  (and (cseq? x)
       (let ((h (seq-first x)))
         (and (symbol-t? h) (string=? (symbol-t-name h) "syntax-quote")
              (let ((ns (symbol-t-ns h)))
                (and (string? ns) (string=? ns "clojure.core")))))))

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
    ((rdr-syntax-quote-form? x)
     ;; Lower (syntax-quote FORM) to JVM-compatible data and convert the result.
     (rdr-form->data (rdr-syntax-quote-lower (seq-first (seq-more x)))))
    ((and (pmap? x) (eq? (jolt-get x rdr-kw-jolt-type) rdr-kw-jolt-tagged))
     (let ((inner (rdr-form->data (jolt-get x rdr-kw-form))))
       (rdr-reading-tag x (lambda () (rdr-construct-tag (jolt-get x rdr-kw-tag) inner)))))
    ((rdr-set-form? x)
     (let ((items (jolt-get x rdr-kw-value)))
       (let loop ((i 0) (s empty-pset))
         (if (fx>=? i (pvec-count items)) s
             (let ((v (rdr-form->data (pvec-nth-d items i jolt-nil))))
               ;; not in scan mode — see rdr-make-set: an unresolvable auto keyword
               ;; keeps its alias text there, so two placeholders can collide where
               ;; the real values do not, and the scanner discards these forms anyway.
               (when (and (not (rdr-scan-mode)) (jolt-truthy? (jolt-contains? s v)))
                 (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                                  (string-append "Duplicate key: " (java-string-of v)))))
               (loop (fx+ i 1) (pset-conj s v)))))))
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
                           (if map? (car args) args)))
          (let-values (((items changed) (rdr-conv-each (seq->list x))))
            (if changed (apply jolt-list items) x))))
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
(def-var! "clojure.core" "__meta-onto" rdr-meta-onto)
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
    (when (rdr-splice-t? form)
      (rdr-error-at s (rdr-skip-ws s i end) j #f "Reader conditional splicing not allowed at the top level."))
    (values form j)))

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

;; the edn seam: strict mode (no auto-resolved keywords), each #_ discard handed
;; to the callback for tag validation, and a distinct EOF sentinel so the edn
;; layer can honor its :eof option (nil input is a plain EOF).
(define (jolt-read-form-edn s cb)
  (if (jolt-nil? s)
      (keyword "jolt" "reader-eof")
      (parameterize ((rdr-edn-mode #t)
                     (rdr-discard-cb (if (jolt-nil? cb) #f cb)))
        (rdr-call-as-data
         (lambda ()
           (let-values (((form j) (rdr-read-top s 0 (string-length s))))
             (if (rdr-eof? form) (keyword "jolt" "reader-eof") form)))))))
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
          (thunk)))
      (thunk)))
;; read-string: the 1-arity returns nil at end of input (the documented seed
;; wart, src 18); the (opts s) arity is the reference's, where :eof sets the
;; end-of-input value and its ABSENCE makes end of input an error, and :features
;; and :read-cond apply as rdr-call-with-read-opts says. malli's generator-ast
;; suite calls this arity.
(define rdr-kw-eof (keyword #f "eof"))
(define jolt-read-string
  (case-lambda
    ((s) (let ((form (jolt-read-form-raw
                       (if (string? s) s
                           (jolt-cast-throw s "java.lang.String" (jolt-null-invoke "String.length()" "s"))))))
           (if (jolt-nil? form) form (rdr-form->data form))))
    ((opts s)
     (let ((form (if (jolt-nil? s) rdr-eof
                     (rdr-call-with-read-opts opts (lambda () (rdr-read-top-data s))))))
       (cond ((not (rdr-eof? form)) (rdr-form->data form))
             ((and (pmap? opts) (jolt-contains? opts rdr-kw-eof))
              (jolt-get opts rdr-kw-eof))
             (else
              (let ((s (if (string? s) s "")))
                (rdr-call-as-data
                 (lambda () (rdr-eof-error s (string-length s) "EOF while reading"))))))))))

;; __parse-next: [form rest-of-string] or nil when only whitespace/comments left.
(define (jolt-parse-next s)
  (rdr-call-as-data
   (lambda ()
     (let ((end (string-length s)))
       (let-values (((form j) (rdr-read-top s 0 end)))
         (if (rdr-eof? form)
             jolt-nil
             (jolt-vector (rdr-form->data form) (substring s j end))))))))

;; The same read, at an INDEX into s rather than off the front: (form . next-index),
;; or #f when only whitespace/comments remain. Handing back an index instead of the
;; rest of the string is what keeps a caller that reads a source file form by form
;; linear — jolt-parse-next copies the whole remaining input on every call, and a
;; host reader read that way (java/io.ss host-reader-read-form) was quadratic.
;; Scheme-level, for that one caller: the jolt-visible __parse-next is unchanged.
(define (rdr-parse-at s i)
  (rdr-read-one s i #f #f #f #f))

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
;; — #(s index line column skip-lf pending cached-origin-position stop peek? tags).
;; Every line and column is derived from the text past the origin.
;;
;; A read off a stream that counts no lines has one too, its counters #f, for the
;; last two: where the reader stood when it gave up (rdr-stop).
;;
;; The origin rides in rdr-data-read — #t for a data read off no stream, truthy
;; either way — rather than a parameter of its own: a read loop pays a thread
;; parameter's binding per form (~60ns), and the data read binds that one already.
(define (rdr-make-origin s i line col skip-lf pending)
  (vector s i line col skip-lf pending #f #f #f #f))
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
    (when (and (vector? o) (eq? (vector-ref o 0) s))
      (unless (vector-ref o 9) (vector-set! o 9 (make-eq-hashtable)))
      (hashtable-set! (vector-ref o 9) v k))
    v))
(define (rdr-reading-tag v construct)
  (let* ((o (rdr-data-read))
         (k (and (vector? o) (vector-ref o 9) (hashtable-ref (vector-ref o 9) v #f))))
    (if k
        (let ((stop (vector-ref o 7)) (peek? (vector-ref o 8)))
          (rdr-stop-at! (vector-ref o 0) k 'token)
          (let ((x (construct)))
            (vector-set! o 7 stop)
            (vector-set! o 8 peek?)
            x))
        (construct))))
(def-var! "clojure.core" "__reading-tag" (lambda (v f) (rdr-reading-tag v (lambda () (jolt-invoke f)))))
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

;; The stream's line at index K of s, when this read numbers lines — the line
;; the reference's reader stood on after reading the character before K. #f for
;; any other read, and for a nested read of some other string.
(define (rdr-numbered-line s k)
  (let ((o (rdr-numbering)))
    (and o (eq? (vector-ref o 0) s)
         (let-values (((line col skip-lf pending) (rdr-origin-advance o k))) line))))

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

;; Is E an EOF read error — bare, or the cause of a ReaderException?
(define (rdr-eof-error? e)
  (let* ((v (jolt-unwrap-throw e))
         (v (if (and (jolt-ex-info-record? v)
                     (member (jolt-ex-info-record-class-name v)
                             '("clojure.lang.LispReader$ReaderException"
                               "clojure.lang.EdnReader$ReaderException")))
                (jolt-ex-info-record-cause v)
                v))
         (d (rdr-read-error-of v)))
    (and d (eq? (jolt-get d rdr-kw-err-kind jolt-nil) rdr-kw-eof-kind))))

;; ONE form of s at index i, as DATA -> (form . next-index), or #f at end of
;; input when EOF-ERROR? is false (true raises "EOF while reading" there). EDN?
;; reads clojure.edn's grammar, CB validating each #_ discard, and is clojure.edn's
;; own tag pass, a procedure from the raw form to its value. ORIGIN numbers the read (see above),
;; and with one every error that escapes is raised as a ReaderException. ON-ERROR,
;; when passed, is told where a failed read leaves the stream (rdr-stop), as
;; (on-error k peek?).
(define (rdr-read-one s i origin edn? cb eof-error? . on-error)
  ;; with-exception-handler, not guard: a guard captures a continuation on every
  ;; read, which a read loop pays per form whether anything fails or not. The
  ;; handler runs where the error was raised — inside the read, rdr-numbering
  ;; still bound — and raises the wrapper from there.
  (if (or origin (pair? on-error))
      (let ((o (or origin (rdr-make-origin s i #f #f #f #f))))
        (with-exception-handler
          (lambda (e)
            (when (or (jolt-throw-condition? e) (error? e) (violation? e))
              (when (pair? on-error)
                (let-values (((k peek?) (rdr-stop o))) ((car on-error) k peek?)))
              (when origin (jolt-throw (rdr-reader-exception o e edn?))))
            (raise-continuable e))
          (lambda () (rdr-read-one-mode s i o edn? cb eof-error?))))
      (rdr-read-one-mode s i #f edn? cb eof-error?)))
(define (rdr-read-one-mode s i origin edn? cb eof-error?)
  (if edn?
      (parameterize ((rdr-edn-mode #t) (rdr-discard-cb cb))
        (rdr-read-one-data s i origin edn? eof-error?))
      (rdr-read-one-data s i origin edn? eof-error?)))
;; rdr-call-as-data's bindings, the origin carried in rdr-data-read (see
;; rdr-numbering).
(define (rdr-read-one-data s i origin edn? eof-error?)
  (parameterize ((rdr-source-file #f) (rdr-data-read (or origin #t)))
    (when (rdr-numbering) (rdr-origin-string-pos origin s))
    (let ((end (string-length s)))
      (let-values (((form j) (rdr-read-top s i end)))
        ;; the form is read; a data reader that throws says where (rdr-reading-tag)
        (when origin (vector-set! origin 7 j) (vector-set! origin 8 (rdr-token-end? s i j)))
        (cond ((not (rdr-eof? form)) (cons (if edn?
                                                  (parameterize ((rdr-edn-mode #f) (rdr-discard-cb #f))
                                                    (edn? form))
                                                  (rdr-form->data form))
                                              j))
              (eof-error? (rdr-eof-error s end "EOF while reading"))
              (else #f))))))

;; __read-tagged: apply a built-in data reader to an already-read form. The tag
;; is the :#name keyword the reader produced; #uuid/#inst reuse the inst-time ctors.
(define (jolt-read-tagged tag form)
  (cond
    ((eq? tag (keyword #f "#uuid"))
     (jolt-uuid-from-string form))
    ((eq? tag (keyword #f "#inst"))
     (when (string? form) (rdr-validate-inst! form))
     (jolt-inst-from-string form))
    ((eq? tag (keyword #f "bigdec")) (jolt-bigdec-from-string form))
    ;; No registered reader: consult *default-data-reader-fn*, else throw a clean,
    ;; catchable ex-info naming the tag, like the JVM's "No reader function for tag
    ;; foobar" (empty-pmap is a VALUE — the old (empty-pmap) applied it as a
    ;; procedure and crashed the Chez VM).
    (else (let ((dfn (rdr-default-data-reader-fn)))
            (if dfn (jolt-invoke dfn (rdr-tag->symbol tag) form)
                (let* ((nm (keyword-t-name tag))
                       (bare (if (and (> (string-length nm) 0) (char=? (string-ref nm 0) #\#))
                                 (substring nm 1 (string-length nm)) nm)))
                  (jolt-throw (jolt-ex-info (string-append "No reader function for tag " bare) empty-pmap))))))))

;; The jolt seam for rdr-parse-at: [form next-index] at an index into s, or nil
;; when only whitespace/comments remain. The IReader cursors in clojure.core
;; (50-io.clj) read at their offset through this, so draining a string form by
;; form stays linear — __parse-next below returns [form rest-of-string] and
;; copies the whole remaining input per call; it is kept for compatibility.
(define (jolt-parse-next-from s i)
  (let ((r (rdr-parse-at s i)))
    (if r (jolt-vector (car r) (cdr r)) jolt-nil)))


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
(def-var! "clojure.core" "__parse-next" jolt-parse-next)
(def-var! "clojure.core" "__parse-next-from" jolt-parse-next-from)

;; The *in* readers of 50-io.clj stand in for the LineNumberingPushbackReader a
;; JVM *in* is (stdin, with-in-str), so they number their reads the same way. A
;; reader keeps a numbering: the counters its buffer's index 0 stands at, as a
;; mutable #(line column skip-lf pending), advanced over whatever text it drops.
(define (jolt-numbering) (vector 1 1 #f #f))
(define (numbering-origin n s)
  (rdr-make-origin s 0 (vector-ref n 0) (vector-ref n 1) (vector-ref n 2) (vector-ref n 3)))
(define (jolt-numbering-advance! n s a b)
  (let-values (((line col skip-lf pending)
                (lnpr-advance s a b (vector-ref n 0) (vector-ref n 1) (vector-ref n 2) (vector-ref n 3))))
    (vector-set! n 0 line) (vector-set! n 1 col) (vector-set! n 2 skip-lf) (vector-set! n 3 pending)
    jolt-nil))
;; __parse-next-from, numbered: [form next-index], nil at end of input, and any
;; error a LispReader$ReaderException — after RESUME! is handed the index the
;; stream stands at past the error (rdr-stop).
(define (jolt-parse-next-numbered s i n resume!)
  (let ((r (rdr-read-one s i (numbering-origin n s) #f #f #f
                         (lambda (k peek?) (jolt-invoke resume! k)))))
    (if r (jolt-vector (car r) (cdr r)) jolt-nil)))
;; ...where S is the input so far and NEXT-LINE! gives the line after it, terminator
;; and all, or nil at the end. S takes in lines until the form is whole, and the
;; answer is [S end form], END nil when the input holds no form. RESUME! gets S too.
;; Parsing at each line would be quadratic over a long form, so once the form is past
;; ARRIVING-SMALL it waits for a line that may close it, or for its text to double.
(define arriving-small 4096)
(define (jolt-parse-next-arriving s i n resume! next-line!)
  ;; #f when S ends before a form does, and there may be more
  (define (parse s ended?)
    (define (cut-short? e) (and (not ended?) (rdr-eof-error? e)))
    (let ((stop (string-length s)))
      (jolt-catch-when (e ((cut-short? e) #f))
        (with-exception-handler
          (lambda (e)
            (unless (cut-short? e) (jolt-invoke resume! s stop))
            (raise-continuable e))
          (lambda ()
            (let ((r (rdr-read-one s i (numbering-origin n s) #f #f #f
                                   (lambda (k peek?) (set! stop k)))))
              (cond (r (jolt-vector s (cdr r) (car r)))
                    (ended? (jolt-vector s jolt-nil jolt-nil))
                    (else #f))))))))
  (let try ((s s) (depth 0) (mode 'code) (from i))
    (or (parse s #f)
        (let-values (((depth mode closed?) (arriving-scan s from depth mode)))
          (let gather ((lines (list s)) (len (string-length s)) (depth depth) (mode mode))
            (let ((line (jolt-invoke next-line!)))
              (if (jolt-nil? line)
                  (parse (apply string-append (reverse lines)) #t)
                  (let-values (((d m closed?) (arriving-scan line 0 depth mode)))
                    (let ((lines (cons line lines)) (len (fx+ len (string-length line))))
                      (if (or closed?
                              (and (fx<=? d 0) (eq? m 'code))
                              (fx<? (fx- len i) arriving-small)
                              (fx>? (fx- len i) (fx* 2 (fx- (string-length s) i))))
                          (try (apply string-append (reverse lines)) d m len)
                          (gather lines len d m)))))))))))
;; How deep in brackets S leaves off, from index K on, and in what: code, a comment, a
;; string, or just past the backslash of a character (escape) or in a string.
;; CLOSED? says depth crossed <= 0 in code mode at some point in this scan: a
;; form may have closed mid-line even though a later form reopened brackets.
(define (arriving-scan s k depth mode)
  (let ((end (string-length s)))
    (let loop ((k k) (depth depth) (mode mode) (closed? #f))
      (if (fx>=? k end)
          (values depth mode closed?)
          (let ((c (string-ref s k)))
            (case mode
              ((code)
               (case c
                 ((#\( #\[ #\{) (loop (fx+ k 1) (fx+ depth 1) 'code closed?))
                 ((#\) #\] #\})
                  (let ((d (fx- depth 1)))
                    (loop (fx+ k 1) d 'code (or closed? (fx<=? d 0)))))
                 ((#\;) (loop (fx+ k 1) depth 'comment closed?))
                 ((#\#)      ; #! starts a comment too, but not inside a token
                  (loop (fx+ k 1) depth
                        (if (and (fx<? (fx+ k 1) end) (char=? (string-ref s (fx+ k 1)) #\!)
                                 (or (fx=? k 0) (rdr-terminator? (string-ref s (fx- k 1)))))
                            'comment
                            'code)
                        closed?))
                 ((#\") (loop (fx+ k 1) depth 'string closed?))
                 ((#\\) (loop (fx+ k 1) depth 'escape closed?))
                 (else (loop (fx+ k 1) depth 'code closed?))))
              ((escape) (loop (fx+ k 1) depth 'code closed?))
              ((string-escape) (loop (fx+ k 1) depth 'string closed?))
              ((string)
               (loop (fx+ k 1) depth
                     (case c ((#\") 'code) ((#\\) 'string-escape) (else 'string))
                     (or closed?
                         (and (char=? c #\") (fx<=? depth 0)))))
              (else
               (loop (fx+ k 1) depth
                     (if (memv c '(#\newline #\return)) 'code 'comment)
                     closed?))))))))
(def-var! "clojure.core" "__parse-next-arriving" jolt-parse-next-arriving)
;; Raise end of input for a reader whose buffer is s: the reference's
;; ReaderException, standing past the whole input.
(define (jolt-read-eof s n)
  (rdr-read-one s (string-length s) (numbering-origin n s) #f #f #t))
(def-var! "clojure.core" "__numbering" jolt-numbering)
(def-var! "clojure.core" "__numbering-advance!" jolt-numbering-advance!)
(def-var! "clojure.core" "__parse-next-numbered" jolt-parse-next-numbered)
(def-var! "clojure.core" "__read-eof" jolt-read-eof)
;; Did the read of S from I through K stop at a token's end, on a \r it looked at?
(def-var! "clojure.core" "__read-ahead-cr?"
  (lambda (s i k)
    (and (fx<? k (string-length s)) (char=? (string-ref s k) #\return) (rdr-token-end? s i k))))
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
(def-var! "clojure.core" "__fold-line-endings" fold-line-endings)
;; java.lang.String.trim: strips every char at or below U+0020 from both ends.
;; read+string trims the text it returns with it.
(define (jstring-trim s)
  (let* ((n (string-length s))
         (a (let loop ((k 0)) (if (and (fx<? k n) (char<=? (string-ref s k) #\space)) (loop (fx+ k 1)) k)))
         (b (let loop ((k n)) (if (and (fx>? k a) (char<=? (string-ref s (fx- k 1)) #\space)) (loop (fx- k 1)) k))))
    (substring s a b)))
(def-var! "clojure.core" "__jtrim" jstring-trim)
(def-var! "clojure.core" "__read-tagged" jolt-read-tagged)
;; __read-form-raw: the read form WITHOUT building values — set/tagged literals
;; stay FORMS. clojure.edn reads this so it applies a #tag through its :readers/
;; :default (a #inst can be overridden to defer), rather than read-string building
;; the built-in #inst eagerly (which fails on a non-string like #inst ^:ref […]).
(def-var! "clojure.core" "__read-form-raw" jolt-read-form-raw)
(def-var! "clojure.core" "__read-form-edn" jolt-read-form-edn)
