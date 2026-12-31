;; natives-format.ss — the %-format engine for clojure.core `format`, over the
;; all-flonum number model. java.util.Formatter's grammar
;; (%[index$][flags][width][.prec]conv) and its conversions: %d %x %X %o (integer,
;; the radix ones unsigned), %f %e %E %g %G (decimal float), %a %A (hexadecimal
;; float), %s %S (str), %b %B (boolean), %h %H (hashcode hex), %c (char), %t %T
;; (date-time, rendered by the java.util date layer through set-format-datetime!),
;; %% and %n. A flag or precision a conversion cannot take is the JVM's refusal,
;; not a silent drop. Loaded after natives-misc.ss (uses jolt-str-render-one via
;; converters + jolt-truthy?).

(define (->long x) (exact (truncate x)))

;; Guard for the conversions that need a number. The JVM renders a nil argument as
;; "null" whatever the conversion, and rejects one it cannot take with
;; IllegalFormatConversionException, whose message names the conversion and the
;; argument's class ("d != java.lang.String"). Without this the argument reached a
;; Chez numeric primitive and the raw condition escaped with no class, so no catch
;; clause could select it. %c also takes a char.
(define (fmt-numeric d a f)
  (cond ((jolt-nil? a) "null")
        ((or (number? a) (and (or (char? a) (jsurr? a)) (char-ci=? d #\c))) (f a))
        (else (fmt-conversion-throw d a))))
;; %x / %X / %o are UNSIGNED conversions on the JVM: a negative argument prints the
;; two's complement of its integer type, not a signed magnitude ("%x" -1 was "-1"
;; here, which is wrong under any width). The WIDTH is the argument's Java type —
;; Byte 8 bits, Short 16, Integer 32, Long 64 — and jolt unifies every integer as
;; one type, so it cannot read the width off the argument and one of the two ends
;; must diverge. jolt takes the NARROWEST width that holds the value, which is the
;; JVM's answer whenever the value's origin type is the narrowest that holds it:
;; a byte out of a byte[] prints two digits and an int-sized hash prints eight,
;; so the hex-dump and percent-encode idioms match the JVM unmasked. The cost is a
;; long whose value fits narrower — (format "%x" (long -1)) is "ff" here and
;; "ffffffffffffffff" on the JVM — allowlisted under :integer-box-model. Masking
;; ((bit-and b 0xff)) pins the width explicitly and is identical on both.
;; A value outside the signed-64 range has no fixed-width two's complement to print
;; — the JVM would be holding a BigInteger there, whose %x is a signed magnitude
;; with a leading minus — so that is what it gets. Masking it to 64 bits, as the
;; width search would, silently rendered -(2^70) as "0".
(define (fmt-radix v radix)
  (let ((n (->long v)))
    (cond
      ((>= n 0) (number->string n radix))
      ((< n (- (expt 2 63))) (string-append "-" (number->string (- n) radix)))
      (else
       (let loop ((bits 8))
         (if (>= n (- (expt 2 (- bits 1))))
             (number->string (bitwise-and n (- (expt 2 bits) 1)) radix)
             (loop (fx* bits 2))))))))
(define (pad-left s n c) (if (fx>=? (string-length s) n) s (string-append (make-string (fx- n (string-length s)) c) s)))
;; The decimal separator %f renders. "." everywhere except inside a
;; String.format(Locale, …) call, which binds this to the locale's separator —
;; the JVM formats 123.045 as "123,045" under de. Bound rather than passed so
;; every directive path picks it up without threading an argument through.
(define format-decimal-sep (sa-make-fresh-parameter "."))
;; …and the , flag's grouping separator, "," but for the locale's ("1.234,5" under de)
(define format-grouping-sep (sa-make-fresh-parameter ","))
;; --- the decimal digits of a number ---------------------------------------------
;; (num-digits x) -> (values digits expo) for a finite x >= 0: digits are the
;; significant decimal digits with no leading or trailing zeros ("0" for zero),
;; and x = 0.DIGITS x 10^expo. A flonum's digits are Double.toString's
;; (number-print.ss jolt-flonum-digits), which is the digit string
;; java.util.Formatter rounds too: it formats from those digits, not from the
;; binary value, so 1.005 rounds to 1.01 at two places where the binary value
;; 1.00499… would round down, and (format "%.20f" 0.1) pads zeros rather than
;; printing the expansion. A BigDecimal's digits are its unscaled value against
;; its scale, exact.
(define (str-index s c)
  (let loop ((i 0))
    (cond ((fx=? i (string-length s)) #f) ((char=? (string-ref s i) c) i) (else (loop (fx+ i 1))))))
(define (digits-normalize raw expo)      ; drop leading zeros (each lowers expo) and trailing ones
  (let lead ((i 0))
    (if (and (fx<? i (string-length raw)) (char=? (string-ref raw i) #\0))
        (lead (fx+ i 1))
        (let trail ((j (string-length raw)))
          (cond ((fx=? j i) (values "0" 1))
                ((char=? (string-ref raw (fx- j 1)) #\0) (trail (fx- j 1)))
                (else (values (substring raw i j) (- expo i))))))))
;; A BigDecimal zero keeps its scale's exponent, as Formatter reads one off
;; unscaledValue and scale: 0.00M is 0.00e-02 under %e. A double zero is 0, 1.
(define (num-digits x)
  (if (jbigdec? x)
      (let ((u (number->string (abs (jbigdec-unscaled x)))))
        (if (= 0 (jbigdec-unscaled x))
            (values "0" (- 1 (jbigdec-scale x)))
            (digits-normalize u (- (string-length u) (jbigdec-scale x)))))
      (let ((d (jolt-flonum-digits (inexact x))))
        (values (car d) (cdr d)))))
;; (digits-round digits n) -> (cons digits* carry?): the first n digits, rounded
;; half up on the one after them -- java.util.Formatter's applyPrecision looks
;; at exactly that one digit. carry? says the round went past the top digit
;; (99.5 -> 100): digits* is then "1" and the caller's exponent grows by one.
(define (digits-round digits n)
  (let ((len (string-length digits)))
    (cond
      ((< n 0) (cons "" #f))
      ((>= n len) (cons digits #f))
      ((char<? (string-ref digits n) #\5) (cons (substring digits 0 n) #f))
      (else
       (let ((s (number->string (+ 1 (if (fx=? n 0) 0 (string->number (substring digits 0 n)))))))
         (if (fx>? (string-length s) n) (cons "1" #t) (cons s #f)))))))
;; the k-th digit (0-based from the top) of a digit string, 0 past either end
(define (digit-at d k)
  (if (and (fx>=? k 0) (fx<? k (string-length d))) (string-ref d k) #\0))
;; %f: prec fraction digits. The digits kept are the expo integer ones plus prec.
;; alt? is the # flag, which keeps the decimal separator at precision 0 ("3.").
(define (fmt-fixed digits expo prec alt?)
  (let* ((r (digits-round digits (+ expo prec)))
         (d (car r)) (expo (if (cdr r) (+ expo 1) expo))
         (int (if (or (<= expo 0) (string=? d "0"))   ; a zero, whatever its exponent
                  "0"
                  (let ((s (make-string expo)))
                    (do ((k 0 (fx+ k 1))) ((fx=? k expo) s) (string-set! s k (digit-at d k))))))
         (frac (let ((s (make-string prec)))
                 (do ((i 0 (fx+ i 1))) ((fx=? i prec) s) (string-set! s i (digit-at d (+ expo i)))))))
    (if (or (fx>? prec 0) alt?) (string-append int (format-decimal-sep) frac) int)))
;; %e: d.dddddde+xx, prec fraction digits, the exponent at least two digits with
;; a sign. prec+1 significant digits are kept. alt? as for fmt-fixed ("1.e+00").
(define (fmt-sci digits expo prec alt?)
  (let* ((r (digits-round digits (fx+ prec 1)))
         (d (car r)) (expo (if (cdr r) (+ expo 1) expo))
         (e (- expo 1))
         (frac (let ((s (make-string prec)))
                 (do ((i 0 (fx+ i 1))) ((fx=? i prec) s) (string-set! s i (digit-at d (fx+ i 1))))))
         (es (number->string (abs e))))
    (string-append (string (digit-at d 0))
                   (if (or (fx>? prec 0) alt?) (string-append (format-decimal-sep) frac) "")
                   "e" (if (< e 0) "-" "+")
                   (if (fx<? (string-length es) 2) (string-append "0" es) es))))
;; %g: prec significant digits (a 0 reads as 1); fixed notation when the ROUNDED
;; value is in [10^-4, 10^prec), scientific otherwise -- Java's rule, which is
;; why (format "%.3g" 1234.5) is 1.23e+03 and 0.00001234 is 1.23400e-05. The
;; digits are rounded once, here; the notation only lays them out.
;;
;; GROUP is the , flag's separator pass, and it belongs INSIDE this choice: the
;; JVM groups the mantissa and appends the exponent after, so the , flag is a
;; no-op on the scientific branch (its mantissa has one integer digit). Applying
;; it to the finished rendering instead put a separator in the exponent --
;; (format "%,.1g" 1234.5) was "1e,+03" against the JVM's "1e+03".
(define (fmt-general digits expo prec group)
  (let* ((prec (if (fx=? prec 0) 1 prec))
         (r (digits-round digits prec))
         (d (car r)) (expo (if (cdr r) (+ expo 1) expo))
         (e (- expo 1)))
    ;; Formatter tests a BigDecimal against ZERO with equals, which counts the
    ;; scale, so only 0M (and a double zero) is fixed; 0.000M is 0.00000e-03
    (if (and (>= e -4) (< e prec) (not (and (string=? d "0") (not (eqv? expo 1)))))
        (group (fmt-fixed d expo (fx- prec (fx+ e 1)) #f))
        (fmt-sci d expo (fx- prec 1) #f))))
;; digit grouping for the , flag: the integer part in threes, the fraction as is
(define (fmt-group s)
  (let* ((sep (format-decimal-sep))
         (dot (str-index s (string-ref sep 0)))
         (int (if dot (substring s 0 dot) s))
         (rest (if dot (substring s dot (string-length s)) "")))
    (let loop ((i (string-length int)) (acc '()))
      (if (fx<=? i 3)
          (apply string-append (substring int 0 i) (append acc (list rest)))
          (loop (fx- i 3) (cons (string-append (format-grouping-sep) (substring int (fx- i 3) i)) acc))))))

;; --- %a: the hexadecimal-float conversion ----------------------------------------
;; With NO precision %a is Double.toHexString's spelling: 0x1.<13 hex mantissa
;; digits>p<exponent> with trailing zeros dropped (one digit always kept), and a
;; SUBNORMAL left denormalized as 0x0.<digits>p-1022.
;;
;; With a precision it is exactly p hex fraction digits, always NORMALIZED to a
;; leading 0x1. (so a subnormal gains an exponent below -1022: %.1a of
;; Double/MIN_VALUE is 0x1.0p-1074, not 0x0.0000000000001p-1022) and zero-padded
;; out past the 13 digits a double can hold. The significand rounds HALF TO EVEN
;; at 1+4p bits, which is what java.util.Formatter does — 0x1.28p0 at one digit
;; is 0x1.2p0 and 0x1.38p0 is 0x1.4p0 — and a round that carries past the leading
;; digit raises the exponent (0x1.f81p0 -> 0x1.0p1).
;;
;; Both read the flonum's EXACT rational value (its denominator is a power of
;; two), so there is no bit twiddling and a denormal needs no special case.
(define (fmt-hex-digits v n)             ; the integer v as n hex digits, zero-padded
  ;; Chez spells hex digits upper case; %a is the lower-case conversion and %A
  ;; upcases the whole rendering.
  (let ((s (string-downcase (number->string v 16))))
    (string-append (make-string (max 0 (- n (string-length s))) #\0) s)))
(define (fmt-hex-strip s)                ; drop trailing zeros, keep one digit
  (let loop ((j (string-length s)))
    (cond ((fx<=? j 1) (substring s 0 1))
          ((char=? (string-ref s (fx- j 1)) #\0) (loop (fx- j 1)))
          (else (substring s 0 j)))))
(define (fmt-hex-float x prec)
  (let ((r (exact (abs x))))
    (if (= r 0)
        (if prec
            (string-append "0x0." (make-string (max 1 prec) #\0) "p0")
            "0x0.0p0")
        ;; e = floor(log2 r), so v = r/2^e is in [1,2)
        (let loop ((e 0) (v r))
          (cond
            ((>= v 2) (loop (+ e 1) (/ v 2)))
            ((< v 1) (loop (- e 1) (* v 2)))
            (prec
             (let* ((p (max 1 prec))
                    (unit (expt 16 p))
                    (scaled (* v unit))
                    (q (floor scaled))
                    (rem (- scaled q))
                    (m (cond ((> rem 1/2) (+ q 1))
                             ((< rem 1/2) q)
                             ((even? q) q)
                             (else (+ q 1))))
                    (carry? (>= m (* 2 unit)))
                    (m (if carry? unit m))
                    (e (if carry? (+ e 1) e)))
               (string-append "0x1." (fmt-hex-digits (- m unit) p) "p" (number->string e))))
            ((>= e -1022)                ; normal: 1.<52 stored mantissa bits>
             (string-append "0x1." (fmt-hex-strip (fmt-hex-digits (* (- v 1) (expt 2 52)) 13))
                            "p" (number->string e)))
            (else                        ; subnormal: 0.<the 52 bits>p-1022
             (string-append "0x0." (fmt-hex-strip (fmt-hex-digits (* r (expt 2 1074)) 13))
                            "p-1022")))))))
;; %a's 0 flag pads AFTER the "0x" prefix, where the JVM puts it ("0x01.0p0"),
;; and its ( and , flags are refused outright (checked by the flag table), so it
;; cannot share fmt-sign-pad.
(define (fmt-hex-float-pad neg? body flags width)
  (let* ((prefix (cond (neg? "-")
                       ((fmt-flag? flags #\+) "+")
                       ((fmt-flag? flags #\space) " ")
                       (else "")))
         (n (fx+ (string-length prefix) (string-length body))))
    (cond ((or (not width) (fx>=? n width)) (string-append prefix body))
          ((fmt-flag? flags #\-) (string-append prefix body (make-string (fx- width n) #\space)))
          ((fmt-flag? flags #\0)
           (string-append prefix "0x" (make-string (fx- width n) #\0)
                          (substring body 2 (string-length body))))
          (else (string-append (make-string (fx- width n) #\space) prefix body)))))

;; --- one conversion --------------------------------------------------------------
;; A signed numeric conversion renders (vector neg? magnitude zero-pad?) and then
;; shares the sign, the grouping and the padding with every other one: the sign
;; is "-" (or "(…)" under the ( flag), "+" under +, " " under space; a 0 flag
;; pads with zeros AFTER the sign, as the JVM does ("-0003.00", not "000-3.00");
;; NaN and Infinity take the sign but never the zeros.
(define (fmt-flag? flags c) (and (memv c flags) #t))
(define (fmt-sign-pad neg? body flags width zero-ok?)
  (let* ((prefix (cond (neg? (if (fmt-flag? flags #\() "(" "-"))
                       ((fmt-flag? flags #\+) "+")
                       ((fmt-flag? flags #\space) " ")
                       (else "")))
         (suffix (if (and neg? (fmt-flag? flags #\()) ")" ""))
         (n (fx+ (string-length prefix) (fx+ (string-length body) (string-length suffix)))))
    (cond ((or (not width) (fx>=? n width)) (string-append prefix body suffix))
          ((fmt-flag? flags #\-) (string-append prefix body suffix (make-string (fx- width n) #\space)))
          ((and zero-ok? (fmt-flag? flags #\0)) (string-append prefix (make-string (fx- width n) #\0) body suffix))
          (else (string-append (make-string (fx- width n) #\space) prefix body suffix)))))
;; pad to width: left-justify with spaces, else right-justify (zero-pad only
;; where the caller says the conversion takes it)
(define (fmt-pad s flags width zero-ok?)
  (if (and width (fx<? (string-length s) width))
      (let ((p (fx- width (string-length s))))
        (cond ((fmt-flag? flags #\-) (string-append s (make-string p #\space)))
              (else (string-append (make-string p (if (and zero-ok? (fmt-flag? flags #\0)) #\0 #\space)) s))))
      s))

;; --- the conditions java.util.Formatter raises -----------------------------------
;; Every one is a java.util.IllegalFormatException (class-hierarchy.ss), so a
;; (catch IllegalFormatException …) over a bad format string selects all of them
;; the way it does on the JVM.
(define (fmt-jvm-throw cls msg) (jolt-throw (jolt-host-throwable cls msg)))
(define (fmt-unknown-conversion s)
  (fmt-jvm-throw "java.util.UnknownFormatConversionException"
                 (string-append "Conversion = '" s "'")))
;; Formatter keeps %E as e plus an UPPERCASE flag, so these two messages name
;; the lower-case conversion: %,E is "Conversion = e", %X of 1.5 "x != …".
(define (fmt-conversion-throw d a)
  (fmt-jvm-throw "java.util.IllegalFormatConversionException"
                 (string-append (string (char-downcase d)) " != " (jolt-class-label a))))
(define (fmt-precision-throw p)
  (fmt-jvm-throw "java.util.IllegalFormatPrecisionException" (number->string p)))
(define (fmt-width-throw w)
  (fmt-jvm-throw "java.util.IllegalFormatWidthException" (number->string w)))
(define (fmt-flag-mismatch d c)
  (fmt-jvm-throw "java.util.FormatFlagsConversionMismatchException"
                 (string-append "Conversion = " (string d) ", Flags = " (string c))))
(define (fmt-missing-arg spec)
  (fmt-jvm-throw "java.util.MissingFormatArgumentException"
                 (string-append "Format specifier '" spec "'")))
;; An index past int range is the JVM's Integer.MIN_VALUE case, which says so.
(define (fmt-arg-index-throw n)
  (fmt-jvm-throw "java.util.IllegalFormatArgumentIndexException"
                 (if (> n fmt-int-max)
                     "Format argument index: (not representable as int)"
                     (string-append "Illegal format argument index = " (number->string n)))))

;; --- checking a specifier, in java.util.Formatter's order -------------------------
;; The JVM rejects a flag a conversion cannot use rather than ignoring it, and
;; the refusal is part of the contract a caller catches: %#d and %,e are
;; FormatFlagsConversionMismatchException, %.2d is IllegalFormatPrecisionException.
;; Silently dropping them let a typo'd format string render, which is worse than
;; the throw — a %,d that meant %,f printed ungrouped and looked fine.
;;
;; A specifier wrong in more than one way throws whichever problem Formatter
;; checks FIRST, and the order differs per conversion category (the
;; FormatSpecifier constructor's checkGeneral / checkCharacter / checkInteger /
;; checkFloat / checkText / checkDateTime), so it is one arm per category below,
;; each in its JDK order: %#.2d is the precision exception, %-#d the missing
;; width, %+% the flags exception (#2043). These are parse-time checks: the JVM
;; runs them over the whole format string before it looks at any argument.

;; Formatter's flag order, which every message that names flags uses — ^ is its
;; internal UPPERCASE flag (%X, %E …), shown only by IllegalFormatFlagsException.
(define (fmt-canon-flags flags upper?)
  (let loop ((cs '(#\- #\^ #\# #\+ #\space #\0 #\, #\( #\<)) (out '()))
    (cond ((null? cs) (list->string (reverse out)))
          ((if (char=? (car cs) #\^) upper? (fmt-flag? flags (car cs)))
           (loop (cdr cs) (cons (car cs) out)))
          (else (loop (cdr cs) out)))))
;; The specifier as FormatSpecifier.toString spells it, the text the
;; MissingFormatWidth / MissingFormatArgument messages carry: flags in canonical
;; order, then the explicit index, width, precision, and the conversion (a date
;; one as t/T plus its sub-conversion, upcased under T).
(define (fmt-spec-string flags idx width prec d sub)
  (string-append "%" (fmt-canon-flags flags #f)
                 (if idx (string-append (number->string idx) "$") "")
                 (if width (number->string width) "")
                 (if prec (string-append "." (number->string prec)) "")
                 (if sub
                     (string d (if (char=? d #\T) (char-upcase sub) sub))
                     (string d))))
(define (fmt-flags-throw flags upper?)
  (fmt-jvm-throw "java.util.IllegalFormatFlagsException"
                 (string-append "Flags = '" (fmt-canon-flags flags upper?) "'")))
;; checkBadFlags: every flag of BAD that is present, named together.
(define (fmt-check-bad-flags conv flags bad)
  (let loop ((bad bad) (hit '()))
    (cond ((pair? bad)
           (loop (cdr bad) (if (fmt-flag? flags (car bad)) (cons (car bad) hit) hit)))
          ((pair? hit)
           (fmt-jvm-throw "java.util.FormatFlagsConversionMismatchException"
                          (string-append "Conversion = " (string conv)
                                         ", Flags = " (fmt-canon-flags hit #f)))))))
;; The sub-conversions a %t / %T takes (Formatter.DateTime.isValid).
(define (fmt-date-conversion? c)
  (and (memv c (string->list "HIklMNLQpsSTzZaAbBCdehjmyYrRcDF")) #t))
(define (fmt-check-spec d sub flags width prec idx)
  (define lc (char-downcase d))
  (define (missing-width-unless-width . cs)
    (when (and (not width)
               (let any ((cs cs)) (and (pair? cs) (or (fmt-flag? flags (car cs)) (any (cdr cs))))))
      (fmt-jvm-throw "java.util.MissingFormatWidthException"
                     (fmt-spec-string flags idx width prec d sub))))
  (define (no-precision) (when prec (fmt-precision-throw prec)))
  ;; checkNumeric: - and 0 need a width; + with space, and - with 0, conflict
  (define (numeric)
    (missing-width-unless-width #\- #\0)
    (when (or (and (fmt-flag? flags #\+) (fmt-flag? flags #\space))
              (and (fmt-flag? flags #\-) (fmt-flag? flags #\0)))
      (fmt-flags-throw flags (char-upper-case? d))))
  (cond
    (sub
     (no-precision)
     (unless (fmt-date-conversion? sub) (fmt-unknown-conversion (string #\t sub)))
     (fmt-check-bad-flags sub flags '(#\# #\+ #\space #\0 #\, #\())
     (missing-width-unless-width #\-))
    ((memv lc '(#\b #\h #\s))
     (when (and (memv lc '(#\b #\h)) (fmt-flag? flags #\#)) (fmt-check-bad-flags lc flags '(#\#)))
     (missing-width-unless-width #\-)
     (fmt-check-bad-flags lc flags '(#\+ #\space #\0 #\, #\()))
    ((char=? lc #\c)
     (no-precision)
     (fmt-check-bad-flags lc flags '(#\# #\+ #\space #\0 #\, #\())
     (missing-width-unless-width #\-))
    ((memv d '(#\d #\o #\x #\X))
     (numeric)
     (no-precision)
     (fmt-check-bad-flags lc flags (if (char=? d #\d) '(#\#) '(#\,))))
    ((memv d '(#\e #\E #\f #\g #\G #\a #\A))
     (numeric)
     (fmt-check-bad-flags lc flags (case lc ((#\a) '(#\( #\,)) ((#\e) '(#\,)) ((#\g) '(#\#)) (else '()))))
    ((char=? d #\%)
     (no-precision)
     (unless (or (null? flags) (and (null? (cdr flags)) (char=? (car flags) #\-)))
       (fmt-flags-throw flags #f))
     (missing-width-unless-width #\-))
    ((char=? d #\n)
     (no-precision)
     (when width (fmt-width-throw width))
     (unless (null? flags) (fmt-flags-throw flags #f)))
    (else (fmt-unknown-conversion (string d)))))
;; Checks the JVM makes when it PRINTS, once the argument is known: # on %s is
;; for a Formattable argument (jolt has none), and ( + and space on a RADIX
;; conversion are for a BigInteger only — the JVM formats a long as its
;; two's-complement bit pattern there, which has no sign to show.
(define (fmt-check-radix-sign-flags d a flags)
  (unless (bignum? a)
    (fmt-check-bad-flags (char-downcase d) flags '(#\( #\+ #\space))))
;; the # flag's radix prefix, empty when the flag is absent
(define (fmt-alt-prefix d flags)
  (if (fmt-flag? flags #\#)
      (case d ((#\x) "0x") ((#\X) "0X") ((#\o) "0") (else ""))
      ""))
;; precision TRUNCATES a general conversion's rendering
(define (fmt-truncate s prec)
  (if (and prec (fx<? prec (string-length s))) (substring s 0 prec) s))

;; %h is Integer.toHexString(arg.hashCode()) — the argument's JAVA hashCode (not
;; its Clojure hasheq, which is a different number for a string) as UNSIGNED
;; 32-bit hex, and "null" for nil. It reads that off the same .hashCode dispatch
;; a (.hashCode x) call takes, so the two always agree; where jolt's hashCode
;; itself diverges from the JVM's (a double, under the all-flonum number model)
;; %h carries that same divergence and no new one. Chez spells hex digits upper
;; case and %h is the lower-case conversion.
(define (fmt-hash a)
  (if (jolt-nil? a)
      "null"
      (string-downcase
       (number->string (bitwise-and (->long (record-method-dispatch a "hashCode" jolt-nil))
                                    #xffffffff)
                       16))))

;; %t / %T render the fields of a date-time value, which live in the java.util
;; date layer (java/inst-time.ss) — loaded well after this file, and the layer
;; that owns the default zone, the epoch-ms projection and the locale month/day
;; names. It installs the renderer here on load; until it does, a %t is the
;; UnknownFormatConversionException a host with no date layer should give.
;; The renderer takes (sub-conversion-char argument) and returns the LOWER-case
;; rendering; %T upcases the whole result, exactly as the JVM does.
(define format-datetime-hook #f)
(define (set-format-datetime! f) (set! format-datetime-hook f))
(define (fmt-datetime d sub a)
  (or (and format-datetime-hook (format-datetime-hook sub a))
      (fmt-unknown-conversion (string d sub))))

;; %d %x %X %o take an integer -- Byte through BigInteger on the JVM, never a
;; Double or a Ratio (IllegalFormatConversionException there, so here too).
(define (fmt-integer? a) (and (number? a) (exact? a) (integer? a)))
;; A nil argument prints through Formatter's general path as "null": a precision
;; truncates it and an upper-case conversion upcases it, so %E of nil is "NULL"
;; and %.2e is "nu". An upper-case conversion upcases NaN and Infinity too.
(define (fmt-upper d s) (if (char-upper-case? d) (string-upcase s) s))
(define (fmt-null d flags width prec)
  (fmt-pad (fmt-upper d (fmt-truncate "null" prec)) flags width #f))
;; %f %e %g %a take a Float, a Double or a BigDecimal; an integer or a ratio is
;; the same refusal. NaN and the infinities print as the JVM prints them.
(define (fmt-real d a flags width prec render)
  (cond
    ((jolt-nil? a) (fmt-null d flags width prec))
    ;; Formatter prints a Float as the double it widens to
    ((jfloat? a) (fmt-real d (jfloat-fl a) flags width prec render))
    ((flonum? a)
     (cond ((nan? a) (fmt-sign-pad #f (fmt-upper d "NaN") flags width #f))
           ((infinite? a) (fmt-sign-pad (< a 0) (fmt-upper d "Infinity") flags width #f))
           (else (let-values (((ds ex) (num-digits (abs a))))
                   (fmt-sign-pad (or (< a 0) (eqv? a -0.0)) (render ds ex) flags width #t)))))
    ((jbigdec? a)
     (let-values (((ds ex) (num-digits a)))
       (fmt-sign-pad (< (jbigdec-unscaled a) 0) (render ds ex) flags width #t)))
    (else (fmt-conversion-throw d a))))
;; %a takes the same argument types but renders from the flonum itself, not from
;; its decimal digits, and pads its own way.
(define (fmt-hex-real d a flags width prec)
  (cond
    ((jolt-nil? a) (fmt-null d flags width prec))
    ((jfloat? a) (fmt-hex-real d (jfloat-fl a) flags width prec))
    ((flonum? a)
     (cond ((nan? a) (fmt-sign-pad #f (fmt-upper d "NaN") flags width #f))
           ((infinite? a) (fmt-sign-pad (< a 0) (fmt-upper d "Infinity") flags width #f))
           (else (fmt-hex-float-pad (or (< a 0) (eqv? a -0.0))
                                    (fmt-upper d (fmt-hex-float a prec))
                                    flags width))))
    (else (fmt-conversion-throw d a))))
;; %c of a number is Character.isValidCodePoint: past U+10FFFF is the JVM's
;; IllegalFormatCodePointException — not the raw Chez condition integer->char
;; would raise, which no catch clause could select. A lone surrogate is a valid
;; code point there and renders as itself; a Chez string holds code points, not
;; UTF-16 units, so it has no representation here and renders as U+FFFD.
(define (fmt-code-point n)
  (let ((cp (->long n)))
    (cond ((or (< cp 0) (> cp #x10FFFF))
           (fmt-jvm-throw "java.util.IllegalFormatCodePointException"
                          (string-append "Code point = 0x" (number->string (if (< cp 0) (- cp) cp) 16))))
          ((and (>= cp #xD800) (<= cp #xDFFF)) (integer->char #xFFFD))
          (else (integer->char cp)))))
(define (fmt-directive d a flags width prec)
  ;; # on %s asks a Formattable argument for its alternate form; nothing is one
  (when (and (memv d '(#\s #\S)) (fmt-flag? flags #\#)) (fmt-flag-mismatch #\s #\#))
  (let ((grouped (lambda (s) (if (fmt-flag? flags #\,) (fmt-group s) s)))
        (up (lambda (f) (lambda (ds ex) (string-upcase (f ds ex)))))
        (alt? (fmt-flag? flags #\#)))
    (case d
      ((#\d) (cond ((jolt-nil? a) (fmt-null d flags width prec))
                   ((fmt-integer? a) (fmt-sign-pad (< a 0) (grouped (number->string (abs a))) flags width #t))
                   (else (fmt-conversion-throw d a))))
      ((#\f) (fmt-real d a flags width prec (lambda (ds ex) (grouped (fmt-fixed ds ex (or prec 6) alt?)))))
      ((#\e) (fmt-real d a flags width prec (lambda (ds ex) (fmt-sci ds ex (or prec 6) alt?))))
      ((#\E) (fmt-real d a flags width prec (up (lambda (ds ex) (fmt-sci ds ex (or prec 6) alt?)))))
      ((#\g) (fmt-real d a flags width prec (lambda (ds ex) (fmt-general ds ex (or prec 6) grouped))))
      ((#\G) (fmt-real d a flags width prec (up (lambda (ds ex) (fmt-general ds ex (or prec 6) grouped)))))
      ((#\a #\A) (fmt-hex-real d a flags width prec))
      ((#\x #\X #\o)
       (cond ((jolt-nil? a) (fmt-null d flags width prec))
             ((fmt-integer? a)
              (fmt-check-radix-sign-flags d a flags)
              ;; Chez spells hex digits in upper case; %x is the lower-case conversion
              (let* ((s (fmt-radix a (if (char=? d #\o) 8 16)))
                     (s (cond ((char=? d #\X) (string-upcase s))
                              ((char=? d #\x) (string-downcase s))
                              (else s)))
                     (pfx (fmt-alt-prefix d flags)))
                ;; the 0 flag's zeros go between the # prefix and the digits, as
                ;; the JVM's do ("0x000000ff", not "000000 0xff")
                (if (and width (fmt-flag? flags #\0) (not (fmt-flag? flags #\-))
                         (fx<? (fx+ (string-length pfx) (string-length s)) width))
                    (string-append pfx (make-string (fx- width (fx+ (string-length pfx) (string-length s))) #\0) s)
                    (fmt-pad (string-append pfx s) flags width #f))))
             (else (fmt-conversion-throw d a))))
      ;; %s is the argument's toString, so a collection renders as str renders it,
      ;; strings inside it quoted: (format "%s" ["a"]) is "[\"a\"]"
      ((#\s) (fmt-pad (fmt-truncate (if (jolt-nil? a) "null" (jolt-str-one a)) prec) flags width #f))
      ((#\S) (fmt-pad (string-upcase (fmt-truncate (if (jolt-nil? a) "null" (jolt-str-one a)) prec)) flags width #f))
      ((#\b) (fmt-pad (fmt-truncate (if (jolt-truthy? a) "true" "false") prec) flags width #f))
      ((#\B) (fmt-pad (string-upcase (fmt-truncate (if (jolt-truthy? a) "true" "false") prec)) flags width #f))
      ((#\h) (fmt-pad (fmt-truncate (fmt-hash a) prec) flags width #f))
      ((#\H) (fmt-pad (string-upcase (fmt-truncate (fmt-hash a) prec)) flags width #f))
      ;; a surrogate unit ((char 0xD83D)) is a char too; on its own it is a
      ;; lone unit, U+FFFD in finished text
      ((#\c #\C) (fmt-pad (fmt-upper d (fmt-numeric d a (lambda (n) (cond ((char? n) (string n))
                                                                       ((jsurr? n) jolt-replacement-string)
                                                                       (else (string (fmt-code-point n)))))))
                          flags width #f))
      (else (fmt-unknown-conversion (string d))))))

;; --- the format string -----------------------------------------------------------
;; A directive is %[argument_index$][flags][width][.precision][t|T]conversion,
;; java.util.Formatter's grammar. The argument index and the width are both
;; digits, and only the '$' tells them apart, so the index is scanned ahead and
;; rolled back when there is none: "%12s" is width 12, "%12$s" is argument 12.
(define (fmt-digit? c) (and (char>=? c #\0) (char<=? c #\9)))
;; An index, width or precision is a Java int. A digit run longer than that is
;; not representable, and the JVM says so with the conversion's own exception
;; (IllegalFormatArgumentIndexException / …WidthException / …PrecisionException)
;; rather than a numeric fault — so the scanner SATURATES one digit past int-max
;; instead of growing a bignum, which used to reach fx* and escape as a raw
;; "fixnum overflow" ArithmeticException that no catch clause could select.
(define fmt-int-max 2147483647)
;;
;; Formatter PARSES the whole format string before it prints anything — every
;; specifier's own checks (fmt-check-spec) run first, and only then are the
;; arguments looked up and rendered — so a bad specifier anywhere wins over a
;; missing or mistyped argument anywhere, and a printf that fails parsing writes
;; nothing. jolt-format* keeps the same two phases: fmt-parse answers the pieces,
;; then they are rendered.
(define (jolt-format fmt . args) (jolt-format* #f fmt args))
;; Formatter's grammar as its regex states it:
;;   %(\d+\$)?([-#+ 0,(\<]*)?(\d+)?(\.\d+)?([tT])?([a-zA-Z%])
;; A '%' that does not start a match is UnknownFormatConversionException naming
;; the character after it ("abc%" names '%', "%1$" names '1', "%.s" names '.').
;; The pieces are (start . end) for literal text and, for a directive,
;; #(idx flags width prec conversion sub-conversion-or-#f).
(define (fmt-letter? c)
  (or (and (char>=? c #\a) (char<=? c #\z)) (and (char>=? c #\A) (char<=? c #\Z))))
(define (fmt-parse fmt n)
  ;; DIGITS from i: (cons value next-index), or #f when there are none. The
  ;; value saturates at fmt-int-max + 1, so "not representable as an int" is
  ;; visible to the caller without any bignum arithmetic.
  (define (scan-digits i)
    (let loop ((j i) (acc 0) (any #f))
      (if (and (fx<? j n) (fmt-digit? (string-ref fmt j)))
          (loop (fx+ j 1)
                (let ((v (fx+ (fx* (fxmin acc (fx+ fmt-int-max 1)) 10)
                              (fx- (char->integer (string-ref fmt j)) 48))))
                  (if (fx>? v fmt-int-max) (fx+ fmt-int-max 1) v))
                #t)
          (and any (cons acc j)))))
  ;; DIGITS '$' from i -> (cons index next-index), else #f
  (define (scan-index i)
    (let ((ds (scan-digits i)))
      (and ds (fx<? (cdr ds) n) (char=? (string-ref fmt (cdr ds)) #\$)
           (cons (car ds) (fx+ (cdr ds) 1)))))
  ;; the flags, in any order, and the first one given twice (#f if none); a 0
  ;; is a flag only ahead of the width
  (define (scan-flags i)
    (let loop ((j i) (acc '()) (dup #f))
      (if (and (fx<? j n) (memv (string-ref fmt j) '(#\- #\# #\+ #\space #\0 #\, #\( #\<)))
          (let ((c (string-ref fmt j)))
            (loop (fx+ j 1) (cons c acc) (or dup (and (memv c acc) c))))
          (vector acc dup j))))
  ;; '.' DIGITS from i -> (cons precision next-index); without a digit there is
  ;; no precision, and the '.' is left for the conversion (which it is not)
  (define (scan-prec i)
    (let ((ds (and (fx<? i n) (char=? (string-ref fmt i) #\.) (scan-digits (fx+ i 1)))))
      (or ds (cons #f i))))
  (define (conv-char? j)
    (and (fx<? j n) (let ((c (string-ref fmt j))) (or (fmt-letter? c) (char=? c #\%)))))
  ;; the directive at i (a '%'): (cons piece next-index)
  (define (directive i)
    (when (fx>=? (fx+ i 1) n) (fmt-unknown-conversion "%"))
    (let* ((idx (scan-index (fx+ i 1)))
           (fl (scan-flags (if idx (cdr idx) (fx+ i 1))))
           (flags (vector-ref fl 0))
           (w (scan-digits (vector-ref fl 2)))
           (pr (scan-prec (if w (cdr w) (vector-ref fl 2))))
           (width (and w (car w)))
           (prec (car pr))
           (j (cdr pr))
           (date? (and (fx<? j n) (memv (string-ref fmt j) '(#\t #\T)) (conv-char? (fx+ j 1)))))
      (unless (or date? (conv-char? j))
        (fmt-unknown-conversion (string (string-ref fmt (fx+ i 1)))))
      ;; FormatSpecifier's constructor order: index, flags, width, precision,
      ;; conversion, then the per-category checks
      (when idx
        (when (or (fx=? (car idx) 0) (fx>? (car idx) fmt-int-max)) (fmt-arg-index-throw (car idx))))
      (when (vector-ref fl 1)
        (fmt-jvm-throw "java.util.DuplicateFormatFlagsException"
                       (string-append "Flags = '" (string (vector-ref fl 1)) "'")))
      (when (and width (fx>? width fmt-int-max)) (fmt-width-throw (- (+ fmt-int-max 1))))
      (when (and prec (fx>? prec fmt-int-max)) (fmt-precision-throw (- (+ fmt-int-max 1))))
      (let ((d (string-ref fmt j))
            (sub (and date? (string-ref fmt (fx+ j 1)))))
        (fmt-check-spec d sub flags width prec (and idx (car idx)))
        (cons (vector (and idx (car idx)) flags width prec d sub)
              (if date? (fx+ j 2) (fx+ j 1))))))
  (let loop ((i 0) (lit 0) (acc '()))
    (define (with-lit acc) (if (fx<? lit i) (cons (cons lit i) acc) acc))
    (cond ((fx>=? i n) (reverse (with-lit acc)))
          ((char=? (string-ref fmt i) #\%)
           (let ((d (directive i)))
             (loop (cdr d) (cdr d) (cons (car d) (with-lit acc)))))
          (else (loop (fx+ i 1) lit acc)))))
;; SINK, when not #f, is handed the output a piece at a time, in the units
;; java.util.Formatter appends to its destination: each run of literal text, and
;; each directive's text (%n and %% included). PrintWriter/PrintStream .printf
;; write those pieces separately, as the JDK's do; format and String/format pass
;; #f and get the one string.
(define (jolt-format* sink fmt args)
  (let* ((fmt (if (string? fmt) fmt
                  (jolt-cast-throw fmt "java.lang.String" (jolt-null-invoke "String.length()" "s"))))
         (pieces (fmt-parse fmt (string-length fmt)))
         (argv (list->vector args))
         (nargs (vector-length argv))
         (out (open-output-string)))
    (define (piece!)
      (when sink
        (let ((s (get-output-string out)))
          (unless (string=? s "") (sink s)))))
    (let loop ((ps pieces) (ordinary 0) (last -1))
      (if (null? ps)
          (begin (piece!) (get-output-string out))
          (let ((p (car ps)))
            (if (pair? p)
                (begin (display (substring fmt (car p) (cdr p)) out)
                       (piece!)
                       (loop (cdr ps) ordinary last))
                (let ((idx (vector-ref p 0)) (flags (vector-ref p 1))
                      (width (vector-ref p 2)) (prec (vector-ref p 3))
                      (d (vector-ref p 4)) (sub (vector-ref p 5)))
                  (cond
                    ;; %%: a literal percent, taking a width but no argument
                    ((char=? d #\%)
                     (display (fmt-pad "%" flags width #f) out)
                     (piece!)
                     (loop (cdr ps) ordinary last))
                    ;; %n: the line separator, taking neither width nor argument
                    ((char=? d #\n)
                     (write-char #\newline out)
                     (piece!)
                     (loop (cdr ps) ordinary last))
                    (else
                     ;; the argument: an explicit index (1-based), the previous
                     ;; one under the < flag, else the next un-indexed one
                     (let ((k (cond (idx (fx- idx 1))
                                    ((fmt-flag? flags #\<) last)
                                    (else ordinary))))
                       (when (or (fx<? k 0) (fx>=? k nargs))
                         (fmt-missing-arg (fmt-spec-string flags idx width prec d sub)))
                       (let ((a (vector-ref argv k)))
                         (display (if sub
                                      (let ((s (fmt-datetime d sub a)))
                                        (fmt-pad (if (char=? d #\T) (string-upcase s) s)
                                                 flags width #f))
                                      (fmt-directive d a flags width prec))
                                  out))
                       (piece!)
                       ;; only an un-indexed directive advances the ordinary
                       ;; cursor, and every one of them remembers its argument
                       ;; for a following %<
                       (loop (cdr ps)
                             (if (or idx (fmt-flag? flags #\<)) ordinary (fx+ ordinary 1))
                             k)))))))))))
(def-var! "clojure.core" "format" jolt-format)
