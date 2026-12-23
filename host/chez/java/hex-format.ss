;; java.util.HexFormat: bytes to hex text and back, and single values to and
;; from hex digits.
;;
;; State #(upper? delimiter prefix suffix), immutable: every with* answers a new
;; instance (or this one when nothing changes), and HexFormat/of answers one
;; shared instance, as the JDK's static HEX_FORMAT. Messages are the JDK's.
;;
;; toHexDigits picks its overload by the argument's type, and jolt integers carry
;; no byte, short or int width: a number takes toHexDigits(long) and gives 16
;; digits, which is also what the JVM does for an unhinted Clojure integer. A char
;; takes toHexDigits(char). The two-argument (value, digits) form is the way to ask
;; for fewer digits (known-divergences.edn).

(define-jhost-tag-pred (hex-format? t) (string=? t "hex-format"))
(jch-register-supers! "java.util.HexFormat" '())

(define (hexf-make upper? delim prefix suffix)
  (make-jhost "hex-format" (vector upper? delim prefix suffix)))
(define hexf-default (hexf-make #f "" "" ""))
(define (hexf-upper? f) (vector-ref (jhost-state f) 0))
(define (hexf-delim f) (vector-ref (jhost-state f) 1))
(define (hexf-prefix f) (vector-ref (jhost-state f) 2))
(define (hexf-suffix f) (vector-ref (jhost-state f) 3))

(define (hexf-need-str x what)
  (cond ((string? x) x)
        ((jolt-nil? x) (throw-jvm 'NullPointerException what))
        (else (jolt-str-render-one x))))
;; a CharSequence argument, or a char[] for parseHex's array overload
(define (hexf-chars x)
  (cond ((string? x) x)
        ((jolt-nil? x)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"java.lang.CharSequence.length()\" because \"string\" is null"))
        ((and (jolt-array? x) (eq? (jolt-array-kind x) 'char)) (jolt-new-string x))
        (else (jolt-str-render-one x))))

;; Objects.checkFromToIndex
(define (hexf-check-from-to from to len)
  (unless (and (<= 0 from) (<= from to) (<= to len))
    (throw-jvm 'IndexOutOfBoundsException
               (string-append "Range [" (number->string from) ", " (number->string to)
                              ") out of bounds for length " (number->string len)))))

(define hexf-lower-digits "0123456789abcdef")
(define hexf-upper-digits "0123456789ABCDEF")
(define (hexf-digit-chars f) (if (hexf-upper? f) hexf-upper-digits hexf-lower-digits))

;; value as exactly n hex digits (the low 4n bits, so a negative value is its
;; two's complement)
(define (hexf-digits f v n)
  (let ((ds (hexf-digit-chars f)) (out (make-string n)))
    (do ((i (- n 1) (- i 1)) (v v (bitwise-arithmetic-shift-right v 4)))
        ((< i 0) out)
      (string-set! out i (string-ref ds (bitwise-and v 15))))))

(define (hexf-format-bytes f bv from to)
  (let ((delim (hexf-delim f)) (pre (hexf-prefix f)) (suf (hexf-suffix f)))
    (let-values (((port get) (open-string-output-port)))
      (do ((i from (+ i 1))) ((= i to))
        (when (> i from) (put-string port delim))
        (put-string port pre)
        (put-string port (hexf-digits f (bytevector-u8-ref bv i) 2))
        (put-string port suf))
      (get))))

(define (hexf-format f . args)
  ;; formatHex(byte[]) | formatHex(byte[], from, to) | the same with an
  ;; Appendable first, which is appended to and returned
  (let* ((out (and (pair? args) (not (jolt-nil? (car args)))
                   (not (and (jolt-array? (car args)) (eq? (jolt-array-kind (car args)) 'byte)))
                   (not (bytevector? (car args)))
                   (car args)))
         (args (if out (cdr args) args))
         (b (car args)))
    (when (jolt-nil? b)
      (throw-jvm 'NullPointerException "Cannot read the array length because \"bytes\" is null"))
    (let* ((bv (if (bytevector? b) b (na-bytearray->bv b)))
           (len (bytevector-length bv))
           (from (if (pair? (cdr args)) (jnum->exact (cadr args)) 0))
           (to (if (pair? (cdr args)) (jnum->exact (caddr args)) len)))
      (hexf-check-from-to from to len)
      (let ((s (hexf-format-bytes f bv from to)))
        (if out
            (begin (record-method-dispatch out "append" (list->cseq (list s))) out)
            s)))))

;; the value of hex digit c, or #f
(define (hexf-digit-value c)
  (cond ((and (fx>=? c 48) (fx<=? c 57)) (fx- c 48))
        ((and (fx>=? c 65) (fx<=? c 70)) (fx- c 55))
        ((and (fx>=? c 97) (fx<=? c 102)) (fx- c 87))
        (else #f)))
;; the NumberFormatException the JDK names a non-digit with: the char, as
;; (char) of the int, and the int
(define (hexf-not-digit c)
  (let* ((u (bitwise-and c #xFFFF))
         (ch (if (and (>= u #xD800) (<= u #xDFFF)) #\xFFFD (integer->char u))))
    (throw-jvm 'NumberFormatException
               (string-append "not a hexadecimal digit: \"" (string ch) "\" = " (number->string c)))))
(define (hexf-from-digit c)
  (or (and (fixnum? c) (hexf-digit-value c)) (hexf-not-digit c)))
(define (hexf-char-at s i) (char->integer (string-ref s i)))

(define (hexf-escape-nl s)
  (let-values (((port get) (open-string-output-port)))
    (string-for-each (lambda (c) (if (char=? c #\newline) (put-string port "\\n") (put-char port c))) s)
    (get)))
(define (hexf-check-literal s index lit)
  (let ((n (string-length lit)))
    (do ((i 0 (+ i 1))) ((= i n))
      (unless (char=? (string-ref s (+ index i)) (string-ref lit i))
        (throw-jvm 'IllegalArgumentException
                   (hexf-escape-nl
                     (string-append "found: \"" (substring s index (+ index n))
                                    "\", expected: \"" lit "\", index: " (number->string index)
                                    " ch: " (number->string (hexf-char-at s (+ index i))))))))))
(define (hexf-byte-at s i)
  (let ((hi (hexf-from-digit (hexf-char-at s i)))
        (lo (hexf-from-digit (hexf-char-at s (+ i 1)))))
    (+ (* hi 16) lo)))

(define (hexf-parse f x . range)
  (let* ((s (hexf-chars x))
         (from (if (pair? range) (jnum->exact (car range)) 0))
         (to (if (pair? range) (jnum->exact (cadr range)) (string-length s)))
         (n (begin (hexf-check-from-to from to (string-length s)) (- to from)))
         (delim (hexf-delim f)) (pre (hexf-prefix f)) (suf (hexf-suffix f)))
    (when (and (odd? n) (string=? delim "") (string=? pre "") (string=? suf ""))
      (throw-jvm 'IllegalArgumentException (string-append "string length not even: " (number->string n))))
    (if (= n 0)
        (na-bv->bytearray (make-bytevector 0))
        (let* ((value-chars (+ (string-length pre) 2 (string-length suf)))
               (stride (+ value-chars (string-length delim))))
          (unless (and (>= n value-chars) (= 0 (remainder (- n value-chars) stride)))
            (throw-jvm 'IllegalArgumentException
                       "extra or missing delimiters or values consisting of prefix, two hexadecimal digits, and suffix"))
          (let* ((count (+ 1 (quotient (- n value-chars) stride)))
                 (between (string-append suf delim pre))
                 (bv (make-bytevector count)))
            (hexf-check-literal s from pre)
            (let loop ((i 0) (off (+ from (string-length pre))))
              (bytevector-u8-set! bv i (hexf-byte-at s off))
              (if (= i (- count 1))
                  (hexf-check-literal s (+ off 2) suf)
                  (begin (hexf-check-literal s (+ off 2) between)
                         (loop (+ i 1) (+ off 2 (string-length between))))))
            (na-bv->bytearray bv))))))

;; fromHexDigits / fromHexDigitsToLong: at most max digits, wrapped to the
;; result's width
(define (hexf-from-digits x range max-digits wrap)
  (let* ((s (hexf-need-str x "string"))
         (from (if (pair? range) (jnum->exact (car range)) 0))
         (to (if (pair? range) (jnum->exact (cadr range)) (string-length s))))
    (hexf-check-from-to from to (string-length s))
    (when (> (- to from) max-digits)
      (throw-jvm 'IllegalArgumentException
                 (string-append "string length greater than " (number->string max-digits)
                                ": " (number->string (- to from)))))
    (let loop ((i from) (v 0))
      (if (= i to)
          (wrap v)
          (loop (+ i 1) (+ (* v 16) (hexf-from-digit (hexf-char-at s i))))))))
(define (hexf-s32 v) (if (>= v #x80000000) (- v #x100000000) v))
(define (hexf-s64 v) (if (>= v #x8000000000000000) (- v #x10000000000000000) v))
;; isHexDigit / fromHexDigit take an int; a char is accepted as its code point
(define (hexf-int-arg c) (if (char? c) (char->integer c) (jnum->exact c)))

(define (hexf-to-digits f v . digits)
  (cond
    ;; toHexDigits(Appendable, byte): the byte's two digits appended, and the
    ;; Appendable returned. Anything that is not a number or char is the
    ;; Appendable; the value form's first argument always is one.
    ((and (pair? digits) (not (number? v)) (not (char? v)) (not (jfloat? v)))
     (when (jolt-nil? v) (throw-jvm 'NullPointerException jolt-nil))
     (record-method-dispatch v "append"
       (list->cseq (list (hexf-digits f (jnum->exact (car digits)) 2))))
     v)
    ((pair? digits)
     (let ((n (jnum->exact (car digits))))
       (unless (and (<= 0 n) (<= n 16))
         (throw-jvm 'IllegalArgumentException (string-append "number of digits: " (number->string n))))
       (hexf-digits f (jnum->exact v) n)))
    ((char? v) (hexf-digits f (char->integer v) 4))
    (else (hexf-digits f (jnum->exact v) 16))))

(define (hexf-equal? a b)
  (and (hex-format? a) (hex-format? b)
       (eq? (hexf-upper? a) (hexf-upper? b))
       (string=? (hexf-delim a) (hexf-delim b))
       (string=? (hexf-prefix a) (hexf-prefix b))
       (string=? (hexf-suffix a) (hexf-suffix b))))
;; 31 * Objects.hash(delimiter, prefix, suffix) + Boolean.hashCode(ucase)
(define (hexf-hash f)
  (hexf-s32 (bitwise-and #xFFFFFFFF
              (fold-left (lambda (h x) (+ (* 31 h) x)) 1
                         (list (java-string-hashcode (hexf-delim f))
                               (java-string-hashcode (hexf-prefix f))
                               (java-string-hashcode (hexf-suffix f))
                               (if (hexf-upper? f) 1231 1237))))))
(define (hexf-to-string f)
  (string-append "uppercase: " (if (hexf-upper? f) "true" "false")
                 ", delimiter: \"" (hexf-delim f)
                 "\", prefix: \"" (hexf-prefix f)
                 "\", suffix: \"" (hexf-suffix f) "\""))

(let ((statics
        (list (cons "of" (lambda () hexf-default))
              (cons "ofDelimiter"
                    (lambda (d) (hexf-make #f (hexf-need-str d "delimiter") "" "")))
              (cons "isHexDigit"
                    (lambda (c) (let ((c (hexf-int-arg c))) (and (fixnum? c) (hexf-digit-value c) #t))))
              (cons "fromHexDigit" (lambda (c) (hexf-from-digit (hexf-int-arg c))))
              (cons "fromHexDigits"
                    (lambda (s . range) (hexf-from-digits s range 8 hexf-s32)))
              (cons "fromHexDigitsToLong"
                    (lambda (s . range) (hexf-from-digits s range 16 hexf-s64))))))
  (register-class-statics! "HexFormat" statics)
  (register-class-statics! "java.util.HexFormat" statics))

(register-host-methods! "hex-format"
  (list (cons "withDelimiter"
              (lambda (f d) (hexf-make (hexf-upper? f) (hexf-need-str d "delimiter") (hexf-prefix f) (hexf-suffix f))))
        (cons "withPrefix"
              (lambda (f p) (hexf-make (hexf-upper? f) (hexf-delim f) (hexf-need-str p "prefix") (hexf-suffix f))))
        (cons "withSuffix"
              (lambda (f s) (hexf-make (hexf-upper? f) (hexf-delim f) (hexf-prefix f) (hexf-need-str s "suffix"))))
        (cons "withUpperCase"
              (lambda (f) (if (hexf-upper? f) f (hexf-make #t (hexf-delim f) (hexf-prefix f) (hexf-suffix f)))))
        (cons "withLowerCase"
              (lambda (f) (if (hexf-upper? f) (hexf-make #f (hexf-delim f) (hexf-prefix f) (hexf-suffix f)) f)))
        (cons "delimiter" hexf-delim)
        (cons "prefix" hexf-prefix)
        (cons "suffix" hexf-suffix)
        (cons "isUpperCase" hexf-upper?)
        (cons "formatHex" hexf-format)
        (cons "parseHex" hexf-parse)
        (cons "toHexDigits" hexf-to-digits)
        (cons "toString" hexf-to-string)
        (cons "equals" hexf-equal?)
        (cons "hashCode" hexf-hash)))
(register-eq-arm! (lambda (a b) (and (hex-format? a) (hex-format? b))) hexf-equal?)
(register-hash-arm! hex-format? hexf-hash)
(register-str-render! hex-format? hexf-to-string)
