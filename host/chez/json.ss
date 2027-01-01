;; json.ss — native recursive-descent JSON parser and direct-buffer JSON
;; generator for cheshire.core, clojure.data.json, and jsonista.core.
;;
;; Portable across Chez and Gambit via the sa-* adapter seams. No new record
;; types are introduced (internal buffers are plain vectors local to each call),
;; so state-image coverage is unaffected.

;; Maximum decimal digit count guaranteed to fit in a positive fixnum:
;; 17 digits (< 10^17 < 2^60) on 61-bit fixnums, 8 digits (< 10^8 < 2^29) on 30-bit.
(define json-max-fx-digits (if (fx>=? (fixnum-width) 61) 17 8))

(define json-hex-upper "0123456789ABCDEF")
(define json-hex-lower "0123456789abcdef")

(define (json-hex-val c)
  (cond ((and (sa-ufx>=? c 48) (sa-ufx<? c 58)) (sa-ufx- c 48))
        ((and (sa-ufx>=? c 65) (sa-ufx<? c 71)) (sa-ufx- c 55))
        ((and (sa-ufx>=? c 97) (sa-ufx<? c 103)) (sa-ufx- c 87))
        (else -1)))

;; Convert a JSON object key string to an interned keyword using the exact same
;; first-slash splitting rule as clojure.core/keyword (converters.ss).
(define (json-str->keyword str)
  (let ((si (keyword-split-index str)))
    (if si
        (keyword (substring str 0 si) (substring str (fx+ si 1) (string-length str)))
        (keyword #f str))))

;; Compare s[start .. start+n) against string target of length n.
(define (json-slice=? s start target n)
  (let loop ((j 0))
    (cond ((sa-ufx>=? j n) #t)
          ((char=? (sa-ustring-ref s (sa-ufx+ start j)) (sa-ustring-ref target j))
           (loop (sa-ufx+ j 1)))
          (else #f))))

(define (json-eof-error msg)
  (jolt-throw (jolt-host-throwable "java.io.EOFException" msg)))

(define (json-parse-error msg)
  (jolt-throw (jolt-host-throwable "java.lang.Exception" msg)))

;; The errors clojure.data.json's reader raises past its own "JSON error"
;; messages, kept so a malformed input throws what it throws on the JVM: a
;; `case` with no default clause (an unknown escape, a bad character after an
;; exponent's e) and Integer/parseInt on a \u escape's four characters.
(define (json-no-matching-clause code)
  (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                   (string-append "No matching clause: " (number->string code)))))

(define (json-bad-hex4 s i)
  (jolt-throw (jolt-host-throwable "java.lang.NumberFormatException"
                                   (string-append "For input string: \"" (substring s i (fx+ i 4))
                                                  "\" under radix 16"))))

(define (json-non-string-key c)
  (json-parse-error (string-append "JSON error (non-string key in object), found `"
                                   (string c) "`, expected `\"`")))

;; ============================================================================
;; Native Recursive-Descent JSON Parser
;; ============================================================================
;; (jolt-json-parse-string s key-fn eof-error? eof-value force-hash? reject-ctrl? signed-hex? [value-fn])
;;   s          : Scheme string containing JSON text
;;   key-fn     : #f/nil -> string keys; #t or jolt-keyword -> keyword keys;
;;                else arbitrary Clojure IFn applied to each key string
;;   eof-error? : truthy -> throw EOFException on empty/whitespace-only input;
;;                falsey -> return eof-value
;;   eof-value  : value returned on empty/whitespace-only input when !eof-error?
;;   force-hash?: truthy -> always build PersistentHashMap (jsonista order);
;;                falsey -> array-map for <= 8 entries, HAMT for > 8
;;   reject-ctrl?: truthy -> a raw character below U+0020 inside a string or key
;;                is an error, as Jackson's default is (jsonista);
;;                falsey -> it is kept, as data.json and cheshire keep it
;;   signed-hex?: truthy -> a \u escape's four characters are read as
;;                Integer/parseInt reads them, so a leading + or - is taken
;;                (\u+041 is A, \u-041 is out of range for a char), as
;;                data.json reads them; falsey -> only four hex digits, as
;;                Jackson (cheshire, jsonista) has it
;;   value-fn   : optional data.json IFn applied to each transformed key and
;;                parsed value; absent, #f or nil -> no callback
;; Malformed input throws what clojure.data.json's reader throws, class and
;; message, for all three libraries.
(define (jolt-json-parse-string s key-fn eof-error? eof-value force-hash? reject-ctrl? signed-hex? . hooks)
  (let* ((len (string-length s))
         (pos 0)
         (value-fn (and (pair? hooks) (jolt-truthy? (car hooks)) (car hooks)))
         (reject-ctrl (jolt-truthy? reject-ctrl?))
         (signed-hex (jolt-truthy? signed-hex?))
         (key-mode (cond ((or (eq? key-fn #f) (jolt-nil? key-fn)) 'string)
                         ((or (eq? key-fn #t) (eq? key-fn jolt-keyword)) 'keyword)
                         (else 'fn)))
         (force-hash (jolt-truthy? force-hash?))
         ;; 128-slot direct-mapped per-parse key cache: avoids substring +
         ;; keyword interning on repeated object keys in homogeneous JSON arrays.
         (cache-strs (if (eq? key-mode 'fn) #f (make-vector 128 #f)))
         (cache-vals (if (eq? key-mode 'fn) #f (make-vector 128 #f)))
         ;; Reusable 16-slot array-map scratch buffers by object nesting depth.
         (kv-stack (if force-hash #f (make-vector 8 #f)))
         (obj-depth 0))

    (define (skip-ws!)
      (let loop ((i pos))
        (if (sa-ufx<? i len)
            (let ((c (char->integer (sa-ustring-ref s i))))
              (if (and (sa-ufx<? c 33)
                       (or (sa-ufx=? c 32) (sa-ufx=? c 10) (sa-ufx=? c 13) (sa-ufx=? c 9)))
                  (loop (sa-ufx+ i 1))
                  (set! pos i)))
            (set! pos i))))

    (define (peek-hex4 i)
      (if (fx<=? (fx+ i 4) len)
          (let ((h0 (json-hex-val (char->integer (sa-ustring-ref s i))))
                (h1 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 1)))))
                (h2 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 2)))))
                (h3 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 3))))))
            (if (or (fx<? h0 0) (fx<? h1 0) (fx<? h2 0) (fx<? h3 0))
                #f
                (sa-ufxior (sa-ufxsll h0 12)
                           (sa-ufxior (sa-ufxsll h1 8)
                                      (sa-ufxior (sa-ufxsll h2 4) h3)))))
          #f))

    ;; The four characters at i are not four hex digits. With signed-hex, a
    ;; sign and three hex digits is what Integer/parseInt makes of them.
    (define (parse-signed-hex4 i)
      (let ((c0 (sa-ustring-ref s i))
            (h1 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 1)))))
            (h2 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 2)))))
            (h3 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 3))))))
        (if (and signed-hex
                 (or (char=? c0 #\+) (char=? c0 #\-))
                 (fx>=? h1 0) (fx>=? h2 0) (fx>=? h3 0))
            (let ((v (sa-ufxior (sa-ufxsll h1 8) (sa-ufxior (sa-ufxsll h2 4) h3))))
              (if (and (char=? c0 #\-) (fx>? v 0))
                  (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                                   (string-append "Value out of range for char: -"
                                                                  (number->string v))))
                  v))
            (json-bad-hex4 s i))))

    (define (parse-hex4 i)
      (when (fx>? (fx+ i 4) len)
        (json-eof-error "JSON error (end-of-file inside Unicode character escape)"))
      (let ((h0 (json-hex-val (char->integer (sa-ustring-ref s i))))
            (h1 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 1)))))
            (h2 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 2)))))
            (h3 (json-hex-val (char->integer (sa-ustring-ref s (sa-ufx+ i 3))))))
        (if (or (fx<? h0 0) (fx<? h1 0) (fx<? h2 0) (fx<? h3 0))
            (parse-signed-hex4 i)
            (sa-ufxior (sa-ufxsll h0 12)
                       (sa-ufxior (sa-ufxsll h1 8)
                                  (sa-ufxior (sa-ufxsll h2 4) h3))))))

    ;; Decode a string that contains at least one backslash escape.
    ;; start is the index right after opening quote; first-esc is the index of first '\'.
    (define (parse-string-escaped start first-esc)
      (let* ((prefix-len (sa-ufx- first-esc start))
             (cap (fxmax 32 (fx+ prefix-len 16)))
             (buf (make-string cap))
             (out-pos prefix-len))
        (when (fx>? prefix-len 0)
          (sa-string-copy-range! buf 0 s start first-esc))
        (letrec
            ((ensure!
              (lambda (extra)
                (let ((need (fx+ out-pos extra)))
                  (when (fx>? need cap)
                    (let* ((new-cap (fxmax (fx+ cap cap) need))
                           (new-buf (make-string new-cap)))
                      (sa-string-copy-range! new-buf 0 buf 0 out-pos)
                      (set! buf new-buf)
                      (set! cap new-cap))))))
             (put-ch!
              (lambda (ch)
                (ensure! 1)
                (sa-ustring-set! buf out-pos ch)
                (set! out-pos (sa-ufx+ out-pos 1)))))
          (let loop ((i first-esc))
            ;; s[i] is '\'
            (let ((next-i (sa-ufx+ i 1)))
              (when (sa-ufx>=? next-i len)
                (json-eof-error "JSON error (end-of-file inside escaped char)"))
              (let ((ec (char->integer (sa-ustring-ref s next-i)))
                    (after (sa-ufx+ next-i 1)))
                (let ((after2
                       (cond
                         ((sa-ufx=? ec 34) (put-ch! #\") after)
                         ((sa-ufx=? ec 92) (put-ch! #\\) after)
                         ((sa-ufx=? ec 47) (put-ch! #\/) after)
                         ((sa-ufx=? ec 98) (put-ch! (integer->char 8)) after)
                         ((sa-ufx=? ec 102) (put-ch! (integer->char 12)) after)
                         ((sa-ufx=? ec 110) (put-ch! (integer->char 10)) after)
                         ((sa-ufx=? ec 114) (put-ch! (integer->char 13)) after)
                         ((sa-ufx=? ec 116) (put-ch! (integer->char 9)) after)
                         ((sa-ufx=? ec 117)
                          (let ((u (parse-hex4 after))
                                (after-u (fx+ after 4)))
                            (cond
                              ((and (fx>=? u #xD800) (fx<=? u #xDBFF))
                               ;; High surrogate: pair with immediately following \uDC00..\uDFFF
                               (if (and (fx<=? (fx+ after-u 6) len)
                                        (char=? (sa-ustring-ref s after-u) #\\)
                                        (char=? (sa-ustring-ref s (sa-ufx+ after-u 1)) #\u))
                                   (let ((lo (peek-hex4 (fx+ after-u 2))))
                                     (if (and lo (fx>=? lo #xDC00) (fx<=? lo #xDFFF))
                                         (begin
                                           (put-ch! (surrogates->char u lo))
                                           (fx+ after-u 6))
                                         (begin
                                           (put-ch! jolt-replacement-char)
                                           after-u)))
                                   (begin
                                     (put-ch! jolt-replacement-char)
                                     after-u)))
                              ((and (fx>=? u #xDC00) (fx<=? u #xDFFF))
                               ;; Unpaired low surrogate
                               (put-ch! jolt-replacement-char)
                               after-u)
                              (else
                               (put-ch! (integer->char u))
                               after-u))))
                         (else
                          (json-no-matching-clause ec)))))
                  ;; Scan unescaped run after the escape sequence
                  (let scan ((j after2))
                    (if (sa-ufx<? j len)
                        (let ((c (char->integer (sa-ustring-ref s j))))
                          (cond
                            ((sa-ufx=? c 34)
                             (let ((run (sa-ufx- j after2)))
                               (when (fx>? run 0)
                                 (ensure! run)
                                 (sa-string-copy-range! buf out-pos s after2 j)
                                 (set! out-pos (sa-ufx+ out-pos run))))
                             (set! pos (sa-ufx+ j 1))
                             (substring buf 0 out-pos))
                            ((sa-ufx=? c 92)
                             (let ((run (sa-ufx- j after2)))
                               (when (fx>? run 0)
                                 (ensure! run)
                                 (sa-string-copy-range! buf out-pos s after2 j)
                                 (set! out-pos (sa-ufx+ out-pos run))))
                             (loop j))
                            ((and (sa-ufx<? c 32) reject-ctrl)
                             (json-parse-error "JSON error (unescaped control character in string)"))
                            (else (scan (sa-ufx+ j 1)))))
                        (json-eof-error "JSON error (end-of-file inside string)"))))))))))

    ;; Parse a string value; pos sits immediately after the opening quote.
    (define (parse-string)
      (let ((start pos))
        (let loop ((i start))
          (if (sa-ufx<? i len)
              (let ((c (char->integer (sa-ustring-ref s i))))
                (cond
                  ((sa-ufx=? c 34)
                   (set! pos (sa-ufx+ i 1))
                   (substring s start i))
                  ((sa-ufx=? c 92)
                   (parse-string-escaped start i))
                  ((and (sa-ufx<? c 32) reject-ctrl)
                   (json-parse-error "JSON error (unescaped control character in string)"))
                  (else (loop (sa-ufx+ i 1)))))
              (json-eof-error "JSON error (end-of-file inside string)")))))

    ;; Parse an object key; pos sits immediately after the opening quote.
    (define (parse-key)
      (if (eq? key-mode 'fn)
          (parse-string)
          (let ((start pos))
            (let loop ((i start) (h 0))
              (if (sa-ufx<? i len)
                  (let ((c (char->integer (sa-ustring-ref s i))))
                    (cond
                      ((sa-ufx=? c 34)
                       (set! pos (sa-ufx+ i 1))
                       (let* ((klen (sa-ufx- i start))
                              (slot (sa-ufxand h 127))
                              (cached (sa-uvector-ref cache-strs slot)))
                         (if (and cached
                                  (sa-ufx=? (string-length cached) klen)
                                  (json-slice=? s start cached klen))
                             (sa-uvector-ref cache-vals slot)
                             (let* ((str (substring s start i))
                                    (val (if (eq? key-mode 'keyword)
                                             (json-str->keyword str)
                                             str)))
                               (sa-uvector-set! cache-strs slot str)
                               (sa-uvector-set! cache-vals slot val)
                               val))))
                      ((sa-ufx=? c 92)
                       (let ((str (parse-string-escaped start i)))
                         (if (eq? key-mode 'keyword)
                             (json-str->keyword str)
                             str)))
                      ((and (sa-ufx<? c 32) reject-ctrl)
                       (json-parse-error "JSON error (unescaped control character in string)"))
                      (else
                       (loop (sa-ufx+ i 1)
                             (sa-ufxand (sa-ufx+ (sa-ufx* h 31) c) #xFFFFF)))))
                  (json-eof-error "JSON error (end-of-file inside string)"))))))

    ;; Parse a JSON number starting at pos.
    (define (parse-number)
      (let* ((start pos)
             (i start)
             (neg? (and (sa-ufx<? i len)
                        (char=? (sa-ustring-ref s i) #\-))))
        (when neg? (set! i (sa-ufx+ i 1)))
        (when (sa-ufx>=? i len)
          (json-parse-error "JSON error (invalid number literal)"))
        (let* ((c0 (char->integer (sa-ustring-ref s i)))
               (acc 0)
               (overflow? #f)
               (decimal? #f))
          (cond
            ((sa-ufx=? c0 48)
             ;; Leading zero: must not be followed by another digit
             (set! i (sa-ufx+ i 1))
             (when (and (sa-ufx<? i len)
                        (let ((c1 (char->integer (sa-ustring-ref s i))))
                          (and (sa-ufx>=? c1 48) (sa-ufx<? c1 58))))
               (json-parse-error "JSON error (invalid number literal)")))
            ((and (sa-ufx>=? c0 49) (sa-ufx<? c0 58))
             (set! acc (sa-ufx- c0 48))
             (set! i (sa-ufx+ i 1))
             (let loop ((j i) (a acc) (digits 1) (ov #f))
               (if (sa-ufx<? j len)
                   (let ((c (char->integer (sa-ustring-ref s j))))
                     (if (and (sa-ufx>=? c 48) (sa-ufx<? c 58))
                         (if (and (not ov) (sa-ufx<? digits json-max-fx-digits))
                             (loop (sa-ufx+ j 1)
                                   (sa-ufx+ (sa-ufx* a 10) (sa-ufx- c 48))
                                   (sa-ufx+ digits 1)
                                   #f)
                             (loop (sa-ufx+ j 1) a digits #t))
                         (begin (set! i j) (set! acc a) (set! overflow? ov))))
                   (begin (set! i j) (set! acc a) (set! overflow? ov)))))
            (else
             (json-parse-error "JSON error (invalid number literal)")))
          ;; Optional fractional part: '.' followed by 1+ digits
          (when (and (sa-ufx<? i len) (char=? (sa-ustring-ref s i) #\.))
            (set! decimal? #t)
            (set! i (sa-ufx+ i 1))
            (when (or (sa-ufx>=? i len)
                      (let ((c (char->integer (sa-ustring-ref s i))))
                        (or (sa-ufx<? c 48) (sa-ufx>=? c 58))))
              (json-parse-error "JSON error (invalid number literal)"))
            (let loop ((j (sa-ufx+ i 1)))
              (if (and (sa-ufx<? j len)
                       (let ((c (char->integer (sa-ustring-ref s j))))
                         (and (sa-ufx>=? c 48) (sa-ufx<? c 58))))
                  (loop (sa-ufx+ j 1))
                  (set! i j))))
          ;; Optional exponent part: ('e'|'E') ['+'|'-'] 1+ digits
          (when (and (sa-ufx<? i len)
                     (let ((c (char->integer (sa-ustring-ref s i))))
                       (or (sa-ufx=? c 101) (sa-ufx=? c 69))))
            (set! decimal? #t)
            (set! i (sa-ufx+ i 1))
            ;; data.json's exponent state has no default clause: anything but
            ;; a sign or a digit after the e, end of input included (-1), is
            ;; its IllegalArgumentException. After a sign, it is a bad number.
            (let ((c (if (sa-ufx<? i len) (char->integer (sa-ustring-ref s i)) -1)))
              (cond ((or (fx=? c 43) (fx=? c 45))
                     (set! i (sa-ufx+ i 1))
                     (when (or (sa-ufx>=? i len)
                               (let ((c (char->integer (sa-ustring-ref s i))))
                                 (or (sa-ufx<? c 48) (sa-ufx>=? c 58))))
                       (json-parse-error "JSON error (invalid number literal)")))
                    ((and (fx>=? c 48) (fx<? c 58)))
                    (else (json-no-matching-clause c))))
            (let loop ((j (sa-ufx+ i 1)))
              (if (and (sa-ufx<? j len)
                       (let ((c (char->integer (sa-ustring-ref s j))))
                         (and (sa-ufx>=? c 48) (sa-ufx<? c 58))))
                  (loop (sa-ufx+ j 1))
                  (set! i j))))
          ;; Terminating delimiter check (matches clojure.data.json)
          (when (sa-ufx<? i len)
            (let ((c (char->integer (sa-ustring-ref s i))))
              (unless (or (sa-ufx=? c 44) (sa-ufx=? c 93) (sa-ufx=? c 125)
                          (sa-ufx=? c 32) (sa-ufx=? c 10) (sa-ufx=? c 13) (sa-ufx=? c 9))
                (json-parse-error "JSON error (invalid number literal)"))))
          (set! pos i)
          (cond
            (decimal?
             (let ((v (string->number (substring s start i))))
               (unless v (json-parse-error "JSON error (invalid number literal)"))
               (if (flonum? v) v (exact->inexact v))))
            (overflow?
             (or (string->number (substring s start i))
                 (json-parse-error "JSON error (invalid number literal)")))
            (else
             (if neg? (sa-ufx- 0 acc) acc))))))

    ;; Parse a JSON array; pos sits immediately after '['.
    ;; Builds 32-element pvec leaves directly with zero intermediate copying.
    (define (parse-array)
      (skip-ws!)
      (when (sa-ufx>=? pos len)
        (json-eof-error "JSON error (EOF in array)"))
      (let ((c (char->integer (sa-ustring-ref s pos))))
        (cond
          ((sa-ufx=? c 93)
           (set! pos (sa-ufx+ pos 1))
           empty-pvec)
          ((sa-ufx=? c 44)
           (json-parse-error "JSON error (invalid array)"))
          (else
           (let ((leaf (make-vector 8))
                 (leaf-cap 8)
                 (leaf-len 0)
                 (leaves #f)
                 (nleaves 0)
                 (leaves-cap 0))
             (let loop ()
               (let ((v (parse-value)))
                 (when (sa-ufx=? leaf-len leaf-cap)
                   (if (sa-ufx<? leaf-cap 32)
                       (let ((nl (make-vector 32)))
                         (sa-vector-copy-range! nl 0 leaf 0 leaf-len)
                         (set! leaf nl)
                         (set! leaf-cap 32))
                       (begin
                         (if (not leaves)
                             (begin
                               (set! leaves (make-vector 8))
                               (set! leaves-cap 8))
                             (when (sa-ufx=? nleaves leaves-cap)
                               (let* ((nc (sa-ufx+ leaves-cap leaves-cap))
                                      (nl (make-vector nc)))
                                 (sa-vector-copy-range! nl 0 leaves 0 nleaves)
                                 (set! leaves nl)
                                 (set! leaves-cap nc))))
                         (sa-uvector-set! leaves nleaves leaf)
                         (set! nleaves (sa-ufx+ nleaves 1))
                         (set! leaf (make-vector 32))
                         (set! leaf-len 0))))
                 (sa-uvector-set! leaf leaf-len v)
                 (set! leaf-len (sa-ufx+ leaf-len 1))
                 (skip-ws!)
                 (when (sa-ufx>=? pos len)
                   (json-eof-error "JSON error (EOF in array)"))
                 (let ((sep (char->integer (sa-ustring-ref s pos))))
                   (cond
                     ;; A value must follow: parse-value raises data.json's
                     ;; errors for `[1,]` (unexpected character) and `[1,`.
                     ((sa-ufx=? sep 44)
                      (set! pos (sa-ufx+ pos 1))
                      (loop))
                     ((sa-ufx=? sep 93)
                      (set! pos (sa-ufx+ pos 1))
                      (if (sa-ufx=? nleaves 0)
                          (let ((tail (if (sa-ufx=? leaf-len leaf-cap)
                                          leaf
                                          (sa-subvector leaf 0 leaf-len))))
                            (mk-pvec leaf-len pv-bits pv-empty-node tail #f))
                          (let* ((total (sa-ufx+ (sa-ufxsll nleaves 5) leaf-len))
                                 (tail (if (sa-ufx=? leaf-len 32)
                                           leaf
                                           (sa-subvector leaf 0 leaf-len)))
                                 (nodes (if (sa-ufx=? nleaves leaves-cap)
                                            leaves
                                            (sa-subvector leaves 0 nleaves))))
                            (let build ((nodes nodes) (shift pv-bits))
                              (let ((m (vector-length nodes)))
                                (if (fx<=? m 32)
                                    (mk-pvec total shift nodes tail #f)
                                    (let* ((k (fxsra (fx+ m 31) 5))
                                           (parents (make-vector k)))
                                      (do ((j 0 (fx+ j 1))) ((fx=? j k))
                                        (sa-uvector-set! parents j
                                          (sa-subvector nodes (fxsll j 5)
                                                        (fxmin m (fxsll (fx+ j 1) 5)))))
                                      (build parents (fx+ shift 5)))))))))
                     (else
                      (json-parse-error "JSON error (invalid array)")))))))))))

    (define (consume-object-colon!)
      (skip-ws!)
      (when (or (sa-ufx>=? pos len)
                (not (sa-ufx=? (char->integer (sa-ustring-ref s pos)) 58)))
        (json-parse-error "JSON error (missing `:` in object)"))
      (set! pos (sa-ufx+ pos 1)))

    ;; A key-fn or value-fn is user code, which can capture a continuation, and
    ;; the parse cannot be resumed: POS has moved on past what the callback was
    ;; handed, or the parse has returned. No callback moves POS, so one that
    ;; comes back with POS elsewhere was resumed after the parse went on, and it
    ;; is refused here rather than parsed on from the wrong place. A fiber or go
    ;; block resumes its continuation once, in place, and never meets this.
    (define (json-callback-resumed)
      (throw-jvm (quote IllegalStateException)
                 "JSON error (a key-fn or value-fn returned again after the read went on: a continuation captured in one cannot be resumed)"))
    (define (call-key-fn raw)
      (let* ((p pos) (r (jolt-invoke1 key-fn raw)))
        (unless (fx=? p pos) (json-callback-resumed))
        r))
    (define (call-value-fn k v)
      (let* ((p pos) (r (jolt-invoke2 value-fn k v)))
        (unless (fx=? p pos) (json-callback-resumed))
        r))

    ;; Read an object key and the colon after it; pos sits just after the
    ;; key's opening quote. A key-fn runs only once the colon is seen: data.json
    ;; checks it inside read-key, and Jackson before it yields the field name,
    ;; so on {"a" 1} the reader's error wins over whatever the callback throws.
    (define (parse-key-colon)
      (let ((raw (parse-key)))
        (consume-object-colon!)
        (if (eq? key-mode 'fn) (call-key-fn raw) raw)))

    ;; Parse a data.json object with callbacks, in input order. A key callback
    ;; runs after the colon, before descending into its value. A value callback
    ;; sees any transformations made by the callbacks inside that value.
    (define (parse-object-with-value-fn)
      (let ((result (jolt-transient-new (if force-hash empty-pmap-hash empty-pmap))))
        (let loop ()
          (skip-ws!)
          (when (sa-ufx>=? pos len)
            (json-eof-error "JSON error (EOF in object)"))
          (let ((c (char->integer (sa-ustring-ref s pos))))
            (cond
              ((sa-ufx=? c 34)
               (set! pos (sa-ufx+ pos 1))
               ;; Callbacks that receive string keys see a fresh string per entry.
               (let ((k (if (eq? key-mode 'string)
                            (let ((raw (parse-string))) (consume-object-colon!) raw)
                            (parse-key-colon))))
                 (let* ((v (parse-value))
                        (out (call-value-fn k v)))
                   (unless (jolt=2 value-fn out)
                     (tmap-put! result k out))))
               (skip-ws!)
               (when (sa-ufx>=? pos len)
                 (json-eof-error "JSON error (EOF in object)"))
               (let ((sep (char->integer (sa-ustring-ref s pos))))
                 (cond
                   ((sa-ufx=? sep 44)
                    (set! pos (sa-ufx+ pos 1))
                    (loop))
                   ((sa-ufx=? sep 125)
                    (set! pos (sa-ufx+ pos 1))
                    (jolt-persistent! result))
                   (else (json-parse-error "JSON error (missing entry in object)")))))
              ((sa-ufx=? c 125)
               ;; data.json accepts a trailing comma if all entries were omitted.
               (unless (sa-ufx=? (jolt-transient-n result) 0)
                 (json-parse-error "JSON error empty entry in object is not allowed"))
               (set! pos (sa-ufx+ pos 1))
               (jolt-persistent! result))
              (else (json-non-string-key (sa-ustring-ref s pos))))))))

    ;; Parse a key-value entry in hash-mode (already positioned at key quote).
    (define (parse-object-hash-loop root cnt)
      (let loop ((cnt cnt))
        (skip-ws!)
        (when (sa-ufx>=? pos len)
          (json-eof-error "JSON error (EOF in object)"))
        (let ((sep (char->integer (sa-ustring-ref s pos))))
          (cond
            ((sa-ufx=? sep 44)
             (set! pos (sa-ufx+ pos 1))
             (skip-ws!)
             (when (sa-ufx>=? pos len)
               (json-eof-error "JSON error (EOF in object)"))
             (let ((kc (char->integer (sa-ustring-ref s pos))))
               (cond
                 ((sa-ufx=? kc 34)
                  (set! pos (sa-ufx+ pos 1))
                  (let ((k (parse-key-colon)))
                    (let* ((v (parse-value))
                           (added (enode-assoc! root 0 (key-hash k) k v)))
                      (loop (if added (sa-ufx+ cnt 1) cnt)))))
                 ((sa-ufx=? kc 125)
                  (json-parse-error "JSON error empty entry in object is not allowed"))
                 (else
                  (json-non-string-key (sa-ustring-ref s pos))))))
            ((sa-ufx=? sep 125)
             (set! pos (sa-ufx+ pos 1))
             (make-pmap (enode-freeze root) cnt))
            (else
             (json-parse-error "JSON error (missing entry in object)"))))))

    ;; Find key k in scratch array kv[0..used) or return -1.
    (define (kv-find kv used k)
      (cond
        ((eq? key-mode 'keyword)
         (let lp ((j 0))
           (cond ((sa-ufx>=? j used) -1)
                 ((eq? (sa-uvector-ref kv j) k) j)
                 (else (lp (sa-ufx+ j 2))))))
        ((eq? key-mode 'string)
         (let lp ((j 0))
           (cond ((sa-ufx>=? j used) -1)
                 ((let ((x (sa-uvector-ref kv j)))
                    (or (eq? x k) (string=? x k)))
                  j)
                 (else (lp (sa-ufx+ j 2))))))
        (else (amap-index kv used k))))

    ;; Parse a JSON object; pos sits immediately after '{'.
    (define (parse-object)
      (skip-ws!)
      (when (sa-ufx>=? pos len)
        (json-eof-error "JSON error (EOF in object)"))
      (let ((c (char->integer (sa-ustring-ref s pos))))
        (cond
          ((sa-ufx=? c 125)
           (set! pos (sa-ufx+ pos 1))
           (if force-hash empty-pmap-hash empty-pmap))
          ((not (sa-ufx=? c 34))
           (json-non-string-key (sa-ustring-ref s pos)))
          (force-hash
           (set! pos (sa-ufx+ pos 1))
           (let ((k (parse-key-colon)))
             (let ((v (parse-value))
                   (root (enode-empty)))
               (enode-assoc! root 0 (key-hash k) k v)
               (parse-object-hash-loop root 1))))
          (else
           ;; Fast array-map mode (<= 8 entries), reusing per-depth 16-slot scratch vector.
           (let* ((d obj-depth)
                  (kv (if (sa-ufx<? d 8)
                          (or (sa-uvector-ref kv-stack d)
                              (let ((v (make-vector 16 #f)))
                                (sa-uvector-set! kv-stack d v)
                                v))
                          (make-vector 16 #f))))
             (set! obj-depth (sa-ufx+ d 1))
             (let loop ((used 0))
               (set! pos (sa-ufx+ pos 1)) ;; consume '"'
               (let ((k (parse-key-colon)))
                 (let* ((v (parse-value))
                        (idx (if (sa-ufx=? used 0) -1 (kv-find kv used k))))
                   (if (and (fx<? idx 0) (sa-ufx=? used 16))
                       ;; 9th distinct key: promote to HAMT
                       (let ((root (enode-empty)))
                         (do ((j 0 (sa-ufx+ j 2))) ((sa-ufx>=? j 16))
                           (let ((ek (sa-uvector-ref kv j)))
                             (enode-assoc! root 0 (key-hash ek) ek (sa-uvector-ref kv (sa-ufx+ j 1)))))
                         (enode-assoc! root 0 (key-hash k) k v)
                         (set! obj-depth d)
                         (parse-object-hash-loop root 9))
                       (let ((next-used
                              (if (fx>=? idx 0)
                                  (begin
                                    (sa-uvector-set! kv (sa-ufx+ idx 1) v)
                                    used)
                                  (begin
                                    (sa-uvector-set! kv used k)
                                    (sa-uvector-set! kv (sa-ufx+ used 1) v)
                                    (sa-ufx+ used 2)))))
                         (skip-ws!)
                         (when (sa-ufx>=? pos len)
                           (json-eof-error "JSON error (EOF in object)"))
                         (let ((sep (char->integer (sa-ustring-ref s pos))))
                           (cond
                             ((sa-ufx=? sep 44)
                              (set! pos (sa-ufx+ pos 1))
                              (skip-ws!)
                              (when (sa-ufx>=? pos len)
                                (json-eof-error "JSON error (EOF in object)"))
                              (let ((kc (char->integer (sa-ustring-ref s pos))))
                                (cond
                                  ((sa-ufx=? kc 34) (loop next-used))
                                  ((sa-ufx=? kc 125)
                                   (json-parse-error "JSON error empty entry in object is not allowed"))
                                  (else
                                   (json-non-string-key (sa-ustring-ref s pos))))))
                             ((sa-ufx=? sep 125)
                              (set! pos (sa-ufx+ pos 1))
                              (set! obj-depth d)
                              (make-pmap (sa-subvector kv 0 next-used) (sa-ufxsra next-used 1)))
                             (else
                              (json-parse-error "JSON error (missing entry in object)"))))))))))))))

    (define (parse-value)
      (skip-ws!)
      (when (sa-ufx>=? pos len)
        (json-eof-error "JSON error (end-of-file)"))
      (let ((c (char->integer (sa-ustring-ref s pos))))
        (cond
          ((sa-ufx=? c 123) ;; '{'
           (set! pos (sa-ufx+ pos 1))
           (if value-fn (parse-object-with-value-fn) (parse-object)))
          ((sa-ufx=? c 91)  ;; '['
           (set! pos (sa-ufx+ pos 1))
           (parse-array))
          ((sa-ufx=? c 34)  ;; '"'
           (set! pos (sa-ufx+ pos 1))
           (parse-string))
          ((or (and (sa-ufx>=? c 48) (sa-ufx<? c 58)) (sa-ufx=? c 45))
           (parse-number))
          ((sa-ufx=? c 116) ;; 't' -> true
           (let ((p pos))
             (if (and (fx<=? (fx+ p 4) len)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 1)) #\r)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 2)) #\u)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 3)) #\e))
                 (begin (set! pos (sa-ufx+ p 4)) #t)
                 (json-parse-error "JSON error (expected true)"))))
          ((sa-ufx=? c 102) ;; 'f' -> false
           (let ((p pos))
             (if (and (fx<=? (fx+ p 5) len)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 1)) #\a)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 2)) #\l)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 3)) #\s)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 4)) #\e))
                 (begin (set! pos (sa-ufx+ p 5)) #f)
                 (json-parse-error "JSON error (expected false)"))))
          ((sa-ufx=? c 110) ;; 'n' -> null
           (let ((p pos))
             (if (and (fx<=? (fx+ p 4) len)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 1)) #\u)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 2)) #\l)
                      (char=? (sa-ustring-ref s (sa-ufx+ p 3)) #\l))
                 (begin (set! pos (sa-ufx+ p 4)) jolt-nil)
                 (json-parse-error "JSON error (expected null)"))))
          (else
           (json-parse-error
            (string-append "JSON error (unexpected character): "
                           (string (sa-ustring-ref s pos))))))))

    ;; Top-level entry: honor eof-error? / eof-value on empty or whitespace-only input.
    (skip-ws!)
    (if (sa-ufx>=? pos len)
        (if (jolt-truthy? eof-error?)
            (json-eof-error "JSON error (end-of-file)")
            eof-value)
        (parse-value))))

;; ============================================================================
;; Native Direct-Buffer JSON Generator
;; ============================================================================
;; Epoch-cached protocol guard for clojure.data.json/JSONWriter.
;; guard-pvec is a pvec of alternating [sample expected-impl ...], one sample
;; per class the generator writes.
;; Returns #f if any sample no longer resolves to data.json's default impl (a
;; user extended JSONWriter to that class), else the impl an empty vector
;; resolves to (write-array). A seq's class is not known up front (Cons,
;; ChunkedCons, a vector's or a map's seq, LongRange, ...), so the generator
;; checks each seq it meets against that impl instead.
(define json-dw-cache (cons -1 (cons #f #f)))
(define (json-dw-default-impls? guard-pvec)
  (let ((c json-dw-cache) (ep jolt-proto-epoch))
    (if (and (fx=? (car c) ep) (eq? (cadr c) guard-pvec))
        (cddr c)
        (let* ((cnt (begin (epoch-read-fence) (pvec-cnt guard-pvec)))
               (ok (let loop ((i 0))
                     (if (sa-ufx>=? i cnt)
                         (protocol-resolve "clojure.data.json/JSONWriter" "-write" empty-pvec)
                         (let ((sample (pvec-nth-in-range guard-pvec i))
                               (expect (pvec-nth-in-range guard-pvec (sa-ufx+ i 1))))
                           (if (eq? (protocol-resolve "clojure.data.json/JSONWriter" "-write" sample)
                                    expect)
                               (loop (sa-ufx+ i 2))
                               #f))))))
          (set! json-dw-cache (cons ep (cons guard-pvec ok)))
          ok))))

;; (jolt-json-generate-string obj flags proto-guard)
;; Returns the JSON string, or jolt-nil if obj (or proto-guard) requires
;; falling back to the Clojure encoder (custom types, protocol overrides,
;; non-finite floats in data.json, nil keys in jsonista/data.json, etc.).
;; The callback arity returns nil only before invoking user code. It otherwise
;; resumes any fallback at the current value using the supplied StringWriter.
;;
;; flags bitmask:
;;   1   : escape-slash?     ('/' -> '\/')
;;   2   : escape-non-ascii? (> 0x7F -> \uXXXX, > 0xFFFF -> surrogate pair)
;;   4   : escape-js-sep?    (U+2028/U+2029 -> \u2028/\u2029)
;;   8   : hex-upper?        (\uXXXX uppercase hex; else lowercase)
;;   16  : keep-ns?          (keywords/symbols keep namespace: :a/b -> "a/b")
;;   32  : allow-char?       (encode Scheme chars as 1-char JSON strings)
;;   64  : nonfinite-as-str? (NaN/Inf -> "NaN"/"Infinity"/"-Infinity"; else bail)
;;   128 : nil-key-as-empty? (nil map key -> ""; else bail)
;;   256 : js-sep-own?       (U+2028/U+2029 escaped by flag 4 alone, not by
;;                            flag 2, as data.json's :escape-js-separators has it)
(define jolt-json-generate-string
  (case-lambda
    ((obj flags proto-guard)
     (json-render-buffered obj flags proto-guard #f #f #f #f))
    ((obj flags proto-guard key-fn value-fn writer write-fallback)
     (json-render-buffered obj flags proto-guard key-fn value-fn writer write-fallback))))

(define (json-render-buffered obj flags proto-guard key-fn value-fn writer write-fallback)
  (let* ((dw-epoch jolt-proto-epoch)
         (dw-array-impl (and (pvec? proto-guard) (json-dw-default-impls? proto-guard))))
   (if (and (pvec? proto-guard) (not dw-array-impl))
      jolt-nil
      (let* ((escape-slash?     (not (sa-ufx=? 0 (sa-ufxand flags 1))))
             (escape-non-ascii? (not (sa-ufx=? 0 (sa-ufxand flags 2))))
             (escape-js-sep?    (not (sa-ufx=? 0 (sa-ufxand flags 4))))
             (hex-table         (if (not (sa-ufx=? 0 (sa-ufxand flags 8)))
                                    json-hex-upper
                                    json-hex-lower))
             (keep-ns?          (not (sa-ufx=? 0 (sa-ufxand flags 16))))
             (allow-char?       (not (sa-ufx=? 0 (sa-ufxand flags 32))))
             (nonfinite-as-str? (not (sa-ufx=? 0 (sa-ufxand flags 64))))
             (nil-key-as-empty? (not (sa-ufx=? 0 (sa-ufxand flags 128))))
             (js-sep-own?       (not (sa-ufx=? 0 (sa-ufxand flags 256))))
             (simple-str?       (not (or escape-slash? escape-non-ascii? escape-js-sep?)))
             ;; Chunked string builder: grows up to 65536 chars, then chains
             ;; L2-cache-friendly 64K chunks and assembles exact-size result once.
             (chunk-limit 65536)
             (cap (cond ((string? obj) (fxmin chunk-limit (fxmax 64 (fx+ (string-length obj) 16))))
                        ((pvec? obj)   (fxmin chunk-limit (fxmax 128 (fx* (fxmin (pvec-cnt obj) 1024) 64))))
                        ((pmap? obj)   (fxmin chunk-limit (fxmax 128 (fx* (fxmin (pmap-cnt obj) 1024) 32))))
                        (else 128)))
             (buf (make-string cap))
             (pos 0)
             (chunks '())
             (chunks-total 0)
             (writer-exposed? #f))

        (define (ensure! extra)
          (let ((need (fx+ pos extra)))
            (when (fx>? need cap)
              (if (and (null? chunks) (fx<=? need chunk-limit))
                  (let* ((new-cap (fxmin chunk-limit (fxmax (fx+ cap cap) need)))
                         (new-buf (make-string new-cap)))
                    (sa-string-copy-range! new-buf 0 buf 0 pos)
                    (set! buf new-buf)
                    (set! cap new-cap))
                  (begin
                    (when (fx>? pos 0)
                      (set! chunks (cons (cons buf pos) chunks))
                      (set! chunks-total (fx+ chunks-total pos)))
                    (let ((new-cap (fxmax chunk-limit extra)))
                      (set! buf (make-string new-cap))
                      (set! cap new-cap)
                      (set! pos 0)))))))

        (define (put-char! ch)
          (when (sa-ufx>=? pos cap) (ensure! 1))
          (sa-ustring-set! buf pos ch)
          (set! pos (sa-ufx+ pos 1)))

        (define (put-raw-str! s)
          (let ((n (string-length s)))
            (when (fx>? n 0)
              (ensure! n)
              (sa-string-copy-range! buf pos s 0 n)
              (set! pos (sa-ufx+ pos n)))))

        (define (put-hex4! code)
          (ensure! 6)
          (let ((b buf) (p pos) (ht hex-table))
            (sa-ustring-set! b p #\\)
            (sa-ustring-set! b (sa-ufx+ p 1) #\u)
            (sa-ustring-set! b (sa-ufx+ p 2) (sa-ustring-ref ht (sa-ufxand (sa-ufxsra code 12) 15)))
            (sa-ustring-set! b (sa-ufx+ p 3) (sa-ustring-ref ht (sa-ufxand (sa-ufxsra code 8) 15)))
            (sa-ustring-set! b (sa-ufx+ p 4) (sa-ustring-ref ht (sa-ufxand (sa-ufxsra code 4) 15)))
            (sa-ustring-set! b (sa-ufx+ p 5) (sa-ustring-ref ht (sa-ufxand code 15)))
            (set! pos (sa-ufx+ p 6))))

        (define (put-escape-char! code)
          (cond
            ((sa-ufx=? code 34)
             (ensure! 2)
             (sa-ustring-set! buf pos #\\)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\")
             (set! pos (sa-ufx+ pos 2)))
            ((sa-ufx=? code 92)
             (ensure! 2)
             (sa-ustring-set! buf pos #\\)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\\)
             (set! pos (sa-ufx+ pos 2)))
            ((sa-ufx=? code 47)
             (if escape-slash?
                 (begin
                   (ensure! 2)
                   (sa-ustring-set! buf pos #\\)
                   (sa-ustring-set! buf (sa-ufx+ pos 1) #\/)
                   (set! pos (sa-ufx+ pos 2)))
                 (put-char! #\/)))
            ((sa-ufx=? code 8)
             (ensure! 2)
             (sa-ustring-set! buf pos #\\)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\b)
             (set! pos (sa-ufx+ pos 2)))
            ((sa-ufx=? code 12)
             (ensure! 2)
             (sa-ustring-set! buf pos #\\)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\f)
             (set! pos (sa-ufx+ pos 2)))
            ((sa-ufx=? code 10)
             (ensure! 2)
             (sa-ustring-set! buf pos #\\)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\n)
             (set! pos (sa-ufx+ pos 2)))
            ((sa-ufx=? code 13)
             (ensure! 2)
             (sa-ustring-set! buf pos #\\)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\r)
             (set! pos (sa-ufx+ pos 2)))
            ((sa-ufx=? code 9)
             (ensure! 2)
             (sa-ustring-set! buf pos #\\)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\t)
             (set! pos (sa-ufx+ pos 2)))
            ((sa-ufx<? code 32)
             (put-hex4! code))
            ((fx>? code #xFFFF)
             (if escape-non-ascii?
                 (begin
                   (put-hex4! (astral-high-unit code))
                   (put-hex4! (astral-low-unit code)))
                 (put-char! (integer->char code))))
            ((or (sa-ufx=? code #x2028) (sa-ufx=? code #x2029))
             (if (or escape-js-sep? (and escape-non-ascii? (not js-sep-own?)))
                 (put-hex4! code)
                 (put-char! (integer->char code))))
            ((and escape-non-ascii? (fx>=? code 128))
             (put-hex4! code))
            (else
             (put-char! (integer->char code)))))

        ;; Write body of string s starting at index from (without quotes), escaping as needed.
        (define (put-str-body-slow! s from n)
          (let loop ((i from))
            (when (sa-ufx<? i n)
              (let* ((ch (sa-ustring-ref s i))
                     (code (char->integer ch)))
                (if (if simple-str?
                        (and (sa-ufx>=? code 32)
                             (not (sa-ufx=? code 34))
                             (not (sa-ufx=? code 92)))
                        (and (sa-ufx>=? code 32)
                             (sa-ufx<? code 128)
                             (not (sa-ufx=? code 34))
                             (not (sa-ufx=? code 92))
                             (or (not escape-slash?) (not (sa-ufx=? code 47)))))
                    (put-char! ch)
                    (put-escape-char! code)))
              (loop (sa-ufx+ i 1)))))

        ;; Write body of string s (without quotes) using single-pass copy-as-you-go.
        (define (put-str-body! s)
          (let ((n (string-length s)))
            (when (fx>? n 0)
              (ensure! n)
              (let ((b buf) (p pos))
                (if simple-str?
                    (let loop ((i 0))
                      (if (sa-ufx<? i n)
                          (let* ((ch (sa-ustring-ref s i))
                                 (code (char->integer ch)))
                            (if (and (sa-ufx>=? code 32)
                                     (not (sa-ufx=? code 34))
                                     (not (sa-ufx=? code 92)))
                                (begin
                                  (sa-ustring-set! b (sa-ufx+ p i) ch)
                                  (loop (sa-ufx+ i 1)))
                                (begin
                                  (set! pos (sa-ufx+ p i))
                                  (put-escape-char! code)
                                  (put-str-body-slow! s (sa-ufx+ i 1) n))))
                          (set! pos (sa-ufx+ p n))))
                    (let loop ((i 0))
                      (if (sa-ufx<? i n)
                          (let* ((ch (sa-ustring-ref s i))
                                 (code (char->integer ch)))
                            (if (and (sa-ufx>=? code 32)
                                     (sa-ufx<? code 128)
                                     (not (sa-ufx=? code 34))
                                     (not (sa-ufx=? code 92))
                                     (or (not escape-slash?) (not (sa-ufx=? code 47))))
                                (begin
                                  (sa-ustring-set! b (sa-ufx+ p i) ch)
                                  (loop (sa-ufx+ i 1)))
                                (begin
                                  (set! pos (sa-ufx+ p i))
                                  (put-escape-char! code)
                                  (put-str-body-slow! s (sa-ufx+ i 1) n))))
                          (set! pos (sa-ufx+ p n)))))))))

        ;; Write a quoted JSON string with single-pass copy-as-you-go for clean strings.
        (define (put-json-string! s)
          (let ((n (string-length s)))
            (ensure! (fx+ n 2))
            (let ((b buf) (p pos))
              (sa-ustring-set! b p #\")
              (let ((p1 (sa-ufx+ p 1)))
                (if simple-str?
                    (let loop ((i 0))
                      (if (sa-ufx<? i n)
                          (let* ((ch (sa-ustring-ref s i))
                                 (code (char->integer ch)))
                            (if (and (sa-ufx>=? code 32)
                                     (not (sa-ufx=? code 34))
                                     (not (sa-ufx=? code 92)))
                                (begin
                                  (sa-ustring-set! b (sa-ufx+ p1 i) ch)
                                  (loop (sa-ufx+ i 1)))
                                (begin
                                  (set! pos (sa-ufx+ p1 i))
                                  (put-escape-char! code)
                                  (put-str-body-slow! s (sa-ufx+ i 1) n)
                                  (put-char! #\"))))
                          (begin
                            (sa-ustring-set! b (sa-ufx+ p1 n) #\")
                            (set! pos (sa-ufx+ p1 (sa-ufx+ n 1))))))
                    (let loop ((i 0))
                      (if (sa-ufx<? i n)
                          (let* ((ch (sa-ustring-ref s i))
                                 (code (char->integer ch)))
                            (if (and (sa-ufx>=? code 32)
                                     (sa-ufx<? code 128)
                                     (not (sa-ufx=? code 34))
                                     (not (sa-ufx=? code 92))
                                     (or (not escape-slash?) (not (sa-ufx=? code 47))))
                                (begin
                                  (sa-ustring-set! b (sa-ufx+ p1 i) ch)
                                  (loop (sa-ufx+ i 1)))
                                (begin
                                  (set! pos (sa-ufx+ p1 i))
                                  (put-escape-char! code)
                                  (put-str-body-slow! s (sa-ufx+ i 1) n)
                                  (put-char! #\"))))
                          (begin
                            (sa-ustring-set! b (sa-ufx+ p1 n) #\")
                            (set! pos (sa-ufx+ p1 (sa-ufx+ n 1)))))))))))

        ;; Write a keyword or symbol as a JSON string with zero intermediate allocation.
        (define (put-named! ns name)
          (if (and keep-ns? (string? ns))
              (begin
                (put-char! #\")
                (put-str-body! ns)
                (if escape-slash?
                    (begin
                      (ensure! 2)
                      (sa-ustring-set! buf pos #\\)
                      (sa-ustring-set! buf (sa-ufx+ pos 1) #\/)
                      (set! pos (sa-ufx+ pos 2)))
                    (put-char! #\/))
                (put-str-body! name)
                (put-char! #\"))
              (put-json-string! name)))

        ;; Write a fixnum directly into buf using divide-free fx-fill-digits!.
        (define (put-fixnum! n)
          (cond
            ((sa-ufx=? n 0)
             (put-char! #\0))
            ((and (fx>? n 0) (sa-ufx<? n 10))
             (put-char! (integer->char (sa-ufx+ 48 n))))
            ((and (fx>=? n 10) (sa-ufx<? n 100))
             (ensure! 2)
             (let ((r (sa-ufx* 2 n)) (b buf) (p pos))
               (sa-ustring-set! b p (sa-ustring-ref fx-digit-pairs r))
               (sa-ustring-set! b (sa-ufx+ p 1) (sa-ustring-ref fx-digit-pairs (sa-ufx+ r 1)))
               (set! pos (sa-ufx+ p 2))))
            (else
             (let* ((neg? (fx<? n 0))
                    (m (if neg? (- n) n)))
               (if (not (fixnum? m))
                   (put-raw-str! (number->string n))
                   (let* ((dlen (fx-decimal-length m))
                          (total (if neg? (sa-ufx+ dlen 1) dlen)))
                     (ensure! total)
                     (let ((p pos) (end (sa-ufx+ pos total)))
                       (when neg? (sa-ustring-set! buf p #\-))
                       (fx-fill-digits! buf m end)
                       (set! pos end))))))))

        (define (put-flonum! x)
          (cond
            ((fl=? (fl- x x) 0.0)
             (put-raw-str! (jolt-flonum->string x))
             #t)
            (nonfinite-as-str?
             (put-raw-str!
              (cond ((not (fl=? x x)) "\"NaN\"")
                    ((fl>? x 0.0) "\"Infinity\"")
                    (else "\"-Infinity\"")))
             #t)
            (else #f)))

        ;; Emit a map key; returns #t on success, #f to bail out to Clojure fallback.
        (define (emit-key! k)
          (cond
            ((keyword-t? k)
             (put-named! (keyword-t-ns k) (keyword-t-name k))
             #t)
            ((string? k)
             (put-json-string! k)
             #t)
            ((symbol-t? k)
             (put-named! (symbol-t-ns k) (symbol-t-name k))
             #t)
            ((fixnum? k)
             (put-char! #\")
             (put-fixnum! k)
             (put-char! #\")
             #t)
            ((and nil-key-as-empty? (jolt-nil? k))
             (ensure! 2)
             (sa-ustring-set! buf pos #\")
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\")
             (set! pos (sa-ufx+ pos 2))
             #t)
            (else #f)))

        ;; Emit an hnode's entries in forward iteration order (matches node-fold-fwd).
        ;; Returns updated first? flag ('first or 'more), or #f on bailout.
        (define (emit-hnode-entries! node state)
          (let* ((dm (hnode-dmap node))
                 (nm (hnode-nmap node))
                 (arr (hnode-arr node))
                 (base (fx* 2 (hamt-popcount dm))))
            (if (hamt-u=? 0 nm)
                (let run ((i 0) (st state))
                  (if (sa-ufx>=? i base)
                      st
                      (begin
                        (unless (eq? st 'first) (put-char! #\,))
                        (if (emit-key! (sa-uvector-ref arr i))
                            (begin
                              (put-char! #\:)
                              (if (emit-val! (sa-uvector-ref arr (sa-ufx+ i 1)))
                                  (run (sa-ufx+ i 2) 'more)
                                  #f))
                            #f))))
                (let loop ((rem (hamt-ior dm nm)) (di 0) (ni (fx- (vector-length arr) 1)) (st state))
                  (if (hamt-u=? 0 rem)
                      st
                      (let ((low (hamt-ulow-bit rem)))
                        (if (hamt-uentry? dm low)
                            (begin
                              (unless (eq? st 'first) (put-char! #\,))
                              (if (emit-key! (sa-uvector-ref arr di))
                                  (begin
                                    (put-char! #\:)
                                    (if (emit-val! (sa-uvector-ref arr (sa-ufx+ di 1)))
                                        (loop (hamt-uxor rem low) (sa-ufx+ di 2) ni 'more)
                                        #f))
                                  #f))
                            (let* ((b (sa-uvector-ref arr ni))
                                   (nst (if (hnode? b)
                                            (emit-hnode-entries! b st)
                                            (let aloop ((al (hcoll-alist b)) (s2 st))
                                              (if (null? al)
                                                  s2
                                                  (let ((p (car al)))
                                                    (unless (eq? s2 'first) (put-char! #\,))
                                                    (if (emit-key! (car p))
                                                        (begin
                                                          (put-char! #\:)
                                                          (if (emit-val! (cdr p))
                                                              (aloop (cdr al) 'more)
                                                              #f))
                                                        #f)))))))
                              (if nst
                                  (loop (hamt-uxor rem low) di (sa-ufx- ni 1) nst)
                                  #f)))))))))

        ;; Emit a pmap directly without seq/MapEntry/closures.
        (define (emit-pmap! m)
          (let ((root (pmap-root m)))
            (if (not (hnode? root))
                ;; Array-mode map (hot path for <= 8 entries)
                (let ((n (vector-length root)))
                  (if (sa-ufx=? n 0)
                      (begin
                        (ensure! 2)
                        (sa-ustring-set! buf pos #\{)
                        (sa-ustring-set! buf (sa-ufx+ pos 1) #\})
                        (set! pos (sa-ufx+ pos 2))
                        #t)
                      (begin
                        (put-char! #\{)
                        (let loop ((i 0))
                          (if (sa-ufx<? i n)
                              (begin
                                (when (fx>? i 0) (put-char! #\,))
                                (if (emit-key! (sa-uvector-ref root i))
                                    (begin
                                      (put-char! #\:)
                                      (if (emit-val! (sa-uvector-ref root (sa-ufx+ i 1)))
                                          (loop (sa-ufx+ i 2))
                                          #f))
                                    #f))
                              (begin
                                (put-char! #\})
                                #t))))))
                ;; Hash-mode map
                (if (sa-ufx=? (pmap-cnt m) 0)
                    (begin
                      (ensure! 2)
                      (sa-ustring-set! buf pos #\{)
                      (sa-ustring-set! buf (sa-ufx+ pos 1) #\})
                      (set! pos (sa-ufx+ pos 2))
                      #t)
                    (begin
                      (put-char! #\{)
                      (if (emit-hnode-entries! root 'first)
                          (begin (put-char! #\}) #t)
                          #f))))))

        ;; Emit a pvec trie node recursively (supports both classic vector nodes and rrbnodes).
        ;; Returns 'more on success, or #f on bailout.
        (define (emit-pvec-node! node level state)
          (cond
            ((sa-ufx=? level 0)
             (let ((n (vector-length node)))
               (let loop ((i 0) (st state))
                 (if (sa-ufx<? i n)
                     (begin
                       (unless (eq? st 'first) (put-char! #\,))
                       (if (emit-val! (sa-uvector-ref node i))
                           (loop (sa-ufx+ i 1) 'more)
                           #f))
                     st))))
            ((rrbnode? node)
             (let* ((cs (rrbnode-children node))
                    (n (vector-length cs))
                    (sub (sa-ufx- level 5)))
               (let loop ((i 0) (st state))
                 (if (sa-ufx<? i n)
                     (let ((nst (emit-pvec-node! (sa-uvector-ref cs i) sub st)))
                       (if nst (loop (sa-ufx+ i 1) nst) #f))
                     st))))
            (else
             (let ((n (vector-length node))
                   (sub (sa-ufx- level 5)))
               (let loop ((i 0) (st state))
                 (if (sa-ufx<? i n)
                     (let ((nst (emit-pvec-node! (sa-uvector-ref node i) sub st)))
                       (if nst (loop (sa-ufx+ i 1) nst) #f))
                     st))))))

        ;; Emit a pvec directly (tail-only or full trie + tail).
        (define (emit-pvec! v)
          (let ((cnt (pvec-cnt v)))
            (if (sa-ufx=? cnt 0)
                (begin
                  (ensure! 2)
                  (sa-ustring-set! buf pos #\[)
                  (sa-ustring-set! buf (sa-ufx+ pos 1) #\])
                  (set! pos (sa-ufx+ pos 2))
                  #t)
                (let* ((tail (pvec-tail v))
                       (tlen (vector-length tail)))
                  (put-char! #\[)
                  (let ((st (if (sa-ufx=? cnt tlen)
                                'first
                                (emit-pvec-node! (pvec-root v) (pvec-shift v) 'first))))
                    (if st
                        (let loop ((i 0) (s2 st))
                          (if (sa-ufx<? i tlen)
                              (begin
                                (unless (eq? s2 'first) (put-char! #\,))
                                (if (emit-val! (sa-uvector-ref tail i))
                                    (loop (sa-ufx+ i 1) 'more)
                                    #f))
                              (begin (put-char! #\]) #t)))
                        #f))))))

        ;; Emit an hnode's keys as array elements (for pset).
        (define (emit-hnode-keys! node state)
          (let* ((dm (hnode-dmap node))
                 (nm (hnode-nmap node))
                 (arr (hnode-arr node))
                 (base (fx* 2 (hamt-popcount dm))))
            (if (hamt-u=? 0 nm)
                (let run ((i 0) (st state))
                  (if (sa-ufx>=? i base)
                      st
                      (begin
                        (unless (eq? st 'first) (put-char! #\,))
                        (if (emit-val! (sa-uvector-ref arr i))
                            (run (sa-ufx+ i 2) 'more)
                            #f))))
                (let loop ((rem (hamt-ior dm nm)) (di 0) (ni (fx- (vector-length arr) 1)) (st state))
                  (if (hamt-u=? 0 rem)
                      st
                      (let ((low (hamt-ulow-bit rem)))
                        (if (hamt-uentry? dm low)
                            (begin
                              (unless (eq? st 'first) (put-char! #\,))
                              (if (emit-val! (sa-uvector-ref arr di))
                                  (loop (hamt-uxor rem low) (sa-ufx+ di 2) ni 'more)
                                  #f))
                            (let* ((b (sa-uvector-ref arr ni))
                                   (nst (if (hnode? b)
                                            (emit-hnode-keys! b st)
                                            (let aloop ((al (hcoll-alist b)) (s2 st))
                                              (if (null? al)
                                                  s2
                                                  (begin
                                                    (unless (eq? s2 'first) (put-char! #\,))
                                                    (if (emit-val! (caar al))
                                                        (aloop (cdr al) 'more)
                                                        #f)))))))
                              (if nst
                                  (loop (hamt-uxor rem low) di (sa-ufx- ni 1) nst)
                                  #f)))))))))

        (define (emit-pset! s)
          (let* ((m (pset-m s)) (cnt (pmap-cnt m)))
            (if (sa-ufx=? cnt 0)
                (begin
                  (ensure! 2)
                  (sa-ustring-set! buf pos #\[)
                  (sa-ustring-set! buf (sa-ufx+ pos 1) #\])
                  (set! pos (sa-ufx+ pos 2))
                  #t)
                (let ((root (pmap-root m)))
                  (put-char! #\[)
                  (if (hnode? root)
                      (if (emit-hnode-keys! root 'first)
                          (begin (put-char! #\]) #t)
                          #f)
                      (let ((n (vector-length root)))
                        (let loop ((i 0))
                          (if (sa-ufx<? i n)
                              (begin
                                (when (fx>? i 0) (put-char! #\,))
                                (if (emit-val! (sa-uvector-ref root i))
                                    (loop (sa-ufx+ i 2))
                                    #f))
                              (begin (put-char! #\]) #t)))))))))

        (define (emit-seq! s0)
          (let ((s (jolt-seq s0)))
            (if (jolt-nil? s)
                (begin
                  (ensure! 2)
                  (sa-ustring-set! buf pos #\[)
                  (sa-ustring-set! buf (sa-ufx+ pos 1) #\])
                  (set! pos (sa-ufx+ pos 2))
                  #t)
                (begin
                  (put-char! #\[)
                  (let loop ((cur s) (first? #t))
                    (if (jolt-nil? cur)
                        (begin (put-char! #\]) #t)
                        (begin
                          (unless first? (put-char! #\,))
                          (if write-fallback
                              ;; the encoder's order: write-array takes the next
                              ;; cell before it writes this element, and here the
                              ;; element's callbacks can see which came first
                              (let* ((x (seq-first cur)) (nxt (seq-step cur)))
                                (and (emit-val! x) (loop nxt #f)))
                              (and (emit-val! (seq-first cur))
                                   (loop (seq-step cur) #f))))))))))

        ;; Emit a supported value; returns #t on success or #f on bailout.
        (define (emit-default-val! x)
          (cond
            ((fixnum? x)
             (put-fixnum! x)
             #t)
            ((string? x)
             (put-json-string! x)
             #t)
            ((pmap? x)
             (emit-pmap! x))
            ((pvec? x)
             (emit-pvec! x))
            ((eq? x #t)
             (ensure! 4)
             (let ((b buf) (p pos))
               (sa-ustring-set! b p #\t)
               (sa-ustring-set! b (sa-ufx+ p 1) #\r)
               (sa-ustring-set! b (sa-ufx+ p 2) #\u)
               (sa-ustring-set! b (sa-ufx+ p 3) #\e)
               (set! pos (sa-ufx+ p 4)))
             #t)
            ((eq? x #f)
             (ensure! 5)
             (let ((b buf) (p pos))
               (sa-ustring-set! b p #\f)
               (sa-ustring-set! b (sa-ufx+ p 1) #\a)
               (sa-ustring-set! b (sa-ufx+ p 2) #\l)
               (sa-ustring-set! b (sa-ufx+ p 3) #\s)
               (sa-ustring-set! b (sa-ufx+ p 4) #\e)
               (set! pos (sa-ufx+ p 5)))
             #t)
            ((jolt-nil? x)
             (ensure! 4)
             (let ((b buf) (p pos))
               (sa-ustring-set! b p #\n)
               (sa-ustring-set! b (sa-ufx+ p 1) #\u)
               (sa-ustring-set! b (sa-ufx+ p 2) #\l)
               (sa-ustring-set! b (sa-ufx+ p 3) #\l)
               (set! pos (sa-ufx+ p 4)))
             #t)
            ((flonum? x)
             (put-flonum! x))
            ((keyword-t? x)
             (put-named! (keyword-t-ns x) (keyword-t-name x))
             #t)
            ((symbol-t? x)
             (put-named! (symbol-t-ns x) (symbol-t-name x))
             #t)
            ((empty-list-t? x)
             (ensure! 2)
             (sa-ustring-set! buf pos #\[)
             (sa-ustring-set! buf (sa-ufx+ pos 1) #\])
             (set! pos (sa-ufx+ pos 2))
             #t)
            ((jolt-lazyseq? x)
             (emit-seq! x))
            ;; under data.json, a seq whose class has its own JSONWriter
            ;; extension is the Clojure encoder's
            ((cseq? x)
             (and (or (not dw-array-impl)
                      (eq? (protocol-resolve "clojure.data.json/JSONWriter" "-write" x)
                           dw-array-impl))
                  (emit-seq! x)))
            ((pset? x)
             (emit-pset! x))
            ((and (char? x) allow-char?)
             (put-char! #\")
             (put-escape-char! (char->integer x))
             (put-char! #\")
             #t)
            ((and (number? x) (exact? x))
             (if (integer? x)
                 (begin (put-raw-str! (number->string x)) #t)
                 (if (rational? x)
                     (put-flonum! (exact->inexact x))
                     #f)))
            (else #f)))

        (define (buffer-string)
          (if (null? chunks)
              (substring buf 0 pos)
              (let* ((total (fx+ chunks-total pos))
                     (out (make-string total)))
                (when (fx>? pos 0)
                  (sa-string-copy-range! out chunks-total buf 0 pos))
                (let fill ((cs chunks) (end chunks-total))
                  (unless (null? cs)
                    (let* ((pair (car cs))
                           (cbuf (car pair))
                           (clen (cdr pair))
                           (at (fx- end clen)))
                      (sa-string-copy-range! out at cbuf 0 clen)
                      (fill (cdr cs) at))))
                out)))

        (define (flush-buffer!)
          (unless (and (fx=? pos 0) (null? chunks))
            (sb-append*! writer (buffer-string))
            (set! pos 0)
            (set! chunks '())
            (set! chunks-total 0)))

        ;; A callback may have retained the writer from an earlier fallback.
        ;; Expose the same prefix write-object would have written before calling it.
        (define (emit-hooked-entry! printed? k v)
          (when writer-exposed? (flush-buffer!))
          (let* ((out-key (jolt-invoke1 key-fn k))
                 (out-val (jolt-invoke2 value-fn k v)))
            (unless (string? out-key)
              (throw-jvm 'Exception "JSON object keys must be strings"))
            (if (jolt=2 value-fn out-val)
                printed?
                (begin
                  (when printed? (put-char! #\,))
                  (put-json-string! out-key)
                  (put-char! #\:)
                  (emit-hooked-val! out-val)))))

        ;; Once callbacks run, falling back must continue at the current value.
        ;; Protocol extensions can change inside a callback.
        (define (emit-hooked-val! x)
          (cond
            ((and (or (fx=? dw-epoch jolt-proto-epoch)
                      (json-dw-default-impls? proto-guard))
                  (cond ((pmap? x)
                         (put-char! #\{)
                         (walk-pmap-kv x emit-hooked-entry! #f)
                         (put-char! #\})
                         #t)
                        (else (emit-default-val! x))))
             #t)
            (else
             (flush-buffer!)
             (set! writer-exposed? #t)
             (jolt-invoke2 write-fallback x writer)
             #t)))

        (define emit-val! (if write-fallback emit-hooked-val! emit-default-val!))

        (if (emit-val! obj)
            (if writer-exposed?
                (begin (flush-buffer!) (sb-str* writer))
                (buffer-string))
            jolt-nil)))))

(def-var! "jolt.host" "json-parse-string" jolt-json-parse-string)
(def-var! "jolt.host" "json-generate-string" jolt-json-generate-string)
