;; natives-str.ss — java.lang.String method interop on Chez.
;;
;; (.method s arg*) on a string target lowers to record-method-dispatch (emit.ss),
;; which falls through to jolt-string-method here when the target is a string.
;; Covers the
;; portable java.lang.String/CharSequence methods cljc libraries actually call.
;; Case handling here is Java's, in two flavours that must not be confused:
;; toUpperCase / toLowerCase map the whole of Unicode, while the ignore-case
;; COMPARISONS use Java's own per-character upper-then-lower fold
;; (jvm-char-ci-diff), which is neither that nor Scheme's full case folding. The
;; ascii-string-up/down pair below is for neither — it serves the ASCII-only
;; lookups other files do (a month abbreviation, a charset alias, "true").
;; indexOf returns -1 on miss as on the JVM, indices come in as flonums, char
;; results are Scheme chars, and numeric results are flonums to match jolt's
;; number model.
;;
;; Loaded from rt.ss AFTER regex.ss (the regex methods reuse jolt-re-pattern /
;; regex-t-irx) and records.ss (which calls jolt-string-method).

;; --- ASCII case mapping (byte-oriented) -------
(define (ascii-down-char c)
  (if (and (char<=? #\A c) (char<=? c #\Z))
      (integer->char (fx+ (char->integer c) 32)) c))
(define (ascii-string-down s)
  (let ((n (string-length s)))
    (let check ((i 0))
      (if (fx=? i n)
          s
          (if (and (char<=? #\A (string-ref s i)) (char<=? (string-ref s i) #\Z))
              (let ((r (make-string n)))
                (do ((j 0 (fx+ j 1)))
                    ((fx=? j n) r)
                  (string-set! r j (ascii-down-char (string-ref s j)))))
              (check (fx+ i 1)))))))

;; Java's per-character case fold, as a DIFFERENCE: 0 when the two characters are
;; equal ignoring case, else the difference of the folded characters. The fold is
;; Character.toUpperCase, then Character.toLowerCase when that still differs.
;;
;; This one function is the whole ignore-case contract on the JVM:
;; equalsIgnoreCase IS regionMatches(true, 0, other, 0, length), and
;; compareToIgnoreCase and CASE_INSENSITIVE_ORDER differ from it only in
;; answering the difference rather than a boolean. So they share it here, and a
;; new ignore-case method has one place to reach for.
;;
;; It is NOT Scheme's string-ci=?, which folds the full Unicode way: the two
;; disagree on "I" vs "\x131;" (dotless i), which Java calls equal because both
;; upper-case to #\I while Unicode case folding maps them to different letters.
;; regionMatches used string-ci=? and answered #f there while equalsIgnoreCase,
;; on the same pair, answered #t — two answers for one JVM operation.
(define (jvm-char-ci-diff ca cb)
  (if (char=? ca cb)
      0
      (let ((ua (char-upcase ca)) (ub (char-upcase cb)))
        (if (char=? ua ub)
            0
            (let ((da (char-downcase ua)) (db (char-downcase ub)))
              (if (char=? da db)
                  0
                  (fx- (char->integer da) (char->integer db))))))))

;; String.compareToIgnoreCase, character for character: the first pair that does
;; not fold equal answers the DIFFERENCE of the folded chars (not merely a sign);
;; equal prefixes answer the length difference. This is also the comparison
;; contract used by String.CASE_INSENSITIVE_ORDER.
(define (jvm-string-ci-compare a b)
  (let ((la (string-length a)) (lb (string-length b)))
    (let loop ((i 0))
      (if (or (fx=? i la) (fx=? i lb))
          (fx- la lb)
          (let ((d (jvm-char-ci-diff (string-ref a i) (string-ref b i))))
            (if (fx=? d 0) (loop (fx+ i 1)) d))))))

;; String.equalsIgnoreCase / String.regionMatches(true, ...): the same fold, as
;; equality. Length first, so a prefix is not equal to what it prefixes.
(define (jvm-string-ci=? a b)
  (and (fx=? (string-length a) (string-length b))
       (fx=? 0 (jvm-string-ci-compare a b))))

;; String.compareTo, the case-sensitive twin of jvm-string-ci-compare and the
;; same shape without the fold: the first differing pair answers the DIFFERENCE
;; of the chars, and equal prefixes the length difference. The JVM's magnitude is
;; not decoration — (.compareTo "a" "c") is -2 and (.compareTo "abcd" "ab") is 2 —
;; and a sign-only answer beside a compareToIgnoreCase that reports the real
;; difference is two contracts for one pair of methods.
;; It is compare's own string order (jolt-strcmp, converters.ss), which also
;; walks a supplementary char as its UTF-16 surrogate pair.
(define (jvm-string-compare a b) (jolt-strcmp a b))

;; Two different notions of whitespace, and the JVM uses both. String.trim drops
;; anything at or below the space character; clojure.string/trim drops whatever
;; Character.isWhitespace accepts, which reaches the Unicode space separators
;; (U+3000 and friends) but NOT the non-breaking ones. Keep them apart: str-trim
;; is String.trim, str-triml / str-trimr / str-trim* back clojure.string.
;; Each of these answers S ITSELF when there is nothing to cut, exactly as
;; String.trim returns `this`. Strings are values here, so handing back the same
;; one is indistinguishable — and the case matters, because trimming a string
;; that needs no trimming is the common call, not the rare one.
(define (str-trim s)
  (let ((len (string-length s)))
    (let scan-l ((i 0))
      (cond ((fx=? i len) "")
            ((char<=? (string-ref s i) #\space) (scan-l (fx+ i 1)))
            (else (let scan-r ((j (fx- len 1)))
                    (if (char<=? (string-ref s j) #\space)
                        (scan-r (fx- j 1))
                        (if (and (fx=? i 0) (fx=? j (fx- len 1)))
                            s
                            (substring s i (fx+ j 1))))))))))
;; clojure.string's own fns take any CharSequence (regex.ss rx-charseq->string).
(define (str-triml cs)
  (let* ((s (rx-charseq->string cs)) (len (string-length s)))
    (let loop ((i 0))
      (cond ((fx=? i len) "")
            ((java-whitespace? (string-ref s i)) (loop (fx+ i 1)))
            ((fx=? i 0) s)
            (else (substring s i len))))))
(define (str-trimr cs)
  (let* ((s (rx-charseq->string cs)) (len (string-length s)))
    (let loop ((j (fx- len 1)))
      (cond ((fx<? j 0) "")
            ((java-whitespace? (string-ref s j)) (loop (fx- j 1)))
            ((fx=? j (fx- len 1)) s)
            (else (substring s 0 (fx+ j 1)))))))
;; clojure.string/trim, in ONE pass with at most ONE copy.
;;
;; This was (str-trimr (str-triml s)): two scans, and — because str-triml's
;; else-branch took (substring s i len) even when i was 0 — two FULL COPIES of
;; a string that needed no trimming at all. Trimming short strings measured
;; ~15x babashka (183 ms vs 12 ms for 100k calls) almost entirely on those
;; copies, which is why the fix is the allocation and not the scan.
(define (str-trim* cs)
  (let* ((s (rx-charseq->string cs)) (len (string-length s)))
    (let scan-l ((i 0))
      (cond ((fx=? i len) "")
            ((java-whitespace? (string-ref s i)) (scan-l (fx+ i 1)))
            (else (let scan-r ((j (fx- len 1)))
                    (if (java-whitespace? (string-ref s j))
                        (scan-r (fx- j 1))
                        (if (and (fx=? i 0) (fx=? j (fx- len 1)))
                            s
                            (substring s i (fx+ j 1))))))))))

;; Java 11's strip family, over the same Character.isWhitespace as clojure.string's
;; trim. String.trim cuts at <= U+0020 — its notion of "space" predates Unicode —
;; where strip also removes the Unicode separators trim leaves behind.


;; --- substring search: first index of `needle` in `s` at/after `from`, or -1 --
(define (char-by-char-match? s si needle nlen)
  (let loop ((j 0))
    (cond ((fx=? j nlen) #t)
          ((char=? (string-ref s (fx+ si j)) (string-ref needle j)) (loop (fx+ j 1)))
          (else #f))))
;; --- Boyer-Moore-Horspool ----------------------------------------------------
;; The scan below tests one character per position, which is already the cheap
;; version. BMH does better by not visiting most positions at all: it compares
;; the needle's LAST character against the haystack, and on a mismatch skips
;; ahead by however far that haystack character sits from the end of the needle
;; — up to the needle's whole length. On a 6.6 MB haystack and a 6-character
;; needle that is 15.6 ms against 5.9 ms.
;;
;; THE SKIP TABLE IS AN FXVECTOR, and that is the whole difference between this
;; being worth it and not. The same algorithm with an eqv hashtable measured
;; 15.1 ms — no better than the linear scan — because a hashtable lookup per
;; mismatch costs about what the comparisons it saves cost.
;;
;; ASCII NEEDLES ONLY, and the guard is load-bearing rather than a convenience.
;; A haystack character with no entry in the table is skipped by the needle's
;; full length, which is only sound if such a character genuinely cannot appear
;; in the needle. A 256-entry table cannot answer for a needle holding U+65E5,
;; and skipping the full length past one silently misses matches — a fuzz of
;; 40k random cases over the alphabet {a b c é 日} found 174 of them before this
;; guard went in, and none after.
(define (str-bmh-table needle nlen)
  (let loop ((j 0))
    (cond
      ((fx=? j nlen)
       (let ((tbl (make-fxvector 256 nlen)) (lastj (fx- nlen 1)))
         (do ((k 0 (fx+ k 1))) ((fx=? k lastj) tbl)
           (fxvector-set! tbl (char->integer (string-ref needle k)) (fx- lastj k)))))
      ((fx>=? (char->integer (string-ref needle j)) 256) #f)
      (else (loop (fx+ j 1))))))

;; Search with a table built by str-bmh-table.
;;
;; THE HAYSTACK IS NOT ASCII JUST BECAUSE THE NEEDLE IS. str-bmh-table only
;; establishes that the NEEDLE fits the 256-entry table; the string being
;; searched can hold anything, so a character code is range-tested before it
;; indexes the table, and a character outside that range takes the full-length
;; skip (it cannot be in an ASCII needle).
;;
;; Everything here is a CHECKED primitive. The #3% unsafe reads were written
;; first and measured at 6.17ms against 6.50ms for the checked ones — 5%, on a
;; loop whose speed came from the algorithm rather than the accessor. That is
;; not worth an unsafe memory access in a path every string operation runs:
;; the first version indexed this table with an unchecked fxvector-ref and read
;; out of bounds on any haystack holding a non-ASCII character, which a fuzz run
;; surfaced as "fx+: #\nul is not a fixnum". The checked version cannot do that.
(define (str-index-of/bmh s needle from tbl)
  (let* ((nlen (string-length needle)) (slen (string-length s))
         (lastj (fx- nlen 1))
         (lastc (string-ref needle lastj))
         (last (fx- slen nlen)))
    (let loop ((i (fxmax 0 from)))
      (if (fx>? i last)
          -1
          (let ((c (string-ref s (fx+ i lastj))))
            (if (and (char=? c lastc) (char-by-char-match? s i needle nlen))
                i
                (let ((ci (char->integer c)))
                  (loop (fx+ i (if (fx<? ci 256) (fxvector-ref tbl ci) nlen))))))))))

;; Worth building a table for? It is ~256 stores, so it pays for itself over a
;; scan of any length but not over a handful of characters, and a 1-character
;; needle has nothing to skip by.
(define (str-bmh-worth? slen nlen) (and (fx>=? nlen 2) (fx>=? slen 512)))

;; The FIRST CHARACTER is tested inline, and only a hit calls the full compare.
;; This scan sits under indexOf, contains, split on a literal, and both literal
;; replaces, so it runs once per character of every string those touch — and a
;; procedure call per position is most of what it cost: scanning 6.6 MB for a
;; needle that never matches took 47 ms through char-by-char-match? alone.
;; Hoisting the length bound out of the loop matters for the same reason.
(define (str-index-of s needle from)
  (let ((nlen (string-length needle)) (slen (string-length s)))
    (if (fx=? nlen 0)
        ;; An empty needle matches AT from, CLAMPED to the string's length —
        ;; String.indexOf is explicit that "if fromIndex is greater than the
        ;; length of this String, and the target is the empty string, then the
        ;; length of this String is returned". The old loop answered -1 there,
        ;; which is the one place this scan disagreed with Java.
        (fxmin (fxmax 0 from) slen)
        (let ((tbl (and (str-bmh-worth? slen nlen) (str-bmh-table needle nlen))))
          (if tbl
              (str-index-of/bmh s needle from tbl)
              (let ((c0 (string-ref needle 0))
                    (last (fx- slen nlen)))
                (let loop ((i (fxmax 0 from)))
                  (cond ((fx>? i last) -1)
                        ((and (char=? (string-ref s i) c0)
                              (char-by-char-match? s i needle nlen)) i)
                        (else (loop (fx+ i 1)))))))))))
;; single-char search with no needle allocation — (.indexOf s (int 59)) used to
;; build a 1-char string through number->exact->truncate->integer->char->string
;; per call (~160ns); honeysql's suspicious? transducer does two per entity.
;; The read is unchecked (sa-ustring-ref): i starts at 0 or above and stops
;; below the length, and a char is an immediate, so eq? is char=?. A safe
;; string-ref and char=? per position made a 16-character scan 54 ns; this is
;; ~32 (rewrite-clj's boundary test is (.indexOf "\":;'@^`~()[]{}\\" (int c))
;; for every character it reads, #1713).
(define (str-char-index s c from)
  (let* ((n (string-length s)) (last-block (fx- n 4)))
    ;; Test four characters per loop bound check, then scan the final partial
    ;; block one character at a time. Both loops stop before the unchecked read
    ;; can reach n, including for empty strings and starts past the end.
    (let loop ((i (if (fixnum? from) (fxmax 0 from) (max 0 from))))
      (if (fx<=? i last-block)
          (cond ((eq? (sa-ustring-ref s i) c) i)
                ((eq? (sa-ustring-ref s (fx+ i 1)) c) (fx+ i 1))
                ((eq? (sa-ustring-ref s (fx+ i 2)) c) (fx+ i 2))
                ((eq? (sa-ustring-ref s (fx+ i 3)) c) (fx+ i 3))
                (else (loop (fx+ i 4))))
          (let tail ((j i))
            (cond ((fx>=? j n) -1)
                  ((eq? (sa-ustring-ref s j) c) j)
                  (else (tail (fx+ j 1)))))))))
;; A char code that is no Unicode scalar value -- a lone surrogate, a negative
;; int, or one past #x10FFFF -- is in no jolt string (a Chez string holds scalar
;; values only), so String.indexOf/lastIndexOf(int) answer -1 for it, as the JVM
;; does for a code no position holds. str-needle would raise in integer->char.
(define (str-unmatchable-code? x)
  (and (or (fixnum? x) (bignum? x))
       (not (and (<= 0 x #x10FFFF) (not (<= #xD800 x #xDFFF))))))
;; a needle that is a char code (fixnum) or a char scans directly
(define (str-index-of-any s needle from)
  (cond ((str-unmatchable-code? needle) (string-length s) -1)   ; the length still refuses a non-string
        ((fixnum? needle) (str-char-index s (integer->char needle) from))
        ((char? needle) (str-char-index s needle from))
        ;; a one-character needle is that character's scan: (.indexOf token "/")
        ;; is how tools.reader splits every symbol it reads
        (else (let ((nd (str-needle needle)))
                (if (fx=? (string-length nd) 1)
                    (str-char-index s (string-ref nd 0) from)
                    (str-index-of s nd from))))))
;; The backward twin of str-index-of, and it gets the same inline first-character
;; test for the same reason: a procedure call at every position cost more than
;; the comparison it was making. An empty needle answers the string's length,
;; which is what String.lastIndexOf("") returns.
(define (str-last-index-of s needle)
  (str-last-index-of-from s needle (string-length s)))
;; The JVM's 2-arg overload: the last occurrence starting at or before FROM. An
;; empty needle answers FROM clamped into the string, which is what
;; String.lastIndexOf("", k) returns — and -1 for a negative FROM, since no start
;; position satisfies it.
(define (str-last-index-of-from s needle from)
  (let ((nlen (string-length needle)) (slen (string-length s)))
    (cond
      ((fx<? from 0) -1)
      ((fx=? nlen 0) (fxmin from slen))
      (else
       (let ((c0 (string-ref needle 0)))
         (let loop ((i (fxmin from (fx- slen nlen))))
           (cond ((fx<? i 0) -1)
                 ((and (char=? (string-ref s i) c0)
                       (char-by-char-match? s i needle nlen)) i)
                 (else (loop (fx- i 1))))))))))

;; A string argument to a String method: nil is a NullPointerException, as
;; String's own methods raise on null (they used to read as the empty string,
;; so (.indexOf "abc" nil) answered 0 and (.contains "a" nil) true).
(define (str-arg x)
  (if (jolt-nil? x) (throw-jvm 'NullPointerException (jolt-null-invoke "String.length()" "str")) x))
;; A needle arg: a char value -> its 1-char string; a number -> the char at that
;; code point (JVM treats an int arg to indexOf as a char code); else a string.
(define (str-needle x)
  (cond ((string? x) x)
        ((char? x) (string x))
        ((number? x) (string (integer->char (exact (truncate x)))))
        (else (jolt-str (str-arg x)))))

;; literal replace-all (JVM String.replace(CharSequence,CharSequence)).
(define (str-replace-literal s a b)
  (let ((alen (string-length a)) (slen (string-length s)) (blen (string-length b)))
    (if (fx=? alen 0)
        ;; JVM String.replace with an empty match inserts the replacement at
        ;; every position 0..slen: "" -> "b", "aaa" -> "bababab".
        (let ((op (open-output-string)))
          (let loop ((i 0))
            (if (fx>? i slen)
                (get-output-string op)
                (begin (display b op)
                       (when (fx<? i slen) (write-char (string-ref s i) op))
                       (loop (fx+ i 1))))))
        ;; COUNT the matches, then allocate the result once and fill it with
        ;; block copies. The old loop advanced one CHARACTER at a time — a match
        ;; probe and a write-char each — which is what made an 8.7 MB replace
        ;; 5.4x babashka even after a literal pattern stopped reaching the regex
        ;; engine. Now the walk costs one block move per PART.
        ;;
        ;; The pre-sized fill is worth ~2x over writing into an output string
        ;; port, and the emit is ~74% of a replace with many matches (measured
        ;; on 6.6 MB with 240k matches: emit through a port 64 ms, the same emit
        ;; into a pre-sized string 34 ms, whole replace 91 ms). An earlier pass
        ;; measured those as equal and dropped the pre-sized version; that
        ;; measurement was taken on a Chez the project does not build with
        ;; (a system 9.5.4 rather than the pinned 10.4.1), where the two really
        ;; are within 1%. The result length is exact — slen + n*(blen-alen) —
        ;; so nothing grows and nothing is copied twice.
        ;;
        ;; The BMH table is built ONCE and threaded through both the counting
        ;; scan and the filling scan, rather than rebuilt per lookup.
        ;; For a one-character needle, the character scan already establishes
        ;; a match. Use it for both passes and keep the same block-copy fill.
        (let* ((ch (and (fx=? alen 1) (string-ref a 0)))
               (tbl (and (str-bmh-worth? slen alen) (str-bmh-table a alen)))
               (next-at (lambda (from)
                          (cond (ch (str-char-index s ch from))
                                (tbl (str-index-of/bmh s a from tbl))
                                (else (str-index-of s a from)))))
               (first-match (next-at 0)))
          (if (fx<? first-match 0)
              s                        ; nothing to replace: String.replace returns this
              (let count ((m first-match) (n 0))
                (if (fx>=? m 0)
                    (count (next-at (fx+ m alen)) (fx+ n 1))
                    (let ((out (make-string (fx+ slen (fx* n (fx- blen alen))))))
                      (let fill ((i 0) (m first-match) (o 0))
                        (cond
                         ((fx<? m 0)
                          (let ((tail (fx- slen i)))
                            (when (fx>? tail 0) (sa-string-copy-range! out o s i slen))
                            out))
                         (else
                          (let ((span (fx- m i)))
                            (when (fx>? span 0) (sa-string-copy-range! out o s i m))
                            (when (fx>? blen 0) (sa-string-copy-range! out (fx+ o span) b 0 blen))
                            (let ((nx (fx+ m alen)))
                              (fill nx (next-at nx) (fx+ o (fx+ span blen))))))))))))))))

;; A compiled irregex for a plain-string Java-regex pattern (or a jolt-regex).
(define (str-irx pat) (regex-t-irx (jolt-re-pattern pat)))

;; JVM String.split: split fully, then drop trailing empty strings.
(define (str-split-drop-trailing parts)
  (let loop ((p (reverse parts)))
    (if (and (pair? p) (string=? (car p) "")) (loop (cdr p)) (reverse p))))

;; --- charsets Chez has no codec for, through the system iconv ----------------
;; Chez encodes UTF-8/16/32 and the two single-byte Latin sets. Everything else a
;; caller can name — Shift_JIS, EUC-JP, windows-1252, KOI8-R — needs real tables,
;; and libc already carries them, so ask iconv rather than shipping our own. Where
;; iconv is missing (Windows) these are #f and the caller reports
;; UnsupportedEncodingException, which is what the JVM throws for a charset it
;; does not have. Silently returning UTF-8 bytes, as this used to, left the caller
;; no way to tell it had asked for something the host could not do.
;; Names differ by provider: glibc exports iconv_open/iconv/iconv_close, and
;; Termux's GNU libiconv exports libiconv_open/libiconv/libiconv_close. BOTH
;; pairs can exist at once on bionic: Android's libc carries a PARTIAL iconv
;; (UTF-8/16 and ASCII only) beside Termux's complete GNU library, so a symbol
;; that resolves is not a provider that can name the charset — the libc pair
;; answers (iconv_t)-1 for windows-1252/Shift_JIS. Trying one name and taking
;; its presence for capability is what left every non-Unicode charset raising
;; on bionic. So collect the pairs and let each request fall through to the
;; next provider. Both names are literal because foreign-procedure names a
;; symbol at compile time.
(define c-iconv-open  (jolt-foreign-proc-safe "iconv_open" '(string string) 'void*))
(define c-iconv-conv  (jolt-foreign-proc-safe "iconv" '(void* void* void* void* void*) 'size_t))
(define c-iconv-close (jolt-foreign-proc-safe "iconv_close" '(void*) 'int))
(define c-libiconv-open  (jolt-foreign-proc-safe "libiconv_open" '(string string) 'void*))
(define c-libiconv-conv  (jolt-foreign-proc-safe "libiconv" '(void* void* void* void* void*) 'size_t))
(define c-libiconv-close (jolt-foreign-proc-safe "libiconv_close" '(void*) 'int))
(define iconv-size-max (- (expt 2 (* 8 (sa-foreign-sizeof 'size_t))) 1))

;; (open conv close) for every iconv this host has, unprefixed first: where
;; both work the libc's is the process's own.
(define iconv-providers
  (filter (lambda (p) (and (vector-ref p 0) (vector-ref p 1) (vector-ref p 2)))
          (list (vector c-iconv-open c-iconv-conv c-iconv-close)
                (vector c-libiconv-open c-libiconv-conv c-libiconv-close))))

;; Where the JDK's table for a charset is not iconv's, for the characters text is likely
;; to have: the charset's names, the first of them iconv's; the characters the JDK encodes
;; otherwise, with their bytes; and the characters iconv decodes to where the JDK has the
;; other. 5C and 7E are the yen sign and the overline in the Shift_JIS standard, which
;; iconv keeps to; the JDK's is a superset of ASCII. The rest iconv has no code for.
(define charset-jdk-codes
  '((("shift_jis" "sjis" "shift-jis" "ms_kanji" "x-sjis" "csshiftjis")
     ((#\\ #x5C) (#\~ #x7E))
     ((#\xA5 . #\\) (#\x203E . #\~)))
    (("cp932" "windows-31j" "ms932" "windows-932" "cswindows31j")
     ((#\xA5 #x5C) (#\x203E #x7E) (#\xA2 #x81 #x91) (#\xA3 #x81 #x92) (#\xAB #x81 #xE1) (#\xAC #x81 #xCA)
      (#\xAF #x81 #x50) (#\xB5 #x83 #xCA) (#\xB7 #x81 #x45) (#\xB8 #x81 #x43) (#\xBB #x81 #xE2) (#\x3094 #x83 #x94))
     ())
    (("euc-jp" "euc_jp" "eucjp" "eucjis" "x-euc-jp" "x-eucjp" "cseucpkdfmtjapanese")
     ((#\xA5 #x5C) (#\x203E #x7E) (#\xFF5E #x8F #xA2 #xB7))
     ())
    (("gb18030" "gb18030-2022")
     ((#\x20AC #xA2 #xE3))
     ())
    (("macintosh" "macroman" "x-macroman")
     ((#\x7F #x7F))
     ((#\xFFFD . #\x7F)))))
(define (charset-jdk-codes-of name)
  (let ((n (ascii-string-down name)))
    (or (find (lambda (e) (member n (car e))) charset-jdk-codes) (list (list name) '() '()))))
;; The first provider that can name FROM->TO, as (provider . descriptor), or #f
;; when none can. A provider whose open raises is skipped too, not fatal. The
;; descriptor is the caller's to close, with that provider's close.
;; A name no charset can have opens nothing: iconv takes "" for the locale's charset.
(define (iconv-open-cd from to)
  (let loop ((ps (if (and (charset-legal-name? from) (charset-legal-name? to)) iconv-providers '())))
    (and (pair? ps)
         (let ((p (car ps)))
           (guard (e (#t (loop (cdr ps))))
             (let ((cd ((vector-ref p 0) (caar (charset-jdk-codes-of to)) (caar (charset-jdk-codes-of from)))))
               (if (or (= cd iconv-size-max) (= cd 0))
                   (loop (cdr ps))
                   (cons p cd))))))))

(define (iconv-known? name)
  (let ((pcd (iconv-open-cd "UTF-8" name)))
    (and pcd (begin ((vector-ref (car pcd) 2) (cdr pcd)) #t))))

;; Convert bytes between two charsets, or #f if the host cannot. The four
;; iconv arguments are pointers to a cursor pair, so they live in one 32-byte
;; block at offsets 0/8/16/24: in pointer, in remaining, out pointer, out
;; remaining. Worst case a byte grows to four (UTF-32), plus room for a BOM.
(define (iconv-bytes bv from to)
  (let ((r (iconv-convert bv from to))) (and r (car r))))
;; ...as (bytes . exact?), exact? when iconv reported no irreversible
;; conversion. iconv refuses a character its target lacks in one of two ways,
;; and which is the libc's choice: glibc stops with EILSEQ (#f here), Apple's
;; substitutes something of its own -- "gal." for 日 in ISO-8859-2 -- and counts
;; it in its return value (exact? #f). Neither is what the JDK writes, so a
;; caller that cares takes either as "not this way" (charset-encode-iconv).
(define (iconv-convert bv from to)
  (let ((pcd (iconv-open-cd from to)))
    (and pcd
         (let* ((provider (car pcd))
                (cd (cdr pcd))
                (conv (vector-ref provider 1))
                (close (vector-ref provider 2))
                (inlen (bytevector-length bv))
                (outcap (+ 32 (* 4 (max inlen 1))))
                (inbuf (sa-foreign-alloc (max inlen 1)))
                (outbuf (sa-foreign-alloc outcap))
                (cells (sa-foreign-alloc 32))
                (result
                 (guard (e (#t #f))
                   (do ((i 0 (+ i 1))) ((= i inlen))
                     (sa-foreign-set! 'unsigned-8 inbuf i (bytevector-u8-ref bv i)))
                   (sa-foreign-set! 'void* cells 0 inbuf)
                   (sa-foreign-set! 'unsigned-64 cells 8 inlen)
                   (sa-foreign-set! 'void* cells 16 outbuf)
                   (sa-foreign-set! 'unsigned-64 cells 24 outcap)
                   (let ((irreversible (conv cd cells (+ cells 8) (+ cells 16) (+ cells 24))))
                     (and (not (= iconv-size-max irreversible))
                        ;; Then reset the descriptor to its initial state, which
                        ;; POSIX spells as an iconv with a NULL input. A stateful
                        ;; charset holds a mode, and its closing shift back to
                        ;; ASCII is only emitted here — without it
                        ;; (.getBytes "い" "ISO-2022-JP") stops after the
                        ;; character and drops the trailing ESC ( B the JVM
                        ;; writes. Stateless charsets write nothing.
                        (begin (conv cd 0 0 (+ cells 16) (+ cells 24))
                               #t)
                        (let* ((n (- outcap (sa-foreign-ref 'unsigned-64 cells 24)))
                               (out (make-bytevector n)))
                          (do ((i 0 (+ i 1))) ((= i n) (cons out (= irreversible 0)))
                            (bytevector-u8-set! out i (sa-foreign-ref 'unsigned-8 outbuf i)))))))))
           (sa-foreign-free inbuf) (sa-foreign-free outbuf) (sa-foreign-free cells)
           (close cd)
           result))))

(define (unsupported-encoding-throw name)
  (jolt-throw (jolt-host-throwable "java.io.UnsupportedEncodingException" name)))

;; --- incremental decoding, for the charsets that are not UTF-8 or Latin-1 -----
;; A decoder is (step . finish). (step bv lo hi eof?) decodes everything in
;; bv[lo,hi) that can be decoded and answers (values text next): NEXT is where
;; the undecoded tail starts, a sequence that may still be completed by bytes
;; not read yet. With eof? there are none, so the tail is malformed and comes
;; out as U+FFFD. (finish) releases whatever the decoder holds; it may be
;; called more than once.
;;
;; Being incremental is what lets an InputStreamReader in one of these charsets
;; hand back text as it arrives: decoding the whole source on the first read
;; blocked a reader over a pipe or a socket until the writer closed it. The
;; same decoders serve (String. bytes cs), so the two answer alike.
;;
;; The malformed-input rules are the JDK's (sun.nio.cs.UnicodeDecoder and
;; UTF_32Coder): a high surrogate followed by anything but a low one is ONE
;; malformed unit of four bytes; a lone low surrogate, a code point past
;; U+10FFFF, and a short tail at end of input are each one U+FFFD. A UTF-32
;; surrogate code point, which the JDK hands back as a lone char, is U+FFFD
;; here: a Chez string cannot hold one.
;;
;; Chez's own utf16->string and utf32->string already follow those rules
;; (s/prims.ss: a high surrogate and a non-low unit are one U+FFFD over both,
;; a lone low one or an out-of-range unit is one, a short tail at the end is
;; one), so a step hands Chez every byte that is complete and holds back only
;; a tail that later bytes could still complete. It used to scan each unit in
;; Scheme for a malformed one first; that scan cost as much as the decode and
;; made (String. bytes "UTF-32") 4x slower than handing the buffer over.
;; The text of bv[from,to) in the order BIG?. The whole buffer goes over as it
;; is. So does one whose only skipped prefix is a byte-order mark the decoder
;; read at 0: Chez drops a leading mark itself when the order is not
;; mandatory, and it is the same mark, so it cannot pick another order.
;; Anything else is copied out first, as utf16->string takes no range.
(define (jdec-run->string decode bv from to big? marked?)
  (let ((order (if big? (endianness big) (endianness little)))
        (n (bytevector-length bv)))
    (cond ((fx=? from to) "")
          ((and (fx=? from 0) (fx=? to n)) (decode bv order #t))
          ((and marked? (fx=? to n)) (decode bv order #f))
          (else
           (let ((slice (make-bytevector (fx- to from))))
             (bytevector-copy! bv from slice 0 (fx- to from))
             (decode slice order #t))))))

;; UTF-16, UTF-16BE, UTF-16LE. Only "UTF-16" reads a byte-order mark, and only
;; at the start: it picks the order and is dropped. The BE and LE forms hand a
;; leading FEFF back as a character, as the JDK's do.
(define (make-utf16-decoder cs)
  (let ((big? (not (string=? cs "utf-16le")))
        (sniff? (string=? cs "utf-16")))
    (define (high? bv i) (fx=? (fxand (bytevector-u8-ref bv (if big? i (fx+ i 1))) #xFC) #xD8))
    ;; Where the text that is decidable now ends, short of HI: an odd byte is
    ;; held, and so is a high surrogate whose next unit is not here yet. A
    ;; high one followed by another high one is malformed as a PAIR, so
    ;; whether the last high unit waits depends on the parity of the run of
    ;; high units it ends: even, they all pair off among themselves.
    (define (decidable-end bv lo hi)
      (let ((c (fx- hi (fxand (fx- hi lo) 1))))
        (let count ((i c) (k 0))
          (if (and (fx>=? (fx- i 2) lo) (high? bv (fx- i 2)))
              (count (fx- i 2) (fx+ k 1))
              (if (fxodd? k) (fx- c 2) c)))))
    (define (step bv lo hi eof?)
      (define marked? #f)
      (when (and sniff? (or eof? (fx>=? (fx- hi lo) 2)))
        (set! sniff? #f)
        (when (fx>=? (fx- hi lo) 2)
          (let ((a (bytevector-u8-ref bv lo)) (b (bytevector-u8-ref bv (fx+ lo 1))))
            (cond ((and (fx=? a #xFE) (fx=? b #xFF))
                   (set! big? #t) (set! marked? (fx=? lo 0)) (set! lo (fx+ lo 2)))
                  ((and (fx=? a #xFF) (fx=? b #xFE))
                   (set! big? #f) (set! marked? (fx=? lo 0)) (set! lo (fx+ lo 2)))))))
      (if sniff?
          (values "" lo)                                ; the mark is not all here yet
          (let ((end (if eof? hi (decidable-end bv lo hi))))
            (values (jdec-run->string utf16->string bv lo end big? marked?) end))))
    (cons step void)))

;; UTF-32, UTF-32BE, UTF-32LE. Every form drops a leading U+FEFF in its own
;; order; "UTF-32" also reads a little-endian mark as one and switches.
(define (make-utf32-decoder cs)
  (let ((big? (not (string=? cs "utf-32le")))
        (sniff? #t))
    (define (unit bv i)
      (let ((b0 (bytevector-u8-ref bv i)) (b1 (bytevector-u8-ref bv (fx+ i 1)))
            (b2 (bytevector-u8-ref bv (fx+ i 2))) (b3 (bytevector-u8-ref bv (fx+ i 3))))
        (if big?
            (+ (* b0 #x1000000) (fxsll b1 16) (fxsll b2 8) b3)
            (+ (* b3 #x1000000) (fxsll b2 16) (fxsll b1 8) b0))))
    (define (step bv lo hi eof?)
      (define marked? #f)
      (when (and sniff? (or eof? (fx>=? (fx- hi lo) 4)))
        (set! sniff? #f)
        (when (fx>=? (fx- hi lo) 4)
          (cond ((eqv? (unit bv lo) #xFEFF) (set! marked? (fx=? lo 0)) (set! lo (fx+ lo 4)))
                ((and (string=? cs "utf-32")
                      (begin (set! big? #f) (eqv? (unit bv lo) #xFEFF)))
                 (set! marked? (fx=? lo 0)) (set! lo (fx+ lo 4)))
                (else (set! big? (not (string=? cs "utf-32le")))))))
      (if sniff?
          (values "" lo)
          (let ((end (if eof? hi (fx- hi (fxand (fx- hi lo) 3)))))
            (values (jdec-run->string utf32->string bv lo end big? marked?) end))))
    (cons step void)))

;; Everything else through the system iconv, with ONE descriptor for the life
;; of the stream: iconv carries a stateful charset's shift state (ISO-2022-JP)
;; from one call to the next, and stops short of a sequence the input cut off
;; (EINVAL), which is exactly the undecoded tail a step answers. A byte iconv
;; cannot decode (EILSEQ) is one U+FFFD and decoding goes on past it, where
;; the whole-buffer decode raised UnsupportedEncodingException over the lot.
;; The JDK sizes some malformed runs by charset (EUC-JP takes two bytes where
;; this takes one); GBK, Shift_JIS and the windows code pages agree.
(define iconv-E2BIG 7)
(define iconv-EINVAL 22)
(define iconv-EILSEQ (if (eq? (sa-os-family) 'macos) 92 84))
;; A reader dropped without close would keep its descriptor; the guardian hands
;; those back, and they are closed the next time a decoder is opened.
(define iconv-guardian (make-guardian))
(define iconv-guardian-mu (make-mutex))
(define (iconv-state-close! st)
  (when (vector-ref st 1)
    ((vector-ref (vector-ref st 0) 2) (vector-ref st 1))
    (vector-set! st 1 #f)))
(define (iconv-drain!)
  (for-each iconv-state-close!
            (jolt-with-mutex iconv-guardian-mu
              (let loop ((acc '()))
                (let ((st (iconv-guardian)))
                  (if st (loop (cons st acc)) acc))))))
;; The ISO-2022 charsets switch between single- and double-byte runs. When a
;; read ends inside a double-byte character, glibc's iconv stops before it
;; (EINVAL), but Apple's decodes the dangling byte as ASCII and loses the shift
;; state, so the next read comes out wrong. A step on these charsets therefore
;; hands iconv only whole characters and keeps the shift state itself: ESC $ ...
;; (JP) or SO (KR/CN) starts a double-byte run, ESC ( ... or SI ends it, and in
;; one, bytes 0x21-0x7E pair up while a control byte stands alone.
(define (iso2022-family name)
  (let ((n (string-downcase name)))
    (cond ((iconv-name-has? n "2022-jp") 'jp)
          ((or (iconv-name-has? n "2022-kr") (iconv-name-has? n "2022-cn")) 'so)
          (else #f))))
(define (iconv-name-has? s sub)
  (let ((n (string-length s)) (k (string-length sub)))
    (let loop ((i 0))
      (and (<= (+ i k) n)
           (or (string=? (substring s i (+ i k)) sub) (loop (+ i 1)))))))
;; Scan BV[lo,hi) from shift state DOUBLE? (#t inside a double-byte run): the
;; last position that ends a whole character or escape, and the state there.
(define (iso2022-scan family bv lo hi double?)
  (let loop ((i lo) (dbl double?) (safe lo) (safe-dbl double?))
    (if (fx>=? i hi)
        (values safe safe-dbl)
        (let ((b (bytevector-u8-ref bv i)))
          (cond
            ((fx=? b 27)                          ; ESC intermediates* final
             (let esc ((j (fx+ i 1)))
               (cond ((fx>=? j hi) (values safe safe-dbl))
                     ((fx<=? #x20 (bytevector-u8-ref bv j) #x2f) (esc (fx+ j 1)))
                     (else
                      (let ((d (if (and (eq? family 'jp) (fx>? j (fx+ i 1)))
                                   (case (integer->char (bytevector-u8-ref bv (fx+ i 1)))
                                     ((#\$) #t) ((#\() #f) (else dbl))
                                   dbl)))
                        (loop (fx+ j 1) d (fx+ j 1) d))))))
            ((and (eq? family 'so) (fx=? b 14)) (loop (fx+ i 1) #t (fx+ i 1) #t))
            ((and (eq? family 'so) (fx=? b 15)) (loop (fx+ i 1) #f (fx+ i 1) #f))
            ((and dbl (fx<=? #x21 b #x7e))
             (if (fx<? (fx+ i 1) hi)
                 (loop (fx+ i 2) dbl (fx+ i 2) dbl)
                 (values safe safe-dbl)))
            (else
             ;; a newline ends a KR/CN double-byte run
             (let ((d (if (and (eq? family 'so) (fx=? b 10)) #f dbl)))
               (loop (fx+ i 1) d (fx+ i 1) d))))))))
(define (make-iconv-decoder name)
  (iconv-drain!)
  (let ((pcd (iconv-open-cd name "UTF-8")) (swaps (caddr (charset-jdk-codes-of name))))
    (and pcd
         (let ((st (vector (car pcd) (cdr pcd) (iso2022-family name) #f)))
           (jolt-with-mutex iconv-guardian-mu (iconv-guardian st))
           (cons (lambda (bv lo hi eof?)
                   (let-values (((str next) (iconv-step st bv lo hi eof?)))
                     (values (if (null? swaps) str (string-swap-chars! str swaps)) next)))
                 (lambda () (iconv-state-close! st)))))))
;; S, its characters that SWAPS, an alist, has an entry for replaced
(define (string-swap-chars! s swaps)
  (do ((i 0 (fx+ i 1))) ((fx=? i (string-length s)) s)
    (let ((e (assv (string-ref s i) swaps))) (when e (string-set! s i (cdr e))))))
(define (iconv-step st bv lo hi eof?)
  (let ((family (vector-ref st 2)))
    (if (not family)
        (iconv-step* st bv lo hi eof?)
        (let-values (((safe d) (if eof? (values hi #f)
                                   (iso2022-scan family bv lo hi (vector-ref st 3)))))
          (let-values (((str next) (iconv-step* st bv lo safe eof?)))
            ;; the state where iconv stopped, which is SAFE unless it stopped short
            (vector-set! st 3 (if (fx=? next safe) d
                                  (let-values (((p d2) (iso2022-scan family bv lo next (vector-ref st 3)))) d2)))
            (values str next))))))
(define (iconv-step* st bv lo hi eof?)
  (let* ((conv (vector-ref (vector-ref st 0) 1))
         (cd (vector-ref st 1))
         (n (fx- hi lo))
         (outcap (+ 64 (* 4 n)))
         (inbuf (sa-foreign-alloc (max n 1)))
         (outbuf (sa-foreign-alloc outcap))
         (cells (sa-foreign-alloc 32))
         ;; R6RS: the port and the procedure that extracts what it collected
         (acc+ (call-with-values open-bytevector-output-port cons))
         (acc (car acc+)))
    (define (in-left) (sa-foreign-ref 'unsigned-64 cells 8))
    (define (drain-out!)              ; move what iconv wrote into ACC
      (let* ((k (- outcap (sa-foreign-ref 'unsigned-64 cells 24)))
             (chunk (make-bytevector k)))
        (sa-foreign-bytes-ref! outbuf chunk k)
        (put-bytevector acc chunk)
        (sa-foreign-set! 'void* cells 16 outbuf)
        (sa-foreign-set! 'unsigned-64 cells 24 outcap)))
    (define (replace!) (put-bytevector acc #vu8(#xEF #xBF #xBD)))
    (let ((r (dynamic-wind
      jolt-finally-in
      (lambda ()
        (let ((slice (make-bytevector n)))
          (bytevector-copy! bv lo slice 0 n)
          (sa-foreign-bytes-set! inbuf slice n))
        (sa-foreign-set! 'void* cells 0 inbuf)
        (sa-foreign-set! 'unsigned-64 cells 8 n)
        (sa-foreign-set! 'void* cells 16 outbuf)
        (sa-foreign-set! 'unsigned-64 cells 24 outcap)
        (let loop ()
          (if (fx=? (in-left) 0)
              (drain-out!)
              (let-values (((r err) (if cd
                                        (io-call+errno (conv cd cells (+ cells 8) (+ cells 16) (+ cells 24)))
                                        (values iconv-size-max 0))))
                (if (not (= r iconv-size-max))
                    (begin (drain-out!) (loop))
                    (begin
                      (drain-out!)
                      (cond
                        ((= err iconv-E2BIG) (loop))
                        ;; cut off: wait for the rest, unless there is no rest
                        ((and (= err iconv-EINVAL) (not eof?)) #f)
                        ((= err iconv-EINVAL)
                         (replace!)
                         (sa-foreign-set! 'unsigned-64 cells 8 0))
                        ;; EILSEQ, or an errno this host would not give: one
                        ;; replacement for the byte, and on past it
                        (else
                         (replace!)
                         (sa-foreign-set! 'void* cells 0 (+ (sa-foreign-ref 'void* cells 0) 1))
                         (sa-foreign-set! 'unsigned-64 cells 8 (- (in-left) 1))
                         (loop))))))))
        ;; at end of input, back to the initial shift state (a decoder writes
        ;; nothing doing it, but the descriptor is then ready to be closed)
        (when (and eof? cd)
          (conv cd 0 0 (+ cells 16) (+ cells 24))
          (drain-out!))
        (cons (utf8-bytes->string ((cdr acc+)))
              (fx+ lo (fx- n (in-left)))))
      (lambda ()
        (sa-foreign-free inbuf) (sa-foreign-free outbuf) (sa-foreign-free cells)))))
      (values (car r) (cdr r)))))

;; The decoder for canonical charset CS (named NAME by the caller), or #f when
;; the host has none.
(define (make-java-decoder cs name)
  (cond
    ((member cs '("utf-16" "utf-16be" "utf-16le")) (make-utf16-decoder cs))
    ((member cs '("utf-32" "utf-32be" "utf-32le")) (make-utf32-decoder cs))
    (else (make-iconv-decoder name))))
;; All of BV at once, as (String. bytes cs) wants it.
(define (java-decode-all bv cs name)
  (let ((dec (or (make-java-decoder cs name) (unsupported-encoding-throw name))))
    (dynamic-wind
      jolt-finally-in
      (lambda () (let-values (((s next) ((car dec) bv 0 (bytevector-length bv) #t))) s))
      (cdr dec))))

;; --- UTF-8 -> string, the way java.nio's decoder does it ---------------------
;;
;; Chez's utf8->string and Java's CharsetDecoder agree on every well-formed
;; input and disagree on malformed ones, because they disagree about how many
;; BYTES a bad sequence costs. Java replaces per malformed RUN, and the run
;; length is decided by sun.nio.cs.UTF_8's malformedN: an overlong lead is
;; rejected on its own, and the continuation bytes behind it are then each a
;; stray of their own. Chez folds the whole sequence into one replacement.
;;
;;   bytes           Java            Chez
;;   C0 AF           FFFD FFFD       FFFD
;;   E0 80 AF        FFFD FFFD FFFD  FFFD
;;   F0 80 80 AF     FFFD x4         FFFD
;;   F4 90 80 80     FFFD x4         FFFD
;;   EF BB BF        FEFF            (stripped)
;;
;; The last row is not about malformed input at all: Chez treats a leading BOM
;; as a signature and drops it, and Java hands it back as U+FEFF.
;;
;; So (String. bytes) cannot be utf8->string. It also cannot be a transcoded
;; port, which is what slurp-of-a-path uses -- that agrees with Java only on
;; the two-byte row above and is wrong on the other four, and it is twice the
;; cost besides (8.1MB x20: utf8->string 889ms, bytevector->string 1733ms).
;;
;; utf8-bytes->string is therefore Chez's decoder behind a GUARD. Well-formed
;; input with no leading BOM is exactly the case where the two cannot disagree,
;; so it goes to utf8->string; anything else is re-decoded by the hand-written
;; Java model below. Decoding by hand instead would cost as much again as the C
;; decoder does (968ms over its 889ms, on the same 8.1MB x20); the guard is a
;; small part of that on ASCII.
(define (%utf8-cont? b) (fx=? (fxand b #xC0) #x80))

;; #t when Chez's decoder and Java's cannot differ on bv: strictly well-formed
;; UTF-8, and no BOM for Chez to swallow.
(define (%utf8-java-plain? bv)
  (define-syntax u32 (syntax-rules () ((_ at) (sa-ubytevector-u32-ref bv at 'little))))
  (let* ((n (bytevector-length bv))
         (n4 (fx- n 4))
         (n16 (fx- n 16)))
    (and (not (and (fx>=? n 3)
                   (fx=? (bytevector-u8-ref bv 0) #xEF)
                   (fx=? (bytevector-u8-ref bv 1) #xBB)
                   (fx=? (bytevector-u8-ref bv 2) #xBF)))
         (let loop ((i 0))
           ;; ASCII runs dominate real payloads, so clear four bytes per step,
           ;; and sixteen once a run is under way: no high bit anywhere in the
           ;; words means that many plain characters. The loads are unchecked:
           ;; i is an index in range, and each step tests its last byte against
           ;; n before it reads. Checked u32 loads are library calls at the
           ;; level the runtime builds at, a third to a half the cost of the
           ;; decode this guards.
           (let skip ((i i))
             (cond
               ((and (fx<=? i n4) (fx=? (fxand (u32 i) #x80808080) 0))
                (let run ((i (fx+ i 4)))
                  (if (and (fx<=? i n16)
                           (fx=? (fxand (fxior (u32 i) (u32 (fx+ i 4))
                                               (u32 (fx+ i 8)) (u32 (fx+ i 12)))
                                        #x80808080)
                                 0))
                      (run (fx+ i 16))
                      (skip i))))
               ((fx>=? i n) #t)
               (else
                (let ((b1 (bytevector-u8-ref bv i)))
                  (cond
                    ((fx<? b1 #x80) (loop (fx+ i 1)))
                    ;; C0/C1 are overlong two-byte leads and never well-formed
                    ((and (fx>=? b1 #xC2) (fx<=? b1 #xDF))
                     (and (fx<? (fx+ i 1) n)
                          (%utf8-cont? (bytevector-u8-ref bv (fx+ i 1)))
                          (loop (fx+ i 2))))
                    ((and (fx>=? b1 #xE0) (fx<=? b1 #xEF))
                     (and (fx<? (fx+ i 2) n)
                          (let ((b2 (bytevector-u8-ref bv (fx+ i 1))))
                            (and (%utf8-cont? b2)
                                 (not (and (fx=? b1 #xE0) (fx<? b2 #xA0)))   ; overlong
                                 (not (and (fx=? b1 #xED) (fx>? b2 #x9F)))   ; surrogate
                                 (%utf8-cont? (bytevector-u8-ref bv (fx+ i 2)))
                                 (loop (fx+ i 3))))))
                    ((and (fx>=? b1 #xF0) (fx<=? b1 #xF4))
                     (and (fx<? (fx+ i 3) n)
                          (let ((b2 (bytevector-u8-ref bv (fx+ i 1))))
                            (and (%utf8-cont? b2)
                                 (not (and (fx=? b1 #xF0) (fx<? b2 #x90)))   ; overlong
                                 (not (and (fx=? b1 #xF4) (fx>? b2 #x8F)))   ; > U+10FFFF
                                 (%utf8-cont? (bytevector-u8-ref bv (fx+ i 2)))
                                 (%utf8-cont? (bytevector-u8-ref bv (fx+ i 3)))
                                 (loop (fx+ i 4))))))
                    (else #f))))))))))

;; sun.nio.cs.UTF_8's decode loop, one sequence at a time.
;;
;; Decodes the sequence at I and answers two values: its code point (#xFFFD for
;; a malformed one) and the index just past what Java would have CONSUMED for
;; it. N bounds the bytes available, and MORE? says whether bytes beyond N may
;; still arrive -- a streaming reader passes #t and gets (values #f i) when the
;; sequence is cut off at the buffer edge, meaning "refill and ask again". With
;; MORE? #f, N is end of input: an incomplete but VALID prefix there is one
;; replacement for the whole remainder, because Java's decoder underflows and
;; the flush replaces once.
;;
;; Both the whole-buffer decoder below and the streaming port that java/
;; io-streams.ss hands every Reader run on this, so the two cannot drift.
(define %utf8-replacement #xFFFD)
(define (%utf8-java-step bv i n more?)
  (let ((b1 (bytevector-u8-ref bv i)))
    (cond
      ((fx<? b1 #x80) (values b1 (fx+ i 1)))
      ;; C0/C1 are overlong leads; they fall to the stray arm at the bottom
      ((and (fx>=? b1 #xC2) (fx<=? b1 #xDF))
       (if (fx>=? (fx+ i 1) n)
           (if more? (values #f i) (values %utf8-replacement n))
           (let ((b2 (bytevector-u8-ref bv (fx+ i 1))))
             (if (%utf8-cont? b2)
                 (values (fxior (fxsll (fxand b1 #x1F) 6) (fxand b2 #x3F)) (fx+ i 2))
                 (values %utf8-replacement (fx+ i 1))))))
      ((and (fx>=? b1 #xE0) (fx<=? b1 #xEF))
       (if (fx>=? (fx+ i 1) n)
           (if more? (values #f i) (values %utf8-replacement n))
           (let* ((b2 (bytevector-u8-ref bv (fx+ i 1)))
                  ;; isMalformed3_2: the lead is already wrong on its own, so
                  ;; Java consumes ONE byte and the rest become strays
                  (lead-bad? (or (and (fx=? b1 #xE0) (fx=? (fxand b2 #xE0) #x80))
                                 (not (%utf8-cont? b2)))))
             (cond
               (lead-bad? (values %utf8-replacement (fx+ i 1)))
               ((fx>=? (fx+ i 2) n)
                (if more? (values #f i) (values %utf8-replacement n)))
               (else
                (let ((b3 (bytevector-u8-ref bv (fx+ i 2))))
                  (if (not (%utf8-cont? b3))
                      (values %utf8-replacement (fx+ i 2))
                      (let ((c (fxior (fxsll (fxand b1 #x0F) 12)
                                      (fxsll (fxand b2 #x3F) 6)
                                      (fxand b3 #x3F))))
                        ;; a surrogate is malformedForLength(3) -- one
                        ;; replacement for all three bytes, unlike the overlong
                        ;; above, which costs one per byte
                        (if (and (fx>=? c #xD800) (fx<=? c #xDFFF))
                            (values %utf8-replacement (fx+ i 3))
                            (values c (fx+ i 3)))))))))))
      ;; Java's four-byte arm is F0..F7; F5..F7 always fail the lead test
      ((and (fx>=? b1 #xF0) (fx<=? b1 #xF7))
       (if (fx>=? (fx+ i 1) n)
           (if more? (values #f i) (values %utf8-replacement n))
           (let* ((b2 (bytevector-u8-ref bv (fx+ i 1)))
                  (lead-bad? (or (fx>? b1 #xF4)
                                 (and (fx=? b1 #xF0) (or (fx<? b2 #x90) (fx>? b2 #xBF)))
                                 (and (fx=? b1 #xF4) (not (fx=? (fxand b2 #xF0) #x80)))
                                 (not (%utf8-cont? b2)))))
             (cond
               (lead-bad? (values %utf8-replacement (fx+ i 1)))
               ((fx>=? (fx+ i 2) n)
                (if more? (values #f i) (values %utf8-replacement n)))
               ((not (%utf8-cont? (bytevector-u8-ref bv (fx+ i 2))))
                (values %utf8-replacement (fx+ i 2)))
               ((fx>=? (fx+ i 3) n)
                (if more? (values #f i) (values %utf8-replacement n)))
               ((not (%utf8-cont? (bytevector-u8-ref bv (fx+ i 3))))
                (values %utf8-replacement (fx+ i 3)))
               (else
                (values (fxior (fxsll (fxand b1 #x07) 18)
                               (fxsll (fxand b2 #x3F) 12)
                               (fxsll (fxand (bytevector-u8-ref bv (fx+ i 2)) #x3F) 6)
                               (fxand (bytevector-u8-ref bv (fx+ i 3)) #x3F))
                        (fx+ i 4)))))))
      ;; 80..BF (a stray continuation), C0/C1, F8..FF
      (else (values %utf8-replacement (fx+ i 1))))))

;; The whole-buffer decoder: only reached for input %utf8-java-plain? turned
;; down, so it is never on a hot path.
(define (utf8->string/java bv)
  (let* ((n (bytevector-length bv))
         (out (make-string n)))          ; one char per byte is the upper bound
    (let loop ((i 0) (o 0))
      (if (fx>=? i n)
          (if (fx=? o n) out (substring out 0 o))
          (let-values (((c next) (%utf8-java-step bv i n #f)))
            (string-set! out o (integer->char c))
            (loop next (fx+ o 1)))))))

;; Decode UTF-8 bytes the way the JVM does. Shared by decode-bytevector
;; (String., slurp of a byte source, the CharsetDecoder) -- anything that turns
;; a whole byte buffer into text.
(define (utf8-bytes->string bv)
  (if (%utf8-java-plain? bv)
      (utf8->string bv)
      (utf8->string/java bv)))

;; Encode a string to bytes (a bytevector) under a named charset. UTF-8 default;
;; ISO-8859-1/US-ASCII are one byte per char; UTF-16/UTF-32 via Chez's codecs
;; (plain "UTF-16" emits a big-endian BOM then BE, matching the JVM); anything
;; else through iconv. Names are canonicalized first, so any JVM alias works.
;; Shared by .getBytes and decode-bytevector (String.).
(define (charset-encode-bv s csname)
  ;; through charset-canonical-down (host-static-classes.ss), so every JVM alias
  ;; the Charset table knows resolves here too — (.getBytes s "l1") used to fall
  ;; past this cond's partial list and silently return UTF-8 bytes.
  (let ((name (charset-arg-name csname)))
    (let ((cs (charset-canonical-down name)))
      (cond
        ((string=? cs "utf-8") (string->utf8 s))
        ;; one byte per char, and a char the charset cannot hold is the JVM
        ;; encoder's replacement byte, `?`. Masking the code point to its low
        ;; byte wrote some other character: (.getBytes "€" "ISO-8859-1") was
        ;; [-84], the low byte of U+20AC, where the JVM answers [63].
        ((member cs '("iso-8859-1" "us-ascii"))
         (let* ((n (string-length s)) (bv (make-bytevector n))
                (top (if (string=? cs "us-ascii") 127 255)))
           (do ((i 0 (+ i 1))) ((= i n) bv)
             (let ((c (char->integer (string-ref s i))))
               (bytevector-u8-set! bv i (if (fx<=? c top) c 63))))))
        ((string=? cs "utf-16be") (string->utf16 s (endianness big)))
        ((string=? cs "utf-16le") (string->utf16 s (endianness little)))
        ;; the mark stands before text, so no text has none
        ((string=? cs "utf-16")
         (let* ((be (string->utf16 s (endianness big))) (n (bytevector-length be)))
           (if (fx=? n 0)
               be
               (let ((bv (make-bytevector (+ n 2))))
                 (bytevector-u8-set! bv 0 #xfe) (bytevector-u8-set! bv 1 #xff)
                 (bytevector-copy! be 0 bv 2 n) bv))))
        ((or (string=? cs "utf-32be") (string=? cs "utf-32"))
         (string->utf32 s (endianness big)))
        ((string=? cs "utf-32le") (string->utf32 s (endianness little)))
        (else (charset-encode-iconv s name
                                    (lambda (c) (or (iconv-bytes (string->utf8 "?") "UTF-8" name)
                                                    (bytevector 63)))))))))
;; S in an iconv charset. One conversion when every character maps, which is
;; nearly always; otherwise each character on its own, and UNMAPPABLE (a
;; procedure of the character) answers the bytes for one that does not -- the
;; charset's replacement for String.getBytes, a raise for a reporting encoder.
;; Apple's iconv also substitutes a letter like the one it lacks, or a spelling
;; ("gal." for 日), and still reports the conversion exact, so what it wrote is
;; read back and compared. It never does so to ASCII.
(define iconv-substitutes? (eq? (sa-os-family) 'macos))
(define (ascii-string? s)
  (let ((n (string-length s)))
    (let loop ((i 0)) (or (fx=? i n) (and (char<? (string-ref s i) #\x80) (loop (fx+ i 1)))))))
(define (iconv-exact-bytes s name)
  (let* ((u (string->utf8 s)) (r (iconv-convert u "UTF-8" name)))
    (and r (cdr r)
         (or (not iconv-substitutes?)
             (ascii-string? s)
             (let ((back (iconv-convert (car r) name "UTF-8")))
               (and back (bytevector=? (car back) u))))
         (car r))))
(define (charset-encode-iconv s name unmappable)
  (let* ((own (cadr (charset-jdk-codes-of name)))
         (n (string-length s))
         (next-own (lambda (i) (let loop ((i i)) (if (or (fx=? i n) (assv (string-ref s i) own)) i (loop (fx+ i 1)))))))
    (if (or (null? own) (fx=? (next-own 0) n))
        (charset-encode-iconv-run s name unmappable)
        (let-values (((out extract) (open-bytevector-output-port)))
          (unless (iconv-known? name) (unsupported-encoding-throw name))
          (let loop ((from 0))
            (let ((i (next-own from)))
              (when (fx<? from i)
                (put-bytevector out (charset-encode-iconv-run (substring s from i) name unmappable)))
              (when (fx<? i n)
                (for-each (lambda (b) (put-u8 out b)) (cdr (assv (string-ref s i) own)))
                (loop (fx+ i 1)))))
          (extract)))))
(define (charset-encode-iconv-run s name unmappable)
  (cond
    ((iconv-exact-bytes s name))
    ((not (iconv-known? name)) (unsupported-encoding-throw name))
    (else
     (let-values (((out extract) (open-bytevector-output-port)))
       (string-for-each
        (lambda (c) (put-bytevector out (or (iconv-exact-bytes (string c) name) (unmappable c))))
        s)
       (extract)))))
(define (iconv-can-encode? s name)
  (call/cc (lambda (k) (charset-encode-iconv s name (lambda (c) (k #f))) #t)))

;; (Object.hashCode parity — jolt-s32, java-string-hash, java-symbol-hash — lives
;; in natives-misc.ss: records-dispatch.ss's keyword/symbol .hashCode arms read
;; it too, and that file is shared with the Gambit boot where this one is not.)

;; --- String methods as named natives -----------------------------------------
;; The back end's string-direct-emit (backend_scheme.clj) open-codes a `.method`
;; call whose receiver is PROVEN a string, and jolt-string-method below dispatches
;; the same call when it is not. Every method whose body is more than a single
;; Chez form gets its native here so those two paths are the SAME code rather than
;; two transcriptions of it — a divergence between them would show up only on the
;; hinted path, which is exactly where nobody looks.
;;
;; The `jolt-` prefix is load-bearing: munge-name (backend_scheme.clj) prefixes any
;; user local whose name starts with "jolt-", so a bare emitted head with it can
;; never be shadowed by a local, and the name needs no entry in rt-emitted-names.
(define (jolt-str-equals? s o) (and (string? o) (string=? s o)))
;; toUpperCase / toLowerCase of a Locale. Case mapping is the Unicode default in
;; every language but Turkish and Azeri, whose i and I are two letters each,
;; dotted and dotless. (The JDK also special-cases Lithuanian's accented i and j;
;; jolt maps those by the default.) Reading a Locale's language renders it (core
;; has no Locale class, RFC 0008), so the answer for the last one is kept:
;; callers pass one constant, Locale/US or ROOT. The pair is replaced whole, so
;; a thread racing another reads one or the other.
(define last-case-locale (cons (list 'none) #f))
(define locale-class-sym (jolt-symbol #f "java.util.Locale"))
(define (turkic-locale? l)
  (let ((c last-case-locale))
    (if (eq? (car c) l) (cdr c) (turkic-locale-miss l))))
(define (turkic-locale-miss l)
  (cond ((jolt-nil? l) (throw-jvm 'NullPointerException jolt-nil))
        ((not (jolt-truthy? (instance-check locale-class-sym l)))
         (jolt-reflect-cast-fail l "java.util.Locale")))
  (let* ((k (jolt-locale-key l))
         (t (and (fx>=? (string-length k) 2)
                 (or (fx=? (string-length k) 2) (char=? (string-ref k 2) #\-))
                 (member (substring k 0 2) '("tr" "az"))
                 #t)))
    (set! last-case-locale (jolt-published (cons l t)))
    t))
(define (jolt-str-upcase-in s l)
  (if (turkic-locale? l)
      (string-upcase (list->string (map (lambda (c) (if (char=? c #\i) #\x130 c)) (string->list s))))
      (string-upcase s)))
(define (jolt-str-downcase-in s l)
  (if (turkic-locale? l) (turkic-downcase s) (string-downcase s)))
;; I is the dotless letter unless a combining dot above follows it, which it
;; absorbs; marks that do not sit above (U+0315..U+033C, the whole run) may
;; stand between the two.
(define (turkic-downcase s)
  (let ((n (string-length s)))
    (define (dot-after i)
      (let loop ((j (fx+ i 1)))
        (and (fx<? j n)
             (let ((c (string-ref s j)))
               (cond ((char=? c #\x307) j)
                     ((char<=? #\x315 c #\x33C) (loop (fx+ j 1)))
                     (else #f))))))
    (let loop ((i 0) (dot #f) (acc '()))
      (if (fx=? i n)
          (string-downcase (list->string (reverse acc)))
          (let ((c (string-ref s i)))
            (cond ((eqv? i dot) (loop (fx+ i 1) #f acc))
                  ((char=? c #\x130) (loop (fx+ i 1) dot (cons #\i acc)))
                  ((char=? c #\I)
                   (let ((d (dot-after i)))
                     (loop (fx+ i 1) d (cons (if d #\i #\x131) acc))))
                  (else (loop (fx+ i 1) dot (cons c acc)))))))))
;; Thin wrappers over the jvm-string-* fold, NOT second implementations. Java's
;; ignore-case comparison is a per-character upper-then-lower fold and its
;; compareTo answers a character DIFFERENCE, not a sign — a downcase-and-sign
;; transcription disagrees on "É"/"é", on dotless i, and on every magnitude
;; ((.compareTo "a" "c") is -2, not -1). One implementation, reached from both the
;; generic dispatch above and the proven-receiver emission, is the only way the
;; two paths cannot drift.
(define (jolt-str-equals-ci? s o)
  (and (not (jolt-nil? o)) (jvm-string-ci=? s (jolt-need-str o))))
;; String.regionMatches, both overloads. The JDK's bounds test, then a compare in
;; place: no copy of either region, and a negative len matches (no char can
;; differ), as on the JVM. The 5-arg form leads with ignoreCase.
(define (jolt-str-region-matches s ic? toff other ooff len)
  ;; let*: converted in argument order, so a bad argument fails as it always did
  (let* ((toff (jolt->idx toff)) (other (jolt-need-str other))
         (ooff (jolt->idx ooff)) (len (jolt->idx len)))
    (and (fx>=? toff 0) (fx>=? ooff 0)
         (fx<=? toff (fx- (string-length s) len))
         (fx<=? ooff (fx- (string-length other) len))
         (let loop ((k 0))
           (or (fx>=? k len)
               (let ((ca (string-ref s (fx+ toff k)))
                     (cb (string-ref other (fx+ ooff k))))
                 (and (if ic? (fx=? 0 (jvm-char-ci-diff ca cb)) (char=? ca cb))
                      (loop (fx+ k 1)))))))))
(define (jolt-str-region-matches4 s toff other ooff len)
  (jolt-str-region-matches s #f toff other ooff len))
(define (jolt-str-region-matches5 s ic toff other ooff len)
  ;; a non-boolean first arg takes the generic dispatch's 4-arg reading, so a
  ;; proven receiver fails the way an unproven one does
  (if (boolean? ic)
      (jolt-str-region-matches s ic toff other ooff len)
      (jolt-str-region-matches s #f ic toff other ooff)))
;; String.compareTo(String): another class is refused by the reflector's cast,
;; since a resolved call casts the argument before it gets here (records-interop.ss
;; jolt-checkcast); nil is the method's own NullPointerException.
(define (jolt-str-compare s o)
  (jvm-string-compare s (if (string? o) o (jolt-compare-to-fail o "java.lang.String"))))
(define (jolt-str-compare-ci s o)
  (jvm-string-ci-compare s (jolt-need-str o)))
(define (jolt-str-blank? s)
  (let blank ((i 0))
    (cond ((fx=? i (string-length s)) #t)
          ((java-whitespace? (string-ref s i)) (blank (fx+ i 1)))
          (else #f))))
(define (jolt-str-code-point-at s i)
  (let ((i (jolt->idx i)) (n (string-length s)))
    (unless (and (fixnum? i) (fx>=? i 0) (fx<? i n)) (char-index-oob i n))
    (char->integer (string-ref s i))))
(define (jolt-str-last-index-of s needle)
  (if (str-unmatchable-code? needle) -1 (str-last-index-of s (str-needle needle))))
(define (jolt-str-strip s left? right?) (str-strip s left? right?))
(define (jolt-str-to-char-array s) (na-char-array s))

;; --- lines, and the methods of JDK 12 to 21 over them -------------------------
;; String.lines: the pieces between line terminators (\n, \r or \r\n), with no
;; empty one after a final terminator.
(define (string-lines s)
  (let ((n (string-length s)))
    (let loop ((start 0) (acc '()))
      (let ((i (line-end-in s start n)))
        (cond
          (i (loop (fx+ i (if (crlf-at? s i) 2 1)) (cons (substring s start i) acc)))
          (else (reverse (if (fx=? start n) acc (cons (substring s start n) acc)))))))))
;; Where the line that starts at START ends, its terminator's index, or #f when there is
;; none before END.
(define (line-end-in s start end)
  (let loop ((i start))
    (cond ((fx>=? i end) #f)
          ((let ((c (string-ref s i))) (or (char=? c #\newline) (char=? c #\return))) i)
          (else (loop (fx+ i 1))))))
(define (crlf-at? s i)
  (and (char=? (string-ref s i) #\return) (fx<? (fx+ i 1) (string-length s))
       (char=? (string-ref s (fx+ i 1)) #\newline)))
(define (line-indent line) (fx- (string-length line) (string-length (str-triml line))))
(define (line-outdent line k)            ; without its first K whitespace characters, or all
  (substring line (fxmin k (line-indent line)) (string-length line)))
(define (jolt-str-indent s n)
  (let ((n (jolt->idx n)))
    (if (string=? s "")
        ""
        (string-append
          (str-join-strs (map (lambda (line)
                                (if (fx<? n 0)
                                    (line-outdent line (fx- n))
                                    (string-append (make-string n #\space) line)))
                              (string-lines s))
                         "\n")
          "\n"))))
;; stripIndent cuts what every line is indented by, and what stands behind each one.
;; Blank lines do not count, the last one excepted; a text that ends its last line
;; is cut by nothing.
(define (jolt-str-strip-indent s)
  (let* ((n (string-length s))
         (ended? (and (fx>? n 0) (memv (string-ref s (fx- n 1)) '(#\newline #\return))))
         (lines (string-lines s))
         (cut (let loop ((ls lines) (cut (if ended? 0 n)))
                (if (null? ls)
                    cut
                    (let ((k (line-indent (car ls))))
                      (loop (cdr ls)
                            (if (and (fx=? k (string-length (car ls))) (pair? (cdr ls))) cut (fxmin cut k))))))))
    (string-append (str-join-strs (map (lambda (line) (line-outdent (str-trimr line) cut)) lines) "\n")
                   (if ended? "\n" ""))))
;; translateEscapes: the escapes of a string literal, \ooo up to \377 and a backslash
;; before a line terminator, which joins the lines, among them.
(define string-escape-chars
  '((#\b . #\backspace) (#\f . #\page) (#\n . #\newline) (#\r . #\return) (#\s . #\space)
    (#\t . #\tab) (#\' . #\') (#\" . #\") (#\\ . #\\)))
(define (jolt-str-translate-escapes s)
  (let ((n (string-length s)) (out (open-output-string)))
    (define (at i) (if (fx<? i n) (string-ref s i) #\nul))
    (define (copy i)
      (cond ((fx>=? i n) (get-output-string out))
            ((char=? (at i) #\\) (escape (fx+ i 1) (at (fx+ i 1))))
            (else (write-char (at i) out) (copy (fx+ i 1)))))
    (define (octal i end code)
      (if (and (fx<? i end) (char<=? #\0 (at i) #\7))
          (octal (fx+ i 1) end (fx+ (fx* 8 code) (char->digit (at i))))
          (begin (write-char (integer->char code) out) (copy i))))
    (define (char->digit c) (fx- (char->integer c) 48))
    (define (escape i c)
      (cond
        ((assv c string-escape-chars) => (lambda (e) (write-char (cdr e) out) (copy (fx+ i 1))))
        ((char<=? #\0 c #\7) (octal i (fxmin n (fx+ i (if (char<=? c #\3) 3 2))) 0))
        ((char=? c #\newline) (copy (fx+ i 1)))
        ((char=? c #\return) (copy (fx+ i (if (crlf-at? s i) 2 1))))
        (else (throw-jvm 'IllegalArgumentException
                (jvm-format-string "Invalid escape sequence: \\%c \\\\u%04X"
                                   (list c (char->integer c)))))))
    (copy 0)))
;; indexOf(needle, begin, end): the search reads no further than END
(define (jolt-str-index-within s needle b e)
  (jvm-range-check 'StringIndexOutOfBoundsException (string-length s) b e)
  (let ((i (str-index-of-any (substring s b e) needle 0)))
    (if (fx<? i 0) i (fx+ i b))))
(define (jolt-str-substring-from s start) (jolt-substr s (jolt->idx start) (string-length s)))
;; T, the receiver of a compiled call of METHOD of CLASS (symbols) with ARGS, is none:
;; the JVM's cast of the receiver refuses a value of another class, and the call nil.
;; LOCAL is what the program calls T.
(define (jolt-receiver-fail t class method local . args)
  (let ((local (class-munge-name (srcreg-strip-il local))))
    (jolt-cast-throw t (symbol->string class)
      (if (eq? method 'sym)   ; Keyword's field
          (string-append "Cannot read field \"sym\" because \"" local "\" is null")
          (jolt-null-invoke (jvm-method-text (symbol->string class) (symbol->string method) args) local)))))
;; A method as such a message has it, "String.indexOf(String, int)": the JDK leaves out
;; the package of String and Object. The parameters are the signature table's, or below.
(define (jvm-method-text cls m args)
  (define (short c)
    (cond ((string=? c "java.lang.String") "String") ((string=? c "java.lang.Object") "Object") (else c)))
  (let* ((sig (method-sig-pick cls m #f (apply jolt-vector (map jolt-class-name args))))
         (ps (if (vector? sig) (map short (vector-ref sig 2)) (string-method-params m args))))
    (string-append (short cls) "." m "("
                   (if (null? ps) "" (fold-left (lambda (s p) (string-append s ", " p)) (car ps) (cdr ps)))
                   ")")))
;; The methods called directly that the signature table does not list, since a call of
;; one casts no argument, each with its parameters.
(define string-methods-params
  '(("charAt" "int") ("codePointAt" "int") ("codePointBefore" "int") ("codePointCount" "int" "int")
    ("compareToIgnoreCase" "String") ("contains" "java.lang.CharSequence")
    ("contentEquals" "java.lang.CharSequence") ("endsWith" "String") ("equals" "Object")
    ("equalsIgnoreCase" "String") ("formatted" "Object[]") ("getBytes" "String")
    ("getChars" "int" "int" "char[]" "int") ("indexOf" "String") ("indexOf" "String" "int")
    ("lastIndexOf" "String") ("lastIndexOf" "String" "int") ("matches" "String")
    ("offsetByCodePoints" "int" "int") ("regionMatches" "int" "String" "int" "int")
    ("regionMatches" "boolean" "int" "String" "int" "int") ("repeat" "int")
    ("replace" "java.lang.CharSequence" "java.lang.CharSequence") ("replaceAll" "String" "String")
    ("replaceFirst" "String" "String") ("split" "String") ("split" "String" "int")
    ("startsWith" "String") ("startsWith" "String" "int") ("subSequence" "int" "int")
    ("substring" "int") ("substring" "int" "int") ("toLowerCase" "java.util.Locale")
    ("toUpperCase" "java.util.Locale")))
(define (string-method-params m args)
  (let ((row (find (lambda (row) (and (string=? (car row) m) (fx=? (length (cdr row)) (length args))))
                   string-methods-params)))
    (cond ((not row) '())
          ;; indexOf and lastIndexOf take a code point too
          ((and (pair? args) (number? (car args)) (string=? (cadr row) "String")) (cons "int" (cddr row)))
          (else (cdr row)))))
;; String.intern: one canonical object per content, the JVM's string pool. An
;; ephemeron table, because the entry's value is its own key and an ordinary
;; weak table would keep every interned string alive through that value. Lookup
;; is unlocked and the insert re-checks under the lock, the double-check the
;; symbol-string pool (values.ss) uses for the same reason.
;;
;; Once an interned string is collected its entry's key reads #!bwp, and a later
;; lookup or resize hands that to the table's procedures, so both take any key:
;; the bare string=? threw on the first intern to land in such a bucket.
(define (str-intern-hash s) (if (string? s) (string-hash s) 0))
(define (str-intern=? a b) (and (string? a) (string? b) (string=? a b)))
(define jolt-str-intern-pool (make-ephemeron-hashtable str-intern-hash str-intern=?))
(define jolt-str-intern-mu (make-mutex))
(define (jolt-str-intern s)
  (or (hashtable-ref jolt-str-intern-pool s #f)
      (jolt-with-mutex jolt-str-intern-mu
        (or (hashtable-ref jolt-str-intern-pool s #f)
            (begin (hashtable-set! jolt-str-intern-pool s s) s)))))
(define (jolt-str-get-bytes s cs) (na-byte-array (charset-encode-bv s cs)))
(define (jolt-str-matches? s pat) (if (irregex-match (str-irx pat) s) #t #f))
(define (jolt-str-replace-all s pat repl) (re-replace (str-irx pat) s repl #t))
(define (jolt-str-replace-first s pat repl)
  (re-replace (str-irx pat) s (replacement-given repl) #f))
;; re-split, not irregex-split: irregex-split collapses an empty field, so
;; ("a::b" ":") came back ("a" "b") where the JVM gives ("a" "" "b").
;; `limit` arrives raw from the direct-emit path (the JVM's 2-arg overload) and
;; already normalized from split-limit-arg on the dispatch path; normalizing here
;; is idempotent, so both callers can hand over whatever they hold.
(define (jolt-str-split s pat limit)
  (jvm-split-array (str-irx pat) s (if (number? limit) (jolt-int-cast limit) 0)))
(define (jolt-str-sub-sequence s from to) (jolt-substr s (jolt->idx from) (jolt->idx to)))
(define (jolt-str-simple-name s)
  (let ((i (str-last-index-of s "."))) (if (>= i 0) (substring s (+ i 1) (string-length s)) s)))

;; --- lattice-proven clojure.core calls ---------------------------------------
;; The back end lowers (count s) / (str a b) to these when the collection lattice
;; proved every operand a string (jolt.passes.types str-prim-op).
;;
;; They tolerate NIL, and that is the whole reason they exist rather than
;; string-length / string-append being emitted directly. A :str type can come from
;; a DECLARED ^String hint, and a hint is not a nil proof — people write ^String on
;; a parameter that may be nil — while (count nil) is 0 and (str nil) is "" in
;; Clojure, which is load-bearing in real code. The nil test costs one branch
;; against the four failed type tests jolt-count runs before its string? arm, and
;; against a var-deref plus jolt-invoke plus str's own render loop.
;;
;; This mirrors the :nilable rule on the struct path: where nil is possible, keep
;; the nil-safe form. A LYING hint (a non-string, non-nil receiver) fails here, the
;; same contract every other hint-directed path has.
(define (jolt-str-count s) (if (jolt-nil? s) 0 (string-length s)))
(define (jolt-str-nil->empty x) (if (jolt-nil? x) "" x))
(define (jolt-str-cat2 a b)
  (string-append (jolt-str-nil->empty a) (jolt-str-nil->empty b)))
(define (jolt-str-cat3 a b c)
  (string-append (jolt-str-nil->empty a) (jolt-str-nil->empty b) (jolt-str-nil->empty c)))

;; The arities String's methods actually have, as a bitmask per name (bit N set =
;; N arguments), and the reason it is a table and not a check inside each arm: the
;; cond below reads its arguments POSITIONALLY, so an extra trailing one was never
;; looked at and (.length "abc" 1) answered 3 where the JVM raises "No matching
;; method length found taking 1 args". One check at entry cannot be forgotten by
;; an arm; the arm that forgets is the one that never gets written.
;;
;; A name with no entry is unchecked, which is the behaviour every name had before
;; this table existed — a method added to the cond without one is no worse off than
;; it was, and the pairing is one screen away.
;; Names accepted by the shared string receiver on behalf of another dispatch
;; owner. They remain in the arity table, but the API inventory attributes them
;; to Class or Throwable rather than presenting them as String methods.
(define jolt-string-delegated-method-arities
  '(("getMessage" 0) ("getLocalizedMessage" 0) ("getName" 0)
    ("getCanonicalName" 0) ("getSimpleName" 0) ("isArray" 0)))

(define jolt-string-method-arities
  (let ((h (make-hashtable string-hash string=?))
        (mask (lambda (ns) (fold-left (lambda (m n) (bitwise-ior m (bitwise-arithmetic-shift-left 1 n))) 0 ns))))
    (for-each (lambda (e) (hashtable-set! h (car e) (mask (cdr e))))
      (append
        '(("length" 0) ("charAt" 1) ("toString" 0) ("indexOf" 1 2 3) ("startsWith" 1 2)
          ("hashCode" 0) ("toLowerCase" 0 1) ("toUpperCase" 0 1) ("trim" 0)
          ("isEmpty" 0) ("isBlank" 0) ("repeat" 1) ("formatted" 1) ("codePointAt" 1)
          ("codePointBefore" 1) ("codePointCount" 2) ("offsetByCodePoints" 2)
          ("chars" 0) ("codePoints" 0) ("lines" 0)
          ("substring" 1 2) ("lastIndexOf" 1 2) ("endsWith" 1) ("contains" 1)
          ("concat" 1) ("replace" 2) ("equalsIgnoreCase" 1) ("compareTo" 1)
          ("compareToIgnoreCase" 1) ("contentEquals" 1) ("regionMatches" 4 5)
          ("toCharArray" 0) ("strip" 0) ("stripLeading" 0) ("stripTrailing" 0)
          ("indent" 1) ("stripIndent" 0) ("translateEscapes" 0) ("transform" 1)
          ("getBytes" 0 1) ("matches" 1) ("replaceAll" 2) ("replaceFirst" 2)
          ("split" 1 2) ("splitWithDelimiters" 2) ("equals" 1) ("intern" 0) ("getChars" 4) ("subSequence" 2))
        jolt-string-delegated-method-arities))
    h))

(define (jolt-string-method method s rest)
  ;; Arity first, and only for a call that HAS arguments: too few is already the
  ;; JVM's miss through `arg` below, and the zero-argument calls (length, toString,
  ;; trim) are the hot ones, which this way pay nothing for the check. An arity the
  ;; method does not have takes the same miss an unknown name takes, so a class
  ;; extension registered for it still gets its say.
  (if (and (pair? rest)
           (let ((m (hashtable-ref jolt-string-method-arities method #f)))
             (and m (not (bitwise-bit-set? m (length rest))))))
      (dispatch-miss s method rest)
      (jolt-string-method-arms method s rest)))

(define (jolt-string-method-arms method s rest)
  ;; A missing argument is the JVM's reflective miss (dispatch-miss: a 0-arg read
  ;; reports as a field, more as a method of that arity), not an index fault from
  ;; reading past the argument list — that left the call uncatchable as the
  ;; IllegalArgumentException it is.
  (define (arg n)
    (let loop ((l rest) (i n))
      (cond ((null? l) (dispatch-miss s method rest))
            ((fx=? i 0) (car l))
            (else (loop (cdr l) (fx- i 1))))))
   (cond
    ;; hot-first: length/charAt/indexOf/startsWith dominate library interop
    ;; (honeysql, string codecs); a miss at the bottom of the chain cost ~100ns
    ;; per call in the string arm. Order is behavior-neutral, keep it stable.
    ((string=? method "length") (string-length s))   ; exact int (= JVM)
    ((string=? method "charAt") (jolt-char-at s (arg 0)))
    ((string=? method "toString") s)
    ((string=? method "indexOf")
     (let ((needle (str-arg (arg 0))))
       (case (length rest)
         ((1) (str-index-of-any s needle 0))
         ((2) (str-index-of-any s needle (jolt->idx (arg 1))))
         (else (jolt-str-index-within s needle (jolt->idx (arg 1)) (jolt->idx (arg 2)))))))
    ;; startsWith(prefix) and the JVM's startsWith(prefix, toffset), which asks the
    ;; same question at an offset and is false — not an error — off either end.
    ((string=? method "startsWith")
     (let ((p (str-arg (arg 0)))
           (off (if (fx>? (length rest) 1) (jolt->idx (arg 1)) 0)))
       (and (fx>=? off 0)
            (fx<=? (fx+ off (string-length p)) (string-length s))
            (string=? (substring s off (fx+ off (string-length p))) p))))
    ((string=? method "hashCode") (java-string-hash s))
    ((string=? method "toLowerCase")
     (if (null? rest) (string-downcase s) (jolt-str-downcase-in s (arg 0))))
    ((string=? method "toUpperCase")
     (if (null? rest) (string-upcase s) (jolt-str-upcase-in s (arg 0))))
    ((string=? method "trim") (str-trim s))
    ((string=? method "isEmpty") (fx=? (string-length s) 0))
    ((string=? method "isBlank") (jolt-str-blank? s))
    ((string=? method "repeat") (jolt-str-repeat s (arg 0)))
    ;; formatted(Object...) is String.format with this string as the format; the
    ;; one argument is the varargs array, which jvm-format-string splats
    ((string=? method "formatted") (jvm-format-string s rest))
    ((string=? method "codePointAt") (jolt-str-code-point-at s (arg 0)))
    ((string=? method "codePointBefore")
     (let ((j (- (jolt->idx (arg 0)) 1)) (n (string-length s)))
       (unless (and (fixnum? j) (fx>=? j 0) (fx<? j n)) (char-index-oob j n))
       (char->integer (string-ref s j))))
    ;; jolt's strings hold code points, so a count or an offset in code points is
    ;; the same count in chars; the bounds are the JDK's.
    ((string=? method "codePointCount")
     (let ((b (jolt->idx (arg 0))) (e (jolt->idx (arg 1))) (n (string-length s)))
       (jvm-range-check 'IndexOutOfBoundsException n b e)
       (- e b)))
    ((string=? method "offsetByCodePoints")
     (let* ((i (jolt->idx (arg 0))) (r (+ i (jolt->idx (arg 1)))) (n (string-length s)))
       (when (or (< i 0) (> i n) (< r 0) (> r n)) (throw-jvm 'IndexOutOfBoundsException jolt-nil))
       r))
    ((or (string=? method "chars") (string=? method "codePoints")) (string->int-stream s))
    ((string=? method "lines") (string->line-stream s))
    ((string=? method "substring")
     (jolt-substr s (jolt->idx (arg 0))
                  (if (fx>? (length rest) 1) (jolt->idx (arg 1)) (string-length s))))
    ((string=? method "lastIndexOf")
     (if (fx>? (length rest) 1)
         (if (str-unmatchable-code? (arg 0))
             -1
             (str-last-index-of-from s (str-needle (arg 0)) (jolt->idx (arg 1))))
         (jolt-str-last-index-of s (arg 0))))
    ((string=? method "endsWith")
     (let ((p (str-arg (arg 0))) (slen (string-length s)))
       (and (fx>=? slen (string-length p))
            (string=? (substring s (fx- slen (string-length p)) slen) p))))
    ((string=? method "contains")
     (fx>=? (str-index-of s (str-needle (arg 0)) 0) 0))
    ((string=? method "concat") (string-append s (str-arg (arg 0))))
    ((string=? method "replace") (str-replace-literal s (str-needle (arg 0)) (str-needle (arg 1))))
    ;; These three go through the same jolt-str-* wrappers the PROVEN-receiver
    ;; path emits (below), so the hinted and generic paths cannot answer
    ;; differently — a divergence between them would surface only on the hinted
    ;; path, which is where nobody looks.
    ((string=? method "equalsIgnoreCase") (jolt-str-equals-ci? s (arg 0)))
    ((string=? method "compareTo") (jolt-str-compare s (arg 0)))
    ((string=? method "compareToIgnoreCase") (jolt-str-compare-ci s (arg 0)))
    ;; CharSequence content equality — the same characters, whatever the receiver's
    ;; concrete type (a StringBuilder compares equal to the String it holds).
    ((string=? method "contentEquals")
     (string=? s (char-seq-cast (arg 0) (jolt-null-invoke "java.lang.CharSequence.length()" "cs"))))
    ;; (.regionMatches s toffset other ooffset len), plus the leading-boolean
    ;; ignore-case overload the JVM also has.
    ((string=? method "regionMatches")
     (let ((base (if (boolean? (arg 0)) 1 0)))
       (jolt-str-region-matches s (and (fx=? base 1) (arg 0))
                                (arg base) (arg (fx+ base 1))
                                (arg (fx+ base 2)) (arg (fx+ base 3)))))
    ;; char[] of the string's characters — a real 'char array, the same value
    ;; (char-array s) builds and (String. ca) reads back.
    ((string=? method "toCharArray") (jolt-str-to-char-array s))
    ;; Java 11 strip family. Unicode-aware whitespace, where trim cuts at <= U+0020.
    ((string=? method "strip") (jolt-str-strip s #t #t))
    ((string=? method "stripLeading") (jolt-str-strip s #t #f))
    ((string=? method "stripTrailing") (jolt-str-strip s #f #t))
    ((string=? method "indent") (jolt-str-indent s (arg 0)))
    ((string=? method "stripIndent") (jolt-str-strip-indent s))
    ((string=? method "translateEscapes") (jolt-str-translate-escapes s))
    ((string=? method "transform")
     (when (jolt-nil? (arg 0))
       (throw-jvm 'NullPointerException (jolt-null-invoke "java.util.function.Function.apply(Object)" "f")))
     (jolt-fi-call (arg 0) "apply" s))
    ((string=? method "getBytes")
     ;; (.getBytes s) / (.getBytes s charset) -> a jolt byte-array (seqable /
     ;; countable / alength-able, like (byte-array …)); the JVM returns byte[].
     ;; hand the charset argument over UNRENDERED: charset-encode-bv resolves a
     ;; name string or a Charset object through charset-arg-name. Rendering a
     ;; Charset here produced "#object[java.nio.charset.Charset]", which matched
     ;; no arm and silently encoded as UTF-8.
     (jolt-str-get-bytes s (if (null? rest) "utf-8" (arg 0))))
    ((string=? method "matches") (jolt-str-matches? s (arg 0)))
    ((string=? method "replaceAll") (jolt-str-replace-all s (arg 0) (arg 1)))
    ((string=? method "replaceFirst") (jolt-str-replace-first s (arg 0) (arg 1)))
    ((string=? method "split") (jolt-str-split s (arg 0) (split-limit-arg rest 1)))
    ((string=? method "splitWithDelimiters")
     (jvm-split-with-delimiters-array (str-irx (arg 0)) s (split-limit-arg rest 1)))
    ;; universal object-methods that reach a string target (seed object-methods):
    ;; a thrown string / Exception. ctor (which keeps the message string) answers
    ;; getMessage with itself; equals is value equality.
    ((or (string=? method "getMessage") (string=? method "getLocalizedMessage")) s)
    ((string=? method "equals") (jolt-str-equals? s (arg 0)))
    ((string=? method "intern") (jolt-str-intern s))
    ;; A class token is its canonical-name string, so Class methods land here:
    ;; (.getName (.getClass x)) / (.getSimpleName …) over the name string.
    ((or (string=? method "getName") (string=? method "getCanonicalName")) s)
    ((string=? method "getSimpleName") (jolt-str-simple-name s))
    ;; .getChars srcBegin srcEnd dst dstBegin — copy s[srcBegin,srcEnd) into the
    ;; char-array dst at dstBegin (used by buffered readers, e.g. data.json).
    ((string=? method "getChars")
     (let ((src-begin (jolt->idx (arg 0))) (src-end (jolt->idx (arg 1)))
           (dst (arg 2)) (dst-begin (jolt->idx (arg 3))))
       (let loop ((i src-begin) (j dst-begin))
         (when (fx<? i src-end)
           (ja-set! dst j (string-ref s i))
           (loop (fx+ i 1) (fx+ j 1)))))
     jolt-nil)
    ((string=? method "subSequence") (jolt-str-sub-sequence s (arg 0) (arg 1)))
    ;; Class.isArray over a class-name string: array classes are "[…" (e.g. "[C").
    ((string=? method "isArray") (and (fx>? (string-length s) 0) (char=? (string-ref s 0) #\[)))
    ;; the shared end of the chain, so a string reports the same way every other
    ;; value does — including "No matching field found" for a (.-x "s") read
    (else (dispatch-miss s method rest))))

;; --- clojure.core str-* primitives (the substrate clojure.string.clj calls) ---
;; clojure.string.clj is pure Clojure over these
;; natives; def-var!'d here so the emitted
;; clojure.string prelude tier's var-derefs resolve:
;; string/ascii-* (ASCII), string/find (index or nil), core-str-* (regex|literal).

;; (string/split sep s) -> parts, splitting on each non-overlapping sep.
;; The scan used to test each position with (string=? (substring s i (+ i plen))
;; sep) — a fresh substring ALLOCATED per character of the input, thrown away
;; immediately. str-index-of compares in place and skips straight to the next
;; hit, so the walk allocates only the parts it actually returns.
(define (str-literal-split s sep)
  (let* ((s (jolt-need-str s))
         (slen (string-length s))
         (plen (string-length sep)))
    (if (fx=? plen 0)
        (map string (string->list s))
        (let loop ((start 0) (acc '()))
          (let ((i (str-index-of s sep start)))
            (if (fx<? i 0)
                (reverse (cons (substring s start slen) acc))
                (loop (fx+ i plen) (cons (substring s start i) acc))))))))

;; clojure.string/upper-case and lower-case, and String's toUpperCase /
;; toLowerCase, map the whole of Unicode on the JVM — Cyrillic, Greek and the
;; accented Latin ranges included. Chez's own case mappings are the Unicode ones,
;; so use them; the ASCII pair above stays for the places that mean ASCII (a
;; charset name, a header key) and must not fold a non-ASCII character.
(define (str-upper s) (string-upcase s))
(define (str-lower s) (string-downcase s))
(define (str-reverse-b s) (list->string (reverse (string->list (rx-charseq->string s)))))

;; (str-find needle haystack) -> exact int index of first occurrence, or nil.
;; optional third arg: search from that index (the IReader cursors use it so a
;; line drain does not re-copy the tail just to search it).
(define (str-find needle s . opt)
  (let ((i (str-index-of s needle (if (pair? opt) (car opt) 0))))
    (if (fx<? i 0) jolt-nil i)))
;; (str-last-find needle s from) -> exact int index of the last occurrence that
;; STARTS at or before FROM, or nil: String.lastIndexOf(str, from) — a backward
;; scan, so a needle near the tail costs nothing for what precedes it (the
;; wrapper once reversed both strings and searched forward, linear in the subject
;; on every call). A char needle is the one-char string the JVM's char overload
;; answers identically for.
(define (str-last-find needle s from)
  (let ((i (if (str-unmatchable-code? needle) -1 (str-last-index-of-from s (str-needle needle) from))))
    (if (fx<? i 0) jolt-nil i)))

;; --- native one-shots for clojure.string's hot wrappers ----------------------
;; The prelude's compiled wrappers chain overlay calls per invocation
;; (to-str -> count -> subs -> = is 4-5 var derefs plus a substring ALLOCATION),
;; ~400-500ns where the substrate is ~40ns; honeysql's format path calls
;; starts-with?/includes? several times per entity formatted. These single-proc
;; versions carry the wrapper's exact semantics (NPE on nil args, s coerced via
;; toString, substr raw) and allocate nothing. post-prelude.ss installs them
;; over the prelude-baked vars.
(define (str-coerce s)
  (cond ((string? s) s)
        ((jolt-nil? s) (throw-jvm 'NullPointerException "s"))
        (else (record-method-dispatch s "toString" jolt-nil))))
;; JVM starts-with?/ends-with? pass substr straight to .startsWith/.endsWith —
;; anything but a String is a ClassCastException (nil is an NPE).
(define (str-need-substr p param)
  (cond ((string? p) p)
        ((jolt-nil? p) (throw-jvm 'NullPointerException (jolt-null-invoke "String.length()" param)))
        (else (throw-jvm 'ClassCastException
                         (string-append "class " (jolt-class-label p)
                                        " cannot be cast to class java.lang.String")))))
(define (str-starts-with? s p)
  (let ((p (str-need-substr p "prefix"))
        (s (str-coerce s)))
    (and (fx>=? (string-length s) (string-length p))
         (let loop ((i 0))
           (or (fx=? i (string-length p))
               (and (char=? (string-ref s i) (string-ref p i))
                    (loop (fx+ i 1))))))))
(define (str-ends-with? s p)
  (let* ((p (str-need-substr p "suffix"))
         (s (str-coerce s))
         (n (string-length s)))
    (let ((m (string-length p)))
      (and (fx>=? n m)
           (let loop ((i 0))
             (or (fx=? i m)
                 (and (char=? (string-ref s (fx+ (fx- n m) i)) (string-ref p i))
                      (loop (fx+ i 1)))))))))
(define (str-includes? s p)
  (let ((p (if (string? p) p (char-seq-cast p (jolt-null-invoke "java.lang.CharSequence.toString()" "s")))))
    (fx>=? (str-index-of-any (str-coerce s) p 0) 0)))
;; clojure.string/index-of looks for a char or a String, from an int a long is cut to
(define (str-index-of* s v . opt)
  (let* ((s (str-coerce s))
         (v (if (or (string? v) (char? v)) v (str-need-substr v "value")))
         (n (string-length s))
         (from (if (pair? opt)
                   (min (max 0 (jvm-wrap (jolt-unbox-long (car opt)) 32)) n)
                   0))
         (i (str-index-of-any s v from)))
    (if (fx<? i 0) jolt-nil i)))
(define (str-upper-c s) (str-upper (str-coerce s)))
(define (str-lower-c s) (str-lower (str-coerce s)))

;; --- fast pre-sized string joining -------------------------------------------
;; Join a Scheme vector V of N >= 1 strings whose lengths sum to TOTAL with
;; separator SEP, allocating ONE output string and copying with block moves.
(define (str-join-vec-strs v n total sep)
  (let* ((seplen (string-length sep))
         (out (make-string (fx+ total (fx* seplen (fx- n 1)))))
         (s0 (sa-uvector-ref v 0))
         (l0 (string-length s0)))
    (when (fx>? l0 0) (sa-string-copy-range! out 0 s0 0 l0))
    (cond
      ((fx=? seplen 0)
       (let loop ((i 1) (pos l0))
         (if (fx<? i n)
             (let* ((s (sa-uvector-ref v i)) (sl (string-length s)))
               (when (fx>? sl 0) (sa-string-copy-range! out pos s 0 sl))
               (loop (fx+ i 1) (fx+ pos sl)))
             out)))
      ((fx=? seplen 1)
       (let ((sc (sa-ustring-ref sep 0)))
         (let loop ((i 1) (pos l0))
           (if (fx<? i n)
               (let* ((s (sa-uvector-ref v i)) (sl (string-length s)))
                 (sa-ustring-set! out pos sc)
                 (let ((p1 (fx+ pos 1)))
                   (when (fx>? sl 0) (sa-string-copy-range! out p1 s 0 sl))
                   (loop (fx+ i 1) (fx+ p1 sl))))
               out))))
      (else
       (let loop ((i 1) (pos l0))
         (if (fx<? i n)
             (let* ((s (sa-uvector-ref v i)) (sl (string-length s)))
               (sa-string-copy-range! out pos sep 0 seplen)
               (let ((p1 (fx+ pos seplen)))
                 (when (fx>? sl 0) (sa-string-copy-range! out p1 s 0 sl))
                 (loop (fx+ i 1) (fx+ p1 sl))))
             out))))))

;; Pass 1 over a multi-leaf pvec trie: sum string lengths, returning a fixnum
;; total when every element is a string, 'units on a surrogate unit, or #f on
;; any other non-string. Zero allocations.
(define (pvec-sum-str-lens-node node level acc)
  (if (fx=? level 0)
      (let ((n (vector-length node)))
        (let loop ((i 0) (acc acc))
          (if (fx>=? i n)
              acc
              (let ((x (sa-uvector-ref node i)))
                (cond
                  ((string? x) (loop (fx+ i 1) (fx+ acc (string-length x))))
                  ((jsurr? x) 'units)
                  (else #f))))))
      (let* ((cs (if (rrbnode? node) (rrbnode-children node) node))
             (n (vector-length cs))
             (sub (fx- level pv-bits)))
        (let loop ((i 0) (acc acc))
          (if (fx>=? i n)
              acc
              (let ((acc2 (pvec-sum-str-lens-node (sa-uvector-ref cs i) sub acc)))
                (if (fixnum? acc2) (loop (fx+ i 1) acc2) acc2)))))))

;; Fast pvec join: walks the tail directly for <= 32 elements and the 32-way
;; trie leaves directly for larger vectors — zero cseq, zero cons lists, one
;; pre-sized make-string allocation in the all-strings fast path.
(define (str-join-pvec p sep)
  (let ((cnt (pvec-cnt p)))
    (cond
      ((fx=? cnt 0) "")
      ((fx=? cnt 1)
       (let* ((tail (pvec-tail p))
              (x (if (fx=? (vector-length tail) 1)
                     (sa-uvector-ref tail 0)
                     (pvec-nth-in-range p 0))))
         (jolt-str-piece x)))
      (else
       (let* ((tail (pvec-tail p))
              (tlen (vector-length tail)))
         (if (fx=? tlen cnt)
             ;; Tail-only pvec (2..32 elements, e.g. per-line split results):
             ;; Pass 1 checks all-strings and sums lengths; Pass 2 fills one string.
             (let scan ((i 0) (total 0))
               (if (fx>=? i cnt)
                   (str-join-vec-strs tail cnt total sep)
                   (let ((x (sa-uvector-ref tail i)))
                     (cond
                       ((string? x) (scan (fx+ i 1) (fx+ total (string-length x))))
                       ((jsurr? x) (str-join-units (jolt-seq p) sep))
                       (else
                        (let ((buf (make-vector cnt)))
                          (do ((k 0 (fx+ k 1))) ((fx=? k i))
                            (sa-uvector-set! buf k (sa-uvector-ref tail k)))
                          (let ((sx (jolt-str-piece x)))
                            (sa-uvector-set! buf i sx)
                            (let render ((j (fx+ i 1)) (tot (fx+ total (string-length sx))))
                              (if (fx>=? j cnt)
                                  (str-join-vec-strs buf cnt tot sep)
                                  (let ((y (sa-uvector-ref tail j)))
                                    (if (jsurr? y)
                                        (str-join-units (jolt-seq p) sep)
                                        (let ((sy (jolt-str-piece y)))
                                          (sa-uvector-set! buf j sy)
                                          (render (fx+ j 1) (fx+ tot (string-length sy)))))))))))))))
             ;; Multi-leaf pvec (classic or RRB): walk trie leaves + tail directly.
             (let* ((t1 (pvec-sum-str-lens-node (pvec-root p) (pvec-shift p) 0))
                    (total (if (and (fixnum? t1) (fx>? tlen 0))
                               (pvec-sum-str-lens-node tail 0 t1)
                               t1)))
               (cond
                 ((fixnum? total)
                  (let* ((seplen (string-length sep))
                         (out (make-string (fx+ total (fx* seplen (fx- cnt 1)))))
                         (pos 0)
                         (first? #t))
                    (define (emit-leaf! leaf)
                      (let ((n (vector-length leaf)))
                        (when (fx>? n 0)
                          (let ((start-i
                                 (if first?
                                     (let* ((s0 (sa-uvector-ref leaf 0))
                                            (l0 (string-length s0)))
                                       (when (fx>? l0 0) (sa-string-copy-range! out pos s0 0 l0))
                                       (set! pos (fx+ pos l0))
                                       (set! first? #f)
                                       1)
                                     0)))
                            (cond
                              ((fx=? seplen 0)
                               (let loop ((i start-i) (p pos))
                                 (if (fx<? i n)
                                     (let* ((s (sa-uvector-ref leaf i)) (sl (string-length s)))
                                       (when (fx>? sl 0) (sa-string-copy-range! out p s 0 sl))
                                       (loop (fx+ i 1) (fx+ p sl)))
                                     (set! pos p))))
                              ((fx=? seplen 1)
                               (let ((sc (sa-ustring-ref sep 0)))
                                 (let loop ((i start-i) (p pos))
                                   (if (fx<? i n)
                                       (let* ((s (sa-uvector-ref leaf i)) (sl (string-length s)))
                                         (sa-ustring-set! out p sc)
                                         (let ((p1 (fx+ p 1)))
                                           (when (fx>? sl 0) (sa-string-copy-range! out p1 s 0 sl))
                                           (loop (fx+ i 1) (fx+ p1 sl))))
                                       (set! pos p)))))
                              (else
                               (let loop ((i start-i) (p pos))
                                 (if (fx<? i n)
                                     (let* ((s (sa-uvector-ref leaf i)) (sl (string-length s)))
                                       (sa-string-copy-range! out p sep 0 seplen)
                                       (let ((p1 (fx+ p seplen)))
                                         (when (fx>? sl 0) (sa-string-copy-range! out p1 s 0 sl))
                                         (loop (fx+ i 1) (fx+ p1 sl))))
                                     (set! pos p)))))))))
                    (define (walk! node level)
                      (if (fx=? level 0)
                          (emit-leaf! node)
                          (let* ((cs (if (rrbnode? node) (rrbnode-children node) node))
                                 (n (vector-length cs))
                                 (sub (fx- level pv-bits)))
                            (let loop ((i 0))
                              (when (fx<? i n)
                                (walk! (sa-uvector-ref cs i) sub)
                                (loop (fx+ i 1)))))))
                    (walk! (pvec-root p) (pvec-shift p))
                    (when (fx>? tlen 0) (emit-leaf! tail))
                    out))
                 ((eq? total 'units) (str-join-units (jolt-seq p) sep))
                 (else
                  ;; Multi-leaf pvec with non-string elements: render once into
                  ;; a scratch vector (checking for jsurr?) and emit in one pass.
                  (let ((buf (make-vector cnt))
                        (idx 0)
                        (tot 0)
                        (units? #f))
                    (define (render-leaf! leaf)
                      (let ((n (vector-length leaf)))
                        (let loop ((i 0))
                          (when (and (not units?) (fx<? i n))
                            (let ((x (sa-uvector-ref leaf i)))
                              (if (jsurr? x)
                                  (set! units? #t)
                                  (let ((sx (jolt-str-piece x)))
                                    (sa-uvector-set! buf idx sx)
                                    (set! idx (fx+ idx 1))
                                    (set! tot (fx+ tot (string-length sx)))
                                    (loop (fx+ i 1)))))))))
                    (define (walk! node level)
                      (unless units?
                        (if (fx=? level 0)
                            (render-leaf! node)
                            (let* ((cs (if (rrbnode? node) (rrbnode-children node) node))
                                   (n (vector-length cs))
                                   (sub (fx- level pv-bits)))
                              (let loop ((i 0))
                                (when (and (not units?) (fx<? i n))
                                  (walk! (sa-uvector-ref cs i) sub)
                                  (loop (fx+ i 1))))))))
                    (walk! (pvec-root p) (pvec-shift p))
                    (when (and (not units?) (fx>? tlen 0)) (render-leaf! tail))
                    (if units?
                        (str-join-units (jolt-seq p) sep)
                        (str-join-vec-strs buf cnt tot sep))))))))))))

;; Fill ONE pre-sized string backwards from a reversed list REV of CNT >= 2
;; strings whose lengths sum to TOTAL (no list reversal).
(define (str-join-rev-list rev cnt total sep)
  (let* ((seplen (string-length sep))
         (final-len (fx+ total (fx* seplen (fx- cnt 1))))
         (out (make-string final-len)))
    (cond
      ((fx=? seplen 0)
       (let loop ((xs rev) (pos final-len))
         (if (pair? xs)
             (let* ((s (car xs)) (sl (string-length s)) (p (fx- pos sl)))
               (when (fx>? sl 0) (sa-string-copy-range! out p s 0 sl))
               (loop (cdr xs) p))
             out)))
      ((fx=? seplen 1)
       (let ((sc (sa-ustring-ref sep 0)))
         (let loop ((xs rev) (pos final-len))
           (let* ((s (car xs)) (sl (string-length s)) (p (fx- pos sl))
                  (rest (cdr xs)))
             (when (fx>? sl 0) (sa-string-copy-range! out p s 0 sl))
             (if (pair? rest)
                 (let ((p1 (fx- p 1)))
                   (sa-ustring-set! out p1 sc)
                   (loop rest p1))
                 out)))))
      (else
       (let loop ((xs rev) (pos final-len))
         (let* ((s (car xs)) (sl (string-length s)) (p (fx- pos sl))
                (rest (cdr xs)))
           (when (fx>? sl 0) (sa-string-copy-range! out p s 0 sl))
           (if (pair? rest)
               (let ((p1 (fx- p seplen)))
                 (sa-string-copy-range! out p1 sep 0 seplen)
                 (loop rest p1))
               out)))))))

;; (str-join-2 coll sep-str) -> stringify each element (Clojure str), join by sep-str.
;; Fast path for pvec walks trie leaves directly (no cseq, no cons list); general
;; seqs collect tail-recursively and fill one pre-sized string backwards (no reverse).
(define (str-join-2 coll sep)
  (if (pvec? coll)
      (str-join-pvec coll sep)
      (let ((s (jolt-seq coll)))
        (if (jolt-nil? s)
            ""
            (let ((f (seq-first s))
                  (r (seq-step s)))
              (cond
                ((jolt-nil? r) (jolt-str-piece f))
                ((jsurr? f) (str-join-units s sep))
                (else
                 (let ((sf (jolt-str-piece f)))
                   (let loop ((r r) (rev (list sf)) (cnt 1) (total (string-length sf)))
                     (if (jolt-nil? r)
                         (str-join-rev-list rev cnt total sep)
                         (let ((x (seq-first r)))
                           (if (jsurr? x)
                               (str-join-units s sep)
                               (let ((sx (jolt-str-piece x)))
                                 (loop (seq-step r)
                                       (cons sx rev)
                                       (fx+ cnt 1)
                                       (fx+ total (string-length sx))))))))))))))))

(define str-join
  (case-lambda
    ((coll) (str-join-2 coll ""))
    ((coll sep) (str-join-2 coll (jolt-str-piece sep)))))

;; A join over surrogate units (chars of a char[] given as halves): adjacent
;; halves, with no separator between them, pair as str's arguments do.
(define (str-join-units s sep)
  (jolt-str-units
   (let loop ((s s) (first? #t) (acc '()))
     (if (jolt-nil? s)
         (reverse acc)
         (let ((x (seq-first s))
               (next (seq-step s)))
           (if (or first? (string=? sep ""))
               (loop next #f (cons x acc))
               (loop next #f (cons x (cons sep acc)))))))))

;; JVM split semantics over re-split, shared by String.split and Pattern.split:
;;   limit > 0   at most `limit` parts, the last left unsplit
;;   limit = 0   split fully, trailing empty strings dropped — the 1-arg default
;;   limit < 0   split fully, trailing empty strings KEPT
;; Both methods used to discard the limit argument entirely, so `(.split "a:b:c" ":" 2)`
;; came back three-way and every caller splitting a key from a value that may itself
;; contain the separator (a URL header, a password, a status line's description) got
;; the value truncated at its first separator.
(define (jvm-split irx s limit)
  (let ((parts (re-split irx s (and (fx>? limit 0) limit))))
    ;; one part means nothing matched, and Java then answers {input} whole:
    ;; "".split(",") is [""], not the [] that trimming its one empty part gives
    (if (and (fx=? limit 0) (pair? parts) (pair? (cdr parts)))
        (str-split-drop-trailing parts)
        parts)))

;; The int limit of a .split call, defaulting to 0 (the 1-arg form).
;; a split limit is an int parameter, so it goes through RT.intCast: a long
;; outside the int range is "integer overflow", not a bignum that broke the
;; fixnum loop with Chez's own fx error
(define (split-limit-arg rest n)
  (if (fx>? (length rest) n)
      (let ((v (list-ref rest n))) (if (number? v) (jolt-int-cast v) 0))
      0))

;; .split answers a String[], so hand back a real array — seqable, countable,
;; nth-able and destructurable here exactly as an array is on the JVM. The two
;; methods used to disagree about the surrogate for it: String.split returned a
;; VECTOR and Pattern.split a SEQ, so the same split printed two different ways and
;; compared equal to a vector through one and not the other. Its kind is the
;; String component class, so (class (.split s ",")) is String[] as on the JVM
;; rather than Object[]. (natives-array.ss loads after this file; the reference
;; resolves when the method runs.)
(define (jvm-split-array irx s limit)
  (make-jolt-array (list->vector (jvm-split irx s limit)) na-string-kind))
(define (jvm-split-with-delimiters irx s limit)
  (let ((parts (re-split-with-delimiters irx s (and (fx>? limit 0) limit))))
    (if (and (fx=? limit 0) (pair? parts) (pair? (cdr parts)))
        (str-split-drop-trailing parts)
        parts)))
(define (jvm-split-with-delimiters-array irx s limit)
  (make-jolt-array (list->vector (jvm-split-with-delimiters irx s limit)) na-string-kind))

;; --- direct pvec construction from reversed split lists ----------------------
;; Build a persistent vector directly from a reversed list XS of length N:
;; - N = 0: empty-pvec
;; - N <= 32: single tail vector filled backwards (no reverse, no apply)
;; - N > 32: fills tail and 32-element trie leaves directly from right to left,
;;   skipping both list reversal and any flat N-element intermediate vector.
(define (rev-list->pvec xs n)
  (cond
    ((fx=? n 0) empty-pvec)
    ((fx<=? n pv-width)
     (let ((v (make-vector n)))
       (let fill ((xs xs) (i (fx- n 1)))
         (if (fx>=? i 0)
             (begin (sa-uvector-set! v i (car xs))
                    (fill (cdr xs) (fx- i 1)))
             (mk-pvec n pv-bits pv-empty-node v #f)))))
    (else
     (let* ((tail-len (fx+ 1 (fxand (fx- n 1) pv-mask)))
            (tail (make-vector tail-len))
            (xs (let fill-tail ((xs xs) (i (fx- tail-len 1)))
                  (if (fx>=? i 0)
                      (begin (sa-uvector-set! tail i (car xs))
                             (fill-tail (cdr xs) (fx- i 1)))
                      xs)))
            (nleaves (fxsra (fx- n tail-len) pv-bits))
            (leaves (make-vector nleaves)))
       (let fill-leaves ((xs xs) (li (fx- nleaves 1)))
         (when (fx>=? li 0)
           (let ((leaf (make-vector pv-width)))
             (let fill-leaf ((xs xs) (j (fx- pv-width 1)))
               (if (fx>=? j 0)
                   (begin (sa-uvector-set! leaf j (car xs))
                          (fill-leaf (cdr xs) (fx- j 1)))
                   (begin (sa-uvector-set! leaves li leaf)
                          (fill-leaves xs (fx- li 1))))))))
       (let loop ((nodes leaves) (shift pv-bits))
         (if (fx<=? (vector-length nodes) pv-width)
             (mk-pvec n shift nodes tail #f)
             (let* ((m (vector-length nodes))
                    (k (fxsra (fx+ m pv-mask) pv-bits))
                    (parents (make-vector k)))
               (do ((j 0 (fx+ j 1))) ((fx=? j k))
                 (sa-uvector-set! parents j
                   (vec-copy-range nodes (fxsll j pv-bits) (fxmin m (fxsll (fx+ j 1) pv-bits)))))
               (loop parents (fx+ shift pv-bits)))))))))

;; Finish a reversed split list OUT of length NOUT into a pvec. When
;; DROP-TRAILING? is true (JVM limit = 0) and NOUT > 1 (at least one split
;; occurred), drop trailing empty strings straight from the head of OUT in O(1)
;; per empty before building the pvec.
(define (split-finish-rev out nout drop-trailing?)
  (if (and drop-trailing? (fx>? nout 1))
      (let drop ((xs out) (n nout))
        (if (and (pair? xs) (fx=? (string-length (car xs)) 0))
            (drop (cdr xs) (fx- n 1))
            (rev-list->pvec xs n)))
      (rev-list->pvec out nout)))

;; Java Pattern \s (without UNICODE_CHARACTER_CLASS): [ \t\n\x0B\f\r].
;; Fast reject for printable ASCII (code > 32) in a single fixnum compare.
(define-syntax java-rx-ws?
  (syntax-rules ()
    ((_ c)
     (let ((k (char->integer c)))
       (and (fx<=? k 32)
            (or (fx=? k 32) (and (fx>=? k 9) (fx<=? k 13))))))))

;; Fast splitter for #"\s+": tight fixnum scan over sa-ustring-ref with zero
;; irregex/matcher allocation and direct pvec construction.
(define (str-split-ws+-pvec s limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s)))
    (if (or (fx=? limit 1) (fx=? len 0))
        (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
        (let ((cap (and (fx>? limit 0) (fx- limit 1)))
              (drop-trailing? (fx=? limit 0)))
          (let loop ((start 0) (i 0) (out '()) (nout 0))
            (if (fx>=? i len)
                (if (fx=? nout 0)
                    (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
                    (let ((tail-part (if (fx=? start len) "" (substring s start len))))
                      (split-finish-rev (cons tail-part out) (fx+ nout 1) drop-trailing?)))
                (if (java-rx-ws? (sa-ustring-ref s i))
                    (let skip ((j (fx+ i 1)))
                      (if (and (fx<? j len) (java-rx-ws? (sa-ustring-ref s j)))
                          (skip (fx+ j 1))
                          (let* ((part (if (fx=? start i) "" (substring s start i)))
                                 (out2 (cons part out))
                                 (nout2 (fx+ nout 1)))
                            (if (and cap (fx>=? nout2 cap))
                                (let ((rest-part (if (fx=? j len) "" (substring s j len))))
                                  (rev-list->pvec (cons rest-part out2) (fx+ nout2 1)))
                                (loop j j out2 nout2)))))
                    (loop start (fx+ i 1) out nout))))))))

;; Fast splitter for #"\s": single Java whitespace character.
(define (str-split-ws-pvec s limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s)))
    (if (or (fx=? limit 1) (fx=? len 0))
        (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
        (let ((cap (and (fx>? limit 0) (fx- limit 1)))
              (drop-trailing? (fx=? limit 0)))
          (let loop ((start 0) (i 0) (out '()) (nout 0))
            (if (fx>=? i len)
                (if (fx=? nout 0)
                    (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
                    (let ((tail-part (if (fx=? start len) "" (substring s start len))))
                      (split-finish-rev (cons tail-part out) (fx+ nout 1) drop-trailing?)))
                (if (java-rx-ws? (sa-ustring-ref s i))
                    (let* ((part (if (fx=? start i) "" (substring s start i)))
                           (out2 (cons part out))
                           (nout2 (fx+ nout 1))
                           (next (fx+ i 1)))
                      (if (and cap (fx>=? nout2 cap))
                          (let ((rest-part (if (fx=? next len) "" (substring s next len))))
                            (rev-list->pvec (cons rest-part out2) (fx+ nout2 1)))
                          (loop next next out2 nout2)))
                    (loop start (fx+ i 1) out nout))))))))

;; Fast splitter for a single-character literal (e.g. #"\n", #",", #" ").
(define (str-split-char-pvec s ch limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s)))
    (if (or (fx=? limit 1) (fx=? len 0))
        (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
        (let ((cap (and (fx>? limit 0) (fx- limit 1)))
              (drop-trailing? (fx=? limit 0)))
          (let loop ((start 0) (i 0) (out '()) (nout 0))
            (if (fx>=? i len)
                (if (fx=? nout 0)
                    (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
                    (let ((tail-part (if (fx=? start len) "" (substring s start len))))
                      (split-finish-rev (cons tail-part out) (fx+ nout 1) drop-trailing?)))
                (if (eq? (sa-ustring-ref s i) ch)
                    (let* ((part (if (fx=? start i) "" (substring s start i)))
                           (out2 (cons part out))
                           (nout2 (fx+ nout 1))
                           (next (fx+ i 1)))
                      (if (and cap (fx>=? nout2 cap))
                          (let ((rest-part (if (fx=? next len) "" (substring s next len))))
                            (rev-list->pvec (cons rest-part out2) (fx+ nout2 1)))
                          (loop next next out2 nout2)))
                    (loop start (fx+ i 1) out nout))))))))

;; Fast splitter for a single-character literal with + quantifier (e.g. #" +", #",+").
(define (str-split-char+-pvec s ch limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s)))
    (if (or (fx=? limit 1) (fx=? len 0))
        (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
        (let ((cap (and (fx>? limit 0) (fx- limit 1)))
              (drop-trailing? (fx=? limit 0)))
          (let loop ((start 0) (i 0) (out '()) (nout 0))
            (if (fx>=? i len)
                (if (fx=? nout 0)
                    (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
                    (let ((tail-part (if (fx=? start len) "" (substring s start len))))
                      (split-finish-rev (cons tail-part out) (fx+ nout 1) drop-trailing?)))
                (if (eq? (sa-ustring-ref s i) ch)
                    (let skip ((j (fx+ i 1)))
                      (if (and (fx<? j len) (eq? (sa-ustring-ref s j) ch))
                          (skip (fx+ j 1))
                          (let* ((part (if (fx=? start i) "" (substring s start i)))
                                 (out2 (cons part out))
                                 (nout2 (fx+ nout 1)))
                            (if (and cap (fx>=? nout2 cap))
                                (let ((rest-part (if (fx=? j len) "" (substring s j len))))
                                  (rev-list->pvec (cons rest-part out2) (fx+ nout2 1)))
                                (loop j j out2 nout2)))))
                    (loop start (fx+ i 1) out nout))))))))

;; Fast splitter for a simple positive ASCII [...] class.
(define (str-split-cset-pvec s tbl limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s)))
    (if (or (fx=? limit 1) (fx=? len 0))
        (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
        (let ((cap (and (fx>? limit 0) (fx- limit 1)))
              (drop-trailing? (fx=? limit 0)))
          (let loop ((start 0) (i 0) (out '()) (nout 0))
            (if (fx>=? i len)
                (if (fx=? nout 0)
                    (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
                    (let ((tail-part (if (fx=? start len) "" (substring s start len))))
                      (split-finish-rev (cons tail-part out) (fx+ nout 1) drop-trailing?)))
                (let ((k (char->integer (sa-ustring-ref s i))))
                  (if (and (fx<? k 128) (sa-uvector-ref tbl k))
                      (let* ((part (if (fx=? start i) "" (substring s start i)))
                             (out2 (cons part out))
                             (nout2 (fx+ nout 1))
                             (next (fx+ i 1)))
                        (if (and cap (fx>=? nout2 cap))
                            (let ((rest-part (if (fx=? next len) "" (substring s next len))))
                              (rev-list->pvec (cons rest-part out2) (fx+ nout2 1)))
                            (loop next next out2 nout2)))
                      (loop start (fx+ i 1) out nout)))))))))

;; A run of a single character class always consumes at least one character.
;; Use the same ASCII table and Unicode ranges as re-find and replace.
(define (str-split-cset+-pvec s cs limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s))
         (cap (and (fx>? limit 0) (fx- limit 1))))
    (let loop ((start 0) (out '()) (nout 0))
      (let ((i (if (and cap (fx=? nout cap)) -1 (rx-find-cset s cs start len))))
        (cond
          ((fx>=? i 0)
           (loop (rx-scan-cset-fwd s cs (fx+ i 1) len)
                 (cons (if (fx=? start i) "" (substring s start i)) out)
                 (fx+ nout 1)))
          ((fx=? nout 0) (mk-pvec 1 pv-bits pv-empty-node (vector s) #f))
          (else
           (split-finish-rev (cons (substring s start len) out) (fx+ nout 1)
                             (fx=? limit 0))))))))

;; Fast splitter for #"\r?\n" (clojure.string/split-lines and explicit #"\r?\n").
;; Scanning for \n and dropping an immediately preceding \r matches \r?\n
;; exactly (a bare \r is not a terminator). Supports positive, zero, and
;; negative limits with full JVM Pattern.split semantics.
(define (str-split-crlf-pvec s limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s)))
    (if (or (fx=? limit 1) (fx=? len 0))
        (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
        (let ((cap (and (fx>? limit 0) (fx- limit 1)))
              (drop-trailing? (fx=? limit 0)))
          (let loop ((start 0) (i 0) (out '()) (nout 0))
            (if (fx>=? i len)
                (if (fx=? nout 0)
                    (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
                    (let ((tail-part (if (fx=? start len) "" (substring s start len))))
                      (split-finish-rev (cons tail-part out) (fx+ nout 1) drop-trailing?)))
                (if (eq? (sa-ustring-ref s i) #\newline)
                    (let* ((end (if (and (fx>? i start) (eq? (sa-ustring-ref s (fx- i 1)) #\return))
                                    (fx- i 1)
                                    i))
                           (part (if (fx=? start end) "" (substring s start end)))
                           (out2 (cons part out))
                           (nout2 (fx+ nout 1))
                           (next (fx+ i 1)))
                      (if (and cap (fx>=? nout2 cap))
                          (let ((rest-part (if (fx=? next len) "" (substring s next len))))
                            (rev-list->pvec (cons rest-part out2) (fx+ nout2 1)))
                          (loop next next out2 nout2)))
                    (loop start (fx+ i 1) out nout))))))))

;; Fast splitter for a multi-character literal separator (plen >= 2), building
;; the BMH skip table once per split when the haystack is long enough.
(define (str-split-lit-pvec s sep limit)
  (let* ((s (jolt-need-str s))
         (slen (string-length s))
         (plen (string-length sep)))
    (if (or (fx=? limit 1) (fx<? slen plen))
        (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
        (let* ((cap (and (fx>? limit 0) (fx- limit 1)))
               (drop-trailing? (fx=? limit 0))
               (tbl (and (str-bmh-worth? slen plen) (str-bmh-table sep plen))))
          (let loop ((start 0) (out '()) (nout 0))
            (let ((i (if tbl (str-index-of/bmh s sep start tbl) (str-index-of s sep start))))
              (if (fx<? i 0)
                  (if (fx=? nout 0)
                      (mk-pvec 1 pv-bits pv-empty-node (vector s) #f)
                      (let ((tail-part (if (fx=? start slen) "" (substring s start slen))))
                        (split-finish-rev (cons tail-part out) (fx+ nout 1) drop-trailing?)))
                  (let* ((part (if (fx=? start i) "" (substring s start i)))
                         (out2 (cons part out))
                         (nout2 (fx+ nout 1))
                         (next (fx+ i plen)))
                    (if (and cap (fx>=? nout2 cap))
                        (let ((rest-part (if (fx=? next slen) "" (substring s next slen))))
                          (rev-list->pvec (cons rest-part out2) (fx+ nout2 1)))
                        (loop next out2 nout2))))))))))

;; General engine splitter -> pvec directly (no reverse, no apply jolt-vector).
(define (str-split-engine-pvec irx s limit)
  (let-values (((rev n) (re-split-rev irx s (and (fx>? limit 0) limit))))
    (split-finish-rev rev n (fx=? limit 0))))

;; Unified pvec splitter with full JVM Pattern.split limit semantics:
;;   limit > 0: cap at limit parts (last part is unsplit tail)
;;   limit = 0: split fully, drop trailing empty strings (except [s] on no match)
;;   limit < 0: split fully, keep trailing empty strings
(define (str-split-pvec pat s limit)
  (cond
    ((jolt-regex? pat)
     (let ((plan (regex-t-split-plan pat)))
       (cond
         ((eq? plan 'ws+) (str-split-ws+-pvec s limit))
         ((vector? plan) (str-split-char-pvec s (vector-ref plan 1) limit))
         ((eq? plan 'crlf) (str-split-crlf-pvec s limit))
         ((eq? plan 'ws) (str-split-ws-pvec s limit))
         ((pair? plan)
          (case (car plan)
            ((lit) (str-split-lit-pvec s (cdr plan) limit))
            ((char+) (str-split-char+-pvec s (cdr plan) limit))
            ((cset) (str-split-cset-pvec s (cdr plan) limit))
            (else (str-split-engine-pvec (regex-t-irx pat) s limit))))
         (else
          (let ((search (regex-t-search-plan pat)))
            (if (eq? (vector-ref search 0) 'cset+)
                (str-split-cset+-pvec s (vector-ref search 1) limit)
                (str-split-engine-pvec (regex-t-irx pat) s limit)))))))
    ((string? pat)
     (let ((plen (string-length pat)))
       (cond
         ((fx=? plen 1) (str-split-char-pvec s (sa-ustring-ref pat 0) limit))
         ((fx>? plen 1) (str-split-lit-pvec s pat limit))
         (else
          (let* ((parts (str-literal-split s pat))
                 (parts (if (and (fx>? limit 0) (fx>? (length parts) limit))
                            (append (list-head parts (fx- limit 1))
                                    (list (str-join-strs (list-tail parts (fx- limit 1)) pat)))
                            parts))
                 (parts (if (and (fx=? limit 0) (pair? parts) (pair? (cdr parts)))
                            (str-split-drop-trailing parts)
                            parts)))
            (make-pvec (list->vector parts)))))))
    (else
     (let ((parts (str-literal-split s pat)))
       (make-pvec (list->vector parts))))))

;; (str-split pat s [limit]) -> parts pvec. Regex or literal separator; keeps
;; trailing empty strings (clojure.string/split passes limit=0 through
;; str-split-pvec directly via post-prelude-str.ss).
(define (str-split pat s . opt)
  (let ((limit (if (and (pair? opt) (not (jolt-nil? (car opt)))) (jolt-int-cast (car opt)) -1)))
    (str-split-pvec pat s (if (fx>? limit 0) limit -1))))

;; Join a Scheme list of strings STRS with SEP into one pre-sized string.
(define (str-join-strs strs sep)
  (cond
    ((null? strs) "")
    ((null? (cdr strs)) (car strs))
    (else
     (let loop ((xs strs) (cnt 0) (total 0))
       (if (pair? xs)
           (loop (cdr xs) (fx+ cnt 1) (fx+ total (string-length (car xs))))
           (let* ((seplen (string-length sep))
                  (out (make-string (fx+ total (fx* seplen (fx- cnt 1)))))
                  (s0 (car strs))
                  (l0 (string-length s0)))
             (when (fx>? l0 0) (sa-string-copy-range! out 0 s0 0 l0))
             (let copy ((xs (cdr strs)) (pos l0))
               (if (pair? xs)
                   (let* ((s (car xs)) (sl (string-length s)))
                     (when (fx>? seplen 0) (sa-string-copy-range! out pos sep 0 seplen))
                     (let ((p1 (fx+ pos seplen)))
                       (when (fx>? sl 0) (sa-string-copy-range! out p1 s 0 sl))
                       (copy (cdr xs) (fx+ p1 sl))))
                   out))))))))

;; (str-replace-all pat repl s) / (str-replace pat repl s) — regex or literal.
(define (str-replace-all pat repl s)
  (let ((lit (literal-replace-text pat repl)))
    (cond
      (lit (str-replace-literal s lit repl))
      ((jolt-regex? pat) (rx-replace-all pat s repl))
      ;; literal match: a char/number match or replacement (str/replace s \a \b)
      ;; coerces to a string, as on the JVM.
      (else (str-replace-literal s (str-needle pat) (str-needle repl))))))
(define (str-replace-literal-first s a b)
  (let ((alen (string-length a)) (i (str-index-of s a 0)))
    (if (fx<? i 0) s
        (string-append (substring s 0 i) b (substring s (fx+ i alen) (string-length s))))))
(define (str-replace pat repl s)
  (let ((lit (literal-replace-text pat repl)))
    (cond
      (lit (str-replace-literal-first s lit repl))
      ((jolt-regex? pat) (re-replace (regex-t-irx pat) s repl #f))
      (else (str-replace-literal-first s (str-needle pat) (str-needle repl))))))

(def-var! "clojure.core" "str-upper" str-upper)
(def-var! "clojure.core" "str-lower" str-lower)
;; the var backs clojure.string/trim and blank?, so it is the isWhitespace rule;
;; String.trim reaches the <= space one directly.
(def-var! "clojure.core" "str-trim" str-trim*)
(def-var! "clojure.core" "str-triml" str-triml)
(def-var! "clojure.core" "str-trimr" str-trimr)
(def-var! "clojure.core" "str-find" str-find)
(def-var! "clojure.core" "str-last-find" str-last-find)
(def-var! "clojure.core" "str-reverse-b" str-reverse-b)
(def-var! "clojure.core" "str-join" str-join)
(def-var! "clojure.core" "str-split" str-split)
;; str-split-crlf-pvec and str-split-pvec are internal Chez-only helpers;
;; clojure.string/split, split-lines, and join bind directly to them in
;; post-prelude-str.ss.
(def-var! "clojure.core" "str-replace" str-replace)
(def-var! "clojure.core" "str-replace-all" str-replace-all)

;; (import — import-spec-of-fqn, chez-runtime-import, clojure.core/__import —
;; lives in ns.ss with the rest of the namespace model; it is shared with the
;; Gambit boot, which excludes this file.)
