;; regex-anchors.ss — java.util.regex's line anchors as O(1) SRE primitives (#1062).
;;
;; Java's `^`, `$` and `\Z` are defined over a SIX-character terminator set (\n,
;; \r, \r\n, NEL, LS, PS), and `\r\n` is ONE terminator, so an anchor has to look
;; at the unit before the position as well as the one or two after it.  irregex has
;; no such assertion, so regex-translate.ss expressed each of them as an SRE built
;; from `look-ahead` and `look-behind` — correct, but every evaluation ran the
;; general look-around machinery, and a look-behind additionally wrapped the chunk
;; and re-entered the matcher.  #1062 measured `(re-find #"$" line)` at 70x the
;; JVM's cost for exactly that reason; bounding the look-behind rescan
;; (regex-anchor-sre.scm) removed the quadratic term but left the constant.
;;
;; Every one of those assertions is decidable from at most three code units — the
;; one before the position and the two after it — so each is written here as a
;; direct predicate and compiled by regex-anchor-sre.scm into a single zero-width
;; test.  The SREs they replace stay in regex-translate.ss and are registered below
;; as the primitives' `sre-named-definitions` expansions, so every OTHER irregex
;; walker (sre-length-ranges, sre->nfa, sre->cset) still sees the full semantics and
;; needs no teaching; only the matcher takes the short path.
;;
;; Loaded from regex.ss after irregex.scm (for sre-named-definitions and the
;; chunker accessors) and after regex-translate.ss (for the SREs and Java's
;; terminator characters).

;; The code unit K units past i, or #f when the input ends before it.  Walks the
;; chunker so a chunked source answers the same as a string; the k=0, in-chunk case
;; is every anchor's hot path and is read straight off the string.
(define (%java-ahead cnk src str i end k)
  (if (and (eqv? k 0) (< i end))
      (string-ref str i)
      (let lp ((src src) (str str) (i i) (end end) (k k))
        (cond
          ((< i end)
           (if (eqv? k 0) (string-ref str i) (lp src str (+ i 1) end (- k 1))))
          (else
           (let ((src2 ((chunker-get-next cnk) src)))
             (and src2
                  (lp src2 ((chunker-get-str cnk) src2)
                      ((chunker-get-start cnk) src2)
                      ((chunker-get-end cnk) src2)
                      k))))))))

;; The code unit before i, or #f at the search origin — the same read the vendored
;; `bol` arm makes, so "no previous unit" means `bos` here exactly as it does there.
(define (%java-prev cnk init src str i)
  (if (> i ((chunker-get-start cnk) src))
      (string-ref str (- i 1))
      (chunker-prev-char cnk init src)))

(define (%java-terminator-after? ch)
  (and ch (or (eqv? ch #\newline) (eqv? ch #\return)
              (eqv? ch java-nel) (eqv? ch java-ls) (eqv? ch java-ps))))

;; MULTILINE `$`, wide terminators — regex-translate.ss's eol-sre-wide.
;; End of input, or before a terminator, except BETWEEN a \r and its \n: a CRLF is
;; one terminator and no anchor may sit inside it.
(define (%java-eol? cnk init src str i end matches)
  (let ((c0 (%java-ahead cnk src str i end 0)))
    (cond
      ((not c0) #t)
      ((eqv? c0 #\newline)
       (let ((p (%java-prev cnk init src str i)))
         (not (eqv? p #\return))))
      (else (%java-terminator-after? c0)))))

;; MULTILINE `^`, wide terminators — regex-translate.ss's bol-sre-wide.
;; After a terminator (or at the origin) and NOT at the very end of input: Java's
;; Caret returns false at endIndex before it looks at anything, which the SRE says
;; as a trailing `(look-ahead any)`.  Inside a CRLF is not a line start either.
(define (%java-bol? cnk init src str i end matches)
  (and (%java-ahead cnk src str i end 0)
       (let ((p (%java-prev cnk init src str i)))
         (cond
           ((not p) #t)                   ; bos
           ((eqv? p #\return)
            (not (eqv? (%java-ahead cnk src str i end 0) #\newline)))
           (else (or (eqv? p #\newline) (eqv? p java-nel)
                     (eqv? p java-ls) (eqv? p java-ps)))))))

;; `$` outside MULTILINE, and `\Z`, wide terminators — final-eol-sre-wide.
;; End of input, or before the FINAL terminator; again a CRLF is one terminator, so
;; the position between its halves is not "before a final \n".
(define (%java-final-eol? cnk init src str i end matches)
  (let ((c0 (%java-ahead cnk src str i end 0)))
    (cond
      ((not c0) #t)
      ((eqv? c0 #\return)
       (let ((c1 (%java-ahead cnk src str i end 1)))
         (or (not c1)
             (and (eqv? c1 #\newline) (not (%java-ahead cnk src str i end 2))))))
      ((eqv? c0 #\newline)
       (and (not (%java-ahead cnk src str i end 1))
            (not (eqv? (%java-prev cnk init src str i) #\return))))
      ((or (eqv? c0 java-nel) (eqv? c0 java-ls) (eqv? c0 java-ps))
       (not (%java-ahead cnk src str i end 1)))
      (else #f))))

;; The UNIX_LINES ((?d)) forms, whose terminator set is \n alone.  Multiline `$` is
;; already irregex's own `eol`, so only these two need a primitive.
(define (%java-bol-unix? cnk init src str i end matches)
  (and (%java-ahead cnk src str i end 0)
       (let ((p (%java-prev cnk init src str i)))
         (or (not p) (eqv? p #\newline)))))

(define (%java-final-eol-unix? cnk init src str i end matches)
  (let ((c0 (%java-ahead cnk src str i end 0)))
    (or (not c0)
        (and (eqv? c0 #\newline) (not (%java-ahead cnk src str i end 1))))))

;; ── \b and \B: ASCII word boundaries (#2042) ─────────────────────────────────
;; Since JDK 19 a word boundary is a change between a \w and a \W unit, and \w is
;; [a-zA-Z0-9_] without UNICODE_CHARACTER_CLASS — so é, ß and İ are not word
;; characters to \b, exactly as they are not to the \w beside it.  One JDK rule
;; survives from the Unicode-aware days (Pattern.Bound.check): a NON_SPACING_MARK
;; counts as a word character when the run of marks it belongs to follows a
;; Character.isLetterOrDigit — the combining acute in "e\u0301" is part of the
;; word, so \b falls after it, not inside the letter.  hasBaseCharacter scans back
;; no further than the region start, which is where the chunk starts.
(define (%java-ascii-word-unit? c)
  (or (and (char>=? c #\a) (char<=? c #\z)) (and (char>=? c #\A) (char<=? c #\Z))
      (and (char>=? c #\0) (char<=? c #\9)) (eqv? c #\_)))
(define (%java-nonspacing-mark? c)
  (and (char>? c #\x7f) (eq? (char-jdk-category c) 'Mn)))
;; Is there a letter or digit before index K (exclusive), past any marks?
(define (%java-mark-has-base? str lo k)
  (let lp ((k (fx- k 1)))
    (and (fx>=? k lo)
         (let ((c (string-ref str k)))
           (cond ((memq (char-jdk-category c) '(Lu Ll Lt Lm Lo Nd)) #t)
                 ((eq? (char-jdk-category c) 'Mn) (lp (fx- k 1)))
                 (else #f))))))
;; Are the units on either side of i word units?  Answers the two as one fixnum
;; (bit 1 the one before, bit 0 the one at i) so both primitives share the reads.
(define (%java-word-sides cnk init src str i end)
  (let ((lo ((chunker-get-start cnk) src))
        (p (%java-prev cnk init src str i))
        (c (%java-ahead cnk src str i end 0)))
    (fxior (if (and p (or (%java-ascii-word-unit? p)
                          (and (%java-nonspacing-mark? p) (fx>? i lo)
                               (%java-mark-has-base? str lo (fx- i 1)))))
               2 0)
           (if (and c (or (%java-ascii-word-unit? c)
                          (and (%java-nonspacing-mark? c) (fx<? i end)
                               (%java-mark-has-base? str lo i))))
               1 0))))
(define (%java-word-boundary? cnk init src str i end matches)
  (let ((w (%java-word-sides cnk init src str i end)))
    (or (fx=? w 1) (fx=? w 2))))
(define (%java-non-word-boundary? cnk init src str i end matches)
  (let ((w (%java-word-sides cnk init src str i end)))
    (or (fx=? w 0) (fx=? w 3))))

;; ── \G: the end of the previous match (#2041) ────────────────────────────────
;; java.util.regex's \G is Matcher.oldLast: where the previous successful find
;; ended, or — for the first find after a reset — where this search starts.  An
;; anchor only sees `init`, the region origin, so the position travels in the
;; match vector, which every search makes (or resets) for itself and hands to
;; every step: a scanning loop stores it there (rx-set-prev-match-end!, regex.ss,
;; which owns the slot) after the reset and before the search.  Nothing set means
;; a search with no previous match: the origin.
(define (%java-prev-match-end? cnk init src str i end matches)
  (eqv? i (or (rx-prev-match-end matches) (cdr init))))

;; The primitives: each one's predicate, the SRE every OTHER irregex walker reads
;; it as (registered in sre-named-definitions below), and how far past the
;; position it reads (a look-behind widens its chunk by that much so a forward
;; read sees the subject and not the wrap; see %lookbehind-assertion-ext).  This
;; table is the one list of them: regex-anchor-sre.scm asks it rather than naming
;; the symbols.
;;
;; \G's expansion is only a stand-in for the walkers — zero width, and a
;; look-around, so sre->nfa declines the DFA exactly as for the others — since
;; no SRE can say "where the previous find ended".  \b's ignores the mark rule
;; above; on the Chez host nothing matches through either expansion.
(define %java-anchor-table
  (list (list '%java-bol %java-bol? bol-sre-wide 3)
        (list '%java-eol %java-eol? eol-sre-wide 3)
        (list '%java-final-eol %java-final-eol? final-eol-sre-wide 3)
        (list '%java-bol-unix %java-bol-unix? bol-sre-unix 3)
        (list '%java-final-eol-unix %java-final-eol-unix? final-eol-sre-unix 3)
        (list '%java-word-boundary %java-word-boundary? java-word-boundary-sre 1)
        (list '%java-non-word-boundary %java-non-word-boundary? java-non-word-boundary-sre 1)
        (list '%java-prev-match-end %java-prev-match-end? '(look-ahead epsilon) 0)))

(define (%java-anchor-proc sre)
  (and (symbol? sre) (cond ((assq sre %java-anchor-table) => cadr) (else #f))))
(define (%java-anchor-ext sre)
  (cond ((assq sre %java-anchor-table) => cadddr) (else #f)))

;; ── Character classes as char SETS, not alternations (#1062) ──────────────────
;; java.util.regex's classes all reach irregex as `or`: the translator emits
;; `[a-z_]` as `(or (/ #\a #\z) #\_)`, `\w` as `(or alphanumeric #\_)`, and `\s` as
;; irregex's own `whitespace`, whose definition is another `or`.  irregex compiles
;; `(~ - & /)` into a char set but an `or` into a CHAIN of alternation closures,
;; each with its own failure continuation, so every class test walked the chain
;; instead of doing one binary search: `\s` cost ~70 ns per position where `[\s]`
;; written as a range cost ~26 ns, and #1062's per-line `\s`-anchored scans paid it
;; at every position of every line.
;;
;; An alternation of single code units is a char set — at one position at most one
;; branch can match, so there is nothing for leftmost-first order to decide, and no
;; branch can capture — and `sre->cset` already computes it.  This says when that
;; rewrite is legal.  It is deliberately narrow: a STRING leaf is refused, because
;; `sre->cset` widens "ab" to the set {a,b} while the matcher means the two-unit
;; sequence, and `w/case`/`w/nocase` are refused because the fold they ask for is
;; not the one `flags` carries at this point.
(define (%sre-cset-able? sre)
  (cond
    ((char? sre) #t)
    ((pair? sre)
     (and (memq (car sre) '(~ & - / or))
          (pair? (cdr sre))
          (let lp ((xs (cdr sre)))
            (or (null? xs)
                (and (if (eq? (car sre) '/) (char? (car xs)) (%sre-cset-able? (car xs)))
                     (lp (cdr xs)))))))
    ((symbol? sre)
     (let ((cell (assq sre sre-named-definitions)))
       (and cell (not (procedure? (cdr cell))) (%sre-cset-able? (cdr cell)))))
    (else #f)))

;; Can SRE match the empty string?  A repetition over a body that can is the
;; java.util.regex zero-length-iteration case: (?:c?)*, (x?)*y, (?:.*?|a)+.
;; irregex refuses some of these outright ("invalid sre: empty *") and, worse,
;; compiles the ones its own `sre-empty?` misses — a lazy body, a `{0,n}` body —
;; into a loop that never advances.  regex-anchor-sre.scm instead compiles every
;; repetition this answers #t for with the JVM's rule: an iteration that consumed
;; nothing ends the loop (jolt-0e5k).
;;
;; It only has to be SAFE: a #t for a body that cannot really match empty costs
;; the guard's bookkeeping and nothing else, so anything not modelled answers #t.
;; A #f has to be right, or the loop it guards is the unguarded one.
(define (%sre-nullable? sre)
  (define (all? xs) (or (null? xs) (and (%sre-nullable? (car xs)) (all? (cdr xs)))))
  (define (any? xs) (and (pair? xs) (or (%sre-nullable? (car xs)) (any? (cdr xs)))))
  (cond
    ((char? sre) #f)
    ((string? sre) (zero? (string-length sre)))
    ((symbol? sre)
     (not (or (memq sre '(any nonl)) (%sre-cset-able? sre))))
    ((pair? sre)
     (if (string? (car sre))
         #f                                    ; ("abc"), an enumerated char set
         (case (car sre)
           ((~ - & /) #f)                      ; a char set: exactly one unit
           ((seq : submatch $ atomic w/case w/nocase w/utf8 w/noutf8)
            (all? (cdr sre)))
           ((=> submatch-named) (all? (cddr sre)))
           ((or) (any? (cdr sre)))
           ((+ +?) (all? (cdr sre)))
           ((= >=) (or (eqv? (cadr sre) 0) (all? (cddr sre))))
           ((** **?) (or (eqv? (cadr sre) 0) (all? (cdddr sre))))
           (else #t))))                        ; * *? ? ?? look-around backref ...
    (else #t)))

;; Nothing above reaches the matcher until the translator emits the primitives,
;; and it only does that once this says the host can compile them — a host that
;; takes regex-translate.ss without this file (the Gambit boot) must keep getting
;; the look-around SREs.
(jr-use-anchor-prims!)

;; Registering the expansions is what keeps the rest of irregex ignorant of these
;; symbols: sre-length-ranges ERRORS on an unknown one, and sre->nfa answers #f,
;; which would silently drop the DFA.  Each expansion still contains a look-around,
;; so sre->nfa declines exactly as it declined the SRE these replaced — the engine
;; choice for an anchored pattern is unchanged, only its matcher is faster.
(define sre-named-definitions
  (append (map (lambda (e) (cons (car e) (caddr e))) %java-anchor-table)
          sre-named-definitions))
