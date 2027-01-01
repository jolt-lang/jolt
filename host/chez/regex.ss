;; regex on Chez via vendored irregex.
;;
;; Chez has no regex at all. We vendor
;; Alex Shinn's irregex (vendor/irregex, BSD) — a portable Scheme regex with
;; PCRE/Java-style STRING patterns — and wrap jolt's re-* surface over it.
;;
;; irregex maps cleanly onto the Clojure fns: irregex-match is an anchored
;; whole-string match (= re-matches), irregex-search finds the first match
;; anywhere (= re-find), irregex-match-substring extracts group N (0 = whole).
;; Results follow Clojure shape: a 0-group match is the whole string; a grouped
;; match is a jolt VECTOR [whole g1 ...] (a non-participating group is nil); a nil
;; result is jolt-nil; re-seq is a jolt seq (nil when there are no matches).
;;
;; The re-* fns are def-var!'d into clojure.core so prelude / -e code resolves
;; them at runtime (they're NOT subset native-ops: irregex's Unicode/property-
;; class semantics keep them out
;; of the subset-parity corpus). Loaded from rt.ss after def-var! is defined.

;; irregex.scm is portable R[457]RS; it relies on the Chez-compat preamble at
;; the top of rt.ss (expression-position cond-expand, lone-string `error`),
;; which every load path runs before this file.
(load "vendor/irregex/irregex.scm")
;; …and jolt's replacement for its NFA->DFA conversion: the vendored one is
;; quadratic in the DFA size and unbounded in work, which made a large
;; alternation take seconds (or never finish) on its first match. See the file.
(load "host/chez/regex-dfa.ss")
;; …and java.util.regex's line anchors as O(1) zero-width primitives: expressed as
;; the look-around SREs they are equivalent to, `^`/`$`/`\Z` paid the general
;; look-around machinery at every candidate position. See the file (#1062).
(load "host/chez/java/regex-anchors.ss")
;; …and its SRE compiler, which compiles those primitives and bounds the vendored
;; look-behind: that look-behind rescans from the chunk start, which made any
;; pattern containing one quadratic. See the file (#1062).
(load "host/chez/java/regex-anchor-sre.scm")


;; A jolt regex value: the source string (for printing / str) + the LAZILY
;; compiled irregex. regex? recognizes it; the printer renders #"source".
;; Construction parses the pattern — a malformed pattern throws
;; PatternSyntaxException at re-pattern, like the JVM — but the engine build
;; waits for the first match: a namespace full of `def`'d patterns loads for
;; the price of parsing, and a pattern that is never matched never compiles.
;; (An HTTP-client middleware regex measured at hundreds of ms of app startup
;; on one host motivated this; the cost now lands on first use or never.)
;; The irx-cell starts #f and is filled through regex-t-irx below; the fill is
;; a single store of an interned value, so a racing double-fill is benign.
;; split-cell caches the pattern's split classification (computed lazily once
;; per regex-t by regex-t-split-plan) so repeated str/split and str/replace
;; calls skip re-parsing the pattern source and bypass irregex for common
;; splitters (#"\s+", #"\s", #"\r?\n", literals, simple char/class +).
;; search-cell caches the pattern's search plan (computed lazily once per
;; regex-t by regex-t-search-plan) for re-find, re-seq, and character-class
;; scans in replace and split:
;; pure literals, backtracking-free flat-segment/pivot scanners, or literal/
;; first-char prefilters over irregex.
(define-record-type regex-t
  (fields source (mutable irx-cell) (mutable split-cell) (mutable search-cell))
  (nongenerative jolt-regex-v4))
;; A capturing pattern is compiled with irregex's BACKTRACKING matcher ('backtrack),
;; not its DFA. java.util.regex is itself a leftmost-first backtracking engine, so
;; this matches the JVM's submatch semantics; irregex's DFA is POSIX leftmost-longest
;; and, worse, leaks a non-participating alternation group's capture (e.g.
;; #"(?:([0-9])|([0-9])r([0-9]+))" on "2r11" left group 1 = "2"), which broke
;; tools.reader's number reader.
;;
;; A NON-capturing pattern used to keep the DFA unconditionally, and that was
;; wrong twice over (#1062). Leftmost-longest is visible without any groups — the
;; JVM answers "a" for (re-find #"a|ab" "ab") and the DFA answered "ab" — and the
;; DFA is not the fast engine for most patterns either: its transition lookup
;; walks a list of char sets per character, so a literal or a class repetition
;; measured 3-8x the backtracking matcher on the same input (#"zzz" 17 ms vs
;; 2.8 ms over 5k lines, #"[0-9]+" 30 ms vs 3.8 ms).
;;
;; What the DFA IS for is the one shape backtracking is bad at: an unbounded
;; repetition with more pattern after it, where a failed match retries that
;; repetition from every start position. #".*z" over a line with no z is quadratic
;; — 268 ms against the DFA's 16 ms, and babashka, itself a backtracking engine,
;; takes 234 ms. So the DFA is kept for exactly those patterns and the
;; backtracking matcher takes the rest, which is both faster and the JVM's own
;; answer. sre-linear-backtrack? below is the test, and it is a WHITELIST: a shape
;; it does not model keeps the DFA.
;;
;; Even there the DFA only answers WHERE the first match starts, which both
;; semantics agree on; the backtracking matcher irx-build attaches runs from
;; that start and decides where the match ends (jolt-6gkc). Keeping the DFA's own
;; end made #"[ab]|c*.+" answer "bb" on "bb" where the JVM answers "b".
;;
;; Which engine a pattern needs is read off its SRE, so each pattern builds
;; exactly one engine, at first use.

;; Compile a Java/Clojure pattern string → a regex-t. The pattern is parsed into an
;; irregex SRE via regex-translate.ss's java-pattern->sre, which handles the full
;; Java regex feature set: escapes, char classes, Unicode \p{...}, quantifiers,
;; groups, flags, anchors, etc. The pattern is parsed ONCE and emitted as SRE
;; directly, so features compose correctly.
;; Is the list X a set of characters? There is no node to look for in one, and a
;; case-insensitive pattern has one for each of its letters.
(define (sre-char-set? x) (memq (car x) '(/ ~ & -)))
;; Does SRE hold a node whose head is in HEADS?
(define (sre-has-head? sre heads)
  (let walk ((x sre))
    (and (pair? x)
         (not (sre-char-set? x))
         (or (and (memq (car x) heads) #t)
             (let lp ((xs (cdr x)))
               (and (pair? xs) (or (walk (car xs)) (lp (cdr xs)))))))))
(define (sre-has-backref? sre) (sre-has-head? sre '(backref backref-ci)))
(define (sre-has-group? sre) (sre-has-head? sre '(submatch submatch-named => backref backref-ci)))

;; Can the backtracking matcher run this SRE in linear time per start position?
;;
;; It cannot when an UNBOUNDED repetition has consuming pattern after it: the
;; repetition takes everything, the tail fails, and it gives a unit back and
;; retries, once per start position. That is the #".*z" shape, and it is the only
;; shape jolt keeps irregex's DFA for (see the engine note above). Two sources of
;; it: a repetition followed by something that can consume, and a repetition
;; nested inside another (#"(?:a+)+"), whose retries multiply.
;;
;; A WHITELIST, deliberately: an SRE shape not modelled here answers #f and keeps
;; the DFA, so a new translator output can only cost speed, never correctness.
;;
;; A trailing ASSERTION does not count as pattern after the repetition. It can
;; still fail and make the repetition give units back, so #"\s+$" is not strictly
;; linear — but no pattern containing an assertion can have a DFA in the first
;; place (irregex's sre->nfa answers #f for `bos`, `eol`, a look-around and jolt's
;; own anchor primitives alike), so refusing those here would change nothing
;; except to make irregex build the NFA twice before giving up.
(define (sre-zero-width? x)
  (cond ((symbol? x)
         ;; the %java- names are regex-anchors.ss's primitives; this file is
         ;; shared with the Gambit host, which has no table to ask
         (and (memq x '(epsilon bos eos bol eol bow eow nwb commit
                        %java-bol %java-eol %java-final-eol
                        %java-bol-unix %java-final-eol-unix
                        %java-word-boundary %java-non-word-boundary
                        %java-prev-match-end))
              #t))
        ((pair? x)
         (case (car x)
           ((look-ahead neg-look-ahead look-behind neg-look-behind) #t)
           ((seq : submatch $ => submatch-named atomic)
            (let lp ((xs (cdr x)))
              (or (null? xs) (and (sre-zero-width? (car xs)) (lp (cdr xs))))))
           ((or) (let lp ((xs (cdr x)))
                   (or (null? xs) (and (sre-zero-width? (car xs)) (lp (cdr xs))))))
           (else #f)))
        (else #f)))

(define (sre-unbounded-rep? x)
  (and (pair? x)
       (or (and (memq (car x) '(* + *? +? >= >=? word+)) #t)
           (and (memq (car x) '(** **?)) (not (number? (caddr x)))))))

(define (sre-has-unbounded-rep? x)
  (and (pair? x)
       (not (sre-char-set? x))
       (or (sre-unbounded-rep? x)
           (let lp ((xs (cdr x)))
             (and (pair? xs) (or (sre-has-unbounded-rep? (car xs)) (lp (cdr xs))))))))

(define (sre-linear-backtrack? sre)
  (let walk ((x sre))
    (cond
      ((char? x) #t)
      ((string? x) #t)
      ((symbol? x) #t)                       ; a named class or an assertion
      ((not (pair? x)) #f)
      ((string? (car x)) #t)                 ; ("abc"), an enumerated char set
      (else
       (case (car x)
         ((/ ~ & -) #t)                      ; a char set: one unit, no retry
         ((seq : submatch $ => submatch-named atomic)
          ;; every element safe, and nothing that can consume after a repetition
          (let lp ((xs (if (memq (car x) '(=> submatch-named)) (cddr x) (cdr x))))
            (cond ((null? xs) #t)
                  ((not (walk (car xs))) #f)
                  ((and (sre-has-unbounded-rep? (car xs))
                        (let tail ((ys (cdr xs)))
                          (and (pair? ys)
                               (or (not (sre-zero-width? (car ys))) (tail (cdr ys))))))
                   #f)
                  (else (lp (cdr xs))))))
         ((or) (let lp ((xs (cdr x)))
                 (or (null? xs) (and (walk (car xs)) (lp (cdr xs))))))
         ((? ??) (let ((body (sre-sequence (cdr x))))
                   (and (walk body) (not (sre-has-unbounded-rep? body)))))
         ((* + *? +? word+)
          ;; a repetition whose body repeats is the #"(?:a+)+" blowup
          (let ((body (sre-sequence (cdr x))))
            (and (walk body) (not (sre-has-unbounded-rep? body)))))
         ((** **?)
          (let ((body (sre-sequence (cdddr x))))
            (and (number? (cadr x)) (number? (caddr x))
                 (walk body) (not (sre-has-unbounded-rep? body)))))
         ((=) (let ((body (sre-sequence (cddr x))))
                (and (number? (cadr x)) (walk body)
                     (not (sre-has-unbounded-rep? body)))))
         (else #f))))))

(define regex-cache (make-hashtable string-hash string=?))
(define regex-cache-mutex (make-mutex 'regex-cache))

;; A pattern the engine will not compile is a PatternSyntaxException, the same
;; catchable thing the JVM throws — not the raw internal error, which surfaced as
;; an unnamed condition no (catch PatternSyntaxException …) could see.
;; The exact string java.util.regex.PatternSyntaxException.getMessage() builds:
;; the description, " near index N" ONLY when N >= 0, a newline, the whole pattern,
;; and — when N lands inside the pattern — another newline and a caret under that
;; column. The caret padding is one character per column before N: a space, or a
;; tab where the pattern has a tab (PatternSyntaxException.java). N is an index
;; into the pattern's CODE POINTS (Pattern parses those), but getMessage measures
;; and pads it against the Java String's UTF-16 units, so a supplementary
;; character before N is two columns of padding and counts two toward the
;; "inside the pattern" test — a JDK quirk, reproduced.
(define (pattern-syntax-message desc idx source)
  (define (units c) (if (> (char->integer c) #xFFFF) 2 1))
  (define utf16-length
    (let loop ((k 0) (u 0))
      (if (>= k (string-length source)) u (loop (+ k 1) (+ u (units (string-ref source k)))))))
  (string-append
   desc
   (if (and (integer? idx) (>= idx 0))
       (string-append " near index " (number->string idx))
       "")
   "\n" source
   (if (and (integer? idx) (>= idx 0) (< idx utf16-length))
       (string-append
        "\n"
        (let loop ((k 0) (u 0) (pad ""))
          (if (or (>= u idx) (>= k (string-length source)))
              pad
              (let ((c (string-ref source k)))
                (loop (+ k 1) (+ u (units c))
                      (string-append pad (if (char=? c #\tab) "\t" " ")
                                     (if (and (= (units c) 2) (< (+ u 1) idx)) " " ""))))))
        "^")
       "")))

(define (regex-syntax-error source e)
  (let ((desc (if (java-pattern-error? e)
                  (java-pattern-error-desc e)
                  (guard (e2 (#t "Unsupported pattern")) (condition-message-of e))))
        (idx (if (java-pattern-error? e) (java-pattern-error-index e) 0)))
    (jolt-throw
     (jolt-host-throwable/detail "java.util.regex.PatternSyntaxException"
       (if (java-pattern-error? e)
           (pattern-syntax-message desc idx source)
           (string-append desc " near index 0\n" source))
       (vector desc idx source)))))

(define (condition-message-of e)
  (if (and (condition? e) (message-condition? e)) (condition-message e) "Unsupported pattern"))

;; Each regex-cache entry is a 6-slot vector:
;;   #(irx-or-#f sre backtrack? search-plan-or-#f anchored-irx-or-#f flags)
;; Slots 0 and 4 are filled lazily once by regex-entry-irx under regex-cache-mutex;
;; slot 3 is filled lazily once by regex-compiled-search-plan.
;; The HIT is read without the mutex and only a miss takes it, then
;; re-reads under it: every (jolt-regex "src") — which is what a #"…" literal
;; evaluates each time it is reached — comes through here, and with the lookup
;; inside the lock eight threads matching literals ran 24x slower per thread
;; than one. A string-keyed hashtable read racing a locked writer answers stale
;; or not-found, never a torn entry (the class-graph caches read the same way),
;; and a not-found just takes the locked path. A pattern that fails raises out of
;; the region, which releases the mutex on the way.
(define (regex-parsed-entry source)
  (or (hashtable-ref regex-cache source #f)
      (jolt-with-mutex regex-cache-mutex
        (or (hashtable-ref regex-cache source #f)
            (let ((entry (guard (e (#t (regex-syntax-error source e)))
                           (let-values (((sre flags) (java-pattern-parse source)))
                             (vector #f sre
                                     (or (sre-has-group? sre) (sre-linear-backtrack? sre))
                                     #f #f (flags->bits flags))))))
              (hashtable-set! regex-cache source (jolt-published entry))
              entry)))))

;; The irregex of an SRE, with two adjustments made before it is cached.
;;
;; A DFA-compiled pattern also gets the BACKTRACKING matcher, in the irregex's
;; otherwise empty nfa slot. The DFA is POSIX leftmost-longest and only finds
;; where a match starts; regex-dfa.ss's search runs this matcher from there, so
;; the match ends where java.util.regex's would (jolt-6gkc: #"[ab]|c*.+" on "bb"
;; is "b", the first alternative, not the DFA's "bb"). Building it is cheap: the
;; matcher is closures over the SRE, not an automaton.
;;
;; And ~consumer? is kept only on a pattern anchored at the start of input.
;; irregex also sets it on one that ENDS in `.*`, on the reasoning that a match
;; runs to the end of the input so there is nothing left to find — but #"(?s).*"
;; finds "" at the end after "c", and (.find m 1) on #"(?s)b.*" over "ab" finds
;; "b". The scan loops below stop at a consumer, so both came back nil.
(define (irx-build sre backtrack?)
  (let ((irx (if backtrack? (irregex sre 'backtrack) (irregex sre))))
    (when (irregex-dfa irx)
      (vector-set! irx 3 (irregex-nfa (irregex sre 'backtrack))))
    (when (and (flag-set? (irregex-flags irx) ~consumer?) (not (sre-bos? sre)))
      (vector-set! irx 4 (flag-clear (irregex-flags irx) ~consumer?)))
    irx))

;; the built engine for source, compiling once on first demand into SLOT of its
;; entry, from what SRE-OF makes of the pattern's SRE. A capturing
;; pattern gets irregex's BACKTRACKING matcher (see the engine note above); a
;; group-free one keeps the fast DFA. An engine-build failure on an SRE the
;; parser accepted still surfaces as PatternSyntaxException, just at first use.
(define (regex-entry-irx source slot sre-of)
  (let ((entry (regex-parsed-entry source)))
    (or (vector-ref entry slot)
        (jolt-with-mutex regex-cache-mutex
          (let ((entry (or (hashtable-ref regex-cache source #f) entry)))
            (or (vector-ref entry slot)
                (let ((irx (guard (e (#t (regex-syntax-error source e)))
                             (irx-build (sre-of (vector-ref entry 1)) (vector-ref entry 2)))))
                  (vector-set! entry slot (jolt-published irx))
                  irx)))))))
(define (regex-compiled-irx source) (regex-entry-irx source 0 (lambda (sre) sre)))
;; The same engine for the pattern after a bos, which irregex tries where the search
;; starts and nowhere else.
(define (regex-anchored-irx source) (regex-entry-irx source 4 (lambda (sre) (list 'seq 'bos sre))))

(define (jolt-regex source)
  (regex-parsed-entry source)        ; eager syntax validation, no engine build
  (make-regex-t source #f #f #f))

;; every reader of a regex's engine comes through here; first read compiles.
(define (regex-t-irx r)
  (or (regex-t-irx-cell r)
      (let ((irx (regex-compiled-irx (regex-t-source r))))
        (regex-t-irx-cell-set! r irx)
        irx)))

(define (jolt-regex? x) (regex-t? x))
(define (jolt-re-pattern x)
  (cond ((regex-t? x) x)
        ((string? x) (jolt-regex x))
        (else (jolt-cast-throw x "java.lang.String"
                               (jolt-null-invoke "String.isEmpty()" "this.pattern")))))

;; Group N's text of match M, or #f for a group that took no part (#1713). A
;; match over a plain string carries irregex's string chunker, whose chunk is
;; (str start end) with absolute indices, so the group is one substring of
;; str: irregex-match-substring reached the same substring through its index
;; check and the chunker's closures, ~50 ns of a ~95 ns .group against the
;; JVM's 6. Any other chunker goes through irregex. N is a valid group index.
;; The slots are read with fixnum arithmetic: irregex's own accessors
;; (irregex.scm %irregex-match-start-chunk and friends: group n's start chunk,
;; start index, end chunk and end index at 3+4n .. 6+4n) and its
;; irregex-match-num-submatches use generic + * quotient, which cost more than
;; the substring.
(define (irx-group-substring m n)
  (if (eq? (vector-ref m 1) irregex-basic-string-chunker)   ; irregex-match-chunker
      (let* ((b (fx+ 3 (fx* n 4))) (sc (vector-ref m b)))
        (and sc
             (substring (car sc) (vector-ref m (fx+ b 1)) (vector-ref m (fx+ b 3)))))
      (irregex-match-substring m n)))
;; irregex-match-num-submatches, in fixnums
(define (irx-num-submatches m) (fx- (fxquotient (fx- (vector-length m) 3) 4) 2))
;; An irregex match -> the Clojure result: whole string (no groups) or the
;; [whole g1 ... gn] vector (nil for a non-participating group).
;; The groups vector is built straight into its slot vector: it used to go
;; through a list and apply (a cons per group plus the list->vector copy) on
;; every capturing match.
;; Fast irx-result: specialize 0/1/2-group matches over basic string chunker
;; to avoid per-group chunker dispatch and intermediate loops.
(define (irx-result m)
  (let ((n (irx-num-submatches m)))
    (if (eq? (vector-ref m 1) irregex-basic-string-chunker)
        (let ((s (car (vector-ref m 3))))
          (cond
            ((sa-ufx=? n 0)
             (substring s (sa-uvector-ref m 4) (sa-uvector-ref m 6)))
            ((sa-ufx=? n 1)
             (let ((sc1 (sa-uvector-ref m 7)))
               (mk-pvec 2 pv-bits pv-empty-node
                        (vector (substring s (sa-uvector-ref m 4) (sa-uvector-ref m 6))
                                (if sc1 (substring s (sa-uvector-ref m 8) (sa-uvector-ref m 10)) jolt-nil))
                        #f)))
            ((sa-ufx=? n 2)
             (let ((sc1 (sa-uvector-ref m 7))
                   (sc2 (sa-uvector-ref m 11)))
               (mk-pvec 3 pv-bits pv-empty-node
                        (vector (substring s (sa-uvector-ref m 4) (sa-uvector-ref m 6))
                                (if sc1 (substring s (sa-uvector-ref m 8) (sa-uvector-ref m 10)) jolt-nil)
                                (if sc2 (substring s (sa-uvector-ref m 12) (sa-uvector-ref m 14)) jolt-nil))
                        #f)))
            (else
             (let ((out (make-vector (sa-ufx+ n 1))))
               (sa-uvector-set! out 0 (substring s (sa-uvector-ref m 4) (sa-uvector-ref m 6)))
               (let loop ((i 1) (b 7))
                 (if (sa-ufx<? n i)
                     (make-pvec out)
                     (let ((sc (sa-uvector-ref m b)))
                       (sa-uvector-set! out i
                         (if sc
                             (substring s (sa-uvector-ref m (sa-ufx+ b 1)) (sa-uvector-ref m (sa-ufx+ b 3)))
                             jolt-nil))
                       (loop (sa-ufx+ i 1) (sa-ufx+ b 4)))))))))
        (if (fx=? n 0)
            (irregex-match-substring m 0)
            (let ((out (make-vector (fx+ n 1))))
              (let loop ((i 0))
                (if (fx>? i n)
                    (make-pvec out)
                    (let ((s (irregex-match-substring m i)))
                      (vector-set! out i (if s s jolt-nil))
                      (loop (fx+ i 1))))))))))

;; re-matches, re-find and re-seq answer nil for a nil string, as the
;; clojure.string searches do (nil-punning; the JVM throws
;; NullPointerException, a :permissive divergence). A nil pattern still throws.
;; re-matcher casts its pattern: a string there is re-pattern's to compile.
(define (rx-check-pattern re)
  (unless (regex-t? re)
    (jolt-cast-throw re "java.util.regex.Pattern"
                     (jolt-null-invoke "java.util.regex.Pattern.matcher(java.lang.CharSequence)" "re"))))
(define (rx-check-matcher m method)
  (unless (matcher-t? m)
    (jolt-cast-throw m "java.util.regex.Matcher"
                     (jolt-null-invoke (string-append "java.util.regex.Matcher." method) "m"))))
(define (jolt-re-matches re s)
  (rx-check-pattern re)
  (if (jolt-nil? s) jolt-nil (jolt-re-matches* re s)))
(define (jolt-re-matches* re s)
  (let* ((s (rx-charseq->string s))
         (m (irregex-match (regex-t-irx (jolt-re-pattern re)) s)))
    (if m (irx-result m) jolt-nil)))

;; A stateful matcher (java.util.regex.Matcher): the compiled pattern, the target
;; string, the next search position, the last successful irregex match, and the
;; REGION the matcher is confined to. re-find over a matcher steps through
;; non-overlapping matches; re-groups returns the groups of the last one.
;;
;; The region is [rstart, rend) and defaults to the whole string. Under the JVM's
;; default anchoring bounds ^ and $ match AT the region's edges, and that is what
;; irregex gives for free: an (irregex-search irx s from rend) chunks the string
;; as (s from rend), so bos sits at the search origin and eos at the region end.
;; The consumer guard below is what keeps ^ from re-anchoring at a resumed scan
;; position instead of the region start.
;; A matcher OWNS its match machinery: one irregex match vector (allocated at
;; the first search, reset before each — the way irregex-fold reuses its own)
;; and one (string start end) source triple, rebuilt only when the region
;; changes. Each find used to allocate both, plus a chunker cons, before any
;; matching: ~200 bytes per attempt on the call a tokenizer makes per token.
;; `last` is that same vector after a hit — .group/.start/.end read the LAST
;; match, as on the JVM — and #f after a miss, so a stale read is a "No match
;; found" rather than the previous match. test/chez/regex-matcher-test.ss.
(define-record-type matcher-t
  (fields irx str (mutable pos) (mutable last) (mutable rstart) (mutable rend)
          (mutable matches) (mutable src))
  (nongenerative jolt-matcher-v3))
(define (matcher-matches! m)
  (or (matcher-t-matches m)
      (let ((mm (irregex-new-matches (matcher-t-irx m))))
        (matcher-t-matches-set! m mm)
        mm)))
;; The source triple (string start end) irregex's string chunker reads, and the
;; (triple . origin) pair the search starts from, allocated once per matcher
;; and UPDATED IN PLACE when the region moves — a tokenizer sets the region
;; before every attempt, and a rebuilt triple per attempt was 64 bytes of the
;; ~200 this file's header counts. In place is sound because irregex reads the
;; triple only during a search and no search is in flight when the region is
;; set (a matcher is one thread's cursor, as on the JVM).
(define (matcher-src! m)
  (or (matcher-t-src m)
      (let* ((src (list (matcher-t-str m) (matcher-t-rstart m) (matcher-t-rend m)))
             (init (cons src (matcher-t-rstart m))))
        (matcher-t-src-set! m init)
        init)))
(define (matcher-region-set! m a b)
  (matcher-t-rstart-set! m a)
  (matcher-t-rend-set! m b)
  (let ((init (matcher-t-src m)))
    (when init
      (let ((src (car init)))
        (set-car! (cdr src) a)
        (set-car! (cddr src) b)
        (set-cdr! init a)))))
;; The matcher's own search: irx-search-from's body over the matcher's reused
;; vector and triple. Answers the match vector (the matcher's own) or #f.
;; \G anchors where the last successful find ended — read before the reset,
;; since `last` IS this vector — or, with none since the reset, where this search
;; starts, as Matcher.oldLast does.
(define (matcher-search! m i)
  (let ((irx (matcher-t-irx m)) (origin (matcher-t-rstart m)))
    (and (or (= i origin) (not (flag-set? (irregex-flags irx) ~consumer?)))
         (let* ((init (matcher-src! m))
                (last (matcher-t-last m))
                (prev-end (if last (irregex-match-end-index last 0) i))
                (matches (matcher-matches! m)))
           (irregex-reset-matches! matches)
           (irregex-match-chunker-set! matches irregex-basic-string-chunker)
           (rx-set-prev-match-end! matches prev-end)
           (irregex-search/matches irx irregex-basic-string-chunker
                                   init (car init) i matches)))))
;; EVERY regex entry point takes a CharSequence on the JVM, not just a String, and
;; a library matching over a WINDOW of a larger string passes its own
;; implementation rather than copying — instaparse's Segment is a deftype with
;; length/charAt/subSequence/toString. irregex works on Scheme strings, so realize
;; one: a deftype or reify through own-charseq->string (records-coll.ss), a host CharSequence
;; (StringBuilder) through the str registry that already renders its content for
;; (str sb). The class graph is what decides, so a host type that is NOT a
;; CharSequence — a StringWriter is a Writer — still gets the cast error it would
;; have got from jolt-need-str, as on the JVM. Forward refs resolve at call time.
(define (rx-host-charseq->string s)
  (let ((cls (guard (e (#t #f)) (jolt-class-name s))))
    (and (string? cls) (jch-isa? cls "java.lang.CharSequence")
         (let ((content (guard (e (#t #f)) (jolt-object-content s))))
           (and (string? content) content)))))
(define (rx-charseq->string s)
  (cond ((string? s) s)
        ((own-charseq->string s))
        ((rx-host-charseq->string s))
        (else (jolt-cast-throw s "java.lang.CharSequence"
                               (jolt-null-invoke "java.lang.CharSequence.length()" "this.text")))))
(define (jolt-re-matcher re s)
  (rx-check-pattern re)
  (let ((s (rx-charseq->string s)))
    (make-matcher-t (regex-t-irx (jolt-re-pattern re)) s 0 #f 0 (string-length s) #f #f)))
(define (jolt-matcher? x) (matcher-t? x))

;; java.util.regex.Pattern.flags(): what the pattern's own (?…) groups have set where
;; it ends. A pattern is compiled from its source alone, so the flags Pattern/compile
;; was given are among them (pattern-flags-source writes them as a group), LITERAL
;; excepted, which has no letter.
(define (rx-flags re) (vector-ref (regex-parsed-entry (regex-t-source re)) 5))

;; re-find: stateless over (re s), or stateful over a matcher (advance + remember).
(define jolt-re-find
  (case-lambda
    ((re s)
     (rx-check-pattern re)
     (if (jolt-nil? s)
         jolt-nil
         (let* ((pat re)
                (str (if (string? s) s (rx-charseq->string s))))
           (rx-find-with-plan (regex-t-search-plan pat) str))))
    ((m)
     (rx-check-matcher m "find()")
     (let ((mm (matcher-find! m)))
       (if mm (irx-result mm) jolt-nil)))))

;; re-groups: the groups of the matcher's last successful find. Throws when no
;; match has succeeded, Clojure's IllegalStateException "No match found" from
;; the .group it calls.
(define (jolt-re-groups m)
  (rx-check-matcher m "groupCount()")
  (let ((last (matcher-t-last m)))
    (if last (irx-result last) (jolt-matcher-no-match))))

;; java.util.regex.Matcher methods over a matcher-t. .matches anchors a full-region
;; match and remembers it for .group; .group n returns submatch n (0 = whole) or
;; nil; .groupCount is the pattern's capturing-group count.
(define (jolt-matcher-matches m)
  (let ((mm (irregex-match (matcher-t-irx m) (matcher-t-str m)
                           (matcher-t-rstart m) (matcher-t-rend m))))
    ;; like .lookingAt, anchored at the region start rather than the find cursor,
    ;; and a success moves the cursor past the match so a following .find resumes
    ;; where the JVM's would instead of re-finding what was just matched.
    (if mm (matcher-note-match! m mm) (begin (matcher-t-last-set! m #f) #f))))
;; .group before a successful match is the JVM's IllegalStateException, message
;; and all. It used to be a bare ex-info, which a (catch IllegalStateException …)
;; could not select — the same shape of bug as a raw host condition escaping.
(define (jolt-matcher-no-match)
  (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException" "No match found")))
;; .group with a group number in range is the common call (tools.reader reads
;; every number literal through eight of them): no rest list, and no index
;; check beyond the bounds test itself. Anything else (a name, an index out of
;; range, no match yet) takes the general path and its JVM-worded errors.
(define jolt-matcher-group
  (case-lambda
    ((m) (jolt-matcher-group-n m 0))
    ((m n) (jolt-matcher-group-n m n))
    ((m . n) (apply jolt-matcher-group-slow m n))))
(define (jolt-matcher-group-n m n)
  (let ((last (matcher-t-last m)))
    (if (and last (fixnum? n) (fx>=? n 0) (fx<=? n (irx-num-submatches last)))
        (let ((s (irx-group-substring last n))) (if s s jolt-nil))
        (jolt-matcher-group-slow m n))))
(define (jolt-matcher-group-slow m . n)
  (let ((last (matcher-t-last m)))
    (if last
        (let* ((arg (if (pair? n) (car n) 0))
               (s (irx-group-substring last (matcher-group-ref last arg))))
          (if s s jolt-nil))
        (jolt-matcher-no-match))))
(define (jolt-matcher-group-count m) (irregex-num-submatches (matcher-t-irx m)))
;; RT.nth reads a Matcher as its last match: (nth m i) is (.group m i), with
;; .group's own errors ("No match found", "No group 3"). With notFound, an index
;; past the pattern's last group answers notFound, and so does a negative one,
;; which RT.nthFrom tests before it looks at the type.
(define %rx-nth jolt-nth)
(set! jolt-nth
  (case-lambda
    ((coll i) (if (matcher-t? coll)
                  (let ((i (->idx i))) (index-int-check! i) (jolt-matcher-group coll i))
                  (%rx-nth coll i)))
    ((coll i d) (if (matcher-t? coll)
                    (begin
                      (let ((i (->idx i)))
                        (index-int-check! i)
                        (if (and (fx>=? i 0) (fx<=? i (jolt-matcher-group-count coll)))
                            (jolt-matcher-group coll i)
                            d)))
                    (%rx-nth coll i d)))))
;; The submatch index a Matcher group argument names: a String is a group NAME
;; (name-only, as on the JVM: an unknown one is IllegalArgumentException even
;; when it looks like a number, and nil is the NPE Objects.requireNonNull
;; raises), anything else a group number. group/start/end all read through here.
(define (matcher-group-ref mm arg)
  (cond
    ((string? arg)
     (let ((p (assq (string->symbol arg) (irregex-match-names mm))))
       (if p
           (cdr p)
           (jolt-throw (jolt-host-throwable
                        "java.lang.IllegalArgumentException"
                        (string-append "No group with name <" arg ">"))))))
    ((jolt-nil? arg) (jolt-throw (jolt-host-throwable "java.lang.NullPointerException" "Group name")))
    (else (matcher-group-index mm arg))))
;; A group number as the index irregex takes, or the JVM's IndexOutOfBounds
;; ("No group N") when it is negative or past the match's group count. Every
;; numbered-group read on a Matcher (group/start/end) goes through here.
(define (matcher-group-index mm n)
  (let ((i (->idx n)))
    (if (and (fixnum? i) (fx>=? i 0) (fx<=? i (irregex-match-num-submatches mm)))
        i
        (jolt-throw (jolt-host-throwable
                     "java.lang.IndexOutOfBoundsException"
                     (string-append "No group " (jolt-str-render-one i)))))))
;; .start(g)/.end(g) of the last match: -1 for a group that took no part in it,
;; as the JVM answers (irregex says #f).
(define (jolt-matcher-bound m n end?)
  (let ((mm (matcher-t-last m)))
    (if mm
        (let* ((i (matcher-group-ref mm n))
               (b (if end? (irregex-match-end-index mm i) (irregex-match-start-index mm i))))
          (if b b -1))
        (jolt-matcher-no-match))))
;; .lookingAt: anchored at the region START, matching a PREFIX — the middle ground
;; between .matches (the whole region) and .find (anywhere). It does NOT resume
;; from the find cursor: on the JVM both .matches and .lookingAt anchor at the
;; region's own start, a field only reset/region move, so a .lookingAt after a
;; .find re-anchors at the beginning. jolt models no region, so that start is 0.
;;
;; irregex has no prefix-match entry point, so search from 0 and keep the result
;; only when it begins there — the engine is leftmost-first, so if any match starts
;; at 0 the search finds that one. On success the find cursor moves to the match
;; end, so a following .find continues after it the way the JVM's does.
;; (instaparse's regexp terminal is .lookingAt + .group.)
;; The next search starts at this match's end, or one past a zero-width match (which
;; may sit past the search origin, e.g. a lookahead or a boundary).
(define (matcher-note-match! m mm)
  (matcher-t-last-set! m mm)
  (let ((ms (irregex-match-start-index mm 0)) (e (irregex-match-end-index mm 0)))
    (matcher-t-pos-set! m (if (> e ms) e (+ e 1))))
  #t)
;; The next match, remembered: the match vector, or #f. .find answers whether there is
;; one, re-find over a matcher what it matched.
(define (matcher-find! m)
  (let* ((start (matcher-t-pos m))
         (mm (and (<= start (matcher-t-rend m)) (matcher-search! m start))))
    (if mm (matcher-note-match! m mm) (matcher-t-last-set! m #f))
    mm))
(define (jolt-matcher-find m) (and (matcher-find! m) #t))
(define (jolt-matcher-looking-at m)
  (let* ((origin (matcher-t-rstart m))
         (mm (matcher-search! m origin)))
    (if (and mm (= (irregex-match-start-index mm 0) origin))
        (matcher-note-match! m mm)
        (begin (matcher-t-last-set! m #f) #f))))

;; --- .reset / .find(int) / .region: the JVM's scan-position and region controls
;; .reset drops the last match, clears the region back to the whole input and
;; puts the scan cursor at 0. It is what .find(int) and .region are both defined
;; in terms of on the JVM, and it returns the matcher so .reset chains.
(define (matcher-reset! m)
  (matcher-t-last-set! m #f)
  (matcher-region-set! m 0 (string-length (matcher-t-str m)))
  (matcher-t-pos-set! m 0)
  m)
;; .find(int from): RESET the matcher — region included, which is why the bounds
;; check is against the whole input — and then scan from `from`. The int used to
;; be dropped, so every (.find m i) answered with the first match in the string
;; and the anchored-scan idiom (.find m i) + (= (.start m) i) only ever matched
;; at 0.
(define (jolt-matcher-find-from m i)
  (let ((n (string-length (matcher-t-str m))))
    (when (or (< i 0) (> i n))
      (jolt-throw (jolt-host-throwable "java.lang.IndexOutOfBoundsException" "Illegal start index")))
    (matcher-reset! m)
    (matcher-t-pos-set! m i)
    (jolt-matcher-find m)))
;; .region(start, end): confine every subsequent match to [start, end). Resets
;; first, as the JVM does, so a region also clears the last match and puts the
;; scan cursor at the region start.
(define (jolt-matcher-region m a b)
  (let ((n (string-length (matcher-t-str m))))
    (define (oob what)
      (jolt-throw (jolt-host-throwable "java.lang.IndexOutOfBoundsException" what)))
    (when (or (< a 0) (> a n)) (oob "start"))
    (when (or (< b 0) (> b n)) (oob "end"))
    (when (> a b) (oob "start > end"))
    (matcher-reset! m)
    (matcher-region-set! m a b)
    (matcher-t-pos-set! m a)
    m))

;; Next match at or after cursor `i`.
;;
;; A pattern anchored at the start of input (`^` without (?m), or \A) can only
;; match at index 0, so once a scan has moved past 0 there is nothing left to find.
;; irregex marks such a pattern ~consumer? and its own irregex-fold stops on that
;; flag; jolt's scanning loops (re-seq, replace-all, split, matcher find) hand-roll
;; their own loop, so they have to honor it here.
;;
;; The resume index is NOT the origin. irregex-search's start argument is both
;; where the scan begins and what the pattern treats as the beginning of input:
;; it re-anchored ^ there, so (str/replace "abcabc" #"^abc" "-") replaced twice
;; and (re-seq #"^abc" "abcabc") returned two matches where the JVM does one
;; (Selmer's include-tag parser strips its tag with ^.+?include\s*, so a nested
;; {% include "a/include/head.html" %} lost everything up to the LAST "include"),
;; and look-behind could not see the character before the resume point, which is
;; what the wide line-terminator anchors need to tell a CRLF's \n from a lone one.
;;
;; irregex-search/matches takes the two separately — `init` is the origin every
;; assertion is measured from, `i` is where to start looking — so pass the origin
;; as init and the cursor as i. That origin is index 0 for a whole-string scan and
;; the REGION START for a matcher confined to one; the four-argument form takes
;; both it and the region end.
;;
;; The ~consumer? guard in front is now an optimization rather than a correction:
;; a pattern anchored at the start of input cannot match past the origin, and
;; irregex answers #f there on its own — this just saves it the scan.
;;
;; PREV-END is where the loop's previous match ended, the position \G anchors
;; at; #f, the first search of a loop, means the origin. A scanning loop has to
;; pass it, because after a zero-width match the next search starts one PAST the
;; previous end, and \G must not match there: (re-seq #"\G" "ab") is ("").
;;
;; It travels in the match vector, which every search makes or resets for itself
;; and hands to every step, in the spare group's second unit: irregex sizes the
;; vector one group past the pattern's and uses only that group's last unit (the
;; backtrack fail); regex-anchor-sre.scm takes the two before this one for its
;; memo and cells. Set it after the reset, which clears it.
(define (rx-prev-match-end-slot matches) (fx- (vector-length matches) 2))
(define (rx-prev-match-end matches) (vector-ref matches (rx-prev-match-end-slot matches)))
(define (rx-set-prev-match-end! matches pos)
  (vector-set! matches (rx-prev-match-end-slot matches) pos))
(define irx-search-from
  (case-lambda
    ((irx s i) (irx-search-from irx s i 0 (string-length s) #f))
    ((irx s i prev-end) (irx-search-from irx s i 0 (string-length s) prev-end))
    ((irx s i origin end prev-end)
     (and (or (= i origin) (not (flag-set? (irregex-flags irx) ~consumer?)))
          (let ((src (list s origin end))
                (matches (irregex-new-matches irx)))
            (irregex-match-chunker-set! matches irregex-basic-string-chunker)
            (when prev-end (rx-set-prev-match-end! matches prev-end))
            (irregex-search/matches irx irregex-basic-string-chunker
                                    (cons src origin) src i matches))))))

;; All non-overlapping matches, left to right. Advance past each match end (or by
;; one on a zero-width match). nil when there are no matches (Clojure: seq-able as
;; nil, so (if-let [m (re-seq ...)] ...) works).
(define (jolt-re-seq re s)
  (rx-check-pattern re)
  (if (jolt-nil? s) jolt-nil (jolt-re-seq* re s)))
(define (jolt-re-seq* re s)
  (let* ((pat (if (regex-t? re) re (jolt-re-pattern re)))
         (str (if (string? s) s (rx-charseq->string s))))
    (rx-seq-with-plan (regex-t-search-plan pat) str)))

;; ---- search acceleration & flat-segment scanner -----------------------------
;; Lazily compiled once per regex-t from its already-parsed SRE and cached
;; on both regex-cache (slot 3) and regex-t's search-cell.
;;
;; Tiers (all provably 100% exact for Java/Clojure leftmost-first semantics):
;;   1. Pure literal ('lit-char, 'lit-str): direct fixnum scan, returns cached
;;      literal string with zero allocations.
;;   2. Backtracking-free flat-segment scanner ('lit-g1-cset+, 'pivot1-cset+,
;;      'pivot1-g2-cset+, 'cset+, 'flat-lit, 'flat-pivot, 'flat-cset): linear
;;      chains of literals, char sets, greedy C+/C*, and capturing groups where
;;      every C+/C* is disjoint from its following element so backtracking can
;;      never happen. Leading C+/C* before a disjoint literal L uses pivot-literal
;;      search (jump to L, walk backward over C, match tail).
;;   3. Prefiltered backtracking ('prefilter-lit, 'prefilter-cset): extracts a
;;      mandatory leading literal prefix or selective first-char ASCII bitmap
;;      from arbitrary non-DFA, non-searcher SREs and only invokes the anchored
;;      backtracking matcher at candidate positions, reusing one matches vector.
;;   4. Engine fallback ('engine): direct irregex-search/matches bypassing
;;      irregex-search's variadic wrapper, reusing one matches/src/init across
;;      all matches in re-seq.

;; Build a cseq from a reversed Scheme list in one tail-recursive pass, avoiding
;; an intermediate (reverse acc) copy.
(define (rx-rev-list->cseq xs)
  (let loop ((xs xs) (tail jolt-nil) (cnt 1))
    (if (null? xs)
        tail
        (loop (cdr xs) (make-cseqn (car xs) tail sk-cons jolt-nil cnt) (sa-ufx+ cnt 1)))))

(define (rx-fail-false) #f)

;; Fast fixnum literal scanners (Gambit-compatible via sa-* adapters).
(define (rx-char-index s ch from len)
  (let loop ((i from))
    (cond ((sa-ufx>=? i len) -1)
          ((eq? (sa-ustring-ref s i) ch) i)
          (else (loop (sa-ufx+ i 1))))))

(define (rx-str-match-at? s pos lit l1)
  (let loop ((j 0))
    (cond ((sa-ufx>=? j l1) #t)
          ((eq? (sa-ustring-ref s (sa-ufx+ pos j)) (sa-ustring-ref lit j))
           (loop (sa-ufx+ j 1)))
          (else #f))))

(define (rx-str-match-tail? s pos lit l1)
  (let loop ((j 1))
    (cond ((sa-ufx>=? j l1) #t)
          ((eq? (sa-ustring-ref s (sa-ufx+ pos j)) (sa-ustring-ref lit j))
           (loop (sa-ufx+ j 1)))
          (else #f))))

(define (rx-str-index s lit c0 l1 from len)
  (let ((limit (sa-ufx- (sa-ufx+ len 1) l1)))
    (let loop ((i from))
      (cond ((sa-ufx>=? i limit) -1)
            ((and (eq? (sa-ustring-ref s i) c0)
                  (rx-str-match-tail? s i lit l1))
             i)
            (else (loop (sa-ufx+ i 1)))))))

(define (rx-find-lit s lit c0 l1 from len)
  (if (sa-ufx=? l1 1)
      (rx-char-index s c0 from len)
      (rx-str-index s lit c0 l1 from len)))

;; Is SRE node x a single-character cset (never an assertion or multi-char seq)?
(define (rx-sre-cset-able? x)
  (cond
    ((char? x) #t)
    ((pair? x)
     (cond
       ((and (string? (car x)) (null? (cdr x))) #t)
       ((and (memq (car x) '(~ & - / or)) (pair? (cdr x)))
        (let lp ((xs (cdr x)))
          (or (null? xs)
              (and (if (eq? (car x) '/)
                       (char? (car xs))
                       (rx-sre-cset-able? (car xs)))
                   (lp (cdr xs))))))
       (else #f)))
    ((symbol? x)
     (and (not (sre-zero-width? x))
          (let ((cell (assq x sre-named-definitions)))
            (and cell (not (procedure? (cdr cell))) (rx-sre-cset-able? (cdr cell))))))
    (else #f)))

;; Build an O(1)-for-ASCII char-set descriptor from an irregex cset:
;;   #(kind tbl raw)
;;   kind: 'digit | 'ascii | 'ascii-neg | 'general
(define (make-rx-cset raw)
  (let* ((tbl (make-vector 128 #f))
         (n (vector-length raw)))
    (let loop ((i 0) (has-non-ascii #f) (cov-lo #f) (cov-hi #f))
      (if (fx>=? i n)
          (let ((kind
                 (cond
                   ((and (not has-non-ascii)
                         (fx=? n 1)
                         (char=? (car (vector-ref raw 0)) #\0)
                         (char=? (cdr (vector-ref raw 0)) #\9))
                    'digit)
                   ((not has-non-ascii) 'ascii)
                   ((and cov-lo cov-hi) 'ascii-neg)
                   (else 'general))))
            (vector kind tbl raw))
          (let* ((rng (vector-ref raw i))
                 (lo (char->integer (car rng)))
                 (hi (char->integer (cdr rng))))
            (when (fx<? lo 128)
              (let ((a-hi (fxmin hi 127)))
                (let fill ((k lo))
                  (when (fx<=? k a-hi)
                    (vector-set! tbl k #t)
                    (fill (fx+ k 1))))))
            (loop (fx+ i 1)
                  (or has-non-ascii (fx>=? hi 128))
                  (or cov-lo (and (fx<=? lo 128) (fx>=? hi #xD7FF)))
                  (or cov-hi (and (fx<=? lo #xE000) (fx>=? hi #x10FFFF)))))))))

(define (rx-cset-match? cs ch)
  (let ((kind (sa-uvector-ref cs 0))
        (k (char->integer ch)))
    (cond
      ((eq? kind 'digit) (and (sa-ufx>=? k 48) (sa-ufx<? k 58)))
      ((eq? kind 'ascii) (and (sa-ufx<? k 128) (sa-uvector-ref (sa-uvector-ref cs 1) k)))
      ((eq? kind 'ascii-neg) (or (sa-ufx>=? k 128) (sa-uvector-ref (sa-uvector-ref cs 1) k)))
      (else (if (sa-ufx<? k 128)
                (sa-uvector-ref (sa-uvector-ref cs 1) k)
                (cset-contains? (sa-uvector-ref cs 2) ch))))))

(define (rx-scan-cset-fwd s cs from len)
  (let ((kind (sa-uvector-ref cs 0)))
    (cond
      ((eq? kind 'digit)
       (let loop ((i from))
         (if (sa-ufx<? i len)
             (let ((k (char->integer (sa-ustring-ref s i))))
               (if (and (sa-ufx>=? k 48) (sa-ufx<? k 58))
                   (loop (sa-ufx+ i 1))
                   i))
             i)))
      ((eq? kind 'ascii)
       (let ((tbl (sa-uvector-ref cs 1)))
         (let loop ((i from))
           (if (sa-ufx<? i len)
               (let ((k (char->integer (sa-ustring-ref s i))))
                 (if (and (sa-ufx<? k 128) (sa-uvector-ref tbl k))
                     (loop (sa-ufx+ i 1))
                     i))
               i))))
      ((eq? kind 'ascii-neg)
       (let ((tbl (sa-uvector-ref cs 1)))
         (let loop ((i from))
           (if (sa-ufx<? i len)
               (let ((k (char->integer (sa-ustring-ref s i))))
                 (if (or (sa-ufx>=? k 128) (sa-uvector-ref tbl k))
                     (loop (sa-ufx+ i 1))
                     i))
               i))))
      (else
       (let ((tbl (sa-uvector-ref cs 1)) (raw (sa-uvector-ref cs 2)))
         (let loop ((i from))
           (if (sa-ufx<? i len)
               (let* ((c (sa-ustring-ref s i)) (k (char->integer c)))
                 (if (if (sa-ufx<? k 128) (sa-uvector-ref tbl k) (cset-contains? raw c))
                     (loop (sa-ufx+ i 1))
                     i))
               i)))))))

;; Walk downward from i = last while i >= floor and s[i] is in cs.
;; Returns the earliest matching index (or last+1 if s[last] does not match).
(define (rx-scan-cset-bwd s cs last floor)
  (let ((kind (sa-uvector-ref cs 0)))
    (cond
      ((eq? kind 'digit)
       (let loop ((i last))
         (if (sa-ufx>=? i floor)
             (let ((k (char->integer (sa-ustring-ref s i))))
               (if (and (sa-ufx>=? k 48) (sa-ufx<? k 58))
                   (loop (sa-ufx- i 1))
                   (sa-ufx+ i 1)))
             (sa-ufx+ i 1))))
      ((eq? kind 'ascii)
       (let ((tbl (sa-uvector-ref cs 1)))
         (let loop ((i last))
           (if (sa-ufx>=? i floor)
               (let ((k (char->integer (sa-ustring-ref s i))))
                 (if (and (sa-ufx<? k 128) (sa-uvector-ref tbl k))
                     (loop (sa-ufx- i 1))
                     (sa-ufx+ i 1)))
               (sa-ufx+ i 1)))))
      ((eq? kind 'ascii-neg)
       (let ((tbl (sa-uvector-ref cs 1)))
         (let loop ((i last))
           (if (sa-ufx>=? i floor)
               (let ((k (char->integer (sa-ustring-ref s i))))
                 (if (or (sa-ufx>=? k 128) (sa-uvector-ref tbl k))
                     (loop (sa-ufx- i 1))
                     (sa-ufx+ i 1)))
               (sa-ufx+ i 1)))))
      (else
       (let ((tbl (sa-uvector-ref cs 1)) (raw (sa-uvector-ref cs 2)))
         (let loop ((i last))
           (if (sa-ufx>=? i floor)
               (let* ((c (sa-ustring-ref s i)) (k (char->integer c)))
                 (if (if (sa-ufx<? k 128) (sa-uvector-ref tbl k) (cset-contains? raw c))
                     (loop (sa-ufx- i 1))
                     (sa-ufx+ i 1)))
               (sa-ufx+ i 1))))))))

;; Find first index i in [from, len) where s[i] is in cs, or -1.
(define (rx-find-cset s cs from len)
  (let ((kind (sa-uvector-ref cs 0)))
    (cond
      ((eq? kind 'digit)
       (let loop ((i from))
         (if (sa-ufx<? i len)
             (let ((k (char->integer (sa-ustring-ref s i))))
               (if (and (sa-ufx>=? k 48) (sa-ufx<? k 58))
                   i
                   (loop (sa-ufx+ i 1))))
             -1)))
      ((eq? kind 'ascii)
       (let ((tbl (sa-uvector-ref cs 1)))
         (let loop ((i from))
           (if (sa-ufx<? i len)
               (let ((k (char->integer (sa-ustring-ref s i))))
                 (if (and (sa-ufx<? k 128) (sa-uvector-ref tbl k))
                     i
                     (loop (sa-ufx+ i 1))))
               -1))))
      ((eq? kind 'ascii-neg)
       (let ((tbl (sa-uvector-ref cs 1)))
         (let loop ((i from))
           (if (sa-ufx<? i len)
               (let ((k (char->integer (sa-ustring-ref s i))))
                 (if (or (sa-ufx>=? k 128) (sa-uvector-ref tbl k))
                     i
                     (loop (sa-ufx+ i 1))))
               -1))))
      (else
       (let ((tbl (sa-uvector-ref cs 1)) (raw (sa-uvector-ref cs 2)))
         (let loop ((i from))
           (if (sa-ufx<? i len)
               (let* ((c (sa-ustring-ref s i)) (k (char->integer c)))
                 (if (if (sa-ufx<? k 128) (sa-uvector-ref tbl k) (cset-contains? raw c))
                     i
                     (loop (sa-ufx+ i 1))))
               -1)))))))

;; Find first index i in [from, len) matching an ASCII bitmap + non-ascii flag, or -1.
(define (rx-find-bitmap s tbl non-ascii? from len)
  (if non-ascii?
      (let loop ((i from))
        (if (sa-ufx<? i len)
            (let ((k (char->integer (sa-ustring-ref s i))))
              (if (or (sa-ufx>=? k 128) (sa-uvector-ref tbl k))
                  i
                  (loop (sa-ufx+ i 1))))
            -1))
      (let loop ((i from))
        (if (sa-ufx<? i len)
            (let ((k (char->integer (sa-ustring-ref s i))))
              (if (and (sa-ufx<? k 128) (sa-uvector-ref tbl k))
                  i
                  (loop (sa-ufx+ i 1))))
            -1))))

;; Unwrap trivial 1-element seq/: wrappers when inspecting a repetition body.
(define (rx-unwrap-single x)
  (if (and (pair? x) (memq (car x) '(seq : atomic))
           (pair? (cdr x)) (null? (cddr x)))
      (rx-unwrap-single (cadr x))
      x))

(define (rx-group-op? op)
  (or (eq? (car op) 'gstart) (eq? (car op) 'gend)))

;; Split leading group-boundary ops from the first consuming op.
(define (rx-split-group-ops ops)
  (let loop ((xs ops) (pre '()))
    (if (and (pair? xs) (rx-group-op? (car xs)))
        (loop (cdr xs) (cons (car xs) pre))
        (values (reverse pre) xs))))

;; Verify that every (cset+ cs) / (cset* cs) in ops is disjoint from the next
;; consuming op (if any), guaranteeing zero backtracking.
(define (rx-flat-disjoint? ops)
  (let loop ((xs ops))
    (if (null? xs)
        #t
        (let ((op (car xs)))
          (if (or (eq? (car op) 'cset+) (eq? (car op) 'cset*))
              (let ((raw (vector-ref (cdr op) 2)))
                (let next ((ys (cdr xs)))
                  (cond
                    ((null? ys) (loop (cdr xs)))
                    ((rx-group-op? (car ys)) (next (cdr ys)))
                    (else
                     (let ((nop (car ys)))
                       (case (car nop)
                         ((lit)
                          (and (not (cset-contains? raw (string-ref (cdr nop) 0)))
                               (loop (cdr xs))))
                         ;; A final C* cannot force a retry. Decline if a later
                         ;; op could still need the preceding run to backtrack
                         ;; across an empty C*, as in a+b*a on "aa".
                         ((cset*)
                          (and (for-all rx-group-op? (cdr ys))
                               (cset-empty? (cset-intersection raw (vector-ref (cdr nop) 2)))))
                         ((cset1 cset+)
                          (and (cset-empty? (cset-intersection raw (vector-ref (cdr nop) 2)))
                               (loop (cdr xs))))
                         (else #f)))))))
              (loop (cdr xs)))))))

;; Convert flat op list to a compact vector for execution:
;;   (lit . str)   -> #(lit str c0 len)
;;   (cset1 . cs)  -> #(cset1 cs)
;;   (cset+ . cs)  -> #(cset+ cs)
;;   (cset* . cs)  -> #(cset* cs)
;;   (gstart . k)  -> #(gstart k)
;;   (gend . k)    -> #(gend k)
(define (rx-pack-ops ops)
  (list->vector
   (map (lambda (op)
          (if (eq? (car op) 'lit)
              (let ((s (cdr op)))
                (vector 'lit s (string-ref s 0) (string-length s)))
              (vector (car op) (cdr op))))
        ops)))

;; Attempt to compile an SRE into a Tier 1 (literal) or Tier 2 (flat-segment)
;; search plan. Returns #f for any pattern outside the provably backtracking-free
;; flat subset.
(define (rx-compile-flat sre)
  (let ((ngroups 0)
        (rev-ops '())
        (has-mandatory #f))
    (define (push-lit! str)
      (when (fx>? (string-length str) 0)
        (set! has-mandatory #t)
        (if (and (pair? rev-ops) (eq? (caar rev-ops) 'lit))
            (set-car! rev-ops (cons 'lit (string-append (cdar rev-ops) str)))
            (set! rev-ops (cons (cons 'lit str) rev-ops)))))
    (define (make-cs-op tag body)
      (let ((b (rx-unwrap-single body)))
        (and (rx-sre-cset-able? b)
             (let ((raw (guard (e (#t #f)) (sre->cset b #f))))
               (and raw (not (cset-empty? raw))
                    (begin
                      (when (not (eq? tag 'cset*)) (set! has-mandatory #t))
                      (set! rev-ops (cons (cons tag (make-rx-cset raw)) rev-ops))
                      #t))))))
    (define (walk x)
      (cond
        ((char? x) (push-lit! (string x)) #t)
        ((string? x) (push-lit! x) #t)
        ((pair? x)
         (cond
           ((and (string? (car x)) (null? (cdr x)))
            (make-cs-op 'cset1 x))
           (else
            (case (car x)
              ((seq : atomic)
               (let lp ((xs (cdr x)))
                 (or (null? xs) (and (walk (car xs)) (lp (cdr xs))))))
              ((submatch $)
               (set! ngroups (fx+ ngroups 1))
               (let ((k ngroups))
                 (set! rev-ops (cons (cons 'gstart k) rev-ops))
                 (and (let lp ((xs (cdr x)))
                        (or (null? xs) (and (walk (car xs)) (lp (cdr xs)))))
                      (begin (set! rev-ops (cons (cons 'gend k) rev-ops)) #t))))
              ((=> submatch-named)
               (set! ngroups (fx+ ngroups 1))
               (let ((k ngroups))
                 (set! rev-ops (cons (cons 'gstart k) rev-ops))
                 (and (let lp ((xs (cddr x)))
                        (or (null? xs) (and (walk (car xs)) (lp (cdr xs)))))
                      (begin (set! rev-ops (cons (cons 'gend k) rev-ops)) #t))))
              ((+) (make-cs-op 'cset+ (sre-sequence (cdr x))))
              ((*) (make-cs-op 'cset* (sre-sequence (cdr x))))
              ((~ & - / or) (make-cs-op 'cset1 x))
              (else #f)))))
        ((symbol? x)
         (and (not (sre-zero-width? x))
              (make-cs-op 'cset1 x)))
        (else #f)))
    (and (walk sre)
         has-mandatory
         (let ((ops (reverse rev-ops)))
           (and (rx-flat-disjoint? ops)
                (rx-select-flat-plan ops ngroups))))))

;; Linearity of the retrying flat scanners (flat-lit, flat-pivot, flat-cset).
;; Each of them tries a candidate start, runs the ops after the leading element
;; forward, and on failure moves on to the next candidate. The input one attempt
;; reads is a contiguous region [start, fail]. A later attempt re-reads part of
;; it only if that attempt's start lies inside the region; the danger is a long
;; run of some (cset+ R) or (cset* R) that holds an unbounded number of starts,
;; each attempt scanning the rest of the run again before the same later op
;; fails: (re-find #"x[x\d]+y" "xxxx...") was quadratic where irregex's DFA is
;; linear.
;;
;; Bound the starts inside one attempt's region. A start inside a run of a
;; FIXED-width op (a literal character or a cset1) is one per op step, so at most
;; the pattern's length. A start inside a run of R needs the leading element to
;; begin there:
;;   - leading literal L (flat-lit, and flat-pivot's pivot literal, whose
;;     occurrences are its candidates): an occurrence of L that starts inside
;;     the run and lies wholly in it needs every character of L in R; when one
;;     character of L is outside R, an occurrence can start only in the last
;;     |L|-1 positions of the run.
;;   - leading class C (flat-cset, cset1 or cset+): one character of C starts a
;;     candidate, so R must not share a character with C.
;; Only a run read before an op that can still FAIL matters: an attempt that
;; gets past its last failable op (a literal, a cset1, or a cset+, which fails
;; only on an empty run, so after reading nothing) succeeds, and every later
;; search starts at or past its end. With those bounds every input position is
;; read by a bounded number of attempts, and the scan is linear. flat-pivot's
;; backward walk over its leading class runs only on success and stops at the
;; previous match's end, so it reads each position once more at most. A pattern
;; that fails this check takes no flat plan and goes to the prefilter or engine
;; tiers, which is what irregex (DFA included) did for it before.
(define (rx-flat-retry-linear? ops starts-in-run?)
  (let ((last-fail (let loop ((xs ops) (i 0) (last -1))
                     (if (null? xs)
                         last
                         (loop (cdr xs) (fx+ i 1)
                               (if (memq (caar xs) '(lit cset1 cset+)) i last))))))
    (let loop ((xs ops) (i 0))
      (or (null? xs)
          (fx>=? i last-fail)
          (and (not (and (memq (caar xs) '(cset+ cset*))
                         (starts-in-run? (vector-ref (cdar xs) 2))))
               (loop (cdr xs) (fx+ i 1)))))))

(define (rx-lit-starts-in-run? lit)
  (lambda (raw)
    (let ((n (string-length lit)))
      (let loop ((i 0))
        (or (fx>=? i n)
            (and (cset-contains? raw (string-ref lit i))
                 (loop (fx+ i 1))))))))

(define (rx-cset-starts-in-run? lead)
  (let ((lead-raw (vector-ref lead 2)))
    (lambda (raw)
      (not (cset-empty? (cset-intersection raw lead-raw))))))

(define (rx-select-flat-plan ops ngroups)
  (let-values (((pre rest) (rx-split-group-ops ops)))
    (and (pair? rest)
         (let ((first (car rest))
               (after (cdr rest)))
           (cond
             ;; Tier 1: pure literal (0 groups)
             ((and (fx=? ngroups 0) (null? pre) (null? after) (eq? (car first) 'lit))
              (let* ((lit (cdr first)) (l1 (string-length lit)))
                (if (fx=? l1 1)
                    (vector 'lit-char (string-ref lit 0) lit)
                    (vector 'lit-str lit (string-ref lit 0) l1))))
             ;; Tier 2 fast: lit + (submatch (cset+ C))  e.g. #"user=(\d+)"
             ((and (fx=? ngroups 1) (null? pre) (eq? (car first) 'lit)
                   (fx=? (length after) 3)
                   (eq? (caar after) 'gstart)
                   (eq? (caadr after) 'cset+)
                   (eq? (caaddr after) 'gend))
              (let ((lit (cdr first)))
                (vector 'lit-g1-cset+ lit (string-ref lit 0) (string-length lit)
                        (cdadr after))))
             ;; Tier 2 fast: (cset+ C1) + 1-char-lit + (cset+ C2), 0 groups  e.g. #"\w+=\d+"
             ((and (fx=? ngroups 0) (null? pre) (eq? (car first) 'cset+)
                   (fx=? (length after) 2)
                   (eq? (caar after) 'lit)
                   (fx=? (string-length (cdar after)) 1)
                   (eq? (caadr after) 'cset+))
              (vector 'pivot1-cset+ (cdr first) (string-ref (cdar after) 0) (cdadr after)))
             ;; Tier 2 fast: (submatch (cset+ C1)) + 1-char-lit + (submatch (cset+ C2)), 2 groups
             ;; e.g. #"(\w+)=(\d+)"
             ((and (fx=? ngroups 2)
                   (fx=? (length pre) 1) (eq? (caar pre) 'gstart) (fx=? (cdar pre) 1)
                   (eq? (car first) 'cset+)
                   (fx=? (length after) 5)
                   (eq? (caar after) 'gend) (fx=? (cdar after) 1)
                   (eq? (caadr after) 'lit) (fx=? (string-length (cdadr after)) 1)
                   (eq? (caaddr after) 'gstart) (fx=? (cdaddr after) 2)
                   (eq? (car (cadddr after)) 'cset+)
                   (eq? (car (car (cddddr after))) 'gend))
              (vector 'pivot1-g2-cset+ (cdr first) (string-ref (cdadr after) 0)
                      (cdr (cadddr after))))
             ;; Tier 2 fast: single (cset+ C), 0 groups  e.g. #"\w+", #"\d+"
             ((and (fx=? ngroups 0) (null? pre) (null? after) (eq? (car first) 'cset+))
              (vector 'cset+ (cdr first)))
             ;; Tier 2 general: leading literal
             ((eq? (car first) 'lit)
              (let ((lit (cdr first)))
                (and (rx-flat-retry-linear? after (rx-lit-starts-in-run? lit))
                     (vector 'flat-lit lit (string-ref lit 0) (string-length lit)
                             ngroups (rx-pack-ops pre) (rx-pack-ops after)))))
             ;; Tier 2 general: pivot literal after leading (cset+ C) or (cset* C)
             ((or (eq? (car first) 'cset+) (eq? (car first) 'cset*))
              (let-values (((mid after-mid) (rx-split-group-ops after)))
                (cond
                  ((and (pair? after-mid) (eq? (caar after-mid) 'lit))
                   (let ((lit (cdar after-mid)))
                     (and (rx-flat-retry-linear? (cdr after-mid) (rx-lit-starts-in-run? lit))
                          (vector 'flat-pivot (cdr first) (eq? (car first) 'cset+)
                                  lit (string-ref lit 0) (string-length lit)
                                  ngroups (rx-pack-ops pre) (rx-pack-ops mid)
                                  (rx-pack-ops (cdr after-mid))))))
                  ((eq? (car first) 'cset+)
                   (and (rx-flat-retry-linear? after (rx-cset-starts-in-run? (cdr first)))
                        (vector 'flat-cset (cdr first) #t ngroups
                                (rx-pack-ops pre) (rx-pack-ops after))))
                  (else #f))))
             ;; Tier 2 general: leading (cset1 C)
             ((eq? (car first) 'cset1)
              (and (rx-flat-retry-linear? after (rx-cset-starts-in-run? (cdr first)))
                   (vector 'flat-cset (cdr first) #f ngroups
                           (rx-pack-ops pre) (rx-pack-ops after))))
             (else #f))))))

;; Tier 3A: extract mandatory leading literal prefix from an arbitrary SRE
;; (skipping leading zero-width assertions). Returns non-empty string or #f.
(define (rx-sre-leading-lit sre)
  ;; → (values the literal so far, newest first; is it at its end?)
  (define (walk x acc)
    (cond
      ((char? x) (values (cons x acc) #f))
      ((string? x)
       (let ((n (string-length x)))
         (let lp ((i 0) (acc acc))
           (if (fx>=? i n)
               (values acc #f)
               (lp (fx+ i 1) (cons (string-ref x i) acc))))))
      ((symbol? x) (values acc (not (sre-zero-width? x))))
      ((pair? x)
       (case (car x)
         ((seq : submatch $ atomic) (walk-all (cdr x) acc))
         ((=> submatch-named) (walk-all (cddr x) acc))
         ((look-ahead neg-look-ahead look-behind neg-look-behind) (values acc #f))
         (else (values acc #t))))
      (else (values acc #t))))
  (define (walk-all xs acc)
    (if (null? xs)
        (values acc #f)
        (let-values (((acc done?) (walk (car xs) acc)))
          (if done? (values acc #t) (walk-all (cdr xs) acc)))))
  (let-values (((rev-chars _done) (walk sre '())))
    (and (pair? rev-chars)
         (list->string (reverse rev-chars)))))

;; Tier 3B: compute a sound over-approximation of the first character of any
;; match of SRE (when SRE is provably non-nullable). Returns (cons tbl non-ascii?)
;; when selective, else #f.
(define (rx-sre-first-chars sre)
  (define (walk x)
    (cond
      ((char? x)
       (values (char->cset x) #f))
      ((string? x)
       (if (fx=? (string-length x) 0)
           (values (vector) #t)
           (let ((c (string-ref x 0)))
             (values (char->cset c) #f))))
      ((symbol? x)
       (cond
         ((sre-zero-width? x) (values (vector) #t))
         ((rx-sre-cset-able? x)
          (let ((cs (guard (e (#t #f)) (sre->cset x))))
            (if cs (values cs #f) (values #f #f))))
         (else (values #f #f))))
      ((pair? x)
       (cond
         ((and (string? (car x)) (null? (cdr x)))
          (let ((cs (guard (e (#t #f)) (sre->cset x))))
            (if cs (values cs #f) (values #f #f))))
         (else
          (case (car x)
            ((~ & - /)
             (let ((cs (guard (e (#t #f)) (sre->cset x))))
               (if cs (values cs #f) (values #f #f))))
            ((seq : submatch $ atomic)
             (let lp ((xs (cdr x)) (acc (vector)) (nullable? #t))
               (cond
                 ((or (not nullable?) (null? xs)) (values acc nullable?))
                 (else
                  (let-values (((ec en) (walk (car xs))))
                    (if (not ec)
                        (values #f #f)
                        (lp (cdr xs) (cset-union acc ec) en)))))))
            ((=> submatch-named)
             (walk (sre-sequence (cddr x))))
            ((or)
             (let lp ((xs (cdr x)) (acc (vector)) (nullable? #f))
               (if (null? xs)
                   (values acc nullable?)
                   (let-values (((ec en) (walk (car xs))))
                     (if (not ec)
                         (values #f #f)
                         (lp (cdr xs) (cset-union acc ec) (or nullable? en)))))))
            ((+ +?) (walk (sre-sequence (cdr x))))
            ((* *? ? ??)
             (let-values (((ec _en) (walk (sre-sequence (cdr x)))))
               (if ec (values ec #t) (values #f #f))))
            ((=)
             (cond
               ((not (number? (cadr x))) (values #f #f))
               ((fx=? (cadr x) 0) (values (vector) #t))
               (else (walk (sre-sequence (cddr x))))))
            ((** **?)
             (if (number? (cadr x))
                 (let-values (((ec en) (walk (sre-sequence (cdddr x)))))
                   (if ec (values ec (or (fx=? (cadr x) 0) en)) (values #f #f)))
                 (values #f #f)))
            ((>=)
             (if (number? (cadr x))
                 (let-values (((ec en) (walk (sre-sequence (cddr x)))))
                   (if ec (values ec (or (fx=? (cadr x) 0) en)) (values #f #f)))
                 (values #f #f)))
            ((look-ahead neg-look-ahead look-behind neg-look-behind)
             (values (vector) #t))
            (else (values #f #f))))))
      (else (values #f #f))))
  (let-values (((cs nullable?) (walk sre)))
    (and cs (not nullable?) (not (cset-empty? cs))
         (let* ((rc (make-rx-cset cs))
                (tbl (vector-ref rc 1))
                (non-ascii? (not (or (eq? (vector-ref rc 0) 'digit)
                                 (eq? (vector-ref rc 0) 'ascii)))))
           ;; Skip prefilter if it matches almost every char (not selective).
           (let ((cnt (let lp ((k 0) (c 0))
                        (if (fx>=? k 128) c
                            (lp (fx+ k 1) (if (vector-ref tbl k) (fx+ c 1) c))))))
             (and (or (not non-ascii?) (fx<? cnt 115))
                  (cons tbl non-ascii?)))))))

(define (rx-build-search-plan r sre)
  (or (rx-compile-flat sre)
      (let* ((irx (regex-t-irx r))
             (flags (irregex-flags irx))
             (consumer? (flag-set? flags ~consumer?)))
        (if (and (not (irregex-dfa irx))
                 (not (flag-set? flags ~searcher?)))
            (let ((matcher (irregex-nfa irx)))
              (cond
                ((rx-sre-leading-lit sre)
                 => (lambda (lit)
                      (vector 'prefilter-lit irx matcher consumer?
                              lit (string-ref lit 0) (string-length lit))))
                ((rx-sre-first-chars sre)
                 => (lambda (bm)
                      (vector 'prefilter-cset irx matcher consumer?
                              (car bm) (cdr bm))))
                (else (vector 'engine irx consumer?))))
            (vector 'engine irx consumer?)))))

(define (regex-compiled-search-plan r)
  (let ((entry (regex-parsed-entry (regex-t-source r))))
    (or (vector-ref entry 3)
        (let ((plan (rx-build-search-plan r (vector-ref entry 1))))
          (vector-set! entry 3 (jolt-published plan))
          plan))))

(define (regex-t-search-plan r)
  (or (regex-t-search-cell r)
      (let ((plan (regex-compiled-search-plan r)))
        (regex-t-search-cell-set! r plan)
        plan)))

;; ---- flat-ops execution helpers ---------------------------------------------
(define (rx-apply-group-ops! ops pos gs ge)
  (let ((n (vector-length ops)))
    (let loop ((i 0))
      (when (sa-ufx<? i n)
        (let ((op (sa-uvector-ref ops i)))
          (if (eq? (sa-uvector-ref op 0) 'gstart)
              (sa-uvector-set! gs (sa-uvector-ref op 1) pos)
              (sa-uvector-set! ge (sa-uvector-ref op 1) pos)))
        (loop (sa-ufx+ i 1))))))

(define (rx-exec-flat-ops s ops pos len gs ge)
  (let ((n (vector-length ops)))
    (let loop ((i 0) (p pos))
      (if (sa-ufx>=? i n)
          p
          (let* ((op (sa-uvector-ref ops i))
                 (tag (sa-uvector-ref op 0)))
            (cond
              ((eq? tag 'lit)
               (let ((l1 (sa-uvector-ref op 3)))
                 (if (and (sa-ufx>=? (sa-ufx- len p) l1)
                          (rx-str-match-at? s p (sa-uvector-ref op 1) l1))
                     (loop (sa-ufx+ i 1) (sa-ufx+ p l1))
                     #f)))
              ((eq? tag 'cset+)
               (let ((e (rx-scan-cset-fwd s (sa-uvector-ref op 1) p len)))
                 (if (sa-ufx<? p e)
                     (loop (sa-ufx+ i 1) e)
                     #f)))
              ((eq? tag 'cset*)
               (loop (sa-ufx+ i 1) (rx-scan-cset-fwd s (sa-uvector-ref op 1) p len)))
              ((eq? tag 'cset1)
               (if (and (sa-ufx<? p len)
                        (rx-cset-match? (sa-uvector-ref op 1) (sa-ustring-ref s p)))
                   (loop (sa-ufx+ i 1) (sa-ufx+ p 1))
                   #f))
              ((eq? tag 'gstart)
               (sa-uvector-set! gs (sa-uvector-ref op 1) p)
               (loop (sa-ufx+ i 1) p))
              (else ;; 'gend
               (sa-uvector-set! ge (sa-uvector-ref op 1) p)
               (loop (sa-ufx+ i 1) p))))))))

(define (rx-build-flat-result s ms me ngroups gs ge)
  (cond
    ((sa-ufx=? ngroups 0) (substring s ms me))
    ((sa-ufx=? ngroups 1)
     (mk-pvec 2 pv-bits pv-empty-node
              (vector (substring s ms me)
                      (substring s (sa-uvector-ref gs 1) (sa-uvector-ref ge 1)))
              #f))
    ((sa-ufx=? ngroups 2)
     (mk-pvec 3 pv-bits pv-empty-node
              (vector (substring s ms me)
                      (substring s (sa-uvector-ref gs 1) (sa-uvector-ref ge 1))
                      (substring s (sa-uvector-ref gs 2) (sa-uvector-ref ge 2)))
              #f))
    (else
     (let ((out (make-vector (sa-ufx+ ngroups 1))))
       (sa-uvector-set! out 0 (substring s ms me))
       (let loop ((k 1))
         (if (sa-ufx<? ngroups k)
             (make-pvec out)
             (begin
               (sa-uvector-set! out k (substring s (sa-uvector-ref gs k) (sa-uvector-ref ge k)))
               (loop (sa-ufx+ k 1)))))))))

;; ---- re-find executor over search plan --------------------------------------
(define (rx-find-with-plan plan s)
  (let ((tag (sa-uvector-ref plan 0))
        (len (string-length s)))
    (cond
      ((eq? tag 'lit-g1-cset+)
       (let ((lit (sa-uvector-ref plan 1))
             (c0 (sa-uvector-ref plan 2))
             (l1 (sa-uvector-ref plan 3))
             (cs (sa-uvector-ref plan 4)))
         (let loop ((from 0))
           (let ((pos (rx-find-lit s lit c0 l1 from len)))
             (if (sa-ufx<? pos 0)
                 jolt-nil
                 (let* ((gs (sa-ufx+ pos l1))
                        (ge (rx-scan-cset-fwd s cs gs len)))
                   (if (sa-ufx<? gs ge)
                       (mk-pvec 2 pv-bits pv-empty-node
                                (vector (substring s pos ge) (substring s gs ge))
                                #f)
                       (loop (sa-ufx+ pos 1)))))))))
      ((eq? tag 'lit-str)
       (if (sa-ufx>=? (rx-str-index s (sa-uvector-ref plan 1) (sa-uvector-ref plan 2)
                                    (sa-uvector-ref plan 3) 0 len)
                      0)
           (sa-uvector-ref plan 1)
           jolt-nil))
      ((eq? tag 'lit-char)
       (if (sa-ufx>=? (rx-char-index s (sa-uvector-ref plan 1) 0 len) 0)
           (sa-uvector-ref plan 2)
           jolt-nil))
      ((eq? tag 'pivot1-cset+)
       (let ((cs1 (sa-uvector-ref plan 1))
             (ch (sa-uvector-ref plan 2))
             (cs2 (sa-uvector-ref plan 3)))
         (let loop ((sfrom 1))
           (let ((eq (rx-char-index s ch sfrom len)))
             (if (sa-ufx<? eq 0)
                 jolt-nil
                 (let ((eq1 (sa-ufx+ eq 1)))
                   (if (and (sa-ufx<? eq1 len)
                            (rx-cset-match? cs2 (sa-ustring-ref s eq1))
                            (rx-cset-match? cs1 (sa-ustring-ref s (sa-ufx- eq 1))))
                       (let ((ms (rx-scan-cset-bwd s cs1 (sa-ufx- eq 1) 0))
                             (me (rx-scan-cset-fwd s cs2 (sa-ufx+ eq1 1) len)))
                         (substring s ms me))
                       (loop eq1))))))))
      ((eq? tag 'pivot1-g2-cset+)
       (let ((cs1 (sa-uvector-ref plan 1))
             (ch (sa-uvector-ref plan 2))
             (cs2 (sa-uvector-ref plan 3)))
         (let loop ((sfrom 1))
           (let ((eq (rx-char-index s ch sfrom len)))
             (if (sa-ufx<? eq 0)
                 jolt-nil
                 (let ((eq1 (sa-ufx+ eq 1)))
                   (if (and (sa-ufx<? eq1 len)
                            (rx-cset-match? cs2 (sa-ustring-ref s eq1))
                            (rx-cset-match? cs1 (sa-ustring-ref s (sa-ufx- eq 1))))
                       (let ((ms (rx-scan-cset-bwd s cs1 (sa-ufx- eq 1) 0))
                             (me (rx-scan-cset-fwd s cs2 (sa-ufx+ eq1 1) len)))
                         (mk-pvec 3 pv-bits pv-empty-node
                                  (vector (substring s ms me)
                                          (substring s ms eq)
                                          (substring s eq1 me))
                                  #f))
                       (loop eq1))))))))
      ((eq? tag 'cset+)
       (let* ((cs (sa-uvector-ref plan 1))
              (pos (rx-find-cset s cs 0 len)))
         (if (sa-ufx<? pos 0)
             jolt-nil
             (substring s pos (rx-scan-cset-fwd s cs (sa-ufx+ pos 1) len)))))
      ((eq? tag 'flat-lit)
       (let* ((lit (sa-uvector-ref plan 1))
              (c0 (sa-uvector-ref plan 2))
              (l1 (sa-uvector-ref plan 3))
              (ngroups (sa-uvector-ref plan 4))
              (pre (sa-uvector-ref plan 5))
              (tail (sa-uvector-ref plan 6))
              (gs (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0)))
              (ge (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0))))
         (let loop ((from 0))
           (let ((pos (rx-find-lit s lit c0 l1 from len)))
             (if (sa-ufx<? pos 0)
                 jolt-nil
                 (let ((me (rx-exec-flat-ops s tail (sa-ufx+ pos l1) len gs ge)))
                   (if me
                       (begin
                         (when (and gs (sa-ufx<? 0 (vector-length pre)))
                           (rx-apply-group-ops! pre pos gs ge))
                         (rx-build-flat-result s pos me ngroups gs ge))
                       (loop (sa-ufx+ pos 1)))))))))
      ((eq? tag 'flat-pivot)
       (let* ((cs1 (sa-uvector-ref plan 1))
              (plus? (sa-uvector-ref plan 2))
              (lit (sa-uvector-ref plan 3))
              (c0 (sa-uvector-ref plan 4))
              (l1 (sa-uvector-ref plan 5))
              (ngroups (sa-uvector-ref plan 6))
              (pre (sa-uvector-ref plan 7))
              (mid (sa-uvector-ref plan 8))
              (tail (sa-uvector-ref plan 9))
              (gs (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0)))
              (ge (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0))))
         (let loop ((sfrom (if plus? 1 0)))
           (let ((eq (rx-find-lit s lit c0 l1 sfrom len)))
             (if (sa-ufx<? eq 0)
                 jolt-nil
                 (let ((ok-prev (if plus? (rx-cset-match? cs1 (sa-ustring-ref s (sa-ufx- eq 1))) #t)))
                   (if (not ok-prev)
                       (loop (sa-ufx+ eq 1))
                       (let ((me (rx-exec-flat-ops s tail (sa-ufx+ eq l1) len gs ge)))
                         (if me
                             (let ((ms (rx-scan-cset-bwd s cs1 (sa-ufx- eq 1) 0)))
                               (when gs
                                 (when (sa-ufx<? 0 (vector-length pre))
                                   (rx-apply-group-ops! pre ms gs ge))
                                 (when (sa-ufx<? 0 (vector-length mid))
                                   (rx-apply-group-ops! mid eq gs ge)))
                               (rx-build-flat-result s ms me ngroups gs ge))
                             (loop (sa-ufx+ eq 1)))))))))))
      ((eq? tag 'flat-cset)
       (let* ((cs1 (sa-uvector-ref plan 1))
              (plus? (sa-uvector-ref plan 2))
              (ngroups (sa-uvector-ref plan 3))
              (pre (sa-uvector-ref plan 4))
              (tail (sa-uvector-ref plan 5))
              (gs (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0)))
              (ge (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0))))
         (let loop ((from 0))
           (let ((pos (rx-find-cset s cs1 from len)))
             (if (sa-ufx<? pos 0)
                 jolt-nil
                 (let* ((after1 (if plus?
                                    (rx-scan-cset-fwd s cs1 (sa-ufx+ pos 1) len)
                                    (sa-ufx+ pos 1)))
                        (me (rx-exec-flat-ops s tail after1 len gs ge)))
                   (if me
                       (begin
                         (when (and gs (sa-ufx<? 0 (vector-length pre)))
                           (rx-apply-group-ops! pre pos gs ge))
                         (rx-build-flat-result s pos me ngroups gs ge))
                       (loop (if plus? (sa-ufx+ after1 1) (sa-ufx+ pos 1))))))))))
      ((eq? tag 'prefilter-lit)
       (let ((irx (sa-uvector-ref plan 1))
             (matcher (sa-uvector-ref plan 2))
             (consumer? (sa-uvector-ref plan 3))
             (lit (sa-uvector-ref plan 4))
             (c0 (sa-uvector-ref plan 5))
             (l1 (sa-uvector-ref plan 6)))
         (if consumer?
             (if (and (sa-ufx>=? len l1) (rx-str-match-at? s 0 lit l1))
                 (let* ((src (list s 0 len))
                        (init (cons src 0))
                        (matches (irregex-new-matches irx)))
                   (irregex-match-chunker-set! matches irregex-basic-string-chunker)
                   (if (matcher irregex-basic-string-chunker init src s 0 len matches rx-fail-false)
                       (begin
                         (%irregex-match-fail-set! matches #f)
                         (irregex-match-start-chunk-set! matches 0 src)
                         (irregex-match-start-index-set! matches 0 0)
                         (irx-result matches))
                       jolt-nil))
                 jolt-nil)
             (let loop ((from 0) (src #f) (init #f) (matches #f))
               (let ((pos (rx-find-lit s lit c0 l1 from len)))
                 (if (sa-ufx<? pos 0)
                     jolt-nil
                     (let* ((src (or src (list s 0 len)))
                            (init (or init (cons src 0)))
                            (matches (or matches
                                         (let ((mm (irregex-new-matches irx)))
                                           (irregex-match-chunker-set! mm irregex-basic-string-chunker)
                                           mm))))
                       (if (matcher irregex-basic-string-chunker init src s pos len matches rx-fail-false)
                           (begin
                             (%irregex-match-fail-set! matches #f)
                             (irregex-match-start-chunk-set! matches 0 src)
                             (irregex-match-start-index-set! matches 0 pos)
                             (irx-result matches))
                           (loop (sa-ufx+ pos 1) src init matches)))))))))
      ((eq? tag 'prefilter-cset)
       (let ((irx (sa-uvector-ref plan 1))
             (matcher (sa-uvector-ref plan 2))
             (consumer? (sa-uvector-ref plan 3))
             (tbl (sa-uvector-ref plan 4))
             (non-ascii? (sa-uvector-ref plan 5)))
         (if consumer?
             (if (and (sa-ufx<? 0 len)
                      (let ((k (char->integer (sa-ustring-ref s 0))))
                        (if (sa-ufx<? k 128) (sa-uvector-ref tbl k) non-ascii?)))
                 (let* ((src (list s 0 len))
                        (init (cons src 0))
                        (matches (irregex-new-matches irx)))
                   (irregex-match-chunker-set! matches irregex-basic-string-chunker)
                   (if (matcher irregex-basic-string-chunker init src s 0 len matches rx-fail-false)
                       (begin
                         (%irregex-match-fail-set! matches #f)
                         (irregex-match-start-chunk-set! matches 0 src)
                         (irregex-match-start-index-set! matches 0 0)
                         (irx-result matches))
                       jolt-nil))
                 jolt-nil)
             (let loop ((from 0) (src #f) (init #f) (matches #f))
               (let ((pos (rx-find-bitmap s tbl non-ascii? from len)))
                 (if (sa-ufx<? pos 0)
                     jolt-nil
                     (let* ((src (or src (list s 0 len)))
                            (init (or init (cons src 0)))
                            (matches (or matches
                                         (let ((mm (irregex-new-matches irx)))
                                           (irregex-match-chunker-set! mm irregex-basic-string-chunker)
                                           mm))))
                       (if (matcher irregex-basic-string-chunker init src s pos len matches rx-fail-false)
                           (begin
                             (%irregex-match-fail-set! matches #f)
                             (irregex-match-start-chunk-set! matches 0 src)
                             (irregex-match-start-index-set! matches 0 pos)
                             (irx-result matches))
                           (loop (sa-ufx+ pos 1) src init matches)))))))))
      (else ;; 'engine
       (let* ((irx (sa-uvector-ref plan 1))
              (src (list s 0 len))
              (matches (irregex-new-matches irx)))
         (irregex-match-chunker-set! matches irregex-basic-string-chunker)
         (let ((m (irregex-search/matches irx irregex-basic-string-chunker
                                          (cons src 0) src 0 matches)))
           (if m (irx-result m) jolt-nil)))))))

;; Fold over the nonempty matches of cset+ and flat-cset. Capture
;; boundaries are scratch space for this scan, consumed before the next step.
(define (rx-fold-cset plan s step seed)
  (let* ((simple? (eq? (vector-ref plan 0) 'cset+))
         (cs (vector-ref plan 1))
         (plus? (or simple? (vector-ref plan 2)))
         (n (if simple? 0 (vector-ref plan 3)))
         (pre (and (fx>? n 0) (vector-ref plan 4)))
         (tail (and (not simple?) (vector-ref plan 5)))
         (gs (and pre (make-vector (fx+ n 1) 0)))
         (ge (and pre (make-vector (fx+ n 1) 0)))
         (len (string-length s)))
    (let loop ((from 0) (acc seed))
      (let ((pos (rx-find-cset s cs from len)))
        (if (fx<? pos 0)
            acc
            (let* ((after (if plus? (rx-scan-cset-fwd s cs (fx+ pos 1) len) (fx+ pos 1)))
                   (me (if tail (rx-exec-flat-ops s tail after len gs ge) after)))
              (if me
                  (begin
                    (when pre (rx-apply-group-ops! pre pos gs ge))
                    (loop me (step acc pos me n gs ge)))
                  ;; All later starts inside the same greedy run have the
                  ;; same tail, and the character at its end is outside cs.
                  (loop (if plus? (fx+ after 1) after) acc))))))))

;; ---- re-seq executor over search plan ---------------------------------------
(define (rx-seq-with-plan plan s)
  (let ((tag (sa-uvector-ref plan 0))
        (len (string-length s)))
    (cond
      ((eq? tag 'pivot1-cset+)
       (let ((cs1 (sa-uvector-ref plan 1))
             (ch (sa-uvector-ref plan 2))
             (cs2 (sa-uvector-ref plan 3)))
         (let loop ((floor 0) (sfrom 1) (acc '()))
           (let ((eq (rx-char-index s ch sfrom len)))
             (if (sa-ufx<? eq 0)
                 (rx-rev-list->cseq acc)
                 (let ((eq1 (sa-ufx+ eq 1)))
                   (if (and (sa-ufx<? eq1 len)
                            (rx-cset-match? cs2 (sa-ustring-ref s eq1))
                            (rx-cset-match? cs1 (sa-ustring-ref s (sa-ufx- eq 1))))
                       (let ((ms (rx-scan-cset-bwd s cs1 (sa-ufx- eq 1) floor))
                             (me (rx-scan-cset-fwd s cs2 (sa-ufx+ eq1 1) len)))
                         (loop me (sa-ufx+ me 1) (cons (substring s ms me) acc)))
                       (loop floor eq1 acc))))))))
      ((eq? tag 'pivot1-g2-cset+)
       (let ((cs1 (sa-uvector-ref plan 1))
             (ch (sa-uvector-ref plan 2))
             (cs2 (sa-uvector-ref plan 3)))
         (let loop ((floor 0) (sfrom 1) (acc '()))
           (let ((eq (rx-char-index s ch sfrom len)))
             (if (sa-ufx<? eq 0)
                 (rx-rev-list->cseq acc)
                 (let ((eq1 (sa-ufx+ eq 1)))
                   (if (and (sa-ufx<? eq1 len)
                            (rx-cset-match? cs2 (sa-ustring-ref s eq1))
                            (rx-cset-match? cs1 (sa-ustring-ref s (sa-ufx- eq 1))))
                       (let ((ms (rx-scan-cset-bwd s cs1 (sa-ufx- eq 1) floor))
                             (me (rx-scan-cset-fwd s cs2 (sa-ufx+ eq1 1) len)))
                         (loop me (sa-ufx+ me 1)
                               (cons (mk-pvec 3 pv-bits pv-empty-node
                                              (vector (substring s ms me)
                                                      (substring s ms eq)
                                                      (substring s eq1 me))
                                              #f)
                                     acc)))
                       (loop floor eq1 acc))))))))
      ((eq? tag 'lit-g1-cset+)
       (let ((lit (sa-uvector-ref plan 1))
             (c0 (sa-uvector-ref plan 2))
             (l1 (sa-uvector-ref plan 3))
             (cs (sa-uvector-ref plan 4)))
         (let loop ((from 0) (acc '()))
           (let ((pos (rx-find-lit s lit c0 l1 from len)))
             (if (sa-ufx<? pos 0)
                 (rx-rev-list->cseq acc)
                 (let* ((gs (sa-ufx+ pos l1))
                        (ge (rx-scan-cset-fwd s cs gs len)))
                   (if (sa-ufx<? gs ge)
                       (loop ge (cons (mk-pvec 2 pv-bits pv-empty-node
                                               (vector (substring s pos ge) (substring s gs ge))
                                               #f)
                                      acc))
                       (loop (sa-ufx+ pos 1) acc))))))))
      ((eq? tag 'cset+)
       (let ((cs (sa-uvector-ref plan 1)))
         (let loop ((from 0) (acc '()))
           (let ((pos (rx-find-cset s cs from len)))
             (if (sa-ufx<? pos 0)
                 (rx-rev-list->cseq acc)
                 (let ((me (rx-scan-cset-fwd s cs (sa-ufx+ pos 1) len)))
                   (loop me (cons (substring s pos me) acc))))))))
      ((eq? tag 'lit-char)
       (let ((ch (sa-uvector-ref plan 1))
             (lit (sa-uvector-ref plan 2)))
         (let loop ((from 0) (acc '()))
           (let ((pos (rx-char-index s ch from len)))
             (if (sa-ufx<? pos 0)
                 (rx-rev-list->cseq acc)
                 (loop (sa-ufx+ pos 1) (cons lit acc)))))))
      ((eq? tag 'lit-str)
       (let ((lit (sa-uvector-ref plan 1))
             (c0 (sa-uvector-ref plan 2))
             (l1 (sa-uvector-ref plan 3)))
         (let loop ((from 0) (acc '()))
           (let ((pos (rx-str-index s lit c0 l1 from len)))
             (if (sa-ufx<? pos 0)
                 (rx-rev-list->cseq acc)
                 (loop (sa-ufx+ pos l1) (cons lit acc)))))))
      ((eq? tag 'flat-lit)
       (let* ((lit (sa-uvector-ref plan 1))
              (c0 (sa-uvector-ref plan 2))
              (l1 (sa-uvector-ref plan 3))
              (ngroups (sa-uvector-ref plan 4))
              (pre (sa-uvector-ref plan 5))
              (tail (sa-uvector-ref plan 6))
              (gs (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0)))
              (ge (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0))))
         (let loop ((from 0) (acc '()))
           (let ((pos (rx-find-lit s lit c0 l1 from len)))
             (if (sa-ufx<? pos 0)
                 (rx-rev-list->cseq acc)
                 (let ((me (rx-exec-flat-ops s tail (sa-ufx+ pos l1) len gs ge)))
                   (if me
                       (begin
                         (when (and gs (sa-ufx<? 0 (vector-length pre)))
                           (rx-apply-group-ops! pre pos gs ge))
                         (loop me (cons (rx-build-flat-result s pos me ngroups gs ge) acc)))
                       (loop (sa-ufx+ pos 1) acc))))))))
      ((eq? tag 'flat-pivot)
       (let* ((cs1 (sa-uvector-ref plan 1))
              (plus? (sa-uvector-ref plan 2))
              (lit (sa-uvector-ref plan 3))
              (c0 (sa-uvector-ref plan 4))
              (l1 (sa-uvector-ref plan 5))
              (ngroups (sa-uvector-ref plan 6))
              (pre (sa-uvector-ref plan 7))
              (mid (sa-uvector-ref plan 8))
              (tail (sa-uvector-ref plan 9))
              (gs (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0)))
              (ge (if (sa-ufx=? ngroups 0) #f (make-vector (sa-ufx+ ngroups 1) 0))))
         (let loop ((floor 0) (sfrom (if plus? 1 0)) (acc '()))
           (let ((eq (rx-find-lit s lit c0 l1 sfrom len)))
             (if (sa-ufx<? eq 0)
                 (rx-rev-list->cseq acc)
                 (let ((ok-prev (if plus? (rx-cset-match? cs1 (sa-ustring-ref s (sa-ufx- eq 1))) #t)))
                   (if (not ok-prev)
                       (loop floor (sa-ufx+ eq 1) acc)
                       (let ((me (rx-exec-flat-ops s tail (sa-ufx+ eq l1) len gs ge)))
                         (if me
                             (let ((ms (rx-scan-cset-bwd s cs1 (sa-ufx- eq 1) floor)))
                               (when gs
                                 (when (sa-ufx<? 0 (vector-length pre))
                                   (rx-apply-group-ops! pre ms gs ge))
                                 (when (sa-ufx<? 0 (vector-length mid))
                                   (rx-apply-group-ops! mid eq gs ge)))
                               (loop me (if plus? (sa-ufx+ me 1) me)
                                     (cons (rx-build-flat-result s ms me ngroups gs ge) acc)))
                             (loop floor (sa-ufx+ eq 1) acc))))))))))
      ((eq? tag 'flat-cset)
       (rx-rev-list->cseq
        (rx-fold-cset plan s
          (lambda (acc ms me n gs ge)
            (cons (rx-build-flat-result s ms me n gs ge) acc))
          '())))
      ((eq? tag 'prefilter-lit)
       (let ((irx (sa-uvector-ref plan 1))
             (matcher (sa-uvector-ref plan 2))
             (consumer? (sa-uvector-ref plan 3))
             (lit (sa-uvector-ref plan 4))
             (c0 (sa-uvector-ref plan 5))
             (l1 (sa-uvector-ref plan 6)))
         (if consumer?
             (let ((r (rx-find-with-plan plan s)))
               (if (jolt-nil? r) jolt-nil (make-cseqn r jolt-nil sk-cons jolt-nil 1)))
             (let loop ((from 0) (prev #f) (dirty? #f) (src #f) (init #f) (matches #f) (acc '()))
               (let ((pos (rx-find-lit s lit c0 l1 from len)))
                 (if (sa-ufx<? pos 0)
                     (rx-rev-list->cseq acc)
                     (let* ((src (or src (list s 0 len)))
                            (init (or init (cons src 0)))
                            (matches (or matches
                                         (let ((mm (irregex-new-matches irx)))
                                           (irregex-match-chunker-set! mm irregex-basic-string-chunker)
                                           mm))))
                       (when dirty?
                         (irregex-reset-matches! matches)
                         (irregex-match-chunker-set! matches irregex-basic-string-chunker)
                         (when prev (rx-set-prev-match-end! matches prev)))
                       (if (matcher irregex-basic-string-chunker init src s pos len matches rx-fail-false)
                           (begin
                             (%irregex-match-fail-set! matches #f)
                             (irregex-match-start-chunk-set! matches 0 src)
                             (irregex-match-start-index-set! matches 0 pos)
                             (let* ((me (sa-uvector-ref matches 6))
                                    (next (if (sa-ufx=? me pos) (sa-ufx+ me 1) me)))
                               (loop next me #t src init matches (cons (irx-result matches) acc))))
                           (loop (sa-ufx+ pos 1) prev #f src init matches acc)))))))))
      ((eq? tag 'prefilter-cset)
       (let ((irx (sa-uvector-ref plan 1))
             (matcher (sa-uvector-ref plan 2))
             (consumer? (sa-uvector-ref plan 3))
             (tbl (sa-uvector-ref plan 4))
             (non-ascii? (sa-uvector-ref plan 5)))
         (if consumer?
             (let ((r (rx-find-with-plan plan s)))
               (if (jolt-nil? r) jolt-nil (make-cseqn r jolt-nil sk-cons jolt-nil 1)))
             (let loop ((from 0) (prev #f) (dirty? #f) (src #f) (init #f) (matches #f) (acc '()))
               (let ((pos (rx-find-bitmap s tbl non-ascii? from len)))
                 (if (sa-ufx<? pos 0)
                     (rx-rev-list->cseq acc)
                     (let* ((src (or src (list s 0 len)))
                            (init (or init (cons src 0)))
                            (matches (or matches
                                         (let ((mm (irregex-new-matches irx)))
                                           (irregex-match-chunker-set! mm irregex-basic-string-chunker)
                                           mm))))
                       (when dirty?
                         (irregex-reset-matches! matches)
                         (irregex-match-chunker-set! matches irregex-basic-string-chunker)
                         (when prev (rx-set-prev-match-end! matches prev)))
                       (if (matcher irregex-basic-string-chunker init src s pos len matches rx-fail-false)
                           (begin
                             (%irregex-match-fail-set! matches #f)
                             (irregex-match-start-chunk-set! matches 0 src)
                             (irregex-match-start-index-set! matches 0 pos)
                             (let* ((me (sa-uvector-ref matches 6))
                                    (next (if (sa-ufx=? me pos) (sa-ufx+ me 1) me)))
                               (loop next me #t src init matches (cons (irx-result matches) acc))))
                           (loop (sa-ufx+ pos 1) prev #f src init matches acc)))))))))
      (else ;; 'engine
       (let* ((irx (sa-uvector-ref plan 1))
              (consumer? (sa-uvector-ref plan 2))
              (src (list s 0 len))
              (init (cons src 0))
              (matches (irregex-new-matches irx)))
         (let loop ((start 0) (prev #f) (acc '()))
           (let ((m (and (sa-ufx>=? len start)
                         (or (sa-ufx=? start 0) (not consumer?))
                         (begin
                           (when prev (irregex-reset-matches! matches))
                           (irregex-match-chunker-set! matches irregex-basic-string-chunker)
                           (when prev (rx-set-prev-match-end! matches prev))
                           (irregex-search/matches irx irregex-basic-string-chunker
                                                   init src start matches)))))
             (if m
                 (let* ((ms (sa-uvector-ref m 4))
                        (me (sa-uvector-ref m 6))
                        (next (if (sa-ufx=? me ms) (sa-ufx+ me 1) me)))
                   (loop next me (cons (irx-result m) acc)))
                 (rx-rev-list->cseq acc)))))))))

(def-var! "clojure.core" "re-pattern" jolt-re-pattern)
(def-var! "clojure.core" "re-matches" jolt-re-matches)
(def-var! "clojure.core" "re-find" jolt-re-find)
(def-var! "clojure.core" "re-seq" jolt-re-seq)
(def-var! "clojure.core" "re-matcher" jolt-re-matcher)
(def-var! "clojure.core" "re-groups" jolt-re-groups)
(def-var! "clojure.core" "regex?" jolt-regex?)
;; test probe: has this pattern's engine or search plan been built yet? The
;; lazy-compile gate asserts a fresh pattern answers false and a matched one true.
(def-var! "jolt.host" "regex-compiled?"
  (lambda (x) (if (and (regex-t? x) (or (regex-t-irx-cell x) (regex-t-search-cell x))) #t #f)))
;; test probe: the search plan re-find and re-seq run for this pattern, as a
;; keyword (:flat-lit, :prefilter-lit, :engine, ...), building it as a first
;; search would. Lets a gate pin which tier a pattern takes without timing it.
(def-var! "jolt.host" "regex-search-plan"
  (lambda (re)
    (jolt-keyword (symbol->string (vector-ref (regex-t-search-plan (jolt-re-pattern re)) 0)))))

;; ---- splitting ----------------------------------------------------------------
;; The two halves clojure.string/split and String.split share, here rather than
;; in java/natives-str.ss because the Gambit boot's string surface (rt-core.ss)
;; splits on a regex too and that file is not shared.

;; The exact text a pattern matches, when it matches exactly one string — or #f
;; when the pattern has any regex structure at all.
;;
;; A great many regex splits are not really regex splits: #"\n" is the single
;; commonest separator in line-oriented code, and it costs a full irregex search
;; per line to find a character. Splitting 20k lines on #"\n" measured ~10x
;; babashka (1086 ms vs 106 ms). Recognising the literal lets the same call take
;; the non-allocating str-index-of scan the literal-separator arm already uses.
;;
;; This is Java regex SOURCE, so a backslash escape is either a control letter or
;; a quoted punctuation character. Anything that can match more than one string —
;; a metacharacter, a quantifier, a class, a group, an anchor, a predefined class
;; like \d, an inline flag like (?i) — declines and keeps the engine. Declining
;; is always safe; only accepting wrongly would be a bug.
(define (regex-literal-text-range src start end)
  (and (fx<? start end)
       (let ((out (open-output-string)))
         (let loop ((i start))
           (if (fx>=? i end)
               (let ((text (get-output-string out)))       ; "" from \Q\E
                 (and (fx>? (string-length text) 0) text))
               (let ((c (string-ref src i)))
                 (cond
                   ((memv c '(#\. #\* #\+ #\? #\[ #\] #\( #\) #\{ #\} #\| #\^ #\$)) #f)
                   ((char=? c #\\)
                    (and (fx<? (fx+ i 1) end)
                         (let ((e (string-ref src (fx+ i 1))))
                           (cond
                             ((char=? e #\n) (write-char #\newline out) (loop (fx+ i 2)))
                             ((char=? e #\r) (write-char #\return out) (loop (fx+ i 2)))
                             ((char=? e #\t) (write-char #\tab out) (loop (fx+ i 2)))
                             ((char=? e #\f) (write-char #\page out) (loop (fx+ i 2)))
                             ;; \Q quotes up to \E or the end (Pattern/quote)
                             ((char=? e #\Q)
                              (let quoted ((i (fx+ i 2)))
                                (cond ((fx>=? i end) (loop i))
                                      ((and (char=? (string-ref src i) #\\) (fx<? (fx+ i 1) end)
                                            (char=? (string-ref src (fx+ i 1)) #\E))
                                       (loop (fx+ i 2)))
                                      (else (write-char (string-ref src i) out) (quoted (fx+ i 1))))))
                             ;; a quoted punctuation character stands for itself;
                             ;; a quoted LETTER or DIGIT is a class or a back
                             ;; reference (\d \w \s \b \p \1), never a literal
                             ((and (char>? e #\space) (char<=? e #\~)
                                   (not (char-alphabetic? e)) (not (char-numeric? e)))
                              (write-char e out) (loop (fx+ i 2)))
                             (else #f)))))
                   (else (write-char c out) (loop (fx+ i 1))))))))))

(define (regex-literal-text src)
  (regex-literal-text-range src 0 (string-length src)))

;; Parse a simple positive ASCII character class src[start..end) where
;; src[start] is '[' and src[end-1] is ']'. Returns a 128-slot boolean vector
;; or #f for anything with negation, ranges, nesting, intersection, non-ASCII,
;; or unmodelled escapes. Declining is always safe (falls back to irregex).
(define (regex-ascii-cset src start end)
  (let ((body-end (fx- end 1)))
    (and (fx<? (fx+ start 1) body-end)
         (not (char=? (string-ref src (fx+ start 1)) #\^))
         (let ((tbl (make-vector 128 #f)))
           (let loop ((i (fx+ start 1)))
             (if (fx>=? i body-end)
                 tbl
                 (let ((c (string-ref src i)))
                   (cond
                     ((memv c '(#\[ #\] #\- #\&)) #f)
                     ((char=? c #\\)
                      (and (fx<? (fx+ i 1) body-end)
                           (let ((e (string-ref src (fx+ i 1))))
                             (cond
                               ((char=? e #\n) (vector-set! tbl 10 #t) (loop (fx+ i 2)))
                               ((char=? e #\r) (vector-set! tbl 13 #t) (loop (fx+ i 2)))
                               ((char=? e #\t) (vector-set! tbl 9 #t) (loop (fx+ i 2)))
                               ((char=? e #\f) (vector-set! tbl 12 #t) (loop (fx+ i 2)))
                               ((char=? e #\s)
                                (vector-set! tbl 9 #t) (vector-set! tbl 10 #t)
                                (vector-set! tbl 11 #t) (vector-set! tbl 12 #t)
                                (vector-set! tbl 13 #t) (vector-set! tbl 32 #t)
                                (loop (fx+ i 2)))
                               ((and (char>? e #\space) (char<=? e #\~)
                                     (not (char-alphabetic? e)) (not (char-numeric? e)))
                                (vector-set! tbl (char->integer e) #t) (loop (fx+ i 2)))
                               (else #f)))))
                     ((fx<? (char->integer c) 128)
                      (vector-set! tbl (char->integer c) #t)
                      (loop (fx+ i 1)))
                     (else #f)))))))))

;; Classify a Java regex source into a cached split plan (computed once per
;; regex-t, never #f):
;;   'ws+                   #"\s+"   (Java [ \t\n\x0B\f\r]+)
;;   'ws                    #"\s"    (Java [ \t\n\x0B\f\r])
;;   'crlf                  #"\r?\n" (clojure.string/split-lines)
;;   (vector 'char ch lit)  1-char literal (lit kept for literal-replace-text)
;;   (cons 'lit str)        multi-char literal
;;   (cons 'char+ ch)       1-char literal followed by + (e.g. #" +", #",+")
;;   (cons 'cset tbl)       simple positive ASCII [...] class
;;   'engine                consult the search plan for C+, else use irregex
(define (regex-classify-split src)
  (let ((n (string-length src)))
    (cond
      ((string=? src "\\s+") 'ws+)
      ((string=? src "\\s") 'ws)
      ((string=? src "\\r?\\n") 'crlf)
      ((regex-literal-text-range src 0 n)
       => (lambda (lit)
            (if (fx=? (string-length lit) 1)
                (vector 'char (string-ref lit 0) lit)
                (cons 'lit lit))))
      ((and (fx>=? n 2) (char=? (string-ref src (fx- n 1)) #\+))
       (let ((lit (regex-literal-text-range src 0 (fx- n 1))))
         (if (and lit (fx=? (string-length lit) 1))
             (cons 'char+ (string-ref lit 0))
             'engine)))
      ((and (fx>=? n 3)
            (char=? (string-ref src 0) #\[)
            (char=? (string-ref src (fx- n 1)) #\]))
       (let ((tbl (regex-ascii-cset src 0 n)))
         (if tbl (cons 'cset tbl) 'engine)))
      (else 'engine))))

(define (regex-t-split-plan r)
  (or (regex-t-split-cell r)
      (let ((plan (regex-classify-split (regex-t-source r))))
        (regex-t-split-cell-set! r plan)
        plan)))

;; The one text R can match, or #f when there are several. The split plan has it for a
;; pattern written as its text; a class of one member and a group around a literal
;; ([.], (ab)) show it once parsed, in the search plan.
(define (regex-t-literal-text r)
  (let ((plan (regex-t-split-plan r)))
    (cond
      ((vector? plan) (vector-ref plan 2))
      ((and (pair? plan) (eq? (car plan) 'lit)) (cdr plan))
      (else (rx-plan-literal-text (regex-t-search-plan r))))))
(define (rx-plan-literal-text plan)
  (case (vector-ref plan 0)
    ((lit-char) (vector-ref plan 2))
    ((lit-str) (vector-ref plan 1))
    ((flat-lit)                          ; its op vectors hold group bounds alone
     (and (for-all (lambda (op) (memq (vector-ref op 0) '(gstart gend)))
                   (append (vector->list (vector-ref plan 5)) (vector->list (vector-ref plan 6))))
          (vector-ref plan 1)))
    (else #f)))

;; (re-split-rev irx s limit) -> (values rev-parts nout), splitting at each match.
;; Reuses one match vector, one source triple, and one init pair across every
;; match in the split (zero per-match search-state allocation). Returns parts in
;; reverse order along with their count so callers can trim trailing empties
;; from the head in O(1) per empty and build a pvec directly without reversing.
;;
;; java.util.regex.Pattern.split, step for step: each find adds the text from
;; the previous match's end to this match's start, except that a zero-width
;; match at the very start adds nothing; the limit-th part is the rest of the
;; input; the text after the last match is always the final part, even empty;
;; and no match at all is the input whole. A find after a zero-width match
;; starts one past it, as Matcher.find does, so the same match is never found
;; twice (#940). So (split "abc" #"" -1) is ["a" "b" "c" ""]: the zero-width
;; match at the end adds "c", and the empty rest after it is the last part.
(define (re-split-rev irx s limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s))
         (cap (and limit (fx>? limit 0) (fx- limit 1))))
    (if (and cap (fx=? cap 0))
        (values (list s) 1)
        (let* ((consumer? (flag-set? (irregex-flags irx) ~consumer?))
               (src (list s 0 len))
               (init (cons src 0))
               (matches (irregex-new-matches irx)))
          (let loop ((from 0) (index 0) (out '()) (nout 0) (prev #f))
            (let ((m (and (fx<=? from len)
                          (or (fx=? from 0) (not consumer?))
                          (begin
                            (when prev (irregex-reset-matches! matches))
                            (irregex-match-chunker-set! matches irregex-basic-string-chunker)
                            (when prev (rx-set-prev-match-end! matches prev))
                            (irregex-search/matches irx irregex-basic-string-chunker
                                                    init src from matches)))))
              (if (not m)
                  (if (fx=? nout 0)
                      (values (list s) 1)
                      (let ((tail-part (if (fx=? index len) "" (substring s index len))))
                        (values (cons tail-part out) (fx+ nout 1))))
                  ;; group 0 start/end slots under irregex-basic-string-chunker (irregex.scm:149,151)
                  (let* ((ms (vector-ref m 4))
                         (me (vector-ref m 6))
                         (next (if (fx=? ms me) (fx+ me 1) me)))
                    (cond
                      ((and (fx=? nout 0) (fx=? index 0) (fx=? ms 0) (fx=? me 0))
                       (loop next index out nout me))
                      ((and cap (fx>=? nout cap))
                       (let ((rest-part (if (fx=? index len) "" (substring s index len))))
                         (values (cons rest-part out) (fx+ nout 1))))
                      (else
                       (let ((part (if (fx=? index ms) "" (substring s index ms))))
                         (loop next me (cons part out) (fx+ nout 1) me))))))))))))

;; (re-split irx s limit) -> parts as a Scheme list (kept for jvm-split and Gambit).
(define (re-split irx s limit)
  (let-values (((rev n) (re-split-rev irx s limit)))
    (reverse rev)))

;; (re-split-with-delimiters irx s limit) -> parts interleaved with matched delimiters
;; (JDK 21 Pattern.splitWithDelimiters / String.splitWithDelimiters).
(define (re-split-with-delimiters irx s limit)
  (let* ((s (jolt-need-str s))
         (len (string-length s))
         (cap (and (fx>? limit 0) (fx- limit 1))))
    (if (and cap (fx=? cap 0))
        (list s)
        (let* ((consumer? (flag-set? (irregex-flags irx) ~consumer?))
               (src (list s 0 len))
               (init (cons src 0))
               (matches (irregex-new-matches irx)))
          (let loop ((from 0) (index 0) (out '()) (nmatch 0) (prev #f))
            (let ((m (and (fx<=? from len)
                          (or (fx=? from 0) (not consumer?))
                          (begin
                            (when prev (irregex-reset-matches! matches))
                            (irregex-match-chunker-set! matches irregex-basic-string-chunker)
                            (when prev (rx-set-prev-match-end! matches prev))
                            (irregex-search/matches irx irregex-basic-string-chunker
                                                    init src from matches)))))
              (if (not m)
                  (if (fx=? nmatch 0)
                      (list s)
                      (let* ((tail (if (fx=? index len) "" (substring s index len)))
                             (rev (cons tail out))
                             (rev (if (fx=? limit 0)
                                      (let drop ((xs rev))
                                        (if (and (pair? xs) (string=? (car xs) ""))
                                            (drop (cdr xs))
                                            xs))
                                      rev)))
                        (reverse rev)))
                  (let* ((ms (vector-ref m 4))
                         (me (vector-ref m 6))
                         (next (if (fx=? ms me) (fx+ me 1) me)))
                    (cond
                      ((and (fx=? nmatch 0) (fx=? index 0) (fx=? ms 0) (fx=? me 0))
                       (loop next index out nmatch me))
                      ((and cap (fx>=? nmatch cap))
                       (let ((rest-part (if (fx=? index len) "" (substring s index len))))
                         (reverse (cons rest-part out))))
                      (else
                       (let ((part (if (fx=? index ms) "" (substring s index ms)))
                             (delim (if (fx=? ms me) "" (substring s ms me))))
                         (loop next me (cons delim (cons part out)) (fx+ nmatch 1) me))))))))))))

;; ---- replacing --------------------------------------------------------------
;; The same split of labor for clojure.string/replace and replace-first: here
;; so rt-core.ss's Gambit string surface replaces on a regex with the code
;; natives-str.ss uses.
(define (string-has-char? s c)
  (let loop ((i 0))
    (cond ((fx=? i (string-length s)) #f)
          ((char=? (string-ref s i) c) #t)
          (else (loop (fx+ i 1))))))

;; Group N's replacement text: empty when the group did not participate, and the
;; JVM's IndexOutOfBoundsException ("No group N") when N exceeds the count.
(define (group-text m ref)
  (if (fx>? ref (irregex-match-num-submatches m))
      (jolt-throw (jolt-host-throwable
                   "java.lang.IndexOutOfBoundsException"
                   (string-append "No group " (number->string ref))))
      (let ((g (irregex-match-substring m ref)))
        (if g g ""))))

;; A ${name} reference: `i` is the index of the `{`. Returns (next-index . text).
;; The braced form names a group (never a number): a missing `}`, an empty or
;; digit-leading name, and a name no group carries are each the JVM's error.
(define (parse-braced-ref repl m i)
  (let ((len (string-length repl)))
    (define (bad msg)
      (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException" msg)))
    (let close ((k (fx+ i 1)))
      (if (fx>=? k len)
          (bad "named capturing group is missing trailing '}'")
          (if (char=? (string-ref repl k) #\})
              (let ((name (substring repl (fx+ i 1) k)))
                (cond
                  ((fx=? (string-length name) 0)
                   (bad "named capturing group has 0 length name"))
                  ((char<=? #\0 (string-ref name 0) #\9)
                   (bad (string-append "capturing group name {" name
                                       "} starts with digit character")))
                  (else
                   (let ((sym (string->symbol name)))
                     (if (assq sym (irregex-match-names m))
                         (let ((g (irregex-match-substring m sym)))
                           (cons (fx+ k 1) (if g g "")))
                         (bad (string-append "No group with name {" name "}")))))))
              (close (fx+ k 1)))))))

;; The group number of a $N reference starting at index i (a digit): a greedy run
;; of digits clipped to the longest prefix that is a valid group (JVM
;; appendReplacement), so "$12" with one group is group 1 then a literal "2".
;; Returns (next-index . text).
(define (parse-group-ref repl m i)
  (let ((len (string-length repl))
        (ngroups (irregex-match-num-submatches m)))
    (define (digit? c) (char<=? #\0 c #\9))
    (define (dv c) (fx- (char->integer c) 48))
    (let consume ((j (fx+ i 1)) (ref (dv (string-ref repl i))))
      (if (and (fx<? j len)
               (digit? (string-ref repl j))
               (fx<=? (+ (* ref 10) (dv (string-ref repl j))) ngroups))
          (consume (fx+ j 1) (+ (* ref 10) (dv (string-ref repl j))))
          (cons j (group-text m ref))))))

;; Matcher.appendReplacement syntax: $N inserts group N's text and ${name} the
;; text of the named group, while a backslash escapes the next character, so \\
;; inserts one backslash and \$ a literal dollar. A dangling backslash, a `$`
;; that does not start a group reference, and a group index past the count are
;; errors, matching the JVM. Unlike $N, ${...} is a name reference and never a
;; number, so ${1} is the same error as ${y} when no group is named "1".
(define (expand-dollar repl m)
  (let ((len (string-length repl)))
    (let loop ((i 0) (acc '()))
      (if (fx>=? i len)
          (strings-append (reverse acc))
          (let ((c (string-ref repl i)))
            (cond
              ((char=? c #\\)
               (if (fx>=? (fx+ i 1) len)
                   (jolt-throw (jolt-host-throwable
                                "java.lang.IllegalArgumentException"
                                "character to be escaped is missing"))
                   (loop (fx+ i 2)
                         (cons (string (string-ref repl (fx+ i 1))) acc))))
              ((and (char=? c #\$) (fx>=? (fx+ i 1) len))
               (jolt-throw (jolt-host-throwable
                            "java.lang.IllegalArgumentException"
                            "Illegal group reference: group index is missing")))
              ((and (char=? c #\$)
                    (char<=? #\0 (string-ref repl (fx+ i 1)) #\9))
               (let ((r (parse-group-ref repl m (fx+ i 1))))
                 (loop (car r) (cons (cdr r) acc))))
              ((and (char=? c #\$) (char=? (string-ref repl (fx+ i 1)) #\{))
               (let ((r (parse-braced-ref repl m (fx+ i 1))))
                 (loop (car r) (cons (cdr r) acc))))
              ((char=? c #\$)
               (jolt-throw (jolt-host-throwable
                            "java.lang.IllegalArgumentException"
                            "Illegal group reference")))
              (else (loop (fx+ i 1) (cons (string c) acc)))))))))


;; One match's replacement text. A string gets $N expansion; a fn (jolt closure)
;; is called with the match result (whole string, or [whole g1 ...] when grouped)
;; and its result stringified.
(define (replacement-text replacement m)
  (cond
    ((string? replacement) (expand-dollar replacement m))
    ((procedure? replacement) (fn-replacement (jolt-invoke replacement (irx-result m))))
    ((jolt-nil? replacement) (replacement-string replacement))
    (else (jolt-str-render-one replacement))))

;; clojure.string/replace quotes what a fn answers, which takes a String alone.
(define (fn-replacement v)
  (if (string? v) v (jolt-cast-throw v "java.lang.String" (jolt-null-invoke "String.indexOf(int)" "s"))))

;; A flat scan always fills every group. Supply those spans to the same
;; replacement parser as the engine, sharing one match vector across the scan.
;; Plain text needs neither that vector nor the compiled irregex.
(define (rx-replace-cset plan pat s repl)
  (let* ((len (string-length s))
         (m (and (or (string-has-char? repl #\$) (string-has-char? repl #\\))
                 (irregex-new-matches (regex-t-irx pat))))
         (last 0))
    (when m
      (let ((src (list s 0 len)))
        (irregex-match-chunker-set! m irregex-basic-string-chunker)
        (do ((i 0 (fx+ i 1))) ((fx>? i (irx-num-submatches m)))
          (irregex-match-start-chunk-set! m i src)
          (irregex-match-end-chunk-set! m i src))))
    (let ((parts
           (rx-fold-cset plan s
             (lambda (acc ms me n gs ge)
               (when m
                 (irregex-match-start-index-set! m 0 ms)
                 (irregex-match-end-index-set! m 0 me)
                 (do ((i 1 (fx+ i 1))) ((fx>? i n))
                   (irregex-match-start-index-set! m i (vector-ref gs i))
                   (irregex-match-end-index-set! m i (vector-ref ge i))))
               (let ((gap (if (fx=? last ms) "" (substring s last ms))))
                 (set! last me)
                 (cons (if m (expand-dollar repl m) repl) (cons gap acc))))
             '())))
      (if (null? parts) s
          (strings-append (reverse (cons (substring s last len) parts)))))))

(define (rx-replace-all pat s repl)
  (let ((plan (and (string? repl) (regex-t-search-plan pat))))
    (if (and plan (memq (vector-ref plan 0) '(cset+ flat-cset)))
        (rx-replace-cset plan pat s repl)
        (re-replace (regex-t-irx pat) s repl #t))))

;; regex replace, first or all matches.
(define (re-replace irx s replacement all?)
  (let ((len (string-length s)))
    (let loop ((start 0) (last 0) (acc '()) (prev #f))
      (let ((m (and (fx<=? start len) (irx-search-from irx s start prev))))
        (if (not m)
            (strings-append (reverse (cons (substring s last len) acc)))
            (let ((ms (irregex-match-start-index m 0))
                  (me (irregex-match-end-index m 0)))
              (let ((acc2 (cons (replacement-text replacement m)
                                (cons (substring s last ms) acc))))
                ;; advance to the match end, or one past a zero-width match —
                ;; which is emitted like any other, then stepped over. The same
                ;; rule re-seq and the matcher's .find use.
                (if all?
                    (loop (if (fx=? me ms) (fx+ me 1) me) me acc2 me)
                    (strings-append (reverse (cons (substring s me len) acc2)))))))))))

;; Matcher.replaceAll / .replaceFirst as the JDK writes them: a reset, which drops a
;; region too, then find after find. The matcher stays where the last find left it, so
;; a .find after .replaceFirst goes on behind the match. After .replaceAll of a string,
;; which reads nothing off the matcher, it stands behind the text.
(define (jolt-matcher-replace m replacement all?)
  (unless all? (replacement-given replacement))
  (matcher-reset! m)
  (let ((s (matcher-t-str m)))
    (if (and all? (string? replacement))
        (let ((r (re-replace (matcher-t-irx m) s replacement #t)))
          (matcher-t-pos-set! m (fx+ (string-length s) 1))
          r)
        (let loop ((last 0) (acc '()))
          (let ((mm (and (or all? (null? acc)) (matcher-find! m))))
            (cond
              (mm (let* ((ms (irregex-match-start-index mm 0)) (me (irregex-match-end-index mm 0))
                         (text (expand-dollar (matcher-replacement m replacement mm) mm)))
                    (loop me (cons text (cons (substring s last ms) acc)))))
              ((null? acc) s)
              (else (strings-append (reverse (cons (substring s last (string-length s)) acc))))))))))
;; REPLACEMENT for the match MM of matcher M: itself, or what a Function answers for
;; the match, which it reads off the matcher and may not move on.
(define (matcher-replacement m replacement mm)
  (if (or (string? replacement) (jolt-nil? replacement))
      (replacement-string replacement)
      (let* ((pos (matcher-t-pos m)) (r (jolt-fi-call replacement "apply" m)))
        (unless (and (eq? (matcher-t-last m) mm) (eqv? (matcher-t-pos m) pos))
          (throw-jvm 'ConcurrentModificationException jolt-nil))
        (replacement-string r))))
(define (replacement-string r)
  (if (string? r)
      r
      (jolt-cast-throw r "java.lang.String" (jolt-null-invoke "String.length()" "replacement"))))
;; replaceFirst refuses a null before it looks for a match, replaceAll at the first one
(define (replacement-given replacement)
  (if (jolt-nil? replacement)
      (throw-jvm 'NullPointerException "replacement")
      replacement))

;; A regex that is really a literal, replaced by a string that is really a
;; literal, is a plain search-and-replace — the same recognition split uses.
;; (str/replace s #"abc" "xyz") ran the engine over every position and measured
;; ~10x babashka (1661 ms vs 174 ms) where THIS function's own literal arm did
;; the identical work in 171 ms.
;;
;; Answers the literal text to search for, or #f to keep the engine. It declines
;; whenever the replacement could mean more than itself: a $-group reference or
;; a backslash escape, both of which the engine path expands, or a FUNCTION,
;; which has to be called with each match. Declining is always safe.
(define (literal-replace-text pat repl)
  (and (jolt-regex? pat)
       (string? repl)
       (not (string-has-char? repl #\$))
       (not (string-has-char? repl #\\))
       (regex-t-literal-text pat)))
