;; tz-primitives.ss — the irreducible libc time primitives, exposed to Clojure.
;;
;; The java.time.* implementation lives in the jolt-lang/time library as portable
;; Clojure, but two operations need libc and can't be expressed there: the offset
;; of a named IANA zone at an instant (localtime/tzset reading /usr/share/zoneinfo)
;; and locale-specific month/day names (strftime). Both degrade gracefully — the
;; library falls back to its own rule tables / English names when these return nil.
;;
;; jolt.host/tz-offset-seconds  (zone-id epoch-seconds) -> seconds east of UTC | nil
;; jolt.host/locale-name        (locale-id tm-mon tm-wday fmt) -> string | nil
;; jolt.host/tz-backend         :libc | :fallback

;; LC_TIME varies by platform: 5 on macOS, 2 on Linux/glibc.
(define tzp-LC_TIME (if (eq? (sa-os-family) 'macos) 5 2))
(define tzp-mutex (make-mutex))

;; Guard-wrapped FFI via jolt-foreign-proc-safe (deferred symbol lookup so a
;; missing entry doesn't abort boot). nil on failure -> graceful fallback.
;; setlocale's result is read as `string`, not void*: it is a locale NAME, and the
;; two things this file does with it both need it as one. NULL (the failure answer,
;; and what an uninstalled locale returns) then arrives as #f rather than the
;; address 0 — which is TRUTHY in Scheme, so a void* result made every failure read
;; as success. And `string` COPIES out of libc's static buffer, which the next
;; setlocale call is free to overwrite, so a saved name survives its own restore.
(define tzp-setlocale (jolt-foreign-proc-safe "setlocale" '(int string) 'string))
(define tzp-strftime  (jolt-foreign-proc-safe "strftime"  '(u8* size_t string void*) 'size_t))
(define tzp-setenv    (jolt-foreign-proc-safe "setenv"    '(string string int) 'int))
(define tzp-unsetenv  (jolt-foreign-proc-safe "unsetenv"  '(string) 'int))
(define tzp-getenv    (jolt-foreign-proc-safe "getenv"    '(string) 'string))
(define tzp-tzset     (jolt-foreign-proc-safe "tzset"     '() 'void))
(define tzp-localtime (jolt-foreign-proc-safe "localtime" '(void*) 'void*))

;; LC_TIME is process-global, exactly like TZ below, so every probe that writes it
;; puts it back. setlocale(cat, NULL) queries without setting, which is how the
;; previous value is read; a #f query answer means libc would not tell us, and
;; there is nothing safe to restore to, so that case leaves the category alone
;; rather than guessing at "C".
(define (tzp-locale-restore! saved)
  (when saved (tzp-setlocale tzp-LC_TIME saved)))

;; The locale's identity without its codeset, lowercased: "en_US.UTF-8" and
;; "en_US.utf8" name the same locale, while bionic answering "C.UTF-8" for a
;; request it did not honor names none of it.
(define (tzp-locale-root name)
  (let loop ((i 0) (out '()))
    (if (fx=? i (string-length name))
        (list->string (reverse out))
        (let ((c (char-downcase (string-ref name i))))
          (cond ((or (char=? c #\.) (char=? c #\@))
                 (list->string (reverse out)))
                ((char=? c #\-)
                 (loop (fx+ i 1) (cons #\_ out)))
                (else (loop (fx+ i 1) (cons c out))))))))

;; Does this libc really put LC_TIME into REQUESTED? A non-NULL setlocale answer
;; is not the same question: bionic accepts an unavailable locale and silently
;; keeps C.UTF-8, so the name read BACK decides — an uninstalled request is not
;; reported as honored, which is what keeps locale-name's nil-says-fall-back
;; contract true on Android.
(define (tzp-locale-honored? requested)
  (and (tzp-setlocale tzp-LC_TIME requested)
       (let ((now (tzp-setlocale tzp-LC_TIME #f)))
         (and now (string=? (tzp-locale-root now) (tzp-locale-root requested))))))

;; Capability probe: has libc a real en_US locale to name months from?
;;
;; It RESTORES LC_TIME, for the same reason tzp-offset-probe restores TZ. This runs
;; at boot, unconditionally, so leaving it set left every jolt process in
;; en_US.UTF-8 — a C program starts in "C" — and any later strftime, localtime or
;; nl_langinfo, jolt's own or a user's through jolt.ffi, silently answered from a
;; locale nobody selected. An embedder that had chosen its own locale before
;; calling into jolt lost it.
;;
;; dynamic-wind, not straight-line code, so the throw the guard is here to catch
;; cannot leave the category clobbered on its way out.
(define tzp-locale-available?
  (and tzp-setlocale tzp-strftime
       (guard (e (#t #f))
         (let ((saved (tzp-setlocale tzp-LC_TIME #f)))
           (dynamic-wind
             (lambda () #f)
             (lambda () (and (tzp-locale-honored? "en_US.UTF-8") #t))
             (lambda () (tzp-locale-restore! saved)))))))

;; FFI symbols present? (setenv/getenv/unsetenv are POSIX-only, so this is #f on
;; Windows). getenv and unsetenv are required here too: tzp-offset-raw needs both
;; to save/restore TZ around its write, and without that guarantee a resolve
;; failure on either would silently reintroduce the TZ leak this file exists to
;; prevent, rather than falling back to the DST-table backend.
(define tzp-tz-symbols? (and tzp-setenv tzp-tzset tzp-localtime tzp-getenv tzp-unsetenv))

;; zone offset in seconds east of UTC at an epoch-second instant, via libc.
;; struct tm layout (64-bit): 9 ints(36) + pad(4) + long tm_gmtoff at byte 40.
;; localtime returns a STATIC buffer — do NOT foreign-free it.
;; TZ is process-global, so it is saved and restored around the write. Without
;; that, this leaves the process in whichever zone it last probed: the capability
;; check below ends on "UTC", so every jolt process was left in UTC and any later
;; localtime() — jolt's own, or a user's through jolt.ffi — answered UTC while
;; the machine was somewhere else. getenv returns #f when TZ was unset, which is
;; the common case and restores with unsetenv rather than an empty TZ (an empty
;; TZ means UTC, not "unset").
;;
;; Chez's `string` return copies the char* into a Scheme string, so `saved`
;; survives the setenv that immediately follows it; a raw pointer into environ
;; would not.
;;
;; dynamic-wind rather than straight-line code so a throw between the two cannot
;; leave TZ clobbered — the same shape jolt-with-mutex itself uses.
(define (tzp-restore-tz! saved)
  (if saved
      (tzp-setenv "TZ" saved 1)
      (tzp-unsetenv "TZ"))
  (tzp-tzset))

;; Is `zone` the one libc is already in? TZ names it, or TZ is unset and it is
;; the machine's zone as the system names it (inst-time.ss
;; tz-machine-zone-found, the /etc/localtime libc reads). Then localtime answers for it as is, and the TZ switch -- the two
;; zone loads that make a probe cost a millisecond -- is skipped. This is the
;; default zone, which is what a Date's toString and getters ask about.
;; inst-time.ss, loaded after this file, installs its lookup here.
(define tzp-machine-zone (lambda () #f))
(define (tzp-set-machine-zone-source! f) (set! tzp-machine-zone f))
(define (tzp-zone-current? zone saved)
  (if saved
      (string=? saved zone)
      (let ((m (tzp-machine-zone))) (and m (string=? zone m)))))
(define (tzp-in-zone zone thunk)          ; caller holds tzp-mutex
  (let ((saved (tzp-getenv "TZ")))
    (if (tzp-zone-current? zone saved)
        (thunk)
        (dynamic-wind
          (lambda ()
            (tzp-setenv "TZ" zone 1)
            (tzp-tzset))
          thunk
          (lambda () (tzp-restore-tz! saved))))))

(define (tzp-offset-probe zone epoch)   ; caller holds tzp-mutex
  (tzp-in-zone zone
    (lambda ()
      (let ((tp (sa-foreign-alloc 8)))
        (sa-foreign-set! 'long tp 0 epoch)
        (let ((tm (tzp-localtime tp)))
          (sa-foreign-free tp)
          (and tm (not (eq? tm 0)) (sa-foreign-ref 'long tm 40)))))))

;; Direct IANA TZif (RFC 8536 / RFC 9636) binary parser + POSIX TZ rule
;; evaluator, with a lock-free immutable snapshot cache per zone.
;;
;; Answering tzp-tz-offset and tzp-tz-abbrev directly from parsed zoneinfo
;; tables avoids acquiring tzp-mutex, mutating TZ, calling tzset() twice, and
;; reading libc's static tm buffer on every uncached instant. When a tzfile is
;; unavailable, malformed, uses leap seconds, or carries an unparseable POSIX
;; footer (e.g. Windows without TZDIR, custom POSIX TZ strings, missing zone
;; names), lookups fall through cleanly to the libc probe below.
;; A zone's bytes come from a file of its own under the zoneinfo directory, or
;; on bionic out of the one bundle that holds them all (tzp-bionic-read-zone).

(define tzp-tzif-max-bytes 1048576)
(define tzp-tzif-cache-cap 1024)
(define tzp-tzif-miss-cap 256)

;; Reject empty names, leading / : \, trailing /, empty segments (//),
;; dot segments (. or ..), backslashes, and NUL bytes so a caller-supplied
;; zone id can never escape the zoneinfo root.
(define (tzp-tzif-valid-zone? zone)
  (and (string? zone)
       (let ((n (string-length zone)))
         (and (fx>? n 0)
              (let ((c0 (string-ref zone 0)))
                (not (or (char=? c0 #\/) (char=? c0 #\:) (char=? c0 #\\))))
              (not (char=? (string-ref zone (fx- n 1)) #\/))
              (let loop ((i 0) (seg 0))
                (cond
                  ((fx=? i n)
                   (let ((slen (fx- n seg)))
                     (and (fx>? slen 0)
                          (not (and (fx=? slen 1) (char=? (string-ref zone seg) #\.)))
                          (not (and (fx=? slen 2)
                                    (char=? (string-ref zone seg) #\.)
                                    (char=? (string-ref zone (fx+ seg 1)) #\.))))))
                  (else
                   (let ((c (string-ref zone i)))
                     (cond
                       ((or (char=? c #\\) (fx=? (char->integer c) 0)) #f)
                       ((char=? c #\/)
                        (let ((slen (fx- i seg)))
                          (and (fx>? slen 0)
                               (not (and (fx=? slen 1) (char=? (string-ref zone seg) #\.)))
                               (not (and (fx=? slen 2)
                                         (char=? (string-ref zone seg) #\.)
                                         (char=? (string-ref zone (fx+ seg 1)) #\.)))
                               (loop (fx+ i 1) (fx+ i 1)))))
                       (else (loop (fx+ i 1) seg)))))))))))

;; Calendar helpers (Howard Hinnant's O(1) civil-from-days / days-from-civil).
;; Exact for all proleptic Gregorian years, positive and negative.
(define tzp-cum-days      '#(0 0 31 59 90 120 151 181 212 243 273 304 334))
(define tzp-cum-days-leap '#(0 0 31 60 91 121 152 182 213 244 274 305 335))
(define tzp-mdays         '#(0 31 28 31 30 31 30 31 31 30 31 30 31))
(define tzp-mdays-leap    '#(0 31 29 31 30 31 30 31 31 30 31 30 31))

(define (tzp-leap-year? y)
  (and (= (mod y 4) 0)
       (or (not (= (mod y 100) 0))
           (= (mod y 400) 0))))

(define (tzp-utc-year epoch)
  (let* ((days (div epoch 86400))
         (z (+ days 719468))
         (era (div z 146097))
         (doe (- z (* era 146097)))
         (yoe (quotient (+ (- doe (quotient doe 1460))
                           (quotient doe 36524)
                           (- (quotient doe 146096)))
                        365))
         (y (+ yoe (* era 400)))
         (doy (- doe (+ (* 365 yoe) (quotient yoe 4) (- (quotient yoe 100)))))
         (mp (quotient (+ (* 5 doy) 2) 153))
         (m (if (< mp 10) (+ mp 3) (- mp 9))))
    (if (<= m 2) (+ y 1) y)))

(define (tzp-days-from-year year)
  (let* ((y (- year 1))
         (era (div y 400))
         (yoe (- y (* era 400)))
         (doe (+ (* 365 yoe) (quotient yoe 4) (- (quotient yoe 100)) 306)))
    (- (+ (* era 146097) doe) 719468)))

;; POSIX TZ string parser (IEEE 1003.1 + RFC 8536 v3 extensions).
;; Returns:
;;   #f                                              when s is empty
;;   'unsupported                                    when non-empty but unparseable
;;   #('fixed std-off std-abbrev)                    fixed-offset rule
;;   #('dst std-off std-ab dst-off dst-ab start end) DST rule
(define (tzp-ascii-digit? c) (and (char>=? c #\0) (char<=? c #\9)))

(define (tzp-posix-parse-uint s pos max-digits max-val)
  (let ((n (string-length s)))
    (let loop ((i pos) (k 0) (acc 0))
      (if (and (fx<? i n) (fx<? k max-digits) (tzp-ascii-digit? (string-ref s i)))
          (loop (fx+ i 1) (fx+ k 1)
                (+ (* acc 10) (fx- (char->integer (string-ref s i)) 48)))
          (if (and (fx>? k 0) (<= acc max-val))
              (values acc i)
              (values #f pos))))))

(define (tzp-posix-parse-name s pos)
  (let ((n (string-length s)))
    (if (fx>=? pos n)
        (values #f pos)
        (if (char=? (string-ref s pos) #\<)
            (let loop ((i (fx+ pos 1)))
              (cond
                ((fx>=? i n) (values #f pos))
                ((char=? (string-ref s i) #\>)
                 (if (fx>? i (fx+ pos 1))
                     (values (substring s (fx+ pos 1) i) (fx+ i 1))
                     (values #f pos)))
                ((fx=? (char->integer (string-ref s i)) 0) (values #f pos))
                (else (loop (fx+ i 1)))))
            (let loop ((i pos))
              (if (and (fx<? i n)
                       (let ((c (string-ref s i)))
                         (not (or (tzp-ascii-digit? c)
                                  (char=? c #\+) (char=? c #\-)
                                  (char=? c #\,) (char=? c #\<)
                                  (char=? c #\>) (char=? c #\/)
                                  (char=? c #\:) (fx=? (char->integer c) 0)))))
                  (loop (fx+ i 1))
                  (if (fx>? i pos)
                      (values (substring s pos i) i)
                      (values #f pos))))))))

;; Parse [+|-]h[h[h]][:mm[:ss]] -> signed seconds (POSIX sign; caller negates
;; for std/dst offsets, keeps sign for transition times).
(define (tzp-posix-parse-hms s pos max-h)
  (let ((n (string-length s)))
    (if (fx>=? pos n)
        (values #f pos)
        (let* ((c0 (string-ref s pos))
               (sign (cond ((char=? c0 #\-) -1) ((char=? c0 #\+) 1) (else 1)))
               (p0 (if (or (char=? c0 #\-) (char=? c0 #\+)) (fx+ pos 1) pos)))
          (call-with-values (lambda () (tzp-posix-parse-uint s p0 3 max-h))
            (lambda (h p1)
              (if (not h)
                  (values #f pos)
                  (if (and (fx<? p1 n) (char=? (string-ref s p1) #\:))
                      (call-with-values (lambda () (tzp-posix-parse-uint s (fx+ p1 1) 2 59))
                        (lambda (m p2)
                          (if (not m)
                              (values #f pos)
                              (if (and (fx<? p2 n) (char=? (string-ref s p2) #\:))
                                  (call-with-values (lambda () (tzp-posix-parse-uint s (fx+ p2 1) 2 59))
                                    (lambda (sec p3)
                                      (if (not sec)
                                          (values #f pos)
                                          (values (* sign (+ (* h 3600) (* m 60) sec)) p3))))
                                  (values (* sign (+ (* h 3600) (* m 60))) p2)))))
                      (values (* sign (* h 3600)) p1)))))))))

(define (tzp-posix-parse-rule-spec s pos)
  (let ((n (string-length s)))
    (define (finish kind a b c p)
      (if (and (fx<? p n) (char=? (string-ref s p) #\/))
          (call-with-values (lambda () (tzp-posix-parse-hms s (fx+ p 1) 167))
            (lambda (t p2)
              (if t
                  (values (vector kind a b c t) p2)
                  (values #f pos))))
          (values (vector kind a b c 7200) p)))
    (if (fx>=? pos n)
        (values #f pos)
        (let ((c (string-ref s pos)))
          (cond
            ((or (char=? c #\M) (char=? c #\m))
             (call-with-values (lambda () (tzp-posix-parse-uint s (fx+ pos 1) 2 12))
               (lambda (m p1)
                 (if (and m (fx>=? m 1) (fx<? p1 n) (char=? (string-ref s p1) #\.))
                     (call-with-values (lambda () (tzp-posix-parse-uint s (fx+ p1 1) 1 5))
                       (lambda (wk p2)
                         (if (and wk (fx>=? wk 1) (fx<? p2 n) (char=? (string-ref s p2) #\.))
                             (call-with-values (lambda () (tzp-posix-parse-uint s (fx+ p2 1) 1 6))
                               (lambda (d p3)
                                 (if d (finish 'm m wk d p3) (values #f pos))))
                             (values #f pos))))
                     (values #f pos)))))
            ((char=? c #\J)
             (call-with-values (lambda () (tzp-posix-parse-uint s (fx+ pos 1) 3 365))
               (lambda (j p1)
                 (if (and j (fx>=? j 1)) (finish 'J j 0 0 p1) (values #f pos)))))
            ((tzp-ascii-digit? c)
             (call-with-values (lambda () (tzp-posix-parse-uint s pos 3 365))
               (lambda (d p1)
                 (if d (finish 'n d 0 0 p1) (values #f pos)))))
            (else (values #f pos)))))))

(define (tzp-parse-posix-tz s)
  (let ((n (string-length s)))
    (if (fx=? n 0)
        #f
        (call-with-values (lambda () (tzp-posix-parse-name s 0))
          (lambda (std-ab p1)
            (if (not std-ab)
                'unsupported
                (call-with-values (lambda () (tzp-posix-parse-hms s p1 24))
                  (lambda (std-raw p2)
                    (if (not std-raw)
                        'unsupported
                        (let ((std-off (- std-raw)))
                          (if (fx=? p2 n)
                              (vector 'fixed std-off std-ab)
                              (call-with-values (lambda () (tzp-posix-parse-name s p2))
                                (lambda (dst-ab p3)
                                  (if (not dst-ab)
                                      'unsupported
                                      (let ((parse-rules
                                             (lambda (dst-off p4)
                                               (if (and (fx<? p4 n) (char=? (string-ref s p4) #\,))
                                                   (call-with-values (lambda () (tzp-posix-parse-rule-spec s (fx+ p4 1)))
                                                     (lambda (start-spec p5)
                                                       (if (and start-spec (fx<? p5 n) (char=? (string-ref s p5) #\,))
                                                           (call-with-values (lambda () (tzp-posix-parse-rule-spec s (fx+ p5 1)))
                                                             (lambda (end-spec p6)
                                                               (if (and end-spec (fx=? p6 n))
                                                                   (vector 'dst std-off std-ab dst-off dst-ab start-spec end-spec)
                                                                   'unsupported)))
                                                           'unsupported)))
                                                   'unsupported))))
                                        (if (and (fx<? p3 n) (not (char=? (string-ref s p3) #\,)))
                                            (call-with-values (lambda () (tzp-posix-parse-hms s p3 24))
                                              (lambda (dst-raw p4)
                                                (if dst-raw (parse-rules (- dst-raw) p4) 'unsupported)))
                                            (parse-rules (+ std-off 3600) p3)))))))))))))))))

(define (tzp-posix-doy spec year-days leap?)
  (let ((kind (vector-ref spec 0)))
    (cond
      ((eq? kind 'm)
       (let* ((m (vector-ref spec 1))
              (wk (vector-ref spec 2))
              (d (vector-ref spec 3))
              (mstart (vector-ref (if leap? tzp-cum-days-leap tzp-cum-days) m))
              (mlen   (vector-ref (if leap? tzp-mdays-leap tzp-mdays) m))
              ;; 1970-01-01 was Thursday (4)
              (first-wday (mod (+ year-days mstart 4) 7))
              (delta (mod (- d first-wday) 7))
              (dom (+ delta (* (- wk 1) 7)))
              (dom (if (>= dom mlen) (- dom 7) dom)))
         (+ mstart dom)))
      ((eq? kind 'J)
       (let ((j (vector-ref spec 1)))
         (if (and leap? (>= j 60)) j (- j 1))))
      (else
       (vector-ref spec 1)))))

(define (tzp-posix-trans-utc spec year-days leap? offset-sec)
  (+ (* (+ year-days (tzp-posix-doy spec year-days leap?)) 86400)
     (vector-ref spec 4)
     (- offset-sec)))

(define (tzp-posix-is-dst? rule epoch)
  (let* ((std-off (vector-ref rule 1))
         (dst-off (vector-ref rule 3))
         (s-spec  (vector-ref rule 5))
         (e-spec  (vector-ref rule 6))
         (year    (tzp-utc-year epoch))
         (y-days  (tzp-days-from-year year))
         (y-leap  (tzp-leap-year? year))
         (y-start (* y-days 86400))
         (y-end   (* (+ y-days (if y-leap 366 365)) 86400))
         (s (tzp-posix-trans-utc s-spec y-days y-leap std-off))
         (e (tzp-posix-trans-utc e-spec y-days y-leap dst-off)))
    (cond
      ((= s e) #f)
      ;; Fast path: well away from Jan 1 / Dec 31 (>9 days) and both transitions
      ;; sit inside `year` without spilling across a boundary.
      ((and (>= epoch (+ y-start 777600))
            (< epoch (- y-end 777600))
            (>= s y-start) (< s y-end)
            (>= e y-start) (< e y-end))
       (if (< s e)
           (and (>= epoch s) (< epoch e))
           (or (< epoch e) (>= epoch s))))
      ;; Boundary-safe path: evaluate transitions in year-1, year, year+1 and
      ;; pick the latest active transition <= epoch.
      (else
       (let* ((y0 (- year 1)) (d0 (tzp-days-from-year y0)) (l0 (tzp-leap-year? y0))
              (y2 (+ year 1)) (d2 (tzp-days-from-year y2)) (l2 (tzp-leap-year? y2))
              (s0 (tzp-posix-trans-utc s-spec d0 l0 std-off))
              (e0 (tzp-posix-trans-utc e-spec d0 l0 dst-off))
              (s2 (tzp-posix-trans-utc s-spec d2 l2 std-off))
              (e2 (tzp-posix-trans-utc e-spec d2 l2 dst-off))
              (best-t #f)
              (best-dst? #f))
         (define (consider! t dst?)
           (when (<= t epoch)
             (when (or (not best-t) (>= t best-t))
               (set! best-t t)
               (set! best-dst? dst?))))
         (if (< s e)
             (begin
               (consider! s0 #t)
               (when (< e0 s) (consider! e0 #f))
               (consider! s #t)
               (when (< e s2) (consider! e #f))
               (consider! s2 #t)
               (consider! e2 #f))
             (begin
               (consider! e0 #f)
               (when (< s0 e) (consider! s0 #t))
               (consider! e #f)
               (when (< s e2) (consider! s #t))
               (consider! e2 #f)
               (consider! s2 #t)))
         best-dst?)))))

;; The part of `epoch`'s year around it that has one offset, from FROM on, for the
;; dates tzp-posix-is-dst? takes its fast path on; #f for others.
(define (tzp-posix-stretch rule epoch from)
  (let* ((std-off (vector-ref rule 1)) (dst-off (vector-ref rule 3))
         (year (tzp-utc-year epoch)) (y-days (tzp-days-from-year year)) (y-leap (tzp-leap-year? year))
         (y-start (* y-days 86400)) (y-end (* (+ y-days (if y-leap 366 365)) 86400))
         (s (tzp-posix-trans-utc (vector-ref rule 5) y-days y-leap std-off))
         (e (tzp-posix-trans-utc (vector-ref rule 6) y-days y-leap dst-off))
         (lo (+ y-start 777600)) (hi (- y-end 777600))
         (a (min s e)) (b (max s e)))
    (and (< a b) (<= lo a) (< b hi) (<= lo epoch) (< epoch hi)
         (let* ((inside? (and (<= a epoch) (< epoch b)))
                (dst? (if (< s e) inside? (not inside?))))
           (vector (max from (cond (inside? a) ((< epoch a) lo) (else b)))
                   (- (cond (inside? b) ((< epoch a) a) (else hi)) 1)
                   (if dst? dst-off std-off))))))

;; The slots of a parsed zone (below) that have a value per transition.
(define tzp-entry-offs 1)
(define tzp-entry-abbrevs 2)
(define tzp-entry-saves 6)
(define (tzp-posix-eval rule epoch slot)  ; SLOT: an entry's, as tzp-tzif-query's
  (let ((dst? (and (not (eq? (vector-ref rule 0) 'fixed)) (tzp-posix-is-dst? rule epoch))))
    (cond ((fx=? slot tzp-entry-offs) (vector-ref rule (if dst? 3 1)))
          ((fx=? slot tzp-entry-abbrevs) (vector-ref rule (if dst? 4 2)))
          ((eq? (vector-ref rule 0) 'fixed) 0)
          ;; Dublin's daylight time is the winter, an hour behind its standard
          ;; time; the JDK has it the usual way round
          (else (let ((saved (- (vector-ref rule 3) (vector-ref rule 1))))
                  (if dst? (max 0 saved) (max 0 (- saved))))))))

;; How much of each stretch's offset is daylight time, from TZif's flag for it: what
;; the offset has over the standard time before it or, where that changed too and it
;; makes an hour, after it. A stretch flagged daylight that is behind its neighbours
;; (Dublin's and Prague's winters, Morocco's Ramadan) is standard time to the JDK, and
;; the neighbours are daylight time.
(define (tzp-daylight-saves trans offs dst? init-off init-dst?)
  (let* ((n (vector-length trans)) (saves (make-vector n 0)))
    (define (before i)                    ; the standard offset last kept | #f
      (cond ((fx<? i 0) (and (not init-dst?) init-off))
            ((vector-ref dst? i) (before (fx- i 1)))
            (else (vector-ref offs i))))
    (define (after i)
      (cond ((fx=? i n) #f)
            ((vector-ref dst? i) (after (fx+ i 1)))
            (else (vector-ref offs i))))
    (define (neighbour! i off)
      (when (and (fx>=? i 0) (fx<? (fx+ i 1) n) (not (vector-ref dst? i))
                 (> (vector-ref offs i) off))
        (vector-set! saves i (- (vector-ref offs i) off))))
    (do ((i 0 (fx+ i 1))) ((fx=? i n) saves)
      (when (vector-ref dst? i)
        (let* ((off (vector-ref offs i)) (b (before (fx- i 1))) (a (after (fx+ i 1))))
          (cond ((and a (= (- off a) 3600)) (vector-set! saves i 3600))
                ((and b (> off b)) (vector-set! saves i (- off b)))
                ((and a (> off a)) (vector-set! saves i (- off a)))
                ((or (and b (< off b)) (and a (< off a)))
                 (neighbour! (fx- i 1) off)
                 (neighbour! (fx+ i 1) off))))))))

;; Binary TZif parser. Returns
;;   #(trans t-offs t-abbrevs init-off init-abbrev posix-rule t-saves init-save)
;; or #f if the bytevector is not a supported, well-formed TZif file. A save is
;; how much of the offset is daylight time.
(define (tzp-tzif-magic? bv off)
  (and (fx=? (bytevector-u8-ref bv off) #x54)
       (fx=? (bytevector-u8-ref bv (fx+ off 1)) #x5A)
       (fx=? (bytevector-u8-ref bv (fx+ off 2)) #x69)
       (fx=? (bytevector-u8-ref bv (fx+ off 3)) #x66)))

(define (tzp-tzif-u32 bv off) (bytevector-u32-ref bv off (endianness big)))
(define (tzp-tzif-s32 bv off) (bytevector-s32-ref bv off (endianness big)))
(define (tzp-tzif-s64 bv off) (bytevector-s64-ref bv off (endianness big)))

(define (tzp-tzif-parse-block bv off wide? footer-rule)
  (let ((len (bytevector-length bv)))
    (and (<= (+ off 44) len)
         (tzp-tzif-magic? bv off)
         (let* ((isut    (tzp-tzif-u32 bv (+ off 20)))
                (isstd   (tzp-tzif-u32 bv (+ off 24)))
                (leap    (tzp-tzif-u32 bv (+ off 28)))
                (timecnt (tzp-tzif-u32 bv (+ off 32)))
                (typecnt (tzp-tzif-u32 bv (+ off 36)))
                (charcnt (tzp-tzif-u32 bv (+ off 40)))
                (tsize   (if wide? 8 4))
                (lsize   (if wide? 12 8))
                (trans-off (+ off 44))
                (idx-off   (+ trans-off (* timecnt tsize)))
                (tt-off    (+ idx-off timecnt))
                (char-off  (+ tt-off (* typecnt 6)))
                (leap-off  (+ char-off charcnt))
                (block-end (+ leap-off (* leap lsize) isstd isut)))
           ;; Leap-second files (right/*) fall back to libc.
           (and (= leap 0)
                (>= typecnt 1)
                (>= charcnt 1)
                (or (= isstd 0) (= isstd typecnt))
                (or (= isut 0) (= isut typecnt))
                (<= block-end len)
                (let ((type-offs   (make-vector typecnt 0))
                      (type-abbrevs (make-vector typecnt ""))
                      (type-dst? (make-vector typecnt #f))
                      (first-std-idx #f))
                  ;; Parse ttinfo table and NUL-terminated abbreviations.
                  (let tloop ((k 0))
                    (cond
                      ((fx=? k typecnt)
                       (let* ((init-idx (if (and (not wide?) first-std-idx) first-std-idx 0))
                              (init-off (vector-ref type-offs init-idx))
                              (init-ab  (vector-ref type-abbrevs init-idx))
                              (trans    (make-vector timecnt 0))
                              (t-offs   (make-vector timecnt 0))
                              (t-abs    (make-vector timecnt ""))
                              (t-dst?   (make-vector timecnt #f)))
                         (let xloop ((i 0))
                           (cond
                             ((fx=? i timecnt)
                              (vector trans t-offs t-abs init-off init-ab footer-rule
                                      (tzp-daylight-saves trans t-offs t-dst? init-off
                                                          (vector-ref type-dst? init-idx))
                                      0))
                             (else
                              (let ((t (if wide?
                                           (tzp-tzif-s64 bv (+ trans-off (* i 8)))
                                           (tzp-tzif-s32 bv (+ trans-off (* i 4)))))
                                    (ti (bytevector-u8-ref bv (+ idx-off i))))
                                (and (fx<? ti typecnt)
                                     (or (fx=? i 0) (< (vector-ref trans (fx- i 1)) t))
                                     (begin
                                       (vector-set! trans i t)
                                       (vector-set! t-offs i (vector-ref type-offs ti))
                                       (vector-set! t-abs i (vector-ref type-abbrevs ti))
                                       (vector-set! t-dst? i (vector-ref type-dst? ti))
                                       (xloop (fx+ i 1))))))))))
                      (else
                       (let* ((base (+ tt-off (* k 6)))
                              (utoff (tzp-tzif-s32 bv base))
                              (isdst (bytevector-u8-ref bv (+ base 4)))
                              (didx  (bytevector-u8-ref bv (+ base 5))))
                         (and (fx<? didx charcnt)
                              (let ((start (+ char-off didx))
                                    (limit (+ char-off charcnt)))
                                (let sloop ((j start))
                                  (cond
                                    ((fx>=? j limit) #f)
                                    ((fx=? (bytevector-u8-ref bv j) 0)
                                     (let* ((slen (fx- j start))
                                            (sbv (make-bytevector slen)))
                                       (bytevector-copy! bv start sbv 0 slen)
                                       (vector-set! type-offs k utoff)
                                       (vector-set! type-dst? k (not (fx=? isdst 0)))
                                       (vector-set! type-abbrevs k (utf8->string sbv))
                                       (when (and (not first-std-idx) (fx=? isdst 0))
                                         (set! first-std-idx k))
                                       (tloop (fx+ k 1))))
                                    (else (sloop (fx+ j 1)))))))))))))))))

(define (tzp-tzif-parse-bytes bv)
  (and (bytevector? bv)
       (let ((len (bytevector-length bv)))
         (and (>= len 44)
              (tzp-tzif-magic? bv 0)
              (let ((ver (bytevector-u8-ref bv 4)))
                (cond
                  ((fx=? ver 0)
                   (tzp-tzif-parse-block bv 0 #f #f))
                  ((or (fx=? ver 50) (fx=? ver 51) (fx=? ver 52)) ; '2', '3', '4'
                   (let* ((isut1    (tzp-tzif-u32 bv 20))
                          (isstd1   (tzp-tzif-u32 bv 24))
                          (leap1    (tzp-tzif-u32 bv 28))
                          (timecnt1 (tzp-tzif-u32 bv 32))
                          (typecnt1 (tzp-tzif-u32 bv 36))
                          (charcnt1 (tzp-tzif-u32 bv 40))
                          (off2 (+ 44 (* timecnt1 4) timecnt1 (* typecnt1 6)
                                   charcnt1 (* leap1 8) isstd1 isut1)))
                     (and (>= typecnt1 1)
                          (>= charcnt1 1)
                          (or (= isstd1 0) (= isstd1 typecnt1))
                          (or (= isut1 0) (= isut1 typecnt1))
                          (<= (+ off2 44) len)
                          (tzp-tzif-magic? bv off2)
                          (let* ((isut2    (tzp-tzif-u32 bv (+ off2 20)))
                                 (isstd2   (tzp-tzif-u32 bv (+ off2 24)))
                                 (leap2    (tzp-tzif-u32 bv (+ off2 28)))
                                 (timecnt2 (tzp-tzif-u32 bv (+ off2 32)))
                                 (typecnt2 (tzp-tzif-u32 bv (+ off2 36)))
                                 (charcnt2 (tzp-tzif-u32 bv (+ off2 40)))
                                 (v2-end (+ off2 44 (* timecnt2 8) timecnt2 (* typecnt2 6)
                                            charcnt2 (* leap2 12) isstd2 isut2)))
                            (and (= leap2 0)
                                 (<= (+ v2-end 2) len)
                                 (fx=? (bytevector-u8-ref bv v2-end) 10)
                                 (fx=? (bytevector-u8-ref bv (fx- len 1)) 10)
                                 (let* ((fstart (fx+ v2-end 1))
                                        (flen   (fx- (fx- len 1) fstart)))
                                   ;; Footer must not contain embedded NUL or newline.
                                   (let floop ((i fstart))
                                     (cond
                                       ((fx=? i (fx- len 1))
                                        (let ((fbv (make-bytevector flen)))
                                          (bytevector-copy! bv fstart fbv 0 flen)
                                          (let ((rule (tzp-parse-posix-tz (utf8->string fbv))))
                                            (tzp-tzif-parse-block bv off2 #t rule))))
                                       (else
                                        (let ((b (bytevector-u8-ref bv i)))
                                          (and (not (fx=? b 0))
                                               (not (fx=? b 10))
                                               (floop (fx+ i 1)))))))))))))
                  (else #f)))))))

;; call-with-port closes the port only on a normal return; these reads run
;; under a guard, so an error mid-read (EIO, a file swapped for a directory)
;; would leak the fd. dynamic-wind closes it on the guard's escape too.
(define (tzp-call-with-input-file path proc)
  (let ((p (open-file-input-port path)))
    (dynamic-wind
      jolt-finally-in
      (lambda () (proc p))
      (lambda () (close-port p)))))

(define (tzp-tzif-read-file path)
  (guard (e (#t #f))
    (and (file-regular? path)
         (tzp-call-with-input-file path
           (lambda (p)
             (let ((bv (get-bytevector-n p tzp-tzif-max-bytes)))
               (and (bytevector? bv)
                    (eof-object? (get-u8 p))
                    bv)))))))

(define (tzp-tzif-join-path dir zone)
  (let ((n (string-length dir)))
    (if (and (fx>? n 0) (char=? (string-ref dir (fx- n 1)) #\/))
        (string-append dir zone)
        (string-append dir "/" zone))))

;; Lock-free read cache: tzp-tzif-snap is an immutable Chez hashtable published
;; under release ordering on miss. Readers never acquire a mutex.
;;
;; Environment handling — what is fixed at startup vs. read live:
;; - Fixed at startup: TZDIR is read once when this file loads (tzp-tzif-dir)
;;   and kept fixed for the process, matching the JVM and keeping TZif cache
;;   hits free of locks, getenv(), and allocations. When TZDIR is set and
;;   non-empty at startup, TZif reads exclusively from tzp-tzif-dir; when unset
;;   or empty, it reads from tzp-tzif-default-dir and falls back to bionic's
;;   tzdata bundles. Mid-process TZDIR changes do not alter TZif lookups or
;;   clear tzp-tzif-snap.
;; - Live on TZif miss (bionic bundles): when startup TZDIR is unset/empty and
;;   tzp-tzif-default-dir lacks a zone, tzp-bionic-bundle-paths reads the live
;;   ANDROID_TZDATA_ROOT and ANDROID_ROOT on every uncached miss. Zones already
;;   cached in tzp-tzif-snap (hits and remembered misses) keep their cached
;;   state, while new uncached misses consult the current ANDROID_* roots.
;; - Live in libc fallback: lookups the TZif reader does not answer — zones
;;   absent from the startup TZif source, rejected names, POSIX TZ strings,
;;   leap-second/malformed/oversized files, or instants needing an unparseable
;;   POSIX footer — fall back to the libc probe in tzp-offset-raw (memoized per
;;   (zone, epoch) in tzp-offset-memo) and tzp-tz-abbrev. That path calls
;;   setenv("TZ", ...) + tzset() and follows libc's own live TZDIR handling
;;   (e.g. glibc honours mid-process TZDIR changes there).
(define tzp-tzif-mu (make-mutex))
(define tzp-tzif-backing (make-hashtable string-hash string=?))
(define tzp-tzif-snap (hashtable-copy tzp-tzif-backing #f))
(define tzp-tzif-miss-count 0)

;; A non-empty environment variable, or #f. Read under tzp-mutex so getenv never
;; races with setenv("TZ", ...) in the libc fallback path on another thread.
(define (tzp-tzif-env name)
  (let ((v (jolt-with-mutex tzp-mutex (getenv name))))
    (and (string? v) (fx>? (string-length v) 0) v)))

(define tzp-tzif-default-dir "/usr/share/zoneinfo")
(define tzp-tzif-dir (tzp-tzif-env "TZDIR"))

;; bionic (Android) has no file per zone. Every zone's TZif bytes sit in one
;; bundle, `tzdata`, behind an index (bionic libc/tzcode/bionic.cpp):
;;
;;   header, 24 bytes: "tzdataYYYYx\0" (12), then big-endian u32 index offset,
;;                     data offset, and a third offset nothing here needs
;;   index, 52 bytes an entry: NUL-padded zone name (40), then big-endian u32
;;                     offset from the data offset, length, and one unused
;;
;; What an entry points at is an ordinary TZif file, so the parser above takes
;; it as is. libc looks in the updatable tzdata module first and the copy on
;; the system image second, moving on when a bundle lacks the zone; this reads
;; them in the same order so it answers from the data libc would. The two roots
;; are the conventional Android variables with bionic's own paths as defaults.
(define (tzp-bionic-bundle-paths)
  (list (string-append (or (tzp-tzif-env "ANDROID_TZDATA_ROOT") "/apex/com.android.tzdata")
                       "/etc/tz/tzdata")
        (string-append (or (tzp-tzif-env "ANDROID_ROOT") "/system")
                       "/usr/share/zoneinfo/tzdata")))

(define (tzp-bionic-get-exactly p n)
  (let ((bv (get-bytevector-n p n)))
    (and (bytevector? bv) (fx=? (bytevector-length bv) n) bv)))

;; Does the index entry at `e` name `name`? The name field is NUL-padded and
;; `name` is shorter than it, so the byte after a match must be the padding.
(define (tzp-bionic-entry-named? idx e name)
  (let ((n (bytevector-length name)))
    (and (fx=? (bytevector-u8-ref idx (fx+ e n)) 0)
         (let loop ((i 0))
           (or (fx=? i n)
               (and (fx=? (bytevector-u8-ref idx (fx+ e i)) (bytevector-u8-ref name i))
                    (loop (fx+ i 1))))))))

;; One zone's TZif bytes out of the bundle at `path`, or #f: no such bundle, not
;; a bundle, or the zone is not in it.
(define (tzp-bionic-read-zone path zone)
  (guard (e (#t #f))
    (let ((name (string->utf8 zone)))
      (and (fx<? (bytevector-length name) 40)
           (file-regular? path)
           (tzp-call-with-input-file path
             (lambda (p)
               (let ((hdr (tzp-bionic-get-exactly p 24)))
                 (and hdr
                      (fx=? (bytevector-u8-ref hdr 0) #x74)   ; "tzdata"
                      (fx=? (bytevector-u8-ref hdr 1) #x7A)
                      (fx=? (bytevector-u8-ref hdr 2) #x64)
                      (fx=? (bytevector-u8-ref hdr 3) #x61)
                      (fx=? (bytevector-u8-ref hdr 4) #x74)
                      (fx=? (bytevector-u8-ref hdr 5) #x61)
                      (fx=? (bytevector-u8-ref hdr 11) 0)
                      (let* ((index-off (tzp-tzif-u32 hdr 12))
                             (data-off  (tzp-tzif-u32 hdr 16))
                             (index-len (- data-off index-off)))
                        (and (>= index-off 24)
                             (> index-len 0)
                             (<= index-len tzp-tzif-max-bytes)
                             (= (mod index-len 52) 0)
                             (begin (set-port-position! p index-off) #t)
                             (let ((idx (tzp-bionic-get-exactly p index-len)))
                               (and idx
                                    (let loop ((e 0))
                                      (and (fx<? e index-len)
                                           (if (tzp-bionic-entry-named? idx e name)
                                               (let ((off (tzp-tzif-u32 idx (fx+ e 40)))
                                                     (len (tzp-tzif-u32 idx (fx+ e 44))))
                                                 (and (> len 0)
                                                      (<= len tzp-tzif-max-bytes)
                                                      (begin (set-port-position! p (+ data-off off)) #t)
                                                      (tzp-bionic-get-exactly p len)))
                                               (loop (fx+ e 52)))))))))))))))))

(define (tzp-bionic-read-bundles zone)
  (let loop ((paths (tzp-bionic-bundle-paths)))
    (and (pair? paths)
         (or (tzp-bionic-read-zone (car paths) zone)
             (loop (cdr paths))))))

;; A zone's TZif bytes. TZDIR, when set at startup, is the only place looked:
;; it is how a caller says where zones live. Otherwise the usual directory of
;; one file per zone, and then bionic's bundles for a zone that directory does
;; not have.
(define (tzp-tzif-read-zone tzdir zone)
  (define (read-as zone)
    (if tzdir
        (tzp-tzif-read-file (tzp-tzif-join-path tzdir zone))
        (or (tzp-tzif-read-file (tzp-tzif-join-path tzp-tzif-default-dir zone))
            (tzp-bionic-read-bundles zone))))
  (or (read-as zone)
      (let ((target (tzp-link-target zone))) (and target (read-as target)))))

;; The ids java.util.TimeZone lists before its three-letter ones, in its order
;; (JDK 21.0.13.1, the same set as java.time.ZoneId's), and for an older name of a
;; zone, the name the tz database links it to (2026c). The links answer where the
;; host has no file for the old name: Debian and Ubuntu ship most of them in
;; tzdata-legacy, which a plain install leaves out. Kept as bytes, one per letter,
;; and taken apart on the first question.
(define-syntax tzp-ascii
  (lambda (x)
    (syntax-case x ()
      ((k s ...)
       (datum->syntax #'k (string->utf8 (apply string-append (syntax->datum #'(s ...)))))))))
(define tzp-zone-table
  (tzp-ascii
    "Africa/Abidjan Africa/Accra>Africa/Abidjan Africa/Addis_Ababa>Africa/Nairobi "
    "Africa/Algiers Africa/Asmara>Africa/Nairobi Africa/Asmera>Africa/Nairobi "
    "Africa/Bamako>Africa/Abidjan Africa/Bangui>Africa/Lagos Africa/Banjul>Africa/Abidjan "
    "Africa/Bissau Africa/Blantyre>Africa/Maputo Africa/Brazzaville>Africa/Lagos "
    "Africa/Bujumbura>Africa/Maputo Africa/Cairo Africa/Casablanca Africa/Ceuta "
    "Africa/Conakry>Africa/Abidjan Africa/Dakar>Africa/Abidjan "
    "Africa/Dar_es_Salaam>Africa/Nairobi Africa/Djibouti>Africa/Nairobi "
    "Africa/Douala>Africa/Lagos Africa/El_Aaiun Africa/Freetown>Africa/Abidjan "
    "Africa/Gaborone>Africa/Maputo Africa/Harare>Africa/Maputo Africa/Johannesburg "
    "Africa/Juba Africa/Kampala>Africa/Nairobi Africa/Khartoum "
    "Africa/Kigali>Africa/Maputo Africa/Kinshasa>Africa/Lagos Africa/Lagos "
    "Africa/Libreville>Africa/Lagos Africa/Lome>Africa/Abidjan Africa/Luanda>Africa/Lagos "
    "Africa/Lubumbashi>Africa/Maputo Africa/Lusaka>Africa/Maputo "
    "Africa/Malabo>Africa/Lagos Africa/Maputo Africa/Maseru>Africa/Johannesburg "
    "Africa/Mbabane>Africa/Johannesburg Africa/Mogadishu>Africa/Nairobi Africa/Monrovia "
    "Africa/Nairobi Africa/Ndjamena Africa/Niamey>Africa/Lagos "
    "Africa/Nouakchott>Africa/Abidjan Africa/Ouagadougou>Africa/Abidjan "
    "Africa/Porto-Novo>Africa/Lagos Africa/Sao_Tome Africa/Timbuktu>Africa/Abidjan "
    "Africa/Tripoli Africa/Tunis Africa/Windhoek America/Adak America/Anchorage "
    "America/Anguilla>America/Puerto_Rico America/Antigua>America/Puerto_Rico "
    "America/Araguaina America/Argentina/Buenos_Aires America/Argentina/Catamarca "
    "America/Argentina/ComodRivadavia>America/Argentina/Catamarca "
    "America/Argentina/Cordoba America/Argentina/Jujuy America/Argentina/La_Rioja "
    "America/Argentina/Mendoza America/Argentina/Rio_Gallegos America/Argentina/Salta "
    "America/Argentina/San_Juan America/Argentina/San_Luis America/Argentina/Tucuman "
    "America/Argentina/Ushuaia America/Aruba>America/Puerto_Rico America/Asuncion "
    "America/Atikokan>America/Panama America/Atka>America/Adak America/Bahia "
    "America/Bahia_Banderas America/Barbados America/Belem America/Belize "
    "America/Blanc-Sablon>America/Puerto_Rico America/Boa_Vista America/Bogota "
    "America/Boise America/Buenos_Aires>America/Argentina/Buenos_Aires "
    "America/Cambridge_Bay America/Campo_Grande America/Cancun America/Caracas "
    "America/Catamarca>America/Argentina/Catamarca America/Cayenne "
    "America/Cayman>America/Panama America/Chicago America/Chihuahua "
    "America/Ciudad_Juarez America/Coral_Harbour>America/Panama "
    "America/Cordoba>America/Argentina/Cordoba America/Costa_Rica America/Coyhaique "
    "America/Creston>America/Phoenix America/Cuiaba America/Curacao>America/Puerto_Rico "
    "America/Danmarkshavn America/Dawson America/Dawson_Creek America/Denver "
    "America/Detroit America/Dominica>America/Puerto_Rico America/Edmonton "
    "America/Eirunepe America/El_Salvador America/Ensenada>America/Tijuana "
    "America/Fort_Nelson America/Fort_Wayne>America/Indiana/Indianapolis "
    "America/Fortaleza America/Glace_Bay America/Godthab>America/Nuuk America/Goose_Bay "
    "America/Grand_Turk America/Grenada>America/Puerto_Rico "
    "America/Guadeloupe>America/Puerto_Rico America/Guatemala America/Guayaquil "
    "America/Guyana America/Halifax America/Havana America/Hermosillo "
    "America/Indiana/Indianapolis America/Indiana/Knox America/Indiana/Marengo "
    "America/Indiana/Petersburg America/Indiana/Tell_City America/Indiana/Vevay "
    "America/Indiana/Vincennes America/Indiana/Winamac "
    "America/Indianapolis>America/Indiana/Indianapolis America/Inuvik America/Iqaluit "
    "America/Jamaica America/Jujuy>America/Argentina/Jujuy America/Juneau "
    "America/Kentucky/Louisville America/Kentucky/Monticello "
    "America/Knox_IN>America/Indiana/Knox America/Kralendijk>America/Puerto_Rico "
    "America/La_Paz America/Lima America/Los_Angeles "
    "America/Louisville>America/Kentucky/Louisville "
    "America/Lower_Princes>America/Puerto_Rico America/Maceio America/Managua "
    "America/Manaus America/Marigot>America/Puerto_Rico America/Martinique "
    "America/Matamoros America/Mazatlan America/Mendoza>America/Argentina/Mendoza "
    "America/Menominee America/Merida America/Metlakatla America/Mexico_City "
    "America/Miquelon America/Moncton America/Monterrey America/Montevideo "
    "America/Montreal>America/Toronto America/Montserrat>America/Puerto_Rico "
    "America/Nassau>America/Toronto America/New_York America/Nipigon>America/Toronto "
    "America/Nome America/Noronha America/North_Dakota/Beulah America/North_Dakota/Center "
    "America/North_Dakota/New_Salem America/Nuuk America/Ojinaga America/Panama "
    "America/Pangnirtung>America/Iqaluit America/Paramaribo America/Phoenix "
    "America/Port-au-Prince America/Port_of_Spain>America/Puerto_Rico "
    "America/Porto_Acre>America/Rio_Branco America/Porto_Velho America/Puerto_Rico "
    "America/Punta_Arenas America/Rainy_River>America/Winnipeg America/Rankin_Inlet "
    "America/Recife America/Regina America/Resolute America/Rio_Branco "
    "America/Rosario>America/Argentina/Cordoba America/Santa_Isabel>America/Tijuana "
    "America/Santarem America/Santiago America/Santo_Domingo America/Sao_Paulo "
    "America/Scoresbysund America/Shiprock>America/Denver America/Sitka "
    "America/St_Barthelemy>America/Puerto_Rico America/St_Johns "
    "America/St_Kitts>America/Puerto_Rico America/St_Lucia>America/Puerto_Rico "
    "America/St_Thomas>America/Puerto_Rico America/St_Vincent>America/Puerto_Rico "
    "America/Swift_Current America/Tegucigalpa America/Thule "
    "America/Thunder_Bay>America/Toronto America/Tijuana America/Toronto "
    "America/Tortola>America/Puerto_Rico America/Vancouver "
    "America/Virgin>America/Puerto_Rico America/Whitehorse America/Winnipeg "
    "America/Yakutat America/Yellowknife>America/Edmonton Antarctica/Casey "
    "Antarctica/Davis Antarctica/DumontDUrville>Pacific/Port_Moresby Antarctica/Macquarie "
    "Antarctica/Mawson Antarctica/McMurdo>Pacific/Auckland Antarctica/Palmer "
    "Antarctica/Rothera Antarctica/South_Pole>Pacific/Auckland "
    "Antarctica/Syowa>Asia/Riyadh Antarctica/Troll Antarctica/Vostok "
    "Arctic/Longyearbyen>Europe/Berlin Asia/Aden>Asia/Riyadh Asia/Almaty Asia/Amman "
    "Asia/Anadyr Asia/Aqtau Asia/Aqtobe Asia/Ashgabat Asia/Ashkhabad>Asia/Ashgabat "
    "Asia/Atyrau Asia/Baghdad Asia/Bahrain>Asia/Qatar Asia/Baku Asia/Bangkok Asia/Barnaul "
    "Asia/Beirut Asia/Bishkek Asia/Brunei>Asia/Kuching Asia/Calcutta>Asia/Kolkata "
    "Asia/Chita Asia/Choibalsan>Asia/Ulaanbaatar Asia/Chongqing>Asia/Shanghai "
    "Asia/Chungking>Asia/Shanghai Asia/Colombo Asia/Dacca>Asia/Dhaka Asia/Damascus "
    "Asia/Dhaka Asia/Dili Asia/Dubai Asia/Dushanbe Asia/Famagusta Asia/Gaza "
    "Asia/Harbin>Asia/Shanghai Asia/Hebron Asia/Ho_Chi_Minh Asia/Hong_Kong Asia/Hovd "
    "Asia/Irkutsk Asia/Istanbul>Europe/Istanbul Asia/Jakarta Asia/Jayapura Asia/Jerusalem "
    "Asia/Kabul Asia/Kamchatka Asia/Karachi Asia/Kashgar>Asia/Urumqi Asia/Kathmandu "
    "Asia/Katmandu>Asia/Kathmandu Asia/Khandyga Asia/Kolkata Asia/Krasnoyarsk "
    "Asia/Kuala_Lumpur>Asia/Singapore Asia/Kuching Asia/Kuwait>Asia/Riyadh "
    "Asia/Macao>Asia/Macau Asia/Macau Asia/Magadan Asia/Makassar Asia/Manila "
    "Asia/Muscat>Asia/Dubai Asia/Nicosia Asia/Novokuznetsk Asia/Novosibirsk Asia/Omsk "
    "Asia/Oral Asia/Phnom_Penh>Asia/Bangkok Asia/Pontianak Asia/Pyongyang Asia/Qatar "
    "Asia/Qostanay Asia/Qyzylorda Asia/Rangoon>Asia/Yangon Asia/Riyadh "
    "Asia/Saigon>Asia/Ho_Chi_Minh Asia/Sakhalin Asia/Samarkand Asia/Seoul Asia/Shanghai "
    "Asia/Singapore Asia/Srednekolymsk Asia/Taipei Asia/Tashkent Asia/Tbilisi Asia/Tehran "
    "Asia/Tel_Aviv>Asia/Jerusalem Asia/Thimbu>Asia/Thimphu Asia/Thimphu Asia/Tokyo "
    "Asia/Tomsk Asia/Ujung_Pandang>Asia/Makassar Asia/Ulaanbaatar "
    "Asia/Ulan_Bator>Asia/Ulaanbaatar Asia/Urumqi Asia/Ust-Nera "
    "Asia/Vientiane>Asia/Bangkok Asia/Vladivostok Asia/Yakutsk Asia/Yangon "
    "Asia/Yekaterinburg Asia/Yerevan Atlantic/Azores Atlantic/Bermuda Atlantic/Canary "
    "Atlantic/Cape_Verde Atlantic/Faeroe>Atlantic/Faroe Atlantic/Faroe "
    "Atlantic/Jan_Mayen>Europe/Berlin Atlantic/Madeira Atlantic/Reykjavik>Africa/Abidjan "
    "Atlantic/South_Georgia Atlantic/St_Helena>Africa/Abidjan Atlantic/Stanley "
    "Australia/ACT>Australia/Sydney Australia/Adelaide Australia/Brisbane "
    "Australia/Broken_Hill Australia/Canberra>Australia/Sydney "
    "Australia/Currie>Australia/Hobart Australia/Darwin Australia/Eucla Australia/Hobart "
    "Australia/LHI>Australia/Lord_Howe Australia/Lindeman Australia/Lord_Howe "
    "Australia/Melbourne Australia/NSW>Australia/Sydney Australia/North>Australia/Darwin "
    "Australia/Perth Australia/Queensland>Australia/Brisbane "
    "Australia/South>Australia/Adelaide Australia/Sydney "
    "Australia/Tasmania>Australia/Hobart Australia/Victoria>Australia/Melbourne "
    "Australia/West>Australia/Perth Australia/Yancowinna>Australia/Broken_Hill "
    "Brazil/Acre>America/Rio_Branco Brazil/DeNoronha>America/Noronha "
    "Brazil/East>America/Sao_Paulo Brazil/West>America/Manaus CET>Europe/Brussels "
    "CST6CDT>America/Chicago Canada/Atlantic>America/Halifax "
    "Canada/Central>America/Winnipeg Canada/Eastern>America/Toronto "
    "Canada/Mountain>America/Edmonton Canada/Newfoundland>America/St_Johns "
    "Canada/Pacific>America/Vancouver Canada/Saskatchewan>America/Regina "
    "Canada/Yukon>America/Whitehorse Chile/Continental>America/Santiago "
    "Chile/EasterIsland>Pacific/Easter Cuba>America/Havana EET>Europe/Athens "
    "EST5EDT>America/New_York Egypt>Africa/Cairo Eire>Europe/Dublin Etc/GMT "
    "Etc/GMT+0>Etc/GMT Etc/GMT+1 Etc/GMT+10 Etc/GMT+11 Etc/GMT+12 Etc/GMT+2 Etc/GMT+3 "
    "Etc/GMT+4 Etc/GMT+5 Etc/GMT+6 Etc/GMT+7 Etc/GMT+8 Etc/GMT+9 Etc/GMT-0>Etc/GMT "
    "Etc/GMT-1 Etc/GMT-10 Etc/GMT-11 Etc/GMT-12 Etc/GMT-13 Etc/GMT-14 Etc/GMT-2 Etc/GMT-3 "
    "Etc/GMT-4 Etc/GMT-5 Etc/GMT-6 Etc/GMT-7 Etc/GMT-8 Etc/GMT-9 Etc/GMT0>Etc/GMT "
    "Etc/Greenwich>Etc/GMT Etc/UCT>Etc/UTC Etc/UTC Etc/Universal>Etc/UTC Etc/Zulu>Etc/UTC "
    "Europe/Amsterdam>Europe/Brussels Europe/Andorra Europe/Astrakhan Europe/Athens "
    "Europe/Belfast>Europe/London Europe/Belgrade Europe/Berlin "
    "Europe/Bratislava>Europe/Prague Europe/Brussels Europe/Bucharest Europe/Budapest "
    "Europe/Busingen>Europe/Zurich Europe/Chisinau Europe/Copenhagen>Europe/Berlin "
    "Europe/Dublin Europe/Gibraltar Europe/Guernsey>Europe/London Europe/Helsinki "
    "Europe/Isle_of_Man>Europe/London Europe/Istanbul Europe/Jersey>Europe/London "
    "Europe/Kaliningrad Europe/Kiev>Europe/Kyiv Europe/Kirov Europe/Kyiv Europe/Lisbon "
    "Europe/Ljubljana>Europe/Belgrade Europe/London Europe/Luxembourg>Europe/Brussels "
    "Europe/Madrid Europe/Malta Europe/Mariehamn>Europe/Helsinki Europe/Minsk "
    "Europe/Monaco>Europe/Paris Europe/Moscow Europe/Nicosia>Asia/Nicosia "
    "Europe/Oslo>Europe/Berlin Europe/Paris Europe/Podgorica>Europe/Belgrade "
    "Europe/Prague Europe/Riga Europe/Rome Europe/Samara Europe/San_Marino>Europe/Rome "
    "Europe/Sarajevo>Europe/Belgrade Europe/Saratov Europe/Simferopol "
    "Europe/Skopje>Europe/Belgrade Europe/Sofia Europe/Stockholm>Europe/Berlin "
    "Europe/Tallinn Europe/Tirane Europe/Tiraspol>Europe/Chisinau Europe/Ulyanovsk "
    "Europe/Uzhgorod>Europe/Kyiv Europe/Vaduz>Europe/Zurich Europe/Vatican>Europe/Rome "
    "Europe/Vienna Europe/Vilnius Europe/Volgograd Europe/Warsaw "
    "Europe/Zagreb>Europe/Belgrade Europe/Zaporozhye>Europe/Kyiv Europe/Zurich "
    "GB>Europe/London GB-Eire>Europe/London GMT>Etc/GMT GMT0>Etc/GMT Greenwich>Etc/GMT "
    "Hongkong>Asia/Hong_Kong Iceland>Africa/Abidjan Indian/Antananarivo>Africa/Nairobi "
    "Indian/Chagos Indian/Christmas>Asia/Bangkok Indian/Cocos>Asia/Yangon "
    "Indian/Comoro>Africa/Nairobi Indian/Kerguelen>Indian/Maldives Indian/Mahe>Asia/Dubai "
    "Indian/Maldives Indian/Mauritius Indian/Mayotte>Africa/Nairobi "
    "Indian/Reunion>Asia/Dubai Iran>Asia/Tehran Israel>Asia/Jerusalem "
    "Jamaica>America/Jamaica Japan>Asia/Tokyo Kwajalein>Pacific/Kwajalein "
    "Libya>Africa/Tripoli MET>Europe/Brussels MST7MDT>America/Denver "
    "Mexico/BajaNorte>America/Tijuana Mexico/BajaSur>America/Mazatlan "
    "Mexico/General>America/Mexico_City NZ>Pacific/Auckland NZ-CHAT>Pacific/Chatham "
    "Navajo>America/Denver PRC>Asia/Shanghai PST8PDT>America/Los_Angeles Pacific/Apia "
    "Pacific/Auckland Pacific/Bougainville Pacific/Chatham "
    "Pacific/Chuuk>Pacific/Port_Moresby Pacific/Easter Pacific/Efate "
    "Pacific/Enderbury>Pacific/Kanton Pacific/Fakaofo Pacific/Fiji "
    "Pacific/Funafuti>Pacific/Tarawa Pacific/Galapagos Pacific/Gambier "
    "Pacific/Guadalcanal Pacific/Guam Pacific/Honolulu Pacific/Johnston>Pacific/Honolulu "
    "Pacific/Kanton Pacific/Kiritimati Pacific/Kosrae Pacific/Kwajalein "
    "Pacific/Majuro>Pacific/Tarawa Pacific/Marquesas Pacific/Midway>Pacific/Pago_Pago "
    "Pacific/Nauru Pacific/Niue Pacific/Norfolk Pacific/Noumea Pacific/Pago_Pago "
    "Pacific/Palau Pacific/Pitcairn Pacific/Pohnpei>Pacific/Guadalcanal "
    "Pacific/Ponape>Pacific/Guadalcanal Pacific/Port_Moresby Pacific/Rarotonga "
    "Pacific/Saipan>Pacific/Guam Pacific/Samoa>Pacific/Pago_Pago Pacific/Tahiti "
    "Pacific/Tarawa Pacific/Tongatapu Pacific/Truk>Pacific/Port_Moresby "
    "Pacific/Wake>Pacific/Tarawa Pacific/Wallis>Pacific/Tarawa "
    "Pacific/Yap>Pacific/Port_Moresby Poland>Europe/Warsaw Portugal>Europe/Lisbon "
    "ROK>Asia/Seoul Singapore>Asia/Singapore SystemV/AST4 SystemV/AST4ADT SystemV/CST6 "
    "SystemV/CST6CDT SystemV/EST5 SystemV/EST5EDT SystemV/HST10 SystemV/MST7 "
    "SystemV/MST7MDT SystemV/PST8 SystemV/PST8PDT SystemV/YST9 SystemV/YST9YDT "
    "Turkey>Europe/Istanbul UCT>Etc/UTC US/Alaska>America/Anchorage "
    "US/Aleutian>America/Adak US/Arizona>America/Phoenix US/Central>America/Chicago "
    "US/East-Indiana>America/Indiana/Indianapolis US/Eastern>America/New_York "
    "US/Hawaii>Pacific/Honolulu US/Indiana-Starke>America/Indiana/Knox "
    "US/Michigan>America/Detroit US/Mountain>America/Denver "
    "US/Pacific>America/Los_Angeles US/Samoa>Pacific/Pago_Pago UTC>Etc/UTC "
    "Universal>Etc/UTC W-SU>Europe/Moscow WET>Europe/Lisbon Zulu>Etc/UTC "))
;; (ids . links): the ids in order, and a table of id -> its link's target or #t
(define tzp-zone-index #f)
(define (tzp-zones)
  (or tzp-zone-index
      (let ((s (utf8->string tzp-zone-table)) (targets (make-hashtable string-hash string=?)))
        (let loop ((i 0) (start 0) (link #f) (ids '()))
          (cond
            ((fx=? i (string-length s))
             (let ((index (cons (reverse ids) targets)))
               (when jolt-mt? (memory-order-release))
               (set! tzp-zone-index index)
               index))
            ((char=? (string-ref s i) #\>) (loop (fx+ i 1) start i ids))
            ((char=? (string-ref s i) #\space)
             (let ((id (substring s start (or link i))))
               (hashtable-set! targets id (if link (substring s (fx+ link 1) i) #t))
               (loop (fx+ i 1) (fx+ i 1) #f (cons id ids))))
            (else (loop (fx+ i 1) start link ids)))))))
(define (tzp-zone-ids) (car (tzp-zones)))
(define (tzp-listed-zone? id) (and (hashtable-ref (cdr (tzp-zones)) id #f) #t))
(define (tzp-link-target zone)
  (and (string? zone)
       (let ((t (hashtable-ref (cdr (tzp-zones)) zone #f))) (and (string? t) t))))

;; The zones whose rules are the JDK's and not the tz database's. EST, MST and HST
;; are one offset for all time, where the database has made them links to places.
(define (tzp-jdk-entry zone)
  (cond ((assoc zone '(("EST" . "EST5") ("MST" . "MST7") ("HST" . "HST10")))
         => (lambda (z) (tzp-fixed-entry (tzp-parse-posix-tz (cdr z)))))
        (else (tzp-systemv-entry zone))))
(define (tzp-fixed-entry rule)
  (vector '#() '#() '#() (vector-ref rule 1) (vector-ref rule 2) rule '#() 0))
;; No host has a file for a SystemV zone: System V's rules, from 1900 on, for the
;; hours and letters in the name (SystemV/EST5EDT). Daylight time ran from the last
;; Sunday of April to the last of October but for the two years the US moved it.
(define (tzp-systemv-entry zone)
  (and (fx>? (string-length zone) 8) (string=? (substring zone 0 8) "SystemV/") (tzp-listed-zone? zone)
       (let* ((tz (substring zone 8 (string-length zone)))
              (daylight? (char-alphabetic? (string-ref tz (fx- (string-length tz) 1))))
              (rule (lambda (dates) (tzp-parse-posix-tz (if daylight? (string-append tz "," dates) tz))))
              (usual (rule "M4.5.0,M10.5.0"))
              (off (vector-ref usual 1)) (ab (vector-ref usual 2)))
         (if (not daylight?)
             (tzp-fixed-entry usual)
             (let loop ((y 1975) (trans '()) (offs '()) (abs '()) (saves '()))
               (if (fx<? y 1900)
                   (vector (list->vector trans) (list->vector offs) (list->vector abs) off ab usual
                           (list->vector saves) 0)
                   (let ((r (case y ((1974) (rule "M1.1.0,M11.5.0")) ((1975) (rule "M2.5.0,M10.5.0")) (else usual)))
                         (days (tzp-days-from-year y)) (leap? (tzp-leap-year? y))
                         (dst (vector-ref usual 3)))
                     (loop (fx- y 1)
                           (cons* (tzp-posix-trans-utc (vector-ref r 5) days leap? off)
                                  (tzp-posix-trans-utc (vector-ref r 6) days leap? dst) trans)
                           (cons* dst off offs)
                           (cons* (vector-ref usual 4) ab abs)
                           (cons* (- dst off) 0 saves)))))))))

(define (tzp-tzif-lookup-entry zone)
  (and (string? zone)
       (let ((snap tzp-tzif-snap))
         (when jolt-mt? (memory-order-acquire))
         (let ((hit (hashtable-ref snap zone #f)))
           (cond
             ((vector? hit) hit)
             ((eq? hit 'miss) #f)
             ((not (tzp-tzif-valid-zone? zone)) #f)
             (else
              (let ((parsed (or (tzp-jdk-entry zone)
                                (let ((bv (tzp-tzif-read-zone tzp-tzif-dir zone)))
                                  (and bv (guard (e (#t #f)) (tzp-tzif-parse-bytes bv)))))))
                (jolt-with-mutex tzp-tzif-mu
                  (let ((again (hashtable-ref tzp-tzif-backing zone #f)))
                    (cond
                      ((vector? again) again)
                      ((eq? again 'miss) #f)
                      (parsed
                       (when (fx>=? (hashtable-size tzp-tzif-backing) tzp-tzif-cache-cap)
                         (hashtable-clear! tzp-tzif-backing)
                         (set! tzp-tzif-miss-count 0))
                       (hashtable-set! tzp-tzif-backing zone parsed)
                       (let ((next (hashtable-copy tzp-tzif-backing #f)))
                         (when jolt-mt? (memory-order-release))
                         (set! tzp-tzif-snap next))
                       parsed)
                      (else
                       ;; full: drop the remembered misses, not the parsed
                       ;; zones. Refusing to remember more made every new
                       ;; miss past the cap stat up to three paths on each
                       ;; query, ahead of the libc memo.
                       (when (fx>=? tzp-tzif-miss-count tzp-tzif-miss-cap)
                         (vector-for-each
                           (lambda (k)
                             (when (eq? (hashtable-ref tzp-tzif-backing k #f) 'miss)
                               (hashtable-delete! tzp-tzif-backing k)))
                           (hashtable-keys tzp-tzif-backing))
                         (set! tzp-tzif-miss-count 0))
                       (set! tzp-tzif-miss-count (fx+ tzp-tzif-miss-count 1))
                       (hashtable-set! tzp-tzif-backing zone 'miss)
                       (let ((next (hashtable-copy tzp-tzif-backing #f)))
                         (when jolt-mt? (memory-order-release))
                         (set! tzp-tzif-snap next))
                       #f)))))))))))

;; What a parsed TZif entry has in SLOT (tzp-entry-offs, -abbrevs or -saves) at
;; exact integer `epoch`, or #f where only the unparseable footer would say.
(define (tzp-tzif-query entry epoch slot)
  (let* ((trans (vector-ref entry 0))
         (n     (vector-length trans))
         (rule  (vector-ref entry 5)))
    (define (initial)
      (vector-ref entry (cond ((fx=? slot tzp-entry-offs) 3) ((fx=? slot tzp-entry-abbrevs) 4) (else 7))))
    (cond
      ((and (fx>? n 0) (< epoch (vector-ref trans 0))) (initial))
      ((or (fx=? n 0) (>= epoch (vector-ref trans (fx- n 1))))
       (cond
         ((vector? rule) (tzp-posix-eval rule epoch slot))
         ((eq? rule 'unsupported) #f)
         ((fx=? n 0) (initial))
         (else (vector-ref (vector-ref entry slot) (fx- n 1)))))
      (else
       ;; Binary search: invariant trans[lo] <= epoch < trans[hi], lo < hi.
       (let loop ((lo 0) (hi (fx- n 1)))
         (if (fx=? (fx+ lo 1) hi)
             (vector-ref (vector-ref entry slot) lo)
             (let ((mid (fxarithmetic-shift-right (fx+ lo hi) 1)))
               (if (< epoch (vector-ref trans mid))
                   (loop lo mid)
                   (loop mid hi)))))))))

(define (tzp-tzif-offset zone epoch)
  (and (integer? epoch) (exact? epoch)
       (let ((entry (tzp-tzif-lookup-entry zone)))
         (and entry (tzp-tzif-query entry epoch tzp-entry-offs)))))

(define (tzp-tzif-abbrev zone epoch)
  (and (integer? epoch) (exact? epoch)
       (let ((entry (tzp-tzif-lookup-entry zone)))
         (and entry
              (let ((a (tzp-tzif-query entry epoch tzp-entry-abbrevs)))
                (and (string? a) (fx>? (string-length a) 0) a))))))

;; The seconds of daylight time in the zone's offset at `epoch`, or #f with no TZif
;; data for it.
(define (tzp-tz-save zone epoch)
  (let ((entry (tzp-tzif-lookup-entry zone)))
    (and entry (tzp-tzif-query entry epoch tzp-entry-saves))))

;; Memo over the libc fallback probe (used only when no TZif file is available,
;; e.g. custom POSIX TZ strings or systems without /usr/share/zoneinfo).
;; Bounded and cleared wholesale on overflow; inside tzp-mutex because Chez
;; hashtables are not thread-safe and the probe needs tzp-mutex anyway.
(define tzp-offset-memo-cap 1024)
(define tzp-offset-memo (make-hashtable equal-hash equal?))

(define (tzp-offset-raw zone epoch)
  ;; `or` is safe: a real offset of 0 (UTC) is not #f in Scheme.
  (or (tzp-tzif-offset zone epoch)
      (and tzp-tz-symbols?
           (jolt-with-mutex tzp-mutex
             (let* ((key (cons zone epoch))
                    (hit (hashtable-ref tzp-offset-memo key #f)))
               (or hit
                   (let ((off (tzp-offset-probe zone epoch)))
                     (when off
                       (when (> (hashtable-size tzp-offset-memo) tzp-offset-memo-cap)
                         (hashtable-clear! tzp-offset-memo))
                       (hashtable-set! tzp-offset-memo key off))
                     off)))))))

;; Capability probe: trust the backend only if it returns known-correct offsets
;; for known zones/instants. Rejects Windows without TZDIR (garbage tm_gmtoff)
;; and missing tzdata.
(define tzp-tz-usable?
  (guard (e (#t #f))
    (let ((jan 1768478400))  ; 2026-01-15T12:00:00Z
      (and (eqv? (tzp-offset-raw "America/New_York" jan) -18000)
           (eqv? (tzp-offset-raw "Australia/Sydney" jan) 39600)
           (eqv? (tzp-offset-raw "UTC" jan) 0)))))

(define (tzp-tz-offset zone epoch)
  (and tzp-tz-usable? (tzp-offset-raw zone epoch)))

;; #(from to offset), both ends included: the stretch around `epoch` between two steps
;; of the zone's TZif data. #f with no data, and near a new year under a footer rule.
(define tzp-always-from (- (expt 2 58)))
(define tzp-always-to (expt 2 58))
(define (tzp-tz-stretch zone epoch)
  (let ((entry (and tzp-tz-usable? (fixnum? epoch) (< tzp-always-from epoch tzp-always-to)
                    (tzp-tzif-lookup-entry zone))))
    (and entry
         (let* ((trans (vector-ref entry 0)) (offs (vector-ref entry tzp-entry-offs))
                (n (vector-length trans)) (rule (vector-ref entry 5)))
           (cond
             ((and (fx>? n 0) (< epoch (vector-ref trans 0)))
              (vector tzp-always-from (- (vector-ref trans 0) 1) (vector-ref entry 3)))
             ((or (fx=? n 0) (>= epoch (vector-ref trans (fx- n 1))))
              (let ((from (if (fx=? n 0) tzp-always-from (vector-ref trans (fx- n 1)))))
                (cond
                  ((not (vector? rule)) #f)
                  ((eq? (vector-ref rule 0) 'fixed) (vector from tzp-always-to (vector-ref rule 1)))
                  (else (tzp-posix-stretch rule epoch from)))))
             (else
              (let loop ((lo 0) (hi (fx- n 1)))
                (if (fx=? (fx+ lo 1) hi)
                    (vector (vector-ref trans lo) (- (vector-ref trans hi) 1) (vector-ref offs lo))
                    (let ((mid (fxarithmetic-shift-right (fx+ lo hi) 1)))
                      (if (< epoch (vector-ref trans mid)) (loop lo mid) (loop mid hi)))))))))))

;; The zone's abbreviation at an instant ("EST", "BST", "JST"): direct TZif
;; lookup when available, falling back to strftime %Z under tzp-in-zone.
(define (tzp-abbrev-probe zone epoch)   ; caller holds tzp-mutex
  (tzp-in-zone zone
    (lambda ()
      (let ((tp (sa-foreign-alloc 8)) (buf (make-bytevector 32 0)))
        (sa-foreign-set! 'long tp 0 epoch)
        (let ((tm (tzp-localtime tp)))
          (sa-foreign-free tp)
          (and tm (not (eq? tm 0)) tzp-strftime
               (let ((n (tzp-strftime buf 32 "%Z" tm)))
                 (and (> n 0)
                      (let ((bv (make-bytevector n)))
                        (do ((i 0 (+ i 1))) ((= i n) (utf8->string bv))
                          (bytevector-u8-set! bv i (bytevector-u8-ref buf i))))))))))))
(define (tzp-tz-abbrev zone epoch)
  (and tzp-tz-usable?
       (or (tzp-tzif-abbrev zone epoch)
           (and tzp-tz-symbols?
                (jolt-with-mutex tzp-mutex (tzp-abbrev-probe zone epoch))))))

;; locale-id -> libc locale string.
(define tzp-locale-table
  '(("de" . "de_DE.UTF-8") ("fr" . "fr_FR.UTF-8") ("it" . "it_IT.UTF-8")
    ("ja" . "ja_JP.UTF-8") ("es" . "es_ES.UTF-8") ("ko" . "ko_KR.UTF-8")
    ("zh" . "zh_CN.UTF-8") ("pt" . "pt_BR.UTF-8") ("ru" . "ru_RU.UTF-8")
    ("en" . "en_US.UTF-8") ("und" . "en_US.UTF-8")))
(define (tzp-locale->libc loc)
  (cond ((not (string? loc)) "C")
        ((let ((e (assoc loc tzp-locale-table))) (and e (cdr e))) => values)
        ((>= (string-length loc) 2)
         (let ((prefix (ascii-string-down (substring loc 0 2))))
           (or (let ((e (assoc prefix tzp-locale-table))) (and e (cdr e))) "C")))
        (else "C")))

;; strftime-based locale name (libc only; nil when unavailable so the library uses
;; its own English fallback). fmt is a strftime spec: "%B"/"%b"/"%A"/"%a".
;;
;; The requested locale has to be REQUESTED, not assumed: setlocale answers NULL
;; for one the OS does not have installed, which is the common case (most images
;; carry only C and en_US). Read as void* that NULL was the address 0 and so
;; truthy, and strftime then ran under whatever locale happened to be in effect
;; and its answer was returned as if it were the requested one's — English on a
;; stock box, or genuinely the wrong language wherever some other locale was
;; current. nil is what the caller wants: jolt.time.fmt's `or` falls through to
;; its own bundled tables, which are right everywhere.
;;
;; LC_TIME is restored to the name that was in effect, not to "C". Restoring to a
;; constant is its own clobber — it just happens to be a tidy-looking one — and
;; this ran on any locale-aware format call, so the previous value did not survive
;; the first one.
(define (tzp-locale-name locale tm-mon tm-wday fmt)
  (and tzp-locale-available?
       (let ((libc-loc (tzp-locale->libc locale))
             (buf (make-bytevector 128))
             (tm (sa-foreign-alloc 56)))
         ;; tm is freed on the way out however the body leaves, throw included.
         (dynamic-wind
           jolt-finally-in
           (lambda ()
             (sa-foreign-set! 'integer-32 tm 0 0) (sa-foreign-set! 'integer-32 tm 4 0)
             (sa-foreign-set! 'integer-32 tm 8 0) (sa-foreign-set! 'integer-32 tm 12 1)
             (sa-foreign-set! 'integer-32 tm 16 tm-mon) (sa-foreign-set! 'integer-32 tm 20 70)
             (sa-foreign-set! 'integer-32 tm 24 tm-wday) (sa-foreign-set! 'integer-32 tm 28 0)
             (sa-foreign-set! 'integer-32 tm 32 -1)
             (let ((result (jolt-with-mutex tzp-mutex
                             (let ((saved (tzp-setlocale tzp-LC_TIME #f)))
                               (dynamic-wind
                                 (lambda () #f)
                                 (lambda ()
                                   (and (tzp-locale-honored? libc-loc)
                                        (let ((n (tzp-strftime buf 128 fmt tm)))
                                          (and (> n 0) n))))
                                 (lambda () (tzp-locale-restore! saved)))))))
               (and result
                    (let ((bv (make-bytevector result)))
                      (bytevector-copy! buf 0 bv 0 result)
                      (utf8->string bv)))))
           (lambda () (sa-foreign-free tm))))))

;; Clojure-facing seam. tz-offset returns nil (jolt-nil) when libc is unusable.
(define (tzp->jolt x) (if x x jolt-nil))
(def-var! "jolt.host" "tz-offset-seconds"
  (lambda (zone epoch) (tzp->jolt (tzp-tz-offset (jolt-str-render-one zone) epoch))))
;; The parsed-TZif answer alone, nil when the zone has no usable TZif data.
;; Tests read it: glibc honours TZDIR and evaluates footers itself, so the
;; tz-offset-seconds rows pass through the libc fallback as well and cannot
;; tell whether the parser answered.
(def-var! "jolt.host" "tz-tzif-offset-seconds"
  (lambda (zone epoch) (tzp->jolt (tzp-tzif-offset (jolt-str-render-one zone) epoch))))
(def-var! "jolt.host" "locale-name"
  (lambda (locale tm-mon tm-wday fmt)
    (tzp->jolt (tzp-locale-name (jolt-str-render-one locale) tm-mon tm-wday (jolt-str-render-one fmt)))))
(def-var! "jolt.host" "tz-backend" (guard (e (#t ':fallback)) (if tzp-tz-usable? ':libc ':fallback)))
