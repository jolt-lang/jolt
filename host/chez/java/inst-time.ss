;; #inst values + the java.util / java.text date layer.
;;
;; A #inst literal lowers (analyzer :inst node -> emit) to (jolt-inst-from-string
;; "…"); this file parses the RFC3339 string to epoch-ms and models the value as a
;; `jinst` record (one flonum field, ms). Equality / map-key hashing are by the
;; INSTANT (offset-normalized). jolt-get answers :jolt/type and :ms off a jinst
;; (the taxonomy keys); inst?/inst-ms themselves are the seed's Inst protocol,
;; extended to java.util.Date, the class a jinst reports.
;;
;; This file owns the always-available java.util / java.text layer: java.util.Date,
;; java.sql.Date / Timestamp, Calendar and TimeZone; java.text.SimpleDateFormat is
;; java/simple-date-format.ss, loaded after it. The java.time.* API is the jolt-lang/time base — portable Clojure
;; under stdlib/jolt/time/, autoloaded on first use (host-static.ss, RFC 0008) — so
;; it is NOT registered here; the one bridge is .toInstant, which routes a Date /
;; #inst / FileTime to the base Instant through set-instant-ctor! + mk-instant.
;; Loads LAST in rt.ss, after host-static.ss and io.ss.

;; --- civil <-> days since the Unix epoch (Howard Hinnant's algorithms) -------
;; No portable UTC mktime on Chez, so compute epoch days directly from y/m/d.
(define (days-from-civil y m d)
  (let* ((y2 (if (<= m 2) (- y 1) y))
         (era (quotient (if (>= y2 0) y2 (- y2 399)) 400))
         (yoe (- y2 (* era 400)))
         (doy (+ (quotient (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (- d 1)))
         (doe (+ (* yoe 365) (quotient yoe 4) (- (quotient yoe 100)) doy)))
    (+ (* era 146097) doe -719468)))

(define (civil-from-days z)            ; -> (values year month day)
  (let* ((z2 (+ z 719468))
         (era (quotient (if (>= z2 0) z2 (- z2 146096)) 146097))
         (doe (- z2 (* era 146097)))
         (yoe (quotient (+ doe (- (quotient doe 1460)) (quotient doe 36524) (- (quotient doe 146096))) 365))
         (y (+ yoe (* era 400)))
         (doy (- doe (+ (* 365 yoe) (quotient yoe 4) (- (quotient yoe 100)))))
         (mp (quotient (+ (* 5 doy) 2) 153))
         (d (+ (- doy (quotient (+ (* 153 mp) 2) 5)) 1))
         (m (+ mp (if (< mp 10) 3 -9))))
    (values (if (<= m 2) (+ y 1) y) m d)))

;; The day D of the month MO0 months after January of year Y, whichever year that is in.
(define (days-in-month y mo0) (- (days-from-month y (+ mo0 1) 1) (days-from-month y mo0 1)))
(define (days-in-year y) (- (days-from-civil (+ y 1) 1 1) (days-from-civil y 1 1)))
(define (days-from-month y mo0 d)
  (if (<= 0 mo0 11)
      (days-from-civil y (+ mo0 1) d)
      (days-from-civil (+ y (inst-floor-div mo0 12)) (+ 1 (inst-floor-mod mo0 12)) d)))

;; --- RFC3339 parse: yyyy[-MM[-dd[Thh[:mm[:ss[.fff]]]]]][Z|±hh:mm] -> ms -------
(define-record-type jinst (fields ms) (nongenerative chez-jinst-v1))
;; java.sql.Timestamp: a jinst child, so it is a Date everywhere a Date is
;; asked for (inst?, inst-ms, =, compare, the method surface, #inst printing)
;; and answers its own class, instance? and toString. Millisecond resolution
;; like the rest of the date layer.
(define-record-type jts (parent jinst) (nongenerative chez-jts-v1))

(define (digit? c) (and (char>=? c #\0) (char<=? c #\9)))
(define (digits-at s i n)               ; n digits from i -> integer, or #f
  (and (<= (+ i n) (string-length s))
       (let loop ((j i) (acc 0))
         (if (= j (+ i n))
             acc
             (and (digit? (string-ref s j))
                  (loop (+ j 1) (+ (* acc 10) (- (char->integer (string-ref s j)) 48))))))))

;; This host has #inst values, so a macro's #inst argument is one
;; (host-contract.ss hc-literal-form->value). Gambit answers #f.
(define jolt-host-inst? #t)
(define (inst-at y mo d hh mm ss ms off-s)
  (make-jinst (+ (* 1000 (- (+ (* 86400 (days-from-civil y mo d)) (* 3600 hh) (* 60 mm) ss) off-s)) ms)))
;; A constant of the program's: its year is any that a Date has.
(define (jolt-inst-from-string s) (rdr-inst-fields s #t inst-at))
;; #inst, and the entry of default-data-readers: clojure.instant/read-instant-date.
(define (jolt-read-inst s)
  (if (string? s)
      (rdr-inst-fields s #f inst-at)
      (jolt-cast-throw s "java.lang.CharSequence"
                       (jolt-null-invoke "java.lang.CharSequence.length()" "this.text"))))

;; --- canonical print form: yyyy-MM-ddThh:mm:ss.fff-00:00 (UTC) ---------------
(define (pad2 n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))
(define (pad4 n) (if (< n 0)
    (string-append "-" (pad4 (- n)))
    (let ((s (number->string n))) (string-append (make-string (max 0 (- 4 (string-length s))) #\0) s))))
(define (pad3 n) (let ((s (number->string n))) (string-append (make-string (max 0 (- 3 (string-length s))) #\0) s)))
(define (inst-floor-div a b)
  (if (and (fixnum? a) (fixnum? b) (fx>=? a 0) (fx>? b 0))
      (fxquotient a b)
      (inst-floor-div-signed a b)))
(define (inst-floor-div-signed a b) (let ((q (quotient a b)) (r (remainder a b))) (if (and (not (= r 0)) (< (* a b) 0)) (- q 1) q)))
(define (inst-floor-mod a b)
  (if (and (fixnum? a) (fixnum? b) (fx>=? a 0) (fx>? b 0))
      (fxremainder a b)
      (inst-floor-mod-signed a b)))
(define (inst-floor-mod-signed a b) (- a (* (inst-floor-div a b) b)))

(define (inst-fields ms)                ; -> list (y mo d hh mm ss frac dow)
  (let* ((ms (if (fixnum? ms) ms (exact (truncate ms))))
         (total-s (inst-floor-div ms 1000))
         (frac (- ms (* total-s 1000)))
         (days (inst-floor-div total-s 86400))
         (sod (inst-floor-mod total-s 86400))
         (hh (quotient sod 3600)) (mm (quotient (remainder sod 3600) 60)) (ss (remainder sod 60))
         (dow (inst-floor-mod (+ days 4) 7)))   ; 1970-01-01 = Thursday; 0=Sunday
    (call-with-values (lambda () (civil-from-days days))
      (lambda (y mo d) (list y mo d hh mm ss frac dow)))))

(define (inst-rfc3339 inst)
  (let ((f (inst-fields (jinst-ms inst))))
    (string-append (pad4 (list-ref f 0)) "-" (pad2 (list-ref f 1)) "-" (pad2 (list-ref f 2))
                   "T" (pad2 (list-ref f 3)) ":" (pad2 (list-ref f 4)) ":" (pad2 (list-ref f 5))
                   "." (pad3 (list-ref f 6)) "-00:00")))

;; The English month names a SimpleDateFormat parses beside its locale's
;; (java/simple-date-format.ss).
(define month-names (vector "January" "February" "March" "April" "May" "June" "July"
                            "August" "September" "October" "November" "December"))

(define (offset-string off-s style)   ; style: 'rfc822 ±hhmm | 'iso-h ±hh | 'iso-hm ±hhmm | 'iso-hcm ±hh:mm
  (let* ((sign (if (< off-s 0) "-" "+")) (a (abs off-s))
         (h (pad2 (quotient a 3600))) (m (pad2 (quotient (remainder a 3600) 60))))
    (case style
      ((rfc822 iso-hm) (string-append sign h m))
      ((iso-h) (string-append sign h))
      (else (string-append sign h ":" m)))))
;; --- value integration: get / = / hash / pr / type / instance? --------------
(define kw-jolt-type (keyword "jolt" "type"))
(define kw-ms (keyword #f "ms"))
(define inst-type-kw (keyword "jolt" "inst"))

(register-get-arm! jinst?
  (lambda (coll k d)
    (cond ((jolt=2 k kw-jolt-type) inst-type-kw)
          ((jolt=2 k kw-ms) (jinst-ms coll))
          (else d))))

;; Every java.util.Date -- a #inst, a Timestamp, a java.sql.Date -- is equal to
;; another at the same instant, as Date.equals answers. The JVM's
;; Timestamp.equals refuses a non-Timestamp, which makes (= ts date) false
;; while (= date ts) is true; jolt keeps = symmetric (hash collections
;; depend on it), a documented divergence.
(define (sql-date-or-time? x)
  (and (jhost? x) (let ((t (jhost-tag x))) (or (string=? t "sql-date") (string=? t "sql-time")))))
(define (date-value? x) (or (jinst? x) (sql-date-or-time? x)))
(define (date-value-ms x) (if (jinst? x) (jinst-ms x) (vector-ref (jhost-state x) 0)))
(define (date-values=? a b)
  (and (date-value? a) (date-value? b) (= (date-value-ms a) (date-value-ms b))))
(register-eq-arm! (lambda (a b) (or (jinst? a) (jinst? b))) date-values=?)

;; Date.hashCode, (int) t ^ (int) (t >> 32) over getTime(), which is what
;; Clojure's hash of a Date answers too. Every Date kind hashes by it, since
;; they are equal at the same instant.
(define (date-hashcode ms)
  (let ((t (exact (floor ms))))
    (int32-low (bitwise-xor t (bitwise-arithmetic-shift-right t 32)))))
(register-hash-arm! jinst? (lambda (x) (date-hashcode (jinst-ms x))))

;; a java.util.Date is Comparable (compareTo / clojure.core compare), by epoch
;; ms, and any Date kind compares with any other.
(define (date-ms-compare x y) (cond ((< x y) -1) ((> x y) 1) (else 0)))
(register-compare-arm! (lambda (a b) (and (date-value? a) (date-value? b)))
                       (lambda (a b) (date-ms-compare (date-value-ms a) (date-value-ms b))))

;; #inst is a java.util.Date — (class x) / (type x) report that, not the internal
;; :jolt/inst tag (which print-method still dispatches on via __type-tag).
(register-class-arm! jinst? (lambda (x) (if (jts? x) "java.sql.Timestamp" "java.util.Date")))

;; java.time.Instant is the jolt-lang/time base (stdlib/jolt/time/instant.clj), an
;; opaque tagged-table with its own equality/hash/compare — core needs no arm for it.

;; java.sql.Date and java.sql.Time shim values are equal by kind + epoch-ms.
(define-jhost-tag-pred (time-jhost? t) (or (string=? t "sql-date") (string=? t "sql-time")))
(register-eq-arm! (lambda (a b) (or (time-jhost? a) (time-jhost? b))) date-values=?)
(register-hash-arm! time-jhost? (lambda (x) (date-hashcode (ms-of x))))

;; A Timestamp prints its fraction to nanoseconds, as clojure.instant's
;; print-method for it does (the sub-millisecond digits are zero here).
(define (inst-pr i)
  (if (jts? i)
      (let ((s (inst-rfc3339 i)))   ; ...ss.fff-00:00
        (string-append "#inst \"" (substring s 0 (- (string-length s) 6)) "000000-00:00\""))
      (string-append "#inst \"" (inst-rfc3339 i) "\"")))
(register-pr-arm! jinst? inst-pr)
;; str / toString is the JVM's, on the default zone's clock: a Date is
;; "Fri Mar 24 15:49:00 EST 2006", a Timestamp "2006-03-24 15:49:00.123", a
;; java.sql.Date "2006-03-24". Only the printed (#inst) form is RFC3339.
(register-str-render! jinst? (lambda (x) (if (jts? x) (timestamp-string x) (date-string (jinst-ms x)))))

(register-type-arm! jinst? (lambda (x) inst-type-kw))

;; instance? java.util.Date -> a jinst; java.time.Instant/LocalDateTime -> the
;; matching jhost tag. The instance? macro passes the class-name symbol.
(register-instance-check-arm!
  (lambda (type-sym val)
    (define full (symbol-t-name type-sym))
    (define (timestamp-class?) (string=? (jch-simple-name-for full) "Timestamp"))
    (cond
      ;; a #inst / (Date.) is a java.util.Date. It is NOT a java.sql.Date or a
      ;; java.sql.Timestamp — both are SUBCLASSES on the JVM, so a plain Date is
      ;; an instance of neither. Comparing only the SHORT name made (instance?
      ;; java.sql.Date (java.util.Date. 0)) true, and Selmer's date filter tests
      ;; java.sql.Date before java.util.Date, so every date went down the
      ;; .toLocalDate branch and blew up.
      ((jinst? val) (cond ((or (string=? full "java.util.Date") (string=? full "Date")) #t)
                          ((or (string=? full "java.sql.Date") (string=? full "java.sql.Time")) #f)
                          ((timestamp-class?) (jts? val))
                          (else 'pass)))
      ;; java.time.Instant is the base library's own type (instance? handled there).
      ;; A java.sql.Date IS a java.util.Date (its superclass), but not a Timestamp or Time.
      ((and (jhost? val) (string=? (jhost-tag val) "sql-date"))
       (cond ((or (string=? full "java.sql.Date") (string=? full "java.util.Date")
                  (string=? full "Date")) #t)
             ((or (timestamp-class?) (string=? full "java.sql.Time")) #f)
             (else 'pass)))
      ((and (jhost? val) (string=? (jhost-tag val) "sql-time"))
       (cond ((or (string=? full "java.sql.Time") (string=? full "java.util.Date")
                  (string=? full "Date")) #t)
             ((or (timestamp-class?) (string=? full "java.sql.Date")) #f)
             (else 'pass)))
      (else 'pass))))

;; --- java.time bridge from the #inst / java.util layer -----------------------
;; ms-of projects a core date value (a #inst, a Calendar, a java.sql.Date) to
;; epoch-ms for the java.util / java.text layer. The java.time value types are the
;; jolt-lang/time base (Clojure tagged-tables with their own arithmetic, autoloaded
;; on first use) and do not pass through here.
(define (ms-of d)
  (cond ((number? d) d)
        ((jinst? d) (jinst-ms d))
        ((and (jhost? d) (string=? (jhost-tag d) "calendar")) (cal-ms d))
        ((sql-date-or-time? d) (vector-ref (jhost-state d) 0))
        (else (throw-jvm (quote IllegalArgumentException) (string-append "not a date value: " (jolt-final-str d))))))
;; coerce a user-supplied ms (exact or flonum) to an exact integer for storage.
(define (ms->exact ms) (exact (round ms)))
(define (now-ms) (now-millis))   ; exact ms (= JVM long); now-millis from host-static.ss

;; .toInstant on a java.util.Date / #inst / java.sql.Date / FileTime yields the
;; base java.time.Instant — ONE representation. The base (stdlib/jolt/time/instant.clj)
;; installs its epoch-nanos ctor through set-instant-ctor! when it loads; autoload
;; the base the first time the bridge is used, so .toInstant works with no
;; dependency (RFC 0008). mk-instant takes epoch-ms (its many ms-based call sites),
;; mk-instant-ns nanos. A runtime method that answers one is in host-static.ss
;; core-provider-methods, so `jolt build` carries the base for a call to it.
(define jt-instant-hook #f)
(def-var! "jolt.host" "set-instant-ctor!"
  (lambda (f) (set! jt-instant-hook (lambda (nanos) (jolt-invoke f nanos))) jolt-nil))
(define (mk-instant-ns nanos)
  (unless jt-instant-hook (load-namespace "jolt.time.instant"))
  (jt-instant-hook nanos))
(define (mk-instant ms) (mk-instant-ns (* (ms->exact ms) 1000000)))
;; java.time.InstantSource's default millis, which Clock has too: a proxy or reify
;; of either supplies instant alone.
(register-abstract-methods! "java.time.InstantSource"
  (list (cons "millis"
              (lambda (self)
                (record-method-dispatch (record-method-dispatch self "instant" jolt-nil)
                                        "toEpochMilli" jolt-nil)))))
;; java.util.Locale is only meaningful for formatting, which is the jolt-lang/time
;; library (DateTimeFormatter and localized names). The library owns the single
;; Locale registration; core does not carry a second one (RFC 0008). Where a core
;; ctor takes a Locale (SimpleDateFormat below), the argument is rendered to its
;; id through jolt-str-render-one and resolved via the :date-names extension
;; point — core never names the class, so referencing Locale with no dependency
;; still errors, naming the library.

;; java.util.Date / java.sql.Timestamp: #inst's classes. (Date.) = now, (Date. ms)
;; or (Date. another-date) -> a jinst (ms-of accepts a number / jinst / instant), so
;; .getTime / inst? / instance? Date|Timestamp work.
(define (date-long? x)
  (and (number? x) (exact? x) (<= -9223372036854775808 x 9223372036854775807) (integer? x)))
(define (date-ctor . args)
  (cond
    ((null? args) (make-jinst (now-ms)))
    ((null? (cdr args))
     ;; Date(long), and Date(String) beside it: the overload is chosen by class, so
     ;; a double or a ratio has none. Date(Date) is jolt's
     (let ((x (car args)))
       (unless (or (date-long? x) (string? x) (jolt-nil? x) (date-value? x) (jhost? x))
         (throw-no-ctor "java.util.Date"))
       (make-jinst (if (string? x) (date-parse-str x) (ms->exact (ms-of x))))))
    ;; deprecated (Date. year-1900 month0 date [hrs min sec]): civil fields on
    ;; the default zone's clock, as the JVM reads them.
    (else
     (unless (memv (length args) '(3 5 6))
       (throw-no-ctor "java.util.Date"))
     (let* ((y  (+ 1900 (jnum->exact (list-ref args 0))))
            (mo (jnum->exact (list-ref args 1)))
            (d  (jnum->exact (list-ref args 2)))
            (hh (if (> (length args) 3) (jnum->exact (list-ref args 3)) 0))
            (mm (if (> (length args) 4) (jnum->exact (list-ref args 4)) 0))
            (ss (if (> (length args) 5) (jnum->exact (list-ref args 5)) 0)))
       (make-jinst (local->utc (default-timezone)
                               (* 1000 (+ (* (days-from-month y mo d) 86400) (* hh 3600) (* mm 60) ss))))))))
(register-class-ctor! "Date" date-ctor)
(register-class-ctor! "java.util.Date" date-ctor)
;; Date.UTC(year-1900, month0, date, hrs, min, sec): the same fields on UTC's clock.
(define (date-utc y mo d hh mm ss)
  (let ((n jnum->exact))
    (* 1000 (+ (* 86400 (days-from-month (+ 1900 (n y)) (n mo) (n d))) (* 3600 (n hh)) (* 60 (n mm)) (n ss)))))
;; Date.parse(String): deprecated JDK parser for RFC 822/1123, Date.toString(),
;; slash dates ("yyyy/MM/dd HH:mm:ss"), and zone names/offsets.
(define date-parse-months
  '(("jan" . 0) ("feb" . 1) ("mar" . 2) ("apr" . 3) ("may" . 4) ("jun" . 5)
    ("jul" . 6) ("aug" . 7) ("sep" . 8) ("oct" . 9) ("nov" . 10) ("dec" . 11)))
(define date-parse-days '("sun" "mon" "tue" "wed" "thu" "fri" "sat"))
(define date-parse-zones
  '(("gmt" . 0) ("ut" . 0) ("utc" . 0)
    ("est" . -18000) ("edt" . -14400) ("cst" . -21600) ("cdt" . -18000)
    ("mst" . -25200) ("mdt" . -21600) ("pst" . -28800) ("pdt" . -25200)))
(define (date-parse-str s)
  (define (bad) (throw-jvm 'IllegalArgumentException jolt-nil))
  (when (or (jolt-nil? s) (not (string? s))) (bad))
  (let* ((n (string-length s))
         (year #f) (mon #f) (mday #f) (hour #f) (min #f) (sec #f)
         (tz-sec #f) (ampm #f) (i 0))
    (define (skip-ws!)
      (let loop ()
        (when (and (< i n) (or (char<=? (string-ref s i) #\space) (char=? (string-ref s i) #\,)))
          (set! i (+ i 1))
          (loop))))
    (define (read-digits!)
      (let ((start i))
        (let loop ((v 0))
          (if (and (< i n) (char<=? #\0 (string-ref s i) #\9))
              (begin (let ((d (- (char->integer (string-ref s i)) 48)))
                       (set! i (+ i 1))
                       (loop (+ (* v 10) d))))
              (values v (- i start))))))
    (define (read-word!)
      (let ((start i))
        (let loop ()
          (when (and (< i n) (char-alphabetic? (string-ref s i)))
            (set! i (+ i 1))
            (loop)))
        (string-downcase (substring s start i))))
    (define (parse-offset! sign)
      (let-values (((v len) (read-digits!)))
        (when (= len 0) (bad))
        (let ((hh 0) (mm 0))
          (cond
            ((and (< i n) (char=? (string-ref s i) #\:))
             (set! i (+ i 1))
             (let-values (((m mlen) (read-digits!)))
               (when (= mlen 0) (bad))
               (set! hh v) (set! mm m)))
            ((<= len 2) (set! hh v))
            (else (set! hh (quotient v 100)) (set! mm (modulo v 100))))
          (set! tz-sec (* sign (+ (* hh 3600) (* mm 60)))))))
    (let loop ()
      (skip-ws!)
      (when (< i n)
        (let ((c (string-ref s i)))
          (cond
            ;; parenthesized comment
            ((char=? c #\()
             (set! i (+ i 1))
             (let skip ((d 1))
               (when (and (< i n) (> d 0))
                 (let ((ch (string-ref s i)))
                   (set! i (+ i 1))
                   (cond ((char=? ch #\() (skip (+ d 1)))
                         ((char=? ch #\)) (skip (- d 1)))
                         (else (skip d))))))
             (loop))
            ;; +/- timezone offset
            ((or (char=? c #\+) (char=? c #\-))
             (set! i (+ i 1))
             (parse-offset! (if (char=? c #\+) 1 -1))
             (loop))
            ;; number: time hh:mm[:ss], slash date y/m/d or m/d/y, or year/mday
            ((char<=? #\0 c #\9)
             (let-values (((v len) (read-digits!)))
               (cond
                 ((and (< i n) (char=? (string-ref s i) #\:))
                  (set! i (+ i 1))
                  (let-values (((m mlen) (read-digits!)))
                    (when (= mlen 0) (bad))
                    (set! hour v) (set! min m)
                    (when (and (< i n) (char=? (string-ref s i) #\:))
                      (set! i (+ i 1))
                      (let-values (((sc slen) (read-digits!)))
                        (when (= slen 0) (bad))
                        (set! sec sc)))))
                 ((and (< i n) (char=? (string-ref s i) #\/))
                  (set! i (+ i 1))
                  (let-values (((v2 len2) (read-digits!)))
                    (when (= len2 0) (bad))
                    (unless (and (< i n) (char=? (string-ref s i) #\/)) (bad))
                    (set! i (+ i 1))
                    (let-values (((v3 len3) (read-digits!)))
                      (when (= len3 0) (bad))
                      (if (>= v 70)
                          (begin (set! year (if (< v 100) (+ 1900 v) v)) (set! mon (- v2 1)) (set! mday v3))
                          (begin (set! mon (- v 1)) (set! mday v2)
                                 (set! year (if (< v3 100) (+ 1900 v3) v3)))))))
                 ((and (< i n) (char=? (string-ref s i) #\-))
                  (let ((nxt (+ i 1)))
                    (if (and (< v 70) (not mday) (< nxt n)
                             (or (char-alphabetic? (string-ref s nxt))
                                 (and mon (char<=? #\0 (string-ref s nxt) #\9))))
                        (begin (set! mday v) (set! i nxt))
                        (bad))))
                 ((>= v 70)
                  (if year (bad) (set! year (if (< v 100) (+ 1900 v) v))))
                 ((not mday) (set! mday v))
                 ((not year) (set! year (+ 1900 v)))
                 (else (bad))))
             (loop))
            ;; word: month, weekday, am/pm, timezone (including GMT+0200)
            ((char-alphabetic? c)
             (let ((w (read-word!)))
               (cond
                 ((string=? w "am") (set! ampm 'am))
                 ((string=? w "pm") (set! ampm 'pm))
                 ((and (>= (string-length w) 3)
                       (assoc (substring w 0 3) date-parse-months))
                  => (lambda (p)
                       (if mon (bad) (set! mon (cdr p)))
                       (when (and (< i n) (char=? (string-ref s i) #\-))
                         (set! i (+ i 1)))))
                 ((and (>= (string-length w) 3) (member (substring w 0 3) date-parse-days)) (void))
                 ((assoc w date-parse-zones)
                  => (lambda (p)
                       (set! tz-sec (cdr p))
                       (when (and (< i n) (or (char=? (string-ref s i) #\+) (char=? (string-ref s i) #\-)))
                         (let ((sign (if (char=? (string-ref s i) #\+) 1 -1)))
                           (set! i (+ i 1))
                           (parse-offset! sign)))))
                 (else (bad))))
             (loop))
            (else (bad))))))
    (unless (and year mon mday) (bad))
    (let* ((hh (or hour 0))
           (hh (cond ((eq? ampm 'pm) (if (< hh 12) (+ hh 12) hh))
                     ((eq? ampm 'am) (if (= hh 12) 0 hh))
                     (else hh)))
           (mm (or min 0)) (sc (or sec 0))
           (local-ms (* 1000 (+ (* 86400 (days-from-month year mon mday)) (* 3600 hh) (* 60 mm) sc))))
      (->num (if tz-sec
                 (- local-ms (* 1000 tz-sec))
                 (local->utc (default-timezone) local-ms))))))
(for-each (lambda (cls)
            (register-class-statics! cls
              (list (cons "UTC" date-utc)
                    (cons "parse" date-parse-str))))
          '("Date" "java.util.Date"))
;; The epoch-ms of Timestamp(long) and java.sql.Date(long). Each is the one
;; constructor of its arity, so the compiler casts the argument to a long, and a
;; double truncates. A Date there is jolt's.
(define (sql-ms-arg x) (if (date-value? x) (ms->exact (ms-of x)) (jolt-unbox-long x)))
;; (Timestamp. ms), and the deprecated (Timestamp. year-1900 month0 date hrs
;; min sec nanos), whose nanos keep their milliseconds here.
(define timestamp-ctor
  (case-lambda
    ((ms) (make-jts (sql-ms-arg ms)))
    ((y mo d h mi s nanos)
     (make-jts (+ (jinst-ms (date-ctor y mo d h mi s))
                  (quotient (jnum->exact nanos) 1000000))))
    (_ (throw-no-ctor "java.sql.Timestamp"))))
(register-class-ctor! "Timestamp" timestamp-ctor)
(register-class-ctor! "java.sql.Timestamp" timestamp-ctor)
;; Date/from(Instant) is owned by the base java.time (stdlib/jolt/time/instant.clj):
;; it takes a java.time.Instant, so the base — which defines Instant — is loaded
;; whenever it is reachable, and it converts through (java.util.Date. ms) back to a
;; jinst here. (A Scheme copy would need ms-of to understand the base Instant, which
;; it deliberately does not; the base owns the whole java.time side.)
;; java.sql.Date: a distinct class from java.util.Date (a "sql-date" jhost over
;; epoch-ms) so a protocol extended to both routes a sql.Date to its own impl.
;; (Date. year-1900 month0 day) builds midnight of that civil date on the
;; default zone's clock; valueOf parses "yyyy-MM-dd" to the same instant, and
;; toLocalDate reads the civil date back on that clock (so the three agree).
(define (mk-sql-date ms) (make-jhost "sql-date" (vector (ms->exact ms))))
(define (sql-date-midnight epoch-day)
  (mk-sql-date (local->utc (default-timezone) (* 86400000 epoch-day))))
;; The index of C in S from FROM, before END.
(define (sql-find s c from end bad)
  (let loop ((i from)) (cond ((>= i end) (bad)) ((char=? (string-ref s i) c) i) (else (loop (+ i 1))))))
;; The epoch day of S up to END, yyyy-[m]m-[d]d with a day past the end of its month
;; rolling over as far as the 31st.
(define (sql-day s end bad)
  (let* ((d1 (sql-find s #\- 0 end bad)) (d2 (sql-find s #\- (+ d1 1) end bad))
         (part (lambda (from to least most)
                 (or (and (<= least (- to from) most) (digits-at s from (- to from))) (bad))))
         (y (part 0 d1 4 4)) (m (part (+ d1 1) d2 1 2)) (d (part (+ d2 1) end 1 2)))
    (if (and (<= 1 m 12) (<= 1 d 31)) (days-from-civil y m d) (bad))))
;; Date.valueOf: a LocalDate, or the text of a day.
(define (sql-date-value-of s)
  (define (bad) (throw-jvm 'IllegalArgumentException jolt-nil))
  (cond ((string? s) (sql-date-midnight (sql-day s (string-length s) bad)))
        ((jolt-nil? s) (bad))
        ((string=? (jolt-class-name s) "java.time.LocalDate")
         (sql-date-midnight (record-method-dispatch s "toEpochDay" jolt-nil)))
        (else (jolt-cast-throw s "java.lang.String"))))
(register-class-ctor! "java.sql.Date"
  (case-lambda
     ((ms) (mk-sql-date (sql-ms-arg ms)))   ; (Date. epoch-ms)
    ((y m d) (sql-date-midnight (days-from-month (+ 1900 (jnum->exact y)) (jnum->exact m) (jnum->exact d))))
    (_ (throw-no-ctor "java.sql.Date"))))
(register-class-statics! "java.sql.Date"
  (list (cons "valueOf" sql-date-value-of)))
;; java.sql.Time: a distinct Date subclass representing time-of-day ("HH:mm:ss").
(define (mk-sql-time ms) (make-jhost "sql-time" (vector (ms->exact ms))))
(define (sql-time-of-hms hh mm ss)
  (mk-sql-time (local->utc (default-timezone) (* 1000 (+ (* hh 3600) (* mm 60) ss)))))
(define (sql-time-string ms)
  (let* ((f (date-local-fields ms)) (two (lambda (n) (if (< n 10) (string-append "0" (number->string n)) (number->string n)))))
    (string-append (two (list-ref f 3)) ":" (two (list-ref f 4)) ":" (two (list-ref f 5)))))
(define (sql-time-value-of x)
  (define (bad) (throw-jvm 'IllegalArgumentException jolt-nil))
  (cond
    ((string? x)
     (let* ((n (string-length x))
            (c1 (sql-find x #\: 0 n bad))
            (c2 (sql-find x #\: (+ c1 1) n bad))
            (part (lambda (from to least most)
                    (or (and (<= least (- to from) most) (digits-at x from (- to from))) (bad))))
            (hh (part 0 c1 1 2)) (mm (part (+ c1 1) c2 1 2)) (ss (part (+ c2 1) n 1 2)))
       (if (and (<= 0 hh 23) (<= 0 mm 59) (<= 0 ss 59))
           (sql-time-of-hms hh mm ss)
           (bad))))
    ((jolt-nil? x) (bad))
    ((string=? (jolt-class-name x) "java.time.LocalTime")
     (sql-time-of-hms (record-method-dispatch x "getHour" jolt-nil)
                      (record-method-dispatch x "getMinute" jolt-nil)
                      (record-method-dispatch x "getSecond" jolt-nil)))
    (else (jolt-cast-throw x "java.lang.String"))))
(register-class-ctor! "java.sql.Time"
  (case-lambda
    ((ms) (mk-sql-time (sql-ms-arg ms)))
    ((h m s) (sql-time-of-hms (jnum->exact h) (jnum->exact m) (jnum->exact s)))
    (_ (throw-no-ctor "java.sql.Time"))))
(register-class-statics! "java.sql.Time" (list (cons "valueOf" sql-time-value-of)))
(register-pr-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "sql-time")))
                  (lambda (x) (inst-pr (make-jinst (ms-of x)))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "sql-time")))
                      (lambda (x) (sql-time-string (ms-of x))))
;; Timestamp.valueOf: a LocalDateTime, or the text toString writes, a day and
;; hh:mm:ss[.f...], where the hours, minutes and seconds may run past their ends.
(define (timestamp-value-of x)
  (define (bad) (throw-jvm 'IllegalArgumentException "Timestamp format must be yyyy-mm-dd hh:mm:ss[.fffffffff]"))
  (define (at epoch-day ms) (make-jts (local->utc (default-timezone) (+ (* 86400000 epoch-day) ms))))
  (define (get o method) (record-method-dispatch o method jolt-nil))
  (define (parse s)
    (let* ((n (string-length s))
           (number (lambda (from to) (or (and (< from to) (digits-at s from (- to from))) (bad))))
           (space (sql-find s #\space 0 n bad))
           (c1 (sql-find s #\: space n bad)) (c2 (sql-find s #\: (+ c1 1) n bad))
           (dot (sql-find s #\. c2 n (lambda () #f))) (digits (if dot (- n dot 1) 0))
           (secs (+ (* 3600 (number (+ space 1) c1)) (* 60 (number (+ c1 1) c2)) (number (+ c2 1) (or dot n)))))
      (if (> digits 9)
          (bad)
          (at (sql-day s space bad)
              (+ (* 1000 secs) (if dot (quotient (* 1000 (number (+ dot 1) n)) (expt 10 digits)) 0))))))
  (cond ((string? x) (parse (str-trim x)))
        ((jolt-nil? x) (throw-jvm 'IllegalArgumentException "null string"))
        ((string=? (jolt-class-name x) "java.time.LocalDateTime")
         (at (get (get x "toLocalDate") "toEpochDay") (quotient (get (get x "toLocalTime") "toNanoOfDay") 1000000)))
        (else (jolt-cast-throw x "java.lang.String"))))
(for-each (lambda (n) (register-class-statics! n (list (cons "valueOf" timestamp-value-of))))
          '("java.sql.Timestamp" "Timestamp"))
;; A java.sql.Date prints as the #inst it is (it is a java.util.Date).
(register-pr-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "sql-date")))
                  (lambda (x) (inst-pr (make-jinst (ms-of x)))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "sql-date")))
                      (lambda (x) (sql-date-string (ms-of x))))

;; java.util.TimeZone: an id, and the offset that id stands for. A custom id —
;; GMT+05:30 and the forms around it — is parsed here; a named IANA zone resolves
;; through libc (tz-primitives.ss), which is also where its DST transitions come
;; from. Where there is no tzdata a named zone reads as UTC, the same answer the
;; JVM gives for an id it does not know.

;; A leading GMT / UTC / UT is a prefix only when the rest is empty or an offset.
(define (tz-strip-gmt s)
  (let ((n (string-length s)))
    (define (try k tag)
      (and (>= n k) (string-ci=? (substring s 0 k) tag)
           (or (= n k) (memv (string-ref s k) '(#\+ #\-)))
           (substring s k n)))
    (or (try 3 "GMT") (try 3 "UTC") (try 2 "UT") s)))

;; ±H | ±HH | ±HMM | ±HHMM | ±HH:MM | ±HH:MM:SS -> seconds east of UTC, else #f.
(define (tz-parse-offset s)
  (let ((n (string-length s)))
    (and (>= n 2)
         (let ((sign (case (string-ref s 0) ((#\+) 1) ((#\-) -1) (else #f))))
           (and sign
                (let loop ((i 1) (ds '()))
                  (if (= i n)
                      (let* ((d (list->vector (reverse ds))) (k (vector-length d)))
                        (define (num lo hi)
                          (let l ((j lo) (acc 0))
                            (if (= j hi) acc (l (+ j 1) (+ (* acc 10) (vector-ref d j))))))
                        (and (memv k '(1 2 3 4 6))
                             (let ((h (if (= k 3) (num 0 1) (num 0 (min k 2))))
                                   (m (cond ((= k 3) (num 1 3)) ((>= k 4) (num 2 4)) (else 0)))
                                   (sec (if (= k 6) (num 4 6) 0)))
                               (and (<= h 23) (<= m 59) (<= sec 59)
                                    (* sign (+ (* h 3600) (* m 60) sec))))))
                      (let ((c (string-ref s i)))
                        (cond ((char=? c #\:) (loop (+ i 1) ds))
                              ((and (char>=? c #\0) (char<=? c #\9))
                               (loop (+ i 1) (cons (- (char->integer c) 48) ds)))
                              (else #f))))))))))

(define (tz-custom-offset id)            ; seconds | #f when the id is a named zone
  (if (and (fx>? (string-length id) 0) (not (memv (string-ref id 0) '(#\G #\g #\U #\u #\Z #\z #\+ #\-))))
      #f
      (let ((body (tz-strip-gmt id)))
        (cond ((string=? body "") 0)
              ((string-ci=? body "Z") 0)
              (else (tz-parse-offset body))))))

;; Far enough on that a change already decided has happened (British Columbia
;; stays on daylight time from the end of 2026), as the JDK reads a zone's last
;; rules, and still inside a 32-bit time.
(define tz-probe-jan 2114380800)         ; 2037-01-01T00:00:00Z
(define tz-probe-jul 2130019200)         ; 2037-07-01T00:00:00Z

;; The three-letter ids TimeZone knows besides the tz database's own, and the
;; region each stands for (ZoneId.SHORT_IDS; EST, MST and HST are zones already).
(define tz-short-ids
  '(("ACT" . "Australia/Darwin") ("AET" . "Australia/Sydney") ("AGT" . "America/Argentina/Buenos_Aires")
    ("ART" . "Africa/Cairo") ("AST" . "America/Anchorage") ("BET" . "America/Sao_Paulo")
    ("BST" . "Asia/Dhaka") ("CAT" . "Africa/Harare") ("CNT" . "America/St_Johns")
    ("CST" . "America/Chicago") ("CTT" . "Asia/Shanghai") ("EAT" . "Africa/Addis_Ababa")
    ("ECT" . "Europe/Paris") ("IET" . "America/Indiana/Indianapolis") ("IST" . "Asia/Kolkata")
    ("JST" . "Asia/Tokyo") ("MIT" . "Pacific/Apia") ("NET" . "Asia/Yerevan")
    ("NST" . "Pacific/Auckland") ("PLT" . "Asia/Karachi") ("PNT" . "America/Phoenix")
    ("PRT" . "America/Puerto_Rico") ("PST" . "America/Los_Angeles") ("SST" . "Pacific/Guadalcanal")
    ("VST" . "Asia/Ho_Chi_Minh")))
(define (tz-region id)
  (cond ((and (fx=? (string-length id) 3) (assoc id tz-short-ids)) => cdr)
        (else id)))

(define (tz-offset-seconds id epoch-secs)
  (or (tz-custom-offset id) (tzp-tz-offset (tz-region id) epoch-secs) 0))

;; #(from to offset): the seconds around EPOCH-SECS that have its offset, as far as
;; the zone's data tells, or #f.
(define (tz-offset-stretch id epoch-secs)
  (let ((custom (tz-custom-offset id)))
    (if custom
        (vector tzp-always-from tzp-always-to custom)
        (tzp-tz-stretch (tz-region id) epoch-secs))))

;; The JVM's raw offset is standard time. DST only ever adds, so the smaller of a
;; midwinter and a midsummer probe is standard time in either hemisphere.
;; Morocco, Western Sahara and Namibia sit on what the JDK's data calls daylight
;; time all year (Morocco drops back for Ramadan), so no date shows their own.
(define tz-permanent-daylight
  '(("Africa/Casablanca" . 0) ("Africa/El_Aaiun" . 0) ("Africa/Windhoek" . 3600)))
(define (tz-raw-offset-seconds id)
  (or (tz-custom-offset id)
      (cond ((assoc id tz-permanent-daylight) => cdr) (else #f))
      (let* ((zone (tz-region id))
             (a (tzp-tz-offset zone tz-probe-jan)) (b (tzp-tz-offset zone tz-probe-jul)))
        (and a b (min a b)))
      0))

;; How much of the offset at an instant is daylight time: what the zone's data says,
;; else what is over the raw offset.
(define (tz-save-ms tz ms)
  (let ((id (tz-id tz)) (sec (inst-floor-div (ms->exact ms) 1000)))
    (* 1000 (cond ((tz-custom-offset id) 0)
                  ((tzp-tz-save (tz-region id) sec))
                  (else (- (tz-offset-seconds id sec) (tz-raw-offset-seconds id)))))))

;; state: #(id period last-name). period is #(from to offset) or #f: the
;; seconds [from, to] over which this zone's offset is known to be `offset`.
;; A lookup inside it asks libc nothing, so a log line's timestamp, a loop
;; over dates or a Date's toString pays for the zone once per stretch rather
;; than per instant. The period is one immutable vector written in one slot,
;; so a reader on another thread sees a whole period or the previous one.
;;
;; Where the zone's own data has the steps on either side, the period is all that
;; lies between them. Elsewhere it only grows from what was asked. A lookup
;; outside it probes libc once, as
;; it would anyway; when that instant lies within six days of the period and
;; has its offset, the stretch between them is the same offset too, since no
;; zone in tzdata changes offset twice in that time (the closest pair is a
;; week apart), and the period takes it in. That is the sequential case, so it
;; then probes six days further on and, if the offset still holds, extends to
;; there, and the next instants are hits.
;; Scattered lookups never pay that second probe: a lookup far from the
;; period just starts a new one at that instant.
;; The third slot is the name cache (tz-name-cached below).
(define tz-period-reach 518400)
(define (timezone-of id) (make-jhost "timezone" (vector (if (string? id) id (jolt-str-render-one id)) #f #f #f)))
(define-jhost-tag-pred (timezone? t) (string=? t "timezone"))
(define (tz-id tz) (if (timezone? tz) (vector-ref (jhost-state tz) 0) (jolt-str-render-one tz)))
(define (tz-rules-id tz)
  (if (timezone? tz)
      (let ((st (jhost-state tz)))
        (or (and (fx>? (vector-length st) 4) (vector-ref st 4))
            (vector-ref st 0)))
      (jolt-str-render-one tz)))
(define (tz-raw-override tz)
  (let ((st (and (timezone? tz) (jhost-state tz))))
    (and st (fx>? (vector-length st) 3) (vector-ref st 3))))
(define (tz-set-raw-override! tz off)
  (let ((st (jhost-state tz)))
    (if (fx>? (vector-length st) 3)
        (begin (vector-set! st 3 off) (vector-set! st 1 #f))
        (jhost-state-set! tz (vector (vector-ref st 0) #f (vector-ref st 2) off)))))
(define (tz-period-offset st sec)
  (let* ((id (or (and (fx>? (vector-length st) 4) (vector-ref st 4)) (vector-ref st 0)))
         (p (vector-ref st 1)))
    (if (and p (<= (vector-ref p 0) sec) (<= sec (vector-ref p 1)))
        (vector-ref p 2)
        (let* ((stretch (tz-offset-stretch id sec))
               (off (if stretch (vector-ref stretch 2) (tz-offset-seconds id sec))))
          (vector-set! st 1 (jolt-published
            (cond
              (stretch stretch)
              ((and p (eqv? off (vector-ref p 2))
                    (> sec (vector-ref p 1)) (<= (- sec (vector-ref p 1)) tz-period-reach))
               (let ((ahead (+ sec tz-period-reach)))
                 (vector (vector-ref p 0)
                         (if (eqv? off (tz-offset-seconds id ahead)) ahead sec)
                         off)))
              ((and p (eqv? off (vector-ref p 2))
                    (< sec (vector-ref p 0)) (<= (- (vector-ref p 0) sec) tz-period-reach))
               (let ((behind (- sec tz-period-reach)))
                 (vector (if (eqv? off (tz-offset-seconds id behind)) behind sec)
                         (vector-ref p 1)
                         off)))
              (else (vector sec sec off)))))
          off))))
(define (tz-raw-offset-ms tz)
  (or (tz-raw-override tz) (* 1000 (tz-raw-offset-seconds (tz-rules-id tz)))))
(define (tz-offset-ms tz ms)
  (let* ((sec (inst-floor-div (ms->exact ms) 1000))
         (base (if (timezone? tz)
                   (* 1000 (tz-period-offset (jhost-state tz) sec))
                   (* 1000 (tz-offset-seconds (tz-rules-id tz) sec))))
         (ov (tz-raw-override tz)))
    (if ov
        (+ base (- ov (* 1000 (tz-raw-offset-seconds (tz-rules-id tz)))))
        base)))

;; Two TimeZones with one id and the same raw offset are equal and hash alike,
;; as on the JVM. The cached-offset slot is never part of the comparison.
(define (tz=? a b)
  (and (timezone? a) (timezone? b)
       (string=? (tz-id a) (tz-id b))
       (= (tz-raw-offset-ms a) (tz-raw-offset-ms b))))
(define (tz-hash x)
  (let ((h (jolt-hash (tz-id x))) (ov (tz-raw-override x)))
    (if (and ov (not (= ov (* 1000 (tz-raw-offset-seconds (tz-rules-id x))))))
        (int32-low (bitwise-xor h ov))
        h)))
(define (tz-same-rules? a b)
  (cond ((jolt-nil? b) #f)
        ((not (timezone? b)) (jolt-cast-throw b "java.util.TimeZone"))
        (else (and (= (tz-raw-offset-ms a) (tz-raw-offset-ms b))
                   (or (string=? (tz-rules-id a) (tz-rules-id b))
                       (and (= (tz-dst-savings-ms a) 0) (= (tz-dst-savings-ms b) 0)))))))
(register-eq-arm! (lambda (a b) (or (timezone? a) (timezone? b))) tz=?)
(register-hash-arm! timezone? tz-hash)
(define (tz-dst-savings-ms tz)            ; how far the clocks move by the zone's last rules, or 0
  (let ((id (tz-rules-id tz)))
    (* 1000 (abs (- (tz-offset-seconds id tz-probe-jan) (tz-offset-seconds id tz-probe-jul))))))
(register-host-methods! "timezone"
  (list (cons "getID" (lambda (self) (tz-id self)))
        (cons "setID" (lambda (self id)
                        (when (jolt-nil? id) (throw-jvm 'NullPointerException jolt-nil))
                        (let ((s (jolt-checkcast "java.lang.String" id)) (st (jhost-state self)))
                          (if (fx>? (vector-length st) 4)
                              (begin (vector-set! st 0 s) (vector-set! st 2 #f))
                              (let ((rid (vector-ref st 0))
                                    (ov (and (fx>? (vector-length st) 3) (vector-ref st 3))))
                                (jhost-state-set! self (vector s (vector-ref st 1) #f ov rid)))))
                        jolt-nil))
        (cons "toString" (lambda (self) (tz-id self)))
        (cons "getOffset" (lambda (self ms) (tz-offset-ms self ms)))
        (cons "getRawOffset" tz-raw-offset-ms)
        (cons "setRawOffset" (lambda (self off) (tz-set-raw-override! self (jolt-box-int off)) jolt-nil))
        (cons "toZoneId" (lambda (self)
                           (let* ((id (tz-id self))
                                  (target (if (and (fx=? (string-length id) 3) (assoc id tz-short-ids))
                                              (cdr (assoc id tz-short-ids))
                                              id)))
                             (host-static-call "java.time.ZoneId" "of" target))))
        (cons "hasSameRules" tz-same-rules?)
        (cons "equals" tz=?)
        (cons "hashCode" tz-hash)
        (cons "clone" (lambda (self)
                        (let ((c (timezone-of (tz-rules-id self))) (ov (tz-raw-override self)))
                          (when ov (tz-set-raw-override! c ov))
                          (unless (string=? (tz-id self) (tz-rules-id self))
                            (jhost-state-set! c (vector (tz-id self) #f #f ov (tz-rules-id self))))
                          c)))
        (cons "useDaylightTime" (lambda (self) (> (tz-dst-savings-ms self) 0)))
        (cons "getDSTSavings" tz-dst-savings-ms)
        (cons "observesDaylightTime"
              (lambda (self) (or (> (tz-dst-savings-ms self) 0) (> (tz-save-ms self (now-ms)) 0))))
        (cons "inDaylightTime"
              (lambda (self d)
                (> (tz-save-ms self (ms-of d)) 0)))))

;; The default zone is the machine's, as the JVM's is: TZ from the process's
;; own environment (a leading colon is the POSIX file form; a zoneinfo path is
;; read for the zone name it ends in; set but empty is UTC, which is how libc
;; reads it), else the zone the system's own setting names, else what a
;; registered provider answers, else UTC. TimeZone/setDefault beats all of
;; them, as on the JVM. The provider is the fallback for a system core cannot
;; read a zone from; jolt.time registers its own lookup there, which agrees
;; with core's wherever core finds one, so asking it first only cost a lookup.
;;
;; The system setting is read where libc reads it: /etc/localtime is a link
;; into the tzdata tree on macOS and every mainstream Linux, so one readlink
;; names the zone; a link chain the single readlink stops short of resolves
;; through realpath, and Debian derivatives that copy the file instead keep the
;; name in /etc/timezone. A Windows build has none of these and stays on UTC.
;;
;; This used to stop at TZ-or-UTC and leave the machine lookup to jolt.time,
;; which registered it as the provider when it loaded. That made the default
;; zone depend on load order: a zone-less SimpleDateFormat parsed in UTC until
;; some java.time class happened to be touched, and in the machine's zone
;; after, in one process.
;;
;; Both lookups are remembered for the process, as the JVM's TimeZone.getDefault is:
;; a getenv and a readlink cost more than the reading of a clock, and every deprecated
;; Date getter and java.time's local `now`s ask. What remembers them is a plain
;; top-level variable, so it starts empty in every process (the runtime's top level
;; runs at each boot) and no binary or dumped image carries a build machine's zone. The
;; provider is still asked every time, so setting one later takes effect.
(define default-zone-provider #f)
(def-var! "jolt.host" "set-default-zone-provider!"
  (lambda (f) (set! default-zone-provider (if (jolt-nil? f) #f f)) jolt-nil))
;; The IANA name inside a tzdata path, after its LAST /zoneinfo/: macOS
;; interposes a versioned directory (/var/db/timezone/tz/2026c.1.0/zoneinfo/…)
;; and a name may carry its own slashes (America/Argentina/Buenos_Aires).
(define (tz-zoneinfo-name p)
  (and (string? p)
       (let ((n (string-length p)) (m "zoneinfo/"))
         (let loop ((i (- n 9)))
           (cond ((< i 0) #f)
                 ((and (string=? (substring p i (+ i 9)) m)
                       (or (= i 0) (char=? (string-ref p (- i 1)) #\/)))
                  (and (< (+ i 9) n) (substring p (+ i 9) n)))
                 (else (loop (- i 1))))))))
(define (tz-env-lookup)
  ;; under the lock of the libc fallback, which sets TZ to the zone it asks about
  (let ((tz (jolt-with-mutex tzp-mutex (getenv "TZ"))))
    (and tz
         (if (= (string-length tz) 0)
             "UTC"
             (if (char=? (string-ref tz 0) #\:)
                 ;; Leading ':' selects a zoneinfo file/name, not a POSIX rule.
                 ;; Unknown names (e.g. :UTC+3, :) fall back to GMT, as on the JDK.
                 (let ((s (substring tz 1 (string-length tz))))
                   (cond ((= (string-length s) 0) "GMT")
                         ((char=? (string-ref s 0) #\/) (or (tz-zoneinfo-name s) "GMT"))
                         ((tz-known-id? s) s)
                         (else "GMT")))
                 (if (char=? (string-ref tz 0) #\/)
                     (or (tz-zoneinfo-name tz) "GMT")
                     (tz-env-id tz)))))))
;; The id of the zone TZ names. One the JDK knows is itself, and GMT+3 is GMT+03:00,
;; three hours ahead of UTC. Any other spelling is POSIX's, a name and then the hours
;; BEHIND UTC, and has the id of the offset it comes to: UTC+3 is GMT-03:00. A string
;; with daylight saving rules is kept and followed, where the JDK takes the offset of
;; the moment it starts for the whole year. An unparseable TZ (e.g. "nosuch") falls
;; back to "GMT", as on the JDK.
(define (tz-env-id tz)
  (let ((id (tz-java-id tz)))
    (if (or (not (string=? id "GMT")) (string=? tz "GMT"))
        id
        (let ((rule (tzp-parse-posix-tz tz)))
          (cond ((not (vector? rule)) "GMT")
                ((not (eq? 'fixed (vector-ref rule 0))) tz)
                ((= 0 (vector-ref rule 1)) id)
                (else (string-append id (offset-string (vector-ref rule 1) 'iso-hcm))))))))
;; What TZ names, looked up once: the JDK too settles its default zone the first time it
;; is asked for. 'unread until then, and #f where TZ names none.
(define tz-env-memo 'unread)
(define (tz-env-zone)
  (when (eq? tz-env-memo 'unread) (set! tz-env-memo (jolt-published (tz-env-lookup))))
  tz-env-memo)
(define (tz-etc-timezone)
  (guard (e (#t #f))
    (and (file-regular? "/etc/timezone")
         (let ((line (call-with-input-file "/etc/timezone" get-line)))
           (and (string? line)
                (let* ((s (list->string (filter (lambda (c) (not (char-whitespace? c)))
                                                (string->list line)))))
                  (and (> (string-length s) 0) s)))))))
(define (tz-machine-lookup)
  (or (guard (e (#t #f)) (tz-zoneinfo-name (nio-readlink "/etc/localtime")))
      (guard (e (#t #f)) (tz-zoneinfo-name (jfile-realpath "/etc/localtime")))
      (tz-etc-timezone)))
;; #f until looked up, then the zone's name or 'none.
(define tz-machine-zone-memo #f)
;; The machine's zone when the system names one, else #f (tz-primitives.ss
;; reads this: only a zone found here is known to be the one libc is in).
(define (tz-machine-zone-found)
  (unless tz-machine-zone-memo
    (set! tz-machine-zone-memo (jolt-published (or (tz-machine-lookup) 'none))))
  (and (string? tz-machine-zone-memo) tz-machine-zone-memo))
(tzp-set-machine-zone-source! tz-machine-zone-found)
;; TimeZone/setDefault: the process's default from here on, ahead of TZ, as on
;; the JVM; (TimeZone/setDefault nil) goes back to the system's.
(define tz-default-override #f)
(define (system-tz-id)
  (or tz-default-override
      (tz-env-zone)
      (tz-machine-zone-found)
      (and default-zone-provider
           (let ((z (guard (e (#t #f)) (jolt-invoke default-zone-provider))))
             (and (string? z) (> (string-length z) 0) z)))
      "UTC"))
;; The date layer's own reads of the default zone (the deprecated Date getters,
;; a zone-less SimpleDateFormat or Calendar) share one TimeZone per id, so its
;; last-offset slot answers a repeated read of one instant instead of a fresh
;; zone probing libc again each call. TimeZone/getDefault still hands out a
;; fresh one, as the JVM's clone does.
(define default-timezone-memo #f)
(define (default-timezone)
  (let ((id (system-tz-id)) (tz default-timezone-memo))
    (if (and tz (string=? (tz-id tz) id))
        tz
        (let ((tz (timezone-of id)))
          (set! default-timezone-memo (jolt-published tz))
          tz))))
;; Its offset in seconds at the epoch second SEC, which java.time's local `now`s add
;; to the clock (stdlib jolt/time/impl.clj).
(def-var! "jolt.host" "default-zone-offset"
  (lambda (sec) (tz-period-offset (jhost-state (default-timezone)) sec)))
;; :zone-names -- the names of time zones in a locale, which core does not carry:
;; it knows the abbreviations tzdata has. A provider's :name is a function of a
;; zone id, an instant in epoch seconds and whether the full name is wanted,
;; answering the name or nil; its :match is one of a text, an index and the ids to
;; prefer, answering [end zone-id kind] for the name the text has there, kind being
;; :standard, :daylight or, when the zone calls both the same, :either.
(let ((kw (lambda (n) (keyword #f n))))
  (jolt-register-extension-point! (kw "zone-names")
    (jolt-hash-map
      (kw "key") (kw "string")
      (kw "root") ""
      (kw "fields") (jolt-hash-map (kw "name") (kw "any") (kw "match") (kw "any"))
      (kw "default") (jolt-hash-map (kw "name") jolt-nil (kw "match") jolt-nil)
      (kw "fallback") (kw "default")
      (kw "parent") "-"
      (kw "hint") "The jolt-lang/time library carries time-zone names.")))
(define kw-zone-names (keyword #f "zone-names"))
(define kw-zone-name (keyword #f "name"))
(define kw-zone-match (keyword #f "match"))
;; what FIELD of the point answers for ARGS in a locale, English's provider standing
;; in for a locale with none: #f when there is no provider or it has no answer. A
;; locale's own provider is not second-guessed, so a name it does not have is none.
(define (zone-names-ask field loc args)
  (let* ((f (zone-names-fn field loc))
         (r (if f (apply jolt-invoke f args) jolt-nil)))
    (and (not (jolt-nil? r)) r)))
(define (zone-names-fn field loc)         ; #f when no provider has one
  (define (look loc)
    (let ((f (jolt-get-dispatch (jolt-extension-value kw-zone-names loc) field jolt-nil)))
      (and (not (jolt-nil? f)) f)))
  (or (and loc (look loc)) (look "en")))
(define (zone-names-match text i ids loc)     ; -> (end id . kind) | #f
  (let ((m (zone-names-ask kw-zone-match loc (list text i (apply jolt-vector ids)))))
    (and m (let ((l (seq->list (jolt-seq m))))
             (cons* (car l) (cadr l) (string->symbol (keyword-t-name (caddr l))))))))

;; The zone's name at an instant in a locale (an id, or #f for English), as
;; SimpleDateFormat's z and zzzz render it. A custom GMT+hh:mm id is its own name.
;; With no provider a zone answers its abbreviation, or GMT+hh:mm where tzdata has
;; only a number for it.
(define (tz-display-name zone ms full? loc)
  (let ((id (tz-id zone)))
    (cond ((string=? id "Z") "UTC")
          ((timezone? zone) (tz-name-cached zone id ms full? loc))
          (else (tz-name-of id ms full? loc)))))
(define (tz-name-of id ms full? loc)
  (let ((sec (inst-floor-div (exact (truncate ms)) 1000)))
    (or (zone-names-ask kw-zone-name loc (list id sec full?))
        (and (or (member id '("UTC" "GMT" "UT")) (tz-custom-offset id)) id)
        (let ((a (tzp-tz-abbrev (tz-region id) sec)))
          (cond ((not a) id)
                ((memv (string-ref a 0) '(#\+ #\-))
                 (string-append "GMT" (offset-string (tz-offset-seconds id sec) 'iso-hcm)))
                (else a))))))
(define (tz-abbrev zone ms) (tz-display-name zone ms #f #f))
;; A TimeZone keeps the last name it answered in slot 2, good for the same day,
;; offset, style and locale until a provider registers, so a Date's toString or a
;; zzz format over many instants looks it up once. A day, since a zone can change
;; what it calls an offset: Moscow's +04:00 was MSD, then MSK.
(define (tz-name-cached zone id ms full? loc)
  (let* ((st (jhost-state zone))
         (off (tz-offset-ms zone ms))
         (day (inst-floor-div (exact (truncate ms)) 86400000))
         (last (vector-ref st 2)))
    (if (and (vector? last) (eqv? (vector-ref last 0) day) (eqv? (vector-ref last 1) off)
             (eq? (vector-ref last 2) full?) (equal? (vector-ref last 3) loc)
             (eqv? (vector-ref last 4) extension-epoch-n))
        (vector-ref last 5)
        (let* ((epoch extension-epoch-n) (name (tz-name-of id ms full? loc)))
          (vector-set! st 2 (vector day off full? loc epoch name))
          name))))
;; A local-clock reading in `zone` (a civil time taken as if it were UTC) to the
;; instant it names. A reading the clock went through twice is the later one, in
;; standard time, and one it skipped keeps the offset from before the step, which
;; lands it after; both as GregorianCalendar resolves them.
;; With one offset from the instant to a day past it there is nothing to resolve,
;; which the zone's cached period can tell.
(define (local->utc zone local)
  (let ((p (and (timezone? zone) (vector-ref (jhost-state zone) 1))))
    (if p
        (let* ((ms (- local (* 1000 (vector-ref p 2)))) (sec (inst-floor-div ms 1000)))
          (if (and (<= (vector-ref p 0) sec) (<= (+ sec 86400) (vector-ref p 1)))
              ms
              (local->utc-probing zone local)))
        (local->utc-probing zone local))))
(define (local->utc-probing zone local)
  (let* ((at (lambda (ms) (tz-offset-ms zone ms)))
         (o1 (at local))
         (o2 (at (- local o1)))
         (o (cond ((= o1 o2) o1)
                  ((= o2 (at (- local o2))) o2)
                  (else (min o1 o2))))
         (ms (- local o))
         (o3 (at (+ ms 86400000))))
    (if (and (< o3 o) (= o3 (at (- local o3)))) (- local o3) ms)))
;; The instant a local reading names in a zone called by its standard or its
;; daylight name, whichever the zone keeps on that date.
(define (named-zone-local->utc zone kind local)
  (let ((off (and (not (eq? kind 'either)) (named-zone-offset (tz-id zone) kind local))))
    (if off (- local (* 1000 off)) (local->utc zone local))))
;; The offset ID keeps under that name in LOCAL's year, or #f where it has no daylight
;; time to name. The last answer, with the year's first ms and the next one's, is one
;; immutable value in one slot.
(define named-zone-last '#("" #f 0 0 #f))
(define (named-zone-offset id kind local)
  (let ((c named-zone-last))
    (if (and (eq? kind (vector-ref c 1)) (<= (vector-ref c 2) local) (< local (vector-ref c 3))
             (or (eq? id (vector-ref c 0)) (string=? id (vector-ref c 0))))
        (vector-ref c 4)
        (let* ((y (car (inst-fields local))) (off (named-zone-offset-in id kind y))
               (start (lambda (y) (* 86400000 (days-from-civil y 1 1)))))
          (set! named-zone-last (jolt-published (vector id kind (start y) (start (+ y 1)) off)))
          off))))
(define (named-zone-offset-in id kind y)
  (let* ((secs (lambda (sec) (tz-offset-seconds id sec)))
         (saving (abs (- (secs tz-probe-jul) (secs tz-probe-jan)))))
    (and (not (and (eq? kind 'daylight) (= saving 0)))
         (+ (or (and (>= y 2018) (cond ((assoc id tz-permanent-daylight) => cdr) (else #f)))
                (min (secs (* 86400 (days-from-civil y 1 1))) (secs (* 86400 (days-from-civil y 7 1)))))
            (if (eq? kind 'daylight) saving 0)))))
;; TimeZone.getTimeZone(id): a zone of the tz database and a short id keep their
;; id, GMT+h, +hh, +hmm, +hhmm, +h:mm, +hh:mm and +hh:mm:ss are written out as
;; GMT+hh:mm, and everything else is GMT.
(define (tz-gmt-custom-id id)            ; the normalized id | #f
  (let ((n (string-length id)))
    (define (digits lo hi)               ; the number in id[lo, hi) | #f
      (let loop ((i lo) (v 0))
        (cond ((fx=? i hi) v)
              ((tzp-ascii-digit? (string-ref id i))
               (loop (fx+ i 1) (fx+ (fx* v 10) (fx- (char->integer (string-ref id i)) 48))))
              (else #f))))
    (define (colon? i) (char=? (string-ref id i) #\:))
    (define (two v) (if (fx<? v 10) (string-append "0" (number->string v)) (number->string v)))
    (define (make h m sec)
      (and h m (fx<=? h 23) (fx<=? m 59) (or (not sec) (fx<=? sec 59))
           (string-append (substring id 0 4) (two h) ":" (two m)
                          (if (and sec (fx>? sec 0)) (string-append ":" (two sec)) ""))))
    (case (fx- n 4)
      ((1 2) (make (digits 4 n) 0 #f))
      ((3) (make (digits 4 5) (digits 5 7) #f))
      ((4) (if (colon? 5)
               (make (digits 4 5) (digits 6 8) #f)
               (make (digits 4 6) (digits 6 8) #f)))
      ((5) (and (colon? 6) (make (digits 4 6) (digits 7 9) #f)))
      ((8) (and (colon? 6) (colon? 9)
                (let ((sec (digits 10 12))) (and sec (make (digits 4 6) (digits 7 9) sec)))))
      (else #f))))
;; Every part of a zone's name starts with a capital, which the tz directory's
;; other files do not, nor a name a case-insensitive file system answers to.
(define (tz-name-shape? id)
  (let ((n (string-length id)))
    (let loop ((i 0) (start? #t))
      (cond ((fx=? i n) (not start?))
            ((and start? (not (char<=? #\A (string-ref id i) #\Z))) #f)
            (else (loop (fx+ i 1) (char=? (string-ref id i) #\/)))))))
(define (tz-known-id? id)
  (or (string=? id "GMT") (string=? id "UTC") (not (eq? id (tz-region id)))
      (and (tz-name-shape? id) (not (member id '("Factory" "ROC")))
           ;; a host with no tz files cannot tell a newer id, and keeps it
           (or (tzp-tzif-lookup-entry id) (tzp-listed-zone? id)
               (not (tzp-tzif-lookup-entry "America/New_York")))
           #t)))
;; The ids asked for and what each came to, an immutable pair per slot, so a zone
;; asked for in a loop is not worked out again each time: by the string object in
;; tz-asked-last, a slot per length, then by the text in tz-asked. An id that lands
;; in another's slot replaces it.
;;
;; An argument that is not a string is a ZoneId, whose own spellings
;; getTimeZone(String) does not take: see tz-zone-id-spelling.
(define tz-asked-last (make-vector 64 '("UTC" . "UTC")))
(define tz-asked (make-vector 256 '("UTC" . "UTC")))
(define (tz-asked-slot id)
  (let ((n (string-length id)))
    (if (fx=? n 0)
        0
        (fxand 255 (fx+ (fx* 7 n) (fx* 5 (char->integer (string-ref id (fx- n 1))))
                        (fx* 3 (char->integer (string-ref id (fxsrl n 1)))))))))
(define (timezone-get id)
  (if (string? id)
      (let ((e (vector-ref tz-asked-last (fxand 63 (string-length id)))))
        (if (eq? id (car e))
            (make-jhost "timezone" (vector (cdr e) #f #f))
            (let ((e (tz-ask id)))
              (vector-set! tz-asked-last (fxand 63 (string-length id)) (if (eq? id (car e)) e (jolt-published (cons id (cdr e)))))
              (timezone-of (cdr e)))))
      (if (jolt-nil? id)
          (throw-jvm 'NullPointerException jolt-nil)
          (timezone-of (cdr (tz-ask (tz-zone-id-spelling (jolt-str-render-one id))))))))
(define (tz-ask id)                       ; -> (id . the id getTimeZone answers with)
  (let* ((k (tz-asked-slot id)) (e (vector-ref tz-asked k)))
    (if (string=? id (car e))
        e
        (let ((e (jolt-published (cons id (tz-java-id id)))))
          (vector-set! tz-asked k e)
          e))))
;; getTimeZone(ZoneId): the TimeZone id a ZoneId's id stands for. An offset, bare
;; or after UTC, UT or GMT, is a GMT custom id, and Z is UTC; a region is itself.
(define (tz-zone-id-spelling id)
  (let ((body (tz-strip-gmt id)))
    (cond ((string=? id "Z") "UTC")
          ((and (fx>? (string-length body) 0) (memv (string-ref body 0) '(#\+ #\-)))
           (string-append "GMT" body))
          (else id))))
(define (tz-java-id id)
  (cond ((and (fx>? (string-length id) 4) (string=? (substring id 0 3) "GMT")
              (memv (string-ref id 3) '(#\+ #\-)))
         (or (tz-gmt-custom-id id) "GMT"))
        ((tz-known-id? id) id)
        (else "GMT")))
;; getAvailableIDs: every id, or the ones whose raw offset is the one given, which
;; the JDK answers sorted.
(define tz-tz-database-short-ids '("EST" "HST" "MST"))
(define (tz-available-ids)
  (append (tzp-zone-ids) tz-tz-database-short-ids (map car tz-short-ids)))
(define (tz-string-array ids) (make-jolt-array (list->vector ids) (na-name-kind "java.lang.String")))
(define timezone-available-ids
  (case-lambda
    (() (tz-string-array (tz-available-ids)))
    ((raw)
     (let ((raw (->idx raw)))
       (tz-string-array
         (list-sort string<? (filter (lambda (id) (eqv? raw (* 1000 (tz-raw-offset-seconds id)))) (tz-available-ids))))))))
(define timezone-statics
  (list (cons "SHORT" 0)
        (cons "LONG" 1)
        (cons "getTimeZone" timezone-get)
        (cons "getAvailableIDs" timezone-available-ids)
        (cons "getDefault" (lambda () (timezone-of (system-tz-id))))
        (cons "setDefault" (lambda (tz) (set! tz-default-override (if (jolt-nil? tz) #f (tz-id tz))) jolt-nil))))
(register-class-statics! "TimeZone" timezone-statics)
(register-class-statics! "java.util.TimeZone" timezone-statics)

;; --- the fields of a date ------------------------------------------------------
;; java.util.Calendar's field numbers, which are Java's int values so .set/.get
;; dispatch on the right field, and the week year a SimpleDateFormat also reads.
(define cal-ERA 0) (define cal-YEAR 1) (define cal-MONTH 2)
(define cal-WEEK_OF_YEAR 3) (define cal-WEEK_OF_MONTH 4) (define cal-DAY_OF_MONTH 5)
(define cal-DAY_OF_YEAR 6) (define cal-DAY_OF_WEEK 7) (define cal-DAY_OF_WEEK_IN_MONTH 8)
(define cal-AM_PM 9) (define cal-HOUR 10)
(define cal-HOUR_OF_DAY 11) (define cal-MINUTE 12) (define cal-SECOND 13)
(define cal-MILLISECOND 14) (define cal-ZONE_OFFSET 15) (define cal-DST_OFFSET 16)
(define cal-WEEK_YEAR 17)

;; Weeks start on the day FD (1 = Sunday) and the first of a year or month is the
;; first with MD days in it. A day is an epoch day; week-one is where week 1 of the
;; year or month that begins on START starts, which can be before it.
(define (week-one start fd md)
  (let* ((into (inst-floor-mod (- (+ start 5) fd) 7)))  ; START's place in its week
    (if (>= (- 7 into) md) (- start into) (+ (- start into) 7))))
(define (week-of-year day fd md)         ; -> (week-year . week)
  (let* ((y (car (inst-fields (* 86400000 day))))
         (one (lambda (y) (week-one (days-from-civil y 1 1) fd md)))
         (wy (cond ((>= day (one (+ y 1))) (+ y 1)) ((< day (one y)) (- y 1)) (else y))))
    (cons wy (+ 1 (quotient (- day (one wy)) 7)))))
(define (week-of-month day into fd md)   ; INTO: the days of the month before DAY
  (+ 1 (inst-floor-div (- day (week-one (- day into) fd md)) 7)))

;; The day a date's fields name, by the rules GregorianCalendar resolves them with,
;; for a Calendar and a SimpleDateFormat alike. V holds the values by field number and
;; T the order they were set in: 0 for unset, 1 for one computed from the time.
(define (cal-week-on-or-before day dow) (- day (inst-floor-mod (- (+ day 5) dow) 7)))
(define (cal-resolve-day v t year fd md)
  (define (val f default) (or (vector-ref v f) default))
  (define (stamp f) (vector-ref t f))
  (define (both a b) (if (or (= a 0) (= b 0)) 0 (max a b)))
  (define dow (val cal-DAY_OF_WEEK fd))
  (define (month-start) (days-from-month year (val cal-MONTH 0) 1))
  (define (nth-week start n dow)          ; the dow of the Nth week counted from START
    (+ (week-one start fd md) (* 7 (- n 1)) (inst-floor-mod (- dow fd) 7)))
  (define (month-day) (+ (month-start) (- (val cal-DAY_OF_MONTH 1) 1)))
  (define week-year? (and (> (stamp cal-WEEK_YEAR) 0) (> (stamp cal-WEEK_YEAR) (stamp cal-YEAR))))
  (cond
    ;; the day of the month was set after every other day field: the usual case
    ((and (not week-year?)
          (let ((dom (stamp cal-DAY_OF_MONTH)))
            (and (fx>? dom 0) (fx>=? dom (stamp cal-DAY_OF_WEEK)) (fx>=? dom (stamp cal-DAY_OF_YEAR))
                 (fx>=? dom (stamp cal-WEEK_OF_MONTH)) (fx>=? dom (stamp cal-DAY_OF_WEEK_IN_MONTH))
                 (fx>=? dom (stamp cal-WEEK_OF_YEAR)))))
     (month-day))
    (week-year?
      (let ((start (days-from-civil (vector-ref v cal-WEEK_YEAR) 1 1)) (week (val cal-WEEK_OF_YEAR 1)))
        (if (<= 1 dow 7)
            (nth-week start week dow)
            ;; a number that is no weekday counts on from Monday
            (nth-week start (+ week (inst-floor-div (- dow 1) 7)) (+ 2 (inst-floor-mod (- dow 1) 7))))))
    (else
      (let* ((ds (stamp cal-DAY_OF_WEEK))
             (dom (stamp cal-DAY_OF_MONTH)) (doy (stamp cal-DAY_OF_YEAR))
             (wom0 (stamp cal-WEEK_OF_MONTH)) (dim0 (stamp cal-DAY_OF_WEEK_IN_MONTH)) (woy0 (stamp cal-WEEK_OF_YEAR))
             (set (max dom doy (both wom0 ds) (both dim0 ds) (both woy0 ds)))
             (wom (if (> set 0) (both wom0 ds) wom0))
             (dim (if (> set 0) (both dim0 ds) (max dim0 ds)))
             (woy (if (> set 0) (both woy0 ds) woy0))
             (best (if (> set 0) set (max wom dim woy))))
        (cond
          ((or (= best 0) (= best dom)) (month-day))
          ((or (and (= best wom) (>= wom0 woy0)) (and (= best dim) (>= dim0 woy0)))
           (if (and (= best wom) (or (not (= wom dim)) (>= wom0 dim0)))
               (nth-week (month-start) (val cal-WEEK_OF_MONTH 1) dow)
               (let ((n (val cal-DAY_OF_WEEK_IN_MONTH 1)))
                 (if (>= n 0)
                     (cal-week-on-or-before (+ (month-start) (* 7 n) -1) dow)
                     (cal-week-on-or-before
                       (+ (days-from-month year (+ 1 (val cal-MONTH 0)) 1) (* 7 (+ n 1)) -1) dow)))))
          ((= best doy) (+ (days-from-civil year 1 1) (- (vector-ref v cal-DAY_OF_YEAR) 1)))
          (else (nth-week (days-from-civil year 1 1) (val cal-WEEK_OF_YEAR 1) dow)))))))
(define (cal-resolve-hour v t)
  (let ((hod (vector-ref t cal-HOUR_OF_DAY)) (hour (vector-ref t cal-HOUR)) (ap (vector-ref t cal-AM_PM)))
    (if (and (> hod 0) (or (= hour 0) (= ap 0) (>= hod (max hour ap))))
        (vector-ref v cal-HOUR_OF_DAY)
        (+ (or (vector-ref v cal-HOUR) 0) (* 12 (or (vector-ref v cal-AM_PM) 0))))))
;; The wall clock the fields name, in ms as if it were UTC. WEEK is #(fd md). A
;; count past a long wraps, as Calendar's does.
(define (cal-resolve-local v t week extra-years)
  (let* ((y (+ extra-years (or (vector-ref v cal-YEAR) 1970)))
         (year (if (eqv? 0 (vector-ref v cal-ERA)) (- 1 y) y)))
    (jolt-wrap64
      (+ (* 86400000 (cal-resolve-day v t year (vector-ref week 0) (vector-ref week 1)))
         (* 3600000 (cal-resolve-hour v t))
         (* 60000 (or (vector-ref v cal-MINUTE) 0))
         (* 1000 (or (vector-ref v cal-SECOND) 0))
         (or (vector-ref v cal-MILLISECOND) 0)))))

;; java.util.Calendar / GregorianCalendar: an instant, the zone it is read in, and
;; the fields set since it was last known. Those resolve when the instant or a field
;; is asked for, in whichever zone is current by then and in the order they were set,
;; which is what makes
;;   (doto (GregorianCalendar. y m d h mi s) (.set Calendar/MILLISECOND n)
;;                                           (.setTimeZone tz))
;; mean what it does on the JVM, and MONTH then DATE on a 31st not roll over between.
;; state: #(instant-ms|#f civil|#f TimeZone pending|#f set-zone|#f). The instant or
;; pending is #f, never both. civil is the instant's #(y mo0 d hh mi ss frac) in the
;; zone, filled in on demand. After setTimeZone the JVM's set goes on from the fields
;; of the zone before it, until something reads a field: set-zone is that zone.
;; pending: #(values order next civil), the first two as cal-resolve-day takes them;
;; civil is what the week fields' values are still to be read from, or #f.
(define-jhost-tag-pred (calendar? t) (string=? t "calendar"))
(define cal-default-gregorian-change -12219292800000)
(define (calendar-of-ms ms zone)
  (make-jhost "calendar" (vector (ms->exact ms) #f zone #f #f #t 1 1 cal-default-gregorian-change)))
(define (cal-opt-ref c i dflt)
  (let ((st (jhost-state c))) (if (fx>? (vector-length st) i) (vector-ref st i) dflt)))
(define (cal-opt-set! c i v)
  (let ((st (jhost-state c)))
    (if (fx>? (vector-length st) i)
        (vector-set! st i v)
        (let ((nst (vector (vector-ref st 0) (vector-ref st 1) (vector-ref st 2)
                           (vector-ref st 3) (vector-ref st 4) #t 1 1 cal-default-gregorian-change)))
          (vector-set! nst i v)
          (jhost-state-set! c nst)))))
(define (cal-lenient? c) (cal-opt-ref c 5 #t))
(define (cal-first-dow c) (cal-opt-ref c 6 1))
(define (cal-min-days c) (cal-opt-ref c 7 1))
(define (cal-gregorian-change c) (cal-opt-ref c 8 cal-default-gregorian-change))
(define (cal-zone c) (vector-ref (jhost-state c) 2))
(define (cal-civil ms zone)
  (apply (lambda (y mo d hh mm ss frac dow) (vector y (- mo 1) d hh mm ss frac))
         (inst-fields (+ ms (tz-offset-ms zone ms)))))

;; An image from 0.8.35 or before has #(instant-ms|#f civil|#f zone), one of the two set.
(register-image-read-check! '("calendar")
  (lambda (c)
    (let ((st (jhost-state c)))
      (when (fx=? (vector-length st) 3)
        (let ((ms (vector-ref st 0)) (f (vector-ref st 1)) (zone (vector-ref st 2)))
          (jhost-state-set! c
            (vector (or ms
                        (local->utc zone
                          (+ (* 86400000 (days-from-month (vector-ref f 0) (vector-ref f 1) (vector-ref f 2)))
                             (* 3600000 (vector-ref f 3)) (* 60000 (vector-ref f 4))
                             (* 1000 (vector-ref f 5)) (vector-ref f 6))))
                    #f zone #f #f))))
      #f)))

(define (cal-pending-ms p zone fd md)
  (let* ((v (vector-ref p 0)) (t (vector-ref p 1)) (era (vector-ref v cal-ERA)))
    (unless (memv era '(#f 0 1)) (throw-jvm 'IllegalArgumentException "Invalid era"))
    (let* ((local (cal-resolve-local v t (vector fd md) 0))
           (raw? (> (vector-ref t cal-ZONE_OFFSET) 1)) (dst? (> (vector-ref t cal-DST_OFFSET) 1))
           (ms (local->utc zone local)))
      (if (or raw? dst?)
          (let ((save (tz-save-ms zone ms)))
            (- local
               (if raw? (vector-ref v cal-ZONE_OFFSET) (- (tz-offset-ms zone ms) save))
               (if dst? (vector-ref v cal-DST_OFFSET) save)))
          ms))))
(define (cal-check-strict! p)
  (let ((v (vector-ref p 0)) (t (vector-ref p 1)))
    (define (set? fld) (> (vector-ref t fld) 1))
    (define (chk fld lo hi name)
      (when (set? fld)
        (let ((x (vector-ref v fld)))
          (when (and x (or (< x lo) (> x hi)))
            (throw-jvm 'IllegalArgumentException (string-append name ": " (number->string x)))))))
    (chk cal-ERA 0 1 "ERA")
    (chk cal-MONTH 0 11 "MONTH")
    (chk cal-HOUR_OF_DAY 0 23 "HOUR_OF_DAY")
    (chk cal-HOUR 0 11 "HOUR")
    (chk cal-AM_PM 0 1 "AM_PM")
    (chk cal-MINUTE 0 59 "MINUTE")
    (chk cal-SECOND 0 59 "SECOND")
    (chk cal-MILLISECOND 0 999 "MILLISECOND")
    (when (or (set? cal-DAY_OF_MONTH) (set? cal-MONTH) (set? cal-YEAR))
      (let* ((y (or (vector-ref v cal-YEAR) 1970))
             (m (or (vector-ref v cal-MONTH) 0))
             (d (vector-ref v cal-DAY_OF_MONTH))
             (maxd (days-in-month y m)))
        (when (and d (or (< d 1) (> d maxd)))
          (throw-jvm 'IllegalArgumentException (string-append "DAY_OF_MONTH: " (number->string d))))))))
(define (cal-ms c)
  (let ((st (jhost-state c)))
    (or (vector-ref st 0)
        (begin
          (unless (cal-lenient? c) (cal-check-strict! (vector-ref st 3)))
          (let ((ms (cal-pending-ms (vector-ref st 3) (vector-ref st 2) (cal-first-dow c) (cal-min-days c))))
            (cal-set-ms! c ms)
            ms)))))
(define (cal-set-ms! c ms)
  (let ((st (jhost-state c)))
    (vector-set! st 0 (ms->exact ms)) (vector-set! st 1 #f) (vector-set! st 3 #f) (vector-set! st 4 #f)
    jolt-nil))
;; Reading a field settles the ones set, so a MONTH 13 or DAY_OF_MONTH 32 reads back
;; normalized.
(define (cal-complete! c)                ; -> civil
  (let* ((ms (cal-ms c)) (st (jhost-state c)))
    (vector-set! st 4 #f)
    (or (vector-ref st 1)
        (let ((f (cal-civil ms (vector-ref st 2)))) (vector-set! st 1 f) f))))

(define (civil-day f) (days-from-civil (vector-ref f 0) (+ 1 (vector-ref f 1)) (vector-ref f 2)))
(define (civil-dow f) (+ 1 (inst-floor-mod (+ (civil-day f) 4) 7)))
(define (civil-dow-in-month f) (+ 1 (quotient (- (vector-ref f 2) 1) 7)))
(define (civil-day-of-year f) (+ 1 (- (civil-day f) (days-from-civil (vector-ref f 0) 1 1))))
(define (civil-week-of-year f fd md) (cdr (week-of-year (civil-day f) fd md)))
(define (civil-week-of-month f fd md) (week-of-month (civil-day f) (- (vector-ref f 2) 1) fd md))
(define (civil-year-of-era f) (let ((y (vector-ref f 0))) (if (> y 0) y (- 1 y))))
(define (civil-era f) (if (> (vector-ref f 0) 0) 1 0))

(define (cal-bad-field fld)
  (throw-jvm 'ArrayIndexOutOfBoundsException
             (string-append "Index " (number->string fld) " out of bounds for length 17")))
(define (cal-get c fld)
  (let ((f (cal-complete! c)))
    (cond
      ((= fld cal-YEAR) (civil-year-of-era f))
      ((= fld cal-MONTH) (vector-ref f 1))
      ((= fld cal-DAY_OF_MONTH) (vector-ref f 2))
      ((= fld cal-HOUR_OF_DAY) (vector-ref f 3))
      ((= fld cal-MINUTE) (vector-ref f 4))
      ((= fld cal-SECOND) (vector-ref f 5))
      ((= fld cal-MILLISECOND) (vector-ref f 6))
      ((= fld cal-ERA) (civil-era f))
      ((= fld cal-DAY_OF_WEEK) (civil-dow f))
      ((= fld cal-DAY_OF_YEAR) (civil-day-of-year f))
      ((= fld cal-DAY_OF_WEEK_IN_MONTH) (civil-dow-in-month f))
      ((= fld cal-WEEK_OF_YEAR) (civil-week-of-year f (cal-first-dow c) (cal-min-days c)))
      ((= fld cal-WEEK_OF_MONTH) (civil-week-of-month f (cal-first-dow c) (cal-min-days c)))
      ((= fld cal-AM_PM) (quotient (vector-ref f 3) 12))
      ((= fld cal-HOUR) (modulo (vector-ref f 3) 12))
      ((= fld cal-ZONE_OFFSET)
       (let ((ms (cal-ms c)) (zone (cal-zone c))) (- (tz-offset-ms zone ms) (tz-save-ms zone ms))))
      ((= fld cal-DST_OFFSET) (tz-save-ms (cal-zone c) (cal-ms c)))
      (else (cal-bad-field fld)))))

;; The pending fields to set more in, begun from the instant's.
(define (cal-pending! c)
  (let ((st (jhost-state c)))
    (or (vector-ref st 3)
        (let* ((f (if (vector-ref st 4) (cal-civil (vector-ref st 0) (vector-ref st 4)) (cal-complete! c)))
               (h (vector-ref f 3))
               ;; by field number, ERA to DST_OFFSET and WEEK_YEAR
               (v (vector (civil-era f) (civil-year-of-era f) (vector-ref f 1) #f #f (vector-ref f 2) #f #f #f
                          (quotient h 12) (modulo h 12) h (vector-ref f 4) (vector-ref f 5) (vector-ref f 6)
                          #f #f #f))
               (p (vector v (vector 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 0) 2 f)))
          (vector-set! st 0 #f) (vector-set! st 1 #f) (vector-set! st 3 p) (vector-set! st 4 #f)
          p))))
(define (cal-fill-weeks! p fd md)        ; the week fields, still to be read from the civil
  (let ((v (vector-ref p 0)) (f (vector-ref p 3)))
    (when f
      (vector-set! v cal-DAY_OF_WEEK (civil-dow f))
      (vector-set! v cal-WEEK_OF_YEAR (civil-week-of-year f fd md))
      (vector-set! v cal-WEEK_OF_MONTH (civil-week-of-month f fd md))
      (vector-set! v cal-DAY_OF_WEEK_IN_MONTH (civil-dow-in-month f))
      (vector-set! v cal-DAY_OF_YEAR (civil-day-of-year f))
      (vector-set! p 3 #f))))
(define (cal-put! p fld x fd md)
  (let ((n (vector-ref p 2)))
    ;; only a week or weekday field makes the others of its kind matter
    (when (or (= fld cal-DAY_OF_WEEK) (= fld cal-WEEK_OF_YEAR) (= fld cal-WEEK_OF_MONTH)
              (= fld cal-DAY_OF_WEEK_IN_MONTH))
      (cal-fill-weeks! p fd md))
    (vector-set! (vector-ref p 0) fld x)
    (vector-set! (vector-ref p 1) fld n)
    (vector-set! p 2 (+ n 1))))
(define (cal-set! c fld x)
  (unless (<= 0 fld cal-DST_OFFSET) (cal-bad-field fld))
  (cal-put! (cal-pending! c) fld x (cal-first-dow c) (cal-min-days c)))
;; clear: a field is unset, or all of them, which leaves the start of 1970 on the
;; zone's clock. Any other day field left decides the day once DAY_OF_MONTH is gone.
(define cal-clear!
  (case-lambda
    ((c)
     (let ((st (jhost-state c)))
       (vector-set! st 0 #f) (vector-set! st 1 #f) (vector-set! st 4 #f)
       (vector-set! st 3 (vector (make-vector 18 #f) (make-vector 18 0) 2 #f))
       jolt-nil))
    ((c fld)
     (let ((fld (jnum->exact fld)))
       (unless (<= 0 fld cal-DST_OFFSET) (cal-bad-field fld))
       (let ((p (cal-pending! c)))
         (cal-fill-weeks! p (cal-first-dow c) (cal-min-days c))
         (vector-set! (vector-ref p 0) fld #f)
         (vector-set! (vector-ref p 1) fld 0)
         jolt-nil)))))
(define (cal-clone c)
  (let* ((st (vector-copy (jhost-state c))) (p (vector-ref st 3)))
    (when p
      (vector-set! st 3 (vector (vector-copy (vector-ref p 0)) (vector-copy (vector-ref p 1))
                                (vector-ref p 2) (vector-ref p 3))))
    (make-jhost "calendar" st)))

;; add moves YEAR and MONTH in calendar steps, clamping the day (Jan 31 plus one
;; month is Feb 28); day-scale fields keep the wall-clock time and shift the date;
;; time-scale fields add real elapsed time, as on the JVM.
(define (cal-add-months! c n)
  (let* ((f (cal-complete! c)) (y0 (vector-ref f 0))
         (tot (+ (* 12 y0) (vector-ref f 1) n))
         (y (inst-floor-div tot 12)))
    (unless (= y y0)
      (cal-set! c cal-YEAR (if (> y 0) y (- 1 y)))
      (cal-set! c cal-ERA (if (> y 0) 1 0)))
    (cal-set-month! c y (inst-floor-mod tot 12) (vector-ref f 2))))
(define (cal-set-month! c y mo0 d)       ; D is the day the month is to keep if it has it
  (cal-set! c cal-MONTH mo0)
  (let ((days (days-in-month y mo0)))
    (when (> d days) (cal-set! c cal-DAY_OF_MONTH days))))
(define (cal-add-wall-ms! c n)
  (let* ((zone (cal-zone c)) (ms0 (cal-ms c)) (off0 (tz-offset-ms zone ms0))
         (ms (+ ms0 n)) (moved (- off0 (tz-offset-ms zone ms))))
    (cal-set-ms! c
      (if (= moved 0)
          ms
          ;; the offset is another one there: keep the reading, unless that takes
          ;; the date with it
          (let* ((ms2 (+ ms moved)) (day (lambda (local) (inst-floor-div local 86400000))))
            (if (= (day (+ ms2 (tz-offset-ms zone ms2))) (day (+ ms off0))) ms2 ms))))))
(define (cal-add! c fld amount)
  (define (elapsed unit) (cal-set-ms! c (+ (cal-ms c) (* unit amount))))
  (unless (= amount 0)
    (cond
      ((= fld cal-MONTH) (cal-add-months! c amount))
      ((= fld cal-YEAR) (cal-add-months! c (* 12 amount)))
      ((= fld cal-ERA) (cal-set! c cal-ERA (max 0 (min 1 (+ amount (civil-era (cal-complete! c)))))))
      ((or (= fld cal-DAY_OF_MONTH) (= fld cal-DAY_OF_YEAR) (= fld cal-DAY_OF_WEEK))
       (cal-add-wall-ms! c (* 86400000 amount)))
      ((or (= fld cal-WEEK_OF_YEAR) (= fld cal-WEEK_OF_MONTH) (= fld cal-DAY_OF_WEEK_IN_MONTH))
       (cal-add-wall-ms! c (* 604800000 amount)))
      ((= fld cal-AM_PM) (cal-add-wall-ms! c (* 43200000 amount)))
      ((or (= fld cal-HOUR_OF_DAY) (= fld cal-HOUR)) (elapsed 3600000))
      ((= fld cal-MINUTE) (elapsed 60000))
      ((= fld cal-SECOND) (elapsed 1000))
      ((= fld cal-MILLISECOND) (elapsed 1))
      (else (throw-jvm 'IllegalArgumentException jolt-nil))))
  jolt-nil)

;; What a field can be: getMinimum, getMaximum, getGreatestMinimum, getLeastMaximum.
(define cal-minima '#(0 1 0 1 0 1 1 1 1 0 0 0 0 0 0 -46800000 0))
(define cal-maxima '#(1 292278994 11 53 6 31 366 7 6 1 11 23 59 59 999 50400000 7200000))
(define cal-least-maxima '#(1 292269054 11 52 4 28 365 7 4 1 11 23 59 59 999 50400000 7200000))
(define (cal-bound table)
  (lambda (c fld)
    (let ((fld (jnum->exact fld)))
      (if (<= 0 fld cal-DST_OFFSET) (vector-ref table fld) (cal-bad-field fld)))))
;; The civil a question about the date goes by. It leaves the fields set so far as they
;; are, where get resolves them.
(define (cal-civil-asked c)
  (let ((st (jhost-state c)))
    (cal-complete! (if (and (vector-ref st 0) (not (vector-ref st 4))) c (cal-clone c)))))
(define (civil-week-year f fd md) (car (week-of-year (civil-day f) fd md)))
(define (weeks-in-year y fd md)
  (quotient (- (week-one (days-from-civil (+ y 1) 1 1) fd md) (week-one (days-from-civil y 1 1) fd md)) 7))
;; The largest year a long's milliseconds reach, one less from later in a year than that.
(define (cal-last-year f zone)
  (let* ((after-ce? (> (vector-ref f 0) 0))
         (end (cal-civil (if after-ce? 9223372036854775807 -9223372036854775808) zone))
         (into (lambda (f) (+ (* 86400000 (civil-day-of-year f)) (civil-ms-of-day f)))))
    (- (civil-year-of-era end)
       (if ((if after-ce? > <) (into f) (into end)) 1 0))))
(define (civil-ms-of-day f)
  (+ (* 3600000 (vector-ref f 3)) (* 60000 (vector-ref f 4)) (* 1000 (vector-ref f 5)) (vector-ref f 6)))
(define (cal-actual-maximum c fld)
  (let* ((f (cal-civil-asked c)) (y (vector-ref f 0)) (d (vector-ref f 2)) (days (days-in-month y (vector-ref f 1)))
         (fd (cal-first-dow c)) (md (cal-min-days c)))
    (cond
      ((= fld cal-DAY_OF_MONTH) days)
      ((= fld cal-DAY_OF_YEAR) (days-in-year y))
      ((= fld cal-WEEK_OF_YEAR) (weeks-in-year y fd md))
      ((= fld cal-WEEK_OF_MONTH) (week-of-month (+ (- (civil-day f) d) days) (- days 1) fd md))
      ((= fld cal-DAY_OF_WEEK_IN_MONTH) (+ 1 (quotient (- days 1 (modulo (- d 1) 7)) 7)))
      ((= fld cal-YEAR) (cal-last-year f (cal-zone c)))
      ((<= 0 fld cal-DST_OFFSET) (vector-ref cal-maxima fld))
      (else (throw-jvm 'ArrayIndexOutOfBoundsException
                       (string-append "Array index out of range: " (number->string fld)))))))
(define (cal-weeks-in-week-year c)
  (let ((fd (cal-first-dow c)) (md (cal-min-days c)))
    (weeks-in-year (civil-week-year (cal-civil-asked c) fd md) fd md)))
(define (cal-set-week-date! c week-year week dow)
  (unless (<= 1 dow 7)
    (throw-jvm 'IllegalArgumentException (string-append "invalid dayOfWeek: " (number->string dow))))
  (let ((y (if (= 0 (civil-era (cal-complete! c))) (- 1 week-year) week-year))
        (fd (cal-first-dow c)) (md (cal-min-days c)))
    (cal-set-day! c (+ (week-one (days-from-civil y 1 1) fd md) (* 7 (- week 1)) (inst-floor-mod (- dow fd) 7)))
    (cal-complete! c)
    jolt-nil))
(define (cal-set-day! c day)
  (let ((f (cal-civil (* 86400000 day) (timezone-of "UTC"))))
    (cal-set! c cal-ERA (civil-era f))
    (cal-set! c cal-YEAR (civil-year-of-era f))
    (cal-set! c cal-MONTH (vector-ref f 1))
    (cal-set! c cal-DAY_OF_MONTH (vector-ref f 2))))

;; roll moves a field round within its range and leaves the larger ones alone.
(define (cal-rolled x n lo hi) (+ lo (inst-floor-mod (- (+ x n) lo) (+ 1 (- hi lo)))))
(define (cal-roll! c fld n)
  (unless (= n 0)
    (unless (<= 0 fld cal-MILLISECOND) (throw-jvm 'IllegalArgumentException jolt-nil))
    (let* ((f (cal-complete! c)) (now (cal-get c fld)))
      (cond
        ((= fld cal-MONTH) (cal-set-month! c (vector-ref f 0) (cal-rolled now n 0 11) (vector-ref f 2)))
        ((or (= fld cal-HOUR) (= fld cal-HOUR_OF_DAY)) (cal-roll-hour! c f now n (if (= fld cal-HOUR) 12 24)))
        ((= fld cal-WEEK_OF_YEAR) (cal-roll-week-of-year! c f now n))
        ((= fld cal-WEEK_OF_MONTH) (cal-roll-week-of-month! c f now n))
        ((= fld cal-DAY_OF_WEEK) (cal-roll-weekday! c f now n))
        (else
          (when (= fld cal-DAY_OF_WEEK_IN_MONTH) (cal-set! c cal-DAY_OF_WEEK (civil-dow f)))
          (cal-set! c fld
            (cal-rolled now n (if (= fld cal-ERA) 0 (vector-ref cal-minima fld))
                        (if (or (= fld cal-DAY_OF_MONTH) (= fld cal-DAY_OF_YEAR) (= fld cal-DAY_OF_WEEK_IN_MONTH))
                            (cal-actual-maximum c fld)
                            (vector-ref cal-maxima fld))))))))
  jolt-nil)
;; An hour that reads as the one before it, for a change of the clocks or a whole
;; round, goes one further.
(define (cal-roll-hour! c f now n hours)
  (let* ((zone (cal-zone c)) (was (vector-ref f 3)) (noon (if (and (= hours 12) (>= was 12)) 12 0)))
    (define (at f h)
      (local->utc zone (+ (* 86400000 (civil-day f)) (* 3600000 (+ noon h)) (modulo (civil-ms-of-day f) 3600000))))
    (let* ((h (cal-rolled now n 0 (- hours 1))) (ms (at f h)) (then (cal-civil ms zone)))
      (cal-set-ms! c (if (= was (vector-ref then 3))
                         (at then (cal-rolled h (if (> n 0) 1 -1) 0 (- hours 1)))
                         ms)))))
(define (cal-roll-week-of-year! c f week n)
  (let* ((fd (cal-first-dow c)) (md (cal-min-days c))
         (y (vector-ref f 0)) (day (civil-day f)) (weeks (weeks-in-year y fd md)))
    (define (this-year? day) (= y (car (inst-fields (* 86400000 day)))))
    (cal-set! c cal-DAY_OF_WEEK (civil-dow f))
    (cal-set! c cal-WEEK_OF_YEAR
      (cond
        ;; the last days of December can be in week 1 of the next year: go from the last
        ;; week of this one, and forward past its week 1 if that has not got this weekday
        ((> (civil-week-year f fd md) y)
         (let ((to (cal-rolled weeks (if (< n 0) (+ n 1) n) 1 weeks)))
           (if (and (= to 1) (> n 0) (not (this-year? (- day (* 7 weeks))))) 2 to)))
        ((< 1 (+ week n) weeks) (+ week n))
        ;; the first and the last week count if they have this weekday within the year
        (else (cal-rolled week n (if (this-year? (- day (* 7 (- week 1)))) 1 2)
                          (if (this-year? (+ day (* 7 (- weeks week)))) weeks (- weeks 1))))))))
(define (cal-roll-week-of-month! c f week n)
  (let* ((fd (cal-first-dow c)) (md (cal-min-days c))
         (d (vector-ref f 2)) (first (- (civil-day f) (- d 1))) (days (days-in-month (vector-ref f 0) (vector-ref f 1)))
         (week (cal-rolled week n 1 (cal-actual-maximum c cal-WEEK_OF_MONTH)))
         (day (+ (week-one first fd md) (* 7 (- week 1)) (inst-floor-mod (- (civil-dow f) fd) 7))))
    (cal-set! c cal-DAY_OF_MONTH (max 1 (min days (+ 1 (- day first)))))))
(define (cal-roll-weekday! c f dow n)
  (let* ((fd (cal-first-dow c)) (md (cal-min-days c))
         (week (civil-week-of-year f fd md)) (to (cal-rolled dow n 1 7)))
    (cond ((< 1 week 52) (cal-set! c cal-WEEK_OF_YEAR week) (cal-set! c cal-DAY_OF_WEEK to))
          ((not (= to dow))
           (cal-set-day! c (+ (civil-day f)
                              (- (inst-floor-mod (- to fd) 7) (inst-floor-mod (- dow fd) 7))))))))

;; Calendar.equals: the same instant, zone and calendar rules. compareTo is by the instant.
(define (cal=? a b)
  (and (calendar? a) (calendar? b)
       (= (cal-ms a) (cal-ms b))
       (tz=? (cal-zone a) (cal-zone b))
       (eq? (cal-lenient? a) (cal-lenient? b))
       (= (cal-first-dow a) (cal-first-dow b))
       (= (cal-min-days a) (cal-min-days b))
       (= (cal-gregorian-change a) (cal-gregorian-change b))))
(define (cal-hash c)
  (int32-low (bitwise-xor (date-hashcode (cal-ms c))
                          (tz-hash (cal-zone c))
                          (if (cal-lenient? c) 1 0)
                          (ash (cal-first-dow c) 1)
                          (ash (cal-min-days c) 4))))
(define (cal-compare a b) (date-ms-compare (cal-ms a) (cal-ms b)))
(register-eq-arm! (lambda (a b) (or (calendar? a) (calendar? b))) cal=?)
(register-hash-arm! calendar? cal-hash)
(register-compare-arm! (lambda (a b) (and (calendar? a) (calendar? b))) cal-compare)
;; clojure.instant prints a Calendar on its own zone's clock, with the offset.
(register-pr-arm! calendar?
  (lambda (c)
    (let* ((ms (cal-ms c)) (off (tz-offset-ms (cal-zone c) ms)) (s (inst-rfc3339 (make-jinst (+ ms off)))))
      (string-append "#inst \"" (substring s 0 (- (string-length s) 6))
                     (offset-string (quotient off 1000) 'iso-hcm) "\""))))

(define (cal-display-names-alist field style locale)
  (when (jolt-nil? locale) (throw-jvm 'NullPointerException jolt-nil))
  (let ((fld (jnum->exact field)) (st (jnum->exact style)))
    (unless (<= 0 fld cal-DST_OFFSET)
      (throw-jvm 'IllegalArgumentException (string-append "Invalid field: " (number->string fld))))
    (unless (memv st '(0 1 2 4 32769 32770 32772))
      (throw-jvm 'IllegalArgumentException (string-append "Invalid style: " (number->string st))))
    (let* ((dn (date-names-for (jolt-locale-key locale)))
           (long? (or (= st 2) (= st 32770)))
           (stand? (or (= st 32769) (= st 32770) (= st 32772))))
      (cond
        ((= fld cal-MONTH)
         (let ((vec (vector-ref dn (cond ((and stand? long?) 5) (stand? 6) (long? 0) (else 1)))))
           (let loop ((i 0) (acc '()))
             (if (= i 12) (reverse acc) (loop (+ i 1) (cons (cons (vector-ref vec i) i) acc))))))
        ((= fld cal-DAY_OF_WEEK)
         ;; date-names days are Monday-first (0=Mon..6=Sun); Calendar DAY_OF_WEEK is 1=Sun..7=Sat
         (let ((vec (vector-ref dn (if long? 2 3))))
           (let loop ((dow 1) (acc '()))
             (if (> dow 7) (reverse acc)
                 (loop (+ dow 1) (cons (cons (vector-ref vec (modulo (+ dow 5) 7)) dow) acc))))))
        ((= fld cal-AM_PM)
         (let ((vec (vector-ref dn 4)))
           (list (cons (vector-ref vec 0) 0) (cons (vector-ref vec 1) 1))))
        ((= fld cal-ERA)
         (let ((vec (vector-ref dn 7)))
           (list (cons (vector-ref vec 0) 0) (cons (vector-ref vec 1) 1))))
        (else #f)))))
(define (cal-get-display-name self field style locale)
  (let ((st (jnum->exact style)))
    (when (= st 0) (throw-jvm 'IllegalArgumentException "ALL_STYLES not valid for getDisplayName"))
    (let ((pairs (cal-display-names-alist field st locale)))
      (if (not pairs)
          jolt-nil
          (let* ((val (cal-get self (jnum->exact field)))
                 (hit (find (lambda (p) (= (cdr p) val)) pairs)))
            (if hit (car hit) jolt-nil))))))
(define (cal-get-display-names self field style locale)
  (let ((st (jnum->exact style)))
    (let ((pairs (if (= st 0)
                     (let ((s1 (cal-display-names-alist field 1 locale))
                           (s2 (cal-display-names-alist field 2 locale)))
                       (and s1 (append s1 (or s2 '()))))
                     (cal-display-names-alist field st locale))))
      (if (not pairs)
          jolt-nil
          (let ((m (host-new "java.util.HashMap")))
            (for-each (lambda (p) (record-method-dispatch m "put" (list->cseq (list (car p) (->num (cdr p))))))
                      pairs)
            m)))))

(register-host-methods! "calendar"
  (list (cons "setTime" (lambda (self d) (cal-set-ms! self (ms-of d))))
        (cons "getTime" (lambda (self) (make-jinst (cal-ms self))))
        (cons "getTimeInMillis" (lambda (self) (cal-ms self)))
        (cons "setTimeInMillis" (lambda (self ms) (cal-set-ms! self ms)))
        (cons "getTimeZone" (lambda (self) (cal-zone self)))
        (cons "setTimeZone"
              (lambda (self tz)
                (let ((st (jhost-state self)))
                  (when (vector-ref st 0)
                    (unless (vector-ref st 4) (vector-set! st 4 (vector-ref st 2)))
                    (vector-set! st 1 #f))
                  (vector-set! st 2 (if (timezone? tz) tz (timezone-of (jolt-str-render-one tz)))))
                jolt-nil))
        (cons "set"
              (lambda (self . a)
                (let ((v (map jnum->exact a)))
                  (case (length v)
                    ((2) (cal-set! self (car v) (cadr v)))
                    ;; the multi-field arities set only the fields they name:
                    ;; the JVM leaves the rest, MILLISECOND included, alone
                    ((3 5 6)
                     (for-each (lambda (fld x) (cal-set! self fld x))
                               (list-head (list cal-YEAR cal-MONTH cal-DAY_OF_MONTH
                                                cal-HOUR_OF_DAY cal-MINUTE cal-SECOND)
                                          (length v))
                               v))
                    (else (throw-jvm (quote IllegalArgumentException)
                                     "No matching method set for calendar")))
                  jolt-nil)))
        (cons "get" (lambda (self field) (cal-get self (jnum->exact field))))
        (cons "add" (lambda (self field amount) (cal-add! self (jnum->exact field) (jnum->exact amount))))
        ;; roll(int, int) and roll(int, boolean)
        (cons "roll" (lambda (self field amount)
                       (cal-roll! self (jnum->exact field) (if (boolean? amount) (if amount 1 -1) (jnum->exact amount)))))
        (cons "clear" cal-clear!)
        (cons "clone" cal-clone)
        (cons "toInstant" (lambda (self) (mk-instant (cal-ms self))))
        (cons "getMinimum" (cal-bound cal-minima))
        (cons "getMaximum" (cal-bound cal-maxima))
        (cons "getGreatestMinimum" (cal-bound cal-minima))
        (cons "getLeastMaximum" (cal-bound cal-least-maxima))
        (cons "getActualMinimum" (cal-bound cal-minima))
        (cons "getActualMaximum" (lambda (self field) (cal-actual-maximum self (jnum->exact field))))
        (cons "isSet" (lambda (self field)
                        (let ((fld (jnum->exact field)))
                          (unless (<= 0 fld cal-DST_OFFSET) (cal-bad-field fld))
                          (let ((st (jhost-state self)))
                            (if (vector-ref st 0)
                                #t
                                (let ((p (vector-ref st 3)))
                                  (and p (vector-ref (vector-ref p 0) fld) #t)))))))
        (cons "isLeapYear" (lambda (self y) (= 366 (days-in-year (jnum->exact y)))))
        (cons "getFirstDayOfWeek" cal-first-dow)
        (cons "setFirstDayOfWeek" (lambda (self d) (cal-opt-set! self 6 (jolt-box-int d)) jolt-nil))
        (cons "getMinimalDaysInFirstWeek" cal-min-days)
        (cons "setMinimalDaysInFirstWeek" (lambda (self d) (cal-opt-set! self 7 (jolt-box-int d)) jolt-nil))
        (cons "getGregorianChange" (lambda (self) (make-jinst (cal-gregorian-change self))))
        (cons "setGregorianChange" (lambda (self d) (cal-opt-set! self 8 (ms->exact (ms-of d))) jolt-nil))
        (cons "getDisplayName" cal-get-display-name)
        (cons "getDisplayNames" cal-get-display-names)
        (cons "toZonedDateTime"
              (lambda (self)
                (host-static-call "java.time.ZonedDateTime" "ofInstant"
                  (mk-instant (cal-ms self))
                  (record-method-dispatch (cal-zone self) "toZoneId" jolt-nil))))
        (cons "getWeekYear" (lambda (self) (civil-week-year (cal-complete! self) (cal-first-dow self) (cal-min-days self))))
        (cons "getWeeksInWeekYear" cal-weeks-in-week-year)
        (cons "isWeekDateSupported" (lambda (self) #t))
        (cons "setWeekDate" (lambda (self y week dow) (cal-set-week-date! self (jnum->exact y) (jnum->exact week) (jnum->exact dow))))
        (cons "getCalendarType" (lambda (self) "gregory"))
        (cons "isLenient" cal-lenient?)
        (cons "setLenient" (lambda (self b) (cal-opt-set! self 5 (if (jolt-truthy? b) #t #f)) jolt-nil))
        (cons "equals" cal=?)
        (cons "hashCode" cal-hash)
        (cons "compareTo" (lambda (self o)
                            (if (calendar? o) (cal-compare self o) (jolt-cast-throw o "java.util.Calendar"))))
        ;; false for anything but a Calendar
        (cons "before" (lambda (self o) (and (calendar? o) (< (cal-ms self) (cal-ms o)))))
        (cons "after" (lambda (self o) (and (calendar? o) (> (cal-ms self) (cal-ms o)))))))

(define (calendar-arg-zone args)
  (or (let loop ((a args)) (cond ((null? a) #f) ((timezone? (car a)) (car a)) (else (loop (cdr a)))))
      (default-timezone)))

;; GregorianCalendar(): now. (y month day [hour minute [second]]): those fields set in
;; the default zone. A TimeZone argument sets the zone; a Locale argument is accepted
;; and ignored: jolt has the one calendar system.
(define (gregorian-calendar-ctor . args)
  (if (and (pair? args) (number? (car args)))
      (let ((n (length args)))
        (when (< n 3)
          (throw-jvm (quote IllegalArgumentException)
                     "No matching ctor found for class GregorianCalendar"))
        (let* ((at (lambda (i) (if (> n i) (jnum->exact (list-ref args i)) 0)))
               (h (at 3)) (pm? (<= 12 h 23)))
          ;; by field number, as cal-pending! has them. HOUR and AM_PM go with the hour,
          ;; so setting one of them later counts
          (make-jhost "calendar"
            (vector #f #f (calendar-arg-zone '())
              (vector (vector #f (at 0) (at 1) #f #f (at 2) #f #f #f
                              (if pm? 1 0) (if pm? (- h 12) h) h (at 4) (at 5) #f #f #f #f)
                      (vector 0 2 3 0 0 4 0 0 0 1 1 5 6 7 0 0 0 0) 8 #f)
              #f))))
      (calendar-of-ms (now-ms) (calendar-arg-zone args))))

(register-class-ctor! "GregorianCalendar" gregorian-calendar-ctor)
(register-class-ctor! "java.util.GregorianCalendar" gregorian-calendar-ctor)

(define calendar-statics
  (list (cons "getInstance" (lambda args (calendar-of-ms (now-ms) (calendar-arg-zone args))))
        (cons "ERA" cal-ERA) (cons "YEAR" cal-YEAR) (cons "MONTH" cal-MONTH)
        (cons "WEEK_OF_YEAR" cal-WEEK_OF_YEAR) (cons "WEEK_OF_MONTH" cal-WEEK_OF_MONTH)
        (cons "DATE" cal-DAY_OF_MONTH) (cons "DAY_OF_MONTH" cal-DAY_OF_MONTH)
        (cons "DAY_OF_YEAR" cal-DAY_OF_YEAR) (cons "DAY_OF_WEEK" cal-DAY_OF_WEEK)
        (cons "DAY_OF_WEEK_IN_MONTH" cal-DAY_OF_WEEK_IN_MONTH)
        (cons "AM_PM" cal-AM_PM) (cons "HOUR" cal-HOUR)
        (cons "HOUR_OF_DAY" cal-HOUR_OF_DAY) (cons "MINUTE" cal-MINUTE)
        (cons "SECOND" cal-SECOND) (cons "MILLISECOND" cal-MILLISECOND)
        (cons "ZONE_OFFSET" cal-ZONE_OFFSET) (cons "DST_OFFSET" cal-DST_OFFSET)
        (cons "AM" 0) (cons "PM" 1)
        (cons "JANUARY" 0) (cons "FEBRUARY" 1) (cons "MARCH" 2) (cons "APRIL" 3)
        (cons "MAY" 4) (cons "JUNE" 5) (cons "JULY" 6) (cons "AUGUST" 7)
        (cons "SEPTEMBER" 8) (cons "OCTOBER" 9) (cons "NOVEMBER" 10) (cons "DECEMBER" 11)
        (cons "SUNDAY" 1) (cons "MONDAY" 2) (cons "TUESDAY" 3) (cons "WEDNESDAY" 4)
        (cons "THURSDAY" 5) (cons "FRIDAY" 6) (cons "SATURDAY" 7)
        (cons "ALL_STYLES" 0) (cons "SHORT" 1) (cons "LONG" 2)
        (cons "SHORT_FORMAT" 1) (cons "LONG_FORMAT" 2) (cons "NARROW_FORMAT" 4)
        (cons "SHORT_STANDALONE" 32769) (cons "LONG_STANDALONE" 32770) (cons "NARROW_STANDALONE" 32772)))
(register-class-statics! "Calendar" calendar-statics)
(register-class-statics! "java.util.Calendar" calendar-statics)
;; GregorianCalendar inherits Calendar's constants and adds the era ones.
(define gregorian-statics (append (list (cons "AD" 1) (cons "BC" 0)) calendar-statics))
(register-class-statics! "GregorianCalendar" gregorian-statics)
(register-class-statics! "java.util.GregorianCalendar" gregorian-statics)

;; The month and day names java.text.SimpleDateFormat (java/simple-date-format.ss)
;; and Formatter's %t conversions render.
;;
;; Month and day names are per-locale CLDR data core does not carry beyond the
;; ROOT locale, declared as an extension point. :fallback is :default, NOT
;; :strict (the opposite of ::currency-data): the JVM's own contract for an
;; unknown locale is "fall back to ROOT", so the :default mechanism reproduces
;; it exactly, and a locale passed for a purely numeric pattern still gets an
;; answer instead of a raise. ROOT's wide names ARE the abbreviated forms (the
;; JVM renders "Mar" for MMMM at ROOT — verified, not a bug). jolt-lang/time
;; owns java.util.Locale and registers the rest (RFC 0008).
;;
;; The key is a locale ID STRING, not a Locale: core has no Locale class, and
;; rendering the argument through jolt-str-render-one reaches the library's
;; Locale (registered with a :str yielding its id) without core naming the class.
(define sdf-root-months (vector "Jan" "Feb" "Mar" "Apr" "May" "Jun"
                                "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"))
(define sdf-root-days (vector "Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))  ; Monday-first, CLDR order
(define sdf-root-am-pm (vector "AM" "PM"))
(define sdf-root-eras (vector "BCE" "CE"))
(define sdf-root-week (vector 1 1))       ; weeks start on Sunday, and any is a first one
(let ((kw (lambda (n) (keyword #f n))))
  (jolt-register-extension-point! (kw "date-names")
    (jolt-hash-map
      (kw "key") (kw "string")
      (kw "root") ""
      ;; the narrow and standalone forms (TextStyle's NARROW and *_STANDALONE)
      ;; are optional: no default, so a provider without them reads its own
      ;; format forms (java.time's getDisplayName, java/../enums.clj)
      (kw "fields") (jolt-hash-map (kw "months") (kw "any")
                                   (kw "months-short") (kw "any")
                                   (kw "days") (kw "any")
                                   (kw "days-short") (kw "any")
                                   (kw "months-narrow") (kw "any")
                                   (kw "days-narrow") (kw "any")
                                   (kw "months-standalone") (kw "any")
                                   (kw "months-short-standalone") (kw "any")
                                   (kw "days-standalone") (kw "any")
                                   (kw "days-short-standalone") (kw "any")
                                   ;; [AM PM], [BC AD], and [first-day-of-week
                                   ;; minimal-days] with 1 for Sunday
                                   (kw "am-pm") (kw "any")
                                   (kw "eras") (kw "any")
                                   (kw "week") (kw "any"))
      (kw "default") (jolt-hash-map (kw "months") (apply jolt-vector (vector->list sdf-root-months))
                                    (kw "months-short") (apply jolt-vector (vector->list sdf-root-months))
                                    (kw "days") (apply jolt-vector (vector->list sdf-root-days))
                                    (kw "days-short") (apply jolt-vector (vector->list sdf-root-days))
                                    ;; nil: no narrow or standalone table, the
                                    ;; reader derives from the format forms
                                    (kw "months-narrow") jolt-nil (kw "days-narrow") jolt-nil
                                    (kw "months-standalone") jolt-nil (kw "months-short-standalone") jolt-nil
                                    (kw "days-standalone") jolt-nil (kw "days-short-standalone") jolt-nil
                                    (kw "am-pm") jolt-nil (kw "eras") jolt-nil (kw "week") jolt-nil)
      (kw "fallback") (kw "default")
      (kw "parent") "-"
      (kw "hint") "The jolt-lang/time library carries per-locale month and day names.")))

;; :field-names — ChronoField.getDisplayName(locale): the names CLDR gives the
;; fields it names (DAY_OF_WEEK, MONTH_OF_YEAR, …), keyed by the field's constant
;; name. A field with no entry is its toString in every locale. ROOT names six.
(let ((kw (lambda (n) (keyword #f n))))
  (jolt-register-extension-point! (kw "field-names")
    (jolt-hash-map
      (kw "key") (kw "string")
      (kw "root") ""
      (kw "fields") (jolt-hash-map (kw "names") (kw "any"))
      (kw "default") (jolt-hash-map (kw "names")
                       (jolt-hash-map "SECOND_OF_MINUTE" "Second" "MINUTE_OF_HOUR" "Minute" "HOUR_OF_DAY" "Hour"
                                      "AMPM_OF_DAY" "Dayperiod" "DAY_OF_WEEK" "Day of the Week" "MONTH_OF_YEAR" "Month"))
      (kw "fallback") (kw "default")
      (kw "parent") "-"
      (kw "hint") "The jolt-lang/time library carries per-locale field names.")))

;; Project the point's map for a locale id to the names vector the renderers index:
;; #(months months-short days days-short am-pm months-standalone
;; months-short-standalone eras root? week), days Monday-first (CLDR order). A field
;; a provider set to nil (the field type is :any, so it can) falls back to ROOT's,
;; and a standalone one to the format form.
;; The locales asked for lately, each (locale . names), and the extension epoch
;; they were read at: one immutable value replaced whole.
(define date-names-cache (cons -1 '()))
(define (date-names-for loc)              ; loc: a locale id, or #f for none given
  (let* ((c date-names-cache) (epoch extension-epoch-n)
         (l (if (eqv? (car c) epoch) (cdr c) '()))
         (hit (assoc loc l)))
    (if hit
        (cdr hit)
        (let ((names (sdf-date-names (or loc ""))))
          (set! date-names-cache (jolt-published (cons epoch (cons (cons loc names) (if (> (length l) 20) '() l)))))
          names))))
(define (sdf-date-names id)
  (let* ((data (jolt-extension-value (keyword #f "date-names") id))
         (f (lambda (name default)
              (let* ((v (jolt-get-dispatch data (keyword #f name) jolt-nil))
                     (s (if (jolt-nil? v) jolt-nil (jolt-seq v))))
                (if (jolt-nil? s) default (list->vector (seq->list s))))))
         (months (f "months" sdf-root-months)) (months-short (f "months-short" sdf-root-months)))
    (vector months months-short (f "days" sdf-root-days) (f "days-short" sdf-root-days)
            (f "am-pm" sdf-root-am-pm)
            (f "months-standalone" months) (f "months-short-standalone" months-short)
            (f "eras" sdf-root-eras)
            (equal? months sdf-root-months)
            (f "week" sdf-root-week))))

;; --- %t / %T: java.util.Formatter's date-time conversions --------------------
;; natives-format.ss owns the format grammar; it scans %t<sub>, hands the
;; sub-conversion char and the argument here through set-format-datetime!, and
;; pads what comes back. This file owns everything a date-time rendering needs
;; and natives-format.ss (loaded long before it) has no way to reach: the
;; epoch-ms projection off a Date / Calendar / long, the machine's default zone,
;; and the month and day names.
;;
;; The JVM reads the fields ON A ZONE — a Calendar's own, the machine's default
;; for a Date / #inst / epoch-ms long — and so does this. The names are ROOT's
;; (core carries no java.util.Locale; that is the jolt-lang/time library, RFC
;; 0008), the same choice and the same documented divergence from a
;; machine-locale JVM that SimpleDateFormat's name directives make.
;;
;; Every field renders in LOWER case and natives-format.ss upcases the whole
;; result for %T. The one exception the JVM itself makes is %tr's am/pm marker,
;; which is upper case under %t too.
(define (fmt-dt-pad n w)                 ; n zero-padded to w digits
  (let ((s (number->string n)))
    (string-append (make-string (max 0 (- w (string-length s))) #\0) s)))
;; The date-time argument types the JVM takes are Long, Date, Calendar and
;; TemporalAccessor; here they are exactly what ms-of projects (a #inst /
;; java.util.Date, a Calendar, a java.sql.Date / Timestamp, a long). Anything
;; else is the IllegalFormatConversionException the JVM gives, naming the
;; SUB-conversion ("F != java.lang.String") as the JVM does — including a
;; java.time value, which the JVM's TemporalAccessor arm accepts for a
;; LocalDate / ZonedDateTime. Core does not carry java.time (RFC 0008: it is the
;; jolt-lang/time base), so it has nothing to project one from; the refusal is
;; the honest answer until the library registers a projection. jolt-0la
(define (fmt-dt-ms+zone a)               ; -> (values ms zone) | (values #f #f)
  (cond ((and (jhost? a) (string=? (jhost-tag a) "calendar")) (values (cal-ms a) (cal-zone a)))
        ((and (fmt-integer? a) (<= -9223372036854775808 a 9223372036854775807))
         (values a (default-timezone)))
        ((jinst? a) (values (ms->exact (jinst-ms a)) (default-timezone)))
        ((sql-date-or-time? a)
         (values (ms->exact (vector-ref (jhost-state a) 0)) (default-timezone)))
        (else (values #f #f))))
;; One field of a broken-down time. The composite conversions (%tR %tT %tr %tD
;; %tF %tc) are spelled out of the simple ones, as java.util.Formatter spells
;; them. #f for a sub-conversion that is not one of Java's — the caller turns
;; that into UnknownFormatConversionException, which needs the %t / %T it saw.
(define (fmt-dt-field sub y mo d hh mi se frac dow-mon h12 off-s ms zone names)
  (define (self c) (fmt-dt-field c y mo d hh mi se frac dow-mon h12 off-s ms zone names))
  (case sub
    ((#\H) (fmt-dt-pad hh 2))
    ((#\I) (fmt-dt-pad h12 2))
    ((#\k) (number->string hh))
    ((#\l) (number->string h12))
    ((#\M) (fmt-dt-pad mi 2))
    ((#\S) (fmt-dt-pad se 2))
    ((#\L) (fmt-dt-pad frac 3))
    ((#\N) (fmt-dt-pad (* frac 1000000) 9))
    ((#\p) (if (< hh 12) "am" "pm"))
    ((#\z) (offset-string off-s (quote rfc822)))
    ((#\Z) (tz-abbrev zone ms))
    ;; SECONDS_SINCE_EPOCH is a plain ms/1000 on the JVM, truncating toward
    ;; zero, not the floor division the civil fields take.
    ((#\s) (number->string (quotient ms 1000)))
    ((#\Q) (number->string ms))
    ((#\B) (vector-ref (vector-ref names 0) (- mo 1)))
    ((#\b #\h) (vector-ref (vector-ref names 1) (- mo 1)))
    ((#\A) (vector-ref (vector-ref names 2) dow-mon))
    ((#\a) (vector-ref (vector-ref names 3) dow-mon))
    ((#\C) (fmt-dt-pad (quotient (abs y) 100) 2))
    ((#\Y) (if (< y 0) (string-append "-" (fmt-dt-pad (- y) 4)) (fmt-dt-pad y 4)))
    ((#\y) (fmt-dt-pad (modulo y 100) 2))
    ((#\j) (fmt-dt-pad (+ 1 (- (days-from-civil y mo d) (days-from-civil y 1 1))) 3))
    ((#\m) (fmt-dt-pad mo 2))
    ((#\d) (fmt-dt-pad d 2))
    ((#\e) (number->string d))
    ((#\R) (string-append (self #\H) ":" (self #\M)))
    ((#\T) (string-append (self #\H) ":" (self #\M) ":" (self #\S)))
    ((#\r) (string-append (self #\I) ":" (self #\M) ":" (self #\S) " " (string-upcase (self #\p))))
    ((#\D) (string-append (self #\m) "/" (self #\d) "/" (self #\y)))
    ((#\F) (string-append (self #\Y) "-" (self #\m) "-" (self #\d)))
    ((#\c) (string-append (self #\a) " " (self #\b) " " (self #\d) " "
                          (self #\T) " " (self #\Z) " " (self #\Y)))
    (else #f)))
(define (fmt-datetime-render sub a)
  (if (jolt-nil? a)
      "null"
      (let-values (((ms zone) (fmt-dt-ms+zone a)))
        (if (not ms)
            (throw-exc "java.util.IllegalFormatConversionException" sub (jolt-class a))
            (let* ((off-ms (tz-offset-ms zone ms))
                   (f (inst-fields (+ ms off-ms)))
                   (hh (list-ref f 3)))
              (fmt-dt-field sub (list-ref f 0) (list-ref f 1) (list-ref f 2)
                            hh (list-ref f 4) (list-ref f 5) (list-ref f 6)
                            (modulo (+ (list-ref f 7) 6) 7)
                            (let ((h (modulo hh 12))) (if (= h 0) 12 h))
                            (quotient off-ms 1000) ms zone
                            (date-names-for #f)))))))
(set-format-datetime! fmt-datetime-render)

;; The civil fields of an instant on the default zone's clock.
(define (date-local-fields ms)
  (inst-fields (+ ms (tz-offset-ms (default-timezone) ms))))
;; Date.toString: "EEE MMM dd HH:mm:ss zzz yyyy" with English names, on the
;; default zone.
(define (date-string ms)
  (let* ((tz (default-timezone))
         (f (inst-fields (+ ms (tz-offset-ms tz ms)))))
    (string-append (vector-ref sdf-root-days (modulo (+ (list-ref f 7) 6) 7)) " "
                   (vector-ref sdf-root-months (- (list-ref f 1) 1)) " "
                   (pad2 (list-ref f 2)) " "
                   (pad2 (list-ref f 3)) ":" (pad2 (list-ref f 4)) ":" (pad2 (list-ref f 5)) " "
                   (tz-abbrev tz ms) " "
                   (number->string (list-ref f 0)))))
;; Timestamp.toString: yyyy-mm-dd hh:mm:ss.f, the fraction's trailing zeros
;; dropped but at least one digit kept.
(define (timestamp-string ts)
  (let* ((ms (jinst-ms ts)) (f (date-local-fields ms))
         (frac (let loop ((s (pad3 (list-ref f 6))))
                 (if (and (> (string-length s) 1)
                          (char=? (string-ref s (- (string-length s) 1)) #\0))
                     (loop (substring s 0 (- (string-length s) 1)))
                     s))))
    (string-append (pad4 (list-ref f 0)) "-" (pad2 (list-ref f 1)) "-" (pad2 (list-ref f 2))
                   " " (pad2 (list-ref f 3)) ":" (pad2 (list-ref f 4)) ":" (pad2 (list-ref f 5))
                   "." frac)))
;; java.sql.Date.toString: yyyy-mm-dd on the default zone.
(define (sql-date-string ms)
  (let ((f (date-local-fields ms)))
    (string-append (pad4 (list-ref f 0)) "-" (pad2 (list-ref f 1)) "-" (pad2 (list-ref f 2)))))
;; The java.util.Date method surface, over any Date kind (date-value?): a jinst,
;; its Timestamp child, and the java.sql.Date jhost.
(define (date-hashcode-of obj) (date-hashcode (date-value-ms obj)))
;; deprecated java.util.Date accessors: the default zone's clock.
(define (date-get-year obj) (- (list-ref (date-local-fields (date-value-ms obj)) 0) 1900))
(define (date-get-month obj) (- (list-ref (date-local-fields (date-value-ms obj)) 1) 1))
(define (date-get-date obj) (list-ref (date-local-fields (date-value-ms obj)) 2))
(define (date-get-hours obj) (list-ref (date-local-fields (date-value-ms obj)) 3))
(define (date-get-minutes obj) (list-ref (date-local-fields (date-value-ms obj)) 4))
(define (date-get-seconds obj) (list-ref (date-local-fields (date-value-ms obj)) 5))
(define (date-get-day obj) (list-ref (date-local-fields (date-value-ms obj)) 7))
;; minutes WEST of UTC, as the JVM signs it
(define (date-get-timezone-offset obj)
  (- (quotient (tz-offset-ms (default-timezone) (date-value-ms obj)) 60000)))
(define (date-to-instant obj) (mk-instant (date-value-ms obj)))
(define (date-to-string obj) (date-string (jinst-ms obj)))
;; The argument of before / after / compareTo is declared Date: nil is the JVM's
;; NullPointerException and anything else, a number or a Calendar included, fails
;; the cast.
(define (date-arg-ms o)
  (if (date-value? o) (date-value-ms o) (jolt-cast-throw o "java.util.Date")))
(define (date-before? obj o) (< (date-value-ms obj) (date-arg-ms o)))
(define (date-after? obj o) (> (date-value-ms obj) (date-arg-ms o)))
;; by epoch ms, as compare on two dates
(define (date-compare-to obj o) (date-ms-compare (date-value-ms obj) (date-arg-ms o)))
(define (jts-get-nanos obj)
  (* 1000000 (inst-floor-mod (exact (truncate (jinst-ms obj))) 1000)))
(define (timestamp-local-date-time ts)
  (let ((f (date-local-fields (jinst-ms ts))))
    (host-static-call "java.time.LocalDateTime" "of" (list-ref f 0) (list-ref f 1) (list-ref f 2)
                      (list-ref f 3) (list-ref f 4) (list-ref f 5) (jts-get-nanos ts))))
;; Resolvers by method name and argument count for java.util.Date (jinst) and
;; java.sql.Timestamp (jts, its child record type — distinct RTDs, with getNanos
;; and toString differing). The record call sites cache what they answer, and the
;; dispatch arm below asks the same ones, so the two cannot list different methods.
;; No arm ahead of arm-priority-date claims a jinst/jts, and
;; arm-priority-user-override disables the resolver in rec-site-miss.
(define (date-shared-method-resolve name n)
  (cond ((string=? name "getTime")           (and (fx=? n 0) jinst-ms))
        ((string=? name "hashCode")          (and (fx=? n 0) date-hashcode-of))
        ((string=? name "equals")            (and (fx=? n 1) date-values=?))
        ((string=? name "before")            (and (fx=? n 1) date-before?))
        ((string=? name "after")             (and (fx=? n 1) date-after?))
        ((string=? name "compareTo")         (and (fx=? n 1) date-compare-to))
        ((string=? name "toInstant")         (and (fx=? n 0) date-to-instant))
        ((string=? name "getYear")           (and (fx=? n 0) date-get-year))
        ((string=? name "getMonth")          (and (fx=? n 0) date-get-month))
        ((string=? name "getDate")           (and (fx=? n 0) date-get-date))
        ((string=? name "getHours")          (and (fx=? n 0) date-get-hours))
        ((string=? name "getMinutes")        (and (fx=? n 0) date-get-minutes))
        ((string=? name "getSeconds")        (and (fx=? n 0) date-get-seconds))
        ((string=? name "getDay")            (and (fx=? n 0) date-get-day))
        ((string=? name "getTimezoneOffset") (and (fx=? n 0) date-get-timezone-offset))
        (else #f)))
(define (date-method-resolve name n)
  (if (string=? name "toString")
      (and (fx=? n 0) date-to-string)
      (date-shared-method-resolve name n)))
(define (timestamp-method-resolve name n)
  (cond ((string=? name "toString") (and (fx=? n 0) timestamp-string))
        ((string=? name "getNanos") (and (fx=? n 0) jts-get-nanos))
        ((string=? name "toLocalDateTime") (and (fx=? n 0) timestamp-local-date-time))
        (else (date-shared-method-resolve name n))))
(register-record-method-resolver! (record-type-descriptor jinst) date-method-resolve)
(register-record-method-resolver! (record-type-descriptor jts) timestamp-method-resolve)
(register-method-arm! arm-priority-date
  (lambda (obj method-name rest-args)
    (if (jinst? obj)
        (let* ((args (if (jolt-nil? rest-args) '() (seq->list rest-args)))
               (m ((if (jts? obj) timestamp-method-resolve date-method-resolve)
                   method-name (length args))))
          (if m (apply m obj args) (dispatch-miss obj method-name args)))
        'pass)))
;; java.sql.Date has the day accessors and refuses the time ones, so it lists its
;; own.
(define (sql-date-no-time) (throw-jvm 'IllegalArgumentException jolt-nil))
(define (sql-date-get-time self) (sql-date-no-time))
(define (sql-date-set-time self n) (sql-date-no-time))
(register-host-methods! "sql-date"
  (list (cons "getHours" sql-date-get-time)
        (cons "getMinutes" sql-date-get-time)
        (cons "getSeconds" sql-date-get-time)
        (cons "setHours" sql-date-set-time)
        (cons "setMinutes" sql-date-set-time)
        (cons "setSeconds" sql-date-set-time)
        (cons "getTime" date-value-ms)
        (cons "hashCode" date-hashcode-of)
        (cons "equals" date-values=?)
        (cons "before" date-before?)
        (cons "after" date-after?)
        (cons "compareTo" date-compare-to)
        (cons "getYear" date-get-year)
        (cons "getMonth" date-get-month)
        (cons "getDate" date-get-date)
        (cons "getDay" date-get-day)
        (cons "getTimezoneOffset" date-get-timezone-offset)
        (cons "toInstant" (lambda (self) (throw-jvm 'UnsupportedOperationException jolt-nil)))
        (cons "toLocalDate" (lambda (self)
                              (let ((f (date-local-fields (date-value-ms self))))
                                (host-static-call "java.time.LocalDate" "of" (list-ref f 0) (list-ref f 1) (list-ref f 2)))))
        (cons "toString" (lambda (self) (sql-date-string (date-value-ms self))))))

(define (sql-time-no-date) (throw-jvm 'IllegalArgumentException jolt-nil))
(register-host-methods! "sql-time"
  (list (cons "getYear" (lambda (self) (sql-time-no-date)))
        (cons "getMonth" (lambda (self) (sql-time-no-date)))
        (cons "getDate" (lambda (self) (sql-time-no-date)))
        (cons "getDay" (lambda (self) (sql-time-no-date)))
        (cons "setYear" (lambda (self n) (sql-time-no-date)))
        (cons "setMonth" (lambda (self n) (sql-time-no-date)))
        (cons "setDate" (lambda (self n) (sql-time-no-date)))
        (cons "setTime" (lambda (self ms) (vector-set! (jhost-state self) 0 (sql-ms-arg ms)) jolt-nil))
        (cons "getTime" date-value-ms)
        (cons "hashCode" date-hashcode-of)
        (cons "equals" date-values=?)
        (cons "before" date-before?)
        (cons "after" date-after?)
        (cons "compareTo" date-compare-to)
        (cons "getHours" date-get-hours)
        (cons "getMinutes" date-get-minutes)
        (cons "getSeconds" date-get-seconds)
        (cons "getTimezoneOffset" date-get-timezone-offset)
        (cons "toInstant" (lambda (self) (throw-jvm 'UnsupportedOperationException jolt-nil)))
        (cons "toLocalTime" (lambda (self)
                              (let ((f (date-local-fields (date-value-ms self))))
                                (host-static-call "java.time.LocalTime" "of"
                                                  (list-ref f 3) (list-ref f 4) (list-ref f 5)))))
        (cons "toString" (lambda (self) (sql-time-string (date-value-ms self))))))

;; Clojure's built-in data readers, so a library that merges default-data-readers
;; or binds *data-readers* (e.g. aero's reader opts) resolves #inst / #uuid.
;; Keyed by symbol, like Clojure. *data-readers* is the bindable user table.
(def-var! "clojure.core" "default-data-readers"
  (jolt-hash-map (jolt-symbol #f "inst") jolt-read-inst
                 (jolt-symbol #f "uuid") jolt-uuid-from-string))
(def-dynvar! "clojure.core" "*data-readers*" empty-pmap)
