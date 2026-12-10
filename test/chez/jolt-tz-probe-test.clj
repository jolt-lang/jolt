;; jolt.host tz gate — the libc timezone probe must not leave TZ behind.
;;
;; tz-offset-seconds sets TZ, calls tzset and reads tm_gmtoff. TZ is process
;; global, so without a restore the process is left in whichever zone was probed
;; last — and the capability check at boot ends on "UTC". Every jolt process then
;; answered UTC from localtime(), including user code calling it through jolt.ffi,
;; while the machine was somewhere else entirely.
;;
;; Run: bin/jolt run test/chez/jolt-tz-probe-test.clj (smoke.sh greps for
;; "JOLT-TZ-PROBE-TEST OK").
(ns jolt-tz-probe-test)

(require '[jolt.ffi :as ffi])

(def failures (atom []))

(defmacro check-eq [label got want]
  `(do
     (print (str "  .. " ~label "\n"))
     (flush)
     (let [g# ~got w# ~want]
       (when-not (= g# w#)
         (swap! failures conj (str ~label ": want " (pr-str w#) " got " (pr-str g#)))))))

(ffi/defcfn c-getenv "getenv" [:string] :string)
(ffi/defcfn c-setenv "setenv" [:string :string :int] :int)
(ffi/defcfn c-unsetenv "unsetenv" [:string] :int)
(ffi/defcfn c-time "time" [:pointer] :long)
(ffi/defcfn c-localtime "localtime" [:pointer] :pointer)
(ffi/defcfn c-gmtime "gmtime" [:pointer] :pointer)

(defn- hour-of [f epoch-buf]
  (ffi/read (f epoch-buf) :int 8))     ; tm_hour is the third int

;; The boot-time capability probe has already run by the time this loads, so an
;; unrestored TZ would be observable right here — but only in a process that did
;; not INHERIT one. A TZ in the environment is an ordinary setup (a container's
;; ENV TZ=UTC, a shell that exports it), and from in here it is indistinguishable
;; from a leak, so asserting nil unconditionally failed the gate on the
;; environment rather than on the code. smoke.sh runs this with TZ scrubbed so
;; the assertion below is what the gate actually reports; run by hand with TZ
;; set, it says so and moves on to the checks that carry their own TZ.
(let [inherited (c-getenv "TZ")]
  (if (nil? inherited)
    (check-eq "TZ is not left set by the boot probe" inherited nil)
    (println (str "  .. (skipped: TZ=" (pr-str inherited)
                  " was inherited, so a leak is not observable here)"))))

;; A named zone under a KNOWN TZ must come back unchanged. This is the case the
;; boot probe broke: it left TZ=UTC, so a caller who had set TZ themselves lost it.
(c-setenv "TZ" "America/New_York" 1)
(check-eq "a zone query answers correctly"
          (jolt.host/tz-offset-seconds "Australia/Sydney" 1768478400) 39600)
(check-eq "TZ survives a zone query" (c-getenv "TZ") "America/New_York")
(c-unsetenv "TZ")

;; ...and an UNSET TZ must stay unset rather than become an empty string, which
;; libc reads as UTC rather than as "use the system zone".
(check-eq "a zone query still answers with TZ unset"
          (jolt.host/tz-offset-seconds "America/New_York" 1768478400) -18000)
(check-eq "TZ is still unset afterwards" (c-getenv "TZ") nil)

;; The end-to-end symptom: with the system zone in effect, localtime and gmtime
;; agree only if the machine really is on UTC. On a UTC machine this check cannot
;; discriminate, so it is skipped there rather than asserted as a pass.
(let [b (ffi/alloc 8)]
  (try
    (c-time b)                          ; one shared epoch for both calls below
    (let [local  (hour-of c-localtime b)
          utc    (hour-of c-gmtime b)
          sys-tz (c-getenv "TZ")]
      (if (= local utc)
        (println (str "  .. (skipped: this machine's local time IS UTC, TZ=" (pr-str sys-tz) ")"))
        (check-eq "localtime is not silently gmtime" (= local utc) false)))
    (finally (ffi/free b))))

;; The probe is memoized per (zone, epoch), so the gate has to prove the memo
;; distinguishes both parts of that key rather than answering the first offset it
;; ever computed. A same-zone DST pair is the sharp case: identical zone string,
;; different instants, genuinely different offsets.
(check-eq "memo: same zone, southern summer" (jolt.host/tz-offset-seconds "Australia/Sydney" 1768478400) 39600)
(check-eq "memo: same zone, southern winter" (jolt.host/tz-offset-seconds "Australia/Sydney" 1784203200) 36000)
(check-eq "memo: re-asking summer still answers summer"
          (jolt.host/tz-offset-seconds "Australia/Sydney" 1768478400) 39600)
(check-eq "memo: same instant, different zone" (jolt.host/tz-offset-seconds "Europe/Paris" 1768478400) 3600)

;; A cached 0 must read as a hit, not as "nothing cached": UTC's offset IS 0, and
;; only #f is false in Scheme, so a memo written with `or` has to keep answering
;; from the table rather than re-probing (or, worse, returning nil).
(check-eq "memo: a zero offset caches" (jolt.host/tz-offset-seconds "UTC" 1768478400) 0)
(check-eq "memo: a zero offset stays cached" (jolt.host/tz-offset-seconds "UTC" 1768478400) 0)

;; Memo hits must not skip the TZ restore, which they cannot — they never touch
;; TZ at all — but the whole point of the file is that this stays true.
(check-eq "TZ is still unset after the memo checks" (c-getenv "TZ") nil)

;; Direct TZif v2/v3 parsing + POSIX trailing-rule evaluation across transitions,
;; historical dates, post-2038 future dates, southern hemisphere, and unusual rules.
(check-eq "tzif: America/New_York 2026 spring-forward -1s"
          (jolt.host/tz-offset-seconds "America/New_York" 1772953199) -18000)
(check-eq "tzif: America/New_York 2026 spring-forward exact"
          (jolt.host/tz-offset-seconds "America/New_York" 1772953200) -14400)
(check-eq "tzif: America/New_York 2026 fall-back -1s"
          (jolt.host/tz-offset-seconds "America/New_York" 1793512799) -14400)
(check-eq "tzif: America/New_York 2026 fall-back exact"
          (jolt.host/tz-offset-seconds "America/New_York" 1793512800) -18000)
(check-eq "tzif: America/New_York historical 2006 spring-forward"
          [(jolt.host/tz-offset-seconds "America/New_York" 1143961199)
           (jolt.host/tz-offset-seconds "America/New_York" 1143961200)]
          [-18000 -14400])
(check-eq "tzif: America/New_York post-2038 (2050) spring-forward and fall-back"
          [(jolt.host/tz-offset-seconds "America/New_York" 2530767599)
           (jolt.host/tz-offset-seconds "America/New_York" 2530767600)
           (jolt.host/tz-offset-seconds "America/New_York" 2551327199)
           (jolt.host/tz-offset-seconds "America/New_York" 2551327200)]
          [-18000 -14400 -14400 -18000])
(check-eq "tzif: America/New_York non-leap century 2100 winter/summer"
          [(jolt.host/tz-offset-seconds "America/New_York" 4102444800)
           (jolt.host/tz-offset-seconds "America/New_York" 4118169600)]
          [-18000 -14400])

;; Southern hemisphere, fractional offsets, and TZif v3 extended transition hours.
(check-eq "tzif: Australia/Sydney post-2038 (2050) fall-back and spring-forward"
          [(jolt.host/tz-offset-seconds "Australia/Sydney" 2532527999)
           (jolt.host/tz-offset-seconds "Australia/Sydney" 2532528000)
           (jolt.host/tz-offset-seconds "Australia/Sydney" 2548252799)
           (jolt.host/tz-offset-seconds "Australia/Sydney" 2548252800)]
          [39600 36000 36000 39600])
(check-eq "tzif: Australia/Lord_Howe 30-min DST (2026 and 2050)"
          [(jolt.host/tz-offset-seconds "Australia/Lord_Howe" 1768478400)
           (jolt.host/tz-offset-seconds "Australia/Lord_Howe" 1784203200)
           (jolt.host/tz-offset-seconds "Australia/Lord_Howe" 2525860800)
           (jolt.host/tz-offset-seconds "Australia/Lord_Howe" 2541585600)]
          [39600 37800 39600 37800])
(check-eq "tzif: Pacific/Chatham fractional +12:45/+13:45 (2050)"
          [(jolt.host/tz-offset-seconds "Pacific/Chatham" 2525860800)
           (jolt.host/tz-offset-seconds "Pacific/Chatham" 2541585600)]
          [49500 45900])
;; America/Nuuk is the one zone here whose answer depends on how new the
;; machine's tzdata is: the name dates from 2020a and its -02/-01 rule from 2023.
;; Where zones are a file each, the file says whether this machine has it. bionic
;; has no file per zone, and the bundle Termux's image carries is 2018e, which
;; has neither the name nor the rule, so there is nothing to ask there. The rule
;; itself (a negative transition hour) is checked on every machine by the
;; synthetic JoltTest/NegHour zone below.
(let [nuuk (java.io.File. (or (c-getenv "TZDIR") "/usr/share/zoneinfo") "America/Nuuk")]
  (if (.isFile nuuk)
    (check-eq "tzif: America/Nuuk negative transition hour (2050 winter/summer)"
              [(jolt.host/tz-offset-seconds "America/Nuuk" 2525860800)
               (jolt.host/tz-offset-seconds "America/Nuuk" 2541585600)]
              [-7200 -3600])
    (println (str "  .. (skipped: no " (.getPath nuuk) " on this machine)"))))
(check-eq "tzif: Asia/Jerusalem >24h transition hour (2050 winter/summer)"
          [(jolt.host/tz-offset-seconds "Asia/Jerusalem" 2525860800)
           (jolt.host/tz-offset-seconds "Asia/Jerusalem" 2541585600)]
          [7200 10800])
(check-eq "tzif: positive/negative/UTC fixed zones"
          [(jolt.host/tz-offset-seconds "Asia/Tokyo" 2525860800)
           (jolt.host/tz-offset-seconds "Asia/Kolkata" 2525860800)
           (jolt.host/tz-offset-seconds "Etc/GMT+5" 2525860800)
           (jolt.host/tz-offset-seconds "UTC" 2525860800)]
          [32400 19800 -18000 0])

;; Abbreviations via SimpleDateFormat "z" (exercises tzp-tz-abbrev).
(let [abbrev (fn [z epoch]
               (let [f (doto (java.text.SimpleDateFormat. "z")
                         (.setTimeZone (java.util.TimeZone/getTimeZone z)))]
                 (.format f (java.util.Date. (* epoch 1000)))))]
  (check-eq "tzif abbrev: NY 2026 & 2050"
            [(abbrev "America/New_York" 1768478400)
             (abbrev "America/New_York" 1784203200)
             (abbrev "America/New_York" 2525860800)
             (abbrev "America/New_York" 2541585600)]
            ["EST" "EDT" "EST" "EDT"])
  (check-eq "tzif abbrev: Sydney 2026 & 2050"
            [(abbrev "Australia/Sydney" 1768478400)
             (abbrev "Australia/Sydney" 1784203200)
             (abbrev "Australia/Sydney" 2525860800)
             (abbrev "Australia/Sydney" 2541585600)]
            ["AEDT" "AEST" "AEDT" "AEST"])
  (check-eq "tzif abbrev: London, Chatham, Tokyo, UTC"
            [(abbrev "Europe/London" 1768478400)
             (abbrev "Europe/London" 1784203200)
             (abbrev "Pacific/Chatham" 2525860800)
             (abbrev "Pacific/Chatham" 2541585600)
             (abbrev "Asia/Tokyo" 1768478400)
             (abbrev "UTC" 1768478400)]
            ["GMT" "BST" "+1345" "+1245" "JST" "UTC"]))

;; Invalid, missing, path-traversal, and custom POSIX TZ strings must fall back
;; cleanly to libc without clobbering TZ.
(c-setenv "TZ" "Europe/London" 1)
(check-eq "fallback: missing zone returns 0"
          (jolt.host/tz-offset-seconds "NoSuch/Zone_JoltTest" 1768478400) 0)
(check-eq "fallback: path traversal rejected safely"
          [(jolt.host/tz-offset-seconds "../etc/passwd" 1768478400)
           (jolt.host/tz-offset-seconds "America/../../etc/passwd" 1768478400)
           (jolt.host/tz-offset-seconds "/etc/passwd" 1768478400)
           (jolt.host/tz-offset-seconds "" 1768478400)]
          [0 0 0 0])
(check-eq "fallback: custom POSIX TZ string still works via libc"
          [(jolt.host/tz-offset-seconds "FOO3BAR,M3.2.0,M11.1.0" 1768478400)
           (jolt.host/tz-offset-seconds "FOO3BAR,M3.2.0,M11.1.0" 1784203200)]
          [-10800 -7200])
(check-eq "fallback: TZ survives fallback queries" (c-getenv "TZ") "Europe/London")
(c-unsetenv "TZ")
(check-eq "fallback: unset TZ stays unset after missing zone"
          [(jolt.host/tz-offset-seconds "NoSuch/Zone_JoltTestTwo" 1768478400)
           (c-getenv "TZ")]
          [0 nil])

;; TZDIR handling + synthetic TZif v2 files for Jn, n, negative DST, permanent DST,
;; and truncated-file fallback.
(let [tmp-dir (java.io.File. (System/getProperty "java.io.tmpdir")
                             (str "jolt-tzdir-" (System/nanoTime)))
      sub-dir (java.io.File. tmp-dir "JoltTest")
      ;; Build a minimal valid TZif v2 byte array with 0 transitions, 1 ttinfo, and footer.
      make-tzif2 (fn [^long utoff ^String abbrev ^String footer]
                   (let [ab-bytes (.getBytes (str abbrev "\u0000") "UTF-8")
                         ft-bytes (.getBytes (str "\n" footer "\n") "UTF-8")
                         ac (alength ab-bytes)
                         ;; v1 header(44) + ttinfo(6) + chars(ac)
                         v1-len (+ 44 6 ac)
                         ;; v2 header(44) + ttinfo(6) + chars(ac) + footer
                         total (+ v1-len 44 6 ac (alength ft-bytes))
                         buf (byte-array total)
                         put-u32 (fn [off v]
                                   (aset-byte buf (+ off 0) (unchecked-byte (bit-and (unsigned-bit-shift-right v 24) 0xff)))
                                   (aset-byte buf (+ off 1) (unchecked-byte (bit-and (unsigned-bit-shift-right v 16) 0xff)))
                                   (aset-byte buf (+ off 2) (unchecked-byte (bit-and (unsigned-bit-shift-right v 8) 0xff)))
                                   (aset-byte buf (+ off 3) (unchecked-byte (bit-and v 0xff))))
                         put-blk (fn [off]
                                   (aset-byte buf (+ off 0) (byte (int \T)))
                                   (aset-byte buf (+ off 1) (byte (int \Z)))
                                   (aset-byte buf (+ off 2) (byte (int \i)))
                                   (aset-byte buf (+ off 3) (byte (int \f)))
                                   (aset-byte buf (+ off 4) (byte (int \2)))
                                   (put-u32 (+ off 36) 1)   ; typecnt = 1
                                   (put-u32 (+ off 40) ac)  ; charcnt = ac
                                   (put-u32 (+ off 44) utoff)
                                   (aset-byte buf (+ off 48) (byte 0))
                                   (aset-byte buf (+ off 49) (byte 0))
                                   (dotimes [i ac]
                                     (aset-byte buf (+ off 50 i) (aget ab-bytes i))))]
                     (put-blk 0)
                     (put-blk v1-len)
                     (let [foff (+ v1-len 44 6 ac)]
                       (dotimes [i (alength ft-bytes)]
                         (aset-byte buf (+ foff i) (aget ft-bytes i))))
                     buf))
      write-bytes (fn [^java.io.File f ^bytes bs]
                    (with-open [os (java.io.FileOutputStream. f)]
                      (.write os bs)))]
  (try
    (.mkdirs sub-dir)
    (write-bytes (java.io.File. sub-dir "FixedPlus")
                 (make-tzif2 19800 "+0530" "<+0530>-5:30"))
    ;; Negative DST (Ireland style): IST-1GMT0,M10.5.0,M3.5.0/1
    (write-bytes (java.io.File. sub-dir "NegDst")
                 (make-tzif2 3600 "IST" "IST-1GMT0,M10.5.0,M3.5.0/1"))
    ;; Julian Jn rule (no Feb 29): J60 is always Mar 1 (leap 2052 & non-leap 2050)
    (write-bytes (java.io.File. sub-dir "RuleJn")
                 (make-tzif2 -18000 "EST" "EST5EDT,J60/2,J305/2"))
    ;; Zero-based n rule (counts Feb 29): 59 is Feb 29 in leap 2052, Mar 1 in 2050
    (write-bytes (java.io.File. sub-dir "RuleN")
                 (make-tzif2 -18000 "EST" "EST5EDT,59/2,304/2"))
    ;; Permanent DST across year boundary
    (write-bytes (java.io.File. sub-dir "PermDst")
                 (make-tzif2 3600 "+01" "<+01>-1<+02>,0/0,J365/25"))
    ;; Negative transition hour (America/Nuuk's rule since 2023): DST starts at
    ;; -1:00 on the last Sunday of March, i.e. 23:00 the Saturday before.
    (write-bytes (java.io.File. sub-dir "NegHour")
                 (make-tzif2 -7200 "-02" "<-02>2<-01>,M3.5.0/-1,M10.5.0/0"))
    ;; Corrupt/truncated file -> must fall back cleanly without throwing
    (write-bytes (java.io.File. sub-dir "Corrupt") (.getBytes "TZif2bad" "UTF-8"))
    (c-setenv "TZDIR" (.getAbsolutePath tmp-dir) 1)
    (check-eq "TZDIR: custom fixed zone loaded from TZDIR"
              (jolt.host/tz-offset-seconds "JoltTest/FixedPlus" 1768478400) 19800)
    (check-eq "TZDIR: negative DST winter/summer"
              [(jolt.host/tz-offset-seconds "JoltTest/NegDst" 2525860800)  ; Jan 2050 -> GMT (0)
               (jolt.host/tz-offset-seconds "JoltTest/NegDst" 2541585600)] ; Jul 2050 -> IST (+3600)
              [0 3600])
    ;; 2052-02-29T12:00:00Z = 2592820800; 2052-03-01T12:00:00Z = 2592907200
    (check-eq "TZDIR: Jn skips Feb 29 in leap year 2052"
              [(jolt.host/tz-offset-seconds "JoltTest/RuleJn" 2592820800)  ; Feb 29 -> STD (-18000)
               (jolt.host/tz-offset-seconds "JoltTest/RuleJn" 2592907200)] ; Mar 1 -> DST (-14400)
              [-18000 -14400])
    (check-eq "TZDIR: n counts Feb 29 in leap year 2052"
              [(jolt.host/tz-offset-seconds "JoltTest/RuleN" 2592820800)   ; Feb 29 -> DST (-14400)
               (jolt.host/tz-offset-seconds "JoltTest/RuleN" 2592734400)]  ; Feb 28 -> STD (-18000)
              [-14400 -18000])
    (check-eq "TZDIR: permanent DST stays DST across Dec 31 / Jan 1"
              [(jolt.host/tz-offset-seconds "JoltTest/PermDst" 2524604399) ; 2049-12-31T22:59:59Z
               (jolt.host/tz-offset-seconds "JoltTest/PermDst" 2524604400) ; 2049-12-31T23:00:00Z
               (jolt.host/tz-offset-seconds "JoltTest/PermDst" 2524608000) ; 2050-01-01T00:00:00Z
               (jolt.host/tz-offset-seconds "JoltTest/PermDst" 2541585600)]
              [7200 7200 7200 7200])
    ;; 2050-03-27T01:00:00Z = 2531955600 (Sat 26th 23:00 at -02);
    ;; 2050-10-30T01:00:00Z = 2550704400 (Sun 30th 00:00 at -01)
    (check-eq "TZDIR: negative transition hour, either side of both transitions"
              [(jolt.host/tz-offset-seconds "JoltTest/NegHour" 2525860800)  ; Jan 2050
               (jolt.host/tz-offset-seconds "JoltTest/NegHour" 2531955599)
               (jolt.host/tz-offset-seconds "JoltTest/NegHour" 2531955600)
               (jolt.host/tz-offset-seconds "JoltTest/NegHour" 2550704399)
               (jolt.host/tz-offset-seconds "JoltTest/NegHour" 2550704400)]
              [-7200 -7200 -3600 -3600 -7200])
    (check-eq "TZDIR: corrupt TZif file falls back cleanly"
              (jolt.host/tz-offset-seconds "JoltTest/Corrupt" 1768478400) 0)
    (finally
      (c-unsetenv "TZDIR")
      (doseq [f (.listFiles sub-dir)] (.delete f))
      (.delete sub-dir)
      (.delete tmp-dir)))

  ;; bionic's bundle: every zone's TZif bytes in one `tzdata` file behind an
  ;; index, at $ANDROID_TZDATA_ROOT/etc/tz/tzdata and then
  ;; $ANDROID_ROOT/usr/share/zoneinfo/tzdata. Two synthetic bundles, one at each
  ;; root, prove the index walk (first, middle and last entry), the order of the
  ;; two roots, the fall through to the second for a zone the first lacks, and
  ;; that a zone in neither, or behind a damaged index, is an ordinary miss.
  (let [root-a (java.io.File. (System/getProperty "java.io.tmpdir")
                              (str "jolt-tzbundle-a-" (System/nanoTime)))
        root-b (java.io.File. (System/getProperty "java.io.tmpdir")
                              (str "jolt-tzbundle-b-" (System/nanoTime)))
        dir-a  (java.io.File. root-a "etc/tz")
        dir-b  (java.io.File. root-b "usr/share/zoneinfo")
        put-u32 (fn [^bytes buf off v]
                  (dotimes [i 4]
                    (aset-byte buf (+ off i)
                               (unchecked-byte (bit-and (unsigned-bit-shift-right v (* 8 (- 3 i))) 0xff)))))
        ;; zones: [[name tzif-bytes] ...] -> the bundle's bytes
        make-bundle (fn [zones]
                      (let [index-off 24
                            data-off  (+ index-off (* 52 (count zones)))
                            total     (+ data-off (reduce + (map #(alength ^bytes (second %)) zones)))
                            buf       (byte-array total)
                            magic     (.getBytes "tzdata2026a" "UTF-8")]
                        (dotimes [i (alength magic)] (aset-byte buf i (aget magic i)))
                        (put-u32 buf 12 index-off)
                        (put-u32 buf 16 data-off)
                        (put-u32 buf 20 total)
                        (loop [zs zones e index-off off 0]
                          (when-let [[zname ^bytes bs] (first zs)]
                            (let [nb (.getBytes ^String zname "UTF-8")]
                              (dotimes [i (alength nb)] (aset-byte buf (+ e i) (aget nb i)))
                              (put-u32 buf (+ e 40) off)
                              (put-u32 buf (+ e 44) (alength bs))
                              (dotimes [i (alength bs)] (aset-byte buf (+ data-off off i) (aget bs i)))
                              (recur (rest zs) (+ e 52) (+ off (alength bs))))))
                        buf))
        saved-a (c-getenv "ANDROID_TZDATA_ROOT")
        saved-b (c-getenv "ANDROID_ROOT")]
    (try
      (.mkdirs dir-a)
      (.mkdirs dir-b)
      (write-bytes (java.io.File. dir-a "tzdata")
                   (make-bundle [["JoltBundle/First"  (make-tzif2 3600 "+01" "<+01>-1")]
                                 ["JoltBundle/Dst"    (make-tzif2 -18000 "EST" "EST5EDT,M3.2.0,M11.1.0")]
                                 ["JoltBundle/Both"   (make-tzif2 7200 "+02" "<+02>-2")]
                                 ;; a name that another's is a prefix of
                                 ["JoltBundle/FirstX" (make-tzif2 12600 "+0330" "<+0330>-3:30")]
                                 ["JoltBundle/Bad"    (.getBytes "TZif2bad" "UTF-8")]]))
      (write-bytes (java.io.File. dir-b "tzdata")
                   (make-bundle [["JoltBundle/Both"   (make-tzif2 -7200 "-02" "<-02>2")]
                                 ["JoltBundle/Second" (make-tzif2 19800 "+0530" "<+0530>-5:30")]
                                 ["JoltBundle/Unasked" (make-tzif2 19800 "+0530" "<+0530>-5:30")]]))
      (c-setenv "ANDROID_TZDATA_ROOT" (.getAbsolutePath root-a) 1)
      (c-setenv "ANDROID_ROOT" (.getAbsolutePath root-b) 1)
      (check-eq "bundle: first, middle and last index entries"
                [(jolt.host/tz-offset-seconds "JoltBundle/First" 1768478400)
                 (jolt.host/tz-offset-seconds "JoltBundle/Dst" 1768478400)
                 (jolt.host/tz-offset-seconds "JoltBundle/Dst" 1784203200)
                 (jolt.host/tz-offset-seconds "JoltBundle/FirstX" 1768478400)]
                [3600 -18000 -14400 12600])
      (check-eq "bundle: the tzdata module's copy wins over the system image's"
                (jolt.host/tz-offset-seconds "JoltBundle/Both" 1768478400) 7200)
      (check-eq "bundle: a zone only the system image has"
                (jolt.host/tz-offset-seconds "JoltBundle/Second" 1768478400) 19800)
      (check-eq "bundle: a zone in neither, a prefix of a name, and a damaged entry are misses"
                [(jolt.host/tz-offset-seconds "JoltBundle/Nowhere" 1768478400)
                 (jolt.host/tz-offset-seconds "JoltBundle/Fir" 1768478400)
                 (jolt.host/tz-offset-seconds "JoltBundle/Bad" 1768478400)]
                [0 0 0])
      ;; TZDIR says where zones live, so with it set the bundles are not
      ;; consulted (a zone not asked for above: those are cached by now).
      (c-setenv "TZDIR" (.getAbsolutePath root-a) 1)
      (check-eq "bundle: not consulted under TZDIR"
                (jolt.host/tz-offset-seconds "JoltBundle/Unasked" 1768478400) 0)
      (finally
        (c-unsetenv "TZDIR")
        (if saved-a (c-setenv "ANDROID_TZDATA_ROOT" saved-a 1) (c-unsetenv "ANDROID_TZDATA_ROOT"))
        (if saved-b (c-setenv "ANDROID_ROOT" saved-b 1) (c-unsetenv "ANDROID_ROOT"))
        (doseq [^java.io.File f [(java.io.File. dir-a "tzdata") dir-a (java.io.File. root-a "etc") root-a
                                 (java.io.File. dir-b "tzdata") dir-b (java.io.File. root-b "usr/share")
                                 (java.io.File. root-b "usr") root-b]]
          (.delete f))))))

;; The TZif parser on its own, through jolt.host/tz-tzif-offset-seconds. glibc
;; honours TZDIR and evaluates footers itself, so on Linux the tz-offset-seconds
;; rows above would pass through the libc fallback if the parser stopped
;; answering; these read only the parser, so they cannot.
(def tzif jolt.host/tz-tzif-offset-seconds)

(check-eq "tzif seam: real zones answer from the parser"
          [(tzif "America/New_York" 1768478400)
           (tzif "America/New_York" -3000000000)       ; before the first transition: LMT
           (tzif "Australia/Sydney" 2556104400)        ; 2050-12-31T13:00Z, footer, start > end
           (tzif "Australia/Sydney" 2556144000)        ; 2051-01-01T00:00Z
           (tzif "UTC" 1768478400)]
          [-18000 -17762 39600 39600 0])
(check-eq "tzif seam: a POSIX TZ string and a traversal are not the parser's"
          [(tzif "FOO3BAR,M3.2.0,M11.1.0" 1768478400) (tzif "../etc/passwd" 1768478400)]
          [nil nil])

;; A TZif file from parts: one block per version (v1 with 32-bit times, then
;; for v2+ a 64-bit block and the footer). types: [[utoff isdst abbrev] ...],
;; trans: [[time type-index] ...]. isstd and isut carry one entry per type, as
;; zic writes them, so the v1 block is a full one the reader must step over.
(defn- tzif-bytes [{:keys [version types trans footer leaps] :or {leaps 0}}]
  (let [out (java.io.ByteArrayOutputStream.)
        u8 (fn [v] (.write out (int (bit-and v 0xff))))
        u32 (fn [v] (doseq [s [24 16 8 0]] (u8 (unsigned-bit-shift-right v s))))
        u64 (fn [v] (u32 (bit-shift-right v 32)) (u32 (bit-and v 0xffffffff)))
        chars (apply str (map #(str (nth % 2) "\u0000") types))
        char-idx (reductions + 0 (map #(inc (count (nth % 2))) types))
        block (fn [wide?]
                (doseq [c "TZif"] (u8 (int c)))
                (u8 (if (= version 0) 0 (int version)))
                (dotimes [_ 15] (u8 0))
                (doseq [n [(count types) (count types) leaps (count trans) (count types) (count chars)]]
                  (u32 n))
                (doseq [[t _] trans] (if wide? (u64 t) (u32 t)))
                (doseq [[_ i] trans] (u8 i))
                (doseq [[[off dst _] ci] (map vector types char-idx)]
                  (u32 off) (u8 dst) (u8 ci))
                (doseq [c chars] (u8 (int c)))
                (dotimes [i leaps] (if wide? (u64 (+ 78796800 i)) (u32 (+ 78796800 i))) (u32 (inc i)))
                (dotimes [_ (* 2 (count types))] (u8 0)))]
    (block false)
    (when-not (= version 0)
      (block true)
      (doseq [c (str "\n" footer "\n")] (u8 (int c))))
    (.toByteArray out)))

(let [dir (java.io.File. (System/getProperty "java.io.tmpdir") (str "jolt-tzif-seam-" (System/nanoTime)))
      sub (java.io.File. dir "Seam")
      put! (fn [nm ^bytes bs] (with-open [os (java.io.FileOutputStream. (java.io.File. sub ^String nm))] (.write os bs)))
      ;; type 0 is DST on purpose: before the first transition a v2 file uses
      ;; type 0 whatever it is (RFC 8536 3.2), a v1 file the first standard type
      types [[3600 1 "AAA"] [0 0 "BBB"] [7200 0 "CCC"]]
      trans [[1000000000 1] [1484000000 2]]                  ; 2001-09-09, 2017-01-09
      footer "<CCC>-2<DDD>-3,M3.5.0,M10.5.0/3"
      ny (java.io.File. "/usr/share/zoneinfo/America/New_York")
      ny-bytes (when (.isFile ny) (java.nio.file.Files/readAllBytes (.toPath ny)))
      cut (fn [^bytes bs n] (java.util.Arrays/copyOf bs (int n)))]
  (try
    (.mkdirs sub)
    (put! "Trans" (tzif-bytes {:version \2 :types types :trans trans :footer footer}))
    (put! "TransV1" (tzif-bytes {:version 0 :types types :trans trans}))
    (put! "Leap" (tzif-bytes {:version \2 :types types :trans trans :footer footer :leaps 1}))
    (when ny-bytes
      (put! "Cut30" (cut ny-bytes 30))
      (put! "CutHalf" (cut ny-bytes (quot (alength ny-bytes) 2)))
      (put! "NoNewline" (cut ny-bytes (dec (alength ny-bytes)))))
    (c-setenv "TZDIR" (.getAbsolutePath dir) 1)
    (check-eq "tzif seam: v2 transitions, either side of each, then the footer"
              (mapv #(tzif "Seam/Trans" %) [999999999 1000000000 1483999999 1484000000 1500000000])
              [3600 0 0 7200 10800])
    (check-eq "tzif seam: a v1-only file, no footer"
              (mapv #(tzif "Seam/TransV1" %) [999999999 1000000000 1484000000 1500000000])
              [0 0 7200 7200])
    (check-eq "tzif seam: a file with leap seconds is left to libc"
              [(tzif "Seam/Leap" 1500000000) (integer? (jolt.host/tz-offset-seconds "Seam/Leap" 1500000000))]
              [nil true])
    (when ny-bytes
      (check-eq "tzif seam: truncated real files are refused, and the lookup still answers"
                (vec (for [z ["Seam/Cut30" "Seam/CutHalf" "Seam/NoNewline"]]
                       [(tzif z 1768478400) (integer? (jolt.host/tz-offset-seconds z 1768478400))]))
                [[nil true] [nil true] [nil true]]))
    ;; past the miss cap (256) the misses are dropped, not the parsed zones, and
    ;; a name asked again still answers
    (check-eq "tzif seam: past the miss cap, parsed zones and misses still answer"
              (do (dotimes [i 300] (jolt.host/tz-offset-seconds (str "Seam/Missing" i) 1768478400))
                  [(tzif "Seam/Trans" 1500000000) (tzif "Seam/Missing3" 1768478400)
                   (integer? (jolt.host/tz-offset-seconds "Seam/Missing3" 1768478400))])
              [10800 nil true])
    (finally
      (c-unsetenv "TZDIR")
      (doseq [^java.io.File f (.listFiles sub)] (.delete f))
      (.delete sub)
      (.delete dir))))

;; Concurrent first loads: each thread asks zones nobody has asked yet, so the
;; lock, copy and publish run while other threads read the snapshot.
(let [groups [["Asia/Tokyo" "Asia/Kolkata" "Asia/Shanghai" "Asia/Dubai"]
              ["America/Chicago" "America/Denver" "America/Los_Angeles" "America/Halifax"]
              ["Europe/Berlin" "Europe/Moscow" "Europe/Lisbon" "Europe/Athens"]
              ["Africa/Cairo" "Africa/Lagos" "Pacific/Auckland" "Pacific/Honolulu"]]
      want {"Asia/Tokyo" 32400 "Asia/Kolkata" 19800 "Asia/Shanghai" 28800 "Asia/Dubai" 14400
            "America/Chicago" -21600 "America/Denver" -25200 "America/Los_Angeles" -28800
            "America/Halifax" -14400 "Europe/Berlin" 3600 "Europe/Moscow" 10800
            "Europe/Lisbon" 0 "Europe/Athens" 7200 "Africa/Cairo" 7200 "Africa/Lagos" 3600
            "Pacific/Auckland" 46800 "Pacific/Honolulu" -36000}
      bad (atom [])
      start (java.util.concurrent.CountDownLatch. 1)
      threads (mapv (fn [zs]
                      (doto (Thread.
                              (fn []
                                (.await start)
                                (dotimes [_ 50]
                                  (doseq [z zs]
                                    (let [g (tzif z 1768478400)]
                                      (when-not (= g (want z)) (swap! bad conj [z g])))
                                    (let [g (tzif "America/New_York" 1768478400)]
                                      (when-not (= g -18000) (swap! bad conj ["America/New_York" g])))))))
                        (.start)))
                    groups)]
  (.countDown start)
  (doseq [^Thread t threads] (.join t))
  (check-eq "concurrent first loads answer every zone right" (vec (distinct @bad)) []))

;; Concurrent lock-free reads across multiple threads.
(let [zones ["America/New_York" "Australia/Sydney" "Europe/London" "UTC"]
      expected [(* 200 -18000) (* 200 39600) 0 0]
      results (atom (vec (repeat (count zones) nil)))
      threads (mapv (fn [idx z]
                      (doto (Thread.
                              (fn []
                                (let [s (loop [i 0 acc 0]
                                          (if (< i 200)
                                            (recur (inc i) (+ acc (jolt.host/tz-offset-seconds z (+ 1768478400 (* i 300)))))
                                            acc))]
                                  (swap! results assoc idx s))))
                        (.start)))
                    (range (count zones)) zones)]
  (doseq [^Thread t threads] (.join t))
  (check-eq "concurrent lock-free reads match expected sums"
            @results expected))

;; Performance sanity: 1,000 distinct uncached instants should take microseconds
;; (sub-millisecond), not ~200+ ms of libc tzset probes.
(let [t0 (System/nanoTime)
      sum (loop [i 0 acc 0]
            (if (< i 1000)
              (recur (inc i) (+ acc (jolt.host/tz-offset-seconds "America/New_York" (+ 1768478400 (* i 300)))))
              acc))
      elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
  (check-eq "perf: 1000 distinct NY instants sum" sum -18000000)
  (check-eq "perf: 1000 distinct NY instants under 50ms" (< elapsed-ms 50.0) true))

(if (empty? @failures)
  (println "JOLT-TZ-PROBE-TEST OK")
  (do (doseq [f @failures] (println "FAIL:" f))
      (println "JOLT-TZ-PROBE-TEST FAILED:" (count @failures))))
