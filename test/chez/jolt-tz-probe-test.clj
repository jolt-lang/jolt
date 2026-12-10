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
(check-eq "tzif: America/Nuuk negative transition hour (2050 winter/summer)"
          [(jolt.host/tz-offset-seconds "America/Nuuk" 2525860800)
           (jolt.host/tz-offset-seconds "America/Nuuk" 2541585600)]
          [-7200 -3600])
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
    (check-eq "TZDIR: corrupt TZif file falls back cleanly"
              (jolt.host/tz-offset-seconds "JoltTest/Corrupt" 1768478400) 0)
    (finally
      (c-unsetenv "TZDIR")
      (doseq [f (.listFiles sub-dir)] (.delete f))
      (.delete sub-dir)
      (.delete tmp-dir))))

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
