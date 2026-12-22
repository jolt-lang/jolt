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
            ["GMT" "BST" "GMT+13:45" "GMT+12:45" "JST" "UTC"]))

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

;; Minimal valid TZif v2 byte array with 0 transitions, 1 ttinfo, and footer.
(defn- make-tzif2 [^long utoff ^String abbrev ^String footer]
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

(defn- write-bytes [^java.io.File f ^bytes bs]
  (when-let [p (.getParentFile f)] (.mkdirs p))
  (with-open [os (java.io.FileOutputStream. f)]
    (.write os bs)))

(defn- delete-tree! [^java.io.File f]
  (when (.exists f)
    (when (.isDirectory f)
      (doseq [^java.io.File c (.listFiles f)]
        (delete-tree! c)))
    (.delete f)))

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

;; TZDIR is read once at process startup and fixed for the lifetime of the
;; process (matching the JVM and keeping cache hits free of locks, getenv(), and
;; allocations). Changing TZDIR mid-process to a directory with a conflicting
;; zone of the same name must leave both already-cached and uncached TZif
;; lookups answering from the startup source, and an unrelated uncached lookup
;; must not clear the cache or flip earlier answers.
(let [tmp-dir (java.io.File. (System/getProperty "java.io.tmpdir")
                             (str "jolt-tzdir-mid-" (System/nanoTime)))
      saved-tzdir (c-getenv "TZDIR")]
  (try
    (write-bytes (java.io.File. tmp-dir "America/New_York")
                 (make-tzif2 19800 "+0530" "<+0530>-5:30"))
    (write-bytes (java.io.File. tmp-dir "America/Phoenix")
                 (make-tzif2 19800 "+0530" "<+0530>-5:30"))
    (write-bytes (java.io.File. tmp-dir "JoltTest/MidProcessOnly")
                 (make-tzif2 19800 "+0530" "<+0530>-5:30"))
    (check-eq "TZDIR fixed: baseline NY offset before mid-process TZDIR change"
              [(tzif "America/New_York" 1768478400)
               (jolt.host/tz-offset-seconds "America/New_York" 1768478400)]
              [-18000 -18000])
    (c-setenv "TZDIR" (.getAbsolutePath tmp-dir) 1)
    (check-eq "TZDIR fixed: cached zone ignores mid-process TZDIR change"
              [(tzif "America/New_York" 1768478400)
               (jolt.host/tz-offset-seconds "America/New_York" 1768478400)]
              [-18000 -18000])
    (check-eq "TZDIR fixed: uncached zones also ignore mid-process TZDIR and do not flip cached zones"
              [(tzif "JoltTest/MidProcessOnly" 1768478400)
               (tzif "America/Phoenix" 1768478400)
               (tzif "America/New_York" 1768478400)
               (jolt.host/tz-offset-seconds "America/New_York" 1768478400)]
              [nil -25200 -18000 -18000])
    (finally
      (if saved-tzdir (c-setenv "TZDIR" saved-tzdir 1) (c-unsetenv "TZDIR"))
      (delete-tree! tmp-dir))))

;; bionic's bundle: every zone's TZif bytes in one `tzdata` file behind an
;; index, at $ANDROID_TZDATA_ROOT/etc/tz/tzdata and then
;; $ANDROID_ROOT/usr/share/zoneinfo/tzdata. Two synthetic bundles, one at each
;; root, prove the index walk (first, middle and last entry), the order of the
;; two roots, the fall through to the second for a zone the first lacks, and
;; that a zone in neither, or behind a damaged index, is an ordinary miss.
;; Bundles are only consulted when startup TZDIR is unset; startup TZDIR
;; precedence + synthetic TZif files + seam tests run in a child process below.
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
      saved-b (c-getenv "ANDROID_ROOT")
      tzdir-1 (java.io.File. (System/getProperty "java.io.tmpdir")
                             (str "jolt-tzdir-child1-" (System/nanoTime)))
      tzdir-2 (java.io.File. (System/getProperty "java.io.tmpdir")
                             (str "jolt-tzdir-child2-" (System/nanoTime)))
      ;; type 0 is DST on purpose: before the first transition a v2 file uses
      ;; type 0 whatever it is (RFC 8536 3.2), a v1 file the first standard type
      seam-types [[3600 1 "AAA"] [0 0 "BBB"] [7200 0 "CCC"]]
      seam-trans [[1000000000 1] [1484000000 2]]          ; 2001-09-09, 2017-01-09
      seam-footer "<CCC>-2<DDD>-3,M3.5.0,M10.5.0/3"
      ny (java.io.File. "/usr/share/zoneinfo/America/New_York")
      ny-bytes (when (.isFile ny) (java.nio.file.Files/readAllBytes (.toPath ny)))
      cut (fn [^bytes bs n] (java.util.Arrays/copyOf bs (int n)))
      child-script (java.io.File. tzdir-2 "run-tzdir-child.clj")]
  (try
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
    ;; When startup TZDIR is unset, bionic bundles are consulted after /usr/share/zoneinfo.
    (let [startup-tzdir (c-getenv "TZDIR")]
      (if (or (nil? startup-tzdir) (empty? startup-tzdir))
        (do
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
                    [0 0 0]))
        (println (str "  .. (skipped in-process bundle checks: TZDIR=" (pr-str startup-tzdir) " was inherited)"))))

    ;; Startup TZDIR handling: synthetic TZif v2 files (Jn, n, negative DST,
    ;; permanent DST, negative transition hour, corrupt fallback), bionic bundle
    ;; exclusion under TZDIR, TZif seam (v1/v2, leap seconds, truncated files,
    ;; miss cap), and mid-process TZDIR change/unset staying pinned to startup.
    ;; Minimal probe zones keep tzp-tz-usable? true in the child even on hosts
    ;; without /usr/share/zoneinfo (e.g. Android bionic).
    (write-bytes (java.io.File. tzdir-1 "America/New_York")
                 (make-tzif2 -18000 "EST" "EST5EDT,M3.2.0,M11.1.0"))
    (write-bytes (java.io.File. tzdir-1 "Australia/Sydney")
                 (make-tzif2 39600 "AEDT" "AEST-10AEDT,M10.1.0,M4.1.0/3"))
    (write-bytes (java.io.File. tzdir-1 "UTC")
                 (make-tzif2 0 "UTC" "UTC0"))
    (write-bytes (java.io.File. tzdir-1 "JoltTest/FixedPlus")
                 (make-tzif2 19800 "+0530" "<+0530>-5:30"))
    (write-bytes (java.io.File. tzdir-1 "JoltTest/AfterChange")
                 (make-tzif2 10800 "+03" "<+03>-3"))
    ;; Negative DST (Ireland style): IST-1GMT0,M10.5.0,M3.5.0/1
    (write-bytes (java.io.File. tzdir-1 "JoltTest/NegDst")
                 (make-tzif2 3600 "IST" "IST-1GMT0,M10.5.0,M3.5.0/1"))
    ;; Julian Jn rule (no Feb 29): J60 is always Mar 1 (leap 2052 & non-leap 2050)
    (write-bytes (java.io.File. tzdir-1 "JoltTest/RuleJn")
                 (make-tzif2 -18000 "EST" "EST5EDT,J60/2,J305/2"))
    ;; Zero-based n rule (counts Feb 29): 59 is Feb 29 in leap 2052, Mar 1 in 2050
    (write-bytes (java.io.File. tzdir-1 "JoltTest/RuleN")
                 (make-tzif2 -18000 "EST" "EST5EDT,59/2,304/2"))
    ;; Permanent DST across year boundary
    (write-bytes (java.io.File. tzdir-1 "JoltTest/PermDst")
                 (make-tzif2 3600 "+01" "<+01>-1<+02>,0/0,J365/25"))
    ;; Negative transition hour (America/Nuuk's rule since 2023): DST starts at
    ;; -1:00 on the last Sunday of March, i.e. 23:00 the Saturday before.
    (write-bytes (java.io.File. tzdir-1 "JoltTest/NegHour")
                 (make-tzif2 -7200 "-02" "<-02>2<-01>,M3.5.0/-1,M10.5.0/0"))
    ;; Corrupt/truncated file -> must fall back cleanly without throwing
    (write-bytes (java.io.File. tzdir-1 "JoltTest/Corrupt") (.getBytes "TZif2bad" "UTF-8"))
    ;; Seam files
    (write-bytes (java.io.File. tzdir-1 "Seam/Trans")
                 (tzif-bytes {:version \2 :types seam-types :trans seam-trans :footer seam-footer}))
    (write-bytes (java.io.File. tzdir-1 "Seam/TransV1")
                 (tzif-bytes {:version 0 :types seam-types :trans seam-trans}))
    (write-bytes (java.io.File. tzdir-1 "Seam/Leap")
                 (tzif-bytes {:version \2 :types seam-types :trans seam-trans :footer seam-footer :leaps 1}))
    (when ny-bytes
      (write-bytes (java.io.File. tzdir-1 "Seam/Cut30") (cut ny-bytes 30))
      (write-bytes (java.io.File. tzdir-1 "Seam/CutHalf") (cut ny-bytes (quot (alength ny-bytes) 2)))
      (write-bytes (java.io.File. tzdir-1 "Seam/NoNewline") (cut ny-bytes (dec (alength ny-bytes)))))
    ;; Conflicting dir for mid-process TZDIR change check inside the child
    (write-bytes (java.io.File. tzdir-2 "JoltTest/FixedPlus")
                 (make-tzif2 3600 "+01" "<+01>-1"))
    (write-bytes (java.io.File. tzdir-2 "JoltTest/OnlyInDir2")
                 (make-tzif2 7200 "+02" "<+02>-2"))
    (write-bytes child-script
                 (.getBytes
                  (str "(ns jolt-tz-child-test)\n"
                       "(require '[jolt.ffi :as ffi])\n"
                       "(ffi/defcfn c-setenv \"setenv\" [:string :string :int] :int)\n"
                       "(ffi/defcfn c-unsetenv \"unsetenv\" [:string] :int)\n"
                       "(def failures (atom []))\n"
                       "(def tzif jolt.host/tz-tzif-offset-seconds)\n"
                       "(defn check [label got want]\n"
                       "  (print (str \"  .. \" label \"\\n\")) (flush)\n"
                       "  (when-not (= got want)\n"
                       "    (swap! failures conj (str label \": want \" (pr-str want) \" got \" (pr-str got)))))\n"
                       "(check \"TZDIR: custom fixed zone loaded from TZDIR\"\n"
                       "       (jolt.host/tz-offset-seconds \"JoltTest/FixedPlus\" 1768478400) 19800)\n"
                       "(check \"TZDIR: an old name with no file of its own is the zone it links to\"\n"
                       "  [(jolt.host/tz-offset-seconds \"US/Eastern\" 1768478400) (jolt.host/tz-offset-seconds \"US/Eastern\" 1782907506)\n"
                       "   (.getID (java.util.TimeZone/getTimeZone \"US/Eastern\"))]\n"
                       "  [-18000 -14400 \"US/Eastern\"])\n"
                       "(check \"TZDIR: negative DST winter/summer\"\n"
                       "       [(jolt.host/tz-offset-seconds \"JoltTest/NegDst\" 2525860800)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/NegDst\" 2541585600)]\n"
                       "       [0 3600])\n"
                       "(check \"TZDIR: Jn skips Feb 29 in leap year 2052\"\n"
                       "       [(jolt.host/tz-offset-seconds \"JoltTest/RuleJn\" 2592820800)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/RuleJn\" 2592907200)]\n"
                       "       [-18000 -14400])\n"
                       "(check \"TZDIR: n counts Feb 29 in leap year 2052\"\n"
                       "       [(jolt.host/tz-offset-seconds \"JoltTest/RuleN\" 2592820800)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/RuleN\" 2592734400)]\n"
                       "       [-14400 -18000])\n"
                       "(check \"TZDIR: permanent DST stays DST across Dec 31 / Jan 1\"\n"
                       "       [(jolt.host/tz-offset-seconds \"JoltTest/PermDst\" 2524604399)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/PermDst\" 2524604400)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/PermDst\" 2524608000)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/PermDst\" 2541585600)]\n"
                       "       [7200 7200 7200 7200])\n"
                       "(check \"TZDIR: negative transition hour, either side of both transitions\"\n"
                       "       [(jolt.host/tz-offset-seconds \"JoltTest/NegHour\" 2525860800)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/NegHour\" 2531955599)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/NegHour\" 2531955600)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/NegHour\" 2550704399)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltTest/NegHour\" 2550704400)]\n"
                       "       [-7200 -7200 -3600 -3600 -7200])\n"
                       "(check \"TZDIR: corrupt TZif file falls back cleanly\"\n"
                       "       (jolt.host/tz-offset-seconds \"JoltTest/Corrupt\" 1768478400) 0)\n"
                       "(check \"bundle: not consulted under TZDIR\"\n"
                       "       [(tzif \"JoltBundle/Unasked\" 1768478400)\n"
                       "        (jolt.host/tz-offset-seconds \"JoltBundle/Unasked\" 1768478400)\n"
                       "        (tzif \"JoltBundle/First\" 1768478400)]\n"
                       "       [nil 0 nil])\n"
                       "(check \"tzif seam: v2 transitions, either side of each, then the footer\"\n"
                       "       (mapv #(tzif \"Seam/Trans\" %) [999999999 1000000000 1483999999 1484000000 1500000000])\n"
                       "       [3600 0 0 7200 10800])\n"
                       "(check \"tzif seam: a v1-only file, no footer\"\n"
                       "       (mapv #(tzif \"Seam/TransV1\" %) [999999999 1000000000 1484000000 1500000000])\n"
                       "       [0 0 7200 7200])\n"
                       "(check \"tzif seam: a file with leap seconds is left to libc\"\n"
                       "       [(tzif \"Seam/Leap\" 1500000000) (integer? (jolt.host/tz-offset-seconds \"Seam/Leap\" 1500000000))]\n"
                       "       [nil true])\n"
                       (when ny-bytes
                         (str "(check \"tzif seam: truncated real files are refused, and the lookup still answers\"\n"
                              "       (vec (for [z [\"Seam/Cut30\" \"Seam/CutHalf\" \"Seam/NoNewline\"]]\n"
                              "              [(tzif z 1768478400) (integer? (jolt.host/tz-offset-seconds z 1768478400))]))\n"
                              "       [[nil true] [nil true] [nil true]])\n"))
                       "(check \"tzif seam: past the miss cap, parsed zones and misses still answer\"\n"
                       "       (do (dotimes [i 300] (jolt.host/tz-offset-seconds (str \"Seam/Missing\" i) 1768478400))\n"
                       "           [(tzif \"Seam/Trans\" 1500000000) (tzif \"Seam/Missing3\" 1768478400)\n"
                       "            (integer? (jolt.host/tz-offset-seconds \"Seam/Missing3\" 1768478400))])\n"
                       "       [10800 nil true])\n"
                       ;; Mid-process TZDIR change & unset must stay pinned to startup TZDIR.
                       "(c-setenv \"TZDIR\" " (pr-str (.getAbsolutePath tzdir-2)) " 1)\n"
                       "(check \"TZDIR fixed: startup-TZDIR process ignores mid-process TZDIR swap\"\n"
                       "       [(tzif \"JoltTest/FixedPlus\" 1768478400)\n"
                       "        (tzif \"JoltTest/OnlyInDir2\" 1768478400)\n"
                       "        (tzif \"JoltTest/AfterChange\" 1768478400)\n"
                       "        (tzif \"JoltTest/FixedPlus\" 1768478400)]\n"
                       "       [19800 nil 10800 19800])\n"
                       "(c-unsetenv \"TZDIR\")\n"
                       "(check \"TZDIR fixed: unsetting TZDIR mid-process stays pinned and does not enable bundles\"\n"
                       "       [(tzif \"JoltTest/FixedPlus\" 1768478400)\n"
                       "        (tzif \"JoltBundle/Second\" 1768478400)]\n"
                       "       [19800 nil])\n"
                       "(if (empty? @failures)\n"
                       "  (println \"CHILD-TZDIR-OK\")\n"
                       "  (do (doseq [f @failures] (println \"FAIL:\" f))\n"
                       "      (System/exit 1)))\n")
                  "UTF-8"))
    (let [jolt-exe (or (jolt.host/self-exe) (System/getenv "JOLT_EXE") "bin/jolt")
          pb (doto (java.lang.ProcessBuilder. [jolt-exe "run" (.getAbsolutePath child-script)])
               (.redirectErrorStream true))
          env (.environment pb)]
      (.remove env "TZ")
      (.put env "TZDIR" (.getAbsolutePath tzdir-1))
      (.put env "ANDROID_TZDATA_ROOT" (.getAbsolutePath root-a))
      (.put env "ANDROID_ROOT" (.getAbsolutePath root-b))
      (let [proc (.start pb)
            out (slurp (.getInputStream proc))
            code (.waitFor proc)]
        (print out)
        (flush)
        (check-eq "TZDIR child suite exited cleanly with CHILD-TZDIR-OK"
                  [code (boolean (re-find #"CHILD-TZDIR-OK" out))]
                  [0 true])))
    (finally
      (if saved-a (c-setenv "ANDROID_TZDATA_ROOT" saved-a 1) (c-unsetenv "ANDROID_TZDATA_ROOT"))
      (if saved-b (c-setenv "ANDROID_ROOT" saved-b 1) (c-unsetenv "ANDROID_ROOT"))
      (delete-tree! root-a)
      (delete-tree! root-b)
      (delete-tree! tzdir-1)
      (delete-tree! tzdir-2))))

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
