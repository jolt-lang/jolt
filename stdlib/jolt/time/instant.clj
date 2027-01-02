(ns jolt.time.instant
  "Instant — a nanosecond count from the epoch on the UTC timeline. atZone/atOffset
  are added by the zone namespace."
  (:require [jolt.time.impl :as impl]
            [jolt.time.util :as u])
  (:refer-clojure :exclude [inst?]))

(def ^:private nps u/nanos-per-sec)

(defn instant [nanos] (impl/value :jolt.time/instant {:nanos nanos}))
(def ^:private min-nanos (* (impl/days-from-civil -1000000000 1 1) 86400 nps))
(def ^:private max-nanos (+ (* (impl/days-from-civil 1000000000 12 31) 86400 nps) (* 86399 nps) 999999999))
(defn- bounded "An Instant of NANOS that arithmetic or a caller came up with." [nanos]
  (when-not (and (<= min-nanos nanos) (<= nanos max-nanos))
    (u/exact (u/floor-div nanos nps))
    (throw (jolt.host/throwable "java.time.DateTimeException" "Instant exceeds minimum or maximum instant")))
  (instant nanos))
(defn inst-nanos [x] (impl/field x :nanos))
(defn- epoch-millis [x] (u/exact (u/floor-div (inst-nanos x) 1000000)))
(defn inst? [x] (= :jolt.time/instant (impl/type-of x)))

(defn- iso-instant-str [en]
  (let [secs (u/floor-div en nps) nano (u/floor-mod en nps)
        ed (u/floor-div secs 86400) sod (u/floor-mod secs 86400)]
    (str (impl/iso-date-str ed) "T"
         (u/pad2 (quot sod 3600)) ":" (u/pad2 (mod (quot sod 60) 60)) ":" (u/pad2 (mod sod 60))
         (cond (zero? nano) ""
               (zero? (mod nano 1000000)) (str "." (u/frac-fixed nano 3))
               (zero? (mod nano 1000)) (str "." (u/frac-fixed nano 6))
               :else (str "." (u/frac-fixed nano 9)))
         "Z")))

(defn- scan-offset
  "ISO_INSTANT's offset from index i, read leniently as the JDK reads it: Z, or
  +HH then optional minutes then optional seconds, all with ':' or all without.
  A minute or second past 59 is left unread. [offset-seconds end]."
  [s i]
  (cond
    (u/char-at? s i \Z) [0 (inc i)]
    (not (and (< i (count s)) (#{\+ \-} (nth s i)))) (u/parse-fail-at s i)
    :else
    (let [h (or (u/two-digits s (inc i)) (u/parse-fail-at s i))
          colon (u/char-at? s (+ i 3) \:)
          sep (if colon 1 0)
          field (fn [j] (when (or (not colon) (u/char-at? s j \:))
                          (when-let [v (u/two-digits s (+ j sep))] (when (<= v 59) v))))
          mpos (+ i 3)
          m (field mpos)
          spos (+ mpos sep 2)
          sec (when m (field spos))]
      (when (> h 23)
        (throw (u/parse-exception (str "Text '" s "' could not be parsed: Value out of range: Hour[0-23], Minute[0-59], Second[0-59]"))))
      [(* (if (= \- (nth s i)) -1 1) (+ (* h 3600) (* (or m 0) 60) (or sec 0)))
       (cond sec (+ spos sep 2) m spos :else mpos)])))

(defn parse-iso-instant [s]
  (let [[y mo d e1] (u/scan-iso-date s 0)
        _ (when-not (u/char-at? s e1 \T) (u/parse-fail-at s e1))
        [h mi sec nano e2] (u/scan-iso-time s (inc e1) true)
        [off e3] (scan-offset s e2)]
    (u/parse-end! s e3)
    ;; ISO_INSTANT reads 24:00:00 as the next midnight and 23:59:60 as :59; any
    ;; other field out of range, offset past 18 hours included, fails at index 0
    (let [[h sec day] (cond (and (= h 24) (= mi 0) (= sec 0) (= nano 0)) [0 0 1]
                            (and (= h 23) (= mi 59) (= sec 60)) [23 59 0]
                            :else [h sec 0])]
      ;; a year past LocalDate's but within Instant's is read, so the day is checked
      ;; in the year's 400-year cycle
      (try (u/check-date (u/floor-mod y 400) mo d) (u/check-time h mi sec nano)
           (catch java.time.DateTimeException _ (u/parse-fail-at s 0)))
      (when-not (<= (* -18 3600) off (* 18 3600)) (u/parse-fail-at s 0))
      (let [nanos (- (+ (* (+ (impl/days-from-civil y mo d) day) u/nanos-per-day) (u/hmsn->nano h mi sec nano))
                     (* off nps))]
        (when-not (and (<= min-nanos nanos) (<= nanos max-nanos))
          (u/parse-fail-unobtainable s "Instant" (str "MicroOfSecond=" (quot nano 1000) ", NanoOfSecond=" nano
                                                      ", InstantSeconds=" (u/floor-div nanos nps)
                                                      ", MilliOfSecond=" (quot nano 1000000))))
        nanos))))

(defn- inst-hash [x] (let [n (inst-nanos x)] (u/secs-nanos-hash (u/floor-div n nps) (u/floor-mod n nps))))
(impl/register-type! :jolt.time/instant
  {:eq   (fn [a b] (= (inst-nanos a) (inst-nanos b)))
   :hash inst-hash
   :str  (fn [x] (iso-instant-str (inst-nanos x)))
   :cmp  (fn [a b] (impl/secs-nanos-cmp (inst-nanos a) (inst-nanos b)))
   :classes #{"java.time.Instant" "Instant"
              "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.time.temporal.TemporalAdjuster" "TemporalAdjuster"
              "java.lang.Comparable" "Comparable"}})

;; clojure.core's Inst protocol, as core_instant18.clj extends it on the JVM once
;; java.time.Instant exists: inst? and inst-ms answer for an Instant from here.
(extend-protocol Inst
  java.time.Instant
  (inst-ms* [i] (epoch-millis i)))

(__register-class-methods! :jolt.time/instant
  {"getEpochSecond" (fn [x] (u/floor-div (inst-nanos x) nps))
   "getNano"     (fn [x] (u/floor-mod (inst-nanos x) nps))
   "toEpochMilli" epoch-millis
   "plusMillis"  (fn [x n] (bounded (+ (inst-nanos x) (* (u/->long n) 1000000))))
   "minusMillis" (fn [x n] (bounded (- (inst-nanos x) (* (u/->long n) 1000000))))
   "plusSeconds" (fn [x n] (bounded (+ (inst-nanos x) (* (u/->long n) nps))))
   "minusSeconds" (fn [x n] (bounded (- (inst-nanos x) (* (u/->long n) nps))))
   "plusNanos"   (fn [x n] (bounded (+ (inst-nanos x) (u/->long n))))
   "minusNanos"  (fn [x n] (bounded (- (inst-nanos x) (u/->long n))))
   "isBefore"    (fn [x o] (< (inst-nanos x) (inst-nanos (impl/peer inst? x o))))
   "isAfter"     (fn [x o] (> (inst-nanos x) (inst-nanos (impl/peer inst? x o))))
   "compareTo"   impl/compare-to
   "equals"      (fn [x o] (and (inst? o) (= (inst-nanos x) (inst-nanos o))))
   "hashCode"    inst-hash
   "truncatedTo" (fn [x unit] (let [d (impl/truncation-nanos unit)] (instant (* (u/floor-div (inst-nanos x) d) d))))
   "toString"    (fn [x] (iso-instant-str (inst-nanos x)))})

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))
(statics! ["Instant" "java.time.Instant"]
  {"now"          (fn [& args] (instant (apply impl/now-nanos args)))
   "ofEpochMilli" (fn [ms] (instant (* (u/->long ms) 1000000)))
   "ofEpochSecond" (fn ([s] (bounded (* (u/->long s) nps)))
                       ([s nano] (bounded (+ (* (u/->long s) nps) (u/->long nano)))))
   "parse"        (fn [s & _] (instant (parse-iso-instant (u/text-arg s))))
   ;; the JDK reads INSTANT_SECONDS and NANO_OF_SECOND: a local date/time has
   ;; no instant, so it is the DateTimeException with get's miss as the cause
   "from"         (fn [t] (cond
                            (nil? t) (impl/from-dte! "Instant" t)
                            (= :jolt.time/instant (impl/type-of t)) t
                            :else
                            (try (instant (+ (* (.getLong t java.time.temporal.ChronoField/INSTANT_SECONDS) nps)
                                             (.get t java.time.temporal.ChronoField/NANO_OF_SECOND)))
                                 (catch java.time.DateTimeException e (impl/from-dte! "Instant" t e)))))
   "EPOCH"        (instant 0)
   "MIN"          (instant min-nanos)
   "MAX"          (instant max-nanos)})

;; wire Instant into the generic temporal machinery once jolt.time.temporal loads
(impl/when-temporal!
  (fn [{:keys [generic-methods register-plus-nanos! register-plus-unit!
               register-between! register-with-field! register-get-field!
               unsupported-unit! unsupported-field!]}]
    (__register-class-methods! :jolt.time/instant generic-methods)
    (register-plus-nanos! :jolt.time/instant (fn [x nanos] (bounded (+ (inst-nanos x) nanos))))
    (let [own-unit-nanos (fn [un]
                           (let [nanos (u/chrono-unit-nanos un)]
                             (if (and nanos (<= nanos u/nanos-per-day)) nanos (unsupported-unit! un))))]
      (register-plus-unit! :jolt.time/instant
        (fn [x n un]
          (let [d (own-unit-nanos un)]
            (when (> d nps) (u/exact (* n (quot d nps))))
            (bounded (+ (inst-nanos x) (* n d))))))
      (register-between! :jolt.time/instant
        (fn [un a b]
          (let [d (own-unit-nanos un)]
            (u/exact (quot (- (inst-nanos (Instant/from b)) (inst-nanos a)) d))))))
    (register-with-field! :jolt.time/instant
      (fn [x fl v]
        (let [secs (u/floor-div (inst-nanos x) nps) with-nano (fn [nano] (instant (+ (* secs nps) nano)))]
          (case fl
            "INSTANT_SECONDS" (bounded (+ (* v nps) (u/floor-mod (inst-nanos x) nps)))
            "NANO_OF_SECOND" (with-nano v)
            "MICRO_OF_SECOND" (with-nano (* v 1000))
            "MILLI_OF_SECOND" (with-nano (* v 1000000))
            (unsupported-field! fl)))))
    (register-get-field! :jolt.time/instant
      (fn [x fl] (case fl
                   "INSTANT_SECONDS" (u/floor-div (inst-nanos x) nps)
                   "NANO_OF_SECOND"  (u/floor-mod (inst-nanos x) nps)
                   "MILLI_OF_SECOND" (u/floor-div (u/floor-mod (inst-nanos x) nps) 1000000)
                   "MICRO_OF_SECOND" (u/floor-div (u/floor-mod (inst-nanos x) nps) 1000)
                   (unsupported-field! fl))))))

;; the deferred LocalDateTime.toInstant: now that Instant exists
(__register-class-methods! :jolt.time/local-date-time
  {"toInstant" (fn ([x off]
                    (when (nil? off) (throw (NullPointerException. "offset")))
                    (instant (+ (* (- (* (impl/field x :epoch-day) 86400) (.getTotalSeconds off)) nps)
                                (impl/field x :nod))))
                   ;; not a method of the JVM's; jolt-lang/time reads it as UTC
                   ([x] (instant (* (+ (* (impl/field x :epoch-day) 86400000)
                                       (quot (impl/field x :nod) 1000000))
                                    1000000))))})

(defn- from-arg [i method]
  (impl/arg inst? i "java.time.Instant"
            (str "Cannot invoke \"java.time.Instant." method "()\" because \"instant\" is null")))
;; java.util.Date/from a library Instant (tick's t/inst goes through this). Builds
;; a Date via its core (#inst-layer) constructor from the instant's epoch millis.
(statics! ["Date" "java.util.Date"]
  {"from" (fn [i]
            (let [ms (u/floor-div (inst-nanos (from-arg i "toEpochMilli")) 1000000)]
              (when-not (and (<= -1000000000000000000 ms) (<= ms 1000000000000000000))
                (try (u/exact ms) (catch ArithmeticException e (throw (IllegalArgumentException. e)))))
              (java.util.Date. ms)))})
;; java.sql.Timestamp/from(Instant), the SQL counterpart of Date/from. Timestamp is
;; millisecond-resolution on jolt, so the sub-millisecond digits truncate as they
;; do in clojure.instant's read-instant-timestamp.
(statics! ["java.sql.Timestamp" "Timestamp"]
  {"from" (fn [i]
             (let [n (inst-nanos (from-arg i "getEpochSecond")) ms (u/floor-div n 1000000)]
               (java.sql.Timestamp.
                 (if (<= -1000000000000000000 ms 1000000000000000000)
                   ms
                   ;; the JDK's constructor wraps a count of ms past a long, at
                   ;; the whole second and again with the fraction
                   (let [s (u/wrap-long (* (u/floor-div n nps) 1000))]
                     (u/wrap-long (+ (- s (u/floor-mod s 1000)) (u/floor-mod ms 1000))))))))})

;; make the #inst/Date layer's Date.toInstant etc. yield THIS instant, so a Date
;; and a library instant compare and print as one representation. The hook is
;; a static reference: jolt.host/set-instant-ctor! is defined by the host that
;; autoloads this namespace (inst-time.ss), and looking it up with `resolve` at
;; load time made every app that reaches java.time resolve a var by name — the
;; one thing `jolt build --tree-shake` cannot follow, so each kept every def and
;; the compiler image for this one form.
(jolt.host/set-instant-ctor! (fn [nanos] (instant nanos)))
