(ns ^{:jolt.api/internal true} jolt.time.impl
  "Machinery shared by the java.time value types.

  A value is an opaque host value table tagged with its type keyword and carrying its
  canonical fields. Equality, hashing, str/pr rendering, ordering, and instance?
  are supplied per type through jolt's value-semantics seams, so a java.time
  value compares, prints, and sorts like the real thing without being a map."
  (:require [jolt.host :as host]
            [jolt.time.util :as u]))

;; --- civil <-> days since the Unix epoch (Howard Hinnant's algorithms) -------
;; No portable UTC mktime, so epoch days are computed directly from y/m/d.

(defn days-from-civil
  "Days from 1970-01-01 to the proleptic-Gregorian date y/m/d."
  [y m d]
  (let [y2  (if (<= m 2) (dec y) y)
        era (quot (if (>= y2 0) y2 (- y2 399)) 400)
        yoe (- y2 (* era 400))
        doy (+ (quot (+ (* 153 (+ m (if (> m 2) -3 9))) 2) 5) (dec d))
        doe (+ (* yoe 365) (quot yoe 4) (- (quot yoe 100)) doy)]
    (+ (* era 146097) doe -719468)))

(defmacro with-civil
  "BODY with Y, M and D bound to the year, month and day that are Z days from
  1970-01-01. No vector carries them, so a hash that needs all three allocates nothing."
  [[y m d] z & body]
  `(let [z#   (+ (long ~z) 719468)
         era# (quot (if (>= z# 0) z# (- z# 146096)) 146097)
         doe# (- z# (* era# 146097))
         yoe# (quot (+ doe# (- (quot doe# 1460)) (quot doe# 36524) (- (quot doe# 146096))) 365)
         doy# (- doe# (+ (* 365 yoe#) (quot yoe# 4) (- (quot yoe# 100))))
         mp#  (quot (+ (* 5 doy#) 2) 153)
         ~d   (+ (- doy# (quot (+ (* 153 mp#) 2) 5)) 1)
         ~m   (+ mp# (if (< mp# 10) 3 -9))
         ~y   (+ yoe# (* era# 400) (if (<= ~m 2) 1 0))]
     ~@body))

(defn civil-from-days
  "Inverse of days-from-civil; returns [year month day]."
  [z]
  (with-civil [y m d] z [y m d]))

;; --- value machinery ---------------------------------------------------------

;; type-kw -> {:eq (fn [a b]) :hash (fn [v]) :str (fn [v]) :cmp (fn [a b]|nil)
;;             :classes #{class-name-strings} :enum? true-for-an-enum-type
;;             :class "the-class-name"}   ; optional: what (class v) answers, or a fn of v
;;                                        ; for a type whose values have classes of their own
(defonce ^:private registry (atom {}))

(def ^:private type-key :jolt.time/type)

(defn register-type!
  "Register value semantics for a java.time type keyword. :cmp may be nil for an
  unordered type; :classes lists every class/interface name the type satisfies
  (its own plus supertypes like Temporal/Comparable), simple and fully qualified.
  Serializable is added for all of them."
  [type-kw spec]
  (swap! registry assoc type-kw (update spec :classes conj "java.io.Serializable" "Serializable")))

(defn value
  "An opaque value of `type-kw` carrying `fields` (a map)."
  [type-kw fields]
  (host/value-table type-key type-kw fields))

(defn field [v k] (host/ref-get v k))
(defn type-of [v] (and (host/table? v) (host/ref-get v type-key)))

(defn- clock? [c] (= :jolt.time/clock (type-of c)))
(defn- zone? [c] (contains? #{:jolt.time/zone-id :jolt.time/zone-offset} (type-of c)))

;; Clock is the library's class. The name is kept out of the code that asks, since
;; `jolt build` takes a class named in code as a use of its provider, and the base
;; would then carry the library into every binary of a program that depends on it.
(def ^:private clock-class "java.time.Clock")
(defn- own-clock?
  "Is c a program's own Clock, a proxy of the class? Check IProxy before
  Class/forName so nil, ZoneOffset, ZoneId, and other non-proxies do not
  autoload java.time.Clock's provider (jolt.time.zoned) on every 0-arg now."
  [c]
  (and (instance? clojure.lang.IProxy c)
       (.isInstance (Class/forName clock-class) c)))

(defn- wall-nanos
  "The wall clock's epoch nanos."
  []
  (* 1000000 (System/currentTimeMillis)))

(defn clock-nanos
  "The epoch nanos a Clock reads, or the wall clock's for anything else, so a bare
  ZoneId reads the wall clock. The library's clocks carry their amount as :nanos;
  those of its releases before 0.0.22 have :ms alone."
  [c]
  (cond
    (clock? c)
    (let [amount #(or (field c :nanos) (* 1000000 (field c :ms)))]
      (case (field c :kind)
        :fixed  (amount)
        :offset (+ (clock-nanos (field c :base)) (amount))
        :tick   (let [n (clock-nanos (field c :base)) step (amount)]
                  (if (pos? step) (- n (u/floor-mod n step)) n))
        (wall-nanos)))
    (own-clock? c)
    (let [i (.instant c)] (+ (* u/nanos-per-sec (.getEpochSecond i)) (.getNano i)))
    :else (wall-nanos)))

(defn clock-millis
  "clock-nanos in millis. The library's releases before 0.0.22 read it."
  [c]
  (u/floor-div (clock-nanos c) 1000000))

(defn now-nanos
  "The epoch nanos Instant/now answers, for no argument or a Clock."
  ([] (wall-nanos))
  ([c]
   (cond (or (clock? c) (own-clock? c)) (clock-nanos c)
         (nil? c) (throw (NullPointerException. "clock"))
         :else (host/cast-throw c "java.time.Clock"))))

(defn- offset-nanos
  "ZONE's offset at the epoch second SECS, or the default zone's for nil.
  A ZoneOffset carries a fixed :secs offset, so reading it directly avoids
  loading ZoneRules / Instant for (LocalDate/now ZoneOffset/UTC)."
  [zone secs]
  (cond
    (nil? zone)
    (* u/nanos-per-sec (host/default-zone-offset secs))
    (= :jolt.time/zone-offset (type-of zone))
    (* u/nanos-per-sec (field zone :secs))
    :else
    (* u/nanos-per-sec (.getTotalSeconds (.getOffset (.getRules zone) (java.time.Instant/ofEpochSecond secs))))))

(defn local-now
  "[epoch-day nano-of-day] of a local `now`: the instant moved by the zone's offset at
  it. The zone is the default one, a Clock's own, or the ZoneId passed in place of a
  Clock. The library makes those, and their rules with them."
  ;; in millis, the clock's own unit: today's epoch nanos are past a fixnum
  ([] (let [ms    (System/currentTimeMillis)
            local (+ ms (* 1000 (host/default-zone-offset (u/floor-div ms 1000))))
            day   (u/floor-div local 86400000)]
        [day (* 1000000 (- local (* 86400000 day)))]))
  ([c]
   (let [zone  (cond (clock? c) (field c :zone)
                     (zone? c) c
                     (own-clock? c) (.getZone c)
                     (nil? c) (throw (NullPointerException. "zone"))
                     :else (throw (IllegalArgumentException. "No matching method now found taking 1 args")))
         nanos (if (zone? c) (wall-nanos) (clock-nanos c))
         local (+ nanos (offset-nanos zone (u/floor-div nanos u/nanos-per-sec)))]
     [(u/floor-div local u/nanos-per-day) (u/floor-mod local u/nanos-per-day)])))

;; java.time's compareTo answers the first field difference, a magnitude, not
;; its sign: LocalDate's is the year difference, then the month's, then the
;; day's. The :cmp fns build that from the per-field differences in order.
(defn first-nonzero [& cs] (or (some #(when-not (zero? %) %) cs) 0))

;; Instant and Duration: Long.compare on the seconds, then the nano difference.
(defn secs-nanos-cmp [a b]
  (let [na (mod a 1000000000) nb (mod b 1000000000)
        sa (quot (- a na) 1000000000) sb (quot (- b nb) 1000000000)]
    (if (= sa sb) (- na nb) (compare sa sb))))

(defn jt?
  "Is v one of our java.time values?"
  [v]
  (boolean (when-let [tk (type-of v)] (contains? @registry tk))))

(defn- spec-of [v] (get @registry (type-of v)))

(defn peer
  "B, the argument of A's isBefore, isAfter or isEqual, when SAME? takes it, else
  the JVM's exception for nil or a value of another class."
  [same? a b]
  (cond (same? b) b
        (nil? b) (throw (NullPointerException. "other"))
        :else (host/compare-refuse a b)))
(defn arg
  "V, the argument PARAM of a method that takes a CLS, when OK? takes it for one, else
  the JVM's exception for nil or for a value of another class."
  [ok? v cls param]
  (cond (ok? v) v
        (nil? v) (throw (NullPointerException. param))
        :else (host/cast-throw v cls)))
(defn compare-to "The compareTo method: compare, which nil is no value to." [a b]
  (if (nil? b) (throw (NullPointerException. "other")) (compare a b)))

(defn- same-type? [a b]
  (and (jt? a) (jt? b) (= (type-of a) (type-of b))))

;; --- the seams (installed once) ----------------------------------------------

;; The class name (class x)/(type x) reports per time type, and what protocol
;; dispatch keys on. Defined before install-seams!, which closes over it.
(def ^:private type->class
  {:jolt.time/month "java.time.Month" :jolt.time/day-of-week "java.time.DayOfWeek"
   :jolt.time/chrono-unit "java.time.temporal.ChronoUnit" :jolt.time/chrono-field "java.time.temporal.ChronoField"
   :jolt.time/value-range "java.time.temporal.ValueRange"
   :jolt.time/local-date "java.time.LocalDate" :jolt.time/local-time "java.time.LocalTime"
   :jolt.time/local-date-time "java.time.LocalDateTime"
   :jolt.time/duration "java.time.Duration" :jolt.time/period "java.time.Period"
   :jolt.time/year "java.time.Year" :jolt.time/year-month "java.time.YearMonth" :jolt.time/month-day "java.time.MonthDay"
   :jolt.time/instant "java.time.Instant"
   :jolt.time/zone-offset "java.time.ZoneOffset" :jolt.time/zone-id "java.time.ZoneRegion"
   :jolt.time/zone-rules "java.time.zone.ZoneRules"
   :jolt.time/zoned-date-time "java.time.ZonedDateTime" :jolt.time/offset-date-time "java.time.OffsetDateTime"
   :jolt.time/offset-time "java.time.OffsetTime"
   :jolt.time/temporal-adjuster "java.time.temporal.TemporalAdjuster"
   :jolt.time/dt-formatter "java.time.format.DateTimeFormatter"
   :jolt.time/locale "java.util.Locale" :jolt.time/format-style "java.time.format.FormatStyle"
   :jolt.time/dtf-builder "java.time.format.DateTimeFormatterBuilder"
   ;; each kind of Clock is a class of its own, a private one nested in Clock
   :jolt.time/clock (fn [c]
                      (case (host/ref-get c :kind)
                        :system "java.time.Clock$SystemClock" :fixed "java.time.Clock$FixedClock"
                        :offset "java.time.Clock$OffsetClock" :tick "java.time.Clock$TickClock"
                        "java.time.Clock"))})

(defn- class-name-of [x]
  (let [c (or (:class (spec-of x)) (get type->class (type-of x) "java.lang.Object"))]
    (if (fn? c) (c x) c)))

(defn- install-seams! []
  (__register-eq!
   (fn [a b] (or (jt? a) (jt? b)))
   (fn [a b] (boolean (and (same-type? a b) ((:eq (spec-of a)) a b)))))
  (__register-hash! jt? (fn [v] ((:hash (spec-of v)) v)))
  ;; str renders the value's toString. pr has no arm here: the host's default form,
  ;; #object[class 0xhash "toString"], is the JVM's for these too, enum constants
  ;; included. time-literals layers #time/… readable printing on top separately.
  (__register-str! jt? (fn [v] ((:str (spec-of v)) v)))
  (__register-compare!
   (fn [a b] (or (jt? a) (jt? b)))
   (fn [a b]
     ;; compareTo's cast refuses a value of another type, and a type with no
     ;; order is not Comparable at all: both are ClassCastExceptions on the JVM
     (let [cmp (:cmp (spec-of a))]
       (when-not (and cmp (same-type? a b))
         (jolt.host/compare-refuse a b))
       (cmp a b))))
  ;; java.lang.Object is answered here too, not just by the host's root rule: an
  ;; arm returns a DEFINITIVE false for any class the value's set does not list,
  ;; and a host whose root rule is consulted after the arms would otherwise read
  ;; that false and make (instance? Object v) — and (.cast Object v), which every
  ;; SCI interop argument goes through — fail (#985). Both spellings: Class.cast
  ;; passes "java.lang.Object", (instance? Object x) passes "Object".
  (__register-instance-check!
   (fn [class-name v]
     (when (jt? v)
       (boolean (or (contains? (:classes (spec-of v)) class-name)
                    (contains? #{"java.lang.Object" "Object"} class-name))))))
  ;; (class x)/(type x) and — crucially — protocol dispatch on these values, which
  ;; keys on value-host-tags. Without this a value's class is :object and
  ;; (extend-protocol P java.time.X …) never fires (tick extends its protocols this way).
  (__register-class!
   jt?
   ;; a type a library registers names its own class (:class); core's are here
   class-name-of
   (fn [x] (:classes (spec-of x)))))

;; --- shared lightweight formatting/unit helpers ------------------------------
;; Kept here so jolt.time.instant and jolt.time.amount need not eagerly require
;; jolt.time.local or jolt.time.enums; jolt.time.local re-exports these same
;; vars for backwards compatibility with callers referencing jolt.time.local/*.
(defn iso-date-str [ed]
  (let [[y m d] (civil-from-days ed)]
    (str (u/pad4 y) "-" (u/pad2 m) "-" (u/pad2 d))))

(defn from-dte!
  ([what x] (from-dte! what x nil))
  ([what x cause]
   (if (nil? x)
     (throw (jolt.host/throwable "java.lang.NullPointerException" "temporal"))
     (throw (jolt.host/throwable "java.time.DateTimeException"
                                 (str "Unable to obtain " what " from TemporalAccessor: "
                                      x " of type " (.getName (class x)))
                                 cause)))))

(defn date-arg "The epoch day of D, an argument that takes a LocalDate." [d]
  (field (arg #(= :jolt.time/local-date (type-of %)) d "java.time.LocalDate" "date") :epoch-day))

(defn unit-name [u]
  (cond (and (jt? u) (= :jolt.time/chrono-unit (type-of u))) (field u :name)
        (string? u) u
        (keyword? u) (name u)
        (jt? u) (field u :name)
        (nil? u) (throw (NullPointerException. "unit"))))

(defn truncation-nanos
  "The length truncatedTo cuts to, for a unit no longer than a day."
  [u]
  (let [div (u/chrono-unit-nanos (unit-name u))]
    (when (or (nil? div) (> div u/nanos-per-day))
      (throw (jolt.host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                                  "Unit is too large to be used for truncation")))
    div))

;; --- lazy temporal hooks -----------------------------------------------------
;; jolt.time.instant can load without eagerly pulling jolt.time.temporal (and
;; through it fields/amount/year). Callbacks registered via when-temporal! run
;; immediately if jolt.time.temporal is already loaded, or as soon as it loads.
(defonce ^:private temporal-state (atom {:api nil :hooks []}))

(defn when-temporal!
  "Run f with the temporal registration API map now if jolt.time.temporal has
  loaded, otherwise queue it to run when jolt.time.temporal finishes loading."
  [f]
  (let [st (swap! temporal-state
                  (fn [{:keys [api] :as s}]
                    (if api s (update s :hooks conj f))))]
    (when-let [api (:api st)]
      (f api))))

(defn notify-temporal-ready!
  "Called by jolt.time.temporal once its registration API is ready."
  [api]
  (let [pending (atom nil)]
    (swap! temporal-state
           (fn [s]
             (reset! pending (:hooks s))
             {:api api :hooks []}))
    (doseq [f @pending] (f api))))

(defonce ^:private installed (install-seams!))
