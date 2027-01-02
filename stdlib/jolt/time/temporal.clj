(ns jolt.time.temporal
  "The generic temporal machinery: plus/minus/until/get/getLong/with/isSupported/
  range across the temporal types, TemporalAdjusters, and the TemporalAmount /
  ChronoUnit / ChronoField operations that reach into a temporal. Registered
  additively onto the types the local/amount/year namespaces define; the instant
  namespace extends these with its own branches. A temporal from anywhere else (the
  library's zoned types) is reached through its own plus/with/until/getLong."
  (:require [jolt.time.impl :as impl :refer [civil-from-days]]
            [jolt.time.util :as u]
            [jolt.time.enums :as e]
            [jolt.time.fields :as f]
            [jolt.time.local :as l]
            [jolt.time.amount :as a]
            [jolt.time.year :as y]))

(defn- tof [t] (impl/type-of t))
(def ^:private DATE :jolt.time/local-date)
(def ^:private TIME :jolt.time/local-time)
(def ^:private DT   :jolt.time/local-date-time)
(def ^:private YM   :jolt.time/year-month)
(def ^:private YEAR :jolt.time/year)
(def ^:private INSTANT :jolt.time/instant)

;; --- the fields and units, by name ---------------------------------------------
;; IsoFields' and JulianFields' constants live beside ChronoField's and ChronoUnit's:
;; every operation below works on the constant's name.
(defn- constant [kind nm] (impl/value kind {:name nm}))
(def ^:private iso-units
  (into {} (map (fn [nm] [nm (constant :jolt.time/iso-unit nm)])) ["WEEK_BASED_YEARS" "QUARTER_YEARS"]))
(def ^:private iso-field-names ["DAY_OF_QUARTER" "QUARTER_OF_YEAR" "WEEK_OF_WEEK_BASED_YEAR" "WEEK_BASED_YEAR"])
(def ^:private julian-field-names ["JULIAN_DAY" "MODIFIED_JULIAN_DAY" "RATA_DIE"])
(def ^:private other-fields
  (into {} (concat (map (fn [nm] [nm (constant :jolt.time/iso-field nm)]) iso-field-names)
                   (map (fn [nm] [nm (constant :jolt.time/julian-field nm)]) julian-field-names))))
(defn- unit-of [nm] (or (iso-units nm) (e/chrono-unit nm)))
(defn- field-of [nm] (or (other-fields nm) (e/chrono-field nm)))

(def ^:private unit-kinds #{:jolt.time/chrono-unit :jolt.time/iso-unit})
(def ^:private field-kinds #{:jolt.time/chrono-field :jolt.time/iso-field :jolt.time/julian-field})
(defn- nm-of [x] (if (impl/jt? x) (impl/field x :name) (u/upper (name x))))

(defn unsupported-field! [field] (f/unsupported-field! field))
(defn- temporal-arg
  "T, an argument that takes a Temporal, asked once T has turned out to be none of the
  types this file adds to. A MonthDay, a Month and a DayOfWeek are not Temporals."
  [t]
  (impl/arg #(instance? java.time.temporal.Temporal %) t "java.time.temporal.Temporal" "temporal"))

;; --- isSupported -------------------------------------------------------------
(def ^:private own-fields
  {YEAR #{"YEAR" "YEAR_OF_ERA" "ERA"}
   YM #{"YEAR" "MONTH_OF_YEAR" "PROLEPTIC_MONTH" "YEAR_OF_ERA" "ERA"}
   :jolt.time/month-day #{"MONTH_OF_YEAR" "DAY_OF_MONTH"}
   :jolt.time/month #{"MONTH_OF_YEAR"}
   :jolt.time/day-of-week #{"DAY_OF_WEEK"}
   INSTANT #{"INSTANT_SECONDS" "NANO_OF_SECOND" "MICRO_OF_SECOND" "MILLI_OF_SECOND"}})
(def ^:private time-units #{"NANOS" "MICROS" "MILLIS" "SECONDS" "MINUTES" "HOURS" "HALF_DAYS"})
(def ^:private year-units #{"YEARS" "DECADES" "CENTURIES" "MILLENNIA" "ERAS"})
(def ^:private own-units
  {DATE (into #{"DAYS" "WEEKS" "MONTHS"} year-units)
   TIME time-units
   DT (into (into #{"DAYS" "WEEKS" "MONTHS"} year-units) time-units)
   YM (conj year-units "MONTHS")
   YEAR year-units
   INSTANT (conj time-units "DAYS")})

;; what an IsoFields or JulianFields field needs of its temporal
(defn- needs [field]
  (case field
    "DAY_OF_QUARTER" ["DAY_OF_YEAR" "MONTH_OF_YEAR" "YEAR"]
    "QUARTER_OF_YEAR" ["MONTH_OF_YEAR"]
    ["EPOCH_DAY"]))
(defn supports-field? [t field]
  (let [fl (u/upper field)]
    (if (other-fields fl)
      (every? #(supports-field? t %) (needs fl))
      (condp = (tof t)
        DATE (contains? u/date-based-fields fl)
        TIME (contains? f/time-fields fl)
        DT (or (contains? u/date-based-fields fl) (contains? f/time-fields fl))
        (if-let [own (own-fields (tof t))]
          (contains? own fl)
          (boolean (.isSupported t (field-of fl))))))))
(defn supports-unit? [t unit]
  (let [un (u/upper unit)]
    (if-let [own (own-units (tof t))]
      (if (iso-units un) (supports-field? t "EPOCH_DAY") (contains? own un))
      (boolean (.isSupported (temporal-arg t) (unit-of un))))))

;; --- get ---------------------------------------------------------------------
(defonce get-field-fns (atom {}))
(defn register-get-field! [type-kw g] (swap! get-field-fns assoc type-kw g))

(defn- year-field [yr fl]
  (case fl "YEAR" yr "YEAR_OF_ERA" (f/year-of-era yr) "ERA" (f/era yr) (unsupported-field! fl)))

(declare get-field)
;; an IsoFields or JulianFields field of a temporal that is not a date, read off the
;; ChronoField it needs; the exception names the field itself, but a Julian field
;; only reads the epoch day, so it is EpochDay that the temporal lacks
(defn- get-derived [t fl]
  (cond
    (f/julian-offset fl) (+ (get-field t "EPOCH_DAY") (f/julian-offset fl))
    (not (supports-field? t fl)) (unsupported-field! fl)
    (= fl "QUARTER_OF_YEAR") (f/quarter-of (get-field t "MONTH_OF_YEAR"))
    :else (f/date-field (get-field t "EPOCH_DAY") fl)))

(defn get-field "T's value for the field named FIELD, as getLong answers it." [t field]
  (let [fl (u/upper field)]
    (condp = (tof t)
      DATE (f/date-field (l/ld-epoch-day t) fl)
      DT (if (f/time-fields fl) (f/time-field (l/ldt-nod t) fl) (f/date-field (l/ldt-epoch-day t) fl))
      TIME (f/time-field (l/lt-nano-of-day t) fl)
      (if (other-fields fl)
        (get-derived t fl)
        (condp = (tof t)
          YEAR (year-field (y/year-val t) fl)
          YM (case fl
               "MONTH_OF_YEAR" (y/ym-month t)
               "PROLEPTIC_MONTH" (+ (* (y/ym-year t) 12) (dec (y/ym-month t)))
               (year-field (y/ym-year t) fl))
          :jolt.time/month-day (case fl "MONTH_OF_YEAR" (y/md-month t) "DAY_OF_MONTH" (y/md-day t) (unsupported-field! fl))
          :jolt.time/month (if (= fl "MONTH_OF_YEAR") (e/month-val t) (unsupported-field! fl))
          :jolt.time/day-of-week (if (= fl "DAY_OF_WEEK") (e/dow-val t) (unsupported-field! fl))
          (if-let [g (get @get-field-fns (tof t))]
            (g t fl)
            (.getLong t (field-of fl))))))))

;; The fields whose values get, an int, cannot answer.
(def ^:private long-fields
  #{"EPOCH_DAY" "PROLEPTIC_MONTH" "NANO_OF_DAY" "MICRO_OF_DAY" "JULIAN_DAY" "MODIFIED_JULIAN_DAY" "RATA_DIE"})
(defn- date-time-error! [msg] (throw (jolt.host/throwable "java.time.DateTimeException" msg)))
(defn- get-int [t field]
  (let [fl (nm-of field)
        use-long! (fn [shown] (throw (jolt.host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                                                          (str "Invalid field " shown " for get() method, use getLong() instead"))))]
    (if-not (long-fields fl)
      (if (= fl "INSTANT_SECONDS") (unsupported-field! fl) (get-field t fl))
      (cond
        (not (supports-field? t fl))
        (if (f/julian-offset fl) (date-time-error! (str "Unsupported field: " (u/field-label fl))) (unsupported-field! fl))
        (f/julian-offset fl) (use-long! (u/field-label fl))
        (= YM (tof t)) (e/check-int-value (e/field-range fl) fl (get-field t fl))
        :else (use-long! (str "'" (u/field-label fl) "'"))))))

;; --- plus by unit ------------------------------------------------------------
;; extensible per type: the instant namespace assoc's its own fn in.
(defonce plus-unit-fns (atom {}))
(defn register-plus-unit! [type-kw g] (swap! plus-unit-fns assoc type-kw g))

(def ^:private unit-years {"YEARS" 1 "DECADES" 10 "CENTURIES" 100 "MILLENNIA" 1000})

(declare with-field plus-unit)
(defn- date-plus [d n un]
  (case un
    "DAYS" (l/ld-plus-days d n)
    "WEEKS" (l/ld-plus-days d (* 7 n))
    "MONTHS" (l/ld-plus-months d n)
    "ERAS" (with-field d "ERA" (u/exact (+ (get-field d "ERA") n)))
    (if-let [years (unit-years un)] (l/ld-plus-years d (u/exact (* years n))) (f/unsupported-unit! un))))
(defn- ym-plus [t n un]
  (case un
    "MONTHS" (y/year-month (y/ym-year t) (+ (y/ym-month t) n))
    "ERAS" (with-field t "ERA" (u/exact (+ (get-field t "ERA") n)))
    (if-let [years (unit-years un)] (y/year-month (+ (y/ym-year t) (u/exact (* years n))) (y/ym-month t)) (f/unsupported-unit! un))))
(defn- year-plus [t n un]
  (if (= un "ERAS")
    (with-field t "ERA" (u/exact (+ (get-field t "ERA") n)))
    (if-let [years (unit-years un)] (y/year (+ (y/year-val t) (u/exact (* years n)))) (f/unsupported-unit! un))))
(defn- time-nanos [n un] (if (time-units un) (* n (u/chrono-unit-nanos un)) (f/unsupported-unit! un)))

(defn plus-unit [t n unit]
  (let [un (u/upper unit)]
    (case un
      ;; IsoFields.Unit.addTo: the whole years first, which can clamp a leap day
      "QUARTER_YEARS" (-> t (plus-unit (quot n 4) "YEARS") (plus-unit (* 3 (rem n 4)) "MONTHS"))
      "WEEK_BASED_YEARS" (with-field t "WEEK_BASED_YEAR" (u/exact (+ (get-field t "WEEK_BASED_YEAR") n)))
      (condp = (tof t)
        DATE (date-plus t n un)
        TIME (l/lt-plus t (time-nanos n un))
        DT (if (time-units un)
             (l/ldt-plus-nanos t (time-nanos n un))
             (l/ldt-combine (date-plus (l/ldt-date t) n un) (l/ldt-time t)))
        YM (ym-plus t n un)
        YEAR (year-plus t n un)
        (if-let [g (get @plus-unit-fns (tof t))]
          (g t n un)
          (.plus (temporal-arg t) n (unit-of un)))))))
(defn- minus-unit "T minus N of a unit; there is no long that negates the least one." [t n unit]
  (if (= n Long/MIN_VALUE)
    (-> t (plus-unit Long/MAX_VALUE unit) (plus-unit 1 unit))
    (plus-unit t (- n) unit)))

;; --- plus a Duration or a Period ----------------------------------------------
(defonce plus-nanos-fns (atom {}))
(defn register-plus-nanos! [type-kw g] (swap! plus-nanos-fns assoc type-kw g))
(defn plus-nanos "T plus a Duration of NANOS: its seconds, then what is left." [t nanos]
  (condp = (tof t)
    TIME (l/lt-plus t nanos)
    DT (l/ldt-plus-nanos t nanos)
    (if-let [g (get @plus-nanos-fns (tof t))]
      (g t nanos)
      (let [t (when-not (and (nil? t) (zero? nanos)) (temporal-arg t)) ; no nanos to nil is nil on the JVM
            secs (u/floor-div nanos u/nanos-per-sec) left (u/floor-mod nanos u/nanos-per-sec)
            t (if (zero? secs) t (plus-unit t secs "SECONDS"))]
        (if (zero? left) t (plus-unit t left "NANOS"))))))

(defn plus-period "T plus SIGN times the Period P: years and months as one step, then days." [t p sign]
  (let [years (* sign (a/per-years p)) months (* sign (a/per-months p)) days (* sign (a/per-days p))
        t (cond (zero? months) (if (zero? years) t (plus-unit t years "YEARS"))
                (zero? (+ (* 12 years) months)) t
                :else (plus-unit t (+ (* 12 years) months) "MONTHS"))]
    (if (zero? days) t (plus-unit t days "DAYS"))))

(defn- plus-amount [t amt sign]
  (cond
    (a/dur? amt) (plus-nanos t (* sign (a/dur-total-nanos amt)))
    (a/per? amt) (plus-period t amt sign)
    (pos? sign) (.addTo amt t)
    :else (.subtractFrom amt t)))

;; --- unit-between ------------------------------------------------------------
(defn date-months-between [da db]
  (let [[y1 m1 d1] (civil-from-days da) [y2 m2 d2] (civil-from-days db)
        months (- (+ (* y2 12) m2) (+ (* y1 12) m1))]
    (cond (and (pos? months) (< d2 d1)) (dec months)
          (and (neg? months) (> d2 d1)) (inc months)
          :else months)))

(defonce between-fns (atom {}))
(defn register-between! [type-kw g] (swap! between-fns assoc type-kw g))

(defn- date-between [un a b]
  (let [da (l/ld-epoch-day a) db (l/ld-epoch-day b)]
    (case un
      "DAYS" (- db da)
      "WEEKS" (quot (- db da) 7)
      "MONTHS" (date-months-between da db)
      "ERAS" (- (f/date-field db "ERA") (f/date-field da "ERA"))
      (if-let [years (unit-years un)] (quot (date-months-between da db) (* 12 years)) (f/unsupported-unit! un)))))
(defn- dt-between [un a b]
  (if (time-units un)
    (u/exact (quot (- (a/temporal-nanos b) (a/temporal-nanos a)) (u/chrono-unit-nanos un)))
    ;; whole days: a last day the time of day has not completed does not count
    (let [da (l/ldt-epoch-day a) db (l/ldt-epoch-day b) na (l/ldt-nod a) nb (l/ldt-nod b)]
      (date-between un (l/ldt-date a)
                    (l/local-date (cond (and (> db da) (< nb na)) (dec db)
                                        (and (< db da) (> nb na)) (inc db)
                                        :else db))))))
(defn- year-between [un months year-a year-b]
  (cond (= un "ERAS") (- (f/era year-b) (f/era year-a))
        (unit-years un) (quot months (* 12 (unit-years un)))
        (= un "MONTHS") months
        :else (f/unsupported-unit! un)))
(defn- ym-between [un a b]
  (year-between un (- (get-field b "PROLEPTIC_MONTH") (get-field a "PROLEPTIC_MONTH")) (y/ym-year a) (y/ym-year b)))
(defn- years-between [un a b]
  (if (= un "MONTHS") (f/unsupported-unit! un)
    (year-between un (* 12 (- (y/year-val b) (y/year-val a))) (y/year-val a) (y/year-val b))))
(defn- time-between [un a b]
  (quot (- (l/lt-nano-of-day b) (l/lt-nano-of-day a)) (time-nanos 1 un)))

(defn unit-between "The whole units named UNIT from A to B, which is first made one of A's type." [unit a b]
  (let [un (u/upper unit)]
    (condp = (tof a)
      DATE (let [b (if (l/ld? b) b (LocalDate/from (temporal-arg b)))]
             (case un
               "QUARTER_YEARS" (quot (date-between "MONTHS" a b) 3)
               "WEEK_BASED_YEARS" (- (get-field b "WEEK_BASED_YEAR") (get-field a "WEEK_BASED_YEAR"))
               (date-between un a b)))
      (let [of-a? (= (tof a) (tof b))
            b (if of-a? b
                (let [b (temporal-arg b)]
                  (condp = (tof a)
                    DT (LocalDateTime/from b)
                    TIME (LocalTime/from b)
                    YM (.from YearMonth b)
                    YEAR (.from Year b)
                    INSTANT (Instant/from b)
                    b)))
            between (condp = (tof a) DT dt-between TIME time-between YM ym-between YEAR years-between
                      (get @between-fns (tof a)))]
        (cond
          (nil? between) (.until (temporal-arg a) b (unit-of un))
          (= un "QUARTER_YEARS") (quot (between "MONTHS" a b) 3)
          (= un "WEEK_BASED_YEARS") (- (get-field b "WEEK_BASED_YEAR") (get-field a "WEEK_BASED_YEAR"))
          :else (between un a b))))))

;; --- with --------------------------------------------------------------------
(defonce with-field-fns (atom {}))
(defn register-with-field! [type-kw g] (swap! with-field-fns assoc type-kw g))

(defn- with-year-field [yr fl v]
  (case fl
    "YEAR" v
    "YEAR_OF_ERA" (if (pos? yr) v (- 1 v))
    "ERA" (if (= v (f/era yr)) yr (- 1 yr))
    (unsupported-field! fl)))
(defn- with-chrono [t fl v]
  (condp = (tof t)
    DATE (f/with-date-field t fl v)
    TIME (f/with-time-field t fl v)
    DT (if (f/time-fields fl)
         (l/ldt-combine (l/ldt-date t) (f/with-time-field (l/ldt-time t) fl v))
         (l/ldt-combine (f/with-date-field (l/ldt-date t) fl v) (l/ldt-time t)))
    YM (case fl
         "MONTH_OF_YEAR" (y/ym-of (y/ym-year t) v)
         "PROLEPTIC_MONTH" (y/year-month 0 (inc v))
         (y/ym-of (with-year-field (y/ym-year t) fl v) (y/ym-month t)))
    YEAR (y/year (with-year-field (y/year-val t) fl v))
    (if-let [g (get @with-field-fns (tof t))]
      (g t fl v)
      (.with (temporal-arg t) (field-of fl) v))))
;; IsoFields' adjustInto, each in terms of the ChronoField or unit it moves
(defn- with-iso [t fl v]
  (case fl
    "DAY_OF_QUARTER" (let [cur (get-field t fl)]
                       (e/check-value fl v)
                       (with-field t "DAY_OF_YEAR" (+ (get-field t "DAY_OF_YEAR") (- v cur))))
    "QUARTER_OF_YEAR" (let [cur (get-field t fl)]
                        (e/check-value fl v)
                        (with-field t "MONTH_OF_YEAR" (+ (get-field t "MONTH_OF_YEAR") (* 3 (- v cur)))))
    "WEEK_OF_WEEK_BASED_YEAR" (do (e/check-value fl v) (plus-unit t (- v (get-field t fl)) "WEEKS"))
    (do (when-not (supports-field? t fl) (unsupported-field! fl))
        (e/check-value fl v)
        (with-field t "EPOCH_DAY" (f/with-week-based-year (get-field t "EPOCH_DAY") v)))))

(defn with-field [t field v]
  (let [fl (u/upper field)]
    (cond
      (f/julian-offset fl) (do (e/check-julian fl v) (with-field t "EPOCH_DAY" (- v (f/julian-offset fl))))
      (other-fields fl) (with-iso t fl v)
      :else (do (e/check-value fl v) (with-chrono t fl v)))))

;; --- range -------------------------------------------------------------------
(defn temporal-range [t field]
  (let [fl (u/upper field)]
    (when-not (supports-field? t fl)
      (if (f/julian-offset fl)
        (date-time-error! (str "Unsupported field: " (u/field-label fl)))
        (unsupported-field! fl)))
    (condp = (tof t)
      DATE (f/date-range (l/ld-epoch-day t) fl)
      DT (if (f/time-fields fl) (e/field-range fl) (f/date-range (l/ldt-epoch-day t) fl))
      (let [yr (condp = (tof t) YM (y/ym-year t) YEAR (y/year-val t) nil)]
        (cond
          (and yr (= fl "YEAR_OF_ERA")) (f/year-of-era-range yr)
          (and (= :jolt.time/month-day (tof t)) (= fl "DAY_OF_MONTH"))
          (let [m (y/md-month t)] (e/value-range 1 1 (u/len-of-month 1 m) (u/len-of-month 4 m)))
          (or (other-fields fl) (own-fields (tof t)) (= TIME (tof t))) (e/field-range fl)
          :else (.range t (field-of fl)))))))

;; --- adjusters ---------------------------------------------------------------
;; adjustInto of the core types, each the with calls its JDK one makes.
(defn- adjust-with [t adj]
  (condp = (tof adj)
    DATE (if (= DATE (tof t)) adj (with-field t "EPOCH_DAY" (l/ld-epoch-day adj)))
    TIME (if (= TIME (tof t)) adj (with-field t "NANO_OF_DAY" (l/lt-nano-of-day adj)))
    DT (if (= DT (tof t)) adj
         (-> t (with-field "EPOCH_DAY" (l/ldt-epoch-day adj)) (with-field "NANO_OF_DAY" (l/ldt-nod adj))))
    INSTANT (if (= INSTANT (tof t)) adj
              (-> t (with-field "INSTANT_SECONDS" (get-field adj "INSTANT_SECONDS"))
                  (with-field "NANO_OF_SECOND" (get-field adj "NANO_OF_SECOND"))))
    YM (with-field t "PROLEPTIC_MONTH" (get-field adj "PROLEPTIC_MONTH"))
    YEAR (with-field t "YEAR" (y/year-val adj))
    :jolt.time/month (with-field t "MONTH_OF_YEAR" (e/month-val adj))
    :jolt.time/day-of-week (with-field t "DAY_OF_WEEK" (e/dow-val adj))
    :jolt.time/month-day (let [t (with-field t "MONTH_OF_YEAR" (y/md-month adj))
                               longest (impl/field (temporal-range t "DAY_OF_MONTH") :lmax)]
                           (with-field t "DAY_OF_MONTH" (min longest (y/md-day adj))))
    :jolt.time/temporal-adjuster ((impl/field adj :proc) t)
    (.adjustInto (impl/arg #(instance? java.time.temporal.TemporalAdjuster %) adj
                           "java.time.temporal.TemporalAdjuster" "adjuster")
                 t)))
(defn apply-adjuster [t adj] (if (fn? adj) (adj t) (adjust-with t adj)))
(doseq [tk [DATE TIME DT INSTANT YM YEAR :jolt.time/month :jolt.time/day-of-week :jolt.time/month-day]]
  (__register-class-methods! tk {"adjustInto" (fn [adj t] (adjust-with t adj))}))

(defn- adjuster [proc] (impl/value :jolt.time/temporal-adjuster {:proc proc}))
(defn- dow-target [dow]
  (if (= :jolt.time/day-of-week (tof dow)) (e/dow-val dow) (u/->long dow)))
(defn- longest [t fl] (impl/field (temporal-range t fl) :lmax))
(defn- next-dow [t target same?]
  (let [delta (u/floor-mod (- target (get-field t "DAY_OF_WEEK")) 7)]
    (if (zero? delta) (if same? t (plus-unit t 7 "DAYS")) (plus-unit t delta "DAYS"))))
(defn- prev-dow [t target same?]
  (let [delta (u/floor-mod (- (get-field t "DAY_OF_WEEK") target) 7)]
    (if (zero? delta) (if same? t (plus-unit t -7 "DAYS")) (plus-unit t (- delta) "DAYS"))))
;; a LocalDate, the usual case, straight off its epoch day
(defn- first-of-month [t]
  (if (= DATE (tof t))
    (let [ed (l/ld-epoch-day t)] (l/local-date (- ed (dec (nth (civil-from-days ed) 2)))))
    (with-field t "DAY_OF_MONTH" 1)))
(defn- last-of-month [t] (with-field t "DAY_OF_MONTH" (longest t "DAY_OF_MONTH")))
;; ordinal 0 is the last one of the month before
(defn- dow-in-month [t ordinal target]
  (if (>= ordinal 0)
    (-> t (with-field "DAY_OF_MONTH" 1) (next-dow target true) (plus-unit (* 7 (dec ordinal)) "DAYS"))
    (-> (last-of-month t) (prev-dow target true) (plus-unit (* 7 (inc ordinal)) "DAYS"))))

(doseq [n ["TemporalAdjusters" "java.time.temporal.TemporalAdjusters"]]
  (__register-class-statics! n
    {"firstDayOfMonth" (fn [] (adjuster first-of-month))
     "lastDayOfMonth" (fn [] (adjuster last-of-month))
     "firstDayOfNextMonth" (fn [] (adjuster #(-> % (with-field "DAY_OF_MONTH" 1) (plus-unit 1 "MONTHS"))))
     "firstDayOfYear" (fn [] (adjuster #(with-field % "DAY_OF_YEAR" 1)))
     "lastDayOfYear" (fn [] (adjuster #(with-field % "DAY_OF_YEAR" (longest % "DAY_OF_YEAR"))))
     "firstDayOfNextYear" (fn [] (adjuster #(-> % (with-field "DAY_OF_YEAR" 1) (plus-unit 1 "YEARS"))))
     "dayOfWeekInMonth" (fn [ordinal dow] (let [n (u/->long ordinal) target (dow-target dow)] (adjuster #(dow-in-month % n target))))
     "firstInMonth" (fn [dow] (let [target (dow-target dow)] (adjuster #(dow-in-month % 1 target))))
     "lastInMonth" (fn [dow] (let [target (dow-target dow)] (adjuster #(dow-in-month % -1 target))))
     "next" (fn [dow] (let [target (dow-target dow)] (adjuster #(next-dow % target false))))
     "nextOrSame" (fn [dow] (let [target (dow-target dow)] (adjuster #(next-dow % target true))))
     "previous" (fn [dow] (let [target (dow-target dow)] (adjuster #(prev-dow % target false))))
     "previousOrSame" (fn [dow] (let [target (dow-target dow)] (adjuster #(prev-dow % target true))))
     "ofDateAdjuster" (fn [g] (adjuster (fn [t] (adjust-with t (g (LocalDate/from t))))))}))

(impl/register-type! :jolt.time/temporal-adjuster
  {:eq (fn [a b] (identical? a b)) :hash (fn [_] 0) :str (fn [_] "TemporalAdjuster") :cmp nil
   :classes #{"java.time.temporal.TemporalAdjuster" "TemporalAdjuster"}})
(__register-class-methods! :jolt.time/temporal-adjuster
  {"adjustInto" (fn [adj t] (apply-adjuster t adj))})

;; --- register the generic methods onto the temporal types --------------------
(defn- supports? [t x]
  (cond (contains? unit-kinds (tof x)) (supports-unit? t (nm-of x))
        (contains? field-kinds (tof x)) (supports-field? t (nm-of x))
        (nil? x) false
        :else (boolean (.isSupportedBy x t))))
(def ^:private accessor-methods
  {"get" get-int
   "getLong" (fn [t x] (if (or (contains? field-kinds (tof x)) (not (impl/jt? x))) (get-field t (nm-of x)) (.getFrom x t)))
   "isSupported" supports?
   "range" (fn [t x] (temporal-range t (nm-of x)))})
(def generic-methods
  (merge accessor-methods
    {"plus" (fn ([t amt] (plus-amount t amt 1))
               ([t n unit] (plus-unit t (u/->long n) (nm-of unit))))
     "minus" (fn ([t amt] (plus-amount t amt -1))
                ([t n unit] (minus-unit t (u/->long n) (nm-of unit))))
     "until" (fn ([t o] (a/per-between t o))
                ([t o unit] (unit-between (nm-of unit) t o)))
     "with" (fn ([t adj] (apply-adjuster t adj))
               ([t x v] (with-field t (nm-of x) (u/->long v))))}))

(doseq [tk [DATE TIME DT YM YEAR]]
  (__register-class-methods! tk generic-methods))
;; these are no Temporals, and their isSupported takes fields alone
(doseq [tk [:jolt.time/month-day :jolt.time/month :jolt.time/day-of-week]]
  (__register-class-methods! tk
    (assoc accessor-methods
      "isSupported" (fn [t x]
                      (when (contains? unit-kinds (tof x)) (jolt.host/cast-throw x "java.time.temporal.TemporalField"))
                      (supports? t x)))))

;; Month/from and DayOfWeek/from: the constant itself, or the field read off any
;; temporal through its own get, so a type a library adds (ZonedDateTime,
;; OffsetDateTime) answers as soon as it answers get. A temporal without the
;; field is the JDK's DateTimeException, with get's exception as its cause.
(defn- enum-from [what kind field ctor]
  (fn [t]
    (cond
      (nil? t) (throw (jolt.host/throwable "java.lang.NullPointerException" "temporal"))
      (and (impl/jt? t) (= kind (tof t))) t
      :else
      (try (ctor (.get t (e/chrono-field field)))
           (catch java.time.DateTimeException ex
             (throw (jolt.host/throwable "java.time.DateTimeException"
                                         (str "Unable to obtain " what " from TemporalAccessor: "
                                              t " of type " (.getName (class t)))
                                         ex)))))))
;; Year/from, YearMonth/from and MonthDay/from: the same shape, reading each of
;; their fields off the temporal through its get.
(defn- fields-from [what kind fields ctor]
  (fn [t]
    (cond
      (nil? t) (throw (jolt.host/throwable "java.lang.NullPointerException" "temporal"))
      (and (impl/jt? t) (= kind (tof t))) t
      :else
      (try (apply ctor (mapv #(.get t (e/chrono-field %)) fields))
           (catch java.time.DateTimeException ex
             (l/from-dte! what t ex))))))
(doseq [n ["Year" "java.time.Year"]]
  (__register-class-statics! n {"from" (fields-from "Year" :jolt.time/year ["YEAR"] y/year)}))
(doseq [n ["YearMonth" "java.time.YearMonth"]]
  (__register-class-statics! n {"from" (fields-from "YearMonth" :jolt.time/year-month ["YEAR" "MONTH_OF_YEAR"] y/ym-of)}))
(doseq [n ["MonthDay" "java.time.MonthDay"]]
  (__register-class-statics! n {"from" (fields-from "MonthDay" :jolt.time/month-day ["MONTH_OF_YEAR" "DAY_OF_MONTH"] y/md-of)}))

(doseq [n ["Month" "java.time.Month"]]
  (__register-class-statics! n {"from" (enum-from "Month" :jolt.time/month "MONTH_OF_YEAR" e/month)}))
(doseq [n ["DayOfWeek" "java.time.DayOfWeek"]]
  (__register-class-statics! n {"from" (enum-from "DayOfWeek" :jolt.time/day-of-week "DAY_OF_WEEK" e/dow)}))

;; --- wire the field/unit/amount types into the machinery ---------------------
(__register-class-methods! :jolt.time/chrono-unit
  {"between" (fn [un a b] (unit-between (nm-of un) a b))
   "addTo"   (fn [un t n] (plus-unit t (u/->long n) (nm-of un)))
   "isSupportedBy" (fn [un t] (supports-unit? t (nm-of un)))
   ;; FOREVER is the longest Duration there is
   "getDuration" (fn [un] (if-let [nanos (u/chrono-unit-nanos (nm-of un))]
                            (a/of-total-nanos nanos)
                            (a/duration Long/MAX_VALUE 999999999)))})
(def ^:private field-methods
  {"getFrom" (fn [fl t] (get-field t (nm-of fl)))
   "isSupportedBy" (fn [fl t] (supports-field? t (nm-of fl)))
   "rangeRefinedBy" (fn [fl t] (temporal-range t (nm-of fl)))
   "adjustInto" (fn [fl t v] (with-field t (nm-of fl) (u/->long v)))})
(__register-class-methods! :jolt.time/chrono-field field-methods)
(__register-class-methods! :jolt.time/duration
  {"addTo" (fn [d t] (plus-nanos t (a/dur-total-nanos d)))
   "subtractFrom" (fn [d t] (plus-nanos t (- (a/dur-total-nanos d))))})
(__register-class-methods! :jolt.time/period
  {"addTo" (fn [p t] (plus-period (temporal-arg t) p 1))
   "subtractFrom" (fn [p t] (plus-period (temporal-arg t) p -1))})

;; Duration.between is START's until in nanos or, where those overflow or are not
;; units it has, in seconds.
(defn- duration-between [a b]
  (let [ta (tof a) f (a/nanos-fn ta)]
    (if (and f (identical? ta (tof b)))
      (a/of-total-nanos (- (f b) (f a)))
      (let [a (temporal-arg a) b (temporal-arg b)
            b (condp = ta INSTANT (Instant/from b) DT (LocalDateTime/from b) TIME (LocalTime/from b) b)]
        (cond
          f (a/of-total-nanos (- (a/temporal-nanos b) (f a)))
          ;; a date, a month or a year has no such unit, which is what this says
          (own-units ta) (unit-between "SECONDS" a b)
          :else (a/of-total-nanos (.until a b (unit-of "NANOS"))))))))
(doseq [n ["Duration" "java.time.Duration"]]
  (__register-class-statics! n {"between" duration-between}))

;; TemporalAmount.getUnits/get (tick's t/units iterates these)
(__register-class-methods! :jolt.time/duration
  {"getUnits" (fn [_] (java.util.List/of (e/chrono-unit "SECONDS") (e/chrono-unit "NANOS")))
   "get" (fn [d un] (case (nm-of un) "SECONDS" (a/dur-secs d) "NANOS" (a/dur-nanos d) (f/unsupported-unit! (nm-of un))))})
(__register-class-methods! :jolt.time/period
  {"getUnits" (fn [_] (java.util.List/of (e/chrono-unit "YEARS") (e/chrono-unit "MONTHS") (e/chrono-unit "DAYS")))
   "get" (fn [p un] (case (nm-of un) "YEARS" (a/per-years p) "MONTHS" (a/per-months p) "DAYS" (a/per-days p)
                      (f/unsupported-unit! (nm-of un))))})

;; --- IsoFields and JulianFields ----------------------------------------------
;; Enum constants of private JDK enums: they order and print as enums do, but their
;; classes are not public, so there is no valueOf to declare.
(defn- register-constants! [kind names class-name super label methods]
  (let [ordinal (zipmap names (range))]
    (impl/register-type! kind
      {:eq identical? :hash (fn [x] (hash (nm-of x))) :str (fn [x] (label (nm-of x)))
       :cmp (fn [a b] (- (ordinal (nm-of a)) (ordinal (nm-of b))))
       ;; a constant with a body is a class of its own: IsoFields$Field$1 ...
       :class (if (= kind :jolt.time/iso-field) (fn [x] (str class-name "$" (inc (ordinal (nm-of x))))) class-name)
       :classes #{class-name (str "java.time.temporal." super) super
                  "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})
    (__register-class-methods! kind
      (merge {"name" nm-of "toString" (fn [x] (label (nm-of x))) "ordinal" (fn [x] (ordinal (nm-of x)))
              "compareTo" impl/compare-to "equals" (fn [a b] (identical? a b)) "hashCode" (fn [x] (hash (nm-of x)))
              "isDateBased" (fn [_] true) "isTimeBased" (fn [_] false)}
             methods))))

(def ^:private constant-field-methods
  (merge field-methods
    {"range" (fn [fl] (e/field-range (nm-of fl)))
     "getDisplayName" (fn [fl _] (u/field-label (nm-of fl)))
     "getBaseUnit" (fn [fl] (unit-of (nth (u/field-specs (nm-of fl)) 3)))
     "getRangeUnit" (fn [fl] (unit-of (nth (u/field-specs (nm-of fl)) 4)))}))
(register-constants! :jolt.time/iso-field iso-field-names "java.time.temporal.IsoFields$Field"
                     "TemporalField" u/field-label constant-field-methods)
(register-constants! :jolt.time/julian-field julian-field-names "java.time.temporal.JulianFields$Field"
                     "TemporalField" u/field-label constant-field-methods)
(register-constants! :jolt.time/iso-unit ["WEEK_BASED_YEARS" "QUARTER_YEARS"] "java.time.temporal.IsoFields$Unit"
                     "TemporalUnit" u/camel-name
                     {"between" (fn [un a b] (unit-between (nm-of un) a b))
                      "addTo" (fn [un t n] (plus-unit t (u/->long n) (nm-of un)))
                      "isSupportedBy" (fn [un t] (supports-unit? t (nm-of un)))
                      "isDurationEstimated" (fn [_] true)
                      "getDuration" (fn [un] (a/of-total-nanos (* u/nanos-per-sec (if (= "QUARTER_YEARS" (nm-of un))
                                                                                     (quot u/seconds-per-year 4)
                                                                                     u/seconds-per-year))))})

(doseq [n ["IsoFields" "java.time.temporal.IsoFields"]]
  (__register-class-statics! n (merge iso-units (select-keys other-fields iso-field-names))))
(doseq [n ["JulianFields" "java.time.temporal.JulianFields"]]
  (__register-class-statics! n (select-keys other-fields julian-field-names)))

(impl/notify-temporal-ready!
  {:generic-methods       generic-methods
   :register-plus-nanos!  register-plus-nanos!
   :register-plus-unit!   register-plus-unit!
   :register-between!     register-between!
   :register-with-field!  register-with-field!
   :register-get-field!   register-get-field!
   :unsupported-unit!     f/unsupported-unit!
   :unsupported-field!    unsupported-field!})
