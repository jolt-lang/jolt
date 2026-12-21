(ns jolt.time.fields
  "The fields of java.time.temporal (ChronoField, IsoFields, JulianFields), by
  constant name: what each reads off an epoch day or a nano of day, and what setting
  it makes of a LocalDate or a LocalTime."
  (:require [jolt.time.impl :as impl :refer [civil-from-days days-from-civil]]
            [jolt.time.util :as u]
            [jolt.time.enums :as e]
            [jolt.time.local :as l]))

(defn- unsupported-type! [msg]
  (throw (jolt.host/throwable "java.time.temporal.UnsupportedTemporalTypeException" msg)))
(defn unsupported-field!
  "The JDK's exception for a field the temporal does not have, naming it by its
  toString (Unsupported field: HourOfDay)."
  [f]
  (unsupported-type! (str "Unsupported field: " (u/field-label f))))
(defn unsupported-unit! [u] (unsupported-type! (str "Unsupported unit: " (u/camel-name u))))

(def date-fields
  #{"DAY_OF_WEEK" "ALIGNED_DAY_OF_WEEK_IN_MONTH" "ALIGNED_DAY_OF_WEEK_IN_YEAR" "DAY_OF_MONTH"
    "DAY_OF_YEAR" "EPOCH_DAY" "ALIGNED_WEEK_OF_MONTH" "ALIGNED_WEEK_OF_YEAR" "MONTH_OF_YEAR"
    "PROLEPTIC_MONTH" "YEAR_OF_ERA" "YEAR" "ERA"
    "DAY_OF_QUARTER" "QUARTER_OF_YEAR" "WEEK_OF_WEEK_BASED_YEAR" "WEEK_BASED_YEAR"
    "JULIAN_DAY" "MODIFIED_JULIAN_DAY" "RATA_DIE"})
(def time-fields
  #{"HOUR_OF_DAY" "CLOCK_HOUR_OF_DAY" "HOUR_OF_AMPM" "CLOCK_HOUR_OF_AMPM" "AMPM_OF_DAY"
    "MINUTE_OF_HOUR" "MINUTE_OF_DAY" "SECOND_OF_MINUTE" "SECOND_OF_DAY" "MILLI_OF_SECOND"
    "MILLI_OF_DAY" "MICRO_OF_SECOND" "MICRO_OF_DAY" "NANO_OF_SECOND" "NANO_OF_DAY"})
;; a Julian field is the epoch day plus its offset
(def julian-offset {"JULIAN_DAY" 2440588 "MODIFIED_JULIAN_DAY" 40587 "RATA_DIE" 719163})
(def iso-fields #{"DAY_OF_QUARTER" "QUARTER_OF_YEAR" "WEEK_OF_WEEK_BASED_YEAR" "WEEK_BASED_YEAR"})

;; --- the ISO week and quarter ------------------------------------------------
(defn quarter-of [m] (inc (quot (dec m) 3)))
(defn quarter-length [y q] (case q 1 (if (u/leap? y) 91 90) 2 91 92))
(defn day-of-quarter [ed]
  (let [[y m _] (civil-from-days ed)]
    (inc (- ed (days-from-civil y (inc (* 3 (dec (quarter-of m)))) 1)))))
(defn- thursday [ed] (+ ed (- 4 (l/ld-dow ed))))
(defn week-based-year [ed] (first (civil-from-days (thursday ed))))
(defn week-of-week-based-year [ed]
  (let [thu (thursday ed)] (inc (quot (- thu (days-from-civil (first (civil-from-days thu)) 1 1)) 7))))
(defn weeks-in-week-based-year [y]
  (let [dow (l/ld-dow (days-from-civil y 1 1))]
    (if (or (= dow 4) (and (= dow 3) (u/leap? y))) 53 52)))
(defn with-week-based-year [ed wby]
  (let [week (min (week-of-week-based-year ed) (weeks-in-week-based-year wby))
        jan4 (days-from-civil wby 1 4)]
    (+ jan4 (- (l/ld-dow ed) (l/ld-dow jan4)) (* 7 (dec week)))))

;; --- reading -----------------------------------------------------------------
(defn year-of-era [y] (if (pos? y) y (- 1 y)))
(defn era [y] (if (pos? y) 1 0))
(defn date-field "Field F of epoch day ED." [ed f]
  (let [[y m d] (civil-from-days ed)]
    (case f
      "YEAR" y "MONTH_OF_YEAR" m "DAY_OF_MONTH" d
      "DAY_OF_WEEK" (l/ld-dow ed) "DAY_OF_YEAR" (l/ld-day-of-year ed) "EPOCH_DAY" ed
      "PROLEPTIC_MONTH" (+ (* y 12) (dec m))
      "YEAR_OF_ERA" (year-of-era y) "ERA" (era y)
      "ALIGNED_DAY_OF_WEEK_IN_MONTH" (inc (mod (dec d) 7))
      "ALIGNED_WEEK_OF_MONTH" (inc (quot (dec d) 7))
      "ALIGNED_DAY_OF_WEEK_IN_YEAR" (inc (mod (dec (l/ld-day-of-year ed)) 7))
      "ALIGNED_WEEK_OF_YEAR" (inc (quot (dec (l/ld-day-of-year ed)) 7))
      "DAY_OF_QUARTER" (day-of-quarter ed)
      "QUARTER_OF_YEAR" (quarter-of m)
      "WEEK_OF_WEEK_BASED_YEAR" (week-of-week-based-year ed)
      "WEEK_BASED_YEAR" (week-based-year ed)
      (if-let [offset (julian-offset f)] (+ ed offset) (unsupported-field! f)))))
(defn time-field "Field F of nano-of-day NOD." [nod f]
  (let [h (l/lt-hour nod) na (l/lt-nano nod)]
    (case f
      "HOUR_OF_DAY" h "MINUTE_OF_HOUR" (l/lt-minute nod)
      "SECOND_OF_MINUTE" (l/lt-second nod) "NANO_OF_SECOND" na
      "NANO_OF_DAY" nod "MICRO_OF_DAY" (quot nod 1000) "MILLI_OF_DAY" (quot nod 1000000)
      "SECOND_OF_DAY" (quot nod u/nanos-per-sec) "MINUTE_OF_DAY" (quot nod (* 60 u/nanos-per-sec))
      "MILLI_OF_SECOND" (quot na 1000000) "MICRO_OF_SECOND" (quot na 1000)
      "CLOCK_HOUR_OF_DAY" (if (zero? h) 24 h) "HOUR_OF_AMPM" (rem h 12)
      "CLOCK_HOUR_OF_AMPM" (inc (mod (dec h) 12)) "AMPM_OF_DAY" (quot h 12)
      ;; a Julian field reads the epoch day, so that is the field a time lacks
      (unsupported-field! (if (julian-offset f) "EPOCH_DAY" f)))))

;; --- setting -----------------------------------------------------------------
;; The value is already checked against the field, as ChronoField.checkValidValue does.
(defn with-date-field "LocalDate D with ChronoField F set to V." [d f v]
  (let [ed (l/ld-epoch-day d)
        step (fn [days] (l/ld-plus-days d (* days (- v (date-field ed f)))))]
    (case f
      "YEAR" (l/ld-with d :year v)
      "MONTH_OF_YEAR" (l/ld-with d :month v)
      "DAY_OF_MONTH" (l/ld-with d :day v)
      "DAY_OF_YEAR" (l/ld-with d :doy v)
      "EPOCH_DAY" (l/local-date v)
      "PROLEPTIC_MONTH" (l/ld-plus-months d (- v (date-field ed f)))
      "YEAR_OF_ERA" (l/ld-with d :year (if (pos? (date-field ed "YEAR")) v (- 1 v)))
      "ERA" (if (= v (date-field ed f)) d (l/ld-with d :year (- 1 (date-field ed "YEAR"))))
      ("DAY_OF_WEEK" "ALIGNED_DAY_OF_WEEK_IN_MONTH" "ALIGNED_DAY_OF_WEEK_IN_YEAR") (step 1)
      ("ALIGNED_WEEK_OF_MONTH" "ALIGNED_WEEK_OF_YEAR") (step 7)
      (unsupported-field! f))))

(defn with-time-field "LocalTime T with ChronoField F set to V." [t f v]
  (let [step (fn [secs] (l/lt-plus t (* secs (- v (time-field (l/lt-nano-of-day t) f)) u/nanos-per-sec)))]
    (case f
      "HOUR_OF_DAY" (l/lt-with t :hour v)
      "CLOCK_HOUR_OF_DAY" (l/lt-with t :hour (if (= v 24) 0 v))
      "MINUTE_OF_HOUR" (l/lt-with t :minute v)
      "SECOND_OF_MINUTE" (l/lt-with t :second v)
      "NANO_OF_SECOND" (l/lt-with t :nano v)
      "MICRO_OF_SECOND" (l/lt-with t :nano (* v 1000))
      "MILLI_OF_SECOND" (l/lt-with t :nano (* v 1000000))
      "NANO_OF_DAY" (l/local-time v)
      "MICRO_OF_DAY" (l/local-time (* v 1000))
      "MILLI_OF_DAY" (l/local-time (* v 1000000))
      "SECOND_OF_DAY" (step 1)
      "MINUTE_OF_DAY" (step 60)
      "HOUR_OF_AMPM" (step 3600)
      "CLOCK_HOUR_OF_AMPM" (l/lt-plus t (* 3600 (- (rem v 12) (rem (l/lt-hour (l/lt-nano-of-day t)) 12)) u/nanos-per-sec))
      "AMPM_OF_DAY" (step 43200)
      (unsupported-field! f))))

;; --- range -------------------------------------------------------------------
(defn year-of-era-range [y] (e/value-range 1 1 (if (pos? y) 999999999 1000000000) (if (pos? y) 999999999 1000000000)))
(defn date-range "Field F's range on epoch day ED." [ed f]
  (let [[y m _] (civil-from-days ed) upto (fn [n] (e/value-range 1 1 n n))]
    (case f
      "DAY_OF_MONTH" (upto (u/len-of-month y m))
      "DAY_OF_YEAR" (upto (if (u/leap? y) 366 365))
      "ALIGNED_WEEK_OF_MONTH" (upto (if (and (= m 2) (not (u/leap? y))) 4 5))
      "YEAR_OF_ERA" (year-of-era-range y)
      "DAY_OF_QUARTER" (upto (quarter-length y (quarter-of m)))
      "WEEK_OF_WEEK_BASED_YEAR" (upto (weeks-in-week-based-year (week-based-year ed)))
      (e/field-range f))))
