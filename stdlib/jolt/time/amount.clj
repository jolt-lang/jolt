(ns jolt.time.amount
  "Duration (seconds + nanos) and Period (years/months/days). The TemporalAmount
  operations that apply an amount to a temporal (addTo/subtractFrom, get, getUnits)
  are added with the generic temporal machinery."
  (:require [jolt.time.impl :as impl :refer [civil-from-days]]
            [jolt.time.util :as u]))

(defn- statics! [names members]
  (doseq [n names] (__register-class-statics! n members)))

(def ^:private nps u/nanos-per-sec)

;; --- Duration ----------------------------------------------------------------

(defn duration [secs nanos] (impl/value :jolt.time/duration {:secs secs :nanos nanos}))
(defn dur-secs [d] (impl/field d :secs))
(defn dur-nanos [d] (impl/field d :nanos))
(defn dur? [d] (= :jolt.time/duration (impl/type-of d)))

;; normalize so nanos are in [0, 1e9); a carry rolls into seconds.
(defn- normalize [secs nanos]
  (duration (u/exact (+ secs (u/floor-div nanos nps))) (u/floor-mod nanos nps)))
(defn dur-total-nanos [d] (+ (* (dur-secs d) nps) (dur-nanos d)))
(defn- dur-arg "The nanos of D, an argument that takes a Duration." [d]
  (dur-total-nanos (impl/arg dur? d "java.time.Duration" "duration")))
(defn of-total-nanos [tn] (duration (u/exact (u/floor-div tn nps)) (u/floor-mod tn nps)))
;; what the JDK works out as a BigDecimal has an overflow of its own
(defn- of-scaled-nanos [tn]
  (when-not (<= Long/MIN_VALUE (u/floor-div tn nps) Long/MAX_VALUE)
    (throw (ArithmeticException. (str "Exceeds capacity of Duration: " (.toString (biginteger tn))))))
  (of-total-nanos tn))

;; nanos of a temporal on its own timeline (a time's is its nano of day), by type.
;; instant/zoned/offset register their own via register-nanos! (they load later).
(defonce nanos-fns
  (atom {:jolt.time/local-date-time (fn [t] (+ (* (impl/field t :epoch-day) u/nanos-per-day)
                                               (impl/field t :nod)))
         :jolt.time/local-time      (fn [t] (impl/field t :nod))
         :jolt.time/instant         (fn [t] (impl/field t :nanos))}))
(defn register-nanos! [type-kw f] (swap! nanos-fns assoc type-kw f))
(defn nanos-fn "What reads the nanos of a value of TYPE-KW, or nil." [type-kw] (get @nanos-fns type-kw))
(defn temporal-nanos [t]
  (if-let [f (nanos-fn (impl/type-of t))] (f t) (impl/from-dte! "Instant" t)))

(defn- dur-frac-digits [nano]
  (let [s9 (u/pad-left (str nano) 9)]
    (loop [i 9] (cond (<= i 1) (subs s9 0 1)
                      (= \0 (nth s9 (dec i))) (recur (dec i))
                      :else (subs s9 0 i)))))

(defn- dur->string [secs nanos]
  (if (and (zero? secs) (zero? nanos)) "PT0S"
    ;; the whole seconds toward zero, and the nanos past them without a sign
    (let [neg (and (neg? secs) (pos? nanos))
          whole (if neg (inc secs) secs) frac (if neg (- nps nanos) nanos)
          hours (quot whole 3600) mins (quot (rem whole 3600) 60) rem-secs (rem whole 60)]
      (str "PT"
           (when-not (zero? hours) (str hours "H"))
           (when-not (zero? mins) (str mins "M"))
           (when-not (and (zero? rem-secs) (zero? nanos))
             (str (when (and neg (zero? rem-secs)) "-") rem-secs
                  (when-not (zero? nanos) (str "." (dur-frac-digits frac))) "S"))))))

(defn- unit-nanos "The length of a unit no longer than a day: the rest are estimates." [unit]
  (let [nm (impl/unit-name unit) nanos (u/chrono-unit-nanos nm)]
    (when-not (and nanos (<= nanos u/nanos-per-day))
      (throw (jolt.host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                                  "Unit must not have an estimated duration")))
    nanos))
(defn- dur-plus-units [d n unit]
  (let [nanos (unit-nanos unit)]
    ;; the JDK's count of seconds is a long before it is added
    (when (> nanos nps) (u/exact (* n (quot nanos nps))))
    (of-total-nanos (+ (dur-total-nanos d) (* n nanos)))))
(defn- div-by-zero! [msg] (throw (ArithmeticException. msg)))
(defn- dur-divided [d x]
  (if (dur? x)
    (let [by (dur-total-nanos x) _ (when (zero? by) (div-by-zero! "Division by zero"))
          n (quot (dur-total-nanos d) by)]
      (if (<= Long/MIN_VALUE n Long/MAX_VALUE) n (throw (ArithmeticException. "Overflow"))))
    (let [n (u/->long x)]
      (when (zero? n) (div-by-zero! "Cannot divide by zero"))
      (of-scaled-nanos (quot (dur-total-nanos d) n)))))

;; --- parsing --------------------------------------------------------------------
;; The JDK reads both amounts with a pattern of the same kind: a sign, P, and signed
;; numbers each followed by its letter, every letter optional but in order.
(defn- digit? [c] (and (>= (int c) 48) (<= (int c) 57)))
(defn- up-char [c] (if (and (>= (int c) 97) (<= (int c) 122)) (char (- (int c) 32)) c))
(defn- letter-at? [s i len c] (and (< i len) (= c (up-char (nth s i)))))
(defn- sign-at? [s i len] (and (< i len) (let [c (nth s i)] (or (= c \-) (= c \+)))))
(defn- number-end "The index past the signed number at I, or nil." [s i len]
  (let [j (if (sign-at? s i len) (inc i) i)]
    (loop [k j] (if (and (< k len) (digit? (nth s k))) (recur (inc k)) (when (> k j) k)))))
(defn- number-in "The signed number that S has from I to K." [s i k]
  (let [sign? (sign-at? s i k)]
    (loop [j (if sign? (inc i) i) v 0]
      (if (< j k) (recur (inc j) (+' (*' v 10) (- (int (nth s j)) 48)))
        (if (and sign? (= \- (nth s i))) (-' v) v)))))
(defn- scan-parts
  "The numbers at I followed by LETTERS, in their order: [number-or-nil ... end]."
  [s i len letters]
  (loop [i i n 0 k (number-end s i len) acc []]
    (cond
      (= n (count letters)) (conj acc i)
      (and k (letter-at? s k len (nth letters n)))
      (let [i2 (inc k)] (recur i2 (inc n) (number-end s i2 len) (conj acc (number-in s i k))))
      :else (recur i (inc n) k (conj acc nil)))))
(defn- parse-amount-fail! [text msg]
  (throw (u/parse-exception (str "Text cannot be parsed to a " msg))))
(defn- amount-start
  "[negative? index] past the sign and the P, or nil."
  [s len]
  (let [i (if (sign-at? s 0 len) 1 0)]
    (when (letter-at? s i len \P) [(and (= i 1) (= \- (nth s 0))) (inc i)])))

(defn- parse-iso-duration [s]
  (let [len (count s)
        fail (fn [] (parse-amount-fail! s "Duration"))
        [neg i] (or (amount-start s len) (fail))
        [d i] (scan-parts s i len [\D])
        time? (letter-at? s i len \T)
        [h m i] (if time? (scan-parts s (inc i) len [\H \M]) [nil nil i])
        k (when time? (number-end s i len))
        ;; a fraction is up to nine digits after either mark, or none
        f (when (and k (< k len) (let [c (nth s k)] (or (= c \.) (= c \,)))) (u/digits-from s (inc k) 9))
        end (or f k)
        sec (when (and end (letter-at? s end len \S)) (number-in s i k))
        frac (if (and sec f) (subs s (inc k) f) "")
        neg-sec (and sec (= \- (nth s i)))
        i (if sec (inc end) i)]
    (when-not (and (= i len) (if time? (or h m sec) d)) (fail))
    (let [part (fn [n mult what]
                 (let [n (*' (or n 0) mult)]
                   (if (<= Long/MIN_VALUE n Long/MAX_VALUE) n
                     (parse-amount-fail! s (str "Duration: " what)))))
          secs (+ (part d 86400 "days") (part h 3600 "hours") (part m 60 "minutes") (part sec 1 "seconds"))
          nanos (if (= "" frac) 0 (* (parse-long frac) (u/pow10 (- 9 (count frac)))))
          nanos (if neg-sec (- nanos) nanos)
          total (+ (* secs nps) nanos)]
      (try (u/exact secs)
           (of-total-nanos (if neg (- total) total))
           (catch ArithmeticException _ (parse-amount-fail! s "Duration: overflow"))))))

;; TemporalAmount: what a Duration or a Period is taken from. AMOUNTS holds the pairs of
;; unit and count an amount is made of.
(defn- amounts [amt]
  (let [amt (impl/arg #(instance? java.time.temporal.TemporalAmount %) amt "java.time.temporal.TemporalAmount" "amount")]
    (map (fn [unit] [unit (.get amt unit)]) (.getUnits amt))))
(defn- dur-from [amt]
  (if (dur? amt) amt (reduce (fn [d [unit n]] (dur-plus-units d (u/->long n) unit)) (duration 0 0) (amounts amt))))

(def ^:private seconds-per-day 86400)
(defn- dur-truncated [d unit]
  (let [nanos (impl/truncation-nanos unit)
        nod (+ (* (rem (dur-secs d) seconds-per-day) nps) (dur-nanos d))]
    (of-total-nanos (+ (dur-total-nanos d) (- (* (quot nod nanos) nanos) nod)))))
(defn- dur-hash [d] (u/secs-nanos-hash (dur-secs d) (dur-nanos d)))
(impl/register-type! :jolt.time/duration
  {:eq   (fn [a b] (= (dur-total-nanos a) (dur-total-nanos b)))
   :hash dur-hash
   :str  (fn [d] (dur->string (dur-secs d) (dur-nanos d)))
   :cmp  (fn [a b] (impl/secs-nanos-cmp (dur-total-nanos a) (dur-total-nanos b)))
   :classes #{"java.time.Duration" "Duration"
              "java.time.temporal.TemporalAmount" "TemporalAmount"
              "java.lang.Comparable" "Comparable"}})

(__register-class-methods! :jolt.time/duration
  {"getSeconds" dur-secs "getNano" dur-nanos
   "toDays" (fn [d] (quot (dur-secs d) 86400))
   "toHours" (fn [d] (quot (dur-secs d) 3600))
   "toMinutes" (fn [d] (quot (dur-secs d) 60))
   "toSeconds" dur-secs
   "toMillis" (fn [d] (u/exact (quot (dur-total-nanos d) 1000000)))
   "toNanos" (fn [d] (u/exact (dur-total-nanos d)))
   "toDaysPart" (fn [d] (quot (dur-secs d) seconds-per-day))
   "toHoursPart" (fn [d] (rem (quot (dur-secs d) 3600) 24))
   "toMinutesPart" (fn [d] (rem (quot (dur-secs d) 60) 60))
   "toSecondsPart" (fn [d] (rem (dur-secs d) 60))
   "toMillisPart" (fn [d] (quot (dur-nanos d) 1000000))
   "toNanosPart" dur-nanos
   "truncatedTo" dur-truncated
   "plus" (fn ([d o] (of-total-nanos (+ (dur-total-nanos d) (dur-arg o))))
              ([d n unit] (dur-plus-units d (u/->long n) unit)))
   "minus" (fn ([d o] (of-total-nanos (- (dur-total-nanos d) (dur-arg o))))
               ([d n unit] (dur-plus-units d (- (u/->long n)) unit)))
   "plusDays" (fn [d n] (of-total-nanos (+ (dur-total-nanos d) (* (u/exact (* (u/->long n) 86400)) nps))))
   "plusHours" (fn [d n] (of-total-nanos (+ (dur-total-nanos d) (* (u/exact (* (u/->long n) 3600)) nps))))
   "plusMinutes" (fn [d n] (of-total-nanos (+ (dur-total-nanos d) (* (u/exact (* (u/->long n) 60)) nps))))
   "plusSeconds" (fn [d n] (of-total-nanos (+ (dur-total-nanos d) (* (u/->long n) nps))))
   "plusMillis" (fn [d n] (of-total-nanos (+ (dur-total-nanos d) (* (u/->long n) 1000000))))
   "plusNanos" (fn [d n] (of-total-nanos (+ (dur-total-nanos d) (u/->long n))))
   "minusDays" (fn [d n] (of-total-nanos (- (dur-total-nanos d) (* (u/exact (* (u/->long n) 86400)) nps))))
   "minusHours" (fn [d n] (of-total-nanos (- (dur-total-nanos d) (* (u/exact (* (u/->long n) 3600)) nps))))
   "minusMinutes" (fn [d n] (of-total-nanos (- (dur-total-nanos d) (* (u/exact (* (u/->long n) 60)) nps))))
   "minusSeconds" (fn [d n] (of-total-nanos (- (dur-total-nanos d) (* (u/->long n) nps))))
   "minusMillis" (fn [d n] (of-total-nanos (- (dur-total-nanos d) (* (u/->long n) 1000000))))
   "minusNanos" (fn [d n] (of-total-nanos (- (dur-total-nanos d) (u/->long n))))
   "multipliedBy" (fn [d n] (of-scaled-nanos (* (dur-total-nanos d) (u/->long n))))
   "dividedBy" dur-divided
   "negated" (fn [d] (of-scaled-nanos (- (dur-total-nanos d))))
   "abs" (fn [d] (of-scaled-nanos (abs (dur-total-nanos d))))
   "withSeconds" (fn [d s] (normalize (u/->long s) (dur-nanos d)))
   "withNanos" (fn [d na] (duration (dur-secs d) (u/check-field "NanoOfSecond" 0 999999999 (u/->long na))))
   "isZero" (fn [d] (and (zero? (dur-secs d)) (zero? (dur-nanos d))))
   "isNegative" (fn [d] (neg? (dur-secs d)))
   "isPositive" (fn [d] (pos? (dur-total-nanos d)))
   "compareTo" impl/compare-to
   "equals" (fn [d o] (boolean (and (impl/jt? o) (dur? o) (= (dur-total-nanos d) (dur-total-nanos o)))))
   "hashCode" dur-hash
   "toString" (fn [d] (dur->string (dur-secs d) (dur-nanos d)))})

(statics! ["Duration" "java.time.Duration"]
  {"ZERO" (duration 0 0)
   "of" (fn [n unit] (dur-plus-units (duration 0 0) (u/->long n) unit))
   "ofDays" (fn [n] (normalize (* (u/->long n) 86400) 0))
   "ofHours" (fn [n] (normalize (* (u/->long n) 3600) 0))
   "ofMinutes" (fn [n] (normalize (* (u/->long n) 60) 0))
   "ofSeconds" (fn ([s] (normalize (u/->long s) 0)) ([s na] (normalize (u/->long s) (u/->long na))))
   "ofMillis" (fn [n] (of-total-nanos (* (u/->long n) 1000000)))
   "ofNanos" (fn [n] (of-total-nanos (u/->long n)))
   "from" dur-from
   "parse" (fn [s] (parse-iso-duration (u/text-arg s)))})

;; --- Period ------------------------------------------------------------------

(defn- period [y m d]
  (u/exact-int y) (u/exact-int m) (u/exact-int d)
  (impl/value :jolt.time/period {:years y :months m :days d}))
(defn per-years [p] (impl/field p :years))
(defn per-months [p] (impl/field p :months))
(defn per-days [p] (impl/field p :days))
(defn per? [p] (= :jolt.time/period (impl/type-of p)))

(defn- per->string [p]
  (let [y (per-years p) m (per-months p) d (per-days p)]
    (if (and (zero? y) (zero? m) (zero? d)) "P0D"
      (str "P" (when-not (zero? y) (str y "Y")) (when-not (zero? m) (str m "M"))
           (when-not (zero? d) (str d "D"))))))

(defn- period-from [amt]
  (if (per? amt)
    amt
    (loop [[[unit n] & more :as as] (amounts amt) y 0 m 0 d 0]
      (if (empty? as)
        (period y m d)
        (case (impl/unit-name unit)
          "YEARS"  (recur more n m d)
          "MONTHS" (recur more y n d)
          "DAYS"   (recur more y m n)
          (throw (jolt.host/throwable "java.time.DateTimeException"
                                      (str "Unit must be Years, Months or Days, but was " unit))))))))

(defn per-between [a b]
  (let [[y1 m1 d1] (civil-from-days (impl/date-arg a))
        [y2 m2 d2] (civil-from-days (impl/date-arg b))
        months (- (+ (* y2 12) m2) (+ (* y1 12) m1))
        days (- d2 d1)
        ;; days on the other side of zero borrow a month: counted from A's day in the
        ;; month before B's, or back from the end of B's
        [months days] (cond
                        (and (pos? months) (neg? days))
                        (let [len (if (= m2 1) 31 (u/len-of-month y2 (dec m2)))]
                          [(dec months) (+ d2 (- len (min d1 len)))])
                        (and (neg? months) (pos? days))
                        [(inc months) (- days (u/len-of-month y2 m2))]
                        :else [months days])]
    (period (quot months 12) (rem months 12) days)))

(defn- parse-iso-period [^String s]
  (let [len (.length s)
        fail (fn [] (parse-amount-fail! s "Period"))
        i (if (sign-at? s 0 len) 1 0)
        neg (and (= i 1) (= \- (.charAt s 0)))]
    (when-not (letter-at? s i len \P) (fail))
    ;; one pass: PART is how many of Y, M, W and D are behind, V the digits read, -1
    ;; before any, and SIGN theirs, 0 with none. V stops growing once past an int.
    (loop [i (inc i) part 0 y 0 m 0 w 0 d 0 v -1 sign 0]
      (if (>= i len)
        (if (and (pos? part) (neg? v) (zero? sign))
          (period y m (+ d (u/exact-int (* 7 w))))
          (fail))
        (let [c (int (.charAt s i)) j (inc i)]
          (cond
            (and (<= 48 c) (<= c 57))
            (recur j part y m w d
                   (cond (neg? v) (- c 48) (<= v 2147483648) (+ (* v 10) (- c 48)) :else v) sign)
            (neg? v)
            (if (and (zero? sign) (or (= c 43) (= c 45)))
              (recur j part y m w d v (if (= c 45) -1 1))
              (fail))
            :else
            (let [n (if (neg? sign) (- v) v)
                  n2 (if neg (- n) n)
                  at (case c (89 121) 1 (77 109) 2 (87 119) 3 (68 100) 4 0)]
              (when-not (and (< part at) (<= -2147483648 n) (<= n 2147483647) (<= n2 2147483647)) (fail))
              (case at
                1 (recur j 1 n2 m w d -1 0)
                2 (recur j 2 y n2 w d -1 0)
                3 (recur j 3 y m n2 d -1 0)
                (recur j 4 y m w n2 -1 0)))))))))

(defn- rotate-left "Integer.rotateLeft of N by K." [n k]
  (let [n (bit-and n 0xFFFFFFFF)] (bit-or (* n (bit-shift-left 1 k)) (bit-shift-right n (- 32 k)))))
(defn- per-hash [p]
  (u/wrap-int (+ (per-years p) (rotate-left (per-months p) 8) (rotate-left (per-days p) 16))))
(impl/register-type! :jolt.time/period
  {:eq   (fn [a b] (and (= (per-years a) (per-years b)) (= (per-months a) (per-months b)) (= (per-days a) (per-days b))))
   :hash per-hash
   :str  per->string
   :cmp  nil
   :classes #{"java.time.Period" "Period"
              "java.time.chrono.ChronoPeriod" "ChronoPeriod"
              "java.time.temporal.TemporalAmount" "TemporalAmount"}})

(__register-class-methods! :jolt.time/period
  {"getYears" per-years "getMonths" per-months "getDays" per-days
   "toTotalMonths" (fn [p] (+ (* (per-years p) 12) (per-months p)))
   "plusYears" (fn [p n] (period (u/exact (+ (per-years p) (u/->long n))) (per-months p) (per-days p)))
   "plusMonths" (fn [p n] (period (per-years p) (u/exact (+ (per-months p) (u/->long n))) (per-days p)))
   "plusDays" (fn [p n] (period (per-years p) (per-months p) (u/exact (+ (per-days p) (u/->long n)))))
   "minusYears" (fn [p n] (period (- (per-years p) (u/->long n)) (per-months p) (per-days p)))
   "minusMonths" (fn [p n] (period (per-years p) (- (per-months p) (u/->long n)) (per-days p)))
   "minusDays" (fn [p n] (period (per-years p) (per-months p) (- (per-days p) (u/->long n))))
   "withYears" (fn [p n] (period (u/->long n) (per-months p) (per-days p)))
   "withMonths" (fn [p n] (period (per-years p) (u/->long n) (per-days p)))
   "withDays" (fn [p n] (period (per-years p) (per-months p) (u/->long n)))
   "plus" (fn [p o] (let [o (period-from o)]
                      (period (+ (per-years p) (per-years o)) (+ (per-months p) (per-months o)) (+ (per-days p) (per-days o)))))
   "minus" (fn [p o] (let [o (period-from o)]
                       (period (- (per-years p) (per-years o)) (- (per-months p) (per-months o)) (- (per-days p) (per-days o)))))
   "multipliedBy" (fn [p n] (period (* (per-years p) (u/->long n)) (* (per-months p) (u/->long n)) (* (per-days p) (u/->long n))))
   "negated" (fn [p] (period (- (per-years p)) (- (per-months p)) (- (per-days p))))
   "normalized" (fn [p] (let [tm (+ (* (per-years p) 12) (per-months p))]
                          (period (quot tm 12) (rem tm 12) (per-days p))))
   "isZero" (fn [p] (and (zero? (per-years p)) (zero? (per-months p)) (zero? (per-days p))))
   "isNegative" (fn [p] (or (neg? (per-years p)) (neg? (per-months p)) (neg? (per-days p))))
   "equals" (fn [p o] (boolean (and (impl/jt? o) (per? o) (= (per-years p) (per-years o))
                                     (= (per-months p) (per-months o)) (= (per-days p) (per-days o)))))
   "hashCode" per-hash
   "toString" per->string})

(statics! ["Period" "java.time.Period"]
  {"ZERO" (period 0 0 0)
   "of" (fn [y m d] (period (u/->long y) (u/->long m) (u/->long d)))
   "ofYears" (fn [y] (period (u/->long y) 0 0))
   "ofMonths" (fn [m] (period 0 (u/->long m) 0))
   "ofWeeks" (fn [w] (period 0 0 (* 7 (u/->long w))))
   "ofDays" (fn [d] (period 0 0 (u/->long d)))
   "between" per-between
   "from" period-from
   "parse" (fn [s] (parse-iso-period (u/text-arg s)))})
