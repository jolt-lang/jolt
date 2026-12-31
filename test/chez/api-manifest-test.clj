(ns api-manifest-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is run-tests testing]]))

(defn class-entry [inventory fqn]
  (first (filter #(= fqn (:name %)) (:classes inventory))))

(defn method-entry [class method-name static?]
  (first (filter #(and (= method-name (:name %))
                       (= static? (:static? %)))
                 (:methods class))))

(defn signature-arities [method]
  (vec (sort (distinct (map #(count (:params %)) (:signatures method))))))

(defn exact-signature-arities [method]
  (vec (sort (distinct (map #(count (:params %))
                            (filter #(= :signature (:support %)) (:signatures method)))))))

(def inv (jolt.host/java-api-inventory))

(deftest canonical-java-runtime-inventory
  (testing "String native dispatch"
    (is (= [1] (:arities (method-entry (class-entry inv "java.lang.String") "charAt" false))))
    (is (= [0] (:arities (method-entry (class-entry inv "java.lang.String") "lines" false)))))
  (testing "inherited collection defaults and direct overloads"
    (is (= [1] (:arities (method-entry (class-entry inv "java.util.ArrayList") "indexOf" false))))
    (is (= [0 1] (:arities (method-entry (class-entry inv "java.util.ArrayList") "toArray" false))))
    (is (= [1 2] (:arities (method-entry (class-entry inv "java.util.HashMap") "remove" false)))))
  (testing "lazy host registration and native BigDecimal dispatch"
    (is (= [1 2] (:arities (method-entry (class-entry inv "java.lang.StringBuilder") "substring" false))))
    (is (= [1] (:arities (method-entry (class-entry inv "java.math.BigDecimal") "sqrt" false)))))
  (testing "statics, constructors, and hierarchy-only types"
    (is (= [1] (:arities (method-entry (class-entry inv "java.lang.Math") "abs" true))))
    (is (= [0 1] (-> (class-entry inv "java.util.ArrayList") :constructors first :arities)))
    (is (= :type-only (:support (class-entry inv "java.io.Serializable"))))
    (is (some #(and (= "PI" (:name %)) (:static? %))
              (:fields (class-entry inv "java.lang.Math")))))
  (testing "public method identities are unique and free of synthetic names"
    (let [rows (for [class (:classes inv)
                     method (:methods class)]
                 [(:name class) (:name method) (:static? method)])]
      (is (= (count rows) (count (distinct rows)))))
    (is (not-any? #(re-find #"\(int\)|\(reflect\)|\(d2f" (:name %))
                  (mapcat :methods (:classes inv)))))
  (testing "varargs and exact signatures stay distinct"
    (is (true? (:varargs (method-entry (class-entry inv "java.lang.String") "format" true))))
    (let [method (method-entry (class-entry inv "java.lang.Math") "abs" true)]
      (is (= :signature (:precision method)))
      (is (seq (:signatures method)))
      (is (= [1] (exact-signature-arities method)))
      (is (every? #(= :signature (:support %)) (:signatures method)))))
  (testing "resolved overload dispatch is signature evidence"
    (let [method (method-entry (class-entry inv "java.util.ArrayList") "toArray" false)]
      (is (= [0 1] (signature-arities method)))
      (is (= [1] (exact-signature-arities method)))
      (is (= :mixed (:precision method)))
      (is (= [[["[Ljava.lang.Object;"] :arity]
              [["java.util.function.IntFunction"] :signature]
              [[] :arity]]
             (mapv (juxt :params :support) (:signatures method)))))
    (is (every? #(= :arity (:precision %))
                (:constructors (class-entry inv "java.util.ArrayList")))))
  (testing "method precision accounts for every finite exported arity"
    (let [method (method-entry (class-entry inv "java.lang.String") "toLowerCase" false)]
      (is (= [0 1] (:arities method)))
      (is (= [0] (signature-arities method)))
      (is (= :mixed (:precision method))))
    (let [method (method-entry (class-entry inv "java.lang.Integer") "parseInt" true)]
      (is (= [1 2 4] (:arities method)))
      (is (= [1 2] (signature-arities method)))
      (is (= :mixed (:precision method))))
    (let [method (method-entry (class-entry inv "java.math.BigDecimal") "abs" false)]
      (is (= [0 1] (:arities method)))
      (is (= [1] (signature-arities method)))
      (is (= :mixed (:precision method))))
    (let [method (method-entry (class-entry inv "java.lang.String") "charAt" false)]
      (is (= :arity (:precision method)))
      (is (= [] (signature-arities method)))))
  (testing "universal Object dispatch is inventoried at its ownership boundary"
    (doseq [class-name ["java.lang.Object" "java.lang.String" "java.util.ArrayList"]]
      (let [class (class-entry inv class-name)]
        (is (= [0] (:arities (method-entry class "getClass" false))) class-name)
        (is (= [0] (:arities (method-entry class "hashCode" false))) class-name)
        (is (= [0] (:arities (method-entry class "toString" false))) class-name)
        (is (= [1] (:arities (method-entry class "equals" false))) class-name)
        (is (= [0 1 2] (:arities (method-entry class "wait" false))) class-name)
        (is (= [0] (:arities (method-entry class "notify" false))) class-name)
        (is (= [0] (:arities (method-entry class "notifyAll" false))) class-name))))
  (testing "Class and Throwable methods are not misattributed to String"
    (let [string-class (class-entry inv "java.lang.String")
          class-class (class-entry inv "java.lang.Class")
          throwable-class (class-entry inv "java.lang.Throwable")]
      (is (= [0] (:arities (method-entry class-class "getName" false))))
      (is (= [0] (:arities (method-entry class-class "isArray" false))))
      (is (= [0] (:arities (method-entry throwable-class "getMessage" false))))
      (is (= [0] (:arities (method-entry throwable-class "getLocalizedMessage" false))))
      (is (= [0] (:arities (method-entry throwable-class "getCause" false))))
      (is (= [0] (:arities (method-entry throwable-class "getStackTrace" false))))
      (is (= [0 1] (:arities (method-entry throwable-class "printStackTrace" false))))
      (doseq [method-name ["getName" "getCanonicalName" "getSimpleName" "isArray"
                           "getMessage" "getLocalizedMessage"]]
        (is (nil? (method-entry string-class method-name false)) method-name))))
  (testing "pure varargs exports its minimum callable arity"
    (is (= 1 (:varargs-min (method-entry (class-entry inv "java.lang.String") "format" true))))
    (is (= 1 (:varargs-min (method-entry (class-entry inv "java.lang.String") "join" true))))
    (is (= 0 (:varargs-min (method-entry (class-entry inv "java.util.Arrays") "asList" true))))
    (is (= 0 (:varargs-min (method-entry (class-entry inv "java.util.List") "of" true)))))
  (testing "an interface answers Object's methods, and they do not make it callable"
    (doseq [class-name ["java.util.List" "java.util.Map"]
            method-name ["getClass" "hashCode" "toString"]]
      (is (= [0] (:arities (method-entry (class-entry inv class-name) method-name false)))
          (str class-name " " method-name)))
    (is (= [] (:methods (class-entry inv "java.io.Serializable")))))
  (testing "a class whose dispatch arms are not listed says so"
    (is (= :complete (:instance-dispatch (class-entry inv "java.lang.String"))))
    (is (= :complete (:instance-dispatch (class-entry inv "java.io.File"))))
    (is (= :partial (:instance-dispatch (class-entry inv "java.util.Calendar")))))
  (testing "java.time loads for the inventory, which nothing here had asked for"
    (is (= [3] (:arities (method-entry (class-entry inv "java.time.LocalDate") "of" true))))
    (is (= [1] (:arities (method-entry (class-entry inv "java.time.LocalDate") "plusDays" false)))))
  (testing "generation is deterministic"
    (is (= inv (jolt.host/java-api-inventory))))
  (testing "a class keeps its kind once a type's body has named it, and a nested one is no fn"
    (try (eval '(deftype KindT [] java.io.Reader)) (catch Throwable _ nil))
    (let [inv (jolt.host/java-api-inventory)]
      (is (= [:class :class :class :interface]
             (map #(:kind (class-entry inv %))
                  ["java.io.Writer" "java.io.Reader" "java.lang.Number" "java.lang.Runnable"])))
      (is (= [] (for [class (:classes inv)
                      :when (and (re-find #"^javax?\." (:name class))
                                 (some #{"clojure.lang.AFunction"} (:supers class)))]
                  (:name class)))))))

;; ---- the classes marked :complete ----
;; Their methods come from dispatch code that names none, so the inventory lists them
;; by hand (api-manifest.ss api-dispatch-method-rows). These tests call each one on a
;; value of the class: a listed method that is not answered fails, and so does one of
;; the JDK's that is answered and not listed.

(def scratch
  (doto (java.io.File. (System/getProperty "java.io.tmpdir") (str "jolt-api-manifest-" (random-uuid)))
    (.mkdirs)))

(defn scratch-file []
  (doto (java.io.File. scratch (str (random-uuid) ".txt")) (spit "hello")))

(defn in [] (java.io.ByteArrayInputStream. (.getBytes "abcdefghijklmnop")))
(defn out [] (java.io.ByteArrayOutputStream.))
(defn rdr [] (java.io.StringReader. "abc"))
(defn wtr [] (java.io.StringWriter.))

(def samples
  {"java.io.BufferedInputStream" #(java.io.BufferedInputStream. (in))
   "java.io.BufferedOutputStream" #(java.io.BufferedOutputStream. (out))
   "java.io.BufferedReader" #(java.io.BufferedReader. (rdr))
   "java.io.BufferedWriter" #(java.io.BufferedWriter. (wtr))
   "java.io.ByteArrayInputStream" in
   "java.io.ByteArrayOutputStream" out
   "java.io.DataInputStream" #(java.io.DataInputStream. (in))
   "java.io.DataOutputStream" #(java.io.DataOutputStream. (out))
   "java.io.File" scratch-file
   "java.io.FileInputStream" #(java.io.FileInputStream. (scratch-file))
   "java.io.FileOutputStream" #(java.io.FileOutputStream. (scratch-file))
   "java.io.FileReader" #(java.io.FileReader. (scratch-file))
   "java.io.FileWriter" #(java.io.FileWriter. (scratch-file))
   "java.io.InputStreamReader" #(java.io.InputStreamReader. (in))
   "java.io.OutputStreamWriter" #(java.io.OutputStreamWriter. (out))
   "java.io.PrintStream" #(java.io.PrintStream. (out))
   "java.io.PrintWriter" #(java.io.PrintWriter. (wtr))
   "java.io.PushbackInputStream" #(java.io.PushbackInputStream. (in))
   "java.io.PushbackReader" #(java.io.PushbackReader. (rdr))
   "java.io.StringReader" rdr
   "java.io.StringWriter" wtr
   "java.lang.Boolean" (constantly true)
   "java.lang.Byte" #(byte 5)
   "java.lang.Character" (constantly \a)
   "java.lang.Double" (constantly 1.5)
   "java.lang.Float" #(float 1.5)
   "java.lang.Integer" #(int 5)
   "java.lang.Long" (constantly 5)
   "java.lang.Short" #(short 5)
   "java.lang.String" (constantly "abc")
   "java.math.BigInteger" #(biginteger 100000000000000000000)
   "java.net.URI" #(java.net.URI. "http://example.invalid/x")
   "java.net.URL" #(java.net.URL. "http://example.invalid/x")
   "java.sql.Timestamp" #(java.sql.Timestamp. 0)
   "java.time.DayOfWeek" (constantly java.time.DayOfWeek/MONDAY)
   "java.time.Duration" #(java.time.Duration/ofSeconds 5)
   "java.time.Month" (constantly java.time.Month/MAY)
   "java.time.Period" #(java.time.Period/ofDays 5)
   "java.time.temporal.ChronoField" (constantly java.time.temporal.ChronoField/YEAR)
   "java.time.temporal.ChronoUnit" (constantly java.time.temporal.ChronoUnit/DAYS)
   "java.time.temporal.ValueRange" #(java.time.temporal.ValueRange/of 1 5)
   "java.util.Date" #(java.util.Date. 0)
   "java.util.GregorianCalendar" #(java.util.GregorianCalendar. 2020 0 2)
   "java.util.Random" #(java.util.Random. 1)
   "java.util.UUID" #(java.util.UUID/randomUUID)
   "java.util.concurrent.atomic.AtomicBoolean" #(java.util.concurrent.atomic.AtomicBoolean. true)
   "java.util.concurrent.atomic.AtomicInteger" #(java.util.concurrent.atomic.AtomicInteger. 1)
   "java.util.concurrent.atomic.AtomicLong" #(java.util.concurrent.atomic.AtomicLong. 1)
   "java.util.concurrent.atomic.AtomicReference" #(java.util.concurrent.atomic.AtomicReference. 1)
   "java.util.regex.Matcher" #(doto (re-matcher #"a" "aa") (.find))
   "java.util.regex.Pattern" (constantly #"a")})

;; These list what jolt answers and stay :partial, as the jolt-lang/time library adds
;; methods to them (format, atZone, atOffset).
(def partial-samples
  {"java.time.Instant" #(java.time.Instant/ofEpochSecond 0)
   "java.time.LocalDate" #(java.time.LocalDate/of 2020 1 2)
   "java.time.LocalDateTime" #(java.time.LocalDateTime/of 2020 1 2 3 4)
   "java.time.LocalTime" #(java.time.LocalTime/of 1 2)
   "java.time.MonthDay" #(java.time.MonthDay/of 1 2)
   "java.time.Year" #(java.time.Year/of 2020)
   "java.time.YearMonth" #(java.time.YearMonth/of 2020 1)})

;; The abstract classes the table has rows for, which a value of a subclass answers.
(def base-samples
  {"java.io.InputStream" in
   "java.io.OutputStream" out
   "java.io.Reader" #(java.io.BufferedReader. (rdr))
   "java.io.Writer" wtr
   "java.lang.Number" (constantly 5)})

(def listed-by-hand
  "The classes api-dispatch-method-rows names."
  (let [source (slurp "host/chez/java/api-manifest.ss")
        [_ _ [_ rows]] (read-string (subs source (str/index-of source "(define api-dispatch-method-rows")))]
    (into (sorted-set) (mapcat first) rows)))

;; JDK 21's instance methods these classes do not answer. One that jolt gains moves
;; from here to api-dispatch-method-rows, unless a registry table lists it already.
(def unanswered
  {"java.io.BufferedInputStream"
   [["skipNBytes" 1]]
   "java.io.ByteArrayInputStream"
   [["skipNBytes" 1]]
   "java.io.DataInputStream"
   [["skipNBytes" 1]]
   "java.io.File"
   [["getFreeSpace" 0] ["getTotalSpace" 0] ["getUsableSpace" 0]]
   "java.io.FileInputStream"
   [["getFD" 0] ["skipNBytes" 1]]
   "java.io.FileOutputStream"
   [["getFD" 0]]
   "java.io.PrintStream"
   [["charset" 0] ["writeBytes" 1]]
   "java.io.PushbackInputStream"
   [["skipNBytes" 1]]
   "java.io.PushbackReader"
   [["mark" 1] ["markSupported" 0] ["reset" 0]]
   "java.io.StringReader"
   [["markSupported" 0]]
   "java.lang.Boolean"
   [["describeConstable" 0]]
   "java.lang.Byte"
   [["describeConstable" 0]]
   "java.lang.Character"
   [["describeConstable" 0]]
   "java.lang.Double"
   [["describeConstable" 0] ["resolveConstantDesc" 1]]
   "java.lang.Float"
   [["describeConstable" 0] ["resolveConstantDesc" 1]]
   "java.lang.Integer"
   [["describeConstable" 0] ["resolveConstantDesc" 1]]
   "java.lang.Long"
   [["describeConstable" 0] ["resolveConstantDesc" 1]]
   "java.lang.Short"
   [["describeConstable" 0]]
   "java.lang.String"
   [["describeConstable" 0] ["resolveConstantDesc" 1] ["splitWithDelimiters" 2]]
   "java.math.BigInteger"
   [["add" 1] ["and" 1] ["andNot" 1] ["bitCount" 0] ["byteValueExact" 0] ["clearBit" 1]
    ["divide" 1] ["divideAndRemainder" 1] ["flipBit" 1] ["gcd" 1] ["getLowestSetBit" 0]
    ["intValueExact" 0] ["isProbablePrime" 1] ["longValueExact" 0] ["max" 1] ["min" 1]
    ["mod" 1] ["modInverse" 1] ["modPow" 2] ["multiply" 1] ["nextProbablePrime" 0]
    ["not" 0] ["or" 1] ["parallelMultiply" 1] ["pow" 1] ["remainder" 1] ["setBit" 1]
    ["shortValueExact" 0] ["sqrt" 0] ["sqrtAndRemainder" 0] ["subtract" 1] ["testBit" 1]
    ["toByteArray" 0] ["xor" 1]]
   "java.net.URI"
   [["parseServerAuthority" 0]]
   "java.net.URL"
   [["getContent" 0 1] ["sameFile" 1]]
   "java.sql.Timestamp"
   [["clone" 0] ["setDate" 1] ["setHours" 1] ["setMinutes" 1] ["setMonth" 1]
    ["setNanos" 1] ["setSeconds" 1] ["setTime" 1] ["setYear" 1] ["toGMTString" 0]
    ["toLocaleString" 0]]
   "java.time.DayOfWeek"
   [["describeConstable" 0] ["query" 1]]
   "java.time.Month"
   [["describeConstable" 0] ["query" 1]]
   "java.time.Period"
   [["getChronology" 0]]
   "java.time.temporal.ChronoField"
   [["describeConstable" 0] ["resolve" 3]]
   "java.time.temporal.ChronoUnit"
   [["describeConstable" 0]]
   "java.util.Date"
   [["clone" 0] ["setDate" 1] ["setHours" 1] ["setMinutes" 1] ["setMonth" 1]
    ["setSeconds" 1] ["setTime" 1] ["setYear" 1] ["toGMTString" 0] ["toLocaleString" 0]]
   ;; the names are locale data, and the settings a calendar would have to keep
   "java.util.GregorianCalendar"
   [["getDisplayName" 3] ["getDisplayNames" 3] ["getGreatestMinimum" 1]
    ["getGregorianChange" 0] ["getLeastMaximum" 1] ["isSet" 1] ["setFirstDayOfWeek" 1]
    ["setGregorianChange" 1] ["setLenient" 1] ["setMinimalDaysInFirstWeek" 1]
    ["toZonedDateTime" 0]]
   "java.util.Random"
   [["doubles" 0 1 2 3] ["ints" 0 1 2 3] ["isDeprecated" 0] ["longs" 0 1 2 3]
    ["nextDouble" 1 2] ["nextExponential" 0] ["nextFloat" 1 2] ["nextGaussian" 2]
    ["nextLong" 1 2]]
   "java.util.concurrent.atomic.AtomicBoolean"
   [["compareAndExchange" 2] ["compareAndExchangeAcquire" 2]
    ["compareAndExchangeRelease" 2] ["getAcquire" 0] ["getOpaque" 0] ["getPlain" 0]
    ["lazySet" 1] ["setOpaque" 1] ["setPlain" 1] ["setRelease" 1] ["weakCompareAndSet" 2]
    ["weakCompareAndSetAcquire" 2] ["weakCompareAndSetPlain" 2]
    ["weakCompareAndSetRelease" 2] ["weakCompareAndSetVolatile" 2]]
   "java.util.concurrent.atomic.AtomicInteger"
   [["compareAndExchange" 2] ["compareAndExchangeAcquire" 2]
    ["compareAndExchangeRelease" 2] ["getAcquire" 0] ["getOpaque" 0] ["getPlain" 0]
    ["lazySet" 1] ["setOpaque" 1] ["setPlain" 1] ["setRelease" 1] ["weakCompareAndSet" 2]
    ["weakCompareAndSetAcquire" 2] ["weakCompareAndSetPlain" 2]
    ["weakCompareAndSetRelease" 2] ["weakCompareAndSetVolatile" 2]]
   "java.util.concurrent.atomic.AtomicLong"
   [["compareAndExchange" 2] ["compareAndExchangeAcquire" 2]
    ["compareAndExchangeRelease" 2] ["getAcquire" 0] ["getOpaque" 0] ["getPlain" 0]
    ["lazySet" 1] ["setOpaque" 1] ["setPlain" 1] ["setRelease" 1] ["weakCompareAndSet" 2]
    ["weakCompareAndSetAcquire" 2] ["weakCompareAndSetPlain" 2]
    ["weakCompareAndSetRelease" 2] ["weakCompareAndSetVolatile" 2]]
   "java.util.concurrent.atomic.AtomicReference"
   [["compareAndExchange" 2] ["compareAndExchangeAcquire" 2]
    ["compareAndExchangeRelease" 2] ["getAcquire" 0] ["getOpaque" 0] ["getPlain" 0]
    ["lazySet" 1] ["setOpaque" 1] ["setPlain" 1] ["setRelease" 1] ["weakCompareAndSet" 2]
    ["weakCompareAndSetAcquire" 2] ["weakCompareAndSetPlain" 2]
    ["weakCompareAndSetRelease" 2] ["weakCompareAndSetVolatile" 2]]
   "java.util.regex.Matcher"
   [["appendReplacement" 2] ["appendTail" 1] ["hasAnchoringBounds" 0] ["hasMatch" 0]
    ["hasTransparentBounds" 0] ["hitEnd" 0] ["namedGroups" 0] ["pattern" 0]
    ["requireEnd" 0] ["reset" 1] ["results" 0] ["toMatchResult" 0]
    ["useAnchoringBounds" 1] ["usePattern" 1] ["useTransparentBounds" 1]]
   "java.util.regex.Pattern"
   [["asMatchPredicate" 0] ["asPredicate" 0] ["namedGroups" 0] ["splitAsStream" 1]
    ["splitWithDelimiters" 2]]})

(def object-methods #{"getClass" "hashCode" "toString" "equals" "wait" "notify" "notifyAll"})

(defn- takes?
  "Any failure but a missing method is the method's own."
  [make method-name args]
  (let [value (make)]
    (try (clojure.lang.Reflector/invokeInstanceMethod value method-name (object-array args))
         true
         (catch Throwable e
           (not (or (instance? clojure.lang.ArityException e)
                    (re-find #"^No matching (method|field)" (str (ex-message e)))))))))

(defn answers?
  "Whether a value of the class has the method at this arity. The arguments are nil, or
  nil and zeros: a nil fits no int parameter of an overloaded method, on the JVM either."
  [make method-name arity]
  (or (takes? make method-name (repeat arity nil))
      (and (> arity 1)
           (takes? make method-name (cons nil (repeat (dec arity) 0))))))

(defn listed-methods [class-name]
  (set (for [m (:methods (class-entry inv class-name))
             :when (not (or (:static? m) (object-methods (:name m))))
             n (:arities m)]
         [(:name m) n])))

(deftest complete-classes-list-what-they-answer
  (try
    (testing "every class marked complete has a sample"
      (is (= (set (keys samples))
             (disj (set (map :name (filter #(= :complete (:instance-dispatch %)) (:classes inv))))
                   "java.math.BigDecimal"))))
    (testing "every class with rows of its own has one"
      (is (= [] (into [] (remove (merge samples partial-samples base-samples)) listed-by-hand))))
    (testing "the probe tells a method from a missing one"
      (is (answers? scratch-file "getName" 0))
      (is (not (answers? scratch-file "noSuchMethod" 0)))
      (is (not (answers? (samples "java.time.Period") "plusDays" 3))))
    (doseq [[class-name make] samples
            :let [listed (listed-methods class-name)]]
      (doseq [[method-name arity] listed]
        (is (answers? make method-name arity)
            (str class-name " lists " method-name "/" arity " and does not answer it")))
      (doseq [[method-name & arities] (unanswered class-name), arity arities]
        (is (not (or (listed [method-name arity]) (answers? make method-name arity)))
            (str class-name " answers " method-name "/" arity ": list it"))))
    (doseq [[class-name make] (merge partial-samples base-samples)
            :let [listed (listed-methods class-name)]]
      (is (= :partial (:instance-dispatch (class-entry inv class-name))) class-name)
      (is (<= (if (base-samples class-name) 3 11) (count listed)) class-name)
      (doseq [[method-name arity] listed]
        (is (answers? make method-name arity)
            (str class-name " lists " method-name "/" arity " and does not answer it"))))
    (finally
      (doseq [f (.listFiles scratch)] (.delete f))
      (.delete scratch))))

(let [{:keys [fail error]} (run-tests 'api-manifest-test)]
  (when (pos? (+ fail error))
    (System/exit 1)))
