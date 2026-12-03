(ns jolt-fuzz.compare
  "Deciding whether two runtimes' results for one form diverge, and how badly.

  A result is a runner line: a canonical value, or \"!THROW <class> <root
  class> <message>\", \"!READ …\", \"!HANG\", \"!CRASH\". Both sides are
  normalized first (identity hashes, gensym numbers, the BigInt N suffix),
  then classified into a bucket. A bucket's severity says whether it is worth
  a person's time: jolt failing where the JVM answers is; jolt answering where
  the JVM throws is mostly the documented permissive superset.

  Known divergences are matched by rules, each naming the entry in jolt's
  test/conformance/known-divergences.edn (or the README) that documents it.
  A matched divergence is counted under the rule, not reported."
  (:require [clojure.string :as str]))

(defn normalize [s]
  (-> s
      (str/replace #"([A-Za-z;$_])@[0-9a-f]+" "$1@H")
      (str/replace #"0x[0-9a-f]+" "0xH")
      (str/replace #"G__\d+" "G__N")
      (str/replace #"__\d+__auto__" "__N__auto__")
      (str/replace #"\bp\d*__\d+#" "p#")
      (str/replace #"\brest__\d+#" "rest#")
      (str/replace #"\$fn__\d+" "\\$fn__N")
      (str/replace #"\beval\d+" "evalN")
      ;; one exact integer type: 5N and 5 are the same value on jolt
      (str/replace #"(\d)N\b" "$1")
      ;; the JDK's ClassCastException names the classes' modules; jolt has none
      (str/replace #" \([^()]*(?:module|loader)[^()]*\)" "")))

(defn parse-result [s]
  (let [s (normalize (or s "!MISSING"))]
    (cond
      (= s "!HANG") {:kind :hang}
      (= s "!CRASH") {:kind :crash}
      (= s "!MISSING") {:kind :crash}
      (str/starts-with? s "!READ ") (assoc (parse-result (subs s 6)) :read true)
      (str/starts-with? s "!THROW ")
      (let [[_ cls root msg] (re-matches #"!THROW (\S+) (\S+) (.*)" s)]
        {:kind :throw :cls cls :root root :msg (or msg "") :text s})
      :else {:kind :value :text s})))

(def severity
  {:value :high :jolt-throws :high :jolt-hang :high :jolt-crash :high
   :jvm-throws :low :throw-class :low :jvm-hang :low :nan :low :ulp :low})

(def ^:private double-token #"-?\d+\.\d+(?:E-?\d+)?")

(defn- close? [x y]
  (or (= x y)
      (< (Math/abs (- x y)) (* 1e-12 (max (Math/abs x) (Math/abs y))))))

(defn- ulp-only?
  "Do two renderings differ only in doubles that agree to 12 digits? A host's
  libm and the JVM's Math may round a transcendental differently in the last
  place, which is no Clojure semantics."
  [a b]
  (let [na (re-seq double-token a) nb (re-seq double-token b)]
    (and (seq na)
         (= (str/replace a double-token "D") (str/replace b double-token "D"))
         (= (count na) (count nb))
         (every? true? (map #(close? (parse-double %1) (parse-double %2)) na nb)))))

(defn bucket
  "nil when the two results agree, else the divergence's bucket."
  [jvm jolt]
  (let [a (parse-result jvm) b (parse-result jolt)
        ka (:kind a) kb (:kind b)]
    (cond
      (and (= ka :value) (= kb :value))
      (when (not= (:text a) (:text b))
        (if (ulp-only? (:text a) (:text b)) :ulp :value))
      (and (= ka :throw) (= kb :throw)) (when (not= (:root a) (:root b)) :throw-class)
      (and (#{:hang :crash} ka) (#{:hang :crash} kb)) nil
      ;; both ran out: the JVM's heap or stack limit, jolt's stall or kill
      (and (= ka :throw) (#{"OutOfMemoryError" "StackOverflowError"} (:root a)) (#{:hang :crash} kb)) nil
      (#{:hang :crash} kb) (if (= kb :hang) :jolt-hang :jolt-crash)
      (#{:hang :crash} ka) :jvm-hang
      (= kb :throw) :jolt-throws
      (= ka :throw) :jvm-throws)))

;; ---- documented divergences ------------------------------------------------

(defn- contains-any? [s subs] (some #(str/includes? s %) subs))

(def rules
  [{:id :overflow-promotes
    :doc "known-divergences.edn: an add whose operands were never proven long promotes to a bignum where the JVM raises (the 2^60 loop-overflow note)"
    :match (fn [{:keys [b jvm]}]
             (and (#{:jvm-throws :throw-class} b)
                  (= "ArithmeticException" (:root jvm))
                  (re-find #"overflow" (:msg jvm))))}
   {:id :bigint-collapse
    :doc "known-divergences.edn :integer-box-model / :numeric-model: one exact integer type, so a BigInt in long range is a Long and a format or bit op the JVM refuses for BigInt answers"
    :match (fn [{:keys [b jvm]}]
             (and (= b :jvm-throws) (str/includes? (:msg jvm) "clojure.lang.BigInt")))}
   {:id :lazy-seq-str
    :doc "known-divergences.edn: (str (map inc [1 2])) is \"(2 3)\" on jolt, the JVM prints the LazySeq's identity"
    :match (fn [{:keys [b jvm]}]
             (and (= b :value) (re-find #"clojure\.lang\.\w+@H" (:text jvm))))}
   {:id :format-width
    :doc "known-divergences.edn: %x / %X / %o widen by the argument's Java type on the JVM; jolt takes the narrowest width holding the value"
    :match (fn [{:keys [b form]}]
             (and (#{:value :jvm-throws} b) (re-find #"%[-#+ 0,(]*\d*(\.\d+)?[xXo]" form)))}
   {:id :char-out-of-range
    :doc "known-divergences.edn: (char 128515) answers the code point; a jolt char is a code point, not a UTF-16 unit"
    :match (fn [{:keys [b jvm]}]
             (and (= b :jvm-throws) (str/includes? (:msg jvm) "out of range for char")))}
   {:id :reader-conditional
    :doc "known-divergences.edn :reader-model: read-string accepts #?(...) without :read-cond, and nested #() reads"
    :match (fn [{:keys [form]}] (contains-any? form ["#?(" "#(#("]))}
   {:id :nan
    :doc "known-divergences.edn: NaN compares by value on jolt ((= ##NaN ##NaN) and NaN in collections); ordering with NaN is unspecified"
    :match (fn [{:keys [b form]}] (and (#{:value :jvm-throws} b) (str/includes? form "NaN")))}
   {:id :identity-hash
    :doc "not a divergence: an array's or an object's hash is its identity, different on every run"
    :match (fn [{:keys [b form]}]
             (and (= b :value) (re-find #"\(hash \((int-array|long-array|double-array|object-array|to-array|into-array|Object\.)" form)))}
   {:id :numeric-equals
    :doc "known-divergences.edn :numeric-model: .equals on numbers answers what = answers ((.equals {:a 1} {:a 1N}), (.equals 1.5M 1.50M))"
    :match (fn [{:keys [b form]}]
             (and (= b :value) (str/includes? form "(.equals")
                  (not (str/includes? form "FzRec"))))}
   {:id :compile-error-class
    :doc "known-divergences.edn: a compile diagnostic is an ExceptionInfo carrying :jolt.error/kind, where the JVM raises a CompilerException"
    :match (fn [{:keys [b jvm jolt]}]
             (and (= b :throw-class) (str/includes? (:cls jvm) "CompilerException")
                  (= "ExceptionInfo" (:cls jolt))))}
   {:id :digit-separators
    :doc "README Differences: the reader takes digit separators such as 1_000_000"
    :match (fn [{:keys [b form]}] (and (= b :jvm-throws) (re-find #"\d_\d" form)))}
   {:id :print-dup-int
    :doc "known-divergences.edn: *print-dup* of an int, short, byte or small BigInteger prints as a Long, there being one integer type"
    :match (fn [{:keys [b jvm]}]
             (and (= b :value)
                  (re-find #"#=\(java\.lang\.(Integer|Short|Byte)\.|#=\(java\.math\.BigInteger\." (:text jvm))))}
   {:id :ratio-to-double
    :doc "known-divergences.edn (jolt-p4u05): a ratio becomes the nearest double; the JVM's Ratio.doubleValue rounds through BigDecimal at DECIMAL64 first, so (double 2/3) differs in the last place"
    :match (fn [{:keys [b form]}]
             (and (#{:value :ulp} b) (re-find #"(?<![\d.])\d+/\d+(?![\d.])" form)))}
   {:id :identical-numbers
    :doc "known-divergences.edn :concurrency-model / :integer-box-model: a number has no box identity, so identical? on equal numbers is true"
    :match (fn [{:keys [b form]}] (and (= b :value) (str/includes? form "(identical? ")))}
   {:id :bigint-predicates
    :doc "known-divergences.edn :integer-box-model: a BigInt in long range is a Long, so int? and its kin answer true for it"
    :match (fn [{:keys [b form]}]
             (and (= b :value) (re-find #"\((int|nat-int|pos-int|neg-int)\? " form)
                  (re-find #"bigint|biginteger|\dN\b" form)))}
   {:id :format-hash-int
    :doc "known-divergences.edn :integer-box-model: %h hashes the value as a Long; the JVM hashes an int-returning call's Integer"
    :match (fn [{:keys [b form]}] (and (= b :value) (re-find #"%[-#+ 0,(]*\d*(\.\d+)?[hH]" form)))}
   {:id :libm-last-digit
    :doc "known-divergences.edn: Math's transcendentals are the platform libm's, whose last digit differs from fdlibm on a few inputs in a thousand"
    :match (fn [{:keys [b form]}]
             (and (= b :ulp)
                  (re-find #"(?i)math/|\b(sin|cos|tan|asin|acos|atan2?|sinh|cosh|tanh|exp|expm1|log|log1p|pow|hypot)\b" form)))}
   {:id :distinct-any-coll
    :doc "known-divergences.edn: distinct takes its head off the seq, so it accepts a set or a map where the reference's [[f :as xs]] destructure refuses them"
    :match (fn [{:keys [b form jvm]}]
             (and (= b :jvm-throws) (str/includes? form "(distinct ")
                  (str/includes? (:msg jvm) "nth not supported")))}
   {:id :primitive-array-coerce
    :doc "known-divergences.edn :permissive: a primitive array coerces what aset hands it, where the JVM's reflective aset refuses a box of another type"
    :match (fn [{:keys [b jvm]}]
             (and (= b :jvm-throws) (str/includes? (:msg jvm) "No matching method aset")))}
   {:id :int-cast-width
    :doc "known-divergences.edn :integer-box-model: int/short/byte box as Long, so an Integer-typed overload or wrap is not visible"
    :match (fn [{:keys [b form]}]
             (and (#{:value :jvm-throws} b)
                  (contains-any? form ["Integer/" "(int " "(short " "(byte " "unchecked-int"
                                       "unchecked-short" "unchecked-byte" "unchecked-char"])))}])

;; ---- divergences already filed ---------------------------------------------
;; Not documented by jolt, so still bugs, but already filed upstream: a repeat
;; is counted under the finding's id rather than shown again. Each id leads with
;; the jolt-lang/jolt PR or issue number that tracks it (gh-2008 is #2008). When
;; that PR merges, its rule stops matching anything; delete it then, and a
;; rule that still matches after its fix landed is a regression to look at.

(defn- jolt-said [jolt] (str (:text jolt) (:msg jolt)))

(def known
  [{:id :gh-2008-cat-reduced
    :match (fn [{:keys [b form jolt]}]
             (and (#{:value :jolt-throws} b) (re-find #"\b(cat|mapcat)\b" form)
                  (re-find #"#deref|Reduced" (jolt-said jolt))))}
   {:id :gh-2010-bit-index-mask
    :match (fn [{:keys [b form]}]
             (and (#{:value :jolt-throws :jolt-crash :throw-class} b) (re-find #"\(bit-(test|set|clear|flip) " form)))}
   {:id :gh-2011-bigdec-preferred-scale
    :match (fn [{:keys [b form]}]
             (and (#{:value :ulp} b) (re-find #"\((/|quot|rem|mod) " form) (re-find #"\dM\b" form)))}
   {:id :gh-2012-sort-keeps-meta
    :match (fn [{:keys [b form]}]
             (and (= b :value) (str/includes? form "(meta ") (re-find #"\((sort|sort-by) " form)))}
   {:id :gh-2016-core-overlay
    ;; reductions at reduced, update-keys/-vals meta, dotimes' long count
    :match (fn [{:keys [b form jolt]}]
             (and (#{:value :jolt-throws} b)
                  (or (and (str/includes? form "reductions") (re-find #"#deref|Reduced" (jolt-said jolt)))
                      (and (str/includes? form "(meta ") (re-find #"\(update-(keys|vals) " form))
                      (str/includes? form "(dotimes "))))}
   {:id :gh-2036-cl-format
    :match (fn [{:keys [b jolt]}]
             (and (= b :jolt-throws)
                  (re-find #"is not implemented|Directive \\\\\"[eEgGpP]\\\\\" is undefined|Directive \"[eEgGpP]\" is undefined"
                           (str (:msg jolt)))))}
   {:id :gh-2024-reduce-kv
    :match (fn [{:keys [b jolt]}]
             (and (#{:jolt-throws :throw-class} b) (str/includes? (str (:msg jolt)) ":kv-reduce of protocol")))}
   {:id :gh-2040-negative-zero
    :match (fn [{:keys [b jvm jolt]}]
             (and (= b :value)
                  (= (str/replace (:text jvm) #"(?<![\d.])0\.0" "Z") (str/replace (:text jolt) #"-0\.0" "Z"))))}
   {:id :gh-2017-bigint-of-bigdec
    :match (fn [{:keys [b jolt]}] (and (#{:jolt-throws :throw-class} b) (str/includes? (str (:msg jolt)) "is not a real number")))}
   {:id :gh-2013-gh-2019-str-quoting
    ;; str/join, format's %s and str of a sorted coll render nested strings
    ;; and chars unreadably
    :match (fn [{:keys [b jvm jolt]}]
             (and (= b :value) (re-find #"\\[\"\\]" (:text jvm))
                  (= (str/replace (:text jvm) #"[\\\"]" "") (str/replace (:text jolt) #"[\\\"]" ""))))}
   {:id :gh-2045-comparator-int-result
    ;; the JVM's fn-as-Comparator takes the int value of a long result
    :match (fn [{:keys [b form]}] (and (= b :value) (str/includes? form "(fn [a b] (- a b))")))}
   {:id :gh-2027-pow-generic
    :match (fn [{:keys [b form jolt]}] (and (= b :value) (str/includes? form "pow") (str/includes? (:text jolt) "NaN")))}
   {:id :gh-2020-double-tostring-float
    :match (fn [{:keys [b form]}] (and (= b :value) (str/includes? form "Double/toString") (str/includes? form "(float ")))}
   {:id :gh-2042-regex-word-boundary
    :match (fn [{:keys [b form]}] (and (#{:value :jolt-throws} b) (str/includes? form "\\b")))}
   {:id :gh-2026-format-upper-nonfinite
    :match (fn [{:keys [b form jvm]}] (and (= b :value) (re-find #"%[^%]*[EG]" form) (re-find #"INFINITY|NAN" (:text jvm))))}
   {:id :gh-2026-format-alternate-point
    :match (fn [{:keys [b form]}] (and (= b :value) (re-find #"%[-+ 0,(]*#[-+ 0,(]*\d*\.0[efEf]" form)))}
   {:id :gh-2025-regroups-class
    :match (fn [{:keys [b jvm jolt]}] (and (= b :throw-class) (= "IllegalStateException" (:root jvm))
                                           (str/includes? (str (:msg jolt)) "No match found")))}
   {:id :gh-2043-format-error-class
    :match (fn [{:keys [b form jvm]}] (and (= b :throw-class) (str/includes? form "(format ")
                                           (re-find #"Format" (:root jvm))))}
   {:id :gh-2020-tostring-infinite
    :match (fn [{:keys [b jvm jolt]}]
             (and (= b :value) (re-find #"##-?[Ii]nf|##NaN" (:text jolt))
                  (re-find #"[Ii]nfinity|NaN" (:text jvm))))}
   {:id :gh-2021-split-trailing-empty
    :match (fn [{:keys [b form jvm jolt]}]
             (and (= b :value) (re-find #"split" form)
                  (= (str/replace (:text jvm) #" \"\"\]" "]") (:text jolt))))}
   {:id :gh-2022-print-level-lazy
    :match (fn [{:keys [b form]}] (and (#{:value :jolt-throws} b) (str/includes? form "*print-level*")))}
   {:id :gh-2018-bigdec-hash
    :match (fn [{:keys [b form]}] (and (= b :value) (str/includes? form "(hash") (re-find #"\dM\b" form)))}
   {:id :gh-2011-bigdec-math-context
    :match (fn [{:keys [b form]}] (and (#{:value :jolt-throws :jvm-throws} b) (str/includes? form "with-precision")))}
   {:id :gh-2032-record-equals-map
    :match (fn [{:keys [b form]}] (and (= b :value) (str/includes? form ".equals") (str/includes? form "FzRec")))}
   {:id :gh-2031-partition-zero
    :match (fn [{:keys [b form]}] (and (= b :value) (re-find #"\(partitionv? 0 " form)))}
   {:id :gh-2045-nth-message
    :match (fn [{:keys [b jvm jolt]}] (and (= b :value) (= "nil" (:text jvm)) (str/includes? (:text jolt) "out of bounds")))}
   {:id :gh-2033-format-bigdec-zero-exponent
    :match (fn [{:keys [b form]}] (and (= b :value) (re-find #"%[-#+ 0,(]*\d*(\.\d+)?[eEgG]" form) (re-find #"0E[+-]?\d+M|0\.0+M" form)))}
   {:id :gh-2028-nth
    :match (fn [{:keys [b form jolt]}]
             (and (#{:jolt-throws :value} b) (str/includes? form "(nth ")
                  (or (re-find #"nth not supported|forced" (str (:msg jolt) (:text jolt)))
                      (re-find #" -\d+ [^)]+\)" form))))}
   {:id :gh-2029-long-cast
    :match (fn [{:keys [jolt]}] (str/includes? (str (:msg jolt)) "exact: no exact representation"))}
   {:id :gh-2030-array-print
    :match (fn [{:keys [b jvm jolt]}]
             (and (= b :value) (str/includes? (:text jvm) "#object[[")
                  (not (str/includes? (:text jolt) "#object[["))))}
   {:id :gh-2034-split-limit
    :match (fn [{:keys [jolt]}] (re-find #"fx[-<>=?+*]*: \d+ is not a fixnum" (str (:msg jolt))))}
   {:id :gh-2044-double-division
    :match (fn [{:keys [b jvm jolt]}]
             (and (= b :jolt-throws) (str/includes? (str (:msg jolt)) "Divide by zero")
                  (re-find #"Inf|NaN" (str (:text jvm)))))}
;; found by this fuzzer and filed as beads (bd show <id>)
   {:id :jolt-v0ef1-nth-empty-lazy-seq
    :match (fn [{:keys [b form jvm]}]
             (and (#{:jvm-throws :value} b) (str/includes? form "(nth ")
                  (= "IndexOutOfBoundsException" (:root jvm))))}
   {:id :jolt-85xw9-map-entry-meta
    :match (fn [{:keys [b jvm]}]
             (and (= b :jvm-throws) (re-find #"MapEntry cannot be cast to class clojure\.lang\.IObj" (:msg jvm))))}
   {:id :jolt-7tp73-transient-record
    :match (fn [{:keys [b jvm]}]
             (and (= b :jvm-throws) (str/includes? (:msg jvm) "IEditableCollection")))}
   {:id :jolt-xj4ka-into-array-mixed
    :match (fn [{:keys [b jvm]}]
             (and (= b :jvm-throws) (str/includes? (:msg jvm) "array element type mismatch")))}
   {:id :jolt-71ncl-sorted-lone-incomparable
    :match (fn [{:keys [b jvm]}]
             (and (= b :jvm-throws) (str/includes? (:msg jvm) "Default comparator requires")))}
   {:id :jolt-t75l5-bigdec-parse-cause
    :match (fn [{:keys [b form jvm]}]
             (and (= b :throw-class) (str/includes? form "(bigdec ")
                  (= "NumberFormatException" (:cls jvm))))}
   {:id :gh-2045-minor
    :match (fn [{:keys [b form]}]
             (and (= b :value)
                  (or (and (str/includes? form "counted?") (str/includes? form "(drop "))
                      (and (str/includes? form "halt-when") (str/includes? form "(sequence "))
                      (and (str/includes? form "*print-dup*") (str/includes? form "sorted-map"))
                      (and (str/includes? form "abs") (str/includes? form "-9223372036854775808"))
                      (and (str/includes? form "pp/pprint")
                           (or (str/includes? form "*print-length* 0") (str/includes? form "set"))))))}])

(defn classify
  "{:bucket b :severity s :rule id-or-nil :known id-or-nil} or nil when the
  results agree."
  [form jvm jolt]
  (when-let [b (bucket jvm jolt)]
    (let [ctx {:b b :form form :jvm (parse-result jvm) :jolt (parse-result jolt)}
          rule (first (filter #((:match %) ctx) rules))
          kn (when-not rule (first (filter #((:match %) ctx) known)))]
      {:bucket b :severity (severity b) :rule (:id rule) :known (:id kn)})))
