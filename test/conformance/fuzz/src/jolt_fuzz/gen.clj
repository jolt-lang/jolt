(ns jolt-fuzz.gen
  "Seeded, type-directed generation of Clojure forms.

  A form is built as data and printed with pr-str, so the batch file holds
  standard syntax both readers take. Generation is directed by a kind (:num,
  :str, :coll, :xform …): a kind is filled by a literal from its pool or by a
  call from the catalog whose result has that kind, so most forms are well
  typed and reach past argument checking. Templates cover the areas where
  random composition rarely lands on the interesting shape: transducers that
  cut early, format and cl-format directives, regexes, printing under the
  print vars, destructuring, sorted collections, metadata, BigDecimal
  contexts.

  Nothing here may hang or allocate without bound: an infinite source only
  ever appears under take, and every size comes from the :count kind."
  (:refer-clojure :exclude [ints doubles chars])
  (:require [clojure.string :as str]))

(def ^:dynamic *rng* (java.util.Random. 0))

(defn rint [n] (.nextInt ^java.util.Random *rng* (int n)))
(defn chance [p] (< (.nextDouble ^java.util.Random *rng*) p))
(defn pick [xs] (nth xs (rint (count xs))))
(defn pick-n [n f] (vec (repeatedly n f)))
(defn weighted
  "Pick from [[weight thunk] ...] and call the thunk."
  [pairs]
  (let [total (reduce + (map first pairs))
        r (rint total)]
    (loop [[[w f] & more] pairs acc 0]
      (if (< r (+ acc w)) (f) (recur more (+ acc w))))))

;; ---- literal pools ---------------------------------------------------------

(def ints
  [0 1 -1 2 3 5 7 10 -5 42 -42 100 127 128 -128 255 256 1000 65535 65536
   2147483647 -2147483648 2147483648 4294967296 9007199254740993
   1152921504606846975 1152921504606846976 -1152921504606846976
   9223372036854775807 -9223372036854775808])
(def doubles
  [0.0 -0.0 1.0 -1.0 0.5 -0.5 1.5 2.5 -2.5 3.5 0.1 0.2 0.3 0.125 1.005 2.675
   1.0E-5 1.0E7 1.0E21 1.0E-300 4.9E-324 1.7976931348623157E308 3.14159
   100.0 123456789.123 -1234.5678 1.0E15 9.999999999999999E22
   ##NaN ##Inf ##-Inf])
(def ratios [1/2 -1/3 2/3 7/4 -5/2 1/1000 22/7])
(def bigdecs
  (mapv bigdec ["0" "1" "1.0" "1.50" "-2.5" "0.00" "1E+2" "1E-3" "123.456" "0E+1"
                "1.005" "3.14159" "-0.0001" "100.00" "2.675" "9.99"]))
(def bigints
  (mapv bigint ["9223372036854775808" "-9223372036854775809"
                "123456789012345678901234567890" "18446744073709551616"]))
(def float-seeds [0.1 1.5 -0.0 1.0E10 3.4E38 1.0E-40 2.5 -7.25 16777217.0])
(def chars [\a \Z \0 \9 \space \newline \tab \" \\ \é \ß \- \_ \. \( \] \, \u0000
            \u00A0 \u2028 \Ω \x \y \z])
(def strs
  ["" "a" "abc" "Hello World" "  padded  " "a,b,,c," "x\ny\r\nz" "tab\there"
   "quote\"d" "back\\slash" "ünïcödé" "ß" "İ" "123" "-12.5" "1e3" "NaN" "true"
   ":kw" "a.b.c" "$1" "%s %d" "aaa" "AbCdEf" "\u00A0x\u00A0" "a1b22c333"
   "foo bar  baz" "the quick brown fox" "ﬁ" "ΣΑΣ" "0x1F" "007" "1_000" " 42 "
   "a/b" "\\n" "{:a 1}" "[1 2]" "#{}" "nil"])
(def kws [:a :b :c :k/w :ns/a :a.b/c :x-y :? :ns/b :d :e])
(def syms ['a 'b 'ns/x 'x.y 'clojure.core/+ 'foo-bar '*x*])
(def regex-srcs
  ["a" "a+" "a*" "[a-c]+" "\\d+" "\\w+" "\\s+" "(a)(b)?" "(\\d)(\\w)" "^a" "c$"
   "\\b\\w" "(?i)a" "(?m)^\\w" "(?s)a.b" "a.b" "(?<n>\\d+)" "(a|ab)(c|bcd)"
   "\\p{L}+" "\\p{Lu}" "[^a]" "x*" "" "(?=b)" "a(?!b)" "(?<=a)b" "(a)\\1" "\\." ","
   "\\s*,\\s*" "[aeiou]" "(\\w)(\\w)" "\\W+" "o" "[.]" "\\$" "a{2,}" "a{1,2}?"
   "(?:ab)+" "[\\p{L}&&[^a]]+" "\\Qa.b\\E" "\\R" "\\h"])
(def repl-strs ["-" "" "$1" "\\$" "$0$0" "[$1]" "x" "${n}" "\\\\"])

(defn gen-int [] (if (chance 0.6) (pick ints) (- (rint 200) 100)))
(defn gen-count [] (if (chance 0.05) -1 (rint 12)))
(defn gen-idx [] (- (rint 12) 1))
(defn gen-double [] (if (chance 0.7) (pick doubles) (/ (- (rint 20000) 10000) 100.0)))
(defn gen-float [] (list 'float (pick float-seeds)))
(defn gen-num []
  (weighted [[6 gen-int] [5 gen-double] [2 #(pick ratios)] [3 #(pick bigdecs)]
             [1 #(pick bigints)] [1 gen-float]]))
(defn gen-str [] (if (chance 0.85) (pick strs) (str (pick strs) (pick strs))))
(defn gen-regex []
  (if (chance 0.5)
    (re-pattern (pick regex-srcs))
    (list 're-pattern (pick regex-srcs))))

;; ---- kinds -----------------------------------------------------------------

(declare gen gen-coll gen-ncoll gen-fn1 gen-xform)

(defn quote-if-needed
  "A list or symbol literal has to be quoted to evaluate to itself."
  [x]
  (if (or (symbol? x) (seq? x)) (list 'quote x) x))

(defn gen-scalar []
  (weighted [[5 gen-num] [4 gen-str] [2 #(pick chars)] [3 #(pick kws)]
             [1 #(list 'quote (pick syms))] [1 #(pick [nil true false])]]))

(defn gen-key [] (weighted [[5 #(pick kws)] [3 gen-int] [2 gen-str] [1 #(pick [nil true])]]))

(defn small-vec [elem n] (vec (repeatedly n elem)))

(defn gen-vec-lit [elem]
  (small-vec elem (rint 7)))

(defn gen-map-lit [kf vf]
  (let [n (rint 7)
        ks (distinct (repeatedly n kf))]
    (if (> (count ks) 8)
      (cons 'hash-map (mapcat (fn [k] [k (vf)]) ks))
      (into {} (map (fn [k] [k (vf)]) ks)))))

(defn gen-set-lit [elem]
  (let [xs (distinct (repeatedly (rint 7) elem))]
    (cons 'hash-set xs)))

(defn homogeneous-elem []
  (pick [gen-int #(pick [1 2 3 4 5 6 7 8 9 10 -1 0]) gen-str #(pick kws) gen-double
         #(pick chars)]))

(defn gen-sorted-map []
  (let [kf (pick [#(pick [1 2 3 4 5 6 7 -1 0 10]) #(pick kws) gen-str])
        ks (distinct (repeatedly (rint 6) kf))]
    (weighted [[5 #(cons 'sorted-map (mapcat (fn [k] [k (gen-scalar)]) ks))]
               [1 #(list* 'sorted-map-by '> (mapcat (fn [k] [k (gen-scalar)]) (filter number? ks)))]])))

(defn gen-sorted-set []
  (let [ef (homogeneous-elem)
        xs (repeatedly (rint 7) ef)]
    (weighted [[5 #(cons 'sorted-set xs)]
               [1 #(list* 'sorted-set-by '> (filter number? xs))]])))

(defn gen-any-elem [depth]
  (if (and (< depth 2) (chance 0.15)) (gen-coll (inc depth)) (gen-scalar)))

(defn gen-coll
  ([] (gen-coll 0))
  ([depth]
   (weighted
    [[6 #(gen-vec-lit (fn [] (gen-any-elem depth)))]
     [3 #(gen-map-lit gen-key (fn [] (gen-any-elem depth)))]
     [2 #(gen-set-lit gen-scalar)]
     [2 #(cons 'list (gen-vec-lit gen-scalar))]
     [2 gen-sorted-map]
     [2 gen-sorted-set]
     [2 #(list 'seq (gen-vec-lit gen-scalar))]
     [2 #(list 'map 'identity (gen-vec-lit gen-scalar))]
     [1 #(list 'subvec (gen-vec-lit gen-scalar) 0 (rint 2))]
     [1 #(list 'with-meta (gen-vec-lit gen-scalar) {:m (rint 3)})]
     [1 #(list 'into 'clojure.lang.PersistentQueue/EMPTY (gen-vec-lit gen-scalar))]
     [1 #(list '->FzRec (gen-scalar) (gen-scalar))]
     [1 #(list 'first {(pick kws) (gen-scalar)})]
     [1 (fn [] nil)]
     [1 gen-str]
     [1 #(list 'range (gen-count))]
     [1 #(list 'lazy-seq (gen-vec-lit gen-scalar))]])))

(defn gen-ncoll []
  (let [elem (pick [gen-int #(pick [1 2 3 4 5 6 7 8 9 10 0 -1]) gen-num gen-double])]
    (weighted
     [[6 #(gen-vec-lit elem)]
      [2 #(cons 'list (gen-vec-lit elem))]
      [3 #(list 'range (gen-count))]
      [2 #(list 'range (- (rint 40) 20) (- (rint 40) 20) (pick [1 2 3 -1 0.5 1/2]))]
      [1 #(list 'range (/ (- (rint 40) 20) 2.0) (/ (- (rint 40) 20) 2.0) (pick [0.5 0.25 1.0 -0.5 0.1]))]
      [2 #(list 'map 'inc (gen-vec-lit gen-int))]
      [1 #(list 'take (gen-count) (list 'iterate 'inc (gen-int)))]
      [1 #(list 'take (gen-count) (list 'cycle (gen-vec-lit elem)))]
      [1 #(list 'repeat (gen-count) (elem))]
      [1 #(cons 'sorted-set (gen-vec-lit gen-int))]
      [1 #(list 'vec (list 'range (gen-count)))]
      [1 #(list 'int-array (gen-vec-lit (fn [] (pick [1 2 3 0 -1 100]))))]])))

(defn gen-nested-coll []
  (gen-vec-lit #(pick [(gen-vec-lit (fn [] (pick [1 2 3 4 5]))) (gen-ncoll) []])))

(defn gen-fn1-num []
  (pick ['inc 'dec '- 'abs 'double 'str 'identity 'num 'even? 'odd? 'pos? 'zero?
         '(fn [x] (* x x)) '(fn [x] (* 2 x)) '(constantly 0) '(partial + 1)
         '(comp inc inc) '(fnil inc 0) 'unchecked-inc '(fn [x] (quot x 2))
         '(fn [x] [x x]) '(fn [x] (if (odd? x) nil x)) 'vector 'list]))

(defn gen-fn1-any []
  (pick ['identity 'str 'pr-str 'vector 'list 'hash 'nil? 'some? 'keyword? 'string?
         'boolean 'not 'seq? 'coll? 'count 'meta '(fn [x] [x x]) '(constantly :k)
         'name 'fz-describe 'fz-kind 'empty? 'first 'seq '(fn [x] (str x "!"))]))

(defn gen-pred []
  (pick ['odd? 'even? 'pos? 'neg? 'zero? 'nil? 'some? 'string? 'keyword? 'number?
         'true? '(fn [x] (> x 2)) '(complement odd?) #{1 2 3} :a 'integer? 'float?
         'ratio? 'decimal? 'char? 'map? 'vector? 'sequential? 'coll? '(fn [x] (< x 5))]))

(defn gen-fn2 []
  (pick ['+ '- '* 'max 'min '+' '*' 'conj 'str 'vector 'list 'merge 'compare '=
         '(fn [a b] (+ a b)) '(fn [a b] (if (> a 10) (reduced a) (+ a b)))
         '(fn [a x] (if (= x 3) (reduced (* a 100)) (+ a x)))
         '(fn [a b] (reduced [a b])) '(fn [acc x] (conj acc (inc x)))]))

(defn gen-rf []
  (pick ['conj '+ 'str '* 'max '(completing +) '(completing conj persistent!)
         '(fn ([] []) ([acc] acc) ([acc x] (conj acc x)))
         '(fn ([] 0) ([acc] (* 10 acc)) ([acc x] (if (> acc 20) (reduced acc) (+ acc x))))
         '(completing (fn [a x] (if (> x 3) (reduced a) (+ a x))))]))

(defn gen-cmp []
  (pick ['compare '> '< '(comparator <) '(fn [a b] (compare b a)) '(fn [a b] (- a b))
         '#(compare (str %1) (str %2)) '(comparator >)]))

(defn gen-xform1 []
  (weighted
   [[4 #(list 'map (gen-fn1-num))]
    [3 #(list 'filter (gen-pred))]
    [2 #(list 'remove (gen-pred))]
    [4 #(list 'take (gen-count))]
    [2 #(list 'drop (gen-count))]
    [2 #(list 'take-while (gen-pred))]
    [2 #(list 'drop-while (gen-pred))]
    [3 #(list 'partition-all (inc (rint 4)))]
    [2 #(list 'partition-by (gen-fn1-num))]
    [2 (fn [] '(dedupe))]
    [2 (fn [] '(distinct))]
    [4 (fn [] 'cat)]
    [3 #(list 'mapcat (pick ['(fn [x] [x x]) '(fn [x] (range x)) 'list '(fn [x] (repeat 3 x))
                             '(fn [x] (take 2 (repeat x))) 'vector]))]
    [2 #(list 'keep (gen-fn1-num))]
    [1 #(list 'keep-indexed '(fn [i x] (when (odd? i) x)))]
    [2 (fn [] '(map-indexed vector))]
    [2 #(list 'interpose (gen-scalar))]
    [2 #(list 'take-nth (inc (rint 3)))]
    [2 #(list 'halt-when (gen-pred))]
    [1 #(list 'halt-when (gen-pred) '(fn [r x] [:halted x]))]
    [1 #(list 'replace {1 :one 2 :two})]
    [1 (fn [] '(partitionv-all 2))]]))

(defn gen-xform []
  (let [n (inc (rint 3))]
    (if (= n 1) (gen-xform1) (cons 'comp (repeatedly n gen-xform1)))))

;; ---- the catalog -----------------------------------------------------------
;; [sym ret-kind arg-kinds] — arg kinds: :num :int :count :idx :str :char :kw
;; :scalar :coll :ncoll :map :set :vec :fn1n :fn1 :pred :fn2 :cmp :any :regex

(def catalog
  '[;; numbers
    [+ :num [:num :num]] [- :num [:num :num]] [* :num [:num :num]] [/ :num [:num :num]]
    [+ :num [:num :num :num]] [- :num [:num]] [inc :num [:num]] [dec :num [:num]]
    [quot :num [:num :num]] [rem :num [:num :num]] [mod :num [:num :num]]
    [max :num [:num :num]] [min :num [:num :num :num]] [abs :num [:num]]
    [+' :num [:num :num]] [*' :num [:num :num]] [-' :num [:num :num]] [inc' :num [:num]]
    [unchecked-add :num [:int :int]] [unchecked-multiply :num [:int :int]]
    [unchecked-negate :num [:int]] [unchecked-inc :num [:int]]
    [unchecked-int :num [:num]] [unchecked-long :num [:num]] [unchecked-byte :num [:num]]
    [unchecked-short :num [:num]] [unchecked-char :any [:int]]
    [bit-and :num [:int :int]] [bit-or :num [:int :int]] [bit-xor :num [:int :int]]
    [bit-not :num [:int]] [bit-shift-left :num [:int :int]] [bit-shift-right :num [:int :int]]
    [unsigned-bit-shift-right :num [:int :int]] [bit-test :any [:int :int]]
    [bit-set :num [:int :int]] [bit-clear :num [:int :int]] [bit-flip :num [:int :int]]
    [bit-and-not :num [:int :int]]
    [int :num [:num]] [long :num [:num]] [double :num [:num]] [float :num [:num]]
    [short :num [:num]] [byte :num [:num]] [char :any [:int]] [num :num [:num]]
    [bigint :num [:num]] [biginteger :num [:num]] [bigdec :num [:num]]
    [rationalize :num [:num]] [numerator :num [:num]] [denominator :num [:num]]
    [== :any [:num :num]] [< :any [:num :num]] [<= :any [:num :num :num]]
    [compare :any [:num :num]] [zero? :any [:num]] [pos? :any [:num]] [neg? :any [:num]]
    [even? :any [:num]] [odd? :any [:num]] [integer? :any [:num]] [ratio? :any [:num]]
    [rational? :any [:num]] [decimal? :any [:num]] [float? :any [:num]] [double? :any [:num]]
    [int? :any [:num]] [nat-int? :any [:num]] [NaN? :any [:num]] [infinite? :any [:num]]
    [Math/floor :num [:num]] [Math/ceil :num [:num]] [Math/round :num [:num]]
    [Math/rint :num [:num]] [Math/abs :num [:num]] [Math/signum :num [:num]]
    [Math/sqrt :num [:num]] [Math/cbrt :num [:num]] [Math/pow :num [:num :num]]
    [Math/exp :num [:num]] [Math/log :num [:num]] [Math/log10 :num [:num]]
    [Math/atan2 :num [:num :num]] [Math/hypot :num [:num :num]] [Math/max :num [:num :num]]
    [Math/min :num [:num :num]] [Math/floorDiv :num [:int :int]] [Math/floorMod :num [:int :int]]
    [Math/ulp :num [:num]] [Math/copySign :num [:num :num]] [Math/toDegrees :num [:num]]
    [clojure.math/round :num [:num]] [clojure.math/floor-div :num [:int :int]]
    [clojure.math/floor-mod :num [:int :int]] [clojure.math/signum :num [:num]]
    [clojure.math/IEEE-remainder :num [:num :num]] [clojure.math/next-up :num [:num]]
    [clojure.math/rint :num [:num]] [clojure.math/pow :num [:num :num]]
    [Long/toString :str [:int]] [Long/toHexString :str [:int]] [Long/toBinaryString :str [:int]]
    [Integer/toHexString :str [:int]] [Long/bitCount :num [:int]] [Long/signum :num [:int]]
    [Long/numberOfLeadingZeros :num [:int]] [Long/reverse :num [:int]]
    [Double/isNaN :any [:num]] [Double/compare :num [:num :num]] [Double/toString :str [:num]]
    ;; strings and text
    [str :str [:any]] [str :str [:any :any]] [str :str [:any :any :any]] [pr-str :str [:any]]
    [print-str :str [:any]] [prn-str :str [:any :any]] [subs :str [:str :idx]]
    [subs :str [:str :idx :idx]] [count :num [:str]] [name :str [:kw]] [namespace :any [:kw]]
    [keyword :any [:str]] [keyword :any [:str :str]] [symbol :any [:str]]
    [str/upper-case :str [:str]] [str/lower-case :str [:str]] [str/capitalize :str [:str]]
    [str/trim :str [:str]] [str/triml :str [:str]] [str/trimr :str [:str]]
    [str/trim-newline :str [:str]] [str/blank? :any [:str]] [str/reverse :str [:str]]
    [str/join :str [:str :coll]] [str/join :str [:coll]] [str/split :vec [:str :regex]]
    [str/split :vec [:str :regex :int]] [str/split-lines :vec [:str]]
    [str/replace :str [:str :str :str]] [str/replace :str [:str :regex :repl]]
    [str/replace-first :str [:str :regex :repl]] [str/replace :str [:str :char :char]]
    [str/index-of :any [:str :str]] [str/index-of :any [:str :str :idx]]
    [str/last-index-of :any [:str :str]] [str/last-index-of :any [:str :char :idx]]
    [str/starts-with? :any [:str :str]] [str/ends-with? :any [:str :str]]
    [str/includes? :any [:str :str]] [str/escape :str [:str :escmap]]
    [str/re-quote-replacement :str [:str]]
    [re-find :any [:regex :str]] [re-seq :any [:regex :str]] [re-matches :any [:regex :str]]
    [parse-long :any [:str]] [parse-double :any [:str]] [parse-boolean :any [:str]]
    [.toUpperCase :str [:str]] [.trim :str [:str]] [.indexOf :num [:str :str]]
    [.substring :str [:str :idx]] [.substring :str [:str :idx :idx]] [.charAt :any [:str :idx]]
    [.replace :str [:str :str :str]] [.contains :any [:str :str]] [.compareTo :num [:str :str]]
    [.split :any [:str :str]] [.repeat :str [:str :count]] [.strip :str [:str]]
    [.lastIndexOf :num [:str :str]] [.startsWith :any [:str :str]] [.isBlank :any [:str]]
    [.compareToIgnoreCase :num [:str :str]] [.equalsIgnoreCase :any [:str :str]]
    [int :num [:char]] [Character/isLetter :any [:char]] [Character/isDigit :any [:char]]
    [Character/isWhitespace :any [:char]] [Character/toUpperCase :any [:char]]
    [Character/getNumericValue :num [:char]] [Character/isUpperCase :any [:char]]
    ;; sequences
    [map :coll [:fn1n :ncoll]] [map :coll [:fn2 :ncoll :ncoll]] [filter :coll [:pred :ncoll]]
    [remove :coll [:pred :ncoll]] [keep :coll [:fn1n :ncoll]] [mapcat :coll [:fn1c :ncoll]]
    [take :coll [:count :coll]] [drop :coll [:count :coll]] [take-last :coll [:count :coll]]
    [drop-last :coll [:count :coll]] [take-while :coll [:pred :ncoll]]
    [drop-while :coll [:pred :ncoll]] [take-nth :coll [:count :coll]]
    [partition :coll [:count :coll]] [partition :coll [:count :count :coll]]
    [partition :coll [:count :count :vec :coll]] [partition-all :coll [:count :coll]]
    [partition-all :coll [:count :count :coll]] [partition-by :coll [:fn1n :ncoll]]
    [partitionv :coll [:count :coll]] [partitionv-all :coll [:count :coll]]
    [split-at :coll [:count :coll]] [split-with :coll [:pred :ncoll]] [splitv-at :coll [:count :coll]]
    [interleave :coll [:coll :coll]] [interpose :coll [:scalar :coll]] [concat :coll [:coll :coll]]
    [flatten :coll [:nested]] [distinct :coll [:coll]] [dedupe :coll [:coll]]
    [frequencies :map [:coll]] [group-by :map [:fn1n :ncoll]] [sort :coll [:hcoll]]
    [sort :coll [:cmp :hcoll]] [sort-by :coll [:fn1n :ncoll]] [sort-by :coll [:fn1n :cmp :ncoll]]
    [reverse :coll [:coll]] [reductions :coll [:fn2 :ncoll]] [reductions :coll [:fn2 :num :ncoll]]
    [reduce :any [:fn2 :ncoll]] [reduce :any [:fn2 :any :ncoll]] [reduce-kv :any [:kvf :any :map]]
    [some :any [:pred :ncoll]] [every? :any [:pred :ncoll]] [not-any? :any [:pred :ncoll]]
    [first :any [:coll]] [second :any [:coll]] [last :any [:coll]] [butlast :coll [:coll]]
    [next :coll [:coll]] [rest :coll [:coll]] [nth :any [:coll :idx]] [nth :any [:coll :idx :scalar]]
    [nthnext :coll [:coll :count]] [nthrest :coll [:coll :count]] [ffirst :any [:nested]]
    [seq :coll [:coll]] [vec :vec [:coll]] [set :set [:coll]] [into :coll [:coll :coll]]
    [into :coll [:coll :xform :coll]] [conj :coll [:coll :any]] [conj :coll [:coll :any :any]]
    [cons :coll [:any :coll]] [list* :coll [:any :coll]] [zipmap :map [:coll :coll]]
    [count :num [:coll]] [bounded-count :num [:count :coll]] [empty :coll [:coll]]
    [not-empty :coll [:coll]] [empty? :any [:coll]] [peek :any [:coll]] [pop :coll [:coll]]
    [rseq :coll [:coll]] [interleave :coll [:coll :coll :coll]] [max-key :any [:fn1n :num :num :num]]
    [min-key :any [:fn1n :num :num]] [apply :any [:fn2 :ncoll]] [apply :any [:fnv :num :ncoll]]
    [mapv :vec [:fn1n :ncoll]] [filterv :vec [:pred :ncoll]] [map-indexed :coll [:kvf2 :coll]]
    [keep-indexed :coll [:kvf2 :coll]] [tree-seq :coll [:pred :fn1 :nested]]
    [take :coll [:count :inf]] [iteration-vec :any [:count]]
    [transduce :any [:xform :rf :ncoll]] [transduce :any [:xform :rf :any :ncoll]]
    [sequence :coll [:xform :ncoll]] [eduction-vec :coll [:xform :ncoll]]
    ;; maps and sets
    [assoc :map [:map :key :any]] [assoc :coll [:vec :idx :any]] [dissoc :map [:map :key]]
    [get :any [:coll :key]] [get :any [:coll :key :scalar]] [get-in :any [:nested :path]]
    [assoc-in :coll [:map :path :any]] [update :coll [:map :key :fn1]]
    [update-in :coll [:map :path :fn1]] [find :any [:coll :key]] [contains? :any [:coll :key]]
    [keys :coll [:map]] [vals :coll [:map]] [select-keys :map [:map :coll]]
    [merge :map [:map :map]] [merge-with :map [:fn2 :map :map]] [update-vals :map [:map :fn1]]
    [update-keys :map [:map :fn1]] [disj :set [:set :any]] [subvec :vec [:vec :idx]]
    [subvec :vec [:vec :idx :idx]] [set/union :set [:set :set]] [set/intersection :set [:set :set]]
    [set/difference :set [:set :set]] [set/rename-keys :map [:map :map]] [set/map-invert :map [:map]]
    [set/subset? :any [:set :set]] [set/select :set [:pred :set]] [set/index :map [:relset :keyvec]]
    [set/join :set [:relset :relset]] [set/project :set [:relset :keyvec]]
    [walk/keywordize-keys :any [:any]] [walk/stringify-keys :any [:any]]
    [walk/postwalk :any [:fn1 :nested]] [walk/prewalk-replace :any [:map :any]]
    [data/diff :any [:any :any]]
    [hash :num [:any]] [= :any [:any :any]] [= :any [:coll :coll]] [not= :any [:any :any]]
    [identical? :any [:scalar :scalar]] [compare :num [:hcoll :hcoll]] [distinct? :any [:any :any]]
    [meta :any [:coll]] [with-meta :coll [:coll :map]] [vary-meta :coll [:coll :assocf :key :any]]
    [sorted? :any [:coll]] [counted? :any [:coll]] [seq? :any [:coll]] [sequential? :any [:coll]]
    [associative? :any [:coll]] [reversible? :any [:coll]] [ifn? :any [:any]] [map-entry? :any [:any]]
    [record? :any [:any]] [fz-describe :any [:any]] [fz-kind :any [:any]]
    [read-string :any [:printed]] [edn/read-string :any [:printed]]])

;; small helper fns the catalog names that are not clojure.core
(def helper-forms
  {'iteration-vec (fn [n] (list 'vec (list 'iteration
                                          (list 'fn '[k] (list 'when (list '< 'k n) '{:k (inc k) :v k}))
                                          :initk 0 :kf :k :vf :v)))
   'eduction-vec (fn [xf coll] (list 'into [] (list 'eduction xf coll)))})

(def kind-ret
  ;; which catalog return kinds can fill a wanted kind
  {:num #{:num} :int #{:num} :str #{:str} :coll #{:coll :vec :map :set} :ncoll #{}
   :vec #{:vec} :map #{:map} :set #{:set} :any #{:num :str :coll :vec :map :set :any}
   :scalar #{:num :str}})

(def by-ret (group-by second catalog))

(defn gen-arg [kind depth]
  (case kind
    :num (gen kind depth) :int (if (chance 0.85) (gen-int) (gen kind depth))
    :count (gen-count) :idx (gen-idx) :str (gen :str depth) :char (pick chars)
    :kw (pick kws) :key (gen-key) :scalar (gen-scalar) :any (gen :any depth)
    :coll (gen :coll depth) :ncoll (gen-ncoll) :hcoll (gen-vec-lit (homogeneous-elem))
    :vec (gen-vec-lit gen-scalar) :map (gen :map depth) :set (gen :set depth)
    :nested (gen-nested-coll) :fn1n (gen-fn1-num) :fn1 (gen-fn1-any) :pred (gen-pred)
    :fn2 (gen-fn2) :cmp (gen-cmp) :rf (gen-rf) :xform (gen-xform) :regex (gen-regex)
    :repl (if (chance 0.3) '(fn [m] (str "<" (if (vector? m) (first m) m) ">")) (pick repl-strs))
    :escmap (pick [{\a "A"} {\" "\\\"" \\ "\\\\"} {\space "_"} {\é "e"}])
    :path (pick [[] [:a] [:a :b] [0] [:k/w 1] [1 0]]) :fn1c (pick ['(fn [x] [x x]) '(fn [x] (range x)) 'list])
    :kvf (pick ['(fn [a k v] (conj a k)) '(fn [a k v] (if (= k :b) (reduced a) (conj a [k v])))
                '(fn [a k v] (assoc a v k))])
    :kvf2 (pick ['vector '(fn [i x] (when (even? i) [i x])) '(fn [i x] (+ i (count (str x))))])
    :fnv (pick ['+ 'max 'min 'vector 'str])
    :inf (pick ['(range) '(iterate inc 0) '(cycle [1 2 3]) '(repeat :x) '(repeatedly (constantly 7))])
    :relset (list 'hash-set {:a 1 :b 2} {:a 2 :b 3} {:a 1 :b 4})
    :keyvec (pick [[:a] [:b] [:a :b] []])
    :assocf (pick ['assoc 'merge])
    :printed (list 'pr-str (gen :any depth))
    (gen-scalar)))

(defn call-form [[f _ args] depth]
  (let [argv (mapv #(gen-arg % (inc depth)) args)]
    (if-let [h (helper-forms f)]
      (apply h argv)
      (cons f argv))))

(defn gen
  "A form whose value has kind k."
  ([k] (gen k 0))
  ([k depth]
   (let [lit? (or (> depth 2) (chance (if (zero? depth) 0.0 0.45)))
         candidates (mapcat by-ret (kind-ret k #{}))]
     (if (or lit? (empty? candidates))
       (case k
         (:num :int) (gen-num)
         :str (gen-str)
         :coll (gen-coll)
         :ncoll (gen-ncoll)
         :vec (gen-vec-lit gen-scalar)
         :map (gen-map-lit gen-key gen-scalar)
         :set (gen-set-lit gen-scalar)
         (if (chance 0.5) (gen-scalar) (gen-coll)))
       (call-form (pick candidates) depth)))))

;; ---- templates -------------------------------------------------------------

(defn fmt-spec []
  (let [conv (pick ["s" "S" "d" "x" "X" "o" "e" "E" "f" "g" "G" "a" "b" "B" "c" "h" "%" "n"])
        flags (apply str (distinct (repeatedly (rint 3) #(pick ["-" "#" "+" " " "0" "," "("]))))
        width (when (chance 0.4) (str (inc (rint 12))))
        prec (when (chance 0.4) (str "." (rint 6)))
        arg (case conv
              ("d" "x" "X" "o") (pick [(gen-int) (rint 1000) (pick bigints)])
              ("e" "E" "f" "g" "G" "a") (pick [(gen-double) (pick bigdecs) (gen-double)])
              "c" (pick chars)
              ("%" "n") ::none
              (gen :any 1))]
    [(str "%" flags width prec conv) arg]))

(defn t-format []
  (let [specs (repeatedly (inc (rint 3)) fmt-spec)
        fmt (str/join (interleave (repeatedly #(pick ["" " " "|" "x="])) (map first specs)))
        args (remove #{::none} (map second specs))]
    (list* 'format fmt args)))

(defn t-cl-format []
  (let [d (pick [["~a" (gen :any 1)] ["~s" (gen :any 1)] ["~d" (gen-int)] ["~:d" (gen-int)]
                 ["~b" (rint 300)] ["~o" (rint 300)] ["~x" (rint 300)] ["~@r" (inc (rint 3999))]
                 ["~r" (rint 1000)] ["~:r" (rint 100)] ["~f" (gen-double)] ["~,2f" (gen-double)]
                 ["~8,3f" (gen-double)] ["~e" (gen-double)] ["~$" (gen-double)]
                 ["~{~a~^, ~}" (gen-vec-lit gen-scalar)] ["~:[no~;yes~]" (pick [true false nil])]
                 ["~[zero~;one~:;many~]" (rint 4)] ["~d item~:p" (rint 4)] ["~(~a~)" (gen-str)]
                 ["~:@(~a~)" (gen-str)] ["~10a|" (gen-str)] ["~10@a|" (gen-str)] ["~c" (pick chars)]
                 ["~%" ::none] ["~~" ::none] ["~w" (gen :any 1)]])]
    (if (= ::none (second d))
      (list 'pp/cl-format nil (first d))
      (list 'pp/cl-format nil (first d) (second d)))))

(defn t-transducer []
  (let [xf (gen-xform) coll (gen-ncoll)]
    (weighted
     [[4 #(list 'into [] xf coll)]
      [3 #(list 'transduce xf (gen-rf) coll)]
      [2 #(list 'transduce xf (gen-rf) (pick [0 [] "" 1]) coll)]
      [3 #(list 'sequence xf coll)]
      [2 #(list 'into [] (list 'eduction xf coll))]
      [1 #(list 'reduce (gen-fn2) 0 (list 'eduction xf coll))]
      [1 #(list 'into #{} xf coll)]
      [1 #(list 'into (gen-sorted-set) xf coll)]
      [1 #(list 'into [] xf (gen-nested-coll))]
      [1 #(list 'into [] (list 'comp 'cat xf) (gen-nested-coll))]
      [1 #(list 'take (rint 8) (list 'sequence xf (pick ['(range) '(iterate inc 0) '(cycle [1 2 3])])))]])))

(defn t-reduce []
  (weighted
   [[3 #(list 'reduce (gen-fn2) (gen :any 1) (gen-ncoll))]
    [2 #(list 'reductions (gen-fn2) (gen-ncoll))]
    [1 #(list 'reductions (gen-fn2) (gen-num) (gen-ncoll))]
    [1 #(list 'take (rint 8) (list 'reductions (gen-fn2) (pick ['(range) '(iterate inc 1)])))]
    [2 #(list 'reduce-kv (gen-arg :kvf 1) [] (gen :map 1))]
    [1 #(list 'reduce-kv (gen-arg :kvf 1) [] (gen-vec-lit gen-scalar))]
    [1 #(list 'run! 'identity (gen-ncoll))]
    [1 #(list 'some (gen-pred) (gen-ncoll))]]))

(defn t-print []
  (let [v (gen :any 0)
        bind (vec (mapcat identity
                          (filter (fn [_] (chance 0.4))
                                  [['*print-length* (rint 4)] ['*print-level* (rint 3)]
                                   ['*print-namespace-maps* (pick [true false])]
                                   ['*print-meta* true] ['*print-readably* (pick [true false nil])]])))
        op (pick ['pr-str 'print-str 'prn-str 'println-str 'str
                  (list 'fn '[x] '(with-out-str (pp/pprint x)))
                  (list 'fn '[x] '(with-out-str (pr x)))])]
    (if (seq bind)
      (list 'binding bind (list op v))
      (list op v))))

(defn t-roundtrip []
  (let [v (gen :any 0)]
    (pick [(list 'read-string (list 'pr-str v))
           (list '= v (list 'read-string (list 'pr-str v)))
           (list 'edn/read-string (list 'pr-str v))
           (list 'binding '[*print-dup* true] (list 'pr-str v))
           (list 'binding '[*print-namespace-maps* true] (list 'read-string (list 'pr-str v)))])))

(defn t-read []
  (list 'read-string
        (pick ["0x1F" "017" "2r1010" "36rZZ" "1e3" "1.e3" "-0.0" "1/2" "2/4" "-1/2" "1E3M"
               "1.5M" "08" "0N" "9223372036854775808" "1/0" "+5" "\\u00e9" "\\o101"
               "\"\\u0041\"" ":a/b" "::x" "a/b" "#{1 1}" "{:a 1 :a 2}" "#_ 1 2" "(1 . 2)"
               "#?(:clj 1 :cljs 2)" "^:m [1]" "#:a{:b 1}" "#=(+ 1 2)" "'a" "@a" "#'a"
               "`a" "#(+ % %2)" "\\space" "\\newline" "\\x" "##NaN" "##-Inf" "nil" "[1,2,,3]"
               "#inst \"2020\"" "#uuid \"00000000-0000-0000-0000-000000000000\"" "a:b" ":a:b"
               "1.0e-4" "123456789012345678901234567890" "0x7fffffffffffffff" "-0x10"
               "10r99" "1_000" "\"a\\tb\"" "#\"a\\\\d\"" "{:a}" "(" ")" "\\"])))

(defn t-regex []
  (let [re (gen-regex) s (gen-str)]
    (weighted
     [[3 #(list 're-find re s)] [3 #(list 're-seq re s)] [2 #(list 're-matches re s)]
      [2 #(list 'str/replace s re (gen-arg :repl 1))] [2 #(list 'str/split s re)]
      [1 #(list 'str/split s re (- (rint 5) 1))] [1 #(list 'str/replace-first s re (gen-arg :repl 1))]
      [1 #(list 'let ['m (list 're-matcher re s)] '[(re-find m) (re-find m) (re-groups m)])]
      [1 #(list 'vec (list '.split re s))]])))

(defn t-destructure []
  (pick
   [(list 'let [['a 'b '& 'c :as 'all] (gen :coll 1)] '[a b c all])
    (list 'let [{:keys '[a b] :or {'a (gen-scalar)} :as 'm} (gen :map 1)] '[a b m])
    (list 'let [['x ['y 'z]] (gen-nested-coll)] '[x y z])
    (list 'let [{:strs '[a] :syms '[b]} {"a" 1 (list 'quote 'b) 2}] '[a b])
    (list '(fn [& {:keys [a b] :or {b 9}}] [a b]) :a (gen-scalar))
    (list '(fn [& {:keys [a b] :or {b 9}}] [a b]) {:a (gen-scalar)})
    (list 'let [['a '& {:keys '[k]}] [1 :k (gen-scalar)]] '[a k])
    (list 'let [{'[x y] :v} {:v (gen-vec-lit gen-scalar)}] '[x y])
    (list 'let [{:keys '[a/b ::c]} {:a/b (gen-scalar)}] 'b)
    (list 'loop '[[x & xs] [1 2 3] acc 0] '(if x (recur xs (+ acc x)) acc))]))

(defn t-control []
  (let [v (gen-scalar)]
    (pick
     [(list 'case v 0 :zero 1 :one "a" :str :a :kw '(3 4) :list [1 2] :vec nil :nil 1.5 :dbl :default)
      (list 'let ['v v] '(cond-> v (number? v) str true vector))
      (list 'condp '= v 1 :one "a" :a :other)
      (list 'case v '(1 2 3) :small '(:a :b) :kws :none)
      (list 'let ['x v] '(cond (nil? x) :nil (number? x) (inc x) (string? x) (count x) :else :other))
      (list 'some-> v 'str 'count)
      (list 'let '[a (atom [])] (list 'dotimes ['i (pick [3 2.5 5/2 0 -1 1.0E0])] '(swap! a conj i)) '@a)
      (list 'for '[x (range 4) :when (odd? x) y [:a :b] :while (= y :a)] '[x y])
      (list 'for '[x [1 2 3] :let [y (* x x)] :while (< y 5)] 'y)])))

(defn t-sorted []
  (let [sm (gen-sorted-map) ss (gen-sorted-set)
        k (pick [1 2 3 5 :a :c "b"])]
    (pick [(list 'subseq sm (pick ['> '>= '< '<=]) k)
           (list 'rsubseq ss (pick ['> '>= '< '<=]) k)
           (list 'subseq ss '>= k '< 6)
           (list 'rseq sm) (list 'rseq ss) (list 'first ss) (list 'last sm)
           (list 'assoc sm k :v) (list 'dissoc sm k) (list 'conj ss k) (list 'disj ss k)
           (list 'get sm k) (list 'contains? ss k) (list 'into sm {k 1})
           (list 'keys sm) (list 'vals sm) (list 'seq ss) (list 'count sm)
           (list 'empty sm) (list 'meta (list 'with-meta ss {:m 1}))
           (list 'find sm k) (list 'nth (list 'seq ss) 0 :none)])))

(def meta-ops
  '[(fn [c] (conj c 9)) (fn [c] (into c [8])) empty seq rest next vec set sort reverse
    (fn [c] (map identity c)) (fn [c] (filter some? c)) (fn [c] (take 2 c)) pop peek
    (fn [c] (assoc c 0 :z)) (fn [c] (dissoc c :a)) (fn [c] (update-vals c str))
    (fn [c] (update-keys c str)) (fn [c] (select-keys c [:a])) (fn [c] (merge c {:z 1}))
    (fn [c] (persistent! (transient c))) (fn [c] (subvec c 0 1)) (fn [c] (sort-by identity c))
    (fn [c] (rseq c)) (fn [c] (disj c 1)) (fn [c] (assoc-in c [:a] 1)) (fn [c] (walk/postwalk identity c))
    (fn [c] (into (empty c) c)) (fn [c] (cons 0 c)) (fn [c] (with-meta c nil))])

(defn t-meta []
  (let [c (pick [(gen-vec-lit gen-scalar) (gen :map 1) (gen-set-lit gen-int) (cons 'list (gen-vec-lit gen-scalar))
                 (gen-sorted-map) (gen-sorted-set) '(->FzRec 1 2)])]
    (list 'let ['c (list 'with-meta c {:m 1})]
          (list 'meta (list (pick meta-ops) 'c)))))

(defn related-pair []
  (pick [[[1 2] '(list 1 2)] [1 1.0] [1 1N] [1 1M] [1.0M 1.00M] [0.0 -0.0] [{} '(sorted-map)]
         [#{1} '(sorted-set 1)] [[] '(list)] [nil '(list)] ["a" \a] [:a ''a] [1/2 0.5]
         ['(->FzRec 1 2) {:a 1 :b 2}] [[1 [2]] '(list 1 (list 2))] [{:a [1]} {:a '(list 1)}]
         [##NaN ##NaN] [(gen-int) (gen-int)] [(gen-double) (gen-double)]
         [(list 'int-array [1 2]) [1 2]] ['(range 3) [0 1 2]] ['(first {:a 1}) [:a 1]]]))

(defn t-equality []
  (let [[a b] (related-pair)]
    (pick [(list '= a b) (list '== a b) (list 'hash a) (list 'compare a b)
           (list 'vector (list '= a b) (list '= (list 'hash a) (list 'hash b)))
           (list 'count (list 'hash-set a b)) (list 'get {a :hit} b)
           (list 'contains? (list 'hash-set a) b) (list 'distinct [a b])
           (list '.equals a b) (list 'identical? a b) (list 'sort [a b])])))

(defn t-records []
  (let [r (list '->FzRec (gen-scalar) (gen-scalar))]
    (pick [(list 'assoc r (pick [:a :c :b]) (gen-scalar)) (list 'dissoc r :a) (list 'dissoc r :c)
           (list 'merge r {:a 9 :z 1}) (list 'into {} r) (list '= r {:a 1 :b 2})
           (list 'record? (list 'dissoc r :a)) (list 'keys (list 'assoc r :z 1))
           (list 'count r) (list 'seq r) (list 'fz-describe r) (list 'map->FzRec (gen :map 1))
           (list 'conj r [:c 3]) (list 'get r :b) (list 'contains? r :a)
           (list 'walk/postwalk 'identity r) (list 'hash r) (list 'pr-str r) (list 'str r)
           (list '.-a r) (list ':b r) (list 'reduce-kv '(fn [a k v] (conj a k)) [] r)])))

(defn t-bigdec []
  (let [a (pick bigdecs) b (pick (remove zero? bigdecs))
        op (pick ['+ '- '* '/ 'quot 'rem 'mod 'max 'min])]
    (weighted
     [[3 #(list 'str (list op a b))]
      [3 #(list 'str (list 'with-precision (inc (rint 8)) (list op a (pick [b 3 7 (gen-double)]))))]
      [2 #(list 'str (list 'with-precision (inc (rint 5)) :rounding
                           (pick ['HALF_UP 'HALF_EVEN 'HALF_DOWN 'UP 'DOWN 'CEILING 'FLOOR])
                           (list op a b)))]
      [1 #(list 'str (list op a (pick [(gen-int) 1/3 (gen-double)])))]
      [1 #(list (pick ['.scale '.precision '.stripTrailingZeros '.toPlainString '.negate '.signum]) a)]
      [1 #(list 'str (list '.setScale a (rint 4) 'java.math.RoundingMode/HALF_UP))]
      [1 #(list 'bigdec (gen-str))]])))

(defn t-numfmt []
  (let [n (gen-num)]
    (pick [(list 'str n) (list 'pr-str n) (list 'format "%s" n) (list 'Double/toString (list 'double n))
           (list 'str (list 'float n)) (list 'parse-double (list 'str n)) (list 'read-string (list 'pr-str n))
           (list '.toString n) (list 'format "%.3f" (list 'double n)) (list 'format "%e" (list 'double n))])))

(defn t-zip []
  (let [z (list 'zip/vector-zip (gen-nested-coll))
        steps (repeatedly (inc (rint 4)) #(pick ['zip/down 'zip/right 'zip/next 'zip/up 'zip/left 'zip/rightmost]))]
    (list 'let ['loc (reduce (fn [acc s] (list 'some-> acc s)) z steps)]
          (pick ['(some-> loc zip/node) '(some-> loc zip/root) '(some-> loc zip/path)
                 '(some-> loc (zip/edit (fn [x] [:e x])) zip/root) '(some-> loc zip/remove zip/root)]))))

(defn t-hash-order
  "Iteration order of hash collections past the array-map size: jolt mirrors
  the JVM's hasheq and HAMT layout, so the order is observable and comparable."
  []
  (let [n (+ 9 (rint 30))
        elems (pick [(list 'range n) (list 'map 'str (list 'range n))
                     (list 'map 'keyword (list 'map 'str (list 'repeat n "k") (list 'range n)))
                     (list 'map 'double (list 'range n)) (list 'map '(fn [i] [i (str i)]) (list 'range n))
                     (list 'concat (list 'range n) ["a" :b 1.5 nil 'x \c 2N 1/2 1.5M])])]
    (pick [(list 'seq (list 'set elems)) (list 'keys (list 'zipmap elems (list 'range)))
           (list 'vals (list 'zipmap elems (list 'range))) (list 'first (list 'set elems))
           (list 'vec (list 'distinct (list 'concat elems elems)))
           (list 'seq (list 'into '(hash-map) (list 'map 'vector elems elems)))
           (list 'keys (list 'frequencies elems)) (list 'keys (list 'group-by 'str elems))
           (list 'seq (list 'disj (list 'set elems) (list 'first elems)))
           (list 'seq (list 'dissoc (list 'zipmap elems elems) (list 'first elems)))
           (list 'hash (list 'set elems)) (list 'hash (list 'vec elems))])))

(defn t-transient []
  (let [c (pick [(gen-vec-lit gen-scalar) (gen :map 1) (gen-set-lit gen-int)])]
    (pick [(list 'persistent! (list 'conj! (list 'transient c) (gen-scalar)))
           (list 'persistent! (list 'assoc! (list 'transient (gen :map 1)) (gen-key) (gen-scalar)))
           (list 'persistent! (list 'dissoc! (list 'transient (gen :map 1)) (gen-key)))
           (list 'persistent! (list 'disj! (list 'transient (gen-set-lit gen-int)) (gen-int)))
           (list 'persistent! (list 'pop! (list 'transient (gen-vec-lit gen-scalar))))
           (list 'let ['t (list 'transient (gen-vec-lit gen-scalar))]
                 '[(count t) (get t 0) (nth t 0 :none) (contains? t 0)])
           (list 'persistent! (list 'reduce 'conj! (list 'transient []) (gen-ncoll)))
           (list 'persistent! (list 'reduce '(fn [t x] (assoc! t x (str x))) (list 'transient {}) (gen-ncoll)))])))

(defn t-arrays []
  (let [xs (gen-vec-lit (fn [] (pick [1 2 3 0 -1 100 7])))
        ctor (pick ['int-array 'long-array 'double-array 'object-array 'to-array 'short-array 'byte-array])]
    (pick [(list 'vec (list ctor xs)) (list 'alength (list ctor xs)) (list 'aget (list ctor xs) (gen-idx))
           (list 'let ['a (list ctor xs)] (list 'aset 'a 0 (gen-num)) '(vec a))
           (list 'let ['a (list ctor xs)] '(areduce a i acc 0 (+ acc (aget a i))))
           (list 'let ['a (list ctor xs)] '(vec (amap a i r (aget a i))))
           (list 'seq (list ctor xs)) (list 'count (list ctor xs)) (list 'vec (list 'aclone (list ctor xs)))
           (list 'vec (list 'into-array (gen-vec-lit gen-scalar)))
           (list 'let ['a (list ctor xs)] '(java.util.Arrays/sort a) '(vec a))
           (list 'java.util.Arrays/toString (list ctor xs)) (list 'reduce '+ (list ctor xs))
           (list 'into [] (list 'map 'inc) (list ctor xs)) (list 'sort (list ctor xs))])))

(defn t-exceptions []
  (let [thrower (pick ['(throw (ex-info "m" {:a 1})) '(/ 1 0) '(nth [] 3) '(throw (Exception. "e"))
                       '(throw (IllegalArgumentException. "iae")) '(assert false "nope")
                       '(Long/parseLong "x") '(.charAt "" 1) '(throw (RuntimeException. "r" (Exception. "c")))
                       (list 'inc (gen-scalar)) '(get-in nil [:a]) '(:a nil)])]
    (pick [(list 'try thrower '(catch clojure.lang.ExceptionInfo e [:info (ex-message e) (ex-data e)])
                 '(catch ArithmeticException e [:arith (ex-message e)])
                 '(catch IllegalArgumentException e [:iae (ex-message e)])
                 '(catch RuntimeException e [:rt (.getSimpleName (class e))])
                 '(catch Exception e [:ex (.getSimpleName (class e))])
                 '(catch Throwable t [:t (.getSimpleName (class t))]))
           (list 'let '[log (atom [])]
                 (list 'try (list 'try thrower '(finally (swap! log conj :f)))
                       '(catch Throwable t (swap! log conj :c)))
                 '@log)
           (list 'try thrower '(catch Throwable t (ex-message (or (ex-cause t) t))))
           (list 'try thrower '(catch Throwable t (ex-data t)))
           (list 'try thrower '(catch Throwable t (map? (Throwable->map t))))
           (list 'try thrower '(catch Throwable t (instance? RuntimeException t)))])))

(defn t-refs []
  (pick [(list 'let ['a (list 'atom (gen-num))] (list 'swap! 'a (pick ['inc '- 'str '(fn [x] [x])])) '@a)
         (list 'let ['a (list 'atom (gen-ncoll))] (list 'swap-vals! 'a (pick ['rest 'vec 'count])))
         (list 'let ['a (list 'atom 0)] '(reset-vals! a 5))
         (list 'let ['a (list 'atom 0 :validator 'number?)] (list 'try (list 'reset! 'a (gen-scalar)) '@a
                                                               '(catch IllegalStateException e :invalid)))
         (list 'let ['v (list 'volatile! (gen-num))] '(vswap! v inc) '@v)
         (list 'let ['d (list 'delay (gen :any 1))] '[(realized? d) (do @d (realized? d))])
         (list 'let ['p '(promise)] (list 'deliver 'p (gen-scalar)) '[(realized? p) @p (deref p 10 :t)])
         (list 'let ['a '(atom []) 'w '(atom [])]
               '(add-watch a :k (fn [k r o n] (swap! w conj [o n])))
               (list 'swap! 'a 'conj (gen-scalar)) '(reset! a [:x]) '@w)
         (list 'let ['r (list 'ref (gen-num))] '(dosync (alter r inc) (commute r inc)) '@r)]))

(defn t-dispatch []
  (let [h '(-> (make-hierarchy) (derive :c :b) (derive :b :a) (derive :d :a))]
    (pick [(list 'isa? h (pick [:c :b :d :x]) (pick [:a :b :c]))
           (list 'sort (list 'ancestors h (pick [:c :b :d])))
           (list 'sort (list 'descendants h (pick [:a :b])))
           (list 'parents h (pick [:c :b]))
           (list 'isa? [(pick [:c :x]) (pick [:b :a])] [:a :a])
           (list 'isa? (pick ['String 'Long 'clojure.lang.PersistentVector]) (pick ['Object 'Number 'java.util.List 'CharSequence]))
           (list 'fz-describe (gen :any 1)) (list 'fz-kind (gen :any 1))
           (list 'satisfies? 'FzProto (gen :any 1)) (list 'extends? 'FzProto (pick ['String 'Long 'clojure.lang.Keyword]))])))

(def templates
  [[10 #(gen :any 0)] [6 t-transducer] [4 t-reduce] [4 t-format] [3 t-cl-format] [4 t-print]
   [3 t-roundtrip] [2 t-read] [4 t-regex] [3 t-destructure] [3 t-control] [3 t-sorted]
   [4 t-meta] [4 t-equality] [3 t-records] [4 t-bigdec] [3 t-numfmt] [1 t-zip]
   [3 t-hash-order] [2 t-transient] [2 t-arrays] [2 t-exceptions] [2 t-refs] [2 t-dispatch]])

(defn gen-form [] (weighted templates))

(defn batch
  "n forms, as printed lines, from seed."
  [seed n]
  (binding [*rng* (java.util.Random. (long seed))]
    (vec (repeatedly n #(binding [*print-length* nil *print-level* nil]
                          (pr-str (gen-form)))))))
