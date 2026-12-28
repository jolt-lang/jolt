#!/usr/bin/env bb
;; Adapted from isaksky/light-cljs (MIT License; see LICENSE).
(ns generated-project.generate
  "Generates deterministic, Colorado-hunt-code profiled Clojure projects for
  benchmarking and differential testing Blood Jolt against Chez Jolt."
  (:require [babashka.fs :as fs]
            [clojure.pprint :as pprint]
            [clojure.string :as str]))

(def kit (fs/parent (fs/absolutize *file*)))
(load-file (str (fs/path kit "profiles.bb")))
(load-file (str (fs/path kit "features.bb")))
(load-file (str (fs/path kit "watch-stream.bb")))
(alias 'prof 'generated-project.profiles)
(alias 'features 'generated-project.features)
(alias 'wstream 'generated-project.watch-stream)

(def modulus 1000003)
(def common-ns "workload.common")
(def defaults {:seed 42 :lines 20000 :namespace-lines 400 :pipelines true})

(def help
  "Usage: bb bench/generated-project/generate.bb OUTPUT [OPTIONS]

  --seed N               Signed 64-bit generation seed (default 42)
  --lines N              Approximate nonblank code lines, e.g. 5k, 20k, 50k, 200k (default 20k)
  --namespace-lines N    Target nonblank lines per worker namespace (default 400, min 200)
  --preset NAME          Calibrated workload preset (see --list-codes; default calibrated)
  --code CODE            Colorado-style hunt code, e.g. M2D3B2P2U3G2R3 or partial T3C3
  --watch-steps N        Generate watch-stream.edn with N semantic mutation steps + oracle checksums
  --watch-seed N         Seed for watch-stream.edn (defaults to --seed)
  --watch-errors         Inject syntax errors + recovery into watch-stream.edn
  --no-pipelines         Omit workload.pipelines (large collection/transducer kernels)
  --list-codes           Print the full 14-axis hunt-code matrix and all named presets
  --help                 Show this help")

(defn size-number [s]
  (when-let [[_ digits suffix] (and s (re-matches #"([0-9]+)([kKmM]?)" s))]
    (when-let [n (parse-long digits)]
      (try (Math/multiplyExact n (long (case (str/lower-case suffix) "k" 1000 "m" 1000000 1)))
           (catch ArithmeticException _ nil)))))

(defn parse-options [args]
  (loop [[arg & more] args options defaults]
    (cond
      (nil? arg)
      (let [p (prof/resolve-profile options)
            options (assoc options :profile p)
            options (if (and (nil? (:watch-steps options)) (:default-watch-steps p))
                      (assoc options :watch-steps (:default-watch-steps p))
                      options)
            options (if (and (nil? (:watch-errors options)) (:default-watch-errors p))
                      (assoc options :watch-errors (:default-watch-errors p))
                      options)]
        (when-not (:output options) (throw (ex-info "An output directory is required" {})))
        (when-not (<= 1000 (:lines options) 10000000)
          (throw (ex-info "--lines must be 1000..10000000" {})))
        (when-not (<= 200 (:namespace-lines options) 20000)
          (throw (ex-info "--namespace-lines must be 200..20000" {})))
        (when (and (:watch-steps options) (not (<= 1 (:watch-steps options) 500)))
          (throw (ex-info "--watch-steps must be 1..500" {})))
        options)
      (= arg "--help") {:help true}
      (= arg "--list-codes") {:list-codes true}
      (= arg "--watch-errors") (recur more (assoc options :watch-errors true))
      (= arg "--no-pipelines") (recur more (assoc options :pipelines false))
      (#{"--preset" "--code"} arg)
      (let [v (first more)]
        (when (or (nil? v) (str/blank? v)) (throw (ex-info (str "Missing value for " arg) {})))
        (recur (rest more) (assoc options (keyword (subs arg 2)) v)))
      (#{"--seed" "--lines" "--namespace-lines" "--watch-steps" "--watch-seed"} arg)
      (let [v ((if (#{"--seed" "--watch-seed" "--watch-steps"} arg) parse-long size-number) (or (first more) ""))]
        (when-not v (throw (ex-info (str "Invalid or missing value for " arg) {})))
        (recur (rest more) (assoc options (keyword (subs arg 2)) v)))
      (str/starts-with? arg "-") (throw (ex-info (str "Unknown option: " arg) {}))
      (:output options) (throw (ex-info (str "Unexpected argument: " arg) {}))
      :else (recur more (assoc options :output arg)))))

;;; Seeded choices.

(defn rint [^java.util.Random rng n] (.nextInt rng (int n)))
(defn between [rng lo hi] (+ lo (rint rng (inc (- hi lo)))))
(defn chance [^java.util.Random rng p] (< (.nextDouble rng) p))
(defn pick [rng xs] (nth xs (rint rng (count xs))))
(defn shuffled [rng xs]
  (loop [v (vec xs) i (dec (count xs))]
    (if (<= i 0) v
        (let [j (rint rng (inc i))]
          (recur (assoc v i (v j) j (v i)) (dec i))))))
(defn sample [rng n xs] (vec (take n (shuffled rng xs))))
(defn weighted [rng pairs]
  (let [r (rint rng (reduce + (map second pairs)))]
    (loop [[[x w] & more] pairs acc 0]
      (if (< r (+ acc w)) x (recur more (+ acc w))))))

;;; Names.

(def onsets ["b" "d" "f" "g" "h" "j" "k" "l" "m" "n" "p" "r" "s" "t" "v" "z"
             "br" "dr" "kl" "st" "tr" "sk" "pl" "gr"])
(def vowels ["a" "e" "i" "o" "u" "a" "o" "ai" "ei" "ou"])
(def codas ["" "" "" "" "n" "r" "l" "s" "m" "k"])
(def reserved
  (into #{} (concat
             (map str (keys (ns-publics 'clojure.core)))
             (str/split "def if do let quote var fn loop recur throw try catch finally new set! this
nil true false js goog cljs clj module require exports process global window document console
arguments eval undefined null delete void with yield case default export import super static
enum await async function return typeof instanceof in of const class extends implements
interface package private protected public native debugger switch break continue while for
else char byte long short int float double boolean abstract final goto synchronized throws
transient volatile str set array aget aset alength specify exists this-as uuid munge demunge
object number string run main tag api api-value" #"\s+"))))

(defn raw-word [rng]
  (apply str (repeatedly (between rng 2 3) #(str (pick rng onsets) (pick rng vowels) (pick rng codas)))))
(defn pascal [w] (str/join (map str/capitalize (str/split w #"-"))))
(defn fresh! [rng used kind]
  (loop []
    (let [w (raw-word rng)
          w (if (and (= kind :var) (chance rng 0.15)) (str w "-" (raw-word rng)) w)
          s (case kind (:var :ns) w :type (pascal w) :dyn (str "*" w "*"))]
      (if (or (reserved w) (contains? @used w) (contains? @used s))
        (recur)
        (do (swap! used conj w s) s)))))

;;; Pretty printer.

(defrecord Raw [s])
(defrecord MapF [pairs])
(defrecord BVec [pairs])
(defrecord SetF [xs])
(defrecord Short [body])
(defn raw [s] (->Raw s))
(defn mapf [pairs] (->MapF (vec pairs)))
(defn bvec [pairs] (->BVec (vec pairs)))
(defn setf [xs] (->SetF (vec xs)))
(defn L [& xs] (apply list xs))
(defn at [s] (raw (str "@" s)))

(defn atom-text [x] (cond (nil? x) "nil" (string? x) (pr-str x) :else (str x)))
(declare doc)
(defn seq-doc [k open close xs]
  (let [kids (mapv doc xs)]
    {:k k :open open :close close :kids kids
     :flat (str open (str/join " " (map :flat kids)) close)}))
(defn pairs-doc [k open close pairs]
  (let [kids (mapv (fn [[a b]] [(doc a) (doc b)]) pairs)]
    {:k k :open open :close close :kids kids
     :flat (str open (str/join " " (map (fn [[a b]] (str (:flat a) " " (:flat b))) kids)) close)}))
(defn doc [f]
  (cond
    (instance? Raw f) {:k :atom :flat (:s f)}
    (instance? Short f) (let [b (doc (:body f))] {:k :short :body b :flat (str "#" (:flat b))})
    (instance? MapF f) (pairs-doc :map "{" "}" (:pairs f))
    (instance? BVec f) (pairs-doc :bvec "[" "]" (:pairs f))
    (instance? SetF f) (seq-doc :set "#{" "}" (:xs f))
    (seq? f) (seq-doc :list "(" ")" f)
    (vector? f) (seq-doc :vec "[" "]" f)
    :else {:k :atom :flat (atom-text f) :sym (when (symbol? f) (str f))}))

(def width 80)
(def pad (memoize (fn [n] (apply str (repeat n \space)))))
(defn end-col [^String s col]
  (let [i (.lastIndexOf s "\n")] (if (neg? i) (+ col (count s)) (- (count s) i 1))))
(declare lay)
(defn lay-items [docs col] (str/join (str "\n" (pad col)) (map #(lay % col) docs)))
(defn lay-pairs [pairs col]
  (str/join (str "\n" (pad col))
            (map (fn [[a b]]
                   (let [as (lay a col) c (inc (end-col as col))]
                     (if (and (> c (+ col 16)) (> (+ c (count (:flat b))) width))
                       (str as "\n" (pad (inc col)) (lay b (inc col)))
                       (str as " " (lay b c)))))
                 pairs)))
(defn lay-atoms [kids col]
  (loop [[k & more] kids out "" c col]
    (if-not k out
      (let [f (:flat k)]
        (cond (= out "") (recur more f (+ c (count f)))
              (<= (+ c 1 (count f)) width) (recur more (str out " " f) (+ c 1 (count f)))
              :else (recur more (str out "\n" (pad col) f) (+ col (count f))))))))
(def head-fixed {"let" 1 "loop" 1 "binding" 1 "for" 1 "doseq" 1 "dotimes" 1 "if-let" 1 "when-let" 1
                 "if-some" 1 "when-some" 1 "letfn" 1 "if" 1 "if-not" 1 "when" 1 "when-not" 1
                 "defrecord" 2 "deftype" 2 "defprotocol" 1 "extend-type" 2 "extend-protocol" 1
                 "ns" 1 "catch" 2 "do" 0 "try" 0 "finally" 0 "defmulti" 1 "defmacro" 2 "reify" 1})
(def pair-heads {"cond" 0 "case" 1 "condp" 2 "cond->" 1})
(def fn-heads #{"defn" "defn-" "fn" "defmethod"})
(defn header [d]
  (let [[h & args] (:kids d) n (count args) s (:sym h) atom? #(= :atom (:k %))]
    (cond
      (nil? s) nil
      (contains? pair-heads s) [:pairs (min n (pair-heads s))]
      (= s "def") [:body (min (dec n) (count (take-while atom? args)))]
      (fn-heads s) (let [a (count (take-while atom? args))]
                     [:body (min n (+ a (if (#{:vec :bvec} (:k (nth args a nil))) 1 0)))])
      (contains? head-fixed s) [:body (min n (head-fixed s))]
      :else (let [i (first (keep-indexed (fn [i a] (when (#{:vec :bvec} (:k a)) i)) (take 3 args)))]
              (when (and i (every? atom? (take i args))) [:body (inc i)])))))
(defn lay-clauses [xs c]
  (apply str (for [pair (partition-all 2 xs)]
               (if (= 2 (count pair))
                 (let [[t e] pair ts (lay t c) ec (inc (end-col ts c))]
                   (if (and (not (str/includes? ts "\n")) (<= (+ ec (count (:flat e))) width))
                     (str "\n" (pad c) ts " " (:flat e))
                     (str "\n" (pad c) ts "\n" (pad (+ c 2)) (lay e (+ c 2)))))
                 (str "\n" (pad c) (lay (first pair) c))))))
(defn lay-list [d col]
  (let [[h & args] (:kids d)
        hs (lay h (inc col))]
    (if-let [[kind n] (header d)]
      (let [[hdr body] (split-at n args)
            line (reduce (fn [s a] (str s " " (lay a (inc (end-col s col))))) (str "(" hs) hdr)
            bc (+ col 2)]
        (str line
             (if (= kind :pairs)
               (lay-clauses body bc)
               (apply str (map #(str "\n" (pad bc) (lay % bc)) body)))
             ")"))
      (let [hl (count (:flat h))]
        (if (and (= :atom (:k h)) (<= hl 18) (seq args) (<= (+ col 2 hl) 40))
          (str "(" hs " " (lay-items args (+ col 2 hl)) ")")
          (str "(" hs (apply str (map #(str "\n" (pad (inc col)) (lay % (inc col))) args)) ")"))))))
(defn lay [d col]
  (if (or (= :atom (:k d)) (<= (+ col (count (:flat d))) width))
    (:flat d)
    (case (:k d)
      :short (str "#" (lay (:body d) (inc col)))
      (:vec :set) (let [c (+ col (count (:open d))) kids (:kids d)]
                    (str (:open d) (if (every? #(= :atom (:k %)) kids) (lay-atoms kids c) (lay-items kids c)) (:close d)))
      (:map :bvec) (str (:open d) (lay-pairs (:kids d) (inc col)) (:close d))
      :list (lay-list d col))))
(defn text [form] (lay (doc form) 0))

(defn code-lines [text]
  (count (remove #(or (str/blank? %) (str/starts-with? (str/triml %) ";"))
                 (str/split-lines text))))

(defn form-walk [f x]
  (cond (instance? Short x) (->Short (form-walk f (:body x)))
        (instance? MapF x) (->MapF (mapv (fn [[a b]] [(form-walk f a) (form-walk f b)]) (:pairs x)))
        (instance? BVec x) (->BVec (mapv (fn [[a b]] [(form-walk f a) (form-walk f b)]) (:pairs x)))
        (instance? SetF x) (->SetF (mapv #(form-walk f %) (:xs x)))
        (instance? Raw x) x
        (seq? x) (apply list (map #(form-walk f %) x))
        (vector? x) (mapv #(form-walk f %) x)
        :else (f x)))
(defn form-seq [x]
  (tree-seq #(or (seq? %) (vector? %) (instance? Short %) (instance? MapF %) (instance? BVec %) (instance? SetF %))
            #(cond (instance? Short %) [(:body %)]
                   (or (instance? MapF %) (instance? BVec %)) (apply concat (:pairs %))
                   (instance? SetF %) (:xs %)
                   :else (seq %))
            x))

;;; Model & expression generation.

(defn new-world []
  {:fns {} :aliases {} :protocols {} :records {} :impls {} :types {} :methods {}
   :parents {} :dyns {[common-ns "*knob*"] 7} :macros {} :mm-tags {} :workers []})

(defn node-seq [x]
  (filter #(and (map? %) (:op %))
          (tree-seq (some-fn map? vector?) #(if (map? %) (vals %) %) x)))

(defn rnd [gc] (:rng gc))
(defn world [gc] @(:W gc))
(defn iter? [gc] (< (:loops gc) (:max-loops gc)))
(defn inner [gc] (update gc :loops inc))
(defn fn1-key [gc] (keyword (str "fn1@" (:loops gc))))
(defn with-local [gc t nm]
  (update-in gc [:scope (if (= t :fn1) (fn1-key gc) t)] (fnil conj []) nm))
(defn locals [gc t] (get-in gc [:scope t]))
(defn fresh [gc] (fresh! (rnd gc) (:names gc) :var))
(defn kd [gc d] (if (chance (rnd gc) 0.3) (rint (rnd gc) d) (dec d)))
(defn a-key [gc] (pick (rnd gc) (:keys gc)))
(defn lit [gc] {:op :lit :v (rint (rnd gc) 997)})
(defn rec-types [gc] (get-in gc [:vis :records]))
(defn fields-of [gc R] (get-in (world gc) [:records R :fields]))
(defn rec-locals [gc]
  (sort-by first (for [[t nms] (:scope gc) :when (vector? t) nm nms] [nm (second t)])))
(defn dispatch? [gc] (and (:dispatch? gc) (iter? gc)))
(defn fref-ok? [gc] (and (:dispatch? gc) (<= (+ 2 (:loops gc)) (:max-loops gc))))
(defn mac [gc kind] (get-in gc [:macs kind]))
(defn level [ctx axis] (get-in ctx [:profile :segments axis]))
(defn direct? [ctx] (= 0 (level ctx :F)))
(defn numeric? [ctx] (= 0 (level ctx :S)))

(defn fn-arities [W ref]
  (let [ref (loop [r ref] (if-let [t (get-in W [:aliases r])] (recur t) r))]
    (if (= common-ns (first ref))
      ({"norm" [{:n 1}] "add" [{:n 1} {:n 2}]} (second ref))
      (let [f (get-in W [:fns ref])]
        (if (:arity-family f)
          [{:n 1} {:n 2} {:n 3} {:n 3 :variadic true}]
          (vec (for [a (:arities f)] {:n (count (:params a)) :variadic (boolean (:rest a))})))))))
(defn refs-with-arity [gc n]
  (let [W (world gc)]
    (filterv (fn [r] (some #(and (= n (:n %)) (not (:variadic %))) (fn-arities W r))) (:calls gc))))

(defn receivers [W P recs]
  (let [impl? #(contains? (:impls W) [P %]) dflt (impl? :default)]
    (concat (for [R recs :when (or dflt (impl? R))] [:rec R])
            (when (or dflt (impl? :number)) [:int])
            (when (or dflt (impl? :string)) [:str])
            (when dflt [:vec]))))
(defn proto-options* [gc]
  (let [W (world gc)]
    (vec (for [P (get-in gc [:vis :protos])
               rt (receivers W P (rec-types gc))
               :when (not (and (numeric? gc) (= rt :str)))
               {:keys [name arities]} (get-in W [:protocols P :methods])
               a arities]
           [P name a rt]))))
(defn sat-options* [gc]
  (vec (for [P (get-in gc [:vis :protos]) R (rec-types gc)] [P R])))
(defn proto-options [gc] @(:proto-options gc))
(defn sat-options [gc] @(:sat-options gc))
(defn invocable [gc] (filterv #(get-in (world gc) [:records % :invoke]) (rec-types gc)))
(defn tagged-multis [gc] (filterv #(seq (get-in (world gc) [:mm-tags %])) (get-in gc [:vis :multis])))

(declare gx gtest gf1 gf2)

(def tables
  {:int [[:add 6 :any] [:sub 2 :any] [:mul 3 :any] [:count 3 :any] [:sum 3 :any] [:nth 2 :any]
         [:last 1 :any] [:get 3 :any] [:field 2 :rec] [:call 7 :call] [:invoke 2 :iter]
         [:invoke2 2 :iter] [:let 6 :any] [:if 4 :any] [:cond 2 :any] [:case 2 :any]
         [:case-lit 2 :any] [:condp 1 :any] [:cond-> 2 :any] [:some-> 1 :any] [:if-some 1 :any]
         [:when-let 1 :iter] [:loop 2 :iter] [:letfn 1 :iter] [:reduce 4 :iter]
         [:reduce-early 1 :iter] [:reduce-kv 1 :iter] [:transduce 2 :iter] [:for 2 :iter]
         [:watch 1 :iter] [:delay 1 :any] [:binding 2 :dyn] [:try 2 :any] [:proto 6 :proto]
         [:satisfies 1 :sat] [:multi 5 :multi] [:isa 1 :isa] [:acc 2 :acc] [:rinvoke 2 :rinv]
         [:index-of 1 :any] [:compare 2 :any] [:blend 2 :mac] [:twice 1 :mac] [:chain 1 :mac]
         [:argc 1 :mac] [:or-local 1 :mac] [:sum-all 1 :mac] [:doubled 1 :mac] [:meta 1 :any]
         [:set 2 :any] [:setop 1 :any] [:dvec 2 :any] [:dmap 2 :any]]
   :vec [[:vlit 3 :any] [:vrange 2 :any] [:vmap 3 :iter] [:vfor 2 :iter] [:vfilter 3 :iter]
         [:vconj 2 :any] [:vassoc 1 :any] [:vtake 2 :any] [:vdrop 1 :any] [:vsort 2 :any]
         [:vmapcat 1 :iter] [:vkeep 1 :iter] [:vreductions 1 :iter] [:viterate 1 :iter]
         [:vunfold 1 :iter] [:vdistinct 1 :any] [:vinterleave 1 :any] [:vpartition 1 :any]
         [:vindexed 1 :any] [:vtransient 1 :any] [:vvals 1 :any] [:vjuxt 1 :iter]]
   :map [[:mlit 3 :any] [:mzip 2 :any] [:massoc 2 :any] [:mdissoc 1 :any] [:mupdate 2 :any]
         [:mmerge 2 :any] [:mselect 1 :any] [:mfreq 1 :any] [:mgroup 1 :any] [:minto 1 :any]
         [:mupdate-in 1 :any] [:mtransient 1 :any] [:mrec 1 :rec]]
   :str [[:slit 2 :any] [:sstr 3 :any] [:sjoin 2 :any] [:sfn 3 :any] [:sreplace 1 :any]
         [:ssubs 2 :any] [:sname 1 :any]]
   :kw [[:klit 3 :any] [:kpick 2 :any] [:kmake 1 :any]]
   :rec [[:rnew 4 :any] [:rassoc 2 :any] [:rupdate 1 :any]]})

(defn ok? [gc req]
  (case req
    :any true
    :iter (iter? gc)
    :call (and (iter? gc) (seq (:calls gc)) (pos? @(:call-budget gc)))
    :rec (seq (rec-types gc))
    :dyn (seq (get-in gc [:vis :dyns]))
    :proto (and (dispatch? gc) (seq (proto-options gc)))
    :sat (seq (sat-options gc))
    :multi (and (dispatch? gc) (seq (tagged-multis gc)))
    :isa (seq (tagged-multis gc))
    :acc (and (dispatch? gc) (seq (get-in gc [:vis :types])))
    :rinv (and (dispatch? gc) (seq (invocable gc)))
    :mac (some? (:macs gc))
    :mac-extra (boolean (get-in gc [:macs :cond-plus]))
    :mac-heavy (boolean (get-in gc [:macs :macro-tree]))
    :const-tbl (boolean (seq (:const-tables gc)))
    :reify (and (dispatch? gc) (seq (get-in gc [:vis :protos])))
    :state (boolean (:state-reg gc))))

(def ^:private compute-ops
  #{:add :sub :mul :loop :letfn :reduce :reduce-early :transduce :vtransient :mtransient :acc :vrange})
(def ^:private biz-ops
  #{:get :dmap :cond :cond-> :some-> :if-some :case-lit :massoc :mdissoc :mupdate :mmerge :mselect :mupdate-in :minto})
(def ^:private lit-ops
  #{:mlit :vlit :set :setop :klit :mzip})
(def ^:private closure-ops
  #{:invoke :invoke2 :vmap :vfilter :vkeep :vmapcat :vjuxt :vreductions})
(def ^:private macro-ops
  #{:blend :twice :chain :argc :or-local :sum-all :doubled})
(def ^:private proto-ops
  #{:proto :satisfies :field :acc :rinvoke :mrec :rnew :rassoc :rupdate})
(def ^:private multi-ops
  #{:multi :isa})
(def ^:private state-ops
  #{:watch :delay :binding})

(def ^:private lazy-ops
  #{:for :vfor :vmapcat :vkeep :vreductions :viterate :vunfold :vdistinct
    :vinterleave :vpartition :vindexed :vtake :vdrop :when-let :mfreq})
(def ^:private indirect-ops
  #{:invoke :invoke2 :letfn :sum :reduce :reduce-kv :reduce-early :transduce :for
    :some-> :when-let :watch :delay :rinvoke :set :acc :meta :vmap :vfilter
    :vfor :vindexed :vtake :vdrop :vmapcat :vkeep :vreductions :viterate :vunfold :vpartition :vsort :vvals
    :vjuxt :vtransient :mupdate :mupdate-in :mmerge :mfreq :mgroup :minto
    :rupdate :hiccup :map-pipe :state-bump :reify-call :try})

(defn- excluded-ops [{:keys [T C S F E]}]
  ;; Restrict *all* generated trees, including helpers, protocol methods and
  ;; dead code. An absent segment must not change the seeded choice table.
  (cond-> #{}
    (#{0 1 2} T) (into [:transduce :minto])
    (#{0 1} T) (into lazy-ops)
    (= T 0) (into [:vsort :vvals])
    (= C 0) (into [:watch :delay :state-bump :try])
    (= S 0) (into [:index-of :kmake :try])
    (= S 1) (conj :kmake)
    (= F 0) (into indirect-ops)
    (= F 1) (into [:vjuxt :letfn])
    (#{0 1} E) (into [:try :binding])))

(defn profile-tables
  "Precomputes weighted op tables for a calibrated profile."
  [profile]
  (let [{:keys [macro data behavior proto multi reload extensions]} profile
        {:keys [T E F]} extensions
        exclude (excluded-ops extensions)
        adjust (fn [[op w req]]
                 (let [w (cond-> (double w)
                           (compute-ops op) (* (:compute-mult behavior))
                           (biz-ops op) (* (:biz-mult behavior))
                           (lit-ops op) (* (:lit-mult data))
                           (closure-ops op) (* (:closure-mult behavior))
                           (macro-ops op) (* (:op-weight macro))
                           (proto-ops op) (* (:proto-call-mult proto))
                           (multi-ops op) (* (:op-mult multi))
                           (state-ops op) (* (:state-mult reload))
                           (and (= T 2) (lazy-ops op)) (* 4)
                           (and (= T 3) (= op :transduce)) (* 6)
                           (and F (closure-ops op)) (* (case F 1 0.25 2 2 3 3 1))
                           (and (= E 3) (#{:try :binding} op)) (* 3))
                       wi (long (Math/round w))
                       wi (if (= op :transduce) (max 2 wi) wi)]
                   (when (pos? wi) [op wi req])))
        base (into {} (for [[k rows] tables] [k (vec (keep adjust rows))]))
        extra-int (vec
                   (keep (fn [[op w req]] (when (pos? w) [op w req]))
                         [[:bitops (:bitops-w behavior) :any]
                          [:map-pipe (:map-pipe-w behavior) :any]
                          [:assoc-in-trie (:assoc-in-trie-w behavior) :any]
                          [:hiccup (:hiccup-w data) :any]
                          [:const-lookup (if (pos? (:const-table-size data)) (+ 3 (* 3 (:level data))) 0) :const-tbl]
                          [:dyn-hashmap (:dyn-hashmap-w data) :any]
                          [:reify-call (:reify-w proto) :reify]
                          [:cond-plus (if (:extra-macros? macro) (* 2 (:op-weight macro)) 0) :mac-extra]
                          [:unroll-chain (if (:extra-macros? macro) (* 2 (:op-weight macro)) 0) :mac-extra]
                          [:macro-tree (if (:heavy-macros? macro) (* 2 (:op-weight macro)) 0) :mac-heavy]
                          [:state-bump (if (:stateful? reload) (* 3 (:level reload)) 0) :state]]))]
    (update-vals (update base :int into extra-int)
                 #(filterv (fn [[op]] (not (exclude op))) %))))

(def ^:private hiccup-tags ["div" "section" "span" "ul" "li" "article" "header" "p" "button" "map" "tuple" "schema"])

(defn gen-hiccup-tree [gc depth]
  (let [rng (rnd gc) k #(kd gc (min 2 depth))]
    (if (<= depth 1)
      (case (rint rng (if (numeric? gc) 2 4))
        0 {:h :expr :e (gx gc :int (k))}
        1 {:h :kw :k (a-key gc)}
        2 {:h :str :s (raw-word rng)}
        3 {:h :bool :v (chance rng 0.5)})
      (let [tag (pick rng hiccup-tags)
            prop-ks (sample rng (between rng 1 4) (:keys gc))
            props {:h :map
                   :entries (mapv (fn [pk]
                                    [pk (case (rint rng 3)
                                          0 {:h :expr :e (gx gc :int (k))}
                                          1 (if (numeric? gc) {:h :kw :k (a-key gc)} {:h :str :s (raw-word rng)})
                                          2 {:h :kw :k (a-key gc)})])
                                  prop-ks)}
            n-kids (between rng 1 3)
            kids (mapv (fn [_] (gen-hiccup-tree gc (dec depth))) (range n-kids))]
        {:h :vec :items (into [{:h :kw :k tag} props] kids)}))))

(defn leaf-fn1 [gc]
  (let [rng (rnd gc) ls (locals gc (fn1-key gc)) refs (when (fref-ok? gc) (refs-with-arity gc 1))]
    (case (weighted rng (cond-> [[:lambda 4] [:norm 1]] (seq ls) (conj [:local 3]) (seq refs) (conj [:fref 3])))
      :lambda (let [p (fresh gc)] {:op :lambda :p p :body (gx (with-local (inner gc) :int p) :int 0)})
      :norm {:op :fref :fn [common-ns "norm"]}
      :local {:op :local :name (pick rng ls)}
      :fref {:op :fref :fn (pick rng refs)})))

(defn gf1 [gc d]
  (let [rng (rnd gc) ls (locals gc (fn1-key gc))
        refs1 (when (fref-ok? gc) (refs-with-arity gc 1))
        refs2 (when (fref-ok? gc) (refs-with-arity gc 2))
        kind (weighted rng (cond-> [[:lambda 6] [:norm 1]]
                             (seq ls) (conj [:local 2])
                             (seq refs1) (conj [:fref 3])
                             (and (seq refs2) (not= 1 (level gc :F))) (conj [:partial 2])
                             (and (pos? d) (not= 1 (level gc :F))) (into [[:comp 1] [:juxtsum 1]])))]
    (case kind
      :lambda (let [p (fresh gc) self (when (chance rng 0.25) (fresh gc))]
                {:op :lambda :p p :self self :body (gx (with-local (inner gc) :int p) :int d)})
      :norm {:op :fref :fn [common-ns "norm"]}
      :local {:op :local :name (pick rng ls)}
      :fref {:op :fref :fn (pick rng refs1)}
      :partial {:op :partial :fn (pick rng refs2) :a (gx gc :int (max 0 (dec d)))}
      :comp {:op :comp :f (gf1 gc (dec d)) :g (gf1 gc (dec d))}
      :juxtsum {:op :juxtsum :fs [(gf1 gc (dec d)) (gf1 gc (dec d))]})))

(defn gf2 [gc d]
  (let [rng (rnd gc) refs (when (fref-ok? gc) (refs-with-arity gc 2))]
    (case (weighted rng (cond-> [[:lambda2 4] [:add 2]] (seq refs) (conj [:fref 2])))
      :lambda2 (let [a (fresh gc) b (fresh gc)]
                 {:op :lambda2 :ps [a b] :body (gx (-> (inner gc) (with-local :int a) (with-local :int b)) :int d)})
      :add {:op :fref :fn [common-ns "add"]}
      :fref {:op :fref :fn (pick rng refs)})))

(defn leaf [gc t]
  (let [rng (rnd gc) ls (locals gc t)]
    (cond
      (= t :fn1) (leaf-fn1 gc)
      (= t :fn2) (gf2 gc 0)
      (and (seq ls) (chance rng 0.6)) {:op :local :name (pick rng ls)}
      :else
      (case (if (vector? t) :rec t)
        :int (let [r (rint rng 9) dyns (get-in gc [:vis :dyns]) vs (locals gc :vec)
                   ss (locals gc :str) recs (rec-locals gc)]
               (cond (and (= r 0) (seq dyns)) {:op :dyn :var (pick rng dyns)}
                     (and (= r 1) (seq vs)) {:op :count :x {:op :local :name (pick rng vs)}}
                     (and (= r 2) (seq recs)) (let [[nm R] (pick rng recs)]
                                                {:op :field :x {:op :local :name nm} :f (pick rng (fields-of gc R))})
                     (and (= r 3) (seq ss)) {:op :count :x {:op :local :name (pick rng ss)}}
                     :else (lit gc)))
        :vec (if (chance rng 0.6)
               {:op :vlit :xs (vec (repeatedly (between rng 2 4) #(leaf gc :int)))}
               {:op :vrange :n (between rng 3 10)})
        :map {:op :mlit :entries (mapv (fn [k] [k (leaf gc :int)]) (sample rng (between rng 1 4) (:keys gc)))}
        :str {:op :slit :s (raw-word rng)}
        :kw {:op :klit :k (a-key gc)}
        :rec (let [R (second t)] {:op :rnew :r R :args (mapv (fn [_] (leaf gc :int)) (fields-of gc R))})))))

(defn binding-type [gc]
  (let [rng (rnd gc) recs (rec-types gc)]
    (weighted rng (cond-> [[:int 5] [:vec 3] [:map 2]]
                    (not (numeric? gc)) (conj [:str 2])
                    true (conj [:kw 1])
                    (seq recs) (conj [[:rec (pick rng recs)] 2])
                    (and (iter? gc) (not (direct? gc))) (conj [:fn1 2])))))

(defn gtest [gc d]
  (let [rng (rnd gc) e (max 0 (dec d)) I #(gx gc :int e) S #(gx gc :str e)]
    (case (rint rng (cond (not (pos? d)) 6 (numeric? gc) 8 :else 15))
      0 {:t :odd :x (I)} 1 {:t :even :x (I)} 2 {:t :lt :a (I) :b (I)} 3 {:t :eq :a (I) :b (lit gc)}
      4 {:t :zmod :x (I) :k (between rng 2 7)} 5 {:t :pos :x (I)}
      6 {:t :empty :v (gx gc :vec e)} 7 {:t :has :m (gx gc :map e) :k (a-key gc)}
      8 {:t :starts :s (S) :p (pick rng onsets)} 9 {:t :includes :s (S) :p (pick rng vowels)}
      10 {:t :not :x (gtest gc e)} 11 {:t :and :a (gtest gc e) :b (gtest gc e)}
      12 {:t :or :a (gtest gc e) :b (gtest gc e)} 13 {:t :str= :a (S) :b (S)}
      14 {:t :seq :v (gx gc :vec e)})))

(defn xf-step [gc in d]
  (let [rng (rnd gc)]
    (case (rint rng 5)
      0 [:map (gf1 gc (kd gc d))]
      1 (let [p (fresh gc)] [:filter p (gtest (with-local in :int p) (kd gc d))])
      2 (let [p (fresh gc)] [:remove p (gtest (with-local in :int p) (kd gc d))])
      3 [:take (between rng 1 8)]
      4 [:drop (between rng 1 3)])))

(defn gen-op [gc t op d]
  (let [rng (rnd gc) k #(kd gc d)
        I #(gx gc :int (k)) V #(gx gc :vec (k)) M #(gx gc :map (k)) S #(gx gc :str (k))
        K #(gx gc :kw (k)) T #(gtest gc (k)) F1 #(gf1 gc (k)) F2 #(gf2 gc (k))
        in (inner gc) n997 #(rint rng 997)
        names #(vec (repeatedly % (fn [] (fresh gc))))
        ints #(vec (repeatedly % I))
        keys-of #(sample rng % (:keys gc))
        R (when (vector? t) (second t))]
    (case op
      :add {:op :add :xs (ints (between rng 2 4))}
      :sub {:op :sub :a (I) :b (I)}
      :mul {:op :mul :a (I) :b (I)}
      :count {:op :count :x (gx gc (weighted rng (cond-> [[:vec 3] [:map 2]]
                                                   (not (numeric? gc)) (conj [:str 2])
                                                   (seq (rec-types gc)) (conj [[:rec (pick rng (rec-types gc))] 1])))
                                 (k))}
      :sum {:op :sum :v (V)}
      :nth {:op :nth :v (V) :i (I) :d (n997)}
      :last {:op :last :v (V) :d (n997)}
      :get {:op :get :m (M) :k (a-key gc) :d (n997)}
      :field (let [R (pick rng (rec-types gc))] {:op :field :x (gx gc [:rec R] (k)) :f (pick rng (fields-of gc R))})
      :call (let [f (pick rng (:calls gc)) ar (pick rng (fn-arities (world gc) f))]
              (swap! (:call-budget gc) dec)
              {:op :call :fn f :args (ints (+ (:n ar) (if (:variadic ar) (rint rng 3) 0)))})
      :invoke {:op :invoke :f (F1) :x (I)}
      :invoke2 {:op :invoke2 :f (F2) :a (I) :b (I)}
      :let (loop [g gc binds [] n (between rng 1 3)]
             (if (zero? n)
               {:op :let :binds binds :body (gx g :int (k))}
               (let [bt (binding-type g) nm (fresh g) e (gx g bt (k))]
                 (recur (with-local g bt nm) (conj binds [nm e]) (dec n)))))
      :if {:op :if :test (T) :then (I) :else (I)}
      :cond {:op :cond :clauses (vec (repeatedly (between rng 2 3) #(vector (T) (I)))) :else (I)}
      :case (let [n (between rng 2 4)] {:op :case :x (I) :k (+ n (rint rng 2)) :branches (ints n) :else (I)})
      :case-lit (let [kind (if (numeric? gc) :kw (pick rng [:kw :str])) n (between rng 2 4)
                      lits (if (= kind :kw) (keys-of n) (vec (distinct (repeatedly n #(raw-word rng)))))]
                  {:op :case-lit :kind kind :lits lits :i (I)
                   :branches (ints (if (chance rng 0.5) (count lits) (dec (count lits)))) :else (I)})
      :condp (let [n (between rng 2 3)]
               {:op :condp :pred (pick rng [:lt :gt]) :x (I)
                :ts (vec (sort (take n (distinct (repeatedly #(rint rng modulus))))))
                :es (ints n) :else (I)})
      :cond-> (let [n (between rng 1 3) mul-at (rint rng (* 2 n))]
                {:op :cond-> :x (I)
                 :steps (vec (for [i (range n)]
                               (let [f (if (= i mul-at) :mul (pick rng [:add :sub]))]
                                 {:test (T) :f f :k (if (= f :mul) (between rng 2 31) (n997))})))})
      :some-> {:op :some-> :m (M) :k (a-key gc) :n (n997) :d (n997)}
      :if-some (let [nm (fresh gc)]
                 {:op :if-some :m (M) :k (a-key gc) :name nm :body (gx (with-local gc :int nm) :int (k)) :else (I)})
      :when-let (let [[p nm] (names 2)]
                  {:op :when-let :v (V) :p p :test (gtest (with-local in :int p) (k)) :name nm
                   :body (gx (with-local gc :int nm) :int (k)) :d (n997) :style (rint rng 2)})
      :loop (let [[acc i lim] (names 3)]
              {:op :loop :lim lim :n (I) :init (I) :acc acc :i i
               :body (gx (-> in (with-local :int acc) (with-local :int i)) :int (k))})
      :letfn (let [[f g np vp] (names 4) bg (with-local in :int vp)]
               {:op :letfn :f f :g g :np np :vp vp :n (I) :init (I) :b1 (gx bg :int (k)) :b2 (gx bg :int (k))})
      :reduce (let [[acc x tmp] (names 3)]
                {:op :reduce :v (V) :init (I) :acc acc :x x :tmp tmp
                 :style (if (= 0 (level gc :C)) (pick rng [0 3]) (rint rng 4))
                 :body (gx (-> in (with-local :int acc) (with-local :int x)) :int (k))})
      :reduce-early (let [[acc x] (names 2)]
                      {:op :reduce-early :v (V) :init (I) :limit (between rng 100 900000) :acc acc :x x
                       :body (gx (-> in (with-local :int acc) (with-local :int x)) :int (k))})
      :reduce-kv (let [[acc kk val] (names 3)]
                   {:op :reduce-kv :m (M) :init (I) :acc acc :k kk :val val
                    :body (gx (-> in (with-local :int acc) (with-local :int val) (with-local :kw kk)) :int (k))})
      :transduce {:op :transduce :v (V) :init (I) :steps (vec (repeatedly (between rng 1 3) #(xf-step gc in d)))}
      :for (let [[x j y] (names 3) two? (chance rng 0.5)
                 g1 (cond-> (with-local in :int x) two? (with-local :int j))
                 g2 (with-local g1 :int y)]
             {:op :for :x x :v (V) :j (when two? j) :n (between rng 1 3) :y y
              :ye (gx g1 :int (k)) :test (gtest g2 (k)) :body (gx g2 :int (k))})
      :watch (let [[evs st acc x] (names 4)]
               {:op :watch :evs evs :st st :wk (a-key gc) :acc acc :x x :v (V) :init (I)
                :body (gx (-> in (with-local :int acc) (with-local :int x)) :int (k))})
      :delay (let [[cnt dl] (names 2)] {:op :delay :cnt cnt :dl dl :e (I) :k (between rng 1 31)})
      :binding {:op :binding :var (pick rng (get-in gc [:vis :dyns])) :val (I) :body (I)}
      :try (let [[hits res e nm] (names 4)]
             {:op :try :hits hits :res res :e e :name nm :ek (a-key gc) :msg (raw-word rng)
              :msglen (chance rng 0.5) :test (T) :v (I) :then (I)
              :cbody (gx (with-local gc :int nm) :int (k))})
      :proto (let [[P m ar rt] (pick rng (proto-options gc))]
               {:op :proto :p P :m m :recv (gx gc rt (k)) :args (ints ar)})
      :satisfies (let [[P R] (pick rng (sat-options gc))]
                   {:op :satisfies :p P :recv (gx gc [:rec R] (k)) :then (I) :else (I)})
      :multi (let [mm (pick rng (tagged-multis gc)) all (get-in (world gc) [:mm-tags mm])
                   tags (cond-> (sample rng (min (count all) (between rng 2 4)) all)
                          (chance rng 0.3) (conj (a-key gc)))]
               {:op :multi :mm mm :tags tags :i (I) :a (I) :b (I)})
      :isa (let [mm (pick rng (tagged-multis gc)) all (get-in (world gc) [:mm-tags mm])]
             {:op :isa :tags (sample rng (min (count all) (between rng 2 3)) all) :i (I)
              :parent (pick rng all) :then (I) :else (I)})
      :acc (let [[acc tv x] (names 3)]
             {:op :acc :t (pick rng (get-in gc [:vis :types])) :acc acc :tv tv :x x :style (rint rng 3)
              :a (I) :b (I) :v (V) :proj (pick rng [:count :total :step :missing]) :mk (a-key gc) :d (n997)})
      :rinvoke (let [R (pick rng (invocable gc))] {:op :rinvoke :r (gx gc [:rec R] (k)) :x (I)})
      :index-of {:op :index-of :s (S) :sub (pick rng (concat vowels ["k" "r" "n" "la" "or"])) :d (n997)}
      :compare (let [kind (pick rng (if (numeric? gc) [:kw :int] [:str :kw :int]))]
                 {:op :compare :a (gx gc kind (k)) :b (gx gc kind (k))})
      :blend {:op :blend :mac (mac gc :blend) :a (I) :b (I) :k (between rng 2 97)}
      :twice {:op :twice :mac (mac gc :twice) :e (I)}
      :chain {:op :chain :mac (mac gc :chain) :x (I) :steps (ints (between rng 1 3))}
      :argc {:op :argc :mac (mac gc :argc)
             :syms (vec (repeatedly (between rng 0 4)
                                    #(if-let [ls (seq (locals gc :int))] (pick rng ls) (fresh gc))))}
      :or-local (let [ls (locals gc :int) local? (boolean (and (seq ls) (chance rng 0.6)))]
                  {:op :or-local :mac (mac gc :or-local) :sym (if local? (pick rng ls) (fresh gc))
                   :local local? :fallback (n997)})
      :sum-all {:op :sum-all :mac (mac gc :sum-all) :xs (ints (between rng 1 4))}
      :doubled (let [nm (fresh gc)]
                 {:op :doubled :mac (mac gc :doubled) :name nm :init (I) :body (gx (with-local gc :int nm) :int (k))})
      :meta {:op :meta :tmp (fresh gc) :v (V) :mk (a-key gc) :tag (n997)}
      :set {:op :set :style (rint rng 2) :v (V) :a (I) :b (I)}
      :setop {:op :setop :kind (pick rng [:union :intersection :difference]) :v (V) :w (V)}
      :dvec (let [[p q more] (names 3)]
              {:op :dvec :v (V) :p p :q q :more more :d1 (n997) :d2 (n997)
               :body (gx (-> gc (with-local :int p) (with-local :int q)) :int (k))})
      :dmap (let [keys? (chance rng 0.5) ks (keys-of (between rng 1 3))
                  nms (if keys? ks (names (count ks))) as (when (chance rng 0.4) (fresh gc))]
              {:op :dmap :m (M) :style (if keys? :keys :explicit)
               :pairs (mapv (fn [nm kk] [nm kk (n997)]) nms ks) :as as
               :body (gx (reduce #(with-local %1 :int %2) gc nms) :int (k))})
      ;; vectors
      :vlit {:op :vlit :xs (ints (between rng 2 5))}
      :vrange {:op :vrange :n (between rng 3 10)}
      :vmap {:op :vmap :v (V) :f (F1)}
      :vfor (let [x (fresh gc)] {:op :vfor :x x :v (V) :body (gx (with-local in :int x) :int (k))})
      :vfilter (let [p (fresh gc)] {:op :vfilter :v (V) :p p :test (gtest (with-local in :int p) (k))})
      :vconj {:op :vconj :v (V) :xs (ints (between rng 1 3))}
      :vassoc {:op :vassoc :tmp (fresh gc) :v (V) :i (I) :x (I)}
      :vtake {:op :vtake :v (V) :n (between rng 1 8)}
      :vdrop {:op :vdrop :v (V) :n (between rng 1 3)}
      :vsort (let [kind (pick rng (if (iter? gc) [:asc :desc :by :by-desc] [:asc :desc]))]
               (cond-> {:op :vsort :kind kind :v (V)} (#{:by :by-desc} kind) (assoc :f (F1))))
      :vmapcat (let [p (fresh gc) g (with-local in :int p)]
                 {:op :vmapcat :v (V) :p p :a (gx g :int (k)) :b (gx g :int (k))})
      :vkeep (let [p (fresh gc) g (with-local in :int p)]
               {:op :vkeep :v (V) :p p :test (gtest g (k)) :body (gx g :int (k))})
      :vreductions {:op :vreductions :v (V) :init (I) :f (F2)}
      :viterate {:op :viterate :f (F1) :x (I) :n (between rng 2 8)}
      :vunfold {:op :vunfold :f (F1) :x (I) :n (between rng 2 8)}
      :vdistinct {:op :vdistinct :v (V)}
      :vinterleave {:op :vinterleave :v (V) :w (V)}
      :vpartition {:op :vpartition :part (fresh gc) :v (V) :n (between rng 2 4)}
      :vindexed (let [[i x] (names 2)] {:op :vindexed :i i :x x :v (V) :k (between rng 1 97)})
      :vtransient {:op :vtransient :v (V) :xs (ints (between rng 1 2))}
      :vvals {:op :vvals :m (M)}
      :vjuxt {:op :vjuxt :fs (vec (repeatedly (between rng 2 3) F1)) :x (I)}
      ;; maps
      :mlit (let [lp (if-let [p (:profile gc)] (get-in p [:data :large-map-p]) 0.15)
                  cnt (if (chance rng lp) (between rng 9 12) (between rng 1 5))]
              {:op :mlit :entries (mapv (fn [kk] [kk (I)]) (keys-of cnt))})
      :mzip {:op :mzip :ks (keys-of (between rng 2 12)) :v (V)}
      :massoc {:op :massoc :m (M) :k (a-key gc) :x (I)}
      :mdissoc {:op :mdissoc :m (M) :k (a-key gc)}
      :mupdate {:op :mupdate :m (M) :k (a-key gc) :x (I)}
      :mmerge {:op :mmerge :with (chance rng 0.6) :a (M) :b (M)}
      :mselect {:op :mselect :m (M) :ks (keys-of (between rng 1 4))}
      :mfreq {:op :mfreq :p (fresh gc) :v (V) :ks (keys-of (between rng 2 4))}
      :mgroup (let [[p acc kk xs] (names 4)] {:op :mgroup :p p :acc acc :kk kk :xs xs :v (V) :ks (keys-of (between rng 2 4))})
      :minto {:op :minto :p (fresh gc) :v (V) :ks (keys-of (between rng 2 4))}
      :mupdate-in {:op :mupdate-in :m (M) :k1 (a-key gc) :k2 (a-key gc) :x (I)}
      :mtransient {:op :mtransient :m (M) :k (a-key gc) :x (I)}
      :mrec (let [R (pick rng (rec-types gc))] {:op :mrec :r (gx gc [:rec R] (k))})
      ;; strings and keywords
      :slit {:op :slit :s (raw-word rng)}
      :sstr {:op :sstr :parts (vec (repeatedly (between rng 2 3) #(gx gc (pick rng [:str :str :int :kw]) (min 1 (k)))))}
      :sjoin {:op :sjoin :sep (pick rng ["-" "." ":" "_" " " ", "])
              :parts (vec (repeatedly (between rng 2 3) #(gx gc :str (min 1 (k)))))}
      :sfn {:op :sfn :f (pick rng [:upper :lower :cap :rev :trim]) :s (S)}
      :sreplace {:op :sreplace :s (S) :from (pick rng ["a" "e" "o" "u" "i"]) :to (pick rng ["" "y" "oo" "ae"])}
      :ssubs {:op :ssubs :tmp (fresh gc) :s (S) :n (between rng 1 6)}
      :sname {:op :sname :k (K)}
      :klit {:op :klit :k (a-key gc)}
      :kpick {:op :kpick :ks (keys-of (between rng 2 4)) :i (I)}
      :kmake {:op :kmake :s (S)}
      ;; records
      :rnew {:op :rnew :r R :args (mapv (fn [_] (I)) (fields-of gc R))}
      :rassoc {:op :rassoc :x (gx gc t (k)) :k (if (chance rng 0.6) (pick rng (fields-of gc R)) (a-key gc)) :v (I)}
      :rupdate {:op :rupdate :x (gx gc t (k)) :f (pick rng (fields-of gc R)) :v (I)}
      ;; calibrated profile operations
      :bitops {:op :bitops :a (I) :b (I) :shift (between rng 1 7) :mask (between rng 255 65535)}
      :map-pipe (let [init-ks (keys-of (between rng 2 4))
                      init (mapv (fn [kk] [kk (I)]) init-ks)
                      n-ops (between rng 2 4)
                      ops (mapv (fn [_]
                                  (let [kind (weighted rng [[:assoc 5] [:update 4] [:dissoc 1]])
                                        cond? (chance rng 0.35)]
                                    (cond-> {:kind kind :k (a-key gc)}
                                      (not= kind :dissoc) (assoc :x (I))
                                      cond? (assoc :cond (T)))))
                                (range n-ops))]
                  {:op :map-pipe :init init :ops ops :read-k (pick rng init-ks) :d (n997)})
      :assoc-in-trie (let [p1 (a-key gc) p2 (a-key gc)
                           lks (keys-of (between rng 3 5))
                           leaves (mapv (fn [lk] [lk (I)]) lks)]
                       {:op :assoc-in-trie :p1 p1 :p2 p2 :leaves leaves :read-k (pick rng lks)})
      :hiccup (let [max-d (max 2 (get-in gc [:profile :data :hiccup-depth] 3))]
                (cond-> {:op :hiccup :tree (gen-hiccup-tree gc (between rng 2 max-d))}
                  (numeric? gc) (assoc :numeric? true)))
      :const-lookup (let [{:keys [ref ks nested?]} (pick rng (:const-tables gc))]
                      {:op :const-lookup :tbl ref :nested? nested?
                       :ks (sample rng (min (count ks) (between rng 3 6)) ks)
                       :i (I) :d (n997)})
      :dyn-hashmap (let [ks (keys-of (between rng 9 (min 12 (count (:keys gc)))))]
                     {:op :dyn-hashmap :entries (mapv (fn [kk] [kk (I)]) ks) :read-k (pick rng ks)})
      :reify-call (let [P (pick rng (get-in gc [:vis :protos]))
                        {:keys [name arities]} (pick rng (get-in (world gc) [:protocols P :methods]))
                        ar (pick rng arities)
                        cap-nm (fresh gc)
                        params (vec (repeatedly ar #(fresh gc)))
                        delay? (and (not= 0 (level gc :C)) (chance rng (get-in gc [:profile :proto :reify-delay-p] 0.25)))]
                    {:op :reify-call :p P :m name :cap-nm cap-nm :cap-e (I)
                     :params params :args (ints ar) :delay? delay?
                     :body (gx (-> (inner gc) (with-local :int cap-nm)
                                   ((fn [g] (reduce #(with-local %1 :int %2) g params))))
                               :int (min 1 (k)))})
      :cond-plus {:op :cond-plus :mac (mac gc :cond-plus) :a (I) :b (I) :k (between rng 2 31) :fallback (I)}
      :unroll-chain {:op :unroll-chain :mac (mac gc :unroll-chain) :x (I)
                     :ks (vec (repeatedly (between rng 3 5) #(between rng 2 29)))}
      :macro-tree {:op :macro-tree :mac (mac gc :macro-tree) :depth (between rng 2 3) :a (I) :b (I)}
      :state-bump {:op :state-bump :reg (:state-reg gc) :a (I) :b (I) :k (between rng 1 97)})))

(defn gx [gc t d]
  (swap! (:budget gc) dec)
  (cond
    (= t :fn1) (gf1 gc (max 0 d))
    (= t :fn2) (gf2 gc (max 0 d))
    (or (<= d 0) (neg? @(:budget gc))) (leaf gc t)
    :else (let [table ((or (:tables gc) tables) (if (vector? t) :rec t))
                choices (filterv (fn [[_ _ req]] (ok? gc req)) table)]
            (if (empty? choices)
              (leaf gc t)
              (gen-op gc t (weighted (rnd gc) (map (fn [[op w]] [op w]) choices)) d)))))

;;; Rendering to Clojure.

(defn gref [rc [ns n]]
  (if (= ns (:ns rc)) (symbol n)
      (symbol (or (get (:alias rc) ns) (throw (ex-info "Missing alias" {:ns ns :in (:ns rc)}))) n)))
(defn C [rc n] (gref rc [common-ns n]))
(defn norm-of [rc x] (L (C rc "norm") x))
(defn tagf [rc tag]
  (if-let [[_ ns n] (re-matches #"(.+)/(.+)" tag)]
    (cond (= ns (:ns rc)) (raw (str "::" n))
          (and (get (:alias rc) ns) (zero? (rint (:rng rc) 2))) (raw (str "::" (get (:alias rc) ns) "/" n))
          :else (keyword ns n))
    (keyword tag)))
(defn has-short? [form] (some #(instance? Short %) (rest (form-seq form))))
(defn uses? [form s] (some #(= s %) (form-seq form)))
(defn lam [rc params body self]
  (let [ps (mapv symbol params) st (rint (:rng rc) 4)]
    (cond
      (and (zero? st) (seq? body) (not (has-short? body)) (not (instance? Short body))
           (uses? body (peek ps)))
      (let [m (zipmap ps (if (= 1 (count ps)) ['%] ['%1 '%2]))] (->Short (form-walk #(get m % %) body)))
      (and (= st 1) self) (L 'fn (symbol self) ps body)
      :else (L 'fn ps body))))

(declare rf)
(defn rt [rc t]
  (let [r #(rf rc %) tt #(rt rc %)]
    (case (:t t)
      :odd (L 'odd? (r (:x t))) :even (L 'even? (r (:x t))) :lt (L '< (r (:a t)) (r (:b t)))
      :eq (L '= (r (:a t)) (r (:b t))) :zmod (L 'zero? (L 'mod (r (:x t)) (:k t))) :pos (L 'pos? (r (:x t)))
      :empty (L 'empty? (r (:v t))) :has (L 'contains? (r (:m t)) (keyword (:k t)))
      :starts (L 'str/starts-with? (r (:s t)) (:p t)) :includes (L 'str/includes? (r (:s t)) (:p t))
      :not (L 'not (tt (:x t))) :and (L 'and (tt (:a t)) (tt (:b t))) :or (L 'or (tt (:a t)) (tt (:b t)))
      :str= (L '= (r (:a t)) (r (:b t))) :seq (L 'seq (r (:v t))))))

(defn xf-form [rc [kind a b]]
  (case kind
    :map (L 'map (rf rc a))
    :filter (L 'filter (lam rc [a] (rt rc b) nil))
    :remove (L 'remove (lam rc [a] (rt rc b) nil))
    :take (L 'take a)
    :drop (L 'drop a)))

(defn render-hiccup [rc node]
  (case (:h node)
    :vec (mapv #(render-hiccup rc %) (:items node))
    :map (mapf (map (fn [[k v]] [(keyword k) (render-hiccup rc v)]) (:entries node)))
    :kw (keyword (:k node))
    :str (:s node)
    :bool (:v node)
    :expr (rf rc (:e node))))

(defn rf [rc n]
  (let [r #(rf rc %) t #(rt rc %) s #(rint (:rng rc) %) y symbol
        add (C rc "add")
        T (level rc :T)
        seq-only? (#{1 2} T)]
    (case (:op n)
      :lit (:v n)
      :local (y (:name n))
      :dyn (gref rc (:var n))
      :add (let [xs (mapv r (:xs n))]
             (case (if (direct? rc) 0 (s 3))
               0 (norm-of rc (apply list '+ xs))
               1 (if (= 2 (count xs)) (apply list add xs) (L 'reduce add xs))
               2 (L '-> (first xs) (apply list '+ (rest xs)) (C rc "norm"))))
      :sub (norm-of rc (L '- (r (:a n)) (r (:b n))))
      :mul (if (zero? (s 2)) (norm-of rc (L '* (r (:a n)) (r (:b n))))
               (L '-> (r (:a n)) (L '* (r (:b n))) (C rc "norm")))
      :count (L 'count (r (:x n)))
      :sum (case (s 3) 0 (norm-of rc (L 'reduce '+ 0 (r (:v n)))) 1 (norm-of rc (L 'apply '+ (r (:v n))))
                 2 (L 'reduce add 0 (r (:v n))))
      :nth (L (pick (:rng rc) '[nth get]) (r (:v n)) (L 'mod (r (:i n)) 6) (:d n))
      :last (L 'or (L (pick (:rng rc) '[peek last]) (r (:v n))) (:d n))
      :get (let [m (r (:m n)) kk (keyword (:k n))]
             (cond
               (direct? rc) (L 'get m kk (:d n))
               (chance (:rng rc) (get-in rc [:profile :behavior :kw-as-fn-p] 0.5)) (L kk m (:d n))
               (zero? (s 2)) (L 'get m kk (:d n))
               :else (L m kk (:d n))))
      :field (let [x (r (:x n))]
               (if (or (direct? rc) (pos? (s 2))) (L 'get x (keyword (:f n))) (L (keyword (:f n)) x)))
      :api-call (let [v 'api-value]
                  (L 'let (bvec [[v (L add (y (:input n)) (r (:x n)))]])
                     (L add v (L (symbol "api" (str (features/call-name (:method n)))) v (:salt n)))))
      :call (apply list (gref rc (:fn n)) (map r (:args n)))
      :invoke (let [f (r (:f n)) x (r (:x n))]
                (case (s 3) 0 (L f x) 1 (L 'apply f [x]) 2 (L (C rc "pipeline") x [f])))
      :invoke2 (let [f (r (:f n)) a (r (:a n)) b (r (:b n))]
                 (case (s 3) 0 (L f a b) 1 (L 'reduce f [a b]) 2 (L 'apply f a [b])))
      :let (L 'let (bvec (map (fn [[nm e]] [(y nm) (r e)]) (:binds n))) (r (:body n)))
      :if (let [c (t (:test n)) a (r (:then n)) b (r (:else n))]
            (case (s 4) 0 (L 'if c a b) 1 (L 'if-not c b a) 2 (L 'cond c a :else b) 3 (L 'or (L 'when c a) b)))
      :cond (apply list 'cond (concat (mapcat (fn [[c e]] [(t c) (r e)]) (:clauses n)) [:else (r (:else n))]))
      :case (apply list 'case (L 'mod (r (:x n)) (:k n))
                   (concat (mapcat (fn [i e] [i (r e)]) (range) (:branches n)) [(r (:else n))]))
      :case-lit (let [lits (mapv (if (= :kw (:kind n)) keyword identity) (:lits n))]
                  (apply list 'case (L 'nth lits (L 'mod (r (:i n)) (count lits)))
                         (concat (mapcat (fn [l e] [l (r e)]) lits (:branches n)) [(r (:else n))])))
      :condp (apply list 'condp (if (= :lt (:pred n)) '< '>) (r (:x n))
                    (concat (mapcat (fn [th e] [th (r e)]) (:ts n) (:es n)) [(r (:else n))]))
      :cond-> (norm-of rc (apply list 'cond-> (r (:x n))
                                 (mapcat (fn [{:keys [test f k]}] [(t test) (L ({:add '+ :sub '- :mul '*} f) k)]) (:steps n))))
      :some-> (norm-of rc (L 'or (L 'some-> (r (:m n)) (keyword (:k n)) (L '+ (:n n))) (:d n)))
      :if-some (L 'if-some (bvec [[(y (:name n)) (L 'get (r (:m n)) (keyword (:k n)))]]) (r (:body n)) (r (:else n)))
      :when-let (let [found (L 'first (L 'filter (lam rc [(:p n)] (t (:test n)) nil) (r (:v n))))
                      bv (bvec [[(y (:name n)) found]])]
                  (if (zero? (:style n))
                    (L 'or (L 'when-let bv (r (:body n))) (:d n))
                    (L 'if-let bv (r (:body n)) (:d n))))
      :loop (let [[acc i lim] (map (comp y n) [:acc :i :lim])]
              (L 'let (bvec [[lim (L '+ 2 (L 'mod (r (:n n)) 5))]])
                 (L 'loop (bvec [[i 0] [acc (r (:init n))]])
                    (L 'if (L '< i lim) (L 'recur (L 'inc i) (r (:body n))) acc))))
      :letfn (let [[f g np vp] (map (comp y n) [:f :g :np :vp])]
               (L 'letfn [(L f [np vp] (L 'if (L 'zero? np) vp (L g (L 'dec np) (r (:b1 n)))))
                          (L g [np vp] (L 'if (L 'zero? np) vp (L f (L 'dec np) (r (:b2 n)))))]
                  (L f (L 'mod (r (:n n)) 5) (r (:init n)))))
      :reduce (let [[acc x tmp] (map (comp y n) [:acc :x :tmp]) v (r (:v n)) init (r (:init n)) body (r (:body n))]
                (case (:style n)
                  0 (L 'reduce (lam rc [(:acc n) (:x n)] body nil) init v)
                  1 (L 'let (bvec [[tmp (L 'atom init)]])
                       (L 'doseq (bvec [[x v]]) (L 'swap! tmp (L 'fn [acc] body))) (at tmp))
                  2 (L 'let (bvec [[tmp (L 'volatile! init)]])
                       (L 'run! (L 'fn [x] (L 'vswap! tmp (L 'fn [acc] body))) v) (at tmp))
                  3 (L 'loop (bvec [[acc init] [tmp (L 'seq v)]])
                       (L 'if tmp (L 'let (bvec [[x (L 'first tmp)]]) (L 'recur body (L 'next tmp))) acc))))
      :reduce-early (let [[acc x] (map (comp y n) [:acc :x])]
                      (L 'reduce (L 'fn [acc x] (L 'if (L '> acc (:limit n)) (L 'reduced acc) (r (:body n))))
                         (r (:init n)) (r (:v n))))
      :reduce-kv (L 'reduce-kv (L 'fn (mapv (comp y n) [:acc :k :val]) (r (:body n)))
                    (r (:init n)) (L 'into (L 'sorted-map) (r (:m n))))
      :transduce (let [steps (mapv #(xf-form rc %) (:steps n))
                       xf (if (= 1 (count steps)) (first steps) (apply list 'comp steps))
                       v (r (:v n)) init (r (:init n))]
                   (norm-of rc (case (s 3)
                                 0 (L 'transduce xf '+ init v)
                                 1 (L 'reduce '+ init (L 'sequence xf v))
                                 2 (L 'reduce '+ init (L 'into [] xf v)))))
      :for (L 'reduce add 0
              (L 'for (bvec (concat [[(y (:x n)) (r (:v n))]]
                                    (when (:j n) [[(y (:j n)) (L 'range (:n n))]])
                                    [[:let (bvec [[(y (:y n)) (r (:ye n))]])] [:when (t (:test n))]]))
                 (r (:body n))))
      :watch (let [[evs st acc x] (map (comp y n) [:evs :st :acc :x])]
               (L 'let (bvec [[evs (L 'atom 0)] [st (L 'atom (r (:init n)))]])
                  (L 'add-watch st (keyword (:wk n)) (L 'fn '[_ _ _ _] (L 'swap! evs 'inc)))
                  (L 'doseq (bvec [[x (r (:v n))]]) (L 'swap! st (L 'fn [acc] (r (:body n)))))
                  (L 'remove-watch st (keyword (:wk n)))
                  (L add (at st) (at evs))))
      :delay (let [[cnt dl] (map (comp y n) [:cnt :dl])]
               (L 'let (bvec [[cnt (L 'volatile! 0)] [dl (L 'delay (L 'vswap! cnt 'inc) (r (:e n)))]])
                  (norm-of rc (L '+ (at dl) (at dl) (L '* (:k n) (at cnt))))))
      :binding (L 'binding (bvec [[(gref rc (:var n)) (r (:val n))]]) (r (:body n)))
      :try (let [[hits res e nm] (map (comp y n) [:hits :res :e :name]) ek (keyword (:ek n)) cb (r (:cbody n))]
             (L 'let (bvec [[hits (L 'volatile! 0)]
                            [res (L 'try
                                    (L 'if (t (:test n)) (L 'throw (L 'ex-info (:msg n) (mapf [[ek (r (:v n))]]))) (r (:then n)))
                                    (L 'catch 'Exception e
                                       (L 'let (bvec [[nm (if (direct? rc) (L 'get (L 'ex-data e) ek) (L ek (L 'ex-data e)))]])
                                          (if (:msglen n) (L add cb (L 'count (L 'ex-message e))) cb)))
                                    (L 'finally (L 'vswap! hits 'inc)))]])
                (L add res (at hits))))
      :proto (apply list (gref rc [(first (:p n)) (:m n)]) (r (:recv n)) (map r (:args n)))
      :satisfies (L 'if (L 'satisfies? (gref rc (:p n)) (r (:recv n))) (r (:then n)) (r (:else n)))
      :multi (L (gref rc (:mm n)) (L 'nth (mapv #(tagf rc %) (:tags n)) (L 'mod (r (:i n)) (count (:tags n))))
                (r (:a n)) (r (:b n)))
      :isa (L 'if (L 'isa? (L 'nth (mapv #(tagf rc %) (:tags n)) (L 'mod (r (:i n)) (count (:tags n))))
                     (tagf rc (:parent n)))
              (r (:then n)) (r (:else n)))
      :acc (let [{:keys [kt ks]} (get-in (:W rc) [:types (:t n)])
                 [acc x] (map (comp y n) [:acc :x])
                 ctor (L (gref rc [(first (:t n)) (str "->" (second (:t n)))]) (r (:a n)) (r (:b n)))
                 v (r (:v n))
                 advance (C rc "advance")
                 proj (case (:proj n)
                        :count (L (C rc "acc-count") acc)
                        :total (L (C rc "read-acc") acc (keyword kt) 0)
                        :step (L (C rc "read-acc") acc (keyword ks) (:d n))
                        :missing (L (C rc "read-acc") acc (keyword (:mk n)) (:d n)))]
             (case (:style n)
               0 (L 'let (bvec [[acc ctor]]) (L 'doseq (bvec [[x v]]) (L advance acc x)) proj)
               1 (L 'let (bvec [[acc ctor]]) (L 'run! (L 'partial advance acc) v) proj)
               2 (L 'let (bvec [[acc (L 'reduce advance ctor v)]]) proj)))
      :rinvoke (L (C rc "call-record") (r (:r n)) (r (:x n)))
      :index-of (L 'or (L 'str/index-of (r (:s n)) (:sub n)) (:d n))
      :compare (L '+ 2 (L 'compare (L 'compare (r (:a n)) (r (:b n))) 0))
      :blend (L (gref rc (:mac n)) [(r (:a n)) (r (:b n))] (:k n))
      :twice (L (gref rc (:mac n)) (r (:e n)))
      :chain (apply list (gref rc (:mac n)) (r (:x n)) (map r (:steps n)))
      :argc (apply list (gref rc (:mac n)) (map y (:syms n)))
      :or-local (L (gref rc (:mac n)) (y (:sym n)) (:fallback n))
      :sum-all (apply list (gref rc (:mac n)) (map r (:xs n)))
      :doubled (L (gref rc (:mac n)) [(y (:name n)) (r (:init n))] (r (:body n)))
      :meta (let [tmp (y (:tmp n)) mk (keyword (:mk n))]
              (L 'let (bvec [[tmp (L 'with-meta (r (:v n)) (mapf [[mk (:tag n)]]))]])
                 (norm-of rc (L '+ (L 'count tmp) (L mk (L 'meta tmp))))))
      :set (let [v (r (:v n)) a (r (:a n)) b (r (:b n))]
             (L 'reduce add 0 (if (zero? (:style n))
                                (L 'disj (L 'conj (L 'set v) a) b)
                                (L '-> (L 'into (setf []) v) (L 'conj a) (L 'disj b)))))
      :setop (L 'count (L (y "set" (name (:kind n))) (L 'set (r (:v n))) (L 'set (r (:w n)))))
      :dvec (let [[p q more] (map (comp y n) [:p :q :more])]
              (L 'let (bvec [[[p q '& more] (r (:v n))] [p (L 'or p (:d1 n))] [q (L 'or q (:d2 n))]])
                 (L add (r (:body n)) (L 'count more))))
      :dmap (let [{:keys [pairs as]} n
                  pat (mapf (concat (if (= :keys (:style n))
                                      [[:keys (mapv (comp y first) pairs)]]
                                      (map (fn [[nm kk]] [(y nm) (keyword kk)]) pairs))
                                    [[:or (mapf (map (fn [[nm _ d]] [(y nm) d]) pairs))]]
                                    (when as [[:as (y as)]])))
                  body (r (:body n))]
              (L 'let (bvec [[pat (r (:m n))]]) (if as (norm-of rc (L '+ body (L 'count (y as)))) body)))
      ;; vectors
      :vlit (mapv r (:xs n))
      :vrange (cond (= T 0) (vec (range (:n n)))
                    (zero? (s 2)) (L 'vec (L 'range (:n n)))
                    :else (L 'into [] (L 'range (:n n))))
      :vmap (let [f (r (:f n)) v (r (:v n))]
              (case (cond (= T 0) 0 seq-only? (s 2) :else (s 3))
                0 (L 'mapv f v) 1 (L 'vec (L 'map f v)) 2 (L 'into [] (L 'map f) v)))
      :vfor (L 'vec (L 'for (bvec [[(y (:x n)) (r (:v n))]]) (r (:body n))))
      :vfilter (let [p (:p n) v (r (:v n)) c (t (:test n))]
                 (case (cond (= T 0) 0 seq-only? (s 2) :else (s 4))
                   0 (L 'filterv (lam rc [p] c nil) v)
                   1 (L 'vec (L 'filter (lam rc [p] c nil) v))
                   2 (L 'into [] (L 'filter (lam rc [p] c nil)) v)
                   3 (L 'vec (L 'remove (lam rc [p] (L 'not c) nil) v))))
      :vconj (apply list 'conj (r (:v n)) (map r (:xs n)))
      :vassoc (let [tmp (y (:tmp n))]
                (L 'let (bvec [[tmp (r (:v n))]])
                   (L 'if (L 'seq tmp) (L 'assoc tmp (L 'mod (r (:i n)) (L 'count tmp)) (r (:x n))) [(r (:x n))])))
      :vtake (if (or seq-only? (zero? (s 2))) (L 'vec (L 'take (:n n) (r (:v n)))) (L 'into [] (L 'take (:n n)) (r (:v n))))
      :vdrop (if (or seq-only? (zero? (s 2))) (L 'vec (L 'drop (:n n) (r (:v n)))) (L 'into [] (L 'drop (:n n)) (r (:v n))))
      :vsort (let [v (r (:v n))]
               (case (:kind n)
                 :asc (if (zero? (s 2)) (L 'vec (L 'sort v)) (L 'vec (L 'sort '< v)))
                 :desc (L 'vec (L 'sort '> v))
                 :by (L 'vec (L 'sort-by (r (:f n)) v))
                 :by-desc (L 'vec (L 'sort-by (r (:f n)) '> v))))
      :vmapcat (L 'vec (L 'take 32 (L 'mapcat (L 'fn [(y (:p n))] [(r (:a n)) (r (:b n))]) (r (:v n)))))
      :vkeep (L 'vec (L 'keep (lam rc [(:p n)] (L 'when (t (:test n)) (r (:body n))) nil) (r (:v n))))
      :vreductions (L 'vec (L 'reductions (r (:f n)) (r (:init n)) (r (:v n))))
      :viterate (L 'vec (L 'take (:n n) (L 'iterate (r (:f n)) (r (:x n)))))
      :vunfold (L 'vec (L 'take (:n n) (L (C rc "unfold") (r (:f n)) (r (:x n)))))
      :vdistinct (if (or seq-only? (zero? (s 2))) (L 'vec (L 'distinct (r (:v n)))) (L 'into [] (L 'distinct) (r (:v n))))
      :vinterleave (L 'vec (L 'take 32 (L 'interleave (r (:v n)) (r (:w n)))))
      :vpartition (let [part (y (:part n))]
                    (L 'mapv (L 'fn [part] (L 'reduce add 0 part)) (L 'partition-all (:n n) (r (:v n)))))
      :vindexed (let [[i x] (map (comp y n) [:i :x])]
                  (L 'vec (L 'map-indexed (L 'fn [i x] (norm-of rc (L '+ x (L '* i (:k n))))) (r (:v n)))))
      :vtransient (L 'persistent! (L 'reduce 'conj! (L 'transient (r (:v n))) (mapv r (:xs n))))
      :vvals (if (zero? (s 2)) (L 'vec (L 'vals (L 'into (L 'sorted-map) (r (:m n)))))
                 (L 'mapv 'val (L 'sort-by 'key (r (:m n)))))
      :vjuxt (L (apply list 'juxt (map r (:fs n))) (r (:x n)))
      ;; maps
      :mlit (mapf (map (fn [[kk e]] [(keyword kk) (r e)]) (:entries n)))
      :mzip (L 'zipmap (mapv keyword (:ks n)) (r (:v n)))
      :massoc (L 'assoc (r (:m n)) (keyword (:k n)) (r (:x n)))
      :mdissoc (L 'dissoc (r (:m n)) (keyword (:k n)))
      :mupdate (L 'update (r (:m n)) (keyword (:k n)) (L 'fnil add 0) (r (:x n)))
      :mmerge (if (:with n) (L 'merge-with add (r (:a n)) (r (:b n))) (L 'merge (r (:a n)) (r (:b n))))
      :mselect (L 'select-keys (r (:m n)) (mapv keyword (:ks n)))
      :mfreq (let [p (y (:p n)) ks (mapv keyword (:ks n))]
               (L 'frequencies (L 'map (L 'fn [p] (L 'nth ks (L 'mod p (count ks)))) (r (:v n)))))
      :mgroup (let [[p acc kk xs] (map (comp y n) [:p :acc :kk :xs]) ks (mapv keyword (:ks n))]
                (L 'reduce-kv (L 'fn [acc kk xs] (L 'assoc acc kk (L 'reduce add 0 xs))) (mapf [])
                   (L 'group-by (L 'fn [p] (L 'nth ks (L 'mod p (count ks)))) (r (:v n)))))
      :minto (let [p (y (:p n)) ks (mapv keyword (:ks n))]
               (L 'into (mapf []) (L 'map (L 'fn [p] [(L 'nth ks (L 'mod p (count ks))) p])) (r (:v n))))
      :mupdate-in (let [k1 (keyword (:k1 n))]
                    (L k1 (L 'update-in (mapf [[k1 (r (:m n))]]) [k1 (keyword (:k2 n))] (L 'fnil add 0) (r (:x n)))))
      :mtransient (L 'persistent! (L 'assoc! (L 'transient (r (:m n))) (keyword (:k n)) (r (:x n))))
      :mrec (L 'into (mapf []) (r (:r n)))
      ;; strings and keywords
      :slit (:s n)
      :sstr (apply list 'str (map r (:parts n)))
      :sjoin (if (or (= T 0) (direct? rc) (zero? (s 2))) (L 'str/join (:sep n) (mapv r (:parts n)))
                 (L 'apply 'str (L 'interpose (:sep n) (mapv r (:parts n)))))
      :sfn (L ({:upper 'str/upper-case :lower 'str/lower-case :cap 'str/capitalize :rev 'str/reverse :trim 'str/trim} (:f n))
              (r (:s n)))
      :sreplace (L 'str/replace (r (:s n)) (:from n) (:to n))
      :ssubs (if (zero? (s 2))
               (let [tmp (y (:tmp n))] (L 'let (bvec [[tmp (r (:s n))]]) (L 'subs tmp 0 (L 'min (:n n) (L 'count tmp)))))
               (L (C rc "clip") (r (:s n)) (:n n)))
      :sname (L 'name (r (:k n)))
      :klit (keyword (:k n))
      :kpick (L 'nth (mapv keyword (:ks n)) (L 'mod (r (:i n)) (count (:ks n))))
      :kmake (L 'keyword (r (:s n)))
      ;; records
      :rnew (let [[ns R] (:r n) args (mapv r (:args n))]
              (case (s 2)
                0 (apply list (gref rc [ns (str "->" R)]) args)
                1 (L (gref rc [ns (str "map->" R)])
                     (mapf (map (fn [f a] [(keyword f) a]) (get-in (:W rc) [:records (:r n) :fields]) args)))))
      :rassoc (L 'assoc (r (:x n)) (keyword (:k n)) (r (:v n)))
      :rupdate (L 'update (r (:x n)) (keyword (:f n)) add (r (:v n)))
      ;; function values
      :lambda (lam rc [(:p n)] (r (:body n)) (:self n))
      :lambda2 (lam rc (:ps n) (r (:body n)) nil)
      :fref (gref rc (:fn n))
      :partial (L 'partial (gref rc (:fn n)) (r (:a n)))
      :comp (L 'comp (r (:f n)) (r (:g n)))
      :juxtsum (L 'comp (L 'partial 'reduce add 0) (apply list 'juxt (map r (:fs n))))
      ;; calibrated profile operations
      :bitops (let [a (r (:a n)) b (r (:b n))]
                (norm-of rc (L 'bit-xor
                               (L 'bit-and (L 'bit-or a b) (:mask n))
                               (L 'bit-shift-left (L 'bit-and a 1023) (:shift n)))))
      :map-pipe (let [init-m (mapf (map (fn [[kk e]] [(keyword kk) (r e)]) (:init n)))
                      step-form (fn [{:keys [kind k x]}]
                                  (case kind
                                    :assoc (L 'assoc (keyword k) (r x))
                                    :update (L 'update (keyword k) (L 'fnil add 0) (r x))
                                    :dissoc (L 'dissoc (keyword k))))
                      pipeline (reduce (fn [acc op]
                                         (if-let [c (:cond op)]
                                           (L 'cond-> acc (t c) (step-form op))
                                           (if (and (seq? acc) (= '-> (first acc)))
                                             (apply list (concat acc [(step-form op)]))
                                             (L '-> acc (step-form op)))))
                                       init-m (:ops n))]
                  (L 'or (L (keyword (:read-k n)) pipeline) (:d n)))
      :assoc-in-trie (let [p1 (keyword (:p1 n)) p2 (keyword (:p2 n))
                           steps (map (fn [[lk lx]] (L 'assoc-in [p1 p2 (keyword lk)] (r lx))) (:leaves n))]
                       (L 'get-in (apply list '-> (mapf []) steps) [p1 p2 (keyword (:read-k n))] 0))
      :hiccup (L (C rc "tree-digest") (render-hiccup rc (:tree n)))
      :const-lookup (let [kexpr (L 'nth (mapv keyword (:ks n)) (L 'mod (r (:i n)) (count (:ks n))))
                          tref (gref rc (:tbl n))]
                      (if (:nested? n)
                        (L 'get-in tref [kexpr :v] (:d n))
                        (L 'get tref kexpr (:d n))))
      :dyn-hashmap (L 'get (mapf (map (fn [[kk e]] [(keyword kk) (r e)]) (:entries n)))
                      (keyword (:read-k n)) 0)
      :reify-call (let [cap (y (:cap-nm n))
                        inst-form (L 'reify (gref rc (:p n))
                                     (L (y (:m n)) (vec (cons '_ (map y (:params n)))) (r (:body n))))
                        call-inst (fn [inst] (apply list (gref rc [(first (:p n)) (:m n)]) inst (map r (:args n))))]
                    (if (:delay? n)
                      (let [dl (y (str (:cap-nm n) "-dl"))]
                        (L 'let (bvec [[cap (r (:cap-e n))] [dl (L 'delay inst-form)]])
                           (call-inst (at dl))))
                      (L 'let (bvec [[cap (r (:cap-e n))]])
                         (call-inst inst-form))))
      :cond-plus (L (gref rc (:mac n)) (r (:a n)) (r (:b n)) (:k n) (r (:fallback n)))
      :unroll-chain (apply list (gref rc (:mac n)) (r (:x n)) (:ks n))
      :macro-tree (L (gref rc (:mac n)) (:depth n) (r (:a n)) (r (:b n)))
      :state-bump (let [reg (y (:reg n))
                        va (y "__sb_a")
                        vb (y "__sb_b")]
                    (L 'let (bvec [[va (r (:a n))] [vb (r (:b n))]])
                       (L 'reset! reg va)
                       (L 'swap! reg add vb)
                       (norm-of rc (L '+ (at reg) (:k n))))))))

;;; Namespace builders.

(defn ns-path [nsname]
  (str "src/" (str/replace (str/replace nsname "." "/") "-" "_") ".clj"))

(defn file-entry-of [b role]
  {:path (ns-path (:ns b)) :role role :ns (:ns b)
   :source (str (str/join "\n\n" @(:forms b)) "\n")})

(defn record-watch-site! [S bucket site]
  (when-let [ws (:watch-sites S)]
    (swap! ws update bucket conj site)))

(defn builder [S nsname alias-of]
  (let [names (atom #{})]
    (doseq [a (vals alias-of)] (swap! names conj a))
    {:ns nsname :names names :forms (atom []) :lines (atom 0)
     :rc (cond-> {:rng (:rng S) :ns nsname :alias alias-of :W nil}
           (:profile S) (assoc :profile (:profile S)))}))
(defn rc-of [S b] (assoc (:rc b) :W @(:W S)))
(defn emit! [b form]
  (let [t (text form) n (code-lines t)]
    (swap! (:forms b) conj t)
    (swap! (:lines b) + n)
    n))

(defn marker! [S b kind category]
  (let [id (swap! (:marker-id S) inc)
        m (str "GENERATED_WASTE_" (:tag b) "_" (str/upper-case (str/replace (name kind) "-" "_")) id "_END")
        expect (case category
                 (:helper :kernel :record :chain :waste-only :common :idle) :removable
                 (:arity :protocol-impl :extension) :best-effort
                 :defmethod :retained
                 :macro :compile-time
                 :orphan :never-loaded)]
    (swap! (:markers S) conj {:marker m :category category :expect expect :namespace (:ns b)})
    (if (numeric? S) (keyword m) m)))

(defn marker-form [ctx & args]
  (apply list (if (numeric? ctx) 'vector 'str) args))

(defn gc-for [S b mode & {:keys [scope calls max-loops budget call-budget]}]
  (let [rng (:rng S)
        gc (cond-> {:rng rng :W (:W S) :names (:names b) :ns (:ns b) :scope (or scope {}) :loops 0
                    :max-loops (or max-loops (if (= mode :kernel) 2 1))
                    :calls (vec calls) :dispatch? (not= mode :impl) :vis @(:vis b) :macs (:macs b)
                    :keys (:keys b) :budget (atom (or budget 20)) :call-budget (atom (or call-budget 1000))}
             (:profile S) (assoc :profile (:profile S) :tables (:tables S)
                                 :const-tables (:const-tables b) :state-reg (:state-reg b)))]
    (assoc gc :proto-options (delay (proto-options* gc)) :sat-options (delay (sat-options* gc)))))

(defn int-body [S b mode depth & opts]
  (let [gc (apply gc-for S b mode opts)]
    (gx gc :int depth)))

(defn sigs-of [rng b methods]
  (for [{:keys [name arities]} methods]
    (apply list (symbol name)
           (for [a arities] (vec (cons 'this (repeatedly a #(symbol (fresh! rng (:names b) :var)))))))))

(defn protocol! [S b waste?]
  (let [rng (:rng S) P (fresh! rng (:names b) :type) ref [(:ns b) P]
        wrap-p (get-in (:profile S) [:macro :def-wrap-p] 0.4)
        methods (vec (for [_ (range (if waste? 1 (between rng 1 3)))]
                       {:name (fresh! rng (:names b) :var)
                        :arities (cond waste? [(rint rng 2)]
                                       (direct? S) [(rint rng 3)]
                                       :else (vec (sort (sample rng (between rng 1 2) [0 1 2]))))}))]
    (swap! (:W S) assoc-in [:protocols ref] {:methods methods})
    (emit! b (if (and (not waste?) (:macs b) (chance rng wrap-p))
               (apply list (gref (:rc b) (get-in b [:macs :defproto])) (symbol P) (sigs-of rng b methods))
               (apply list 'defprotocol (symbol P) (sigs-of rng b methods))))
    ref))

(defn impl-methods! [S b P this-scope extra-scope]
  (let [rng (:rng S) W @(:W S)]
    (into {} (for [{:keys [name arities]} (get-in W [:protocols P :methods])]
               [name (into (sorted-map)
                           (for [a arities]
                             (let [this (if this-scope (fresh! rng (:names b) :var) "_")
                                   params (vec (repeatedly a #(fresh! rng (:names b) :var)))
                                   scope (cond-> (merge-with into {:int params} extra-scope)
                                           this-scope (update this-scope (fnil conj []) this))]
                               [a {:this this :params params
                                   :body (int-body S b :impl (between rng 1 3) :scope scope :budget (between rng 4 12))}])))]))))

(defn method-forms [rc methods grouped?]
  (for [[m ars] methods
        :let [fs (for [[_ {:keys [this params body]}] ars]
                   [(vec (cons (symbol this) (map symbol params))) (rf rc body)])]
        form (if (and grouped? (> (count fs) 1))
               [(apply list (symbol m) (map #(apply list %) fs))]
               (map #(apply list (symbol m) %) fs))]
    form))

(defn record! [S b protos waste-proto]
  (let [rng (:rng S) names (:names b)
        R (fresh! rng names :type) ref [(:ns b) R]
        fields (vec (repeatedly (between rng 1 4) #(fresh! rng names :var)))
        _ (swap! (:W S) assoc-in [:records ref] {:fields fields})
        impls (vec (for [P protos] [P (impl-methods! S b P nil {:int fields})]))
        invoke (when (chance rng 0.4)
                 (let [p (fresh! rng names :var)]
                   {:p p :body (int-body S b :impl (between rng 1 3) :scope {:int (conj fields p)} :budget (between rng 4 12))}))
        wm (when waste-proto (first (get-in @(:W S) [:protocols waste-proto :methods])))]
    (swap! (:W S) (fn [W] (reduce (fn [W [P ms]] (assoc-in W [:impls [P ref]] {:inline true :methods ms}))
                                  (cond-> W invoke (assoc-in [:records ref :invoke] invoke))
                                  impls)))
    (let [rc (rc-of S b)
          wrap-p (get-in (:profile S) [:macro :def-wrap-p] 0.3)
          body (concat
                (mapcat (fn [[P ms]] (cons (gref rc P) (method-forms rc ms false))) impls)
                (when invoke [(C rc "CallableRecord") (L 'call-record ['_ (symbol (:p invoke))] (rf rc (:body invoke)))])
                (when wm
                  [(gref rc waste-proto)
                   (L (symbol (:name wm)) (vec (cons '_ (repeatedly (first (:arities wm)) #(symbol (fresh! rng names :var)))))
                      (marker-form S (marker! S b :pimpl :protocol-impl) (symbol (first fields))))]))]
      (emit! b (apply list (if (and (:macs b) (chance rng wrap-p)) (gref rc (get-in b [:macs :defshape])) 'defrecord)
                      (symbol R) (mapv symbol fields) body)))
    ref))

(defn deftype! [S b]
  ;; Uses a real ^:unsynchronized-mutable field with set! while binding a local
  ;; snapshot for the body so nested delays/closures never close over a mutable field.
  (let [rng (:rng S) names (:names b) fresh #(fresh! rng names :var)
        T (fresh! rng names :type) ref [(:ns b) T]
        [total-fld total-val step x this k nf] (repeatedly 7 fresh)
        [kt ks] [(fresh) (fresh)]
        body (int-body S b :impl (between rng 1 3) :scope {:int [total-val step x]} :max-loops 0 :budget (between rng 4 10))
        y symbol]
    (swap! (:W S) assoc-in [:types ref] {:total total-val :step step :kt kt :ks ks :x x :body body})
    (emit! b (L 'deftype (y T) [(raw (str "^:unsynchronized-mutable " total-fld)) (y step)]
                (C (rc-of S b) "Accumulator")
                (L 'advance [(y this) (y x)]
                   (L 'set! (y total-fld) (L 'let (bvec [[(y total-val) (y total-fld)]]) (rf (rc-of S b) body)))
                   (y this))
                (L 'acc-count '[_] (y total-fld))
                (L 'read-acc ['_ (y k) (y nf)] (L 'case (y k) (keyword kt) (y total-fld) (keyword ks) (y step) (y nf)))))
    ref))

(defn extension-class [tag]
  ({:number 'Number :string 'String :default 'Object} tag))

(defn defmethod-form [rc mm tag a b body]
  (L 'defmethod (gref rc mm) (if (= tag "default") :default (tagf rc tag))
     ['_ (symbol a) (symbol b)] (rf rc body)))

(defn protocol-form [rc proto style targets impls-map]
  (case style
    :extend-type-builtin
    (let [tg (first targets)]
      (apply list 'extend-type (extension-class tg) (gref rc proto) (method-forms rc (impls-map tg) true)))
    :extend-type-record
    (let [R (first targets)]
      (apply list 'extend-type (symbol (str/join "." R)) (gref rc proto) (method-forms rc (impls-map R) true)))
    :extend-protocol
    (apply list 'extend-protocol (gref rc proto)
           (mapcat (fn [tg] (cons (extension-class tg) (method-forms rc (impls-map tg) true))) targets))))

(defn multi! [S b]
  (let [rng (:rng S) names (:names b) mm (fresh! rng names :var) ref [(:ns b) mm]
        tags (vec (repeatedly (between rng 2 4) #(str (:ns b) "/" (fresh! rng names :var))))
        parents (into {} (for [i (range 1 (count tags)) :when (chance rng 0.5)] [(tags i) (tags (rint rng i))]))
        dispatch (fresh! rng names :var)]
    (swap! (:W S) #(-> % (assoc-in [:mm-tags ref] tags) (update :parents merge parents)))
    (let [with-methods (conj (sample rng (between rng 1 (count tags)) tags) "default")
          methods (into {} (for [tag with-methods]
                             (let [a (fresh! rng names :var) bb (fresh! rng names :var)]
                               [tag {:a a :b bb :body (int-body S b :impl (between rng 1 3) :scope {:int [a bb]} :budget (between rng 4 12))}])))
          rc (rc-of S b)]
      (swap! (:W S) assoc-in [:methods ref] methods)
      (let [wrap-p (get-in (:profile S) [:macro :def-wrap-p] 0.4)]
        (emit! b (cond
                   (direct? S) (L 'defmulti (symbol mm) (C rc "dispatch-key"))
                   (and (:macs b) (chance rng wrap-p)) (L (gref rc (get-in b [:macs :defdispatch])) (symbol mm))
                   :else (L 'defmulti (symbol mm) (L 'fn [(symbol dispatch) '_ '_] (symbol dispatch))))))
      (doseq [[c p] (sort parents)] (emit! b (L 'derive (tagf rc c) (tagf rc p))))
      (doseq [tag with-methods :let [m (methods tag)]]
        (emit! b (defmethod-form rc ref tag (:a m) (:b m) (:body m)))
        (record-watch-site! S :defmethods
                            {:kind :defmethod :ns (:ns b) :path (ns-path (:ns b))
                             :mm ref :tag tag :alias (:alias (:rc b)) :form-str (peek @(:forms b))})))
    ref))

(defn extend-deps! [S b dep-infos own-protos]
  (let [rng (:rng S) names (:names b)
        p (:profile S)
        proto-ext-p (get-in p [:proto :extend-p] 0.3)
        multi-ext-p (get-in p [:multi :extend-p] 0.4)]
    (when (pos? proto-ext-p)
      (doseq [P (mapcat :protos dep-infos) :when (chance rng proto-ext-p)]
        (let [W @(:W S)
              free (filterv #(not (contains? (:impls W) [P %])) [:number :string :default])]
          (when (seq free)
            (let [targets (sample rng (between rng 1 (min 2 (count free))) free)
                  impls (vec (for [tg targets]
                               [tg (impl-methods! S b P (case tg :number :int :string :str nil) {})]))]
              (swap! (:W S) (fn [W] (reduce (fn [W [tg ms]] (assoc-in W [:impls [P tg]] {:inline false :methods ms})) W impls)))
              (let [rc (rc-of S b)
                    style (if (and (= 1 (count impls)) (chance rng 0.5)) :extend-type-builtin :extend-protocol)
                    impls-map (into {} impls)]
                (emit! b (protocol-form rc P style targets impls-map))
                (record-watch-site! S :protocols
                                    {:kind :protocol :ns (:ns b) :path (ns-path (:ns b))
                                     :proto P :style style :targets targets
                                     :alias (:alias (:rc b)) :form-str (peek @(:forms b))}))))))
      (doseq [R (mapcat :records dep-infos) :when (chance rng proto-ext-p)]
        (let [W @(:W S)
              free (filterv #(not (contains? (:impls W) [% R])) (concat own-protos (mapcat :protos dep-infos)))]
          (when (seq free)
            (let [P (pick rng free) ms (impl-methods! S b P [:rec R] {})]
              (swap! (:W S) assoc-in [:impls [P R]] {:inline false :methods ms})
              (let [rc (rc-of S b)]
                (emit! b (protocol-form rc P :extend-type-record [R] {R ms}))
                (record-watch-site! S :protocols
                                    {:kind :protocol :ns (:ns b) :path (ns-path (:ns b))
                                     :proto P :style :extend-type-record :targets [R]
                                     :alias (:alias (:rc b)) :form-str (peek @(:forms b))})))))))
    (when (pos? multi-ext-p)
      (doseq [mm (mapcat :multis dep-infos) :when (chance rng multi-ext-p)]
        (let [W @(:W S) tags (get-in W [:mm-tags mm])
              missing (filterv #(not (contains? (get-in W [:methods mm]) %)) tags)
              derive? (or (empty? missing) (chance rng 0.5))
              tag (if derive? (str (:ns b) "/" (fresh! rng names :var)) (pick rng missing))
              parent (when derive? (pick rng tags))
              method? (or (not derive?) (chance rng 0.6))]
          (when derive?
            (swap! (:W S) #(-> % (update-in [:mm-tags mm] conj tag) (assoc-in [:parents tag] parent)))
            (emit! b (L 'derive (tagf (rc-of S b) tag) (tagf (rc-of S b) parent))))
          (when method?
            (let [a (fresh! rng names :var) bb (fresh! rng names :var)
                  body (int-body S b :impl (between rng 1 3) :scope {:int [a bb]} :budget (between rng 4 12))]
              (swap! (:W S) assoc-in [:methods mm tag] {:a a :b bb :body body})
              (let [rc (rc-of S b)]
                (emit! b (defmethod-form rc mm tag a bb body))
                (record-watch-site! S :defmethods
                                    {:kind :defmethod :ns (:ns b) :path (ns-path (:ns b))
                                     :mm mm :tag tag :alias (:alias (:rc b)) :form-str (peek @(:forms b))})))))))))

(defn fn-form [rc nm arities & {:keys [private macro waste-arity]}]
  (let [y symbol
        ar-form (fn [{:keys [params rest rv body]}]
                  [(vec (concat (map y params) (when rest ['& (y rest)])))
                   (if rest (L 'let (bvec [[(y rv) (L 'vec (y rest))]]) (rf rc body)) (rf rc body))])
        fs (cond-> (mapv ar-form arities) waste-arity (conj waste-arity))]
    (cond
      macro (apply list (gref rc macro) (y nm) (first fs))
      (= 1 (count fs)) (apply list (if private 'defn- 'defn) (y nm) (first fs))
      :else (apply list (if private 'defn- 'defn) (y nm) (map #(apply list %) fs)))))

(defn helpers! [S b]
  (let [rng (:rng S) names (:names b)
        hs (vec (repeatedly (between rng 2 4) #(fresh! rng names :var)))
        refs (mapv #(vector (:ns b) %) hs)
        params (mapv (fn [_] (vec (repeatedly (between rng 1 2) #(fresh! rng names :var)))) hs)]
    (doseq [i (range (count hs))]
      (swap! (:W S) assoc-in [:fns (refs i)] {:arities [{:params (params i) :body nil}]}))
    (doseq [i (reverse (range (count hs)))]
      (let [body (int-body S b :helper (between rng 2 3) :scope {:int (params i)} :calls (subvec refs (inc i))
                           :call-budget 1 :budget (between rng 6 14))]
        (swap! (:W S) assoc-in [:fns (refs i) :arities 0 :body] body)))
    (let [W @(:W S)
          called (set (for [r refs n (node-seq (get-in W [:fns r])) :when (= :call (:op n))] (:fn n)))
          forward (filterv called (rest refs))]
      (when (seq forward) (emit! b (apply list 'declare (map (comp symbol second) forward))))
      (doseq [r refs] (emit! b (fn-form (rc-of S b) (second r) (get-in W [:fns r :arities]) :private true))))
    refs))

(defn api! [S b helpers]
  (let [rng (:rng S) names (:names b) fresh #(fresh! rng names :var)
        p (:profile S)
        multi-w (if (direct? S) 0 (get-in p [:proto :multi-arity-w] 3))
        var-w (if (direct? S) 0 (get-in p [:proto :variadic-w] 1))
        calc-w (long (Math/round (* 6.0 (get-in p [:macro :def-wrap-p] 0.3))))]
    (vec
     (for [_ (range (between rng 2 4))]
       (let [nm (fresh) ref [(:ns b) nm]
             shape (weighted rng (cond-> [[:single 4]]
                                   (pos? multi-w) (conj [:multi multi-w])
                                   (pos? var-w) (conj [:variadic var-w])
                                   (and (:macs b) (pos? calc-w)) (conj [:calc calc-w])))
             body #(int-body S b :api (between rng 2 4) :scope %1 :calls helpers :call-budget 2 :budget (between rng 10 24))
             arities (case shape
                       (:single :calc) (let [ps (vec (repeatedly (between rng 1 3) fresh))] [{:params ps :body (body {:int ps})}])
                       :multi (let [ps (vec (repeatedly (between rng 1 2) fresh)) extra (fresh)]
                                [{:params ps :body {:op :call :fn ref :args (conj (mapv #(hash-map :op :local :name %) ps) {:op :lit :v (rint rng 997)})}}
                                 {:params (conj ps extra) :body (body {:int (conj ps extra)})}])
                       :variadic (let [ps (vec (repeatedly (between rng 1 2) fresh)) r (fresh) rv (fresh)]
                                   [{:params ps :rest r :rv rv :body (body {:int ps :vec [rv]})}]))
             macro (when (= shape :calc) (get-in b [:macs :defcalc]))
             waste-arity (when (and (= shape :multi) (chance rng 0.5))
                           (let [ps (repeatedly (+ 2 (count (:params (peek arities)))) #(symbol (fresh)))]
                             [(vec ps) (apply marker-form S (marker! S b :arity :arity) ps)]))]
         (swap! (:W S) assoc-in [:fns ref] (cond-> {:arities arities} macro (assoc :macro macro)))
         (emit! b (fn-form (rc-of S b) nm arities :macro macro :waste-arity waste-arity))
         ref)))))

(defn waste-kernel! [S b calls]
  (let [rng (:rng S) nm (fresh! rng (:names b) :var) x (fresh! rng (:names b) :var)
        body (int-body S b :kernel (between rng 3 5) :scope {:int [x]} :calls calls :budget (between rng 15 40))]
    (swap! (:waste-trees S) conj body)
    (emit! b (L 'defn (symbol nm) [(symbol x)] (L 'if (L '= (symbol x) -1) (marker! S b :kernel :kernel) (rf (rc-of S b) body))))))

(defn emit-const-table! [S b n-keys nested?]
  (let [rng (:rng S)
        nm (fresh! rng (:names b) :var)
        ref [(:ns b) nm]
        ks (vec (for [i (range n-keys)] (str "tk" i "-" (raw-word rng))))
        vals-map (into {} (for [k ks] [k (rint rng modulus)]))
        entries (if nested?
                  (mapv (fn [k]
                          [(keyword k)
                           (mapf [[:v (vals-map k)]
                                  [:tags [(keyword (str "t" (rint rng 9))) (keyword (str "g" (rint rng 9)))]]
                                  [:xs [(rint rng 97) (rint rng 97) (rint rng 97) (rint rng 97)]]])])
                        ks)
                  (mapv (fn [k] [(keyword k) (vals-map k)]) ks))]
    (swap! (:W S) assoc-in [:const-tables ref] vals-map)
    (emit! b (L 'def (raw "^:const") (symbol nm) (mapf entries)))
    (record-watch-site! S :const-tables
                        {:kind :const-table :ns (:ns b) :path (ns-path (:ns b))
                         :ref ref :ks ks :nested? nested?})
    {:ref ref :ks ks :nested? nested?}))

(defn worker-api-methods [S]
  (let [jolt-cfg (get-in (:profile S) [:jolt])]
    (if (and jolt-cfg (:enabled? jolt-cfg))
      (let [pool (features/pool-for-level (:level jolt-cfg) (get-in S [:profile :segments]))
            [lo hi] (:methods-per-worker jolt-cfg)
            api-rng (:api-rng S)
            n (min (count pool) (between api-rng lo hi))]
        (vec (take n (shuffled api-rng pool))))
      [])))

(defn- direct-fold [norm x kernels]
  ;; Preserve the rolling hash, with each static function applied exactly once.
  (let [v 'value]
    (L 'let (bvec (cons [v x] (for [f kernels] [v (L norm (L '+ (L '* 31 v) (L f v)))]))) v)))

(defn- pipeline-call [S x runners]
  (if (direct? S) (apply list '-> x runners) (L 'c/pipeline x runners)))

(defn worker! [S idx dep-ids macro-ns target & {:keys [macro-hub facade?]}]
  (let [rng (:rng S) api-rng (:api-rng S) W (:W S) p (:profile S)
        nsname (str "workload." (fresh! rng (:global S) :ns))
        dep-infos (mapv #(nth @(:infos S) %) dep-ids)
        jolt-methods (worker-api-methods S)
        methods (into jolt-methods (features/axis-methods (:segments p)))
        ;; Guarantee each selected operation a live call even in a tiny
        ;; worker. Keep ordinary generated kernels in the mix on large ones.
        period (if (seq (:extensions p)) (max 6 (count methods)) (count methods))
        tmp (atom #{})
        macro-nss (vec (distinct (keep :ns [macro-ns macro-hub])))
        alias-of (cond-> (into (into {common-ns (fresh! rng tmp :var)}
                                     (map (fn [mns] [mns (fresh! rng tmp :var)]) macro-nss))
                               (map (fn [di] [(:ns di) (fresh! rng tmp :var)]) dep-infos))
                   (seq methods) (assoc "workload.api" "api"))
        merged-macs (cond
                      (and macro-hub macro-ns)
                      (merge (:macs macro-ns)
                             (select-keys (:macs macro-hub) [:blend :cond-plus :unroll-chain :macro-tree :def-arity-family]))
                      macro-ns (:macs macro-ns)
                      macro-hub (:macs macro-hub)
                      :else nil)
        b (merge (builder S nsname alias-of)
                 {:tag idx :macs merged-macs :vis (atom nil)
                  :const-tables [] :state-reg nil})
        _ (swap! (:names b) into @tmp)
        b (assoc b :keys (vec (repeatedly (if (>= (get-in p [:data :level]) 2) 16 12)
                                          #(fresh! rng (:names b) :var))))
        y symbol
        proto-on? (get-in p [:proto :enabled?])
        multi-on? (get-in p [:multi :enabled?])
        hub-multi-ref (when (get-in p [:multi :hub-multi?]) [common-ns "dispatch-visit"])]
    (emit! b (L 'ns (y nsname)
                (apply list :require
                       (concat (when-not (numeric? S) ['[clojure.string :as str]])
                               ['[clojure.set :as set]]
                               (when (seq methods) [['workload.api :as 'api]])
                               (map (fn [ns] [(y ns) :as (y (alias-of ns))])
                                    (concat [common-ns] macro-nss (map :ns dep-infos)))))))
    (reset! (:vis b) {:protos (vec (mapcat :protos dep-infos)) :records (vec (mapcat :records dep-infos))
                      :types (vec (mapcat :types dep-infos))
                      :multis (vec (concat (when hub-multi-ref [hub-multi-ref]) (mapcat :multis dep-infos)))
                      :dyns (vec (concat [[common-ns "*knob*"]] (mapcat :dyns dep-infos)))})
    (let [state-reg (when (and (not= 0 (level S :C)) (get-in p [:reload :stateful?]))
                      (let [rnm (fresh! rng (:names b) :var)]
                        (emit! b (L 'defonce (y rnm) (L 'atom 0)))
                        rnm))
          b (if state-reg (assoc b :state-reg state-reg) b)
          const-tables (vec
                        (concat
                         (when (pos? (get-in p [:data :const-table-size]))
                           [(emit-const-table! S b (get-in p [:data :const-table-size]) false)])
                         (when (and (get-in p [:data :giant-table-every])
                                    (zero? (mod idx (get-in p [:data :giant-table-every]))))
                           [(emit-const-table! S b (get-in p [:data :giant-table-keys]) true)])))
          b (if (seq const-tables) (assoc b :const-tables const-tables) b)
          dyn (when (chance rng 0.5)
                (let [v (fresh! rng (:names b) :dyn) ref [nsname v] d (rint rng 997)]
                  (swap! W assoc-in [:dyns ref] d)
                  (emit! b (L 'def (raw "^:dynamic") (y v) d))
                  (swap! (:vis b) update :dyns conj ref)
                  ref))
          own-protos (if proto-on?
                       (let [[lo hi] (get-in p [:proto :protos-range])]
                         (vec (repeatedly (between rng lo hi) #(protocol! S b false))))
                       [])
          waste-proto (when proto-on? (protocol! S b true))
          _ (when (seq own-protos) (swap! (:vis b) update :protos into own-protos))
          visible-protos (:protos @(:vis b))
          records (if (and proto-on? (seq visible-protos))
                    (let [[lo hi] (get-in p [:proto :records-range])
                          max-p (get-in p [:proto :record-max-protos])]
                      (vec (for [i (range (between rng lo hi))]
                             (let [r (record! S b (sample rng (between rng 1 (min max-p (count visible-protos))) visible-protos)
                                              (when (zero? i) waste-proto))]
                               (swap! (:vis b) update :records conj r)
                               r))))
                    [])
          types (if proto-on?
                  (let [dp (get-in p [:proto :deftype-p])
                        dc (get-in p [:proto :deftype-count])]
                    (vec (for [_ (range dc) :when (chance rng dp)]
                           (let [t (deftype! S b)] (swap! (:vis b) update :types conj t) t))))
                  [])
          multi (when (and multi-on? (chance rng (get-in p [:multi :multi-p])))
                  (let [m (multi! S b)] (swap! (:vis b) update :multis conj m) m))
          _ (when (and hub-multi-ref (pos? (get-in p [:multi :hub-multi-arms])))
              (let [arms (get-in p [:multi :hub-multi-arms])
                    rc (rc-of S b)]
                (loop [i 0 prev-tag nil]
                  (when (< i arms)
                    (let [tag (str nsname "/" (fresh! rng (:names b) :var))
                          a (fresh! rng (:names b) :var)
                          bb (fresh! rng (:names b) :var)
                          body (int-body S b :impl (between rng 1 3) :scope {:int [a bb]} :budget (between rng 4 10))]
                      (swap! W #(-> %
                                    (update-in [:mm-tags hub-multi-ref] conj tag)
                                    (assoc-in [:methods hub-multi-ref tag] {:a a :b bb :body body})
                                    (cond-> prev-tag (assoc-in [:parents tag] prev-tag))))
                      (when prev-tag
                        (emit! b (L 'derive (tagf rc tag) (tagf rc prev-tag))))
                      (emit! b (defmethod-form rc hub-multi-ref tag a bb body))
                      (record-watch-site! S :defmethods
                                          {:kind :defmethod :ns nsname :path (ns-path nsname)
                                           :mm hub-multi-ref :tag tag :alias (:alias (:rc b))
                                           :form-str (peek @(:forms b))})
                      (recur (inc i) tag))))))
          _ (extend-deps! S b dep-infos own-protos)
          _ (when waste-proto
              (let [wm (first (get-in @W [:protocols waste-proto :methods]))
                    ps (repeatedly (first (:arities wm)) #(y (fresh! rng (:names b) :var)))
                    this (y (fresh! rng (:names b) :var))]
                (emit! b (L 'extend-protocol (y (second waste-proto)) (extension-class :string)
                            (L (y (:name wm)) (vec (cons this ps)) (marker-form S (marker! S b :ext :extension) this))))))
          helpers (helpers! S b)
          api (api! S b helpers)
          arity-fams (if (and (not (direct? S)) (get-in p [:macro :heavy-macros?]) (get-in b [:macs :def-arity-family]))
                       (let [af-mac (get-in b [:macs :def-arity-family])
                             msalt (get-in @W [:macros af-mac :salt])]
                         (vec (for [_ (range (between rng 1 2))]
                                (let [nm (fresh! rng (:names b) :var)
                                      s0 (between rng 1 991)
                                      ref [nsname nm]]
                                  (swap! W assoc-in [:fns ref] {:arity-family true :salt (+ s0 msalt) :mac af-mac :s0 s0})
                                  (emit! b (L (gref (:rc b) af-mac) (y nm) s0))
                                  ref))))
                       [])
          alias-count (if facade? (min 8 (count (mapcat :api dep-infos))) (rint rng 3))
          aliases (vec (for [_ (range alias-count) :let [deps-api (vec (mapcat :api dep-infos))] :when (seq deps-api)]
                         (let [a (fresh! rng (:names b) :var) tgt (pick rng deps-api)]
                           (swap! W assoc-in [:aliases [nsname a]] tgt)
                           (emit! b (L 'def (y a) (gref (:rc b) tgt)))
                           [nsname a])))
          calls (vec (concat api arity-fams helpers aliases (mapcat :api dep-infos)))
          defcalc-p (* 0.5 (get-in p [:macro :def-wrap-p]))
          min-ks (max 2 (count methods))
          kernels (loop [ks []]
                    (if (and (>= (count ks) min-ks) (>= (+ @(:lines b) 40) target))
                      ks
                      (let [nm (fresh! rng (:names b) :var) x (fresh! rng (:names b) :var) ref [nsname nm]
                            macro (when (and (:macs b) (chance rng defcalc-p)) (get-in b [:macs :defcalc]))
                            expr (int-body S b :kernel (between rng 3 5) :scope {:int [x]} :calls calls :budget (between rng 18 45))
                            body (if-let [method (when (seq methods) (get methods (mod (count ks) period)))]
                                   {:op :api-call :method method
                                    :input x :x expr :salt (between api-rng 1 997)}
                                   expr)]
                        (swap! W assoc-in [:fns ref] (cond-> {:arities [{:params [x] :body body}]} macro (assoc :macro macro)))
                        (emit! b (fn-form (rc-of S b) nm [{:params [x] :body body}] :macro macro))
                        (record-watch-site! S :kernels
                                            {:kind :kernel :ns nsname :path (ns-path nsname)
                                             :ref ref :fn-name nm :param x :macro macro
                                             :alias (:alias (:rc b)) :form-str (peek @(:forms b))})
                        (when (= 2 (mod (count ks) 3)) (waste-kernel! S b calls))
                        (recur (conj ks ref)))))
          _ (let [x (y (fresh! rng (:names b) :var))
                  fns (mapv (comp y second) kernels)]
              (emit! b (L 'defn 'run [x]
                          (if (direct? S)
                            (direct-fold (C (:rc b) "norm") x fns)
                            (L (C (:rc b) "fold") x fns)))))
          ;; Unused code retained in namespace for realistic load/compile cost.
          tbl (fresh! rng (:names b) :var)
          _ (emit! b (L 'def (y tbl) (mapf [[:marker (marker! S b :table :helper)] [:rows [[1 2 3] [4 5 (rint rng 997)]]]])))
          _ (let [x (y (fresh! rng (:names b) :var))]
              (emit! b (L 'defn (y (fresh! rng (:names b) :var)) [x] (marker-form S (marker! S b :helper :helper) (if (direct? S) (L 'get (y tbl) :rows) (L :rows (y tbl))) x))))
          _ (when proto-on?
              (let [R (fresh! rng (:names b) :type) f (y (fresh! rng (:names b) :var)) z (y (fresh! rng (:names b) :var))]
                (emit! b (L 'defrecord (y R) [f] (C (:rc b) "CallableRecord")
                            (L 'call-record ['_ z] (marker-form S (marker! S b :record :record) f z))))))
          wo (let [nm (fresh! rng (:names b) :var) x (fresh! rng (:names b) :var)
                   body (int-body S b :kernel (between rng 2 4) :scope {:int [x]} :calls calls :budget (between rng 10 25))]
               (swap! (:waste-trees S) conj body)
               (emit! b (L 'defn (y nm) [(y x)] (L 'if (L '= (y x) -1) (marker! S b :wasteonly :waste-only) (rf (rc-of S b) body))))
               nm)
          chain (let [nm (fresh! rng (:names b) :var) x (y (fresh! rng (:names b) :var))
                      [fref ar] (let [f (pick rng api)] [f (first (fn-arities @W f))])
                      dep-chain (some->> (seq (keep :chain dep-infos)) (pick rng))]
                  (emit! b (L 'defn (y nm) [x]
                              (apply marker-form S (marker! S b :chain :chain) (L (y wo) x)
                                     (concat (when dep-chain [(L (gref (:rc b) dep-chain) x)])
                                             [(apply list (gref (:rc b) fref) (repeat (:n ar) x))]))))
                  [nsname nm])
          _ (when multi-on?
              (when-let [mm (some->> (seq (concat (when multi [multi]) (mapcat :multis dep-infos))) (pick rng))]
                (let [tag (str nsname "/" (fresh! rng (:names b) :var)) a (y (fresh! rng (:names b) :var))]
                  (emit! b (L 'defmethod (gref (:rc b) mm) (tagf (:rc b) tag) ['_ a '_] (marker-form S (marker! S b :method :defmethod) a))))))]
      (swap! W update :workers conj (cond-> {:ns nsname :kernels kernels}
                                      (seq methods) (assoc :api-methods methods)))
      (swap! (:infos S) conj {:ns nsname :protos own-protos :records records :types types
                              :multis (if multi [multi] []) :dyns (if dyn [dyn] []) :api api :chain chain
                              :deps dep-ids :first-kernel (second (first kernels))})
      (file-entry-of b :worker))))

;;; Macro namespaces (standard Clojure .clj loaded via :require).

(def macro-kinds [:blend :twice :chain :argc :or-local :sum-all :doubled :defcalc :defproto :defshape :defdispatch])
(def extra-macro-kinds [:cond-plus :unroll-chain])
(def heavy-macro-kinds [:macro-tree :def-arity-family])

(defn render-macro-source
  [{:keys [ns nm salt k extra? heavy? proto-on? multi-on? m1 m2]}]
  (str
   "(ns " ns ")\n\n"
   "(defn " (nm :wrap) " [form]\n  (list 'workload.common/norm form))\n\n"
   "(defmacro " (nm :blend) " [[a b] k]\n  `(workload.common/norm (+ ~a (* ~b ~k) " salt ")))\n\n"
   "(defmacro " (nm :twice) " [expr]\n  `(let [v# ~expr]\n     (workload.common/norm (+ v# v# " salt "))))\n\n"
   "(defmacro " (nm :chain) " [x & steps]\n  (if (seq steps)\n"
   "    `(" (nm :chain) " (workload.common/norm (+ (* ~x " k ") ~(first steps))) ~@(rest steps))\n    x))\n\n"
   "(defmacro " (nm :argc) " [& _]\n  (+ " salt " (count &form)))\n\n"
   "(defmacro " (nm :or-local) " [sym fallback]\n  (if (contains? &env sym) sym fallback))\n\n"
   "(defmacro " (nm :sum-all) " [& xs]\n  `(workload.common/norm (+ ~@(map (fn [x] `(* " k " ~x)) xs))))\n\n"
   "(defmacro " (nm :doubled) " [[sym init] & body]\n  `(let [~sym (workload.common/norm (* 2 ~init))]\n     ~@body))\n\n"
   "(defmacro " (nm :defcalc) " [name args & body]\n  `(defn ~name ~args ~(" (nm :wrap) " `(+ " salt " (do ~@body)))))\n\n"
   (when proto-on?
     (str
      "(defmacro " (nm :defproto) " [pname & sigs]\n  `(defprotocol ~pname ~@sigs))\n\n"
      "(defmacro " (nm :defshape) " [rname fields & impls]\n  `(defrecord ~rname ~fields ~@impls))\n\n"))
   (when multi-on?
     (str
      "(defmacro " (nm :defdispatch) " [mname]\n  `(defmulti ~mname (fn [tag# & _#] tag#)))\n\n"))
   (when extra?
     (str
      "(defmacro " (nm :cond-plus) " [a b kk fallback]\n"
      "  `(let [x# (workload.common/norm ~a)\n"
      "         y# (workload.common/norm ~b)]\n"
      "     (if (even? x#)\n"
      "       (workload.common/norm (+ x# (* y# ~kk) " salt "))\n"
      "       (if (pos? y#)\n"
      "         (workload.common/norm (+ (* x# 3) y# " salt "))\n"
      "         (workload.common/norm (+ ~fallback " salt "))))))\n\n"
      "(defmacro " (nm :unroll-chain) " [x & ks]\n"
      "  (if (seq ks)\n"
      "    `(" (nm :unroll-chain) " (workload.common/norm (+ (* ~x ~(first ks)) " salt ")) ~@(rest ks))\n"
      "    x))\n\n"))
   (when heavy?
     (str
      "(defmacro " (nm :macro-tree) " [depth a b]\n"
      "  (if (<= depth 0)\n"
      "    `(workload.common/norm (+ ~a ~b " salt "))\n"
      "    `(let [a# ~a b# ~b]\n"
      "       (workload.common/norm (+ (" (nm :macro-tree) " ~(dec depth) a# (workload.common/norm (+ b# 1)))\n"
      "                                (" (nm :macro-tree) " ~(dec depth) (workload.common/norm (+ a# 2)) b#))))))\n\n"
      "(defmacro " (nm :def-arity-family) " [fname s0]\n"
      "  `(defn ~fname\n"
      "     ([a#] (workload.common/norm (+ a# ~s0 " salt ")))\n"
      "     ([a# b#] (workload.common/norm (+ (* 3 a#) b# ~s0 " salt ")))\n"
      "     ([a# b# c#] (workload.common/norm (+ (* 5 a#) (* 3 b#) c# ~s0 " salt ")))\n"
      "     ([a# b# c# & more#] (workload.common/norm (+ (* 5 a#) (* 3 b#) c# ~s0 " salt " (reduce workload.common/add 0 more#))))))\n\n"))
   "(defmacro " (nm :unused1) " [x]\n  `(str " (pr-str m1) " ~x))\n\n"
   "(defmacro " (nm :unused2) " [& xs]\n  `(vector " (pr-str m2) " ~@xs))\n"))

(defn macro-ns! [S]
  (let [rng (:rng S) p (:profile S)
        extra? (boolean (get-in p [:macro :extra-macros?]))
        heavy? (boolean (get-in p [:macro :heavy-macros?]))
        proto-on? (boolean (get-in p [:proto :enabled?]))
        multi-on? (boolean (get-in p [:multi :enabled?]))
        kinds (cond-> macro-kinds
                extra? (into extra-macro-kinds)
                heavy? (into heavy-macro-kinds))
        ns (str "workload." (fresh! rng (:global S) :ns)) names (atom #{})
        nm (into {} (for [k (conj kinds :wrap :unused1 :unused2)] [k (fresh! rng names :var)]))
        salt (between rng 1 991) k (between rng 2 31)
        b {:ns ns :tag "M"}
        m1 (marker! S b :macro :macro) m2 (marker! S b :macro :macro)
        info {:ns ns :nm nm :salt salt :k k :extra? extra? :heavy? heavy?
              :proto-on? proto-on? :multi-on? multi-on? :m1 m1 :m2 m2}
        src (render-macro-source info)
        path (ns-path ns)]
    (swap! (:W S) update :macros merge
           (into {} (for [kk kinds] [[ns (nm kk)] {:kind kk :salt salt :k k}])))
    (record-watch-site! S :macros {:kind :macro :ns ns :path path :info info :kinds kinds})
    {:ns ns :macs (into {} (for [kk kinds] [kk [ns (nm kk)]]))
     :file {:path path :role :macro :ns ns :source src}}))

;;; Fixed namespaces.

(defn common-file [S]
  (let [rng (:rng S) p (:profile S) b (assoc (builder S common-ns {}) :tag "C")]
    (emit! b '(ns workload.common))
    (emit! b (L 'def 'modulus modulus))
    (emit! b '(defn norm [x] (mod x modulus)))
    (emit! b (if (direct? S) '(defn add [a b] (norm (+ a b))) '(defn add ([a] a) ([a b] (norm (+ a b))))))
    (when-not (numeric? S)
      (emit! b '(defn clip [s n] (subs s 0 (min n (count s))))))
    (when-not (direct? S)
      (when-not (#{0 1} (level S :T))
        (emit! b '(defn unfold [f x] (lazy-seq (cons x (unfold f (f x)))))))
      (emit! b '(defn pipeline [x fs] (reduce (fn [v f] (f v)) x fs)))
      (emit! b '(defn fold [x fs] (reduce (fn [v f] (norm (+ (* 31 v) (f v)))) x fs))))
    (emit! b (L 'def (raw "^:dynamic") '*knob* 7))
    (when (or (empty? (:extensions p)) (get-in p [:proto :enabled?]))
      (emit! b '(defprotocol CallableRecord (call-record [this x])))
      (emit! b '(defprotocol Accumulator (advance [this x]) (acc-count [this]) (read-acc [this k nf]))))
    (when (and (direct? S) (get-in p [:multi :enabled?]))
      (emit! b '(defn dispatch-key [tag _ _] tag)))
    (when-not (direct? S)
      (emit! b (if (numeric? S)
                 '(defn tree-digest [x]
                    (cond
                      (number? x) (norm x)
                      (vector? x) (reduce (fn [h v] (norm (+ (* 31 h) (tree-digest v)))) (count x) x)
                      (map? x) (reduce (fn [h [_ v]] (norm (+ (* 31 h) 1 (tree-digest v))))
                                       (count x) (sort-by key x))
                      :else 1))
                 '(defn tree-digest [x]
                (cond
                  (number? x) (norm x)
                  (keyword? x) (norm (count (name x)))
                  (string? x) (norm (count x))
                  (vector? x) (reduce (fn [h v] (norm (+ (* 31 h) (tree-digest v)))) (count x) x)
                  (map? x) (reduce (fn [h [k v]] (norm (+ (* 31 h) (tree-digest k) (tree-digest v))))
                                   (count x) (sort-by (comp name key) x))
                  :else 1)))))
    (when (get-in p [:multi :hub-multi?])
      (let [ref [common-ns "dispatch-visit"]]
        (swap! (:W S) #(-> %
                           (assoc-in [:mm-tags ref] [])
                           (assoc-in [:methods ref "default"]
                                     {:a "a" :b "b"
                                      :body {:op :add :xs [{:op :local :name "a"} {:op :local :name "b"} {:op :lit :v 17}]}})))
        (emit! b (if (direct? S)
                   '(defmulti dispatch-visit dispatch-key)
                   '(defmulti dispatch-visit (fn [tag _ _] tag))))
        (emit! b '(defmethod dispatch-visit :default [_ a b] (norm (+ a b 17))))))
    (dotimes [_ 2]
      (let [nm (symbol (fresh! rng (:names b) :var))]
        (emit! b (L 'defn nm '[x] (marker-form S (marker! S b :common :common) (L 'norm 'x))))))
    (file-entry-of b :support)))

(defn side-ns! [S role]
  (let [rng (:rng S) p (:profile S)
        proto-on? (get-in p [:proto :enabled?])
        ns (str "workload." (fresh! rng (:global S) :ns)) c (fresh! rng (atom #{}) :var)
        b (assoc (builder S ns {common-ns c}) :tag (if (= role :idle) "I" "O"))
        cat (if (= role :idle) :idle :orphan)
        fresh #(symbol (fresh! rng (:names b) :var))
        [tbl f1 f2 m fld x] (repeatedly 6 fresh)
        P (symbol (fresh! rng (:names b) :type)) R (symbol (fresh! rng (:names b) :type))]
    (emit! b (L 'ns (symbol ns) (L :require [(symbol common-ns) :as (symbol c)])))
    (emit! b (L 'def tbl (mapf [[:marker (marker! S b :table cat)] [:values (vec (repeatedly 5 #(rint rng 997)))]])))
    (when proto-on?
      (emit! b (L 'defprotocol P (L m '[this])))
      (emit! b (L 'defrecord R [fld] P (L m '[_] (marker-form S (marker! S b :record cat) fld)))))
    (emit! b (L 'defn f1 [x] (if (direct? S) (L 'get-in tbl [:values 0])
                                (L 'reduce (symbol c "add") x (L :values tbl)))))
    (emit! b (if proto-on?
               (L 'defn f2 [x] (marker-form S (marker! S b :helper cat) (L f1 x) (L m (L (symbol (str "->" R)) x))))
               (L 'defn f2 [x] (marker-form S (marker! S b :helper cat) (L f1 x)))))
    (file-entry-of b role)))

(defn boot-file [S]
  {:path "src/workload/boot.clj" :role :support :ns "workload.boot"
   :source (if (= 0 (level S :C))
             "(ns workload.boot)\n\n(defonce boot-count 0)\n(def boot-count (inc boot-count))\n"
             "(ns workload.boot)\n\n(defonce boot-count (atom 0))\n(swap! boot-count inc)\n")})

(defn api-file [methods segments]
  (let [[header & body] (features/api-forms methods segments)]
    {:path "src/workload/api.clj" :role :support :ns "workload.api"
     :source (str (str/join "\n\n"
                            (concat [(text header)]
                                    (when (features/dynamic-weight? methods)
                                      ["(def ^:dynamic *weight* 0)"])
                                    (map text body)))
                  "\n")}))

;; The four pipeline answers stay identical to the oracle's sequence model.
;; For T0/T1 or F0 use direct loops throughout. T2 keeps the full lazy first
;; stage but does not use transducers in the other three stages.
(defn- indexed-pipelines [{:keys [seq-cfg xf-cfg agg-cfg mut-cfg mode]}]
  (let [constants (into {} (for [[prefix config] [["s" seq-cfg] ["x" xf-cfg] ["a" agg-cfg] ["m" mut-cfg]]
                                 [k v] config :when (number? v)]
                             [(symbol (str prefix "-" (name k))) v]))
        render #(text (form-walk (fn [x] (get constants x x)) %))
        stages
        '[(defn seq-pipeline [seed-x]
            (let [xs (loop [i 0 out []]
                       (if (= i s-n) out
                           (let [v (c/norm (+ (* i s-a) seed-x))]
                             (recur (inc i) (if (zero? (mod v s-m1)) out
                                                (conj out v (c/add v s-k1)))))))
                  end (min (count xs) (+ s-d1 s-t1))]
              (loop [i s-d1 total 0]
                (if (< i end) (recur (inc i) (c/add total (nth xs i))) total))))
          (defn xf-pipeline [seed-x]
            (let [xs (loop [i 0 out []]
                       (if (= i x-n) out
                           (let [v (c/norm (+ (* i x-a) seed-x))]
                             (if (or (zero? (mod v x-m1)) (zero? (mod v x-m2)))
                               (recur (inc i) out)
                               (let [w (c/norm (+ (* v x-k1) x-k2))]
                                 (recur (inc i) (conj out w (c/add w x-k3))))))))]
              (loop [i 0 prev -1 remaining (* x-p1 x-t1) total 0]
                (if (or (= i (count xs)) (zero? remaining)) total
                    (let [v (nth xs i)]
                      (if (= prev v)
                        (recur (inc i) prev remaining total)
                        (recur (inc i) v (dec remaining) (c/add total v))))))))
          (defn- sum-vector [xs]
            (loop [i 0 total 0]
              (if (< i (count xs)) (recur (inc i) (c/add total (nth xs i))) total)))
          (defn agg-pipeline [seed-x]
            (let [nk (count agg-keys)
                  freqs (loop [i 0 m {}]
                          (if (= i a-n) m
                              (let [v (c/norm (+ (* i a-a) seed-x))
                                    k (nth agg-keys (mod v nk))]
                                (recur (inc i) (if (zero? (mod v a-m1)) m
                                                   (assoc m k (inc (get m k 0))))))))
                  grouped (loop [i 0 m {}]
                            (if (= i a-n) m
                                (let [k (nth agg-keys (mod (+ i seed-x) nk))]
                                  (recur (inc i) (assoc m k (conj (get m k []) i))))))]
              (loop [i 0 total 0]
                (if (= i nk) total
                    (let [k (nth agg-keys i)
                          w (get agg-weights k)
                          vs (get grouped k)
                          v (+ (get freqs k 0) (sum-vector vs) (count vs))]
                      (recur (inc i) (c/add total (* w w v))))))))
          (defn mut-chain [seed-x]
            (let [nk (count mut-keys)
                  v0 (loop [i 0 v []]
                       (if (= i m-n) v (recur (inc i) (conj v (c/norm (+ (* i m-a) seed-x))))))
                  v1 (loop [i 0 v v0]
                       (if (= i m-updates) v
                           (let [idx (mod (+ (* i m-k1) seed-x) m-n)]
                             (recur (inc i) (assoc v idx (c/norm (+ (nth v idx) i m-k2)))))))
                  m0 (loop [i 0 m {}]
                       (if (= i m-updates) m
                           (let [k (nth mut-keys (mod i nk))]
                             (recur (inc i)
                                    (-> m
                                        (assoc k (c/add (get m k 0) (nth v1 (mod i m-n))))
                                        (assoc-in [:buckets k :last] (nth v1 (mod (inc i) m-n))))))))]
              (loop [i 0 total (sum-vector v1)]
                (if (= i nk) total
                    (let [k (nth mut-keys i)]
                      (recur (inc i) (c/norm (+ total (get m0 k 0) (get-in m0 [:buckets k :last] 0)))))))))]]
    (str (str/join "\n\n" (map render (if (= mode :chunked) (rest stages) stages)))
         "\n\n" (text (L 'defn 'run '[x] (direct-fold 'c/norm 'x '[seq-pipeline xf-pipeline agg-pipeline mut-chain])))
         "\n")))

(defn render-pipelines-source [{:keys [seq-cfg xf-cfg agg-cfg mut-cfg mode] :as cfg}]
  (let [{sn :n sa :a sm1 :m1 sk1 :k1 sd1 :d1 st1 :t1 sp1 :p1} seq-cfg
        {xn :n xa :a xm1 :m1 xm2 :m2 xk1 :k1 xk2 :k2 xk3 :k3 xp1 :p1 xt1 :t1} xf-cfg
        {an :n aa :a am1 :m1 akeys :keys} agg-cfg
        {mn :n mupd :updates ma :a mk1 :k1 mk2 :k2 mkeys :keys} mut-cfg
        kw-vec (fn [ks] (str "[" (str/join " " (map #(str ":" %) ks)) "]"))]
    (str
     "(ns workload.pipelines\n"
     "  (:require [workload.common :as c]))\n\n"
     "(def ^:const agg-keys " (kw-vec akeys) ")\n\n"
     "(def ^:const agg-weights {" (str/join " " (map-indexed (fn [i k] (str ":" k " " (+ 3 (* 2 i)))) akeys)) "})\n\n"
     "(def ^:const mut-keys " (kw-vec mkeys) ")\n\n"
     (when-not (= mode :indexed)
       (str "(defn seq-pipeline [seed-x]\n"
            "  (->> (range " sn ")\n"
            "       (map (fn [i] (c/norm (+ (* i " sa ") seed-x))))\n"
            "       (filter (fn [v] (not= (mod v " sm1 ") 0)))\n"
            "       (mapcat (fn [v] [v (c/norm (+ v " sk1 "))]))\n"
            "       (drop " sd1 ")\n"
            "       (take " st1 ")\n"
            "       (partition-all " sp1 ")\n"
            "       (map (fn [chunk] (reduce c/add 0 chunk)))\n"
            "       (reduce c/add 0)))\n\n"))
     (if mode
       (indexed-pipelines cfg)
       (str "(defn xf-pipeline [seed-x]\n"
            "  (transduce\n"
            "   (comp (map (fn [i] (c/norm (+ (* i " xa ") seed-x))))\n"
            "         (filter (fn [v] (not= (mod v " xm1 ") 0)))\n"
            "         (keep (fn [v] (when (not= (mod v " xm2 ") 0) (c/norm (+ (* v " xk1 ") " xk2 ")))))\n"
            "         (mapcat (fn [v] [v (c/norm (+ v " xk3 "))]))\n"
            "         (dedupe)\n"
            "         (partition-all " xp1 ")\n"
            "         (map (fn [chunk] (reduce c/add 0 chunk)))\n"
            "         (take " xt1 "))\n"
            "   c/add\n"
            "   0\n"
            "   (range " xn ")))\n\n"
            "(defn agg-pipeline [seed-x]\n"
            "  (let [nk (count agg-keys)\n"
            "        xs (into []\n"
            "                 (comp (map (fn [i] (c/norm (+ (* i " aa ") seed-x))))\n"
            "                       (filter (fn [v] (not= (mod v " am1 ") 0)))\n"
            "                       (map (fn [v] (nth agg-keys (mod v nk)))))\n"
            "                 (range " an "))\n"
            "        freqs (frequencies xs)\n"
            "        grouped (group-by (fn [i] (nth agg-keys (mod (+ i seed-x) nk)))\n"
            "                          (range " an "))\n"
            "        updated (reduce-kv\n"
            "                 (fn [m k vs]\n"
            "                   (let [w (get agg-weights k 1)]\n"
            "                     (-> m\n"
            "                         (assoc k (c/norm (* w (+ (get freqs k 0) (reduce c/add 0 vs)))))\n"
            "                         (update k (fn [v] (c/norm (+ v (* w (count vs)))))))))\n"
            "                 {}\n"
            "                 grouped)]\n"
            "    (reduce-kv (fn [acc k v] (c/add acc (c/norm (* (get agg-weights k 1) v)))) 0 updated)))\n\n"
            "(defn mut-chain [seed-x]\n"
            "  (let [nk (count mut-keys)\n"
            "        v0 (into [] (map (fn [i] (c/norm (+ (* i " ma ") seed-x)))) (range " mn "))\n"
            "        v1 (reduce (fn [v i]\n"
            "                     (let [idx (mod (+ (* i " mk1 ") seed-x) " mn ")]\n"
            "                       (assoc v idx (c/norm (+ (nth v idx) i " mk2 ")))))\n"
            "                   v0\n"
            "                   (range " mupd "))\n"
            "        m0 (reduce (fn [m i]\n"
            "                     (let [k (nth mut-keys (mod i nk))]\n"
            "                       (-> m\n"
            "                           (update k (fnil c/add 0) (nth v1 (mod i " mn ")))\n"
            "                           (assoc-in [:buckets k :last] (nth v1 (mod (inc i) " mn "))))))\n"
            "                   {}\n"
            "                   (range " mupd "))]\n"
            "    (c/add (reduce c/add 0 v1)\n"
            "           (reduce (fn [acc k]\n"
            "                     (c/add acc (c/add (get m0 k 0) (get-in m0 [:buckets k :last] 0))))\n"
            "                   0\n"
            "                   mut-keys))))\n\n"
            "(defn run [x]\n"
            "  (c/fold x [seq-pipeline xf-pipeline agg-pipeline mut-chain]))\n")))))

(defn pipelines-file! [S]
  (let [rng (:rng S)
        mk-keys (fn [prefix n] (vec (for [i (range n)] (str prefix i "-" (raw-word rng)))))
        cfg {:seq-cfg {:n (between rng 1600 2400) :a (between rng 3 37) :m1 (between rng 3 9)
                       :k1 (between rng 7 97) :d1 (between rng 5 25) :t1 (between rng 1400 2200)
                       :p1 (between rng 5 11)}
             :xf-cfg {:n (between rng 1600 2400) :a (between rng 5 41) :m1 (between rng 3 11)
                      :m2 (between rng 5 13) :k1 (between rng 3 29) :k2 (between rng 11 97)
                      :k3 (between rng 7 89) :p1 (between rng 4 9) :t1 (between rng 240 420)}
             :agg-cfg {:n (between rng 900 1400) :a (between rng 3 31) :m1 (between rng 4 11)
                       :keys (mk-keys "ag" 16)}
             :mut-cfg {:n (between rng 900 1400) :updates (between rng 500 800) :a (between rng 5 37)
                       :k1 (between rng 7 43) :k2 (between rng 11 97) :keys (mk-keys "mt" 16)}}
        cfg (cond
              (or (direct? S) (#{0 1} (level S :T))) (assoc cfg :mode :indexed)
              (= 2 (level S :T)) (assoc cfg :mode :chunked)
              :else cfg)]
    (swap! (:W S) assoc :pipelines cfg)
    {:path "src/workload/pipelines.clj" :role :support :ns "workload.pipelines"
     :source (render-pipelines-source cfg)}))

(defn group-file [S gid worker-nss idle]
  (let [b (assoc (builder S (str "workload.g" gid) {}) :tag "G")
        aliases (map-indexed (fn [i ns] [ns (str "n" i)]) worker-nss)]
    (emit! b (L 'ns (symbol (:ns b))
                (apply list :require [(symbol common-ns) :as 'c]
                       (concat (map (fn [[ns a]] [(symbol ns) :as (symbol a)]) aliases)
                               [[(symbol idle) :as 'idle]]))))
    (emit! b (L 'defn 'run '[x] (pipeline-call S 'x (mapv (fn [[_ a]] (symbol a "run")) aliases))))
    (file-entry-of b :group)))

(defn main-file [S groups pipes?]
  (let [p (:profile S)
        boot-guard? (boolean (get-in p [:reload :boot-guard?]))
        b (assoc (builder S "workload.main" {}) :tag "E")
        gs (map #(str "g" %) (range groups))
        worker-runners (mapv #(symbol % "run") gs)
        all-runners (cond-> worker-runners pipes? (conj 'pipes/run))]
    (emit! b (L 'ns 'workload.main
                (apply list :require
                       (concat [[(symbol common-ns) :as 'c]]
                               (when boot-guard? [['workload.boot :as 'boot]])
                               (when pipes? [['workload.pipelines :as 'pipes]])
                               (map #(vector (symbol (str "workload." %)) :as (symbol %)) gs)))))
    (when boot-guard?
      (let [n (if (= 0 (level S :C)) 'boot/boot-count '@boot/boot-count)]
        (emit! b (L 'when-not (L '= 1 n)
                    (L 'throw (L 'ex-info "workload.boot loaded more than once" {:boot-count n}))))))
    (emit! b '(defn arguments [args]
                (when (> (count args) 2)
                  (throw (ex-info "Expected at most INPUT and ITERATIONS" {:args args})))
                (let [input (if (first args) (Long/parseLong (first args)) 1)
                      iterations (if (second args) (Long/parseLong (second args)) 1)]
                  (when-not (and (<= 0 input 1000002) (<= 1 iterations 1000000))
                    (throw (ex-info "INPUT must be 0..1000002; ITERATIONS must be 1..1000000"
                                    {:input input :iterations iterations})))
                  [input iterations])))
    (emit! b (L 'defn 'run-workers '[input iterations]
                (L 'loop '[i 0 v input]
                   (L 'if '(< i iterations)
                      (L 'recur '(inc i) (pipeline-call S '(c/norm (+ v i)) worker-runners))
                      'v))))
    (emit! b (L 'defn 'run-pipelines '[input iterations]
                (if pipes?
                  (L 'loop '[i 0 v input]
                     (L 'if '(< i iterations)
                        (L 'recur '(inc i) '(pipes/run (c/norm (+ v i))))
                        'v))
                  'input)))
    (emit! b (L 'defn 'run '[input iterations]
                (L 'loop '[i 0 v input]
                   (L 'if '(< i iterations)
                      (L 'recur '(inc i) (pipeline-call S '(c/norm (+ v i)) all-runners))
                      'v))))
    (emit! b '(defn -main [& args]
                (let [[input iterations] (arguments args)]
                  (println (run input iterations)))))
    (file-entry-of b :entry)))

(defn pick-worker-deps [rng n profile]
  (let [{:keys [max-deps hub-count hub-p spine-p]} (:graph profile)]
    (if (zero? n)
      []
      (let [hubs (range (min hub-count n))
            chosen-hubs (filterv (fn [_] (chance rng hub-p)) hubs)
            spine (when (and (pos? n) (chance rng spine-p)) [(dec n)])
            pool (if (zero? (:level (:graph profile)))
                   (range (min 2 n))
                   (range n))
            extra-n (max 0 (- (between rng (if (zero? (:level (:graph profile))) 0 1) max-deps)
                              (count chosen-hubs) (count spine)))
            extras (take extra-n (shuffled rng (remove (set (concat chosen-hubs spine)) pool)))]
        (vec (sort (distinct (concat chosen-hubs spine extras))))))))

(defn pick-worker-target [rng n namespace-lines remaining profile total-lines]
  (let [mode (get-in profile [:graph :size-mode])
        base (case mode
               :uniform namespace-lines
               :mild (long (* namespace-lines (+ 0.6 (* 1.0 (.nextDouble rng)))))
               :power-law (let [u (.nextDouble rng)]
                            (cond
                              (< u 0.65) (long (* namespace-lines (+ 0.45 (* 0.30 (.nextDouble rng)))))
                              (< u 0.88) (long (* namespace-lines (+ 1.0 (* 0.60 (.nextDouble rng)))))
                              :else (long (* namespace-lines (+ 2.2 (* 1.4 (.nextDouble rng)))))))
               :monolith (if (< n 2)
                           (min (max 800 (long (/ total-lines 5))) (long (* namespace-lines 4)))
                           (long (* namespace-lines (+ 0.5 (* 0.5 (.nextDouble rng)))))))]
    (max 200 (min (max 200 base) (max 200 remaining)))))

(defn build-reload-plan [S files profile]
  (let [n-steps (get-in profile [:reload :plan-steps])]
    (when (pos? n-steps)
      (let [infos @(:infos S)
            by-ns (into {} (map (fn [f] [(:ns f) f]) files))
            fan-in (reduce (fn [acc {:keys [deps]}]
                             (reduce (fn [m d] (update m d (fnil inc 0))) acc deps))
                           {} infos)
            indexed (map-indexed (fn [i info] (assoc info :idx i :fan-in (get fan-in i 0))) infos)
            leaves (vec (filter #(zero? (:fan-in %)) indexed))
            mids (vec (filter #(<= 1 (:fan-in %) 3) indexed))
            hubs (vec (reverse (sort-by :fan-in indexed)))
            macros (vec (filter #(= :macro (:role %)) files))
            leaf-pool (if (seq leaves) leaves (vec indexed))
            mid-pool (if (seq mids) mids leaf-pool)
            hub-pool (if (seq hubs) hubs leaf-pool)
            body-edit (fn [info k]
                        (let [f (by-ns (:ns info))
                              fn-name (:first-kernel info)
                              src (:source f)
                              needle (str "(defn " fn-name " ")]
                          (if (str/includes? src needle)
                            {:path (:path f) :ns (:ns info) :op :replace :find needle
                             :replace (str ";; reload-body-" k "-r{{ROUND}}\n" needle)}
                            {:path (:path f) :ns (:ns info) :op :append
                             :append (str "\n;; reload-body-" k "-r{{ROUND}}\n")})))
            tiers (take n-steps
                        (cycle (cond-> [:leaf-comment :leaf-body :leaf-new-defn :mid-body :hub-body]
                                 (seq macros) (conj :macro-edit)
                                 (>= n-steps 10) (conj :multi-file :leaf-body :leaf-new-defn :mid-body))))]
        {:hunt-code (:code profile)
         :preset (:preset profile)
         :steps
         (vec
          (map-indexed
           (fn [i tier]
             {:step i :tier tier
              :edits
              (case tier
                :leaf-comment
                (let [info (nth leaf-pool (mod i (count leaf-pool)))]
                  [{:path (:path (by-ns (:ns info))) :ns (:ns info) :op :append
                    :append (str "\n;; leaf-comment-" i "-r{{ROUND}}\n")}])
                :leaf-body
                [(body-edit (nth leaf-pool (mod i (count leaf-pool))) i)]
                :leaf-new-defn
                (let [info (nth leaf-pool (mod i (count leaf-pool)))]
                  [{:path (:path (by-ns (:ns info))) :ns (:ns info) :op :append
                    :append (str "\n(defn reload-extra-" i " [x] (mod (+ x " (inc i) ") 1000003))\n")}])
                :mid-body
                [(body-edit (nth mid-pool (mod i (count mid-pool))) i)]
                :hub-body
                [(body-edit (nth hub-pool (mod i (min 3 (count hub-pool)))) i)]
                :macro-edit
                (let [mf (nth macros (mod i (count macros)))]
                  [{:path (:path mf) :ns (:ns mf) :op :append
                    :append (str "\n;; macro-touch-" i "-r{{ROUND}}\n")}])
                :multi-file
                (vec (for [j (range (min 3 (count leaf-pool)))]
                       (let [info (nth leaf-pool (mod (+ i j) (count leaf-pool)))]
                         {:path (:path (by-ns (:ns info))) :ns (:ns info) :op :append
                          :append (str "\n(defn reload-burst-" i "-" j " [x] x)\n")}))))})
           tiers))}))))

(defn live-trees [model]
  (concat (for [[_ {:keys [arities]}] (:fns model) a arities] (:body a))
          (for [[_ {:keys [methods]}] (:impls model) [_ ars] methods [_ a] ars] (:body a))
          (for [[_ ms] (:methods model) [_ m] ms] (:body m))
          (for [[_ t] (:types model)] (:body t))
          (keep (comp :body :invoke val) (:records model))))

(defn project [{:keys [seed lines namespace-lines profile pipelines watch-steps watch-seed watch-errors]}]
  (let [S (cond-> {:rng (java.util.Random. seed)
                   :api-rng (java.util.Random. (bit-xor seed 0x4a4f4c54))
                   :W (atom (new-world))
                   :global (atom #{"g" "main" "common" "boot" "pipelines" "api"})
                   :profile profile
                   :tables (profile-tables profile)
                   :infos (atom []) :markers (atom []) :marker-id (atom 0) :waste-trees (atom [])}
            (and watch-steps (pos? watch-steps))
            (assoc :watch-sites (atom {:kernels [] :defmethods [] :protocols [] :const-tables [] :macros []})))
        rng (:rng S)
        common (common-file S)
        macro-hub (when (get-in profile [:macro :hub?]) (macro-ns! S))
        pipes (when pipelines (pipelines-file! S))
        init-files (cond-> [common]
                     pipes (conj pipes)
                     macro-hub (conj (:file macro-hub))
                     (get-in profile [:reload :boot-guard?]) (conj (boot-file S)))
        init-lines (reduce + (map #(code-lines (:source %)) init-files))
        macro-enabled? (get-in profile [:macro :enabled?])
        macro-every (get-in profile [:macro :ns-every])]
    (loop [files init-files total init-lines macro nil]
      (let [n (count @(:infos S))
            groups (quot (+ n 15) 16)
            overhead (+ 26 (* 3 n) (* 40 groups))]
        (if (and (pos? n) (>= (+ total overhead) lines))
          (let [ids (partition-all 16 (map :ns @(:infos S)))
                extra (vec (apply concat
                                  (map-indexed (fn [gid nss]
                                                 (let [idle (side-ns! S :idle)]
                                                   [idle (group-file S gid nss (:ns idle)) (side-ns! S :orphan)]))
                                               ids)))
                api-ids (into (sorted-set) (mapcat :api-methods) (:workers @(:W S)))
                files (cond-> (-> files (into extra) (conj (main-file S (count ids) (boolean pipes))))
                        (seq api-ids) (conj (api-file api-ids (:segments profile))))
                reload-plan (build-reload-plan S files profile)
                W @(:W S)
                model (-> W (dissoc :mm-tags) (assoc :format 5 :seed seed :modulus modulus))
                watch-stream (when (and watch-steps (pos? watch-steps))
                               (when-not (find-ns 'generated-project.oracle)
                                 (load-file (str (fs/path kit "oracle.bb"))))
                               (let [exp-fn (ns-resolve 'generated-project.oracle 'expected)]
                                 (wstream/build-watch-stream
                                  {:model model :files files :infos @(:infos S) :sites @(:watch-sites S)
                                   :profile profile :watch-steps watch-steps
                                   :watch-seed (or watch-seed seed) :watch-errors? (boolean watch-errors)}
                                  {:oracle-expected exp-fn :live-trees live-trees :pretty text
                                   :fn-form fn-form :defmethod-form defmethod-form
                                   :protocol-form protocol-form :render-macro-src render-macro-source
                                   :render-pipelines-src render-pipelines-source})))]
            (cond-> {:model model :files files :markers @(:markers S) :waste-trees @(:waste-trees S)}
              reload-plan (assoc :reload-plan reload-plan)
              watch-stream (assoc :watch-stream watch-stream)))
          (let [new-macro (when (and macro-enabled? (zero? (mod n macro-every))) (macro-ns! S))
                macro (when macro-enabled? (or new-macro macro))
                deps (pick-worker-deps rng n profile)
                remaining (- lines total overhead)
                target (pick-worker-target rng n namespace-lines remaining profile lines)
                facade? (boolean (and (get-in profile [:graph :facades?]) (pos? n) (zero? (mod n 10))))
                worker (worker! S n deps macro target :macro-hub macro-hub :facade? facade?)
                added (cond-> [worker] new-macro (conj (:file new-macro)))]
            (recur (into files added)
                   (+ total (reduce + (map #(code-lines (:source %)) added)))
                   macro)))))))

;;; Output & manifest.

(defn write-file! [root path text]
  (let [file (fs/path root path)]
    (fs/create-dirs (fs/parent file))
    (spit (str file) text)))
(defn edn-text [value] (with-out-str (pprint/pprint value)))
(defn sha256 [text]
  (let [digest (java.security.MessageDigest/getInstance "SHA-256")]
    (apply str (map #(format "%02x" %) (.digest digest (.getBytes text "UTF-8"))))))

(defn op-counts [trees]
  (->> (mapcat node-seq trees) (map :op) frequencies (into (sorted-map))))

(defn source-metrics [sources]
  (let [ls (for [s sources l (str/split-lines s) :when (not (str/blank? l))] l)
        normal (set (map #(str/replace (str/triml %) #"[0-9]+" "N") ls))]
    {:code-lines (count ls)
     :distinct-normalized-lines (count normal)
     :distinct-line-ratio (/ (Math/round (* 10000.0 (/ (count normal) (max 1 (count ls))))) 10000.0)
     :top-level-forms (count (filter #(str/starts-with? % "(") ls))
     :bytes (reduce + (map #(count (.getBytes ^String % "UTF-8")) sources))}))

(defn generated-readme [{:keys [seed lines namespace-lines profile]} manifest]
  (str "# Generated Jolt workload (" (:code profile) ")\n\n"
       (prof/describe-profile profile) "\n\n"
       "Seed " seed ", requested " lines " nonblank lines, " namespace-lines " lines/worker.\n"
       "Actual: " (:code-lines manifest) " nonblank lines, " (:bytes manifest) " bytes, "
       (:worker-namespaces manifest) " worker namespaces.\n\n"
       "```sh\n"
       "bb oracle.bb 42 3\n"
       "jolt run measure.clj 42 3 <<< 'run'\n"
       "target/blood-jolt/jolt run measure.clj 42 3 <<< 'run'\n"
       (when (:reload-plan-steps manifest)
         "bb reload-bench.bb --blood /path/to/blood-jolt --chez jolt\n")
       "```\n"))

(defn generate! [{:keys [output] :as options}]
  (let [root (fs/absolutize output)]
    (when (and (fs/exists? root)
               (or (not (fs/directory? root)) (seq (fs/list-dir root))))
      (throw (ex-info "Output directory must be absent or empty; nothing was overwritten" {:output output})))
    (let [{:keys [files model markers waste-trees reload-plan watch-stream]} (project options)
          profile (:profile options)
          sources (map :source files)
          metrics (source-metrics sources)
          api-call-sites (into (sorted-map) (frequencies (keep :method (mapcat node-seq (live-trees model)))))
          manifest (merge
                    {:format 5
                     :hunt-code (:code profile)
                     :profile (select-keys profile [:code :preset :segments])
                     :generator-options (-> (dissoc options :output :profile) (assoc :code (:code profile)))
                     :generator-sha256 (into (sorted-map)
                                             (for [file (cond-> ["generate.bb" "profiles.bb" "features.bb" "oracle.bb" "measure.clj" "watch-stream.bb"]
                                                          (or reload-plan watch-stream) (conj "reload-bench.bb"))
                                                   :when (fs/exists? (fs/file kit file))]
                                               [file (sha256 (slurp (fs/file kit file)))]))
                     :worker-namespaces (count (:workers model))
                     :source-namespaces (count files)
                     :physical-lines (reduce + (map #(count (str/split-lines %)) sources))
                     :operation-counts {:live (op-counts (live-trees model)) :waste (op-counts waste-trees)}
                     :api-call-sites api-call-sites
                     :waste-expectations (into (sorted-map) (frequencies (map :expect markers)))
                     :files (mapv (fn [{:keys [source] :as file}]
                                    (-> file (dissoc :source)
                                        (assoc :sha256 (sha256 source) :code-lines (code-lines source)
                                               :bytes (count (.getBytes ^String source "UTF-8"))))) files)}
                    (when reload-plan {:reload-plan-steps (count (:steps reload-plan))})
                    (when watch-stream {:watch-stream-steps (count (:steps watch-stream))})
                    metrics)]
      (doseq [{:keys [path source]} files] (write-file! root path source))
      (write-file! root "model.edn" (str (pr-str model) "\n"))
      (write-file! root "manifest.edn" (edn-text manifest))
      (doseq [file ["oracle.bb" "measure.clj"]]
        (write-file! root file (slurp (fs/file kit file))))
      (when reload-plan
        (write-file! root "reload-plan.edn" (edn-text reload-plan)))
      (when watch-stream
        (write-file! root "watch-stream.edn" (str (pr-str watch-stream) "\n")))
      (when (and (or reload-plan watch-stream) (fs/exists? (fs/file kit "reload-bench.bb")))
        (write-file! root "reload-bench.bb" (slurp (fs/file kit "reload-bench.bb"))))
      (write-file! root "deps.edn" (edn-text {:paths ["src"]}))
      (write-file! root ".gitignore" ".cpcache/\n.jolt/\n.reload-bench-cache*/\n")
      (write-file! root "README.md" (generated-readme options manifest))
      manifest)))

(defn main [args]
  (try
    (let [options (parse-options args)]
      (cond
        (:help options) (println help)
        (:list-codes options) (println (prof/codes-help))
        :else
        (let [manifest (generate! options)]
          (println (str "Profile: " (prof/describe-profile (:profile options))))
          (println (format "Generated %d nonblank lines (%d physical, %d bytes, %d top-level forms), %d worker namespaces in %s"
                           (:code-lines manifest) (:physical-lines manifest) (:bytes manifest)
                           (:top-level-forms manifest) (:worker-namespaces manifest) (:output options)))
          (println (format "Distinct normalized lines: %d (ratio %s). API calls: %d."
                           (:distinct-normalized-lines manifest) (:distinct-line-ratio manifest)
                           (reduce + 0 (vals (:api-call-sites manifest))))))))
    (catch Exception e
      (binding [*out* *err*] (println (str "generate: " (ex-message e))))
      (System/exit 1))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (main *command-line-args*))
