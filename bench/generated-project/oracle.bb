#!/usr/bin/env bb
;; Adapted from isaksky/light-cljs (MIT License; see LICENSE).
(ns generated-project.oracle
  "Evaluates model.edn without loading or invoking the generated Clojure source."
  (:require [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.set :as set]
            [clojure.string :as str]))

(def modulus 1000003)
(def common-ns "workload.common")
(defn norm [x] (mod x modulus))
(defn add ([a] a) ([a b] (norm (+ a b))))
(def ^:dynamic *model* nil)

;; Record values. Fields and added keys live in one map.
(defrecord Rec [type m])
(defn kount [x] (if (instance? Rec x) (count (:m x)) (count x)))

(defn tree-digest [x numeric?]
  (cond
    (number? x) (norm x)
    (keyword? x) (if numeric? 1 (norm (count (name x))))
    (string? x) (norm (count x))
    (vector? x) (reduce (fn [h v] (norm (+ (* 31 h) (tree-digest v numeric?)))) (count x) x)
    (map? x) (reduce (fn [h [k v]] (norm (+ (* 31 h) (tree-digest k numeric?) (tree-digest v numeric?))))
                     (count x) (sort-by (comp name key) x))
    :else 1))

(declare ev test? call-fn)
(defn lookup [env nm]
  (let [l (:l env)]
    (if (contains? l nm) (l nm) (throw (ex-info "Unbound local in model" {:name nm})))))
(defn bind [env nm v] (assoc-in env [:l nm] v))
(defn invoke [env f & args] (apply f (:d env) args))
(defn field-locals [r] (into {} (map (fn [f] [f (get (:m r) (keyword f))]) (get-in *model* [:records (:type r) :fields]))))

(defn builtin [nm args]
  (case nm
    "norm" (norm (first args))
    "add" (if (= 1 (count args)) (first args) (add (first args) (second args)))))

(defn call-fn [ref args dyn]
  (let [ref (loop [r ref] (if-let [t (get-in *model* [:aliases r])] (recur t) r))]
    (if (= common-ns (first ref))
      (builtin (second ref) args)
      (let [{:keys [arities macro arity-family salt]} (get-in *model* [:fns ref])
            n (count args)]
        (if arity-family
          (case n
            1 (norm (+ (nth args 0) salt))
            2 (norm (+ (* 3 (nth args 0)) (nth args 1) salt))
            3 (norm (+ (* 5 (nth args 0)) (* 3 (nth args 1)) (nth args 2) salt))
            (norm (+ (* 5 (nth args 0)) (* 3 (nth args 1)) (nth args 2) salt
                     (reduce add 0 (drop 3 args)))))
          (let [ar (or (first (filter #(and (not (:rest %)) (= n (count (:params %)))) arities))
                       (first (filter #(and (:rest %) (>= n (count (:params %)))) arities))
                       (throw (ex-info "No arity in model" {:fn ref :args n})))
                fixed (:params ar)
                l (cond-> (zipmap fixed args)
                    (:rest ar) (assoc (:rv ar) (vec (drop (count fixed) args))))
                v (ev (:body ar) {:l l :d dyn})]
            (if macro (norm (+ (get-in *model* [:macros macro :salt]) v)) v)))))))

(defn proto-impl [P recv]
  (let [impls (:impls *model*)
        t (cond (integer? recv) :number (string? recv) :string (instance? Rec recv) (:type recv))]
    (or (and t (get impls [P t])) (get impls [P :default])
        (throw (ex-info "No protocol implementation in model" {:protocol P :receiver recv})))))

(defn call-method [P m recv args env]
  (let [impl (proto-impl P recv)
        {:keys [this params body]} (get-in impl [:methods m (count args)])
        l (cond-> (zipmap params args)
            (:inline impl) (merge (field-locals recv))
            (not= this "_") (assoc this recv))]
    (ev body {:l l :d (:d env)})))

(defn tag-isa? [tag parent]
  (loop [t tag] (cond (nil? t) false (= t parent) true :else (recur (get-in *model* [:parents t])))))

(defn find-method [mm tag]
  (let [ms (get-in *model* [:methods mm])]
    (loop [t tag]
      (cond (nil? t) (ms "default")
            (contains? ms t) (ms t)
            :else (recur (get-in *model* [:parents t]))))))

(defn xf [env [kind a b]]
  (case kind
    :map (let [f (ev a env)] (map #(invoke env f %)))
    :filter (filter #(test? b (bind env a %)))
    :remove (remove #(test? b (bind env a %)))
    :take (take a)
    :drop (drop a)))

(defn test? [t env]
  (let [e #(ev % env)]
    (case (:t t)
      :odd (odd? (e (:x t))) :even (even? (e (:x t))) :lt (< (e (:a t)) (e (:b t)))
      :eq (= (e (:a t)) (e (:b t))) :zmod (zero? (mod (e (:x t)) (:k t))) :pos (pos? (e (:x t)))
      :empty (empty? (e (:v t))) :has (contains? (e (:m t)) (keyword (:k t)))
      :starts (str/starts-with? (e (:s t)) (:p t)) :includes (str/includes? (e (:s t)) (:p t))
      :not (not (test? (:x t) env)) :and (and (test? (:a t) env) (test? (:b t) env))
      :or (or (test? (:a t) env) (test? (:b t) env)) :str= (= (e (:a t)) (e (:b t)))
      :seq (boolean (seq (e (:v t)))))))

(defn macro-of [n] (get-in *model* [:macros (:mac n)]))
(defn sum [xs] (reduce add 0 xs))

;; Reference semantics for the Jolt/JVM method pool (independent of runtime shims).
(defn crc32 [bytes]
  (let [step (fn [crc byte]
               (loop [v (bit-xor crc (bit-and byte 255)) bits 8]
                 (if (zero? bits) v
                     (recur (bit-xor (bit-shift-right v 1) (if (odd? v) 0xedb88320 0))
                            (dec bits)))))]
    (bit-xor 0xffffffff (reduce step 0xffffffff bytes))))

;; The generated programs traverse lazy streams, spawn fibers or build
;; schemas. The reference works only with their ordered numeric inputs.
(defn chunk-sum [x salt]
  (loop [i 0 n 0 prefix 0 total salt]
    (if (= i 96) total
        (let [v (+ x (* i salt))]
          (if (zero? (mod v 5))
            (recur (inc i) n prefix total)
            (let [a (+ prefix (mod v 4093))
                  b (+ a (mod v 4093) salt)]
              (recur (inc i) (+ 2 n) b (+ total a b (* 2 (+ n salt)) 3))))))))

(defn batch-sum [x salt]
  ;; The generated pairs contain exactly two of each distinct value. After
  ;; deduplication, stop at the first full batch over budget or at 11 batches.
  (loop [i 0 n 0 total 0]
    (if (or (= i 96) (= n 55) (and (zero? (mod n 5)) (> total 20000000)))
      total
      (let [v (+ x (* i salt))]
        (if (zero? (mod v 5))
          (recur (inc i) n total)
          (recur (inc i) (inc n) (+ total v)))))))

(defn api-result [method x salt]
  (let [digits (str x) suffix (str salt) digit (str (mod salt 10))
        text-code (fn [s] (reduce (fn [h c] (norm (+ (* 31 h) (int c)))) 0 s))]
    (case method
      ("seq/eager" "seq/indexed" "seq/lazy")
      (reduce + 0 (for [i (range 12) :let [v (+ x (* salt i))] :when (odd? v)] v))
      "seq/chunks" (chunk-sum x salt)
      "seq/transducers" (batch-sum x salt)
      "state/local" (inc (* 3 (+ x salt)))
      ("state/buffers" "state/swarm") (+ (* 12 x) (* 44 salt))
      "text/slice" (+ x (count digits) 1 (count suffix))
      ("text/regex" "text/captures") (+ x x salt 17)
      "text/edn" (+ (* 4 (+ x salt)) 18)
      ("call/lambda" "call/record" "schema/contracts" "schema/walk") (+ x salt)
      "call/compose" (+ (* 6 x) (* 4 salt) 2)
      ;; 12 curried calls and two cache hits. Seven indices are in #{0 2 4} mod 5.
      "call/factory" (+ (* 3 x) (* 49 salt))
      "scope/boundary" (if (zero? (mod x 19)) (+ x salt) x)
      "scope/check" (if (even? x) (+ x salt salt) x)
      ("scope/unwind" "scope/fiber" "scope/escape")
      (+ (* 6 x) 21 (* (if (= method "scope/escape") 13 12) salt))
      ;; id, two quantities, two issues, a three-part path and both error tags.
      "schema/coerce" (+ x salt (inc salt) 2 3 37 13)
      ("jolt/fibers/join" "jolt/continuations/multi-shot") (* 2 (+ x salt))
      ("jolt/fibers/binding" "jolt/fibers/channel" "jolt/continuations/park-escape") (+ x salt)
      "jolt/fibers/throw" (- x salt)
      "jvm/math/abs" (abs (- x salt))
      "jvm/math/min" (min x salt)
      "jvm/math/max" (max x salt)
      "jvm/math/floor-mod" (mod (- salt x) (inc salt))
      "jvm/long/bit-count" (loop [n x ones 0]
                             (if (zero? n) ones (recur (quot n 2) (+ ones (mod n 2)))))
      "jvm/long/parse-long" (+ (* x (reduce * (repeat (count suffix) 10))) salt)
      "jvm/string/length" (+ (count digits) (count suffix))
      "jvm/string/index-of" (or (first (keep-indexed #(when (= (str %2) digit) %1) digits)) -1)
      "jvm/string/last-index-of" (or (last (keep-indexed #(when (= (str %2) digit) %1) digits)) -1)
      "jvm/string/starts-with" (if (= (str (first digits)) digit) 1 0)
      "jvm/string/ends-with" (if (= (str (last digits)) digit) 1 0)
      "jvm/string-builder/reverse" (text-code (reverse (str x salt)))
      "jvm/byte-buffer/get-short" (let [shift (* 8 (- 2 (mod salt 3)))
                                        unsigned (bit-and 65535 (bit-shift-right x shift))]
                                    (if (< unsigned 32768) unsigned (- unsigned 65536)))
      "jvm/byte-buffer/flip" (+ 6 x salt)
      "jvm/array-deque/remove-first" (+ (* 31 salt) x)
      "jvm/array-list/get" (if (even? x) x salt)
      "jvm/duration/to-millis" (+ (* 1000 x) salt)
      "jvm/instant/plus-seconds" (+ x salt)
      ("jvm/uuid/least-significant-bits" "jvm/atomic-long/add-and-get") (- x salt)
      "jvm/crc32/update" (crc32 [x salt])
      ("babashka/fs/file-name" "babashka/fs/extension" "babashka/fs/strip-ext") (text-code (str x "-" salt))
      "babashka/fs/parent" (text-code (str "dir" x))
      "babashka/fs/normalize" (text-code (str "p" x)))))

(defn eval-hiccup [node env]
  (case (:h node)
    :vec (mapv #(eval-hiccup % env) (:items node))
    :map (into {} (map (fn [[k v]] [(keyword k) (eval-hiccup v env)]) (:entries node)))
    :kw (keyword (:k node))
    :str (:s node)
    :bool (:v node)
    :expr (ev (:e node) env)))

(defn ev [n env]
  (let [e #(ev % env)]
    (case (:op n)
      :lit (:v n)
      :local (lookup env (:name n))
      :dyn (let [v (:var n)] (if (contains? (:d env) v) ((:d env) v) (get-in *model* [:dyns v])))
      :add (norm (reduce + (map e (:xs n))))
      :sub (norm (- (e (:a n)) (e (:b n))))
      :mul (norm (* (e (:a n)) (e (:b n))))
      :count (kount (e (:x n)))
      :sum (norm (reduce + 0 (e (:v n))))
      :nth (nth (e (:v n)) (mod (e (:i n)) 6) (:d n))
      :last (or (peek (e (:v n))) (:d n))
      :get (get (e (:m n)) (keyword (:k n)) (:d n))
      :field (get (:m (e (:x n))) (keyword (:f n)))
      :api-call (let [x (add (lookup env (:input n)) (e (:x n)))]
                  (add x (api-result (:method n) x (:salt n))))
      :call (call-fn (:fn n) (mapv e (:args n)) (:d env))
      :invoke (invoke env (e (:f n)) (e (:x n)))
      :invoke2 (invoke env (e (:f n)) (e (:a n)) (e (:b n)))
      :let (ev (:body n) (reduce (fn [env [nm x]] (bind env nm (ev x env))) env (:binds n)))
      :if (if (test? (:test n) env) (e (:then n)) (e (:else n)))
      :cond (or (some (fn [[t x]] (when (test? t env) (e x))) (:clauses n)) (e (:else n)))
      :case (let [i (mod (e (:x n)) (:k n))]
              (if (< i (count (:branches n))) (e (nth (:branches n) i)) (e (:else n))))
      :case-lit (let [i (mod (e (:i n)) (count (:lits n)))]
                  (if (< i (count (:branches n))) (e (nth (:branches n) i)) (e (:else n))))
      :condp (let [x (e (:x n)) f (if (= :lt (:pred n)) < >)]
               (or (some (fn [[t r]] (when (f t x) (e r))) (map vector (:ts n) (:es n))) (e (:else n))))
      :cond-> (norm (reduce (fn [acc {:keys [test f k]}]
                              (if (test? test env) (case f :add (+ acc k) :sub (- acc k) :mul (* acc k)) acc))
                            (e (:x n)) (:steps n)))
      :some-> (let [v (get (e (:m n)) (keyword (:k n)))] (norm (if (nil? v) (:d n) (+ v (:n n)))))
      :if-some (let [v (get (e (:m n)) (keyword (:k n)))]
                 (if (some? v) (ev (:body n) (bind env (:name n) v)) (e (:else n))))
      :when-let (let [v (first (filter #(test? (:test n) (bind env (:p n) %)) (e (:v n))))]
                  (if v (ev (:body n) (bind env (:name n) v)) (:d n)))
      :loop (let [lim (+ 2 (mod (e (:n n)) 5))]
              (loop [i 0 acc (e (:init n))]
                (if (< i lim) (recur (inc i) (ev (:body n) (-> env (bind (:acc n) acc) (bind (:i n) i)))) acc)))
      :letfn (loop [k (mod (e (:n n)) 5) v (e (:init n)) f? true]
               (if (zero? k) v (recur (dec k) (ev (if f? (:b1 n) (:b2 n)) (bind env (:vp n) v)) (not f?))))
      :reduce (reduce (fn [acc x] (ev (:body n) (-> env (bind (:acc n) acc) (bind (:x n) x)))) (e (:init n)) (e (:v n)))
      :reduce-early (reduce (fn [acc x] (if (> acc (:limit n)) (reduced acc) (ev (:body n) (-> env (bind (:acc n) acc) (bind (:x n) x)))))
                            (e (:init n)) (e (:v n)))
      :reduce-kv (reduce-kv (fn [acc k v] (ev (:body n) (-> env (bind (:acc n) acc) (bind (:k n) k) (bind (:val n) v))))
                            (e (:init n)) (into (sorted-map) (e (:m n))))
      :transduce (norm (transduce (apply comp (map #(xf env %) (:steps n))) + (e (:init n)) (e (:v n))))
      :for (sum (for [x (e (:v n)) j (if (:j n) (range (:n n)) [nil])
                      :let [env1 (cond-> (bind env (:x n) x) (:j n) (bind (:j n) j))
                            env2 (bind env1 (:y n) (ev (:ye n) env1))]
                      :when (test? (:test n) env2)]
                  (ev (:body n) env2)))
      :watch (let [xs (e (:v n))]
               (add (reduce (fn [acc x] (ev (:body n) (-> env (bind (:acc n) acc) (bind (:x n) x)))) (e (:init n)) xs)
                    (count xs)))
      :delay (norm (+ (* 2 (e (:e n))) (:k n)))
      :binding (ev (:body n) (assoc-in env [:d (:var n)] (e (:val n))))
      :try (let [res (if (test? (:test n) env)
                       (let [cb (ev (:cbody n) (bind env (:name n) (e (:v n))))]
                         (if (:msglen n) (add cb (count (:msg n))) cb))
                       (e (:then n)))]
             (add res 1))
      :proto (call-method (:p n) (:m n) (e (:recv n)) (mapv e (:args n)) env)
      ;; Object extensions also apply to generated records.
      :satisfies (if (let [impls (:impls *model*) P (:p n)]
                       (or (contains? impls [P (:type (e (:recv n)))]) (contains? impls [P :default])))
                   (e (:then n)) (e (:else n)))
      :multi (let [tag (nth (:tags n) (mod (e (:i n)) (count (:tags n))))
                   a (e (:a n)) b (e (:b n))
                   m (find-method (:mm n) tag)]
               (ev (:body m) {:l {(:a m) a (:b m) b} :d (:d env)}))
      :isa (if (tag-isa? (nth (:tags n) (mod (e (:i n)) (count (:tags n)))) (:parent n)) (e (:then n)) (e (:else n)))
      :acc (let [{:keys [total step kt ks x body]} (get-in *model* [:types (:t n)])
                 s (e (:b n))
                 final (reduce (fn [t v] (ev body {:l {total t step s x v} :d (:d env)})) (e (:a n)) (e (:v n)))
                 key-value #(cond (= % kt) final (= % ks) s :else %2)]
             (case (:proj n)
               :count final
               :total final
               :step s
               :missing (key-value (:mk n) (:d n))))
      :rinvoke (let [r (e (:r n)) {:keys [p body]} (get-in *model* [:records (:type r) :invoke])]
                 (ev body {:l (assoc (field-locals r) p (e (:x n))) :d (:d env)}))
      :index-of (or (str/index-of (e (:s n)) (:sub n)) (:d n))
      :compare (let [order (compare (e (:a n)) (e (:b n)))]
                 (cond (neg? order) 1 (pos? order) 3 :else 2))
      :blend (let [{:keys [salt]} (macro-of n)] (norm (+ (e (:a n)) (* (e (:b n)) (:k n)) salt)))
      :twice (norm (+ (* 2 (e (:e n))) (:salt (macro-of n))))
      :chain (let [{:keys [k]} (macro-of n)] (reduce (fn [v s] (norm (+ (* v k) (e s)))) (e (:x n)) (:steps n)))
      :argc (+ (:salt (macro-of n)) 1 (count (:syms n)))
      :or-local (if (:local n) (lookup env (:sym n)) (:fallback n))
      :sum-all (let [{:keys [k]} (macro-of n)] (norm (reduce + (map #(* k (e %)) (:xs n)))))
      :doubled (ev (:body n) (bind env (:name n) (norm (* 2 (e (:init n))))))
      :meta (norm (+ (count (e (:v n))) (:tag n)))
      :set (let [v (e (:v n)) a (e (:a n)) b (e (:b n))] (sum (disj (conj (set v) a) b)))
      :setop (count ((case (:kind n) :union set/union :intersection set/intersection :difference set/difference)
                     (set (e (:v n))) (set (e (:w n)))))
      :dvec (let [v (e (:v n))
                  env1 (-> env (bind (:p n) (or (nth v 0 nil) (:d1 n))) (bind (:q n) (or (nth v 1 nil) (:d2 n))))]
              (add (ev (:body n) env1) (count (drop 2 v))))
      :dmap (let [m (e (:m n))
                  env1 (reduce (fn [env [nm k d]] (bind env nm (get m (keyword k) d))) env (:pairs n))
                  b (ev (:body n) env1)]
              (if (:as n) (norm (+ b (count m))) b))
      ;; vectors
      :vlit (mapv e (:xs n))
      :vrange (vec (range (:n n)))
      :vmap (let [f (e (:f n))] (mapv #(invoke env f %) (e (:v n))))
      :vfor (mapv #(ev (:body n) (bind env (:x n) %)) (e (:v n)))
      :vfilter (filterv #(test? (:test n) (bind env (:p n) %)) (e (:v n)))
      :vconj (into (e (:v n)) (map e (:xs n)))
      :vassoc (let [v (e (:v n)) i (e (:i n)) x (e (:x n))] (if (seq v) (assoc v (mod i (count v)) x) [x]))
      :vtake (vec (take (:n n) (e (:v n))))
      :vdrop (vec (drop (:n n) (e (:v n))))
      :vsort (let [v (e (:v n))]
               (case (:kind n)
                 :asc (vec (sort v))
                 :desc (vec (sort > v))
                 :by (let [f (e (:f n))] (vec (sort-by #(invoke env f %) v)))
                 :by-desc (let [f (e (:f n))] (vec (sort-by #(invoke env f %) > v)))))
      :vmapcat (vec (take 32 (mapcat (fn [x] (let [env1 (bind env (:p n) x)] [(ev (:a n) env1) (ev (:b n) env1)])) (e (:v n)))))
      :vkeep (vec (keep #(let [env1 (bind env (:p n) %)] (when (test? (:test n) env1) (ev (:body n) env1))) (e (:v n))))
      :vreductions (let [f (e (:f n))] (vec (reductions #(invoke env f %1 %2) (e (:init n)) (e (:v n)))))
      (:viterate :vunfold) (let [f (e (:f n))] (vec (take (:n n) (iterate #(invoke env f %) (e (:x n))))))
      :vdistinct (vec (distinct (e (:v n))))
      :vinterleave (vec (take 32 (interleave (e (:v n)) (e (:w n)))))
      :vpartition (mapv sum (partition-all (:n n) (e (:v n))))
      :vindexed (vec (map-indexed (fn [i x] (norm (+ x (* i (:k n))))) (e (:v n))))
      :vtransient (into (e (:v n)) (map e (:xs n)))
      :vvals (vec (vals (into (sorted-map) (e (:m n)))))
      :vjuxt (let [fs (mapv e (:fs n)) x (e (:x n))] (mapv #(invoke env % x) fs))
      ;; maps
      :mlit (into {} (map (fn [[k x]] [(keyword k) (e x)]) (:entries n)))
      :mzip (zipmap (map keyword (:ks n)) (e (:v n)))
      :massoc (assoc (e (:m n)) (keyword (:k n)) (e (:x n)))
      :mdissoc (dissoc (e (:m n)) (keyword (:k n)))
      :mupdate (let [m (e (:m n)) x (e (:x n))] (update m (keyword (:k n)) #(add (or % 0) x)))
      :mmerge (if (:with n) (merge-with add (e (:a n)) (e (:b n))) (merge (e (:a n)) (e (:b n))))
      :mselect (select-keys (e (:m n)) (map keyword (:ks n)))
      :mfreq (let [ks (:ks n)] (frequencies (map #(keyword (nth ks (mod % (count ks)))) (e (:v n)))))
      :mgroup (let [ks (:ks n)]
                (into {} (map (fn [[k xs]] [k (sum xs)]) (group-by #(keyword (nth ks (mod % (count ks)))) (e (:v n))))))
      :minto (let [ks (:ks n)] (into {} (map (fn [x] [(keyword (nth ks (mod x (count ks)))) x]) (e (:v n)))))
      :mupdate-in (let [k1 (keyword (:k1 n)) m (e (:m n)) x (e (:x n))]
                    (get (update-in {k1 m} [k1 (keyword (:k2 n))] #(add (or % 0) x)) k1))
      :mtransient (assoc (e (:m n)) (keyword (:k n)) (e (:x n)))
      :mrec (:m (e (:r n)))
      ;; strings and keywords
      :slit (:s n)
      :sstr (apply str (map e (:parts n)))
      :sjoin (str/join (:sep n) (map e (:parts n)))
      :sfn ((case (:f n) :upper str/upper-case :lower str/lower-case :cap str/capitalize :rev str/reverse :trim str/trim)
            (e (:s n)))
      :sreplace (str/replace (e (:s n)) (:from n) (:to n))
      :ssubs (let [s (e (:s n))] (subs s 0 (min (:n n) (count s))))
      :sname (name (e (:k n)))
      :klit (keyword (:k n))
      :kpick (keyword (nth (:ks n) (mod (e (:i n)) (count (:ks n)))))
      :kmake (keyword (e (:s n)))
      ;; records
      :rnew (->Rec (:r n) (zipmap (map keyword (get-in *model* [:records (:r n) :fields])) (mapv e (:args n))))
      :rassoc (let [r (e (:x n)) v (e (:v n))] (assoc-in r [:m (keyword (:k n))] v))
      :rupdate (let [r (e (:x n)) v (e (:v n))] (update-in r [:m (keyword (:f n))] #(add % v)))
      ;; function values take the caller's dynamic bindings first
      :lambda (fn [dyn x] (ev (:body n) (-> env (assoc :d dyn) (bind (:p n) x))))
      :lambda2 (fn [dyn a b] (ev (:body n) (-> env (assoc :d dyn) (bind (first (:ps n)) a) (bind (second (:ps n)) b))))
      :fref (fn [dyn & args] (call-fn (:fn n) args dyn))
      :partial (let [a (e (:a n))] (fn [dyn & args] (call-fn (:fn n) (cons a args) dyn)))
      :comp (let [f (e (:f n)) g (e (:g n))] (fn [dyn x] (f dyn (g dyn x))))
      :juxtsum (let [fs (mapv e (:fs n))] (fn [dyn x] (sum (map #(% dyn x) fs))))
      ;; calibrated profile operations
      :bitops (let [a (e (:a n)) b (e (:b n))]
                (norm (bit-xor (bit-and (bit-or a b) (:mask n))
                               (bit-shift-left (bit-and a 1023) (:shift n)))))
      :map-pipe (let [m0 (into {} (map (fn [[k x]] [(keyword k) (e x)]) (:init n)))
                      m1 (reduce (fn [m {:keys [kind k x cond]}]
                                   (if (or (nil? cond) (test? cond env))
                                     (case kind
                                       :assoc (assoc m (keyword k) (e x))
                                       :update (let [v (e x)] (update m (keyword k) #(add (or % 0) v)))
                                       :dissoc (dissoc m (keyword k)))
                                     m))
                                 m0 (:ops n))]
                  (or (get m1 (keyword (:read-k n))) (:d n)))
      :assoc-in-trie (let [p1 (keyword (:p1 n)) p2 (keyword (:p2 n))
                           m (reduce (fn [m [lk lx]] (assoc-in m [p1 p2 (keyword lk)] (e lx)))
                                     {} (:leaves n))]
                       (get-in m [p1 p2 (keyword (:read-k n))] 0))
      :hiccup (tree-digest (eval-hiccup (:tree n) env) (:numeric? n))
      :const-lookup (let [k (nth (:ks n) (mod (e (:i n)) (count (:ks n))))]
                      (get (get-in *model* [:const-tables (:tbl n)]) k (:d n)))
      :dyn-hashmap (let [m (into {} (map (fn [[k x]] [(keyword k) (e x)]) (:entries n)))]
                     (get m (keyword (:read-k n)) 0))
      :reify-call (let [cap-v (e (:cap-e n))
                        arg-vs (mapv e (:args n))
                        env1 (reduce (fn [ev [p v]] (bind ev p v))
                                     (bind env (:cap-nm n) cap-v)
                                     (map vector (:params n) arg-vs))]
                    (ev (:body n) env1))
      :cond-plus (let [salt (:salt (macro-of n))
                       x (norm (e (:a n))) y (norm (e (:b n)))]
                   (cond (even? x) (norm (+ x (* y (:k n)) salt))
                         (pos? y) (norm (+ (* x 3) y salt))
                         :else (norm (+ (e (:fallback n)) salt))))
      :unroll-chain (let [salt (:salt (macro-of n))]
                      (reduce (fn [v kk] (norm (+ (* v kk) salt))) (e (:x n)) (:ks n)))
      :macro-tree (let [salt (:salt (macro-of n))
                        rec (fn rec [d a b]
                              (if (<= d 0)
                                (norm (+ a b salt))
                                (norm (+ (rec (dec d) a (norm (+ b 1)))
                                         (rec (dec d) (norm (+ a 2)) b)))))]
                    (rec (:depth n) (e (:a n)) (e (:b n))))
      :state-bump (norm (+ (add (e (:a n)) (e (:b n))) (:k n)))
      (throw (ex-info "Unknown model operation" {:node n})))))

(defn run-pipelines [x {:keys [seq-cfg xf-cfg agg-cfg mut-cfg]}]
  (let [seq-pipeline
        (fn [seed-x]
          (let [{:keys [n a m1 k1 d1 t1 p1]} seq-cfg]
            (->> (range n)
                 (map (fn [i] (norm (+ (* i a) seed-x))))
                 (filter (fn [v] (not= (mod v m1) 0)))
                 (mapcat (fn [v] [v (norm (+ v k1))]))
                 (drop d1)
                 (take t1)
                 (partition-all p1)
                 (map (fn [chunk] (reduce add 0 chunk)))
                 (reduce add 0))))
        xf-pipeline
        (fn [seed-x]
          (let [{:keys [n a m1 m2 k1 k2 k3 p1 t1]} xf-cfg]
            (transduce
             (comp (map (fn [i] (norm (+ (* i a) seed-x))))
                   (filter (fn [v] (not= (mod v m1) 0)))
                   (keep (fn [v] (when (not= (mod v m2) 0) (norm (+ (* v k1) k2)))))
                   (mapcat (fn [v] [v (norm (+ v k3))]))
                   (dedupe)
                   (partition-all p1)
                   (map (fn [chunk] (reduce add 0 chunk)))
                   (take t1))
             add
             0
             (range n))))
        agg-pipeline
        (fn [seed-x]
          (let [{:keys [n a m1 keys]} agg-cfg
                ks (mapv keyword keys)
                weights (into {} (map-indexed (fn [i k] [k (+ 3 (* 2 i))]) ks))
                nk (count ks)
                xs (into []
                         (comp (map (fn [i] (norm (+ (* i a) seed-x))))
                               (filter (fn [v] (not= (mod v m1) 0)))
                               (map (fn [v] (nth ks (mod v nk)))))
                         (range n))
                freqs (frequencies xs)
                grouped (group-by (fn [i] (nth ks (mod (+ i seed-x) nk)))
                                  (range n))
                updated (reduce-kv
                         (fn [m k vs]
                           (let [w (get weights k 1)]
                             (-> m
                                 (assoc k (norm (* w (+ (get freqs k 0) (reduce add 0 vs)))))
                                 (update k (fn [v] (norm (+ v (* w (count vs)))))))))
                         {}
                         grouped)]
            (reduce-kv (fn [acc k v] (add acc (norm (* (get weights k 1) v)))) 0 updated)))
        mut-chain
        (fn [seed-x]
          (let [{:keys [n updates a k1 k2 keys]} mut-cfg
                ks (mapv keyword keys)
                nk (count ks)
                v0 (into [] (map (fn [i] (norm (+ (* i a) seed-x)))) (range n))
                v1 (reduce (fn [v i]
                             (let [idx (mod (+ (* i k1) seed-x) n)]
                               (assoc v idx (norm (+ (nth v idx) i k2)))))
                           v0
                           (range updates))
                m0 (reduce (fn [m i]
                             (let [k (nth ks (mod i nk))]
                               (-> m
                                   (update k (fnil add 0) (nth v1 (mod i n)))
                                   (assoc-in [:buckets k :last] (nth v1 (mod (inc i) n))))))
                           {}
                           (range updates))]
            (add (reduce add 0 v1)
                 (reduce (fn [acc k]
                           (add acc (add (get m0 k 0) (get-in m0 [:buckets k :last] 0))))
                         0
                         ks))))]
    (reduce (fn [v f] (norm (+ (* 31 v) (f v))))
            x
            [seq-pipeline xf-pipeline agg-pipeline mut-chain])))

(defn run-worker [x {:keys [kernels]}]
  (reduce (fn [v k] (norm (+ (* 31 v) (call-fn k [v] {})))) x kernels))

(defn expected [model input iterations]
  (when-not (and (#{4 5} (:format model)) (seq (:workers model)))
    (throw (ex-info "Unsupported or empty generated-project model" {:format (:format model)})))
  (when-not (and (integer? input) (<= 0 input (dec modulus))
                 (integer? iterations) (<= 1 iterations 1000000))
    (throw (ex-info "INPUT must be 0..1000002; ITERATIONS must be 1..1000000" {})))
  (binding [*model* model]
    (reduce (fn [v iteration]
              (let [v1 (reduce run-worker (norm (+ v iteration)) (:workers model))]
                (if-let [pcfg (:pipelines model)]
                  (run-pipelines v1 pcfg)
                  v1)))
            input (range iterations))))

(defn expected-workers [model input iterations]
  (when-not (and (#{4 5} (:format model)) (seq (:workers model)))
    (throw (ex-info "Unsupported or empty generated-project model" {:format (:format model)})))
  (binding [*model* model]
    (reduce (fn [v iteration] (reduce run-worker (norm (+ v iteration)) (:workers model)))
            input (range iterations))))

(defn expected-pipelines [model input iterations]
  (when-let [pcfg (:pipelines model)]
    (reduce (fn [v iteration] (run-pipelines (norm (+ v iteration)) pcfg))
            input (range iterations))))

(defn main [args]
  (let [[mode rest-args] (case (first args)
                           "--pipelines" [:pipelines (rest args)]
                           "--workers" [:workers (rest args)]
                           [:full args])]
    (when (> (count rest-args) 2)
      (throw (ex-info "Usage: bb oracle.bb [--workers | --pipelines] [INPUT=1 [ITERATIONS=1]]" {})))
    (let [dir (fs/parent (fs/absolutize *file*))
          model (edn/read-string (slurp (fs/file dir "model.edn")))
          input (if (first rest-args) (parse-long (first rest-args)) 1)
          iterations (if (second rest-args) (parse-long (second rest-args)) 1)]
      (println (case mode
                 :pipelines (expected-pipelines model input iterations)
                 :workers (expected-workers model input iterations)
                 :full (expected model input iterations))))))

(when (= (fs/absolutize *file*)
         (some-> (System/getProperty "babashka.file") fs/absolutize))
  (main *command-line-args*))
