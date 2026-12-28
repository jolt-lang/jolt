(ns generated-project.features
  (:require [clojure.string :as str]
            [clojure.walk :as walk]))

;; Jolt-native and JVM/Babashka-shaped runtime operations selectable via the
;; optional J axis (J0..J3). Each form takes a bounded nonnegative integer x
;; and a positive salt, and folds text/bytes deterministically into an integer.
(def calls
  (sorted-map
   "jolt/fibers/join" '(let [child (fib/spawn (fn [] (fib/yield) (+ x salt)))]
                         (+ (fib/join child) (fib/join child)))
   "jolt/fibers/binding" '(binding [*weight* salt]
                            (fib/join (fib/spawn (fn [] (fib/yield) (+ x *weight*)))))
   "jolt/fibers/channel" '(let [ch (async/chan)
                                receiver (fib/spawn (fn [] (+ salt (async/<!! ch))))]
                            (async/>!! ch x)
                            (fib/join receiver))
   "jolt/fibers/throw" '(let [child (fib/spawn (fn [] (throw (ex-info "worker" {:value x}))))]
                         (try (fib/join child) -1
                              (catch clojure.lang.ExceptionInfo e (- (:value (ex-data e)) salt))))
   "jolt/continuations/park-escape"
   '(fib/join (fib/spawn (fn []
                          (let [cleaned (atom 0)
                                v (k/call-cc (fn [escape]
                                               (try (fib/yield) (escape x) -1
                                                    (finally (swap! cleaned + salt)))))]
                            (+ v @cleaned)))))
   "jolt/continuations/multi-shot"
   '(let [saved (atom nil)
          visits (atom 0)
          total (atom 0)
          value (capture (fn [resume] (reset! saved resume) x))]
      (swap! total + value)
      (case (swap! visits inc)
        1 (@saved salt)
        2 (@saved (+ x salt))
        @total))
   "jvm/math/abs" '(Math/abs (long (- x salt)))
   "jvm/math/min" '(Math/min (long x) (long salt))
   "jvm/math/max" '(Math/max (long x) (long salt))
   "jvm/math/floor-mod" '(Math/floorMod (long (- salt x)) (long (inc salt)))
   "jvm/long/bit-count" '(Long/bitCount (long x))
   "jvm/long/parse-long" '(Long/parseLong (str x salt))
   "jvm/string/length" '(.length (str x salt))
   "jvm/string/index-of" '(.indexOf (str x) (str (mod salt 10)))
   "jvm/string/last-index-of" '(.lastIndexOf (str x) (str (mod salt 10)))
   "jvm/string/starts-with" '(if (.startsWith (str x) (str (mod salt 10))) 1 0)
   "jvm/string/ends-with" '(if (.endsWith (str x) (str (mod salt 10))) 1 0)
   "jvm/string-builder/reverse" '(text-code (str (.reverse (.append (StringBuilder. (str x)) (str salt)))))
   "jvm/byte-buffer/get-short" '(let [b (java.nio.ByteBuffer/allocate 4)]
                                  (.putInt b (int x))
                                  (.getShort b (int (mod salt 3))))
   "jvm/byte-buffer/flip" '(let [b (java.nio.ByteBuffer/allocate 8)]
                             (.putInt b (int x))
                             (.putShort b (short salt))
                             (.flip b)
                             (+ (.remaining b) (.getInt b) (.getShort b)))
   "jvm/array-deque/remove-first" '(let [d (java.util.ArrayDeque.)]
                                     (.addLast d x)
                                     (.addFirst d salt)
                                     (+ (* 31 (.removeFirst d)) (.peekLast d)))
   "jvm/array-list/get" '(let [a (java.util.ArrayList.)]
                           (.add a x)
                           (.add a salt)
                           (long (.get a (int (mod x 2)))))
   "jvm/duration/to-millis" '(.toMillis (.plusMillis (java.time.Duration/ofSeconds (long x)) (long salt)))
   "jvm/instant/plus-seconds" '(.getEpochSecond (.plusSeconds (java.time.Instant/ofEpochSecond (long x)) (long salt)))
   "jvm/uuid/least-significant-bits" '(.getLeastSignificantBits (java.util.UUID. (long x) (long (- x salt))))
   "jvm/atomic-long/add-and-get" '(.addAndGet (java.util.concurrent.atomic.AtomicLong. (long x)) (long (- salt)))
   "jvm/crc32/update" '(let [crc (java.util.zip.CRC32.)]
                         (.update crc (int x))
                         (.update crc (int salt))
                         (.getValue crc))
   "babashka/fs/file-name" '(text-code (fs/file-name (str "dir/" x "-" salt)))
   "babashka/fs/parent" '(text-code (str (fs/parent (str "dir" x "/" salt))))
   "babashka/fs/extension" '(text-code (fs/extension (str "file." x "-" salt)))
   "babashka/fs/strip-ext" '(text-code (fs/strip-ext (str x "-" salt ".edn")))
   "babashka/fs/normalize" '(text-code (str (fs/normalize (str "dir" salt "/../p" x))))))

(def all-methods (vec (keys calls)))
(def fiber-methods (filterv #(str/starts-with? % "jolt/") all-methods))
(def jvm-methods (filterv #(str/starts-with? % "jvm/") all-methods))
(def fs-methods (filterv #(str/starts-with? % "babashka/fs/") all-methods))

(defn subtree? [parent leaf]
  (or (= parent leaf) (str/starts-with? leaf (str parent "/"))))

(defn call-name [id] (symbol (str/replace id "/" "-")))

(defn pool-for-level
  "Select Jolt helpers without bypassing explicit restrictions on workers."
  [level & [{:keys [C E F S]}]]
  (let [pool (case level 0 [] 1 all-methods 2 fiber-methods 3 all-methods)]
    (filterv (fn [id]
               (not (or (and (or (= C 0) (= F 0)) (subtree? "jolt" id))
                        (and (= C 0) (= id "jvm/atomic-long/add-and-get"))
                        (and (= F 0) (or (subtree? "babashka/fs" id)
                                         (= id "jvm/string-builder/reverse")))
                        (and (#{0 1} E) (#{"jolt/fibers/binding" "jolt/fibers/throw"
                                           "jolt/continuations/park-escape"} id))
                        (and (= S 0) (or (subtree? "jvm/string" id)
                                         (subtree? "jvm/string-builder" id)
                                         (subtree? "babashka/fs" id)
                                         (#{"jvm/long/parse-long" "jolt/continuations/multi-shot"
                                            "jolt/fibers/throw"} id))))))
             pool)))

;; These run inside live workers. Salt and x come from the seeded model, not
;; the host. The oracle computes the result without executing any of the forms.
(def axis-calls
  {"seq/eager"
   '(let [xs (mapv (fn [i] (+ x (* i salt))) [0 1 2 3 4 5 6 7 8 9 10 11])]
      (reduce + 0 (filterv odd? xs)))
   "seq/indexed"
   '(loop [i 0 total 0]
      (if (= i 12) total
          (let [v (+ x (* i salt))]
            (recur (inc i) (if (odd? v) (+ total v) total)))))
   "seq/lazy"
   '(->> (range 12) (map (fn [i] (+ x (* i salt)))) (filter odd?) (reduce + 0))
   "seq/chunks"
   '(let [ys (for [i (range 96) :let [v (+ x (* i salt))] :when (not= 0 (mod v 5))]
               (mod v 4093))]
      (->> ys
           (mapcat (fn [v] [v (+ v salt)]))
           (reductions + 0)
           (map + (unfold salt))
           (reduce + 0)))
   "seq/transducers"
   '(let [xs (into [] (comp (map (fn [i] (+ x (* salt i))))
                            (filter (fn [v] (not= 0 (mod v 5)))))
                  (range 96))
          pairs (eduction (mapcat (fn [v] [v v])) xs)]
      (transduce (comp (dedupe) (partition-all 5) (map (fn [vs] (reduce + 0 vs))) (take 11))
                 (fn ([a] a)
                     ([a n] (let [v (+ a n)] (if (> v 20000000) (reduced v) v))))
                 0 pairs))

   "state/local"
   '(let [a (atom x) v (volatile! 0) d (delay (vswap! v inc) (swap! a + salt))]
      (+ @d @d @a @v))
   "state/buffers"
   '(let [a (async/chan 4) b (async/chan 4) out (async/chan 8)]
      (dotimes [i 8] (async/>!! (if (even? i) a b) (+ x (* i salt))))
      (dotimes [_ 4]
        (async/>!! out (async/<!! a))
        (async/>!! out (* 2 (async/<!! b))))
      (async/close! a)
      (async/close! b)
      (async/close! out)
      (loop [total 0]
        (if-some [v (async/<!! out)] (recur (+ total v)) total)))
   "state/swarm"
   '(let [a (async/chan 4) b (async/chan 4)
          result (async/go
                   (loop [n 8 total 0]
                     (if (zero? n) total
                         (let [[v port] (async/alts! [a b])]
                           (recur (dec n) (+ total (if (identical? port a) v (* 2 v))))))))
          tasks (loop [i 0 out []]
                  (if (= i 8) out
                      (let [task (fib/spawn
                                  (fn []
                                    (fib/yield)
                                    (async/>!! (if (even? i) a b) (+ x (* i salt)))))]
                        (recur (inc i) (conj out task)))))]
      (dotimes [i 8] (fib/join (nth tasks i)))
      (let [answer (async/<!! result)]
        (async/close! a)
        (async/close! b)
        answer))

   "text/slice"
   '(let [s (str/join "-" [(str x) (str salt)])]
      (+ (count s) (Long/parseLong (subs s 0 (count (str x))))))
   "text/regex"
   '(let [s (str "item-" x ":qty-" salt)
          parts (str/split s (re-pattern ":"))
          tag (keyword (first (str/split (second parts) (re-pattern "-"))))
          digits (re-pattern "[0-9]+")]
      (+ (Long/parseLong (re-find digits s))
         (reduce + 0 (mapv (fn [n] (Long/parseLong n)) (re-seq digits s)))
         (if (and (= tag :qty) (re-matches (re-pattern "item-[0-9]+") (first parts))) 17 0)))
   "text/captures"
   '(let [s (str "item-" x ":qty-" salt)
          parts (str/split s (re-pattern ":"))
          [_ tag n] (re-matches (re-pattern "([a-z]+)-([0-9]+)") (second parts))
          id (Long/parseLong (re-find (re-pattern "[0-9]+") (first parts)))]
      (+ id id (Long/parseLong n) (if (= :qty (keyword tag)) 17 0)))
   "text/edn"
   '(loop [i 0 total 0]
      (if (= i 4) total
          (let [id (+ x i)
                key (keyword (str "item" i))
                row {:id id :lines [[key salt] [:price (+ salt i)]]}
                sb (StringBuilder.)
                _ (.append sb (pr-str row))
                parsed (edn/read-string (str sb))
                tag (name (get-in parsed [:lines 0 0]))
                pat (re-pattern (str "item(" i ")"))
                match (re-matches pat tag)]
            (recur (inc i) (+ total (get parsed :id) (get-in parsed [:lines 1 1])
                              (Long/parseLong (second match)))))))

   "call/lambda"
   '(let [f (fn [m] (+ x (:delta m)))] (f {:delta salt}))
   "call/compose"
   '(let [f (comp inc (partial + salt))
          g (juxt f (partial * 2) dec)
          [a b c] (g x)]
      (+ (combine a) (apply combine b [a c salt])))
   "call/factory"
   '(let [factory (fn [k] (fn [a] (fn [b] (+ (* a k) b))))
          step (memoize ((factory 3) salt))
          m {:seed x :delta salt}
          choices #{0 2 4}]
      (letfn [(walk [i v] (if (zero? i) v (advance (dec i) (step v))))
              (advance [i v] (if (choices (mod i 5))
                               (walk i (+ v (m :delta)))
                               (walk i v)))]
        (+ (walk 12 (m :seed)) (step x) (step x))))
   "call/record"
   '(let [f (->Shift salt)] (f x))

   "scope/boundary"
   '(try (if (zero? (mod x 19)) (throw (ex-info "boundary" {:x x})) x)
         (catch Exception _ (+ x salt)))
   "scope/check"
   '(let [cleaned (volatile! 0)
          result (binding [*weight* salt]
                   (try (if (even? x) (+ x *weight*) (throw (ex-info "odd" {:id x})))
                        (catch clojure.lang.ExceptionInfo e (- (get (ex-data e) :id) *weight*))
                        (finally (vswap! cleaned + *weight*))))]
      (+ result @cleaned *weight*))
   "scope/unwind" '(unwind x salt)
   "scope/fiber"
   '(fib/join (fib/spawn (fn [] (fib/yield) (unwind x salt))))
   "scope/escape"
   '(fib/join
     (fib/spawn
      (fn []
        (let [cleaned (volatile! 0)
              result (k/call-cc (fn [escape]
                                  (try (fib/yield) (escape (unwind x salt))
                                       (finally (vswap! cleaned + salt)))))]
          (+ result @cleaned)))))

   "schema/contracts" '(checked x salt)
   "schema/walk"
   '(let [order {:id x :items [{:qty salt} {:qty (+ salt 1)}]}]
      (+ (if (valid? order-schema order) x 0)
         (if (valid? order-schema (assoc-in order [:items 0 :qty] nil)) 0 salt)))
   "schema/coerce"
   '(let [row {:id (encode-int x) :items [{:qty (encode-int salt)} {:qty (inc salt)}]}
          ok (decode order-schema row [])
          bad (decode order-schema (-> row (assoc :id nil) (assoc-in [:items 1 :qty] :bad)) [])
          issues (get bad :errors)
          qty (get-in issues [:items 1 :qty])]
      (+ (get-in ok [:value :id]) (get-in ok [:value :items 0 :qty]) (get-in ok [:value :items 1 :qty])
         (count issues) (count (get qty :path))
         (if (= [:items 1 :qty] (get qty :path)) 37 0)
         (if (= :int (get-in issues [:id :expected])) 13 0)))})

(defn axis-methods [{:keys [T C S F E V P J]}]
  (let [fibers? (and (not= C 0) (or (= C 3) (and (not= F 0) (pos? J))))
        regex (if (or (= T 0) (= F 0)) "text/captures" "text/regex")]
    (vec (remove nil?
                 [(case T 0 (if (= F 0) "seq/indexed" "seq/eager")
                        1 "seq/lazy" 2 "seq/chunks" 3 "seq/transducers" nil)
                  (case C 1 "state/local" 2 "state/buffers" 3 "state/swarm" nil)
                  (case S 1 "text/slice" 2 regex 3 "text/edn" nil)
                  (when (= S 3) regex)
                  (case F 1 "call/lambda" 2 "call/compose" 3 "call/factory" nil)
                  (when (and (= F 3) (pos? P)) "call/record")
                  (case E 1 "scope/boundary" 2 "scope/check"
                        3 (cond (and fibers? (>= J 2)) "scope/escape"
                                fibers? "scope/fiber"
                                :else "scope/unwind") nil)
                  (case V 1 "schema/contracts" 2 "schema/walk" 3 "schema/coerce" nil)]))))

(def direct-streams
  ;; Explicit streaming with F0 uses named fixed-arity operations. Move
  ;; the seed and step into the source so no callbacks close over them.
  {"seq/lazy"
   '(sum-stream (filter odd? (range x (+ x (* salt 12)) salt)))
   "seq/chunks"
   '(let [ys (for [i (range 96) :let [v (+ x (* i salt))] :when (not= 0 (mod v 5))]
               (mod v 4093))]
      (->> ys (mapcat offset-pair (repeat salt)) (reductions + 0)
           (map + (unfold salt)) sum-stream))
   "seq/transducers"
   '(let [xs (into [] (comp (filter accepted?) (take 96)) (range x (+ x (* 96 salt)) salt))
          pairs (eduction (mapcat duplicate-value) xs)]
      (transduce (comp (dedupe) (partition-all 5) (map sum-stream) (take 11))
                 (completing add-bounded) 0 pairs))})

(defn- scope-form [form {:keys [S C]}]
  ;; E still needs an observable finally effect with concurrency off.
  ;; Keep that counter local to the invocation, and let ex-data carry
  ;; the diagnostics when the profile excludes text.
  (let [substitutions
        (merge (when (= S 0) {"boundary" nil "odd" nil "retry" nil})
               (when (= C 0)
                 '{(volatile! 0) (long-array 1)
                   (clojure.core/deref cleaned) (aget cleaned 0)
                   (vswap! cleaned inc) (aset cleaned 0 (inc (aget cleaned 0)))
                   (vswap! cleaned + *weight*) (aset cleaned 0 (+ (aget cleaned 0) *weight*))}))]
    (if (seq substitutions) (walk/postwalk-replace substitutions form) form)))

(defn axis-helpers [ids segments]
  (let [enabled? (set ids)]
    (concat
     (when (enabled? "seq/chunks")
       '[(defn- unfold [n] (lazy-seq (cons n (unfold (inc n)))))])
     (when (and (= 0 (:F segments)) (some enabled? (keys direct-streams)))
       (concat
        '[(defn- sum-stream [xs]
            (loop [s (seq xs) acc 0]
              (if s (recur (next s) (+ acc (first s))) acc)))]
        (when (enabled? "seq/chunks")
          '[(defn- offset-pair [delta v] [v (+ v delta)])])
        (when (enabled? "seq/transducers")
          '[(defn- accepted? [v] (not= 0 (mod v 5)))
            (defn- duplicate-value [v] [v v])
            (defn- add-bounded [a n]
              (let [v (+ a n)] (if (> v 20000000) (reduced v) v)))])))
     (when (enabled? "call/compose")
       '[(defn- combine ([x] (* 2 x)) ([x y & more] (reduce + (+ x y) more)))])
     (when (enabled? "call/record")
       '[(defrecord Shift [offset] clojure.lang.IFn (invoke [_ v] (+ v offset)))])
     (when (some enabled? ["scope/fiber" "scope/escape" "scope/unwind"])
       [(scope-form
         '(defn- unwind [x salt]
            (let [cleaned (volatile! 0)
                  total (binding [*weight* salt]
                          (loop [i 0 acc 0]
                            (if (= i 6) acc
                                (let [v (try
                                          (try (throw (ex-info "retry" {:id (+ i x)}))
                                               (finally (vswap! cleaned inc)))
                                          (catch clojure.lang.ExceptionInfo e
                                            (+ *weight* (get (ex-data e) :id)))
                                          (finally (vswap! cleaned + *weight*)))]
                                  (recur (inc i) (+ acc v))))))]
              (+ total @cleaned *weight*)))
         segments)])
     (when (enabled? "schema/contracts")
       '[(defn- checked [x salt]
           {:pre [(integer? x) (pos? salt)] :post [(>= % x)]}
           (+ x salt))])
     (when (some enabled? ["schema/walk" "schema/coerce"])
       '[(def order-schema [:map [:id :int] [:items [:vector [:map [:qty :int]]]]])])
     (when (enabled? "schema/walk")
       (if (= 0 (:F segments))
         '[(defn- valid? [schema value]
             (if (= schema :int) (integer? value)
                 (let [fields? (= :map (first schema))]
                   (and (if fields? (map? value) (vector? value))
                        (loop [i 0]
                          (if (= i (if fields? (dec (count schema)) (count value))) true
                              (let [[k sub] (if fields? (nth schema (inc i)) [i (second schema)])]
                                (and (valid? sub (get value k)) (recur (inc i))))))))))]
         '[(defn- valid? [schema value]
             (if (= schema :int) (integer? value)
                 (case (first schema)
                   :map (and (map? value)
                             (every? (fn [[k s]] (valid? s (get value k))) (rest schema)))
                   :vector (and (vector? value)
                                (every? (fn [item] (valid? (second schema) item)) value)))))]))
     (when (enabled? "schema/coerce")
       ;; Use boxed scalars when text processing is off or limited to slicing.
       (if (#{0 1} (:S segments))
         '[(defn- encode-int [x] [x])
           (defn- decode-int [v] (when (and (vector? v) (= 1 (count v)) (integer? (first v))) (first v)))]
         '[(defn- encode-int [x] (str x))
           (defn- decode-int [v]
             (when (and (string? v) (re-matches (re-pattern "[0-9]+") v)) (Long/parseLong v)))]))
     (when (enabled? "schema/coerce")
       '[(defn- issue [schema value path]
           {:value nil :errors {:path path :expected schema :value value}})
         (defn- decode [schema value path]
           (if (= schema :int)
             (if-some [n (if (integer? value) value (decode-int value))]
               {:value n :errors {}} (issue schema value path))
             (let [fields? (= :map (first schema))]
               (if (if fields? (map? value) (vector? value))
                 (loop [i 0 out (if fields? {} []) errors {}]
                   (if (= i (if fields? (dec (count schema)) (count value)))
                     {:value out :errors errors}
                     (let [[k sub] (if fields? (nth schema (inc i)) [i (second schema)])
                           r (decode sub (get value k) (conj path k))
                           errors' (get r :errors)]
                       (recur (inc i) (assoc out k (get r :value))
                              (if (seq errors') (assoc errors k errors') errors)))))
                 (issue schema value path)))))]))))

(defn dynamic-weight? [ids]
  (some #{"jolt/fibers/binding" "scope/check" "scope/unwind" "scope/fiber" "scope/escape"} ids))

(defn api-forms [ids & [segments]]
  (let [ids (vec (sort (set ids)))
        fib? (or (some #(subtree? "jolt/fibers" %) ids)
                 (some #{"state/swarm" "scope/fiber" "scope/escape"} ids))
        chan? (some #{"jolt/fibers/channel" "state/buffers" "state/swarm"} ids)
        cont? (some #{"jolt/continuations/park-escape" "scope/escape"} ids)
        multi? (some #{"jolt/continuations/multi-shot"} ids)
        fs? (some #(subtree? "babashka/fs" %) ids)
        text? (or fs? (some #{"jvm/string-builder/reverse"} ids))
        reqs (cond-> []
               (or fib? cont?) (conj '[jolt.fibers :as fib])
               cont? (conj '[jolt.continuations :as k])
               multi? (conj '[jolt.scheme :as scheme])
               chan? (conj '[clojure.core.async :as async])
               fs? (conj '[babashka.fs :as fs])
               (some #{"text/slice" "text/regex" "text/captures"} ids) (conj '[clojure.string :as str])
               (some #{"text/edn"} ids) (conj '[clojure.edn :as edn]))]
    (concat [(if (seq reqs)
               (list 'ns 'workload.api (apply list :require reqs))
               '(ns workload.api))]
            (when multi?
              ['(def capture (scheme/proc "call/cc"))])
            (when text?
              ['(defn- text-code [s]
                  (reduce (fn [h c] (mod (+ (* h 31) (int c)) 1000003)) 0 s))])
            (axis-helpers ids segments)
            (for [id ids
                  :let [body (or (when (= 0 (:F segments)) (direct-streams id))
                                 (calls id) (axis-calls id))
                        body (if (subtree? "scope" id) (scope-form body segments) body)
                        go-on-fiber? (and (= id "state/swarm") (not= 0 (:E segments)))]]
              (list 'defn (call-name id) '[x salt]
                    (if go-on-fiber? (list 'binding '[async/*go-backend* :fiber] body) body))))))
