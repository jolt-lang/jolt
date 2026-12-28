(ns generated-project.features
  (:require [clojure.string :as str]))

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
  "Select the Jolt/JVM API pool enabled at J-axis level 0..3."
  [level]
  (case level
    0 []
    1 all-methods
    2 fiber-methods
    3 all-methods))

(defn api-forms [ids]
  (let [ids (vec (sort (set ids)))
        fib? (some #(subtree? "jolt/fibers" %) ids)
        chan? (some #{"jolt/fibers/channel"} ids)
        cont? (some #{"jolt/continuations/park-escape"} ids)
        multi? (some #{"jolt/continuations/multi-shot"} ids)
        fs? (some #(subtree? "babashka/fs" %) ids)
        text? (or fs? (some #{"jvm/string-builder/reverse"} ids))
        reqs (cond-> []
               (or fib? cont?) (conj '[jolt.fibers :as fib])
               cont? (conj '[jolt.continuations :as k])
               multi? (conj '[jolt.scheme :as scheme])
               chan? (conj '[clojure.core.async :as async])
               fs? (conj '[babashka.fs :as fs]))]
    (concat [(if (seq reqs)
               (list 'ns 'workload.api (apply list :require reqs))
               '(ns workload.api))]
            (when multi?
              ['(def capture (scheme/proc "call/cc"))])
            (when text?
              ['(defn- text-code [s]
                  (reduce (fn [h c] (mod (+ (* h 31) (int c)) 1000003)) 0 s))])
            (for [id ids]
              (list 'defn (call-name id) '[x salt] (calls id))))))
