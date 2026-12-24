;; The stack depth limit (host/chez/rt.ss jolt-install-stack-limit!), end to
;; end through a built jolt. Run by `make stacklimit`
;; (test/chez/stack-limit-smoke.sh), one process per mode since the limit is
;; read once at startup from JOLT_STACK_LIMIT.
;;
;; Chez grows a stack on the heap without bound, so before the limit a runaway
;; non-tail recursion allocated until the kernel killed the process. The JVM
;; throws java.lang.StackOverflowError at a few thousand frames; jolt throws the
;; same Error, but only past a limit of its own (an eighth of the heap ceiling by
;; default, from 64MB to 1GB), so legitimately deep recursion keeps working.
(ns stack-limit-test
  (:require [clojure.string :as str]))

(defn runaway [x] (inc (runaway x)))
(defn depth [n] (if (zero? n) 0 (inc (depth (dec n)))))

(def failures (atom 0))
(defn check [label ok?]
  (when-not ok?
    (swap! failures inc)
    (println "FAIL" label)))

(defn overflow []
  (try (runaway 1) :returned
       (catch StackOverflowError e e)))

(defn runaway-mode []
  (let [t0 (System/currentTimeMillis)
        e (overflow)]
    (check "runaway recursion throws java.lang.StackOverflowError"
           (= java.lang.StackOverflowError (class e)))
    (check "it is an Error and a VirtualMachineError, not an Exception"
           (and (instance? Error e) (instance? VirtualMachineError e)
                (instance? Throwable e) (not (instance? Exception e))))
    (check "(catch Exception e) does not catch it, (catch Throwable e) does"
           (= :throwable
              (try (try (runaway 1) (catch Exception _ :exception))
                   (catch Throwable _ :throwable))))
    (check "the message names the knob"
           (some-> (ex-message e) (.contains "JOLT_STACK_LIMIT")))
    (check "the trace names the recursing fn"
           (some #(.contains (.getClassName %) "runaway") (.getStackTrace e)))
    (check "a normal call works afterwards" (= 10000 (depth 10000)))
    ;; Each overflow holds about a limit's worth of stack until it unwinds. Ten
    ;; of them, with every throwable KEPT, under a heap ceiling of six limits:
    ;; that only fits if the unwind gives the stack back and a caught
    ;; StackOverflowError does not hold on to the frames it was thrown from.
    (let [kept (vec (repeatedly 10 overflow))]
      (check "ten overflows in a row each throw StackOverflowError"
             (every? #(= java.lang.StackOverflowError (class %)) kept)))
    (check "on another thread: the future's deref raises it"
           (= java.lang.StackOverflowError
              (try @(future (runaway 1)) :returned
                   (catch Throwable t (class (or (.getCause t) t))))))
    (check "and the process still runs deep legitimate recursion"
           (= 100000 (depth 100000)))
    (println "elapsed-ms" (- (System/currentTimeMillis) t0))))

;; Runaways that hold more than their frames: a try's handler and reserved stack,
;; a finally's winder, a binding's frame, a delay's monitor. Each has to meet the
;; stack limit while it is still small beside the heap ceiling (#2408).
(def ^:dynamic *depth* 0)
(defn through-try [x]
  (inc (try (through-try (inc x)) (catch IllegalStateException _ 0))))
(defn through-throws [x]
  (try (throw (ex-info "a" {})) (catch Exception _ nil))
  (inc (try (through-throws (inc x)) (catch IllegalStateException _ 0))))
(defn through-finally [x] (inc (try (through-finally (inc x)) (finally (identity x)))))
(defn through-binding [x] (inc (binding [*depth* x] (through-binding (inc x)))))
(defn through-lazy [x] (first (lazy-seq (cons (inc (through-lazy x)) nil))))
(def self (delay @self))
(defn shapes-mode []
  (doseq [[label f] {"try" #(through-try 0) "throwing try" #(through-throws 0)
                     "finally" #(through-finally 0) "binding" #(through-binding 0)
                     "lazy seq" #(through-lazy 0) "self-deref delay" #(deref self)}]
    (let [t0 (System/currentTimeMillis)
          c (try (f) (catch Throwable e (class e)))]
      (println "shape" label (- (System/currentTimeMillis) t0) "ms")
      (check (str "runaway " label " throws StackOverflowError, got " c)
             (= java.lang.StackOverflowError c)))))

;; Flat data is not recursion: nothing here may use stack by the element. Run with
;; a limit under what 2M elements would take, and a small nursery so that a deep
;; stack meets a collection.
(defn flat-mode []
  (let [n 2000000 v (vec (range n)) s (apply str (repeat n "ab"))]
    (doseq [[label want f] [["apply list" n #(count (apply list v))]
                            ["reading a list" n #(count (read-string (str "(" (.repeat "1 " n) ")")))]
                            ["reading a vector" n #(count (read-string (str "[" (.repeat "1 " n) "]")))]
                            [".repeat" (* 2 n) #(count (.repeat "a," n))]
                            ["apply list*" (+ n 1) #(count (apply list* (conj v [:end])))]
                            ["apply str" (* 2 n) #(count (apply str (repeat n "ab")))]
                            ["str/replace, a string" (* 3 n) #(count (str/replace s "a" "xy"))]
                            ["str/replace, a regex" (* 3 n) #(count (str/replace s #"a" "xy"))]
                            ["str/replace, a fn" (* 3 n) #(count (str/replace s #"a" (fn [_] "xy")))]
                            ["str/join" (dec (* 2 n)) #(count (str/join "," (repeat n "a")))]
                            ["sort" n #(count (sort > v))]
                            ;; http-client's test server: a seq of 8M bytes
                            ["byte-array" n #(count (byte-array (repeat n 65)))]
                            ["long-array" n #(alength (long-array (map identity v)))]
                            ["char-array" n #(count (char-array (repeat n \a)))]
                            ["boolean-array" n #(count (boolean-array (repeat n true)))]
                            ["long-array of a size" n #(count (long-array n (map identity v)))]
                            ["Arrays/toString" (* 3 n) #(count (java.util.Arrays/toString (long-array n)))]
                            ["str of an ArrayList" (* 3 n) #(count (str (java.util.ArrayList. (vec (repeat n 1)))))]
                            ["removeIf" (quot n 2) #(count (doto (java.util.ArrayList. v) (.removeIf odd?)))]]]
      (let [r (try (f) (catch Throwable e (class e)))]
        (check (str label " of " n " elements, got " r) (= want r))))
    ;; each moved the rest of the list, or copied the string so far, per element
    (let [m 200000 al #(java.util.ArrayList. (vec (range m))) t0 (System/currentTimeMillis)]
      (check "addAll in the middle" (= (concat [0] (range m) (range 1 m)) (doto (al) (.addAll 1 (al)))))
      (check "retainAll" (= [1 2] (doto (al) (.retainAll #{2 1}))))
      (check "removeAll" (= (range 2 m) (doto (al) (.removeAll #{0 1}))))
      (check "Collectors/joining"
             (= (str/join "," (range m))
                (.collect (.stream (java.util.ArrayList. (mapv str (range m)))) (java.util.stream.Collectors/joining ","))))
      (let [drain (fn [^java.util.Collection c]
                    (let [it (.iterator c)] (while (.hasNext it) (when (odd? (.next it)) (.remove it))) c))
            linked #(java.util.LinkedList. (vec (range m)))]
        (check "LinkedList, removing through its iterator" (= (range 0 m 2) (drain (linked))))
        (check "LinkedList, adding through its iterator"
               (= (interleave (range m) (repeat m :x))
                  (let [l (linked) it (.listIterator l)] (while (.hasNext it) (.next it) (.add it :x)) l)))
        (check "LinkedList, removeIf" (= (range 0 m 2) (doto (linked) (.removeIf odd?))))
        (check "LinkedList, adding at the front"
               (= (reverse (range m)) (let [l (java.util.LinkedList.)] (dotimes [i m] (.addFirst l i)) l)))
        (check "LinkedBlockingQueue, removing through its iterator"
               (= (range 0 m 2) (seq (drain (java.util.concurrent.LinkedBlockingQueue. (vec (range m))))))))
      (check "clearing a subList" (= [0 (dec m)] (let [l (al)] (.clear (.subList l 1 (dec m))) l)))
      (check "BitSet, a bit at a time"
             (= [m (dec m)] (let [b (java.util.BitSet.)]
                              (dotimes [i m] (.set b i))
                              [(loop [i 0 n 0] (if (neg? i) n (recur (.nextSetBit b (inc i)) (inc n)))) (.previousSetBit b m)])))
      (check "BigInteger from bytes, and its hash"
             (= (.hashCode (BigInteger. (byte-array (repeat m 1))))
                (reduce (fn [h _] (unchecked-int (+ (* 31 h) 0x01010101))) 0 (range (quot m 4)))))
      (let [ms (- (System/currentTimeMillis) t0)]
        (check (str "and all of them in linear time, " ms "ms") (< ms 20000))))
    (check "a long list's cells are what a short one's are"
           (let [l (apply list (range 5000))]
             (and (list? l) (= 5000 (count l)) (= l (range 5000)) (= 4990 (count (drop 10 l))) (list? (rest l)))))))

(def ticks (atom 0))
(defn tick [] (swap! ticks inc))
;; A large literal goes to Chez in rows (literals.clj large-ctor-call), not as one
;; call with an argument for each element (#2433). Run with a limit under what
;; 150k arguments take.
(defn literals-mode []
  (let [n 150000 xs (range n)
        quoted (fn [x] (eval (list 'quote x)))]
    (doseq [[label want f] [["a quoted list" (apply list xs) quoted]
                            ["a quoted vector" (vec xs) quoted]
                            ["a quoted set" (set xs) quoted]
                            ["a quoted map" (zipmap xs xs) quoted]
                            ["a quoted ArrayList" (java.util.ArrayList. (vec xs)) quoted]
                            ["a quoted HashMap" (java.util.HashMap. (zipmap xs xs)) quoted]
                            ["a vector" (vec xs) eval]
                            ["a set" (set xs) eval]
                            ["a map" (zipmap xs xs) eval]]]
      (let [r (try (f want) (catch Throwable e (class e)))]
        (check (str label " of " n " elements") (= want r))))
    ;; both sides of a row's size, and of a row of rows'
    (doseq [n [511 512 513 1024 1025 (inc (* 512 512))]]
      (let [xs (range n) l (apply list xs)]
        (check (str "a quoted list of " n)
               (let [r (quoted l)] (and (list? r) (= n (count r)) (= l r))))
        (check (str "a quoted vector of " n)
               (let [r (quoted (vec xs))] (and (vector? r) (= n (count r)) (= (vec xs) r))))))
    (check "nested, with metadata on the large collection and inside it"
           (let [v (with-meta (mapv #(with-meta [% (str %)] {:i %}) (range 2000)) {:big true})
                 r (quoted v)]
             (and (= v r) (= {:big true} (meta r)) (= {:i 1999} (meta (peek r))))))
    (check "a large list keeps the reader's position, as a small one does"
           (let [pos (fn [n] (meta (load-string (str "(quote (" (str/join " " (range n)) "))"))))]
             (and (:line (pos 1000)) (= (pos 3) (pos 1000)))))
    (doseq [n [512 513 544 545 20000]]
      (check (str n " elements with effects evaluate in order")
             (do (reset! ticks 0)
                 (= (range 1 (inc n)) (eval (vec (repeat n (list `tick))))))))
    (check "a map's keys and values evaluate in order, over a local"
           (do (reset! ticks 0)
               (let [m (eval (list 'let '[k 7]
                                   (into {} (for [i (range 400)] [[i (list `tick)] (list '+ 'k (list `tick))]))))]
                 ;; whichever entry comes first, its value runs right after its key
                 (and (= 400 (count m)) (= 800 @ticks)
                      (every? (fn [[[_ a] b]] (= b (+ 7 (inc a)))) m)))))
    (check "an element that throws stops the ones after it"
           (do (reset! ticks 0)
               (and (= :thrown (try (eval (vec (concat (repeat 600 (list `tick)) ['(throw (ex-info "x" {}))]
                                                       (repeat 600 (list `tick)))))
                                    (catch clojure.lang.ExceptionInfo _ :thrown)))
                    (= 600 @ticks))))
    (check "a duplicate key is still refused"
           (= IllegalArgumentException
              (try (eval (list 'let '[x 1] (into #{'x} (range 600)))) :built
                   (catch Throwable e (class e)))))))

;; Out of heap with the stack holding all of it: the caught Error must not, or the
;; first thing after the catch runs out again.
(defn oom-mode []
  (let [e (try (through-binding 0) (catch Throwable e e))]
    (check (str "with no stack limit it is an OutOfMemoryError, got " (class e))
           (= java.lang.OutOfMemoryError (class e)))
    (check "its trace names the recursing fn"
           (some #(.contains (.getClassName %) "through") (.getStackTrace e)))
    (check "and there is room again with it still held"
           (= 2000000 (count (vec (range 2000000)))))
    (check "the message names the knob" (.contains (ex-message e) "JOLT_MAX_HEAP"))))

(defn -main [mode & _]
  (case mode
    "runaway" (runaway-mode)
    "shapes" (shapes-mode)
    "flat" (flat-mode)
    "literals" (literals-mode)
    "oom" (oom-mode)
    ;; the effective limit: bytes, or nil when disabled
    "limit" (prn (jolt.host/stack-limit))
    ;; the stack limit and the heap ceiling it defaults from (Long/MAX_VALUE: none)
    "limits" (prn [(jolt.host/stack-limit) (.maxMemory (Runtime/getRuntime))])
    ;; 1M frames under whatever limit is in effect
    "deep" (prn (depth 1000000))
    ;; 10M frames (~100MB of stack): over a 16m limit, inside no limit. Well over:
    ;; the limit is checked at collections, so it can overshoot by a nursery
    "bounded" (prn (try (depth 10000000) (catch StackOverflowError _ :stack-overflow))))
  (when (pos? @failures)
    (println @failures "failed")
    (System/exit 1))
  (println mode "ok")
  ;; the future's pool worker would otherwise hold the process up, as on the JVM
  (shutdown-agents))

(apply -main *command-line-args*)
