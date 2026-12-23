;; The stack depth limit (host/chez/rt.ss jolt-install-stack-limit!), end to
;; end through a built jolt. Run by `make stacklimit`
;; (test/chez/stack-limit-smoke.sh), one process per mode since the limit is
;; read once at startup from JOLT_STACK_LIMIT.
;;
;; Chez grows a stack on the heap without bound, so before the limit a runaway
;; non-tail recursion allocated until the kernel killed the process. The JVM
;; throws java.lang.StackOverflowError at a few thousand frames; jolt throws the
;; same Error, but only past a limit of its own (64MB by default, or 80% of the
;; heap ceiling where that is less), so legitimately deep recursion keeps working.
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
                            ["sort" n #(count (sort > v))]]]
      (let [r (try (f) (catch Throwable e (class e)))]
        (check (str label " of " n " elements, got " r) (= want r))))
    (check "a long list's cells are what a short one's are"
           (let [l (apply list (range 5000))]
             (and (list? l) (= 5000 (count l)) (= l (range 5000)) (= 4990 (count (drop 10 l))) (list? (rest l)))))))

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
