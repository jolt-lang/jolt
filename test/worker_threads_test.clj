;; The threads jolt runs work on (the pools' workers, the timer, a Thread's own start and
;; end) hold off the errors the runtime raises itself, for the stack and the heap, around
;; the program's code and not in it (host/chez/locks.ss jolt-held, jolt-call-program). Run
;; by stack-limit-smoke.sh with JOLT_GC_TRIP_BYTES=1m, so that a collection comes every
;; megabyte. A row that fails may hang; the watch below turns that into a line of output.
(require '[jolt.scheme :as s] '[clojure.core.async :as a])
(import '(java.util.concurrent CompletableFuture Executor Executors LinkedBlockingQueue
                               PriorityBlockingQueue ThreadFactory ThreadPoolExecutor
                               TimeUnit Callable))
(defn scm [x] (s/eval-string x))
(def bad (atom 0))
(defn fail [& xs] (swap! bad inc) (apply println "FAIL:" xs) (flush))

;; The errors to come: with zz-on, each collection finds the heap full on every thread that
;; takes part, wherever that thread was, but for the few that ask to be spared.
(scm "(define zz-spared '())")
(def spare! (scm "(lambda () (set! zz-spared (cons (get-thread-id) zz-spared)))"))
(scm "(define zz-on #f)")
(def on! (scm "(lambda (v) (set! zz-on (eq? v #t)))"))
(scm "(define zz-found 0)")
(def found (scm "(lambda () zz-found)"))
(scm "(sa-gc-install-after-rendezvous! (compile '(lambda ()
  (when (and zz-on (not (memv (get-thread-id) zz-spared)) (not (jolt-on-carrier?)))
    (set! zz-found (fx+ zz-found 1))
    (set! gc-oom-pending (cons (get-thread-id) \"out of memory: test\")))
  (jolt-check-limits!))))")
(spare!)

(def at (atom nil))
(doto (Thread. (fn []
                 (spare!)
                 (loop [was nil]
                   (Thread/sleep 60000)
                   (when (= was @at)
                     (fail "nothing came back from" @at "after" (found) "errors")
                     (.halt (Runtime/getRuntime) 1))
                   (recur @at))))
  (.setDaemon true) (.start))

;; 1. Nothing is held in the program's code, or a runaway recursion there would have no limit.
(def held (scm "(lambda () (jolt-locks-held))"))
(defn seen-by [f] (let [p (promise)] (f (fn [& _] (deliver p (held)) 1)) @p))
(def pool (Executors/newFixedThreadPool 2))
(def timed (Executors/newScheduledThreadPool 1))
(defn boom [] (throw (Exception. "expected")))
(def places
  {"a future" (fn [see] @(future (see)))
   "a Thread" (fn [see] (.start (Thread. see)))
   "an uncaught-exception handler"
   (fn [see] (doto (Thread. boom)
               (.setUncaughtExceptionHandler
                (reify Thread$UncaughtExceptionHandler (uncaughtException [_ _ _] (see))))
               (.start)))
   "an agent's action" (fn [see] (send (agent 0) see))
   "an agent's validator" (fn [see] (send (agent 0 :validator (fn [n] (when (= n 5) (see)) true)) (fn [_] 5)))
   "an agent's watch" (fn [see] (send (doto (agent 0) (add-watch :w see)) inc))
   "an agent's error handler" (fn [see] (send (agent 0 :error-handler see) (fn [_] (boom))))
   "an action sent through an executor" (fn [see] (send-via pool (agent 0) see))
   "an executor's execute, called by an agent"
   (fn [see]
     (let [ex (reify Executor (execute [_ r] (.start (Thread. r)) (see)))]
       (send (agent 0) (fn [n] (send-via ex (agent 0) inc) n))))
   "execute" (fn [see] (.execute pool see))
   "submit" (fn [see] (.submit pool ^Callable see))
   "schedule" (fn [see] (.schedule timed ^Callable see 1 TimeUnit/MILLISECONDS))
   "invokeAll" (fn [see] (.invokeAll pool [see]))
   "a rejected task that takes the oldest one's place"
   (fn [see]
     (let [go (promise)
           p (ThreadPoolExecutor. 1 1 1 TimeUnit/SECONDS (LinkedBlockingQueue. 1)
                                  (java.util.concurrent.ThreadPoolExecutor$DiscardOldestPolicy.))]
       (.execute p (fn [] @go)) (.execute p (fn [])) (.execute p see) (deliver go 1) (.shutdown p)))
   "a pool's queue comparator"
   (fn [see]
     (let [go (promise)
           main (Thread/currentThread)
           q (PriorityBlockingQueue. 11 (fn [_ _] (when-not (= main (Thread/currentThread)) (see)) 0))
           p (ThreadPoolExecutor. 1 1 1 TimeUnit/SECONDS q)]
       (.execute p (fn [] @go))
       (dotimes [_ 4] (.execute p (fn [])))
       (deliver go 1) (.shutdown p)))
   "a thread factory, for a worker that died"
   (fn [see]
     (let [n (atom 0)
           p (Executors/newFixedThreadPool
              1 (reify ThreadFactory
                  (newThread [_ r]
                    (when (= 2 (swap! n inc)) (see))
                    (doto (Thread. r)
                      (.setUncaughtExceptionHandler
                       (reify Thread$UncaughtExceptionHandler (uncaughtException [_ _ _])))))))]
       (.execute p boom) (.submit p ^Callable (fn [] 1)) (.shutdown p)))
   "a factory's own Runnable"
   (fn [see]
     (let [p (Executors/newFixedThreadPool
              1 (reify ThreadFactory (newThread [_ r] (Thread. (fn [] (see) (.run ^Runnable r))))))]
       (.execute p (fn [])) (.shutdown p)))
   "a tap" (fn [see] (let [t (fn [x] (when (= x ::t) (see)))] (add-tap t) (tap> ::t)))
   "a thread's channel" (fn [see] (a/thread (see)))
   "a timeout's take!" (fn [see] (a/take! (a/timeout 1) see))
   "a put!'s callback" (fn [see] (let [c (a/chan)] (a/put! c 1 see) (a/<!! (a/thread (a/<!! c)))))
   "supplyAsync and a stage"
   (fn [see] (.thenApply (CompletableFuture/supplyAsync (reify java.util.function.Supplier (get [_] 1)))
                         (reify java.util.function.Function (apply [_ _] (see)))))
   "a delayed executor's own executor"
   (fn [see] (.execute (CompletableFuture/delayedExecutor
                        1 TimeUnit/MILLISECONDS (reify Executor (execute [_ _] (see))))
                       (fn [])))})
(doseq [[k f] places]
  (reset! at k)
  (let [n (binding [*err* (java.io.StringWriter.)] (seen-by f))]
    (when-not (= 0 n) (fail k "runs with" n "counted"))))

;; 2. The heap found full wherever a worker is: between two tasks, or between a task's end
;; and the delivery of its result. The task may fail of it. None may be lost, or its caller
;; waits for ever, and the workers go on.
(def stop (atom false))
(def noise (doto (Thread. (fn [] (spare!) (while (not @stop) (vec (range 500))))) (.setDaemon true) (.start)))
(defn work [] (count (mapv inc (range 40))))
(def ag (agent 0 :error-mode :continue))
(defn outcome [f] (try (f) (catch Throwable t :failed)))
;; each answers 40, or :failed when its task did
(def services
  {"a future" #(outcome (fn [] @(future (work))))
   "submit" #(outcome (fn [] (.get (.submit pool ^Callable work))))
   "schedule" #(outcome (fn [] (.get (.schedule timed ^Callable work 1 TimeUnit/MILLISECONDS))))
   "an agent's action" #(let [r (atom :failed)] (send-off ag (fn [n] (reset! r (work)) n)) (await ag) @r)
   "a thread's channel" #(or (a/<!! (a/thread (work))) :failed)
   "a timeout" #(do (a/<!! (a/timeout 1)) 40)
   "a joined Thread" #(let [r (atom :failed)] (doto (Thread. (fn [] (reset! r (work)))) (.start) (.join)) @r)
   "a child process" #(if (zero? (.waitFor (.start (ProcessBuilder. ["true"])))) 40 :failed)})
(defn round [n] (into {} (for [[k f] services] (do (reset! at [k n]) [k (f)]))))
(binding [*err* (java.io.StringWriter.)]
  (on! true)
  (loop [n 0]
    (doseq [[k r] (round n)] (when-not (#{40 :failed} r) (fail k "answered" r)))
    (cond (> (found) 3000) nil
          (= n 5000) (fail "no more than" (found) "errors in" n "rounds")
          :else (recur (inc n))))
  (on! false)
  ;; the last one found may still wait for its thread's next task
  (dotimes [n 20] (round [:last n])))
(dotimes [n 20]
  (doseq [[k r] (round [:after n])] (when-not (= 40 r) (fail k "answers" r "after it all"))))
(reset! stop true)
(println (if (zero? @bad) "workers ok" "workers FAILED"))
(flush)
(.halt (Runtime/getRuntime) (if (zero? @bad) 0 1))
