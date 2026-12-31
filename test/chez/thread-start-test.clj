;; test/chez/thread-start-test.clj — what a new thread starts with. Run by
;; host/chez/smoke.sh, which looks for THREAD START OK.
;;
;; A Chez thread starts with a copy of its creator's thread parameters, and most
;; of the runtime's hold something true only while a call runs: the bindings, the
;; transaction, the action an agent is in, the depth a print has reached. A copy
;; is wrong for as long as the thread lives, and a pool's worker or a fiber
;; carrier lives as long as the process. Each row starts threads in the middle of
;; one of those calls, then uses them after it. What a row expects is what the JVM
;; answers, where the row is plain Clojure.
;;
;; Nothing here waits for a time to pass: LIMIT is how long a failure takes.
(ns thread-start-test
  (:require [clojure.core.async :as a]
            [jolt.fibers :as fib]
            [jolt.scheme :as s])
  (:import (java.util.concurrent ArrayBlockingQueue CountDownLatch Executors ThreadFactory
                                 ThreadPoolExecutor ThreadPoolExecutor$CallerRunsPolicy TimeUnit)))

(def limit 60000)
(def failures (atom 0))
(defmacro is= [label want got]
  `(let [want# ~want
         got# (try ~got (catch Throwable t# [(class t#) (ex-message t#)]))]
     (when-not (= want# got#)
       (swap! failures inc)
       (println (str "  FAIL: " ~label " (want " (pr-str want#) ", got " (pr-str got#) ")")))))

(def ^:dynamic *d* :root)
(defn on-thread
  "F's result as a promise, from a Thread, which conveys no bindings."
  [f]
  (let [p (promise)]
    (.start (doto (Thread. (fn [] (deliver p (try (f) (catch Throwable t [(class t) (ex-message t)])))))
              (.setDaemon true)))
    p))
(defn daemons []
  (reify ThreadFactory
    (newThread [_ r] (doto (Thread. ^Runnable r) (.setDaemon true)))))

;; --- every way to start a thread ----------------------------------------------
;; First in the file: each kind's first thread, the one a pool keeps, starts here,
;; while a parameter made for the test holds another value.
(def probe (s/eval-string "(sa-make-fresh-parameter \"outside\")"))
(is= "a thread started inside a call does not start with the call's values"
     (zipmap [:thread :future :send :send-off :executor :a-thread :go :fiber :virtual-thread :tap
              :completable-future :scheduled]
             (repeat "outside"))
     (let [seen (fn [] (probe))
           agent-seen (fn [send] (let [p (promise)] (send (agent nil) (fn [_] (deliver p (seen)))) p))
           ex (Executors/newFixedThreadPool 1 (daemons))
           sx (Executors/newScheduledThreadPool 1 (daemons))
           tapped (promise)
           note (fn [_] (deliver tapped (seen)))]
       (probe "inside")
       (try
         (add-tap note)
         (tap> 1)
         (into {}
               (map (fn [[k v]] [k (deref v limit :hung)]))
               {:thread (on-thread seen)
                :future (future (seen))
                :send (agent-seen send)
                :send-off (agent-seen send-off)
                :executor (.submit ex ^Callable seen)
                :a-thread (let [p (promise)] (a/thread (deliver p (seen))) p)
                :go (let [p (promise)] (a/go (deliver p (seen))) p)
                :fiber (let [p (promise)] (fib/spawn (fn [] (deliver p (seen)))) p)
                :virtual-thread (let [p (promise)] (Thread/startVirtualThread (fn [] (deliver p (seen)))) p)
                :tap tapped
                :completable-future (java.util.concurrent.CompletableFuture/supplyAsync
                                      (reify java.util.function.Supplier (get [_] (seen))))
                :scheduled (.schedule sx ^Callable seen 1 TimeUnit/MILLISECONDS)})
         (finally
           (probe "outside")
           (remove-tap note)
           (.shutdown ex)
           (.shutdown sx)))))

;; --- an agent's action ----------------------------------------------------------
;; A send made in an action waits for the action to end. One made by a thread the
;; action started is an ordinary send.
(defn sends-from
  "B's value after START, called 4 times in an action, each ran a send to it once the
  action was over. All 4 wait at once, so a pool has to make threads for them."
  [start]
  (let [gate (promise) sent (CountDownLatch. 4) starter (agent nil) b (agent 0)]
    (send starter (fn [_] (dotimes [_ 4] (start (fn [] @gate (send b inc) (.countDown sent)))) nil))
    (await starter)
    (deliver gate true)
    (.await sent limit TimeUnit/MILLISECONDS)
    (await-for limit b)
    @b))
(is= "sends from Threads started in an action" 4 (sends-from #(on-thread %)))
(is= "sends from futures started in an action" 4 (sends-from #(future (%))))
(is= "sends from an executor's workers started in an action" 4
     (let [ex (Executors/newFixedThreadPool 4 (daemons))]
       (try (sends-from #(.execute ex ^Runnable %)) (finally (.shutdown ex)))))

;; --- printing -------------------------------------------------------------------
(deftype Probe [f])
(defmethod print-method Probe [p ^java.io.Writer w] (.write w (str @((.-f ^Probe p)))))
(is= "the print level of a thread a nested print started" "[[[[1 #]]]]"
     (binding [*print-level* 5]
       (pr-str [[[(->Probe (fn [] (on-thread (fn [] (binding [*print-level* 1] (pr-str [1 [2]]))))))]]])))

;; --- eval -----------------------------------------------------------------------
;; A script is one load, and a load numbers its forms from a table of its own that
;; no other thread may write.
(defmacro defanon [] (let [sym (gensym "anon")] `(do (def ~sym 1) (var ~sym))))
(def the-ns-here *ns*)
(is= "vars that 8 threads' evals define, all and distinct" [2400 2400]
     (let [per 300
           ps (doall (for [_ (range 8)]
                       (on-thread (fn [] (binding [*ns* the-ns-here]
                                           (mapv (fn [_] (eval '(defanon))) (range per)))))))
           vars (mapcat #(deref % limit [:hung]) ps)]
       [(count vars) (count (distinct vars))]))

;; --- alts!! with a :default -----------------------------------------------------
;; It keeps a handler per thread. Two threads with one handler lose each other's
;; claims and wait for ever.
(a/alts!! [(a/chan)] :default :none)
(is= "wrong answers to alts!! :default, 4 threads on a channel each" [0 0 0 0]
     (let [n 5000
           ps (doall (for [i (range 4)]
                       (on-thread
                         (fn []
                           (let [c (a/chan 1)]
                             (loop [k 0 bad 0]
                               (if (= k n)
                                 bad
                                 (do (a/offer! c [i k])
                                     (let [[v p] (a/alts!! [c] :default :none)]
                                       (recur (inc k)
                                              (if (and (= v [i k]) (identical? p c)) bad (inc bad))))))))))))]
       (mapv #(deref % limit :hung) ps)))

;; --- a reader's options -----------------------------------------------------------
(def side (str (java.io.File/createTempFile "side" ".cljc")))
(spit side "#?(:cljs :cljs :clj :clj)")
(def seen-features (promise))
(defn load-side [] (deliver seen-features @(on-thread (fn [] (load-file side)))))
(is= "a file loaded by a thread that a read with :features started" :clj
     (do (read {:read-cond :allow :features #{:cljs}}
               (java.io.PushbackReader. (java.io.StringReader. "#=(thread-start-test/load-side)")))
         (deref seen-features limit :hung)))

;; --- a job on the main thread's pump ----------------------------------------------
;; call-on-main-thread runs its thunk in place when the caller is the pump, and a
;; UI's event loop is one job for as long as the program runs.
(is= "call-on-main-thread from a thread that a pump job started" true
     (let [main (Thread/currentThread)
           over (promise)
           r (promise)]
       (on-thread
         (fn []
           ;; until the main thread is at its pump, a job runs in place
           (while (not (jolt.host/call-on-main-thread (fn [] (identical? main (Thread/currentThread)))))
             (Thread/sleep 1))
           (jolt.host/call-on-main-thread
             (fn [] (on-thread (fn [] @over
                                 (deliver r (jolt.host/call-on-main-thread
                                              (fn [] (identical? main (Thread/currentThread)))))))))
           (deliver over true)
           (deref r limit :hung)
           (jolt.host/stop-main-pump)))
       (jolt.host/run-main-pump)
       (deref r 0 :hung)))

;; --- bindings ---------------------------------------------------------------------
(is= "what conveys a binding and what does not"
     {:thread :root :future :bound :send :bound :go :bound :a-thread :bound :tap :root :tap-ns "clojure.core"}
     (let [tapped (promise)
           note (fn [_] (deliver tapped [*d* (str *ns*)]))]
       (add-tap note)
       (try
         (binding [*d* :bound]
           (tap> 1)
           (let [[d n] (deref tapped limit [:hung :hung])]
             {:thread (deref (on-thread (fn [] *d*)) limit :hung)
              :future @(future *d*)
              :send (let [p (promise)] (send (agent nil) (fn [_] (deliver p *d*))) (deref p limit :hung))
              :go (a/<!! (a/go *d*))
              :a-thread (a/<!! (a/thread *d*))
              :tap d
              :tap-ns n}))
         (finally (remove-tap note)))))

;; A worker's own bindings are the ones its tasks see: a ThreadFactory can wrap the
;; worker in some, and a task that pushes one leaves it to the next.
(let [bound-threads (reify ThreadFactory
                      (newThread [_ r]
                        (doto (Thread. (fn [] (binding [*d* :factory] (.run ^Runnable r)))) (.setDaemon true))))
      ask (fn [] *d*)]
  (doseq [[label ex] {"fixed" (Executors/newFixedThreadPool 1 bound-threads)
                      "cached" (Executors/newCachedThreadPool bound-threads)
                      "single" (Executors/newSingleThreadExecutor bound-threads)
                      "scheduled" (Executors/newScheduledThreadPool 1 bound-threads)}]
    (is= (str "a factory's binding, in the tasks of a " label " pool") [:factory :factory :factory]
         [(.get (.submit ex ^Callable ask))
          (let [p (promise)] (.execute ex (fn [] (deliver p *d*))) (deref p limit :hung))
          (.get (.submit ex ^Callable ask))])
    (.shutdown ex)))
(let [ex (Executors/newFixedThreadPool 1 (daemons))]
  (is= "a binding a task pushed, seen by the worker's next task" :pushed
       (do (.get (.submit ex ^Callable (fn [] (push-thread-bindings {#'*d* :pushed}))))
           (.get (.submit ex ^Callable (fn [] *d*)))))
  (.shutdown ex))

;; CallerRunsPolicy: the task runs in the caller, whose bindings it sees and leaves
;; as they were.
(let [ex (ThreadPoolExecutor. 1 1 1 TimeUnit/SECONDS (ArrayBlockingQueue. 1) (daemons)
                              (ThreadPoolExecutor$CallerRunsPolicy.))
      gate (promise)]
  (.execute ex (fn [] @gate))
  (.execute ex (fn [] nil))
  (is= "a task its caller runs, by execute" [:bound :bound]
       (let [p (promise)]
         (binding [*d* :bound] (.execute ex (fn [] (deliver p *d*))) [(deref p limit :hung) *d*])))
  (is= "a task its caller runs, by submit" [:bound :bound]
       (binding [*d* :bound] (let [f (.submit ex ^Callable (fn [] *d*))] [(.get f) *d*])))
  (deliver gate true)
  (.shutdown ex))

(if (zero? @failures)
  (println "THREAD START OK")
  (println (str "THREAD START: " @failures " failures")))
(shutdown-agents)
(System/exit (if (zero? @failures) 0 1))
