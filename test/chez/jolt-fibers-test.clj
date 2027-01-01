;; jolt.fibers gate — the public lower-level fiber API (epic jolt-of08.1),
;; side by side with core.async: spawn a body on a fiber, join its value,
;; watch its completion. Run: bin/jolt run test/chez/jolt-fibers-test.clj
;; (smoke.sh greps for "JOLT-FIBERS-TEST OK").
(ns jolt-fibers-test)

(require '[jolt.fibers :as fib])
(require '[clojure.core.async :as a])

(def failures (atom []))

;; announce BEFORE evaluating, and flush: a check that parks and is never
;; resumed must name itself in the log rather than hang silently.
(defmacro check-eq [label got want]
  `(do
     (print (str "  .. " ~label "\n"))
     (flush)
     (let [g# ~got w# ~want]
       (when-not (= g# w#)
         (swap! failures conj (str ~label ": want " (pr-str w#) " got " (pr-str g#)))))))

;; spawn returns a fiber handle; join returns the body's value
(let [f (fib/spawn (fn [] (+ 1 2)))]
  (check-eq "fiber? on a handle" (fib/fiber? f) true)
  (check-eq "join returns the value" (fib/join f) 3))

(check-eq "fiber? on not-a-fiber" [(fib/fiber? 42) (fib/fiber? nil)] [false false])

;; a body's nil and false come back as themselves
(check-eq "join returns nil" (fib/join (fib/spawn (fn [] nil))) nil)
(check-eq "join returns false" (fib/join (fib/spawn (fn [] false))) false)

;; off-fiber context
(check-eq "current-fiber off a fiber" (fib/current-fiber) nil)
(check-eq "in-fiber? off a fiber" (fib/in-fiber?) false)

;; inside the body: in-fiber?, and current-fiber is the spawned handle
(let [f (fib/spawn (fn [] [(fib/in-fiber?) (fib/current-fiber)]))
      [in? cur] (fib/join f)]
  (check-eq "in-fiber? inside" in? true)
  (check-eq "current-fiber inside is the handle" (identical? cur f) true))

;; joining a finished fiber again answers the same value (terminal state is stable)
(let [f (fib/spawn (fn [] :once))]
  (check-eq "join twice" [(fib/join f) (fib/join f)] [:once :once]))

;; dynamic bindings convey at spawn; *txn* never does (runtime contract)
(def ^:dynamic *conveyed* :root)
(check-eq "binding conveys into spawn"
          (fib/join (binding [*conveyed* :bound] (fib/spawn (fn [] *conveyed*))))
          :bound)

;; yield: a body that yields still completes
(check-eq "yield completes"
          (fib/join (fib/spawn (fn [] (fib/yield) (fib/yield) :done-after-yields)))
          :done-after-yields)

;; yield off a fiber is a caller bug and says so
(check-eq "yield off a fiber throws"
          (try (fib/yield) :no-throw (catch Exception e :threw))
          :threw)

;; a throwing body: join rethrows the original exception, data intact
(let [f (fib/spawn (fn [] (throw (ex-info "boom" {:kind :test}))))]
  (check-eq "join rethrows"
            (try (fib/join f)
                 (catch clojure.lang.ExceptionInfo e [(ex-message e) (:kind (ex-data e))]))
            ["boom" :test]))

;; a host-raised error (typed JVM throwable) rethrows the same way
(let [f (fib/spawn (fn [] (/ 1 0)))]
  (check-eq "join rethrows a host error"
            (try (fib/join f) (catch ArithmeticException e :arithmetic))
            :arithmetic))

;; join from inside another fiber parks it (no carrier pinned, value propagates)
(check-eq "join from a fiber"
          (fib/join (fib/spawn (fn [] (inc (fib/join (fib/spawn (fn [] 41)))))))
          42)

;; timed join: a parked fiber times out; the same fiber joins after delivery
(let [p (promise)
      f (fib/spawn (fn [] @p))]
  (check-eq "timed join times out" (fib/join f 50 :timed-out) :timed-out)
  (deliver p :finally)
  (check-eq "timed join after deliver" (fib/join f 10000 :timed-out) :finally))

;; The waits below are hang caps, not timings: a callback that never runs, or a
;; fiber that never parks, fails at the cap either way, while a correct one
;; answers in microseconds. They were 1s, which one loaded scheduler delay could
;; cross; 10s costs nothing when the answer comes.
;; monitor!: success hands the callback nil
(let [got (promise)
      f (fib/spawn (fn [] :ok))]
  (fib/monitor! f (fn [err] (deliver got [:cb err])))
  (check-eq "monitor on success" (deref got 10000 :cb-never-ran) [:cb nil]))

;; monitor!: a death hands it the error
(let [got (promise)
      f (fib/spawn (fn [] (throw (ex-info "dead-fiber" {}))))]
  (fib/monitor! f (fn [err] (deliver got (ex-message err))))
  (check-eq "monitor on death" (deref got 10000 :cb-never-ran) "dead-fiber"))

;; monitor! on an already-finished fiber fires inline (no register-vs-die race)
(let [f (fib/spawn (fn [] :early))]
  (fib/join f)
  (let [got (atom :not-yet)]
    (fib/monitor! f (fn [err] (reset! got err)))
    (check-eq "late monitor fires inline" @got nil)))

;; state: terminal states
(let [f (fib/spawn (fn [] :fin))]
  (fib/join f)
  (check-eq "state after success" (fib/state f) :done))
(let [f (fib/spawn (fn [] (throw (ex-info "x" {}))))]
  (try (fib/join f) (catch Exception _ nil))
  (check-eq "state after death" (fib/state f) :dead))

;; a fiber waiting on a promise parks (deref is fiber-aware), then completes
(let [p (promise)
      f (fib/spawn (fn [] @p))]
  (loop [tries 0]
    (when (and (not= :parked (fib/state f)) (< tries 2000))
      (Thread/sleep 5)
      (recur (inc tries))))
  (check-eq "deref parks the fiber" (fib/state f) :parked)
  (deliver p :released)
  (check-eq "released fiber completes" (fib/join f) :released))

;; self-join throws rather than deadlocking
(check-eq "self-join throws"
          (fib/join (fib/spawn (fn [] (try (fib/join (fib/current-fiber)) :no-throw
                                           (catch Exception e :threw)))))
          :threw)

;; channel ops park a spawned fiber exactly as they do a :fiber go body
(let [ch (a/chan)
      f (fib/spawn (fn [] (a/<!! ch)))]
  (a/>!! ch :through-the-channel)
  (check-eq "channel take inside spawn" (fib/join f) :through-the-channel))

;; fibers lists every fiber that hasn't finished, whoever spawned it (jolt#1606):
;; one from spawn, one from io-thread (which never goes through spawn), one in a
;; named pool, and the caller's own; and none of them once they've finished.
(let [gate (a/chan)
      p (fib/pool {:name :listing :size 1})
      spawned (fib/spawn (fn [] (a/<!! gate)))
      pooled (fib/spawn (fn [] (a/<!! gate)) {:pool p})
      io-self (promise)
      io-ch (a/io-thread (deliver io-self (fib/current-fiber)) (a/<!! gate))
      io-fib (a/<!! (a/io-thread (fib/current-fiber)))   ; a finished one
      inner (fib/join (fib/spawn (fn [] (let [me (fib/current-fiber)]
                                          (boolean (some #(identical? me %) (fib/fibers)))))))
      listed? (fn [f] (boolean (some #(identical? f %) (fib/fibers))))]
  (check-eq "fibers returns a vector" (vector? (fib/fibers)) true)
  (check-eq "fibers lists a spawned fiber" (listed? spawned) true)
  (check-eq "fibers lists a pool's fiber" (listed? pooled) true)
  (check-eq "fibers lists the caller's own" inner true)
  (check-eq "fibers lists an io-thread body" (listed? @io-self) true)
  ;; its channel has the value before the fiber finishes, so join first
  (fib/join io-fib)
  (check-eq "a finished io-thread fiber is not listed" (listed? io-fib) false)
  (a/close! gate)
  (fib/join spawned) (fib/join pooled) (a/<!! io-ch)
  (check-eq "finished fibers drop out"
            [(listed? spawned) (listed? pooled)] [false false])
  (fib/shutdown! p))

;; enough finished fibers to set off the registry's lazy prune (it runs once the
;; finishes since the last one pass 4096): a fiber still parked survives it, and
;; none of the finished ones are listed after it.
(let [gate (a/chan)
      parked (fib/spawn (fn [] (a/<!! gate)))
      done (mapv (fn [_] (fib/spawn (fn [] :ok))) (range 5000))]
  (run! fib/join done)
  (fib/join (fib/spawn (fn [] :after)))   ; a spawn past the threshold prunes
  (let [listed (set (fib/fibers))]
    (check-eq "a parked fiber survives the prune" (contains? listed parked) true)
    (check-eq "no finished fiber is listed after the prune"
              (some #(contains? listed %) done) nil))
  (a/close! gate)
  (fib/join parked))

;; jolt.scope, which the standard library's own code holds foreign memory, fds and
;; buffers with. Whatever ends the body, each thing is released once, the last
;; made first, and a release that waits is not cut short.
(require '[jolt.scope :as scope])
(defn scoped
  "What a fiber ends with that holds :a, :b and :c in the scope under and ends as
  how says, and the order they were released in."
  [under how]
  (let [released (atom [])
        waiting  (promise)
        go       (promise)
        release  (fn [x] (Thread/sleep 1) (swap! released conj x))
        fiber    (fib/spawn (fn []
                              (under (fn [hold]
                                       (doseq [x [:a :b]] (hold (constantly x) release))
                                       ;; stopped as it is made: held all the same
                                       (hold (fn [] (deliver waiting true) @go :c) release)
                                       (when (= how :raise) (throw (ex-info "raised" {})))
                                       :answer))))]
    @waiting
    (case how
      :kill      (fib/kill! fiber (ex-info "killed" {}))
      :interrupt (fib/interrupt! fiber (ex-info "interrupted" {}))
      nil)
    (deliver go true)
    [(try (fib/join fiber) (catch Throwable e (ex-message e))) @released]))
(doseq [[how ending] [[:answer :answer] [:raise "raised"] [:kill "killed"] [:interrupt "interrupted"]]]
  (check-eq (str "scope/holding releases what it holds, on " (name how))
            (scoped scope/holding how) [ending [:c :b :a]])
  (check-eq (str "scope/keeping releases what it holds only without an answer, on " (name how))
            (scoped scope/keeping how) [ending (if (= how :answer) [] [:c :b :a])]))
(check-eq "a release that raises does not keep the others from theirs"
          (let [released (atom [])]
            [(try (scope/holding (fn [hold]
                                   (doseq [x [:a :b :c]]
                                     (hold (constantly x) (fn [x] (swap! released conj x)
                                                            (when (= x :b) (throw (ex-info "b" {}))))))))
                  (catch Throwable e (ex-message e)))
             @released])
          ["b" [:c :b :a]])
;; What a catch clause releases before it throws again, a kill leaks.
(check-eq "no catch-all clause under stdlib/jolt releases and rethrows"
          (for [file (file-seq (java.io.File. "stdlib/jolt"))
                :when (re-find #"\.cljc?$" (str file))
                :let [forms (with-open [r (java.io.PushbackReader. (java.io.FileReader. file))]
                              (doall (take-while #(not= % ::end)
                                                 (repeatedly #(read {:read-cond :allow :eof ::end} r)))))]
                x (tree-seq coll? seq forms)
                :when (and (seq? x) (= 'catch (first x)) (#{'Throwable 'Exception :default} (second x))
                           (< 4 (count x)) (= (last x) (list 'throw (nth x 2))))]
            [(str file) x])
          [])

;; The runtime cleans up after the program in guards of its own, and a kill gets to
;; those as an interrupt does: it is the program's catch clauses that do not see it.
;; So what a stopped fiber waited in, or ran for somebody else, is the same after
;; either.
(import '(java.util.concurrent BrokenBarrierException Callable CompletableFuture CyclicBarrier
                               ExecutorService Executors Future FutureTask Semaphore
                               SynchronousQueue TimeUnit)
        '(java.util.function Function Supplier))
(defn soon
  "What f answers, a throw's messages down to its root, or :hung."
  [f]
  (let [p (promise)
        messages (fn [e] (mapv ex-message (take-while some? (iterate ex-cause e))))]
    (doto (Thread. (fn [] (deliver p (try (f) (catch Throwable e (messages e))))))
      (.setDaemon true)
      (.start))
    (deref p 20000 :hung)))
(defn root "The last of a throw's messages." [r] (if (vector? r) (peek r) r))
(def ways {"killed" fib/kill! "interrupted" fib/interrupt!})
(defn stop-in
  "Stop a fiber as it waits in f, on nothing but f's own doing, and once begun, if given,
  is delivered. What it ended with, and what its catch-all clause caught."
  [how f & [begun]]
  (let [ready (promise) caught (atom [])
        fiber (fib/spawn (fn []
                           (deliver ready true)
                           (try (f) (catch Throwable e (swap! caught conj (ex-message e)) (throw e)))))]
    @(or begun ready)
    (Thread/sleep 20)
    ((ways how) fiber (ex-info how {}))
    [(soon #(fib/join fiber)) @caught]))
(defn stop-task
  "Have start run a task that waits, on whatever fiber it does, and stop that fiber.
  What start answered."
  [how start]
  (let [on (promise)
        started (start (fn [] (deliver on (fib/current-fiber)) (deref (promise))))]
    ((ways how) @on (ex-info how {}))
    started))
(doseq [how (keys ways)
        :let [ended [[how] (if (= how "killed") [] [how])]
              row (fn [what got want] (check-eq (str "a fiber " how " " what) got want))]]
  (let [q (SynchronousQueue.)]
    (row "in SynchronousQueue.take is nobody's taker"
         [(stop-in how #(.take q)) (.offer q 1)] [ended false])
    (row "in a timed SynchronousQueue.poll is nobody's taker"
         [(stop-in how #(.poll q 60 TimeUnit/SECONDS)) (.offer q 1)] [ended false])
    (row "in SynchronousQueue.put takes its element back"
         [(stop-in how #(.put q :gone)) (.poll q)] [ended nil]))
  (let [s (Semaphore. 0)]
    (row "in Semaphore.acquire waits no more" [(stop-in how #(.acquire s)) (.getQueueLength s)] [ended 0]))
  (let [b (CyclicBarrier. 2)]
    (row "in CyclicBarrier.await breaks the barrier"
         [(stop-in how #(.await b)) (.isBroken b) (.getNumberWaiting b)] [ended true 0]))
  (let [pool (Executors/newFixedThreadPool 1) started (promise) ended-by (promise)
        task (fn [] (deliver started true)
               (try (Thread/sleep 60000) (deliver ended-by :itself)
                    (catch InterruptedException _ (deliver ended-by :cancelled))))]
    (row "in invokeAll cancels the tasks"
         [(stop-in how #(do (.invokeAll pool [task])) started) (soon #(deref ended-by))] [ended :cancelled])
    (.shutdownNow pool))
  (let [o (Object.)]
    (row "in Object.wait lets go of the monitor"
         [(stop-in how #(locking o (.wait o))) (soon #(locking o :free))] [ended :free]))
  (let [ex (Executors/newVirtualThreadPerTaskExecutor)
        f (stop-task how #(.submit ex ^Callable %))]
    (row "in a submitted task fails its Future" (soon #(.get ^Future f)) [(str "clojure.lang.ExceptionInfo: " how " {}") how])
    (row "in a task is no longer counted" (soon #(do (.close ex) (.isTerminated ex))) true))
  (let [ex (Executors/newVirtualThreadPerTaskExecutor)]
    (stop-task how #(.submit ex ^Runnable (fn [] (%))))
    (row "in a Runnable is no longer counted" (soon #(do (.close ex) (.isTerminated ex))) true))
  ;; the task after it runs on another worker, or on this one once it is done with that
  (let [pool (Executors/newFixedThreadPool 1 (.factory (.name (Thread/ofVirtual) "w-" 0)))
        f (stop-task how #(.submit pool ^Callable %))
        g (.submit pool ^Callable (fn [] (Thread/sleep 5) :next))]
    (row "in a pool's task fails that task only"
         [(root (soon #(.get ^Future f))) (soon #(.get ^Future g))] [how :next])
    (row "in a pool's task leaves a pool that ends"
         (soon #(do (.shutdown pool) (.awaitTermination pool 20 TimeUnit/SECONDS))) true))
  (let [ex (Executors/newVirtualThreadPerTaskExecutor)
        c (stop-task how #(CompletableFuture/supplyAsync (reify Supplier (get [_] (%))) ex))
        on (.thenApply ^CompletableFuture c (reify Function (apply [_ x] x)))]
    (row "in a CompletableFuture's supplier fails it and what follows"
         [(root (soon #(.get ^CompletableFuture c))) (root (soon #(.get ^CompletableFuture on)))] [how how]))
  (let [t (stop-task how #(let [t (FutureTask. ^Callable %)] (fib/spawn (fn [] (.run t))) t))]
    (row "in a FutureTask fails it" (root (soon #(.get ^FutureTask t))) how))
  (let [ex (Executors/newVirtualThreadPerTaskExecutor)
        a (stop-task how #(let [a (agent 0)] (send-via ex a (fn [_] (%))) a))]
    (row "in an action fails the agent"
         (some (fn [_] (Thread/sleep 5) (some-> (agent-error a) ex-message)) (range 4000)) how)))
;; What the runtime made of the kill does not save the fiber: it dies at its next wait,
;; or where its body ends.
(let [ran (atom []) t (promise)
      waits (fn [] (deref (promise)))
      dies (fn [after]
             (let [on (promise)
                   fiber (fib/spawn (fn []
                                      (deliver on true)
                                      (.run (FutureTask. ^Callable waits))
                                      (after)))]
               @on
               (Thread/sleep 20)
               (fib/kill! fiber (ex-info "killed" {}))
               (soon #(fib/join fiber))))]
  (check-eq "a killed fiber dies though a FutureTask took the kill for its own" (dies (fn [] :lived)) ["killed"])
  (check-eq "...and at its next wait"
            (dies (fn [] (try (Thread/sleep 1) (swap! ran conj :slept)
                              (catch Throwable _ (swap! ran conj :caught)))))
            ["killed"])
  (check-eq "...which runs none of what comes after" @ran []))

;; the knobs
(check-eq "carrier-count is positive" (pos? (fib/carrier-count)) true)
(check-eq "preempt-ticks is positive" (pos? (fib/preempt-ticks)) true)
(let [orig (fib/preempt-ticks)]
  (fib/set-preempt-ticks! (* 2 orig))
  (check-eq "set-preempt-ticks! takes" (fib/preempt-ticks) (* 2 orig))
  (fib/set-preempt-ticks! nil)                     ; nil restores the default
  (check-eq "nil restores the default" (fib/preempt-ticks) orig))
(check-eq "preempt floor refused"
          (try (fib/set-preempt-ticks! 1) :no-throw (catch Exception e :threw))
          :threw)
(check-eq "set-carrier-count! roundtrip"
          (do (fib/set-carrier-count! (fib/carrier-count)) (fib/carrier-count))
          (fib/carrier-count))

(if (empty? @failures)
  (println "JOLT-FIBERS-TEST OK")
  (do (doseq [f @failures] (println "FAIL:" f))
      (println "JOLT-FIBERS-TEST FAILED:" (count @failures))))
