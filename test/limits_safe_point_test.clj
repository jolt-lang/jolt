;; Where the stack limit's and the heap ceiling's errors may be thrown (rt.ss
;; jolt-check-limits!, fibers.ss jolt-may-throw-here?). Both are found on a thread after a
;; collection, wherever in its code it was, so each row here has the collection find the
;; thread in the middle of the runtime's own work: the error must still come, and not
;; there. Each has a control beside it. Run by stack-limit-smoke.sh, with
;; JOLT_GC_TRIP_BYTES=1m so that collections are cheap and JOLT_MAX_HEAP=256m.
;; A row that fails may hang; the deadlines below only turn that into a line of output.
(require '[jolt.scheme :as s] '[jolt.fibers :as f] '[clojure.core.async :as a])
(f/set-carrier-count! 2)
(defn scm [x] (s/eval-string x))
(def bad (atom 0))
(defn row [label want got]
  (when (not= got want)
    (swap! bad inc)
    (println "FAIL:" label "- want" (pr-str want) "got" (pr-str got))
    (flush)))
(def patience 60000)
(defn on-thread [f]
  (let [p (promise)]
    (doto (Thread. (fn [] (deliver p (try (f) (catch Throwable t [(class t) (ex-message t)])))))
      (.setDaemon true)
      (.start))
    (deref p patience :hung)))
(def depth (scm "(lambda () (jolt-locks-held))"))

;; Every collection finds the thread where nothing may be thrown, with the lock count up,
;; as one that comes while a `finally` pushes its winder does.
(def on-masked! (scm "(lambda () (sa-gc-install-after-rendezvous!
  (lambda () (jolt-locks-enter!) (jolt-check-limits!) (jolt-locks-exit!))))"))

;; 1. A recursion of a million levels, over 30 times the limit.
(def set-limit! (scm "jolt-stack-limit-set!"))
(def default-limit ((scm "jolt-stack-limit")))
(defn deep [n] (if (zero? n) 0 (inc (deep (dec n)))))
(defn runaway [] (try (deep 1000000) :never-stopped (catch StackOverflowError e [:overflow (depth)])))
(set-limit! 1048576)
(row "a runaway recursion is stopped" [:overflow 0] (on-thread runaway))
(on-masked!)
(row "a runaway recursion found where nothing may be thrown" [:overflow 0] (on-thread runaway))
(set-limit! default-limit)

;; 2. The same for the heap: caught, the error has left nothing counted, and the fiber that
;; caught it can park.
(defn fill-up []
  (try (loop [l nil] (recur (cons (vec (range 100)) l)))
       (catch OutOfMemoryError e [:oom (depth)])))
(row "the heap ceiling" [:oom 0] (on-thread fill-up))
(on-masked!)
(row "the heap ceiling found where nothing may be thrown" [:oom 0] (on-thread fill-up))
(row "a fiber that caught it can park" [:oom 0]
     (let [p (promise)]
       (f/spawn #(let [r (fill-up)] (a/<!! (a/timeout 1)) (deliver p r)))
       (deref p patience :hung)))

;; From here on the collections themselves say when the heap is full: zz-when, called on
;; each thread after each one, answers true where the error should be found.
(scm "(define zz-when (lambda () #f))")
(scm "(define zz-found 0)")
(scm "(sa-gc-install-after-rendezvous! (compile '(lambda ()
  (when (zz-when)
    (set! zz-found (fx+ zz-found 1))
    (set! gc-oom-pending (cons (get-thread-id) \"out of memory: test\")))
  (jolt-check-limits!))))")
(def found (scm "(lambda () zz-found)"))
(defn full-when! [src] (scm (str "(set! zz-when (compile '(lambda () " src ")))")))

;; 3. A carrier between two fibers. The error may reach a fiber, which dies of it, but the
;; carrier has to go on for the others.
(full-when! "(and (jolt-on-carrier?) (not (jolt-current-fiber)))")
(let [stop (atom false)
      noise (doto (Thread. (fn [] (while (not @stop) (vec (range 2000))))) (.setDaemon true) (.start))
      from (found)
      round (fn [] (let [fibs (mapv (fn [_] (f/spawn (fn [] (dotimes [_ 500] (f/yield)) :done))) (range 100))]
                     (mapv #(try (f/join % patience :stranded)
                                 (catch OutOfMemoryError e :oom)
                                 (catch Throwable t [(class t) (ex-message t)]))
                           fibs)))]
  (loop [n 0]
    (let [r (set (round))]
      (cond (not-every? #{:done :oom} r) (row "no fiber waits for a carrier that is gone" #{:done :oom} r)
            (> (- (found) from) 20) nil
            (= n 200) (row "collections between two fibers" :some (- (found) from))
            :else (recur (inc n)))))
  (reset! stop true)
  (.join noise))

;; 4. The edges of the forms that take something and give it back. The error is found once,
;; at the first collection with the count up; it must come out of the form with the count,
;; the binding and the var as they were, and the lock free for another thread.
(def ^:dynamic *d* 0)
(def ^:redef target 1)
(def lk (Object.))
(def rl (java.util.concurrent.locks.ReentrantLock.))
(def mr (ref 0))
(defn work [] (vec (range 8)))
(def shapes
  {"locking" [#(locking lk (work)) #(locking lk :free)]
   "try/finally" [#(try (work) (finally nil))]
   "binding" [#(binding [*d* 1] (work))]
   "with-redefs" [#(with-redefs [target 2] (work))]
   "with-open" [#(with-open [r (java.io.StringReader. "x")] (work))]
   "swap!" [#(swap! (atom []) conj (work))]
   "dosync" [#(dosync (alter mr inc) (work)) #(do (dosync (alter mr inc)) :free)]
   "ReentrantLock" [#(do (.lock rl) (try (work) (finally (.unlock rl)))) #(do (.lock rl) (.unlock rl) :free)]
   "promise" [#(let [p (promise)] (deliver p (work)) @p)]})
(scm "(define zz-thread #f)")
(def arm! (scm "(lambda () (set! zz-thread (get-thread-id)))"))
(def disarm! (scm "(lambda () (set! zz-thread #f))"))
(full-when! "(and (eqv? zz-thread (get-thread-id)) (fx>? (jolt-locks-held) 0) (begin (set! zz-thread #f) #t))")
(doseq [[k [f free]] shapes, _ (range 5)]
  (let [from (found)
        r (on-thread (fn []
                       (arm!)
                       (let [r (try (dotimes [_ 200000] (f)) :no-error (catch OutOfMemoryError e :oom))]
                         (disarm!)
                         [r (depth) *d* target])))]
    ;; a form that no collection found with the count up has nothing to show
    (when (> (found) from) (row k [:oom 0 0 1] r))
    (when free (row (str k ": another thread can take the lock") :free (on-thread free)))))
(full-when! "#f")

;; 5. A fiber killed while its StackOverflowError is being built, which takes long enough to
;; be preempted in, leaves its carrier as it was. The quantum is the shortest there is.
(set-limit! 1048576)
(f/set-preempt-ticks! 100)
(dotimes [_ 100]
  (let [started (promise)
        fib (f/spawn (fn [] (deliver started true) (runaway)))]
    @started
    (f/kill! fib (ex-info "killed" {}))
    (when (= :hung (try (f/join fib patience :hung) (catch Throwable t nil)))
      (row "a killed fiber ends" :ended :hung))))
(row "after 100 kills every carrier still has its limit and nothing counted" #{[:overflow 0]}
     (set (mapv #(f/join % patience :hung)
                (vec (for [_ (range 8)] (f/spawn runaway))))))

(println (if (zero? @bad) "limits ok" "limits FAILED"))
(flush)
(.halt (Runtime/getRuntime) (if (zero? @bad) 0 1))
