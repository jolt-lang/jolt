;; test/chez/poller-persistent.clj — the persistent, edge-triggered registration
;; (kqueue EV_CLEAR, epoll EPOLLET) that a fiber wait makes once per (fd, filter).
;; Run through jolt (wired into host/chez/smoke.sh).
;;
;; An edge-triggered registration reports a change, not a state, so the cases pin
;; what that depends on. An edge that lands while nobody waits must be kept for the
;; next wait (TOKEN), and a fiber that has seen it parks again. forget! must take the registration
;; away, so the next owner of the number starts clean (REUSE), and an edge the
;; poller read for the old owner must not wake the new one (STALE-EDGE). Every waiter on a
;; direction hears an edge (SHARED). cancel! with a crowd parked returns each
;; waiter once (CANCEL-MANY), forget! with waiters and an edge in flight resumes
;; nobody twice (FORGET-STRAGGLER), closing a socket under a leaving read leaves
;; no cancelled mark behind (CLOSE-RACE, every mode). And a busy run must not
;; lose a wakeup (SOAK).
;;
;; Same watchdog shape as poller-direct.clj: a lost wakeup is a hang, so the main
;; thread only watches a deadline and the workload runs on a spawned thread. With
;; JOLT_IO_POLLER=oneshot or poll, or on Windows, there is nothing persistent to
;; test and the case reports OK.
(require '[jolt.io-poller :as p])
(require '[jolt.socket.native :as n])
(require '[jolt.ffi :as ffi])
(require '[clojure.core.async :as a])

(def hang-ms 120000)
(def wake-ms 5000)
(def progress (atom :starting))
(def persistent? @#'jolt.io-poller/persistent?)

(defn- pair []
  (let [[x y] (n/loopback-pair)]
    (p/nonblock! x) (p/nonblock! y)
    [x y]))

(defn- close-pair [x y]
  (p/forget! x) (p/forget! y)
  (n/c-close x) (n/c-close y))

(defn- fail! [what & detail]
  (throw (ex-info (str what) {:detail detail :table (p/debug-state)})))

;; Both read through debug-state, which reads each fd under its own lock: a park
;; publishes its waiter and registers it in one critical section, so a lock-free
;; read could see the waiter before its registration.
(defn- waiters [fd filt]
  (or (get-in (p/debug-state) [:fds fd filt :waiters]) 0))

;; the registrations the kernel holds for fd, off the poller's own table
(defn- registered [fd] (get-in (p/debug-state) [:registered fd] #{}))

(defn- until-parked [fd filt k]
  (loop [i 0]
    (cond (>= (waiters fd filt) k) true
          (> i 500) (fail! "never parked" fd filt k)
          :else (do (Thread/sleep 10) (recur (inc i))))))

(defn- woke? [ch] (= :woke (first (a/alts!! [ch (a/timeout wake-ms)]))))

(defn- park-fiber [fd filt] (a/io-thread (p/wait-ready fd filt) :woke))

(defn- send1! [fd]
  (let [b (doto (ffi/alloc 1) (ffi/write :uint8 1))]
    (try (n/c-send fd b 1 0) (finally (ffi/free b)))))

(defn- drain! [fd]
  (let [b (ffi/alloc 65536)]
    (try (loop []
           (let [[r _] (n/c-recv fd b 65536 0)]
             (when (pos? r) (recur))))
         (finally (ffi/free b)))))

(defn- timed-wait [fd ms]
  (a/<!! (a/io-thread (p/wait-ready fd :read (p/deadline-ms ms)))))

;; ---- TOKEN: an edge with nobody waiting ends the next wait, once ---------------
(defn- case-token []
  (reset! progress :token)
  (let [[x y] (pair)]
    ;; the first wait registers :read
    (let [r (park-fiber x :read)]
      (until-parked x :read 1)
      (when-not (contains? (registered x) :read) (fail! "the first wait did not register"))
      (send1! y)
      (when-not (woke? r) (fail! "the first wait was not woken")))
    (drain! x)
    ;; data arrives while nobody waits: the edge has to be kept
    (send1! y)
    (Thread/sleep 100)
    ;; one fiber: the wait after the edge returns at once, and once that fiber
    ;; has seen the edge, drained again, its next wait parks and times out. (A
    ;; fiber that never waited on the fd may return once more: it reads count 0.)
    (let [[first-wait second-wait]
          (a/<!! (a/io-thread
                  (let [w1 (p/wait-ready x :read (p/deadline-ms 2000))]
                    (drain! x)
                    [w1 (p/wait-ready x :read (p/deadline-ms 50))])))]
      (when-not (nil? first-wait)
        (fail! "a wait after an edge nobody heard did not return at once"))
      (when-not (= :timeout second-wait)
        (fail! "an edge already seen ended a second wait")))
    (close-pair x y)))

;; ---- REUSE: forget! drops the registration and the number starts clean -------
(defn- case-reuse []
  (reset! progress :reuse)
  (let [[x y] (pair)
        r (park-fiber x :read)]
    (until-parked x :read 1)
    (send1! y)
    (when-not (woke? r) (fail! "the wait was not woken"))
    (close-pair x y)
    (when (seq (registered x)) (fail! "forget! left a registration" x))
    ;; the next pair usually gets the same numbers back; either way it must work
    (let [[x2 y2] (pair)
          r2 (park-fiber x2 :read)]
      (until-parked x2 :read 1)
      (send1! y2)
      (when-not (woke? r2) (fail! "a wait on a reused fd number was not woken" {:old x :new x2}))
      (close-pair x2 y2))))

;; ---- STALE-EDGE: an edge read for a forgotten record wakes nobody -------------
;; The poller takes an event out of the kernel and only then looks its fd up. If
;; the owner forgot the fd in between and the number has a new owner parked on
;; it, the lookup finds the NEW record: the old edge woke a wait it was never for
;; (FORGET-STRAGGLER's "never parked" on a slow runner). The race is replayed
;; here by handing the poller's event step the old record's event directly.
(def ^:private rec-of @#'jolt.io-poller/rec-of)
(def ^:private process-events! @#'jolt.io-poller/process-events-persistent!)

(defn- case-stale-edge []
  (reset! progress :stale-edge)
  (let [[x y] (pair)
        r (park-fiber x :read)]
    (until-parked x :read 1)
    (let [old-ev [x :read (:gen (rec-of x))]]
      ;; the owner skipped cancel!, so forget! wakes the wait
      (p/forget! x)
      (when-not (woke? r) (fail! "forget! did not wake the wait"))
      ;; the fd's next owner (the same number, still open) parks
      (let [r2 (park-fiber x :read)]
        (until-parked x :read 1)
        (let [woken (process-events! [old-ev])]
          (doseq [f woken] (jolt.host/fiber-resume f))
          (when (seq woken)
            (fail! "an edge queued for a forgotten record woke the next owner's wait"
                   {:event old-ev :gen (:gen (rec-of x))})))
        (send1! y)
        (when-not (woke? r2) (fail! "the next owner's wait was not woken by its own edge"))))
    (close-pair x y)))

;; ---- SHARED: two waiters on one direction both hear the edge -----------------
(defn- case-shared []
  (reset! progress :shared)
  (let [[x y] (pair)
        r1 (park-fiber x :read)
        r2 (park-fiber x :read)]
    (until-parked x :read 2)
    (send1! y)
    (when-not (and (woke? r1) (woke? r2)) (fail! "an edge woke only one of two waiters"))
    (close-pair x y)))

;; ---- LATE: an edge that woke another waiter still ends a wait whose syscall
;; came before it. B's recv answers EAGAIN, then A parks and the edge wakes A;
;; only now does B commit its wait. B must not park: nothing else will come.
;; (The two-readers-at-EOF hang in socket-test: A read the FIN and finished, B
;; parked behind it forever.) B first sits through one shared edge, so what it
;; relies on is the edge it saw, not a fresh fiber's first wait.
(defn- case-late []
  (reset! progress :late)
  (let [[x y] (pair)
        a-woke (promise) a-go (promise) eagain (promise) b-go (promise)
        ;; A and B each one fiber, so each has seen the first edge
        a (a/io-thread
           (p/wait-ready x :read)
           (deliver a-woke true)
           @a-go
           (p/wait-ready x :read)
           :woke)
        b (a/io-thread
           (p/wait-ready x :read)
           (drain! x)
           (let [buf (ffi/alloc 1)
                 [r e] (try (n/c-recv x buf 1 0) (finally (ffi/free buf)))]
             (deliver eagain (and (neg? r) (n/eagain? e))))
           @b-go
           (or (p/wait-ready x :read (p/deadline-ms 2000)) :returned))]
    (until-parked x :read 2)
    (send1! y)
    (when-not (deref a-woke wake-ms false) (fail! "the shared edge did not wake A"))
    (when-not (deref eagain wake-ms false) (fail! "B's recv did not answer EAGAIN"))
    (deliver a-go true)
    (until-parked x :read 1)
    (send1! y)
    (when-not (woke? a) (fail! "the edge did not wake A"))
    (deliver b-go true)
    (let [r (first (a/alts!! [b (a/timeout wake-ms)]))]
      (when-not (= :returned r)
        (fail! "a wait whose syscall came before the edge parked" {:result r})))
    (close-pair x y)))

;; ---- SEEN-CAP: fibers that each wait once on a quiet fd are not kept ----------
;; Each reads a count of its own for the edge it missed, and holding every one of
;; them until the next edge kept a finished fiber per timed accept.
(defn- case-seen-cap []
  (reset! progress :seen-cap)
  (let [[x y] (pair) r (park-fiber x :read)]
    (until-parked x :read 1)
    (send1! y)
    (when-not (woke? r) (fail! "the wait was not woken"))
    (dotimes [_ 200] (timed-wait x 1))
    (let [n (count (:seen (:read @(:st (rec-of x)))))]
      (when (> n 66) (fail! "a quiet fd keeps every fiber that waited on it" n)))
    (close-pair x y)))

;; ---- CANCEL-MANY: cancel! with a crowd parked on one fd, under load -----------
;; Fibers with and without deadlines and an OS thread wait on x while another pair
;; keeps the poller delivering edges; cancel! must return each exactly once. A
;; second resume would land on the fiber's next park, so each one parks next on a
;; quiet fd z with a 300 ms deadline: a stray resume ends that wait early.
(defn- after-wake-quiet [z]
  (let [t0 (System/currentTimeMillis)
        r (p/wait-ready z :read (p/deadline-ms 300))]
    [r (- (System/currentTimeMillis) t0)]))

(defn- check-quiet! [what results]
  (doseq [[r ms] results]
    (when-not (and (= :timeout r) (>= ms 280))
      (fail! (str what ": a woken fiber was resumed again") {:result r :ms ms}))))

(defn- churn! [stop]
  (let [[u v] (pair)]
    (future (while (not @stop) (send1! v) (drain! u) (Thread/sleep 1))
            (close-pair u v))))

(defn- collect [chans what]
  (mapv (fn [c] (let [[v port] (a/alts!! [c (a/timeout (+ wake-ms 1000))])]
                  (if (= port c) v (fail! (str what ": a waiter never returned")))))
        chans))

(defn- case-cancel-many []
  (reset! progress :cancel-many)
  (let [[x y] (pair) [z zz] (pair)
        stop (atom false) churn (churn! stop)
        plain (vec (repeatedly 24 #(a/io-thread (p/wait-ready x :read) (after-wake-quiet z))))
        timed (vec (repeatedly 8 #(a/io-thread (p/wait-ready x :read (p/deadline-ms (+ 20 (rand-int 60))))
                                               (after-wake-quiet z))))
        th (future (p/wait-thread x :read) :thread)]
    (until-parked x :read 24)
    (Thread/sleep 100)
    (p/cancel! x)
    (check-quiet! "cancel-many" (collect (into plain timed) "cancel-many"))
    (when-not (= :thread (deref th wake-ms nil)) (fail! "cancel! did not wake the thread waiter"))
    (when-not (zero? (waiters x :read)) (fail! "cancel! left waiters" (waiters x :read)))
    (when-not (nil? (timed-wait x 2000)) (fail! "a wait on a cancelled fd parked"))
    (reset! stop true) @churn
    (close-pair x y) (close-pair z zz)
    (when (seq (:cancelled (p/debug-state))) (fail! "forget! left a cancelled mark"))))

;; ---- FORGET-STRAGGLER: forget! with fibers still parked, then the number reused --
;; An owner that skips cancel! leaves forget! to wake its waiters. The dropped
;; record must not resume them a second time, and the next owner of the number
;; must start clean.
(defn- case-forget-straggler []
  (reset! progress :forget-straggler)
  (let [[z zz] (pair) stop (atom false) churn (churn! stop)]
    (dotimes [i 200]
      (let [[x y] (pair)
            ws (vec (concat (repeatedly 6 #(a/io-thread (p/wait-ready x :read) (after-wake-quiet z)))
                            (repeatedly 4 #(a/io-thread (p/wait-ready x :read (p/deadline-ms (+ 120 (rand-int 60))))
                                                        (after-wake-quiet z)))))]
        (until-parked x :read 10)
        ;; an edge in flight as forget! runs: the poller can be holding the
        ;; record, blocked on its lock, and must find no one left to resume
        (send1! y)
        (p/forget! x)
        (n/c-close x) (p/forget! y) (n/c-close y)
        (let [[x2 y2] (pair) r (park-fiber x2 :read)]
          (until-parked x2 :read 1)
          (send1! y2)
          (when-not (woke? r) (fail! "a wait on a reused number was not woken" {:round i :old x :new x2}))
          (check-quiet! "forget-straggler" (collect ws "forget-straggler"))
          (close-pair x2 y2))))
    (reset! stop true) @churn
    (close-pair z zz)))

;; ---- SOAK: many pairs ping-ponging, no wakeup lost ---------------------------
(defn- case-soak []
  (reset! progress :soak)
  (let [pairs 64 k 300
        ps (vec (repeatedly pairs pair))
        rd (fn [fd b]
             (loop []
               (let [[r e] (n/c-recv fd b 16 0)]
                 (if (and (neg? r) (n/eagain? e))
                   (do (p/wait-ready fd :read) (recur))
                   r))))
        chans (vec (mapcat (fn [[x y]]
                             [(a/io-thread (let [b (ffi/alloc 16)]
                                             (dotimes [_ k] (n/c-send x b 1 0) (rd x b))
                                             (ffi/free b)) :ping)
                              (a/io-thread (let [b (ffi/alloc 16)]
                                             (dotimes [_ k] (rd y b) (n/c-send y b 1 0))
                                             (ffi/free b)) :echo)])
                           ps))]
    (doseq [[i c] (map-indexed vector chans)]
      (when (nil? (first (a/alts!! [c (a/timeout (* 6 wake-ms))])))
        (fail! "a ping-pong stalled" {:chan i})))
    (doseq [[x y] ps] (close-pair x y))))

;; ---- CLOSE-RACE: closing a socket while its last read leaves (every mode) -----
;; close marks the socket closed and then cancels its fd. If the read it raced
;; left in between and released the fd, the cancel landed on a closed number and
;; left a cancelled mark for whoever opened it next. With everything closed, no
;; mark may remain.
(defn- case-close-race []
  (reset! progress :close-race)
  (let [lo (java.net.InetAddress/getLoopbackAddress)
        server (java.net.ServerSocket. 0 50 lo)]
    (dotimes [i 300]
      (let [client (java.net.Socket. lo (.getLocalPort server))
            conn (.accept server)
            rd (a/io-thread (try (.read (.getInputStream conn)) (catch Exception _ :closed)))
            go (promise)
            w (future @go (.write (.getOutputStream client) 1))
            c (future @go (.close conn))]
        (Thread/sleep (rand-int 3))
        (deliver go true)
        (deref w wake-ms nil) (deref c wake-ms nil)
        (when (nil? (first (a/alts!! [rd (a/timeout wake-ms)]))) (fail! "close-race: the read never returned" i))
        (.close client)))
    (.close server)
    (Thread/sleep 50)
    (when (seq (:cancelled (p/debug-state)))
      (fail! "close-race: a cancel landed on a released fd" (:cancelled (p/debug-state))))))

(def outcome (atom nil))
(.start (Thread. (fn []
                   (reset! outcome
                           (try
                             (when persistent?
                               (case-token)
                               (case-reuse)
                               (case-stale-edge)
                               (case-shared)
                               (case-late)
                               (case-seen-cap)
                               (case-cancel-many)
                               (case-forget-straggler)
                               (case-soak))
                             (case-close-race)
                             :ok
                             (catch Throwable t
                               (str (ex-message t) " " (pr-str (ex-data t)))))))))

(let [deadline (+ (System/currentTimeMillis) hang-ms)]
  (loop []
    (Thread/sleep 25)
    (let [o @outcome]
      (cond
        (= o :ok) (do (println "POLLER-PERSISTENT OK" (if persistent? "persistent" "not persistent: skipped"))
                      (System/exit 0))
        o (do (println "POLLER-PERSISTENT FAILED in" (pr-str @progress) ":" o) (System/exit 1))
        (< (System/currentTimeMillis) deadline) (recur)
        :else (do (println "POLLER-PERSISTENT HUNG at" (pr-str @progress)
                           (pr-str (p/debug-state)))
                  (System/exit 1))))))
