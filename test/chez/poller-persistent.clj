;; test/chez/poller-persistent.clj — the persistent, edge-triggered registration
;; (kqueue EV_CLEAR, epoll EPOLLET) that a fiber wait makes once per (fd, filter).
;; Run through jolt (wired into host/chez/smoke.sh).
;;
;; An edge-triggered registration reports a change, not a state, so the cases pin
;; what that depends on. An edge that lands while nobody waits must be kept for the
;; next wait (TOKEN), and a fiber that has seen it parks again. forget! must take the registration
;; away, so the next owner of the number starts clean (REUSE). Every waiter on a
;; direction hears an edge (SHARED). And a busy run must not lose a wakeup (SOAK).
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

;; Both read under the poller's lock. commit-wait! publishes a waiter and then
;; registers it in one critical section, so a lock-free read could see the
;; waiter before its registration.
(def ^:private pm @#'jolt.io-poller/pm)

(defn- waiters [fd filt]
  (locking pm (or (get-in (p/debug-state) [:fds fd filt :waiters]) 0)))

;; the registrations the kernel holds for fd, off the poller's own table
(defn- registered [fd] (locking pm (get-in @@#'jolt.io-poller/state [:registered fd] #{})))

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

(def outcome (atom nil))
(.start (Thread. (fn []
                   (reset! outcome
                           (try
                             (when persistent?
                               (case-token)
                               (case-reuse)
                               (case-shared)
                               (case-late)
                               (case-soak))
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
