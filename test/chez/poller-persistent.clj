;; test/chez/poller-persistent.clj — the persistent, edge-triggered registration
;; (kqueue EV_CLEAR, epoll EPOLLET) that a fiber wait makes once per (fd, filter).
;; Run through jolt (wired into host/chez/smoke.sh).
;;
;; An edge-triggered registration reports a change, not a state, so the cases pin
;; what that depends on. An edge that lands while nobody waits must be kept for the
;; next wait (TOKEN), and spent once it is used. forget! must take the registration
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

(defn- waiters [fd filt]
  (or (get-in (p/debug-state) [:fds fd filt :waiters]) 0))

;; the registrations the kernel holds for fd, off the poller's own table
(defn- registered [fd] (get-in @@#'jolt.io-poller/state [:registered fd] #{}))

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
    (when-not (nil? (timed-wait x 2000))
      (fail! "a wait after an edge nobody heard did not return at once"))
    ;; the token is spent: drained again, the next wait parks and times out
    (drain! x)
    (when-not (= :timeout (timed-wait x 50))
      (fail! "a spent token ended a second wait"))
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
