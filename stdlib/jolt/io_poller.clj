;; jolt.io-poller — one readiness poller per process (kqueue on macOS, epoll on
;; Linux, WSAPoll on Windows) behind one internal interface, plus the fd-level syscall helpers the
;; socket layer needs (fibers R8, epic jolt-nvpr.8 — sockets + poller half).
;;
;; Why this exists: a blocking call on a fiber PINTS its carrier, and since
;; continuations cannot migrate (R0(d)), the fibers queued behind it are
;; stranded. So the socket layer sets O_NONBLOCK, and on EAGAIN asks this module
;; to wait for readiness — parking the fiber (via the jolt.host seams installed
;; in host/chez/java/fibers-async.ss) when there is a current fiber, and doing a
;; plain blocking kevent/epoll_wait on this thread when there is not. Same
;; user-facing code either way.
;;
;; The poller thread blocks in kevent/epoll_wait with the :blocking marker
;; (__collect_safe). That is measured, not theoretical: a thread inside a
;; foreign call that is not collect-safe stays ACTIVE for Chez's stop-the-world
;; collector, and a collection from another thread then fails outright with
;; "cannot collect when multiple threads are active" — a poller that is not
;; collect-safe stops the whole process from collecting for as long as it waits,
;; which is nearly always. The R8 gate asserts a full collect succeeds while the
;; poller is blocked.
;;
;; A fiber registers its wait itself, with a one-shot kevent or epoll_ctl, while the
;; poller may be blocked in its wait: the kernel takes changes from any thread, and
;; a readiness that already holds fires as soon as the registration lands. So a park
;; does not wake the poller, and a registration has nothing to retire: it is gone
;; once it fires. Never a timed poll, never a sleep in the wait path. (A timed wait
;; — SO_TIMEOUT, a timed connect — bounds the WAITER, not the poller: see
;; wait-ready's deadline arity.) WSAPoll has no kernel-held set, so that backend
;; still wakes its round through a control pipe; see wsapoll-round.
;;
;; Locking. With persistent registration (the kqueue/epoll default) each fd has a
;; record of its own (fd-recs) with its own monitor, and a park, a wake, a timeout,
;; cancel! and forget! on the fd serialize on that monitor alone: two fds never
;; contend. Otherwise (JOLT_IO_POLLER=oneshot, the WSAPoll backend) the table
;; (fds, pending, pipe) is mutated under ONE monitor, pm, which also guards poller
;; start-up. Either way the fiber's commit-to-park (jolt.host/fiber-park-commit!)
;; runs under the lock the wake reads the waiters under, and the wake resumes the
;; fibers it collected AFTER releasing it — the R3 deliver-vs-park race, closed the
;; same way alt-deliver! closes it. Both locks are leaves in the lock chain:
;; nothing the park path does takes the run-queue mutex.
;;
;; What this file CANNOT do, and does not have to. The channel ops bracket their
;; commit and their switch in disable-interrupts, because between the two the fiber
;; is marked but has not left, and a preemption there takes the commit apart. This
;; file is Clojure and has no such bracket: wait-fiber commits under pm and switches
;; after releasing it, so the gap is open here by construction. The scheduler closes
;; it instead — jolt-fiber-preempt-handler refuses to preempt a fiber that is not
;; 'running, which is exactly the set of fibers that have committed to a transition
;; they have not finished (jolt-9d3m, and fibers-preempt-test.ss section 12). So the
;; order below matters and the interrupt state does not: commit under pm, release,
;; then switch.

(ns ^{:jolt.api/internal true} jolt.io-poller
  (:require [jolt.ffi :as ffi]
            [jolt.socket.native :as native]
            [clojure.string :as str]))

(ffi/load-library)

;; -- platform constants --------------------------------------------------------
;; EAGAIN/EWOULDBLOCK share one value on both platforms; O_NONBLOCK, the socket
;; error option and the connect-in-progress errno do not.
(def ^:private os-name
  (str/lower-case (or (System/getProperty "os.name") "")))
(def ^:private macos?   (str/includes? os-name "mac"))
;; Windows has neither kqueue nor epoll; its backend is WSAPoll, which is not a
;; translation of the other two. WSAPoll is a stateless poll rather than a
;; kernel-held registration set, so each round hands it the whole set — every
;; (fd, filter) with a parked waiter — rebuilt from :fds, and there is no
;; changelist and nothing to delete: an fd whose waiters were woken is simply
;; not in the next round's set. Its wake channel is a loopback socket pair
;; (native/loopback-pair), since WSAPoll accepts only sockets. See wsapoll-round.
(def ^:private windows? (str/includes? os-name "win"))

;; Which backend this process uses. JOLT_IO_POLLER=poll selects the WSAPoll one
;; on POSIX too, where native/c-poll is poll(2) with the same contract: that is
;; how the Windows backend runs under the POSIX gates (make fiberspoll),
;; rather than only on a Windows runner.
(def ^:private poll-backend?
  (or windows? (= "poll" (jolt.host/getenv "JOLT_IO_POLLER"))))

;; How kqueue and epoll hold a fiber's wait. Persistent (the default): the first
;; fiber wait on a direction of an fd registers that direction once, edge-triggered
;; (EV_CLEAR, EPOLLET), and it stays until forget!, so later parks make no syscall
;; and the poller re-arms nothing. JOLT_IO_POLLER=oneshot keeps the one-shot
;; registration every park used to make.
;;
;; Edge-triggered is sound here because every wait follows a syscall that answered
;; EAGAIN (or a connect in progress): the fd is drained, so the next edge is the
;; next readiness -- for the fiber whose syscall that was. A wait must also end
;; at once when an edge was delivered after its syscall, whoever that edge woke:
;; two fibers reading one socket, B's recv answers EAGAIN, the FIN's edge wakes A,
;; A reads EOF and leaves, and B, committing only now, would park forever. So each
;; (fd, filter) counts its edges, and the poller keeps the count each fiber last
;; saw (when an edge woke it, or when a wait of its found the count moved). That
;; count is never newer than the fiber's latest syscall, so a wait that finds the
;; count unchanged since may park, and one that finds it moved retries. A fiber
;; with no count reads 0: at worst one extra retry, so the table may drop entries.
;; Each direction is registered on its own first wait, not both up front: a write
;; registration fires whenever the send buffer drains, which on a socket that never
;; waits to write is a poller round per response for nothing.
(def ^:private persistent?
  (and (not poll-backend?) (not= "oneshot" (jolt.host/getenv "JOLT_IO_POLLER"))))

(def ^:private F-GETFL 3)
(def ^:private F-SETFL 4)
(def ^:private O-NONBLOCK (if macos? 0x4 0x800))
(def ^:private EAGAIN (if macos? 35 11))
(def ^:private EINTR 4)
(def ^:private EINPROGRESS (if macos? 36 115))
(def ^:private EALREADY (if macos? 37 114))
(def ^:private SOL-SOCKET (if macos? 0xffff 1))
(def ^:private SO-ERROR (if macos? 0x1007 4))

;; -- syscalls -----------------------------------------------------------------
(ffi/defcfn c-fcntl "fcntl" [:int :int :varargs :int] :int)
(ffi/defcfn c-close "close" [:int] :int)
(ffi/defcfn c-write "write" [:int :pointer :size_t] :ssize_t)
(ffi/defcfn c-getsockopt "getsockopt" [:int :int :int :pointer :pointer] :int)
;; macOS: kqueue/kevent. kevent's timeout is a NULL-able pointer; NULL (via
;; ffi/null means wait forever. :blocking => __collect_safe.
(ffi/defcfn c-kqueue "kqueue" [] :int)
(ffi/defcfn c-kevent "kevent" [:int :pointer :int :pointer :int :pointer] :int :blocking)
;; The same call for a registration: no event list, so it returns at once and has
;; no need to be collect-safe. Answers [result errno].
(ffi/defcfn c-kevent-change "kevent" [:int :pointer :int :pointer :int :pointer] :int
  {:capture-native-error true})
;; Linux: epoll. epoll_wait's timeout is milliseconds; -1 means forever.
(ffi/defcfn c-epoll-create1 "epoll_create1" [:int] :int)
(ffi/defcfn c-epoll-ctl "epoll_ctl" [:int :int :int :pointer] :int)
(ffi/defcfn c-epoll-wait "epoll_wait" [:int :pointer :int :int] :int :blocking)
(ffi/defcfn c-eventfd "eventfd" [:uint :int] :int)

;; -- fd helpers (the socket layer's syscall surface) ---------------------------
(defn errno [] (ffi/errno))
;; errno is only meaningful until the next thing that can set it, and reading it
;; is itself a foreign call -- so a caller that asks two questions about one
;; syscall can get two different answers. Capture the value ONCE at the call site
;; and pass it in; the no-arg forms remain for a caller that reads it directly.
(defn eagain? ([] (= EAGAIN (errno))) ([e] (= EAGAIN e)))
(defn eintr? ([] (= EINTR (errno))) ([e] (= EINTR e)))
(defn connect-pending? [e] (or (= EINPROGRESS e) (= EALREADY e)))
(defn available?
  "Whether this platform has a readiness backend: kqueue on macOS, epoll on
  Linux, WSAPoll on Windows. A caller that needs to park on readiness — a
  server running a fiber per connection — asks before it relies on one."
  []
  true)
(defn nonblock! [fd]
  ;; On Windows this must be a SOCKET: FIONBIO is the only non-blocking switch
  ;; there, and WSAPoll, which waits for it, takes nothing else.
  (if poll-backend?
    (native/set-blocking! fd false)
    (let [f (c-fcntl fd F-GETFL 0)]
      (c-fcntl fd F-SETFL (bit-or f O-NONBLOCK)))))
(defn so-error [fd]
  (let [v (ffi/alloc 4) lenp (ffi/alloc 4)]
    (try
      (ffi/write lenp :int 4)
      (if (neg? (c-getsockopt fd SOL-SOCKET SO-ERROR v lenp)) -1 (ffi/read v :int 0))
      (finally (ffi/free v) (ffi/free lenp)))))

;; -- kqueue / epoll behind one interface ---------------------------------------
(def ^:private EVFILT-READ -1)
(def ^:private EVFILT-WRITE -2)
(def ^:private EV-ADD 1)
(def ^:private EV-ONESHOT 0x10)
(def ^:private EV-CLEAR 0x20)
(def ^:private EVFILT-USER -10)
(def ^:private NOTE-TRIGGER 0x01000000)
(def ^:private EFD-NONBLOCK 0x800)
(def ^:private EFD-CLOEXEC 0x80000)
(def ^:private KEVENT-SIZE 32)      ; struct kevent: uptr ident @0, i16 filter @8, u16 flags @10, u32 fflags @12, iptr data @16, ptr udata @24
(def ^:private EPOLLIN 0x1)
(def ^:private EPOLLOUT 0x4)
(def ^:private EPOLL-ADD 1)
(def ^:private EPOLL-MOD 3)
(def ^:private EPOLLONESHOT 0x40000000)
(def ^:private EPOLLET 0x80000000)
(def ^:private EV-DELETE 2)
(def ^:private EPOLL-DEL 2)
;; struct epoll_event's layout is ARCHITECTURE-DEPENDENT. The kernel UAPI marks it
;; EPOLL_PACKED only on x86_64 — there it is 12 bytes, u32 events @0 and the u64
;; data @4. Everywhere else (aarch64, and every other Linux port) the u64 is
;; naturally aligned: 16 bytes with events @0, four bytes of padding, and data @8.
;;
;; Hardcoding the x86_64 numbers made an aarch64 Linux poller read the fd out of the
;; padding, so every event named an fd nobody was waiting on and was dropped —
;; and epoll is level-triggered, so the same readiness was re-reported immediately
;; and the loop span at 100% of a core reporting nothing. All fiber socket I/O on
;; ARM Linux hung. Verified against the C struct on both arches rather than assumed.
;; The 12-byte layout is the x86 family's: x86_64 because the kernel packs it
;; there, and 32-bit x86 because a u64 aligns to 4 so no padding is needed anyway.
;; Everything else pads. os.arch is the JVM's spelling — "amd64", "aarch64", "x86".
(def ^:private epoll-packed?
  (contains? #{"amd64" "x86_64" "x86" "i386" "i686"}
             (str/lower-case (or (System/getProperty "os.arch") ""))))
(def ^:private EPOLL-EVENT-SIZE (if epoll-packed? 12 16))
(def ^:private EPOLL-DATA-OFFSET (if epoll-packed? 4 8))

(defn- ev-fd [buf i]
  (if macos?
    (ffi/read buf :uptr (* i KEVENT-SIZE))
    (ffi/read buf :uint (+ (* i EPOLL-EVENT-SIZE) EPOLL-DATA-OFFSET))))

;; The generation of the record that registered the event (persistent mode): the
;; kevent's udata, or the high half of epoll_data. 0 from a one-shot registration.
(defn- ev-gen [buf i]
  (if macos?
    (ffi/read buf :uptr (+ (* i KEVENT-SIZE) 24))
    (ffi/read buf :uint (+ (* i EPOLL-EVENT-SIZE) EPOLL-DATA-OFFSET 4))))

;; WHICH filter fired. Read it back off the event: the u32 at offset 8 is filter in
;; the low half, flags in the high half (see kevent-put!). epoll reports a mask
;; instead, at offset 0.
(defn- ev-filts [buf i]
  (if macos?
    (if (= (bit-and (ffi/read buf :uint (+ (* i KEVENT-SIZE) 8)) 0xffff)
           (bit-and EVFILT-WRITE 0xffff))
      [:write] [:read])
    ;; epoll reports a MASK, and one event carries both directions whenever both are
    ;; ready — a socket with data to read and room to write reports EPOLLIN|EPOLLOUT
    ;; in a single event. Answering with one filter dropped the other direction's
    ;; readiness on the floor: its waiters were not resumed.
    ;;
    ;; EPOLLERR/EPOLLHUP arrives with neither direction bit set. Both directions have
    ;; to hear that, or whichever one is parked sleeps through the fd's death; the
    ;; woken fiber retries and surfaces the error through its own read/write.
    (let [m (ffi/read buf :uint (* i EPOLL-EVENT-SIZE))
          rd (pos? (bit-and m EPOLLIN))
          wr (pos? (bit-and m EPOLLOUT))]
      (cond (and rd wr) [:read :write]
            wr [:write]
            rd [:read]
            :else [:read :write]))))

(defn- kevent-put!
  ([buf i fd filt flags] (kevent-put! buf i fd filt flags 0 0))
  ([buf i fd filt flags fflags] (kevent-put! buf i fd filt flags fflags 0))
  ([buf i fd filt flags fflags udata]
   (let [o (* i KEVENT-SIZE)]
     (ffi/write buf :uptr fd o)
     (ffi/write buf :int (bit-or (bit-and filt 0xffff) (bit-shift-left flags 16)) (+ o 8))
     (ffi/write buf :uint fflags (+ o 12))
     (ffi/write buf :int64 0 (+ o 16))
     (ffi/write buf :uptr udata (+ o 24)))))

(defn- ep-ctl! [ep op fd filt]
  (let [ev (ffi/alloc EPOLL-EVENT-SIZE)]
    (try
      (ffi/write ev :uint (if (= filt :read) EPOLLIN EPOLLOUT))
      (ffi/write ev :uint fd EPOLL-DATA-OFFSET)        ; epoll_data_t.fd — u64 low half
      (ffi/write ev :uint 0 (+ EPOLL-DATA-OFFSET 4))
      (c-epoll-ctl ep op fd ev)
      (finally (ffi/free ev)))))

;; One-shot registration, stating the whole fd: an epoll registration is per fd and
;; carries both directions in one events word, so two waiters on the two directions
;; of a socket are one registration with EPOLLIN|EPOLLOUT. MOD re-arms what an earlier
;; wait left in the set; ENOENT means the fd has none, so ADD. Readiness that already
;; holds is reported as soon as either lands. Negative when the kernel refused it.
(defn- ep-arm! [ep fd filts]
  (let [ev (ffi/alloc EPOLL-EVENT-SIZE)]
    (try
      (ffi/write ev :uint (reduce (fn [m f] (bit-or m (if (= f :read) EPOLLIN EPOLLOUT)))
                                  EPOLLONESHOT filts) 0)
      (ffi/write ev :uint fd EPOLL-DATA-OFFSET)
      (ffi/write ev :uint 0 (+ EPOLL-DATA-OFFSET 4))
      (let [r (c-epoll-ctl ep EPOLL-MOD fd ev)]
        (if (neg? r) (c-epoll-ctl ep EPOLL-ADD fd ev) r))
      (finally (ffi/free ev)))))

;; -- the poller table ----------------------------------------------------------
;; One monitor serializes everything a fiber and the poller thread share:
;;   :fds      {fd {filt {:waiters [fiber ...]}}}   filt = :read|:write
;;   :pending  {fd #{filt ...}}  ; WSAPoll only: a waiter its round has not seen yet
;;   :pipe     [r w]       ; WSAPoll only: wakes the round
;;   :kq       n           ; the poller's kqueue / epoll fd
;;   :cancelled #{fd ...}  ; closing: every wait on the fd returns at once
;;   :threads  {fd #{handle ...}}  ; thread waiters' wake handles (wait-thread)
;; (Persistent mode keeps none of :fds, :cancelled or :threads here: an fd's wait
;; state is its record's, below.)
;;
;; Both are keyed by (fd, FILTER), not by fd, because that is what a registration
;; actually is: kqueue keys a registration by (ident, filter), and the two
;; directions of one socket are independent readiness facts. Keying by fd alone
;; lost registrations and delivered wakeups to the wrong waiter:
;;
;;   One filter per fd, with the wake skipped when the fd was already present, meant
;;   a fiber waiting to WRITE an fd that another fiber had just queued a READ for was
;;   never registered with the kernel at all: no event for it could ever arrive.
;;   Reachable state (fd registered for read only, nothing pending, a write-waiter
;;   parked) confirmed by model-checking the protocol.
;;
;;   :waiters was one flat list per fd, so process-events! resumed EVERY waiter on
;;   an fd whichever filter fired. A read event woke the write-waiters too; they
;;   retried, got EAGAIN and re-registered. That is what masked the bug above
;;   whenever read traffic happened to arrive, and it is why the hang needs a
;;   full-duplex fd whose peer is silent to show itself.
;;
(def ^:private pm (Object.))
(def ^:private state (atom {:fds {} :pending {} :pipe nil :kq nil :started? false
                            :cancelled #{} :threads {}}))

;; how many times the poller entered its blocking wait — the R8 gate-3 handle
(def waits (atom 0))

;; How many edges reached the poller with nobody waiting and became a ready token
;; (persistent registration only). epoll's edge-triggered mode reports an edge even
;; when the fd's owner has since read the data without waiting; kqueue checks the
;; filter again before it reports one, so there it stays near zero.
(def idle-edges (atom 0))

;; -- per-fd records (persistent registration) ----------------------------------
;; Persistent mode keeps an fd's whole wait state on a record of its own, so a
;; park and a wake contend only when they are on the same fd (#2209). The record
;; is {:lock monitor :gen n :st (volatile! {...})}, its state read and written only
;; under :lock (:gen never changes):
;;   :read / :write  a slot: {:waiters [fiber ...] :edges n :seen {fiber n}}
;;   :cancelled?     closing: every wait on the fd returns at once
;;   :threads        thread waiters' wake handles (wait-thread)
;;   :registered     the filters the kernel holds for the fd
;; fd-recs maps fd -> record and is read without a lock; a record is added on the
;; fd's first wait (or cancel!) and removed by forget!, which its owner calls only
;; once nothing is using the fd. A straggler that still holds a dropped record
;; finds it cancelled and empty, so it neither parks on it nor is resumed by it.
;;
;; :gen tells a record from the next one on the same number. The kernel hands the
;; poller an event before the poller looks its fd up, and in between the owner can
;; forget! the fd and a new owner of the number park on a fresh record: looked up
;; by fd alone, the old edge would wake a wait it was never for. So a registration
;; carries its record's :gen (kevent udata, the high half of epoll_data), and an
;; event whose :gen is not the current record's is dropped. 32 bits: epoll_data
;; has room for no more beside the fd, and a wrap would need 2^32 records made
;; between an event's read and its lookup.
(def ^:private fd-recs (atom {}))
(def ^:private rec-gen (atom 0))

(defn- new-rec []
  {:lock (Object.)
   :gen (bit-and (swap! rec-gen inc) 0xffffffff)
   :st (volatile! {:read nil :write nil :cancelled? false :threads #{} :registered #{}})})

(defn- rec-of [fd] (get @fd-recs fd))

;; the record an event of generation GEN was registered for, or nil once forgotten
(defn- rec-of-event [fd gen]
  (let [rec (rec-of fd)]
    (when (and rec (== gen (:gen rec))) rec)))

(defn- rec-for! [fd]
  (or (rec-of fd)
      (do (swap! fd-recs (fn [m] (if (contains? m fd) m (assoc m fd (new-rec)))))
          (rec-of fd))))

(defn- pipe-read! [] (first (:pipe @state)))
;; The "pipe" is a loopback socket pair, as WSAPoll accepts only sockets, read and
;; written with recv/send; both ends are non-blocking, so a full wake channel drops
;; the byte (one byte already queued wakes the poller just as well) and draining
;; stops at WSAEWOULDBLOCK.
(defn- pipe-write! []
  (let [w (second (:pipe @state))]
    (when w
      (let [b (ffi/alloc 1)]
        (try (ffi/write b :uint8 1)
             (native/c-send w b 1 0)
             (finally (ffi/free b)))))))

(defn- open-wake-pair! []
  (let [[r w] (native/loopback-pair)]
    (native/set-blocking! r false)
    (native/set-blocking! w false)
    (swap! state assoc :pipe [r w])))

;; Under pm, as every pipe-write! is, so no writer holds the old pair's fds
;; while they are closed.
(defn- drain-pipe! []
  (let [r (pipe-read!) b (ffi/alloc 64)]
    (try
      (loop []
        (let [[n e] (native/c-recv r b 64 0)]
          (cond
            (pos? n) (recur)
            (and (neg? n) (or (native/eagain? e) (native/eintr? e))) nil
            ;; end of stream or a hard error: the pair is dead (reset by
            ;; something outside), and its read end would report ready on
            ;; every round from now on — a spinning poller. Replace it.
            :else (let [[_ w] (:pipe @state)]
                    (open-wake-pair!)
                    (native/c-close r)
                    (native/c-close w)))))
      (finally (ffi/free b)))))

;; The directions of fd with a fiber parked on them. Under pm.
(defn- parked-filts [fd]
  (into #{} (keep (fn [[filt e]] (when (seq (:waiters e)) filt)))
        (get-in @state [:fds fd])))

;; Persistent: an (fd, filt) entry after an edge -- one more edge, every waiter
;; woken and recorded as having seen it. :seen is dropped when it grows past
;; seen-cap (fibers that waited once and left); a fiber with no entry reads 0
;; and at worst retries once.
(def ^:private seen-cap 64)
(defn- capped-seen [e]
  (let [seen (:seen e)]
    (if (or (nil? seen) (> (count seen) seen-cap)) {} seen)))
(defn- count-edge [e ws]
  (let [n (inc (get e :edges 0))
        seen (capped-seen e)]
    (assoc e :edges n :waiters []
           :seen (if (== 1 (count ws)) (assoc seen (nth ws 0) n) (reduce (fn [m f] (assoc m f n)) seen ws)))))

;; Persistent: each event takes only its own fd's lock. An fd forgotten since the
;; kernel queued the edge has no record, or a newer one (another :gen), and
;; nothing to count the edge on.
(defn- process-events-persistent! [evs]
  (reduce (fn [woken [fd filt gen]]
            (if-let [rec (rec-of-event fd gen)]
              (locking (:lock rec)
                (let [st @(:st rec)
                      ws (get-in st [filt :waiters])]
                  (if (or (seq ws) (contains? (:registered st) filt))
                    (do (when (empty? ws) (swap! idle-edges inc))
                        (vswap! (:st rec) update filt count-edge ws)
                        (into woken ws))
                    woken)))
              woken))
          [] evs))

(defn- process-events! [evs]
  ;; under pm: for each (fd, filter) that fired, collect + clear THAT filter's
  ;; waiters; the control pipe just gets drained. Returns the woken fibers.
  ;;
  ;; Only the fired filter's waiters are resumed. Resuming an fd's whole waiter list
  ;; woke the other direction's fibers on every event — they retried, got EAGAIN and
  ;; re-registered, so it cost a wake and a round each time and, worse, hid a lost
  ;; write registration.
  ;;
  ;; An event with nobody waiting is the registration of a wait that has since ended
  ;; (a timeout, a cancel!, a wake from an event already on its way). It was one-shot,
  ;; so it is spent, and there is nothing to do.
  ;;
  ;; epoll's one-shot disables the whole fd, not the direction that fired, so a
  ;; direction still parked goes back in the set here. Whatever the kernel holds for
  ;; the fd is replaced, so an armed direction nobody waits on any more goes with it.
  ;; An EPOLLERR/EPOLLHUP reaches both directions (see ev-filts) and leaves neither.
  (locking pm
    (let [woken (loop [evs evs woken []]
                  (if (empty? evs)
                    woken
                    (let [[fd filt] (first evs)]
                      (if (= fd (pipe-read!))
                        (do (drain-pipe!) (recur (rest evs) woken))
                        (let [ws (get-in @state [:fds fd filt :waiters])]
                          (when (seq ws) (swap! state assoc-in [:fds fd filt :waiters] []))
                          (recur (rest evs) (into woken ws)))))))]
      (when-not (or macos? poll-backend?)
        (doseq [fd (distinct (map first evs))]
          (let [filts (parked-filts fd)]
            (when (seq filts) (ep-arm! (:kq @state) fd filts)))))
      woken)))

(defn- wsapoll-round
  "One round of the Windows poller: WSAPoll over the wake socket and every
  (fd, filter) with a parked waiter, built from :fds under pm, blocking until
  one is ready. :pending is cleared but not otherwise read — it exists to wake
  the round, and the set is derived from :fds, which already holds every
  registration (a waiter is published there and in :pending in one critical
  section). Answers the [fd filt] pairs that fired, or nil when WSAPoll failed.

  Readiness is reported for the directions that were asked for. An error,
  hangup or invalid handle wakes both, as epoll's EPOLLERR does: the woken
  operation retries and meets the error itself."
  []
  (let [entries (locking pm
                  (swap! state assoc :pending {})
                  (into [[(pipe-read!) #{:read}]]
                        (keep (fn [[fd per-filt]]
                                (let [fs (into #{} (keep (fn [[filt e]]
                                                           (when (seq (:waiters e)) filt))
                                                         per-filt))]
                                  (when (seq fs) [fd fs]))))
                        (:fds @state)))
        n (count entries)
        pfds (native/alloc-pollfds n)
        bad (bit-or native/pollerr native/pollhup native/pollnval)]
    (try
      (dotimes [i n]
        (let [[fd fs] (nth entries i)]
          (native/init-pollfd! pfds i fd
                               (bit-or (if (:read fs) native/pollin 0)
                                       (if (:write fs) native/pollout 0)))))
      (swap! waits inc)
      (let [[rc e] (native/c-poll pfds n -1)]
        ;; a signal is not a failure: an empty round, and the next one rebuilds
        (if (neg? rc)
          (when (native/eintr? e) [])
          (loop [i 0 acc []]
            (if (< i n)
              (let [rev (native/pollfd-revents pfds i)
                    [fd fs] (nth entries i)]
                (recur (inc i)
                       (cond-> acc
                         (and (:read fs)
                              (pos? (bit-and rev (bit-or native/pollin bad))))
                         (conj [fd :read])
                         (and (:write fs)
                              (pos? (bit-and rev (bit-or native/pollout bad))))
                         (conj [fd :write]))))
              acc))))
      (finally (ffi/free pfds)))))

(declare process-events!)

(defn- wsapoll-loop []
  (loop []
    (if-let [evs (wsapoll-round)]
      (doseq [f (process-events! evs)] (jolt.host/fiber-resume f))
      ;; WSAPoll itself failed. Nothing was lost — the set is rebuilt from :fds
      ;; every round — but a failure that persists would spin, so take a breath.
      (Thread/sleep 10))
    (recur)))

(defn- event-list [evbuf n]
  (loop [i 0 acc []]
    (if (< i n)
      (let [fd (ev-fd evbuf i) gen (ev-gen evbuf i)]
        (recur (inc i) (into acc (map (fn [f] [fd f gen]) (ev-filts evbuf i)))))
      acc)))

;; One thread blocks in the ONE collect-safe wait, and wakes whoever fired. 256 is
;; the most events one round reports, so it bounds itself. A failed wait (a signal,
;; most likely) reports nothing and goes round again; registrations are the kernel's
;; by then, so nothing is lost with it.
(defn- poller-loop [kq]
  (let [evbuf (ffi/alloc (* 256 (if macos? KEVENT-SIZE EPOLL-EVENT-SIZE)))]
    (loop []
      (swap! waits inc)
      (let [n (if macos?
                (c-kevent kq ffi/null 0 evbuf 256 ffi/null)
                (c-epoll-wait kq evbuf 256 -1))]
        (when (pos? n)
          (doseq [f (if persistent?
                      (process-events-persistent! (event-list evbuf n))
                      (process-events! (event-list evbuf n)))]
            (jolt.host/fiber-resume f))))
      (recur))))

;; Wake one thread waiter (wait-thread). Under pm: a waiter unregisters under pm
;; before it closes its kqueue/eventfd, so the number named here is still its.
(defn- thread-wake! [h]
  (cond
    poll-backend? (reset! (:cancelled h) true)
    macos?
    (let [ch (ffi/alloc KEVENT-SIZE)]
      (try (kevent-put! ch 0 0 EVFILT-USER 0 NOTE-TRIGGER)
           (c-kevent (:kq h) ch 1 ffi/null 0 ffi/null)
           (finally (ffi/free ch))))
    :else
    (let [b (ffi/alloc 8)]
      (try (ffi/write b :int64 1)
           (c-write (:efd h) b 8)
           (finally (ffi/free b))))))

;; The fd's owner is closing it. Every wait on the fd returns now, and every
;; later one returns at once, until forget!: parked fibers are resumed, and
;; threads blocked in wait-thread are woken through their own wake handle, since
;; nothing about the fd itself will ever signal them. Each woken caller sees its
;; owner closed and raises instead of retrying.
;;
;; The fd must still be open, and must stay open until every operation on it has
;; left — that is the owner's use count (jolt.socket, process.ss). Closing it
;; first frees the number for the next socket or pipe, and a woken operation
;; would then retry on someone else's descriptor.
(declare cancel-table!)
(defn- cancel-persistent! [fd]
  (let [rec (rec-for! fd)
        woken (locking (:lock rec)
                (let [st @(:st rec)]
                  (vswap! (:st rec) assoc :cancelled? true :read nil :write nil)
                  (doseq [h (:threads st)] (thread-wake! h))
                  (into (vec (:waiters (:read st))) (:waiters (:write st)))))]
    (doseq [f woken] (jolt.host/fiber-resume f))))

(defn cancel! [fd]
  (if persistent?
    (cancel-persistent! fd)
    (cancel-table! fd)))

(defn- cancel-table! [fd]
  (let [woken (locking pm
                (let [e (get-in @state [:fds fd])]
                  (swap! state (fn [s] (-> s
                                           (update :cancelled conj fd)
                                           (update :pending dissoc fd)
                                           (update :fds dissoc fd))))
                  (doseq [h (get-in @state [:threads fd])] (thread-wake! h))
                  (when (and poll-backend? e) (pipe-write!))
                  (into (vec (:waiters (:read e))) (:waiters (:write e)))))]
    (doseq [f woken] (jolt.host/fiber-resume f))))

;; The fd's story ends with its owner: it is about to be closed and nothing is
;; using it. Drop every trace of it, so the next owner of the number starts
;; fresh — a previous owner's cancelled mark would
;; otherwise answer the new owner's first wait. Anything still waiting is woken
;; as cancel! would, which only matters to an owner that skipped cancel!.
(declare unregister-persistent! forget-table!)
(defn- forget-persistent! [fd]
  (when-let [rec (rec-of fd)]
    (let [woken (locking (:lock rec)
                  (let [st @(:st rec)]
                    (doseq [h (:threads st)] (thread-wake! h))
                    (unregister-persistent! rec fd)
                    ;; the record is orphaned from here: anything still holding it
                    ;; (a poller event read before the dissoc, a timer, a wait that
                    ;; fetched it just before) finds no waiter to resume and returns
                    ;; at once instead of registering under a record nobody reaches
                    (vswap! (:st rec) assoc :read nil :write nil :threads #{} :cancelled? true)
                    (swap! fd-recs (fn [m] (if (identical? (get m fd) rec) (dissoc m fd) m)))
                    (into (vec (:waiters (:read st))) (:waiters (:write st)))))]
      (doseq [f woken] (jolt.host/fiber-resume f)))))

(defn forget! [fd]
  (if persistent?
    (forget-persistent! fd)
    (forget-table! fd)))

(defn- forget-table! [fd]
  (let [woken (locking pm
                (let [e (get-in @state [:fds fd])]
                  (doseq [h (get-in @state [:threads fd])] (thread-wake! h))
                  ;; WSAPoll is holding the fd in its current set; wake it so the
                  ;; next round's set leaves the fd out. The owner may close the
                  ;; fd before that round, and a new socket given the number can
                  ;; then see a spurious wake from the old set — harmless, every
                  ;; woken operation retries its call
                  (when (and poll-backend? e) (pipe-write!))
                  (swap! state (fn [s] (-> s
                                           (update :cancelled disj fd)
                                           (update :pending dissoc fd)
                                           (update :fds dissoc fd))))
                  (into (vec (:waiters (:read e))) (:waiters (:write e)))))]
    (doseq [f woken] (jolt.host/fiber-resume f))))

;; A point-in-time classification of the poller's table, for a stress gate to
;; print WHEN it loses a wakeup — which of the stages lost it is otherwise
;; unrecoverable after the sockets close. Cheap and lock-free on purpose: one
;; atom read; the caller is already in a failure path.
;;   :pending entries -> WSAPoll only: registered, its round has not run
;;   waiters>0        -> in the kernel set (or a round's), event never fired
;;   waiters=0        -> event fired and waiters were collected; if a fiber is
;;                       still parked, the resume was lost after that
;; Persistent mode answers from the per-fd records, each read under its own lock
;; (a park publishes its waiter and registers it in one critical section), and
;; adds :registered, the filters the kernel holds per fd.
(defn debug-state []
  (let [s @state
        sts (when persistent?
              (into {} (map (fn [[fd rec]] [fd (locking (:lock rec) @(:st rec))]))
                    @fd-recs))
        per-fd (if persistent?
                 (into {} (map (fn [[fd st]] [fd (select-keys st [:read :write])])) sts)
                 (:fds s))]
    (cond->
      {:pending (:pending s)
       :waits @waits
       ;; the fds every wait returns from at once; one left for a number nobody
       ;; owns would answer the next owner's waits
       :cancelled (if persistent?
                    (into #{} (keep (fn [[fd st]] (when (:cancelled? st) fd))) sts)
                    (:cancelled s))
       ;; per fd, per filter — a loss is now attributable to a DIRECTION as well as
       ;; a stage, which is the whole point of printing this from a stress gate
       :fds (into {} (map (fn [[fd per-filt]]
                            [fd (into {} (keep (fn [[filt e]]
                                                 (when e [filt {:waiters (count (:waiters e))}]))
                                               per-filt))])
                          per-fd))}
      persistent? (assoc :registered
                         (into {} (keep (fn [[fd st]]
                                          (let [r (:registered st)]
                                            (when (seq r) [fd r]))))
                               sts)))))

(defn- ensure-started-wsapoll! []
  (open-wake-pair!)
  (swap! state assoc :started? true)
  (doto (Thread. wsapoll-loop "jolt-io-poller")
    (.setDaemon true)
    (.start)))

(declare ensure-started!)
;; Started once per process; after that a wait reads one atom and takes no lock.
(defn- ensure-started-fast! []
  (when-not (:started? @state)
    (locking pm (ensure-started!))))

(defn- ensure-started! []
  ;; under pm. One poller thread per process, started on the first fiber wait.
  (cond
    (:started? @state) nil
    poll-backend? (ensure-started-wsapoll!)
    :else
    (let [kq (if macos? (c-kqueue) (c-epoll-create1 0))]
      (swap! state assoc :kq kq :started? true)
      ;; a daemon thread, not a future: the poller runs for the life of
      ;; the process, and a non-daemon thread would keep it from ending
      (doto (Thread. (fn [] (poller-loop kq)) "jolt-io-poller")
        (.setDaemon true)
        (.start)))))

;; -- the wait API --------------------------------------------------------------
;; (wait-ready fd :read|:write) -> void. Fiber-aware: parks the current fiber on
;; readiness and returns when the poller wakes it; on a plain thread, blocks in
;; a private kevent/epoll_wait (level-triggered, so a readiness that raced the
;; registration fires immediately — no missed wakeup). Either way it also returns
;; when the fd is cancelled (cancel!), so the caller has to check whether its
;; owner is closing before it retries.
;;
;; The clock wait-ready's deadlines are on, and jolt.host/timer-at!'s: monotonic
;; milliseconds (System/nanoTime's clock), so a wall-clock step neither fires a
;; socket timeout early nor holds it late. A caller builds a deadline with
;; deadline-ms, which is exact: a ratio of milliseconds off the clock read to the
;; nanosecond, so a timeout ends when its time has passed, as the JDK's (on
;; System.nanoTime) do. It used to round now up to a whole millisecond, and with
;; the wait's own latency a 1ms SO_TIMEOUT took 2.4ms where the JDK takes 1.2.
(defn clock-ms [] (/ (System/nanoTime) 1000000))
(defn deadline-ms [timeout-ms] (+ (clock-ms) timeout-ms))
;; A positive time left, rounded up to a whole unit, for a syscall that takes one:
;; rounded down, the last wait ends short of the deadline and goes round again.
(defn- ceil-long [x] (let [q (long (quot x 1))] (if (> x q) (inc q) q)))

;; (wait-ready fd filt deadline-ms) is the same wait bounded by a deadline on
;; clock-ms, answering :timeout when the deadline passed first and nil otherwise
;; (SO_TIMEOUT and the timed connect, jolt-lang/jolt#1191/#1192). The poller's own
;; wait stays untimed: a thread bounds its private kevent/epoll_wait, and a fiber
;; is woken at the deadline by the runtime's one timer thread (jolt.host/timer-at!).

;; Hand the kernel a one-shot registration for (fd, filt), whose waiter is already in
;; :fds. Under pm, so an event it fires at once cannot reach process-events! before
;; the fiber has committed. False when the kernel refused it: no event will ever come.
;; Persistent: register (fd, filt) once, edge-triggered. epoll holds one events
;; word per fd, so a second direction is a MOD naming both; an ADD that finds the
;; fd already there (EEXIST, an owner that skipped forget!) falls back to MOD.
(defn- register-persistent! [rec fd filt]
  (let [held (:registered @(:st rec))
        ok? (if macos?
              (let [ch (ffi/alloc KEVENT-SIZE)]
                (try
                  (kevent-put! ch 0 fd (if (= filt :read) EVFILT-READ EVFILT-WRITE)
                               (bit-or EV-ADD EV-CLEAR) 0 (:gen rec))
                  (loop []
                    (let [[r e] (c-kevent-change (:kq @state) ch 1 ffi/null 0 ffi/null)]
                      (cond (not (neg? r)) true
                            (eintr? e) (recur)
                            :else false)))
                  (finally (ffi/free ch))))
              (let [ev (ffi/alloc EPOLL-EVENT-SIZE)
                    kq (:kq @state)]
                (try
                  (ffi/write ev :uint (reduce (fn [m f] (bit-or m (if (= f :read) EPOLLIN EPOLLOUT)))
                                              EPOLLET (conj held filt)) 0)
                  (ffi/write ev :uint fd EPOLL-DATA-OFFSET)
                  (ffi/write ev :uint (:gen rec) (+ EPOLL-DATA-OFFSET 4))
                  (not (neg? (if (empty? held)
                               (let [r (c-epoll-ctl kq EPOLL-ADD fd ev)]
                                 (if (neg? r) (c-epoll-ctl kq EPOLL-MOD fd ev) r))
                               (c-epoll-ctl kq EPOLL-MOD fd ev))))
                  (finally (ffi/free ev)))))]
    (when ok? (vswap! (:st rec) assoc :registered (conj held filt)))
    ok?))

;; Persistent: drop fd's registrations (under the record's lock, before its owner
;; closes it). An epoll registration belongs to the open file description, so
;; close alone would not end it while a dup or a child still holds the description.
(defn- unregister-persistent! [rec fd]
  (let [held (:registered @(:st rec))]
    (when (seq held)
      (if macos?
        ;; one call per filter: with no event list, kevent stops at the first
        ;; change it refuses, and a refused delete must not keep the other
        (let [ch (ffi/alloc KEVENT-SIZE)]
          (try
            (doseq [filt held]
              (kevent-put! ch 0 fd (if (= filt :read) EVFILT-READ EVFILT-WRITE) EV-DELETE)
              (c-kevent-change (:kq @state) ch 1 ffi/null 0 ffi/null))
            (finally (ffi/free ch))))
        (c-epoll-ctl (:kq @state) EPOLL-DEL fd ffi/null)))
    (vswap! (:st rec) assoc :registered #{})))

(defn- register! [fd filt]
  (if macos?
    (let [ch (ffi/alloc KEVENT-SIZE)]
      (try
        (kevent-put! ch 0 fd (if (= filt :read) EVFILT-READ EVFILT-WRITE)
                     (bit-or EV-ADD EV-ONESHOT))
        ;; with no event list a refusal is the call's own -1, not an EV_ERROR event
        (loop []
          (let [[r e] (c-kevent-change (:kq @state) ch 1 ffi/null 0 ffi/null)]
            (cond (not (neg? r)) true
                  (eintr? e) (recur)
                  :else false)))
        (finally (ffi/free ch))))
    (not (neg? (ep-arm! (:kq @state) fd (parked-filts fd))))))

;; Under pm: register the current fiber as a waiter on (fd, filt) and commit it to
;; park. True when committed — the caller must then switch — false when the wait
;; is already over: the fd is cancelled, or the kernel will not watch it, and the
;; caller's retry of its syscall reports what is wrong with the fd.
(defn- commit-wait! [fd filt]
  (ensure-started!)
  (when-not (contains? (:cancelled @state) fd)
    (let [e (get-in @state [:fds fd filt])
          ws (or (:waiters e) [])
          f (jolt.host/current-fiber)]
      (cond
        poll-backend?
        (do
          (swap! state assoc-in [:fds fd filt :waiters] (conj ws f))
          ;; The guard is per (fd, FILTER). Keyed by fd alone it skipped the wake
          ;; whenever the OTHER direction of the same fd was already queued.
          (when-not (contains? (get (:pending @state) fd #{}) filt)
            (swap! state update-in [:pending fd] (fnil conj #{}) filt)
            (pipe-write!))
          (jolt.host/fiber-park-commit!)
          true)

        :else
        (do
          (swap! state assoc-in [:fds fd filt :waiters] (conj ws f))
          (if (register! fd filt)
            (do (jolt.host/fiber-park-commit!) true)
            (do (swap! state assoc-in [:fds fd filt :waiters] ws) false)))))))

;; The same under REC's lock, persistent. An edge delivered since this fiber last
;; looked may have come after its syscall: it has seen it now, and retries the
;; syscall. A park after the first on a direction makes no syscall.
(defn- commit-wait-persistent! [rec fd filt]
  (let [st @(:st rec)]
    (when-not (:cancelled? st)
      (let [e (get st filt)
            ws (or (:waiters e) [])
            f (jolt.host/current-fiber)]
        (if (not= (get e :edges 0) (get (:seen e) f 0))
          (do (vswap! (:st rec) assoc-in [filt :seen] (assoc (capped-seen e) f (get e :edges 0)))
              false)
          (do
            (vswap! (:st rec) assoc-in [filt :waiters] (conj ws f))
            (if (or (contains? (:registered st) filt)
                    (register-persistent! rec fd filt))
              (do (jolt.host/fiber-park-commit!) true)
              (do (vswap! (:st rec) assoc-in [filt :waiters] ws) false))))))))

;; Under REC's lock: take fiber F off (fd, filt)'s waiters, as unpark-waiter! does.
(defn- unpark-waiter-persistent! [rec filt f]
  (let [ws (get-in @(:st rec) [filt :waiters])]
    (when (some #(identical? % f) ws)
      (vswap! (:st rec) assoc-in [filt :waiters] (filterv #(not (identical? % f)) ws))
      true)))

(defn wait-fiber [fd filt]
  (if persistent?
    (let [rec (rec-for! fd)]
      (ensure-started-fast!)
      (when (locking (:lock rec) (commit-wait-persistent! rec fd filt))
        (jolt.host/fiber-to-scheduler!)))
    (when (locking pm (commit-wait! fd filt))
      (jolt.host/fiber-to-scheduler!))))

;; Under pm: take fiber F off (fd, filt)'s waiters. True when it was there — then
;; nothing else will resume it, and whoever took it must.
(defn- unpark-waiter! [fd filt f]
  (let [ws (get-in @state [:fds fd filt :waiters])]
    (when (some #(identical? % f) ws)
      (swap! state assoc-in [:fds fd filt :waiters] (filterv #(not (identical? % f)) ws))
      true)))

;; The timed fiber wait. The deadline thunk and the wait decide under pm who wakes
;; the fiber: the thunk resumes it only if it is still parked on THIS (fd, filt) —
;; if the poller took it first, the readiness wins and the caller retries its
;; syscall. W is this wait's own record, so a thunk that fires after the wait is
;; over — the cancel below lost the race to the timer thread — finds :done? and
;; does nothing. The timer is armed before the commit; a deadline that passes
;; before the fiber commits leaves :expired? for the commit to see, so it never
;; parks past it. A wait that ends first cancels its deadline, so the timer does
;; not hold the fiber until a long SO_TIMEOUT runs out.
;; A timeout leaves its one-shot registration behind: it fires once, finds no
;; waiter, and is spent.
;; LK is the lock the fd's waiters live under: its record's in persistent mode,
;; else pm. COMMIT and UNPARK are the matching commit-wait and unpark-waiter.
(defn- wait-fiber-until* [lk commit unpark deadline]
  (let [f (jolt.host/current-fiber)
        w (atom {:expired? false :timed-out? false :done? false})
        timer (jolt.host/timer-at!
                deadline
                (fn []
                  (when (locking lk
                          (when-not (:done? @w)
                            (swap! w assoc :expired? true)
                            (when (unpark f)
                              (swap! w assoc :timed-out? true)
                              true)))
                    (jolt.host/fiber-resume f))))
        park? (locking lk (if (:expired? @w) :expired (commit)))]
    (if (= park? :expired)
      :timeout
      (do (try (when park? (jolt.host/fiber-to-scheduler!))
               (finally (locking lk (swap! w assoc :done? true))
                        (jolt.host/timer-cancel! timer)))
          (when (:timed-out? @w) :timeout)))))

(defn- wait-fiber-until [fd filt deadline]
  (if persistent?
    (let [rec (rec-for! fd)]
      (ensure-started-fast!)
      (wait-fiber-until* (:lock rec)
                         #(commit-wait-persistent! rec fd filt)
                         #(unpark-waiter-persistent! rec filt %)
                         deadline))
    (wait-fiber-until* pm
                       #(commit-wait! fd filt)
                       #(unpark-waiter! fd filt %)
                       deadline)))

;; A thread waiter registers its wake handle — its private kqueue, which carries
;; an EVFILT_USER event, or an eventfd in its private epoll set — so cancel! can
;; reach it. Both the fd and the wake event are in the set BEFORE the handle is
;; published: a cancel! that finds the handle can always trigger it. And the
;; cancelled check is made under the same lock as the publish, so a cancel! that
;; ran first is never missed.
(defn- thread-enter! [fd h]
  (if persistent?
    (let [rec (rec-for! fd)]
      (locking (:lock rec)
        (when-not (:cancelled? @(:st rec))
          (vswap! (:st rec) update :threads conj h)
          true)))
    (locking pm
      (when-not (contains? (:cancelled @state) fd)
        (swap! state update-in [:threads fd] (fnil conj #{}) h)
        true))))

(defn- thread-leave! [fd h]
  (if persistent?
    (when-let [rec (rec-of fd)]
      (locking (:lock rec) (vswap! (:st rec) update :threads disj h)))
    (locking pm
      (let [hs (disj (get-in @state [:threads fd]) h)]
        (if (seq hs)
          (swap! state assoc-in [:threads fd] hs)
          (swap! state update :threads dissoc fd))))))

;; The blocking wait itself, bounded by DEADLINE (clock-ms) when there is one.
;; Answers :timeout once the deadline has passed, nil when the wait returned for
;; any other reason. EINTR, and a timed wait that returns early, go round again;
;; with no deadline this is the plain untimed wait it always was.
(defn- remaining-ms [deadline] (- deadline (clock-ms)))

(defn- kevent-wait! [kq ev deadline]
  (if (nil? deadline)
    (loop []
      (when (neg? (c-kevent kq ffi/null 0 ev 1 ffi/null)) (recur)))
    (let [ts (ffi/alloc 16)]
      (try
        (loop []
          (let [ms (remaining-ms deadline)]
            (if (<= ms 0)
              :timeout
              (let [ns (ceil-long (* ms 1000000))]
                (ffi/write ts :int64 (quot ns 1000000000) 0)
                (ffi/write ts :int64 (rem ns 1000000000) 8)
                  (when-not (pos? (c-kevent kq ffi/null 0 ev 1 ts)) (recur))))))
        (finally (ffi/free ts))))))

(defn- epoll-wait! [ep ev deadline]
  (if (nil? deadline)
    (loop []
      (when (neg? (c-epoll-wait ep ev 1 -1)) (recur)))
    (loop []
      (let [ms (remaining-ms deadline)]
        (if (<= ms 0)
          :timeout
          (when-not (pos? (c-epoll-wait ep ev 1 (min (ceil-long ms) 2147483647))) (recur)))))))

;; Windows: WSAPoll on the one fd, in slices, so a cancel! — which can only set
;; the handle's flag, there being no per-wait wake channel short of a socket pair
;; per wait — is seen within one slice. Readiness ends the wait at once; only a
;; cancel waits out the slice.
(def ^:private wsapoll-thread-slice-ms 50)

(defn- wsapoll-thread-wait [fd filt deadline]
  (let [h {:cancelled (atom false)}
        events (if (= filt :read) native/pollin native/pollout)]
    (when (thread-enter! fd h)
      (try
        (loop []
          (cond
            @(:cancelled h) nil
            (and deadline (<= (remaining-ms deadline) 0)) :timeout
            :else
            (let [slice (if deadline
                          (min wsapoll-thread-slice-ms (ceil-long (remaining-ms deadline)))
                          wsapoll-thread-slice-ms)
                  rev (native/poll-one fd events (max 0 slice))]
              (if (zero? rev) (recur) nil))))
        (finally (thread-leave! fd h))))))

;; A failed registration returns without waiting: the caller retries its syscall,
;; which reports what is wrong with the fd.
(defn wait-thread
  ([fd filt] (wait-thread fd filt nil))
  ([fd filt deadline]
   (cond
     poll-backend? (wsapoll-thread-wait fd filt deadline)
     macos?
     (let [kq (c-kqueue) ch (ffi/alloc (* 2 KEVENT-SIZE)) ev (ffi/alloc KEVENT-SIZE) h {:kq kq}]
       (try
         (kevent-put! ch 0 fd (if (= filt :read) EVFILT-READ EVFILT-WRITE) EV-ADD)
         (kevent-put! ch 1 0 EVFILT-USER (bit-or EV-ADD EV-CLEAR))
         (when (and (not (neg? (c-kevent kq ch 2 ffi/null 0 ffi/null)))
                    (thread-enter! fd h))
           (try
             (kevent-wait! kq ev deadline)
             (finally (thread-leave! fd h))))
         (finally (ffi/free ch) (ffi/free ev) (c-close kq))))
     :else
     (let [ep (c-epoll-create1 0)
           efd (c-eventfd 0 (bit-or EFD-NONBLOCK EFD-CLOEXEC))
           ev (ffi/alloc EPOLL-EVENT-SIZE)
           h {:efd efd}]
       (try
         (when (and (not (neg? (ep-ctl! ep EPOLL-ADD fd filt)))
                    (not (neg? (ep-ctl! ep EPOLL-ADD efd :read)))
                    (thread-enter! fd h))
           (try
             (epoll-wait! ep ev deadline)
             (finally (thread-leave! fd h))))
         (finally (ffi/free ev) (c-close efd) (c-close ep)))))))

;; Keep this the file's last def: process.ss takes it being bound for the whole
;; poller being loaded.
(defn wait-ready
  ([fd filt]
   (if (jolt.host/fiber?)
     (wait-fiber fd filt)
     (wait-thread fd filt)))
  ([fd filt deadline]
   (cond
     (nil? deadline) (wait-ready fd filt)
     (<= (remaining-ms deadline) 0) :timeout
     (jolt.host/fiber?) (wait-fiber-until fd filt deadline)
     :else (wait-thread fd filt deadline))))
