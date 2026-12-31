;; No :require of clojure.core.async. Its vars are installed natively at boot
;; and the names below are spelled in full; a require would only close a cycle,
;; since the overlay (stdlib/clojure/core/async.clj) requires THIS namespace.
;; Upstream's file has the same shape, minus the cycle.
(ns clojure.core.async.impl.protocols
  (:refer-clojure :exclude [take!])
  (:require [clojure.core.protocols :as p]
            [jolt.host :as host]))

(defprotocol Handler
  (active? [h] "true while the handler has a callback to give, asked with or without its lock")
  (blockable? [h] "true if the handler may wait in the port, false if it takes only what is ready")
  (lock-id [h] "a number for the order in which handlers are locked, 0 if it has no lock")
  (commit [h] "takes part in the transfer and returns the callback, called with the handler locked"))

(defprotocol WritePort
  (put! [port val handler] "Derefable boolean if put immediately, nil if enqueued."))

(defprotocol ReadPort
  (take! [port handler] "derefable val if taken, nil if take was enqueued"))

(defprotocol Channel
  (close! [chan])
  (closed? [chan]))

;; Upstream's buffer protocols. chan keeps its values in a buffer of your own written
;; against them; it is asked for its count too.
(defprotocol Buffer
  (full? [b] "returns true if buffer cannot accept put")
  (remove! [b] "remove and return next item from buffer, called under chan mutex")
  (add!* [b itm] "if room, add item to the buffer, returns b, called under chan mutex")
  (close-buf! [b] "called on chan closed under chan mutex, return ignored"))

(defn add!
  ([b] b)
  ([b itm]
   (assert (not (nil? itm)))
   (add!* b itm)))

(defprotocol UnblockingBuffer)

(deftype FnHandler [f blockable]
  java.util.concurrent.locks.Lock
  (lock [_])
  (unlock [_])
  Handler
  (active? [_] true)
  (blockable? [_] blockable)
  (lock-id [_] 0)
  (commit [_] f))

;; A blockable fn-handler can never be withdrawn, so a native channel takes its
;; callback as is. Any other Handler (an alts's, or one a port of your own made)
;; registers on the channel as itself, and the channel claims it the way
;; upstream's ManyToManyChannel does: lock it, ask active?, commit.
(defn- fn-callback [h]
  (when (and (instance? FnHandler h) (blockable? h))
    (commit h)))

(defn- lock! [h] (when (instance? java.util.concurrent.locks.Lock h) (.lock ^java.util.concurrent.locks.Lock h)))
(defn- unlock! [h] (when (instance? java.util.concurrent.locks.Lock h) (.unlock ^java.util.concurrent.locks.Lock h)))

;; the committed callback, or nil when h was no longer active
(defn ^:no-doc __claim-handler [h]
  (lock! h)
  (try
    (when (active? h) (commit h))
    (finally (unlock! h))))

;; Two handlers committed together, either of them nil for a native side that
;; needs no commit: [putter-cb taker-cb], or :putter / :taker naming the side
;; that was no longer active, nothing committed. Locked in lock-id order, once
;; when the two share a lock.
(defn ^:no-doc __claim-handler-pair [p t]
  (let [hs (->> [p t] (remove nil?) (sort-by lock-id))
        hs (if (and (= 2 (count hs)) (= (lock-id (first hs)) (lock-id (second hs))))
             [(first hs)] hs)]
    (doseq [h hs] (lock! h))
    (try
      (cond
        (and p (not (active? p))) :putter
        (and t (not (active? t))) :taker
        :else [(when p (commit p)) (when t (commit t))])
      (finally (doseq [h (reverse hs)] (unlock! h))))))

(defn ^:no-doc __same-handler-lock? [a b]
  (= (lock-id a) (lock-id b)))

;; A channel reports the class name upstream's ManyToManyChannel has — that is
;; the class-arm in host/chez/java/async.ss — but the class graph carries no row
;; for the name, and value-host-tags, the list protocol dispatch looks a value up
;; by, is derived from that graph. Without a row, the extend-type below files its
;; impl under no tag a channel has and (satisfies? ReadPort ch) stays false.
;;
;; The supers list is empty on purpose: the class name is the only tag that earns
;; a place here, since dispatch looks up that same name. Naming the interfaces
;; upstream's class implements would not answer (instance? ReadPort ch) — that
;; goes through the instance check below — and nothing else asks.
(host/register-class-supers!
 "clojure.core.async.impl.channels.ManyToManyChannel" [])

;; The buffers' rows, for Datafiable below.
(doseq [b ["FixedBuffer" "DroppingBuffer" "SlidingBuffer" "PromiseBuffer"]]
  (host/register-class-supers! (str "clojure.core.async.impl.buffers." b) []))

;; (:import (clojure.core.async.impl.protocols ReadPort)) does not load a
;; namespace, and instance-check does not consult the class graph, so the key
;; (instance? ReadPort ch) lowers to has to be answered directly. Both spellings
;; are registered: the ns/Name key an unqualified symbol resolves to, and the
;; dotted class spelling.
;;
;; `when`, not the `and` it resembles. The registry reads nil as "not mine, ask
;; the next check" and anything non-nil as final, so an `and` — which returns
;; false for every name it does not own — would stop the walk and veto the
;; instance checks registered after this one (jolt.socket, jolt.time and
;; java.time all register checks).
(clojure.core/__register-instance-check!
 (fn [class-name val]
   (when (and (contains? #{"clojure.core.async.impl.protocols.ReadPort"
                           "clojure.core.async.impl.protocols/ReadPort"
                           "clojure.core.async.impl.protocols.WritePort"
                           "clojure.core.async.impl.protocols/WritePort"
                           "clojure.core.async.impl.protocols.Channel"
                           "clojure.core.async.impl.protocols/Channel"}
                         class-name)
              (clojure.core.async/chan? val))
     true)))

(extend-type clojure.core.async.impl.channels.ManyToManyChannel
  ReadPort
  (take! [port handler]
    ;; Earlier Jolt releases also accepted a bare callback at this entry point.
    (if (fn? handler)
      (clojure.core.async/take! port handler)
      (if-let [cb (fn-callback handler)]
        (clojure.core.async/__port-take! port cb)
        (clojure.core.async/__port-take-handler! port handler))))
  WritePort
  (put! [port val handler]
    (if-let [cb (fn-callback handler)]
      (clojure.core.async/__port-put! port val cb)
      (clojure.core.async/__port-put-handler! port val handler)))
  ;; Both straight to the channel record: closed? is a field read, unlocked, as
  ;; upstream's is a read of its closed atom.
  Channel
  (close! [ch] (clojure.core.async/__chan-close! ch))
  (closed? [ch] (clojure.core.async/__chan-closed? ch)))

;; Upstream extends Datafiable in impl/channels.clj and impl/buffers.clj.
(defn- datafy-buffer [b]
  (let [[type n capacity] (clojure.core.async/__buffer-state b)]
    {:type type :count n :capacity capacity}))

(extend-protocol p/Datafiable
  clojure.core.async.impl.channels.ManyToManyChannel
  (datafy [ch]
    (let [[puts takes closed? type n capacity] (clojure.core.async/__chan-state ch)]
      (with-meta
        (cond-> {:put-count puts :take-count takes :closed? closed?}
          type (assoc :buffer {:type type :count n :capacity capacity}))
        {:clojure.datafy/obj ch})))
  clojure.core.async.impl.buffers.FixedBuffer
  (datafy [b] (datafy-buffer b))
  clojure.core.async.impl.buffers.DroppingBuffer
  (datafy [b] (datafy-buffer b))
  clojure.core.async.impl.buffers.SlidingBuffer
  (datafy [b] (datafy-buffer b))
  clojure.core.async.impl.buffers.PromiseBuffer
  (datafy [b] (datafy-buffer b)))
