;; clojure.datafy on core.async channels and buffers. Runs unchanged on reference
;; Clojure with core.async 1.9.865 (1.8 has no Datafiable for them) and prints
;; the same DATAFY-ASYNC OK there.
(ns datafy-async-test
  (:require [clojure.core.async :as a]
            [clojure.datafy :as d]))

(def failures (atom 0))

(defn check [label got want]
  (when-not (= got want)
    (swap! failures inc)
    (println "datafy-async FAIL:" label "\n  want" (pr-str want) "\n  got " (pr-str got))))

(defn settled
  "C datafied once K reads N, or as it is after two seconds."
  [c k n]
  (loop [i 0]
    (let [m (d/datafy c)]
      (if (or (= n (k m)) (= i 400))
        m
        (do (Thread/sleep 5) (recur (inc i)))))))

(defn state [puts takes closed? & [type n cap]]
  (cond-> {:put-count puts :take-count takes :closed? closed?}
    type (assoc :buffer {:type type :count n :capacity cap})))

(defn filled [c & vs]
  (doseq [v vs] (a/>!! c v))
  c)

;; --- each kind of buffer -----------------------------------------------------
(check "unbuffered" (d/datafy (a/chan)) (state 0 0 false))
(check "timeout" (d/datafy (a/timeout 60000)) (state 0 0 false))
(check "fixed" (d/datafy (filled (a/chan 10) 1)) (state 0 0 false 'FixedBuffer 1 10))
(check "dropping" (d/datafy (filled (a/chan (a/dropping-buffer 2)) 1 2 3))
       (state 0 0 false 'DroppingBuffer 2 2))
(check "sliding" (d/datafy (filled (a/chan (a/sliding-buffer 2)) 1 2 3))
       (state 0 0 false 'SlidingBuffer 2 2))
(check "promise-chan, empty" (d/datafy (a/promise-chan)) (state 0 0 false 'PromiseBuffer 0 1))
(check "promise-chan, delivered" (d/datafy (filled (a/promise-chan) 1))
       (state 0 0 false 'PromiseBuffer 1 1))
(check "a transducer can overfill the buffer"
       (d/datafy (filled (a/chan 1 (mapcat identity)) [1 2 3])) (state 0 0 false 'FixedBuffer 3 1))
(check "a take empties it"
       (let [c (filled (a/chan 2) 1 2)] (a/<!! c) (d/datafy c)) (state 0 0 false 'FixedBuffer 1 2))
(check "closed with a value left" (d/datafy (doto (filled (a/chan 2) 1) a/close!))
       (state 0 0 true 'FixedBuffer 1 2))

;; --- pending puts and takes, however they wait -------------------------------
(check "put!" (d/datafy (doto (filled (a/chan 1) 1) (a/put! 2) (a/put! 3)))
       (state 2 0 false 'FixedBuffer 1 1))
(check "put!, unbuffered" (d/datafy (doto (a/chan) (a/put! 1))) (state 1 0 false))
(check "take!" (d/datafy (doto (a/chan) (a/take! identity))) (state 0 1 false))
(check "a put still pending at close!"
       (d/datafy (doto (filled (a/chan 1) 1) (a/put! 2) a/close!)) (state 1 0 true 'FixedBuffer 1 1))
(check "close! answers the pending takes"
       (d/datafy (doto (a/chan) (a/take! identity) a/close!)) (state 0 0 true))
(check "a thread in >!!, unbuffered"
       (let [c (a/chan)] (a/thread (a/>!! c 1)) (settled c :put-count 1)) (state 1 0 false))
(check "a thread in >!!, full"
       (let [c (filled (a/chan 1) 0)] (a/thread (a/>!! c 1)) (settled c :put-count 1))
       (state 1 0 false 'FixedBuffer 1 1))
(check "a thread in <!!"
       (let [c (a/chan 3)] (a/thread (a/<!! c)) (settled c :take-count 1))
       (state 0 1 false 'FixedBuffer 0 3))
(check "a go in >!"
       (let [c (a/chan)] (a/go (a/>! c 1)) (settled c :put-count 1)) (state 1 0 false))
(check "a go in <!"
       (let [c (a/chan)] (a/go (a/<! c)) (settled c :take-count 1)) (state 0 1 false))
(check "alts!! waits on each of its ports"
       (let [c (a/chan) o (a/chan)]
         (a/thread (a/alts!! [c [o 1]]))
         [(settled c :take-count 1) (settled o :put-count 1)])
       [(state 0 1 false) (state 1 0 false)])

(check "a promise-chan closed with nothing in it holds nil"
       (d/datafy (doto (a/promise-chan) a/close!)) (state 0 0 true 'PromiseBuffer 1 1))

;; --- buffers -----------------------------------------------------------------
(check "a buffer by itself"
       (mapv d/datafy [(a/buffer 3) (a/dropping-buffer 4) (a/sliding-buffer 5)])
       [{:type 'FixedBuffer :count 0 :capacity 3}
        {:type 'DroppingBuffer :count 0 :capacity 4}
        {:type 'SlidingBuffer :count 0 :capacity 5}])
(check "a buffer and the channel over it agree"
       (let [b (a/buffer 2) c (filled (a/chan b) 1)] (= (d/datafy b) (:buffer (d/datafy c)))) true)
(check "a buffer's class" (.getName (class (a/sliding-buffer 1)))
       "clojure.core.async.impl.buffers.SlidingBuffer")

;; --- where it came from ------------------------------------------------------
(check "the channel is under ::d/obj"
       (let [c (a/chan)] (identical? c (::d/obj (meta (d/datafy c))))) true)
(check "the buffer is under ::d/obj"
       (let [b (a/buffer 1)] (identical? b (::d/obj (meta (d/datafy b))))) true)
(check "::d/class" (mapv #(::d/class (meta (d/datafy %))) [(a/chan) (a/buffer 1)])
       '[clojure.core.async.impl.channels.ManyToManyChannel
         clojure.core.async.impl.buffers.FixedBuffer])

(if (zero? @failures)
  (println "DATAFY-ASYNC OK")
  (println "DATAFY-ASYNC FAIL:" @failures "failure(s)"))
(System/exit (min 1 @failures))
