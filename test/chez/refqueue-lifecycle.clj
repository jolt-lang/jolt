;; A reference's one trip through its ReferenceQueue, with the collector in the
;; loop (#2259 follow-up). The JVM-only half (enqueue, isEnqueued, remove's
;; timeout) is in corpus.edn; this is the half that needs a collection.
;;
;; - a reference cleared by the program is not enqueued when its referent goes
;; - a reference enqueued by hand comes off once, not again when its referent goes
;; - blocked remove() calls are each handed a reference the collector enqueued,
;;   several waiters on one queue included; a virtual thread's remove() too,
;;   woken by an enqueue and by the collection
;; - a thread blocked in remove() is thrown out by an interrupt
(import '[java.lang.ref ReferenceQueue WeakReference])

(defn drain [q] (loop [acc []] (if-let [r (.poll q)] (recur (conj acc r)) acc)))

(defn collect-until [pred]
  (loop [tries 0]
    (System/gc)
    (cond (pred) true
          (< tries 100) (do (Thread/sleep 10) (recur (inc tries)))
          :else false)))

(def results (atom []))
(defn check [label ok?] (swap! results conj [label ok?]))

;; cleared before its referent goes: the control reference arrives, it does not
(let [q (ReferenceQueue.)
      cleared (WeakReference. (object-array 1) q)
      control (WeakReference. (object-array 1) q)
      _ (.clear cleared)
      seen (atom [])]
  (collect-until #(do (swap! seen into (drain q)) (some (fn [r] (identical? r control)) @seen)))
  (dotimes [_ 3] (System/gc))
  (swap! seen into (drain q))
  (check "cleared is not enqueued"
         (and (some #(identical? % control) @seen)
              (not-any? #(identical? % cleared) @seen))))

;; enqueued by hand, then its referent goes: one trip, not two
(let [q (ReferenceQueue.)
      by-hand (WeakReference. (object-array 1) q)
      control (WeakReference. (object-array 1) q)
      first-trip (do (.enqueue by-hand) (drain q))
      seen (atom [])]
  (collect-until #(do (swap! seen into (drain q)) (some (fn [r] (identical? r control)) @seen)))
  (dotimes [_ 3] (System/gc))
  (swap! seen into (drain q))
  (check "enqueued by hand comes off once"
         (and (= 1 (count (filter #(identical? % by-hand) first-trip)))
              (not-any? #(identical? % by-hand) @seen)
              (not (.isEnqueued by-hand))
              (false? (.enqueue by-hand)))))

;; remove() blocks until the collector delivers: the referent is held until the
;; waiter has been waiting a while, so an answer before that is a wrong one
(let [q (ReferenceQueue.)
      holder (atom (object-array 1))
      r (WeakReference. @holder q)
      f (future (.remove q))]
  (Thread/sleep 100)
  (reset! holder nil)
  (collect-until #(realized? f))
  (check "remove is handed a collected reference" (identical? r (deref f 2000 :timeout))))

;; four remove() calls blocked on one queue, four referents collected: each
;; waiter is woken by the collection and gets its own reference
(let [q (ReferenceQueue.)
      holder (atom (vec (repeatedly 4 #(object-array 1))))
      refs (mapv #(WeakReference. % q) @holder)
      waiters (vec (repeatedly 4 #(future (.remove q 5000))))]
  (Thread/sleep 100)
  (reset! holder nil)
  (collect-until #(every? realized? waiters))
  (let [got (mapv #(deref % 2000 :timeout) waiters)]
    (check "blocked waiters share out the collected references"
           (and (= 4 (count (set (map #(System/identityHashCode %) got))))
                (every? (fn [r] (some #(identical? r %) got)) refs)))))

;; remove() from a virtual thread is handed what another thread enqueues
(let [q (ReferenceQueue.)
      r (WeakReference. (Object.) q)
      out (promise)]
  (Thread/startVirtualThread (fn [] (deliver out (.remove q 5000))))
  (Thread/sleep 50)
  (.enqueue r)
  (check "remove on a virtual thread" (identical? r (deref out 3000 :timeout))))

;; a virtual thread's remove() is woken by the collection too: the fiber parks,
;; and the park must not take it off the handler's list of waiting queues. The
;; wait is untimed, so nothing but the collection can end it: a timed park's
;; deadline poke would hide a waiter the handler has lost.
(let [q (ReferenceQueue.)
      holder (atom (object-array 1))
      r (WeakReference. @holder q)
      out (promise)]
  (Thread/startVirtualThread (fn [] (deliver out (.remove q))))
  (Thread/sleep 100)
  (reset! holder nil)
  (collect-until #(realized? out))
  (check "a virtual thread's remove is woken by the collection"
         (identical? r (deref out 0 :timeout))))

;; an interrupt ends a blocked remove()
(let [q (ReferenceQueue.)
      out (promise)
      t (Thread. (fn [] (deliver out (try (.remove q) :returned
                                          (catch InterruptedException _ :interrupted)))))]
  (.start t)
  (Thread/sleep 50)
  (.interrupt t)
  (check "an interrupt ends remove" (= :interrupted (deref out 2000 :timeout))))

(let [bad (remove second @results)]
  (if (empty? bad)
    (println "REFQUEUE-LIFECYCLE OK" (count @results))
    (println "REFQUEUE-LIFECYCLE FAIL" (mapv first bad))))
(shutdown-agents)
