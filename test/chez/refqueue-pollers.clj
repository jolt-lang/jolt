;; A java.lang.ref.ReferenceQueue polled from several threads at once (#2259).
;;
;; Taking an entry out of the Chez guardian behind a ReferenceQueue is an
;; unlocked read-modify-write of the guardian's queue. Two pollers draining it
;; together could both take the same head cell, and the slower one then stored
;; #f as the queue's head: from then on every poll faulted with `invalid memory
;; reference` at address 0xd, on every thread. Spindel's savepoint stress test
;; hit it as a native fault on a worker.
;;
;; Four threads poll one queue while rounds of weak references to fresh objects
;; are made and dropped. Every reference must come off the queue exactly once:
;; a fault, a lost reference or a doubled one fails the run.
(import '[java.lang.ref ReferenceQueue WeakReference])

(def rounds 40)
(def per-round 400)

(let [q (ReferenceQueue.)
      made (atom [])
      seen (java.util.IdentityHashMap.)
      dupes (atom 0)
      stop (atom false)
      pollers (doall
               (for [_ (range 4)]
                 (future
                   (loop []
                     (if-let [r (.poll q)]
                       (do (locking seen
                             (when (.put seen r true) (swap! dupes inc)))
                           (recur))
                       (when-not @stop (Thread/yield) (recur)))))))]
  (dotimes [_ rounds]
    (let [refs (vec (for [i (range per-round)] (WeakReference. (object-array [i]) q)))]
      (swap! made conj refs)
      (System/gc)))
  ;; the last round's referents are collected by a later collection
  (loop [tries 0]
    (System/gc)
    (when (and (< (locking seen (.size seen)) (* rounds per-round)) (< tries 200))
      (Thread/sleep 10)
      (recur (inc tries))))
  (reset! stop true)
  (run! deref pollers)
  (let [n (.size seen)
        want (* rounds per-round)
        all-ours? (every? #(.containsKey seen %) (apply concat @made))]
    (if (and (= n want) (zero? @dupes) all-ours?)
      (println "REFQUEUE-POLLERS OK" n)
      (println "REFQUEUE-POLLERS FAIL polled" n "of" want "dupes" @dupes "all-ours" all-ours?))))
;; the future pool's idle threads would hold the exit for their keep-alive
(shutdown-agents)
