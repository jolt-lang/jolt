(ns cleaner-test
  (:import [java.lang.ref Cleaner Cleaner$Cleanable]))

(defn runnable [f]
  (reify Runnable (run [_] (f))))

(defn discard-referent! [cleaner action]
  (.register cleaner (Object.) (runnable action)))

;; The daemon takes nothing from the thread that created the Cleaner, and an
;; action's interrupt of itself ends with that action. The first create is the
;; one that starts the daemon, so this comes first in the file.
(def ^:dynamic *bound* :root)
(let [cleaner (binding [*bound* :creator] (Cleaner/create))
      seen (promise)
      interrupted (promise)
      after (promise)]
  (discard-referent! cleaner #(deliver seen [*bound* (ns-name *ns*)]))
  (System/gc)
  (assert (= [:root 'clojure.core] (deref seen 5000 :timeout)))
  (discard-referent! cleaner #(do (.interrupt (Thread/currentThread)) (deliver interrupted true)))
  (System/gc)
  (assert (= true (deref interrupted 5000 :timeout)))
  (discard-referent! cleaner #(deliver after (Thread/interrupted)))
  (System/gc)
  (assert (= false (deref after 5000 :timeout))))

(let [cleaner (Cleaner/create)
      referent (Object.)
      held (atom referent)
      calls (atom 0)
      cleanable (.register cleaner referent (runnable #(swap! calls inc)))]
  (assert (instance? Cleaner$Cleanable cleanable))
  (System/gc)
  (assert (identical? referent @held))
  (assert (zero? @calls))
  (.clean cleanable)
  (.clean cleanable)
  (assert (= 1 @calls))
  (assert (try (.register cleaner nil (runnable identity))
               false (catch NullPointerException _ true)))
  (assert (try (.register cleaner referent nil)
               false (catch NullPointerException _ true))))

(let [cleaner (Cleaner/create)
      referent (Object.)
      retained (atom referent)
      throwing (.register cleaner referent (runnable #(throw (ex-info "explicit" {}))))]
  (assert (= "explicit" (try (.clean throwing) (catch Exception e (ex-message e)))))
  (assert (nil? (.clean throwing)))
  (assert (identical? referent @retained)))

;; Only the dispatcher can fulfil these promises. No subsequent Cleaner call
;; or polling takes place while the test waits.
(let [cleaner (Cleaner/create)
      threw (promise)
      cleaned (promise)]
  (discard-referent! cleaner #(do (deliver threw true) (throw (ex-info "automatic" {}))))
  (System/gc)
  (assert (= true (deref threw 5000 :timeout)))
  (discard-referent! cleaner #(deliver cleaned (.isDaemon (Thread/currentThread))))
  (System/gc)
  (assert (= true (deref cleaned 5000 :timeout))))

(defn register-all! [cleaner referents action]
  (doseq [referent referents]
    (.register cleaner referent (runnable action))))

(defn await-collection [result]
  (loop [attempts 20]
    (System/gc)
    (let [value (deref result 100 ::pending)]
      (if (and (= ::pending value) (pos? attempts))
        (recur (dec attempts))
        value))))

;; Retain the referents while discarding every Cleanable. Each action must
;; still be registered, and none may run until its referent is released.
(let [cleaner (Cleaner/create)
      referents (atom (mapv (fn [_] (Object.)) (range 32)))
      calls (atom 0)
      all-cleaned (promise)]
  (register-all! cleaner @referents
                 #(when (= 32 (swap! calls inc))
                    (deliver all-cleaned true)))
  (dotimes [_ 3] (System/gc) (Thread/sleep 25))
  (assert (= 32 (count @referents)))
  (assert (zero? @calls))
  (reset! referents nil)
  (assert (= true (await-collection all-cleaned))))

;; A blocked cleaning action must not stop the mutators or a later collection.
(let [cleaner (Cleaner/create)
      entered (promise)
      release (promise)
      finished (promise)]
  (discard-referent! cleaner #(do (deliver entered true) @release (deliver finished true)))
  (System/gc)
  (assert (= true (deref entered 5000 :timeout)))
  (try
    (System/gc)
    (finally (deliver release true)))
  (assert (= true (deref finished 5000 :timeout))))

(let [cleaner (Cleaner/create)
      total (atom 0)
      cleanables (mapv (fn [_] (discard-referent! cleaner #(swap! total inc))) (range 100))
      start (promise)
      manual (future @start (doseq [c cleanables] (.clean c)))]
  (deliver start true)
  (System/gc)
  (assert (nil? (deref manual 5000 :timeout)))
  (doseq [c cleanables] (.clean c))
  (assert (= 100 @total)))

(shutdown-agents)
(println "CLEANER-TEST OK")
