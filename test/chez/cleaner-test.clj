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
      after (promise)
      later (promise)]
  (discard-referent! cleaner #(deliver seen [*bound* (ns-name *ns*)]))
  (System/gc)
  (assert (= [:root 'clojure.core] (deref seen 5000 :timeout)))
  (discard-referent! cleaner #(do (.interrupt (Thread/currentThread)) (deliver interrupted true)))
  (System/gc)
  (assert (= true (deref interrupted 5000 :timeout)))
  (discard-referent! cleaner #(deliver after [(Thread/interrupted) (Thread/currentThread)]))
  (System/gc)
  (let [[flag thread] (deref after 5000 [:timeout])]
    (assert (= false flag))
    ;; nor does an interrupt from outside, while the daemon waits
    (.interrupt ^Thread thread)
    (Thread/sleep 50)
    (discard-referent! cleaner #(deliver later (Thread/interrupted)))
    (System/gc)
    (assert (= false (deref later 5000 :timeout)))))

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

;; A Cleaner made with a ThreadFactory runs its actions on the thread the factory
;; answers, made a daemon, which ends once the Cleaner and what it watches are gone.
(let [made (atom nil)
      cleaner (atom (Cleaner/create
                      (reify java.util.concurrent.ThreadFactory
                        (newThread [_ r] (reset! made (Thread. ^Runnable r "own-cleaner"))))))
      ^Thread thread @made
      threw (promise)
      cleaned (promise)
      held (atom (Object.))
      by-hand (promise)
      interrupted (promise)]
  (assert (and (.isAlive thread) (.isDaemon thread)))
  (discard-referent! @cleaner #(do (deliver threw (.getName (Thread/currentThread))) (throw (ex-info "own" {}))))
  (assert (= "own-cleaner" (await-collection threw)))
  (discard-referent! @cleaner #(deliver cleaned (Thread/currentThread)))
  (assert (identical? thread (await-collection cleaned)))
  ;; an interrupt while the thread waits neither ends it nor reaches a later action
  (.interrupt thread)
  (Thread/sleep 100)
  (assert (.isAlive thread))
  (discard-referent! @cleaner #(deliver interrupted [(Thread/interrupted) (Thread/currentThread)]))
  (assert (= [false thread] (await-collection interrupted)))
  (.clean (.register @cleaner @held (runnable #(deliver by-hand (Thread/currentThread)))))
  (assert (identical? (Thread/currentThread) (deref by-hand 0 :timeout)))
  (dotimes [_ 3] (System/gc))
  (assert (.isAlive thread))
  (reset! cleaner nil)
  (assert (loop [attempts 40]
            (System/gc)
            (.join thread 50)
            (or (not (.isAlive thread)) (and (pos? attempts) (recur (dec attempts)))))))
;; a virtual one as well, where the wait for a referent parks
(let [cleaner (Cleaner/create (.factory (Thread/ofVirtual)))
      cleaned (promise)]
  (discard-referent! cleaner #(throw (ex-info "own" {})))
  (discard-referent! cleaner #(deliver cleaned (.isVirtual (Thread/currentThread))))
  (assert (= true (await-collection cleaned))))
(assert (= "threadFactory" (try (Cleaner/create nil) (catch NullPointerException e (ex-message e)))))
(assert (= "Cannot invoke \"java.lang.Thread.setDaemon(boolean)\" because \"thread\" is null"
           (try (Cleaner/create (reify java.util.concurrent.ThreadFactory (newThread [_ _] nil)))
                (catch NullPointerException e (ex-message e)))))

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
  ;; a clean whose action another thread has taken returns while that one runs it
  (loop [attempts 200]
    (when (and (pos? attempts) (< @total 100))
      (Thread/sleep 10)
      (recur (dec attempts))))
  (assert (= 100 @total)))

(shutdown-agents)
(println "CLEANER-TEST OK")
