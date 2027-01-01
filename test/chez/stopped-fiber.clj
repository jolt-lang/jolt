;; Stopping a fiber where it waits, for the tests of what a stopped one leaves behind.
;; They run from the root of the repository and (load-file "test/chez/stopped-fiber.clj").
(ns stopped-fiber
  (:require [jolt.fibers :as fibers]))

(defn stop-in-wait!
  "Stop fib with the throwable e, by stop! (fibers/kill! or fibers/interrupt!), in its wait
  for the promise go, and deliver go after that. fib delivers waiting when it comes to the
  wait.

  A fiber is stopped at its next park. One that has not parked yet takes what it waits for
  if that is there first, and can be through with the code under test before the stop
  lands. So this waits for the park."
  [stop! fib e waiting go]
  (deref waiting 5000 nil)
  (loop [tries 1000]
    (when (and (pos? tries) (not= :parked (fibers/state fib)))
      (Thread/sleep 5)
      (recur (dec tries))))
  (stop! fib e)
  (deliver go true))
