(ns app.core
  (:require [clojure.core.async :as a] [clojure.core.async.impl.protocols :as p]))
;; A port of the program's own: the channel ops, which are native, call
;; clojure.core.async's __custom-* fns and the Handler's by name, which the shake
;; must keep.
(defn -main [& _]
  (let [c (a/chan 1)
        port (reify p/ReadPort (take! [_ h] (p/take! c h))
                    p/WritePort (put! [_ v h] (p/put! c v h))
                    p/Channel (close! [_] (a/close! c)) (closed? [_] false))]
    (println (a/>!! port 1))
    (println (a/<!! port))
    (println (a/offer! port 2) (a/poll! port))
    (a/close! port)
    (println (a/<!! c))))
