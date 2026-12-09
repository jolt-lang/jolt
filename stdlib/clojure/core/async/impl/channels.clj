;; clojure.core.async.impl.channels — the names upstream's channel namespace
;; gives code that reaches below the public API. A native channel already reports
;; the ManyToManyChannel class (host/chez/java/async.ss), so
;; (instance? clojure.core.async.impl.channels.ManyToManyChannel ch) answers
;; without this file; it carries chan, which upstream builds that type with.
(ns clojure.core.async.impl.channels
  (:require [clojure.core.async.impl.protocols]))

(defn chan
  "A channel over buf (nil for unbuffered), with an optional transducer and
  ex-handler, as clojure.core.async/chan."
  ([buf] (chan buf nil nil))
  ([buf xform] (chan buf xform nil))
  ([buf xform exh] (clojure.core.async/chan buf xform exh)))
