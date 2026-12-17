;;   Portions of this file are from Clojure's src/clj/clojure/core/protocols.clj,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).
;;
;; The reduce/datafy extension points core exposes as protocols, part of every
;; boot as on the JVM. jolt reduces its own collections natively, and the impls
;; below for core's types run that native reduction. A type a program extends one
;; of the reduce protocols to is reduced by its own impl instead (protocols.ss
;; note-reduce-impl!).
;;
;; Datafiable and Navigable are :extend-via-metadata, as in the reference: a value
;; can carry its own datafy/nav under the method symbol in its metadata.
(ns clojure.core.protocols)

(defprotocol CollReduce
  "Protocol for collection types that can implement reduce faster than
  first/next recursion. Called by clojure.core/reduce. Baseline
  implementation defined in terms of Iterable."
  (coll-reduce [coll f] [coll f val]))

(defprotocol InternalReduce
  "Protocol for concrete seq types that can reduce themselves
   faster than first/next recursion. Called by clojure.core/reduce."
  (internal-reduce [seq f start]))

(defn- seq-reduce
  ([coll f] (clojure.core/__seq-reduce coll f))
  ([coll f val] (clojure.core/__seq-reduce coll f val)))

(defn iterator-reduce!
  ([iter f]
   (if (.hasNext iter)
     (iterator-reduce! iter f (.next iter))
     (f)))
  ([iter f val]
   (loop [ret val]
     (if (.hasNext iter)
       (let [ret (f ret (.next iter))]
         (if (reduced? ret)
           @ret
           (recur ret)))
       ret))))

(defn- iter-reduce
  ([coll f] (clojure.core/__reduce-native f coll))
  ([coll f val] (clojure.core/__reduce-native f val coll)))

(extend nil CollReduce {:coll-reduce iter-reduce})
(extend Object CollReduce {:coll-reduce seq-reduce})
(extend clojure.lang.IReduceInit CollReduce {:coll-reduce iter-reduce})
;; aseqs are iterable, masking internal-reducers
(extend clojure.lang.ASeq CollReduce {:coll-reduce seq-reduce})
(extend clojure.lang.LazySeq CollReduce {:coll-reduce seq-reduce})
(extend clojure.lang.PersistentVector CollReduce {:coll-reduce seq-reduce})
(extend Iterable CollReduce {:coll-reduce iter-reduce})
(extend clojure.lang.APersistentMap$KeySeq CollReduce {:coll-reduce iter-reduce})
(extend clojure.lang.APersistentMap$ValSeq CollReduce {:coll-reduce iter-reduce})

(defn- internal-seq-reduce [s f val]
  (clojure.core/__reduce-native f val s))

(extend nil InternalReduce {:internal-reduce internal-seq-reduce})
(extend clojure.lang.IChunkedSeq InternalReduce {:internal-reduce internal-seq-reduce})
(extend clojure.lang.StringSeq InternalReduce {:internal-reduce internal-seq-reduce})
(extend Object InternalReduce {:internal-reduce internal-seq-reduce})

(defprotocol IKVReduce
  "Protocol for concrete associative types that can reduce themselves
   via a function of key and val faster than first/next recursion over map
   entries. Called by clojure.core/reduce-kv, and has same
   semantics (just different arg order)."
  (kv-reduce [amap f init]))

(defn- default-kv-reduce [amap f init]
  (clojure.core/__reduce-kv-native f init amap))

(extend nil IKVReduce {:kv-reduce default-kv-reduce})
(extend Object IKVReduce {:kv-reduce default-kv-reduce})
(extend clojure.lang.IKVReduce IKVReduce {:kv-reduce default-kv-reduce})

;; any reduce impl registered after this is a program's (protocols.ss)
(clojure.core/__core-reduce-impls-done!)

(defprotocol Datafiable
  :extend-via-metadata true

  (datafy [o] "return a representation of o as data (default identity)"))

(extend-protocol Datafiable
  nil
  (datafy [_] nil)

  Object
  (datafy [x] x))

(defprotocol Navigable
  :extend-via-metadata true

  (nav [coll k v] "return (possibly transformed) v in the context of coll and k (a key/index or nil),
defaults to returning v."))

(extend-protocol Navigable
  Object
  (nav [_ _ x] x))
