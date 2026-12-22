;; The reduce/datafy extension points core exposes as protocols. jolt implements
;; reduce natively over its own collections, so these exist for the libraries that
;; EXTEND them to their own types, and for code that calls coll-reduce or
;; kv-reduce directly — not as the path core's own reduce takes.
;;
;; Datafiable and Navigable are :extend-via-metadata, as in the reference: a value
;; can carry its own datafy/nav under the method symbol in its metadata.
;;
;; reduce and reduce-kv consult CollReduce and IKVReduce when a user type
;; (record, deftype, reify) implements one, in the JVM's order: reduce takes an
;; IReduceInit (with init) or IReduce (without) first, reduce-kv the type's
;; impl first. An extension to one of jolt's own collection types is not
;; consulted: those reduce natively. The defaults below are what the protocols
;; answer for every other value, through core's own reduce.
(ns clojure.core.protocols)

(defprotocol CollReduce
  "Protocol for collection types that can implement reduce faster than the
  sequence walk. Called by clojure.core/reduce."
  (coll-reduce [coll f] [coll f val]))

(defprotocol InternalReduce
  "Protocol for concrete seq types that can reduce themselves faster than the
  first/next walk. Called by clojure.core/reduce."
  (internal-reduce [seq f start]))

(defprotocol IKVReduce
  "Protocol for key/value collections that can implement reduce-kv themselves.
  Called by clojure.core/reduce-kv."
  (kv-reduce [amap f init]))

;; Core's reduce never comes back here for a value that has no impl of its own,
;; so the Object defaults cannot loop.
(extend-protocol CollReduce
  nil
  (coll-reduce
    ([_ f] (f))
    ([_ _ val] val))

  Object
  (coll-reduce
    ([coll f] (reduce f coll))
    ([coll f val] (reduce f val coll))))

(extend-protocol InternalReduce
  nil
  (internal-reduce [_ _ val] val)

  Object
  (internal-reduce [s f val]
    (loop [s (seq s) val val]
      (if s
        (let [ret (f val (first s))]
          (if (reduced? ret) @ret (recur (next s) ret)))
        val))))

(extend-protocol IKVReduce
  nil
  (kv-reduce [_ _ init] init)

  Object
  (kv-reduce [amap f init] (reduce-kv f init amap)))

(defprotocol Datafiable
  :extend-via-metadata true
  (datafy [o] "Return a representation of o as data (default identity)."))

;; The defaults are what make the "default identity" in those docstrings true:
;; without them every datafy/nav on an un-extended value is a dispatch miss
;; rather than the identity clojure.datafy is written to expect.
(extend-protocol Datafiable
  nil
  (datafy [_] nil)

  Object
  (datafy [x] x))

(defprotocol Navigable
  :extend-via-metadata true
  (nav [coll k v] "Return v as it exists in coll, navigating if needed."))

(extend-protocol Navigable
  Object
  (nav [_ _ x] x))

(defn iterator-reduce!
  "Reduces the remaining elements of a java.util.Iterator with f, as
  coll-reduce does a collection: with no val, the first element is the
  initial value, and (f) is the result when there is none."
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
