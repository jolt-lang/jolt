;;   Portions of this file are from ClojureScript's src/main/cljs/cljs/core.cljs,
;;   Copyright (c) Rich Hickey. All rights reserved.
;;   The use and distribution terms for that software are covered by the
;;   Eclipse Public License 1.0 (licenses/EPL-1.0.txt).

;; clojure.core — lazy tier. Canonical CLJS-based lazy seq fns.
;; Loaded after 30-macros.clj, so lazy-seq macro is available.
;;
;; Each fn ported from CLJS core.cljs, stripped of chunked-seq branches.

;; --- distinct --- (transducer + lazy collection arity; value-based dedup)
(defn distinct
  ([]
   (fn [rf]
     (let [seen (volatile! #{})]
       (fn ([] (rf)) ([result] (rf result))
         ([result input]
          (if (contains? @seen input)
            result
            (do (vswap! seen conj input) (rf result input))))))))
  ;; The reference reads the head TWICE and two different ways: f as
  ;; (nth coll 0 nil) via the [[f :as xs]] destructure, s as (seq coll). They agree
  ;; on everything nth accepts, so taking f off the seq we already hold is the same
  ;; value there — and it drops the only reason distinct refused a set or a map.
  ;; Widening only; see known-divergences (:permissive, "distinct / any seqable").
  ([coll]
   ;; A HASH set holds no two elements that are = to each other, so distinct over
   ;; one is exactly its seq: walking it against a `seen` set it can never hit is
   ;; pure cost (143.8ms vs 7.0ms over 100k elements).
   ;;
   ;; NOT (set? coll) alone. A sorted set whose comparator never reports 0 DOES
   ;; hold = duplicates — (conj (sorted-set-by (fn [a b] 1)) :x :x) has two :x —
   ;; so it must take the real walk. Excluding every sorted set is the conservative
   ;; side of that line: a default (sorted-set …) is =-consistent and merely keeps
   ;; paying the walk it always paid. The corpus pins the sorted-set-by case, so
   ;; collapsing this to (set? coll) fails the gate instead of silently answering
   ;; with duplicates.
   ;;
   ;; set? is the cheap half (28ns against sorted?'s ~1us), so it goes first: a
   ;; vector or a seq — every caller the JVM also serves — pays one type test and
   ;; nothing more. lazy-seq keeps construction side-effect-free and makes an empty
   ;; set answer () like (distinct []) rather than seq's nil.
   (if (and (set? coll) (not (sorted? coll)))
     (lazy-seq (seq coll))
     (let [step (fn step [xs seen]
                  (lazy-seq
                    ((fn [xs seen]
                       (when-let [s (seq xs)]
                         (let [f (first s)]
                           (if (contains? seen f)
                             (recur (rest s) seen)
                             (cons f (step (rest s) (conj seen f)))))))
                      xs seen)))]
       (step coll #{})))))


;; --- keep ---
;; The chunked branch is the reference's, verbatim in shape: realize the whole
;; chunk, pack what survives into a fresh (possibly smaller) chunk, and
;; chunk-cons it onto a lazy continuation over chunk-rest. Without it these three
;; walked a chunked source one element at a time while their siblings map/filter/
;; remove consumed it 32 at a time — measured as a realization-count divergence
;; too: (first (f g a-100-vector)) realized 1 here against the reference's 32.
(defn keep
  ([f]
   (fn [rf]
     (fn ([] (rf)) ([result] (rf result))
       ([result input]
        (let [v (f input)]
          (if (nil? v) result (rf result v)))))))
  ([f coll]
   (lazy-seq
    (when-let [s (seq coll)]
      (if (chunked-seq? s)
        (let [c (chunk-first s)
              size (count c)
              b (chunk-buffer size)]
          (dotimes [i size]
            (let [x (f (nth c i))]
              (when-not (nil? x)
                (chunk-append b x))))
          (chunk-cons (chunk b) (keep f (chunk-rest s))))
        (let [x (f (first s))]
          (if (nil? x)
            (keep f (rest s))
            (cons x (keep f (rest s))))))))))

;; --- keep-indexed ---
(defn keep-indexed
  ([f]
   (fn [rf]
     (let [ia (volatile! -1)]
       (fn ([] (rf)) ([result] (rf result))
         ([result input]
          (let [i (vswap! ia inc)
                v (f i input)]
            (if (nil? v) result (rf result v))))))))
  ([f coll]
   (letfn [(keepi [idx coll]
             (lazy-seq
               (when-let [s (seq coll)]
                 (if (chunked-seq? s)
                   (let [c (chunk-first s)
                         size (count c)
                         b (chunk-buffer size)]
                     (dotimes [i size]
                       (let [x (f (+ idx i) (nth c i))]
                         (when-not (nil? x)
                           (chunk-append b x))))
                     (chunk-cons (chunk b) (keepi (+ idx size) (chunk-rest s))))
                   (let [x (f idx (first s))]
                     (if (nil? x)
                       (keepi (inc idx) (rest s))
                       (cons x (keepi (inc idx) (rest s)))))))))]
     (keepi 0 coll))))

;; --- map-indexed ---
(defn map-indexed
  ([f]
   (fn [rf]
     (let [i (volatile! -1)]
       (fn ([] (rf)) ([result] (rf result))
         ([result input] (rf result (f (vswap! i inc) input)))))))
  ([f coll]
   (letfn [(mapi [idx coll]
             (lazy-seq
               (when-let [s (seq coll)]
                 (if (chunked-seq? s)
                   (let [c (chunk-first s)
                         size (count c)
                         b (chunk-buffer size)]
                     (dotimes [i size]
                       (chunk-append b (f (+ idx i) (nth c i))))
                     (chunk-cons (chunk b) (mapi (+ idx size) (chunk-rest s))))
                   (cons (f idx (first s)) (mapi (inc idx) (rest s)))))))]
     (mapi 0 coll))))

;; --- cycle --- is native (seq.ss jolt-cycle): clojure.lang.Cycle, lazy over
;; coll's seq, and the seq kind its hash refuses on (CLJ-2839).

;; --- repeatedly --- ((f) throws on a non-fn; (take n …) throws on a non-number
;; count — both enforced by the host (jolt-call / take), so the canonical
;; CLJ form matches the repeatedly.cljc exception cases.)
(defn repeatedly
  ([f] (lazy-seq (cons (f) (repeatedly f))))
  ([n f] (take n (repeatedly f))))

;; --- repeat ---
;; NATIVE: host/chez/seq.ss jolt-repeat, registered in ns.ss — a clojure.lang.Repeat
;; whose cells carry the count left, so drop skips ahead (Repeat implements IDrop)
;; and realized? refuses it (a Repeat is not IPending). The count is coerced up
;; front, as Repeat.create's long parameter is: a nil count throws at the call;
;; 3.99 is 3.

;; --- iterate ---
;; NATIVE: host/chez/seq.ss jolt-iterate, registered in ns.ss. f is applied
;; lazily, inside the tail thunk — (first (iterate f x)) is x with no call to f,
;; matching clojure.lang.Iterate.
;;
;; The Clojure spelling was (cons x (lazy-seq (iterate f (f x)))): correct, but
;; two records and two closures per element — lazy-seq allocates a closure plus a
;; jolt-lazyseq node, then cons-over-lazyseq wraps that in a cseq cell plus
;; another closure to keep the tail unforced. The native builds the cell directly
;; (one of each), which is the same contract at ~4x less allocation.


;; --- partition-all --- (transducer + [n coll] + [n step coll])
;; The collection arities realize EXACTLY n per chunk via a first/rest loop and
;; continue from the advanced cursor (not a re-drop / nthrest), so they realize
;; minimally — the laziness counters depend on this.
;; (A take/nthrest form is correct but over-realizes.)
(defn partition-all
  ;; The JVM's transducer arity takes ^long n and sizes an ArrayList by it: 2.0
  ;; chunks by 2, and a negative n is refused once the transducer is applied.
  ([n]
   (let [n (long n)]
     (fn [rf]
       (when (neg? n)
         (throw (new IllegalArgumentException (str "Illegal Capacity: " n))))
       (let [a (volatile! [])]
         (fn
           ([] (rf))
           ([result]
            (let [result (if (zero? (count @a))
                           result
                           (let [v @a] (vreset! a []) (unreduced (rf result v))))]
              (rf result)))
           ([result input]
            (vswap! a conj input)
            (if (= n (count @a))
              (let [v @a] (vreset! a []) (rf result v))
              result)))))))
  ([n coll]
   (letfn [(go [s]
             (lazy-seq
               (when (seq s)
                 ;; realize exactly n via first/rest (minimal realization), but emit
                 ;; the chunk as a SEQ — JVM partition-all chunks are seqs, not
                 ;; vectors (partitionv-all is the vector variant).
                 (loop [i 0 acc () cur s]
                   (if (and (< i n) (seq cur))
                     (recur (inc i) (cons (first cur) acc) (rest cur))
                     (cons (reverse acc) (go cur)))))))]
     (go coll)))
  ([n step coll]
   (letfn [(go [s]
             (lazy-seq
               (when (seq s)
                 (cons (take n s) (go (nthrest s step))))))]
     (go coll))))

;; Clojure 1.12's vector partitions, ported as written: each partition is built
;; with (into [] (take n) …) and the walk advances by nthrest/drop, so a step past
;; the end stops cleanly and the pad arity tops up only the last partition.
(defn partitionv
  ([n coll]
   (partitionv n n coll))
  ([n step coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [p (into [] (take n) s)]
         (when (= n (count p))
           (cons p (partitionv n step (nthrest s step))))))))
  ([n step pad coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [p (into [] (take n) s)]
         (if (= n (count p))
           (cons p (partitionv n step pad (nthrest s step)))
           (list (into [] (take n) (concat p pad)))))))))

(defn partitionv-all
  ([n]
   (partition-all n))
  ([n coll]
   (partitionv-all n n coll))
  ([n step coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [seg (into [] (take n) coll)]
         (cons seg (partitionv-all n step (drop step s))))))))

(defn splitv-at [n coll]
  [(into [] (take n) coll) (drop n coll)])

;; --- canonical lazy + transducer arities -------------------------------------

(defn interpose
  ([sep]
   (fn [rf]
     (let [started (volatile! false)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (if (deref started)
            (let [sepr (rf result sep)]
              (if (reduced? sepr)
                sepr
                (rf sepr input)))
            (do (vreset! started true)
                (rf result input))))))))
  ([sep coll]
   (drop 1 (interleave (repeat sep) coll))))

(defn take-nth
  ([n]
   (fn [rf]
     (let [iv (volatile! -1)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (let [i (vswap! iv inc)]
            (if (zero? (rem i n))
              (rf result input)
              result)))))))
  ([n coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (cons (first s) (take-nth n (drop n s)))))))

;; --- pmap family: parallel map over real-thread futures ----------------------
;; Each element's work runs on its own OS thread with SNAPSHOT semantics
;; (futures marshal captured state — pure fns only, mutations don't propagate
;; back). Semi-lazy: spawns a look-ahead of 2 + the host's processor count ahead
;; of consumption, as Clojure does, so the realization window is bounded. Does not
;; force the entire input collection — (first (take 2 (pmap inc (range)))) terminates.
;; All futures are spawned up front (doall), then derefed in order:
;; coarse-grained work only, as with Clojure's pmap.

(defn pmap
  ([f coll]
   (let [n (+ 2 (jolt.host/available-processors))  ;; bounded look-ahead window
         rets (map (fn [x] (future (f x))) coll)]
     (letfn [(step [vs fs]
               (lazy-seq
                 (if-let [s (seq fs)]
                   (cons (deref (first vs)) (step (rest vs) (rest s)))
                   (map deref vs))))]
       (step rets (drop n rets)))))
  ([f coll & colls]
   (pmap (fn [xs] (apply f xs)) (apply map vector coll colls))))

(defn pcalls [& fns] (pmap (fn [f] (f)) fns))
