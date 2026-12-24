;; A continuation captured by user code running inside into, vec, mapv, set,
;; group-by, frequencies or a sorted map's conj (a mapping fn, a lazy seq's fn,
;; a self-reducing source's reduce, a sort-by key fn, zipmap's lazy keys or
;; values, update-vals' fn, an edn :readers fn) and resumed later sees
;; the output as it was at capture time: after the call returned, and from
;; further along the same fold. These fold onto an immutable list whenever user
;; code can run, and build the result after (seq.ss into-gather, gather-fold, or
;; a fun transient).
;; Transducer into is covered by trace-smoke.sh's re-entry builds.
(ns into-reentry-test (:require [clojure.core.protocols :as p] [jolt.scheme :as scheme] [clojure.edn :as edn]))

(def capture (scheme/proc "call/cc"))
(def fails (atom 0))

(defn subs* [s] (if (> (count s) 300) (str (subs s 0 300) "...") s))
(defn check [label expected actual]
  (when-not (= expected actual)
    (swap! fails inc)
    (println "into-reentry FAIL:" label "expected" (subs* (pr-str expected)) "got" (subs* (pr-str actual)))))

;; capture at x=2, resume once after the build has returned
(defn after-return [build]
  (let [saved (atom nil) results (atom [])
        out (build (fn [x] (if (= x 2) (capture (fn [k] (reset! saved k) x)) x)))
        done (swap! results conj out)]
    (if (= 1 (count done)) (@saved 20) done)))

;; capture at x=2, resume it once from x=4 of the same fold
(defn mid-fold [build]
  (let [saved (atom nil) resumed (atom false)]
    (build (fn [x]
             (cond (= x 2) (capture (fn [k] (reset! saved k) x))
                   (and (= x 4) (compare-and-set! resumed false true)) (@saved 20)
                   :else x)))))

(def src [1 2 3 4 5])
(def kv (fn [f] (map (fn [x] [x (f x)]) src)))
(def long-kv (fn [f] (map (fn [x] [x (f x)]) (range 1 80))))
(def long-want (fn [v2] (into (sorted-map) (map (fn [x] [x (if (= x 2) v2 x)]) (range 1 80)))))

(doseq [[label build first second]
        [["into []"         #(into [] (map % src))               [1 2 3 4 5] [1 20 3 4 5]]
         ["into [0]"        #(into [0] (map % src))              [0 1 2 3 4 5] [0 1 20 3 4 5]]
         ["into #{}"        #(into #{} (map % src))              #{1 2 3 4 5} #{1 20 3 4 5}]
         ["into {}"         #(into {} (kv %))                    {1 1 2 2 3 3 4 4 5 5} {1 1 2 20 3 3 4 4 5 5}]
         ["into sorted-set" #(into (sorted-set) (map % src))     #{1 2 3 4 5} #{1 20 3 4 5}]
         ["into sorted-map" #(into (sorted-map) (long-kv %))     (long-want 2) (long-want 20)]
         ["into eduction"   #(into [] (eduction (map %) src))    [1 2 3 4 5] [1 20 3 4 5]]
         ["vec eduction"    #(vec (eduction (map %) src))        [1 2 3 4 5] [1 20 3 4 5]]
         ["vec lazy"        #(vec (map % src))                   [1 2 3 4 5] [1 20 3 4 5]]
         ["mapv"            #(mapv % src)                        [1 2 3 4 5] [1 20 3 4 5]]
         ["mapv keyword"    (fn [f] (mapv :k (map (fn [x] {:k (f x)}) src))) [1 2 3 4 5] [1 20 3 4 5]]
         ["set"             #(set (map % src))                   #{1 2 3 4 5} #{1 20 3 4 5}]
         ["group-by"        #(group-by even? (map % src))        {false [1 3 5] true [2 4]} {false [1 3 5] true [20 4]}]
         ["group-by key fn" (fn [f] (group-by f src))            {1 [1] 2 [2] 3 [3] 4 [4] 5 [5]} {1 [1] 20 [2] 3 [3] 4 [4] 5 [5]}]
         ["frequencies"     #(frequencies (map % src))           {1 1 2 1 3 1 4 1 5 1} {1 1 20 1 3 1 4 1 5 1}]
         ["frequencies eduction" #(frequencies (eduction (map %) src)) {1 1 2 1 3 1 4 1 5 1} {1 1 20 1 3 1 4 1 5 1}]
         ["filterv eduction" #(filterv pos? (eduction (map %) src)) [1 2 3 4 5] [1 20 3 4 5]]
         ["filterv lazy"    #(filterv pos? (map % src))          [1 2 3 4 5] [1 20 3 4 5]]
         ["sort-by"         (fn [f] (sort-by f src))     [1 2 3 4 5] [1 3 4 5 2]]
         ["sort-by comparator" (fn [f] (sort-by f > [1 2 3 4 5])) [5 4 3 2 1] [2 5 4 3 1]]
         ["zipmap vals"     #(zipmap src (map % src))            {1 1 2 2 3 3 4 4 5 5} {1 1 2 20 3 3 4 4 5 5}]
         ["zipmap keys"     #(zipmap (map % src) src)            {1 1 2 2 3 3 4 4 5 5} {1 1 20 2 3 3 4 4 5 5}]
         ["update-vals"     #(update-vals {:a 1 :b 2 :c 3 :d 4} %) {:a 1 :b 2 :c 3 :d 4} {:a 1 :b 20 :c 3 :d 4}]
         ["update-vals vector" #(update-vals src %)              [1 2 3 4 5] [1 20 3 4 5]]
         ["conj sorted-map"  (fn [f] (apply conj (sorted-map) (long-kv f))) (long-want 2) (long-want 20)]
         ["edn :readers"    (fn [f] (edn/read-string {:readers {'n (fn [x] (f x))}}
                                                     "{:a #n 1 :b #n 2 :c #n 3 :d #n 4 :e #n 5}"))
          {:a 1 :b 2 :c 3 :d 4 :e 5} {:a 1 :b 20 :c 3 :d 4 :e 5}]]]
  (check (str label " after return") [first second]
         (try (after-return build) (catch Throwable e [:threw (ex-message e)])))
  (check (str label " mid-fold") second
         (try (mid-fold build) (catch Throwable e [:threw (ex-message e)]))))

;; Code handed the accumulator (a source's own reduce gets it as init, a
;; transducer step as its acc) can use it as the JVM's transient: these folds
;; hand it a functional transient, whose ops answer new ones.
(defn reducible [g] (reify clojure.lang.IReduceInit (reduce [_ f init] (g f init))))
(def poke (reducible (fn [f t] (f (f (conj! t :a) :b) :c))))
(check "into: a reduce that conj!es into init" [:a :b :c] (into [] poke))
(check "into #{}: a reduce that conj!es into init" #{:a :b :c} (into #{} poke))
(check "vec: a reduce that conj!es into init" [:a :b :c] (vec poke))
(check "set: a reduce that conj!es into init" #{:a :b :c} (set poke))
(check "mapv: a reduce that conj!es into init" [:a "B" "C"] (mapv #(if (keyword? %) (.toUpperCase (name %)) %) poke))
(check "frequencies: a reduce that assoc!es a count into init" {:x 2.5}
       (frequencies (reducible (fn [f t] (f (assoc! t :x 1.5) :x)))))
(check "group-by: a reduce that assoc!es a bucket into init" {true [0 :k] false ["s"]}
       (group-by keyword? (reducible (fn [f t] (f (f (assoc! t true [0]) :k) "s")))))
(check "into: a reduce reads count and get through init" [:a 1 :a]
       (into [] (reducible (fn [f t] (let [t (conj! t :a)] (f (f t (count t)) (get t 0)))))))
(check "into with an xform whose step conj!es into acc" [:pre 1 :pre 2]
       (into [] (fn [rf] (fn ([a] (rf a)) ([a x] (rf (conj! a :pre) x)))) [1 2]))
(check "into with an xform whose step reads count" [0 1 2]
       (into [] (fn [rf] (fn ([a] (rf a)) ([a x] (rf a (count a))))) [5 5 5]))
(check "into {} with an xform whose step assoc!es" {:seen true 1 2}
       (into {} (fn [rf] (fn ([a] (rf a)) ([a x] (rf (assoc! a :seen true) x)))) [[1 2]]))
(check "the accumulator a source's reduce sees is a transient" [true]
       (into [] (reducible (fn [f t] (f t (instance? clojure.lang.ITransientCollection t))))))
(check "into (sorted-set) from a reduce gets the coll itself, as on the JVM" #{1 2}
       (into (sorted-set) (reducible (fn [f t] (f (f t 2) 1)))))

;; A map or set target flushes its gathered elements into a persistent coll
;; every batch (seq.ss fun-batch); a continuation captured before a flush
;; and resumed after one, or after the call returned, still sees its own state.
(def big 10000)
(defn big-mid-fold [build]
  (let [saved (atom nil) resumed (atom false)]
    (build (fn [x]
             (cond (= x 2) (capture (fn [k] (reset! saved k) x))
                   (and (= x 6000) (compare-and-set! resumed false true)) (@saved 20)
                   :else x)))))
(let [want1 (set (range big)) want2 (conj (disj (set (range big)) 2) 20)
      kv (fn [s] (into {} (map (fn [x] [x x])) s))]
  ;; mid-fold? is false where the user fn runs inside a lazy seq's realization:
  ;; escaping out of a chunk's realization and resuming an earlier continuation
  ;; ends the seq at that chunk (vec and doall too; bead jolt-pjrp), which is
  ;; the lazy seq's, not this fold's.
  (doseq [[label build first second mid-fold?]
          [["into #{} across a flush" #(into #{} (map % (range big))) want1 want2 false]
           ["into {} across a flush" #(into {} (map (fn [x] [x (% x)]) (range big)))
            (kv want1) (assoc (kv want1) 2 20) false]
           ["into #{} xform across a flush" #(into #{} (map %) (range big)) want1 want2 true]
           ["into {} xform across a flush" #(into {} (map (fn [x] [x (% x)])) (range big))
            (kv want1) (assoc (kv want1) 2 20) true]
           ["into #{} eduction across a flush" #(into #{} (eduction (map %) (range big))) want1 want2 true]]]
    (check (str label ", after return") [first second]
           (try (after-return build) (catch Throwable e [:threw (ex-message e)])))
    (when mid-fold?
      (check (str label ", mid-fold") second
             (try (big-mid-fold build) (catch Throwable e [:threw (ex-message e)]))))))

;; Elements gather into leaves of 32 as they go: a continuation captured in one
;; leaf and resumed from a later one sees the leaves it had.
(defn step-src [f n] ((fn src [i] (lazy-seq (when (< i n) (cons (f i) (src (inc i)))))) 0))
(let [mid-fold-at (fn [build]
                    (let [saved (atom nil) resumed (atom false)]
                      (build (fn [x] (cond (= x 40) (capture (fn [k] (reset! saved k) x))
                                           (and (= x 200) (compare-and-set! resumed false true)) (@saved :again)
                                           :else x)))))
      want (assoc (vec (range 300)) 40 :again)]
  (doseq [[label build want] [["into [] xform"    #(into [] (map %) (range 300)) want]
                              ["into [0] xform"   #(into [0] (map %) (range 300)) (into [0] want)]
                              ["vec eduction"     #(vec (eduction (map %) (range 300))) want]
                              ["into sorted-map eduction" #(into (sorted-map) (eduction (map (fn [x] [x (% x)])) (range 300)))
                               (into (sorted-map) (map-indexed vector want))]
                              ["group-by"         #(group-by % (range 300)) (group-by want (range 300))]
                              ["group-by unchunked" #(group-by % (step-src identity 300)) (group-by want (range 300))]]]
    (check (str label " across leaves") want (try (mid-fold-at build) (catch Throwable e [:threw (ex-message e)])))))

;; frequencies counts each batch onto the counts so far, a hash map past 8 keys:
;; a resumed fold counts again from the counts it captured, and the first
;; answer is left as it was.
(let [want (frequencies (map #(mod % 20) (range big)))]
  (check "frequencies across a flush, after return"
         [want (assoc want 2 (dec (want 2)) 0 (inc (want 0)))]
         (try (after-return #(frequencies (map (fn [x] (mod (% x) 20)) (range big))))
              (catch Throwable e [:threw (ex-message e)])))
  (check "frequencies eduction across a flush, mid-fold"
         (assoc want 2 (dec (want 2)) 0 (inc (want 0)))
         (try (big-mid-fold #(frequencies (eduction (map (fn [x] (mod (% x) 20))) (range big))))
              (catch Throwable e [:threw (ex-message e)]))))

;; A program's CollReduce for a class of the host's drives these folds too, and
;; is handed a transient. Last: the extension stays for the process.
(let [calls (atom 0)
      ext {:coll-reduce (fn ([c f] (reduce f (vec c))) ([c f init] (swap! calls inc) (reduce f (f init :first) (vec c))))}]
  (extend clojure.lang.LazySeq p/CollReduce ext)
  (extend clojure.lang.PersistentList p/CollReduce ext)
  (doseq [[label want f] [["into []" [:first 1 2] #(into [] %)]
                          ["into #{}" #{:first 1 2} #(into #{} %)]
                          ["mapv" [:first 1 2] #(mapv identity %)]
                          ["frequencies" {:first 1 1 1 2 1} frequencies]
                          ["group-by" {:first [:first] 1 [1] 2 [2]} #(group-by identity %)]
                          ["reduce" [:first 1 2] #(reduce conj [] %)]]
          [src-label src] [["a lazy seq" #(map identity [1 2])] ["a list" #(list 1 2)]]]
    (reset! calls 0)
    (check (str label " over " src-label " whose class has a CollReduce") [want 1] [(f (src)) @calls])))

(when (zero? @fails) (println "INTO-REENTRY OK"))
