(ns jolt-fuzz.shrink
  "Reducing a divergent form to a small one that still diverges the same way.

  A round proposes every one-step reduction of the current form: hoist a
  subform to the root, replace a subform with one of its children or with a
  plain literal, drop an argument from a call, drop an element from a
  collection literal, simplify a number or a string. All of them run as one
  batch on both runtimes; the smallest candidate still in the original bucket
  wins, and the next round starts from it. It stops when no candidate wins."
  (:require [jolt-fuzz.exec :as exec]
            [jolt-fuzz.compare :as cmp]
            [babashka.fs :as fs]
            [clojure.string :as str]))

(defn- children [x]
  (cond (map? x) (vec (mapcat identity x))
        (or (seq? x) (vector? x) (set? x)) (vec x)
        :else nil))

(defn- rebuild [x kids]
  (cond (map? x) (into (empty x) (map vec (partition 2 kids)))
        (vector? x) (vec kids)
        (set? x) (set kids)
        (seq? x) (apply list kids)))

(defn- paths
  "Every path (vector of child indices) to a node of form, root included."
  [form]
  (letfn [(walk [x p]
            (cons p (mapcat (fn [i c] (walk c (conj p i)))
                            (range) (or (children x) []))))]
    (walk form [])))

(defn- get-at [form p]
  (reduce (fn [x i] (nth (children x) i)) form p))

(defn- assoc-at [form p v]
  (if (empty? p)
    v
    (let [kids (children form) i (first p)]
      (rebuild form (assoc kids i (assoc-at (nth kids i) (rest p) v))))))

(defn- remove-at [form p]
  ;; drop the node at p from its parent
  (let [parent (get-at form (pop p)) i (peek p) kids (children parent)]
    (if (map? parent)
      (let [k (- i (mod i 2))]
        (assoc-at form (pop p) (rebuild parent (vec (concat (subvec kids 0 k) (subvec kids (+ k 2)))))))
      (assoc-at form (pop p) (rebuild parent (vec (concat (subvec kids 0 i) (subvec kids (inc i)))))))))

(def ^:private plain-literals [0 1 nil [] "" :a])

(defn- simpler-scalars [x]
  (cond
    (and (integer? x) (not (zero? x))) [0 1 (quot x 2)]
    (and (number? x) (not (integer? x))) [0 1 0.0 1.0 (Math/round (double x))]
    (and (string? x) (seq x)) ["" (subs x 0 (quot (count x) 2)) (subs x 1)]
    :else []))

(defn candidates [form]
  (let [ps (paths form)]
    (distinct
     (concat
      ;; hoist any subform to the root
      (for [p ps :when (seq p)] (get-at form p))
      (mapcat
       (fn [p]
         (let [x (get-at form p) kids (children x)]
           (concat
            (when (seq p)
              (concat (for [c (or kids [])] (assoc-at form p c))
                      (for [l plain-literals :when (not= l x)] (assoc-at form p l))
                      (for [s (simpler-scalars x)] (assoc-at form p s))))
            ;; drop an argument of a call (not the head) or an element of a literal
            (when (and kids (seq kids))
              (for [i (range (if (seq? x) 1 0) (count kids))
                    :when (not (and (map? x) (odd? i)))]
                (remove-at form (conj p i)))))))
       ps)))))

(defn- size [form] (count (pr-str form)))

(defn- eval-both [lines work]
  (fs/create-dirs work)
  (let [batch (str work "/batch.edn")]
    (spit batch (str (str/join "\n" lines) "\n"))
    (let [jvm (future (exec/run-batch :jvm batch (count lines) work))
          jolt (future (exec/run-batch :jolt batch (count lines) work))]
      [@jvm @jolt])))

(defn shrink
  "Shrink form-str, which diverges in bucket b. Answers {:form :jvm :jolt
  :bucket :rounds}."
  [form-str b work & {:keys [max-rounds max-candidates] :or {max-rounds 40 max-candidates 400}}]
  (loop [form (read-string form-str) best nil round 0]
    (let [cands (->> (candidates form)
                     (map (fn [c] [c (binding [*print-length* nil *print-level* nil] (pr-str c))]))
                     (filter (fn [[_ s]] (< (count s) (size form))))
                     (sort-by (comp count second))
                     (take max-candidates)
                     vec)]
      (if (or (empty? cands) (>= round max-rounds))
        (assoc (or best {:form form-str}) :rounds round)
        (let [[jvm jolt] (eval-both (mapv second cands) (str work "/r" round))
              hits (keep-indexed (fn [i [c s]]
                                   (let [r (cmp/classify s (jvm i) (jolt i))]
                                     (when (= b (:bucket r))
                                       {:form s :jvm (jvm i) :jolt (jolt i) :bucket b :rule (:rule r)})))
                                 cands)]
          (if-let [h (first hits)]
            (recur (read-string (:form h)) h (inc round))
            (assoc (or best {:form form-str}) :rounds round)))))))
