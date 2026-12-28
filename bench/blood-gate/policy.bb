(ns blood-gate.policy
  "Paired sampling and decisions. No dependence on the clock or the runtimes."
  (:require [clojure.string :as str]))

;; Candidate time (or RSS) divided by the pinned Blood value.
(def budgets {:execution [1.05 1.10]
              :rss       [1.05 1.10]
              :load      [1.07 1.15]
              :reload    [1.07 1.15]
              :micro     [1.10 1.20]})
(def chez-limit 1.25)

(defn ensure! [ok message data]
  (when-not ok (throw (ex-info message data))))

(defn positive? [n]
  (and (number? n) (Double/isFinite (double n)) (pos? n)))

(defn exceptions [{:keys [baseline accept]}]
  (ensure! (and (vector? accept) (= (count accept) (count (set (map :row accept)))))
           "Expected one acceptance per exact row" {:accept accept})
  (doseq [{:keys [row max-ratio reason] :as entry} accept]
    (ensure! (and (= baseline (:baseline entry)) (string? row) (not (str/blank? row))
                  (not (re-find #"[*?]" row)) (positive? max-ratio) (> max-ratio 1)
                  (string? reason) (not (str/blank? reason)))
             "Invalid or stale Blood acceptance" entry))
  (into {} (map (juxt :row identity) accept)))

(defn median [xs]
  (let [v (vec (sort xs)) n (count v) h (quot n 2)]
    (if (odd? n) (v h) (/ (+ (v (dec h)) (v h)) 2.0))))

(defn orders
  "Reverse each pair and rotate the starting position between pairs."
  [roles offset rounds]
  (mapv (fn [i]
          (let [pos (mod (+ offset (quot i 2)) (count roles))
                order (concat (drop pos roles) (take pos roles))]
            (vec (if (even? i) order (reverse order)))))
        (range rounds)))

(defn validate-sample! [id role metrics result]
  (ensure! (= (set (keys metrics)) (set (keys result)))
           "Incomplete or unexpected measurement rows"
           {:group id :runtime role :expected (keys metrics) :actual (keys result)})
  (doseq [[k [_ n]] metrics :let [values (get result k)]]
    (ensure! (and (pos-int? n) (vector? values) (= n (count values)) (every? positive? values))
             "Missing, nonpositive or invalid samples"
             {:group id :runtime role :metric k :expected n :samples values})))

(defn- sample-rounds [{:keys [id measure]} metrics order]
  (reduce (fn [samples role]
            (let [result (measure role (keys metrics))]
              (validate-sample! id role metrics result)
              (reduce-kv (fn [m k vs] (update-in m [k role] (fnil conj []) vs))
                         samples result)))
          {} (mapcat identity order)))

(defn- summarize [samples limits]
  ;; Each process (or full edit plan) has equal weight, including tiers with
  ;; several edits. Keep every sample, without parsing formatted output.
  (let [medians (update-vals samples #(median (map median %)))
        ratios (into {} (for [ref (keys limits) :when (contains? medians ref)]
                          [ref (/ (double (:candidate medians)) (medians ref))]))]
    {:samples samples :medians medians :ratios ratios
     :over (filterv #(> (ratios %) (limits %)) (keys ratios))}))

(defn- row [accept group key kind samples]
  (let [id (str group "/" (name key))
        [warn fail] (budgets kind)
        exception (get accept id)
        limit (or (:max-ratio exception) fail)
        limits (cond-> {:baseline limit} (not= kind :rss) (assoc :chez chez-limit))]
    (ensure! (and fail (or (nil? exception) (> limit fail)))
             "Unknown budget or acceptance that does not widen the ceiling" {:row id :kind kind})
    (cond-> {:id id :kind kind :limits limits :warn warn
             :unit (case kind :rss :MiB :micro :ns :ms)
             :initial (summarize samples limits)}
      exception (assoc :acceptance exception))))

(defn- decide [{:keys [kind warn initial recheck] :as r}]
  (let [confirmed (filterv (set (:over recheck)) (:over initial))
        ratio (get-in initial [:ratios :baseline])]
    (assoc r :confirmed confirmed
           :status (cond
                     (seq confirmed) :fail
                     recheck :noise
                     (> ratio (second (budgets kind))) :accepted
                     (> ratio warn) :warn
                     :else :pass))))

(defn evaluate!
  "measure returns {metric [positive samples ...]} for one runtime. The caller
  supplies an independent inventory {metric [budget-kind samples-per-round]}.
  An exception aborts immediately. Only a repeat breach of the SAME ceiling
  on the SAME row is a performance failure."
  [{:keys [id metrics rounds] :as job} accept offset]
  (ensure! (and (seq metrics) (pos-int? rounds)) "Empty benchmark" {:group id})
  (let [order (orders [:baseline :candidate :chez] offset rounds)
        initial (sample-rounds job metrics order)
        rows (into {} (for [[k [kind]] metrics] [k (row accept id k kind (initial k))]))
        flagged (filterv #(seq (get-in rows [% :initial :over])) (keys metrics))
        refs (set (mapcat #(get-in rows [% :initial :over]) flagged))
        retry-order (when (seq flagged)
                      (orders (into [:candidate] (filter refs [:baseline :chez])) offset rounds))
        retry (when retry-order
                (println "  Rechecking" id (str/join ", " (map name flagged)))
                (flush)
                (sample-rounds job (select-keys metrics flagged) retry-order))]
    {:id id :order order :recheck-order retry-order
     :rows (mapv (fn [k]
                   (let [r (rows k)]
                     (decide (cond-> r
                               (get retry k) (assoc :recheck (summarize (retry k) (:limits r)))))))
                 (keys metrics))}))
