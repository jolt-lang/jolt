;; cond_edits — cond-> map builders and threaded edit chains, the shapes
;; jolt.passes.edit-chains fuses (#1832). Each case runs a real-world call-site
;; shape over inputs hidden behind volatiles so nothing folds, and sinks the
;; answer's count. Reported per case in ns/op, then a mean over all of them.
;;
;; Portable Clojure (jolt + JVM Clojure).
;;   bench/run.sh cond_edits 2000000
(ns cond-edits)

(def sink (volatile! 0))
(defn- sink! [m] (vswap! sink + (count m)))

;; xtdb sql.clj: an empty-literal builder with two clauses.
(defn xtdb-opts [filter-expr sort-inputs]
  (cond-> {}
    filter-expr (assoc :filter filter-expr)
    (seq sort-inputs) (assoc :order-specs sort-inputs)))

;; metabase workspaces/core.clj: three clauses, two of them one key.
(defn metabase-target [components positions schema]
  (cond-> {}
    (:db components) (assoc :db (:db positions))
    (:schema components) (assoc :schema schema)
    (and (:db components) (not (:schema components))) (assoc :table schema)))

;; A non-empty literal and four clauses: a request-option builder.
(defn request-opts [timeout headers body query]
  (cond-> {:method :get :url "/"}
    timeout (assoc :timeout timeout)
    headers (assoc :headers headers)
    body (assoc :body body)
    query (assoc :query-params query)))

;; An existing map threaded through clauses: a state transition.
(defn transition [state op now done?]
  (cond-> state
    op (assoc :last-op op)
    now (assoc :updated-at now)
    done? (assoc :status :done)))

;; penpot segment.cljc:868, in a geometry loop: two clauses updating one
;; computed key, of a vector of subpaths (or a map).
(defn add-segment [result head approx segment skip? close?]
  (cond-> result
    (not skip?) (update head conj approx)
    close? (update head conj segment)))

;; A later clause's update: re-frame-style bookkeeping.
(defn record-event [state id epoch cascade?]
  (cond-> state
    id (assoc :last-id id)
    epoch (update :epochs conj epoch)
    cascade? (update :pending inc)))

;; A first-clause update and an assoc.
(defn bump [state op]
  (cond-> state
    op (update :op-count inc)
    op (assoc :last-op op)))

(def cases
  [["xtdb both" (fn [a b _ _] (xtdb-opts a b))]
   ["xtdb one" (fn [a _ _ _] (xtdb-opts a nil))]
   ["xtdb none" (fn [_ _ _ _] (xtdb-opts nil nil))]
   ["metabase" (fn [c p s _] (metabase-target c p s))]
   ["request 4/4" (fn [a b c d] (request-opts a b c d))]
   ["request 2/4" (fn [a _ c _] (request-opts a nil c nil))]
   ["transition 3/3" (fn [st a b _] (transition st a b true))]
   ["transition 1/3" (fn [st a _ _] (transition st a nil false))]
   ["bump" (fn [st a _ _] (bump st a))]
   ["penpot vec 2/2" (fn [r h a s] (add-segment r h a s false true))]
   ["penpot vec 1/2" (fn [r h a s] (add-segment r h a s false false))]
   ["penpot map 2/2" (fn [r h a s] (add-segment r h a s false true))]
   ["record 3/3" (fn [st a b _] (record-event st a b true))]
   ["record 1/3" (fn [st a _ _] (record-event st a nil false))]])

(def inputs
  {"xtdb both" [:expr [:sort]] "xtdb one" [:expr] "xtdb none" []
   "metabase" [{:db true :schema true} {:db 1} "s"]
   "request 4/4" [100 {"a" "b"} "body" {:q 1}] "request 2/4" [100 nil "body"]
   "transition 3/3" [{:id 1 :status :new :op-count 0} :op 12345]
   "transition 1/3" [{:id 1 :status :new :op-count 0} :op]
   "bump" [{:id 1 :status :new :op-count 0} :op]
   "penpot vec 2/2" [[[1 2] [3 4] [5 6] [7]] 2 :approx :seg]
   "penpot vec 1/2" [[[1 2] [3 4] [5 6] [7]] 2 :approx :seg]
   "penpot map 2/2" [{:a [1 2] :b [3 4] :c [5 6] :d [7]} :c :approx :seg]
   "record 3/3" [{:last-id 0 :epochs [] :pending 0} 7 3]
   "record 1/3" [{:last-id 0 :epochs [] :pending 0} 7]})

(defn- time-case [n [label f]]
  (let [[a b c d] (get inputs label)
        a (volatile! a) b (volatile! b) c (volatile! c) d (volatile! d)
        once (fn [] (sink! (f @a @b @c @d)))]
    (dotimes [_ (quot n 4)] (once))
    (let [t0 (System/nanoTime)]
      (dotimes [_ n] (once))
      (/ (- (System/nanoTime) t0) (double n)))))

(defn -main [& args]
  (let [n (if (seq args) (Integer/parseInt (first args)) 2000000)
        per (mapv (fn [c] [(first c) (time-case n c)]) cases)]
    (doseq [[label ns] per]
      (println (format "%-16s %7.1f ns/op" label ns)))
    (println "sink" @sink)
    ;; Total ms over every case, for bench/run.sh and aba.sh.
    (println "mean:" (/ (Math/round (* 10.0 (/ (reduce + (map second per)) 1e6 (/ 1.0 n)))) 10.0) "ms")))
