#!/usr/bin/env bb
;; Adapted from isaksky/light-cljs (MIT License; see LICENSE).
(ns generated-project.watch-stream
  "Seeded semantic mutation stream generator for Jolt incremental AOT cache
  and :reload correctness/latency verification. Produces watch-stream.edn with
  surgical edits and exact pre-computed oracle.bb expected checksums per step."
  (:require [clojure.string :as str]))

(defn- rint [^java.util.Random rng n] (.nextInt rng (int n)))
(defn- between [rng lo hi] (+ lo (rint rng (inc (- hi lo)))))
(defn- pick [rng xs] (nth xs (rint rng (count xs))))

(defn- find-lit-paths
  "Return vector of key-paths to {:op :lit :v N} nodes inside an AST map/vector."
  ([node] (find-lit-paths node []))
  ([node path]
   (cond
     (map? node)
     (if (and (= :lit (:op node)) (integer? (:v node)))
       [path]
       (into [] (mapcat (fn [[k v]] (find-lit-paths v (conj path k))) node)))
     (vector? node)
     (into [] (mapcat (fn [i v] (find-lit-paths v (conj path i))) (range) node))
     :else [])))

(defn- mutate-body-lit
  "Try mutating one :lit integer inside BODY; returns [new-body changed?]."
  [rng body]
  (let [paths (find-lit-paths body)]
    (if (seq paths)
      (let [p (pick rng paths)
            old-v (get-in body (conj p :v))
            delta (between rng 1 991)
            new-v (mod (+ old-v delta) 997)]
        [(assoc-in body (conj p :v) (if (= new-v old-v) (inc new-v) new-v)) true])
      [body false])))

(defn- wrap-body-delta
  "Wrap an integer AST body with (+ body delta) so its output is guaranteed to shift."
  [rng body]
  (let [delta (between rng 7 983)]
    {:op :add :xs [body {:op :lit :v delta}]}))

(defn- eval-inputs [oracle-expected model inputs]
  (into (sorted-map)
        (for [[inp iters] inputs]
          [(str inp "," iters) (oracle-expected model inp iters)])))

(defn- make-rc [rng nsname alias-of model profile]
  (cond-> {:rng rng :ns nsname :alias alias-of :W model}
    profile (assoc :profile profile)))

(defn- find-live-macro-nss
  "Return set of macro namespaces actually referenced in live model trees or arity-families."
  [model live-trees-fn]
  (let [from-trees (into #{}
                         (for [t (live-trees-fn model)
                               n (tree-seq coll? seq t)
                               :when (and (map? n) (:mac n))]
                           (first (:mac n))))
        from-fns (into #{}
                       (for [[_ f] (:fns model)
                             :let [m (or (:macro f) (:mac f))]
                             :when m]
                         (first m)))]
    (into from-trees from-fns)))

(defn- find-used-const-keys
  "Map of table-ref -> set of keys referenced by live :const-lookup nodes."
  [model live-trees-fn]
  (reduce (fn [acc n]
            (if (and (map? n) (= :const-lookup (:op n)))
              (update acc (:tbl n) (fnil into #{}) (:ks n))
              acc))
          {}
          (mapcat #(tree-seq coll? seq %) (live-trees-fn model))))

(defn build-watch-stream
  "Generate a seeded stream of semantic mutations with exact expected oracle
  answers at every step."
  [{:keys [model files infos sites profile watch-steps watch-seed watch-errors?]}
   {:keys [oracle-expected live-trees pretty fn-form defmethod-form protocol-form render-macro-src render-pipelines-src]}]
  (when (and watch-steps (pos? watch-steps))
    (let [rng (java.util.Random. (long watch-seed))
          inputs [[42 1] [0 1]]
          init-exp (eval-inputs oracle-expected model inputs)
          fan-in (reduce (fn [acc {:keys [deps]}]
                           (reduce (fn [m d] (update m d (fnil inc 0))) acc deps))
                         {} infos)
          ns->fanin (into {} (map-indexed (fn [i info] [(:ns info) (get fan-in i 0)]) infos))
          path->ns (into {} (map (fn [f] [(:path f) (:ns f)]) files))
          st (atom {:model model
                    :files (into {} (map (fn [f] [(:path f) (:source f)]) files))
                    :kernels (vec (:kernels sites))
                    :defmethods (vec (:defmethods sites))
                    :protocols (vec (:protocols sites))
                    :const-tables (vec (:const-tables sites))
                    :macros (vec (:macros sites))
                    :helper-seq 0
                    :history []})
          live-macro-nss (find-live-macro-nss model live-trees)
          used-const-ks (find-used-const-keys model live-trees)
          k-indices (vec (range (count (:kernels sites))))
          leaf-ks (filterv #(zero? (get ns->fanin (:ns (nth (:kernels sites) %)) 0)) k-indices)
          mid-ks (filterv #(<= 1 (get ns->fanin (:ns (nth (:kernels sites) %)) 0) 3) k-indices)
          hub-ks (vec (reverse (sort-by #(get ns->fanin (:ns (nth (:kernels sites) %)) 0) k-indices)))
          leaf-ks (if (seq leaf-ks) leaf-ks k-indices)
          mid-ks (if (seq mid-ks) mid-ks k-indices)
          hub-ks (vec (take (max 1 (min 6 (count hub-ks))) hub-ks))
          live-macro-idxs (filterv #(contains? live-macro-nss (:ns (nth (:macros sites) %)))
                                   (range (count (:macros sites))))
          live-const-idxs (filterv #(seq (get used-const-ks (:ref (nth (:const-tables sites) %))))
                                   (range (count (:const-tables sites))))

          mutate-kernel!
          (fn [kidx step-idx]
            (let [{:keys [model files kernels]} @st
                  k (nth kernels kidx)
                  {:keys [ns path ref fn-name param macro alias form-str]} k
                  old-body (get-in model [:fns ref :arities 0 :body])
                  prev-exp (eval-inputs oracle-expected model inputs)
                  [cand1 _] (mutate-body-lit rng old-body)
                  m1 (assoc-in model [:fns ref :arities 0 :body] cand1)
                  e1 (eval-inputs oracle-expected m1 inputs)
                  [new-body new-model new-exp]
                  (if (not= e1 prev-exp)
                    [cand1 m1 e1]
                    (let [cand2 (wrap-body-delta rng old-body)
                          m2 (assoc-in model [:fns ref :arities 0 :body] cand2)]
                      [cand2 m2 (eval-inputs oracle-expected m2 inputs)]))
                  rc (make-rc (java.util.Random. (+ watch-seed (* 7919 (inc step-idx)) kidx)) ns alias new-model profile)
                  new-form (pretty (fn-form rc fn-name [{:params [param] :body new-body}] :macro macro))
                  src (get files path)]
              (when (str/includes? src form-str)
                (let [new-src (str/replace-first src form-str new-form)]
                  (swap! st #(-> %
                                 (assoc :model new-model)
                                 (assoc-in [:files path] new-src)
                                 (assoc-in [:kernels kidx :form-str] new-form)))
                  {:edits [{:op :replace :path path :find form-str :replace new-form}]
                   :paths #{path}
                   :nss #{ns}
                   :desc (str "Mutate kernel " ns "/" fn-name)
                   :expected new-exp
                   :undo {:kind :kernel :idx kidx :path path :ns ns :old-form form-str :new-form new-form
                          :old-body old-body :ref ref}}))))

          mutate-new-helper!
          (fn [kidx step-idx]
            (let [{:keys [model files kernels helper-seq]} @st
                  k (nth kernels kidx)
                  {:keys [ns path ref fn-name param macro alias form-str]} k
                  h-name (str "watch-helper-" helper-seq "-" step-idx)
                  delta (between rng 13 977)
                  old-body (get-in model [:fns ref :arities 0 :body])
                  c-alias (get alias "workload.common")
                  helper-src (str "(defn " h-name " [__wx] (" c-alias "/norm (+ __wx " delta ")))\n\n")
                  h-ref [ns h-name]
                  h-model (-> model
                              (assoc-in [:fns h-ref] {:arities [{:params ["__wx"]
                                                                 :body {:op :add :xs [{:op :local :name "__wx"} {:op :lit :v delta}]}}]})
                              (assoc-in [:fns ref :arities 0 :body]
                                        {:op :add :xs [{:op :call :fn h-ref :args [{:op :local :name param}]} old-body]}))
                  rc2 (make-rc (java.util.Random. (+ watch-seed (* 104729 (inc step-idx)) kidx)) ns alias h-model profile)
                  new-k-form (pretty (fn-form rc2 fn-name
                                              [{:params [param]
                                                :body (get-in h-model [:fns ref :arities 0 :body])}]
                                              :macro macro))
                  combined (str helper-src new-k-form)
                  src (get files path)]
              (when (str/includes? src form-str)
                (let [new-src (str/replace-first src form-str combined)
                      new-exp (eval-inputs oracle-expected h-model inputs)]
                  (swap! st #(-> %
                                 (assoc :model h-model)
                                 (update :helper-seq inc)
                                 (assoc-in [:files path] new-src)
                                 (assoc-in [:kernels kidx :form-str] new-k-form)))
                  {:edits [{:op :replace :path path :find form-str :replace combined}]
                   :paths #{path}
                   :nss #{ns}
                   :desc (str "Add helper " ns "/" h-name " & wire into " fn-name)
                   :expected new-exp
                   :undo nil}))))

          mutate-macro-salt!
          (fn [midx]
            (let [{:keys [model files macros]} @st
                  m (nth macros midx)
                  {:keys [ns path info]} m
                  old-salt (:salt info)
                  new-salt (let [s (between rng 1 991)] (if (= s old-salt) (inc (mod s 990)) s))
                  new-info (assoc info :salt new-salt)
                  new-src (render-macro-src new-info)
                  new-model (reduce (fn [M [k _]]
                                      (if (= ns (first k))
                                        (assoc-in M [:macros k :salt] new-salt)
                                        M))
                                    model (:macros model))
                  new-model (reduce (fn [M [fref fdef]]
                                      (if (and (:arity-family fdef) (= ns (first (:mac fdef))))
                                        (assoc-in M [:fns fref :salt] (+ (:s0 fdef) new-salt))
                                        M))
                                    new-model (:fns new-model))
                  old-src (get files path)
                  new-exp (eval-inputs oracle-expected new-model inputs)]
              (swap! st #(-> %
                             (assoc :model new-model)
                             (assoc-in [:files path] new-src)
                             (assoc-in [:macros midx :info] new-info)))
              {:edits [{:op :write :path path :content new-src}]
               :paths #{path}
               :nss #{ns}
               :desc (str "Change macro salt in " ns " (" old-salt " -> " new-salt ")")
               :expected new-exp
               :undo {:kind :macro :idx midx :path path :old-src old-src :new-src new-src
                      :old-info info :ns ns :old-salt old-salt}}))

          mutate-defmethod!
          (fn [didx step-idx]
            (let [{:keys [model files defmethods]} @st
                  prev-exp (eval-inputs oracle-expected model inputs)
                  try-one (fn [idx]
                            (let [d (nth defmethods idx)
                                  {:keys [ns path mm tag alias form-str]} d
                                  {:keys [a b body]} (get-in model [:methods mm tag])
                                  new-body (wrap-body-delta rng body)
                                  new-model (assoc-in model [:methods mm tag :body] new-body)
                                  src (get files path)]
                              (when (str/includes? src form-str)
                                (let [new-exp (eval-inputs oracle-expected new-model inputs)]
                                  {:idx idx :d d :body body :new-body new-body :new-model new-model
                                   :new-exp new-exp :shifted? (not= new-exp prev-exp)}))))
                  cands (vec (distinct (cons didx (repeatedly (min 5 (count defmethods)) #(rint rng (count defmethods))))))
                  chosen (or (some #(let [r (try-one %)] (when (:shifted? r) r)) cands)
                             (some try-one cands))]
              (when chosen
                (let [{:keys [idx d body new-body new-model new-exp]} chosen
                      {:keys [ns path mm tag alias form-str]} d
                      {:keys [a b]} (get-in model [:methods mm tag])
                      rc (make-rc (java.util.Random. (+ watch-seed (* 31337 (inc step-idx)) idx)) ns alias new-model profile)
                      new-form (pretty (defmethod-form rc mm tag a b new-body))
                      new-src (str/replace-first (get files path) form-str new-form)]
                  (swap! st #(-> %
                                 (assoc :model new-model)
                                 (assoc-in [:files path] new-src)
                                 (assoc-in [:defmethods idx :form-str] new-form)))
                  {:edits [{:op :replace :path path :find form-str :replace new-form}]
                   :paths #{path}
                   :nss #{ns}
                   :desc (str "Mutate defmethod " (second mm) " " tag " in " ns)
                   :expected new-exp
                   :undo {:kind :defmethod :idx idx :path path :ns ns :old-form form-str :new-form new-form
                          :mm mm :tag tag :old-body body}}))))

          mutate-protocol!
          (fn [pidx step-idx]
            (let [{:keys [model files protocols]} @st
                  pr (nth protocols pidx)
                  {:keys [ns path proto style targets alias form-str]} pr
                  tg (pick rng targets)
                  old-ms (get-in model [:impls [proto tg] :methods])
                  m-name (pick rng (vec (keys old-ms)))
                  ar-key (pick rng (vec (keys (get old-ms m-name))))
                  old-m (get-in old-ms [m-name ar-key])
                  new-body (wrap-body-delta rng (:body old-m))
                  new-model (assoc-in model [:impls [proto tg] :methods m-name ar-key :body] new-body)
                  impls-map (into {} (for [t targets] [t (get-in new-model [:impls [proto t] :methods])]))
                  rc (make-rc (java.util.Random. (+ watch-seed (* 51407 (inc step-idx)) pidx)) ns alias new-model profile)
                  new-form (pretty (protocol-form rc proto style targets impls-map))
                  src (get files path)]
              (when (str/includes? src form-str)
                (let [new-src (str/replace-first src form-str new-form)
                      new-exp (eval-inputs oracle-expected new-model inputs)]
                  (swap! st #(-> %
                                 (assoc :model new-model)
                                 (assoc-in [:files path] new-src)
                                 (assoc-in [:protocols pidx :form-str] new-form)))
                  {:edits [{:op :replace :path path :find form-str :replace new-form}]
                   :paths #{path}
                   :nss #{ns}
                   :desc (str "Mutate protocol impl " (second proto) "/" m-name " for " tg " in " ns)
                   :expected new-exp
                   :undo {:kind :protocol :idx pidx :path path :ns ns :old-form form-str :new-form new-form
                          :proto proto :tg tg :m-name m-name :ar-key ar-key :old-body (:body old-m)}}))))

          mutate-const-table!
          (fn [cidx]
            (let [{:keys [model files const-tables]} @st
                  prev-exp (eval-inputs oracle-expected model inputs)
                  ct (nth const-tables cidx)
                  {:keys [ns path ref nested?]} ct
                  used-ks (vec (sort (get used-const-ks ref)))
                  src (get files path)
                  try-k (fn [k]
                          (let [old-v (get-in model [:const-tables ref k])
                                new-v (mod (+ old-v (between rng 17 9973)) 1000003)
                                new-v (if (= new-v old-v) (inc new-v) new-v)
                                pat (re-pattern (str "(:" (java.util.regex.Pattern/quote k) "\\s+"
                                                     (if nested? "\\{:v\\s+" "") ")" old-v "\\b"))
                                m (re-find pat src)]
                            (when m
                              (let [[find-str prefix] m
                                    repl-str (str prefix new-v)
                                    new-model (assoc-in model [:const-tables ref k] new-v)
                                    new-exp (eval-inputs oracle-expected new-model inputs)]
                                {:k k :old-v old-v :new-v new-v :find-str find-str :repl-str repl-str
                                 :new-model new-model :new-exp new-exp :shifted? (not= new-exp prev-exp)}))))
                  k-cands (take 8 (distinct (repeatedly (min 12 (count used-ks)) #(pick rng used-ks))))
                  chosen (or (some #(let [r (try-k %)] (when (:shifted? r) r)) k-cands)
                             (some try-k k-cands))]
              (when chosen
                (let [{:keys [k old-v new-v find-str repl-str new-model new-exp]} chosen
                      new-src (str/replace-first src find-str repl-str)]
                  (swap! st #(-> %
                                 (assoc :model new-model)
                                 (assoc-in [:files path] new-src)))
                  {:edits [{:op :replace :path path :find find-str :replace repl-str}]
                   :paths #{path}
                   :nss #{ns}
                   :desc (str "Mutate ^:const table " (second ref) " :" k " (" old-v " -> " new-v ")")
                   :expected new-exp
                   :undo {:kind :const-table :path path :ns ns :old-str find-str :new-str repl-str
                          :ref ref :k k :old-v old-v}}))))

          mutate-pipelines!
          (fn []
            (when-let [pcfg (:pipelines (:model @st))]
              (let [{:keys [model files]} @st
                    path "src/workload/pipelines.clj"
                    old-src (get files path)
                    prev-exp (eval-inputs oracle-expected model inputs)
                    try-mut (fn []
                              (let [which (pick rng [:seq-cfg :xf-cfg :agg-cfg :mut-cfg])
                                    field (case which :seq-cfg :k1 :xf-cfg :k2 :agg-cfg :a :mut-cfg :k2)
                                    old-v (get-in pcfg [which field])
                                    new-v (let [v (between rng 5 97)] (if (= v old-v) (inc v) v))
                                    new-pcfg (assoc-in pcfg [which field] new-v)
                                    new-model (assoc model :pipelines new-pcfg)
                                    new-exp (eval-inputs oracle-expected new-model inputs)]
                                {:which which :field field :old-v old-v :new-v new-v
                                 :new-pcfg new-pcfg :new-model new-model :new-exp new-exp
                                 :shifted? (not= new-exp prev-exp)}))
                    cands (repeatedly 6 try-mut)
                    {:keys [which field old-v new-v new-pcfg new-model new-exp]}
                    (or (some #(when (:shifted? %) %) cands) (first cands))
                    new-src (render-pipelines-src new-pcfg)]
                (swap! st #(-> %
                               (assoc :model new-model)
                               (assoc-in [:files path] new-src)))
                {:edits [{:op :write :path path :content new-src}]
                 :paths #{path}
                 :nss #{"workload.pipelines"}
                 :desc (str "Mutate large pipeline " (name which) "/" (name field) " (" old-v " -> " new-v ")")
                 :expected new-exp
                 :undo {:kind :pipelines :path path :old-src old-src :old-pcfg pcfg}})))

          apply-revert!
          (fn []
            (let [{:keys [history files model]} @st
                  cand (loop [i (dec (count history)) blocked #{}]
                         (when (>= i 0)
                           (let [{:keys [paths undo]} (nth history i)]
                             (if (and undo (not (some blocked paths)))
                               [i undo]
                               (recur (dec i) (into blocked paths))))))]
              (when-let [[hidx u] cand]
                (let [path (:path u)
                      src (get files path)]
                  (case (:kind u)
                    :kernel
                    (when (str/includes? src (:new-form u))
                      (let [new-src (str/replace-first src (:new-form u) (:old-form u))
                            new-model (assoc-in model [:fns (:ref u) :arities 0 :body] (:old-body u))
                            new-exp (eval-inputs oracle-expected new-model inputs)]
                        (swap! st #(-> %
                                       (assoc :model new-model)
                                       (assoc-in [:files path] new-src)
                                       (assoc-in [:kernels (:idx u) :form-str] (:old-form u))
                                       (assoc-in [:history hidx :undo] nil)))
                        {:edits [{:op :replace :path path :find (:new-form u) :replace (:old-form u)}]
                         :paths #{path} :nss #{(:ns u)}
                         :desc (str "Revert kernel in " path)
                         :expected new-exp}))
                    :macro
                    (let [ns (:ns u) old-salt (:old-salt u)
                          new-model (reduce (fn [M [k _]]
                                              (if (= ns (first k)) (assoc-in M [:macros k :salt] old-salt) M))
                                            model (:macros model))
                          new-model (reduce (fn [M [fref fdef]]
                                              (if (and (:arity-family fdef) (= ns (first (:mac fdef))))
                                                (assoc-in M [:fns fref :salt] (+ (:s0 fdef) old-salt))
                                                M))
                                            new-model (:fns new-model))
                          new-exp (eval-inputs oracle-expected new-model inputs)]
                      (swap! st #(-> %
                                     (assoc :model new-model)
                                     (assoc-in [:files path] (:old-src u))
                                     (assoc-in [:macros (:idx u) :info] (:old-info u))
                                     (assoc-in [:history hidx :undo] nil)))
                      {:edits [{:op :write :path path :content (:old-src u)}]
                       :paths #{path} :nss #{ns}
                       :desc (str "Revert macro salt in " ns)
                       :expected new-exp})
                    :defmethod
                    (when (str/includes? src (:new-form u))
                      (let [new-src (str/replace-first src (:new-form u) (:old-form u))
                            new-model (assoc-in model [:methods (:mm u) (:tag u) :body] (:old-body u))
                            new-exp (eval-inputs oracle-expected new-model inputs)]
                        (swap! st #(-> %
                                       (assoc :model new-model)
                                       (assoc-in [:files path] new-src)
                                       (assoc-in [:defmethods (:idx u) :form-str] (:old-form u))
                                       (assoc-in [:history hidx :undo] nil)))
                        {:edits [{:op :replace :path path :find (:new-form u) :replace (:old-form u)}]
                         :paths #{path} :nss #{(:ns u)}
                         :desc (str "Revert defmethod in " path)
                         :expected new-exp}))
                    :protocol
                    (when (str/includes? src (:new-form u))
                      (let [new-src (str/replace-first src (:new-form u) (:old-form u))
                            new-model (assoc-in model [:impls [(:proto u) (:tg u)] :methods (:m-name u) (:ar-key u) :body] (:old-body u))
                            new-exp (eval-inputs oracle-expected new-model inputs)]
                        (swap! st #(-> %
                                       (assoc :model new-model)
                                       (assoc-in [:files path] new-src)
                                       (assoc-in [:protocols (:idx u) :form-str] (:old-form u))
                                       (assoc-in [:history hidx :undo] nil)))
                        {:edits [{:op :replace :path path :find (:new-form u) :replace (:old-form u)}]
                         :paths #{path} :nss #{(:ns u)}
                         :desc (str "Revert protocol impl in " path)
                         :expected new-exp}))
                    :const-table
                    (when (str/includes? src (:new-str u))
                      (let [new-src (str/replace-first src (:new-str u) (:old-str u))
                            new-model (assoc-in model [:const-tables (:ref u) (:k u)] (:old-v u))
                            new-exp (eval-inputs oracle-expected new-model inputs)]
                        (swap! st #(-> %
                                       (assoc :model new-model)
                                       (assoc-in [:files path] new-src)
                                       (assoc-in [:history hidx :undo] nil)))
                        {:edits [{:op :replace :path path :find (:new-str u) :replace (:old-str u)}]
                         :paths #{path} :nss #{(:ns u)}
                         :desc (str "Revert ^:const table in " path)
                         :expected new-exp}))
                    :pipelines
                    (let [new-model (assoc model :pipelines (:old-pcfg u))
                          new-exp (eval-inputs oracle-expected new-model inputs)]
                      (swap! st #(-> %
                                     (assoc :model new-model)
                                     (assoc-in [:files path] (:old-src u))
                                     (assoc-in [:history hidx :undo] nil)))
                      {:edits [{:op :write :path path :content (:old-src u)}]
                       :paths #{path} :nss #{"workload.pipelines"}
                       :desc "Revert large pipeline in workload.pipelines"
                       :expected new-exp})
                    nil)))))

          tier-pool (cond-> [:leaf-value :mid-value :hub-value :new-helper :noop-comment :multi-file-burst :revert]
                      (seq live-macro-idxs) (conj :macro-salt :macro-salt)
                      (seq (:defmethods sites)) (conj :defmethod-value)
                      (seq (:protocols sites)) (conj :protocol-value)
                      (seq live-const-idxs) (conj :const-table-value)
                      (some? (:pipelines model)) (conj :pipeline-value))
          macro-slot (when (and profile watch-errors? (seq (:macros sites)) (>= watch-steps 2))
                       (min (- watch-steps 2) (+ 4 (max 5 (quot watch-steps 3)))))
          error-slots (cond
                        macro-slot (cond-> #{macro-slot} (>= macro-slot 2) (conj (min 4 (- macro-slot 2))))
                        (and watch-errors? (>= watch-steps 6))
                        (set (take 2 (range 4 (dec watch-steps) (max 5 (quot watch-steps 3)))))
                        :else #{})
          steps
          (loop [i 0 tier-idx 0 prev-exp init-exp pending-recovery nil acc []]
            (if (>= i watch-steps)
              acc
              (cond
                pending-recovery
                (let [{:keys [path broken-tail macro-idx]} pending-recovery
                      src (get-in @st [:files path])
                      clean-src (subs src 0 (- (count src) (count broken-tail)))
                      _ (swap! st assoc-in [:files path] clean-src)
                      mut (if macro-idx (mutate-macro-salt! macro-idx) (mutate-kernel! (pick rng leaf-ks) i))
                      edits (if macro-idx (:edits mut)
                              (into [{:op :replace :path path :find broken-tail :replace ""}] (:edits mut)))
                      new-exp (:expected mut)
                      step-rec {:step i :tier (if macro-idx :macro-error-recovery :error-recovery) :expect-error false
                                :checksum-changed? (not= new-exp prev-exp)
                                :desc (str "Fix syntax error in " path " + " (:desc mut))
                                :nss (vec (sort (into (set (:nss mut)) (keep path->ns [path]))))
                                :edits edits :expected new-exp}]
                  (swap! st update :history conj {:paths (conj (:paths mut) path) :undo nil})
                  (recur (inc i) tier-idx new-exp nil (conj acc step-rec)))

                (contains? error-slots i)
                (let [macro-idx (when (= i macro-slot) (or (first live-macro-idxs) 0))
                      path (if macro-idx (get-in @st [:macros macro-idx :path])
                             (get-in @st [:kernels (pick rng leaf-ks) :path]))
                      broken-tail (str "\n(defn watch-broken-step-" i " [x\n")
                      _ (swap! st update-in [:files path] str broken-tail)
                      step-rec {:step i :tier (if macro-idx :macro-syntax-error :syntax-error) :expect-error true
                                :checksum-changed? false
                                :desc (str "Inject syntax error in " path)
                                :nss (vec (keep path->ns [path]))
                                :edits [{:op :append :path path :append broken-tail}]
                                :expected prev-exp}]
                  (swap! st update :history conj {:paths #{path} :undo nil})
                  (recur (inc i) tier-idx prev-exp {:path path :broken-tail broken-tail :macro-idx macro-idx} (conj acc step-rec)))

                :else
                (let [tier (if (< tier-idx (count tier-pool))
                             (nth tier-pool tier-idx)
                             (pick rng tier-pool))
                      res (case tier
                            :leaf-value (mutate-kernel! (pick rng leaf-ks) i)
                            :mid-value (mutate-kernel! (pick rng mid-ks) i)
                            :hub-value (mutate-kernel! (pick rng hub-ks) i)
                            :new-helper (mutate-new-helper! (pick rng leaf-ks) i)
                            :macro-salt (when (seq live-macro-idxs)
                                          (mutate-macro-salt! (pick rng live-macro-idxs)))
                            :defmethod-value (when (seq (:defmethods @st))
                                               (mutate-defmethod! (rint rng (count (:defmethods @st))) i))
                            :protocol-value (when (seq (:protocols @st))
                                              (mutate-protocol! (rint rng (count (:protocols @st))) i))
                            :const-table-value (when (seq live-const-idxs)
                                                 (mutate-const-table! (pick rng live-const-idxs)))
                            :pipeline-value (mutate-pipelines!)
                            :revert (apply-revert!)
                            :multi-file-burst
                            (let [picked (loop [tries 0 used #{} chosen []]
                                           (if (or (>= (count chosen) 3) (>= tries 15))
                                             chosen
                                             (let [kidx (pick rng k-indices)
                                                   p (:path (nth (:kernels @st) kidx))]
                                               (if (contains? used p)
                                                 (recur (inc tries) used chosen)
                                                 (recur (inc tries) (conj used p) (conj chosen kidx))))))]
                              (when (>= (count picked) 2)
                                (let [ms (keep #(mutate-kernel! % (+ (* i 10) %)) picked)]
                                  (when (>= (count ms) 2)
                                    {:edits (vec (mapcat :edits ms))
                                     :paths (into #{} (mapcat :paths ms))
                                     :nss (into #{} (mapcat :nss ms))
                                     :desc (str "Burst edit " (count ms) " files simultaneously")
                                     :expected (:expected (last ms))
                                     :undo nil}))))
                            :noop-comment
                            (let [k (nth (:kernels @st) (pick rng leaf-ks))
                                  path (:path k)
                                  comment-line (str "\n;; watch-noop-step-" i "\n")]
                              (swap! st update-in [:files path] str comment-line)
                              {:edits [{:op :append :path path :append comment-line}]
                               :paths #{path}
                               :nss #{(:ns k)}
                               :desc (str "No-op comment edit in " path)
                               :expected prev-exp
                               :undo nil}))
                      [final-tier res] (if res [tier res] [:leaf-value (mutate-kernel! (pick rng leaf-ks) i)])
                      new-exp (:expected res)
                      step-rec {:step i :tier final-tier :expect-error false
                                :checksum-changed? (not= new-exp prev-exp)
                                :desc (:desc res)
                                :nss (vec (sort (:nss res)))
                                :edits (:edits res)
                                :expected new-exp}]
                  (swap! st update :history conj {:paths (:paths res) :undo (:undo res)})
                  (recur (inc i) (inc tier-idx) new-exp nil (conj acc step-rec))))))]
      {:format 1
       :hunt-code (or (:code profile) "calibrated")
       :preset (:preset profile)
       :watch-seed watch-seed
       :inputs inputs
       :initial-expected init-exp
       :steps steps})))
