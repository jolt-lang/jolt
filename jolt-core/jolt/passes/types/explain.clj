(ns jolt.passes.types.explain
  "The report JOLT_WP_EXPLAIN prints: the type whole-program inference gave each
  fn param and record field, and why for each it left untyped. Pure over the
  solution jolt.passes.types.whole/wp-explain! hands it: the last field round and what
  it was derived from."
  (:require [clojure.string :as str]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer
             [join nilable? strip-nilable kinds-of from-kinds kinds-only?
              vec-type? velem set-type? selem struct-type? sfields]]
            [jolt.passes.types.fields :refer [every-record]]
            [jolt.passes.types.program :refer [var-key fn-defs]]
            [jolt.passes.types.records :refer [map-ctor-key record-t?]]))

;; --- rendering ----------------------------------------------------------------
(defn- show-type [t]
  (cond
    (nilable? t) (str (show-type (strip-nilable t)) " or nil")
    (record-t? t) (get t :type)
    (and (vec-type? t) (get t :kinds)) (str "(" (show-type (velem t)) ")")
    (vec-type? t) (str "[" (show-type (velem t)) "]")
    (set-type? t) (str "#{" (show-type (selem t)) "}")
    (struct-type? t) (str "{" (str/join ", " (sort (map (fn [[k v]] (str k " " (show-type v))) (sfields t)))) "}")
    (some? (get t :kinds))
    (let [parts (k/parts (kinds-of t))]
      (cond (next parts) (str/join " or " (map (comp show-type from-kinds) parts))
            (= k/bools (first parts)) ":boolean"
            :else (str/join " or " (k/members (first parts)))))
    :else (str t)))

(defn- show-pos [pos]
  (if (get pos :line)
    (str (or (get pos :file) "<source>") ":" (get pos :line) ":" (or (get pos :column) 0))
    "an unknown position"))

;; a site is {:owner :pos}, and :type the type it passes or :call what it calls
(defn- show-site [site] (str (:owner site) " at " (show-pos (:pos site))))

(defn- show-call [node]
  (case (get node :op)
    :var (var-key node)
    :host-static (str (get node :class) "/" (get node :member))
    :host-new (str "new " (get node :class))
    "a call"))

(defn- passes-lines [sites]
  (distinct (map (fn [s] (str "  " (show-site s) " passes " (show-type (:type s)))) sites)))

;; --- evidence -------------------------------------------------------------------
(defn- owner [node] (if (= :def (get node :op)) (var-key node) "<top level>"))

(defn- slot-sites
  "{[key i] -> [site ...]} of ENTRIES, [key types site]: what reaches position i of
  key. A nil type says nothing about its position."
  [entries]
  (reduce (fn [m [k types site]]
            (reduce (fn [m i]
                      (if-let [t (nth types i)]
                        (update m [k i] (fnil conj []) (assoc site :type t))
                        m))
                    m (range (count types))))
          {} entries))

(defn- evidence
  "The solution with its recorded calls and field writes indexed by the slot they
  reach."
  [{:keys [nodes memo] :as sol}]
  (let [per-node (fn [k f] (mapcat (fn [node m] (map (fn [x] (f (owner node) x)) (get m k))) nodes memo))]
    (assoc sol
           :param-sites (slot-sites (per-node :calls (fn [o [k types pos]] [k types {:owner o :pos pos}])))
           :field-sites (slot-sites (keep identity
                                          (per-node :writes
                                            (fn [o [kind k _ types site]]
                                              (when (= :join kind)
                                                [k types {:owner o :pos (:pos site)}])))))
           ;; x -> the first site that demotes x
           :demote-sites (reduce (fn [m [x site]] (if (contains? m x) m (assoc m x site)))
                                 {} (keep identity
                                          (per-node :writes
                                            (fn [o [kind x site]]
                                              (when (= :demote kind) [x (assoc site :owner o)]))))))))

;; --- reasons --------------------------------------------------------------------
(defn- mixed?
  "Is T a choice between kinds of value, nil aside, so that no code can be specialized
  to it?"
  [t]
  (or (= :any t)
      (and (kinds-only? t) (< 1 (count (k/parts (k/without (kinds-of t) k/nil-kind)))))))

(defn- join-reason
  "Why SITES, which all reach one slot, join to no type kept for it."
  [sites]
  (let [untyped? (fn [s] (= :any (:type s)))
        typed (remove untyped? sites)
        joined (reduce join nil (map :type typed))]
    (cond
      (mixed? joined) (cons "conflicting types reach it:" (passes-lines sites))
      (some untyped? sites) (cons "an untyped value reaches it:" (passes-lines (filter untyped? sites)))
      :else (cons (str "its joined type, " (show-type joined) ", is not one a field keeps:") (passes-lines sites)))))

(defn- param-reason [sol k i]
  (let [sites (get (:param-sites sol) [k i])]
    (cond
      (contains? (:escaped sol) k) ["the fn is used as a value, so not every caller is known"]
      (empty? sites) ["no call passes it"]
      :else (join-reason sites))))

(defn- demote-reason [site what]
  [(str (show-call (:call site)) " in " (show-site site) " " what)])

(defn- field-reason [sol ck fw i]
  (let [demotes (:demote-sites sol) sites (get (:field-sites sol) [ck i])]
    (cond
      (some (:escaped sol) [ck (map-ctor-key ck)])
      ["a constructor fn is used as a value, so not every construction is known"]
      (contains? demotes ck) (demote-reason (get demotes ck) "may write any field of the record")
      (contains? demotes fw) (demote-reason (get demotes fw) "writes the key to a value not known to be a record")
      (contains? demotes every-record)
      (demote-reason (get demotes every-record) "may write any field of any record")
      (contains? (:written sol) every-record)
      ["the program evaluates or rewrites data as it runs, or uses a fn such as assoc as a value, which may write any field of any record"]
      (contains? (:written sol) fw) [(str "the program uses " fw " as a value, which may be a key to write")]
      (empty? sites) ["nothing constructs the record"]
      :else (join-reason sites))))

;; --- the report -------------------------------------------------------------------
(defn- slot-lines [label t reason]
  (let [untyped? (or (nil? t) (= :any t))]
    (cons (str "    " label ": " (if untyped? "untyped" (show-type t)))
          (when (or untyped? (mixed? t)) (map (fn [l] (str "      " l)) (reason))))))

(defn- fn-lines [sol [node reason]]
  (let [k (var-key node) types (get (:ptypes sol) k)]
    (cons (str "  fn " k (when reason (str ": untyped, " reason)))
          (when-not reason
            (mapcat (fn [i p] (slot-lines (str "param " p) (nth types i) (fn [] (param-reason sol k i))))
                    (range) (:params (get (:spec sol) k)))))))

(defn- record-lines [sol ck]
  (let [{:keys [fields tags]} (get (:shapes sol) ck)]
    (cons (str "  record " ck)
          (mapcat (fn [i fw]
                    (let [tag (nth tags i nil)]
                      ;; a record hint is no proof: such a field has the type its writes have
                      (if (and tag (not (get (:shapes sol) tag)))
                        [(str "    field " fw ": declared " tag)]
                        (slot-lines (str "field " fw) (get-in sol [:ftypes ck fw])
                                    (fn [] (field-reason sol ck fw i))))))
                  (range) fields))))

(defn- program-records
  "The ctor-keys of the defrecords the program defines or writes, sorted. The
  registry also holds the runtime's own. A deftype's fields have no keyword read,
  so inference keeps no type for one."
  [sol]
  (let [nses (into #{} (keep (fn [n] (or (get n :ns) (get n :fnsrc-ns)))) (:nodes sol))
        used (into (set (map first (keys (:field-sites sol)))) (keys (:demote-sites sol)))]
    (sort (keep (fn [[ck e]]
                  (when (and (:record e)
                             (or (contains? used ck)
                                 (contains? nses (subs ck 0 (str/index-of ck "/->")))))
                    ck))
                (:shapes sol)))))

(defn report
  "The text of the report on SOLUTION."
  [{:keys [sound? param-converged? ft-stable?] :as solution}]
  (let [sol (evidence solution)]
    (str (str/join "\n"
           (if sound?
             (concat ["whole-program inference:"]
                     (mapcat (fn [d] (fn-lines sol d)) (fn-defs (:nodes sol)))
                     (mapcat (fn [ck] (record-lines sol ck)) (program-records sol)))
             ["whole-program inference: nothing is typed, it did not converge"
              (str "  params converged: " param-converged? ", fields converged: " ft-stable?)]))
         "\n")))
