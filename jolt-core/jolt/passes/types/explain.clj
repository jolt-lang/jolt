(ns jolt.passes.types.explain
  "Immutable whole-program inference snapshots and on-demand human-readable reports."
  (:require [clojure.string :as str]
            [jolt.passes.types.lattice :refer [join]]))

(defn- wp-pos-str [pos]
  (if (and (map? pos) (some? (:line pos)))
    (str (or (:file pos) "<source>") ":" (:line pos) ":" (or (:column pos) 0))
    "<unknown position>"))

(defn- wp-type-str [t]
  (if (nil? t) "unknown" (str t)))

(defn- wp-fqn-ns [fqn]
  (let [i (.indexOf ^String fqn "/")]
    (if (>= i 0) (.substring ^String fqn 0 i) fqn)))

(defn- call-sites-for-node [m]
  (let [owner (or (:owner m) "<top-level>")]
    (mapv (fn [c]
            {:owner owner :callee (nth c 0) :types (nth c 1) :pos (get c 2 nil)})
          (or (:calls m) []))))

(defn- constructor-sites-for-node [m]
  (let [owner (or (:owner m) "<top-level>")]
    (mapv (fn [op]
            {:owner owner :ctor-key (nth op 0) :types (nth op 2) :pos (get op 3 nil)})
          (or (:join-ops m) []))))

(defn- collect-sites [memo]
  (reduce
    (fn [acc m]
      (if (nil? m)
        acc
        (-> acc
            (update :call-sites into (call-sites-for-node m))
            (update :constructor-sites into (constructor-sites-for-node m)))))
    {:call-sites [] :constructor-sites []} memo))

(defn- report-params [spec]
  (reduce-kv (fn [m k s] (assoc m k (:params s))) {} spec))

(defn- report-shapes [last constructor-sites]
  (let [used (into (set (keys (:demote-info last)))
                   (concat (:escaped last) (map :ctor-key constructor-sites)))
        relevant? (fn [k]
                    (or (contains? (:namespaces last) (wp-fqn-ns k))
                        (contains? used k)))]
    (reduce-kv (fn [m k v] (if (relevant? k) (assoc m k v) m))
               {} (:record-shapes last))))

(defn snapshot
  "Retain only the immutable parameter, site, type, and shape data a report reads."
  [last]
  (let [sites (collect-sites (:memo last))
        constructor-sites (:constructor-sites sites)]
    {:sound? (:sound? last)
     :param-converged? (:param-converged? last)
     :ft-stable? (:ft-stable? last)
     :ptypes (:ptypes last)
     :rets (:rets last)
     :field-types (:field-types last)
     :params (report-params (:spec last))
     :record-shapes (report-shapes last constructor-sites)
     :wp-seeds (:wp-seeds last)
     :wp-num-seeds (:wp-num-seeds last)
     :escaped (:escaped last)
     :demote-info (:demote-info last)
     :call-sites (:call-sites sites)
     :constructor-sites constructor-sites}))

(defn- index-call-sites [sites]
  (reduce
    (fn [index site]
      (reduce
        (fn [idx i]
          (let [slot [(:callee site) i]
                entry (-> site (dissoc :types :callee)
                          (assoc :index i :type (nth (:types site) i nil)))]
            (update idx slot (fnil conj []) entry)))
        index (range (count (:types site)))))
    {} sites))

(defn- index-constructor-sites [sites]
  (reduce
    (fn [index site]
      (reduce
        (fn [idx i]
          (let [slot [(:ctor-key site) i]
                entry (-> site (dissoc :types :ctor-key)
                          (assoc :type (nth (:types site) i nil)))]
            (update idx slot (fnil conj []) entry)))
        index (range (count (:types site)))))
    {} sites))

(defn- site-line [site]
  (str "- " (:owner site) " at " (wp-pos-str (:pos site))
       (if (some? (:index site)) (str " arg " (inc (:index site))) "")
       " passes " (wp-type-str (:type site)) "\n"))

(defn- site-types [sites]
  (let [types (distinct (map :type sites))]
    {:any? (boolean (some (fn [t] (or (nil? t) (= t :any))) types))
     :concrete (filter (fn [t] (and (some? t) (not= t :any))) types)}))

(defn- param-reasons [last k t sites]
  (let [{:keys [any? concrete]} (site-types sites)]
    (cond
      (not (:sound? last))
      [(str "whole-program fixpoint did not converge (params=" (:param-converged? last)
            ", fields=" (:ft-stable? last) "); no seeds are trusted")]
      (contains? (:escaped last) k)
      ["the fn escapes (used as a value, not only called); its callers are unknown"]
      (empty? sites)
      ["no call site provides a type for this parameter"]
      (> (count concrete) 1)
      (concat [(str "conflicting call-site types" (if any? " (and an untyped value):" ":"))]
              (map site-line sites))
      any?
      (concat ["an untyped value reaches the parameter:\n"]
              (map site-line (filter (fn [s] (let [t (:type s)] (or (nil? t) (= t :any)))) sites)))
      :else
      [(str "joined type " (wp-type-str t) " produced no seed\n")])))

(defn- field-reasons [last ctor-key sites]
  (let [{:keys [any? concrete]} (site-types sites)
        demoted (get (:demote-info last) ctor-key)]
    (cond
      (not (:sound? last))
      ["whole-program fixpoint did not converge; field types were dropped\n"]
      (contains? (:escaped last) ctor-key)
      ["record constructor escapes (used as a value); field types were dropped\n"]
      (some? demoted)
      [(str "field inference was demoted by " (:reason demoted)
            " at " (wp-pos-str (:pos demoted)) ". "
            "The record may be written through an untyped map.\n")]
      (empty? sites)
      ["no constructor sites in the program\n"]
      (> (count concrete) 1)
      (concat [(str "conflicting constructor-site arg types" (if any? " (and an untyped value):" ":\n"))]
              (map site-line sites))
      any?
      (concat ["an untyped value reaches the field from:\n"]
              (map site-line (filter (fn [s] (let [t (:type s)] (or (nil? t) (= t :any)))) sites)))
      :else
      (let [j (reduce (fn [a x] (join a x)) (first concrete) (rest concrete))]
        [(str "joined ctor-site type " (wp-type-str j)
              " is not kept in shallow field types (only :double, records and nilable concrete types are)\n")]))))

(defn- reason-lines [reasons]
  (map (fn [reason]
         (if (str/ends-with? reason "\n")
           (str "      " reason)
           (str "      " reason "\n")))
       reasons))

(defn- param-lines [last k sites]
  (let [params (get (:params last) k)
        ptypes (get (:ptypes last) k)]
    (mapcat
      (fn [i]
        (let [nm (nth params i)
              seeded-t (or (get (get (:wp-seeds last) k) nm)
                           (get (get (:wp-num-seeds last) k) nm))
              seeded? (some? seeded-t)
              slot-sites (get sites [k i] [])]
          (cons (str "    param " nm ": "
                     (if seeded? (str (wp-type-str seeded-t) " (seeded)") ":any (no seed)") "\n")
                (if seeded?
                  []
                  (reason-lines (param-reasons last k (get ptypes i) slot-sites))))))
      (range (count params)))))

(defn- fn-lines [last k sites]
  (cons (str "  def " k "\n") (param-lines last k sites)))

(defn- field-lines [last ctor-key i sites]
  (let [fields (get-in (:record-shapes last) [ctor-key :fields])
        fw (nth fields i)
        t (get-in (:field-types last) [ctor-key fw])
        slot-sites (get sites [ctor-key i] [])]
    (if (and (some? t) (not= t :any))
      [(str "  record " ctor-key "\n    field " fw ": " (wp-type-str t) " (inferred)\n")]
      (cons (str "  record " ctor-key "\n    field " fw ": :any / no field type\n")
            (reason-lines (field-reasons last ctor-key slot-sites))))))

(defn- record-lines [last ctor-key sites]
  (let [fields (get-in (:record-shapes last) [ctor-key :fields])]
    (mapcat (fn [i] (field-lines last ctor-key i sites)) (range (count fields)))))

(defn- report-head [last]
  (str "whole-program inference explain:\n"
       "  converged: " (:sound? last)
       " (params=" (:param-converged? last)
       ", fields=" (:ft-stable? last) ")\n"))

(defn converged? [unit]
  (boolean (:sound? @(:wp-last unit))))

(defn wp-explain
  "Render an immutable SNAPSHOT produced by snapshot; nil means inference has not run."
  [last]
  (when last
    (let [call-sites (index-call-sites (:call-sites last))
          constructor-sites (index-constructor-sites (:constructor-sites last))]
      (str/join ""
                (concat
                  [(report-head last)]
                  (mapcat (fn [k] (fn-lines last k call-sites)) (keys (:params last)))
                  (mapcat (fn [k] (record-lines last k constructor-sites))
                          (keys (:record-shapes last))))))))

(defn unit-report [unit]
  (wp-explain @(:wp-last unit)))
