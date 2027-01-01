(ns jolt.passes.types.params
  "What the params of a fn literal hold: the types a caller is known to pass, less
  what the body itself does to them. A recur, a call of the fn by its own name and a
  primitive hint each put another value there.

  Pure over IR and types; the inference walk (jolt.passes.types) seeds bodies with
  these."
  (:require [jolt.ir :refer [reduce-ir-children ann-ir]]
            [jolt.passes.types.lattice :refer [type-depth bottom?]]
            [jolt.passes.types.records :refer [record-type-from-entry]]))

(defn- node-binds
  "The local names NODE itself binds."
  [node]
  (case (get node :op)
    (:let :loop) (map first (get node :bindings))
    :let-values (get node :names)
    :fn (cons (get node :name)
              (mapcat (fn [a] (cons (get a :rest) (get a :params))) (get node :arities)))
    :try [(get node :catch-sym)]
    nil))

(defn bound-in
  "Every local name bound anywhere in NODE."
  [node]
  (letfn [(walk [acc n] (reduce-ir-children walk (into acc (node-binds n)) n))]
    (disj (walk #{} node) nil)))

(defn reached-arity
  "The index in ARITIES of the one that a call with N args reaches, or nil."
  [arities n]
  (loop [i 0 variadic nil]
    (if (= i (count arities))
      variadic
      (let [a (nth arities i) least (count (get a :params))]
        (cond (get a :rest) (recur (inc i) (if (<= least n) i variadic))
              (= n least) i
              :else (recur (inc i) variadic))))))

;; The param indexes of arity TO that ARGS, passed from a body of arity FROM, can
;; give another value: all but the param itself, bound by nothing else in that body.
(defn- rebinds [arities from to args]
  (let [a (nth arities to) bound (bound-in (get a :body))]
    (keep-indexed (fn [i p]
                    (when-not (and (= from to) (= {:op :local :name p} (select-keys (get args i) [:op :name]))
                                   (not (contains? bound p)))
                      i))
                  (get a :params))))

(defn rebound-params
  "Per arity of fn literal FNODE, the set of its param indexes a recur or a call
  of the fn by its own name can give another value than the caller's: what a type
  taken from the caller does not cover. A fn used by its name other than in a
  call can be called with anything."
  [fnode]
  (let [arities (get fnode :arities) own (get fnode :name)
        own? (fn [n] (and own (= :local (get n :op)) (= own (get n :name))))
        hand (fn [acc from to args] (if to (update acc to into (rebinds arities from to args)) acc))
        ;; LEVEL?: a recur here targets the fn, no loop or fn being between
        walk (fn walk [from level? acc n]
               (let [op (get n :op) args (get n :args)
                     inner? (and level? (not= op :loop) (not= op :fn))
                     below (fn [acc c] (walk from inner? acc c))]
                 (cond
                   (own? n) (mapv (fn [s a] (into s (range (count (get a :params))))) acc arities)
                   (and (= op :invoke) (own? (get n :fn)))
                   (reduce below (hand acc from (reached-arity arities (count args)) args) args)
                   (and level? (= op :recur)) (reduce below (hand acc from from args) args)
                   :else (reduce-ir-children below acc n))))]
    (reduce-kv (fn [acc i a] (walk i true acc (get a :body)))
               (mapv (fn [_] #{}) arities) arities)))

;; The seeds a param's own primitive hint agrees with: the param holds what the
;; hint casts the argument to.
(def ^:private hint-seed {:double :double :long :num})

(defn- duplicated-params [params]
  (loop [i 0 seen #{} dups #{}]
    (if (< i (count params))
      (let [p (nth params i)]
        (recur (inc i) (conj seen p) (if (contains? seen p) (conj dups p) dups)))
      dups)))

;; param -> type for an arity: the type seeded at its index, unless the body
;; REBOUND it or its hint says otherwise; else the record type a :phint proves
;; (defrecord/extend-type's `this`, which then reads its fields with no runtime tag
;; guard); else :any. A walk whose node is compiled leaves what a primitive hint says to
;; the numeric pass, and one that only reports (HINTED?) has it here.
(defn param-types [a seeds rebound shapes hinted?]
  (let [params (get a :params)
        dups (duplicated-params params)
        phints (into {} (get a :phints))
        nhints (into {} (remove (fn [[p _]] (contains? dups p))) (get a :nhints))]
    (reduce-kv (fn [m i p]
                 (let [rebound? (contains? rebound i)
                       s (when-not rebound? (get seeds i))
                       hinted (get hint-seed (get nhints p))
                       ck (get phints p) ent (get shapes ck)]
                   (assoc m p (cond (and s (or (nil? (get nhints p)) (= s hinted))) s
                                    ent (record-type-from-entry ent ck type-depth shapes)
                                    (and hinted? hinted (not rebound?)) hinted
                                    :else :any))))
               {} params)))

;; What a call of arity A answers, T being its body's type: a return hint casts it.
(defn arity-ret [a t]
  (if (bottom? t)
    t
    (case (get a :ret-nhint) nil t :double :double :long :num :any)))

;; A :double param of a body that answers a double becomes a ^double nhint, so the
;; numeric pass unboxes it (a reduce accumulator over 0.0).
(defn nhint-seeded-doubles [a seeds ptypes ret]
  (let [params (get a :params)
        dups (duplicated-params params)
        nh (when (= ret :double)
             (reduce-kv (fn [m i p]
                          (if (and (not (contains? dups p))
                                   (= :double (get seeds i))
                                   (= :double (get ptypes p)))
                            (assoc m p :double) m))
                        {} params))]
    (if (seq nh) (ann-ir a :nhints (into nh (get a :nhints))) a)))
