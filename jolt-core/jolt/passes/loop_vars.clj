(ns jolt.passes.loop-vars
  "What the vars of a loop hold, and the accumulator of a reduce closure: the init
  on the first round, and on every later one whatever the round before it handed
  over. What is known of them is the least that covers both, found by walking the
  body, widening the vars with what it hands over, and walking it again until they
  hold still. The walk of the body is the caller's, over types (jolt.passes.types)
  or numeric kinds (jolt.passes.numeric); this decides how often it runs.

  Each walk is a full one, on logs of its own, and the last one's result is the
  answer: it widened nothing, so everything it typed and reported stands. A loop
  whose vars stay as they start is walked once.

  A loop inside another is reached by every walk of the outer one. Solving it from
  scratch each time costs (walks per level)^depth, so what is known of each loop is
  kept while the outermost one is being solved (the :nest of the env): its vars
  start from where they last settled, and only widen, and a loop none of whose
  locals changed is not walked again. Over a whole nest a body is then walked once,
  plus once for each time its own vars or those of a loop around it widened."
  (:require [jolt.ir :refer [reduce-ir-children]]))

;; How often a loop's vars may widen before the ones still moving are given up on
;; (the lattice's :top).
(def ^:private max-widenings 4)

(defn- widen
  "VARS, {:known [..] :widened n}, with what a round hands over, KS, joined in by
  position. A round that hands over fewer values than there are vars says nothing
  of the rest."
  [{:keys [join top]} vars ks]
  (let [old (:known vars)
        new (mapv (fn [i] (join (nth old i) (nth ks i top))) (range (count old)))]
    (if (= old new)
      vars
      {:known (if (< (:widened vars) max-widenings)
                new
                (mapv (fn [o n] (if (= o n) o top)) old new))
       :widened (inc (:widened vars))})))

;; The env keys in LOGS hold what a walk appends to as it goes. A walk whose result
;; is dropped must leave nothing in them, so each runs on its own, handed on once it
;; stands.
(defn- with-own-logs [logs env]
  (reduce (fn [e k] (if (get e k) (assoc e k (atom [])) e)) env logs))
(defn- hand-on! [logs env logged]
  (run! (fn [k] (when-let [log (get env k)] (swap! log into @(get logged k)))) logs))

(defn- locals-in
  "The names of the locals NODE mentions."
  [node]
  (letfn [(walk [acc n]
            (reduce-ir-children walk (if (= :local (get n :op)) (conj acc (get n :name)) acc) n))]
    (walk #{} node)))

;; Does the walk recorded in SEEN stand for one of NODE from START under SCOPE?
(defn- stands? [seen node start scope]
  (and seen (= (:known seen) (:known start))
       (let [[known-of & more] scope [known-of0 & more0] (:scope seen)]
         (and (= more more0)
              (every? (fn [nm] (= (known-of nm) (known-of0 nm))) (locals-in node))))))

;; What is known of the nodes of a nest: [node value] pairs, found by identity, as
;; every walk of the outermost loop meets the same nodes (a node is a map of its
;; whole subtree, and hashing one to look it up would cost a walk).
(defn- place-of [known node]
  (let [n (count known)]
    (loop [i 0]
      (cond (= i n) nil
            (identical? node (nth (nth known i) 0)) i
            :else (recur (inc i))))))
(defn- recall [nest node]
  (let [known @nest i (place-of known node)] (when i (nth (nth known i) 1))))
(defn- record! [nest node v]
  (swap! nest (fn [known] (assoc known (or (place-of known node) (count known)) [node v])))
  v)

(defn settle
  "[known answer node'] of NODE, a loop or a reduce closure: what its vars settle at
  from INITS, one value each, and what its body answers and becomes under them. WALK
  walks the body once: given what the vars hold and an env, it answers [answer node'
  handed], HANDED being the values each hand-over to a next round gives, a vector
  each. LATTICE is {:join (fn [a b]) :top value :logs [env-key ...]}. SCOPE is what
  else the walk reads: a fn of a local around NODE answering what is known of it, then
  anything more, as values."
  [lattice node inits scope env walk]
  (let [nest (or (get env :nest) (atom []))
        logs (:logs lattice)
        seen (recall nest node)
        start (if seen (widen lattice seen inits) {:known inits :widened 0})]
    (if (stands? seen node start scope)
      (do (hand-on! logs env (:logged seen))
          (:result seen))
      (loop [vars start]
        (let [logged (with-own-logs logs (assoc env :nest nest))
              [answer node' handed] (walk (:known vars) logged)
              widened (reduce (fn [vars ks] (widen lattice vars ks)) vars handed)]
          (if (= (:known widened) (:known vars))
            (do (hand-on! logs env logged)
                (:result (record! nest node (assoc vars :scope scope :logged logged
                                                        :result [(:known vars) answer node']))))
            (recur widened)))))))

(defn once-per-nest
  "What MAKE answers for the fn literal NODE, made once while the outermost loop of
  ENV is solved, so that two walks of NODE agree on it."
  [env node make]
  (if-let [nest (get env :nest)]
    (or (recall nest node) (record! nest node (make)))
    (make)))
