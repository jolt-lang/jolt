(ns jolt.passes.types.summary
  "What the definition of a fn says of a direct call of it, whoever makes it: how many
  arguments it takes and of which kinds, and what it returns in terms of their types. It
  is made once, with a type variable for each param, and instantiated at each call.

  A summary is {:arities [arity ..]}, an arity being
    :params :rest  the names of its params, as in the fn literal
    :sig           {:takes [domain ..]}, what it takes, as a library fn's signature has it
                   (jolt.passes.types.signatures)
    :forall :arrow :ret  its type: its variables, its params' types and its return type
  where all but the names may be missing, so a fn literal stands for a summary that says
  only how many arguments it takes.

  The inference walk (jolt.passes.types) calls in here; nothing here recurses into it
  except through the infer fn it is handed."
  (:require [jolt.ir :refer [assoc-ir]]
            [jolt.passes.loop-vars :refer [once-per-nest]]
            [jolt.passes.outcomes :refer [both domain->fact fact->domain]]
            [jolt.passes.types.check :refer [outside?]]
            [jolt.passes.types.constraint :as c]
            [jolt.passes.types.kinds :as k]
            [jolt.passes.types.lattice :refer [join erase-decl]]
            [jolt.passes.types.params :refer [reached-arity]]))

(defn reached
  "The arity of SUMMARY that a call of N arguments reaches, or nil."
  [summary n]
  (let [arities (get summary :arities) i (reached-arity arities n)]
    (when i (nth arities i))))

;; Both types are sound for the call, so the one under the other is kept; of two
;; that do not compare, the summary's, which saw the arguments.
(defn- precise-result [summary fallback]
  (let [joined (join summary fallback)]
    (if (= joined summary) fallback summary)))

(defn- refused?
  "Is an argument of the types ARG-TYPES one that ARITY does not take?"
  [arity arg-types]
  (let [takes (get (get arity :sig) :takes)]
    (boolean (some (fn [i] (let [domain (nth takes i nil)]
                             (and (get domain :kinds) (outside? (nth arg-types i) domain))))
                   (range (count arg-types))))))

(defn call-result
  "The type of a call that reaches ARITY with arguments of the types ARG-TYPES, no less
  precise than FALLBACK, what the call types as without it. One with an argument it does not
  take keeps FALLBACK: that is the finding, not a type for code past it."
  [arity arg-types env fallback]
  ;; a caller's ^String is its own contract, and no proof for the callee
  (let [arg-types (mapv erase-decl arg-types)]
    (if (or (nil? (get arity :ret)) (refused? arity arg-types))
      fallback
      (let [state (get env :cstate)
            {:keys [arrow ret]} (c/instantiate state {:forall (get arity :forall)
                                                      :type (select-keys arity [:arrow :ret])})]
        (run! (fn [i] (c/unify state (nth arrow i) (nth arg-types i))) (range (count arrow)))
        (precise-result (c/ground state ret) fallback)))))

(def ^:private number {:need "a number" :kinds k/numbers})
(defn hinted
  "What a param or a field hinted ^double or ^long takes, which makes one of what it is
  given. WHAT says which it is (jolt.passes.types.check reason)."
  [what]
  (assoc number :by [what nil number]))

;; What the body says of its params by answering (jolt.passes.outcomes) is what it takes
;; for them: a run handed anything else throws. Only a run that goes on for ever need not
;; get that far, and the facts of one already allow for it (outcomes chosen). They hold of
;; the first run through the body, so of the arguments, even for a param that a recur
;; rebinds.
(defn- duplicated-params [params]
  (loop [i 0 seen #{} dups #{}]
    (if (< i (count params))
      (let [p (nth params i)]
        (recur (inc i) (conj seen p) (if (contains? seen p) (conj dups p) dups)))
      dups)))
(defn- taken-by-arity
  "The domain of each param of arity A whose body says FACTS, or nil for one that it says
  nothing of."
  [a facts]
  (let [params (get a :params)
        dups (duplicated-params params)
        casts (reduce (fn [m [p hint]]
                        (if (contains? dups p)
                          m
                          (assoc m p (domain->fact {:op :hint :name (name hint)} nil number))))
                      {} (get a :nhints))
        facts (or (both casts (or facts {})) casts)]
    (vec (map-indexed (fn [i p]
                        ;; of two params of one name the body sees the last
                        (let [fact (when-not (some #{p} (subvec params (inc i))) (get facts p))]
                          (when fact (fact->domain fact))))
                      params))))

(defn build
  "[summary node'] of the fn literal NODE in the scope TENV. INFER-ARITY infers one of its
  arities, given its index and the types of its params by index, answering [ret-type arity'
  facts]; it gives a param that a recur or a self-call rebinds no type. A param with a hint
  the compiler goes by has a type of its own. KNOWN!, unless nil, is told the summary as far
  as it goes after each arity, the last one first: in (defn f ([x] (f x 1)) ([x y] ..)) the
  first calls the second."
  [infer-arity node tenv env known!]
  (let [arities (get node :arities) state (get env :cstate)
        summarize (fn [i a]
                    (let [params (get a :params)
                          typed (into #{} (map first) (concat (get a :nhints) (get a :phints)))
                          vars (once-per-nest env a #(mapv (fn [p] (when-not (typed p) (c/fresh-var state))) params))
                          [ret a' facts] (infer-arity i vars)
                          {:keys [forall type]} (c/generalize state tenv {:arrow (mapv (fn [v] (or v :any)) vars)
                                                                          :ret ret})]
                      [(assoc type :params params :rest (get a :rest) :forall forall
                                   :sig {:takes (taken-by-arity a facts)})
                       a']))]
    (loop [i (dec (count arities)) summary {:arities arities} out arities]
      (if (neg? i)
        [summary (assoc-ir node :arities out)]
        (let [a (nth arities i) [arity a'] (summarize i a) summary (assoc-in summary [:arities i] arity)]
          (when known! (known! summary))
          (recur (dec i) summary (if (identical? a a') out (assoc out i a'))))))))
