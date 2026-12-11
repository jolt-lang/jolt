(ns jolt.analyzer.load-eval
  "Which (eval 'FORM) calls jolt.analyzer compiles in place, as if FORM were
  written where the eval is."
  (:require [jolt.host :refer [form-sym? form-sym-name form-list? form-vec? form-map?
                               form-set? form-elements form-vec-items form-map-pairs
                               form-set-items]]))

;; A library that must not name a class at compile time hides the code that does
;; behind eval of a quoted form, run when its namespace loads -- ring-core's
;; cookies extend a protocol to Joda's classes that way, behind a Class/forName
;; guard. That eval runs FORM in the namespace being loaded, with that
;; namespace's aliases, which is where FORM sits in the source: so where nothing
;; can change *ns* in between, compiling FORM in place is the same program, and
;; a built binary needs no compiler for it. (A closed-world build refused every
;; ring app: the shake sees eval and keeps the compiler and the whole core.)
;;
;; Load time means outside every fn body (:deferred?, set by fn-objx-env; the
;; wrappers a let or try gets in :eval run inline and do not count), in a
;; top-level form that names nothing that rebinds or reads the namespace
;; (aot-eval?). jolt names unknown classes at run time, so FORM compiles where
;; the JVM's compiler would refuse it, and an analysis that fails anyway leaves
;; the eval as written. A top-level form with a try in it keeps its evals too:
;; eval reports what only its compile checks (a call that can never succeed,
;; :analyze/type-error) as a throw a try can catch, and in place there is none.
(def ^:private keeps-eval-names
  #{"*ns*" "in-ns" "ns" "binding" "push-thread-bindings" "with-bindings" "with-bindings*"
    "the-ns" "create-ns" "remove-ns" "require" "use" "alias" "refer" "import"
    "load" "load-file" "load-string" "load-reader" "try"})
(defn- keeps-eval? [form]
  (cond (form-sym? form) (contains? keeps-eval-names (form-sym-name form))
        (form-list? form) (some keeps-eval? (form-elements form))
        (form-vec? form) (some keeps-eval? (form-vec-items form))
        (form-map? form) (some (fn [[k v]] (or (keeps-eval? k) (keeps-eval? v))) (form-map-pairs form))
        (form-set? form) (some keeps-eval? (form-set-items form))
        :else false))
;; Whether an eval at load time may compile in place, per top-level form and
;; each of its expansions: [enclosing-answer form memo], the answer worked out
;; when an eval asks and kept in memo. Most top-level forms hold no eval and
;; never ask; one that does walks each level's form once, as before. (An atom,
;; not a delay: this runs in the seed's prelude too.)
(defn aot-eval-env [env form]
  (if (:top? env)
    (assoc env :aot-eval [(get env :aot-eval true) form (atom nil)])
    env))
(defn- answer [a]
  (if (vector? a)
    (let [memo (nth a 2) v @memo]
      (if (nil? v)
        (let [r (and (answer (nth a 0)) (not (keeps-eval? (nth a 1))))]
          (reset! memo r)
          r)
        v))
    a))
;; no top-level form seen (an env built elsewhere): not in place
(defn- aot-eval? [env] (answer (get env :aot-eval false)))
;; ENV as a Tier-0 site keeps it to analyze its source again (site-reenv),
;; hashed to share it between equal sites: the answer goes in, not the chain
;; (which holds the forms). In a fn body (:deferred?) no eval compiles in
;; place, so there is nothing to keep: BODY-DEFERRED? says the site is a fn
;; whose body is one (fn-objx-env). Not every fn literal's is: the wrapper a let
;; or try gets in :eval runs inline, and keeps the answer.
(defn site-env
  ([env] (site-env env false))
  ([env body-deferred?]
   (let [a (get env :aot-eval)]
     (cond (not (vector? a)) env
           (or body-deferred? (:deferred? env)) (dissoc env :aot-eval)
           :else (assoc env :aot-eval (boolean (answer a)))))))
;; A symbol naming a def* form: Compiler.eval's startsWith("def") test.
(defn- def-sym? [h]
  (and (form-sym? h) (let [n (form-sym-name h)] (and (>= (count n) 3) (= "def" (subs n 0 3))))))
;; A top-level form whose head names a def* is evaluated directly; anything else
;; is compiled as a fn (Compiler.eval's test, after expansion). jolt's defmulti
;; and defmethod expand to calls of its own -setup fns where the reference's are
;; a let and a .addMethod call, so those do not count.
(defn def-head? [form]
  (let [h (first (form-elements form))]
    (and (def-sym? h) (not (#{"defmethod-setup" "defmulti-setup"} (form-sym-name h))))))
;; A FORM that defines anything stays an eval: eval runs a (do …) one top-level
;; form at a time, so a defmacro there is a macro by the time the next form is
;; compiled, and compiled in place it is not -- analysis interns the name as a
;; plain var first and the use compiles as a call to it.
(defn- defines? [form]
  (cond (form-list? form) (let [es (form-elements form)] (or (def-sym? (first es)) (some defines? es)))
        (form-vec? form) (some defines? (form-vec-items form))
        (form-map? form) (some (fn [[k v]] (or (defines? k) (defines? v))) (form-map-pairs form))
        (form-set? form) (some defines? (form-set-items form))
        :else false))
(defn- quoted? [v]
  (and (form-list? v)
       (let [es (vec (form-elements v))]
         (and (= 2 (count es)) (form-sym? (first es)) (= "quote" (form-sym-name (first es)))))))
;; Strip ONE (quote x) layer if there is one, else return the form unchanged. Used
;; for :arglists, which arrives either already-data (derived by defn/defmacro) or
;; as the user's quoted literal.
(defn unquote-form [v]
  (if (quoted? v) (second (vec (form-elements v))) v))
;; ITEMS is (eval ARG) with a head jolt.analyzer has checked is clojure.core/eval.
;; When ARG is (quote FORM) in an env where it compiles in place, FORM analyzed
;; by ANALYZE in a fresh env (eval sees no locals: FORM's symbols are the
;; namespace's); nil when it does not qualify or its analysis fails.
(defn analyze-in-place [analyze items env fresh-env]
  (when (and (= 2 (count items)) (not (:deferred? env)) (quoted? (nth items 1)) (aot-eval? env))
    (let [f (unquote-form (nth items 1))]
      (when-not (defines? f)
        (try (analyze f (-> env (merge fresh-env)
                            (dissoc :recur :recur-arity :recur-prims :recur-blocked :recur-casts :recur-nkinds)))
             (catch :default _ nil))))))
