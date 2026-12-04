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
;; (:aot-eval?). jolt names unknown classes at run time, so FORM compiles where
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
(defn aot-eval-env [env form]
  (if (:top? env)
    (assoc env :aot-eval? (and (get env :aot-eval? true) (not (keeps-eval? form))))
    env))
;; A FORM that defines anything stays an eval: eval runs a (do …) one top-level
;; form at a time, so a defmacro there is a macro by the time the next form is
;; compiled, and compiled in place it is not -- analysis interns the name as a
;; plain var first and the use compiles as a call to it.
(defn- defines? [form]
  (cond (form-list? form)
        (let [es (form-elements form) h (first es)]
          (or (and (form-sym? h) (let [n (form-sym-name h)] (and (>= (count n) 3) (= "def" (subs n 0 3)))))
              (some defines? es)))
        (form-vec? form) (some defines? (form-vec-items form))
        (form-map? form) (some (fn [[k v]] (or (defines? k) (defines? v))) (form-map-pairs form))
        (form-set? form) (some defines? (form-set-items form))
        :else false))
;; FORM when ITEMS is (eval (quote FORM)) in an env where it compiles in place;
;; jolt.analyzer has already checked that the head is clojure.core/eval.
(defn load-time-eval-form [items env]
  (when (and (= 2 (count items)) (:aot-eval? env) (not (:deferred? env)))
    (let [arg (nth items 1)
          es (when (form-list? arg) (vec (form-elements arg)))]
      (when (and (= 2 (count es)) (form-sym? (first es))
                 (= "quote" (form-sym-name (first es))))
        (let [f (second es)]
          (when-not (defines? f) f))))))
