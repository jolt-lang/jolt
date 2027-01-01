(ns jolt.analyzer.objx
  "The JVM class each piece of code would compile into (jolt.analyzer), and the context
  that decides it."
  (:require [jolt.host :refer [compile-ns form-expand-1 form-position]]
            [jolt.analyzer.load-eval :as le]))

;; A reify names its class after the code it sits in, as Compiler does: the
;; enclosing fn's class (its trailing __N trimmed) or the namespace, then
;; $reify__N. That class is an ObjExpr's name, built from the namespace, the
;; enclosing fn classes and the def a fn initializes (FnExpr.parse): a fn a def
;; names is ns$name (name__N when it sits inside another fn), a named fn name__N,
;; any other fn__N; a top-level form that is not a def* is compiled as the fn
;; ns$evalN (Compiler.eval), and a try that is not in return position or a loop
;; in expression position is wrapped in a fn of its own.
;;
;; The env carries the enclosing class as a PATH (:objx, nil at namespace level):
;; its root -- the namespace name, or {:class name} for a type's own method --
;; then one segment per class, [kind name position], kind one of :fn :named :def
;; :def-id :eval. Nothing is spelled here: the reify macro spells the path when
;; it expands (munging, and minting each N from its form's position as it mints
;; its own), so a fn pays one conj. The env also carries the context of the form
;; being analyzed (:cx -- :return, :statement, :expression, or :eval for what
;; a top-level def's init is analyzed in, where a let, loop, letfn, try or throw
;; is wrapped too), whether it is a top-level form (:top?), the name a def
;; hands its init (:def-name), and whether the form is what a case answers
;; (:case-value?): the reference's compiler reads a case's branch for its value
;; wherever the case stands, so a local there is read even in a statement.
(def ^:dynamic *objx* nil)
(defn objx-in [ctx env seg]
  (conj (or (:objx env) [(compile-ns ctx)]) seg))
;; The enclosing class path a macro expanding here sees: a path, :top for a
;; top-level form (its class, ns$evalN, is decided once it has expanded), or nil
;; at namespace level. The reify macro reads it.
(defn current-objx-name [] *objx*)
;; One macro expansion as the analyzer runs it: the expander sees OBJX as the
;; enclosing class path (reify names its class by it). compile-eval's top-level
;; probe expands through this too, with :top, so the expansions it hands the
;; analyzer are the ones the analyzer would have made (host-contract.ss
;; hc-probe-expansions).
(defn expand-1-in [ctx form amp-env objx]
  (binding [*objx* objx]
    (form-expand-1 ctx form amp-env)))
(defn expand-1-top [ctx form] (expand-1-in ctx form {} :top))
;; A generated class's N, from where its form sits (file, line, column), so the
;; same source names the same class in every process and an AOT-cached form and
;; a fresh expansion never share one; a gensym for a form with no position.
;;
;; A form compiled on the runtime load path counts its lines from the line it
;; starts on (jolt.host/emit-line-base; jolt.backend-scheme.session
;; *unit-line-base*), so an edit above it does not rename its classes and its
;; text, which the per-form compile cache is keyed by, stays the same. Every
;; top-level form then starts at line 0, so its own class (:eval) also hashes
;; the form, which the position no longer tells apart from its neighbours'. So
;; does a class with no class around it (unit-pos): the literals of
;; (def a {:f (fn [x] x)}) and (def b {:f (fn [x] x)}) are at one position.
(defn- unit-line-base []
  (let [b (jolt.host/emit-line-base)] (when (int? b) b)))
(defn unit-pos [pos]
  (if (and (map? pos) (unit-line-base)) (assoc pos ::form-hash (jolt.host/emit-form-hash)) pos))
(defn objx-pos-id [pos]
  (if (and pos (:line pos))
    (let [b (unit-line-base)
          l (if (and b (int? (:line pos))) (- (:line pos) b) (:line pos))
          k (if (and b (contains? pos ::form-hash))
              [*file* l (:column pos) (::form-hash pos)]
              [*file* l (:column pos)])]
      (+ 1000000000 (mod (hash k) 1000000000)))
    (name (gensym ""))))
;; The class name a path spells: its root -- a namespace, munged, or a type's
;; class -- then each class's simple name, munged with . as _DOT_.
(defn objx-seg-name [seg]
  (let [k (nth seg 0) n (nth seg 1) id (objx-pos-id (nth seg 2))
        simple (case k
                 :fn (str "fn__" id)
                 :named (str n "__" id)
                 :def n
                 :def-id (str n "__" id)
                 :eval (str "eval" id))]
    (str "$" (apply str (map (fn [c] (if (= c \.) "_DOT_" c)) (munge simple))))))
(defn objx-path-name [path]
  (let [root (first path)]
    (apply str (if (map? root) (:class root) (munge (str root)))
           (map objx-seg-name (rest path)))))
(defn top-eval-env [ctx form env]
  (let [pos (form-position form)
        pos (unit-pos pos)]
    (-> (dissoc env :top?) (assoc :objx [(compile-ns ctx) [:eval nil pos]]))))
;; The env a list form's handler analyzes its parts in: parts are expressions
;; unless the handler says otherwise from :here, this form's own context.
(defn child-env [ctx form env sf-name]
  (let [top? (:top? env)
        here (or (:cx env) :expression)
        [env here] (cond
                     (not top?) [env here]
                     (= sf-name "do") [env :return]
                     (le/def-head? form) [(dissoc env :top?) :eval]
                     :else [(top-eval-env ctx form env) :return])
        env (if (= sf-name "fn*") env (dissoc env :def-name))]
    ;; a part is an expression, or analyzed in :eval under :eval (Compiler's
    ;; context == C.EVAL ? context : C.EXPRESSION). :up-here is the context of
    ;; the form this one is a part of, which a ^:jolt/same-objx fn takes.
    (assoc env :cx (if (= here :eval) :eval :expression) :here here :up-here (:here env))))
;; Does a let/loop/letfn/try/throw in context HERE compile as a fn of its own?
;; Every one does under :eval; a try anywhere but return position; a loop in
;; expression position.
(defn wraps? [here kind]
  (or (= here :eval)
      (and (= kind :try) (not= here :return))
      (and (= kind :loop) (= here :expression))))
;; The env of the fn a form in such a context is wrapped in.
(defn wrapper-env [ctx form env]
  (assoc env :objx (objx-in ctx env [:fn nil (form-position form)]) :here :return
             :cx :expression))
