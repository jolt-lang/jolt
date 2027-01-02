(ns jolt.backend-scheme.fnsrc
  "Source-form registration for fn literals: the unique name each literal is
  bound under, the per-site maker a closure's captures are read back through,
  and the image-register-fn-form! rows — source text, or the quoted
  construction — a top-level form flushes ahead of itself, so a state image can
  rebuild a live closure as code."
  (:require [clojure.string :as str]
            [jolt.host
             :refer [form-sym? form-sym-name form-sym-ns form-sym-meta form-list? form-vec? form-map? form-set? form-char? form-literal? form-elements form-vec-items form-map-pairs form-set-items form-regex? form-regex-source form-inst? form-inst-source form-uuid? form-uuid-source form-bigdec? form-bigdec-source form-class-value? form-coll-meta
                     form-bigdec-value? form-bigdec-value-source form-inst-value? form-inst-value-source
                     form-uuid-value? form-uuid-value-source]]
            [jolt.backend-scheme.names :refer [chez-str-lit munge-chars munge-name]]
            [jolt.backend-scheme.session :refer [fresh-label target]]
            [jolt.backend-scheme.hoist :refer [*cache-cells*]]
            [jolt.backend-scheme.literals
             :refer [*quote-pool* *quote-shared* emit-quoted quoted-same?]]))

;; R1 (bead jolt-hqpn): unique letrec names + source-form registration for
;; anonymous fn literals in NON-SYSTEM namespaces, so a live closure reports its
;; source form through Chez's inspector and a state image can rebuild it as code.
;; Bound where emit-top-form / the :def cases establish per-top-level-form
;; context: *fnsrc-ns* (the namespace being emitted), *fnsrc-def* (the enclosing
;; top-level def name, nil for a top-level expression), *fnsrc-counter* (an
;; atom: anon literals seen so far in this top-level form), *fnsrc-regs* (an
;; atom: the collected [name form ns free-names] rows, flushed as
;; image-register-fn-form! siblings after the form), and *fnsrc-def-init?* (true
;; only while emitting a def's DIRECT fn init, which the define itself names and
;; must not wrap). All nil/false outside any top-level form: emit-fn then keeps
;; the old bare lambda, so off-context emission is byte-unchanged.
(def ^:dynamic *fnsrc-ns* nil)
(def ^:dynamic *fnsrc-def* nil)
(def ^:dynamic *fnsrc-counter* nil)
(def ^:dynamic *fnsrc-regs* nil)
(def ^:dynamic *fnsrc-def-init?* false)
;; A fn literal registers its source unless there is no per-form context to name
;; it by — that is the whole rule now.
;;
;; It used to exclude every namespace the language owns (clojure.core and any
;; clojure.* / jolt.* prefix), to keep the seed mint and the core overlay
;; byte-identical. The consequence was that a closure clojure.core made could not
;; be written to a state image at all: `partial`, `comp`, `memoize` and every
;; lazy seq from an overlay fn refused, and RFC 0009 documented that as a limit
;; of the format. It is not a limit of the format, it was a limit of the build —
;; and an image feature that cannot carry core's own closures is not carrying
;; program state, it is carrying the part of it the compiler found convenient.
;;
;; So core's literals register too. The seed prelude grows by their source forms;
;; that is the price, and it is paid once at mint rather than by every program.
;; Nothing registers on the gambit target: a registration only serves a Chez
;; state image (Gambit's image-register-fn-form! is a no-op), and the rows and
;; maker sites were ~9% of the gambit seed and of every web bundle.
(defn fnsrc-system-ns? [ns] (or (nil? ns) (= :gambit (target))))
;; The globally unique letrec name for the next anon literal:
;; jfn$<ns>/<def>$<counter> (counter per def, going on where a load evaluates
;; the def again); literals outside any
;; def use jfn$<ns>/$<counter>, with the counter per NAMESPACE for the life of
;; the process. Per top-level form, every deftype method body and every
;; defmethod in a namespace started at $0 and their registrations (keyed by
;; name) overwrote each other, so an image restore of one such closure came
;; back with the LAST form's source. Deterministic still: one mint or build
;; emits a namespace's forms in source order, so the same source emits the
;; same names.
;;
;; The parts are munge-chars, not munge-name: the jfn$ prefix already keeps
;; the whole name off every reserved word. The separator is `/` because no
;; escape can forge it: munge-chars never emits one and the reader never lets
;; one into a namespace or def name. With `$` as the separator, ns "a$" + def
;; "c" and ns "a" + def "$c" both spelled jfn$a$$$c$0, and the second
;; registration silently replaced the first.
;; The build seeds a namespace's counter through
;; jolt.backend-scheme/seed-fnsrc-ns-counter!.
(def fnsrc-ns-counters (atom {}))

(defn fnsrc-name []
  (str "jfn$" (munge-chars *fnsrc-ns*) "/"
       (if *fnsrc-def* (munge-chars *fnsrc-def*) "")
       "$"
       (if *fnsrc-def*
         (or (jolt.host/def-literal-next! (str *fnsrc-ns* "/" *fnsrc-def*))
             (let [n @*fnsrc-counter*] (swap! *fnsrc-counter* inc) n))
         (or (jolt.host/name-frame-next! 5)
             (let [k (str *fnsrc-ns*)
                   n (get @fnsrc-ns-counters k 0)]
               (swap! fnsrc-ns-counters assoc k (inc n))
               n)))))

;; A top-level form's collected anon-fn registrations as Scheme siblings:
;;   (image-register-fn-form! "jfn$ns/def$0" (image-fn-form-src "<source text>") "ns" <quoted free names>)
;; "" when the namespace is system or nothing was collected, so any fn-free def
;; emits byte-identically.
;;
;; The form travels as SOURCE TEXT, not as a quoted construction. A construction
;; is a let* of jolt-symbol/jolt-list/jolt-vector calls that runs at every
;; process start and sits in the compiled runtime as code; the text is a
;; bytevector constant the registry parses on the first lookup, which only the
;; image writer ever makes (fn-form-registry.ss image-fn-form-src). Rendered by
;; fnsrc-src and CHECKED, per row, to read back to the construction it replaces;
;; a form that does not (a live class value a macro spliced in has no reader
;; syntax) keeps the construction, emitted under the *quote-pool* as before --
;; interned so a chain of N nested literals costs O(N) text, bound by one let*
;; header around the row calls (see the pool comment at emit-quoted).
;;
;; A row that throws leaves whatever it interned before throwing in the pool, so
;; the let* can carry a binding nothing references. Dead, valid, and confined to a
;; path that is already best-effort.
;; The per-site makers, as top-level defines. Emitted AHEAD of the registrations
;; that name them and of the form itself, so a form whose own evaluation creates
;; one of these closures finds the maker already defined.
;; A site's MAKER: (lambda (free…) <the literal>), which the site then calls.
;;
;; Writing a closure to an image needs its captured values, and Chez hands those
;; back by POSITION. The NAMES that say which is which are inspector information,
;; which a release build does not generate — it costs +117% on the compiled
;; prelude, a debugging model of every procedure, to name the captures of a few
;; hundred. So `jolt run` refused every closure clojure.core makes (cycle,
;; repeat, partial, comp) while a default app build, which does generate it,
;; wrote them fine. The position order is not the source order and is not ours to
;; predict.
;;
;; A maker settles it: every instance of a site comes from one code object, so
;; the capture layout is a property of the CODE and identical across instances.
;; The image calls the maker once with distinct sentinels, sees which slot each
;; landed in, and reads every later instance through that permutation.
;;
;; The maker is built HERE, in the site's own scope, and not hoisted to the top of
;; the form. Hoisting looked cheaper — one maker per form rather than one per
;; closure — but the emitted body can reference bindings this scope has and that
;; one does not: a cache cell, and, as core.async's CPS transform showed, the
;; gensym a `letfn*` binds around a loop. Hoisted, those are unbound at runtime.
;; Only the FIRST maker is registered (the cell guards it), because all it is used
;; for is the layout, and every instance shares the code object that decides it.
(defn fnsrc-maker-site [nm frees inner]
  (let [c (fresh-label "_mkc$")
        v (fresh-label "_mk$")
        ps (map munge-name frees)
        args (apply str (map #(str " " %) ps))]
    (swap! *cache-cells* conj c)
    (str "(let ((" v " (lambda (" (str/join " " ps) ") " inner "))) "
         "(if (not " c ") (begin (set! " c " #t) "
         "(image-fn-form-maker! " (chez-str-lit nm) " " v "))) "
         "(" v args "))")))

;; The SOURCE TEXT of a registration's form: the syntax the raw reader
;; (jolt.host/fn-form-parse, positions off) reads back to the form emit-quoted
;; would have constructed. Mirrors emit-quoted branch for branch, so everything
;; it can render has a rendering here except a live class value, which has no
;; reader syntax. Sets and metadata maps sort by rendered text for the reason
;; emit-quoted sorts them (the seed must not depend on host hash order); a
;; reader-built map keeps its source order, which the reader records again.
(declare fnsrc-src)
(defn- fnsrc-src-items [items] (str/join " " (map fnsrc-src items)))
(defn- fnsrc-src-map-value [m]
  (str "{" (str/join " " (sort (map (fn [k] (str (fnsrc-src k) " " (fnsrc-src (get m k)))) (keys m)))) "}"))
(defn- fnsrc-src-sym [form]
  (let [m (form-sym-meta form) sns (form-sym-ns form) nm (form-sym-name form)
        s (if sns (str sns "/" nm) nm)]
    ;; the meta map renders like any map: a reader-built one in source order
    ;; (which is how emit-quoted carries it), a plain value sorted
    (if (and m (pos? (count m)))
      (str "^" (fnsrc-src m) " " s)
      s)))

;; The reader forms the reader builds from a source string, nil for any other.
(defn- fnsrc-src-sourced [form]
  (cond
    (form-regex? form) (str "#\"" (form-regex-source form) "\"")
    (form-inst? form) (str "#inst " (pr-str (form-inst-source form)))
    (form-class-value? form) (throw (ex-info "fnsrc-src: a class value has no reader syntax" {}))
    (form-uuid? form) (str "#uuid " (pr-str (form-uuid-source form)))
    (form-bigdec? form) (str (form-bigdec-source form) "M")
    ;; the values a macro's literal arguments are (hc-literal-form->value)
    (form-bigdec-value? form) (str (form-bigdec-value-source form) "M")
    (form-inst-value? form) (str "#inst " (pr-str (form-inst-value-source form)))
    (form-uuid-value? form) (str "#uuid " (pr-str (form-uuid-value-source form)))
    :else nil))

(defn- fnsrc-src-tagged [form]
  (let [tm (get form :tag-meta)
        tsym (get form :tag-sym)
        tstr (if (form-sym? tsym)
               (if-let [tns (form-sym-ns tsym)]
                 (str tns "/" (form-sym-name tsym))
                 (form-sym-name tsym))
               (jolt.host/form-tag-name form))]
    (if (and tm (pos? (count tm)))
      (str "# ^" (fnsrc-src tm) " " tstr " " (fnsrc-src (get form :form)))
      (str "#" tstr " " (fnsrc-src (get form :form))))))

;; Plain jolt values, after the reader forms: a tagged literal first, since it
;; is a map too.
(defn- fnsrc-src-value [form]
  (cond
    (and (map? form) (= :jolt/tagged (get form :jolt/type))) (fnsrc-src-tagged form)
    (map? form) (fnsrc-src-map-value form)
    (vector? form) (str "[" (fnsrc-src-items form) "]")
    (set? form) (str "#{" (str/join " " (sort (map fnsrc-src form))) "}")
    (seq? form) (str "(" (fnsrc-src-items form) ")")
    :else (throw (ex-info (str "fnsrc-src: no source rendering for " (pr-str form)) {}))))

;; The rendering of each list and vector a flush has already rendered, keyed by
;; the OBJECT (jolt.host/identity-hash plus identical?, as hoist-const-for keys
;; its pool). A nested literal's body is the same object inside every enclosing
;; literal's form, so without it a chain of N nested literals rendered the
;; innermost body N times.
(def ^:dynamic *src-memo* nil)
(defn- memo-src [form render]
  (let [memo *src-memo*]
    (if (nil? memo)
      (render)
      (let [k (jolt.host/identity-hash form)
            hit (some (fn [r] (when (identical? (nth r 0) form) r)) (get @memo k))]
        (if hit
          (nth hit 1)
          (let [t (render)]
            (swap! memo update k conj [form t])
            t))))))

(defn fnsrc-src [form]
  (cond
    (or (form-char? form) (form-literal? form)) (pr-str form)
    (form-sym? form) (fnsrc-src-sym form)
    (form-set? form) (str "#{" (str/join " " (sort (map fnsrc-src (form-set-items form)))) "}")
    (form-list? form) (memo-src form #(str "(" (fnsrc-src-items (form-elements form)) ")"))
    (form-vec? form) (memo-src form #(str "[" (fnsrc-src-items (form-vec-items form)) "]"))
    (form-map? form)
    (str "{" (str/join " " (map (fn [p] (str (fnsrc-src (nth p 0)) " " (fnsrc-src (nth p 1))))
                                (form-map-pairs form))) "}")
    :else (or (fnsrc-src-sourced form) (fnsrc-src-value form))))

;; A registration's form argument as text, (image-fn-form-src "..."), or nil when
;; the form has no rendering that reads back to the same construction -- checked
;; here against the very parse the registry runs, so a mismatch falls back to
;; the construction instead of registering a different form.
(defn- fnsrc-row-src [form]
  (try
    (let [s (fnsrc-src form)
          same? (binding [*quote-pool* nil *quote-shared* nil]
                  (quoted-same? (jolt.host/fn-form-parse s) form))]
      (when same? (str "(image-fn-form-src " (chez-str-lit s) ")")))
    (catch Exception _ nil)))

;; The reader position of each list form in FORM, for the runtime specializer
;; (#1861): the registered text reads back with none, and a recompile from it
;; needs them for the lines a backtrace reports, its own and those of the
;; methods it inlines. "line:column ..." over every list form in prefix order,
;; descending lists and vectors only, 0:0 for a list with no position; nil when
;; no list form has one. The registry re-attaches them by the same walk
;; (fn-form-registry.ss image-fn-form-with-pos).
(defn fnsrc-pos-table [form]
  (let [acc (atom []) any (atom false)]
    (letfn [(walk [x]
              (cond
                (form-list? x)
                (let [m (form-coll-meta x)
                      l (when (map? m) (get m :line))
                      c (when (map? m) (get m :column))]
                  (if (int? l)
                    (do (reset! any true) (swap! acc conj (str l ":" (if (int? c) c 0))))
                    (swap! acc conj "0:0"))
                  (run! walk (form-elements x)))
                (form-vec? x) (run! walk (form-vec-items x))
                :else nil))]
      (walk form))
    (when @any (str/join " " @acc))))

;; The file the first positioned list form in FORM names, or nil.
(defn fnsrc-pos-file [form]
  (letfn [(walk [x]
            (cond
              (form-list? x)
              (let [m (form-coll-meta x) f (when (map? m) (get m :file))]
                (if (string? f) f (some walk (form-elements x))))
              (form-vec? x) (some walk (form-vec-items x))
              :else nil))]
    (walk form)))

;; A row's class: the name of the class the literal compiles into, or [class method]
;; for a type's method, which is no class of its own.
(defn- fnsrc-class [cls]
  (if (vector? cls)
    (str "'(" (chez-str-lit (nth cls 0)) " . " (chez-str-lit (nth cls 1)) ")")
    (chez-str-lit cls)))

(defn- fnsrc-reg-call [nm f ns frees lives cls]
  (str "(image-register-fn-form! " (chez-str-lit nm) " " f " " (chez-str-lit ns) " "
       (emit-quoted frees)
       ;; the optional 5th argument, emitted only when the copy's captures differ
       ;; from the source names -- so every un-spliced registration stays
       ;; byte-identical; the 7th is the JVM class the literal compiles into (the
       ;; analyzer's :class), which (class f) reports
       (cond cls (str " " (if lives (emit-quoted lives) "#f") " #f " (fnsrc-class cls))
             lives (str " " (emit-quoted lives))
             :else "")
       ")"))

;; One registration row onto ACC ({:calls [...] :shared [...]}). A text row
;; touches no pool; a constructed one is emitted with every EARLIER constructed
;; row available to stop the walk at (see *quote-shared*). Runs inside the
;; caller's *quote-pool* binding.
(defn- fnsrc-add-row [acc row]
  (let [nm (nth row 0) form (nth row 1) ns (nth row 2) frees (nth row 3)
        lives (nth row 4)
        lives (when (and lives (not= lives frees)) lives)
        cls (nth row 5 nil)
        ;; [file table] for a literal the specializer may recompile (lambda.clj
        ;; register-fn-literal), else nil
        pos (nth row 6 nil)
        pos-call (when pos
                   (str "(image-register-fn-pos! " (chez-str-lit nm) " "
                        (if (nth pos 0) (chez-str-lit (nth pos 0)) "#f")
                        " (image-fn-form-src " (chez-str-lit (nth pos 1)) "))"))
        src (when form (fnsrc-row-src form))
        q (cond
            src [nil (binding [*quote-pool* nil] (fnsrc-reg-call nm src ns frees lives cls))]
            form (try
                   (binding [*quote-shared* (:shared acc)]
                     (let [f (emit-quoted form)] [f (fnsrc-reg-call nm f ns frees lives cls)]))
                   (catch Exception _ nil)))]
    (cond
      ;; no form to register, but the class still names the fn
      (and (nil? q) cls)
      (update acc :calls conj (str "(image-register-fn-class! " (chez-str-lit nm) " "
                                   (fnsrc-class cls) ")"))
      (nil? q) acc
      (nil? (nth q 0)) (update acc :calls into (remove nil? [(nth q 1) pos-call]))
      :else (-> acc
                (update :calls into (remove nil? [(nth q 1) pos-call]))
                (update :shared conj [form (nth q 0)])))))

;; The registration calls, wrapped in a let* binding the pooled constants.
(defn- fnsrc-wrap [calls binds]
  (cond
    ;; every row threw: nothing to register, and a let* with no body is not a
    ;; form at all
    (empty? calls) ""
    (empty? binds) (str " " (str/join " " calls))
    :else
    (str " (let* ("
         (str/join " " (map (fn [b] (str "(" (nth b 0) " " (nth b 1) ")")) binds))
         ") " (str/join " " calls) ")")))

(defn fnsrc-flush []
  (if (or (fnsrc-system-ns? *fnsrc-ns*) (empty? @*fnsrc-regs*))
    ""
    ;; best-effort: a macro can splice a LIVE value (a namespace, a var's
    ;; value) into a fn body, and emit-quoted has no rendering for those.
    ;; Such a literal just goes unregistered -- its closure refuses at dump
    ;; like any other unregistered fn -- rather than failing the whole
    ;; compilation of code that never dumps anything.
    (let [pool (atom {:by-expr {} :order []})
          ;; the rows in order, innermost first, so a nested literal is already
          ;; there by the time its parent is emitted. reduce and not map: each
          ;; row's emission depends on the ones before it.
          out (binding [*quote-pool* pool *src-memo* (atom {})]
                (reduce fnsrc-add-row {:calls [] :shared []} @*fnsrc-regs*))]
      (fnsrc-wrap (:calls out) (:order @pool)))))

