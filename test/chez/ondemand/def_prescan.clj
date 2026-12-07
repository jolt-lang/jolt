(ns ondemand.def-prescan)

;; Finding 5 repro: def inside an uncalled defn must be interned unbound.
(defn setup [] (def config 42))
(println "setup-before" (bound? #'config))
(setup)
(println "setup-after" (bound? #'config) config)

;; def inside fn, fn*, multi-arity defn, variadic defn, let, when, nested def.
(def make-fn (fn [] (def from-fn 10)))
(def make-fn* (fn* [] (def from-fn* 20)))
(defn multi-def
  ([x] (def from-multi-1 x))
  ([x y] (let [z (+ x y)] (def from-multi-2 z)))
  ([x y & more] (when (seq more) (def from-multi-var (count more)))))
(defn nested-def []
  (def outer-v (do (def inner-v 9) 8)))

(println "fn-vars-before"
         (bound? #'from-fn)
         (bound? #'from-fn*)
         (bound? #'from-multi-1)
         (bound? #'from-multi-2)
         (bound? #'from-multi-var)
         (bound? #'outer-v)
         (bound? #'inner-v))

(make-fn)
(make-fn*)
(multi-def 3 4)
(nested-def)
(println "fn-vars-after"
         from-fn from-fn*
         (bound? #'from-multi-1) from-multi-2 (bound? #'from-multi-var)
         outer-v inner-v)

;; Untaken lazy if/when/when-not branches and unthrown catch at top level.
(if false (def branch-then-v 1) nil)
(if true nil (def branch-else-v 2))
(when false (def when-v 3))
(when-not true (def when-not-v 4))
(try :ok (catch Exception _ (def catch-v 5)))
(println "lazy-branches"
         (bound? #'branch-then-v)
         (bound? #'branch-else-v)
         (bound? #'when-v)
         (bound? #'when-not-v)
         (bound? #'catch-v))

;; Quote, syntax-quote, nested syntax-quote, and comment must NOT intern vars.
(defn quoted-forms []
  '(def quoted-not-interned 1)
  `(def sq-not-interned 2)
  ``(foo ~(def nested-sq-not-interned 3))
  (comment (def commented-not-interned 4))
  :done)
(println "non-interned"
         (nil? (resolve 'quoted-not-interned))
         (nil? (resolve 'sq-not-interned))
         (nil? (resolve 'nested-sq-not-interned))
         (nil? (resolve 'commented-not-interned)))

;; Unquote inside single syntax-quote IS code and MUST intern.
(defn sq-unquote []
  `(list ~(def sq-unquoted-v 77)))
(println "sq-unq-before" (bound? #'sq-unquoted-v))
(sq-unquote)
(println "sq-unq-after" (bound? #'sq-unquoted-v) sq-unquoted-v)

;; Pre-scan must not clobber an already-bound var's root value.
(def existing 99)
(defn reset-existing [] (def existing 100))
(println "existing-before" existing)
(reset-existing)
(println "existing-after" existing)
