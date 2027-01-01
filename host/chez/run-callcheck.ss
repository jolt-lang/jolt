;; run-callcheck.ss — what `jolt build` reports of the calls to a program's own fns,
;; constructors and protocol methods (jolt.passes.types.defs).
;;
;; Each row is a program: its definitions, then one call. What is reported of the call
;; is held against running it, so a call reported as one that always throws has to throw,
;; and one the row says answers has to answer.
;;
;;   chez --script host/chez/run-callcheck.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze          (var-deref "jolt.analyzer" "analyze"))
(define held-vars        (var-deref "jolt.passes.types.program" "held-vars"))
(define mark-held        (var-deref "jolt.passes.types.program" "mark-held"))
(define new-unit         (var-deref "jolt.passes.types" "new-unit"))
(define program-unit     (var-deref "jolt.passes.types.defs" "program-unit"))
(define check-in-program (var-deref "jolt.passes.types.defs" "check-in-program"))
(define protocol-methods (var-deref "jolt.host" "protocol-methods"))

(define (kw n) (keyword #f n))
(define (nodes-in ns forms)
  (map (lambda (f) (analyze (make-analyze-ctx ns) (jolt-ce-read f))) forms))
;; Each program runs in a namespace of its own, which its messages name as app.
(define ns-count 0)
(define ns "app")
(define (fresh-ns!)
  (set! ns-count (+ ns-count 1))
  (set! ns (string-append "app" (number->string ns-count)))
  (jolt-compile-eval (string-append "(ns " ns ")") "user"))
(define (as-app s)
  (let ((n (string-length ns)) (m (string-length s)))
    (let loop ((i 0) (out '()))
      (cond ((= i m) (list->string (reverse out)))
            ((and (<= (+ i n) m) (string=? (substring s i (+ i n)) ns))
             (loop (+ i n) (append '(#\p #\p #\a) out)))
            (else (loop (+ i 1) (cons (string-ref s i) out)))))))

;; The forms run the way a program that is being built was loaded: the check of a form
;; by itself reports nothing of them here.
(set! jolt-check-off? #t)
(define (run form) (jolt-compile-eval form ns))
(define (throws? form)
  (guard (e (#t #t)) (run form) #f))

;; What is reported of CALL in the program of DEFS and it: ((level . message) ...).
;; OPEN? as when the program runs code the build cannot see.
(define (findings defs call open?)
  (fresh-ns!)
  (for-each run defs)
  (let* ((nodes (nodes-in ns (append defs (list call))))
         (held (held-vars (apply jolt-vector nodes) (jolt-vector) open?))
         (nodes (map (lambda (n) (mark-held held n)) nodes))
         (unit (program-unit (chez-record-shapes-map) (protocol-methods #f) (apply jolt-vector nodes)))
         (diags (check-in-program unit (new-unit) (list-ref nodes (length defs)) (not open?))))
    (map (lambda (d) (cons (string->symbol (keyword-t-name (jolt-get d (kw "level"))))
                           (as-app (jolt-get d (kw "msg")))))
         (seq->list (jolt-seq diags)))))

;; The call always throws, and MSG is what is said of it.
(define (bad label defs call msg)
  (gate-check label (findings defs call #f) (list (cons 'error msg)))
  (gate-check (string-append label ", run") (throws? call) #t))
;; Nothing is reported, and the call answers.
(define (fine label defs call)
  (gate-check label (findings defs call #f) '())
  (gate-check (string-append label ", run") (throws? call) #f))
;; Nothing is reported of a call that throws: whether it does is for the program to say.
(define (quiet label defs call)
  (gate-check label (findings defs call #f) '()))
(define (says label defs call level msg)
  (gate-check label (findings defs call #f) (list (cons level msg))))

(define always ", so this call always throws")
(define (arity-msg n of takes)
  (string-append "wrong number of args (" (number->string n) ") passed to " of ", which takes " takes always))

;; --- how many arguments ------------------------------------------------------------
(define one '("(defn f [x] x)"))
(bad "too many" one "(f 1 2)" (arity-msg 2 "`app/f`" "1"))
(bad "too few" one "(f)" (arity-msg 0 "`app/f`" "1"))
(fine "as many as it takes" one "(f 1)")
(define two '("(defn f ([x] x) ([x y] [x y]))"))
(bad "no such arity" two "(f 1 2 3)" (arity-msg 3 "`app/f`" "1 or 2"))
(fine "either arity" two "[(f 1) (f 1 2)]")
(define more '("(defn f [x & more] x)"))
(bad "fewer than a variadic fn needs" more "(f)" (arity-msg 0 "`app/f`" "at least 1"))
(fine "any number more" more "[(f 1) (f 1 2 3)]")
(define gap '("(defn f ([] 0) ([x y & more] x))"))
(bad "between its arities" gap "(f 1)" (arity-msg 1 "`app/f`" "0 or at least 2"))
(fine "either side of the gap" gap "[(f) (f 1 2) (f 1 2 3)]")
(bad "a def of a fn literal" '("(def f (fn [x] x))") "(f)" (arity-msg 0 "`app/f`" "1"))
(says "a fn that calls itself wrong" '() "(defn f [x] (if x (f x 1) 0))" 'error (arity-msg 2 "`app/f`" "1"))
(bad "the call is in another fn" one "(do (defn g [] (f)) (g))" (arity-msg 0 "`app/f`" "1"))

;; --- constructors --------------------------------------------------------------------
(define rec '("(defrecord R [x y])"))
(bad "a record's factory" rec "(->R 1)" (arity-msg 1 "`app/->R`" "2"))
(bad "its constructor" rec "(R. 1)" (arity-msg 1 "`app.R.`" "2"))
(bad "its map factory" rec "(map->R {} 1)" (arity-msg 2 "`app/map->R`" "1"))
(fine "with all its fields" rec "[(->R 1 2) (R. 1 2) (map->R {})]")
(fine "with metadata and a map of others" rec "(R. 1 2 nil nil)")
(define typ '("(deftype T [x y])"))
(bad "a deftype's factory" typ "(->T 1)" (arity-msg 1 "`app/->T`" "2"))
(bad "its constructor" typ "(T. 1 2 3)" (arity-msg 3 "`app.T.`" "2"))
(fine "with all its fields" typ "[(->T 1 2) (T. 1 2)]")
(define dbl '("(defrecord D [^double x y])"))
(define (field-msg of) (string-append "`" of "` requires a number (the field `x` is ^double), but argument 1 (\"a\") is a string" always))
(bad "a primitive field" dbl "(->D \"a\" 1)" (field-msg "app/->D"))
(bad "a primitive field of the constructor" dbl "(D. \"a\" 1)" (field-msg "app.D."))
(fine "a number, and any value in the other" dbl "[(->D 1 \"a\") (D. 1.5 nil)]")
(quiet "a factory the program defines anew" '("(defrecord R [x])" "(defn ->R [a b] [a b])") "(->R 1 2)")

;; --- what arguments are ----------------------------------------------------------------
(define (arg-msg need why arg is) (string-append "`app/f` requires " need " (" why "), but " arg " is " is always))
(define incs '("(defn f [x] (inc x))"))
(bad "what its body takes" incs "(f \"a\")"
     (arg-msg "a number" "line 1 passes it to `inc`" "argument 1 (\"a\")" "a string"))
(fine "what it takes" incs "[(f 1) (f 1.5)]")
(bad "through another fn" '("(defn g [x] (inc x))" "(defn f [x] (g x))") "(f :k)"
     (arg-msg "a number" "line 1 passes it to `app/g`" "argument 1 (:k)" "a keyword"))
(bad "a call a macro makes of it" '("(defmacro small [x] `[(int ~x)])" "(defn f [y]\n  (small y))") "(f \"a\")"
     (arg-msg "a number or a character" "line 2 passes it to `int`" "argument 1 (\"a\")" "a string"))
(bad "a local of the caller" incs "(let [s (str 1)] (f s))"
     (arg-msg "a number" "line 1 passes it to `inc`" "argument 1 (`s`)" "a string"))
(define maybe '("(defn f [x] (if (nil? x) 0 (inc x)))"))
(bad "what is left by its tests" maybe "(f \"a\")"
     (arg-msg "nil or a number" "line 1 passes it to `inc`" "argument 1 (\"a\")" "a string"))
(fine "what a test lets by" maybe "[(f nil) (f 1)]")
(define cases '("(defn f [x] (cond (string? x) (subs x 1) (nil? x) 0 (keyword? x) (name x) :else (inc x)))"))
(bad "no arm takes it" cases "(f [])"
     (arg-msg "nil, a number, a string or a keyword" "line 1 passes it to `inc`" "argument 1" "a vector"))
(fine "each arm takes its own" cases "[(f \"ab\") (f nil) (f :k) (f 1)]")
(define by-kind '("(defn f [kind x] (case kind :num (inc x) :str (subs x 1)))"))
(fine "an argument that decides what another has to be" by-kind "[(f :num 1) (f :str \"ab\")]")
(bad "none of what it can be" by-kind "(f :num :k)"
     "`app/f` requires nil, a number or a string, but argument 2 (:k) is a keyword, so this call always throws")
(define arities '("(defn f ([x] (inc x)) ([x y] (str x y)))"))
(bad "the arity it reaches" arities "(f \"a\")"
     (arg-msg "a number" "line 1 passes it to `inc`" "argument 1 (\"a\")" "a string"))
(fine "another arity takes it" arities "(f \"a\" \"b\")")
(define defaults '("(defn f ([x] (f x 1)) ([x y] (+ x y)))"))
(bad "an arity that calls another" defaults "(f \"a\")"
     (arg-msg "a number" "line 1 passes it to `app/f`" "argument 1 (\"a\")" "a string"))
(fine "a number through it" defaults "(f 1)")
(define rests '("(defn f [x & more] (into [(inc x)] more))"))
(bad "a variadic fn's own param" rests "(f \"a\")"
     (arg-msg "a number" "line 1 passes it to `inc`" "argument 1 (\"a\")" "a string"))
(fine "one of those after it" rests "(f 1 2 3)")
(bad "a fn that calls itself" '("(defn f [n acc] (if (zero? n) acc (f (dec n) (* acc n))))") "(f \"5\" 1)"
     (arg-msg "a number" "line 1 passes it to `zero?`" "argument 1 (\"5\")" "a string"))
(fine "a fn that loops over its param" '("(defn f [xs n] (if (seq xs) (recur (rest xs) (inc n)) n))")
      "(f [1 2] 0)")
(bad "a call through the param" '("(defn f [g] (g 1))") "(f 5)"
     (arg-msg "a function" "line 1 calls it" "argument 1 (5)" "a number"))
(fine "a fn in its place" '("(defn f [g] (g 1))") "[(f inc) (f {1 2}) (f #{1})]")
(bad "a method called on nil" '("(defn f [^String s] (.length s))") "(f nil)"
     "`app/f` requires a value that is not nil (line 1 calls its `.length`), but argument 1 is nil, so this call always throws")
(fine "a fn that catches what it throws" '("(defn f [x] (try (inc x) (catch Exception _ 0)))") "(f \"a\")")
(fine "a fn that asks nothing" '("(defn f [x] (str x))") "[(f 1) (f nil) (f :k)]")
(fine "a lazy seq of it" '("(defn f [x] (map inc x))") "(f [1])")

;; --- a throw the program writes ----------------------------------------------------------
;; A fn that throws for what it is handed may be called to do just that.
(define check '("(defn f [ok? msg] (when-not ok? (throw (ex-info msg {}))) ok?)"))
(quiet "an assertion handed false" check "(f false \"m\")")
(quiet "a guard on a type" '("(defn f [x] (if (string? x) x (throw (ex-info \"no\" {}))))") "(f 5)")
(quiet "a precondition" '("(defn f [x] {:pre [(string? x)]} x)") "(f 5)")
(quiet "a fn that only throws" '("(defn f [x] (throw (ex-info x {})))") "(f \"m\")")
(quiet "what a guard stops before a call does"
       '("(defn f [x] (when-not (string? x) (throw (ex-info \"no\" {}))) (subs x 1))") "(f 5)")
(define guarded '("(defn f [shape r] (when-not (keyword? shape) (throw (ex-info \"shape\" {}))) (* r r))"))
(quiet "the guarded param" guarded "(f \"circle\" 3)")
(bad "a param past the guard" guarded "(f :circle \"3\")"
     (arg-msg "a number" "line 1 passes it to `*`" "argument 2 (\"3\")" "a string"))
(define refused '("(defn f [x] (if (string? x) (throw (ex-info \"no\" {})) (inc x)))"))
(quiet "what goes to the throw" refused "(f \"a\")")
(bad "what does not" refused "(f :k)"
     (arg-msg "a number" "line 1 passes it to `inc`" "argument 1 (:k)" "a keyword"))

;; --- hints ---------------------------------------------------------------------------------
(bad "a ^double param" '("(defn f [^double x] x)") "(f \"a\")"
     (arg-msg "a number" "it is hinted ^double" "argument 1 (\"a\")" "a string"))
(bad "a ^long param" '("(defn f [^long x] x)") "(f nil)"
     "`app/f` requires a number (it is hinted ^long), but argument 1 is nil, so this call always throws")
(fine "a number of either kind" '("(defn f [^double x ^long n] [x n])") "(f 1 2)")
(fine "a hint that asks nothing" '("(defn f [^String s] s)") "[(f 5) (f nil) (f \"a\")]")

;; --- what a call answers ----------------------------------------------------------------------
(define (inc-msg arg is) (string-append "`inc` requires a number, but " arg " is " is always))
(bad "a fn's answer" '("(defn f [] \"a\")") "(inc (f))" (inc-msg "argument 1" "a string"))
(bad "by what it is handed" '("(defn f [x] x)") "(inc (f \"a\"))" (inc-msg "argument 1" "a string"))
(fine "the same of a number" '("(defn f [x] x)") "(inc (f 1))")
(define answers '("(defn f ([] \"a\") ([x] 1))"))
(bad "the answer of one arity" answers "(inc (f))" (inc-msg "argument 1" "a string"))
(fine "and of the other" answers "(inc (f 1))")
(bad "a return hint" '("(defn f ^double [x] x)") "(subs (f 1) 1)"
     "`subs` requires a string, but argument 1 is a double, so this call always throws")
(bad "a record" rec "(inc (->R 1 2))" (inc-msg "argument 1" "a record of type app.R"))
(fine "a fn whose answer depends" '("(defn f [x] (if x 1 \"a\"))") "(inc (f true))")

;; --- what a var holds ---------------------------------------------------------------------------
(bad "a var's value" '("(def limit 10)") "(count limit)"
     "`count` requires a countable collection, but argument 1 (`app/limit`) is a number, so this call always throws")
(fine "a var's value that is right" '("(def limit 10)") "(inc limit)")
(bad "one value made of another" '("(def a \"x\")" "(def b (str a 1))") "(inc b)"
     (inc-msg "argument 1 (`app/b`)" "a string"))
(bad "a call of what is no fn" '("(def limit 10)") "(limit 1)"
     "cannot call a number `app/limit` as a function, so this call always throws")
(fine "a map called" '("(def m {:a 1})") "(m :a)")
(fine "an atom" '("(def state (atom {}))") "(swap! state assoc :a 1)")
(fine "a dynamic var" '("(def ^:dynamic *x* nil)") "(binding [*x* [1]] (*x* 0))")
(fine "a var defined later" '("(declare limit)" "(def limit 10)") "(inc limit)")

;; --- protocols -----------------------------------------------------------------------------------
(define shape '("(defprotocol Shape (area [s] [s k]) (nm [s]))"
                "(extend-protocol Shape String (area ([s] 1) ([s k] 2)) (nm [s] (str s)))"))
(define (no-impl of arg is)
  (string-append "`app/" of "` requires a value that implements `" of "` of `app/" (if (string=? of "m") "P" "Shape")
                 "`, but " arg " is " is always))
(bad "more than a method takes" shape "(area \"a\" 1 2)" (arity-msg 3 "`app/area`" "1 or 2"))
(bad "no object to dispatch on" shape "(area)" (arity-msg 0 "`app/area`" "1 or 2"))
(bad "a kind none is for" shape "(area 5)" (no-impl "area" "argument 1 (5)" "a number"))
(bad "nil" shape "(area nil)" (no-impl "area" "argument 1" "nil"))
(fine "the kind one is for" shape "[(area \"a\") (area \"a\" 1) (nm \"a\")]")
(fine "one for nil" (append shape '("(extend-protocol Shape nil (area [_] 0))")) "(area nil)")
(define anything (append shape '("(extend-type Object Shape (area [_] 0))")))
(fine "one for any object" anything "[(area 5) (area :k) (area [])]")
(bad "but not for nil" anything "(area nil)" (no-impl "area" "argument 1" "nil"))
(define recs (append shape '("(defrecord C [r] Shape (area [c] r))" "(defrecord D [r])")))
(fine "a record with one" recs "(area (->C 1))")
(bad "a record without" recs "(area (->D 1))" (no-impl "area" "argument 1" "a record of type app.D"))
(define maps (append shape '("(defrecord D [r])"
                             "(extend-protocol Shape clojure.lang.IPersistentMap (area [_] 0))")))
(fine "a record as the map it is" maps "[(area (->D 1)) (area {})]")
(bad "a vector is none" maps "(area [])" (no-impl "area" "argument 1" "a vector"))
(fine "a reified object" shape "(area (reify Shape (area [_] 1)))")
(fine "a class by its full name" '("(defprotocol P (m [x]))" "(extend-type java.lang.Long P (m [x] x))") "(m 5)")
(fine "a class nothing is known of"
      '("(defprotocol P (m [x]))" "(extend-type java.lang.Comparable P (m [x] 1))") "(m \"a\")")
(quiet "an extension by a map" '("(defprotocol P (m [x]))" "(extend String P {:m (fn [x] 1)})") "(m 5)")
(quiet "a computed class" '("(defprotocol P (m [x]))" "(extend-type String P (m [x] 1))"
                            "(extend (class 5) P {:m (fn [x] 2)})") "(m 5)")
(quiet "a protocol left for others to implement" '("(defprotocol P (m [x]))") "(m 5)")
(fine "an implementation in the metadata"
      (list "(defprotocol P :extend-via-metadata true (m [x]))" "(extend-type String P (m [x] 1))"
            (string-append "(def v (with-meta [1] {(symbol (str *ns*) \"m\") (fn [x] 2)}))"))
      "(m v)")
(bad "what can have none" '("(defprotocol P :extend-via-metadata true (m [x]))" "(extend-type String P (m [x] 1))")
     "(m 5)" (no-impl "m" "argument 1 (5)" "a number"))
(bad "what every implementation answers" shape "(inc (nm \"a\"))" (inc-msg "argument 1" "a string"))

;; --- a var that can hold another fn ------------------------------------------------------------------
(quiet "a var defined twice" '("(defn f [x] x)" "(defn f [x y] y)") "(f 1)")
(quiet "a ^:redef fn" '("(defn ^:redef f [x] x)") "(f 1 2)")
(quiet "a dynamic fn" '("(defn ^:dynamic f [x] x)") "(binding [f (fn [a b] a)] (f 1 2))")
(quiet "a fn with-redefs replaces" one "(with-redefs [f (fn [a b] a)] (f 1 2))")
(quiet "a fn alter-var-root replaces" '("(defn f [x] x)" "(alter-var-root #'f (fn [_] (fn [a b] a)))") "(f 1 2)")
(quiet "a fn defined on a condition" '("(when (string? \"a\") (defn f [x] x))") "(f 1 2)")
(quiet "a fn defined where another is left alone" '("(defonce f (fn [x] x))") "(f 1 2)")
(quiet "a value the program replaces" '("(def limit nil)" "(alter-var-root #'limit (fn [_] [1]))") "(count limit)")
(quiet "a multimethod" '("(defmulti f (fn [& xs] (count xs)))" "(defmethod f 2 [a b] a)") "(f 1 2)")

;; --- regression checks for soundness edge cases --------------------------------------------------------
(define div-guard '("(defn f [x] (when (string? x) (loop [] (recur))) (inc x))"))
(quiet "a guard that diverges protects its kinds" div-guard "(f \"hi\")")
(bad "a guard that diverges still rejects other kinds" div-guard "(f :k)"
     (arg-msg "a number" "line 1 passes it to `inc`" "argument 1 (:k)" "a keyword"))
(define aliased-ext '("(defprotocol P (pm [x]))" "(def ap P)" "(defrecord R [a] P (pm [_] a))"
                      "(extend String ap {:pm (fn [s] s)})"))
(fine "extend via a protocol alias does not reject extended types" aliased-ext "(pm \"ok\")")
(fine "into on a union with an empty source" '("(defn f [c] (inc (into (if c 42 [1]) [])))") "(f true)")
(fine "1-arg merge on a union" '("(defn f [c] (inc (merge (if c 42 {:a 1}))))") "(f true)")
(bad "wrong-arity core call does not disable later checks in the form" one "(do (first) (inc \"a\"))"
     (inc-msg "argument 1 (\"a\")" "a string"))
(define const-float-eq '("(def ^:const fl1 (float 1.0))" "(defn f [x] (if (= x fl1) (inc x) 0))"))
(fine "equality against a Float constant keeps doubles" const-float-eq "(f 1.0)")

;; --- how it is reported ---------------------------------------------------------------------------------
(says "under a catching try" one "(try (f 1 2) (catch Exception _ 0))" 'warn (arity-msg 2 "`app/f`" "1"))
(says "in a fn handed to a call" one "(map (fn [x] (f x 2)) [1])" 'warn (arity-msg 2 "`app/f`" "1"))
(define chosen '("(defn f [x] x)" "(defmacro once-or-twice [x] `(if (nil? ~x) (f ~x) (f ~x ~x)))"))
(says "a call a macro makes in an arm of its own" chosen "(fn [x] (once-or-twice x))" 'lint (arity-msg 2 "`app/f`" "1"))

;; A program that runs code the build cannot see can be given other definitions by it, so
;; what only its own say is a warning. What is wrong whatever they are stays an error.
(gate-check "an open program" (findings one "(f 1 2)" #t) (list (cons 'warn (arity-msg 2 "`app/f`" "1"))))
(gate-check "an error without any definition" (findings one "(inc \"a\")" #t)
            (list (cons 'error (inc-msg "argument 1 (\"a\")" "a string"))))
(gate-check "both in one form" (findings one "[(inc \"a\") (f 1 2)]" #t)
            (list (cons 'error (inc-msg "argument 1 (\"a\")" "a string"))
                  (cons 'warn (arity-msg 2 "`app/f`" "1"))))

;; In a build that the AOT cache supplies every namespace of, the first form checked is one
;; the program checks.
(set! jolt-check-off? #f)
(set! jolt-check-form-fn #f)
(set! jolt-check-raise-fn #f)
(gate-check "the first form checked"
            (guard (e (#t 'threw))
              (parameterize ((jolt-check-in-build #t)
                             (jolt-check-program (lambda (node) (jolt-vector (jolt-hash-map (kw "level") (kw "lint") (kw "msg") "")))))
                (jolt-check-build-node! jolt-nil))
              'checked)
            'checked)

(gate-summary "callcheck")
