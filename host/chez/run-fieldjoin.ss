;; run-fieldjoin.ss — whole-program record FIELD-type inference gate.
;;
;; A hint-free (untyped) record field is :any today, so a protocol-method body that
;; reads it stays generic and its return joins :any — the caller's accumulator never
;; unboxes. This gate pins the new mechanism: wp-infer! joins the ctor-argument
;; types across every (->Ctor ...) site to derive each field's type, so the same
;; emission a ^double hint reaches today (protoret/fieldnum) is reached by portable
;; hint-free code.
;;
;;   (a) every ctor site passes a flonum (a statically :double arg) -> field :double
;;       -> impl body fl*, caller accumulator fl+ (the bead's required regression).
;;   (b) ctor sites pass a record or nil   -> nilable field; a guarded read narrows
;;       to the direct accessor, an unguarded read stays nil-safe.
;;   (c) a conflicting join (one site passes a string) -> reads stay generic.
;;   (d) an integer-fed (:num-joined) field must NOT unbox: dbl contagion is restricted
;;       to genuine :double fields, so flonum arithmetic over a :num field stays generic.
;;
;;   chez --script host/chez/run-fieldjoin.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze             (var-deref "jolt.analyzer" "analyze"))
(define set-record-shapes!  (var-deref "jolt.passes.types" "set-record-shapes!"))
(define set-protocol-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define wp-infer!           (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define run-passes          (var-deref "jolt.passes" "run-passes"))
(define emit                (var-deref "jolt.backend-scheme" "emit"))
(define U ((var-deref "jolt.passes.types" "new-unit")))
((var-deref "jolt.backend-scheme" "set-emit-unit!") U)
((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
(define (anode src) (analyze (make-analyze-ctx "user") (jolt-ce-read src)))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))

;; === (a) all-flonum ctor sites -> field :double -> impl fl*, caller fl+ ==========
(evals "(defprotocol Sh (area [s]))")
(evals "(defrecord Circle [r] Sh (area [s] (* 3.14159 (:r s))))")
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(set-optimize! #t)
;; ctor site: a flonum literal is statically :double, so :r proves :double outright
;; (NOT via dbl contagion from a :num arg — case (d) pins that restriction).
(define cdef (anode "(defrecord Circle [r] Sh (area [s] (* 3.14159 (:r s))))"))
(define mk   (anode "(def mk (fn [] (->Circle 1.0)))"))
(define sum  (anode "(def sum (fn [cs] (reduce (fn [acc c] (+ acc (area c))) 0.0 cs)))"))
(wp-infer! U (jolt-vector (anode "(defprotocol Sh (area [s]))") cdef mk sum))
;; the impl body reads :r; once :r proves :double the (* 3.14159 (:r s)) unboxes.
(define cdef-e (emit (run-passes cdef (make-analyze-ctx "user") U)))
(gate-check "(a) impl body unboxes :r to fl*" (gate-sub? cdef-e "fl*") #t)
;; the caller's (+ acc (area c)) goes fl+ via the concrete protocol-method return.
(define sum-e (emit (run-passes sum (make-analyze-ctx "user") U)))
(gate-check "(a) caller accumulator goes fl+" (gate-sub? sum-e "fl+") #t)

;; === (d) integer-fed (:num-joined) field must NOT unbox (Option B) ==============
;; dbl contagion is restricted to genuine :double fields. A field whose ctor sites
;; pass integers joins :num (an int literal is :num); under Option B that reads :any,
;; so flonum arithmetic over it stays generic (no fl*) — unlike the all-flonum (a).
;; iuse seeds iscale's `a` as IBox (a ctor return) so the :n read resolves.
(evals "(defrecord IBox [n])")
(set-record-shapes! U (chez-record-shapes-map))
(define iscale (anode "(def iscale (fn [a] (* 3.14159 (:n a))))"))
(define iuse   (anode "(def iuse (fn [] (iscale (->IBox 7))))"))   ; integer ctor arg -> :num
(wp-infer! U (jolt-vector iscale iuse))
(define iscale-e (emit (run-passes iscale (make-analyze-ctx "user") U)))
(gate-check "(d) integer-fed :num-joined field stays generic (no fl*)" (gate-sub? iscale-e "fl*") #f)

;; === (b) record-or-nil ctor sites -> nilable field =============================
;; Outer's :child is filled with an Inner or nil across ctor sites -> nilable-Inner.
;; The consumer takes a seeded record param (mirrors how binary-trees' check-tree
;; reads its Node param), so the field read resolves under run-passes. Inner has two
;; fields so its :val slot (jrec2-f1) is distinct from Outer's :child slot (jrec1-f0)
;; — the signal is the INNER (:val) read.
(evals "(defrecord Inner [a val])")
(evals "(defrecord Outer [child])")
(set-record-shapes! U (chez-record-shapes-map))
(define odef (anode "(defrecord Outer [child])"))
(define idef (anode "(defrecord Inner [a val])"))
(define mko  (anode "(def mko (fn [b] (if b (->Outer (->Inner 1 2)) (->Outer nil))))"))
;; guarded: (some? c) narrows the nilable local -> (:val c) direct-accesses (jrec2-f1)
(define og   (anode "(def og (fn [o] (let [c (:child o)] (if (some? c) (:val c) 0))))"))
;; unguarded: c is a nilable local -> (:val c) takes the nil-safe path (jrec-field-at)
(define ou   (anode "(def ou (fn [o] (let [c (:child o)] (:val c))))"))
;; caller seeds og/ou's `o` (mko returns Outer)
(define caller (anode "(def caller (fn [b] (+ (og (mko b)) (ou (mko b)))))"))
(wp-infer! U (jolt-vector odef idef mko og ou caller))
(define og-e (emit (run-passes og (make-analyze-ctx "user") U)))
(gate-check "(b) guarded nilable-field read direct-accesses (jrec2-f1)" (gate-sub? og-e "jrec2-f1") #t)
(define ou-e (emit (run-passes ou (make-analyze-ctx "user") U)))
(gate-check "(b) unguarded nilable-field read stays nil-safe (no direct accessor)" (gate-sub? ou-e "jrec2-f1") #f)
(gate-check "(b) unguarded nilable-field read uses nil-safe jrec-field-at" (gate-sub? ou-e "jrec-field-at") #t)

;; === (e) a NILABLE record PARAM still bare-indexes its field reads =============
;; The binary-trees shape: check-tree's `node` is fed both a proven Node (from a
;; ctor-returning fn) and a nilable Node (its own recursion on a child field), so
;; the join is nilable-Node. The seed must keep it — a nilable record param is a
;; layout-proven receiver, so its reads take jrec-field-at (nil-safe, but no
;; keyword hash + no generic dispatch) instead of jolt-get.
(evals "(defrecord Nd [l r])")
(set-record-shapes! U (chez-record-shapes-map))
(define nddef (anode "(defrecord Nd [l r])"))
(define mktree (anode "(def mktree (fn [d] (if (zero? d) (->Nd nil nil) (->Nd (mktree (dec d)) (mktree (dec d))))))"))
(define chk    (anode "(def chk (fn [n] (let [l (:l n)] (if (nil? l) 1 (+ (chk l) (chk (:r n)))))))"))
(define chkuse (anode "(def chkuse (fn [d] (chk (mktree d))))"))
(wp-infer! U (jolt-vector nddef mktree chk chkuse))
(define chk-e (emit (run-passes chk (make-analyze-ctx "user") U)))
(gate-check "(e) nilable record param bare-indexes (jrec-field-at)" (gate-sub? chk-e "jrec-field-at") #t)
(gate-check "(e) nilable record param drops the generic lookup (jolt-get or the keyword site)"
            (or (gate-sub? chk-e "jolt-get") (gate-sub? chk-e "jolt-kw-get-site")) #f)
;; ...but stays NIL-SAFE: a nilable receiver must never take the direct accessor,
;; which would read a slot off nil.
(gate-check "(e) nilable record param keeps the nil-safe path (no jrec2-f0)" (gate-sub? chk-e "jrec2-f0") #f)

;; === (f) a NILABLE record receiver must NOT devirtualize =======================
;; devirt resolves the impl by the static tag and a direct-link site CACHES it, so a
;; nilable receiver would apply the record's impl to nil — the JVM raises
;; IllegalArgumentException ("No implementation of method ... for class: nil").
;; Only a proven-non-nil receiver may devirt; a nilable one keeps the PIC, which
;; resolves per receiver.
(evals "(defprotocol Ar (asz [s]))")
(evals "(defrecord Cell [k] Ar (asz [s] (:k s)))")
(evals "(defrecord Slot [cell])")
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(define celldef (anode "(defrecord Cell [k] Ar (asz [s] (:k s)))"))
(define slotdef (anode "(defrecord Slot [cell])"))
(define mkslot  (anode "(def mkslot (fn [b] (if b (->Slot (->Cell 1)) (->Slot nil))))"))
;; unguarded: c is nilable-Cell at the call -> PIC, not devirt
(define usz  (anode "(def usz (fn [s] (asz (:cell s))))"))
;; guarded: (some? c) narrows to non-nil Cell -> devirt is sound and must still fire
(define gsz  (anode "(def gsz (fn [s] (let [c (:cell s)] (if (some? c) (asz c) 0))))"))
(define szuse (anode "(def szuse (fn [b] (+ (usz (mkslot b)) (gsz (mkslot b)))))"))
(wp-infer! U (jolt-vector celldef slotdef mkslot usz gsz szuse))
(define usz-e (emit (run-passes usz (make-analyze-ctx "user") U)))
(gate-check "(f) nilable receiver does not devirt" (gate-sub? usz-e "devirt-resolve") #f)
(define gsz-e (emit (run-passes gsz (make-analyze-ctx "user") U)))
(gate-check "(f) narrowed non-nil receiver still devirts" (gate-sub? gsz-e "devirt-resolve") #t)

;; === (c) conflicting join -> reads stay generic ================================
;; Box's :v: one ctor site passes a flonum, another a string -> join :any -> no unbox.
(evals "(defrecord Box [v])")
(set-record-shapes! U (chez-record-shapes-map))
(define bdef (anode "(defrecord Box [v])"))
(define bmk1 (anode "(def bmk1 (fn [] (->Box 1.0)))"))   ; :double
(define bmk2 (anode "(def bmk2 (fn [] (->Box \"hi\")))")) ; :str  -> conflict
(define brd  (anode "(def brd (fn [] (* (:v (bmk1)) 2.0)))"))
(wp-infer! U (jolt-vector bdef bmk1 bmk2 brd))
(define brd-e (emit (run-passes brd (make-analyze-ctx "user") U)))
(gate-check "(c) conflicting field join stays generic (no fl*)" (gate-sub? brd-e "fl*") #f)

;; === (g) writes that are not ctor calls ========================================
;; A field is typed only when every way the program stores to it is seen
;; (jolt.passes.types.fields). Each case constructs W with a flonum, writes :wv
;; some other way, and asks whether a method body may still read it unchecked.
(evals "(defprotocol Wp (wgo [s]))")
(evals "(defrecord W [wv wz] Wp (wgo [s] (* 2.0 (:wv s))))")
(set-record-shapes! U (chez-record-shapes-map))
(set-protocol-methods! U (chez-protocol-methods-map))
(define wdef (anode "(defrecord W [wv wz] Wp (wgo [s] (* 2.0 (:wv s))))"))
(define wmk  (anode "(def wmk (fn [] (->W 1.5 1)))"))
(define (typed-after src)
  (wp-infer! U (jolt-vector wdef wmk (anode (string-append "(def wuse (fn [x ks] " src "))"))))
  (gate-sub? (emit (run-passes wdef (make-analyze-ctx "user") U)) "fl*"))
(for-each
  (lambda (c) (gate-check (string-append "(g) " (cadr c)) (typed-after (cadr c)) (car c)))
  '((#t "x")
    (#t "(assoc (wmk) :wv 2.5)")
    (#t "(assoc (wmk) :wz 1)")
    (#t "(assoc (wmk) :other \"s\")")
    (#t "(assoc x :wz 1)")
    (#t "(+ (:wv x) (get x :wv 1))")
    (#t "(map :wv x)")
    (#t "(let [{:keys [wv]} x] wv)")
    (#t "(contains? x :wv)")
    (#t "(assoc (wmk) 1 2)")
    (#f "(assoc (wmk) :wv \"s\")")
    (#f "(assoc (wmk) :wz 1 :wv \"s\")")
    (#f "(assoc (wmk) x 3)")
    (#f "(assoc x :wv 2.5)")
    (#f "(update x :wv str)")
    (#f "(swap! x assoc :wv 3)")
    (#f "(merge x {:wv 3})")
    (#f "(merge (wmk) x)")
    (#f "(into (wmk) x)")
    (#f "(conj (wmk) x)")
    (#f "(reduce conj (wmk) x)")
    (#f "(reduce-kv (fn [m k v] (assoc m k v)) (wmk) x)")
    (#f "(update (wmk) x str)")
    (#f "(doseq [k '[:wv]] (ks k))")
    ;; a computed key, onto what may be a W
    (#f "(assoc x ks 3)")
    (#f "(update x ks str)")
    (#f "(assoc-in {} [:a ks] 3)")
    (#f "(update-in x [ks] str)")
    (#f "(into x ks)")
    (#f "(merge x ks)")
    (#f "(conj x ks)")
    (#f "(swap! x assoc ks 3)")
    (#f "(update x ks assoc :a 1)")
    (#f "(swap! x conj ks)")
    (#f "(swap! x update ks str)")
    (#f "(swap! x update-in [:a ks] str)")
    (#f "(swap! x update :a assoc ks 3)")
    (#f "(swap! x update-in [:a] update ks str)")
    (#f "(swap! x update :a into ks)")
    (#f "(swap! x update :a (fnil assoc {}) ks 3)")
    (#f "(swap! x x assoc :a ks)")
    (#f "(apply update {} :a assoc ks)")
    (#f "(apply assoc-in {} ks)")
    (#f "(let [r (if ks x \\a)] (assoc r ks 3))")
    (#f "(map assoc x ks ks)")
    (#f "(apply assoc x ks)")
    (#f "(reduce conj x ks)")
    (#f "(let [f assoc] (f x ks 3))")
    (#f "(.assoc x ks 3)")
    (#f "(clojure.walk/postwalk x ks)")
    (#f "(read-string x)")
    ;; ...and onto what is no record, or with a key that names no field
    (#t "(defprotocol Wq (wgone [s]))")
    ;; a writer the program looks up by name
    (#f "((resolve 'clojure.core/assoc) x ks 3)")
    (#f "((ns-resolve 'clojure.core 'assoc) x ks 3)")
    (#f "((get (ns-publics 'clojure.core) 'assoc) x ks 3)")
    (#f "((clojure.lang.Var/find 'clojure.core/assoc) x ks 3)")
    (#f "((.findInternedVar (the-ns 'clojure.core) 'assoc) x ks 3)")
    (#f "(clojure.lang.Reflector/invokeInstanceMethod x \"assoc\" ks)")
    (#t "((resolve 'clojure.core/str) x)")
    (#t "(= x 'assoc)")
    (#t "(swap! x assoc :a ks :b 1)")
    (#t "(swap! x update :a str)")
    (#t "(swap! x update :a assoc :b ks)")
    (#t "(swap! x update-in [:a] update :b conj 1)")
    (#f "(swap! x assoc :a assoc)")
    (#f "(swap! x assoc-in [:a] assoc)")
    (#f "(swap! x conj assoc)")
    (#f "(swap! x update :a assoc :b assoc)")
    (#f "(swap! x update :a str assoc)")
    (#f "(assoc {} :a assoc)")
    (#f "(reduce assoc x assoc)")
    (#t "(swap! x assoc-in [:a :b] ks)")
    (#t "(swap! x conj 1)")
    (#t "(assoc {} ks 3)")
    (#t "(assoc (zipmap x x) ks 3)")
    (#t "(assoc [1 2] 0 ks)")
    (#t "(assoc x 0 ks)")
    (#t "(assoc x \"k\" ks)")
    (#t "(conj [] ks)")
    (#t "(conj x 1)")
    (#t "(conj x {:a ks})")
    (#t "(into [] ks)")
    (#t "(reduce conj [] ks)")
    (#t "(assoc-in x [:a :b] ks)")
    (#f "(W. \"s\" 1)")
    (#f "(W/create x)")
    (#f "(map->W x)")
    (#f "(map map->W x)")
    (#f "'#user.W{:wv 3 :wz 1}")))

(gate-summary "fieldjoin")
