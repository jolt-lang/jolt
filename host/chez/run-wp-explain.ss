;; run-wp-explain.ss — the report wp-explain! gives on whole-program inference.
;;
;; Every fn param and record field of the program is listed once, with its type or
;; with the reason it has none.
;;
;;   chez --script host/chez/run-wp-explain.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define analyze               (var-deref "jolt.analyzer" "analyze"))
(define new-unit              (var-deref "jolt.passes.types" "new-unit"))
(define set-record-shapes!    (var-deref "jolt.passes.types" "set-record-shapes!"))
(define wp-infer!             (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define wp-explain!           (var-deref "jolt.passes.types.whole" "wp-explain!"))
(define param-num-seeds-for   (var-deref "jolt.passes.types" "param-num-seeds-for"))
(define report-of             (var-deref "jolt.passes.types.explain" "report"))
(define (evals src) (jolt-compile-eval (string-append "(do " src ")") "user"))
;; analyzed in order, since a form may only name an earlier one
(define (program srcs)
  (let loop ((srcs srcs) (nodes '()))
    (if (null? srcs)
        (apply jolt-vector (reverse nodes))
        (loop (cdr srcs)
              (cons (analyze (make-analyze-ctx "user") (jolt-ce-read (car srcs))) nodes)))))
(define (fresh-unit)
  (let ((u (new-unit))) (set-record-shapes! u (chez-record-shapes-map)) u))
(define (report . srcs) (wp-explain! (fresh-unit) (program srcs)))

(define (lines . ls) (apply string-append (map (lambda (l) (string-append l "\n")) ls)))
;; R holds the block LS, whole lines.
(define (has r . ls) (gate-check (car ls) (gate-sub? r (apply lines ls)) #t)
  (unless (gate-sub? r (apply lines ls)) (display r)))
(define (count-sub s sub)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i 0) (c 0))
      (cond ((> (+ i m) n) c)
            ((string=? (substring s i (+ i m)) sub) (loop (+ i m) (+ c 1)))
            (else (loop (+ i 1) c))))))

;; --- params ---------------------------------------------------------------------
(define e1
  (report "(def typed (fn [a b] [a b]))"
          "(def use-typed (fn [] (typed 1.5 \"s\")))"
          "(def mixed (fn [x] x))"
          "(def use-map (fn [] (mixed {:a 1})))"
          "(def use-num (fn [] (mixed 1.5)))"
          "(def fed (fn [x] x))"
          "(def feed (fn [v] (fed v)))"
          "(def feed2 (fn [] (fed 1.5)))"
          "(def esc (fn [x] x))"
          "(def use-esc (fn [] (map esc [1])))"
          "(def two (fn ([a] a) ([a b] b)))"
          "(def more (fn [a & r] a))"
          "(def again (fn [a] a))"
          "(def again (fn [b] b))"))
(has e1 "  fn user/typed" "    param a: :double" "    param b: :str" "  fn user/use-typed")
(gate-check "each fn is listed once" (count-sub e1 "  fn user/typed\n") 1)
(has e1 "  fn user/mixed" "    param x: :double or :map" "      conflicting types reach it:")
(gate-check "a conflict lists each call, its place and the type it passes"
            (and (gate-sub? e1 "user/use-map at <source>:1:") (gate-sub? e1 "passes {:a :num}")
                 (gate-sub? e1 "user/use-num at <source>:1:") (gate-sub? e1 "passes :double"))
            #t)
(has e1 "  fn user/fed" "    param x: untyped" "      an untyped value reaches it:")
(gate-check "an untyped value is laid to the call that passes it"
            (list (gate-sub? e1 "user/feed at") (gate-sub? e1 "user/feed2 at")) '(#t #f))
(has e1 "  fn user/feed" "    param v: untyped" "      no call passes it")
(has e1 "    param x: untyped" "      the fn is used as a value, so not every caller is known")
(has e1 "  fn user/two: untyped, it has several arities")
(has e1 "  fn user/more: untyped, it is variadic")
(has e1 "  fn user/again: untyped, it is defined more than once")

;; A param a fn hands itself unchanged is no untyped call; types that do join are no
;; conflict when an untyped one beside them is what widens the slot.
(define e2
  (report "(def thru (fn [x n] (if (= n 0) x (thru x (dec n)))))"
          "(def use-thru (fn [v] (thru v 1) (thru 1.5 1) (thru 2 1)))"))
(has e2 "  fn user/thru" "    param x: untyped" "      an untyped value reaches it:")
(gate-check "a pass-through self-call is not listed" (gate-sub? e2 "user/thru at") #f)

;; --- record fields ----------------------------------------------------------------
(evals "(defrecord Good [v])")
(evals "(defrecord Maybe [m])")
(evals "(defrecord Mix [x])")
(evals "(defrecord Int [i])")
(evals "(defrecord Fed [f])")
(evals "(defrecord Hint [^double h])")
(evals "(defrecord FromMap [g])")
(evals "(defrecord Esc [e])")
(evals "(defrecord EscMap [em])")
(evals "(defrecord Assoced [as])")
(evals "(defrecord Used [us])")
(evals "(defrecord None [no])")
(evals "(deftype Typ [t])")
(define e3
  (report "(def good (fn [] (->Good 1.5)))"
          "(def maybe (fn [b] (->Maybe (if b 1.5 nil))))"
          "(def mix1 (fn [] (->Mix 1.5)))"
          "(def mix2 (fn [] (->Mix {:a 1})))"
          "(def int1 (fn [] (->Int 1)))"
          "(def fed1 (fn [] (->Fed 1.5)))"
          "(def fed2 (fn [x] (->Fed x)))"
          "(def from-map (fn [m] (map->FromMap m)))"
          "(def esc1 (fn [] (map ->Esc [1.5])))"
          "(def esc2 (fn [] (->EscMap 1.5)))"
          "(def esc3 (fn [] (map map->EscMap [{}])))"
          "(def as1 (fn [] (->Assoced 1.5)))"
          "(def as2 (fn [m] (assoc m :as 2)))"
          "(def us1 (fn [] (->Used 1.5)))"
          "(def us2 (fn [m] (update m :us str)))"
          "(def typ (fn [] (->Typ 1.5)))"))
(has e3 "  record user/->Good" "    field :v: :double")
(has e3 "    field :m: :double or nil")
(has e3 "    field :x: untyped" "      conflicting types reach it:")
(has e3 "    field :i: untyped" "      its joined type, :num, is not one a field keeps:")
(has e3 "    field :f: untyped" "      an untyped value reaches it:")
(gate-check "only the untyped construction is listed"
            (list (gate-sub? e3 "user/fed2 at") (gate-sub? e3 "user/fed1 at")) '(#t #f))
(has e3 "    field :h: declared double")
(gate-check "a map-> call names itself"
            (gate-sub? e3 "    field :g: untyped\n      user/map->FromMap in user/from-map at <source>:1:") #t)
(gate-check "an assoc on an unknown value names itself"
            (gate-sub? e3 "    field :as: untyped\n      clojure.core/assoc in user/as2 at <source>:1:") #t)
(has e3 "    field :e: untyped" "      a constructor fn is used as a value, so not every construction is known")
(has e3 "    field :em: untyped" "      a constructor fn is used as a value, so not every construction is known")
(has e3 "    field :us: untyped" "      the program uses :us as a value, which may be a key to write")
(has e3 "    field :no: untyped" "      nothing constructs the record")
(gate-check "a deftype has no field types to report" (gate-sub? e3 "->Typ") #f)

;; A field's ^Record hint is no proof, since the constructor stores what it is given: the
;; field is that record where every write gives one, and then its own fields are typed too.
(evals "(defrecord Pt [x y])")
(evals "(defrecord Seg [^Pt a ^Pt b])")
(evals "(defrecord Loose [^Pt p])")
(evals "(defrecord Half [^Pt q])")
(evals "(defrecord Wrong [^Pt w])")
(define e4
  (report "(def seg (fn [] (->Seg (->Pt 1.5 2.5) (->Pt 3.5 4.5))))"
          ;; written from fields that have the hint
          "(def turn (fn [s] (->Seg (:b s) (:a s))))"
          "(def use-turn (fn [] (turn (seg))))"
          "(def tell (fn [n] n))"
          "(def use-tell (fn [] (tell (:x (:b (use-turn))))))"
          "(def loose (fn [v] (->Loose v)))"
          "(def half (fn [c] (->Half (if c (->Pt 1.5 2.5) nil))))"
          "(def wrong (fn [] (->Wrong (->Good 1.5))))"))
(has e4 "  record user/->Seg" "    field :a: user.Pt" "    field :b: user.Pt")
(has e4 "  fn user/tell" "    param n: :double")
(has e4 "    field :p: untyped" "      an untyped value reaches it:")
(has e4 "    field :q: user.Pt or nil")
(has e4 "    field :w: user.Good")

;; --- the whole ----------------------------------------------------------------------
(define srcs '("(def sq (fn [x] (* x x)))" "(def use-sq (fn [] (sq 1.5)))"))
(define U1 (fresh-unit))
(define U2 (fresh-unit))
(wp-infer! U1 (program srcs))
(wp-explain! U2 (program srcs))
(gate-check "explaining types the program as inferring does"
            (jolt-pr-str (param-num-seeds-for U2 "user/sq"))
            (jolt-pr-str (param-num-seeds-for U1 "user/sq")))
(define (kw n) (keyword #f n))
(gate-check "a fixpoint that did not settle types nothing, and the report says only that"
            (report-of (jolt-hash-map (kw "sound?") #f (kw "param-converged?") #f (kw "ft-stable?") #t))
            (lines "whole-program inference: nothing is typed, it did not converge"
                   "  params converged: false, fields converged: true"))

(gate-summary "wp-explain")
