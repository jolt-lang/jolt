;; run-type-constraint.ss — local type-variable and unification gate.
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define (ev s) (jolt-compile-eval s "jolt.passes.types.constraint"))
(define (check s) (jolt-truthy? (ev s)))

(gate-check "fresh vars are distinct and unresolved"
  (check "(let [s (new-state) a (fresh-var s) b (fresh-var s)] (and (not= a b) (= a (resolve-type s a))))") #t)

(gate-check "unify binds a var to a concrete type"
  (check "(let [s (new-state) a (fresh-var s)] (and (= :str (unify s a :str)) (= :str (resolve-type s a))))") #t)

(gate-check "unify follows indirect var bindings"
  (check "(let [s (new-state) a (fresh-var s) b (fresh-var s)] (unify s a b) (unify s b :kw) (= :kw (resolve-type s a)))") #t)

(gate-check "concrete contradiction returns none"
  (check "(let [s (new-state)] (= :none (unify s :str :num)))") #t)

(gate-check "any stays unknown without binding the var"
  (check "(let [s (new-state) a (fresh-var s)] (and (= :any (unify s a :any)) (= a (resolve-type s a)) (= :str (unify s a :str))))") #t)

(gate-check "occurs check rejects a cyclic type"
  (check "(let [s (new-state) a (fresh-var s)] (= :none (unify s a {:vec a})))") #t)

(gate-check "nested types preserve their type-variable links"
  (check "(let [s (new-state) a (fresh-var s)] (and (= {:vec :num} (unify s {:vec a} {:vec :num})) (= :num (resolve-type s a))))") #t)

(gate-check "none represents an impossible constraint"
  (check "(let [s (new-state) a (fresh-var s)] (and (= :none (unify s a :none)) (= a (resolve-type s a))))") #t)

(gate-check "generalize excludes vars free in the environment"
  (check "(let [s (new-state) a (fresh-var s) b (fresh-var s) sch (generalize s {\"x\" a} {:arrow [b] :ret a})] (and (= 1 (count (:forall sch))) (= (:var b) (first (:forall sch))))))") #t)

(gate-check "instantiate freshens quantified vars and preserves links"
  (check "(let [s (new-state) a (fresh-var s) sch (generalize s {} {:arrow [a] :ret a}) x (instantiate s sch) y (instantiate s sch)] (and (= (get-in x [:arrow 0]) (:ret x)) (= (get-in y [:arrow 0]) (:ret y)) (not= x y) (not= a (get-in x [:arrow 0])))))") #t)

(gate-check "resolution budget widens to any"
  (check "(let [s (new-state 0) a (fresh-var s)] (= :any (resolve-type s a)))") #t)

(gate-summary "type-constraint")
