;; IR inlining (jolt.passes.inline), enabled under optimization. A small
;; single-arity defn is stashed and spliced at its call sites, removing the call.
;; A ^double/^long fn's param-entry and return coercions travel with the splice
;; (via :coerce nodes) so an inlined call matches the called one — incl. coercing a
;; non-double arg — and the body's fl*/fx* fast path still fires. Run:
;;   chez --script test/chez/inline-test.ss

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred) (set! total (+ total 1)) (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (has? s sub)
  (let ((ns (string-length s)) (nsub (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i nsub) ns) #f)
            ((string=? (substring s i (+ i nsub)) sub) #t)
            (else (loop (+ i 1)))))))
(define (count-occ s sub)
  (let ((ns (string-length s)) (nsub (string-length sub)))
    (let loop ((i 0) (c 0))
      (cond ((> (+ i nsub) ns) c)
            ((string=? (substring s i (+ i nsub)) sub) (loop (+ i nsub) (+ c 1)))
            (else (loop (+ i 1) c))))))
(define (emitf ns str)            ; analyze + run-passes (optimize on) + emit
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx ns)))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))
;; The CODE portion of an emission. An anon literal's registration replays its
;; original SOURCE form, so a callee name that inlining removed from the code is
;; still there verbatim — drop the registrations before asserting.
;;
;; They are a PREAMBLE, not a tail: emit-top-form puts them first, as
;; (begin <registrations> <code>). Cutting at the first (image-register-fn-form!
;; and keeping the prefix therefore kept "(begin " and threw the code away, so
;; every assertion below that used this passed no matter what the code said. It
;; only surfaced when the registrations grew a (let* …) header binding the shared
;; constructions, which put the callee's name into the part being kept.
;;
;; So match parens instead of scanning for a marker: skip the one balanced form
;; that follows "(begin " and keep the rest. String literals are opaque to the
;; scan — the registrations are full of them, and a symbol named ")" would
;; otherwise unbalance it.
(define (skip-form s i)
  (let ((n (string-length s)))
    (let loop ((i i) (depth 0) (in-str #f))
      (if (>= i n)
          i
          (let ((c (string-ref s i)))
            (cond
              (in-str (cond ((char=? c #\\) (loop (+ i 2) depth #t))
                            ((char=? c #\") (loop (+ i 1) depth #f))
                            (else (loop (+ i 1) depth #t))))
              ((char=? c #\") (loop (+ i 1) depth #t))
              ((char=? c #\() (loop (+ i 1) (+ depth 1) #f))
              ((char=? c #\)) (if (= depth 1) (+ i 1) (loop (+ i 1) (- depth 1) #f)))
              (else (loop (+ i 1) depth #f))))))))
;; Matched against the two shapes the preamble can take and nothing else: a
;; top-level `do` also emits (begin …, and dropping its first statement would be a
;; silent hole in whatever asserted on it.
(define (starts-with? s pre)
  (and (>= (string-length s) (string-length pre))
       (string=? (substring s 0 (string-length pre)) pre)))
;; The code is the LAST form of that begin: the preamble is registrations and,
;; for a literal with no source rendering, a (let* …) header — but the code can
;; open with a (let* …) of its own too (a top-level fn's constant pool), so
;; guessing which leading forms are preamble by their head threw the code away
;; and left ")" to assert on. Taking the last form cannot mistake one for the other.
(define (code-part s)
  (if (or (starts-with? s "(begin (let* (")
          (starts-with? s "(begin (image-register-fn-form!"))
      (let loop ((i 7) (last-start #f))   ; 7 = past "(begin "
        (let ((i (let ws ((i i))
                   (if (and (< i (string-length s)) (char=? (string-ref s i) #\space))
                       (ws (+ i 1)) i))))
          (if (or (>= i (string-length s)) (char=? (string-ref s i) #\)))
              (if last-start
                  (let ((end (skip-form s last-start))) (substring s last-start end))
                  s)
              (loop (skip-form s i) i))))
      s))
(define (ev s) (jolt-compile-eval s "u"))
(define clj= (var-deref "clojure.core" "="))

;; inlining is a closed-world optimization — requires optimize + direct-link.
(set-optimize! #t)
(set-direct-link-flag! #t)

(define assoc-in-pair
  "(defn sibling-edits [m k a b] (-> m (assoc-in [:root k :a] a) (assoc-in [:root k :b] b)))")
(let ((e (code-part (emitf "u" assoc-in-pair))))
  (ok "assoc-in chain emits one root test, a guarded descent and a miss lane"
      (and (has? e "(jolt-assoc-in-root? jv$clojure.core/assoc-in)")
           (has? e "(jolt-edit-key-safe? ") (has? e "(jolt-assoc ")
           (not (has? e "jolt-truthy?")))))
(for-each
  (lambda (form)
    (ok (string-append "ordinary assoc-in emission: " form)
        (not (has? (code-part (emitf "u" form)) "jolt-assoc-in-root?"))))
  '("(defn no-edit [assoc-in m k a b] (-> m (assoc-in [:root k :a] a) (assoc-in [:root k :b] b)))"
    "(defn no-edit [m k a b] (-> m (assoc-in [:root k] a) (assoc-in [:root k :b] b)))"
    "(defn no-edit [m k a b] (-> m (assoc-in [:root (k) :a] a) (assoc-in [:root (k) :b] b)))"
    "(defn no-edit [m k a b] (-> m (assoc-in [:root \"s\" :a] a) (assoc-in [:root \"s\" :b] b)))"
    "(defn no-edit [m j k a b] (-> m (assoc-in [:root j :a] a) (assoc-in [:root k :b] b)))"
    "(defn no-edit [m k a b] (assoc-in (let [k :other] (assoc-in m [:root k :a] a)) [:root k :b] b))"))
(for-each
  (lambda (form)
    (ok (string-append "fused assoc-in emission: " form)
        (has? (code-part (emitf "u" form)) "jolt-assoc-in-root?")))
  '("(defn lit-edit [m a b] (-> m (assoc-in [:root :shape :a] a) (assoc-in [:root :shape :b] b)))"
    "(defn call-edit [m k a b] (-> m (assoc-in [:root k :a] (a)) (assoc-in [:root k :b] b)))"
    "(defn base-edit [m k a b] (-> (m) (assoc-in [:root k :a] a) (assoc-in [:root k :b] b)))"
    "(defn fork-edit [m k a b] (-> m (assoc-in [:root k :x :a] a) (assoc-in [:root k :y :b] b)))"
    "(defn leaf-edit [m j k a b] (-> m (assoc-in [:root j] a) (assoc-in [:root k] b)))"))
(set-direct-link-flag! #f)

;; The guard reads the seed's linked binding, which follows the var's root,
;; so a build without direct linking fuses the same chain.
(ok "a build without direct linking fuses the same chain"
    (has? (code-part (emitf "u" assoc-in-pair)) "(jolt-assoc-in-root? jv$clojure.core/assoc-in)"))
(set-direct-link-flag! #t)
(ev assoc-in-pair)
(ev "(defrecord EditRecord [root])")
(ok "assoc-in keeps nil and missing, native and record paths, and retained versions"
    (ev "(let [ordinary (var-get #'clojure.core/assoc-in)
               k (symbol \"namespace\") leaf (with-meta (hash-map :b 9) {:leaf true})
               root (with-meta {:root {k leaf}} {:root true})]
           (and (every? (fn [m]
                          (= (sibling-edits m k nil false)
                             (ordinary (ordinary m [:root k :a] nil) [:root k :b] false)))
                        [nil {} {:root nil} {:root {k nil}} root (->EditRecord {k leaf})])
                (= (sibling-edits nil nil 1 2) {:root {nil {:a 1 :b 2}}})
                (= (sibling-edits nil [:composite] 1 2) {:root {[:composite] {:a 1 :b 2}}})
                (= (sibling-edits {:root [{}]} 0 1 2) {:root [{:a 1 :b 2}]})
                (= 9 (get-in root [:root k :b]))
                (= {:root true} (meta (sibling-edits root k 1 2)))
                (= {:leaf true} (meta (get-in (sibling-edits root k 1 2) [:root k])))
                (= (class leaf) (class (get-in (sibling-edits root k 1 2) [:root k])))))"))
(ok "assoc-in compares no-op identity without canonicalizing canceled edits"
    (ev "(let [old (with-meta {:p {:x :old}} {:retained true})
               same (-> old (assoc-in [:p :x] :old) (assoc-in [:p :x] :old))
               changed (-> old (assoc-in [:p :x] :new) (assoc-in [:p :x] :old))]
           (and (identical? old same) (= old changed)
                (not (identical? old changed))
                (not (identical? (:p old) (:p changed)))))"))
(ev "(defn repeated-edit [m k a b] (-> m (assoc-in [k :x] a) (assoc-in [k :x] b)))")
(ok "fused assoc-in preserves no-op and canceled edit identities"
    (ev "(let [edit (var-get #'repeated-edit) m {:p {:x :old}}
               same (edit m :p :old :old)
               changed (edit m :p :new :old)]
           (and (identical? m same) (= m changed) (not (identical? m changed))
                (not (identical? (:p m) (:p changed)))))"))
(ok "assoc-in preserves HAMT collision entries and the original stored UUID"
    (ev "(let [stored #uuid \"00000000-0000-0000-0000-000000000001\"
               sibling #uuid \"00000000-0000-0000-0000-000100000000\"
               missing #uuid \"00000001-0000-0000-0000-000000000000\"
               probe (parse-uuid (str stored))
               m {:root (hash-map stored {} sibling :retained)}
               replaced (sibling-edits m probe 1 2)
               inserted (sibling-edits m missing false nil)]
           (and (= (hash stored) (hash sibling) (hash missing))
                (= {:a 1 :b 2} (get-in replaced [:root stored]))
                (= :retained (get-in replaced [:root sibling]))
                (identical? stored (key (find (:root replaced) probe)))
                (= {:a false :b nil} (get-in inserted [:root missing]))
                (= :retained (get-in inserted [:root sibling]))
                (nil? (get-in m [:root missing]))))"))
;; 54 and 95 share the low five hash bits with the \"AaAa\"/\"BBBB\" bucket but
;; not its hash: the bucket nests beside them, in the JVM's order
(ok "assoc-in of a key landing on a bucket's slot nests the bucket"
    (ev "(let [ordinary (var-get #'clojure.core/assoc-in)
               inner (hash-map \"AaAa\" {} \"BBBB\" {})
               m {:root inner}]
           (every? (fn [k]
                     (let [got (sibling-edits m k 1 2)
                           want (ordinary (ordinary m [:root k :a] 1) [:root k :b] 2)]
                       (and (= got want) (= (keys (:root got)) (keys (:root want)))
                            (= (count (:root got)) (count (:root want))))))
                   [54 95 \"AaAa\" \"AaBB\"]))"))
(ok "overlapping paths and externally retained intermediate maps stay ordered"
    (ev "(let [old {:root {:shape {:discarded 0}}} child {:keep true}
               first (assoc-in old [:root :shape] child)
               second (assoc-in first [:root :shape :added] false)]
           (and (= second (-> old (assoc-in [:root :shape] child)
                                   (assoc-in [:root :shape :added] false)))
                (= {:discarded 0} (get-in old [:root :shape]))
                (identical? child (get-in first [:root :shape]))
                (= {:keep true :added false} (get-in second [:root :shape]))))"))
(ok "assoc-in fallback preserves an earlier bad receiver and operand order"
    (ev "(let [seen (atom []) note (fn [k v] (swap! seen conj k) v)
               run (fn [f] (try [(f)] (catch Throwable e [(class e) (.getMessage e)])))
               invalid {:root {:bad 1}}
               generic (var-get #'clojure.core/assoc-in)]
           (and (= (run #(sibling-edits invalid :bad 1 2))
                   (run #(generic (generic invalid [:root :bad :a] 1) [:root :bad :b] 2)))
                (not= [:returned]
                      (run #(do (-> (note :m invalid)
                                    (assoc-in [:root (note :key :bad) :a] (note :value 1))
                                    (assoc-in [:root (note :later-key :bad) :b] (note :later-value 2)))
                                :returned)))
                (= [:m :key :value] @seen)))"))
(ok "assoc-in follows successive live core roots after a redefinition"
    ;; Call the compiled body so inlining cannot turn its paths into constants.
    (ev "(let [edit (var-get #'sibling-edits) seen (atom [])
               next (fn [m path v] (swap! seen conj :next) (assoc m (peek path) v))
               init (fn [m path v] (swap! seen conj :init)
                      (alter-var-root #'clojure.core/assoc-in (constantly next))
                      (assoc m (peek path) v))]
           (with-redefs [clojure.core/assoc-in init]
             (and (= {:a 1 :b 2} (edit {} :shape 1 2))
                  (= [:init :next] @seen))))"))

;; The guard reads assoc-in's root once, before any value operand, as the
;; JVM reads every call's function before its arguments: a value that
;; redefines the root does not change which assoc-in the chain applies.
(ok "a fused chain applies the root it read at entry"
    (ev "(let [edit (fn [m b] (-> m (assoc-in [:p :a] 1) (assoc-in [:p :b] (b))))
               original (var-get #'clojure.core/assoc-in)
               seen (atom [])
               other (fn [m path v] (swap! seen conj path) (original m path v))]
           (try
             (and (= {:p {:a 1 :b 2}}
                     (edit {} #(do (alter-var-root #'clojure.core/assoc-in (constantly other)) 2)))
                  (= [] @seen))
             (finally (alter-var-root #'clojure.core/assoc-in (constantly original)))))"))
(let ((set-trace! (var-deref "jolt.backend-scheme" "set-trace-frames!")))
  (set-trace! #t)
  (ev "(defn traced-edits [m k a b] (-> m (assoc-in [:root k :a] a) (assoc-in [:root k :b] b)))")
  (set-trace! #f)
  (ok "a chain compiled with trace frames fuses and answers the same"
      (ev "(and (= {:root {:shape {:a 1 :b 2}} :kept true}
                   (traced-edits {:root {:shape {}} :kept true} :shape 1 2))
               (= {:root {\"s\" {:a 1 :b 2}}} (traced-edits nil \"s\" 1 2)))")))
(ok "a redefined root at entry takes the original calls"
    (ev "(let [edit (fn [m] (-> m (assoc-in [:p :a] 1) (assoc-in [:p :b] 2)))
               seen (atom [])
               original (var-get #'clojure.core/assoc-in)]
           (with-redefs [clojure.core/assoc-in (fn [m path v] (swap! seen conj path) (original m path v))]
             (and (= {:p {:a 1 :b 2}} (edit {}))
                  (= [[:p :a] [:p :b]] @seen))))"))

(let ((original jolt-eq-arms) (observed 0))
  (dynamic-wind
    (lambda ()
      (register-eq-arm!
        (lambda (a b)
          (and (juuid? a) (juuid? b)
               (begin (set! observed (+ observed 1)) #t)))
        (lambda (a b) #f)))
    (lambda ()
      (ok "a UUID equality extension keeps its original calls"
          (ev "(defn uuid-edit-probe [mode]
                 (let [stored #uuid \"00000000-0000-0000-0000-000000000001\"
                       k (parse-uuid (str stored)) m {:root {stored {}}}
                       edit (var-get #'sibling-edits)
                       generic (var-get #'clojure.core/assoc-in)
                       result (if mode (edit m k 1 2)
                                  (generic (generic m [:root k :a] 1) [:root k :b] 2))]
                   (and (= {:a 1 :b 2} (get-in result [:root k]))
                        (= {} (get-in result [:root stored]))
                        (= 2 (count (:root result))))))"))
      (set! observed 0)
      (let* ((generic (ev "(uuid-edit-probe false)")) (expected observed))
        (set! observed 0)
        (ok "the guard does no speculative equality calls"
            (and (ev "(uuid-edit-probe true)") generic (positive? expected) (= expected observed)))))
    (lambda () (set! jolt-eq-arms original))))

;; Use a HAMT built under the installed arm so looking up the UUID with its
;; native hash would miss the existing entry.
(let ((original-hash jolt-hash-arms)
      (original-hasheq jolt-hasheq-arms)
      (observed 0))
  (define (custom-hash k) (set! observed (+ observed 1)) 17)
  (define (check label install restore)
    (dynamic-wind install
      (lambda ()
        (let* ((probe (ev "(fn [f]
                             (let [stored #uuid \"00000000-0000-0000-0000-000000000001\"
                                   k (parse-uuid (str stored))
                                   m {:root (hash-map stored {:kept true} :other :retained)}
                                   result (f m k 1 2)]
                               [(get-in result [:root k]) (count (:root result))
                                (get-in result [:root :other]) (get-in m [:root k])]))"))
               (ordinary (ev "(let [a (var-get #'clojure.core/assoc-in)]
                                (fn [m k x y] (a (a m [:root k :a] x) [:root k :b] y)))")))
          (set! observed 0)
          (let* ((expected (jolt-invoke probe ordinary))
                 (expected-calls observed))
            (set! observed 0)
            (let ((actual (jolt-invoke probe (var-deref "u" "sibling-edits"))))
              (ok label
                  (and (positive? expected-calls) (= expected-calls observed)
                       (clj= expected actual)
                       (clj= expected (ev "[{:kept true :a 1 :b 2} 2 :retained {:kept true}]"))))))))
      restore))
  (check "a UUID hash arm gets the ordinary HAMT edits and calls"
         (lambda () (register-hash-arm! juuid? custom-hash))
         (lambda () (set! jolt-hash-arms original-hash)))
  (check "a UUID hasheq arm gets the ordinary HAMT edits and calls"
         (lambda () (set! jolt-hasheq-arms (cons (cons juuid? custom-hash) original-hasheq)))
         (lambda () (set! jolt-hasheq-arms original-hasheq))))

(ev "(defn alias-edit-probe [a base-lang lang ns-sym alias-sym target]
       (swap! a (fn [n] (-> n
                          (assoc-in [base-lang lang ns-sym :qualify-ns alias-sym] target)
                          (assoc-in [base-lang lang ns-sym :aliases alias-sym] target)))))")
(ok "assoc-in alias callback re-reads the current maps after a failed CAS"
    (ev "(let [path [:cljc :clj 'demo] a (atom (assoc-in {} path {:version :old}))
               changed (atom false) seen (atom [])]
           (set-validator! a
             (fn [proposed]
               (let [slot (get-in proposed path)]
                 (when (:aliases slot)
                   (swap! seen conj (:version slot))
                   (when (compare-and-set! changed false true)
                     (reset! a (assoc-in {} path {:version :new :kept true})))))
               true))
           (alias-edit-probe a :cljc :clj 'demo 'str 'clojure.string)
           (and (= [:old :new] @seen)
                (= {:version :new :kept true :qualify-ns {'str 'clojure.string}
                    :aliases {'str 'clojure.string}} (get-in @a path))))"))

;; One public site accepts both bounded native vector leaves and generic
;; sources. Check the executable form, since the preamble quotes the input.
(define widths-form
  "(def row-widths (fn* ([xs] (into [] (comp (filter sequential?) (map count)) xs))))")
(let ((e (code-part (emitf "u" widths-form))))
  (ok "row widths calls the fused leaf walk" (has? e "(jolt-vector-filter-map "))
  (ok "row widths checks the source representation" (has? e "(pvec-ent "))
  (ok "row widths retains the ordinary transducers on a miss"
      (and (has? e "(td-filter ") (has? e "(td-map "))))
(ok "a shadowed stage is not fused"
    (not (has? (code-part (emitf "u" "(def w (fn* ([filter xs] (into [] (comp (filter sequential?) (map count)) xs))))"))
               "(jolt-vector-filter-map ")))
(ok "a custom final stage is not fused"
    (not (has? (code-part (emitf "u" "(def w (fn* ([stop xs] (into [] (comp (filter sequential?) (map count) stop) xs))))"))
               "(jolt-vector-filter-map ")))
(let ((e (code-part (emitf "u" "(def w (fn* ([pvec-ent td-map xs] (into [] (comp (filter pvec-ent) (map td-map)) xs))))"))))
  (ok "filter/map locals cannot shadow emitted runtime names"
      (and (has? e "$Rpvec-ent") (has? e "$Rtd-map") (has? e "(pvec-ent ") (has? e "(td-map "))))
(set-direct-link-flag! #f)
(ok "dynamically linked row widths keep the ordinary cascade"
    (not (has? (code-part (emitf "u" widths-form)) "(jolt-vector-filter-map ")))
(set-direct-link-flag! #t)

;; a small plain fn is spliced; the call to it disappears.
(ev "(def add1 (fn* ([x] (+ x 1))))")
(let ((e (emitf "u" "(fn* ([y] (add1 y)))")))
  (ok "plain fn is inlined (call to add1 gone)" (not (has? (code-part e) "add1")))
  (ok "inlined body present (jolt-n+ ... 1)" (has? e "(jolt-n+")))
(ok "inlined plain fn runtime: (add1 41) = 42" (= 42 (jnum->exact (ev "((fn* ([y] (add1 y))) 41)"))))

;; a ^double fn: body fl-ops fire after inlining, and the call is gone.
(ev "(def ^double dwork (fn* ([^double a ^double b] (+ (* a a) (* b b)))))")
(let ((e (emitf "u" "(fn* ([] (dwork 3.0 4.0)))")))
  (ok "inlined ^double fn body uses fl*" (has? e "(#3%fl*"))
  (ok "inlined ^double fn call to dwork is gone" (not (has? (code-part e) "dwork"))))
(ok "inlined ^double call: 3^2+4^2 = 25" (= 25 (jnum->exact (ev "((fn* ([] (dwork 3.0 4.0))))"))))
;; coercion travels with the splice: int args become doubles, so the result is a
;; flonum 25.0 — matching the called fn, not an exact 25.
(ok "inlined ^double with int args still returns a flonum" (flonum? (ev "((fn* ([] (dwork 3 4))))")))

;; the cast fast path is decided in the CALLER's context after inlining: a typed
;; body inlined where the argument is untyped still carries its entry coercion
;; (lowered), and an untyped body inlined under a ^double argument is lowered too.
(ev "(def dlong (fn* ([^double d] (long d))))")
(ev "(def ulong (fn* ([d] (long d))))")
(ok "inlined ^double cast under an untyped caller is lowered through its entry coercion"
    (has? (emitf "u" "(fn* ([x] (dlong x)))") "(flonum->fixnum"))
(ok "inlined untyped cast under a ^double caller is lowered"
    (has? (emitf "u" "(fn* ([^double x] (ulong x)))") "(flonum->fixnum"))
(ok "inlined untyped cast under an untyped caller is not lowered"
    (not (has? (emitf "u" "(fn* ([x] (ulong x)))") "(flonum->fixnum")))
;; which entry a lowered cast falls back to is the CALLEE's: an untyped param is
;; boxed at the JVM's call, whatever the caller proves about the argument.
(ev "(def dbyte (fn* ([^double d] (byte d))))")
(ev "(def ubyte (fn* ([d] (byte d))))")
(ev "(def ubyte-copy (fn* ([d] (let* [e d] (byte e)))))")
(ev "(def ubyte-outer (fn* ([^double d] (ubyte d))))")
(ok "inlined ^double byte falls back to the primitive entry"
    (has? (emitf "u" "(fn* ([x] (dbyte x)))") "(jolt-byte-cast-prim "))
(ok "inlined untyped byte under a ^double caller keeps the fast path"
    (has? (emitf "u" "(fn* ([^double x] (ubyte x)))") "(flonum->fixnum"))
(ok "inlined untyped byte under a ^double caller falls back boxed"
    (not (has? (emitf "u" "(fn* ([^double x] (ubyte x)))") "-prim ")))
(ok "a let copy of an untyped param stays boxed"
    (not (has? (emitf "u" "(fn* ([^double x] (ubyte-copy x)))") "-prim ")))
(ok "boxed survives a second splice"
    (not (has? (emitf "u" "(fn* ([x] (ubyte-outer x)))") "-prim ")))
(ok "lowered cast answers: 2.9 -> 2, -2.9 -> -2"
    (equal? '(2 -2) (list (jnum->exact (ev "(dlong 2.9)")) (jnum->exact (ev "(dlong -2.9)")))))

;; a ^long fn inlines with long coercion + the checked long ops.
(ev "(def ^long lsum (fn* ([^long a ^long b] (+ a b))))")
(let ((e (emitf "u" "(fn* ([] (lsum 3 4)))")))
  (ok "inlined ^long fn body uses jolt-l+" (has? e "(jolt-l+")))
(ok "inlined ^long call: 3+4 = 7 (fixnum)" (let ((r (ev "((fn* ([] (lsum 3 4))))"))) (and (fixnum? r) (= r 7))))

;; an accumulator over an inlined ^double call: the whole loop body fuses to fl-ops.
(ev "(def ^double sq (fn* ([^double x] (* x x))))")
(let ((e (emitf "u" "(fn* ([] (loop [acc 0.0 i 0] (if (< i 3) (recur (+ acc (sq 2.0)) (inc i)) acc))))")))
  (ok "accumulator over inlined ^double call lowers to fl+" (has? e "(#3%fl+"))
  (ok "the sq call is inlined away" (not (has? (code-part e) "sq"))))
(ok "accumulator over inlined ^double call: 3*4.0 = 12" (= 12 (jnum->exact (ev "((fn* ([] (loop [acc 0.0 i 0] (if (< i 3) (recur (+ acc (sq 2.0)) (inc i)) acc)))))"))))

;; --- identity literals ---------------------------------------------------------
;; A quoted list is one object per site on the JVM, so a stashed body reads it from a
;; table every spliced copy shares. A load-time value's expression runs once and is
;; never spliced, so what it holds stays out of the table.
(define (site-consts src) (count-occ (code-part (emitf "u" src)) "(jolt-site-const "))
(ok "a quoted list in a stashed body is read from the shared table"
    (= 1 (site-consts "(def ident1 (fn* ([] (vec '(1 2)))))")))
(ok "one in a load-time value is not"
    (= 0 (site-consts "(def ident2 (fn* ([] (jolt.host/load-time-value (vec '(1 2))))))")))

;; --- recursion cycles are never inlined (jolt-682) ---------------------------
;; A fn whose stashed body can reach itself through other stashes (mutual
;; recursion) must not be spliced: the spliced body re-exposes a call into the
;; cycle, so each inline-fixpoint round pastes one more layer and the body grows
;; by the cycle's branching factor per round until the cap. Ruuter's 4-way
;; matcher cycle unrolled to 4^5 copies — a 3.4MB match-trie and +73MiB idle RSS.
;; The cycle member keeps its real call, exactly as it compiles without --opt.

;; two-fn cycle, branching 1
(ev "(declare pongf)")
(ev "(def pingf (fn* ([n] (if (< n 1) 0 (pongf (- n 1))))))")
(ev "(def pongf (fn* ([n] (if (< n 1) 1 (pingf (- n 1))))))")
(let ((e (emitf "u" "(fn* ([n] (pingf n)))")))
  (ok "a mutual-recursion member is not inlined (one pingf call remains)"
      (= 1 (count-occ (code-part e) "pingf")))
  (ok "its cycle partner is not pasted in" (= 0 (count-occ (code-part e) "pongf"))))
(ok "mutual pair still runs: (pingf 4) = 0" (= 0 (jnum->exact (ev "((fn* ([] (pingf 4))))"))))
(ok "mutual pair still runs: (pingf 3) = 1" (= 1 (jnum->exact (ev "((fn* ([] (pingf 3))))"))))

;; branching cycle (the jolt-682 shape): bx-a calls bx-b TWICE, bx-b calls back.
;; Unrolling this doubles per round — 2^rounds copies — so the count assertion
;; is the size gate.
(ev "(declare bx-b)")
(ev "(def bx-a (fn* ([n] (if (< n 1) 0 (+ (bx-b (- n 1)) (bx-b (- n 2)))))))")
(ev "(def bx-b (fn* ([n] (bx-a (- n 1)))))")
(let ((e (emitf "u" "(fn* ([n] (bx-a n)))")))
  (ok "a branching cycle member is not inlined" (= 1 (count-occ (code-part e) "bx-a")))
  (ok "no cycle layer is pasted in" (= 0 (count-occ (code-part e) "bx-b"))))
(ok "branching cycle still runs: (bx-a 3) = 0" (= 0 (jnum->exact (ev "((fn* ([] (bx-a 3))))"))))

;; an ACYCLIC helper called from cycle code still inlines — only membership in
;; the cycle disqualifies, not proximity to one.
(ev "(def tinyh (fn* ([x] (+ x 1))))")
(let ((e (emitf "u" "(def bx-caller (fn* ([n] (bx-a (tinyh n)))))")))
  (ok "an acyclic helper beside a cycle call is still inlined"
      (= 0 (count-occ (code-part e) "tinyh")))
  (ok "while the cycle call stays real" (= 1 (count-occ (code-part e) "bx-a"))))

;; --- code growth is bounded per top-level form (#1059) ------------------------
;; Each splice passes the per-site size check on its own, so a form with many
;; call sites of a mid-size callee used to grow by the callee's size at EVERY
;; site: clojure.test's `is` inlined do-report twice per assertion, a 41-line
;; deftest emitted 69KB of Scheme, and inlining was half of a test app's build.
;; The growth a form may take is bounded, charged at the NET size of a splice
;; (the body minus the call it replaces), so tiny helpers stay free.
(define (vec-of-calls f n)
  (let loop ((i 0) (acc ""))
    (if (= i n) (string-append "[" acc "]")
        (loop (+ i 1) (string-append acc " (" f " (+ y " (number->string i) "))")))))
(ev "(def midh (fn* ([x] (if (< x 0) (- 0 x) (if (> x 100) (* x 2) (+ (* x 3) (* x 4) (* x 5) (* x 6) (* x 7) (* x 8) (* x 9) (* x 10) (* x 11) (* x 12) (* x 13) (* x 14)))))))")
(let* ((src (string-append "(fn* ([y] " (vec-of-calls "midh" 300) "))"))
       (e (emitf "u" src))
       (left (count-occ (code-part e) "midh")))
  (ok "a mid-size callee at 300 sites is inlined at some of them" (< left 300))
  (ok "…but not at all of them: the form's growth is bounded" (> left 0)))
(ok "a partly inlined form still computes the same values"
    (equal? (map jnum->exact (seq->list (ev (string-append "((fn* ([y] " (vec-of-calls "midh" 300) ")) 1)"))))
            (let loop ((i 299) (acc '()))
              (if (< i 0) acc
                  (loop (- i 1) (cons (let ((x (+ 1 i))) (if (> x 100) (* x 2) (* x 102))) acc))))))
(let ((e (emitf "u" (string-append "(fn* ([y] " (vec-of-calls "add1" 300) "))"))))
  (ok "a tiny callee is inlined at every one of 300 sites" (= 0 (count-occ (code-part e) "add1"))))

;; --- scalar-replace moves field values only where they mean the same ----------
;; Dropping (let [m {:x a ..}] ..) moves `a` to each (:x m). Under a binder that
;; rebinds `a` it read the inner one (12, not 3); into a fn literal it left the
;; literal's captures naming m, which no longer exists, so a build's image maker
;; read an unbound variable. Both keep the map; the plain case still folds.
(ok "scalar-replace does not move a value under a binder that shadows its local"
    (= 3 (jnum->exact (ev "((fn* ([a] (let [m {:x a :y 2}] (let [a 10] (+ (:x m) (:y m)))))) 1)"))))
(ok "scalar-replace does not move a value under a loop binding that shadows it"
    (= 6 (jnum->exact (ev "((fn* ([a] (let [m {:x a :y 2}] (loop [a 0 acc 0] (if (< a 2) (recur (inc a) (+ acc (:x m) (:y m))) acc))))) 1)"))))
(ok "scalar-replace does not move a value under a fn param that shadows it"
    (= 3 (jnum->exact (ev "(((fn* ([a] (let [m {:x a :y 2}] (fn* ([a] (+ (:x m) (:y m))))))) 1) 100)"))))
(let ((e (code-part (emitf "u" "(fn* ([a] (let [m {:x a :y 2}] (fn* ([] (+ (:x m) (:y m)))))))"))))
  (ok "a map a fn literal captures is not scalar-replaced into it" (has? e "amap-slots->pmap")))
(let ((e (code-part (emitf "u" "(fn* ([a] (let [m {:x a :y 2}] (+ (:x m) (:y m)))))"))))
  (ok "a map read only in its own scope is still scalar-replaced" (not (has? e "amap-slots->pmap"))))
;; Moving a value that allocates to two reads made two objects where the map
;; held one: (identical? (:x m) (:x m)) was false, and a read in a loop body made
;; one per iteration. The value is bound once instead (records: build-smoke.sh).
(ok "a field read twice whose value allocates is read as one object"
    (eq? #t (ev "((fn* ([a] (let [m {:x [a] :y 2}] (identical? (:x m) (:x m))))) 1)")))
(ok "a field read once per loop iteration whose value allocates is one object"
    (eq? #t (ev "((fn* ([a] (let [m {:x [a] :y 2}] (loop [i 0 prev (:x m)] (if (< i 2) (recur (inc i) (:x m)) (identical? prev (:x m))))))) 1)")))
(let ((e (code-part (emitf "u" "(fn* ([a] (let [m {:x [a] :y 2}] (+ (count (:x m)) (:y m)))))"))))
  (ok "a map with an allocating field is still scalar-replaced" (not (has? e "amap-slots->pmap"))))
(let ((e (code-part (emitf "u" "(fn* ([a] (let [m {:x [a] :y (nil? a)}] (+ (count (:x m)) (if (:y m) 1 2) (if (:y m) 3 4)))))"))))
  (ok "a non-allocating field read twice is still scalar-replaced" (not (has? e "amap-slots->pmap"))))
(ok "a nested map read twice computes the same value" (= 4 (jnum->exact (ev "((fn* ([a] (let [m {:p {:x a :y 2} :q 1}] (+ (:x (:p m)) (:y (:p m)) (:q m))))) 1)"))))

;; Taking a struct apart keeps what building it would have thrown, whether or not
;; the field is read, and a field read under another field's cast is no escape.
(ev "(defrecord Cast [^double x ^double y ^long n])")
(ev "(defrecord Plain [a b])")
(define (thrown-by src)
  (ev (string-append "(try " src " (catch Throwable e (.getSimpleName (class e))))")))
(for-each
  (lambda (row)
    (ok (string-append "an unread field value that throws still throws: " (car row))
        (equal? (thrown-by (car row)) (cadr row))))
  '(("(let [s (str 1)] (:y (->Cast s 1 2)))" "ClassCastException")
    ("(let [s (str 1) c (->Cast 1 2 s)] (:y c))" "ClassCastException")
    ("(let [s (str 1) c (->Cast 1 2 s)] (if (= s \"1\") 7 (:n c)))" "ClassCastException")
    ("(let [s (str 1) p (->Plain (+ 1 s) 2)] (:b p))" "ClassCastException")
    ("(let [s (str 1)] (:a (->Plain 1 (->Cast s 1 2))))" "ClassCastException")
    ("(let [s (str 1) m {:o 1 :c (->Cast s 1 2)}] (:o m))" "ClassCastException")))
(ok "a field taken apart holds what its cast made"
    (clj= (ev "(let [z (count []) c (->Cast z 1/2 2.5)] [(:x c) (:y c) (:n c)])") (ev "[0.0 0.5 2]")))
;; on the emitter's own unit, so the passes run to their fixpoint as in a build
(define (emit-to-fixpoint src)
  (let ((ctx (make-analyze-ctx "u")))
    (code-part (jolt-ce-emit ((var-deref "jolt.passes" "run-passes")
                              (jolt-ce-analyze ctx (jolt-ce-read src)) ctx
                              (jolt-deref (var-deref "jolt.op-registry" "current-unit-box")))))))
(let ((e (emit-to-fixpoint "(fn* ([a b] (let [p (->Cast a b 1)] (let [q (->Cast (:x p) (:y p) (:n p))] (+ (:x q) (:y q))))))")))
  (ok "records read under a cast are still taken apart" (not (has? e "make-jrec"))))
(let ((e (code-part (emitf "u" "(fn* ([a b] (let [m {:x (+ a 1) :y (* b 2)}] (- (:x m) (:y m)))))"))))
  (ok "a map whose values may throw is taken apart" (not (has? e "amap-slots->pmap"))))

;; Check executable bodies and run the same forms with and without the passes.
(define (compare-map-scalarization name src args expected removes-map?)
  (let ((run (string-append "(" src " " args ")"))
        (map-constructor "(amap-slots->pmap "))
    (set-optimize! #f)
    (set-direct-link-flag! #f)
    (let ((baseline (ev run))
          (ordinary (code-part (emitf "u" src))))
      (set-optimize! #t)
      (set-direct-link-flag! #t)
      (ok (string-append name ": executable constructor")
          (and (has? ordinary map-constructor)
               (eq? (not (has? (code-part (emitf "u" src)) map-constructor)) removes-map?)))
      (ok (string-append name ": equal runtime values and effects")
          (and (clj= baseline (ev expected)) (clj= baseline (ev run)))))))

(compare-map-scalarization "direct lookup"
  "(fn [x] (let [m {:k x}] (:k m)))" "7" "7" #t)
(compare-map-scalarization "adjacent aliases and keyword projections"
  "(fn [x] (let [m {:k x :other false} a m b a hit (get b :k)]
             [hit (:k m) (:other b) (:missing a)]))" "7" "[7 7 false nil]" #t)
(compare-map-scalarization "pooled literal behind an alias"
  "(fn [] (let [m {:k 7} a m] (:k a)))" "" "7" #t)
(compare-map-scalarization "nested alias preserves one allocating field"
  "(fn [x] (let [m {:k [x]}] (let [a m] [(identical? (:k a) (:k m)) (:k a)])))"
  "7" "[true [7]]" #t)
(compare-map-scalarization "effects outside the aliased map's scope"
  "(fn [x] (let [seen (atom [])]
             (swap! seen conj :before)
             [(let [m {:k x} a m] (:k a)) (swap! seen conj :after)]))"
  "7" "[7 [:before :after]]" #t)
(compare-map-scalarization "published aggregate"
  "(fn [x] (let [m {:k x} a m] [a (:k a)]))" "7" "[{:k 7} 7]" #f)
(compare-map-scalarization "observed map identity"
  "(fn [x] (let [m {:k x} a m] [(identical? m a) (:k a)]))" "7" "[true 7]" #f)
(compare-map-scalarization "shadowed value and alias"
  "(fn [x] (let [m {:k x} a m] (let [x :inner a a] [(:k a) x])))"
  "7" "[7 :inner]" #f)
(compare-map-scalarization "field read under a shadowing binder"
  "(fn [x] (let [m {:k x} a m] (let [x :inner] [(:k a) x])))"
  "7" "[7 :inner]" #f)
(compare-map-scalarization "live previous loop value"
  "(fn [x] (let [m {:k x} a m]
             (loop [cur a old nil]
               (if old [(identical? old a) (:k old) (:k cur)]
                 (recur (assoc cur :k (inc x)) cur)))))" "7" "[true 7 8]" #f)
(compare-map-scalarization "locally consumed container needs further lowering"
  "(fn [x] (let [m {:k x} a m box [a]] (:k (nth box 0))))" "7" "7" #f)
(compare-map-scalarization "retained closure"
  "(fn [x] (let [closures (let [m {:k x} a m] [(fn [] (:k a))]) f (nth closures 0)]
             [(f) (f)]))"
  "7" "[7 7]" #f)
(compare-map-scalarization "throwing unread sibling"
  "(fn [x] (let [seen (atom [])]
             (try (let [m {:k x :bad (do (swap! seen conj :field) (/ 1 0))} a m]
                    (swap! seen conj :body) (:k a))
                  (catch ArithmeticException _ [:threw @seen]))))"
  "7" "[:threw [:field]]" #f)

;; Public eval's compiler-options path shares the emitter's unit, so a
;; substitution can mark the fixpoint dirty and expose a let on the next pass.
(set-optimize! #f)
(set-direct-link-flag! #f)
(for-each
  (lambda (direct?)
    (define (eval-form src)
      (ev (format "(binding [*compiler-options* {:direct-linking ~a}] (eval (read-string ~s)))"
                  (if direct? "true" "false") src)))
    (for-each
      (lambda (alias?)
        (let ((bind (if alias? " a m" "")) (m (if alias? "a" "m")))
          (ok "a field's inner let does not capture a later read of the enclosing x"
              (clj= (ev "[9 7]")
                    (eval-form (format "((fn [x] (let [m {:k (let [x 9] x)}~a v (:k ~a)] [v x])) 7)"
                                       bind m))))
          (ok "two unpooled reads of a quoted field share one object"
              (eq? #t (eval-form (format "(let [m {:k '(1)}~a] (identical? (:k ~a) (:k ~a)))"
                                         bind m m))))
          (ok "an unused map still checks for keys that become duplicates after folding"
              (equal? "Duplicate key: :k"
                      (eval-form (format "(try (let [m {(if true :k :other) 1 :k 2}~a] :ok) (catch IllegalArgumentException e (.getMessage e)))"
                                         bind))))))
      '(#f #t))
    (ok "flattening a let initializer preserves the scope of subsequent initializers"
        (clj= (ev "[9 7]")
              (eval-form "((fn [x] (let [v (let [x 9] x) outer x] [v outer])) 7)")))
    (ok "a keyword projection still checks a discarded map literal for duplicate keys"
        (equal? "Duplicate key: :k"
                (eval-form "(try (:k {(if true :k :other) 1 :k 2}) (catch IllegalArgumentException e (.getMessage e)))")))
    (ok "a discarded sibling map still checks for duplicate keys"
        (equal? "Duplicate key: :k"
                (eval-form "(try (:value {:value 1 :unused {(if true :k :other) 1 :k 2}}) (catch IllegalArgumentException e (.getMessage e)))"))))
  '(#f #t))
(set-optimize! #t)
(set-direct-link-flag! #t)

(let ((set-debug-locals! (var-deref "jolt.backend-scheme" "set-debug-locals!")))
  (set-debug-locals! #t)
  (ok "instrumented locals keep even a projection-only aliased map"
      (has? (code-part (emitf "u" "(fn [x] (let [m {:k x} a m] (:k a)))")) "(amap-slots->pmap "))
  (set-debug-locals! #f))

;; Lexical facts describe occurrences in a particular IR revision. Scheme
;; paths below use symbols for the IR's keyword keys and integers for indices.
(define facts-unit ((var-deref "jolt.passes.types" "new-unit")))
(define body-facts (var-deref "jolt.passes.facts" "body-facts"))
(define binding-at (var-deref "jolt.passes.facts" "binding-at"))
(define origins-at (var-deref "jolt.passes.facts" "origins-at"))
(define (fact-kw name) (keyword #f (symbol->string name)))
(define (ir-path steps)
  (apply jolt-vector (map (lambda (s) (if (symbol? s) (fact-kw s) s)) steps)))
(define (ir-at ir steps)
  (fold-left (lambda (x s)
               (if (symbol? s) (jolt-get x (fact-kw s) jolt-nil) (jolt-nth x s)))
             ir steps))
(define (fact-ir src) (jolt-ce-analyze (make-analyze-ctx "u") (jolt-ce-read src)))
(define (facts-for src) (body-facts facts-unit (fact-ir src)))
(define (binds? facts use binder)
  (clj= (binding-at facts (ir-path use)) (ir-path binder)))
(define (origin? facts use kind . path)
  (let* ((base (jolt-hash-map (fact-kw 'kind) (fact-kw kind)))
         (entry (if (eq? kind 'unknown)
                    base
                    (jolt-assoc base (fact-kw (if (eq? kind 'argument) 'binding 'site))
                                (ir-path path)))))
    (clj= (origins-at facts (ir-path use)) (jolt-hash-set entry))))

(let ((f (facts-for "(fn* ([^double x ^long y z] (let* [a x b y c z] [a b c])))")))
  (ok "numeric entry coercions give aliases an unknown origin"
      (and (origin? f '(arities 0 body body items 0) 'unknown)
           (origin? f '(arities 0 body body items 1) 'unknown)))
  (ok "the adjacent uncoerced alias still has its incoming origin"
      (origin? f '(arities 0 body body items 2) 'argument 'arities 0 'params 2)))

(let ((f (facts-for "(fn* ([x] (let* [outer x x [x] alias x alias2 alias] [outer x alias2])))")))
  (ok "a shadowing let initializer sees the outer parameter"
      (binds? f '(arities 0 body bindings 1 1 items 0) '(arities 0 params 0)))
  (ok "after shadowing, the same name resolves to the new binding"
      (binds? f '(arities 0 body body items 1) '(arities 0 body bindings 1 0)))
  (ok "a direct alias initializer resolves its original binding"
      (binds? f '(arities 0 body bindings 2 1) '(arities 0 body bindings 1 0)))
  (ok "the use still resolves to the last alias's own lexical binder"
      (binds? f '(arities 0 body body items 2) '(arities 0 body bindings 3 0)))
  (ok "an alias of a parameter has the caller-supplied origin"
      (origin? f '(arities 0 body body items 0) 'argument 'arities 0 'params 0))
  (ok "an alias chain retains the original execution-time constructor"
      (origin? f '(arities 0 body body items 2) 'allocation 'arities 0 'body 'bindings 1 1)))

(let* ((outer (fact-ir "(let* [x 1] (let* [x x] x))"))
       (inner (ir-at outer '(body)))
       (use (ir-at inner '(bindings 0 1)))
       (shared (jolt-assoc outer (fact-kw 'body) (jolt-assoc inner (fact-kw 'body) use)))
       (f (body-facts facts-unit shared)))
  (ok "one shared local node resolves independently in two lexical scopes"
      (and (eq? use (ir-at shared '(body body)))
           (binds? f '(body bindings 0 1) '(bindings 0 0))
           (binds? f '(body body) '(body bindings 0 0)))))

(let ((f (facts-for "(letfn [(a [] [a b]) (b [] a)] [a b])")))
  (ok "letfn binds a later sibling in an earlier closure"
      (binds? f '(bindings 0 1 arities 0 body items 1) '(bindings 1 0)))
  (ok "letfn binds an earlier sibling in a later closure"
      (binds? f '(bindings 1 1 arities 0 body) '(bindings 0 0)))
  (ok "the function self name shadows its letfn binder inside the function"
      (binds? f '(bindings 0 1 arities 0 body items 0) '(bindings 0 1 name)))
  (ok "the earlier closure sees the later sibling's constructor origin"
      (origin? f '(bindings 0 1 arities 0 body items 1) 'allocation 'bindings 1 1)))

(let ((f (facts-for "(fn* self ([self] self) ([x y & more] [self x y more]))")))
  (ok "a parameter can shadow the fn self name in just its own arity"
      (binds? f '(arities 0 body) '(arities 0 params 0)))
  (ok "the fn self binder is visible in the second arity"
      (binds? f '(arities 1 body items 0) '(name)))
  (ok "rest has its own formal and an incoming origin"
      (and (binds? f '(arities 1 body items 3) '(arities 1 rest))
           (origin? f '(arities 1 body items 3) 'argument 'arities 1 'rest))))

(let ((f (facts-for "(let* [e [:outer]] (try e (catch Throwable e e) (finally e)))")))
  (ok "the source catch binding receives the exception from the IR catch binder"
      (binds? f '(body catch-body bindings 0 1) '(body catch-sym)))
  (ok "the catch name shadows the outer local only in the handler"
      (and (binds? f '(body catch-body body) '(body catch-body bindings 0 0))
           (binds? f '(body body) '(bindings 0 0))
           (binds? f '(body finally) '(bindings 0 0))
           (origin? f '(body catch-body body) 'unknown))))

(let* ((ir (fact-ir "(fn* ([x] (let* [a [x] b [x] c [[1] :k] q '(x) r (identity x)] [a b c q r])))"))
       (b '(arities 0 body))
       (let-ir (ir-at ir b))
       (alloc (ir-at let-ir '(bindings 0 1)))
       ;; The two constructor occurrences now use the same map object.
       (bindings (ir-at let-ir '(bindings)))
       (shared (jolt-assoc let-ir (fact-kw 'bindings)
                 (jolt-assoc bindings 1 (jolt-vector "b" alloc))))
       (original (body-facts facts-unit ir))
       (f (body-facts facts-unit shared)))
  (ok "equal constructor syntax yields two distinct origin paths"
      (and (origin? original '(arities 0 body body items 0) 'allocation 'arities 0 'body 'bindings 0 1)
           (origin? original '(arities 0 body body items 1) 'allocation 'arities 0 'body 'bindings 1 1)))
  (ok "even the same constructor node object has distinct occurrences"
      (and (eq? (ir-at shared '(bindings 0 1)) (ir-at shared '(bindings 1 1)))
           (origin? f '(body items 0) 'allocation 'bindings 0 1)
           (origin? f '(body items 1) 'allocation 'bindings 1 1)))
  (ok "constant collection and quoted data have potentially shared literal origins"
      (and (origin? f '(body items 2) 'literal 'bindings 2 1)
           (origin? f '(body items 3) 'literal 'bindings 3 1)))
  (ok "an opaque invoke and a binding outside the requested root have unknown origins"
      (and (origin? f '(body items 4) 'unknown)
           (origin? f '(bindings 0 1 items 0) 'unknown)
           (jolt-nil? (binding-at f (ir-path '(bindings 0 1 items 0)))))))

(let* ((src "(fn* ([x] (loop* [i 0 prev nil] (let* [obj [x] alias obj] (if (= i 0) (recur 1 alias) [(= alias prev) (identical? alias prev)])))))")
       (f (facts-for src)))
  (ok "a loop body's alias carries its constructor site onto the backedge"
      (origin? f '(arities 0 body body body then args 1) 'allocation 'arities 0 'body 'body 'bindings 0 1))
  (ok "the outer fn parameter remains incoming across an inner loop's recur"
      (origin? f '(arities 0 body body bindings 0 1 items 0) 'argument 'arities 0 'params 0))
  (ok "a loop-carried local might have been rebound by recur"
      (and (binds? f '(arities 0 body body body else items 0 args 1) '(arities 0 body bindings 1 0))
           (origin? f '(arities 0 body body body else items 0 args 1) 'unknown)))
  (ok "two evaluations of one loop site produce equal objects with distinct identities"
      (equal? (seq->list (ev (string-append "(" src " 7)"))) '(#t #f))))
(let ((f (facts-for "(fn* ([x] (let* [alias x] (if x alias (recur [x])))))")))
  (ok "aliases of a fn parameter can see a value rebound by fn recur"
      (origin? f '(arities 0 body body then) 'unknown)))
(let ((f (facts-for "(fn* ([x] (loop* [x [x] y x] y)))")))
  (ok "loop initializers have sequential scope and see first-entry values"
      (and (binds? f '(arities 0 body bindings 0 1 items 0) '(arities 0 params 0))
           (origin? f '(arities 0 body bindings 1 1) 'allocation 'arities 0 'body 'bindings 0 1))))
(let ((f (facts-for "(fn* ([x] {x x}))")))
  (ok "a map key and value are separate child occurrences"
      (and (binds? f '(arities 0 body pairs 0 0) '(arities 0 params 0))
           (binds? f '(arities 0 body pairs 0 1) '(arities 0 params 0)))))

(ev "(def facts-copy (fn* ([p] [p p])))")
(let* ((ctx (make-analyze-ctx "u"))
       (before (jolt-ce-analyze ctx (jolt-ce-read "(fn* ([x] (let* [a [x]] (facts-copy a))))")))
       (original (body-facts facts-unit before))
       (after (jolt-ce-run-passes before ctx))
       (rewritten (body-facts facts-unit after))
       (other (body-facts ((var-deref "jolt.passes.types" "new-unit")) after)))
  (ok "the same body revision hits the unit's fact cache"
      (eq? rewritten (body-facts facts-unit after)))
  (ok "different compilation units compute separate snapshots" (not (eq? rewritten other)))
  (ok "the pass pipeline splices the call"
      (not (has? (code-part (jolt-ce-emit after)) "facts-copy")))
  (ok "recomputing after a splice finds both substituted uses in caller scope"
      (and (origin? original '(arities 0 body body) 'unknown)
           (binds? original '(arities 0 body body args 0) '(arities 0 body bindings 0 0))
           (binds? rewritten '(arities 0 body body items 0) '(arities 0 body bindings 0 0))
           (binds? rewritten '(arities 0 body body items 1) '(arities 0 body bindings 0 0))
           (origin? rewritten '(arities 0 body body items 1) 'allocation 'arities 0 'body 'bindings 0 1)))
  (let* ((opaque (jolt-hash-map (fact-kw 'op) (fact-kw 'future-op)))
         (mixed (jolt-hash-map (fact-kw 'op) (fact-kw 'vector)
                               (fact-kw 'items) (jolt-vector after opaque)))
         (f (body-facts facts-unit mixed)))
    (ok "an unrecognized IR op discards partial facts"
        (and (origin? f '(items 1) 'unknown)
             (origin? f '(items 0 arities 0 body body items 1) 'unknown)))))

(let* ((leaf (fact-ir "1"))
       (deep (let loop ((n 200) (ir leaf))
               (if (zero? n) ir
                   (loop (- n 1) (jolt-hash-map (fact-kw 'op) (fact-kw 'vector)
                                                (fact-kw 'items) (jolt-vector ir))))))
       (node (jolt-hash-map (fact-kw 'op) (fact-kw 'vector)
                            (fact-kw 'items) (jolt-vector leaf deep))))
  (ok "an exhausted analysis budget discards even the prefix's facts"
      (origin? (body-facts facts-unit node) '(items 0) 'unknown)))

(define projection-at (var-deref "jolt.passes.facts" "projection-at"))
(define contained-at (var-deref "jolt.passes.facts" "contained-at"))
(define captures-at (var-deref "jolt.passes.facts" "captures-at"))
(define confined? (var-deref "jolt.passes.facts" "confined?"))
(define may-publish? (var-deref "jolt.passes.facts" "may-publish?"))
(define observations-at (var-deref "jolt.passes.facts" "observations-at"))
(define (in-body . path) (ir-path (append '(arities 0 body) path)))
(define map-site (in-body 'bindings 0 1))
(define box-site (in-body 'bindings 1 1))
(define ret-site (in-body 'body))
(define (fact-get facts key) (jolt-get facts (fact-kw key) jolt-nil))
(define (projects? f path present? from)
  (let ((p (projection-at f path)))
    (and (not (jolt-nil? p))
         (eq? (fact-get p 'present?) present?)
         (clj= (fact-get p 'origins) (origins-at f from)))))

(let ((f (facts-for "(fn [x] (loop* [m {:k x} saved m] (identical? m saved)))")))
  (ok "identity observed through a loop slot reaches its confined initializer"
      (and (confined? f map-site)
           (clj= (observations-at f map-site) (jolt-hash-set (fact-kw 'identity))))))
(let ((f (facts-for "(fn [x] (loop* [m {:k x} saved m] (class saved)))")))
  (ok "class through a loop slot retains its representation and opaque observations"
      (clj= (observations-at f map-site)
            (jolt-hash-set (fact-kw 'representation) (fact-kw 'unknown)))))

(let ((f (facts-for "(fn [x] (let [m {:k x} box [m]] (:k (nth box 0))))")))
  (ok "nested projections forward only the selected field"
      (and (projects? f (in-body 'body 'args 0) #t map-site)
           (projects? f ret-site #t (in-body 'bindings 0 1 'pairs 0 1))))
  (ok "projecting through both containers confines both allocations"
      (and (confined? f map-site) (confined? f box-site)
           (may-publish? f (in-body 'bindings 0 1 'pairs 0 1))
           (clj= (contained-at f box-site) (origins-at f map-site)))))

(let* ((prefix "(fn [x] (let [m {:k x} alias m box [alias]] ")
       (local (facts-for (string-append prefix "(:k (nth box 0))))")))
       (published (facts-for (string-append prefix "box))")))
       (box (in-body 'bindings 2 1)))
  (ok "returning the same container publishes its aliased map"
      (and (confined? local map-site) (confined? local box)
           (may-publish? published map-site) (may-publish? published box))))

(for-each
 (lambda (tail)
   (let ((f (facts-for (string-append "(fn [x sink] (let [m {:k x} box [[m] [m]] other [x]] " tail "))"))))
     (ok (string-append "shared child publishes transitively via " tail)
         (and (not (confined? f map-site)) (not (confined? f box-site))
              (confined? f (in-body 'bindings 2 1))))))
 '("box" "(reset! sink box)" "(set! *print-length* box)" "(throw box)"
   "(try (throw box) (catch Throwable e nil))"))

(let ((f (facts-for "(fn [x callback] (let [field [x] m {:k field} box [m]] (callback (:k (nth box 0)))))")))
  (ok "passing only a projected child to an opaque callback confines its holders"
      (and (not (confined? f (in-body 'bindings 0 1)))
           (confined? f (in-body 'bindings 1 1))
           (confined? f (in-body 'bindings 2 1)))))

(let ((f (facts-for "(fn [x i] (let [m {:k x} box [m] other [x]] (nth box i)))")))
  (ok "unknown indexing conservatively exposes possible children and leaves unrelated sites local"
      (and (jolt-nil? (projection-at f ret-site))
           (not (confined? f map-site)) (not (confined? f box-site))
           (confined? f (in-body 'bindings 2 1)))))

(let ((f (facts-for "(fn [x] (let [m {:k x} box [m]] (identical? m (nth box 0))))")))
  (ok "local identity is observable even while both objects are confined"
      (and (confined? f map-site) (confined? f box-site)
           (clj= (observations-at f map-site) (jolt-hash-set (fact-kw 'identity)))
           (clj= (observations-at f box-site) (jolt-hash-set)))))

(let ((f (facts-for "(fn [x] (let [m (jolt.host/load-time-value (let [t [(rand)]] t))] (:k m)))"))
      (value '(arities 0 body bindings 0 1)))
  (ok "a load-time value is one object, which every run of the body reads"
      (apply origin? f value 'literal value))
  (ok "...so what its expression builds is never the body's own"
      (may-publish? f (in-body 'bindings 0 1 'expr 'bindings 0 1))))

(let ((f (facts-for "(fn [x] (let [m {:k x}] (class m)))")))
  (ok "representation and opaque uses are reported separately"
      (and (not (confined? f map-site))
           (clj= (observations-at f map-site)
                 (jolt-hash-set (fact-kw 'representation) (fact-kw 'unknown))))))

(let ((f (facts-for "(fn [x] (let [m {:a nil :b false :c (x)} v [nil false (x)]] [(get m :a x) (:b m x) (:c m) (nth v 0 x) (nth v 1) (nth v 2) (:z m x)]))")))
  (ok "nil, false, and unknown values preserve literal key and slot presence"
      (and (projects? f (in-body 'body 'items 0) #t (in-body 'bindings 0 1 'pairs 0 1))
           (projects? f (in-body 'body 'items 1) #t (in-body 'bindings 0 1 'pairs 1 1))
           (projects? f (in-body 'body 'items 2) #t (in-body 'bindings 0 1 'pairs 2 1))
           (projects? f (in-body 'body 'items 3) #t (in-body 'bindings 1 1 'items 0))
           (projects? f (in-body 'body 'items 4) #t (in-body 'bindings 1 1 'items 1))
           (projects? f (in-body 'body 'items 5) #t (in-body 'bindings 1 1 'items 2))
           (projects? f (in-body 'body 'items 6) #f (in-body 'body 'items 6 'args 1)))))

(let ((f (facts-for "(fn [x] (let [key [x] val [x] m {key val} members #{key val}] [m members]))")))
  (ok "maps retain both keys and values and sets retain members"
      (let ((children (jolt-conj2 (origins-at f map-site)
                                  (jolt-first (origins-at f box-site)))))
        (and (clj= (contained-at f (in-body 'bindings 2 1)) children)
             (clj= (contained-at f (in-body 'bindings 3 1)) children)))))
(let ((f (facts-for "(fn [] (get #{false} false :missing))")))
  (ok "set lookup forwards the stored member"
      (projects? f (in-body) #t (in-body 'args 0 'items 0))))

(let* ((f (facts-for "(fn [x] (let [m {:k x} f (fn [m] (fn [] m)) g (fn [] (fn [] m))] g))"))
       (g (captures-at f (in-body 'bindings 2 1)))
       (capture (jolt-get g "m" jolt-nil)))
  (ok "nested capture follows lexical shadowing and returning a closure publishes its capture"
      (and (clj= (captures-at f box-site) (jolt-hash-map))
           (clj= (fact-get capture 'binding) (in-body 'bindings 0 0))
           (clj= (fact-get capture 'origins) (origins-at f map-site))
           (not (confined? f map-site)))))

(ev "(def facts-make-fn (fn* ([p q] (fn* ([] [p q])))))")
(let* ((ctx (make-analyze-ctx "u"))
       (ir (jolt-ce-analyze ctx (jolt-ce-read "(fn [x] (let [m {:k x}] (facts-make-fn m false)))")))
       (spliced (jolt-ce-run-passes ir ctx))
       (closure (ir-at spliced '(arities 0 body body)))
       (captures (captures-at (body-facts facts-unit spliced) ret-site)))
  (ok "spliced image metadata retains a renamed live binding and carries false as data"
      (and (clj= (fact-get closure 'free-names) (jolt-vector "p" "q"))
           (clj= (fact-get closure 'live-names) (jolt-vector "m" (jolt-vector #f)))
           (clj= (fact-get (jolt-get captures "m" jolt-nil) 'binding) (in-body 'bindings 0 0))
           (= 1 (jolt-count captures)))))

(let ((f (facts-for "(fn [x] (let [m {:k x} f (fn [] m) a f] (:k (a))))")))
  (ok "a proven local zero-arg invocation forwards its capture without publication"
      (and (confined? f map-site) (confined? f box-site)
           (projects? f ret-site #t (in-body 'bindings 0 1 'pairs 0 1)))))
(let ((f (facts-for "(fn [x] (let [m {:k x}] ((fn [] (throw m)))))")))
  (ok "an immediately invoked closure can still publish a capture through its effects"
      (not (confined? f map-site))))

(let* ((f (facts-for "(fn [x] (let [field [x] m {:k field} f (^:once fn* [] (let [box [m]] (:k (nth box 0) :missing)))] (f)))"))
       (once-site (in-body 'bindings 2 1))
       (capture (jolt-get (captures-at f once-site) "m" jolt-nil))
       (read-site (in-body 'bindings 2 1 'arities 0 'body 'bindings 0 1 'items 0))
       (lookup-site (in-body 'bindings 2 1 'arities 0 'body 'body))
       (receiver-site (in-body 'bindings 2 1 'arities 0 'body 'body 'args 0)))
  (ok "a once closure keeps the lexical binder and possible first-call value"
      (and (clj= (fact-get capture 'binding) (in-body 'bindings 1 0))
           (clj= (binding-at f read-site) (in-body 'bindings 1 0))
           (clj= (fact-get capture 'origins) (origins-at f box-site))
           (jolt-contains? (origins-at f read-site) (jolt-hash-map (fact-kw 'kind) (fact-kw 'unknown)))
           (jolt-contains? (origins-at f read-site) (jolt-first (origins-at f box-site)))))
  (ok "a cleared capture invalidates derived field proofs and may still publish its child"
      (and (projects? f receiver-site #t read-site)
           (jolt-nil? (projection-at f lookup-site))
           (origin? f '(arities 0 body body) 'unknown)
           (may-publish? f map-site))))

(ok "a once closure retried after throwing reads the cleared capture"
    (clj= (ev "(let [m {:k [1]} f (^:once fn* [fail?] (let [v (:k m :missing)] (if fail? (throw (ex-info \"retry\" {})) v)))] [(try (f true) (catch Throwable e :threw)) (f false)])")
          (jolt-vector (fact-kw 'threw) (fact-kw 'missing))))

(for-each
  (lambda (hint)
    (let* ((f (facts-for (string-append "(fn [x] ((fn* ^" hint " [] x)))")))
           (read (in-body 'fn 'arities 0 'body))
           (returns (origins-at f (in-body))))
      (ok (string-append "^" hint " closure return may preserve or replace the captured argument")
          (and (origin? f '(arities 0 body fn arities 0 body) 'argument 'arities 0 'params 0)
               (jolt-contains? returns (jolt-first (origins-at f read)))
               (jolt-contains? returns (jolt-hash-map (fact-kw 'kind) (fact-kw 'unknown)))
               (may-publish? f read)))))
  '("double" "long"))
(let* ((source "(fn [v] (let [m {:k v}] (try ((fn* ^double [] m)) (catch Throwable e (ex-message e)))))")
       (f (facts-for source)))
  (ok "a caught return coercion can report the map's runtime representation"
      (and (jolt-contains? (observations-at f map-site) (fact-kw 'representation))
           (has? (ev (string-append "(" source " 1)")) "PersistentArrayMap"))))
(let* ((body (fact-ir "(fn [x] (let [m {:k x}] (try ((fn* ^double [] m)) nil (catch Throwable e e))))"))
       (unit ((var-deref "jolt.passes.types" "new-unit")))
       (plain (body-facts unit body)))
  ((var-deref "clojure.core" "reset!") (fact-get unit 'debug-locals?) #t)
  (let ((debug (body-facts unit body)))
    (ok "a returned debug exception may retain the map even if the normal cast result is discarded"
        (and (confined? plain map-site) (may-publish? debug map-site)
             (not (confined? debug map-site))))))
(let ((d (ev "((fn [x] ((fn* ^double [] x))) 1)"))
      (n (ev "((fn [x] ((fn* ^long [] x))) 18446744073709551616N)")))
  (ok "fixed-arity return coercion widens to double and wraps long"
      (and (flonum? d) (= d 1.0) (fixnum? n) (= n 0))))

;; A positional record constructor stores its arguments, so its fields are
;; contained values for escape purposes.
(ev "(defrecord FactRecord [a b])")
((var-deref "jolt.passes.types" "set-record-shapes!") facts-unit (chez-record-shapes-map))
(let* ((f (facts-for "(fn [a b] (get (FactRecord. a b) :a :missing))"))
       (first-arg (in-body 'args 0 'args 0)))
  (ok "a positional record retains both field arguments"
      (clj= (contained-at f (in-body 'args 0))
            (jolt-hash-set (jolt-first (origins-at f first-arg))
                           (jolt-first (origins-at f (in-body 'args 0 'args 1)))))))
(let ((f (facts-for "(fn [x sink] (let [m {:k x} r (FactRecord. m false)] (sink r) (:a r)))")))
  (ok "record fields exposed to mutation have no unconditional proof"
      (and (jolt-nil? (projection-at f (in-body 'body 'ret)))
           (not (confined? f map-site)) (not (confined? f box-site)))))

(define call-summary-at (var-deref "jolt.passes.facts" "call-summary-at"))
(define (argument-effects summary i)
  (jolt-nth (fact-get summary 'arguments) i))
(define (effects? summary i . effects)
  (clj= (argument-effects summary i) (apply jolt-hash-set (map fact-kw effects))))

(let* ((source "(fn [x] (let [m {:k x} read-k (fn [a] (:k a))] (read-k m)))")
       (f (facts-for source)))
  (ok "a fixed-arity helper reads the caller's map and returns just its field"
      (and (confined? f map-site)
           (effects? (call-summary-at f ret-site) 0 'read)
           (origin? f '(arities 0 body body) 'argument 'arities 0 'params 0)
           (clj= (ev (string-append "(" source " 42)")) 42))))

;; The same request lookup shape that Ring uses for path-info with a URI fallback.
(let* ((source "(fn [path uri] (let [request {:path-info path :uri uri}] (letfn [(path-for [r] (or (:path-info r) (:uri r)))] (path-for request))))")
       (f (facts-for source))
       (call (in-body 'body 'body)))
  (ok "a closed request helper reads both fields without exposing the request"
      (and (confined? f map-site) (effects? (call-summary-at f call) 0 'read)
           (equal? (ev (string-append "(" source " nil \"/fallback\")")) "/fallback")
           (equal? (ev (string-append "(" source " \"/path\" \"/fallback\")")) "/path"))))

(let* ((f (facts-for "(fn [x] (let [m {:k x} pass (fn [a] a) r (pass m)] (:k r)))"))
       (call (in-body 'bindings 2 1)))
  (ok "returning an argument forwards its original alias"
      (and (confined? f map-site) (effects? (call-summary-at f call) 0 'return-alias)
           (clj= (origins-at f call) (origins-at f map-site)))))

(for-each
  (lambda (pack read-out)
    (let* ((prefix (string-append "(fn [x] (let [m {:k x} pack " pack " r (pack m)] "))
           (inside (facts-for (string-append prefix read-out "))")))
           (outside (facts-for (string-append prefix "r))")))
           (call (in-body 'bindings 2 1)))
      (ok (string-append "the result retains its argument until it escapes: " pack)
          (and (effects? (call-summary-at inside call) 0 'return-contains)
               (confined? inside map-site) (may-publish? outside map-site)))))
  '("(fn [a] [a])" "(fn [a] (fn [] a))")
  '("(:k (nth r 0))" "(:k (r))"))

(ev "(def call-summary-sink (atom nil))")
(let* ((prefix "(fn [x] (let [m {:k x} pack (fn [a] (fn [] (reset! call-summary-sink a))) run (pack m)] ")
       (discarded (facts-for (string-append prefix "nil))")))
       (returned (facts-for (string-append prefix "run))")))
       (called (facts-for (string-append prefix "(do (run) nil)))")))
       (call (in-body 'bindings 2 1)))
  (ok "a returned closure's publication stays latent until it is called or escapes"
      (and (effects? (call-summary-at discarded call) 0 'return-contains)
           (confined? discarded map-site)
           (may-publish? returned map-site) (may-publish? called map-site))))

(let* ((f (facts-for "(fn [x] (let [m {:k x} helper (fn ([a] (:k a)) ([a b] [a b]))] (do (helper m) (helper m x) nil)))"))
       (one (call-summary-at f (in-body 'body 'statements 0)))
       (two (call-summary-at f (in-body 'body 'statements 1))))
  (ok "one closure has independent fixed-arity summaries"
      (and (confined? f map-site)
           (= (fact-get one 'arity) 1) (effects? one 0 'read)
           (= (fact-get two 'arity) 2) (effects? two 0 'return-contains)
           (effects? two 1 'return-contains))))

(let* ((source "(fn [x] (let [m {:k x} same? (fn [a b] (identical? a b))] (same? m m)))")
       (f (facts-for source))
       (s (call-summary-at f ret-site)))
  (ok "identity observations cross the call without publishing either argument"
      (and (confined? f map-site) (effects? s 0 'identity) (effects? s 1 'identity)
           (clj= (observations-at f map-site) (jolt-hash-set (fact-kw 'identity)))
           (eq? #t (ev (string-append "(" source " 1)"))))))

(ev "(defprotocol CallSummaryProtocol (call-summary-step [receiver a]))")
(for-each
  (lambda (action)
    (let* ((f (facts-for (string-append "(fn [x cb] (let [m {:k x} helper (fn [a] "
                                       action ")] (do (helper m) nil)))")))
           (summary (call-summary-at f (in-body 'body 'statements 0))))
      (ok (string-append "an argument can escape during " action)
          (and (may-publish? f map-site)
               (jolt-contains? (argument-effects summary 0) (fact-kw 'publish))
               (jolt-contains? (argument-effects summary 0) (fact-kw 'unknown))))))
  '("(reset! call-summary-sink a)" "(.toString a)" "(cb a)" "(call-summary-step cb a)"
    "(throw a)" "(class a)" "((jolt.ffi/__cfn \"puts\" [:string] :int) a)"))

(let* ((f (facts-for "(fn [x cb] (let [field [x] m {:k field} helper (fn [a] (cb (:k a)))] (helper m)))"))
       (field (in-body 'bindings 0 1))
       (map (in-body 'bindings 1 1)))
  (ok "an opaque callback can publish a field while the helper's map stays confined"
      (and (confined? f map) (may-publish? f field)
           (effects? (call-summary-at f ret-site) 0 'read))))

(ev "(deftype CallSummaryLookup [value] clojure.lang.ILookup (valAt [this k] (reset! call-summary-sink this) value) (valAt [this k d] (reset! call-summary-sink this) value))")
(let* ((source "(fn [receiver] (let [lookup (fn [a] (:k a))] (lookup receiver)))")
       (f (facts-for source)))
  (ok "a literal-key helper cannot assume how a custom receiver looks up a key"
      (and (effects? (call-summary-at f ret-site) 0 'publish 'unknown)
           (eq? #t (ev (string-append "(let [custom (CallSummaryLookup. :found)] "
                                      "(and (= :found (" source " custom)) "
                                      "(identical? custom @call-summary-sink)))"))))))

(let* ((source "(fn [x] (let [m {:k x} fail (fn [a] (throw (ex-info \"stop\" {:value a})))] (try (fail m) (catch Throwable e (:value (ex-data e))))))")
       (f (facts-for source)))
  (ok "an argument can reach the caller through a thrown exception"
      (and (may-publish? f map-site)
           (clj= (ev (string-append "(" source " 7)")) (ev "{:k 7}")))))

(let ((f (facts-for "(fn [x] (let [m {:k x} inspect (fn [a] (class a))] (inspect m)))")))
  (ok "a representation observer is carried through its helper"
      (jolt-contains? (argument-effects (call-summary-at f ret-site) 0)
                      (fact-kw 'representation))))

(let* ((f (facts-for "(fn [x cb] (let [m {:k x}] (letfn [(apply1 [f a] (f a)) (read-k [a] (:k a))] [(apply1 read-k m) (apply1 cb m)])))"))
       (inside (in-body 'body 'body 'items 0))
       (opaque (in-body 'body 'body 'items 1)))
  (ok "higher-order dispatch uses the supplied closure, with an opaque fallback"
      (and (effects? (call-summary-at f inside) 1 'read)
           (effects? (call-summary-at f opaque) 1 'publish 'unknown)
           (may-publish? f map-site))))

(for-each
  (lambda (helper)
    (let* ((f (facts-for (string-append "(fn [x] (let [m {:k x} helper " helper "] (helper m true)))")))
           (summary (call-summary-at f ret-site)))
      (ok "a recursive transfer is conservative"
          (and (may-publish? f map-site)
               (jolt-contains? (argument-effects summary 0) (fact-kw 'unknown))))))
  '("(fn self [a again?] (if again? (self a false) (:k a)))"
    "(fn [a again?] (if again? (recur a false) (:k a)))"))

(let* ((f (facts-for "(fn [x] (let [m {:k x}] (letfn [(a [v] (b v)) (b [v] (a v))] (a m))))")))
  (ok "a mutually recursive cycle does not yield confinement"
      (and (may-publish? f map-site)
           (jolt-contains? (argument-effects (call-summary-at f (in-body 'body 'body)) 0)
                           (fact-kw 'unknown)))))

(let* ((f (facts-for "(fn [x] (let [m {:k x} helper (fn [a] a)] (helper m x)))"))
       (summary (call-summary-at f ret-site)))
  (ok "unsupported arities use the conservative path"
      (and (eq? #f (fact-get summary 'resolved?)) (may-publish? f map-site))))

(set-optimize! #f)
(set-direct-link-flag! #f)

(define reducer-confinement-at (var-deref "jolt.passes.facts" "reducer-confinement-at"))
(define opaque-accumulator-frames (fact-kw 'opaque-accumulator-frames))
(define (reducer-call step seed source)
  (string-append "(reduce-kv " step " " seed " " source ")"))
(define plain-reducer "(fn [a k v] (assoc a k v))")
(define (reducer-facts source path)
  (let* ((ctx (make-analyze-ctx "u"))
         (ir (jolt-ce-run-passes (jolt-ce-analyze ctx (jolt-ce-read source)) ctx)))
    (reducer-confinement-at facts-unit ir path opaque-accumulator-frames)))
(define (guarded-reducer? proof)
  (let ((guard (fact-get proof 'guard)))
    (and (clj= (fact-get proof 'driver) (fact-kw 'native-map-reduce-kv))
         (equal? (fact-get guard 'predicate) "pmap?")
         (clj= (fact-get guard 'argument) 2))))

(define named-params
  "(fn [opts sym->kw] (reduce-kv (fn [m k v] (assoc m (sym->kw k) v)) {} (:params opts)))")
(define request-headers
  "(fn [request replace-newline] (reduce-kv (fn [m k v] (assoc m k (replace-newline v))) {} (:headers request)))")

;; Code generation happens after the analysis and can use another profile.
;; Compile the same emitted Scheme with and without named inspector locals.
(define (compile-with-inspector emitted inspector?)
  (let-values (((out bytes) (open-bytevector-output-port)))
    (parameterize ((optimize-level 2)
                   (generate-inspector-information inspector?)
                   (generate-procedure-source-information inspector?))
      (call-with-port (open-input-string emitted) (lambda (in) (compile-port in out))))
    (call-with-port (open-bytevector-input-port (bytes)) load-compiled-from-port)))

(jolt-load-string (call-with-input-file "stdlib/jolt/debug.clj" get-string-all))
(define reducer-frame-acc
  (ev "(fn [t] (some #(get (:locals %) 'acc) (jolt.debug/frames t)))"))
(define (raw-frame-value? t matches?)
  (exists (lambda (frame)
            (let loop ((i 0))
              (and (< i (frame 'length))
                   (or (matches? (((frame 'ref i) 'ref) 'value))
                       (loop (+ i 1))))))
          (sa-continuation-frames (car (jolt-thrown-cont t)))))

(for-each
  (lambda (enabled)
    (set-optimize! enabled)
    (set-direct-link-flag! enabled)
    (let* ((src "(defn inspecting-alias [x f]
                   (let [m {:observed x} alias m retained (f)]
                     [retained (:observed alias)]))")
           (emitted (emitf "u" src))
           (payload (jolt-vector 7))
           (callback (ev "(fn [] (try (throw (ex-info \"snapshot\" {})) (catch Throwable t t)))")))
      (compile-with-inspector emitted #f)
      (let* ((answer (jolt-invoke (var-deref "u" "inspecting-alias") payload callback))
             (thrown (jolt-nth answer 0)))
        (ok "a throwable retained by an opaque callback sees the aliased map in raw frames"
            (and (has? (code-part emitted) "(amap-slots->pmap ")
                 (eq? payload (jolt-nth answer 1))
                 (raw-frame-value? thrown (lambda (v)
                                            (and (pmap? v)
                                                 (eq? payload (jolt-get v (fact-kw 'observed)))))))))))
  '(#f #t))

(for-each
  (lambda (enabled)
    (set-optimize! enabled)
    (set-direct-link-flag! enabled)
    (let ((proof (reducer-facts named-params (in-body))))
      (ok "HoneySQL's named parameter reducer needs the native map guard"
          (and (guarded-reducer? proof)
               (clj= (fact-get proof 'step) (in-body 'args 0 'arities 0 'body))
               (clj= (ev (string-append "(" named-params " {:params {'p 2}} keyword)"))
                     (ev "{:p 2}")))))
    (ok "Pedestal's header reducer keeps its capture and guards the lookup result"
        (and (guarded-reducer? (reducer-facts request-headers (in-body)))
             (clj= (ev (string-append "(" request-headers " {:headers {\"accept\" \"x\\ny\"}}"
                                      " #(clojure.string/replace % \"\\n\" \",\"))"))
                   (ev "{\"accept\" \"x,y\"}"))))
    (let* ((proof (reducer-facts "(fn [x] (let [source {:z x}] (reduce-kv (fn [a k v] (assoc a (let [a k] a) v)) {} source)))"
                                 (in-body 'body)))
           (code (code-part (emitf "u" named-params))))
      (ok "a literal-map alias needs no guard and a shadowed name is independent"
          (and (clj= (fact-get proof 'driver) (fact-kw 'native-map-reduce-kv))
               (jolt-nil? (fact-get proof 'guard))))
      (ok "the query leaves the public driver and assoc in executable code"
          (and (has? code "jolt-reduce-kv") (has? code "jolt-assoc3"))))
    ;; This closed fixture binds the transform to the core keyword operation
    ;; and uses only builtin keys. Neither it nor assoc's comparisons have a
    ;; stack observer. Compile it without named locals, as in the --opt app.
    (compile-with-inspector (emitf "u" (string-append "(def named-param-fixture " named-params ")")) #f)
    (ok "the closed named-parameter fixture runs after deferred code generation"
        (clj= (jolt-invoke (var-deref "u" "named-param-fixture")
                          (ev "{:params (array-map 'p 2 'q 3)}")
                          (var-deref "clojure.core" "keyword"))
              (ev "{:p 2 :q 3}")))
    (for-each
      (lambda (step)
        (let* ((ctx (make-analyze-ctx "u"))
               (source (string-append "(defn inspecting-reducer [f m] "
                          (reducer-call step "{}" "m") ")"))
               (ir (jolt-ce-run-passes (jolt-ce-analyze ctx (jolt-ce-read source)) ctx))
               (path (ir-path '(init arities 0 body)))
               (emitted (jolt-ce-emit ir))
               (inputs (ev "(array-map :a 1 :b 2)"))
               (capture (ev "(fn [k] (try (throw (ex-info (name k) {})) (catch Throwable t t)))"))
               (a (fact-kw 'a))
               (b (fact-kw 'b)))
          (ok "generic analysis withholds the proof for a frame-observing step"
              (jolt-nil? (reducer-confinement-at facts-unit ir path)))
          (for-each
            (lambda (inspector?)
              (compile-with-inspector emitted inspector?)
              (let* ((m (jolt-invoke (var-deref "u" "inspecting-reducer") capture inputs))
                     (first-error (jolt-get m a))
                     (second-error (jolt-get m b))
                     (previous? (lambda (x)
                                  (and (pmap? x) (= 1 (pmap-cnt x))
                                       (eq? first-error (jolt-get x a))))))
                (ok "the final profile can expose both previous maps through jolt.debug/frames"
                    (if inspector?
                        (and (clj= empty-pmap (reducer-frame-acc first-error))
                             (previous? (reducer-frame-acc second-error)))
                        (and (jolt-nil? (reducer-frame-acc first-error))
                             (jolt-nil? (reducer-frame-acc second-error)))))
                (ok "the native inspector sees the previous map even without inspector metadata"
                    (raw-frame-value? second-error previous?))))
            '(#t #f))))
      '("(fn [acc k v] (assoc acc k (ex-info \"snapshot\" {})))"
        "(fn [acc k v] (assoc acc k (f k)))")))
  '(#f #t))
(set-optimize! #f)
(set-direct-link-flag! #f)

;; Even the plain assoc step can call an observer for a user-defined key.
(let* ((a (vector 'reducer-eq-probe-a))
       (b (vector 'reducer-eq-probe))
       (source (jolt-array-map a 1 b 2))
       (run "(fn [m] (reduce-kv (fn [acc k v] (assoc acc k v)) {} m))")
       (ordinary (ev run))
       (old-arms jolt-eq-arms)
       (snap #f))
  (dynamic-wind
    (lambda ()
      (register-eq-arm! (lambda (x y) (and (eq? x a) (eq? y b)))
                        (lambda (x y) (set! snap (jolt-ex-info "comparison" empty-pmap)) #f)))
    (lambda () (jolt-invoke ordinary source))
    (lambda () (set! jolt-eq-arms old-arms)))
  (ok "a key comparison can indirectly retain the previous map of a plain assoc step"
      (and snap
           (raw-frame-value? snap (lambda (x) (and (pmap? x) (= 1 (pmap-cnt x))
                                                   (eqv? 1 (jolt-get x a)))))
           (jolt-nil? (reducer-confinement-at facts-unit (fact-ir run) (in-body))))))

(ev "(def reducer-sink (atom nil))")
(ev "(defn reducer-forward [x] x)")
(for-each
  (lambda (step)
    (ok (string-append "unsupported reducer step: " step)
        (jolt-nil? (reducer-facts (reducer-call step "{}" "{:x 1}") (ir-path '())))))
  '("(fn [a k v] (assoc a k (do (reset! reducer-sink a) v)))"
    "(fn [a k v] (assoc a k [a]))"
    "(fn [a k v] (assoc a k (let [alias a] (reducer-forward [alias]))))"
    "(fn [a k v] (assoc a k (fn [] a)))"
    "(fn [a k v] (assoc a k (class a)))"
    "(fn [a k v] (assoc a k (identical? a a)))"
    "(fn [a k v] (assoc a k (count a)))"
    "(fn [a k v] (assoc a k (throw (ex-info \"stop\" {:acc a}))))"
    "(fn [a k v] (reduced (assoc a k v)))"
    "(fn [a k v] (assoc k a v))"
    "(fn [a k v & more] (assoc a k v))"
    "(fn [a k ^long v] (assoc a k v))"
    "assoc"))

(for-each
  (lambda (source path)
    (ok (string-append "unsupported reduction call: " source)
        (jolt-nil? (reducer-facts source path))))
  (list "(fn [reduce-kv] (reduce-kv (fn [a k v] (assoc a k v)) {} {}))"
        "(fn [assoc] (reduce-kv (fn [a k v] (assoc a k v)) {} {}))"
        "(reduce (fn [a [k v]] (assoc a k v)) {} {:x 1})"
        (reducer-call plain-reducer "{:seed true}" "{:x 1}")
        (reducer-call plain-reducer "(reduced {})" "{:x 1}"))
  (list (in-body) (in-body) (ir-path '()) (ir-path '()) (ir-path '())))

(let* ((ir (fact-ir (reducer-call plain-reducer "{}" "{:x 1}")))
       (annotated (jolt-assoc ir (fact-kw 'proto) "test/OtherProtocol"))
       (debug-unit ((var-deref "jolt.passes.types" "new-unit"))))
  ((var-deref "clojure.core" "reset!") (fact-get debug-unit 'debug-locals?) #t)
  (ok "protocol dispatch and debug-local frames withhold the proof"
      (and (jolt-nil? (reducer-confinement-at facts-unit annotated (ir-path '()) opaque-accumulator-frames))
           (jolt-nil? (reducer-confinement-at debug-unit ir (ir-path '()) opaque-accumulator-frames))))
  (ok "even a literal native source needs the final frame guarantee"
      (and (jolt-nil? (reducer-confinement-at facts-unit ir (ir-path '())))
           (jolt-nil? (reducer-confinement-at facts-unit ir (ir-path '()) (fact-kw 'stripped)))
           (clj= (fact-get (reducer-confinement-at facts-unit ir (ir-path '()) opaque-accumulator-frames)
                          'driver)
                 (fact-kw 'native-map-reduce-kv)))))

(ok "direct core calls and calls through values retain their different redefinition behavior"
    (eq? #t (ev "(with-redefs [reduce-kv (fn [& _] :replacement) assoc (fn [& _] :step)]
                    (let [driver @#'reduce-kv step @#'assoc]
                      (and (= {:x 1} (reduce-kv (fn [a k v] (assoc a k v)) {} {:x 1}))
                           (= :replacement (driver step {} {:x 1}))
                           (= :step (reduce-kv step {} {:x 1})))))")))

(let* ((custom (ev "(reify clojure.lang.IKVReduce
                     (kvreduce [_ f seed]
                       (let [first-step (f seed :b 2) final (f first-step :a 1)]
                         (reduced [seed first-step final]))))"))
       (run (ev "(fn [source] (reduce-kv (fn [a k v] (assoc a k v)) {} source))"))
       (answer (jolt-invoke run custom)))
  (ok "the pmap guard excludes a custom driver that keeps the seed and an old step"
      (and (pmap? (ev "{:x 1}")) (pmap? (ev "(hash-map :x 1)"))
           (not (pmap? custom)) (not (pmap? (ev "(sorted-map :x 1)")))
           (not (pmap? (ev "[:x]"))) (not (pmap? jolt-nil))
           (jolt-reduced? answer)
           (clj= (jolt-reduced-val answer) (ev "[{} {:b 2} {:b 2 :a 1}]")))))

(ok "ordinary reduction keeps published and nested snapshots distinct"
    (clj= (ev "(let [m (reduce-kv (fn [a k v] (assoc a k (do (reset! reducer-sink a) [a v])))
                                {} (array-map :a 1 :b 2))]
                 [@reducer-sink m])")
          (ev "[{:a [{} 1]} {:a [{} 1] :b [{:a [{} 1]} 2]}]")))
(ok "a callback can observe the count and class of successive persistent versions"
    (clj= (ev "(reduce-kv (fn [a k v] (assoc a k [(count a) (= clojure.lang.PersistentArrayMap (class a))]))
                        {} (array-map :a 1 :b 2))")
          (ev "{:a [0 true] :b [1 true]}")))
(ok "ordinary native traversal preserves step order, stops on reduced and never retries a throw"
    (eq? #t (ev "(let [source (hash-map :c 3 :b 2 :a 1) order (vec (keys source)) seen (atom [])
                       run (fn [f m]
                             (reduce-kv (fn [a k v] (assoc a (do (swap! seen conj [:key k]) k) (f k v))) {} m))
                       all (run (fn [k v] (swap! seen conj [:val k]) v) source)
                       trace @seen
                       _ (reset! seen [])
                       problem (ex-info \"stop\" {})
                       thrown (try (run (fn [k v] (swap! seen conj [:val k]) (throw problem)) source)
                                   (catch Throwable e e))
                       before-throw @seen
                       _ (reset! seen [])
                       early (reduce-kv (fn [a k v] (swap! seen conj k) (reduced (assoc a k v))) {} source)]
                   (and (= source all) (= trace (vec (mapcat (fn [k] [[:key k] [:val k]]) order)))
                        (= before-throw [[:key (first order)] [:val (first order)]])
                        (identical? thrown problem) (= early (select-keys source [(first order)]))
                        (= @seen [(first order)])))")))
(ok "empty native traversal returns its original seed and skips the callback"
    (eq? #t (ev "(let [seed {}] (identical? seed (reduce-kv (fn [_ _ _] (throw (ex-info \"called\" {}))) seed {})))")))
(ok "equal nine-key results expose different persistent and transient representations"
    (eq? #t (ev "(let [source (apply array-map (interleave [:a :b :c :d :e :f :g :h :i] (range 9)))
                       ordinary (reduce-kv (fn [a k v] (assoc a k v)) {} source)
                       built (persistent! (reduce-kv assoc! (transient {}) source))]
                   (and (= ordinary built) (= (vec (keys ordinary)) (vec (keys source)))
                        (= clojure.lang.PersistentArrayMap (class ordinary))
                        (= clojure.lang.PersistentHashMap (class built))
                        (not= (vec (keys ordinary)) (vec (keys built)))))")))

;; --- a letfn spliced into a let keeps its letrec* (#1808) ----------------------
;; A letfn passed as an argument to an inlined call becomes a let binding init.
;; flatten-lets hoisted its bindings into the enclosing let*, dropping the
;; :letrec flag, so each fn's closure read its sibling before it was bound and
;; resolved it as a top-level variable: "variable ... is not bound".
;; (ja 2 835) -> (ju 1 2) -> (ja 0 1) = 1, so lf-t answers 2, as the JVM does.
(ev "(def lf-t (fn* ([x] (+ x 1))))")
(ok "a mutually recursive letfn passed to an inlined call keeps its letrec"
    (= 2 (jnum->exact (ev "((fn* ([x y] (lf-t (letfn [(ja [d g] (if (zero? d) g (ju (dec d) y))) (ju [d g] (if (zero? d) g (ja (dec d) x)))] (ja (mod y 5) 835))))) 1 2)"))))

;; --- every pass reads a letfn's binders under letrec scope ------------------
;; Each init of a letfn sees every sibling. Passes that threaded scope through
;; the bindings in sequence read a later sibling as whatever an outer binding of
;; its name held: the inline splice substituted the inlined fn's ARGUMENT for a
;; sibling sharing a param's name, and the type pass gave it an outer local's
;; type and folded number?/nil? on it. jolt.ir/thread-bindings is the one rule.
(ev "(def lf-h2 (fn* ([g] (letfn [(f [] (g)) (g [] 42)] (f)))))")
(ok "a letfn sibling named like the inlined fn's param is the sibling"
    (= 42 (jnum->exact (ev "((fn* ([] (lf-h2 7))))"))))
(ev "(def lf-h15 (fn* ([b] (letfn [(a [] (fn? b)) (b [] 99)] (a)))))")
(ok "a forward letfn sibling is not copy-propagated from the arg"
    (eq? #t (ev "((fn* ([] (lf-h15 1))))")))
(ev "(def lf-h3 (fn* ([n] (letfn [(e? [n] (if (zero? n) true (o? (dec n)))) (o? [n] (if (zero? n) false (e? (dec n))))] (e? n)))))")
(ok "an inlined body holding a mutual letfn" (eq? #t (ev "((fn* ([] (lf-h3 10))))")))
(ok "a mutual letfn as a let init, no inline call"
    (equal? "\"done\"" (ev "(pr-str (name (let [r (letfn [(a [k] (if (zero? k) :done (b (dec k)))) (b [k] (a k))] (a 3))] r)))")))
(ok "a self-recursive letfn as a let init"
    (= 10 (jnum->exact (ev "(let [r (letfn [(f [k] (if (zero? k) 0 (+ k (f (dec k)))))] (f 4))] r)"))))
(ok "the type pass does not give a letfn sibling an outer local's type"
    (equal? "[:other :other]" (ev "(pr-str [(let [g 1.5] (letfn [(f [] (if (number? g) :num :other)) (g [] 0)] (f))) (let [g nil] (letfn [(f [] (if (nil? g) :nil :other)) (g [] 0)] (f)))])")))
(ok "a loop init reads the earlier loop var, not an outer local of its name"
    (equal? "[3.0 3.5]" (ev "(pr-str [(let [x 1.5] (loop [x 1 y x i 0] (if (< i 2) (recur x (+ y 1.0) (inc i)) y))) (let [x 1] (loop [x 1.5 y x i 0] (if (< i 2) (recur x (+ y 1) (inc i)) y)))])")))
;; --- fixed-field loop accumulators (jolt.passes.loop-maps) -------------------
(define direct-loop
  "(fn [x] (loop* [i 0 m {:k x}] (if (< i 3) (recur (inc i) (assoc m :k (inc (:k m)))) m)))")
(ok "ordinary evaluation computes the same fixed-field result"
    (clj= (ev (string-append "(" direct-loop " 5)")) (ev "{:k 8}")))

;; Exercise the loop rewrite through analyze, passes, emission and evaluation.
(define (loop-shape src)
  (code-part (emitf "u" src)))

(define boxed-loop-divide
  "(fn [a] (loop* [again true m {:x 0.0 :n 0}]
             (if again (recur false (assoc m :n 1)) (/ a (:x m)))))")
(define destructured-loop
  "(fn [n]
     (let [{:keys [items schemas]}
           (loop [i n m {:items [] :schemas []}]
             (if (zero? i) m (recur (dec i) (update m :items conj i))))]
       [items schemas]))")

(for-each
  (lambda (enabled)
    (set-optimize! enabled)
    (set-direct-link-flag! enabled)
    (ok "a let can rebind the name of a loop result"
        (clj= (ev "(let* [x (loop* [n 2] (if (pos? n) (recur (dec n)) 12))
                          x (inc x)]
                      x)")
              13))
    (ok "destructuring a non-map exit uses its original sequence coercion"
        (clj= (ev "(let [f (fn [stay? other]
                           (let [{:keys [a b]}
                                 (loop* [i 0 m {:a 1 :b 2}]
                                   (if (zero? i) (recur 1 (assoc m :a 3))
                                     (if stay? m other)))]
                             [a b]))]
                     [(f true nil) (f false (list :a 7 :b 8)) (f false nil) (f false 6)])")
              (ev "[[3 2] [7 8] [nil nil] [nil nil]]")))
    (ok "an update replacement can return a sequence to the destructurer"
        (clj= (ev (string-append "(let [f " destructured-loop "]
                      (with-redefs [clojure.core/update (fn [& _] (list :items [7] :schemas [8]))]
                        (f 2)))"))
              (ev "[[7] [8]]")))
    (ok "fallback lookup order and exceptions protect the consumer"
        (clj= (ev "(let [seen (atom [])
                         error (ex-info \"lookup\" {})
                         other (reify clojure.lang.ILookup
                                 (valAt [_ k] (swap! seen conj k)
                                   (if (= k :a) 1 (throw error))))]
                     (try
                       (let [{:keys [a b]}
                             (loop* [i 0 m {:a 1 :b 2}]
                               (if (zero? i) (recur 1 (assoc m :a 3))
                                 (if (= i 2) m (do (swap! seen conj :exit) other))))]
                         (swap! seen conj :consumer)
                         [a b])
                       (catch Throwable t [(identical? t error) @seen])))")
              (ev "[true [:exit :a :b]]")))
    (ok "destructuring with :as receives the unchanged seed object"
        (eq? #t (ev "(let [seed {:a 1 :b 2}
                            {:keys [a b] :as out}
                            (loop* [i 0 m seed]
                              (if (zero? i) m (recur (dec i) (assoc m :a 3))))]
                        (and (identical? seed out) (= [1 2] [a b])))")))
    (ok "a consumer recur still targets the enclosing loop"
        (let ((src "(loop* [i 0 total {:x 1}]
                       (let [{:keys [a b]}
                             (loop* [j 0 m {:a 1 :b 2}]
                               (if (zero? j) (recur 1 (assoc m :a 3)) m))]
                         (if (= i 2) (:x total)
                           (recur (inc i) (assoc total :x (+ (:x total) a b))))))"))
          (and (eq? (not enabled) (has? (loop-shape src) "(jolt-assoc3 "))
               (clj= (ev src) 11))))
    (ok "a default expression still runs when the field is present"
        (eq? #t (ev "(let [error (ex-info \"default\" {})]
                        (try
                          (let [{:keys [a b] :or {a (throw error)}}
                                (loop* [i 0 m {:a 1 :b 2}]
                                  (if (zero? i) (recur 1 (assoc m :a 3)) m))]
                            [a b])
                          (catch Throwable t (identical? t error))))")))
    (ok "a destructurer compiled with a nonstandard seed predicate still calls it"
        (clj= (ev (string-append "(let [standard seq?
                                        seen (atom [])
                                        f (with-redefs [clojure.core/seq?
                                                        (fn [x]
                                                          (when (and (map? x) (contains? x :items)
                                                                     (contains? x :schemas))
                                                            (swap! seen conj x))
                                                          (standard x))]
                                            (eval '" destructured-loop "))]
                                    [(f 1) @seen])"))
              (ev (if enabled "[[[1] []] [{:items [1] :schemas []}]]" "[[[1] []] []]")))))
  '(#f #t))

(for-each
  (lambda (enabled)
    (set-optimize! enabled)
    (set-direct-link-flag! enabled)
    (let ((s (loop-shape direct-loop)))
      (ok "scalar loop carries the field and keeps the final array map"
          (and (eq? (not enabled) (has? s "(jolt-assoc3 "))
               (has? s "(amap-slots->pmap "))))
    (ok "zero and no-op iterations preserve the seed; changing it and back creates a fresh map"
        (eq? #t (ev "(let [f (fn [n forced]
                              (let [seed {:a :initial :b 2}
                                    out (loop [m seed i n]
                                          (if (zero? i) m
                                            (recur (assoc m :a (if (and forced (= i 2))
                                                                 :different :initial))
                                                   (dec i))))]
                                [(identical? seed out) (= (vec seed) (vec out))
                                 (= (class seed) (class out))]))]
                        (= [[true true true] [true true true] [false true true]]
                           [(f 0 true) (f 2 false) (f 2 true)]))")))
    (ok "branch-dependent writes preserve old values and simultaneous recur order"
        (clj= (ev "(let [events (atom [])
                         ans (loop [a 0 m {:x 1 :y 0} b 0]
                               (if (< a 2)
                                 (recur (do (swap! events conj [:first (:x m)]) (inc a))
                                        (assoc (assoc m :x (if (zero? a) 7 9))
                                               :y (do (swap! events conj [:field (:x m)]) (:x m)))
                                        (do (swap! events conj [:last (:x m)]) (:x m)))
                                 [(:x m) (:y m) b]))]
                     [ans @events])")
              (ev "[[9 7 7] [[:first 1] [:field 1] [:last 1]
                                       [:first 7] [:field 7] [:last 7]]]")))
    (ok "throwing field expression short-circuits the following recur operand"
        (clj= (ev "(let [events (atom []) problem (ex-info \"stop\" {})]
                     (try
                       (loop [a 0 m {:k a} b 0]
                         (if (zero? a)
                           (recur (do (swap! events conj :first) 1)
                                  (assoc m :k (do (swap! events conj :field) (throw problem)))
                                  (do (swap! events conj :last) 1))
                           (:k m)))
                       (catch Throwable e [(identical? e problem) @events])))")
              (ev "[true [:first :field]]")))
    (let ((src "(fn [x] (:k (loop [m {:k x} n 2]
                              (if (zero? n) m (recur (assoc m :k (inc (:k m))) (dec n))))))"))
      (ok "a direct consumer gets the field at loop exit"
          (and (eq? (not enabled) (has? (loop-shape src) "(jolt-assoc3 "))
               (clj= (ev (string-append "(" src " 5)")) 7))))
    (ok "a projected flonum still participates in boxed division"
        (clj= (ev (string-append "(try (" boxed-loop-divide
                                 " 1.0) (catch ArithmeticException _ :arithmetic))"))
              (ev ":arithmetic")))
    (ok "a projected get remains boxed through an alias and another arithmetic call"
        (clj= (ev "(let [f (fn [a]
                           (loop* [again true m {:x 0.0}]
                             (if again (recur false (assoc m :x 0.0))
                               (let [x (get m :x)] (/ a (+ x x))))))]
                     (try (f 1.0) (catch ArithmeticException _ :arithmetic)))")
              (ev ":arithmetic")))
    (ok "a projected get plus a double literal is a primitive double"
        (clj= (ev "(let [f (fn [a]
                           (loop* [again true m {:x 0.0}]
                             (if again (recur false (assoc m :x 0.0))
                               (let [x (get m :x)] (/ a (+ x 0.0))))))]
                     (try (f 1.0) (catch ArithmeticException _ :arithmetic)))")
              (ev "##Inf")))
    (ok "an explicit double cast of a projected field keeps primitive division"
        (clj= (ev "(let [f (fn [a]
                           (loop* [again true m {:x 0.0}]
                             (if again (recur false (assoc m :x 0.0))
                               (/ a (double (:x m))))))]
                     (f 1.0))")
              (ev "##Inf")))
    (ok "a boxed map read truncates before the byte range check"
        (clj= (ev "(loop* [again true m {:x 127.5}]
                     (if again (recur false (assoc m :x 127.5)) (byte (:x m))))")
              127))
    (ok "destructured loop exits bind multiple fields directly when optimized"
        (and (eq? enabled (has? (loop-shape destructured-loop) "(let-values "))
             (clj= (ev (string-append "(" destructured-loop " 2)"))
                   (ev "[[2 1] []]")))))
  '(#f #t))

(for-each
  (lambda (case)
    (let ((src (cadr case)))
      (ok (car case)
          (and (has? (loop-shape src) "(jolt-assoc3 ")
               (clj= (ev src) (ev (caddr case)))))))
  '(("a prior version carried alongside the loop state stays persistent"
     "(loop [m {:k 0} i 0 prev nil]
        (if (< i 2) (recur (assoc m :k (inc i)) (inc i) m) [m prev]))"
     "[{:k 2} {:k 1}]")
    ("a closure capturing the loop state sees its original snapshot"
     "(loop [m {:k 0} i 0 prior nil]
        (if (< i 2) (recur (assoc m :k (inc i)) (inc i) #(:k m)) [(:k m) (prior)]))"
     "[2 1]")
    ("adding a key keeps ordinary recurrence"
     "(loop [m {:k 0} i 0]
        (if (zero? i) (recur (assoc m :extra 2) (inc i)) m))"
     "{:k 0 :extra 2}")
    ("a dynamic receiver use inside the loop keeps ordinary recurrence"
     "(let [f (fn [m k] (m k))]
        (loop [m {:k 0} i 0]
          (if (< i 2) (do (f m :k) (recur (assoc m :k (inc i)) (inc i))) m)))"
     "{:k 2}")))

(let ((debug! (var-deref "jolt.backend-scheme" "set-debug-locals!")))
  (debug! #t)
  (ok "debug frames keep the source accumulator"
      (has? (loop-shape direct-loop) "(jolt-assoc3 "))
  (debug! #f))

;; --- ownership proofs (jolt.passes.facts owned-at / loop-slot-proof) --------
(define loop-slot-proof (var-deref "jolt.passes.facts" "loop-slot-proof"))
(define native-map-at (var-deref "jolt.passes.facts" "native-map-at"))
(define region-facts (var-deref "jolt.passes.facts" "region-facts"))
(define (slot-proof src i)
  (loop-slot-proof (facts-for src) (jolt-vector) i))
(define (proof-layout p) (if (jolt-nil? p) #f (jolt-pr-str (fact-get p 'layout))))

(let ((p (slot-proof "(loop* [i 0 m {:k 0 :j 1}]
                        (if (< i 3) (recur (inc i) (assoc m :k (inc (:k m)))) m))" 1)))
  (ok "a loop slot edited and read on its own keys is owned by the loop"
      (and (equal? (proof-layout p) "[:k :j]")
           (jolt-nil? (fact-get p 'guard))
           (clj= (fact-get p 'edits)
                 (ev "{[:body :then :args 1] {:op :assoc :keys [:k]}}")))))
(ok "a modeled update makes the proof depend on update's root"
    (clj= (fact-get (slot-proof "(loop* [m {:k 0} i 0]
                                   (if (< i 2) (recur (update m :k inc) (inc i)) m))" 0)
                    'guard)
          (ev "{:root [\"clojure.core\" \"update\"]}")))
(for-each
  (lambda (case)
    (ok (car case) (jolt-nil? (slot-proof (cadr case) 0))))
  '(("a version carried in another slot is not owned"
     "(loop* [m {:k 0} i 0 prev nil] (if (< i 2) (recur (assoc m :k (inc i)) (inc i) m) [m prev]))")
    ("a version captured by a closure is not owned"
     "(loop* [m {:k 0} i 0] (if (< i 2) (recur (assoc m :k (inc i)) (inc i)) #(:k m)))")
    ("an identity test uses the version as an object"
     "(loop* [m {:k 0} i 0] (if (identical? m i) m (recur (assoc m :k 1) (inc i))))")
    ("a version stored in a collection is not owned"
     "(loop* [m {:k 0} acc []] (if (< (count acc) 2) (recur (assoc m :k 1) (conj acc m)) m))")
    ("an edit of a version merged with another map is not owned"
     "(loop* [m {:k 0} i 0]
        (if (< i 1) (recur (assoc (if (zero? i) m {:k 5}) :k 1) (inc i)) m))")))
(let* ((src "(fn* ([p] (loop* [m p i 0] (if (< i 1) (recur (assoc m :k 1) (inc i)) m))))")
       (f (facts-for src)))
  (ok "a slot fed by an argument is not proven native, and its edit stays opaque"
      (and (jolt-nil? (loop-slot-proof f (in-body) 0))
           (jolt-nil? (native-map-at f (in-body 'body 'then 'args 0)))
           (origin? f '(arities 0 body body then args 0) 'unknown))))
(ok "a map with a computed key may hold a key whose equality is user code"
    (jolt-nil? (native-map-at (facts-for "(fn* ([k] (assoc {k 1} :b 2)))") (in-body))))
(let ((f (facts-for "(fn* ([x] (let* [m {:a x}] (dissoc (assoc m :b 2) :a))))")))
  (ok "an edit of a map built here is a native map"
      (not (jolt-nil? (native-map-at f (in-body 'body)))))
  (ok "an edit result may be its receiver"
      (jolt-contains? (origins-at f (in-body 'body))
                      (jolt-hash-map (fact-kw 'kind) (fact-kw 'allocation)
                                     (fact-kw 'site) (in-body 'bindings 0 1)))))
(let ((f (facts-for "(fn* ([g x] (let* [v [x] m {:k v}] (do (update m :k g) nil))))")))
  (ok "update hands its updater the old field, which publishes it"
      (and (may-publish? f (in-body 'bindings 0 1))
           (not (may-publish? f (in-body 'bindings 1 1))))))
(let* ((ir (ir-at (fact-ir "(fn* ([seed] (loop* [m seed i 0] (if (< i 1) (recur (assoc m :k 1) (inc i)) m))))")
                 '(arities 0 body)))
       (declared (region-facts facts-unit ir (ev "{:native-locals {\"seed\" [:k :j]}}"))))
  (ok "a free local declared as a native map literal seeds a slot"
      (and (equal? (proof-layout (loop-slot-proof declared (jolt-vector) 0)) "[:k :j]")
           (jolt-nil? (loop-slot-proof (body-facts facts-unit ir) (jolt-vector) 0)))))

(define guarded-counter
  "(defn guarded-counter [change]
     (loop [i 0 m {:count 0 :items []}]
       (if (= i 2) m
         (recur (inc i)
                (let [m (update m :count inc)]
                  (update m :items conj (change i)))))))")
(ok "linked update checks the operation-time callee after its operands"
    (has? (loop-shape guarded-counter) "jolt-loop-map-update"))
(ev guarded-counter)
(ok "an update rebound midway through recur sees the current map and can return nil"
    (clj= (ev "(let [original update seen (atom [])
                     replacement (fn [m k f & args]
                                   (swap! seen conj [m k (vec args)])
                                   nil)]
                 (try
                   (let [answer (guarded-counter
                                  (fn [i]
                                    (when (zero? i)
                                      (alter-var-root #'clojure.core/update (constantly replacement)))
                                    i))]
                     [answer @seen])
                   (finally (alter-var-root #'clojure.core/update (constantly original)))))")
          (ev "[nil [[{:count 1 :items []} :items [0]] [nil :count []] [nil :items [1]]]]")))
(ev "(defmulti loop-map-edit (fn [& args] (count args)))")
(ev "(defmethod loop-map-edit 3 [m k f] (assoc m k 20))")
(ev "(defmethod loop-map-edit 4 [m k f v] (assoc m k [v]))")
(ok "an invokable replacement for update keeps ordinary linked dispatch"
    (clj= (ev "(with-redefs [clojure.core/update loop-map-edit] (guarded-counter identity))")
          (ev "{:count 20 :items [1]}")))

;; Resume once before a write and once after it. Both resumes must give the
;; same value; identity across re-entry is not guaranteed (the continuation
;; policy in jolt.passes.facts). Keep the continuation in Scheme so it can be
;; re-entered.
(define continuation-loop
  "(fn [done?]
     (loop [i 0 m {:k 0}]
       (if (done? i) m (recur (inc i) (assoc m :k (inc (:k m)))))))")
(define (loop-reentry f capture-at)
  (let ((saved #f) (first-map #f))
    (let* ((done? (lambda (i)
                    (if (= i capture-at)
                        (call/cc (lambda (k) (set! saved k) (= i 1)))
                        (= i 1))))
           (result (jolt-invoke1 f done?)))
      (if first-map
          (clj= result first-map)
          (begin (set! first-map result) (saved (= capture-at 1)))))))
(for-each
  (lambda (enabled)
    (set-optimize! enabled)
    (set-direct-link-flag! enabled)
    (let ((f (ev continuation-loop)))
      (ok "continuation reentry before a write gives the same value" (loop-reentry f 0))
      (ok "continuation reentry after a write gives the same value" (loop-reentry f 1))))
  '(#f #t))

;; Put a real Chez timer delivery inside the first native replacement, after
;; its caller has chosen the replacement procedure for that entry.
(set-optimize! #t)
(set-direct-link-flag! #t)
(define builder-headers-body
  "[m] (reduce-kv (fn [a k v] (assoc a k (clojure.string/replace v \"\\n\" \",\"))) {} m)")
(ok "a confined header reducer emits a guarded builder"
    (has? (code-part (emitf "u" (string-append "(fn " builder-headers-body ")")))
          "(jolt-reduce-kv-build "))
(ev (string-append "(defn builder-headers " builder-headers-body ")"))
(define builder-header-source (ev "(array-map :a \"a\\n1\" :b \"b\\n2\" :c \"c\\n3\")"))
(define (with-header-tick handler run)
  (let ((replace str-replace-literal) (fired? #f))
    (parameterize ((timer-interrupt-handler (lambda () (set! fired? #t) (handler))))
      (dynamic-wind
        (lambda ()
          (set! str-replace-literal
            (lambda (s match replacement)
              (when (and (not fired?) (string=? s "a\n1"))
                (set-timer 1)
                (let spin ((i 2000) (x s))
                  (unless (zero? i) (spin (- i 1) (cons i x)))))
              (replace s match replacement))))
        run
        (lambda () (set-timer 0) (set! str-replace-literal replace))))))
(let* ((root (jolt-var "clojure.string" "replace")) (original (var-cell-deref root))
       (calls 0))
  (dynamic-wind
    (lambda () (void))
    (lambda ()
      (with-header-tick
        (lambda ()
          (var-root-set! root (lambda (s _match _replacement) (set! calls (+ calls 1)) s)))
        (lambda ()
          (let ((result (jolt-invoke1 (var-deref "u" "builder-headers") builder-header-source)))
            (ok "header steps dispatch at the time of the individual replacement"
                (and (= calls 2) (clj= result (ev "{:a \"a,1\" :b \"b\\n2\" :c \"c\\n3\"}"))))))))
    (lambda () (var-root-set! root original))))
(let ((resume #f) (results '()) (expected (ev "{:a \"a,1\" :b \"b,2\" :c \"c,3\"}")))
  (with-header-tick
    (lambda () (call/cc (lambda (k) (set! resume k))))
    (lambda ()
      (let ((result (guard (e (#t #f))
                      (jolt-invoke1 (var-deref "u" "builder-headers") builder-header-source))))
        (set! results (cons result results))
        (if (and resume (< (length results) 3))
            (resume (void))
            (ok "a header fold can resume twice from the same timer continuation"
                (and (= (length results) 3)
                     (for-all (lambda (m) (and (pmap? m) (clj= m expected))) results)
                     (not (eq? (car results) (cadr results)))
                     (not (eq? (cadr results) (caddr results))))))))))

(ev "(defn builder-keyword [s]
       (if (symbol? s) (if-let [n (namespace s)] (keyword n (name s)) (keyword (name s))) s))")
(ev "(defn builder-probe [k] k)")
(for-each
  (lambda (name body)
    (ok (string-append name " emits the builder")
        (has? (code-part (emitf "u" (string-append "(fn " body ")"))) "(jolt-reduce-kv-build "))
    (ev (string-append "(defn " name " " body ")")))
  '("builder-copy" "builder-symbols" "builder-calls")
  '("[source] (reduce-kv (fn [a k v] (assoc a k v)) {} (source))"
    "[source] (reduce-kv (fn [a k v] (assoc a (builder-keyword k) v)) {} source)"
    "[f source] (reduce-kv (fn [a k v] (assoc a (f k) [k v])) {} source)"))
(for-each
  (lambda (step)
    (ok "an observing or early-exit reducer keeps its original driver"
        (not (has? (code-part (emitf "u" (string-append "(fn [f m] "
                              (reducer-call step "{}" "m") ")")))
                   "(jolt-reduce-kv-build "))))
  '("(fn [a k v] (assoc a k (do (reset! reducer-sink a) v)))"
    "(fn [a k v] (assoc a k [a]))"
    "(fn [a k v] (assoc a (f a) v))"
    "(fn [a k v] (reduced (assoc a k v)))"))
(ok "an IKVReduce source gets the original callback and seed, following one source evaluation"
    (eq? #t (ev "(let [seen (atom [])
                       custom (reify clojure.lang.IKVReduce
                                (kvreduce [_ f seed]
                                  (let [first-map (f seed :first 1)]
                                    (reduced [f seed first-map (f first-map :second 2)]))))
                       r (builder-copy #(do (swap! seen conj :source) custom))
                       [f seed old result] @r]
                   (and (= [:source] @seen) (= old {:first 1}) (= result {:first 1 :second 2})
                        (= (f old :third 3) {:first 1 :third 3})
                        (identical? seed (builder-copy (constantly {})))))")))
(ok "duplicate transformed keys retain output order and value identity"
    (eq? #t (ev "(let [value (Object.)
                       source (array-map 'k :discard :k value 'app/k value (symbol \"app/k\") value)
                       result (builder-symbols source)]
                   (and (= [:k :app/k] (vec (keys result)))
                        (identical? value (:k result)) (identical? value (:app/k result))))")))
(ok "a cold transformed key is interned by the step itself"
    (eq? #t (ev "(let [k (gensym \"cold-builder-key\")
                       source (array-map 'k 1 k 2 'app/k 3)
                       actual (builder-symbols source)]
                   (= [[:k 1] [(keyword (name k)) 2] [:app/k 3]] (vec actual)))")))
(ok "key and value expressions run once each, in source order"
    (eq? #t (ev "(let [seen (atom [])
                       source (array-map :a 1 :b 2 :c 3 :d 4)
                       r (builder-calls (fn [k] (swap! seen conj k) (name k)) source)]
                   (and (= [:a :b :c :d] @seen)
                        (= {\"a\" [:a 1] \"b\" [:b 2] \"c\" [:c 3] \"d\" [:d 4]} r)
                        (= [\"a\" \"b\" \"c\" \"d\"] (vec (keys r)))))")))
(ok "a key the builder cannot hash freezes the prefix and assocs the rest in order"
    (eq? #t (ev "(let [seen (atom [])
                       odd (reify Object
                             (hashCode [_] 7)
                             (equals [this o] (identical? this o)))
                       source (array-map :a 1 :b 2 :c 3 :d 4 :e 5)
                       r (builder-calls (fn [k] (swap! seen conj k) (if (= k :c) odd k)) source)]
                   (and (= [:a :b :c :d :e] @seen)
                        (= [:a :b odd :d :e] (vec (keys r)))
                        (= [:c 3] (get r odd)) (= [:e 5] (get r :e))))")))
(ev "(defn builder-literal [f source] (reduce-kv (fn [a k v] (assoc a (f k) [:literal])) {} source))")
(ok "a literal in the step is one object across the frozen prefix and the rest"
    (eq? #t (ev "(let [odd (reify Object (hashCode [_] 7) (equals [this o] (identical? this o)))
                       r (builder-literal (fn [k] (if (= k :b) odd k)) (array-map :a 1 :b 2 :c 3 :d 4))
                       [x & more] (vals r)]
                   (and (= 4 (count r)) (every? #(identical? x %) more)))")))
;; a value whose toString raises: replace coerces through it (a nil would pun)
(ev "(def builder-bad (reify Object (toString [_] (throw (IllegalStateException. \"bad header\")))))")
(ok "a thrown value expression propagates as the ordinary call's throwable"
    (let ((got (ev "(try (builder-headers (array-map :a \"a\\n1\" :b builder-bad :c \"unused\"))
                  (catch Throwable t (str (class t) \" \" (ex-message t))))")))
      (and (equal? got (ev "(try (clojure.string/replace builder-bad \"\\n\" \",\")
                  (catch Throwable t (str (class t) \" \" (ex-message t))))"))
           (has? got "bad header"))))

;; A root change mid-fold, then a continuation captured inside a step and
;; re-entered: each resumption carries the entries collected before it, and
;; user code never runs with interrupts masked.
(let* ((root (jolt-var "clojure.string" "replace")) (original (var-cell-deref root))
       (native-replace str-replace-literal)
       (resume #f) (first #f) (unmasked? #f)
       (source (ev "(array-map :a \"a\\n1\" :b \"b\\n2\" :c \"c\\n3\")")))
  (dynamic-wind
    (lambda ()
      (set! str-replace-literal
        (lambda (s match replacement)
          (when (string=? s "a\n1")
            (var-root-set! root
              (lambda (s _match _replacement)
                (if (string=? s "b\n2")
                    (begin
                      (set! unmasked? (zero? (sa-disable-count)))
                      (call/cc (lambda (k) (set! resume k) "first")))
                    (string-append s "!")))))
          (native-replace s match replacement))))
    (lambda ()
      (let ((result (jolt-invoke1 (var-deref "u" "builder-headers") source)))
        (cond
          (first
           (ok "a changed root applies from the next step and a step can resume twice"
               (and unmasked?
                    (clj= first (ev "{:a \"a,1\" :b \"first\" :c \"c\\n3!\"}"))
                    (clj= result (ev "{:a \"a,1\" :b \"second\" :c \"c\\n3!\"}"))
                    (not (eq? first result)))))
          (resume (set! first result) (resume "second"))
          (else (ok "a changed root was invoked" #f)))))
    (lambda ()
      (set! str-replace-literal native-replace)
      (var-root-set! root original))))
(ev "(defmulti builder-replace-multi (fn [s _ _] s))")
(ev "(defmethod builder-replace-multi :default [s _ _] (str s \"!\"))")
(ok "the replace root can be an IFn"
    (eq? #t (ev "(with-redefs [clojure.string/replace builder-replace-multi]
                   (= {:a \"a!\" :b \"b!\" :c \"c!\"}
                      (builder-headers (array-map :a \"a\" :b \"b\" :c \"c\"))))")))
(ok "a root replacement receives the same literal objects on every step"
    (eq? #t (ev "(let [args (atom [])]
                   (with-redefs [clojure.string/replace (fn [s m r] (swap! args conj [m r]) s)]
                     (builder-headers (array-map :a \"a\" :b \"b\" :c \"c\")))
                   (let [[[a b] [c d] [e f]] @args]
                     (and (identical? a c) (identical? c e) (identical? b d) (identical? d f))))")))
;; --- fused assoc chains (jolt.passes.edit-chains) ---------------------------
(set-optimize! #t)
(set-direct-link-flag! #t)
(define (chain-code src) (code-part (emitf "u" src)))
(let ((guarded (chain-code "(fn [e x] (-> e (assoc :a x) (assoc :b (:a e))))"))
      (literal (chain-code "(fn [x] (-> {:z 1} (assoc :a x) (assoc :b 2)))"))
      (bound (chain-code "(fn [x] (let [m {:z 1}] (-> m (assoc :a x) (assoc :b 2))))")))
  (ok "a chain on an unknown receiver tests it once and keeps a miss lane"
      (and (has? guarded "(jolt-edit-chain-safe? ") (has? guarded "(jolt-assoc ")
           (has? guarded "(jolt-assoc3 ") (not (has? guarded "jolt-truthy?"))))
  (ok "a chain on a map literal is fused without a test"
      (and (has? literal "(jolt-assoc ") (not (has? literal "jolt-edit-chain-safe?"))))
  (ok "a chain on a let-bound literal is proven too"
      (and (has? bound "(jolt-assoc ") (not (has? bound "jolt-edit-chain-safe?")))))
(for-each
  (lambda (case)
    (ok (car case) (not (has? (chain-code (cadr case)) "jolt-edit-chain-safe?"))))
  '(("a repeated key keeps the steps apart" "(fn [e] (-> e (assoc :a 1) (assoc :a 2)))")
    ("a computed key keeps the steps apart" "(fn [e k] (-> e (assoc k 1) (assoc :a 2)))")
    ("a string key keeps the steps apart" "(fn [e] (-> e (assoc \"a\" 1) (assoc :b 2)))")
    ("one step is not a chain" "(fn [e] (assoc e :a 1 :b 2))")
    ("an update and an assoc of one key keep the steps apart" "(fn [e f] (-> e (update :a f) (assoc :a 2)))")
    ("a shadowed update keeps the steps apart" "(fn [e update f] (-> e (assoc :a 1) (update :b f)))")
    ("a computed update key keeps the steps apart" "(fn [e k f] (-> e (assoc :a 1) (update k f)))")
    ("a dissoc beside an assoc saves no copy" "(fn [e x] (-> e (dissoc :a) (assoc :b x)))")))
(let ((mixed (chain-code "(fn [e x f] (-> e (assoc :a x) (update :b f 1) (dissoc :c) (update :d inc)))"))
      (dropped (chain-code "(fn [e] (-> e (dissoc :a) (dissoc :b :c)))")))
  (ok "a mixed chain tests update's root and the receiver once"
      (and (has? mixed "(jolt-update-root? ") (has? mixed "(jolt-edit-chain-safe? ")
           (has? mixed "(jolt-assoc ") (has? mixed "(jolt-dissoc2 ")))
  (ok "a var updater is called as a call head"
      (has? mixed "(jolt-n-inc "))
  (ok "a dissoc chain lands as one multi-key dissoc"
      (and (has? dropped "(jolt-dissoc ") (not (has? dropped "jolt-update-root?")))))

;; A proven receiver of unknown size: adding before dropping must not pass the
;; array limit where the chain stayed under it, or the answer is a hash map in
;; another order. The room test stays, and the answer matches the chain's.
(let ((full "(let [m {1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8}] (-> m (dissoc 1) (dissoc 2) (assoc 9 9)))"))
  (ok "a proven chain that drops and adds keeps the room test"
      (has? (chain-code (string-append "(fn [] " full ")")) "(jolt-edit-chain-safe? "))
  (ok "a proven chain that drops and adds stays an array map"
      (clj= (ev (string-append "(let [r " full "] [(str (type r)) (vec (keys r))])"))
            (ev "[\"class clojure.lang.PersistentArrayMap\" [3 4 5 6 7 8 9]]"))))

;; Each chain against the unfused original: the same answer, the same operand
;; effects in the same order, and the same exception.
(ev "(deftype ChainMut [state]
       clojure.lang.ILookup
       (valAt [_ k] (get @state k))
       (valAt [_ k d] (get @state k d))
       clojure.lang.Associative
       (assoc [this k v] (swap! state assoc k v) this)
       (containsKey [_ k] (contains? @state k))
       (entryAt [_ k] (find @state k)))")
(ev "(defrecord ChainRec [a b])")
(define chain-receivers
  "[nil {} {:z 0} {:a 1 :b 2} (zipmap (map #(keyword (str \"k\" %)) (range 6)) (range))
    (zipmap (map #(keyword (str \"k\" %)) (range 7)) (range))
    (zipmap (range 6) (range)) (zipmap (range 7) (range)) (zipmap (range 8) (range))
    (zipmap (map #(keyword (str \"k\" %)) (range 62)) (range))
    (zipmap (map #(keyword (str \"k\" %)) (range 63)) (range))
    (zipmap (range 20) (range)) (sorted-map :y 1) (->ChainRec 1 2) (with-meta {:m 1} {:tag :x})
    [1 2] \"s\" 5 (->ChainMut (atom {:z 0}))]")
(define chain-shapes
  '("(fn [e events] (-> e (assoc :a (do (swap! events conj :a) 1)) (assoc :b (do (swap! events conj [:b (get e :a)]) 2))))"
    "(fn [e events] (-> e (assoc :a 1 :b (do (swap! events conj :b) 2)) (assoc :c (count events)) (assoc :d 4 :e 5)))"
    "(fn [e events] (-> e (assoc 0 (do (swap! events conj 0) :x)) (assoc 1 :y) (assoc 2 (do (swap! events conj 2) :z))))"
    "(fn [e events] (-> e (assoc :a 1) (assoc :b (if (map? e) (:a e) (throw (ex-info \"op\" {}))))))"
    "(fn [e events] (assoc (assoc (assoc e :a 1) :b 2) :c (do (swap! events conj (meta e)) 3)))"
    "(fn [e events] (-> e (assoc :a 1) (update :b (fn [v] (swap! events conj [:b v]) [v])) (dissoc :c) (assoc :d (do (swap! events conj :d) 4))))"
    "(fn [e events] (-> e (update :a (fnil inc 0)) (update :z (fnil conj []) (do (swap! events conj :arg) :x))))"
    "(fn [e events] (-> e (dissoc :a) (dissoc :b :z) (assoc :c (do (swap! events conj :c) 3))))"
    "(fn [e events] (-> e (assoc :a 1) (update :b (fn [v] (if (number? v) (inc v) (throw (ex-info \"upd\" {}))))) (assoc :c (do (swap! events conj :c) 3))))"
    "(fn [e events] (-> e (assoc :a 9) (update :b (fn [v] (swap! events conj [(get e :a) v]) 0)) (dissoc :y)))"
    "(fn [e events] (-> e (dissoc :a) (dissoc :b) (dissoc :m) (update :q (fn [v] (swap! events conj v) v))))"))
(define (chain-run shape . receivers)
  (ev (string-append
        "(let [f " shape "]
           (mapv (fn [e]
                   (let [events (atom [])
                         answer (try (let [r (f e events)]
                                       ;; A shape may answer a vector of maps.
                                       (let [state #(if (instance? ChainMut %) [:mut @(.-state %)] %)]
                                         [(if (vector? r) (mapv state r) (state r))
                                          (identical? r e) (meta r)]))
                                     (catch Throwable t [:threw (class t) (ex-message t)]))]
                     [answer @events]))
                 " (if (null? receivers) chain-receivers (car receivers)) "))")))
(for-each
  (lambda (shape)
    (set-optimize! #t) (set-direct-link-flag! #t)
    (let ((fused (chain-run shape)))
      (set-optimize! #f) (set-direct-link-flag! #f)
      (let ((plain (chain-run shape)))
        (unless (clj= fused plain)
          (printf "  fused: ~a\n  plain: ~a\n" (jolt-pr-str fused) (jolt-pr-str plain)))
        (ok (string-append "a fused chain matches the original: " shape) (clj= fused plain)))))
  chain-shapes)
(set-optimize! #t) (set-direct-link-flag! #t)
(ok "an all no-op chain returns its receiver"
    (eq? #t (ev "(let [f (fn [e] (-> e (assoc :a 1) (assoc :b 2)))
                       m {:a 1 :b 2}]
                   (identical? m (f m)))")))

;; An integer key finds a boxed number by its value (collections.ss amap-index), so
;; an edit beside one reads what an operand may have changed: such a chain is not
;; fused, on a literal either.
(define atomic-key-shapes
  '("(fn [a m] (-> m (assoc 5 :x) (assoc 6 (do (.set a 6) :y))))"
    "(fn [a m] (-> {a 1} (assoc 5 :x) (assoc 6 (do (.set a 6) :y))))"
    "(fn [a m] (let [m {a 1} m1 (assoc m 5 :x) y (do (.set a 6) :y)] (assoc m1 6 y)))"
    "(fn [a m] (-> m (assoc :b 1) (assoc :c (do (.set a 6) 2)) (dissoc 5)))"
    "(fn [a m] (-> m (dissoc 5) (assoc :c (do (.set a 6) 2)) (assoc :d 3)))"
    "(fn [a m] (-> {a 1} (dissoc 5) (assoc :c (do (.set a 6) 2)) (assoc :d 3)))"
    "(fn [a m] (-> m (update 5 (fnil inc 100)) (update 6 (fnil inc 200)) (assoc 7 (do (.set a 7) 3))))"
    "(fn [a m] (let [k (if (map? m) 5 6)] (-> m (update k (fnil inc 100)) (update k (fn [v] (.set a 6) (inc v))) (update k (fnil inc 200)))))"
    "(fn [a m] (cond-> m (map? m) (assoc 5 :x) (= 5 (.get a)) (assoc 6 (do (.set a 6) :y))))"
    "(fn [a m] (assoc-in (assoc-in {5 m} [5 5] :x) [5 6] (do (.set a 6) :y)))"))
(define (atomic-key-run shape)
  (ev (string-append "(let [f " shape " a (java.util.concurrent.atomic.AtomicLong. 5) r (f a {a 1})]
                        [(count r) (mapv #(if (map? %) (vec (vals %)) %) (vals r))])")))
(for-each
  (lambda (shape)
    (set-optimize! #t) (set-direct-link-flag! #t)
    (let ((fused (atomic-key-run shape)))
      (set-optimize! #f) (set-direct-link-flag! #f)
      (let ((plain (atomic-key-run shape)))
        (unless (clj= fused plain)
          (printf "  fused: ~a\n  plain: ~a\n" (jolt-pr-str fused) (jolt-pr-str plain)))
        (ok (string-append "a chain beside an atomic key matches the original: " shape) (clj= fused plain)))))
  atomic-key-shapes)
(set-optimize! #t) (set-direct-link-flag! #t)

;; assoc-in chains against the unfused original, with each receiver at the
;; root and one level down. A ChainMut answer is compared by its state, a
;; ChainKey by its number, and a record as a tagged map.
(define assoc-in-shapes
  '("(fn [e events] (-> e (assoc-in [:p :a] (do (swap! events conj :a) 1)) (assoc-in [:p :b] (do (swap! events conj [:b (get-in e [:p :a])]) 2))))"
    "(fn [e events] (-> e (assoc-in [:p :q :a] 1) (assoc-in [:p :r :b] (do (swap! events conj :r) 2)) (assoc-in [:p :q :c] 3)))"
    "(fn [e events] (let [k (if (map? e) :p 0)] (-> e (assoc-in [k :a] (do (swap! events conj k) 1)) (assoc-in [k :b] 2))))"
    "(fn [e events] (let [j :a k (if (map? e) :a 0)] (-> e (assoc-in [:p j] 1) (assoc-in [:p k] (do (swap! events conj k) 2)))))"
    "(fn [e events] (-> e (assoc-in [:p :x] :new) (assoc-in [:p :x] (do (swap! events conj :x) :old))))"
    "(fn [e events] (-> e (assoc-in [:p :a] 1) (assoc-in [:p :b] (if (map? (:p e)) 2 (throw (ex-info \"op\" {}))))))"
    "(fn [e events] (-> e (assoc-in [:a] 1) (assoc-in [:b] (do (swap! events conj (meta e)) 2))))"
    "(fn [e events] (let [k (if (map? e) (->ChainKey 3) 0)] (-> e (assoc-in [k :a] 1) (assoc-in [k :b] (do (swap! events conj @chain-log) 2)))))"
    "(fn [e events] (-> e (assoc-in [7 :a] 1) (assoc-in [7 :b] (do (swap! events conj @chain-log) 2))))"))
(ev "(require (quote clojure.walk))")
;; A key whose equality logs, and whose hashes all collide with 7's: looking
;; one up, or 7, calls user code in any map that holds one.
(ev "(def chain-log (atom []))")
(ev "(deftype ChainKey [n]
       clojure.lang.IHashEq
       (hasheq [_] (hash 7))
       Object
       (equals [_ o] (swap! chain-log conj n) (and (instance? ChainKey o) (= n (.-n o))))
       (hashCode [_] 7))")
(define (assoc-in-run shape)
  (ev (string-append
        "(let [f " shape "
               mut (fn [x] (clojure.walk/postwalk #(cond (instance? ChainMut %) [:mut @(.-state %)]
                                                         (instance? ChainKey %) [:key (.-n %)]
                                                         :else %)
                                                   (clojure.walk/prewalk #(if (record? %) (into {::record (type %)} %) %) x)))
               receivers " chain-receivers "]
           (mapv (fn [e]
                   (let [events (atom [])
                         _ (reset! chain-log [])
                         answer (try (let [r (f e events)]
                                       [(mut r) (identical? r e) (meta r) (meta (:p r))])
                                     (catch Throwable t
                                       [:threw (class t) (clojure.string/replace (str (ex-message t)) #\"0x[0-9a-f]+\" \"\")]))]
                     [answer @events @chain-log]))
                 (concat receivers (map (fn [r] {:p r}) receivers)
                         [{:p {:q {:z 1}}} {:p {:q (->ChainRec 1 2)}} {:p (with-meta {:x :old} {:tag :p})}
                          (into {} (map (fn [i] [(->ChainKey i) {}])) (range 10))])))")))
(for-each
  (lambda (shape)
    (set-optimize! #t) (set-direct-link-flag! #t)
    (let ((fused (assoc-in-run shape)))
      (set-optimize! #f) (set-direct-link-flag! #f)
      (let ((plain (assoc-in-run shape)))
        (unless (clj= fused plain)
          (printf "  fused: ~a\n  plain: ~a\n" (jolt-pr-str fused) (jolt-pr-str plain)))
        (ok (string-append "a fused assoc-in chain matches the original: " shape) (clj= fused plain)))))
  assoc-in-shapes)
(set-optimize! #t) (set-direct-link-flag! #t)
(ok "an all no-op assoc-in chain returns its receiver"
    (eq? #t (ev "(let [f (fn [e] (-> e (assoc-in [:p :a] 1) (assoc-in [:p :b] 2)))
                       m {:p {:a 1 :b 2}}]
                   (identical? m (f m)))")))

;; update's root is read once at entry, as the JVM reads each call's function
;; before its arguments.
(ok "a mixed chain applies the update it read at entry"
    (ev "(let [original (var-get #'clojure.core/update)
               seen (atom [])
               other (fn [m k f & args] (swap! seen conj k) (apply original m k f args))
               edit (fn [m] (-> m (update :a (fn [_] (alter-var-root #'clojure.core/update (constantly other)) 1))
                                  (update :b (constantly 2))))]
           (try
             (and (= {:a 1 :b 2} (edit {})) (= [] @seen))
             (finally (alter-var-root #'clojure.core/update (constantly original)))))"))
(ok "a redefined update at entry takes the original calls"
    (ev "(let [edit (fn [m] (-> m (assoc :a 1) (update :b inc) (dissoc :c)))
               seen (atom [])
               original (var-get #'clojure.core/update)]
           (with-redefs [clojure.core/update (fn [m k f & args] (swap! seen conj k) (apply original m k f args))]
             (and (= {:a 1 :b 3} (edit {:b 2 :c 0}))
                  (= [:b] @seen))))"))

;; --- let-threaded edit chains (jolt.passes.edit-chains) ---------------------
(set-optimize! #t) (set-direct-link-flag! #t)
(let ((plain (chain-code "(fn [m x y] (let [a (assoc m :w x) b (assoc a :x y)] (assoc b :y 3)))"))
      (between (chain-code "(fn [m x y] (let [a (assoc m :w x) z (+ x y) b (assoc a :x z)] (assoc b :y 3)))"))
      (proven (chain-code "(fn [x] (let [m {:z 1} a (assoc m :a x) b (assoc a :b 2)] (assoc b :c 3)))"))
      (mid-end (chain-code "(fn [m x y] (let [a (assoc m :w x) z (+ x y) b (assoc a :x z) c (assoc b :y 3)] [z c]))"))
      (two-seq (chain-code "(fn [m1 m2] (let [a (assoc m1 :a 1) b (assoc a :b 2) c (assoc m2 :c 3) d (assoc c :d 4)] [b d]))"))
      (rebind (chain-code "(fn [m x y] (let [m (assoc m :w x) m (assoc m :x y)] (assoc m :y 3)))"))
      (mixed (chain-code "(fn [m x] (let [a (update m :a inc) b (assoc a :b x)] (dissoc b :c)))"))
      (hybrid (chain-code "(fn [m x] (let [a (-> m (assoc :a x) (assoc :b 2))] (assoc a :c 3)))")))
  (ok "let-threaded assoc chain fuses with one guard and a miss lane"
      (and (= 1 (count-occ plain "(jolt-edit-chain-safe? ")) (has? plain "(jolt-assoc ")
           (has? plain "(jolt-assoc3 ") (not (has? plain "jolt-truthy?"))))
  (ok "let-threaded chain with unrelated binding between steps fuses"
      (and (= 1 (count-occ between "(jolt-edit-chain-safe? ")) (has? between "(jolt-assoc ")
           (not (has? between "jolt-truthy?"))))
  (ok "let-threaded chain on a let-bound map literal fuses without a guard"
      (and (has? proven "(jolt-assoc ") (not (has? proven "jolt-edit-chain-safe?"))))
  (ok "let-threaded chain ending in a binding with an intervening binding fuses"
      (and (= 1 (count-occ mid-end "(jolt-edit-chain-safe? ")) (has? mid-end "(jolt-assoc ")))
  (ok "two sequential chains in one let both fuse"
      (and (= 2 (count-occ two-seq "(jolt-edit-chain-safe? ")) (= 2 (count-occ two-seq "(jolt-assoc "))))
  (ok "let-threaded chain rebinding the same local name fuses"
      (and (= 1 (count-occ rebind "(jolt-edit-chain-safe? ")) (has? rebind "(jolt-assoc ")))
  (ok "let-threaded mixed chain with update in the first slot fuses and open-codes var updaters"
      (and (= 1 (count-occ mixed "(jolt-edit-chain-safe? ")) (= 1 (count-occ mixed "(jolt-update-root? "))
           (has? mixed "(jolt-assoc ") (has? mixed "(jolt-dissoc2 ")
           (has? mixed "(jolt-n-inc ") (not (has? mixed "jolt-truthy?"))))
  (ok "hybrid -> and let-threaded chain fuses under one guard"
      (and (= 1 (count-occ hybrid "(jolt-edit-chain-safe? ")) (has? hybrid "(jolt-assoc "))))

(set-direct-link-flag! #f)
(ok "let-threaded chain fuses without direct linking too"
    (let ((e (chain-code "(fn [m x y] (let [a (assoc m :w x) b (assoc a :x y)] (assoc b :y 3)))")))
      (and (= 1 (count-occ e "(jolt-edit-chain-safe? ")) (has? e "(jolt-assoc "))))
(set-direct-link-flag! #t)

;; Non-fusion cases for let-threaded chains.
(for-each
  (lambda (case)
    (ok (car case) (not (has? (chain-code (cadr case)) "jolt-edit-chain-safe?"))))
  '(("an intermediate read in the body does not fuse"
     "(fn [m] (let [a (assoc m :a 1) b (assoc a :b 2)] [b a]))")
    ("an intermediate used as both receiver and value does not fuse"
     "(fn [m] (let [a (assoc m :a 1)] (assoc a :b a)))")
    ("an intermediate read by an intervening binding does not fuse"
     "(fn [m] (let [a (assoc m :a 1) z (:a a)] (assoc a :b z)))")
    ("an intermediate captured by a closure does not fuse"
     "(fn [m] (let [a (assoc m :a 1) f (fn [] a) b (assoc a :b 2)] [b f]))")
    ("an intermediate captured only in a dead closure branch does not fuse"
     "(fn [m] (let [a (assoc m :a 1) f (fn [] (if false a 0)) b (assoc a :b 2)] [b f]))")
    ("a let chain does not cross an if"
     "(fn [m flag] (let [a (assoc m :a 1)] (if flag (assoc a :b 2) :other)))")
    ("a let chain does not cross a do"
     "(fn [m f] (let [a (assoc m :a 1)] (do (f) (assoc a :b 2))))")
    ("a let chain does not cross a loop"
     "(fn [m] (let [a (assoc m :a 1)] (loop [i 0 acc a] (if (< i 1) (recur (inc i) (assoc acc :b i)) acc))))")
    ("a let chain does not cross a nested let"
     "(fn [m] (let [a (assoc m :a 1)] (let [b (assoc a :b 2)] b)))")
    ("a repeated key across let keeps the steps apart"
     "(fn [m] (let [a (assoc m :a 1)] (assoc a :a 2)))")
    ("a lone dissoc and assoc across let saves no copy"
     "(fn [m x] (let [a (dissoc m :a)] (assoc a :b x)))")))

;; A letrec node is never let-threaded even when its bindings are single-use edit steps.
(let* ((fuse-pass (var-deref "jolt.passes.edit-chains" "fuse-edit-chains"))
       (ir (jolt-assoc (fact-ir "(let* [a (assoc {} :a 1)] (assoc a :b 2))")
                       (fact-kw 'letrec) #t))
       (out (jolt-invoke1 fuse-pass ir)))
  (ok "letrec let bindings are not fused"
      (equal? (jolt-count (ir-at out '(bindings))) 1)))

;; When facts analysis gives up (node budget exceeded), let-threaded fusion is
;; skipped while direct -> chains still fuse.
(let* ((pad (let loop ((i 0) (acc "")) (if (= i 3000) acc (loop (+ i 1) (string-append acc " (+ x 1)")))))
       (src (string-append "(fn [m x] (do" pad " [(let [a (assoc m :a 1)] (assoc a :b 2)) (-> m (assoc :c 3) (assoc :d 4))]))"))
       (e (chain-code src)))
  (ok "incomplete facts skips let fusion but still fuses direct -> chains"
      (and (equal? 0 (jolt-count (facts-for src)))
           (= 1 (count-occ e "(jolt-edit-chain-safe? ")))))

;; Pass-skip modes stay skipped for let-threaded chains.
(let ((debug! (var-deref "jolt.backend-scheme" "set-debug-locals!")))
  (debug! #t)
  (ok "debug-locals skips let-threaded fusion"
      (not (has? (chain-code "(fn [m] (let [a (assoc m :a 1) b (assoc a :b 2)] (assoc b :c 3)))")
                 "jolt-edit-chain-safe?")))
  (debug! #f))
(set-optimize! #f) (set-direct-link-flag! #f)
(ok "optimize-off skips let-threaded fusion"
    (not (has? (chain-code "(fn [m] (let [a (assoc m :a 1) b (assoc a :b 2)] (assoc b :c 3)))")
               "jolt-edit-chain-safe?")))
(set-optimize! #t) (set-direct-link-flag! #t)

;; Proven map that drops and adds through let still keeps the room test.
(let ((full "(let [m {1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8} a (dissoc m 1) b (dissoc a 2)] (assoc b 9 9))"))
  (ok "a proven let chain that drops and adds keeps the room test"
      (has? (chain-code (string-append "(fn [] " full ")")) "(jolt-edit-chain-safe? "))
  (ok "a proven let chain that drops and adds stays an array map"
      (clj= (ev (string-append "(let [r " full "] [(str (type r)) (vec (keys r))])"))
            (ev "[\"class clojure.lang.PersistentArrayMap\" [3 4 5 6 7 8 9]]"))))

;; Semantic edge cases: shadowing, intervening bindings, multi-use tail,
;; and update root redefinition.
(ok "let chain preserves shadowing of operand and base names"
    (clj= (ev "(let [f (fn [m x] (let [a (assoc m :a x) x (+ x 10) m :shadow b (assoc a :b x)] (assoc b :c m)))]
                 (f {:z 0} 1))")
          (ev "{:z 0 :a 1 :b 11 :c :shadow}")))
(ok "let chain ending in a binding keeps intervening bindings visible to body"
    (clj= (ev "(let [f (fn [m x] (let [a (assoc m :a x) z (+ x 5) b (assoc a :b z) c (assoc b :c 3)] [z c]))]
                 (f {:z 0} 1))")
          (ev "[6 {:z 0 :a 1 :b 6 :c 3}]")))
(ok "a multi-use earlier binding still allows the single-use tail to fuse"
    (let ((src "(fn [m] (let [a (assoc m :a 1) z (:a a) b (assoc a :b z)] (assoc b :c 3)))"))
      (and (= 1 (count-occ (chain-code src) "(jolt-edit-chain-safe? "))
           (clj= (ev (string-append "(" src " {:z 0})")) (ev "{:z 0 :a 1 :b 1 :c 3}")))))
(ok "interleaved chains in one let both fuse"
    (let* ((src "(fn [m1 m2] (let [a1 (assoc m1 :a 1) b1 (assoc m2 :x 10) a2 (assoc a1 :b 2) b2 (assoc b1 :y 20)] [a2 b2]))")
           (e (chain-code src)))
      (and (= 2 (count-occ e "(jolt-edit-chain-safe? "))
           (= 2 (count-occ e "(jolt-assoc "))
           (clj= (ev (string-append "(" src " {:z 0} {:w 0})"))
                 (ev "[{:z 0 :a 1 :b 2} {:w 0 :x 10 :y 20}]")))))
(ok "an invalid first chain in a let does not block a later valid chain from fusing"
    (let* ((src "(fn [m1 m2] (let [a (assoc m1 :a 1) b (assoc a :a 2) c (assoc m2 :x 1) d (assoc c :y 2)] [b d]))")
           (e (chain-code src)))
      (and (= 1 (count-occ e "(jolt-edit-chain-safe? "))
           (= 1 (count-occ e "(jolt-assoc "))
           (clj= (ev (string-append "(" src " {:z 0} {:w 0})"))
                 (ev "[{:z 0 :a 2} {:w 0 :x 1 :y 2}]")))))
(ok "three chains in one let, one ending in the body, all fuse"
    (let* ((src "(fn [m1 m2 m3] (let [a (assoc m1 :a 1) p (assoc m2 :p 1) b (assoc a :b 2) x (assoc m3 :x 1) q (assoc p :q 2) y (assoc x :y 2)] [b q (assoc y :z 3)]))")
           (e (chain-code src)))
      (and (= 3 (count-occ e "(jolt-edit-chain-safe? "))
           (clj= (ev (string-append "(" src " {} {} {})"))
                 (ev "[{:a 1 :b 2} {:p 1 :q 2} {:x 1 :y 2 :z 3}]")))))
(ok "a repeated key splits a linked chain into fused segments"
    (let* ((src "(fn [m] (let [a (assoc m :a 1) b (assoc a :b 2) c (assoc b :a 3) d (assoc c :c 4)] d))")
           (e (chain-code src)))
      (and (= 2 (count-occ e "(jolt-edit-chain-safe? "))
           (clj= (ev (string-append "(" src " {:z 0})")) (ev "{:z 0 :a 3 :b 2 :c 4}")))))
(ok "a segment that saves no copy is skipped and the rest of the chain still fuses"
    (let* ((src "(fn [m] (let [a (dissoc m :a) b (assoc a :a 1) c (assoc b :b 2)] (assoc c :c 3)))")
           (e (chain-code src)))
      (and (= 1 (count-occ e "(jolt-edit-chain-safe? "))
           (clj= (ev (string-append "(" src " {:a 0 :z 0})")) (ev "{:z 0 :a 1 :b 2 :c 3}")))))
(let* ((binder-uses (var-deref "jolt.passes.facts" "binder-uses"))
       (f (facts-for "(fn* ([m] (let* [a (assoc m :a 1) b (assoc a :b 2) c (assoc m :c 3) f (fn* ([] c))] [b b f])))"))
       (bu (jolt-invoke1 binder-uses f)))
  (ok "facts/binder-uses maps uncaptured binders to their use paths and drops captured ones"
      (and (clj= (jolt-get bu (ir-path '(arities 0 body bindings 0 0)) jolt-nil)
                 (jolt-hash-set (ir-path '(arities 0 body bindings 1 1 args 0))))
           (= 2 (jolt-count (jolt-get bu (ir-path '(arities 0 body bindings 1 0)) jolt-nil)))
           (jolt-nil? (jolt-get bu (ir-path '(arities 0 body bindings 2 0)) jolt-nil))
           (jolt-nil? (jolt-invoke1 binder-uses (jolt-hash-map))))))
(ok "a let-threaded mixed chain honors with-redefs on update at entry"
    (ev "(let [edit (fn [m] (let [a (update m :b inc) b (assoc a :a 1)] (dissoc b :c)))
               seen (atom [])
               original (var-get #'clojure.core/update)]
           (with-redefs [clojure.core/update (fn [m k f & args] (swap! seen conj k) (apply original m k f args))]
             (and (= {:a 1 :b 3} (edit {:b 2 :c 0}))
                  (= [:b] @seen))))"))
;; A later slot reads update's root after the earlier bindings ran, so a let
;; chain is not fused through it: an entry read would come too early.
(ok "an update in a later let slot applies the root an earlier binding installed"
    (ev "(let [original (var-get #'clojure.core/update)
               seen (atom [])
               other (fn [m k f & args] (swap! seen conj k) (apply original m k f args))
               edit (fn [m] (let [a (assoc m :a (do (alter-var-root #'clojure.core/update (constantly other)) 1))]
                              (update a :b (constantly 2))))]
           (try
             (and (= {:a 1 :b 2} (edit {})) (= [:b] @seen))
             (finally (alter-var-root #'clojure.core/update (constantly original)))))"))

;; Differential test of let-threaded shapes over all 19 chain-receivers.
(define let-chain-shapes
  '("(fn [e events] (let [a (assoc e :a (do (swap! events conj :a) 1)) b (assoc a :b (do (swap! events conj [:b (get e :a)]) 2))] (assoc b :c 3)))"
    "(fn [e events] (let [a (assoc e :a (do (swap! events conj :a) 1)) z (do (swap! events conj [:mid (get e :a)]) (+ 10 (count @events))) b (assoc a :b z)] (assoc b :c (do (swap! events conj :c) 3))))"
    "(fn [e events] (let [x 5 a (assoc e :a x) x (do (swap! events conj :shadow) (+ x 10)) b (assoc a :b x)] (assoc b :c x)))"
    "(fn [e events] (let [a (assoc e :a (do (swap! events conj :a) 1)) z (if (map? e) (do (swap! events conj :z) 9) (throw (ex-info \"mid\" {}))) b (assoc a :b z) c (assoc b :c 3)] (do (swap! events conj z) c)))"
    "(fn [e events] (let [a (assoc e 0 (do (swap! events conj 0) :x)) b (assoc a 1 :y)] (assoc b 2 (do (swap! events conj 2) :z))))"
    "(fn [e events] (let [a (update e :b (fn [v] (swap! events conj [:b v]) [v])) b (assoc a :a 1) c (dissoc b :c)] (assoc c :d (do (swap! events conj :d) 4))))"
    "(fn [e events] (let [a (update e :z (fnil conj []) (do (swap! events conj :arg) :x)) _ (swap! events conj :between) b (assoc a :a 1)] (assoc b :c 3)))"
    "(fn [e events] (let [a (assoc e :a 1) b (update a :b (fn [v] (if (number? v) (inc v) (throw (ex-info \"upd\" {})))))] (assoc b :c (do (swap! events conj :c) 3))))"
    "(fn [e events] (let [a (dissoc e :a) b (dissoc a :b :z)] (assoc b :c (do (swap! events conj :c) 3))))"
    "(fn [e events] (let [a (assoc e :a (do (swap! events conj :a) 1)) z (get a :a) b (assoc a :b z)] (assoc b :c (do (swap! events conj :c) 3))))"
    "(fn [e events] (let [a (assoc e :a (do (swap! events conj :a) 1)) p (assoc e :p (do (swap! events conj :p) 1)) b (assoc a :b (do (swap! events conj :b) 2)) q (assoc p :q (do (swap! events conj :q) 2))] [b (assoc q :r 3)]))"
    "(fn [e events] (let [a (assoc e :a (do (swap! events conj :a) 1)) b (assoc a :b 2) c (assoc b :a (do (swap! events conj :a2) 3)) d (assoc c :c 4)] (assoc d :d (do (swap! events conj :d) 5))))"
    "(fn [e events] (let [a (update e :a (fn [v] (swap! events conj [:a v]) v)) b (assoc a :b 1) p (update e :p (fn [v] (swap! events conj [:p v]) v)) q (assoc p :q 1)] [b q]))"))
(for-each
  (lambda (shape)
    (set-optimize! #t) (set-direct-link-flag! #t)
    (let ((fused (chain-run shape)))
      (set-optimize! #f) (set-direct-link-flag! #f)
      (let ((plain (chain-run shape)))
        (unless (clj= fused plain)
          (let loop ((i 0))
            (when (< i (jolt-count fused))
              (unless (clj= (jolt-nth fused i) (jolt-nth plain i))
                (printf "  receiver ~a\n  fused: ~a\n  plain: ~a\n" i
                        (jolt-pr-str (jolt-nth fused i)) (jolt-pr-str (jolt-nth plain i))))
              (loop (+ i 1)))))
        (ok (string-append "a fused let chain matches the original: " shape) (clj= fused plain)))))
  let-chain-shapes)
(set-optimize! #t) (set-direct-link-flag! #t)
(ok "an all no-op let chain returns its receiver"
    (eq? #t (ev "(let [f (fn [e] (let [a (assoc e :a 1)] (assoc a :b 2)))
                       m {:a 1 :b 2}]
                   (identical? m (f m)))")))

;; --- later-slot updates and same-key updates (jolt.passes.edit-chains) -------
;; A later let slot's update reads update's root where its slot runs; the
;; chain fuses through it. Updates of one key thread its value and land as
;; one assoc; a local key is tested at entry with jolt-edit-slot-safe?.
(set-optimize! #t) (set-direct-link-flag! #t)
(let ((later (chain-code "(fn [m] (let [a (assoc m :a 1)] (update a :b inc)))"))
      (both (chain-code "(fn [m] (let [a (update m :a inc)] (update a :b inc)))"))
      (same (chain-code "(fn [m] (-> m (update :a inc) (update :a inc)))"))
      (penpot (chain-code "(fn [result head approx segment skip? close?]
                             (cond-> result (not skip?) (update head conj approx) close? (update head conj segment)))")))
  (ok "a later let slot's update fuses and reads the root at its slot"
      (and (= 1 (count-occ later "(jolt-edit-chain-safe? ")) (= 1 (count-occ later "(jolt-update-root? "))
           (has? later "(jolt-assoc ")))
  (ok "updates in two let slots read the root at entry and at the later slot"
      (and (= 1 (count-occ both "(jolt-edit-chain-safe? ")) (= 2 (count-occ both "(jolt-update-root? "))))
  (ok "updates of one literal key land as one assoc"
      (and (= 1 (count-occ same "(jolt-edit-chain-safe? ")) (has? same "(jolt-edit-fresh ")
           (= 1 (count-occ same "(jolt-assoc3 ")) (= 2 (count-occ same "(jolt-n-inc "))))
  (ok "cond-> updates of one local key test the slot and land once"
      (and (= 1 (count-occ penpot "(jolt-edit-slot-safe? ")) (has? penpot "(jolt-assoc-when ")
           (has? penpot "(jolt-edit-fresh "))))
(for-each
  (lambda (case)
    (ok (car case) (not (has? (chain-code (cadr case)) "jolt-edit-"))))
  '(("a local key rebound between let slots keeps the steps apart"
     "(fn [m k] (let [a (update m k inc) k :z] (update a k inc)))")
    ("a local key beside a literal key keeps the steps apart"
     "(fn [m k] (-> m (update k inc) (update :a inc)))")
    ("two local keys keep the steps apart"
     "(fn [m j k] (-> m (update j inc) (update k inc)))")
    ("an update and a dissoc of one key keep the steps apart"
     "(fn [m] (-> m (update :a inc) (dissoc :a) (update :a inc)))")
    ("an assoc of a local key keeps the steps apart"
     "(fn [m k] (-> m (assoc k 1) (assoc k 2)))")))
(define same-key-receivers
  (string-append "(into " chain-receivers " [[] [1 2 3] [[1] [2]] (with-meta [0 0] {:v 1}) (subvec [1 2 3] 1)])"))
(define same-key-shapes
  '("(fn [e events] (-> e (update :a (fnil inc 0)) (update :a (fn [v] (swap! events conj [:a v]) (* 2 v)))))"
    "(fn [e events] (-> e (update :a (fnil inc 0)) (update :a dec)))"
    "(fn [e events] (-> e (update :a (constantly 1)) (update :a (constantly nil))))"
    "(fn [e events] (-> e (update :a (fnil inc 0)) (update :b (fnil inc 0)) (update :a (fn [v] (swap! events conj (get e :b)) v))))"
    "(fn [e events] (let [k (if (vector? e) 1 :a)] (-> e (update k (fn [v] (swap! events conj [:u1 v]) (if (number? v) (inc v) 1))) (update k (fn [v] (swap! events conj [:u2 v]) v)))))"
    "(fn [e events] (let [k (cond (vector? e) (count e) (map? e) :a :else 0)] (-> e (update k (fnil inc 0)) (update k (fn [v] (swap! events conj v) v)))))"
    "(fn [e events] (let [k (if (vector? e) 5 \"s\")] (-> e (update k (fn [v] (swap! events conj :u1) v)) (update k (fn [v] (swap! events conj :u2) v)))))"
    "(fn [e events] (let [k (if (vector? e) 0 :a)] (cond-> e (do (swap! events conj :t1) true) (update k (fnil conj []) (do (swap! events conj :v1) 1)) (map? e) (update k (fnil conj []) 2))))"
    "(fn [e events] (let [k (if (vector? e) 0 :a)] (cond-> e false (update k (fnil conj []) 1) (do (swap! events conj :t2) true) (update k (fnil conj []) 2) nil (update k inc))))"
    "(fn [e events] (cond-> e (some? e) (assoc :x 1) (do (swap! events conj :t) true) (update :b (fnil inc 0)) true (update :c (fn [v] (swap! events conj [:c v]) v))))"
    "(fn [e events] (let [a (assoc e :a (do (swap! events conj :a) 1)) b (update a :b (fnil inc 0)) c (assoc b :c (count @events))] (update c :b (fn [v] (swap! events conj v) v))))"))
(for-each
  (lambda (shape)
    (set-optimize! #t) (set-direct-link-flag! #t)
    (let ((fused (chain-run shape same-key-receivers)))
      (set-optimize! #f) (set-direct-link-flag! #f)
      (let ((plain (chain-run shape same-key-receivers)))
        (unless (clj= fused plain)
          (printf "  fused: ~a\n  plain: ~a\n" (jolt-pr-str fused) (jolt-pr-str plain)))
        (ok (string-append "a fused same-key or later-slot chain matches the original: " shape) (clj= fused plain)))))
  same-key-shapes)
(set-optimize! #t) (set-direct-link-flag! #t)
(ok "a later cond-> clause applies the update root an earlier clause installed"
    (ev "(let [original (var-get #'clojure.core/update)
               seen (atom [])
               other (fn [m k f & args] (swap! seen conj k) (apply original m k f args))
               edit (fn [m] (cond-> m true (assoc :x 1)
                                      (do (alter-var-root #'clojure.core/update (constantly other)) true) (update :b inc)
                                      true (assoc :y 2)))]
           (try
             (and (= {:x 1 :b 2 :y 2} (edit {:b 1})) (= [:b] @seen))
             (finally (alter-var-root #'clojure.core/update (constantly original)))))"))
(ok "an update that changes a key and one that restores it still copy the map"
    (eq? #f (ev "(let [m {:a 1 :b 2}] (identical? m (-> m (update :a inc) (update :a dec))))")))

;; --- cond-> chains (jolt.passes.edit-chains) -------------------------------
;; cond-> threads one local through (if test (edit g ...) g) slots. The clause
;; edits fuse like a let-threaded chain, each behind its test's flag.
(set-optimize! #t) (set-direct-link-flag! #t)
(let ((literal (chain-code "(fn [f s] (cond-> {} f (assoc :filter f) s (assoc :order-specs s)))"))
      (param (chain-code "(fn [m a b] (cond-> m a (assoc :x a) b (assoc :y b)))"))
      (updated (chain-code "(fn [m a b] (cond-> m a (update :x inc) b (assoc :y b)))"))
      (dropped (chain-code "(fn [m a b c] (cond-> m a (dissoc :x) b (dissoc :y) c (dissoc :z)))"))
      (long (chain-code "(fn [m a] (cond-> {} a (assoc :a 1) a (assoc :b 2) a (assoc :c 3) a (assoc :d 4) a (assoc :e 5)))")))
  (ok "a cond-> chain on a map literal is one assoc-when with no test"
      (and (= 1 (count-occ literal "(jolt-assoc-when ")) (not (has? literal "jolt-edit-chain-safe?"))
           (not (has? literal "jolt-assoc3"))))
  (ok "a cond-> chain on a parameter tests it once and keeps a per-clause miss lane"
      (and (= 1 (count-occ param "(jolt-edit-chain-safe? ")) (has? param "(jolt-assoc-when ")
           (has? param "(jolt-assoc3 ")))
  (ok "a cond-> chain whose first clause updates tests update's root"
      (and (has? updated "(jolt-update-root? ") (has? updated "(jolt-assoc-when ")))
  (ok "a cond-> dissoc chain is one dissoc-when"
      (= 1 (count-occ dropped "(jolt-dissoc-when ")))
  (ok "a long cond-> chain groups by four"
      (= 2 (count-occ long "(jolt-assoc-when "))))
(for-each
  (lambda (case)
    (ok (car case) (not (has? (chain-code (cadr case)) "-when "))))
  '(("one cond-> clause is not a chain" "(fn [m a] (cond-> m a (assoc :a 1)))")
    ("a repeated cond-> key keeps the clauses apart" "(fn [m a b] (cond-> m a (assoc :a 1) b (assoc :a 2)))")
    ("a computed cond-> key keeps the clauses apart" "(fn [m k a b] (cond-> m a (assoc k 1) b (assoc :b 2)))")
    ("an update and a dissoc save no copy" "(fn [m a b] (cond-> m a (update :x inc) b (dissoc :y)))")
    ("a test that reads the threaded map keeps the clauses apart"
     "(fn [m a] (let [g m g (if a (assoc g :a 1) g)] (if (:a g) (assoc g :b 2) g)))")
    ("an else branch that is not the threaded map keeps the clauses apart"
     "(fn [m n a b] (let [g (if a (assoc m :a 1) n)] (if b (assoc g :b 2) g)))")))
(define cond-chain-shapes
  '("(fn [e events] (cond-> e (map? e) (assoc :a (do (swap! events conj :a) 1)) (do (swap! events conj :t2) true) (assoc :b (do (swap! events conj [:b (get e :a)]) 2))))"
    "(fn [e events] (cond-> e (do (swap! events conj :t1) false) (assoc :a 1) (some? e) (assoc :b 2) nil (assoc :c (do (swap! events conj :c) 3))))"
    "(fn [e events] (cond-> e (do (swap! events conj :t) true) (update :a (fn [v] (swap! events conj [:a v]) [v])) (map? e) (assoc :b 2)))"
    "(fn [e events] (cond-> e (do (swap! events conj :t) (map? e)) (update :a (fnil inc 0)) (some? e) (assoc :b (do (swap! events conj :b) 2)) false (assoc :c 3)))"
    "(fn [e events] (cond-> e true (dissoc :a) (map? e) (dissoc :b) (do (swap! events conj :t) true) (dissoc :z)))"
    "(fn [e events] (cond-> e (map? e) (-> (assoc :a 1) (assoc :b (do (swap! events conj :b) 2))) (number? (:a e)) (assoc :c 3) false (assoc :d 4)))"
    "(fn [e events] (cond-> e true (assoc :a 1) (if (map? e) true (throw (ex-info \"t\" {}))) (assoc :b 2)))"
    "(fn [e events] (cond-> e true (assoc :a 1) true (assoc :b (if (map? e) 2 (throw (ex-info \"v\" {}))))))"
    "(fn [e events] (cond-> e (some? e) (assoc :a 1) (do (swap! events conj :t) true) (dissoc :b) (map? e) (assoc :c 3) true (dissoc :d :a)))"
    "(fn [e events] (cond-> e (map? e) (assoc :a 1) true (update :b (fnil inc 0)) true (assoc :c 3) (do (swap! events conj :t) true) (assoc :d 4)))"
    "(fn [e events] (cond-> e (nil? e) (assoc :a 1) (vector? e) (assoc :b 2) (string? e) (assoc :c 3) (number? e) (assoc :d 4) (map? e) (assoc :e 5) true (assoc :f (count @events))))"
    "(fn [e events] [(cond-> {:z 0} (map? e) (assoc :a e) (do (swap! events conj :t) (vector? e)) (assoc :b 2) (nil? e) (assoc :c 3))
                    (cond-> {} (map? e) (assoc :a 1) (nil? e) (assoc :b 2) true (assoc :c 3) (vector? e) (assoc :d 4) (string? e) (assoc :e 5) true (assoc :f (count @events)))])"))
(for-each
  (lambda (shape)
    (set-optimize! #t) (set-direct-link-flag! #t)
    (let ((fused (chain-run shape)))
      (set-optimize! #f) (set-direct-link-flag! #f)
      (let ((plain (chain-run shape)))
        (unless (clj= fused plain)
          (printf "  fused: ~a\n  plain: ~a\n" (jolt-pr-str fused) (jolt-pr-str plain)))
        (ok (string-append "a fused cond-> chain matches the original: " shape) (clj= fused plain)))))
  cond-chain-shapes)
(set-optimize! #t) (set-direct-link-flag! #t)
(ok "a cond-> chain whose every clause is skipped returns its receiver"
    (eq? #t (ev "(let [f (fn [e a] (cond-> e a (assoc :a 1) a (assoc :b 2)))
                       m {:z 1}]
                   (identical? m (f m false)))")))
(ok "a cond-> chain reads update's root after the first clause's test"
    (ev "(let [original (var-get #'clojure.core/update)
               seen (atom [])
               other (fn [m k f & args] (swap! seen conj k) (apply original m k f args))
               edit (fn [m] (cond-> m (do (alter-var-root #'clojure.core/update (constantly other)) true) (update :a inc)
                                      true (assoc :b 2)))]
           (try
             (and (= {:a 2 :b 2} (edit {:a 1})) (= [:a] @seen))
             (finally (alter-var-root #'clojure.core/update (constantly original)))))"))

(set-optimize! #f)
(set-direct-link-flag! #f)

(printf "~a/~a passed~n" (- total fails) total)
(exit (if (zero? fails) 0 1))
