;; Targeted tests for Track 1: builtin-type protocol dispatch fast path
;; (proto-host-kind, proto-host-vtables, proto-host-vtable-ref/-set!,
;; and emit-proto-site-call's builtin branch).
(ns protocol-host-vtable)

(def failures (atom 0))

(defn check [label got want]
  (if (= got want)
    true
    (do (swap! failures inc)
        (println "FAIL:" label "\n  want:" (pr-str want) "\n  got: " (pr-str got))
        false)))

;; --- 1. Concrete dispatch across all builtin kinds (cold + warm) -------------

(defprotocol KindP
  (kind-tag [x])
  (kind-tag2 [x y]))

(extend-protocol KindP
  String
  (kind-tag [x] [:str x])
  (kind-tag2 [x y] [:str x y])

  clojure.lang.Keyword
  (kind-tag [x] [:kw x])
  (kind-tag2 [x y] [:kw x y])

  clojure.lang.MapEntry
  (kind-tag [x] [:map-entry (key x) (val x)])
  (kind-tag2 [x y] [:map-entry (key x) y])

  clojure.lang.APersistentVector$SubVector
  (kind-tag [x] [:subvec (vec x)])
  (kind-tag2 [x y] [:subvec (count x) y])

  clojure.lang.PersistentVector
  (kind-tag [x] [:vec (count x)])
  (kind-tag2 [x y] [:vec (count x) y])

  clojure.lang.PersistentArrayMap
  (kind-tag [x] [:amap (count x)])
  (kind-tag2 [x y] [:amap (count x) y])

  clojure.lang.PersistentHashMap
  (kind-tag [x] [:hmap (count x)])
  (kind-tag2 [x y] [:hmap (count x) y])

  clojure.lang.PersistentHashSet
  (kind-tag [x] [:set (count x)])
  (kind-tag2 [x y] [:set (count x) y])

  clojure.lang.PersistentList
  (kind-tag [x] [:list (first x)])
  (kind-tag2 [x y] [:list (first x) y])

  clojure.lang.PersistentList$EmptyList
  (kind-tag [_] [:empty-list])
  (kind-tag2 [_ y] [:empty-list y])

  clojure.lang.LazySeq
  (kind-tag [x] [:lazy (first x)])
  (kind-tag2 [x y] [:lazy (first x) y])

  clojure.lang.ISeq
  (kind-tag [x] [:iseq (first x)])
  (kind-tag2 [x y] [:iseq (first x) y])

  nil
  (kind-tag [_] [:nil])
  (kind-tag2 [_ y] [:nil y])

  clojure.lang.Symbol
  (kind-tag [x] [:sym (name x)])
  (kind-tag2 [x y] [:sym (name x) y])

  Boolean
  (kind-tag [x] [:bool x])
  (kind-tag2 [x y] [:bool x y])

  Long
  (kind-tag [x] [:long x])
  (kind-tag2 [x y] [:long x y])

  clojure.lang.BigInt
  (kind-tag [x] [:bigint x])
  (kind-tag2 [x y] [:bigint x y])

  clojure.lang.Ratio
  (kind-tag [x] [:ratio x])
  (kind-tag2 [x y] [:ratio x y])

  Double
  (kind-tag [x] [:double x])
  (kind-tag2 [x y] [:double x y])

  Float
  (kind-tag [x] [:float x])
  (kind-tag2 [x y] [:float x y])

  Character
  (kind-tag [x] [:char x])
  (kind-tag2 [x y] [:char x y]))

(defn call-kind [x] (kind-tag x))
(defn call-kind2 [x y] (kind-tag2 x y))

(let [me (first {:a 1})
      sv (subvec [1 2 3] 1)
      am {:a 1 :b 2}
      hm (zipmap (range 12) (range 12))
      ls (lazy-seq [10 20])
      ml (map inc [1 2 3])
      vseq (seq [1 2 3])
      rseq (range 10)
      big (* 10000000000000000000N 2N)
      max-long 9223372036854775807
      surr (.charAt "\uD83D\uDE00" 0)
      cases [["string"        "hi"          [:str "hi"]]
             ["keyword"       :foo          [:kw :foo]]
             ["map-entry"     me            [:map-entry :a 1]]
             ["subvec"        sv            [:subvec [2 3]]]
             ["vector"        [1 2 3]       [:vec 3]]
             ["array-map"     am            [:amap 2]]
             ["hash-map"      hm            [:hmap 12]]
             ["set"           #{1 2}        [:set 2]]
             ["list"          '(7 8)        [:list 7]]
             ["empty-list"    '()           [:empty-list]]
             ["lazy-seq"      ls            [:lazy 10]]
             ["map-lazy-seq"  ml            [:lazy 2]]
             ["vec-chunk-seq" vseq          [:iseq 1]]
             ["range-seq"     rseq          [:iseq 0]]
             ["nil"           nil           [:nil]]
             ["symbol"        'bar          [:sym "bar"]]
             ["bool-true"     true          [:bool true]]
             ["bool-false"    false         [:bool false]]
             ["fixnum-long"   42            [:long 42]]
             ["max-long"      max-long      [:long max-long]]
             ["bigint"        big           [:bigint big]]
             ["ratio"         1/2           [:ratio 1/2]]
             ["double"        3.5           [:double 3.5]]
             ["float"         (float 1.5)   [:float (float 1.5)]]
             ;; surrogate before normal char exercises resolve-memo hit -> host vtable fill
             ["surrogate"     surr          [:char surr]]
             ["char"          \a            [:char \a]]]]
  ;; Run three passes: cold miss, warm fast-path hit, and repeated hit
  (doseq [pass [1 2 3]
          [lbl v want] cases]
    (check (str "kind-tag pass " pass " " lbl) (call-kind v) want))
  ;; Also verify 2-arg site
  (doseq [pass [1 2]]
    (check (str "kind-tag2 pass " pass " str") (call-kind2 "x" 9) [:str "x" 9])
    (check (str "kind-tag2 pass " pass " nil") (call-kind2 nil 9) [:nil 9])
    (check (str "kind-tag2 pass " pass " vec") (call-kind2 [1 2] 9) [:vec 2 9])
    (check (str "kind-tag2 pass " pass " map-entry") (call-kind2 me 9) [:map-entry :a 9])
    (check (str "kind-tag2 pass " pass " subvec") (call-kind2 sv 9) [:subvec 2 9])
    (check (str "kind-tag2 pass " pass " range") (call-kind2 rseq 9) [:iseq 0 9])))

;; Verify PersistentVector extension alone does NOT catch subvec or MapEntry
(defprotocol VecOnlyP
  (vec-only [x]))

(extend-type clojure.lang.PersistentVector
  VecOnlyP
  (vec-only [x] [:pvec (count x)]))

(defn call-vec-only [x] (vec-only x))

(check "vec-only catches vector (cold)" (call-vec-only [1 2]) [:pvec 2])
(check "vec-only catches vector (warm)" (call-vec-only [1 2 3]) [:pvec 3])
(check "vec-only misses subvec"
       (try (call-vec-only (subvec [1 2 3] 1)) :no-throw
            (catch IllegalArgumentException e :threw))
       :threw)
(check "vec-only misses map-entry"
       (try (call-vec-only (first {:a 1})) :no-throw
            (catch IllegalArgumentException e :threw))
       :threw)

;; --- 2. Polymorphic call site mixing record, reify, and builtins -------------

(defrecord RecA [n]
  KindP
  (kind-tag [_] [:rec n])
  (kind-tag2 [_ y] [:rec n y]))

(defrecord RecObj [n])

(defprotocol MixedP
  (mixed-m [x]))

(extend-protocol MixedP
  RecA   (mixed-m [x] [:rec-a (:n x)])
  Object (mixed-m [x] [:obj x])
  String (mixed-m [x] [:str x])
  nil    (mixed-m [_] [:nil]))

(defn call-mixed [x] (mixed-m x))

(let [r1 (->RecA 1)
      r2 (->RecObj 2)
      rf (reify MixedP (mixed-m [_] :reify))]
  (doseq [_ (range 5)]
    (check "mixed rec-a" (call-mixed r1) [:rec-a 1])
    (check "mixed rec-obj fallback" (call-mixed r2) [:obj r2])
    (check "mixed reify" (call-mixed rf) :reify)
    (check "mixed string" (call-mixed "s") [:str "s"])
    (check "mixed nil" (call-mixed nil) [:nil])
    (check "mixed long via Object" (call-mixed 7) [:obj 7])))

;; --- 3. Cache invalidation: extend-type override, with-redefs, redef ---------

(defprotocol InvP
  (inv-m [x]))

(extend-type String
  InvP
  (inv-m [x] [:v1 x]))

(defn call-inv [x] (inv-m x))

;; Warm up v1
(check "inv v1 cold" (call-inv "a") [:v1 "a"])
(check "inv v1 warm" (call-inv "a") [:v1 "a"])

;; Override via extend-type -> must invalidate immediately
(extend-type String
  InvP
  (inv-m [x] [:v2 x]))

(check "inv v2 after extend-type" (call-inv "a") [:v2 "a"])
(check "inv v2 warm" (call-inv "a") [:v2 "a"])

;; with-redefs on protocol fn
(check "inv inside with-redefs"
       (with-redefs [inv-m (fn [x] [:redef x])]
         [(call-inv "a") (call-inv 123)])
       [[:redef "a"] [:redef 123]])
(check "inv restored after with-redefs" (call-inv "a") [:v2 "a"])

;; Extend nil after initial miss, verify miss error message first
(let [msg (try (call-inv nil) nil
               (catch IllegalArgumentException e (.getMessage e)))]
  (check "missing impl on nil exact message"
         msg
         "No implementation of method: :inv-m of protocol: #'protocol-host-vtable/InvP found for class: nil"))

(let [msg (try (call-inv 42) nil
               (catch IllegalArgumentException e (.getMessage e)))]
  (check "missing impl on Long exact message"
         msg
         "No implementation of method: :inv-m of protocol: #'protocol-host-vtable/InvP found for class: java.lang.Long"))

(extend-type nil
  InvP
  (inv-m [_] :nil-added))

(check "inv nil after extend" (call-inv nil) :nil-added)
(check "inv nil warm" (call-inv nil) :nil-added)

;; defprotocol redefinition
(defprotocol RedefP
  (redef-m [x]))

(extend-type String
  RedefP
  (redef-m [x] [:old x]))

(defn call-redef [x] (redef-m x))
(check "redef before" (call-redef "z") [:old "z"])
(check "redef before warm" (call-redef "z") [:old "z"])

(defprotocol RedefP
  (redef-m [x]))

(extend-type String
  RedefP
  (redef-m [x] [:new x]))

(check "redef after via old caller" (call-redef "z") [:new "z"])
(check "redef after warm" (call-redef "z") [:new "z"])

;; --- 4. :extend-via-metadata -------------------------------------------------

(defprotocol MetaP
  :extend-via-metadata true
  (meta-m [x]))

(extend-type clojure.lang.PersistentVector
  MetaP
  (meta-m [x] [:ext x]))

(defn call-meta [x] (meta-m x))

(let [plain [1 2]
      with-m (with-meta [1 2] {`meta-m (fn [x] [:meta (count x)])})]
  (check "evm plain cold" (call-meta plain) [:ext [1 2]])
  (check "evm plain warm" (call-meta plain) [:ext [1 2]])
  (check "evm metadata wins over extend-type" (call-meta with-m) [:meta 2])
  (check "evm metadata wins repeatedly" (call-meta with-m) [:meta 2])
  (check "evm plain still hits extend-type" (call-meta plain) [:ext [1 2]]))

;; --- 5. Local shadowing of proto-host-vtable-ref -----------------------------

(defn call-shadowed [x]
  (let [proto-host-vtable-ref (fn [_ _] (fn [_] :shadowed-bad))]
    (kind-tag x)))

(check "local shadowing proto-host-vtable-ref does not hijack call (cold)"
       (call-shadowed "ok") [:str "ok"])
(check "local shadowing proto-host-vtable-ref does not hijack call (warm)"
       (call-shadowed "ok") [:str "ok"])

;; --- 6. Table growth past initial capacity (64 pm-keys) ----------------------

(defprotocol GrowP
  (gm00 [x]) (gm01 [x]) (gm02 [x]) (gm03 [x]) (gm04 [x]) (gm05 [x]) (gm06 [x]) (gm07 [x])
  (gm08 [x]) (gm09 [x]) (gm10 [x]) (gm11 [x]) (gm12 [x]) (gm13 [x]) (gm14 [x]) (gm15 [x])
  (gm16 [x]) (gm17 [x]) (gm18 [x]) (gm19 [x]) (gm20 [x]) (gm21 [x]) (gm22 [x]) (gm23 [x])
  (gm24 [x]) (gm25 [x]) (gm26 [x]) (gm27 [x]) (gm28 [x]) (gm29 [x]) (gm30 [x]) (gm31 [x])
  (gm32 [x]) (gm33 [x]) (gm34 [x]) (gm35 [x]) (gm36 [x]) (gm37 [x]) (gm38 [x]) (gm39 [x])
  (gm40 [x]) (gm41 [x]) (gm42 [x]) (gm43 [x]) (gm44 [x]) (gm45 [x]) (gm46 [x]) (gm47 [x])
  (gm48 [x]) (gm49 [x]) (gm50 [x]) (gm51 [x]) (gm52 [x]) (gm53 [x]) (gm54 [x]) (gm55 [x])
  (gm56 [x]) (gm57 [x]) (gm58 [x]) (gm59 [x]) (gm60 [x]) (gm61 [x]) (gm62 [x]) (gm63 [x])
  (gm64 [x]) (gm65 [x]) (gm66 [x]) (gm67 [x]) (gm68 [x]) (gm69 [x]))

(extend-type String
  GrowP
  (gm00 [x] [:g00 x]) (gm01 [x] [:g01 x]) (gm02 [x] [:g02 x]) (gm03 [x] [:g03 x])
  (gm04 [x] [:g04 x]) (gm05 [x] [:g05 x]) (gm06 [x] [:g06 x]) (gm07 [x] [:g07 x])
  (gm08 [x] [:g08 x]) (gm09 [x] [:g09 x]) (gm10 [x] [:g10 x]) (gm11 [x] [:g11 x])
  (gm12 [x] [:g12 x]) (gm13 [x] [:g13 x]) (gm14 [x] [:g14 x]) (gm15 [x] [:g15 x])
  (gm16 [x] [:g16 x]) (gm17 [x] [:g17 x]) (gm18 [x] [:g18 x]) (gm19 [x] [:g19 x])
  (gm20 [x] [:g20 x]) (gm21 [x] [:g21 x]) (gm22 [x] [:g22 x]) (gm23 [x] [:g23 x])
  (gm24 [x] [:g24 x]) (gm25 [x] [:g25 x]) (gm26 [x] [:g26 x]) (gm27 [x] [:g27 x])
  (gm28 [x] [:g28 x]) (gm29 [x] [:g29 x]) (gm30 [x] [:g30 x]) (gm31 [x] [:g31 x])
  (gm32 [x] [:g32 x]) (gm33 [x] [:g33 x]) (gm34 [x] [:g34 x]) (gm35 [x] [:g35 x])
  (gm36 [x] [:g36 x]) (gm37 [x] [:g37 x]) (gm38 [x] [:g38 x]) (gm39 [x] [:g39 x])
  (gm40 [x] [:g40 x]) (gm41 [x] [:g41 x]) (gm42 [x] [:g42 x]) (gm43 [x] [:g43 x])
  (gm44 [x] [:g44 x]) (gm45 [x] [:g45 x]) (gm46 [x] [:g46 x]) (gm47 [x] [:g47 x])
  (gm48 [x] [:g48 x]) (gm49 [x] [:g49 x]) (gm50 [x] [:g50 x]) (gm51 [x] [:g51 x])
  (gm52 [x] [:g52 x]) (gm53 [x] [:g53 x]) (gm54 [x] [:g54 x]) (gm55 [x] [:g55 x])
  (gm56 [x] [:g56 x]) (gm57 [x] [:g57 x]) (gm58 [x] [:g58 x]) (gm59 [x] [:g59 x])
  (gm60 [x] [:g60 x]) (gm61 [x] [:g61 x]) (gm62 [x] [:g62 x]) (gm63 [x] [:g63 x])
  (gm64 [x] [:g64 x]) (gm65 [x] [:g65 x]) (gm66 [x] [:g66 x]) (gm67 [x] [:g67 x])
  (gm68 [x] [:g68 x]) (gm69 [x] [:g69 x]))

(defn call-grow [x]
  [(gm00 x) (gm32 x) (gm63 x) (gm64 x) (gm69 x)])

(check "table growth cold" (call-grow "s") [[:g00 "s"] [:g32 "s"] [:g63 "s"] [:g64 "s"] [:g69 "s"]])
(check "table growth warm" (call-grow "s") [[:g00 "s"] [:g32 "s"] [:g63 "s"] [:g64 "s"] [:g69 "s"]])
;; Ensure earlier cached pm-keys survived table growth
(check "earlier pm-key intact after growth" (call-kind "still-ok") [:str "still-ok"])

;; --- 7. Verify emitted site contains proto-host-vtable-ref -------------------

(let [ctx (jolt.host/ctx-for-ns "protocol-host-vtable")
      scm (jolt.backend-scheme/emit-top-form
            (jolt.analyzer/analyze ctx '(defn emitted-check [x] (kind-tag x))
                                   ((deref #'jolt.analyzer/empty-env))))]
  (check "emitted site contains jrdesc-vtable-ref" (boolean (re-find #"jrdesc-vtable-ref" scm)) true)
  (check "emitted site contains proto-host-vtable-ref" (boolean (re-find #"proto-host-vtable-ref" scm)) true))

(if (zero? @failures)
  (println "PROTOCOL-HOST-VTABLE OK")
  (do (println "PROTOCOL-HOST-VTABLE FAIL:" @failures "failure(s)")
      (System/exit 1)))
