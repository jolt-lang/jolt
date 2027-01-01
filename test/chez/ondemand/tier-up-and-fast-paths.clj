;; Parity and edge-case tests for on-demand hot-arity tier-up, multi-arity
;; fast dispatch, lazy-branch frame growth, capture specialization, and
;; unambiguous StringBuilder.append / String/valueOf / ArrayList.add calls.
(ns ondemand.tier-up-and-fast-paths)

(defmacro catch-err [& body]
  `(try ~@body (catch Throwable t# (str "ERR " (.getSimpleName (class t#)) " " (ex-message t#)))))

;; 1. Single-arity, multi-arity, variadic, and capturing closures crossing tier-up (>64 calls)
(defn hot-single [x]
  (if (even? x)
    (let [a (+ x 1) b (* a 2)] (+ a b))
    (let [c (- x 1) d (+ c 3) e (* d 2)] (+ c d e))))

(defn hot-multi
  ([] (hot-multi 10))
  ([x] (hot-multi x 20))
  ([x y] (+ x y))
  ([x y & more] (+ x y (reduce + 0 more))))

(defn make-adder [base]
  (let [k (+ base 1)]
    (fn [x] (+ k x))))

(defn make-multi-adder [base]
  (fn self
    ([x] (self x 1))
    ([x y] (+ base x y))))

(println "hot-single" (reduce + (map hot-single (range 120))))
(println "hot-multi"
         (reduce + (for [i (range 80)]
                     (+ (hot-multi) (hot-multi i) (hot-multi i 2) (hot-multi i 2 3 4)))))
(let [add5 (make-adder 4)
      madd (make-multi-adder 10)]
  (println "closures"
           (reduce + (map add5 (range 100)))
           (reduce + (for [i (range 100)] (+ (madd i) (madd i 5))))))

;; 2. with-redefs on a hot defn's self-call after tier-up
(defn countdown [n]
  (if (<= n 0) 0 (+ n (countdown (dec n)))))
(let [before (reduce + (for [_ (range 80)] (countdown 5)))
      redefd (with-redefs [countdown (constantly 99)] (countdown 5))
      orig-f countdown
      via-ref (with-redefs [countdown (constantly 77)] (orig-f 5))]
  (println "redef-after-tier" before redefd via-ref))

;; 3. Macro inside a hot fn must expand only ONCE even across tier-up
(def hot-macro-count (atom 0))
(defmacro expand-once [x]
  (swap! hot-macro-count inc)
  `(+ ~x 1))
(defn uses-macro [x] (expand-once x))
(println "macro-once" (reduce + (map uses-macro (range 100))) @hot-macro-count)

;; 3b. Macro inside a nested fn inside a hot fn must also expand only ONCE (M2)
(def nested-macro-count (atom 0))
(defmacro nested-m []
  (swap! nested-macro-count inc)
  5)
(defn outer-with-nested-macro [x]
  (let [g (fn [] (nested-m))]
    (+ x (g))))
(println "nested-macro-once"
         (reduce + (map outer-with-nested-macro (range 100)))
         @nested-macro-count)

;; 3c. Nested fn class name stays identical before and after tier-up (M1)
(defn mk-nested [x] (fn [y] (+ x y)))
(let [c1 (class (mk-nested 1))
      _  (dotimes [i 100] ((mk-nested i) 1))
      c2 (class (mk-nested 2))]
  (println "nested-class-stable" (= c1 c2)))

;; 3d. Constant collection identity stays identical before and after >64 calls (M1)
(defn hot-const-vec [] [:a 1 {:k #{:s}}])
(let [v1 (hot-const-vec)
      _  (dotimes [_ 100] (hot-const-vec))
      v2 (hot-const-vec)]
  (println "const-vec-identical" (identical? v1 v2)))

;; 3e. Constants inside nested fns, catch bodies, and call-head expressions
;; keep identity and ^:const values across tier-up
(defn mk-const-fn [] (fn [] [:a 1]))
(let [v1 ((mk-const-fn))
      _  (dotimes [_ 100] ((mk-const-fn)))
      v2 ((mk-const-fn))]
  (println "nested-const-vec" (identical? v1 v2)))

(def ^:const NESTED_K 1)
(defn mk-const-k [] (fn [] NESTED_K))
(let [k1 ((mk-const-k))
      _  (alter-var-root #'NESTED_K inc)
      _  (dotimes [_ 100] ((mk-const-k)))
      k2 ((mk-const-k))]
  (println "nested-const-var" k1 k2 NESTED_K))

(defn catch-const-fn []
  (try (throw (ex-info "boom" {}))
       (catch Exception _ [:c 1])))
(let [c1 (catch-const-fn)
      _  (dotimes [_ 100] (catch-const-fn))
      c2 (catch-const-fn)]
  (println "catch-const-vec" (identical? c1 c2)))

(let [a (atom nil)]
  (defn call-head-leak []
    ((do (reset! a [:x 2]) identity) 1)
    @a)
  (let [l1 (call-head-leak)
        _  (dotimes [_ 100] (call-head-leak))
        l2 (call-head-leak)]
    (println "call-head-leak" (identical? l1 l2))))

(let [a (atom nil)]
  (defn call-head-quote-leak []
    ((do (reset! a '(1 2)) identity) 1)
    @a)
  (let [q1 (call-head-quote-leak)
        _  (dotimes [_ 100] (call-head-quote-leak))
        q2 (call-head-quote-leak)]
    (println "call-head-quote-leak" (identical? q1 q2))))

;; 4. ^:const altered after first call keeps its initial value across tier-up
(def ^:const HOT_C 17)
(defn read-hot-c [] HOT_C)
(def first-c (read-hot-c))
(alter-var-root #'HOT_C inc)
(println "hot-const" first-c (last (repeatedly 100 read-hot-c)) HOT_C)

;; 5. letfn* mutual recursion across >64 calls
(defn parity-sum [n]
  (letfn [(ev? [k] (if (zero? k) true (od? (dec k))))
          (od? [k] (if (zero? k) false (ev? (dec k))))]
    (count (filter ev? (range n)))))
(println "letfn-hot" (parity-sum 100))

;; 6. StringBuilder.append / String/valueOf / ArrayList.add parity (safe, shadowed, & edge)
(defn build-html [x]
  (let [sb (StringBuilder.)]
    (.append sb "<div>")
    (.append sb (or x ""))
    (.append sb (str "!"))
    (.append sb "</div>")
    (.toString sb)))

(defn shadowed-str-append [x]
  (let [str (fn [v] (if (nil? v) "NIL" (clojure.core/str "S:" v)))
        sb (StringBuilder.)]
    (.append sb (str x))
    (.toString sb)))

(defn list-add-all [xs]
  (let [al (java.util.ArrayList.)]
    (doseq [x xs] (.add al x))
    (vec al)))

(defn append-char-arr []
  (let [sb (StringBuilder.)]
    (.append sb (char-array "hi"))
    (.toString sb)))

(defn value-of-char-arr []
  (String/valueOf (char-array "hi")))

(defn value-of-nil []
  (String/valueOf nil))

(println "interop-safe"
         (build-html "ok")
         (build-html nil)
         (shadowed-str-append "a")
         (shadowed-str-append nil)
         (String/valueOf (or "abc" ""))
         (String/valueOf (or nil ""))
         (list-add-all [1 2 3]))

(println "interop-edge"
         (catch-err (eval '(let [sb (StringBuilder.)] (.append sb nil))))
         (catch-err (eval '(let [sb (StringBuilder.)] (.append sb (byte 97)))))
         (append-char-arr)
         (catch-err (value-of-nil))
         (value-of-char-arr))

;; 7. Constant collection preservation across tier-up (3a)
(defn const-vec-fn [] [:a 1])
(defn const-nested-vec-fn [] [:a [:b 2]])
(defn const-map-fn [] {:k :v})
(defn const-set-fn [] #{:a :b})
(defn const-quote-list-fn [] '(1 2))
(defn const-mixed-colls [x]
  {:vec [x [:nv 1]] :map {:a [:nm 2] :x x} :set #{x [:ns 3]}})

(def const-macro-runs (atom 0))
(defmacro wrap-const-macro [x]
  (swap! const-macro-runs inc)
  `(cond
     (= ~x 0) [:m0 0]
     (= ~x 1) [:m1 1]
     :else [:me 2]))
(defn const-in-macro [x] (wrap-const-macro x))

(defn const-lazy-branches [flag]
  (if flag [:taken 1] [:untaken 2]))

(defn make-const-capture [k]
  (fn [x]
    (let [v [:cap-const 42]]
      [v (+ k x)])))

(defn const-over-20 [i]
  (let [c0  [:c 0]  c1  [:c 1]  c2  [:c 2]  c3  [:c 3]  c4  [:c 4]
        c5  [:c 5]  c6  [:c 6]  c7  [:c 7]  c8  [:c 8]  c9  [:c 9]
        c10 [:c 10] c11 [:c 11] c12 [:c 12] c13 [:c 13] c14 [:c 14]
        c15 [:c 15] c16 [:c 16] c17 [:c 17] c18 [:c 18] c19 [:c 19]
        c20 [:c 20] c21 [:c 21] c22 [:c 22] c23 [:c 23] c24 [:c 24]]
    (nth [c0 c1 c2 c3 c4 c5 c6 c7 c8 c9
          c10 c11 c12 c13 c14 c15 c16 c17 c18 c19
          c20 c21 c22 c23 c24]
         i)))

(defn const-name-collision [__od_const_0__]
  [__od_const_0__ [:coll 9]])

(let [check-id (fn [f]
                 (let [a (f)]
                   (dotimes [_ 100] (f))
                   (identical? a (f))))
      nv1 (const-nested-vec-fn)
      _   (dotimes [_ 100] (const-nested-vec-fn))
      nv2 (const-nested-vec-fn)
      mx1 (const-mixed-colls 1)
      _   (dotimes [i 100] (const-mixed-colls i))
      mx2 (const-mixed-colls 2)
      cm0 (const-in-macro 0)
      cm1 (const-in-macro 1)
      _   (dotimes [i 100] (const-in-macro (mod i 2)))
      cm0b (const-in-macro 0)
      cm1b (const-in-macro 1)
      cme1 (const-in-macro 2)
      cme2 (const-in-macro 2)
      lb1 (const-lazy-branches true)
      _   (dotimes [_ 100] (const-lazy-branches true))
      lb2 (const-lazy-branches true)
      lbu1 (const-lazy-branches false)
      lbu2 (const-lazy-branches false)
      capf (make-const-capture 10)
      [cv1 cr1] (capf 5)
      _   (dotimes [i 100] (capf i))
      [cv2 cr2] (capf 6)
      o0a (const-over-20 0)
      o24a (const-over-20 24)
      _   (dotimes [i 100] (const-over-20 (mod i 25)))
      o0b (const-over-20 0)
      o24b (const-over-20 24)
      [ncv1 ncc1] (const-name-collision :arg1)
      _   (dotimes [i 100] (const-name-collision i))
      [ncv2 ncc2] (const-name-collision :arg2)]
  (println "const-tier"
           (check-id const-vec-fn)
           (identical? nv1 nv2)
           (identical? (second nv1) (second nv2))
           (check-id const-map-fn)
           (check-id const-set-fn)
           (check-id const-quote-list-fn)
           (identical? (second (:vec mx1)) (second (:vec mx2)))
           (identical? (:a (:map mx1)) (:a (:map mx2)))
           (identical? cm0 cm0b)
           (identical? cm1 cm1b)
           (identical? cme1 cme2)
           @const-macro-runs
           (identical? lb1 lb2)
           (identical? lbu1 lbu2)
           (identical? cv1 cv2)
           cr1 cr2
           (identical? o0a o0b)
           (identical? o24a o24b)
           ncv1 ncv2 (identical? ncc1 ncc2)))

;; 8. Single-arity recursive defn self-call optimization (3b)
(defn fib [n]
  (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))

;; Also exercise the macro-expanded defn -> od-compile-fn ^:jolt/defn path
(let [_ 0]
  (defn macro-path-rec [n]
    (if (<= n 0) 0 (+ n (macro-path-rec (dec n))))))

(def fib-memo-calls (atom 0))
(defn fib-memo [n]
  (swap! fib-memo-calls inc)
  (if (< n 2) n (+ (fib-memo (- n 1)) (fib-memo (- n 2)))))

(defn ^:dynamic dyn-rec [n]
  (if (<= n 0) 0 (+ n (dyn-rec (dec n)))))

(defn shadowed-self [shadowed-self]
  (shadowed-self 41))

(defn rec-with-nested [n]
  (let [g (fn [x] (+ x n))]
    (if (<= n 0) g (rec-with-nested (dec n)))))

(let [f10 (fib 10)
      _   (dotimes [_ 80] (fib 6))
      f12 (fib 12)
      f-redef (with-redefs [fib (constantly 100)] (fib 10))
      ;; Macro-expanded defn path
      mr-sum (reduce + (for [_ (range 80)] (macro-path-rec 5)))
      mr-redef (with-redefs [macro-path-rec (constantly 50)] (macro-path-rec 5))
      ;; Warm fib-memo past tier-up, then memoize via alter-var-root
      _   (dotimes [_ 80] (fib-memo 4))
      _   (reset! fib-memo-calls 0)
      _   (alter-var-root #'fib-memo memoize)
      fm20 (fib-memo 20)
      fm-calls @fib-memo-calls
      ;; Dynamic recursive defn: warm past tier-up, then bind
      d-before (reduce + (for [_ (range 80)] (dyn-rec 4)))
      d-bound  (binding [dyn-rec (fn [k] (+ k 1000))] (dyn-rec 5))
      ;; Shadowed param
      sh-res   (reduce + (for [_ (range 80)] (shadowed-self inc)))
      ;; Nested fn class name parity before/after tier-up on recursive defn
      nc1 (class (rec-with-nested 0))
      _   (dotimes [_ 80] (rec-with-nested 3))
      nc2 (class (rec-with-nested 1))]
  (println "defn-self-tier"
           f10 f12 f-redef
           mr-sum mr-redef
           fm20 fm-calls
           d-before d-bound
           sh-res
           (= nc1 nc2)))

;; 9. Punted lazy branch & catch body containing constant colls / ^:const (3c)
(def ^:const PUNT_BRANCH_K 11)
(defn punted-branch-const [flag x]
  (if flag
    (do (let [^long y x] y) [:pb 1])
    x))
(defn punted-branch-k [flag x]
  (if flag
    (do (let [^long y x] y) PUNT_BRANCH_K)
    x))

(def ^:const PUNT_CATCH_K 23)
(defn punted-catch-const [x]
  (try
    (throw (ex-info "p" {}))
    (catch Exception _
      (let [^long y x] y)
      [:pc 1])))
(defn punted-catch-k [x]
  (try
    (throw (ex-info "p" {}))
    (catch Exception _
      (let [^long y x] y)
      PUNT_CATCH_K)))

(let [pb1 (punted-branch-const true 1)
      _   (dotimes [i 100] (punted-branch-const true i))
      pb2 (punted-branch-const true 2)
      pk1 (punted-branch-k true 1)
      _   (alter-var-root #'PUNT_BRANCH_K inc)
      _   (dotimes [i 100] (punted-branch-k true i))
      pk2 (punted-branch-k true 2)
      pc1 (punted-catch-const 1)
      _   (dotimes [i 100] (punted-catch-const i))
      pc2 (punted-catch-const 2)
      ck1 (punted-catch-k 1)
      _   (alter-var-root #'PUNT_CATCH_K inc)
      _   (dotimes [i 100] (punted-catch-k i))
      ck2 (punted-catch-k 2)]
  (println "punted-const-safe"
           (identical? pb1 pb2)
           pk1 pk2 @#'PUNT_BRANCH_K
           (identical? pc1 pc2)
           ck1 ck2 @#'PUNT_CATCH_K))

;; 10. A hinted receiver that is not what its hint says is refused, as compiled
;; code refuses it: called by name, a map would answer with its own key's value
(defn hinted-append [^StringBuilder sb] (.append sb "x") (str sb))
(defn hinted-append-sync [^StringBuffer sb] (.append sb "x") (str sb))
(defn hinted-concat [^String s] (.concat s "z"))
(defn err-class [f x] (try (f x) (catch Throwable e (.getSimpleName (class e)))))
(println "hinted-receivers"
         (for [f [hinted-append hinted-append-sync hinted-concat]
               x [nil {:append 1 :concat 2} 1 [1]]]
           (err-class f x))
         (hinted-append (StringBuilder. "a")) (hinted-append-sync (StringBuffer. "a"))
         (hinted-concat "a"))

;; 11. What a name meant when the fn was compiled is what it means after tier-up
(defn uses-core-second [x] (second x))
(def second-before (uses-core-second [1 2 3]))
(defn second [_] :mine)
(println "name-taken-over" second-before (last (repeatedly 200 #(uses-core-second [1 2 3])))
         (second [1 2 3]))

;; 12. A macro in a branch the compiler took over runs once, not again at tier-up
(def branch-macro-count (atom 0))
(defmacro counted-five [] (swap! branch-macro-count inc) 5)
(defn punted-branch [c x]
  (let [r (if c (let [^long y x] (+ y (counted-five))) 0)] r))
(println "punted-branch-macro" (reduce + (map #(punted-branch true %) (range 200)))
         @branch-macro-count)

;; 13. A load-time value is computed once, in the fn or in one nested in it
(defn ltv-obj [] (jolt.host/load-time-value (Object.)))
(defn ltv-nested [] (fn [] (jolt.host/load-time-value (Object.))))
(println "load-time-value"
         (count (into #{} (repeatedly 200 ltv-obj)))
         (count (into #{} (repeatedly 200 #((ltv-nested))))))

;; 14. A reify site keeps its class
(defprotocol Tiered (tiered-x [_]))
(defn mk-reify [x] (reify Tiered (tiered-x [_] x)))
(println "reify-class" (count (into #{} (map #(class (mk-reify %)) (range 200))))
         (reduce + (map #(tiered-x (mk-reify %)) (range 200))))

;; 15. Source-selected JVM overloads stay preserved across on-demand and tier-up
(defn od-rm-obj [^java.util.ArrayList xs x] (.remove xs x))
(defn od-rm-idx [^java.util.ArrayList xs x] (.remove xs (int x)))
(defn od-sb-obj [x] (str (.append (StringBuilder.) x)))
(defn od-sb-chars [^chars x] (str (.append (StringBuilder.) x)))
(defn od-sv-obj [x] (String/valueOf x))
(defn od-sv-chars [^chars x] (String/valueOf x))
(defn od-get-arr ^chars [] (char-array "ok"))
(let [cs (char-array "ok")
      arr? #(boolean (re-matches #"\[C@[0-9a-f]+" %))
      rm (fn [f] (let [xs (java.util.ArrayList.)] (.add xs (int 1)) (.add xs (int 8)) [(f xs (int 1)) (vec xs)]))]
  (dotimes [_ 80]
    (od-sb-obj cs)
    (od-sv-obj cs))
  (println "overload-parity"
           (rm od-rm-obj) (rm od-rm-idx)
           (arr? (od-sb-obj cs)) (od-sb-chars cs)
           (arr? (od-sv-obj cs)) (od-sv-chars cs)
           (od-sv-obj nil)
           (try (od-sv-chars nil) (catch NullPointerException _ :npe))
           (try (od-sb-chars nil) (catch NullPointerException _ :npe))
           (let [a (java.util.ArrayList. [1 8]) b a i 1]
             (if true [(.remove b i) (vec a)] nil))
           (let [n nil n2 n c cs c2 c]
             (if true [(try (String/valueOf n2) (catch NullPointerException _ :npe)) (String/valueOf c2)] nil))
           [(String/valueOf (od-get-arr)) (str (.append (StringBuilder.) (od-get-arr)))]))
