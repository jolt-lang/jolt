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

;; 7. A hinted receiver that is not what its hint says is refused, as compiled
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

;; 8. What a name meant when the fn was compiled is what it means after tier-up
(defn uses-core-second [x] (second x))
(def second-before (uses-core-second [1 2 3]))
(defn second [_] :mine)
(println "name-taken-over" second-before (last (repeatedly 200 #(uses-core-second [1 2 3])))
         (second [1 2 3]))

;; 9. A macro in a branch the compiler took over runs once, not again at tier-up
(def branch-macro-count (atom 0))
(defmacro counted-five [] (swap! branch-macro-count inc) 5)
(defn punted-branch [c x]
  (let [r (if c (let [^long y x] (+ y (counted-five))) 0)] r))
(println "punted-branch-macro" (reduce + (map #(punted-branch true %) (range 200)))
         @branch-macro-count)

;; 10. A load-time value is computed once, in the fn or in one nested in it
(defn ltv-obj [] (jolt.host/load-time-value (Object.)))
(defn ltv-nested [] (fn [] (jolt.host/load-time-value (Object.))))
(println "load-time-value"
         (count (into #{} (repeatedly 200 ltv-obj)))
         (count (into #{} (repeatedly 200 #((ltv-nested))))))

;; 11. A reify site keeps its class
(defprotocol Tiered (tiered-x [_]))
(defn mk-reify [x] (reify Tiered (tiered-x [_] x)))
(println "reify-class" (count (into #{} (map #(class (mk-reify %)) (range 200))))
         (reduce + (map #(tiered-x (mk-reify %)) (range 200))))
