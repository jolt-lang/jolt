;; Targeted tests for StringBuilder and Iterator fast paths (Track 2).
;; Run: bin/jolt run test/chez/sb-and-iterator-fast-paths.clj
(ns sb-and-iterator-fast-paths)

(def failures (atom []))

(defmacro check-eq [label got want]
  `(let [g# ~got w# ~want]
     (when-not (= g# w#)
       (swap! failures conj (str ~label ": want " (pr-str w#) " got " (pr-str g#))))))

(defmacro check-throws [label cls & body]
  `(let [res# (try ~@body ::no-throw
                   (catch ~cls _# ::ok)
                   (catch Throwable t# [::wrong (class t#) (.getMessage t#)]))]
     (when-not (= res# ::ok)
       (swap! failures conj (str ~label ": expected " '~cls ", got " (pr-str res#))))))

;; ============================================================================
;; 1. StringBuilder / StringBuffer / StringWriter fast paths
;; ============================================================================

;; 1-char string appends ("<", " ", ">") mixed with 2/3/4/5+ char strings and chars
(let [sb (StringBuilder.)]
  (.append sb "<")
  (.append sb "div")
  (.append sb " ")
  (.append sb "id")
  (.append sb "=")
  (.append sb "\"main\"")
  (.append sb ">")
  (.append sb \h)
  (.append sb "ello")
  (.append sb \!)
  (.append sb "</")
  (.append sb "div")
  (.append sb ">")
  (check-eq "sb hiccup-style 1..5+ char strings and chars"
            (.toString sb)
            "<div id=\"main\">hello!</div>"))

;; Unrolled copy lengths 1, 2, 3, 4, 5, 10 after an initial char (non-zero fl)
(let [sb (StringBuilder.)]
  (.append sb \0)
  (.append sb \1)
  (.append sb "a")
  (.append sb "bc")
  (.append sb "def")
  (.append sb "ghij")
  (.append sb "klmno")
  (.append sb "0123456789")
  (.append sb \Z)
  (check-eq "sb flushed buf + pending lengths 1..10 + char"
            (.toString sb)
            "01abcdefghijklmno0123456789Z")
  ;; Second toString hits cache; appending after toString invalidates cache
  (check-eq "sb cached toString" (.toString sb) "01abcdefghijklmno0123456789Z")
  (.append sb "!")
  (check-eq "sb append after toString" (.toString sb) "01abcdefghijklmno0123456789Z!"))

;; Pure char appends keep in-place buf path working across growth boundaries
(let [sb (StringBuilder.)]
  (dotimes [i 40] (.append sb (char (+ 65 (mod i 26)))))
  (check-eq "sb pure char appends across buf growth"
            (.toString sb)
            "ABCDEFGHIJKLMNOPQRSTUVWXYZABCDEFGHIJKLMN")
  (.append sb \!)
  (check-eq "sb char append after toString"
            (.toString sb)
            "ABCDEFGHIJKLMNOPQRSTUVWXYZABCDEFGHIJKLMN!"))

;; Empty StringBuilder toString
(let [sb (StringBuilder.)]
  (check-eq "empty sb toString" (.toString sb) "")
  (check-eq "empty sb length" (.length sb) 0)
  (.append sb "")
  (check-eq "empty sb after empty string append" (.toString sb) "")
  (.append sb "x")
  (check-eq "empty sb after 1-char string append" (.toString sb) "x"))

;; Single-string StringBuilder fast path (ctor and single append), plus appending afterwards
(let [s "hello world"
      sb1 (StringBuilder. s)
      sb2 (doto (StringBuilder.) (.append s))
      sb3 (doto (StringBuilder.) (.append "<"))]
  (check-eq "single-string ctor toString" (.toString sb1) s)
  (check-eq "single-string append toString" (.toString sb2) s)
  (check-eq "single 1-char string append toString" (.toString sb3) "<")
  (.append sb1 "!")
  (.append sb2 "?")
  (.append sb3 "p>")
  (check-eq "single-string ctor append after toString" (.toString sb1) "hello world!")
  (check-eq "single-string append after toString" (.toString sb2) "hello world?")
  (check-eq "single 1-char string append after toString" (.toString sb3) "<p>")
  ;; Original immutable string must not have been mutated
  (check-eq "original string untouched" s "hello world"))

;; Surrogate pairing: high + low before toString pairs into U+1F600
(let [hi (char 0xD83D)
      lo (char 0xDE00)
      sb (StringBuilder.)]
  (.append sb hi)
  (.append sb lo)
  (check-eq "surrogate pair before toString length" (.length sb) 1)
  (check-eq "surrogate pair before toString codePointAt" (.codePointAt sb 0) 0x1F600)
  (check-eq "surrogate pair before toString string" (.toString sb) "\uD83D\uDE00"))

;; ...and across a read of the text in between, as on the JVM, whose builder holds
;; the two units. A String read before stays as it was; an edit or an append
;; between the two leaves each a lone half.
(let [hi (char 0xD83D)
      lo (char 0xDE00)
      run (fn [prefix between]
            (let [sb (StringBuilder.)]
              (when prefix (.append sb prefix))
              (.append sb hi)
              (let [r (between sb)]
                (.append sb lo)
                [r (.toString sb) (.length sb)])))]
  (check-eq "pair across toString" (run nil #(.toString %)) ["\uFFFD" "\uD83D\uDE00" 1])
  (check-eq "pair across toString, prefixed" (run "ab" #(.toString %)) ["ab\uFFFD" "ab\uD83D\uDE00" 3])
  (check-eq "pair across charAt" (run "ab" #(.charAt % 0)) [\a "ab\uD83D\uDE00" 3])
  (check-eq "pair across two toStrings" (run "a" #(do (.toString %) (.toString %)))
            ["a\uFFFD" "a\uD83D\uDE00" 2])
  (check-eq "setCharAt over the high half" (run nil #(.setCharAt % 0 \a)) [nil "a\uFFFD" 2])
  (check-eq "delete and refill to the same length"
            (run nil #(do (.setLength % 0) (.append % "x") nil)) [nil "x\uFFFD" 2])
  (check-eq "append between" (run nil #(do (.append % "x") nil)) [nil "\uFFFDx\uFFFD" 3]))

;; StringBuffer & StringWriter
(let [buf (StringBuffer.)]
  (.append buf "<")
  (.append buf "span")
  (.append buf ">")
  (.append buf \x)
  (.append buf "</span>")
  (check-eq "StringBuffer mixed appends" (.toString buf) "<span>x</span>")
  (check-eq "StringBuffer length" (.length buf) 14)
  (check-eq "StringBuffer charAt" (.charAt buf 6) \x))

(let [sw (java.io.StringWriter.)]
  (.write sw "<")
  (.write sw "p>")
  (.append sw \a)
  (.write sw "</p>")
  (check-eq "StringWriter mixed writes" (.toString sw) "<p>a</p>"))

;; .length, .charAt, .setLength, .insert, .deleteCharAt, .reverse
(let [sb (doto (StringBuilder.) (.append "<") (.append "ab") (.append "cde") (.append ">"))]
  (check-eq "sb length" (.length sb) 7)
  (check-eq "sb charAt 0" (.charAt sb 0) \<)
  (check-eq "sb charAt 3" (.charAt sb 3) \c)
  (check-eq "sb charAt 6" (.charAt sb 6) \>)
  (.insert sb 1 "X")
  (check-eq "sb insert" (.toString sb) "<Xabcde>")
  (.deleteCharAt sb 2)
  (check-eq "sb deleteCharAt" (.toString sb) "<Xbcde>")
  (.reverse sb)
  (check-eq "sb reverse" (.toString sb) ">edcbX<")
  (.setLength sb 4)
  (check-eq "sb setLength shrink" (.toString sb) ">edc")
  (.setLength sb 6)
  (check-eq "sb setLength grow length" (.length sb) 6)
  (check-eq "sb setLength grow nul pad" (.charAt sb 5) \u0000))

;; ============================================================================
;; 2. Iterator fast paths (.iterator / .hasNext / .next / .forEachRemaining / seq)
;; ============================================================================

(defn drain-iter [it]
  (let [out (transient [])]
    (while (.hasNext it)
      (conj! out (.next it)))
    (persistent! out)))

(defn drain-for-each [it]
  (let [out (atom [])]
    (.forEachRemaining it
      (reify java.util.function.Consumer
        (accept [_ x] (swap! out conj x))))
    @out))

;; Empty vector
(let [it (.iterator [])]
  (check-eq "empty vec hasNext" (.hasNext it) false)
  (check-eq "empty vec seq" (seq it) nil)
  (check-eq "empty vec iterator-seq" (iterator-seq it) nil)
  (check-throws "empty vec next throws" java.util.NoSuchElementException (.next it)))

;; Small vector
(let [v [10 20 30]]
  (check-eq "small vec drain" (drain-iter (.iterator v)) v)
  (check-eq "small vec forEachRemaining" (drain-for-each (.iterator v)) v)
  (let [it (.iterator v)]
    (check-eq "small vec next 0" (.next it) 10)
    (check-eq "small vec mid seq" (vec (seq it)) [20 30])
    (check-eq "small vec mid iterator-seq" (vec (iterator-seq it)) [20 30])
    ;; seq/iterator-seq must not advance cursor
    (check-eq "small vec next 1 after mid seq" (.next it) 20)
    (check-eq "small vec forEachRemaining rest" (drain-for-each it) [30])
    (check-eq "small vec exhausted hasNext" (.hasNext it) false)
    (check-eq "small vec exhausted seq" (seq it) nil)
    (check-throws "small vec exhausted next throws" java.util.NoSuchElementException (.next it))))

;; Large vector (>32 elements across trie boundary, and >1024 across 2-level trie)
(doseq [n [33 65 100 1100]]
  (let [v (vec (range n))]
    (check-eq (str "vec " n " drain") (drain-iter (.iterator v)) v)
    (check-eq (str "vec " n " forEachRemaining") (drain-for-each (.iterator v)) v)
    (let [it (.iterator v)]
      (dotimes [_ 35] (when (.hasNext it) (.next it)))
      (let [rem-expected (subvec v (min 35 n))]
        (check-eq (str "vec " n " mid seq across trie") (vec (seq it)) rem-expected)
        (check-eq (str "vec " n " mid iterator-seq across trie") (vec (iterator-seq it)) rem-expected)
        (check-eq (str "vec " n " remaining drain") (drain-iter it) rem-expected)))))

;; Subvec (both small and spanning trie boundary)
(let [sv (subvec [1 2 3 4] 1 3)]
  (check-eq "subvec drain" (drain-iter (.iterator sv)) [2 3])
  (check-eq "subvec forEachRemaining" (drain-for-each (.iterator sv)) [2 3])
  (let [it (.iterator sv)]
    (check-eq "subvec next 0" (.next it) 2)
    (check-eq "subvec mid seq" (vec (seq it)) [3])
    (check-eq "subvec next 1" (.next it) 3)
    (check-throws "subvec exhausted throws" java.util.NoSuchElementException (.next it))))

(let [sv (subvec (vec (range 100)) 30 70)]
  (check-eq "large subvec drain" (drain-iter (.iterator sv)) (vec (range 30 70))))

;; Map entry
(let [me (first {:a 1})]
  (check-eq "map entry drain" (drain-iter (.iterator me)) [:a 1])
  (check-eq "map entry forEachRemaining" (drain-for-each (.iterator me)) [:a 1])
  (let [it (.iterator me)]
    (check-eq "map entry next 0" (.next it) :a)
    (check-eq "map entry mid seq" (vec (seq it)) [1])
    (check-eq "map entry next 1" (.next it) 1)
    (check-eq "map entry hasNext false" (.hasNext it) false)
    (check-throws "map entry exhausted throws" java.util.NoSuchElementException (.next it))))

;; Lists and empty list
(let [it (.iterator '())]
  (check-eq "empty list hasNext" (.hasNext it) false)
  (check-eq "empty list seq" (seq it) nil)
  (check-throws "empty list next throws" java.util.NoSuchElementException (.next it)))

(let [l '(1 2 3 4)]
  (check-eq "list drain" (drain-iter (.iterator l)) [1 2 3 4])
  (check-eq "list forEachRemaining" (drain-for-each (.iterator l)) [1 2 3 4])
  (let [it (.iterator l)]
    (check-eq "list next 0" (.next it) 1)
    (check-eq "list mid seq" (vec (seq it)) [2 3 4])
    (check-eq "list mid iterator-seq" (vec (iterator-seq it)) [2 3 4])
    (check-eq "list remaining drain" (drain-iter it) [2 3 4])
    (check-throws "list exhausted throws" java.util.NoSuchElementException (.next it))))

;; Plain cons (cseq, not cseqn)
(let [cs (cons :x (lazy-seq '(:y :z)))]
  (check-eq "cons+lazy drain" (drain-iter (.iterator cs)) [:x :y :z]))

;; Chunked seqs: (seq [1 2 3]), (range 10), (range 50)
(let [s (seq [1 2 3])]
  (check-eq "vec seq drain" (drain-iter (.iterator s)) [1 2 3])
  (let [it (.iterator s)]
    (check-eq "vec seq next 0" (.next it) 1)
    (check-eq "vec seq mid seq" (vec (seq it)) [2 3])
    (check-eq "vec seq remaining" (drain-iter it) [2 3])))

(check-eq "range 10 drain" (drain-iter (.iterator (range 10))) (vec (range 10)))
(check-eq "range 50 drain" (drain-iter (.iterator (range 50))) (vec (range 50)))
(check-eq "range 50 forEachRemaining" (drain-for-each (.iterator (range 50))) (vec (range 50)))

;; Lazy seq with realization counter atom:
;; calling .next on element 0 must NOT eagerly realize element 1!
(let [realized (atom 0)
      make-ls (fn step [i]
                (lazy-seq
                  (swap! realized inc)
                  (when (< i 4)
                    (cons i (step (inc i))))))
      ls (make-ls 0)
      it (.iterator ls)]
  (check-eq "lazy seq element 0 realized on iterator/hasNext" (.hasNext it) true)
  (check-eq "lazy seq count before next 0" @realized 1)
  (check-eq "lazy seq next 0" (.next it) 0)
  (check-eq "lazy seq next 0 does NOT realize element 1" @realized 1)
  ;; Asking hasNext now realizes element 1 and caches it
  (check-eq "lazy seq hasNext 1" (.hasNext it) true)
  (check-eq "lazy seq count after hasNext 1" @realized 2)
  (check-eq "lazy seq next 1" (.next it) 1)
  (check-eq "lazy seq next 1 does NOT realize element 2" @realized 2)
  ;; Mid-iteration seq returns remaining without skipping/duplicating
  (check-eq "lazy seq mid seq" (vec (seq it)) [2 3])
  (check-eq "lazy seq drain remaining" (drain-iter it) [2 3])
  (check-throws "lazy seq exhausted throws" java.util.NoSuchElementException (.next it)))

;; Unchunked lazy map over list: .next on 0 must not realize element 1
(let [realized (atom 0)
      ls (map (fn [x] (swap! realized inc) (* x 10)) '(0 1 2 3))
      it (.iterator ls)]
  (check-eq "lazy map hasNext 0" (.hasNext it) true)
  (check-eq "lazy map count before next 0" @realized 1)
  (check-eq "lazy map next 0" (.next it) 0)
  (check-eq "lazy map next 0 does NOT realize 1" @realized 1)
  (check-eq "lazy map next 1" (.next it) 10)
  (check-eq "lazy map next 1 does NOT realize 2" @realized 2)
  (check-eq "lazy map remaining" (drain-iter it) [20 30]))

;; Chunked lazy map over (range 64): crossing element 31 must NOT realize chunk 2 until next hasNext
(let [realized (atom 0)
      ls (map (fn [x] (swap! realized inc) x) (range 64))
      it (.iterator ls)]
  (dotimes [i 32]
    (check-eq (str "chunked lazy map hasNext " i) (.hasNext it) true)
    (check-eq (str "chunked lazy map next " i) (.next it) i))
  (check-eq "chunked lazy map after elem 31 did NOT realize chunk 2" @realized 32)
  (check-eq "chunked lazy map hasNext 32 triggers chunk 2" (.hasNext it) true)
  (check-eq "chunked lazy map count after hasNext 32" @realized 64)
  (check-eq "chunked lazy map remaining" (drain-iter it) (vec (range 32 64))))

;; Empty lazy seq
(let [it (.iterator (lazy-seq nil))]
  (check-eq "empty lazy seq hasNext" (.hasNext it) false)
  (check-eq "empty lazy seq seq" (seq it) nil)
  (check-throws "empty lazy seq next throws" java.util.NoSuchElementException (.next it)))

;; Array map (<=8 entries)
(let [m {:a 1 :b 2 :c 3}]
  (check-eq "array map drain" (into {} (drain-iter (.iterator m))) m)
  (check-eq "array map forEachRemaining" (into {} (drain-for-each (.iterator m))) m)
  (let [it (.iterator m)
        first-e (.next it)
        mid (vec (iterator-seq it))
        rest-es (drain-iter it)]
    (check-eq "array map mid iterator-seq matches remaining" mid rest-es)
    (check-eq "array map first + rest = full map" (into {} (cons first-e rest-es)) m)
    (check-throws "array map exhausted throws" java.util.NoSuchElementException (.next it))))

;; Hash map (9+ entries)
(let [m (into {} (map (fn [i] [(keyword (str "k" i)) i]) (range 25)))]
  (check-eq "hash map drain" (into {} (drain-iter (.iterator m))) m)
  (check-eq "hash map forEachRemaining" (into {} (drain-for-each (.iterator m))) m)
  (let [it (.iterator m)
        first-5 (vec (repeatedly 5 #(.next it)))
        mid (vec (seq it))
        rest-es (drain-iter it)]
    (check-eq "hash map mid seq matches remaining" mid rest-es)
    (check-eq "hash map 5 + rest = full map" (into {} (concat first-5 rest-es)) m)
    (check-throws "hash map exhausted throws" java.util.NoSuchElementException (.next it))))

;; Empty map
(let [it (.iterator {})]
  (check-eq "empty map hasNext" (.hasNext it) false)
  (check-throws "empty map next throws" java.util.NoSuchElementException (.next it)))

;; Sets (empty, small, large)
(let [it (.iterator #{})]
  (check-eq "empty set hasNext" (.hasNext it) false)
  (check-throws "empty set next throws" java.util.NoSuchElementException (.next it)))

(doseq [s [#{:a :b :c} (set (range 40))]]
  (check-eq (str "set " (count s) " drain") (set (drain-iter (.iterator s))) s)
  (check-eq (str "set " (count s) " forEachRemaining") (set (drain-for-each (.iterator s))) s)
  (let [it (.iterator s)
        first-el (.next it)
        mid (vec (iterator-seq it))
        rest-els (drain-iter it)]
    (check-eq (str "set " (count s) " mid iterator-seq") mid rest-els)
    (check-eq (str "set " (count s) " first + rest") (set (cons first-el rest-els)) s)
    (check-throws (str "set " (count s) " exhausted throws") java.util.NoSuchElementException (.next it))))

;; Polymorphic call-site check: same `.iterator` call site invoked on all registered types
(let [iter-of (fn [c] (.iterator c))]
  (check-eq "poly .iterator pvec" (drain-iter (iter-of [1 2])) [1 2])
  (check-eq "poly .iterator pmap" (into {} (drain-iter (iter-of {:a 1}))) {:a 1})
  (check-eq "poly .iterator cseqn (list)" (drain-iter (iter-of '(3 4))) [3 4])
  (check-eq "poly .iterator cseqv (vec seq)" (drain-iter (iter-of (seq [5 6]))) [5 6])
  (check-eq "poly .iterator cseq (cons)" (drain-iter (iter-of (cons 7 (lazy-seq '(8))))) [7 8])
  (check-eq "poly .iterator lazyseq" (drain-iter (iter-of (lazy-seq [9 10]))) [9 10])
  (check-eq "poly .iterator pset" (set (drain-iter (iter-of #{11 12}))) #{11 12})
  (check-eq "poly .iterator empty-list" (drain-iter (iter-of '())) []))

(if (empty? @failures)
  (println "SB-AND-ITERATOR-FAST-PATHS OK")
  (do
    (doseq [f @failures] (println "FAIL:" f))
    (System/exit 1)))
