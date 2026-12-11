;; Transient regression: mutable backing + snapshot-on-persist. Run:
;;   chez --script test/chez/transient-test.ss
;; Semantics are covered broadly by the corpus; this pins the invariants the
;; mutable implementation must keep AND that large builds stay linear (a
;; copy-on-write regression would make the 200k builds quadratic and time the
;; gate out).

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred) (set! total (+ total 1)) (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (ev s) (jolt-final-str (jolt-compile-eval (string-append "(do " s ")") "user")))
(define (is name s expect) (ok (string-append name " => " expect) (string=? (ev s) expect)))

;; --- mutation is in place; persistent! snapshots back -----------------------
(is "vector build" "(persistent! (reduce conj! (transient []) (range 5)))" "[0 1 2 3 4]")
(is "map build"    "(= {0 0 1 1 2 2} (persistent! (reduce (fn [t i] (assoc! t i i)) (transient {}) (range 3))))" "true")
(is "set build"    "(count (persistent! (reduce conj! (transient #{}) [1 2 2 3])))" "3")
(is "pop!"         "(persistent! (pop! (conj! (transient [1 2]) 3)))" "[1 2]")
(is "dissoc!"      "(persistent! (dissoc! (assoc! (transient {}) :a 1 :b 2) :a))" "{:b 2}")
(is "disj!"        "(persistent! (disj! (conj! (transient #{}) :x :y) :x))" "#{:y}")

;; --- a transient never mutates its source -----------------------------------
(is "source map unchanged"    "(let [m {:a 1} _ (persistent! (assoc! (transient m) :b 2))] (= m {:a 1}))" "true")
(is "source vector unchanged" "(let [v [1 2] _ (persistent! (conj! (transient v) 3))] (= v [1 2]))" "true")

;; Feed the same ordered entries to both inserters. Neither persistent map
;; equality nor count alone detects a wrong promotion or a collision reorder.
(define (check-private-builder label keys expect-array?)
  (let ((t (pmap-builder-new (length keys))))
    (let loop ((ks keys) (i 0) (m empty-pmap))
      (if (null? ks)
          (let ((built (jolt-persistent! t)) (visit (lambda (a k v) (cons (cons k v) a))))
            (ok label
                (and (eq? expect-array? (pmap-array? built))
                     (eq? (pmap-array? m) (pmap-array? built))
                     (= (pmap-cnt m) (pmap-cnt built))
                     (equal? (pmap-kv-reduce m visit '()) (pmap-kv-reduce built visit '())))))
          (begin (pmap-builder-put! t (car ks) i)
                 (loop (cdr ks) (+ i 1) (pmap-assoc m (car ks) i)))))))
(define (builder-test-keys kw? n)
  (map (lambda (i) (let ((s (number->string i))) (if kw? (keyword #f s) s))) (iota n)))
(check-private-builder "8 string keys stay in array mode" (builder-test-keys #f 8) #t)
(check-private-builder "9 string keys promote in persistent order" (builder-test-keys #f 9) #f)
(check-private-builder "64 keyword keys stay in array mode" (builder-test-keys #t 64) #t)
(check-private-builder "65 keyword keys promote in persistent order" (builder-test-keys #t 65) #f)
(check-private-builder "keyword keeps 8 string keys in array mode"
  (append (builder-test-keys #f 8) (builder-test-keys #t 1)) #t)
(check-private-builder "later string promotes a mixed array with a collision bucket"
  (append '("Aa" "BB") (builder-test-keys #f 6) (builder-test-keys #t 1) '("9" "Aa")) #f)
(ok "private insertion retains the first equal key through overwrite and promotion"
    (let* ((stored (string-copy "Aa")) (probe (string-copy stored))
           (t (pmap-builder-new 12)) (value (vector 'value)))
      (pmap-builder-put! t stored #f)
      (pmap-builder-put! t "BB" #f)
      (pmap-builder-put! t probe value)
      (for-each (lambda (k) (pmap-builder-put! t k #t)) (builder-test-keys #f 7))
      (pmap-builder-put! t probe value)
      (let* ((result (jolt-persistent! t)) (entry (pmap-entry-at result probe)))
        (and (= (key-hash stored) (key-hash "BB"))
             (not (eq? stored probe)) (not (pmap-array? result))
             (eq? (car entry) stored) (eq? (cdr entry) value)))))

;; The builder's symbol keys and jolt-keyword split a name with converters.ss's
;; keyword-split-index. Its operand runs once, and sees the caller's bindings
;; of the names the macro uses inside. The Gambit kernel test
;; (host/gambit/kernel-test.ss) runs the same rows.
(define (ok-equal name actual expected) (ok name (equal? actual expected)))
(for-each
  (lambda (row)
    (let ((s (car row)) (a 'a) (loop 'loop) (i 'i) (evals 0))
      (let* ((got (keyword-split-index
                    (begin (set! evals (+ evals 1))
                           (if (equal? (list a loop i) '(a loop i)) s "captured/x"))))
             (k (jolt-keyword s))
             (ns (keyword-t-ns k)))
        (ok-equal (string-append "keyword split: " s)
            (list got evals (if (string? ns) ns #f) (keyword-t-name k))
            (cons (cadr row) (cons 1 (if (cadr row) (cddr row) (list #f s))))))))
  '(("" #f "") ("/" #f "/") ("//" #f "//") ("/a" #f "/a") ("a/" #f "a/")
    ("a//" 1 "a" "/") ("a/b/c" 1 "a" "b/c") ("é/😀" 1 "é" "😀") ("n/ " 1 "n" " ")))

;; --- edges the implementation must keep -------------------------------------
(is "nil key"            "(get (persistent! (assoc! (transient {}) nil :v)) nil)" ":v")
(is "collection key"     "(get (persistent! (assoc! (transient {}) [1 2] :v)) [1 2])" ":v")
(is "dangling key pads"  "(= {:a 1 :b nil} (persistent! (assoc! (transient {}) :a 1 :b)))" "true")
(is "vector? is false"   "(vector? (transient []))" "false")
(ok "transient refuses a sorted map" (guard (e (#t #t)) (ev "(transient (sorted-map :b 2))") #f))
(ok "transient refuses a sorted set" (guard (e (#t #t)) (ev "(transient (sorted-set 1))") #f))
(ok "lone key throws"        (guard (e (#t #t)) (ev "(persistent! (assoc! (transient {}) :a))") #f))
(ok "use after persistent!"  (guard (e (#t #t)) (ev "(let [t (transient [])] (persistent! t) (conj! t 1))") #f))

(is "vector reduction appends a relaxed slice after a based transient's buffer"
    "(let [v (vec (range 1100)) src (subvec v 17 1089) base (subvec v 100 201)
           t (conj! (transient base) :tail) r (reduce conj! t src)]
       (and (identical? t r)
            (= (persistent! (assoc! r 102 :edit))
               (vec (concat base [:tail :edit] (range 18 1089))))
            (= src (vec (range 17 1089)))))"
    "true")
(is "vector reduction accepts an empty source on a retired transient"
    "(let [t (transient [])] (persistent! t) (identical? t (reduce conj! t [])))" "true")
(is "vector reduction rejects a write to a retired transient"
    "(let [t (transient [:a])] (persistent! t)
       (try (reduce conj! t [:b]) false (catch IllegalAccessError _ true)))" "true")
(is "custom reducer on a vector can stop before the last leaf"
    "(persistent! (reduce (fn [t x] (if (= x 3) (reduced t) (conj! t x)))
                          (transient [:a]) (vec (range 64))))" "[:a 0 1 2]")
(is "map reduction keeps prior entries when a later pair is malformed"
    "(let [t (transient {})]
       (try (reduce conj! t [nil [:a false] {:b 2} [:bad] [:late 3]])
            false
            (catch IllegalArgumentException _ (= (persistent! t) {:a false :b 2}))))"
    "true")
(is "map and set reductions consume exactly the relaxed slice"
    "(let [xs (subvec (vec (range 2000)) 17 1093)
           pairs (subvec (mapv (fn [k] [k (inc k)]) (range 2000)) 17 1093)]
       (and (= (set xs) (persistent! (reduce conj! (transient #{}) xs)))
            (= (zipmap xs (map inc xs)) (persistent! (reduce conj! (transient {}) pairs)))))"
    "true")
(is "a hash callback can retire a transient before the next leaf element"
    "(do (deftype RetiringKey [t] clojure.lang.IHashEq (hasheq [_] (persistent! t) 0))
         (let [t (transient #{})]
           (try (reduce conj! t [(RetiringKey. t) :late]) false
                (catch IllegalAccessError _ true))))"
    "true")
(is "reentrant compact edits retain nested writes and call equals once per stored key"
    "(do (deftype EditOnEquals [id action]
           Object (hashCode [_] 42)
           (equals [_ o]
             (when (instance? EditOnEquals o) (when-let [f @action] (f id)))
             (and (instance? EditOnEquals o) (= id (.-id ^EditOnEquals o)))))
         (every? true?
           (for [put? [true false] collision? [true false] writes [1 12]]
             (let [action (atom nil) seen (atom #{}) k (EditOnEquals. 1 action)
                   probe (EditOnEquals. 1 action) m (zipmap (range 64) (range 64))
                   src (assoc (if collision? (assoc m (EditOnEquals. 0 action) :other) m) k :old)
                   t (transient src)]
               (reset! action (fn [id]
                                (when (contains? @seen id) (throw (ex-info \"replayed equals\" {})))
                                (swap! seen conj id)
                                (when (= id 1) (dotimes [i writes] (assoc! t (+ 1000 i) i)))))
               (if put? (assoc! t probe :new) (dissoc! t probe))
               (reset! action nil)
               (let [result (persistent! t)
                     expected (merge (if put? (assoc src k :new) (dissoc src k))
                                     (zipmap (range 1000 (+ 1000 writes)) (range writes)))]
                 (and (contains? @seen 1) (= :old (get src k)) (not (contains? src 1000))
                      (= (count expected) (count result)) (= expected result)))))))"
    "true")

(is "a stored key can edit the transient when rehashed to split a leaf"
    "(do (deftype HashOnSplit [id h action]
           Object (equals [_ o] (and (instance? HashOnSplit o) (= id (.-id ^HashOnSplit o))))
           clojure.lang.IHashEq (hasheq [_] (when-let [f @action] (f)) h))
         (let [action (atom nil) calls (atom 0) k (HashOnSplit. 0 0 action)
               other (HashOnSplit. 1 1024 (atom nil)) src (hash-set k) t (transient src)]
           (reset! action #(if (= 1 (swap! calls inc)) (conj! t :nested)
                               (throw (ex-info \"replayed hash\" {}))))
           (conj! t other)
           (reset! action nil)
           (and (= 1 @calls) (= #{k} src) (= #{k other :nested} (persistent! t)))))"
    "true")

;; --- one-way promotion: a transient that grew past the array limit and shrank
;; back comes down a HASH map (JVM TransientArrayMap promotes on the way up and
;; never returns; jolt used to decide lazily from the final count).
(is "promoted stays hash (type)"
    "(type (persistent! (reduce dissoc! (reduce (fn [t i] (assoc! t i i)) (transient {}) (range 20)) (range 17))))"
    "clojure.lang.PersistentHashMap")
(is "promoted stays hash (contents)"
    "(= {17 17 18 18 19 19} (persistent! (reduce dissoc! (reduce (fn [t i] (assoc! t i i)) (transient {}) (range 20)) (range 17))))"
    "true")
;; a transient promotes at CAPACITY regardless of key type (TransientArrayMap:
;; the keyword-to-64 extension is the persistent assoc path only), so 9 keyword
;; keys through (transient {}) come out a hash map on the JVM and here.
(is "9 kw keys promote to hash" "(type (persistent! (reduce (fn [t k] (assoc! t k k)) (transient {}) (map keyword (map (fn [i] (str \"k\" i)) (range 9))))))" "clojure.lang.PersistentHashMap")
(is "8 kw keys stay array" "(keys (persistent! (reduce (fn [t k] (assoc! t k k)) (transient {}) (map keyword (map (fn [i] (str \"k\" i)) (range 8))))))" "(:k0 :k1 :k2 :k3 :k4 :k5 :k6 :k7)")
(is "transient of a large kw array map keeps its capacity" "(let [m (apply array-map (mapcat (fn [i] [(keyword (str \"k\" i)) i]) (range 12)))] (= (keys m) (keys (persistent! (transient m)))))" "true")

;; --- the leaf-sharing trap at DEPTH: a source map big enough to be a real HAMT ---
;; A claimed node's arr is a shallow copy, so the (cons k v) leaves still belong
;; to the source; overwriting a value must cons a fresh pair, never mutate one.
(is "source HAMT unchanged (1000)"
    "(let [m (into {} (map (fn [i] [i i]) (range 1000))) t (transient m)] (assoc! t 500 :new) (persistent! t) (get m 500))"
    "500")
(is "overwritten key in source HAMT (1000)"
    "(let [m (into {} (map (fn [i] [i i]) (range 1000))) t (transient m)] (assoc! t 500 :new) (get (persistent! t) 500))"
    ":new")
(is "source HAMT still equal (1000)"
    "(let [m (into {} (map (fn [i] [i i]) (range 1000))) t (transient m)] (assoc! t 500 :new) (persistent! t) (= m (into {} (map (fn [i] [i i]) (range 1000)))))"
    "true")

;; --- hash collisions through the editable path -------------------------------
;; "Aa" and "BB" share a hasheq, so they land in one collision bucket. The map
;; must be in HASH mode for that bucket to exist at all — with only a handful of
;; entries it stays an array map and the row proves nothing — so pad past the
;; array limit first. Each row re-asserts the collision itself, so if the pair
;; ever stops colliding these fail loudly instead of quietly going vacuous.
(is "collision pair still collides" "(= (hash \"Aa\") (hash \"BB\"))" "true")
(is "collision keys all retrievable"
    "(let [m (persistent! (reduce (fn [t s] (assoc! t s s)) (transient {}) (concat (map (fn [i] (str \"k\" i)) (range 50)) [\"Aa\" \"BB\"])))] (and (= 52 (count m)) (= \"Aa\" (get m \"Aa\")) (= \"BB\" (get m \"BB\")) (= (hash \"Aa\") (hash \"BB\"))))"
    "true")
(is "persistent dissoc collapses bucket"
    "(let [m (dissoc (persistent! (reduce (fn [t s] (assoc! t s s)) (transient {}) (concat (map (fn [i] (str \"k\" i)) (range 50)) [\"Aa\" \"BB\"]))) \"Aa\")] (and (= 51 (count m)) (= \"BB\" (get m \"BB\")) (nil? (get m \"Aa\"))))"
    "true")
(is "dissoc! collapses bucket"
    "(let [t (reduce (fn [t s] (assoc! t s s)) (transient {}) (concat (map (fn [i] (str \"k\" i)) (range 50)) [\"Aa\" \"BB\"])) _ (dissoc! t \"Aa\") m (persistent! t)] (and (= 51 (count m)) (= \"BB\" (get m \"BB\")) (nil? (get m \"Aa\"))))"
    "true")

(is "packed map order and counts survive transient removals and replacements"
    "(let [ks (vec (concat (range 1024) [nil false \"Aa\" \"BB\"]))
           source (zipmap ks ks)
           removed (vec (take-nth 3 ks))
           t (reduce dissoc! (transient source) removed)
           pairs (mapv (fn [k] [k false]) (reverse ks))
           result (persistent! (reduce conj! t pairs))
           expected (reduce conj (apply dissoc source removed) pairs)]
       (and (= source (zipmap ks ks)) (= (count ks) (count result))
            (= (vec expected) (vec result)) (= expected result)))"
    "true")

;; --- linear, not quadratic: 200k builds finish near-instantly ---------------
(is "big vector build"  "(count (persistent! (reduce conj! (transient []) (range 200000))))" "200000")
(is "big map build"     "(count (persistent! (reduce (fn [t i] (assoc! t i i)) (transient {}) (range 200000))))" "200000")
(is "big set build"     "(count (persistent! (reduce conj! (transient #{}) (range 200000))))" "200000")
(is "big map see-through count" "(let [t (reduce (fn [t i] (assoc! t i i)) (transient {}) (range 200000))] [(count t) (get t 199999) (contains? t 0)])" "[200000 199999 true]")
(is "big zipmap"        "(count (zipmap (range 200000) (range 200000)))" "200000")
(is "big array-map source" "(count (persistent! (reduce (fn [t i] (assoc! t i i)) (transient (apply array-map (range 200))) (range 200000))))" "200000")

;; --- a vector built from a flat source is built as a trie, not by conj ------
;; persistent! hands its buffer to make-pvec, which for more than 32 elements
;; conj'd one element at a time — each conj a fresh tail copy, so a 26k-element
;; build allocated 5.5 MB for 210 KB of leaves and took 1 ms. The trie is now
;; assembled bottom-up: leaves of 32 straight from the source, branches over
;; them, the last 1..32 as the tail — the shape every conj would have produced,
;; so nth/conj/pop/subvec/seq read it as any other vector. Bytes are
;; deterministic: per element, the leaf slot (8) plus the branch and tail
;; share, well under 16. The same build serves vec, (apply vector …), mapv and
;; jolt-vector with many arguments.
(define (bytes-per-element n thunk)
  (thunk)
  (let ((b0 (sstats-bytes (statistics))))
    (do ((i 0 (fx+ i 1))) ((fx= i 20)) (thunk))
    (quotient (quotient (- (sstats-bytes (statistics)) b0) 20) n)))
(let* ((n 26000) (src (make-vector n 7))
       (per (bytes-per-element n (lambda () (make-pvec src)))))
  (printf "  make-pvec from a flat ~a-element vector: ~a bytes/element\n" n per)
  (ok "make-pvec builds the trie in bulk (<= 16 bytes per element, was ~210)" (<= per 16)))
(let* ((n 26000)
       ;; compiled once; the source is a vector (reduce walks it with no seq cells),
       ;; so what is measured is conj!'s buffer growth plus persistent!'s trie
       (build (jolt-compile-eval "(let [v (vec (range 26000))] (fn [] (persistent! (reduce conj! (transient []) v))))" "user"))
       (per (bytes-per-element n (lambda () (jolt-invoke0 build)))))
  (printf "  conj! x26k + persistent!: ~a bytes/element\n" per)
  (ok "a large transient vector build stays under 48 bytes per element (buffer growth + trie)" (<= per 48)))
;; the bulk-built trie is the conj-built trie: same reads at every boundary
(let* ((n 1057)   ; 33 full leaves + a 1-element tail: a two-level root
       (src (let ((v (make-vector n))) (do ((i 0 (fx+ i 1))) ((fx= i n)) (vector-set! v i i)) v))
       (bulk (make-pvec src))
       (conjd (let loop ((p empty-pvec) (i 0)) (if (fx= i n) p (loop (pvec-conj p i) (fx+ i 1))))))
  (ok "bulk build has the conj build's count, shift, tail and root shape"
      (and (= (pvec-cnt bulk) (pvec-cnt conjd)) (= (pvec-shift bulk) (pvec-shift conjd))
           (equal? (pvec-tail bulk) (pvec-tail conjd)) (equal? (pvec-root bulk) (pvec-root conjd))))
  (ok "every element reads back, and conj/pop/nth after the bulk build agree with the list"
      (and (let lp ((i 0)) (or (fx= i n) (and (= i (pvec-nth-d bulk i #f)) (lp (fx+ i 1)))))
           (= n (pvec-nth-d (pvec-conj bulk n) n #f))
           (= (fx- n 1) (pvec-cnt (pvec-pop bulk)))
           (= (fx- n 2) (pvec-nth-d (pvec-pop bulk) (fx- n 2) #f)))))
(let* ((n 26000)
       (mv (jolt-compile-eval "(let [v (vec (range 26000))] (fn [] (mapv inc v)))" "user"))
       (per (bytes-per-element n (lambda () (jolt-invoke0 mv)))))
  (printf "  mapv inc over 26k: ~a bytes/element\n" per)
  (ok "mapv over one collection is the transient fold (<= 48 bytes per element, was ~180)" (<= per 48)))
(let ((sizes '(33 64 65 1024 1025 1056 1057 33000)))
  (ok "bulk and conj builds agree at every tail/root boundary"
      (let loop ((ss sizes))
        (or (null? ss)
            (let* ((n (car ss))
                   (src (let ((v (make-vector n))) (do ((i 0 (fx+ i 1))) ((fx= i n)) (vector-set! v i i)) v))
                   (bulk (make-pvec src))
                   (conjd (let lp ((p empty-pvec) (i 0)) (if (fx= i n) p (lp (pvec-conj p i) (fx+ i 1))))))
              (and (= (pvec-shift bulk) (pvec-shift conjd))
                   (equal? (pvec-root bulk) (pvec-root conjd))
                   (equal? (pvec-tail bulk) (pvec-tail conjd))
                   (loop (cdr ss))))))))

;; --- a transient vector shares its source: O(1) creation ---------------------
;; The JVM's TransientVector starts from the source's root and tail, so
;; (into big-v xs) costs the xs. jolt flattened the whole source into a buffer
;; and persistent! rebuilt the trie, so each (into v [x]) was O(count v) and a
;; loop of them quadratic (writ's into-inside-vswap!). A source past one tail
;; chunk is now the transient's base; conj! buffers past it and persistent!
;; appends the buffer a chunk at a time — the shape a conj loop would build.
(let ((bases '(33 64 65 1024 1025 1056 1057 33000)) (adds '(0 1 31 32 33 100 1100)))
  (ok "persistent! of a based transient is the conj-built trie at every boundary"
      (let loop ((bs bases))
        (or (null? bs)
            (let ((b (car bs)))
              (and (let aloop ((as adds))
                     (or (null? as)
                         (let* ((k (car as))
                                (src (let lp ((p empty-pvec) (i 0)) (if (fx= i b) p (lp (pvec-conj p i) (fx+ i 1)))))
                                (want (let lp ((p src) (i 0)) (if (fx= i k) p (lp (pvec-conj p (fx+ b i)) (fx+ i 1)))))
                                (t (jolt-transient-new src))
                                (_ (do ((i 0 (fx+ i 1))) ((fx= i k)) (jolt-conj! t (fx+ b i))))
                                (got (jolt-persistent! t)))
                           (and (= (pvec-cnt got) (pvec-cnt want)) (= (pvec-shift got) (pvec-shift want))
                                (equal? (pvec-root got) (pvec-root want)) (equal? (pvec-tail got) (pvec-tail want))
                                (= b (pvec-cnt src))
                                (aloop (cdr as))))))
                   (loop (cdr bs))))))))
(is "based: reads see base and buffer"
    "(let [t (conj! (transient (vec (range 100))) :x :y)] [(count t) (get t 0) (nth t 99) (nth t 100) (get t 101) (get t 102 :none) (contains? t 101) (t 50)])"
    "[102 0 99 :x :y :none true 50]")
(is "based: assoc! into the base and the buffer"
    "(let [v (vec (range 100)) t (transient v)] (conj! t 100) (assoc! t 3 :a 100 :b 101 :c) [(get t 3) (persistent! t) (= v (vec (range 100)))])"
    (string-append "[:a [0 1 2 :a " (let lp ((i 4) (acc "")) (if (= i 100) acc (lp (+ i 1) (string-append acc (number->string i) " ")))) ":b :c] true]"))
(is "based: pop! through the buffer into the base, then conj!"
    "(let [v (vec (range 40)) t (conj! (transient v) :a :b)] (dotimes [_ 5] (pop! t)) (conj! t :z) [(count t) (nth t 37) (persistent! (pop! (pop! t))) (count v)])"
    "[38 :z [0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32 33 34 35] 40]")
(is "based: pop! a base to empty" "(let [t (transient (vec (range 33)))] (dotimes [_ 33] (pop! t)) [(count t) (persistent! (conj! t 1))])" "[0 [1]]")
(is "based: persistent! drops the source's meta" "(nil? (meta (persistent! (conj! (transient (with-meta (vec (range 40)) {:a 1})) 1))))" "true")
(is "based: unchanged base drops meta too" "(nil? (meta (persistent! (transient (with-meta (vec (range 40)) {:a 1})))))" "true")
(is "based: a subvec source comes back a plain vector"
    "(let [r (persistent! (conj! (transient (subvec (vec (range 2000)) 7 1500)) :e))] [(type r) (count r) (first r) (nth r 1492) (peek r) (= r (conj (vec (range 7 1500)) :e))])"
    "[clojure.lang.PersistentVector 1494 7 1499 :e true]")
(is "based: into big from a sequence" "(let [v (into (vec (range 1000)) (range 1000 3000))] [(count v) (nth v 1999) (= v (vec (range 3000)))])" "[3000 1999 true]")
;; (into v small-vector) appends the source's one chunk flat rather than catvec'ing
(is "into small vector across tail boundaries"
    "(every? (fn [[n k]] (= (into (vec (range n)) (vec (range n (+ n k)))) (vec (range (+ n k))))) (for [n [0 1 31 32 33 1055 1056 1057] k [1 2 31 32]] [n k]))"
    "true")
(is "into small vector keeps to's meta" "(meta (into (with-meta (vec (range 40)) {:a 1}) [1 2]))" "{:a 1}")
(is "into small vector onto an RRB vector" "(let [v (into (subvec (vec (range 2000)) 3 1700) [:a :b])] [(count v) (nth v 0) (peek v) (= v (conj (vec (range 3 1700)) :a :b))])" "[1699 3 :b true]")
(is "into a map entry" "(let [v (into (first {:a 1}) [2 3])] [v (map-entry? v) (vector? v)])" "[[:a 1 2 3] false true]")
(let* ((build (jolt-compile-eval "(let [v (vec (range 100000))] (fn [] (into v (list 1))))" "user"))
       (per (bytes-per-element 1 (lambda () (jolt-invoke0 build)))))
  (printf "  (into 100k-vector (list x)): ~a bytes\n" per)
  (ok "into a 100k vector allocates per element added, not per element held (<= 4096 bytes; it was O(count v))" (<= per 4096)))

;; --- 3-arg / 5-arg assoc! fast paths & hcoll-collapse immutability -----------
(is "3-arg assoc! on map (array & hash) and vector"
    "(let [tm (transient {}) _ (dotimes [i 20] (assoc! tm i (* i 2)))
           _ (assoc! tm 5 :over)
           tv (transient [10 20]) _ (assoc! tv 0 11) _ (assoc! tv 2 30)
           m (persistent! tm) v (persistent! tv)]
       [(= (count m) 20) (= (get m 5) :over) (= (get m 19) 38) (= v [11 20 30])])"
    "[true true true true]")
(is "5-arg assoc! on map and vector"
    "(let [m (persistent! (assoc! (transient {}) :a 1 :b 2))
           v (persistent! (assoc! (transient [0 0]) 0 :x 1 :y))]
       [(= m {:a 1 :b 2}) (= v [:x :y])])"
    "[true true]")
(is "assoc! error checks on 3-arg, 5-arg, lone key, retired, non-transient"
    "(let [retired (let [t (transient {})] (persistent! t) t)
           catch-cls (fn [f] (try (f) :ok (catch Throwable t (.getSimpleName (class t)))))]
       [(catch-cls #(assoc! retired :a 1))
        (catch-cls #(assoc! retired :a 1 :b 2))
        (catch-cls #(assoc! {} :a 1))
        (catch-cls #(assoc! {} :a 1 :b 2))
        (catch-cls #(assoc! (transient {}) :lone))])"
    "[IllegalAccessError IllegalAccessError ClassCastException ClassCastException IllegalArgumentException]")
(is "assoc! custom ITransientAssociative on 3-arg, 5-arg, variadic"
    "(do (deftype CustomTAssoc [state]
           clojure.lang.ITransientAssociative
           (assoc [this k v] (swap! state assoc k v) this)
           clojure.lang.ITransientCollection
           (conj [this x] this)
           (persistent [_] @state))
         (let [t (CustomTAssoc. (atom {}))]
           (assoc! t :a 1)
           (assoc! t :b 2 :c 3)
           (assoc! t :d 4 :e 5 :f)
           (= (persistent! t) {:a 1 :b 2 :c 3 :d 4 :e 5 :f nil})))"
    "true")
(is "dissoc! hcoll collapse then assoc! in-place leaves source persistent map unchanged"
    "(let [src (into (zipmap (map #(str \"k\" %) (range 20)) (range 20)) {\"Aa\" :orig-a \"BB\" :orig-b})
           t (transient src)
           _ (dissoc! t \"BB\")
           _ (assoc! t \"Aa\" :mutated)
           res (persistent! t)]
       [(= (get src \"Aa\") :orig-a) (= (get src \"BB\") :orig-b)
        (= (get res \"Aa\") :mutated) (nil? (get res \"BB\"))])"
    "[true true true true]")
(is "get on transient map/vec/set/retired"
    "(let [tm (reduce (fn [t i] (assoc! t i (* i 10))) (transient {}) (range 20))
           tv (transient [:x :y :z])
           ts (conj! (transient #{}) :k)
           r (let [t (transient {})] (persistent! t) t)]
       [(get tm 7) (get tm 99 :miss) (get tv 1) (get tv 9 :miss) (get ts :k) (get ts :no :miss)
        (try (get r :a) :ok (catch IllegalAccessError _ :retired))])"
    "[70 :miss :y :miss :k :miss :retired]")
(is "1-entry hash transient set/map fast path: equality, hash, overwrite, empty, grow"
    "(let [s1 (persistent! (conj! (transient #{}) [:item 1]))
           s1-dup (persistent! (-> (transient #{}) (conj! (with-meta [:item 1] {:a 1})) (conj! (with-meta [:item 1] {:a 2}))))
           s0 (persistent! (-> (transient #{}) (conj! :x) (disj! :x)))
           m1 (persistent! (assoc! (transient clojure.lang.PersistentHashMap/EMPTY) :k 1))
           m1-ov (persistent! (-> (transient clojure.lang.PersistentHashMap/EMPTY)
                                  (assoc! (with-meta [1] {:tag :orig}) :v1)
                                  (assoc! (with-meta [1] {:tag :new}) :v2)))
           m0 (persistent! (-> (transient clojure.lang.PersistentHashMap/EMPTY) (assoc! :k 1) (dissoc! :k)))
           ks (mapv #(keyword \"ns\" (str \"k\" %)) (range 40))
           m-tr (persistent! (reduce (fn [t i] (assoc! t (nth ks i) i))
                                     (transient clojure.lang.PersistentHashMap/EMPTY) (range 40)))
           m-pr (reduce (fn [m i] (assoc m (nth ks i) i)) clojure.lang.PersistentHashMap/EMPTY (range 40))
           s-tr (persistent! (reduce conj! (transient #{}) ks))
           s-pr (reduce conj #{} ks)]
       [(= s1 #{[:item 1]}) (= (hash s1) (hash #{[:item 1]}))
        (= (count s1-dup) 1) (= (meta (first s1-dup)) {:a 1})
        (= s0 #{}) (zero? (count s0))
        (= m1 {:k 1}) (= (hash m1) (hash {:k 1}))
        (= (count m1-ov) 1) (= (get m1-ov [1]) :v2) (= (meta (first (keys m1-ov))) {:tag :orig})
        (= m0 {}) (zero? (count m0))
        (= m-tr m-pr) (= (hash m-tr) (hash m-pr)) (= (seq m-tr) (seq m-pr))
        (= s-tr s-pr) (= (hash s-tr) (hash s-pr)) (= (seq s-tr) (seq s-pr))])"
    "[true true true true true true true true true true true true true true true true true true true]")
(is "enode-freeze branch-only (dm=0, nm!=0), mixed (dm!=0, nm!=0), and collision bucket collapse"
    "(let [;; \"Aa\" and \"BB\" collide into an hcoll -> root enode has dm=0, nm!=0
           m-br-only (persistent! (-> (transient clojure.lang.PersistentHashMap/EMPTY)
                                      (assoc! \"Aa\" 1) (assoc! \"BB\" 2)))
           ;; collapsing the bucket back to 1 entry moves bit from nm back to dm
           m-collapse (persistent! (-> (transient clojure.lang.PersistentHashMap/EMPTY)
                                       (assoc! \"Aa\" 1) (assoc! \"BB\" 2) (dissoc! \"Aa\")))
           ;; dropping both empties the node completely -> empty-hnode
           m-empty (persistent! (-> (transient clojure.lang.PersistentHashMap/EMPTY)
                                    (assoc! \"Aa\" 1) (assoc! \"BB\" 2) (dissoc! \"Aa\") (dissoc! \"BB\")))
           ;; small vectors across 0, 1, 2, 8, 9, 32, 33 boundaries
           vs (mapv (fn [n] (persistent! (reduce conj! (transient []) (range n)))) [0 1 2 8 9 32 33])]
       [(= m-br-only {\"Aa\" 1 \"BB\" 2}) (= (hash m-br-only) (hash {\"Aa\" 1 \"BB\" 2}))
        (= m-collapse {\"BB\" 2}) (= (hash m-collapse) (hash {\"BB\" 2}))
        (= m-empty {}) (= (count m-empty) 0)
        (= vs (mapv #(vec (range %)) [0 1 2 8 9 32 33]))
        (= (mapv hash vs) (mapv #(hash (vec (range %))) [0 1 2 8 9 32 33]))])"
    "[true true true true true true true true]")

;; --- single-pass native frequencies ------------------------------------------
(is "frequencies empty and nil"
    "[(frequencies nil) (frequencies []) (frequencies ()) (frequencies {}) (frequencies #{}) (frequencies \"\")]"
    "[{} {} {} {} {} {}]")
(is "frequencies array mode preserves insertion order and type"
    "(let [m (frequencies [:b :a :b :c :a :b])]
       [(= m {:b 3 :a 2 :c 1}) (= (keys m) '(:b :a :c)) (= (type m) clojure.lang.PersistentArrayMap)])"
    "[true true true]")
(is "frequencies promotes to PersistentHashMap at 9 distinct keywords"
    "(let [m (frequencies (map #(keyword (str \"k\" %)) (range 9)))]
       [(= (count m) 9) (= (type m) clojure.lang.PersistentHashMap) (= (get m :k8) 1)])"
    "[true true true]")
(is "frequencies over pvec, subvec, strings, keywords, ints, sets, maps, lists, arrays"
    "(let [ints (mapv #(mod % 25) (range 500))
           strs (mapv #(str \"s-\" (mod % 25)) (range 500))
           kws  (mapv #(keyword (str \"kw-\" (mod % 25))) (range 500))
           sub  (subvec (vec (range 100)) 10 60)]
       [(= (count (frequencies ints)) 25) (= (get (frequencies ints) 7) 20)
        (= (count (frequencies strs)) 25) (= (get (frequencies strs) \"s-7\") 20)
        (= (count (frequencies kws)) 25)  (= (get (frequencies kws) :kw-7) 20)
        (= (count (frequencies sub)) 50)  (= (get (frequencies sub) 10) 1) (nil? (get (frequencies sub) 9))
        (= (frequencies #{:a :b :c}) {:a 1 :b 1 :c 1})
        (= (frequencies {:a 1 :b 2}) {[:a 1] 1 [:b 2] 1})
        (= (frequencies \"abracadabra\") {\\a 5 \\b 2 \\r 2 \\c 1 \\d 1})
        (= (frequencies '(1 2 1 3 2 1)) {1 3 2 2 3 1})
        (= (frequencies (int-array [1 2 1 3 1])) {1 3 2 1 3 1})])"
    "[true true true true true true true true true true true true true true]")
(is "frequencies over chunked and non-chunked lazy seqs"
    "(let [chunked (map #(mod % 50) (range 5000))
           non-chunked (take 200 (iterate #(mod (inc %) 10) 0))
           m1 (frequencies chunked)
           m2 (frequencies non-chunked)]
       [(= (count m1) 50) (= (get m1 42) 100) (= (count m2) 10) (= (get m2 3) 20)])"
    "[true true true true]")
(is "frequencies over custom IReduceInit"
    "(let [r (reify clojure.lang.IReduceInit
               (reduce [_ f init]
                 (loop [i 0 acc init]
                   (if (< i 30) (recur (inc i) (f acc (mod i 10))) acc))))
           m (frequencies r)]
       [(= (count m) 10) (= (get m 0) 3) (= (get m 9) 3)])"
    "[true true true]")
(is "frequencies key equivalence: 1 vs 1.0, hash-0 bucket, Aa/BB collisions, equal colls, key metadata"
    "(let [k1 (with-meta [1 2] {:tag :first})
           k2 (with-meta [1 2] {:tag :second})
           m-num (frequencies [1 1.0 1 1.0 2])
           m-z (frequencies (concat (range 1 15) [0 0.0 nil \"\" 0 nil \"\" 0.0 \"Aa\" \"BB\" \"Aa\" \"BB\" \"Aa\"]))
           m-coll (frequencies [[1 2] '(1 2) {:a 1 :b 2} (array-map :b 2 :a 1) #{1 2} #{2 1}])
           m-meta (frequencies [k1 k2])]
       [(= (get m-num 1) 2) (= (get m-num 1.0) 2) (= (count m-num) 3)
        (= (get m-z 0) 2) (= (get m-z 0.0) 2) (= (get m-z nil) 2) (= (get m-z \"\") 2)
        (= (get m-z \"Aa\") 3) (= (get m-z \"BB\") 2)
        (= (get m-coll [1 2]) 2) (= (get m-coll {:a 1 :b 2}) 2) (= (get m-coll #{1 2}) 2)
        (= (count m-coll) 3)
        (= (meta (first (keys m-meta))) {:tag :first}) (= (get m-meta [1 2]) 2)])"
    "[true true true true true true true true true true true true true true true]")
(is "frequencies with NaN keys creates distinct entries"
    "(let [m (frequencies [##NaN ##NaN ##NaN])] [(= (count m) 3) (= (vals m) '(1 1 1))])"
    "[true true]")
(let* ((n 100000)
       (run (jolt-compile-eval "(let [v (mapv #(mod % 1000) (range 100000))] (fn [] (frequencies v)))" "user"))
       (per (bytes-per-element n (lambda () (jolt-invoke0 run)))))
  (printf "  (frequencies 100k-int-vec, 1000 keys): ~a bytes/element\n" per)
  (ok "frequencies over repeated keys allocates near zero per element (<= 8 bytes/element)" (<= per 8)))

(printf "~a/~a passed~n" (- total fails) total)
(define t0-census-fails
  (not (t0-check-punt-census 50
                             '((unsupported-op . 10)
                               (direct-linking . 10)
                               (compile-files . 10))
                             #f)))
(exit (if (and (zero? fails) (not t0-census-fails)) 0 1))
