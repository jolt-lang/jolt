;; State image round-trip regression. Run:
;;   chez --script test/chez/state-image-test.ss
;;
;; Pins the two things the image format rests on: that a jolt value graph
;; survives write -> read unchanged (including sharing, cycles and every numeric
;; type), and that everything Chez's fasl refuses is either encoded as data or
;; refused with the path to it. Also pins the Chez behaviour the design assumes,
;; so a Chez upgrade that changes fasl fails here rather than in someone's image.

(import (chezscheme))
(load "host/chez/gate-boot.ss")
;; gate-boot's optimized profile compiles with generate-inspector-information off,
;; which suppresses the closure free-var NAMES ((io 'ref i) reports nothing).
;; The runtime half of a built binary never generates it either (build.ss
;; bld-runtime-chez-params) — a closure's capture layout comes from its maker
;; (image-fn-form-maker!), which is what the fnsrc rows below exercise. A
;; release build's APP half still has it on, and it is turned on here so the
;; fixture evals that read names directly through the inspector see what that
;; half sees; only code compiled after this point is affected.
(generate-inspector-information #t)
;; The fixtures below pin how the compiled back end's closures are registered and
;; read back (their inspector names, capture layout and folded constants).

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (ev s) (jolt-final-str (jolt-compile-eval (string-append "(do " s ")") "user")))
(define (is name s expect)
  (let ((got (ev s)))
    (set! total (+ total 1))
    (unless (string=? got expect)
      (set! fails (+ fails 1))
      (printf "FAIL: ~a\n  expected: ~a\n  actual:   ~a\n" name expect got))))

;; Keyed by PID, the way aot-fingerprint-test.ss does it. (random 100000) is not
;; random across PROCESSES — Chez seeds its generator the same way every start,
;; so every run of this file picked the identical name and two concurrent runs
;; deleted each other's image ("image: no such file", from whichever lost).
(define tmp (string-append (host-temp-dir) "/jolt-image-test-" (number->string (get-process-id)) ".jimg"))

;; An image names the producer of an unwalked lazy seq, so a name once released
;; keeps answering. These are 0.8.35's; add a release's new ones, drop none.
(for-each (lambda (name) (ok (format "lazy producer ~a still resolves" name) (procedure? (lazy-src-proc-of name))))
  '(array-seq concat concat-inner concat-more concat2 cons-tail cycle drop drop-while empty filter filter-chunk filter-more hamt-chunk hamt-chunk-resume indexed-rseq iterate map-chunk map-more map1 mapN mapN-more mapcat mapcat-seq partition partition-more queue-walk range range-from remove remove-chunk remove-more repeat repeat-val rest sorted-walk sqcat-tail str-seq take take-walk take-while take-while-top vec-rseq))
(ok "a lazy producer this jolt lacks is refused by name"
  (guard (e (#t (string=? "image: no lazy seq producer nope in this jolt"
                          (jolt-invoke1 (var-deref "clojure.core" "ex-message") (jolt-unwrap-throw e)))))
    (image-lazy-producer 'nope) #f))
(ok "a 0.8.35 partition tail starts from the partition before it"
  (equal? '((3 4) (5 6))
          (map seq->list (seq->list ((lazy-src-proc-of 'partition-more) '(2 2 #f #f) (list->cseq '(1 2 3 4 5 6)))))))
(define refstub-tmp (string-append (host-temp-dir) "/jolt-image-refstub-" (number->string (get-process-id)) ".txt"))
(define (cleanup!) (when (file-exists? tmp) (delete-file tmp)))

;; --- Chez substrate the format depends on ------------------------------------
;; If any of these change, the encoding assumptions change with them.
(define (fasl-bytes obj . pred)
  (call-with-bytevector-output-port
    (lambda (p) (if (null? pred) (fasl-write obj p) (fasl-write obj p (car pred))))))

(ok "data-only fasl is machine-independent (byte 12 = 0)"
    (fx=? 0 (bytevector-u8-ref (fasl-bytes (list 1 "two" 'three 4.0)) 12)))
(ok "records/cycles/bignums stay machine-independent"
    (and (fx=? 0 (bytevector-u8-ref (fasl-bytes (list (expt 2 200) -0.0 +nan.0 1/3)) 12))
         (fx=? 0 (bytevector-u8-ref (fasl-bytes (let ((v (vector 1))) (list v v))) 12))))
(ok "fasl-write refuses procedures"
    (call/cc (lambda (k) (with-exception-handler (lambda (e) (k #t))
                           (lambda () (fasl-bytes car) #f)))))
(ok "fasl-write refuses non-eq hashtables"
    (call/cc (lambda (k) (with-exception-handler (lambda (e) (k #t))
                           (lambda () (fasl-bytes (make-hashtable equal-hash equal?)) #f)))))
(ok "eq hashtables fasl fine"
    (let ((h (make-eq-hashtable)))
      (hashtable-set! h 'a 1)
      (not (not (fasl-bytes h)))))
(ok "externals vector length mismatch fails loudly"
    (call/cc (lambda (k) (with-exception-handler (lambda (e) (k #t))
                           (lambda ()
                             (fasl-read (open-bytevector-input-port (fasl-bytes (list car) procedure?))
                                        'load (vector))
                             #f)))))

;; --- value round-trip ---------------------------------------------------------
(define (roundtrip-expr expr)
  ;; write EXPR's value to the image, read it back, print it
  (cleanup!)
  (ev (string-append "(jolt.host/image-write! \"" tmp "\" " expr ")"))
  (ev (string-append "(pr-str (jolt.host/image-read \"" tmp "\"))")))

(define (rt name expr expect)
  (let ((got (roundtrip-expr expr)))
    (set! total (+ total 1))
    (unless (string=? got expect)
      (set! fails (+ fails 1))
      (printf "FAIL: round-trip ~a\n  expected: ~a\n  actual:   ~a\n" name expect got))))

(rt "vector"      "[1 2 3]"                        "[1 2 3]")
(rt "map"         "{:a 1 :b 2}"                    "{:a 1, :b 2}")
(rt "nested"      "{:xs [1 {:y #{3}}] :s \"hi\"}"  "{:xs [1 {:y #{3}}], :s \"hi\"}")
(rt "set"         "#{1 2 3}"                       "#{1 3 2}")
(rt "list"        "'(1 2 3)"                       "(1 2 3)")
(rt "keywords"    "[:a :b/c]"                      "[:a :b/c]")
(rt "symbols"     "'[a b/c]"                       "[a b/c]")
(rt "nil/bool"    "[nil true false]"               "[nil true false]")
(rt "strings"     "[\"a\" \"\"]"                   "[\"a\" \"\"]")
(rt "chars"       "[\\a \\newline]"                "[\\a \\newline]")
(rt "ratio"       "(/ 1 3)"                        "1/3")
(rt "bigint"      "(* 99999999999 99999999999)"    "9999999999800000000001N")
(rt "double"      "[1.5 -0.0]"                     "[1.5 -0.0]")
(rt "empty colls" "[[] {} #{} ()]"                 "[[] {} #{} ()]")
(rt "record"      "(do (defrecord P [x y]) (->P 1 2))" "#user.P{:x 1, :y 2}")
;; an enum constant travels by class and name and comes back as THE constant
(cleanup!)
(ev (string-append "(jolt.host/image-write! \"" tmp "\" [java.util.concurrent.TimeUnit/DAYS java.nio.file.StandardOpenOption/SYNC])"))
(ok "a restored enum constant is the live one"
    (equal? (ev (string-append "(let [[u o] (jolt.host/image-read \"" tmp "\")] (pr-str [(identical? u java.util.concurrent.TimeUnit/DAYS) (identical? o java.nio.file.StandardOpenOption/SYNC) (str u)]))"))
            "[true true \"DAYS\"]"))
;; so does a class, the host's or a program's own type, and an instance is still of it
(cleanup!)
(ev "(defrecord ImgCls [a]) (deftype ImgClsT [a])")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" {:s String :r ImgCls :t [ImgClsT] :by {ImgCls 1 String 2} :i (->ImgCls 1)})"))
(ok "a restored class is the live one"
    (equal? (ev (string-append "(let [m (jolt.host/image-read \"" tmp "\")] (pr-str [(identical? String (:s m)) (identical? ImgCls (:r m)) (identical? ImgClsT (first (:t m))) (identical? ImgCls (class (:i m))) (map (:by m) [ImgCls String]) (.get (java.util.HashMap. (:by m)) ImgCls)]))"))
            "[true true true true (1 2) 1]"))

(define (str-has? s sub)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i 0))
      (cond ((fx>? (fx+ i m) n) #f)
            ((string=? (substring s i (fx+ i m)) sub) #t)
            (else (loop (fx+ i 1)))))))
(define (refusal-of expr)
  (cleanup!)
  (call/cc (lambda (k)
    (with-exception-handler
      (lambda (e) (k (if (jolt-ex-info-record? e)
                         (jolt-ex-info-record-message e)
                         (call/cc (lambda (k2)
                           (with-exception-handler (lambda (_) (k2 "?"))
                             (lambda () (condition->message-string e))))))))
      (lambda ()
        (ev (string-append "(jolt.host/image-write! \"" tmp "\" " expr ")"))
        "WROTE")))))

;; A closure with no source to rebuild from. It used to be enough to reach for a
;; core-tier one -- (partial + 1) -- because clojure.core's literals were never
;; registered. They are now, so the fixture has to be a procedure that was never
;; ANALYZED at all: one this test makes in Scheme and hands to a var.
;; Held INSIDE a vector, not as the var's root: a var root is nameable, and a
;; nameable procedure travels as its var's name. This one is reachable only as
;; data, so nothing can name it. Variadic, since it stands in for a watch fn and
;; a map fn alike.
(def-var! "user" "raw-holder"
  (jolt-vector (lambda args (if (null? args) jolt-nil (car args)))))
;; The same kind of unnameable closure, shaped as a comparator: a sort reads
;; its answer as a number, as AFunction.compare does.
(def-var! "user" "raw-cmp-holder"
  (jolt-vector (lambda (a b) (jolt-compare a b))))

;; --- the value-kind matrix: restored values must still WORK ---------------------
;; `rt` above compares printed forms, which settles a value type. It settles
;; nothing for a value whose identity IS its meaning: = is identity for an atom, a
;; delay, a regex, an array and a StringBuilder, so a restored one can print
;; correctly and be dead. These rows bind the restored value and USE it.
;;
;; Every kind here round-trips today and none of it was pinned; probing the
;; language kind by kind is what found the gaps the rest of this epic closes
;; (jolt-1vfl).
(define (rtu name expr probe expect)
  (cleanup!)
  (ev (string-append "(jolt.host/image-write! \"" tmp "\" " expr ")"))
  (def-var! "user" "$rt"
    (jolt-compile-eval (string-append "(jolt.host/image-read \"" tmp "\")") "user"))
  (is name (string-append "(pr-str " probe ")") expect))

;; reference types — restored, they must still deref, mutate and settle
(rtu "atom"        "(atom {:a 1})"
     "[(deref $rt) (do (swap! $rt assoc :b 2) (deref $rt))]" "[{:a 1} {:a 1, :b 2}]")
(rtu "volatile"    "(volatile! 1)"
     "[(deref $rt) (do (vreset! $rt 9) (deref $rt))]"        "[1 9]")

;; a restored nil must be THE nil. Without the walk arm mapping it back,
;; fasl materialized a second jolt-nil-t that answered nil? but failed
;; identical? and =, so comparing restored data against freshly built data
;; was false anywhere a nil sat (value, vector slot, map key or record field).
(rtu "nil identity" "{:a nil :b [nil] :c {nil 1}}"
     "[(identical? (:a $rt) nil) (= $rt {:a nil :b [nil] :c {nil 1}}) (= (get-in $rt [:b 0]) nil) (get-in $rt [:c nil])]"
     "[true true true 1]")
(rtu "delay unforced" "(delay (+ 1 2))"
     "[(realized? $rt) (deref $rt) (realized? $rt)]"         "[false 3 true]")
(rtu "delay forced"   "(let [d (delay (+ 1 2))] @d d)"
     "[(realized? $rt) (deref $rt)]"                         "[true 3]")
(rtu "delay failed"   "(let [d (delay (throw (ex-info \"no\" {:a 1})))] (try @d (catch Throwable _)) [d d])"
     "(let [seen (fn [d] (try @d (catch clojure.lang.ExceptionInfo e e))) [a b] $rt] [(realized? a) (ex-data (seen a)) (identical? a b) (identical? (seen a) (seen b))])"
     "[true {:a 1} true true]")
(rtu "delay whose answer holds it"
     "(let [h (atom nil) d (delay [h @h])] (reset! h d) @d {:h h :d d})"
     "(let [{:keys [h d]} $rt [h2 d2] @d] [(identical? d @h) (identical? h h2) (identical? d d2)])"
     "[true true true]")
(rtu "delay whose body holds it"
     "(let [h (atom nil) d (delay [h @h])] (reset! h d) {:h h :d d})"
     "(let [{:keys [h d]} $rt was (realized? d) [h2 d2] @d] [was (realized? @h) (identical? d @h) (identical? h h2) (identical? d d2)])"
     "[false true true true true]")
;; A body run once keeps its captures in a box, which nothing but the box itself
;; describes where the literal has no maker: outside any def, and over a letfn's fn.
(rtu "lazy seq made outside a def" "(let [h (atom 5)] (lazy-seq [h @h]))"
     "(let [[h v] $rt] [(realized? $rt) @h v])"              "[true 5 5]")
(rtu "lazy seq over a letfn's fn" "(letfn [(g [x] (if x x (g 1)))] [(lazy-seq [(g nil)]) (delay (g 2))])"
     "(let [[s d] $rt] [(realized? s) (first s) @d])"        "[false 1 2]")

(cleanup!)
(ev (string-append "(let [d (delay 42)] (locking d (jolt.host/image-write! \"" tmp "\" d)))"))
(ok "capturing a locked delay leaves the restored monitor unlocked"
    (equal? (ev (string-append "(let [d (jolt.host/image-read \"" tmp "\")]"
                               " (pr-str [(Thread/holdsLock d) @d (locking d (Thread/holdsLock d))]))"))
            "[false 42 true]"))

;; NOT here: promise, future, agent, and a realized lazy seq. Each carries OS
;; synchronisation state that the image copies as data, so what comes back holds
;; dead primitives (jolt-ojoh). They get pinned with that fix, not before —
;; a passing row here would enshrine the bug.

;; seq kinds

;; literals whose printed form is not the whole story
(rtu "regex"       "#\"a+b\""
     "[(str $rt) (re-find $rt \"xaabz\")]"                   "[\"a+b\" \"aab\"]")
;; a USED regex holds its compiled engine (procedures) in its irx-cell; the
;; image writes the source alone and the restored one recompiles on use. It
;; used to refuse: "cannot write #<procedure> at irx-cell -> 3".
(rtu "regex used"  "(let [r #\"a(b+)\"] (re-find r \"xabbz\") r)"
     "[(str $rt) (re-find $rt \"xabbz\")]"                  "[\"a(b+)\" [\"abb\" \"bb\"]]")
(rtu "regex compiled with flags"
     "(let [r (java.util.regex.Pattern/compile \"^x\" java.util.regex.Pattern/MULTILINE)] (re-find r \"y\\nx\") r)"
     "[(re-find $rt \"y\\nx\") (.flags $rt)]"               "[\"x\" 8]")
(rtu "class token" "String"     "[(str $rt) (instance? $rt \"x\")]"
     "[\"class java.lang.String\" true]")
;; a File drops a trailing separator, and macOS's TMPDIR ends in one
(define tmp-root
  (let ((d (host-temp-dir)))
    (if (and (> (string-length d) 1) (char=? (string-ref d (- (string-length d) 1)) #\/))
        (substring d 0 (- (string-length d) 1))
        d)))
(rtu "File"        (string-append "(java.io.File. \"" tmp-root "\")")
     "[(.getPath $rt) (.isDirectory $rt)]"                   (string-append "[\"" tmp-root "\" true]"))

;; arrays and StringBuilder are mutable host objects: contents, and still writable
(rtu "byte-array"   "(byte-array [1 2 3])"      "(vec $rt)"  "[1 2 3]")
(rtu "double-array" "(double-array [1.0 2.5])"  "(vec $rt)"  "[1.0 2.5]")
(rtu "object-array" "(object-array [1 :a])"     "(vec $rt)"  "[1 :a]")
;; one per BACKING: a byte array is a bytevector, an int/long array an fxvector,
;; and a long array that outgrew the fixnum range a boxed vector — each is a
;; different fasl object, and each has to come back both readable and writable.
(rtu "int-array"    "(int-array [1 2 3])"       "(do (aset $rt 0 9) (vec $rt))" "[9 2 3]")
(rtu "long-array"   "(long-array [1 2])"        "(do (aset $rt 1 7) (vec $rt))" "[1 7]")
(rtu "widened long-array" "(doto (long-array 2) (aset 0 Long/MAX_VALUE))"
     "(do (aset $rt 1 3) (vec $rt))"                         "[9223372036854775807 3]")
(rtu "byte-array is writable" "(byte-array 2)"
     "(do (aset $rt 0 200) (vec $rt))"                       "[-56 0]")
;; an array seq's cells name their array (seq.ss array-head) and read it on first:
;; a restored one still reads the restored array, the one it travelled with
(rtu "array seq" "(let [a (int-array [1 2 3]) s (seq a)] (next s) [a s])"
     "(do (aset (first $rt) 1 8) [(vec (second $rt)) (count (rest (second $rt)))])" "[[1 8 3] 2]")
(rtu "StringBuilder" "(StringBuilder. \"ab\")"
     "(do (.append $rt \"c\") (str $rt))"                    "\"abc\"")

;; --- lazy sequences built by clojure.core (jolt-a6k2) --------------------------
;; A lazy seq whose thunk is a jolt `lazy-seq` form already travels: the thunk is
;; an ordinary fn literal, so it registers and rebuilds like any closure, and the
;; restored seq is still lazy (an infinite one keeps generating). What did not
;; travel is a thunk clojure.core built -- map/filter/range/take/rest/cons build
;; theirs as Chez lambdas in seq.ss, runtime Scheme with no source form -- and
;; ONE core call anywhere in a chain poisoned the whole thing.
(ev "(defn img-nat [n] (lazy-seq (cons n (img-nat (inc n)))))")

(rtu "core map, unrealized"  "(map inc [1 2 3])"       "(vec $rt)"  "[2 3 4]")
(rtu "core filter"           "(filter odd? [1 2 3 4])" "(vec $rt)"  "[1 3]")
(rtu "core range"            "(range 3)"               "(vec $rt)"  "[0 1 2]")
(rtu "rest of a user lazy"   "(rest (img-nat 0))"      "(vec (take 3 $rt))" "[1 2 3]")
(rtu "core map over a user lazy" "(map inc (img-nat 0))" "(vec (take 3 $rt))" "[1 2 3]")
(rtu "take of a user lazy"   "(take 3 (img-nat 0))"    "(vec $rt)"  "[0 1 2]")
(rtu "cons onto a user lazy" "(cons 9 (img-nat 0))"    "(vec (take 3 $rt))" "[9 0 1]")

;; and the point of carrying it as a producer rather than forcing it at dump: the
;; restored seq is STILL LAZY. Forcing would both hang on an infinite seq and
;; move when the side effect runs.
(ev "(def img-lazy-count (atom 0))")
(rtu "a restored core lazy seq is still lazy"
     "(map (fn [x] (swap! img-lazy-count inc) x) [1 2 3])"
     "[(deref img-lazy-count) (vec $rt) (deref img-lazy-count)]"
     "[0 [1 2 3] 3]")

;; ...and a chain already walked PART-WAY. Its unforced frontier is a per-element
;; cell rather than the producer that built it, so these needed every cseq tail
;; to carry a descriptor too, not just the producer entry points (jolt-0u7m).
(rtu "map walked part-way"
     "(let [s (map inc (range 100))] (first s) s)"
     "(vec (take 4 $rt))"                                    "[1 2 3 4]")
(rtu "rest of a core map"    "(rest (map inc [1 2 3]))" "(vec $rt)" "[3 4]")
(rtu "filter walked part-way"
     "(let [s (filter odd? (range 100))] (first s) s)"
     "(vec (take 3 $rt))"                                    "[1 3 5]")
(rtu "infinite iterate walked"
     "(let [s (iterate inc 0)] (first s) (rest s))"
     "(vec (take 3 $rt))"                                    "[1 2 3]")
;; a sorted coll's seq is a lazy tree walk: past its first 32-node chunk, the
;; frontier is the walk's stack of tree nodes, which travels as data
(rtu "sorted walk past a chunk"
     "(let [s (seq (into (sorted-map) (map (fn [i] [i i]) (range 100))))] (nth s 40) (nthnext s 30))"
     "[(vec (take 3 $rt)) (count $rt) (class $rt)]"
     "[[[30 30] [31 31] [32 32]] 70 clojure.lang.PersistentTreeMap$Seq]")
(rtu "sorted rseq unrealized"
     "(rseq (into (sorted-set) (range 100)))"
     "[(vec (take 3 (drop 31 $rt))) (count $rt)]"                "[[68 67 66] 100]")
;; cycle and repeat are clojure.core OVERLAY fns -- their thunk is a fn literal in
;; clojure.core. Those used to be unregisterable, so anything built from one
;; refused; core's literals register now and they travel like any other.
(rtu "cycle"    "(cycle [1 2])"   "(vec (take 5 $rt))"  "[1 2 1 2 1]")
(rtu "repeat"   "(repeat :z)"     "(vec (take 3 $rt))"  "[:z :z :z]")
(rtu "repeatedly" "(repeatedly (fn [] 7))" "(vec (take 2 $rt))" "[7 7]")
(rtu "map-indexed" "(map-indexed (fn [i x] [i x]) [:a :b])"
     "(vec (map vec $rt))"                              "[[0 :a] [1 :b]]")
(rtu "distinct" "(distinct [1 1 2])" "(vec $rt)"        "[1 2]")
(rtu "partial"  "(partial + 10)"  "($rt 5)"             "15")
(rtu "comp"     "(comp inc inc)"  "($rt 1)"             "3")
(rtu "memoize"  "(memoize (fn [x] (* x 2)))" "[($rt 4) ($rt 4)]" "[8 8]")

;; ...and an infinite seq that genuinely CANNOT be written still terminates a
;; scan: describing a finding used to print the object, which forces it.
(ok "scanning an INFINITE unwritable seq terminates"
    ;; unwritable because the producer captured a closure with no source, and
    ;; infinite because (range) is -- so a describe that PRINTED it would hang
    (= 1 (jolt-count (jolt-compile-eval
                       "(jolt.host/image-scan (map (first raw-holder) (range)))"
                       "user"))))

(rtu "cons onto vec" "(cons 1 [2 3])"          "(vec $rt)"   "[1 2 3]")
(rtu "PersistentQueue"
     "(conj clojure.lang.PersistentQueue/EMPTY 1 2)"
     "[(vec $rt) (peek $rt)]"                                "[[1 2] 1]")
(rtu "subvec"      "(subvec [1 2 3 4] 1 3)"    "(vec $rt)"   "[2 3]")
(rtu "sorted-set-by" "(sorted-set-by > 1 3 2)"
     "[(vec $rt) (vec (conj $rt 4))]"                        "[[3 2 1] [4 3 2 1]]")

;; scalars and literals the printed-form rows above do not reach
(rtu "bigdec"      "1.5M"        "[(pr-str $rt) (decimal? $rt)]" "[\"1.5M\" true]")
(rtu "NaN and Inf" "[##NaN ##Inf ##-Inf]"
     "[(Double/isNaN (nth $rt 0)) (nth $rt 1) (nth $rt 2)]"  "[true ##Inf ##-Inf]")
(rtu "inst"        "#inst \"2020-01-01T00:00:00.000-00:00\""
     "[(inst? $rt) (inst-ms $rt)]"                           "[true 1577836800000]")
(rtu "uuid"        "#uuid \"00000000-0000-0000-0000-000000000001\""
     "[(uuid? $rt) (str $rt)]"
     "[true \"00000000-0000-0000-0000-000000000001\"]")
(rtu "tagged-literal" "(tagged-literal 'x 1)"
     "[(:tag $rt) (:form $rt)]"                              "[x 1]")
(rtu "qualified symbol" "'foo.bar/baz"
     "[(namespace $rt) (name $rt)]"                          "[\"foo.bar\" \"baz\"]")

;; a var travels by NAME and comes back as the live var, not a copy
(rtu "var"         "(do (def rt-data-var {:a 1}) #'rt-data-var)"
     "[(deref $rt) (= $rt #'rt-data-var)]"                   "[{:a 1} true]")

;; --- R4: sorted maps and sets travel -------------------------------------------
;; The wrapper's internal comparator machinery (a wrapped comparator closure + an
;; :ops table of closures in a string-keyed hashtable) never reaches the externals
;; path now: the transformer intercepts htable-sorted? and restores through the
;; public constructors with the ORIGINAL :cmp-fn.

(ev (string-append "(jolt.host/image-write! \"" tmp "\" (sorted-map :b 2 :a 1))"))
(is "natural sorted-map round-trips (order, lookups, count, sorted?, assoc)"
    (string-append "(let [m (jolt.host/image-read \"" tmp "\")]"
                   " (vector (keys m) (m :a) (m :b) (count m) (sorted? m) (keys (assoc m :c 3))))")
    "[(:a :b) 1 2 2 true (:a :b :c)]")

(ev (string-append "(jolt.host/image-write! \"" tmp "\" (sorted-set 5 3 8 1))"))
(is "natural sorted-set round-trips (order, lookup, count, sorted?, conj)"
    (string-append "(let [s (jolt.host/image-read \"" tmp "\")]"
                   " (vector (seq s) (s 3) (count s) (sorted? s) (seq (conj s 4))))")
    "[(1 3 5 8) 3 4 true (1 3 4 5 8)]")

(ev (string-append "(jolt.host/image-write! \"" tmp "\" (sorted-map-by > 1 :a 2 :b 3 :c))"))
;; fn-ref restores the VAR ROOT; a bare `>` reference compiles to the seq.ss
;; value-position singleton, which is a different (pre-existing) identity —
;; jolt-obtq tracks it — so the assertion derefs the var.
(is "named comparator (>) round-trips; cmp-fn IS clojure.core/>'s root"
    (string-append "(let [m (jolt.host/image-read \"" tmp "\")"
                   "       f (jolt.host/ref-get m :cmp-fn)]"
                   " (vector (keys m) (identical? f (deref (var clojure.core/>))) (sorted? m)))")
    "[(3 2 1) true true]")

(ev (string-append "(jolt.host/image-write! \"" tmp "\""
                   " (sorted-map-by (fn [a b] (compare (str a) (str b))) :b 2 :a 1))"))
(is "anon comparator round-trips; restored map sorts by it, new key lands in order"
    (string-append "(let [m (jolt.host/image-read \"" tmp "\")]"
                   " (vector (keys m) (keys (assoc m :c 3))))")
    "[(:a :b) (:a :b :c)]")

;; comparator's closure belongs to clojure.core, where its text is compiled again.
(ev (string-append "(jolt.host/image-write! \"" tmp "\" (comparator >))"))
(is "reading a closure of another namespace leaves *ns* alone"
    (string-append "(let [f (jolt.host/image-read \"" tmp "\")]"
                   " [(= 'user (ns-name *ns*)) (f 1 2) (f 2 1)])")
    "[true 1 -1]")

(ev (string-append "(jolt.host/image-write! \"" tmp "\" (atom [(sorted-map :b 2 :a 1)]))"))
(is "sorted-map nested in a vector inside an atom round-trips"
    (string-append "(let [m (first @(jolt.host/image-read \"" tmp "\"))]"
                   " (vector (keys m) (sorted? m)))")
    "[(:a :b) true]")

(ev (string-append "(jolt.host/image-write! \"" tmp "\" (with-meta (sorted-map :b 2 :a 1) {:m 1}))"))
(is "meta on a sorted map round-trips"
    (string-append "(:m (meta (jolt.host/image-read \"" tmp "\")))")
    "1")

;; a fn given metadata is a wrapper over the original (natives-meta.ss
;; fn-meta-wrap): it writes as the original and comes back wrapped again, with
;; its own metadata, and the original's stays its own
(ev "(defn img-fm-dbl [x] (* 2 x))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\""
                   " [(with-meta img-fm-dbl {:a 1}) (vary-meta (fn [x] (+ x 100)) assoc :b 2)"
                   "  (vary-meta img-fm-dbl assoc :original img-fm-dbl)])"))
(is "a fn with metadata round-trips as a new fn over its original"
    (string-append "(let [[n a o] (jolt.host/image-read \"" tmp "\")]"
                   " [(n 4) (meta n) (a 1) (meta a) (identical? img-fm-dbl (:original (meta o)))"
                   " (meta img-fm-dbl) (identical? n img-fm-dbl)])")
    "[8 {:a 1} 101 {:b 2} true nil false]")

;; an empty collection whose meta changes in the walk (it holds a fn) is
;; rebuilt; the rebuild must be a fresh instance, never the shared [] / {} / #{},
;; or writing the meta onto it gives every empty collection in the process that
;; meta, on the dump side and again on the read side
(ev (string-append "(jolt.host/image-write! \"" tmp "\""
                   " [(with-meta [] {:f (fn [x] (inc x))}) (with-meta {} {:f (fn [x] x)})"
                   "  (with-meta #{} {:f (fn [x] x)})])"))
(is "dumping an empty collection with fn meta leaves the shared empties bare"
    "[(meta []) (meta (vector)) (meta (pop [1])) (meta {}) (meta (hash-map)) (meta #{}) (meta (hash-set))]"
    "[nil nil nil nil nil nil nil]")
(is "reading it back leaves the shared empties bare and the read values carry their meta"
    (string-append "(let [[v m s] (jolt.host/image-read \"" tmp "\")]"
                   " [((:f (meta v)) 1) (fn? (:f (meta m))) (fn? (:f (meta s)))"
                   " (meta []) (meta (vector)) (meta {}) (meta #{}) (identical? v [])])")
    "[2 true true nil nil nil nil false]")

(is "scan of a natural sorted map is empty"
    "(count (jolt.host/image-scan (sorted-map :b 2 :a 1)))"
    "0")

;; A collection HASHED before the dump must not carry that cache into the
;; image: procedure hasheq is identity-based and per-process (hasheq.ss), so a
;; restored fn hashes differently than the one the cache was computed over. A
;; stale cached hash made the restored vector compare UNEQUAL to an equal
;; vector rebuilt around the restored fn (the = fast-reject trusts cached
;; hashes), and their hashes disagreed. The dump walk zeroes hasheq caches, so
;; the restored side recomputes from what it actually holds.
(begin
  (cleanup!)
  (is "hashed fn-carrying vector: restored = rebuilt, hashes agree"
      (string-append
        "(let [f (fn [x] (+ x 1)) v [f :a]]"
        " (hash v)"
        " (jolt.host/image-write! \"" tmp "\" v)"
        " (let [v2 (jolt.host/image-read \"" tmp "\")"
        "       fresh [(nth v2 0) :a]]"
        "   (vector (= v2 fresh) (= (hash v2) (hash fresh)))))")
      "[true true]")
  (cleanup!)
  (is "hashed fn-carrying set: restored membership via rebuilt element"
      (string-append
        "(let [f (fn [x] x) s (hash-set [f :k])]"
        " (hash s)"
        " (jolt.host/image-write! \"" tmp "\" s)"
        " (let [s2 (jolt.host/image-read \"" tmp "\")"
        "       f2 (first (first s2))]"
        "   (vector (= (hash s2) (hash (hash-set [f2 :k]))) (= s2 (hash-set [f2 :k])))))")
      "[true true]"))

;; The zeroing mechanism itself, pinned at the Scheme level: the write walk
;; must drop a pre-armed hasheq cache from every collection it visits. The
;; in-process fixtures above cannot show the cross-process staleness (a
;; var-referenced fn restores to the SAME live object here), so pin the guard
;; directly: after image-write!, the graph's collections carry no cache.
(begin
  (cleanup!)
  (ok "write walk zeroes armed hasheq caches (vec/map/set)"
      (let* ((v (jolt-vector 1 2 3))
             (m (jolt-hash-map (keyword #f "a") v))
             (s (jolt-hash-set v)))
        (jolt-hasheq v) (jolt-hasheq m) (jolt-hasheq s)
        (and (not (fx=? 0 (pvec-hasheq v)))     ; armed before
             (begin
               ((var-deref "jolt.host" "image-write!") tmp (jolt-vector v m s))
               (and (fx=? 0 (pvec-hasheq v))
                    (fx=? 0 (pmap-hasheq m))
                    (fx=? 0 (pset-hasheq s)))))))
  (cleanup!))

;; fn-KEYED hash containers: their trie placement is computed from procedure
;; identity hasheqs, which are PER-PROCESS (hasheq.ss proc-hasheq-tbl) — a map
;; keyed by a var-referenced fn traveled raw, so a restoring process looked
;; keys up with ids the stored placement was never built from and silently got
;; nil. The in-process stand-in for "a different process": hand the fns fresh
;; ids between write and read, exactly what a new process's id counter does.
;; The fix substitutes an image-rekey record on the write side (the sorted-map
;; pattern) so restore REBUILDS the container with the restoring process's ids.
(begin
  (cleanup!)
  (ev (string-append "(jolt.host/image-write! \"" tmp "\""
                     " [(hash-map inc 1 dec 2 [inc :v] 3)"
                     "  (conj (hash-set) inc [dec :k])])"))
  (let ((bump (lambda (nm)
                (let ((p (var-deref "clojure.core" nm)))
                  (hashtable-set! proc-hasheq-tbl p
                                  (i32 (+ 424243 (procedure-hasheq p))))))))
    (bump "inc") (bump "dec"))
  (is "fn-keyed map+set look up after a fn-id change (cross-process stand-in)"
      (string-append "(let [r (jolt.host/image-read \"" tmp "\")"
                     "      m (nth r 0) s (nth r 1)]"
                     " [(get m inc) (get m dec) (get m [inc :v]) (count m)"
                     "  (contains? s inc) (contains? s [dec :k])])")
      "[1 2 3 3 true true]")
  (cleanup!))

;; deftype keys hash by identity too (records-coll.ss), and a deftype instance
;; is REBUILT by the record walk on restore — a fresh object with a fresh id —
;; so without the rekey flag covering deftypes the restored map could not find
;; its own keys. Identity semantics mean only the restored key object can hit;
;; that is the JVM's behavior for a deserialized identity-keyed map as well.
(begin
  (cleanup!)
  (ev (string-append "(do (deftype ImgDtK [a])"
                     " (jolt.host/image-write! \"" tmp "\""
                     "   (hash-map (->ImgDtK 1) :dt [(->ImgDtK 2) :nest] :vec)))"))
  (is "deftype-keyed map is self-consistent after restore"
      (string-append "(let [m (jolt.host/image-read \"" tmp "\")]"
                     " [(count m)"
                     "  (= #{:dt :vec} (set (map (fn [k] (get m k)) (keys m))))])")
      "[2 true]")
  (cleanup!))
;; Same for an atom or a reify key: records with identity equality hash by a
;; per-process id (hasheq.ss jolt-identity-hashed?), not by equal-hash.
(begin
  (cleanup!)
  (ev (string-append "(jolt.host/image-write! \"" tmp "\""
                     " (into {} (map (fn [i] [(atom i) i]) (range 40))))"))
  (is "atom-keyed map is self-consistent after restore"
      (string-append "(let [m (jolt.host/image-read \"" tmp "\")]"
                     " [(count m) (every? (fn [k] (= @k (get m k))) (keys m))])")
      "[40 true]")
  (cleanup!))
;; (partial compare) would be compare ITSELF (partial's 1-arg arity), a named
;; fn — (first raw-holder) is a real core-tier closure with no registration
(is "scan of a sorted-map-by with an unregistered closure reports one finding at the comparator"
    (string-append "(let [f (jolt.host/image-scan (sorted-map-by (first raw-cmp-holder) :b 2 :a 1))]"
                   " (vector (count f) (boolean (re-find #\"cmp-fn\" (str (:path (first f)))))))")
    "[1 true]")

;; deep + wide, to catch anything that only shows up past the small-map cutoff
(is "large map round-trips"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" (zipmap (range 200) (range 200)))"
                   " (= (zipmap (range 200) (range 200)) (jolt.host/image-read \"" tmp "\")))")
    "true")
(is "large vector round-trips"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" (vec (range 5000)))"
                   " (= (vec (range 5000)) (jolt.host/image-read \"" tmp "\")))")
    "true")

;; RRB: a catvec result with a relaxed root dump/restore — the rrbnode record
;; is an image-format surface (chez-rrbnode-v1, raw-travel). The split is 63+65
;; deliberately: 64+64 rebalances to a fully classic trie (probed), so only a
;; misaligned seam actually produces the relaxed root this case exists to cover.
;; Uses jolt.host/catvec directly: the gate harness stops before loader.ss, so
;; a (require 'clojure.core.rrb-vector) is alias-only and cannot load the ns.
(is "relaxed-root RRB vector round-trips (element equality after restore)"
    (string-append "(let [c (jolt.host/catvec (vec (range 63)) (vec (range 63 128)))]"
                   " (jolt.host/image-write! \"" tmp "\" c)"
                   " (= c (jolt.host/image-read \"" tmp "\")))")
    "true")

;; metadata rides along
(is "metadata preserved"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" (with-meta [1] {:m 1}))"
                   " (:m (meta (jolt.host/image-read \"" tmp "\"))))")
    "1")

;; structural sharing: one object referenced twice stays one object
(is "sharing preserved"
    (string-append "(do (def shared {:a 1}) (jolt.host/image-write! \"" tmp "\" [shared shared])"
                   " (let [r (jolt.host/image-read \"" tmp "\")]"
                   " (identical? (first r) (second r))))")
    "true")

;; --- functions travel as var names --------------------------------------------
(is "named core fn round-trips and stays callable"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" {:f inc})"
                   " ((:f (jolt.host/image-read \"" tmp "\")) 41))")
    "42")
(is "user-defined fn round-trips"
    (string-append "(do (defn dbl [x] (* 2 x)) (jolt.host/image-write! \"" tmp "\" [dbl])"
                   " ((first (jolt.host/image-read \"" tmp "\")) 21))")
    "42")

;; a closure with no source registration to write -> refused, with the path to
;; it (a core-tier closure like partial's is never jfn$-registered)
(is "unregistered closure is refused"
    (string-append "(try (jolt.host/image-write! \"" tmp "\" {:handlers {:go (first raw-holder)}}) :no-throw"
                   " (catch Exception e (if (re-find #\"cannot write\" (ex-message e)) :refused :wrong-error)))")
    ":refused")
(is "refusal names the path"
    (string-append "(try (jolt.host/image-write! \"" tmp "\" {:handlers {:go (first raw-holder)}}) \"\""
                   " (catch Exception e (if (re-find #\":handlers\" (ex-message e)) :has-path :no-path)))")
    ":has-path")

;; --- scan reports without writing ----------------------------------------------
(is "scan is empty for pure data"
    "(count (jolt.host/image-scan {:a [1 2] :b #{3}}))" "0")
;; R2: a registered anon literal substitutes, so scan no longer flags it. The
;; fixture is a separate def: an inline literal's registration sibling runs after
;; the enclosing form's value is computed, so scan would see it unregistered.
(ev "(def scn {:f (fn [x] x)})")
(is "scan is empty for a registered anon fn"
    "(count (jolt.host/image-scan user/scn))" "0")
(is "scan reports an unregistered closure"
    "(count (jolt.host/image-scan {:p (first raw-holder)}))" "1")
(is "scan reports a path"
    "(-> (jolt.host/image-scan {:outer {:p (first raw-holder)}}) first :path string? )" "true")
(is "scan is empty for a named fn"
    "(count (jolt.host/image-scan {:f inc}))" "0")
;; an open zlib stream is a process-local address, reported like a port; a
;; closed one holds none and travels as closed
(is "scan reports an open Inflater's zlib stream"
    "(count (jolt.host/image-scan {:i (java.util.zip.Inflater.)}))" "1")
(is "scan reports an open Deflater's zlib stream at its path"
    "(-> (jolt.host/image-scan {:d (java.util.zip.Deflater.)}) first :path string?)" "true")
(is "scan is empty for an ended Inflater"
    "(count (jolt.host/image-scan {:i (doto (java.util.zip.Inflater.) .end)}))" "0")

;; --- R2: anonymous closures substitute as image-fnsrc records -------------------
;; Write-side only: dump! succeeds where it refused, and the records land in the
;; fasl body. R3 reconstructs them; here they come back inert, so the tests read
;; the file low-level (the way jolt-image-read does) and assert the fields.

(define (closure-name c)
  (guard (e (#t #f))
    (let* ((io (inspect/object c))
           (code (guard (e (#t #f)) (io 'code))))
      (and code (guard (e (#t #f)) (code 'name))))))

(define (image-body path)
  (let ((port (open-file-input-port path)))
    (let* ((h (fasl-read port))
           (descs (fasl-read port))
           (exts (list->vector (map image-decode-external descs)))
           (b (fasl-read port 'load exts)))
      (close-port port)
      b)))

(define (image-graph path) (vector-ref (image-body path) 0))

(define (find-fnsrcs root)
  (let ((acc '()))
    (image-walk root (lambda (x p) (when (image-fnsrc? x) (set! acc (cons x acc)))))
    (reverse acc)))

(define (jvec->strings v)
  (let loop ((s (jolt-seq v)) (acc '()))
    (if (jolt-nil? s)
        (reverse acc)
        (loop (seq-more s) (cons (seq-first s) acc)))))

;; the free-VALUE aligned to a registered free-name (matched by munged name), or
;; #f when the name isn't there
(define (fvs-by-name r nm)
  (let ((frees (jvec->strings (image-fnsrc-free-names r)))
        (fvs (image-fnsrc-free-values r)))
    (let ((i (let loop ((l frees) (j 0))
               (cond ((null? l) #f)
                     ((string=? (car l) nm) j)
                     (else (loop (cdr l) (+ j 1)))))))
      (and i (vector-ref fvs i)))))

;; a def whose init is an anon literal binds that literal directly (named by the
;; define), so the R2 cases bind the literal to a local first and store it inside
;; data, leaving it anonymous for the dump
(ev "(def img {:f (fn [x] (* x 2))})")
(is "anon fn in state dumps"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" user/img) :ok)")
    ":ok")
(let* ((g (image-graph tmp))
       (recs (find-fnsrcs g))
       (orig (jolt-get (var-deref "user" "img") (keyword #f "f") jolt-nil)))
  (ok "dump writes exactly one fnsrc record" (= 1 (length recs)))
  (ok "fnsrc name matches the live closure's inspector name"
      (string=? (image-fnsrc-name (car recs)) (closure-name orig)))
  (ok "fnsrc ns" (string=? (image-fnsrc-ns (car recs)) "user"))
  (ok "fnsrc free-names is an empty jolt vector"
      (and (pvec? (image-fnsrc-free-names (car recs)))
           (fx=? 0 (pvec-count (image-fnsrc-free-names (car recs))))))
  (ok "fnsrc form is the registered fn* form"
      (let* ((r (car recs))
             (reg (image-fn-form-lookup (image-fnsrc-name r))))
        (and reg (equal? (jolt-final-str (jolt-pr-readable (image-fnsrc-form r)))
                         (jolt-final-str (jolt-pr-readable (vector-ref reg 0))))))))

;; a closure shared through two slots writes ONE record; the read-back graph
;; shares it (memoized by identity)
(ev "(def shared (let [f (fn [x] (* x 2))] {:a f :b f}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/shared)"))
(let* ((g (image-graph tmp))
       (recs (find-fnsrcs g))
       (va (jolt-get g (keyword #f "a") jolt-nil))
       (vb (jolt-get g (keyword #f "b") jolt-nil)))
  (ok "shared closure writes one record" (= 1 (length recs)))
  (ok "shared closure is one shared record" (and (eq? va vb) (image-fnsrc? va))))

;; a capture cycle (closure -> atom -> closure) survives: the recovered free
;; value re-enters the transformer and finds the copy, not the live atom. The
;; closure rides inside a map (a def whose direct value is a closure would land
;; in proc-name-tbl and travel fn-ref instead).
(ev "(def cyc (let [a (atom nil)] (reset! a (fn [x] (deref a))) {:self a}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/cyc)"))
(let* ((g (image-graph tmp))
       (self (jolt-get g (keyword #f "self") jolt-nil))
       (rec (jolt-atom-val self)))
  (ok "cycle root is a map" (and (pmap? g) (jolt-atom? self)))
  (ok "cycle atom holds one fnsrc record" (image-fnsrc? rec))
  (ok "fnsrc free-value cycles back into the graph"
      (let ((fvs (image-fnsrc-free-values rec)))
        (and (vector? fvs)
             (fx=? 1 (vector-length fvs))
             (eq? (vector-ref fvs 0) self)))))

;; a keyword and a named fn captured as free values travel as themselves: the
;; keyword re-interns, the named fn goes fn-ref (not source). The closure rides
;; inside a map so the def's direct value isn't the closure (that would put it in
;; proc-name-tbl and it would travel fn-ref), and the captured values are runtime
;; (a deref) so the analyzer cannot fold them into the literal.
(ev "(def mix {:m (let [k (deref (atom :tag)) nf inc] (fn [x] [k nf x]))})")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/mix)"))
(let* ((g (image-graph tmp))
       (recs (find-fnsrcs g))
       (r (and (= 1 (length recs)) (car recs))))
  (ok "mix writes one fnsrc record" (= 1 (length recs)))
  (ok "mix free-values carry the keyword"
      (and r (eq? (fvs-by-name r "k") (keyword #f "tag"))))
  (ok "mix free-values carry the named fn via fn-ref"
      (and r (eq? (fvs-by-name r "nf") (var-deref "clojure.core" "inc")))))

;; a def whose DIRECT value is a closure lands in proc-name-tbl (var-set! names
;; it) and travels fn-ref with NO record — whether its literal folded to the
;; direct init (a let over constants) or not. Pins that fn-ref precedence.
(ev "(def fold (let [k :tag nf inc] (fn [x] [k nf x])))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/fold)"))
(let* ((g (image-graph tmp)))
  (ok "folded closure writes no fnsrc record" (null? (find-fnsrcs g)))
  (ok "folded closure travels fn-ref as the live fn"
      (eq? g (var-deref "user" "fold"))))

;; munge-name agreement: the write side munges registered free names with the
;; same mapping the emitter used, so a capture whose local needs munging is
;; still matched by name. Pin both sides, then end-to-end.
(define (jolt-backend-munge s)
  (jolt-invoke1 (var-deref "jolt.backend-scheme" "munge-name") s))
(define (jolt-host-munge s)
  (jolt-invoke1 (var-deref "jolt.host" "munge-name") s))
(ok "munge seam agrees with the backend emitter"
    (equal? (map jolt-host-munge '("x" "base" "hash#" "f'" "a$b" "if" "lambda" "jolt-x" "jv$x" "inc"))
            (map jolt-backend-munge '("x" "base" "hash#" "f'" "a$b" "if" "lambda" "jolt-x" "jv$x" "inc"))))
(ev "(def adv {:f (let [if (atom 3) hash# (atom 5)] (fn [x] (+ x (deref if) (deref hash#))))})")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/adv)"))
(let* ((g (image-graph tmp))
       (recs (find-fnsrcs g))
       (r (and (= 1 (length recs)) (car recs))))
  (ok "adversarial capture writes one fnsrc" (= 1 (length recs)))
  (ok "adversarial free-names keep original names"
      (and r
           (let ((l (jvec->strings (image-fnsrc-free-names r))))
             (and (member "if" l) (member "hash#" l)))))
  (ok "adversarial free-values matched by munged name"
      (and r
           (eqv? (jolt-atom-val (fvs-by-name r "if")) 3)
           (eqv? (jolt-atom-val (fvs-by-name r "hash#")) 5))))

;; the atom arm covers watches + validator (scan/dump parity): a registered anon
;; watch substitutes, an unregistered one is reported and refused
(ev "(def wa (atom 0))")
(ev "(add-watch user/wa :w (fn [k r o n] nil))")
(is "scan is empty for an atom with a registered anon watch"
    "(count (jolt.host/image-scan user/wa))" "0")
(is "dump succeeds with a registered anon watch"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" user/wa) :ok)")
    ":ok")
;; the watch list stores (key . fn) pairs; the walk substitutes each fn
(let* ((g (image-graph tmp))
       (ws (jolt-atom-watches g)))
  (ok "watch slot holds one fnsrc record"
      (and (pair? ws)
           (pair? (car ws))
           (image-fnsrc? (cdr (car ws)))
           (null? (cdr ws))))
  (ok "watch key preserved" (eq? (car (car ws)) (keyword #f "w"))))
(ev "(def wb (atom 0))")
(ev "(add-watch user/wb :w (first raw-holder))")
(is "scan reports an unregistered watch"
    "(count (jolt.host/image-scan user/wb))" "1")
(is "dump refuses an unregistered watch"
    (string-append "(try (jolt.host/image-write! \"" tmp "\" user/wb) :no-throw"
                   " (catch Exception e (if (re-find #\"cannot write\" (ex-message e)) :refused :wrong-error)))")
    ":refused")

;; metadata rides to the substituted object: the write side installs the meta
;; in the substituted map's own slot, so the sidecar carries nothing for it
(ev "(def mm (with-meta {:f (fn [x] x)} {:m 1}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/mm)"))
(let* ((b (image-body tmp))
       (g (vector-ref b 0))
       (meta-alist (vector-ref b 1)))
  (ok "the substituted map is a fresh object" (not (eq? g (var-deref "user" "mm"))))
  (ok "meta rides in the substituted map's slot"
      (= 1 (jolt-get (pmap-meta g) (keyword #f "m") jolt-nil)))
  (ok "the sidecar carries no collection meta" (not (assq g meta-alist))))

;; handlers claim at any depth (not just var roots), procedures and resources
(ev "(jolt.host/image-register-handler! (fn [x] (and (map? x) (= (:res-id x) 7))) (fn [x] {:claimed (:res-id x)}) (fn [d] d))")
(ev "(def deep {:outer {:r {:res-id 7 :keep 1}}})")
(is "handler claims a resource at depth"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" user/deep) :ok)")
    ":ok")
(let* ((g (image-graph tmp))
       (handled '()))
  (image-walk g (lambda (x p) (when (image-handled? x) (set! handled (cons x handled)))))
  (ok "one image-handled record at depth" (= 1 (length handled)))
  (ok "handler payload rides in the body"
      (= 7 (jolt-get (image-handled-payload (car handled)) (keyword #f "claimed") jolt-nil))))


;; --- no synchronisation primitive may travel (jolt-ojoh) -----------------------
;; A record carrying a mutex or condition variable has to be rebuilt through the
;; LIVE constructor on the way out, the way walk-atom and walk-ref already are.
;; Copying one as data produces an object whose primitives are not live kernel
;; objects: an uncontended acquire on the copy happens to succeed, so the damage
;; does not show until something actually waits, and then it is
;;
;;   Exception in mutex-acquire: failed: Invalid argument
;;
;; which names nothing and takes the process with it. That is why this is
;; asserted STRUCTURALLY, on the written file, and not by using the restored
;; object: a probe that acquires the copy passes, and a probe that contends for
;; it is a race. The contract is simply that no such primitive is in the image.
(define (sync-prims-in path)
  (let ((acc '()))
    (image-walk (image-graph path)
                (lambda (x p) (when (mutex? x) (set! acc (cons (image-path->string p) acc)))))
    acc))

;; These run AFTER a thread has been forked, because that is what populates the
;; per-node locks on a lazy cell and a lazily-tailed seq -- single-threaded, the
;; lock field stays #f and the bug is invisible.
(ev "(deref (future 1))")
(ok "the runtime is on its multi-threaded path" jolt-mt?)

(define (no-sync name expr)
  (cleanup!)
  (ev (string-append "(jolt.host/image-write! \"" tmp "\" " expr ")"))
  (let ((found (sync-prims-in tmp)))
    (set! total (+ total 1))
    (unless (null? found)
      (set! fails (+ fails 1))
      (printf "FAIL: ~a wrote ~a mutex(es), at: ~a\n" name (length found) found))))

(no-sync "an undelivered promise"  "(promise)")
(no-sync "a delivered promise"     "(let [p (promise)] (deliver p 5) p)")
(no-sync "a completed future"      "(let [f (future 5)] @f f)")
(no-sync "an agent"                "(agent 1)")
(no-sync "a lazy seq forced multi-threaded" "(doall (map inc [1 2 3]))")
(no-sync "a lazily-tailed seq"     "(doall (take 2 (iterate inc 0)))")
(no-sync "a promise inside app state" "{:pending (promise) :xs [1 2]}")

;; An image written BEFORE this fix (format 5 and older) has a raw mutex in it,
;; and there is nothing to be done about the file -- but the restore walk can
;; hand back a live primitive instead of the dead copy. Driven through the walk
;; directly, since the checked-in old-format fixtures predate agents/promises.
;; --- execution does not travel (jolt-ojoh) --------------------------------------
;; The two records whose own state says a thread is mid-flight. Both used to
;; restore SILENTLY WEDGED, which is worse than the dead-primitive bug above: a
;; restored running future never completes, so deref hangs forever, and a
;; restored agent that believes it has a busy worker queues every later send
;; behind nothing.

;; sleeps far longer than the gate takes, so it is still running when written --
;; no window to get wrong, since the row only needs "not done yet"
(ok "a running future is refused, and the message says why"
    (str-has? (refusal-of "(future (Thread/sleep 300000))") "carries state, not execution"))
(is "a running future scans as unwritable"
    "(count (jolt.host/image-scan (future (Thread/sleep 300000))))" "1")
(is "a completed future still travels"
    "(count (jolt.host/image-scan (let [f (future 5)] @f f)))" "0")

;; the wedged agent state is built directly rather than by racing a real send:
;; the row is about the invariant, not about how fast this machine runs an action
(let ((a (jolt-compile-eval "(agent 7)" "user")))
  (jolt-agent-running?-set! a #t)
  (jolt-agent-queue-set! a (vector '() (list 'pending-action)))
  (def-var! "user" "$ag" a)
  (cleanup!)
  (ev (string-append "(jolt.host/image-write! \"" tmp "\" $ag)"))
  (let ((r (jolt-compile-eval (string-append "(jolt.host/image-read \"" tmp "\")") "user")))
    (def-var! "user" "$agr" r)
    (ok "a restored agent has no phantom worker" (not (jolt-agent-running? r)))
    (ok "a restored agent has an empty queue"
        (let ((q (jolt-agent-queue r)))
          (and (null? (vector-ref q 0)) (null? (vector-ref q 1)))))
    (is "a restored agent keeps its state and still takes work"
        "(do (send $agr inc) (await-for 5000 $agr) (deref $agr))" "8")))

;; --- code a var roots travels as the var's NAME (jolt-2cny) --------------------
;; A named fn already did. A multimethod and a reify are code too, but they are
;; RECORDS, so `procedure?` missed them, nothing recorded their var name, and the
;; walk descended into a multifn's dispatch tables and refused at a raw hashtable
;; the user could do nothing about. They restore as the LIVE object, not a copy.
(ev "(defmulti sim-mm (fn [x] x)) (defmethod sim-mm :a [_] :got-a) (defmethod sim-mm :default [_] :dflt)")
(ev "(defprotocol SimP (sim-px [x])) (def sim-rfy (reify SimP (sim-px [_] :from-reify)))")
(rtu "multimethod"  "sim-mm"
     "[($rt :a) ($rt :zz) (identical? $rt sim-mm)]"          "[:got-a :dflt true]")
(rtu "reify"        "sim-rfy"
     "[(sim-px $rt) (identical? $rt sim-rfy)]"               "[:from-reify true]")
(rtu "a multimethod inside app state" "{:handler sim-mm}"
     "((:handler $rt) :a)"                                   ":got-a")
(is "a multimethod scans clean" "(count (jolt.host/image-scan sim-mm))" "0")

;; --- a namespace is interned, a transient is not written at all (jolt-ji1h) ----
;; find-ns is identity-stable and a var round-trips to the identical var, so a
;; namespace coming back as a SECOND `user` that merely = the live one was out of
;; line with both. It travels by name now, like a keyword.
(rtu "namespace" "(find-ns 'user)"
     "[(identical? $rt (find-ns 'user)) (str (ns-name $rt))]"  "[true \"user\"]")
;; A transient belongs to the thread that made it. A transient VECTOR used to be
;; written silently while a transient MAP refused on its backing hashtable --
;; both refuse now, saying what to do.
(ok "a transient refuses, saying what to do"
    (str-has? (refusal-of "(transient [1 2])") "persistent!"))
(is "a transient map refuses too"
    "(count (jolt.host/image-scan (transient {:a 1})))" "1")
(is "persistent! is the way through"
    "(count (jolt.host/image-scan (persistent! (transient [1 2]))))" "0")

(ok "restore mints a live primitive over a raw one from an old image"
    (let* ((dead (vector (make-mutex) (make-condition)))
           (healed (let-values (((g _) (image-graph-process dead 'restore #f))) g)))
      (and (mutex? (vector-ref healed 0))
           (jolt-cv? (vector-ref healed 1))
           (not (eq? (vector-ref healed 0) (vector-ref dead 0)))
           (not (eq? (vector-ref healed 1) (vector-ref dead 1))))))

;; ...and the restored objects still have to WORK. These pass today by luck --
;; an uncontended acquire on a dead mutex succeeds -- so they are here to hold
;; the behaviour steady across the fix, not to prove the bug.
(rtu "promise unkept" "(promise)"
     "[(realized? $rt) (do (deliver $rt 42) (deref $rt))]"   "[false 42]")
(rtu "promise kept"   "(let [p (promise)] (deliver p 5) p)"  "(deref $rt)" "5")
(rtu "future"         "(let [f (future 5)] @f f)"            "(deref $rt)" "5")
(rtu "future failed"  "(let [f (future (throw (ex-info \"no\" {:a 1})))] (try @f (catch Throwable _)) f)"
     "(try @$rt (catch java.util.concurrent.ExecutionException e (ex-data (ex-cause e))))" "{:a 1}")
(rtu "agent"          "(agent 1)"
     "(do (send $rt inc) (await-for 5000 $rt) (deref $rt))"  "2")
(rtu "lazy realized"  "(doall (map inc [1 2 3]))"
     "[(vec $rt) (str (type $rt))]"   "[[2 3 4] \"class clojure.lang.LazySeq\"]")

;; A throwable's cause the way initCause and a constructor set it: a cause
;; initCause set, a nil cause given to a constructor and an initCause'd nil all
;; travel, so the restored throwable answers ex-cause the same and refuses a
;; second initCause the same; an unset cause stays settable.
(rtu "initCause'd cause" "(let [e (Exception. \"o\")] (.initCause e (Exception. \"c\")) e)"
     "[(ex-message (ex-cause $rt)) (try (.initCause $rt (Exception. \"d\")) :set (catch IllegalStateException _ :refused))]"
     "[\"c\" :refused]")
(rtu "nil cause given" "(Exception. \"o\" nil)"
     "[(ex-cause $rt) (try (.initCause $rt (Exception. \"d\")) :set (catch IllegalStateException _ :refused))]"
     "[nil :refused]")
(rtu "initCause'd nil" "(let [e (RuntimeException. \"o\")] (.initCause e nil) e)"
     "[(ex-cause $rt) (try (.initCause $rt (Exception. \"d\")) :set (catch IllegalStateException _ :refused))]"
     "[nil :refused]")
(rtu "unset cause" "(Exception. \"o\")"
     "[(ex-cause $rt) (ex-message (ex-cause (.initCause $rt (Exception. \"d\"))))]"
     "[nil \"d\"]")

;; --- header / compatibility ------------------------------------------------------
(is "reading a non-image fails with a clear message"
    (string-append "(do (spit \"" tmp ".txt\" \"not an image\")"
                   " (try (jolt.host/image-read \"" tmp ".txt\") :no-throw"
                   " (catch Exception e :threw)))")
    ":threw")
(is "reading a missing file names the file"
    "(try (jolt.host/image-read \"/tmp/definitely-not-here.jimg\") :no-throw (catch Exception e (if (re-find #\"no such file\" (ex-message e)) :named :unnamed)))"
    ":named")
(is "runtime version is reported"
    "(string? (jolt.host/image-runtime-version))" "true")

;; --- interned-identity regression -----------------------------------------------
;; A fasl copy of a keyword is a key nothing can find: the map prints and counts
;; correctly while every lookup returns nil and = is false. That shape of bug is
;; invisible to a pr-str assertion, so it gets its own block.
(define (rt-expr expr) (string-append "(do (jolt.host/image-write! \"" tmp "\" " expr ")"
                                      " (jolt.host/image-read \"" tmp "\"))"))

(is "keyword lookup works after restore"     (string-append "(:m " (rt-expr "{:m 1 :n 2}") ")") "1")
(is "get works after restore"                (string-append "(get " (rt-expr "{:m 1}") " :m)") "1")
(is "= holds after restore"                  (string-append "(= {:m 1 :n 2} " (rt-expr "{:m 1 :n 2}") ")") "true")
(is "keywords are re-interned (identical?)"  (string-append "(identical? :m (first (keys " (rt-expr "{:m 1}") ")))") "true")
(is "namespaced keywords re-intern"          (string-append "(identical? :a/b (first (keys " (rt-expr "{:a/b 1}") ")))") "true")
(is "nested keyword lookup"                  (string-append "(get-in " (rt-expr "{:a {:b {:c 7}}}") " [:a :b :c])") "7")
(is "keyword set membership"                 (string-append "(contains? " (rt-expr "#{:x :y}") " :x)") "true")
;; A lookup answers with the element the collection HOLDS, and its metadata rides
;; along, so the image has to carry the stored element and not just something equal
;; to it. The set's lookup value is separately addressable from its key — conj! of
;; an equal element splits the two — so the pset arms rebuild pair-wise; a walk that
;; folded elements alone would restore a set whose get and seq had been merged.
(is "a set's element keeps its metadata across a round trip"
    (string-append "(meta (get " (rt-expr "#{^{:a 1} [1 2]}") " [1 2]))") "{:a 1}")
(is "a map's stored key keeps its metadata across a round trip"
    (string-append "(meta (key (find " (rt-expr "(assoc {} ^{:a 1} [1 2] :v)") " [1 2])))") "{:a 1}")
(is "a set's conj! split survives a round trip"
    (string-append "(let [s " (rt-expr "(persistent! (-> (transient #{}) (conj! ^{:a 1} [1 2]) (conj! ^{:a 2} [1 2])))")
                   "] [(meta (first (seq s))) (meta (get s [1 2]))])") "[{:a 1} {:a 2}]")
(is "record field access after restore"
    (string-append "(do (defrecord Q [a b]) (:a " (rt-expr "(->Q 5 6)") "))") "5")
(is "record = after restore"
    (string-append "(do (defrecord R [a]) (= (->R 1) " (rt-expr "(->R 1)") "))") "true")
;; A record's INHERITED fields are part of its value. A jrec keeps its descriptor
;; and its extension map on the PARENT type, so a walk that reads only a record's
;; own fields both under-reports what a dump refuses and rebuilds the record with
;; the wrong arity — an atom in a record field failed the dump outright
;; ("incorrect number of arguments to #<procedure constructor>").
(is "a record field that needs substitution round-trips"
    (string-append
      "(do (defrecord Holder [a b])"
      "  (let [h (->Holder (atom 1) :x)"
      "        _ (jolt.host/image-write! \"" tmp "\" {:h h})"
      "        g (jolt.host/image-read \"" tmp "\")]"
      "    [(deref (:a (:h g))) (:b (:h g)) (record? (:h g))]))")
    "[1 :x true]")
;; the extension map rides on the parent too: an assoc'd key holding an atom is
;; reached only by walking the inherited fields
(is "an assoc'd record key holding an atom round-trips"
    (string-append
      "(do (defrecord Holder2 [a])"
      "  (let [h (assoc (->Holder2 1) :extra (atom 7))"
      "        _ (jolt.host/image-write! \"" tmp "\" {:h h})"
      "        g (jolt.host/image-read \"" tmp "\")]"
      "    [(:a (:h g)) (deref (:extra (:h g)))]))")
    "[1 7]")
;; the descriptor itself must NOT be walked, and so not copied: it is the type,
;; not the value, and every instance shares one — as they do live. Rebuilding
;; these two records (each holds an atom) must leave that sharing intact.
(ok "restored instances of one type share one descriptor"
    (let ((g (begin
               (ev (string-append
                     "(do (defrecord Holder3 [a])"
                     "  (jolt.host/image-write! \"" tmp "\""
                     "    [(->Holder3 (atom 1)) (->Holder3 (atom 2))]))"))
               (jolt-compile-eval (string-append "(jolt.host/image-read \"" tmp "\")") "user"))))
      (let ((a (jolt-nth g 0)) (b (jolt-nth g 1)))
        (and (jrec? a) (jrec? b) (eq? (jrec-desc a) (jrec-desc b))))))
;; A type that implements a protocol fills its descriptor's ptable, a per-process
;; cache of impl procedures. It rode raw in the fasl, so such a record refused at
;; "cannot write #<procedure> at <unknown>" (inline in defrecord or by
;; extend-protocol alike) while scan, which does not look inside the descriptor,
;; called it clean. The record travels; the restored one still dispatches.
(ev "(defprotocol ImgProtoP (imgp-f [x]))")
(ev "(defrecord ImgInline [a] ImgProtoP (imgp-f [_] [:inline a]))")
(ev "(defrecord ImgExtended [a])")
(ev "(extend-protocol ImgProtoP ImgExtended (imgp-f [x] [:extended (:a x)]))")
(is "scan finds nothing in a record whose type implements a protocol"
    "(count (jolt.host/image-scan [(->ImgInline 1) (->ImgExtended 2)]))" "0")
(is "an inline-protocol record round-trips and still dispatches"
    (string-append "(let [r " (rt-expr "(->ImgInline 1)") "] [(= r (->ImgInline 1)) (satisfies? ImgProtoP r) (imgp-f r)])")
    "[true true [:inline 1]]")
(is "an extend-protocol record round-trips and still dispatches"
    (string-append "(let [r " (rt-expr "(->ImgExtended 2)") "] [(= r (->ImgExtended 2)) (satisfies? ImgProtoP r) (imgp-f r)])")
    "[true true [:extended 2]]")
;; the write side strips the cache from a COPY: the live type keeps its fast path
(ok "dumping a protocol record leaves the live descriptor's ptable in place"
    (begin
      (ev (string-append "(jolt.host/image-write! \"" tmp "\" (->ImgInline 3))"))
      (let ((d (hashtable-ref chez-tag-desc "user.ImgInline" #f)))
        (and d (jrdesc-ptable d) #t))))
;; and the read side relinks to the live descriptor, so a restored instance is
;; the same type as a fresh one down to descriptor identity
(ok "a restored protocol record shares the live type's descriptor"
    (let ((g (begin
               (ev (string-append "(jolt.host/image-write! \"" tmp "\" [(->ImgInline 4) (->ImgExtended 5)])"))
               (jolt-compile-eval (string-append "(jolt.host/image-read \"" tmp "\")") "user"))))
      (and (eq? (jrec-desc (jolt-nth g 0)) (hashtable-ref chez-tag-desc "user.ImgInline" #f))
           (eq? (jrec-desc (jolt-nth g 1)) (hashtable-ref chez-tag-desc "user.ImgExtended" #f)))))
;; symbols are not interned and compare by ns/name, so a copy must still work as a key
(is "symbol-keyed lookup works"              (string-append "(get " (rt-expr "{'a 1}") " 'a)") "1")
(is "string-keyed lookup works"              (string-append "(get " (rt-expr "{\"s\" 1}") " \"s\")") "1")
(is "integer-keyed lookup works"             (string-append "(get " (rt-expr "{7 1}") " 7)") "1")
(is "large keyword map keeps every lookup"
    (string-append "(let [m " (rt-expr "(zipmap (map #(keyword (str \"k\" %)) (range 300)) (range 300))")
                   "] (every? (fn [i] (= i (get m (keyword (str \"k\" i))))) (range 300)))")
    "true")
(is "keyword sharing collapses to one intern"
    (string-append "(let [m " (rt-expr "[{:k 1} {:k 2}]")
                   "] (identical? (first (keys (first m))) (first (keys (second m)))))")
    "true")

;; cycles: fasl handles them, so an atom pointing at itself must survive
(is "cyclic structure survives"
    (string-append "(do (def a (atom nil)) (reset! a {:self a})"
                   " (jolt.host/image-write! \"" tmp "\" @a)"
                   " (let [r (jolt.host/image-read \"" tmp "\")]"
                   " (identical? r (deref (:self r)))))")
    "true")


;; --- whole-world image -----------------------------------------------------------
;; The Smalltalk/CL shape: save the program, not one named value. Code is skipped
;; (the restoring build already has it), so only data moves.
(define world-tmp (string-append tmp ".world"))
(ev "(ns imgtest.app)")
(jolt-compile-eval "(def board {:tasks [{:id 1 :text \"a\"}] :filter :all})" "imgtest.app")
(jolt-compile-eval "(def counter 41)" "imgtest.app")
(jolt-compile-eval "(defn helper [x] (* 2 x))" "imgtest.app")

(is "world scan is clean for data-only namespaces"
    "(count (jolt.host/image-scan-world [\"imgtest.app\"]))" "0")
(ev (string-append "(jolt.host/image-dump-world! \"" world-tmp "\" [\"imgtest.app\"])"))
;; clobber the world
(jolt-compile-eval "(def board {:tasks [] :filter :done})" "imgtest.app")
(jolt-compile-eval "(def counter 0)" "imgtest.app")
(is "world restore reports how many vars it rebound"
    (string-append "(jolt.host/image-restore-world! \"" world-tmp "\")") "2")
(is "data vars come back"
    "(str (:filter imgtest.app/board) \" \" imgtest.app/counter)" ":all 41")
(is "restored data keeps working keyword lookup"
    "(count (:tasks imgtest.app/board))" "1")
(is "code vars are untouched by a restore"
    "(imgtest.app/helper 21)" "42")
(is "a value image is refused by restore-world!"
    (string-append "(do (jolt.host/image-write! \"" tmp "\" {:a 1})"
                   " (try (jolt.host/image-restore-world! \"" tmp "\") :no-throw"
                   " (catch Exception e (if (re-find #\"value image\" (ex-message e)) :named :other))))")
    ":named")
(is "a world image is refused by plain read"
    (string-append "(let [w (jolt.host/image-read \"" world-tmp "\")] (vector? w))") "false")
;; hooks fire in order around the operation
(jolt-compile-eval "(def hooklog (atom []))" "user")
(is "before-dump and after-restore hooks fire"
    (string-append "(do (jolt.host/image-add-before-dump-hook! (fn [] (swap! user/hooklog conj :before)))"
                   " (jolt.host/image-add-after-restore-hook! (fn [] (swap! user/hooklog conj :after)))"
                   " (jolt.host/image-dump-world! \"" world-tmp "\" [\"imgtest.app\"])"
                   " (jolt.host/image-restore-world! \"" world-tmp "\")"
                   " (pr-str @user/hooklog))")
    "[:before :after]")
;; a sorted-map var survives a world dump/restore
(ev "(ns imgtest.sorted)")
(jolt-compile-eval "(def sm (sorted-map :b 2 :a 1))" "imgtest.sorted")
(ev (string-append "(jolt.host/image-dump-world! \"" world-tmp "\" [\"imgtest.sorted\"])"))
(is "world dump/restore brings a sorted-map var back, sorted"
    (string-append "(do (jolt.host/image-restore-world! \"" world-tmp "\")"
                   " (let [m imgtest.sorted/sm] (vector (keys m) (sorted? m))))")
    "[(:a :b) true]")

(when (file-exists? world-tmp) (delete-file world-tmp))

;; --- R3: read side — restored closures are CALLED ---------------------------
;; The R2 write fixtures now get their round-trip halves: dump through the real
;; write path, read through jolt-image-read (the restore transform), and CALL.
;; Captures must be RUNTIME-computed: const-fold bakes a let-bound constant
;; into the code and the capture disappears from the closure — the folded
;; fixture below pins that refusal instead.
(ev "(def r3 {:f (fn [x] (* x 3))})")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/r3)"))
(is "restored anon fn is callable"
    (string-append "((:f (jolt.host/image-read \"" tmp "\")) 14)")
    "42")
(ev "(def r3cap (let [a (+ 2 (count [1 2 3]))] {:f (fn [x] (+ a x))}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/r3cap)"))
(is "a runtime-captured local round-trips and calls"
    (string-append "((:f (jolt.host/image-read \"" tmp "\")) 37)")
    "42")

;; keyword + named-fn capture: the keyword went through free-values in the
;; BODY, so re-interning must have applied; the named fn traveled fn-ref and
;; must resolve to the LIVE fn. These are the assertions most likely to catch
;; a bypass (a fasl keyword copy or a re-compiled core fn).
(ev "(def mix {:m (let [k (deref (atom :tag)) nf inc] (fn [x] [k nf x]))})")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/mix)"))
(is "restored closure returns the INTERNED keyword"
    (string-append "(let [r ((:m (jolt.host/image-read \"" tmp "\")) 0)]"
                   " (identical? (nth r 0) :tag))")
    "true")
(is "restored closure calls the LIVE named fn (fn-ref path)"
    (string-append "(let [r ((:m (jolt.host/image-read \"" tmp "\")) 41)]"
                   " (identical? (nth r 1) inc))")
    "true")

;; nested closures: the outer literal's src-form contains the inner one, and
;; the outer's free-name list carries every name the whole form needs, so the
;; restored outer returns a working inner closure.
(ev "(def r3nest (let [k (+ 1 (count [1 2]))] {:outer (fn [x m] (fn [y] (+ (* x y) k m)))}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/r3nest)"))
(is "nested closures round-trip; call both"
    (string-append "(let [g (jolt.host/image-read \"" tmp "\")"
                   " inner ((:outer g) 5 2)] (inner 3))")
    "20")

;; shared-capture identity: two closures over ONE atom; after restore the atom
;; each closure captured must BE the graph's own (:a g) — three-way eq — and
;; mutation through one closure must be visible through the other and through
;; the graph reference.
(define (closure-free-vals c)
  (let ((io (inspect/object c)))
    (let loop ((i 0) (acc '()))
      (if (fx>=? i (io 'length))
          (reverse acc)
          (let ((vo (io 'ref i)))
            (loop (fx+ i 1) (cons ((vo 'ref) 'value) acc)))))))
(ev "(def r3shared (let [a (atom 1)] {:f1 (fn [] (swap! a inc)) :f2 (fn [] (deref a)) :a a}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/r3shared)"))
(let* ((g (jolt-image-read tmp))
       (f1 (jolt-get g (keyword #f "f1") jolt-nil))
       (f2 (jolt-get g (keyword #f "f2") jolt-nil))
       (ga (jolt-get g (keyword #f "a") jolt-nil)))
  (ok "restored closures share one atom with the graph (three-way eq)"
      (and (procedure? f1) (procedure? f2)
           (let ((a1 (closure-free-vals f1)) (a2 (closure-free-vals f2)))
             (and (pair? a1) (pair? a2)
                  (eq? (car a1) ga) (eq? (car a2) ga)
                  (eq? (car a1) (car a2))))))
  (ok "swap through one restored closure is visible through the other and the graph"
      (let ((_ (jolt-invoke f1)))
        (and (= (jolt-atom-val ga) 2) (= (jolt-invoke f2) 2)))))

;; the R2 cycle fixture read back and CALLED: ((deref a)) returns the closure
;; itself, and the atom's val IS that closure after the call.
(ev "(def cyc (let [a (atom nil)] (reset! a (fn [x] (deref a))) {:self a}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/cyc)"))
(let* ((g (jolt-image-read tmp))
       (a (jolt-get g (keyword #f "self") jolt-nil))
       (cl (jolt-atom-val a)))
  ;; (deref a) yields the atom's VAL — the closure itself — so a restored
  ;; call returning the very closure being called is the cycle proof
  (ok "restored cycle closure calls and returns itself through its atom"
      (and (procedure? cl) (eq? (jolt-invoke cl 'x) cl)))
  (ok "restored cycle closure is still the atom's val after the call"
      (eq? (jolt-atom-val a) cl)))

;; folded capture: a let-bound CONSTANT is baked into the compiled code, so the
;; capture is unrecoverable at dump — refuse with a named, actionable message;
;; scan reports the same finding.
(ev "(def r3folded (let [a 5] {:f (fn [x] (+ a x))}))")
(is "folded capture refuses at dump naming the local"
    (string-append "(try (jolt.host/image-write! \"" tmp "\" user/r3folded) :no-throw"
                   " (catch Exception e (if (re-find #\"captured local 'a' was optimized\" (ex-message e))"
                   " :named :wrong)))")
    ":named")
(is "scan agrees the folded capture is unwritable"
    "(= 1 (count (jolt.host/image-scan user/r3folded)))"
    "true")

;; multi-arity + variadic literals round-trip and are callable at each arity.
(ev "(def r3arity (let [k (+ 2 (count [1 2 3]))] {:f (fn ([x] (* x k)) ([x y] (+ x y k))) :v (fn [x & xs] (+ x (count xs) k))}))")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/r3arity)"))
(is "multi-arity restored closure is callable at each arity"
    (string-append "(let [g (jolt.host/image-read \"" tmp "\")]"
                   " (str ((:f g) 7) \"/\" ((:f g) 2 3)))")
    "35/10")
(is "variadic restored closure is callable"
    (string-append "((:v (jolt.host/image-read \"" tmp "\")) 5 9 9)")
    "12")

;; world restore with closures: a var whose root holds a closure-bearing map
;; travels; restore-world! rebuilds it into a live closure.
(jolt-compile-eval "(def r3app {:cb (let [a (+ 2 (count [1 2 3]))] (fn [x] (+ a x))) :n 1})" "r3.app")
(ev (string-append "(jolt.host/image-dump-world! \"" world-tmp "\" [\"r3.app\"])"))
(jolt-compile-eval "(def r3app {:cb :clobbered})" "r3.app")
(is "restore-world! rebuilds closures and reports the rebound count"
    (string-append "(let [n (jolt.host/image-restore-world! \"" world-tmp "\")]"
                   " (str n \"/\" ((:cb r3.app/r3app) 37) \"/\" (:n r3.app/r3app)))")
    "1/42/1")

;; error paths: a malformed record (free-values arity != free-names) refuses
;; with a named error.
(define (str-contains? s sub)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i 0))
      (and (<= (+ i m) n)
           (or (string=? (substring s i (+ i m)) sub)
               (loop (+ i 1)))))))
(let* ((fn-form (list->cseq (list (jolt-symbol #f "fn*")
                                  (apply jolt-vector (list (jolt-symbol #f "x")))
                                  (list->cseq (list (jolt-symbol #f "x"))))))
       (bad (make-image-fnsrc "jfn$r3/bad$0" fn-form "user"
                              (apply jolt-vector (list (jolt-symbol #f "x")))
                              (vector 1 2))))
  (ok "malformed fnsrc record refuses with a named error"
      (call/cc (lambda (k)
        (with-exception-handler
          (lambda (e)
            (k (str-contains? (condition->message-string e) "malformed fn source record")))
          (lambda () (image-graph-process bad 'restore #f) #f))))))

;; compiler-dropped build: the tree-shaken manifest drops the 'image +
;; 'compile-eval tags, so a runtime with only rt.ss has no compile seam. Probe
;; that condition in a subprocess (same build as this gate, minus the spine).
(let ((probe (string-append tmp ".noce-probe.ss"))
      (out   (string-append tmp ".noce-out.txt"))
      (chez-bin (or (getenv "JOLT_CHEZ") "chez")))
  (call-with-output-file probe
    (lambda (p)
      (put-string p "(import (chezscheme))\n")
      ;; every boot path loads the runtime adapter FIRST (rt.ss top-levels
      ;; call sa-* — scheme-adapter-runtime.ss header); this probe is a boot
      ;; path too.
      (put-string p "(load \"host/chez/scheme-adapter-runtime.ss\")\n")
      (put-string p "(load \"host/chez/rt.ss\")\n")
      (put-string p "(guard (e (#t (display (condition->message-string e)) (newline)))\n")
      (put-string p "  (image-eval-fnsrc (make-image-fnsrc \"jfn$r3/nce$0\" '() \"user\" '() (vector)) '()))\n"))
    'replace)
  (let* ((rc (system (string-append chez-bin " --script " probe " > " out " 2>&1")))
         (msg (read-file-string out)))
    (ok "compiler-dropped build refuses fnsrc restore, naming the fn"
        (and (fx=? rc 0)
             (str-contains? msg "no compiler")
             (str-contains? msg "jfn$r3/nce$0")))
    (delete-file probe)
    (delete-file out)))


;; --- R6: resource stubs ---------------------------------------------------------
;; dump! stays strict by default; {:unwritable :stub} substitutes an image-stub
;; for anything the encoder refuses. dump-world! stubs by default and reports.

(define stub-probe-file (string-append tmp ".stub-probe.txt"))
(define stub-port (open-file-output-port stub-probe-file (file-options no-fail)))

(ok "strict dump! still refuses a port"
    (call/cc (lambda (k)
      (with-exception-handler (lambda (e) (k #t))
        (lambda () (jolt-image-write! tmp (jolt-hash-map (jolt-keyword "log") stub-port)) #f)))))

;; stub mode: the port dumps as a stub, the write reports it, the read
;; brings back an inert record that prints and names its class
(let ((rep (jolt-image-write! tmp (jolt-hash-map (jolt-keyword "log") stub-port)
                              (jolt-hash-map (jolt-keyword "unwritable") (jolt-keyword "stub")))))
  (ok "stub-mode dump reports the stubbed port"
      (fx=? 1 (jolt-count (jolt-get rep (jolt-keyword "stubbed") jolt-nil)))))
(let* ((g (jolt-image-read tmp))
       (st (jolt-get g (jolt-keyword "log") jolt-nil)))
  (ok "stubbed port restores as an inert image-stub" (image-stub? st))
  (ok "stub prints as #image/stub{...}"
      (let ((r (jolt-pr-readable st)))
        (and (string? r) (fx>=? (string-length r) 12)
             (string=? (substring r 0 12) "#image/stub{"))))
  (ok "stub class is jolt.image.Stub" (string=? (jolt-class-name st) "jolt.image.Stub"))
  (ok "port stub extra carries direction + open state"
      (let ((ex (image-stub-extra st)))
        (and (eq? (jolt-get ex (jolt-keyword "direction") jolt-nil) (jolt-keyword "output"))
             (eq? (jolt-get ex (jolt-keyword "open") jolt-nil) #t)))))

;; a throwing describer never fails the dump
(jolt-image-register-stub-describer!
  (lambda (x) (and (hashtable? x) (not (image-eq-hashtable? x))))
  (lambda (x) (error 'describer "boom")))
(let ((rep (jolt-image-write! tmp (jolt-hash-map (jolt-keyword "tbl") (make-hashtable equal-hash equal?))
                              (jolt-hash-map (jolt-keyword "unwritable") (jolt-keyword "stub")))))
  (ok "throwing describer does not fail the dump"
      (fx=? 1 (jolt-count (jolt-get rep (jolt-keyword "stubbed") jolt-nil)))))

;; folded capture stubs in stub mode, naming the capture
(jolt-compile-eval "(def r6folded (let [a 5] {:f (fn [x] (+ a x))}))" "user")
(let ((rep (jolt-image-write! tmp (var-cell-root (jolt-var "user" "r6folded"))
                              (jolt-hash-map (jolt-keyword "unwritable") (jolt-keyword "stub")))))
  (ok "folded capture stubs in stub mode, description names the capture"
      (let* ((sv (jolt-get rep (jolt-keyword "stubbed") jolt-nil))
             (info (jolt-nth sv 0))
             (d (jolt-get info (jolt-keyword "description") jolt-nil)))
        (and (fx=? 1 (jolt-count sv)) (string? d)
             (str-contains? d "folded capture a")))))

;; scan dispositions: a port is :would-stub
(let ((f (jolt-image-scan (jolt-hash-map (jolt-keyword "log") stub-port))))
  (ok "scan reports a port as :would-stub"
      (and (fx=? 1 (jolt-count f))
           (eq? (jolt-get (jolt-nth f 0) (jolt-keyword "disposition") jolt-nil)
                (jolt-keyword "would-stub")))))

;; A var's meta is a FIELD of the cell, so fasl-write sees it and the walk has to
;; reach it. It did not, so a var carrying ^{:test (fn …)} — which is where deftest
;; puts a test body — scanned clean and then failed the dump on the same graph, at
;; <unknown>. Both halves are asserted: the scan finds it, and the path names it.
(jolt-compile-eval "(def r7metafn 41)" "r7.meta")
(let ((cell (jolt-var "r7.meta" "r7metafn")))
  (var-cell-meta-set! cell (jolt-hash-map (jolt-keyword "test") stub-port))
  (let ((f (jolt-image-scan cell)))
    (ok "scan reaches an unwritable object in a var's META"
        (and (fx=? 1 (jolt-count f))
             (str-contains? (jolt-get (jolt-nth f 0) (jolt-keyword "path") jolt-nil)
                            "#'r7.meta/r7metafn meta"))))
  (var-cell-meta-set! cell jolt-nil))
;; and the writable case still round-trips the meta through a rebuild
(jolt-compile-eval "(def ^{:doc \"d\" :my {:a [1 2]}} r7metaok 41)" "r7.meta")
(jolt-image-write! tmp (jolt-var "r7.meta" "r7metaok") jolt-nil)
(let ((c (jolt-image-read tmp)))
  (ok "a var cell's meta survives the image round trip"
      (and (var-cell? c)
           (equal? "d" (jolt-get (var-cell-meta c) (jolt-keyword "doc") jolt-nil))
           (fx=? 2 (jolt-count (jolt-get (jolt-get (var-cell-meta c) (jolt-keyword "my") jolt-nil)
                                         (jolt-keyword "a") jolt-nil))))))

;; world: stub by default, listed with its var, resolved in place
(jolt-compile-eval "(def cfg {:name \"app\" :log nil})" "r6.world")
(let ((cell (jolt-var "r6.world" "cfg")))
  (var-cell-root-set! cell
    (jolt-assoc (var-cell-root cell) (jolt-keyword "log") stub-port)))
(let ((rep (jolt-image-dump-world! world-tmp (jolt-vector "r6.world"))))
  (ok "dump-world! stubs by default and reports"
      (fx=? 1 (jolt-count (jolt-get rep (jolt-keyword "stubbed") jolt-nil)))))
(jolt-compile-eval "(def cfg :clobbered)" "r6.world")
(jolt-image-restore-world! world-tmp)
(let ((ss (jolt-image-stubs)))
  (ok "stubs lists the unresolved stub with its owning var"
      (and (fx=? 1 (jolt-count ss))
           (string=? (jolt-get (jolt-nth ss 0) (jolt-keyword "var") jolt-nil) "r6.world/cfg")))
  (let* ((id (jolt-get (jolt-nth ss 0) (jolt-keyword "id") jolt-nil))
         (cnt (jolt-image-resolve-stub! id "LIVE-AGAIN")))
    (ok "resolve-stub! replaces one slot" (fx=? 1 cnt))
    (ok "resolved value lands in the var's map"
        (equal? "LIVE-AGAIN"
                (jolt-get (var-cell-root (jolt-var "r6.world" "cfg"))
                          (jolt-keyword "log") jolt-nil)))
    (ok "stubs empties after resolve" (fx=? 0 (jolt-count (jolt-image-stubs))))))

;; a stub inside a REF's val resolves through the in-place substitution walk
;; (the walk previously passed refs through untouched — resolved stubs never
;; landed inside a ref)
(let ((sp (open-file-output-port refstub-tmp (file-options no-fail))))
  (jolt-compile-eval "(def holder nil)" "r11.world")
  (let ((cell (jolt-var "r11.world" "holder")))
    (var-cell-root-set! cell (jolt-ref-new sp)))
  (jolt-image-dump-world! tmp (jolt-vector "r11.world"))
  (jolt-compile-eval "(def holder :clobbered)" "r11.world")
  (jolt-image-restore-world! tmp)
  (let ((ss (jolt-image-stubs)))
    (ok "stub inside a ref's val is listed"
        (fx=? 1 (jolt-count ss)))
    (when (fx=? 1 (jolt-count ss))
      (let ((id (jolt-get (jolt-nth ss 0) (jolt-keyword "id") jolt-nil)))
        (ok "resolve-stub! replaces the slot inside the ref"
            (and (fx=? 1 (jolt-image-resolve-stub! id "PORT-AGAIN"))
                 (equal? "PORT-AGAIN"
                         (jolt-ref-val (var-cell-root (jolt-var "r11.world" "holder")))))))))
  (close-port sp)
  (delete-file refstub-tmp))

;; :var on the world's own answers. A world's paths start inside its
;; (name . root) list, so scan-world and dump-world! name the var each finding
;; sits in, and a shared object is named by the first var its path runs
;; through: the same var jolt.image/stubs lists after a restore.
(jolt-compile-eval "(def plain 1)" "r12.world")
(jolt-compile-eval "(def cfg {:name \"app\" :log nil})" "r12.world")
(var-cell-root-set! (jolt-var "r12.world" "cfg")
  (jolt-assoc (var-cell-root (jolt-var "r12.world" "cfg")) (jolt-keyword "log") stub-port))
(let ((f (jolt-image-scan-world (jolt-vector "r12.world"))))
  (ok "scan-world names the var a finding sits in"
      (and (fx=? 1 (jolt-count f))
           (equal? "r12.world/cfg" (jolt-get (jolt-nth f 0) (jolt-keyword "var") jolt-nil))))
  (ok "scan-world keeps the path from the world's root"
      (str-contains? (jolt-get (jolt-nth f 0) (jolt-keyword "path") jolt-nil) "-> :log")))
(let ((rep (jolt-image-dump-world! world-tmp (jolt-vector "r12.world"))))
  (ok "dump-world! names the var each stub sits in"
      (equal? "r12.world/cfg"
              (jolt-get (jolt-nth (jolt-get rep (jolt-keyword "stubbed") jolt-nil) 0)
                        (jolt-keyword "var") jolt-nil))))
(ok "scan of a plain value has no :var"
    (jolt-nil? (jolt-get (jolt-nth (jolt-image-scan (jolt-hash-map (jolt-keyword "log") stub-port)) 0)
                         (jolt-keyword "var") jolt-nil)))
;; one port held by two vars: one finding, and all three answers name the
;; var its :path runs through
(jolt-compile-eval "(def left nil)" "r13.world")
(jolt-compile-eval "(def right nil)" "r13.world")
(var-cell-root-set! (jolt-var "r13.world" "left") (jolt-hash-map (jolt-keyword "p") stub-port))
(var-cell-root-set! (jolt-var "r13.world" "right") (jolt-vector stub-port))
(let* ((f (jolt-image-scan-world (jolt-vector "r13.world")))
       (scan-var (jolt-get (jolt-nth f 0) (jolt-keyword "var") jolt-nil))
       (scan-path (jolt-get (jolt-nth f 0) (jolt-keyword "path") jolt-nil))
       (rep (jolt-image-dump-world! world-tmp (jolt-vector "r13.world")))
       (st (jolt-nth (jolt-get rep (jolt-keyword "stubbed") jolt-nil) 0))
       (dump-var (jolt-get st (jolt-keyword "var") jolt-nil)))
  (ok "a shared port is one finding" (fx=? 1 (jolt-count f)))
  (ok "the var is the one the path runs through"
      (if (equal? scan-var "r13.world/left")
          (str-contains? scan-path ":p")
          (and (equal? scan-var "r13.world/right") (not (str-contains? scan-path ":p")))))
  (ok "dump-world! names the same var as scan-world" (equal? scan-var dump-var))
  (jolt-image-restore-world! world-tmp)
  (let ((ss (jolt-image-stubs)))
    (ok "stubs names the same var after a restore"
        (and (fx=? 1 (jolt-count ss))
             (equal? dump-var (jolt-get (jolt-nth ss 0) (jolt-keyword "var") jolt-nil))
             (equal? (jolt-get st (jolt-keyword "path") jolt-nil)
                     (jolt-get (jolt-nth ss 0) (jolt-keyword "path") jolt-nil))))))
;; the same port inside one var's closure and directly in another: the restore
;; walk doesn't enter the rebuilt closure, so stubs reads the var off the path.
;; Which var the world lists first follows the var table's hash, so six
;; namespaces, at least one with the closure first (its path has "free:").
(let loop ((i 0) (agree? #t) (closure-first? #f))
  (if (fx=? i 6)
      (begin
        (ok "stubs names the var a closure-held stub's path runs through" agree?)
        (ok "the closure-first case was exercised" closure-first?))
      (let ((ns (string-append "r14.w" (number->string i))))
        (jolt-compile-eval "(defn mk [x] {:f (fn [] x)})" ns)
        (jolt-compile-eval "(def held nil)" ns)
        (jolt-compile-eval "(def direct nil)" ns)
        (var-cell-root-set! (jolt-var ns "held")
          (jolt-invoke (var-cell-root (jolt-var ns "mk")) stub-port))
        (var-cell-root-set! (jolt-var ns "direct") (jolt-hash-map (jolt-keyword "d") stub-port))
        (let* ((rep (jolt-image-dump-world! world-tmp (jolt-vector ns)))
               (st (jolt-nth (jolt-get rep (jolt-keyword "stubbed") jolt-nil) 0)))
          (jolt-image-restore-world! world-tmp)
          (let ((ss (jolt-image-stubs)))
            (loop (fx+ i 1)
                  (and agree? (fx=? 1 (jolt-count ss))
                       (equal? (jolt-get st (jolt-keyword "var") jolt-nil)
                               (jolt-get (jolt-nth ss 0) (jolt-keyword "var") jolt-nil)))
                  (or closure-first?
                      (str-contains? (jolt-get st (jolt-keyword "path") jolt-nil) "free:"))))))))
;; every finding in a world names its var, whatever the shape it sits in
(jolt-compile-eval "(def top nil)" "r15.world")
(jolt-compile-eval "(def inmeta nil)" "r15.world")
(jolt-compile-eval "(def deep nil)" "r15.world")
(var-cell-root-set! (jolt-var "r15.world" "top") stub-port)
(var-cell-root-set! (jolt-var "r15.world" "deep")
  (jolt-vector (jolt-hash-map (jolt-keyword "a") (jolt-atom-new (jolt-vector stub-port)))))
(var-cell-root-set! (jolt-var "r15.world" "inmeta")
  (jolt-with-meta (jolt-vector 1) (jolt-hash-map (jolt-keyword "p") stub-port)))
(let ((f (jolt-image-scan-world (jolt-vector "r15.world"))))
  (ok "every world finding has a :var"
      (and (fx>? (jolt-count f) 0)
           (let loop ((i 0))
             (or (fx=? i (jolt-count f))
                 (and (string? (jolt-get (jolt-nth f i) (jolt-keyword "var") jolt-nil))
                      (loop (fx+ i 1))))))))

;; resolver pre-registered: the stub never materializes
;; kind strings match the STUBBED OBJECT's class (a port's, here), so a
;; catch-all predicate is the simplest fixture
(jolt-image-register-stub-resolver! (lambda (info) #t)
  (lambda (info) "RESOLVED-INLINE"))
(let ((cell (jolt-var "r6.world" "cfg")))
  (var-cell-root-set! cell
    (jolt-assoc (var-cell-root cell) (jolt-keyword "log") stub-port)))
(jolt-image-dump-world! world-tmp (jolt-vector "r6.world"))
(jolt-image-restore-world! world-tmp)
(ok "pre-registered resolver restores inline; stubs stays empty"
    (and (equal? "RESOLVED-INLINE"
                 (jolt-get (var-cell-root (jolt-var "r6.world" "cfg"))
                           (jolt-keyword "log") jolt-nil))
         (fx=? 0 (jolt-count (jolt-image-stubs)))))

(close-port stub-port)
(delete-file stub-probe-file)

;; --- cross-version restore: the LEGACY-FORMAT proof. A v0.6.5-made (format-2)
;; world image carries its ref as a raw nongenerative jolt-ref-v1 record; the
;; live type is jolt-ref-v2, so the v1 rtd materializes from the fasl and the
;; legacy restore arm re-mints a live ref from it. This fixture is permanent:
;; it is the only thing proving old ref-carrying images keep restoring.
(ok "v0.6.5 fixture present" (file-exists? "test/chez/fixtures/image-v0.6.5-ref-atom.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.6.5-ref-atom.image")
(is "v0.6.5 fixture: imgtest/plain" "imgtest/plain" "7")
(is "v0.6.5 fixture: imgtest/my-atom deref" "(deref imgtest/my-atom)" "42")
(is "v0.6.5 fixture: imgtest/my-ref deref" "(deref imgtest/my-ref)" "99")
;; the legacy-restored ref is a LIVE v2 ref, not an inert v1 record: STM works
(is "v0.6.5 fixture: legacy ref participates in dosync"
    "(do (dosync (ref-set imgtest/my-ref 100)) (deref imgtest/my-ref))" "100")

;; --- the same proof for RECORDS. A defrecord/deftype instance rides raw, and
;; its descriptor (jrdesc) rides inside it, so the descriptor's field list is
;; image-format surface exactly as the ref record's was: a released image
;; carrying one stops restoring the moment jrdesc gains or loses a field.
;; Fixture made by the real v0.6.8 binary; permanent, like the v0.6.5 one.
(ok "v0.6.8 record fixture present" (file-exists? "test/chez/fixtures/image-v0.6.8-record.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.6.8-record.image")
(is "v0.6.8 fixture: imgrec8/plain" "imgrec8/plain" "7")
(is "v0.6.8 fixture: a defrecord instance prints" "(pr-str imgrec8/box)" "#imgrec8.Box{:a 1, :b \"two\"}")
(is "v0.6.8 fixture: its fields read" "[(:a imgrec8/box) (:b imgrec8/box) (count imgrec8/box)]" "[1 two 2]")
;; This process never defined imgrec8's types: the instances came in raw with
;; their descriptors, but defrecord and deftype never ran here, so nothing says
;; which of the two Pt was. An instance of a type the process does not know keeps
;; the field form; once the code is loaded (the world-restore workflow), a
;; deftype prints as the JVM's #object (jolt-jon4).
(is "v0.6.8 fixture: a deftype instance prints" "(pr-str imgrec8/pt)" "#imgrec8.Pt{:x 3, :y 4}")

;; From format 13 an image names the defrecord and deftype types it holds, so a
;; process that restores it without having loaded the code still knows a record
;; from a deftype (jolt-yrrzq). The stand-in for "never loaded the code": write
;; the image, then forget the types the way a fresh process would not know them.
(ev "(defrecord ImgRec13 [a b]) (deftype ImgTyp13 [x])")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" [(->ImgRec13 1 2) (ImgTyp13. 3)])"))
(for-each (lambda (tag)
            (hashtable-delete! chez-record-type-tbl tag)
            (hashtable-delete! chez-deftype-tag-set tag)
            (jch-set-supers! tag '()))
          '("user.ImgRec13" "user.ImgTyp13"))
(is "format 13: a restored record of a forgotten type is a record and a map"
    (string-append "(let [[r t] (jolt.host/image-read \"" tmp "\")] [(record? r) (map? r) (vec (keys r)) (pr-str r) (record? t) (contains? (supers (class t)) clojure.lang.IType) (clojure.string/replace (pr-str t) #\"(0x|@)[0-9a-f]+\" \"$1H\")])")
    "[true true [:a :b] #user.ImgRec13{:a 1, :b 2} false true #object[user.ImgTyp13 0xH \"user.ImgTyp13@H\"]]")

;; Format 14: an image written before it holds an ArrayDeque as the list layout
;; #(backing count head) and an ArrayList with no modCount slot. Both still
;; work once read: the deque becomes a ring buffer on first use, the list counts
;; from 0 and gains the slot on its first change, so its iterators fail fast.
(def-var! "user" "legacy-dq" (make-jhost "arraydeque" (vector (vector jolt-nil 1 2 3 jolt-nil) 3 1)))
(def-var! "user" "legacy-al" (make-jhost "arraylist" (vector (vector 7 8 jolt-nil) 2 0)))
(ev (string-append "(jolt.host/image-write! \"" tmp "\" [legacy-dq legacy-al])"))
(is "format 14: an old-layout ArrayDeque and ArrayList read and work"
    (string-append "(let [[d l] (jolt.host/image-read \"" tmp "\")] [(vec d) (.pollFirst d) (do (.addFirst d 0) (.addLast d 9) (vec d)) (count d) (vec l) (let [it (.iterator l)] (.next it) (.add l 9) (try (.next it) :no-cme (catch java.util.ConcurrentModificationException _ :cme))) (vec l)])")
    "[[1 2 3] 1 [0 2 3 9] 4 [7 8] :cme [7 8 9]]")
;; The list layout let a nil in ((.add d nil) was accepted); the ring buffer
;; marks an empty slot with nil, so such a deque cannot become one. Reading it
;; is refused by name rather than turning the nil into a hole.
(def-var! "user" "legacy-dq-nil" (make-jhost "arraydeque" (vector (vector 1 jolt-nil 2) 3 0)))
(ev (string-append "(jolt.host/image-write! \"" tmp "\" [legacy-dq-nil])"))
(is "format 14: an old-layout ArrayDeque holding nil is refused on read"
    (string-append "(try (jolt.host/image-read \"" tmp "\") :read (catch Exception e (ex-message e)))")
    "image: cannot read a java.util.ArrayDeque at 0 -> 0: it holds nil, which an ArrayDeque cannot (an image written before format 14 let one in)")

;; The hash and tree collections travel by codec and are rebuilt through their
;; constructors, so a restored one carries a modCount (jolt-i6iwq): its
;; iterators fail fast exactly as a fresh one's do.
(ev (string-append "(jolt.host/image-write! \"" tmp "\" [(java.util.HashSet. [1 2]) (java.util.HashMap. {1 2 3 4}) (java.util.LinkedHashMap. {1 2 3 4}) (java.util.TreeMap. {1 2 3 4}) (java.util.TreeSet. [1 2])])"))
(is "restored hash and tree collections have fail-fast iterators"
    (string-append "(mapv (fn [c add] (let [it (.iterator (if (instance? java.util.Map c) (.keySet c) c))] (.next it) (add c) (try (.next it) :no-cme (catch java.util.ConcurrentModificationException _ :cme)))) (jolt.host/image-read \"" tmp "\") [#(.add % 9) #(.put % 9 9) #(.put % 9 9) #(.put % 9 9) #(.add % 0)])")
    "[:cme :cme :cme :cme :cme]")

;; --- the same proof for the COLLECTION records and their metadata. Format 7
;; carried a vector/map/set/list/lazy-seq/() as the slotless records
;; (chez-pvec-v3, chez-pmap-v5, chez-pset-v2, chez-cseq-v6, jolt-lazyseq-v2,
;; empty-list-v2) and every collection's meta in the sidecar; format 8 gives
;; each record a meta slot. The legacy arms re-mint the records and carry the
;; sidecar entry onto them. Fixture made by the 0.8.8-era build (format 7);
;; permanent, like the two above.
(ok "v0.8.8 collection-meta fixture present" (file-exists? "test/chez/fixtures/image-v0.8.8-coll-meta.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.8.8-coll-meta.image")
(is "v0.8.8 fixture: imgmeta8/plain" "imgmeta8/plain" "7")
(is "v0.8.8 fixture: every collection's meta arrives in the slot"
    "[(meta imgmeta8/vm) (meta imgmeta8/mm) (meta imgmeta8/sm) (meta imgmeta8/lm) (meta imgmeta8/em) (meta imgmeta8/lsm) (meta imgmeta8/nm) (meta (:k imgmeta8/nm)) (meta imgmeta8/bigv) (meta imgmeta8/bigm) (meta (first (keys imgmeta8/mk))) (meta (first imgmeta8/smk)) (meta imgmeta8/bm)]"
    "[{:m :vec} {:m :map} {:m :set} {:m :list} {:m :empty} {:m :lazy} {:outer 1} {:inner 1} {:m :big} {:m :bigm} {:m :key} {:m :elem} {:m :rec}]")
(is "v0.8.8 fixture: the values themselves"
    "[imgmeta8/vm imgmeta8/lm imgmeta8/em imgmeta8/lsm (count imgmeta8/bigv) (nth imgmeta8/bigv 39) (get imgmeta8/bigm 7) (get imgmeta8/mk [1]) (contains? imgmeta8/smk {:x 1}) (:a imgmeta8/bm)]"
    "[[1 2] (1 2) () (1 2) 40 39 7 :v true 1]")
(is "v0.8.8 fixture: collections without meta read nil"
    "[(meta imgmeta8/pv) (meta imgmeta8/pm) (meta imgmeta8/ps) (meta imgmeta8/pl) (meta imgmeta8/pe) (meta imgmeta8/pls)]"
    "[nil nil nil nil nil nil]")
(is "v0.8.8 fixture: the re-minted records are the live kinds"
    "[(vector? imgmeta8/vm) (map? imgmeta8/mm) (set? imgmeta8/sm) (list? imgmeta8/lm) (list? imgmeta8/em) (seq? imgmeta8/lsm) (realized? imgmeta8/lsm)]"
    "[true true true true true true true]")
(is "v0.8.8 fixture: ops on the restored collections still carry"
    "[(meta (conj imgmeta8/vm 3)) (meta (assoc imgmeta8/mm :b 2)) (meta (disj imgmeta8/sm 1)) (meta (conj imgmeta8/lm 0)) (meta (conj imgmeta8/em 0))]"
    "[{:m :vec} {:m :map} {:m :set} {:m :list} {:m :empty}]")

;; --- format 15: chez-hnode-v1 tries, a (key . value) pair per slot. Format 16
;; lays a node out as key, value slot pairs; the v1 trie converts on restore.
;; The 0.8.28 build also appended a key of ANOTHER hash to a collision bucket
;; on its slot (54 and 95 share the low five hash bits with "AaAa"/"BBBB"), so
;; the converted maps are rebuilt: the JVM's order (the bucket nested, its keys
;; in insertion order) and no second copy of a key on a later insert. Fixture
;; written by the released 0.8.28 binary; permanent, like the ones above.
(ok "v0.8.28 hamt-v1 fixture present" (file-exists? "test/chez/fixtures/image-v0.8.28-hamt-v1.image"))
(define hamt-v1 "(jolt.host/image-read \"test/chez/fixtures/image-v0.8.28-hamt-v1.image\")")
(is "v0.8.28 fixture: map and set in the JVM's order"
    (string-append "(let [g " hamt-v1 "] (pr-str [(keys (:m g)) (seq (:s g))]))")
    "[(\"AaAa\" \"BBBB\" 95 54) (\"AaAa\" \"BBBB\" 95 54)]")
(is "v0.8.28 fixture: lookups, meta and the untouched entries"
    (string-append "(let [g " hamt-v1 "] [(get (:m g) 54) (get (:m g) \"BBBB\") (meta (:m g)) (meta (:s g)) (= (:big g) (zipmap (range 100) (range 100))) (count (:t g)) ((:t g) 54)])")
    "[3 2 {:tag :m} {:tag :s} true 43 54]")
(is "v0.8.28 fixture: an insert of a held key does not file it twice"
    (string-append "(let [g " hamt-v1 "] [(count (assoc (:m g) 54 9)) (get (assoc (:m g) 54 9) 54) (count (conj (:s g) 95)) (count (dissoc (:m g) 95)) (count (disj (:s g) 54 \"AaAa\"))])")
    "[4 9 4 3 2]")

;; A hash map's seq walked part way: past the first chunk, the rest is a lazy
;; cell. Format 15 cells carry a path of ranks ('hamt-chunk); format 16 cells
;; carry the walk's frame stack ('hamt-chunk-resume). Both read on in order.
(is "v0.8.28 fixture: a part-walked hash seq resumes in order"
    (string-append "(let [g (jolt.host/image-read \"test/chez/fixtures/image-v0.8.28-hamt-seq.image\")]"
                   " [(= (vec (:s g)) (vec (drop 40 (seq (:m g))))) (count (:s g)) (count (:k g)) (= (set (:k g)) (set (drop 70 (seq (into #{} (range 3000))))))])")
    "[true 4960 2930 true]")
(is "a part-walked hash seq round-trips"
    (string-append
      "(let [m (zipmap (range 5000) (range 5000)) s (drop 40 (seq m)) k (drop 70 (seq (into #{} (range 3000))))"
      "      _ (first s) _ (first k)"
      "      _ (jolt.host/image-write! \"" tmp "\" [s k])"
      "      [gs gk] (jolt.host/image-read \"" tmp "\")]"
      "  [(= (vec gs) (vec s)) (= (vec gk) (vec k)) (count gs)])")
    "[true true 4960]")

;; A map or set the walk has to rebuild (a value substituted, a key whose hash
;; is per-process) comes back in its own mode and order: a small hash map stays
;; a hash map, an array map an array map, a collision bucket keeps its order.
(is "a rebuilt map keeps its mode and order"
    (string-append
      "(let [a (atom 1) hm (hash-map :x a :y 2 :z 3) am (array-map :c 1 :b a :a 2) f (fn [] 1)"
      "      km (hash-map f 1 :q 2) ka (array-map :q 2 f 1)"
      "      _ (jolt.host/image-write! \"" tmp "\" [hm am km ka])"
      "      [ghm gam gkm gka] (jolt.host/image-read \"" tmp "\")]"
      "  [(= (class hm) (class ghm)) (= (keys hm) (keys ghm)) (= (class am) (class gam)) (= (keys am) (keys gam))"
      "   (= (class km) (class gkm)) (= (class ka) (class gka)) (= :q (first (keys gka)))])")
    "[true true true true true true true]")
(is "a rebuilt set keeps its collision bucket's order"
    (string-append
      "(let [f (fn [] 1) s (conj (hash-set \"AaAa\" \"BBBB\" \"AaBB\") f)"
      "      _ (jolt.host/image-write! \"" tmp "\" s)"
      "      g (jolt.host/image-read \"" tmp "\")]"
      "  (pr-str [(filter string? (seq s)) (= (filter string? (seq s)) (filter string? (seq g)))]))")
    "[(\"AaAa\" \"BBBB\" \"AaBB\") true]")

;; a format-8 image carries collection meta in the record itself: nested and
;; shared collections round-trip with their meta, and sharing survives.
(is "collection meta rides the record: value round-trip"
    (string-append
      "(let [v (with-meta [1 2] {:m 1})"
      "      m (with-meta {:a v} {:n 2})"
      "      _ (jolt.host/image-write! \"" tmp "\" {:v v :m m :l (with-meta (list 1) {:l 3}) :s (with-meta #{v} {:s 4}) :e (with-meta () {:e 5}) :z (doall (with-meta (lazy-seq [7]) {:z 6}))})"
      "      g (jolt.host/image-read \"" tmp "\")]"
      "  [(meta (:v g)) (meta (:m g)) (meta (:a (:m g))) (meta (:l g)) (meta (:s g)) (meta (:e g)) (meta (:z g))"
      "   (identical? (:v g) (:a (:m g))) (:z g) (meta (conj (:v g) 3))])")
    "[{:m 1} {:n 2} {:m 1} {:l 3} {:s 4} {:e 5} {:z 6} true (7) {:m 1}]")

;; a with-meta copy of a cell whose tail is still pending shares that tail
;; through the original (natives-meta.ss coll-with-meta): the copy's tail is a
;; `rest` descriptor over the original cell, so it dumps like any lazy cell and
;; forces once on either side of the image
(is "a with-meta copy of a cell with a pending tail dumps, restores, and forces once"
    (string-append
      "(let [s (seq (map inc (list 1 2 3)))"
      "      t (with-meta s {:m 1})"
      "      _ (jolt.host/image-write! \"" tmp "\" {:t t :s s})"
      "      g (jolt.host/image-read \"" tmp "\")]"
      "  [(meta (:t g)) (vec (:t g)) (vec (:s g)) (vec t) (vec s)])")
    "[{:m 1} [2 3 4] [2 3 4] [2 3 4] [2 3 4]]")

;; --- refs travel by value (format 3, jolt-867l.11): descriptor on dump,
;; re-mint on restore. Value, meta, shared identity, cycles, and STM liveness
;; all survive; the raw jolt-ref record never enters the fasl, so its layout
;; is no longer image-format surface.
(is "ref round-trip: value + meta + identity + cycle + dosync"
    (string-append
      "(let [r (ref 99 :meta {:tag :hot})"
      "      shared (ref [1 2])"
      "      cyc (ref nil)"
      "      _ (dosync (ref-set cyc {:self cyc}))"
      "      _ (jolt.host/image-write! \"" tmp "\" {:a r :b shared :c shared :cyc cyc})"
      "      g (jolt.host/image-read \"" tmp "\")]"
      "  [(deref (:a g)) (:tag (meta (:a g)))"
      "   (identical? (:b g) (:c g))"
      "   (identical? (:cyc g) (:self (deref (:cyc g))))"
      "   (do (dosync (ref-set (:a g) 100)) (deref (:a g)))])")
    "[99 :hot true true 100]")
;; format discipline: the new image writes header version 8 (3 added ref
;; descriptors, 4 added image-rekey, 5 the jrec hasheq slot, 6 the image-sync
;; marker, 7 the flat array-map record, 8 the collection meta slot), and its
;; bytes carry the descriptor rtd, never the live ref rtd
(define (bv-contains? bv s)
  (let* ((sb (string->utf8 s)) (m (bytevector-length sb)) (n (bytevector-length bv)))
    (let scan ((i 0))
      (cond ((fx>? (fx+ i m) n) #f)
            ((let cmp ((j 0))
               (or (fx=? j m)
                   (and (fx=? (bytevector-u8-ref bv (fx+ i j)) (bytevector-u8-ref sb j))
                        (cmp (fx+ j 1))))) #t)
            (else (scan (fx+ i 1)))))))
(ok "ref-carrying image is the current format with no raw jolt-ref rtd"
    (let ((port (open-file-input-port tmp)))
      (let* ((h (fasl-read port))
             (rest (get-bytevector-all port)))
        (close-port port)
        (and (fx=? jolt-image-format-version (vector-ref h 1))
             (bv-contains? rest "image-ref")
             (not (bv-contains? rest "jolt-ref-v2"))))))
;; an unknown format version refuses with a clean error naming both versions
(let ((vport (open-file-output-port tmp (file-options no-fail))))
  (fasl-write (vector 'jolt-image 99 (jolt-image-runtime-version) (sa-host-tag)) vport)
  (close-port vport))
(ok "future format version refuses cleanly"
    (call/cc (lambda (k)
      (with-exception-handler (lambda (e) (k #t))
        (lambda () (jolt-image-read tmp) #f)))))
(is "the refusal names the versions this build reads"
    (string-append "(try (jolt.host/image-read \"" tmp "\") :no-throw"
                   " (catch Exception e (re-find #\"reads versions [0-9]+ to [0-9]+\" (ex-message e))))")
    (string-append "reads versions 2 to " (number->string jolt-image-format-version)))

(cleanup!)
(when (file-exists? (string-append tmp ".txt")) (delete-file (string-append tmp ".txt")))

;; --- the API surface (jolt-hnlk) ----------------------------------------------
;; The handler READ side had no coverage at all: the existing handler test writes
;; and inspects the graph, and never restores through image-restore-handler. So
;; the restore-fn running, the first-accepting-wins order, and a restore-fn that
;; THROWS falling through to the next -- the contract register-handler!'s own
;; docstring states -- were unasserted.
(ev "(jolt.host/image-register-handler! (fn [x] (and (map? x) (:res2 x))) (fn [x] {:tag :second}) (fn [d] (if (= (:tag d) :second) {:restored :by-second} (throw (ex-info \"not mine\" {})))))")
;; registered LAST, so it is tried FIRST and must decline by throwing
(ev "(jolt.host/image-register-handler! (fn [x] (and (map? x) (:res2 x))) (fn [x] {:tag :second}) (fn [d] (throw (ex-info \"never mine\" {}))))")
(rtu "a handler's restore-fn runs" "{:r {:res2 true}}"
     "(:restored (:r $rt))"                                  ":by-second")

;; dump-world! takes an explicit namespace list, and {:unwritable :fail} restores
;; dump!'s strictness where the default stubs.
(ev "(in-ns 'apiworld) (def api-data {:a 1}) (in-ns 'user)")
(def-var! "apiworld" "api-port"
  (open-file-output-port (string-append tmp ".api-probe.txt") (file-options no-fail)))
(is "dump-world! of a named ns writes it"
    (string-append "(do (jolt.host/image-dump-world! \"" tmp "\" [\"apiworld\"]) "
                   " (jolt.host/image-restore-world! \"" tmp "\"))")
    "2")
;; NOT covered here: dump-world! {:unwritable :fail}. It walks whole namespaces,
;; and by this point in the file enough handlers and resolvers are registered that
;; the default stubs NOTHING -- so a row asserting ":fail refuses where the default
;; stubs" asserts nothing at all. Verified by hand instead (jolt-hnlk).

;; a resolver spec may be a KIND STRING rather than a predicate; only the
;; predicate form was covered. Asserted on the matcher directly, because
;; resolvers are global and registration order decides which one claims a stub.
(ok "a resolver spec given as a kind string matches that kind"
    (and (image-stub-resolver-match ":object"
           (jolt-hash-map (jolt-keyword "kind") ":object"))
         (not (image-stub-resolver-match ":port"
                (jolt-hash-map (jolt-keyword "kind") ":object")))))

;; --- throwables: their construction capture does not travel -----------------
;; A throwable records where it was constructed (rt.ss capture field: a
;; continuation and site pair). A continuation cannot be written and another
;; process's frames would name nothing, so an image writes a throwable without
;; it (format 9). A thrown and caught ex-info inside a value must dump and read
;; back with its class, message, data and cause.
(cleanup!)
(ev "(def thrown-held {:err (try (throw (ex-info \"t\" {:k 1} (IllegalStateException. \"root\"))) (catch Exception e e))})")
(ev (string-append "(jolt.host/image-write! \"" tmp "\" user/thrown-held)"))
(let ((g (jolt-image-read tmp)))
  (ok "a caught ex-info (with its capture) dumps and reads back"
      (let ((e (jolt-get g (keyword #f "err") jolt-nil)))
        (and (jolt-ex-info-record? e)
             (equal? "t" (jolt-ex-info-record-message e))
             (equal? "java.lang.IllegalStateException"
                     (jolt-ex-info-record-class-name (jolt-ex-info-record-cause e)))
             (not (jolt-ex-info-record-capture e))))))
(cleanup!)

;; The layout before the capture field (format <= 8): a throwable rides raw as the
;; v1 record, which restores through the legacy arm into a live throwable.
;; Fixture made by the 0.8.12-era build (format 8); permanent, like those above.
(ok "v0.8.12 ex-info fixture present" (file-exists? "test/chez/fixtures/image-v0.8.12-ex-info.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.8.12-ex-info.image")
(is "v0.8.12 fixture: imgexi9/plain" "imgexi9/plain" "7")
(is "v0.8.12 fixture: an ex-info's message, data and cause arrive"
    "[(ex-message imgexi9/boom) (ex-data imgexi9/boom) (ex-message (ex-cause imgexi9/boom)) (ex-data (ex-cause imgexi9/boom))]"
    "[boom {:k 1} inner {:j 2}]")
(is "v0.8.12 fixture: a caught one and a host throwable arrive typed"
    "[(ex-message imgexi9/caught) (.getMessage imgexi9/host) (instance? IllegalStateException imgexi9/host) (instance? clojure.lang.ExceptionInfo (:err imgexi9/held))]"
    "[caught ise true true]")
(is "v0.8.12 fixture: the restored throwable is live, not an inert record"
    "(try (throw imgexi9/boom) (catch clojure.lang.ExceptionInfo e (ex-data e)))"
    "{:k 1}")

;; A concat part-way through a collection travels as its pending lazy source,
;; whose arguments are image surface: the format 8 walk held (coll-seq outer-cell),
;; and the concat that holds only the remaining colls must not read that outer
;; cell as the rest (it would walk the current collection twice). Fixture made by
;; the 0.8.12-era build (format 8); permanent, like those above.
(ok "v0.8.12 concat fixture present" (file-exists? "test/chez/fixtures/image-v0.8.12-concat.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.8.12-concat.image")
(is "v0.8.12 fixture: imgcat8/plain" "imgcat8/plain" "7")
(is "v0.8.12 fixture: a half-walked mapcat and apply concat finish once"
    "[(vec imgcat8/walked) (vec imgcat8/outer-walked)]"
    "[[1 2 3 4 5 6] [1 2 3 4 5 6]]")

;; A channel travels raw, its mutex and condition as image-sync placeholders.
;; async-chan-v4 counts the threads waiting on it; the 0.8.12 layout (v3) has no
;; count and restores through the legacy arm, values, closed state and all.
;; Fixture made by v0.8.12 (format 8); permanent, like those above.
(ok "v0.8.12 channel fixture present" (file-exists? "test/chez/fixtures/image-v0.8.12-chan.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.8.12-chan.image")
(is "v0.8.12 fixture: imgchan8/plain" "imgchan8/plain" "7")
(is "v0.8.12 fixture: a buffered channel keeps its values, a closed one its last value"
    "(do (require 'clojure.core.async) [(clojure.core.async/<!! imgchan8/buffered) (clojure.core.async/<!! imgchan8/buffered) (clojure.core.async/<!! imgchan8/buffered) (clojure.core.async/<!! imgchan8/closed) (clojure.core.async/<!! imgchan8/closed)])"
    "[1 2 3 :last nil]")
(is "v0.8.12 fixture: the restored channel is live: a take waiting on it is woken by a put"
    "(let [f (future (clojure.core.async/<!! imgchan8/buffered))] (Thread/sleep 50) (clojure.core.async/>!! imgchan8/buffered 9) (deref f 2000 :timeout))"
    "9")

;; Format 10 wrote every condition as a 'condition placeholder; format 11 writes a
;; jolt-cv that way, which keeps its own waiters, and these restore as one. A
;; promise and an agent from the format-10 build must come back waitable: a
;; thread blocked on the unkept promise is woken by a deliver, and an agent's
;; await sees its action. Fixture made by v0.8.21 (format 10); permanent.
(ok "v0.8.21 condition fixture present" (file-exists? "test/chez/fixtures/image-v0.8.21-cv.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.8.21-cv.image")
(is "v0.8.21 fixture: imgcv10/plain" "imgcv10/plain" "7")
(is "v0.8.21 fixture: a thread waiting on a restored promise is woken by deliver"
    "(let [f (future (deref imgcv10/unkept 2000 :timeout))] (Thread/sleep 50) (deliver imgcv10/unkept :kept) (deref f 3000 :hung))"
    ":kept")
(is "v0.8.21 fixture: a kept promise keeps its value" "(deref imgcv10/kept)" "5")
(is "v0.8.21 fixture: a restored agent's await sees its action"
    "(do (send imgcv10/ag inc) (await-for 2000 imgcv10/ag) (deref imgcv10/ag))" "2")

;; A ReentrantLock carries a monitor, and the monitor's entry condition was the
;; one a format-10 image wrote as 'condition that format 11 did not make a jolt-cv,
;; so it restored as a jolt-cv where a raw condition was expected and the first
;; contended unlock raised. Fixture made by v0.8.21 (format 10); permanent.
(ok "v0.8.21 lock fixture present" (file-exists? "test/chez/fixtures/image-v0.8.21-lock.image"))
(jolt-image-restore-world! "test/chez/fixtures/image-v0.8.21-lock.image")
(is "v0.8.21 fixture: a restored ReentrantLock hands over under contention"
    "(let [lk imglock10/lk] (.lock lk) (let [f (future (.lock lk) (.unlock lk) :got-it)] (Thread/sleep 50) (.unlock lk) (deref f 3000 :hung)))"
    ":got-it")

;; Before #1313 every StringBuilder, atom, reify, ... hashed to one constant, so
;; a value image written then filed identity-keyed entries under it. The restore
;; walk rebuilds any map or set keyed by such a value, or a lookup by the new
;; per-object hash misses. Fixture made by v0.8.21 (format 10); permanent.
(ok "v0.8.21 identity-hash fixture present" (file-exists? "test/chez/fixtures/image-v0.8.21-idhash.image"))
(is "v0.8.21 fixture: a StringBuilder-keyed set and an atom-keyed map find every key"
    (string-append "(let [m (jolt.host/image-read \"test/chez/fixtures/image-v0.8.21-idhash.image\")]"
                   " [(count (filter (fn [s] (contains? (:sb-set m) s)) (:sbs m)))"
                   "  (count (filter (fn [a] (= @a (get (:at-map m) a))) (:ats m)))"
                   "  (= \"sb0\" (str (first (:sbs m))))])")
    "[40 40 true]")

;; Format 15 gives a defrecord/deftype instance a meta slot (values.ss jrec),
;; so its metadata rides in the record instead of the sidecar. A format-14 image
;; carries chez-jrec-v5 records (desc ext hasheq fields...) with their meta in
;; the sidecar: the legacy arm re-mints each into the current family, skipping
;; the hasheq cache, and the sidecar entry lands in the new slot. Plain, spilled
;; (9 fields), ext-carrying, shared, nested, meta-less and deftype instances.
;; Fixture made by the #1713 build before the slot (format 14); permanent.
(ok "v0.8.27 record-meta fixture present" (file-exists? "test/chez/fixtures/image-v0.8.27-record-meta.image"))
(is "v0.8.27 fixture: every record's meta arrives in its slot, values and sharing intact"
    (string-append "(let [g (jolt.host/image-read \"test/chez/fixtures/image-v0.8.27-record-meta.image\")]"
                   " [(meta (:r g)) (meta (:plain g)) (meta (:spill g)) (meta (:ext g)) (:z (:ext g))"
                   "  (mapv meta (:shared g)) (identical? (first (:shared g)) (second (:shared g)))"
                   "  (meta (:nested g)) (meta (first (:nested g))) (identical? (:r g) (first (:nested g)))"
                   "  (meta (:dt g)) (:i (:spill g)) (:a (:r g)) (meta (assoc (:r g) :a 0))])")
    "[{:m :rec} nil {:m :spill} {:m :ext} 9 [{:m :shared} {:m :shared}] true {:m :vec} {:m :rec} true {:m :dt} 9 1 {:m :rec}]")
;; ...and a format-15 image carries it in the record: the same shapes round-trip.
(ev "(defrecord ImgRM [a b])")
(ev "(defrecord ImgRS [a b c d e f g h i])")
(is "record meta rides the record: value round-trip"
    (string-append
      "(let [r (with-meta (->ImgRM 1 2) {:m :rec})"
      "      _ (jolt.host/image-write! \"" tmp "\" {:r r :plain (->ImgRM 5 6) :spill (with-meta (->ImgRS 1 2 3 4 5 6 7 8 9) {:m :spill})"
      "                                         :ext (with-meta (assoc (->ImgRM 7 8) :z 9) {:m :ext}) :shared [r r]})"
      "      g (jolt.host/image-read \"" tmp "\")]"
      "  [(meta (:r g)) (meta (:plain g)) (meta (:spill g)) (meta (:ext g)) (:z (:ext g))"
      "   (identical? (:r g) (first (:shared g))) (mapv meta (:shared g)) (= (:r g) r)])")
    "[{:m :rec} nil {:m :spill} {:m :ext} 9 true [{:m :rec} {:m :rec}] true]")
;; A type wider than eight fields kept them in chez-jrecsp-v3's value vector
;; through format 18, and its meta in the record's own slot; format 19 keeps them
;; inline. Fixture written by the released v0.8.34 binary (ns imgspill: S9 with
;; meta, shared twice; S21 with an extension key; a 10-field deftype); permanent.
(ok "v0.8.34 spill fixture present" (file-exists? "test/chez/fixtures/image-v0.8.34-spill.image"))
(is "v0.8.34 fixture: spilled records restore inline, meta and sharing intact"
    (string-append "(let [g (jolt.host/image-read \"test/chez/fixtures/image-v0.8.34-spill.image\")]"
                   " [(meta (:s9 g)) (:i (:s9 g)) (:a (:s9 g)) (:u (:s21 g)) (:z (:s21 g)) (count (:s21 g))"
                   "  (identical? (:s9 g) (first (:shared g))) (:i (assoc (:s9 g) :a 0)) (.-j (:dt g))"
                   "  (= (:s9 g) (second (:shared g))) (meta (assoc (:s9 g) :b 0))])")
    "[{:m :s9} 9 1 20 99 22 true 9 10 true {:m :s9}]")
;; A delay or a future that failed was saved with the condition its throw raised, whose
;; record type was a new one in every build, through v0.8.37. Fixture written by that
;; release: a delay not yet run, two realized, two failed, a failed future and a finished
;; one, with one vector shared between three of them; permanent.
(ok "v0.8.37 delay fixture present" (file-exists? "test/chez/fixtures/image-v0.8.37-delay.image"))
(is "v0.8.37 fixture: what a delay or future failed with comes back as the throwable"
    (string-append "(let [g (jolt.host/image-read \"test/chez/fixtures/image-v0.8.37-delay.image\")"
                   "      seen (fn [x] (try @x (catch Throwable e (let [e (if (ex-data e) e (or (ex-cause e) e))]"
                   "                                                [(.getSimpleName (class e)) (ex-data e)]))))]"
                   "  [(realized? (:todo g)) (seen (:todo g)) (seen (:todo g))"
                   "   (mapv #(when (realized? (g %)) (seen (g %))) [:done :nil :bad :fault :future :ok])"
                   "   (identical? (:a @(:done g)) (peek @(:todo g)))])")
    (string-append "[false [:ran 1 [0 1]] [:ran 1 [0 1]] [{:a [0 1]} nil [ExceptionInfo {:x 1}]"
                   " [ArithmeticException nil] [ExceptionInfo {:x 2}] [0 1]] true]"))
(ev "(defrecord ImgW9 [a b c d e f g h i])")
(ev "(defrecord ImgW33 [f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22 f23 f24 f25 f26 f27 f28 f29 f30 f31 f32])")
(is "wide records round-trip inline (format 19), past the fixed-arity bound too"
    (string-append
      "(let [w (with-meta (->ImgW9 1 2 3 4 5 6 7 8 9) {:m :w9})"
      "      v (assoc (apply ->ImgW33 (range 33)) :z 1)"
      "      _ (jolt.host/image-write! \"" tmp "\" {:w w :v v :shared [w w]})"
      "      g (jolt.host/image-read \"" tmp "\")]"
      "  [(meta (:w g)) (= (:w g) w) (:i (:w g)) (= (:v g) v) (:f32 (:v g)) (:z (:v g))"
      "   (identical? (:w g) (first (:shared g))) (= (hash (:v g)) (hash v))])")
    "[{:m :w9} true 9 true 32 1 true true]")
;; Format 19 fixture, written by this format's own build (ns imgwide: W9 with
;; meta, shared twice; W24 with an extension key; W33 past the fixed-arity
;; bound; a 12-field deftype); permanent. A later change to the wide layout
;; that keeps the chez-jrecw<N>-v1 uids fails to read it: the gate process
;; already made those types, and fasl refuses a different type under a uid.
(ok "format 19 wide fixture present" (file-exists? "test/chez/fixtures/image-format19-wide.image"))
(is "format 19 fixture: wide records and types restore inline"
    (string-append "(let [g (jolt.host/image-read \"test/chez/fixtures/image-format19-wide.image\")]"
                   " [(meta (:w9 g)) (:i (:w9 g)) (identical? (:w9 g) (first (:shared g))) (:i (assoc (:w9 g) :a 0))"
                   "  (:x (:w24 g)) (:z (:w24 g)) (count (:w24 g)) (:f32 (:w33 g)) (count (:w33 g))"
                   "  (hash (:w24 g)) (hash (:w33 g)) (hash (:w9 g)) (.-l (:t12 g))"
                   "  (pr-str (:w9 g))])")
    "[{:m :w9} 9 true 9 23 1 25 32 33 858827425 -1545979265 736024035 11 #imgwide.W9{:a 1, :b 2, :c 3, :d 4, :e 5, :f 6, :g 7, :h 8, :i 9}]")
;; ...and in a process that never made those record types. Reading the image
;; makes each chez-jrecw<N>-v1 type from the fasl; a defrecord run afterwards
;; asks for the same uid and must get a type its restored instances belong to.
;; The probe defines the 24-field type BEFORE reading (the type exists, the fasl
;; must match it) and the others AFTER (the fasl made it, the defrecord must
;; match that), then compares restored instances against fresh ones.
(ev "(defrecord ImgFW9 [a b c d e f g h i])")
(ev "(defrecord ImgFW24 [a b c d e f g h i j k l m n o p q r s t u v w x])")
(ev "(defrecord ImgFW33 [f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22 f23 f24 f25 f26 f27 f28 f29 f30 f31 f32])")
(ev "(deftype ImgFT12 [a b c d e f g h i j k l])")
(let* ((img (string-append tmp ".fresh"))
       (probe (string-append tmp ".fresh-probe.ss"))
       (out (string-append tmp ".fresh-out.txt"))
       (chez-bin (or (getenv "JOLT_CHEZ") "chez"))
       (w24-hash
         (ev (string-append
               "(let [w9 (with-meta (->ImgFW9 1 2 3 4 5 6 7 8 9) {:m :w9})"
               "      w24 (assoc (apply ->ImgFW24 (range 24)) :z 1)]"
               "  (jolt.host/image-write! \"" img "\" {:w9 w9 :w24 w24 :w33 (apply ->ImgFW33 (range 33))"
               "                                       :t12 (ImgFT12. 0 1 2 3 4 5 6 7 8 9 10 11) :shared [w9 w9]})"
               "  (hash w24))"))))
  (call-with-output-file probe
    (lambda (p)
      (for-each (lambda (form) (write form p) (newline p))
        `((import (chezscheme))
          (load "host/chez/gate-boot.ss")
          (define (ev s) (jolt-final-str (jolt-compile-eval (string-append "(do " s ")") "user")))
          (ev "(defrecord ImgFW24 [a b c d e f g h i j k l m n o p q r s t u v w x])")
          (display
            (ev ,(string-append
                   "(def g (jolt.host/image-read \"" img "\"))"
                   "[(record? (:w9 g)) (:i (:w9 g)) (meta (:w9 g)) (identical? (:w9 g) (first (:shared g)))"
                   " (:i (assoc (:w9 g) :a 0)) (:f32 (:w33 g)) (count (:w33 g))"
                   " (= (:w24 g) (assoc (apply ->ImgFW24 (range 24)) :z 1)) (instance? ImgFW24 (:w24 g))"
                   " (= (hash (:w24 g)) " w24-hash ") (:x (assoc (:w24 g) :a 9))]")))
          (newline)
          (ev "(defrecord ImgFW9 [a b c d e f g h i])")
          (ev "(defrecord ImgFW33 [f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22 f23 f24 f25 f26 f27 f28 f29 f30 f31 f32])")
          (ev "(deftype ImgFT12 [a b c d e f g h i j k l])")
          (display
            (ev ,(string-append
                   "[(= (:w9 g) (->ImgFW9 1 2 3 4 5 6 7 8 9)) (= (->ImgFW9 1 2 3 4 5 6 7 8 9) (:w9 g))"
                   " (instance? ImgFW9 (:w9 g)) (= (:w33 g) (apply ->ImgFW33 (range 33)))"
                   " (= (hash (:w33 g)) (hash (apply ->ImgFW33 (range 33)))) (instance? ImgFW33 (:w33 g))"
                   " (.-l ^ImgFT12 (:t12 g)) (instance? ImgFT12 (:t12 g)) (.-l (ImgFT12. 0 1 2 3 4 5 6 7 8 9 10 11))"
                   " (pr-str (->ImgFW9 1 2 3 4 5 6 7 8 9))]")))
          (newline))))
    'replace)
  (let* ((rc (system (string-append chez-bin " --script " probe " > " out " 2>&1")))
         (got (read-file-string out))
         (pass (and (fx=? rc 0)
                    (string=? got
                              (string-append
                                "[true 9 {:m :w9} true 9 32 33 true true true 23]\n"
                                "[true true true true true true 11 true 11 #user.ImgFW9{:a 1, :b 2, :c 3, :d 4, :e 5, :f 6, :g 7, :h 8, :i 9}]\n")))))
    (ok "fresh process: wide records restore, then match types defined before and after the read" pass)
    (unless pass (printf "  fresh-process probe rc ~a:\n~a" rc got))
    (for-each (lambda (f) (when (file-exists? f) (delete-file f))) (list img probe out))))

(ev "(def img-a (atom 1))")
(ev "(defn img-nat [n] (lazy-seq (cons n (img-nat (inc n)))))")
(rtu "a closure over a local"  "(let [k (deref (atom 5))] (fn [x] (+ x k)))" "($rt 1)" "6")
(rtu "an unforced delay"       "(delay (+ 1 2))" "[(realized? $rt) @$rt]" "[false 3]")
(rtu "an unrealized lazy-seq"  "(img-nat 0)" "(vec (take 3 $rt))" "[0 1 2]")
(rtu "closures sharing an atom stay shared"
     "(let [a (atom 1)] {:f1 (fn [] (swap! a inc)) :f2 (fn [] @a) :a a})"
     "(do ((:f1 $rt)) [((:f2 $rt)) @(:a $rt)])" "[2 2]")

;; --- legacy chez-juuid-v1 restore (format <= 17 -> 18) -------------------------
;; Pre-format-18 images wrote UUIDs as raw chez-juuid-v1 records carrying only
;; their 36-char string field. Restore converts them to live chez-juuid-v2
;; records (standalone, as map keys, and as set members).
(let* ((v1-rtd (make-record-type-descriptor 'juuid #f 'chez-juuid-v1 #f #f '#((immutable s))))
       (v1-ctor (record-constructor (make-record-constructor-descriptor v1-rtd #f #f)))
       (u1-str "b6883c0a-0342-4007-9966-bc2dfa6b109e")
       (u2-str "00000000-0000-0000-0000-000000000001")
       (u1-v1 (v1-ctor u1-str))
       (u2-v1 (v1-ctor u2-str))
       (payload (jolt-vector
                  u1-v1
                  (jolt-array-map u1-v1 10 u2-v1 20)
                  (jolt-hash-map u1-v1 10 u2-v1 20)
                  (jolt-hash-set u1-v1 u2-v1)))
       (v1-tmp (string-append tmp ".juuid-v1")))
  (let ((port (open-file-output-port v1-tmp (file-options no-fail))))
    (fasl-write (vector 'jolt-image 17 (jolt-image-runtime-version) (sa-host-tag)) port)
    (fasl-write '() port)
    (fasl-write (vector payload '() '()) port)
    (close-port port))
  (let ((restored (jolt-image-read v1-tmp)))
    (delete-file v1-tmp)
    (def-var! "user" "legacy-juuid-res" restored)
    (is "legacy chez-juuid-v1 restores as live juuid (value, array-map/hash-map key, set member)"
        (string-append
          "(let [[u am hm hs] legacy-juuid-res"
          "      k1 (parse-uuid \"" u1-str "\")"
          "      k2 (parse-uuid \"" u2-str "\")]"
          "  [(uuid? u) (= u k1) (= (str u) \"" u1-str "\")"
          "   (= (.getMostSignificantBits u) (.getMostSignificantBits k1))"
          "   (= (.getLeastSignificantBits u) (.getLeastSignificantBits k1))"
          "   (get am k1) (get am k2) (get hm k1) (get hm k2)"
          "   (contains? hs k1) (contains? hs k2)])")
        "[true true true true true 10 20 10 20 true true]")))

;; a Calendar and a SimpleDateFormat as 0.8.35 laid them out
(let ((zone (timezone-of "UTC")))
  (cleanup!)
  (def-var! "user" "legacy-dates"
    (jolt-vector (make-jhost "calendar" (vector 5 #f zone))
                 (make-jhost "calendar" (vector #f (vector 2024 0 32 10 11 12 5) zone))
                 (make-jhost "sdf" (vector "yyyy-MM-dd HH:mm" #f zone))))
  (ev (string-append "(jolt.host/image-write! \"" tmp "\" legacy-dates)"))
  (ok "older Calendar and SimpleDateFormat layouts restore"
    (equal? (ev (string-append
                  "(let [[a b f] (jolt.host/image-read \"" tmp "\")]"
                  "  (.add a java.util.Calendar/DATE 1)"
                  "  (pr-str [(.getTimeInMillis a) (.getTimeInMillis b) (.format f (.getTime b)) (.getTime (.parse f \"1970-01-01 00:01\"))]))"))
            "[86400005 1706782272005 \"2024-02-01 10:11\" 60000]")))

(printf "~a/~a state-image assertions passed\n" (- total fails) total)
(when (> fails 0) (exit 1))
