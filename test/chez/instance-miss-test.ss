;; instance? misses on the runtime's own values, once a library has registered an
;; instance check (#2175).
;;   chez --script test/chez/instance-miss-test.ss
;; A library's check (__register-instance-check!) is live code, so instance?
;; never caches past it. It used to be asked about every value, so once
;; jolt.socket (or jolt.time, or core.async) loaded, every miss on a number, a
;; string or a map paid a call into library code: ~0.4 us and 32 B, where the
;; site cache answers in ~10 ns. A library can't make one of the runtime's own
;; numbers, strings, characters, collections, seqs, arrays or a bare Object an
;; instance of a class it defines (no library class arm may claim one either),
;; so none of those is handed to a library check, and the site caches their
;; answers again. Keywords and symbols still are: the seam lets a library claim
;; one, and a unit row (uis2.Thing) does. Arrays
;; and a bare Object also had no per-kind key, so each miss on one walked every
;; arm and the taxonomy: 0.65-0.94 us and 128 B.
;;
;; Allocation is deterministic, so the cost is pinned in bytes; whether the
;; library check is asked is pinned by counting its calls.

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred) (set! total (+ total 1)) (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (evv s) (jolt-compile-eval (string-append "(do " s ")") "user"))
(define (ev s) (jolt-final-str (evv s)))
(define (is name s expect)
  (let ((got (ev s)))
    (ok (string-append name " => " expect " (got " got ")") (string=? got expect))))

;; Reify sites with the same interfaces still have different generated classes.
;; Exercise both directions of the call-site cache, across fresh instances.
(evv "(defn make-a [] (reify Runnable (run [_] nil)))
      (defn make-b [] (reify Runnable (run [_] nil)))
      (def atype (class (make-a)))
      (defn is-a? [v] (instance? atype v))")
(is "a reify's generated class distinguishes sites with identical interfaces"
    "[(is-a? (make-b)) (is-a? (make-a)) (is-a? (make-a)) (is-a? (make-b))]"
    "[false true true false]")

;; Warm one site before registration, then verify that its cached answer for
;; keywords does not survive registration or apply to different keywords.
(define token-site (jolt-instance-site-make))
(define thing-class (jolt-symbol #f "gate.Thing"))
(define token (keyword "gate" "token"))
(define other-token (keyword "gate" "other"))
(ok "site caches kinds before library registration"
    (and (not (jolt-instance-site token-site thing-class 0))
         (not (jolt-instance-site token-site thing-class token))))

;; A library check that counts the values it is asked about and claims a token
;; and tables tagged :gate/thing.
(evv "(def asked (atom 0))
      (clojure.core/__register-instance-check!
        (fn [cn v]
          (swap! asked inc)
          (when (and (= cn \"gate.Thing\")
                     (or (identical? v :gate/token)
                         (= :gate/thing (jolt.host/ref-get v :jolt/type))))
            true)))
      (def thing (jolt.host/tagged-table :gate/thing))
      (def o (Object.)) (def ba (byte-array 1)) (def la (long-array 1)) (def oa (object-array 1))
      (def m {:a 1})
      (defn miss-long [] (instance? String 1))
      (defn miss-map [] (instance? String m))
      (defn miss-file [] (instance? java.io.File \"x\"))
      (defn miss-object [] (instance? String o))
      (defn miss-bytes [] (instance? String ba))
      (defn miss-longs [] (instance? String la))
      (defn hit-string [] (instance? String \"x\"))
      (def gs \"x\")
      (defn hit-string-var [] (instance? String gs))
      (defn hit-array-serializable [] (instance? java.io.Serializable ba))
      (defn hit-array-cloneable [] (instance? Cloneable la))
      (defn hit-array-object [] (instance? Object ba))
      (defn hit-string-object [] (instance? Object gs))
      (defn mixed-iobj? [x] (instance? clojure.lang.IObj x))
      (def bac (class ba))
      (defn isa-array-serializable [] (isa? bac java.io.Serializable))
      (defn array-superclass [] (.getSuperclass bac))
      (def big (long-array 1000000)) (def small (long-array 4))
      (def big-seq (seq big)) (def small-seq (seq small))
      (defn count-array [] (count big))
      (defn count-array-seq [] (count big-seq))")
(ok "registration invalidates the cached answer and keeps token checks live"
    (and (jolt-instance-site token-site thing-class token)
         (not (jolt-instance-site token-site thing-class other-token))
         (not (jolt-instance-site token-site thing-class 0))
         (jolt-instance-site token-site thing-class token)))

;; --- the library check still answers for what it models ----------------------
(define (ask tn v) (instance-check (jolt-symbol #f tn) v))
(ok "the library check claims its own table" (eq? #t (ask "gate.Thing" (evv "thing"))))
(ok "...and is asked about it" (> (evv "@asked") 0))

;; --- ...and is never asked about the runtime's own values ---------------------
(evv "(reset! asked 0)")
(for-each
  (lambda (v)
    (ask "gate.Thing" v) (ask "java.lang.String" v) (ask "java.io.Serializable" v))
  (list 1 1.5 "s" #\a (evv "m") (evv "[1]") (evv "#{1}") (evv "(list 1)")
        (evv "(map inc [1])") jolt-nil #t (evv "o") (evv "ba") (evv "la") (evv "oa")
        (evv "(into-array String [\"a\"])")))
(is "no library check is asked about a scalar, collection, seq, array or Object" "@asked" "0")
;; ...but it is about a keyword or a symbol, which the seam lets a library claim
(ask "gate.Thing" (keyword #f "k")) (ask "gate.Thing" (jolt-symbol #f "s"))
(is "a library check is still asked about a keyword and a symbol" "@asked" "2")

(evv "(def marked (atom (make-a)))
      (defn marked? [x] (instance? gate.Marked x))
      (clojure.core/__register-instance-check!
        (fn [cn v] (when (= cn \"gate.Marked\") (identical? @marked v))))")
(is "a cached reify class miss still asks a live library check about each instance"
    "(let [a @marked b (make-a)]
       [(marked? a) (marked? b) (do (reset! marked b) (marked? a)) (marked? b)])"
    "[true false false true]")

(let* ((r (evv "(make-a)"))
       (cls (reify-class-name r))
       (super "gate.NewSuper"))
  (ok "the reify class is not yet a subclass" (not (reify-class-isa? r super)))
  (jch-register-supers! cls (list super))
  (ok "a graph update invalidates an earlier reify class miss" (reify-class-isa? r super)))

;; --- answers unchanged -------------------------------------------------------
(is "misses still miss" "[(miss-long) (miss-map) (miss-file) (miss-object) (miss-bytes) (miss-longs)]"
    "[false false false false false false]")
(is "hits still hit" "[(hit-string) (instance? Object o) (instance? Object ba) (instance? java.util.Map m) (instance? clojure.lang.Counted m)]"
    "[true true true true true]")
(is "one site returns the right answer across mixed kinds"
    "(mapv mixed-iobj? [0 [1] (list 2) \"s\" {:a 1} 3])"
    "[false true true false true false]")
(is "map entries, subvectors and vectors keep distinct class keys"
    "(mapv #(instance? clojure.lang.MapEntry %)
           [[1 2] (find {:a 1} :a) (subvec [1 2 3] 0 2) [3 4]])"
    "[false true false false]")
;; more kinds than a site holds: the ones past the cap answer from the memo, and
;; the ones cached first keep their answers
(is "a site past its kind limit still answers every kind"
    "(let [xs [0 [1] (list 2) \"s\" {:a 1} #{1} :k 'sym 1.5 \\c nil true (first {:a 1}) (subvec [1 2 3] 1) (lazy-seq [1]) 1/2]
           once (mapv mixed-iobj? xs)]
       [once (= once (mapv mixed-iobj? xs) (mapv mixed-iobj? xs)) (= once (mapv mixed-iobj? (rseq (vec (rseq xs)))))])"
    "[[false true true false true true false true false false false false false true true false] true true]")
;; --- arrays are Cloneable and Serializable, as on the JVM (JLS 10.8) -----------
(is "every array kind is a Serializable, a Cloneable and an Object"
    "(let [as [ba la oa (short-array 1) (int-array 1) (float-array 1) (double-array 1) (char-array 1) (boolean-array 1) (into-array String [\"a\"]) (make-array Long/TYPE 1 1)]] [(every? #(instance? java.io.Serializable %) as) (every? #(instance? Cloneable %) as) (every? #(isa? (class %) java.io.Serializable) as)])"
    "[true true true]")
(is "an array class extends Object and implements Cloneable and Serializable"
    "(pr-str [(.getName (.getSuperclass (class ba))) (mapv #(.getName %) (.getInterfaces (class la))) (count (supers (class oa)))])"
    "[\"java.lang.Object\" [\"java.lang.Cloneable\" \"java.io.Serializable\"] 3]")
(is "...and still none of the collection interfaces"
    "[(instance? java.util.List oa) (instance? clojure.lang.Counted la) (instance? java.lang.Iterable ba)]"
    "[false false false]")

(ok "a primitive array and a bare Object have a per-kind key"
    (and (instance-kind-key (evv "ba")) (instance-kind-key (evv "la"))
         (instance-kind-key (evv "oa")) (instance-kind-key (evv "o"))))
(ok "a reference array of another component has none (its kind is a string)"
    (not (instance-kind-key (evv "(into-array String [\"a\"])"))))
(ok "the memo agrees with the walk on arrays and Object"
    (for-all (lambda (v)
               (for-all (lambda (tn)
                          (let ((ts (jolt-symbol #f tn)))
                            (eq? (and (instance-check ts v) #t) (and (instance-check-walk ts v) #t))))
                        '("java.lang.String" "java.lang.Object" "Object" "java.io.Serializable"
                          "Cloneable" "java.lang.Cloneable" "clojure.lang.IFn" "java.util.Map"
                          "clojure.lang.Counted" "gate.Thing")))
             (list (evv "o") (evv "ba") (evv "la") (evv "oa") (evv "(into-array String [\"a\"])"))))
(ok "a library class arm may not claim an array or a bare Object"
    (string=? (ev "(try (clojure.core/__register-class! (fn [x] (jolt.host/array-value? x)) (fn [_] \"gate.Arr\") (fn [_] [\"gate.Arr\"])) :registered (catch Exception e :refused))") ":refused"))

;; --- the cost: a miss allocates nothing --------------------------------------
;; the minimum of a few samples, so a collection or a tier-up landing in one
;; sample can't fail the row
(define (bytes-of thunk)
  (thunk)
  (let loop ((k 0) (best #f))
    (if (fx= k 5)
        best
        (let ((b0 (sstats-bytes (statistics))))
          (do ((i 0 (fx+ i 1))) ((fx= i 1000)) (thunk))
          (let ((b (quotient (- (sstats-bytes (statistics)) b0) 1000)))
            (loop (fx+ k 1) (if best (min best b) b)))))))
(let ((r (evv "(make-a)")))
  (ok "a warm reify class miss does not allocate"
      (= 0 (bytes-of (lambda () (reify-class-isa? r "gate.Missing"))))))
(for-each
  (lambda (name)
    (let* ((f (evv name)) (b (bytes-of (lambda () (jolt-invoke f)))))
      (printf "  ~a: ~a bytes per call\n" name b)
      (ok (string-append name " allocates nothing with a library check registered") (= b 0))))
;; a literal operand is the same object every call: (instance? String "x") costs
;; what the hit on a var-held string does. The issue's probe read it at 0.15 us
;; and 52 B only because it was the probe's FIRST row, whose measuring loop ran
;; its first 10000 iterations on Tier-0 before OSR (any first row does).
  '("miss-long" "miss-map" "miss-file" "miss-object" "miss-bytes" "miss-longs" "hit-string"
    "hit-string-var" "hit-array-serializable" "hit-array-cloneable" "hit-array-object"
    "hit-string-object" "isa-array-serializable" "array-superclass" "count-array" "count-array-seq"))

(let* ((f (evv "mixed-iobj?"))
       (xs (list 0 (evv "[1]") (evv "(list 2)") "s" (evv "{:a 1}")))
       (b (bytes-of (lambda ()
                      (do ((rest xs (cdr rest))) ((null? rest))
                        (jolt-invoke1 f (car rest)))))))
  (printf "  mixed-iobj?: ~a bytes per batch of five kinds\n" b)
  (ok "alternating between five cached kinds allocates nothing" (= b 0)))

;; --- an array's class facts are constants -------------------------------------
;; an array hit is answered at the site, as a String's is: no class name is
;; built and no class graph walked per call, so the two cost the same (the
;; fastpathratio array-instance-hit row holds the ratio in a built binary)
(define (ns-per-call thunk n)
  (thunk)
  (let loop ((k 0) (best #f))
    (if (fx= k 5)
        best
        (let ((t0 (real-time)))
          (do ((i 0 (fx+ i 1))) ((fx= i n)) (thunk))
          (let ((t (/ (* 1e6 (- (real-time) t0)) n)))
            (loop (fx+ k 1) (if best (min best t) t)))))))
(ok "supers, getInterfaces and getSuperclass of an array class are worked out once"
    (string=? (ev "(pr-str [(identical? (.getSuperclass bac) (.getSuperclass (class (object-array 1))))
                           (identical? (jolt.host/class-supers bac) (jolt.host/class-supers (class la)))
                           (vec (.getInterfaces bac))
                           (identical? (.getInterfaces bac) (.getInterfaces bac))])")
              "[true true [java.lang.Cloneable java.io.Serializable] false]"))
;; count is O(1) on an array and on a seq over one: a million elements count in
;; the time four do
(let ((c (evv "(fn [a] (count a))")) (big (evv "big")) (small (evv "small"))
      (bs (evv "big-seq")) (ss (evv "small-seq")))
  (ok "(count big-array) is O(1)"
      (< (ns-per-call (lambda () (jolt-invoke c big)) 20000)
         (* 3 (+ 20 (ns-per-call (lambda () (jolt-invoke c small)) 20000)))))
  (ok "(count (seq big-array)) is O(1)"
      (< (ns-per-call (lambda () (jolt-invoke c bs)) 20000)
         (* 3 (+ 20 (ns-per-call (lambda () (jolt-invoke c ss)) 20000)))))
  (ok "an array's seq is a counted cell" (cseqn? (evv "big-seq"))))

(printf "instance-miss-test: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))
