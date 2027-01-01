;; run-emit-stable.ss — a form compiles to the same text whatever ran before it.
;;
;; Each top-level form compiles inside a name frame seeded from the form
;; (converters.ss make-jolt-name-frame, compile-eval.ss jolt-form-name-base), so the
;; labels, generated names and gensyms in its emitted text do not depend on how
;; many names the process minted first. A compile cache keyed on that text
;; depends on it. This gate pins:
;;   1. each corpus form emits byte-identical text in two different orders, with
;;      runtime gensyms and other compiles in between, traced and untraced;
;;   2. the same holds when two threads emit the corpus at once;
;;   3. a form whose read mints names (#(), `x#) reads again to the same names;
;;   4. two equal macro calls that def a gensym in one load still make two vars,
;;      and a reload of the same text mints the same names again;
;;   5. a runtime (gensym) keeps drawing from the process counter;
;;   6. a top-level macro that expands to a (do ...) (defrecord) mints the same
;;      names on every load: its expansion runs in a frame of its own;
;;   7. a small defn a guarded splice may copy carries the same token on its
;;      second load (the salt is a digest of its body, not a per-compile nonce);
;;   8. the same forms emit the same text at another line: positions are
;;      relative to the unit's own line, which the load supplies (traced and
;;      untraced), and still come out absolute (var :line, a trace's line).
;;
;;   chez --script host/chez/run-emit-stable.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")

(define fails 0)
(define checks 0)
(define (check! label ok . detail)
  (set! checks (+ checks 1))
  (unless ok
    (set! fails (+ fails 1))
    (printf "  FAIL ~a~a\n" label (if (null? detail) "" (format ": ~s" (car detail))))))

(jolt-compile-eval "(ns es.t (:require [clojure.string :as str]))" "user")
(jolt-compile-eval "(defprotocol Pr (pm [x]))" "es.t")
(jolt-compile-eval "(defmacro sq [x] `(let [y# ~x] (* y# y#)))" "es.t")

(define corpus
  '("(defn f1 [x] (let [m {:a x :b 1} v (mapv inc [x 1])] (if (> (:a m) 1) (str/join \",\" v) (reduce + (:b m) v))))"
    "(defn g [xs] (letfn [(h [y] (inc y))] (map (fn [z] (h z)) xs)))"
    "(defrecord P [a b] Pr (pm [_] a))"
    "(deftype T [^:volatile-mutable c] Pr (pm [_] (set! c (inc c))))"
    "(defn r [] (reify Object (toString [_] \"x\")))"
    "(def k (atom {:x 1}))"
    "(defn lp [n] (loop [i 0 acc []] (if (< i n) (recur (inc i) (conj acc #(+ % i))) acc)))"
    "(defn tc [f] (try (f) (catch Exception e (ex-message e)) (finally (println 1))))"
    "(defmacro mm [x] `(let [y# ~x] (* y# y#)))"
    "(defn um [z] (sq (inc z)))"
    "(defn dd [{:keys [a b] :or {a 1}} & [c]] [a b c])"
    "(defmethod print-method P [x w] (.write w \"P\"))"
    "(defn fq [s] (case s :a 1 \"b\" 2 (3 4) 3 :default))"
    "(defn ds [x] (doseq [i (range x) :when (odd? i)] (println i)) (for [a [1 2] b [3 4]] (* a b)))"
    "(defn fl [^double a ^double b] (+ (* a a) b))"
    "(def vv (with-meta [1 2 3] {:m 1}))"
    "(defn cd [x] (cond-> x (pos? x) inc (neg? x) dec))"
    "(def af (fn named [n] (if (zero? n) 0 (named (dec n)))))"
    "(swap! k assoc :y (fn [] 2))"
    "(defn gs [] (let [s (gensym)] [s #(vector % %2)]))"))

;; define everything once, so each form resolves when emitted alone
(for-each (lambda (s) (jolt-compile-eval s "es.t")) corpus)

;; read the way a load does (jolt-read-stable), then emit through the framed seam
(define (emit-src src)
  (let-values (((form j) (jolt-read-stable src 0 "es.t"
                                         (lambda () (values (jolt-ce-read src) (string-length src))))))
    (jolt-analyze-emit-form form "es.t")))

(define (emit-all srcs) (map (lambda (s) (cons s (emit-src s))) srcs))

(define (compare! label a b)
  (for-each (lambda (pa)
              (let ((pb (assoc (car pa) b)))
                (check! (format "~a: ~a" label (substring (car pa) 0 (min 40 (string-length (car pa)))))
                        (and pb (string=? (cdr pa) (cdr pb))))))
            a))

(define (orders! trace?)
  ((var-deref "jolt.backend-scheme" "set-trace-frames!") trace?)
  (let* ((a (emit-all corpus))
         (_ (begin (jolt-compile-eval "(dotimes [_ 50] (gensym))" "es.t")
                   (emit-src "(defn noise [] #(list % `x#))")))
         (b (emit-all (reverse corpus))))
    (compare! (if trace? "1. order, traced" "1. order") a b)
    a))

(define base (orders! #f))
(orders! #t)
((var-deref "jolt.backend-scheme" "set-trace-frames!") #f)

;; 2. two threads at once. A new thread is in clojure.core, so each goes to the
;;    forms' namespace first, as a load does. One that fails answers what it met: the
;;    wait below is for both.
(let* ((m (make-mutex)) (res '()))
  (define (worker srcs)
    (fork-thread
     (lambda ()
       (let ((r (guard (e (#t (call-with-string-output-port (lambda (p) (jolt-render-throwable e p)))))
                  (set-chez-ns! "es.t")
                  (emit-all srcs))))
         (jolt-with-mutex m (set! res (cons r res)))))))
  (define (done) (jolt-with-mutex m (length res)))
  (worker corpus)
  (worker (reverse corpus))
  (let loop () (when (< (done) 2) (sleep (make-time 'time-duration 10000000 0)) (loop)))
  (for-each (lambda (r)
              (if (string? r)
                  (check! "2. threads: a compile failed" #f r)
                  (compare! "2. threads" base r)))
            res))

;; 3. a read that mints names reads again to the same names
(define (read-pr src)
  (let-values (((form j) (jolt-read-stable src 0 "es.t"
                                         (lambda () (values (jolt-ce-read src) (string-length src))))))
    (jolt-pr-str form)))
(let ((a (read-pr "(map #(+ % 1) `(x# y#))")) (b (read-pr "(map #(+ % 1) `(x# y#))")))
  (check! "3. #() and `x# read the same twice" (string=? a b) (list a b))
  (check! "3. a different text reads different names"
          (not (string=? a (read-pr "(map #(+ % 2) `(x# y#))")))))

;; 4. equal gensym-defining calls in one load make distinct vars; a reload of
;;    the same text mints the same names again
(jolt-compile-eval "(defmacro defanon [] `(def ~(gensym \"anon\") 1))" "es.t")
(define (anon-vars)
  (jolt-compile-eval
   "(sort (filter #(clojure.string/starts-with? % \"anon\") (map str (keys (ns-interns 'es.t)))))" "es.t"))
(define (load-text! s) (jolt-compile-eval (format "(jolt.host/load-string ~s \"es/t.clj\")" s) "es.t"))
(load-text! "(defanon) (defanon)")
(let ((after-one (anon-vars)))
  (check! "4. two equal calls in one load make two vars" (= 2 (jolt-count after-one))
          (jolt-pr-str after-one))
  (load-text! "(defanon) (defanon)")
  (check! "4. reloading the same text reuses the names"
          (= 2 (jolt-count (anon-vars))) (jolt-pr-str (anon-vars))))

;; 4b. outside any load (a runtime eval, here with no occurrence table bound)
;;     each compile of the same form is a new one: two evals, two vars
(let* ((form (jolt-compile-eval "'(es.t/defanon)" "es.t"))
       (ev (var-deref "clojure.core" "eval"))
       (ns (chez-current-ns))
       (count-anon (lambda ()
                     (jolt-count
                      (jolt-compile-eval
                       (format "(filter #(clojure.string/starts-with? % \"anon\") (map str (keys (ns-interns '~a))))" ns)
                       "es.t"))))
       (before (count-anon)))
  (parameterize ((jolt-form-occurrences #f))
    (ev form)
    (ev form))
  (check! "4b. two runtime evals of one gensym-defining form make two vars"
          (= (+ before 2) (count-anon)) (list ns before (count-anon))))

;; 5. runtime gensym stays on the process counter, below every frame's base
(let ((n (string->number
          (jolt-str-render-one (jolt-compile-eval "(gensym \"\")" "es.t")))))
  (check! "5. runtime gensym draws from the process counter" (and n (< n (expt 2 42))) n))

;; 6. the top-level expansion of a do-producing macro: capture each unit's text
;;    as it runs, load the same defrecord twice, compare
(define seen-texts '())
(define real-emit jolt-analyze-emit-form)
(set! jolt-analyze-emit-form
      (lambda (form ns) (let ((scm (real-emit form ns))) (set! seen-texts (cons scm seen-texts)) scm)))
(define (texts-of src) (set! seen-texts '()) (jolt-compile-eval (format "(jolt.host/load-string ~s \"es/t.clj\")" src) "es.t") (reverse seen-texts))
(texts-of "(defrecord Q [a b])")
(let* ((a (texts-of "(defrecord Q [a b])"))
       (_ (jolt-compile-eval "(dotimes [_ 20] (gensym))" "es.t"))
       (b (texts-of "(defrecord Q [a b])")))
  (check! "6. a defrecord's units emit the same text on every load"
          (and (= (length a) (length b)) (andmap string=? a b))))
;; 7. the guarded-inline token: a defn loaded twice (still defined once when
;;    the second load compiles it, so still a candidate) emits the same text.
;;    Guarded inlining is on in the CLI (cli.ss), off in this harness.
(set-guarded-inline-flag! #t)
(let* ((a (texts-of "(defn sm7 [x] (inc x))"))
       (b (texts-of "(defn sm7 [x] (inc x))")))
  (check! "7. the defn carries an inline mark (the check is not vacuous)"
          ;; any unit: the first is the outer (load-string ...) call
          (and (exists (lambda (s)
                         (let ((k "jolt-inline-mark!"))
                           (let loop ((i 0)) (and (<= (+ i (string-length k)) (string-length s))
                                                  (or (string=? (substring s i (+ i (string-length k))) k)
                                                      (loop (+ i 1)))))))
                       a)
               #t))
  (check! "7. a small defn's second load emits the same text"
          (and (= (length a) (length b)) (andmap string=? a b))))
(set-guarded-inline-flag! #f)
;; 7c. the salt prints its node whole under a program's print limits: two
;;     bodies that differ past *print-length* or below *print-level* would
;;     otherwise share a salt, and each other's site constants and token.
(check! "7c. the salt's print ignores *print-length* and *print-level*"
        (equal? (jolt-with-thread-bindings
                  (jolt-hash-map (jolt-var "clojure.core" "*print-length*") 1
                                 (jolt-var "clojure.core" "*print-level*") 1)
                  (lambda () (hc-salt-print (jolt-vector 1 (jolt-vector 2 3)))))
                "[1 [2 3]]"))

;; 8. the corpus at line 1 and five lines down: settled loads (the third at
;;    line 1, the second shifted, so both are redefinitions) emit the same
;;    text; and what the text computes is still the absolute line.
(define corpus8
  (string-append
   "(ns es.t8)\n"
   "(defn f8 [x] (inc (count (str x))))\n"
   "(defn g8 [] '(a (b c)))\n"
   "(def h8 (fn [] (map (fn [y] (* 2 y)) [1 2])))\n"
   "(defrecord R8 [a])\n"
   "(dotimes [i 2] (f8 i))\n"
   "(defn t8 [x] (if (pos? x) (f8 x) (recur 1)))\n"
   ;; a def nested in an init runs as the unit loads; one nested in a fn body
   ;; runs at the call and keeps its absolute line (hoist.clj line-text)
   "(def n8 (do (def inner8 1) inner8))\n"
   "(defmacro m8 [x] `(list ~x))\n"
   "(def v8 (m8 1))\n"
   "(defn boom8 []\n  (throw (ex-info \"boom8\" {})))\n"
   ;; a load-time value is bound outside the def's pool: its lines read the
   ;; unit's base directly (backend emit-load-time-value)
   "(defn lt8 [] (jolt.host/load-time-value (vec '(p (q r)))))\n"))
(define (unit-texts8 src)
  (set! seen-texts '())
  (jolt-load-string src "es/t8.clj")
  (reverse seen-texts))
(define (first-diff a b)
  (let loop ((a a) (b b) (i 0))
    (cond ((or (null? a) (null? b)) (and (not (and (null? a) (null? b))) (list 'length i)))
          ((string=? (car a) (car b)) (loop (cdr a) (cdr b) (+ i 1)))
          (else (list i (car a) (car b))))))
(define (var-line8 name)
  (jolt-str-render-one (jolt-compile-eval (format "(:line (meta #'es.t8/~a))" name) "es.t")))
(for-each
 (lambda (trace?)
   ((var-deref "jolt.backend-scheme" "set-trace-frames!") trace?)
   (let* ((shifted (string-append "\n\n\n\n\n" corpus8))
          (a (begin (unit-texts8 corpus8) (unit-texts8 corpus8) (unit-texts8 corpus8)))
          (la (var-line8 "boom8"))
          (b (begin (unit-texts8 shifted) (unit-texts8 shifted)))
          (lb (var-line8 "boom8"))
          (d (first-diff a b)))
     (check! (format "8. ~a: the corpus emits the same text five lines down"
                     (if trace? "traced" "untraced"))
             (not d) d)
     (check! (format "8. ~a: var :line is still absolute (11, then 16)" (if trace? "traced" "untraced"))
             (and (equal? la "11") (equal? lb "16")) (list la lb))))
 '(#f #t))
((var-deref "jolt.backend-scheme" "set-trace-frames!") #f)
(set! jolt-analyze-emit-form real-emit)

(printf "emit-stable: ~a checks, ~a failure(s)\n" checks fails)
(exit (if (= fails 0) 0 1))
