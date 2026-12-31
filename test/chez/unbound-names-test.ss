;; Every name the runtime's Scheme refers to is defined by something it loads.
;;   chez --script test/chez/unbound-names-test.ss
;;
;; Chez compiles a reference to a name nothing defines, and it raises only when
;; it runs. In a branch only Windows or macOS takes, no Linux gate runs it:
;; proc-win-open-redirect lost a constant in v0.8.36 and every process jolt.exe
;; started with a redirect failed, git for a :git/tag dependency among them.
;;
;; Each file is expanded over the booted runtime. The expander renames locals to
;; gensyms, so a plain symbol left outside a quote is a top-level reference.
;;
;; The code the compiler emits is held to the same rule: a local's name left
;; outside its binding reads a global, which raises or, in a build, does not.

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define scheme-files
  (let ((dir (lambda (d) (map (lambda (f) (string-append d "/" f))
                              (filter (lambda (f) (string=? (path-extension f) "ss")) (list-sort string<? (directory-list d)))))))
    (append (dir "host/chez") (dir "host/chez/java"))))
(define (read-forms file)
  (call-with-input-file file
    (lambda (p) (let loop ((acc '())) (let ((x (read p))) (if (eof-object? x) (reverse acc) (loop (cons x acc))))))))
(define (loads-of file)
  (let ((acc '()))
    (let walk ((x (read-forms file)))
      (when (pair? x)
        (if (and (memq (car x) '(load include)) (pair? (cdr x)) (string? (cadr x)))
            (set! acc (cons (cadr x) acc))
            (begin (walk (car x)) (walk (cdr x))))))
    acc))
(define lazy-files
  (let ((acc '()))
    (let walk ((x (read-forms "host/chez/lazy-shims-index.ss")))
      (cond ((pair? x) (walk (car x)) (walk (cdr x)))
            ((vector? x) (vector-for-each walk x))
            ((and (string? x) (member x scheme-files) (not (member x acc))) (set! acc (cons x acc)))))
    (reverse acc)))
(for-each load lazy-files)
;; what a jolt process can load: the CLI's files, theirs, and the lazy ones
(define runtime-files
  (let loop ((todo (cons* "host/chez/cli.ss" "host/chez/rt.ss" lazy-files)) (seen '()))
    (cond ((null? todo) (reverse seen))
          ((or (member (car todo) seen) (not (member (car todo) scheme-files))) (loop (cdr todo) seen))
          (else (loop (append (loads-of (car todo)) (cdr todo)) (cons (car todo) seen))))))

;; The keywords an expansion is written in (top-level-syntax? says yes to any
;; name, so it cannot tell). A definition is a set! by now.
(define core-forms '(begin case-lambda if lambda let letrec letrec* set!))
(define defined (make-eq-hashtable))
(define refs '())                      ; (file . name), once per file
(define (walk! seen file x)
  (cond
    ((pair? x)
     (case (car x)
       ((quote $primitive) (void))
       ;; (_ conventions entry-expression argument-types result-type)
       (($foreign-procedure $foreign-callable) (walk! seen file (caddr x)))
       (else
        (when (and (eq? (car x) 'set!) (symbol? (cadr x))) (hashtable-set! defined (cadr x) #t))
        (let loop ((x x))
          (cond ((pair? x) (walk! seen file (car x)) (loop (cdr x)))
                ((not (null? x)) (walk! seen file x)))))))
    ((and (symbol? x) (not (gensym? x)) (not (memq x core-forms)) (not (hashtable-ref seen x #f)))
     (hashtable-set! seen x #t)
     (set! refs (cons (cons file x) refs)))))
(define forms 0)
;; asked before anything is expanded: expanding a record definition again unbinds
;; the names the loaded one gave
(define bound-at-boot
  (let ((t (make-eq-hashtable)))
    (for-each (lambda (s) (when (top-level-bound? s) (hashtable-set! t s #t))) (oblist))
    t))
(for-each
  (lambda (file)
    (let ((seen (make-eq-hashtable)))
      (for-each (lambda (form)
                  (unless (and (pair? form) (memq (car form) '(load import)))
                    (set! forms (fx+ forms 1))
                    (walk! seen file (expand form))))
                (read-forms file))))
  runtime-files)
(define missing
  (filter (lambda (r) (not (or (hashtable-ref bound-at-boot (cdr r) #f) (hashtable-ref defined (cdr r) #f))))
          refs))

(for-each (lambda (m) (printf "FAIL: ~a refers to ~a, which nothing defines\n" (car m) (cdr m))) (reverse missing))
(printf "unbound names: ~a files, ~a forms, ~a missing\n" (length runtime-files) forms (length missing))

;; --- emitted code -----------------------------------------------------------
;; Shapes where code moves or a binding goes away around a fn literal that still
;; names it, if only in code that folded: a reify's hoisted methods, a string
;; accumulator, a map or record taken apart, an edit chain, a loop's map.
(define emitted-forms '(
  "(def ^:const ubn-off false)"
  "(defprotocol UbnP (ubn [_]) (ubn2 [_ x]))"
  "(defrecord UbnR [a b])"
  "(defn ubn-reify [x ^String s ^long n] [(reify UbnP (ubn [_] (mapv (fn [y] (when ubn-off x) y) [1])) (ubn2 [_ z] (mapv (fn [y] (when ubn-off [x z]) y) [1]))) (reify UbnP (ubn [_] (mapv #(if (= 1 1) % x) [1]))) (reify UbnP (ubn [_] (first (lazy-seq (list (if ubn-off x 1)))))) (reify UbnP (ubn [_] @(delay (when ubn-off x) 1))) (reify UbnP (ubn [_] (mapv (fn [y] (assert (some? x)) y) [1]))) (reify UbnP (ubn [_] (mapv (fn [y] (if (string? s) y 0)) [1]))) (reify UbnP (ubn [_] (mapv (fn [y] (if (nil? n) 0 y)) [1])))])"
  "(defn ubn-nested [x] (reify UbnP (ubn [_] (reify UbnP (ubn [_] (mapv (fn [y] (when ubn-off x) y) [1])))) (ubn2 [_ x] (letfn [(f [y] (when ubn-off x) (if (pos? y) (f (dec y)) y))] (f 1)))))"
  "(defn ubn-acc [xs] (loop [s \"\" xs xs] (if (seq xs) (recur (str s (first (mapv (fn [y] (when ubn-off s) y) xs))) (rest xs)) s)))"
  "(defn ubn-acc-lazy [xs] (loop [s \"\" xs xs] (if (seq xs) (recur (str s (first (lazy-seq (when ubn-off s) xs))) (rest xs)) s)))"
  "(defn ubn-map [a b] (let [m {:x a :y b}] (mapv (fn [y] (when ubn-off m) y) [(:x m)])))"
  "(defn ubn-record [a b] (let [r (->UbnR a b)] [(:a r) (:b r) (first (lazy-seq (when ubn-off r) [1]))]))"
  "(defn ubn-alias [a b] (let [m {:x a :y b} n m] [(:x n) (delay (when ubn-off n) 1)]))"
  "(defn ubn-edits [m] (let [m1 (assoc m :a 1) m2 (assoc m1 :b 2)] [m2 (mapv (fn [y] (when ubn-off m1) y) [1])]))"
  "(defn ubn-loop [xs] (loop [m {:i 0 :s 0} xs xs] (if (seq xs) (recur (assoc m :i (inc (:i m)) :s (+ (:s m) (first xs))) (rest xs)) [(:s m) (mapv (fn [y] (when ubn-off m) y) [1])])))"
  "(defn ubn-take [m] [(:x m) (mapv (fn [y] (when ubn-off m) y) [1])])"
  "(defn ubn-splice [a b] (ubn-take {:x a :y b}))"
  "(defn ubn-scopes [x] (try (let [{:keys [a] :as m} x] (loop [i 0] (if (< i 2) (recur (inc i)) (fn [y] (when ubn-off [a m i x]) y)))) (catch Exception e (fn [] (when ubn-off e) 1)) (finally (mapv (fn [y] (when ubn-off x) y) [1]))))"
))
(define ubn-unit ((var-deref "jolt.passes.types" "new-unit")))
(define (set-backend! name v) ((var-deref "jolt.backend-scheme" name) v))
;; as `jolt run` compiles SRC, and as a build does: inlined, inferred, direct-linked
(define (emit-run src) (jolt-analyze-emit-form (jolt-ce-read src) "user"))
(define (emit-built src)
  (let ((unit (var-deref "jolt.backend-scheme" "current-unit")) (ctx (make-analyze-ctx "user")))
    (let ((was (unit)))
      (dynamic-wind
        (lambda ()
          (set-backend! "set-emit-unit!" ubn-unit)
          (for-each (lambda (n) (set-backend! n #t)) '("set-prelude-mode!" "set-var-cache!" "set-direct-link!"))
          (set-optimize! #t) (set-direct-link-flag! #t))
        (lambda ()
          ((var-deref "jolt.backend-scheme" "emit-top-form")
           ((var-deref "jolt.passes" "run-passes")
            ((var-deref "jolt.analyzer" "analyze") ctx (jolt-ce-read src)) ctx ubn-unit)))
        (lambda ()
          (set-optimize! #f) (set-direct-link-flag! #f)
          (set-backend! "set-emit-unit!" was))))))
(set! refs '())
(for-each
  (lambda (src)
    (for-each
      (lambda (mode emit)
        (let ((x (read (open-input-string (emit src)))) (seen (make-eq-hashtable)))
          (walk! seen (string-append mode " of " src) (expand x))
          (eval x)))
      '("the run" "the build") (list emit-run emit-built)))
  emitted-forms)
(define emitted-missing
  (filter (lambda (r) (not (or (top-level-bound? (cdr r)) (hashtable-ref defined (cdr r) #f)))) refs))
(for-each (lambda (m) (printf "FAIL: ~a reads ~a, which nothing binds\n" (car m) (cdr m))) (reverse emitted-missing))
(printf "unbound names: ~a emitted forms, ~a missing\n" (length emitted-forms) (length emitted-missing))

;; a scan that read next to nothing passes too
(when (or (pair? missing) (pair? emitted-missing) (< (length runtime-files) 60)) (exit 1))
