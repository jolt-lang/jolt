;; Every name the runtime's Scheme and the gates' own scripts refer to is defined by
;; something they load, and every procedure called by name takes that many arguments.
;;   chez --script test/chez/unbound-names-test.ss
;;
;; Chez compiles a reference to a name nothing defines, and a call with an
;; argument too few, and either raises only when it runs. In a branch only Windows
;; or macOS takes, no Linux gate runs it: proc-win-open-redirect lost a constant
;; in v0.8.36 and every process jolt.exe started with a redirect failed, git for a
;; :git/tag dependency among them. A helper renamed or given a parameter leaves
;; such a line in each caller that was missed.
;;
;; Each file is expanded over the booted runtime. The expander renames locals to
;; gensyms, so a plain symbol left outside a quote is a top-level reference, and
;; at the head of a list a call. A call through a value is not seen.
;;
;; The code the compiler emits is held to the same rule: a local's name left
;; outside its binding reads a global, which raises or, in a build, does not.

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define (scheme-files-in d)
  (map (lambda (f) (string-append d "/" f))
       (filter (lambda (f) (string=? (path-extension f) "ss")) (list-sort string<? (directory-list d)))))
(define scheme-files (append (scheme-files-in "host/chez") (scheme-files-in "host/chez/java")))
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
;; a name a file sets -> (how often . how many arguments the lambdas it is set to
;; take between them, as procedure-arity-mask says it, #f when one is no lambda)
(define defined (make-eq-hashtable))
(define own defined)                   ; the same, for the file being walked
(define refs '())                      ; (file . name), once per file
(define calls '())                     ; (file name . argument count)
(define (formals-mask formals)
  (let loop ((f formals) (n 0))
    (cond ((null? f) (ash 1 n)) ((pair? f) (loop (cdr f) (fx+ n 1))) (else (- (ash 1 n))))))
(define (value-mask x)
  (case (and (pair? x) (car x))
    ((lambda) (formals-mask (cadr x)))
    ((case-lambda) (fold-left (lambda (m clause) (logor m (formals-mask (car clause)))) 0 (cdr x)))
    (else #f)))
(define (define-name! name x)
  (hashtable-update! own name
    (lambda (old) (let ((m (value-mask x))) (cons (fx+ 1 (car old)) (and m (cdr old) (logor m (cdr old))))))
    '(0 . 0)))
(define (primitive-ref? x) (and (pair? x) (eq? (car x) '$primitive)))
(define (note-call! file x)
  (let ((head (car x)))
    (when (or (primitive-ref? head)
              (and (symbol? head) (not (gensym? head)) (not (memq head core-forms))))
      (set! calls (cons (cons* file head (length (cdr x))) calls)))))
(define (walk! seen file x)
  (cond
    ((pair? x)
     (case (car x)
       ((quote $primitive) (void))
       ;; (_ conventions entry-expression argument-types result-type)
       (($foreign-procedure $foreign-callable) (walk! seen file (caddr x)))
       (else
        (when (and (eq? (car x) 'set!) (symbol? (cadr x))) (define-name! (cadr x) (caddr x)))
        (when (list? x) (note-call! file x))
        (let loop ((x x))
          (cond ((pair? x) (walk! seen file (car x)) (loop (cdr x)))
                ((not (null? x)) (walk! seen file x)))))))
    ((and (symbol? x) (not (gensym? x)) (not (memq x core-forms)) (not (hashtable-ref seen x #f)))
     (hashtable-set! seen x #t)
     (set! refs (cons (cons file x) refs)))))
(define forms 0)
;; asked before anything is expanded: expanding a record definition again unbinds
;; the names the loaded one gave
(define bound-at-boot                  ; name -> its arity mask, #t when it is no procedure
  (let ((t (make-eq-hashtable)))
    (for-each (lambda (s)
                (when (top-level-bound? s)
                  (let ((v (top-level-value s)))
                    (hashtable-set! t s (if (procedure? v) (procedure-arity-mask v) #t)))))
              (oblist))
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
  (filter (lambda (r) (not (or (hashtable-ref bound-at-boot (cdr r) #f) (hashtable-contains? defined (cdr r)))))
          refs))

(for-each (lambda (m) (printf "FAIL: ~a refers to ~a, which nothing defines\n" (car m) (cdr m))) (reverse missing))
(printf "unbound names: ~a files, ~a forms, ~a missing\n" (length runtime-files) forms (length missing))

;; --- calls ------------------------------------------------------------------
;; What a name takes: what any lambda it is set to does. One set to something else
;; takes what it did at boot, if that is the only thing it is ever set to.
(define (arity-of head)
  (if (pair? head)
      (let ((v (eval head))) (and (procedure? v) (procedure-arity-mask v)))
      (let ((d (hashtable-ref own head (hashtable-ref defined head '(0 . #f)))) (b (hashtable-ref bound-at-boot head #f)))
        (or (cdr d) (and (fx<=? (car d) 1) (integer? b) b)))))
(define (wrong-calls)
  (filter (lambda (c) (let ((m (arity-of (cadr c)))) (and m (not (logbit? (cddr c) m))))) calls))
(define (call-line c)
  (format "~a calls ~a with ~a argument~a, which it does not take"
          (car c) (cadr c) (cddr c) (if (fx=? (cddr c) 1) "" "s")))
(define wrong (wrong-calls))
(for-each (lambda (c) (printf "FAIL: ~a\n" (call-line c))) (reverse wrong))
(printf "calls: ~a, ~a wrong\n" (length calls) (length wrong))

;; --- scripts ----------------------------------------------------------------
;; The gates' own scripts call the runtime's procedures too, and one that has not kept
;; up with a change there fails in whatever CI shard gets to it. A script is expanded
;; like a file of the runtime, over the runtime. It and the scripts it loads are one
;; program: what any of them defines, all of them have.
(define script-files
  (filter (lambda (f) (not (member f runtime-files)))
          (append scheme-files (scheme-files-in "test/chez") (scheme-files-in "tools"))))
;; what a script has from code it writes, or from who runs it
(define run-time-names
  '(("test/chez/footprint-chunks.ss" footprint-report)
    ("test/chez/top-level-inline-test.ss" tli$read tli$add1)
    ("test/chez/vfasl-shared-strings-test.ss" vss-a vss-b vss-c vss-d)))
(define (scripts-loaded-by file)
  (let loop ((todo (loads-of file)) (found '()))
    (cond ((null? todo) found)
          ((or (member (car todo) found) (not (member (car todo) script-files))) (loop (cdr todo) found))
          (else (loop (append (loads-of (car todo)) (cdr todo)) (cons (car todo) found))))))
(define programs
  (let* ((all (map (lambda (f) (cons f (scripts-loaded-by f))) script-files))
         (loaded (apply append (map cdr all))))
    (filter (lambda (p) (not (member (car p) loaded))) all)))
;; Leaves what PROGRAM defines in own, and its refs and calls. Expanding a definition
;; rebinds the name, which may be a keyword: each is put back.
(define (walk-program! program)
  (let ((was '()))
    (define (rebinds! name) (set! was (cons (cons name (top-level-syntax name)) was)))
    (define (walk-file! file)
      (let ((seen (make-eq-hashtable)))
        (for-each
          (lambda (form)
            (case (and (pair? form) (car form))
              ((load import) (void))
              ((define-syntax) (rebinds! (cadr form)) (eval form))
              (else
               (when (and (pair? form) (eq? (car form) 'define))
                 (rebinds! (if (pair? (cadr form)) (caadr form) (cadr form))))
               (walk! seen file (expand form)))))
          (read-forms file))))
    (set! refs '())
    (set! calls '())
    (set! own (make-eq-hashtable))
    (for-each walk-file! (append (cdr program) (list (car program))))
    (for-each (lambda (b) (define-top-level-syntax (car b) (cdr b))) was)))
(define script-failures
  (let loop ((ps programs) (lines '()))
    (if (null? ps)
        (reverse lines)
        (begin
          (walk-program! (car ps))
          (loop (cdr ps)
                (fold-left (lambda (lines l) (if (member l lines) lines (cons l lines))) lines
                  (append
                    (map (lambda (m) (format "~a refers to ~a, which nothing defines" (car m) (cdr m)))
                         (filter (lambda (r) (not (or (hashtable-contains? own (cdr r)) (hashtable-contains? defined (cdr r))
                                                      (hashtable-ref bound-at-boot (cdr r) #f)
                                                      (memq (cdr r) (cdr (or (assoc (car r) run-time-names) '(#f)))))))
                                 refs))
                    (map call-line (wrong-calls)))))))))
(for-each (lambda (l) (printf "FAIL: ~a\n" l)) script-failures)
(printf "scripts: ~a files, ~a wrong\n" (length script-files) (length script-failures))
(set! own defined)

;; the check on calls that are known
(set! calls '())
(for-each (lambda (form) (walk! (make-eq-hashtable) "sample" (expand form)))
  '((define (ubn-two a b) (list a b))
    (define ubn-some (case-lambda ((a) a) ((a b c . more) more)))
    (define ubn-either (lambda (a) a))
    (set! ubn-either (lambda (a b) b))
    (define ubn-any (car (list ubn-two)))
    ;; right
    (define (ubn-right-1) (ubn-two 1 2) (ubn-some 1) (ubn-some 1 2 3 4) (ubn-either 1) (ubn-either 1 2) (ubn-any 1))
    (define (ubn-right-2 ubn-two) (ubn-two 1) (let loop ((ubn-some 0)) (if (fx<? ubn-some 3) (loop (fx+ 1 ubn-some)))) '(ubn-two 1))
    ;; wrong
    (define (ubn-wrong-1) (when (ubn-two 1) (let ((y (ubn-some))) y)))
    (define (ubn-wrong-2) (guard (e (#t (ubn-some 1 2))) (map (lambda (x) (ubn-either x 2 3)) '(1))))
    (define (ubn-wrong-3 x) (vector-ref x))))
(define sample-wrong (map (lambda (c) (cons (if (pair? (cadr c)) (caddr (cadr c)) (cadr c)) (cddr c))) (reverse (wrong-calls))))
(define sample-ok (equal? sample-wrong '((ubn-two . 1) (ubn-some . 0) (ubn-some . 2) (ubn-either . 3) (vector-ref . 1))))
(unless sample-ok (printf "FAIL: of the sample calls these were found wrong: ~s\n" sample-wrong))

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
(when (or (pair? missing) (pair? wrong) (pair? script-failures) (not sample-ok) (pair? emitted-missing)
          (< (length runtime-files) 60) (< (length script-files) 100))
  (exit 1))
