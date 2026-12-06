;; run-form-cache.ss — the per-form compile cache (loader.ss jolt-form-cache-run).
;;
;; A form whose emitted text was compiled before loads the stored code instead of
;; compiling again. This gate pins, against a throwaway cache directory:
;; Only forms jolt-eval-top-form compiles (holding a lambda or a loop) go
;; through the cache; glue is interpreted, never stored and never counted.
;;   1. a first load hits nothing and stores none (text is stored the second
;;      time this process compiles it); once reloads have settled (a var
;;      defined twice stops being a guarded-inline candidate, which changes its
;;      def's text once), loading the same text hits every compiled form,
;;      misses none, and behaves the same;
;;   1b. a defn's deferred body, compiled on its first call, is stored when a
;;      reload calls it again and loaded from the cache after that;
;;   2. editing one compiled form misses that form alone, and the edit takes
;;      effect;
;;   3. glue evaluated twice is not stored; an entry stored for different text
;;      (a forged header) is refused: a miss, the right result;
;;   4. traced: a reload hits, and a throw from cached code still resolves its
;;      frames to the right source lines, deferred defn bodies included (4b);
;;   5. JOLT_FORM_CACHE=0 compiles without touching the cache;
;;   6. traced: lines inserted above the forms leave their text alone (lines are
;;      relative to the line each form starts on), so the moved forms still hit,
;;      and their frames and var metadata name the lines they moved to;
;;   7. a cache file's line-base statements stay inside the load that runs
;;      them: a jolt.loader artifact hands the caller's base back, and a set
;;      with no loader frame open raises instead of leaking;
;;   8. forms/ is capped by size, oldest entries first.
;;
;;   chez --script host/chez/run-form-cache.ss
(import (chezscheme))
(load "host/chez/run-gate-harness.ss")
(load "host/chez/loader.ss")

(define fails 0)
(define checks 0)
(define (check! label got want)
  (set! checks (+ checks 1))
  (unless (equal? got want)
    (set! fails (+ fails 1))
    (printf "  FAIL ~a: got ~s, want ~s\n" label got want)))

(define dir (format "/tmp/jolt-form-cache-gate-~a" (get-process-id)))
(sa-setenv! "JOLT_CACHE_DIR" dir)
(sa-setenv! "JOLT_AOT_CACHE" "1")
(sa-setenv! "JOLT_FORM_CACHE" "1")
(define (rm-rf d) (system (format "rm -rf '~a'" d)))
(rm-rf dir)

(define (counts thunk)
  (let ((h0 formc-hits) (m0 formc-misses))
    (thunk)
    (list (- formc-hits h0) (- formc-misses m0))))
(define (ev s) (jolt-compile-eval s "user"))

(define src1
  "(ns fc.a)
(def sq (let [k 1] (fn [x] (* k x x))))
(defrecord P [a b])
(defmacro twice [x] `(let [v# ~x] (+ v# v#)))
(defn f [xs] (mapv #(twice (sq %)) xs))
(def state (atom {:n 1}))
(defn total [] (+ (:a (->P 3 4)) (:n @state) (reduce + (f [1 2]))))
")
;; 1. miss everything, then, settled, hit everything
(define stores0 formc-stores)
(define first (counts (lambda () (jolt-load-string src1))))
(define first-stores (- formc-stores stores0))
;; a unit whose text repeats within the load (the ns form unrolls into several)
;; hits even the first time; every other one misses
(check! "1. a first load hits nothing" (car first) 0)
(check! "1. and stores only what repeats within it" (<= first-stores 1) #t)
(define v1 (jolt-pr-str (ev "(fc.a/total)")))
(check! "1. first load result" v1 "14")
(jolt-load-string src1)
(jolt-load-string src1)
(jolt-load-string src1)
(define settled (counts (lambda () (jolt-load-string src1))))
;; the compiled forms: sq's closure, the record, at least
(define nunits (car settled))
(check! "1. a settled reload hits the compiled forms" (>= nunits 2) #t)
(check! "1. and misses none" (cadr settled) 0)
(check! "1. reload result" (jolt-pr-str (ev "(fc.a/total)")) v1)

;; 1b. a defn loads as glue and compiles its body on the first call (a deferred
;;     stand-in): that compile is cached under the body's text. Called after a
;;     load, then again after a reload (stored), it loads from the cache after
;;     the next one: f and total at least, and the result is the same.
(define (deferred-round)
  (jolt-load-string src1)
  (let ((h0 formc-deferred-hits) (s0 formc-deferred-stores))
    (let ((v (jolt-pr-str (ev "(fc.a/total)"))))
      (list v (- formc-deferred-hits h0) (- formc-deferred-stores s0)))))
(deferred-round)
(define deferred-2 (deferred-round))
(define deferred-3 (deferred-round))
(check! "1b. reloads' calls stored their bodies" (>= formc-deferred-stores 2) #t)
(check! "1b. the next reload's calls load them" (>= (cadr deferred-3) 2) #t)
(check! "1b. and store nothing more" (caddr deferred-3) 0)
(check! "1b. result from cached bodies" (car deferred-3) v1)

;; 2. one edited form misses alone and takes effect
(define src2
  (let* ((from "(* k x x)") (to "(* k x x x)")
         (i (let loop ((i 0)) (if (string=? (substring src1 i (+ i (string-length from))) from) i (loop (+ i 1))))))
    (string-append (substring src1 0 i) to (substring src1 (+ i (string-length from)) (string-length src1)))))
(check! "2. an edit misses that form alone" (counts (lambda () (jolt-load-string src2))) (list (- nunits 1) 1))
(check! "2. the edit takes effect" (jolt-pr-str (ev "(fc.a/total)")) "22")

;; 3. glue is never stored; an entry stored for other text is refused
;; the text a probe runs as, as the run path sees it
(define (probe-text src)
  (let ((scm #f))
    (jolt-ce-run-datum-install!
     (lambda (s traced? name) (set! scm s) (jolt-form-cache-run s traced? name)))
    (ev src)
    (jolt-ce-run-datum-install! jolt-form-cache-run)
    scm))
(define glue "(def formc-glue (vector 41))")
(define glue-scm (probe-text glue))
(check! "3. glue twice: no hit, no miss" (counts (lambda () (ev glue))) (list 0 0))
(check! "3. and no entry" (file-exists? (formc-path glue-scm)) #f)
(check! "3. glue result" (jolt-pr-str (ev "formc-glue")) "[41]")
;; a plain def holding a closure: a small defn's text changes once it is
;; redefined (it stops being a guarded-inline candidate), which would move it to
;; another entry
(define probe "(def formc-probe (mapv (fn [x] (inc x)) [40]))")
(define probe-scm (probe-text probe))
(check! "3. text compiled once is not stored" (file-exists? (formc-path probe-scm)) #f)
(ev probe)
(let* ((scm probe-scm)
       (path (formc-path scm)))
  (check! "3. the entry exists" (file-exists? path) #t)
  ;; forge: same file name, header for different text, valid fasl of other code
  (let-values (((p get) (open-bytevector-output-port)))
    (compile-to-port (list '(quote forged)) p)
    (formc-store! path (formc-header "(quote forged)" #f) (get)))
  (check! "3. a forged entry is a miss" (counts (lambda () (ev probe))) (list 0 1))
  (check! "3. and the miss stored the real entry back" (and (formc-lookup path (lambda () (formc-header scm #f))) #t) #t)
  (check! "3. and the result is right" (jolt-pr-str (ev "formc-probe")) "[41]"))

;; 4. traced: hits, and frames from cached code resolve to the right lines
((var-deref "jolt.backend-scheme" "set-trace-frames!") #t)
(define src3
  "(ns fc.t)
(defn boom [x]
  (if (pos? x)
      (+ 0 (boom (dec x)))
      (throw (ex-info \"boom\" {:x x}))))
(defn caller [y] (+ 1 (boom y)))
")
(jolt-load-string src3)
(jolt-load-string src3)
(jolt-load-string src3)
(jolt-load-string src3)
(check! "4. a settled traced reload misses nothing" (cadr (counts (lambda () (jolt-load-string src3)))) 0)
(define boom-k
  (guard (e (#t (jolt-error-continuation e)))
    (jolt-compile-eval "(fc.t/caller 1)" "fc.t")))
(define (walk-source-pairs k)
  (guard (e (#t '()))
    (let loop ((ios (sa-continuation-frames k)) (acc '()))
      (if (null? ios)
          (reverse acc)
          (loop (cdr ios)
                (let ((sp (srcreg-frame-source-pair (car ios))))
                  (if sp (cons sp acc) acc)))))))
(define reg (filter (lambda (sp) (and (pair? sp) (jolt-eval-source-name? (car sp))))
                    (walk-source-pairs boom-k)))
(define (innermost-line rs)
  (let loop ((rs rs))
    (and (pair? rs)
         (or (jolt-eval-source-line (car (car rs)) (cdr (car rs))) (loop (cdr rs))))))
(check! "4. the throw's innermost frame resolves to the call site, line 4"
        (innermost-line reg) 4)

;; 4b. traced deferred bodies: called after two reloads they are stored, and
;;     after the next the throw comes from cached bodies and still resolves to
;;     line 4 (their source objects are the form text's offsets)
(define (traced-round)
  (jolt-load-string src3)
  (let ((h0 formc-deferred-hits))
    (let ((k (guard (e (#t (jolt-error-continuation e)))
               (jolt-compile-eval "(fc.t/caller 1)" "fc.t"))))
      (list (- formc-deferred-hits h0)
            (innermost-line (filter (lambda (sp) (and (pair? sp) (jolt-eval-source-name? (car sp))))
                                    (walk-source-pairs k)))))))
(traced-round)
(traced-round)
(define traced-3 (traced-round))
(check! "4b. traced bodies load from the cache" (>= (car traced-3) 2) #t)
(check! "4b. and the throw still resolves to line 4" (cadr traced-3) 4)

;; 6. three lines inserted above the defs: the same texts, at new lines
(define src3-shifted
  (string-append "(ns fc.t)\n;; one\n;; two\n;; three"
                 (substring src3 (string-length "(ns fc.t)") (string-length src3))))
(check! "6. forms moved down three lines still hit"
        (cadr (counts (lambda () (jolt-load-string src3-shifted)))) 0)
(define boom-k6
  (guard (e (#t (jolt-error-continuation e)))
    (jolt-compile-eval "(fc.t/caller 1)" "fc.t")))
(check! "6. the throw resolves to the line its call moved to, 7"
        (innermost-line (filter (lambda (sp) (and (pair? sp) (jolt-eval-source-name? (car sp))))
                                (walk-source-pairs boom-k6)))
        7)
(check! "6. the var's :line is the line its def moved to"
        (jolt-pr-str (ev "(:line (meta #'fc.t/boom))")) "5")
((var-deref "jolt.backend-scheme" "set-trace-frames!") #f)

;; 5. switched off: no lookups, no stores
(sa-setenv! "JOLT_FORM_CACHE" "0")
(check! "5. JOLT_FORM_CACHE=0 leaves the cache alone" (counts (lambda () (jolt-load-string src1))) (list 0 0))
(sa-setenv! "JOLT_FORM_CACHE" "1")

;; 7. the line base a cache file sets does not outlive its load
(let ((so (format "~a-artifact.ss" dir)))
  (call-with-output-file so
    (lambda (o) (put-string o "(jolt-unit-line-base-set! 100)\n")) 'replace)
  (parameterize ((jolt-unit-line-base 3))
    ((var-deref "jolt.host" "load-loader-artifact!") so "fc-gate-token")
    (check! "7. a loader artifact hands the caller's line base back" (jolt-unit-line-base) 3))
  (delete-file so))
(check! "7. a line-base set with no loader frame open raises"
        (guard (e (#t 'raised)) (jolt-unit-line-base-set! 100) 'set) 'raised)
(check! "7. ...and leaves the base alone" (jolt-unit-line-base) #f)

;; 8. the forms/ directory is capped: past the budget the oldest entries go
;;    until it is under three quarters of it, the newest stay, and a store's
;;    temporary left from a dead process goes once it is an hour old
(let* ((forms (string-append (aot-generation-dir) "/forms"))
       (files (lambda ()
                (apply append
                       (map (lambda (b)
                              (let ((bd (string-append forms "/" b)))
                                (if (file-directory? bd)
                                    (map (lambda (f) (string-append bd "/" f)) (directory-list bd))
                                    '())))
                            (directory-list forms)))))
       (bytes (lambda () (apply + (map sa-file-size (files)))))
       (newest (lambda ()
                 (cdr (fold-left (lambda (best f)
                                   (let ((m (sa-file-mtime-ms f)))
                                     (if (> m (car best)) (cons m f) best)))
                                 (cons -1 #f) (files)))))
       (stale (string-append forms "/00/x.part1-1")))
  (aot-mkdir-p (string-append forms "/00"))
  (call-with-output-file stale (lambda (o) (put-string o "partial")) 'replace)
  (system (format "touch -t 200001010000 '~a'" stale))
  (let* ((before (bytes)) (keep (newest)) (budget (quotient before 2)))
    (check! "8. there is something to prune" (> before 0) #t)
    (formc-prune! forms budget)
    (check! "8. pruned under three quarters of the budget"
            (<= (bytes) (quotient (* 3 budget) 4)) #t)
    (check! "8. the newest entry stays" (file-exists? keep) #t)
    (check! "8. an hour-old temporary goes" (file-exists? stale) #f)))

(rm-rf dir)
(printf "form-cache: ~a checks, ~a failure(s)\n" checks fails)
(exit (if (= fails 0) 0 1))
