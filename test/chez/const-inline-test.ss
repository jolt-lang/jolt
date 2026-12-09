;; ^:const vars are written in at each reference, as the JVM's Compiler does (#2176).
;;   chez --script test/chez/const-inline-test.ss
;; (= CR x) with (def ^:const CR 13) read the var, so = could not take the typed
;; fast path a literal gets: a byte scan ran ~25% slower than (= 13 x). The
;; analyzer now emits the value itself for a scalar ^:const, so the two compile
;; alike. This pins what is inlined and what is not. That a namespace holding
;; one counts as compile-time relevant to the AOT cache (so a consumer compiled
;; against the old value misses when it changes) is a unit row: the loader
;; isn't part of the gate boot.

(import (chezscheme))
(load "host/chez/gate-boot.ss")
(t0-compiled-only #t)

(define total 0) (define fails 0)
(define (ok name pred) (set! total (+ total 1)) (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (evv s) (jolt-compile-eval (string-append "(do " s ")") "user"))
(define (ev s) (jolt-final-str (evv s)))
(define (is name s expect)
  (let ((got (ev s)))
    (ok (string-append name " => " expect " (got " got ")") (string=? got expect))))
(define (has? s sub)
  (let ((ns (string-length s)) (nsub (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i nsub) ns) #f)
            ((string=? (substring s i (+ i nsub)) sub) #t)
            (else (loop (+ i 1)))))))
;; A var read names the var as a string, (jolt-var "user" "gc-long"); the fn's
;; source text, which the emitted code also carries, has the bare name.
(define (reads-var? src nm) (has? (emitf src) (string-append "\"" nm "\"")))
(define (emitf str)
  (let-values (((f j) (rdr-read-form str 0 (string-length str))))
    (let ((ctx (make-analyze-ctx "user")))
      (jolt-ce-emit (jolt-ce-run-passes (jolt-ce-analyze ctx f) ctx)))))

(evv "(def ^:const gc-long 13) (def ^:const gc-dbl 1.5) (def ^:const gc-char \\a)
      (def ^:const gc-str \"s\") (def ^:const gc-kw :k) (def ^:const gc-false false)
      (def ^:const gc-nil nil)
      (def ^:const gc-vec [1 2]) (def ^:const ^:dynamic *gc-dyn* 7) (def gc-plain 13)")

;; --- inlined -----------------------------------------------------------------
(for-each
  (lambda (nm)
    (ok (string-append nm " is written in, not read from its var")
        (not (reads-var? (string-append "(fn [x] [" nm " x])") nm))))
  '("gc-long" "gc-dbl" "gc-char" "gc-str" "gc-kw" "gc-false" "gc-nil"))
(is "the values are the def's" "(pr-str [gc-long gc-dbl gc-char gc-str gc-kw gc-false gc-nil])"
    "[13 1.5 \\a \"s\" :k false nil]")

;; --- not inlined: the JVM quotes a collection, jolt keeps the var read --------
(ok "a collection ^:const is still a var read" (reads-var? "(fn [x] [gc-vec x])" "gc-vec"))
(ok "a dynamic ^:const is written in too, as on the JVM" (not (reads-var? "(fn [x] [*gc-dyn* x])" "*gc-dyn*")))
(ok "a plain def is still a var read" (reads-var? "(fn [x] [gc-plain x])" "gc-plain"))
(ok "#'gc-long is still the var" (reads-var? "(fn [] #'gc-long)" "gc-long"))

;; --- the JVM's semantics: a compiled reference keeps the value it was compiled with
(is "alter-var-root after compiling doesn't reach an inlined reference"
    "(defn gc-f [] gc-long) (alter-var-root #'gc-long inc) [(gc-f) gc-long]" "[13 14]")
(is "a binding doesn't reach a dynamic ^:const's inlined reference, as on the JVM"
    "(defn gc-g [] *gc-dyn*) (binding [*gc-dyn* 8] (gc-g))" "7")

(printf "const-inline-test: ~a/~a passed\n" (- total fails) total)
(exit (if (= fails 0) 0 1))
