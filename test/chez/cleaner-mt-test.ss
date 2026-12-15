;; Cleaner (and the ReferenceQueue handler) and the multi-threaded flag. Run:
;;   chez --script test/chez/cleaner-mt-test.ss
;;
;; Cleaner.create forks its daemon dormant, so a program that only creates a
;; Cleaner stays on the single-threaded lazy-cell path (jolt-mt?, values.ss);
;; the first register is what makes the daemon a mutator and must flip the flag
;; before any action can run there.

(import (chezscheme))
(load "host/chez/gate-boot.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (ev s) (jolt-compile-eval (string-append "(do " s ")") "user"))

(ok "the gate starts single-threaded" (not jolt-mt?))
;; ReferenceQueue.remove's handler (references.ss) is forked the same way and
;; never runs jolt code, so a timed remove that starts it stays single-threaded.
(ev "(.remove (java.lang.ref.ReferenceQueue.) 1)")
(ok "a timed ReferenceQueue.remove leaves the process single-threaded" (not jolt-mt?))
(ev "(def c (java.lang.ref.Cleaner/create))")
(ok "Cleaner/create leaves the process single-threaded" (not jolt-mt?))
(ev "(def held (Object.))
     (def cl (.register c held (reify Runnable (run [_] nil))))")
(ok "register marks the process multi-threaded" jolt-mt?)

(printf "cleaner-mt: ~a/~a\n" (- total fails) total)
(exit (if (zero? fails) 0 1))
