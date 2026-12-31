;; bootstrap.ss — the pure-Chez self-build.
;;
;; Given a SEED (prelude, image) pair — the bootstrap compiler, checked in under
;; host/chez/seed/ — it loads them, then rebuilds the clojure.core prelude AND the
;; compiler image from the .clj/.ss sources using the on-Chez compiler
;; (emit-image.ss), writing fresh artifacts: read -> analyze -> emit all run on
;; Chez. The seed is a JOINT fixpoint, so a rebuild from an up-to-date seed
;; reproduces it byte-for-byte (`make selfhost` checks this); when the sources
;; change, run it twice to reconverge and re-mint the seed.
;;
;; Run from the repo root:
;;   chez --script host/chez/bootstrap.ss SEED-PRELUDE SEED-IMAGE OUT-PRELUDE OUT-IMAGE
(import (chezscheme))

(define bs-args (cdr (command-line)))   ; drop the script name
(when (< (length bs-args) 4)
  (display "usage: bootstrap.ss SEED-PRELUDE SEED-IMAGE OUT-PRELUDE OUT-IMAGE\n")
  (exit 2))
(define bs-seed-prelude (list-ref bs-args 0))
(define bs-seed-image   (list-ref bs-args 1))
(define bs-out-prelude  (list-ref bs-args 2))
(define bs-out-image    (list-ref bs-args 3))

;; Load the runtime + the SEED compiler (prelude for macros, image for the
;; analyzer/emitter), exactly as the spine assembles a program.
(load "host/chez/rt.ss")
(set-chez-ns! "clojure.core")
;; The vars each seed load defines, as "ns/name" keys: the walk below must not
;; see one before it reaches that var's def (host-contract.ss hc-mint-unwalked).
;; A var already defined going in is the host's, and stays visible throughout.
(define (bs-defined-keys)
  (let ((t (make-hashtable string-hash string=?)))
    (vector-for-each
      (lambda (c)
        (when (var-cell-defined? c)
          (hashtable-set! t (string-append (var-cell-ns c) "/" (var-cell-name c)) #t)))
      (var-table-cells))
    t))
(define bs-seed-defined (make-hashtable string-hash string=?))
(define (bs-load-seed! file)
  (let ((before (bs-defined-keys)))
    (load file)
    (vector-for-each
      (lambda (k) (unless (hashtable-contains? before k)
                    (hashtable-set! bs-seed-defined k #t)))
      (hashtable-keys (bs-defined-keys)))))
;; What an older seed calls as it loads and the sources call no more: the pinned stage0's
;; *in* keeps counters it makes here. Nothing reads *in* while the seed is minted.
(def-var! "clojure.core" "__numbering" (lambda () jolt-nil))
(bs-load-seed! bs-seed-prelude)
(load "host/chez/post-prelude.ss")
(load "host/chez/post-prelude-str.ss")
(set-chez-ns! "user")
(load "host/chez/host-contract.ss")
(bs-load-seed! bs-seed-image)
(load "host/chez/compile-eval.ss")
(load "host/chez/emit-image.ss")
;; Mint DIRECT-LINKED: a core def binds jv$<fqn> and a core->core call applies
;; it (backend set-direct-link!), bound through def-var-linked! so the var stays
;; redefinable (set-seed-mint!; see rt.ss var-root-set!). The host contract's own
;; direct-link flag stays off, so the inline pass splices nothing into core.
;; Guarded for the first pass off an older seed, whose compiler has no
;; set-seed-mint!: pass 1 then mints the var-routed shape with the new
;; compiler, pass 2 — running that seed — mints the linked one, pass 3 converges.
(let ((sdl (var-deref "jolt.backend-scheme" "set-direct-link!"))
      (ssm (var-deref "jolt.backend-scheme" "set-seed-mint!"))
      (rst (var-deref "jolt.backend-scheme" "direct-link-reset!")))
  (when (and (procedure? sdl) (procedure? ssm) (procedure? rst))
    (rst) (ssm #t) (sdl #t)))

;; Rebuild both artifacts from source ON CHEZ and write them out. Any overlay/
;; compiler form that fails to compile is skipped (guarded) so a partial build
;; still boots; ei-skipped-count records how many, and the summary line lets
;; remint.sh fail the fixpoint pass on a nonzero count.
(ei-reset-skipped!)
(hc-mint-gate! bs-seed-defined)
(let ((p (open-output-file bs-out-prelude 'replace)))
  (put-string p (jolt-emit-prelude)) (close-port p))
(let ((p (open-output-file bs-out-image 'replace)))
  (put-string p (jolt-emit-image)) (close-port p))
(fprintf (current-error-port) "mint: ~a form(s) skipped\n" ei-skipped-count)
(display "bootstrap: rebuilt prelude + compiler image on Chez\n")
