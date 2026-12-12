;; cli.ss — the jolt runtime.
;;
;; Loads the minted seed (host/chez/seed/{prelude,image}.ss — the bootstrap
;; compiler) and the spine, then either evaluates a -e expression or dispatches a
;; CLI command (run/-M/repl/path/task) through jolt.main. The loader
;; (loader.ss) turns `require` into real file loading off the source roots, so a
;; multi-file project with deps.edn dependencies runs end to end.
;;
;; Run from the repo root (bin/jolt cd's there); the project dir is JOLT_PWD.
(import (chezscheme))

;; Fail early and actionably when the vendored submodules aren't checked out —
;; a plain `git clone` or GitHub's auto-generated "Source code" release archive
;; lacks them, and the raw failure ("load failed for vendor/irregex/irregex.scm")
;; doesn't say how to fix it. (The self-contained jolt binary embeds these and
;; never runs this file.)
(unless (file-exists? "vendor/irregex/irregex.scm")
  (display "jolt: vendor submodules are missing (vendor/irregex).
" (current-error-port))
  (display "GitHub's 'Source code' release archives don't include submodules.
" (current-error-port))
  (display "Clone the repo instead:
" (current-error-port))
  (display "  git clone --recurse-submodules https://github.com/jolt-lang/jolt.git
" (current-error-port))
  (display "or, in an existing checkout:
" (current-error-port))
  (display "  git submodule update --init --recursive
" (current-error-port))
  (exit 1))

(load "host/chez/scheme-adapter-runtime.ss")  ; before rt.ss: macros + top-levels in rt.ss/java/*.ss call sa-*
(load "host/chez/rt.ss")
(set-chez-ns! "clojure.core")
(load "host/chez/seed/prelude.ss")
(load "host/chez/post-prelude.ss")
(load "host/chez/post-prelude-str.ss")
(set-chez-ns! "user")
(load "host/chez/host-contract.ss")
(load "host/chez/seed/image.ss")
(lazy-load "host/chez/interp.ss")   ; Tier-0: on the first form evaluated (compile-eval.ss)
(load "host/chez/compile-eval.ss")
(load "host/chez/cli-core.ss")
(load "host/chez/png.ss")          ; jolt.png — a baked namespace before the snapshot
(load "host/chez/loader.ss")
;; The diagnostic snippet renderer. AFTER the loader, whose read-file-string it
;; uses to pull the offending lines back off disk; cli-core.ss calls into it from
;; inside the report path, which runs long after every load has finished.
(load "host/chez/diagnostic-render.ss")
;; The runtime's own worker processes (AOT cache, `jolt build`): after the
;; loader and build code that call them, which only do so at run time.
(load "host/chez/spawn.ss")
;; jolt.ffi host primitives (memory / library loading) load AFTER the loader's
;; baked-ns snapshot, so a library's (require '[jolt.ffi]) still loads jolt.ffi's
;; Clojure side (the foreign-fn / defcfn macros, stdlib/jolt/ffi.clj).
(load "host/chez/java/ffi.ss")          ; jolt.ffi (FFI: a library binds native code)

;; jolt-report-uncaught / drop-end-of-options / the -e arm live in cli-core.ss,
;; shared with the standalone binary's launcher (build-jolt.ss). The entry
;; tail (source roots, trace init, jolt-cli-run) is shared with the devcache
;; entry (cli-devcache.ss) via cli-tail.ss.
(load "host/chez/cli-tail.ss")
