;; profiles.ss — how much of the language a Gambit build carries.
;;
;; DATA, read by gen-boot.ss (on Chez) to write a boot file per profile. Not
;; loaded at runtime.
;;
;; boot.ss stays the single source of load ORDER. This file only says which of
;; its files belong to an OPTIONAL feature group, and which profile keeps which
;; groups. Anything boot.ss includes that is not named in a group here is the
;; kernel: always in, not selectable.
;;
;; Excluding a group does two things. Its files are left out of the generated
;; boot, and every clojure.core name those files define is bound to a raise that
;; says the group was excluded — DERIVED by scanning the files for def-var!
;; forms, so the error surface tracks the code instead of a hand-kept list. A
;; dropped feature reports itself; it never fails as an unbound global.
;;
;; Measured bundles (make gambitweb: declarations on, identifiers shortened),
;; raw / gzipped, which is what a web server ships:
;;
;;   full      48 MB / 7.0 MB
;;   browser   39 MB / 5.7 MB   clojure.core, the compiler and regex only
;;
;; Gambit's own runtime is ~6 MB of that raw and no profile changes it.

(groups

  ;; Runtime regex: irregex plus the Java-pattern translation in front of it.
  ;; Without it re-pattern/re-find/re-seq/re-matches and #"..." literals raise.
  ;; A literal inside library code still loads (inert, see gen-boot.ss) and
  ;; raises only when used, so clojure.pprint and clojure.string load whole.
  (regex
   "regex"
   ("../../vendor/irregex/irregex.scm"
    "../chez/java/regex-translate.ss"
    "../chez/regex.ss")
   (inert "jolt-regex"))

  ;; clojure.core itself, as emitted by the cross-mint, plus the native
  ;; re-assertions over it. Excluding this leaves the kernel and no standard
  ;; library — an embedding, not a Clojure.
  (core
   "clojure.core"
   ("seed/prelude.ss"
    "../chez/post-prelude.ss"
    "host-vars.ss"))

  ;; The compiler image and the read-analyze-emit-eval path over it. Excluding
  ;; it gives a runtime that can hold and print jolt values but cannot compile
  ;; source, so there is no eval, no REPL, and no runtime macro expansion.
  (compiler
   "compiler"
   ("seed/image.ss"
    "../chez/compile-eval.ss"))

  ;; The native JSON parser and generator behind cheshire, data.json and
  ;; jsonista. Nothing in the language itself reaches it.
  (json
   "json"
   ("../chez/json.ss"))

  ;; java.nio's ByteBuffer and the typed buffers.
  (nio
   "java.nio buffers"
   ("../chez/java/byte-buffer.ss"))

  ;; The groups below are parts of the seed rather than files (gen-boot.ss
  ;; filters the minted forms). Leaving one out leaves its vars undefined.

  ;; clojure.pprint, the largest library namespace in the seed. println does
  ;; not need it: its write hook stays nil until pprint loads.
  (pprint
   "clojure.pprint"
   (seed-ns "clojure.pprint"))

  ;; doc, source, apropos, and clojure.main's REPL and error reporting. The
  ;; browser REPL drives the compiler itself and prints errors its own way.
  (repl-tools
   "clojure.repl and clojure.main"
   (seed-ns "clojure.repl" "clojure.main"))

  ;; The compiler's optimizing passes and its success-type check. The runtime
  ;; spine compiles with neither: it only inlines or infers under a build's
  ;; direct linking or the CLI's guarded inlining, and without the check a call
  ;; that can never succeed fails when it runs rather than when it compiles.
  ;; Everything only these reach goes with them.
  (optimizer
   "compiler optimizer"
   (seed-dead "jolt.passes/optimize-inline" "jolt.passes/optimize-inference"
              "jolt.passes/optimize-guarded" "jolt.passes.inline/number-psites"
              "jolt.passes.types/check-form" "jolt.passes.types.check/raise-check-errors!"))

  ;; Docstrings, arglists and return tags for core vars, one call per var.
  (docs
   "core docstrings"
   (seed-call "clojure.core" "attach-core-doc-meta!")))

(profiles

  ;; Everything. What `make gambitcheck`, `gambitkernel` and `gambiteval` run
  ;; against, and the default for a bundle.
  (full    (regex core compiler json nio pprint repl-tools optimizer docs))

  ;; The browser REPL: it must compile what a visitor types, and clojure.core is
  ;; the language, so both stay. Regex is the one feature a REPL demo can lose
  ;; and still be a REPL.
  (repl    (core compiler json nio pprint repl-tools optimizer docs))

  ;; The site's REPL: the language and its compiler, nothing a library or a
  ;; JVM program would bring. Regex stays: #"..." is syntax.
  (browser (regex core compiler))

  ;; The floor, for measuring and for embedding: kernel only, no standard
  ;; library and no compiler.
  (kernel  ()))
