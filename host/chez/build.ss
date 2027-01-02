;; build.ss — `jolt build`: AOT-compile an app into a standalone executable.
;;
;; Loaded on demand by cli.ss when the command is `build`. Defines the host
;; primitive jolt.host/build-binary, which jolt.main's build command calls after
;; resolving the project's deps + source roots.
;;
;; The pipeline (Phase 4 stage 2):
;;   1. load the entry namespace — registers its macros/vars and follows requires,
;;      recording the app namespaces in dependency order (loader's ns-loaded-hook).
;;   2. re-emit each app namespace to Scheme (the emit-image cross-compile path),
;;      now that its macros are registered.
;;   3. textually inline the cli.ss runtime load sequence into one flat source,
;;      append the app emission + a launcher that calls the entry's -main.
;;   4. compile-file -> make-boot-file -> embed the boot as C bytes -> cc-link
;;      against libkernel.a into a single self-contained binary.
;;
;; emit-image.ss supplies the cross-compiler (ei-* helpers); it's loaded here so a
;; normal run never pays for it.

(load "host/chez/emit-image.ss")
(load "host/chez/dce.ss")
(load "host/chez/host-dce.ss")
(load "host/chez/emit-cache.ss")
;; The build's own subprocesses that need no shell: PATH lookups and fixed-argv
;; tools (jolt-which, jolt-run-capture), and the compile workers.
(load "host/chez/spawn.ss")

;; A literal (load "x") compiles into the namespace (emit-image.ss), found where a
;; runtime load would look.
(ei-load-file-resolver (lambda (ns path) (jolt-load-target-file ns path)))

;; --- shell helpers ----------------------------------------------------------
;; Every spawn here goes through jolt-with-empty-sigmask, for the reason jolt-sh
;; gives (loader.ss): the shutdown signals are blocked on this thread, and a cc
;; started under bash would otherwise outlive a ^C'd build.
;;
;; Run a command, return its stdout as one trimmed string ("" on no output).
(define (bld-sh-capture cmd)
  (let* ((p (jolt-with-empty-sigmask (lambda () (process (bld-sh-wrap cmd))))) (in (car p)))
    (let loop ((acc '()))
      (let ((l (get-line in)))
        (if (eof-object? l)
            (begin (close-port in)
                   ;; rejoin with newlines (get-line stripped them). Callers use
                   ;; single-line output; this just avoids silently concatenating
                   ;; two lines into one corrupt token if a command emits more.
                   (let ((ls (reverse acc)))
                     (if (null? ls) ""
                         (fold-left (lambda (s x) (string-append s "\n" x)) (car ls) (cdr ls)))))
            (loop (cons l acc)))))))

(define (bld-system cmd)
  (let ((rc (jolt-with-empty-sigmask (lambda () (system (bld-sh-wrap cmd))))))
    (unless (zero? rc)
      (bld-command-failed rc cmd))))

;; ARGV run directly (spawn.ss), its stdout with trailing newlines trimmed: ""
;; when it printed nothing or could not be started. Errors go nowhere, as the
;; `2>/dev/null` these replaced sent them. Lines stay joined by newlines.
(define (bld-capture argv)
  (call-with-values (lambda () (jolt-run-capture argv))
    (lambda (rc out)
      (let trim ((n (string-length out)))
        (if (and (> n 0) (memv (string-ref out (- n 1)) '(#\newline #\return)))
            (trim (- n 1))
            (substring out 0 n))))))

;; The first of NAMES found on PATH, or #f.
(define (bld-which-any names)
  (and (pair? names) (or (jolt-which (car names)) (bld-which-any (cdr names)))))

(define (bld-command-failed rc cmd)
  (error 'jolt-build (string-append "command failed (" (number->string rc) "): " cmd)))

;; bld-system with the command's output (both streams) collected into LOG
;; instead of the terminal, answering the exit status rather than raising: for a
;; command whose failure the caller reads before deciding whether to retry. The
;; caller shows the log itself — bld-echo-log, on every path, or a warning the
;; compiler emitted on a command that then succeeded would be swallowed.
(define (bld-system->log cmd log)
  (jolt-with-empty-sigmask
    (lambda () (system (bld-sh-wrap (string-append cmd " > '" log "' 2>&1"))))))

(define (bld-log-string log)
  (if (not (file-exists? log))
      ""
      (let* ((ip (open-input-file log)) (s (get-string-all ip)))
        (close-port ip)
        (if (eof-object? s) "" s))))

(define (bld-echo-log log)
  (display (bld-log-string log)))

;; mkdir -p without a subprocess (the self-contained build shells out to nothing).
;; path-parent answers #f at a root or a bare name, which ends the walk
;; (jolt-lang/jolt#1207: a Windows path used to have no parent at all).
(define (bld-mkdir-p dir)
  (unless (or (not dir) (string=? dir "") (string=? dir "/") (string=? dir ".") (file-exists? dir))
    (bld-mkdir-p (path-parent dir))
    ;; tolerate only the benign race (someone else created it) — a real mkdir
    ;; failure (permissions) used to surface later as a less specific
    ;; open-output-file error.
    (guard (e (#t (unless (file-exists? dir) (raise e))))
      (mkdir dir))))

(define (bld-contains? s sub)
  (let ((ns (string-length s)) (nsub (string-length sub)))
    (let loop ((i 0))
      (cond ((> (+ i nsub) ns) #f)
            ((string=? (substring s i (+ i nsub)) sub) #t)
            (else (loop (+ i 1)))))))

;; Shell-quote a path: wrap in single quotes. Paths in this project are assumed
;; to not contain single quotes (which would break the quoting).
(define (bld-sh-quote s)
  (string-append "'" s "'"))

;; --- toolchain discovery ----------------------------------------------------
;; bld-machine / bld-osx? / bld-nt? describe the HOST — the machine the build
;; RUNS on (shell wrapping, cc discovery, loading a native archive into the build
;; process). Where a decision is about the OUTPUT binary instead (link libs, the
;; boots, the .exe/.dylib suffix, symbol export), use the target-aware predicates
;; below so `jolt build --target <machine>` cross-compiles correctly.
(define bld-machine (sa-host-tag))
(define bld-osx? (eq? (sa-os-family) 'macos))
(define bld-nt? (eq? (sa-os-family) 'windows))

;; The target machine: #f = build for the host; a Chez machine string
;; ("ta6osx", "tarm64le", "ta6nt", …) = cross-compile. Set by jolt build --target.
(define bld-target
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))
;; A prepared target pack: a directory holding the target's petite.boot,
;; scheme.boot, libkernel.a and scheme.h (the csv layout), the cross xpatch, a
;; `link-libs` file with the target link flags, and static lz4/zlib under lib/.
;; Required when bld-target is set. Produced by the one-time ChezScheme cross
;; setup — see tools/cross-compile/README.md.
(define bld-target-pack
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))
;; --signable: force the spawned-cc build path (build-with-cc) for a
;; same-machine executable even when this process carries an embedded
;; launcher stub. A self-contained build appends the boot image as raw
;; bytes past the end of its Mach-O/PE/ELF image (fast: no external Chez,
;; no cc), which macOS's codesign --verify --strict correctly refuses —
;; there is no Mach-O structure describing that trailing data. build-with-cc
;; already produces a structurally complete binary (it's the same path
;; --target cross-compiling always takes, since the in-process compiler
;; can't load a target's xpatch); --signable is what makes it reachable for
;; an ordinary, same-machine, non-cross build too, without requiring a
;; source checkout that happens not to carry the stub. A jolt that carries the
;; kernel files (bld-embedded-kernel?) takes build-self-contained-cc instead:
;; the in-process compile, then the same cc link against its own kernel, so
;; it needs a C compiler but no Chez install (jolt#1255).
(define bld-signable
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))
;; Does this process carry everything a cc link needs in place of a Chez install
;; — the boots, scheme.h and libkernel.a (the self-contained jolt does)? Then a
;; --signable build compiles in process and needs only the C compiler.
(define (bld-embedded-kernel?)
  (for-all jolt-embedded-bytes
           '("stub/launcher" "csv/petite.boot" "csv/scheme.boot" "csv/scheme.h" "csv/libkernel.a")))
;; deps.edn :jolt/build {:exclude-resources [glob …]}: dependency-root files
;; NOT to bake into the binary (bld-dep-resources), as a list of glob strings.
(define bld-exclude-resources
  (sa-make-process-parameter '() "a build takes over the process, and its compile workers read it"))
;; The effective target machine, and whether this is a cross build.
(define (bld-eff-machine) (or (bld-target) bld-machine))
(define (bld-cross?) (and (bld-target) (not (string=? (bld-target) bld-machine)) #t))
;; A Darwin target says "osx" OR "ios": Chez's four iOS tags (a6ios, arm64ios,
;; ta6ios, tarm64ios) name Darwin without saying "osx" — the same vocabulary
;; sa-os-family-for-tag matches on. Without "ios" here, `jolt build --target
;; tarm64ios --library` links the output with ELF's -shared instead of
;; -dynamiclib -install_name, which cannot produce a loadable Darwin dylib.
(define (bld-tgt-osx?) (or (bld-contains? (bld-eff-machine) "osx")
                           (bld-contains? (bld-eff-machine) "ios")))
(define (bld-tgt-nt?) (bld-contains? (bld-eff-machine) "nt"))
;; An env override, treating an EMPTY value as absent. A Makefile that exports a
;; variable it did not manage to compute exports "" rather than nothing, and ""
;; is a true value in Scheme -- so a plain (or (getenv ...) "cc") would hand the
;; link an empty compiler name and fail somewhere far from the cause.
(define (bld-env-override name)
  (let ((v (getenv name))) (and v (> (string-length v) 0) v)))

;; The C compiler + arch flag for the OUTPUT binary. Cross overrides via env
;; (JOLT_TARGET_CC, e.g. aarch64-linux-gnu-gcc or a zig-cc wrapper;
;; JOLT_TARGET_ARCH_FLAG, e.g. "-arch x86_64" for a macOS x-arch link).
;;
;; JOLT_CC names the compiler for a NATIVE link. It exists because a bare `cc`
;; is resolved by PATH, and PATH is not neutral when make provisions the pinned
;; toolchain: gcc.mk puts the xPack bundle's bin directory FIRST on an exported
;; PATH, so `as` and `ld` come from that bundle -- but the bundle ships no `cc`,
;; so `cc` alone falls through to the system compiler. The link then pairs one
;; vendor's driver with another vendor's assembler and linker (#788: a distro
;; gcc 16 emitting .base64 into the bundle's pre-2.43 gas). Chez itself never
;; had the problem: provision-chez.sh builds it with the absolute CC=$(GCC), and
;; the Makefile now exports JOLT_CC with that same GCC. Same shape as JOLT_CHEZ,
;; which hands down the Chez make selected rather than whatever is on PATH.
;;
;; The value is spliced into shell commands as it stands, so it may be a program and
;; its flags ("cc -DJN_NO_CPU_CLONES", "zig cc -target ..."). One that as a whole
;; names a program is that program, spaces and all ("C:/Program Files/LLVM/bin/clang").
(define (bld-cc)
  (let ((cc (or (bld-env-override (if (bld-cross?) "JOLT_TARGET_CC" "JOLT_CC")) "cc")))
    (if (and (exists char-whitespace? (string->list cc)) (jolt-which cc))
        (bld-sh-quote cc)
        cc)))
(define (bld-arch-flag) (if (bld-cross?) (or (getenv "JOLT_TARGET_ARCH_FLAG") "") ""))

;; Is the host's libc bionic (Android)? No Chez tag says it — Android builds as
;; tarm64le, the same machine tag as glibc arm64 Linux (tools/cross-compile/
;; README.md, "Target-pack requirements") — so ask the link compiler instead:
;; an Android target triple carries "android" (Termux's cc reports
;; aarch64-unknown-linux-android24). Probed once, on first use; a cross build
;; never reaches it (its pack owns the flags).
(define bld-bionic-probe
  (delay
    (bld-contains? (bld-sh-capture (string-append (bld-cc) " -dumpmachine 2>/dev/null"))
                   "android")))
(define (bld-bionic?) (force bld-bionic-probe))

;; Platform-appropriate flag to export executable symbols so a statically-linked
;; native lib's symbols resolve via (load-shared-object #f). macOS keeps unstripped
;; dlsym visibility; Windows needs an explicit export table; ELF (Linux) needs -rdynamic.
(define (bld-export-symbols-flag)
  (cond ((bld-tgt-osx?) "")
        ((bld-tgt-nt?) "-Wl,--export-all-symbols ")
        (else "-rdynamic ")))

;; --- linking an executable against archives that may not be PIC -------------
;; A static archive compiled without -fPIC cannot go into a position-independent
;; executable, and most Linux distributions' gcc links PIE by default (jolt#1060):
;;
;;   /usr/bin/ld: libkernel.a(foreign.o): relocation R_X86_64_32 against symbol
;;   `S_tc_mutex' can not be used when making a PIE object; recompile with -fPIE
;;
;; Both archives an app's link folds in can be in that state: the Chez kernel
;; (its own configure does not pass -fPIC, and the kernel the self-contained
;; jolt carries was built on an image whose gcc did not default to PIE, so the
;; error only appears on the user's machine), and the app's own :static natives,
;; which jolt does not compile. -no-pie is the flag that links them anyway.
;;
;; It is a fallback rather than a default because it costs the binary its
;; address-space randomization: the link runs as it always did, and only a
;; failure that ld blames on PIE gets a second attempt with -no-pie. Nothing
;; else is retried — a missing symbol fails the same way it did before.
(define (bld-pie-relocation-error? out)
  (or (bld-contains? out "when making a PIE object")
      (bld-contains? out "recompile with -fPIE")
      (bld-contains? out "recompile with -fPIC")))

;; Does CC know -no-pie? gcc before 6 does not, and its driver rejects the whole
;; command line for an unrecognized option, which would turn a link that works
;; today into an error. Windows and macOS have no PIE default to undo, and
;; Android's loader requires a PIE executable, so a non-PIE binary there would
;; build and then not run — none of them take the fallback. Probed once, on the
;; first failing link, with a preprocess of an empty file.
(define bld-no-pie-cache 'unknown)
(define (bld-no-pie-supported? cc)
  (when (eq? bld-no-pie-cache 'unknown)
    (set! bld-no-pie-cache
          (and (not bld-osx?) (not bld-nt?) (not (bld-bionic?))
               (bld-contains?
                 (bld-sh-capture
                   (string-append cc " -no-pie -E -x c /dev/null -o /dev/null 2>/dev/null"
                                  " && echo jolt-no-pie-ok"))
                 "jolt-no-pie-ok"))))
  bld-no-pie-cache)

;; Run an executable link, with that fallback. MAKE-CMD takes the extra flags to
;; splice in (a string, already terminated by a space) and answers the command;
;; LOG is where the compiler's output goes while the outcome is undecided.
(define (bld-link-executable cc make-cmd log)
  (let* ((cmd (make-cmd ""))
         (rc (bld-system->log cmd log)))
    (cond
      ((zero? rc) (bld-echo-log log))
      ((and (bld-pie-relocation-error? (bld-log-string log))
            (bld-no-pie-supported? cc))
       (display (string-append
                  "jolt build: a static archive is not position-independent; "
                  "relinking with -no-pie\n"))
       (let* ((cmd (make-cmd "-no-pie "))
              (rc (bld-system->log cmd log)))
         (bld-echo-log log)
         (unless (zero? rc) (bld-command-failed rc cmd))))
      (else (bld-echo-log log) (bld-command-failed rc cmd)))))

;; Chez's system/process run through cmd.exe on Windows; every build command
;; here is written for sh (MSYS2 provides it). On nt, spill the command to a
;; script and run `sh <file>` — workspace paths carry no spaces, and the
;; script file sidesteps cmd's quoting entirely. Identity elsewhere.
(define bld-shell-counter 0)
;; On nt, spill the command to a script and run `sh <file>`. Chez has no getpid,
;; so per-process uniqueness comes from first-use millis + a counter (the same
;; scheme spit's temp files use) — concurrent builds sharing TEMP don't collide.
;; The stamp resolves lazily: jolt bakes this file into a saved heap, and a
;; load-time stamp would freeze identical across every process run from it.
;; Delete the script on success; leave it on failure for debugging.
(define bld-shell-stamp #f)
(define (bld-sh-wrap cmd)
  (if bld-nt?
      (let* ((stamp (or bld-shell-stamp
                        (let ((s (number->string (sa-real-time-ms))))
                          (set! bld-shell-stamp s) s)))
             (tmp (or (getenv "TEMP") (getenv "TMP") "."))
             (f (begin (set! bld-shell-counter (+ bld-shell-counter 1))
                       (string-append tmp "\\jolt-sh-" stamp "-"
                                      (number->string bld-shell-counter) ".sh"))))
        (let ((p (open-output-file f 'replace)))
          (put-string p cmd)
          (close-port p))
        (let ((qf (string-append "'"
                    (apply string-append
                      (map (lambda (c) (if (char=? c #\') "'\\''" (string c)))
                           (string->list f)))
                    "'")))
          (string-append "sh " qf " && rm -f " qf)))
      cmd))

;; The directory holding an executable named the way the shell would find it. A
;; BARE command name — JOLT_CHEZ=scheme, which runs perfectly well since PATH is
;; what locates it — has no directory part to take: path-parent answers #f for it
;; (Chez's own path-parent, which io.ss shadows, answers ""), where dirname
;; answers ".". Unhandled, the csv candidate built from it became an absolute
;; "/../lib/csv<ver>" off the filesystem root, and then a string=? on #f. PATH is
;; the only thing that knows where such a name lives, so ask it.
(define (bld-exe-dir exe)
  (let ((parent (path-parent exe)))
    (if (or (not parent) (string=? parent ""))
        (let ((w (jolt-which exe)))
          (or (and w (path-parent w)) "."))
        parent)))

;; The Chez executable, for the isolated compile pass (see build-binary step 4).
;; $JOLT_CHEZ — the interpreter this script is itself running under — is
;; authoritative when set, for the same reason as bld-host-csv-dir above: a
;; fresh `command -v` PATH search can silently name a different Chez than the
;; one actually selected to run the build.
(define bld-chez
  (let ((env (getenv "JOLT_CHEZ")))
    (if (and env (> (string-length env) 0))
        env
        (or (bld-which-any '("chez" "scheme" "petite")) "chez"))))

;; Chez version off (scheme-version) "Chez Scheme Version X.Y.Z" — last token.
(define bld-version
  (let* ((s (scheme-version)) (n (string-length s)))
    (let loop ((i n))
      (if (or (= i 0) (char=? (string-ref s (- i 1)) #\space))
          (substring s i n)
          (loop (- i 1))))))

;; The HOST csv<ver>/<machine> dir holding scheme.h, libkernel.a, *.boot. Derived
;; from the chez executable's location; JOLT_CHEZ_CSV overrides.
;;
;; The executable's location comes from $JOLT_CHEZ (the same interpreter this
;; script is running under — bin/jolt exports it) when set, rather than a fresh
;; `command -v chez/scheme/petite` PATH search: that search re-derives an
;; independent answer, which silently disagrees with the running interpreter
;; whenever the one actually selected (make's local .cache/local provision, or
;; any JOLT_CHEZ override) isn't also the one PATH would resolve — producing a
;; mismatched dir (e.g. a PATH-resolved 9.x scheme paired with bld-version read
;; off the running 10.x interpreter) that then fails bld-check-toolchain. The
;; PATH search remains the fallback for a chez invoked directly, with no
;; JOLT_CHEZ in its environment at all.
(define bld-host-csv-dir
  (let ((env (getenv "JOLT_CHEZ_CSV")))
    (or (and env (> (string-length env) 0) env)
        (let* ((chez (getenv "JOLT_CHEZ"))
               (bindir (if (and chez (> (string-length chez) 0))
                           (bld-exe-dir chez)
                           (let ((w (bld-which-any '("chez" "scheme" "petite"))))
                             (or (and w (path-parent w)) "."))))
               (cand (string-append bindir "/../lib/csv" bld-version "/" bld-machine)))
          cand))))
;; The csv dir supplying the boots + kernel + scheme.h that get baked into the
;; OUTPUT binary: the target pack when cross-compiling, else the host csv. (For a
;; cross build the host chez still runs the compile, finding its own boots via its
;; install; only make-boot-file / the kernel link read the target's, via the pack.)
(define (bld-csv-dir) (if (bld-cross?) (bld-target-pack) bld-host-csv-dir))
;; The cross xpatch that retargets compile-file / make-boot-file to the target.
(define (bld-xpatch) (string-append (bld-target-pack) "/xpatch"))
;; A cross target whose fixnums are narrower than the Java int window (Chez's
;; 32-bit machines: i3*, arm32*, armv7*, ppc32*, pb32*, threaded or not). The
;; compile still runs on the 64-bit HOST Chez, so anything that sizes itself off
;; the compiling machine sees 61-bit fixnums and gets the target wrong.
(define (bld-narrow-target?)
  (and (bld-cross?)
       (let ((m (bld-target)))
         (or (bld-contains? m "i3") (bld-contains? m "arm32") (bld-contains? m "armv7")
             (bld-contains? m "ppc32") (bld-contains? m "pb32")))
       #t))
;; What a generated compile script runs before compile-file on a cross build:
;; the target's xpatch, and on a narrow target two adjustments for the host
;; runtime's 32-bit gaps.
;;  1. JOLT_NARROW_HASH: hasheq.ss's define-width-op picks the hash engine's
;;     width at EXPAND time from (fixnum? #xFFFFFFFF) on the compiling Chez,
;;     which is 64-bit here, so it would select the unsafe #3%fx arm for a target
;;     where an int hash is a bignum. Runtime init then failed with "variable
;;     murmur3-seed is not bound". The env var selects the narrow arm.
;;  2. Checked fx operators -> generic. Host code applies checked fx ops to
;;     int-width values (`(fx>=? k -2147483648)`, `(fx- i #x100000000)`), which
;;     raise on a 32-bit target ("fx>=?: -2147483648 is not a fixnum"). Generic
;;     ops agree with fx ops on fixnums, so this changes nothing that was already
;;     correct. Explicit #3% primitives are untouched.
;; Found bringing up tpb32b (Nintendo Wii, big-endian PowerPC).
(define bld-narrow-fx-aliases
  '((fx= =) (fx< <) (fx> >) (fx<= <=) (fx>= >=)
    (fx=? =) (fx<? <) (fx>? >) (fx<=? <=) (fx>=? >=)
    (fx+ +) (fx- -) (fx* *) (fx1+ 1+) (fx1- 1-)
    (fxquotient quotient) (fxremainder remainder) (fxmodulo modulo)
    (fxabs abs) (fxmin min) (fxmax max)
    (fxzero? zero?) (fxpositive? positive?) (fxnegative? negative?)
    (fxnonnegative? nonnegative?) (fxnonpositive? nonpositive?)
    (fxeven? even?) (fxodd? odd?)
    (fxand bitwise-and) (fxior bitwise-ior) (fxxor bitwise-xor) (fxnot bitwise-not)
    (fxlogand logand) (fxlogor logor) (fxlogxor logxor) (fxlognot lognot)
    (fxsll bitwise-arithmetic-shift-left) (fxsra bitwise-arithmetic-shift-right)
    (fxarithmetic-shift-left bitwise-arithmetic-shift-left)
    (fxarithmetic-shift-right bitwise-arithmetic-shift-right)))
(define (bld-cross-compile-prelude)
  (if (bld-cross?)
      (string-append
        "(load " (ei-str-lit (bld-xpatch)) ")\n"
        (if (bld-narrow-target?)
            (string-append
              "(putenv \"JOLT_NARROW_HASH\" \"1\")\n"
              (fold-left
                (lambda (acc pr)
                  (string-append acc "(define-syntax " (symbol->string (car pr))
                                 " (identifier-syntax " (symbol->string (cadr pr)) "))\n"))
                "" bld-narrow-fx-aliases))
            ""))
      ""))

;; Whether the compiler (bld-cc) names is there: the first word of the command, as the
;; shell reads it. No shell, no compiler: nothing could run it.
;; macOS has /usr/bin/cc whether or not the command line tools it runs are there;
;; without them, running it only opens the installer.
(define (bld-have-cc?)
  (let ((path (bld-capture (list "sh" "-c" (string-append "set -- " (bld-cc) "; command -v \"$1\"")))))
    (and (not (string=? path ""))
         (or (not bld-osx?)
             (not (equal? (path-parent path) "/usr/bin"))
             (let-values (((status out) (jolt-run-capture '("xcode-select" "-p"))))
               (eqv? status 0))))))

(define (bld-check-toolchain)
  (let ((hint (if (bld-cross?)
                  "\nProvide a target pack (--target-pack DIR) — see tools/cross-compile/README.md."
                  "\nSet JOLT_CHEZ_CSV to the csv<ver>/<machine> dir.")))
    (for-each
      (lambda (f)
        (let ((p (string-append (bld-csv-dir) "/" f)))
          (unless (file-exists? p)
            (error 'jolt-build (string-append "Chez build file missing: " p hint)))))
      '("scheme.h" "libkernel.a" "petite.boot" "scheme.boot"))
    ;; a cross pack additionally supplies the xpatch and the target link flags.
    (when (bld-cross?)
      (unless (bld-target-pack)
        (error 'jolt-build "cross build (--target) needs a target pack (--target-pack DIR)"))
      (for-each
        (lambda (f)
          (let ((p (string-append (bld-target-pack) "/" f)))
            (unless (file-exists? p)
              (error 'jolt-build (string-append "target pack file missing: " p hint)))))
        '("xpatch" "link-libs")))))

;; The kernel's compression libraries — lz4 and zlib — as absolute paths to
;; STATIC archives, or #f when none is reachable. Chez compiles both as part of
;; its own build and installs liblz4.a / libz.a next to libkernel.a, so the
;; archives matching the kernel this link bakes in are normally already in the csv
;; dir, on every platform — Homebrew's chezscheme included (it vendors them; it
;; depends on neither formula). The keg and pkg-config are macOS fallbacks for a
;; Chez that somehow installed without them.
;;
;; Naming an archive by path is what forces the static choice: Apple's ld has no
;; -Bstatic, and a bare -llz4 pointed at a directory holding both a .dylib and a
;; .a always takes the .dylib. That is how the released macOS binary came to
;; demand /opt/homebrew/opt/lz4/lib/liblz4.1.dylib off every machine that ran it
;; — the install script's own `jolt --version` check died with a dyld error on a
;; Mac with no Homebrew lz4, which is most of them. Neither library has to be a
;; dependency of anything jolt produces: a jolt binary is meant to run with
;; nothing else installed, the way a Go binary does.

;; Archives the caller has already put on disk, as (("lz4" . path) ("z" . path)).
;; They outrank the search below: the self-contained jolt has no Chez install to
;; look in, so it carries the archives its own kernel was linked against and
;; spills them for the one link it still performs (bld-relink-stub).
(define bld-bundled-archives
  (sa-make-process-parameter '() "a build takes over the process, and its compile workers read it"))

;; lib name -> (Homebrew keg, pkg-config module), for the macOS fallbacks.
(define bld-archive-sources '(("lz4" "lz4" "liblz4") ("z" "zlib" "zlib")))

(define (bld-static-archive lib)
  (let ((file (string-append "lib" lib ".a"))
        (src (assoc lib bld-archive-sources)))
    (let loop ((thunks
                 (cons*
                   (lambda () (cond ((assoc lib (bld-bundled-archives)) => cdr) (else #f)))
                   ;; The csv dir the kernel itself comes from. (bld-csv-dir), not
                   ;; bld-host-csv-dir, for the reason the Linux branch gives
                   ;; below. A cross build's link never asks (the pack's link-libs
                   ;; carries its own -llz4 -lz, resolved against the archives
                   ;; under lib/), but build-jolt does, to embed them — hence the
                   ;; pack path.
                   (lambda () (string-append (bld-csv-dir) "/" file))
                   (lambda () (and (bld-cross?)
                                   (string-append (bld-target-pack) "/lib/" file)))
                   ;; macOS only. A distro's static archive is deliberately NOT
                   ;; searched on Linux: it may well be non-PIC, which would turn
                   ;; today's working `jolt build --library` into a link error
                   ;; ("recompile with -fPIC"). Chez's own archives are built
                   ;; alongside libkernel.a, which that link already folds into a
                   ;; shared object, so they carry the same guarantee. Darwin
                   ;; compiles PIC throughout, so neither fallback has the problem.
                   (if (and bld-osx? src)
                       (list
                         (lambda ()
                           (let ((prefix (bld-capture (list "brew" "--prefix" (cadr src)))))
                             (and (> (string-length prefix) 0)
                                  (string-append prefix "/lib/" file))))
                         (lambda ()
                           (let ((libdir (bld-capture (list "pkg-config" "--variable=libdir" (caddr src)))))
                             (and (> (string-length libdir) 0)
                                  (string-append libdir "/" file)))))
                       '()))))
      (if (null? thunks)
          #f
          (let ((path ((car thunks))))
            (if (and path (file-exists? path)) path (loop (cdr thunks))))))))

;; No archive anywhere: the link still has to find SOMETHING, and a binary that
;; needs a shared library beats one that does not link at all. Say so — the
;; result runs here and nowhere else, which is not what a `jolt build` output is
;; for.
(define (bld-warn-dynamic-lib! lib)
  (display (string-append
    "jolt build: warning: no static lib" lib ".a found next to the Chez kernel\n"
    "  — linking " lib " dynamically; the binary will need it on every machine that runs it\n")))

;; The macOS -llz4 fallback: the keg (or pkg-config) at least tells the linker
;; where the dylib is, which a bare -llz4 on a Mac with no lz4 in /usr/lib cannot.
(define (bld-osx-lz4-dynamic)
  (bld-warn-dynamic-lib! "lz4")
  (let ((prefix (bld-capture '("brew" "--prefix" "lz4"))))
    (if (> (string-length prefix) 0)
        (string-append "-L" (bld-sh-quote (string-append prefix "/lib")) " -llz4")
        (let ((pc (bld-capture '("pkg-config" "--libs-only-L" "liblz4"))))
          (if (> (string-length pc) 0)
              (string-append pc " -llz4")
              "-llz4")))))

;; -L flags for the directories of the shared libraries the Chez executable itself
;; links, outside the OS's own (/usr/lib, /System). A Chez built against
;; libraries that are not on the linker's default path — Nix's, whose lz4, zlib,
;; ncurses and libiconv all live under /nix/store and none next to the kernel —
;; left every -l below unresolvable: "library 'lz4' not found", then, with lz4
;; installed, "library not found for -lz". The executable already names the
;; libraries its kernel was built against, so ask it (or, when it is a wrapper
;; script, the binary the script runs). A Chez that vendors its
;; archives (Homebrew's, the provisioned one) links only OS libraries and gets
;; nothing here.
(define (bld-osx-lib-dir-flags exe)
  (let* ((mach? (lambda (f) (bld-contains? (bld-capture (list "otool" "-h" f)) "Mach header")))
         (e (jolt-which exe))
         ;; Nix's chez is a bash wrapper (makeWrapper) that execs the real binary:
         ;; otool answers "is not an object file" for the script, so take the last
         ;; Mach-O file the script names, past its #! line (the shell is one too).
         (e (cond ((not e) #f)
                  ((mach? e) e)
                  (else (let ((ps (filter (lambda (p) (and (file-regular? p) (mach? p)))
                                          (bld-script-paths e))))
                          (and (pair? ps) (list-ref ps (- (length ps) 1))))))))
    (if (not e)
        ""
        (let* ((dirs (fold-left
                       (lambda (acc l)
                         (let* ((t (bld-first-field l))
                                (slash (bld-last-index-of t #\/))
                                (d (and slash (substring t 0 slash))))
                           (if (and d (not (bld-starts-with? d "/usr/lib"))
                                    (not (bld-starts-with? d "/System/"))
                                    (not (bld-starts-with? d "@"))
                                    (not (member d acc)))
                               (cons d acc)
                               acc)))
                       '()
                       (let ((ls (bld-string-lines-like (bld-capture (list "otool" "-L" e)))))
                         (if (pair? ls) (cdr ls) '())))))
          ;; one line, each flag followed by a space
          (apply string-append
                 (map (lambda (d) (string-append "-L" (bld-sh-quote d) " "))
                      (sort string<? dirs)))))))
;; The absolute paths a wrapper script names after its #! line: each run of
;; characters from a "/" up to a quote or a space, as the grep -o it replaces.
(define (bld-script-paths f)
  (let* ((text (guard (e (#t "")) (read-file-string f)))
         (nl (let find ((i 0)) (cond ((>= i (string-length text)) (string-length text))
                                     ((char=? (string-ref text i) #\newline) (+ i 1))
                                     (else (find (+ i 1))))))
         (n (string-length text)))
    (let loop ((i nl) (acc '()))
      (cond
        ((>= i n) (reverse acc))
        ((char=? (string-ref text i) #\/)
         (let scan ((j i))
           (if (and (< j n) (not (memv (string-ref text j) '(#\" #\' #\space #\newline #\tab))))
               (scan (+ j 1))
               (loop j (cons (substring text i j) acc)))))
        (else (loop (+ i 1) acc))))))
;; The first whitespace-delimited field of L, or "".
(define (bld-first-field l)
  (let* ((n (string-length l))
         (a (let skip ((i 0)) (if (and (< i n) (char-whitespace? (string-ref l i))) (skip (+ i 1)) i)))
         (b (let scan ((i a)) (if (and (< i n) (not (char-whitespace? (string-ref l i)))) (scan (+ i 1)) i))))
    (substring l a b)))
(define (bld-last-index-of s c)
  (let loop ((i (- (string-length s) 1)))
    (cond ((< i 0) #f) ((char=? (string-ref s i) c) i) (else (loop (- i 1))))))
(define (bld-starts-with? s pre)
  (and (>= (string-length s) (string-length pre))
       (string=? (substring s 0 (string-length pre)) pre)))

(define bld-osx-chez-lib-dir-flags
  (let ((flags #f))
    (lambda ()
      (unless flags (set! flags (bld-osx-lib-dir-flags bld-chez)))
      flags)))

;; The link fragment for one of the kernel's compression libraries: the archive's
;; path when one is reachable, else -l<lib>. WARN? says whether the fallback is
;; worth a word. It always is for lz4, which no OS ships, and on Linux for zlib;
;; on macOS libz is /usr/lib/libz.1.dylib, as much a part of the OS as libiconv,
;; so falling back to it there is unremarkable.
(define (bld-compression-lib lib warn?)
  (let ((archive (bld-static-archive lib)))
    (cond
      (archive (string-append (bld-sh-quote archive) " "))
      ;; a bare -llz4 finds nothing on a Mac: the keg is not on the default path.
      ((and bld-osx? (string=? lib "lz4")) (string-append (bld-osx-lz4-dynamic) " "))
      (else (when warn? (bld-warn-dynamic-lib! lib))
            (string-append "-l" lib " ")))))

;; The link fragment for one of the kernel's shared system libraries on Linux.
;; -l<lib> needs the unversioned lib<lib>.so, which only the -dev package
;; installs; a machine with a compiler but no uuid-dev (stock Ubuntu with
;; build-essential) has just libuuid.so.1, so every :static relink died with
;; "cannot find -luuid". The jolt binary doing the link needs those same
;; runtime libraries, so the versioned file is there wherever jolt runs: link
;; it by path when the -dev name does not resolve. `cc -print-file-name`
;; answers the name unchanged when the compiler's search path lacks it.
;; -l<lib> also resolves to lib<lib>.a, and the release build relies on that:
;; STATIC_DEPS (ci/glibc-floor-build.sh) deletes the .so symlinks so the
;; archives are what -l finds. So either one keeps the -l spelling.
(define (bld-system-lib lib sonames)
  (define (resolve name)
    (let ((p (bld-sh-capture (string-append (bld-cc) " " (bld-arch-flag)
                                            " -print-file-name=" name " 2>/dev/null"))))
      (and (> (string-length p) 0) (char=? (string-ref p 0) #\/) p)))
  (cond
    ((or (resolve (string-append "lib" lib ".so"))
         (resolve (string-append "lib" lib ".a")))
     (string-append "-l" lib " "))
    ((exists resolve sonames) => (lambda (p) (string-append (bld-sh-quote p) " ")))
    (else (string-append "-l" lib " "))))

;; Link flags. The kernel's lz4/zlib/ncurses deps, lz4 statically (see above).
;; The host branches double as the target flags for a non-cross build
;; (host = target).
(define (bld-link-libs)
  (cond
    ;; cross: the static lz4/zlib live in the pack (lib/), and the pack's
    ;; `link-libs` file lists the remaining -l/-framework flags — which depend on
    ;; how its kernel was configured (a cross kernel is often --disable-curses /
    ;; --disable-x11). JOLT_TARGET_LINK_LIBS overrides the whole string.
    ((bld-cross?)
     (or (getenv "JOLT_TARGET_LINK_LIBS")
         (string-append "-L" (bld-sh-quote (string-append (bld-target-pack) "/lib")) " "
           ;; one line of flags: a pack written one flag per line still splices
           ;; into the link command as a single line
           (let ((f (string-append (bld-target-pack) "/link-libs")))
             (if (file-exists? f)
                 (let ((ls (bld-string-lines-like (read-file-string f))))
                   (if (null? ls) ""
                       (fold-left (lambda (a l) (string-append a " " l)) (car ls) (cdr ls))))
                 "")))))
    ;; macOS: libncurses, libiconv and Foundation ship with the OS and stay
    ;; dynamic — they cannot be baked in. lz4 and zlib can, and are: lz4 because
    ;; the OS has none at all, zlib because the archive Chez built is right there
    ;; next to the kernel, which leaves the dependency list to things that are
    ;; genuinely part of macOS.
    (bld-osx?
     (string-append
       (bld-osx-chez-lib-dir-flags)
       (bld-compression-lib "lz4" #t)
       (bld-compression-lib "z" #f)
       "-lncurses -framework Foundation -liconv -lm"))
    ;; Windows (ta6nt, MinGW-w64 under MSYS2): the Chez kernel pulls in
    ;; compression, winsock, COM/UUID, and the registry.
    (bld-nt?
          ;; -static: a single-file exe (no libwinpthread/libgcc/lz4 DLL deps) —
     ;; required for a distributable binary and for TLS init consistency.
     ;; -lcrypt32: OpenSSL 3's static libcrypto.a calls the CryptoAPI certificate
     ;; store (CertOpenStore and the rest), so an app that links it as a :static
     ;; native could not link without it (jolt-lang/jolt#1206). -lbcrypt: OpenSSL
     ;; 4 seeds its RNG with BCryptGenRandom. An import library costs nothing
     ;; when nothing references it.
     "-static -llz4 -lz -lws2_32 -lcrypt32 -lbcrypt -lrpcrt4 -lole32 -luuid -ladvapi32 -luser32 -lshell32 -lm")
    ;; Linux: the Chez kernel pulls in compression (lz4/z), the expression
    ;; editor (ncurses + terminfo), threads, dlopen, libuuid, and clock_gettime.
    ;;
    ;; --exclude-libs keeps the terminal libraries OUT of the executable's
    ;; dynamic symbol table. -rdynamic puts everything else in, which is what
    ;; lets a statically linked native resolve through (load-shared-object #f) —
    ;; but exporting ncurses is actively harmful. The executable is searched
    ;; before any dlopen'd library, so a jolt program that binds a real ncurses
    ;; through the FFI has that library's own calls (_nc_setupterm and the rest)
    ;; bound back into the kernel's copy, which is a different build with a
    ;; different TERMINAL layout: the terminfo entry fails to parse, or initscr
    ;; segfaults on the mismatch. Naming the archives costs nothing when they
    ;; resolve to shared libraries instead — ld ignores an --exclude-libs name
    ;; it did not link.
    (else
     (string-append
       ;; -L the csv dir the kernel itself comes from: Chez ships liblz4.a /
       ;; libz.a there, so -llz4 -lz resolve on a machine with no lz4/zlib
       ;; development packages. (bld-csv-dir), not bld-host-csv-dir — every
       ;; caller of bld-link-libs takes -I and libkernel.a from the same
       ;; place, which for a cross build is the TARGET pack, not this host.
       "-L" (bld-sh-quote (bld-csv-dir)) " "
       ;; liblz4.a/libz.a join the list for a milder version of the same reason:
       ;; the executable is searched before any dlopen'd library, so exporting a
       ;; baked-in deflate/LZ4_decompress means an FFI-loaded libpng, libssl or
       ;; libsqlite3 calls THIS copy instead of the one it was built against.
       ;; ld matches these by basename, so naming the archives by absolute path
       ;; above changes nothing here.
       "-Wl,--exclude-libs,libncurses.a:libncursesw.a:libtinfo.a:liblz4.a:libz.a "
       ;; lz4 and zlib by archive path rather than -llz4 -lz: the -L above
       ;; already preferred the csv archives over any system .so, but only as a
       ;; side effect of search order, so a Chez installed without them silently
       ;; produced a binary with runtime compression dependencies. Naming them
       ;; says so, and their absence is now a warning rather than silence. Falls
       ;; back to -l (the -L above, then LIBRARY_PATH, then the system dirs).
       (bld-compression-lib "lz4" #t)
       (bld-compression-lib "z" #t)
       (bld-system-lib "ncurses" '("libncurses.so.6" "libncurses.so.5"))
       (bld-system-lib "tinfo" '("libtinfo.so.6" "libtinfo.so.5"))
       "-ldl -lm -lpthread "
       (bld-system-lib "uuid" '("libuuid.so.1"))
       "-lrt"
       ;; bionic's libc has no iconv, and Chez's Linux sources compile their
       ;; iconv support unconditionally, so a Termux kernel's libkernel.a
       ;; carries libiconv_open/close: without -liconv the final link dies on
       ;; both. glibc/musl are untouched — they carry iconv in libc and there
       ;; is no libiconv.so to name.
       (if (bld-bionic?) " -liconv" "")))))

;; --- optional built-binary startup profile ----------------------------------
;; JOLT_STARTUP_PROFILE=1 reports wall time, process CPU, collections,
;; reclaimed GC bytes, and current heap size at coarse runtime/app boundaries.
;; The definitions use Chez primitives only, so they can run before Jolt's runtime is initialized.
;; Calls stay in every built image but return immediately when the variable is
;; absent; this keeps one binary usable for normal runs and startup diagnosis.
(define (bld-emit-startup-profile-preamble out)
  (put-string out
    "(define jolt-startup-profile? (and (getenv \"JOLT_STARTUP_PROFILE\") #t))\n\
(define jolt-startup-profile-start-real\n\
  (and jolt-startup-profile? (real-time)))\n\
(define jolt-startup-profile-last-real jolt-startup-profile-start-real)\n\
(define jolt-startup-profile-last-cpu\n\
  (and jolt-startup-profile? (cpu-time)))\n\
(define jolt-startup-profile-initial-stats\n\
  (and jolt-startup-profile? (statistics)))\n\
(define jolt-startup-profile-last-collections\n\
  (and jolt-startup-profile?\n\
       (sstats-gc-count jolt-startup-profile-initial-stats)))\n\
(define jolt-startup-profile-last-gc-bytes\n\
  (and jolt-startup-profile?\n\
       (sstats-gc-bytes jolt-startup-profile-initial-stats)))\n\
(define (jolt-startup-profile-mark! label)\n\
  (when jolt-startup-profile?\n\
    (let* ((now-real (real-time))\n\
           (now-cpu (cpu-time))\n\
           (now-stats (statistics))\n\
           (now-collections (sstats-gc-count now-stats))\n\
           (now-gc-bytes (sstats-gc-bytes now-stats)))\n\
      (display\n\
        (string-append\n\
          \"jolt startup: [profile] scheme \" label\n\
          \"   wall \" (number->string (- now-real jolt-startup-profile-last-real)) \" ms\"\n\
          \"   cpu \" (number->string (- now-cpu jolt-startup-profile-last-cpu)) \" ms\"\n\
          \"   gc \" (number->string (- now-collections jolt-startup-profile-last-collections))\n\
          \"   gc-reclaimed \" (number->string (- now-gc-bytes jolt-startup-profile-last-gc-bytes)) \" bytes\"\n\
          \"   heap \" (number->string (current-memory-bytes)) \" bytes\"\n\
          \"   (cumulative \" (number->string (- now-real jolt-startup-profile-start-real)) \" ms)\\n\")\n\
        (current-error-port))\n\
      (let ((after-stats (statistics)))\n\
        (set! jolt-startup-profile-last-real (real-time))\n\
        (set! jolt-startup-profile-last-cpu (cpu-time))\n\
        (set! jolt-startup-profile-last-collections (sstats-gc-count after-stats))\n\
        (set! jolt-startup-profile-last-gc-bytes (sstats-gc-bytes after-stats))))))\n"))

(define (bld-startup-profile-form label)
  (string-append "(jolt-startup-profile-mark! " (ei-str-lit label) ")"))

(define (bld-emit-startup-profile-mark! out label)
  (put-string out (bld-startup-profile-form label))
  (put-string out "\n"))

(define (bld-runtime-entry-label entry)
  (cond
    ((symbol? entry) (symbol->string entry))
    ((bld-load-path entry) => (lambda (path) path))
    (else entry)))

;; --- runtime manifest (mirrors host/chez/cli.ss's load order) ---------------
;; A line is either literal Scheme text to inline, or a tag whose emission the build
;; controls: 'prelude (the clojure.core blob, replaced by the shaken core under
;; tree-shake), 'image + 'ondemand + 'compile-eval (the compiler and scripts,
;; dropped for a no-eval app).
;; Tagging keeps the splice/drop decisions off fragile substring matching.
(define bld-runtime-manifest
  (list
    ;; rt.ss loads the adapter, locks.ss and fibers.ss itself. Listing one here too
    ;; would put a second copy of it in every built binary.
    "(load \"host/chez/rt.ss\")"
    "(set-chez-ns! \"clojure.core\")"
    'prelude
    "(load \"host/chez/post-prelude.ss\")"
    "(load \"host/chez/post-prelude-str.ss\")"
    "(set-chez-ns! \"user\")"
    "(load \"host/chez/host-contract.ss\")"
    'image
    'ondemand
    'compile-eval
    "(load \"host/chez/cli-core.ss\")"
    "(load \"host/chez/png.ss\")"
    "(load \"host/chez/loader.ss\")"
    "(load \"host/chez/diagnostic-render.ss\")"
    "(load \"host/chez/spawn.ss\")"
    "(load \"host/chez/java/ffi.ss\")"
    (string-append "(set-source-roots! " (ldr-install-roots-str) ")")))

(define bld-tagged-loads
  '((prelude . "(load \"host/chez/seed/prelude.ss\")")
    (image . "(load \"host/chez/seed/image.ss\")")
    (ondemand . "(load \"host/chez/ondemand.ss\")")
    (compile-eval . "(load \"host/chez/compile-eval.ss\")")))

;; A single-line top-level `(load "PATH")` -> PATH, else #f. Only STRING-LITERAL
;; loads count (a `(load so)` runtime form must not be mistaken for a manifest
;; directive — it once tripped this into an error branch referencing an unbound
;; `die`). Bounded: each quote scan checks end-of-string; a missing close quote
;; yields #f (line not a recognized directive) rather than a crash.
(define (bld-load-path line)
  (let ((s (let trim ((i 0) (n (string-length line)))
             (if (and (< i n) (memv (string-ref line i) '(#\space #\tab)))
                 (trim (+ i 1) n)
                 (if (< i n) (substring line i n) "")))))
    (and (>= (string-length s) 8)                 ; "(load \"" minimum
         (string=? (substring s 0 6) "(load ")
         (char=? (string-ref s 6) #\")            ; only string-literal loads
         (let ((end (string-length s)))
           (let ((q2 (let scan ((i 7))
                       (if (>= i end) #f
                           (if (char=? (string-ref s i) #\") i (scan (+ i 1)))))))
             (and q2 (substring s 7 q2)))))))

;; (lazy-load "PATH") lines: a host shim that loads on first reference
;; (lazy-shims.ss). Same rules as bld-load-path — a single-line top-level form
;; with a string literal — so a call that merely mentions lazy-load is not one.
(define (bld-lazy-load-path line)
  (let ((s (let trim ((i 0) (n (string-length line)))
             (if (and (< i n) (memv (string-ref line i) '(#\space #\tab)))
                 (trim (+ i 1) n)
                 (if (< i n) (substring line i n) "")))))
    (and (>= (string-length s) 13)                ; "(lazy-load \"" minimum
         (string=? (substring s 0 11) "(lazy-load ")
         (char=? (string-ref s 11) #\")
         (let ((end (string-length s)))
           (let ((q2 (let scan ((i 12))
                       (if (>= i end) #f
                           (if (char=? (string-ref s i) #\") i (scan (+ i 1)))))))
             (and q2 (substring s 12 q2)))))))

;; What a (lazy-load "PATH") line becomes in what the build emits:
;;   'source   — itself: a dev image (make-devboot.ss) loads the file from the
;;               checkout on first reference, as a source boot does;
;;   'binary   — (lazy-load "PATH" 'built): the jolt binary, which carries the
;;               file as an embedded fasl (build-jolt.ss) and has no checkout;
;;   a procedure of PATH — a `jolt build` program: the file inlined where the form
;;               stood when it answers #t (the program names something the file
;;               provides, bld-lazy-shims-for-app), else the 'built form, which
;;               reports the class as left out if anything reaches it.
(define bld-lazy-shims-mode 'source)
(define (bld-emit-lazy-load! path out depth)
  (let ((include? (and (procedure? bld-lazy-shims-mode) (bld-lazy-shims-mode path))))
    (cond
      (include?
       (bld-inline-line (string-append "(load \"" path "\")") out depth)
       (let ((l (string-append "(lazy-shim-inlined! \"" path "\")\n")))
         (put-string out l)
         (bld-segment-count! out (string-length l))))
      (else
       (let ((l (if (eq? bld-lazy-shims-mode 'source)
                    (string-append "(lazy-load \"" path "\")\n")
                    (string-append "(lazy-load \"" path "\" 'built)\n"))))
         (put-string out l)
         (bld-segment-count! out (string-length l)))))))

;; The lazy files a `jolt build` program carries: every one when it keeps the
;; compiler (it can eval anything), else those whose triggers — a class, a static
;; member, a method name (lazy-shims-index.ss) — appear as a string literal in the
;; program's emitted code, which is how the back end spells every class and member
;; reference, and a var's name, which is how it spells a var reference. The
;; runtime's own code reaches no lazy class by name (tools/lazy-shims-gen.ss rule
;; "eager-name"), so the program's code is the whole question. A file kept here
;; loads at its place in the boot, not on first use, so a var it re-roots
;; (nio-watch.ss's __close) has its final root before any direct-linked site
;; hoists it.
(define (bld-lazy-shims-for-app app-strs keep-all?)
  (if keep-all?
      (lambda (path) #t)
      (let ((lits (make-hashtable string-hash string=?)))
        (for-each (lambda (s) (bld-string-literals! s lits)) app-strs)
        (let ((keep (make-hashtable string-hash string=?)))
          (define (named? row)
            (exists (lambda (n) (hashtable-ref lits n #f))
                    (append (lazy-shim-row-field row 'classes)
                            (map cadr (lazy-shim-row-field row 'statics))
                            (lazy-shim-row-field row 'methods)
                            ;; a var reference is emitted as its ns and name literals
                            (map bld-var-key-name (lazy-shim-row-field row 'vars)))))
          ;; a kept file's deps are kept with it: it names their definitions as it loads
          (define (keep! path)
            (unless (hashtable-ref keep path #f)
              (hashtable-set! keep path #t)
              (let ((row (hashtable-ref lazy-shim-index-tbl path #f)))
                (when row (for-each keep! (lazy-shim-row-field row 'deps))))))
          (vector-for-each
            (lambda (path)
              (when (named? (hashtable-ref lazy-shim-index-tbl path #f)) (keep! path)))
            (hashtable-keys lazy-shim-index-tbl))
          ;; a file the index does not know: keep it
          (lambda (path)
            (or (not (hashtable-ref lazy-shim-index-tbl path #f))
                (hashtable-ref keep path #f)))))))
(define (bld-var-key-name k)
  (let loop ((i 0))
    (cond ((= i (string-length k)) k)
          ((char=? (string-ref k i) #\/) (substring k (+ i 1) (string-length k)))
          (else (loop (+ i 1))))))
;; Every string literal in Scheme source text S, into table H. Enough of the
;; reader for emitted code: "…" with \ escapes, #\c characters skipped, ; comments.
(define (bld-string-literals! s h)
  (let ((n (string-length s)))
    (let loop ((i 0))
      (when (< i n)
        (let ((c (string-ref s i)))
          (cond
            ((and (char=? c #\#) (< (+ i 1) n) (char=? (string-ref s (+ i 1)) #\\)) (loop (+ i 3)))
            ((char=? c #\;) (let skip ((j i)) (if (or (>= j n) (char=? (string-ref s j) #\newline)) (loop j) (skip (+ j 1)))))
            ((char=? c #\")
             (let str ((j (+ i 1)) (esc #f))
               (cond ((>= j n) (loop j))
                     ((char=? (string-ref s j) #\\) (str (+ j 2) #t))
                     ((char=? (string-ref s j) #\")
                      (unless esc (hashtable-set! h (substring s (+ i 1) j) #t))
                      (loop (+ j 1)))
                     (else (str (+ j 1) esc)))))
            (else (loop (+ i 1)))))))))

;; runtime source for PATH: from the binary's embedded store if present (a
;; self-contained jolt building an app, with no jolt checkout on disk), else read
;; from disk (running from a source checkout). build-jolt embeds every runtime
;; .ss the manifest inlines, so `build` never touches the filesystem for them.
(define (bld-source-string path)
  (let ((emb (embedded-resource-ref path)))
    (cond ((string? emb) emb)
          ;; source embeds are UTF-8 bytevectors since the heap-size work —
          ;; missing this arm sent the standalone binary's `build` to disk for
          ;; host/chez/*.ss, which only exists inside a checkout (v0.4.0
          ;; release-smoke failure on all three platforms).
          ((bytevector? emb) (utf8->string emb))
          (else (read-file-string path)))))

(define (bld-string-lines s)
  ;; a line drops its trailing \r: a CRLF checkout (Windows git autocrlf) must
  ;; parse identically to an LF one — the stdlib-fasl manifest read through
  ;; here failed set-equality on Windows with every name carrying \r.
  (let ((n (string-length s)))
    (define (slice start end)
      (let ((end (if (and (> end start) (char=? (string-ref s (- end 1)) #\return))
                     (- end 1) end)))
        (substring s start end)))
    (let loop ((i 0) (start 0) (acc '()))
      (cond ((>= i n) (reverse (if (> i start) (cons (slice start i) acc) acc)))
            ((char=? (string-ref s i) #\newline)
             (loop (+ i 1) (+ i 1) (cons (slice start i) acc)))
            (else (loop (+ i 1) start acc))))))

(define (bld-file-lines path) (bld-string-lines (bld-source-string path)))

;; Build-time diagnostic. The runtime manifest carries one startup-profile mark
;; per ENTRY, so "host/chez/rt.ss" is a single 64ms line hiding the ~40 files it
;; transitively loads — enough to say the runtime is expensive, not enough to say
;; which part. JOLT_PROFILE_INLINE=1 at BUILD time emits a mark after each inlined
;; file, turning that one line into a per-file breakdown. Off by default: a
;; shipped binary carries the coarse set, and each mark costs a statistics call.
(define bld-profile-inline? (and (getenv "JOLT_PROFILE_INLINE") #t))

;; --- boot image segments ----------------------------------------------------
;; A vfasl boot is loaded one image segment at a time, each decompressed into a
;; buffer that lives beside the static image it is building, and
;; vfasl-convert-file folds every entry it can into ONE segment. The runtime
;; was one segment: 60MB of buffer next to 62MB of image, a boot peak of 2.2x
;; jolt's live heap (and 2.5x a closed-world app's). The converter closes a
;; segment at an entry that mentions the symbol $install-library-entry (Chez
;; s/vfasl.ss fasl-can-combine?, which documents that a non-boot mention only
;; costs sharing), so bld-emit-runtime puts a top-level define naming it at a
;; form boundary every BLD-SEGMENT-SOURCE-BYTES of emitted source. Collections
;; clear the buffer (mkgc.ss), Chez compacts before each segment, and an
;; oversize chunk is freed once it empties (chez-patches/0002), so the peak is
;; one segment's buffer. On a stock kernel that buffer is a heap bytevector,
;; freed by the compaction before the next segment, and the static image placed
;; around it keeps the holes: a closed-world hello's boot held some 700 empty
;; segments (11MB) on bionic. jolt's kernel uncompresses a boot entry outside
;; the heap instead (chez-patches/0003), which took 5.4MB off that boot's peak.
;;
;; A segment's image is placed as ONE contiguous block. At 1MB of source that
;; block was 289 segments (4.6MB), more than a standard 129-segment (2MB) chunk,
;; so when the free segments the earlier buffers left were fragmented it took a
;; fresh oversize chunk and the fragments stayed held. Which way it went was
;; layout luck: 28 comment lines in records-interop.ss moved a closed-world
;; hello's boot peak from 43MB to 47MB, and jolt held a 12MB chunk with one
;; segment in use. At 256KB a block is ~1.2MB and fits a standard chunk: the
;; same app peaks at 41MB whatever the layout, for 0.3MB more binary (1.5%
;; on jolt itself) and under 2% on startup. Each app unit is segmented the same
;; way, between its declarations and init chunks (bld-emit-app-unit!). The app
;; half keeps inspector information, so its blocks are bigger for the same
;; source: 3.1-3.8MB for a 1.3MB closed-world app unit on tpb32b.
(define bld-segment-source-bytes (* 256 1024))
(define bld-segment-out #f)        ; the port being segmented (runtime or an app unit)
(define bld-segment-pending 0)     ; source bytes emitted since the last break
(define (bld-segment-count! out n)
  (when (eq? out bld-segment-out)
    (set! bld-segment-pending (+ bld-segment-pending n))))
;; At a top-level boundary of OUT: end the segment if it is full.
(define (bld-segment-break! out)
  (when (and (eq? out bld-segment-out) (>= bld-segment-pending bld-segment-source-bytes))
    (set! bld-segment-pending 0)
    (put-string out "(define jolt-boot-segment-break '$install-library-entry)\n")))

;; Does LINE leave its file at a top-level boundary? Breaks only at file ends
;; could not keep segments near the size above: a large file overshot it by its
;; whole length. ST is the file's reader state carried across lines,
;; #(depth mode block-depth): mode is code, string, or bar (a |symbol|). A line
;; ending in a quote, quasiquote, unquote or datum-comment prefix is not a
;; boundary, since its datum is on the next line. A break placed inside a string
;; would change the string without failing the compile, so every inlined file
;; must end clean (bld-form-state-clean?) or the build stops.
(define (bld-make-form-state) (vector 0 'code 0))
(define (bld-form-state-clean? st)
  (and (eqv? (vector-ref st 0) 0) (eq? (vector-ref st 1) 'code) (eqv? (vector-ref st 2) 0)))
(define (bld-scan-line! st line)
  (let ((n (string-length line)))
    (let loop ((i 0) (depth (vector-ref st 0)) (mode (vector-ref st 1))
               (blk (vector-ref st 2)) (last #f))
      (define (done)
        (vector-set! st 0 depth) (vector-set! st 1 mode) (vector-set! st 2 blk)
        (and (fx= depth 0) (eq? mode 'code) (fx= blk 0)
             (not (memv last '(#\' #\` #\, #\@ #\;)))))
      (define (at? j c) (and (fx< j n) (char=? (string-ref line j) c)))
      (if (fx>= i n)
          (done)
          (let ((c (string-ref line i)))
            (cond
              ((fx> blk 0)
               (cond ((and (char=? c #\|) (at? (fx+ i 1) #\#)) (loop (fx+ i 2) depth mode (fx- blk 1) last))
                     ((and (char=? c #\#) (at? (fx+ i 1) #\|)) (loop (fx+ i 2) depth mode (fx+ blk 1) last))
                     (else (loop (fx+ i 1) depth mode blk last))))
              ((eq? mode 'string)
               (cond ((char=? c #\\) (loop (fx+ i 2) depth mode blk last))
                     ((char=? c #\") (loop (fx+ i 1) depth 'code blk #\"))
                     (else (loop (fx+ i 1) depth mode blk last))))
              ((eq? mode 'bar)
               (cond ((char=? c #\\) (loop (fx+ i 2) depth mode blk last))
                     ((char=? c #\|) (loop (fx+ i 1) depth 'code blk #\|))
                     (else (loop (fx+ i 1) depth mode blk last))))
              ((char=? c #\;) (done))
              ((char=? c #\") (loop (fx+ i 1) depth 'string blk c))
              ((char=? c #\|) (loop (fx+ i 1) depth 'bar blk c))
              ((char=? c #\#)
               (cond ((at? (fx+ i 1) #\|) (loop (fx+ i 2) depth mode 1 last))
                     ;; a char literal: its first char is never a delimiter
                     ((at? (fx+ i 1) #\\) (loop (fx+ i 3) depth mode blk #\a))
                     ((at? (fx+ i 1) #\;) (loop (fx+ i 2) depth mode blk #\;))
                     (else (loop (fx+ i 1) depth mode blk c))))
              ((memv c '(#\( #\[)) (loop (fx+ i 1) (fx+ depth 1) mode blk c))
              ((memv c '(#\) #\])) (loop (fx+ i 1) (fx- depth 1) mode blk c))
              ((memv c '(#\space #\tab)) (loop (fx+ i 1) depth mode blk last))
              (else (loop (fx+ i 1) depth mode blk c))))))))

;; Emit one line to OUT, recursively inlining a `(load ...)` of a repo file.
(define (bld-inline-line line out depth)
  (when (> depth 50) (error 'jolt-build "load nesting too deep"))
  (let ((p (bld-load-path line)) (lp (bld-lazy-load-path line)))
    (cond
      (lp (bld-emit-lazy-load! lp out depth))
      (p
       (let ((st (bld-make-form-state)))
         ;; a full segment ends at the first top-level boundary, not the file's end
         (for-each (lambda (l)
                     (bld-inline-line l out (+ depth 1))
                     (when (bld-scan-line! st l) (bld-segment-break! out)))
                   (bld-file-lines p))
         (unless (bld-form-state-clean? st)
           (error 'jolt-build "lost track of top-level forms (segment breaks) in" p st))
         (when bld-profile-inline?
           (bld-emit-startup-profile-mark! out (string-append "inlined " p)))
         ;; the end of an inlined file is a top-level boundary (the profile
         ;; mark above relies on the same)
         (bld-segment-break! out)))
      (else
       (put-string out line) (put-string out "\n")
       (bld-segment-count! out (+ (string-length line) 1))))))

;; --- lazy units of the seed (#2196) -------------------------------------------
;; Keep the compiler in the static boot image. Strict evaluation needs it even
;; for a small -e, and loading it from a fasl would charge its code against the
;; user's heap ceiling. Only the prelude tools load on demand (#2196).
;;
;; BLD-SEED-SPLIT-DIR, when set, is where each unit's forms go, as NAME.scm;
;; build-jolt.ss compiles them to the embedded fasls "lazy:NAME". #f, the default,
;; inlines the whole seed: an app build, the dev and gate boots.
(define bld-seed-split-dir #f)
(define (bld-seed-unit-scm name) (string-append bld-seed-split-dir "/" name ".scm"))
(define bld-prelude-tools-namespaces '("clojure.pprint" "clojure.repl" "clojure.main"))
(define (bld-prelude-tools-ns? nm) (and (member nm bld-prelude-tools-namespaces) #t))
(define (bld-image-text-index hay needle)
  (let ((hn (string-length hay)) (nn (string-length needle)))
    (let loop ((i 0))
      (cond ((> (+ i nn) hn) #f)
            ((and (char=? (string-ref hay i) (string-ref needle 0))
                  (string=? (substring hay i (+ i nn)) needle))
             i)
            (else (loop (+ i 1)))))))
;; The text of TEXT from START up to the first STOP character.
(define (bld-text-until text start stop)
  (let loop ((j start))
    (if (or (>= j (string-length text)) (char=? (string-ref text j) stop))
        (substring text start j)
        (loop (+ j 1)))))
;; Prelude: the namespace of the first thing a top-level form defines, or #f for
;; a form that defines nothing. The prelude opens no namespaces; each definition
;; names its own.
(define bld-prelude-def-marks
  '(("def-var-with-meta! \"" . #\") ("def-var! \"" . #\") ("declare-var! \"" . #\")
    ("def-var-linked! \"" . #\") ("(define jv$" . #\/) ("\"jfn$" . #\/)))
(define (bld-prelude-form-ns text)
  (let loop ((ms bld-prelude-def-marks) (best #f) (best-ns #f))
    (if (null? ms)
        best-ns
        (let ((i (bld-image-text-index text (caar ms))))
          (if (and i (or (not best) (< i best)))
              (loop (cdr ms) i (bld-text-until text (+ i (string-length (caar ms))) (cdar ms)))
              (loop (cdr ms) best best-ns))))))
;; Does TEXT name namespace NM: a direct-linked global, or NM as a string
;; argument (a var by name, a doc attach)?
(define (bld-text-names-ns? text nm)
  (or (bld-image-text-index text (string-append "jv$" nm "/"))
      (bld-image-text-index text (string-append "\"" nm "\" \""))
      (bld-image-text-index text (string-append "\"" nm "\")"))))
;; Keep the tools' definitions and doc attaches together. A boot form that
;; defines something else must not refer to a var that has yet to load.
(define (bld-emit-seed-split! line out name)
  (let ((path (bld-load-path line))
        (unit (open-output-file (bld-seed-unit-scm name) 'replace))
        (st (bld-make-form-state))
        (cur #f) (form '()) (unit-nses '()) (eager '()) (adopted '()))
    (for-each
      (lambda (l)
        (set! form (cons l form))
        (when (bld-scan-line! st l)
          (let* ((text (apply string-append (map (lambda (x) (string-append x "\n")) (reverse form))))
                 (nm (bld-prelude-form-ns text)))
            (set! form '())
            (when nm (set! cur nm))
            (if (and cur (bld-prelude-tools-ns? cur))
                (begin
                  (unless (member cur unit-nses) (set! unit-nses (cons cur unit-nses)))
                  (put-string unit text))
                (set! eager (cons (cons text nm) eager))))))
      (bld-file-lines path))
    (unless (and (null? form) (bld-form-state-clean? st))
      (error 'jolt-build "lost track of top-level forms splitting" path))
    (when (null? unit-nses)
      (error 'jolt-build (string-append "no forms of the lazy unit " name " in") path))
    (for-each
      (lambda (e)
        (let* ((text (car e))
               (named (filter (lambda (nm) (bld-text-names-ns? text nm)) unit-nses)))
          (cond
            ((null? named)
             (put-string out text)
             (bld-segment-count! out (string-length text))
             (bld-segment-break! out))
            ((not (cdr e))
             (set! adopted (cons text adopted)))
            (else
             (error 'jolt-build
                    (string-append "a form left in the boot names " (car named)
                                   ", which the binary loads only with the lazy unit "
                                   name "; move what it uses out of that namespace or"
                                   " the form into the unit"))))))
      (reverse eager))
    (for-each (lambda (text) (put-string unit text)) (reverse adopted))
    (close-port unit)
    (put-string out (string-append "(register-lazy-ns-unit! " (ei-str-lit name) " '("))
    (for-each (lambda (nm) (put-string out (ei-str-lit nm)) (put-string out " "))
              (reverse unit-nses))
    (put-string out "))\n")
    (bld-segment-break! out)))

;; Inline the runtime manifest, dispatching on the manifest tags. core-strs (the
;; shaken clojure.core defs, or #f) replaces the 'prelude blob; drop-compiler? (a
;; closed AOT app that never compiles from source) omits 'image +
;; 'ondemand + 'compile-eval, the compiler and script evaluator.
(define (bld-emit-runtime out drop-compiler? core-strs)
  (set! bld-segment-out out)
  (set! bld-segment-pending 0)
  (bld-emit-startup-profile-preamble out)
  (bld-emit-startup-profile-mark! out "runtime begin")
  (for-each
    (lambda (entry)
      (let ((emitted?
              (cond
                ((eq? entry 'prelude)
                 (if core-strs
                     (begin
                       (for-each (lambda (s)
                                   (put-string out s) (put-string out "\n")
                                   (bld-segment-count! out (+ (string-length s) 1))
                                   (bld-segment-break! out))
                                 core-strs)
                       #t)
                     (begin
                       (if bld-seed-split-dir
                           (bld-emit-seed-split! (cdr (assq 'prelude bld-tagged-loads)) out
                                                 "prelude-tools")
                           (bld-inline-line (cdr (assq 'prelude bld-tagged-loads)) out 0))
                       #t)))
                ((memq entry '(image ondemand compile-eval))
                 (and (not drop-compiler?)
                      (begin (bld-inline-line (cdr (assq entry bld-tagged-loads)) out 0)
                             #t)))
                (else
                 (bld-inline-line entry out 0)
                 #t))))
        (when emitted?
          (bld-emit-startup-profile-mark!
            out
            (string-append "runtime " (bld-runtime-entry-label entry))))))
    bld-runtime-manifest)
  (set! bld-segment-out #f))

;; --- app emission -----------------------------------------------------------
;; Re-emit one app namespace to a list of Scheme strings: run-passes (const-fold +
;; numeric-annotate in every mode; inference also in release/optimized; inline +
;; scalar-replace additionally with direct-link) and stay strict — a form that
;; fails to emit must fail the build, not vanish.
;; The loop itself is emit-image's ei-emit-ns* (optimize? #t, guard? #f).
(define (bld-emit-ns ns-name src) (ei-emit-ns* ns-name src #t #f))

;; --- whole-program inference pre-pass ---------------------------------------
;; Analyze every app form (all namespaces, deps-first) to IR and run the
;; closed-world param-type fixpoint, so each fn's param types pick up the record
;; types its callers pass. The per-ns emit below then bare-indexes field reads and
;; devirtualizes protocol calls at those sites (the back end reads the resulting
;; :hint/:devirt annotations). Optimized builds only; registries come from the
;; runtime tables populated as the app loaded.
(define jolt-wp-infer!             (var-deref "jolt.passes.types.whole" "wp-infer!"))
(define jolt-wp-explain!           (var-deref "jolt.passes.types.whole" "wp-explain!"))
(define jolt-wp-converged?         (var-deref "jolt.passes.types.whole" "wp-converged?"))
(define jolt-wp-held-vars          (var-deref "jolt.passes.types.program" "held-vars"))
(define jolt-wp-redefined          (var-deref "jolt.passes.types.program" "redefined"))
(define jolt-wp-mark-held          (var-deref "jolt.passes.types.program" "mark-held"))
(define jolt-wp-program-unit       (var-deref "jolt.passes.types.defs" "program-unit"))
(define jolt-wp-check-in-program   (var-deref "jolt.passes.types.defs" "check-in-program"))
(define jolt-wp-new-unit           (var-deref "jolt.passes.types" "new-unit"))
(define jolt-wp-set-record-shapes! (var-deref "jolt.passes.types" "set-record-shapes!"))
(define jolt-wp-set-proto-methods! (var-deref "jolt.passes.types" "set-protocol-methods!"))
(define jolt-wp-host-record-shapes (var-deref "jolt.host" "record-shapes"))
(define jolt-wp-host-proto-methods (var-deref "jolt.host" "protocol-methods"))
(define jolt-contagion-prepass!      (var-deref "jolt.backend-scheme" "contagion-prepass!"))
(define jolt-contagion-prepass-done! (var-deref "jolt.backend-scheme" "contagion-prepass-done!"))
(define jolt-reset-clone-prepass!    (var-deref "jolt.backend-scheme" "reset-clone-prepass!"))

;; APP-STRS regrouped by namespace from SIZES ((ns . form-count) …, in order), or
;; one group named for ENTRY when the sizes are absent or do not account for every
;; string (a shaken app).
(define (bld-group-app-strs app-strs sizes entry)
  (if (and sizes (= (length app-strs) (apply + (map cdr sizes))))
      (let loop ((ss sizes) (rest app-strs) (acc '()))
        (if (null? ss)
            (reverse acc)
            (let take ((n (cdar ss)) (r rest) (g '()))
              (if (= n 0)
                  (loop (cdr ss) r (if (null? g) acc (cons (cons (caar ss) (reverse g)) acc)))
                  (take (- n 1) (cdr r) (cons (car r) g))))))
      (list (cons entry app-strs))))

;; --- per-namespace name counters (#1059) --------------------------------------
;; The build caches one compiled unit per namespace, keyed on the unit's text, so
;; that text has to depend on the namespace and what it sees, not on how many
;; generated names were used before it. Four counters feed emitted names:
;;
;;   the unit's label and inline-rename counters  lexical names only: restart at 0
;;   the analyzer's name counter                  lexical, or qualified by the
;;                                                compile ns: one base per PHASE,
;;                                                so the wp walk and the emit walk's
;;                                                re-analysis never reuse a name
;;   clojure.core/gensym, and the reader's        unqualified, and a macro can make
;;   #() / syntax-quote auto-gensyms              a global of one: a base per
;;                                                namespace, distinct in this build.
;;                                                The walks re-read each file and
;;                                                re-evaluate its macro definitions,
;;                                                so a template's auto-gensyms come
;;                                                from these reads
;;   the backend's per-ns anon-literal counter    qualified by the namespace: one
;;                                                base, restarted per namespace
;;
;; Every base sits above 2^40, past anything the in-process load before the build
;; reached, so no name made here repeats one made there.
(define bld-name-base (expt 2 40))
(define bld-gensym-slots (make-hashtable string-hash string=?))
(define bld-gensym-slot-owner (make-eqv-hashtable))
(define (bld-gensym-slot ns)
  (or (hashtable-ref bld-gensym-slots ns #f)
      (let probe ((slot (fxlogand (aot-content-hash ns) #x7FFFF)))
        (if (hashtable-ref bld-gensym-slot-owner slot #f)
            (probe (fxlogand (fx+ slot 1) #x7FFFF))
            (begin (hashtable-set! bld-gensym-slot-owner slot ns)
                   (hashtable-set! bld-gensym-slots ns slot)
                   slot)))))
(define (bld-seed-name-counters! ns phase)
  (let ((unit (ei-unit))
        (phase-off (if (eq? phase 'emit) (expt 2 20) 0)))
    ((var-deref "clojure.core" "reset!") (jolt-get unit (keyword #f "gensym-counter")) 0)
    ((var-deref "clojure.core" "reset!") (jolt-get unit (keyword #f "fresh-counter")) 0)
    ((var-deref "jolt.analyzer" "set-name-counter!")
     (+ bld-name-base (if (eq? phase 'emit) (expt 2 39) 0)))
    ;; clojure.core/gensym and the reader's three (#() params, a read `,
    ;; a compiled `): each a quarter of the namespace's range for the phase
    (let ((base (+ bld-name-base (* (bld-gensym-slot ns) (expt 2 21)) phase-off)))
      (set! jolt-gensym-counter base)
      (set! rdr-anon-counter (+ base (expt 2 18)))
      (set! rdr-sq-gensym-counter (+ base (* 2 (expt 2 18))))
      (set! hc-sq-gensym-counter (+ base (* 3 (expt 2 18)))))
    ;; anon literals outside a def: named per namespace, counted from where the
    ;; load left off unless seeded
    ((var-deref "jolt.backend-scheme" "seed-fnsrc-ns-counter!") ns bld-name-base)))

;; JOLT_WP_MAX_ROUNDS: the fixpoint's round cap, to exercise a build that does not
;; converge. #f when unset; anything but a non-negative integer stops the build.
(define (bld-wp-max-rounds)
  (let ((s (getenv "JOLT_WP_MAX_ROUNDS")))
    (and s
         (let ((n (string->number s 10)))
           (if (and n (exact? n) (integer? n) (>= n 0))
               n
               (error 'jolt-build "JOLT_WP_MAX_ROUNDS must be a non-negative integer" s))))))

;; A procedure that answers a node of the program with the vars the program holds marked
;; in it (jolt.passes.types.program held-vars, mark-held). ALL is its nodes, NAMED the keys
;; of the vars it reaches by a literal name. A program that is OPEN runs code the build
;; cannot see, which can also replace any record's factory where calls go through vars; a
;; linked call of one makes the record in place.
(define (bld-held-marker all named open?)
  (let* ((all-vec (apply jolt-vector all))
         (factories (if (and open? (not hc-direct-link?))
                        (seq->list (jolt-keys (jolt-wp-host-record-shapes #f)))
                        '()))
         (held (fold-left jolt-conj
                          (jolt-wp-held-vars all-vec (apply jolt-vector (append named factories)) open?)
                          (seq->list (jolt-seq (jolt-wp-redefined all-vec)))))
         (marked (make-eq-hashtable)))
    (if (jolt-truthy? (jolt-empty? held))
        (lambda (node) node)
        (lambda (node)
          (or (hashtable-ref marked node #f)
              (let ((m (jolt-wp-mark-held held node)))
                (hashtable-set! marked node m)
                m))))))

;; What checks a form of the program whose forms are NODES, in load order, by all its
;; definitions (jolt.passes.types.defs). CLOSED? when no other code can give one of its
;; vars another value. #f when the checker fails: it must not fail a build.
(define (bld-program-check nodes closed?)
  (guard (_ (#t #f))
    (let ((program (ei-timed "check: program"
                     (lambda () (jolt-wp-program-unit (jolt-wp-host-record-shapes #f) (jolt-wp-host-proto-methods #f)
                                                      (apply jolt-vector nodes)))))
          (unit (jolt-wp-new-unit)))
      (lambda (node) (jolt-wp-check-in-program program unit node closed?)))))

;; SELECT, given every analyzed node, answers (values NODES ESCAPES): the ones to
;; type the program from, all of them or what a tree-shaken binary keeps, and the
;; defs called where the fixpoint cannot see it, whose params stay untyped. NODES
;; is #f when any def can be: then nothing is seeded. REPORT!, when not #f, takes the
;; text saying how each param and field was typed (JOLT_WP_EXPLAIN). DONE! takes
;; whether the fixpoint converged, each time it runs.
(define (bld-wp-infer! ordered select report! done!)
  ;; the build's compilation unit (ei-unit) is created + published by the build setup
  ;; before any flag is set, so the whole-program seeds set here — and the mode flags —
  ;; land on the one unit the per-form emit reads.
  (jolt-wp-set-record-shapes! (ei-unit) (jolt-wp-host-record-shapes #f))
  (jolt-wp-set-proto-methods! (ei-unit) (jolt-wp-host-proto-methods #f))
  (let ((nodes '()) (ns-nodes '()) (skipped? #f) (hook (or (ei-emit-form-hook) (lambda (form) form))))
    (for-each
      (lambda (nf)
        (set-chez-ns! (car nf))
        (bld-seed-name-counters! (car nf) 'wp)
        (let ((src (ei-timed "wp: read source" (lambda () (ldr-read-source (cdr nf))))) (per-ns '()))
          ;; This walk, not the emit walk, is where an --opt build's IR is
          ;; produced, so a file's top-level (set! *unchecked-math* …) has to be
          ;; in effect HERE for the analyzer to lower the following forms'
          ;; arithmetic to its wrapping variants. Bracketed per namespace, like
          ;; the loader does per file, so the flag doesn't leak into the next one.
          (dynamic-wind
            jolt-ns-load-vars-push!
            (lambda ()
           (ei-with-source-file (cdr nf)
             (lambda ()
               (jolt-enter-file! (cdr nf))   ; so a failure here names the file
               (ei-walk-forms (car nf) (ei-timed "wp: parse" (lambda () (ei-read-all-for (car nf) src)))
               (lambda (form ord)
                 ;; The form the emit walk compiles: its #tag literals rewritten.
                 (define f (hook form))
                 ;; The node of FORM, or #f when the analyzer rejects it; the
                 ;; emit walk then reports a form that is truly broken.
                 (define (analyze! form)
                   (guard (e (#t (display (string-append
                                           "jolt build: note: whole-program inference is off: it could not analyze a form in "
                                           (car nf) "\n")
                                          (current-error-port))
                                 (set! skipped? #t)
                                 #f))
                     (let ((n (ei-timed "wp: analyze"
                                (lambda () (jolt-ce-analyze (make-analyze-ctx (car nf)) form)))))
                       (set! nodes (cons n nodes))
                       n)))
                 (define (cache! n) (set! per-ns (cons n per-ns)))
                 ;; ord mirrors the loader's and the emit walk's per-file form
                 ;; counter (load-jolt-file* / ei-for-each-form): the
                 ;; def-ordinal visibility replay (rt.ss var-def-ordinals) must
                 ;; gate THIS analysis too — its cached IR is what the emit walk
                 ;; pops positionally, so a resolution decided here but not
                 ;; there (or vice versa) is the exact divergence the replay
                 ;; exists to prevent.
                 (parameterize ((jolt-form-ordinal ord))
                 (ce-scan-requires! f (car nf))
                 (when (ei-flag-set-form? f)
                   (jolt-compile-eval-form f (car nf)))
                 ;; per-ns is consumed POSITIONALLY by the emit walk
                 ;; (ei-next-cached, one pop per form ei-for-each-form
                 ;; dispatches), so every form it compiles has an entry here,
                 ;; #f where it must analyze afresh: a form rejected here, and a
                 ;; macro, whose expander it compiles as a bare fn. Leaving one
                 ;; out shifts every later form's IR by one: a macro's def-var!
                 ;; captured the NEXT def's emission.
                 ;;
                 ;; An expander is typed as the def it makes: it is a fn in the
                 ;; binary, callable through #'m, and its calls reach the
                 ;; program's fns. So do an ns form's evaluated metadata.
                 (cond
                   ((ei-ns-form? f)
                    (for-each (lambda (m) (cache! (analyze! m))) (ei-ns-meta-forms f)))
                   ((ce-macro-form? f)
                    (let-values (((nm fn-form _) (ce-defmacro->fn f)))
                      (analyze! (jolt-list (jolt-symbol #f "def") (jolt-symbol #f nm) fn-form))
                      (cache! #f)))
                   (else (cache! (analyze! f))))))))))
             jolt-ns-load-vars-pop!)
          (set! ns-nodes (cons (cons (car nf) (reverse per-ns)) ns-nodes))))
      ordered)
    ;; The fixpoint types a param from every call in the program, so one form it
    ;; has not seen can pass anything anywhere: then nothing is seeded, and the
    ;; emit falls back to per-form inference.
    ;; So too when SELECT says the program can call a def it cannot see called.
    (let*-values (((all) (reverse nodes))
                  ((selected escapes) (if skipped? (values #f '()) (select all)))
                  ((mark) (bld-held-marker all escapes (not selected))))
       (ei-mark-node mark)
       (set! ns-nodes (map (lambda (p) (cons (car p) (map (lambda (n) (and n (mark n))) (cdr p)))) ns-nodes))
       (unless (or skipped? jolt-check-off? (getenv "JOLT_NO_WP_INFER"))
         (jolt-check-program (bld-program-check (map mark all) (and selected hc-direct-link? #t))))
       (when (and selected (not (getenv "JOLT_NO_WP_INFER")))
        (when (getenv "JOLT_WP_TRACE")
          (display (string-append "[wp] typing from " (number->string (length selected))
                                  " of " (number->string (length all)) " forms\n")))
        (ei-timed "wp: fixpoint"
          (lambda ()
            (let* ((program (apply jolt-vector (map mark selected)))
                   (cap (bld-wp-max-rounds))
                   (opts (jolt-hash-map (keyword #f "max-rounds") (or cap jolt-nil)
                                        (keyword #f "escapes") (apply jolt-vector escapes))))
              (if report!
                  (report! (jolt-wp-explain! (ei-unit) program opts))
                  (jolt-wp-infer! (ei-unit) program opts))
              (done! (jolt-truthy? (jolt-wp-converged? (ei-unit)))))))))
    ;; contagion clone-site pre-pass: an impl worth a specialized clone is one that is
    ;; BOTH contagion-eligible (:num field beside a proven :double) AND reached by a
    ;; devirtualized call site. Run per-ns after wp-infer! (rich field types must be
    ;; live) so a devirt site can resolve the clone regardless of emit order.
    (jolt-reset-clone-prepass! (ei-unit))
    ;; drop the #f alignment placeholders — the prepass wants real IR only.
    (ei-timed "wp: contagion prepass"
      (lambda ()
        (for-each (lambda (p) (jolt-contagion-prepass! (ei-unit)
                                (apply jolt-vector (filter (lambda (n) n) (cdr p))) (car p)))
                  ns-nodes)
        (jolt-contagion-prepass-done! (ei-unit))))
    (reverse ns-nodes)))

;; Strings emitted before each app ns's forms, replaying what the source loader
;; does per file: (1) set chez-current-ns so what reads the current ns at runtime
;; (*ns*, a resolve, an intern) sees the right one; (2) register the ns's :as aliases
;; so a quoted alias resolves at runtime — (resolve 'ig/foo) needs ig -> the real ns,
;; but the build strips the (ns …) form that would register it.
(define (bld-scan-spec! ns-name spec emit!)
  (let ((items (cond ((pvec? spec) (seq->list spec))
                     ((cseq? spec) (seq->list spec))
                     (else '()))))
    (when (and (pair? items) (symbol-t? (car items)))
      (let* ((target (symbol-t-name (car items)))
             (opt (lambda (name)
                    (let loop ((xs (cdr items)))
                      (and (pair? xs) (pair? (cdr xs))
                           (if (and (keyword? (car xs)) (string=? (keyword-t-name (car xs)) name))
                               (cadr xs)
                               (loop (cddr xs)))))))
             (sym-names (lambda (v)
                          (if (or (pvec? v) (cseq? v))
                              (map symbol-t-name (filter symbol-t? (seq->list v)))
                              '())))
             (excl (sym-names (opt "exclude")))
             (rename (let ((r (opt "rename"))) (and r (pmap? r) r)))
             (refer! (lambda (nm)
                       (let* ((r (and rename (jolt-get rename (jolt-symbol #f nm))))
                              (local (if (symbol-t? r) (symbol-t-name r) nm)))
                         (emit! (string-append "(chez-register-refer! " (ei-str-lit ns-name)
                                               " " (ei-str-lit local) " " (ei-str-lit target)
                                               " " (ei-str-lit nm) " #t)"))))))
        (let loop ((xs (cdr items)))
          (when (and (pair? xs) (pair? (cdr xs)))
            (let ((k (car xs)) (v (cadr xs)))
              (when (keyword? k)
                (cond
                  ;; :as-alias registers the alias exactly like :as; what it does
                  ;; NOT do is pull the target into the build (bld-ns-requires*).
                  ((and (or (string=? (keyword-t-name k) "as")
                            (string=? (keyword-t-name k) "as-alias"))
                        (symbol-t? v))
                   (emit! (string-append "(chez-register-alias! " (ei-str-lit ns-name)
                                         " " (ei-str-lit (symbol-t-name v))
                                         " " (ei-str-lit target) ")")))
                  ;; :refer [a b] / :refer :all — a resolve of the bare name goes
                  ;; through the refer table at runtime, under the name :rename gives
                  ;; it, as the loader registers it (ns.ss).
                  ((or (string=? (keyword-t-name k) "refer") (string=? (keyword-t-name k) "only"))
                   (cond
                     ((and (keyword? v) (string=? (keyword-t-name v) "all"))
                      (let ((renamed (if rename
                                         (map symbol-t-name (filter symbol-t? (seq->list (jolt-keys rename))))
                                         '())))
                        (emit! (string-append "(chez-register-refer-all! " (ei-str-lit ns-name)
                                              " " (ei-str-lit target) ")"))
                        (when (pair? (append excl renamed))
                          (emit! (string-append "(chez-register-refer-all-excludes! " (ei-str-lit ns-name)
                                                " " (ei-str-lit target) " (list"
                                                (apply string-append
                                                       (map (lambda (n) (string-append " " (ei-str-lit n)))
                                                            (append excl renamed)))
                                                "))")))
                        (for-each refer! renamed)))
                     (else
                      (for-each (lambda (nm) (unless (member nm excl) (refer! nm)))
                                (sym-names v))))))))
            (loop (cddr xs))))))))

;; --- deferring the app's top-level forms out of the boot ---------------------
;; Chez does not schedule a forked thread until Sbuild_heap returns. The app's
;; emitted forms used to sit at the top level of the boot file, which is exactly
;; that window — so a namespace top-level form that spawned a thread and waited
;; for it never got its answer. Measured in a built binary: @(future …) hung
;; forever, an agent send + await-for never ran the action, a promise delivered
;; from a Thread timed out. All of them worked the moment -main started, and all
;; of them worked under `jolt -m`, where the namespace loads after boot. The
;; shape that found it was a top-level (clojure.java.shell/sh …): sh drains the
;; child through two futures and derefs them with NO timeout, so it hung the
;; process with no diagnostic.
;;
;; Proven below jolt: a boot file whose top level forks a thread and then sleeps
;; two seconds reports the child never ran, and the child runs only once
;; Sbuild_heap returns and Sscheme_start begins. Chez also refuses (collect) in
;; that window — "cannot collect when multiple threads are active" — so the
;; forked thread counts as active while being unable to run.
;;
;; So the app's forms move into the scheme-start launcher, which is past the
;; boundary. They cannot simply be wrapped in a lambda: the app emit produces
;; top-level (define jv$… …) forms interleaved with expressions, and Chez
;; rejects an internal definition after an expression in a body. Instead each
;; define is split — the binding is DECLARED at boot and ASSIGNED at init — so
;; every jv$ name still exists at the top level and cross-form references (which
;; is what direct-linking emits) are unchanged. Measured: an assigned top-level
;; variable costs nothing against an immutable one in a compile-file unit (479ms
;; vs 477ms on a 30M-iteration call loop), because such a unit compiles against
;; the interaction environment and so cannot assume immutability either way.

;; Index of PAT in S at or after START, or #f. Char-by-char rather than
;; substring: this runs over every emitted app form of a whole application.
(define (bld-find-substring s pat start)
  (let ((n (string-length s)) (m (string-length pat)))
    (let loop ((i start))
      (cond ((fx> (fx+ i m) n) #f)
            ((let cmp ((j 0))
               (or (fx= j m)
                   (and (char=? (string-ref s (fx+ i j)) (string-ref pat j))
                        (cmp (fx+ j 1)))))
             i)
            (else (loop (fx+ i 1)))))))

(define (bld-prefix? s pre)
  (let ((n (string-length s)) (m (string-length pre)))
    (and (fx>= n m) (string=? (substring s 0 m) pre))))

;; The top-level (define nm …) names in one emitted app form, walking the
;; (begin …) splice the def emit wraps its registrations in.
;;
;; Anything else that binds at the top level is refused rather than passed
;; through: a define-record-type or a procedure-style define needs restructuring,
;; not a set!, and would otherwise land in the init body as an illegal internal
;; definition — or worse, compile and shadow. Today's app emit produces neither
;; (records, protocols and deftypes all lower to (define jv$… <init>) plus
;; runtime registration calls), so this is a tripwire on that staying true.
(define (bld-app-form-defines s)
  (let ((names '()))
    (let ((ip (open-input-string s)))
      (let loop ((f (read ip)))
        (unless (eof-object? f)
          (let walk ((f f))
            (when (and (pair? f) (symbol? (car f)))
              (cond
                ((eq? (car f) 'begin) (for-each walk (cdr f)))
                ((eq? (car f) 'define)
                 (let ((h (and (pair? (cdr f)) (cadr f))))
                   (unless (symbol? h)
                     (error 'bld-app-form-defines
                            "app form has a procedure-style define; cannot defer it" h))
                   (set! names (cons h names))))
                ((bld-prefix? (symbol->string (car f)) "define")
                 (error 'bld-app-form-defines
                        "app form has a top-level binding form the deferral cannot split"
                        (car f)))
                (else #f))))
          (loop (read ip)))))
    (reverse names)))

;; Split APP-STRS into the declarations that stay at boot and the bodies that run
;; from the launcher. Each (define nm <init>) becomes a bare (define nm) up top
;; and a (set! nm <init>) in the body, rewritten textually so the emitted source
;; is otherwise byte-identical — the line-number comments the back end threads
;; through it survive, and no read/write round trip can perturb a literal. The
;; jv$ name is unique to its var, so the occurrence is unambiguous; exactly one
;; is required, and a miss fails the build rather than silently leaving a define
;; that would become an illegal internal definition.
;;
;; The same pass drops each linked def's setter, (lambda (v) (set! nm v)), for
;; #f: nm is a top-level binding of the interaction environment here, so
;; var-root-set! (rt.ss) writes a new root through set-top-level-value! on the
;; symbol def-var-linked! records anyway. The closure was one more lambda per
;; app def, run only if something writes the root: chequer's 3761 defs carried
;; 190KB of binary and 0.8MB of static heap for alter-var-root and friends.
(define (bld-drop-linked-setter str n)
  (let* ((pat (string-append " (lambda (v) (set! " n " v)) "))
         (at (bld-find-substring str pat 0)))
    (if at
        (string-append (substring str 0 at) " #f "
                       (substring str (fx+ at (string-length pat)) (string-length str)))
        str)))
(define (bld-defer-app-strs app-strs)
  (let loop ((rest app-strs) (decls '()) (bodies '()))
    (if (null? rest)
        (values (reverse decls) (reverse bodies))
        (let* ((s (car rest))
               (names (bld-app-form-defines s)))
          (loop (cdr rest)
                (fold-left (lambda (acc nm)
                             (cons (string-append "(define " (symbol->string nm) " (void))") acc))
                           decls names)
                (cons (fold-left
                        (lambda (str nm)
                          (let* ((n (symbol->string nm))
                                 (pat (string-append "(define " n " "))
                                 (at (bld-find-substring str pat 0)))
                            (unless at
                              (error 'bld-defer-app-strs "no (define …) text for" nm))
                            (when (bld-find-substring str pat (fx+ at 1))
                              (error 'bld-defer-app-strs "ambiguous (define …) text for" nm))
                            (bld-drop-linked-setter
                              (string-append (substring str 0 at)
                                             "(set! " n " "
                                             (substring str (fx+ at (string-length pat))
                                                        (string-length str)))
                              n)))
                        s names)
                      bodies)))))) 

;; The init bodies as procedures the launcher calls, in order. Chunked rather
;; than one procedure: a whole application's forms in a single lambda body is one
;; enormous letrec* for Chez to compile, where the boot file used to hand it many
;; small top-level forms. An empty chunk is not emitted — a lambda needs a body.
;; Small chunks: Chez's passes over one lambda body grow faster than the body, and
;; one app form can already be tens of KB (a deftest). A 28MB app half compiled in
;; 49.6s at 100 forms per procedure and 31.2s at 10 (#1059); the extra calls at
;; startup are one per ten namespaces' worth of forms.
(define bld-app-init-chunk 10)

;; A namespace name as the middle of a Chez identifier: the chunk procedures are
;; named after their namespace, not their position, so a namespace's unit text
;; does not change when an earlier namespace gains or loses forms.
;; A name that had to be rewritten also carries a hash of the original after a
;; $, which a clean name cannot contain, so app.db? and app.db! (or a real
;; app.db_) never share a chunk procedure.
(define (bld-unit-tag ns)
  (let ((clean (list->string
                 (map (lambda (c) (if (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\. #\- #\_))) c #\_))
                      (string->list ns)))))
    (if (string=? clean ns) ns (string-append clean "$" (bld-text-key ns)))))

;; (define (jolt-app-init!) …) calling NAMES in order, after PRE (forms to run first).
(define (bld-emit-app-init-main out names pre)
  (put-string out "(define (jolt-app-init!)\n")
  (for-each (lambda (f) (put-string out (string-append "  " f "\n"))) pre)
  (for-each (lambda (n) (put-string out (string-append "  (" n ")\n"))) names)
  (when (and (null? names) (null? pre)) (put-string out "  #f"))
  (put-string out ")\n"))

(define (bld-emit-app-init out bodies)
  (bld-emit-app-init-main out (bld-emit-app-chunks out "" bodies) '()))

;; The chunk procedures for BODIES, named for TAG; answers their names in order.
(define (bld-emit-app-chunks out tag bodies)
  (let loop ((rest bodies) (k 0) (names '()))
    (if (null? rest)
        (reverse names)
        (let* ((nm (string-append "jolt-app-init$" tag (if (string=? tag "") "" "$")
                                  (number->string k) "!"))
               (chunk (let take ((r rest) (i 0) (acc '()))
                        (if (or (null? r) (fx= i bld-app-init-chunk))
                            (reverse acc)
                            (take (cdr r) (fx+ i 1) (cons (car r) acc)))))
               (after (let drop ((r rest) (i 0))
                        (if (or (null? r) (fx= i bld-app-init-chunk)) r (drop (cdr r) (fx+ i 1))))))
          (put-string out (string-append "(define (" nm ")\n"))
          (for-each (lambda (s)
                      (put-string out s) (put-string out "\n")
                      (bld-segment-count! out (+ (string-length s) 1)))
                    chunk)
          (put-string out ")\n")
          (bld-segment-break! out)
          (loop after (fx+ k 1) (cons nm names))))))

;; One app unit's forms: DECLS, then BODIES in init chunks. Segmented like the
;; runtime (see "boot image segments"): without breaks vfasl-convert-file folds
;; the unit into one entry, and a closed-world app is one unit, so its whole
;; image needed one contiguous buffer at boot (14.6MB on a 32-bit target, #2079).
(define (bld-emit-app-unit! out tag decls bodies)
  (set! bld-segment-out out)
  (set! bld-segment-pending 0)
  (for-each (lambda (s)
              (put-string out s) (put-string out "\n")
              (bld-segment-count! out (+ (string-length s) 1))
              (bld-segment-break! out))
            decls)
  (let ((names (bld-emit-app-chunks out tag bodies)))
    (set! bld-segment-out #f)
    names))

(define (bld-ns-prelude ns-name src)
  (let ((acc (list (string-append "(set-chez-ns! " (ei-str-lit ns-name) ")")))
        ;; read up to the ns form, not the whole file: it is nearly always first,
        ;; and the emit walk parses the rest anyway
        (nsf (let ((end (string-length src)))
               (let loop ((i 0))
                 (and (< i end)
                      (let-values (((form j) (rdr-read-top src i end)))
                        (and (> j i)
                             (if (and (not (rdr-eof? form)) (ei-ns-form? form))
                                 form
                                 (loop j)))))))))
    (when nsf
      (for-each
        (lambda (clause)
          (when (cseq? clause)
            (let ((citems (seq->list clause)))
              (when (and (pair? citems) (keyword? (car citems))
                         (let ((kn (keyword-t-name (car citems))))
                           (or (string=? kn "require") (string=? kn "use"))))
                (for-each (lambda (spec)
                            (bld-scan-spec! ns-name spec
                                            (lambda (s) (set! acc (cons s acc)))))
                          (cdr citems)))
              ;; :import must be reconstructed too: ei-for-each-form skips the
              ;; ns form entirely, so without this a built binary never runs
              ;; __import and the class-valued short-name vars (Path,
              ;; FileAttribute, …) stay unbound — late-bind used to mask that.
              (when (and (pair? citems) (keyword? (car citems))
                         (string=? (keyword-t-name (car citems)) "import"))
                (for-each
                  (lambda (spec)
                    (set! acc (cons (string-append
                                      "(chez-runtime-import (jolt-read-string "
                                      (ei-str-lit (jolt-pr-str spec)) "))")
                                    acc)))
                  (cdr citems))))))
        (seq->list nsf)))
    (reverse acc)))

;; --- AOT the CLI entry closure (jolt.main + jolt.deps) -----------------------
;; jolt.main + jolt.deps and their on-demand Clojure require closure (clojure.string,
;; clojure.edn, jolt.mvn-http, jolt.ffi, grenadine.*) must NOT be baked as top-level
;; (load-namespace …) forms in flat.ss: flat.so is a Chez boot file whose top-level
;; forms re-execute at every Sbuild_heap (every process start), so those load-namespace
;; calls re-analyze and re-emit the whole graph from Clojure source on EVERY invocation
;; — the measured ~380ms release floor, ~1.3s in the dev boot cache. Instead we emit
;; their Scheme HERE, at image-emit time, via the same emit-image path an app build
;; uses, so at boot the vars are defined by running compiled Scheme (a few ms) exactly
;; like the rest of the runtime image.
;;
;; The runtime + compiler image + clojure.core are already emitted (bld-emit-runtime,
;; which the caller ran before this). We load jolt.main + jolt.deps in THIS build
;; process to populate the compiler's registries, capturing the on-demand load order
;; via the loader's ns-loaded-hook — which fires only for namespaces NOT already in
;; the image, i.e. exactly the CLI's on-demand closure. Each ns is emitted var-routed
;; (prelude mode, direct-link OFF) so its runtime behavior is identical to the
;; interpreted load it replaces. A form that fails to emit fails the build
;; (bld-emit-ns is strict), same as an app build. jolt.deps's lazy in-fn
;; (require 'clojure.data.json) is not on the load path here, so it stays
;; load-on-demand at runtime — unchanged. Used by BOTH the release build
;; (build-jolt.ss) and the dev boot cache (make-devboot.ss): one artifact shape.
(define (bld-emit-cli-aot out)
  (put-string out "\n;; === AOT jolt.main + jolt.deps (emitted Scheme) ===\n")
  (let ((order '()))
    (set-ns-loaded-hook! (lambda (name file) (set! order (cons (cons name file) order))))
    (parameterize ((ldr-source-only? #t))    ; emit from source, never a compiled artifact
      (load-namespace "jolt.main")
      (load-namespace "jolt.deps"))
    (set-ns-loaded-hook! (lambda (name file) #f))
    (let ((ordered (reverse order))   ; deps complete loading before requirers -> deps-first
          (saved-unit #f))
      (when (null? ordered)
        (error 'bld-emit-cli-aot "no CLI namespace captured for jolt.main — is jolt-core on the source roots?"))
      (dynamic-wind
        (lambda ()
          (set! saved-unit (ei-save-unit))
          (ei-fresh-unit!)
          ((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
          (set-optimize! #t)
          ((var-deref "jolt.backend-scheme" "set-var-cache!") #t))
        (lambda ()
          (for-each
            (lambda (nf)
              (let ((name (car nf)) (src (ldr-read-source (cdr nf))))
                (put-string out (string-append "\n;; --- AOT " name " ---\n"))
                (ei-with-source-file (cdr nf)
                  (lambda ()
                    (put-string out "(jolt-ns-load-vars-push!)\n")
                    (for-each (lambda (s) (put-string out s) (put-string out "\n"))
                              (bld-ns-prelude name src))
                    (for-each (lambda (s) (put-string out s) (put-string out "\n"))
                              (bld-emit-ns name src))
                    (put-string out "(jolt-ns-load-vars-pop!)\n")
                    ;; Record the ns as loaded so the runtime dispatch's
                    ;; (load-namespace "jolt.main") in cli-core.ss is a no-op — the
                    ;; defines above already installed every var. Without this the
                    ;; loader sees an unmarked ns and recompiles it from source on the
                    ;; first command that enters jolt.main/-main (run/build/version).
                    (put-string out (string-append "(ldr-mark-loaded! " (ei-str-lit name) ")\n"))
                    ;; ...and record that this ns is preloaded only because the CLI
                    ;; image defines it, so an app build does not inherit the claim.
                    (put-string out (string-append "(ldr-mark-cli-aot! " (ei-str-lit name) ")\n"))))))
            ordered))
        (lambda ()
          (set-optimize! #f)
          (ei-clear-cached!)
          ;; back to the caller's unit and its flags: build-jolt captures the
          ;; stdlib fasls next, under the runtime spine's settings (var-cache on).
          (ei-restore-unit! saved-unit))))))

;; --- bundling: native libs + resources --------------------------------------
;; A jolt seq of jolt strings -> a Scheme list of Scheme strings.
(define (bld-strs x) (map jolt-str-render-one (seq->list x)))

;; Emit native-library loads. `natives` is the encoded jolt seq jolt.main/
;; encode-natives produced: each entry is ["process"] | ["static" form…] |
;; ["req" cand…] | ["opt" cand…]. `which` selects 'required (process + static +
;; req) or 'optional. Required loads are emitted before the app forms (the app's
;; defcfn foreign-procedures are now lazily resolved on first call, so they can
;; be emitted before the library is loaded — the binding only becomes callable
;; after the lib loads); a load-shared-object failure there is fatal — correct
;; for a required lib. A "static" lib is cc-linked into the binary (see
;; bld-native-link-flags), so its symbols are already in the process: it loads
;; them the same way a "process" lib does. Optional loads run in the scheme-start
;; launcher, where guard catches a missing lib (the defcfn's foreign-procedure is
;; only resolved when the closure is first called, so the defining form can
;; evaluate before the library is loaded).
;; A dependency's dynamic native arrives as ["dep" n root… kind cand…]: the
;; dependency's n source roots, then the load. A run opens it on the first
;; require of a namespace from those roots (loader.ss ldr-natives-for-file!).
;; Every namespace a binary carries runs at startup, so the build's answer is
;; whether it carries one at all: keep the load when a namespace in ORDERED
;; (name . file) was read off one of the roots. Otherwise it becomes
;; ["deferred" kind cand…], which the binary registers as a pending group with
;; no roots — never opened at startup, and opened only if the app calls a
;; foreign symbol nothing loaded defines (ffi.ss jolt-ffi-dlsym-native), the
;; same fallback a run has. Everything else passes through unchanged.
(define (bld-natives-for-closure natives ordered)
  (define (carried? roots)
    (exists (lambda (p)
              (and (string? (cdr p))
                   (exists (lambda (r) (ldr-under-root? (cdr p) r)) roots)))
            ordered))
  (make-pvec
   (list->vector
    (map (lambda (entry)
           (let ((parts (bld-strs entry)))
             (if (string=? (car parts) "dep")
                 (let* ((n (string->number (cadr parts)))
                        (roots (list-head (cddr parts) n))
                        (load (list-tail (cddr parts) n)))
                   (make-pvec (list->vector
                               (if (carried? roots) load (cons "deferred" load)))))
                 entry)))
         (seq->list natives)))))

;; Native regions (stdlib/jolt/native). Every region call site registered its C
;; source (jolt-native-register!) when step 1 loaded it, from source or from the
;; AOT cache alike. Compile them as one translation unit (each region's prelude
;; is include-guarded) and link the object with the static natives, so in the
;; binary each site's (jolt-native-entry sym) finds its entry and runs as C.
;; -ffp-contract=off: a fused multiply-add rounds once where the JIT (MIR, which
;; never fuses) rounds twice, and a region must answer the same in both.
;;
;; Without a C compiler they stay in the program as C and MIR, linked in
;; (bld-link-mir?), compiles each when its call site loads. A cross build always
;; has one, the target's, which links its output.
(define (bld-add-native-regions! natives out-path)
  (let ((regions (jolt-native-registered)))
    (cond
      ((null? regions) natives)
      ((or (bld-cross?) (bld-have-cc?)) (bld-compile-native-regions natives out-path regions))
      ((eq? (bld-jit) 'off)
       (error 'jolt-build
         "native regions compile to C: jolt build needs a C compiler (JOLT_CC, or cc on PATH), or a build without --no-jit"))
      ((not (jolt-embedded-bytes "stub/launcher-jit"))
       (error 'jolt-build
         "native regions compile to C: jolt build needs a C compiler (JOLT_CC, or cc on PATH); this jolt has no JIT to use instead"))
      (else
       (for-each
         (lambda (r)
           (when (bld-contains? (cdr r) "/* defextern :header */")
             (error 'jolt-build
               (string-append "native region " (car r) " calls a C function through its :header, which the machine"
                              " the binary runs on may not have: jolt build needs a C compiler for it (JOLT_CC, or cc on PATH)"))))
         regions)
       (display (string-append
                  "jolt build: warning: no C compiler (JOLT_CC, or cc on PATH), so the binary compiles its "
                  (number->string (length regions)) " native region(s) as it starts, with MIR;\n"
                  "  they run slower than a C compiler's (--no-jit makes this an error)\n"))
       (unless (eq? (bld-jit) 'on) (bld-jit 'regions))
       natives))))

(define (bld-compile-native-regions natives out-path regions)
  (let* ((dir (string-append out-path ".build"))
         (c (string-append dir "/jolt-native-regions.c"))
         (o (string-append dir "/jolt-native-regions.o"))
         (log (string-append o ".log")))
    (bld-mkdir-p dir)
    (let ((p (open-output-file c 'replace)))
      (for-each (lambda (r) (put-string p (cdr r)) (newline p)) regions)
      (close-port p))
    (let ((rc (bld-system->log
               (string-append (bld-cc) " " (bld-arch-flag)
                              " -O2 -ffp-contract=off -fPIC -c " (bld-sh-quote c)
                              " -o " (bld-sh-quote o))
               log)))
      (bld-echo-log log)
      (unless (zero? rc)
        (error 'jolt-build (string-append "compiling native regions failed: " c))))
    (display (string-append "jolt build: compiled " (number->string (length regions))
                            " native region(s)\n"))
    (make-pvec (list->vector
                (append (seq->list natives)
                        (list (make-pvec (vector "static" "object" o))))))))

;; Whether the binary compiles native regions itself, with MIR linked into it:
;;   'on       --jit: it makes regions as it runs (jolt.native/native-fn, and a
;;             :specialize region's variants), so it keeps jolt's compiler too
;;   'regions  no C compiler: it compiles the regions the program was built with
;;   'off      --no-jit
;;   'auto     neither flag; 'regions when it comes to that
(define bld-jit
  (sa-make-process-parameter 'auto "a build takes over the process, and its compile workers read it"))
(define (bld-link-mir?) (and (memq (bld-jit) '(on regions)) #t))
;; What makes a region at run time, baked into a --jit binary (native.clj).
(define bld-jit-namespace "jolt.native.make")

;; --- MIR, compiled for the machine the output runs on ------------------------
;; Every build that has a C compiler compiles MIR with the one that links the
;; output, a cross build's (JOLT_TARGET_CC) included; it takes a few seconds. The
;; sources are host/chez/mir-source.sh's patched copy and jolt's shim over MIR: a
;; checkout runs the script, and a self-contained jolt carries both as text
;; (build-jolt.ss). Without a C compiler there is a prebuilt launcher that has MIR.
(define bld-mir-shim "host/chez/stub/jolt_mir.c")
(define bld-mir-units '("mir.c" "mir-gen.c" "c2mir/c2mir.c"))
;; -fPIC for --library, -fsigned-char because MIR's C assumes it
(define bld-mir-cflags "-O2 -DNDEBUG -std=gnu11 -fsigned-char -fPIC -w -Wno-psabi")

;; What the embedded sources are keyed under; the entry named by the bare prefix
;; lists them, a line each.
(define bld-mir-embed-prefix "mir-src/")
(define (bld-mir-sources?)
  (if (jolt-embedded-bytes "stub/launcher")
      (and (embedded-resource-ref bld-mir-embed-prefix) #t)
      (file-exists? "vendor/mir/mir.c")))

;; The directory mir-source.sh prints, made if it was not there. OUT is a file for
;; what it prints, so that what it complains of reaches the terminal.
(define (bld-mir-checkout-sources out)
  (bld-system (string-append "sh host/chez/mir-source.sh > " (bld-sh-quote out)))
  (let ((dir (call-with-input-file out get-line)))
    (unless (and (string? dir) (file-exists? (string-append dir "/mir.c")))
      (error 'jolt-build "host/chez/mir-source.sh named no MIR sources"))
    dir))

(define (bld-mir-sources dir)
  (if (jolt-embedded-bytes "stub/launcher")
      (let ((src (string-append dir "/src")))
        (for-each
          (lambda (name)
            (let ((to (string-append src "/" name)))
              (bld-mkdir-p (path-parent to))
              (bld-write-bytes! to (embedded-resource-ref (string-append bld-mir-embed-prefix name)))))
          (bld-string-lines (bld-source-string bld-mir-embed-prefix)))
        src)
      (bld-mir-checkout-sources (string-append dir "/source-dir"))))

;; Compile SRC to O. An interrupted compile leaves no object a later build could
;; take for a finished one.
(define (bld-mir-compile-command src src-dir o)
  (string-append "{ " (bld-cc) " " (bld-arch-flag) " " bld-mir-cflags " -I" (bld-sh-quote src-dir)
                 " -c " (bld-sh-quote src) " -o " (bld-sh-quote (string-append o ".part"))
                 " && mv " (bld-sh-quote (string-append o ".part")) " " (bld-sh-quote o) "; }"))

;; MIR and the shim as objects under BUILDDIR.
(define (bld-mir-objects builddir)
  (let* ((dir (string-append builddir "/mir"))
         (src-dir (begin (bld-mkdir-p dir) (bld-mir-sources dir)))
         (shim (string-append dir "/jolt_mir.c"))
         (log (string-append dir "/compile.log"))
         (obj (lambda (src)
                (let ((base (path-last src)))
                  (string-append dir "/" (substring base 0 (- (string-length base) 2)) ".o"))))
         (units (map (lambda (u) (string-append src-dir "/" u)) bld-mir-units))
         (run! (lambda (cmd)
                 (unless (zero? (bld-system->log cmd log))
                   (bld-echo-log log)
                   (error 'jolt-build
                     (string-append "MIR, which --jit links into the binary, did not compile"
                                    (if (bld-cross?) (string-append " for " (bld-target) " with JOLT_TARGET_CC") "")))))))
    (display "jolt build: compiling the native-region JIT (MIR)\n")
    (let ((p (open-output-file shim 'replace)))
      (put-string p (bld-source-string bld-mir-shim))
      (close-port p))
    ;; the shim alone and first: it takes no time, and it says in a sentence when
    ;; the target is a machine MIR generates no code for
    (run! (bld-mir-compile-command shim src-dir (obj shim)))
    (run! (string-append
            "{ "
            (apply string-append
              (map (lambda (u i) (string-append (bld-mir-compile-command u src-dir (obj u))
                                                " & p" (number->string i) "=$!; "))
                   units (iota (length units))))
            "rc=0; "
            (apply string-append
              (map (lambda (i) (string-append "wait $p" (number->string i) " || rc=1; "))
                   (iota (length units))))
            "[ $rc = 0 ]; }"))
    (map obj (append units (list shim)))))

;; bld-native-link-flags, and MIR when the binary takes it.
(define (bld-link-flags natives builddir)
  (let ((flags (bld-native-link-flags natives)))
    (if (bld-link-mir?)
        (apply string-append flags
               (map (lambda (o) (string-append " " (bld-sh-quote o))) (bld-mir-objects builddir)))
        flags)))

(define (bld-emit-natives out natives which)
  (for-each
    (lambda (entry)
      (let* ((parts (bld-strs entry)) (kind (car parts)) (cands (cdr parts))
             (cand-lits (fold-left (lambda (s c) (string-append s (ei-str-lit c) " ")) "" cands)))
        (cond
          ((and (eq? which 'required) (or (string=? kind "process") (string=? kind "static")))
           (put-string out "(jolt-build-load-native '() #f #t)\n"))
          ((and (eq? which 'required) (string=? kind "req"))
           (put-string out (string-append "(jolt-build-load-native (list " cand-lits ") #f #f)\n")))
          ((and (eq? which 'optional) (string=? kind "opt"))
           (put-string out (string-append "(jolt-build-load-native (list " cand-lits ") #t #f)\n")))
          ;; a dependency library the binary carries no namespace of
          ;; (bld-natives-for-closure): cands is (kind cand…)
          ((and (eq? which 'required) (string=? kind "deferred"))
           (let ((lits (fold-left (lambda (s c) (string-append s (ei-str-lit c) " ")) "" (cdr cands))))
             (put-string out (string-append "(ldr-defer-natives! '() (lambda (ns) (jolt-build-load-native (list "
                                            lits ") " (if (string=? (car cands) "opt") "#t" "#f")
                                            " #f)))\n")))))))
    (seq->list natives)))

;; The "static" natives' link forms, each once. The same archive named by two
;; specs would otherwise be force-loaded twice, which is a duplicate definition of
;; every symbol in it.
(define (bld-static-forms natives)
  (let loop ((es (seq->list natives)) (acc '()))
    (if (null? es)
        (reverse acc)
        (let ((parts (bld-strs (car es))))
          (loop (cdr es)
                (if (and (string=? (car parts) "static") (not (member (cdr parts) acc)))
                    (cons (cdr parts) acc)
                    acc))))))

;; The cc link fragment for the "static" natives: each archive must be FORCE-loaded
;; (the linker would otherwise drop an archive member main.c never references) and,
;; on Linux, the executable's symbols exported into the dynamic table so the
;; startup (load-shared-object #f) + foreign-procedure can resolve them (-rdynamic,
;; added by build-with-cc when this fragment is non-empty). Returns "" when no lib
;; is statically linked. Entry forms: ["static" "archive" path] | ["static" "lib"
;; name libdir].
(define (bld-native-link-flags natives)
  (fold-left (lambda (acc form) (string-append acc " " (bld-one-static-link form)))
             "" (bld-static-forms natives)))

;; A statically-linked native is only in the OUTPUT binary, but build step 1
;; evaluates the app's `foreign-procedure` forms in THIS process (to register its
;; macros/vars), and Chez resolves a foreign entry eagerly. So make the archives'
;; symbols resolvable here: build a throwaway shared object from them (force-
;; loading every member) and load it. The output binary still cc-links the static
;; archives; this temp object is build-time only. Only the "archive" form is
;; preloaded; on ELF the "lib" forms become the object's shared dependencies
;; (bld-preload-lib-flags, below).
;;
;; ONE object from every archive, not one per archive (jolt-lang/jolt#1205): an
;; archive that calls into another — libssl.a into libcrypto.a — must resolve
;; against it the way it will in the binary. Built alone, its references to the
;; other were left undefined; a PE loader cannot bind those at all, and an ELF or
;; Mach-O loader binding at load time refuses the object whenever the dependent
;; archive happened to load first. On Windows the object also links the
;; binary's own system libraries (bld-link-libs): a DLL resolves its imports when
;; it loads, not from the process it loads into, so an archive calling CryptoAPI
;; or Winsock needs those import libraries here as much as in the final link.
;; Elsewhere an undefined symbol resolves against the running process, which
;; already has libc and the kernel's libraries.
;;
;; An archive compiled without -fPIC cannot become part of a shared object at all
;; — no linker flag makes an absolute relocation work in a library the loader may
;; map anywhere — so that one is left out rather than fatal (jolt#1060). The
;; binary's own link still gets it (a non-PIE executable, see
;; bld-link-executable); what is lost is only build-time resolution, which
;; matters when a macro or a top-level form CALLS the native while the build
;; runs. The same hole the ["static" "lib" …] form has always had, and the
;; warning says so. The combined link names no culprit, so when it fails that way
;; each archive is linked alone to find the ones that are not position-
;; independent, and the object is rebuilt from the rest.
;;
;; On ELF the object also names the "lib" natives (-lstdc++ for a C++ archive) as
;; its own dependencies, linked dynamically. --unresolved-symbols=ignore-all lets
;; the link through, but the loader still has to bind a DATA reference — a C++
;; vtable or typeinfo, _ZTVN10__cxxabiv117__class_type_infoE — when the object
;; loads, and the running process does not have libstdc++ (jolt loads its
;; natives RTLD_LOCAL, and the runtime itself is C). Named here, the loader pulls
;; it in. libs is the list of ("lib" name libdir) forms.
(define (bld-preload-lib-flags libs)
  (apply string-append
         (map (lambda (form)
                (let ((name (cadr form)) (dir (caddr form)))
                  (string-append (if (> (string-length dir) 0) (string-append " -L" (bld-sh-quote dir)) "")
                                 " -l" name)))
              libs)))

(define (bld-preload-link-cmd archives libs so)
  (let ((qs (apply string-append (map (lambda (a) (string-append " " (bld-sh-quote a))) archives))))
    (if bld-osx?
        (string-append (bld-cc) " -dynamiclib -undefined dynamic_lookup -Wl,-all_load" qs
                       " -o " (bld-sh-quote so))
        (string-append (bld-cc) " -shared -Wl,--whole-archive" qs " -Wl,--no-whole-archive"
                       (if bld-nt? (string-append " " (bld-link-libs)) (bld-preload-lib-flags libs))
                       " -Wl,--unresolved-symbols=ignore-all -o " (bld-sh-quote so)))))

(define (bld-preload-so builddir name)
  (string-append builddir "/" name (if bld-osx? ".dylib" ".so")))

(define (bld-warn-not-pic archive)
  (display (string-append
             "jolt build: warning: " archive " is not position-independent, so its\n"
             "  symbols cannot be resolved while the build runs (it is still linked into\n"
             "  the binary). Compile it with -fPIC if the build itself has to call it.\n")))

(define (bld-preload-static-natives! natives builddir)
  (define all-libs (filter (lambda (f) (string=? (car f) "lib")) (bld-static-forms natives)))
  (let loop ((archives (map cadr (filter (lambda (f) (string=? (car f) "archive"))
                                         (bld-static-forms natives))))
             (libs all-libs))
    (unless (null? archives)
      (let* ((so (bld-preload-so builddir "native-static"))
             (log (string-append so ".log"))
             (cmd (bld-preload-link-cmd archives libs so))
             (rc (bld-system->log cmd log)))
        (cond
          ((zero? rc) (bld-echo-log log) (sa-load-shared-object so))
          ;; a "lib" with no shared form to depend on (only its .a, not
          ;; position-independent) must not cost the archives their preload:
          ;; link them as before, without the libs
          ((and (pair? libs) (not bld-osx?) (not bld-nt?)) (loop archives '()))
          ((bld-pie-relocation-error? (bld-log-string log))
           (let ((not-pic
                   (filter (lambda (a)
                             (let* ((probe (bld-preload-so builddir "native-probe"))
                                    (plog (string-append probe ".log")))
                               (and (not (zero? (bld-system->log (bld-preload-link-cmd (list a) libs probe) plog)))
                                    (bld-pie-relocation-error? (bld-log-string plog)))))
                           archives)))
             (when (null? not-pic)
               (bld-echo-log log) (bld-command-failed rc cmd))
             (for-each bld-warn-not-pic not-pic)
             ;; the libs were dropped to get here (the retry above), but it was
             ;; an archive that failed: the rest still need them, a C++ one for
             ;; its runtime
             (loop (filter (lambda (a) (not (member a not-pic))) archives) all-libs)))
          (else (bld-echo-log log) (bld-command-failed rc cmd)))))))

(define (bld-one-static-link form)
  (let ((kind (car form)))
    (cond
      ((string=? kind "archive")
       (let ((path (cadr form)))
         (if bld-osx?
             (string-append "-Wl,-force_load," (bld-sh-quote path))
             (string-append "-Wl,--whole-archive " (bld-sh-quote path) " -Wl,--no-whole-archive"))))
      ;; ["static" "object" path]: one object file, linked whole. Native regions
      ;; compile to one (bld-add-native-regions!). The -lm that sqrt, pow and the
      ;; rest need is in every platform's bld-link-libs, which follows.
      ((string=? kind "object")
       (bld-sh-quote (cadr form)))
      ((string=? kind "lib")
       (let* ((lib (cadr form)) (dir (caddr form))
              (L (if (> (string-length dir) 0) (string-append "-L" dir " ") "")))
         ;; -Bstatic forces the .a over a .so of the same -l name (GNU ld). macOS's
         ;; ld64 has no -Bstatic; there an :archive path is the reliable form.
         (if bld-osx?
             (string-append (if (> (string-length dir) 0) (string-append "-L" (bld-sh-quote dir) " ") "") "-l" lib)
             (string-append (if (> (string-length dir) 0) (string-append "-L" (bld-sh-quote dir) " ") "") "-Wl,-Bstatic -l" lib " -Wl,-Bdynamic"))))
      (else ""))))

;; Does a ("lib" name libdir) static form resolve for the link that will use it?
;; An :optional native given as :static {:lib …} is only handed to the linker
;; when it does (jolt.main.natives/encode-natives asks), so a host without the library
;; builds and loads it at runtime instead of failing the whole link. The probe
;; links a trivial program with the same fragment bld-one-static-link emits —
;; -Bstatic included on ELF, so a lib with only a .so is a miss there too, as it
;; would be in the real link. Cached per machine + lib + dir; only optional
;; {:lib} natives ever reach it.
(define bld-lib-probe-cache (make-hashtable string-hash string=?))
(define (bld-static-lib-links? name dir)
  (let ((key (string-append (bld-eff-machine) "\x0;" (bld-cc) "\x0;" name "\x0;" dir)))
    (let ((hit (hashtable-ref bld-lib-probe-cache key 'none)))
      (if (not (eq? hit 'none))
          hit
          (let ((ok (string=?
                      "0"
                      (bld-sh-capture
                        (string-append
                          "d=$(mktemp -d) && printf 'int main(void){return 0;}\\n' > \"$d/p.c\" && "
                          (bld-cc) " " (bld-arch-flag) " \"$d/p.c\" "
                          (bld-one-static-link (list "lib" name dir))
                          " -o \"$d/p\" >/dev/null 2>&1; rc=$?; rm -rf \"$d\"; echo $rc")))))
            (hashtable-set! bld-lib-probe-cache key ok)
            ok)))))
(def-var! "jolt.host" "build-lib-links?"
  (lambda (name dir target target-pack)
    (parameterize ((bld-target (if (string? target) target #f))
                   (bld-target-pack (if (string? target-pack) target-pack #f)))
      (bld-static-lib-links? (jolt-str-render-one name)
                             (if (string? dir) dir "")))))

;; --- a {:lib} native has to supply what the app binds ----------------------
;; A ("lib" name libdir) form is linked like any -l library: the linker keeps an
;; archive member only when other linked code references one of its symbols. A
;; defcfn is no such reference, because the binary looks its symbol up when it
;; runs (jolt-ffi-dlsym-native, then the process table). So a {:lib} naming the
;; library the app calls directly links cleanly and the binary dies at the first
;; call with "no entry for <sym>". {:lib} is right for a library an :archive
;; native depends on (stdc++ under a C++ archive, which the archive's own
;; references pull in); for anything the app binds, {:archive} force-loads it.
;; The link stays as it is; after it, every symbol the app binds that one of its
;; {:lib} archives defines must be in the binary, or the build fails naming the
;; :archive form that would put it there.

;; The C symbols the emitted app binds. Each foreign binding emit-ffi-fn writes
;; resolves its symbol through one of these two runtime entries, with the symbol
;; as the string literal right after the name, so the emitted text names exactly
;; the bindings the binary carries — after any tree shake, and including a
;; dependency's. The static-native smoke's {:lib} case fails if either shape
;; stops matching what the backend writes.
(define bld-ffi-symbol-entries '("(jolt-ffi-dlsym-native \"" "(jolt-ffi-varargs-cache \""))
(define (bld-ffi-symbols-in strs)
  (let ((seen (make-hashtable string-hash string=?)))
    (define (prefix-at? s i p)
      (let ((n (string-length s)) (m (string-length p)))
        (and (<= (+ i m) n)
             (let loop ((k 0))
               (or (= k m)
                   (and (char=? (string-ref s (+ i k)) (string-ref p k)) (loop (+ k 1))))))))
    ;; the literal opening at q (a #\"): its end, past escapes, read back by the
    ;; Scheme reader so an escaped character comes out as the character
    (define (literal-at s q)
      (let ((n (string-length s)))
        (let loop ((j (+ q 1)))
          (cond ((>= j n) #f)
                ((char=? (string-ref s j) #\\) (loop (+ j 2)))
                ((char=? (string-ref s j) #\")
                 (read (open-string-input-port (substring s q (+ j 1)))))
                (else (loop (+ j 1)))))))
    (for-each
      (lambda (s)
        (when (string? s)
          (let ((n (string-length s)))
            (let loop ((i 0))
              (when (< i n)
                (when (char=? (string-ref s i) #\()
                  (for-each
                    (lambda (p)
                      (when (prefix-at? s i p)
                        (let ((sym (literal-at s (+ i (string-length p) -1))))
                          (when (string? sym) (hashtable-set! seen sym #t)))))
                    bld-ffi-symbol-entries))
                (loop (+ i 1)))))))
      strs)
    (vector->list (hashtable-keys seen))))

(define bld-nm-tool
  (delay
    (let loop ((ts '("nm" "llvm-nm")))
      (cond ((null? ts) #f)
            ((jolt-which (car ts)) (car ts))
            (else (loop (cdr ts)))))))

;; `nm -g -P` of FILE: (defined . undefined), two hashtables of C names. Mach-O
;; names carry a leading underscore the C name does not, and GNU nm prints an
;; ELF symbol bound to a version as name@VERSION (memcpy@GLIBC_2.14,
;; uuid_generate@UUID_1.0), so both are cut back to the C name; an archive's
;; member headers ("libx.a[x.o]:") have one field and drop out. #f when nm fails.
(define (bld-nm-symbols nm file builddir)
  (let-values (((rc out) (jolt-run-capture (list nm "-g" "-P" file))))
    (and (eqv? rc 0)
         (let ((defined (make-hashtable string-hash string=?))
               (undefined (make-hashtable string-hash string=?))
               (ip (open-input-string out)))
           (let loop ()
             (let ((l (get-line ip)))
               (unless (eof-object? l)
                 (let* ((sp (let find ((i 0))
                              (cond ((>= i (string-length l)) #f)
                                    ((char=? (string-ref l i) #\space) i)
                                    (else (find (+ i 1))))))
                        (name (and sp (substring l 0 sp)))
                        (type (and sp (< (+ sp 1) (string-length l)) (string-ref l (+ sp 1)))))
                   (when (and name type (> (string-length name) 0))
                     (let* ((c (if (and (bld-tgt-osx?) (char=? (string-ref name 0) #\_))
                                   (substring name 1 (string-length name))
                                   name))
                            (c (let at ((i 0))
                                 (cond ((>= i (string-length c)) c)
                                       ((and (> i 0) (char=? (string-ref c i) #\@)) (substring c 0 i))
                                       (else (at (+ i 1)))))))
                       (hashtable-set! (if (memv type '(#\U #\w #\v)) undefined defined) c #t))))
                 (loop))))
           (close-port ip)
           (cons defined undefined)))))

;; The archive a ("lib" name libdir) form links, found the way the linker finds
;; it: the native's :libdir first, then the compiler's own search path
;; (-print-file-name, which answers the bare name back on a miss). #f when there
;; is none — or, on macOS, when the :libdir holds a shared form ld64 would take
;; over the .a, which leaves nothing for this check to catch.
(define (bld-lib-archive name dir)
  (let ((file (string-append "lib" name ".a"))
        (in-dir (lambda (f) (and (> (string-length dir) 0)
                                 (file-exists? (string-append dir "/" f))
                                 (string-append dir "/" f)))))
    (cond
      ((and (bld-tgt-osx?)
            (or (in-dir (string-append "lib" name ".dylib")) (in-dir (string-append "lib" name ".tbd"))))
       #f)
      ((in-dir file) => (lambda (p) p))
      (else
       (let ((p (bld-sh-capture (string-append (bld-cc) " " (bld-arch-flag)
                                               " -print-file-name=" file " 2>/dev/null"))))
         (and (> (string-length p) 0) (not (string=? p file)) (file-exists? p) p))))))

(define (bld-render-lib-static name dir)
  (string-append "{:lib \"" name "\"" (if (> (string-length dir) 0) (string-append " :libdir \"" dir "\"") "") "}"))

(define (bld-check-lib-native-symbols! natives app-strs out-path)
  (let ((libs (filter (lambda (f) (string=? (car f) "lib")) (bld-static-forms natives))))
    (unless (or (null? libs) (bld-cross?))
      (let ((declared (bld-ffi-symbols-in app-strs))
            (builddir (string-append out-path ".build")))
        (unless (null? declared)
          (let ((nm (force bld-nm-tool)))
            (if (not nm)
                (display "jolt build: note — no nm on PATH, so the build did not check that its :static {:lib} natives supply the symbols the app binds\n")
                (let ((bin (bld-nm-symbols nm out-path builddir)))
                  (if (not bin)
                      (display (string-append "jolt build: note — nm could not read " out-path
                                              ", so the build did not check its :static {:lib} natives\n"))
                      ;; a name the binary defines, or imports from a library it
                      ;; links, resolves when the binary runs
                      (let ((absent (filter (lambda (s) (not (or (hashtable-ref (car bin) s #f)
                                                                 (hashtable-ref (cdr bin) s #f))))
                                            declared)))
                        (unless (null? absent)
                          (let ((problems
                                  (fold-left
                                    (lambda (acc form)
                                      (let* ((name (cadr form)) (dir (caddr form))
                                             (archive (bld-lib-archive name dir))
                                             (syms (and archive (bld-nm-symbols nm archive builddir))))
                                        (if (not syms)
                                            acc
                                            (let ((missing (filter (lambda (s) (hashtable-ref (car syms) s #f)) absent)))
                                              (if (null? missing) acc
                                                  (cons (list name dir archive (list-sort string<? missing)) acc))))))
                                    '() libs)))
                            (unless (null? problems)
                              ;; the binary would fail at its first call; do not
                              ;; leave it where it can be shipped
                              (when (file-exists? out-path) (delete-file out-path))
                              (error 'jolt-build (bld-lib-native-message (reverse problems))))))))))))))))

(define (bld-lib-native-message problems)
  (apply string-append
    (map (lambda (p)
           (let* ((name (car p)) (dir (cadr p)) (archive (caddr p)) (syms (cadddr p))
                  (one? (null? (cdr syms)))
                  (names (fold-left (lambda (s x) (string-append s ", " x)) (car syms) (cdr syms))))
             (string-append
               "the binary is missing " names ", which the app binds (defcfn) from the\n"
               "  :jolt/native with :static " (bld-render-lib-static name dir) ".\n"
               "  A {:lib} native is linked like any -l library: the linker keeps only the\n"
               "  archive members other linked code calls, and a defcfn makes no such call\n"
               "  (the binary looks " (if one? "the symbol" "each symbol") " up when it runs), so the first\n"
               "  call would fail with \"no entry for " (car syms) "\". Link the whole archive instead:\n"
               "    :static {:archive \"" archive "\"}\n")))
         problems)))

;; Walk an embed root recursively; return (resource-name . abspath) pairs, where
;; resource-name is the "/"-joined path under the root (what io/resource is asked for).
;; Names are walked sorted: the resources are emitted into the build in this
;; order, and the OS's directory order differs between filesystems and machines,
;; so a build from the same sources would not come out the same.
(define (bld-walk-files root rel acc)
  (let ((dir (if (string=? rel "") root (string-append root "/" rel))))
    (fold-left
      (lambda (acc name)
        (let* ((relpath (if (string=? rel "") name (string-append rel "/" name)))
               (full (string-append root "/" relpath)))
          (if (file-directory? full)
              (bld-walk-files root relpath acc)
              (cons (cons relpath full) acc))))
      acc
      (sort string<? (directory-list dir)))))

;; A file's bytes as a Scheme expression that rebuilds them. Text that is valid
;; UTF-8 goes out as (string->utf8 "…"), the compact spelling; anything else (an
;; image, a font, a keystore) as a #vu8 literal, because decoding it as UTF-8
;; would replace every invalid sequence with U+FFFD and bake a corrupted copy.
(define (bld-bytes-lit bv)
  (let ((s (utf8->string bv)))
    (if (bytevector=? (string->utf8 s) bv)
        (ei-bytes-lit s)
        (bld-bytevector-lit bv))))
;; Chez's reader recurses once per element of a #vu8, so one literal of a few MB
;; overflows the stack limit when flat.ss is read back (#2574). A longer one goes
;; out in rows that a macro joins while flat.ss compiles: the binary holds the same
;; one bytevector constant, with nothing to do at startup.
(define bld-bytes-row 65536)
(define (bld-bytevector-lit bv)
  (define (lit b) (with-output-to-string (lambda () (write b))))
  (let ((n (bytevector-length bv)))
    (if (fx<=? n bld-bytes-row)
        (lit bv)
        (let ((out (open-output-string)))
          (put-string out
            (string-append
              "(let-syntax ((join (lambda (x) (syntax-case x () ((k row ...)"
              " (let ((bv (make-bytevector " (number->string n) ")))"
              " (let loop ((rows (map syntax->datum (syntax (row ...)))) (at 0))"
              " (unless (null? rows)"
              " (let ((n (bytevector-length (car rows))))"
              " (bytevector-copy! (car rows) 0 bv at n) (loop (cdr rows) (+ at n)))))"
              " (list (syntax quote) (datum->syntax (syntax k) bv))))))))\n(join"))
          (do ((at 0 (fx+ at bld-bytes-row))) ((fx>=? at n))
            (let* ((k (fxmin bld-bytes-row (fx- n at))) (row (make-bytevector k)))
              (bytevector-copy! bv at row 0 k)
              (put-string out "\n")
              (put-string out (lit row))))
          (put-string out "))")
          (get-output-string out)))))

(define (bld-emit-embedded-resource out name bv)
  (put-string out (string-append
                    "(register-public-embedded-resource! " (ei-str-lit name)
                    " " (bld-bytes-lit bv) ")\n")))

;; --- dependency roots, packed like an uberjar (#1232) ------------------------
;; A dependency's files are reached through the roots the build resolved: its
;; gitlibs checkout, its ~/.m2 jar, its :local/root. Those are absolute paths on
;; the BUILD machine, so a library that reads its own resource
;; (selmer.validator slurps "selmer-error-template.html" at load) worked there
;; and nowhere else. The build bakes every dependency root into the binary
;; instead, the way an uberjar packs the whole classpath, keyed by the
;; root-relative name io/resource asks for.
;;
;; The classpath's precedence carries over: the first root that holds a name
;; wins, the project's own paths shadow every dependency, and a name jolt itself
;; supplies (an install root, or a source this jolt carries embedded) stays
;; jolt's — an embedded key outranks every root at runtime, so baking a
;; library's copy of, say, babashka/fs.clj would replace jolt's. Left out:
;; compiled JVM classes and ClojureScript sources, which jolt never loads; any
;; file the project excludes (deps.edn :jolt/build {:exclude-resources [glob …]});
;; and the source of every namespace the build compiled into the image, which
;; the binary never reads again (its namespaces are pre-registered, so a require
;; of one is a no-op).
;; Any other source stays: a file a namespace (load)s runs in the binary, and a
;; namespace reached only at runtime is loaded from its embedded copy.

;; The dependency roots: every source root that is not one of the project's own
;; paths (EXT-ROOTS, project-relative, resolved the way jolt.deps resolves them
;; against JOLT_PWD), one of its :embed dirs, or one of jolt's install roots.
(define (bld-project-roots ext-roots)
  (let ((pdir (or (getenv "JOLT_PWD") ".")))
    (map (lambda (r) (if (path-absolute? r) r (string-append pdir "/" r)))
         (bld-strs ext-roots))))
(define (bld-dep-roots ext-roots embed-dirs)
  (let ((own (append (bld-project-roots ext-roots) (bld-strs embed-dirs) ldr-install-roots)))
    (filter (lambda (r) (and (string? r) (not (member r own))))
            (get-source-roots))))

;; (name . thunk) per file under ROOT, the thunk reading its bytes: a directory
;; is walked, a jar's entries are listed from its central directory.
(define (bld-root-files root)
  (cond
    ((file-directory? root)
     (map (lambda (rp) (cons (car rp) (lambda () (read-file-bytes-on-disk (cdr rp)))))
          (reverse (bld-walk-files root "" '()))))
    ((root-jar-index root)
     => (lambda (d)
          (fold-right
            (lambda (n acc)
              (if (bld-suffix? n "/")
                  acc
                  (cons (cons n (lambda () (zipdir-entry-bytes d (hashtable-ref (zipdir-table d) n #f))))
                        acc)))
            '()
            (zipdir-names d))))
    (else '())))

(define (bld-root-has? root name) (and (cdr (resource-candidate root name)) #t))

;; Is NAME the source file of one of the namespaces in BAKED — a table of their
;; root-relative paths without extension (ns-name->rel)?
(define (bld-baked-source? baked name)
  (exists (lambda (ext)
            (and (bld-suffix? name ext)
                 (hashtable-ref baked (substring name 0 (- (string-length name) (string-length ext))) #f)))
          ldr-source-exts))

;; Does glob PAT match the root-relative resource NAME? `*` is any run within one
;; path segment, `**` any run across segments (so `**/` also matches no
;; directory at all), `?` one character other than `/`; a pattern ending in `/`
;; names everything under that directory. Everything else matches itself.
(define (bld-glob-match? pat name)
  (let* ((pat (if (bld-suffix? pat "/") (string-append pat "**") pat))
         (pn (string-length pat)) (sn (string-length name)))
    (let m ((i 0) (j 0))
      (cond
        ((= i pn) (= j sn))
        ((char=? (string-ref pat i) #\*)
         (if (and (< (+ i 1) pn) (char=? (string-ref pat (+ i 1)) #\*))
             (let ((k (+ i 2)))
               (or (and (< k pn) (char=? (string-ref pat k) #\/) (m (+ k 1) j))
                   (let try ((jj j))
                     (or (m k jj) (and (< jj sn) (try (+ jj 1)))))))
             (let try ((jj j))
               (or (m (+ i 1) jj)
                   (and (< jj sn) (not (char=? (string-ref name jj) #\/)) (try (+ jj 1)))))))
        ((= j sn) #f)
        ((char=? (string-ref pat i) #\?)
         (and (not (char=? (string-ref name j) #\/)) (m (+ i 1) (+ j 1))))
        (else (and (char=? (string-ref pat i) (string-ref name j)) (m (+ i 1) (+ j 1))))))))

;; Did the project exclude NAME from the baked dependency resources? A dependency
;; can ship files no jolt program reads — ClojureScript externs (`*.ext.js`,
;; Closure compiler input) are the large case, an 11 MB js-joda one among them
;; — and only the project can tell such a file from a `.js` it serves.
(define (bld-resource-excluded? name)
  (exists (lambda (pat) (bld-glob-match? pat name)) (bld-exclude-resources)))

;; ((name . bytes) ...) to bake from the dependency roots, first root first.
(define (bld-dep-resources ext-roots embed-dirs baked-ns)
  (let ((seen (make-hashtable string-hash string=?))
        (baked (make-hashtable string-hash string=?))
        (project (bld-project-roots ext-roots)))
    (for-each (lambda (n) (hashtable-set! baked (ns-name->rel n) #t)) baked-ns)
    ;; a project :embed file is baked under its own name below; the dependency's
    ;; copy would be overwritten by it, so it is not baked at all
    (for-each (lambda (root)
                (when (file-directory? root)
                  (for-each (lambda (rp) (hashtable-set! seen (car rp) #t))
                            (bld-walk-files root "" '()))))
              (bld-strs embed-dirs))
    (let loop ((roots (bld-dep-roots ext-roots embed-dirs)) (acc '()))
      (if (null? roots)
          (reverse acc)
          (loop (cdr roots)
                (fold-left
                  (lambda (acc f)
                    (let ((n (car f)))
                      (cond
                        ((hashtable-ref seen n #f) acc)
                        (else
                         (hashtable-set! seen n #t)
                         (if (or (bld-suffix? n ".class")
                                 (bld-suffix? n ".cljs")
                                 (bld-resource-excluded? n)
                                 (bld-baked-source? baked n)
                                 (embedded-resource-has? n)
                                 (exists (lambda (r) (bld-root-has? r n)) project)
                                 (exists (lambda (r) (bld-root-has? r n)) ldr-install-roots))
                             acc
                             (cons (cons n ((cdr f))) acc))))))
                  acc
                  (bld-root-files (car roots))))))))

;; Collect all embedded resources (dependency roots + :embed dirs) as ((name . bytes) ...).
(define (bld-collect-embeds embed-dirs ext-roots baked-ns)
  (let ((acc (bld-dep-resources ext-roots embed-dirs baked-ns)))
    (for-each
      (lambda (root)
        (when (file-directory? root)
          (for-each
            (lambda (rp)
              (set! acc (append acc (list (cons (car rp) (read-file-bytes-on-disk (cdr rp)))))))
            (bld-walk-files root "" '()))))
      (bld-strs embed-dirs))
    acc))

;; Emit register-embedded-resource! per file under each embed dir, after the
;; dependency roots' files (bld-dep-resources; BAKED-NS names the namespaces
;; compiled into the image). Used when the lazy blob is disabled (non-split or
;; --no-lazy-ns).
(define (bld-emit-embeds out embed-dirs ext-roots baked-ns)
  (for-each (lambda (nb) (bld-emit-embedded-resource out (car nb) (cdr nb)))
            (bld-collect-embeds embed-dirs ext-roots baked-ns)))

;; --- lazy compiled app units & lazy blob (#2590) -----------------------------
;; Modes:
;;   'default  Tier 1: :include namespaces, class providers not loaded during
;;             step 1, and :embed/dep resources live in app_lazy.blob outside
;;             the boot image (100% semantically transparent).
;;   'all      Tier 1 + Tier 2 (--lazy-ns / :jolt/build {:lazy-ns true}): pure-def
;;             namespaces inside the static :require closure also become lazy
;;             compiled units loaded on first var deref / require.
;;   'off      Everything eager in the boot image (legacy layout).
(define bld-lazy-mode
  (sa-make-process-parameter 'all "a build takes over the process, and its compile workers read it"))
(define bld-eager-names
  (sa-make-process-parameter '() "a build takes over the process, and its compile workers read it"))
(define bld-app-blob-path
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))
(define bld-lazy-unit-entries
  (sa-make-process-parameter '() "a build takes over the process, and its compile workers read it"))
(define bld-finalize-blob!
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))

;; Does NS (whose source file is FILE) consist solely of pure definitions so it
;; can safely defer loading until one of its vars or the namespace itself is
;; touched? Delegates to loader.ss's shared allowlist classifier over raw source
;; (read with #= read-eval disabled and tagged forms unexpanded, allowing
;; defrecord/deftype/defprotocol because bld-emit-lazy-providers! emits class
;; providers for lazy types and protocol interfaces).
(define (bld-ns-lazy-eligible? ns file)
  (guard (e (#t #f))
    (jolt-source-lazy-pure? (ldr-read-source file) #t)))

;; Static :require/:use closure ONLY (no :include, no class providers), starting
;; from NAMES. Uses bld-ns-required already populated by bld-require-closure.
(define (bld-static-require-set names)
  (let ((seen (make-hashtable string-hash string=?)))
    (let walk ((xs names))
      (unless (null? xs)
        (let ((n (car xs)))
          (unless (hashtable-ref seen n #f)
            (hashtable-set! seen n #t)
            (walk (hashtable-ref bld-ns-required n '()))))
        (walk (cdr xs))))
    seen))

;; Partition ORDERED into a hashtable of lazy namespace names (ns -> #t).
;; In 'default mode (Tier 1), everything outside the entry's static require
;; closure, step-1 loaded namespaces, data readers, and explicit :eager list
;; becomes lazy (:include, class providers, dynamic/poller units).
;; In 'all mode (Tier 2, --lazy-ns), pure-def namespaces inside the static
;; closure also become lazy; entry-ns, data readers, explicit :eager, and
;; namespaces with top-level side effects stay eager.
(define (bld-partition-lazy-nses ordered entry-ns step1-loaded reader-pairs mode eager-names)
  (let ((lazy (make-hashtable string-hash string=?)))
    (unless (eq? mode 'off)
      (let ((static-set (bld-static-require-set (list entry-ns)))
            (reader-set (make-hashtable string-hash string=?))
            (eager-set  (make-hashtable string-hash string=?)))
        (for-each (lambda (p) (hashtable-set! reader-set (car p) #t)) reader-pairs)
        (for-each (lambda (n) (hashtable-set! eager-set n #t)) eager-names)
        (hashtable-set! eager-set entry-ns #t)
        (for-each
          (lambda (nf)
            (let ((ns (car nf)) (file (cdr nf)))
              (unless (or (hashtable-ref eager-set ns #f)
                          (hashtable-ref reader-set ns #f))
                (let ((in-boot? (or (hashtable-ref static-set ns #f)
                                    (hashtable-ref step1-loaded ns #f))))
                  (cond
                    ((not in-boot?)
                     (hashtable-set! lazy ns (if (bld-ns-lazy-eligible? ns file) 'pure 'impure)))
                    ((and (eq? mode 'all) (bld-ns-lazy-eligible? ns file))
                     (hashtable-set! lazy ns 'pure)))))))
          ordered)))
    lazy))

;; The namespaces in LAZY-SET that NS directly :requires, so
;; ensure-lazy-ns-unit! loads them before NS. Class providers are NOT included
;; here — they autoload on first class/member reference at runtime (including
;; them would both defeat lazy provider loading and create cycles such as
;; jolt.time.impl -> java.time.Instant -> jolt.time.instant -> jolt.time.impl).
(define (bld-lazy-deps-of ns file lazy-set)
  (let ((reqs (hashtable-ref bld-ns-required ns '())))
    (let loop ((xs reqs) (acc '()))
      (if (null? xs)
          (reverse acc)
          (let ((d (car xs)))
            (loop (cdr xs)
                  (if (and (not (string=? d ns))
                           (hashtable-ref lazy-set d #f)
                           (not (member d acc)))
                      (cons d acc)
                      acc)))))))

;; Emit one deterministic (register-class-provider! ...) per lazy namespace
;; covering every non-core class provider, member claim, defrecord/deftype class
;; (both unmunged tag and munged JVM FQN), and defprotocol interface defined in
;; LAZY-SET, so first class/ctor/member/interface reference autoloads its lazy
;; unit identically to `jolt run` while keeping app-post.ss byte-reproducible.
(define (bld-emit-lazy-providers! out lazy-set)
  (let ((by-ns (make-hashtable string-hash string=?))
        (type-by-ns (make-hashtable string-hash string=?))
        (type-aliases '())
        (coords (make-hashtable string-hash string=?)))
    (define (add-claim! tbl ns entry)
      (let ((cur (hashtable-ref tbl ns '())))
        (unless (member entry cur)
          (hashtable-set! tbl ns (cons entry cur)))))
    (define (munge-ns ns)
      (list->string (map (lambda (c) (if (char=? c #\-) #\_ c)) (string->list ns))))
    (for-each
      (lambda (p)
        (let ((ins (vector-ref p 0))
              (coord (vector-ref p 1))
              (classes (vector-ref p 2)))
          (when (and (not (lib-core-provider? p))
                     (hashtable-ref lazy-set ins #f))
            (when (and coord (not (hashtable-ref coords ins #f)))
              (hashtable-set! coords ins coord))
            (for-each (lambda (c) (add-claim! by-ns ins c)) classes))))
      lib-class-providers)
    ;; Member claims on runtime classes (e.g. java.util.TimeZone#getDisplayName)
    (let-values (((ks vs) (jolt-with-mutex lib-claims-mu (hashtable-entries lib-member-claims-tbl))))
      (vector-for-each
        (lambda (k p)
          (let ((ins (vector-ref p 0)))
            (when (and (not (lib-core-provider? p))
                       (hashtable-ref lazy-set ins #f))
              (add-claim! by-ns ins k))))
        ks vs))
    ;; defrecord/deftype classes defined in lazy namespaces: register exact
    ;; qualified spellings (unmunged tag + munged JVM FQN) without simple-name
    ;; expansion, and record munged->unmunged canonical aliases for hyphenated nses.
    (let-values (((ks vs) (jolt-with-mutex rec-tbl-mu (hashtable-entries chez-record-shapes-tbl))))
      (vector-for-each
        (lambda (k _v)
          (let ((idx (bld-find-substring k "/->" 0)))
            (when idx
              (let ((ns (substring k 0 idx))
                    (nm (substring k (+ idx 3) (string-length k))))
                (when (hashtable-ref lazy-set ns #f)
                  (let* ((canon (string-append ns "." nm))
                         (munged (string-append (munge-ns ns) "." nm)))
                    (add-claim! type-by-ns ns canon)
                    (add-claim! type-by-ns ns munged)
                    (unless (string=? munged canon)
                      (unless (assoc munged type-aliases)
                        (set! type-aliases (cons (cons munged canon) type-aliases))))))))))
        ks vs))
    ;; defprotocol interfaces defined in lazy namespaces: register exact qualified
    ;; spellings so Class/forName or interface lookup loads its lazy unit.
    (let-values (((ifaces keys) (jolt-with-mutex rec-tbl-mu (hashtable-entries proto-iface-keys))))
      (vector-for-each
        (lambda (iface key)
          (let ((idx (bld-find-substring key "/" 0)))
            (when idx
              (let ((ns (substring key 0 idx))
                    (nm (substring key (+ idx 1) (string-length key))))
                (when (hashtable-ref lazy-set ns #f)
                  (add-claim! type-by-ns ns iface)
                  (add-claim! type-by-ns ns (string-append ns "." nm)))))))
        ifaces keys))
    (for-each
      (lambda (al)
        (put-string out (string-append
                          "(register-lazy-type-alias! " (ei-str-lit (car al)) " "
                          (ei-str-lit (cdr al)) ")\n")))
      (list-sort (lambda (a b) (string<? (car a) (car b))) type-aliases))
    (let ((sorted-nses (list-sort string<? (vector->list (hashtable-keys by-ns)))))
      (for-each
        (lambda (ins)
          (let ((coord (hashtable-ref coords ins #f))
                (entries (list-sort string<? (hashtable-ref by-ns ins '()))))
            (put-string out (string-append
                              "(register-class-provider! " (ei-str-lit ins) " "
                              (if coord (ei-str-lit coord) "#f") " '("))
            (for-each (lambda (e) (put-string out (ei-str-lit e)) (put-string out " "))
                      entries)
            (put-string out "))\n")))
        sorted-nses))
    (let ((sorted-type-nses (list-sort string<? (vector->list (hashtable-keys type-by-ns)))))
      (for-each
        (lambda (ins)
          (let ((entries (list-sort string<? (hashtable-ref type-by-ns ins '()))))
            (put-string out (string-append
                              "(register-lazy-type-provider! " (ei-str-lit ins) " '("))
            (for-each (lambda (e) (put-string out (ei-str-lit e)) (put-string out " "))
                      entries)
            (put-string out "))\n")))
        sorted-type-nses))))

;; Pack EMBEDS ((name . bytes) ...) and LAZY-UNITS ((ns src so deps) ...) into
;; BLOB-PATH, each entry compressed with bytevector-compress. The blob is
;; self-describing: a 16-byte header [index-off:u64 LE][index-len:u64 LE] points
;; to the trailing compressed (res-index . fasl-index), so app-post.ss never
;; embeds binary byte offsets and stays byte-reproducible across builds.
(define (bld-write-lazy-blob! blob-path embeds lazy-units)
  (let ((out (open-file-output-port blob-path (file-options no-fail) (buffer-mode block)))
        (off 16)
        (res-idx '())
        (fasl-idx '()))
    (define (put-entry! raw)
      (let* ((comp (bytevector-compress raw))
             (len (bytevector-length comp))
             (at off))
        (put-bytevector out comp)
        (set! off (+ off len))
        (cons at len)))
    ;; Reserve 16-byte header: [index-off : u64 LE][index-len : u64 LE]
    (put-bytevector out (make-bytevector 16 0))
    (for-each
      (lambda (nb)
        (let ((ol (put-entry! (cdr nb))))
          (set! res-idx (cons (list (car nb) (car ol) (cdr ol)) res-idx))))
      embeds)
    (for-each
      (lambda (lu)
        (let* ((ns (car lu))
               (so (caddr lu))
               (ol (put-entry! (read-file-bytes so))))
          (set! fasl-idx (cons (list (string-append "lazy:ns:" ns) (car ol) (cdr ol)) fasl-idx))))
      lazy-units)
    (let* ((idx-raw (string->utf8 (with-output-to-string
                                    (lambda () (write (cons (reverse res-idx) (reverse fasl-idx)))))))
           (idx-ol (put-entry! idx-raw))
           (hdr (make-bytevector 16 0)))
      (bytevector-u64-set! hdr 0 (car idx-ol) (endianness little))
      (bytevector-u64-set! hdr 8 (cdr idx-ol) (endianness little))
      (flush-output-port out)
      (set-port-position! out 0)
      (put-bytevector out hdr))
    (close-port out)
    blob-path))

;; Write a C header defining `const unsigned char jolt_app_blob[]` for cc-linked
;; builds (--signable, build-with-cc, --library).
(define (bld-write-app-blob-header! blob-path h)
  (let* ((bv (read-file-bytes blob-path))
         (n (bytevector-length bv))
         (p (open-output-file h 'replace)))
    (put-string p "#include <stdint.h>\nconst unsigned char jolt_app_blob[] = {\n")
    (do ((i 0 (fx+ i 1))) ((fx= i n))
      (put-string p (vector-ref bld-hex-bytes (bytevector-u8-ref bv i)))
      (when (fx= (fxand i 15) 15) (put-char p #\newline)))
    (put-string p (string-append "\n};\nconst uint64_t jolt_app_blob_len = " (number->string n) "ULL;\n"))
    (close-port p)))

;; Namespaces defined in the runtime image before the CLI loads jolt.main and
;; its require closure. By the time build-binary is called, jolt.main has loaded
;; jolt.ffi and other lazy stdlib namespaces into THIS process, but those are not
;; in the app image being written. Re-snapshotting loaded-ns there silently
;; leaves their vars interned but UNBOUND in a source-mode-built app/library.
;;
;; The baseline is taken in loader.ss, and bld-runtime-manifest below loads
;; loader.ss last but for java/ffi.ss (which defines no namespace of its own) —
;; so the baseline is exactly the set an app image inherits. A load added after
;; loader.ss there makes the baseline too SMALL, an over-emit that costs bytes;
;; too large is the direction that leaves vars unbound.
(define bld-boot-loaded (ldr-runtime-image-ns-copy))

;; --- the build --------------------------------------------------------------
;; entry-ns: the app's main namespace (a string). out-path: the binary to write.
;; mode: "dev" | "release" | "optimized". Every form runs through jolt.passes/
;; run-passes (const-fold always; type inference in every mode but dev; inline +
;; scalar-replace additionally when direct-linked). Deps + source roots are already
;; applied by the caller.
;; natives: encoded :jolt/native libs to load at startup. embed-dirs: dirs whose
;; files bake into the binary (single-file). ext-roots: project-relative io/resource
;; roots resolved at runtime against JOLT_PWD (ship-alongside resources).
;; allow-dynamic: "ns/name" strings the project and its deps vouch never resolve
;; vars at runtime in the built binary (deps.edn :jolt/tree-shake {:allow-dynamic
;; […]}); dce-shake skips them in its bail and compiler-needed scans (see
;; dce-bail-scan). '() when nothing declared one.
;; direct-link?: closed-world direct-linking (app->app calls bind directly; a plain
;; def is frozen, ^:redef/^:dynamic stay var-routed). The caller (jolt.main) turns
;; this ON for release and optimized and OFF for --dev / --no-direct-link.
(define (bld-suffix? s suf)
  (let ((n (string-length s)) (m (string-length suf)))
    (and (>= n m) (string=? (substring s (- n m) n) suf))))
;; Does the last segment of path P carry an extension? A leading dot (a dotfile)
;; is not one. Both separators count, so a Windows -o is read the same way.
(define (bld-has-extension? p)
  (let loop ((i (fx- (string-length p) 1)))
    (cond ((fx<? i 1) #f)
          ((memv (string-ref p i) '(#\/ #\\)) #f)
          ((char=? (string-ref p i) #\.)
           (not (memv (string-ref p (fx- i 1)) '(#\/ #\\))))
          (else (loop (fx- i 1))))))
;; The shared-library suffix for the OUTPUT's platform.
(define (bld-library-suffix)
  (cond ((bld-tgt-nt?) ".dll") ((bld-tgt-osx?) ".dylib") (else ".so")))
;; --- derive namespace roots from the require graph ---------------------------
;; Walk top-level forms in a source file and return the list of namespace name
;; STRINGS that this file requires (via ns :require/:use clauses and top-level
;; require/use forms). Only top-level forms are inspected — no recursion into
;; subforms, the compilation-unit rule ce-scan-requires! follows too (a require
;; in a fn body registers nothing until it runs). Specs are parsed through
;; the shared expand-spec + parse-libspec (loader.ss / ns.ss), matching the
;; loader's semantics exactly.
;; A libspec that only establishes an alias pulls nothing into the build. At
;; runtime `require` interns the namespace without loading it (ns.ss
;; ns-load+register), so counting it as a dependency would emit the target into
;; the binary and run its top level — the opposite of what :as-alias asks for. The
;; alias itself is still replayed, by bld-scan-spec!. Mirrors clojure.core's
;; load-lib, which picks its loader with `need-ns (or as use)`.
(define (bld-spec-alias-only? parsed use?)
  (let ((opt-names (map car (cdr parsed))))
    (and (member "as-alias" opt-names)
         (not (member "as" opt-names))
         (not use?))))

;; FILE's top-level forms as data, read in scan mode — the one read the require
;; scan makes of each file; its requires and the classes it names both come off
;; it (it used to read every file twice, once for each).
;;
;; scan mode: this read happens BEFORE any namespace is loaded, so alias-resolved
;; auto keywords (::alias/kw) can't resolve yet — read them leniently; only
;; require clauses and class names are taken from these forms. rdr-source-file
;; scopes the file the way the inference and emit walks below already do, so a
;; reader error carries it in the message; jolt-enter-file! records it for the
;; uncaught reporter, which runs after every dynamic binding here has unwound.
;; This walk evaluates nothing, so the two of them are the only record of which
;; file a failure came from.
;; A source with no read-time-context token reads identically before its deps
;; load and after, so bld-scan-forms reads it in normal mode and hands the forms
;; to the wp walk (ei-form-cache): one parse per source per build instead of two.
;; Two token shapes DO depend on read-time context and are left to the scan read:
;; #= evaluates while reading, and an ALIAS-qualified auto keyword — ::alias/kw
;; or #::alias{...} — needs the alias's namespace loaded. ::kw and #::{} resolve
;; against the ns itself, which the read installs. A false positive only costs
;; that file the fast path.
(define (bld-kw-delim? c)
  (or (char-whitespace? c)
      (memv c '(#\( #\) #\[ #\] #\{ #\} #\" #\; #\' #\@ #\^ #\` #\~ #\\ #\,))))

(define (bld-alias-kw-blocked? src i n)
  ;; i is the first ':' of '::'; blocked when a non-empty alias token is
  ;; followed by '/' (::alias/kw) or by '{' (#::alias{...}).
  (let scan ((j (+ i 2)))
    (cond ((>= j n) #f)
          ((or (char=? (string-ref src j) #\/) (char=? (string-ref src j) #\{))
           (>= j (+ i 2)))
          ((bld-kw-delim? (string-ref src j)) #f)
          (else (scan (+ j 1))))))

(define (bld-early-read-blocked? src)
  (let ((n (string-length src)))
    (let loop ((i 0))
      (cond ((>= (+ i 1) n) #f)
            ((and (char=? (string-ref src i) #\#) (char=? (string-ref src (+ i 1)) #\=)) #t)
            ((and (char=? (string-ref src i) #\:) (char=? (string-ref src (+ i 1)) #\:))
             (if (bld-alias-kw-blocked? src i n) #t (loop (+ i 2))))
            (else (loop (+ i 1)))))))

;; The forms of the files FORMS literally load, for the graph's scan: what a loaded
;; file requires, the namespace requires. Read in scan mode, as the fallback below is,
;; since the graph's aliases are not there yet. A file it cannot read is left to the
;; load that reads it for real.
(define (bld-loaded-scan-forms ns-name forms seen)
  (let loop ((forms forms) (acc '()) (seen seen))
    (if (null? forms)
        (reverse acc)
        (let* ((f (car forms))
               (loads (if (ei-ns-form? f)
                          (guard (e (#t '())) (ei-ns-load-calls f))
                          (list f)))
               (paths (apply append (map (lambda (l) (or (ei-literal-load-paths l) '())) loads))))
          (let each ((ps paths) (acc acc) (seen seen))
            (if (null? ps)
                (loop (cdr forms) acc seen)
                (let ((lf (jolt-load-target-file ns-name (car ps))))
                  (if (or (not lf) (member lf seen))
                      (each (cdr ps) acc seen)
                      (let* ((fs (guard (e (#t '()))
                                   (parameterize ((rdr-source-file lf) (rdr-scan-mode #t))
                                     (map rdr-form->data (ei-read-all (ldr-read-source lf))))))
                             (seen (cons lf seen)))
                        (each (cdr ps)
                              (append (reverse (bld-loaded-scan-forms ns-name fs seen))
                                      (reverse fs) acc)
                              seen))))))))))

(define (bld-scan-forms ns-name file)
  (let ((forms (bld-scan-file-forms ns-name file)))
    (append forms (bld-loaded-scan-forms ns-name forms (list file)))))

(define (bld-scan-file-forms ns-name file)
  (let* ((src (ldr-read-source file))
         ;; The graph's scan is the first of a build's two reads of every source.
         ;; Where the source allows it, read it here in NORMAL mode — the read the
         ;; whole-program walk would do — and stash the forms for that walk. Any
         ;; reader error (a duplicate map key, a deliberately unbalanced fixture)
         ;; falls back to the scan read: scan mode tolerates what normal mode
         ;; rejects and its forms feed only this graph, while a real syntax error
         ;; is still reported by the loader when it loads the file.
         ;; bld-seed-name-counters! is what makes the early read reproducible: the
         ;; reader mints #()/` names from global counters, and the wp walk seeds
         ;; them per namespace and phase, so the early read has to be seeded the
         ;; same way or the walk's forms (and the emitted names) would shift.
         (early (and (not ei-form-cache-off?)
                     (not (bld-early-read-blocked? src))
                     (let ((prev (chez-current-ns)))
                       (let ((forms (guard (e (#t #f))
                                      (bld-seed-name-counters! ns-name 'wp)
                                      ;; ::kw / #::{} resolve against this ns, so
                                      ;; the forms match the wp walk's own read.
                                      (set-chez-ns! ns-name)
                                      (parameterize ((rdr-source-file file))
                                        (jolt-enter-file! file)
                                        (ei-read-all src)))))
                         (set-chez-ns! prev)
                         (when forms
                           (ei-form-cache-put! ns-name src forms)
                           forms))))))
    ;; the fallback's data conversion runs INSIDE the scan-mode parameterization:
    ;; scan mode's unresolved alias placeholders are what the graph's own requires
    ;; and class scans are built for, and converting them outside it re-enables
    ;; the duplicate-literal check that scan mode exists to skip (a set mixing
    ;; ::o/x with :o/x returned "Duplicate key" here before — build smoke's
    ;; scan-alias-set case).
    (parameterize ((rdr-source-file file))
      (if early
          (map rdr-form->data early)
          (parameterize ((rdr-scan-mode #t))
            (jolt-enter-file! file)
            (map rdr-form->data (ei-read-all src)))))))

(define (bld-ns-requires* forms)
  (let ((reqs '()))
    (for-each
      (lambda (form)
        (when (cseq? form)
          (let* ((items (seq->list form))
                 (h (and (pair? items) (car items)))
                 (hn (and (symbol-t? h) (symbol-t-name h))))
            (cond
              ;; (ns name (:require spec...) ...)
              ((and hn (string=? hn "ns"))
               (for-each
                 (lambda (clause)
                   (when (cseq? clause)
                     (let ((cl (seq->list clause)))
                       (when (and (pair? cl) (keyword? (car cl))
                                  (let ((kn (keyword-t-name (car cl))))
                                    (or (string=? kn "require") (string=? kn "use"))))
                         (for-each
                           (lambda (spec)
                             (for-each
                               (lambda (s)
                                 (let ((parsed (parse-libspec s)))
                                   (when (and parsed
                                              (not (bld-spec-alias-only?
                                                     parsed
                                                     (string=? (keyword-t-name (car cl)) "use"))))
                                     (set! reqs (cons (car parsed) reqs)))))
                               (expand-spec spec)))
                           (cdr cl))))))
                 (if (pair? (cdr items)) (cddr items) '())))
              ;; (require spec...) / (use spec...) — specs are quoted
              ((and hn (or (string=? hn "require") (string=? hn "use")))
               (for-each
                 (lambda (a)
                   (let ((unquoted (ce-unquote a)))
                     (for-each
                       (lambda (s)
                         (let ((parsed (parse-libspec s)))
                           (when (and parsed
                                      (not (bld-spec-alias-only? parsed (string=? hn "use"))))
                             (set! reqs (cons (car parsed) reqs)))))
                       (expand-spec unquoted))))
                  (cdr items)))))))
      forms)
    (reverse reqs)))

;; Every symbol FORMS' code names goes to ON-SYMBOL, and every list's items to
;; ON-CALL. Metadata is code too: ^{:s (java.net.Socket.)} [1] runs the call. A
;; type hint names a class without using it, so it is left out.
(define (bld-walk-code forms on-symbol on-call)
  (define (walk x)
    (cond ((symbol-t? x) (on-symbol x))
          ((cseq? x) (let ((items (seq->list x))) (on-call items) (for-each walk items)))
          ((or (pvec? x) (pset? x)) (for-each walk (seq->list x)))
          ((pmap? x) (walk-map x #f)))
    (when (rdr-meta-carrier? x)
      (let ((m (jolt-meta x)))
        (when (pmap? m) (walk-map m #t)))))
  (define (walk-map m meta?)
    (pmap-fold m (lambda (k v a)
                   (unless (and meta? (or (eq? k rdr-kw-tag) (eq? k rdr-kw-param-tags)))
                     (walk k) (walk v))
                   #f)
               #f))
  (for-each walk forms))
;; a constructor call is written java.net.Socket. for the class java.net.Socket
(define (bld-undotted-ctor nm)
  (let ((n (fx- (string-length nm) 1)))
    (if (and (fx>? n 0) (char=? (string-ref nm n) #\.)) (substring nm 0 n) nm)))

;; Host classes a file's forms reference that a PROVIDER installs (RFC 0014). At
;; runtime a class-miss autoloads the provider's install namespace off the source
;; roots (host-static.ss lib-try-autoload!); a built binary has no source roots,
;; so the scan must pull the provider into flat.ss instead — otherwise the binary
;; throws the "add it to your deps.edn" error for a dependency the project did
;; declare.
;;
;; This asks lib-provider-for, the same table the runtime resolves against,
;; rather than restating its rules. The previous version mirrored the runtime
;; predicates by hand and had to be kept in step with them.
;;
;; A provider is pulled only when its source is actually on the roots
;; (find-ns-file) — off the roots the runtime's unknown-class message is the
;; contract and the build must keep succeeding exactly as before.
(define (bld-ns-class-providers* forms)
  (let ((cands '()))
    (define (add! class)
      (let ((cand (cond ((lib-provider-for class) => (lambda (p) (vector-ref p 0)))
                        (else #f))))
        (when (and cand (not (member cand cands)))
          (set! cands (cons cand cands)))))
    (define (add-members! class name)
      (for-each (lambda (cand)
                  (unless (member cand cands) (set! cands (cons cand cands))))
                (lib-member-install-nss class name)))
    ;; a method is written .getDisplayName, or getDisplayName in (. tz getDisplayName)
    (define (dotted? nm)
      (and (fx>? (string-length nm) 1) (char=? (string-ref nm 0) #\.)))
    (define (undotted nm)
      (if (dotted? nm) (substring nm 1 (string-length nm)) nm))
    ;; The class ITEMS, a call's, load by name: (Class/forName "java.net.Socket"), or
    ;; the same with a dot, (. Class forName "..") and (. Class (forName "..")). A class
    ;; name in any other string may be just text, so only this call counts.
    (define class-names '("Class" "java.lang.Class"))
    (define (named? x names) (and (symbol-t? x) (member (symbol-t-name x) names) #t))
    (define (leading-string xs) (and (pair? xs) (string? (car xs)) (car xs)))
    (define (for-name items)
      (cond ((not (pair? items)) #f)
            ((named? (car items) '("forName"))
             (and (member (symbol-t-ns (car items)) class-names) (leading-string (cdr items))))
            ((and (named? (car items) '(".")) (pair? (cdr items)) (named? (cadr items) class-names)
                  (pair? (cddr items)))
             (let ((call (if (cseq? (caddr items)) (seq->list (caddr items)) (cddr items))))
               (and (named? (car call) '("forName")) (leading-string (cdr call)))))
            (else #f)))
    (bld-walk-code forms
      (lambda (x)
        (let ((ns (symbol-t-ns x)) (nm (symbol-t-name x)))
          ;; two reference shapes: java.util.Locale/US (the ns segment IS the
          ;; class) and a bare java.time.ZonedDateTime (no slash — the whole
          ;; name is the class, namespace is nil).
          (cond
            ((or (not ns) (jolt-nil? ns)) (add! (bld-undotted-ctor nm)) (add-members! #f (undotted nm)))
            ;; Class/.method: the class is only a hint, and the claim may
            ;; be on a superclass of it, so it goes by name as .method does
            ((dotted? nm) (add! ns) (add-members! #f (undotted nm)))
            ;; a static a library claims on a runtime class
            (else (add! ns) (add-members! ns nm)))))
      (lambda (items) (cond ((for-name items) => add!))))
    (filter (lambda (c) (find-ns-file c)) cands)))

;; jolt.io-poller, which nothing requires but jolt.socket. A fiber reading a child
;; process's pipe loads it at run time (process.ss proc-poller-autoload!), so a
;; binary that both starts processes and runs fibers has to carry it; without it
;; each read holds its carrier thread. Only one that does both: it costs a binary
;; 2 MB and 30 ms of startup.
;;
;; What makes a fiber: the entry points jolt.fibers and clojure.core.async call,
;; and the virtual threads.
(define bld-fiber-names
  '("fiber-spawn" "fiber-pool-spawn" "startVirtualThread" "ofVirtual" "newVirtualThreadPerTaskExecutor"))
;; What starts a process: ProcessBuilder, or exec next to Runtime/getRuntime,
;; since exec alone is many libraries' own fn.
(define bld-process-names '("ProcessBuilder" "exec" "getRuntime"))
;; ns name -> those of the names its forms have, as the closure scan read them,
;; kept as bld-ns-required is.
(define bld-ns-fiber-io (make-hashtable string-hash string=?))
(define (bld-ns-fiber-io* forms)
  (let ((found '()))
    (bld-walk-code forms
      (lambda (x)
        ;; java.lang.ProcessBuilder, ProcessBuilder., .exec and ProcessBuilder/startPipeline
        (for-each (lambda (nm)
                    (when (string? nm)
                      (let ((nm (class-simple-name (bld-undotted-ctor nm))))
                        (when (and (or (member nm bld-fiber-names) (member nm bld-process-names))
                                   (not (member nm found)))
                          (set! found (cons nm found))))))
                  (list (symbol-t-ns x) (symbol-t-name x))))
      (lambda (items) #f))
    found))
;; GRAPH with the poller and its requires in front, if its namespaces need it.
(define (bld-with-poller graph)
  (define (some-ns? pred)
    (exists (lambda (p) (pred (hashtable-ref bld-ns-fiber-io (car p) '()))) graph))
  (if (and (some-ns? (lambda (names) (exists (lambda (n) (member n bld-fiber-names)) names)))
           (some-ns? (lambda (names) (or (member "ProcessBuilder" names)
                                         (and (member "exec" names) (member "getRuntime" names))))))
      (let ((poller (bld-require-closure '("jolt.io-poller"))))
        (append poller (remp (lambda (p) (assoc (car p) poller)) graph)))
      graph))

;; Post-order DFS from a list of root namespace names: for each name, find its
;; file, recurse into its requires, then append (name . file). Already-visited
;; names are skipped (cycles terminate). Names whose source file can't be found
;; (AOT/in-memory) are skipped — they resolve elsewhere.
;; IMPORTANT: namespaces whose resolved file is jolt-runtime-owned (embedded
;; resource or under ldr-install-roots) are skipped ONLY when already defined
;; at boot (bld-boot-loaded, the seed image's set) — they are preloaded at jolt
;; boot, and emitting them into the app section would bloat the binary and
;; break direct-link bindings. LAZY stdlib (in the install roots but NOT in
;; the seed — e.g. jolt.time.impl) IS included and emitted: a built binary
;; has no disk roots, so its compiled Scheme must define those vars at boot —
;; the same reason bld-emit-cli-aot emits jolt.main into the release image.
;; ldr-cli-aot? is the same claim reached from the other side: a release CLI
;; bakes jolt.main's closure into its OWN heap, and bld-boot-loaded is taken
;; before that (loader.ss), so the two agree — it stays as the explicit record
;; of WHY such a namespace is preloaded, and covers any image that ever seeds
;; the CLI closure earlier.
;; Result: deps first, roots last.
;; ns name -> the namespaces its forms require, as the closure scan read them.
;; The shake roots each as an "ns:" ref on the namespace's ns-form records, so a
;; required namespace embedded in the prelude keeps its load effects
;; (dce-rec-gated) even when nothing in it is referenced. Not cleared per call:
;; a build runs the closure more than once (its data-reader namespaces too), a
;; rescan overwrites its entry, and only namespaces in this build are looked up.
(define bld-ns-required (make-hashtable string-hash string=?))
(define (bld-require-closure names)
  (let ((visited (make-hashtable string-hash string=?))
        (order '()))
    (define (dfs ns)
      (unless (null? ns)
        (let ((name (car ns)))
          (unless (hashtable-ref visited name #f)
            (hashtable-set! visited name #t)
            (let ((file (find-ns-file name)))
              (when (and file
                         (or (not (ldr-install-file? file))
                             (not (hashtable-ref bld-boot-loaded name #f))
                             ;; preloaded only in the CLI image, not in an app's
                             (ldr-cli-aot? name)))
                (let* ((forms (bld-scan-forms name file))
                       (reqs (bld-ns-requires* forms)))
                  (hashtable-set! bld-ns-required name reqs)
                  (hashtable-set! bld-ns-fiber-io name (bld-ns-fiber-io* forms))
                  (dfs (append (bld-ns-class-providers* forms) reqs)))
                (set! order (cons (cons name file) order)))))
          (dfs (cdr ns)))))
    (dfs names)
    ;; If any core jolt.time.* provider entered the closure, ensure
    ;; jolt.time.temporal is also available (as a lazy unit unless eagerly
    ;; loaded) so generic temporal methods (.plus/.minus/.get/.with/.until/...)
    ;; autoload seamlessly in built binaries.
    (when (and (not (hashtable-ref visited "jolt.time.temporal" #f))
               (exists (lambda (tn) (hashtable-ref visited tn #f))
                       '("jolt.time.enums" "jolt.time.local" "jolt.time.amount"
                         "jolt.time.year" "jolt.time.instant")))
      (dfs '("jolt.time.temporal")))
    (reverse order)))

;; Bake the *data-readers* table into the binary so a runtime (read-string
;; "#my/tag …") resolves its reader fn like it does under jolt run.
(define (bld-sym-lit s)
  (let ((ns (symbol-t-ns s)))
    (string-append "(jolt-symbol " (if (string? ns) (ei-str-lit ns) "#f") " "
                   (ei-str-lit (symbol-t-name s)) ")")))
;; A table entry's source text, or #f for one that cannot be written as a literal.
;; A FUNCTION value — the shape (alter-var-root #'*data-readers* assoc 'my/tag
;; (fn …)) leaves — is skipped rather than emitted: a closure has no literal form,
;; and the top-level code that installed it is in the binary and re-runs at
;; startup, so the entry is back in the table before anything reads a #tag.
;; Without the skip the emit walked a procedure into bld-sym-lit and the build
;; died in symbol-t-ns.
(define (bld-data-reader-lit v)
  (cond ((symbol-t? v) (bld-sym-lit v))
        ((var-cell? v)
         (string-append "(jolt-var " (ei-str-lit (var-cell-ns v)) " " (ei-str-lit (var-cell-name v)) ")"))
        (else #f)))
(define (bld-emit-data-readers out)
  (let ((tbl (data-readers-root)))
    (when (pmap? tbl)
      (let ((pairs (pmap-fold tbl
                     (lambda (k v a)
                       (let ((klit (and (symbol-t? k) (bld-sym-lit k)))
                             (vlit (bld-data-reader-lit v)))
                         (if (and klit vlit) (cons (cons klit vlit) a) a)))
                     '())))
        (when (pair? pairs)
          (put-string out "\n;; === data readers ===\n")
          (put-string out "(def-var! \"clojure.core\" \"*data-readers*\"\n  (jolt-assoc empty-pmap")
          (for-each (lambda (p) (put-string out (string-append "\n    " (car p) " " (cdr p)))) pairs)
          (put-string out "))\n"))))))

;; The includes each need a file to emit (build-binary).
(define (bld-check-includes! includes)
  ;; --include NS / :jolt/build {:include […]} — namespaces the app reaches
  ;; only through a runtime lookup (requiring-resolve) and the source scan
  ;; cannot see. Each must have a file to emit: a typo fails the build here,
  ;; rather than baking nothing and leaving the failure to the binary's first
  ;; lookup. They seed the require closure below (entry last — the ordering
  ;; below assumes it).
  (for-each
    (lambda (n)
      (unless (find-ns-file n)
        (error 'jolt-build (string-append "cannot include " n " — no source file on the roots"))))
    includes))

;; Windows executables carry .exe; normalize here so the append-payload and
;; cc paths agree and the shell can run the result. A library keeps whatever
;; suffix -o gave it (never rewritten to .exe), but a bare `-o libadd` gets the
;; target's .so/.dylib/.dll appended (jolt#1235) — otherwise the file and its
;; @rpath install name carry no suffix and -ladd style linking cannot find it.
(define (bld-output-path out-path library?)
  (cond ((and (bld-tgt-nt?) (not library?) (not (bld-suffix? out-path ".exe")))
         (string-append out-path ".exe"))
        ((and library? (not (bld-has-extension? out-path)))
         (string-append out-path (bld-library-suffix)))
        (else out-path)))

;; What a build needs before it starts: compatible flags, a toolchain where the
;; link spawns one, a C compiler for :static natives (whose symbols are preloaded
;; here, into the .build dir).
(define (bld-check-build-preconditions! out-path mode natives library?)
  ;; The self-contained path (jolt-embedded-bytes "stub/launcher") needs no csv
  ;; kernel files, no Chez, no cc — only the legacy cc path does. A --library build
  ;; always takes build-shared, any cross build takes a spawned cc path, and
  ;; --signable needs the same cc link for an ordinary executable — but a jolt
  ;; carrying the kernel files (bld-embedded-kernel?) compiles in process and
  ;; links against those, so there it needs only a C compiler (jolt#1255).
  ;; A profile-guided build compiles in this process: the spawned-Chez paths
  ;; (a library, a cross build, a jolt without the embedded stub or kernel) have
  ;; no profile to load. The dev mode compiles under the target's defaults,
  ;; which is not a build anyone profiles.
  (when (bld-block-profile)
    (let ((flag (if (bld-profile-gen?) "--profile-gen" "--profile-use")))
      (cond
        ((or library? (bld-cross?) (not (jolt-embedded-bytes "stub/launcher"))
             (and (bld-signable) (not (bld-embedded-kernel?))))
         (error 'jolt-build (string-append flag " builds an executable for this machine with a self-contained jolt; it is not available with --library or --target")))
        ((not (bld-mode-params mode))
         (error 'jolt-build (string-append flag " needs a release or --opt build, not --dev")))
        ;; the same code compiles differently in another mode, so a profile from
        ;; one does not fit the other; said here, rather than as stale units
        ((bld-profile-use)
         => (lambda (use)
              (for-each
                (lambda (f)
                  (let ((tag (guard (e (#t (error 'jolt-build
                                          (string-append "--profile-use: " f " is not a profile a --profile-gen binary wrote ("
                                                         (call-with-string-output-port (lambda (p) (display-condition e p))) ")"))))
                               (sa-block-profile-tag f))))
                    (unless (equal? tag mode)
                      (error 'jolt-build
                        (string-append "--profile-use: " f " is from a build in " (format "~a" tag)
                                       " mode, and this build is in " mode " mode; build with --profile-gen in the same mode")))))
                (car use)))))))
  (when (or library? (bld-cross?)
           (and (bld-signable) (not (bld-embedded-kernel?)))
           (not (jolt-embedded-bytes "stub/launcher")))
    (bld-check-toolchain))
  (when (and (or library? (and (bld-signable) (bld-embedded-kernel?)))
             (not (bld-cross?)) (not (bld-have-cc?)))
    (error 'jolt-build
      (string-append (if library? "--library links the shared object" "--signable links the executable")
                     " with a C compiler (JOLT_CC, or cc on PATH); install one (on macOS: xcode-select --install).")))
  ;; Static natives have to be loaded into this HOST process while the app is
  ;; emitted, so a target-architecture archive cannot be supported merely by
  ;; handing it to the target linker. Refuse before bld-preload-static-natives!
  ;; tries to turn one into a host shared object.
  (when (and (bld-cross?) (> (string-length (bld-native-link-flags natives)) 0))
    (error 'jolt-build
      "cross build (--target) does not support :jolt/native archives yet (they need separate host and target archives)"))
  (when (and (eq? (bld-jit) 'on) (not (bld-mir-sources?)))
    (error 'jolt-build "--jit links MIR into the binary, and this jolt carries none (it was built with JOLT_NO_MIR, or its checkout has no vendor/mir)"))
  (when (> (string-length (bld-native-link-flags natives)) 0)
    ;; :static natives are cc-linked into the binary, so a C compiler must be on
    ;; PATH — the self-contained jolt bundles the Chez kernel (libkernel.a +
    ;; scheme.h) and relinks a custom stub (see build-self-contained), but still
    ;; needs the system cc for that link. Fail early (before the app's foreign-
    ;; procedure forms eval below) with an actionable message.
    (unless (bld-have-cc?)
      (error 'jolt-build
        "static native linking needs a C compiler (JOLT_CC, or cc on PATH); install one, or pass --dynamic to load the library at runtime."))
    ;; Preload static archives' symbols into this process so step 1's foreign-
    ;; procedure evals resolve; the .build dir must exist first.
    (bld-mkdir-p (string-append out-path ".build"))
    (bld-preload-static-natives! natives (string-append out-path ".build"))))

;; flat.ss before the app forms: natives, embedded resources, data readers, roots
(define (bld-emit-app-prologue! out natives embed-dirs ext-roots ordered lazy-set embeds-in-blob?)
  (bld-emit-startup-profile-mark! out "app image begin")
  (put-string out "\n;; === native libraries (required) ===\n")
  (bld-emit-natives out natives 'required)
  (bld-emit-startup-profile-mark! out "required native libraries")
   (put-string out "\n;; === embedded resources ===\n")
   (unless embeds-in-blob?
     (bld-emit-embeds out embed-dirs ext-roots (map car ordered)))
    (bld-emit-data-readers out)
   ;; set-source-roots!* (not the scanning set-source-roots!): data readers
   ;; are baked just above, and re-scanning would eagerly reload reader
   ;; namespaces via jolt-compile-eval-form — dropped by a tree-shaken binary.
   ;; Not the dependency roots: they are absolute paths into this
   ;; machine's checkouts, which let a resource the binary did not carry
   ;; resolve here and fail on every other machine (#1232). Their files
   ;; are embedded above.
   (put-string out (string-append
                     "(set-source-roots!* (list "
                     (let ((deps (bld-dep-roots ext-roots embed-dirs)))
                       (fold-left (lambda (s r) (if (member r deps) s (string-append s (ei-str-lit r) " "))) ""
                                  (get-source-roots)))
                     "))\n"))
  (bld-emit-startup-profile-mark! out "embedded resources and source roots")
  ;; Pre-register every EAGER app namespace in ns-registry BEFORE any app form
  ;; runs, so a boot-time (require 'x) of an AOT'd namespace no-ops (the
  ;; loader's ns-registry arm) instead of hunting for absent source. Lazy units
  ;; are registered via register-lazy-ns-unit! in app-post.ss instead and marked
  ;; loaded only when their fasl actually runs.
  (put-string out "\n;; === app namespace pre-registration ===\n")
  (for-each
    (lambda (p)
      (unless (and lazy-set (hashtable-ref lazy-set (car p) #f))
        (put-string out (string-append "(intern-ns! " (ei-str-lit (car p)) ")\n"))
        (put-string out (string-append "(ldr-mark-loaded! " (ei-str-lit (car p)) ")\n"))))
    ordered)
  (bld-emit-startup-profile-mark! out "app namespace registration"))

;; flat.ss after the app forms: the launcher that scheme-start runs
(define (bld-emit-launcher! out entry-ns mode natives ext-roots library?)
  ;; The launcher runs as Chez's scheme-start (so argv reaches -main —
  ;; top-level boot forms run during heap build, before args are set), and
  ;; suppresses the interactive greeting. It resets source roots to the
  ;; app's resource dirs resolved against JOLT_PWD (or cwd) so a runtime
  ;; io/resource that wasn't embedded still resolves next to the binary.
  (put-string out "\n;; === launcher ===\n")
  (put-string out "(suppress-greeting #t)\n")
  ;; The collector policy (rt.ss jolt-install-gc-policy!): a nursery sized
  ;; by the time collection takes, from 16MB up (JOLT_GC_TRIP_BYTES pins
  ;; it), and a heap ceiling, so a built app fails with an
  ;; OutOfMemoryError carrying a stack rather than being SIGKILLed by the
  ;; kernel with nothing to read. Same as jolt's own launcher, and the
  ;; ceiling the JVM's MaxRAMPercentage default.
  (put-string out "(jolt-install-gc-policy!)\n")
  ;; And the stack depth limit (rt.ss jolt-install-stack-limit!): a runaway
  ;; recursion throws StackOverflowError instead of growing the heap.
  (put-string out "(jolt-install-stack-limit!)\n")
  (put-string out (if (eq? (bld-jit) 'on) "(jolt-native-built! #t)\n" "(jolt-native-built! #f)\n"))
  (put-string out "(scheme-start\n  (lambda args\n")
  (bld-emit-startup-profile-mark! out "scheme-start begin")
  ;; Shutdown hooks (`:shutdown` on a jolt.process, jolt.host/
  ;; add-shutdown-hook) run from Chez's exit-handler, which is a THREAD
  ;; parameter — so the wrapper has to be installed on the thread that
  ;; calls (exit), and for an app that is this one. Installed before the
  ;; guard so the (exit 1) an uncaught throw takes runs the hooks too.
  ;; The CLI's own twin of this is at the top of jolt-cli-run — including
  ;; the arm, which has to run on THIS thread (the primordial) and before
  ;; any app top-level form can start a thread of its own: it is what makes
  ;; ^C and `kill` run the hooks and exit 128+signal, whichever thread the
  ;; app registered them from. A library build has no thread of its own to
  ;; arm; its host process owns both of these.
  (unless library? (put-string out "    (jolt-install-exit-handler!)\n"))
  (unless library? (put-string out "    (jolt-arm-signals!)\n"))
  ;; JOLT_PROFILE=sample: the sampler needs only the runtime, so a built
  ;; app can be profiled as it ships (sampler.ss). After the exit handler,
  ;; since the report is a shutdown hook.
  (unless library? (put-string out "    (jolt-sample-init-from-env!)\n"))
  ;; --profile-gen: the block counts go to a file as the binary exits.
  ;; Every build emits the call, not just that one: the launcher is a
  ;; unit, and --profile-use needs its text to be what --profile-gen
  ;; compiled. A binary with no counters writes nothing.
  (unless library?
    (put-string out (string-append "    (jolt-block-profile-at-exit! " (ei-str-lit mode) ")\n")))
  ;; The prologue (optional native loads + source-root setup) and the -main
  ;; call (or library export publish) run under one guard so a throw in
  ;; either surfaces as jolt-report-throwable + a non-zero exit/return
  ;; instead of Chez's opaque dump — the prologue previously ran before any
  ;; guard. A library returns 1 (so Sscheme_start returns non-zero to its
  ;; caller); an executable exits 1.
  (put-string out
    (string-append
      "    (guard (v (#t (jolt-report-throwable v (current-error-port))"
      (if library? " 1))\n" " (exit 1)))\n")))
  ;; The app's own top-level forms, first thing inside the guard: past
  ;; Sbuild_heap (so a thread they spawn can actually run) but still
  ;; before the optional natives and the runtime source-root reset, which
  ;; is the order they ran in when they lived in the boot file. Being
  ;; inside the guard is a bonus — a throw from an app top-level form used
  ;; to escape as Chez's opaque dump, and now reports like any other.
  ;; They run in the frame clojure.main's -m gives a program (dyn-binding.ss), and
  ;; -main in the same one. A library has no -main; what it exports runs on its
  ;; caller's threads, after the frame.
  (put-string out (if library?
                      "      (jolt-with-entry-vars jolt-app-init!)\n"
                      "      (jolt-with-app-entry-vars jolt-app-init! (lambda ()\n"))
  (bld-emit-natives out natives 'optional)
   (put-string out (string-append
                      "      (let ((base (or (getenv \"JOLT_PWD\") \".\")))\n"
                      "        (set-source-roots!*\n"
                      "          (append (map (lambda (r) (string-append base \"/\" r)) (list "
                     (fold-left (lambda (s r) (string-append s (ei-str-lit r) " ")) "" (bld-strs ext-roots))
                     "))\n"
                     "                  " (ldr-install-roots-str) ")))\n"))
  (bld-emit-startup-profile-mark! out "scheme-start setup")
  (if library?
      (put-string out (bld-library-launcher-body))
      (put-string out (string-append
                    ;; Call -main only if the entry namespace defines one;
                    ;; a script ns (top-level side effects, no -main) has
                    ;; already run its forms at heap build, so invoking a nil
                    ;; -main would crash ("nil cannot be cast to IFn") — just
                    ;; exit cleanly instead.
                    "      (let ((maincell (var-cell-lookup " (ei-str-lit entry-ns) " \"-main\")))\n"
                    ;; Loading the app left the current ns at the entry ns; reset
                    ;; it to `user` before -main, matching clojure.main (*ns* is
                    ;; `user` when a `-m` -main runs, so a runtime resolve of an
                    ;; aliased symbol behaves the same as on the JVM / interpreted
                    ;; jolt, not off the entry ns's alias table).
                    "        (set-chez-ns! \"user\")\n"
                    ;; The same host-fault capture the cli's run path has
                    ;; (cli-core.ss jolt-cli-run): a raw Chez condition gets
                    ;; its k/marks/site stashed BEFORE the unwind, so a
                    ;; traced binary maps the fault to fn + line. jolt
                    ;; throws skip it (jolt-capture-fault! tests) and
                    ;; raise-continuable preserves warning semantics.
                    "        (when (and maincell (var-cell-defined? maincell))\n"
                    "          (with-exception-handler\n"
                    "            (lambda (c) (when (serious-condition? c) (jolt-capture-fault! c)) (raise-continuable c))\n"
                    "            (lambda ()\n"
                    "              (let ((jolt-main-result (apply jolt-invoke (var-cell-root maincell) args)))\n"
                    "                " (bld-startup-profile-form "entry -main") "\n"
                    "                jolt-main-result))))))))\n"
                    ;; as the CLI: a non-daemon Thread the program started
                    ;; keeps the process alive until it finishes
                    "    (jolt-await-user-threads!)\n"
                    "    (exit 0)))\n"))))

(define (bld-link! entry-ns out-path mode natives library? drop-compiler? builddir units boot boot-h main-c)
  ;; 4. compile -> boot -> link. Two paths, chosen by whether this process
  ;; carries the bundled Chez boots + launcher stub:
  ;;  - SELF-CONTAINED (the distributed jolt, jolt-eaj): compile-file +
  ;;    make-boot-file run IN PROCESS (the compiler is resident — jolt is
  ;;    built from scheme.boot), then the boot is appended to a copy of the
  ;;    embedded stub. No external Chez, no cc. The appended boot has no
  ;;    Mach-O/PE/ELF structure of its own, so a strict signature check
  ;;    (codesign --verify --strict on macOS) correctly refuses it.
  ;;  - CC-LINKED (dev bin/jolt, any --target cross-compile, or --signable
  ;;    from a jolt without the kernel): spawn a fresh Chez for compile-file/
  ;;    make-boot-file, then write the boot as a C array and cc-link against
  ;;    libkernel.a. Produces a structurally complete binary a strict
  ;;    signature check accepts. Kept so `make buildsmoke` still exercises
  ;;    the cc path even when run from a self-contained jolt.
  ;;  - EMBEDDED-KERNEL CC (--signable from a self-contained jolt): the
  ;;    in-process compile of the first path, the C-array link of the
  ;;    second, against the kernel this jolt carries — cc, but no Chez.
  (cond
    ;; Cross-compiling (--target) always takes a spawned cc path: the
    ;; self-contained in-process compile can't load a target xpatch, and the
    ;; xpatch retargets make-boot-file for the whole spawned process.
    ;; NATIVES holds no archive there (bld-check-build-preconditions! refused
    ;; them), only the native regions the target's compiler compiled.
    ((bld-cross?)
     (if library?
         (build-shared entry-ns out-path mode builddir units boot boot-h natives)
         (build-with-cc entry-ns out-path mode builddir units boot boot-h main-c
                        (bld-link-flags natives builddir)
                        (and drop-compiler? (not (bld-tgt-nt?))))))
    (library?
     (build-shared entry-ns out-path mode builddir units boot boot-h natives))
    ;; --signable: same-machine executable, but the caller wants a
    ;; structurally complete (and therefore strictly signable) binary
    ;; even though this jolt carries the embedded stub. Checked before
    ;; the stub branch below so it wins regardless of which jolt is
    ;; running it from.
    ;; A self-contained jolt compiles in process and links against the
    ;; kernel it carries (jolt#1255): no Chez install, just cc.
    ((and (bld-signable) (bld-embedded-kernel?))
     (build-self-contained-cc entry-ns out-path mode builddir units boot boot-h main-c
                              (bld-link-flags natives builddir)
                              (and drop-compiler? (not bld-nt?))))
    ((bld-signable)
     (build-with-cc entry-ns out-path mode builddir units boot boot-h main-c
                    (bld-link-flags natives builddir)
                    (and drop-compiler? (not bld-nt?))))
    ;; petite-only is POSIX-only: on Windows jolt-foreign-proc-safe still
    ;; evals its foreign-procedure forms (fasl relocations abort the boot
    ;; there), and eval needs the compiler boot resident.
    ((jolt-embedded-bytes "stub/launcher")
     ;; with nothing else to link, the prebuilt stub that has MIR needs no cc
     (build-self-contained entry-ns out-path mode builddir units boot
                           (if (and (string=? (bld-native-link-flags natives) "")
                                    (jolt-embedded-bytes "stub/launcher-jit"))
                               ""
                               (bld-link-flags natives builddir))
                           (and drop-compiler? (not bld-nt?))))
    (else
     (build-with-cc entry-ns out-path mode builddir units boot boot-h main-c
                    (bld-link-flags natives builddir)
                    (and drop-compiler? (not bld-nt?))))))

(define (build-binary entry-ns out-path mode natives embed-dirs ext-roots direct-link? tree-shake? allow-dynamic library? includes)
  (parameterize ((jolt-check-in-build #t)
                 (jolt-macro-log (make-eq-hashtable)))
    (build-binary* entry-ns out-path mode natives embed-dirs ext-roots direct-link?
                   (and tree-shake? (not (eq? (bld-jit) 'on)))
                   allow-dynamic library? includes)))
;; A --jit binary keeps jolt's compiler and jolt.native.make, which find defs by name
;; as the binary runs, whatever :allow-dynamic says of the program: nothing can be left
;; out, and no param typed from the calls the build sees.
(define (bld-note-jit)
  (display "jolt build: note: --jit keeps jolt's compiler in the binary, so --closed-world (--tree-shake) and whole-program inference do not apply\n"
           (current-error-port)))
;; Emit code as a run does (compile-eval.ss), with frames and source registrations, which
;; emit-image.ss turns off as this subsystem loads, or as the mint does, without.
(define (bld-emit-as-run! on?)
  ((var-deref "jolt.backend-scheme" "set-source-reg!") on?)
  ((var-deref "jolt.backend-scheme" "set-trace-frames!") (and on? jolt-trace-on?)))
;; Call THUNK with the compiler set to emit the namespaces NSS for a binary in MODE, and
;; put it back as a run has it. The switches are process-wide, and a form that fails to
;; compile, which ends the build, must not leave them on for a later caller. The corpus
;; gate emits its rows in here as well (corpus-built.ss).
(define (bld-call-emitting mode direct-link? nss thunk)
  (let ((saved-unit (ei-save-unit)) (guarded-inline-was hc-guarded-inline-on))
    (inline-forget-namespaces! nss)
    (dynamic-wind
      (lambda ()
        ;; Create + publish this build's compilation unit FIRST, so every
        ;; mode flag below lands on it (the unit the per-form emit reads).
        ;; The build emits app + core forms that reference clojure.core, which
        ;; must lower to var-deref, so prelude mode is on for the whole build.
        (ei-fresh-unit!)
        ((var-deref "jolt.backend-scheme" "set-prelude-mode!") #t)
        ;; The passes run for every mode but dev. "release" and
        ;; "optimized" differ only in the Chez compile parameters
        ;; below (inspector + procedure-source info), not in what the
        ;; compiler emits -- inlining follows direct-link, which both
        ;; of them set.
        (set-optimize! (not (string=? mode "dev")))
        ;; a build is closed-world (direct-linked) or fully var-routed;
        ;; neither takes the open world's guarded splices
        (set-guarded-inline-flag! #f)
        (when direct-link?
          ((var-deref "jolt.backend-scheme" "set-direct-link!") #t)
          ((var-deref "jolt.backend-scheme" "direct-link-reset!"))
          (set-direct-link-flag! #t))
        ;; Register each fn def's source, so an uncaught error in the built
        ;; binary maps its frames to "ns/name (file:line)" instead of a bare
        ;; procedure name. A direct-link build already emits these from
        ;; emit-def-cached, which gates on direct-link — so WITHOUT it a
        ;; built binary printed `deep-boom` where the direct-linked one
        ;; printed `app.util/deep-boom (…/util.clj:24)`. On only for the
        ;; open-world build, so a direct-link build's emitted bytes are
        ;; unchanged and nothing registers twice. The runtime eval path
        ;; turns this on for the same reason (compile-eval.ss); the seed
        ;; mint keeps it off, since its output must not carry this machine's
        ;; absolute paths (emit-image.ss).
        ((var-deref "jolt.backend-scheme" "set-source-reg!") (not direct-link?))
        ;; Bake tracing into built binaries by default (0.6.2): the tail-
        ;; site instrumentation is marks at user tail sites plus one vreg
        ;; store at native/throw tail sites — measured at ~1.0-1.3x of the
        ;; untraced floor — and the chain's site literals carry their own
        ;; lines, so a deployed binary's trace needs no marker files.
        ;; JOLT_TRACE=0 or --no-trace at BUILD time opts out (build-time
        ;; axis, like the dev-mode emission toggle; the baked binary has
        ;; no runtime knob). The seed mint is untouched — its emission
        ;; stays untraced.
        ((var-deref "jolt.backend-scheme" "set-trace-frames!")
         (not (jolt-trace-off?)))
        ;; Cache resolved var cells per reference site in the APP forms
        ;; (bld-emit-ns / ei-emit-ns-records). A user build is a single
        ;; compile of fixed source, so the gensym-numbered cell names are
        ;; deterministic — the byte-fixpoint concern (the compiler re-
        ;; compiling itself) does NOT apply here, only to the seed mint,
        ;; which keeps var-cache OFF (emit-image.ss). ON in both modes.
        ((var-deref "jolt.backend-scheme" "set-var-cache!") #t))
      thunk
      (lambda ()
        (set-optimize! #f)
        (set-guarded-inline-flag! guarded-inline-was)
        (set-direct-link-flag! #f)
        ((var-deref "jolt.backend-scheme" "set-direct-link!") #f)
        ((var-deref "jolt.backend-scheme" "set-emit-unlinked-defs!") #f)
        ;; restore the DEV-mode emission state, not #f — an in-process
        ;; build (nREPL, cmd-build without exec) must not turn off tracing
        ;; for code the session compiles afterwards.
        (bld-emit-as-run! #t)
        ;; drop the accumulated direct-link fqn set too — a later
        ;; in-process build would otherwise bind calls against defs
        ;; recorded for THIS one. (bld-wp-infer!'s record/protocol
        ;; seeds self-heal: the next build replaces them wholesale.)
        ((var-deref "jolt.backend-scheme" "direct-link-reset!"))
        ((var-deref "jolt.backend-scheme" "set-var-cache!") #f)
        ;; clear the build unit's record-shapes: the emit pointer still
        ;; points at this finished build unit, and the direct-ctor emit
        ;; (make-jrecN) is gated only on shape presence, not direct-link —
        ;; so a hypothetical in-process build-then-eval would otherwise fire
        ;; it off stale build-time shapes. Harmless under today's control
        ;; flow (build XOR eval per process), cheap to make robust.
        (jolt-wp-set-record-shapes! (ei-unit) (jolt-hash-map))
        (ei-clear-cached!)
        ;; the parsed forms the wp walk stashed for this emit walk are
        ;; done with; a later build re-parses whatever changed.
        (ei-form-cache-clear!)
        ;; put the caller's unit back: an in-process build (nREPL) must
        ;; not leave the session compiling under this build's fresh unit,
        ;; whose flags are all off (var-cache, source registration).
        (ei-restore-unit! saved-unit)))))
;; Load one of the program's namespaces into the building process: from source, never a
;; compiled artifact, the AOT cache aside, which loads the same program and replays its
;; def-ordinal stamps (loader.ss). In an entry frame, as the binary runs it, and one that
;; closes here: a *print-length* the program set!s is not the emitter's. Compiled as a run
;; compiles it, since `jolt run` loads what this leaves in the cache.
(define (bld-load-app-namespace name)
  (jolt-ce-runtime-settings!)
  (parameterize ((ldr-source-only? #t) (ldr-build-aot-cache? #t))
    (jolt-with-entry-vars (lambda () (load-namespace name)))))
(define (build-binary* entry-ns out-path mode natives embed-dirs ext-roots direct-link? tree-shake? allow-dynamic library? includes)
  (ei-profile-init!)
  (bld-check-includes! includes)
  (when (eq? (bld-jit) 'on) (set! includes (append includes (list bld-jit-namespace))))
  (let ((out-path (bld-output-path out-path library?)))
  (bld-check-build-preconditions! out-path mode natives library?)
  (when (eq? (bld-jit) 'on) (bld-note-jit))
   ;; 1. record app namespaces in dependency order as they finish loading.
   (let ((app-order '()) (app-ns-sizes #f))
     (set-ns-loaded-hook!
      (lambda (name file)
        ;; A program that makes a region while it loads has this process load
        ;; bld-jit-namespace (natives-array.ss jolt-native-get-maker). The binary
        ;; has no use for it without --jit, and would keep jolt's compiler for it.
        (unless (and (string=? name bld-jit-namespace) (not (eq? (bld-jit) 'on)))
          (set! app-order (cons (cons name file) app-order)))))
    (ei-mark! "startup")
    (bld-load-app-namespace entry-ns)
    (ei-mark! "load app from source")
    ;; Snapshot the namespaces step 1 loaded eagerly (the entry's static
    ;; closure plus anything its top-level forms triggered at load time).
    (let ((step1-loaded (make-hashtable string-hash string=?)))
      (for-each (lambda (p) (hashtable-set! step1-loaded (car p) #t)) app-order)
    ;; Start every build with the parsed-form table empty; the graph scan below
    ;; fills it (bld-scan-forms) and the wp/emit walks consume it. An in-process
    ;; rebuild (nREPL) after an edit must parse the new source, and the table is
    ;; keyed by namespace + the source it was parsed from.
    (ei-form-cache-clear!)
    ;; Build ordered ns list from the require graph (static scan of source files)
    ;; merged with the hook's load order. The graph gives post-order deps; the
    ;; hook captures dynamic requires the static scan can't see; the includes
    ;; seed it with the caller's explicit namespaces (the entry stays LAST: the
    ;; graph handling below reads it off the tail).
    ;; What the hook saw is in the graph's roots too: a namespace only a dynamic
    ;; require or a class autoload reached needs its own requires and providers in
    ;; the binary, and the hook misses the ones this process had already loaded
    ;; (jolt.socket.native, which the CLI loads for itself).
    (let* ((graph-from (lambda (loaded)
                         (bld-with-poller
                           (bld-require-closure
                             (append includes
                                     (remp (lambda (n) (string=? n entry-ns)) (map car (reverse loaded)))
                                     (list entry-ns))))))
           (graph0 (graph-from app-order))
           (_prof-graph (ei-mark! "require-graph DFS"))
           ;; reader namespaces with transitive closure: they load during project
           ;; setup, before the ns-loaded hook is armed, so the entry walk records
           ;; nothing for them
           (reader-ns-names (ldr-reader-namespaces (data-readers-root)))
           (reader-pairs (bld-require-closure reader-ns-names))
           ;; Namespaces the CLASS scan pulled in (lib providers like jolt.time)
           ;; and the data-reader namespaces are in the closure without ever
           ;; having been loaded in-process: step 1 only loads what the entry's
           ;; requires reach, and the runtime class-miss autoload fires on USE,
           ;; which the build never triggers. Load them now, source-only like
           ;; step 1 and with the hook STILL RECORDING. The strict emit below
           ;; re-analyzes every source against process ns state, and an unloaded
           ;; provider has no refer/alias tables, so its own :refer'd names would
           ;; not resolve — that is why they load at all. They load under the hook
           ;; because the emit ORDER has to be the order the loader ran them in: a
           ;; provider's install namespace can depend on a namespace step 1
           ;; already loaded through another path, and only the hook sees that
           ;; edge. jolt.time's formatter half (a git dep) calls
           ;; jolt.time.impl/register-type! at its top level, and impl — the
           ;; embedded-stdlib half of the same provider — was loaded in step 1 when
           ;; the entry's def touched LocalDateTime. Placing the never-loaded set
           ;; in front of walked by the static graph alone put jolt.time.fmt before
           ;; jolt.time.impl, and the binary died at startup on
           ;; (impl/register-type! …) with "Attempting to call unbound fn" (#944).
           ;; Loading one can reach a namespace no scan has seen, as step 1 can, so
           ;; the graph is taken again from what the hook has now until it holds
           ;; everything the hook saw.
           (graph (let settle ((graph graph0))
                    (for-each
                      (lambda (p)
                        (unless (hashtable-ref loaded-ns (car p) #f)
                          (bld-load-app-namespace (car p))))
                      (append graph reader-pairs))
                    (if (for-all (lambda (p) (or (assoc (car p) graph) (assoc (car p) reader-pairs)))
                                 app-order)
                        graph
                        (let ((next (graph-from app-order)))
                          ;; a namespace the hook saw and no file answers for stays
                          ;; out of the graph, so stop when it stops growing
                          (if (fx=? (length next) (length graph)) graph (settle next))))))
           (_loaded (set-ns-loaded-hook! (lambda (name file) #f)))
           (_prof-late (ei-mark! "load provider + reader namespaces"))
           (walked (reverse app-order))
           ;; graph without the entry-ns pair (it goes last)
           (graph-rest (if (and (pair? graph)
                                (string=? (caar (reverse graph)) entry-ns))
                           (reverse (cdr (reverse graph)))
                           graph))
           ;; keep all data-reader namespaces for lazy partitioning before
           ;; filtering out ones already in graph-rest or walked
           (all-reader-pairs reader-pairs)
           ;; only keep reader pairs not already in graph-rest or walked
           (reader-pairs
             (filter (lambda (p)
                       (not (or (assoc (car p) graph-rest)
                                (assoc (car p) walked))))
                     reader-pairs))
           ;; merge: reader pairs, then the static-graph namespaces the hook never
           ;; saw, then the hook's own order.
           ;;
           ;; walked is authoritative. The hook fires AFTER a namespace finishes
           ;; loading, so every dependency is already in the list — including the
           ;; ones bld-require-closure drops for being install-owned (jolt's own
           ;; stdlib: jolt/time/impl.clj, util.clj, …). Appending walked LAST put
           ;; those behind the library namespaces whose top level calls them, so a
           ;; built binary died at startup on (impl/register-type! …) with
           ;; "Attempting to call unbound fn".
           ;;
           ;; With the closure loaded above, a graph-rest entry missing from walked
           ;; was already loaded before step 1 (dep resolution, boot), and so was
           ;; everything it requires — nothing in walked can be its dependency.
           ;; Those go in front, keeping bld-require-closure's post-order among
           ;; themselves.
           (pre (remp (lambda (p) (assoc (car p) walked)) graph-rest))
           (merged (append reader-pairs pre walked))
           ;; ensure entry-ns is last
           (entry-pair (or (assoc entry-ns merged)
                           (assoc entry-ns walked)
                           (cons entry-ns (find-ns-file entry-ns))))
           (ordered (append (remp (lambda (p) (string=? (car p) entry-ns)) merged)
                            (list entry-pair))))
       (when (null? ordered)
         (error 'jolt-build (string-append "no source namespace loaded for " entry-ns
                                           " — is it on the source roots?")))
       (set! natives (bld-natives-for-closure natives ordered))
       (set! natives (bld-add-native-regions! natives out-path))
       ;; Partition ORDERED into eager vs lazy compiled units (#2590). Disabled
       ;; for --closed-world (shaken single group), --no-lazy-ns, non-split
       ;; debug builds, and --profile-gen/--profile-use (whose block profiles
       ;; assume the eager unit layout).
       (let* ((split? (not (getenv "JOLT_NO_FLAT_SPLIT")))
              (lazy-enabled? (and split?
                                  (not tree-shake?)
                                  (not (eq? (bld-lazy-mode) 'off))
                                  (not (bld-profile-gen?))
                                  (not (bld-profile-use))))
              (lazy-set (if lazy-enabled?
                            (bld-partition-lazy-nses ordered entry-ns step1-loaded
                                                     all-reader-pairs (bld-lazy-mode)
                                                     (bld-eager-names))
                            (make-hashtable string-hash string=?))))
      ;; 2. emit each app namespace. Every mode but dev runs the inference +
      ;; record-shape setup passes and the inline + flatten + scalar-replace
      ;; fixpoint (set-optimize! below; inlining follows direct-link); release
      ;; and optimized differ only in the Chez compile parameters. Dev mode
      ;; gets const-fold + numeric-annotate only.
      ;; direct-link? commits to a closed world: app->app calls bind directly, a
      ;; plain def is frozen in the binary (^:redef/^:dynamic stay var-routed).
      ;; The caller (jolt.main) turns it ON for release and optimized and OFF for
      ;; --dev / --no-direct-link. The defined-set accumulates across the
      ;; dependency-ordered namespaces, so a dep's defs are direct-linkable by the
      ;; time the entry that calls them is emitted.
      (let* ((core-records (dce-blob-records "host/chez/seed/prelude.ss"))
             (entry-main (string-append entry-ns "/-main"))
             ;; the nodes the last emission typed the program from, when a
             ;; tree-shake left some out; #f when it used them all
             (wp-filtered #f)
             ;; JOLT_WP_EXPLAIN=1: what inference typed, for the last emission
             (wp-explain? (getenv "JOLT_WP_EXPLAIN"))
             (wp-report #f)
             ;; whether the last emission's fixpoint converged; 'not-run when none ran
             (wp-converged 'not-run))
        ;; what loading NS requires, as roots
        (define (ns-require-refs ns)
          (map dce-ns-ref (hashtable-ref bld-ns-required ns '())))
        (define (ns-records)
          (map (lambda (nf) (dce-rec #t #f (ns-require-refs (car nf)) "")) ordered))
        ;; A SELECT for bld-wp-infer!: what KEEP leaves of NODES, and the defs
        ;; literal names reach; #f, with a note, when the program calls by a
        ;; name the build cannot read.
        (define (wp-select keep)
          (lambda (nodes)
            (let-values (((open escapes) (dce-wp-by-name nodes (ns-records) core-records entry-main)))
              (when (and open (not (eq? (bld-jit) 'on))) ; said by bld-note-jit
                (display (string-append "jolt build: note: whole-program inference is off: "
                                        (car open) " calls " (cdr open)
                                        ", which can reach a fn by a name the build cannot read\n")
                         (current-error-port)))
              (values (and (not open) (keep nodes)) escapes))))
        (define (live-wp-nodes nodes)
          (let ((live (dce-wp-reachable-nodes nodes (ns-records)
                        core-records entry-main allow-dynamic)))
            (unless (eq? live nodes) (set! wp-filtered live))
            live))
        (define (all-wp-nodes nodes) nodes)
        ;; Emit every app namespace as DCE records, typed from what SELECT keeps.
        (define (emit-app-records select)
          (set! wp-filtered #f)
          (set! wp-converged 'not-run)
          ;; A #tag data-reader literal must compile in the binary the same as
          ;; it loads interpreted: both walks apply the reader rewrite to each
          ;; form (no-op unless the app registered data readers).
          (parameterize ((jolt-check-program #f) ; bld-wp-infer! sets it
                         (ei-mark-node (lambda (n) n))
                         (ei-emit-form-hook
                          (lambda (form) (if (ldr-data-readers?) (ldr-apply-readers form) form)))
                         (chez-record-shapes-exclude-ns
                          (and (fx>? (hashtable-size lazy-set) 0) lazy-set)))
            (bld-call-emitting mode direct-link? (map car ordered)
              (lambda ()
              ;; whole-program param-type fixpoint before per-form emit — runs in
              ;; release and optimized (the inference modes). JOLT_NO_WP_INFER=1
              ;; types nothing by it: a documented escape for very large apps where
              ;; the fixpoint's cost matters; emit then falls back to per-ns inference
              ;; (run-passes still annotates from explicit ^double/^long hints).
              (when (or (string=? mode "release") (string=? mode "optimized"))
                (let ((wp-cached (bld-wp-infer! ordered select
                                   (and wp-explain? (lambda (s) (set! wp-report s)))
                                   (lambda (ok?) (set! wp-converged ok?)))))
                  (for-each (lambda (p) (ei-set-cached! (car p) (cdr p))) wp-cached)))
              (ei-mark! "whole-program inference")
              (ei-acc-report!)
              ;; Every build emits its app namespaces as DCE records — the
              ;; emitted Scheme plus the vars it references — and reads the
              ;; prelude as records too, so the same reachability walk that
              ;; drives --tree-shake also answers, for every build, whether
              ;; the program can reach the compiler. A shake prunes on that
              ;; graph; the default keeps every record and takes only the
              ;; compiler verdict (dce-needs-compiler?).
              ;;
              ;; EAGER per-ns accumulation, NOT (apply append (map …)):
              ;; `map` here is jolt's LAZY map, and the per-ns emit lambdas
              ;; carry side effects — analysis, cell/gensym allocation,
              ;; direct-link-defined registration — whose realization order
              ;; under apply/append is not the list order, so an entry-ns
              ;; lambda could run before a dependency's (var-routed calls,
              ;; out-of-order cells). The named let runs strictly in
              ;; `ordered` order (deps first), matching the loader.
              (let ((per-ns '()))
               (ec-call-with-session (map car ordered) (ei-unit) (lambda ()
                (let loopfe ((rest ordered))
                  (unless (null? rest)
                    (let* ((nf (car rest))
                           (ns-lazy? (hashtable-ref lazy-set (car nf) #f))
                           (src (ei-timed "emit: read source"
                                  (lambda () (ldr-read-source (cdr nf)))))
                           (profile-form
                             (bld-startup-profile-form
                               (string-append "namespace " (car nf)))))
                      ;; Lazy units keep their own top-level defs unlinked
                      ;; (not added to direct-link-defined) so cross-namespace
                      ;; calls/reads into them go through 1-ns var-cell-deref
                      ;; on a 'lazy cell and transparently load the unit on
                      ;; first use, while pure lazy units keep direct-linking
                      ;; and inlining active for calls into core/eager units.
                      ;; Impure lazy units (Tier 1 :include / providers) also
                      ;; suppress inline-stashing so their side effects are
                      ;; never bypassed by splicing.
                      (when (and direct-link? ns-lazy?)
                        ((var-deref "jolt.backend-scheme" "set-emit-unlinked-defs!") #t)
                        (when (eq? ns-lazy? 'impure)
                          (set-direct-link-flag! #f)))
                      (jolt-enter-file! (cdr nf))   ; name the file on a failure
                      (bld-seed-name-counters! (car nf) 'emit)
                      (ei-with-source-file (cdr nf)
                        (lambda ()
                          ;; RT.load-parity bracket (dyn-binding.ss): the
                          ;; ns's replayed forms run under fresh
                          ;; *warn-on-reflection*/*assert* bindings.
                          (set! per-ns
                            (cons (append
                                    (list (dce-rec #t #f '() "(jolt-ns-load-vars-push!)"))
                                    (let ((reqs (ns-require-refs (car nf))))
                                      (map (lambda (s) (dce-rec #t #f reqs s))
                                           (ei-timed "emit: ns-prelude"
                                             (lambda () (bld-ns-prelude (car nf) src)))))
                                    (ei-timed "emit: per-ns total"
                                      (lambda () (ei-emit-ns-records (car nf) src)))
                                    (list
                                      (dce-rec #t #f '() "(jolt-ns-load-vars-pop!)")
                                      (dce-rec #t #f '() profile-form)))
                                  per-ns))))
                      (when (and direct-link? ns-lazy?)
                        ((var-deref "jolt.backend-scheme" "set-emit-unlinked-defs!") #f)
                        (when (eq? ns-lazy? 'impure)
                          (set-direct-link-flag! #t)))
                    (loopfe (cdr rest)))))))
                (set! app-ns-sizes
                  (map (lambda (nf recs) (cons (car nf) (length recs)))
                       ordered (reverse per-ns)))
                (apply append (reverse per-ns)))))))
        (define (app-records)
          (let ((records (emit-app-records (wp-select (if tree-shake? live-wp-nodes all-wp-nodes)))))
            (if (or (not wp-filtered)
                    (dce-wp-covers? wp-filtered core-records records entry-main allow-dynamic))
                records
                (begin
                  (when (getenv "JOLT_WP_TRACE")
                    (display "[wp] the emitted program runs a def left out of inference; emitting again with every form\n"))
                  (emit-app-records (wp-select all-wp-nodes))))))
      (let-values
          (((core-strs app-strs drop-compiler?)
            (let ((records (app-records)))
              (unless wp-converged
                (display "jolt build: warning: whole-program inference did not converge; no param or record field is typed from it (JOLT_WP_EXPLAIN=1 says why)\n"
                         (current-error-port)))
              (when wp-explain?
                (display (or wp-report "whole-program inference did not run\n") (current-error-port)))
              ;; after the report, so a required-convergence failure still says why
              (when (and (not wp-converged) (equal? (getenv "JOLT_WP_REQUIRE_CONVERGENCE") "1"))
                (error 'jolt-build "whole-program inference did not converge"))
              (if tree-shake?
                  (dce-shake core-records records entry-main allow-dynamic)
                  (values #f
                          (map dce-rec-str records)
                          (not (dce-needs-compiler? core-records records
                                                    entry-main allow-dynamic)))))))
        (when drop-compiler? (display "jolt build: dropping compiler image (no runtime eval)\n"))
      (ei-mark! "emit app namespaces")
      ;; The emit walk named each file it read (jolt-enter-file!) so a failure
      ;; in it reports where; it is over, and a later failure (the link, the
      ;; {:lib} check) is no file's, so it must not be reported "at" the last one.
      (jolt-current-source #f)
      (ei-acc-report!)
      (let* ((builddir (string-append out-path ".build"))
             (flat-ss  (string-append builddir "/flat.ss"))
             (flat-so  (string-append builddir "/flat.so"))
             (rt-ss    (string-append builddir "/runtime.ss"))
             (rt-so    (string-append builddir "/runtime.so"))
             (boot     (string-append builddir "/jolt.boot"))
             (boot-h   (string-append builddir "/boot_data.h"))
             (main-c   (string-append builddir "/main.c"))
             ;; the app's forms by namespace (one group for a shaken app: the
             ;; shake reorders nothing but no longer knows the boundaries)
             (groups (bld-group-app-strs app-strs (and (not tree-shake?) app-ns-sizes) entry-ns))
             (group-files (let loop ((i 0) (gs groups) (acc '()))
                            (if (null? gs) (reverse acc)
                                (loop (+ i 1) (cdr gs)
                                      (cons (string-append builddir "/app-" (number->string i) ".ss") acc)))))
             (post-ss (string-append builddir "/app-post.ss"))
             (ordered-file-map (let ((h (make-hashtable string-hash string=?)))
                                 (for-each (lambda (p) (hashtable-set! h (car p) (cdr p))) ordered)
                                 h))
             (embeds-list (if lazy-enabled?
                              (bld-collect-embeds embed-dirs ext-roots (map car ordered))
                              '()))
             (use-lazy-blob? (and lazy-enabled?
                                  (or (pair? embeds-list)
                                      (fx>? (hashtable-size lazy-set) 0))))
             (eager-group-files '())
             (lazy-unit-entries '()))
        (bld-mkdir-p builddir)
        ;; a unit file left by an earlier build of this output (one with more
        ;; namespaces) is not this build's, and the smokes read every app-N.ss
        (for-each (lambda (f) (when (and (> (string-length f) 4) (string=? (substring f 0 4) "app-"))
                                (guard (e (#t #f)) (delete-file (string-append builddir "/" f)))))
                  (directory-list builddir))
        ;; 3. flat source = runtime + app + launcher. When split, runtime.ss holds
        ;; the runtime half and flat.ss holds everything the app contributes; the
        ;; two are compiled separately and loaded into the boot in that order.
        ;; the host shims that load on first reference: inlined when the program
        ;; names what they provide, left out otherwise (bld-lazy-shims-for-app)
        (set! bld-lazy-shims-mode (bld-lazy-shims-for-app app-strs (not drop-compiler?)))
        (when split?
          (let ((out (open-output-file rt-ss 'replace)))
            ;; No mode in the content: the runtime half compiles under ONE fixed
            ;; parameter profile whatever the mode (bld-runtime-chez-params), so
            ;; release, --opt and --dev share a single cache entry.
            (put-string out ";; jolt runtime half\n")
            (bld-emit-runtime out drop-compiler? core-strs)
            (close-port out)))
        (let ((out (open-output-file flat-ss 'replace))
              (init-names '()))
          (if split?
              (put-string out ";; app half — the runtime half is compiled separately (runtime.ss)\n")
              (bld-emit-runtime out drop-compiler? core-strs))
          (set! bld-lazy-shims-mode 'source)
          ;; Load native libs, bake embedded resources (or defer to lazy blob),
          ;; and point source roots at the build-time app roots.
          (bld-emit-app-prologue! out natives embed-dirs ext-roots ordered lazy-set use-lazy-blob?)
          ;; The eager app forms are DECLARED here and RUN from the launcher —
          ;; see bld-defer-app-strs. Lazy app namespaces are emitted as plain
          ;; top-level forms into their own app-N.ss unit, compiled to .so, and
          ;; packed into app_lazy.blob outside the boot image.
          (put-string out "\n;; === app (declarations; the bodies run at scheme-start) ===\n")
          (set! init-names
            (let loop ((gs groups) (fs group-files) (acc '()))
              (if (null? gs)
                  acc
                  (let* ((g (car gs))
                         (gns (car g))
                         (gstrs (cdr g))
                         (f (car fs))
                         (is-lazy? (and lazy-enabled? (hashtable-ref lazy-set gns #f))))
                    (if is-lazy?
                        (let ((gout (open-output-file f 'replace)))
                          (put-string gout (string-append ";; lazy app unit: " gns "\n"))
                          (for-each (lambda (s) (put-string gout s) (put-string gout "\n")) gstrs)
                          (close-port gout)
                          (bld-append-marker-table! f (list gns))
                          (set! lazy-unit-entries
                            (cons (list gns f (string-append f ".so")
                                        (bld-lazy-deps-of gns (hashtable-ref ordered-file-map gns #f) lazy-set))
                                  lazy-unit-entries))
                          (loop (cdr gs) (cdr fs) acc))
                        (let ((gout (if split? (open-output-file f 'replace) out)))
                          (when split?
                            (put-string gout (string-append ";; app unit: " gns "\n"))
                            (set! eager-group-files (cons f eager-group-files)))
                          (let-values (((decls bodies) (bld-defer-app-strs gstrs)))
                            (let ((ns-names (bld-emit-app-unit! gout (bld-unit-tag gns) decls bodies)))
                              (when split?
                                (close-port gout)
                                ;; a shaken app is one group holding every namespace
                                (bld-append-marker-table! f
                                                          (if tree-shake? (map car ordered) (list gns))))
                              (loop (cdr gs) (cdr fs) (append acc ns-names))))))))))
          (set! eager-group-files (reverse eager-group-files))
          (set! lazy-unit-entries (reverse lazy-unit-entries))
          (let ((pout (if split? (open-output-file post-ss 'replace) out)))
            (when split? (put-string pout ";; app init entry + launcher\n"))
            (when use-lazy-blob?
              (put-string pout "\n;; === lazy app blob & lazy units ===\n")
              (put-string pout "(jolt-app-blob-enable! '")
              (put-string pout (with-output-to-string
                                 (lambda () (write (sort string<? (map car embeds-list))))))
              (put-string pout ")\n")
              (for-each
                (lambda (lu)
                  (let ((ns (car lu)) (deps (cadddr lu)))
                    (put-string pout (string-append
                                       "(register-lazy-ns-unit! "
                                       (ei-str-lit (string-append "ns:" ns))
                                       " '(" (ei-str-lit ns) ") '("))
                    (for-each (lambda (d) (put-string pout (ei-str-lit d)) (put-string pout " ")) deps)
                    (put-string pout "))\n")))
                lazy-unit-entries)
              (bld-emit-lazy-providers! pout lazy-set))
            (bld-emit-app-init-main pout init-names
                                    (list (bld-startup-profile-form "app namespaces begin")))
            (bld-emit-launcher! pout entry-ns mode natives ext-roots library?)
            (close-port pout))
          (when split? (close-port out))
          (ei-mark! "write flat.ss")
          (let* ((app-units (append (list (list flat-ss flat-so 'app))
                                    (map (lambda (f) (list f (string-append f ".so") 'app)) eager-group-files)
                                    (list (list post-ss (string-append post-ss ".so") 'app))))
                 (units (cond ((not split?) (list (list flat-ss flat-so 'whole)))
                              (core-strs (cons (list rt-ss rt-so 'runtime-shaken) app-units))
                              (else (cons (list rt-ss rt-so 'runtime) app-units))))
                 (blob-path (and use-lazy-blob? (string-append builddir "/app_lazy.blob")))
                 (finalize-blob!
                   (and use-lazy-blob?
                        (lambda ()
                          (bld-write-lazy-blob! blob-path embeds-list lazy-unit-entries)))))
              ;; A closed world whose core shook cleanly and which never compiles at
              ;; run time keeps only the host Scheme its program reaches (host-dce.ss).
              ;; Include lazy app unit sources so helpers reachable only from lazy
              ;; namespaces are never stripped from the runtime half.
              (when (and split? core-strs drop-compiler? (not library?)
                         (not (bld-profile-gen?)) (not (getenv "JOLT_NO_HOST_SHAKE")))
                (let ((r (hdce-shake! rt-ss
                                      (cons flat-ss
                                            (append eager-group-files
                                                    (map cadr lazy-unit-entries)
                                                    (list post-ss))))))
                  (display (string-append "jolt build: host shake kept "
                                          (number->string (car r)) " of "
                                          (number->string (cadr r)) " runtime forms\n")))
                (ei-mark! "host shake"))
              (parameterize ((bld-app-blob-path blob-path)
                             (bld-lazy-unit-entries lazy-unit-entries)
                             (bld-finalize-blob! finalize-blob!))
                (bld-link! entry-ns out-path mode natives library? drop-compiler?
                           builddir units boot boot-h main-c))))
        ;; 5. what the linker kept is only known from the output: a {:lib}
        ;; native has to supply the symbols the app binds
        (bld-check-lib-native-symbols! natives app-strs out-path))))))))))

;; --- self-contained link (in-process compile + append the boot to the stub) ---
;; compile-file runs against the DEFAULT interaction environment, so the boot's
;; top-level defines land in the real symbol cells — the runtime compiler's
;; eval'd code must resolve them (var-deref, jolt-invoke, the jolt-n* macros)
;; when the built binary dynamically requires a namespace. Compiling in a clean
;; copy-environment instead orphans every define in locations eval can't see,
;; and the binary dies with "variable var-deref is not bound" the moment a
;; runtime require compiles source.
;;
;; The default env has a wrinkle the legacy fresh-Chez path doesn't: THIS
;; process's cells hold jolt's redefinitions of some kernel names (`error`,
;; regex.ss), so references to them compile as cell reads — and a read that
;; runs before the redefining form would find the fresh binary's cell unbound.
;; The prologue closes that: it first binds each redefined kernel name's cell
;; to its kernel value, making the boot's earliest reads identical to the
;; legacy path's primitive references.

;; every top-level (define nm …)/(define (nm …) …) name in the flat file that
;; shadows a scheme-environment VARIABLE (syntax names don't eval; skip them).
(define (bld-kernel-prologue flat-ss)
  (let ((seen (make-eq-hashtable))
        (kenv (scheme-environment))
        (names '()))
    (let ((ip (open-input-file flat-ss)))
      (let loop ()
        (let ((f (read ip)))
          (unless (eof-object? f)
            (when (and (pair? f) (eq? (car f) 'define) (pair? (cdr f)))
              (let* ((h (cadr f))
                     (nm (if (pair? h) (car h) h)))
                (when (and (symbol? nm)
                           (not (hashtable-ref seen nm #f))
                           (guard (e (#t #f)) (begin (eval nm kenv) #t)))
                  (hashtable-set! seen nm #t)
                  (set! names (cons nm names)))))
            (loop))))
      (close-port ip))
    (apply string-append
           (map (lambda (nm)
                  (let ((s (symbol->string nm)))
                    (string-append "(define " s " (eval '" s " (scheme-environment)))\n")))
                (reverse names)))))

;; prepend the prologue to the flat file in place, then bake the runtime
;; fingerprint the AOT namespace cache keys on (loader.ss). An app binary carries
;; no version string, so without this every one of them would key its cached
;; fasls under the same "dev" and load namespaces another binary's runtime had
;; emitted. This file is the binary's runtime, so its content hash names it.
;; The fingerprint covers the header + prologue + body, i.e. the file as it stands
;; before the fingerprint itself is appended — so it is assembled in memory once
;; and written once, rather than writing the file, reading it back to hash it, and
;; appending. Same bytes, same fingerprint, one pass over a multi-megabyte file
;; instead of three.
(define (bld-prepend-prologue! flat-ss)
  (let* ((prologue (bld-kernel-prologue flat-ss))
         (src (string-append
                ";; kernel-name cells pre-bound so early reads match the kernel primitives\n"
                prologue
                (read-file-string flat-ss)))
         (fp (string-append (number->string (string-length src) 16) "-"
                            (number->string (aot-content-hash src) 16)))
         (out (open-output-file flat-ss 'replace)))
    (put-string out src)
    (put-string out (string-append
                      "\n;; === runtime fingerprint (AOT cache key) ===\n"
                      "(define jolt-baked-runtime-fingerprint " (ei-str-lit fp) ")\n"))
    (close-port out)))

;; Per-mode Chez compile parameters for the APP half of a binary (the app and
;; its libraries). "release" keeps inspector + proc-source information ON:
;; Chez records a frame's return-point source only as inspector information,
;; and the reporter resolves that offset through the marker table to recover
;; the spliced chain a frame sits in and the exact line — the `step-boom` /
;; `app.util/inner-boom` frames the build smoke's --innerfn case pins vanish
;; without it (both parameters off, AND proc-source alone: it does not cover
;; return points). "optimized" turns them OFF for the smallest, fastest app
;; half; "dev" has no entry (Chez defaults: optimize-level 2, inspector ON,
;; proc-source ON, fasl uncompressed — full debuggability). Single table
;; referenced by both the script-string builder and the in-process compile.
;;
;; The RUNTIME half never uses this table — see bld-runtime-chez-params.
;;
;; optimize-level 2, not 3: level 3 is Chez's UNSAFE mode — fx/fl/car/vector
;; ops skip their type checks, and jolt's error semantics depend on those
;; raising ((take nil coll) must throw, not walk off a nil count). Level 2
;; keeps every check with nearly all of the optimization.
(define bld-chez-params
  '(("optimized" (optimize-level 2)
                 (generate-inspector-information #f)
                 (generate-procedure-source-information #f)
                 (fasl-compressed #t))
    ("release"   (optimize-level 2)
                 (generate-inspector-information #t)
                 (generate-procedure-source-information #t)
                 (fasl-compressed #t))))

;; The RUNTIME half's parameters — rt.ss, the clojure.core prelude, the
;; compiler image, the loader — one profile whatever the mode, and the same
;; one jolt's own binary is built with (build-jolt.ss, release): no inspector
;; information, no procedure-source information. Nothing reads them there: a
;; runtime frame prints by its code name (na-chunk-map-first, map-seq, dorun),
;; which Chez keeps either way; core is minted without splicing, so it has no
;; inline chains to recover; and the image writer learns a core closure's
;; capture layout from its maker, not from inspector names. What they cost
;; was the whole of burinc/jolt#3: with the release row's parameters over the
;; runtime half too, a hello-world binary measured 27.25MB, 110ms to start and
;; 225MB resident, against 11.68MB / 70ms / 132MB with them off — inspector
;; information was 57% of the bytes, and the `Sbuild_heap` phase that scales
;; with the image (90MB → 48MB of heap once decompressed) 106ms → 44ms.
;; build-smoke pins the runtime half byte-identical across release and --opt,
;; so the profile cannot quietly drift back to per-mode.
(define bld-runtime-chez-params
  '((optimize-level 2)
    (generate-inspector-information #f)
    (generate-procedure-source-information #f)
    (fasl-compressed #t)))

;; PARAMS as `(name value)` binding text — the body of a parameterize, or one
;; form per line when SEP is a newline.
(define (bld-params-bindings params sep)
  (fold-left
    (lambda (acc p)
      (string-append acc (if (string=? acc "") "" sep)
                     "(" (symbol->string (car p)) " "
                     (let ((v (cadr p)))
                       (cond ((boolean? v) (if v "#t" "#f"))
                             ((number? v) (number->string v))
                             (else (format "~s" v))))
                     ")"))
    "" params))

;; The app half's parameters for MODE, or #f for a mode with no row (dev).
(define (bld-mode-params mode)
  (let ((row (assoc mode bld-chez-params))) (and row (cdr row))))

;; A `(compile-file SRC SO)` form for a spawned Chez, under PARAMS when given.
(define (bld-compile-file-form params src so)
  (let ((cf (string-append "(compile-file " (ei-str-lit src) " " (ei-str-lit so) ")")))
    (if params
        (string-append "(parameterize (" (bld-params-bindings params " ") ")\n  " cf ")\n")
        (string-append cf "\n"))))

;; The compile forms for UNITS in a spawned Chez: the runtime unit under the
;; runtime profile, the app (or one-file) unit under the mode's row.
(define (bld-units-compile-forms units mode)
  (fold-left
    (lambda (acc u)
      (string-append acc
        (bld-compile-file-form
          (if (memq (caddr u) '(runtime runtime-shaken)) bld-runtime-chez-params (bld-mode-params mode))
          (car u) (cadr u))))
    "" units))

;; X.so -> X-stripped.so (java/io.ss shadows Chez's path-root with its own).
(define (bld-stripped-so-path so)
  (let ((n (string-length so)))
    (string-append (if (and (fx> n 3) (string=? (substring so (fx- n 3) n) ".so"))
                       (substring so 0 (fx- n 3))
                       so)
                   "-stripped.so")))

;; The script-side bld-strip-runtime-units, for a boot assembled in a fresh Chez
;; (build-with-cc): the strip-fasl-file forms for each runtime unit, and UNITS
;; renamed to the stripped copies they write.
(define (bld-units-strip-forms units)
  (fold-left
    (lambda (acc u)
      (if (memq (caddr u) '(runtime runtime-shaken))
          (string-append acc
            "(strip-fasl-file " (ei-str-lit (cadr u)) " "
            (ei-str-lit (bld-stripped-so-path (cadr u)))
            " (fasl-strip-options compile-time-information inspector-source"
            " source-annotations profile-source))\n")
          acc))
    "" units))
(define (bld-units-stripped units)
  (map (lambda (u)
         (if (memq (caddr u) '(runtime runtime-shaken))
             (list (car u) (bld-stripped-so-path (cadr u)) (caddr u))
             u))
       units))

;; Every unit's object file, quoted, in load order — the make-boot-file tail.
(define (bld-units-so-args units)
  (fold-left (lambda (acc u) (string-append acc "  " (ei-str-lit (cadr u)) "\n")) "" units))

;; Run THUNK with the nursery at least 64MB. The back-end steps (compile-file,
;; vfasl-convert-file) allocate tens of GB on a large app and at a 16MB trip spent
;; ~60% of their time collecting (#1059): a 28MB app half compiled in 49.6s at
;; 16MB and 36.2s at 64MB. The collector policy would grow the nursery there on
;; its own, but only after the collections that tell it to; this starts the phase
;; at the size it is known to need.
(define bld-backend-trip-bytes (* 64 1024 1024))
(define (bld-with-backend-gc thunk)
  (jolt-with-gc-trip-floor bld-backend-trip-bytes thunk))

;; Compile SRC to SO in this process under PARAMS (an alist as above), by
;; translating the parameter names into the target-neutral profile
;; sa-compile-file consumes; #f = the target's defaults.
(define (bld-chez-compile-params! params src so)
  (bld-with-backend-gc (lambda () (bld-chez-compile-params!* params src so))))
(define (bld-chez-compile-params!* params src so)
  (if params
      (let ((pv (lambda (k) (cadr (assq k params))))
            (use (bld-profile-use)))
        (when use (bld-profile-check! use src))
        (jolt-catch-when
            (e ((and use (not (bld-profile-error? e)))
                ;; Chez raises when the blocks do not line up, which the
                ;; checksum test cannot see: the same text compiled under
                ;; other parameters (a --profile-gen release build used by an
                ;; --opt one)
                (bld-profile-fail! use src
                  (string-append "its blocks do not line up with the profile's ("
                                 (if (message-condition? e) (condition-message e) "compile failed")
                                 "); build with --profile-gen in the same mode as this build"))))
          (sa-compile-file src so
            `((optimize . ,(pv 'optimize-level))
              (inspector-info . ,(pv 'generate-inspector-information))
              (source-info . ,(pv 'generate-procedure-source-information))
              (compressed . ,(pv 'fasl-compressed))
              (block-profile . ,(bld-profile-gen?))))))
      (sa-compile-file src so #f)))

;; --- profile-guided builds (RFC 0015 part 2, tier 1) ---------------------------
;; --profile-gen compiles every unit, the runtime's included, with Chez's block
;; counters, and the binary writes them out as it exits (sampler.ss
;; jolt-block-profile-at-exit!). --profile-use FILE... loads those dumps before
;; compiling the same units again, so Chez lays out each unit's hot blocks first
;; and gives their variables the registers. Two things follow from how Chez
;; matches the data to code, by the checksum of a unit's text and its file name:
;;
;;   - The unit text must be what the --profile-gen build compiled, which
;;     reprobuildsmoke holds the build to. Text that changed matches nothing,
;;     and Chez then compiles it without the data and says nothing. A build
;;     whose speed depends on how stale its profile is would be hard to make
;;     sense of, so a unit the profile does not cover fails the build, named.
;;   - Neither kind of unit may come from the plain cache, nor a plain build
;;     take one of theirs: the cache keys carry bld-profile-tag.
;;
;; bld-block-profile: #f, 'gen, or (paths . digest) for --profile-use, the
;; digest of the files' bytes. A pair of strings, so it travels to the compile
;; workers inside their job vectors.
(define bld-block-profile
  (sa-make-process-parameter #f "a build takes over the process, and its compile workers read it"))
(define (bld-profile-gen?) (eq? (bld-block-profile) 'gen))
(define (bld-profile-use) (let ((p (bld-block-profile))) (and (pair? p) p)))
(define (bld-profile-tag)
  (cond ((bld-profile-gen?) "profile-gen")
        ((bld-profile-use) => (lambda (p) (string-append "profile-use " (cdr p))))
        (else "")))

;; FNV-1a over bytes, as hex: bld-text-key's first half, for a binary file.
(define (bld-bytes-key bv)
  (let ((n (bytevector-length bv)))
    (let loop ((i 0) (h 2166136261))
      (if (fx=? i n)
          (string-append (number->string n 16) "-" (number->string h 16))
          (loop (fx+ i 1)
                (fxlogand (fx* (fxlogxor h (bytevector-u8-ref bv i)) 16777619) #xFFFFFFFF))))))
(define (bld-profile-spec paths)
  (cons paths
        (fold-left (lambda (acc p) (string-append acc (if (string=? acc "") "" "+")
                                                  (bld-bytes-key (read-file-bytes p))))
                   "" paths)))

(define-condition-type &bld-profile &error make-bld-profile-error bld-profile-error?)
(define (bld-profile-fail! use src why)
  (raise
    (condition
      (make-bld-profile-error)
      (make-who-condition 'jolt-build)
      (make-message-condition
        (string-append "--profile-use: " (bld-unit-description src) " (" (path-last src) "): "
                       why ". The profile was " (bld-join-strings (car use) ", ") ".")))))

;; The index of NEEDLE in S at or after START, or #f.
(define (bld-string-index s needle start)
  (let ((n (string-length s)) (m (string-length needle)))
    (let loop ((i start))
      (cond ((fx>? (fx+ i m) n) #f)
            ((string=? (substring s i (fx+ i m)) needle) i)
            (else (loop (fx+ i 1)))))))
(define (bld-join-strings ss sep)
  (fold-left (lambda (acc x) (if (string=? acc "") x (string-append acc sep x))) "" ss))

;; A unit as a person would name it: its namespaces, for an app unit.
(define (bld-unit-description src)
  (let ((f (path-last src)))
    (cond
      ((bld-prefix? f "runtime") "the runtime unit")
      ((string=? f "flat.ss") "the prologue unit")
      ((string=? f "app-post.ss") "the launcher unit")
      (else
       (let* ((text (read-file-string src))
              (key "(set-chez-ns! \"")
              (nses (let loop ((i 0) (acc '()))
                      (let ((j (bld-string-index text key i)))
                        (if (not j)
                            (reverse acc)
                            (let* ((b (fx+ j (string-length key)))
                                   (e (or (bld-string-index text "\"" b) b))
                                   (ns (substring text b e)))
                              (loop e (if (member ns acc) acc (cons ns acc)))))))))
         (if (pair? nses)
             (string-append "the unit of " (bld-join-strings nses ", "))
             "an app unit"))))))

;; Load the profile's data for SRC, the unit about to compile, or fail naming it.
(define (bld-profile-check! use src)
  (unless (sa-block-profile-load-unit! (car use) src)
    (bld-profile-fail! use src
      "the profile has no data for its code, which changed since the --profile-gen build that wrote it; build with --profile-gen again and rerun the binary")))

;; Compile one app-half (or one-file) source under MODE's row.
;; A unit's line-marker table, appended to the unit as a registration it runs
;; when it loads (source-registry.ss jolt-register-marker-table!), under each
;; namespace the unit holds. A frame's line is the nearest marker before its offset
;; in the unit file; read off the disk, that answer needed the build directory, so
;; a binary copied elsewhere or with its .build dir cleaned reported frames at their
;; defn lines and lost every spliced frame -- and so did one assembled from cached
;; units, which name the directory of whichever build compiled them first. Carried
;; in the unit, the table is compiled and cached with the code it describes, so a
;; unit edit recompiles that one unit and a cache hit brings its own table. It goes
;; AFTER the code, so no offset it records moves. A unit with no markers
;; registers nothing.
(define (bld-append-marker-table! path nses)
  (let ((table (jolt-marker-table (read-file-string path))))
    (when (and (pair? nses) (fx>? (vector-length table) 0))
      (let ((out (open-output-file path 'append)))
        (put-string out ";; === source line markers ===\n")
        (put-string out (string-append
                          "(jolt-register-marker-table! '"
                          (with-output-to-string (lambda () (write nses)))
                          " '" (with-output-to-string (lambda () (write table)))
                          ")\n"))
        (close-port out)))))
(define (bld-chez-compile-file mode src so)
  (bld-chez-compile-params! (bld-mode-params mode) src so))

;; --- runtime-half fasl cache -------------------------------------------------
;; The runtime half of the flat source (rt.ss + the clojure.core prelude +
;; host-contract + the compiler image + loader + ffi) is byte-identical for every
;; app a given jolt builds in a given mode — only its trailing set-source-roots!
;; depends on the install, not on the app. Compiling it is ~2.6s, which for a
;; small app is most of the build. Compile it once per (content, mode) and keep
;; the fasl, so that cost is paid on the first build and never again.
;;
;; Keyed on the content of the runtime source BEFORE bld-prepend-prologue! runs,
;; because both the kernel prologue and the baked fingerprint are deterministic
;; functions of that content — so the key identifies the finished fasl exactly,
;; and a hit skips the prologue pass as well as the compile.
;;
;; NOT used when --tree-shake rewrites the prelude (the runtime half becomes
;; app-specific), for a --library or cross build, or on the legacy cc path.
;; Its own directory and its own variable, deliberately not JOLT_CACHE_DIR: that
;; one names the AOT namespace cache, and pointing both at one directory would
;; leave each pruning around the other's files.
(define (bld-runtime-cache-dir)
  (or (getenv "JOLT_RUNTIME_CACHE_DIR")
      (string-append (bld-cache-home) "/.jolt/runtime-cache")))
;; loader.ss's jolt-cache-home, which every jolt that builds has loaded. A gate
;; that loads build.ss on its own has no runtime to ask, and reads HOME or ".".
;; The probe is a guard on the reference, as fibers.ss's are: top-level-bound?
;; is blocklisted outside the target-owned files (portability-check.sh).
(define (bld-cache-home)
  (guard (e (#t (let ((h (getenv "HOME"))) (if (and h (fx>? (string-length h) 0)) h "."))))
    (jolt-cache-home)))
(define (bld-runtime-cache-enabled?)
  (let ((e (getenv "JOLT_RUNTIME_CACHE")))
    (if (and (string? e) (fx>? (string-length e) 0))
        (not (or (string=? e "0") (string-ci=? e "false")
                 (string-ci=? e "no") (string-ci=? e "off")))
        #t)))
;; Keyed on the source AND the Chez parameters it compiles under
;; (bld-runtime-chez-params): the parameters are what decide the fasl's
;; bytes. Keyed on the mode's name alone, as this was, the day the runtime
;; half stopped generating inspector information every build on a machine
;; that had built before kept serving the old 22MB fasl under the new policy
;; — the same source, the same word "release", a different compile — and the
;; binary did not shrink until the cache was cleared by hand.
;; …and on the Chez that compiles it: a fasl is specific to the kernel's version
;; and host (the machine-type tag, through the adapter), and two jolt binaries
;; with different bundled kernels share this directory. Identical source text
;; under a newer kernel must miss.
(define (bld-runtime-cache-path body)
  (let ((keyed (string-append (scheme-version) " " (sa-host-tag) "\n"
                              (bld-params-bindings bld-runtime-chez-params "\n")
                              (bld-profile-tag) body)))
    (string-append (bld-runtime-cache-dir) "/runtime-"
                   (number->string (string-length body) 16) "-"
                   (number->string (aot-content-hash keyed) 16) ".so")))
;; Keep the newest few entries. One accumulates per jolt build × mode, so a
;; developer re-minting often would otherwise grow this without bound.
(define bld-runtime-cache-keep 16)   ; a runtime fasl + its vfasl prefix per entry
(define (bld-prune-runtime-cache!)
  (guard (e (#t #f))
    (let* ((dir (bld-runtime-cache-dir))
           (fs (map (lambda (f) (let ((p (string-append dir "/" f)))
                                   (cons p (sa-file-mtime-ms p))))
                     (filter (lambda (f) (or (bld-suffix? f ".so") (bld-suffix? f ".vfasl")))
                             (directory-list dir)))))
      (when (> (length fs) bld-runtime-cache-keep)
        (for-each (lambda (p) (guard (e (#t #f)) (delete-file (car p))))
                  (list-tail (sort (lambda (a b) (> (cdr a) (cdr b))) fs)
                             bld-runtime-cache-keep))))))
;; Remove an existing output before writing the new one, so the new binary lands on
;; a FRESH inode.
;;
;; macOS caches a code-signature verdict per vnode. Rewriting an executable in place
;; leaves the stale verdict attached to it, and the kernel then SIGKILLs the next run
;; with no output whatsoever — `Killed: 9`, exit 137, nothing on stderr. A
;; rebuild-and-run loop over one output path (the build smoke; anyone iterating on an
;; app) therefore works a handful of times and then starts dying for no visible
;; reason, on a binary that runs fine the moment it is built somewhere else.
;;
;; It also means a failed link leaves no output rather than a half-overwritten one.
(define (bld-clear-output! out-path)
  (when (file-exists? out-path) (delete-file out-path)))

(define (bld-write-bytes! to bytes)
  (let ((out (open-file-output-port to (file-options no-fail))))
    (put-bytevector out bytes)
    (close-port out)))
(define (bld-copy-file! from to) (bld-write-bytes! to (read-file-bytes from)))

;; Write a shared cache entry so no reader ever sees it half written: another
;; build may be reading the same key right now. Never raises (an unwritable
;; cache must not fail the build) and leaves no temp file behind.
(define (bld-cache-write! to write)        ; WRITE makes the file it is given
  (let ((tmp (string-append to ".tmp" (number->string (get-process-id)))))
    (guard (e (#t (guard (e2 (#t #f)) (when (file-exists? tmp) (delete-file tmp))) #f))
      (write tmp)
      (rename-file tmp to)
      #t)))
(define (bld-cache-put! from to)
  (bld-cache-write! to (lambda (tmp) (bld-copy-file! from tmp))))
;; A cache entry's bytes; #f when there is none. Another build's prune can
;; delete the entry between the existence check and the read, which is a miss.
;; A hit moves the entry's mtime to now: the prunes evict oldest mtime first, so
;; the mtime has to say when the entry was last USED, or an entry every build
;; reads goes first merely for having been created first.
(define (bld-cache-read cache)
  (guard (e (#t #f))
    (and (file-exists? cache)
         (let ((bytes (read-file-bytes cache)))
           (guard (e (#t #f))           ; a cache we cannot mark is still a hit
             (let ((t (current-time)))
               (set-file-mtime-millis! cache (+ (* (time-second t) 1000)
                                                (quotient (time-nanosecond t) 1000000)))))
           bytes))))
;; Copy a cache entry to TO; #f when there is none.
(define (bld-cache-fetch! cache to)
  (guard (e (#t #f))
    (let ((bytes (bld-cache-read cache)))
      (and bytes (begin (bld-write-bytes! to bytes) #t)))))

;; Compile the runtime half under the runtime profile, reusing a cached fasl
;; when one matches. CACHE? is #f for a shaken core: its text is per-app, so a
;; hit is impossible and a store would only churn the cache.
;; Answers the cache path the fasl is keyed under, or #f when it is not cached —
;; the vfasl prefix built over it is cached under the same key (bld-base-vfasl!).
(define (bld-compile-runtime! src so cache?)
  (let* ((body (read-file-string src))
         (cache (and cache? (bld-runtime-cache-enabled?) (bld-runtime-cache-path body))))
    (if (and cache (bld-cache-fetch! cache so))
        (ei-mark! "runtime fasl (cached)")
        (begin
          (bld-prepend-prologue! src)
          (ei-mark! "kernel prologue + hash")
          (bld-chez-compile-params! bld-runtime-chez-params src so)
          (ei-mark! "compile runtime half")
          (when cache
            (guard (e (#t #f))          ; an unwritable cache must not fail the build
              (bld-mkdir-p (bld-runtime-cache-dir))
              (bld-cache-put! so cache)
              (bld-prune-runtime-cache!)))))
    cache))

;; --- how the boot image is encoded: --boot (jolt-lang/jolt#886) -------------
;; Three points on one curve, and the flag is ordered along it:
;;
;;   'fast    vfasl + LZ4   the default — the fastest start, the largest binary
;;   'small   vfasl + gzip  still an image, but a third smaller than a PLAIN boot
;;                          and still faster to start than one
;;   'plain   no vfasl      the fasl stream 0.8.4 produced (`--no-vfasl`)
;;
;; A vfasl boot is an image of the loaded heap, so it starts fast and takes room;
;; that cost is what jolt#886 hit, an iOS `--target tpb64l` build growing 7.6MB in
;; the binary and ~5MB in the IPA. But the cost turns out to be mostly the
;; CODEC's, not vfasl's. Measured over two apps and two machine types, binary
;; size and warm start against the plain boot as the baseline:
;;
;;   hello, host ta6le        plain 25,919,203/495ms  lz4 +5.5%/249ms  gzip -35.7%/429ms
;;   build-app, host ta6le    plain 26,062,746/502ms  lz4 +5.8%/250ms  gzip -35.5%/434ms
;;   hello, target tpb64l     plain 24,873,035        lz4 +5.8%        gzip -38.1%
;;
;; So for a jolt app 'small beats 'plain on BOTH axes and 'plain is a floor
;; nobody should want — which is why it stays available (a target that cannot
;; vfasl at all still needs it) but is not what the size-conscious build should
;; reach for. The ratios are a property of what is in the image, not of the
;; machine: the same three encodings over Chez's own boots, which carry no jolt
;; runtime, cost lz4 +37% and gain gzip only 3-4%, with gzip SLOWER than plain.
;; Anything user-facing has to say measure your own app, not quote one ratio.
;;
;; The mode is resolved once, in jolt.main (CLI flag > deps.edn > JOLT_BOOT /
;; JOLT_NO_VFASL > default) and passed down; nothing here re-reads the
;; environment, so there is one precedence rule rather than two.
(define bld-boot-mode
  (sa-make-process-parameter 'fast "a build takes over the process, and its compile workers read it"))

(define (bld-vfasl-disabled?) (eq? (bld-boot-mode) 'plain))

;; --- the boot image's LZ4 ceiling -------------------------------------------
;; A big enough compressed fasl entry cannot be read back by the Chez kernel when
;; the entry is LZ4. c/new-io.c's S_bytevector_uncompress returns the
;; decompressed length as `Sfixnum(r)` with `int r`, and Sfixnum is
;; `((ptr)(uptr)((x)*8))` — the multiply happens in the argument's own type, so
;; the product leaves 32 bits and the length check in c/fasl.c can never match.
;; The load then dies inside Sbuild_heap with "uncompressed size N ... is smaller
;; than expected size M", before a line of the binary's own code has run. The
;; gzip arm of the same function hands zlib a uLong and has no such ceiling.
;;
;; WHERE the line falls is undefined behaviour, and it is not the same on every
;; platform, because what the widening cast does with the top bit of an overflowed
;; `int` is the C compiler's business. Both of these are Chez 10.4.1
;; (test/chez/vfasl-ceiling-test.ss measures whichever one is in front of it):
;;
;;   sign-extended   a NEGATIVE length at 2^28    ceiling 2^28   ta6le, and the
;;                   platform in jolt-lang/jolt#886 — its -222298112 is exactly
;;                   314572800*8 wrapped to signed 32-bit and divided back by 8
;;   zero-extended   a length of 0 at 2^29        ceiling 2^29   tarm64osx
;;
;; 2^28 is therefore jolt's FLOOR, not a measurement of the machine: at or below
;; every ceiling seen, so nothing it leaves on LZ4 can fail to load. On a
;; zero-extending platform an image between 2^28 and 2^29 is re-encoded when it
;; did not have to be, which costs decompression speed and nothing else. That is
;; the direction to be wrong in, and it is why nothing user-facing quotes a size.
;;
;; It is 0.8.5's vfasl boot that can reach the ceiling at all. A plain boot is
;; one compressed entry per top-level form and its entries are kilobytes;
;; vfasl-convert-file combines each input boot file into ONE entry, so the app
;; half of a large program is a single image — jolt's own is 43MB, and a program
;; six times that size stops booting rather than merely booting slowly.
;;
;; jolt cannot fix the kernel it links against (an installed Chez is the user's),
;; so it keeps the image off the ceiling instead: measure the converted boot and
;; re-encode with gzip when an LZ4 entry is over. Only the oversized build pays
;; gzip's slower decompression, and it pays it in exchange for booting at all.
;;
;; A parameter rather than a constant for one reason: the fallback below is code
;; that runs only for images no gate can afford to build, and that is exactly the
;; code that rots. test/chez/vfasl-ceiling-test.ss lowers the ceiling and drives
;; the whole path against a boot it can build in a second. Nothing in a build
;; moves it.
(define bld-lz4-image-ceiling
  (sa-make-process-parameter (expt 2 28) "a build takes over the process, and its compile workers read it"))

;; The largest uncompressed size any LZ4 entry of the boot file PATH declares, or
;; 0 when it has none. #f when the bytes do not parse as the framing below, which
;; a caller reads as "leave this boot alone" — a Chez whose fasl layout moved is
;; not something to guess at.
;;
;; Framing, from ChezScheme s/strip.ss (read-entry) and c/fasl.c:
;;   header entry  0 <7 more header bytes> <uptr version> <uptr machine> ( … )
;;   object entry  <situation 35|36|37> <uptr size> <u8 codec> <u8 kind>
;;                 codec 45 gzip / 46 lz4: <uptr uncompressed-size> <payload>
;;                 codec 44 uncompressed:  <payload>
;;                 SIZE counts the codec and kind bytes and everything after.
;;   terminator    127
;; A boot holds several headers — the one emit-boot-header writes, then the one
;; each input boot carried — so a header is a thing to skip, not an end.
(define (bld-boot-max-lz4-entry path)
  (define (u8 p)
    (let ((b (get-u8 p)))
      (if (eof-object? b) (error 'bld-boot-max-lz4-entry "eof in boot file" path) b)))
  ;; -> (values value bytes-read), the shape the SIZE arithmetic needs
  (define (uptr p)
    (let loop ((k (u8 p)) (n 0) (c 1))
      (let ((n (+ (* n 128) (bitwise-and k #x7f))))
        (if (= 0 (bitwise-and k #x80))
            (values n c)
            (loop (u8 p) n (+ c 1))))))
  (define (skip-header! p)               ; the leading 0 is already consumed
    (let loop ((i 1)) (when (< i 8) (u8 p) (loop (+ i 1))))
    (uptr p)                             ; version
    (uptr p)                             ; machine type
    (u8 p)                               ; #\(
    (let loop () (unless (= (u8 p) 41) (loop))))          ; through #\)
  (define (skip! p n)
    (when (< n 0) (error 'bld-boot-max-lz4-entry "negative entry size" path))
    (set-port-position! p (+ (port-position p) n)))
  (guard (e (#t #f))
    (let ((p (open-file-input-port path)))
      (guard (e (#t (close-port p) (raise e)))
        (let loop ((biggest 0))
          (let ((b (get-u8 p)))
            (cond
              ((eof-object? b) (close-port p) biggest)
              ((= b 0) (skip-header! p) (loop biggest))          ; another header
              ((= b 127) (loop biggest))                         ; terminator
              ((or (= b 35) (= b 36) (= b 37))                   ; visit/revisit/both
               (let-values (((size size-bytes) (uptr p)))
                 (let ((codec (u8 p)))
                   (u8 p)                                        ; kind: fasl|vfasl
                   (cond
                     ((or (= codec 45) (= codec 46))
                      (let-values (((raw raw-bytes) (uptr p)))
                        (skip! p (- size 2 raw-bytes))
                        (loop (if (and (= codec 46) (> raw biggest)) raw biggest))))
                     ((= codec 44)
                      (skip! p (- size 2))
                      (loop biggest))
                     (else (error 'bld-boot-max-lz4-entry "unknown fasl codec" codec))))))
              (else (error 'bld-boot-max-lz4-entry "unknown fasl entry type" b)))))))))

;; Does BOOT hold an LZ4 entry the kernel could not read back? #f for a boot that
;; does not parse: the status quo already works for every image under the
;; ceiling, and re-encoding on a guess would be the riskier answer. It says so
;; out loud, though — a silent "could not check" is how this bug would come back
;; wearing the same unreadable Sbuild_heap death it wore the first time.
(define (bld-boot-over-lz4-ceiling? boot)
  (let ((biggest (bld-boot-max-lz4-entry boot)))
    (cond ((not biggest) (bld-note-unscannable-boot! boot) #f)
          (else (>= biggest (bld-lz4-image-ceiling))))))

;; "at or over" rather than a size: where the kernel actually gives out is
;; undefined behaviour and moves by platform (2^28 or 2^29 — see
;; bld-lz4-image-ceiling), so the number jolt acts on is its own floor, not a
;; property of the machine, and quoting it as one would be wrong.
(define (bld-note-wide-boot!)
  (display (string-append
             "jolt build: note — the boot image is at or over Chez's "
             "LZ4 fasl ceiling;\n"
             "  re-encoding it with gzip (slower to decompress, but it loads)\n")))

(define (bld-note-retry-wide!)
  (display (string-append
             "jolt build: note — the boot image could not be written as an LZ4 "
             "vfasl entry;\n  retrying with gzip\n")))

(define (bld-note-no-vfasl!)
  (display (string-append
             "jolt build: note — the boot could not be converted to a vfasl "
             "image;\n  keeping the plain boot (slower to start, same "
             "behaviour)\n")))

(define (bld-note-unscannable-boot! boot)
  (display (string-append
             "jolt build: note — could not read the fasl entry headers of "
             boot ";\n  leaving its codec alone. If a large binary dies in "
             "Sbuild_heap reporting an\n  \"uncompressed size\", this is the "
             "check that stopped covering it.\n")))

;; Convert BOOT to vfasl at VBOOT in this process, answering whether VBOOT is
;; usable. LZ4 first — it is the fast default and what every normal image wants —
;; then gzip if the image cleared the ceiling. The second arm also covers the
;; conversion FAILING outright, which is what an image whose COMPRESSED half
;; clears the ceiling does: $bytevector-compress reports its length through the
;; same overflowing Sfixnum, so the write end raises long before the read end
;; would have.
(define (bld-vfasl-convert! boot vboot)
  (or (bld-with-backend-gc
        (lambda ()
          (if (eq? (bld-boot-mode) 'small)
              (sa-vfasl-convert-file boot vboot 'wide)   ; asked for gzip; no ceiling to hit
              (if (and (sa-vfasl-convert-file boot vboot)
                       (not (bld-boot-over-lz4-ceiling? vboot)))
                  #t
                  (and (sa-vfasl-convert-file boot vboot 'wide)
                       (begin (bld-note-wide-boot!) #t))))))
      ;; both codecs failed (an image too big for the heap ceiling, a target that
      ;; cannot vfasl): the plain boot stands, and the user should know why the
      ;; binary starts slower and where the time went
      (begin (bld-note-no-vfasl!) #f)))

;; The conversion as a form for the fresh-Chez compile scripts, empty under
;; 'plain. 'small sets the codec in that process the way sa-vfasl-convert-file's
;; 'wide does in this one.
;;
;; GUARDED, and it removes a half-written VBOOT on the way out. Those scripts run
;; under bld-system, which turns a non-zero exit into a dead build — so an
;; unguarded conversion means a target that cannot vfasl, or an image too big to
;; write as one entry, takes the whole build down instead of degrading to the
;; plain boot the way the in-process path does. bld-vfasl-ensure! reads the
;; presence of VBOOT as the verdict.
(define (bld-vfasl-script-form boot vboot)
  (if (bld-vfasl-disabled?)
      ""
      (string-append
        (if (eq? (bld-boot-mode) 'small) "(compress-format 'gzip)\n" "")
        "(guard (e (#t (when (file-exists? " (ei-str-lit vboot) ")\n"
        "                (delete-file " (ei-str-lit vboot) "))))\n"
        "  (vfasl-convert-file " (ei-str-lit boot) " " (ei-str-lit vboot) " '()))\n")))

;; One conversion in a fresh Chez, guarded the same way, leaving VBOOT present
;; only if it worked. CODEC is 'wide for gzip, anything else for the default.
(define (bld-vfasl-run-convert! builddir boot vboot codec)
  (when (file-exists? vboot) (delete-file vboot))
  (let ((cs (string-append builddir "/vfasl-convert.ss")))
    (let ((p (open-output-file cs 'replace)))
      (put-string p
        (string-append
          "(import (chezscheme))\n"
          (if (bld-cross?) (string-append "(load " (ei-str-lit (bld-xpatch)) ")\n") "")
          (if (eq? codec 'wide) "(compress-format 'gzip)\n" "")
          "(guard (e (#t (when (file-exists? " (ei-str-lit vboot) ")\n"
          "                (delete-file " (ei-str-lit vboot) "))))\n"
          "  (vfasl-convert-file " (ei-str-lit boot) " " (ei-str-lit vboot) " '()))\n"))
      (close-port p))
    (bld-system (string-append bld-chez " --script '" cs "'"))))

;; The fresh-Chez counterpart of bld-vfasl-convert!, and the same contract:
;; answer whether VBOOT is usable, never raise for a boot that simply could not
;; be imaged. The paths that convert inside their compile script (build-with-cc,
;; build-shared, and so every cross build) have to convert there — $fasl-to-vfasl
;; lays an image out for one machine, and a cross build needs the xpatch's
;; constants — so by the time we get here the attempt has already been made and
;; this only has to grade it:
;;
;;   nothing produced   the script's conversion raised. Retry under gzip, which
;;                      is also the arm for an image whose COMPRESSED half
;;                      clears the ceiling. Still nothing: keep the plain boot.
;;   over the ceiling   re-encode with gzip, as bld-vfasl-convert! does.
;;   otherwise          the LZ4 image stands.
(define (bld-vfasl-ensure! builddir boot vboot)
  (cond
    ((not (file-exists? vboot))
     (bld-note-retry-wide!)
     (bld-vfasl-run-convert! builddir boot vboot 'wide)
     (cond ((file-exists? vboot) #t)
           (else (bld-note-no-vfasl!) #f)))
    ((bld-boot-over-lz4-ceiling? vboot)
     (bld-note-wide-boot!)
     (bld-vfasl-run-convert! builddir boot vboot 'wide)
     (cond ((file-exists? vboot) #t)
           (else (bld-note-no-vfasl!) #f)))
    (else #t)))

;; jolt's OWN boot (build-jolt.ss), whose conversion is not guarded: a jolt build
;; that cannot image its boot is a broken toolchain, not a user's app degrading,
;; so this raises rather than quietly shipping a plain boot.
(define (bld-vfasl-regzip! builddir boot vboot)
  (when (bld-boot-over-lz4-ceiling? vboot)
    (bld-note-wide-boot!)
    (bld-vfasl-run-convert! builddir boot vboot 'wide)
    (unless (file-exists? vboot)
      (error 'jolt-build "gzip re-encode of the boot image failed" vboot))))

;; --- app unit cache + parallel compile (#1059) --------------------------------
;; The app half is one compile unit per namespace (plus a prologue and the
;; launcher), each compiled — and converted to vfasl — on its own and cached on
;; its text. A rebuild after an edit recompiles the namespaces whose text changed;
;; everything else is a copy. Misses compile in parallel child processes of this
;; jolt: a 28MB app half compiled in 34.3s sequentially, 22.9s across 8 Chez
;; threads (allocation serializes), and 8.3s across 8 processes.
;;
;; The key is the unit's text plus everything else its fasl depends on: the Chez
;; compile parameters, the Chez version and machine, and the building jolt's
;; runtime fingerprint (a unit compiles against that runtime's macros and
;; primitives). Length + two independent 32-bit hashes, since a false hit is
;; silently wrong code. JOLT_BUILD_CACHE=0 turns it off; JOLT_BUILD_CACHE_DIR
;; moves it; JOLT_BUILD_JOBS caps the children (1 = compile in process).
(define (bld-build-cache-dir)
  (or (getenv "JOLT_BUILD_CACHE_DIR")
      (string-append (bld-cache-home) "/.jolt/build-cache")))
(define (bld-env-off? name)
  (let ((e (getenv name)))
    (and (string? e)
         (or (string=? e "0") (string-ci=? e "false") (string-ci=? e "no") (string-ci=? e "off")))))
(define (bld-build-cache-enabled?)
  ;; without a runtime fingerprint a key cannot tell two jolts apart
  (and (not (bld-env-off? "JOLT_BUILD_CACHE")) (aot-runtime-fingerprint) #t))

;; FNV-1a and a multiplicative hash with a different basis and multiplier, in one
;; pass; answered as hex text. Both multipliers stay under 2^24 so a product of a
;; 32-bit state is a fixnum on every 64-bit target.
(define (bld-text-key s)
  (let ((n (string-length s)))
    (let loop ((i 0) (h1 2166136261) (h2 1540483477))
      (if (fx=? i n)
          (string-append (number->string n 16) "-" (number->string h1 16) "-" (number->string h2 16))
          (let ((c (char->integer (string-ref s i))))
            (loop (fx+ i 1)
                  (fxlogand (fx* (fxlogxor h1 c) 16777619) #xFFFFFFFF)
                  (fxlogand (fx+ (fx* (fxlogxor h2 (fxsrl h2 15)) #x5bd1e9) c) #xFFFFFFFF)))))))

(define (bld-unit-key mode text)
  (bld-text-key
    (string-append (scheme-version) " " (sa-host-tag) " " (or (aot-runtime-fingerprint) "") "\n"
                   (bld-params-bindings (or (bld-mode-params mode) '()) "\n") "\n"
                   (bld-profile-tag) "\n"
                   text)))

;; so path -> cache key, for the vfasl step to find the unit's cached image
(define bld-unit-keys (make-hashtable string-hash string=?))
(define (bld-unit-cache-so key) (string-append (bld-build-cache-dir) "/" key ".so"))
(define (bld-unit-cache-vfasl key codec)
  (string-append (bld-build-cache-dir) "/" key "." (symbol->string codec) ".vfasl"))

(define (bld-cache-store! from to)
  (guard (e (#t #f))               ; an unwritable cache must not fail the build
    (bld-mkdir-p (bld-build-cache-dir))
    (bld-cache-put! from to)))

;; Keep the cache under a byte budget (JOLT_BUILD_CACHE_MB, default 2048), oldest
;; first. One entry accumulates per distinct unit text, so an app edited often
;; would otherwise grow it without bound.
(define (bld-prune-build-cache!)
  (guard (e (#t #f))
    (let* ((dir (bld-build-cache-dir))
           (limit (* 1024 1024 (or (let ((v (getenv "JOLT_BUILD_CACHE_MB"))) (and v (string->number v)))
                                   2048)))
           (fs (sort (lambda (a b) (> (cadr a) (cadr b)))
                     (map (lambda (f) (let ((p (string-append dir "/" f)))
                                        (list p (sa-file-mtime-ms p) (sa-file-size p))))
                          (filter (lambda (f) (exists (lambda (s) (bld-suffix? f s)) '(".so" ".vfasl" ".emit")))
                                  (directory-list dir))))))
      (let loop ((fs fs) (total 0))
        (unless (null? fs)
          (let ((t (+ total (caddr (car fs)))))
            (when (> t limit) (guard (e (#t #f)) (delete-file (car (car fs)))))
            (loop (cdr fs) t)))))))

;; The jolt binary this process is, or #f — then units compile in process. Only
;; a built jolt answers (loader.ss jolt-standalone-binary): under the dev
;; launcher the process is a plain Chez, and a worker argv handed to that would
;; not compile anything.
(define (bld-self-exe)
  (and jolt-standalone-binary (aot-self-exe)))

(define (bld-build-jobs)
  (let ((v (getenv "JOLT_BUILD_JOBS")))
    (let ((n (and v (string->number v))))
      (max 1 (if (and n (exact? n) (integer? n)) n (min 8 (jolt-available-processors)))))))

;; A worker job: #(src so vso-or-#f mode codec). The worker compiles SRC to SO
;; under MODE's parameters and, given VSO, converts SO to a vfasl image there.
;; The parent takes an output that exists as a finished one, so each is written
;; under a temp name and renamed into place only once complete: a child that
;; raises, runs out of heap or is killed part way leaves nothing, and the parent
;; compiles that unit again in process, where a failure reports itself.
(define (bld-run-job! job)
  (let ((src (vector-ref job 0)) (so (vector-ref job 1)) (vso (vector-ref job 2))
        (mode (vector-ref job 3)) (codec (vector-ref job 4)))
    (let ((so-part (string-append so ".part")))
      (parameterize ((bld-block-profile (vector-ref job 5)))
        (bld-chez-compile-file mode src so-part))
      (rename-file so-part so))
    (when vso
      (let ((vso-part (string-append vso ".part")))
        (when (sa-vfasl-convert-object-file so vso-part codec)
          (rename-file vso-part vso))))))

;; Entry for a child: run every job in MANIFEST (a file of `write`n job vectors).
;; The closing line lands in the child's log: a parent that falls back to
;; compiling in process looks the same from outside, so a gate needs the
;; worker's own word that it ran.
(define (bld-compile-worker manifest)
  (let ((ip (open-input-file manifest)))
    (let loop ((n 0))
      (let ((job (read ip)))
        (if (eof-object? job)
            (printf "jolt-build-worker: ~a units\n" n)
            (begin
              (parameterize ((current-output-port (open-output-string)))   ; compile-file's "compiling …"
                (bld-run-job! job))
              (loop (+ n 1))))))
    (close-port ip)))

;; Split JOBS (with sizes) into N bins, largest first into the lightest bin.
(define (bld-bin-jobs jobs n)
  (let ((bins (make-vector n '())) (loads (make-vector n 0)))
    (for-each
      (lambda (j)
        (let ((i (let find ((k 0) (best 0))
                   (if (fx=? k n) best
                       (find (fx+ k 1) (if (< (vector-ref loads k) (vector-ref loads best)) k best))))))
          (vector-set! bins i (cons (car j) (vector-ref bins i)))
          (vector-set! loads i (+ (vector-ref loads i) (cdr j)))))
      (sort (lambda (a b) (> (cdr a) (cdr b))) jobs))
    (filter pair? (map reverse (vector->list bins)))))

;; Run JOBS ((job . size) …) across child processes of EXE, at most N at once.
;; Answers nothing: the caller reads the outputs, and anything a child did not
;; produce compiles again in process, where a failure raises with its real
;; message.
(define (bld-run-jobs-parallel! builddir exe jobs n)
  (let ((procs
          (let loop ((bs (bld-bin-jobs jobs n)) (i 0) (acc '()))
            (if (null? bs) (reverse acc)
                (let ((mf (string-append builddir "/jobs-" (number->string i) ".edn")))
                  (let ((op (open-output-file mf 'replace)))
                    (for-each (lambda (j) (write j op) (newline op)) (car bs))
                    (close-port op))
                  ;; a child that cannot start leaves its units to the parent
                  (loop (cdr bs) (+ i 1)
                        (cons (jolt-spawn-worker (list exe "--build-worker" mf)
                                                 (string-append mf ".log"))
                              acc)))))))
    (for-each (lambda (p) (when p (jolt-wait-worker p))) procs)))

;; Compile the app units (src so kind) under MODE, from the cache where it can.
;; VFASL? also converts each compiled miss while its child has it (the split vfasl
;; step then finds every unit's image cached).
(define (bld-compile-app-units! builddir mode units vfasl?)
  (let* ((cache? (bld-build-cache-enabled?))
         (codec (bld-vfasl-codec))
         (keyed (map (lambda (u) (let ((text (read-file-string (car u))))
                                   (list u (bld-unit-key mode text) (string-length text))))
                     units))
         (misses (filter (lambda (k) (not (and cache? (bld-cache-fetch! (bld-unit-cache-so (cadr k))
                                                                         (cadr (car k))))))
                         keyed)))
    (for-each (lambda (k) (hashtable-set! bld-unit-keys (cadr (car k)) (cadr k))) keyed)
    ;; an image left in the build dir by an earlier build is not this build's:
    ;; the vfasl step takes one found there as a worker's output
    (for-each (lambda (u) (let ((vso (string-append (cadr u) ".vfasl")))
                            (when (file-exists? vso) (delete-file vso))))
              units)
    ;; misses: in children when there is enough to share out, else here
    (let ((exe (and (pair? misses) (pair? (cdr misses)) (> (bld-build-jobs) 1) (bld-self-exe)))
          (job (lambda (k) (let ((u (car k)))
                             (vector (car u) (cadr u)
                                     (and vfasl? (string-append (cadr u) ".vfasl"))
                                     mode codec (bld-block-profile))))))
      (when exe
        (for-each (lambda (k) (let ((so (cadr (car k)))) (when (file-exists? so) (delete-file so))))
                  misses)
        (bld-run-jobs-parallel! builddir exe
                                (map (lambda (k) (cons (job k) (caddr k))) misses)
                                (min (bld-build-jobs) (length misses))))
      (for-each
        (lambda (k)
          (let ((u (car k)))
            (unless (and exe (file-exists? (cadr u)))
              (bld-chez-compile-file mode (car u) (cadr u)))
            (when cache?
              (bld-cache-store! (cadr u) (bld-unit-cache-so (cadr k)))
              (let ((vso (string-append (cadr u) ".vfasl")))
                (when (and vfasl? exe (file-exists? vso))
                  (bld-cache-store! vso (bld-unit-cache-vfasl (cadr k) codec)))))))
        misses))
    (when cache? (bld-prune-build-cache!))
    (ei-mark! (string-append "compile app units (" (number->string (length misses)) "/"
                             (number->string (length keyed)) " compiled)"))))

;; --- split vfasl conversion (#1059) ------------------------------------------
;; Converting the whole boot every build re-imaged ~40MB of Chez + runtime that
;; does not change between builds, and a whole-boot conversion is superlinear in
;; the image: a 28MB app half took 40s in the build process (17.5s in a fresh
;; Chez, 19.7GB allocated). A boot file is its inputs concatenated, and a vfasl
;; entry loads on its own, so the prefix is converted once (keyed on the runtime
;; fasl's cache key, the base boots and the codec) and each app unit is
;; converted by itself.
(define (bld-vfasl-codec) (if (eq? (bld-boot-mode) 'small) 'wide 'default))

;; The Chez boot files the prefix image is built over, by content: the runtime
;; fasl's key names the Chez version, but a vfasl image is laid out for the exact
;; kernel, and a patched Chez can keep its version string.
(define (bld-files-key paths)
  (let loop ((ps paths) (h1 2166136261) (h2 1540483477) (n 0))
    (if (null? ps)
        (string-append (number->string n 16) "-" (number->string h1 16) "-" (number->string h2 16))
        (let* ((bs (read-file-bytes (car ps))) (len (bytevector-length bs)))
          (let inner ((i 0) (h1 h1) (h2 h2))
            (if (fx=? i len)
                (loop (cdr ps) h1 h2 (+ n len))
                (let ((c (bytevector-u8-ref bs i)))
                  (inner (fx+ i 1)
                         (fxlogand (fx* (fxlogxor h1 c) 16777619) #xFFFFFFFF)
                         (fxlogand (fx+ (fx* (fxlogxor h2 (fxsrl h2 15)) #x5bd1e9) c) #xFFFFFFFF)))))))))

;; The cached prefix image for BASE-BOOTS + the runtime unit, or #f. RT-KEY is
;; the runtime fasl's cache path (#f for a shaken runtime: converted, not kept).
(define (bld-base-vfasl! builddir base-boots rt-so rt-key petite-only?)
  (let* ((cache (and rt-key
                     (string-append rt-key "." (bld-files-key base-boots) "."
                                    (symbol->string (bld-vfasl-codec))
                                    ;; petite-only images are built from the
                                    ;; stripped runtime (bld-strip-runtime-units)
                                    (if petite-only? ".petite-stripped" "") ".vfasl")))
         (out (string-append builddir "/base.vfasl")))
    (if (and cache (bld-cache-fetch! cache out))
        (begin (ei-mark! "runtime vfasl (cached)") out)
        (let ((base-boot (string-append builddir "/base.boot")))
          (sa-make-boot-file base-boot (append base-boots (list rt-so)))
          (and (bld-with-backend-gc
                 (lambda () (sa-vfasl-convert-file base-boot out (bld-vfasl-codec))))
               (begin
                 (ei-mark! "runtime vfasl-convert")
                 (when cache
                   (guard (e (#t #f))
                     (bld-cache-put! out cache)
                     (bld-prune-runtime-cache!)))
                 out))))))

;; Convert one compiled app unit SO to VSO; #t when it worked. A unit whose image
;; is cached (or that a compile child already converted) is not converted again.
(define (bld-vfasl-unit! so vso)
  (let* ((key (hashtable-ref bld-unit-keys so #f))
         (cache (and key (bld-build-cache-enabled?) (bld-unit-cache-vfasl key (bld-vfasl-codec)))))
    (cond
      ((and cache (bld-cache-fetch! cache vso)) #t)
      ((file-exists? vso) #t)
      ((bld-with-backend-gc (lambda () (sa-vfasl-convert-object-file so vso (bld-vfasl-codec))))
       (when cache (bld-cache-store! vso cache))
       #t)
      (else #f))))

(define (bld-concat-files! out paths)
  (let ((op (open-file-output-port out (file-options no-fail) (buffer-mode block))))
    (for-each (lambda (p) (put-bytevector op (read-file-bytes p))) paths)
    (close-port op)))

;; Build VBOOT from the prefix image and each app unit's image; #t on success.
;; #f (nothing usable written) sends the caller to the whole-boot conversion:
;; a unit that will not convert, or a result over the LZ4 ceiling, which that
;; path knows how to re-encode.
(define (bld-vfasl-split! builddir base-boots units rt-key petite-only? vboot)
  (let ((rt (find (lambda (u) (memq (caddr u) '(runtime runtime-shaken))) units))
        (apps (filter (lambda (u) (not (memq (caddr u) '(runtime runtime-shaken)))) units)))
    (and rt
         (let ((base (bld-base-vfasl! builddir base-boots (cadr rt) rt-key petite-only?)))
           (and base
                (let loop ((us apps) (acc '()))
                  (if (null? us)
                      (begin
                        (bld-concat-files! vboot (cons base (reverse acc)))
                        (if (and (not (eq? (bld-boot-mode) 'small))
                                 (bld-boot-over-lz4-ceiling? vboot))
                            (begin (delete-file vboot) #f)
                            #t))
                      (let ((vso (string-append (cadr (car us)) ".vfasl")))
                        (and (bld-vfasl-unit! (cadr (car us)) vso)
                             (loop (cdr us) (cons vso acc)))))))))))

;; A binary booted from petite has no compiler, so nothing in it can expand
;; Scheme code, and the runtime half's compile-time information -- its macros'
;; transformers and expander data -- is dead weight: 3.3MB of a closed-world
;; app's runtime heap. Answer UNITS with each runtime unit's fasl replaced by a
;; stripped copy beside it (the original stays, it is the cached one); a unit
;; that will not strip ships as it was.
;; Not for --profile-gen: the strip takes the profile information with it, and
;; the runtime's block counters with that.
(define (bld-strip-runtime-units units)
  (map (lambda (u)
         (if (and (memq (caddr u) '(runtime runtime-shaken)) (not (bld-profile-gen?)))
             (let ((out (bld-stripped-so-path (cadr u))))
               (if (sa-strip-compile-time-info! (cadr u) out)
                   (list (car u) out (caddr u))
                   u))
             u))
       units))

;; units: a list of (src so kind) compiled in order and loaded into the boot in
;; that order, so the runtime half's defines precede the app half's reads.
;;   'whole   — one unsplit flat file: kernel prologue + baked fingerprint, no cache
;;   'runtime — the app-independent half: same, plus the fasl cache
;;   'runtime-shaken — the same half with a tree-shaken core: per-app, no cache
;;   'app     — the app half: compiled plain. It needs no kernel prologue (its
;;              defines are jv$-munged and so cannot shadow a Chez name) and no
;;              fingerprint (the runtime unit carries the one that identifies it).
(define (build-self-contained entry-ns out-path mode builddir units boot native-link petite-only?)
  (display (string-append "jolt build: compiling " entry-ns " (" mode " mode, self-contained)\n"))
  (let ((boot (bld-self-contained-boot! mode builddir units boot petite-only?)))
    ;; The stub is the native launcher the boot is appended to. With no :static
    ;; natives it's the prebuilt one bundled in jolt (no cc needed); with :static
    ;; natives it's re-linked here from the bundled kernel + launcher source so the
    ;; archives are baked in and their symbols resolve in the running binary.
    (bld-clear-output! out-path)
    (if (> (string-length native-link) 0)
        (bld-relink-stub builddir native-link out-path)
        (jolt-spill-embedded! (if (bld-link-mir?) "stub/launcher-jit" "stub/launcher") out-path))
    ;; link: stub bytes ++ [optional lazy blob ++ JOLTLAZY] ++ boot ++ JOLTBOOT
    (when (and (bld-app-blob-path) (file-exists? (bld-app-blob-path)))
      (jolt-append-lazy-blob-file! out-path (bld-app-blob-path)))
    (jolt-append-payload-file! out-path boot)
    (jolt-chmod-755 out-path)
    (ei-mark! "stub + payload link")
    (display (string-append "jolt build: wrote " out-path "\n"))
    (when bld-osx?
      (display (string-append
                 "jolt build: note — on macOS this binary is unsigned; to share it,\n"
                 "  `xattr -d com.apple.quarantine " out-path "` on the target, or sign it.\n")))))

;; --signable from a self-contained jolt (jolt#1255): the same in-process compile
;; as build-self-contained, but the boot goes into the executable as a C array
;; linked against the kernel this jolt carries — the link build-with-cc performs,
;; with the bundled scheme.h, libkernel.a and lz4/zlib archives standing in for a
;; Chez install. The result is structurally complete, so a strict signature check
;; accepts it, and the only tool it needs is the system C compiler.
(define (build-self-contained-cc entry-ns out-path mode builddir units boot boot-h main-c native-link petite-only?)
  (display (string-append "jolt build: compiling " entry-ns " (" mode " mode, embedded kernel, cc-linked)\n"))
  (let ((boot (bld-self-contained-boot! mode builddir units boot petite-only?))
        (lk (string-append builddir "/libkernel.a"))
        (archives (bld-spill-bundled-archives builddir)))
    (jolt-spill-embedded! "csv/scheme.h" (string-append builddir "/scheme.h"))
    (jolt-spill-embedded! "csv/libkernel.a" lk)
    (bld-write-boot-header! boot boot-h)
    (when (and (bld-app-blob-path) (file-exists? (bld-app-blob-path)))
      (bld-write-app-blob-header! (bld-app-blob-path) (string-append builddir "/app_blob_data.h")))
    (ei-mark! "boot C array")
    (bld-write-exe-main! main-c)
    (bld-clear-output! out-path)
    ;; bld-link-executable: the spilled kernel is not PIC (see bld-relink-stub).
    (parameterize ((bld-bundled-archives archives))
      (bld-link-executable (bld-cc)
        (lambda (extra)
          (string-append
            (bld-cc) " -O2 " (if (> (string-length native-link) 0) (bld-export-symbols-flag) "") extra
            "-I'" builddir "' '" main-c "' '" lk "' "
            "-o '" out-path "' " native-link " " (bld-link-libs)))
        (string-append builddir "/link.log")))
    (ei-mark! "cc link")
    (display (string-append "jolt build: wrote " out-path "\n"))))

;; Write BOOT into header H as `const unsigned char jolt_boot[]` + `unsigned int
;; jolt_boot_len` — what xxd -i plus the symbol rename produce for build-with-cc,
;; without needing xxd on a machine that has nothing but a C compiler.
(define bld-hex-bytes
  (let ((v (make-vector 256)))
    (do ((i 0 (fx+ i 1))) ((fx= i 256) v)
      (vector-set! v i (string-append "0x" (if (fx< i 16) "0" "")
                                      (number->string i 16) ",")))))
(define (bld-write-boot-header! boot h)
  (let* ((bv (read-file-bytes boot))
         (n (bytevector-length bv))
         (p (open-output-file h 'replace)))
    (put-string p "const unsigned char jolt_boot[] = {\n")
    (do ((i 0 (fx+ i 1))) ((fx= i n))
      (put-string p (vector-ref bld-hex-bytes (bytevector-u8-ref bv i)))
      (when (fx= (fxand i 15) 15) (put-char p #\newline)))
    (put-string p (string-append "\n};\nunsigned int jolt_boot_len = " (number->string n) ";\n"))
    (close-port p)))

;; The cc-linked executable's main: boot the C-array image and start it. Writes
;; the headers it includes beside it.
(define (bld-write-exe-main! main-c)
  (let ((has-blob? (and (bld-app-blob-path) (file-exists? (bld-app-blob-path))))
        (mc (open-output-file main-c 'replace)))
    (put-string mc
      (string-append
        "#include \"scheme.h\"\n#include \"jolt_exe.h\"\n#include \"boot_data.h\"\n"
        (if has-blob? "#include \"app_blob_data.h\"\n" "")
        (bld-boot-prefetch-defn)
        (if has-blob?
            "static void jolt_app_exe_init(void) {\n  jolt_exe_init();\n  Sforeign_symbol(\"jolt_app_blob\", (void *)jolt_app_blob);\n  Sforeign_symbol(\"jolt_app_blob_len\", (void *)&jolt_app_blob_len);\n}\n"
            "")
        "int main(int argc, char *argv[]) {\n"
        (bld-boot-prefetch-call)
        "  Sscheme_init(0);\n"
        "  Sregister_boot_file_bytes(\"jolt\", (void *)jolt_boot, jolt_boot_len);\n"
        (if has-blob?
            "  Sbuild_heap(0, jolt_app_exe_init);\n"
            "  Sbuild_heap(0, jolt_exe_init);\n")
        "  int status = Sscheme_start(argc, (const char **)argv);\n"
        "  jolt_exe_end(status);\n}\n"))
    (close-port mc))
  (bld-write-stub-headers! (path-parent main-c) bld-exe-headers))

;; Compile UNITS and make the app's boot IN THIS PROCESS from the Chez boots this
;; jolt carries, answering the boot to embed (the vfasl image when conversion
;; succeeded, else BOOT). Shared by the appended-stub link (build-self-contained)
;; and the cc link of a --signable build (build-self-contained-cc).
(define (bld-self-contained-boot! mode builddir units boot petite-only?)
  (let ((petite (string-append builddir "/petite.boot"))
        (scheme (string-append builddir "/scheme.boot"))
        (rt-key #f))
    (jolt-spill-embedded! "csv/petite.boot" petite)
    (unless petite-only? (jolt-spill-embedded! "csv/scheme.boot" scheme))
    (for-each
      (lambda (u)
        (let ((src (car u)) (so (cadr u)) (kind (caddr u)))
          (case kind
            ((runtime) (set! rt-key (bld-compile-runtime! src so #t)))
            ((runtime-shaken) (bld-compile-runtime! src so #f))
            ((app) #f)                  ; together, below
            (else
             (bld-prepend-prologue! src)
             (ei-mark! "kernel prologue + hash")
             (bld-chez-compile-file mode src so)
             (ei-mark! "Chez compile-file")))))
      units)
    (let* ((vfasl? (not (or (bld-cross?) (bld-vfasl-disabled?))))
           (lazy-ents (bld-lazy-unit-entries))
           (lazy-units (map (lambda (lu) (list (cadr lu) (caddr lu) 'lazy-app)) lazy-ents))
           (finalize! (bld-finalize-blob!))
           (app-units (filter (lambda (u) (eq? (caddr u) 'app)) units)))
      (when (pair? app-units)
        (bld-compile-app-units! builddir mode app-units vfasl?))
      (when (pair? lazy-units)
        (bld-compile-app-units! builddir mode lazy-units #f))
      (when finalize!
        (finalize!)))
    (when petite-only? (set! units (bld-strip-runtime-units units)))
    ;; A compiler-dropped binary (no runtime eval) boots from petite alone —
    ;; scheme.boot is the Chez compiler, ~5 MB of heap and ~1 MB of binary it
    ;; would never call. Chez's interpreter (petite) can't create a
    ;; foreign-procedure at runtime, but every defcfn in the image was
    ;; AOT-compiled, so the FFI is unaffected.
    ;; The unit fasls go in after the Chez boots, in the order they were compiled.
    (sa-make-boot-file boot
      (append (list petite)
              (if petite-only? '() (list scheme))
              (map cadr units)))
    (ei-mark! "make-boot-file")
    ;; vfasl: the same win jolt's own boot gets (build-jolt.ss) — the kernel loads
    ;; a prebuilt image straight into the static generation instead of walking a
    ;; fasl stream and allocating, and Sbuild_heap's Scompact_heap then has far
    ;; less to compact. Best effort: sa-vfasl-convert-file answers #f rather than
    ;; raising, and the plain boot that is already on disk stays the payload.
    ;;
    ;; NOT when cross-compiling. Unlike build-with-cc and build-shared, which run
    ;; their conversion inside the fresh-Chez compile script and so inherit the
    ;; xpatch's retargeted constants, this one runs in THIS process — the host's.
    ;; $fasl-to-vfasl lays the image out for a specific machine, so converting a
    ;; target's boot with host constants would produce a broken binary. A cross
    ;; build keeps the plain boot.
    ;; Split first: the runtime prefix (petite + scheme + runtime fasl) converts
    ;; once per runtime and is cached, and only the app's own units convert per
    ;; build. The whole-boot conversion stays as the fallback for anything the
    ;; split cannot do (a shaken runtime is per-app but still splits; an image
    ;; over the LZ4 ceiling goes back through the whole-boot path, which
    ;; re-encodes it).
    (unless (or (bld-cross?) (bld-vfasl-disabled?))
      (let ((vboot (string-append boot ".vfasl")))
        (cond
          ((bld-vfasl-split! builddir
                             (append (list petite) (if petite-only? '() (list scheme)))
                             units rt-key petite-only? vboot)
           (set! boot vboot)
           (ei-mark! "vfasl-convert (split)"))
          ((bld-vfasl-convert! boot vboot)
           (set! boot vboot)
           (ei-mark! "vfasl-convert")))))
    boot))

;; Spill whichever bundled compression archives this binary carries into
;; BUILDDIR, and answer them as bld-bundled-archives expects. Empty for a jolt
;; built against a Chez that had none — bld-compression-lib then falls back and
;; warns, exactly as it would on the dev machine.
(define (bld-spill-bundled-archives builddir)
  (fold-left
    (lambda (acc lib)
      (let ((name (string-append "lib" lib ".a")))
        (if (jolt-embedded-bytes (string-append "csv/" name))
            (let ((path (string-append builddir "/" name)))
              (jolt-spill-embedded! (string-append "csv/" name) path)
              (cons (cons lib path) acc))
            acc)))
    '() '("lz4" "z")))

;; Re-link the launcher stub with the app's static native archives baked in, to
;; OUT-PATH. The self-contained jolt bundles the Chez kernel (libkernel.a),
;; header, and launcher source; spill them and drive the system cc — the same link
;; build-jolt.ss ran once at jolt-build time, plus the force-load archive flags
;; (native-link) and, on Linux, -rdynamic so the baked-in symbols stay dlsym-
;; visible for (load-shared-object #f) + foreign-procedure at startup.
(define (bld-relink-stub builddir native-link out-path)
  (let* ((h  (string-append builddir "/scheme.h"))
         (lk (string-append builddir "/libkernel.a"))
         (lc (string-append builddir "/launcher.c"))
         ;; The bundled lz4/zlib archives, spilled like the kernel: this link runs
         ;; on a machine with no Chez install, so bld-static-archive has nowhere
         ;; to look and the app would otherwise take whatever lz4 and zlib the
         ;; machine happens to have — runtime dependencies the appended-stub path
         ;; (the other 99% of builds) does not have, on a binary the user is
         ;; about to ship. An archive is absent only when the jolt running this
         ;; was itself built against a Chez that had none; then the link falls
         ;; back to -l as it always did.
         (archives (bld-spill-bundled-archives builddir)))
    (jolt-spill-embedded! "csv/scheme.h" h)
    (jolt-spill-embedded! "csv/libkernel.a" lk)
    (jolt-spill-embedded! "stub/launcher.c" lc)
    (bld-write-stub-headers! builddir bld-exe-headers)
    (display "jolt build: relinking launcher stub with static native libraries\n")
    (parameterize ((bld-bundled-archives archives))
      ;; bld-link-executable, not bld-system: the kernel spilled just above is
      ;; the one archive in this link jolt built itself, and it is not PIC.
      ;; (bld-cc), as build-with-cc and the static preload link with: JOLT_CC
      ;; names the compiler the kernel was built with (#788)
      (bld-link-executable (bld-cc)
        (lambda (extra)
          (string-append
            (bld-cc) " -O2 " (bld-export-symbols-flag) extra
            "-I'" builddir "' '" lc "' '" lk "' -o '" out-path "' "
            native-link " " (bld-link-libs)))
        (string-append builddir "/relink.log")))))

;; --- boot-image prefetch (cold start) ---------------------------------------
;; A binary that embeds its boot as a C array hands Chez a pointer into .data — a
;; private, file-backed mapping the kernel demand-pages 4KB at a time as
;; Sbuild_heap walks it — and nothing tells the kernel that the whole multi-MB
;; range is about to be read in order. A cold jolt run reads 19.1MB of its 27.8MB
;; binary before it prints anything, nearly all of it this boot. MADV_WILLNEED
;; over the range, issued BEFORE Sscheme_init, lets that read overlap kernel init
;; and the runtime image's top levels instead of being scheduled fault by fault
;; behind them.
;;
;; It is a hint, and it buys nothing measurable on storage that is already
;; bandwidth-bound — the A/B is in the commit that added this. What it targets is
;; the opposite regime, a page-in bound by latency rather than throughput.
;; Advisory in every sense: nothing checks the result, no platform has to
;; implement it, and a failure costs the speedup and nothing else. Shared by the
;; three C-array boot sites — jolt's own main (build-jolt.ss), `jolt build`'s cc
;; executable, and --library. The appended-boot stub reads its boot through an fd
;; rather than a mapping and carries the fadvise-shaped equivalent itself
;; (stub/launcher.c).
(define (bld-boot-prefetch-defn)
  (string-append
    "#include <stddef.h>\n"
    "#if defined(__linux__) || defined(__APPLE__)\n"
    "#include <stdint.h>\n"
    "#include <sys/mman.h>\n"
    "#include <unistd.h>\n"
    "static void jolt_prefetch_boot(const void *p, size_t n) {\n"
    "  long pagesize = sysconf(_SC_PAGESIZE);\n"
    "  uintptr_t start, base;\n"
    "  if (pagesize <= 0 || n == 0) return;\n"
    "  /* madvise wants a page boundary; the array rarely starts on one. */\n"
    "  start = (uintptr_t)p;\n"
    "  base = start & ~(uintptr_t)(pagesize - 1);\n"
    "  madvise((void *)base, n + (size_t)(start - base), MADV_WILLNEED);\n"
    "}\n"
    "#else\n"
    "static void jolt_prefetch_boot(const void *p, size_t n) { (void)p; (void)n; }\n"
    "#endif\n"))

;; The call: the first statement of main / jolt_library_init, so the readahead is
;; already in flight for everything that follows it.
(define (bld-boot-prefetch-call)
  "  jolt_prefetch_boot(jolt_boot, (size_t)jolt_boot_len);\n")

;; Compile any lazy units in a fresh Chez (for build-with-cc / build-shared),
;; then pack app_lazy.blob and rewrite app-post.ss with the exact blob index.
;; Returns (values visit-forms compile-units): when lazy units were compiled
;; alongside runtime.ss (so runtime.ss's define-syntax macros such as
;; image-fn-form-src and jolt-kw-get-site/i are in scope), native builds visit
;; runtime.so in compile.ss instead of compiling runtime.ss a second time.
(define (bld-cc-prepare-lazy-blob! builddir mode units)
  (let ((finalize! (bld-finalize-blob!))
        (lazy-ents (bld-lazy-unit-entries)))
    (if (not finalize!)
        (values "" units)
        (let* ((rt-units (filter (lambda (u) (memq (caddr u) '(runtime runtime-shaken))) units))
               (rest-units (remp (lambda (u) (memq (caddr u) '(runtime runtime-shaken))) units)))
          (when (pair? lazy-ents)
            (let ((lcs (string-append builddir "/compile-lazy.ss"))
                  (lazy-units (map (lambda (lu) (list (cadr lu) (caddr lu) 'app)) lazy-ents)))
              (let ((p (open-output-file lcs 'replace)))
                (put-string p
                  (string-append
                    "(import (chezscheme))\n"
                    (bld-cross-compile-prelude)
                    (bld-units-compile-forms (append rt-units lazy-units) mode)))
                (close-port p))
              (bld-system (string-append bld-chez " --script '" lcs "'"))))
          (finalize!)
          (when (and (bld-app-blob-path) (file-exists? (bld-app-blob-path)))
            (bld-write-app-blob-header! (bld-app-blob-path)
                                        (string-append builddir "/app_blob_data.h")))
          (if (and (pair? lazy-ents) (pair? rt-units) (not (bld-target)))
              (values (apply string-append
                             (map (lambda (u) (string-append "(visit " (ei-str-lit (cadr u)) ")\n"))
                                  rt-units))
                      rest-units)
              (values "" units))))))

;; --- legacy cc link (dev bin/jolt): fresh Chez compile + boot header + cc ------------
(define (build-with-cc entry-ns out-path mode builddir units boot boot-h main-c native-link petite-only?)
  (display (string-append "jolt build: compiling " entry-ns " (" mode " mode)\n"))
  (let-values (((rt-visit compile-units) (bld-cc-prepare-lazy-blob! builddir mode units)))
  (let ((cs (string-append builddir "/compile.ss")))
    (let ((p (open-output-file cs 'replace)))
      (put-string p
        (string-append
          "(import (chezscheme))\n"
          ;; cross: the xpatch retargets compile-file / make-boot-file to the
          ;; target machine (ChezScheme/BUILDING, "CROSS COMPILING SCHEME
          ;; PROGRAMS"); the boots below come from the target pack.
          (bld-cross-compile-prelude)
          rt-visit
          ;; each unit under its own parameters (see build-self-contained): the
          ;; runtime half without inspector information, the app half under the
          ;; mode's row. No kernel prologue here — a fresh Chez has nothing of
          ;; jolt's in its interaction environment to shadow a kernel name.
          (bld-units-compile-forms compile-units mode)
          ;; no compiler, no use for the runtime's compile-time information
          ;; (bld-strip-runtime-units)
          (if petite-only? (bld-units-strip-forms units) "")
          ;; petite-only boot when the compiler image was dropped (see
          ;; build-self-contained). The unit fasls follow the Chez boots in the
          ;; order they were compiled.
          "(make-boot-file " (ei-str-lit boot) " '()\n  "
          (ei-str-lit (string-append (bld-csv-dir) "/petite.boot")) "\n"
          (if petite-only?
              ""
              (string-append "  " (ei-str-lit (string-append (bld-csv-dir) "/scheme.boot")) "\n"))
          (bld-units-so-args (if petite-only? (bld-units-stripped units) units)) ")\n"
          ;; vfasl, in THIS script so a cross build gets the xpatch's retargeted
          ;; constants the way make-boot-file above does — see build-jolt.ss.
          ;; --boot decides the codec, or omits the conversion (jolt#886).
          (bld-vfasl-script-form boot (string-append boot ".vfasl"))))
      (close-port p))
    (bld-system (string-append bld-chez " --script '" cs "'"))))
  ;; the converted boot is what gets embedded
  ;; …and only switch to it if one actually exists: bld-vfasl-ensure! answers #f
  ;; for a target that could not be imaged at all, and the plain boot is then
  ;; what gets embedded.
  (unless (bld-vfasl-disabled?)
    (when (bld-vfasl-ensure! builddir boot (string-append boot ".vfasl"))
      (set! boot (string-append boot ".vfasl"))))
  (bld-write-boot-header! boot boot-h)
  (bld-write-exe-main! main-c)
  ;; -rdynamic (Linux) exports the executable's symbols into the dynamic table so
  ;; a statically-linked native lib's symbols resolve via (load-shared-object #f)
  ;; at startup. macOS keeps unstripped executable symbols dlsym-visible already.
  (bld-clear-output! out-path)
  ;; This link folds in the libkernel.a of whatever Chez it found, which a stock
  ;; ./configure builds without -fPIC — hence the same -no-pie fallback the
  ;; relink takes (bld-link-executable).
  (bld-link-executable (bld-cc)
    (lambda (extra)
      (string-append
        (bld-cc) " " (bld-arch-flag) " -O2 " (if (> (string-length native-link) 0) (bld-export-symbols-flag) "") extra
        "-I'" (bld-csv-dir) "' '" main-c "' '" (bld-csv-dir) "/libkernel.a' "
        "-o '" out-path "' " native-link " " (bld-link-libs)))
    (string-append builddir "/link.log"))
  (display (string-append "jolt build: wrote " out-path "\n")))

;; --- shared-library link (jolt build --library) -----------------------------
;; The cc path adapted to emit a shared object instead of an executable: the same
;; compile-file + make-boot-file + boot header, but a library.c stub
;; (jolt_library_init / jolt_lookup / jolt_library_release_thread /
;; jolt_library_shutdown instead of main) and
;; a -shared/-dynamiclib link. Only the cc path supports libraries today — the
;; self-contained append-to-prebuilt-stub path would need a library stub variant
;; baked into the distributed jolt (a follow-up).
;; last path segment of p (after the final '/'), for a dylib's -install_name.
(define (bld-basename p)
  (let loop ((i (fx- (string-length p) 1)))
    (cond ((fx<? i 0) p)
          ((char=? (string-ref p i) #\/) (substring p (fx+ i 1) (string-length p)))
          (else (loop (fx- i 1))))))

;; Write the named host/chez/stub headers into DIR, beside a generated or spilled
;; C file that #includes them. bld-source-string reads the binary's embedded copy
;; (build-jolt.ss registers each) and falls back to the checkout on disk.
(define (bld-write-stub-headers! dir names)
  (for-each
    (lambda (name)
      (let ((p (open-output-file (string-append dir "/" name) 'replace)))
        (put-string p (bld-source-string (string-append "host/chez/stub/" name)))
        (close-port p)))
    names))
;; What an executable's main includes: its start and end, and the zlib
;; registration under them.
(define bld-exe-headers '("jolt_exe.h" "jolt_zlib.h"))
;; What the library stub includes: the zlib registration; on macOS arm64, the
;; library's code in one aligned region (jolt#1246); and a host's own
;; SIGSEGV/SIGBUS/SIGFPE/SIGILL handling, kept (jolt#1277).
(define bld-library-headers '("jolt_zlib.h" "jolt_code_region.h" "jolt_host_faults.h"))

(define (bld-library-stub)
  (let ((has-blob? (and (bld-app-blob-path) (file-exists? (bld-app-blob-path)))))
  (string-append
    "#include \"scheme.h\"\n"
    "#include \"jolt_zlib.h\"\n"
    "#include <string.h>\n"
    "#include \"boot_data.h\"\n"
    (if has-blob? "#include \"app_blob_data.h\"\n" "")
    "#include \"jolt_code_region.h\"\n"
    "#include \"jolt_host_faults.h\"\n"
    (bld-boot-prefetch-defn)
    "/* jolt_set_lookup_addr is called from the built library's scheme-start\n"
    "   handler (registered via Sforeign_symbol after Sbuild_heap) to hand the\n"
    "   stub the Scheme lookup callable's address. */\n"
    "static void* (*jolt_lookup_fn)(const char*) = 0;\n"
    "void jolt_set_lookup_addr(void* fn) { jolt_lookup_fn = (void*(*)(const char*))fn; }\n"
    "void* jolt_lookup(const char* name) { return jolt_lookup_fn ? jolt_lookup_fn(name) : 0; }\n"
    "extern void jolt_register_linked(void);\n"
    "static void jolt_library_symbols(void) { jolt_register_zlib(); jolt_register_linked();"
    (if has-blob?
        " Sforeign_symbol(\"jolt_app_blob\", (void *)jolt_app_blob); Sforeign_symbol(\"jolt_app_blob_len\", (void *)&jolt_app_blob_len);"
        "")
    " }\n"
    "int jolt_library_init(int argc, char** argv) {\n"
    "  if (!argv) argc = 0;  /* Sscheme_start reads argv[0..argc-1]; a NULL argv means no args */\n"
    (bld-boot-prefetch-call)
    "  jolt_save_host_faults();\n"
    "  Sscheme_init(0);\n"
    "  Sregister_boot_file_bytes(\"jolt\", (void *)jolt_boot, (iptr)jolt_boot_len);\n"
    "  Sbuild_heap(0, jolt_library_symbols);\n"
    "  jolt_chain_faults();\n"
    "  Sforeign_symbol(\"jolt_set_lookup_addr\", (void*)jolt_set_lookup_addr);\n"
    "  return Sscheme_start(argc, (const char**)argv); }\n"
    "/* The thread that called jolt_library_init stays an ACTIVE Chez thread when\n"
    "   init returns. Parked in host code (a run loop, a frame loop, a join), it\n"
    "   never reaches a safe point, so a collection started by any other thread\n"
    "   waits on it for good (#1234). Releasing it deactivates that thread; from\n"
    "   then on every call in, from it too, goes through a :collect-safe export,\n"
    "   which activates its caller on the way in. Repeating it is a no-op. */\n"
    "void jolt_library_release_thread(void) { Sdeactivate_thread(); jolt_faults_thread_released(1); }\n"
    "/* Sscheme_deinit runs Scheme on the calling thread, so a released thread is\n"
    "   reactivated first. Sactivate_thread is a no-op on an active thread. */\n"
    "void jolt_library_shutdown(void) {\n"
    "  jolt_faults_thread_released(0); Sactivate_thread(); Sscheme_deinit(); jolt_restore_host_faults(); }\n")))

;; The library scheme-start tail BODY: publish the export table to the embedder,
;; then return 0 so Sscheme_start returns to jolt_library_init's caller. The guard
;; (returning 1 on failure) is emitted by build-binary around the whole launcher —
;; prologue + this body — so an init failure anywhere reports and returns non-zero;
;; otherwise jolt_set_lookup_addr never runs and jolt_lookup silently returns NULL.
(define (bld-library-launcher-body)
  (string-append
    "      ;; publish the export table to the embedder\n"
    "      (let* ((lk (foreign-callable jolt-ffi-lookup-export (string) uptr))\n"
    "             (lk-addr (jolt-ffi-register-callable! lk)))\n"
    "        ((foreign-procedure \"jolt_set_lookup_addr\" (void*) void) lk-addr))\n"
    "      0)))\n"))

;; --- a library's own C, by name -------------------------------------------------
;; A host may dlopen the library RTLD_LOCAL (Linux's default), and an ELF link
;; hides an archive's names outright, so the runtime inside cannot look up the C
;; linked in beside it: the :static natives' functions, the native regions, MIR.
;; The stub registers each with Chez instead, as jolt_zlib.h does for zlib, before
;; any boot code runs. nm says what an archive has; a region's functions are read
;; off its C and MIR's are listed in jolt_mir.c, since a cross build's objects are
;; ones this machine's nm may not read.
(define (bld-static-files natives)
  (let ((sysroot-lib
         (lambda (name dir)
           (let ((local (string-append dir "/lib" name ".a")))
             (if (and (> (string-length dir) 0) (file-exists? local))
                 local
                 (let ((p (bld-sh-capture (string-append (bld-cc) " -print-file-name=lib" name ".a 2>/dev/null"))))
                   (and (file-exists? p) p)))))))
    (filter values
            (map (lambda (form)
                   (if (string=? (car form) "lib") (sysroot-lib (cadr form) (caddr form)) (cadr form)))
                 (filter (lambda (form) (not (string=? (car form) "object")))
                         (bld-static-forms natives))))))

(define (bld-c-identifier? s)
  (and (> (string-length s) 0)
       (not (char<=? #\0 (string-ref s 0) #\9))
       (for-all (lambda (c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\_)))
                (string->list s))))

;; The global functions the archive FILE defines: nm's T; W, a weak one (T on macOS);
;; and i, an ELF function the loader picks by the CPU.
(define (bld-defined-functions file)
  (let* ((cmd (string-append "nm -g " (bld-sh-quote file) " 2>/dev/null"
                             " | awk 'NF == 3 && $2 ~ /^[TWi]$/ { print $3 }'"))
         (out (open-input-string (bld-sh-capture cmd))))
    (let loop ((acc '()))
      (let ((l (get-line out)))
        (if (eof-object? l)
            (reverse acc)
            (let ((name (if (and bld-osx? (> (string-length l) 0) (char=? (string-ref l 0) #\_))
                            (substring l 1 (string-length l))
                            l)))
              (loop (if (bld-c-identifier? name) (cons name acc) acc))))))))

;; The global functions of REGION (name . C). emit.clj names every function of a
;; region for it, and starts a line with each; the helpers' are static.
(define (bld-region-functions region)
  (let* ((name (car region)) (n (string-length name)))
    (define (name-char? c)
      (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char<=? #\0 c #\9) (char=? c #\_)))
    ;; the function L starts to define, or #f
    (define (defined l)
      (let ((len (string-length l)))
        (let loop ((i 0))
          (cond ((> (+ i n) len) #f)
                ((not (string=? (substring l i (+ i n)) name)) (loop (+ i 1)))
                (else
                 (let end ((j (+ i n)))
                   (cond ((>= j len) #f)
                         ((name-char? (string-ref l j)) (end (+ j 1)))
                         (else (and (char=? (string-ref l j) #\()
                                    (not (bld-contains? (substring l 0 i) "static "))
                                    (substring l i j))))))))))
    (filter values
            (map (lambda (l)
                   (and (> (string-length l) 0) (name-char? (string-ref l 0)) (defined l)))
                 (bld-string-lines (cdr region))))))

;; The C file that registers them: it includes nothing, so no header's prototype
;; can disagree with the declarations.
(define (bld-library-symbols natives)
  (let ((seen (make-hashtable string-hash string=?)) (names '()))
    (define (add! ns)
      (for-each (lambda (n)
                  (unless (hashtable-ref seen n #f)
                    (hashtable-set! seen n #t)
                    (set! names (cons n names))))
                ns))
    (for-each
      (lambda (file)
        (let ((ns (bld-defined-functions file)))
          (when (null? ns)
            (display (string-append "jolt build: warning: nm lists no functions in " file
                                    "; the library may not find them when it is opened RTLD_LOCAL\n")))
          (add! ns)))
      (bld-static-files natives))
    (when (exists (lambda (form) (string=? (car form) "object")) (bld-static-forms natives))
      (for-each (lambda (r) (add! (bld-region-functions r))) (jolt-native-registered)))
    (let ((ns (reverse names)))
      (string-append
        "/* generated by jolt build */\n"
        "extern void Sforeign_symbol(const char *name, void *addr);\n"
        (apply string-append (map (lambda (n) (string-append "extern void " n "(void);\n")) ns))
        (if (bld-link-mir?) "extern void jolt_mir_register(void (*add)(const char *, void *));\n" "")
        "void jolt_register_linked(void) {\n"
        (apply string-append
          (map (lambda (n) (string-append "  Sforeign_symbol(\"" n "\", (void *)" n ");\n")) ns))
        (if (bld-link-mir?) "  jolt_mir_register(Sforeign_symbol);\n" "")
        "}\n"))))

(define (build-shared entry-ns out-path mode builddir units boot boot-h natives)
  (display (string-append "jolt build: compiling " entry-ns " (" mode " mode, shared library)\n"))
  (let-values (((rt-visit compile-units) (bld-cc-prepare-lazy-blob! builddir mode units)))
  (let ((cs (string-append builddir "/compile.ss")))
    (let ((p (open-output-file cs 'replace)))
      (put-string p
        (string-append
          "(import (chezscheme))\n"
          ;; As in build-with-cc, loading the xpatch retargets compile-file and
          ;; make-boot-file for the lifetime of this fresh Chez process.
          (bld-cross-compile-prelude)
          rt-visit
          (bld-units-compile-forms compile-units mode)
          "(make-boot-file " (ei-str-lit boot) " '()\n  "
          (ei-str-lit (string-append (bld-csv-dir) "/petite.boot")) "\n  "
          (ei-str-lit (string-append (bld-csv-dir) "/scheme.boot")) "\n"
          (bld-units-so-args units) ")\n"
          ;; vfasl, as in build-with-cc and build-jolt.ss
          (bld-vfasl-script-form boot (string-append boot ".vfasl"))))
      (close-port p))
    (bld-system (string-append bld-chez " --script '" cs "'"))))
  ;; …and only switch to it if one actually exists: bld-vfasl-ensure! answers #f
  ;; for a target that could not be imaged at all, and the plain boot is then
  ;; what gets embedded.
  (unless (bld-vfasl-disabled?)
    (when (bld-vfasl-ensure! builddir boot (string-append boot ".vfasl"))
      (set! boot (string-append boot ".vfasl"))))
  (bld-write-boot-header! boot boot-h)
  (let ((lc (string-append builddir "/library.c"))
        (sc (string-append builddir "/library-symbols.c")))
    (let ((p (open-output-file lc 'replace)))
      (put-string p (bld-library-stub))
      (close-port p))
    (let ((p (open-output-file sc 'replace)))
      (put-string p (bld-library-symbols natives))
      (close-port p))
    (bld-clear-output! out-path)
    (bld-write-stub-headers! builddir bld-library-headers)
    (bld-system (string-append
      (bld-cc) " " (bld-arch-flag) " -O2 -fPIC "
      ;; -install_name @rpath/<base> so a binary that link-edits against the dylib
      ;; (rather than dlopen'ing it) can locate it via its rpath, not a build-dir path.
      (if (bld-tgt-osx?)
          (string-append "-dynamiclib -install_name '@rpath/" (bld-basename out-path) "' ")
          "-shared ")
      "-I'" (bld-csv-dir) "' '" lc "' '" sc "' '" (bld-csv-dir) "/libkernel.a' "
      "-o '" out-path "' " (bld-link-flags natives builddir) " " (bld-link-libs))))
  (display (string-append "jolt build: wrote " out-path "\n")))

;; optional trailing (target target-pack boot-mode allow-dynamic): a Chez machine
;; string + a prepared target pack dir when cross-compiling (jolt build --target)
;; — absent/nil = host — then the boot mode (bld-opt-boot-mode) and the
;; :allow-dynamic list (bld-opt-strs).
(define (bld-opt-str opt i)
  (let loop ((o opt) (i i))
    (cond ((or (null? o) (< i 0)) #f)
          ((= i 0) (and (not (jolt-nil? (car o))) (jolt-str-render-one (car o))))
          (else (loop (cdr o) (- i 1))))))
;; The boot mode as a symbol. Absent (a caller passing only the cross pair) or
;; unrecognized reads as the default, so a bad value degrades to today's build
;; rather than failing one; jolt.main is what rejects a typo, with a message.
(define (bld-opt-boot-mode opt i)
  (let ((s (bld-opt-str opt i)))
    (cond ((equal? s "small") 'small)
          ((equal? s "plain") 'plain)
          (else 'fast))))
;; optional trailing (allow-dynamic), index 3: a vector of "ns/name" strings
;; (see build-binary). Absent/nil = '().
(define (bld-opt-strs opt i)
  (let loop ((o opt) (i i))
    (cond ((or (null? o) (< i 0)) '())
          ((= i 0) (if (jolt-nil? (car o)) '() (bld-strs (car o))))
          (else (loop (cdr o) (- i 1))))))
;; optional trailing (signable?), index 4: absent/nil reads as #f, same as
;; every other opt slot here.
(define (bld-opt-bool opt i)
  (let loop ((o opt) (i i))
    (cond ((or (null? o) (< i 0)) #f)
          ((= i 0) (jolt-truthy? (car o)))
          (else (loop (cdr o) (- i 1))))))
;; optional trailing jit, index 8: true (--jit), false (--no-jit), nil for neither
(define (bld-opt-jit opt i)
  (let loop ((o opt) (i i))
    (cond ((or (null? o) (< i 0)) 'auto)
          ((= i 0) (cond ((jolt-nil? (car o)) 'auto) ((jolt-truthy? (car o)) 'on) (else 'off)))
          (else (loop (cdr o) (- i 1))))))
;; optional trailing profile, index 7: nil, "gen" (--profile-gen), or a vector
;; of profile files (--profile-use)
(define (bld-opt-profile opt i)
  (let loop ((o opt) (i i))
    (cond ((or (null? o) (< i 0)) #f)
          ((= i 0) (let ((v (car o)))
                     (cond ((jolt-nil? v) #f)
                           ((equal? (jolt-str-render-one v) "gen") 'gen)
                           (else (bld-profile-spec (bld-strs v))))))
          (else (loop (cdr o) (- i 1))))))
;; optional trailing lazy-mode, index 9: "all" (default: Tier 1 + Tier 2 pure-def
;; static closure), "default"/"tier1" (Tier 1 only), "off" (--no-lazy-ns/--eager-ns).
(define (bld-opt-lazy-mode opt i)
  (let ((s (bld-opt-str opt i)))
    (cond ((equal? s "all") 'all)
          ((or (equal? s "default") (equal? s "tier1")) 'default)
          ((equal? s "off") 'off)
          (else 'all))))
(def-var! "jolt.host" "build-binary"
  (lambda (entry out mode natives embed-dirs ext-roots direct-link? tree-shake? . opt)
    (parameterize ((bld-target (bld-opt-str opt 0)) (bld-target-pack (bld-opt-str opt 1))
                   (bld-block-profile (bld-opt-profile opt 7)))
    ;; A --profile-gen binary boots plain: the code a vfasl image holds is not
    ;; registered with the profiler, so it would write no counts at all.
    (parameterize ((bld-boot-mode (if (bld-profile-gen?) 'plain (bld-opt-boot-mode opt 2)))
                   (bld-signable (bld-opt-bool opt 4))
                   (bld-jit (bld-opt-jit opt 8))
                   (bld-lazy-mode (bld-opt-lazy-mode opt 9))
                   (bld-eager-names (bld-opt-strs opt 10))
                   (bld-exclude-resources (bld-opt-strs opt 6)))
      (build-binary (jolt-str-render-one entry)
                    (jolt-str-render-one out)
                    (jolt-str-render-one mode)
                    natives embed-dirs ext-roots (jolt-truthy? direct-link?) (jolt-truthy? tree-shake?)
                    (bld-opt-strs opt 3) #f (bld-opt-strs opt 5))))
    jolt-nil))
(def-var! "jolt.host" "build-compile-worker"
  (lambda (manifest) (bld-compile-worker (jolt-str-render-one manifest)) jolt-nil))
(def-var! "jolt.host" "build-library"
  (lambda (entry out mode natives embed-dirs ext-roots direct-link? tree-shake? . opt)
    (parameterize ((bld-target (bld-opt-str opt 0)) (bld-target-pack (bld-opt-str opt 1))
                   (bld-boot-mode (bld-opt-boot-mode opt 2))
                   (bld-jit (bld-opt-jit opt 8))
                   (bld-lazy-mode (bld-opt-lazy-mode opt 9))
                   (bld-eager-names (bld-opt-strs opt 10))
                   (bld-exclude-resources (bld-opt-strs opt 6))
                   (bld-block-profile (bld-opt-profile opt 7)))
      (build-binary (jolt-str-render-one entry)
                    (jolt-str-render-one out)
                    (jolt-str-render-one mode)
                    natives embed-dirs ext-roots (jolt-truthy? direct-link?) (jolt-truthy? tree-shake?)
                    (bld-opt-strs opt 3) #t (bld-opt-strs opt 5)))
    jolt-nil))
