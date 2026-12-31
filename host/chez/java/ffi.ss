;; ffi.ss — the runtime side of jolt's foreign-function interface (jolt.ffi).
;;
;; A jolt LIBRARY binds native code itself: it loads a shared object and declares
;; typed foreign functions, then exposes a Clojure API. The TYPED CALL is lowered
;; at compile time to a Chez `foreign-procedure` by the backend (the
;; `jolt.ffi/foreign-fn` special form) — this file provides everything that does
;; NOT need compile-time types: loading libraries, allocating/reading/writing
;; foreign memory, and string/pointer marshaling. All exposed under `jolt.ffi`.
;;
;; A foreign pointer is a Chez machine address (an exact integer / uptr), the same
;; representation `void*` arguments and results use, so pointers flow between
;; foreign-fn calls and these helpers transparently.

;; --- a jolt value used AS a string -------------------------------------------
;; jolt-str-piece is the `str` coercion, and it renders nil as "". That is
;; right for str and it is right where the boundary copies a VALUE — string->ptr
;; and with-c-string document exactly that. It is wrong wherever the string names
;; something, because an absent name silently became an empty one: dlopen(""), a
;; foreign type called "", a zero-byte write that reports 0 octets written and is
;; indistinguishable from writing "".
;;
;; nil has no representation in any of those positions. Where it DOES have one it
;; is already used — NULL, in a :string argument and in string->ptr — so the split
;; is between "absence means NULL here" and "absence means nothing here", and this
;; is the second. Every other value keeps the coercion, so 42 still names "42".
(define (ffi-str-arg what x)
  (if (jolt-nil? x)
      (throw-jvm 'IllegalArgumentException
                 (string-append "jolt.ffi: " what " must be a string, got nil"))
      (jolt-str-piece x)))

;; --- loading shared objects --------------------------------------------------
;; (jolt.ffi/load-library name) loads a .so/.dylib by name (resolved by the OS
;; loader against the standard search paths). A library typically calls this once
;; at load with a platform-specific name. (load-library) with no name (or #f)
;; makes the running process's own symbols (libc, sockets) resolvable.
;;
;; NEITHER form may call (sa-load-shared-object #f) any more: Chez resolves
;; foreign-entry most-recently-loaded first, and re-loading the process-global
;; handle RE-PROMOTES it above every :jolt/native loaded so far — which is how
;; Apple's /usr/lib/libboringssl.dylib (a global-namespace resident that exports
;; the whole EVP_* set) came to serve jolt-lang/crypto's OpenSSL bindings and
;; abort in digest_update. The boot already loaded the global handle once
;; (jolt-foreign-proc-safe, rt.ss); process symbols resolve through that without
;; any reload. A NAMED library goes through the scoped loader below — RTLD_LOCAL
;; + a registered handle — so its symbols are reachable by its own defcfns and
;; invisible to everyone else's.
(define (ffi-load-library . args)
  (cond
    ((or (null? args) (jolt-nil? (car args)))
     jolt-nil)                                   ; boot's global handle suffices
    ;; The documented per-OS map spec — {:darwin "…" :linux "…" :windows "…"} —
    ;; select this platform's entry. (It was documented but never implemented:
    ;; the map rendered to a string and dlopen'd garbage; surfaced auditing the
    ;; scoped-resolution change.) A map with no entry for this platform raises,
    ;; naming the platform, rather than silently loading nothing. :mac is
    ;; babashka.ffi's spelling of :darwin and selects the same entry.
    ((jolt-map? (car args))
     (let* ((spec (car args))
            (family (sa-os-family))
            (key (case family ((macos) "darwin") ((windows) "windows") (else "linux")))
            (name (jolt-get-dispatch spec (keyword #f key) jolt-nil))
            (name (if (and (jolt-nil? name) (eq? family 'macos))
                      (jolt-get-dispatch spec (keyword #f "mac") jolt-nil)
                      name)))
       (when (jolt-nil? name)
         (jolt-throw (jolt-ex-info
                       (string-append "jolt.ffi/load-library: no :" key
                                      " entry in the per-OS spec")
                       spec)))
       (ffi-library-map (ffi-load-candidates (ffi-candidate-list name)))))
    (else (ffi-library-map (ffi-load-candidates (ffi-candidate-list (car args)))))))

;; A candidate spec is one name or an ORDERED list of them. babashka.ffi takes a
;; vector of candidates in every position a name goes (including inside the
;; per-OS map), because the same library is spelled differently across distros —
;; libcrypto.so.3 here, libcrypto.so.1.1 there. A single name stays a single
;; name; anything seqable becomes the list to try in order.
(define (ffi-candidate-list name)
  (if (or (pvec? name) (jolt-seq? name) (jolt-lazyseq? name))
      (map (lambda (c) (ffi-str-arg "library candidate" c)) (seq->list (jolt-seq name)))
      (list (jolt-str-piece name))))

;; Try each candidate in order; answer the one that loaded.
;;
;; A load that finds NOTHING must raise: callers probe candidate lists with
;; try/catch around load-library (jolt.mvn-http), and the pre-scoped-loader
;; implementation raised through sa-load-shared-object. Silently returning nil
;; turned every fallback list into "first candidate wins, loaded or not". The
;; error names every candidate tried, since "cannot load libcrypto.so.3" alone
;; hides the three other spellings that were also attempted.
(define (ffi-load-candidates cands)
  (let loop ((cs cands))
    (cond
      ((null? cs)
       (jolt-throw (jolt-ex-info
                     (string-append "jolt.ffi/load-library: cannot load "
                                    (if (null? (cdr cands)) "" "any of ")
                                    (ffi-join-candidates cands)
                                    (let ((note (ffi-load-failure-note cands)))
                                      (if note (string-append " — " note) "")))
                     (jolt-hash-map (jolt-keyword "candidates")
                                    (make-pvec (list->vector cands))))))
      ((jolt-ffi-load-native (car cs)) (car cs))
      (else (loop (cdr cs))))))

;; Name the candidates that were tried, capped: a Linux soname glob can turn up
;; dozens of paths and an error that lists all of them is unreadable.
(define (ffi-join-candidates cands)
  (let ((total (length cands)))
    (let loop ((cs cands) (i 0) (acc ""))
      (cond
        ((or (null? cs) (= i 6))
         (if (null? cs)
             acc
             (string-append acc ", … (" (number->string total) " candidates)")))
        ((string=? acc "") (loop (cdr cs) (+ i 1) (car cs)))
        (else (loop (cdr cs) (+ i 1) (string-append acc ", " (car cs))))))))

;; The library value load-library answers: {:path "<the candidate that loaded>"}.
;; babashka.ffi returns the same shape, and the :path is the only part a caller
;; can act on — which of the candidates this machine actually has.
(define (ffi-library-map path)
  (jolt-hash-map (jolt-keyword "path") path))

;; --- Android / Termux: the prefix the OS loader does not search ---------------
;; A jolt process on Android is launched by /system/bin/linker64, whose default
;; search path is /system/lib64 and friends -- never the Termux prefix. So a bare
;; soname does one of two things there, and both are wrong: the versioned name
;; ($PREFIX/lib/libssl.so.3) is "not found" because nothing looks in the prefix,
;; and the unversioned one (libssl.so) binds ANDROID'S library of that name.
;; /system/lib64/libssl.so is BoringSSL: it exports SSL_new but not SSL_ctrl, and
;; its SSL_CTX layout is not OpenSSL 3's, so a TLS binding that resolves through
;; it fails at the first call -- or, when the real OpenSSL is also loaded, picks
;; one library for some symbols and the other for the rest and faults. Both
;; jolt-lang/crypto and jolt-lang/http-client name those sonames bare, which is
;; the right thing to write everywhere else.
;;
;; So: detect the prefix, and give a BARE name a second try under $PREFIX/lib
;; after the OS search has had its turn. Fallback ordering is what makes this
;; safe -- a name that legitimately resolves in /system/lib64 is untouched -- and
;; it is also what makes it work: the versioned candidates a per-OS spec lists
;; first exist only in the prefix, so they are the ones that now resolve, ahead
;; of the unversioned BoringSSL one.
;;
;; Detection is by environment, which is how Termux identifies itself: PREFIX is
;; its install root and TERMUX_VERSION/ANDROID_ROOT say which OS it is on. The
;; env is also what makes it testable from an ordinary host.
(define (ffi-getenv name) (guard (e (#t #f)) (getenv name)))
(define (ffi-termux-lib-dir)
  (let ((prefix (ffi-getenv "PREFIX")))
    (and prefix
         (not (string=? prefix ""))
         (or (ffi-getenv "TERMUX_VERSION") (ffi-getenv "ANDROID_ROOT"))
         (string-append prefix "/lib"))))

;; A name with no directory separator -- what dlopen resolves through the OS
;; search path rather than opening directly.
(define (ffi-bare-soname? name)
  (let ((n (string-length name)))
    (let loop ((i 0))
      (cond ((fx=? i n) #t)
            ((or (char=? (string-ref name i) #\/) (char=? (string-ref name i) #\\)) #f)
            (else (loop (fx+ i 1)))))))

;; The paths jolt-ffi-load-native tries for one name, in order: the name as
;; given, then the Android fallback above when it applies. One list so the
;; ordering is data a test can read rather than control flow inside the loader.
(define (ffi-native-candidates path)
  (cons path
        (let ((d (and (ffi-bare-soname? path) (ffi-termux-lib-dir))))
          (if d (list (string-append d "/" path)) '()))))

;; (load-system-library "z") -> libz.dylib, libz.so, or z.dll, whichever this
;; platform spells it. Answers the same library map as load-library.
;;
;; Linux needs the extra half: a distro that ships only the RUNTIME package has
;; libz.so.1 and no libz.so at all — the unversioned name is a -dev symlink —
;; so when the plain soname does not load, glob lib<n>.so.* across the loader's
;; search directories and try the newest version first. Guessing a fixed set of
;; version numbers instead would miss libz.so.1.2.13 and every soname above the
;; guess, so this reads the directories rather than inventing names.
(define (ffi-so-search-dirs)
  ;; LD_LIBRARY_PATH first (it wins for the loader too), then the Termux prefix
  ;; on Android (where it plays the part /usr/lib plays elsewhere and the OS
  ;; loader never looks), then the standard prefixes, then Debian/Ubuntu
  ;; multiarch subdirectories, discovered by listing rather than by naming a
  ;; triple this build cannot know.
  (let* ((env (or (guard (e (#t #f)) (getenv "LD_LIBRARY_PATH")) ""))
         (from-env (if (string=? env "") '() (ffi-split-colons env)))
         (from-env (let ((d (ffi-termux-lib-dir)))
                     (if d (append from-env (list d)) from-env)))
         (roots '("/usr/local/lib" "/usr/lib" "/lib" "/usr/lib64" "/lib64"))
         (multi (apply append
                       (map (lambda (root)
                              (map (lambda (d) (string-append root "/" d))
                                   (filter (lambda (d) (ffi-multiarch-dir? d))
                                           (ffi-dir-entries root))))
                            '("/usr/lib" "/lib")))))
    (append from-env roots multi)))

(define (ffi-split-char str ch)
  (let loop ((cs (string->list str)) (cur '()) (acc '()))
    (cond
      ((null? cs)
       (reverse (if (null? cur) acc (cons (list->string (reverse cur)) acc))))
      ((char=? (car cs) ch)
       (loop (cdr cs) '() (if (null? cur) acc (cons (list->string (reverse cur)) acc))))
      (else (loop (cdr cs) (cons (car cs) cur) acc)))))

(define (ffi-split-colons str) (ffi-split-char str #\:))

;; sorted, so which library a search settles on does not hang on the
;; filesystem's directory order
(define (ffi-dir-entries dir)
  (guard (e (#t '()))
    (sort string<? (map (lambda (e) (if (pair? e) (car e) e)) (directory-list dir)))))

(define (ffi-multiarch-dir? name)
  (let ((n (string-length name)))
    (and (> n 6)
         (let loop ((i 0))                       ; contains "-linux-"
           (cond ((> (+ i 7) n) #f)
                 ((string=? (substring name i (+ i 7)) "-linux-") #t)
                 (else (loop (+ i 1))))))))

(define (ffi-starts-with? str prefix)
  (and (>= (string-length str) (string-length prefix))
       (string=? (substring str 0 (string-length prefix)) prefix)))

;; The dot-separated integers after "lib<n>.so.", as a list — the sort key. A
;; non-numeric component sorts below every number, so libz.so.1 beats
;; libz.so.1.2.13-suffix only on the components that actually parse.
(define (ffi-soname-version name base)
  (map (lambda (part) (or (string->number part) -1))
       (ffi-split-dots (substring name (+ 1 (string-length base)) (string-length name)))))

(define (ffi-split-dots str) (ffi-split-char str #\.))

(define (ffi-version>? a b)
  (cond ((and (null? a) (null? b)) #f)
        ((null? a) #f)
        ((null? b) #t)
        ((> (car a) (car b)) #t)
        ((< (car a) (car b)) #f)
        (else (ffi-version>? (cdr a) (cdr b)))))

(define (ffi-versioned-sonames base)
  (let ((prefix (string-append base ".")))
    (apply append
           (map (lambda (dir)
                  (let ((hits (filter (lambda (e) (ffi-starts-with? e prefix))
                                      (ffi-dir-entries dir))))
                    (map (lambda (e) (string-append dir "/" e))
                         (list-sort (lambda (x y)
                                      (ffi-version>? (ffi-soname-version x base)
                                                     (ffi-soname-version y base)))
                                    hits))))
                (ffi-so-search-dirs)))))

;; --- Windows: the soversion lives in the FILENAME ---------------------------
;; The Unix glob above exists because a distro may ship libz.so.1 and no libz.so.
;; Windows has the same gap in a different spelling: OpenSSL's own builds — Git
;; for Windows', which is what jolt's docs tell a Windows user to install — are
;; named libcrypto-3-x64.dll and libssl-3-x64.dll, so neither "crypto.dll" nor
;; "libcrypto.dll" names a file that exists, however completely the DLL is on
;; the loader's search path. Enumerate the directories the loader searches and
;; take the versioned spellings, newest first.
(define (ffi-ends-with-ci? str suffix)
  (let ((n (string-length str)) (m (string-length suffix)))
    (and (>= n m) (string-ci=? (substring str (- n m) n) suffix))))

;; <base> followed by a version separator: libcrypto-3-x64.dll is libcrypto's,
;; libcryptohelper.dll is not. "libcrypto.dll" is deliberately NOT matched — it
;; is one of the conventional names tried first, and listing it twice only makes
;; the diagnostic harder to read.
(define (ffi-dll-variant-of? entry base)
  (and (> (string-length entry) (string-length base))
       (string-ci=? (substring entry 0 (string-length base)) base)
       (memv (string-ref entry (string-length base)) '(#\- #\_))
       #t))

(define (ffi-dll-variant? entry name)
  (and (ffi-ends-with-ci? entry ".dll")
       (or (ffi-dll-variant-of? entry name)
           (ffi-dll-variant-of? entry (string-append "lib" name)))))

;; The loader's search directories that a process can enumerate: its own
;; executable's directory (first in the standard Windows search order) and PATH,
;; which is where Git for Windows puts its DLLs. The system directories are
;; deliberately absent — a bare name already reaches them, and the versioned
;; OpenSSL builds are never there.
;;
;; The executable is asked of Windows itself (io.ss win32-exe-path): (command-line)'s
;; first element is argv[0] as TYPED — plain "jolt" when jolt.exe is found on
;; PATH, which has no directory in it — and under `scheme --script` it is the
;; script. Either way the folder holding jolt.exe went unsearched, and a DLL
;; copied beside it was not found by the one lookup that could find it
;; (jolt-lang/jolt#1127).
(define (ffi-exe-dir)
  (guard (e (#t #f))
    (let* ((argv (command-line))
           (exe (or (win32-exe-path) (and (pair? argv) (car argv)))))
      (and (string? exe)
           (let loop ((i (- (string-length exe) 1)))
             (cond ((< i 0) #f)
                   ((or (char=? (string-ref exe i) #\/) (char=? (string-ref exe i) #\\))
                    (substring exe 0 (max i 1)))
                   (else (loop (- i 1)))))))))

(define (ffi-dll-search-dirs)
  (let* ((path (or (ffi-getenv "PATH") ""))
         (dirs (if (string=? path "") '() (ffi-split-char path #\;)))
         (exe (ffi-exe-dir)))
    (if exe (cons exe dirs) dirs)))

;; Newest first by plain descending name order: the version is embedded in the
;; filename with no agreed grammar (libcrypto-3-x64.dll, libcrypto-1_1-x64.dll),
;; so a string sort is the only ordering that is both total and deterministic —
;; and it does put 3 ahead of 1_1, which is the case that matters.
(define (ffi-versioned-dlls name)
  (apply append
         (map (lambda (dir)
                (map (lambda (e) (string-append dir "/" e))
                     (list-sort (lambda (x y) (string-ci>? x y))
                                (filter (lambda (e) (ffi-dll-variant? e name))
                                        (ffi-dir-entries dir)))))
              (ffi-dll-search-dirs))))

;; The platform's conventional spellings of a bare library NAME, as data: what
;; load-system-library tries, and what load-natives! falls back to for a
;; :jolt/native spec that declares no candidates for the running platform
;; (jolt-lang/jolt#989) — where the candidate list was empty, nothing was
;; dlopen'd at all, and the failure still read "not found".
(define (ffi-system-library-candidates n)
  (case (sa-os-family)
    ((macos)   (list (string-append "lib" n ".dylib") (string-append n ".dylib")))
    ((windows) (append (list (string-append n ".dll") (string-append "lib" n ".dll"))
                       (ffi-versioned-dlls n)))
    (else      (let ((base (string-append "lib" n ".so")))
                 (cons base (ffi-versioned-sonames base))))))

(define (ffi-load-system-library name)
  (ffi-library-map
   (ffi-load-candidates
    (ffi-system-library-candidates (ffi-str-arg "load-system-library name" name)))))

;; Loadable without mutating resolution state: probe with a LOCAL dlopen through
;; the scoped loader (registering the handle — a probe that succeeds will be
;; followed by use). The old form side-effected the GLOBAL namespace to answer
;; a yes/no question.
(define (ffi-loaded? name)
  (if (jolt-ffi-load-native (ffi-str-arg "loaded? name" name)) #t #f))

;; --- scoped native libraries: dlopen RTLD_LOCAL + per-handle dlsym ----------
;; A :jolt/native library's symbols must NEVER depend on the process-global
;; foreign-entry search order. Chez resolves foreign-entry most-recently-loaded
;; first, so the OS's own libs (Apple's /usr/lib/libboringssl.dylib EXPORTS
;; EVP_*!) would shadow a library's intended native once anything re-promotes the
;; global handle (the embedded-fasl fetch did exactly that — fix/ffi-scoped-natives).
;; Instead a declared native is dlopen'd RTLD_LOCAL — its symbols never enter the
;; global namespace at all — and a defcfn resolves by dlsym against the loaded
;; handles (declaration order) BEFORE falling back to today's global name
;; resolution (libc, app-local symbols, :process natives). The guarantee is
;; one-way: a declared native shadows the global namespace for ITS OWN defcfns,
;; which is the property jolt-lang/crypto needs so its OpenSSL EVP_* binds reach
;; the right library, not Apple's BoringSSL. defcfn's surface syntax is unchanged;
;; only resolution semantics move.
;;
;; Windows (NT) keeps its current path: LoadLibrary does not merge a module's
;; symbols into a global namespace the way RTLD_GLOBAL does, so the registry
;; holds no handles there and defcfn falls back to global name resolution exactly
;; as before.
;; dlopen/dlsym/dlclose resolve through the boot-loaded process-global handle
;; (libSystem on darwin, libdl/libc on linux) — never the natives themselves.
(define ffi-dlopen  (jolt-foreign-proc-safe "dlopen"  '(string int) 'void*))
(define ffi-dlsym   (jolt-foreign-proc-safe "dlsym"   '(void* string) 'void*))
(define ffi-dlclose (jolt-foreign-proc-safe "dlclose" '(void*) 'int))
;; RTLD flag values differ by OS (macos values (VERIFY by probe before trusting): NOW=#x2 LAZY=#x1 LOCAL=#x4
;; GLOBAL=#x100; linux/BSD NOW=2 LAZY=1 LOCAL=0 GLOBAL=0x100). RTLD_LOCAL =
;; "do not make this object's symbols available for global resolution" — the
;; isolation guarantee. Verified cross-platform by the flag probe (podman/linux).
(define ffi-rtld-flags
  (bitwise-ior 2                                  ; RTLD_NOW on every POSIX host
                (if (eq? (sa-os-family) 'macos) 4 0)))  ; RTLD_LOCAL: darwin 4, else 0
;; Registry: an ordered list of handles (declaration order — what deps.clj's
;; first-inclusion order hands load-natives!) and a path set so the same .so is
;; not dlopen'd twice. Mutated only from load-natives!/jolt-build-load-native,
;; but guarded anyway in case a repl loads a native lazily.
(define ffi-native-mu (make-mutex))
;; cell[0] = list of (path . handle) pairs, oldest first. The PATH rides along
;; only so a duplicate-symbol report can name the libraries involved (issue
;; #731); resolution itself reads the handle.
(define ffi-native-handles (vector #f))
(define ffi-native-paths (make-hashtable string-hash equal?))  ; path(string) -> #t
;; dlopen `path` RTLD_LOCAL and record the handle. Returns the handle (a positive
;; integer) on success, #f on failure, or #t on Windows (loaded globally, not
;; registered — defcfn resolves globally there as before). A repeat load of an
;; already-registered path is a no-op success.
(define (jolt-ffi-load-native path)
  (cond
    ((eq? (sa-os-family) 'windows)
     (guard (e (#t (ffi-note-load-failure! path (ffi-condition-text e)) #f))
       (sa-load-shared-object path) #t))
    ((not ffi-dlopen) #f)
    (else
     (jolt-with-mutex ffi-native-mu
       (cond
         ((hashtable-ref ffi-native-paths path #f) #t)   ; already loaded
         (else
          ;; Each candidate in turn; the one that opens is what the registry
          ;; records, so a duplicate-symbol report names the file that actually
          ;; backs the handle and not the soname that was asked for. The name as
          ;; asked is marked loaded too, so a second request for it is the same
          ;; no-op it has always been.
          (let loop ((cs (ffi-native-candidates path)))
            (if (null? cs)
                #f
                (let ((h (ffi-dlopen (car cs) ffi-rtld-flags)))
                  (cond
                   ((and h (integer? h) (positive? h))
                    (hashtable-set! ffi-native-paths path #t)
                    (hashtable-set! ffi-native-paths (car cs) #t)
                    (vector-set! ffi-native-handles 0
                                 (append (or (vector-ref ffi-native-handles 0) '())
                                         (list (cons (car cs) h))))
                    h)
                   (else
                    (ffi-note-load-failure! (car cs) (and ffi-dlerror (ffi-dlerror)))
                    (loop (cdr cs)))))))))))))

;; --- why a library that is THERE did not load -------------------------------
;; A candidate that fails is not necessarily missing. On Windows the usual case
;; is a DLL sitting right beside jolt.exe whose own dependency (libcrypto beside
;; libssl, the VC++ runtime beside either) cannot be found — LoadLibrary fails
;; the file that exists, and "not found — tried [libssl-3-x64.dll]" sent the
;; user looking for a file they could see (jolt-lang/jolt#1127). The loader's
;; own reason is kept per candidate at the failure, so a report can name the
;; file it found and why it did not load without loading anything again.
(define ffi-dlerror (jolt-foreign-proc-safe "dlerror" '() 'string))
(define ffi-native-failures (make-hashtable string-hash equal?))  ; path -> reason or #f

(define (ffi-note-load-failure! path reason)
  (jolt-with-mutex ffi-native-mu
    (hashtable-set! ffi-native-failures path reason)))

(define (ffi-condition-text e)
  (ffi-trim-right
   (guard (_ (#t (call-with-string-output-port (lambda (p) (display-condition e p)))))
     (if (and (message-condition? e) (irritants-condition? e))
         (apply format (condition-message e) (condition-irritants e))
         (call-with-string-output-port (lambda (p) (display-condition e p)))))))

;; FormatMessage ends Windows' reason with CRLF.
(define (ffi-trim-right s)
  (let loop ((n (string-length s)))
    (if (and (> n 0) (char-whitespace? (string-ref s (- n 1))))
        (loop (- n 1))
        (substring s 0 n))))

;; Where the loader would find NAME on disk, or #f. A name with a directory in
;; it is opened as given; a bare one is looked up in the directories the loader
;; searches that this process can list (ffi-dll-search-dirs on Windows: the
;; executable's directory and PATH). Anything this cannot see stays reported as
;; not found, which is what it was before.
(define (ffi-native-locate name)
  (define (exists? p) (guard (e (#t #f)) (file-exists? p)))
  (if (not (ffi-bare-soname? name))
      (and (exists? name) name)
      (let loop ((ds (if (eq? (sa-os-family) 'windows)
                         (ffi-dll-search-dirs)
                         (ffi-so-search-dirs))))
        (cond ((null? ds) #f)
              ((exists? (string-append (car ds) "/" name)) (string-append (car ds) "/" name))
              (else (loop (cdr ds)))))))

;; One sentence per candidate that exists but did not load, or #f when every
;; candidate is simply absent.
(define (ffi-load-failure-note cands)
  (let loop ((cs cands) (acc '()))
    (if (null? cs)
        (and (pair? acc)
             (let join ((xs (reverse acc)) (out ""))
               (if (null? xs)
                   out
                   (join (cdr xs) (if (string=? out "") (car xs)
                                      (string-append out "; " (car xs)))))))
        (let ((at (ffi-native-locate (car cs)))
              (why (jolt-with-mutex ffi-native-mu
                     (hashtable-ref ffi-native-failures (car cs) #f))))
          (loop (cdr cs)
                (if at
                    (cons (string-append
                           at " is there but did not load"
                           (if why (string-append ": " why) "")
                           (if (eq? (sa-os-family) 'windows)
                               " (a DLL it depends on is missing or not on PATH — Windows reports that as the module not being found)"
                               ""))
                          acc)
                    acc))))))
;; Every declared native through which `sym` RESOLVES, as (path . address) in
;; declaration order. Walking all of them rather than stopping at the first is
;; what makes the duplicate below visible; it costs one dlsym per declared
;; native, paid ONCE per defcfn (the emitted binding caches the address in its
;; own `p` cell — backend_scheme.clj emit-ffi-fn), not once per call.
(define (jolt-ffi-native-resolvers sym)
  (if (or (eq? (sa-os-family) 'windows) (not ffi-dlsym))
      '()
      (let loop ((hs (or (vector-ref ffi-native-handles 0) '())) (acc '()))
        (cond
          ((null? hs) (reverse acc))
          (else
           (let ((a (ffi-dlsym (cdar hs) sym)))
             (loop (cdr hs)
                   (if (and a (integer? a) (positive? a))
                       (cons (cons (caar hs) a) acc)
                       acc))))))))

;; The DISTINCT definitions of `sym`, one entry per address, naming the first
;; declared native that reaches each.
;;
;; The address is the discriminator, and it has to be: dlsym(handle, sym)
;; searches that handle's DEPENDENCY CHAIN as well as the library itself, so a
;; dependent linked correctly against the shared base resolves the base's
;; symbols through its own handle too. Counting handles that answer would call
;; that a duplicate — a false positive on exactly the build that got it right,
;; which is the one way to make a warning worth ignoring. Two copies means two
;; ADDRESSES; one address reached through several handles is one copy, which is
;; the whole point of linking dynamically.
(define (jolt-ffi-native-definers sym)
  (let loop ((rs (jolt-ffi-native-resolvers sym)) (seen '()) (acc '()))
    (cond
      ((null? rs) (reverse acc))
      ((memv (cdar rs) seen) (loop (cdr rs) seen acc))
      (else (loop (cdr rs) (cons (cdar rs) seen) (cons (car rs) acc))))))

;; --- the duplicate-static-copy report (issue #731) ---------------------------
;; Two declared natives defining the SAME symbol is the signature of a dependent
;; library that was linked against the base library's STATIC archive instead of
;; its shared object: the archive members it pulled in are exported from the
;; dependent too. raygui built against libraylib.a is the case that named this —
;; it gets a private copy of raylib's input globals, so every control reads a
;; mouse that never moves and the UI goes inert with no error anywhere.
;;
;; jolt cannot repair it. By the time the .so exists the second copy is baked in,
;; and the only fix is to rebuild the dependent against the SHARED base library.
;; So this reports rather than raises, for two reasons: the damage is already
;; done and refusing to run would not undo it, and two unrelated natives may
;; legitimately export a common name (`version`, `init`) where first-hit
;; resolution is correct and always was. A raise would turn those into a
;; regression; silence is what the issue is about.
;;
;; Reported under JOLT_WARNINGS (rt.ss jolt-warnings?): the error port is the
;; program's, so the runtime writes there only when asked (#1292). The
;; jolt.ffi/defining-libraries answers the same question without it.
;;
;; Once per symbol, not once per call. The emitted binding caches its address,
;; so a repeat would only appear if a caller resolved the same name again — and
;; a warning that repeats is a warning that gets filtered out.
;; Guarded by ffi-native-mu like every other global table here. A defcfn binding
;; resolves lazily on FIRST CALL, so two threads first-calling two duplicated
;; symbols race this writer-vs-writer — which faults inside the collector rather
;; than merely losing an entry. Probe and set are one critical section so the
;; "once per symbol" claim holds under the race too.
(define ffi-dup-reported (make-hashtable string-hash equal?))
(define (ffi-dup-claim! sym)      ; #t if THIS caller owns the report
  (jolt-with-mutex ffi-native-mu
    (cond ((hashtable-ref ffi-dup-reported sym #f) #f)
          (else (hashtable-set! ffi-dup-reported sym #t) #t))))
(define (ffi-report-duplicate! sym defs)
  (when (and (jolt-warnings?) (ffi-dup-claim! sym))
    (let ((p (current-error-port)))
      (display (string-append
                 "jolt.ffi: duplicate native symbol " sym " — defined by "
                 (number->string (length defs)) " declared libraries:\n")
               p)
      (for-each (lambda (d)
                  (display (string-append "  " (car d) "\n") p))
                defs)
      (display (string-append
                 "  Resolving against the first. This usually means a library was linked\n"
                 "  against another's STATIC archive and carries its own copy of that\n"
                 "  library's globals, which then never see the other copy's writes.\n"
                 "  Rebuild it against the shared library instead.\n")
               p)
      (flush-output-port p))))

;; dlsym `sym` across the registered native handles in declaration order. Returns
;; the address (positive integer) of the first hit, or #f when no handle has it
;; — the emitter then falls back to global name resolution. #f on Windows (no
;; registered handles).
;;
;; This is the probe: it looks only at what is loaded, and is what
;; ffi/find-symbol and ffi/dlsym-native answer with. A binding's first call goes
;; through jolt-ffi-dlsym-native below, which may also load pending libraries.
(define (ffi-dlsym-loaded sym)
  (let ((rs (jolt-ffi-native-resolvers sym)))
    (cond
      ((null? rs) #f)
      (else
       ;; Only walk the dedupe when more than one handle answered; the common
       ;; case (exactly one) skips it entirely.
       (when (pair? (cdr rs))
         (let ((defs (jolt-ffi-native-definers sym)))
           (when (pair? (cdr defs)) (ffi-report-duplicate! sym defs))))
       (cdar rs)))))

;; The address a defcfn's first call binds SYM to, or #f for the emitter's
;; global-name fallback.
;;
;; A symbol nothing loaded defines may be in a dependency's library that has not
;; loaded yet: those load on the first require of one of the dependency's
;; namespaces (loader.ss ldr-natives-for-file!), and an app can bind a library a
;; dependency ships without requiring any of them. So before answering #f, a
;; symbol the process cannot resolve globally either loads the pending ones and
;; looks again. A libc symbol resolves globally and never gets this far, and a
;; probe (ffi-dlsym-loaded) never does: only a call that would otherwise fail
;; with "no entry" pays for opening the pending libraries.
;;
;; When the symbol is still missing and a pending library failed to load on the
;; way, the call fails here naming that library, rather than with Chez's bare
;; "no entry", which said nothing of the library a built binary could not open.
;;
;; The pending table is the loader's, reached by name: gates load this file
;; without loader.ss, and there nothing is pending.
(define (jolt-ffi-dlsym-native sym)
  (or (ffi-dlsym-loaded sym)
      (and (not (sa-foreign-entry? sym))
           (let ((load-all (sa-baked-global 'ldr-natives-load-all!)))
             (and load-all
                  (begin (load-all) #t)
                  (or (ffi-dlsym-loaded sym)
                      (let* ((failures (sa-baked-global 'ldr-natives-fallback-failures))
                             (msgs (if failures (failures) '())))
                        (when (and (pair? msgs) (not (sa-foreign-entry? sym)))
                          (error 'foreign-procedure "~a"
                                 (apply string-append
                                        "no entry for \"" sym "\" — a dependency's native library that may define it did not load: "
                                        (let loop ((ms msgs))
                                          (cond ((null? ms) '())
                                                ((null? (cdr ms)) (list (car ms)))
                                                (else (cons (car ms) (cons "; " (loop (cdr ms))))))))))
                        #f)))))))

;; jolt.ffi/pointer-fn: the address a call through a C function pointer jumps
;; to (backend ffi-pointer-procedure-expr emits this ahead of each call). A NULL
;; pointer, or jolt nil standing for one, raises here rather than letting the
;; call branch to address zero and take the process down with it.
(define (jolt-ffi-function-pointer ptr)
  (let ((address (if (jolt-nil? ptr) 0 (jnum->exact ptr))))
    (if (eqv? address 0)
        (throw-jvm 'NullPointerException "jolt.ffi: null C function pointer")
        address)))

;; jolt.ffi/defining-libraries: one declared native per DISTINCT definition of
;; `sym`, in declaration order — the diagnostic to reach for when a native call
;; returns something impossible and nothing has raised. A correctly linked set
;; answers one entry however many libraries use the symbol; two entries means
;; two copies.
(define (jolt-ffi-defining-libraries sym)
  (make-pvec
   (list->vector
    (map car (jolt-ffi-native-definers (ffi-str-arg "symbol" sym))))))

;; --- foreign type keywords ---------------------------------------------------
;; The keyword type names jolt.ffi accepts (in foreign-fn signatures and the
;; memory accessors) map to Chez foreign types. Kept in one place so the backend
;; (compile-time, for foreign-procedure) and these accessors (runtime, for
;; foreign-ref/set!) agree — see ffi-types in jolt-core/jolt/backend_scheme.clj.
;; Exact scalar widths use native byte order. Signed and unsigned names at one
;; width expose the same stored bits; wire byte order remains an explicit codec
;; or htons/ntohs concern.
;;
;; A type keyword is resolved by name once and remembered by identity after:
;; the name chain below is a few dozen string compares by the time it reaches
;; :double, and it runs on every read-array, write-array and scalar access. The
;; memo is an immutable alist, replaced whole under a mutex and read without one
;; (a reader sees the old list or the new, both complete). Keywords are interned,
;; so the type names a program uses are a handful of objects; the cap keeps a
;; non-interned keyword, or a program minting type keywords, from growing it.
(define ffi-type-memo '())
(define ffi-type-memo-count 0)
(define ffi-type-memo-mu (make-mutex))
(define (ffi-type->chez kw)
  (let ((hit (and (keyword-t? kw) (assq kw ffi-type-memo))))
    (if hit
        (cdr hit)
        (let ((ct (ffi-type-name->chez kw)))
          (when (and (keyword-t? kw) (fx<? ffi-type-memo-count 64))
            (jolt-with-mutex ffi-type-memo-mu
              (unless (assq kw ffi-type-memo)
                (set! ffi-type-memo (cons (cons kw ct) ffi-type-memo))
                (set! ffi-type-memo-count (fx+ ffi-type-memo-count 1)))))
          ct))))
(define (ffi-type-name->chez kw)
  (let ((n (if (keyword-t? kw) (keyword-t-name kw) (ffi-str-arg "foreign type" kw))))
    (cond
      ((string=? n "int") 'int)
      ((string=? n "uint") 'unsigned-int)
      ((or (string=? n "int8") (string=? n "i8")) 'integer-8)
      ((or (string=? n "int16") (string=? n "short")) 'integer-16)
      ((or (string=? n "uint16") (string=? n "ushort")) 'unsigned-16)
      ((string=? n "int32") 'integer-32)
      ((string=? n "uint32") 'unsigned-32)
      ((string=? n "long") 'long)
      ((string=? n "ulong") 'unsigned-long)
      ((string=? n "int64") 'integer-64)
      ((string=? n "uint64") 'unsigned-64)
      ((string=? n "size_t") 'size_t)
      ((string=? n "ssize_t") 'ssize_t)
      ((string=? n "iptr") 'iptr)
      ((string=? n "uptr") 'uptr)
      ((string=? n "double") 'double)
      ((string=? n "float") 'float)
      ((or (string=? n "pointer") (string=? n "void*")) 'void*)
      ((string=? n "string") 'string)
      ((string=? n "void") 'void)
      ((or (string=? n "uint8") (string=? n "u8") (string=? n "byte")) 'unsigned-8)
      ((string=? n "char") 'char)
      ;; :bool answers a jolt-side marker rather than a Chez type. It is a
      ;; ONE-BYTE C boolean (C99 _Bool), so its WIDTH is unsigned-8 — but its
      ;; value is converted at the boundary, and a caller that saw only the
      ;; width would store 1 and read back 1 instead of true. Chez's own
      ;; `boolean` foreign type is int-sized and would be the wrong width.
      ((string=? n "bool") 'jolt-bool)
      (else (error #f (string-append "jolt.ffi: unknown foreign type :" n))))))
;; The Chez type that carries a jolt foreign type's BITS — what sizeof and the
;; raw block moves want, with :bool's marker resolved to its one byte.
(define (ffi-chez-width ct) (if (eq? ct 'jolt-bool) 'unsigned-8 ct))

;; --- :string <-> NULL ---------------------------------------------------------
;; Chez's `string` foreign type already carries NULL in both directions, spelled
;; #f: passing #f sends a null char*, and a C function returning NULL comes back
;; as #f. jolt's own nil is a distinct sentinel, so without these two the boundary
;; leaks Scheme: passing nil raised "invalid foreign-procedure argument
;; #[jolt-nil-v1]", and a NULL return surfaced in Clojure as false rather than nil.
;;
;; Named for the direction of the CONVERSION, not for the position it sits on,
;; because the two forms invert each other. A foreign-fn calls out to C, so its
;; :string arguments convert jolt->c and its :string result converts c->jolt. A
;; foreign-callable is called BY C, so the roles swap: its :string arguments
;; convert c->jolt and its :string result converts jolt->c. Position-relative
;; names ("arg"/"ret") read backwards on one of the two.
;;
;; jolt->c validates rather than passing the odd value through, because `string`
;; is the ONE foreign type that takes a non-string quietly. Chez rejects #t, an
;; integer, a symbol and a bytevector in a `string` position, and rejects #f in
;; every other position — argument, result and foreign-set! alike. So #f in a
;; `string` position is the single hole in the boundary's type checking, and what
;; falls through it lands on precisely the value C reads as "absent": a `when`
;; that did not fire, a predicate result, a `boolean` of a missing key, silently
;; becomes NULL. A boolean belongs in a :bool position, never here — nil is how
;; NULL is spelled. Naming the whole non-string set in one jolt-level error
;; also beats Chez's "invalid foreign-procedure argument #[...]" for the rest.
;;
;; c->jolt needs no such check: its input comes from Chez. The position is
;; declared u8*, not `string`, so what arrives is the octets up to the NUL, or #f
;; for NULL, and they decode as ptr->string's do. Chez's `string` decodes with
;; utf8->string, which drops a leading BOM.
(define (jolt-ffi-string->c x)
  (cond ((string? x) x)                 ; the common path, one test
        ((jolt-nil? x) #f)              ; nil IS NULL, in both directions
        (else (throw-jvm 'IllegalArgumentException
                         (string-append "jolt.ffi: :string got " (jolt-pr-str x)
                                        " — NULL is spelled nil")))))
(define (jolt-ffi-c->string x) (if x (utf8-bytes->string x) jolt-nil))

;; A foreign-fn's :string ARGUMENT travels as u8*. Chez's own `string` type copies
;; into a movable heap bytevector, and a C function that calls back into jolt
;; (bsearch's comparator, a GTK signal) can see a collection move it while C
;; still holds the pointer. So the octets go into an immobile bytevector with a
;; NUL. The emitted call keeps it live until C returns (keep-live in
;; jolt/backend_scheme/ffi.clj), since C's copy of the address doesn't count as
;; a reference.
(define (jolt-ffi-string-arg x)
  (cond ((string? x) (sa-immobile-cstring x))
        ((jolt-nil? x) #f)
        (else (jolt-ffi-string->c x))))

;; --- foreign memory ----------------------------------------------------------
;; alloc returns a pointer (integer address). The caller frees it. read/write take
;; a type keyword and an optional byte offset.
(define (ffi-alloc nbytes) (sa-foreign-alloc (jnum->exact nbytes)))
;; ZEROED allocation, in one block move. An arena hands out zeroed memory (as
;; babashka.ffi/alloc does), because a struct a caller only partly fills is the
;; ordinary case and malloc's leftovers in the rest of it are a C-visible bug
;; that reproduces only under load. The fill is in place: a zeroed bytevector to
;; copy from would put the block's whole size on the heap as garbage, which for a
;; 64 KB block was most of the 6 us an alloc took.
(define (ffi-calloc nbytes)
  (let* ((n (jnum->exact nbytes)) (p (sa-foreign-alloc n)))
    (when (> n 0) (sa-foreign-zero! p n))
    p))
(define (ffi-free ptr) (sa-foreign-free (jnum->exact ptr)) jolt-nil)
;; --- :bool <-> a one-byte C boolean -----------------------------------------
;; Named for the direction of the CONVERSION, like the :string pair above, and
;; used from the same three places: the emitted foreign-procedure, the emitted
;; foreign-callable, and these accessors. jolt TRUTHINESS decides the byte, so
;; nil and false send 0 and every other value sends 1 — a C predicate reads back
;; as true/false rather than as the truthy number 0.
;;
;; A number is the exception, and it is rejected. 0 is truthy, so a C-style
;; `(if on? 1 0)` or a literal 0 for false would otherwise send true with no
;; error, the same silent wrong value that `false` in a :string position is.
(define (jolt-ffi-bool->c v)
  (cond ((or (jolt-nil? v) (eq? v #f)) 0)
        ((jolt-number? v)
         (throw-jvm 'IllegalArgumentException
                    (string-append "jolt.ffi: :bool got the number " (jolt-pr-str v)
                                   ", and 0 is truthy, so pass true or false")))
        (else 1)))
(define (jolt-ffi-c->bool raw) (not (eqv? (jnum->exact raw) 0)))
;; --- :float/:double <- a java.lang.Float -------------------------------------
;; (float x) answers a java.lang.Float, a jfloat record, and a Chez float or
;; double position takes only a flonum: passing one raised "invalid
;; foreign-procedure argument". Every place a jolt value crosses into C as a
;; float or double unboxes it here, as jolt-double does — an argument, a
;; callable's result, a write, a bare :& tail. Any other value passes through
;; unchanged, so a wrong one still meets Chez's own check.
(define (jolt-ffi-float->c x) (if (jfloat? x) (jfloat-fl x) x))
;; The other direction: a C float reaches Clojure on the JVM as a
;; java.lang.Float, so a :float result, a read of :float and a :float callback
;; argument box the flonum Chez hands over (make-jfloat; it is already single
;; precision, and the emitter calls the constructor itself). A :double stays a
;; double.
;; read/write take the type, then the OFFSET LAST — the babashka.ffi order, so
;; (write p t v) and (write p t v offset) are one binding in both APIs. The jolt
;; wrapper in stdlib/jolt/ffi.clj supplies the offset and resolves a layout or a
;; place before it gets here; these two see a scalar type keyword and nothing
;; else.
(define ffi-read
  (case-lambda
    ((ptr ty) (ffi-read* ptr ty 0))
    ((ptr ty off) (ffi-read* ptr ty off))))
(define (ffi-read* ptr ty off)
  (let ((ct (ffi-type->chez ty)))
    (cond
      ((eq? ct 'jolt-bool)
       (jolt-ffi-c->bool (sa-foreign-ref 'unsigned-8 (jnum->exact ptr) (jnum->exact off))))
      ((eq? ct 'float)
       (make-jfloat (sa-foreign-ref 'float (jnum->exact ptr) (jnum->exact off))))
      (else (sa-foreign-ref ct (jnum->exact ptr) (jnum->exact off))))))
(define ffi-write
  (case-lambda
    ((ptr ty val) (ffi-write* ptr ty val 0))
    ((ptr ty val off) (ffi-write* ptr ty val off))))
(define (ffi-write* ptr ty val off)
  (let ((ct (ffi-type->chez ty)))
    (cond
      ((eq? ct 'jolt-bool)
       (sa-foreign-set! 'unsigned-8 (jnum->exact ptr) (jnum->exact off) (jolt-ffi-bool->c val)))
      ((memq ct '(float double))
       (sa-foreign-set! ct (jnum->exact ptr) (jnum->exact off) (jolt-ffi-float->c val)))
      (else (sa-foreign-set! ct (jnum->exact ptr) (jnum->exact off) val))))
  jolt-nil)
;; sizeof a foreign type (for laying out structs / arrays).
(define (ffi-sizeof ty) (sa-foreign-sizeof (ffi-chez-width (ffi-type->chez ty))))
(define (ffi-null? ptr) (and (number? ptr) (= (jnum->exact ptr) 0)))
(define ffi-null 0)

;; (copy src dst n) -> nil. The block travels through ONE bytevector, so this is
;; memmove rather than memcpy: overlapping regions copy correctly in either
;; direction, which is what a caller shifting bytes inside a buffer needs.
(define (ffi-copy src dst n)
  (let* ((n (jnum->exact n)) (bv (make-bytevector n)))
    (when (> n 0)
      (sa-foreign-bytes-ref! (jnum->exact src) bv n)
      (sa-foreign-bytes-set! (jnum->exact dst) bv n))
    jolt-nil))

;; --- buffer I/O (known length) ----------------------------------------------
;; Every one of these moves the block in ONE sa-foreign-bytes-ref!/-set! call
;; and does any per-element work (signed-byte fold, UTF-8 decode) on the Scheme
;; side. A byte at a time across the foreign boundary costs ~30ns each — an
;; order of magnitude more than the same loop over a bytevector — so a 64K
;; socket read used to spend ~2ms in the copy alone.

;; The n octets at address p as text. utf8-bytes->string (natives-str.ss) is the
;; decoder (String. bytes) runs on, so foreign text and a byte-array's agree: a
;; leading BOM is U+FEFF, which Chez's own utf8->string drops, and what is not
;; UTF-8 is U+FFFD. Neither decoder raises.
(define (ffi-octets->string p n)
  (let ((bv (make-bytevector n)))
    (sa-foreign-bytes-ref! p bv n)
    (utf8-bytes->string bv)))
;; read n bytes at ptr as a string — for a socket recv buffer and similar
;; fixed-length reads.
(define (ffi-read-bytes ptr n) (ffi-octets->string (jnum->exact ptr) (jnum->exact n)))
;; write a string's UTF-8 bytes into ptr (no NUL terminator); return the count.
(define (ffi-write-bytes ptr s)
  (let* ((bv (string->utf8 (ffi-str-arg "write-bytes value" s))) (n (bytevector-length bv)) (p (jnum->exact ptr)))
    (sa-foreign-bytes-set! p bv n)
    n))
(def-var! "jolt.ffi" "read-bytes" ffi-read-bytes)
(def-var! "jolt.ffi" "write-bytes" ffi-write-bytes)
;; …and under the reserved __ names, for the same reason as __read-array below:
;; stdlib/jolt/ffi.clj DEFINES read-bytes and write-bytes over these — to carry
;; the :doc/:arglists the Scheme side cannot attach, and so that write-bytes can
;; route a byte-array argument to the raw block move instead of rendering it
;; with `str` — so each needs a name its own definition has not taken.
(def-var! "jolt.ffi" "__read-bytes" ffi-read-bytes)
(def-var! "jolt.ffi" "__write-bytes" ffi-write-bytes)

;; --- byte-array buffer I/O (binary-faithful) --------------------------------
;; Move raw bytes between a jolt byte-array (jolt-array kind 'byte) and foreign
;; memory, byte-exact (no UTF-8 / latin1 decode) — for socket recv/send and the
;; zlib / OpenSSL buffers an HTTP client passes through. read-array returns a
;; fresh byte-array of n bytes; read-into! fills an EXISTING one (so a caller
;; that knows the total length up front reads a stream into one buffer instead
;; of regrowing an accumulator per chunk); write-array copies a byte-array's
;; bytes — all of them, or a slice — into ptr and returns the count. Foreign
;; memory is unsigned octets and a byte-array element is a signed byte — the same
;; fold ja-bv->bytes! / ja-bytes->bv! (natives-array.ss) own for every other
;; raw-byte seam, and a straight block move now that both sides are bytevectors.
;; A negative count is the JVM's NegativeArraySizeException, as (byte-array -1)
;; is, rather than the bytevector constructor's own complaint.
(define (ffi-check-array-count n)
  (when (< n 0) (throw-jvm 'NegativeArraySizeException (number->string n))))
(define (ffi-read-array ptr n)
  (let* ((n (jnum->exact n)) (p (jnum->exact ptr))
         (bv (begin (ffi-check-array-count n) (make-bytevector n))))
    (sa-foreign-bytes-ref! p bv n)
    (na-bv->bytearray bv)))

;; (read-into! ptr arr off n) -> n. Copy n bytes at ptr into arr starting at off
;; (the java.io.InputStream/read argument order). Throws rather than writing out
;; of bounds — a short read that silently truncated would corrupt the buffer.
;; The checks shared by the two byte moves, made before anything is copied. These
;; moves can be as small as a byte, so the ordinary case stays in line: a fixnum
;; needs no conversion, and one that is not a number at all reaches the range
;; error as it is rather than jnum->exact's complaint about it.
(define-syntax ffi-byte-index
  (syntax-rules ()
    ((_ x) (cond ((fixnum? x) x) ((number? x) (jnum->exact x)) (else x)))))
(define (ffi-byte-range-error who arr off n)
  (if (and (jolt-array? arr) (eq? (jolt-array-kind arr) 'byte))
      (ffi-typed-range-error who off n (ja-len arr))
      (jolt-throw (jolt-ex-info (string-append "jolt.ffi/" who ": expected a byte-array")
                                (jolt-hash-map (jolt-keyword "array") arr)))))
(define-syntax ffi-check-byte-range
  (syntax-rules ()
    ((_ who arr off n)
     (unless (and (jolt-array? arr) (eq? (jolt-array-kind arr) 'byte)
                  (ffi-typed-range-ok? off n (ja-len arr)))
       (ffi-byte-range-error who arr off n)))))

;; A scoped interior pointer into a byte-array's bytevector backing. The range
;; is validated before the object is pinned or the receiver runs. The pointer
;; belongs only to this dynamic extent: native code must not retain it, and a
;; caller using it for nonblocking I/O must release the scope before parking for
;; readiness. lock-object keeps the backing stable across allocations and a GC;
;; nested scopes are safe because Chez counts locks. A counted runtime lock also
;; keeps a fiber on its carrier and makes an attempted park fail before the
;; scheduler commits it; otherwise timer preemption could leave this wind before
;; the receiver even begins. The retirement guard is essential: re-entering a
;; captured continuation would otherwise resume with the address computed before
;; the backing was unlocked and possibly moved.
(define (ffi-with-locked-byte-range who arr off n receive arg)
  (let ((off (ffi-byte-index off)) (n (ffi-byte-index n)))
    (ffi-check-byte-range who arr off n)
    (let ((bv (jolt-array-vec arr)) (retired? #f))
      ;; jolt-locks-enter! is the masked edge: preemption cannot land between
      ;; pinning the backing and installing the cleanup wind. If pinning itself
      ;; fails, balance the count before propagating the failure.
      (jolt-locks-enter!)
      (guard (e (#t (jolt-locks-exit!) (raise e)))
        (sa-lock-object bv))
      (dynamic-wind
        (lambda ()
          (when retired?
            (throw-jvm 'IllegalStateException
                       "jolt.ffi: scoped byte-array pointer continuation cannot be re-entered")))
        (lambda ()
          (receive (+ (object->reference-address bv) off) n arg))
        (lambda ()
          (set! retired? #t)
          ;; Dropping the runtime count is the final cleanup even if an internal
          ;; unlock failure is raised.
          (dynamic-wind
            void
            (lambda () (sa-unlock-object bv))
            (lambda () (jolt-locks-exit!))))))))

(define (ffi-invoke-byte-array-pointer p n f) (jolt-invoke2 f p n))
(define (ffi-with-byte-array-pointer-range arr off n f)
  (ffi-with-locked-byte-range "with-byte-array-pointer" arr off n
                              ffi-invoke-byte-array-pointer f))
(define ffi-with-byte-array-pointer
  (case-lambda
    ((arr f)
     ;; Let the range helper report the ordinary expected-byte-array error. The
     ;; zero here is observed only for an invalid value; a valid array supplies
     ;; its complete length.
     (ffi-with-byte-array-pointer-range
       arr 0 (if (and (jolt-array? arr) (eq? (jolt-array-kind arr) 'byte))
                 (ja-len arr) 0)
       f))
    ((arr off n f)
     (ffi-with-byte-array-pointer-range arr off n f))))

;; Two Linux64 iovecs followed by an msghdr. Use the pointer-loan machinery
;; for all three bytevectors so scheduler masking and cleanup are identical
;; to any other managed-pointer call.
(define ffi-sendmsg2-c
  (and (eq? (sa-os-family) 'linux)
       (= 8 (sa-foreign-sizeof 'void*))
       (jolt-foreign-proc-safe "sendmsg" '(int void* int) 'ssize_t)))

(define (ffi-sendmsg2-nonblocking fd arr0 off0 len0 arr1 off1 len1 flags)
  (unless ffi-sendmsg2-c
    (throw-jvm 'UnsupportedOperationException "sendmsg2 requires 64-bit Linux"))
  (let* ((descriptor (make-bytevector 88 0))
         (descriptor-array (make-jolt-array descriptor 'byte))
         (fd (jnum->exact fd))
         (flags (jnum->exact flags)))
    (ffi-with-locked-byte-range "sendmsg2" arr0 off0 len0
      (lambda (p0 n0 _)
        (ffi-with-locked-byte-range "sendmsg2" arr1 off1 len1
          (lambda (p1 n1 _)
            (ffi-with-locked-byte-range "sendmsg2" descriptor-array 0 88
              (lambda (message _n _)
                (bytevector-u64-native-set! descriptor 0 p0)
                (bytevector-u64-native-set! descriptor 8 n0)
                (bytevector-u64-native-set! descriptor 16 p1)
                (bytevector-u64-native-set! descriptor 24 n1)
                (bytevector-u64-native-set! descriptor 48 message)
                (bytevector-u64-native-set! descriptor 56 2)
                (let-values (((sent errno)
                              (io-call+errno
                                (ffi-sendmsg2-c fd (+ message 32) flags))))
                  (jolt-vector sent errno)))
              #f))
          #f))
      #f)))

(def-var! "jolt.ffi" "__sendmsg2-nonblocking" ffi-sendmsg2-nonblocking)

(define (ffi-read-into! ptr arr off n)
  (let* ((n (ffi-byte-index n)) (off (ffi-byte-index off)) (p (jnum->exact ptr)))
    (ffi-check-byte-range "read-into!" arr off n)
    (let ((bv (make-bytevector n)))
      (sa-foreign-bytes-ref! p bv n)
      (ja-bv->bytes! bv 0 arr off n)
      n)))

(define ffi-write-array
  (case-lambda
    ((ptr arr) (ffi-write-array ptr arr 0 (if (jolt-array? arr) (ja-len arr) 0)))
    ((ptr arr off n)
     (let* ((n (ffi-byte-index n)) (off (ffi-byte-index off)) (p (jnum->exact ptr)))
       (ffi-check-byte-range "write-array" arr off n)
       (let ((bv (make-bytevector n)))
         (ja-bytes->bv! arr off bv 0 n)
         (sa-foreign-bytes-set! p bv n))
       n))))
(def-var! "jolt.ffi" "read-array" ffi-read-array)
(def-var! "jolt.ffi" "read-into!" ffi-read-into!)
(def-var! "jolt.ffi" "write-array" ffi-write-array)
(def-var! "jolt.ffi" "with-byte-array-pointer" ffi-with-byte-array-pointer)
;; …and under the reserved names, for the same reason as __read/__write below:
;; stdlib/jolt/ffi.clj defines read-array, write-array, read-into! and
;; with-byte-array-pointer over these to add typed forms or public metadata, so
;; it needs a name for the primitive its own definition has not taken.
(def-var! "jolt.ffi" "__read-array" ffi-read-array)
(def-var! "jolt.ffi" "__write-array" ffi-write-array)
(def-var! "jolt.ffi" "__read-into!" ffi-read-into!)
(def-var! "jolt.ffi" "__with-byte-array-pointer" ffi-with-byte-array-pointer)

;; --- typed array moves ------------------------------------------------------
;; The wider widths of read-array / write-array / read-into!: block copies
;; through a bytevector, decoded into (or encoded out of) the array's own
;; backing — an flvector for float/double, an fxvector for the integer types.
;; The per-element alternative, a foreign-ref with a type converted from its
;; keyword at every element, is ~125ns an element against 1-3ns for this. `type`
;; is the carrier's :read-type (stdlib/jolt/ffi.clj's array-carrier stays the
;; one place that picks the element type), so it is one of :double :float
;; :int64 :int32 :int16.
;;
;; The host fills or drains an array it is HANDED and never builds one: a fresh
;; read-array is the carrier's constructor and then this fill, in the stdlib, so
;; the array's shape and its pinning stay natives-array.ss's business. It takes
;; the array rather than its backing because a fill can REPLACE the backing: an
;; :int64 past the fixnum range widens a long-array as aset widens it.
;;
;; The arm is picked by the BACKING, not the array's class. :float and :double
;; each move against either flvector-backed array, as write-array has always
;; written either from either: a :float widens exactly into a double-array, and
;; a :double rounds to single into a float-array, the value aset stores there.
;;
;; The copy moves at most ffi-typed-chunk-bytes at a time through one reused
;; bytevector, so a large array costs its own backing and no more: a single
;; temporary the size of the whole block would double the peak of a 100MB read.
;; The chunk is all a read-into! or a write-array allocates, so it is kept to a
;; page: 1KB, 4KB and 64KB chunks measure the same speed to within noise.
;;
;; After the range check each float element is moved with the unchecked
;; adapter primitives (sa-uflvector-*, sa-ubytevector-ieee-*): the check proves
;; start+n is within the backing, i steps from 0 below k <= per, and the chunk
;; bytevector is (min n per) elements long. That matters beyond the bounds
;; checks: through the checked single-float pair every :float element boxed a
;; 16-byte flonum on its way through (96KB for 6000 of them), and unchecked it
;; boxes nothing.
(define ffi-typed-chunk-bytes 4096)

;; Walk n elements of WIDTH bytes through one bytevector BV, a chunk of K of
;; them at a time starting at element BASE. Per chunk: BEFORE, then BODY once
;; per element with AT its byte offset in BV and IDX its index in [0, n), then
;; AFTER. Syntax, so each arm below is one straight loop with no procedure call
;; per element.
(define-syntax ffi-typed-chunks
  (syntax-rules ()
    ((_ (n width bv base k) (at idx) before body after)
     (let* ((per (fxquotient ffi-typed-chunk-bytes width))
            (bv (make-bytevector (fx* (fxmin n per) width))))
       (let chunk ((base 0))
         (when (fx< base n)
           (let ((k (fxmin per (fx- n base))))
             before
             (do ((i 0 (sa-ufx+ i 1))) ((sa-ufx=? i k))
               (let ((at (fx* i width)) (idx (sa-ufx+ base i))) body))
             after
             (chunk (fx+ base k)))))))))

;; n elements of WIDTH at p, decoded by BODY (with AT and J, the array index).
(define-syntax ffi-fill-chunks
  (syntax-rules ()
    ((_ p n start width (bv at j) body)
     (ffi-typed-chunks (n width bv base k) (at idx)
       (sa-foreign-bytes-ref! (+ p (fx* base width)) bv (fx* k width))
       (let ((j (sa-ufx+ start idx))) body)
       (void)))))

;; n elements encoded by BODY (with AT and J) into BV, then stored at p.
(define-syntax ffi-drain-chunks
  (syntax-rules ()
    ((_ p n start width (bv at j) body)
     (ffi-typed-chunks (n width bv base k) (at idx)
       (void)
       (let ((j (sa-ufx+ start idx))) body)
       (sa-foreign-bytes-set! (+ p (fx* base width)) bv (fx* k width))))))

;; An integer decode. An element that is not a fixnum — an :int64 past 61
;; bits, or an :int32 past 30 on a 32-bit Chez — goes through ja-set!, which
;; widens the backing once, exactly as aset does; v follows the backing, so
;; every element after it goes the same way.
(define-syntax ffi-fill-ints!
  (syntax-rules ()
    ((_ p arr v n start width ref)
     (ffi-fill-chunks p n start width (bv at j)
       (let ((x (ref bv at)))
         (if (and (fixnum? x) (fxvector? v))
             (fxvector-set! v j x)
             (begin (ja-set! arr j x) (set! v (jolt-array-vec arr)))))))))

(define (ffi-typed-range-ok? start n cap)
  (and (fixnum? start) (fixnum? n) (fx>= start 0) (fx>= n 0) (fx<= n (fx- cap start))))
(define (ffi-typed-range-error who start n cap)
  (jolt-throw (jolt-ex-info (string-append "jolt.ffi/" who ": range outside the array")
                            (jolt-hash-map (jolt-keyword "index") start
                                           (jolt-keyword "length") n
                                           (jolt-keyword "capacity") cap))))

;; (__read-into-typed! ptr type arr start n) -> n, having filled
;; arr[start, start+n) from n elements of TYPE at ptr. An integer type fills
;; the array read-array answers for it, since a narrower one could not hold its
;; values; :float and :double fill either float array. A range outside the
;; array, or an array that cannot hold the type, throws before anything is read.
(define (ffi-read-into-typed! ptr type arr start n)
  (let* ((ct (ffi-type->chez type))
         (kind (and (jolt-array? arr) (jolt-array-kind arr)))
         (start (jnum->exact start)) (n (jnum->exact n)))
    (unless (case ct
              ((double float) (memq kind '(double float)))
              ((integer-64) (eq? kind 'long))
              ((integer-32) (eq? kind 'int))
              ((integer-16) (eq? kind 'short))
              (else #f))
      (jolt-throw (jolt-ex-info "jolt.ffi/read-into!: the array cannot hold elements of this type"
                                (jolt-hash-map (jolt-keyword "type") type))))
    (let ((cap (ja-len arr)))
      (unless (ffi-typed-range-ok? start n cap)
        (ffi-typed-range-error "read-into!" start n cap)))
    (let ((p (jnum->exact ptr)) (v (jolt-array-vec arr)))
      (case ct
        ((double)
         (cond
           ((not (flvector? v))         ; not built by this runtime's constructors
            (ffi-fill-chunks p n start 8 (bv at j)
              (ja-set! arr j (let ((x (bytevector-ieee-double-native-ref bv at)))
                               (if (eq? kind 'float) (flsingle x) x)))))
           ((eq? kind 'float)
            (ffi-fill-chunks p n start 8 (bv at j)
              (sa-uflvector-set! v j (flsingle (sa-ubytevector-ieee-double-native-ref bv at)))))
           (else
            (ffi-fill-chunks p n start 8 (bv at j)
              (sa-uflvector-set! v j (sa-ubytevector-ieee-double-native-ref bv at))))))
        ((float)
         (if (flvector? v)
             (ffi-fill-chunks p n start 4 (bv at j)
               (sa-uflvector-set! v j (sa-ubytevector-ieee-single-native-ref bv at)))
             (ffi-fill-chunks p n start 4 (bv at j)
               (ja-set! arr j (bytevector-ieee-single-native-ref bv at)))))
        ((integer-64) (ffi-fill-ints! p arr v n start 8 bytevector-s64-native-ref))
        ((integer-32) (ffi-fill-ints! p arr v n start 4 bytevector-s32-native-ref))
        ((integer-16) (ffi-fill-ints! p arr v n start 2 bytevector-s16-native-ref))))
    n))

;; (__write-array-typed ptr type arr start n) -> n, having written
;; arr[start, start+n), or #f when arr is not a jolt array with an unboxed
;; backing of the type's family (a vector, a promoted long array, a
;; double-array written as :int32), which the caller's element loop handles as
;; it always has. The BITS land as they are, as write-array-element writes
;; them: an integer keeps its low width*8 bits. The 32-bit mask is a
;; bitwise-and rather than an fxlogand: #xffffffff is not a fixnum on a 32-bit
;; Chez.
(define (ffi-write-array-typed ptr type arr start n)
  (and (jolt-array? arr)
       (let* ((ct (ffi-type->chez type)) (v (jolt-array-vec arr))
              (start (jnum->exact start)) (n (jnum->exact n)))
         (let ((cap (ja-len arr)))
           (unless (ffi-typed-range-ok? start n cap)
             (ffi-typed-range-error "write-array" start n cap)))
         (let ((p (jnum->exact ptr)))
           (case ct
             ((double)
              (and (flvector? v)
                   (begin (ffi-drain-chunks p n start 8 (bv at j)
                            (sa-ubytevector-ieee-double-native-set! bv at (sa-uflvector-ref v j)))
                          n)))
             ((float)
              (and (flvector? v)
                   (begin (ffi-drain-chunks p n start 4 (bv at j)
                            (sa-ubytevector-ieee-single-native-set! bv at (sa-uflvector-ref v j)))
                          n)))
             ((integer-64)
              (and (fxvector? v)
                   (begin (ffi-drain-chunks p n start 8 (bv at j)
                            (bytevector-s64-native-set! bv at (fxvector-ref v j)))
                          n)))
             ((integer-32)
              (and (fxvector? v)
                   (begin (ffi-drain-chunks p n start 4 (bv at j)
                            (bytevector-u32-native-set! bv at (bitwise-and (fxvector-ref v j) #xffffffff)))
                          n)))
             ((integer-16)
              (and (fxvector? v)
                   (begin (ffi-drain-chunks p n start 2 (bv at j)
                            (bytevector-u16-native-set! bv at (fxlogand (fxvector-ref v j) #xffff)))
                          n)))
             (else #f))))))
(def-var! "jolt.ffi" "__read-into-typed!" ffi-read-into-typed!)
(def-var! "jolt.ffi" "__write-array-typed" ffi-write-array-typed)

;; --- string / bytevector marshaling ------------------------------------------
;; A C string result already comes back as a jolt string (the `string` foreign
;; type). For a `void*` that points at a NUL-terminated C string, read it here.
;;
;; A LIMIT bounds the scan: without one this walks to the first NUL wherever it
;; is, which on a buffer that has none reads past the allocation and can stop
;; the process. With one, a missing NUL inside `limit` bytes raises instead —
;; the caller knows how big the buffer is, so it can say so.
(define ffi-ptr->string
  (case-lambda
    ((ptr) (ffi-ptr->string* ptr #f))
    ((ptr limit)
     (ffi-ptr->string* ptr (if (jolt-nil? limit) #f (jnum->exact limit))))))
(define (ffi-ptr->string* ptr limit)
  (if (ffi-null? ptr) jolt-nil
      (let ((p (jnum->exact ptr)))
        (let loop ((i 0))
          (cond
            ((and limit (>= i limit))
             (jolt-throw (jolt-ex-info
                           "jolt.ffi/ptr->string: no NUL byte within the limit"
                           (jolt-hash-map (jolt-keyword "limit") limit))))
            ((eqv? 0 (sa-foreign-ref 'unsigned-8 p i)) (ffi-octets->string p i))
            (else (loop (+ i 1))))))))
;; Copy a jolt string's UTF-8 bytes into a freshly alloc'd NUL-terminated buffer;
;; the caller frees it. Returns the pointer.
;;
;; nil answers NULL, allocating nothing, so it round-trips against ptr->string
;; above — which has always read NULL back as nil. Before this the pair lost the
;; distinction in one direction: nil went through jolt-str-piece, which
;; renders it "", so it came back as "" and an absent string was indistinguishable
;; from a present empty one. "" itself still allocates its one NUL byte and still
;; reads back as "", which is what keeps the two answers apart.
;;
;; Every value that is not nil keeps going through jolt-str-piece, the `str`
;; coercion: with-c-string documents "Copy VALUE", not "copy a string", and
;; with-c-string-array maps over arbitrary values. Only nil is special, for the
;; same reason it is special in a :string position — it is what jolt spells
;; absence with, and NULL is what C spells it with.
;;
;; NULL is safe for both callers to free: free(NULL) is a defined no-op, and
;; ffi/free reaches it through Chez's foreign-free, which accepts 0.
;; The octets string->ptr copies for a non-nil value. A BYTE-ARRAY is data and
;; copies its own octets, the rule write-bytes follows (#1101): rendering it with
;; `str` allocated the characters of "#object[[B]" in place of its bytes, and the
;; size accounting above agreed with the wrong copy. Every other value is the
;; UTF-8 of its `str` form.
(define (ffi-value-octets s)
  (if (na-bytes? s)
      (let* ((n (ja-len s)) (bv (make-bytevector n)))
        (ja-bytes->bv! s 0 bv 0 n)
        bv)
      (string->utf8 (jolt-str-piece s))))

(define (ffi-string->ptr s)
  (if (jolt-nil? s)
      ffi-null
      (ffi-octets->ptr (ffi-value-octets s))))
;; One block move plus the terminator: a store a byte is ~30ns each across the
;; boundary, the cost this file's buffer-I/O section exists to avoid.
(define (ffi-octets->ptr bv)
  (let* ((n (bytevector-length bv))
         (p (sa-foreign-alloc (+ n 1))))
    ;; free on a mid-copy throw — the caller only ever sees a whole buffer
    (guard (e (#t (guard (_ (#t #f)) (sa-foreign-free p)) (raise e)))
      (when (> n 0) (sa-foreign-bytes-set! p bv n))
      (sa-foreign-set! 'unsigned-8 p n 0)
      p)))

;; The same with the block's size recorded, the NUL included, which only this knows
;; without encoding the string again.
(define (ffi-string->sized-ptr s)
  (if (jolt-nil? s)
      ffi-null
      (let ((bv (ffi-value-octets s)))
        (jolt-ffi-remember-size! (ffi-octets->ptr bv) (+ 1 (bytevector-length bv))))))

;; --- bare :& — per-call variadic tail inference ------------------------------
;; babashka.ffi's BARE :& is one binding serving every tail shape: no types
;; follow the marker, and each call's tail is read off the values it is given.
;;
;;   (ffi/defcfn c-open "open" [:string :int :&] :int)
;;   (c-open path O_RDONLY)        ; empty tail
;;   (c-open path flags #o644)     ; one-int tail, same binding
;;
;; A Chez foreign-procedure has its argument and result types fixed when it is
;; COMPILED, so a call has nothing to compile a new one from. The binding is
;; therefore a DISPATCHER over a cache of compiled procedures, one per observed
;; tail shape, rather than a single procedure: on a miss it builds the
;; foreign-procedure for that shape by eval'ing the form — jolt carries its own
;; compiler, in a `jolt build --release` binary too — and keeps it.
;;
;; Three carriers, as in babashka.ffi, which is what keeps the shape space small:
;; integers, pointers, booleans and nil travel as 64-bit integers; C's default
;; argument promotions send floats as doubles, and a ratio with them; strings as
;; C strings. A tail of length k has 3^k shapes — too many to emit eagerly, few
;; enough that a program hits one or two.
;;
;; COST, measured end to end from jolt against a do-nothing C variadic on Chez
;; 10.4.1 (a fixed binding to the same callee is 20ns, a declared tail 20.4ns):
;;
;;     bare, no tail        26.5ns        bare, one-value tail   34ns
;;     bare, two-value tail 41.5ns        compile, per shape     ~0.8ms once
;;
;; So a bare marker costs about +13ns and 1.6x a declared tail, against the
;; "roughly twice as fast" babashka.ffi's own guide gives for declaring one.
;; Getting there took three things, each measured rather than assumed:
;;
;;   - COMPILE the form, do not interpret it. Interpreting builds 2.5x faster
;;     (0.32ms) and then calls 3x SLOWER for the life of the process (22.9
;;     against 6.9ns at the raw Chez level).
;;   - Let the emitted binding be a case-lambda with arity-specialized arms
;;     rather than a rest-argument lambda, so a short tail allocates no list,
;;     is not walked twice, and is not spread back with `apply`. Worth 12ns of
;;     the 36ns a rest lambda cost.
;;   - Test for a fixnum FIRST in the carrier and the marshaller, and scan the
;;     cache with eq? over fixnum keys instead of assv. Worth another 10ns.
;;
;; An alist beats a hashtable at the one to three entries a binding really has
;; (8.2 against 11.5ns), and the one-entry inline cache in front of it answers
;; the monomorphic case without walking at all.
;;
;; Resolution is a declared :jolt/native's own dlopen handle first and the
;; process-global table second, which is what every other binding does and what
;; both spellings of the marker now do.

;; #(name fixed-types ret-type fixed-count capture? entries mutex last)
;;
;; `last` is a one-entry inline cache: the (key . proc) pair the previous call
;; used. Almost every binding is monomorphic — one call site, one tail shape —
;; so this answers before the list is walked at all. It holds the PAIR in a
;; single slot rather than a key and a procedure in two: two slots could be read
;; torn under concurrency, pairing one shape's key with another shape's
;; procedure, and calling a foreign procedure with the wrong argument types
;; corrupts memory rather than raising. One slot is one word, so a reader sees
;; either the old pair or the new one.
(define (jolt-ffi-varargs-cache name fixed-types ret-type fixed-count capture?)
  (vector name fixed-types ret-type fixed-count capture? '() (make-mutex) #f))
(define (ffi-vc-name vc)        (vector-ref vc 0))
(define (ffi-vc-fixed-types vc) (vector-ref vc 1))
(define (ffi-vc-ret vc)         (vector-ref vc 2))
(define (ffi-vc-fixed-count vc) (vector-ref vc 3))
(define (ffi-vc-capture? vc)    (vector-ref vc 4))
(define (ffi-vc-entries vc)     (vector-ref vc 5))
(define (ffi-vc-entries! vc e)  (vector-set! vc 5 e))
(define (ffi-vc-mutex vc)       (vector-ref vc 6))
(define (ffi-vc-last vc)        (vector-ref vc 7))
(define (ffi-vc-last! vc e)     (vector-set! vc 7 e))

;; The carrier a tail value travels in, as a small integer: 0 = 64-bit integer,
;; 1 = double, 2 = C string. `integer?` is true of 3.0, so the flonum test comes
;; first; an exact non-integer is a ratio, which promotes to double.
(define (ffi-varargs-carrier v)
  (cond
    ;; A fixnum is the overwhelmingly common tail value (a flag, a mode, an
    ;; ioctl request), so it answers on the first test rather than the fourth.
    ((fixnum? v) 0)
    ((flonum? v) 1)
    ((jfloat? v) 1)
    ((string? v) 2)
    ((number? v) (if (and (exact? v) (integer? v)) 0 1))
    ((jolt-nil? v) 0)
    ((boolean? v) 0)
    (else
     (throw-jvm 'IllegalArgumentException
                (string-append
                 "jolt.ffi: a bare :& tail takes an integer, pointer, boolean, nil,"
                 " floating-point number, ratio or string; got " (jolt-pr-str v))))))

;; The Chez foreign type each carrier declares.
(define (ffi-varargs-carrier-type c)
  (cond ((fx=? c 0) 'integer-64) ((fx=? c 1) 'double) (else 'u8*)))

;; One fixnum standing for the whole tail shape, folded base-3 from a seed of 1
;; so that tails of DIFFERENT LENGTHS cannot collide (0 shapes => 1, one-int =>
;; 3, one-double => 4, ...). Cheaper to build and to compare than a list of
;; symbols, and it is what the cache is keyed on.
(define (ffi-varargs-shape-key tail)
  (let loop ((t tail) (k 1))
    (if (null? t) k (loop (cdr t) (+ (* k 3) (ffi-varargs-carrier (car t)))))))

(define (ffi-varargs-shape-types tail)
  (if (null? tail)
      '()
      (cons (ffi-varargs-carrier-type (ffi-varargs-carrier (car tail)))
            (ffi-varargs-shape-types (cdr tail)))))

;; A value Chez already accepts in its carrier's position needs no conversion,
;; and the common tail is entirely such values — so the marshalled list is the
;; SAME list when nothing changed, and a variadic call allocates nothing beyond
;; the rest argument the lambda already built.
(define (ffi-varargs-plain? v)
  (or (flonum? v) (and (number? v) (exact? v) (integer? v))))

(define (ffi-varargs-marshal v)
  (cond
    ;; Same ordering as the carrier: the values that need no conversion at all
    ;; are the common ones, and they answer first.
    ((fixnum? v) v)
    ((flonum? v) v)
    ((jfloat? v) (jfloat-fl v))
    ((string? v) (jolt-ffi-string-arg v))
    ((jolt-nil? v) 0)
    ((eq? v #t) 1)
    ((eq? v #f) 0)
    ((number? v) (if (and (exact? v) (integer? v)) v (inexact v)))
    (else v)))

(define (jolt-ffi-varargs-tail tail)
  (cond
    ((null? tail) tail)
    ((ffi-varargs-plain? (car tail))
     (let ((rest (jolt-ffi-varargs-tail (cdr tail))))
       (if (eq? rest (cdr tail)) tail (cons (car tail) rest))))
    (else (cons (ffi-varargs-marshal (car tail))
                (jolt-ffi-varargs-tail (cdr tail))))))

;; One tail value, for the arity-specialized arms below, which hand their values
;; over as ARGUMENTS and so never build a list to walk.
(define (jolt-ffi-varargs-arg v) (ffi-varargs-marshal v))

;; Windows x64 passes named and variadic arguments alike, and its runtime
;; (eval) construction has no slot for a convention — the same reason
;; jolt-foreign-proc-safe drops it there.
(define (ffi-varargs-convention n)
  (if (eq? (sa-os-family) 'windows) '() (list (list '__varargs_after n))))

;; :capture-native-error rides in front of the calling convention, as it does in
;; the compiled path (jolt-ffi-native-error-procedure). The convention is the
;; platform's, decided here at run time rather than at expansion time.
(define (ffi-varargs-error-convention)
  (if (eq? (sa-os-family) 'windows) '(__get_last_error) '(__errno)))

(define (ffi-varargs-compile vc shape-types)
  (let* ((name (ffi-vc-name vc))
         (p (eval (append (list 'foreign-procedure)
                          (if (ffi-vc-capture? vc) (ffi-varargs-error-convention) '())
                          (ffi-varargs-convention (ffi-vc-fixed-count vc))
                          (list
                           ;; A declared :jolt/native is dlopen'd RTLD_LOCAL, so its
                           ;; symbols are NOT in the process-global table a name
                           ;; resolves through -- build against the address its own
                           ;; handle answers when there is one, exactly as every
                           ;; non-variadic binding does, and fall back to the name.
                           (or (jolt-ffi-dlsym-native name) name)
                           (append (ffi-vc-fixed-types vc) shape-types)
                           (ffi-vc-ret vc))))))
    ;; a capture binding returns errno through the thread's U register on pb
    (if (ffi-vc-capture? vc) (sa-native-error-procedure-wrap p) p)))

;; Reads are unlocked: entries is one variable holding an immutable alist, so a
;; reader sees either the old list or the new one. The COMPILE is serialized and
;; re-checks the cache under the lock, so two threads meeting the same new shape
;; compile it once instead of racing to drop one of the two entries.
;; The name the build's compiler verdict knows this path by (dce.ss
;; dce-compile-refs): a program with a bare :& binding compiles here at run
;; time, which petite cannot, so the build keeps the compiler for it. The
;; dispatcher reaches the procedure directly; the var is its name.
(def-var! "jolt.host" "ffi-varargs-compile" ffi-varargs-compile)

(define (ffi-varargs-hit vc key)
  (let ((e (assv key (ffi-vc-entries vc)))) (and e (cdr e))))

;; The specialized arms key on a small fixnum (53 is the largest a three-value
;; tail can fold to), so their scan compares with eq? and open-codes the walk
;; instead of paying assv's eqv? per entry. A bignum key from the general arm
;; can sit in the same list and is simply never eq? to one of these, which is
;; the right answer: the shapes differ.
(define (ffi-varargs-hit-fx vc key)
  (let ((last (ffi-vc-last vc)))
    (if (and last (eq? (car last) key))
        (cdr last)
        (let loop ((e (ffi-vc-entries vc)))
          (cond ((null? e) #f)
                ((eq? (caar e) key)
                 (let ((entry (car e))) (ffi-vc-last! vc entry) (cdr entry)))
                (else (loop (cdr e))))))))

(define (ffi-varargs-miss vc key shape-types)
  (jolt-with-mutex (ffi-vc-mutex vc)
    (let ((again (assv key (ffi-vc-entries vc))))
      (if again
          (cdr again)
          (let ((proc (ffi-varargs-compile vc shape-types)))
            (ffi-vc-entries! vc (cons (cons key proc) (ffi-vc-entries vc)))
            proc)))))

;; The general arm: a tail of any length, arriving as a list.
(define (jolt-ffi-varargs-procedure vc tail)
  (let ((key (ffi-varargs-shape-key tail)))
    (or (ffi-varargs-hit vc key)
        (ffi-varargs-miss vc key (ffi-varargs-shape-types tail)))))

;; --- the arity-specialized lookups -------------------------------------------
;; A tail of nought to three values is the whole of real usage — open(2) takes
;; one, an ioctl one, a printf-alike a handful — and for those the emitted
;; binding is a case-lambda whose arms take the tail as ARGUMENTS. That removes,
;; per call, the rest-argument list Chez would otherwise allocate, the two walks
;; over it (one to key the shape, one to marshal), and the `apply`. These are the
;; matching lookups: the same base-3 fold as ffi-varargs-shape-key, unrolled, so
;; an arm and the general path agree on the key for the same shape.
(define (jolt-ffi-varargs-proc0 vc)
  (or (ffi-varargs-hit-fx vc 1) (ffi-varargs-miss vc 1 '())))

(define (jolt-ffi-varargs-proc1 vc t1)
  (let* ((c1 (ffi-varargs-carrier t1))
         (key (fx+ 3 c1)))
    (or (ffi-varargs-hit-fx vc key)
        (ffi-varargs-miss vc key (list (ffi-varargs-carrier-type c1))))))

(define (jolt-ffi-varargs-proc2 vc t1 t2)
  (let* ((c1 (ffi-varargs-carrier t1))
         (c2 (ffi-varargs-carrier t2))
         (key (fx+ (fx+ 9 (fx* 3 c1)) c2)))
    (or (ffi-varargs-hit-fx vc key)
        (ffi-varargs-miss vc key (list (ffi-varargs-carrier-type c1)
                                       (ffi-varargs-carrier-type c2))))))

(define (jolt-ffi-varargs-proc3 vc t1 t2 t3)
  (let* ((c1 (ffi-varargs-carrier t1))
         (c2 (ffi-varargs-carrier t2))
         (c3 (ffi-varargs-carrier t3))
         (key (fx+ (fx+ (fx+ 27 (fx* 9 c1)) (fx* 3 c2)) c3)))
    (or (ffi-varargs-hit-fx vc key)
        (ffi-varargs-miss vc key (list (ffi-varargs-carrier-type c1)
                                       (ffi-varargs-carrier-type c2)
                                       (ffi-varargs-carrier-type c3))))))

;; --- a java.nio.ByteBuffer over foreign memory -------------------------------
;; jolt.ffi/byte-buffer answers a DIRECT java.nio.ByteBuffer view of `n` bytes at
;; `p` — the buffer and the pointer share the same bytes, as babashka.ffi's does,
;; so a put through the buffer is a write to the pointer. The buffer keeps
;; nothing alive: using one after the memory is released reads freed memory. The
;; representation and the accessors are in host/chez/java/byte-buffer.ss.
(define (ffi-byte-buffer p n)
  (make-direct-byte-buffer (jnum->exact p) (jnum->exact n)))

;; --- callbacks: receive calls FROM C ----------------------------------------
;; jolt.ffi/foreign-callable lowers to (jolt-ffi-register-callable! (foreign-callable …)).
;; A foreign-callable code object must be LOCKED (so the collector neither moves
;; nor reclaims it) and RETAINED while C may still call through its entry point.
;; Register it keyed by that entry-point address (a jolt pointer integer) — which
;; is what the caller hands to C; free-callable unlocks and drops it. A callback
;; left registered lives for the process (the GTK-signal-handler common case).
;; Both tables are written at RUN time — __ccallable mints a callback and
;; ffi-export registers a name — from whatever thread does it, so every mutation
;; takes this mutex. Single-key reads stay unlocked.
(define ffi-tbl-mu (make-mutex))
(define ffi-callable-table (make-eqv-hashtable))   ; entry-point addr -> code object
(define (jolt-ffi-register-callable! co)
  (sa-lock-object co)
  (let ((addr (sa-foreign-callable-entry-point co)))
    (jolt-with-mutex ffi-tbl-mu (hashtable-set! ffi-callable-table addr co))
    addr))
;; A :collect-safe callable's body runs between these (backend emit-ffi-callable
;; wraps it): rt.ss jolt-ffi-callbacks-active counts the callbacks in progress
;; so a stalled collection's report (jolt-report-gc-stall) can say whether one
;; is among the threads waiting for it. A CAS per entry and exit — several
;; foreign threads can be inside callbacks at once — and nothing on the
;; foreign-call side. A callback returns to C by returning (a continuation
;; cannot cross the foreign frame), so the exit always runs.
(define (jolt-ffi-callback-enter!)
  (let retry ()
    (let ((n (unbox jolt-ffi-callbacks-active)))
      (unless (box-cas! jolt-ffi-callbacks-active n (fx+ n 1)) (retry)))))
(define (jolt-ffi-callback-exit!)
  (let retry ()
    (let ((n (unbox jolt-ffi-callbacks-active)))
      (unless (box-cas! jolt-ffi-callbacks-active n (fx- n 1)) (retry)))))
;; A callback's body counts as a lock held (host/chez/locks.ss jolt-callback-enter!), so
;; a fiber cannot leave the CPU while C frames sit under it. The C function that
;; called back (qsort, OpenSSL's servername callback, a GTK signal) is on the
;; carrier thread's stack below the callback, and a fiber's continuation is
;; captured with that stack. Preempting it there let another fiber call into C
;; on the same thread and reuse the frames, so the first fiber's return through
;; them raised `attempt to return to stale foreign context` (40 of 50 fibers
;; sorting with a Clojure qsort comparator, at the default quantum). With the
;; count up the preempt handler defers, as it does for any lock (fibers.ss), and
;; a park inside a callback raises jolt-locks-assert-none!'s error instead of
;; corrupting the stack. A callback is expected to be short, like a lock region.
;; The count is per thread, so a callback on a foreign or plain thread costs one
;; register write each way and changes nothing else. The dynamic-wind drops it
;; again if the body escapes by a raise.
;; A thread C started gets its starting values first (scheme-adapter-runtime.ss
;; sa-adopt-thread!): Chez attaches it with a copy of the boot thread's parameters
;; as they are then, its bindings and its with-out-str among them. On any other
;; thread that is one compare.
;; SYNTAX: (jolt-ffi-callable-body proc (argtype ...)) -> a procedure of as
;; many arguments, one per argtype.
(define-syntax jolt-ffi-callable-body
  (syntax-rules ()
    ((_ proc (t ...)) (jolt-ffi-callable-body proc (t ...) ()))
    ((_ proc () (p ...))
     (let ((f proc))
       (lambda (p ...)
         (sa-adopt-thread!)
         (dynamic-wind
           (lambda () (jolt-callback-enter!))
           (lambda () (f p ...))
           (lambda () (jolt-callback-exit!))))))
    ((_ proc (t0 t1 ...) (p ...)) (jolt-ffi-callable-body proc (t1 ...) (p ... x)))))
(define (ffi-free-callable addr)
  (let* ((a (jnum->exact addr))
         (co (jolt-with-mutex ffi-tbl-mu
               ;; take-and-remove as one step, so two frees of the same address
               ;; cannot both unlock the object
               (let ((c (hashtable-ref ffi-callable-table a #f)))
                 (when c (hashtable-delete! ffi-callable-table a))
                 c))))
    (when co (sa-unlock-object co))
    jolt-nil))

;; --- library exports: name -> entry-point address ---------------------------
;; `jolt build --library` publishes C-callable entry points under names so an
;; embedder resolves them via the stub's jolt_lookup(name). export! wraps a jolt
;; fn as a foreign-callable (locked + retained as above) and records name->addr
;; here. The built library's scheme-start handler wraps THIS lookup as a single
;; C-callable and hands its address to the stub (jolt_set_lookup_addr), so
;; jolt_lookup(name) reads this table. export! only touches Scheme state, so it
;; also runs harmlessly during the build's app load (the table is discarded).
;; NOTE: keyed with equal? (make-hashtable) not eq? — keys are strings, and the
;; app's "add" and the lookup's C-string-derived "add" are different objects, so
;; eq?-hashtable would always miss. (ffi-callable-table above is eq?-keyed but
;; keyed by integer addresses, where eq? is correct.)
(define ffi-export-table (make-hashtable string-hash equal?))  ; name(string) -> addr(integer)
(define (jolt-ffi-register-export! name addr)
  (jolt-with-mutex ffi-tbl-mu (hashtable-set! ffi-export-table name addr)) addr)
;; lookup for the C stub: name (a Scheme string) -> addr, or 0 if unknown.
(define (jolt-ffi-lookup-export name)
  (let ((a (hashtable-ref ffi-export-table name #f))) (if a a 0)))
;; export! is a MACRO in stdlib/jolt/ffi.clj (it needs compile-time-typed
;; argtypes to build the foreign-callable, like foreign-callable). It expands to
;; (jolt.ffi/register-export name (jolt.ffi/__ccallable f [argtypes] rettype)),
;; so the callable is built with literal types and register-export records
;; name -> its entry-point address here.

;; --- native libraries for a standalone binary -------------------------------
;; `jolt build` bakes a project's deps.edn :jolt/native declarations into the
;; launcher, which loads them at startup (load-shared-object isn't part of the
;; saved heap, so it must run in the built process, not at heap build). process?
;; loads the running binary's own symbols (libc sockets); otherwise try each
;; platform candidate in turn and fail unless the spec is optional. A file native
;; is loaded RTLD_LOCAL + registered via jolt-ffi-load-native so its defcfns
;; resolve from the handle, isolated from the global namespace; only when dlopen
;; is unavailable on the host does it fall back to the global sa-load-shared-object.
(define (jolt-build-load-native cands optional? process?)
  (if process?
      ;; :process natives want the executable's own symbols — already resolvable
      ;; through the boot-time global load; re-loading #f would re-promote the
      ;; global handle over every scoped native (the bug this file exists to end).
      #t
      (let loop ((cs cands))
        (cond
          ((null? cs)
           (unless optional?
             ;; the candidates go in the message: a raised list renders as an
             ;; opaque object once it reaches a jolt error
             (let ((note (ffi-load-failure-note cands))
                   (tried (apply string-append
                                 (let loop ((cs cands))
                                   (cond ((null? cs) '())
                                         ((null? (cdr cs)) (list (car cs)))
                                         (else (cons (car cs) (cons ", " (loop (cdr cs))))))))))
               (if note
                   (error 'jolt-build "~a" (string-append "required native library did not load — " note))
                   (error 'jolt-build "~a" (string-append "required native library not found — tried " tried)))))
           #f)
          ;; RTLD_LOCAL + register; #t when it took (handle or Windows-global).
          ((jolt-ffi-load-native (car cs)) #t)
          (else (loop (cdr cs)))))))

;; --- find-symbol ------------------------------------------------------------
;; The address of `sym`, or nil when nothing defines it. Searches the declared
;; natives first (declaration order, per-handle dlsym — the same resolution a
;; defcfn gets) and then the process's own symbols, so the answer matches where
;; a binding of that name would actually land.
;;
;; (find-symbol lib sym) is babashka.ffi's library-scoped form: lib is the map
;; load-library answered, and only that library's handle is searched (dlsym on
;; a handle also searches the library's own dependencies, as bb's lookup does).
;; A nil lib is the unscoped search. A library jolt holds no handle for — on
;; Windows every library loads into the process namespace — raises rather than
;; quietly widening the search to everything.
(define ffi-find-symbol
  (case-lambda
    ((sym)
     (let* ((n (ffi-str-arg "symbol" sym))
            (a (ffi-dlsym-loaded n)))
       (cond
         (a a)
         ((guard (e (#t #f)) (sa-foreign-entry? n)) (sa-foreign-entry-address n))
         (else jolt-nil))))
    ((lib sym)
     (if (jolt-nil? lib)
         (ffi-find-symbol sym)
         (let* ((n (ffi-str-arg "symbol" sym))
                (path (and (jolt-map? lib)
                           (jolt-get-dispatch lib (jolt-keyword "path") jolt-nil)))
                (h (and (string? path) (ffi-library-handle path))))
           (unless h
             (jolt-throw (jolt-ex-info
                           "jolt.ffi/find-symbol: no handle for this library — pass the map load-library answered for it (on Windows libraries load into the process namespace, so search without one)"
                           (jolt-hash-map (jolt-keyword "library") lib))))
           (let ((a (ffi-dlsym h n)))
             (if (and a (integer? a) (positive? a)) a jolt-nil)))))))

;; The dlopen handle a load-library of PATH registered, or #f. The registry
;; records the candidate that opened, which may be the Termux-prefixed spelling
;; of a bare soname, so every candidate of PATH is a match.
(define (ffi-library-handle path)
  (let ((names (ffi-native-candidates path)))
    (let loop ((hs (or (vector-ref ffi-native-handles 0) '())))
      (cond ((null? hs) #f)
            ((member (caar hs) names) (cdar hs))
            (else (loop (cdr hs)))))))

;; --- automatic arenas: release when the collector reclaims the arena --------
;; jolt.ffi/auto-arena hands back an arena nobody closes; its memory is released
;; once the arena itself is unreachable. A guardian is how that is observable:
;; register the arena's state cell, and the collector hands the cell BACK here
;; after it becomes garbage, still readable, with the addresses to free in it.
;;
;; The collector does not call us — so the pending cells are drained at the FFI
;; points that mean a program is still allocating (creating an arena, allocating
;; in an automatic one). An automatic arena is therefore released promptly in
;; the code that keeps using arenas and, in code that stops, not until the
;; process ends — which is the same memory the process was going to return
;; anyway. jolt.ffi/drain-auto-arenas! forces a drain for a caller that wants one
;; at a specific point.
;;
;; Guardians are global mutable state and a drain both reads and mutates one, so
;; every access takes this mutex: an automatic arena can become garbage on any
;; thread, and two threads draining at once corrupts the guardian's own list.
;; --- recorded pointer sizes --------------------------------------------------
;; jolt.ffi/size answers the size jolt was TOLD a pointer addresses. A jolt
;; pointer is a bare address, so a size cannot ride along with the value the way
;; a MemorySegment carries its own — it lives here, keyed by address, and the
;; entry has to be removed when the memory is released or the next allocation to
;; land on that address inherits it.
;;
;; SHARDED, unlike the callable table above. That one is written when a callback
;; is minted; this one is written by every allocation, every string->ptr and
;; every declared view, from whatever thread is running — one lock over one
;; table would serialize allocation across the whole process. Chez hashtables
;; are not safe for concurrent writers (two resizing at once faults inside the
;; collector), so each shard owns its mutex and nothing is written outside it.
;;
;; A read takes no lock, and the tables have a hash function of their own for that:
;; a delete from an eq or eqv table clears the link that a reader is about to follow,
;; while a cell taken out of one of these still leads on to the rest of its chain, and
;; a resize builds new chains.
;;
;; The value is the size, or for a view of an arena the view, [address cleanup size].
;; A view's memory goes when its cleanup says so, and the address can have a new owner
;; and a new size by the time the arena forgets it: the arena removes only its own.
;;
;; The index drops the low four bits before masking: every allocator underneath
;; this file hands back 16-aligned addresses, so those bits are always zero and
;; masking them directly would put every entry in shard 0.
(define ffi-size-shard-count 16)
(define ffi-size-tables (make-vector ffi-size-shard-count))
(define ffi-size-mutexes (make-vector ffi-size-shard-count))
(let loop ((i 0))
  (when (fx<? i ffi-size-shard-count)
    (vector-set! ffi-size-tables i (make-hashtable (lambda (a) a) eqv?))
    (vector-set! ffi-size-mutexes i (make-mutex))
    (loop (fx+ i 1))))

;; An address is a fixnum on every 64-bit host this file runs on, so the shard
;; index stays in fixnum arithmetic; a non-fixnum (a bignum handed in by
;; mistake) still lands in a shard through the generic path.
(define (ffi-size-shard-index a)
  (if (fixnum? a)
      (fxand (fxsrl a 4) (fx- ffi-size-shard-count 1))
      (bitwise-and (bitwise-arithmetic-shift-right a 4) (- ffi-size-shard-count 1))))

;; The shard lock is taken by hand rather than through jolt-with-mutex: the body
;; is one hashtable operation on a fixnum key, which cannot raise or park, so
;; the dynamic-wind the macro builds bought nothing and cost most of the
;; operation. Every arena allocation pays this once and every free once more.
(define (jolt-ffi-remember-size! p n)
  (let* ((a (jnum->exact p))
         (n (if (pvec? n) n (jnum->exact n)))
         (i (ffi-size-shard-index a))
         (mu (vector-ref ffi-size-mutexes i)))
    (jolt-lock! mu)
    (hashtable-set! (vector-ref ffi-size-tables i) a n)
    (jolt-unlock! mu)
    p))

(define (jolt-ffi-recorded-size p)
  (let* ((a (jnum->exact p))
         (i (ffi-size-shard-index a))
         (n (hashtable-ref (vector-ref ffi-size-tables i) a 0)))
    (if (pvec? n) (jnum->exact (pvec-nth-in-range n 2)) n)))

(define (jolt-ffi-forget-size! p)
  (let* ((a (jnum->exact p))
         (i (ffi-size-shard-index a))
         (mu (vector-ref ffi-size-mutexes i)))
    (jolt-lock! mu)
    (hashtable-delete! (vector-ref ffi-size-tables i) a)
    (jolt-unlock! mu)
    jolt-nil))

(define (jolt-ffi-forget-view! view)
  (let* ((a (jnum->exact (pvec-nth-in-range view 0)))
         (i (ffi-size-shard-index a))
         (mu (vector-ref ffi-size-mutexes i)))
    (jolt-lock! mu)
    (when (eq? view (hashtable-ref (vector-ref ffi-size-tables i) a #f))
      (hashtable-delete! (vector-ref ffi-size-tables i) a))
    (jolt-unlock! mu)
    jolt-nil))

;; ffi-auto-live counts the state cells registered with the guardian and not yet
;; handed back. Every arena creation drains, so the common program that never
;; makes an automatic arena must not pay the guardian's lock and an empty vector
;; per creation: at zero there is nothing the guardian could return, and
;; drain-auto-arenas! asks no further. Read without the lock: a stale zero only
;; defers a release to the next drain, and registration bumps the count before the
;; guardian holds the cell, so a nonzero count is never missed for a cell the
;; guardian could already return.
(define ffi-auto-mu (make-mutex))
(define ffi-auto-guardian (make-guardian))
(define ffi-auto-live 0)
(define (jolt-ffi-auto-guard! token)
  (jolt-with-mutex ffi-auto-mu
    (set! ffi-auto-live (fx+ ffi-auto-live 1))
    (ffi-auto-guardian token))
  token)
(define (jolt-ffi-auto-live?) (fx>? ffi-auto-live 0))
;; Every state cell the collector has reclaimed since the last drain, as a jolt
;; vector. Resurrected by the guardian, so reading each one is safe.
(define (jolt-ffi-auto-reclaimed)
  (make-pvec
    (list->vector
      (jolt-with-mutex ffi-auto-mu
        (let loop ((acc '()) (k 0))
          (let ((t (ffi-auto-guardian)))
            (if t
                (loop (cons t acc) (fx+ k 1))
                (begin (set! ffi-auto-live (fx- ffi-auto-live k)) acc))))))))

;; --- expose under jolt.ffi ---------------------------------------------------
(def-var! "jolt.ffi" "free-callable" ffi-free-callable)
(def-var! "jolt.ffi" "register-export" jolt-ffi-register-export!)
(def-var! "jolt.ffi" "load-library" ffi-load-library)
(def-var! "jolt.ffi" "loaded?" (lambda (n) (if (ffi-loaded? n) #t #f)))
(def-var! "jolt.ffi" "load-native" jolt-ffi-load-native)
(def-var! "jolt.ffi" "defining-libraries" jolt-ffi-defining-libraries)
;; jolt.ffi/on-gc-stall's native half (rt.ss jolt-gc-stall-set-reporter!): F
;; nil restores the default report; otherwise F gets the report as a map.
(def-var! "jolt.ffi" "__gc-stall-reporter!"
  (lambda (f seconds)
    (jolt-gc-stall-set-reporter!
      (and (not (jolt-nil? f))
           (lambda (secs threads callbacks message)
             (jolt-invoke1 f (jolt-hash-map (jolt-keyword "seconds") secs
                                            (jolt-keyword "threads") threads
                                            (jolt-keyword "callbacks") callbacks
                                            (jolt-keyword "message") message))))
      (and (not (jolt-nil? seconds)) seconds))))
(def-var! "jolt.ffi" "dlsym-native" ffi-dlsym-loaded)
(def-var! "jolt.ffi" "load-system-library" ffi-load-system-library)
;; jolt.main.natives/load-natives! reads it to build the fallback candidates for a spec
;; that names a library but declares nothing for the running platform (#989).
(def-var! "jolt.ffi" "system-library-candidates"
  (lambda (n) (list->cseq (ffi-system-library-candidates
                           (ffi-str-arg "system-library-candidates name" n)))))
;; jolt.main.natives/load-natives! appends it to a missing-library report, so a
;; candidate that is on disk but failed to load is not reported as not found.
(def-var! "jolt.ffi" "load-failure-note"
  (lambda (cands)
    (or (ffi-load-failure-note
         (map (lambda (c) (ffi-str-arg "load-failure-note candidate" c))
              (seq->list (jolt-seq cands))))
        jolt-nil)))
(def-var! "jolt.ffi" "find-symbol" ffi-find-symbol)
(def-var! "jolt.ffi" "alloc" ffi-alloc)
(def-var! "jolt.ffi" "free" ffi-free)
(def-var! "jolt.ffi" "read" ffi-read)
(def-var! "jolt.ffi" "write" ffi-write)
(def-var! "jolt.ffi" "copy" ffi-copy)
(def-var! "jolt.ffi" "sizeof" ffi-sizeof)
;; The scalar primitives under reserved names. stdlib/jolt/ffi.clj DEFINES
;; jolt.ffi/alloc, read, write and sizeof over these — the public four take a
;; layout, a place, or an arena, and resolve down to one of these — so the
;; wrapper needs a name for the primitive that its own definition has not taken.
;; A host-level gate (test/chez/ffi-*.ss loads this file alone) keeps using the
;; public names, which is why both are registered.
;; __free is the raw deallocator. The public jolt.ffi/free is a stdlib wrapper
;; that also forgets the pointer's recorded size, the same way __read/__write sit
;; under the layout-aware read/write.
(def-var! "jolt.ffi" "__remember-size!" jolt-ffi-remember-size!)
(def-var! "jolt.ffi" "__forget-size!" jolt-ffi-forget-size!)
(def-var! "jolt.ffi" "__forget-view!" jolt-ffi-forget-view!)
(def-var! "jolt.ffi" "__size" jolt-ffi-recorded-size)
(def-var! "jolt.ffi" "__free" ffi-free)
(def-var! "jolt.ffi" "__alloc" ffi-alloc)
(def-var! "jolt.ffi" "__calloc" ffi-calloc)
(def-var! "jolt.ffi" "__read" ffi-read)
(def-var! "jolt.ffi" "__write" ffi-write)
(def-var! "jolt.ffi" "__sizeof" ffi-sizeof)
(def-var! "jolt.ffi" "__copy" ffi-copy)
(def-var! "jolt.ffi" "__auto-guard!" jolt-ffi-auto-guard!)
(def-var! "jolt.ffi" "__auto-live?" jolt-ffi-auto-live?)
(def-var! "jolt.ffi" "__auto-reclaimed" jolt-ffi-auto-reclaimed)
(def-var! "jolt.ffi" "null?" (lambda (p) (if (ffi-null? p) #t #f)))
(def-var! "jolt.ffi" "null" ffi-null)
(def-var! "jolt.ffi" "ptr->string" ffi-ptr->string)
(def-var! "jolt.ffi" "string->ptr" ffi-string->ptr)
(def-var! "jolt.ffi" "__string->ptr" ffi-string->ptr)
(def-var! "jolt.ffi" "__string->sized-ptr" ffi-string->sized-ptr)
(def-var! "jolt.ffi" "__byte-buffer" ffi-byte-buffer)

;; --- foreign calls: arguments past the registers -------------------------------
;; (jolt.ffi/stack-args-correct?) answers whether this Chez puts foreign-procedure
;; arguments past the argument registers where C reads them. Chez 10.4.1 doesn't
;; always (cisco/ChezScheme#1091, merged into Chez main 2026-11-05 and in no
;; release yet). jolt carries the repair as chez-patches 0006 (arm64) and 0007
;; (x86_64), but a jolt built over a Chez without them (one passed in as CHEZ=,
;; or a distro's) runs without them, and neither `jolt --version` nor
;; (scheme-version) differs. So this asks the code generator itself, once per process:
;;
;; - arm64: a struct over 16 bytes on the stack, then an int. Chez 10.4.1 can't
;;   compile that ("unexpected Triv") and the repaired back end can. The other
;;   arm64 repair, Apple packing a small non-HFA struct like a scalar, came in
;;   the same change, so this one signature answers for both.
;; - x86_64: a char, a struct of three chars and a char on the stack, through a
;;   foreign-callable, so no C library is needed. Chez 10.4.1 stores the
;;   struct's last piece as a full word, which overwrites the start of the next
;;   slot, and the callee reads the final char as 0.
;;
;; #t or #f, or nil where this jolt can't tell: another machine, a pb build, or
;; a binary without the compiler (petite can't build the probe). A Chez release
;; that has #1091 answers #t with no patch at all, so the answer outlives
;; 0006/0007 and #1526.
(define (ffi-probe-compiles? form) (guard (e (#t #f)) (eval form) #t))

(define (ffi-stack-args-arm64)
  (cond
    ((not (ffi-probe-compiles?
           '(foreign-procedure 0 (int int int int int int int int integer-64 int) integer-64)))
     jolt-nil)
    (else
     (ffi-probe-compiles?
      '(let ()
         (define-ftype jolt-probe-s24 (struct (a integer-64) (b integer-64) (c integer-64)))
         (foreign-procedure 0 (int int int int int int int int (& jolt-probe-s24) int) integer-64))))))

(define (ffi-stack-args-x86-64)
  (guard (e (#t jolt-nil))
    ((eval
      '(lambda ()
         (define-ftype jolt-probe-c3 (struct (a integer-8) (b integer-8) (c integer-8)))
         (let* ((cb (foreign-callable
                     (lambda (a b c d e f g h i s j)
                       (and (= i 9) (= j 44)
                            (= (ftype-ref jolt-probe-c3 (a) s) 41)
                            (= (ftype-ref jolt-probe-c3 (b) s) 42)
                            (= (ftype-ref jolt-probe-c3 (c) s) 43)))
                     (int int int int int int int int integer-8 (& jolt-probe-c3) integer-8)
                     boolean))
                (_ (lock-object cb))
                (call (foreign-procedure (foreign-callable-entry-point cb)
                        (int int int int int int int int integer-8 (& jolt-probe-c3) integer-8)
                        boolean))
                (p (foreign-alloc 3)))
           (foreign-set! 'integer-8 p 0 41)
           (foreign-set! 'integer-8 p 1 42)
           (foreign-set! 'integer-8 p 2 43)
           (let ((ok (call 1 2 3 4 5 6 7 8 9 (make-ftype-pointer jolt-probe-c3 p) 44)))
             (foreign-free p)
             (unlock-object cb)
             ok)))))))

(define ffi-stack-args-answer 'unprobed)
(define (ffi-stack-args-correct?)
  (when (eq? ffi-stack-args-answer 'unprobed)
    (set! ffi-stack-args-answer
      (case (sa-arch-for-tag (sa-host-tag))
        ((arm64) (ffi-stack-args-arm64))
        ((x86-64) (ffi-stack-args-x86-64))
        (else jolt-nil))))
  ffi-stack-args-answer)
(def-var! "jolt.ffi" "stack-args-correct?" ffi-stack-args-correct?)

;; The native-region JIT's name resolver (java/natives-array.ss jolt-mir-find!):
;; the C entry point of a callable answering the address of a C name, or 0.
;; jolt_mir.c asks it for a name the process's global scope lacks. It looks
;; where a defcfn binding of the name would land: each library ffi/load-library
;; or :jolt/native opened (RTLD_LOCAL, so invisible to a global dlsym), in
;; declaration order, then Chez's own foreign-entry (the objects Chez loaded).
;; Made here because sa-foreign-callable expands to jolt-ffi-callable-body
;; above. It lives as long as the process: MIR keeps no pointer to it past a
;; compile, but every compile passes it.
(define (jolt-mir-resolver-entry)
  (let ((resolver (sa-foreign-callable
                   (lambda (name)
                     (let ((rs (jolt-ffi-native-resolvers name)))
                       (cond ((pair? rs) (cdar rs))
                             ((sa-foreign-entry? name) (sa-foreign-entry-address name))
                             (else 0))))
                   (string) uptr)))
    (sa-lock-object resolver)
    (sa-foreign-callable-entry-point resolver)))
