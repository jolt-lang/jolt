;; java.lang.ProcessBuilder / java.lang.Process over posix_spawn.
;;
;; babashka.process (vendored under jolt.process) is built entirely on the JVM
;; ProcessBuilder / Process API; this file provides that surface so the library
;; runs unmodified. A subprocess is a `/bin/sh -c CMD` spawned with posix_spawn,
;; handing back binary stdin/stdout/stderr ports plus the pid. We drive it as
;; ProcessBuilder does:
;;
;;   - the argv list is shell-quoted and `exec`'d, so the shell performs no word
;;     splitting or globbing (matching ProcessBuilder, which execs directly) and
;;     the pid is the target program, not the intermediate sh.
;;   - :dir  -> `cd 'DIR' &&` prefix
;;   - :env  -> `env -i K=V …` prefix (the env map starts as a copy of the parent
;;     environment, so `env -i` reproduces exactly the intended set)
;;   - file / discard redirects -> shell `1> 'f'` / `2>> 'f'` / `1>/dev/null`
;;   - INHERIT -> no file action, so the child keeps jolt's real descriptor (true
;;     fd-level inheritance: isatty holds, stdin offsets are shared); every other
;;     stream gets a pipe.
;;
;; Chez's own open-process-ports is the FALLBACK, for machine types where that
;; FFI surface is missing (Windows), with a pump thread copying between the pipe
;; and jolt's stdio to emulate INHERIT. It is not the primary path: its fork
;; leaves SIGINT ignored in the child, so a subprocess spawned through it cannot
;; be interrupted with ^C (jolt-a4hs).
;;
;; Exit status, liveness and signalling go through libc waitpid/kill via FFI. A
;; per-process mutex serialises reaping so isAlive/waitFor/exitValue never race a
;; second waitpid (which would ECHILD); the decoded status is cached in a box.
;;
;; Loaded after io-streams.ss (make-in-stream / make-out-stream) and the jhost
;; registries (host-static.ss), and after host-static-methods.ss (all-env-pairs).

;; --- libc entry points -------------------------------------------------------
;; Only ever called WNOHANG (see proc-wait-blocking): a blocking waitpid parks in
;; the kernel, where SIGCHLD=SIG_IGN can hold it indefinitely, and a plain foreign
;; call also keeps the thread "active" for the stop-the-world collector while it
;; waits. Polling sidesteps both.
(define proc-waitpid (jolt-foreign-proc-safe "waitpid" '(int void* int) 'int))
(define proc-kill    (jolt-foreign-proc-safe "kill"    '(int int)       'int))
;; libc signal(2). Named apart from the proc-signal recorder further down — this
;; file is load-ed at top level, so a second define of the same name silently wins
;; and the SIGCHLD restore below would reach the recorder instead.
(define proc-libc-signal (jolt-foreign-proc-safe "signal" '(int void*) 'void*))
;; getpid(2), for ProcessHandle.current(). Chez has none of its own (build.ss
;; works around the gap where it needs per-process uniqueness), so all three
;; spellings: POSIX, the Microsoft CRT's underscored one, and the Win32 API.
(define proc-c-getpid
  (or (jolt-foreign-proc-safe "getpid" '() 'int)
      (jolt-foreign-proc-safe "_getpid" '() 'int)
      (jolt-foreign-proc-safe "GetCurrentProcessId" '() 'unsigned-32)))
;; errno tells a call that was merely interrupted (EINTR, retry) from one that
;; can never succeed (ECHILD: the child is gone, and retrying loops forever).
;; Every read here goes through io-call+errno (rt.ss), which reads it inside
;; disable-interrupts from the accessor bionic needs too (no __errno_location
;; there: without it every error reads as 0 and an EINTR retry never fires).

(define proc-WNOHANG 1)        ; macOS + Linux
(define proc-SIGTERM 15)
(define proc-SIGKILL 9)
(define proc-EINTR 4)          ; macOS + Linux
(define proc-ECHILD 10)        ; macOS + Linux
(define proc-EPERM 1)          ; macOS + Linux
;; SIGCHLD is 20 on Darwin/BSD and 17 on Linux. Same os-family test as
;; concurrency.ss uses for the SIG_BLOCK numerics.
(define proc-SIGCHLD (if (eq? (sa-os-family) 'macos) 20 17))

;; EAGAIN/EWOULDBLOCK, for the R8-style non-blocking pipe read/write retry
;; loop (proc-fd-input-port / proc-fd-output-port below). Genuinely
;; platform-dependent, unlike proc-EINTR -- same os-family test process.ss
;; already uses for proc-SIGCHLD.
(define proc-EAGAIN (if (eq? (sa-os-family) 'macos) 35 11))

;; fcntl(F_GETFL)/(F_SETFL) for setting a pipe fd non-blocking, mirroring
;; stdlib/jolt/io_poller.clj's own private c-fcntl binding
;; (io_poller.clj:59-63,70) at the Scheme level. fcntl(2) is C-variadic;
;; F_GETFL is called with NO variadic argument (plain 2-arg binding is
;; correct). F_SETFL is ALWAYS called with one variadic argument (the new
;; flags value) and REQUIRES the (__varargs_after 2) calling-convention
;; token -- "2" is the count of fixed/named params before the first true
;; variadic arg. Without this marker, F_SETFL on Apple arm64 returns
;; success but silently fails to apply the flags (verified by
;; test/chez/ffi-binding-test.ss:82-104, which proves the identical fix
;; via the Clojure FFI :varargs marker on a real socket with F_SETFL
;; before/after flags readback). Mirrors stdlib/jolt/ffi.clj's own
;; :varargs marker (io_poller.clj's `(ffi/defcfn c-fcntl "fcntl"
;; [:int :int :varargs :int] :int)`), exposed here as the raw Scheme-level
;; jolt-foreign-proc-safe 4-arg form (rt.ss:73-88) -- a Chez/Apple-ABI
;; feature, not a jolt invention.
(define proc-fcntl-get (jolt-foreign-proc-safe "fcntl" '(int int) 'int))
(define proc-fcntl-set (jolt-foreign-proc-safe (__varargs_after 2) "fcntl" '(int int int) 'int))
(define proc-F-GETFL 3)
(define proc-F-SETFL 4)
(define proc-O-NONBLOCK (if (eq? (sa-os-family) 'macos) #x4 #x800))

;; Nothing here happens without a working fcntl and a readable errno: a pipe
;; set non-blocking whose EAGAIN cannot be recognised reads as EOF instead
;; (the (else 0) branch in proc-fd-input-port), which is worse than a blocking
;; pipe. So the whole R8 extension is gated on the three bindings, and the
;; degradation when one is missing is "no parking" — the pipes stay blocking
;; and EAGAIN never arrives. Deliberately NOT folded into
;; proc-spawn-fd-ok?: that gate decides posix_spawn vs Chez's fork, and the
;; fork path leaves SIGINT at SIG_IGN in the child (see the comment above
;; proc-spawn-fd-mutex). Correct child signal dispositions are not worth
;; trading for O_NONBLOCK.
(define proc-nonblock-ok? (and proc-fcntl-get proc-fcntl-set io-errno-loc #t))

(define (proc-set-nonblocking! fd)
  (when proc-nonblock-ok?
    (let ((flags (proc-fcntl-get fd proc-F-GETFL)))
      ;; A negative flags value means F_GETFL itself failed -- don't hand that
      ;; straight to F_SETFL: (fxior -1 proc-O-NONBLOCK) is still negative, and
      ;; the kernel would mask it down, silently leaving the fd blocking with
      ;; no diagnostic that anything went wrong.
      (when (>= flags 0)
        (proc-fcntl-set fd proc-F-SETFL (fxior flags proc-O-NONBLOCK))))))

;; jolt.socket is the only thing in the tree that requires jolt.io-poller, so a
;; program that drives subprocesses from fibers without ever touching a socket
;; — a build-tool wrapper, a shell pipeline — would find wait-ready unbound and
;; take the blocking fallback below, pinning its carrier: exactly the starvation
;; this whole file's R8 extension exists to remove. Autoload the poller instead,
;; at the one moment it is known to be needed, and only when there IS a fiber to
;; park: a plain thread keeps the cheaper blocking read rather than paying a
;; private kqueue/epoll per wait.
;;
;; Safe from inside a port read even though a load can park and can race another
;; thread's: loader.ss's claim protocol owns both cases (ldr-begin-load! steps
;; 2-3), and leaning on it rather than on a latch of our own is what makes the
;; CONCURRENT case come out right. Two fibers on two carriers reach their first
;; EAGAIN at once routinely -- it is the ordinary shape of "read several
;; subprocesses from go blocks", the thing this whole extension is for. A
;; boolean "already tried" latch set before the load would let the second fiber
;; skip straight past it, find the var still unbound because the first is only
;; part way through, and take the blocking fallback -- clearing O_NONBLOCK on
;; its own fd for good, so that one port never parks again for the life of the
;; process. Calling load-namespace instead makes the second fiber WAIT on the
;; first's claim (fiber-aware, via jolt-lock-parked, so it parks rather than
;; pinning), then find a fully built namespace. Already-loaded is a hashtable
;; lookup, and we only get here when the var is unbound anyway.
;;
;; The one thing the loader cannot decide for us is a load that FAILS
;; (jolt.io-poller off the source roots in a trimmed install): the loader rolls
;; its own mark back on a throw, deliberately, so a retry can work. Nothing
;; about the next EAGAIN will have changed, though, so record the failure here
;; and stop asking.
(define proc-poller-load-failed #f)
(define (proc-poller-autoload!)
  (unless proc-poller-load-failed
    (guard (e (#t (set! proc-poller-load-failed #t) #f))
      (load-namespace "jolt.io-poller"))))

;; Bridge to jolt.io-poller/wait-ready: var-deref never throws for a
;; missing var -- jolt-var auto-vivifies a jolt-var-unbound placeholder
;; instead (rt.ss:662-669), checkable via the record type's own
;; predicate. Off a fiber an unbound var stays unbound (see
;; proc-poller-autoload! above for why the load is fiber-only) and this
;; returns #f, so the caller falls back to a real blocking wait it
;; implements itself (the EAGAIN branches in
;; proc-fd-input-port/proc-fd-output-port below -- a bare 0-byte return
;; there would misread as EOF, since the pipe fd is genuinely
;; non-blocking by then). On a fiber the same #f is only reachable when
;; the autoload itself failed.
;;
;; After an autoload it answers #t without waiting: the caller's retry looks at
;; the port again, so a shut made while the poller was loading -- which had no
;; poller to cancel with -- is seen before anything waits on the fd.
(define (proc-poller-wait-ready fd filt-kw)
  (let ((f (var-deref "jolt.io-poller" "wait-ready")))
    (cond
      ((not (jolt-var-unbound? f)) (jolt-invoke2 f fd filt-kw) #t)
      ((jolt-current-fiber) (proc-poller-autoload!) (proc-poller-loaded?))
      (else #f))))
;; wait-ready is the last thing io_poller.clj defines, so it is bound once all of
;; it is. cancel! and forget! are bound well before that, and one called by a
;; second carrier mid-load reached a fn the file had only declared. Until it is
;; loaded the poller holds no fd, so there is nothing to cancel or forget. A
;; tree-shaken build keeps cancel! and forget! whenever it keeps any of the
;; poller (dce-runtime-gated-roots in dce.ss).
(define (proc-poller-loaded?)
  (not (jolt-var-unbound? (var-deref "jolt.io-poller" "wait-ready"))))

;; Bridge to jolt.io-poller/cancel!: a port being shut wakes every wait on its fd,
;; parked fiber or blocked thread, and makes any later wait return at once until
;; the release forgets the fd. Without it a thread blocked in the poller's private
;; wait never learned of the shut, and a fiber that was on its way to register
;; slept on a quiet pipe for good. Same loaded check as proc-poller-forget!.
(define (proc-poller-cancel! fd)
  (when (proc-poller-loaded?)
    (jolt-invoke1 (var-deref "jolt.io-poller" "cancel!") fd)))

;; Bridge to jolt.io-poller/forget!, same shape as proc-poller-wait-ready above.
;; Run by the release, just before the close: the poller's table is keyed by bare
;; fd number and shared with jolt.socket, so anything it still holds for this fd
;; -- a ready=true tombstone, the cancelled mark -- would otherwise answer the
;; first wait of whatever socket or pipe is handed the number next. jolt.socket's
;; release does the same. Same loaded check as proc-poller-cancel!, and
;; no autoload: a poller that was never loaded holds nothing for this fd.
(define (proc-poller-forget! fd)
  (when (proc-poller-loaded?)
    (jolt-invoke1 (var-deref "jolt.io-poller" "forget!") fd)))

;; A jolt that spawns children has to be able to reap them, so SIGCHLD must not be
;; left at an INHERITED SIG_IGN: with that disposition the kernel reaps every child
;; itself and waitpid can only ever fail with ECHILD, making exit statuses
;; unknowable. The disposition does survive exec, so jolt can arrive with it set
;; through no choice of its own — a CI runner, a supervisor, any parent that
;; ignored SIGCHLD. Restore SIG_DFL once, before the first spawn, as a JVM does
;; when it installs its own child handling.
;;
;; On the first spawn rather than at load: a jolt that never starts a process has
;; no business touching the process's signal dispositions. Only SIG_IGN is
;; replaced — an inherited real HANDLER is left alone, since something in the
;; process legitimately wants those notifications.
(define proc-sigchld-checked? (box #f))
(define (proc-ensure-reapable!)
  (unless (unbox proc-sigchld-checked?)
    (set-box! proc-sigchld-checked? #t)
    (when proc-libc-signal
      (guard (e (#t #f))
        (let ((prev (proc-libc-signal proc-SIGCHLD 0)))   ; install SIG_DFL, get the old one
          ;; SIG_IGN is 1; anything else (SIG_DFL = 0, or a handler address) is put
          ;; back. SIG_ERR is -1 and means the call did not take, so leave it alone.
          (unless (or (eqv? prev 1) (eqv? prev -1))
            (proc-libc-signal proc-SIGCHLD prev)))))))

;; WEXITSTATUS / signalled-process convention: a process killed by signal N
;; reports 128+N, matching the JVM's Process.exitValue on Unix.
(define (proc-decode-status raw)
  (let ((termsig (bitwise-and raw #x7f)))
    (if (= termsig 0)
        (bitwise-and (bitwise-arithmetic-shift-right raw 8) #xff)
        (+ 128 termsig))))

;; One waitpid call; returns (values rc decoded-or-#f errno). rc = pid on reap, 0
;; when WNOHANG and still running, -1 on error (errno says which).
(define (proc-waitpid-once pid nohang?)
  (if (not proc-waitpid)
      (values -1 #f proc-ECHILD)
      (let ((buf (sa-foreign-alloc 4)))
        (let-values (((rc err0) (io-call+errno (proc-waitpid pid buf (if nohang? proc-WNOHANG 0)))))
          (let ((err (if (< rc 0) err0 0))
                (raw (sa-foreign-ref 'int buf 0)))
            (sa-foreign-free buf)
            (values rc (and (= rc pid) (proc-decode-status raw)) err))))))

;; The status to report for a child that can no longer be waited on (ECHILD:
;; something else reaped it). If we signalled it, Unix convention gives the answer
;; — 128+signal, the same encoding proc-decode-status uses. Otherwise the status is
;; genuinely unrecoverable and 0 is reported, a documented divergence from the JVM
;; (which always reaps its own children and so always knows). proc-ensure-reapable!
;; is what keeps this from arising in the first place.
(define (proc-lost-status st)
  (or (unbox (proc-p-signalled st)) 0))

;; --- shell command construction ----------------------------------------------
(define (proc-sh-quote s)      ; single-quote a token for /bin/sh
  (string-append "'"
    (apply string-append
      (map (lambda (c) (if (char=? c #\') "'\\''" (string c))) (string->list s)))
    "'"))

(define (proc-join sep xs)
  (if (null? xs) ""
      (fold-left (lambda (a x) (string-append a sep x)) (car xs) (cdr xs))))

;; A redirect descriptor is a Redirect jhost (kind + optional file) or #f (the
;; default: pipe). Returns the shell redirection fragment for fd `n` ("1"/"2"/"0"),
;; or "" when the pipe is kept (PIPE / INHERIT / a stream target — those are
;; handled by pump threads after start).
(define (proc-redir-fragment n redir)
  (if (not (proc-redirect? redir)) ""
      (let ((kind (proc-redirect-kind redir))
            (file (proc-redirect-file redir)))
        (case kind
          ((write)   (string-append " " n "> "  (proc-sh-quote file)))
          ((append)  (string-append " " n ">> " (proc-sh-quote file)))
          ((read)    (string-append " " n "< "  (proc-sh-quote file)))
          ((discard) (string-append " " n ">/dev/null"))
          (else "")))))                 ; inherit / pipe -> pump or passthrough

(define (proc-env-prefix env-map)
  (if (not env-map) ""
      (let ((pairs (proc-env-map-pairs env-map)))
        (string-append "env -i "
          (proc-join " "
            (map (lambda (p) (proc-sh-quote (string-append (car p) "=" (cdr p)))) pairs))
          " "))))

;; The child's cwd is proc-effective-dir (io.ss): JOLT_PWD, or a relative :dir
;; resolved against it. It lives there because loader.ss's jolt.host/sh asks it
;; too, and this file loads on first reference (lazy-shims.ss).

(define (proc-build-shell-command st)
  (let* ((cmd     (proc-pb-cmd st))
         (env-map (proc-pb-env st))
         (dir     (proc-effective-dir (proc-pb-dir st)))
         (rin     (proc-pb-redir-in st))
         (rout    (proc-pb-redir-out st))
         (rerr    (proc-pb-redir-err st))
         (merge?  (proc-pb-merge-err? st)))
    (string-append
      (if dir (string-append "cd " (proc-sh-quote dir) " && ") "")
      "exec "
      (proc-env-prefix env-map)
      (proc-join " " (map proc-sh-quote cmd))
      (proc-redir-fragment "0" rin)
      (proc-redir-fragment "1" rout)
      (if merge? " 2>&1" (proc-redir-fragment "2" rerr)))))

;; --- spawning the program itself ---------------------------------------------
;; The shell command above costs a whole /bin/sh per spawn: it starts, runs the
;; `cd`, and execs the program. On macOS /bin/sh is bash, and that start is most
;; of what a spawn costs — measured 5.4ms a spawn through `sh -c 'exec true'`
;; against 1.8ms for true itself, CPU alike — so a program that spawns a lot
;; (a test harness, a build script) spent two thirds of it starting shells. The
;; JDK spawns the program directly, and so does this whenever nothing needs the
;; shell: the argv goes to posix_spawn as a list, the environment as envp, the
;; directory as a chdir file action, and redirectErrorStream as a dup2 of 1 onto 2.
;;
;; The shell stays for what it does that posix_spawn would do differently:
;;   - a file redirect (to/from/append/DISCARD) — the shell opens it;
;;   - a directory where posix_spawn_file_actions_addchdir_np did not resolve
;;     (glibc before 2.29, which jolt's Linux release floor is below);
;;   - a program that is not plainly exec'able: not found as an absolute,
;;     executable regular file, or neither a "#!" script nor an ELF/Mach-O
;;     image. execve answers ENOEXEC for a script with no #! line, and the JDK
;;     and the shell both run it with /bin/sh then; bionic's posix_spawn does not
;;     report exec failures at all (see the exec barrier below), so the check is
;;     made here, once, rather than read back from a failed spawn.
;; Name lookup on PATH uses this process's PATH, as the JDK does (it resolves
;; against the parent's PATH, not the child's environment); the shell path used
;; the child's, which differs only when the child's env replaces PATH.
;; JOLT_SPAWN_VIA_SHELL=1 sends every spawn through the shell, for the gate rows
;; that compare the two.
(define proc-fa-chdir
  (jolt-foreign-proc-safe "posix_spawn_file_actions_addchdir_np" '(void* string) 'int))
(define (proc-via-shell-forced?)
  (let ((v (getenv "JOLT_SPAWN_VIA_SHELL"))) (and v (not (string=? v "")) #t)))
(define (proc-exec-image? p)
  (guard (e (#t #f))
    (let* ((port (open-file-input-port p))
           (bv (get-bytevector-n port 4)))
      (close-port port)
      (and (bytevector? bv) (= (bytevector-length bv) 4)
           (let ((b0 (bytevector-u8-ref bv 0)) (b1 (bytevector-u8-ref bv 1))
                 (b2 (bytevector-u8-ref bv 2)) (b3 (bytevector-u8-ref bv 3)))
             (or (and (= b0 #x23) (= b1 #x21))                          ; #!
                 (and (= b0 #x7f) (= b1 #x45) (= b2 #x4c) (= b3 #x46))  ; ELF
                 ;; Mach-O 32/64 either byte order, and a universal (fat) binary
                 (and (memv b0 '(#xfe #xce #xcf)) (memv b1 '(#xed #xfa))
                      (memv b2 '(#xfa #xed)) (memv b3 '(#xce #xcf #xfe)) #t)
                 (and (= b0 #xca) (= b1 #xfe) (= b2 #xba) (= b3 #xbe))))))))
(define (proc-direct-candidate? p)
  (and (> (string-length p) 0) (char=? (string-ref p 0) #\/)
       (guard (e (#t #f)) (and (file-regular? p) (not (file-directory? p))))
       (file-accessible? p access-x-ok)
       (proc-exec-image? p)))
;; -> the absolute path to hand posix_spawn, or #f for "use the shell"
(define (proc-resolve-direct prog dir)
  (cond
    ((= (string-length prog) 0) #f)
    ((char=? (string-ref prog 0) #\/) (and (proc-direct-candidate? prog) prog))
    ((proc-has-separator-for? #f prog)
     (let ((p (proc-path-join-for #f (or dir (process-directory)) prog)))
       (and (proc-direct-candidate? p) p)))
    (else
     (let loop ((dirs (proc-path-entries-for #f (getenv "PATH"))))
       (cond ((null? dirs) #f)
             ;; an empty or relative entry is the shell's to interpret
             ((or (= (string-length (car dirs)) 0)
                  (not (char=? (string-ref (car dirs) 0) #\/)))
              #f)
             (else
              (let ((p (proc-path-join-for #f (car dirs) prog)))
                (cond ((proc-direct-candidate? p) p)
                      ;; found but not exec'able as an image: the shell decides
                      ((file-exists? p) #f)
                      (else (loop (cdr dirs)))))))))))

;; What a spawn runs: the program path, its argv, its environment (an alist),
;; the directory to start in (or #f), and whether stderr is stdout (dup2 1 2).
;; proc-spawn-spec fills in what a failure to start says it could not run, and
;; proc-spawn-failed! the errno of that failure.
(define (make-proc-spawn-spec path argv env dir merge? files)
  (vector path argv env dir merge? files "" #f))
(define (proc-spec-path s) (vector-ref s 0))
(define (proc-spec-argv s) (vector-ref s 1))
(define (proc-spec-env s)  (vector-ref s 2))
(define (proc-spec-dir s)  (vector-ref s 3))
(define (proc-spec-merge? s) (vector-ref s 4))
;; The file redirects, as (fd kind path) for each of 0/1/2 that has one. The
;; parent opens them (proc-open-redirect-files) and the child gets them by dup2.
(define (proc-spec-files s) (vector-ref s 5))
;; `Cannot run program "x" (in directory "d")`, the head of every start() failure
(define (proc-spec-what s) (vector-ref s 6))
;; EMFILE or ENFILE: no descriptor was to be had. The same numbers everywhere.
(define (proc-spec-no-fds? s) (memv (vector-ref s 7) '(23 24)))

;; The file redirects go in here too, though the command line redirects as well:
;; the parent opening them is what makes an unopenable target throw from start()
;; as the JDK's does, rather than the shell failing inside a child that started.
;; A spawn with a directory takes this path wherever posix_spawn has no chdir
;; action (bionic, glibc before 2.29), so without them a redirect there never
;; threw.
(define (proc-shell-spec st)
  (let ((shell (proc-posix-shell)))
    (make-proc-spawn-spec shell (list shell "-c" (proc-build-shell-command st))
                          (proc-child-env-pairs) #f #f
                          (if proc-open-flags (proc-redirect-files st) '()))))
(define (proc-direct-spec st)
  (let* ((cmd (proc-pb-cmd st))
         (dir (proc-effective-dir (proc-pb-dir st)))
         (env-map (proc-pb-env st))
         (files (proc-redirect-files st)))
    (and (not (proc-via-shell-forced?))
         (or (null? files) proc-open-flags)
         (or (not dir) proc-fa-chdir)
         (let ((path (proc-resolve-direct (car cmd) dir)))
           (and path
                (make-proc-spawn-spec
                  path cmd
                  (proc-env-with-pwd
                    (if env-map (proc-env-map-pairs env-map) (proc-child-env-pairs))
                    dir)
                  dir (and (proc-pb-merge-err? st) #t) files))))))
;; A file redirect is the parent's to open, as the JDK opens it (ProcessImpl
;; hands the child FileOutputStream/FileInputStream descriptors): a target that
;; cannot be opened throws from start() rather than starting a child that the
;; shell then fails in. -> ((fd kind path) ...) for each stream that has one; a
;; merged stderr has none, since it is stdout's.
(define (proc-redirect-files st)
  (let ((one (lambda (fd r)
               (if (and (proc-redirect? r)
                        (memq (proc-redirect-kind r) '(write append read discard)))
                   (list (list fd (proc-redirect-kind r) (proc-redirect-file r)))
                   '()))))
    (append (one 0 (proc-pb-redir-in st))
            (one 1 (proc-pb-redir-out st))
            (if (proc-pb-merge-err? st) '() (one 2 (proc-pb-redir-err st))))))
;; open(2) flags per kind, from <sys/fcntl.h> on macOS and asm-generic/fcntl.h on
;; Linux (every Linux target Chez builds for, Android included). O_CLOEXEC keeps
;; the descriptor out of a spawn running alongside; the dup2 onto 0/1/2 clears
;; it for the child. #f elsewhere, and a file redirect goes through the shell.
(define proc-open-flags
  (let ((tbl (case (sa-os-family)
               ((macos) '((rdonly . 0) (wronly . 1) (creat . #x200) (trunc . #x400)
                          (append . #x8) (cloexec . #x1000000)))
               ((linux) '((rdonly . 0) (wronly . 1) (creat . #x40) (trunc . #x200)
                          (append . #x400) (cloexec . #x80000)))
               (else #f))))
    (and tbl
         (let ((f (lambda (k) (cdr (assq k tbl)))))
           (lambda (kind)
             (fxior (f 'cloexec)
                    (case kind
                      ((write discard) (fxior (f 'wronly) (f 'creat) (f 'trunc)))
                      ((append) (fxior (f 'wronly) (f 'creat) (f 'append)))
                      (else (f 'rdonly)))))))))
(define proc-c-open
  (and proc-open-flags
       (jolt-foreign-proc-collect-safe (__varargs_after 2) "open" '(cstring int int) 'int)))
(define proc-c-strerror (jolt-foreign-proc-safe "strerror" '(int) 'string))
;; Open every file redirect of SPEC -> ((fd . opened-fd) ...), each fd told to OWN!,
;; or throw the JDK's IOException naming the path as given. A relative path is the
;; user's directory's, as a File is (user.dir), not the child's :dir.
(define (proc-open-redirect-files spec own!)
  (let loop ((fs (proc-spec-files spec)) (acc '()))
    (if (null? fs)
        (reverse acc)
        (let* ((fd (car (car fs))) (kind (cadr (car fs)))
               (given (if (eq? kind 'discard) "/dev/null" (caddr (car fs)))))
          (let-values (((r err) (io-call+errno (proc-c-open (jfile-abs given) (proc-open-flags kind) #o666))))
            (when (< r 0) (proc-spawn-failed! spec err given))
            (loop (cdr fs) (cons (cons fd (own! r)) acc)))))))
;; The shell's `cd` set PWD for the child, and a child that asks for its
;; directory by $PWD (pwd, any shell) answered the directory as given rather than
;; its resolved path (/var/... rather than /private/var/... on macOS). A chdir
;; action sets nothing, so the variable is set here instead, as the cd did.
(define (proc-env-with-pwd env dir)
  (if dir
      (cons (cons "PWD" dir) (filter (lambda (p) (not (string=? (car p) "PWD"))) env))
      env))
(define (proc-spawn-spec st)
  (let ((spec (or (proc-direct-spec st) (proc-shell-spec st))))
    (vector-set! spec 6 (proc-cannot-run-what st))
    spec))
;; The JDK's head for a start() that fails (ProcessBuilder.start): the program
;; as given, and the directory as given when one was set. The cause follows it
;; after ": " -- "error=2, No such file or directory", or the redirect file's own
;; FileNotFoundException text.
(define (proc-cannot-run-what st)
  (let ((cmd (proc-pb-cmd st)) (dir (proc-pb-dir st)))
    (string-append "Cannot run program \""
                   (car cmd)
                   "\""
                   (if dir (string-append " (in directory \"" dir "\")") ""))))
;; The cause the JDK gives for a start that never reaches the program: KIND is
;; no-program, no-access (it may not be executed), no-dir (the start directory is
;; missing) or not-dir (it is a file). POSIX words it as errno and strerror, as the
;; JDK did up to 20; Windows words it as CreateProcess's error code and its
;; FormatMessage text. A missing program keeps the POSIX wording there, which it
;; has always had.
(define proc-bad-start-cause
  (if (eq? (sa-os-family) 'windows)
      (lambda (kind)
        (case kind
          ((no-program) "error=2, No such file or directory")
          ((no-access) "CreateProcess error=5, Access is denied")
          (else "CreateProcess error=267, The directory name is invalid")))
      (lambda (kind)
        (case kind
          ((no-access) "error=13, Permission denied")
          ((not-dir) "error=20, Not a directory")
          (else "error=2, No such file or directory")))))
;; The cause of a failed spawn as the JDK words it: errno and strerror.
(define (proc-errno-cause err)
  (string-append "error=" (number->string err) ", " (proc-strerror err "Unknown error")))
(define (proc-strerror err default)
  (or (and proc-c-strerror (proc-c-strerror err)) default))

;; --- java.lang.ProcessBuilder$Redirect ---------------------------------------
;; state: #(kind file) — kind in {inherit discard pipe write append read}.
(define (make-proc-redirect kind file) (make-jhost "process-redirect" (vector kind file)))
(define (proc-redirect? x) (and (jhost? x) (string=? (jhost-tag x) "process-redirect")))
(define (proc-redirect-kind r) (vector-ref (jhost-state r) 0))
(define (proc-redirect-file r) (vector-ref (jhost-state r) 1))

;; Named so inheritIO() can hand back the SAME object Redirect/INHERIT is. On the
;; JVM these are singletons — (= (.redirectInput pb) Redirect/INHERIT) is true
;; after .inheritIO() — and a fresh instance per call would read as a different
;; redirect to anything comparing them.
(define proc-redirect-inherit (make-proc-redirect 'inherit #f))
(define proc-redirect-pipe (make-proc-redirect 'pipe #f))

(define (proc-redirect-over kind f)
  (when (jolt-nil? f) (throw-jvm 'NullPointerException jolt-nil))
  (make-proc-redirect kind (file-path-of f)))
(define proc-redirect-statics
  (list (cons "INHERIT" proc-redirect-inherit)
        (cons "DISCARD" (make-proc-redirect 'discard #f))
        (cons "PIPE"    proc-redirect-pipe)
        (cons "to"       (lambda (f) (proc-redirect-over 'write f)))
        (cons "appendTo" (lambda (f) (proc-redirect-over 'append f)))
        (cons "from"     (lambda (f) (proc-redirect-over 'read f)))))
;; register-class-statics! mirrors the FQN table to the short name, so a single
;; call serves both java.lang.ProcessBuilder$Redirect/… and ProcessBuilder$Redirect/….
(register-class-statics! "java.lang.ProcessBuilder$Redirect" proc-redirect-statics)
;; Redirect.Type, what type() answers: DISCARD is a write to the null file.
(define proc-redirect-types
  (map (lambda (nm) (cons nm (make-jhost "process-redirect-type" nm)))
       '("PIPE" "INHERIT" "READ" "WRITE" "APPEND")))
(register-enum-class! "java.lang.ProcessBuilder$Redirect$Type" proc-redirect-types)
(define (proc-redirect-type r)
  (cdr (assoc (case (proc-redirect-kind r)
                ((pipe) "PIPE") ((inherit) "INHERIT") ((read) "READ") ((append) "APPEND")
                (else "WRITE"))
              proc-redirect-types)))
;; toString: a constant redirect prints its type, a file one names the file
(register-host-methods! "process-redirect"
  (list (cons "type" proc-redirect-type)
        (cons "file"
              (lambda (self)
                (case (proc-redirect-kind self)
                  ((pipe inherit) jolt-nil)
                  ((discard) (jolt-make-file (if proc-win? "NUL" "/dev/null")))
                  (else (jolt-make-file (proc-redirect-file self))))))
        (cons "toString"
              (lambda (self)
                (case (proc-redirect-kind self)
                  ((pipe inherit discard) (enum-name (proc-redirect-type self)))
                  (else (string-append "redirect to "
                                       (case (proc-redirect-kind self)
                                         ((read) "read from") ((append) "append to") (else "write to"))
                                       " file \"" (proc-redirect-file self) "\"")))))))

;; JDK 9 gave every redirect setter a File overload — redirectInput(File) is
;; defined as redirectInput(Redirect.from(file)), redirectOutput/redirectError as
;; Redirect.to(file). Without them the File was STORED as the redirect and then
;; ignored by proc-redir-fragment, which only understands a Redirect jhost: the
;; child silently kept jolt's own fd, so `:in (fs/file "/dev/null")` through
;; babashka.process left the child reading the terminal forever (jolt#947).
;; `kind` is the one Redirect.from/to would build for this stream: read or write. A
;; Redirect that goes the other way is refused, since the child would get a
;; descriptor it cannot use.
(define (proc-redirect-arg who kind x)
  (cond ((proc-redirect? x)
         (when (memq (proc-redirect-kind x) (if (eq? kind 'read) '(write append discard) '(read)))
           (throw-jvm 'IllegalArgumentException
             (string-append "Redirect invalid for " (if (eq? kind 'read) "reading" "writing") ": "
                            (jolt-str-piece x))))
         x)
        ((jfile? x) (make-proc-redirect kind (jfile-path x)))
        ;; a Path (nio-file.ss) or a plain path string: not JDK overloads, but
        ;; .directory already takes either through file-path-of, and refusing
        ;; them here would make the redirect setters the odd ones out.
        ((string? x) (make-proc-redirect kind x))
        ((nio-path? x) (make-proc-redirect kind (nio-path-str x)))
        (else (throw-jvm (quote IllegalArgumentException)
                (string-append "ProcessBuilder." who ": expected a ProcessBuilder$Redirect or a File, got "
                               (jolt-str-piece x))))))

;; --- environment map (ProcessBuilder.environment()) --------------------------
;; A live mutable Map<String,String>, seeded from the parent environment: a jhost of
;; the HashMap family (host-static-classes.ss hm-hashmap?), so that it is a Map to
;; everything that takes one, whose put refuses what ProcessEnvironment's does.
;;
;; The environment a child starts from: the parent's, less JOLT_PWD. That variable
;; is the launcher's message to THIS process — bin/jolt exports the user's cwd
;; before cd'ing to its checkout — and a child's cwd is whatever the spawn chose
;; (proc-effective-dir), so an inherited copy hands a child jolt the PARENT's
;; project as its user.dir: (slurp "README.md") under :dir read the spawner's
;; README. A caller that puts JOLT_PWD in the env map asked for it and keeps it.
;; Both the inherited envp and the seed of ProcessBuilder.environment() come from
;; here, so there is no spawn shape that forwards it.
(define (proc-child-env-pairs)
  (filter (lambda (p) (not (string=? (car p) "JOLT_PWD"))) (all-env-pairs)))
(define (make-proc-env-map pairs)
  (let ((m (make-jhost "jolt-env-map" (hm-state (make-hashtable hm-hash hm-key=?) '()))))
    (for-each (lambda (p) (proc-env-hm-put! m (car p) (cdr p))) pairs)
    m))
(define (proc-env-hm-put! m k v) ((cdr (assoc "put" hashmap-methods)) m k v))
;; (name . value) as the text a child gets, or the JDK's refusal: a name with a "=" in
;; it is another name to whoever reads it, and a NUL ends the string there. Windows
;; keeps a drive's directory in a variable whose name starts with "=".
(define (proc-env-variable k v)
  (define (text x) (if (jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil) (jolt-str-piece x)))
  (define (refuse what s)
    (throw-jvm 'IllegalArgumentException
      (string-append "Invalid environment variable " what ": \"" s "\"")))
  (let* ((k (text k)) (v (text v)) (from (if proc-win? (min 1 (string-length k)) 0)))
    (when (or (string-has-char? k #\nul) (string-has-char? (substring k from (string-length k)) #\=))
      (refuse "name" k))
    (when (string-has-char? v #\nul) (refuse "value" v))
    (cons k v)))
;; What a child is given of EM. Map has more ways in than put, so each variable is
;; looked at here again.
(define (proc-env-map-pairs em)
  (map (lambda (p) (proc-env-variable (car p) (cdr p))) (hm-pairs-ordered em)))
(define (proc-env-put! self k v)
  (let ((p (proc-env-variable k v))) (proc-env-hm-put! self (car p) (cdr p))))
(register-host-methods! "jolt-env-map" hashmap-methods)
(register-host-methods! "jolt-env-map"
  (list (cons "put" proc-env-put!)
        (cons "putAll" (lambda (self m)
                         (for-each (lambda (e) (proc-env-put! self (jolt-nth e 0) (jolt-nth e 1)))
                                   (jutil-map-arg-elems m))
                         jolt-nil))))
(register-jutil-coll! "jolt-env-map" 'map hm-entries)

;; --- java.lang.ProcessBuilder ------------------------------------------------
;; state: #(cmd env-map dir redir-in redir-out redir-err merge-err?)
(define (make-proc-builder cmd)
  (make-jhost "process-builder" (vector cmd #f #f #f #f #f #f)))
(define (proc-pb-cmd st)         (vector-ref (jhost-state st) 0))
(define (proc-pb-env st)         (vector-ref (jhost-state st) 1))
(define (proc-pb-dir st)         (vector-ref (jhost-state st) 2))
(define (proc-pb-redir-in st)    (vector-ref (jhost-state st) 3))
(define (proc-pb-redir-out st)   (vector-ref (jhost-state st) 4))
(define (proc-pb-redir-err st)   (vector-ref (jhost-state st) 5))
(define (proc-pb-merge-err? st)  (vector-ref (jhost-state st) 6))
(define (proc-pb-set! st i v)    (vector-set! (jhost-state st) i v))

;; the ProcessBuilder ctor: (java.lang.ProcessBuilder. cmd) where cmd is a jolt
;; vector/list of strings (or its varargs form).
(define (proc-builder-ctor . args)
  (make-proc-builder
    (if (and (= (length args) 1) (not (string? (car args))))
        (proc-command-of (car args))
        (map proc-command-arg args))))
;; A command as the builder holds it: each element as its text, a nil as it is, which
;; start refuses.
(define (proc-command-of coll)
  (when (jolt-nil? coll) (throw-jvm 'NullPointerException jolt-nil))
  (map proc-command-arg (seq->list (jolt-seq coll))))
(define (proc-command-arg x) (if (jolt-nil? x) x (jolt-str-piece x)))
(register-class-ctor! "java.lang.ProcessBuilder" proc-builder-ctor)
(register-class-ctor! "ProcessBuilder" proc-builder-ctor)

(register-host-methods! "process-builder"
  (list (cons "command" (lambda (self . args)
          (if (null? args)
              (apply jolt-vector (proc-pb-cmd self))               ; getter
              (begin (proc-pb-set! self 0 (proc-command-of (car args))) self))))
        ;; directory(null) is the default again (this process's directory), and
        ;; directory() reads it back, null when unset. A nil used to be
        ;; rendered as "" and fail the start.
        (cons "directory" (lambda (self . f)
          (if (null? f)
              (let ((d (proc-pb-dir self))) (if d (jolt-make-file d) jolt-nil))
              (begin (proc-pb-set! self 2 (if (jolt-nil? (car f)) #f (file-path-of (car f))))
                     self))))
        (cons "environment" (lambda (self)
          (or (proc-pb-env self)
              (let ((em (make-proc-env-map (proc-child-env-pairs)))) (proc-pb-set! self 1 em) em))))
        ;; Each redirect method is a setter with an argument and a GETTER with
        ;; none, like the JDK's. An unset stream reads back as PIPE, which is the
        ;; documented default rather than nil.
        (cons "redirectInput"  (lambda (self . r)
          (if (null? r) (or (proc-pb-redir-in self) proc-redirect-pipe)
              (begin (proc-pb-set! self 3 (proc-redirect-arg "redirectInput" 'read (car r))) self))))
        (cons "redirectOutput" (lambda (self . r)
          (if (null? r) (or (proc-pb-redir-out self) proc-redirect-pipe)
              (begin (proc-pb-set! self 4 (proc-redirect-arg "redirectOutput" 'write (car r))) self))))
        (cons "redirectError"  (lambda (self . r)
          (if (null? r) (or (proc-pb-redir-err self) proc-redirect-pipe)
              (begin (proc-pb-set! self 5 (proc-redirect-arg "redirectError" 'write (car r))) self))))
        (cons "redirectErrorStream" (lambda (self . b)
          (if (null? b) (and (proc-pb-merge-err? self) #t)
              (begin (proc-pb-set! self 6 (jolt-truthy? (car b))) self))))
        ;; inheritIO(): set all three standard streams to INHERIT and return this
        ;; — the JDK defines it as exactly redirectInput(INHERIT)
        ;; .redirectOutput(INHERIT).redirectError(INHERIT), and the start path
        ;; already understands the 'inherit kind. Without it a caller had to spell
        ;; those three out, and the miss reported as "No matching field found:
        ;; inheritIO" because jolt reads a 0-arg method miss as a field probe
        ;; (jolt-674). It does NOT clear redirectErrorStream: on the JVM the two
        ;; are independent, and a merge set before or after still wins over the
        ;; error redirect.
        (cons "inheritIO" (lambda (self)
                            (proc-pb-set! self 3 proc-redirect-inherit)
                            (proc-pb-set! self 4 proc-redirect-inherit)
                            (proc-pb-set! self 5 proc-redirect-inherit)
                            self))
        (cons "start" (lambda (self) (proc-pb-start self)))))

;; startPipeline: connect N builders stdout->stdin with pump threads, returning a
;; jolt list of the resulting Processes (JDK9 semantics). The streams between them
;; are the pipeline's: each builder's must be PIPE, and the Process hands out a null
;; stream for it. When one fails to start, those before it are destroyed.
(define (proc-start-pipeline pbs)
  (define (check! ends redirect what which)
    (for-each (lambda (pb)
                (let ((r (redirect pb)))
                  (when (and r (not (eq? (proc-redirect-kind r) 'pipe)))
                    (throw-jvm 'IllegalArgumentException
                      (string-append "builder " what "() must be PIPE except for the " which
                                     " builder: " (jolt-str-piece r))))))
              ends))
  (define (start-all builders started)
    (if (null? builders)
        (reverse started)
        (let ((p (guard (e (#t (for-each (lambda (p) (proc-signal p proc-SIGKILL)) started)
                               (for-each proc-wait-blocking started)
                               (raise e)))
                   (proc-pb-start (car builders)))))
          (start-all (cdr builders) (cons p started)))))
  (let ((builders (seq->list (jolt-seq pbs))))
    (when (pair? builders)
      (check! (cdr builders) proc-pb-redir-in "redirectInput" "first")
      (check! (cdr (reverse builders)) proc-pb-redir-out "redirectOutput" "last"))
    (let ((procs (start-all builders '())))
      (let loop ((ps procs))
        (when (and (pair? ps) (pair? (cdr ps)))
          (let ((from (car ps)) (to (cadr ps)))
            (proc-pump (proc-p-stdout-port from) (proc-p-stdin-port to) #t #t)
            (vector-set! (jhost-state from) 1 (proc-in-stream (proc-null-input-port) #f #f))
            (vector-set! (jhost-state to) 0 (proc-out-stream (proc-null-output-port) #f #f)))
          (loop (cdr ps))))
      (list->cseq procs))))
(register-class-statics! "java.lang.ProcessBuilder" (list (cons "startPipeline" proc-start-pipeline)))

;; --- pump threads ------------------------------------------------------------
;; Copy a binary input port to a binary output port until EOF or until the output
;; takes no more; optionally close the destination then (so a downstream process sees
;; end-of-input) and the source (so an upstream one is not left writing to a pipe
;; nobody reads). Returns a
;; latch (mutex + condition + done box, like Thread.join in concurrency.ss) so a
;; caller can block until the copy is complete — an INHERIT redirect must have
;; forwarded all output before the process is reported finished.
;; Copy one chunk-worth from src to dst: bytes to a binary port, or text to either
;; kind, encoded as UTF-8 for a binary one. Returns #f at EOF, #t otherwise.
(define (proc-copy-chunk src dst)
  (if (binary-port? src)
      (let ((bv (get-bytevector-some src)))
        (and (not (eof-object? bv))
             (begin (put-bytevector dst bv) (flush-output-port dst) #t)))
      (let ((s (get-string-some src)))
        (and (not (eof-object? s))
             (begin (if (binary-port? dst) (put-bytevector dst (string->utf8 s)) (put-string dst s))
                    (flush-output-port dst) #t)))))
;; A child pipe is binary while jolt's own stdio (INHERIT's target) is textual.
;; That pair decodes through the streaming decoder every Reader uses
;; (io-streams.ss), which holds back a character the pipe has delivered only part
;; of; decoding each chunk alone turned one split across two reads into U+FFFDs.
(define (proc-pump src dst close-dst? close-src?)
  (let ((m (make-mutex)) (c (jolt-make-cv)) (done (box #f))
        (src (if (and (binary-port? src) (textual-port? dst))
                 (open-java-utf8-input-port src "inherit")
                 src)))
    (fork-runtime-thread #t                ; jolt's own plumbing, like the JVM's process reaper
      (lambda ()
        (guard (e (#t #f))
          (let loop () (when (proc-copy-chunk src dst) (loop))))
        (when close-dst? (guard (e (#t #f)) (close-port dst)))
        (when close-src? (guard (e (#t #f)) (close-port src)))
        (jolt-with-mutex m (set-box! done #t) (jolt-cv-wake! c))))
    (vector m c done)))
;; A fiber waiting for a subprocess's output collector PARKS. Blocking the carrier
;; would stop every other fiber on it for the life of the subprocess, which is
;; exactly the kind of wait a go block is the natural place for (jolt-x1no).
(define (proc-latch-wait latch)
  (jolt-cv-wait (vector-ref latch 0) (vector-ref latch 1) #f
    (lambda (_timed-out?)
      (if (unbox (vector-ref latch 2)) #t jolt-cv-again))))

;; --- fd-level spawn (the primary path) ---------------------------------------
;; A child fd that gets no file action IS the parent's descriptor — tty answers
;; true, writes land without an intermediary, successive INHERIT-stdin children
;; share the read offset — and pipes are built for the streams that ask for one.
;; open-process-ports can do none of that: it pipes all three streams
;; unconditionally (its child closes every other descriptor), so INHERIT through
;; it can only ever be pump emulation, where the child sees a pipe, isatty is
;; false, output detours through jolt's ports, and stdin reads ahead of what the
;; child consumed. It also leaves SIGINT ignored in its child. So this is the
;; path every spawn takes where the FFI surface exists, and the pump emulation
;; below is what remains where it does not (Windows machine types). Everything
;; downstream — waitpid reaping, kill, the stream wrappers — is shared.

(define proc-c-pipe  (jolt-foreign-proc-safe "pipe"  '(void*) 'int))
(define proc-c-close (jolt-foreign-proc-safe "close" '(int)   'int))
(define proc-fa-init    (jolt-foreign-proc-safe "posix_spawn_file_actions_init"     '(void*) 'int))
(define proc-fa-dup2    (jolt-foreign-proc-safe "posix_spawn_file_actions_adddup2"  '(void* int int) 'int))
(define proc-fa-close   (jolt-foreign-proc-safe "posix_spawn_file_actions_addclose" '(void* int) 'int))
(define proc-fa-destroy (jolt-foreign-proc-safe "posix_spawn_file_actions_destroy"  '(void*) 'int))
(define proc-c-spawn (jolt-foreign-proc-safe "posix_spawn" '(void* string void* void* void* void*) 'int))
(define proc-c-read  (jolt-foreign-proc-collect-safe "read"  '(int void* size_t) 'ssize_t))
(define proc-c-write (jolt-foreign-proc-collect-safe "write" '(int void* size_t) 'ssize_t))

;; posix_spawn_file_actions_addclosefrom_np(fa, 3): one file action that closes
;; every descriptor at or above 3 in the child, after the dup2s below have put
;; the pipes on 0/1/2. glibc 2.34+ and Solaris have it (glibc lowers it to a
;; single close_range(2) syscall); older glibcs — jolt's release binary is built
;; for a floor well below 2.34 — and macOS do not, which is what
;; proc-close-inherited-fds! falls back for.
(define proc-fa-closefrom
  (jolt-foreign-proc-safe "posix_spawn_file_actions_addclosefrom_np" '(void* int) 'int))

;; macOS has no closefrom action, but it has the flag the question was asked
;; for: POSIX_SPAWN_CLOEXEC_DEFAULT starts the child with EVERY descriptor
;; closed except the ones a file action names — a dup2 target, an open, or an
;; explicit posix_spawn_file_actions_addinherit_np. The set is decided by the
;; kernel at spawn time, so there is no parent-side snapshot to go stale (the
;; enumeration fallback's race, below). Both entries are Darwin-only; where they
;; do not resolve the flag is not used.
(define proc-attr-init     (jolt-foreign-proc-safe "posix_spawnattr_init"     '(void*) 'int))
(define proc-attr-setflags (jolt-foreign-proc-safe "posix_spawnattr_setflags" '(void* short) 'int))
(define proc-attr-destroy  (jolt-foreign-proc-safe "posix_spawnattr_destroy"  '(void*) 'int))
(define proc-fa-inherit
  (jolt-foreign-proc-safe "posix_spawn_file_actions_addinherit_np" '(void* int) 'int))
(define proc-POSIX-SPAWN-CLOEXEC-DEFAULT #x4000)   ; <sys/spawn.h>, Darwin

;; A child starts with SIGPIPE at SIG_DFL, as the JVM's do (jolt-lang/jolt#1196).
;; This process ignores SIGPIPE — Chez's runtime does, so a write to a closed pipe
;; answers EPIPE instead of killing jolt — and an IGNORED disposition survives
;; exec, unlike a handler. Left alone, every child and everything it runs saw a
;; closed pipe as an error: `yes | head` printed "Broken pipe" from yes and exited
;; through its error path instead of dying of the signal. The shell cannot undo it
;; either; POSIX has a non-interactive sh keep a signal ignored on entry ignored.
;; POSIX_SPAWN_SETSIGDEF resets the signals in the attribute's set in the child,
;; between fork and exec. The flag is 4 and SIGPIPE 13 on every host that spawns
;; here (Linux glibc/musl/bionic, Darwin). sigset_t is 4 bytes on Darwin and 128
;; on glibc; a posix_spawnattr_t is a pointer on Darwin and bionic and 336 bytes
;; on glibc — the allocations below cover the widest.
(define proc-attr-setsigdefault
  (jolt-foreign-proc-safe "posix_spawnattr_setsigdefault" '(void* void*) 'int))
(define proc-c-sigemptyset (jolt-foreign-proc-safe "sigemptyset" '(void*) 'int))
(define proc-c-sigaddset   (jolt-foreign-proc-safe "sigaddset"   '(void* int) 'int))
(define proc-POSIX-SPAWN-SETSIGDEF #x04)
(define proc-SIGPIPE 13)
(define proc-attr-bytes 512)
(define proc-sigset-bytes 256)
(define (proc-sigdefault-ok?)
  (and proc-attr-init proc-attr-setflags proc-attr-destroy proc-attr-setsigdefault
       proc-c-sigemptyset proc-c-sigaddset #t))

;; The child's signal mask, set by the attribute rather than by emptying this
;; thread's mask around the spawn. Every jolt thread blocks the watcher's signals
;; (concurrency.ss), and one sent to the process sits pending until the watcher's
;; sigwait takes it; emptying the spawning thread's mask hands any pending one to
;; that thread at its default action instead. A Signal/raise USR2 followed by a
;; ProcessBuilder start died of SIGUSR2 on a slow runner that way, its handler
;; registered. POSIX_SPAWN_SETSIGMASK is 8 on every host that spawns here.
(define proc-attr-setsigmask
  (jolt-foreign-proc-safe "posix_spawnattr_setsigmask" '(void* void*) 'int))
(define proc-POSIX-SPAWN-SETSIGMASK #x08)
(define (proc-sigmask-attr-ok?)
  (and proc-attr-init proc-attr-setflags proc-attr-destroy proc-attr-setsigmask
       proc-c-sigemptyset #t))

;; What posix_spawn-with-pipes needs, and nothing more. The R8 fiber-parking
;; extension's own bindings (fcntl, errno) are gated separately by
;; proc-nonblock-ok? above: losing parking is a performance story, losing this
;; path means falling back to Chez's fork with SIGINT ignored in the child.
(define proc-spawn-fd-ok?
  (and proc-c-pipe proc-c-close proc-fa-init proc-fa-dup2 proc-fa-close
       proc-fa-destroy proc-c-spawn proc-c-read proc-c-write #t))

;; marshal a string list into a NULL-terminated char**; returns (array . cstrs)
;; so the caller can free every allocation once posix_spawn has copied them.
(define (proc-marshal-cstr s)
  (let* ((bv (string->utf8 s))
         (n (bytevector-length bv))
         (p (sa-foreign-alloc (+ n 1))))
    (let loop ((i 0))
      (when (< i n)
        (sa-foreign-set! 'unsigned-8 p i (bytevector-u8-ref bv i))
        (loop (+ i 1))))
    (sa-foreign-set! 'unsigned-8 p n 0)
    p))
(define (proc-marshal-argv strs)
  (let* ((ps (map proc-marshal-cstr strs))
         (arr (sa-foreign-alloc (* 8 (+ 1 (length ps))))))
    (let loop ((i 0) (rest ps))
      (if (null? rest)
          (sa-foreign-set! 'void* arr (* 8 i) 0)
          (begin (sa-foreign-set! 'void* arr (* 8 i) (car rest))
                 (loop (+ i 1) (cdr rest)))))
    (cons arr ps)))
(define (proc-free-argv m)
  (for-each sa-foreign-free (cdr m))
  (sa-foreign-free (car m)))

;; binary ports over the raw pipe fds. EINTR is retried; EAGAIN parks the
;; current fiber (or blocks this thread) via jolt.io-poller when it's loaded
;; -- symmetric on both sides below: proc-fd-input-port waits on :read,
;; proc-fd-output-port waits on :write, over the same mk-pipe-created
;; non-blocking fd and the same proc-poller-wait-ready bridge. When no poller is
;; loaded, EAGAIN clears O_NONBLOCK on this fd (fd is genuinely non-blocking
;; now per mk-pipe above, so a no-poller EAGAIN is a live "not ready yet"
;; signal, not a real failure) and falls through to a real blocking
;; proc-c-read/proc-c-write from then on -- exact behavioral parity with a
;; plain blocking fd once triggered, verified standalone: a blocked
;; read/write genuinely waits rather than busy-looping or returning a
;; spurious result. Any OTHER error still ends the port, but the two sides
;; report it differently -- pre-existing asymmetry, unchanged by this: the
;; read side reads it as EOF (0, the child is gone and the pipe with it);
;; the write side raises (child gone, `error 'process "write to child
;; failed"`). A short write returns its count and Chez's port machinery
;; re-calls for the rest.
;;
;; Each port's fd and buf are owned by a lifetime (proc-fd-life): a count of the
;; reads and writes in flight, and a shut? flag. Shutting stops new operations,
;; wakes whatever is waiting on the fd (proc-poller-cancel!), and releases -- frees
;; buf, closes fd -- only when the count reaches zero, so the release is done by
;; whichever of the closer or the last operation out comes second. That is the
;; JDK's FileDescriptor use count, and it is what makes a shut from another
;; thread safe: a closed fd number is reused at once by any open/pipe/accept in
;; the process, so an operation still holding it would read, write, or register
;; with jolt.io-poller on someone else's descriptor, into freed memory. The shut
;; cancels the fd with the poller (proc-poller-cancel!), which wakes whatever is
;; waiting on it, and the release forgets it just before the close; both run
;; while the fd is still ours.
;;
;; A fiber can be killed at any call, and a count it took along, or a pipe it was
;; about to close, would keep the descriptor open for good. So each step is a hold
;; (rt.ss jolt-held) that is done or not begun. The poller's two calls are jolt
;; code, which can park and so has no place in one: a life that has them to come
;; waits in proc-fd-unsettled for proc-fd-settle!, which every step ends with, and
;; what a killed fiber leaves there the next step finds. A pipe no wait has gone to
;; the poller for (polled?) has none to come, so the reaper, which runs no jolt
;; code, can shut and release it. A wait sets polled? and a shut sets shut? under
;; the same mutex, so one of the two always sees the other.
;;
;; A port is shut by close-port, by reading a true EOF on it (the write end is
;; gone for good, and the JVM's pipe stream likewise lets go of its descriptor
;; once the child exits), by the child's exit (proc-fd-at-exit!), and, for a pipe
;; that is left after that, by the guardian below once the port is unreachable.
;;
;; A shut port reads as EOF, after what its exit kept of the pipe, and raises on
;; write, with its own message, so a port shut under a parked write is not
;; misreported as a failing child.

(define proc-fd-buf-size 32768)
;; RELEASE frees what the port owns and closes its descriptor; WAITING answers the
;; bytes the kernel holds for it, or #f when it cannot say; HUNG-UP? whether every
;; other process has let go of the pipe. They are the platform's: a descriptor
;; here, a HANDLE for the Windows ports (proc-win-input-port), which share the
;; counting and never go to the poller. REST is a port over the bytes the exit took
;; out of the pipe, or #f.
(define-record-type proc-fd-life
  (fields fd buf mutex (mutable busy) (mutable shut?) (mutable released?)
          (mutable polled?) (mutable rest) release waiting hung-up?)
  (nongenerative jolt-proc-fd-life-v3))
(define (proc-fd-life-new fd input?)
  (let ((buf (sa-foreign-alloc proc-fd-buf-size)))
    (make-proc-fd-life fd buf (make-mutex) 0 #f #f #f #f
                       (lambda ()
                         (sa-foreign-free buf)
                         (proc-c-close fd))
                       (if input? (lambda () (fd-waiting fd)) (lambda () 0))
                       (lambda () (proc-fd-hung-up? fd input?)))))
;; poll(2) of one descriptor, without waiting. macOS tells POLLHUP only with an
;; event asked for; a pipe nobody reads is POLLERR on Linux and POLLHUP there.
(define proc-c-poll (jolt-foreign-proc-safe "poll" '(void* unsigned-long int) 'int))
(define (proc-fd-hung-up? fd input?)
  (and proc-c-poll
       (let ((p (sa-foreign-alloc 8)))
         (sa-foreign-set! 'int p 0 fd)
         (sa-foreign-set! 'short p 4 (if input? 1 4))     ; POLLIN, POLLOUT
         (sa-foreign-set! 'short p 6 0)
         (proc-c-poll p 1 0)
         (let ((got (sa-foreign-ref 'short p 6)))
           (sa-foreign-free p)
           (not (fx=? 0 (fxand got #x18)))))))            ; POLLERR, POLLHUP
;; -> #t with the operation counted, or #f when the port is already shut
(define (proc-fd-enter! l)
  (jolt-with-mutex (proc-fd-life-mutex l)
    (and (not (proc-fd-life-shut? l))
         (begin (proc-fd-life-busy-set! l (fx+ (proc-fd-life-busy l) 1)) #t))))
;; the release, claimed under the mutex and run outside it
(define (proc-fd-claim-release! l)
  (and (proc-fd-life-shut? l) (fx=? (proc-fd-life-busy l) 0)
       (not (proc-fd-life-released? l))
       (begin (proc-fd-life-released?-set! l #t) #t)))
(define (proc-fd-release! l)
  (if (proc-fd-life-polled? l) (proc-fd-unsettled! l) ((proc-fd-life-release l))))
(define (proc-fd-leave! l)
  (jolt-held
    (when (jolt-with-mutex (proc-fd-life-mutex l)
            (proc-fd-life-busy-set! l (fx- (proc-fd-life-busy l) 1))
            (proc-fd-claim-release! l))
      (proc-fd-release! l))))
;; The wake counts as an operation: without it, the last operation out could
;; claim the release and close the fd between the shut and the wake, and the
;; wake would then cancel a number the next pipe or socket may already hold.
(define (proc-fd-mark-shut! l)
  (jolt-held
    (when (jolt-with-mutex (proc-fd-life-mutex l)
            (and (not (proc-fd-life-shut? l))
                 (begin (proc-fd-life-shut?-set! l #t)
                        (proc-fd-life-busy-set! l (fx+ (proc-fd-life-busy l) 1))
                        #t)))
      (if (proc-fd-life-polled? l) (proc-fd-unsettled! l) (proc-fd-leave! l)))))
(define (proc-fd-shut! l)
  (proc-fd-mark-shut! l)
  (proc-fd-settle!))
;; The lives the poller has yet to be told about: to cancel, or once released to
;; forget. Each is here at most once.
(define proc-fd-unsettled '())
(define proc-fd-unsettled-mutex (make-mutex))
(define (proc-fd-unsettled! l)
  (jolt-with-mutex proc-fd-unsettled-mutex (set! proc-fd-unsettled (cons l proc-fd-unsettled))))
(define (proc-fd-next-unsettled!)
  (jolt-with-mutex proc-fd-unsettled-mutex
    (and (pair? proc-fd-unsettled)
         (let ((l (car proc-fd-unsettled)))
           (set! proc-fd-unsettled (cdr proc-fd-unsettled))
           l))))
;; Masked, so that a kill waits until it is done. Under a lock or a hold it is left
;; to the next one: nothing there may park.
(define (proc-fd-settle!)
  (when (and (pair? proc-fd-unsettled) (fx=? 0 (jolt-locks-here)))
    (jolt-fiber-masked
      (lambda ()
        (let loop ()
          (let ((l (proc-fd-next-unsettled!)))
            (when l
              (cond ((proc-fd-life-released? l)
                     (proc-poller-forget! (proc-fd-life-fd l))
                     ((proc-fd-life-release l)))
                    (else (proc-poller-cancel! (proc-fd-life-fd l))
                          (proc-fd-leave! l)))
              (loop))))))))
;; A pipe at its child's exit. The JDK takes what is left in it into memory and
;; closes it then, so a child whose output nobody reads keeps no descriptor. Not
;; here while an operation is in flight, nor while a process the child left behind
;; holds the far end: a reader has that one's output still to come. ASKED? is #t
;; when it is the program that asked for the exit, and an idle pipe with nothing
;; in it is closed for it all the same. The reaper runs no jolt code, so it leaves
;; a pipe the poller has to be told about.
(define (proc-fd-at-exit! l asked?)
  (jolt-held
    (when (jolt-with-mutex (proc-fd-life-mutex l)
            (and (not (proc-fd-life-shut? l))
                 (fx=? (proc-fd-life-busy l) 0)
                 (or asked? (not (proc-fd-life-polled? l)))
                 (or ((proc-fd-life-hung-up? l))
                     (and asked? (eqv? ((proc-fd-life-waiting l)) 0)))
                 (begin
                   (unless (eqv? ((proc-fd-life-waiting l)) 0) (proc-fd-keep-rest! l))
                   (proc-fd-life-shut?-set! l #t)
                   (proc-fd-claim-release! l))))
      (proc-fd-release! l))))
;; Every read answers at once: the far end is gone.
(define (proc-fd-keep-rest! l)
  (let ((buf (proc-fd-life-buf l)))
    (let-values (((out bytes) (open-bytevector-output-port)))
      (let loop ()
        (let-values (((got err) (io-call+errno (proc-c-read (proc-fd-life-fd l) buf proc-fd-buf-size))))
          (cond ((> got 0)
                 (let ((bv (make-bytevector got)))
                   (sa-foreign-bytes-ref! buf bv got)
                   (put-bytevector out bv)
                   (loop)))
                ((and (< got 0) (= err proc-EINTR)) (loop)))))
      (proc-fd-life-rest-set! l (open-bytevector-input-port (bytes))))))
(define (proc-fd-rest-size l)
  (jolt-with-mutex (proc-fd-life-mutex l)
    (let ((rest (proc-fd-life-rest l)))
      (if rest (- (port-length rest) (port-position rest)) 0))))
(define (proc-fd-rest-read! l bv start n)
  (jolt-with-mutex (proc-fd-life-mutex l)
    (let* ((rest (proc-fd-life-rest l))
           (got (if rest (get-bytevector-n! rest bv start n) 0)))
      (if (eof-object? got) 0 got))))
;; OP inside a counted operation; SHUT is the answer for a port already shut
(define (proc-fd-op l shut op)
  (let ((in? #f))
    (dynamic-wind
      jolt-finally-in
      (lambda ()
        (jolt-wind* jolt-finally-in
          (set! in? (proc-fd-enter! l))
          (lambda () (if in? (op) (shut)))
          (when in? (proc-fd-leave! l))))
      proc-fd-settle!)))
(define (proc-fd-shut-now? l) (proc-fd-life-shut? l))

;; A port collected without being closed hands its lifetime back here; drained
;; before each spawn, which is when the process is about to want descriptors, and
;; outside its hold, since letting go of one can run the poller's jolt code.
;; Dequeuing from a guardian is not safe from two threads at once: spawning
;; threads draining it together corrupted it (an invalid memory reference within
;; a few hundred spawns on bionic), so the drain holds a lock. Registering needs
;; none, since it goes on the calling thread's own list until a collection.
(define proc-fd-guardian (make-guardian))
(define proc-fd-guardian-mutex (make-mutex))
(define (proc-fd-collect-released!)
  (let loop ()
    (when (jolt-held (let ((l (jolt-with-mutex proc-fd-guardian-mutex (proc-fd-guardian))))
                       (and l (begin (proc-fd-mark-shut! l) #t))))
      (loop)))
  (proc-fd-settle!))

;; the lifetime of each live child port, for proc-streams-at-exit!
(define proc-fd-lives (make-weak-eq-hashtable))
(define proc-fd-lives-mutex (make-mutex))
(define (proc-fd-register! port l)
  (proc-fd-guardian port l)
  (jolt-with-mutex proc-fd-lives-mutex (hashtable-set! proc-fd-lives port l))
  port)
;; An input port also answers how much a read would take without waiting
;; (io-streams.ss port-probe!).
(define (proc-fd-register-input! port l waiting)
  (proc-fd-register!
    (port-probe! port 'waiting (lambda () (proc-fd-op l (lambda () (proc-fd-rest-size l)) waiting)))
    l))
(define (proc-fd-life-of port)
  (jolt-with-mutex proc-fd-lives-mutex (hashtable-ref proc-fd-lives port #f)))

;; Moving a chunk between a port's foreign buffer and the bytevector Chez hands
;; the port is one block copy each way. A byte at a time through sa-foreign-ref
;; costs ~30 ns a byte, which made draining a child's stdout ~400x slower than
;; reading the same file (ffi.ss's buffer I/O notes the same cost for sockets).
;; The block copies start at index 0 of the bytevector, so a chunk bound for an
;; offset goes through a scratch the port keeps for that; Chez fills its own
;; buffer from 0, so the scratch is rarely made.
(define (proc-scratch-copier)
  (let ((scratch #f))
    (lambda (n)
      (unless (and scratch (fx>= (bytevector-length scratch) n))
        (set! scratch (make-bytevector (max n proc-fd-buf-size))))
      scratch)))
(define (proc-buf->bv! buf bv start n scratch)
  (if (fx= start 0)
      (sa-foreign-bytes-ref! buf bv n)
      (let ((tmp (scratch n)))
        (sa-foreign-bytes-ref! buf tmp n)
        (bytevector-copy! tmp 0 bv start n))))
(define (proc-bv->buf! buf bv start n scratch)
  (if (fx= start 0)
      (sa-foreign-bytes-set! buf bv n)
      (let ((tmp (scratch n)))
        (bytevector-copy! bv start tmp 0 n)
        (sa-foreign-bytes-set! buf tmp n))))

;; #t once the operation should look at the port again, #f where only a blocking
;; call can wait for it.
(define (proc-fd-await-ready l filt-kw)
  (if (jolt-with-mutex (proc-fd-life-mutex l)
        (and (not (proc-fd-life-shut? l)) (begin (proc-fd-life-polled?-set! l #t) #t)))
      (proc-poller-wait-ready (proc-fd-life-fd l) filt-kw)
      #t))
(define (proc-fd-input-port fd)
  (let* ((l (proc-fd-life-new fd #t))
         (buf (proc-fd-life-buf l))
         (scratch (proc-scratch-copier)))
    (proc-fd-register-input!
      (make-custom-binary-input-port
        (string-append "process-fd-" (number->string fd))
        (lambda (bv start n)
          (proc-fd-op l (lambda () (proc-fd-rest-read! l bv start n))
            (lambda ()
              (let ((want (min n proc-fd-buf-size)))
                (let retry ()
                  ;; top of every iteration: a fiber woken by a shut resumes here
                  (if (proc-fd-shut-now? l)
                      0
                      (let-values (((got err) (io-call+errno (proc-c-read fd buf want))))
                        (cond
                          ((> got 0)
                           (proc-buf->bv! buf bv start got scratch)
                           got)
                          ;; the write end is gone and nothing more can arrive: let
                          ;; go of the descriptor now (released when this read leaves)
                          ((= got 0) (proc-fd-shut! l) 0)
                          ((= err proc-EINTR) (retry))
                          ((= err proc-EAGAIN)
                           (if (proc-fd-await-ready l (jolt-keyword "read"))
                               (retry)
                               (begin
                                 (let ((flags (proc-fcntl-get fd proc-F-GETFL)))
                                   (proc-fcntl-set fd proc-F-SETFL (fxand flags (fxnot proc-O-NONBLOCK))))
                                 (retry))))
                          (else 0)))))))))
        #f #f
        (lambda () (proc-fd-shut! l)))
      l
      (proc-fd-life-waiting l))))
;; a write to the stdin of a child that has exited, which the JDK closed with it
(define (proc-shut-write) (io-throw "Stream closed"))
(define (proc-fd-output-port fd)
  (let* ((l (proc-fd-life-new fd #f))
         (buf (proc-fd-life-buf l))
         (scratch (proc-scratch-copier)))
    (proc-fd-register!
      (make-custom-binary-output-port
        (string-append "process-fd-" (number->string fd))
        (lambda (bv start n)
          (proc-fd-op l proc-shut-write
            (lambda ()
              (let ((want (min n proc-fd-buf-size)))
                (proc-bv->buf! buf bv start want scratch)
                (let retry ()
                  ;; the read side's twin, and the branch a fiber woken by a shut
                  ;; lands on
                  (if (proc-fd-shut-now? l)
                      (proc-shut-write)
                      (let-values (((wrote err) (io-call+errno (proc-c-write fd buf want))))
                        (cond
                          ((>= wrote 0) wrote)
                          ((= err proc-EINTR) (retry))
                          ((= err proc-EAGAIN)
                           (if (proc-fd-await-ready l (jolt-keyword "write"))
                               (retry)
                               (begin
                                 (let ((flags (proc-fcntl-get fd proc-F-GETFL)))
                                   (proc-fcntl-set fd proc-F-SETFL (fxand flags (fxnot proc-O-NONBLOCK))))
                                 (retry))))
                          (else (io-throw (or (and c-strerror (c-strerror err)) "write to child failed")))))))))))
        #f #f
        (lambda () (proc-fd-shut! l)))
      l)))
;; ST's streams once it has exited: ASKED? as for proc-fd-at-exit!, which has the
;; rule. For the program its stdin goes whatever is in flight: nothing can read what
;; is written now, and the JDK closes it at exit, so a later write raises. Bytes
;; still in the Chez port's buffer are dropped with it. A stream that is no pipe
;; port of ours has no life here.
(define (proc-streams-at-exit! st asked?)
  (let ((in (proc-fd-life-of (proc-p-stdin-port st))))
    (cond ((not in))
          (asked? (proc-fd-mark-shut! in))
          (else (proc-fd-at-exit! in #f))))
  (for-each (lambda (is)
              ;; one that was marked reads a port of its own over the pipe's
              (let ((l (and (in-stream? is) (proc-fd-life-of (in-stream-port (or (in-stream-wrapped is) is))))))
                (when l (proc-fd-at-exit! l asked?))))
            (list (proc-p-stdout-is st) (proc-p-stderr-is st))))

;; What the API hands back for a stream that was INHERITED: the JVM's null
;; streams. Reads are at EOF from the start; writes are accepted and dropped.
(define (proc-null-input-port)
  (open-bytevector-input-port (make-bytevector 0)))
(define (proc-null-output-port)
  (make-custom-binary-output-port "process-null" (lambda (bv start n) n) #f #f #f))
;; The streams getOutputStream / getInputStream / getErrorStream answer, as
;; the JDK's classes: a pipe end on POSIX, a buffered stream over one on
;; Windows, and ProcessBuilder's null stream for one that was redirected (PIPE
;; is #f for those: the spawn made no pipe). A pipe end is a BufferedInputStream too,
;; and so can be marked.
(define proc-pipe-in-class "java.lang.ProcessImpl$ProcessPipeInputStream")
(define proc-pipe-out-class "java.lang.ProcessImpl$ProcessPipeOutputStream")
(define (proc-in-stream port pipe cls)
  (if pipe
      (stream-classed! (make-buffered-in-stream (make-in-stream port)) cls)
      (stream-classed! (make-in-stream port) "java.lang.ProcessBuilder$NullInputStream")))
(define (proc-out-stream port pipe cls)
  (if pipe
      (stream-classed! (make-buffered-port-stream port) cls)
      (stream-classed! (make-out-stream port) "java.lang.ProcessBuilder$NullOutputStream")))

;; The pipe fds are not close-on-exec: macOS has no pipe2()/O_CLOEXEC (unlike
;; Linux), so FD_CLOEXEC can only be applied with a SEPARATE fcntl(F_SETFD)
;; call after pipe() returns -- and that leaves a window, between pipe() and
;; that fcntl call, where a concurrent spawn's child could still inherit the
;; fd and hold a read end open past this child's exit. This is true even now
;; that this file has a working arm64 fcntl binding (proc-fcntl-get/-set
;; above, via the (__varargs_after 2) marker): a working fcntl fixes whether
;; we CAN make the F_SETFD call safely, not the fact that pipe() and
;; F_SETFD are still two separate syscalls with a gap between them. Exclusion
;; by mutex instead: no other fd-level spawn runs between pipe() and
;; posix_spawn.
(define proc-spawn-fd-mutex (make-mutex))

;; --- the child gets its own stdio and nothing else ---------------------------
;; A descriptor with no file action IS the parent's descriptor, and posix_spawn
;; hands the child EVERY one of them: the source files jolt has open, its nREPL
;; listener, a socket a library is serving on. The JVM's child gets the three
;; stdio streams and nothing else, and the difference is load-bearing rather
;; than cosmetic. A child holding a copy of a listening socket keeps that port
;; BOUND after the parent closes it, for as long as the child lives — and an
;; ORPHANED child (parent killed by a test runner's per-namespace timeout, say)
;; holds it for as long as IT lives, so the next run cannot bind the port at all
;; (jolt-fhv, #910: "bind failed on port 54603" behind curl children aged hours).
;;
;; Three ways to say "and close the rest", in preference order:
;;
;;   1. posix_spawn_file_actions_addclosefrom_np(fa, 3), added LAST so it runs
;;      after the dup2s have put the pipes on 0/1/2. One action, one
;;      close_range(2) in the child, and no window at all: the set it closes is
;;      decided in the child, after this process can no longer add to it.
;;   2. POSIX_SPAWN_CLOEXEC_DEFAULT on macOS (proc-cloexec-default?): the kernel
;;      starts the child with everything closed except what a file action names,
;;      so the dup2'd pipes survive and an INHERITED stdio stream is named with
;;      addinherit_np. Decided at spawn time like 1; no snapshot.
;;   3. Where neither resolves — every glibc below 2.34, which is most of the
;;      range jolt's released Linux binary targets — enumerate this process's
;;      own open descriptors (/proc/self/fd on Linux, /dev/fd on BSD) and add one
;;      addclose per fd. The snapshot is taken in the PARENT, so a descriptor
;;      another thread opens between the listing and the spawn is still
;;      inherited; proc-spawn-fd-mutex serialises spawns against each other, not
;;      against the rest of the program. That residual window is one this file
;;      cannot close without the syscall in 1, and it is a far smaller one than
;;      inheriting the whole table.
;;
;; Each enumerated fd is confirmed open with fcntl(F_GETFD) before its action is
;; added, because an addclose of an already-closed fd is a file action that
;; FAILS. The check does not close the window either: a descriptor another
;; thread closes between it and posix_spawn — a sibling's drained pipe, a file, a
;; port a finalizer released — leaves a close action on a dead fd. glibc and musl
;; ignore that in the child (a close below the fd limit that fails is skipped);
;; the Darwin kernel fails the WHOLE spawn with EBADF, which is how three worker
;; threads sharing a ThreadLocal<Process> lost one subprocess to "posix_spawn
;; failed (errno 9)" — and why macOS takes tier 2, where nothing is snapshotted.
;; The listing is itself served by an open directory descriptor which is gone
;; again by the time directory-list returns, so the snapshot always contains at
;; least one such fd. Without a working fcntl there is nothing to confirm with and
;; the fallback declines rather than risk a spawn that cannot exec — that is
;; today's inheritance, which is the honest degradation here.
(define proc-F-GETFD 1)        ; macOS + Linux
(define (proc-fd-live? fd)
  (and proc-fcntl-get (>= (proc-fcntl-get fd proc-F-GETFD) 0)))
(define (proc-open-fd-dir)
  (let loop ((ds '("/proc/self/fd" "/dev/fd")))
    (cond ((null? ds) #f)
          ((guard (e (#t #f)) (file-directory? (car ds))) (car ds))
          (else (loop (cdr ds))))))

;; Tier 1 is the only tier a machine with a new enough glibc would ever run, so
;; the gate could not see tier 2 at all. JOLT_NO_SPAWN_CLOSEFROM=1 makes this
;; process take the enumeration path, and test/chez/process-test.clj re-runs the
;; inheritance case in a child jolt with it set.
(define (proc-closefrom-disabled?)
  (let ((v (getenv "JOLT_NO_SPAWN_CLOSEFROM"))) (and v (not (string=? v "")) #t)))

;; Tier 2: Darwin, with the attribute and inherit entries resolved. The same
;; switch turns it off, so the enumeration fallback stays reachable from a Mac
;; for the gate that exercises it.
(define (proc-cloexec-default?)
  (and (eq? (sa-os-family) 'macos)
       proc-attr-init proc-attr-setflags proc-attr-destroy proc-fa-inherit
       (not (proc-closefrom-disabled?))
       #t))

;; `keep` names the fds that already have a close action of their own (the
;; pipe ends), so the fallback does not add a second one and fail it.
(define (proc-close-inherited-fds! fa keep)
  (if (and proc-fa-closefrom (not (proc-closefrom-disabled?)))
      (proc-fa-closefrom fa 3)
      (let ((dir (proc-open-fd-dir)))
        (when (and dir proc-fcntl-get)
          (for-each
            (lambda (name)
              (let ((fd (string->number name)))
                (when (and fd (integer? fd) (exact? fd) (>= fd 3)
                           (not (memv fd keep)) (proc-fd-live? fd))
                  (proc-fa-close fa fd))))
            (guard (e (#t '())) (directory-list dir)))))))

;; The shell every fd-level spawn goes through (as `sh -c "exec prog args"`).
;; /bin/sh on every POSIX host but one: Android has no /bin before 10, and a
;; container built from its system image (termux-docker) has none at all, while
;; /system/bin/sh is always there. Termux's app hides the gap by preloading
;; termux-exec, which rewrites a /bin/sh exec, but a jolt started without that
;; preload (env -i, a service, a plain adb shell) could spawn nothing. Decided
;; once, on first spawn.
(define proc-posix-shell
  (let ((sh #f))
    (lambda ()
      (or sh
          (let ((found (if (or (file-exists? "/bin/sh")
                               (not (file-exists? "/system/bin/sh")))
                           "/bin/sh"
                           "/system/bin/sh")))
            (set! sh found)
            found)))))

;; --- start() returns after the child has exec'd --------------------------------
;; The JDK's start() does not return until the child has exec'd (or failed to),
;; and glibc, musl and Darwin's posix_spawn wait the same way. bionic's does not:
;; it returns as soon as the child is forked, before the child has run a single
;; file action. The parent then races its own child: a listener it closes right
;; after start() is still bound in the child for a moment (the port case in
;; process-test.clj), and the child's descriptor table is briefly the parent's.
;;
;; So every spawn carries an exec barrier: a pipe whose write end is FD_CLOEXEC
;; and is left open in the child (it is in the enumeration's keep list), while
;; the read end gets a close action. The parent drops its write end once
;; posix_spawn returns and reads to EOF, which arrives when the child's copy
;; goes: at exec, or earlier under tier 1's closefrom, which has already done
;; the closing the barrier exists for. A child that dies before exec closes it
;; too. On a spawn that already waits the EOF is there by the first read.
;; Without a working fcntl there is no barrier (#f): the write end would survive
;; into the child and the read would last as long as the child does.
(define proc-F-SETFD 2)
(define proc-FD-CLOEXEC 1)

;; Block until the barrier's read end reads EOF, then close it.
(define (proc-await-exec fd)
  (let ((buf (sa-foreign-alloc 1)))
    (let retry ()
      (let-values (((got err) (io-call+errno (proc-c-read fd buf 1))))
        (cond ((> got 0) (retry))
              ((and (< got 0) (= err proc-EINTR)) (retry))
              (else #f))))
    (sa-foreign-free buf)
    (proc-c-close fd)))

;; Spawn SPEC (proc-spawn-spec: the program itself, or `/bin/sh -c cmd`) with
;; fd-level stdio: a stream in INHERITED, a list of 0, 1 and 2, gets no file action
;; (the child keeps the parent's descriptor); the rest get pipes, except a stderr
;; merged into stdout, which is a dup2 of the child's 1 onto its 2.
;; Returns (values stdin-port stdout-port stderr-port pid), #f for inherited
;; ends. The child starts with an empty signal mask, set through the attribute
;; (POSIX_SPAWN_SETSIGMASK) where the platform has it, else by emptying this
;; thread's mask around the spawn itself (see the call below).
;;
;; Every descriptor made on the way is OPEN's until it is closed or behind a port,
;; and what is still there at the end is closed, whatever ended it: the child's ends
;; and the redirect files after a spawn, the parent's as well after a failed one.
(define (proc-spawn-fd-level spec inherited)
  (define open '())
  (define (own! fd) (set! open (cons fd open)) fd)
  (define (disown! fd) (set! open (remv fd open)) fd)
  (define (shut! fd) (proc-c-close (disown! fd)))
  (dynamic-wind
    jolt-finally-in
    (lambda ()
      ;; The file redirects are opened first, outside the lock.
      (let* ((files (proc-open-redirect-files spec own!))
             (fds (proc-spawn-locked spec files inherited own! shut!)))
        ;; Outside the lock: the child's table was copied at fork, so a spawn that
        ;; starts meanwhile cannot reach it, and waiting on exec here would
        ;; serialise every spawn behind the slowest child's exec.
        (let ((fd (vector-ref fds 4))) (when fd (proc-await-exec (disown! fd))))
        ;; the ports are built out here because their read and write can park,
        ;; which nothing in a jolt-with-mutex may (test/parkcheck)
        (let ((port (lambda (i make) (let ((fd (vector-ref fds i))) (and fd (make (disown! fd)))))))
          (values (port 0 proc-fd-output-port) (port 1 proc-fd-input-port) (port 2 proc-fd-input-port)
                  (vector-ref fds 3)))))
    (lambda () (for-each proc-c-close open))))
;; The errno of the call that failed SPEC's start, kept there for proc-spawn-posix.
(define (proc-spawn-failed! spec err . subject)
  (vector-set! spec 7 err)
  (throw-jvm (quote java.io.IOException)
    (apply string-append (proc-spec-what spec) ": "
           (if (null? subject)
               (list (proc-errno-cause err))
               (list (car subject) " (" (proc-strerror err "open failed") ")")))))
;; A pipe as (read end . write end). A nonblocking end is one the PARENT keeps
;; (NONBLOCKING is car or cdr): O_NONBLOCK is set at creation and never
;; poller-gated, so the retry loops of proc-fd-input-port and proc-fd-output-port
;; can park a fiber on EAGAIN instead of pinning the carrier. Never the child's end:
;; dup'd descriptors share their file status flags, O_NONBLOCK included, so the
;; child would find its own stdio non-blocking and see spurious EAGAINs.
(define (proc-spawn-pipe spec own! nonblocking)
  (let ((fds (sa-foreign-alloc 8)))
    (let*-values (((rc err) (io-call+errno (proc-c-pipe fds)))
                  ((p) (and (= rc 0) (cons (own! (sa-foreign-ref 'int fds 0))
                                           (own! (sa-foreign-ref 'int fds 4))))))
      (sa-foreign-free fds)
      (unless p (proc-spawn-failed! spec err))
      (when nonblocking (proc-set-nonblocking! (nonblocking p)))
      p)))
;; pipe() through posix_spawn, under the one lock. -> #(stdin-write stdout-read
;; stderr-read pid barrier-read), #f for a pipe that was not made. The child's ends
;; are closed.
(define (proc-spawn-locked spec files inherited own! shut!)
  (jolt-with-mutex proc-spawn-fd-mutex
    (let* ((pipe (lambda (fd nonblocking)
                   (and (not (memv fd inherited)) (not (assv fd files))
                        (proc-spawn-pipe spec own! nonblocking))))
           (in-p  (pipe 0 cdr))
           (out-p (pipe 1 car))
           (err-p (and (not (proc-spec-merge? spec)) (pipe 2 car)))
           (barrier (and proc-fcntl-set
                         (let ((p (proc-spawn-pipe spec own! #f)))
                           (and (= 0 (proc-fcntl-set (cdr p) proc-F-SETFD proc-FD-CLOEXEC)) p))))
           (ours (lambda (p end) (and p (end p))))
           (pid (proc-spawn-call spec files inherited in-p out-p err-p barrier)))
      (when in-p  (shut! (car in-p)))
      (when out-p (shut! (cdr out-p)))
      (when err-p (shut! (cdr err-p)))
      (when barrier (shut! (cdr barrier)))
      (vector (ours in-p cdr) (ours out-p car) (ours err-p car) pid (ours barrier car)))))
;; posix_spawn itself, its attributes and file actions around it -> the pid
(define (proc-spawn-call spec files inherited in-p out-p err-p barrier)
  (let* ((fa (sa-foreign-alloc 128))
         (cloexec? (proc-cloexec-default?))
         (sigmask? (proc-sigmask-attr-ok?))
         (attr (proc-spawn-attr cloexec? (proc-sigdefault-ok?) sigmask?))
         (pidbuf (sa-foreign-alloc 8))
         (child-end (lambda (p end other to)
                      (when p
                        (proc-fa-dup2 fa (end p) to)
                        (proc-fa-close fa (end p)) (proc-fa-close fa (other p))))))
    (proc-fa-init fa)
    ;; An inherited stream has no dup2 naming it, so under the flag it
    ;; would be closed with everything else: name it.
    (when cloexec? (for-each (lambda (fd) (proc-fa-inherit fa fd)) inherited))
    (child-end in-p car cdr 0)
    (child-end out-p cdr car 1)
    (child-end err-p cdr car 2)
    ;; a file redirect: the parent's descriptor onto the stream, then shut
    (for-each (lambda (p) (proc-fa-dup2 fa (cdr p) (car p)) (proc-fa-close fa (cdr p)))
              files)
    ;; after stdout's own dup2, so 2 becomes whatever 1 is now: the pipe, or
    ;; the inherited descriptor
    (when (proc-spec-merge? spec) (proc-fa-dup2 fa 1 2))
    (when (proc-spec-dir spec) (proc-fa-chdir fa (proc-spec-dir spec)))
    ;; The barrier's write end stays open until exec (it is FD_CLOEXEC).
    (when barrier (proc-fa-close fa (car barrier)))
    ;; LAST of the file actions, so the dup2s above have already moved the
    ;; child's ends onto 0/1/2 by the time everything else goes. Under
    ;; CLOEXEC_DEFAULT the kernel does this part.
    (unless cloexec?
      (proc-close-inherited-fds!
        fa (append (map cdr files)
                   (apply append (map (lambda (p) (if p (list (car p) (cdr p)) '()))
                                      (list in-p out-p err-p barrier))))))
    (let* ((path (proc-spec-path spec))
           (argv (proc-marshal-argv (proc-spec-argv spec)))
           (envp (proc-marshal-argv
                  (map (lambda (p) (string-append (car p) "=" (cdr p)))
                       (proc-spec-env spec))))
           ;; With SETSIGMASK the attribute gives the child its empty mask
           ;; and this thread's stays as it is; without it the child
           ;; inherits this thread's mask, which must then carry none of
           ;; jolt's own blocking for the length of the spawn (concurrency.ss).
           (rc (let ((spawn (lambda () (proc-c-spawn pidbuf path fa (or attr 0) (car argv) (car envp)))))
                 (if sigmask? (spawn) (jolt-with-empty-sigmask spawn))))
           (pid (sa-foreign-ref 'int pidbuf 0)))
      (proc-fa-destroy fa)
      (when attr (proc-attr-destroy attr) (sa-foreign-free attr))
      (sa-foreign-free fa) (sa-foreign-free pidbuf)
      (proc-free-argv argv) (proc-free-argv envp)
      (if (= rc 0) pid (proc-spawn-failed! spec rc)))))
;; The spawn's attributes, allocated, or #f where none is to be set.
(define (proc-spawn-attr cloexec? sigdef? sigmask?)
  (define (with-sigset signals set-attr!)
    (let ((set (sa-foreign-alloc proc-sigset-bytes)))
      (proc-c-sigemptyset set)
      (for-each (lambda (s) (proc-c-sigaddset set s)) signals)
      (set-attr! set)                    ; the attribute keeps its own copy
      (sa-foreign-free set)))
  (and (or cloexec? sigdef? sigmask?)
       (let ((attr (sa-foreign-alloc proc-attr-bytes)))
         (proc-attr-init attr)
         (proc-attr-setflags attr
           (fxior (if cloexec? proc-POSIX-SPAWN-CLOEXEC-DEFAULT 0)
                  (if sigdef? proc-POSIX-SPAWN-SETSIGDEF 0)
                  (if sigmask? proc-POSIX-SPAWN-SETSIGMASK 0)))
         (when sigmask? (with-sigset '() (lambda (set) (proc-attr-setsigmask attr set))))
         (when sigdef? (with-sigset (list proc-SIGPIPE) (lambda (set) (proc-attr-setsigdefault attr set))))
         attr)))

;; --- java.lang.Process -------------------------------------------------------
;; state: #(stdin-os stdout-is stderr-is pid exit-box cmd mutex stdout-port
;;          stdin-port inherit-latches signalled-box win-handle)
;; win-handle is the Win32 process HANDLE on the CreateProcessW path and #f on
;; every other one — it is what stands in for waitpid there (proc-status-once).
(define (proc-p-stdin-os st)   (vector-ref (jhost-state st) 0))
(define (proc-p-stdout-is st)  (vector-ref (jhost-state st) 1))
(define (proc-p-stderr-is st)  (vector-ref (jhost-state st) 2))
(define (proc-p-pid st)        (vector-ref (jhost-state st) 3))
(define (proc-p-exit-box st)   (vector-ref (jhost-state st) 4))
(define (proc-p-mutex st)      (vector-ref (jhost-state st) 6))
(define (proc-p-stdout-port st) (vector-ref (jhost-state st) 7))
(define (proc-p-stdin-port st)  (vector-ref (jhost-state st) 8))
(define (proc-p-inherit-latches st) (vector-ref (jhost-state st) 9))
;; The 128+signal status of a signal WE sent, if any — the one recoverable answer
;; when the child turns out to be unwaitable (see proc-lost-status).
(define (proc-p-signalled st)  (vector-ref (jhost-state st) 10))
;; The Win32 process handle, or #f off the CreateProcessW path.
(define (proc-p-win-handle st)
  (let ((v (jhost-state st))) (and (> (vector-length v) 11) (vector-ref v 11))))

;; ONE status probe for ST's child, in proc-waitpid-once's (rc decoded errno)
;; convention, whichever way the child was created — so proc-reap-once,
;; proc-alive? and exitValue are each written once. Windows has no waitpid and no
;; wait-status word to decode; the process HANDLE answers there instead.
;;
;; A reaped child's handle is closed here, as the JDK closes it: every caller
;; caches the status it answers in the exit-box, under the process mutex, and
;; never asks again, so nothing reads the handle after this. Left open it pins the
;; kernel's process object for the life of jolt, one per spawn. The slot goes to
;; #f, which proc-signal reads (under the same mutex) as "nothing to terminate".
(define (proc-status-once st)
  (let ((h (proc-p-win-handle st)))
    (if h
        (call-with-values (lambda () (proc-win-status-once h (proc-p-pid st)))
          (lambda (rc decoded err)
            (when decoded
              ((proc-win-close-handle) h)
              (vector-set! (jhost-state st) 11 #f))
            (values rc decoded err)))
        (let ((c (proc-reaped-take! st)))
          (if c
              (values (proc-p-pid st) c 0)
              (proc-waitpid-once (proc-p-pid st) #t))))))

;; ProcessBuilder.start resolves the program before spawning and throws
;; IOException("…No such file or directory") when it can't be found; our shell
;; would otherwise fail at exec (127) with a different message. Mirror it:
;;   - absolute program: the file must exist
;;   - separator-bearing relative program: resolves against the child cwd, like exec
;;   - bare name: an entry of that name must be on PATH
;;
;; Windows spells all three differently, and this used to know none of it
;; (jolt-lang/jolt#1074). PATH is ";"-separated there, so splitting on ":" turned
;; "C:\Windows\System32" into "C" and "\Windows\System32" and nothing on PATH
;; was ever found; a drive-absolute "C:/Windows/System32/curl.exe" was read as
;; relative and joined onto the child cwd; and a bare name resolves through
;; PATHEXT, so "curl" IS curl.exe. Only a "/"-rooted program (rooted on the
;; current drive) and a slash-bearing relative one worked, which is why
;; babashka.process threw "Cannot resolve program: curl" before a spawn was even
;; attempted.
;;
;; Every decision below takes the platform (and PATH / PATHEXT / the existence
;; test) as a parameter, so the Windows rows are pinned from the Linux runner —
;; the arrangement sa-os-family-for-tag and jfile-fold-dots-for already use
;; (test/chez/win-platform-test.ss).

;; A PATH entry is whatever spelling the environment holds — "C:\Windows\System32"
;; natively — and the joined program path is what the OS is asked for and what
;; an unresolvable-program message names, so it keeps that spelling
;; (java/io.ss path-join-sep, shared with the java.nio.file Path shim).
(define (proc-path-join-for windows? a b)
  (let ((n (string-length a)))
    (cond ((= n 0) b)
          ((path-sep-for? windows? (string-ref a (- n 1))) (string-append a b))
          (else (string-append a (path-join-sep windows? a) b)))))

;; A backslash is a separator only on Windows; on POSIX it is an ordinary
;; character in a filename, so "a\b" there is a bare name to look up on PATH.
(define (proc-has-separator-for? windows? s)
  (let loop ((i 0))
    (cond ((= i (string-length s)) #f)
          ((char=? (string-ref s i) #\/) #t)
          ((and windows? (char=? (string-ref s i) #\\)) #t)
          (else (loop (+ i 1))))))

;; cmd quotes a PATH entry that holds a space ("C:\Program Files\x";C:\y); the
;; quotes are the shell's, not part of the directory name.
(define (proc-unquote s)
  (let ((n (string-length s)))
    (if (and (>= n 2) (char=? (string-ref s 0) #\") (char=? (string-ref s (- n 1)) #\"))
        (substring s 1 (- n 1))
        s)))
(define (proc-path-entries-for windows? path)
  (map proc-unquote (str-literal-split (or path "") (path-list-separator-for windows?))))

;; CreateProcess appends an extension from PATHEXT when the program name has
;; none, which is the whole reason a bare "curl" finds curl.exe. The bare name is
;; tried first, so a program that already carries its extension still resolves as
;; itself. cmd's own default list stands in when the variable is unset.
(define proc-default-pathext ".COM;.EXE;.BAT;.CMD")
(define (proc-name-candidates-for windows? pathext prog)
  (if (not windows?)
      (list prog)
      (cons prog
            (let loop ((exts (str-literal-split
                              (if (and pathext (> (string-length pathext) 0))
                                  pathext proc-default-pathext)
                              ";"))
                       (acc '()))
              (cond ((null? exts) (reverse acc))
                    ((= (string-length (car exts)) 0) (loop (cdr exts) acc))
                    (else (loop (cdr exts) (cons (string-append prog (car exts)) acc))))))))
;; The candidate (P, or P plus a PATHEXT extension) that exists, or #f.
(define (proc-candidate-found windows? pathext exists? p)
  (let loop ((cs (proc-name-candidates-for windows? pathext p)))
    (cond ((null? cs) #f)
          ((exists? (car cs)) (car cs))
          (else (loop (cdr cs))))))
(define (proc-candidate-exists? windows? pathext exists? p)
  (and (proc-candidate-found windows? pathext exists? p) #t))

;; The file a PATH search for PROG lands on, or #f: `command -v` for a bare name.
(define (proc-on-path-found windows? pathext path prog exists?)
  (let loop ((dirs (proc-path-entries-for windows? path)))
    (cond ((null? dirs) #f)
          ((and (> (string-length (car dirs)) 0)
                (proc-candidate-found windows? pathext exists?
                                      (proc-path-join-for windows? (car dirs) prog))))
          (else (loop (cdr dirs))))))
(define (proc-on-path-for? windows? pathext path prog exists?)
  (and (proc-on-path-found windows? pathext path prog exists?) #t))

(define (proc-program-resolvable-for? windows? pathext path base prog exists?)
  (cond
    ((= (string-length prog) 0) #f)
    ;; Named as spelled, never joined to a base: POSIX "/x", Windows "C:\x",
    ;; "C:/x" and "\\srv\sh\x" — and Windows "\x", which is rooted on the
    ;; process's current drive and so is the OS's to resolve, not ours.
    ((or (jfile-path-absolute-for? windows? prog)
         (windows-root-relative-for? windows? prog))
     (proc-candidate-exists? windows? pathext exists? prog))
    ((proc-has-separator-for? windows? prog)
     (proc-candidate-exists? windows? pathext exists?
                             (proc-path-join-for windows? base prog)))
    (else (proc-on-path-for? windows? pathext path prog exists?))))

;; What a PATH search may land on. `command -v` and execvp skip a directory and a
;; file without execute permission and keep looking, so a stray `ls/` directory
;; or a mode-644 `true` early on PATH is not the program. Windows has no execute
;; bit (PATHEXT decides what runs there), so only the directory is skipped.
(define proc-which-candidate?
  (if (eq? (sa-os-family) 'windows)
      (lambda (p) (and (file-exists? p) (not (file-directory? p))))
      (lambda (p)
        (and (guard (e (#t #f)) (and (file-regular? p) (not (file-directory? p))))
             (file-accessible? p access-x-ok)))))

;; Where PROG resolves, as a spawn would resolve it: a path as spelled (joined to
;; the cwd when relative), a bare name on this process's PATH. -> the file, or #f.
(define (proc-which prog)
  (let ((windows? (eq? (sa-os-family) 'windows)) (pathext (getenv "PATHEXT")))
    (cond
      ((= (string-length prog) 0) #f)
      ((or (jfile-path-absolute-for? windows? prog) (windows-root-relative-for? windows? prog))
       (proc-candidate-found windows? pathext proc-which-candidate? prog))
      ((proc-has-separator-for? windows? prog)
       (proc-candidate-found windows? pathext proc-which-candidate?
                             (proc-path-join-for windows? (process-directory) prog)))
      (else (proc-on-path-found windows? pathext (getenv "PATH") prog proc-which-candidate?)))))

;; How PROG would start from EFFECTIVE-DIR: ok, barred (there is such a file, and
;; none that may be executed) or missing.
(define (proc-program-state prog effective-dir)
  (define (resolves? exists?)
    (proc-program-resolvable-for?
      (eq? (sa-os-family) 'windows) (getenv "PATHEXT") (getenv "PATH")
      (or effective-dir ".") prog exists?))
  (cond ((resolves? proc-which-candidate?) 'ok)
        ((resolves? file-exists?) 'barred)
        (else 'missing)))


;; --- the Windows spawn path (CreateProcessW) ---------------------------------
;; Where posix_spawn does not exist, jolt used to fall back to Chez's
;; open-process-ports and hand it proc-build-shell-command's string. That string
;; is built for /bin/sh — it opens with `exec `, prefixes `cd 'DIR' &&` and
;; `env -i K=V …`, and quotes argv with sh rules — and on Windows it reaches
;; cmd.exe, which stops at the first token. So EVERY spawn failed, and failed
;; QUIETLY: exit 0, empty stdout, and "'exec' is not recognized…" on a stderr
;; nobody was required to read (jolt-lang/jolt#1108). java.lang.ProcessBuilder,
;; clojure.java.shell and babashka.process were all unusable there.
;;
;; The fix is not a better string. ProcessBuilder's contract is an argv LIST and
;; no shell at all, and Windows has an API shaped exactly like that, so this is
;; what the JDK does: build the one command line CreateProcessW takes, pipe the
;; three streams with CreatePipe, and reap through the process handle. No shell
;; is involved in either direction, which is also how the quoting stops being a
;; guessing game.
;;
;; Modelled on the JDK's own Windows implementation, read rather than recalled:
;; java.base/windows/classes/java/lang/ProcessImpl.java for the command line and
;; java.base/windows/native/libjava/ProcessImpl_md.c for the spawn. Where they
;; differ from the POSIX path here, the JDK's answer wins — the point is that a
;; ProcessBuilder behaves the same on both.

(define proc-win? (eq? (sa-os-family) 'windows))

;; --- kernel32 / user32 entry points ------------------------------------------
;; Lazily resolved through io.ss's win32 surface: off Windows not one of these
;; loads a library or looks up a symbol.
(define-win32-proc proc-win-create-pipe
  "kernel32.dll" "CreatePipe" (void* void* void* unsigned-32) int)
(define-win32-proc proc-win-set-handle-info
  "kernel32.dll" "SetHandleInformation" (void* unsigned-32 unsigned-32) int)
(define-win32-proc proc-win-get-handle-info
  "kernel32.dll" "GetHandleInformation" (void* void*) int)
(define-win32-proc proc-win-create-process
  "kernel32.dll" "CreateProcessW"
  (void* void* void* void* int unsigned-32 void* void* void* void*) int)
(define-win32-proc proc-win-close-handle
  "kernel32.dll" "CloseHandle" (void*) int)
(define-win32-proc proc-win-get-std-handle
  "kernel32.dll" "GetStdHandle" (int) void*)
(define-win32-proc proc-win-wait-single
  "kernel32.dll" "WaitForSingleObject" (void* unsigned-32) unsigned-32)
(define-win32-proc proc-win-get-exit-code
  "kernel32.dll" "GetExitCodeProcess" (void* void*) int)
(define-win32-proc proc-win-terminate
  "kernel32.dll" "TerminateProcess" (void* unsigned-32) int)
(define-win32-proc proc-win-get-process-id
  "kernel32.dll" "GetProcessId" (void*) unsigned-32)
(define-win32-proc proc-win-open-process
  "kernel32.dll" "OpenProcess" (unsigned-32 int unsigned-32) void*)
(define-win32-proc proc-win-peek-named-pipe
  "kernel32.dll" "PeekNamedPipe" (void* void* unsigned-32 void* void* void*) int)
(define-win32-proc proc-win-last-error
  "kernel32.dll" "GetLastError" () unsigned-32)
(define-win32-proc proc-win-create-file
  "kernel32.dll" "CreateFileW"
  (void* unsigned-32 unsigned-32 void* unsigned-32 unsigned-32 void*) void*)
;; A console window decides whether CREATE_NO_WINDOW may be used, exactly as
;; ProcessImpl_md.c decides it. user32 is the only non-kernel32 entry here, and a
;; host without it degrades to "no console", which is the conservative answer.
(define-win32-proc proc-win-get-console-window
  "user32.dll" "GetConsoleWindow" () void*)

;; ReadFile/WriteFile PARK: a pipe read waits for the child, and a plain foreign
;; call keeps the thread active for the stop-the-world collector, so one blocked
;; on an idle pipe would freeze every other thread's GC. The buffers they are
;; handed live in foreign memory for the same reason (see jolt-foreign-proc-blocking).
;;
;; Deliberately NOT overlapped I/O, so there is no readiness to hand the fiber
;; poller and a parked read holds its carrier thread. That is the same trade
;; proc-nonblock-ok? already documents for a host without fcntl: on Windows a
;; CreatePipe pipe is synchronous, and making it otherwise means OVERLAPPED
;; structures and completion ports through this whole layer. Correct and
;; blocking, rather than clever and unverifiable.
(define-win32-proc-blocking proc-win-read-file
  "kernel32.dll" "ReadFile" (void* void* unsigned-32 void* void*) int)
(define-win32-proc-blocking proc-win-write-file
  "kernel32.dll" "WriteFile" (void* void* unsigned-32 void* void*) int)

;; Every entry point the spawn needs. #f for any one of them means this path
;; cannot run — see proc-win-spawn-ok? below, and the loud failure in
;; proc-pb-start that replaced the silent sh-string fallback.
(define (proc-win-spawn-ok?)
  (and proc-win?
       (proc-win-create-pipe) (proc-win-set-handle-info) (proc-win-create-process)
       (proc-win-close-handle) (proc-win-get-std-handle) (proc-win-wait-single)
       (proc-win-get-exit-code) (proc-win-read-file) (proc-win-write-file)
       #t))

;; --- Win32 constants ---------------------------------------------------------
(define proc-win-STARTF-USESTDHANDLES       #x100)
(define proc-win-CREATE-NO-WINDOW           #x08000000)
(define proc-win-CREATE-UNICODE-ENVIRONMENT #x00000400)
(define proc-win-HANDLE-FLAG-INHERIT        1)
(define proc-win-STD-INPUT-HANDLE  -10)
(define proc-win-STD-OUTPUT-HANDLE -11)
(define proc-win-STD-ERROR-HANDLE  -12)
(define proc-win-WAIT-OBJECT-0 0)
(define proc-win-GENERIC-READ      #x80000000)
(define proc-win-GENERIC-WRITE     #x40000000)
(define proc-win-FILE-APPEND-DATA  #x00000004)
(define proc-win-SYNCHRONIZE       #x00100000)
(define proc-win-FILE-SHARE-READ   #x00000001)
(define proc-win-FILE-SHARE-WRITE  #x00000002)
(define proc-win-FILE-SHARE-DELETE #x00000004)
(define proc-win-CREATE-ALWAYS     2)
(define proc-win-OPEN-EXISTING     3)
(define proc-win-OPEN-ALWAYS       4)
(define proc-win-FILE-ATTRIBUTE-NORMAL #x80)
(define proc-win-PROCESS-QUERY-LIMITED-INFORMATION #x1000)
(define proc-win-PROCESS-TERMINATE #x0001)
(define proc-win-SYNCHRONIZE-ACCESS #x00100000)

(define proc-win-ptr-size (sa-foreign-sizeof 'void*))
;; A Win32 HANDLE comes back through Chez's void* as an UNSIGNED address, so
;; INVALID_HANDLE_VALUE — (HANDLE)-1 — is all ones at the pointer's width rather
;; than -1. Comparing against -1 would never match and every failed CreateFileW
;; would be taken for a usable handle.
(define proc-win-INVALID-HANDLE (- (expt 2 (* 8 proc-win-ptr-size)) 1))
(define (proc-win-handle-ok? h)
  (and (number? h) (not (= h 0)) (not (= h proc-win-INVALID-HANDLE))))

;; STARTUPINFOW / PROCESS_INFORMATION field offsets, derived from the pointer
;; width rather than hardcoded for x64: the struct is
;;   DWORD cb; LPWSTR lpReserved, lpDesktop, lpTitle;
;;   DWORD dwX dwY dwXSize dwYSize dwXCountChars dwYCountChars dwFillAttribute dwFlags;
;;   WORD wShowWindow, cbReserved2; LPBYTE lpReserved2;
;;   HANDLE hStdInput, hStdOutput, hStdError;
;; which is 104 bytes on x64 and 68 on x86 — both of which these formulas give.
(define proc-win-si-flags-off (+ (* 4 proc-win-ptr-size) 28))
(define proc-win-si-res2-off
  (let ((raw (+ (* 4 proc-win-ptr-size) 36)))
    (* proc-win-ptr-size (quotient (+ raw (- proc-win-ptr-size 1)) proc-win-ptr-size))))
(define proc-win-si-stdin-off  (+ proc-win-si-res2-off proc-win-ptr-size))
(define proc-win-si-stdout-off (+ proc-win-si-res2-off (* 2 proc-win-ptr-size)))
(define proc-win-si-stderr-off (+ proc-win-si-res2-off (* 3 proc-win-ptr-size)))
(define proc-win-si-size       (+ proc-win-si-res2-off (* 4 proc-win-ptr-size)))
(define proc-win-pi-size (+ (* 2 proc-win-ptr-size) 8))
;; STARTUPINFOEXW: the STARTUPINFOW, then the attribute list pointer.
(define proc-win-six-list-off proc-win-si-size)
(define proc-win-six-size (+ proc-win-si-size proc-win-ptr-size))

;; The handles a child inherits, named one by one. bInheritHandles alone passes
;; EVERY inheritable handle in the process, and Chez opens its own files
;; inheritable (the CRT's _wopen without _O_NOINHERIT): every child jolt started
;; held a copy of whatever file jolt had open. A file stays undeletable on
;; Windows while any process holds it, so the AOT worker could never remove the
;; manifest its parent had open when it was spawned (it held that handle
;; itself), and any program that spawned with a file open lost the ability to
;; delete or rename it until the child exited. PROC_THREAD_ATTRIBUTE_HANDLE_LIST
;; restricts inheritance to the three standard handles the child is given.
(define-win32-proc proc-win-init-attr-list
  "kernel32.dll" "InitializeProcThreadAttributeList" (void* unsigned-32 unsigned-32 void*) int)
(define-win32-proc proc-win-update-attr
  "kernel32.dll" "UpdateProcThreadAttribute"
  (void* unsigned-32 uptr void* uptr void* void*) int)
(define-win32-proc proc-win-delete-attr-list
  "kernel32.dll" "DeleteProcThreadAttributeList" (void*) void)
(define proc-win-PROC-THREAD-ATTRIBUTE-HANDLE-LIST #x20002)
(define proc-win-EXTENDED-STARTUPINFO-PRESENT #x00080000)
;; An initialised attribute list naming HANDLES (distinct), plus the memory to
;; free: -> (list attr-list handle-array), or #f where the host has no such
;; list (the caller then inherits as before).
(define (proc-win-handle-list handles)
  (let ((init (proc-win-init-attr-list)) (upd (proc-win-update-attr)))
    (and init upd (pair? handles)
         (let ((szp (sa-foreign-alloc 8)))
           (sa-foreign-set! 'uptr szp 0 0)
           (init 0 1 0 szp)              ; asks the size; fails by design
           (let* ((sz (sa-foreign-ref 'uptr szp 0))
                  (lst (and (> sz 0) (sa-foreign-alloc sz))))
             (if (not (and lst (not (= 0 (init lst 1 0 szp)))))
                 (begin (sa-foreign-free szp) (when lst (sa-foreign-free lst)) #f)
                 (let* ((n (length handles))
                        (arr (sa-foreign-alloc (* n proc-win-ptr-size))))
                   (let loop ((hs handles) (i 0))
                     (unless (null? hs)
                       (sa-foreign-set! 'void* arr (* i proc-win-ptr-size) (car hs))
                       (loop (cdr hs) (+ i 1))))
                   (sa-foreign-free szp)
                   (if (= 0 (upd lst 0 proc-win-PROC-THREAD-ATTRIBUTE-HANDLE-LIST
                                 arr (* n proc-win-ptr-size) 0 0))
                       (begin ((proc-win-delete-attr-list) lst)
                              (sa-foreign-free lst) (sa-foreign-free arr) #f)
                       (list lst arr)))))))))

;; --- the command line --------------------------------------------------------
;; CreateProcessW takes ONE string, so the argv list has to be flattened into the
;; spelling msvcrt's startup code splits back apart. The JDK's rules, from
;; ProcessImpl.createCommandLine in VERIFICATION_LEGACY — the mode a plain
;; ProcessBuilder.start() takes there (no SecurityManager, and
;; jdk.lang.Process.allowAmbiguousCommands defaulting to true).
;;
;; All pure, and pinned from the Linux runner in test/chez/win-platform-test.ss:
;; the string is the whole of the bug, and it is the half a POSIX host can check.

;; The argument without its outermost quotes, if it has a matched pair.
(define (proc-win-unquote s)
  (let ((n (string-length s)))
    (if (and (>= n 2) (char=? (string-ref s 0) #\") (char=? (string-ref s (- n 1)) #\"))
        (substring s 1 (- n 1))
        s)))

;; How many backslashes run backwards from just before index START. msvcrt reads
;; \" as a literal quote, so a run of them immediately before a closing quote
;; would escape it; doubling the run leaves the quote closing and the
;; backslashes literal. This is why "C:\dir\" cannot be quoted naively.
(define (proc-win-count-leading-backslash s start)
  (let loop ((j (- start 1)) (k 0))
    (if (and (>= j 0) (char=? (string-ref s j) #\\))
        (loop (- j 1) (+ k 1))
        k)))

(define (proc-win-has-space-or-tab? s)
  (let loop ((i 0))
    (cond ((= i (string-length s)) #f)
          ((or (char=? (string-ref s i) #\space) (char=? (string-ref s i) #\tab)) #t)
          (else (loop (+ i 1))))))

;; LEGACY's escape set is exactly {space, tab}: an empty argument must be quoted
;; (or it vanishes), an argument the caller ALREADY quoted is passed through
;; untouched, and everything else is quoted only when whitespace would otherwise
;; split it. Nothing else is escaped — <, >, & and | are the command PROCESSOR's
;; metacharacters, and no command processor is involved here.
(define (proc-win-needs-escaping? s)
  (or (= 0 (string-length s))
      (and (string=? (proc-win-unquote s) s)
           (proc-win-has-space-or-tab? s))))

;; An argument in quotes, with its trailing backslash run doubled.
(define (proc-win-quote-arg s)
  (string-append "\"" s
                 (make-string (proc-win-count-leading-backslash s (string-length s)) #\\)
                 "\""))

;; The PROGRAM is quoted without that doubling — quoteString in the JDK — because
;; it is not an argument being escaped for msvcrt but a path being kept in one
;; piece for CreateProcessW's own parse.
(define (proc-win-quote-program s)
  (string-append "\"" s "\""))

;; `new File(cmd[0]).getPath()` is the JDK's first move, and on Windows that
;; rewrites "/" to "\". jolt renders paths with "/" everywhere else and Win32
;; accepts either, but this string is not read by jolt — it is parsed by
;; CreateProcessW and then, for a .bat or .cmd target, by cmd.exe, which is far
;; happier with backslashes. So the program takes the native spelling here and
;; only here. A bare name ("curl") has no separator and is unchanged.
(define (proc-win-program-spelling s)
  (list->string (map (lambda (c) (if (char=? c #\/) #\\ c)) (string->list s))))

(define (proc-win-command-line cmd)
  (let* ((argv (map (lambda (x) (jolt-str-piece x)) cmd))
         (exe  (proc-win-program-spelling (car argv)))
         (head (if (proc-win-needs-escaping? exe) (proc-win-quote-program exe) exe)))
    (let loop ((rest (cdr argv)) (acc head))
      (if (null? rest)
          acc
          (loop (cdr rest)
                (string-append acc " "
                               (if (proc-win-needs-escaping? (car rest))
                                   (proc-win-quote-arg (car rest))
                                   (car rest))))))))

;; --- the environment block ---------------------------------------------------
;; CreateProcessW takes "K=V\0K=V\0…\0" — sorted case-insensitively by NAME,
;; which Windows requires and ProcessEnvironment.toEnvironmentBlock produces, and
;; carrying SystemRoot, which some MSVCRT versions refuse to start without.
;;
;; This is what replaces `env -i K=V …`: there is no env program on Windows and
;; nothing to exec it with, and the block is exact — the child gets these
;; variables and no others, which is the semantics the sh prefix was reaching for.
;; ROOT is the parent's SystemRoot (or #f), passed in rather than read here so
;; the block is a pure function of its arguments.
;;
;; The order is ProcessEnvironment.NameComparator's, not a lower-cased string<?:
;; Windows canonicalizes names to UPPER case, so a character that sits between
;; the two cases — `_ [ \ ] ^` — sorts after Z, not before a (_JAVA_OPTIONS goes
;; last). Per character and only where the two differ, as the JDK compares.
(define (proc-win-name-compare a b)
  (let ((n1 (string-length a)) (n2 (string-length b)))
    (let loop ((i 0))
      (if (= i (min n1 n2))
          (- n1 n2)
          (let ((c1 (string-ref a i)) (c2 (string-ref b i)))
            (if (char=? c1 c2)
                (loop (+ i 1))
                (let ((u1 (char->integer (char-upcase c1)))
                      (u2 (char->integer (char-upcase c2))))
                  (if (= u1 u2) (loop (+ i 1)) (- u1 u2)))))))))
(define (proc-win-name<? a b) (< (proc-win-name-compare a b) 0))

(define (proc-win-env-entries pairs root)
  (let* ((sorted (list-sort (lambda (x y) (proc-win-name<? (car x) (car y))) pairs))
         (has-root? (let loop ((ps sorted))
                      (cond ((null? ps) #f)
                            ((= 0 (proc-win-name-compare (caar ps) "SystemRoot")) #t)
                            (else (loop (cdr ps))))))
         (all (if (and (not has-root?) root (> (string-length root) 0))
                  (list-sort (lambda (x y) (proc-win-name<? (car x) (car y)))
                             (cons (cons "SystemRoot" root) sorted))
                  sorted)))
    (if (null? all)
        ;; an empty environment is still a block, not a null pointer: one NUL
        ;; here plus the terminator the marshalling appends
        (string #\nul)
        (apply string-append
               (map (lambda (p) (string-append (car p) "=" (cdr p) (string #\nul))) all)))))

;; --- pipes and redirect handles ----------------------------------------------
;; CreatePipe with NULL security attributes makes BOTH ends non-inheritable; the
;; child's end is then marked inheritable by hand. Doing it the other way round —
;; an inheritable lpPipeAttributes — hands the child a duplicate of jolt's own end
;; too, and a read on that pipe never sees EOF because a writer is still open in
;; the child. ProcessImpl_md.c's initHolder is this, and the comment there says
;; the same thing.
;; -> (cons read-handle write-handle), or #f.
(define (proc-win-pipe)
  (let ((rp (sa-foreign-alloc proc-win-ptr-size))
        (wp (sa-foreign-alloc proc-win-ptr-size)))
    (let ((ok ((proc-win-create-pipe) rp wp 0 0)))
      (let ((r (sa-foreign-ref 'void* rp 0))
            (w (sa-foreign-ref 'void* wp 0)))
        (sa-foreign-free rp) (sa-foreign-free wp)
        (and (not (= ok 0)) (cons r w))))))

(define (proc-win-make-inheritable! h)
  ((proc-win-set-handle-info) h proc-win-HANDLE-FLAG-INHERIT proc-win-HANDLE-FLAG-INHERIT))
(define (proc-win-make-private! h)
  ((proc-win-set-handle-info) h proc-win-HANDLE-FLAG-INHERIT 0))

;; The child's end of a file/discard redirect, opened inheritable. Returns a
;; handle or #f; #f is a failure the caller reports as an IOException rather than
;; silently giving the child jolt's own descriptor.
(define (proc-win-open-redirect kind file)
  (let ((open (proc-win-create-file)))
    (and open
         ;; FILE_SHARE_DELETE as well, as a POSIX descriptor never stops an
         ;; unlink: a child may remove the file it holds open as its stdout
         (let* ((share (bitwise-ior proc-win-FILE-SHARE-READ proc-win-FILE-SHARE-WRITE
                                    proc-win-FILE-SHARE-DELETE))
                (h (case kind
                     ((write)
                      (win32-with-path-wstr file
                        (lambda (w) (open w proc-win-GENERIC-WRITE share 0
                                          proc-win-CREATE-ALWAYS proc-win-FILE-ATTRIBUTE-NORMAL 0))))
                     ((append)
                      ;; FILE_APPEND_DATA without FILE_WRITE_DATA is what makes every
                      ;; write land at the end atomically, which is what ">>" means.
                      (win32-with-path-wstr file
                        (lambda (w) (open w (bitwise-ior proc-win-FILE-APPEND-DATA proc-win-SYNCHRONIZE)
                                          share 0 proc-win-OPEN-ALWAYS
                                          proc-win-FILE-ATTRIBUTE-NORMAL 0))))
                     ((read)
                      (win32-with-path-wstr file
                        (lambda (w) (open w proc-win-GENERIC-READ share 0
                                          proc-win-OPEN-EXISTING proc-win-FILE-ATTRIBUTE-NORMAL 0))))
                     ;; NUL is the Windows /dev/null, and it is a device name
                     ;; rather than a path — OPEN_EXISTING, no directory involved.
                     ((discard)
                      (win32-with-wstr "NUL"
                        (lambda (w) (open w proc-win-GENERIC-WRITE share 0
                                          proc-win-OPEN-EXISTING proc-win-FILE-ATTRIBUTE-NORMAL 0))))
                     (else #f))))
           (and h (proc-win-handle-ok? h)
                (begin (proc-win-make-inheritable! h) h))))))

;; --- handle-backed ports -----------------------------------------------------
;; The POSIX side wraps a descriptor with read(2)/write(2); here the same two
;; ports sit on ReadFile/WriteFile over the HANDLE. Going through msvcrt's
;; _open_osfhandle to reuse the fd ports instead would tie jolt's pipes to
;; whichever C runtime happened to answer, which is a class of Windows bug worth
;; not having.
;;
;; They share the descriptor ports' lifetime: a ReadFile parked on an idle pipe
;; is writing into the port's buffer when another thread closes the port (the
;; way a caller unblocks readers of a child that keeps its pipes open), so the
;; buffer and the HANDLE are released by whichever of the close and the last
;; operation out comes second, never under a call still using them. A synchronous
;; ReadFile is not cancelled by closing its HANDLE, on the JVM either: the read
;; parked at the close returns when the pipe next delivers, and answers EOF.
;;
;; The lifetime for HANDLE H, and the 4-byte count its ReadFile/WriteFile reports
;; into, which it also owns.
(define (proc-win-life h)
  (let ((buf (sa-foreign-alloc proc-fd-buf-size))
        (count (sa-foreign-alloc 4)))
    (values (make-proc-fd-life h buf (make-mutex) 0 #f #f #f #f
                               (lambda ()
                                 (sa-foreign-free buf)
                                 (sa-foreign-free count)
                                 ((proc-win-close-handle) h))
                               (lambda () #f)
                               (lambda () #f))
            count)))
(define (proc-win-input-port h)
  (let*-values (((l nread) (proc-win-life h))
                ((buf) (proc-fd-life-buf l))
                ((scratch) (proc-scratch-copier)))
    (proc-fd-register-input!
      (make-custom-binary-input-port
        (string-append "process-handle-" (number->string h))
        (lambda (bv start n)
          (proc-fd-op l (lambda () 0)
            (lambda ()
              (let ((want (min n proc-fd-buf-size)))
                (let ((ok ((proc-win-read-file) h buf want nread 0)))
                  ;; A pipe whose write ends have all closed fails the read with
                  ;; ERROR_BROKEN_PIPE rather than returning zero bytes — that IS
                  ;; the EOF, and reporting it as an error would turn every normal
                  ;; child exit into one. A zero-byte success is EOF too. A read
                  ;; that was in flight when the port closed answers EOF as well.
                  (if (or (= ok 0) (proc-fd-shut-now? l))
                      0
                      (let ((got (sa-foreign-ref 'unsigned-32 nread 0)))
                        (proc-buf->bv! buf bv start got scratch)
                        got)))))))
        #f #f
        (lambda () (proc-fd-shut! l)))
      l
      (lambda () (proc-win-waiting h)))))
;; The bytes waiting in the pipe H, or #f for a HANDLE that is no pipe.
(define (proc-win-waiting h)
  (let ((peek (proc-win-peek-named-pipe)))
    (and peek
         (let* ((out (sa-foreign-alloc 4))
                (n (and (not (= 0 (peek h 0 0 0 out 0))) (sa-foreign-ref 'unsigned-32 out 0))))
           (sa-foreign-free out)
           n))))

(define (proc-win-output-port h)
  (let*-values (((l nwrote) (proc-win-life h))
                ((buf) (proc-fd-life-buf l))
                ((scratch) (proc-scratch-copier)))
    (proc-fd-register!
      (make-custom-binary-output-port
        (string-append "process-handle-" (number->string h))
        (lambda (bv start n)
          (proc-fd-op l proc-shut-write
            (lambda ()
              (let ((want (min n proc-fd-buf-size)))
                (proc-bv->buf! buf bv start want scratch)
                (let ((ok ((proc-win-write-file) h buf want nwrote 0)))
                  (if (= ok 0)
                      (io-throw "The pipe is being closed")
                      (sa-foreign-ref 'unsigned-32 nwrote 0)))))))
        #f #f
        (lambda () (proc-fd-shut! l)))
      l)))

;; --- reaping through the process handle --------------------------------------
;; There is no waitpid here. WaitForSingleObject(h, 0) decides whether the child
;; has exited and GetExitCodeProcess then gives the code. Asking
;; GetExitCodeProcess alone cannot do it: it answers STILL_ACTIVE (259) for a
;; running child and 259 for one that exited with 259, and the two are
;; indistinguishable — the handle wait is what tells them apart.
;;
;; Answers in proc-waitpid-once's convention so every caller above is unchanged:
;; (values rc decoded-or-#f errno), rc = the pid on reap, 0 while running.
(define (proc-win-status-once h pid)
  (if (not (proc-win-wait-single))
      (values -1 #f proc-ECHILD)
      (let ((w ((proc-win-wait-single) h 0)))
        (if (not (= w proc-win-WAIT-OBJECT-0))
            (values 0 #f 0)
            (let ((codep (sa-foreign-alloc 4)))
              (let ((ok ((proc-win-get-exit-code) h codep)))
                ;; signed, as Process.exitValue answers it: exit(-1) is -1 and an
                ;; access violation -1073741819, not 4294967295 / 3221225477
                (let ((code (sa-foreign-ref 'integer-32 codep 0)))
                  (sa-foreign-free codep)
                  (if (= ok 0)
                      (values -1 #f proc-ECHILD)
                      ;; The exit code is already what Process.exitValue answers on
                      ;; Windows — there is no wait-status encoding to decode, and
                      ;; no 128+signal convention, because nothing here is signalled.
                      (values pid code 0)))))))))

;; destroy / destroyForcibly. Windows has one answer for both: TerminateProcess,
;; which cannot be caught — which is why ProcessHandle.supportsNormalTermination
;; is false there, as it already is here. Exit code 1 matches the JDK's.
(define (proc-win-terminate! h)
  (let ((t (proc-win-terminate)))
    (and t (not (= 0 (t h 1))))))

;; ProcessHandle's pid-only surface, which has no handle to work from: open one
;; for the query and close it again. A pid that cannot be opened at all is gone.
(define (proc-win-with-pid-handle pid access proc)
  (let ((open (proc-win-open-process)))
    (and open
         (let ((h (open access 0 pid)))
           (and (proc-win-handle-ok? h)
                (let ((r (proc (list h))))
                  ((proc-win-close-handle) h)
                  r))))))

(define (proc-win-pid-alive? pid)
  (let ((w (proc-win-wait-single)))
    (and w
         (let ((r (proc-win-with-pid-handle
                   pid (bitwise-ior proc-win-PROCESS-QUERY-LIMITED-INFORMATION
                                    proc-win-SYNCHRONIZE-ACCESS)
                   (lambda (hs) (not (= (w (car hs) 0) proc-win-WAIT-OBJECT-0))))))
           (and r #t)))))

(define (proc-win-pid-terminate! pid)
  (let ((t (proc-win-terminate)))
    (and t
         (proc-win-with-pid-handle
          pid proc-win-PROCESS-TERMINATE
          (lambda (hs) (not (= 0 (t (car hs) 1)))))
         #t)))

;; --- the spawn ---------------------------------------------------------------
;; Returns (values child-stdin-port child-stdout-port child-stderr-port pid handle),
;; each port #f where the stream was inherited rather than piped — the same shape
;; proc-spawn-fd-level answers with, plus the handle the reaping needs.
;; ENV-PAIRS are the builder's own environment's, or #f for this process's.
(define (proc-win-spawn st env-pairs)
  (let* ((cmdline (proc-win-command-line (proc-pb-cmd st)))
         (dir     (proc-effective-dir (proc-pb-dir st)))
         (rin     (proc-pb-redir-in st))
         (rout    (proc-pb-redir-out st))
         (rerr    (proc-pb-redir-err st))
         (merge?  (proc-pb-merge-err? st))
         (inherit? (lambda (r) (and (proc-redirect? r) (eq? (proc-redirect-kind r) 'inherit))))
         (redir-kind (lambda (r) (and (proc-redirect? r) (proc-redirect-kind r))))
         ;; everything to free or close on the way out, whichever way it goes
         (to-free '())
         (child-handles '())
         (our-handles '())
         (restore '()))
    (define (keep-free! p) (set! to-free (cons p to-free)) p)
    ;; bInheritHandles is all-or-nothing: CreateProcess passes EVERY inheritable
    ;; handle in the process, so one left marked is one the next child gets too
    ;; ("greedy grandchild", KB 315939). jolt's own standard handles are the ones
    ;; that can arrive already marked, from whatever launched jolt, so their flag
    ;; is saved and put back around the call — restoreIOEHandleState in
    ;; ProcessImpl_md.c. The pipe ends need no entry: jolt's end is explicitly
    ;; made private and the child's is closed here the moment CreateProcess returns.
    (define (keep-restore! h)
      (let ((g (proc-win-get-handle-info)))
        (when g
          (let ((p (sa-foreign-alloc 4)))
            (let ((ok (g h p)))
              (set! restore (cons (cons h (if (= ok 0) 0 (sa-foreign-ref 'unsigned-32 p 0))) restore))
              (sa-foreign-free p))))))
    (define (restore-flags!)
      (for-each (lambda (e)
                  ((proc-win-set-handle-info) (car e) proc-win-HANDLE-FLAG-INHERIT
                   (bitwise-and (cdr e) proc-win-HANDLE-FLAG-INHERIT)))
                restore)
      (set! restore '()))
    ;; Save and CLEAR the inherit flag on all three of jolt's own standard
    ;; handles before anything else, whether or not this spawn inherits any of
    ;; them: whatever launched jolt may have left them marked, and one marked
    ;; handle goes to every child from then on. prepareIOEHandleState in
    ;; ProcessImpl_md.c, and the "greedy grandchild" its comment names.
    (define (prepare-std-handles!)
      (let ((g (proc-win-get-std-handle)))
        (when g
          (for-each (lambda (which)
                      (let ((h (g which)))
                        (when (proc-win-handle-ok? h)
                          (keep-restore! h)
                          (proc-win-make-private! h))))
                    (list proc-win-STD-INPUT-HANDLE
                          proc-win-STD-OUTPUT-HANDLE
                          proc-win-STD-ERROR-HANDLE)))))
    (define (keep-child! h) (set! child-handles (cons h child-handles)) h)
    (define (cleanup-child!)
      (for-each (lambda (h) ((proc-win-close-handle) h)) child-handles)
      (set! child-handles '()))
    (define (cleanup-ours!)
      (for-each (lambda (h) ((proc-win-close-handle) h)) our-handles)
      (set! our-handles '()))
    (define (free-all!) (for-each sa-foreign-free to-free) (set! to-free '()))
    (define (fail! msg)
      (cleanup-child!) (cleanup-ours!) (restore-flags!) (free-all!)
      (throw-jvm (quote java.io.IOException) msg))
    ;; One stream's child-side handle plus the port jolt keeps, if any.
    ;; `which` is 'in for the stream the child READS.
    (define (stream which redir)
      (cond
        ;; INHERIT: the child gets jolt's real handle, marked inheritable for the
        ;; duration. True inheritance, as on the POSIX side — no pump thread, and
        ;; isatty holds in the child.
        ((inherit? redir)
         (let ((h ((proc-win-get-std-handle)
                   (case which
                     ((in) proc-win-STD-INPUT-HANDLE)
                     ((out) proc-win-STD-OUTPUT-HANDLE)
                     (else proc-win-STD-ERROR-HANDLE)))))
           (unless (proc-win-handle-ok? h) (fail! "ProcessBuilder: no standard handle to inherit"))
           ;; already saved and cleared by prepare-std-handles! below; put the
           ;; flag back up for the one stream that is actually being inherited
           (proc-win-make-inheritable! h)
           (cons h #f)))
        ((memq (redir-kind redir) '(write append read discard))
         (let ((h (proc-win-open-redirect (redir-kind redir) (proc-redirect-file redir))))
           (unless h
             (fail! (string-append "ProcessBuilder: cannot open redirect target "
                                   (if (proc-redirect-file redir)
                                       (jolt-str-piece (proc-redirect-file redir))
                                       "NUL"))))
           (keep-child! h)
           (cons h #f)))
        (else
         (let ((p (proc-win-pipe)))
           (unless p (fail! "ProcessBuilder: CreatePipe failed"))
           ;; the child writes (out/err) or reads (in); jolt keeps the other end
           (let* ((child-end (if (eq? which 'in) (car p) (cdr p)))
                  (our-end   (if (eq? which 'in) (cdr p) (car p))))
             (proc-win-make-inheritable! child-end)
             (proc-win-make-private! our-end)
             (keep-child! child-end)
             (set! our-handles (cons our-end our-handles))
             (cons child-end our-end))))))
    (prepare-std-handles!)
    (let* ((sin  (stream 'in  rin))
           (sout (stream 'out rout))
           (serr (if merge? (cons (car sout) #f) (stream 'err rerr)))
           (hlist (proc-win-handle-list
                   (let loop ((hs (list (car sin) (car sout) (car serr))) (acc '()))
                     (cond ((null? hs) (reverse acc))
                           ((memv (car hs) acc) (loop (cdr hs) acc))
                           (else (loop (cdr hs) (cons (car hs) acc)))))))
           (si-size (if hlist proc-win-six-size proc-win-si-size))
           (si (keep-free! (sa-foreign-alloc si-size)))
           (pi (keep-free! (sa-foreign-alloc proc-win-pi-size)))
           (wcmd (keep-free! (win32-wstr cmdline)))
           (wdir (and dir (keep-free! (win32-wstr dir))))
           (wenv (and env-pairs
                      (keep-free! (win32-wstr (proc-win-env-entries env-pairs (getenv "SystemRoot"))))))
           ;; CREATE_NO_WINDOW would hide a console the child was meant to share,
           ;; so it is dropped exactly when a standard handle is being inherited
           ;; and this process has a console — ProcessImpl_md.c's own test.
           (console? (let ((g (proc-win-get-console-window)))
                       (and g (proc-win-handle-ok? (g)))))
           (flags (bitwise-ior
                   proc-win-CREATE-UNICODE-ENVIRONMENT
                   (if hlist proc-win-EXTENDED-STARTUPINFO-PRESENT 0)
                   (if (and console? (or (inherit? rin) (inherit? rout) (inherit? rerr)))
                       0
                       proc-win-CREATE-NO-WINDOW))))
      (let loop ((i 0)) (when (< i si-size)
                          (sa-foreign-set! 'unsigned-8 si i 0) (loop (+ i 1))))
      (let loop ((i 0)) (when (< i proc-win-pi-size)
                          (sa-foreign-set! 'unsigned-8 pi i 0) (loop (+ i 1))))
      (sa-foreign-set! 'unsigned-32 si 0 si-size)                      ; cb
      (when hlist (sa-foreign-set! 'void* si proc-win-six-list-off (car hlist)))
      (sa-foreign-set! 'unsigned-32 si proc-win-si-flags-off proc-win-STARTF-USESTDHANDLES)
      (sa-foreign-set! 'void* si proc-win-si-stdin-off  (car sin))
      (sa-foreign-set! 'void* si proc-win-si-stdout-off (car sout))
      (sa-foreign-set! 'void* si proc-win-si-stderr-off (car serr))
      (let ((ok ((proc-win-create-process)
                 0            ; lpApplicationName — NULL, so the command line names it
                 wcmd         ; lpCommandLine
                 0 0          ; process / thread security attributes
                 1            ; bInheritHandles — the marked ones, and only those
                 flags
                 (or wenv 0)  ; NULL inherits jolt's own environment
                 (or wdir 0)
                 si pi)))
        (when hlist
          ((proc-win-delete-attr-list) (car hlist))
          (sa-foreign-free (car hlist))
          (sa-foreign-free (cadr hlist)))
        (when (= ok 0)
          (let ((e (let ((g (proc-win-last-error))) (if g (g) 0))))
            (fail! (string-append (proc-cannot-run-what st)
                                  ": CreateProcess error=" (number->string e)))))
        ;; The child owns its ends now; keeping them open here is what stops a
        ;; read ever seeing EOF.
        (cleanup-child!)
        (restore-flags!)
        (let ((hproc (sa-foreign-ref 'void* pi 0))
              (hthread (sa-foreign-ref 'void* pi proc-win-ptr-size))
              (pid (sa-foreign-ref 'unsigned-32 pi (* 2 proc-win-ptr-size))))
          ((proc-win-close-handle) hthread)     ; never used; the JDK drops it too
          (free-all!)
          (values (and (cdr sin)  (proc-win-output-port (cdr sin)))
                  (and (cdr sout) (proc-win-input-port  (cdr sout)))
                  (and (cdr serr) (proc-win-input-port  (cdr serr)))
                  pid
                  hproc))))))

;; What the JDK refuses before it makes a child: a nil or a NUL in the command, an
;; empty one, a program that is missing or may not be executed, and a start
;; directory that is none, as chdir fails the JDK's child before its exec. Asked
;; here rather than left to the spawn, so that the shell some spawns go through
;; (which would only fail inside the child) and every platform answer the same way.
(define (proc-check-start! self)
  (define (refuse kind)
    (throw-jvm (quote java.io.IOException)
      (string-append (proc-cannot-run-what self) ": " (proc-bad-start-cause kind))))
  (let ((cmd (proc-pb-cmd self)) (dir (proc-effective-dir (proc-pb-dir self))))
    (when (exists (lambda (arg) (jolt-nil? arg)) cmd) (throw-jvm 'NullPointerException jolt-nil))
    (when (null? cmd)
      (throw-jvm 'ArrayIndexOutOfBoundsException "Index 0 out of bounds for length 0"))
    (when (exists (lambda (arg) (string-has-char? arg #\nul)) cmd)
      (throw-jvm (quote java.io.IOException) "invalid null character in command"))
    (case (proc-program-state (car cmd) dir)
      ((missing) (refuse 'no-program))
      ((barred) (refuse 'no-access)))
    (when (proc-pb-dir self)
      (cond ((not (file-exists? dir)) (refuse 'no-dir))
            ((not (file-directory? dir)) (refuse 'not-dir))))))

;; A builder's Process over the parent's ends of the child's pipes, #f for a stream
;; that was redirected or inherited. HANDLE is the Windows process handle.
(define (proc-new-process self in out err pid out-class in-class . handle)
  (let ((stdin (or in (proc-null-output-port)))
        (stdout (or out (proc-null-input-port)))
        (stderr (or err (proc-null-input-port))))
    (make-jhost "process"
      (apply vector
        (proc-out-stream stdin in out-class)
        (proc-in-stream stdout out in-class)
        (proc-in-stream stderr err in-class)
        pid (box #f) (proc-pb-cmd self) (make-mutex) stdout stdin (box '()) (box #f)
        handle))))
(define (proc-inherits? redir) (and (proc-redirect? redir) (eq? (proc-redirect-kind redir) 'inherit)))

;; posix_spawn drives EVERY spawn where the FFI surface exists, not only the ones
;; with an INHERIT stream. Chez's fork leaves SIGINT set to SIG_IGN in the child,
;; which no amount of care on this side can undo (it happens between its fork and
;; its exec), and a child that cannot be interrupted by ^C is not what
;; ProcessBuilder hands you anywhere else (jolt-a4hs); through posix_spawn a
;; child's dispositions match a plain shell's exactly. The fork path stays as the
;; fallback for machine types without the FFI.
(define (proc-pb-start self)
  (proc-check-start! self)
  (proc-ensure-reapable!)
  ;; An INHERITED stream means the child writes jolt's real descriptors, so
  ;; anything jolt has buffered must land first to keep its order.
  (when (or (proc-inherits? (proc-pb-redir-out self)) (proc-inherits? (proc-pb-redir-err self)))
    (guard (e (#t #f)) (flush-output-port (current-output-port)))
    (guard (e (#t #f)) (flush-output-port (current-error-port))))
  (cond (proc-win? (proc-start-windows self))
        (proc-spawn-fd-ok? (proc-start-posix self))
        (else (proc-start-forked self))))
;; Each of the three is a hold (rt.ss jolt-held) from its first descriptor to the
;; Process the reaper knows: a kill or an interrupt that landed in between would
;; leave the pipes open and the child a zombie.
;;
;; A start that finds no descriptor left is made once more after a collection,
;; which hands back those of the children nobody can reach any more.
(define (proc-start-posix self)
  (let ((spec (proc-spawn-spec self))
        (inherited (append (if (proc-inherits? (proc-pb-redir-in self)) '(0) '())
                           (if (proc-inherits? (proc-pb-redir-out self)) '(1) '())
                           (if (proc-inherits? (proc-pb-redir-err self)) '(2) '()))))
    (define (start)
      (proc-fd-collect-released!)
      (jolt-held
        (let-values (((in out err pid) (proc-spawn-fd-level spec inherited)))
          (proc-reaper-add!
            (proc-new-process self in out err pid proc-pipe-out-class proc-pipe-in-class)))))
    (guard (e (#t (if (proc-spec-no-fds? spec)
                      (begin (jolt-collect-full!) (start))
                      (raise e))))
      (start))))
;; Windows: CreateProcessW, no shell in sight (jolt-lang/jolt#1108).
(define (proc-start-windows self)
  (unless (proc-win-spawn-ok?)
    ;; The old behaviour here was Chez's open-process-ports handed a
    ;; /bin/sh command string, which cmd.exe answered with exit 0, empty
    ;; stdout and a complaint on stderr — so a caller that only checked the
    ;; status saw a successful spawn that never ran. Refuse loudly instead;
    ;; there is no correct string to fall back to.
    (throw-jvm (quote java.io.IOException)
      "ProcessBuilder: no Windows spawn path — kernel32 CreateProcessW/CreatePipe unavailable"))
  (proc-fd-collect-released!)
  (jolt-held
    (define env-pairs (let ((em (proc-pb-env self))) (and em (proc-env-map-pairs em))))
    (call-with-values
      ;; Serialised for the same reason the posix_spawn path is, and a
      ;; sharper one: CreateProcess with bInheritHandles inherits EVERY
      ;; inheritable handle in the process, so two spawns overlapping would
      ;; each hand the other's pipe ends to their child — and a read whose
      ;; write end is still open in some unrelated child never sees EOF
      ;; (KB 315939, the race the JDK holds a lock for).
      (lambda () (jolt-with-mutex proc-spawn-fd-mutex (proc-win-spawn self env-pairs)))
      (lambda (in out err pid handle)
        ;; No inherit latches: INHERIT here is real handle inheritance, so
        ;; there is no pump whose output waitFor has to join.
        (proc-reaper-add!
          (proc-new-process self in out err pid "java.io.BufferedOutputStream"
                            "java.io.BufferedInputStream" handle))))))
;; No posix_spawn: Chez forks, so the child inherits this thread's signal mask just
;; as it does there. The string it is handed is /bin/sh's.
(define (proc-start-forked self)
  (jolt-held
    (call-with-values
      (lambda () (jolt-with-empty-sigmask
                   (lambda () (sa-run-process (proc-build-shell-command self) #f))))
      (lambda (in out err pid)
        (let* ((p (proc-new-process self in out err pid proc-pipe-out-class proc-pipe-in-class))
               (latch! (lambda (pump)
                         (let ((latches (proc-p-inherit-latches p)))
                           (set-box! latches (cons pump (unbox latches)))))))
          ;; INHERIT emulated: pump between the pipe and jolt's own stdio. The output
          ;; pumps are latched so waitFor can join them — INHERIT output must be
          ;; flushed before the process is reported finished.
          (when (proc-inherits? (proc-pb-redir-in self)) (proc-pump (current-input-port) in #t #f))
          (when (proc-inherits? (proc-pb-redir-out self)) (latch! (proc-pump out (current-output-port) #f #f)))
          (when (proc-inherits? (proc-pb-redir-err self)) (latch! (proc-pump err (current-error-port) #f #f)))
          (proc-reaper-add! p))))))

;; Block until the process exits, caching and returning the decoded status. Any
;; INHERIT output pumps are joined first, so all forwarded output has landed by
;; the time the exit status is returned (matching fd-level INHERIT).
;; EVERY branch here has to reach a decision. This loop runs while holding the
;; process mutex, so a branch that retries forever does not merely spin — it
;; deadlocks every other method on the process, silently and for as long as the
;; caller is willing to wait. That is what sat on a CI gate for 3h42m (jolt-pgbh):
;; a waitpid failing with ECHILD fell into the `else` retry, which could never
;; succeed. Only EINTR is retried, because only EINTR means "ask again".
;;
;; POLLS with WNOHANG rather than issuing a blocking waitpid, because a blocking
;; one can park in the KERNEL forever, where no amount of care in this loop
;; reaches it: when SIGCHLD is SIG_IGN, POSIX has wait block until EVERY child has
;; terminated before failing with ECHILD, and a child that became a zombie before
;; the disposition changed leaves it parked indefinitely. A program that sets
;; SIG_IGN itself, or inherits it, then called .waitFor and hung with the whole
;; process at 0% CPU — the same shape as jolt-pgbh, one level lower down.
;; proc-wait-timed already polls for exactly this reason; this is the last caller
;; that did not. Backs off 0.2ms -> 10ms so a short-lived child is still reaped
;; promptly while a long-lived one costs ~100 wakeups a second.
;; Every exit status is recorded here, under the process mutex: the box, and the
;; child's streams let go of.
(define (proc-record-exit! st code)
  (set-box! (proc-p-exit-box st) code)
  (proc-streams-at-exit! st #t)
  code)
;; A look at ST's status, under its mutex, that may record the exit. The poller hears
;; of the pipes that lets go of once the mutex is left.
(define-syntax proc-status-look
  (syntax-rules ()
    ((_ st e ...) (let ((r (jolt-with-mutex (proc-p-mutex st) e ...))) (proc-fd-settle!) r))))
(define proc-poll-step-max 10)                   ; 10ms
;; ONE reap attempt, under the mutex. -> the exit status, or #f meaning "ask again".
;; The mutex is what stops two callers reaping the same child at once, and one
;; attempt is all it has to cover: the exit-box is written under it and read under
;; it, so a caller that loses the race sees the winner's answer on its next pass.
(define (proc-reap-once st)
  (proc-status-look st
    (or (unbox (proc-p-exit-box st))
        (call-with-values (lambda () (proc-status-once st))
          (lambda (rc decoded err)
            (cond
              ((and decoded (= rc (proc-p-pid st)))
               (proc-record-exit! st decoded) decoded)
              ;; another caller reaped it between our check and our wait
              ((unbox (proc-p-exit-box st)))
              ;; still running (WNOHANG rc = 0), or merely interrupted: both mean
              ;; "ask again", which is #f here and a pause in the caller.
              ((or (= rc 0) (and (< rc 0) (= err proc-EINTR))) #f)
              ;; unwaitable (ECHILD) or waitpid unavailable — no number of retries
              ;; changes that.
              (else (let ((c (proc-lost-status st)))
                      (proc-record-exit! st c) c))))))))

;; THE PAUSE IS OUTSIDE THE MUTEX, and the loop is out here with it. This used to
;; hold proc-p-mutex across the entire poll, which is for as long as the child runs.
;; Two things were wrong with that and the second is the sharper: a counted lock held
;; for an unbounded time makes the whole CARRIER unpreemptible, because the scheduler
;; refuses to preempt a fiber while its carrier holds one — so a `.waitFor` from a go
;; block froze every fiber on that carrier for the life of the subprocess, out of
;; reach of even the preemption that is supposed to be the backstop. And the pause
;; itself slept the carrier, so a fiber could not have parked in there anyway
;; (jolt-x1no). Now the lock covers one waitpid attempt, and jolt-pause-ms parks a
;; fiber between attempts while a thread sleeps.
;;
;; The interrupt check is per ROUND rather than a registration, because this is a
;; poll and not a condition wait: there is no cv for .interrupt to poke, so the flag
;; is simply read (and cleared) each time round, which is the same
;; check-clear-throw jolt-cv-wait-interruptibly does at the top of its decide.
;; Process.waitFor throws InterruptedException on the JVM.
(define (proc-wait-blocking st)
  (let ((code
          (let loop ((step 1))                   ; 1ms
            (or (proc-reap-once st)
                (begin
                  (jolt-interrupt-poll-check! "Process.waitFor")
                  (jolt-pause-ms step)
                  (loop (min proc-poll-step-max (* step 2))))))))
    (for-each proc-latch-wait (unbox (proc-p-inherit-latches st)))
    code))

;; --- the reaper ----------------------------------------------------------------
;; The JDK reaps every child whether or not anyone waits; without this a child that
;; exited or was destroyed stayed a zombie until waitFor, and kept its pipes. The
;; thread only waitpids (under the process mutex), parks the status in proc-reaped,
;; which proc-status-once hands to the next caller, and lets go of the streams that
;; need no jolt code for it, so it is forked dormant: spawning a child does not make
;; the process multi-threaded.
;;
;; It waits on the kernel's word that a child exited, not on a clock: a kqueue
;; EVFILT_PROC/NOTE_EXIT per child on macOS, a pidfd in an epoll set on Linux. Each
;; is registered for one pid jolt started, so nothing here can see, let alone
;; reap, a child the program started some other way, and no signal disposition
;; changes (a SIGCHLD handler would cut short every sleep and poll in the process).
;; A server holding long-lived children then costs nothing while they run; a
;; WNOHANG poll on a clock costs 10 wakeups a second, each a waitpid per child.
;;
;; The clock is the fallback, for a child the kernel would not register (it had
;; already exited, or no fds were left) and a host with neither interface: Linux
;; before 5.3, an Android whose libc has no pidfd_open (its seccomp filter kills a
;; process for a syscall it does not list, so the raw syscall is not tried there).
;; It backs off from 1 ms to 100 ms and only runs while such a child is alive.
(define proc-reaper-mu (make-mutex))
(define proc-reaper-cv (make-condition))
(define proc-reaper-live '())                    ; (Process jhost . exit-queue token)
(define proc-reaped (make-weak-eq-hashtable))    ; Process jhost -> decoded status
(define proc-reaper-kicked? #f)
(define proc-reaper-thread #f)
(define proc-reaper-step-max 100)                ; ms

;; -- the exit queue: kqueue (macOS), pidfd + epoll (Linux) --
(define proc-c-kqueue (jolt-foreign-proc-safe "kqueue" '() 'int))
(define proc-c-kevent (jolt-foreign-proc-safe "kevent" '(int void* int void* int void*) 'int))
(define proc-c-kevent-wait (jolt-foreign-proc-blocking "kevent" '(int void* int void* int void*) 'int))
(define proc-c-epoll-create1 (jolt-foreign-proc-safe "epoll_create1" '(int) 'int))
(define proc-c-epoll-ctl (jolt-foreign-proc-safe "epoll_ctl" '(int int int void*) 'int))
(define proc-c-epoll-wait (jolt-foreign-proc-blocking "epoll_wait" '(int void* int int) 'int))
(define proc-c-eventfd (jolt-foreign-proc-safe "eventfd" '(unsigned-32 int) 'int))
(define proc-c-pidfd-open (jolt-foreign-proc-safe "pidfd_open" '(int unsigned-32) 'int))
;; syscall(2) is variadic past the number
(define proc-c-syscall (jolt-foreign-proc-safe (__varargs_after 1) "syscall" '(iptr iptr iptr) 'iptr))
(define proc-c-fd-write (jolt-foreign-proc-safe "write" '(int void* size_t) 'ssize_t))
(define proc-c-fd-read (jolt-foreign-proc-safe "read" '(int void* size_t) 'ssize_t))
(define proc-bionic? (and (jolt-foreign-proc-safe "__system_property_get" '(void* void*) 'int) #t))
(define proc-xq-kind #f)            ; 'kqueue | 'epoll | 'none once decided
(define proc-xq-fd -1)              ; the kqueue, or the epoll set
(define proc-xq-wake -1)            ; Linux: the eventfd a kick writes
(define proc-xq-buf #f)             ; the waiting thread's event buffer
(define proc-xq-nev 16)
(define proc-EVFILT-PROC -5)
(define proc-EVFILT-USER -10)
(define proc-EV-ADD #x1)
(define proc-EV-ONESHOT #x10)
(define proc-EV-CLEAR #x20)
(define proc-NOTE-EXIT #x80000000)
(define proc-NOTE-TRIGGER #x01000000)
(define proc-KEVENT-SIZE 32)        ; uptr ident @0, i16 filter @8, u16 flags @10, u32 fflags @12, iptr data @16, ptr udata @24
(define proc-EPOLL-CTL-ADD 1)
(define proc-EPOLL-CTL-DEL 2)
(define proc-EPOLLIN 1)
(define proc-O-CLOEXEC #x80000)     ; EPOLL_CLOEXEC = EFD_CLOEXEC = O_CLOEXEC on Linux
(define proc-EFD-NONBLOCK #x800)
(define proc-SYS-pidfd-open 434)    ; the same number on every Linux arch (5.3+)
;; struct epoll_event is packed on the x86 family only (see io_poller.clj): the
;; data sits at 4 there and at 8 elsewhere. 16 bytes covers either size.
(define (proc-epoll-data-off) (if (memq (sa-arch) '(x86-64 i386)) 4 8))

(define (proc-kevent-put! buf i ident filt flags fflags)
  (let ((o (* i proc-KEVENT-SIZE)))
    (sa-foreign-set! 'uptr buf o ident)
    (sa-foreign-set! 'integer-16 buf (+ o 8) filt)
    (sa-foreign-set! 'unsigned-16 buf (+ o 10) flags)
    (sa-foreign-set! 'unsigned-32 buf (+ o 12) fflags)
    (sa-foreign-set! 'iptr buf (+ o 16) 0)
    (sa-foreign-set! 'uptr buf (+ o 24) 0)))
;; One change to the kqueue. -> #t when the kernel took it.
(define (proc-kevent-change! ident filt flags fflags)
  (let ((ch (sa-foreign-alloc proc-KEVENT-SIZE)))
    (proc-kevent-put! ch 0 ident filt flags fflags)
    (let ((r (proc-c-kevent proc-xq-fd ch 1 0 0 0)))
      (sa-foreign-free ch)
      (>= r 0))))
(define (proc-epoll-change! op fd)
  (let ((ev (sa-foreign-alloc 16)))
    (sa-foreign-set! 'unsigned-32 ev 0 proc-EPOLLIN)
    (sa-foreign-set! 'unsigned-32 ev (proc-epoll-data-off) fd)
    (let ((r (proc-c-epoll-ctl proc-xq-fd op fd ev)))
      (sa-foreign-free ev)
      (>= r 0))))
(define (proc-pidfd-open pid)
  (cond (proc-c-pidfd-open (proc-c-pidfd-open pid 0))
        ((and proc-c-syscall (not proc-bionic?)) (proc-c-syscall proc-SYS-pidfd-open pid 0))
        (else -1)))

;; Decide the queue, once, under proc-reaper-mu. Linux has to prove pidfd works on
;; this kernel before it is relied on, so it opens one for its own pid.
(define (proc-xq-init!)
  (unless proc-xq-kind
    (set! proc-xq-kind
      (guard (e (#t 'none))
        (cond
          ((and (eq? (sa-os-family) 'macos) proc-c-kqueue proc-c-kevent proc-c-kevent-wait)
           (let ((kq (proc-c-kqueue)))
             (cond ((< kq 0) 'none)
                   (else
                    (set! proc-xq-fd kq)
                    (if (proc-kevent-change! 0 proc-EVFILT-USER (bitwise-ior proc-EV-ADD proc-EV-CLEAR) 0)
                        'kqueue
                        (begin (proc-c-close kq) (set! proc-xq-fd -1) 'none))))))
          ((and (eq? (sa-os-family) 'linux) proc-c-epoll-create1 proc-c-epoll-ctl
                proc-c-epoll-wait proc-c-eventfd proc-c-fd-read proc-c-fd-write proc-c-getpid
                (let ((fd (proc-pidfd-open (proc-c-getpid))))
                  (and (>= fd 0) (begin (proc-c-close fd) #t))))
           (let ((ep (proc-c-epoll-create1 proc-O-CLOEXEC)))
             (if (< ep 0)
                 'none
                 (let ((efd (proc-c-eventfd 0 (bitwise-ior proc-O-CLOEXEC proc-EFD-NONBLOCK))))
                   (set! proc-xq-fd ep)
                   (cond ((and (>= efd 0) (proc-epoll-change! proc-EPOLL-CTL-ADD efd))
                          (set! proc-xq-wake efd)
                          'epoll)
                         (else
                          (when (>= efd 0) (proc-c-close efd))
                          (proc-c-close ep) (set! proc-xq-fd -1)
                          'none))))))
          (else 'none))))
    (when (memq proc-xq-kind '(kqueue epoll))
      (set! proc-xq-buf (sa-foreign-alloc (* proc-xq-nev 16 2))))))
(define (proc-xq?) (memq proc-xq-kind '(kqueue epoll)))

;; Watch PID's exit. -> a token for proc-xq-forget!, or #f when the kernel would
;; not take it (the child is already gone, or no fd was free): the clock covers it.
(define (proc-xq-watch! pid)
  (guard (e (#t #f))
    (case proc-xq-kind
      ((kqueue)
       (and (proc-kevent-change! pid proc-EVFILT-PROC
                                 (bitwise-ior proc-EV-ADD proc-EV-ONESHOT) proc-NOTE-EXIT)
            #t))
      ((epoll)
       (let ((fd (proc-pidfd-open pid)))
         (cond ((< fd 0) #f)
               ((proc-epoll-change! proc-EPOLL-CTL-ADD fd) fd)
               (else (proc-c-close fd) #f))))
      (else #f))))
;; A NOTE_EXIT knote is one-shot and goes when the child does; a pidfd stays
;; readable after the reap, so it leaves the set, or the wait would spin.
(define (proc-xq-forget! token)
  (when (and (eq? proc-xq-kind 'epoll) (fixnum? token))
    (guard (e (#t #f))
      (proc-epoll-change! proc-EPOLL-CTL-DEL token)
      (proc-c-close token))))
(define (proc-xq-kick!)
  (guard (e (#t #f))
    (case proc-xq-kind
      ((kqueue) (proc-kevent-change! 0 proc-EVFILT-USER 0 proc-NOTE-TRIGGER))
      ((epoll)
       (let ((b (sa-foreign-alloc 8)))
         (sa-foreign-set! 'unsigned-64 b 0 1)
         (proc-c-fd-write proc-xq-wake b 8)
         (sa-foreign-free b))))))
;; Block until a watched child exits, a kick, or MS milliseconds (#f: no limit).
;; A kick drains here, so it wakes exactly one wait.
(define (proc-xq-wait! ms)
  (case proc-xq-kind
    ((kqueue)
     (if ms
         (let ((ts (sa-foreign-alloc 16)))
           (sa-foreign-set! 'iptr ts 0 (quotient ms 1000))
           (sa-foreign-set! 'iptr ts 8 (* 1000000 (remainder ms 1000)))
           (proc-c-kevent-wait proc-xq-fd 0 0 proc-xq-buf proc-xq-nev ts)
           (sa-foreign-free ts))
         (proc-c-kevent-wait proc-xq-fd 0 0 proc-xq-buf proc-xq-nev 0)))
    ((epoll)
     (proc-c-epoll-wait proc-xq-fd proc-xq-buf proc-xq-nev (or ms -1))
     (proc-c-fd-read proc-xq-wake proc-xq-buf 8))))

(define (proc-reaper-kick!)
  (jolt-with-mutex proc-reaper-mu
    (set! proc-reaper-kicked? #t)
    (if (proc-xq?) (proc-xq-kick!) (condition-signal proc-reaper-cv))))
;; The status the reaper took for ST, once: the caller records it and never asks
;; again. Called under ST's process mutex.
(define (proc-reaped-take! st)
  (jolt-with-mutex proc-reaper-mu
    (let ((c (hashtable-ref proc-reaped st #f)))
      (when c (hashtable-delete! proc-reaped st))
      c)))
;; POSIX children only. A Windows child leaves no zombie, and its handle is
;; closed by whoever reads its status (proc-status-once).
(define (proc-reaper-add! p)
  (when (and proc-waitpid (not (proc-p-win-handle p)))
    (let ((start? (jolt-with-mutex proc-reaper-mu
                    (proc-xq-init!)
                    (let ((token (proc-xq-watch! (proc-p-pid p))))
                      (set! proc-reaper-live (cons (cons p token) proc-reaper-live))
                      ;; a child the queue did not take is polled from now on
                      (unless token
                        (set! proc-reaper-kicked? #t)
                        (if (proc-xq?) (proc-xq-kick!) (condition-signal proc-reaper-cv))))
                    (and (not proc-reaper-thread) (set! proc-reaper-thread #t) #t))))
      (when start? (fork-runtime-thread-dormant proc-reaper-loop))))
  p)
;; #t once P needs no more polling: its exit is recorded, or reaped here now.
(define (proc-reaper-poll! p)
  (jolt-with-mutex (proc-p-mutex p)
    (or (and (unbox (proc-p-exit-box p)) #t)
        (call-with-values (lambda () (proc-waitpid-once (proc-p-pid p) #t))
          (lambda (rc decoded err)
            (cond ((and decoded (= rc (proc-p-pid p)))
                   (jolt-with-mutex proc-reaper-mu (hashtable-set! proc-reaped p decoded))
                   (proc-streams-at-exit! p #f)
                   #t)
                  ;; running, or interrupted: poll again
                  ((or (= rc 0) (and (< rc 0) (= err proc-EINTR))) #f)
                  ;; unwaitable: the next caller finds that out for itself
                  (else #t)))))))
;; How long the next wait may last: not at all after a kick, without limit when
;; every live child is on the exit queue (or there are none), else the clock's step.
(define (proc-reaper-timeout step)
  (cond (proc-reaper-kicked? 0)
        ((null? proc-reaper-live) #f)
        ((and (proc-xq?) (for-all cdr proc-reaper-live)) #f)
        (else step)))
(define (proc-reaper-loop)
  ;; The signals every jolt thread blocks (see the fork guard in concurrency.ss).
  ;; A dormant fork skips that guard, and a SIGTERM landing here would take its
  ;; default action rather than reach the shutdown watcher.
  (guard (e (#t #f))
    (when jolt-sigmask-ok?
      (let ((old (sa-foreign-alloc 128)))
        (c-pthread-sigmask jolt-sig-block-how (jolt-signal-sigset) old)
        (sa-foreign-free old))))
  (let loop ((step 1))
    (if (proc-xq?)
        ;; a wait that fails is retried on the clock's longest step, never spun
        (guard (e (#t (sleep (make-time 'time-duration (* proc-reaper-step-max 1000000) 0))))
          (proc-xq-wait! (jolt-with-mutex proc-reaper-mu (proc-reaper-timeout step))))
        (jolt-with-mutex proc-reaper-mu
          (let ((ms (proc-reaper-timeout step)))
            (cond ((eqv? ms 0))
                  (ms (jolt-condition-wait proc-reaper-cv proc-reaper-mu
                        (make-time 'time-duration (* ms 1000000) 0)))
                  (else (jolt-condition-wait proc-reaper-cv proc-reaper-mu))))))
    (let* ((live (jolt-with-mutex proc-reaper-mu proc-reaper-live))
           (done (filter (lambda (e) (guard (x (#t #t)) (proc-reaper-poll! (car e)))) live))
           (kicked? (jolt-with-mutex proc-reaper-mu
                      (unless (null? done)
                        (for-each (lambda (e) (proc-xq-forget! (cdr e))) done)
                        (set! proc-reaper-live
                          (filter (lambda (e) (not (memq e done))) proc-reaper-live)))
                      (let ((k proc-reaper-kicked?)) (set! proc-reaper-kicked? #f) k))))
      (loop (if (or kicked? (pair? done)) 1 (min proc-reaper-step-max (* step 2)))))))

;; Non-blocking liveness poll (reaps and caches on exit). An unwaitable child is
;; reported dead AND has its status cached, so a waitFor after it cannot go looking
;; for a child that will never be there.
(define (proc-alive? st)
  (proc-status-look st
    (if (unbox (proc-p-exit-box st)) #f
        (call-with-values (lambda () (proc-status-once st))
          (lambda (rc decoded err)
            (cond ((= rc 0) #t)                      ; still running
                  (decoded (proc-record-exit! st decoded) #f)
                  ((and (< rc 0) (= err proc-EINTR)) #t)   ; no answer yet, assume alive
                  (else (proc-record-exit! st (proc-lost-status st)) #f)))))))

;; Records a terminating signal we sent, so proc-lost-status can still give the
;; right answer for a child that something else reaps before we get to it.
;;
;; Windows has no signals and one way to stop a process: TerminateProcess, which
;; cannot be caught. So destroy and destroyForcibly are the same call there — as
;; they are on the JVM, whose ProcessHandle.supportsNormalTermination is false on
;; Windows for exactly this reason (and is already false here, gated on proc-kill).
;; Nothing goes in the signalled box: the child's exit code stays readable from
;; its handle afterwards, so there is no lost status to reconstruct.
(define (proc-signal st sig)
  (let ((h (proc-p-win-handle st)))
    (cond
      ;; under the mutex, so a concurrent reap cannot close the handle between
      ;; reading it and terminating through it
      (h (jolt-with-mutex (proc-p-mutex st)
           (let ((h (proc-p-win-handle st))) (and h (proc-win-terminate! h)))))
      (proc-kill
       (proc-kill (proc-p-pid st) sig)
       (when (or (= sig proc-SIGTERM) (= sig proc-SIGKILL))
         (set-box! (proc-p-signalled st) (+ 128 sig)))
       (proc-reaper-kick!))
      (else #f)))
  st)

(register-host-methods! "process"
  (list (cons "getOutputStream" (lambda (self) (proc-p-stdin-os self)))
        (cons "getInputStream"  (lambda (self) (proc-p-stdout-is self)))
        (cons "getErrorStream"  (lambda (self) (proc-p-stderr-is self)))
        (cons "pid"             (lambda (self) (->num (proc-p-pid self))))
        (cons "isAlive"         (lambda (self) (proc-alive? self)))
        (cons "destroy"         (lambda (self) (proc-signal self proc-SIGTERM) jolt-nil))
        (cons "destroyForcibly" (lambda (self) (proc-signal self proc-SIGKILL) self))
        (cons "waitFor" (lambda (self . args)
          (if (null? args)
              (->num (proc-wait-blocking self))
              ;; (waitFor timeout unit), scaled by the unit through the one
              ;; conversion every (timeout, unit) method uses (concurrency.ss).
              ;; This read the amount as milliseconds whatever the unit said —
              ;; babashka passes MILLISECONDS, so it never showed there — and a
              ;; (.waitFor p 10 SECONDS) gave the child 10ms.
              (proc-wait-timed self (tu-args->ms args)))))
        (cons "exitValue" (lambda (self)
          (proc-status-look self
            (or (unbox (proc-p-exit-box self))
                (call-with-values (lambda () (proc-status-once self))
                  (lambda (rc decoded err)
                    (cond (decoded (proc-record-exit! self decoded) (->num decoded))
                          ;; unwaitable: it HAS exited (something else reaped it), so
                          ;; report the recoverable status rather than claiming it is
                          ;; still running — exitValue would otherwise throw forever.
                          ((and (< rc 0) (not (= err proc-EINTR)))
                           (let ((c (proc-lost-status self)))
                             (proc-record-exit! self c) (->num c)))
                          (else (throw-jvm (quote IllegalThreadStateException) "process has not exited")))))))))
        (cons "toHandle" (lambda (self) (make-proc-handle (proc-p-pid self))))
        (cons "descendants" (lambda (self) (proc-self-handles self proc-descendants)))
        (cons "children" (lambda (self) (proc-self-handles self proc-children)))
        (cons "info"     (lambda (self) (make-proc-info (proc-p-pid self))))
        (cons "supportsNormalTermination" (lambda (self) (and proc-kill #t)))
        (cons "onExit"   (lambda (self) (make-proc-completable self)))
        (cons "toString"
              (lambda (self)
                (let ((code (unbox (proc-p-exit-box self))))
                  (string-append "Process[pid=" (number->string (proc-p-pid self)) ", exitValue="
                                 (if (number? code) (number->string code) "\"not exited\"") "]"))))))

;; timed waitFor -> #t if exited within `ms`, else #f (polls at ~10ms).
;; Against a deadline, not a count of steps: each pause runs a little past its
;; step and the liveness check costs time too, so counting steps waited ~17%
;; past what was asked (1000 ms came back at ~1170, 5000 at ~5840).
(define (proc-wait-timed st ms)
  (let ((step 10)
        (deadline (mono-deadline ms)))
    (let loop ()
      ;; what is left measured at full precision, so the last pause ends at the
      ;; deadline rather than the millisecond after it
      (let ((remaining (mono-ms-until deadline)))
        (cond ((not (proc-alive? st)) #t)
              ((<= remaining 0) #f)
              ;; a fiber parks for the step rather than sleeping its carrier
              (else (jolt-interrupt-poll-check! "Process.waitFor")
                    (jolt-pause-ms (min step remaining))
                    (loop)))))))

;; --- java.lang.ProcessHandle (destroy-tree) ----------------------------------
;; children / descendants ask the OS for the live tree under a pid — jolt tracks
;; nothing itself. Darwin: libproc's proc_listchildpids per pid (returns a COUNT
;; of pid_t entries; the size argument is in BYTES — probed, jolt-hpdu). Linux:
;; one pass over /proc/*/stat building ppid -> pids, then a walk from the root.
;; Windows: one Toolhelp32 snapshot filtered by start time (proc-win-children-map).
;; A missing entry point answers empty. babashka.process's destroy-tree destroys
;; (cons handle descendants), so a real answer here is what makes killing a
;; wrapper also kill the work it spawned: `lake env repl` killed via :shutdown
;; destroy-tree used to leave the repl grandchild running as an orphan.
(define proc-listchildpids
  (and (eq? (sa-os-family) 'macos)
       (jolt-foreign-proc-safe "proc_listchildpids" '(int u8* int) 'int)))

;; Direct children via libproc. A count equal to the capacity may be a truncated
;; answer: retry doubled, up to a cap no real tree reaches. Clamp the read count
;; to cap so a truncated answer at the cap never reads past buf.
(define (proc-children-darwin pid)
  (if (<= pid 0)
      '()
      (let loop ((cap 256))
        (let* ((buf (make-bytevector (* cap 4) 0))
               (n (proc-listchildpids pid buf (* cap 4))))
          (cond ((or (not (fixnum? n)) (<= n 0)) '())
                ((and (>= n cap) (<= cap 65536)) (loop (* cap 2)))
                (else (let ((lim (min n cap)))
                        (let col ((i 0) (acc '()))
                          (if (= i lim) acc
                              (col (+ i 1) (cons (bytevector-s32-native-ref buf (* i 4)) acc)))))))))))

;; Linux: /proc/<pid>/stat is "pid (comm) state ppid ..." and comm may contain
;; spaces and ')', so the ppid is parsed after the LAST ')'. Each read is
;; guarded — a process is free to exit between the listing and the read.
(define (proc-linux-ppid-map)
  (let ((tbl (make-eqv-hashtable)))
    (for-each
      (lambda (name)
        (let ((pid (string->number name)))
          (when (and (fixnum? pid) (> pid 0))
            (guard (e (#t #f))
              (let* ((s (call-with-port (open-input-file (string-append "/proc/" name "/stat"))
                          get-string-all))
                     (rp (let scan ((i (- (string-length s) 1)))
                           (cond ((< i 0) #f)
                                 ((char=? (string-ref s i) #\)) i)
                                 (else (scan (- i 1))))))
                     (ppid (and rp
                                (let ((parts (filter (lambda (t) (> (string-length t) 0))
                                                     (str-literal-split
                                                       (substring s (+ rp 1) (string-length s)) " "))))
                                  (and (pair? parts) (pair? (cdr parts))
                                       (string->number (cadr parts)))))))
                (when (and (fixnum? ppid) (> ppid 0) (not (= pid ppid)))
                  (hashtable-set! tbl ppid (cons pid (hashtable-ref tbl ppid '())))))))))
      (guard (e (#t '())) (directory-list "/proc")))
    tbl))

;; A direct-children lookup for this host: one snapshot of the OS tables per
;; call. Nothing is shared across calls or threads.
(define (proc-child-lister)
  (cond (proc-listchildpids proc-children-darwin)
        ((eq? (sa-os-family) 'linux)
         (let ((tbl (proc-linux-ppid-map)))
           (lambda (p) (hashtable-ref tbl p '()))))
        (proc-win? (proc-win-children-map))
        (else (lambda (p) '()))))

;; Direct children of pid (Process.children / ProcessHandle.children).
(define (proc-children pid)
  (if (<= pid 0) '() ((proc-child-lister) pid)))

;; All live descendants of pid, depth-first. State is per-call (nothing shared
;; across threads); seen starts with pid itself so a cycle from pid reuse never
;; loops or reports pid as its own descendant.
(define (proc-descendants pid)
  (if (<= pid 0)
      '()
      (let ((kids (proc-child-lister))
            (seen (make-eqv-hashtable)))
        (hashtable-set! seen pid #t)
        (let walk ((frontier (kids pid)) (acc '()))
          (cond ((null? frontier) (reverse acc))
                ((hashtable-ref seen (car frontier) #f) (walk (cdr frontier) acc))
                (else
                 (hashtable-set! seen (car frontier) #t)
                 (walk (append (kids (car frontier)) (cdr frontier))
                       (cons (car frontier) acc))))))))

(define (make-proc-handle-stream pids)
  (make-stream 'ref (list->cseq (map make-proc-handle pids))))

;; A POSIX Process that has already been reaped has no children (the kernel
;; reparented them on exit) and its pid may have been reused by an unrelated
;; process; return an empty stream instead of probing a stale pid.
(define (proc-self-handles self pids-fn)
  (make-proc-handle-stream
    (if (and (not proc-win?) (unbox (proc-p-exit-box self)))
        '()
        (pids-fn (proc-p-pid self)))))

(define (make-proc-handle pid) (make-jhost "process-handle" pid))
(define (proc-handle? x) (and (jhost? x) (string=? (jhost-tag x) "process-handle")))

;; kill(pid, 0) asks whether a signal COULD be delivered — the portable liveness
;; probe, and the only one available for a pid this process never spawned
;; (proc-alive? reads a Process state's waitpid box, which a bare handle has no
;; claim to). With no kill binding nothing can be known, so answer the way the
;; JVM does for a handle it is holding.
(define (proc-pid-alive? pid)
  (if proc-win?
      ;; No kill(2) to probe with: open the process for a status query and ask
      ;; its handle. A pid nothing can be opened for is gone.
      (proc-win-pid-alive? pid)
  (if proc-kill
      ;; EPERM says the process EXISTS and this one may not signal it —
      ;; another user's, pid 1 being the everyday case. Only ESRCH means
      ;; there is nothing there, so reading any failure as dead would
      ;; report every process but our own as gone.
      (let-values (((rc err) (io-call+errno (proc-kill pid 0))))
        (or (= 0 rc) (= err proc-EPERM)))
      #t)))

;; --- ProcessHandle.parent / ProcessHandle.info ----------------------------------
;; What the OS says about a pid, read fresh on every call as the JVM's
;; ProcessHandleImpl does. proc-os-info answers #f when nothing can be read (the
;; pid is gone, or this OS has no arm), else
;;   #(ppid uid start-ms cpu-nanos command args)
;; where any field past ppid may be #f for unknown: another user's process
;; answers its ppid and start time but not its arguments. start-ms is the JVM's
;; resolution, milliseconds since the epoch.
;;
;; macOS (ProcessHandleImpl_macosx.c): proc_pidinfo PROC_PIDTBSDINFO for ppid,
;; uid and start (struct proc_bsdinfo, 136 bytes: pbi_ppid u32@16, pbi_uid
;; u32@20, pbi_start_tvsec u64@120, pbi_start_tvusec u64@128, offsets checked
;; against <sys/proc_info.h> with cc), PROC_PIDTASKINFO for CPU time
;; (pti_total_user u64@16, pti_total_system u64@24, in Mach absolute time units,
;; scaled by mach_timebase_info: 125/3 on Apple silicon), and sysctl
;; KERN_PROCARGS2 for the executable and argv (int argc, exec path, NUL
;; padding, argv[0..argc-1]).
(define proc-PIDTBSDINFO 3)
(define proc-PIDTASKINFO 4)
(define proc-pidinfo
  (and (eq? (sa-os-family) 'macos)
       (jolt-foreign-proc-safe "proc_pidinfo" '(int int unsigned-64 u8* int) 'int)))
(define proc-c-sysctl
  (and (eq? (sa-os-family) 'macos)
       (jolt-foreign-proc-safe "sysctl" '(u8* unsigned-32 u8* u8* void* size_t) 'int)))
(define proc-c-mach-timebase
  (and (eq? (sa-os-family) 'macos)
       (jolt-foreign-proc-safe "mach_timebase_info" '(u8*) 'int)))
;; (numer . denom), asked once; 1/1 (Intel's) when it cannot be asked
(define proc-mach-timebase
  (let ((tb #f))
    (lambda ()
      (or tb
          (let ((buf (make-bytevector 8 0)))
            (set! tb (if (and proc-c-mach-timebase (= 0 (proc-c-mach-timebase buf))
                              (> (bytevector-u32-native-ref buf 4) 0))
                         (cons (bytevector-u32-native-ref buf 0) (bytevector-u32-native-ref buf 4))
                         (cons 1 1)))
            tb)))))

;; the NUL-terminated UTF-8 string at START -> (values string index-after-NUL)
(define (proc-bv-cstr bv start end)
  (let scan ((i start))
    (if (or (>= i end) (= 0 (bytevector-u8-ref bv i)))
        (let ((out (make-bytevector (- i start))))
          (bytevector-copy! bv start out 0 (- i start))
          (values (utf8-bytes->string out) (+ i 1)))
        (scan (+ i 1)))))

;; sysctl on a two- or three-int MIB into BUF -> the byte count, or #f
(define (proc-sysctl-mib a b c buf)
  (let ((mib (make-bytevector 12 0)) (len (make-bytevector 8 0)))
    (bytevector-s32-native-set! mib 0 a)
    (bytevector-s32-native-set! mib 4 b)
    (when c (bytevector-s32-native-set! mib 8 c))
    (bytevector-u64-native-set! len 0 (bytevector-length buf))
    (and (= 0 (proc-c-sysctl mib (if c 3 2) buf len 0 0))
         (bytevector-u64-native-ref len 0))))

;; (values command args) from KERN_PROCARGS2, or (values #f #f): the kernel
;; answers it for this user's processes only. argv[0] is how the program was
;; invoked, which the JVM drops from arguments().
(define (proc-darwin-cmdline pid)
  (guard (e (#t (values #f #f)))
    (let* ((am (make-bytevector 4 0))
           (argmax (if (proc-sysctl-mib 1 8 #f am)          ; CTL_KERN, KERN_ARGMAX
                       (bytevector-s32-native-ref am 0)
                       (* 1024 1024)))
           (buf (make-bytevector (max argmax 4096) 0))
           (n (proc-sysctl-mib 1 49 pid buf)))              ; KERN_PROCARGS2
      (if (not (and n (> n 4)))
          (values #f #f)
          (let ((argc (bytevector-s32-native-ref buf 0)))
            (let-values (((exe i) (proc-bv-cstr buf 4 n)))
              (let skip ((i i))
                (if (and (< i n) (= 0 (bytevector-u8-ref buf i)))
                    (skip (+ i 1))
                    (let gather ((k 0) (i i) (acc '()))
                      (if (or (= k argc) (>= i n))
                          (let ((argv (reverse acc)))
                            (values exe (if (pair? argv) (cdr argv) '())))
                          (let-values (((s j) (proc-bv-cstr buf i n)))
                            (gather (+ k 1) j (cons s acc)))))))))))))

(define (proc-info-darwin pid)
  (let* ((b (make-bytevector 136 0))
         (n (proc-pidinfo pid proc-PIDTBSDINFO 0 b 136)))
    (and (fixnum? n) (= n 136)
         (let* ((t (make-bytevector 96 0))
                (cpu (and (eqv? 96 (proc-pidinfo pid proc-PIDTASKINFO 0 t 96))
                          (let ((tb (proc-mach-timebase))
                                (ticks (+ (bytevector-u64-native-ref t 16)
                                          (bytevector-u64-native-ref t 24))))
                            (quotient (* ticks (car tb)) (cdr tb))))))
           (let-values (((cmd args) (proc-darwin-cmdline pid)))
             (vector (bytevector-u32-native-ref b 16)
                     (bytevector-u32-native-ref b 20)
                     (+ (* 1000 (bytevector-u64-native-ref b 120))
                        (quotient (bytevector-u64-native-ref b 128) 1000))
                     cpu cmd args))))))

;; Linux (ProcessHandleImpl_linux.c): /proc/<pid>/stat, parsed after the LAST
;; ')' as proc-linux-ppid-map does: ppid is field 4, utime 14, stime 15 and
;; starttime 22, in clock ticks (starttime since boot, put on the epoch with
;; /proc/stat's btime). The real uid is /proc/<pid>/status's Uid: line; the
;; command is the /proc/<pid>/exe link and the arguments /proc/<pid>/cmdline
;; (NUL-separated, argv[0] dropped).
;; ticks per second: sysconf's answer (thread-probe.ss), 100 when it has none
(define proc-linux-clk-tck
  (let ((tck #f))
    (lambda ()
      (or tck (let ((t (or (linux-sysconf-clk-tck) 100))) (set! tck t) t)))))
(define (proc-file-line-value path prefix)   ; the rest of the first line with PREFIX, or #f
  (guard (e (#t #f))
    (call-with-input-file path
      (lambda (port)
        (let ((pl (string-length prefix)))
          (let loop ()
            (let ((line (get-line port)))
              (cond ((eof-object? line) #f)
                    ((and (>= (string-length line) pl) (string=? (substring line 0 pl) prefix))
                     (substring line pl (string-length line)))
                    (else (loop))))))))))
(define (proc-words s)
  (filter (lambda (t) (> (string-length t) 0))
          (str-literal-split (list->string (map (lambda (c) (if (char=? c #\tab) #\space c))
                                                (string->list s)))
                             " ")))
(define proc-linux-btime
  (let ((bt #f))
    (lambda ()
      (or bt
          (let* ((v (proc-file-line-value "/proc/stat" "btime "))
                 (n (and v (string->number (car (proc-words v))))))
            (set! bt n)
            n)))))
(define (proc-linux-uid pid)
  (let ((v (proc-file-line-value (string-append "/proc/" (number->string pid) "/status") "Uid:")))
    (and v (pair? (proc-words v)) (string->number (car (proc-words v))))))
(define (proc-linux-cmdline pid)   ; -> (values command args)
  (let* ((dir (string-append "/proc/" (number->string pid)))
         (exe (guard (e (#t #f)) (nio-posix-readlink (string-append dir "/exe"))))
         (bv (guard (e (#t #f))
               (call-with-port (open-file-input-port (string-append dir "/cmdline"))
                 get-bytevector-all)))
         (argv (and (bytevector? bv)
                    (let loop ((i 0) (acc '()))
                      (if (>= i (bytevector-length bv))
                          (reverse acc)
                          (let-values (((s j) (proc-bv-cstr bv i (bytevector-length bv))))
                            (loop j (cons s acc))))))))
    (values exe (and exe argv (if (pair? argv) (cdr argv) '())))))
(define (proc-info-linux pid)
  (guard (e (#t #f))
    (let* ((s (call-with-port (open-input-file (string-append "/proc/" (number->string pid) "/stat"))
                get-string-all))
           (rp (let scan ((i (- (string-length s) 1)))
                 (cond ((< i 0) #f)
                       ((char=? (string-ref s i) #\)) i)
                       (else (scan (- i 1))))))
           ;; the words after the comm: the first is field 3, the state
           (f (proc-words (substring s (+ rp 1) (string-length s))))
           (fld (lambda (n) (string->number (list-ref f (- n 3)))))
           (tck (proc-linux-clk-tck))
           (bt (proc-linux-btime)))
      (let-values (((cmd args) (proc-linux-cmdline pid)))
        (vector (fld 4)
                (proc-linux-uid pid)
                (and bt (+ (* 1000 bt) (quotient (* 1000 (fld 22)) tck)))
                (quotient (* 1000000000 (+ (fld 14) (fld 15))) tck)
                cmd args)))))

;; Windows (ProcessHandleImpl_windows.c): a pid's times and image come from a
;; handle opened for PROCESS_QUERY_LIMITED_INFORMATION, which any user's
;; process grants; the user needs PROCESS_QUERY_INFORMATION's token, so another
;; user's process answers its times and command but not its user. There is no
;; parent pid on the handle: it is the th32ParentProcessID of a Toolhelp
;; snapshot, which Windows does not clear when the parent exits, so a parent
;; that started after the child is a reused pid and no parent (parent0's check).
;; The JVM reads no arguments on Windows, so arguments and commandLine are empty.
(define-win32-proc proc-win-toolhelp-snapshot
  "kernel32.dll" "CreateToolhelp32Snapshot" (unsigned-32 unsigned-32) void*)
(define-win32-proc proc-win-process32-first
  "kernel32.dll" "Process32FirstW" (void* void*) int)
(define-win32-proc proc-win-process32-next
  "kernel32.dll" "Process32NextW" (void* void*) int)
(define-win32-proc proc-win-get-process-times
  "kernel32.dll" "GetProcessTimes" (void* void* void* void* void*) int)
(define-win32-proc proc-win-query-image-name
  "kernel32.dll" "QueryFullProcessImageNameW" (void* unsigned-32 u8* u8*) int)
(define-win32-proc proc-win-open-process-token
  "advapi32.dll" "OpenProcessToken" (void* unsigned-32 u8*) int)
(define-win32-proc proc-win-get-token-information
  "advapi32.dll" "GetTokenInformation" (void* int void* unsigned-32 u8*) int)
(define proc-win-TH32CS-SNAPPROCESS 2)
(define proc-win-TOKEN-QUERY 8)
(define proc-win-TokenUser 1)
(define proc-win-PROCESS-QUERY-INFORMATION #x0400)
;; FILETIME is 100ns ticks since 1601-01-01; the epoch is 11644473600 s later
(define proc-win-epoch-ticks 116444736000000000)

;; PROCESSENTRY32W: DWORD dwSize, cntUsage, th32ProcessID; ULONG_PTR
;; th32DefaultHeapID; DWORD th32ModuleID, cntThreads, th32ParentProcessID;
;; LONG pcPriClassBase; DWORD dwFlags; WCHAR szExeFile[260] -- 568 bytes on
;; x64 and arm64 (the heap id aligned to 16), 556 on x86.
(define proc-win-pe-heap-off (if (eqv? proc-win-ptr-size 8) 16 12))
(define proc-win-pe-ppid-off (+ proc-win-pe-heap-off proc-win-ptr-size 8))
(define proc-win-pe-size
  (let ((n (+ proc-win-pe-ppid-off 12 520)))
    (* proc-win-ptr-size (quotient (+ n proc-win-ptr-size -1) proc-win-ptr-size))))

;; every (pid . ppid) the system lists, or '() when nothing can be listed
(define (proc-win-process-list)
  (let ((snap (proc-win-toolhelp-snapshot)) (first (proc-win-process32-first))
        (next (proc-win-process32-next)))
    (if (not (and snap first next))
        '()
        (let ((h (snap proc-win-TH32CS-SNAPPROCESS 0)))
          (if (not (proc-win-handle-ok? h))
              '()
              (let ((pe (sa-foreign-alloc proc-win-pe-size)))
                (dynamic-wind
                  jolt-finally-in
                  (lambda ()
                    (sa-foreign-set! 'unsigned-32 pe 0 proc-win-pe-size)
                    (let loop ((ok (first h pe)) (acc '()))
                      (if (= ok 0)
                          acc
                          (loop (next h pe)
                                (cons (cons (sa-foreign-ref 'unsigned-32 pe 8)
                                            (sa-foreign-ref 'unsigned-32 pe proc-win-pe-ppid-off))
                                      acc)))))
                  (lambda () (sa-foreign-free pe) ((proc-win-close-handle) h)))))))))

;; GetProcessTimes on an open handle -> (values start-ms cpu-nanos), each #f
;; when unknown
(define (proc-win-times h)
  (let ((gt (proc-win-get-process-times)) (ft (sa-foreign-alloc 32)))
    (dynamic-wind
      jolt-finally-in
      (lambda ()
        (if (and gt (not (= 0 (gt h ft (+ ft 8) (+ ft 16) (+ ft 24)))))
            (let ((created (sa-foreign-ref 'unsigned-64 ft 0)))
              (values (and (> created proc-win-epoch-ticks)
                           (quotient (- created proc-win-epoch-ticks) 10000))
                      (* 100 (+ (sa-foreign-ref 'unsigned-64 ft 16)
                                (sa-foreign-ref 'unsigned-64 ft 24)))))
            (values #f #f)))
      (lambda () (sa-foreign-free ft)))))

;; a pid's start in ms, or #f when it cannot be opened
(define (proc-win-start-ms pid)
  (proc-win-with-pid-handle pid proc-win-PROCESS-QUERY-LIMITED-INFORMATION
    (lambda (hs) (let-values (((start cpu) (proc-win-times (car hs)))) start))))

(define (proc-win-image-name h)
  (let ((q (proc-win-query-image-name)) (buf (make-bytevector 2048 0)) (len (make-bytevector 4 0)))
    (bytevector-u32-set! len 0 1024 (endianness little))
    (and q (not (= 0 (q h 0 buf len)))
         (win32-wide-bv->string buf (bytevector-u32-ref len 0 (endianness little))))))

;; DOMAIN\name of the process's token user, as procToUser builds it. The
;; TOKEN_USER goes in foreign memory: its first field points at the SID inside
;; that same buffer, which a bytevector could move away from.
(define (proc-win-user pid)
  (let ((opt (proc-win-open-process-token)) (gti (proc-win-get-token-information))
        (look (win32-lookup-account-sid-w)))
    (and opt gti look
         (proc-win-with-pid-handle pid proc-win-PROCESS-QUERY-INFORMATION
           (lambda (hs)
             (let ((tokp (make-bytevector 8 0)))
               (and (not (= 0 (opt (car hs) proc-win-TOKEN-QUERY tokp)))
                    (let ((tok (proc-win-bv-ptr tokp)) (tu (sa-foreign-alloc 512)))
                      (dynamic-wind
                        jolt-finally-in
                        (lambda ()
                          (and (not (= 0 (gti tok proc-win-TokenUser tu 512 (make-bytevector 4 0))))
                               (proc-win-sid-name look (sa-foreign-ref 'uptr tu 0))))
                        (lambda () (sa-foreign-free tu) ((proc-win-close-handle) tok)))))))))))
(define (proc-win-bv-ptr bv)
  (if (= proc-win-ptr-size 8)
      (bytevector-u64-ref bv 0 (endianness little))
      (bytevector-u32-ref bv 0 (endianness little))))
(define (proc-win-sid-name look sid)
  (let ((name (make-bytevector 1024 0)) (nlen (make-bytevector 4 0))
        (dom (make-bytevector 1024 0)) (dlen (make-bytevector 4 0))
        (use (make-bytevector 4 0)))
    (bytevector-u32-set! nlen 0 512 (endianness little))
    (bytevector-u32-set! dlen 0 512 (endianness little))
    (and (not (= 0 (look 0 sid name nlen dom dlen use)))
         (let ((d (win32-wide-bv->string dom 512)) (u (win32-wide-bv->string name 512)))
           (if (string=? d "") u (string-append d "\\" u))))))

;; #(ppid user start-ms cpu-nanos command args) for a running pid, ppid and args
;; #f (parent reads the snapshot itself); #f when the pid cannot be opened or
;; has exited, as a reaped pid answers on the other hosts
(define (proc-info-windows pid)
  (let ((w (proc-win-wait-single)))
    (and w
         (proc-win-with-pid-handle pid
           (bitwise-ior proc-win-PROCESS-QUERY-LIMITED-INFORMATION proc-win-SYNCHRONIZE-ACCESS)
           (lambda (hs)
             (let ((h (car hs)))
               (and (not (= (w h 0) proc-win-WAIT-OBJECT-0))
                    (let-values (((start cpu) (proc-win-times h)))
                      (vector #f (proc-win-user pid) start cpu (proc-win-image-name h) #f)))))))))

;; the parent pid from a snapshot, or #f: the entry's ppid, unless that process
;; started after this one (a reused pid)
(define (proc-win-ppid pid)
  (let ((e (assv pid (proc-win-process-list))))
    (and e (> (cdr e) 0)
         (let ((ps (proc-win-start-ms (cdr e))) (cs (proc-win-start-ms pid)))
           (and (not (and ps cs (> ps cs))) (cdr e))))))

;; children by parent from one snapshot, dropping a child that started before
;; its listed parent (that parent's pid was reused)
(define (proc-win-children-map)
  (let ((tbl (make-eqv-hashtable)) (starts (make-eqv-hashtable)))
    (define (start p)
      (let ((v (hashtable-ref starts p 'none)))
        (if (eq? v 'none)
            (let ((s (proc-win-start-ms p))) (hashtable-set! starts p s) s)
            v)))
    (for-each
      (lambda (e)
        (let ((pid (car e)) (pp (cdr e)))
          (when (and (> pp 0) (not (= pid pp)))
            (hashtable-set! tbl pp (cons pid (hashtable-ref tbl pp '()))))))
      (proc-win-process-list))
    (lambda (p)
      (let ((ps (start p)))
        (filter (lambda (c) (let ((cs (start c))) (not (and ps cs (< cs ps)))))
                (hashtable-ref tbl p '()))))))
(define (proc-os-info pid)
  (and (> pid 0)
       (cond (proc-pidinfo (proc-info-darwin pid))
             ((eq? (sa-os-family) 'linux) (proc-info-linux pid))
             (proc-win? (proc-info-windows pid))
             (else #f))))

;; ProcessHandle.parent: empty when the ppid is unknown or 0, or names nothing
;; alive (the JVM's get(ppid)). A pid that is gone has no ppid to read.
(define (proc-handle-parent pid)
  (let ((pp (if proc-win?
                (and (> pid 0) (proc-win-ppid pid))
                (let ((r (proc-os-info pid))) (and r (vector-ref r 0))))))
    (if (and (fixnum? pp) (> pp 0) (proc-pid-alive? pp))
        (jt-optional #t (make-proc-handle pp))
        jt-optional-empty)))

;; ProcessHandle.Info: a snapshot taken when info() is called, as on the JVM.
;; State: #(user command args start-ms cpu-nanos), each #f when unknown.
(define (make-proc-info pid)
  (let ((r (proc-os-info pid)))
    (make-jhost "process-handle-info"
      (if r
          ;; a uid on POSIX, already the account name on Windows
          (vector (let ((uid (vector-ref r 1)))
                    (cond ((string? uid) uid)
                          (uid (or (nio-uid->name uid) (number->string uid)))
                          (else #f)))
                  (vector-ref r 4) (vector-ref r 5) (vector-ref r 2) (vector-ref r 3))
          (vector #f #f #f #f #f)))))
(define (proc-info-field self i) (vector-ref (jhost-state self) i))
(define (proc-opt x) (if x (jt-optional #t x) jt-optional-empty))
(define (proc-info-start self)
  (let ((ms (proc-info-field self 3)))
    (and ms (> ms 0) (mk-instant ms))))
(define (proc-info-cpu self)
  (let ((ns (proc-info-field self 4)))
    (and ns (host-static-call "java.time.Duration" "ofNanos" ns))))
;; commandLine: the command and arguments joined with spaces when both are
;; known (ProcessHandleImpl.Info.commandLine)
(define (proc-info-cmdline self)
  (let ((c (proc-info-field self 1)) (a (proc-info-field self 2)))
    (and c a (string-append c " " (proc-join " " a)))))

(register-host-methods! "process-handle-info"
  (list (cons "user"             (lambda (self) (proc-opt (proc-info-field self 0))))
        (cons "command"          (lambda (self) (proc-opt (proc-info-field self 1))))
        (cons "arguments"        (lambda (self)
                                   (let ((a (proc-info-field self 2)))
                                     (if a
                                         (jt-optional #t (make-jolt-array (list->vector a) na-string-kind))
                                         jt-optional-empty))))
        (cons "commandLine"      (lambda (self) (proc-opt (proc-info-cmdline self))))
        (cons "startInstant"     (lambda (self) (proc-opt (proc-info-start self))))
        (cons "totalCpuDuration" (lambda (self) (proc-opt (proc-info-cpu self))))
        ;; ProcessHandleImpl.Info.toString: the fields it knows, bracketed
        (cons "toString"
          (lambda (self)
            (let ((u (proc-info-field self 0)) (c (proc-info-field self 1))
                  (a (proc-info-field self 2)) (i (proc-info-start self)) (d (proc-info-cpu self)))
              (string-append "["
                (proc-join ", "
                  (filter values
                    (list (and u (string-append "user: Optional[" u "]"))
                          (and c (string-append "cmd: " c))
                          (and a (pair? a) (string-append "args: [" (proc-join ", " a) "]"))
                          (and i (string-append "startTime: Optional[" (jolt-str-piece i) "]"))
                          (and d (string-append "totalTime: Optional[" (jolt-str-piece d) "]")))))
                "]"))))))

;; ProcessHandleImpl.destroyProcess refuses the caller's own process: a handle is
;; not a way to exit, and the signal would skip the shutdown hooks' ordering.
(define (proc-handle-destroy! pid sig)
  (when (and proc-c-getpid (eqv? pid (proc-c-getpid)))
    (throw-jvm (quote IllegalStateException) "destroy of current process not allowed"))
  (cond (proc-win? (proc-win-pid-terminate! pid))
        (proc-kill (proc-kill pid sig) #t)
        (else #t)))

(register-host-methods! "process-handle"
  (list (cons "destroy" (lambda (self) (proc-handle-destroy! (jhost-state self) proc-SIGTERM) #t))
        (cons "destroyForcibly" (lambda (self) (proc-handle-destroy! (jhost-state self) proc-SIGKILL) #t))
        (cons "pid"     (lambda (self) (->num (jhost-state self))))
        (cons "isAlive" (lambda (self) (proc-pid-alive? (jhost-state self))))
        ;; SIGTERM is catchable everywhere jolt binds kill; Windows has no
        ;; binding and TerminateProcess is unconditional, which is exactly what
        ;; the JVM reports there.
        (cons "supportsNormalTermination" (lambda (self) (and proc-kill #t)))
        (cons "equals"  (lambda (self o) (and (proc-handle? o) (proc-handle=? self o))))
        (cons "hashCode" (lambda (self) (->num (jhost-state self))))
        (cons "compareTo" (lambda (self o)
          (unless (proc-handle? o) (jolt-compare-to-fail o "java.lang.ProcessHandleImpl"))
          (proc-handle-compare self o)))
        ;; ProcessHandleImpl.toString is the pid and nothing else
        (cons "toString" (lambda (self) (number->string (jhost-state self))))
        (cons "children" (lambda (self)
          (make-proc-handle-stream (proc-children (jhost-state self)))))
        (cons "descendants" (lambda (self)
          (make-proc-handle-stream (proc-descendants (jhost-state self)))))
        (cons "parent" (lambda (self) (proc-handle-parent (jhost-state self))))
        (cons "info"   (lambda (self) (make-proc-info (jhost-state self))))))

;; Two handles on one pid are the same handle: =, hash and compare go by it, as
;; ProcessHandleImpl's equals, hashCode and compareTo do.
(define (proc-handle=? a b) (eqv? (jhost-state a) (jhost-state b)))
(define (proc-handle-compare a b)
  (let ((x (jhost-state a)) (y (jhost-state b))) (cond ((< x y) -1) ((> x y) 1) (else 0))))
(register-eq-arm! (lambda (a b) (and (proc-handle? a) (proc-handle? b))) proc-handle=?)
(register-hash-arm! proc-handle? jhost-state)
(register-compare-arm! (lambda (a b) (and (proc-handle? a) (proc-handle? b))) proc-handle-compare)

;; ...and the CLASS. Everything above has answered since #600, and
;; Process.toHandle builds one, but java.lang.ProcessHandle had a tag row
;; (class-hierarchy.ss) and no statics, so the name resolved to nothing: even
;; (ProcessHandle/current) — the portable way to ask for your OWN pid, to stamp
;; into a log or temp filename — reported RFC 0014's "No dependency provides",
;; advice no dependency can take for a class the runtime already models
;; (jolt-lang/jolt#1087). The graph row is in class-hierarchy.ss beside
;; java.lang.Process's, which is what makes (instance? ProcessHandle
;; (.toHandle p)) answer true.
;;
;; of(pid) answers an Optional, empty for a pid nothing is running under, as the
;; JVM's does — current() does not, since the caller's own process is there by
;; construction.
(register-class-statics! "java.lang.ProcessHandle"
  (list (cons "current" (lambda ()
          (if proc-c-getpid
              (make-proc-handle (proc-c-getpid))
              (throw-jvm (quote UnsupportedOperationException)
                         "ProcessHandle.current(): this build resolves no getpid entry point"))))
        ;; a non-positive pid is empty rather than a liveness probe: kill(0, 0)
        ;; asks about the caller's whole process GROUP and kill(-n, 0) about
        ;; group n, so both would answer "alive" for something that is not a
        ;; process at all
        (cons "of" (lambda (pid)
          (let ((p (exact (truncate pid))))
            (if (and (> p 0) (proc-pid-alive? p))
                (jt-optional #t (make-proc-handle p))
                jt-optional-empty))))))

;; --- Process.onExit ------------------------------------------------------------
;; A CompletableFuture (concurrency.ss) that completes with the Process once it has
;; exited, as the JVM's does, so every stage method works on it. It was a stub
;; that answered thenRun and nothing else, and whose thenApply returned the stub
;; without calling the function. A thread waits for the exit; a wait that fails
;; fails the future with what it threw.
(define (make-proc-completable proc)
  (let ((d (make-cf)))
    (fork-thread/daemon #t                 ; the JVM's process reaper thread is a daemon
     (lambda ()
       (let ((r (guard (e (#t (make-cf-alt (jolt-unwrap-throw e))))
                  (proc-wait-blocking proc)
                  proc)))
         (cf-settle! d r #f))))
    d))

;; --- java.lang.Runtime shutdown hooks ----------------------------------------
;; addShutdownHook registers a Thread to start at jolt's exit; babashka.process's
;; `:shutdown` option registers one to kill the child if jolt dies mid-run.
;; The registry, the runner and the SIGTERM/SIGHUP watcher all live in
;; concurrency.ss — these are the JVM-shaped door onto them.
(define the-jolt-runtime (make-jhost "jolt-runtime" #f))

;; What Runtime.exec runs: a String[] (or any collection) as it is, a lone String cut
;; at whitespace, by a StringTokenizer.
(define (proc-exec-command x)
  (cond ((not (string? x)) (proc-command-of x))
        ((string=? x "") (throw-jvm 'IllegalArgumentException "Empty command"))
        (else
         (let ((tokens (string-tokenizer-ctor x)))
           (let loop ((acc '()))
             (if (st-more? tokens) (loop (cons (st-next! tokens) acc)) (reverse acc)))))))
;; envp: a String[] of "K=V" -> a fully-specified env-map (no parent seed), so it
;; reproduces exactly the given environment (Runtime.exec envp semantics). An entry is
;; read up to a NUL, and one without a "=" is no variable.
(define (proc-env-from-strings envp)
  (define (upto s c)
    (let loop ((i 0))
      (cond ((= i (string-length s)) #f)
            ((char=? (string-ref s i) c) i)
            (else (loop (+ i 1))))))
  (make-proc-env-map
    (fold-right
      (lambda (kv acc)
        (when (jolt-nil? kv) (throw-jvm 'NullPointerException jolt-nil))
        (let* ((s (jolt-str-piece kv)) (s (substring s 0 (or (upto s #\nul) (string-length s))))
               (eq (upto s #\=)))
          (if eq (cons (cons (substring s 0 eq) (substring s (+ eq 1) (string-length s))) acc) acc)))
      '() (seq->list (jolt-seq envp)))))

;; A copy of jolt doing work for this one (`jolt build`'s compile workers): ARGV run directly, stdin the null device, stdout and stderr
;; written to LOG (truncated first). It runs where this process runs and with
;; its whole environment, JOLT_PWD included: it is the runtime's child, not a
;; user program's, so neither the user directory nor proc-child-env-pairs
;; applies. -> the Process; waitFor it (proc-wait-blocking).
(define (proc-spawn-worker argv log)
  (let ((pb (make-proc-builder argv)))
    (proc-pb-set! pb 1 (make-proc-env-map (all-env-pairs)))
    (proc-pb-set! pb 2 (current-directory))
    (proc-pb-set! pb 3 (make-proc-redirect 'read (if proc-win? "NUL" "/dev/null")))
    ;; truncated: a build reuses its builddir, and one log per spawn is what
    ;; the reader of it expects
    (proc-pb-set! pb 4 (make-proc-redirect 'write log))
    (proc-pb-set! pb 6 #t)
    (proc-pb-start pb)))

;; ARGV run directly in this process's directory and environment, stdin the null
;; device and stderr discarded. -> (values exit-status stdout-text). The output
;; is read to EOF before the wait, so a child that fills the pipe never blocks.
(define (proc-run-capture argv)
  (let ((pb (make-proc-builder argv)))
    (proc-pb-set! pb 1 (make-proc-env-map (all-env-pairs)))
    (proc-pb-set! pb 2 (current-directory))
    (proc-pb-set! pb 3 (make-proc-redirect 'read (if proc-win? "NUL" "/dev/null")))
    (proc-pb-set! pb 5 (make-proc-redirect 'discard #f))
    (let* ((p (proc-pb-start pb))
           (bv (get-bytevector-all (proc-p-stdout-port p)))
           (code (proc-wait-blocking p)))
      (values code (if (eof-object? bv) "" (utf8->string bv))))))

;; Runtime.exec(cmdarray [envp [dir]]): the classic spawn API clojure.java.shell
;; uses. envp/dir may be nil (inherit / cwd). Returns a Process.
(define (proc-runtime-exec args)
  (let* ((cmd  (proc-exec-command (car args)))
         (envp (and (pair? (cdr args)) (cadr args)))
         (dir  (and (pair? (cdr args)) (pair? (cddr args)) (caddr args)))
         (pb   (make-proc-builder cmd)))
    (when (and envp (not (jolt-nil? envp))) (proc-pb-set! pb 1 (proc-env-from-strings envp)))
    (when (and dir  (not (jolt-nil? dir)))  (proc-pb-set! pb 2 (file-path-of dir)))
    (proc-pb-start pb)))

(register-host-methods! "jolt-runtime"
  (list (cons "addShutdownHook"
          (lambda (self hook) (jolt-add-hook-thread! hook)))
        (cons "removeShutdownHook"
          (lambda (self hook) (jolt-remove-hook-thread! hook)))
        (cons "availableProcessors" (lambda (self) (->num (jolt-available-processors))))
        ;; The memory trio, over Chez's own heap accounting: current-memory-bytes
        ;; is what the collector has reserved from the OS (the JVM's totalMemory)
        ;; and bytes-allocated is what is live inside it, so free is the
        ;; difference. criterium reads all four for its report, and without them a
        ;; benchmark namespace crashes rather than running. Both leave out the
        ;; runtime's own memory, as maxMemory's ceiling does (rt.ss
        ;; jolt-heap-total-bytes) and as the JVM's leave out code and metaspace.
        (cons "totalMemory" (lambda (self) (->num (jolt-heap-total-bytes))))
        (cons "freeMemory" (lambda (self) (->num (jolt-heap-free-bytes))))
        ;; maxMemory is -Xmx on the JVM. jolt has a ceiling of its own now
        ;; (rt.ss jolt-install-gc-policy!, 25% of RAM by default, the same
        ;; share MaxRAMPercentage uses), so report that. Long/MAX_VALUE is still
        ;; the answer under JOLT_MAX_HEAP=off, which is what unbounded means and
        ;; what every release before 0.8.5 reported unconditionally.
        (cons "maxMemory" (lambda (self)
                            (->num (or (jolt-heap-max-bytes) 9223372036854775807))))
        ;; Runtime.gc routes to System/gc on the JVM, so it gets the same guarded
        ;; hint semantics — Chez's collect refuses while multiple threads are live,
        ;; and neither of these ever throws on the JVM.
        (cons "gc" (lambda (self)
                     (guard (e (#t #f)) (jolt-collect-full!))
                     jolt-nil))
        ;; No finalizers on this host, so running them is genuinely a no-op — which
        ;; is also all the JVM promises (a hint, deprecated for removal since 18).
        (cons "runFinalization" (lambda (self) jolt-nil))
        (cons "exec" (lambda (self . args) (proc-runtime-exec args)))
        ;; Runtime.halt: end the process NOW — no shutdown hooks and no wait for
        ;; live threads, which is what separates it from System/exit. Our own
        ;; buffered output is flushed first, as the JVM's System.out has none.
        (cons "halt" (lambda (self code)
          (guard (_ (#t #f)) (flush-output-port (current-output-port)))
          (guard (_ (#t #f)) (flush-output-port (current-error-port)))
          (let ((n (jnum->exact code)))
            (if jolt-c-exit (jolt-c-exit n) (exit n)))))))
(register-class-statics! "java.lang.Runtime" (list (cons "getRuntime" (lambda () the-jolt-runtime))))

;; instance? and (class x) for the ProcessBuilder / Process / Redirect shims are
;; DERIVED from the jhost-tag->fqn rows in class-hierarchy.ss (via the arms in
;; host-static-classes.ss) — no per-class instance-check arm here.
