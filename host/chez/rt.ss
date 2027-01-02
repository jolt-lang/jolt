;; The minimal Chez RT the emitted Scheme rests on.
;;
;; Sits above the value model (values.ss) and below an emitted program. Adds the
;; two things the back end's output references that aren't in the value layer:
;;   1. the var-cell late-binding registry (Clojure vars — a global root that a
;;      reference reads at call time, so redefinition / mutual recursion work);
;;   2. the rt primitive shims the emitter names (jolt-inc/dec/not) and jolt's
;;      number printing (all jolt numbers model Clojure doubles; integer-valued
;;      print without a trailing ".0").
;;
;; Emitted programs do `(load "host/chez/rt.ss")`; this loads values.ss in turn.

;; Chez-compat preamble — must precede EVERYTHING else in the runtime bring-up
;; (every load path enters through this file). Two adaptations for vendored
;; portable R[457]RS code (vendor/irregex) and for host code generally:
;; a cond-expand at expression position (Chez's is library-only), and `error`
;; called with a lone string (Chez's error wants who+msg). Both are normalized
;; without changing behavior for standard-shape calls.
(define-syntax cond-expand
  (syntax-rules (else)
    ((_ (else e ...)) (begin e ...))
    ((_ (else e ...) c ...) (begin e ...))
    ((_ (req e ...) c ...) (cond-expand c ...))
    ((_) (if #f #f))))
;; --- Clojure fn identity ----------------------------------------------------
;; Chez returns THE SAME closure object for every evaluation of a lambda with no
;; free variables — deliberate and documented ("avoiding even the cost of a cons";
;; display closures carry one slot per free variable, so zero free variables means
;; zero allocation and one shared static instance). R5RS allows it: eqv? on two
;; procedures that behave identically is implementation-defined.
;;
;; Clojure does not allow it. (fn [x] x) evaluated twice yields two objects there,
;; and real code depends on that: malli.impl.regex keys its parked-continuation
;; cache on validator closures, so sharing made two distinct states collide, the
;; :? fallback was never parked, backtracking died and m/validate answered false.
;; jolt's own fn metadata is keyed on the procedure too, so with-meta on one
;; non-capturing fn leaked its meta onto every other one.
;;
;; So the back end gives such a lambda one free variable to capture (emit-fn), and
;; these are what it captures and tests. The capture has to stay LIVE or Chez
;; removes it as dead and the sharing returns — every semantically-neutral form
;; was measured doing exactly that — hence the branch on a probe rather than an
;; unused binding.
;;
;; Both are ASSIGNED below, and that is load-bearing: Chez cannot constant-fold an
;; assigned top-level, and folding either one would silently restore the bug.
;; test/chez/corpus.edn pins the observable behaviour so it cannot regress quietly.
(define jolt-fn-identity-seed 0)
(define jolt-fn-identity-probe #f)
(set! jolt-fn-identity-seed 1)
(set! jolt-fn-identity-probe #f)

(define %chez-error error)
(define (error . args)
  (if (and (pair? args) (string? (car args)))
      (apply %chez-error #f args)
      (apply %chez-error args)))

;; The scheme-adapter runtime loads FIRST: top-levels below (and in the
;; java/*.ss loads) call sa-* entry points. rt.ss owning this load makes every
;; loader of rt.ss — boot scripts, gate harnesses, emitted programs — correct
;; by construction. It brings in locks.ss, ticks.ss and fibers.ss with it, so
;; jolt-with-mutex, a macro, is defined before any file that uses it. Load none of
;; them a second time: each copy is startup and binary size in every program.
(load "host/chez/scheme-adapter-runtime.ss")
;; One expansion at a time, under a counted lock. Chez's expander writes shared
;; state as it goes, most of all the first time code names a macro, and an
;; expansion that another one interleaved with faulted later with an invalid
;; memory reference. Two ways to interleave, and the lock stops both:
;;   - a fiber preempted partway through, and another fiber on the same carrier
;;     thread expanding: 200 fibers at the 100-tick quantum each eval-ing a
;;     lambda that used jolt's arithmetic macros lost about half of themselves;
;;   - two threads expanding at once: rarer, about one fiber in a thousand once
;;     preemption was ruled out, and none with expansions serialized.
;; Compiling and running stay parallel and preemptible; the expansion runs no
;; user code, so nothing under the lock parks or waits on another thread.
;; Installed here, before rt.ss starts any thread, so every thread inherits it.
(define jolt-expand-mutex (make-mutex))
(sa-expand-around!
 (lambda (expansion) (jolt-with-mutex jolt-expand-mutex (expansion))))
(load "host/chez/fx-digits.ss")
(load "host/chez/values.ss")
(load "host/chez/hasheq.ss")
;; Resolve a libc entry point at RUN time; #f when the entry doesn't exist
;; (chmod/sigaddset on Windows). A macro so the platforms can differ:
;;
;; - POSIX: a compiled (foreign-procedure …) guarded at creation time. The
;;   foreign entry resolves when the closure is created (this define running),
;;   not when the fasl loads, so a missing symbol raises here and the guard
;;   returns #f. Compiled creation is what lets these run under a petite-only
;;   boot (a compiler-dropped binary): Chez's interpreter cannot build a
;;   foreign-procedure, so an eval'd form would silently yield #f there.
;;
;; - Windows: eval the form instead. A foreign reference in compiled fasl is a
;;   load-time relocation there and a missing symbol aborts the boot (exit 3)
;;   before any guard runs; eval keeps the form out of the fasl entirely.
;;   Windows builds always carry the compiler boot, so eval compiles.
(define-syntax jolt-foreign-proc-safe
  (lambda (x)
    (syntax-case x (quote)
      ((_ name (quote args) (quote res))
       ;; Decide at RUNTIME, not expansion: under compile-file a transformer
       ;; cannot call the runtime binding sa-os-family at expansion time
       ;; ("variable is not bound" in the compile-time environment), so emit
       ;; both branches under a runtime os-family test.
       (with-syntax
           ((win #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure-runtime name (quote args) (quote res) #f))))
            (unx #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure name args res)))))
         #'(if (eq? (sa-os-family) 'windows) win unx)))
      ;; With a calling convention — (__varargs_after n) for a VARIADIC C
      ;; function like ioctl or fcntl. The convention is what puts the variadic
      ;; arguments where the callee's va_list reads them: Apple arm64 passes
      ;; them on the stack, and a fixed-arity binding leaves them in registers,
      ;; so the call returns SUCCESS having read whatever was on the stack.
      ;; The Windows branch drops it — x64 passes variadic and named arguments
      ;; alike there, and the runtime (eval) construction has no slot for one.
      ((_ conv name (quote args) (quote res))
       (with-syntax
           ((win #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure-runtime name (quote args) (quote res) #f))))
            (unx #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure conv name args res)))))
         #'(if (eq? (sa-os-family) 'windows) win unx)))
      ;; Two conventions: __collect_safe with (__varargs_after n), a variadic C
      ;; function that blocks (FileChannel.lock's F_SETLKW, java/nio-file.ss).
      ;; The Windows branch drops both, as above; a caller that needs the call to
      ;; be collect-safe there binds its own Windows entry.
      ((_ conv1 conv2 name (quote args) (quote res))
       (with-syntax
           ((win #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure-runtime name (quote args) (quote res) #f))))
            (unx #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure conv1 conv2 name args res)))))
         #'(if (eq? (sa-os-family) 'windows) win unx))))))

;; Same, for an entry point that BLOCKS (a pipe read, sigwait). The call must be
;; __collect_safe: a plain foreign call keeps the thread "active" for the
;; stop-the-world collector, so a call parked on an idle pipe would freeze every
;; other thread's GC. The caller owes it one more thing — anything C keeps a
;; pointer to across the wait has to live in foreign memory, since the collector
;; is free to move a bytevector while the thread is deactivated.
(define-syntax jolt-foreign-proc-blocking
  (lambda (x)
    (syntax-case x (quote)
      ((_ name (quote args) (quote res))
       ;; Same runtime os-family test as jolt-foreign-proc-safe, for the same
       ;; compile-file reason.
       (with-syntax
           ((win #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure-runtime name (quote args) (quote res) #t))))
            (unx #'(guard (e (#t #f))
                   (sa-load-shared-object #f)
                   (and (sa-foreign-entry? name)
                        (sa-foreign-procedure-blocking name args res)))))
         #'(if (eq? (sa-os-family) 'windows) win unx))))))

;; (jolt-foreign-proc-collect-safe [conv] name '(arg ...) 'res) -> procedure | #f
;; A libc call that can block: an fsync on a slow disk, a lock wait, a pipe
;; read, and every call taking a path (open(2) of a FIFO waits for the other
;; end, and any path call can wait on a network filesystem). Bound plain, such
;; a call keeps its thread active for the stop-the-world collector while it
;; waits, so a collection any other thread asks for waits with it, and every
;; thread stops. Collect-safe is the fix, with two costs this macro pays so its
;; callers don't have to:
;;
;; Nothing C reads or writes may move during the call, and Chez refuses a
;; `string` argument outright (the copy it makes is movable). Two argument
;; kinds stand in for the pointer types:
;;   cstring  a string (or #f, NULL) C reads, passed as an immobile UTF-8 copy
;;   buf      a bytevector (or #f) C reads or writes, passed as an immobile
;;            copy that is copied back into the caller's bytevector afterwards
;; Both copies are kept live across the call.
;;
;; And errno: the thread rejoins a collection in progress on its way back, and
;; that runs libc code that can overwrite errno before io-call+errno reads it
;; (#1529 is the same loss on the allocation path). So the call is bound
;; __errno, which captures errno as C returns, and the value is stored back
;; into the thread's errno before anything else runs.
;;
;; CONV is an optional (__varargs_after n). The Windows branch is a plain call,
;; as jolt-foreign-proc-safe's is.
(define (jolt-immobile-buf bv)
  (if (bytevector? bv)
      (let ((out (make-immobile-bytevector (bytevector-length bv))))
        (bytevector-copy! bv 0 out 0 (bytevector-length bv))
        out)
      bv))
(define (jolt-immobile-buf-back! tmp bv)
  (when (bytevector? bv) (bytevector-copy! tmp 0 bv 0 (bytevector-length bv))))
(define (jolt-errno-restore! e)
  (let ((loc (and io-errno-loc (io-errno-loc))))
    (when loc (sa-foreign-set! 'int loc 0 e))))
(define-syntax jolt-foreign-proc-collect-safe
  (lambda (x)
    (define (kind a) (let ((d (syntax->datum a))) (and (memq d '(cstring buf)) d)))
    (define (build convs name args res)
      (with-syntax (((t ...) (generate-temporaries args))
                    ((c ...) (generate-temporaries args))
                    ((ct ...) (map (lambda (a) (if (kind a) #'u8* a)) args))
                    ((conv ...) convs)
                    (name name)
                    (res res))
        (with-syntax (((cv ...) (map (lambda (a t)
                                       (case (kind a)
                                         ((cstring) #`(sa-immobile-cstring #,t))
                                         ((buf) #`(jolt-immobile-buf #,t))
                                         (else t)))
                                     args #'(t ...)))
                      ((after ...) (let loop ((as args) (ts #'(t ...)) (cs #'(c ...)))
                                     (if (null? as)
                                         '()
                                         (let ((rest (loop (cdr as) (cdr ts) (cdr cs))))
                                           (case (kind (car as))
                                             ((cstring) (cons #`(keep-live #,(car cs)) rest))
                                             ((buf) (cons #`(jolt-immobile-buf-back! #,(car cs) #,(car ts)) rest))
                                             (else rest)))))))
          #'(if (eq? (sa-os-family) 'windows)
                (let ((f (guard (e (#t #f))
                           (sa-load-shared-object #f)
                           (and (sa-foreign-entry? name)
                                (sa-foreign-procedure-runtime name '(ct ...) 'res #f)))))
                  (and f
                       (lambda (t ...)
                         (let ((c cv) ...)
                           (let ((r (f c ...)))
                             after ...
                             r)))))
                (let ((f (guard (e (#t #f))
                           (sa-load-shared-object #f)
                           (and (sa-foreign-entry? name)
                                (sa-foreign-procedure-native-error
                                 __errno (__collect_safe conv ...) name (ct ...) res)))))
                  (and f
                       (lambda (t ...)
                         (let ((c cv) ...)
                           (let-values (((r err) (f c ...)))
                             (jolt-errno-restore! err)
                             after ...
                             r)))))))))
    (syntax-case x (quote)
      ((_ name (quote (a ...)) (quote res))
       (build '() #'name #'(a ...) #'res))
      ((_ conv name (quote (a ...)) (quote res))
       (build (list #'conv) #'name #'(a ...) #'res)))))

;; --- the process's output streams ---------------------------------------------
;; On the JVM, System.out and System.err are PrintStreams, and a PrintStream never
;; throws: when the descriptor stops taking output (the reader of the pipe went
;; away, the disk filled) the write fails quietly, checkError() starts answering
;; true, and the program carries on. Chez's console ports raise instead, so
;; `jolt app | head -1` died with "broken pipe" on its next print, and a
;; backgrounded `jolt build` whose parent stopped reading died partway (#1331).
;;
;; So where stdout or stderr is not a terminal, jolt replaces Chez's console port
;; with its own, at load, before anything captures (current-output-port). It
;; behaves like the console port it replaces — one lock per write, output to the
;; descriptor at each newline, explicit flushes reaching it — and a failure is
;; caught where the bytes leave: only a write that can reach the descriptor (one
;; with a newline, or one that does not fit the buffer) and a flush pay for the
;; handler, so the common write costs what it did. After the first failure the
;; stream drops everything written to it. A terminal keeps Chez's port: it cannot
;; fail this way, and the REPL's line editor works with that port.
(define jolt-c-isatty
  (and (not (eq? (sa-os-family) 'windows))
       (jolt-foreign-proc-safe "isatty" '(int) 'int)))
;; Windows only: #(GetStdHandle GetFileType GetConsoleMode), built on first use
;; at run time (a literal foreign-procedure is a boot relocation on Windows) and
;; kept, since System/console asks on every call.
(define jolt-win-std-procs-memo #f)
(define (jolt-win-std-procs)
  (or jolt-win-std-procs-memo
      (begin
        (sa-load-shared-object "kernel32.dll")
        (let ((v (vector (sa-foreign-procedure-runtime "GetStdHandle" '(int) 'void* #f)
                         (sa-foreign-procedure-runtime "GetFileType" '(void*) 'unsigned-32 #f)
                         (sa-foreign-procedure-runtime "GetConsoleMode" '(void* u8*) 'int #f))))
          (set! jolt-win-std-procs-memo v)
          v))))
;; Is descriptor FD (1 or 2) a terminal? #t when it cannot tell, which keeps the
;; port the process started with. Windows asks the standard handle rather than
;; the C runtime's descriptor table, whose owner is whichever CRT answers.
(define (jolt-std-fd-terminal? fd)
  (guard (e (#t #t))
    (if (eq? (sa-os-family) 'windows)
        (let ((procs (jolt-win-std-procs)))
          ;; FILE_TYPE_CHAR: a console, or a device such as NUL
          (= 2 ((vector-ref procs 1) ((vector-ref procs 0) (if (= fd 1) -11 -12)))))
        (if jolt-c-isatty (= 1 (jolt-c-isatty fd)) #t))))
;; Is descriptor FD (0, 1 or 2) attached to a console? Unlike
;; jolt-std-fd-terminal? this answers #f when it cannot tell, as System/console
;; must not hand out a Console it is unsure of. Windows asks GetConsoleMode on
;; the standard handle: it succeeds only for a console, where GetFileType's
;; FILE_TYPE_CHAR also takes in a device such as NUL (#1967).
(define (jolt-std-fd-console? fd)
  (guard (e (#t #f))
    (if (eq? (sa-os-family) 'windows)
        (let ((procs (jolt-win-std-procs))
              (mode (make-bytevector 4 0)))
          ;; no handle or INVALID_HANDLE_VALUE: GetConsoleMode fails, so #f
          (not (= 0 ((vector-ref procs 2)
                     ((vector-ref procs 0) (case fd ((0) -10) ((1) -11) (else -12)))
                     mode))))
        (and jolt-c-isatty (= 1 (jolt-c-isatty fd))))))
;; (jolt-swallow-io on-fail body ...): BODY's value, or (ON-FAIL) when BODY
;; raises an i/o error; anything else propagates. The light form of R6RS guard —
;; a one-shot escape rather than a full continuation — since a line written to a
;; process stream pays it on every newline.
(define-syntax jolt-swallow-io
  (syntax-rules ()
    ((_ on-fail body ...)
     (call/1cc
       (lambda (k)
         (with-exception-handler
           (lambda (e) (if (i/o-error? e) (k (on-fail)) (raise e)))
           (lambda () body ...)))))))
;; A port on a process stream that never raises an i/o error. OPEN makes the
;; block-buffered textual port on the descriptor it writes through, on the first
;; write: the port is installed at load, and the buffers (some 10KB a stream) and
;; their codec are boot-time allocation a program that never prints does not need.
;; Answers the port, a thunk that says whether a write has failed, one that marks
;; it failed (the byte path writes past the port), and one that writes out what is
;; buffered, or four #f where the adapter cannot build one.
(define (jolt-make-failsafe-port name open)
  (let ((mu (make-mutex)) (failed? #f) (inner #f) (pending? #f))
    (define (the-inner)
      (or inner (begin (set! inner (open)) inner)))
    (define (fail!)
      (set! failed? #t)
      (when inner (guard (e (#t #f)) (clear-output-port inner))))
    (define (flush-inner!)
      (set! pending? #f)
      (when inner (jolt-swallow-io fail! (flush-output-port inner))))
    ;; For a thread about to wait for input. A writer that keeps the lock is
    ;; waiting for its reader, which may be waiting for this thread to read, so
    ;; the lock is only tried.
    (define (show!)
      (let try ((n 0))
        (when pending?
          (cond ((jolt-lock! mu #f)
                 (dynamic-wind void
                   (lambda () (unless failed? (flush-inner!)))
                   (lambda () (jolt-unlock! mu))))
                ((fx< n 10) (jolt-pause-ms 1) (try (fx+ n 1)))))))
    (define (put-some! s start count)
      (unless failed?
        (set! pending? #t)
        (let ((inner (the-inner)) (end (fx+ start count)))
          (let scan ((i start))
            (cond
              ((fx= i end)
               (if (fx< (fx+ (textual-port-output-index inner) count) (textual-port-output-size inner))
                   (put-string inner s start count)       ; fits: nothing reaches the descriptor
                   (jolt-swallow-io fail! (put-string inner s start count))))
              ((char=? (string-ref s i) #\newline)
               (jolt-swallow-io fail!
                 (put-string inner s start count)
                 (flush-output-port inner)
                 (set! pending? #f)))
              (else (scan (fx+ i 1))))))))
    (define (put! c)
      (unless failed?
        (set! pending? #t)
        (let ((inner (the-inner)))
          (if (and (not (char=? c #\newline))
                   (fx< (fx+ (textual-port-output-index inner) 1) (textual-port-output-size inner)))
              (write-char c inner)
              (jolt-swallow-io fail!
                (write-char c inner)
                (when (char=? c #\newline) (flush-output-port inner) (set! pending? #f)))))))
    (let ((p (sa-make-output-port name
               (lambda (c) (jolt-with-mutex mu (put! c)))
               (lambda (s start count) (jolt-with-mutex mu (put-some! s start count)) count)
               (lambda () (jolt-with-mutex mu (unless failed? (flush-inner!))))
               (lambda () (jolt-with-mutex mu (when inner (clear-output-port inner))))
               ;; a process stream is never really closed: close flushes, as
               ;; Chez's console ports do
               (lambda () (jolt-with-mutex mu (unless failed? (flush-inner!)))))))
      (if p
          (values p (lambda () failed?) (lambda () (jolt-with-mutex mu (fail!))) show!)
          (values #f #f #f #f)))))
;; #(port failed? fail! show!) for each stream once installed, else #f
(define jolt-stdout-failsafe #f)
(define jolt-stderr-failsafe #f)
;; The process streams that are terminals, decided with the above, else #f. Where
;; the JVM writes System.out and System.err through, these are flushed after a write.
(define jolt-stdout-terminal #f)
(define jolt-stderr-terminal #f)
(define-syntax jolt-terminal-port?
  (syntax-rules ()
    ((_ port) (or (eq? port jolt-stdout-terminal) (eq? port jolt-stderr-terminal)))))
;; Write out what the process streams hold: a prompt has to show before the
;; program waits for the answer.
(define (jolt-show-process-output!)
  (define (show-one! cell terminal)
    (cond (cell ((vector-ref cell 3)))
          (terminal (jolt-swallow-io void (flush-output-port terminal)))))
  (show-one! jolt-stdout-failsafe jolt-stdout-terminal)
  (show-one! jolt-stderr-failsafe jolt-stderr-terminal))
(define (jolt-process-stream-cell port)
  (cond ((and jolt-stdout-failsafe (eq? port (vector-ref jolt-stdout-failsafe 0))) jolt-stdout-failsafe)
        ((and jolt-stderr-failsafe (eq? port (vector-ref jolt-stderr-failsafe 0))) jolt-stderr-failsafe)
        (else #f)))
;; Whether the process stream behind PORT has failed; #f for any other port.
(define (jolt-process-stream-failed? port)
  (let ((cell (jolt-process-stream-cell port)))
    (and cell ((vector-ref cell 1)))))
;; Run WRITE!, a write that goes to PORT's descriptor some other way (raw bytes),
;; under the same rule: a process stream that has failed drops it, and one that
;; fails now is marked. Any other port raises as before.
(define (jolt-process-stream-write port write!)
  (let ((cell (jolt-process-stream-cell port)))
    (cond ((not cell) (write!))
          (((vector-ref cell 1)) #f)
          (else (jolt-swallow-io (vector-ref cell 2) (write!))))))
(define (jolt-install-process-streams!)
  (let* ((out0 (current-output-port))
         (err0 (current-error-port))
         (merged? (eq? out0 err0))       ; Chez found fd 1 and fd 2 the same file
         (tx (current-transcoder)))
    (define (install! name fd open set-port!)
      (and (not (jolt-std-fd-terminal? fd))
           (let-values (((p failed? fail! show!) (jolt-make-failsafe-port name (lambda () (open (buffer-mode block) tx)))))
             (and p
                  (begin
                    (guard (e (#t #f)) (flush-output-port (if (= fd 1) out0 err0)))
                    (set-port! p)
                    (vector p failed? fail! show!))))))
    (let ((out (install! "stdout" 1 standard-output-port
                         (lambda (p) (current-output-port p) (console-output-port p)))))
      (if out
          (set! jolt-stdout-failsafe out)
          (when (jolt-std-fd-terminal? 1) (set! jolt-stdout-terminal out0)))
      (cond
        ((and merged? out)
         (current-error-port (vector-ref out 0))
         (console-error-port (vector-ref out 0))
         (set! jolt-stderr-failsafe out))
        ((not merged?)
         (let ((err (install! "stderr" 2 standard-error-port
                              (lambda (p) (current-error-port p) (console-error-port p)))))
           (if err
               (set! jolt-stderr-failsafe err)
               (when (jolt-std-fd-terminal? 2) (set! jolt-stderr-terminal err0)))))))))
(jolt-install-process-streams!)

;; --- process-wide exit --------------------------------------------------------
;; System.exit halts the VM from ANY thread on the JVM. Chez's exit unwinds only
;; the CALLING thread, so off the main thread it was a silent no-op as far as the
;; process was concerned: a worker that decided the program should stop could not
;; stop it, and nothing said it had tried (jolt-7xls). A watchdog thread is the
;; shape that wants this — it can describe the hang it found and not end it.
;;
;; The boot thread keeps the normal path, exit handlers and all, including the
;; stdout/stderr flush cli-core installs as one. Any other thread flushes those
;; same two ports by hand and calls jolt-c-exit. In a built binary that is the
;; jolt_exe_end every main ends in too (stub/jolt_exe.h): it stops jolt's threads
;; and calls C's exit(), so a native library's exit handlers run whichever thread
;; ends the process, as on the JVM. Where a binary has none (script mode, Windows,
;; a library in a host's process) it is libc's _exit. The Scheme frames are not
;; unwound, as the JVM runs no finally on System.exit; the boot thread's handler
;; sees to it there (concurrency.ss jolt-install-exit-handler!).
;;
;; The shutdown hooks and deleteOnExit paths run first on that path too, as the
;; JVM runs them for System.exit from any thread: the boot thread's exit reaches
;; them through the exit handler concurrency.ss installs, and this one calls the
;; runner directly. It lives in a box because concurrency.ss loads after this
;; file. The runner is once per process, and a thread that arrives while another
;; is running the hooks waits for them (jolt-run-shutdown-hooks!), so two threads
;; exiting at once neither run them twice nor cut them short.
;;
;; jolt-foreign-proc-safe answers #f where the entry does not resolve, and then
;; this is exactly what it was before: an exit that only the boot thread can act
;; on. Nothing depends on the hard path existing, so a host without _exit degrades
;; rather than failing to boot.
(define jolt-boot-thread-id (get-thread-id))
(define jolt-c-exit
  ;; Plain (active) call: jolt_exe_end keeps this thread out of the collection
  ;; it requests to stop the others; losing exit threads deactivate themselves
  ;; before parking.
  (or (jolt-foreign-proc-safe "jolt_exe_end" '(int) 'void)
      (jolt-foreign-proc-safe "_exit" '(int) 'void)))
;; Cache the kernel entry teardown needs once, while Scheme is live: teardown
;; itself makes no Scheme API call. Called by jolt-install-exit-handler!, which
;; both CLI entry points and built apps run on their main thread at startup.
(define (jolt-cache-kernel-entries!)
  (let ((set (jolt-foreign-proc-safe "jolt_exe_set_kernel_entries" '(uptr uptr) 'void)))
    (when set
      (set (if (guard (e (#t #f)) (sa-foreign-entry? "(cs)hurry_threads"))
               (sa-foreign-entry-address "(cs)hurry_threads")
               0)
           (if (guard (e (#t #f)) (sa-foreign-entry? "(cs)jolt_disable_interrupts"))
               (sa-foreign-entry-address "(cs)jolt_disable_interrupts")
               0))))
  jolt-nil)
(define jolt-exit-shutdown-runner (box #f))
(define (jolt-exit-process code)
  (if (or (eqv? (get-thread-id) jolt-boot-thread-id) (not jolt-c-exit))
      (exit code)
      (begin
        (let ((run-hooks (unbox jolt-exit-shutdown-runner)))
          (when run-hooks (guard (_ (#t #f)) (run-hooks))))
        (guard (_ (#t #f)) (flush-output-port (current-output-port)))
        (guard (_ (#t #f)) (flush-output-port (current-error-port)))
        (jolt-c-exit code))))

;; Build a foreign procedure whose invocation returns both the native result
;; and the calling thread's native error slot as Scheme values. Chez captures
;; the slot in the foreign-call return path, before collect-safe reactivation or
;; later Scheme/native work can overwrite it.
;;
;; Select from the compiler target, not this process's machine-type: cross-image
;; builds rebind #%$target-machine while the build host remains unchanged. An
;; unrecognized target fails during expansion rather than guessing a nearby ABI.
(define-syntax jolt-ffi-native-error-convention-case
  (lambda (x)
    (syntax-case x ()
      ((_ get-last-error-form errno-form)
       (case (eval '(#%$target-machine))
         ((i3nt ti3nt a6nt ta6nt arm64nt tarm64nt)
          #'get-last-error-form)
         ((i3le ti3le a6le ta6le
           ppc32le tppc32le arm32le tarm32le
           arm64le tarm64le rv64le trv64le la64le tla64le
           i3osx ti3osx a6osx ta6osx
           ppc32osx tppc32osx arm64osx tarm64osx
           ;; Portable bytecode makes foreign calls through libffi, and Chez's
           ;; ffi.c saves errno after the call on every OS (GetLastError only on
           ;; Windows, and only when asked). The target names no OS, so errno is
           ;; the one convention that holds wherever a pb image runs.
           pb tpb pb32l tpb32l pb32b tpb32b pb64l tpb64l pb64b tpb64b)
          #'errno-form)
         (else
          ;; assertion-violation, not error: this file redefines error at top
          ;; level, and under compile-file that binding has no value while
          ;; this transformer runs, so a plain call reported "variable error
          ;; is not bound" instead of the message below.
          (assertion-violation 'jolt-ffi-native-error-convention-case
                               "unsupported target machine"
                               (eval '(#%$target-machine)))))))))

(define-syntax jolt-ffi-native-error-procedure
  (lambda (x)
    (syntax-case x ()
      ((_ (conv ...) name args res)
       #'(jolt-ffi-native-error-convention-case
           (sa-foreign-procedure-native-error
            __get_last_error (conv ...) name args res)
           (sa-foreign-procedure-native-error
            __errno (conv ...) name args res))))))

;; Errno comes from the location accessor rather than Chez's native-error
;; convention above, which needs a literal foreign-procedure whose load-time
;; relocation aborts the boot where the symbol is absent, as on Windows.
(define io-errno-loc
  (or (jolt-foreign-proc-safe "__error" '() 'void*)
      (jolt-foreign-proc-safe "__errno_location" '() 'void*)
      (jolt-foreign-proc-safe "__errno" '() 'void*)))
;; (io-call+errno (c-fn arg ...)) -> (values result errno), errno 0 where this
;; host has no accessor. For a plain (not collect-safe) libc call whose failure
;; is told apart by errno. A read after the call has returned is not enough: a
;; guard allocates, and an allocation, or a collect rendezvous with another
;; thread, can make libc calls on this thread. Two mkdir races in 2,900 lost
;; EEXIST that way and reported ENOMEM (jolt-lang/jolt#1529). So the thread's
;; errno address is taken first, and the call and the read sit inside
;; disable-interrupts, which holds off the collect request. The operator and
;; operands are evaluated before interrupts go off, and a raise from the call
;; itself (a foreign procedure refusing an argument's type) re-enables them on
;; its way out: left disabled, nothing would collect again and the timer ticks
;; that preempt fibers would stop. The handler is installed before the call and
;; the errno read sits inside it, so nothing runs between the two. Same three
;; accessor spellings process.ss uses: Darwin/BSD, glibc/musl, then bionic.
(define-syntax io-call+errno
  (syntax-rules ()
    ((_ (f arg ...))
     (io-call+errno-run f arg ...))))
(define-syntax io-call+errno-run
  (lambda (x)
    (syntax-case x ()
      ((_ f arg ...)
       (with-syntax (((t ...) (generate-temporaries #'(arg ...))))
         #'(let ((fp f) (t arg) ...)
             (let ((loc (and io-errno-loc (io-errno-loc))))
               (disable-interrupts)
               (call-with-values
                 (lambda ()
                   (with-exception-handler
                     (lambda (c) (enable-interrupts) (raise-continuable c))
                     (lambda ()
                       (let* ((r (fp t ...))
                              (err (if loc (sa-foreign-ref 'int loc 0) 0)))
                         (values r err)))))
                 (lambda (r err)
                   (enable-interrupts)
                   (values r err))))))))))

;; --- how many processors can this process use ---------------------------------
;; Backs jolt.host/available-processors, which Runtime.availableProcessors and
;; pmap's look-ahead window read. Each host is asked the question the JVM asks
;; there, not merely "how many CPUs exist":
;;
;;   - Linux: sched_getaffinity, so a process pinned with taskset or confined to
;;     a cpuset sees only the CPUs it may actually run on. This is what the JVM
;;     and nproc report; sysconf(_SC_NPROCESSORS_ONLN) would name the whole
;;     machine regardless of the mask.
;;   - Darwin: sysctlbyname("hw.logicalcpu"), there being no affinity API.
;;   - Windows: NUMBER_OF_PROCESSORS, which the OS always sets.
;;
;; sysconf is the last resort for other POSIX hosts. _SC_NPROCESSORS_ONLN is a
;; per-libc number rather than a standard one (84 on glibc and musl, 58 on the
;; BSDs), and an unrecognised name yields -1, so both are tried and an
;; out-of-range answer is rejected.
;;
;; A cgroup CPU quota (`docker --cpus=2` on a 16-core host) is NOT honoured: the
;; JVM's container support divides quota by period and would say 2 where this
;; says 16. Tracked as a divergence (jolt-j4sd).
;;
;; Resolved once on first call, not at load time — in a built binary top-level
;; forms run during heap build on every startup, and this is a syscall.
(define cpu-count-getaffinity (jolt-foreign-proc-safe "sched_getaffinity" '(int size_t u8*) 'int))
(define cpu-count-sysctlbyname (jolt-foreign-proc-safe "sysctlbyname" '(string u8* u8* void* size_t) 'int))
(define cpu-count-sysconf (jolt-foreign-proc-safe "sysconf" '(int) 'long))
(define (cpu-count-sane n) (and n (exact? n) (fx>? n 0) (fx<=? n 4096) n))
;; cpu_set_t is 1024 bits; the kernel fills as many bytes as it has CPUs for.
(define (cpu-count-from-affinity)
  (and cpu-count-getaffinity
       (guard (e (#t #f))
         (let ((mask (make-bytevector 128 0)))
           (and (fx=? 0 (cpu-count-getaffinity 0 128 mask))
                (let loop ((i 0) (n 0))
                  (if (fx=? i 128)
                      (cpu-count-sane n)
                      (loop (fx+ i 1) (fx+ n (bitwise-bit-count (bytevector-u8-ref mask i)))))))))))
(define (cpu-count-from-sysctl)
  (and cpu-count-sysctlbyname
       (guard (e (#t #f))
         (let ((out (make-bytevector 4 0))
               (len (make-bytevector 8 0)))
           (bytevector-u64-native-set! len 0 4)
           (and (fx=? 0 (cpu-count-sysctlbyname "hw.logicalcpu" out len 0 0))
                (cpu-count-sane (bytevector-u32-native-ref out 0)))))))
(define (cpu-count-from-sysconf)
  (and cpu-count-sysconf
       (guard (e (#t #f))
         (or (cpu-count-sane (cpu-count-sysconf 84))
             (cpu-count-sane (cpu-count-sysconf 58))))))
(define (cpu-count-from-env)
  (let ((v (getenv "NUMBER_OF_PROCESSORS")))
    (and v (cpu-count-sane (string->number v)))))
(define cpu-count-cached #f)
(define (jolt-available-processors)
  (or cpu-count-cached
      (let ((n (or (cpu-count-from-affinity)
                   (cpu-count-from-sysctl)
                   (cpu-count-from-sysconf)
                   (cpu-count-from-env)
                   1)))                      ; never 0: callers size windows with it
        (set! cpu-count-cached n)
        n)))

;; --- heap ceiling -----------------------------------------------------------
;; The JVM always has one. MaxHeapSize defaults to 25% of physical RAM
;; (MaxRAMPercentage), reads a container's limit rather than the host's
;; (UseContainerSupport), and throws OutOfMemoryError rather than exceed it —
;; measured on a 7.63GB machine: MaxHeapSize 1.91GB, InitialHeapSize 124MB.
;;
;; Chez has no equivalent. Nothing bounds the heap, so a workload that outgrows
;; the machine is killed by the kernel: SIGKILL, no diagnostic, no stack, and an
;; empty log because the kill denies the process a flush. That is the worst
;; failure mode available, and diagnosing one instance of it (malli's conformance
;; suite reaching 6.9GB on a 7GB machine) took a full session.
;;
;; So jolt takes the JVM's contract. collect-request-handler is where it lands:
;; Chez calls it when it wants a collection, and its default is
;; (lambda () (collect)), which chooses a generation on its own schedule and
;; SKIPS the maximum generation unless live has doubled since the last one
;; (collect-maximum-generation-threshold-factor, default 2). Under memory
;; pressure that deferral is precisely wrong, so:
;;   - below the soft mark: delegate to (collect), behaviour and cost unchanged
;;   - above it: force the max-generation collection the schedule would defer
;;   - still above the ceiling after that: raise
;;
;; The message opens with "out of memory" deliberately: host-faults.ss maps that
;; to java.lang.OutOfMemoryError, so (catch OutOfMemoryError e …) works the way
;; it does on the JVM instead of the error arriving as something unrecognised.
;;
;; JOLT_MAX_HEAP overrides the default the way -Xmx does: an integer of bytes
;; with an optional k/m/g suffix, or 0/off/none for unbounded, which is the
;; behaviour every release before 0.8.5 had.
(define heap-sysconf (jolt-foreign-proc-safe "sysconf" '(int) 'long))
;; A plausible physical-memory reading: at least 128MB, under 16TB. Anything
;; outside that is a failed syscall or a constant that means something else on
;; this platform, and the caller falls through to the next source.
(define (heap-bytes-sane n)
  (and n (exact? n) (> n (* 128 1024 1024)) (< n (* 16 1024 1024 1024 1024)) n))
;; (_SC_PAGESIZE . _SC_PHYS_PAGES) per platform — 30/85 on glibc, 29/200 on
;; Darwin, 39/98 on bionic (Android numbers its sysconf names differently).
;; Tried in turn and sanity-checked, exactly as cpu-count-from-sysconf does
;; for _SC_NPROCESSORS_ONLN; a pair that means something else on the running
;; platform fails the check rather than answering with a wrong reading.
(define (heap-phys-from-sysconf)
  (and heap-sysconf
       (guard (e (#t #f))
         (let try ((pairs '((30 . 85) (29 . 200) (39 . 98))))
           (and (pair? pairs)
                (let ((ps (heap-sysconf (caar pairs)))
                      (np (heap-sysconf (cdar pairs))))
                  (or (and (exact? ps) (exact? np) (> ps 0) (> np 0)
                           (heap-bytes-sane (* ps np)))
                      (try (cdr pairs)))))))))
;; A cgroup memory limit, which is what the JVM's container support reads: v2
;; first, then v1. "max" (v2) or an absurd sentinel (v1 uses a near-word-max
;; value for "unlimited") both fall through as no limit.
(define (heap-cgroup-limit)
  (guard (e (#t #f))
    (let loop ((fs '("/sys/fs/cgroup/memory.max"
                     "/sys/fs/cgroup/memory/memory.limit_in_bytes")))
      (and (pair? fs)
           (or (and (file-exists? (car fs))
                    (let ((n (string->number
                               (let* ((s (read-file-string (car fs)))
                                      (t (if (string? s) s "")))
                                 (let strip ((i 0))
                                   (cond ((>= i (string-length t)) "")
                                         ((char-numeric? (string-ref t i))
                                          (let scan ((j i))
                                            (if (and (< j (string-length t))
                                                     (char-numeric? (string-ref t j)))
                                                (scan (+ j 1))
                                                (substring t i j))))
                                         (else (strip (+ i 1))))))))) 
                      (heap-bytes-sane n)))
               (loop (cdr fs)))))))
;; JOLT_MAX_HEAP: "2g", "512m", "1048576", "0"/"off"/"none". Returns bytes, the
;; symbol 'off, or #f when unset/unparseable (fall back to the default).
;; A byte size from the environment the way the JVM spells one (-Xmx4g): digits
;; with an optional k/m/g suffix. 'off for 0/off/none where OFF-OK?, #f when
;; unset; any other spelling is a configuration error, raised by name rather than
;; quietly running with a default the user did not ask for.
(define (env-bytes name off-ok?)
  (let ((v (getenv name)))
    (and v (> (string-length v) 0)
         (let* ((t (string-downcase v))
                (n (string-length t))
                (last (string-ref t (- n 1)))
                (mult (case last ((#\k) 1024) ((#\m) 1048576) ((#\g) 1073741824) (else 1)))
                (digits (if (= mult 1) t (substring t 0 (- n 1))))
                (num (string->number digits)))
           (cond
             ((and off-ok? (member t '("0" "off" "none"))) 'off)
             ((and num (exact? num) (integer? num) (> num 0)) (* num mult))
             (else (gc-config-error name v "a size like 512m or 4g")))))))
;; A number from the environment within [LO, HI] (a percentage or a ratio), #f
;; when unset.
(define (env-number name lo hi what)
  (let ((v (getenv name)))
    (and v (> (string-length v) 0)
         (let ((num (string->number v)))
           (if (and num (real? num) (<= lo num hi))
               num
               (gc-config-error name v what))))))
(define (gc-config-error name v what)
  ;; not worded "out of memory": host-faults.ss would classify it as one
  (error 'jolt (string-append name "=" v " is not valid: expected " what ".")))
(define (heap-from-env) (env-bytes "JOLT_MAX_HEAP" #t))
;; An on/off switch from the environment: unset, "", "0", "false" and "off" are
;; off, anything else on. Read where it is used, never cached at load: rt.ss is
;; loaded into the heap at build time, and the switch belongs to the process.
(define (jolt-env-flag? name)
  (let ((v (getenv name)))
    (and v (not (member (string-downcase v) '("" "0" "false" "off"))))))
;; JOLT_WARNINGS=1: the runtime's own warnings about the process — a library
;; claiming a class this jolt provides, a duplicated native symbol, a
;; data-reader namespace that failed to load. Off by default: they go to the
;; error port, which belongs to the program (a full-screen TUI cannot have them
;; interleaved with its frames, and cannot intercept them either), so the
;; runtime writes there only when asked (#1292).
;; Errors, uncaught-exception reports and anything the program prints itself
;; are not warnings and are unaffected.
(define (jolt-warnings?) (jolt-env-flag? "JOLT_WARNINGS"))
;; JOLT_MAX_RAM_PERCENTAGE (default 25) of the smaller of physical RAM and any
;; cgroup limit, the JVM's -XX:MaxRAMPercentage and its default. #f when neither can be read, which leaves jolt unbounded
;; rather than guessing a ceiling that could break a working program.
(define (heap-default-ceiling)
  (let* ((phys (heap-phys-from-sysconf))
         (cg (heap-cgroup-limit))
         (base (cond ((and phys cg) (min phys cg)) (phys phys) (cg cg) (else #f))))
    (and base
         (let ((pct (or (env-number "JOLT_MAX_RAM_PERCENTAGE" 0.01 100 "a percentage of RAM, 0-100") 25)))
           (exact (floor (* base (/ (inexact pct) 100))))))))
(define jolt-heap-ceiling-bytes #f)      ; #f until installed; #f = unbounded
(define jolt-gc-policy-installed? #f)
(define (jolt-heap-max-bytes) jolt-heap-ceiling-bytes)
;; Runtime.totalMemory and freeMemory (java/process.ss), on maxMemory's footing:
;; the runtime's own memory -- the boot image and gc-boot-overhead -- left out,
;; and freeMemory is what of that total the heap does not use. The JVM never
;; commits past -Xmx, so totalMemory <= maxMemory there by construction. Chez
;; takes memory from the OS in chunks of 128 segments (2MB) and returns only
;; chunks left wholly empty, so under a ceiling of a few MB the chunks the live
;; data straddles can add up past it: 6.4MB held for 3MB live under 4m. That
;; slack is the allocator's, like gc-boot-overhead, and the total is capped at
;; the ceiling as the JVM's is. Before the policy installs only
;; the image is known, and there is no ceiling.
(define (jolt-heap-total-bytes)
  (let ((t (if jolt-gc-policy-installed?
               (gc-heap-bytes (gc-total-bytes))
               (max 0 (- (sa-total-memory-bytes) (sa-static-memory-bytes))))))
    (if jolt-heap-ceiling-bytes (min t jolt-heap-ceiling-bytes) t)))
(define (jolt-heap-free-bytes)
  (max 0 (- (jolt-heap-total-bytes)
            (max 0 (- (sa-bytes-allocated) (sa-static-memory-bytes))))))
;; The ceiling bounds the program's heap, not the boot image: -Xmx leaves out
;; the JVM's code cache and metaspace, and the boot image (Chez's static
;; generation: the compiled runtime and stdlib) is jolt's equivalent. Counting
;; it, JOLT_MAX_HEAP=256m gave 0.8.12's programs ~196MB and 0.8.31's ~163MB,
;; as the image grew from 60MB to 93MB, and a 96m ceiling could not hold the
;; runtime at all. Chez's own counters include the image, so the policy
;; compares them against GC-HEAP-LIMIT, the ceiling plus the image measured at
;; install; what is reported (maxMemory, totalMemory, the GC log, error
;; messages) leaves it out.
(define gc-boot-bytes 0)
;; What Chez holds from the OS beyond its objects when the policy installs: the
;; segment tables, the oblist, the unfilled ends of the chunks the image loaded
;; into (~16MB with the image at 96MB, and no collection gives it back). It is
;; the runtime's like the image is, but sa-total-memory-bytes counts it, so a
;; total compared with the ceiling as it stood read 16MB over a 4m one before
;; the program allocated a byte: Runtime.totalMemory answered 21MB against a
;; maxMemory of 4MB, and every collection under a small ceiling was forced full.
;; gc-total-bytes leaves it out, which puts the total on the same footing as
;; sa-bytes-allocated and gc-heap-limit.
(define gc-boot-overhead 0)
(define (gc-total-bytes) (max 0 (- (sa-total-memory-bytes) gc-boot-overhead)))
(define (gc-max-total-bytes) (max 0 (- (sa-max-memory-bytes) gc-boot-overhead)))
(define heap-ceiling-min (* 2 1024 1024))   ; the JVM's: -Xmx1m is refused, 2m starts
(define gc-heap-limit #f)                ; ceiling + gc-boot-bytes; #f = unbounded
(define (gc-heap-bytes b) (max 0 (- b gc-boot-bytes)))
;; The ceiling JOLT_MAX_HEAP asks for, else the default; #f for none.
(define (heap-ceiling-wanted)
  (let ((env (heap-from-env)))
    (cond ((eq? env 'off) #f)
          ((and env (number? env)) env)
          (else (heap-default-ceiling)))))
(define (jolt-install-gc-policy!)
  (set! jolt-gc-policy-installed? #t)
  (let* ((ceiling (heap-ceiling-wanted)))
    ;; A ceiling under the runtime's own live heap cannot be satisfied: the
    ;; program would raise before reaching its entry point, from inside
    ;; namespace initialization, which reads as a mysterious failure rather
    ;; than a bad setting. The JVM refuses the equivalent outright ("Too small
    ;; maximum heap" for `java -Xmx1m`), so say so plainly and name a floor.
    ;; Deliberately NOT worded "out of memory": this is a configuration error,
    ;; and host-faults.ss would otherwise classify it as OutOfMemoryError.
    ;; No collection has run yet, so the heap still holds the boot's garbage
    ;; (163MB against 62MB live): collect before refusing, or a 150m ceiling --
    ;; and the default one in a 512MB container -- reads as under the runtime.
    (set! gc-boot-bytes (sa-static-memory-bytes))
    ;; With the boot image left out, a built program holds next to nothing at
    ;; this point, so the live-heap check alone let a 1k ceiling start. Refuse
    ;; under the JVM's own floor: `java -Xmx1m` is "Too small maximum heap",
    ;; -Xmx2m starts.
    (when (and ceiling (< ceiling heap-ceiling-min))
      (error 'jolt
             (string-append
               "JOLT_MAX_HEAP is too small: asked for " (number->string ceiling)
               " bytes, and the smallest ceiling is " (number->string heap-ceiling-min)
               " (2m), as for -Xmx. Raise it, or JOLT_MAX_HEAP=off for no ceiling.")))
    (when (and ceiling (<= ceiling (gc-heap-bytes (sa-bytes-allocated))))
      (sa-gc-collect))
    (when (and ceiling (<= ceiling (gc-heap-bytes (sa-bytes-allocated))))
      (error 'jolt
             (string-append
               "JOLT_MAX_HEAP is smaller than the runtime's own live heap: asked for "
               (number->string ceiling) " bytes, already using "
               (number->string (gc-heap-bytes (sa-bytes-allocated)))
               ". Give it at least twice that, or JOLT_MAX_HEAP=off for no ceiling.")))
    (set! gc-boot-overhead (max 0 (- (sa-total-memory-bytes) (sa-bytes-allocated))))
    (set! jolt-heap-ceiling-bytes ceiling)
    (set! gc-heap-limit (and ceiling (+ ceiling gc-boot-bytes)))
    (set! gc-oom-deferred?
      (and ceiling (sa-gc-install-after-rendezvous! jolt-check-limits!)))
    (gc-nursery-setup! ceiling)
    (gc-overhead-setup!)
    ;; The hook itself is target-specific, so it goes through the adapter
    ;; (sa-gc-install-after-collect!): this file is portable and the natives that
    ;; hook collection are blocklisted here for exactly that reason. A target that
    ;; cannot hook collection answers #f, and then jolt is unbounded as it was
    ;; before 0.8.5, with a fixed nursery — so the ceiling is forgotten rather
    ;; than reported, keeping Runtime.maxMemory honest.
    (let* ((limit gc-heap-limit)
           (soft (and ceiling (+ gc-boot-bytes (exact (floor (* ceiling 3/4)))))))
      ;; a burst that defers collection (sa-call-deferring-collections) stops
      ;; at the ceiling's soft limit, where the policy starts collecting
      ;; everything
      (when soft (sa-gc-defer-cap! soft))
      ;; a placeholder until the first collection measures it (below)
      (set! gc-live-after-full (sa-bytes-allocated))
      (set! gc-log? (jolt-env-flag? "JOLT_GC_LOG"))
      (jolt-gc-stall-setup!)
      (unless (sa-gc-install-after-collect!
                (lambda (collect-full!)
                  ;; The live baseline the nursery bound and the old-generation
                  ;; growth limit are sized from. Read before any collection it
                  ;; counted the boot's garbage (155MB for 62MB live) and both
                  ;; ran 2.5x loose until a full collection replaced it; after
                  ;; this collection's young pass, it is what survived.
                  (unless gc-live-measured?
                    (set! gc-live-measured? #t)
                    (set! gc-live-after-full (sa-bytes-allocated)))
                  (set! gc-full-this-time #f)
                  (set! gc-full-ms-this-time 0)
                  (set! gc-oom-pending #f)
                  (gc-collect-old-when-grown! collect-full!)
                  (when limit (gc-enforce-ceiling! soft limit collect-full!)))
                (lambda (gc-ns elapsed-ns)
                  ;; the nursery answers for young collections only: a full one
                  ;; the policy forced in the same hook is the old generations'
                  ;; cost (gc-old-factor), and counting it here grew the nursery
                  ;; to 1GB, where a young collection cost 10x one at 256MB
                  (gc-size-nursery! (max 0 (- gc-ns (* gc-full-ms-this-time 1000000))) elapsed-ns)
                  (set! gc-deep-stack-trip #f)
                  (when gc-log? (gc-log-line gc-ns elapsed-ns))
                  (when limit (gc-check-overhead! gc-ns elapsed-ns limit))))
        (set! jolt-heap-ceiling-bytes #f)
        (set! gc-heap-limit #f))))
  ;; the stack limit's default is sized from the ceiling in force
  (jolt-stack-limit-heap-ceiling-changed!))

;; --- stack depth limit ----------------------------------------------------------
;; Chez has no stack overflow. A stack that outgrows its segment moves the frames
;; below into a heap object and carries on (sa-current-stack-bytes), so a runaway
;; non-tail recursion -- (defn f [x] (inc (f x))) -- allocated ~250MB/s until the
;; heap ceiling or the kernel stopped it. The JVM throws StackOverflowError at
;; 10-20k frames; jolt does too, but past a limit of its own, far deeper than the
;; JVM's, because deep recursion is cheap here (ten million plain frames is ~0.4s
;; and ~100MB) and code that relies on it should keep working.
;;
;; A stack is not reserved: it takes segments as it deepens, and the default is
;; only where that stops. 64MB (jolt-stack-limit-floor) is allowed whatever the
;; heap; past that a stack may grow to an eighth of the memory the process may use,
;; up to 1GB (jolt-stack-limit-cap): 1GB under an 8GB ceiling, 512MB under 4GB.
;; Never past 80% of that memory, which is the tighter in a heap under 80MB.
;;
;; An eighth, because a runaway's process peaks at about six times the limit: the
;; frames, what hangs off them, and the collector's copy. Any larger and it meets
;; the heap ceiling first, as an OutOfMemoryError. 1GB, because a runaway takes
;; 1-3s to fill it and time grows with the limit; the 80% alone, Guile's rule, was
;; 6.8GB on a 32GB machine and took a minute and more (#2408). 64MB alone was too
;; little: correct programs recurse 8 million frames deep. 1GB holds ~125 million
;; of the smallest frames, 30-45 million of a typical closure's, or ~320 thousand
;; nested trys at ~3KB each (sa-current-stack-bytes).
;;
;; The memory the process may use is the heap ceiling when one is in force
;; (JOLT_MAX_HEAP, 25% of RAM or of a cgroup limit by default), since the stack's
;; segments are heap objects and count against it: a limit above it would never
;; be reached, the recursion meeting the ceiling first as an OutOfMemoryError.
;; With no ceiling (JOLT_MAX_HEAP=off) it is RLIMIT_AS if that is finite, else
;; RLIMIT_DATA, else physical RAM. Applied to each thread's stack separately.
;;
;; The default follows the ceiling actually in force whichever is installed
;; first: jolt-install-gc-policy! tells the stack limit when it sets or drops
;; one (jolt-stack-limit-heap-ceiling-changed!), and an explicit
;; JOLT_STACK_LIMIT is left alone.
;;
;; JOLT_STACK_LIMIT overrides it: bytes with an optional k/m/g suffix (512m, 2g),
;; or -1, 0, off or none for no limit, which is what every release before this
;; one did. Any other spelling is refused at startup by name, like
;; JOLT_MAX_HEAP's.
;;
;; The check costs nothing per call. A thread recursing without bound allocates
;; stack segments, so it keeps tripping collections, and after each one every
;; thread that took part measures its own stack (the adapter's
;; sa-gc-install-after-rendezvous!). Over the limit, it throws
;; java.lang.StackOverflowError -- an Error, so (catch Exception e) lets it
;; through -- from that safe point, on that thread, and the unwind gives the
;; stack back. Being checked at collections, a stack can pass the limit by up to
;; one nursery's worth of segments before it is seen, so a stack past a quarter of
;; its limit holds the nursery to that quarter, or to its floor (gc-deep-stack-trip).
;;
;; Where none of these can be read (Windows with no heap ceiling has neither
;; getrlimit nor sysconf) the default is 256MB (jolt-stack-limit-unknown).
(define jolt-stack-limit-floor (* 64 1024 1024))
(define jolt-stack-limit-cap (* 1024 1024 1024))
(define jolt-stack-limit-unknown (* 256 1024 1024))
(define jolt-stack-limit-bytes #f)       ; #f = no limit (or not installed)
(define jolt-stack-limit-defaulted? #f)  ; the limit is the default, not the env's
(define (jolt-stack-limit) jolt-stack-limit-bytes)
;; N bytes, or #f for none. Without the hook nothing would enforce a limit, so
;; then it reads back as none rather than as one that is not there.
(define (jolt-stack-limit-set! n)
  (set! jolt-stack-limit-defaulted? #f)
  (set! jolt-stack-limit-bytes
    (and n (sa-gc-install-after-rendezvous! jolt-check-limits!) n)))
;; "-1", "0", "off", "none" (any case) -> 'off; digits with an optional k/m/g suffix -> bytes; anything else #f.
(define (jolt-stack-limit-parse v)
  (let* ((t (string-downcase v))
         (n (string-length t)))
    (cond
      ((member t '("-1" "0" "off" "none")) 'off)
      ((fx=? n 0) #f)
      (else
       (let* ((mult (case (string-ref t (fx- n 1))
                      ((#\k) 1024) ((#\m) 1048576) ((#\g) 1073741824) (else 1)))
              (digits (if (= mult 1) t (substring t 0 (fx- n 1)))))
         (and (fx>? (string-length digits) 0)
              (let loop ((i 0))
                (or (fx=? i (string-length digits))
                    (and (char<=? #\0 (string-ref digits i) #\9) (loop (fx+ i 1)))))
              (let ((num (string->number digits)))
                (and (> num 0) (* num mult)))))))))
;; JOLT_STACK_LIMIT: bytes, 'off, or #f when unset.
(define (jolt-stack-limit-from-env)
  (let ((v (getenv "JOLT_STACK_LIMIT")))
    (and v
         (or (jolt-stack-limit-parse v)
             (gc-config-error "JOLT_STACK_LIMIT" v "a size like 512m or 4g, or -1/0/off/none for no limit")))))
;; The default for a heap ceiling, else for the first finite limit among RLIMIT_AS,
;; RLIMIT_DATA and physical RAM: an eighth of it between the floor and the cap,
;; and no more than 80% of it.
(define (jolt-stack-limit-default heap as data phys)
  (let ((base (or heap as data phys)))
    (if base
        (min (quotient (* base 4) 5)
             (max jolt-stack-limit-floor
                  (min jolt-stack-limit-cap (quotient base 8))))
        jolt-stack-limit-unknown)))
;; getrlimit's soft limit for RESOURCE ('as or 'data) in bytes, #f when it is
;; unlimited or unreadable. struct rlimit is two rlim_t: 64-bit on a 64-bit host,
;; an unsigned long (32-bit) on 32-bit Linux. The numbers are per kernel:
;; RLIMIT_DATA is 2 on Linux and Darwin alike, RLIMIT_AS 9 on Linux (glibc, musl,
;; bionic) and 5 on Darwin. RLIM_INFINITY is all ones on Linux and 2^63-1 on
;; Darwin; both read as unlimited, along with anything past 2^62 bytes.
(define jolt-getrlimit (jolt-foreign-proc-safe "getrlimit" '(int u8*) 'int))
(define (jolt-rlimit-bytes resource)
  (and jolt-getrlimit
       (not (eq? (sa-os-family) 'windows))
       (guard (e (#t #f))
         (let ((code (case resource
                       ((data) 2)
                       ((as) (if (eq? (sa-os-family) 'macos) 5 9))
                       (else #f)))
               (buf (make-bytevector 16 0)))
           (and code
                (fx=? 0 (jolt-getrlimit code buf))
                (let ((cur (if (fx>? (fixnum-width) 32)
                               (bytevector-u64-native-ref buf 0)
                               (bytevector-u32-native-ref buf 0))))
                  (and (> cur 0) (< cur (expt 2 62)) (not (= cur #xFFFFFFFF)) cur)))))))
;; Process start (the launchers, next to jolt-install-gc-policy!): read the
;; environment and the limits of the process actually running, never the build's.
(define (jolt-install-stack-limit!)
  (let ((env (jolt-stack-limit-from-env)))
    (cond ((eq? env 'off) (jolt-stack-limit-set! #f))
          (env (jolt-stack-limit-set! env))
          (else (jolt-stack-limit-install-default!)))))
;; The default, from the heap ceiling in force now.
(define (jolt-stack-limit-install-default!)
  (jolt-stack-limit-set!
    (jolt-stack-limit-default (if jolt-gc-policy-installed?
                                  jolt-heap-ceiling-bytes
                                  (heap-ceiling-wanted))
                              (jolt-rlimit-bytes 'as)
                              (jolt-rlimit-bytes 'data)
                              ;; a container's limit under its host's RAM, as
                              ;; heap-default-ceiling reads them
                              (let ((phys (heap-phys-from-sysconf))
                                    (cg (heap-cgroup-limit)))
                                (if (and phys cg) (min phys cg) (or phys cg)))))
  (set! jolt-stack-limit-defaulted? #t))
;; Called by jolt-install-gc-policy! once its ceiling is settled: a defaulted
;; limit is recomputed against it. One set by JOLT_STACK_LIMIT, or none
;; installed yet, is left as it is.
(define (jolt-stack-limit-heap-ceiling-changed!)
  (when jolt-stack-limit-defaulted?
    (jolt-stack-limit-install-default!)))
;; The bytes of stack this thread holds when that is over the limit and has to be
;; reported, else #f. An overflow unwinds through every handler and finally on the way
;; out, and that allocates, so collections come while the stack is still over the
;; limit. The thread, or the fiber, keeps the depth it threw at (its throw state's
;; overflow), and is left alone until it comes back under the limit or grows past that
;; depth again (a finally or a catch that recurses).
(define (jolt-stack-over)
  (let ((limit jolt-stack-limit-bytes))
    (and limit
         (let* ((n (sa-current-stack-bytes))
                (s (virtual-register jolt-vreg-throw-state))
                (at (and (not (eq? s 0)) (jolt-throw-state-overflow s))))
           (when (and n (> n (quotient limit 4))) (gc-hold-nursery-for-stack! limit))
           (cond ((or (not n) (<= n limit)) (when at (jolt-throw-state-overflow-set! s #f)) #f)
                 ((or (not at) (> n (+ at (quotient limit 8)))) n)
                 (else #f))))))
(define (jolt-throw-stack-overflow! n)
  (jolt-throw-state-overflow-set! (jolt-current-throw-state) n)
  (jolt-throw-exhausted! "java.lang.StackOverflowError"
    (string-append
      "the stack limit of " (number->string jolt-stack-limit-bytes)
      " bytes was exceeded. Raise or disable it with"
      " JOLT_STACK_LIMIT=<n>[k|m|g] or JOLT_STACK_LIMIT=-1.")))
;; Throw the Error CLASS-NAME for memory that ran out. Its trace is resolved here,
;; at the throw, and kept as frames rather than as the continuation (rt.ss
;; jolt-remember-throw! keeps a k for every other throwable): the continuation IS
;; the overflowed stack, or a stack holding what filled the heap, and a caught
;; one held on to -- in a log, in *e, by the catch itself -- would keep all of it
;; alive. A caught OutOfMemoryError did, and the handler's next allocation ran out
;; again. The per-thread throw slots still take the k for the uncaught report,
;; and those are cleared when a catch completes.
;; The walk allocates and can be long, with the limit still passed: the depth is
;; raised for it (locks.ss), so no collection throws a second error inside the first,
;; and no preemption, kill or interrupt lands there.
(define (jolt-throw-exhausted! class-name message)
  (let ((t (make-jolt-ex-info-record class-name message jolt-nil jolt-nil 0))
        (site (jolt-site-snapshot)))
    (jolt-locks-enter!)
    (call/cc
      (lambda (k)
        (let ((recs (guard (e (#t '())) (jolt-continuation-recs/site k #f site))))
          (jolt-ex-info-record-capture-set! t (cons 'resolved recs)))))
    (set! gc-oom-pending #f)
    (jolt-locks-exit!)
    (jolt-throw t)))
;; Out of heap, found by the collector policy (gc-enforce-ceiling!,
;; gc-check-overhead!) with the world stopped: the message, tagged with the
;; thread that ran the collection. That thread throws it once the others are
;; running again, from jolt-check-limits!, since resolving a trace may take a
;; lock that a stopped thread holds. Each collection decides afresh.
(define gc-oom-pending #f)
(define gc-oom-deferred? #f)             ; the after-collection hook is installed
(define (gc-out-of-memory! message)
  (if gc-oom-deferred?
      (set! gc-oom-pending (cons (get-thread-id) message))
      (error 'jolt message)))
;; After each collection, on each thread. The stack first: a recursion over its
;; limit is a StackOverflowError even when it took the heap with it.
;;
;; This runs at whatever event check the thread happened to be at, and that can be in
;; the middle of the runtime's own work (fibers.ss jolt-may-throw-here?). Then it asks
;; again a few ticks on, and not at the next collection: a loop that allocates inside
;; the runtime, a recursion through `finally` or `binding` say, is there at nearly
;; every collection, and passed its limit twenty times over. A fiber carrier between two
;; fibers asks again too: the stack it has here is the scheduler's, and a fiber that is
;; switched out often is seldom the one running when a collection comes.
(define (jolt-check-limits!)
  (let* ((over (jolt-stack-over))
         (oom (and (not over)
                   (let ((p gc-oom-pending))
                     (and p (eqv? (car p) (get-thread-id)) (cdr p))))))
    (cond ((not (or over oom (jolt-between-fibers?))) (void))
          ((not (jolt-may-throw-here?))
           (jolt-tick-set! jolt-tick-slot-limit (jolt-fiber-preempt-retry-ticks)))
          (over (jolt-throw-stack-overflow! over))
          (else (jolt-throw-exhausted! "java.lang.OutOfMemoryError" oom)))))
;; The demand is cancelled first, which leaves the thread's timer as it was found.
(jolt-tick-client-set! jolt-tick-slot-limit
  (lambda ()
    (jolt-tick-set! jolt-tick-slot-limit 0)
    (jolt-check-limits!)))

;; The ceiling bounds the heap's TOTAL size, as -Xmx does on the JVM: the live
;; data, the nursery and the free memory the collector keeps
;; (gc-total-bytes, what Runtime.totalMemory answers), so totalMemory stays
;; under maxMemory. It bounded only the live data before, and a program near a
;; 4GB ceiling held 6.5GB. Three things keep the total under it:
;;   - the nursery is at most a quarter of the room left over the heap in use
;;     (gc-room-cap, below), so a program close to the limit allocates in small
;;     windows rather than past it;
;;   - the free memory Chez keeps after a collection (its heap-reserve-ratio,
;;     one free page per page in use by default) is cut to what fits;
;;   - a total over the limit forces a full collection, which returns the rest to
;;     the OS, with the same back-off as below;
;;   - under pressure -- the total plus the data in use, roughly what the next
;;     collection may copy, over the limit -- collections mark the older
;;     generations in place instead of copying them (sa-gc-tight!), and a young
;;     collection whose copies would not fit under the limit leaves generation 1
;;     for the full one; both go back to copying once that is under three
;;     quarters of the limit.
;; The out-of-memory error is unchanged: only live data that cannot fit raises.
;;
;; Above SOFT after a collection, force the FULL one a generational collector
;; defers; still above HARD after it, the heap cannot fit. Once a full collection
;; leaves the live set itself above SOFT, the next one waits until the heap has
;; used half the room left under HARD: forcing one after every young collection
;; copied gigabytes per nursery and ran nowhere (writ's prover, ~4GB live against
;; the 4GB default ceiling of a 16GB CI runner, sat for hours). The heap is still
;; bounded by HARD, and a live set that cannot fit still raises.
;;
;; Under SOFT the wait is a quarter of that room, not half. The forced collection
;; needs room of its own: a tight one still copies the nursery and the sparse
;; old segments (sa-collect-tight), and waiting for half the room put the first one at
;; 199MB of a 256MB ceiling with ~90MB to copy, peaking at 291MB. A quarter
;; still keeps a live set just under SOFT from collecting after every young
;; collection.
(define (gc-enforce-ceiling! soft hard collect-full!)
  (when (or (> (sa-bytes-allocated)
               (let ((room (- hard gc-live-after-full)))
                 (if (> gc-live-after-full soft)
                     (+ gc-live-after-full (quotient room 2))
                     (max soft (+ gc-live-after-full (quotient room 4))))))
            ;; the total is over: collect and give memory back at once -- unless
            ;; the last time did not get it under, and then not again until half
            ;; the room has been used since, the same back-off as the live data
            ;; above (at a quarter, writ's prover -- 3.9GB live under 4GB, where
            ;; in-place collection leaves the total over from fragmentation --
            ;; forced a 3.8s full collection every 135MB and ran 764s, not 520s)
            (and (> (gc-total-bytes) hard)
                 (or (not gc-total-stuck?)
                     (> (sa-bytes-allocated)
                        (+ gc-live-after-full (quotient (max 0 (- hard gc-live-after-full)) 2))))))
    ;; the reserve is what the collector keeps when it returns memory, which it
    ;; does DURING a full collection: fit it to the last live set first. And the
    ;; collection itself keeps objects in place: copying the old generations
    ;; needs a second copy's worth of room, which a heap at its ceiling lacks (a
    ;; 150MB-live program under 384m peaked at 402MB copying them).
    (gc-fit-reserve-to! hard gc-live-after-full)
    (let ((t0 (sa-real-time-ms)))
      (collect-full! (max 0 (- hard (sa-bytes-allocated))))
      (set! gc-full-ms-this-time (+ gc-full-ms-this-time (- (sa-real-time-ms) t0))))
    (set! gc-full-this-time 'ceiling)
    (set! gc-live-after-full (sa-bytes-allocated))
    (set! gc-total-stuck? (> (gc-total-bytes) hard))
    (when (> (sa-bytes-allocated) hard)
      (gc-out-of-memory!
             (string-append
               "out of memory: the heap ceiling of "
               (number->string (gc-heap-bytes hard))
               " bytes was exceeded (live "
               (number->string (gc-heap-bytes (sa-bytes-allocated)))
               "). Raise or disable it with JOLT_MAX_HEAP=<n>[k|m|g] or "
               "JOLT_MAX_HEAP=off."))))
  (gc-fit-reserve! hard)
  (let ((pressure (gc-copy-peak-bytes)))
    (cond ((and (not gc-tight?) (> pressure hard))
           (set! gc-tight? #t) (sa-gc-tight! hard))
          ((and gc-tight? (< pressure (quotient (* 3 hard) 4)))
           (set! gc-tight? #f) (sa-gc-tight! #f)))))
;; The most a copying collection can carry the heap to: the total held now plus
;; a copy of everything the program has allocated, since no source is freed
;; until the collection ends and survivors are at most the heap in use. The boot
;; image is in both terms' raw readings but is never copied, so it is counted
;; once, as in the limit. A copying collection only where this is under the
;; limit keeps it under by construction; the bound once used the live set the
;; last full collection measured instead of the heap in use, so a full
;; collection for heap growth -- which comes when the heap is twice that live
;; set -- copied ~70MB of survivors beside a 247MB total under a 287MB limit
;; and peaked 45MB over (jolt-ldlum). Counting the image twice had hidden it:
;; the ~96MB extra kept every collection near a ceiling in place.
(define (gc-copy-peak-bytes) (+ (gc-total-bytes) (gc-heap-bytes (sa-bytes-allocated))))
(define (gc-copy-may-pass? limit) (> (gc-copy-peak-bytes) limit))
;; --- the GC overhead limit ----------------------------------------------------
;; The JVM's answer to a heap that fits but only just (UseGCOverheadLimit, on by
;; default; G1CollectedHeap::update_gc_overhead_counter in the JDK): after each
;; collection, if collection has taken GCTimeLimit (98%) of the time over the
;; long term AND under GCHeapFreeLimit (2%) of the maximum heap is free, a counter
;; goes up, and any other collection resets it; at GCOverheadLimitThreshold (5) in
;; a row the program gets an OutOfMemoryError instead of running on at a crawl.
;; A live set that fits with a few percent to spare keeps running, as there. The
;; knobs: JOLT_GC_OVERHEAD_LIMIT=off (-XX:-UseGCOverheadLimit),
;; JOLT_GC_TIME_LIMIT (-XX:GCTimeLimit), JOLT_GC_HEAP_FREE_LIMIT
;; (-XX:GCHeapFreeLimit). Only under a heap ceiling: without one the heap grows.
(define gc-overhead-limit? #t)
(define gc-time-limit 98)
(define gc-heap-free-limit 2)
(define gc-overhead-threshold 5)
(define gc-overhead-count 0)
(define gc-long-gc 0.0) (define gc-long-el 0.0)   ; decayed sums, gc-time and elapsed
(define gc-share-long 0.0)                ; their ratio: the long-term share of time collecting
(define (gc-overhead-setup!)
  (let ((v (getenv "JOLT_GC_OVERHEAD_LIMIT")))
    (when (and v (member (string-downcase v) '("off" "0" "false" "none")))
      (set! gc-overhead-limit? #f)))
  (let ((t (env-number "JOLT_GC_TIME_LIMIT" 0 100 "a percentage from 0 to 100"))
        (f (env-number "JOLT_GC_HEAP_FREE_LIMIT" 0 100 "a percentage from 0 to 100")))
    (when t (set! gc-time-limit t))
    (when f (set! gc-heap-free-limit f))))
(define (gc-check-overhead! gc-ns elapsed-ns hard)
  (set! gc-long-gc (+ (* 0.9 gc-long-gc) gc-ns))
  (set! gc-long-el (+ (* 0.9 gc-long-el) elapsed-ns))
  (when (> gc-long-el 0) (set! gc-share-long (/ gc-long-gc gc-long-el)))
  (when gc-overhead-limit?
    (let ((free-pct (* 100 (/ (exact->inexact (max 0 (- hard (sa-bytes-allocated)))) (max 1 (gc-heap-bytes hard))))))
      (if (and (>= (* 100 gc-share-long) gc-time-limit) (< free-pct gc-heap-free-limit))
          (set! gc-overhead-count (+ gc-overhead-count 1))
          (set! gc-overhead-count 0))
      (when (>= gc-overhead-count gc-overhead-threshold)
        (set! gc-overhead-count 0)
        (gc-out-of-memory!
               (string-append
                 "out of memory: GC overhead limit exceeded: "
                 (number->string (exact (round (* 100 gc-share-long))))
                 "% of the time collecting, with "
                 (number->string (exact (round free-pct)))
                 "% of the heap ceiling of " (number->string (gc-heap-bytes hard))
                 " bytes free. Raise it with JOLT_MAX_HEAP=<n>[k|m|g], or turn the "
                 "limit off with JOLT_GC_OVERHEAD_LIMIT=off."))))))
(define gc-tight? #f)
(define gc-total-stuck? #f)                ; the last forced full left the total over
;; Keep only the free memory that fits: half the room over the heap in use, as a
;; ratio of it, never more than Chez's own 1:1. Chez applies the ratio to its
;; nonstatic segments only, so the ratio is of the heap without the boot image:
;; of the whole, a small ceiling beside a 96MB image kept next to nothing.
(define (gc-fit-reserve! hard) (gc-fit-reserve-to! hard (sa-bytes-allocated)))
(define (gc-fit-reserve-to! hard used)
  (sa-gc-reserve-ratio!
    (max 0 (min 1 (/ (max 0 (- hard used)) (* 2 (max 1 (gc-heap-bytes used))))))))

;; --- the nursery ---------------------------------------------------------------
;; How much a program allocates between two collections (the trip threshold)
;; decides what a young collection costs: it copies what is still live, and a
;; short window catches objects that would have died a moment later. At a fixed
;; 16MB, writ's prover spent 40% of its time collecting (122GB allocated, 7271
;; collections, ~100MB live at the end) and `jolt build`'s back end 60% (#1059,
;; fixed there by hand at 64MB); the JVM's young generation starts in the
;; hundreds of MB and is sized by the collector's own time share.
;;
;; So size it by the collector's time share, as the JVM does, but bounded by what
;; the program keeps. The knobs are the JVM's, spelled as environment variables:
;;
;;   JOLT_GC_TIME_RATIO=N (-XX:GCTimeRatio, default 9): the target share of time in
;;     collection is 1/(1+N), 10%. Above it the nursery doubles; under a quarter of
;;     it the nursery halves back.
;;   JOLT_MAX_HEAP_FREE_RATIO=P (-XX:MaxHeapFreeRatio, default 50): at most P% of
;;     the heap may be nursery headroom over the live data -- the heap live after
;;     the last full collection -- so the nursery grows to live*P/(100-P), 1x the
;;     live set by default. This is the footprint bound: a nursery is memory held
;;     on top of the program's data, and without it a loop with 40MB live ran in
;;     1.4GB for a 1.4x speedup (the JVM, which bounds its young generation by
;;     pause time instead, ran the same loop in 4.1GB).
;;   Growth past that bound is still allowed while collection takes more than
;;     twice the target: a program whose data is small but whose collections still
;;     dominate is exactly the one the nursery is for (writ's prover, 32% of its
;;     time collecting at 1x live, is not capped there). It takes three collections
;;     in a row AT the bound that all say so, since one reading is not evidence: at
;;     startup collections come milliseconds apart and the share spikes past 40%
;;     before the program has settled, which grew a 40MB-live loop's nursery to
;;     512MB. When the pressure drops the nursery comes back to the bound.
;;   JOLT_NEW_SIZE / JOLT_MAX_NEW_SIZE (-XX:NewSize / -XX:MaxNewSize): the floor
;;     (16MB) and the hard cap (1GB, and never over an eighth of the heap ceiling,
;;     so the nursery cannot be what pushes a small heap over it).
;;   JOLT_GC_TRIP_BYTES pins the nursery and turns all of this off.
;;
;; A program that allocates little never leaves the floor, so its footprint is what
;; it was at a fixed 16MB.
(define gc-trip-floor (* 16 1024 1024))
(define gc-trip-cap (* 1024 1024 1024))
(define gc-adaptive? #t)
;; The share of time spent collecting, recently: decayed SUMS of collection time
;; and elapsed time, and their ratio -- not an average of each collection's ratio,
;; which gives a collection 0.3ms after the last as much say as one 300ms after
;; it. The first collection after the policy is installed comes within a
;; millisecond of it and read 85%, and the average of ratios doubled the nursery
;; on it and again on the next, so a 9ms benchmark (bench/typed-records) ran in a
;; 42MB nursery, 1.3x slower on the release runner's x86 CPUs, whose caches a
;; 16MB one fits better. And, as the JVM's adaptive sizing waits for
;; AdaptiveSizePolicyReadyThreshold (5) collections, the size is not changed on
;; the program's say until five collections have been seen; the heap ceiling's
;; limit applies from the first.
(define gc-share-gc 0.0) (define gc-share-el 0.0)
(define gc-share 0.0)
(define gc-seen 0)
(define gc-ready-threshold 5)
(define gc-target-share 1/10)
(define gc-free-ratio 50)
(define gc-hot-at-bound 0)                ; consecutive dominating collections at the bound
(define (gc-nursery-setup! ceiling)
  (let ((pinned (env-bytes "JOLT_GC_TRIP_BYTES" #f))
        (floor (env-bytes "JOLT_NEW_SIZE" #f))
        (cap (env-bytes "JOLT_MAX_NEW_SIZE" #f))
        (ratio (env-number "JOLT_GC_TIME_RATIO" 1 1000 "a number from 1 to 1000"))
        (free (env-number "JOLT_MAX_HEAP_FREE_RATIO" 1 99 "a percentage from 1 to 99")))
    (when floor (set! gc-trip-floor floor))
    (when cap (set! gc-trip-cap cap))
    (when ratio (set! gc-target-share (/ 1 (+ 1 (exact ratio)))))
    (when free (set! gc-free-ratio (exact free)))
    (when ceiling (set! gc-trip-cap (min gc-trip-cap (quotient ceiling 8))))
    (set! gc-trip-cap (max gc-trip-floor gc-trip-cap))
    ;; The first window is the floor whatever the ceiling; the first collection
    ;; brings it down to the room the ceiling leaves (gc-size-nursery!). Startup
    ;; itself holds more than 2MB for a moment while -e or a script's code loads,
    ;; so a first window sized to a 2m ceiling's room collected in the middle of
    ;; that and raised out of memory on `jolt -e nil`.
    (cond
      (pinned (set! gc-adaptive? #f)
              (sa-gc-trip-bytes! pinned))
      (else (sa-gc-trip-bytes! gc-trip-floor)))))
;; Under a heap ceiling, at most a quarter of the room left over the heap in use,
;; so the nursery is never what carries the total past it. That beats the floor:
;; a collection needs room to copy the nursery's survivors, and a 16MB nursery
;; with 10MB of room carried a program 20MB over a 256MB ceiling. 1MB at least,
;; below which collections cost more than they save.
(define gc-room-min (* 1024 1024))
(define (gc-room-cap)
  (let ((c gc-heap-limit))
    (if c
        (max gc-room-min (quotient (max 0 (- c (sa-bytes-allocated))) 4))
        gc-trip-cap)))
(define (gc-max-trip)
  (let ((m (min gc-trip-cap (gc-room-cap))))
    (if gc-deep-stack-trip (min m gc-deep-stack-trip) m)))
;; The nursery's bound while some thread's stack is deep, #f otherwise. Copying a
;; deep stack reads as time spent collecting, which grows the nursery, and the
;; stack grows unseen by a nursery between two checks: a 256MB limit was passed
;; with 1.3GB held. Set by the threads after each collection (jolt-stack-over)
;; and dropped at the next once it has been applied.
(define gc-deep-stack-trip #f)
(define (gc-hold-nursery-for-stack! limit)
  (when (and jolt-gc-policy-installed? gc-adaptive?)
    (let ((trip (max gc-trip-floor (quotient limit 4))))
      (set! gc-deep-stack-trip trip)
      (when (> (sa-gc-trip-bytes) trip) (gc-set-trip! trip)))))
;; The footprint bound: live * P/(100-P), within [floor, cap]. Live is the
;; program's, without the boot image (gc-old-growth-limit says why): with it a
;; 4MB-live program's bound was ~90MB rather than the floor.
(define (gc-trip-limit)
  (min (gc-max-trip)
       (max gc-trip-floor
            (quotient (* (gc-heap-bytes gc-live-after-full) gc-free-ratio) (- 100 gc-free-ratio)))))
;; Growth past the bound is a bet that a bigger window lets more die young, and
;; it does not always pay: a program whose working set spans the window copies
;; more the bigger it is (writ's prover: 10.6ms a young collection at 256MB, 105ms
;; at 1GB, with ~130MB live; it runs fastest at its bound). So growth past the
;; bound -- and only that: growth up to it is what the bound is for -- is checked.
;; Eight collections after a doubling (two whole cycles of the generation-1
;; collection that comes every fourth trip), a share of time that ROSE by more
;; than a tenth over the eight before it sends the nursery back and holds it
;; there; a doubling that did not pay much is kept. The share is not monotonic in
;; the size -- a window pays only once most of it dies -- so a doubling that
;; hurts is followed by one jump to 8x the base before the hold (a loop
;; rebuilding 40MB each round runs 1.3x faster at 128MB than at its bound). The
;; hold lifts after 256 collections, in case the program has moved on. The
;; shares compared are plain sums over each window, not the smoothed average.
(define gc-probe-from #f)                 ; the size a growth left, while it is checked
(define gc-probe-share 0.0)
(define gc-probe-jumped? #f)
(define gc-growth-hold #f)                ; growth past the bound stops here while held
(define gc-hold-n 0)
(define gc-win-gc 0) (define gc-win-el 0) (define gc-win-n 0)
(define gc-win-min 8)
(define (gc-win-reset!) (set! gc-win-gc 0) (set! gc-win-el 0) (set! gc-win-n 0))
(define (gc-win-share) (if (> gc-win-el 0) (/ (exact->inexact gc-win-gc) gc-win-el) gc-share))
(define (gc-set-trip! n) (gc-win-reset!) (sa-gc-trip-bytes! n))
(define (gc-grow-past-bound! from to)
  (when (and (> to from) (>= gc-win-n gc-win-min) (or (not gc-growth-hold) (< from gc-growth-hold)))
    (set! gc-probe-from from) (set! gc-probe-share (gc-win-share)) (set! gc-probe-jumped? #f)
    (gc-set-trip! (if gc-growth-hold (min to gc-growth-hold) to))))
(define (gc-check-growth! gc-ns elapsed-ns)
  (set! gc-win-gc (+ gc-win-gc gc-ns)) (set! gc-win-el (+ gc-win-el elapsed-ns))
  (set! gc-win-n (+ gc-win-n 1))
  (when gc-growth-hold
    (set! gc-hold-n (+ gc-hold-n 1))
    (when (> gc-hold-n 256) (set! gc-growth-hold #f)))
  (when (and gc-probe-from (>= gc-win-n gc-win-min))
    (cond
      ((<= (gc-win-share) (* 1.1 gc-probe-share)) (set! gc-probe-from #f) (gc-win-reset!))
      ((and (not gc-probe-jumped?) (<= (* 8 gc-probe-from) (gc-max-trip))
            (or (not gc-growth-hold) (< (* 8 gc-probe-from) gc-growth-hold)))
       (set! gc-probe-jumped? #t)
       (gc-set-trip! (* 8 gc-probe-from)))
      (else
       (gc-set-trip! gc-probe-from)
       (set! gc-growth-hold gc-probe-from) (set! gc-hold-n 0)
       (set! gc-probe-from #f)))))
(define (gc-size-nursery! gc-ns elapsed-ns)
  (when (and gc-adaptive? (> elapsed-ns 0))
    (set! gc-share-gc (+ (* 0.7 gc-share-gc) gc-ns))
    (set! gc-share-el (+ (* 0.7 gc-share-el) elapsed-ns))
    (set! gc-share (/ gc-share-gc gc-share-el))
    (set! gc-seen (+ gc-seen 1))
    (gc-check-growth! gc-ns elapsed-ns)
    (let ((trip (sa-gc-trip-bytes)) (limit (gc-trip-limit)) (cap (gc-max-trip)))
      (set! gc-hot-at-bound
            (if (and (>= trip limit) (> gc-share (* 2 gc-target-share))) (+ gc-hot-at-bound 1) 0))
      (cond
        ;; the heap ceiling's room shrank under the nursery: follow it down now,
        ;; probe or not -- the ceiling comes before any bet on the nursery
        ((> trip cap) (set! gc-probe-from #f) (gc-set-trip! cap))
        ;; too few collections yet to say anything about the program
        ((< gc-seen gc-ready-threshold) #f)
        ;; a growth past the bound still being checked: leave it be
        (gc-probe-from #f)
        ;; under the floor for want of room, and the room is back: to the floor
        ((< trip (min cap gc-trip-floor)) (gc-set-trip! (min cap gc-trip-floor)))
        ;; collection still dominates at the bound, three times running: try past it
        ((and (>= gc-hot-at-bound 3) (< trip cap))
         (set! gc-hot-at-bound 0)
         (gc-grow-past-bound! trip (min cap (* 2 trip))))
        ;; over the target: grow up to the bound
        ((and (> gc-share gc-target-share) (< trip limit))
         (gc-set-trip! (min limit (* 2 trip))))
        ;; past the bound once the pressure that justified it is gone: come back
        ((and (> trip limit) (< gc-share gc-target-share))
         (gc-set-trip! (max limit (quotient trip 2))))
        ;; well under the target: give memory back
        ((and (< gc-share (/ gc-target-share 4)) (> trip gc-trip-floor))
         (gc-set-trip! (max gc-trip-floor (quotient trip 2))))))))
;; --- the older generations ---------------------------------------------------
;; The collector takes generation n every 4^n trips, so the older generations'
;; schedule is counted in nurseries: grow the nursery to 1GB and generation 1 is
;; collected every 4GB of allocation, generation 2 every 16GB, and whatever died
;; after reaching one of them waits that long. Measured: a program with ~100MB
;; live passed 12GB allocated between collections. It happened at the fixed 16MB
;; too, only slower -- writ's examples ran at 7.7GB resident for ~100MB of data.
;; So the old generations are also collected by HEAP GROWTH, the rule Go's GOGC
;; and the JVM's occupancy trigger use: once the heap is more than twice what was
;; live after the last full collection (and 64MB past it, so a tiny heap does not
;; collect constantly), collect everything and measure again. The footprint is
;; then bounded by the program's own live data, whatever the nursery.
;;
;; "Twice" is where it starts, not a constant. A full collection copies all the
;; live data, and a program that promotes a lot of medium-lived data reaches
;; twice its live set quickly: writ's prover (~150MB live) ran 263 of them, 47s of
;; its 56s collecting. So the growth allowed is sized by what the full
;; collections cost, as the nursery is by what young ones cost (and the JVM its
;; heap, GCTimeRatio): above the target share of the time since the previous one
;; the allowance grows by half, up to 8x live, and below a quarter of it shrinks
;; back toward 2x. A program with little churn keeps the tight bound.
(define gc-live-after-full 0)
(define gc-live-measured? #f)
(define gc-full-this-time #f)
(define gc-full-ms-this-time 0)
(define gc-old-factor 2.0)
(define gc-last-full-end-ms 0)
;; A full collection asked for by the program (System/gc, Runtime.gc,
;; jolt.host/gc-full!) measures the live set as the policy's own do, so what the
;; heap may grow by afterwards is sized from it rather than from whatever was live
;; at the policy's last full one. Raises what sa-gc-collect raises.
(define (jolt-collect-full!)
  (sa-gc-collect)
  (set! gc-live-after-full (sa-bytes-allocated)))
;; How far the heap may grow past the live set before the older generations are
;; collected: garbage promoted before then stays, so work that holds nothing can
;; raise the footprint by up to this (jolt.host/gc-old-growth-bytes).
;;
;; "Live" here is the program's: the boot image (gc-boot-bytes) is in Chez's
;; reading but is static, so no collection frees or copies any of it, and the
;; ceiling already leaves it out. Counted, it made the allowance the image's
;; size plus the program's live set rather than max(live, 64MB): ~90MB for a
;; 4MB-live `jolt -e`, more for a built app with a larger image. A server whose
;; sessions and caches outlive a few young collections -- most of them, at a
;; health check's allocation rate -- promoted them, and they piled up dead in
;; the oldest generation by that much before anything collected it (a 37MB-live
;; request loop held 108MB of it, reaching 162MB). The limit is still compared
;; against the raw reading, so the image is added back once.
(define (gc-old-growth-limit live)
  (let ((own (gc-heap-bytes live)))
    (+ gc-boot-bytes
       (max (exact (floor (* gc-old-factor own))) (+ own (* 64 1024 1024))))))
(define (gc-old-growth-bytes) (- (gc-old-growth-limit gc-live-after-full) gc-live-after-full))
(define (gc-collect-old-when-grown! collect-full!)
  (let ((live gc-live-after-full))
    (when (> (sa-bytes-allocated) (gc-old-growth-limit live))
      (let ((t0 (sa-real-time-ms)))
        ;; tight (in place) when copying might not fit under a heap ceiling,
        ;; as for the ceiling's own collections
        (let ((c gc-heap-limit))
          (collect-full! (and c (gc-copy-may-pass? c)
                              (max 0 (- c (sa-bytes-allocated))))))
        (let* ((t1 (sa-real-time-ms))
               (since (max 1 (- t1 gc-last-full-end-ms))))
          (set! gc-full-ms-this-time (+ gc-full-ms-this-time (- t1 t0)))
          (let ((share (/ (exact->inexact (- t1 t0)) since)))
            (cond ((> share gc-target-share) (set! gc-old-factor (min 8.0 (* gc-old-factor 1.5))))
                  ((< share (/ gc-target-share 4)) (set! gc-old-factor (max 2.0 (/ gc-old-factor 1.5)))))
            (set! gc-last-full-end-ms t1))))
      (set! gc-full-this-time 'grown)
      (set! gc-live-after-full (sa-bytes-allocated)))))

;; JOLT_GC_LOG=1: one line per collection on stderr -- what the JVM's -verbose:gc
;; answers. How long it took, what share of the time since the last one, the heap
;; after it (in use, and the total the collector holds), the most the process has
;; held from the OS so far (a jump marks the collection that set it), the nursery
;; it leaves,
;; and whether the policy collected everything
;; (grown: the heap passed twice the live set; ceiling: it passed the soft limit).
;;
;; The line goes to descriptor 2 with one write(2), not through
;; current-error-port. This runs in the collect handler, which holds Chez's
;; thread mutex with every other thread stopped, and the error port takes a lock
;; of its own on each write (jolt-make-failsafe-port's mutex, or the console
;; port's). A thread stopped inside a stderr write -- a logger, any println to
;; *err* -- holds that lock and cannot release it until the collection ends, so
;; the handler waited on it for good: one core spinning in the contended
;; acquire's sched_yield, every other thread blocked, SIGTERM ignored. A web app
;; that logged each request stopped answering within seconds under load. A
;; complete line per write lands between other writers' lines, since the error
;; port flushes at each newline; without a write entry the port is the fallback.
(define gc-log? #f)
(define gc-log-c-write
  (or (jolt-foreign-proc-safe "write" '(int u8* size_t) 'ssize_t)
      (jolt-foreign-proc-safe "_write" '(int u8* unsigned-32) 'int)))
(define (gc-log-emit! line)
  (let ((w gc-log-c-write))
    (if w
        (let ((bv (string->utf8 line)))
          (guard (e (#t #f)) (w 2 bv (bytevector-length bv))))
        (display line (current-error-port)))))
(define (gc-log-line gc-ns elapsed-ns)
  (let ((mb (lambda (b) (quotient b (* 1024 1024)))))
    (gc-log-emit!
     (format "gc: ~ams (~a% of ~ams) heap ~aMB total ~aMB peak ~aMB live-after-full ~aMB trip ~aMB~a\n"
             (quotient gc-ns 1000000)
             (if (> elapsed-ns 0) (quotient (* 100 gc-ns) elapsed-ns) 0)
             (quotient elapsed-ns 1000000)
             (mb (gc-heap-bytes (sa-bytes-allocated))) (mb (gc-heap-bytes (gc-total-bytes))) (mb (gc-heap-bytes (gc-max-total-bytes)))
             (mb (gc-heap-bytes gc-live-after-full)) (mb (sa-gc-trip-bytes))
             (if gc-full-this-time
                 (format " full:~a ~ams old-x~a" gc-full-this-time gc-full-ms-this-time gc-old-factor)
                 "")))))

;; Run THUNK with the nursery at least BYTES, the floor restored after: for a
;; phase known to churn before the average has seen it (the build's back end).
(define (jolt-with-gc-trip-floor bytes thunk)
  (let ((saved-floor gc-trip-floor) (saved-trip (sa-gc-trip-bytes)))
    (dynamic-wind
      (lambda () (set! gc-trip-floor (max saved-floor bytes))
                 (sa-gc-trip-bytes! (max saved-trip gc-trip-floor)))
      thunk
      ;; back exactly as it was; the policy regrows the nursery if the program
      ;; that follows still needs it
      (lambda () (set! gc-trip-floor saved-floor)
                 (sa-gc-trip-bytes! saved-trip)))))


;; --- a stalled collection says so ---------------------------------------------
;; The collector stops the world by rendezvous, and a thread parked in a foreign
;; call that is not :blocking never arrives: every other thread then waits for
;; that call to return, and when the call is waiting for one of them (a
;; :collect-safe callback producing its answer, issue #973) the process simply
;; stops — no output, no error, no exit, unless the C side happens to carry a
;; deadline (issue #1046). The wait itself cannot say anything: whoever would
;; print is one more thread at the rendezvous. What can is the rendezvous, so
;; the adapter installs one whose waits time out (sa-gc-install-stall-watch!),
;; and this is the policy: two seconds — a real rendezvous completes in
;; microseconds, and a foreign call that legitimately runs longer than that
;; with other threads alive should be :blocking anyway — and a message that
;; names the mechanism and the fix. Once per stalled request; the wait then
;; continues, so a stall that ends completes the collection as before.
;;
;; The count of :collect-safe callbacks in progress turns "the usual cause"
;; into the diagnosis: those callbacks are the threads waiting for the
;; collection, and a parked call waiting for one of them is the deadlock.
;; Kept by the emitted callable wrapper (backend emit-ffi-callable, through
;; jolt-ffi-callback-enter!/exit! in java/ffi.ss) with a CAS on a box: one
;; per callback, nothing per foreign call. The count alone misses the
;; commonest shape of the deadlock: a foreign thread activated while a
;; collect request is already pending — the caller's allocation tripped it
;; on the way INTO the unmarked call, past its last safe point — traps in the
;; callable's entry, before any jolt code has run on that thread, and waits
;; with the count at 0. So the reporter also asks where IT is running: a
;; thread jolt did not start (lazy-bridge.ss live-threads, recorded by the
;; forking thread; the boot thread is the other one jolt knows) can only be
;; running jolt through a :collect-safe callback, and in that shape the
;; reporting thread is the waiting callback.
;;
;; The report is opt-in (#1292): JOLT_GC_STALL=1 writes it at two seconds,
;; JOLT_GC_STALL=<seconds> at that threshold (so a knowingly slow call can be
;; given more room; "1" is the switch, so one second is spelled "1.0"). Unset,
;; nothing is written: the report goes to the error port, which belongs to the
;; program, and a full-screen TUI can neither intercept it nor live with it
;; interleaved into its frames. Only the WRITE is gated — the watch is installed
;; either way, so the rendezvous, the collection and the stall are identical
;; whichever way it is set.
;;
;; A program or an embedder can take the report instead (jolt.ffi/on-gc-stall,
;; java/ffi.ss): a procedure that receives it, and optionally its own
;; threshold. That is opt-in by itself, so it runs whether JOLT_GC_STALL is set
;; or not — a --library host's stderr need not be jolt's (#1234), and a TUI
;; may want the report in its own log. It runs where the report does: on a
;; thread waiting for the collection, with the tc mutex released and
;; interrupts disabled. It may allocate and write to a port; it must not wait
;; for another thread (every one of them is stopped or parked), and anything it
;; raises is dropped, since there is no one to raise to.
;;
;; Installed once, at the end of this file, at load, on every driver, so a gate
;; booting the runtime from source has it as much as a built binary does. The
;; threshold goes in as a thunk the watch reads at each wait, so the switch can
;; be read again at process start (jolt-install-gc-policy!: a built heap ran
;; this file in the BUILD's process, and the switch is the running one's) and
;; the threshold changed by on-gc-stall, without installing again. At the END
;; so that everything the report calls (locks.ss, printing.ss, lazy-bridge.ss)
;; is loaded before the first rendezvous that could take the timeout.
(define jolt-ffi-callbacks-active (box 0))
(define jolt-gc-stall-default-seconds 2)
(define jolt-gc-stall-env-seconds #f)       ; JOLT_GC_STALL's threshold, #f = off
(define jolt-gc-stall-reporter #f)          ; on-gc-stall's procedure, or #f
(define jolt-gc-stall-reporter-seconds #f)  ; its own threshold, or #f
(define jolt-gc-stall-watch-installed? #f)
(define (jolt-gc-stall-seconds)
  (or jolt-gc-stall-reporter-seconds jolt-gc-stall-env-seconds
      jolt-gc-stall-default-seconds))
;; #f when the report is off, else the threshold in seconds.
(define (jolt-gc-stall-from-env)
  (let ((v (getenv "JOLT_GC_STALL")))
    (cond ((not (jolt-env-flag? "JOLT_GC_STALL")) #f)
          ((member (string-downcase v) '("1" "true" "on")) jolt-gc-stall-default-seconds)
          (else (let ((n (string->number v)))
                  (if (jolt-gc-stall-threshold? n)
                      n
                      (gc-config-error "JOLT_GC_STALL" v
                                       "1, true, on, or a threshold in seconds")))))))
(define (jolt-gc-stall-threshold? n)
  (and n (real? n) (> n 0) (< n 86400)))
(define (jolt-gc-stall-setup!)
  (set! jolt-gc-stall-env-seconds (jolt-gc-stall-from-env)))
;; PROC (seconds threads callbacks message) or #f for the default report;
;; SECONDS a threshold or #f for JOLT_GC_STALL's (or the default). Answers
;; whether this target has the watch at all.
(define (jolt-gc-stall-set-reporter! proc seconds)
  (set! jolt-gc-stall-reporter-seconds (and proc seconds))
  (set! jolt-gc-stall-reporter proc)
  jolt-gc-stall-watch-installed?)
(define (jolt-on-foreign-thread?)
  (let ((id (get-thread-id)))
    (and (not (eqv? id jolt-boot-thread-id))
         (not (jolt-started-thread? id)))))
(define (jolt-gc-stall-message seconds unreached callbacks)
  (format
    (string-append
      "jolt.ffi: a garbage collection has been waiting ~a s for ~a thread~a to reach a safe point.\n"
      "  Every thread running jolt code reaches one within microseconds. A thread parked in a\n"
      "  foreign call that is not marked :blocking never does, and every other thread now waits\n"
      "  for that call to return."
      (if (> callbacks 0)
          (string-append
            " ~a :collect-safe callback~a in progress: if the parked call is\n"
            "  waiting for its answer, the two wait for each other for good.")
          "~a~a")
      " Mark the outbound call\n"
      "  :blocking — see the :collect-safe notes on foreign-callable in jolt.ffi.\n")
    seconds unreached (if (= unreached 1) "" "s")
    (if (> callbacks 0) callbacks "")
    (cond ((= callbacks 0) "") ((= callbacks 1) " is") (else "s are"))))
(define (jolt-report-gc-stall unreached)
  (let ((reporter jolt-gc-stall-reporter))
    (when (or reporter jolt-gc-stall-env-seconds)
      (let* ((callbacks (max (unbox jolt-ffi-callbacks-active)
                             (if (jolt-on-foreign-thread?) 1 0)))
             (seconds (jolt-gc-stall-seconds))
             (message (jolt-gc-stall-message seconds unreached callbacks)))
        (if reporter
            (guard (_ (#t #f)) (reporter seconds unreached callbacks message))
            (jolt-eprint message))))))

;; CALL, then the site slot (vreg 2, jolt-vreg-site below) put back as it was
;; before it: seq.ss's jolt-invoke0..4, for untraced code calling a fn value that
;; may be traced. The literal 2 compiles to a load and a store.
(define-syntax jolt-site-kept
  (syntax-rules ()
    ((_ call) (let* ((s (virtual-register 2)) (r call)) (set-virtual-register! 2 s) r))))
;; Signed 64-bit wraparound add, subtract and multiply in the Chez kernel
;; (chez-patches/0008), for seq.ss's unchecked ops once an operand or the result
;; leaves the fixnum range. Each takes two exact integers and returns the low 64
;; bits of the exact result as a signed long, without building the exact result:
;; one C call where the Scheme path makes three or four (stock Chez does every
;; bignum op in C). #f on a stock Chez, which has no such entry, and seq.ss then
;; takes the exact op and jolt-wrap64. Declared like Chez's own (cs)mul. Windows
;; evals the form, as jolt-foreign-proc-safe does: a missing foreign entry in
;; compiled fasl aborts the boot there. The eval'd form has no __atomic, which
;; is slower but safe, since a plain foreign call may allocate.
(define-syntax jolt-kernel-s64-op
  (syntax-rules ()
    ((_ name)
     (guard (e (#t #f))
       (and (sa-foreign-entry? name)
            (if (eq? (sa-os-family) 'windows)
                (sa-foreign-procedure-runtime name '(scheme-object scheme-object) 'scheme-object #f)
                (sa-foreign-procedure __atomic __alloc name (scheme-object scheme-object) scheme-object)))))))
(define jolt-s64-add-wrap (jolt-kernel-s64-op "(cs)s64_add_wrap"))
(define jolt-s64-sub-wrap (jolt-kernel-s64-op "(cs)s64_sub_wrap"))
(define jolt-s64-mul-wrap (jolt-kernel-s64-op "(cs)s64_mul_wrap"))
(load "host/chez/collections.ss")
(load "host/chez/seq.ss")

;; --- version ------------------------------------------------------------------
;; One source of truth for the jolt version string, read by jolt.host/jolt-version
;; (loader.ss), (System/getProperty "jolt.version"), and clojure.core/*jolt-version*
;; (dynamic-var-defaults.ss). A self-contained binary bakes the release tag by
;; emitting (define jolt-baked-version-early "…") at the TOP of flat.ss
;; (build-jolt.ss) — early so every consumer that loads later sees it. A dev run
;; has no baked define and falls back to $JOLT_VERSION (bin/jolt sets it from
;; `git describe`), then "dev".
(define (jolt-version-string)
  (or (sa-baked-global 'jolt-baked-version-early)
      (let ((v (getenv "JOLT_VERSION"))) (and v (> (string-length v) 0) v))
      "dev"))

;; --- rt arithmetic / logic shims (named in the emitter's native-ops) ----------
;; longCast/doubleCast coerce a primitive-hinted parameter or return: ^long
;; truncates a flonum toward zero and passes an exact integer through, ^double
;; widens any number. The hint is a promise the body's fx*/fl* ops rely on, so a
;; value outside the tower is the JVM's cast failure (ClassCastException, or NPE
;; for nil) — a raw host error would escape with no class for a catch to select.
;; A ^long is a 64-bit value; a Chez fixnum is only 61-bit, so a value that
;; overflows the fixnum range (a full-width long, e.g. from unchecked / wrapping
;; arithmetic) passes through as an exact integer rather than erroring. fx ops in
;; the body still require fixnums (they raise on a bignum), but generic /
;; unchecked-* ops handle it.
;; The ^long hint coercion IS the reference's long cast (RT.longCast), so defer
;; to jolt-long-cast rather than re-deriving it — the hand-rolled version here
;; accepted an exact integer of ANY magnitude (so (fn [^long x] x) handed 2^64
;; returned it instead of raising "Value out of range for long"), and reached
;; Chez's truncate on a NaN or an infinity, which raises a raw host condition
;; where the reference answers 0 and IllegalArgumentException respectively.
;; jolt-long-cast fast-paths a fixnum first, and the emitter's own inline
;; (emit-nhint-coerce) already short-circuits that case before the call, so the
;; delegation costs nothing on the path that matters.
;; A char must NOT come through here even though jolt-long-cast takes one. The
;; reference's `long` CAST reaches RT.longCast's char overload -- (long \a) is
;; 97 on both runtimes -- but a ^long PARAMETER is RT.longCast(Object), which
;; rejects a Character outright. jolt-num-cast-throw raises the matching
;; ClassCastException (and NullPointerException for nil).
(define (jolt->fx x)
  (cond ((fixnum? x) x)
        ((char? x) (jolt-num-cast-throw x))
        (else (jolt-long-cast x))))
;; The ^long RETURN coercion is NOT the ^long PARAMETER coercion, and the
;; difference is observable. A parameter goes through RT.longCast, which
;; range-checks and raises "Value out of range for long". A return is
;; ((Number) x).longValue(), which never raises for a number:
;;
;;   exact integer   WRAPS to the low 64 bits     2^64 -> 0, 2^63 -> Long/MIN
;;   flonum          SATURATES (Java's d2l)       Inf -> Long/MAX, NaN -> 0
;;   ratio           truncates toward zero, then the same
;;
;; ((fn ^long [x] x) 18446744073709551616N) is 0 on the reference and was 2^64
;; here; every case above is checked against it. Anything not a number keeps the
;; cast throw rather than inventing an answer.
(define (jolt->fx-ret x)
  (cond ((fixnum? x) x)
        ((flonum? x)
         (cond ((nan? x) 0)
               ((>= x 9223372036854775807.0) 9223372036854775807)
               ((<= x -9223372036854775808.0) -9223372036854775808)
               (else (exact (truncate x)))))
        ((and (number? x) (exact? x) (integer? x)) (wrap64 x))
        ((and (number? x) (exact? x) (rational? x)) (wrap64 (exact (truncate x))))
        ;; a char is not a Number here either -- see jolt->fx
        ((char? x) (jolt-num-cast-throw x))
        ;; a BigDecimal (jolt-unchecked-long is longValue too)
        (else (jolt-unchecked-long x))))
;; ((Number) x).doubleValue(): the double cast (converters.ss), a flonum answered here.
(define (jolt->fl x)
  (cond ((flonum? x) x)
        ((number? x) (exact->inexact x))
        (else (jolt-double x))))
;; jolt `not`: only nil and false are falsey.
;; Spliced, like the predicates in values.ss (see jolt-nil? there for why).
(define (jolt-not-fn x) (if (jolt-truthy? x) #f #t))
(define-syntax jolt-not
  (syntax-rules ()
    ((_ e) (if (jolt-truthy? e) #f #t))
    ((_ e ...) (jolt-not-fn e ...))))

;; --- ex-info record type -----------------------------------------------------
;; A throwable (ex-info or host-constructed typed throwable) is a distinct
;; record type — NOT a pmap — so pmap?/coll?/seqable?/ifn?/associative?/
;; counted? are naturally false without per-kind exclusion arms.
;; Equality: identity (records default to identity equality — (= e e2) false,
;; (= e e) true, matching the JVM where ExceptionInfo does NOT implement
;; equals). get / keyword lookup: MISS (record is NOT ILookup).
;; error-offset stores ParseException.getErrorOffset (0 when not set), or for the
;; classes that keep several values apart from their message a vector of them
;; (jolt-host-throwable/detail). Its name is image surface.
;; capture is (k . site): the continuation and site pair where the throwable was
;; constructed (jolt-capture-throwable!), which its stack trace is read from, or
;; #f. A field and not a side table: it costs a store, where a table shared across
;; threads needed a lock and an insert (~130ns per ex-info), and it dies with the
;; exception -- a weak table kept every entry forever, since the captured frames
;; hold the throwable they were capturing. The cause is mutable for
;; Throwable.initCause, which sets an unset cause once (records-interop.ss), so a
;; cause is always the field and ex-cause stays a field read. The layout is
;; image surface: images drop the capture (a continuation cannot be written) and
;; read the v1 and v2 layouts through a legacy arm (state-image.ss); those uids
;; are retired. Code outside the runtime asks jolt.host/throwable-class-name.
(define-record-type (jolt-ex-info-record make-jolt-ex-info-record* jolt-ex-info-record?)
  (fields class-name message (mutable cause) data (mutable error-offset) (mutable capture))
  (nongenerative jolt-ex-info-record-v3))
(define (make-jolt-ex-info-record class-name message cause data error-offset)
  (make-jolt-ex-info-record* class-name message cause data error-offset #f))
;; A throwable whose cause is set to nil (a constructor given nil, or
;; initCause(nil)): the JVM tells it from no cause at all (initCause then
;; refuses). The cause field stays nil, so every reader of the cause is
;; unchanged, and this keyword marks the record's error-offset slot instead,
;; which only a ParseException's int or a detail vector otherwise holds
;; (records-interop.ss throwable-field-cause). A keyword travels in an image as
;; itself.
(define jolt-cause-given-nil (keyword "jolt" "cause-given-nil"))
;; every ex-info's class name is this one string, so a test for an ExceptionInfo
;; is an eq? (records-interop.ss throwable-field-cause, ex-cause)
(define jolt-ex-info-class-name "clojure.lang.ExceptionInfo")

;; --- exceptions --------------------------------------------------------------
;; throw raises a Chez condition WRAPPING the jolt value; catch (emitted as
;; `guard`) and jolt-report-uncaught unwrap it back via jolt-unwrap-throw.
;; Raising the value RAW broke when a throw crossed the host/`eval` boundary:
;; Chez re-wrapped the non-condition into a compound condition whose
;; message-extraction APPLIES the value (crashing on an empty-map :data ->
;; "attempt to apply non-procedure"), and the real message was lost. A real
;; condition propagates intact through any number of eval boundaries.
;; Capture the live continuation at the throw site (identity-tagged with the
;; thrown value) so an uncaught error can walk the native frames back to a Clojure
;; stack trace (source-registry.ss). call/cc is paid only on a throw, never per
;; call; the captured k is walked, never invoked.
;;
;; Keep the continuation, raise-time site and the site a catch is handling
;; together in the catch-line register. Thread parameters cost a write to save
;; each slot and another to clear it, and a fork would inherit the parent's
;; pending throw. A fresh thread starts with 0 and allocates once on demand.
;; overflow: the stack it last threw a StackOverflowError at, until it is back under
;; the limit (jolt-stack-over), or #f.
(define jolt-vreg-throw-state 3)
(define-record-type jolt-throw-state
  (fields (mutable cont) (mutable site) (mutable line) (mutable overflow))
  (nongenerative jolt-throw-state-v2) (sealed #t))
(define (jolt-current-throw-state)
  (let ((s (virtual-register jolt-vreg-throw-state)))
    (if (eq? s 0)
        (let ((s (make-jolt-throw-state #f #f #f #f)))
          (set-virtual-register! jolt-vreg-throw-state s)
          s)
        s)))
(define jolt-throw-cont
  (case-lambda
    (() (jolt-throw-state-cont (jolt-current-throw-state)))
    ((tc) (jolt-throw-state-cont-set! (jolt-current-throw-state) tc))))
(define jolt-throw-sitep
  (case-lambda
    (() (jolt-throw-state-site (jolt-current-throw-state)))
    ((site) (jolt-throw-state-site-set! (jolt-current-throw-state) site))))

;; Release the captured frames when a handler completes. A lexical backtrack
;; can get here on a thread that has never raised anything.
(define (jolt-catch-complete!)
  (let ((s (virtual-register jolt-vreg-throw-state)))
    (unless (eq? s 0)
      (jolt-throw-state-cont-set! s #f)
      (jolt-throw-state-site-set! s #f))))

;; --- tail-frame recovery: compile-time tables + one vreg store (R4) ----------
;; TCO erases tail-called frames from the native continuation, so an uncaught
;; error's backtrace shows only the surviving non-tail spine — the immediate
;; error site is often a tail call and is missing. When tracing is enabled
;; (JOLT_TRACE, wired in compile-eval.ss), the emitter instruments TAIL CALL
;; SITES ONLY, and the instrumentation is ONE virtual-register store of a
;; static ('ns/fn' . line) pair — no allocation, no marks, no per-entry work.
;; Erased chains are reconstructed at REPORT time from the callsite tables
;; (above): backward from the throw-time pair through unambiguous tail-entry
;; edges, forward from each live frame's registered callee through unambiguous
;; tail exits. Two earlier designs died here: the R0 ring push cost ~10x on
;; call-heavy code, and the R1-R3 continuation-marks ribs ballooned the heap
;; to tens of GB on delegation-heavy code (rewrite-clj's zipper suite: 40s ->
;; 300s timeout; every hop's mark op allocated). What ships is the JVM model:
;; all metadata compile-time, the stack itself the only runtime record.
(define jolt-trace-on? #f)
;; Per-thread trace state lives in Chez VIRTUAL REGISTERS, not thread parameters:
;; a thread-parameter WRITE costs ~32ns against ~1ns for a virtual-register write
;; (measured, Chez 10.4 arm64), and jolt-site! sits on the hot path. Reads are
;; ~2.4ns vs ~3.3ns, a smaller but free win.
;;
;; Virtual registers are a fixed global resource: (virtual-register-count) slots for
;; the whole process (16 on every platform jolt targets). The assignments are
;; listed here so the whole allocation is visible in one place.
;; A freshly forked thread starts every slot at fixnum 0, NOT #f, so "unset" means
;; fixnum 0 (the site slots hold a site pair or 0). Slot 0 was claimed by R1's
;; fibers (jolt-nvpr.2): it holds the current fiber record — a per-switch vreg
;; write is ~2ns against ~33ns for a thread-parameter write, which is what keeps
;; the 3.4M switches/sec design point (R0(c)); the fibers define re-defines the
;; value in fibers.ss so the standalone gate can load it without rt.ss. Slot 1
;; was freed by R3 (jolt-230w), which moved the R1 ring/mark vregs onto the
;; continuation, and re-claimed by fibers.ss for park-unwinding; slot 12 held
;; the outer site until the site slot took both roles (#1645); java/async.ss
;; now keeps the callbacks a channel op owes its thread there.
;; The surviving slots keep their R2 numbers.
(define jolt-vreg-site 2)        ; #&('ns/fn' . line) innermost, ('ns/fn' . line) outer, or 0
;; slot 3: jolt-vreg-throw-state (above)
(define jolt-vreg-print-readably 4)  ; the print family's *print-readably* override; 0 = unset
(define jolt-vreg-print-dup 15)  ; #t while this thread prints under *print-dup* (java/io-streams.ss)
(define jolt-vreg-current-fiber 0)  ; fibers.ss: the running fiber record, or 0 (fixnum) when not on a fiber
;; slot 1: fibers.ss jolt-vreg-park-unwinding — a park escape is unwinding this carrier
;; slot 5: hasheq.ss jolt-vreg-hasheq-caches — this thread's string hash cache and weak admission buckets
;; slot 7: locks.ss jolt-vreg-locks — how many locks this carrier holds; the
;;   scheduler refuses to preempt a fiber while it is non-zero
;; slot 6: fibers.ss jolt-vreg-fiber-winder-base — the winder chain this carrier
;;   dispatched the running fiber with, so the park's finally walk knows where to stop
;; slot 8: values.ss jolt-vreg-symcell-cache — this thread's bounded identity
;;   front cache over the symbol-string pool (intern-symbol-cell)
;; slot 9: java/host-static-methods.ss jolt-vreg-interrupt-box — this thread's
;;   interrupt flag
;; slot 10: fibers.ss jolt-vreg-threadlocals — this thread's ThreadLocal values.
;;   Same reason as slot 9. A fiber's are in its record.
;; slot 11: java/async.ss jolt-vreg-chan-wait — (box . cell): the cell a thread
;;   blocked in <!! / >!! / alts!! points at the channel it waits on, so the one
;;   interrupt wake registered for its box can find it
;; slot 12: java/async.ss jolt-vreg-chan-deferred — the on-caller? callbacks
;;   this thread's channel op completed, run once it lets go of the channel
;; slot 13: ticks.ss jolt-vreg-ticks
;; slot 14: printing.ss jolt-vreg-deref-printing — the cycle check's state for
;;   the IDeref values this thread is printing
;; slot 15: jolt-vreg-print-dup (above) — #t while this thread prints under
;;   *print-dup*, so the native printer sends each element to print-dup; set and
;;   cleared at the print entries (java/io-streams.ss), read per element. Not 12:
;;   the Gambit kernel still keeps its outer site there.
;; Effective *print-readably* for the readable renderer's string/char cases. The
;; print family stashes its override in the slot above — a virtual-register write
;; is ~1ns vs a pmap alloc + fold + two thread-parameter writes per dynamic
;; binding — and only consults the var when the slot is unset. A fresh thread
;; starts the slot at fixnum 0, so a stored #f (readably off) stays distinct from
;; "unset"; jolt-var/-get resolve at call time (vars.ss / rt.ss load later).
;; Resolved once and reused: jolt-var rebuilds "clojure.core/*print-readably*"
;; with string-append and hashes it on every call, which on a per-item path is
;; the whole cost of the lookup. The cell is stable under redefinition —
;; def-var! mutates the root in place — and jolt-var-get still consults the
;; binding stack, so a (binding [*print-readably* …]) is honoured. Lazily, since
;; vars.ss/rt.ss finish loading after this point. Same shape as pm-cell
;; (io-streams.ss) and the cells the backend emits for compiled code.
(define pr-readably-cell #f)
(define (jolt-pr-readable?)
  (let ((o (virtual-register jolt-vreg-print-readably)))
    (if (eq? o 0)
        (begin
          (unless pr-readably-cell
            (set! pr-readably-cell (jolt-var "clojure.core" "*print-readably*")))
          (jolt-truthy? (jolt-var-get pr-readably-cell)))
        (jolt-truthy? o))))
(define (jolt-trace-enable!) (set! jolt-trace-on? #t))

;; TAIL call emissions store their static site here right before the call
;; (sited-tail-call / the :throw case), BOXED: #&('ns/fn' . line), a constant
;; built when the code loads. A box in the slot is a tail call whose chain is
;; still running, the innermost erased frame. A fn clause that makes non-tail
;; calls reads the slot once at entry and unboxes it there (the back end's
;; lambda.clj site-entry), and each of its non-tail calls puts that value back when
;; it returns (site-restore): from the clause's entry on, the bare pair is only
;; the nearest erased caller further out, since nothing the clause runs is the
;; tail call it describes. One slot holds both roles so that a site costs one
;; store; the two-slot save and restore it replaced was most of the compile time
;; tracing added (#1645). Consumers read the THROW-TIME snapshot
;; (jolt-throw-sitep), and the reporter still validates it against the callsite
;; table before splicing: code compiled untraced (the seed) restores nothing.
;; SYNTAX, not a procedure: every traced tail call runs it (naive fib 30 runs it
;; 1.35M times), and as a top-level procedure each one paid a call through the
;; variable for a ~1ns store. The literal 2 is jolt-vreg-site, as in
;; jolt-site-kept above, so the expansion is the bare store (run-trace-emit.ss
;; (14) runs both against jolt-vreg-site, so the literals cannot drift from it). Only ever written in
;; call position (the back end's sited-tail-call and the :throw case); code AOT-
;; cached against the old procedure is in an older generation, since the runtime
;; fingerprint hashes this file (loader.ss aot-source-fingerprint). The Gambit
;; kernel keeps a procedure: its eval'd code cannot see unit macros (eval-fns.ss).
(define-syntax jolt-site!
  (syntax-rules () ((_ p) (set-virtual-register! 2 p))))
;; The snapshot a throw keeps: the innermost pair, else the outer pair wrapped as
;; an outer-site, which only the continuation walk unwraps and only as a gap
;; bridge: every other reader tests pair? and ignores it. The outer-site is
;; allocated here, at the throw, so the slot itself never allocates.
(define-record-type outer-site (fields pair) (nongenerative jolt-outer-site-v1))
;; A site pair whose line is relative (values.ss jolt-unit-line) carries the
;; offset from its def's unit base, which the def registered as it loaded
;; (jolt-register-site-base!). The snapshot keeps the pair as the constant holds
;; it, so a throw pays no lookup; the reporter resolves it when it reads the
;; frames (source-registry.ss jolt-continuation-recs/site, jolt-history-backtrace)
;; against the base registered then. Without one the line cannot be told, and the
;; site reads as none rather than a wrong one.
(define (jolt-site-resolve-pair p)
  (let* ((l (cdr p))
         (l0 (if (vector? l) (vector-ref l 0) l)))
    (if (jolt-unit-line-rel? l0)
        (let ((b (begin
                   (jolt-site-bases-flush!)
                   (hashtable-ref jolt-site-line-bases (car p) #f))))
          (and b
               (let ((n (+ b (- l0 jolt-line-rel-flag))))
                 (cons (car p) (if (vector? l) (vector n (vector-ref l 1)) n)))))
        p)))
;; A snapshot (a pair, an outer-site or #f) with its line resolved.
(define (jolt-site-resolve s)
  (cond ((pair? s) (jolt-site-resolve-pair s))
        ((outer-site? s)
         (let* ((p (outer-site-pair s)) (r (jolt-site-resolve-pair p)))
           (cond ((eq? r p) s) (r (make-outer-site r)) (else #f))))
        (else s)))
(define (jolt-site-snapshot)
  (let ((s (virtual-register jolt-vreg-site)))
    (cond ((box? s) (let ((p (unbox s))) (and (pair? p) p)))
          ((pair? s) (make-outer-site s))
          (else #f))))
;; A top-level form is a root: nothing tail-called it, so whatever the slot holds
;; when one starts is a returned call's residue — the reporter's validator cannot
;; tell it from a live pair when the innermost live frame is a host fn (the
;; loader, the eval loop), which registers no callees. compile-eval.ss clears the
;; slot when a form starts to compile and again when its compiled code starts to
;; run, since macroexpansion runs user code in between.
(define (jolt-site-reset!) (set-virtual-register! jolt-vreg-site 0))
;; The site pair ('ns/fn' . line) of the innermost call at the throw — the
;; catch-line snapshot when a handler is running, else the raise-time stash.
;; #f when unset. The reporter must validate this against the callsite table
;; (jolt-callsite-callee) before trusting the name.
(define (jolt-throw-site)
  (let* ((state (jolt-current-throw-state))
         (c (jolt-throw-state-line state))
         (s (jolt-throw-state-site state)))
    (or c (and (or (pair? s) (outer-site? s)) s))))
;; Emitted around a catch clause's body: snapshot the throwing site and return the
;; previous snapshot, which the paired leave restores. Save/restore rather than a
;; bare set so a nested catch cannot leave an inner throw's site behind for an
;; outer handler that runs afterwards. Reads the raise-time stash, not the live
;; vreg — by handler time the handler's context is what the vreg describes.
(define (jolt-catch-enter!)
  (let* ((s (jolt-current-throw-state))
         (prev (jolt-throw-state-line s))
         (cur (jolt-throw-state-site s)))
    (jolt-throw-state-line-set! s (and (pair? cur) cur))
    prev))

;; --- compile-time callsite tables (R2 + R4, beads jolt-knn8 / jolt-hm1p) -----
;; (jolt-register-callsite! "ns/f" line "ns/callee" tail?): the emitter
;; registers, at def load time, the STATIC callee of each call site in a traced
;; fn. Costs nothing per call — this is the metadata the reporter reconstructs
;; TCO-erased chains from (R4: there is NO runtime chain recording at all; Chez
;; continuation marks at production volume ballooned the heap to tens of GB on
;; delegation-heavy code, so the whole marks layer was replaced by these tables
;; plus the two vreg site stores).
;; Three views, all load-time-built, report-time-read:
;;   all sites:  (fqn:line) -> callees     — the staleness validator's evidence
;;   tail exits: fqn -> ((line . callee)…) — forward walk: how a fn left its
;;                                           frame (the TCO hop it made)
;;   tail entries: callee -> ((fqn . line)…) — backward walk: who could have
;;                                             tail-called the erased fn
;; A line can carry several calls (an operand and its outer call share it), so
;; every view holds LISTS of distinct entries; walks follow only UNAMBIGUOUS
;; edges and stop at the first fork, so a reconstruction can be incomplete but
;; never invented.
;; One copy of each name a load-time registry keeps. A name arrives as a
;; constant of the code registering it, and a fasl shares constants only within
;; a top-level form, so every form calling clojure.core/str brought its own
;; "clojure.core/str", every fn literal in malli.core its own "malli.core", and
;; the registries kept them all: thousands of copies of the common names after a
;; large app loads. A registry stores (jolt-shared-string s) instead, the first
;; copy of S it was given. Names only: the table keeps every string it is
;; handed for good.
(define jolt-shared-strings (make-hashtable string-hash string=?))
(define jolt-shared-strings-mu (make-mutex))
(define (jolt-shared-string s)
  ;; Single-key read on a strong hashtable is safe unlocked (see var-table).
  ;; Only a miss takes the mutex and double-checks before inserting.
  (or (hashtable-ref jolt-shared-strings s #f)
      (jolt-with-mutex jolt-shared-strings-mu
        (or (hashtable-ref jolt-shared-strings s #f)
            (begin (hashtable-set! jolt-shared-strings s s) s)))))
(define jolt-callsite-table (make-hashtable string-hash string=?))
(define jolt-tail-exits (make-hashtable string-hash string=?))
(define jolt-tail-entries (make-hashtable string-hash string=?))
;; fn -> every callee it registers anywhere: the validator's second evidence
;; tier, because a CATCH context's frame can resolve to an imprecise line (the
;; guard's establishment point, not the failing try's) and a line-keyed lookup
;; then reads the wrong site's callees.
(define jolt-fn-callees-table (make-hashtable string-hash string=?))
(define (jolt-callsite-key fqn line)
  (string-append fqn ":" (number->string line)))
;; The four tables above are written by jolt-register-callsite!, which the back
;; end emits into every compiled namespace and which therefore runs at LOAD —
;; concurrently, now that namespaces load in parallel. Each add is a
;; read-modify-write, so unlocked the adds simply lose each other: 8 threads
;; registering 6000 distinct sites each dropped 297 of 48000. A dropped edge is
;; a stack-trace reconstruction that stops early rather than a wrong one, but
;; "incomplete, never invented" is the claim this table makes, and losing entries
;; to a race is not how it was meant to hold.
;;
;; Writes only. The reads below are single-key reads of a STRONG hashtable, which
;; is safe unlocked for the reasons set out at var-table, and they sit on the
;; backtrace path where a lock would be pointless anyway. One mutex for all four
;; because one registration writes up to four of them and they are never read
;; under it.
(define jolt-callsite-mu (make-mutex))
;; Membership is answered without scanning a long list. jolt-tail-entries is
;; keyed by CALLEE, so its list is every tail site that reaches one function:
;; (member entry cur) over the whole list made registering n of them cost
;; O(n^2). A key's list is scanned while it is short, which is nearly every key
;; and needs no hashing beyond the one probe of TBL; once a list outgrows
;; jolt-table-scan-max, that key gets a set of its entries (built once from the
;; list) and membership goes through it. The old companion index held a
;; (key . entry) pair per registration in an equal table, so every registration
;; equal-hashed a fresh pair twice and the table rehashed as it grew, for every
;; call site of every namespace loaded. The stored value stays a plain list;
;; readers are unchanged. Caller holds jolt-callsite-mu.
(define jolt-table-scan-max 16)
(define jolt-table-key-sets (make-eq-hashtable))      ; tbl -> {key -> {entry -> #t}}
(define (jolt-table-key-seen tbl key cur)
  (let ((by-key (or (hashtable-ref jolt-table-key-sets tbl #f)
                    (let ((h (make-hashtable string-hash string=?)))
                      (hashtable-set! jolt-table-key-sets tbl h)
                      h))))
    (or (hashtable-ref by-key key #f)
        (let ((h (make-hashtable equal-hash equal?)))
          (for-each (lambda (e) (hashtable-set! h e #t)) cur)
          (hashtable-set! by-key key h)
          h))))
(define (jolt-table-add!/locked tbl key entry)
  ;; one probe for the read and the write. A new key's cell holds '() until
  ;; the set-cdr! below, which an unlocked reader takes as unregistered, as it
  ;; did before the insert. Caller holds jolt-callsite-mu.
  (let* ((cell (hashtable-cell tbl key '()))
         (cur (cdr cell)))
    (let scan ((l cur) (n 0))
      (cond ((null? l)
             (let ((next (cons entry cur)))
               (memory-order-release)
               (set-cdr! cell next)))
            ((equal? (car l) entry) (void))
            ((fx<? n jolt-table-scan-max) (scan (cdr l) (fx+ n 1)))
            (else
             (let ((seen (jolt-table-key-seen tbl key cur)))
               (unless (hashtable-ref seen entry #f)
                 (hashtable-set! seen entry #t)
                 (let ((next (cons entry cur)))
                   (memory-order-release)
                   (set-cdr! cell next)))))))))
(define (jolt-table-add! tbl key entry)
  (jolt-with-mutex jolt-callsite-mu
    (jolt-table-add!/locked tbl key entry)))
;; A TAIL call whose callee is dynamic (a fn value, a keyword, a collection) has
;; no callee to name, so the emitter registers it as "?" and it lands only here:
;; fqn -> (line …). Nothing walks through it. It answers one question, whether a
;; live stack read's site pair is a call that went somewhere and returned
;; (source-registry jolt-site-exited?), which a dynamic tail call answers the
;; same way a static one does.
(define jolt-dynamic-tail-lines (make-hashtable string-hash string=?))
;; The base a def's unit loaded at, for each site name whose constants carry
;; relative lines (values.ss jolt-unit-line): the def registers it as it loads,
;; and the reporter resolves those lines against it (jolt-site-resolve).
;; Both site-bases and callsites are ONLY read on exception stack traces, so
;; load-time calls append compact records to pending lists in O(1) without
;; hashing or string-appending, and readers flush them lazily on first query.
(define jolt-site-line-bases (make-hashtable string-hash string=?))
(define jolt-pending-site-bases '())
(define jolt-site-bases-dirty? #f)
(define (jolt-site-bases-flush!)
  (if jolt-site-bases-dirty?
      (jolt-with-mutex jolt-callsite-mu
        (when jolt-site-bases-dirty?
          (let ((pending jolt-pending-site-bases))
            (set! jolt-pending-site-bases '())
            (for-each (lambda (p) (hashtable-set! jolt-site-line-bases (car p) (cdr p)))
                      (reverse pending))
            (memory-order-release)
            (set! jolt-site-bases-dirty? #f))))
      (memory-order-acquire)))
(define (jolt-register-site-base! fqn)
  (let ((base (or (jolt-unit-line-base) 0)))
    (jolt-with-mutex jolt-callsite-mu
      (set! jolt-pending-site-bases (cons (cons fqn base) jolt-pending-site-bases))
      (memory-order-release)
      (set! jolt-site-bases-dirty? #t)))
  jolt-nil)
(define jolt-pending-callsites '())
(define jolt-callsites-dirty? #f)
(define (jolt-callsite-flush!)
  (if jolt-callsites-dirty?
      (jolt-with-mutex jolt-callsite-mu
        (when jolt-callsites-dirty?
          (let ((pending jolt-pending-callsites))
            (set! jolt-pending-callsites '())
            (for-each
              (lambda (rec)
                (let ((fqn (jolt-shared-string (vector-ref rec 0)))
                      (line (vector-ref rec 1))
                      (callee (jolt-shared-string (vector-ref rec 2)))
                      (tail? (vector-ref rec 3)))
                  (if (string=? callee "?")
                      (jolt-table-add!/locked jolt-dynamic-tail-lines fqn line)
                      (begin
                        (jolt-table-add!/locked jolt-callsite-table (jolt-callsite-key fqn line) callee)
                        (jolt-table-add!/locked jolt-fn-callees-table fqn callee)
                        (when tail?
                          (jolt-table-add!/locked jolt-tail-exits fqn (cons line callee))
                          (jolt-table-add!/locked jolt-tail-entries callee (cons fqn line)))))))
              (reverse pending))
            (memory-order-release)
            (set! jolt-callsites-dirty? #f))))
      (memory-order-acquire)))
(define (jolt-register-callsite! fqn0 line0 callee0 tail?)
  ;; Resolve relative line against the current unit base now while loading;
  ;; defer all string-hashing and table insertion until a stack trace queries it.
  (let ((line (jolt-unit-line line0)))
    (jolt-with-mutex jolt-callsite-mu
      (set! jolt-pending-callsites (cons (vector fqn0 line callee0 tail?) jolt-pending-callsites))
      (memory-order-release)
      (set! jolt-callsites-dirty? #t)))
  jolt-nil)
;; The lines of a fn's dynamic tail calls, or '().
(define (jolt-callsite-dynamic-tail-lines fqn)
  (and (string? fqn)
       (begin (jolt-callsite-flush!)
              (hashtable-ref jolt-dynamic-tail-lines fqn '()))))
;; The registered static callees at (fqn, line) as a non-empty list, or #f
;; (unknown / dynamic site — nothing was registered).
(define (jolt-callsite-callees fqn line)
  (and (string? fqn) (fixnum? line)
       (begin (jolt-callsite-flush!)
              (let ((v (hashtable-ref jolt-callsite-table (jolt-callsite-key fqn line) '())))
                (and (pair? v) v)))))
;; A fn's registered tail exits ((line . callee)…) / tail entries ((fqn . line)…).
(define (jolt-callsite-tail-exits fqn)
  (and (string? fqn)
       (begin (jolt-callsite-flush!)
              (hashtable-ref jolt-tail-exits fqn '()))))
(define (jolt-callsite-tail-entries fqn)
  (and (string? fqn)
       (begin (jolt-callsite-flush!)
              (hashtable-ref jolt-tail-entries fqn '()))))
;; Every callee a fn registers, at any line, or #f when the fn is unregistered.
(define (jolt-callsite-fn-callees fqn)
  (and (string? fqn)
       (begin (jolt-callsite-flush!)
              (let ((v (hashtable-ref jolt-fn-callees-table fqn '())))
                (and (pair? v) v)))))
(define (jolt-catch-leave! prev)
  (jolt-throw-state-line-set! (jolt-current-throw-state) prev))



;; Inherit &message so raise and the catch can pass one condition through
;; without allocating or searching a compound condition.
(define-condition-type &jolt-throw &message
  make-jolt-throw-condition jolt-throw-condition?
  (value jolt-throw-condition-value))
;; Fallback &message for a leaked condition; the real message always comes from
;; the unwrapped value via ex-message.
(define (jolt-throw-message v)
  (if (jolt-ex-info-record? v)
      (let ((m (jolt-ex-info-record-message v)))
        (if (string? m) m "jolt error"))
      "jolt error"))
;; ...and where each THROWABLE was made: its capture field (the record above),
;; set at construction by jolt-capture-throwable!, or at its first throw for one
;; built without a constructor that captures. A caught exception thus keeps its
;; own frames after other throws have replaced the slots above: those are one per
;; thread, the continuation slot is cleared when a catch completes, and the site
;; snapshot is whatever threw last. Resolved into elements only when asked
;; (source-registry.ss): a frame walk is ~100x a throw, so it cannot happen per
;; throw. The first capture wins, since a rethrow keeps the original trace on the
;; JVM too.
(define (jolt-remember-throw! v k site)
  (when (and (jolt-ex-info-record? v) (not (jolt-ex-info-record-capture v)))
    (jolt-ex-info-record-capture-set! v (cons k site))))
(define (jolt-thrown-cont v)
  (and (jolt-ex-info-record? v) (jolt-ex-info-record-capture v)))

;; A ^:once fn's box of captures (backend emit-fn): the tag marks the box so the
;; image can read its values in order. The body empties each slot at the
;; capture's last use -- on Chez by storing #!bwp, an immediate the store needs
;; no write barrier for -- and reads a slot back through jolt-once-ref, which
;; answers nil for an emptied one (a rerun after a failure sees the capture
;; cleared, as the reference's nulled field is). An unmarked (multi-arity) body
;; empties them all on entry with jolt-once-clear!.
(define jolt-once-tag (list 'jolt-once))
(define-syntax jolt-once-ref
  (syntax-rules ()
    ((_ env i) (let ((v (vector-ref env i))) (if (eq? v #!bwp) jolt-nil v)))))
(define (jolt-once-clear! env)
  (let loop ((i (fx- (vector-length env) 1)))
    (when (fx>? i 0) (vector-set! env i jolt-nil) (loop (fx- i 1)))))

;; jolt.debug (#1464): a debug-compiled scope's locals. Code compiled under
;; jolt.profile/instrument! :debug binds one of these per scope -- an arity's
;; params, each let binding, a loop iteration, a catch local -- and keeps the
;; innermost live across every call it makes (backend_scheme *dbg-scope*), so a
;; captured continuation's frame holds it as a variable. PARENT is the enclosing
;; scope's record, #f at a fn's root; NAMES and VALS are a name and its value, or
;; a vector of each. Opaque, so a frame printed by the inspector stays readable.
(define-record-type jolt-dbg
  (fields parent names vals)
  (nongenerative jolt-dbg-v1) (sealed #t) (opaque #t))
(define (jolt-dbg-new parent names vals) (make-jolt-dbg parent names vals))
(define (jolt-dbg-new1 parent name val) (make-jolt-dbg parent name val))
;; The chain's (name . value) pairs, outermost scope first, so a later pair
;; shadows an earlier one with its name, as the source does.
(define (jolt-dbg-locals d)
  (let gather ((d d) (scopes '()))
    (if (jolt-dbg? d)
        (gather (jolt-dbg-parent d) (cons d scopes))
        (let loop ((ss scopes) (acc '()))
          (if (null? ss)
              (reverse acc)
              (let ((ns (jolt-dbg-names (car ss))) (vs (jolt-dbg-vals (car ss))))
                (loop (cdr ss)
                      (if (vector? ns)
                          (let add ((i 0) (acc acc))
                            (if (fx=? i (vector-length ns))
                                acc
                                (add (fx+ i 1) (cons (cons (vector-ref ns i) (vector-ref vs i)) acc))))
                          (cons (cons ns vs) acc)))))))))
(define (jolt-dbg-depth d)
  (let loop ((d d) (n 0)) (if (jolt-dbg? d) (loop (jolt-dbg-parent d) (fx+ n 1)) n)))
;; Whether code compiled now is debug-instrumented. The emitter has its own flag
;; (backend set-debug-locals!); this one is the host's, which the loader reads to
;; keep such code out of the AOT cache. Set by jolt-profile-instrument!.
(define jolt-debug-locals-on? #f)
(define (jolt-debug-locals-set! on?) (set! jolt-debug-locals-on? (and on? #t)))
(define (jolt-debug-locals-instrumenting?) jolt-debug-locals-on?)
;; ...and whether it keeps its frames only (:frames, backend set-keep-frames!).
(define jolt-keep-frames-on? #f)
(define (jolt-keep-frames-set! on?) (set! jolt-keep-frames-on? (and on? #t)))
(define (jolt-keep-frames-instrumenting?) jolt-keep-frames-on?)
;; Code compiled now keeps every caller's frame, as code in the AOT cache, the
;; form cache or a deferred compile does not: :debug or :frames. The loader
;; compiles from source while it holds.
(define (jolt-frames-instrumenting?) (or jolt-debug-locals-on? jolt-keep-frames-on?))

(define (jolt-throw v)
  ;; The throw takes its own capture for the per-thread slots the uncaught-error
  ;; report reads: it rebuilds frames a tail call erased from the throw-time site,
  ;; which only the throw has. The throwable's OWN trace keeps the capture made
  ;; when it was constructed (jolt-remember-throw! does not overwrite it), which is
  ;; what the JVM's getStackTrace answers with.
  ;;
  ;; A throw of the value this thread is still handling is a rethrow -- the catch
  ;; whose clauses did not match it, or a handler's own (throw e) -- and keeps the
  ;; first raise's capture and site. The rethrow's continuation starts in the
  ;; catching fn: the frames between it and the raise are gone, and the report
  ;; would begin at the catch. A handler that completes clears the slot
  ;; (jolt-catch-complete!), so a later throw of the same value is a new throw.
  (let* ((state (jolt-current-throw-state))
         (tc (jolt-throw-state-cont state)))
    (if (and (pair? tc) (eq? (car tc) v))
        (jolt-raise-thrown v)
        (call/cc (lambda (k)
                   (let ((site (jolt-site-snapshot)))
                     (jolt-throw-state-cont-set! state (cons v k))
                     (jolt-throw-state-site-set! state site)
                     (jolt-remember-throw! v k site)
                     (jolt-raise-thrown v)))))))

;; Chez raise temporarily removes the handler under a critical winder in
;; case it raises or returns. Our guard only unwinds and escapes. Its very
;; first unwind step would undo that removal before any user cleanup ran.
;; Call it directly when its code object identifies the top handler. Never
;; look past a host handler, and use raise as usual if the code is unknown.
(define-record-type jolt-caught (fields val) (nongenerative jolt-caught-v1) (sealed #t))
;; The handler of a program's try, and the one of the runtime's own jolt-answer. The
;; first declines the kill the fiber is dying of (fibers.ss jolt-fiber-kill!): it is
;; raised like any error, and whatever the runtime cleans up after one is cleaned up, but
;; of the program's code it is for the finally blocks and not for the catch clauses. A
;; kill met anywhere else, kept as a task's failure say, is the throwable it carries.
;;
;; The handler stack is put back here and not only by the winder's exit: an error
;; thrown at a collection (the stack limit's) can land after the unwind took the
;; winder off and before its exit ran, and the rethrow would find this handler
;; again, for ever.
(define (jolt-guard-handler k old-w old-hs)
  (lambda (c)
    (when (and (jolt-kill? c) (jolt-fiber-dying-of? c)) (raise-continuable c))
    (sa-unwind-to! old-w)
    (sa-handler-stack-set! old-hs)
    (k (make-jolt-caught c))))
(define (jolt-answer-handler k old-w old-hs)
  (lambda (c)
    (sa-unwind-to! old-w)
    (sa-handler-stack-set! old-hs)
    (k (make-jolt-caught c))))
(define jolt-guard-code (sa-procedure-code (jolt-guard-handler void '() '())))
(define jolt-answer-code (sa-procedure-code (jolt-answer-handler void '() '())))
(define (jolt-raise-thrown v)
  (if (jolt-nil? v)
      ;; athrow of null raises the NullPointerException it is
      (jolt-throw (jolt-host-throwable "java.lang.NullPointerException"
                                       "Cannot throw exception because \"null\" is null"))
      (let* ((hs (sa-handler-stack))
             (handler (and (pair? hs) (car hs)))
             (code (sa-procedure-code handler))
             (c (make-jolt-throw-condition (jolt-throw-message v) v)))
        (if (and code (or (eq? code jolt-guard-code) (eq? code jolt-answer-code)))
            (handler c)
            (raise c)))))

;; Compiler.load's wrap (compile-eval.ss jolt-load-run-form). load-string,
;; load-reader and load-file are Compiler.load, which raises what a top-level
;; form's RUN threw as a CompilerException under :execution, the throw as its
;; cause. jolt-load-wrap is #f, or #(source) for the load about to start: the
;; load that is entered reads it and binds it #f for its forms, so only that one
;; load wraps, never a require (RT.load wraps too on the JVM; jolt's require
;; leaves the throw as it is). Here, not in compile-eval.ss: rt.ss reads it for
;; the uncaught report in a binary built without the compiler.
(define jolt-load-wrap (sa-make-fresh-parameter #f))
;; The text eval-string / load-string last evaluated under a source path, by
;; that path, so a diagnostic's snippet shows what was compiled (an editor's
;; unsaved buffer) and not the file on disk. A load of the file from disk
;; forgets it (loader.ss load-jolt-file*): the disk is what that compiled.
(define jolt-eval-source-texts (make-hashtable string-hash string=?))
(define jolt-eval-text-mutex (make-mutex))
(define (jolt-eval-source-text-set! path text)
  (jolt-with-mutex jolt-eval-text-mutex (hashtable-set! jolt-eval-source-texts path text)))
(define (jolt-eval-source-text-forget! path)
  (when (string? path)
    (jolt-with-mutex jolt-eval-text-mutex (hashtable-delete! jolt-eval-source-texts path))))
(define (jolt-eval-source-text path)
  (and (string? path)
       (jolt-with-mutex jolt-eval-text-mutex (hashtable-ref jolt-eval-source-texts path #f))))

;; wrapper -> the raise it wraps, so the uncaught report and the raise-time
;; position records describe the throw itself, as clojure.main's report does.
(define jolt-load-wrap-origins (make-weak-eq-hashtable))
(define jolt-load-wrap-mutex (make-mutex))
(define (jolt-load-wrap-origin raw)
  (let ((v (jolt-unwrap-throw raw)))
    (or (and (jolt-ex-info-record? v)
             (equal? (jolt-ex-info-record-class-name v) "clojure.lang.Compiler$CompilerException")
             (jolt-with-mutex jolt-load-wrap-mutex
               (hashtable-ref jolt-load-wrap-origins v #f)))
        raw)))
;; A throwable's frames are those of where it was CONSTRUCTED, as the JVM fills
;; them in (Throwable's constructor calls fillInStackTrace): one built here and
;; never thrown -- handed to a callback, logged, returned as a value -- has its
;; stack trace too.
(define (jolt-capture-throwable! v)
  (call/cc (lambda (k)
             (jolt-remember-throw! v k (jolt-site-snapshot))))
  v)
;; The same capture for a HOST condition (a fault raised outside jolt-throw:
;; car of a non-pair, a bad flvector index). Installed by the cli's run wrapper
;; via with-exception-handler, which runs BEFORE the stack unwinds — a guard's
;; handler runs after, when the frames are already gone. Identity-tagged with
;; the condition itself, which is what jolt-unwrap-throw hands the reporter for
;; a non-&jolt-throw raise. jolt throws skip this (they captured already, with
;; the RIGHT identity — overwriting would orphan their k).
;; The condition the stash below describes. A fault a `guard` catches never
;; reaches this handler (the guard's own is nearer), so the catch boundary
;; snapshots the site itself when it converts the condition (java/
;; host-faults.ss) — unless this handler already did, which is what the
;; identity says.
(define jolt-fault-captured (sa-make-fresh-parameter #f))
(define (jolt-capture-fault! c)
  (unless (jolt-throw-condition? c)
    ;; NO call/cc here: Chez already attaches &continuation to a serious
    ;; condition, and jolt-error-continuation reads it — a per-raise capture
    ;; would heap-freeze a whole stack for every INTERNALLY-CAUGHT host
    ;; condition, which a hot raise path cannot afford. Only the site pair is
    ;; stashed; an O(1) read.
    (jolt-fault-captured c)
    (jolt-throw-sitep (jolt-live-site))))
;; The site pair the vreg holds now, or #f.
(define (jolt-live-site) (jolt-site-snapshot))
;; The value a raise carries, as jolt code sees it. A &jolt-throw condition
;; unwraps to the value it wraps. A raw Chez condition — a fault the host itself
;; raised, such as a primitive handed nil — becomes a typed jolt throwable, so a
;; catch binds something with a class, a message and the Throwable surface, and
;; a catch clause dispatches on that class like on any other. The conversion is
;; the java layer's (java/host-faults.ss installs it); until that file loads a
;; condition passes through as itself.
(define jolt-fault->throwable (lambda (c) c))
(define (jolt-unwrap-throw x)
  (cond ((jolt-throw-condition? x) (jolt-throw-condition-value x))
        ((condition? x) (jolt-fault->throwable x))
        ((jolt-kill? x) (jolt-kill-throwable x))
        (else x)))
;; The raw condition a converted fault came from, or #f: the reporter reads the
;; continuation Chez attached to it (source-registry.ss). Installed with the
;; conversion.
(define jolt-fault-condition-of (lambda (v) #f))
;; ex-info builds a jolt-ex-info-record (NOT a pmap — pmap?/coll?/seqable?/ifn?
;; /associative?/counted? are naturally false). Arity 2 (msg data) or 3 (msg data cause).
;; No :jolt/class field on plain ex-info — class defaults to clojure.lang.ExceptionInfo
;; via ex-info-class in records-interop.ss.
;;
;; nil data reads back as {}, not nil: ExceptionInfo's constructor rejects a null
;; map, so an ExceptionInfo whose data is nil cannot exist and (ex-data (ex-info
;; "m" nil)) is {}. Coercing HERE covers every caller — the emitter lowers the
;; ex-info native op to a direct call to this procedure, so a wrapper around the
;; clojure.core/ex-info var root would miss every compiled call site. It is also
;; what makes (some? (ex-data e)) a sound "is this an ExceptionInfo" test, which
;; is how the analyzer's throw-message tells one from a host throwable.
;;
;; A throwable that genuinely has NO data is a different construction:
;; jolt-host-throwable / throw-jvm, which is what the JVM raises wherever
;; ex-data is nil.
(define (jolt-ex-info msg data . more)
  (jolt-capture-throwable!
    (make-jolt-ex-info-record jolt-ex-info-class-name msg
                              (if (null? more) jolt-nil (car more))
                              (if (jolt-nil? data) empty-pmap data) 0)))
;; A host-constructed throwable (RuntimeException. etc.): a jolt-ex-info-record
;; carrying its canonical JVM class-name, so (class …) / instance? / .getMessage /
;; ex-message all reflect the real type.
;; java.text.ParseException carries an int error offset (getErrorOffset). Stored
;; in the record's error-offset field.
;; A throwable with what its accessors answer: FileSystemException's #(file other
;; reason), URISyntaxException's #(input reason index) and PatternSyntaxException's
;; #(description index pattern), read by throwable-detail-method (records-interop.ss).
(define (jolt-host-throwable/detail class-name msg detail)
  (let ((t (jolt-host-throwable class-name msg)))
    (jolt-ex-info-record-error-offset-set! t detail)
    t))

;; ...and one constructed with a nil cause GIVEN, marked as set
;; (jolt-cause-given-nil) in the one allocation.
(define (jolt-host-throwable/nil-cause class-name msg)
  (jolt-capture-throwable!
    (make-jolt-ex-info-record class-name msg jolt-nil jolt-nil jolt-cause-given-nil)))
(define (jolt-host-throwable class-name msg . more)
  (jolt-capture-throwable!
    (make-jolt-ex-info-record class-name msg
                              (if (null? more) jolt-nil (car more))
                              jolt-nil 0)))

;; throw-jvm: raise a typed JVM throwable by simple class name.
;; (throw-jvm 'NoSuchElementException msg) -> (jolt-throw (jolt-host-throwable
;;   "java.util.NoSuchElementException" msg)). The symbol->FQN table covers the
;; common exception types so call sites read as a bare symbol; an explicit FQN
;; string is also accepted for anything not in the table.
;; An unlisted simple name resolves through the modeled class hierarchy once
;; class-hierarchy.ss loads (it patches this to jch-fqn-of-simple). Until then —
;; during early boot before that file loads — a bare name is the only answer.
(define jvm-throwable-fqn-fallback (lambda (sym) (symbol->string sym)))
(define jvm-throwable-fqn
  (lambda (sym)
    (case sym
      ((IllegalArgumentException) "java.lang.IllegalArgumentException")
      ((IllegalStateException) "java.lang.IllegalStateException")
      ((ArithmeticException) "java.lang.ArithmeticException")
      ((NumberFormatException) "java.lang.NumberFormatException")
      ((UnsupportedOperationException) "java.lang.UnsupportedOperationException")
      ((NoSuchElementException) "java.util.NoSuchElementException")
      ((NoSuchFieldException) "java.lang.NoSuchFieldException")
      ((IndexOutOfBoundsException) "java.lang.IndexOutOfBoundsException")
      ((ClassCastException) "java.lang.ClassCastException")
      ((NullPointerException) "java.lang.NullPointerException")
      ((ArityException) "clojure.lang.ArityException")
      ((IllegalAccessError) "java.lang.IllegalAccessError")
      (else (jvm-throwable-fqn-fallback sym)))))
(define (throw-jvm type msg)
  (jolt-throw (jolt-host-throwable (jvm-throwable-fqn type) msg)))
;; A nil where a JDK method takes an array buffer (byte[], char[]): the
;; NullPointerException its first read of the length raises, NAME being the
;; JDK's parameter name. One seam for every buffer converter, so none of them
;; renders nil as an empty buffer or reports it as the wrong type.
(define (throw-null-array name)
  (throw-jvm 'NullPointerException
             (string-append "Cannot read the array length because \"" name "\" is null")))

;; --- host interop ------------------------------------------------------------
;; (.method target arg*) with method in backend supported-host-methods
;; (isDirectory/listFiles) lowers to (jolt-host-call "method" target arg*). Those
;; map onto Chez path operations when the receiver is a path STRING; a File value
;; is intercepted by io.ss's wrapper before reaching here. Any other receiver (a
;; deftype/record with its own .isDirectory) routes to the normal method dispatch
;; instead of misapplying file ops to it. record-method-dispatch is loaded later
;; (records.ss) and resolved at call time.
(define (jolt-host-call method target . args)
  (cond
    ((and (string=? method "isDirectory") (string? target)) (if (file-directory? target) #t #f))
    ;; in the OS's order, as java.io/nio list (io.ss os-directory-list)
    ((and (string=? method "listFiles") (string? target)) (list->cseq (os-directory-list target)))
    (else (record-method-dispatch target method (apply jolt-vector args)))))

;; --- var cells: late-bound global roots (Clojure vars) -----------------------
;; A var is a mutable cell keyed by "ns/name". A `:def` sets the root; a `:var`
;; reference reads it at use time (late binding), so a forward/mutually-recursive
;; reference resolves to whatever the cell holds when the call actually runs.
;; declare / (def name) with no init, and a forward var-deref on a not-yet-defined
;; name, reserve a cell whose root is a per-cell unbound sentinel. Per-cell (not a
;; single global) so it names its var like the JVM's Var$Unbound, and every read
;; surface (a plain read, var-get, deref/@) returns the SAME object.
(define-record-type jolt-var-unbound (fields ns name) (nongenerative jolt-var-unbound-v1))
;; `defined?` distinguishes a genuinely interned var (def / declare / a native-op
;; cell) from a cell lazily materialised by a forward `var-deref` / `(var x)` on a
;; not-yet-defined name — `resolve` returns the cell iff defined?.
;; ns-unmap clears it. Avoids the (def x nil) edge of probing the root.
;; meta and macro? live IN the cell, not in side-tables keyed by it. They used to
;; be two eq-hashtables, which a Chez hashtable's lack of thread safety made a
;; hazard: a def on one thread writing them while another reads is unsynchronized
;; mutation, and the damage surfaces as a fault inside the collector. A field is
;; safe (two threads writing one field write a whole value, never a torn
;; structure) and it is FASTER than the lookup it replaces, which matters because
;; macro-var? is on the analyzer's hot path.
;;
;; dyn-bound? is the "has this var EVER had a thread binding" flag — Clojure's
;; Var.threadBound, and the whole reason a var read is not O(binding depth). See
;; dyn-binding.ss, which owns it; it lives here because it has to be a field for
;; the same reason meta and macro? are.
(define-record-type var-cell
  (fields ns name (mutable root) (mutable defined?) (mutable meta) (mutable macro?)
          (mutable dyn-bound?) (mutable dynamic?))
  (nongenerative var-cell-v5))
(jolt-var-value-install! var-cell?
                         (lambda (a b) (and (string=? (var-cell-ns a) (var-cell-ns b))
                                            (string=? (var-cell-name a) (var-cell-name b))))
                         (make-var-cell "jolt.probe" "a" #f #f #f #f #f #f)
                         (make-var-cell "jolt.probe" "b" #f #f #f #f #f #f))
(define var-table (make-hashtable string-hash string=?))
(define var-table-mu (make-mutex))
;; var-table-mu covers EVERY mutation of var-table and of ns-has-vars-set below
;; (jolt-var's insert, declare-var!'s insert, def-var!'s index write, remove-ns's
;; sweep in ns.ss, the gate harnesses' prune) and every WHOLE-TABLE scan
;; (var-table-cells / var-table-entries). Single-key reads deliberately take no
;; lock. The asymmetry is not an oversight, so here is the reasoning in full,
;; against Chez 10's implementation.
;;
;; A STRONG general hashtable — which this is, unlike the weak-eq side-tables
;; elsewhere in the runtime — never mutates existing structure on the read path or
;; on a resize. s/newhash.ss: a non-resizing insert is one vector-set! of a
;; fully-formed list (`(cons (cons x v) bucket)`), an update is one set-cdr! of a
;; value, and adjust! builds a COMPLETE new bucket vector out of fresh spine
;; conses, leaving the old one untouched, then publishes it with a single
;; ht-vec-set!. $gen-hashtable-ref snapshots ht-vec once and takes its mask from
;; that same vector, so the index cannot be torn. A reader therefore walks a
;; consistent structure and the worst it can observe is a STALE MISS — which
;; jolt-var's double-check turns into a lock acquisition and a re-read.
;;
;; Measured, 16 threads probing-then-inserting 15k fresh keys each: with writers
;; unlocked, ~8.6k of 240k entries lost and no crash; with writers serialized and
;; reads still unlocked, 240k of 240k, repeatably. Lost entries were the real bug
;; (a vanished cell means the next lookup interns a fresh one and the previous
;; root is gone), and serializing writers is the whole fix.
;;
;; This does NOT generalize to the weak-eq tables. Their adjust! (s/library.ss)
;; relinks live cells in place with $set-tlc-next! while a reader may be walking
;; them, and the reader is unsafe primitive code, so an unlocked read there hangs
;; or faults. That is why those tables take locks (or go per-thread) and this one
;; does not. Do not "unify" the two policies.
;;
;; Locking the single-key read would cost 70 -> 95 ns on a probe, on a path
;; var-deref hits per var reference at an uncached site. It buys nothing here.
;;
;; Interning has to be atomic or two threads racing the same NEW name would each
;; get their own cell, and a def through one would be invisible through the other.
;; Double-checked: the hit path (every name after the first) takes no lock, and the
;; insert re-checks under the lock.
;; ns -> hashtable(name -> cell): the per-namespace index of var-table, kept in
;; lockstep with it under var-table-mu (both insert sites below, remove-ns's
;; sweep in ns.ss, and rebuild-ns-cells-index! for the gate harnesses' prune).
;; refer / ns-publics / ns-map / all-ns answer from a bucket instead of
;; scanning every interned var in the image — the scan made ONE refer cost
;; O(total vars) and a program load O(namespaces x total vars). The hotscaling
;; gate pins the shape (a tiny ns's ns-publics is independent of image size).
(define ns-cells-index-box (box (make-hashtable string-hash string=?)))
;; Fast-path bucket for clojure.core, which accounts for the majority of var
;; lookups and var-cache initializers during AOT replay. Cleared on rebuild or
;; remove-ns of clojure.core.
(define core-cells-bucket #f)
(define (ns-cells-ref ns name)
  (let ((b (if (string=? ns "clojure.core")
               (or core-cells-bucket (hashtable-ref (unbox ns-cells-index-box) ns #f))
               (hashtable-ref (unbox ns-cells-index-box) ns #f))))
    (and b (hashtable-ref b name #f))))
(define (ns-cells-add! c)                ; caller holds var-table-mu
  (let* ((ns (var-cell-ns c))
         (idx (unbox ns-cells-index-box))
         (existing (hashtable-ref idx ns #f)))
    (if existing
        (hashtable-set! existing (var-cell-name c) c)
        (let ((b (make-hashtable string-hash string=?)))
          (hashtable-set! b (var-cell-name c) c)
          (memory-order-release)
          (hashtable-set! idx ns b)
          (when (string=? ns "clojure.core") (set! core-cells-bucket b))))))
(define (ns-cells-remove-ns!/locked nm)  ; caller holds var-table-mu
  ;; Overwrite with #f rather than hashtable-delete! so unlocked ns-cells-ref
  ;; readers never race a table deletion.
  (hashtable-set! (unbox ns-cells-index-box) nm #f)
  (when (string=? nm "clojure.core") (set! core-cells-bucket #f)))
;; a LOCKED snapshot of one namespace's cells (like var-table-cells, the lock
;; covers only the snapshot — callers iterate outside it).
(define (ns-cells-list ns)
  ;; code that loads on demand may own vars here before it has run (a lazy
  ;; namespace unit, a lazy host file): load it first, so refer, ns-publics and
  ;; ns-interns see what an eager boot would (var-table-miss-hook, below; no lock
  ;; held here)
  (when var-table-miss-hook (var-table-miss-hook ns #f))
  (jolt-with-mutex var-table-mu
    (let ((b (hashtable-ref (unbox ns-cells-index-box) ns #f)))
      (if b (vector->list (hashtable-values b)) '()))))
;; Publish all definitions made during a lazy namespace's load and switch every
;; 'lazy cell in NS to the fast-path #f state (preserving #t on bound vars).
(define (jolt-clear-lazy-ns-cells! ns)
  (let ((cells (jolt-with-mutex var-table-mu
                 (let ((b (hashtable-ref (unbox ns-cells-index-box) ns #f)))
                   (if b (hashtable-values b) '#())))))
    (when (fx>? (vector-length cells) 0)
      (memory-order-release)
      (vector-for-each
        (lambda (c)
          (when (eq? (var-cell-dyn-bound? c) 'lazy)
            (var-cell-dyn-bound?-set! c #f)))
        cells))))
(define (jolt-mark-lazy-ns-cells! ns)
  (let ((cells (jolt-with-mutex var-table-mu
                 (let ((b (hashtable-ref (unbox ns-cells-index-box) ns #f)))
                   (if b (hashtable-values b) '#())))))
    (when (fx>? (vector-length cells) 0)
      (vector-for-each
        (lambda (c)
          (when (and (not (var-cell-defined? c))
                     (not (var-cell-dyn-bound? c)))
            (var-cell-dyn-bound?-set! c 'lazy)))
        cells)
      (memory-order-release))))
(define (ns-index-names)
  (jolt-with-mutex var-table-mu
    (let-values (((ks vs) (hashtable-entries (unbox ns-cells-index-box))))
      (let ((n (vector-length ks)))
        (let loop ((i 0) (acc '()))
          (if (fx=? i n)
              (list->vector acc)
              (loop (fx+ i 1)
                    (if (vector-ref vs i) (cons (vector-ref ks i) acc) acc))))))))
;; the gate harnesses prune var-table wholesale by KEY; they call this after,
;; instead of teaching the prune loop about buckets. Publishes a fresh table
;; atomically instead of hashtable-clear! so unlocked readers stay sound.
(define (rebuild-ns-cells-index!)
  (jolt-with-mutex var-table-mu
    (let ((fresh (make-hashtable string-hash string=?))
          (core #f))
      (vector-for-each
        (lambda (c)
          (let* ((ns (var-cell-ns c))
                 (b (or (hashtable-ref fresh ns #f)
                        (let ((b (make-hashtable string-hash string=?)))
                          (hashtable-set! fresh ns b)
                          (when (string=? ns "clojure.core") (set! core b))
                          b))))
            (hashtable-set! b (var-cell-name c) c)))
        (hashtable-values var-table))
      (memory-order-release)
      (set! core-cells-bucket core)
      (set-box! ns-cells-index-box fresh))))

;; Code that loads on demand has no vars until it does: a namespace unit (ns.ss
;; register-lazy-ns-unit!) or a lazy host file that defines vars (lazy-shims.ss,
;; jolt.host/json-parse-string), so a var looked up or interned with no cell asks
;; first. Lazy host vars with only a declaration use the unbound hook below. #f
;; until one registers, so a runtime with none tests one variable per miss.
;; Called with no lock held.
(define var-table-miss-hook #f)
;; Lazy AOT namespace loading flag for `jolt run` / tasks / -m (#2590).
;; Lives in rt.ss (not compile-eval.ss) so compiler-dropped built binaries
;; still have it bound when loader.ss is included. ON by default; disabled by
;; JOLT_LAZY_NS=0/false/no/off or --no-lazy-ns / --eager-ns.
(define jolt-lazy-ns-flag #t)
(define (jolt-lazy-ns-set-on!) (set! jolt-lazy-ns-flag #t))
(define (jolt-lazy-ns-set-off!) (set! jolt-lazy-ns-flag #f))
(define (jolt-lazy-ns-enabled?)
  (and jolt-lazy-ns-flag
       (let ((e (getenv "JOLT_LAZY_NS")))
         (not (and (string? e) (> (string-length e) 0)
                   (or (string=? e "0") (string-ci=? e "false")
                       (string-ci=? e "no") (string-ci=? e "off")))))))

;; Lazy namespace hooks: registered by lazy compiled units (ns.ss) and lazy AOT
;; namespaces (loader.ss). When a namespace is pending lazy, (jolt-var ns name)
;; creates and returns the real var-cell with dyn-bound? = 'lazy WITHOUT loading
;; the namespace yet; the first var-cell-deref / var-get / resolve / meta /
;; binding forces the namespace via jolt-force-lazy-cell!, which populates that
;; same cell in place and clears 'lazy to #f (zero overhead on steady-state reads).
(define jolt-lazy-ns-pending? #f)
(define jolt-lazy-ns-force! #f)
(define (add-lazy-ns-hooks! pending? force!)
  (let ((pp jolt-lazy-ns-pending?) (pf jolt-lazy-ns-force!))
    (set! jolt-lazy-ns-pending?
          (if pp (lambda (ns) (or (pending? ns) (pp ns))) pending?))
    (set! jolt-lazy-ns-force!
          (if pf (lambda (ns) (or (force! ns) (pf ns))) force!))))
(define (jolt-force-lazy-ns! ns)
  (when (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns))
    (when jolt-lazy-ns-force! (jolt-lazy-ns-force! ns))))
(define (jolt-force-lazy-cell! cell)
  (when (eq? (var-cell-dyn-bound? cell) 'lazy)
    (let ((ns (var-cell-ns cell)))
      ;; Keep 'lazy set while forcing so concurrent readers block until the
      ;; namespace finishes loading instead of observing jolt-var-unbound.
      ;; Re-entrant reads on the loading thread return immediately while
      ;; jolt-lazy-ns-pending? remains #t.
      (when jolt-lazy-ns-force! (jolt-lazy-ns-force! ns))
      (unless (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns))
        (memory-order-release)
        (when (eq? (var-cell-dyn-bound? cell) 'lazy)
          (var-cell-dyn-bound?-set! cell #f))))))
;; Lazy host shims also ask when a declaration left an unbound cell. Namespace
;; units use only the missing-cell hook above: their declarations need the unit's
;; real definitions, and ordinary unbound vars must not trigger a namespace load.
(define var-table-unbound-miss-hook #f)
(define (add-var-table-unbound-miss-hook! f)
  (set! var-table-unbound-miss-hook f))
;; Metadata-only declarations load a lazy namespace unit, whose definitions they
;; describe, but must not load a lazy host shim just to attach its var's metadata.
(define var-table-lazy-shim-autoload? (sa-make-fresh-parameter #t))
;; F: (ns "ns/name") -> true when it loaded something, so the miss looks again;
;; (ns #f) is a listing of NS (ns-cells-list), which wants every var there.
;; Hooks chain, newest first: a miss stops at the first that loads, a listing
;; asks them all.
(define (add-var-table-miss-hook! f)
  (let ((prev var-table-miss-hook))
    (set! var-table-miss-hook
          (if prev
              (lambda (ns k) (if k (or (f ns k) (prev ns k)) (begin (f ns k) (prev ns k))))
              f))))
(define (var-table-miss! ns name)
  (and var-table-miss-hook
       (var-table-miss-hook ns (string-append ns "/" name))
       (ns-cells-ref ns name)))
(define (var-table-live-or-miss! ns name)
  (let ((c (ns-cells-ref ns name)))
    (cond ((not c) (var-table-miss! ns name))
          ((eq? (var-cell-dyn-bound? c) 'lazy)
           (jolt-force-lazy-cell! c)
           c)
          ((and (jolt-var-unbound? (var-cell-root c)) var-table-unbound-miss-hook)
           (or (and (var-table-unbound-miss-hook ns (string-append ns "/" name))
                    (ns-cells-ref ns name))
               c))
          (else c))))
(define (jolt-var ns name)
  (or (let ((c (ns-cells-ref ns name)))
        (cond ((not c)
               (if (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns))
                   #f
                   (var-table-miss! ns name)))
              ((and (not (eq? (var-cell-dyn-bound? c) 'lazy))
                    (jolt-var-unbound? (var-cell-root c))
                    var-table-unbound-miss-hook)
               (or (and (var-table-unbound-miss-hook ns (string-append ns "/" name))
                        (ns-cells-ref ns name))
                   c))
              (else c)))
      (let ((k (string-append ns "/" name)))
        (jolt-with-mutex var-table-mu
          (or (ns-cells-ref ns name) (var-table-add! ns name k))))))
(define (var-table-add! ns name k)       ; caller holds var-table-mu
  (let* ((lazy? (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns)))
         (c (or (hashtable-ref documented-cells k #f)
                (make-var-cell ns name (make-jolt-var-unbound ns name)
                               #f #f #f (if lazy? 'lazy #f) #f))))
    (hashtable-delete! documented-cells k)
    (when (and lazy? (not (var-cell-dyn-bound? c)))
      (var-cell-dyn-bound?-set! c 'lazy))
    (memory-order-release)
    (hashtable-set! var-table k c)
    (ns-cells-add! c)
    c))
(define (make-unbound-cell ns name)
  (make-var-cell ns name (make-jolt-var-unbound ns name) #f #f #f #f #f))
;; The var clojure.core's docs name (9N-docs.clj). They load before the files that define
;; eval, load and a few others, and name some that a host or a binary with no compiler
;; never has, so one that is not there yet waits outside var-table until something refers
;; to it or defines it. Neither touches the metadata it finds.
(define documented-cells (make-hashtable string-hash string=?))
(define (documented-var ns name)
  (let ((k (string-append ns "/" name)))
    (or (var-table-live-or-miss! ns name)
        (jolt-with-mutex var-table-mu
          (or (ns-cells-ref ns name)
              (hashtable-ref documented-cells k #f)
              (let ((c (make-unbound-cell ns name)))
                (hashtable-set! documented-cells k c)
                c))))))
;; A whole-table scan is the one read that DOES need the lock, and for a different
;; reason than a rehash: hashtable-keys/values read ht-size, allocate a
;; zero-filled vector of that length, then walk the buckets bounded by both. A
;; concurrent insert truncates the result; a concurrent remove-ns leaves trailing
;; FILL slots, and every caller here immediately does (var-cell-ns c) on each
;; element, which on a fill 0 is an error that takes down whatever was running.
;; Measured: 3000 scans racing a grow/shrink writer produced 1.66M slots that were
;; fill rather than entries.
;;
;; The lock covers only the snapshot. Callers iterate the returned vector outside
;; it, so no caller's body (jolt-assoc, intern-ns!, the image walker) runs under
;; the lock.
(define (var-table-cells) (jolt-with-mutex var-table-mu (hashtable-values var-table)))
(define (var-table-entries)
  (jolt-with-mutex var-table-mu
    (let-values (((ks vs) (hashtable-entries var-table))) (cons ks vs))))
;; non-creating lookup (resolve / find-var / ns-unmap): #f when absent, so a
;; probe never interns an empty cell.
(define (var-cell-lookup ns name)
  (var-table-live-or-miss! ns name))

;; Where the source a position NAMES can be opened. A namespace loaded off a
;; root is named by its classpath name ("mylib/where.clj", reader.ss
;; rdr-file-name-of), which is not a path from anywhere in particular; the loader
;; installs the lookup back to where it found it (loader.ss ldr-source-location),
;; and anything else is already a location.
(define jolt-source-location (lambda (name) name))
(define (set-jolt-source-location! proc) (set! jolt-source-location proc))

;; A file path the way a report shows it: relative to the directory the program
;; was started from as ./…, under the home directory as ~/…, else as it is --
;; jank's rule. A classpath name shows as the location it was loaded from. The started-from directory is JOLT_PWD when the launcher cd'd
;; away from it (bin/jolt) and the process directory otherwise. A path that
;; already starts with ./ is only tidied (a project-relative argument used to
;; arrive as ././x.clj).
(define (jolt-display-path name)
  (define p (if (string? name) (jolt-source-location name) name))
  (define (under? p dir)
    (and (string? dir) (> (string-length dir) 0)
         (> (string-length p) (string-length dir))
         (string=? (substring p 0 (string-length dir)) dir)
         (char=? (string-ref p (string-length dir)) #\/)))
  (define (strip-dot p)
    (let loop ((p p))
      (if (and (> (string-length p) 2) (string=? (substring p 0 2) "./"))
          (loop (substring p 2 (string-length p)))
          p)))
  (cond
    ((not (string? p)) p)
    ((and (> (string-length p) 0) (char=? (string-ref p 0) #\/))
     (let ((cwd (or (getenv "JOLT_PWD") (guard (_ (#t #f)) (current-directory))))
           (home (getenv "HOME")))
       (cond ((under? p cwd) (string-append "./" (substring p (+ 1 (string-length cwd)) (string-length p))))
             ((under? p home) (string-append "~/" (substring p (+ 1 (string-length home)) (string-length p))))
             (else p))))
    ((and (> (string-length p) 1) (string=? (substring p 0 2) "./"))
     (string-append "./" (strip-dot p)))
    (else p)))
;; A direct-linked call to a seed var binds the var's root ONCE, when the def
;; that holds the site loads (backend emit-invoke, jolt.host/seed-callable?).
;; The compile-time check proved the root a procedure in the same seed, so
;; anything else here is a runtime that does not match the build — say so
;; rather than let the site fail on its first call with a bare Chez error.
(define (jolt-seed-root cell)
  (when (eq? (var-cell-dyn-bound? cell) 'lazy)
    (jolt-force-lazy-cell! cell))
  (let ((r (var-cell-root cell)))
    (if (procedure? r)
        r
        ;; Not bound to a procedure HERE: a var of a file this binary left out
        ;; (jolt.host/scheme-eval-string in a build that dropped the compiler
        ;; half), or a root some other runtime gave a value. The hoist runs when
        ;; the REFERENCING namespace loads, and a kept def that names such a var
        ;; without calling it has to load -- a default build prunes nothing, so
        ;; jolt.scheme's eval-string is present in a program that only ever
        ;; calls proc. The error moves to the call, naming the var.
        (lambda args
          (error 'jolt-seed-root
                 (string-append "direct-linked seed var " (var-cell-ns cell) "/" (var-cell-name cell)
                                " is not bound to a procedure in this runtime"))))))
(define (var-deref ns name) (var-cell-root (jolt-var ns name)))
;; def-var! / declare-var! return the VAR CELL, not the value — Clojure's `def`
;; evaluates to #'ns/name (a first-class var), so (var? (def x 1)) is true and
;; (pr-str (def x 1)) is "#'ns/x". The prelude's def-var! forms discard the
;; return, so this is transparent there.
;; proc -> (ns . name) for the var it was def'd into, so (class a-fn) can report a
;; JVM-style class name and clojure.spec.alpha's fn-sym can recover the symbol of a
;; bare-fn predicate. Weak so GC'd fns drop out. Last def of a given proc wins.
(define proc-name-tbl (make-weak-eq-hashtable))
;; The check and the set have to be one atomic step (first def of a proc wins), and
;; a def can come from any thread — nREPL sessions evaluate on their own.
;;
;; The READS take the same mutex, through proc-name-of. Serializing writers alone
;; would leave the case that actually bites: a hashtable-ref concurrent with a
;; hashtable-set! that rehashes reads a table mid-move, and the damage surfaces
;; later inside the collector naming nothing. Every read is cold — printing a fn's
;; arity name (seq.ss), the image walker (state-image.ss), the class arm
;; (java/host-class.ss) — so none of them can afford to skip it either.
(define proc-name-mu (make-mutex))
(define (proc-name-of v) (jolt-with-mutex proc-name-mu (hashtable-ref proc-name-tbl v #f)))
;; Name a procedure def-var! never saw. A core fn in VALUE position compiles to
;; the runtime's own procedure, not the var's root, and a native that is
;; set!-extended after its def-var! leaves that procedure unnamed -- so an image,
;; which writes a procedure as its var name, could not write values built from it.
;; post-prelude.ss calls this once everything has finished extending; the shared
;; file reaches it through this rather than the table, so the Gambit host can shim
;; it (jolt-6cwk).
(define (register-proc-name! v ns name)
  (jolt-with-mutex proc-name-mu (hashtable-set! proc-name-tbl v (cons ns name)))
  v)
;; "ns/name" of every var defined more than once with a value. Guarded by
;; var-table-mu like the other var-table side sets; reads are single-key.
;;
;; "Defined more than once" is about what a PROGRAM does: the inline pass may
;; not splice a var an app defs twice (passes.clj), and seed-callable? will not
;; direct-call one the app has redefined (host-contract.ss). The boot itself
;; asserts many natives more than once — deref six times, one per
;; set!-extended layer of jolt-deref (vars.ss, atoms.ss, dyn-binding.ss,
;; natives-transduce.ss, java/concurrency.ss, post-prelude.ss); __close four;
;; map?, coll?, decimal? three; 49 clojure.core vars in all — and every one of
;; those read as a redefinition, so a built app called each of them through
;; the var cell and a generic invoke where swap!, asserted once, was a hoisted
;; direct call (~12 ns a call, and what #1008 lowered deref to a native op to
;; escape — which bypassed the var for good and broke a library that rebinds
;; it, jolt#1045). A boot re-assertion is not an app redefinition: once the
;; runtime image has finished booting, a var the boot defined twice is one
;; definition to everything compiled after it, with its root final. The set
;; is cleared at that point (var-redefined-clear!, from hc-runtime-image-
;; booted!: loader.ss for the CLI and `jolt build`, gate-boot.ss for the pass
;; gates) and fills again with the app's own redefinitions. The seed mint
;; never reaches that point, so core's own double definitions stay marked
;; while core compiles, which is what the mint's inline pass needs.
(define var-redefined-set (make-hashtable string-hash string=?))
;; The type checker asks for every call of a library fn, so a program that redefines
;; nothing gets its answer without the lock or the key.
(define (var-redefined? ns name)
  (and (fx> (hashtable-size var-redefined-set) 0)
       (jolt-with-mutex var-table-mu
         (hashtable-contains? var-redefined-set (string-append ns "/" name)))))
(define (var-redefined-clear!)
  (jolt-with-mutex var-table-mu (hashtable-clear! var-redefined-set)))
;; --- one object per literal site, however many copies of it run ------------------
;; A literal that builds an object with identity -- a quoted list or symbol, a
;; regex, a constant collection literal -- is ONE object per source site on the
;; JVM (a class constant): (identical? (f) (f)) holds for (defn f [] #"a+"). The
;; inline pass copies a fn's body into its callers, and each copy hoisting its
;; own construction made one object per copy. So the pass stamps such a literal
;; in a body it stashes with a site id (jolt.passes stamp-site-consts), and every
;; copy -- the fn's own emission included -- asks this table for the object. The
;; back end hoists the call, so it runs once per def load, not per evaluation.
;; Reads are unlocked (a single-key read of a strong table, as var-table).
(define site-const-tbl (make-hashtable string-hash string=?))
(define site-const-mu (make-mutex))
(define (jolt-site-const id make)
  (or (hashtable-ref site-const-tbl id #f)
      (let ((v (make)))
        (jolt-with-mutex site-const-mu
          (or (hashtable-ref site-const-tbl id #f)
              (begin (hashtable-set! site-const-tbl id v) v))))))

;; --- linked vars: a root that is also a top-level Scheme binding --------------
;; The seed is minted direct-linked (bootstrap.ss): a core def is emitted as
;;   (define jv$ns/name <init>)
;;   (def-var-linked! "ns" "name" 'jv$ns/name jv$ns/name (lambda (v) (set! jv$ns/name v)) meta)
;; and a core->core call applies jv$ns/name — one top-level load, no
;; var-cell-deref, no jolt-invokeN. The binding and the var's root have to stay
;; ONE value, or a redefinition splits the world: direct callers on the old
;; root, var-routed callers (an app's, the REPL's) on the new. So every write of
;; a var root goes through var-root-set!, which hands a linked var's new root to
;; the setter its def registered. A (def …) in clojure.core, alter-var-root,
;; with-redefs, ns-unmap and a world-image restore are then visible to core's
;; own direct calls — more than JVM Clojure's direct-linked core offers — for
;; one hashtable probe per ROOT WRITE, never per call or per read.
;;
;; Writes take the mutex (namespaces load in parallel, and concurrent inserts
;; into a strong hashtable lose each other — see var-table above).
(define var-linked-tbl (make-eq-hashtable))
(define var-linked-mu (make-mutex))
;; C's row, or #f. The table is keyed by address, so an insert on another thread can move
;; the cells under a reader, and a remove-ns there makes it fault. A row missed here would
;; move the root and leave the binding behind.
(define (var-linked-row c)
  (if jolt-mt?
      (jolt-with-mutex var-linked-mu (hashtable-ref var-linked-tbl c #f))
      (hashtable-ref var-linked-tbl c #f)))
;; Called with the cell on every root write once something installs it: the
;; inline stash (host-contract.ss) drops a body stashed by a direct-linked REPL
;; form when its var is written again, since a caller compiled after that must
;; not splice the old body. #f until then, so a root write pays one test.
(define var-root-write-hook #f)
(define (set-var-root-write-hook! f) (set! var-root-write-hook f))
;; Two notes for the namespace cache (loader.ss, "what an artifact is good for"),
;; which installs the hooks. note-var-edit!: a var of NS was given a new root ('root) or
;; defined, unmapped, removed or given metadata ('def). note-compile-input!: a
;; compile ran code of namespace NS, or read something that code computed; #f
;; when whose code it was isn't known.
(define var-edit-hook #f)
(define compile-input-hook #f)
(define (set-aot-hooks! edit input) (set! var-edit-hook edit) (set! compile-input-hook input))
(define (note-var-edit! ns kind) (when var-edit-hook (var-edit-hook ns kind)))
(define (note-compile-input! ns) (when compile-input-hook (compile-input-hook ns)))
;; Bumped when what a symbol in already-compiled source would expand or resolve
;; to changes: a macro's expander is replaced, a name is unmapped, a refer
;; points a name at another var or a def replaces one, a protocol or a type is
;; defined again. The JVM expands and resolves a form once, when it compiles
;; it, so a later recompile from the stored source (the runtime specializer,
;; specialize.ss spec-owner-reg) is
;; only faithful while this has not moved since the source was registered.
;;
;; Three counters. This one moves for what reaches every namespace: a
;; protocol, a type, a namespace removed. A refer, an unmap, or a def taking a
;; name over from a refer changes what the name means in ONE namespace, and
;; moves only that namespace's (jolt-ns-resolve-bump!), so the sites of every
;; other namespace stay faithful. A site keeps jolt-resolve-epoch-in its own
;; namespace: the sum of both, which, as neither ever goes down, is the same
;; only while neither has moved.
;;
;; A macro redefinition changes the expansion even when the var resolves
;; to the same cell. Include it in the specializer's invalidation check.
(define jolt-macro-epoch 0)
(define jolt-resolve-epoch 0)
(define (jolt-resolve-epoch-bump!) (set! jolt-resolve-epoch (fx+ jolt-resolve-epoch 1)))
(define jolt-ns-epochs (make-hashtable string-hash string=?))
(define jolt-ns-epochs-mu (make-mutex))
(define (jolt-ns-epoch-box ns)
  (or (hashtable-ref jolt-ns-epochs ns #f)
      (jolt-with-mutex jolt-ns-epochs-mu
        (or (hashtable-ref jolt-ns-epochs ns #f)
            (let ((b (box 0)))
              (hashtable-set! jolt-ns-epochs ns b)
              b)))))
(define (jolt-ns-resolve-bump! ns)
  (if (string? ns)
      (let ((b (jolt-ns-epoch-box ns)))
        (jolt-with-mutex jolt-ns-epochs-mu (set-box! b (fx+ (unbox b) 1))))
      (jolt-resolve-epoch-bump!)))
(define (jolt-resolve-epoch-in/names ns)
  (if (string? ns)
      (fx+ jolt-resolve-epoch (unbox (jolt-ns-epoch-box ns)))
      jolt-resolve-epoch))
(define (jolt-resolve-epoch-in ns)
  (fx+ jolt-macro-epoch (jolt-resolve-epoch-in/names ns)))
(define (var-root-set! c v)
  (when var-root-write-hook (var-root-write-hook c))
  (when (and (var-cell-macro? c) (procedure? (var-cell-root c)))
    (set! jolt-macro-epoch (fx+ jolt-macro-epoch 1)))
  (let ((l (var-linked-row c)))
    (if l
        ;; The cell and the binding are ONE value, so the two writes are one
        ;; critical section: two writers of the same linked var (a def racing an
        ;; alter-var-root, two sessions interning the same name) would otherwise
        ;; interleave into root=f2 / binding=f1 for good. thread-safety-test.ss
        ;; row 14 reads the pair under the same mutex.
        (jolt-with-mutex var-linked-mu
          (var-cell-root-set! c v)
          ;; a built app's def registers no setter (build.ss
          ;; bld-drop-linked-setter): its binding is a top-level one
          (let ((set (cdr l)))
            (if set (set v) (sa-top-level-set! (car l) v))))
        (var-cell-root-set! c v))))
;; The jv$ symbol a linked var is bound under, or #f. jolt.host/seed-callable?
;; answers it so an app's direct call site applies the binding itself (the back end's
;; emit-invoke) rather than a root hoisted once at load.
(define (var-linked-symbol c)
  (let ((l (var-linked-row c)))
    (and l (car l))))
;; The linked def: bind the var as def-var-with-meta! / def-var-plain! would (M
;; is the declared meta or #f), then record SYM and SETTER against the cell.
;; SETTER is #f when SYM is bound at top level, as a `jolt build` app's defs are.
(define (def-var-linked! ns name sym v setter m)
  (let ((c (if m (def-var-with-meta! ns name v m) (def-var-plain! ns name v))))
    (jolt-with-mutex var-linked-mu
      (hashtable-set! var-linked-tbl c (cons sym setter)))
    c))
;; A var root that is CODE rather than data. A procedure always is; a multimethod
;; and a reify are code too, but they are RECORDS, so `procedure?` misses them and
;; nothing recorded their name -- which is why a state image walked a multimethod's
;; dispatch tables and refused it, instead of writing the var's name and resolving
;; it back to the live one (jolt-2cny). Registered rather than hardcoded because
;; multimethods.ss and records.ss both load after this file.
(define code-value-arms '())
(define (register-code-value! pred) (set! code-value-arms (cons pred code-value-arms)))
(define (code-value? v)
  (let loop ((ps code-value-arms))
    (cond ((null? ps) #f)
          (((car ps) v) #t)
          (else (loop (cdr ps))))))

(define (def-var! ns name v)
  ;; first def of a given proc wins, so an alias like (def inc' inc) — which binds
  ;; the SAME proc to a second var — doesn't rename inc.
  (when (or (procedure? v) (code-value? v))
    (jolt-with-mutex proc-name-mu
      (unless (hashtable-contains? proc-name-tbl v)
        (hashtable-set! proc-name-tbl v (cons ns name)))))
  (unless (hashtable-ref ns-has-vars-set ns #f)
    (jolt-with-mutex var-table-mu (hashtable-set! ns-has-vars-set ns #t)))
  (let ((c (jolt-var ns name)))
    ;; first-def stamp for the build's visibility replay (see var-def-ordinals
    ;; above): the loader's current top-level form ordinal at the moment this
    ;; def runs. First writer wins.
    (let ((cap (jolt-def-capture)))
      (when cap (jolt-def-capture-note! cap c)))
    (var-def-ordinal-set! ns name)
    ;; A var this def is REDEFINING -- it already had a value. Recorded because the
    ;; inline pass may not splice such a var's body: a caller compiled between two
    ;; defs would freeze the first one while a later caller splices the second, and
    ;; the same binary then answers two ways (jolt-rtjm). The build loads the whole
    ;; app before it emits any of it, so by stash time this set is complete.
    ;;
    ;; "Already had a value" is the root not being the unbound marker -- NOT
    ;; var-cell-defined?, which means interned/resolvable and is set by
    ;; declare-var! too (and by the compiler interning a global as it classifies
    ;; it), so it is true on the very first def of every var.
    ;;
    ;; That distinction is the point: (declare x) leaves the unbound root intact,
    ;; so a forward declaration ahead of the real defn is ONE definition and stays
    ;; spliceable. The string-append is inside the branch, so it runs once per
    ;; actual redefinition rather than once per def.
    (when (not (jolt-var-unbound? (var-cell-root c)))
      (jolt-with-mutex var-table-mu
        (hashtable-set! var-redefined-set (string-append ns "/" name) #t)))
    (var-root-set! c v) (var-cell-defined?-set! c #t)
    (when (and (eq? (var-cell-dyn-bound? c) 'lazy)
               (not (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns))))
      (memory-order-release)
      (var-cell-dyn-bound?-set! c #f))
    (note-var-edit! ns 'def)
    c))
;; A def whose form declared NO metadata. Same as def-var!, plus the half of the
;; :dynamic assignment def-var-with-meta! does from the other side: a def ASSIGNS
;; the flag from what it declared, so a plain (def *x* 2) over a
;; (def ^:dynamic *x* 1) leaves a var that no longer binds, as on the JVM.
;;
;; Separate from def-var! because def-var! is not only a def: filling a var's
;; root is spelled the same way (multimethods.ss defmulti-setup does exactly
;; that, right after the (def ^:dynamic name) the macro expands to), and that is
;; not a redeclaration of anything.
;;
;; Nothing else moves the flag: alter-meta!, reset-meta! and intern write
;; metadata and leave it where it is, and .setDynamic writes it without touching
;; metadata — all three matching the JVM, where the flag is a field on the Var.
(define (def-var-plain! ns name v)
  (let ((c (def-var! ns name v)))
    (var-cell-dynamic?-set! c #f)
    (var-def-macro! c #f)
    c))

;; --- def-ordinal visibility (same-ns forward references across build passes) --
;; A same-ns var is visible to a form only from the top-level form that defined
;; it onward — the in-order semantics of the loader, the REPL, and the JVM. The
;; BUILD violates that by construction: pass 1 loads every namespace (so a var
;; redefined later in a file exists by the end), then the emit walks re-analyze
;; the SAME source against that completed state, where hc-resolve-cell's ns arm
;; finds the redefinition for a reference that the in-order pass resolved to
;; clojure.core — kmet's proxy code shape: (get env "HTTPS_PROXY") before a
;; same-ns (defn get [url opts] ...), which built to
;; "class java.lang.String cannot be cast to class clojure.lang.Associative"
;; while `jolt run` was fine (jolt-lang/jolt#451).
;;
;; The fix is a replay, not a new rule: def-var!/declare-var! stamp the var's
;; FIRST definition with the loader's per-file top-level form counter
;; (var-def-ordinal-set! below, one stamp per file the def is visible in), and a
;; build's emit walks set the same counter around each form they analyze
;; (hc-resolve-cell consults it, host-contract).
;; Both passes walk identical source through the same reader, so form i of pass
;; 2 compares against pass-1 stamps at-or-below i — reproducing what the
;; in-order load resolved. Outside a walk (REPL, jolt run, the binary at
;; runtime) the gate parameter is #f and resolution is untouched: the in-order
;; load needs no gate, being correct by construction.
;; Stamps are keyed by SOURCE FILE, not namespace: one namespace can be backed
;; by more than one file on the roots (a vendored copy and an m2 cache copy of
;; grenadine.expander, with different form layouts), and a stamp from one
;; layout must not gate another's analysis. Unstamped vars (the host .ss
;; seeding, anything defined outside a file walk) read as ordinal 0 — visible
;; from every form, exactly their real status of having existed before the file
;; being walked. First writer wins, so a re-definition keeps the first stamp:
;; the var is ONE var from its first def, and only its root changes (the value
;; divergence is the redefined-set's splice concern, rt.ss def-var!).
;; file -> ns -> name -> ordinal. Nested rather than one table on a joined
;; "file\x1;ns/name" key: that key was built for every def of every file loaded,
;; and its path prefix made it a few hundred bytes (four per character), so a
;; large program allocated and kept megabytes of keys for stamps a build reads
;; and nothing else does. FILE #f files under "*". All access under var-table-mu.
(define var-def-ordinals (make-hashtable string-hash string=?))
;; the last file's ns table: a load stamps its defs one file at a time, under
;; the same path object, so most stamps skip the probe on the path
(define var-def-ordinals-last (cons #f #f))
(define (var-def-ordinals-of-file/locked file create?)
  (let ((f (or file "*")) (last var-def-ordinals-last))
    (if (eq? (car last) f)
        (cdr last)
        (let ((t (or (hashtable-ref var-def-ordinals f #f)
                     (and create?
                          (let ((t (make-hashtable string-hash string=?)))
                            (hashtable-set! var-def-ordinals f t)
                            t)))))
          (when t (set! var-def-ordinals-last (cons f t)))
          t))))
(define (var-def-ordinal-ref/locked file ns name)
  (let ((by-ns (var-def-ordinals-of-file/locked file #f)))
    (and by-ns
         (let ((by-name (hashtable-ref by-ns ns #f)))
           (and by-name (hashtable-ref by-name name #f))))))
;; reader.ss loads at rt.ss's END (rt.ss:~1995) but rt.ss's own def-var! calls
;; fire before it does — resolve the parameter late (sa-baked-global: a guarded
;; top-level lookup, the scheme-adapter's portable form), treating its absence
;; as #f (unstamped = always visible: correct for host-runtime seeding).
(define (jolt-ordinal-source-file)
  (let ((p (sa-baked-global 'rdr-source-file)))
    (and (procedure? p) (p))))
;; stamps key on the FILE being walked (rdr-source-file — parameterized by the
;; loader and every emit-walk caller), not the namespace alone: one namespace
;; can be backed by more than one file on the roots (a vendored copy and an m2
;; cache copy of grenadine.expander, with different form layouts), and a stamp
;; from one layout must not gate another's analysis.
;; The AOT cache records the stamps a source load of one file makes, so a later
;; load of the cached artifact can replay them (loader.ss aot-compile-and-cache /
;; aot-replay-def-ordinals!): a build's pass 1 may then load from the cache and
;; still hand the emit walk a stamped program. #f, or #(file stamps) collecting
;; (ns name ord) for stamps against FILE.
;; Per thread, like every parameter a load binds: namespaces load in parallel, and
;; a parameter they shared was left holding whichever load restored it last.
(define jolt-def-ordinal-sink (sa-make-fresh-parameter #f))
(define (var-def-ordinal-stamp1! file ns name ord)
  (let ((sink (jolt-def-ordinal-sink)))
    (when (and sink (equal? file (vector-ref sink 0)))
      (vector-set! sink 1 (cons (list ns name ord) (vector-ref sink 1))))
    (jolt-with-mutex var-table-mu
      (let* ((by-ns (var-def-ordinals-of-file/locked file #t))
             (by-name (or (hashtable-ref by-ns ns #f)
                          (let ((t (make-hashtable string-hash string=?)))
                            (hashtable-set! by-ns ns t)
                            t)))
             (cell (hashtable-cell by-name name #f)))
        (unless (cdr cell) (set-cdr! cell ord))))))
;; Stamp this def against every load frame it is visible from (jolt-load-frames
;; below): its own file at its own form, and — for a file pulled in by `load`
;; from INSIDE another file's form, the multi-file namespace shape
;; (clojure.core's own (load "core_deftype"), a lib split across
;; foo.clj + foo_impl.clj) — the enclosing file at the form that did the
;; loading, since that is where the var becomes visible to the rest of THAT
;; file. Without the outer stamps the enclosing file's own forward references
;; were ungated: app.util's (defn fwd-get [env k] (get env k)) above a
;; (load "util_extra") whose file defines `get` built to the ns-local redef
;; again, the #451 failure exactly, while `jolt run` was fine. An outer frame
;; counts only when it was running THIS namespace — a require nested in a form
;; loads another namespace's defs, and those are not visible to the requiring
;; file at any ordinal.
;; The defs a cached artifact's load makes in its own namespace, for the loader
;; to take back if it then recompiles in this same process (loader.ss
;; aot-safe-load-or-recompile). #f, or #(ns table): TABLE maps "ns/name" to
;; whether that var was already defined before the load's first def of it. Only
;; NS is recorded — a require nested in the load defines another namespace's
;; vars for real, and the recompile will not load that namespace again.
(define jolt-def-capture (sa-make-fresh-parameter #f))
(define (jolt-def-capture-note! cap c)
  (when (string=? (var-cell-ns c) (vector-ref cap 0))
    (let ((t (vector-ref cap 1)))
      (unless (hashtable-contains? t c)
        (hashtable-set! t c (and (var-cell-defined? c) #t))))))
(define (var-def-ordinal-set! ns name)
  (let loop ((fs (jolt-load-frames)) (inner #t))
    (unless (null? fs)
      (let ((f (car fs)))
        (when (or inner (equal? (load-frame-ns f) ns))
          (var-def-ordinal-stamp1! (load-frame-file f) ns name (load-frame-ord f)))
        (loop (cdr fs) #f)))))
;; The var's first-def ordinal IN THE CURRENT FILE, 0 when never stamped
;; (defined in another file or outside any walked file — the host runtime
;; itself): visible from every form, as it would have been in-order.
(define (var-def-ordinal ns name)
  (jolt-with-mutex var-table-mu
    (or (var-def-ordinal-ref/locked (jolt-ordinal-source-file) ns name)
        0)))
;; Two clocks, deliberately separate parameters:
;;   jolt-load-frames — the loader's stack of files being loaded, innermost
;;     first, one frame per top-level form (load-jolt-file*): the file, that
;;     form's ordinal, and the namespace current when the form started. Read
;;     ONLY at stamp time (def-var!/declare-var! above). It is a STACK rather
;;     than one ordinal because a file can be loaded from inside another file's
;;     form, and the var it defines becomes visible to both. Jolt fibers are
;;     continuations on one Chez thread and SHARE a parameter cell, so under
;;     concurrent requires these stamps can interleave — harmless: they are
;;     consumed only by same-process build walks, and a build loads its closure
;;     sequentially before any walk runs.
;;   jolt-form-ordinal — the GATE, read by hc-resolve-cell (host-contract.ss).
;;     Set ONLY by a build's walks (ei-for-each-form, bld-wp-infer!), which run
;;     sequentially. #f everywhere else — REPL, jolt run, concurrent requires,
;;     the binary at runtime — so resolution there is untouched by this replay.
(define (make-load-frame file ord ns) (vector file ord ns))
(define (load-frame-file f) (vector-ref f 0))
(define (load-frame-ord f) (vector-ref f 1))
(define (load-frame-ns f) (vector-ref f 2))
(define jolt-load-frames (sa-make-fresh-parameter '()))
(define jolt-form-ordinal (sa-make-fresh-parameter #f))
;; While a build walk visits a loaded file: #(file ordinal settled later) for each
;; enclosing file's form that loaded it. A var the enclosing file defines after that
;; form was not visible to the loaded file, whatever the loaded file's own counter
;; says. A var that form itself defined has one ordinal however many files it named,
;; so those are told apart by file: SETTLED ran by now, LATER had not.
(define jolt-form-outer-frames (sa-make-fresh-parameter '()))
(define (var-def-visible-in-outer-frames? ns name)
  (let ((frames (jolt-form-outer-frames)))
    (or (null? frames)
        (jolt-with-mutex var-table-mu
          (let ((stamped? (lambda (file)
                            (and (var-def-ordinal-ref/locked file ns name) #t))))
            (for-all (lambda (fr)
                       (let ((s (var-def-ordinal-ref/locked (vector-ref fr 0) ns name))
                             (ord (vector-ref fr 1)))
                         (if (and s (not (fx=? s ord)))
                             (fx<? s ord)
                             (or (not (exists stamped? (vector-ref fr 3)))
                                 (exists stamped? (vector-ref fr 2))))))
                     frames))))))
;; The macro half of the same replay. A var keeps one cell however often it is
;; defined, so a build's walks found the LAST expander for every use in the file,
;; and flagged a macro a name its file still had as a fn:
;;   (defmacro v [] 1) (defn f [] (v)) (defmacro v [] 2)
;; built to an f answering 2, where the in-order load answers 1. So while a build
;; runs, each defmacro logs its expander and the (file . ordinal) of every load
;; frame it is visible from, and the walks expand with the version current at the
;; form they are on (host-contract.ss hc-macro-root). So does a def that turns the
;; macro back into a fn, with #f for the expander.
;; #f outside a build, else: var cell -> its definitions, newest first, each
;; #(expander stamps).
(define jolt-macro-log
  (sa-make-process-parameter #f "a defmacro the app runs on a thread of its own is part of the build"))
(define (var-macro-note! c expander)
  (let* ((ns (var-cell-ns c)) (nm (var-cell-name c))
         (log (jolt-macro-log)) (sink (jolt-def-ordinal-sink))
         (stamps (let loop ((fs (jolt-load-frames)) (inner #t))
                   (cond ((null? fs) '())
                         ((or inner (equal? (load-frame-ns (car fs)) ns))
                          (cons (cons (load-frame-file (car fs)) (load-frame-ord (car fs)))
                                (loop (cdr fs) #f)))
                         (else (loop (cdr fs) #f))))))
    (when log
      (jolt-with-mutex var-table-mu
        (hashtable-set! log c (cons (vector expander stamps)
                                    (hashtable-ref log c '())))))
    ;; for a build that loads this file from the AOT cache
    (when sink
      (let ((s (assoc (vector-ref sink 0) stamps)))
        (when s
          (vector-set! sink 1 (cons (list ns nm (cdr s) 'macro) (vector-ref sink 1))))))))
;; A cached load runs its defmacros outside the reader walk, so they log without
;; FILE's ordinals; ORDS, in load order, are the ones its source load recorded for
;; this macro. The load has only just finished, so its defmacros are the newest.
(define (var-macro-replay! file ns name ords)
  (let ((log (jolt-macro-log)))
    (when log
      (let ((c (jolt-var ns name)))
        (jolt-with-mutex var-table-mu
          (let loop ((es (hashtable-ref log c '())) (os (reverse ords)))
            (when (and (pair? es) (pair? os))
              (vector-set! (car es) 1 (cons (cons file (car os)) (vector-ref (car es) 1)))
              (loop (cdr es) (cdr os)))))))))
;; What C expands with at the form a build walk is on: an expander, #f where the
;; file had not made it a macro yet or had made it a fn, or 'live for the cell as it
;; stands (no log, a macro this file doesn't define, or its last definition, which a
;; later alter-var-root may have replaced).
(define (var-macro-version c)
  (let* ((log (jolt-macro-log)) (ord (jolt-form-ordinal))
         (es (if (and log ord)
                 (jolt-with-mutex var-table-mu (hashtable-ref log c '()))
                 '())))
    (if (null? es)
        'live
        (let ((newest (car es)))
          ;; the walked file at its own ordinal, then each file that loaded it, up
          ;; to (not including) the form that did
          (let frame ((file (jolt-ordinal-source-file)) (ord ord)
                      (outer (jolt-form-outer-frames)) (stamped? #f))
            (let scan ((xs es) (stamped? stamped?))
              (if (pair? xs)
                  (let ((s (assoc file (vector-ref (car xs) 1))))
                    (cond ((not s) (scan (cdr xs) stamped?))
                          ((fx<=? (cdr s) ord)
                           (if (eq? (car xs) newest) 'live (vector-ref (car xs) 0)))
                          (else (scan (cdr xs) #t))))
                  (cond ((pair? outer)
                         (frame (vector-ref (car outer) 0) (fx- (vector-ref (car outer) 1) 1)
                                (cdr outer) stamped?))
                        (stamped? #f)
                        (else 'live)))))))))
;; Value-position comparison references compile to the seq.ss chain singletons
;; (jolt-lt/gt/le/ge), not to the clojure.core var roots — the roots were later
;; re-bound by the checked numeric layer, so def-var! never saw these procs.
;; Register them so a stored comparator like (sorted-map-by >) travels as a
;; fn-ref (by name) like any other named core fn.
(jolt-with-mutex proc-name-mu
  (hashtable-set! proc-name-tbl jolt-lt (cons "clojure.core" "<"))
  (hashtable-set! proc-name-tbl jolt-gt (cons "clojure.core" ">"))
  (hashtable-set! proc-name-tbl jolt-le (cons "clojure.core" "<="))
  (hashtable-set! proc-name-tbl jolt-ge (cons "clojure.core" ">=")))
;; Set of ns-name strings that have at least one var — makes ns-has-vars? O(1)
;; instead of scanning the entire var-table per require-miss. Updated in def-var!
;; (and wherever vars are removed, though removal is rare).
(define ns-has-vars-set (make-hashtable string-hash string=?))
;; jolt.host/throwable — build a typed throwable a library can throw so (class …),
;; instance?, .getMessage and ex-message all reflect the named JVM class (e.g. an
;; http client throwing java.net.ConnectException). Strictly better than a
;; hand-rolled :jolt/ex-info table, which carries only the class.
(def-var! "jolt.host" "throwable" jolt-host-throwable)
;; jolt.host/available-processors — the host's usable CPU count (see above). The
;; JVM spelling of the same question, Runtime.availableProcessors, is mapped in
;; the java layer (java/process.ss); clojure.core reaches it through here.
(def-var! "jolt.host" "available-processors" (lambda () (jolt-available-processors)))

;; --- telemetry primitives ----------------------------------------------------
;; Chez already keeps everything an observability layer needs — two clocks and the
;; collector's counters — behind procedures returning Chez-specific record types
;; (time objects, sstats). These republish them as plain exact integers, the only
;; shape a Clojure caller can do arithmetic on, so a telemetry library reads them
;; without knowing about `time` or `sstats`.
;;
;; The two clocks are NOT interchangeable and both are needed:
;;   wall-nanos  ('time-utc)       nanoseconds since the Unix epoch. The only clock
;;                                 that can date an event for a remote collector, so
;;                                 a span's start/end timestamp uses it. It is not
;;                                 monotonic — ntp can step it backwards, which is
;;                                 exactly why it must not be used to time anything.
;;   mono-nanos  ('time-monotonic) nanoseconds from an arbitrary origin, never
;;                                 steps. A DURATION must be measured with this,
;;                                 else a clock adjustment mid-span yields a
;;                                 negative or wildly long elapsed time.
;; A span therefore records a wall start AND a mono start, and derives its end as
;; wall-start + (mono-end - mono-start).
(define nanos/sec 1000000000)
(define (time->nanos t) (+ (* nanos/sec (time-second t)) (time-nanosecond t)))
(define (jolt-wall-nanos) (time->nanos (current-time 'time-utc)))
(define (jolt-mono-nanos) (time->nanos (current-time 'time-monotonic)))
(def-var! "jolt.host" "wall-nanos" jolt-wall-nanos)
(def-var! "jolt.host" "mono-nanos" jolt-mono-nanos)

;; Collector + memory counters. sa-stats takes one statistics snapshot per read,
;; so these are polling-cadence primitives (a metrics reader every N seconds),
;; not per-span ones. All six fields come from that one snapshot: at the OTel
;; layer the fields are independent instruments observed separately, so sharing
;; a snapshot is not observable in the exported data.
(def-var! "jolt.host" "cpu-nanos"     (lambda () (vector-ref (sa-stats) 0)))
(def-var! "jolt.host" "real-nanos"    (lambda () (vector-ref (sa-stats) 1)))
(def-var! "jolt.host" "gc-count"      (lambda () (vector-ref (sa-stats) 2)))
(def-var! "jolt.host" "gc-cpu-nanos"  (lambda () (vector-ref (sa-stats) 3)))
(def-var! "jolt.host" "gc-real-nanos" (lambda () (vector-ref (sa-stats) 4)))
(def-var! "jolt.host" "gc-bytes"      (lambda () (vector-ref (sa-stats) 5)))
;; bytes-allocated is the live heap (what survived the last collection, plus what
;; has been allocated since); current/maximum-memory-bytes are what Chez holds from
;; the OS now and at its peak — the RSS-shaped numbers a runtime memory gauge wants.
(def-var! "jolt.host" "bytes-allocated"      (lambda () (sa-bytes-allocated)))
(def-var! "jolt.host" "current-memory-bytes" (lambda () (sa-total-memory-bytes)))
(def-var! "jolt.host" "maximum-memory-bytes" (lambda () (sa-max-memory-bytes)))
;; The boot image's share of all three, which the heap ceiling and
;; Runtime.totalMemory leave out (gc-heap-limit).
(def-var! "jolt.host" "static-memory-bytes" (lambda () (sa-static-memory-bytes)))
;; Start the peak over from now, so the growth of one stretch of work reads as
;; maximum minus the total at the reset; and the collector's trip threshold,
;; which bounds how far work that holds nothing can raise the footprint.
(def-var! "jolt.host" "reset-maximum-memory-bytes!" (lambda () (sa-reset-max-memory-bytes!) jolt-nil))
(def-var! "jolt.host" "gc-trip-bytes" (lambda () (sa-gc-trip-bytes)))
;; and how far the older generations may grow past the live set before they are
;; collected (rt.ss gc-collect-old-when-grown!): the rest of that bound.
(def-var! "jolt.host" "gc-old-growth-bytes" (lambda () (gc-old-growth-bytes)))
;; The stack depth limit in effect (jolt-install-stack-limit!): bytes per
;; thread, or nil for none.
(def-var! "jolt.host" "stack-limit" (lambda () (or (jolt-stack-limit) jolt-nil)))
;; The calling thread's id, so telemetry can be read per-thread. Wrapped in a lambda
;; so the get-thread-id reference resolves at CALL time: a non-threaded Chez build
;; lacks the binding, and only a caller that actually asks for a thread id should
;; fail there rather than the whole runtime failing to load.
(def-var! "jolt.host" "thread-id" (lambda () (get-thread-id)))
;; Whether the runtime has left its single-threaded lazy path (values.ss
;; jolt-mt?): #t once a second thread could run jolt code, never #f again. A gate
;; reads it to pin that a program which starts no thread of its own keeps the
;; cheap path.
(def-var! "jolt.host" "multi-threaded?" (lambda () jolt-mt?))
;; The underlying runtime's identity, as strings. A telemetry resource has to name
;; the runtime and machine it is reporting from (process.runtime.*, host.arch);
;; System/getProperty answers neither here, since jolt has no JVM behind it.
;; sa-host-tag is the runtime's own tag, e.g. tarm64osx / a6le, which encodes both
;; the architecture and the OS.
(def-var! "jolt.host" "scheme-version" (lambda () (scheme-version)))
(def-var! "jolt.host" "machine-type" (lambda () (sa-host-tag)))

;; The process environment. This lives HERE, in the first runtime file, rather
;; than beside the loader's other process-level primitives, because the compiler
;; image reads it as it LOADS: jolt.passes / jolt.passes.types read their trace
;; flags in top-level defs, and the runtime manifest loads the seed image well
;; before loader.ss. A def whose initializer raises is swallowed by the seed's
;; emitted guard, so the var simply never appeared and every later read got the
;; unbound sentinel — an object, hence truthy, so both traces printed on every
;; release build (jolt#879). Unfiltered on purpose: System/getenv applies
;; JOLT_BAKE_ENV_ALLOWLIST, which is a sandbox for the program being run, not for
;; the compiler reading its own flags.
(def-var! "jolt.host" "getenv" (lambda (n) (let ((v (getenv n))) (if v v jolt-nil))))
;; Sets a variable in this process's environment, which every child it spawns
;; inherits (ProcessBuilder and babashka.process seed theirs from it). The CLI
;; uses it to tell a nested jolt that an :override-builtin task is already
;; running, so the nested call reaches the built-in instead of the task again.
(def-var! "jolt.host" "setenv!" (lambda (n v) (sa-setenv! n v) jolt-nil))

;; var def-time metadata: the :def emit passes the def's reader meta
;; (^:private / ^Type tag / docstring -> {:doc}) here, stored in an eq side-table
;; keyed by the cell. jolt-meta (natives-meta.ss) merges it onto {:ns :name},
;; which it derives from the cell — so EVERY var (plain def, native-op, declare)
;; reports {:ns :name} like Clojure, with the user meta layered on when present.
(define jolt-kw-var-ns (keyword #f "ns"))
(define jolt-kw-var-name (keyword #f "name"))
(define jolt-kw-var-macro (keyword #f "macro"))
;; A def's :line under a unit base is relative (values.ss jolt-unit-line),
;; resolved here as the def loads.
(define jolt-meta-kw-line (keyword #f "line"))
(define (jolt-meta-unit-line m)
  (if (and (jolt-unit-line-base) (pmap? m))
      (let ((l (jolt-get m jolt-meta-kw-line jolt-nil)))
        (if (jolt-unit-line-rel? l) (jolt-assoc1 m jolt-meta-kw-line (jolt-unit-line l)) m))
      m))
;; A def's :file, one string per file rather than one per def: each def's
;; metadata map is a constant of its own top-level form (jolt-shared-string).
(define jolt-meta-kw-file (keyword #f "file"))
(define (jolt-meta-shared-file m)
  (if (pmap? m)
      (let ((f (jolt-get m jolt-meta-kw-file jolt-nil)))
        (if (string? f)
            (let ((g (jolt-shared-string f)))
              (if (eq? f g) m (jolt-assoc1 m jolt-meta-kw-file g)))
            m))
      m))
(define (def-var-with-meta! ns name v m0)
  (define m (jolt-meta-shared-file (jolt-meta-unit-line m0)))
  (let ((c (def-var! ns name v)))
    (var-cell-meta-set! c m)
    (var-cell-dynamic?-set! c (var-meta-dynamic? m))
    (var-def-macro! c (var-meta-macro? m))
    c))
;; Does this DECLARED metadata map ask for a dynamic var, or for a macro? Only a def
;; consults it — see def-var! on why the flag is not read back out of the metadata later.
(define kw-dynamic (keyword #f "dynamic"))
(define (var-meta-dynamic? m)
  (and m (not (jolt-nil? m))
       (jolt-truthy? (jolt-get m kw-dynamic))))
(define (var-meta-macro? m)
  (and m (not (jolt-nil? m))
       (jolt-truthy? (jolt-get m jolt-kw-var-macro))))
;; A runtime-defined DYNAMIC var (the *earmuffed* core vars): tagged :dynamic so
;; push-thread-bindings accepts it — with no meta entry a var is non-dynamic and
;; binding throws, like the JVM.
(define (def-dynvar! ns name v)
  (def-var-with-meta! ns name v
    (jolt-hash-map (keyword #f "dynamic") #t)))
;; The datum stays live until its unit has run: the symbols it binds its fn
;; literals to are what name their code, and a literal an eval registers is
;; keyed by that name string (fn-form-registry.ss fn-forms-transient?).
(define (jolt-eval-top-form form)
  (let ((v (eval form (interaction-environment))))
    (keep-live form)
    v))

;; Attach meta to an already-interned var (the declare/no-init emission path:
;; (def ^:dynamic *x*) must be bindable before its root is set).
(define (set-var-meta! ns name m0)
  (define m (jolt-meta-shared-file (jolt-meta-unit-line m0)))
  (let ((c (parameterize ((var-table-lazy-shim-autoload? #f))
             (jolt-var ns name))))
    (var-cell-meta-set! c m)
    (var-cell-dynamic?-set! c (var-meta-dynamic? m))
    (var-def-macro! c (var-meta-macro? m))))
;; runtime-macro registry: a var whose root holds a macro
;; expander fn is flagged here, so the ON-CHEZ analyzer's form-macro?/form-expand-1
;; (host-contract.ss) expand it. The prelude emits each core/stdlib defmacro as a
;; def-var! of its (cross-compiled) expander followed by (mark-macro! ns name).
;; Kept in the cell, like meta.
(define (mark-macro! ns name)
  (let ((c (jolt-var ns name)))
    (var-def-macro! c #t)
    (when (and (eq? (var-cell-dyn-bound? c) 'lazy)
               (not (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns))))
      (memory-order-release)
      (var-cell-dyn-bound?-set! c #f))
    c))
;; A def says anew whether its var is a macro, as on the JVM, where it replaces the
;; metadata the mark is in: a defn over a defmacro is a fn, (def ^:macro m f) a macro.
;; A def with no value, or a declare, does too, and leaves the expander as the root.
(define (var-def-macro! c on?)
  (when (or on? (var-cell-macro? c))
    (var-cell-macro-flag! c on?)
    (when (or (jolt-macro-log) (jolt-def-ordinal-sink))
      (var-macro-note! c (and on? (var-cell-root c))))))
;; The macro flag's writer for everything that turns a var into a macro or back
;; (a def, mark-macro!, alter-meta! :macro, .setMacro, .bindRoot). A flip on a var that
;; already held a value changes what a call to it compiles to, an invoke or an
;; expansion, in every namespace that names it, and a site compiled before it
;; holds the old answer: a specializer recompile from that
;; site's source would expand where the site called, or call where it expanded.
;; So such a flip moves the global resolve epoch. A defmacro's FIRST definition
;; flips its var right after the def binds it, before any site can have named
;; it as a fn, which is what var-redefined? (set by def-var! when a def replaces
;; a value) tells apart; a macro turned back into a fn always held one.
(define (var-cell-macro-flag! c on?)
  (let ((on? (and on? #t)))
    (unless (eq? on? (and (var-cell-macro? c) #t))
      (var-cell-macro?-set! c on?)
      (when (if on?
                (var-redefined? (var-cell-ns c) (var-cell-name c))
                (not (jolt-var-unbound? (var-cell-root c))))
        (jolt-resolve-epoch-bump!)))))
(define (macro-var? cell)
  (and cell
       (begin
         (when (eq? (var-cell-dyn-bound? cell) 'lazy)
           (jolt-force-lazy-cell! cell))
         (and (var-cell-macro? cell) #t))))
;; declare / (def name) with no init: reserve the cell ONLY if absent. An
;; existing root is left intact — Clojure's (def x) with no init does not clobber
;; a prior binding (do (def x 7) (def x) x) => 7. Returns the cell either way.
;; Same double-check as jolt-var, and for the same reason: the insert is a
;; var-table mutation and has to be serialized against jolt-var's.
(define (declare-var! ns name)
  ;; a declare makes the name resolvable from this form on — stamp the
  ;; first-def ordinal like def-var! does, so a build's emit walk replays the
  ;; same visibility window (see var-def-ordinals, above).
  (var-def-ordinal-set! ns name)
  (note-var-edit! ns 'def)
  (let ((c (ns-cells-ref ns name)))
    (if c
        ;; a declare marks an ALREADY-interned cell resolvable — set-var-meta!
        ;; (jolt-var) may have interned it undefined? first (the no-init def with
        ;; metadata emits set-var-meta! then declare-var!), so without this a
        ;; declaration-only var stays defined?=#f and resolve/find-var/ns-interns
        ;; miss it in an AOT build. The existing root is left intact.
        (begin
          (let ((cap (jolt-def-capture))) (when cap (jolt-def-capture-note! cap c)))
          (var-cell-defined?-set! c #t)
          (when (and (eq? (var-cell-dyn-bound? c) 'lazy)
                     (not (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns))))
            (memory-order-release)
            (var-cell-dyn-bound?-set! c #f))
          c)
        (let ((k (string-append ns "/" name)))
          (jolt-with-mutex var-table-mu
            (let ((c (or (ns-cells-ref ns name) (var-table-add! ns name k))))
              (let ((cap (jolt-def-capture))) (when cap (jolt-def-capture-note! cap c)))
              (var-cell-defined?-set! c #t)  ; declared => interned/resolvable
              (when (and (eq? (var-cell-dyn-bound? c) 'lazy)
                         (not (and jolt-lazy-ns-pending? (jolt-lazy-ns-pending? ns))))
                (memory-order-release)
                (var-cell-dyn-bound?-set! c #f))
              c))))))

;; regex: defines regex-t + the re-* fns (def-var!'d into
;; clojure.core), so it loads after def-var! and before the printer below (which
;; renders a regex-t as #"source").
(load "host/chez/java/regex-translate.ss")
(load "host/chez/regex.ss")

;; atoms: host-coupled mutable cells; def-var!'d into clojure.core
;; (atom/deref/swap!/reset! + the compare/vals kernel). Loads after def-var! and
;; jolt-invoke (seq.ss) / jolt= (values.ss) / jolt-vector (collections.ss).
(load "host/chez/atoms.ss")

;; refs: Clojure refs and transactions (STM).  Loaded after atoms
;; (shares the IRef seam and jolt-deref); must load before loader.ss (wires
;; *loaded-libs*) and before concurrency.ss (which chains jolt-deref further).
(load "host/chez/refs.ss")

;; type predicates + simple accessors: seed natives the overlay
;; assumes (map?/vector?/nil?/number?/.../name/namespace), def-var!'d into
;; clojure.core. Loads after the value-model record predicates they wrap.
(load "host/chez/predicates.ss")

;; --- jolt number printing ----------------------------------------------------
(load "host/chez/number-print.ss")

;; true when an exact integer prints with the BigInt N suffix under pr.
;; number? first — Chez's exact? raises on a non-number, and the readable
;; printer probes every value through this.
(define (jolt-bigint-print? x)
  (and (number? x) (exact? x) (integer? x)
       (or (> x 9223372036854775807) (< x -9223372036854775808))))

;; Program-final-value printer. jolt's `-e` prints in str-style: strings raw (no
;; quotes), chars as `\c`/`\newline`, collections recursively. NOTE: maps/sets
;; render in HAMT-iteration order, which is not a stable insertion order —
;; so unordered values are compared via `=` (true/false), not printed form.
;; Measured, then filled: a right-fold of string-append re-copied the
;; whole joined suffix per element — O(n*L) on every collection render, and a
;; recursion as deep as the list (`make printscaling` gates the shape).
(define (jolt-str-join-sep strs sep)
  (cond ((null? strs) "") ((null? (cdr strs)) (car strs))
        (else
         (let* ((m (string-length sep))
                (out (make-string (let count ((l (cdr strs)) (n (string-length (car strs))))
                                    (if (null? l) n (count (cdr l) (fx+ n m (string-length (car l)))))))))
           (define (put! at s n) (sa-string-copy-range! out at s 0 n) (fx+ at n))
           (let loop ((r (cdr strs)) (at (put! 0 (car strs) (string-length (car strs)))))
             (if (null? r)
                 out
                 (loop (cdr r) (put! (put! at sep m) (car r) (string-length (car r))))))))))
(define (jolt-str-join strs) (jolt-str-join-sep strs " "))
;; map ENTRIES join with ", " like the reference printer: {:a 1, :b 2}
(define (jolt-str-join-comma strs) (jolt-str-join-sep strs ", "))
(define (jolt-char->string c)
  (if (jolt-pr-readable?)
      (string-append "\\" (case c ((#\newline) "newline") ((#\space) "space") ((#\tab) "tab")
                                  ((#\return) "return") ((#\backspace) "backspace") ((#\page) "formfeed")
                                  (else (string c))))
      (string c)))
;; Render a value for a MESSAGE — a host exception's text ("<x> cannot be cast
;; to …"), a gate's divergence report. str-style at the top level, where a bare
;; nil renders as the empty string (a nil ELEMENT inside a collection still prints
;; "nil", which jolt-pr-str handles). The `-e` / REPL result printer is
;; jolt-repl-str (printing.ss), which is readable instead.
(define (jolt-final-str x) (if (jolt-nil? x) "" (jolt-pr-str x)))
;; --- *print-level* / *print-length* -----------------------------------------
;; Both vars default to nil (= unlimited). A non-nil number limits collection
;; nesting depth / element count in BOTH printers (jolt-pr-str here and
;; jolt-pr-readable in printing.ss). Cells captured lazily — the vars are def'd
;; after rt.ss. The nil default takes a fast path: jolt-print-hash? is #f and the
;; limited-string walkers never truncate.
(define plevel-cell #f)
(define plength-cell #f)
;; Each answers a count, a fixnum from 0, or #f for no limit. Neither limits a print
;; under *print-dup*, which has to read back whole.
(define (jolt-print-level)
  (unless plevel-cell (set! plevel-cell (jolt-var "clojure.core" "*print-level*")))
  (let ((v (jolt-var-get plevel-cell)))
    (and (not (jolt-nil? v)) (jolt-print-limit v (lambda (n) #t) 0))))
(define (jolt-print-length)
  (unless plength-cell (set! plength-cell (jolt-var "clojure.core" "*print-length*")))
  (let ((v (jolt-var-get plength-cell)))
    (and (not (jolt-nil? v)) (jolt-print-limit v (lambda (n) (jolt-num-equiv2 n v)) #f))))
;; The count that V, a number of any kind, comes to. core_print counts a length down and
;; stops at zero itself, which a negative one, and one with a fraction, pass by; a level it
;; counts down until it is below zero, so there the whole part counts. (COUNTS? n) says
;; whether V's whole part N will do, and BELOW is what a negative number is.
(define (jolt-print-limit v counts? below)
  (cond
    ((or (eq? v #f) (eq? (virtual-register jolt-vreg-print-dup) #t)) #f)
    ((fixnum? v) (if (fx>=? v 0) v below))
    ((and (flonum? v) (not (finite? v))) (and (fl<? v 0.0) below))
    (else
     (let ((n (jolt-bigint (jolt-inc v))))   ; inc refuses what is no number
       (cond ((not (counts? (- n 1))) #f)
             ((< n 1) below)
             (else (and (fixnum? n) (fx- n 1))))))))
(define jolt-print-depth (sa-make-fresh-parameter 0))
;; A collection at depth >= *print-level* renders as "#". The top-level collection
;; is depth 0, so *print-level* 0 collapses any collection, 1 keeps the outermost.
(define (jolt-print-hash?)
  (let ((lvl (jolt-print-level))) (and lvl (fx>=? (jolt-print-depth) lvl))))
;; Rendered element strings of a vector (by index), honoring *print-length*: at
;; most N, then "...". render-one runs at the current (already bumped) depth.
(define (jolt-limited-vec-strs x render-one)
  (let ((len (pvec-count x)) (lim (jolt-print-length)))
    (let loop ((i 0) (acc '()))
      (cond ((fx>=? i len) (reverse acc))
            ((and lim (fx>=? i lim)) (reverse (cons "..." acc)))
            (else (loop (fx+ i 1) (cons (render-one (pvec-nth-d x i jolt-nil)) acc)))))))
;; Rendered element strings of a seq, walked lazily so an infinite seq is realized
;; only up to *print-length*.
(define (jolt-limited-seq-strs s render-one)
  (let ((lim (jolt-print-length)))
    (let loop ((s s) (i 0) (acc '()))
      (cond ((jolt-nil? s) (reverse acc))
            ((and lim (fx>=? i lim)) (reverse (cons "..." acc)))
            (else (loop (seq-step s) (fx+ i 1) (cons (render-one (seq-first s)) acc)))))))
;; Truncate an already-collected element-string list (set / map, finite) to
;; *print-length*, appending "..." when more remain.
(define (jolt-limited-list-strs strs)
  (let ((lim (jolt-print-length)))
    (if (not lim) strs
        (let loop ((s strs) (i 0) (acc '()))
          (cond ((null? s) (reverse acc))
                ((fx>=? i lim) (reverse (cons "..." acc)))
                (else (loop (cdr s) (fx+ i 1) (cons (car s) acc))))))))
;; bump the print depth around a collection's element rendering — but only when
;; *print-level* is set, since depth is consulted only to enforce it. With the
;; common nil default this is a plain begin, so printing pays no parameterize.
(define-syntax with-deeper-print
  (syntax-rules ()
    ((_ body ...) (if (jolt-print-level)
                      (parameterize ((jolt-print-depth (fx+ (jolt-print-depth) 1))) body ...)
                      (begin body ...)))))

;; The value types the runtime itself owns: Chez immediates plus the two value
;; records (keyword, symbol) no host shim can model. Every printer base case
;; renders these directly, so walking the arm registries for one is dead work —
;; and in print-heavy code they are nearly every value. Both printers and the str
;; renderer skip straight to their base case for a value that answers true here.
;;
;; The correctness condition is that NO registered arm may match one of these, or
;; the fast path would silently bypass it. That is enforced at registration
;; (pr-arm-reject-fast-type!) rather than left to a comment, so a library shim
;; registering through __register-pr! / __register-str! cannot introduce an arm
;; the fast path would skip: it fails loudly at the point of registration instead
;; of rendering wrongly at some later print.
(define (pr-fast-type? x)
  (or (number? x)
      (string? x)
      (jolt-nil? x)
      (eq? x #t)
      (eq? x #f)
      (char? x)
      (keyword? x)
      (jolt-symbol? x)))

;; One representative per fast-path type, covering the numeric tower (fixnum,
;; bignum, ratio, flonum) since an arm could plausibly claim only one of those.
(define pr-fast-probes
  (list 0 (expt 2 70) 1/2 1.5 "s" jolt-nil #t #f #\a
        (keyword #f "k") (jolt-symbol #f "s")))
;; Shares reject-fast-type-claim! (values.ss) with the eq and hash registries,
;; which enforce the same invariant over their own — narrower — fast paths.
(define (pr-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who pred pr-fast-probes
                           "the printer fast path (see pr-fast-type? in rt.ss)"))

;; The arms of the three print registries — pr-str's (below), pr's (printing.ss)
;; and str's (converters.ss) — that can claim X, in walk order. A value no arm
;; claims (every #object) asks every predicate of all three, and each family a
;; host adds lengthens the walk for all of them. Here the answer is the whole
;; registry; a host whose values carry a type key narrows it per type
;; (host-static.ss on Chez). WHICH names the registry: 0 pr-str, 1 pr, 2 str.
(define print-arms-for (lambda (which arms x) arms))
(define (set-print-arms-for! f) (set! print-arms-for f))
;; What a host narrowing the walks must retire its answers on, besides a new arm:
;; a change to anything an arm's predicate reads (a tag table, jutil-colls.ss).
(define print-arms-epoch 0)
(define (print-arms-invalidate!) (set! print-arms-epoch (fx+ print-arms-epoch 1)))

;; A host shim registers a type's str-style rendering via register-pr-str-arm! (or
;; register-pr-arm! in printing.ss for both printers at once) instead of
;; set!-wrapping jolt-pr-str. Disjoint types, checked before the base cases.
(define jolt-pr-str-arms '())
(define (register-pr-str-arm! pred render)
  (pr-arm-reject-fast-type! 'register-pr-str-arm! pred)
  (set! jolt-pr-str-arms (cons (cons pred render) jolt-pr-str-arms)))
;; Fallback rendering for a value no printer branch claims. The JVM prints an
;; unknown object as #object[<class> <hash> <toString>]; jolt used to hand the
;; value to Chez's writer, which leaked the internal record layout into
;; user-visible output — (pr-str (atom 1)) read #[jolt-atom-v3 1 () …] and
;; (pr-str (io/file "/tmp/x")) read #[jolt-jfile-v1 /tmp/x]. Rendering the
;; #object[…] shape here fixes every host type at once, so a per-type print arm
;; becomes a refinement rather than the only thing standing between a value and
;; Chez syntax.
;;
;; Content is the value's str rendering, taken STRAIGHT from the str registry
;; rather than through jolt-str-render-one, whose own fallback is this function —
;; going through it would recurse. Types with no str arm print bare, like the
;; JVM's default Object.toString. readable? quotes the content unless
;; *print-readably* is off, which is the (pr x) vs (print x) difference on the JVM. The class is
;; followed by the identity hash.
(define (jolt-object-content x)
  (or (str-render-by-identity x)
      (let loop ((rs (print-arms-for 2 str-render-registry x)))
        (cond ((null? rs) #f)
              (((caar rs) x) ((cdar rs) x))
              (else (loop (cdr rs)))))))
;; Every value printed this way carries its identity hash, as the JVM's
;; print-object writes (System/identityHashCode o) for any object (jolt-28we).
(define (jolt-object-repr x readable?)
  ;; One guard for the class name and the content, not one each: a guard costs
  ;; about 40 ns, a sixth of an #object print. Which stage raised is told by how
  ;; far it got, as two guards told it: no class name -- the bare ~a fallback --
  ;; or a class name with no content -- the form without its quoted part.
  (let* ((cls #f)
         (hex #f)
         ;; a deftype with neither toString nor hashCode of its own is
         ;; Object.toString over its identity hash: the class and hex already in
         ;; hand, rather than a second class-name lookup and a walk of the str
         ;; registry to reach them. One that declares either (user code, which may
         ;; do anything), and an enum constant (its name), go through the registry.
         (content (guard (e (#t #f))
                    (set! cls (jolt-class-label x))
                    (and (string? cls)
                         (begin
                           (set! hex (jolt-identity-hex x))
                           (if (and (jrec? x) (not (enum-constant? x))
                                    ;; under whatever name it was declared: Object or java.lang.Object
                                    (not (jrec-method-arity x "toString" 1))
                                    (not (jrec-method-arity x "hashCode" 1)))
                               (string-append cls "@" hex)
                               (jolt-object-content x))))))
         (cls (and (string? cls) cls))
         (hex (and cls (or hex (jolt-identity-hex x))))
         ;; an array's class name goes through print-method, as Clojure's
         ;; print-object writes it, so it is quoted only when printing readably
         (array? (and hex (fx>? (string-length cls) 0) (char=? (string-ref cls 0) #\[)))
         (content (if (and array? (not (string? content))) (string-append cls "@" hex) content))
         (cls* (and hex (if (and array? readable? (jolt-pr-readable?)) (string-append "\"" cls "\"") cls))))
    ;; each form is one string-append: building the #object[cls 0xhex head first
    ;; and appending to it copied it twice
    (cond ((not hex) (format "~a" x))
          ((not (string? content)) (string-append "#object[" cls* " 0x" hex "]"))
          ((and readable? (jolt-pr-readable?))
           (string-append "#object[" cls* " 0x" hex " \"" (jolt-str-escape content) "\"]"))
          (else (string-append "#object[" cls* " 0x" hex " " content "]")))))

(define (jolt-pr-str-base/readable x readable?)
  (cond
    ((jolt-nil? x) "nil")
    ((eq? x #t) "true")
    ((eq? x #f) "false")
    ((number? x) (jolt-num->string x))
    ((string? x) x)
    ((char? x) (jolt-char->string x))
    ((keyword? x) (let ((ns (keyword-t-ns x)))
                    (if ns (string-append ":" ns "/" (keyword-t-name x)) (string-append ":" (keyword-t-name x)))))
    ((jolt-symbol? x) (let ((ns (symbol-t-ns x)))
                        (if (or (jolt-nil? ns) (not ns) (eq? ns '())) (symbol-t-name x)
                            (string-append ns "/" (symbol-t-name x)))))
    ((regex-t? x) (string-append "#\"" (regex-t-source x) "\""))
    ((pvec? x) (if (jolt-print-hash?) "#"
                   (with-deeper-print
                     (string-append "[" (jolt-str-join (jolt-limited-vec-strs x jolt-pr-str)) "]"))))
    ((pset? x) (if (jolt-print-hash?) "#"
                   (with-deeper-print
                     (string-append "#{" (jolt-str-join (jolt-limited-list-strs
                       (pset-fold x (lambda (e a) (cons (jolt-pr-str e) a)) '()))) "}"))))
    ((pmap? x) (if (jolt-print-hash?) "#"
                   (with-deeper-print
                     (string-append "{" (jolt-str-join-comma (jolt-limited-list-strs
                       (pmap-fold x (lambda (k v a) (cons (string-append (jolt-pr-str k) " " (jolt-pr-str v)) a)) '()))) "}"))))
    ;; lists / cons / lazy seqs all print as (...) — forces a finite seq (or up to
    ;; *print-length* of an infinite one).
    ((empty-list-t? x) (if (jolt-print-hash?) "#" "()"))
    ((cseq? x) (if (jolt-print-hash?) "#"
                   (with-deeper-print
                     (string-append "(" (jolt-str-join (jolt-limited-seq-strs x jolt-pr-str)) ")"))))
    (else (jolt-object-repr x readable?))))
(define (jolt-pr-str x) (jolt-pr-str/readable x #f))
(define (jolt-pr-str/readable x readable?)
  (if (pr-fast-type? x)
      (jolt-pr-str-base/readable x readable?)
      (let loop ((as (print-arms-for 0 jolt-pr-str-arms x)))
        (cond ((null? as) (jolt-pr-str-base/readable x readable?))
              (((caar as) x) ((cdar as) x))
              (else (loop (cdr as)))))))

;; converters + string ops: str/subs/vec/keyword/symbol/compare/int/
;; double/gensym — host-coupled seed natives def-var!'d into clojure.core. Loaded
;; LAST because `str` reuses jolt-pr-str (defined just above).
(load "host/chez/converters.ss")

;; transients: transient collections + persistent disj;
;; extends get/count/contains? to see through a transient. After collections.ss
;; (the persistent ops it delegates to).
(load "host/chez/transients.ss")

;; seq-native shims: mapcat/take-while/drop-while/partition/sort +
;; reduced/reduced?/identical? — seed-native fns the overlay assumes are core
;; natives. Over the seq layer + jolt-compare, so loaded after converters.ss.
(load "host/chez/natives-seq.ss")

;; readable printer + output seams: __pr-str1/__write/
;; __with-out-str/__eprint/__eprintf — the host seams the overlay print family
;; (pr-str/pr/prn/print/println/*-str) is built on. After converters.ss (uses
;; jolt-pr-str/jolt-str-join) + seq.ss (jolt-invoke).
(load "host/chez/printing.ss")

;; --- randomness -------------------------------------------------------------
;; Chez's PRNG starts every thread from the SAME fixed seed, and the state is
;; per-thread rather than shared. Both halves of that diverge from Clojure, where
;; rand/rand-int/Math.random run off one process-global java.util.Random seeded
;; from the clock:
;;
;;   - across processes, every jolt run replayed one identical stream, so two
;;     unrelated processes agreed on every "random" value — including every
;;     random-uuid, so a fleet minted colliding UUIDs;
;;   - across threads, each forked thread restarted that same stream from the
;;     top, so N request threads drew N identical values in ONE process.
;;
;; Seeding lazily on first use covers both: a thread that never draws pays
;; nothing, and one that does is seeded before its first value. Seed from the
;; clock (as the JVM does) mixed with pid and thread id so two threads starting
;; inside the same nanosecond still diverge, and a counter so that even a
;; coarse clock cannot hand out one seed twice.
;;
;; A thread forked after its creator drew has a copy of the creator's random state,
;; so the flag is one a new thread starts at #f: it seeds its own rather than
;; replay the creator's stream from there.
(define random-seeded? (sa-make-fresh-parameter #f))
(define random-seed-counter 0)
(define random-seed-mutex (make-mutex))

(define (seed-random!)
  (let* ((t (current-time 'time-utc))
         (n (jolt-with-mutex random-seed-mutex
              (set! random-seed-counter (+ random-seed-counter 1))
              random-seed-counter))
         (mix (bitwise-xor (time-nanosecond t)
                           (* 1000000007 (time-second t))
                           (* 2654435761 (get-process-id))
                           (* 40503 (get-thread-id))
                           (* 2246822519 n))))
    ;; random-seed's domain is 1 .. 2^32-1
    (random-seed (+ 1 (modulo mix 4294967294)))
    (random-seeded? #t)))

;; Every jolt-level draw goes through this, never `random` directly.
(define (jolt-random n)
  (unless (random-seeded?) (seed-random!))
  (random n))

;; --- OS entropy ---------------------------------------------------------------
;; jolt-random is seeded from the clock, which makes it unique per process but
;; still guessable: an observer who knows roughly when a process started can
;; narrow the seed to a small range and enumerate it. Clojure backs random-uuid
;; with SecureRandom because callers do use v4 UUIDs as session ids, CSRF nonces
;; and password-reset links, where guessable means forgeable. The bytes behind a
;; UUID therefore come from the OS, not from any seeded PRNG.
;;
;; Resolved lazily on first use and cached per process (keyed by get-process-id),
;; never at load time: in a built binary top-level forms run during heap build,
;; so a descriptor or buffered bytes from build time would be stale or shared
;; across every process started from the image.
;;
;; Each thread keeps a private 4 KiB CSPRNG refill buffer keyed by get-process-id
;; (guards heap images and POSIX fork). Fibers on one carrier share
;; entropy-buf-param, so fast-path draws run with interrupts disabled (preventing
;; timer preemption mid-draw), while refills fill a fresh local bytevector outside
;; disable-interrupts and publish it atomically. Consumed slices are zeroed immediately so issued tokens do not
;; linger in the buffer. On POSIX, arc4random_buf (macOS/BSD/glibc>=2.36)
;; refills without a file descriptor or mutex; hosts without it fall back to a
;; mutex-guarded /dev/urandom read.
(define entropy-buf-size 4096)
(define entropy-source-mutex (make-mutex))
(define entropy-source 'unset)      ; 'unset | #f | (lambda (bv n) -> boolean)
(define entropy-source-pid #f)
(define entropy-buf-param (sa-make-fresh-parameter #f)) ; #f | #(pid bv pos end)

(define (entropy-open-arc4random)
  (let ((f (jolt-foreign-proc-safe "arc4random_buf" '(u8* size_t) 'void)))
    (and f (lambda (bv n) (f bv n) #t))))

(define (entropy-open-urandom)
  (guard (e (#t #f))
    (and (file-exists? "/dev/urandom")
         (let ((p (open-file-input-port "/dev/urandom" (file-options) (buffer-mode none))))
           (and p
                (lambda (bv n)
                  ;; Serialize reads on the shared port across threads; short
                  ;; reads are legal on a character device — loop to n.
                  (jolt-with-mutex entropy-source-mutex
                    (let loop ((got 0))
                      (or (fx>=? got n)
                          (let ((k (get-bytevector-n! p bv got (fx- n got))))
                            (and (fixnum? k) (fx>? k 0) (loop (fx+ got k)))))))))))))

(define (entropy-open-posix)
  (or (entropy-open-arc4random)
      (entropy-open-urandom)))

;; Windows has no /dev/urandom. BCryptGenRandom with a null algorithm handle and
;; BCRYPT_USE_SYSTEM_PREFERRED_RNG (2) is the documented system CSPRNG;
;; RtlGenRandom — exported from advapi32 only under its ordinal alias
;; SystemFunction036 — covers anything without bcrypt. eval rather than a
;; compiled foreign-procedure for the same reason jolt-foreign-proc-safe uses it
;; there: on Windows a foreign reference inside a fasl is a load-time relocation
;; that aborts the boot outright if the symbol is missing, before any guard runs.
(define (entropy-open-windows)
  (guard (e (#t #f))
    (or (and (guard (e2 (#t #f)) (sa-load-shared-object "bcrypt.dll") #t)
             (sa-foreign-entry? "BCryptGenRandom")
             (let ((f (sa-foreign-procedure-runtime "BCryptGenRandom"
                                                    '(void* u8* unsigned-32 unsigned-32)
                                                    'int #f)))
               (lambda (bv n) (fx=? 0 (f 0 bv n 2)))))
        (and (guard (e2 (#t #f)) (sa-load-shared-object "advapi32.dll") #t)
             (sa-foreign-entry? "SystemFunction036")
             (let ((f (sa-foreign-procedure-runtime "SystemFunction036"
                                                    '(u8* unsigned-32) 'boolean #f)))
               (lambda (bv n) (f bv n)))))))

(define (jolt-entropy-source)
  (let ((pid (get-process-id)))
    (if (and (not (eq? entropy-source 'unset)) (eqv? entropy-source-pid pid))
        entropy-source
        (jolt-with-mutex entropy-source-mutex
          (when (or (eq? entropy-source 'unset) (not (eqv? entropy-source-pid pid)))
            (set! entropy-source
                  (if (eq? (sa-os-family) 'windows)
                      (entropy-open-windows)
                      (entropy-open-posix)))
            (set! entropy-source-pid pid))
          entropy-source))))

(define entropy-warned? #f)
(define (entropy-warn-once!)
  (unless entropy-warned?
    (let ((emit? (jolt-with-mutex entropy-source-mutex
                   (if entropy-warned?
                       #f
                       (begin (set! entropy-warned? #t) #t)))))
      (when emit?
        ;; Loud, once: silently degrading a CSPRNG to a clock-seeded PRNG is how
        ;; guessable session ids ship. Uniqueness still holds; unpredictability does not.
        ;; Not under JOLT_WARNINGS (#1292): it fires only when the process really
        ;; has no entropy source, which no platform jolt ships lacks, so it is
        ;; never noise, and opting in to a security downgrade's notice is wrong.
        (display "jolt: no OS entropy source available -- random-uuid is falling back to the seeded PRNG\n"
                 (console-error-port))))))

;; Refill a fresh 4 KiB bytevector from the OS CSPRNG outside
;; disable-interrupts so a mutex-guarded /dev/urandom read or any guard never
;; runs with interrupts disabled. Returns the filled bytevector or #f.
(define (entropy-fill-fresh-buf)
  (let ((src (jolt-entropy-source)))
    (if (procedure? src)
        (let ((bv (make-bytevector entropy-buf-size 0)))
          (if (guard (e (#t #f)) (src bv entropy-buf-size))
              bv
              #f))
        #f)))

(define (entropy-clear-slice! bv off n)
  (let loop ((i off) (end (fx+ off n)))
    (cond
      ((fx<=? (fx+ i 8) end)
       (bytevector-u64-set! bv i 0 (endianness little))
       (loop (fx+ i 8) end))
      ((fx<? i end)
       (bytevector-u8-set! bv i 0)
       (loop (fx+ i 1) end)))))

;; Publish a freshly filled buffer (already consumed up to `used`) as the
;; current carrier thread's buffer, unless another fiber on this carrier
;; already installed a buffer with at least as many bytes remaining. Zeroes
;; whichever remaining tail is discarded outside disable-interrupts.
(define (entropy-publish-buf! new-bv used)
  (let ((discard-bv #f) (discard-off 0) (discard-len 0))
    (disable-interrupts)
    (let* ((st (entropy-buf-param))
           (pid (get-process-id))
           (avail (fx- entropy-buf-size used)))
      (if (and st
               (eqv? (vector-ref st 0) pid)
               (fx>=? (fx- (vector-ref st 3) (vector-ref st 2)) avail))
          (begin
            (set! discard-bv new-bv)
            (set! discard-off used)
            (set! discard-len avail))
          (begin
            (when (and st (eqv? (vector-ref st 0) pid))
              (let ((old-pos (vector-ref st 2))
                    (old-end (vector-ref st 3)))
                (when (fx<? old-pos old-end)
                  (set! discard-bv (vector-ref st 1))
                  (set! discard-off old-pos)
                  (set! discard-len (fx- old-end old-pos)))))
            (entropy-buf-param (vector pid new-bv used entropy-buf-size)))))
    (enable-interrupts)
    (when (and discard-bv (fx>? discard-len 0))
      (entropy-clear-slice! discard-bv discard-off discard-len))))

(define (entropy-fallback-fill! bv n)
  (entropy-warn-once!)
  (let loop ((i 0))
    (if (fx=? i n)
        bv
        (begin (bytevector-u8-set! bv i (jolt-random 256))
               (loop (fx+ i 1))))))

;; What (READ bv pos) makes of the next N bytes, at most 1024, of the calling carrier
;; thread's 4 KiB CSPRNG buffer, or #f if the host offers no entropy source. They are
;; zeroed after it. There is no lock on the hot path: interrupts are disabled across
;; check, read, zero and advance, so fibers sharing a carrier cannot preempt mid-draw,
;; and READ is short and does not raise. A refill runs outside, into a fresh bytevector.
(define (entropy-draw n read)
  (disable-interrupts)
  (let ((st (entropy-buf-param)))
    (if (and st
             (eqv? (vector-ref st 0) (get-process-id))
             (fx<=? (fx+ (vector-ref st 2) n) (vector-ref st 3)))
        (let* ((bv (vector-ref st 1)) (pos (vector-ref st 2)) (v (read bv pos)))
          (entropy-clear-slice! bv pos n)
          (vector-set! st 2 (fx+ pos n))
          (enable-interrupts)
          v)
        (begin
          (enable-interrupts)
          (let ((fresh (entropy-fill-fresh-buf)))
            (and fresh
                 (let ((v (read fresh 0)))
                   (entropy-clear-slice! fresh 0 n)
                   (entropy-publish-buf! fresh n)
                   v)))))))

;; `n` bytes from the OS CSPRNG: a small draw from the carrier's buffer, a large one
;; straight from the source. Falls back to the seeded PRNG only if the host offers no
;; entropy source at all, which on every platform jolt ships is never.
(define (jolt-random-bytes n)
  (let ((bv (make-bytevector n 0)))
    (or (cond
          ((fx=? n 0) bv)
          ((fx<=? n 1024)
           (entropy-draw n (lambda (from pos) (bytevector-copy! from pos bv 0 n) bv)))
          (else (let ((src (jolt-entropy-source)))
                  (and (procedure? src) (guard (e (#t #f)) (src bv n)) bv))))
        (entropy-fallback-fill! bv n))))

;; collection constructors + rand: bind the public
;; clojure.core names hash-map/hash-set/array-map/set/rand to the existing
;; pmap/pset ctors. After collections.ss (the ctors) + seq.ss (seq->list).
(load "host/chez/natives-coll.ss")

;; bit ops + parse-long/parse-double: host-coupled scalar
;; seed natives over the all-flonum number model.
(load "host/chez/natives-num.ss")

;; multimethods: defmulti/defmethod dispatch runtime. Needs jolt-invoke
;; (seq.ss), jolt=/key-hash/jolt-hash-map (collections.ss), jolt-atom? (atoms.ss),
;; jolt-pr-str (above), and the var-cell machinery — so loaded last.
(load "host/chez/multimethods.ss")

;; the single JVM class/interface graph — value-host-tags, instance?, isa?/supers,
;; and the exception hierarchy all derive from it. Before records.ss so
;; value-host-tags can build on jch-tags.
(load "host/chez/java/jdk-interfaces.ss")   ; java.base's public interfaces (generated)
(load "host/chez/java/iface-methods.ss")    ; their abstract methods, and clojure.lang's (generated)
(load "host/chez/java/class-hierarchy.ss")

;; records + protocols: defrecord/deftype/defprotocol/
;; extend-type/reify. Four files, order load-bearing: the jrec layout, its arms
;; on the collection dispatchers, the protocol registry + resolution, and the
;; .method interop dispatcher. After multimethods.ss (chez-current-ns) and the
;; dispatchers/printers the arms wrap (collections/seq/values/converters/
;; printing/transients).
(load "host/chez/records.ss")
(load "host/chez/records-coll.ss")
(load "host/chez/protocols.ss")
(load "host/chez/records-dispatch.ss")
;; Per-object identity, for the back end's constant pool. Here rather than in
;; java/host-static-methods.ss (where System/identityHashCode lives) because the
;; MINT compiles jolt-core before that file loads — the same load-order rule
;; jolt.host/getenv follows, and the same failure if it is broken: the reference
;; reads as a class static and the seed form raises where it is used.
(def-var! "jolt.host" "identity-hash" (lambda (x) (->num (jolt-identity-hasheq x))))
;; the next number from a name-frame slot (converters.ss), nil outside a frame
(def-var! "jolt.host" "name-frame-next!" (lambda (slot) (or (jolt-name-frame-next! slot) jolt-nil)))
(def-var! "jolt.host" "def-literal-next!" (lambda (key) (or (jolt-def-literal-next! key) jolt-nil)))
(def-var! "jolt.host" "emit-line-base" (lambda () (or (jolt-emit-line-base) jolt-nil)))
(def-var! "jolt.host" "emit-form-hash" jolt-emit-form-hash)
(load "host/chez/java/records-interop.ss")   ; exception hierarchy + instance-check taxonomy
(load "host/chez/java/array-hints.ss")       ; the cast an array type hint makes
(load "host/chez/java/host-faults.ss")       ; a raw host fault caught = a typed throwable

;; metadata: meta / with-meta over an identity-keyed
;; side-table. After records.ss (jrec) + the collection ctors it copies.
(load "host/chez/natives-meta.ss")

;; host class tokens: bare class names (String/Keyword/File...) ->
;; canonical JVM class-name strings + (class x). After natives-meta.ss (jolt-type)
;; and the printer (jolt-str-render-one).
(load "host/chez/java/host-class.ss")

;; dynamic vars: *clojure-version* / *unchecked-math* constants the host
;; binds natively. After collections.ss (jolt-hash-map) + def-var!.
(load "host/chez/dynamic-var-defaults.ss")

;; host tables + sorted collections: jolt.host/tagged-table/
;; ref-put!/ref-get + the 25-sorted tier's runtime (sorted-map/sorted-set routed
;; through their :ops table). Loaded LAST — wraps the jrec-extended dispatchers
;; (records.ss), jolt-disj (transients.ss), and value-host-tags (records.ss).
(load "host/chez/host-table.ss")

;; lazy-seq bridge: make-lazy-seq / coll->cells over the
;; cseq model — unblocks every overlay fn built on the lazy-seq macro (repeat/
;; iterate/cycle/dedupe/take-nth/keep/interpose/reductions/tree-seq/lazy-cat).
;; Loaded LAST so %ls-seq captures the fully-extended (sorted-aware) jolt-seq.
(load "host/chez/lazy-bridge.ss")

;; transducer surface: native volatile boxes, cat, +
;; the transduce/sequence entry points over into-xform/reduce-seq. After
;; natives-seq.ss (into-xform), seq.ss (reduce-seq) + atoms.ss (deref).
(load "host/chez/natives-transduce.ss")

;; vars as first-class objects: var?/var-get/deref/invoke/=/
;; pr-str over the rt.ss var-cell. After natives-transduce.ss (chains deref) + the
;; printers. emit lowers :the-var to (jolt-var ns name).
(load "host/chez/vars.ss")

;; misc scalar natives: UUID (random-uuid/parse-uuid/uuid?), format/
;; printf, tagged-literal, bigint. After the printers + converters (str/pr-str of
;; a uuid). Overlay names (uuid?/random-uuid/parse-uuid/tagged-literal?) re-asserted
;; in post-prelude.ss.
(load "host/chez/natives-misc.ss")

;; Chez fast path for random-uuid: 16 bytes of the carrier thread's CSPRNG buffer
;; into signed 64-bit (msb, lsb) where they stand, without a temporary bytevector or
;; a 36-char string.
(define (jolt-chez-random-uuid)
  (define (uuid-at bv pos)
    (bytevector-u8-set! bv (fx+ pos 6)
      (fxior (fxand (bytevector-u8-ref bv (fx+ pos 6)) #x0f) #x40))
    (bytevector-u8-set! bv (fx+ pos 8)
      (fxior (fxand (bytevector-u8-ref bv (fx+ pos 8)) #x3f) #x80))
    (make-juuid (bytevector-s64-ref bv pos (endianness big))
                (bytevector-s64-ref bv (fx+ pos 8) (endianness big))
                #f))
  (or (entropy-draw 16 uuid-at)
      (uuid-at (entropy-fallback-fill! (make-bytevector 16 0) 16) 0)))
(set! jolt-random-uuid jolt-chez-random-uuid)

;; format / printf: the %-directive engine. After natives-misc.ss + converters.ss
;; (jolt-str-render-one).
(load "host/chez/natives-format.ss")

;; extension points: the keyed provider registry core declares a
;; contract on and a library fills in (jolt.host/register-extension-point! /
;; register-extension! / refine-extension! / extension-value). Host-neutral — the
;; java layer and libraries are clients. After collections.ss (jolt maps),
;; converters.ss + the printers (error messages render values), and rt.ss's
;; throw-jvm.
(load "host/chez/extensions.ss")

;; namespaces: the namespace value model — find-ns/ns-name/
;; all-ns/the-ns/create-ns/in-ns/ns-publics/ns-map/ns-interns/ns-aliases/resolve/
;; find-var/ns-unmap/*ns*, over the var-table + chez-current-ns. Loaded LAST: needs
;; var-cell + var-cell-defined?, jolt-symbol/jolt-hash-map/jolt-assoc, chez-current-ns
;; (multimethods.ss), list->cseq (seq.ss), and the fully-patched printers (vars.ss).
(load "host/chez/ns.ss")

;; dynamic var binding: the per-thread binding stack +
;; push/pop/get-thread-bindings/__thread-bound?/var-set/alter-var-root/__local-var.
;; Chains var-deref (rt.ss) and jolt-var-get (vars.ss) onto the stack, so a `binding`
;; frame is seen by every var read. Loaded LAST: needs the fully-extended var-read
;; paths + jolt-hash-map/pmap-fold/pmap-assoc (collections.ss).
(load "host/chez/dyn-binding.ss")

;; A call through a var, open-coded at the site (#1713). The Chez back end
;; (backend_scheme.clj emit-var-cell-call) writes a call whose callee is a var's
;; cell as (let* ((f (jolt-var-fn cell)) (a arg) ...) (if (procedure? f) (f a ...)
;; (jolt-invoke-tN f a ...))) where it used to write (jolt-invoke-tN
;; (var-cell-deref cell) arg ...): two calls into the runtime ahead of the one
;; that does the work, ~4.5 ns over a plain procedure call. This is the value
;; half: the root behind one flag test, the binding-stack walk and *ns* exactly
;; as var-cell-deref decides them. The call stays in the emitted text so it
;; keeps its own source position for a backtrace.
;; A jolt try's catch, on Chez (#1713). The back end emits
;; (let ((r (call/1cc (lambda (k) (jolt-guard-body k BODY))))) (if (jolt-caught?
;; r) (let ((raw (jolt-caught-val r))) HANDLER) r)) where it emitted R6RS guard. A jolt
;; try always ends in else -- its handler unwraps, matches the catch clauses and
;; rethrows itself -- so it never needs guard's way back into the raise for a
;; clause that did not match. Two costs of Chez's guard go with that:
;;
;;   - $guard takes a FULL continuation (call/cc) plus the continuation marks.
;;     A full continuation splits the stack, and returning through the split
;;     copies the frames beneath back in: ~1.2 us for a try under 200 frames.
;;     Here the escape is one-shot (call/1cc), which returns for free.
;;   - with-exception-handler takes the body as a THUNK, a closure over every
;;     free variable of the body -- in emitted code every hoisted constant the
;;     body names -- allocated on each entry. tools.reader's read* enters a try
;;     for every form it reads, and the thunk doubled what a parse allocated
;;     (~650 bytes a try). Here the body runs inline: the handler stack is set,
;;     and a winder that restores it is pushed, exactly as with-exception-
;;     handler's parameterize does around its thunk (adapter sa-handler-stack,
;;     sa-make-winder).
;;
;; So a raise in the body reaches this handler, which escapes to the try with the
;; raised value, and the handler body runs there, in the try's own dynamic
;; context, as guard runs it; an escape past the try by any other route (an
;; outer catch, a park, an interrupt's jump) unwinds through the winder and puts
;; the handler stack back. The setup and the teardown are masked by the
;; counted-lock depth (locks.ss), as a finally's edges are, so an interrupt's
;; escape cannot land between setting the stack and pushing the winder. The
;; caught value travels back in a record of its own type, which the body can
;; never return (jolt-caught, next to jolt-raise-thrown).

;; Fast lexical sentinel-throw lowering (backend_scheme/sentinel.clj).
;; jolt-lex-bt is a private pair a lexical sentinel throw returns to the guard
;; or hands to its call/1cc escape; jolt-sentinel-exception? checks the fast
;; path for `(catch Exception ...)` without full instance? dispatch.
(define jolt-lex-bt (list 'jolt-lex-bt))
;; A program throws the same few sentinels, so the last class name that was an
;; Exception answers by eq?: the string compare was most of a throw's cost, and
;; core.match throws once per nested pattern. One word, replaced whole and only
;; ever compared, so threads racing to set it are harmless.
(define jolt-sentinel-class-name jolt-ex-info-class-name)
(define (jolt-sentinel-exception? v)
  (and (jolt-ex-info-record? v)
       (let ((cn (jolt-ex-info-record-class-name v)))
         (or (eq? cn jolt-sentinel-class-name)
             (eq? cn jolt-ex-info-class-name)
             (and (exception-isa? cn "java.lang.Exception")
                  (begin (set! jolt-sentinel-class-name cn) #t))))))
;; (jolt-guard-body k body): BODY run with a handler installed that escapes to
;; the one-shot continuation K with the raised value in a jolt-caught; BODY's
;; value otherwise. The back end writes the rest around it -- (call/1cc (lambda
;; (k) (jolt-guard-body k BODY))) and the jolt-caught test that runs the catch --
;; into the emitted text, because a frame's line comes from the source object of
;; the call it returns to, and a call a macro builds has none: the call/1cc call
;; is the one the enclosing fn's frame returns to while the body runs.
;;
;; The setup and the teardown are procedures, not open code: the macro is
;; expanded at every try, and with them inlined (three closures, the winder, the
;; mask edges) a try cost Chez twice the compile time it does now -- 200 catches
;; in one fn took 48 ms to load against 23 for guard, and a deftest of 200 `is`
;; 1.3x. Two calls cost a few ns at run time; the body stays in place, which is
;; what the change was for. The leave pops one entry off each chain rather than
;; restoring saved values: BODY returned normally, so both chains are exactly as
;; the enter left them (an escape and a re-entry through a continuation put back
;; the very pairs the enter pushed).
(define (jolt-guard-enter! k)
  (let ((hs (sa-handler-stack)))
    (jolt-handlers-enter! hs (cons (jolt-guard-handler k (sa-winders) hs) hs))))
(define (jolt-answer-enter! k)
  (let ((hs (sa-handler-stack)))
    (jolt-handlers-enter! hs (cons (jolt-answer-handler k (sa-winders) hs) hs))))
(define (jolt-handlers-enter! old-hs new-hs)
  (let ((lv (virtual-register 7)))
    (set-virtual-register! 7 (fx+ lv 1))
    (sa-handler-stack-set! new-hs)
    (sa-winders-set! (cons (sa-make-winder (lambda () (sa-handler-stack-set! new-hs))
                                           (lambda () (sa-handler-stack-set! old-hs)))
                           (sa-winders)))
    (set-virtual-register! 7 lv)))
(define (jolt-guard-leave!)
  (set-virtual-register! 7 (fx+ (virtual-register 7) 1))
  (sa-winders-set! (cdr (sa-winders)))
  (sa-handler-stack-set! (cdr (sa-handler-stack)))
  (set-virtual-register! 7 (fx- (virtual-register 7) 1)))
(define-syntax jolt-guard-body
  (syntax-rules ()
    ((_ k body)
     (begin (jolt-guard-enter! k)
            (let ((v body)) (jolt-guard-leave!) v)))))

;; --- the runtime's own work around the program's code ---------------------------
;; An error the runtime raises itself, for the stack or the heap, is thrown at any event
;; check that finds the lock count at 0 (fibers.ss jolt-may-throw-here?). A worker that
;; has taken a task and not settled it is no place for one: the task is gone from its
;; queue, and whoever waits for its result waits for ever. No lock says so there, so such
;; a stretch is a hold (locks.ss jolt-hold-enter!), and the error waits for the program's
;; code, where it is the task's to answer for. A thread that runs the runtime's own code
;; is one from end to end (lazy-bridge.ss fork-runtime-thread).
;;
;; The program's code itself never runs in a hold: a recursion in it would have no limit.
;; It is called through jolt-call-program, jolt-run-program or jolt-pass-program.
;;
;; (jolt-held e ...): E ... in a hold, the value of the last (one value). A raise or an
;; escape puts the count back as it unwinds. A park leaves a hold as it leaves a lock: not
;; at all, so what may park is the program's code, and called as that.
(define-syntax jolt-held
  (syntax-rules ()
    ((_ e ...) (jolt-hold-around (lambda () e ...)))))
;; What E answers, a pair; or (#f . condition) if it raised.
(define-syntax jolt-answer
  (syntax-rules ()
    ((_ e) (let ((r (call/1cc (lambda (k)
                                (jolt-answer-enter! k)
                                (let ((v e)) (jolt-guard-leave!) v)))))
             (if (jolt-caught? r) (cons #f (jolt-caught-val r)) r)))))
(define (jolt-answer->value r)
  (if (car r) (cdr r) (raise (cdr r))))
(define (jolt-hold-around thunk)
  (let ((lv (jolt-locks-held)))
    (cond ((jolt-count-held? lv) (thunk))
          (else
           (jolt-hold-enter!)
           (jolt-wind-enter! jolt-finally-in (lambda () (set-virtual-register! 7 lv)))
           (let ((r (thunk)))
             (sa-winders-set! (cdr (sa-winders)))
             (set-virtual-register! 7 lv)
             r)))))
;; The program's E with every hold let go, and nothing to catch what it raises: for a task
;; that is run many times over. The raise leaves the count let go, so what catches it is
;; jolt-answer-held, which puts it back.
(define-syntax jolt-pass-program
  (syntax-rules ()
    ((_ e)
     (let ((lv (jolt-locks-held)))
       (if (jolt-count-held? lv)
           (begin
             (set-virtual-register! 7 (jolt-count-unheld lv))
             (let ((v e)) (set-virtual-register! 7 lv) v))
           e)))))
;; The answer of an E that may pass the program's code. A raise out of that code finds the
;; count let go, so the runtime may raise an error of its own as the handler begins. That
;; one is E's too: the handler is on the stack twice, and the second takes it.
(define-syntax jolt-answer-held
  (syntax-rules ()
    ((_ e)
     (let* ((lv (jolt-locks-held))
            (r (call/1cc (lambda (k)
                           (jolt-answer-twice-enter! k)
                           (let ((v e)) (jolt-answer-twice-leave!) v)))))
       (set-virtual-register! 7 lv)
       (if (jolt-caught? r) (cons #f (jolt-caught-val r)) r)))))
(define (jolt-answer-twice-enter! k)
  (let* ((hs (sa-handler-stack)) (h (jolt-answer-handler k (sa-winders) hs)))
    (jolt-handlers-enter! hs (cons h (cons h hs)))))
(define (jolt-answer-twice-leave!)
  (jolt-guard-leave!)
  (sa-handler-stack-set! (cdr (sa-handler-stack))))
;; Call the program's THUNK with every hold let go: (#t . value), or (#f . condition) if
;; it raised, held again either way.
(define (jolt-call-program thunk)
  (if (jolt-count-held? (jolt-locks-held))
      (jolt-answer-held (cons #t (jolt-pass-program (thunk))))
      (jolt-answer (cons #t (thunk)))))
;; The same for a caller that is to raise what THUNK raised.
(define (jolt-run-program thunk) (jolt-answer->value (jolt-call-program thunk)))

;; A jolt finally, on Chez (#1713): (jolt-wind-inline IN BODY AFTER) is
;; (dynamic-wind IN (lambda () BODY) AFTER) with BODY run in place instead of as
;; a thunk, for the reason jolt-guard gives -- the thunk is a closure over every
;; free variable of the body, allocated per entry, and every `binding` is a
;; try/finally. The winder is the one dynamic-wind pushes, carrying IN, so the
;; park filter still recognises a finally by its jolt-finally-in marker
;; (fibers.ss), an escape still runs AFTER, and a resume still rewinds through
;; IN. IN is not called on entry: a finally's is the marker, which does nothing.
;; AFTER is the emitted cleanup thunk; the back end masks both edges around this
;; form with the counted-lock depth, as it masked dynamic-wind's (sentinel.clj emit-standard-try).
;; The push and the pop are procedures for the compile-time reason jolt-guard-body
;; gives.
(define (jolt-wind-enter! in after)
  (sa-winders-set! (cons (sa-make-winder in after) (sa-winders))))
(define (jolt-wind-leave! after)
  (sa-winders-set! (cdr (sa-winders)))
  (after))
(define-syntax jolt-wind-inline
  (syntax-rules ()
    ((_ in body after-expr)
     (let ((after after-expr))
       (jolt-wind-enter! in after)
       (let ((r body))
         (jolt-wind-leave! after)
         r)))))

;; A record type's dispatch vector (protocols.ss find-protocol-method-desc) read
;; at a protocol call site, open-coded (#1713). DESC is a record's own desc slot,
;; so its ptable field (slot 3 of jrdesc, records.ss) is read unchecked, and the
;; vector's own length bounds the read.
(define-syntax jrdesc-vtable-ref
  (syntax-rules ()
    ((_ desc id0)
     (let ((pt (sa-record-slot desc 3)) (id id0))
       (and (vector? pt) (sa-ufx<? id (vector-length pt)) (sa-uvector-ref pt id))))))

;; Closed-method reify env slot (slot 6 of jreify) and per-site protocol vtable
;; lookup (layout = slot 5 of jreify, vtable = slot 6 of layout).
(define-syntax jreify-vtable-ref/i
  (syntax-rules ()
    ((_ x0 id0)
     (let ((x x0))
       (and (record? x (record-type-descriptor jreify))
            (let ((ly (sa-record-slot x 5)))
              (and (vector? ly)
                   (let ((vt (sa-uvector-ref ly 6)) (id id0))
                     (and (vector? vt) (sa-ufx<? id (vector-length vt)) (sa-uvector-ref vt id))))))))))

;; C is always a var cell (the emitter only spells this around a cell it bound
;; from jolt-var), so its two slots are read unchecked: dyn-bound? is field 6
;; and root field 2 of var-cell (define-record-type below). The checked
;; accessors tested the cell's type on every call.
(sa-define-sourced-syntax jolt-var-fn
  (syntax-rules ()
    ((_ c0) (let ((c c0))
              (if (or (sa-record-slot c 6) (eq? c star-ns-cell))
                  (var-cell-deref-bound c)
                  (sa-record-slot c 2))))))
;; A defn's self-call guard (calls.clj defn-self-call): its var's root, read
;; raw as the JVM's getRawRoot reads a var that is not dynamic, and whether a
;; root R is the defn's own procedure F or a wrapper around it.
(sa-define-sourced-syntax jolt-var-root
  (syntax-rules () ((_ c) (sa-record-slot c 2))))
(define (jolt-self-root? r f)
  (or (eq? r f) (and (wrapper-procedure? r) (eq? (wrapper-procedure-procedure r) f))))
;; Guarded inlining (host-contract.ss hc-guarded-inline?, #1713). A def whose
;; body a later caller may splice stamps its var with a token naming that
;; compilation of the body: jolt-inline-mark! records cell -> (root . token).
;; A caller's guard reads jolt-inline-root once, as it loads: the cell's root
;; when the def that set it stamped the token the splice was taken from, else a
;; value no var holds, so the guard always takes the call. A cached caller
;; loaded after its callee was redefined at a REPL (same source, so the same
;; cache entry) thus never runs the body the cache was compiled against.
(define jolt-inline-marks (make-weak-eq-hashtable))
(define jolt-inline-marks-mu (make-mutex))
(define jolt-inline-no-root (string #\nul))
(define (jolt-inline-mark! v token)
  (jolt-with-mutex jolt-inline-marks-mu
    (hashtable-set! jolt-inline-marks v (cons (var-cell-root v) token)))
  v)
(define (jolt-inline-root c token)
  (let ((e (jolt-with-mutex jolt-inline-marks-mu (hashtable-ref jolt-inline-marks c #f)))
        (r (var-cell-root c)))
    (if (and e (eq? (car e) r) (string=? (cdr e) token))
        r
        jolt-inline-no-root)))
;; Direct linking on the runtime spine (*compiler-options* {:direct-linking true},
;; compile-eval.ss jolt-direct-link-emit). A direct-linked fn def records, as it
;; runs, the procedure it made and the return type its body proves, under a
;; token naming that compilation (passes.clj :dl-token):
;; jolt-dl-mark! cell -> #(token proc type). A caller compiled direct-linked
;; while the var still holds that procedure takes the type for the call's result
;; (host-contract.ss hc-dl-mark) and links to that procedure as it loads
;; (jolt-dl-root), as the JVM's invokeStatic does, so a later def,
;; alter-var-root or with-redefs of the callee leaves it on the fn its type
;; describes. The emitted code carries the stamp, so a namespace loaded from the
;; cache records it again.
(define jolt-dl-marks (make-weak-eq-hashtable))
(define jolt-dl-marks-mu (make-mutex))
(define (jolt-dl-mark! c token type)
  (jolt-with-mutex jolt-dl-marks-mu
    (hashtable-set! jolt-dl-marks c (vector token (var-cell-root c) type)))
  c)
(define (jolt-dl-mark-of c)
  (jolt-with-mutex jolt-dl-marks-mu (hashtable-ref jolt-dl-marks c #f)))
;; The procedure the def stamped TOKEN made. A caller is compiled against it only
;; while that def's procedure is the var's root, and its cache key covers the
;; callee's source, so a miss means the callee was replaced in this process
;; after the caller was typed (on another thread, mid-compile) or before a
;; cached caller first loaded: nothing it could call would be the fn it was
;; typed against. The cached one is recompiled (aot-stale-hook, loader.ss).
(define aot-stale-hook #f)
(define (set-aot-stale-hook! f) (set! aot-stale-hook f))
(define (jolt-dl-root c token)
  (let ((e (jolt-dl-mark-of c)))
    (if (and e (string=? (vector-ref e 0) token) (eq? (vector-ref e 1) (var-cell-root c)))
        (vector-ref e 1)
        (begin
          (when aot-stale-hook (aot-stale-hook))
          (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException"
                      (string-append "direct-linked code was compiled against a definition of "
                                     (var-cell-ns c) "/" (var-cell-name c)
                                     " that has since been replaced; reload the namespace that calls it")))))))
;; The protocol PIC's receiver descriptor, open-coded (#1713): a record of the
;; jrec family -- a deftype or defrecord instance, whose exact type is one of the
;; per-arity children (records.ss define-jrec-family) or the zero-field base --
;; answers its desc, the slot every child inherits first; anything else #f. As a
;; procedure (jrec-pic-desc, records.ss) it was a call on every protocol call.
;; record? against the family's base type open-codes on Chez 10 to a constant-
;; time ancestry test, the same cost for every child: comparing the exact
;; descriptor against the family's ten cost one compare per child passed, so a
;; seven-field type paid seven (100M tests: 425 ms either way, against 440 for
;; the first child and 690 for the seventh).
(define-syntax jrec-pic-desc/i
  (syntax-rules ()
    ((_ x0)
     (let ((x x0))
       (if (record? x (record-type-descriptor jrec))
           (sa-record-slot x 0)
           #f)))))
;; A deftype method's own field, read or written once its site has matched the
;; receiver's descriptor (backend_scheme emit-deftype-slot-read): the descriptor
;; fixes the field count, and so the exact child type and the slot, so the
;; per-arity accessor's own type test is redundant. A redefinition installs a
;; fresh descriptor (protocols.ss make-deftype-ctor), never a different layout
;; under the same one. Field I sits after the base's four (desc ext hasheq meta),
;; at every width (records.ss define-jrec-family).
;; The test in front of an indexed vector read (backend_scheme.clj
;; emit-vec-idx-read): V a vector and K an index into it. pvec? and pvec-cnt
;; are a record predicate and accessor, each a call through its top-level
;; binding from emitted code; open-coded here, the test is a few loads (#1713).
;; cnt is pvec's first field (values.ss).
(define-syntax pvec-in-range/i
  (syntax-rules ()
    ((_ v0 k0)
     (let ((v v0) (k k0))
       (and (record? v (record-type-descriptor pvec)) (fixnum? k) (fx>=? k 0)
            (fx<? k (sa-record-slot v 0)))))))
(define-syntax jrec-slot/u
  (syntax-rules () ((_ o i) (sa-record-slot o (fx+ 4 i)))))
;; Does a write site's cached value S (records-dispatch.ss jrec-own-slot-set-miss!)
;; let V be stored in a record of descriptor D as it is? S is D, or (D . kind) for
;; a field a hint casts, whose cast changes no value already of that kind.
(define-syntax jrec-slot-set-hit?
  (syntax-rules ()
    ((_ s d v)
     (or (eq? s d)
         (and (pair? s) (eq? (car s) d)
              (if (eq? (cdr s) 'long) (fixnum? v) (flonum? v)))))))
(define-syntax jrec-slot-set!/u
  (syntax-rules () ((_ o i v) (sa-record-slot-set! o (fx+ 4 i) v))))
;; (jrec-wide/i n desc a ...): a record of a type of N > 8 fields, built by the
;; back end's inlined positional ctor (calls.clj emit-record-ctor): one
;; allocation of the width's record type, as make-jrecN is for the declared
;; family. N is a literal, so the rtd is one published-vector read.
(define-syntax jrec-wide/i
  (syntax-rules ()
    ((_ n desc a ...) (sa-record (jrec-wide-rtd n) desc jolt-nil 0 jolt-nil a ...))))
;; (= a b) at two arguments, open-coded on Chez (calls.clj native-op). Clojure's
;; Util.equiv decides a pair of base scalars (nil, a number, a keyword, a
;; symbol, a string, a char, a boolean) by kind: a char, a boolean or a keyword
;; equals only itself, and nil on the left equals only nil, so once eq? has
;; failed the answer is false without the call -- tools.reader compares a char
;; it read against its terminator on every character. A string literal (what
;; case on strings expands to) is a string? test and a string=?. Any other
;; operand may be a collection whose own equiv Util.equiv asks whatever the
;; other side is (#1769), so the pair goes to jolt=2. Two eq? flonums still
;; compare by =, so NaN stays unequal to itself. Sourced, as the numeric ops
;; are: under (not ...), which a two-argument not= compiles to, its jolt=2 call
;; is a return point and needs the use's position (make arithsource).
(sa-define-sourced-syntax jolt=2/i
  (lambda (x)
    (syntax-case x ()
      ((_ a0 b0)
       (let ((da (syntax->datum #'a0)) (db (syntax->datum #'b0)))
         (cond
           ;; a literal's length first: a case over strings rejects most of its
           ;; candidates by length without a string=? call
           ((string? db) (with-syntax ((n (string-length db)))
                           #'(let ((a a0))
                               (cond ((string? a) (and (fx=? (string-length a) n) (string=? a b0)))
                                     ((eq-kind-settled? a) #f)
                                     (else (jolt=2 a b0))))))
           ((string? da) (with-syntax ((n (string-length da)))
                           #'(let ((b b0))
                               (cond ((string? b) (and (fx=? (string-length b) n) (string=? a0 b)))
                                     ((eq-kind-settled? b) #f)
                                     (else (jolt=2 a0 b))))))
           ;; a literal nil: on the left it equals only nil (Util.equiv's
           ;; k1 == null), and on the right only nil, a deftype or a reify can
           ;; answer true (values.ss jolt=2)
           ((eq? da 'jolt-nil) #'(eq? b0 jolt-nil))
           ((eq? db 'jolt-nil) #'(let ((a a0))
                                   (or (eq? a jolt-nil) (and (or (jrec? a) (jreify? a)) (jolt=2 a jolt-nil)))))
           ((char? db) #'(let ((a a0))
                           (if (or (char? a) (eq-kind-settled? a)) (eq? a b0) (jolt=2 a b0))))
           ((char? da) #'(let ((b b0))
                           (if (or (char? b) (eq-kind-settled? b)) (eq? a0 b) (jolt=2 a0 b))))
           (else
            #'(let* ((a a0) (b b0))
                ;; identity settles it but for a NaN: a double's or a Float's
                (cond ((eq? a b) (cond ((flonum? a) (fl= a b))
                                       ((jfloat? a) (fl= (jfloat-fl a) (jfloat-fl a)))
                                       (else #t)))
                      ((eq? a jolt-nil) #f)
                      ;; nil on the right: only a deftype or a reify can
                      ;; answer true, by its own equality (values.ss jolt=2)
                      ((eq? b jolt-nil) (and (or (jrec? a) (jreify? a)) (jolt=2 a b)))
                      ;; a keyword is interned, so it too equals only itself
                      ((or (char? a) (boolean? a) (keyword-t? a))
                       (and (not (eq-kind-settled? b)) (jolt=2 a b)))
                      (else (jolt=2 a b)))))))))))
;; (str x) at one argument on Chez (backend_scheme emit-var-invoke): a string is
;; itself and a StringBuilder its contents, the two a reader's token loop hands
;; it; anything else is jolt-str, clojure.core/str's procedure. Through the var
;; it cost ~50 ns against .toString's ~15. C is the var's cell, read at the
;; site: while the var's fn (what jolt-var-fn reads) is jolt-str the answer is
;; inline, and anything else it holds (with-redefs, a redefinition) is called
;; with the argument instead (#1768). Without C (minting the seed) there is no
;; var read. C is always a var cell (the emitter spells it only around one), so
;; its slots are read unchecked, as jolt-var-fn reads them. One fn read and one
;; eq? is the whole guard: 3.3 -> 4.0 ns on (str s), where a separate root and
;; binding test then a second branch on the result measured 4.5.
(sa-define-sourced-syntax jolt-str1/i
  (syntax-rules ()
    ((_ e) (let ((v e)) (jolt-str1/i-body v)))
    ((_ c0 e) (let* ((c c0)
                     ;; what a call through the var reads (jolt-var-fn; str is
                     ;; never *ns*), read ahead of the argument
                     (f (if (sa-record-slot c 6) (var-cell-deref-bound c) (sa-record-slot c 2)))
                     (v e))
                (cond ((eq? f jolt-str) (jolt-str1/i-body v))
                      ((procedure? f) (f v))
                      (else (jolt-invoke f v)))))))
(sa-define-sourced-syntax jolt-str1/i-body
  (syntax-rules ()
    ((_ v) (cond ((string? v) v)
                 ((sb-builder-jhost? v) (sb-str v))
                 (else (jolt-str v))))))
;; (nth coll i) and (nth coll i not-found) on Chez (calls.clj native-op): an
;; in-range index into a vector or a string answers inline -- destructuring a
;; pair is two of these, and tools.reader destructures every [line column] it
;; reads -- and everything else (nil, a default taken, a seq, an array, an index
;; out of range or not a fixnum) is jolt-nth, which owns the answer and the error.
;; A not-found operand is evaluated with the other two, in order, whichever
;; branch answers: nth is a call, and Clojure evaluates every argument of one,
;; so its side effect or throw is never skipped by an in-range index (#1767).
;; A literal index reads through pvec-nth-const/i (collections.ss), any other
;; through pvec-nth-in-range. The macros keep the call's position, so an index out
;; of range is reported at the nth and not at its fn's first line.
(sa-define-sourced-syntax jolt-nth/i
  (lambda (x)
    (syntax-case x ()
      ((_ c0 k0 d0 ...)
       (with-syntax ((read (if (fixnum? (syntax->datum #'k0)) #'pvec-nth-const/i #'pvec-nth-in-range)))
         #'(jolt-nth/i-body read c0 k0 d0 ...))))))
(sa-define-sourced-syntax jolt-nth/i-body
  (syntax-rules ()
    ((_ read c0 k0 d0) (let* ((c c0) (k k0) (d d0)) (jolt-nth/i-read read c k d)))
    ((_ read c0 k0) (let* ((c c0) (k k0)) (jolt-nth/i-read read c k)))))
(sa-define-sourced-syntax jolt-nth/i-read
  (syntax-rules ()
    ((_ read c k d ...)
     (if (and (pvec? c) (fixnum? k) (fx>=? k 0) (fx<? k (pvec-cnt c)))
         (read c k)
         (jolt-nth-rest/i c k d ...)))))
;; jolt-nth/i past its vector read. The back end's own inline vector read
;; (backend_scheme.clj emit-vec-idx-read) falls back to this rather than to
;; jolt-nth/i, which would open-code the vector read a second time in a branch
;; that has already refused it: a fn of 136 such reads took twice as long to
;; compile (malli.impl.util/-every-pred, 432 ms against 217). Its operands are
;; names, already evaluated.
(sa-define-sourced-syntax jolt-nth-rest/i
  (syntax-rules ()
    ((_ c k d ...)
     (if (and (string? c) (fixnum? k) (fx>=? k 0) (fx<? k (string-length c)))
         (string-ref c k)
         (jolt-nth c k d ...)))))
;; (:k rec) on Chez (backend_scheme.clj emit-keyword-call): the hit of
;; collections.ss's record cache, open-coded. Slot 1 of the site (jolt-kw-site)
;; holds (desc . field-index) once jolt-kw-rec-get has found K as a defrecord's
;; field; a receiver with that descriptor has that layout (a redefinition makes a
;; fresh descriptor), so the field is one slot read. The procedure path was four
;; calls deep, 19 ns against the JVM's 2.6 (#1713). Anything else -- a map, the
;; first lookup, another type -- is jolt-kw-get-site as before; a map pays one
;; pair? test for this. A default is an argument, so it is evaluated (after the
;; receiver) before the test, hit or not: (:k rec (swap! a inc)) runs the swap!
;; on every call, as the procedure path and the JVM do.
(sa-define-sourced-syntax jolt-kw-get-site/i
  (syntax-rules ()
    ((_ m0 k site0)
     (let* ((m m0) (site site0)) (jolt-kw-get-site/hit m k site)))
    ((_ m0 k site0 d0)
     (let* ((m m0) (site site0) (d d0)) (jolt-kw-get-site/hit m k site d)))))
(sa-define-sourced-syntax jolt-kw-get-site/hit
  (syntax-rules ()
    ((_ m k site d ...)
     (let ((c (vector-ref site 1)))
       (if (and (pair? c) (eq? (car c) (jrec-pic-desc/i m)))
           (jrec-slot/u m (cdr c))
           (jolt-kw-get-site m k site d ...))))))
;; (instance? T x) on Chez (backend_scheme.clj emit-site-cache-invoke): the hit of
;; records-interop.ss's jolt-instance-site, open-coded. A hit is the same T,
;; a receiver of one of the cached kinds and the current epoch. The procedure
;; computes the receiver's kind through
;; instance-kind-key, whose cond reaches a string only after jrec?, jreify? and
;; class-fast-name's chain (21 ns of a 29 ns check; a deftype's took 16 ns, the
;; JVM's instanceof ~0). Here the kind of a record and of the scalar types is read
;; inline, along with common collections. A scalar's key is the same string
;; instance-kind-key returns. Other kinds take the procedure.
(define instance-fast-key
  (let ((stable (lambda (a b) (let ((ka (instance-kind-key a))) (and ka (eq? ka (instance-kind-key b)) ka)))))
    (vector (stable "" (string #\a)) (stable 1 -7) (stable 1.5 -2.0) (stable #\a #\b)
            (stable #t #f) (stable (keyword #f "a") (keyword "x" "b")) (instance-kind-key jolt-nil)
            (stable (jolt-symbol #f "a") (jolt-symbol "x" "b")))))
(sa-define-sourced-syntax instance-fast-kind
  (syntax-rules ()
    ((_ x0)
     (let ((x x0))
       (cond ((jrec-pic-desc/i x))
             ((jreify? x)
              (and (not (jreify-delegate x))
                   (not (unbox reify-retired-box))
                   (car (jreify-methods x))))
             ((string? x) (vector-ref instance-fast-key 0))
             ((fixnum? x) (vector-ref instance-fast-key 1))
             ((flonum? x) (vector-ref instance-fast-key 2))
             ((char? x) (vector-ref instance-fast-key 3))
             ((boolean? x) (vector-ref instance-fast-key 4))
             ((keyword-t? x) (vector-ref instance-fast-key 5))
             ((eq? x jolt-nil) (vector-ref instance-fast-key 6))
             ((symbol-t? x) (vector-ref instance-fast-key 7))
             ((pvec? x) (pvec-class-name x))
             ((cseq? x) (cseq-class-name x))
             ((pmap? x) (pmap-class-name x))
             ;; a primitive array's kind is its element symbol, as
             ;; instance-kind-key answers (natives-array.ss set-instance-kind-extra!),
             ;; so (instance? Serializable bytes) hits here as a String does
             ((jolt-array? x) (let ((k (jolt-array-kind x))) (and (symbol? k) k)))
             (else #f))))))
(sa-define-sourced-syntax jolt-instance-site/i
  (syntax-rules ()
    ((_ site0 t0 val0)
     (let* ((site site0) (t t0) (val val0) (st (vector-ref site 0)))
       (if (and st (eq? t (vector-ref st 0))
                (fx=? (vector-ref st 5)
                      (fx+ instance-arms-epoch (fx+ jch-graph-epoch jolt-proto-epoch))))
           (let ((k (instance-fast-kind val)))
             (cond ((and k (eq? k (vector-ref st 3))) (vector-ref st 4))
                   ((and k (assq k (vector-ref st 6))) => cdr)
                   (else (jolt-instance-site site t val))))
           (jolt-instance-site site t val))))))
;; (.indexOf "literal" x) on Chez (interop.clj string-direct-forms): a literal of
;; up to 64 characters becomes a case over them, each to its first index, for a
;; char or an ASCII code point -- rewrite-clj tests every character it reads for a
;; token boundary as (.indexOf "\":;'@^`~()[]{}\\" (int c)), and the scan of the
;; literal was most of that. Anything else is str-index-of-any, which owns the
;; rest (a string needle, a wide code point, a non-literal target).
(sa-define-sourced-syntax str-index-of-any/i
  (lambda (x)
    (syntax-case x ()
      ((k t0 a0)
       (let ((dt (syntax->datum #'t0)))
         (if (and (string? dt) (fx<=? (string-length dt) 64))
             ;; the case is built as data, a lambda the template applies (cp0
             ;; inlines it): one clause per distinct character, its first index
             (with-syntax
               ((dispatch
                 (datum->syntax #'k
                   (list 'lambda '(ch)
                         (append (list 'case 'ch)
                                 (let loop ((cs (string->list dt)) (i 0) (seen '()) (acc '()))
                                   (cond ((null? cs) (reverse acc))
                                         ((memv (car cs) seen) (loop (cdr cs) (fx+ i 1) seen acc))
                                         (else (loop (cdr cs) (fx+ i 1) (cons (car cs) seen)
                                                     (cons (list (list (car cs)) i) acc)))))
                                 (list (list 'else -1)))))))
               #'(let* ((a a0)
                        (c (cond ((char? a) a)
                                 ((and (fixnum? a) (fx>=? a 0) (fx<=? a 127)) (integer->char a))
                                 (else #f))))
                   (if c (dispatch c) (str-index-of-any t0 a 0))))
             #'(str-index-of-any t0 a0 0)))))))
;; (.charAt s i) on Chez, S tested at the site or a literal: an in-range fixnum index
;; reads inline, and jolt-char-at-coerced has the coercion and the error.
(sa-define-sourced-syntax jolt-char-at/i
  (syntax-rules ()
    ((_ s i0) (let ((i i0))
                (if (and (fixnum? i) (fx>=? i 0) (fx<? i (string-length s)))
                    (string-ref s i)
                    (jolt-char-at-coerced s i))))))
;; FORM, the code that stands in for a call of the method M of class CLS on T, a
;; receiver the compiler has only a hint for (interop.clj hinted-receiver-emit); OK? is
;; the test of it. A wrong one is refused here and not by the first thing FORM does with
;; it, so the message names the method and not the host procedure, and by a call that is
;; not the last, so the caller keeps its frame. The 0 is never reached.
(sa-define-sourced-syntax jolt-hinted-call/i
  (syntax-rules ()
    ((_ ok? t cls m local (arg ...) form)
     (if (ok? t) form (begin (jolt-receiver-fail t 'cls 'm local arg ...) 0)))))
;; A protocol fn's cache key for a host value whose TYPE alone decides the impl
;; protocol-resolve finds (calls.clj emit-pic-call): a string, a fixnum, a
;; flonum, a char, nil, a boolean, a keyword -- values that carry no metadata, so
;; an :extend-via-metadata protocol cannot answer differently for two of them.
;; One symbol per type, never eq? to a record descriptor; #f for anything else,
;; which resolves without caching as before.
(define-syntax jolt-pic-host-key/i
  (syntax-rules ()
    ((_ x0) (let ((x x0))
              (cond ((string? x) 'jolt-pic-key-string)
                    ((fixnum? x) 'jolt-pic-key-fixnum)
                    ((char? x) 'jolt-pic-key-char)
                    ((flonum? x) 'jolt-pic-key-flonum)
                    ((eq? x jolt-nil) 'jolt-pic-key-nil)
                    ((boolean? x) 'jolt-pic-key-boolean)
                    ((keyword-t? x) 'jolt-pic-key-keyword)
                    (else #f))))))
;; (zero? x), (pos? x), (neg? x) on Chez: a fixnum answers inline, anything else
;; takes the procedure, which owns the coercion and the error (calls.clj
;; native-op). As calls they cost ~10 ns for a fixnum compare.
(sa-define-sourced-syntax jolt-zero?/i
  (syntax-rules () ((_ e) (let ((x e)) (if (fixnum? x) (fx=? x 0) (jolt-zero? x))))))
(sa-define-sourced-syntax jolt-pos?/i
  (syntax-rules () ((_ e) (let ((x e)) (if (fixnum? x) (fx>? x 0) (jolt-pos? x))))))
(sa-define-sourced-syntax jolt-neg?/i
  (syntax-rules () ((_ e) (let ((x e)) (if (fixnum? x) (fx<? x 0) (jolt-neg? x))))))
;; What a case of ints looks its value up by: a fixnum is its own number.
(sa-define-sourced-syntax jolt-case-int/i
  (syntax-rules () ((_ e) (let ((x e)) (if (fixnum? x) x (jolt-case-int x))))))
;; java.lang.Character's predicates on a char, open-coded for ASCII on Chez
;; (calls.clj emit-host-static-call); any other argument -- a wider char, an int
;; code point -- takes the static site, FALLBACK, as before. Java's rules in
;; ASCII: whitespace is 9-13, 28-31 (the separators) and space; digits 0-9;
;; letters A-Z a-z.
(sa-define-sourced-syntax jolt-char-pred/i
  (lambda (x)
    (syntax-case x ()
      ((_ kind c0 fallback)
       (with-syntax ((test
                      (case (syntax->datum #'kind)
                        ((whitespace) #'(let ((n (char->integer c)))
                                          (or (fx=? n 32) (and (fx>=? n 9) (fx<=? n 13))
                                              (and (fx>=? n 28) (fx<=? n 31)))))
                        ((digit) #'(and (char>=? c #\0) (char<=? c #\9)))
                        ((upper) #'(and (char>=? c #\A) (char<=? c #\Z)))
                        ((lower) #'(and (char>=? c #\a) (char<=? c #\z)))
                        ((letter) #'(or (and (char>=? c #\a) (char<=? c #\z))
                                        (and (char>=? c #\A) (char<=? c #\Z))))
                        ((letter-or-digit) #'(or (and (char>=? c #\a) (char<=? c #\z))
                                                 (and (char>=? c #\A) (char<=? c #\Z))
                                                 (and (char>=? c #\0) (char<=? c #\9))))
                        (else (syntax-error #'kind "unknown char predicate")))))
         #'(let ((c c0))
             (if (and (char? c) (char<? c #\x80)) test (fallback c))))))))
;; (.-f x) on an unproven receiver (backend interop.clj): the site's hit open-
;; coded -- the receiver's descriptor against the one the site cached, then the
;; cached place read unchecked (records-dispatch.ss jrec-field-site-ref, which
;; fills the site and answers every other receiver). As a call, each read paid
;; the call and the checked per-arity accessor behind it: ~13 ns for a load.
(sa-define-sourced-syntax jrec-field-site-ref/i
  (syntax-rules ()
    ((_ site0 o0 name)
     (let ((site site0) (o o0))
       (let ((c (unbox site)))
         (if (and c (record? o (record-type-descriptor jrec))
                  (eq? (sa-record-slot o 0) (car c))
                  (not (fx=? (caar method-dispatch-arms) arm-priority-user-override)))
             (sa-record-slot o (cdr c))
             (jrec-field-site-ref site o name)))))))
;; The unchecked loads above name record slots by number, so a field added to
;; var-cell or to the jrec base, or a reordered one, would read the wrong slot
;; with no type test to catch it. Check every number against a built instance
;; as the runtime loads, so a layout change fails the boot naming this place.
(let ((c (make-var-cell 'ns 'name 'root #f #f #f 'dyn #f))
      (r (make-jrec2 'desc 'ext 0 'meta 'f0 'f1))
      (s (jrec-wide/i 9 'desc 'v0 'v1 'v2 'v3 'v4 'v5 'v6 'v7 'v8))
      (fail (lambda (what)
              (error 'rt.ss (string-append "record layout moved under an unchecked slot load: " what
                                           " (update the slot numbers in jolt-var-fn / jrec-*/u)")))))
  (unless (and (eq? (sa-record-slot c 2) 'root) (eq? (sa-record-slot c 6) 'dyn))
    (fail "var-cell root / dyn-bound?"))
  (unless (and (eq? (jrec-pic-desc/i r) 'desc) (eq? (jrec-slot/u r 0) 'f0) (eq? (jrec-slot/u r 1) 'f1))
    (fail "jrec desc / inline fields"))
  (unless (and (eq? (jrec-pic-desc/i s) 'desc) (eq? (jrec-slot/u s 0) 'v0) (eq? (jrec-slot/u s 8) 'v8))
    (fail "wide jrec inline fields"))
  (let ((rf (make-jreify 'm 'p #f #f 'mt 'ly 'ev)))
    (unless (and (eq? (sa-record-slot rf 5) 'ly) (eq? (jreify-env rf) 'ev))
      (fail "jreify layout / env"))))

;; java.lang.String method interop: jolt-string-method, the
;; portable String/CharSequence surface record-method-dispatch falls through to on
;; a string target. After regex.ss (jolt-re-pattern/regex-t-irx) + records.ss
;; (which references jolt-string-method).
(load "host/chez/java/natives-str.ss")

;; host class statics + constructors: host-static-ref/
;; host-static-call/host-new + the jhost method registry. Loads LAST — it extends
;; record-method-dispatch (records.ss) and reuses natives-str helpers (str-trim,
;; ascii-string-down, re-split, str-split-drop-trailing) + the regex-t accessors.
(load "host/chez/java/java-parse.ss")           ; Long/parseLong & co: the NumberFormatException family (shared)
;; Host shims that load on first reference rather than with the boot: rt.ss names
;; them (lazy-load "PATH") below, and the index says what each one registers so a
;; miss on any of it loads the file (#1517). Ahead of host-static.ss, whose lookups
;; ask it.
(load "host/chez/lazy-shims.ss")
(load "host/chez/lazy-shims-index.ss")
(load "host/chez/java/ctor-arities.ss")         ; the constructors' argument counts
(load "host/chez/java/host-static.ss")          ; registries + jhost + the emit entry points
(load "host/chez/java/stream-lock.ss")          ; the lock a java.io stream's methods run under
(load "host/chez/java/enums.ss")                ; the enum model every enum shim declares through
(load "host/chez/java/string-builder.ss")       ; StringBuilder/StringBuffer over jhost (shared)
(lazy-load "host/chez/java/text-normalize.ss")       ; java.text.Normalizer's quick-check fast paths
(load "host/chez/java/host-static-methods.ss")  ; Class/member static methods + fields
(load "host/chez/java/class-model.ss")          ; java.lang.Class values + the class model core reads (shared)
(load "host/chez/java/jutil-colls.ss")         ; java.util Map/Set/List shims to =, hash, pr, str (shared)
(load "host/chez/java/tree-map.ss")            ; TreeMap / TreeSet + Comparator objects (shared)
;; Comparators$NaturalOrderComparator is an enum on the JDK, and Comparator/naturalOrder
;; answers its one constant. Declared here rather than in tree-map.ss, which Gambit
;; includes without the enum model, or enum-colls.ss, which loads on first reference
;; and would re-class a comparator the boot already hands out.
(register-enum-class! "java.util.Comparators$NaturalOrderComparator"
  (list (cons "INSTANCE" tm-natural-order)))
(load "host/chez/java/linked-hash.ss")          ; LinkedHashMap / LinkedHashSet
(load "host/chez/java/host-static-classes.ss")  ; instantiable host object classes
;; jolt.host/class-names and all-classes (#1663): reads the tables loaded above.
(lazy-load "host/chez/java/class-enum.ss")
;; clojure.math and the IEEE 754 bit patterns (dbl->bits, flt->bits, ...).
;; Self-contained; ahead of byte-buffer.ss, which encodes floats with them.
(load "host/chez/java/math.ss")
(load "host/chez/java/math-int.ss")          ; the integer statics, fma, clamp, and StrictMath's
(load "host/chez/java/byte-buffer.ss")          ; java.nio.ByteBuffer over a byte-array
(load "host/chez/java/charset-coding.ss")       ; CharBuffer + the CharsetDecoder decode loop

;; generic dot-form dispatch: field access + map/vector member access
;; for the `.` / `.-field` desugar. Loads after host-static.ss so it wraps every
;; record-method-dispatch arm (jhost/number/regex/jrec/string) and falls through.
(load "host/chez/java/dot-forms.ss")

;; java.io.File + host file I/O: path-backed jfile record, slurp/spit/
;; flush, file-seq dir primitives, clojure.java.io/file. Loads LAST so its jfile
;; arm wraps the fully-built record-method-dispatch and the str/type/instance-check
;; extensions sit over every prior shim.
(load "host/chez/java/io.ss")
(load "host/chez/java/nio-file.ss")             ; java.nio.file: Path / Paths / PathMatcher
;; After nio-file.ss: it adds PosixFilePermissions/fromString, which answers an
;; EnumSet, to the class nio-file.ss registers.
(lazy-load "host/chez/java/enum-colls.ss")           ; EnumSet / EnumMap over the enum model
(lazy-load "host/chez/java/char-props.ss")           ; Character's bidi, emoji and identifier tables
(lazy-load "host/chez/java/char-names.ss")           ; Character/getName and codePointOf
(load "host/chez/terminal.ss")                  ; the console under the REPL line editor

;; #inst values + the java.util/java.text date layer: jinst (RFC3339 ms), Date,
;; sql.Date/Timestamp, Calendar, TimeZone, SimpleDateFormat. Loads LAST — it
;; extends record-method-dispatch / jolt-get / jolt= / jolt-hash / jolt-pr-str /
;; jolt-type / instance-check and uses host-static.ss's registries. libc time
;; primitives (zone offset, locale names) exposed as jolt.host vars, used by the
;; library's zone/localized layer.
(load "host/chez/java/tz-primitives.ss")
(load "host/chez/java/inst-time.ss")
(load "host/chez/java/simple-date-format.ss")

;; java.time is split (RFC 0008): the base VALUE types (Instant, LocalDate/Time/
;; DateTime, Duration, Period, Year/YearMonth, enums) are portable Clojure under
;; stdlib/jolt/time/, autoloaded on first use by host-static.ss with no dependency.
;; Everything that formats or names a zone (DateTimeFormatter, ZoneOffset/ZoneId,
;; ZonedDateTime/OffsetDateTime, localized formatting, java.util.Locale) is the
;; jolt-lang/time library — one implementation of each, not carried in core.

;; Chez-side data reader: read-string, and the reader *in* is over. Loads after
;; inst-time.ss, whose #uuid/#inst constructors it uses; it needs the full
;; value/collection layer above.
(load "host/chez/reader.ss")

;; reader/macro runtime support: #?() feature set, reader-conditional + re-matcher
;; tagged-map ctors, macroexpand. After ns.ss; macroexpand call-time-refs the macro
;; table (host-contract) + analyzer ctx.
(load "host/chez/natives-reader.ss")

;; Java-style arrays: object/typed array constructors + a jolt-array
;; backing; extends count/nth/seq/get/ref-put! so the overlay aget/aset/alength see
;; it. After the dispatchers it chains.
(load "host/chez/java/natives-array.ss")

;; java.util.stream: Stream / IntStream / LongStream / DoubleStream over lazy
;; seqs, Collectors, and Collection.stream(). After natives-array.ss (toArray,
;; Arrays/stream) and host-static-classes.ss (Optional, the collection shims).
(load "host/chez/java/streams.ss")

;; java.util.function default methods (negate/andThen/…) for every implementer,
;; the lambdas they answer, and Function/identity & co. After streams.ss.
(load "host/chez/java/fi-defaults.ss")
;; AbstractCollection / AbstractList / Map / Queue defaults every java.util shim
;; inherits (containsAll, indexOf, subList, getOrDefault, …), at the end of the
;; dispatch chain behind fi-defaults.ss's.
(load "host/chez/java/coll-defaults.ss")
;; Collections.unmodifiable* / synchronized* views and List/Set/Map.of — after
;; coll-defaults.ss, whose inherited members the views reach through.
(load "host/chez/java/jutil-views.ss")
;; The views and spliterators the boot's own collections answer through: HashMap's
;; keySet / values / entrySet, List.reversed(), SequencedMap's views, Spliterator.
(load "host/chez/java/jutil-coll-views.ss")
;; (proxy [clojure.lang.APersistentMap] …): what the class writes over its
;; abstract methods, and the arms that make such a proxy a map to clojure.core
(load "host/chez/java/apersistent-map.ss")
;; Vector, Stack, Hashtable, BitSet, PriorityQueue and the java.util.concurrent
;; collections, over the jx registry jutil-views.ss keeps.
(lazy-load "host/chez/java/jutil-concurrent.ss")
(lazy-load "host/chez/java/array-deque.ss")        ; java.util.ArrayDeque, a ring buffer
(lazy-load "host/chez/java/jutil-checked.ss")      ; java.util.Collections.checked*
(lazy-load "host/chez/java/jutil-statics.ss")      ; Collections.shuffle, singleton, asLifoQueue, ...
(lazy-load "host/chez/java/hex-format.ss")         ; java.util.HexFormat

;; java.io byte/char streams (FileInputStream/…/ByteArrayOutputStream/Buffered*)
;; over Chez ports. After io.ss (extends its slurp/__close/reader-jhost?) and
;; natives-array.ss (the byte-array <-> bytevector bridge).
(load "host/chez/java/io-streams.ss")
;; java.util.Scanner, reading through any Reader or InputStream above.
(lazy-load "host/chez/java/scanner.ss")

;; zlib: the entry points java.util.zip binds (jolt_z_* in a built binary, see
;; host/chez/stub/jolt_zlib.h) and the z_stream they drive. Mechanism only; the
;; java.util.zip classes load after it.
(load "host/chez/java/zlib.ss")

;; What the java.util.zip classes share: the JDK's array range check, byte[]
;; access, and CRC32 / Adler32. The class rows are in class-hierarchy.ss.
(load "host/chez/java/zip-base.ss")

;; java.util.zip.Inflater, and the window/output/range helpers Deflater shares.
(load "host/chez/java/zip-inflater.ss")

;; java.util.zip.Deflater and its static fields.
(load "host/chez/java/zip-deflater.ss")

;; InflaterInputStream and DeflaterInputStream: in-streams over custom ports, and
;; the frame GZIPInputStream and ZipInputStream share.
(load "host/chez/java/zip-in-streams.ss")

;; DeflaterOutputStream: an out-stream over a custom port, and the frame
;; GZIPOutputStream shares.
(load "host/chez/java/zip-out-streams.ss")

;; GZIPInputStream and GZIPOutputStream on those frames.
(lazy-load "host/chez/java/zip-gzip.ss")

;; ZipEntry, and ZipInputStream on the in-stream frame.
(load "host/chez/java/zip-entries.ss")

;; ZipFile, and the central-directory index the loader's jar roots share.
(load "host/chez/java/zip-file.ss")

;; The application image's resources as a read-only NIO filesystem.
(load "host/chez/java/embedded-archive.ss")
;; After embedded-archive.ss: the "jar" scheme is this provider's, which hands the
;; embedded archive's URIs back to it.
(load "host/chez/java/zipfs.ss")

;; Manifest and Attributes values used by archives and connections.
(load "host/chez/java/embedded-manifest.ss")

;; URLConnection and JarURLConnection over those resources.
(load "host/chez/java/embedded-url.ss")

;; ZipOutputStream on the out-stream frame.
(load "host/chez/java/zip-out-entries.ss")

;; JarInputStream and JarOutputStream on the two zip streams, with the Manifest.
(load "host/chez/java/jar-streams.ss")

;; java.lang.ProcessBuilder / Process. After io-streams (make-in-stream /
;; make-out-stream) and host-static-methods (all-env-pairs).
;; proxy: extends-by-delegation over a concrete host class. After host-static.ss
;; (host-new + the ctor table it probes), records-interop.ss (instance-check) and
;; io-streams.ss, so a proxy over a stream class finds its constructor.
(load "host/chez/java/proxy.ss")
;; proxies over APersistentVector and APersistentSet, after the constructor hook
(load "host/chez/java/apersistent-coll.ss")
(lazy-load "host/chez/java/process.ss")

;; clojure.lang.PersistentQueue: a functional queue + EMPTY static.
;; Chains seq/count/empty?/peek/pop/conj/sequential?/class/instance?/printer, so
;; load after natives-array (the dispatchers it extends).
(load "host/chez/java/natives-queue.ss")

;; syntax-quote form builders: __sqcat/__sqvec/__sqmap/__sqset/
;; __sq1, def-var!'d into clojure.core. A cross-compiled macro expander (analyzer
;; on Chez) calls these to build its expansion as reader forms. Needs the
;; collection/seq layer + def-var!; order-independent past those.
(load "host/chez/syntax-quote.ss")

;; concurrency: real OS-thread futures + blocking promises, shared-heap
;; (JVM) semantics. Loaded LAST — chains the fully-built jolt-deref and conveys the
;; thread-local binding stack (dyn-binding.ss) into workers. pmap/pcalls/pvalues
;; (overlay, over `future`) light up once future-call exists here.
(load "host/chez/java/concurrency.ss")
(lazy-load "host/chez/java/references.ss")  ; java.lang.ref references, queues, the collection wakeup
(lazy-load "host/chez/java/cleaner.ss")
;; After concurrency.ss: take and poll wait as BlockingQueue.take does (ms->timeout).
(lazy-load "host/chez/java/nio-watch.ss")          ; java.nio.file.WatchService (polling)
;; After concurrency.ss and over jutil-concurrent.ss's heap: take waits as
;; ArrayBlockingQueue's does.
(lazy-load "host/chez/java/priority-blocking-queue.ss") ; java.util.concurrent.PriorityBlockingQueue
(load "host/chez/thread-probe.ss")       ; OS thread state for the pinned-carrier sampler

;; Semaphore and ReentrantReadWriteLock on the same wait protocol (jolt-cv-wait),
;; and AtomicIntegerArray / AtomicLongArray beside the scalar atomics.
(lazy-load "host/chez/java/concurrency-sync.ss")
(lazy-load "host/chez/java/atomic-arrays.ss")

;; clojure.core.async: real-thread blocking channels + go/go-loop/
;; thread macros, def-var!'d into clojure.core.async. After concurrency.ss (reuses
;; ms->duration) and the collection/seq layer.
(load "host/chez/java/async.ss")
;; core.async's dispatch: callbacks, go blocks on the thread backend, thread
;; bodies (the :mixed pool). async.ss calls into it at run time.
(load "host/chez/java/async-dispatch.ss")

;; Fibers (R1, jolt-nvpr.2): the fiber primitive + single-carrier scheduler
;; behind the CONTRACT.txt `coroutines` tier. scheme-adapter-runtime.ss loaded
;; fibers.ss ahead of the runtime; the pieces of the runtime a park saves and
;; restores exist now, so hand them over.
(jolt-fibers-bind-runtime! jolt-finally-in dyn-binding-stack chez-current-ns-param *txn*)
(set! jolt-park-unwinding?-hook jolt-fiber-park-unwinding?)
(set! jolt-fiber-carry-hook carry-load-record)

;; Fiber-aware <! / >! (R3, jolt-nvpr.4): the one waiter protocol for threads
;; and fibers. After BOTH async.ss (the channel + handler machinery) and
;; fibers.ss (sa-fiber-resume) — it registers the fiber wakeup strategy and
;; the jolt-fiber-<! / jolt-fiber->! primitives. Not loaded by the adapter
;; runtime (it depends on async.ss).
(load "host/chez/java/fibers-async.ss")

;; Escape continuations as a jolt API (issue #736): jolt.host/call-cc, which
;; stdlib/jolt/continuations.clj presents as call-cc / letcc. After fibers.ss —
;; the guard that refuses an escape captured on another fiber reads the fiber
;; vreg, and refusing is what keeps a cross-fiber invoke from hanging.
(lazy-load "host/chez/continuations.ss")

;; The cheap park (R7, jolt-nvpr.9): __sm-spawn/__sm-take/__sm-put, the ops a
;; CPS'd go body (the pass in clojure.core.async) calls. A
;; lexically-parking body stores the rest of the computation as an ordinary
;; closure in the fiber's SM field, clears k, and switches without capturing a
;; continuation — no stack segment held while parked. Those two writes are the
;; whole resume rule: jolt-fiber-resume* takes k when it is set and re-enters
;; through the thunk when it is clear, which is what puts the driver (and the
;; body's exception handler) back for a cheap resume. Loaded after
;; fibers-async.ss (reuses its waiter handler and channel protocol).
(load "host/chez/java/sm.ss")

;; BigDecimal: the jbigdec value type + bigdec/decimal?/class/equality/
;; printing. Loads LAST so its set!-wraps of jolt-class/jolt=2/the printers sit
;; outermost over every earlier extension.
(load "host/chez/java/math-context.ss")  ; MathContext + RoundingMode constants (shared with gambit)
(load "host/chez/java/bigdec.ss")
(load "host/chez/java/number-objects.ss")         ; atomics and proxies of Number as numbers
(load "host/chez/java/biginteger.ss")             ; java.math.BigInteger over the exact integers
(load "host/chez/float.ss")                       ; java.lang.Float as a value (jfloat)
(load "host/chez/surrogates.ss")                  ; a UTF-16 surrogate unit as a Character (jsurr)
(lazy-load "host/chez/json.ss")                   ; native JSON parser/generator (jolt.host/json-*)

;; The library seam for extending / overriding a class jolt already part-shims.
;; After every java shim and after bigdec.ss's class-arm wraps, so the class name
;; a lookup resolves against is the final one.
(lazy-load "host/chez/java/class-extensions.ss")
(lazy-load "host/chez/java/api-manifest.ss")

;; Native stack traces: jv$ns/name -> source registry + continuation frame walk +
;; uncaught-throwable renderer. After the printers/equality it relies on.
(load "host/chez/source-registry.ss")

;; The sampling profiler (jolt.profile/sample!): the sample client of the tick
;; scheduler (ticks.ss). After source-registry.ss, which resolves its frames.
(load "host/chez/sampler.ss")

;; Unique anon-fn names -> {source form, ns, free locals} for the image write
;; side. Plain defines (no def-var! / manifest lines): only emitted code and the
;; image writer call them, never Clojure.
(load "host/chez/fn-form-registry.ss")

;; Runtime specialization of hot protocol call sites (#1861): the per-site
;; counters `jolt run` code carries, their samples, and installing a recompiled
;; owner. The recompile itself is compile-eval.ss's. Plain defines, called only
;; by emitted code.
(load "host/chez/specialize.ss")

;; State images: dump the value graph to a file and read it back. Loads LAST —
;; walks jolt collections, var cells and atoms, prints paths through the printers,
;; and reads proc-name-tbl to write a fn as its var's name.
(load "host/chez/java/image-codecs.ss")         ; how the host's values travel in an image
(load "host/chez/state-image.ss")

;; Plain-record site resolvers bypass only this built-in dispatch list.
(set! record-method-resolver-arms method-dispatch-arms)

;; The stall watch (see "a stalled collection says so" above): after every
;; load, so a rendezvous that times out finds the reporter's dependencies.
(jolt-gc-stall-setup!)
(set! jolt-gc-stall-watch-installed?
  (sa-gc-install-stall-watch! jolt-gc-stall-seconds jolt-report-gc-stall))
