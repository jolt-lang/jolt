;; thread-probe.ss — what the OS says a thread is doing, for the pinned-carrier
;; sampler (fibers.ss jolt-fiber-watchdog-sample!).
;;
;; Its own file, loaded from rt.ss after jolt-foreign-proc-safe: fibers.ss is
;; first loaded by scheme-adapter-runtime.ss, before that macro exists, and only
;; calls these once carriers run.
;;
;; (jolt-os-thread-handle) -> the calling thread's OS handle, or #f: its Mach
;; thread port on macOS, its tid on Linux. (jolt-os-thread-probe h) -> (values
;; state cpu-ms): state is blocked (waiting in the kernel), runnable (running or
;; ready to), or #f when the OS cannot be asked; cpu-ms is the thread's user +
;; system time. Each symbol resolves to #f where it does not exist, and the probe
;; then answers (values #f #f).
(define c-mach-thread-self (jolt-foreign-proc-safe "mach_thread_self" '() 'unsigned-32))
(define c-mach-thread-info (jolt-foreign-proc-safe "thread_info" '(unsigned-32 int uptr uptr) 'int))
(define c-mach-port-deallocate (jolt-foreign-proc-safe "mach_port_deallocate" '(unsigned-32 unsigned-32) 'int))
(define c-gettid (jolt-foreign-proc-safe "gettid" '() 'int))
(define c-syscall0 (jolt-foreign-proc-safe "syscall" '(long) 'long))
(define c-sysconf (jolt-foreign-proc-safe "sysconf" '(int) 'long))
;; gettid is in glibc from 2.30 only; older ones (the manylinux floor) take the
;; raw syscall, whose number is per architecture
(define (linux-gettid-nr)
  (case (sa-arch) ((x86-64) 186) ((arm64) 178) ((i386) 224) (else #f)))
(define (jolt-os-thread-handle)
  (guard (e (#t #f))
    (case (sa-os-family)
      ((macos) (and c-mach-thread-self (c-mach-thread-self)))
      ((linux) (cond (c-gettid (c-gettid))
                     ((and c-syscall0 (linux-gettid-nr)) => (lambda (nr) (c-syscall0 nr)))
                     (else #f)))
      (else #f))))
;; a Mach thread port is a right the thread holds a reference to; give it back
(define (jolt-os-thread-release! h)
  (guard (e (#t (void)))
    (when (and h (eq? (sa-os-family) 'macos) c-mach-port-deallocate (sa-foreign-entry? "mach_task_self_"))
      (c-mach-port-deallocate (sa-foreign-ref 'unsigned-32 (sa-foreign-entry-address "mach_task_self_") 0) h))))
;; thread_basic_info is ten integers: user and system time as (seconds,
;; microseconds) pairs, cpu_usage, policy, run_state, flags, suspend_count,
;; sleep_time. THREAD_BASIC_INFO is flavor 3; run_state 1 is running or
;; runnable, 3 waiting, 4 waiting uninterruptibly.
(define (mach-thread-probe h)
  (let ((buf (sa-foreign-alloc 44)))
    (sa-foreign-set! 'integer-32 buf 40 10)
    (let ((rc (guard (e (#t -1)) (c-mach-thread-info h 3 buf (+ buf 40)))))
      (let-values (((st cpu)
                    (if (eqv? rc 0)
                        (let ((i (lambda (k) (sa-foreign-ref 'integer-32 buf (* 4 k)))))
                          (values (case (i 6) ((1) 'runnable) ((3 4) 'blocked) (else #f))
                                  (+ (* 1000 (+ (i 0) (i 2))) (quotient (+ (i 1) (i 3)) 1000))))
                        (values #f #f))))
        (sa-foreign-free buf)
        (values st cpu)))))
;; /proc/self/task/<tid>/stat: the state letter is the first field after the
;; parenthesized name, utime and stime the 12th and 13th after it, in clock ticks
(define linux-clk-tck #f)
;; _SC_CLK_TCK is 2 on glibc and 6 on bionic, where 2 is _SC_BC_DIM_MAX (2048):
;; read as ticks per second it made a thread's CPU time come out 20x too small on
;; Android. Tried in turn, as rt.ss heap-phys-from-sysconf does its pairs; a tick
;; rate outside 10..1000 Hz is a constant that means something else here.
(define (linux-sysconf-clk-tck)
  (and c-sysconf
       (let try ((names '(2 6)))
         (and (pair? names)
              (let ((n (guard (e (#t #f)) (c-sysconf (car names)))))
                (if (and (exact? n) (<= 10 n 1000)) n (try (cdr names))))))))
(define (linux-thread-probe tid)
  (guard (e (#t (values #f #f)))
    (let* ((line (call-with-input-file
                  (string-append "/proc/self/task/" (number->string tid) "/stat") get-line))
           (close (let loop ((i (- (string-length line) 1)))
                    (if (char=? (string-ref line i) #\)) i (loop (- i 1)))))
           (fields (let loop ((i (+ close 2)) (start (+ close 2)) (acc '()))
                     (cond ((= i (string-length line)) (reverse (cons (substring line start i) acc)))
                           ((char=? (string-ref line i) #\space)
                            (loop (+ i 1) (+ i 1) (cons (substring line start i) acc)))
                           (else (loop (+ i 1) start acc)))))
           (tck (or linux-clk-tck
                    (let ((t (or (linux-sysconf-clk-tck) 100)))
                      (set! linux-clk-tck t) t)))
           (ticks (+ (string->number (list-ref fields 11)) (string->number (list-ref fields 12)))))
      (values (case (string-ref (car fields) 0) ((#\R) 'runnable) ((#\S #\D) 'blocked) (else #f))
              (quotient (* ticks 1000) tck)))))
(define (jolt-os-thread-probe h)
  (if (not h)
      (values #f #f)
      (case (sa-os-family)
        ((macos) (if c-mach-thread-info (mach-thread-probe h) (values #f #f)))
        ((linux) (linux-thread-probe h))
        (else (values #f #f)))))
