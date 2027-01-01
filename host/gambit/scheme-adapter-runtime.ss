;; scheme-adapter-runtime.ss — the RUNTIME half of the portable-scheme-layer
;; adapter (PSL R3, epic jolt-867l) — GAMBIT TARGET (native gsi, G1 demo).
;;
;; The Chez adapter (host/chez/scheme-adapter-runtime.ss) owns the system-tier
;; FORBIDDEN names and exposes them through named capability entry points; a
;; non-Chez target implements (or explicitly degrades) this one small surface
;; instead of chasing call sites. This file is the Gambit implementation:
;; same sa-* names, same call shapes, same doc discipline, with the G1 demo
;; degradations below. Loaded FIRST in every boot path, after prelude-shims.ss
;; (which owns the (gambit) import) — so this file needs no import of its own.
;;
;; G1 degradation summary (each is documented at its entry point):
;;   - real:  sa-real-time-ms, sa-file-mtime-ms, sa-host-tag and the identity
;;            derived values. Everything else that can be honest is honest.
;;   - ffi:   the ENTIRE tier raises a message-carrying condition
;;            ((error 'sa-foreign-alloc "ffi is unsupported on the gambit
;;            target")) — never a bare raise (jolt surfaces ex-message, and a
;;            bare raise surfaces nil; that lesson is paid for). The G2 boot
;;            manifest excludes java/ffi.ss entirely, so these are only
;;            reached if jolt-level ffi is attempted.
;;   - native-compile / image: raise, message-carrying — the AOT cache and
;;            jolt.image treat the raise as a clean cache disable / unsupported.
;;   - introspect: off (sa-introspect-enabled? is #f) — frames '() / proc-info
;;            #f / zero-vector stats; backtraces render from the compile-time
;;            tables alone, exactly the documented degraded mode.
;;   - subprocess: sa-run-process raises (demo target; Gambit's open-process
;;            ports exist but the demo scope does not ship a process tier).

;; ---- parameters: what a new thread starts with -------------------------------
;; The Chez adapter's four constructors: a value of its own for each thread that a
;; new one starts at START, the same for one that is bound often, a value a new one
;; takes from its creator, and one value for all threads. A new Gambit thread shares
;; its creator's cells, so the last two are plain parameters here, and the first is
;; one that sa-call-with-adopted-thread gives a new thread a cell for. The second is
;; the first: parameterize takes only a parameter here, and no lock.
(define sa-fresh-parameters (box '()))   ; ((parameter . start) ...), newest first
(define sa-make-fresh-parameter
  (case-lambda
    ((v) (sa-make-fresh-parameter v v))
    ((v start)
     (let ((p (make-parameter v)))
       (set-box! sa-fresh-parameters (cons (cons p start) (unbox sa-fresh-parameters)))
       p))))
(define (sa-make-fresh-cell v) (sa-make-fresh-parameter v))
(define-syntax sa-make-inherited-parameter
  (syntax-rules () ((_ v why) (make-parameter v))))
(define-syntax sa-make-process-parameter
  (syntax-rules () ((_ v why) (make-parameter v))))

;; (sa-call-with-adopted-thread thunk) -> thunk's values
;; Run THUNK, the whole of a thread's work, with a cell of the thread's own for
;; every fresh parameter, at its starting value, and the current ports at the
;; console. Bound, not assigned: a parameter the thread did not bind is still its
;; creator's cell, which an assignment in either would change for both.
(define (sa-call-with-adopted-thread thunk)
  (let loop ((l (unbox sa-fresh-parameters)))
    (if (null? l)
        (parameterize ((current-output-port (console-output-port))
                       (current-error-port (console-error-port)))
          (thunk))
        (parameterize (((caar l) (cdar l))) (loop (cdr l))))))
;; (sa-adopt-thread!) -> void. For a thread that C started; none is, on this target.
(define (sa-adopt-thread!) (if #f #f))

;; ---- system tier (capability: system) --------------------------------------

;; (sa-run-process cmd transcoder) -> (values stdin stdout stderr pid)
;; Spawn CMD (a shell string) with block buffering and the given transcoder
;; (#f = binary), returning the four process ports and the pid. Contract: a
;; target must provide exactly this shape. Degradation: a target without
;; subprocess support must raise 'unsupported — every caller genuinely needs
;; the subprocess, so none of them may be silently degraded. The G1 demo
;; raises with a message-carrying condition.
(define (sa-run-process cmd transcoder)
  (error 'sa-run-process "subprocess support is unsupported on the gambit target" cmd))

;; (sa-environment-pairs) -> list of (name . value)
;; The whole process environment, the alist R7RS get-environment-variables
;; answers, which Gambit provides. Contract: that alist. Degradation: none.
(define (sa-environment-pairs)
  (get-environment-variables))

;; (sa-os-release) -> string | #f
;; The OS's own version string (the product version on macOS, the kernel
;; release elsewhere), or #f. Contract: that string or #f. Degradation: #f,
;; which leaves os.version out of the system properties; the demo target does
;; not probe the OS.
(define (sa-os-release)
  #f)

;; (sa-gc-collect) -> void
;; A full collection hint (every generation) — what the Runtime.gc /
;; System.gc callers mean: weak references clear and guardians fire.
;; Contract: perform a full collection. Degradation: may no-op — callers
;; already guard the call and the JVM semantic is only a hint. Gambit's
;; collector runs on its own schedule; no-op.
;; sa-record-cas!: a record here is a vector with the type id in slot 0, so
;; field i is slot i+1; the swap runs under one mutex because a green thread
;; can be preempted between the read and the write.
(define sa-record-cas-mu (make-mutex))
(define (sa-record-cas! r i old new)
  (jwm-call sa-record-cas-mu
    (lambda ()
      (let ((k (+ i 1)))
        (if (eq? (vector-ref r k) old)
            (begin (vector-set! r k new) #t)
            #f)))))

;; sa-box-cas!: the same swap on a box, under the same mutex.
(define (sa-box-cas! b old new)
  (jwm-call sa-record-cas-mu
    (lambda ()
      (if (eq? (unbox b) old)
          (begin (set-box! b new) #t)
          #f))))

(define (sa-gc-collect)
  #f)

;; (sa-gc-max-generation) -> exact integer
;; The deepest collectable generation, for callers mapping JVM generations.
;; Contract: return the maximum generation argument sa-gc-collect accepts.
;; Degradation: a single-generation collector returns 0.
(define (sa-gc-max-generation)
  0)

;; (sa-bytes-allocated) -> exact integer
;; Live-heap bytes — the "used" reading under current-memory-bytes that
;; Runtime.freeMemory is built from. Contract: bytes currently allocated and
;; live. Degradation: an approximation is acceptable; callers only subtract it
;; from total to compute free memory. Gambit's ##bytes-allocated is used when
;; bound (gsi native); 0 otherwise.
(define (sa-bytes-allocated)
  (guard (e (#t 0))
    (##bytes-allocated)))

;; (sa-total-memory-bytes) -> exact integer
;; Total process heap bytes — what the collector has reserved from the OS
;; (the JVM's totalMemory; Runtime.freeMemory is the difference against
;; sa-bytes-allocated). Contract: total heap bytes. Degradation: an
;; approximation is fine — callers only display it or subtract
;; sa-bytes-allocated from it. A large constant is the documented fallback
;; (the JVM arm already maps an unbounded heap to Long/MAX_VALUE).
(define (sa-total-memory-bytes)
  9223372036854775807)

;; (sa-static-memory-bytes) -> exact integer
;; The boot image's share of sa-bytes-allocated, which the heap ceiling leaves
;; out. Contract: bytes the program's data can never use. Degradation: 0 --
;; Gambit installs no ceiling, and has no static generation to report.
(define (sa-static-memory-bytes)
  0)

;; (sa-max-memory-bytes) -> exact integer
;; Peak heap bytes since the last sa-reset-max-memory-bytes! -- the high-water
;; mark behind jolt.host/maximum-memory-bytes (not the JVM's maxMemory, which
;; is the heap ceiling). Contract: never below sa-total-memory-bytes.
;; Degradation: the current total -- Gambit keeps no high-water mark, so this
;; answers "now", which here is the same constant as the total.
(define (sa-max-memory-bytes)
  (sa-total-memory-bytes))

;; (sa-reset-max-memory-bytes!) -> void
;; Start the high-water mark over. Contract: right after it, sa-max-memory-bytes
;; answers the current total. Degradation: a no-op, which is exact here since
;; sa-max-memory-bytes already answers the current total.
(define (sa-reset-max-memory-bytes!)
  #f)

;; (sa-gc-install-after-collect! maintain observe) -> boolean
;; Permitted degradation: Gambit exposes no hook equivalent to Chez's
;; collect-request-handler, so answer #f and install nothing. The heap is then
;; unbounded and the nursery fixed, which is what every jolt before 0.8.5 did on
;; every target, and the caller reports maxMemory as unbounded rather than
;; promising a bound it cannot enforce.
(define (sa-gc-install-after-collect! maintain observe)
  #f)

;; (sa-gc-set-collect-guard! guard): no collection hook to run it from (above),
;; and Gambit's collector starts no threads of its own; nothing to do.
(define (sa-gc-set-collect-guard! guard) (void))

;; (sa-gc-add-cleanup-wakeup! wakeup): no collection hook to call it after
;; (above); nothing to do.
(define (sa-gc-add-cleanup-wakeup! wakeup) (void))

;; (sa-gc-install-stall-watch! seconds on-stall) -> boolean
;; Permitted degradation: Gambit's collector is not a rendezvous of active
;; threads that a foreign call can hold off, and it exposes no hook on the
;; wait; answer #f and install nothing. The diagnostic is then absent, which
;; is what every release before 0.8.9 did on every target.
(define (sa-gc-install-stall-watch! seconds on-stall)
  #f)

;; (sa-gc-install-after-rendezvous! thunk) -> boolean
;; (sa-current-stack-bytes) -> exact integer | #f
;; Permitted degradation: #f from both. Gambit's collector is not a rendezvous
;; every thread passes through, and its continuation frames are measured only by
;; walking them. The stack is then unbounded, as it was on every target before
;; the limit: a runaway recursion grows the heap until Gambit's own heap limit
;; (or the JS engine's) stops it. The policy (rt.ss jolt-install-stack-limit!)
;; is Chez's; the Gambit kernel (rt-core.ss) does not carry it.
(define (sa-gc-install-after-rendezvous! thunk)
  #f)
(define (sa-current-stack-bytes)
  #f)

;; (sa-thread-id-of t) -> fixnum | #f
;; Permitted degradation: #f — no per-thread number is readable from a
;; thread object here, so the fork wrapper records nothing for the child and
;; nothing consumes the record (no stall watch is installed on this host).
(define (sa-thread-id-of t)
  #f)

;; (sa-real-time-ms) -> exact integer
;; Wall-clock milliseconds, monotonic within a process — used for elapsed
;; deltas (build profiling) and unique temp-file stamps. Contract: an
;; exact-integer ms clock usable for both. Gambit's (real-time) returns a
;; monotonic elapsed-seconds FLONUM (millisecond precision); convert to an
;; exact ms count.
(define (sa-real-time-ms)
  (inexact->exact (floor (* (real-time) 1000))))

;; ---- R5: io remainder (mtime) + the last GC hook -----------------------------

;; (sa-file-mtime-ms path) -> exact integer
;; Epoch milliseconds of PATH's last modification. Contract: a per-file mtime
;; usable for newer-than comparisons (build freshness, AOT cache keys, the
;; gate-boot staleness predicate). Degradation: none — stat is universal on
;; real targets; do not fake. Gambit's file-info-modification-time returns a
;; time object (converted via the bound time->seconds) or seconds directly.
(define (sa-file-mtime-ms path)
  ;; Gambit spells it file-info-last-modification-time (returns a time object);
  ;; time->seconds gives fractional epoch seconds.
  (let ((t (time->seconds (file-info-last-modification-time (file-info path)))))
    (if (number? t)
        (inexact->exact (floor (* t 1000)))
        (inexact->exact (floor (* (time->seconds t) 1000))))))

;; (sa-gc-tight! limit) -> void
;; Permitted degradation: Gambit has no in-place collection mode, so this is
;; ignored.
(define (sa-gc-tight! limit) (if #f #f))

;; (sa-make-large-bytevector n) -> bytevector
;; Permitted degradation: an ordinary bytevector; Gambit has no immobile
;; allocation to ask for.
(define (sa-make-large-bytevector n) (make-bytevector n 0))
;; (sa-pin-for-owner! owner obj) / (sa-unpin-for-owner! owner) -> void
;; Permitted degradation: both no-op; Gambit cannot be asked not to move an
;; object, and does not load the arrays that ask.
(define (sa-pin-for-owner! owner obj) (if #f #f))
(define (sa-unpin-for-owner! owner) (if #f #f))

;; (sa-gc-reserve-ratio! r) -> void
;; Permitted degradation: Gambit sizes its own heap reserve, so this is ignored.
(define (sa-gc-reserve-ratio! r) (if #f #f))

;; (sa-gc-trip-bytes! n) -> void
;; Set the allocation threshold at which a trip collection triggers — the
;; dev-cache CLI's GC tuning knob. Contract: honor N as a collection-trip
;; hint. Degradation: may no-op — the call tunes a dev cache only; collection
;; still happens on its own schedule.
(define (sa-gc-trip-bytes! n)
  #f)

;; (sa-gc-trip-bytes) -> exact integer
;; The allocation threshold at which a trip collection triggers. Contract: the
;; threshold in bytes. Degradation: 0 -- Gambit exposes no such threshold, so
;; nothing is invisible by construction and a floor built on it is no floor.
(define (sa-gc-trip-bytes)
  0)

;; ---- R6: introspection tier (capability: introspect) -------------------------

;; sa-introspect-enabled? — dynamic parameter, FIXED #f on this target. The
;; degraded-backtrace gate flips it to #f on Chez to prove that throw surfaces
;; still carry type+message while every introspect entry point returns
;; empty/#f; the gambit target IS that mode, permanently.
(define sa-introspect-enabled?
  (sa-make-process-parameter #f "nothing sets it on this target"))

;; (sa-host-tag) -> string
;; The runtime's host tag. NAMING ONLY: release/fasl directory names, image
;; headers, telemetry strings, error text. No logic may branch on it — logic
;; branches use sa-os-family / sa-arch / sa-endian. Contract: an opaque,
;; per-build-stable host string.
(define (sa-host-tag)
  "gambit")

;; (sa-os-family) -> 'macos | 'windows | 'linux
;; The OS family every host OS branch derives. Contract: one of the three
;; symbols. Degradation: none — the sites have no safe assumed default; an
;; unrecognized host falls back to 'linux, matching the Chez adapter's
;; else-branches. The G1 demo runs no OS branches, so 'linux is documented as
;; the else-default, not probed.
(define (sa-os-family)
  'linux)

;; (sa-arch) -> 'x86-64 | 'arm64 | 'i386 | 'other
;; The machine architecture. Contract: the architecture symbol. Degradation:
;; 'other for an unrecognized host; callers treat it as unverified.
(define (sa-arch)
  'other)

;; (sa-ios-device?) -> boolean
;; Whether this process runs on an iOS device rather than a Mac. Contract: #t
;; only on a device. Degradation: #f, which is what this target answers.
(define (sa-ios-device?)
  #f)

;; (sa-machine-name) -> string | #f
;; The machine as the OS spells it (uname -m), for naming only. Contract: that
;; string or #f. Degradation: #f; the demo target does not probe the OS.
(define (sa-machine-name)
  #f)

;; (sa-endian) -> 'little | 'big | #f
;; Byte order of the host. Contract: the byte order. The gambit target's
;; double-to-raw-bits byte layout (hasheq.ss) assumes little-endian; both
;; supported platforms (arm64/x86-64 macOS and linux) are little-endian.
;; (sa-flonum->bits x) / (sa-bits->flonum b): binary64 pattern as an unsigned
;; 64-bit integer and back; the high-word pair is the upper 32 bits of it.
(define (sa-flonum->bits x) (##flonum->ieee754-64 x))
(define (sa-bits->flonum b) (##ieee754-64->flonum b))
(define (sa-flonum->s64 x)
  (let ((u (##flonum->ieee754-64 x)))
    (if (>= u 9223372036854775808) (- u 18446744073709551616) u)))
(define (sa-s64->flonum s)
  (##ieee754-64->flonum (if (< s 0) (+ s 18446744073709551616) s)))
(define (sa-flonum->f32-bits x) (##flonum->ieee754-32 x))
(define (sa-f32-bits->flonum b) (##ieee754-32->flonum b))
(define (sa-flonum-hi32 x) (quotient (##flonum->ieee754-64 x) 4294967296))
(define (sa-flonum-lo32 x) (remainder (##flonum->ieee754-64 x) 4294967296))
;; (sa-bignum-s64? x): whether a bignum lies in signed 64 bits, [-2^63, 2^63).
(define (sa-bignum-s64? x)
  (and (>= x -9223372036854775808) (<= x 9223372036854775807)))
(define (sa-hi32->flonum h) (##ieee754-64->flonum (* h 4294967296)))
;; (sa-record-rtd x): x's exact record type, the same object for every record of
;; it, or #f when x is no record. A record is #(type-id field ...) here
;; (prelude-shims.ss).
(define (sa-record-rtd x)
  (and (vector? x)
       (fx> (vector-length x) 0)
       (let ((id (vector-ref x 0)))
         (and (fixnum? id) (table-ref jolt-record-id-table id #f)))))
;; (sa-define-sourced-syntax name transformer): define-syntax. Gambit's frames
;; carry no return-point source a sampler reads, so there is nothing to carry.
(define-syntax sa-define-sourced-syntax
  (syntax-rules ()
    ((_ name transformer) (define-syntax name transformer))))

(define (sa-endian)
  'little)

;; (sa-stats) -> #(cpu-nanos real-nanos gc-count gc-cpu-nanos gc-real-nanos
;;                gc-bytes allocated-bytes)
;; One statistics snapshot as the seven exact-integer fields rt.ss reads into
;; the jolt.host telemetry vars (time fields pre-converted to nanos).
;; allocated-bytes is every byte allocated since the process started, freed or
;; not. Contract: the seven fields in this order. Degradation: a zero vector —
;; the OTel layer maps zeros to absent metrics.
(define (sa-stats)
  (vector 0 0 0 0 0 0 0))

;; (sa-continuation-frames k) -> list of frame inspectors | '()
;; The continuation's frames, innermost first. Contract: stepping a throw
;; continuation. Degradation: '() — the backtrace then renders from the
;; compile-time tables alone (jolt-backwalk) or reports no frames.
(define (sa-continuation-frames k)
  '())

;; (sa-procedure-info x) -> (name . ((free-name . value) ...)) | #f
;; A procedure's inspector name and live free-variable captures. Contract:
;; name + captured values. Degradation: #f — the image writer refuses the
;; closure ('image-no), the same verdict as today's no-inspector builds.
(define (sa-procedure-info x)
  #f)

;; (sa-procedure-code-name p) -> string | #f. Gambit names a procedure by its
;; define, not by a let binding, so a closure of an inner lambda answers #f;
;; the contract permits #f.
(define (sa-procedure-code-name p)
  (let ((n (##procedure-name p)))
    (and (symbol? n) (symbol->string n))))

;; ---- R7: ffi tier (capability: ffi) — entirely unsupported, all raise -------

;; (sa-ffi-raise who) -> never returns
;; The single raising helper the whole ffi tier lowers to. ALWAYS a
;; message-carrying condition — jolt surfaces the message through ex-message,
;; and a bare raise surfaces nil.
(define (sa-ffi-raise who)
  (error who "ffi is unsupported on the gambit target"))

;; (sa-foreign-procedure name args res) -> foreign procedure
;; SYNTAX: compile-time-typed foreign-procedure creation. Contract: build a
;; foreign procedure for a statically-known signature. Degradation: the gambit
;; target has no ffi tier — expands to a call of the raising helper, so any
;; attempt surfaces the documented jolt-level unsupported error.
(define-syntax sa-foreign-procedure
  (syntax-rules ()
    ((_ name args res) (sa-ffi-raise 'sa-foreign-procedure))
    ((_ conv name args res) (sa-ffi-raise 'sa-foreign-procedure))))

;; (sa-foreign-procedure-native-error error-convention conv name args res)
;; -> foreign procedure
;; SYNTAX: an atomic native-error-capturing foreign procedure. Degradation: the
;; gambit target has no ffi tier, so every shape raises the same documented
;; unsupported error as the rest of the tier.
(define-syntax sa-foreign-procedure-native-error
  (syntax-rules ()
    ((_ error-convention conv name args res)
     (sa-ffi-raise 'sa-foreign-procedure-native-error))))

;; The compiler emits this target wrapper so Chez can select errno versus
;; GetLastError at expansion time. Gambit has neither native FFI convention;
;; route it through the adapter capability so it degrades honestly.
(define-syntax jolt-ffi-native-error-procedure
  (syntax-rules ()
    ((_ conv name args res)
     (sa-foreign-procedure-native-error unsupported-native-error
                                        conv name args res))))

;; (sa-foreign-procedure-blocking name args res) -> foreign procedure
;; SYNTAX: like sa-foreign-procedure, but the call is __collect_safe. Contract:
;; mark the call so a blocking foreign invocation does not stop other threads'
;; GC. Degradation: no ffi tier on this target — raise, like the rest.
(define-syntax sa-foreign-procedure-blocking
  (syntax-rules ()
    ((_ name args res) (sa-ffi-raise 'sa-foreign-procedure-blocking))
    ((_ conv name args res) (sa-ffi-raise 'sa-foreign-procedure-blocking))))

;; (sa-foreign-callable proc args res) -> foreign callable
;; SYNTAX: compile-time-typed foreign-callable creation, mirroring
;; sa-foreign-procedure. Contract: build a foreign callable around a Scheme
;; procedure for a statically-known signature. Degradation: raise, like the rest.
(define-syntax sa-foreign-callable
  (syntax-rules ()
    ((_ proc args res) (sa-ffi-raise 'sa-foreign-callable))))

;; (sa-foreign-callable-collect-safe proc args res) -> foreign callable
;; SYNTAX: like sa-foreign-callable, but the callable entry uses the
;; __collect_safe convention. Degradation: raise, like the rest.
(define-syntax sa-foreign-callable-collect-safe
  (syntax-rules ()
    ((_ proc args res) (sa-ffi-raise 'sa-foreign-callable-collect-safe))))

;; (sa-foreign-procedure-runtime name args res blocking?) -> foreign procedure | #f
;; Construct a foreign procedure from a RUNTIME-known signature. Contract:
;; create a foreign procedure for a runtime signature. Degradation: raise —
;; callers only ask when sa-foreign-entry? has said yes, which never happens
;; on this target.
(define (sa-foreign-procedure-runtime name args res blocking?)
  (sa-ffi-raise 'sa-foreign-procedure-runtime))

;; (sa-foreign-alloc n) -> pointer
;; Allocate N raw bytes of foreign memory. Contract: malloc-style foreign
;; allocation. Degradation: raise — jolt.ffi surfaces that as a clean
;; jolt-level error.
(define (sa-foreign-alloc n)
  (sa-ffi-raise 'sa-foreign-alloc))

;; (sa-foreign-free p) -> void
;; Release foreign memory allocated by sa-foreign-alloc. Degradation: raise.
(define (sa-foreign-free p)
  (sa-ffi-raise 'sa-foreign-free))

;; (sa-foreign-ref type addr off) -> value
;; Typed read of one value at byte offset OFF of the foreign block at ADDR.
;; Degradation: raise.
(define (sa-foreign-ref type addr off)
  (sa-ffi-raise 'sa-foreign-ref))

;; (sa-foreign-set! type addr off v) -> void
;; Typed write of V at byte offset OFF of the foreign block at ADDR.
;; Degradation: raise.
(define (sa-foreign-set! type addr off v)
  (sa-ffi-raise 'sa-foreign-set!))

;; (sa-foreign-bytes-ref! addr bv n) -> void
;; (sa-foreign-bytes-set! addr bv n) -> void
;; The BULK octet moves: one block copy between foreign memory and a bytevector,
;; in place of N sa-foreign-ref!/-set! calls. The CONTRACT lets a target without
;; a block move implement them as a loop over its own foreign-ref/-set!, which
;; gives the constant back but stays correct; gambit has no ffi at all, so like
;; every other data-plane entry here they raise. They must still be BOUND — the
;; contract-name pass in gambitcheck.ss asserts every CONTRACT.txt name resolves,
;; and an unbound one is indistinguishable from a target that forgot to port it.
(define (sa-foreign-bytes-ref! addr bv n)
  (sa-ffi-raise 'sa-foreign-bytes-ref!))
(define (sa-foreign-bytes-set! addr bv n)
  (sa-ffi-raise 'sa-foreign-bytes-set!))
(define (sa-foreign-zero! addr n)
  (sa-ffi-raise 'sa-foreign-zero!))

;; (sa-foreign-sizeof type) -> exact integer
;; Size in bytes of a foreign type. Degradation: raise.
(define (sa-foreign-sizeof type)
  (sa-ffi-raise 'sa-foreign-sizeof))

;; (sa-lock-object x) -> void
;; Pin X against the collector while C holds a reference to it. Contract: keep
;; X address-stable and live. Degradation: the CONTRACT permits no-oping BOTH
;; sa-lock-object and sa-unlock-object on a non-moving collector; here the
;; ffi tier is entirely unsupported so no foreign reference can exist — a
;; consistent raise is the honest degradation (never one without the other).
(define (sa-lock-object x)
  (sa-ffi-raise 'sa-lock-object))

;; (sa-unlock-object x) -> void
;; Release a sa-lock-object pin. Degradation: raise, exactly alongside
;; sa-lock-object.
(define (sa-unlock-object x)
  (sa-ffi-raise 'sa-unlock-object))

;; (sa-load-shared-object name-or-#f) -> void
;; dlopen of the named shared object. Degradation: raise — and jolt.ffi/
;; load-library must surface that as a clean jolt-level error, not a VM abort.
(define (sa-load-shared-object name)
  (sa-ffi-raise 'sa-load-shared-object))

;; (sa-foreign-entry? name) -> boolean
;; Does the named C entry resolve. Contract: an existence probe for C symbols.
;; Degradation: the CONTRACT allows #f for anything unresolved, but the ffi
;; tier is entirely unsupported here — raise carries the unsupported story
;; through jolt.ffi's single load-library choke point.
(define (sa-foreign-entry? name)
  (sa-ffi-raise 'sa-foreign-entry?))

;; (sa-foreign-entry-address name) -> pointer
;; The address of the named C entry. Degradation: raise — callers only ask
;; for symbols they know exist, which never happens here.
(define (sa-foreign-entry-address name)
  (sa-ffi-raise 'sa-foreign-entry-address))

;; (sa-foreign-callable-entry-point co) -> pointer
;; A foreign-callable code object's C-visible entry-point address.
;; Degradation: raise.
(define (sa-foreign-callable-entry-point co)
  (sa-ffi-raise 'sa-foreign-callable-entry-point))

;; ---- R8: eval/compile/AOT (capabilities: native-compile, image) --------------

;; (sa-baked-global sym) -> value | #f
;; The top-level value of SYM, or #f when unbound. Callers probe optionally-
;; baked globals (jolt-baked-runtime-fingerprint, jolt-baked-version-early,
;; jolt-compile-eval-form) whose values are never #f, so #f is a safe absent
;; sentinel. Contract: reflect on the running top level by symbol. Degradation:
;; #f always — the gambit target has no baked-image globals; all three callers
;; tolerate absent (documented degradation).
(define (sa-baked-global sym)
  #f)

;; (sa-top-level-set! sym v) -> unspecified
;; Write the top-level binding of SYM. Degradation: raises — only a Chez
;; `jolt build` drops a linked def's setter, so nothing here calls it.
(define (sa-top-level-set! sym v)
  (error 'sa-top-level-set! "no setter-less linked defs on this target" sym))

;; (sa-expand-around! around) -> unspecified
;; Run every expansion in the process as (AROUND THUNK). Contract: AROUND sees
;; every expansion. Degradation: a no-op. The Chez target needs it because
;; interleaved expansions fault there (a fiber preempted partway through one,
;; or two threads at once); jolt's fibers do not preempt on this target.
(define (sa-expand-around! around)
  #f)

;; (sa-compile-file src so profile) -> void
;; Compile the Scheme source file SRC to the native object SO under PROFILE.
;; Contract: native compilation of SRC to SO. Degradation: raise a
;; message-carrying condition, never a bare raise — the AOT cache (loader.ss)
;; treats the raise as a cache disable and falls back to loading from source;
;; `jolt build` surfaces it as a jolt-level error whose message is the
;; condition's.
(define (sa-compile-file src so profile)
  (error 'sa-compile-file "native compilation is unsupported on the gambit target" src))

;; (sa-compile-settings) -> alist
;; The compiler's current settings as sa-compile-file's profile keys. Gambit
;; compiles nothing natively at run time: '() (the documented degradation).
(define (sa-compile-settings) '())
;; (sa-call-with-compile-settings settings thunk): nothing to set, so (thunk).
(define (sa-call-with-compile-settings settings thunk) (thunk))

;; (sa-make-boot-file out base-boots) -> void
;; Assemble the boot file OUT from the base boot files BASE-BOOTS. Contract:
;; write a boot file the target's runtime can boot from. Degradation: raise —
;; same story as sa-compile-file.
(define (sa-make-boot-file out base-boots)
  (error 'sa-make-boot-file "native compilation is unsupported on the gambit target" out))

;; (sa-fasl-write obj port [externals-pred]) -> void
;; Serialize OBJ to PORT. Contract: serialize a value graph to a byte image.
;; Degradation: raise — jolt.image's dump surfaces as a clean jolt-level
;; unsupported error carrying the condition's message; the raise must be
;; message-carrying, never a bare raise.
(define (sa-fasl-write obj port . rest)
  (error 'sa-fasl-write "fasl serialization is unsupported on the gambit target"))

;; (sa-fasl-read port [who exts]) -> value
;; Deserialize the next object from PORT. Contract: read back what
;; sa-fasl-write wrote. Degradation: raise — same story as sa-fasl-write.
(define (sa-fasl-read port . rest)
  (error 'sa-fasl-read "fasl serialization is unsupported on the gambit target"))

;; ---- execution-count profiling (capability: profile) -----------------------
;; Gambit's compiler has no per-expression counters to read back, so this tier
;; takes the contract's degradation throughout: jolt.profile reports profiling
;; as unsupported and every reading is empty.
(define (sa-profile-instrument! on?) (not on?))
(define (sa-profile-instrumenting?) #f)
(define (sa-profile-compile thunk) (thunk))
(define (sa-profile-counts) '())
(define (sa-profile-release!) '())
;; no block counters, so no build here can be profile-guided
(define (sa-block-profile-dump! path tag) 0)
(define (sa-block-profile-tag path) (error 'sa-block-profile-tag "no block profiles on this target" path))
(define (sa-block-profile-load-unit! paths src) #f)
(define (sa-profile-clear!) (if #f #f))

;; ---- stack sampling (capability: sample) ------------------------------------
;; No engine timer per thread to drive a sampler from, so this tier degrades:
;; jolt.profile reports sampling as unsupported.
(define (sa-stack-walk k cap proc) #f)
(define (sa-continuation-frame-names) (quote ()))
;; Gambit's collector is its own: no deferral, no cap
(define (sa-call-deferring-collections budget thunk) (thunk))
(define (sa-gc-defer-cap! bytes) (if #f #f))
(define (sa-frame-source-pair frame) #f)
(define (sa-frame-inspector frame) #f)
(define (sa-code-name code) #f)
(define (sa-procedure-code p) #f)
(define (sa-thread-cpu-nanos) 0)
;; The shared lazy-bridge.ss fork wrapper asks the Chez tick scheduler whether a
;; new thread should join the sampler (host/chez/ticks.ss). Never, here.
(define jolt-tick-sampling? #f)
(define (jolt-tick-join-sampling!) (if #f #f))
(define (jolt-tick-watch!) (if #f #f))


;; ---- continuations tier (capability: continuations) -------------------------

;; (sa-call-with-escape-continuation proc) -> value
;; The one-shot ESCAPE continuation jolt.continuations is built on. Gambit's
;; usable primitive is call/cc (the same R0(e) finding the fiber scheduler
;; below rests on: ##continuation-capture/##continuation-graft SIGBUS gsi on
;; same-stack re-entry), and call/cc is MULTI-SHOT — so the one-shot half of
;; the contract is this adapter's job, not something the primitive gives.
;;
;; The spent flag is what supplies it. Chez's call/1cc refuses a second
;; invocation and refuses one after the capturing call returned; both refusals
;; are reproduced here, because without them a re-invocation would graft
;; control back into a frame that already finished and silently re-run the
;; caller's half-completed expression — the exact trap the fiber scheduler
;; below avoids by construction rather than by checking.
;;
;; The flag is set on the normal return as well as on the escape: after PROC
;; answers, this capture is no longer live, and a saved k invoked later must
;; raise rather than re-enter. The layer above (host/chez/continuations.ss)
;; adds the thread/fiber ownership rule and the jolt-level error; a target owes
;; only the one-shot primitive.
(define (sa-call-with-escape-continuation proc)
  (call/cc
   (lambda (k)
     (let ((spent #f))
       (let ((v (proc (lambda (val)
                        (if spent
                            (error 'sa-call-with-escape-continuation
                                   "escape continuation is spent")
                            (begin (set! spent #t) (k val)))))))
         (set! spent #t)
         v)))))

;; ---- fibers R1: coroutines tier (capability: coroutines) --------------------
;; Stackful green threads sharing one OS thread, per CONTRACT.txt's coroutines
;; tier. R0(e) pinned the primitive: ##continuation-capture/##continuation-graft
;; SIGBUS gsi on same-stack re-entry; call/cc is the usable primitive (the
;; switch is ~10x the Chez cost interpreted, and there is no transparent IO
;; parking on this target, so `go` stays on OS threads — the plan's documented
;; degradation). The scheduler mirrors host/chez/fibers.ss: each park captures
;; a FRESH continuation and the scheduler invokes each continuation exactly
;; once, so call/cc's multi-shot-ness is never exercised (the plan's one-shot
;; discipline — a resumed fiber must never re-enter the caller's half-finished
;; expression). The current fiber rides a plain global here — the virtual
;; register is a Chez perf choice (R0(c): 2ns vs 33ns thread-parameter write),
;; not a contract shape.

(define-record-type jolt-fiber
  (fields (mutable state)
          thunk
          (mutable k)
          (mutable result)
          (mutable error)
          (mutable next)
          (mutable slice))
  (nongenerative jolt-fiber-v1))

(define jolt-fiber-q-head #f)
(define jolt-fiber-q-tail #f)
(define jolt-sched-k #f)
(define jolt-gambit-current-fiber #f)

(define (jolt-current-fiber) jolt-gambit-current-fiber)

(define (jolt-fiber-enqueue! f)
  (if jolt-fiber-q-tail
      (begin (jolt-fiber-next-set! jolt-fiber-q-tail f)
             (set! jolt-fiber-q-tail f))
      (begin (set! jolt-fiber-q-head f)
             (set! jolt-fiber-q-tail f))))

(define (jolt-fiber-dequeue!)
  (let ((f jolt-fiber-q-head))
    (if f
        (begin
          (set! jolt-fiber-q-head (jolt-fiber-next f))
          (if (not jolt-fiber-q-head) (set! jolt-fiber-q-tail #f))
          (jolt-fiber-next-set! f #f)
          f)
        #f)))

(define (jolt-fiber-to-scheduler! f)
  (set! jolt-gambit-current-fiber #f)
  (call/cc
    (lambda (k)
      (jolt-fiber-k-set! f k)
      (jolt-sched-k))))

(define (sa-fiber-yield)
  (let ((f (jolt-current-fiber)))
    (if f
        (begin (jolt-fiber-state-set! f 'ready)
               (jolt-fiber-enqueue! f)
               (jolt-fiber-to-scheduler! f))
        (error 'sa-fiber-yield "yield called outside a fiber"))))

(define (jolt-fiber-park!)
  (let ((f (jolt-current-fiber)))
    (if f
        (begin (jolt-fiber-state-set! f 'parked)
               (jolt-fiber-to-scheduler! f))
        (error 'jolt-fiber-park! "park called outside a fiber"))))

(define (sa-fiber-resume f)
  (if (eq? (jolt-fiber-state f) 'parked)
      (begin (jolt-fiber-state-set! f 'ready)
             (jolt-fiber-enqueue! f))
      #f))

(define (sa-fiber-spawn thunk)
  (let ((f (make-jolt-fiber 'ready thunk #f #f #f #f #f)))
    (jolt-fiber-enqueue! f)
    f))

(define (jolt-fiber-run f)
  (set! jolt-gambit-current-fiber f)
  (call/cc
    (lambda (k)
      (set! jolt-sched-k k)
      (jolt-fiber-resume* f))))

(define (jolt-fiber-resume* f)
  (case (jolt-fiber-state f)
    ((ready)
     (if (jolt-fiber-k f)
         ((jolt-fiber-k f))
         (begin
           (jolt-fiber-state-set! f 'running)
           (let ((r (guard (e (#t (jolt-fiber-dead! f e)))
                      ((jolt-fiber-thunk f)))))
             (jolt-fiber-done! f r)))))
    (else (error 'jolt-fiber-run "fiber in unexpected state"
                 (jolt-fiber-state f)))))

(define (jolt-fiber-done! f r)
  (jolt-fiber-state-set! f 'done)
  (jolt-fiber-result-set! f r)
  (jolt-fiber-k-set! f #f)
  (set! jolt-gambit-current-fiber #f)
  (jolt-sched-k))

(define (jolt-fiber-dead! f e)
  (jolt-fiber-state-set! f 'dead)
  (jolt-fiber-error-set! f e)
  (jolt-fiber-k-set! f #f)
  (set! jolt-gambit-current-fiber #f)
  (jolt-sched-k))

(define (sa-fiber-run-all)
  (let loop ()
    (let ((f (jolt-fiber-dequeue!)))
      (if f
          (begin (jolt-fiber-run f) (loop))
          #f))))

;; ---- terminal tier (capability: terminal) -----------------------------------
;; No terminal on this target, the contract's permitted degradation: the
;; terminal is never claimed, and the REPL reads lines as it does from a pipe.
;; (sa-make-output-port name put! put-some! flush! clear! close!) -> #f: no
;; handler-backed ports here, so the process streams stay Gambit's own.
(define (sa-make-output-port . _) #f)
(define (sa-term-open) #f)
(define (sa-term-closed . _) (error "sa-term: no terminal on this target"))
(define sa-term-raw! sa-term-closed)
(define sa-term-cooked! sa-term-closed)
(define sa-term-read-char sa-term-closed)
(define sa-term-size sa-term-closed)
(define sa-term-write-char sa-term-closed)
(define sa-term-char-width sa-term-closed)
(define sa-term-flush sa-term-closed)
(define sa-term-move! sa-term-closed)
(define sa-term-clear! sa-term-closed)
(define sa-term-cr! sa-term-closed)
(define sa-term-lf! sa-term-closed)
(define sa-term-bell! sa-term-closed)
(define sa-term-pause! sa-term-closed)
(define sa-term-color! sa-term-closed)

;; --- capability-unchecked ---------------------------------------------------
;; The unchecked fixnum / vector primitives (CONTRACT.txt): this target expands
;; them to the checked primitives — the permitted degradation.
;; (sa-with-spin-lock b e): Gambit's threads are green threads on one OS thread,
;; so the box's lock word is claimed through sa-box-cas! (itself under a mutex);
;; a holder preempted mid-section resumes when the waiter's quantum ends.
;; As on Chez, e must not raise: nothing releases the word on a non-local exit.
(define-syntax sa-with-spin-lock
  (syntax-rules ()
    ((_ b e)
     (let retry ()
       (if (sa-box-cas! b #f #t)
           (let ((r e)) (set-box! b #f) r)
           (begin (thread-yield!) (retry)))))))
(define-syntax sa-ufx+ (syntax-rules () ((_ a b) (fx+ a b))))
(define-syntax sa-ufx- (syntax-rules () ((_ a b) (fx- a b))))
(define-syntax sa-ufx<? (syntax-rules () ((_ a b) (fx<? a b))))
(define-syntax sa-ufx>=? (syntax-rules () ((_ a b) (fx>=? a b))))
(define-syntax sa-ufx=? (syntax-rules () ((_ a b) (fx=? a b))))
(define-syntax sa-ufxand (syntax-rules () ((_ a b) (fxand a b))))
(define-syntax sa-ufxxor (syntax-rules () ((_ a b) (fxxor a b))))
(define-syntax sa-ufx* (syntax-rules () ((_ a b) (fx* a b))))
(define-syntax sa-ufxior (syntax-rules () ((_ a b) (fxior a b))))
(define-syntax sa-ufxsra (syntax-rules () ((_ a b) (fxsra a b))))
(define-syntax sa-ufxsll (syntax-rules () ((_ a b) (fxsll a b))))
(define-syntax sa-uvector-ref (syntax-rules () ((_ v i) (vector-ref v i))))
(define-syntax sa-uvector-set! (syntax-rules () ((_ v i x) (vector-set! v i x))))
(define-syntax sa-ustring-ref (syntax-rules () ((_ s i) (string-ref s i))))
(define-syntax sa-ustring-set! (syntax-rules () ((_ s i c) (string-set! s i c))))
;; The flonum family. Gambit binds no flvector and no R6RS bytevector-ieee
;; accessors: its flonum vector is the f64vector, a bytevector is a u8vector,
;; and an IEEE pattern converts through ##flonum->ieee754-32/64 and back. So
;; these are the checked equivalents built from those, in native byte order
;; (sa-endian: little on every supported platform). Nothing on this target
;; calls them yet (typed arrays and the ffi tier are Chez-only); they keep the
;; contract whole for the day something does.
(define (sa-g-bv-uint bv at width)
  (let loop ((k (- width 1)) (acc 0))
    (if (< k 0) acc (loop (- k 1) (+ (* acc 256) (u8vector-ref bv (+ at k)))))))
(define (sa-g-bv-uint-set! bv at width n)
  (let loop ((k 0) (n n))
    (when (< k width)
      (u8vector-set! bv (+ at k) (bitwise-and n 255))
      (loop (+ k 1) (arithmetic-shift n -8)))))
(define-syntax sa-uflvector-ref (syntax-rules () ((_ v i) (f64vector-ref v i))))
(define-syntax sa-uflvector-set! (syntax-rules () ((_ v i x) (f64vector-set! v i x))))
(define-syntax sa-ubytevector-ieee-single-native-ref
  (syntax-rules () ((_ bv at) (##ieee754-32->flonum (sa-g-bv-uint bv at 4)))))
(define-syntax sa-ubytevector-ieee-single-native-set!
  (syntax-rules () ((_ bv at x) (sa-g-bv-uint-set! bv at 4 (##flonum->ieee754-32 x)))))
(define-syntax sa-ubytevector-ieee-double-native-ref
  (syntax-rules () ((_ bv at) (##ieee754-64->flonum (sa-g-bv-uint bv at 8)))))
(define-syntax sa-ubytevector-ieee-double-native-set!
  (syntax-rules () ((_ bv at x) (sa-g-bv-uint-set! bv at 8 (##flonum->ieee754-64 x)))))
(define (sa-g-bv-uint-ord bv at width ord)
  (if (eq? ord 'big)
      (let loop ((k 0) (acc 0))
        (if (= k width) acc (loop (+ k 1) (+ (* acc 256) (u8vector-ref bv (+ at k))))))
      (let loop ((k (- width 1)) (acc 0))
        (if (< k 0) acc (loop (- k 1) (+ (* acc 256) (u8vector-ref bv (+ at k))))))))
(define (sa-g-bv-uint-ord-set! bv at width ord n)
  (if (eq? ord 'big)
      (let loop ((k (- width 1)) (n n))
        (when (>= k 0)
          (u8vector-set! bv (+ at k) (bitwise-and n 255))
          (loop (- k 1) (arithmetic-shift n -8))))
      (let loop ((k 0) (n n))
        (when (< k width)
          (u8vector-set! bv (+ at k) (bitwise-and n 255))
          (loop (+ k 1) (arithmetic-shift n -8))))))
(define-syntax sa-ubytevector-u16-ref
  (syntax-rules () ((_ bv at ord) (sa-g-bv-uint-ord bv at 2 ord))))
(define-syntax sa-ubytevector-s16-ref
  (syntax-rules ()
    ((_ bv at ord)
     (let ((u (sa-g-bv-uint-ord bv at 2 ord)))
       (if (< u 32768) u (- u 65536))))))
(define-syntax sa-ubytevector-u16-set!
  (syntax-rules () ((_ bv at v ord) (sa-g-bv-uint-ord-set! bv at 2 ord v))))
(define-syntax sa-ubytevector-u32-ref
  (syntax-rules () ((_ bv at ord) (sa-g-bv-uint-ord bv at 4 ord))))
(define-syntax sa-ubytevector-s32-ref
  (syntax-rules ()
    ((_ bv at ord)
     (let ((u (sa-g-bv-uint-ord bv at 4 ord)))
       (if (< u 2147483648) u (- u 4294967296))))))
(define-syntax sa-ubytevector-u32-set!
  (syntax-rules () ((_ bv at v ord) (sa-g-bv-uint-ord-set! bv at 4 ord v))))
(define-syntax sa-ubytevector-u64-ref
  (syntax-rules () ((_ bv at ord) (sa-g-bv-uint-ord bv at 8 ord))))
(define-syntax sa-ubytevector-s64-ref
  (syntax-rules ()
    ((_ bv at ord)
     (let ((u (sa-g-bv-uint-ord bv at 8 ord)))
       (if (< u 9223372036854775808) u (- u 18446744073709551616))))))
(define-syntax sa-ubytevector-u64-set!
  (syntax-rules () ((_ bv at v ord) (sa-g-bv-uint-ord-set! bv at 8 ord v))))
(define-syntax sa-ubytevector-s64-set!
  (syntax-rules () ((_ bv at v ord) (sa-g-bv-uint-ord-set! bv at 8 ord v))))
(define-syntax sa-ubytevector-ieee-single-ref
  (syntax-rules () ((_ bv at ord) (##ieee754-32->flonum (sa-g-bv-uint-ord bv at 4 ord)))))
(define-syntax sa-ubytevector-ieee-single-set!
  (syntax-rules () ((_ bv at x ord) (sa-g-bv-uint-ord-set! bv at 4 ord (##flonum->ieee754-32 x)))))
(define-syntax sa-ubytevector-ieee-double-ref
  (syntax-rules () ((_ bv at ord) (##ieee754-64->flonum (sa-g-bv-uint-ord bv at 8 ord)))))
(define-syntax sa-ubytevector-ieee-double-set!
  (syntax-rules () ((_ bv at x ord) (sa-g-bv-uint-ord-set! bv at 8 ord (##flonum->ieee754-64 x)))))
;; gambit's vector-copy! / string-copy! have the R7RS shape already
(define (sa-vector-copy-range! to at from start end)
  (vector-copy! to at from start end))
(define (sa-string-copy-range! to at from start end)
  (string-copy! to at from start end))
(define (sa-bytevector-copy-range! to at from start end)
  (bytevector-copy! to at from start end))
(define (sa-vector-copy v) (subvector v 0 (vector-length v)))
(define (sa-subvector v start end) (subvector v start end))
(define sa-vector-append vector-append)
