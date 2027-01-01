;; source-registry.ss — map emitted procedures back to Clojure source for native
;; stack traces, and render an uncaught throwable.
;;
;; A direct-linked def compiles to (define jv$ns/name <fn>); the back end also
;; emits (jolt-register-source! "jv$ns/name" ns name file line) once per such def
;; — at definition time, so there is zero per-call cost. On an uncaught error we
;; walk Chez's native continuation frames, read each frame's procedure name, and
;; look it up here to print a Clojure backtrace.
;;
;; CAVEATS. Names map only for stable Chez procedure names — direct-link / AOT
;; closed-world builds. The open-world -e/repl/run path stores fns in var cells
;; as anonymous lambdas, so its frames don't map (the trace falls back to the
;; top-level location compile-eval.ss tracks). Pervasive tail-call optimization
;; also erases tail-called frames, so even a mapped trace shows only the non-tail
;; spine — the immediate error site is often a tail call and won't appear.

;; Keyed by the procedure name Chez actually reports for a frame — the SHORT
;; munged fn name (the letrec self-binding emit-fn uses), e.g. "deepest", not the
;; jv$ns/name global. Two vars in different namespaces can share a short name; an
;; 'ambiguous marker then keeps the frame name in the trace but drops the
;; (now-uncertain) ns/file:line, so a trace is never misattributed.
(define source-registry (make-hashtable string-hash string=?))

;; The whole cond is ONE critical section. This runs at load, emitted by the back
;; end once per def, and namespaces now load in parallel — so two threads
;; registering the same procname under different namespaces both read #f, both
;; write their own vector, and neither writes 'ambiguous. The trace then names one
;; of them with confidence, which is exactly the misattribution the marker exists
;; to prevent (400 contended pairs missed it 3 times). Reads stay unlocked: this is
;; a strong hashtable and every read of it is single-key.
(define source-registry-mu (make-mutex))
;; The same records, keyed "ns/name" instead of by emitted procedure name. A
;; spliced call site names its callee by fqn (the trace marker carries it) and has
;; no procedure of its own to look up, so this is the index that answers it. Fed
;; from the same registration, under the same lock; unlike the procname table it
;; cannot go 'ambiguous, because a fqn identifies exactly one var.
(define source-registry-by-fqn (make-hashtable string-hash string=?))
(define (srcreg-record-for-fqn fqn)
  (and (string? fqn) (hashtable-ref source-registry-by-fqn fqn #f)))
(define (jolt-register-source! procname ns nm file line0)
  ;; converters.ss: a unit's line may be relative
  (srcreg-register-record! procname (vector ns nm file (jolt-unit-line line0)))
  jolt-nil)
(define (srcreg-register-record! procname rec)
  (jolt-with-mutex source-registry-mu
    (let ((ns (vector-ref rec 0)) (nm (vector-ref rec 1))
          (existing (hashtable-ref source-registry procname #f)))
      (hashtable-set! source-registry-by-fqn (string-append ns "/" nm) rec)
      (cond
        ((not existing) (hashtable-set! source-registry procname rec))
        ((and (vector? existing)
              (or (not (equal? (vector-ref existing 0) ns))
                  (not (equal? (vector-ref existing 1) nm))))
         (hashtable-set! source-registry procname 'ambiguous))))))
;; The file the defs of namespace NS were read from, when all of them name one: that of
;; a fn in NS which registered none of its own. Worked out for every namespace at once,
;; when a trace asks, and kept until another def registers.
(define srcreg-ns-files (cons -1 #f))    ; (count of records . ns -> file, or #f)
(define (srcreg-ns-file ns)
  (let ((memo srcreg-ns-files)
        (n (hashtable-size source-registry-by-fqn)))
    (if (fx=? n (car memo))
        (hashtable-ref (cdr memo) ns #f)
        (let ((t (make-hashtable string-hash string=?)))
          (vector-for-each
            (lambda (r)
              (let ((file (vector-ref r 2)))
                (when (string? file)
                  (let ((seen (hashtable-ref t (vector-ref r 0) file)))
                    (hashtable-set! t (vector-ref r 0) (and (equal? seen file) file))))))
            (let-values (((ks recs) (jolt-with-mutex source-registry-mu
                                      (hashtable-entries source-registry-by-fqn))))
              recs))
          (set! srcreg-ns-files (cons n t))
          (hashtable-ref t ns #f)))))
(def-var! "jolt.host" "register-source!" jolt-register-source!)

;; The continuation to walk for an uncaught value: the one jolt-throw captured for
;; THIS value (identity-tagged via jolt-throw-cont, so a stale entry from an
;; earlier caught throw is never reused), else a host condition's own
;; &continuation, else #f. raw may arrive as the &jolt-throw condition wrapping
;; the value (the built-binary launcher hands jolt-report-throwable the guard's
;; raw value) or already unwrapped (the cli unwraps first); unwrap here so the
;; identity match holds either way.
(define (jolt-error-continuation raw)
  (let* ((v (jolt-unwrap-throw raw))
         (tc (jolt-throw-cont)))
    (cond
      ((and (pair? tc) (eq? (car tc) v)) (cdr tc))
      ((and (condition? v) (continuation-condition? v)) (jolt-condition-frames v))
      ;; a host fault the catch boundary turned into a throwable: the raise-time
      ;; continuation is on the condition it came from (java/host-faults.ss)
      ((jolt-fault-condition-of v)
       => (lambda (c) (and (continuation-condition? c) (jolt-condition-frames c))))
      (else #f))))

;; Is NM the label of a fn literal, jfn$<ns>/... (fnsrc.clj fnsrc-name)?
(define (srcreg-literal? nm)
  (and (string? nm) (fx>? (string-length nm) 4) (string=? (substring nm 0 4) "jfn$")))
;; The namespace a literal's label names; its parts are munge-chars output.
(define (srcreg-literal-ns nm)
  (let find ((i 4))
    (if (or (fx=? i (string-length nm)) (char=? (string-ref nm i) #\/))
        (let ((ns (substring nm 4 i))) (or (jolt-debug-demunge ns) ns))
        (find (fx+ i 1)))))
;; The file a literal in the code of NS was read from, or #f. DEF-FILE is that of the def
;; it is in, #f outside one. A copy the inline pass made is of the namespace its source
;; was written in, which its registration names. Positions with no file are those of a
;; form evaluated with none.
(define (srcreg-literal-file nm ns def-file)
  (let ((pos (fn-pos-lookup nm)) (reg (fn-form-ref nm)))
    (cond ((and reg (not (equal? (vector-ref reg 1) ns))) (srcreg-ns-file (vector-ref reg 1)))
          ((string? def-file) def-file)
          (pos (and (string? (car pos)) (car pos)))
          (else (srcreg-ns-file ns)))))

;; An anonymous fn inside a def is emitted as jfn$<ns>/<def>$<n>: (ns def n) when
;; nm is one and the def is registered, else #f. The JVM names the same fn
;; ns$def$fn__n, which is what a StackTraceElement reports for it.
(define (srcreg-jfn-parts nm)
  (and (srcreg-literal? nm)
       (let* ((body (substring nm 4 (string-length nm)))
              (n (string-length body))
              (dollar (let loop ((i (fx- n 1)))
                        (cond ((fx<? i 0) #f)
                              ((char=? (string-ref body i) #\$) i)
                              (else (loop (fx- i 1))))))
              (fqn (if dollar (substring body 0 dollar) body))
              (rec (srcreg-record-for-fqn fqn)))
         (and (vector? rec)
              (list (vector-ref rec 0) (vector-ref rec 1)
                    (if dollar (substring body (fx+ dollar 1) n) "0"))))))

;; A fn literal no def covers (one made at top level, a defmethod's body) is
;; jfn$<ns>/$<n>. It has no registered source, but the literal is registered
;; with the class it compiles into: (ns class file) for one, else #f.
(define (srcreg-top-literal nm)
  (let ((cls (and (srcreg-literal? nm) (fn-literal-class-of-name nm))))
    (and cls
         (let ((ns (srcreg-literal-ns nm)))
           (list ns cls (srcreg-literal-file nm ns #f))))))

;; The record of a type's method, a literal no def covers: ns/Type.method, as
;; jolt.debug and jolt.profile name one, or ns/def/reify.method, at the line its source
;; starts on, with the class and method the reference names its frame by in a fifth
;; slot. #f for any other fn.
(define (srcreg-method-record nm)
  (let ((m (and (srcreg-literal? nm) (fn-literal-method nm))))
    (and m
         (let ((ns (srcreg-literal-ns nm)) (pos (fn-pos-lookup nm)))
           (vector ns
                   (string-append (srcreg-class-display (car m) ns) "." (cdr m))
                   (or (srcreg-literal-file nm ns #f) jolt-nil)
                   (fn-pos-first-line pos)
                   m)))))
;; A generated class CLS as a name in namespace NS: a type's own name, or the classes a
;; reify sits in and "reify", without the number that tells it from its neighbours.
(define (srcreg-class-display cls ns)
  (let* ((pre (string-length (class-munge-name ns)))
         (n (string-length cls))
         (from (if (and (fx<? pre n) (string=? (substring cls 0 pre) (class-munge-name ns))
                        (memv (string-ref cls pre) '(#\. #\$)))
                   (fx+ pre 1)
                   0))
         (to (let back ((i n))
               (cond ((and (fx>? i from) (char<=? #\0 (string-ref cls (fx- i 1)) #\9)) (back (fx- i 1)))
                     ((and (fx<? i n) (fx>? i (fx+ from 2))
                           (string=? (substring cls (fx- i 2) i) "__"))
                      (fx- i 2))
                     (else n))))
         (type (let find ((i from))
                 (cond ((or (fx=? i to) (char=? (string-ref cls i) #\$)) i)
                       (else (find (fx+ i 1)))))))
    (if (char=? (string-ref cls (fxmax 0 (fx- from 1))) #\.)
        ;; a type's name is spelled as written, the classes in it are munged
        (string-append (substring cls from type) (compiler-demunge (substring cls type to)))
        (compiler-demunge (substring cls from to)))))

;; A frame inspector's procedure name as a string, or #f for a non-frame / unnamed.
(define (srcreg-frame-name io)
  (and (guard (e (#t #f)) (eq? (io 'type) 'continuation))
       (let ((code (guard (e (#t #f)) (io 'code))))
         (and code
              (let ((nm (guard (e (#t #f)) (code 'name))))
                (cond ((string? nm) nm)
                      ((symbol? nm) (symbol->string nm))
                      (else #f)))))))

;; The code object of the continuation frame io, or #f.
(define (srcreg-frame-code io)
  (guard (e (#t #f))
    (let ((code (io 'code)))
      (and code (code 'value)))))

;; Frame names that are pure Chez / jolt-runtime plumbing — the eval boundary,
;; the var-cell trampoline, continuation/winder internals. They carry no Clojure
;; meaning, so an unmapped frame with one of these names is dropped from the trace
;; (a MAPPED frame is always kept — a jolt fn that happens to share the name still
;; resolves to its source). Any name Chez prefixes with `$` (system) or that jolt
;; prefixes with `jolt-` (host runtime) is plumbing too.
(define srcreg-plumbing-names
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (s) (hashtable-set! h s #t))
              '("dynamic-wind" "winder-dummy" "ksrc" "invoke" "apply"
                "call-with-values" "call/cc" "call-with-current-continuation"
                "raise" "raise-continuable" "with-exception-handler" "guard"
                "eval" "compile" "interpret" "expand" "read" "load"
                ;; Scheme's; clojure.core's map runs as map-seq
                "map" "for-each"
                ;; host dispatch/coercion helpers (not `jolt-` prefixed) that carry
                ;; no Clojure meaning in a trace
                "record-method-dispatch" "protocol-resolve" "devirt-resolve"
                "list->cseq" "host-static-call" "host-call"
                ;; the CLI's own entry frames: every trace ended with these, and
                ;; they say only that jolt was started, which the reader knows.
                ;; run-script! is the one that loads a FILE (a script, a `run
                ;; FILE`, an alias's :main-opts), so it sits directly under the
                ;; program's own frames on every script trace.
                "cmd-run" "run-script!" "load-jolt-file*" "jolt-cli-run"
                "run-command" "apply-project!" "load-data-readers!"
                ;; the namespace cache's, between a namespace and its requirer
                "aot-compile-namespace" "aot-safe-load-or-recompile"
                "aot-load-compiled" "aot-replay-forms"
                "ns-require+use" "do-load-binary"))
    h))
;; The `jolt-` prefix rule is also what BOUNDS A FIBER BACKTRACE, which is not
;; obvious from here. A throw inside a go body has the whole scheduler below it
;; on the continuation — jolt-fiber-run, jolt-fiber-drain!, jolt-fiber-resume*,
;; jolt-fiber-carrier-loop — and every one of those is filtered by that prefix,
;; so the rendered trace ends at the user's own frames with nothing after them.
;; Swish needs an explicit boundary marker for this (erlang.ss limit-stack,
;; a recognisable frame walk-stack stops at); jolt gets it from the naming
;; convention instead, and more generally, since the rule covers any host frame
;; rather than one planted spot.
;;
;; So this is load-bearing beyond tidiness: narrowing the prefix rule, or letting
;; a scheduler procedure be named without the prefix, puts carrier internals back
;; into every go-block trace.
;;
;; The reader's own procedures (reader.ss: rdr-, txr- for a stream, jsq- for a syntax
;; quote) are plumbing by the same kind of rule, and run-traceeval.ss checks that each has
;; such a name. A read error used to print ten of them — rdr-read-form,
;; rdr-read-seq, rdr-read-form … — above the one line that said what was wrong;
;; they name the parser's shape, never anything in the program being read. A
;; list of them went stale the first time a raise moved out of tail position in
;; a helper nobody had listed. The loader's (loader.ss, ldr-) are the same.
(define (srcreg-plumbing-name? nm)
  (let ((named? (lambda (prefix)
                  (let ((n (string-length prefix)))
                    (and (fx>=? (string-length nm) n) (string=? (substring nm 0 n) prefix))))))
    (or (hashtable-ref srcreg-plumbing-names nm #f)
        (named? "$") (named? "jolt-") (named? "rdr-") (named? "txr-") (named? "jsq-") (named? "ldr-"))))

;; An inspector message that may return ZERO values (e.g. 'source-path when a
;; frame carries no source) — read it as one value or #f. `guard` alone cannot
;; catch a zero-value return, so the read goes through call-with-values with a
;; null-tolerant collector.
(define (srcreg-inspect-get io msg)
  (call-with-values (lambda () (guard (e (#t (values 'srcreg-inspect-err))) (io msg)))
    (lambda args (if (or (null? args) (eq? (car args) 'srcreg-inspect-err)) #f (car args)))))

;; A frame's source as (source-name . byte-offset), or #f. Read from the
;; inspector's 'source-object (which carries the sfd and the bfp/efp range)
;; rather than 'source-path: the latter reports only the path string for
;; eval'd code, while the source object always carries the positions.
(define (srcreg-frame-source-pair io)
  (guard (e (#t #f))
    (let ((so (srcreg-inspect-get io 'source-object)))
      (and so
           (let ((path (source-file-descriptor-path (source-object-sfd so)))
                 (bfp (source-object-bfp so)))
             (and (string? path) (fixnum? bfp) (cons path bfp)))))))

;; JOLT_DEBUG_FRAMES extra: the frame's source object, when it has one. For the
;; eval path that is (synthetic-name . offset) resolved through the eval marker
;; registry back to the ORIGINAL clj line — the surface trace-r2's gate asserts
;; on. Exception-proof: the debug print must never break the frame walk.
(define (srcreg-frame-source-debug io)
  (guard (e (#t ""))
    (let ((pair (srcreg-frame-source-pair io)))
      (if pair
          (let ((name (car pair)) (offset (cdr pair)))
            (string-append " source=" name "@" (number->string offset)
                           (if (jolt-eval-source-name? name)
                               (let ((l (jolt-eval-source-line name offset)))
                                 (if l (string-append " -> clj:L" (number->string l))
                                     " -> clj:?"))
                               "")))
          ""))))

;; A frame's OWN line — where its execution is paused, which Chez annotates with
;; the position of the call that CREATED the frame: the call site inside the
;; caller, exactly what the JVM prints for a frame. Resolve the frame's
;; (source-name . offset) through the marker lookup: a .scm path resolves via the
;; on-disk marker table (jolt-marker-line-in-file), a synthetic eval name via the
;; eval registry (jolt-eval-source-line). #f when the frame carries no source or
;; no marker precedes its offset — the renderer then falls back to the defn line.
;; Exception-proof: the reporter runs while an error is being reported.
(define (srcreg-source-pair-entry pair ns)
  (guard (e (#t #f))
    (and pair
         (let ((name (car pair)) (offset (cdr pair)))
           (cond
             ((jolt-eval-source-name? name) (jolt-eval-source-entry name offset))
             ((jolt-baked-marker-table ns) => (lambda (t) (jolt-marker-line-from-table t offset)))
             (else (jolt-marker-entry-in-file name offset)))))))

;; The logical frames one physical frame stands for, innermost first, or '() for
;; a frame a trace leaves out: unnamed, or plumbing that maps to no jolt fn. nm
;; is the frame's procedure name and source-pair a thunk answering its
;; (source-name . offset); only a mapped frame reads it, since only a mapped
;; frame prints a line. Error traces and the sampler both resolve through this.
;; --- runtime procedures that are clojure.core fns ------------------------------
;; Much of clojure.core is a Chez procedure of the runtime's (rt.ss mapv, ...)
;; that the var holds directly. Its frame is named by the Scheme definition,
;; mapv, and nothing registers it, so a trace or a sample read it as a bare
;; runtime name. A frame whose code is the code of a procedure a clojure.core
;; var holds is that fn, and reads as clojure.core/<name>. By code identity, not
;; by name: Chez's own map is not clojure.core/map. A stand-in a def compiles on
;; first call (a wrapper procedure) is skipped rather than forced: it compiles
;; to a jfn$ closure, which the jfn path already names.
;;
;; A code names a fn only when every procedure with that code is that fn. Two
;; vars holding distinct closures of one lambda (< and >, the aset-* family, a
;; factory's products) share it, and a deftype constructor's code is shared with
;; every user deftype of the same field count, so neither is mapped: the frame
;; keeps its own name rather than reading as some other fn. Vars holding the very
;; same procedure are aliases and read by the first name. The table is rebuilt
;; when clojure.core gains a var; one whose value was replaced keeps naming the
;; code it held, which was that fn.
(define srcreg-core-codes (cons -1 #f))   ; (var count . code -> name)
(define (srcreg-core-code-table)
  (let* ((cells (ns-cells-list "clojure.core"))
         (n (length cells))
         (cur srcreg-core-codes))
    (if (fx= n (car cur))
        (cdr cur)
        (let ((seen (make-eq-hashtable))   ; code -> (proc . name), or 'shared
              (t (make-weak-eq-hashtable)))
          (for-each
            (lambda (c)
              (let ((v (var-cell-root c)))
                (when (and (procedure? v) (not (wrapper-procedure? v)))
                  (let* ((code (sa-procedure-code v))
                         (nm (var-cell-name c))
                         (old (hashtable-ref seen code #f)))
                    (cond
                      ((not code))
                      ((not old) (hashtable-set! seen code (cons v nm)))
                      ((eq? old 'shared))
                      ((not (eq? (car old) v)) (hashtable-set! seen code 'shared))
                      ((string<? nm (cdr old)) (hashtable-set! seen code (cons v nm))))))))
            cells)
          (let-values (((codes vals) (hashtable-entries seen)))
            (vector-for-each
              (lambda (code v) (when (pair? v) (hashtable-set! t code (cdr v))))
              codes vals))
          (set! srcreg-core-codes (cons n t))
          t))))
(define (srcreg-core-name code)
  (and code
       (let ((nm (hashtable-ref (srcreg-core-code-table) code #f)))
         (and nm (string-append "clojure.core/" nm)))))

;; NM's logical frames. CODE, when the walk has it, names a runtime procedure
;; that is a clojure.core fn (srcreg-core-name) when nothing registered NM.
(define srcreg-logical-frames
  (case-lambda
    ((nm source-pair) (srcreg-logical-frames nm source-pair #f))
    ((nm source-pair code)
     (let ((src (and nm (or (hashtable-ref source-registry nm #f) (srcreg-method-record nm)))))
       (if (not (and nm (or src (not (srcreg-plumbing-name? nm)))))
           '()
           (let* ((parts (and (not src) (srcreg-jfn-parts nm)))
                  (top (and (not src) (not parts) (srcreg-top-literal nm)))
                  (core (and (not src) (not parts) (not top) (srcreg-core-name code)))
                  (entry (and (or src parts top)
                              (srcreg-source-pair-entry
                                (source-pair)
                                (cond ((vector? src) (vector-ref src 0))
                                      ((pair? parts) (car parts))
                                      (top (car top))
                                      (else #f))))))
             (srcreg-entry-frames (or core nm) src entry)))))))

;; --- marker tables a built binary carries ------------------------------------
;; A built binary's app code was compiled from unit files in its build directory,
;; one per namespace, and a frame's line comes from the markers in that file. Read
;; off the disk, the answer depended on the directory still being there: a binary
;; copied elsewhere, or one whose .build dir was cleaned, reported its frames at
;; their defn lines and lost every spliced frame, and so did one assembled from
;; build-cache units, which name the directory of the build that first compiled
;; them. So each unit carries its own table and registers it here as it loads,
;; under the namespaces it holds (build.ss bld-append-marker-table!); a frame's
;; namespace is its fn's, which the walk already has.
(define jolt-baked-marker-tables (make-hashtable string-hash string=?))   ; ns -> table
(define (jolt-register-marker-table! nses table)
  (jolt-with-mutex source-registry-mu
    (for-each (lambda (ns) (hashtable-set! jolt-baked-marker-tables ns table)) nses)))
(define (jolt-baked-marker-table ns)
  (and (string? ns) (hashtable-ref jolt-baked-marker-tables ns #f)))


;; The logical frames a marker/site entry stands for, innermost first, as
;; srcreg-frame records. `nm`/`own` are the PHYSICAL fn (its procname and record);
;; the entry's chain names the fns whose code was spliced into it.
;;
;; Reading the chain: the entry's own line locates the first fn in it, entry i's
;; call-line locates entry i+1, and the last call-line locates the physical fn.
;; So a chain of N produces N+1 frames, which is exactly what the same code reads
;; as without inlining. An entry naming a fn nothing registered stops the walk and
;; the physical frame stands alone — incomplete, never invented.
(define (srcreg-entry-frames nm own e)
  (let ((ok (lambda (l) (and (fixnum? l) (fx>? l 0) l))))
    (let loop ((ch (jolt-marker-entry-chain e))
               (line (jolt-marker-entry-line e))
               (acc '()))
      (cond
        ((null? ch) (reverse (cons (srcreg-frame nm own (ok line)) acc)))
        (else
         (let* ((ent (car ch))
                (rec (srcreg-record-for-fqn (car ent))))
           (if (not rec)
               (reverse (cons (srcreg-frame nm own (ok line)) acc))
               (loop (cdr ch) (cdr ent)
                     (cons (srcreg-frame (string-append (vector-ref rec 0) "/"
                                                        (vector-ref rec 1))
                                         rec (ok line))
                           acc)))))))))
;; Walk a continuation, returning its frames (innermost first) as (frame-name .
;; record) pairs. record is a source vector #(ns name file line) for a frame that
;; maps to registered Clojure source, the symbol 'ambiguous for a short name shared
;; across namespaces, or #f for an unmapped-but-named frame (the common case on the
;; open-world eval path, where nothing is registered — the bare frame name is still
;; a useful trace line). Plumbing frames (host spine, eval boundary) and unnamed
;; frames are skipped; raw depth is capped. Each frame carries the line reached
;; INSIDE it, from the R1/R2 marker lookup on its source object — the caller's
;; call site — so a rendered frame points at where it was when the error hit, not
;; where its fn was defined.
;; --- jolt.debug: a frame's locals ---------------------------------------------
;; While jolt-debug-frame-rows walks a continuation this holds an eq table, and
;; jolt-frame-records puts each frame's locals in it, keyed by the logical frame
;; vector the trace pipeline then carries through (gap fills add frames of their
;; own, which have none). #f the rest of the time, so a trace pays nothing.
(define jolt-debug-locals-sink (sa-make-fresh-parameter #f))

;; The Clojure name back-end munge-name made IDENT from, or #f when munge-name
;; cannot have made it: one of the back end's own temporaries (_ss$12, _dr$3),
;; whose $ begins no escape, or a named-let label (loop12, fnrec3).
(define (jolt-debug-demunge ident)
  (let* ((s (if (and (fx>? (string-length ident) 2) (string=? (substring ident 0 2) "$R"))
                (substring ident 2 (string-length ident))
                ident))
         (n (string-length s))
         (label? (lambda (prefix)
                   (let ((p (string-length prefix)))
                     (and (fx>? n p) (string=? (substring s 0 p) prefix)
                          (let digits ((i p))
                            (or (fx=? i n)
                                (and (char<=? #\0 (string-ref s i) #\9) (digits (fx+ i 1))))))))))
    (and (fx>? n 0)
         (not (label? "loop")) (not (label? "fnrec"))
         (let loop ((i 0) (acc '()))
           (cond
             ((fx=? i n) (list->string (reverse acc)))
             ((not (char=? (string-ref s i) #\$)) (loop (fx+ i 1) (cons (string-ref s i) acc)))
             ((fx>=? (fx+ i 1) n) #f)
             (else
              (case (string-ref s (fx+ i 1))
                ((#\$) (loop (fx+ i 2) (cons #\$ acc)))
                ((#\P) (loop (fx+ i 2) (cons #\' acc)))
                ((#\H) (loop (fx+ i 2) (cons #\# acc)))
                ((#\V) (loop (fx+ i 2) (cons #\| acc)))
                ((#\U) (let hex ((j (fx+ i 2)))
                          (cond ((fx>=? j n) #f)
                                ((char=? (string-ref s j) #\$)
                                 (let ((cp (and (fx>? j (fx+ i 2))
                                                (string->number (substring s (fx+ i 2) j) 16))))
                                   (and cp (loop (fx+ j 1) (cons (integer->char cp) acc)))))
                                (else (hex (fx+ j 1))))))
                (else #f))))))))

;; The frame of an anonymous fn literal that no def covers, jfn$<ns>/$<n>: a
;; defmethod's body, a defrecord's or reify's method, a fn made at top level.
;; The trace cannot name it, so it drops it. When the literal was compiled under
;; :debug, its form's labels name it as jolt.profile does (ns/Type.method,
;; ns/mm[dispatch]), else ns/fn--n, at the line the frame is at. #f otherwise.
(define (jolt-debug-unnamed-frame nm io)
  (and (srcreg-literal? nm)
       (let* ((pair (srcreg-frame-source-pair io))
              (entry (and pair (hashtable-ref jolt-debug-sources (car pair) #f))))
         (and entry
              (let* ((line (jolt-eval-source-line (car pair) (cdr pair)))
                     (label (jolt-profile-label-at (vector-ref entry 2) line))
                     (ns (vector-ref entry 1))
                     (slash (and label
                                 (let find ((i 0))
                                   (cond ((fx=? i (string-length label)) #f)
                                         ((char=? (string-ref label i) #\/) i)
                                         (else (find (fx+ i 1)))))))
                     (n (let find ((i (fx- (string-length nm) 1)))
                          (cond ((fx<? i 0) "0")
                                ((char=? (string-ref nm i) #\$)
                                 (substring nm (fx+ i 1) (string-length nm)))
                                (else (find (fx- i 1)))))))
                (srcreg-frame nm
                              (cond
                                (slash
                                 (vector (substring label 0 slash)
                                         (substring label (fx+ slash 1) (string-length label))
                                         (vector-ref entry 0) (or line 0)))
                                (label
                                 (vector ns label (vector-ref entry 0) (or line 0)))
                                (else
                                 (vector ns (string-append "fn--" n) (vector-ref entry 0) (or line 0))))
                              line))))))

;; A frame's jolt-dbg chain: code compiled under jolt.profile's :debug mode keeps
;; one live in each frame (rt.ss), holding every param and local in scope by its
;; Clojure name. The deepest is the innermost scope. #f in other code.
(define (jolt-frame-io-dbg io)
  (guard (e (#t #f))
    (let ((n (io 'length)))
      (let loop ((i 0) (best #f) (depth -1))
        (if (fx=? i n)
            best
            (let ((val (((io 'ref i) 'ref) 'value)))
              (if (and (jolt-dbg? val) (fx>? (jolt-dbg-depth val) depth))
                  (loop (fx+ i 1) val (jolt-dbg-depth val))
                  (loop (fx+ i 1) best depth))))))))
;; Other code's locals: whatever Chez kept live in the frame, which is only what
;; the code reads after the call it is paused in returns. As (name . value)
;; pairs under their Clojure names, or #f for none.
(define (jolt-frame-io-live io)
  (guard (e (#t #f))
    (let ((n (io 'length)))
      (let loop ((i 0) (acc '()))
        (if (fx=? i n)
            (and (pair? acc) (reverse acc))
            (let* ((v (io 'ref i)) (nm (v 'name)))
              (cond
                ((and (symbol? nm) (jolt-debug-demunge (symbol->string nm)))
                 => (lambda (s) (loop (fx+ i 1) (cons (cons s ((v 'ref) 'value)) acc))))
                (else (loop (fx+ i 1) acc)))))))))
(define (jolt-dbg-within? outer inner)
  (let loop ((d inner)) (and (jolt-dbg? d) (or (eq? d outer) (loop (jolt-dbg-parent d))))))
;; The locals for a frame, given the chain PENDING that an unnamed frame just
;; inside it left (or #f). A catch body and a try's body run in closures of
;; their own (guard's and dynamic-wind's), which no trace names; a chain there
;; that extends this frame's own is this fn's innermost scope. A chain that
;; does not (an unnamed method body below a caller) is no one's here, and is
;; dropped rather than shown as the caller's.
(define (jolt-frame-locals io pending)
  (let ((d (jolt-frame-io-dbg io)))
    (cond ((and pending d (jolt-dbg-within? d pending)) (jolt-dbg-locals pending))
          (d (jolt-dbg-locals d))
          (else (jolt-frame-io-live io)))))

(define (jolt-frame-records k)
  ;; read the env at call time, not load time: a built binary runs top-level forms
  ;; at heap-build time, where this would always be unset.
  (let ((debug? (getenv "JOLT_DEBUG_FRAMES")))
   (guard (e (#t '()))
    (let loop ((ios (sa-continuation-frames k)) (acc '()))
      (if (null? ios)
          (reverse acc)
          (let* ((io (car ios))
                 (nm (srcreg-frame-name io))
                 (fs (srcreg-logical-frames nm (lambda () (srcreg-frame-source-pair io))
                                            (srcreg-frame-code io))))
            (when (and debug? nm)
              (display (string-append "  [frame] " nm
                                      (cond ((hashtable-ref source-registry nm #f) " *MAPPED*")
                                            ((null? fs) " (skipped)")
                                            (else ""))
                                      (srcreg-frame-source-debug io) "\n")
                       (current-error-port)))
            ;; A jolt.debug walk names a debug-compiled fn literal no def covers
            ;; (jolt-debug-unnamed-frame); the trace proper leaves it out.
            (when (and (jolt-debug-locals-sink) (string? nm)
                       (not (exists (lambda (f) (vector? (srcreg-frame-rec f))) fs))
                       (not (srcreg-jfn-parts nm)))
              (let ((f (jolt-debug-unnamed-frame nm io)))
                (when f (set! fs (list f)))))
            ;; jolt.debug reads the frame's locals while it has the frame: they
            ;; go to the innermost logical frame, where execution is paused.
            ;; An unnamed frame's chain waits for the frame it sits in.
            (let ((sink (jolt-debug-locals-sink)))
              (when sink
                (if (pair? fs)
                    (let ((ls (jolt-frame-locals io (hashtable-ref sink 'pending #f))))
                      (hashtable-delete! sink 'pending)
                      (when ls (eq-hashtable-set! sink (car fs) ls)))
                    (unless (hashtable-ref sink 'pending #f)
                      (let ((d (jolt-frame-io-dbg io)))
                        (when d (hashtable-set! sink 'pending d)))))))
            ;; One PHYSICAL frame can stand for several logical ones when code
            ;; was spliced into it. They come back innermost first, and acc is
            ;; reversed on return, so each is consed IN ORDER — a left fold, not
            ;; a recursive cons, which would put them on backwards.
            (loop (cdr ios)
                  (let add ((fs fs) (a acc))
                    (if (null? fs) a (add (cdr fs) (cons (car fs) a)))))))))))

;; --- clj-line lookup for generated .scm offsets ---------------------------------
;;
;; The back end (backend_scheme.clj with-site) emits an inline Chez block comment
;; #|L<clj-line>|# immediately before every traced call site in the generated
;; .scm. A Chez frame's source object carries a byte offset into that file; a
;; backtrace must map it back to the ORIGINAL .clj line the site was emitted
;; from. Returns the line as a fixnum, or #f when no marker precedes the offset.
;;
;; The scan is FORWARD, tracking Scheme lexical state, and builds a sorted table
;; of (marker-start . line) pairs in ONE pass; a lookup is a binary search over
;; that table (the nearest preceding marker), O(log markers) per frame instead
;; of O(file). A backward scan could not tell a real marker from the same bytes
;; inside a user STRING LITERAL — a Clojure string like "#|L999|# oops" is
;; user-controlled, and every offset after it would resolve to a fabricated
;; line. The forward scanner skips:
;;   - "..." string literals, with \ escapes (an escaped \" does not end the
;;     string; \\ then a quote DOES — the backslash escapes exactly one char);
;;   - #| ... |# block comments, which NEST in Chez (a marker is recognized only
;;     when the comment is exactly #|L<digits>|# with an immediate close);
;;   - #\ character literals, so a #\" can't open a string or a #\| start a
;;     comment (defensive: the emitter renders chars as (integer->char N), never
;;     #\);
;;   - ; line comments (the emitter never emits one — a top-level form is one
;;     line, so a ; comment would swallow the rest of it — but they are free to
;;     skip).
;; Deliberately NOT handled (the emitter cannot produce them): #; datum
;; comments, and bar-delimited |symbol| syntax containing #|.
(define jolt-marker-cache-text (make-hashtable string-hash string=?))
(define jolt-marker-cache-file (make-hashtable string-hash string=?))

;; Forward scan -> sorted vector of (start . line) pairs, one per real marker, and one
;; where the code of an outer marked call goes on after a call among its operands.
;; BASE is the line a unit's relative markers count from (see the scan).
(define (jolt-marker-table text . base)
  (apply jolt-marker-scan text (lambda (start end entry) (cons start entry)) cons base))

;; The scan itself: (keep start end entry) for each real marker, in text order,
;; into a vector. end is the offset just past the marker's closing |#.
;;
;; A marker stands for the expression right after it. A call is often a let that binds
;; its operands and then applies the callee (calls.clj linked-call), so the application
;; comes after the operands' own markers, and the nearest marker before it is that of
;; the last call in an operand. RESUME, when given, is called as (resume offset entry)
;; at the first ( after a marked expression ends inside another one, with the outer
;; one's entry, unless that is the entry already in force; its answers go in the vector
;; too. Code that no marked expression is around stays with the nearest marker before it.
;;
;; A unit compiled on the runtime load path writes its markers relative to the
;; line the unit starts on: #|l<k>|# (k may be negative) is line BASE+k, where
;; BASE starts as the optional argument (the base a per-form unit registered
;; with) and is replaced by each (jolt-unit-line-base-set! N) the text holds,
;; which is how a namespace cache file, one unit after another, says where each
;; starts (compile-eval.ss ce-compile-eval-one). #|L<n>|# is absolute.
(define (jolt-marker-scan text keep resume . base0)
  (define n (string-length text))
  (define base (if (pair? base0) (car base0) #f))
  (define set-prefix "(jolt-unit-line-base-set! ")
  (define set-len (string-length set-prefix))
  ;; at i, a base statement? -> the offset past it, having set base
  (define (base-set-at i)
    (and (<= (+ i set-len) n)
         (let same ((k 1))
           (or (fx=? k set-len)
               (and (char=? (string-ref text (fx+ i k)) (string-ref set-prefix k)) (same (fx+ k 1)))))
         (let loop ((j (+ i set-len)) (acc 0) (digits? #f))
           (cond
             ((and (< j n) (char<=? #\0 (string-ref text j) #\9))
              (loop (+ j 1) (+ (* acc 10) (- (char->integer (string-ref text j)) 48)) #t))
             ((and digits? (< j n) (char=? (string-ref text j) #\)))
              (set! base acc)
              (+ j 1))
             (else #f)))))
  (define (digit? c) (char<=? #\0 c #\9))
  (define (alpha? c) (or (char<=? #\a c #\z) (char<=? #\A c #\Z)))
  (define (hex-digit? c)
    (or (digit? c) (char<=? #\a c #\f) (char<=? #\A c #\F)))
  ;; Is text[i..] a marker?  Two shapes:
  ;;   #|L<digits>|#                     -> entry is the line, a fixnum
  ;;   #|L<digits>@<fqn>@<digits>|#      -> entry is #(line fqn callsite-line)
  ;; The second is emitted for a site the inline pass copied out of another fn
  ;; (backend_scheme with-site); fqn is that fn's ns/name and the trailing number
  ;; is the line of the call in the fn it was copied into. The emitter refuses to
  ;; write the long form when the fqn holds a |, # or @, so the fqn field here can
  ;; be read up to the next @ without escaping. Returns (entry . end) or #f.
  (define (marker-at? i)
    (and (<= (+ i 3) n)
         (char=? (string-ref text i) #\#)
         (char=? (string-ref text (+ i 1)) #\|)
         (memv (string-ref text (+ i 2)) '(#\L #\l))
         (let* ((rel? (char=? (string-ref text (+ i 2)) #\l))
                (neg? (and rel? (< (+ i 3) n) (char=? (string-ref text (+ i 3)) #\-)))
                (j0 (if neg? (+ i 4) (+ i 3)))
                (line-of (lambda (acc)
                           (if rel? (+ (or base 0) (if neg? (- acc) acc)) acc))))
         (let loop ((j j0) (acc 0) (digits? #f))
           (cond
             ((and (< j n) (digit? (string-ref text j)))
              (loop (+ j 1) (+ (* acc 10)
                               (- (char->integer (string-ref text j))
                                  (char->integer #\0)))
                    #t))
             ((and digits? (< (+ j 1) n)
                   (char=? (string-ref text j) #\|)
                   (char=? (string-ref text (+ j 1)) #\#))
              (cons (line-of acc) (+ j 2)))
             ;; the inline form: one or more @<fqn>@<digits> groups, then |#
             ((and digits? (< j n) (char=? (string-ref text j) #\@))
              (let group ((p j) (chain '()))
                ;; at p: either "|#" (done) or "@<fqn>@<digits>"
                (cond
                  ((and (< (+ p 1) n)
                        (char=? (string-ref text p) #\|)
                        (char=? (string-ref text (+ p 1)) #\#))
                   (and (pair? chain) (cons (vector (line-of acc) (reverse chain)) (+ p 2))))
                  ((and (< p n) (char=? (string-ref text p) #\@))
                   (let fqn ((k (+ p 1)))
                     (cond
                       ((>= k n) #f)
                       ((char=? (string-ref text k) #\@)
                        (let at ((m (+ k 1)) (a 0) (d? #f))
                          (cond
                            ((and (< m n) (digit? (string-ref text m)))
                             (at (+ m 1) (+ (* a 10)
                                            (- (char->integer (string-ref text m))
                                               (char->integer #\0)))
                                 #t))
                            ((not d?) #f)
                            (else (group m (cons (cons (substring text (+ p 1) k) a)
                                                 chain))))))
                       ;; a | or # inside the fqn field means this is not a marker
                       ;; the emitter wrote; refuse rather than guess
                       ((or (char=? (string-ref text k) #\|)
                            (char=? (string-ref text k) #\#)) #f)
                       (else (fqn (+ k 1))))))
                  (else #f))))
             (else #f))))))
  ;; Is what follows a marker, from j on, a parenthesized expression, and not an atom,
  ;; which has no call in it for the marker to go on covering?
  (define (marks-call? j)
    (and (< j n)
         (let ((c (string-ref text j)))
           (cond ((char=? c #\() #t)
                 ((char-whitespace? c) (marks-call? (+ j 1)))
                 ((marker-at? j) => (lambda (m) (marks-call? (cdr m))))
                 (else #f)))))
  ;; The offset past the #\ char literal at i, consumed whole so #\" etc. can't
  ;; mislead the scan.
  (define (char-literal-end i)
    (define (past j member?)
      (if (and (< j n) (member? (string-ref text j))) (past (+ j 1) member?) j))
    (cond
      ((>= (+ i 2) n) n)
      ((memv (string-ref text (+ i 2)) '(#\x #\u))
       ;; hex codepoint: #\x41, #\u0041, #\x(41), #\u(41)
       (if (and (< (+ i 3) n) (char=? (string-ref text (+ i 3)) #\())
           (let ((k (past (+ i 4) hex-digit?)))
             (if (and (< k n) (char=? (string-ref text k) #\))) (+ k 1) (+ i 3)))
           (past (+ i 3) hex-digit?)))
      ;; named char: #\space, #\newline, ...
      ((alpha? (string-ref text (+ i 2))) (past (+ i 3) alpha?))
      (else (+ i 3))))
  ;; OPEN holds (entry . depth) for each marker whose expression has not ended, DEPTH
  ;; being how many parentheses are open around it. ENTRY is the one in force.
  (define (close open depth)
    (if (and (pair? open) (fx>=? (cdar open) depth)) (close (cdr open) depth) open))
  (let scan ((i 0) (out '()) (depth 0) (open '()) (entry #f))
    (define (next j) (scan j out depth open entry))
    (if (>= i n)
        (list->vector (reverse out))
        (case (string-ref text i)
          ((#\()
           (cond
             ((base-set-at i) => next)
             ((or (null? open) (equal? (caar open) entry))
              (scan (+ i 1) out (fx+ depth 1) open entry))
             (else
              (scan (+ i 1) (if resume (cons (resume i (caar open)) out) out)
                    (fx+ depth 1) open (caar open)))))
          ((#\)) (scan (+ i 1) out (fx- depth 1) (close open (fx- depth 1)) entry))
          ;; string literal: \" stays inside, \\ does not escape a later quote
          ((#\")
           (let skip ((j (+ i 1)))
             (cond
               ((>= j n) (next n))
               ((char=? (string-ref text j) #\\)
                (if (< (+ j 1) n) (skip (+ j 2)) (next n)))
               ((char=? (string-ref text j) #\") (next (+ j 1)))
               (else (skip (+ j 1))))))
          ((#\#)
           (case (if (< (+ i 1) n) (string-ref text (+ i 1)) #\space)
             ((#\\) (next (char-literal-end i)))
             ;; #| block comment (nests); our markers are exactly such comments
             ((#\|)
              (let ((m (marker-at? i)))
                (if m
                    (scan (cdr m) (cons (keep i (cdr m) (car m)) out) depth
                          (if (marks-call? (cdr m)) (cons (cons (car m) depth) open) open)
                          (car m))
                    (let skip ((j (+ i 2)) (nest 1))
                      (cond
                        ((>= j n) (next n))
                        ((and (char=? (string-ref text j) #\#)
                              (< (+ j 1) n)
                              (char=? (string-ref text (+ j 1)) #\|))
                         (skip (+ j 2) (+ nest 1)))
                        ((and (char=? (string-ref text j) #\|)
                              (< (+ j 1) n)
                              (char=? (string-ref text (+ j 1)) #\#))
                         (if (= nest 1) (next (+ j 2)) (skip (+ j 2) (- nest 1))))
                        (else (skip (+ j 1) nest)))))))
             (else (next (+ i 1)))))
          ;; ; line comment
          ((#\;)
           (let skip ((j (+ i 1)))
             (cond
               ((>= j n) (next n))
               ((char=? (string-ref text j) #\newline) (next (+ j 1)))
               (else (skip (+ j 1))))))
          (else (next (+ i 1)))))))

;; Rightmost marker start <= offset, else #f. Binary search over the sorted
;; table; an offset past the last marker (or past the end of the file) lands on
;; the last marker, matching the old backward scan. An offset exactly AT a
;; marker's start resolves to that marker (its bytes begin there).
(define (jolt-marker-line-from-table table offset)
  (let loop ((lo 0) (hi (- (vector-length table) 1)) (best #f))
    (cond
      ((> lo hi) best)
      (else
       (let ((mid (quotient (+ lo hi) 2)))
         (if (<= (car (vector-ref table mid)) offset)
             (loop (+ mid 1) hi (cdr (vector-ref table mid)))
             (loop lo (- mid 1) best)))))))

;; A table entry is either the clj line (a fixnum), or #(line chain) for a site
;; the inline pass copied out of another fn — chain being ((fqn . call-line) ...)
;; innermost first, the logical frames between the site and the physical fn it
;; ended up inside. Everything that only wants the line goes through
;; jolt-marker-entry-line, so the extended form is transparent to it.
(define (jolt-marker-entry-line e) (if (vector? e) (vector-ref e 0) e))
(define (jolt-marker-entry-chain e) (if (vector? e) (vector-ref e 1) '()))


(define (jolt-marker-line-at-offset text offset)
  (jolt-marker-entry-line
   (let ((tbl (hashtable-ref jolt-marker-cache-text text #f)))
    (if tbl
        (jolt-marker-line-from-table tbl offset)
        (let ((tbl (jolt-marker-table text)))
          ;; content-keyed: exact (never stale), and a backtrace resolves many
          ;; frames against the same generated text. Cap at 16 entries so a
          ;; long-lived process can't accumulate every file it ever touched.
          (jolt-with-mutex source-registry-mu
            (when (fx>=? (hashtable-size jolt-marker-cache-text) 16)
              (hashtable-clear! jolt-marker-cache-text))
            (hashtable-set! jolt-marker-cache-text text tbl))
          (jolt-marker-line-from-table tbl offset))))))

;; --- eval-path source registry -------------------------------------------------
;; On the eval path (an AOT cache MISS) the emitted Scheme is a transient string:
;; it is gone by the time anything throws. To let a backtrace resolve a frame's
;; (source-name . offset) back to a clj line, compile-eval.ss registers the marker
;; table for the text under a SYNTHETIC source name before eval'ing it. The name
;; is never a filesystem path (jolt-eval-source-name?), so a consumer knows to
;; consult this registry instead of reading a .scm off disk. Populated only when
;; tracing is on; with tracing off the whole block costs nothing.
;;
;; Growth is bounded: jolt-eval-source-max tables, oldest evicted FIFO. A table
;; is one (marker-start . clj-line) pair per traced call site — a few hundred
;; bytes for a typical top-level form — so the registry stays under roughly
;; jolt-eval-source-max * (form size) no matter how long a REPL/nREPL session
;; runs, and the most recent forms (the set a fresh backtrace can mention) are
;; exactly the ones kept.
;;
;; Thread-safety: futures/agents compile on their own threads, so two threads
;; must not draw the same counter value or interleave table inserts. A mutex
;; guards counter increment + insert; that is one acquisition per top-level
;; form, under tracing only, negligible against the analysis+emit already paid.
(define jolt-eval-source-max 4096)
(define jolt-eval-source-counter 0)
(define jolt-eval-source-mutex (make-mutex))
(define jolt-eval-marker-registry (make-hashtable string-hash string=?))
(define jolt-eval-source-queue '())          ; names in insertion order (FIFO)
(define jolt-eval-source-queue-tail '())
(define (jolt-eval-queue-push! name)
  (let ((c (cons name '())))
    (if (null? jolt-eval-source-queue-tail)
        (begin (set! jolt-eval-source-queue c)
               (set! jolt-eval-source-queue-tail c))
        (begin (set-cdr! jolt-eval-source-queue-tail c)
               (set! jolt-eval-source-queue-tail c)))))
(define (jolt-eval-queue-pop!)
  (when (pair? jolt-eval-source-queue)
    (let ((name (car jolt-eval-source-queue)))
      (set! jolt-eval-source-queue (cdr jolt-eval-source-queue))
      (when (null? jolt-eval-source-queue) (set! jolt-eval-source-queue-tail '()))
      name)))
;; Register the marker table for one eval'd Scheme text; returns the synthetic
;; source name to pass make-source-file-descriptor. Once per top-level form.
;; INFO is (pos written ns): the form's own {:line :column :file?} position (or
;; nil), the form as the user wrote it and the ns it compiles in. Only the
;; profiler keeps them (jolt-profile-note-source!).
;; jolt.debug's own record of a form compiled under :debug: name ->
;; #(file ns labels), the labels as jolt-profile-form-labels gives them, so a
;; frame of a fn literal no def covers (a defmethod's body, a record's method)
;; can be named and placed. Kept and evicted with the marker table, under
;; jolt-eval-source-mutex.
(define jolt-debug-sources (make-hashtable string-hash string=?))
(define (jolt-debug-source-entry pos written ns)
  (let ((file (let ((v (if (pmap? pos) (jolt-get pos jolt-profile-kw-file jolt-nil) jolt-nil)))
                (if (string? v) v #f))))
    (and (string? ns)
         (vector file ns (car (jolt-profile-form-labels written ns))))))
(define (jolt-eval-content-name scm)
  (string-append "jolt-eval-src-" (number->string (jolt-text-hash60 scm))))
;; Cached code carries the same name across processes. Profile and debug
;; entries belong to a single compile and use fresh names instead.
;; The base each content-named table was built against: a unit's relative
;; markers (#|l<k>|#) count from the line it starts on, which INFO's position
;; gives. The same text registered again at another line (an edit above moved
;; it) rebuilds its table against the new base: the name is the text's, so the
;; most recent load of that text is the one a trace through it resolves for.
(define jolt-eval-marker-bases (make-hashtable string-hash string=?))
(define (ce-info-line-base info)
  (and (pair? info) (pmap? (car info))
       (let ((l (jolt-get (car info) (keyword #f "line"))))
         (and (fixnum? l) (fx>? l 0) l))))
;; Bounded circular buffer of pending jolt-restore-eval-markers! entries.
;; Cached .so replay invokes jolt-restore-eval-markers! on every top-level form
;; (~15k+ times across a large app), while the marker tables are only consulted
;; when rendering a backtrace or during eval/profiling. Buffering in a fixed
;; ring of jolt-eval-source-max entries turns load-time work into an O(1) store
;; with zero string-hash or GC, and flushes lazily into the hashtables on first
;; lookup or live eval registration.
(define jolt-pending-eval-ring (make-vector jolt-eval-source-max #f))
(define jolt-pending-eval-head 0)
(define jolt-pending-eval-count 0)
(define jolt-eval-markers-dirty? #f)
(define (jolt-flush-eval-markers!/locked)
  (when (fx>? jolt-pending-eval-count 0)
    (let* ((cnt jolt-pending-eval-count)
           (start (if (fx=? cnt jolt-eval-source-max) jolt-pending-eval-head 0)))
      (set! jolt-pending-eval-head 0)
      (set! jolt-pending-eval-count 0)
      (let loop ((i 0))
        (when (fx<? i cnt)
          (let* ((idx (fxmod (fx+ start i) jolt-eval-source-max))
                 (rec (vector-ref jolt-pending-eval-ring idx)))
            (vector-set! jolt-pending-eval-ring idx #f)
            (when rec
              (jolt-install-eval-markers! (vector-ref rec 0) (vector-ref rec 1) (vector-ref rec 2))))
          (loop (fx+ i 1))))))
  (when jolt-eval-markers-dirty?
    (memory-order-release)
    (set! jolt-eval-markers-dirty? #f)))
(define (jolt-flush-eval-markers!)
  (if jolt-eval-markers-dirty?
      (jolt-with-mutex jolt-eval-source-mutex
        (jolt-flush-eval-markers!/locked))
      (memory-order-acquire)))

(define (jolt-register-eval-marker-table! scm . info)
  (define base (ce-info-line-base info))
  (define prof (and (sa-profile-instrumenting?) (= (length info) 3)
                    (apply jolt-profile-source-entry scm info)))
  (define dbg (and (jolt-debug-locals-instrumenting?) (= (length info) 3)
                   (apply jolt-debug-source-entry info)))
  (define per-compile? (or (sa-profile-instrumenting?) (jolt-debug-locals-instrumenting?)))
  (define content-name (and (not per-compile?) (jolt-eval-content-name scm)))
  (jolt-with-mutex jolt-eval-source-mutex
    (jolt-flush-eval-markers!/locked)
    (let ((name (or content-name
                    (let ((id jolt-eval-source-counter))
                      (set! jolt-eval-source-counter (+ id 1))
                      (string-append "jolt-eval-src-" (number->string id))))))
      (unless (and (hashtable-contains? jolt-eval-marker-registry name)
                   (eqv? base (hashtable-ref jolt-eval-marker-bases name #f)))
        (jolt-install-eval-markers! name base (jolt-marker-table scm base)))
      (when prof (jolt-profile-note-source! name prof))
      (when dbg (hashtable-set! jolt-debug-sources name dbg))
      name)))

;; Under jolt-eval-source-mutex. A cached form and a fresh eval have the
;; same lifetime and share one queue entry even across repeated loads.
(define (jolt-install-eval-markers! name base table)
  (unless (hashtable-contains? jolt-eval-marker-registry name)
    (when (fx>=? (hashtable-size jolt-eval-marker-registry) jolt-eval-source-max)
      (let ((old (jolt-eval-queue-pop!)))
        (hashtable-delete! jolt-eval-marker-registry old)
        (hashtable-delete! jolt-eval-marker-bases old)
        (hashtable-delete! jolt-debug-sources old)))
    (jolt-eval-queue-push! name))
  (hashtable-set! jolt-eval-marker-registry name table)
  (hashtable-set! jolt-eval-marker-bases name base))

(define (jolt-restore-eval-markers! name base table)
  (jolt-with-mutex jolt-eval-source-mutex
    (vector-set! jolt-pending-eval-ring jolt-pending-eval-head (vector name base table))
    (set! jolt-pending-eval-head (fxmod (fx+ jolt-pending-eval-head 1) jolt-eval-source-max))
    (when (fx<? jolt-pending-eval-count jolt-eval-source-max)
      (set! jolt-pending-eval-count (fx+ jolt-pending-eval-count 1)))
    (memory-order-release)
    (set! jolt-eval-markers-dirty? #t)))

;; Resolve an eval-path frame's (name . offset) to a clj line, or #f when the
;; name was evicted / never registered or no marker precedes the offset.
(define (jolt-eval-source-entry name offset)
  (let ((tbl (jolt-with-mutex jolt-eval-source-mutex
               (jolt-flush-eval-markers!/locked)
               (hashtable-ref jolt-eval-marker-registry name #f))))
    (and tbl (jolt-marker-line-from-table tbl offset))))
(define (jolt-eval-source-line name offset)
  (jolt-marker-entry-line (jolt-eval-source-entry name offset)))
;; Is this source name a registry key rather than a real file? The distinguisher
;; between "consult the eval registry" and "read a .scm off disk": every name
;; this registry mints is "jolt-eval-src-" followed by decimal digits, and no
;; generated artifact on disk is ever named that.
(define (jolt-eval-source-name? name)
  (and (string? name)
       (let ((n (string-length name)))
         (and (fx>=? n 14)
              (string=? (substring name 0 14) "jolt-eval-src-")
              (let loop ((i 14))
                (or (fx>=? i n)
                    (and (char<=? #\0 (string-ref name i) #\9)
                         (loop (fx+ i 1)))))))))

;; --- jolt.profile: execution counts by clj line --------------------------------
;; Code compiled while instrumentation is on (sa-profile-instrument!) carries a
;; Chez counter per source-annotated expression. A counter names the eval source
;; its code was read under and a byte offset into that text, which is the same
;; (source-name . offset) pair a backtrace frame carries, so it resolves to a clj
;; line through the same marker table. The eval registry above evicts its oldest
;; tables, and a counter outlives that, so a form compiled under instrumentation
;; also keeps its table here, with the file and line of the form it came from:
;; the marker table holds lines but not the file, and the form's own line is the
;; answer for code with no marker in or before it.
;;
;; An entry lives as long as its code. Code compiled and dropped (an eval in a
;; loop) is reclaimed, and its counters are released (sa-profile-release!): they
;; join their source's entry as RETIRED counters, still resolved with the live
;; ones, and once a source has no live counter left it is resolved one last time,
;; folded into jolt-profile-retired by line, and its entry dropped. What dead code
;; counted is kept and nothing else of it is. The pass runs for every report and
;; every jolt-profile-pass-every instrumented forms, so a run that never reports
;; is bounded too.
;;
;; A counter is resolved by its own SPAN, not by the marker nearest before it.
;; Markers sit in front of call sites only, and Chez counts every expression,
;; variable references and constants included. An expression that is not a call
;; has, before it, the marker of whatever call came last — often on an earlier
;; line, in code that may never run (the void of a `when` after the throw in its
;; body). So a counter takes, in order: the marker of the call it is; else the
;; first marker inside it, the first call it runs, provided that call ran as often
;; as it did; else the line of the innermost counted expression around it, which
;; it is a part of; else the form's line.
;;
;; The count test is what keeps load-time code out of a fn. A defn's outer
;; expressions run once, when the form loads, and the first marker inside them is
;; the first call in the fn's BODY, under a lambda: it runs when the fn is called,
;; however often that is, which is not as part of the def. A call that is really
;; the expression's first step (an if's test, a let's first init) runs exactly as
;; often as the expression does. A counter that resolves to no marker at all is
;; top-level code, and the caller keeps it out of every fn.
;; Hence the profile's own table: #(start code-start entry) per marker,
;; code-start being where the marked call's text begins, so a counter whose span
;; begins there is that call's own.
;;
;; name -> #(table file line labels labels-win? retired), under
;; jolt-eval-source-mutex
(define jolt-profile-sources (make-hashtable string-hash string=?))
;; (file . line) -> #(hits evals fn-hits fn-evals owner form-line label wins?)
(define jolt-profile-retired (make-hashtable equal-hash equal?))
(define jolt-profile-pass-every 1024)
(define jolt-profile-noted 0)
;; BASE: the line the unit starts on, which its relative markers count from.
(define (jolt-profile-marker-table text base)
  (let ((n (string-length text)))
    (jolt-marker-scan text
      (lambda (start end entry)
        (let skip ((j end))
          (if (and (fx<? j n) (char-whitespace? (string-ref text j)))
              (skip (fx+ j 1))
              (vector start j entry))))
      #f base)))
;; The entry of the marker a counter spanning [bfp, efp) with count k carries
;; itself — its own, or the first inside it when that call's count (from
;; call-count, offset -> count) is k — or #f.
(define (jolt-profile-own-entry table bfp efp k call-count)
  (let* ((n (vector-length table))
         ;; i = how many markers start before bfp
         (i (let loop ((lo 0) (hi n))
              (if (fx>=? lo hi)
                  lo
                  (let ((mid (fxsrl (fx+ lo hi) 1)))
                    (if (< (vector-ref (vector-ref table mid) 0) bfp)
                        (loop (fx+ mid 1) hi)
                        (loop lo mid))))))
         (before (and (fx>? i 0) (vector-ref table (fx- i 1))))
         (inside (and (fx<? i n) (vector-ref table i))))
    (cond
      ((and before (= (vector-ref before 1) bfp)) (vector-ref before 2))
      ((and inside (< (vector-ref inside 0) efp)
            (eqv? (call-count (vector-ref inside 1)) k))
       (vector-ref inside 2))
      (else #f))))

;; The names a form's code gets where no def covers it, as (line . "name")
;; pairs by line, and whether they win over the defs. A def form names its var,
;; for code whose def cannot be found by file (a form from -e or the REPL has
;; none). The methods of a defrecord, deftype, extend-type or extend-protocol
;; are "Type.method" from the line each starts on, and a defmethod's body
;; "mm[dispatch]". Those win: the defs such a form registers (a record's ->X)
;; are not where its methods run. FORM is the form as written, before macro
;; expansion, and NS the ns it is compiled in.
(define (jolt-profile-form-labels form ns)
  (define (line-of x) (let ((l (hc-form-line x))) (if (fixnum? l) l 0)))
  (define (written s)
    (if (symbol-t-ns s) (string-append (symbol-t-ns s) "/" (symbol-t-name s)) (symbol-t-name s)))
  (define (in-ns s)
    (if (symbol-t-ns s) (written s) (string-append ns "/" (symbol-t-name s))))
  ;; (m [args] ...) children, each named type.m; a bare symbol child names the
  ;; type of the methods after it when next-type? (extend-protocol)
  (define (methods type cs next-type?)
    (let loop ((cs cs) (type type) (acc '()))
      (cond
        ((null? cs) (reverse acc))
        ((symbol-t? (car cs))
         (loop (cdr cs) (if next-type? (written (car cs)) type) acc))
        ((and type (cseq? (car cs)) (symbol-t? (seq-first (car cs))))
         (loop (cdr cs) type
               (cons (cons (line-of (car cs))
                           (string-append type "." (symbol-t-name (seq-first (car cs)))))
                     acc)))
        (else (loop (cdr cs) type acc)))))
  (let* ((xs (if (cseq? form) (seq->list form) '()))
         (head (and (pair? xs) (symbol-t? (car xs)) (symbol-t-name (car xs))))
         (name (and head (pair? (cdr xs)) (symbol-t? (cadr xs)) (cadr xs)))
         (l0 (line-of form)))
    (cond
      ((not name) (cons '() #f))
      ((member head '("defrecord" "deftype"))
       (let ((type (in-ns name)))
         (cons (cons (cons l0 type)
                     (methods type (if (pair? (cddr xs)) (cdddr xs) '()) #f))
               #t)))
      ((string=? head "extend-type")
       (let ((type (written name)))
         (cons (cons (cons l0 type) (methods type (cddr xs) #f)) #t)))
      ((string=? head "extend-protocol")
       (cons (cons (cons l0 (in-ns name)) (methods #f (cddr xs) #t)) #t))
      ((and (string=? head "defmethod") (pair? (cddr xs)))
       (cons (list (cons l0 (string-append (in-ns name) "["
                                           (jolt-pr-str (caddr xs)) "]")))
             #t))
      ((member head '("def" "defn" "defn-" "defmacro" "defonce" "defmulti"))
       (cons (list (cons l0 (in-ns name))) #f))
      (else (cons '() #f)))))

(define (jolt-profile-label-at labels line)
  (let loop ((ls labels) (best #f))
    (cond
      ((null? ls) (or best (and (pair? labels) (cdar labels))))
      ((and (fixnum? line) (fx<=? (caar ls) line)) (loop (cdr ls) (cdar ls)))
      (else (loop (cdr ls) best)))))

(define jolt-profile-kw-file (keyword #f "file"))
(define jolt-profile-kw-line (keyword #f "line"))
;; The entry for one instrumented form: its marker table, its own position's
;; file and line (pos, a position map or nil), and the names its code gets.
(define (jolt-profile-source-entry text pos written ns)
  (let ((field (lambda (kw)
                 (let ((v (if (pmap? pos) (jolt-get pos kw jolt-nil) jolt-nil)))
                   (if (jolt-nil? v) #f v))))
        (labels (if (string? ns) (jolt-profile-form-labels written ns) (cons '() #f))))
    (vector (jolt-profile-marker-table
             text (let ((l (field jolt-profile-kw-line))) (and (fixnum? l) (fx>? l 0) l)))
            (field jolt-profile-kw-file) (field jolt-profile-kw-line)
            (car labels) (cdr labels) '())))
;; Called under jolt-eval-source-mutex (jolt-register-eval-marker-table!).
(define (jolt-profile-note-source! name entry)
  (hashtable-set! jolt-profile-sources name entry)
  (set! jolt-profile-noted (fx+ jolt-profile-noted 1))
  (when (fx=? 0 (fxmod jolt-profile-noted jolt-profile-pass-every))
    (jolt-profile-pass!)))

;; Switch instrumentation for code compiled from now on. MODE is true for the
;; counters, the keyword :debug for debug locals (jolt.debug: each fn's params and
;; locals kept visible to its frame, backend set-debug-locals!), or false for
;; neither; one mode at a time. Turning either on also turns trace frames on,
;; whatever JOLT_TRACE says: the markers they emit are what a counter's offset
;; resolves against, and what names a debug frame's fn and line. Turning it off
;; puts trace frames back as they were. #f when the target cannot instrument.
(define jolt-profile-trace-before #f)   ; #f, or (frames? . ring-on?) to restore
(define (jolt-profile-mode? mode name)
  (and (keyword-t? mode) (not (string? (keyword-t-ns mode)))
       (string=? (keyword-t-name mode) name)))
(define (jolt-profile-debug-mode? mode) (jolt-profile-mode? mode "debug"))
;; mode: true or :counts (counters), :debug (frames and locals), :frames (frames
;; only), or false.
(define (jolt-profile-instrument! mode)
  (let* ((debug? (jolt-profile-debug-mode? mode))
         (frames? (jolt-profile-mode? mode "frames"))
         (on? (and (not debug?) (not frames?) (jolt-truthy? mode)))
         (any? (or on? debug? frames?)))
    (and (sa-profile-instrument! on?)
         (begin
           (jolt-debug-locals-set! debug?)
           (jolt-ce-configure! "jolt.backend-scheme" "set-debug-locals!" debug?)
           (jolt-keep-frames-set! frames?)
           (jolt-ce-configure! "jolt.backend-scheme" "set-keep-frames!" frames?)
           (cond
             ((and any? (not jolt-profile-trace-before))
              (set! jolt-profile-trace-before (cons (jolt-ce-trace-frames?) jolt-trace-on?))
              (jolt-ce-set-trace-frames! #t)
              (jolt-trace-enable!))
             ((and (not any?) jolt-profile-trace-before)
              (jolt-ce-set-trace-frames! (car jolt-profile-trace-before))
              (set! jolt-trace-on? (cdr jolt-profile-trace-before))
              (set! jolt-profile-trace-before #f)))
           #t))))
;; :counts, :debug, :frames, or nil: what code compiled now carries.
(define (jolt-profile-instrument-mode)
  (cond ((sa-profile-instrumenting?) (jolt-keyword "counts"))
        ((jolt-debug-locals-instrumenting?) (jolt-keyword "debug"))
        ((jolt-keep-frames-instrumenting?) (jolt-keyword "frames"))
        (else jolt-nil)))

;; One source's counters CS as rows #(file line count owner name form-line top?
;; label wins?): file and line are where the expression's code was written (#f
;; when unknown), owner the "ns/name" of the fn an inlined copy came from (else
;; #f, and the caller attributes the line to a def of the form it came from),
;; name the eval source (copies of one line in different forms are different
;; code), form-line the line that top-level form starts on, top? true for
;; top-level code, which belongs to no fn, label the form's name for the code
;; at that line and wins? whether it beats the defs.
(define (jolt-profile-source-rows name src cs)
  (let* ((table (vector-ref src 0))
         (form-line (let ((fl (vector-ref src 2))) (and (fixnum? fl) fl)))
         (labels (vector-ref src 3))
         (counts (let ((h (make-eqv-hashtable)))
                   (for-each (lambda (c) (hashtable-set! h (vector-ref c 1) (vector-ref c 3))) cs)
                   h))
         (call-count (lambda (offset) (hashtable-ref counts offset #f)))
         ;; outermost first: by start, and the longer span first on a tie
         (sorted (list-sort (lambda (a b)
                              (or (< (vector-ref a 1) (vector-ref b 1))
                                  (and (= (vector-ref a 1) (vector-ref b 1))
                                       (> (vector-ref a 2) (vector-ref b 2)))))
                            cs)))
    ;; a stack of the spans still open, as (end . entry): spans nest, so the
    ;; innermost one still open at a counter's start encloses it
    (let loop ((cs sorted) (open '()) (acc '()))
      (if (null? cs)
          acc
          (let* ((c (car cs))
                 (bfp (vector-ref c 1))
                 (open (let pop ((o open))
                         (if (and (pair? o) (<= (car (car o)) bfp)) (pop (cdr o)) o)))
                 (e (or (jolt-profile-own-entry table bfp (vector-ref c 2)
                                                (vector-ref c 3) call-count)
                        (and (pair? open) (cdr (car open)))))
                 (chain (jolt-marker-entry-chain e))
                 (owner (and (pair? chain) (car (car chain))))
                 (rec (and owner (srcreg-record-for-fqn owner)))
                 (file (if rec (vector-ref rec 2) (vector-ref src 1)))
                 (line (let ((l (jolt-marker-entry-line e))) (if (fixnum? l) l form-line))))
            (loop (cdr cs) (cons (cons (vector-ref c 2) e) open)
                  (cons (vector (and (string? file) file) line (vector-ref c 3) owner
                                name form-line (not e)
                                (jolt-profile-label-at labels line) (vector-ref src 4))
                        acc)))))))

;; Fold a dead source's rows into jolt-profile-retired. Within the source a line
;; ran as often as its most-run expression; copies in different sources ran
;; separately and add up, which is how jolt.profile's line-table merges them.
(define (jolt-profile-retire! rows)
  (let ((per (make-hashtable equal-hash equal?)))
    (for-each
      (lambda (r)
        (let* ((k (cons (vector-ref r 0) (vector-ref r 1)))
               (n (vector-ref r 2))
               (a (or (hashtable-ref per k #f)
                      (let ((a (vector 0 0 0 0 #f #f #f #f))) (hashtable-set! per k a) a))))
          (vector-set! a 0 (max (vector-ref a 0) n))
          (vector-set! a 1 (+ (vector-ref a 1) n))
          (unless (vector-ref r 6)
            (vector-set! a 2 (max (vector-ref a 2) n))
            (vector-set! a 3 (+ (vector-ref a 3) n)))
          (vector-set! a 4 (or (vector-ref a 4) (vector-ref r 3)))
          (vector-set! a 5 (or (vector-ref a 5) (vector-ref r 5)))
          (vector-set! a 6 (or (vector-ref a 6) (vector-ref r 7)))
          (vector-set! a 7 (or (vector-ref a 7) (vector-ref r 8)))))
      rows)
    (let-values (((ks as) (hashtable-entries per)))
      (vector-for-each
        (lambda (k a)
          (let ((g (hashtable-ref jolt-profile-retired k #f)))
            (if g
                (do ((i 0 (fx+ i 1))) ((fx=? i 8))
                  (vector-set! g i (if (fx<? i 4)
                                       (+ (vector-ref g i) (vector-ref a i))
                                       (or (vector-ref g i) (vector-ref a i)))))
                (hashtable-set! jolt-profile-retired k a))))
        ks as))))

;; Release the counters of reclaimed code into their sources, retire the sources
;; with nothing live left, and answer the live counters by source name. Called
;; under jolt-eval-source-mutex.
(define (jolt-profile-pass!)
  (for-each (lambda (c)
              (let ((src (hashtable-ref jolt-profile-sources (vector-ref c 0) #f)))
                (when src (vector-set! src 5 (cons c (vector-ref src 5))))))
            (sa-profile-release!))
  (let ((by-source (make-hashtable string-hash string=?)))
    (for-each (lambda (c)
                (let ((name (vector-ref c 0)))
                  (when (hashtable-contains? jolt-profile-sources name)
                    (hashtable-update! by-source name (lambda (l) (cons c l)) '()))))
              (sa-profile-counts))
    (let-values (((names srcs) (hashtable-entries jolt-profile-sources)))
      (vector-for-each
        (lambda (name src)
          (when (and (pair? (vector-ref src 5)) (not (hashtable-contains? by-source name)))
            (jolt-profile-retire! (jolt-profile-source-rows name src (vector-ref src 5)))
            (hashtable-delete! jolt-profile-sources name)))
        names srcs))
    by-source))

(define (jolt-profile-nil x) (if x x jolt-nil))
;; Every counter in instrumented code, live or released from code still partly
;; live, as [file line count owner source form-line top? label wins?] (see
;; jolt-profile-source-rows). Counters of code compiled with instrumentation
;; off, or by the runtime itself, have no table here and are left out.
(define (jolt-profile-sites)
  (jolt-with-mutex jolt-eval-source-mutex
    (let ((by-source (jolt-profile-pass!)) (acc '()))
      (let-values (((names groups) (hashtable-entries by-source)))
        (vector-for-each
          (lambda (name cs)
            (let ((src (hashtable-ref jolt-profile-sources name #f)))
              (for-each
                (lambda (r)
                  (set! acc (cons (jolt-vector (jolt-profile-nil (vector-ref r 0))
                                               (jolt-profile-nil (vector-ref r 1))
                                               (vector-ref r 2)
                                               (jolt-profile-nil (vector-ref r 3))
                                               (vector-ref r 4)
                                               (jolt-profile-nil (vector-ref r 5))
                                               (vector-ref r 6)
                                               (jolt-profile-nil (vector-ref r 7))
                                               (vector-ref r 8))
                                  acc)))
                (jolt-profile-source-rows name src (append (vector-ref src 5) cs)))))
          names groups))
      (apply jolt-vector acc))))

;; The lines of code that is gone, as [file line hits evals fn-hits fn-evals owner
;; form-line label wins?], already merged the way jolt.profile merges copies.
(define (jolt-profile-retired-lines)
  (jolt-with-mutex jolt-eval-source-mutex
    (let-values (((ks as) (hashtable-entries jolt-profile-retired)))
      (apply jolt-vector
             (map (lambda (k a)
                    (jolt-vector (jolt-profile-nil (car k)) (jolt-profile-nil (cdr k))
                                 (vector-ref a 0) (vector-ref a 1) (vector-ref a 2) (vector-ref a 3)
                                 (jolt-profile-nil (vector-ref a 4)) (jolt-profile-nil (vector-ref a 5))
                                 (jolt-profile-nil (vector-ref a 6)) (vector-ref a 7)))
                  (vector->list ks) (vector->list as))))))

(define (jolt-profile-clear!)
  (jolt-with-mutex jolt-eval-source-mutex
    (sa-profile-clear!)
    (hashtable-clear! jolt-profile-retired)
    (let-values (((names srcs) (hashtable-entries jolt-profile-sources)))
      (vector-for-each (lambda (src) (vector-set! src 5 '())) srcs))))

;; The registered defs in FILES (a jolt collection of file strings) as [fqn file
;; line], for attributing a line to the def it falls in.
(define (jolt-profile-defs files)
  (let ((want (make-hashtable string-hash string=?)))
    (for-each (lambda (f) (when (string? f) (hashtable-set! want f #t))) (seq->list files))
    (let-values (((ks vs) (jolt-with-mutex source-registry-mu
                            (hashtable-entries source-registry-by-fqn))))
      (let loop ((i 0) (acc '()))
        (if (fx=? i (vector-length ks))
            (apply jolt-vector acc)
            (let ((rec (vector-ref vs i)))
              (loop (fx+ i 1)
                    (if (and (string? (vector-ref rec 2))
                             (hashtable-ref want (vector-ref rec 2) #f)
                             (fixnum? (vector-ref rec 3)))
                        (cons (jolt-vector (vector-ref ks i) (vector-ref rec 2) (vector-ref rec 3))
                              acc)
                        acc))))))))

(def-var! "jolt.host" "profile-instrument!" jolt-profile-instrument!)
(def-var! "jolt.host" "profile-instrumenting?"
  (lambda () (or (sa-profile-instrumenting?) (jolt-frames-instrumenting?))))
(def-var! "jolt.host" "profile-instrument-mode" jolt-profile-instrument-mode)
(def-var! "jolt.host" "profile-clear!" (lambda () (jolt-profile-clear!) jolt-nil))
(def-var! "jolt.host" "profile-sites" jolt-profile-sites)
(def-var! "jolt.host" "profile-retired" jolt-profile-retired-lines)
(def-var! "jolt.host" "profile-defs" jolt-profile-defs)
;; One statistics snapshot (sa-stats) as a jolt vector, for jolt.profile/measure:
;; a single reading per side keeps the two sides consistent with each other.
(def-var! "jolt.host" "profile-stats"
  (lambda () (apply jolt-vector (vector->list (sa-stats)))))

;; Convenience wrapper for a generated file on disk. Cached per path+mtime: the
;; same .scm serves every frame of a backtrace, so read+scan it once. Whole-
;; second mtime granularity means a file regenerated within the same second can
;; serve a stale table — acceptable on a debug path, never a correctness claim.
(define (jolt-marker-entry-in-file path offset)
  (define (read-table)
    (call-with-input-file path
      (lambda (p) (jolt-marker-table (get-string-all p)))))
  (let* ((mtime (div (sa-file-mtime-ms path) 1000))
         (entry (hashtable-ref jolt-marker-cache-file path #f)))
    (unless (and entry (= (car entry) mtime))
      (set! entry (cons mtime (read-table)))
      (jolt-with-mutex source-registry-mu
        (hashtable-set! jolt-marker-cache-file path entry)))
    (jolt-marker-line-from-table (cdr entry) offset)))
(define (jolt-marker-line-in-file path offset)
  (jolt-marker-entry-line (jolt-marker-entry-in-file path offset)))

;; Render a list of (frame-name . record) pairs (innermost/deepest first) to a
;; backtrace string. record is a source vector #(ns name file line) -> "ns/name
;; (file:line)", or 'ambiguous / #f -> the bare frame name. A run of the same
;; frame-name collapses to one "name (xN)" line (deep recursion, or a hot fn a
;; loop re-enters), and the number of distinct lines is capped.
;; A frame to render: #(frame-name record own-line). own-line is the line reached
;; INSIDE that frame (#f when unknown), which is what the JVM prints per frame and
;; what a reader needs; the record's own line is where the function was DEFINED and
;; is only the fallback.
;; The inline pass alpha-renames a spliced callee's binders, so a NAMED inner fn
;; inside a spliced body emits as `foo__il7` and Chez names its frame that. The
;; suffix is a compiler artifact -- `__il` plus the unit's fresh counter
;; (jolt.passes.inline/fresh) -- and nothing maps such a frame to a source record,
;; so it reaches the renderer as a bare name and used to print the mangled form
;; verbatim (jolt-pzos). Strip it back to what the user wrote.
;;
;; Only a trailing __il<digits> over a non-empty base is stripped, so a fn the user
;; actually named foo__il is left alone.
;;
;; A NAMED inner literal is bound under its image-registry label,
;; jfn$<ns>/<def>$<n>/<name> (backend fnsrc-name), so the registry has a key
;; that cannot collide. Shown as <ns>/<def>/<name>, the way clojure.stacktrace
;; demunges user$f$mapi__12: the counter is a compiler artifact. An anonymous
;; literal's label has one `/` and is shown as is. munge-chars never emits a
;; `/`, so the two slashes are the label's own.
;; The alpha-rename is stripped from the name part as well: a named literal
;; inside a spliced callee reaches here as jfn$…/step-boom__il22.
(define (srcreg-strip-il nm)
  (let ((n (string-length nm)))
    (let scan ((i n))
      (cond
        ;; walk back over the digit run
        ((and (fx>? i 0) (char<=? #\0 (string-ref nm (fx- i 1)) #\9)) (scan (fx- i 1)))
        ;; ...which must be non-empty, preceded by "__il", over a non-empty base
        ((and (fx<? i n) (fx>? i 4)
              (string=? (substring nm (fx- i 4) i) "__il"))
         (substring nm 0 (fx- i 4)))
        (else nm)))))
(define (srcreg-literal-display nm)
  (let ((n (string-length nm)))
    (and (fx>? n 4) (string=? (substring nm 0 4) "jfn$")
         (let* ((i1 (let find ((i 4)) (cond ((fx=? i n) #f)
                                             ((char=? (string-ref nm i) #\/) i)
                                             (else (find (fx+ i 1))))))
                (i2 (and i1 (let find ((i (fx- n 1))) (cond ((fx<=? i i1) #f)
                                                              ((char=? (string-ref nm i) #\/) i)
                                                              (else (find (fx- i 1))))))))
           (and i2
                (let* ((ns (substring nm 4 i1))
                       (mid (substring nm (fx+ i1 1) i2))
                       ;; <def>$<n>: drop the counter
                       (def (let scan ((i (string-length mid)))
                              (cond ((and (fx>? i 0) (char<=? #\0 (string-ref mid (fx- i 1)) #\9))
                                     (scan (fx- i 1)))
                                    ((and (fx>? i 0) (char=? (string-ref mid (fx- i 1)) #\$))
                                     (substring mid 0 (fx- i 1)))
                                    (else mid))))
                       (name (srcreg-strip-il (substring nm (fx+ i2 1) n))))
                  (string-append ns "/" (if (fx=? (string-length def) 0) "" (string-append def "/")) name)))))))
;; An anonymous literal's label, jfn$<ns>/<def>$<n> (or jfn$<ns>/$<n> outside
;; any def), shown as Clojure demunges the class the JVM compiles it into,
;; ns$def$fn__n: <ns>/<def>/fn--<n>, or <ns>/fn--<n>. #f for any other name.
;; The parts are munge-chars output, decoded back to the names written.
(define (srcreg-anon-label-display nm)
  (let ((n (string-length nm)))
    (and (fx>? n 4) (string=? (substring nm 0 4) "jfn$")
         (let* ((slash (let find ((i 4)) (cond ((fx=? i n) #f)
                                               ((char=? (string-ref nm i) #\/) i)
                                               (else (find (fx+ i 1))))))
                (dollar (let find ((i (fx- n 1)))
                          (cond ((or (not slash) (fx<=? i slash)) #f)
                                ((char=? (string-ref nm i) #\$) i)
                                (else (find (fx- i 1))))))
                (digits? (lambda (s e)
                           (and (fx<? s e)
                                (let loop ((i s))
                                  (or (fx=? i e)
                                      (and (char<=? #\0 (string-ref nm i) #\9) (loop (fx+ i 1)))))))))
           (and dollar (digits? (fx+ dollar 1) n)
                (let ((dm (lambda (s) (or (jolt-debug-demunge s) s)))
                      (ns (substring nm 4 slash))
                      (def (substring nm (fx+ slash 1) dollar)))
                  (string-append (dm ns) "/"
                                 (if (fx=? (string-length def) 0) "" (string-append (dm def) "/"))
                                 "fn--" (substring nm (fx+ dollar 1) n))))))))
(define (srcreg-display-name nm)
  (or (srcreg-literal-display nm)
      (srcreg-anon-label-display nm)
      (srcreg-strip-il nm)))

(define (srcreg-frame name record line) (vector name record line))
(define (srcreg-frame-nm f) (vector-ref f 0))
(define (srcreg-frame-rec f) (vector-ref f 1))
(define (srcreg-frame-line f) (vector-ref f 2))
;; Where frame F is, (file . line): the line reached in it, else where its fn was
;; defined; an anonymous fn's file is its def's, or its namespace's. Either may be
;; missing, and it is #f for a frame nothing maps to source.
(define (srcreg-frame-place f)
  (let ((r (srcreg-frame-rec f)) (nm (srcreg-frame-nm f)) (line (srcreg-frame-line f)))
    (cond
      ((vector? r) (cons (vector-ref r 2) (or line (vector-ref r 3))))
      (r #f)
      ((srcreg-jfn-parts nm)
       => (lambda (p)
            (let ((rec (srcreg-record-for-fqn (string-append (car p) "/" (cadr p)))))
              (cons (srcreg-literal-file nm (car p) (vector-ref rec 2)) line))))
      ((srcreg-top-literal nm) => (lambda (t) (cons (caddr t) line)))
      (else #f))))

(define (jolt-render-recs recs)
  (let ((port (open-output-string)))
    (let loop ((rs recs) (shown 0))
      (if (or (null? rs) (fx>=? shown 30))
          (get-output-string port)
          (let* ((f (car rs)) (frame-name (srcreg-frame-nm f)) (r (srcreg-frame-rec f)))
            ;; count a maximal run of the same frame-name
            (let run ((tail (cdr rs)) (cnt 1))
              (if (and (pair? tail) (string=? (srcreg-frame-nm (car tail)) frame-name))
                  (run (cdr tail) (fx+ cnt 1))
                  (begin
                    (put-string port "    ")
                    (put-string port (if (vector? r)
                                         (string-append (vector-ref r 0) "/" (vector-ref r 1))
                                         (srcreg-display-name frame-name)))
                    (let ((at (srcreg-frame-place f)))
                      (when (and at (string? (car at)))
                        (put-string port " (") (put-string port (jolt-display-path (car at)))
                        (when (cdr at)
                          (put-string port ":") (put-string port (number->string (cdr at))))
                        (put-string port ")")))
                    (when (fx>? cnt 1)
                      (put-string port " (x") (put-string port (number->string cnt)) (put-string port ")"))
                    (put-char port #\newline)
                    (loop tail (fx+ shown 1))))))))))

;; --- static chain reconstruction (R4, bead jolt-hm1p) ------------------------
;; The only runtime record tracing keeps is the throw-time site pair (rt.ss
;; jolt-throw-sitep). Erased tail chains are RECONSTRUCTED from the compile-
;; time callsite tables:
;;   backward: from the pair's fn, follow the single registered tail-entry
;;     edge (who tail-called it) outward — stopping at a fn the live
;;     continuation already reports (connected), a fork, a dynamic dead end,
;;     a cycle, or the cap. Incomplete is possible; invented is not, because
;;     only unambiguous edges are followed.
;;   forward: between two ADJACENT continuation frames, the outer frame's
;;     registered callee at its reached line names the fn its call created;
;;     when a UNIQUE single-tail-exit path leads from such a callee to the
;;     inner frame's fn, the fns on it are the TCO-erased frames between the
;;     two, spliced in deepest first.
;; Every entry is (fn . line) with the fn's OWN tail-site line — no shift.

(define jolt-chain-cap 16)

;; Render one (fn . line) entry as a LIST of frames — usually one.
;;
;; The cdr is the same shape a marker-table entry has: a line, or
;; #(line callee-fqn call-site-line) when the emitter marked the site as code the
;; inline pass copied out of another fn (backend_scheme sited-tail-call). A
;; spliced callee has no procedure of its own, so a tail site inside one would
;; otherwise be attributed to the fn it was spliced INTO and located at a line
;; that fn does not contain. Two frames then: the callee at the line reached in
;; it, then this fn at the call. Deepest first, matching the order the callers
;; splice these in.
(define (jolt-site-frame* site)
  (srcreg-entry-frames (car site)
                       (hashtable-ref source-registry (car site) #f)
                       (cdr site)))
;; (append-map jolt-site-frame* sites). Written out rather than pulled from
;; SRFI-1: (chezscheme) has no append-map, and every list here is capped
;; (jolt-chain-cap / the 30-frame render limit) so the naive shape is fine.
(define (srcreg-site-frames sites)
  (let loop ((ss sites) (acc '()))
    (if (null? ss)
        (reverse acc)
        (loop (cdr ss) (let add ((fs (jolt-site-frame* (car ss))) (a acc))
                         (if (null? fs) a (add (cdr fs) (cons (car fs) a))))))))

;; Backward walk from the throw-time pair: (values entries connected?), entries
;; innermost first starting with the pair itself.
(define (jolt-backwalk pair cont-names)
  (let loop ((fn (car pair)) (acc (list pair)) (seen (list (car pair))) (n 0))
    (let ((ents (and (fx<? n jolt-chain-cap) (jolt-callsite-tail-entries fn))))
      (if (or (not ents) (null? ents) (not (null? (cdr ents))))
          (values (reverse acc) #f)
          (let* ((e (car ents)) (caller (car e)) (line (cdr e)))
            (cond
              ((hashtable-ref cont-names caller #f) (values (reverse acc) #t))
              ((member caller seen) (values (reverse acc) #f))
              (else (loop caller (cons (cons caller line) acc)
                          (cons caller seen) (fx+ n 1)))))))))

;; Staleness validation (R2's rule over the walk): the pair's fn must be absent
;; from the live continuation. That is all a throw's pair needs now. It is
;; residue only if the tail call it records returned and nothing put the slot
;; back, and every way back into the code that threw puts it back: a traced
;; non-tail call restores it (backend site-restore), and so does an untraced
;; one through a fn value (seq.ss jolt-invoke0..4, the callback boundary). The
;; registered-callee test this used to apply instead rejected the genuine pair
;; whenever the chain ran through a fn value -- (f) inside a try -- since nothing
;; registered at the frame's line names the fn the value turned out to be
;; (jolt-gqtdc), while a callback that returned into core before core threw got
;; through it whenever the frame's line happened to name that callback.
(define (jolt-site-valid? pair path connected? cont cont-names)
  (and (pair? pair)
       (not (hashtable-ref cont-names (car pair) #f))))

;; The positive half of jolt-site-valid?: the walk connected to a live frame, or
;; the innermost live frame's registered callees (at its line, else anywhere in
;; it) name a walked fn. No evidence is not enough here.
(define (jolt-site-evidenced? path connected? cont)
  (or connected?
      (and (pair? cont)
           (let* ((ctx (car cont))
                  (fnm (srcreg-frame-nm ctx))
                  (hit? (lambda (expected)
                          (and expected
                               (exists (lambda (p) (and (member (car p) expected) #t)) path)))))
             (or (hit? (jolt-callsite-callees fnm (srcreg-frame-line ctx)))
                 (hit? (jolt-callsite-fn-callees fnm)))))))

;; A live read's pair stands for an erased frame only while its tail call is still
;; running, and spliced innermost it claims that call reached the stack read with
;; no traced frame in between. When the pair's own site registers a static tail
;; callee, the call went there instead: had that callee still been running it would
;; be a live frame, or it would have stored a pair of its own on its way out. Either
;; way the pair is a returned call's residue, whatever the live frames' callee lists
;; say — they only show the pair's chain is CALLED somewhere, not that it still is.
;; A dynamic tail call (a fn value) is registered by line alone and counts the same.
;; A tail call through a host method (the stack read itself) registers nothing.
(define (jolt-site-exited? site)
  (let ((line (jolt-marker-entry-line (cdr site)))
        (exits (jolt-callsite-tail-exits (car site)))
        (dyn (jolt-callsite-dynamic-tail-lines (car site))))
    (or (and (pair? exits) (exists (lambda (e) (eqv? (car e) line)) exits))
        (and (pair? dyn) (memv line dyn) #t))))

;; Forward path from callee `start` through single tail exits until an exit
;; reaches `target`; returns the erased (fn . exit-line) entries DEEPEST
;; first, '() when start IS the target (nothing erased), #f when no
;; unambiguous path exists.
(define (jolt-forward-path start target)
  (if (equal? start target)
      '()
      (let loop ((fn start) (acc '()) (seen '()) (n 0))
        (let ((exits (and (fx<? n 8)
                          (not (member fn seen))
                          (jolt-callsite-tail-exits fn))))
          (if (or (not exits) (null? exits) (not (null? (cdr exits))))
              #f
              (let* ((e (car exits)) (l (car e)) (next (cdr e))
                     (acc (cons (cons fn l) acc)))
                (if (equal? next target)
                    acc
                    (loop next acc (cons fn seen) (fx+ n 1)))))))))

;; Splice reconstructed gaps between adjacent continuation frames. The gap for
;; a frame pair is inserted only when exactly ONE registered callee of the
;; outer frame's site yields a path to the inner frame's fn — ambiguity means
;; no insert, never a guess.
;;
;; A live stack (Thread.getStackTrace) can also bridge a gap with the most recent
;; tail-site pair, `site`: when no static path reaches the inner frame — the
;; erased fn's tail call went through apply or a fn value — but exactly one path
;; reaches the pair's fn, that fn is the erased caller of the inner frame. The
;; pair is used at most once. Returns (values frames site-used?).
(define (jolt-fill-gaps cont site)
  (if (or (null? cont) (null? (cdr cont)))
      (values cont #f)
      (let loop ((inner (car cont)) (rest (cdr cont)) (acc (list (car cont))) (site site) (used? #f))
        (if (null? rest)
            (values (reverse acc) used?)
            (let* ((outer (car rest))
                   (onm (srcreg-frame-nm outer)) (oln (srcreg-frame-line outer))
                   (inm (srcreg-frame-nm inner))
                   (cands (and (fixnum? oln) (fx>? oln 0)
                               (jolt-callsite-callees onm oln)))
                   (paths-to (lambda (target)
                               (if cands
                                   (filter (lambda (x) x)
                                           (map (lambda (c) (jolt-forward-path c target)) cands))
                                   '())))
                   (paths (paths-to inm))
                   (site-paths (if (and site (null? paths)) (paths-to (car site)) '()))
                   (bridge? (and (pair? site-paths) (null? (cdr site-paths))))
                   (gap (cond ((and (pair? paths) (null? (cdr paths))) (car paths))
                              (bridge? (cons site (car site-paths)))
                              (else '()))))
              (loop outer (cdr rest)
                    (cons outer (append (srcreg-site-frames (reverse gap)) acc))
                    (if bridge? #f site)
                    (or used? bridge?)))))))

;; The no-continuation / REPL fallback: the pair plus its backward walk is all
;; there is (a REPL's own continuation is just its machinery). #f when tracing
;; is off / nothing was stashed, so a caller can when-let.
(define (jolt-history-backtrace)
  (let ((site (jolt-site-resolve (jolt-throw-site))))
    (and (pair? site)
         (let ((none (make-hashtable string-hash string=?)))
           (call-with-values (lambda () (jolt-backwalk site none))
             (lambda (path connected?)
               (let ((recs (srcreg-site-frames path)))
                 (and (pair? recs) (jolt-render-recs recs)))))))))

;; The frames a continuation stands for, innermost first: the live continuation
;; is the spine; the most recent tail-site pair (validated) plus its backward walk
;; recovers the innermost erased chain, and forward gap-fills recover erased
;; frames between live ones. All reconstruction is from compile-time tables — the
;; runtime records exactly one pair.
;; live? is a stack read in place rather than at a throw: the pair may then
;; belong to a caller outside the live frames, so it may bridge a gap first.
(define (jolt-continuation-recs k live?)
  (jolt-continuation-recs/site k live?
    ;; a throw reads the raise-time snapshot; a live read takes the slot as
    ;; it stands, the most recent tail call made on this thread
    (if live?
        (jolt-site-snapshot)
        (jolt-throw-site))))
;; ...with the site pair given: a caught throwable's own (jolt-throwable-recs).
;; SITE0 may be an outer-site (rt.ss jolt-site-snapshot): the pair a non-tail
;; call moved aside, an erased caller somewhere below the live frames. It never
;; goes innermost. It bridges a gap like a live read's pair, or lands below the
;; live frame its tail call went to, and is dropped when no live frame confirms
;; it -- a pair a callback left in the slot when it returned to untraced code
;; has none.
(define (jolt-continuation-recs/site k live? site0)
  (let* ((site0 (jolt-site-resolve site0))
         (outer? (outer-site? site0))
         (site0 (if outer? (outer-site-pair site0) site0))
         (cont (jolt-frame-records k))
         (cont-names (let ((h (make-hashtable string-hash string=?)))
                       (for-each (lambda (f)
                                   (hashtable-set! h (srcreg-frame-nm f) #t))
                                 cont)
                       h))
         (site (and (pair? site0) (not (hashtable-ref cont-names (car site0) #f)) site0)))
    (call-with-values (lambda () (jolt-fill-gaps cont (and (or live? outer?) site)))
      (lambda (body used?)
        ;; At a throw the pair is the innermost call, so it splices in innermost
        ;; unless registered evidence contradicts it. A live read's pair can be
        ;; residue from anywhere along the stack, so there it splices in only on
        ;; positive evidence: the walk reaches a live frame, or the innermost
        ;; live frame's registered callees name a walked fn, and the pair's own
        ;; tail call has not visibly gone somewhere else (jolt-site-exited?).
        (if (and site (not used?))
            (call-with-values (lambda () (jolt-backwalk site cont-names))
              (lambda (path connected?)
                (cond
                  ;; The live frame the pair's own tail call went to is the
                  ;; confirmation (jolt-site-landing answers 0 when none is
                  ;; live). jolt-site-evidenced? asks the INNERMOST live frame
                  ;; instead, which is not that callee whenever the throw came
                  ;; from something the callee called: c1 tail-calls k1, k1
                  ;; calls boom, boom throws, and c1 was dropped.
                  (outer?
                   (let ((at (jolt-site-landing site path body)))
                     (if (fx>? at 0)
                         (jolt-splice-at body at (srcreg-site-frames path))
                         body)))
                  ((if live?
                       (and (not (jolt-site-exited? site))
                            (jolt-site-evidenced? path connected? cont))
                       (jolt-site-valid? site path connected? cont cont-names))
                   (let ((frames (srcreg-site-frames path)))
                     (if live?
                         (append frames body)
                         (jolt-splice-at body (jolt-site-landing site path body) frames))))
                  (else body))))
            body)))))

(define (jolt-proc-registry-name p) (sa-procedure-code-name p))
;; A protocol method's impls by procedure name: "jfn$ns/$n" -> the method vars
;; ("ns/m") it implements. A call site registers the protocol fn as its callee,
;; but the frame that runs is the impl's (a deftype's, a defrecord's, a reify's or
;; an extend's method), which carries a counter name of its own, so without this
;; a tail call into a protocol method had no live frame to land below. Filled by
;; protocol-impl-hook (protocols.ss) as impls register; only a method var the
;; protocol declares is kept (records.ss chez-protocol-methods-tbl), so a
;; Java-interface method or a protocol-less name never matches.
(define jolt-proto-impl-names (make-hashtable string-hash string=?))
(define jolt-proto-impl-mu (make-mutex))
(define (jolt-note-proto-impl! proto method fn)
  (when (and (string? proto) (string? method) (procedure? fn))
    (let* ((slash (let find ((i (fx- (string-length proto) 1)))
                    (cond ((fx<? i 0) #f)
                          ((char=? (string-ref proto i) #\/) i)
                          (else (find (fx- i 1))))))
           (fqn (and slash (string-append (substring proto 0 slash) "/" method)))
           ;; under rec-tbl-mu, the table's writer lock (protocols.ss): a defprotocol
           ;; on another thread can be resizing it
           (decl (and fqn (jolt-with-mutex rec-tbl-mu
                            (hashtable-ref chez-protocol-methods-tbl fqn #f))))
           (nm (and decl (equal? (car decl) proto)
                    (guard (e (#t #f))
                      (jolt-proc-registry-name fn)))))
      (when (string? nm)
        (jolt-with-mutex jolt-proto-impl-mu
          (let ((cur (hashtable-ref jolt-proto-impl-names nm '())))
            (unless (member fqn cur)
              (hashtable-set! jolt-proto-impl-names nm (cons fqn cur)))))))))
(set! protocol-impl-hook jolt-note-proto-impl!)
;; Whether frame F runs one of CALLEES: the fn itself, or an impl of a protocol
;; method among them. The table is read under its mutex too: an impl can
;; register on another thread while a trace is being reported, and a Chez
;; hashtable is not safe to read while another thread resizes it.
(define (jolt-frame-runs-callee? f callees)
  (let ((nm (srcreg-frame-nm f)))
    (or (and (member nm callees) #t)
        (exists (lambda (fqn) (and (member fqn callees) #t))
                (jolt-with-mutex jolt-proto-impl-mu
                  (hashtable-ref jolt-proto-impl-names nm '()))))))
;; Where a throw's erased chain goes among the live frames: how many of them stay
;; above it. The pair's tail call went to a fn; when that fn is still a live frame
;; -- it threw from a non-tail call of its own, or from something it called -- the
;; chain was its caller and goes right below it, not above everything as the
;; innermost frame. Of the frames running that fn, the first whose own caller
;; calls the chain's outermost fn; else the first; else none of them is live (the
;; call went to host code, which threw) and the chain is innermost.
(define (jolt-site-landing site path body)
  (let ((callees (jolt-callsite-callees (car site) (jolt-marker-entry-line (cdr site))))
        (outer-fn (car (list-ref path (fx- (length path) 1)))))
    (if (not callees)
        0
        (let loop ((fs body) (i 1) (first-hit #f))
          (cond
            ((null? fs) (or first-hit 0))
            ((jolt-frame-runs-callee? (car fs) callees)
             (if (or (null? (cdr fs))
                     (let ((oc (jolt-callsite-fn-callees (srcreg-frame-nm (cadr fs)))))
                       (and oc (member outer-fn oc) #t)))
                 i
                 (loop (cdr fs) (fx+ i 1) (or first-hit i))))
            (else (loop (cdr fs) (fx+ i 1) first-hit)))))))
;; ...unless the frames are already there: the forward gap fill recovers the same
;; chain when the frame below it registers a static path to the live callee.
(define (jolt-splice-at body n frames)
  (let loop ((n n) (bs body) (above '()))
    (if (or (fx=? n 0) (null? bs))
        (if (let same? ((fs frames) (bs bs))
              (or (null? fs)
                  (and (pair? bs)
                       (equal? (srcreg-frame-nm (car fs)) (srcreg-frame-nm (car bs)))
                       (same? (cdr fs) (cdr bs)))))
            body
            (append (reverse above) frames bs))
        (loop (fx- n 1) (cdr bs) (cons (car bs) above)))))

;; Multi-line backtrace for an uncaught value.
(define (jolt-backtrace-string v)
  (let ((k (jolt-error-continuation v)))
    (if (not k)
        (jolt-history-backtrace)
        (let ((recs (jolt-continuation-recs k #f)))
          (and (pair? recs) (jolt-render-recs recs))))))

;; --- java.lang.StackTraceElement ------------------------------------------------
;; A frame as the JVM names it: class ns$fn (munged like Compiler/munge), method
;; invoke, the source file's base name, and the line reached in the frame. Only
;; frames that map to registered Clojure source become elements; an unmapped or
;; ambiguous frame would have to be invented, so it is left out.
(define (ste-make cls method file line)
  (make-jhost "stack-trace-element" (vector cls method file line)))
(define-jhost-tag-pred (ste? t) (string=? t "stack-trace-element"))
(define (ste-field x i) (vector-ref (jhost-state x) i))

(define (ste-base-name path)
  (let loop ((i (fx- (string-length path) 1)))
    (cond ((fx<? i 0) path)
          ((memv (string-ref path i) '(#\/ #\\)) (substring path (fx+ i 1) (string-length path)))
          (else (loop (fx- i 1))))))

(define (ste-of-frame f)
  (let* ((r (srcreg-frame-rec f))
         (nm (srcreg-frame-nm f))
         (cls (lambda (ns nm) (string-append (class-munge-name ns) "$" (class-munge-name nm))))
         (element
           (lambda (class method)
             (let ((at (srcreg-frame-place f)))
               (ste-make class method
                         (if (string? (car at)) (ste-base-name (car at)) jolt-nil)
                         (or (cdr at) -1))))))
    (cond
      ;; a type's method, by its class and its own name (srcreg-method-record)
      ((and (vector? r) (fx>? (vector-length r) 4))
       (let ((m (vector-ref r 4))) (element (car m) (class-munge-name (cdr m)))))
      ((vector? r) (element (cls (vector-ref r 0) (vector-ref r 1)) "invoke"))
      ;; an anonymous fn: the class its literal compiles into (the analyzer's,
      ;; registered with it), else ns$def$fn__n
      ((srcreg-jfn-parts nm)
       => (lambda (p)
            (element (or (fn-literal-class-of-name nm)
                         (string-append (cls (car p) (cadr p)) "$fn__" (caddr p)))
                     "invoke")))
      ((srcreg-top-literal nm) => (lambda (t) (element (cadr t) "invoke")))
      (else #f))))

;; A throwable's own frames as a StackTraceElement array, or an empty one for a
;; throwable that was never thrown (the JVM fills one in at construction; jolt
;; has no frames until the throw captures them).
;;
;; From its OWN capture (rt.ss jolt-thrown-cont: the continuation and the site pair
;; of its throw), rendered as a throw is: the live spine, and the frames a tail
;; call erased recovered from that site. Not from jolt-error-continuation and the
;; thread's site snapshot, which belong to whatever threw last on this thread.
;; A capture of ('resolved . recs) was resolved at the throw, because keeping
;; its continuation would keep the stack it was thrown from (rt.ss
;; jolt-stack-overflow!). A capture of ('elements . vec) is what setStackTrace
;; installed: elements, not frames, so it has no recs and getStackTrace hands
;; the elements back as given.
(define (jolt-throwable-recs v)
  (let ((cap (jolt-thrown-cont (jolt-unwrap-throw v))))
    (cond ((not cap) #f)
          ((eq? (car cap) 'resolved) (cdr cap))
          ((eq? (car cap) 'elements) #f)
          (else (guard (e (#t #f)) (jolt-continuation-recs/site (car cap) #f (cdr cap)))))))
(define (jolt-throwable-stack-trace v)
  (let ((cap (jolt-thrown-cont (jolt-unwrap-throw v))))
    (if (and cap (eq? (car cap) 'elements))
        (cdr cap)
        (let ((recs (jolt-throwable-recs v)))
          (if recs (apply jolt-vector (jolt-recs->stack-trace recs)) (jolt-vector))))))
;; printStackTrace's frame lines: the same capture, rendered like a report.
(define (jolt-throwable-backtrace-string v)
  (let ((recs (jolt-throwable-recs v)))
    (if (pair? recs) (jolt-render-recs recs) (jolt-backtrace-string v))))

;; An anonymous fn's frame F, as (name file line def-line): a named literal by its own
;; name, else as Clojure demunges its class (ns/def/fn--n), at the file of its def; one
;; outside any def is ns/fn--n, with no def-line. #f for any other frame. jolt.debug
;; and the sampler both report one this way.
(define (srcreg-anon-frame-info f)
  (let* ((nm (srcreg-frame-nm f))
         (p (srcreg-jfn-parts nm)))
    (cond
      (p (let ((rec (srcreg-record-for-fqn (string-append (car p) "/" (cadr p))))
               (c (fn-literal-class-of-name nm)))
           (list (or (srcreg-literal-display nm)
                     (and c (compiler-demunge c))
                     (string-append (car p) "/" (cadr p) "/fn--" (caddr p)))
                 (srcreg-literal-file nm (car p) (vector-ref rec 2))
                 (srcreg-frame-line f)
                 (vector-ref rec 3))))
      ((srcreg-top-literal nm)
       => (lambda (t) (list (srcreg-display-name nm) (caddr t) (srcreg-frame-line f) #f)))
      (else #f))))

;; --- jolt.debug/frames and with-break-handler -----------------------------------
;; A frame as jolt.debug reports it: (fn file line locals), for the frames
;; getStackTrace would report (one that maps to registered Clojure source), with
;; the locals jolt-frame-records found in it, or #f.
(define (jolt-debug-frame-row f sink)
  (let ((r (srcreg-frame-rec f))
        (line (srcreg-frame-line f))
        (locals (and sink (eq-hashtable-ref sink f #f))))
    (cond
      ((vector? r)
       (list (string-append (vector-ref r 0) "/" (vector-ref r 1)) (vector-ref r 2)
             (or line (vector-ref r 3)) locals))
      ;; an anonymous fn (srcreg-anon-frame-info)
      ((srcreg-anon-frame-info f)
       => (lambda (a)
            (list (car a) (cadr a) (or (caddr a) (cadddr a)) locals)))
      (else #f))))
(define (jolt-debug-recs->rows recs sink)
  (let loop ((fs recs) (acc '()))
    (cond ((null? fs) (reverse acc))
          ((jolt-debug-frame-row (car fs) sink) => (lambda (r) (loop (cdr fs) (cons r acc))))
          (else (loop (cdr fs) acc)))))
;; The frames continuation K stands for, read as a throw's are (SITE is the pair
;; its throw stashed), with their locals.
(define (jolt-debug-continuation-rows k site)
  (let* ((sink (make-eq-hashtable))
         (recs (parameterize ((jolt-debug-locals-sink sink))
                 (guard (e (#t #f)) (jolt-continuation-recs/site k #f site)))))
    (if (pair? recs) (jolt-debug-recs->rows recs sink) '())))
;; A throwable's frames: from its own capture, the one getStackTrace reads, else
;; (a host fault) from the continuation its raise carried. A capture resolved at
;; the throw (a stack overflow's) has frames but no locals.
(define (jolt-debug-throwable-rows raw)
  (let ((cap (jolt-thrown-cont (jolt-unwrap-throw raw))))
    (cond ((not cap)
           (let ((k (jolt-error-continuation raw)))
             (if k (jolt-debug-continuation-rows k (jolt-throw-site)) '())))
          ((eq? (car cap) 'resolved) (jolt-debug-recs->rows (cdr cap) #f))
          ((eq? (car cap) 'elements) '())
          (else (jolt-debug-continuation-rows (car cap) (cdr cap))))))
;; Rows as jolt data: [fn file line [[name value] ...]], nil for what is missing.
(define (jolt-debug-rows->jolt rows)
  (let ((nil-or (lambda (x) (if x x jolt-nil))))
    (apply jolt-vector
           (map (lambda (row)
                  (jolt-vector (car row) (nil-or (cadr row)) (nil-or (caddr row))
                               (apply jolt-vector
                                      (map (lambda (p) (jolt-vector (car p) (cdr p)))
                                           (or (cadddr row) '())))))
                rows))))

;; Run THUNK; when a throw escapes it, call (HANDLER throwable frames) on the
;; throwing thread before the stack unwinds, then rethrow. The handler runs in
;; the raise's own dynamic context (with-exception-handler, not guard), so the
;; frames it is handed are still the live stack and it may block. A throw a
;; catch inside THUNK handles never gets here. Unlike jolt.debug/frames, which
;; follows the throwable's construction capture, the break handler always reads
;; the active raise: a preconstructed throwable must show where it is thrown now,
;; not a constructor frame that has already returned. The handler's continuation
;; sits on top of that raise. A condition that is not serious (a warning) passes
;; through untouched.
(define (jolt-debug-break! handler c)
  (let* ((v (jolt-unwrap-throw c))
         (rows (call/cc (lambda (k) (jolt-debug-continuation-rows k (jolt-live-site))))))
    (jolt-invoke handler v (jolt-debug-rows->jolt rows))))
(define (jolt-debug-call-with-break handler thunk)
  (with-exception-handler
    (lambda (c)
      (if (or (jolt-throw-condition? c) (serious-condition? c))
          (begin (jolt-debug-break! handler c) (raise c))
          (raise-continuable c)))
    (lambda () (jolt-invoke thunk))))
(def-var! "jolt.host" "debug-frames"
  (lambda (t) (jolt-debug-rows->jolt (jolt-debug-throwable-rows t))))
(def-var! "jolt.host" "debug-call-with-break" jolt-debug-call-with-break)

(define (jolt-stack-trace-list k)
  (guard (e (#t '()))
    (jolt-recs->stack-trace (jolt-continuation-recs k #t))))
(define (jolt-recs->stack-trace recs)
  (let loop ((fs recs) (acc '()))
    (cond ((null? fs) (reverse acc))
          ((ste-of-frame (car fs)) => (lambda (e) (loop (cdr fs) (cons e acc))))
          (else (loop (cdr fs) acc)))))

;; Thread.getStackTrace on the calling thread: its own frame first, as on the JVM,
;; then the caller's frames.
(define (jolt-current-stack-trace)
  (call/cc
   (lambda (k)
     (apply jolt-vector
            (ste-make "java.lang.Thread" "getStackTrace" "Thread.java" -1)
            (jolt-stack-trace-list k)))))

(define (ste-string x)
  (let ((file (ste-field x 2)) (line (ste-field x 3)))
    (string-append (ste-field x 0) "." (ste-field x 1) "("
                   (cond ((not (string? file)) "Unknown Source")
                         ((fx>=? line 0) (string-append file ":" (number->string line)))
                         (else file))
                   ")")))

(register-host-methods! "stack-trace-element"
  (list (cons "getClassName"  (lambda (self) (ste-field self 0)))
        (cons "getMethodName" (lambda (self) (ste-field self 1)))
        (cons "getFileName"   (lambda (self) (ste-field self 2)))
        (cons "getLineNumber" (lambda (self) (ste-field self 3)))
        (cons "isNativeMethod" (lambda (self) #f))
        ;; Java 9's: a jolt frame belongs to no module and no named class loader
        (cons "getModuleName" (lambda (self) jolt-nil))
        (cons "getModuleVersion" (lambda (self) jolt-nil))
        (cons "getClassLoaderName" (lambda (self) jolt-nil))
        (cons "toString"      (lambda (self) (ste-string self)))
        (cons "hashCode"      (lambda (self) (equal-hash (jhost-state self))))
        (cons "equals"        (lambda (self o) (and (ste? o) (equal? (jhost-state self) (jhost-state o)))))))
(register-str-render! ste? ste-string)
(register-eq-arm! (lambda (a b) (and (ste? a) (ste? b)))
                  (lambda (a b) (equal? (jhost-state a) (jhost-state b))))
(register-hash-arm! ste? (lambda (x) (equal-hash (jhost-state x))))
(register-class-arm! ste? (lambda (x) "java.lang.StackTraceElement"))
(for-each (lambda (nm)
            (register-class-ctor! nm (lambda (cls method file line) (ste-make cls method file line))))
          '("StackTraceElement" "java.lang.StackTraceElement"))


;; Exposed for the REPL / nREPL error paths, which catch errors themselves instead
;; of going through the uncaught reporter. Returns the "  trace:\n<frames>" block
;; from the tail-frame HISTORY only — the live continuation in a REPL is just the
;; REPL's own machinery — or nil when tracing is off (so a caller can when-let).
(def-var! "jolt.host" "backtrace-string"
  (lambda ()
    (let ((bt (jolt-history-backtrace)))
      (if bt (string-append "  trace:\n" bt) jolt-nil))))

;; A diagnostic's own keys all live in the "jolt.error" namespace — and, since
;; the same diagnostic also carries the reference's spelling of its phase and
;; position for clojure.main/ex-triage, in "clojure.error" — so the report
;; hides them by NAMESPACE rather than by naming each one. The list this
;; replaces had to be edited every time a diagnostic gained a field, and would
;; silently start leaking machinery into the user's ex-data the first time
;; someone forgot.
(define (srcreg-jolt-error-key? k)
  (and (keyword-t? k)
       (let ((ns (keyword-t-ns k)))
         (and (string? ns)
              (or (string=? ns "jolt.error") (string=? ns "clojure.error"))))))

;; The thrower's own ex-data, with jolt's diagnostic keys taken out; jolt-nil
;; when there was none. Both report shapes go through this — the plain one below
;; and the framed one in cli-core.ss — so a macro that raises
;; (ex-info "bad schema" {:schema …}) while a form is being analyzed shows that
;; map exactly as an uncaught runtime ex-info does.
(define (jolt-user-ex-data v)
  (let ((data (jolt-ex-info-record-data v)))
    (if (pmap? data)
        (jolt-reduce-kv
         (lambda (acc k _)
           (if (srcreg-jolt-error-key? k) (jolt-dissoc acc k) acc))
         data data)
        data)))

;; Render an uncaught jolt throw (any value, not just a Chez condition) to a port:
;; an ex-info shows its message + ex-data (+ a host cause); anything else is
;; pr-str'd. Shared by the cli (cli.ss) and a built binary's launcher (build.ss).
(define (jolt-render-throwable raw port)
  (let ((v (jolt-unwrap-throw raw)))
    (if (jolt-ex-info-record? v)
        (begin
          ;; The class is the headline when it says something: shown for a
          ;; typed throwable (a host fault, an ArithmeticException), omitted for
          ;; an ExceptionInfo — its message and ex-data carry the report — and
          ;; for a bare java.lang.Exception, as the reference does.
          (display "Unhandled exception" port)
          (let ((cn (jolt-ex-info-record-class-name v)))
            (unless (member cn '("clojure.lang.ExceptionInfo" "java.lang.Exception"))
              (display " (" port) (display (last-dot cn) port) (display ")" port)))
          ;; a throwable with no message (the JVM's bare IndexOutOfBoundsException())
          ;; ends the headline at its class rather than at a dangling ": "
          (let ((msg (jolt-ex-info-record-message v)))
            (unless (jolt-nil? msg)
              (display ": " port)
              (display (jolt-str-render-one msg) port)))
          (newline port)
          ;; The USER's ex-data, never jolt's. A diagnostic's position and kind
          ;; live in the :jolt.error namespace and are machinery: printing them
          ;; put the position in front of a reader who is told it again on the
          ;; next line, and BURIED the data a throwing macro actually attached —
          ;; (ex-info "m" {:orig true}) reported jolt's keys and no :orig.
          ;; JOLT_DIAG=edn is where the structured form belongs, and it still
          ;; emits it (cli-core.ss).
          (let* ((data0 (jolt-ex-info-record-data v))
                 (data (jolt-user-ex-data v)))
            (unless (or (jolt-nil? data)
                        ;; A map left empty only because jolt's own keys came out
                        ;; says nothing, so the line goes away. A thrower's own
                        ;; empty map still prints, which is what the reference
                        ;; shows for (ex-info "m" {}).
                        (and (pmap? data) (= 0 (jolt-count data))
                             (> (jolt-count data0) 0)))
              (display "  ex-data: " port) (display (jolt-pr-str data) port) (newline port)))
          (let ((cause (jolt-ex-info-record-cause v)))
            (when (condition? cause)
              (display "  cause: " port)
              (display (with-output-to-string (lambda () (display-condition cause))) port)
              (newline port))))
        (begin
          (display "Unhandled exception: " port)
          (display (if (condition? v) (with-output-to-string (lambda () (display-condition v))) (jolt-pr-str v)) port)
          (newline port)))))

;; Render the throwable, then its Clojure backtrace when one maps. The caller adds
;; any top-level source location (the runtime cli does; a built binary has none).
(define (jolt-report-throwable v0 port)
  ;; a load-file's CompilerException reports the throw it wraps (cli-core.ss)
  (define v (jolt-load-wrap-origin v0))
  (jolt-render-throwable v port)
  (let ((bt (jolt-backtrace-string v)))
    (when bt (display "  trace:\n" port) (display bt port))))

;; ---- #error print form (pr/pr-str) and toString (str) for ex-info records ----

;; Walk the cause chain of a jolt-ex-info-record, returning a list of cause entries
;; (innermost first). Each entry is a vector [class-name message data].
(define (jolt-error-via-chain rec)
  (let loop ((r rec) (acc '()))
    (let ((class-name (jolt-ex-info-record-class-name r))
          (msg (jolt-ex-info-record-message r))
          (data (jolt-ex-info-record-data r))
          (cause (jolt-ex-info-record-cause r)))
      (let ((new-acc (cons (vector class-name msg data) acc)))
        (if (jolt-ex-info-record? cause)
            (loop cause new-acc)
            (reverse new-acc))))))

;; Render a single :via entry as a string map.
(define (jolt-error-render-via-entry entry)
  (let* ((class-name (vector-ref entry 0))
         (msg (vector-ref entry 1))
         (data (vector-ref entry 2))
         (type-str (jolt-pr-str (jolt-symbol #f class-name)))
         (msg-str (jolt-pr-readable msg))
         (has-data (not (jolt-nil? data))))
    (string-append " {:type " type-str
                   " :message " msg-str
                   (if has-data (string-append " :data " (jolt-pr-readable data)) "")
                   " :at nil}")))

;; Render the :via chain list.
(define (jolt-error-render-via chain)
  (string-append "[" (jolt-str-join (map jolt-error-render-via-entry chain)) "]"))

;; #error print form for jolt-ex-info-records (pr/pr-str). Matches JVM shape:
;; #error {:cause <root-msg> :data {...} :via [{...}] :trace [[...]...]}
;; :trace is always [] here — frame records are only accessible during a throw.
(register-pr-arm! jolt-ex-info-record?
  (lambda (x)
    (let* ((chain (jolt-error-via-chain x))
           (root-cause (vector-ref (car (reverse chain)) 1))
           (data (jolt-ex-info-record-data x))
           (via-str (jolt-error-render-via chain)))
      (string-append "#error {\n :cause " (jolt-pr-readable root-cause)
                     (if (jolt-nil? data) "" (string-append "\n :data " (jolt-pr-readable data)))
                     "\n :via " via-str
                     "\n :trace []"
                     "}"))))

;; A throwable record's toString (str/print) is records-interop.ss's, which
;; both hosts load.

;; count on ex-info / host throwable records throws UnsupportedOperationException
;; matching JVM: "count not supported on this type: <SimpleClassName>"
(register-count-arm! jolt-ex-info-record?
  (lambda (coll)
    (jolt-throw (jolt-host-throwable "java.lang.UnsupportedOperationException"
                   (string-append "count not supported on this type: "
                                  (simple-class-name (jolt-ex-info-record-class-name coll)))))))
