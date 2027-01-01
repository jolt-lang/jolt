;; dce.ss — tree-shaking (jolt build --tree-shake): whole-program reachability DCE.
;;
;; Build one call graph over the re-emitted app + libraries AND the clojure.core
;; prelude, keep -main + every side-effecting top-level form + everything reachable
;; from those, drop the rest. Bails (keeps everything) if reachable code resolves a
;; var by name at runtime (eval/resolve/...), which a static graph can't follow —
;; unless a deps.edn vouches for that def (:jolt/tree-shake {:allow-dynamic […]}). Per
;; Stalin's rule, ANY reference — a call OR a value/#'x — keeps its target live, so a
;; fn passed to map or referenced as #'x is never dropped.
;;
;; Loaded by build.ss after the compiler image (needs jolt.ir/reduce-ir-children).
;; The records it consumes come from ei-emit-ns-records (app/libs) + dce-blob-records
;; (the prelude); both build the (dce-rec …) shape below.

;; --- the DCE record ---------------------------------------------------------
;; keep?: #t = a non-def form (side effect / registration) — always emitted, and its
;; refs are reachability roots. #f = a prunable def emitted only if fqn is reached.
;; fqn: "ns/name" of a prunable def, else #f. refs: "ns/name" strings it references.
;; str: the Scheme source to emit.
;; LOAD-REFS: what of the def runs at load -- see dce-def-load-refs. Optional, #f
;; when not given: keep records are roots anyway and prelude records are never
;; rooted by it.
(define (dce-rec keep? fqn refs str . load-refs)
  (vector keep? fqn refs str (and (pair? load-refs) (car load-refs)) #f #f))
;; A kept app form of namespace NS: only the diagnostics read NS, so a refusal
;; names where the form is rather than "<form>".
(define (dce-rec-kept-in refs str ns)
  (vector #t #f refs str #f #f ns))
;; A top-level form of namespace NS other than clojure.core (a defmethod, a
;; declare, a fn-form registration): it runs when NS loads, so it is kept, and
;; its refs are roots, only when NS is live -- required (an "ns:NS" ref) or
;; holding a reached def. See dce-reach.
(define (dce-rec-gated refs str ns)
  (vector #t #f refs str #f ns ns))
;; The namespace a record's form came from, when known (#f for the prelude's own).
(define (dce-rec-origin-ns r) (and (fx> (vector-length r) 6) (vector-ref r 6)))
;; How a diagnostic names a record: its def, else the namespace its form is in.
(define (dce-rec-label r)
  (or (dce-rec-fqn r)
      (let ((ns (dce-rec-origin-ns r)))
        (if ns (string-append "<a top-level form in " ns ">") "<form>"))))
(define (dce-rec-gate-ns r) (vector-ref r 5))
;; R with SITES, where its form makes the refs a diagnostic names: an alist of
;; ref to "file:line:col" (dce-diagnostic-sites).
(define (dce-rec-with-sites r sites)
  (if (null? sites)
      r
      (vector (dce-rec-keep? r) (dce-rec-fqn r) (dce-rec-refs r) (dce-rec-str r)
              (dce-rec-load-refs r) (dce-rec-gate-ns r) (dce-rec-origin-ns r) sites)))
;; REF as a diagnostic about R shows it, with its position when that is known.
(define (dce-rec-show-ref r ref)
  (let ((site (and (fx> (vector-length r) 7) (assoc ref (vector-ref r 7)))))
    (if site (string-append ref " (" (cdr site) ")") ref)))
(define (dce-rec-load-refs r) (vector-ref r 4))
(define (dce-rec-keep? r) (vector-ref r 0))
(define (dce-rec-fqn r)   (vector-ref r 1))
(define (dce-rec-refs r)  (vector-ref r 2))
(define (dce-rec-str r)   (vector-ref r 3))

;; --- reference extraction from IR -------------------------------------------
(define dce-kw-op   (keyword #f "op"))
(define dce-kw-var  (keyword #f "var"))
(define dce-kw-the-var (keyword #f "the-var"))
(define dce-kw-def  (keyword #f "def"))
(define dce-kw-ns   (keyword #f "ns"))
(define dce-kw-name (keyword #f "name"))
(define dce-reduce-children (var-deref "jolt.ir" "reduce-ir-children"))

;; "ns/name" of every var reference anywhere in an IR node, prepended to acc. Counts
;; a :var (call head or value) and a :the-var (#'x). Arg order (acc node) matches
;; reduce-ir-children's fold fn so it nests directly.
;; A BARE varargs binding -- [:string :int :&], babashka.ffi's form where each
;; call infers its own tail -- compiles a foreign-procedure for every new tail
;; shape at the CALL (java/ffi.ss ffi-varargs-compile), and petite cannot
;; compile one ("cannot compile foreign-procedure: compiler is not loaded").
;; The back end lowers the binding to direct Scheme calls, so no :var names
;; what it reaches; the ref is the host entry that does the compiling,
;; jolt.host/ffi-varargs-compile, which dce-compile-refs lists.
(define dce-kw-ffi-fn   (keyword #f "ffi-fn"))
(define dce-kw-argtypes (keyword #f "argtypes"))
(define dce-ffi-varargs-ref "jolt.host/ffi-varargs-compile")
(define (dce-ffi-bare-varargs? node)
  (let ((at (jolt-get node dce-kw-argtypes)))
    (and (not (jolt-nil? at))
         (> (jolt-count at) 0)
         (let ((last (jolt-peek at)))
           (and (string? last) (or (string=? last "&") (string=? last "varargs")))))))
;; A require the graph can READ is baked: every (require 'a.b) and every ns
;; form's clauses name their namespaces as constants, bld-require-closure walks
;; them into the binary, and the call no-ops at startup because the namespace
;; is already defined. A require whose argument is COMPUTED -- (require (symbol
;; nm)), a plugin loaded by name, (require ns :reload) over shipped source --
;; names a namespace the build never saw, so at run time it is a load from
;; source: the compiler, and code the static graph cannot follow. Same for
;; `use` and `load-libs`, and for `compile`, which recompiles unconditionally.
;; A built binary that did this worked in 0.8.6 because every binary carried
;; the compiler; with the verdict dropping it by default such a program died
;; at the require on "variable jolt-aot-capture-file is not bound" (the loader
;; refuses by name now, loader.ss ldr-need-compiler!, for the one way left to
;; get there: a wrong :allow-dynamic vouch). The ref is the host entry that
;; does the loading, jolt.host/load-namespace, which both lists carry.
(define dce-kw-invoke (keyword #f "invoke"))
(define dce-kw-args   (keyword #f "args"))
(define dce-kw-quote  (keyword #f "quote"))
(define dce-dynamic-load-ref "jolt.host/load-namespace")
(define dce-load-by-name-fns
  '("clojure.core/require" "clojure.core/use" "clojure.core/load-libs"))
(define (dce-static-arg? a)
  (let ((op (jolt-get a dce-kw-op)))
    (or (eq? op dce-kw-const) (eq? op dce-kw-quote))))
(define (dce-invoke-fqn node)
  (let ((f (jolt-get node dce-kw-fn)))
    (and (not (jolt-nil? f))
         (eq? (jolt-get f dce-kw-op) dce-kw-var)
         (string-append (jolt-get f dce-kw-ns) "/" (jolt-get f dce-kw-name)))))
(define (dce-loader-fqn? fqn)
  (or (string=? fqn "clojure.core/compile") (and (member fqn dce-load-by-name-fns) #t)))
;; An INVOKE of one of them is static when every argument is a constant (and
;; compile never is); the var in any other position -- (apply require specs),
;; (run! require nss), a value handed on -- is a load by a name the graph
;; cannot read, so it is dynamic wherever it is used.
(define (dce-dynamic-load? node)
  (let ((fqn (dce-invoke-fqn node)))
    (and fqn
         (dce-loader-fqn? fqn)
         (or (string=? fqn "clojure.core/compile")
             (let ((args (jolt-seq (jolt-get node dce-kw-args))))
               (and (not (jolt-nil? args))
                    (not (for-all dce-static-arg? (seq->list args)))))))))
;; "ns:<name>" for every symbol in a static load's constant argument -- the
;; namespace names, and harmlessly its aliases and :refer names too: an ns: ref
;; only matters for a namespace with gated forms.
(define (dce-ns-ref name) (string-append "ns:" name))
(define dce-kw-form (keyword #f "form"))
(define (dce-const-ns-refs v acc)
  (cond ((symbol-t? v) (cons (dce-ns-ref (symbol-t-name v)) acc))
        ((or (string? v) (keyword-t? v) (number? v) (char? v) (boolean? v) (jolt-nil? v)) acc)
        (else
         (let ((s (guard (e (#t jolt-nil)) (jolt-seq v))))
           (if (jolt-nil? s)
               acc
               (fold-left (lambda (a x) (dce-const-ns-refs x a)) acc (seq->list s)))))))
;; A record value in quoted data (a #ns.Rec{...} literal the reader built) is
;; rebuilt through its type's map->Rec by name (literals.clj emit-quoted-record),
;; which no :var node names, so the quote itself references that factory.
(define (dce-record-refs v acc)
  (if (or (symbol-t? v) (string? v) (keyword-t? v) (number? v) (char? v) (boolean? v) (jolt-nil? v))
      acc
      (let* ((dtag (hc-deftype-value-tag v))
             (factory (lambda (tag prefix)
                        (let ((i (let loop ((k (- (string-length tag) 1)))
                                   (if (char=? (string-ref tag k) #\.) k (loop (- k 1))))))
                          (string-append (substring tag 0 i) "/" prefix
                                         (substring tag (+ i 1) (string-length tag))))))
             (acc (cond ((jrec-record? v) (cons (factory (jrec-tag v) "map->") acc))
                        ((jolt-nil? dtag) acc)
                        (else (cons (factory dtag "->") acc))))
             ;; a deftype is no seq: walk its field values instead
             (s (if (jolt-nil? dtag)
                    (guard (e (#t jolt-nil)) (jolt-seq v))
                    (jolt-seq (hc-deftype-value-fields v)))))
        (if (jolt-nil? s)
            acc
            (fold-left (lambda (a x) (dce-record-refs x a)) acc (seq->list s))))))
;; The JVM spellings of a call by name reach the same vars and the same compiler
;; as the clojure.core fn they stand for, so each counts as that fn:
;; (Compiler/eval form), (Var/find sym), (Var/intern ns sym) and
;; (.findInternedVar ns sym). The class is matched on its simple name.
(define dce-kw-host-static (keyword #f "host-static"))
(define dce-kw-host-call   (keyword #f "host-call"))
(define dce-kw-class       (keyword #f "class"))
(define dce-kw-member      (keyword #f "member"))
(define dce-kw-method      (keyword #f "method"))
(define dce-host-by-name
  '(("Compiler/eval" . "clojure.core/eval")
    ("Var/find" . "clojure.core/find-var")
    ("Var/intern" . "clojure.core/intern")
    (".findInternedVar" . "clojure.core/ns-resolve")))
(define (dce-simple-class c)
  (let loop ((i (fx- (string-length c) 1)))
    (cond ((fx< i 0) c)
          ((char=? (string-ref c i) #\.) (substring c (fx+ i 1) (string-length c)))
          (else (loop (fx- i 1))))))
(define (dce-host-fqn node)
  (let* ((op (jolt-get node dce-kw-op))
         (k (cond ((eq? op dce-kw-host-static)
                   (string-append (dce-simple-class (jolt-get node dce-kw-class)) "/"
                                  (jolt-get node dce-kw-member)))
                  ((eq? op dce-kw-host-call)
                   (string-append "." (jolt-get node dce-kw-method)))
                  (else #f)))
         (e (and k (assoc k dce-host-by-name))))
    (and e (cdr e))))
(define (dce-collect-refs acc node)
  (let ((op (jolt-get node dce-kw-op)))
    (cond ((or (eq? op dce-kw-var) (eq? op dce-kw-the-var))
           (let ((fqn (string-append (jolt-get node dce-kw-ns) "/" (jolt-get node dce-kw-name))))
             (if (dce-loader-fqn? fqn)
                 (cons dce-dynamic-load-ref (cons fqn acc))
                 (cons fqn acc))))
          ((and (eq? op dce-kw-ffi-fn) (dce-ffi-bare-varargs? node))
           (dce-reduce-children dce-collect-refs (cons dce-ffi-varargs-ref acc) node))
          ((and (eq? op dce-kw-invoke) (dce-invoke-fqn node) (dce-loader-fqn? (dce-invoke-fqn node)))
           ;; the callee var is counted as itself, never as a dynamic load; the
           ;; arguments decide that, and are walked for what they reference
           (let ((acc (cons (dce-invoke-fqn node)
                            (if (dce-dynamic-load? node) (cons dce-dynamic-load-ref acc) acc))))
             (let ((args (jolt-seq (jolt-get node dce-kw-args))))
               (if (jolt-nil? args)
                   acc
                   ;; a static load names its namespaces: each is live (dce-reach)
                   (let ((acc (if (dce-dynamic-load? node)
                                  acc
                                  (fold-left (lambda (a arg)
                                               (dce-const-ns-refs (jolt-get arg dce-kw-form) a))
                                             acc (seq->list args)))))
                     (fold-left dce-collect-refs acc (seq->list args)))))))
          ((eq? op dce-kw-quote) (dce-record-refs (jolt-get node dce-kw-form) acc))
          ((dce-host-fqn node)
           => (lambda (fqn) (dce-reduce-children dce-collect-refs (cons fqn acc) node)))
          (else (dce-reduce-children dce-collect-refs acc node)))))

;; The fqn of a bare top-level def (the only prunable IR form), else #f.
(define (dce-def-fqn node)
  (and (eq? (jolt-get node dce-kw-op) dce-kw-def)
       (string-append (jolt-get node dce-kw-ns) "/" (jolt-get node dce-kw-name))))

;; Does this top-level def's init RUN code at load? A fn literal (every defn)
;; or a constant only binds; any other init -- a call, a let, an atom around a
;; fn -- executes when the namespace loads, so in a build that prunes nothing
;; it is a root of the compiler verdict (dce-needs-compiler?): what it calls,
;; and what it creates and may call later, are scanned. A defn whose BODY
;; evals is not one -- nothing runs until it is called, and the graph answers
;; whether it is. Evaluated metadata (^{:v (f)}) runs with the def, fn literal or
;; not; a fn in it (deftest's :test) only binds. The load-time values in a fn are
;; dce-def-load-refs' to count.
(define dce-kw-init  (keyword #f "init"))
(define dce-kw-fn    (keyword #f "fn"))
(define dce-kw-const (keyword #f "const"))
(define (dce-def-init-runs? node)
  (and (eq? (jolt-get node dce-kw-op) dce-kw-def)
       (let ((init (jolt-get node dce-kw-init))
             (meta (jolt-get node dce-kw-meta-expr)))
         (or (and (not (jolt-nil? init))
                  (let ((op (jolt-get init dce-kw-op)))
                    (not (or (eq? op dce-kw-fn) (eq? op dce-kw-const)))))
             (and (not (jolt-nil? meta)) (dce-runs-code? meta))))))
(define dce-kw-meta-expr (keyword #f "meta-expr"))
(define dce-inert-ops
  (map (lambda (n) (keyword #f n)) '("fn" "const" "quote" "var" "the-var" "regex")))
(define dce-literal-ops (map (lambda (n) (keyword #f n)) '("map" "vector" "set")))
(define (dce-runs-code? node)
  (let ((op (jolt-get node dce-kw-op)))
    (cond ((memq op dce-inert-ops) #f)
          ;; a ^String tag, resolved to its Class
          ((and (eq? op dce-kw-invoke)
                (equal? (dce-invoke-fqn node) "jolt.host/jolt-class-for"))
           #f)
          ((memq op dce-literal-ops)
           (dce-reduce-children (lambda (acc c) (or acc (dce-runs-code? c))) #f node))
          (else #t))))

;; What of the def (or macro expander) NODE runs at load: #t when its init or
;; metadata does; for one that only binds, the refs of the load-time values in its
;; fns, which run although nothing has called the fn; #f when there are none.
(define dce-kw-load-time-value (keyword #f "load-time-value"))
(define (dce-load-time-refs acc node)
  (if (eq? (jolt-get node dce-kw-op) dce-kw-load-time-value)
      (dce-collect-refs acc node)
      (dce-reduce-children dce-load-time-refs acc node)))
(define (dce-def-load-refs node)
  (or (dce-def-init-runs? node)
      (let ((refs (dce-load-time-refs '() node)))
        (and (pair? refs) refs))))

;; --- reference sets that gate the analysis ----------------------------------
;; A reference whose presence in reachable code forces keep-everything (the static
;; graph can't follow runtime name resolution).
(define dce-bail-refs
  '("clojure.core/eval" "clojure.core/resolve" "clojure.core/ns-resolve"
    "clojure.core/requiring-resolve" "clojure.core/find-var" "clojure.core/intern"
    "clojure.core/load-string" "clojure.core/load-file" "clojure.core/load-reader"
    "clojure.core/load" "jolt.host/eval-string" "jolt.host/load-string"
    ;; Reflective enumeration — a program that walks a namespace's var table at
    ;; runtime via ns-publics/ns-interns/&c finds vars invisible to the static
    ;; IR graph, so any such reference bails the shake.
    "clojure.core/ns-publics" "clojure.core/ns-interns" "clojure.core/ns-map"
    "clojure.core/ns-refers" "clojure.core/all-ns" "clojure.core/ns-aliases"
    ;; Restoring an image COMPILES the fn sources it carries, and a source can
    ;; name any core var — one the compiled program never reached, because the
    ;; inline pass spliced it away at every site. A shaken build restored an
    ;; image whose closure source called `update` and died on an unbound var
    ;; that its own compiled -main had used without a trace. So an image
    ;; restore is a bail, for the same reason eval is: the static graph cannot
    ;; see what the restored code will reference. (Writing an image is not —
    ;; see dce-compile-refs.) Named by the HOST entry points: jolt.image's
    ;; wrappers are one-line defns the inline pass splices into their callers,
    ;; after which only the host call is left in the caller's refs — and an
    ;; unspliced wrapper still reaches the host call through its own record.
    "jolt.host/image-read" "jolt.host/image-restore-world!"
    ;; A require/use/load-libs by a COMPUTED name, or `compile`: a load of source
    ;; the graph never saw (dce-dynamic-load?, above).
    "jolt.host/load-namespace"))

;; A reference that needs the analyzer/back end at runtime (compile-from-source). If
;; reachable code uses none of these, the compiler image is dropped from the binary —
;; an AOT app is fully compiled. (resolve doesn't need it: it is a var-table
;; lookup; a require of a baked ns no-ops, and a require the build could not
;; bake is a dce-dynamic-load ref.)
;;
;; NOTE: every CORE entry in dce-compile-refs (eval, load-string, …) is also a
;; dce-bail-ref -- the static graph cannot track what the compiler will compile,
;; and eval'd code may reference any core def a shaken prelude would be
;; missing -- so reaching one keeps the compiler AND everything else. The
;; converse does not hold: the two lists answer two questions. Bail is "can the
;; shake trust the graph"; compile is "does this program compile at run time".
;; Writing an image needs the fasl writer in scheme.boot and the back end's
;; munge-name; a bare varargs FFI binding compiles a foreign-procedure per tail
;; shape; Scheme text is eval'd by Chez. None of those resolve jolt vars by
;; name, so the APP half still shakes -- but the compiler image they keep is
;; direct-linked against the whole clojure.core (its own top-level forms run
;; core fns at boot: jolt.op-registry's `keep`), so the CORE is kept whole
;; (dce-shake). It once shook the core under a kept compiler and the binary
;; died at boot on the first pruned core var. A def :allow-dynamic vouches for
;; is spared the bail for a RESOLUTION ref and for a load by a COMPUTED name
;; (jolt.host/load-namespace, the one compile ref a vouch covers): a ref that
;; runs the compiler on code bails regardless, because eval'd code can name any
;; core var (dce-bail-scan). drop-compiler? is (and (not bail) (not
;; needs-compiler)): a bail keeps the compiler too, since a requiring-resolve
;; may load and compile source at runtime.
(define dce-compile-refs
  '("clojure.core/eval" "clojure.core/load-string" "clojure.core/load-file"
    "clojure.core/load-reader" "clojure.core/load"
    ;; load-string without its *ns* binding, for a REPL's own entries, and
    ;; load-string itself by its host name
    "jolt.host/eval-string" "jolt.host/load-string"
    ;; Images. Restoring one compiles the fn SOURCES it carries (state-image.ss
    ;; image-compile-eval-seam), so a program that reads one back needs the
    ;; compiler as surely as one that evals; and WRITING one goes through the
    ;; fasl writer ($write-fasl-bytevectors), which lives in scheme.boot — the
    ;; compiler kernel a dropped build boots without. Named by the HOST entry
    ;; points (see the image note in dce-bail-refs for why not the wrappers).
    ;; Every build decides now, not only a shaken one, so these are what keep
    ;; the compiler resident for an image-using program.
    "jolt.host/image-read" "jolt.host/image-write!"
    "jolt.host/image-dump-world!" "jolt.host/image-restore-world!"
    ;; Scheme text evaluated at run time (jolt.scheme/eval-string); proc is a
    ;; top-level lookup and lives in the runtime half, so it is not one.
    "jolt.host/scheme-eval-string"
    ;; the bare varargs FFI binding, see dce-collect-refs
    "jolt.host/ffi-varargs-compile"
    ;; a require/use/load-libs by a computed name, or `compile` -- a load from
    ;; source at run time, see dce-collect-refs
    "jolt.host/load-namespace"))

;; clojure.core fns the runtime .ss shims reference by name (via var-deref) — they
;; aren't visible in the IR call graph, so seed them as roots. (Found by grepping the
;; runtime shims; run-dce-refs.ss's core-root guard now keeps this list honest — a
;; new shim reference that isn't here fails that gate instead of shipping a prunable
;; var a tree-shaken app dereferences at runtime.)
(define dce-runtime-core-roots
  '("clojure.core/identity" "clojure.core/isa?" "clojure.core/line-seq"
    "clojure.core/make-hierarchy" "clojure.core/read" "clojure.core/read-string"
    "clojure.core/read+string" "clojure.core/realized?" "clojure.core/reset!"
    ;; the reader's metadata on a reference (reader.ss rdr-attach-meta)
    "clojure.core/reset-meta!"
    ;; post-prelude's read-line wrapper routes a host reader in *in* to its own
    ;; readLine and closes over the overlay version for the reify reader
    "clojure.core/read-line"
    ;; the LispReader$StringReader shim (host-static-methods.ss) pulls the literal
    ;; off the reader it is handed, a line at a time, through the IReader method
    "clojure.core/-read-line"
     ;; post-prelude taxonomy wrappers close over the overlay versions
     "clojure.core/ifn?" "clojure.core/seqable?"
     ;; post-prelude's coll? (deftype and reify collections) closes over the
     ;; overlay version too
     "clojure.core/coll?"
     ;; post-prelude's native sequential? closes over the overlay version for
     ;; the exotic-value fallback
     "clojure.core/sequential?"
     ;; …and its native counted? does the same for sorted colls, records and
     ;; deftypes that declare clojure.lang.Counted
     "clojure.core/counted?"
    ;; the on-demand evaluator (ondemand.ss) calls these by name for a catch of
    ;; a host class and a deftype's set! of a mutable field
    "clojure.core/__catch-broad?" "clojure.core/__deftype-slot-set!"
    ;; the fn print form wraps the overlay __print1
    "clojure.core/__print1"
    ;; load-reader (compile-eval.ss) drains its reader through slurp
    "clojure.core/slurp"
    ;; the multimethod dispatch cache resolves the hierarchy value per call
    ;; (mm-current-hierarchy, multimethods.ss); mm-prefers? walks parents
    "clojure.core/global-hierarchy" "clojure.core/parents"
    ;; the readable printer consults print-method for a value with a user method
    ;; (io-streams.ss user-print-method), so it must survive tree-shaking
    "clojure.core/print-method"
    ;; find's call sites lower to jolt-find2 (host-table.ss), which answers for a
    ;; native map itself and resolves find-other by name for every other type — so
    ;; an app that only ever calls find has no IR edge to it
    "clojure.core/find-other"
    ;; java.util.TreeMap (java/tree-map.ss) makes its tree's sorted map with
    ;; sorted-map-by; rt.ss names the comparison fns by name
    "clojure.core/sorted-map-by"
    "clojure.core/<" "clojure.core/<=" "clojure.core/>" "clojure.core/>="
    ;; PersistentTreeMap/EMPTY and PersistentTreeSet/EMPTY (host-static-methods.ss)
    ;; make their value with these, by name, on first read
    "clojure.core/sorted-map" "clojure.core/sorted-set"
    ;; the Persistent*/create statics (host-static-methods.ss) build with these
    "clojure.core/sorted-set-by" "clojure.core/into" "clojure.core/map?"
    ;; the printer hands each value to print-dup under *print-dup* (io-streams.ss)
    "clojure.core/print-dup"
    ;; FileTime.from(Instant) (nio-file.ss) reads the Instant's epoch millis
    ;; through inst-ms, so fs/set-last-modified-time with an Instant needs it
    "clojure.core/inst-ms"))

;; Defs of other namespaces that the runtime .ss shims call by name, per
;; namespace. Such a namespace is not in every program, so its defs are not
;; roots of every shake: dce-build-graph gates them on the namespace, and once
;; it is live (dce-reach) they are roots. A shake that pruned one made the shim's
;; call raise "Attempting to call unbound fn": process.ss closing a child's pipe
;; with cancel!, >!! on a port of the program's own. run-dce-refs.ss checks that
;; every shim reference outside clojure.core is listed here or exempt there.
;; The fixpoint does not see these calls either, so dce-wp-by-name leaves their
;; params untyped.
(define dce-runtime-gated-roots
  '(;; process.ss takes the poller as loaded once wait-ready is bound
    ("jolt.io-poller"
     "jolt.io-poller/wait-ready" "jolt.io-poller/cancel!" "jolt.io-poller/forget!")
    ;; async.ss: a port or Handler that is not a native channel's
    ("clojure.core.async"
     "clojure.core.async/__custom-put!" "clojure.core.async/__custom-put!!"
     "clojure.core.async/__custom-take!" "clojure.core.async/__custom-take!!"
     "clojure.core.async/__custom-offer!" "clojure.core.async/__custom-poll!")
    ("clojure.core.async.impl.protocols"
     "clojure.core.async.impl.protocols/close!"
     "clojure.core.async.impl.protocols/active?"
     "clojure.core.async.impl.protocols/blockable?"
     "clojure.core.async.impl.protocols/__claim-handler"
     "clojure.core.async.impl.protocols/__claim-handler-pair"
     "clojure.core.async.impl.protocols/__same-handler-lock?")
    ;; nio-file.ss: FileTime/from of an Instant
    ("jolt.time.instant" "jolt.time.instant/inst?" "jolt.time.instant/inst-nanos")
    ;; clojure.edn/read over a host reader (post-prelude.ss, io.ss)
    ("clojure.edn"
     "clojure.edn/read" "clojure.edn/read-string" "clojure.edn/edn->value")
    ;; a PrintWriter over pprint's own writer (host-static-classes.ss)
    ("clojure.pprint" "clojure.pprint/-write")
    ;; post-prelude-str.ss wraps the overlay version
    ("clojure.string" "clojure.string/replace")))

;; --- reading a minted blob (prelude.ss) into records ------------------------
;; The prelude is a flat list of (guard CLAUSE (def-var! "ns" "name" V)) forms (+ the
;; occasional side-effecting init). Read each with Chez `read` so it joins the graph
;; instead of being baked wholesale: a def-var! is a prunable node whose core->core
;; edges are the (var-deref/jolt-var "ns" "name") calls in V; any other form is
;; non-prunable (kept, refs are roots).
(define (dce-unwrap form)
  (if (and (pair? form) (eq? (car form) 'guard) (pair? (cddr form))) (caddr form) form))

;; The seed is minted direct-linked: a core def binds jv$<fqn> and a core->core
;; call is that SYMBOL, not a (var-deref "ns" "nm") literal. This maps each
;; such symbol to its "ns/name", filled by dce-blob-records from the
;; (def-var-linked! "ns" "nm" 'jv$… …) forms before any record's refs are
;; read, so a direct call is an edge exactly as a var-routed one is. Process
;; global, like the records it describes; refilled on every read of the blob.
(define dce-linked-syms (make-eq-hashtable))
(define (dce-linked-fqn x)
  (and (symbol? x) (hashtable-ref dce-linked-syms x #f)))
(define (dce-note-linked! form)
  (when (and (pair? form) (eq? (car form) 'def-var-linked!)
             (pair? (cdr form)) (string? (cadr form))
             (pair? (cddr form)) (string? (caddr form))
             (pair? (cdddr form)) (pair? (cadddr form))
             (eq? (car (cadddr form)) 'quote) (pair? (cdr (cadddr form)))
             (symbol? (cadr (cadddr form))))
    (hashtable-set! dce-linked-syms (cadr (cadddr form))
                    (string-append (cadr form) "/" (caddr form)))))

;; "ns/name" of every (var-deref "ns" "nm"), (jolt-var "ns" "nm"), or
;; (var-cell-lookup "ns" "nm") literal in a read form, and of every linked jv$
;; symbol, inserted into ht.
(define (dce-sexp-refs-into! form ht)
  (cond
    ((and (pair? form) (memq (car form) '(var-deref jolt-var var-cell-lookup))
          (pair? (cdr form)) (string? (cadr form)) (pair? (cddr form)) (string? (caddr form)))
     (hashtable-set! ht (string-append (cadr form) "/" (caddr form)) #t))
    ((pair? form)
     (dce-sexp-refs-into! (car form) ht)
     (dce-sexp-refs-into! (cdr form) ht))
    ((dce-linked-fqn form) => (lambda (fqn) (hashtable-set! ht fqn #t)))))

;; List-accumulating variant, still live: the round-trip scan below (and the
;; run-dce-refs gate) consume it. dce-sexp-refs-into! is the hash-set fast path.
(define (dce-sexp-refs form acc)
  (cond
    ((and (pair? form) (memq (car form) '(var-deref jolt-var var-cell-lookup))
          (pair? (cdr form)) (string? (cadr form)) (pair? (cddr form)) (string? (caddr form)))
     (cons (string-append (cadr form) "/" (caddr form)) acc))
    ((pair? form) (dce-sexp-refs (cdr form) (dce-sexp-refs (car form) acc)))
    ((dce-linked-fqn form) => (lambda (fqn) (cons fqn acc)))
    (else acc)))

;; All "ns/name" refs a text scan of an emitted Scheme string carries, deduped via
;; hash set. Read every top-level form and fold dce-sexp-refs-into!.
(define (dce-sexp-refs-str str)
  (let ((p (open-input-string str))
        (ht (make-hashtable string-hash string=?)))
    (let loop ()
      (let ((form (read p)))
        (unless (eof-object? form)
          (dce-sexp-refs-into! form ht)
          (loop))))
    (vector->list (hashtable-keys ht))))

;; Refs an app record roots: the IR walk (every :var/:the-var node) UNIONED with the
;; text scan of its emitted Scheme. The IR walk is structural truth for compiled
;; Clojure; the text scan defends a var-deref the back end emits outside a :var node
;; (a macro splicing raw scheme, or a future emit path) that the IR walk would miss
;; but the prelude's text scan catches.
(define (dce-app-refs ir str)
  (append (dce-collect-refs '() ir) (dce-sexp-refs-str str)))

;; The (def-var! "ns" "name" …) / (def-var-with-meta! …) form a prelude record
;; defines, or #f for a non-def form. A def whose value holds anonymous fn
;; literals is minted as (begin (image-register-fn-form! ...)... (def-var...)) --
;; one source registration per literal first, then the def; a literal with no
;; source rendering keeps its quoted construction, a (let* <quote pool> ...)
;; around the registrations -- so look through exactly those shapes. Read as a non-def form, every such def (138 of the 685
;; prelude defs) was an unprunable root, and two of them, clojure.repl/find-doc
;; and apropos, reference all-ns, ns-interns and ns-publics: every --tree-shake
;; build bailed from the commit that made core's literals register (7d11cfed,
;; 0.7.29), whatever the app did.
;; Any other begin (a defrecord's several defs, a def-var-plain! group) stays a
;; keep form as before: a record carries one fqn, and pruning several defs
;; under one of their names is unsound.
;; A direct-linked seed def (bootstrap.ss) is minted as
;;   (begin [(image-register-fn-form! ...)... | (let* <quote pool> (image-register-fn-form! ...)...)]
;;          (define jv$ns/name <init>)
;;          (def-var-linked! "ns" "name" 'jv$ns/name jv$ns/name (lambda (v) (set! jv$ns/name v)) meta)
;;          [(jolt-register-variadic! n jv$ns/name)])
;; — the same single-fqn def, so it prunes under that name too. The walk below
;; admits exactly these siblings, in this order; any other begin stays a keep form.
(define (dce-def-var-form b)
  (define (def-var-form? x)
    (and (pair? x) (memq (car x) '(def-var! def-var-with-meta! def-var-plain! def-var-linked!))
         (pair? (cdr x)) (string? (cadr x))
         (pair? (cddr x)) (string? (caddr x))))
  (define (headed? x head) (and (pair? x) (eq? (car x) head)))
  (define (linked-define? x)
    (and (headed? x 'define) (pair? (cdr x)) (symbol? (cadr x))
         (let ((s (symbol->string (cadr x))))
           (and (fx>= (string-length s) 3) (string=? (substring s 0 3) "jv$")))))
  (define (trailing-ok? xs)
    (or (null? xs)
        (and (headed? (car xs) 'jolt-register-variadic!) (trailing-ok? (cdr xs)))))
  (cond
    ((def-var-form? b) b)
    ((headed? b 'begin)
     (let* ((xs (cdr b))
            (xs (let skip ((xs xs))
                  (if (and (pair? xs)
                           (or (headed? (car xs) 'image-register-fn-form!)
                               (headed? (car xs) 'let*)))
                      (skip (cdr xs))
                      xs)))
            (xs (if (and (pair? xs) (linked-define? (car xs))) (cdr xs) xs)))
       (and (pair? xs) (def-var-form? (car xs)) (trailing-ok? (cdr xs))
            (car xs))))
    (else #f)))

;; --- prelude form classification ----------------------------------------------
;; Ops whose only effect is on the one var they name.
(define dce-var-attached-ops
  '(set-var-meta! declare-var! mark-macro! jv$clojure.core/attach-core-doc-meta!))
;; FORM's statements: the body of its guard, with nested begins flattened.
(define (dce-statements form)
  (let flat ((xs (if (and (pair? form) (eq? (car form) 'guard) (pair? (cdr form)))
                     (cddr form)
                     (list form))))
    (cond ((null? xs) '())
          ((and (pair? (car xs)) (eq? (caar xs) 'begin))
           (append (flat (cdar xs)) (flat (cdr xs))))
          (else (cons (car xs) (flat (cdr xs)))))))
;; A call through a linked var's jv$ binding is emitted through a local (backend
;; calls.clj linked-call):
;;   (let ((_lp$N jv$f) (_la$M <operand>) ...)
;;     (if (#3%procedure? _lp$N) (_lp$N a ...) (jolt-invoke _lp$N a ...)))
;; Read back as the plain (jv$f operand ...) it stands for, each _la$ temp
;; replaced by the operand it binds, so a doc-metadata form is still seen as
;; attaching to its one var. Any other form comes back unchanged.
(define (dce-unlink-call x)
  (define (prefixed? s pre)
    (and (symbol? s)
         (let ((t (symbol->string s)))
           (and (fx>= (string-length t) (string-length pre))
                (string=? (substring t 0 (string-length pre)) pre)))))
  (define (binding? b) (and (pair? b) (pair? (cdr b)) (null? (cddr b)) (symbol? (car b))))
  (or (and (pair? x) (eq? (car x) 'let)
           (pair? (cdr x)) (list? (cadr x)) (pair? (cadr x)) (for-all binding? (cadr x))
           (pair? (cddr x)) (null? (cdddr x))
           (let* ((binds (cadr x)) (p (caar binds)) (callee (cadar binds)) (body (caddr x)))
             (and (prefixed? p "_lp$") (prefixed? callee "jv$")
                  (list? body) (= (length body) 4) (eq? (car body) 'if)
                  (list? (caddr body)) (eq? (car (caddr body)) p)
                  (cons callee
                        (map (lambda (a)
                               (let ((b (and (prefixed? a "_la$") (assq a (cdr binds)))))
                                 (if b (cadr b) a)))
                             (cdr (caddr body)))))))
      x))
(define (dce-var-op-target x0 ops)
  (define x (dce-unlink-call x0))
  (and (pair? x) (memq (car x) ops)
       (pair? (cdr x)) (string? (cadr x)) (pair? (cddr x)) (string? (caddr x))
       (string-append (cadr x) "/" (caddr x))))
;; "ns/name" when every statement of FORM only attaches to that one var (its doc
;; metadata, its declaration, its macro flag): such a form lives or dies with
;; the var, as its def does. Without this, clojure.core's docstrings were kept
;; for every var a shake dropped (295KB of prelude source).
(define (dce-var-attached-fqn form)
  (let ((xs (dce-statements form)))
    (and (pair? xs)
         (let ((t (dce-var-op-target (car xs) dce-var-attached-ops)))
           (and t (for-all (lambda (x) (equal? (dce-var-op-target x dce-var-attached-ops) t)) (cdr xs))
                t)))))
;; The namespace FORM was compiled in, when it says: the ns of a fn form it
;; registers, else of the first var it defines or attaches to; #f when none.
(define dce-ns-ops (append '(def-var! def-var-with-meta! def-var-plain! def-var-linked!) dce-var-attached-ops))
(define (dce-find-pair x pred)
  (and (pair? x)
       (if (pred x)
           x
           (let loop ((ys x))
             (and (pair? ys)
                  (or (dce-find-pair (car ys) pred) (loop (cdr ys))))))))
;; With neither, REFS decide: a form that reaches into exactly one namespace
;; besides clojure.core belongs to it -- pprint's
;; (alter-var-root #'*print-pprint-dispatch* (constantly simple-dispatch))
;; names no def of its own, and kept as core's it rooted all of pprint.
(define (dce-refs-ns refs)
  (let ((nss (fold-left (lambda (acc r)
                          (let ((ns (dce-fqn-ns r)))
                            (if (and ns (not (string=? ns "clojure.core")) (not (member ns acc)))
                                (cons ns acc)
                                acc)))
                        '() refs)))
    (and (= (length nss) 1) (car nss))))
(define (dce-form-ns form refs)
  (let ((reg (dce-find-pair form
               (lambda (x) (and (eq? (car x) 'image-register-fn-form!)
                                (list? x) (fx>= (length x) 4) (string? (cadddr x)))))))
    (if reg
        (cadddr reg)
        (let ((op (dce-find-pair form (lambda (x) (dce-var-op-target x dce-ns-ops)))))
          (if op (cadr (dce-unlink-call op)) (dce-refs-ns refs))))))
;; One prelude FORM as a DCE record: a def is prunable by its var; a form that
;; only attaches to one var is prunable by that var; another namespace's
;; top-level form is gated on the namespace (dce-rec-gated); the rest
;; (clojure.core's own effects) is always kept.
(define (dce-blob-form-record form)
  (let ((b (dce-unwrap form))
        (str (with-output-to-string (lambda () (write form))))
        (refs (dce-sexp-refs form '())))
    (let ((d (dce-def-var-form b)))
      (cond
        (d (dce-rec #f (string-append (cadr d) "/" (caddr d)) refs str))
        ((dce-var-attached-fqn form) => (lambda (fqn) (dce-rec #f fqn refs str)))
        (else
         (let ((ns (dce-form-ns form refs)))
           (if (and ns (not (string=? ns "clojure.core")))
               (dce-rec-gated refs str ns)
               (dce-rec #t #f refs str))))))))

;; str re-serializes the read form (compiled identically; comments/whitespace are
;; irrelevant).
(define (dce-blob-records path)
  ;; bld-source-string (build.ss) reads the embedded copy when running from a
  ;; self-contained jolt, else the file on disk — so tree-shake works with no
  ;; jolt checkout present. Forward ref: build.ss loads after this file.
  (call-with-port (open-input-string (bld-source-string path))
    (lambda (p)
      ;; two passes: every linked symbol is known before any record's refs are
      ;; read, or a call to a def minted LATER in the blob would be no edge
      (let ((forms (let rd ((acc '()))
                     (let ((form (read p)))
                       (if (eof-object? form) (reverse acc) (rd (cons form acc)))))))
        (hashtable-clear! dce-linked-syms)
        (for-each (lambda (form)
                    (let ((b (dce-unwrap form)))
                      (when (pair? b) (for-each dce-note-linked! (if (eq? (car b) 'begin) (cdr b) (list b))))))
                  forms)
      (let loop ((acc '()) (forms forms))
        (let ((form (if (null? forms) (eof-object) (car forms))))
          (if (eof-object? form)
              (reverse acc)
              (let ((r (dce-blob-form-record form)))
                ;; the shaken prelude is this re-serialization — a datum that
                ;; does not round-trip (shared structure, unwritable value)
                ;; would silently corrupt clojure.core, so prove it reads back
                ;; identical before using it.
                (unless (equal? form (with-input-from-string (dce-rec-str r) read))
                  (error 'jolt-build
                         "tree-shake: a prelude form does not round-trip through write/read"
                         (if (pair? form) (car form) form)))
                (loop (cons r acc) (cdr forms))))))))))

;; A reader fn reached ONLY via runtime (read-string "#my/tag ..") resolves through
;; *data-readers* var-deref — invisible to the IR graph. The baked *data-readers* map
;; is the source of truth: it carries every reader-fn symbol whether registered via a
;; data_readers.{clj,cljc} file OR programmatically (alter-var-root), so every symbol
;; in the live map is a root. The source scan below additionally roots a reader whose
;; ns failed to load (its symbol still in data_readers.clj, unresolved at bake time).
(define (dce-reader-sym-roots tbl roots)
  (if (not (pmap? tbl)) roots
      (pmap-fold tbl
        (lambda (k v a)
          (if (symbol-t? v)
              (let ((ns-part (symbol-t-ns v)) (nm-part (symbol-t-name v)))
                (if (and ns-part (not (jolt-nil? ns-part)) nm-part)
                    (cons (string-append ns-part "/" nm-part) a)
                    a))
              a))
        roots)))

(define (dce-data-reader-roots)
  (let ((roots (dce-reader-sym-roots (var-deref "clojure.core" "*data-readers*") '())))
    (for-each
      (lambda (root)
        (let ((paths (map (lambda (e) (string-append root "/data_readers" e))
                          ldr-source-exts)))
          (for-each (lambda (path)
            (when (file-exists? path)
              (let ((src (read-file-string path)))
                (guard (e (#t #f))
                  (let-values (((m j) (rdr-read-form src 0 (string-length src))))
                    (when (pmap? m)
                      (set! roots (dce-reader-sym-roots m roots))))))))
            paths)))
      (get-source-roots))
    roots))

;; --- the shake: graph -> reachable -> bail check -> partition ----------------
;; edges: fqn -> refs (prunable defs only). roots: -main + the runtime-core roots +
;; every non-def form's refs.
;; A callee the inline pass spliced is KEPT even when nothing calls it any more.
;; Splicing removes the last reference to a fn whose every call site was inlined,
;; so the graph walk below would prune its def -- and the def's record carries the
;; (jolt-register-source! …) that maps an inlined frame back to ns/name
;; (file:line). Without this a --tree-shake binary printed one frame where the
;; unshaken build printed three (jolt-o13s). The kept def is bounded by the inline
;; budget, so the size this costs is small and the alternative is a trace that
;; silently loses frames the same build shows without --tree-shake.
;;
;; Kept, but not a ROOT of the bail scan. A spliced callee that no remaining
;; reference reaches is code that never runs: its call sites are all copies now.
;; Rooting it treated its references as reachable code, so a helper the inline
;; pass had spliced — core.async's go-macro walkers, which call `resolve` while
;; expanding a go body — bailed the shake of a program that never expands a go
;; form. dce-build-graph therefore returns the spliced set apart from the roots:
;; dce-live-sets closes over roots for what runs, the bail scan's question, and
;; over roots plus the spliced set for what the binary keeps, so a kept callee's
;; load-time var lookups still find every def they name.
;; inline-spliced-fqns is host-contract.ss; loaded well before build.ss loads this.
;; A gated record's refs are not roots here: they go into GATED, ns -> refs,
;; for dce-reach to add once the namespace is live. dce-runtime-gated-roots
;; start GATED the same way.
(define (dce-build-graph records entry-main)
  (let ((edges (make-hashtable string-hash string=?))
        (gated (make-hashtable string-hash string=?))
        (roots (append (dce-data-reader-roots)
                       (cons entry-main dce-runtime-core-roots))))
    (for-each (lambda (e) (hashtable-set! gated (car e) (cdr e)))
              dce-runtime-gated-roots)
    (for-each (lambda (r)
                (cond
                  ((dce-rec-gate-ns r)
                   => (lambda (ns)
                        (hashtable-update! gated ns
                          (lambda (old) (append (dce-rec-refs r) old)) '())))
                  ((dce-rec-keep? r)
                   (set! roots (append (dce-rec-refs r) roots)))
                  (else
                   (hashtable-update! edges (dce-rec-fqn r)
                     (lambda (old) (append (dce-rec-refs r) old))
                     '()))))
              records)
    (values edges roots (inline-spliced-fqns) gated)))

;; Closure of roots over edges -> a reached set (hashtable fqn -> #t). The append
;; copies only the visited node's OWN edge list and shares (cdr work) — append
;; copies every argument but its last — so the walk is O(V+E) total. New work
;; goes in front, so the order is depth-first; order is irrelevant to the closure.
;; Linearity is pinned by the scaling check in run-dce-refs.ss.
(define (dce-reachable edges roots)
  (let ((reached (make-hashtable string-hash string=?)))
    (let dfs ((work roots))
      (unless (null? work)
        (let ((fq (car work)))
          (if (hashtable-ref reached fq #f)
              (dfs (cdr work))
              (begin (hashtable-set! reached fq #t)
                     (dfs (append (or (hashtable-ref edges fq #f) '()) (cdr work))))))))
    reached))

;; The reach with namespace gating: a namespace with gated forms is live when
;; an "ns:NS" ref is reached (a require names it) or a def in it is, and then
;; its gated refs are roots too -- to a fixpoint, since they reach further. A
;; live namespace is recorded in the answer as its "ns:NS" key, which is what
;; dce-rec-reached? reads for a gated record.
(define (dce-fqn-ns fqn)
  (let loop ((i 0))
    (cond ((fx= i (string-length fqn)) #f)
          ((char=? (string-ref fqn i) #\/) (substring fqn 0 i))
          (else (loop (fx+ i 1))))))
(define (dce-ns-ref-ns k)
  (and (fx> (string-length k) 3) (string=? (substring k 0 3) "ns:") (substring k 3 (string-length k))))
(define (dce-reach edges roots gated)
  (let loop ((roots roots) (live '()))
    (let* ((reached (dce-reachable edges roots))
           (new (fold-left
                  (lambda (acc k)
                    (let ((ns (or (dce-ns-ref-ns k) (dce-fqn-ns k))))
                      (if (and ns (hashtable-contains? gated ns)
                               (not (member ns live)) (not (member ns acc)))
                          (cons ns acc)
                          acc)))
                  '() (vector->list (hashtable-keys reached)))))
      (if (null? new)
          (begin
            (for-each (lambda (ns) (hashtable-set! reached (dce-ns-ref ns) #t)) live)
            reached)
          (loop (fold-left (lambda (rs ns) (append (hashtable-ref gated ns '()) rs)) roots new)
                (append new live))))))

;; What RECORDS run and what a shaken binary keeps, as (values runs kept). KEPT
;; is RUNS plus the spliced callees, closed over what they reference. Such a
;; callee is never called, but a def it references is emitted with it, and an
;; init that runs code runs at load like any other: those inits are in RUNS too.
(define (dce-live-sets records entry-main)
  (let*-values (((edges roots spliced gated) (dce-build-graph records entry-main))
                ((reached) (dce-reach edges roots gated)))
    (if (null? spliced)
        (values reached reached)
        (let* ((kept (dce-reach edges (append spliced roots) gated))
               (inits (filter (lambda (fqn) (and (hashtable-ref kept fqn #f)
                                                 (not (hashtable-ref reached fqn #f))))
                              (dce-app-init-roots records))))
          (values (if (null? inits) reached (dce-reach edges (append inits roots) gated))
                  kept)))))

(define (dce-rec-reached? r reached)
  (cond ((dce-rec-gate-ns r) => (lambda (ns) (hashtable-ref reached (dce-ns-ref ns) #f)))
        ((dce-rec-keep? r) #t)
        (else (hashtable-ref reached (dce-rec-fqn r) #f))))

;; Scan the KEPT records: does any resolve a var at runtime (bail), and does any need
;; the compiler? Returns (values bail? bail-why bail-hint needs-compiler?). bail-why
;; is up to 6 DISTINCT (def . bail-ref) pairs for the diagnostic — distinct because
;; dce-app-refs unions an IR walk with a text scan, so one call is usually two refs,
;; and each line printed twice. bail-hint is every distinct def that bailed
;; (uncapped, first-seen order) for the paste-ready key. Uses hash sets for O(1)
;; membership instead of O(n*m) linear scans over the lists.
;;
;; allow: "ns/name" strings from deps.edn :jolt/tree-shake {:allow-dynamic […]} —
;; callers pass the union of the app's and every library's; a list, '() when
;; nothing is declared, never #f. A def in the set is skipped by BOTH scans: the
;; author is asserting its lookup never runs in the built binary (or names only
;; vars the graph keeps anyway), and a site that never runs needs no compiler
;; either. Nothing is kept on an allowed def's behalf — it enters the graph
;; exactly as before, and the scan is the only place the set is consulted. A
;; top-level non-def form has no fqn and cannot be allowed by name. The fqn to
;; allow is the def the ref ended up IN — after the inline pass that is the
;; caller of a spliced helper, not the helper — which is why the hint prints the
;; name rather than leaving it to the reader to derive.
(define (dce-bail-scan records reached allow)
  (let ((bail #f) (why '()) (hint '()) (needs-compiler #f) (compile-why '())
        (bail-ht (make-hashtable string-hash string=?))
        (compile-ht (make-hashtable string-hash string=?))
        (allow-ht (make-hashtable string-hash string=?)))
    (for-each (lambda (b) (hashtable-set! bail-ht b #t)) dce-bail-refs)
    (for-each (lambda (c) (hashtable-set! compile-ht c #t)) dce-compile-refs)
    (for-each (lambda (a) (hashtable-set! allow-ht a #t)) allow)
    (for-each
      (lambda (r)
        (let ((fqn (dce-rec-fqn r)))
          (when (dce-rec-reached? r reached)
            ;; :allow-dynamic vouches for a RESOLUTION the graph cannot follow
            ;; (resolve, requiring-resolve, ns-publics ...) and for a load by a
            ;; COMPUTED name (jolt.host/load-namespace): both are the one
            ;; assertion that the site never runs in the binary, or names only
            ;; what the build baked, and spec.gen's dynaload is exactly that
            ;; pair in one def -- a vouch that covered its resolve but not its
            ;; require bailed again on the key its own hint had printed. It
            ;; cannot vouch for a ref that RUNS the compiler on code -- eval,
            ;; load-string, an image restore -- because the compiler image is
            ;; direct-linked against the whole core and cannot run over a
            ;; shaken one (an allowed eval used to shake, and died on a pruned
            ;; core def inside the compiler). So an allowed def bails on those
            ;; still, and a def whose bail includes one gets no hint at all,
            ;; whatever else it references: a key that names it would not
            ;; proceed.
            (let* ((allowed? (and fqn (hashtable-ref allow-ht fqn #f)))
                   (refs (dce-rec-refs r))
                   ;; a bail ref no vouch covers
                   (blocks? (lambda (ref)
                              (and (hashtable-ref bail-ht ref #f)
                                   (hashtable-ref compile-ht ref #f)
                                   (not (string=? ref dce-dynamic-load-ref)))))
                   (hintable? (and fqn (not (ormap blocks? refs)))))
              (for-each (lambda (ref)
                          (when (and (hashtable-ref bail-ht ref #f)
                                     (or (not allowed?) (blocks? ref)))
                            (set! bail #t)
                            (let ((pair (cons (dce-rec-label r) (dce-rec-show-ref r ref))))
                              (when (and (< (length why) 6) (not (member pair why)))
                                (set! why (cons pair why))))
                            (when (and hintable? (not (member fqn hint)))
                              (set! hint (cons fqn hint)))))
                        refs)
              ;; the vouched load is the one compile ref a vouch spares: a site
              ;; that never runs needs no compiler. Every other compile ref
              ;; keeps it, vouched or not.
              (for-each (lambda (ref)
                          (when (and (hashtable-ref compile-ht ref #f)
                                     (not (and allowed? (string=? ref dce-dynamic-load-ref))))
                            (set! needs-compiler #t)
                            ;; named in the shake's diagnostic, like a bail's why
                            (let ((pair (cons (dce-rec-label r) (dce-rec-show-ref r ref))))
                              (when (and (< (length compile-why) 6) (not (member pair compile-why)))
                                (set! compile-why (cons pair compile-why))))))
                        refs)))))
      records)
    (values bail (reverse why) (reverse hint) needs-compiler (reverse compile-why))))

;; Where NODE references REF: the position of the innermost node around the first
;; reference that has one, as "file:line:col", else OUTER.
(define dce-kw-pos    (keyword #f "pos"))
(define dce-kw-file   (keyword #f "file"))
(define dce-kw-line   (keyword #f "line"))
(define dce-kw-column (keyword #f "column"))
(define (dce-show-pos pos)
  (let ((line (jolt-get pos dce-kw-line)) (col (jolt-get pos dce-kw-column))
        (file (jolt-get pos dce-kw-file)))
    (and (number? line) (string? file)
         (string-append file ":" (number->string line)
                        (if (number? col) (string-append ":" (number->string col)) "")))))
(define (dce-ref-site node ref outer)
  (let ((here (or (dce-show-pos (jolt-get node dce-kw-pos)) outer))
        (child (dce-reduce-children
                 (lambda (found c)
                   (or found (and (member ref (dce-collect-refs '() c)) c)))
                 #f node)))
    (if child (dce-ref-site child ref here) here)))
;; The sites of the refs a diagnostic can name, among REFS of the form NODE.
(define dce-diagnostic-refs
  (let ((ht (make-hashtable string-hash string=?)))
    (for-each (lambda (r) (hashtable-set! ht r #t)) (append dce-bail-refs dce-compile-refs))
    ht))
(define (dce-diagnostic-sites node refs)
  (fold-left (lambda (acc ref)
               (let ((site (and (hashtable-ref dce-diagnostic-refs ref #f)
                                (not (assoc ref acc))
                                (dce-ref-site node ref #f))))
                 (if site (cons (cons ref site) acc) acc)))
             '() refs))

;; --- whole-program inference input -------------------------------------------
;; A --tree-shake build drops the defs nothing reaches, so their calls must not
;; type the params and record fields of the code it keeps. The input is chosen
;; from the analyzed IR, before anything is emitted: inlining and folding remove
;; references or move them to a caller, so this reach normally contains the
;; final one. Where it does not (a reference only the back end writes, an inline
;; that pulls a dead fn's callee back in), dce-wp-covers? sees it in the emitted
;; records and the build emits again with every node.

;; The nodes the program can run, of NODES (the analyzed top-level forms): the
;; non-def forms, and the defs reached by the graph dce-shake walks. NODES itself
;; when that code resolves vars at run time. NS-RECORDS carry the namespaces' own
;; requires.
(define (dce-wp-node-records nodes)
  (map (lambda (n)
         (let ((fqn (dce-def-fqn n)))
           (dce-rec (not fqn) fqn (dce-collect-refs '() n) "" (dce-def-load-refs n))))
       nodes))
(define (dce-wp-reachable-nodes nodes ns-records core-records entry-main allow)
  (let* ((records (dce-wp-node-records nodes))
         (all (append core-records ns-records records)))
    (let*-values (((runs kept) (dce-live-sets all entry-main))
                  ((bail why hint needs-compiler compile-why) (dce-bail-scan all runs allow)))
      (if bail
          nodes
          (fold-right (lambda (n r acc) (if (dce-rec-reached? r runs) (cons n acc) acc))
                      '() nodes records)))))

;; --- calls by name, for whole-program inference (jolt#2365) -------------------
;; The fixpoint types a fn's params from the calls it can see. A call through a
;; name it cannot read, ((resolve (symbol "app.core" "hot")) 3), passed a long to
;; a fn the build had compiled for doubles. So each call that hands out a var or
;; runs code is decided where it is made, by what the fn does with its arguments:
;;   last, second   a var by the symbol in that argument
;;   ns             a map of every var of the namespace its argument names
;;   open           runs code, or hands out vars the call does not name
;;   none           hands out no var the program could not already call: all-ns
;;                  and ns-aliases answer namespaces, and jolt.image restores
;;                  code only into the build that wrote it, whose calls the
;;                  fixpoint has seen
;; A literal symbol leaves the fns it can name untyped (they escape). A computed
;; one, an `open` call, and any of these fns as a value, (map resolve syms),
;; could reach any fn: nothing is seeded at all, as for a form the build could
;; not analyze. That includes literal code, (eval '(app/hot 3)): what it calls
;; depends on its macros, aliases and lookups, which only compiling it decides.
;; Every dce-bail-ref has an entry (run-wp-dead.ss checks).
;; Not covered: a #= form in text the program reads at run time.
(define dce-wp-by-name-fns
  '(("clojure.core/resolve" . last) ("clojure.core/ns-resolve" . last)
    ("clojure.core/requiring-resolve" . last) ("clojure.core/find-var" . last)
    ("clojure.core/intern" . second)
    ("clojure.core/ns-publics" . ns) ("clojure.core/ns-interns" . ns)
    ("clojure.core/ns-map" . open) ("clojure.core/ns-refers" . open)
    ("clojure.core/eval" . open) ("clojure.core/load-string" . open)
    ("clojure.core/load-file" . open) ("clojure.core/load-reader" . open)
    ("clojure.core/load" . open) ("jolt.host/eval-string" . open)
    ("jolt.host/load-string" . open) ("jolt.host/load-namespace" . open)
    ("clojure.core/all-ns" . none) ("clojure.core/ns-aliases" . none)
    ("jolt.host/image-read" . none) ("jolt.host/image-restore-world!" . none)))
(define (dce-wp-by-name-kind fqn)
  (cond ((assoc fqn dce-wp-by-name-fns) => cdr) (else #f)))
;; What NAME maps to in each namespace of an alias or refer table (ns.ss). The
;; build has loaded the program, so they hold every alias and refer it declares.
(define (dce-ns-mappings outer name)
  (let ((v (hashtable-keys outer)))
    (let loop ((i 0) (acc '()))
      (if (fx= i (vector-length v))
          acc
          (loop (fx+ i 1)
                (let ((x (ns-sub-ref outer (vector-ref v i) name))) (if x (cons x acc) acc)))))))
;; A predicate on a def's namespace and name: can the symbol V resolve to it?
;; A qualifier is a namespace or an alias, in whichever namespace *ns* is when the
;; call runs; one the build knows as neither may be an alias made at run time, so
;; it matches on the name alone. An unqualified name is that name in any
;; namespace, or what a :rename calls by it.
(define (dce-sym-matcher v)
  (let ((q (symbol-t-ns v)) (nm (symbol-t-name v)))
    (if (string? q)
        (let* ((aliased (dce-ns-mappings ns-alias-table q))
               (known? (or (pair? aliased) (chez-ns-exists? q))))
          (lambda (ns name)
            (and (string=? name nm)
                 (or (not known?) (string=? ns q) (and (member ns aliased) #t)))))
        (let ((referred (filter pair? (dce-ns-mappings ns-refer-table nm))))
          (lambda (ns name)
            (or (string=? name nm) (and (member (cons ns name) referred) #t)))))))
;; One call's verdict: a matcher of the defs it can reach, #f when that is any.
(define (dce-wp-site-matcher kind args)
  (let ((sym (lambda (i)
               (and (< -1 i (length args))
                    (let ((a (list-ref args i)))
                      (and (eq? (jolt-get a dce-kw-op) dce-kw-quote)
                           (let ((v (jolt-get a dce-kw-form))) (and (symbol-t? v) v))))))))
    (case kind
      ((last)   (let ((v (sym (- (length args) 1)))) (and v (dce-sym-matcher v))))
      ((second) (let ((v (sym 1))) (and v (dce-sym-matcher v))))
      ((ns)     (let ((v (sym 0)))
                  (and v (lambda (ns name) (string=? ns (symbol-t-name v))))))
      (else #f))))
;; The calls by name in NODE, folded into (OPEN . MATCHERS): OPEN the first fqn
;; that can reach any fn, or #f.
(define (dce-wp-sites acc node)
  (define (opened fqn acc) (if (car acc) acc (cons fqn (cdr acc))))
  (define (named n)
    (if (memq (jolt-get n dce-kw-op) (list dce-kw-var dce-kw-the-var))
        (string-append (jolt-get n dce-kw-ns) "/" (jolt-get n dce-kw-name))
        (dce-host-fqn n)))
  (define (node-args)
    (let ((s (jolt-seq (jolt-get node dce-kw-args)))) (if (jolt-nil? s) '() (seq->list s))))
  (define (site fqn kind acc)
    (if (eq? kind 'none)
        acc
        (let ((m (dce-wp-site-matcher kind (node-args))))
          (if m (cons (car acc) (cons m (cdr acc))) (opened fqn acc)))))
  (let* ((op (jolt-get node dce-kw-op))
         (f (and (eq? op dce-kw-invoke) (jolt-get node dce-kw-fn)))
         ;; ((.findInternedVar ns 'x) 3): what the outer call calls is what the
         ;; host call answers, so its arguments name nothing
         (fqn (cond ((not f) (named node))
                    ((or (jolt-nil? f) (eq? (jolt-get f dce-kw-op) dce-kw-host-call)) #f)
                    (else (named f))))
         (kind (and fqn (dce-wp-by-name-kind fqn))))
    (cond
      ;; the callee is judged with its arguments, so only they are walked
      ((and f fqn (or kind (dce-loader-fqn? fqn)))
       (fold-left dce-wp-sites
                  (cond (kind (site fqn kind acc))
                        ((and (dce-invoke-fqn node) (not (dce-dynamic-load? node))) acc)
                        (else (opened fqn acc)))
                  (node-args)))
      ((and kind (eq? op dce-kw-host-call))
       (dce-reduce-children dce-wp-sites (site fqn kind acc) node))
      ((and fqn (not f) (or (and kind (not (eq? kind 'none))) (dce-loader-fqn? fqn)))
       (opened fqn acc))
      (else (dce-reduce-children dce-wp-sites acc node)))))
;; The key of every def in NODE, one inside a do or a let too.
(define (dce-def-keys acc node)
  (dce-reduce-children dce-def-keys
                       (let ((k (dce-def-fqn node))) (if k (cons k acc) acc))
                       node))
(define dce-shim-called
  (let ((ht (make-hashtable string-hash string=?)))
    (for-each (lambda (e) (for-each (lambda (k) (hashtable-set! ht k #t)) (cdr e)))
              dce-runtime-gated-roots)
    ht))
;; The KEYS, "ns/name", that one of MATCHERS matches.
(define (dce-matched matchers keys)
  (filter (lambda (k)
            (let* ((ns (dce-fqn-ns k))
                   (name (substring k (+ (string-length ns) 1) (string-length k))))
              (exists (lambda (m) (m ns name)) matchers)))
          keys))
;; What the calls by name the program can run mean for inference: (values OPEN
;; ESCAPES). OPEN is (def . fqn) for the first call that can reach any fn, or #f;
;; ESCAPES the vars reached where the fixpoint cannot see it: by a literal name, a
;; library's too, and the defs of NODES called by a runtime shim or, ENTRY-MAIN, by the
;; launcher with the argv. A def only a literal name reaches runs as well, so its own
;; calls count, to a fixpoint; a def nothing reaches counts for nothing. A prelude def is
;; opaque here: one that runs code (clojure.main/repl) is open, and those that only look
;; a name up (clojure.repl/dir-fn) call nothing they find.
(define (dce-wp-by-name nodes ns-records core-records entry-main)
  (let* ((records (dce-wp-node-records nodes))
         (all (append core-records ns-records records))
         (keys (fold-left dce-def-keys '() nodes)))
    (define (scan runs)
      (let ((core (find (lambda (r) (and (dce-rec-fqn r) (dce-rec-reached? r runs)
                                         (find dce-wp-opens? (dce-rec-refs r))))
                        core-records)))
        (if core
            (values (cons (dce-rec-label core) (find dce-wp-opens? (dce-rec-refs core))) '())
            (let loop ((ns nodes) (rs records) (matchers '()))
              (cond ((null? ns) (values #f matchers))
                    ((dce-rec-reached? (car rs) runs)
                     (let ((v (dce-wp-sites (cons #f matchers) (car ns))))
                       (if (car v)
                           (values (cons (dce-rec-label (car rs))
                                         (dce-rec-show-ref
                                           (dce-rec-with-sites (car rs)
                                             (dce-diagnostic-sites (car ns) (list (car v))))
                                           (car v)))
                                   '())
                           (loop (cdr ns) (cdr rs) (cdr v)))))
                    (else (loop (cdr ns) (cdr rs) matchers)))))))
    (define (matched-vars matchers)
      (append (filter (lambda (k) (or (equal? k entry-main)
                                      (hashtable-ref dce-shim-called k #f)))
                      keys)
              (dce-matched matchers keys)
              (dce-matched-others matchers keys)))
    (define (all-matchers)
      (cdr (fold-left dce-wp-sites (cons #f '()) nodes)))
    (let loop ((named '()))
      (let*-values (((runs kept) (dce-live-sets (cons (dce-rec #t #f named "") all) entry-main))
                    ((open matchers) (scan runs)))
        (if open
            (values open (matched-vars (all-matchers)))
            (let ((now (dce-matched matchers keys)))
              (if (= (length now) (length named))
                  (values #f (matched-vars matchers))
                  (loop now))))))))
;; The vars that MATCHERS match and are not among KEYS.
(define (dce-matched-others matchers keys)
  (if (null? matchers)
      '()
      (let ((ours (make-hashtable string-hash string=?)))
        (for-each (lambda (k) (hashtable-set! ours k #t)) keys)
        (dce-matched matchers (filter (lambda (k) (not (hashtable-ref ours k #f)))
                                      (vector->list (car (var-table-entries))))))))
(define (dce-wp-opens? fqn) (eq? (dce-wp-by-name-kind fqn) 'open))

;; Did WP-NODES, a filtered input, hold every app def the emitted program can
;; run? Every non-def form is always in it.
(define (dce-wp-covers? wp-nodes core-records app-records entry-main allow)
  (let ((all (append core-records app-records))
        (typed (make-hashtable string-hash string=?)))
    (for-each (lambda (n)
                (let ((fqn (dce-def-fqn n)))
                  (when fqn (hashtable-set! typed fqn #t))))
              wp-nodes)
    (let*-values (((runs kept) (dce-live-sets all entry-main))
                  ((bail why hint needs-compiler compile-why) (dce-bail-scan all runs allow)))
      (and (not bail)
           (for-all (lambda (r)
                      (let ((fqn (dce-rec-fqn r)))
                        (or (not fqn)
                            (not (hashtable-ref runs fqn #f))
                            (hashtable-contains? typed fqn))))
                    app-records)))))

;; Kept records -> (values kept-strings n-defs n-kept-defs).
(define (dce-partition records reached)
  (let loop ((rs records) (acc '()) (n 0) (k 0))
    (if (null? rs)
        (values (reverse acc) n k)
        (let* ((r (car rs)) (isdef (and (dce-rec-fqn r) #t)))
          (if (dce-rec-reached? r reached)
              (loop (cdr rs) (cons (dce-rec-str r) acc) (if isdef (+ n 1) n) (if isdef (+ k 1) k))
              (loop (cdr rs) acc (if isdef (+ n 1) n) k))))))

;; The compiler verdict ALONE, for the build that keeps every def (the
;; default — no --tree-shake): the same graph, the same reach and the same bail
;; scan as dce-shake, and none of its partitioning. A program that never
;; reaches eval, load-string or an image restore ships without the analyzer
;; and back end (1.2MB of fasl, the scheme.boot compiler kernel and their
;; load), and one that does keeps them; a bail keeps them too, for the reason
;; dce-compile-refs gives. Nothing is printed: no shake was asked for, so a
;; bail is not a skipped shake here, it is simply a program that needs its
;; compiler.
(define (dce-app-init-roots records)
  (filter (lambda (x) x)
          (map (lambda (r) (and (dce-rec-load-refs r) (dce-rec-fqn r))) records)))
;; The load-time values of the defs that otherwise only bind, as kept forms of
;; their own: in a build that prunes nothing they run whoever calls the def, and
;; the rest of its body does not.
(define (dce-load-time-records records)
  (fold-right (lambda (r acc)
                (let ((refs (dce-rec-load-refs r)))
                  (if (pair? refs) (cons (dce-rec #t (dce-rec-fqn r) refs "") acc) acc)))
              '() records))
(define (dce-needs-compiler? core-records app-records entry-main allow)
  (let ((all (append core-records (dce-load-time-records app-records) app-records))
        (inits (dce-app-init-roots (filter (lambda (r) (eq? #t (dce-rec-load-refs r))) app-records))))
    (let-values (((edges roots spliced gated) (dce-build-graph all entry-main)))
      ;; Nothing is pruned in this build, so every app def whose init RUNS at
      ;; load is a root, not only what -main reaches: an unreferenced
      ;; (def x (eval ...)) needs the compiler as surely as -main calling it,
      ;; and rooted at -main alone the binary booted from petite and died in
      ;; that def's init. A defn only binds (dce-def-init-runs?), so a library
      ;; that DEFINES an eval-calling fn nobody reaches drops it still.
      (let ((reached (dce-reach edges (append inits roots) gated)))
        (let-values (((bail why hint needs-compiler compile-why) (dce-bail-scan all reached allow)))
          (or bail needs-compiler))))))

;; Returns (values core-strs app-strs drop-compiler?). core-strs is #f when the
;; prelude is inlined unshaken: on a bail (everything kept, the compiler too),
;; and under a kept compiler (the app half pruned, the core whole -- the
;; compiler image is direct-linked against all of clojure.core and its own
;; top-level forms call core fns at boot, so it cannot load over a shaken
;; core). allow: see dce-bail-scan. On a bail the diagnostic ends with the
;; deps.edn key that would allow every def it named, so the path from
;; "skipped" to "kept" is one paste.
(define (dce-shake core-records app-records entry-main allow)
  (let ((all (append core-records app-records)))
    (let-values (((runs kept) (dce-live-sets all entry-main)))
      (let-values (((bail why hint needs-compiler compile-why)
                    (dce-bail-scan all runs allow)))
        (let ((drop-compiler? (and (not bail) (not needs-compiler))))
          (cond
            (bail
             (display "jolt build: tree-shake skipped (reachable code resolves vars at runtime):\n")
             (for-each (lambda (w) (display (string-append "  " (car w) " -> " (cdr w) "\n"))) why)
             (unless (null? hint)
               (display "to proceed, if these never run in the built binary, add to deps.edn:\n")
               (display (string-append "  :jolt/tree-shake {:allow-dynamic [" (jolt-str-join hint) "]}\n")))
             (values #f (map dce-rec-str app-records) drop-compiler?))
            (needs-compiler
             (let-values (((app-strs an ak) (dce-partition app-records kept)))
               (display "jolt build: tree-shake: core kept whole (the program compiles at run time):\n")
               (for-each (lambda (w) (display (string-append "  " (car w) " -> " (cdr w) "\n"))) compile-why)
               (display (string-append "jolt build: tree-shake kept " (number->string ak)
                                       " of " (number->string an) " app defs (core "
                                       (number->string (length (filter dce-rec-fqn core-records)))
                                       " unshaken)\n"))
               (values #f app-strs drop-compiler?)))
            (else
             (let-values (((core-strs cn ck) (dce-partition core-records kept))
                          ((app-strs an ak) (dce-partition app-records kept)))
               (display (string-append "jolt build: tree-shake kept " (number->string (+ ck ak))
                                       " of " (number->string (+ cn an)) " defs (core "
                                       (number->string ck) "/" (number->string cn) ")\n"))
               (values core-strs app-strs drop-compiler?)))))))))
