;; host-contract.ss — the jolt.host contract on Chez.
;;
;; The portable seam between jolt-core (analyzer/IR/emitter, cross-compiled to
;; Scheme) and the host. Every
;; contract fn is def-var!'d into the "jolt.host" namespace so the cross-compiled
;; jolt.analyzer / jolt.backend-scheme — whose unqualified form-*/resolve-global/
;; ... refs lower to (var-deref "jolt.host" ...) — resolve here at runtime.
;;
;; This is what puts analyze->IR->emit ON CHEZ. It runs
;; over the Chez data reader's forms (reader.ss): symbols are symbol-t, lists are
;; cseq (list?), () is empty-list-t, vectors/maps are pvec/pmap, sets and #tag/
;; regex/inst/uuid are pmaps tagged :jolt/type, chars are NATIVE Chez chars.
;;
;; Loaded after rt.ss + reader.ss + the core prelude; before the compiler image.

;; --- the analyze ctx --------------------------------------------------------
;; ctx is opaque to the analyzer (only ever threaded to these contract fns); we
;; make it a box carrying the compile namespace. The var/ns registry it consults
;; is the global var-table (rt.ss).
;;
;; It also keeps, for the top-level form being analyzed, what each name
;; resolved to (rtab, see hc-resolve-cell) and which of the form's collections
;; the reader-shape walk found unchanged (clean, see hc-walk-form): a macro's
;; expansion hands its arguments on, so a defn's body is otherwise walked and
;; its names resolved again at every level.
(define-record-type chez-actx
  (fields (mutable cns) (mutable rtab) (mutable clean))
  (nongenerative chez-actx-v3))
(define (make-analyze-ctx ns) (make-chez-actx ns #f #f))

;; Interned keywords reused for form tags + resolve-global's result map.
(define hc-kw-jolt-type (keyword "jolt" "type"))
(define hc-kw-jolt-set  (keyword "jolt" "set"))
(define hc-kw-jolt-tagged (keyword "jolt" "tagged"))
(define hc-kw-value (keyword #f "value"))
(define hc-kw-tag   (keyword #f "tag"))
(define hc-kw-form  (keyword #f "form"))
(define hc-kw-kind  (keyword #f "kind"))
(define hc-kw-ns    (keyword #f "ns"))
(define hc-kw-name  (keyword #f "name"))
(define hc-kw-var   (keyword #f "var"))
(define hc-kw-private (keyword #f "private"))
(define hc-kw-unresolved (keyword #f "unresolved"))
(define hc-kw-class (keyword #f "class"))
(define hc-kw-absent (keyword #f "absent"))
(define hc-kw-num-ret (keyword #f "num-ret"))
(define hc-kw-double (keyword #f "double"))
(define hc-kw-long (keyword #f "long"))
(define hc-kw-float (keyword #f "float"))
(define hc-kw-jolt-num-ret (keyword "jolt" "num-ret"))
(define hc-kw-none (keyword #f "none"))
(define hc-kw-jvm-long-ret (keyword #f "jvm-long-ret"))
(define hc-kw-arglists (keyword #f "arglists"))
(define hc-kw-const (keyword #f "const"))
(define hc-kw-const-val (keyword #f "const-val"))
(define hc-kw-inline (keyword #f "inline"))
(define hc-kw-inline-arities (keyword #f "inline-arities"))
(define hc-kw-inst  (keyword #f "#inst"))
(define hc-kw-uuid  (keyword #f "#uuid"))
(define hc-kw-bigdec (keyword #f "bigdec"))

;; --- form predicates --------------------------------------------------------
(define (hc-sym? x) (symbol-t? x))
;; ANY non-empty seq is a list form for analysis (a macro/eval form built via
;; concat/map/cons is a lazy cseq with list?=#f, but evaluating it still means
;; calling its head) — not just reader-built lists.
;; a lazy seq is a list form too: a macro that builds its expansion with map/for
;; (now a LazySeq, not an eager cseq) and splices it must still analyze.
(define (hc-list? x) (or (empty-list-t? x) (cseq? x) (jolt-lazyseq? x)))
(define (hc-vec? x) (pvec? x))
(define (hc-map? x) (and (pmap? x) (jolt-nil? (jolt-get x hc-kw-jolt-type))))
;; A set form is the reader's tagged map {:jolt/type :jolt/set :value <pvec>} OR a
;; real pset value — a macro template's #{...} expansion (syntax-quote.ss jolt-sqset)
;; produces a pset, which the analyzer must still read as a set literal.
(define (hc-set? x)
  (or (pset? x)
      (and (pmap? x) (eq? (jolt-get x hc-kw-jolt-type) hc-kw-jolt-set))))
(define (hc-char? x) (char? x))
(define (hc-keyword? x) (keyword? x))
(define (hc-literal? x)
  (or (jolt-nil? x) (boolean? x) (number? x) (string? x) (keyword-t? x) (char? x)))

(define (hc-tagged-of x tag)
  (and (pmap? x)
       (eq? (jolt-get x hc-kw-jolt-type) hc-kw-jolt-tagged)
       (eq? (jolt-get x hc-kw-tag) tag)))
;; ANY #tag form the reader built. The analyzer has a leaf for the four tags it
;; knows (#inst/#uuid/#bigdec, and #"regex" as a value); one that reaches the end
;; of the cond is a tag with no reader function, which is what the JVM's reader
;; raises on by name — better than "unsupported form", which names nothing.
(define (hc-tagged? x)
  (and (pmap? x) (eq? (jolt-get x hc-kw-jolt-type) hc-kw-jolt-tagged)))
;; the tag as written. The reader keys a source tag :#name / :#ns/name and its own
;; internal ones (:bigdec, :regex) bare, so strip a leading # if there is one.
(define (hc-tag-name x)
  (hc-settle-tag-meta! x)
  (let* ((k (jolt-get x hc-kw-tag))
         (nm (if (keyword-t? k) (keyword-t-name k) (jolt-pr-str k))))
    (if (and (> (string-length nm) 0) (char=? (string-ref nm 0) #\#))
        (substring nm 1 (string-length nm))
        nm)))
(define (hc-regex? x) (regex-t? x))   ; #"..." reads as a regex VALUE now
(define (hc-inst? x) (hc-tagged-of x hc-kw-inst))
(define (hc-uuid? x) (hc-tagged-of x hc-kw-uuid))
(define (hc-bigdec? x) (hc-tagged-of x hc-kw-bigdec))
(define (hc-bigdec-source x) (jolt-get x hc-kw-form))
;; A live namespace value spliced into a form (e.g. `(str ~*ns*) in a macro):
;; the analyzer can't carry an opaque runtime value, so recognize a jns and
;; reconstruct it by name at the call site.
(define (hc-ns-value? x) (jns? x))
(define (hc-ns-value-name x) (jns-name x))
;; a live Var value spliced into a form (a macro that does `(~v …)` with v a
;; resolved var) — the analyzer turns it into a :the-var reference by ns+name.
(define (hc-var-value? x) (var-cell? x))
(define (hc-var-value-ns x) (var-cell-ns x))
(define (hc-var-value-name x) (var-cell-name x))
;; a live CLASS value spliced into a form by a macro — (resolve 'Throwable)
;; hands back the class, and `~(resolve sym)` embeds it in the expansion. It
;; re-evaluates through the jolt-class-for interner, the same value the class
;; symbol itself compiles to.
(define (hc-class-value? x) (jclass? x))
(define (hc-class-value-name x) (jclass-name x))

;; A compile-time read of a dynamic var the host owns: its cell is found once,
;; on the first read, and each read after is the one compiled code does on a
;; cell it holds (dyn-binding.ss var-cell-deref) -- binding, set! and root alike.
;; var-deref looked the cell up by its "ns/name" string on every read, and the
;; analyzer reads these per node: ~15% of a source load.
(define (hc-var-reader ns nm)
  (let ((c #f))
    (lambda ()
      (unless c (set! c (jolt-var ns nm)))
      (var-cell-deref c))))

;; *unchecked-math* read at compile time: when truthy (a file's (set!
;; *unchecked-math* …)), the analyzer rewrites +/-/*/inc/dec to their wrapping
;; unchecked-* forms for the rest of that file, like the JVM.
(define hc-read-unchecked-math (hc-var-reader "clojure.core" "*unchecked-math*"))
(define (hc-unchecked-math?) (jolt-truthy? (hc-read-unchecked-math)))

;; *allow-unresolved-vars* read at compile time — clojure.core's var, the same one
;; RT.ALLOW_UNRESOLVED_VARS is on the JVM. Default false: an unqualified symbol
;; with no mapping is a compile error. Bound true, the analyzer emits a late-bound
;; var-ref in the compiling namespace instead, so a name that arrives in a later
;; eval still works (what nREPL binds it for). Only unqualified symbols consult it,
;; like Compiler.resolveIn's else branch.
(define hc-read-allow-unresolved-vars (hc-var-reader "clojure.core" "*allow-unresolved-vars*"))
(define (hc-allow-unresolved-vars?) (jolt-truthy? (hc-read-allow-unresolved-vars)))

;; jolt.host/*invoke-rewrite* read at compile time: a hook over calls through a
;; VAR. (f var-ns var-name form) answers a replacement form, or nil to leave the
;; call alone; the analyzer consults it at its invoke arm only for a head that
;; is a symbol, is not a local, and resolves to a var -- a local named `resolve`
;; is a local call whatever the hook thinks of clojure.core/resolve -- and after
;; macro expansion, so a macro-emitted (clojure.core/require ...) is seen like a
;; hand-written one. nil (the default) costs one deref per var call analyzed.
;; jolt.loader binds it while evaluating a context's source, so `require` and
;; its kin carry the loader that owns the code, whoever calls the fn later.
(define hc-read-invoke-rewrite (hc-var-reader "jolt.host" "*invoke-rewrite*"))
(define (hc-invoke-rewriter)
  (let ((f (hc-read-invoke-rewrite)))
    (if (or (not f) (jolt-nil? f) (jolt-var-unbound? f)) #f f)))

;; --- form accessors ---------------------------------------------------------
(define (hc-char-code x) (char->integer x))  ; native Chez char -> codepoint
(define (hc-sym-name x) (symbol-t-name x))
;; The reader stores an unqualified symbol's ns inconsistently (#f, '(), or
;; jolt-nil — see converters.ss). The contract is jolt-nil for unqualified (the
;; analyzer tests (nil? ns)), so normalize; a real ns string passes through.
(define (hc-sym-ns x)
  (let ((ns (symbol-t-ns x)))
    (if (and ns (not (jolt-nil? ns)) (not (null? ns))) ns jolt-nil)))
(define (hc-sym-meta x)
  (let ((m (symbol-t-meta x)))
    (if (and m (not (jolt-nil? m)) (not (null? m))) m jolt-nil)))
;; Metadata the reader attached to a collection literal (vec/map/set/list), or
;; jolt-nil. The analyzer re-emits a runtime (with-meta ..) for a meta-carrying
;; vector/map/set so the value keeps its metadata.
(define (hc-coll-meta x) (jolt-meta x))

;; list items -> jolt vector (pvec); the analyzer mapv's over the result.
(define (hc-elements x)
  (cond ((empty-list-t? x) empty-pvec)
        ((or (cseq? x) (jolt-lazyseq? x)) (make-pvec (list->vector (seq->list x))))
        (else empty-pvec)))
(define (hc-vec-items x) x)                 ; already a pvec
(define (hc-set-items x)
  (if (pset? x)
      (apply jolt-vector (pset-fold x cons '()))
      (jolt-get x hc-kw-value)))
(define (hc-map-pairs x)
  (let ((kv (rdr-map-order-ref x)))
    (if kv
        ;; reader-built map literal: emit pairs in SOURCE order (kv = k1 v1 k2 v2 …)
        ;; so the analyzer evaluates the values left-to-right.
        (let loop ((kv kv) (acc '()))
          (if (null? kv) (apply jolt-vector (reverse acc))
              (loop (cddr kv) (cons (jolt-vector (car kv) (cadr kv)) acc))))
        ;; a runtime/non-reader map: pmap iteration order
        (let loop ((ks (if (jolt-nil? (jolt-seq (jolt-keys x))) '()
                           (seq->list (jolt-seq (jolt-keys x))))) (acc '()))
          (if (null? ks) (apply jolt-vector (reverse acc))
              (loop (cdr ks) (cons (jolt-vector (car ks) (jolt-get x (car ks))) acc)))))))
(define (hc-regex-source x) (regex-t-source x))
;; READ, which reads the text of X, an #inst or #uuid literal in source. The JVM's reader
;; refuses a text that is no instant or no UUID; here the compiler does, where it first
;; asks for the literal, and it is a read error at the literal all the same. By its type
;; it is raised while analyzing, so a report leaves out the analyzer's own frames.
(define (hc-read-literal x read)
  (guard (e (#t (let ((v (jolt-unwrap-throw e)))
                  (if (jolt-ex-info-record? v)
                      (hc-literal-error (rdr-literal-pos-ref x) (jolt-ex-info-record-class-name v)
                                        (jolt-ex-info-record-message v))
                      (jolt-throw v)))))
    (read)))
(define (hc-literal-error pos class msg)
  (let ((kind (keyword "read" "invalid-tagged-literal")))
    (if pos
        (jolt-throw (make-jolt-ex-info-record class msg jolt-nil
                      (jolt-assoc (rdr-diagnostic-data kind (car pos) (cdr pos))
                                  (keyword "jolt.error" "type") (keyword #f "analysis-error"))
                      0))
        (rdr-error-here* class kind msg))))
(define (hc-settle-tag-meta! x)
  (unless (eq? (jolt-get x rdr-kw-tag-meta-settled) #t)
    (let ((tm (jolt-get x rdr-kw-tag-meta)))
      (when (and (pmap? tm) (not (rdr-settled? tm)))
        (hc-read-literal x (lambda () (rdr-form->data tm)))))))
(define (hc-inst-source x)
  (hc-settle-tag-meta! x)
  (let ((s (jolt-get x hc-kw-form)))
    (when (string? s) (hc-read-literal x (lambda () (rdr-inst-fields s #f list))))
    s))
(define (hc-uuid-source x)
  (hc-settle-tag-meta! x)
  (let ((s (jolt-get x hc-kw-form)))
    (when (string? s) (hc-read-literal x (lambda () (jolt-uuid-from-string s))))
    s))

;; A live bigdec / inst / uuid VALUE embedded in a form (read via read-string, or
;; produced by evaluating a literal and spliced into a form handed to eval) — as
;; opposed to the reader's tagged pmap the compile path sees. The analyzer emits it
;; as the same :bigdec/:inst/:uuid leaf, reconstructing from the value's canonical
;; string. Long/BigInt/Ratio already round-trip as plain number constants; these are
;; the host-object constants that had no VALUE path (only a tagged-form path).
;; jbigdec?/jinst?/juuid? and the string accessors resolve at call time (runtime).
;; A Float has no literal syntax, so it embeds as the cast that makes it:
;; the analyzer emits (clojure.core/float <its double>).
(define (hc-float-value? x) (jfloat? x))
(define (hc-float-value-double x) (jfloat-fl x))
(define (hc-bigdec-value? x) (jbigdec? x))
(define (hc-bigdec-value-source x) (jbigdec->string x))
(define (hc-inst-value? x) (jinst? x))
(define (hc-inst-value-source x) (inst-rfc3339 x))
(define (hc-uuid-value? x) (juuid? x))
(define (hc-uuid-value-source x) (juuid-s x))

;; Source position for a list form: the reader stamps :line/:column (+ :file when
;; compiling a file) into the form's metadata. Return a clean {:line :column
;; :file?} map, or nil for a synthetic/macro-built form that carries none.
(define hc-kw-line   (keyword #f "line"))
(define hc-kw-column (keyword #f "column"))
(define hc-kw-file   (keyword #f "file"))
;; A position with no :file -- a quoted list, which keeps its :line/:column as
;; the JVM's does, eval'd at runtime; a form eval compiled at the enclosing
;; position -- is in the file being compiled, as everything the reference's
;; Compiler compiles is in SOURCE_PATH: *file* when something has bound it, else
;; the reader's file while a file is read. *file* comes first because the loader
;; binds it to that same file, so it differs only where code rebound it, as in
;; (binding [*file* "/x/y.clj"] (eval form)) inside a loaded file, and the JVM
;; answers with the binding there. *file*'s root ("NO_SOURCE_PATH", a -e or REPL
;; entry) names no file.
(define hc-file-cell #f)
(define (hc-enclosing-file)
  (unless hc-file-cell (set! hc-file-cell (var-cell-lookup "clojure.core" "*file*")))
  (let ((f (and hc-file-cell (jolt-deref hc-file-cell))))
    (if (and (string? f) (not (string=? f "NO_SOURCE_PATH")))
        f
        (let ((p (rdr-source-file)))
          (and p (rdr-file-name-of p))))))
(define (hc-form-position x)
  (let ((m (jolt-meta x)))
    (if (and (pmap? m) (not (jolt-nil? (jolt-get m hc-kw-line))))
        (let ((line (jolt-get m hc-kw-line))
              (col  (jolt-get m hc-kw-column))
              (file (let ((f (jolt-get m hc-kw-file)))
                      (if (jolt-nil? f) (or (hc-enclosing-file) jolt-nil) f))))
          (if (jolt-nil? file)
              (jolt-hash-map hc-kw-line line hc-kw-column col)
              (jolt-hash-map hc-kw-line line hc-kw-column col hc-kw-file file)))
        jolt-nil)))

;; Just the :line of a form's reader metadata, or nil — the non-allocating half of
;; hc-form-position, which builds a fresh position map every call. analyze-list
;; asks this of EVERY list form (to decide whether the form can name a location
;; while it descends), so it must not allocate; hc-form-position is then called
;; once, on the error path.
(define (hc-form-line x)
  (let ((m (jolt-meta x)))
    (if (pmap? m) (jolt-get m hc-kw-line) jolt-nil)))

;; --- special forms ----------------------------------------------------------
;; Mirrors host_iface special-names + interop-head? — forms the analyzer marks
;; uncompilable (the handled specials are dispatched in analyze-list BEFORE this).
;; `eval` is NOT here: it is a clojure.core FUNCTION on the spine (compile-eval.ss
;; def-var!s it), so it must resolve as an ordinary var, not punt.
;; `defmacro` stays special — the spine intercepts it before analysis.
;; `syntax-quote`, `unquote` and `unquote-splicing` are NOT here: the reader's
;; markers are clojure.core-qualified, and no Clojure special form goes by a bare
;; one, so a program is free to define it.
(define hc-special-names
  '("quote" "do" "if" "def"
    "defmacro" "fn*" "let*" "loop*" "recur" "throw" "try" "set!" "new"
    "." "gen-class" "monitor-enter" "monitor-exit" "letfn"))
(define (hc-interop-head? name)
  (let ((n (string-length name)))
    (and (> n 1)
         (not (string=? name ".."))   ; the .. threading macro, not an interop form
         (or (char=? (string-ref name 0) #\.)
             (char=? (string-ref name (- n 1)) #\.)))))
(define (hc-special? name)
  (if (or (member name hc-special-names) (hc-interop-head? name)) #t #f))

;; --- compile-time environment -----------------------------------------------
(define (hc-current-ns ctx) (chez-actx-cns ctx))
(define (hc-late-bind? ctx) #t)            ; Chez has no interpreter to punt to

;; In-order visibility for the seed mint (bootstrap.ss). The mint compiles every
;; source form in a process that already holds the PREVIOUS seed, so every var
;; the seed defines is live before the walk reaches its def. Without a gate, a
;; reference above its def -- (binding [*x* ...]) or a call, in the same file or
;; a namespace walked later -- fails only on the first pass, where the old seed
;; lacks the var, then resolves against the old seed on every later pass, so the
;; fixpoint converges on code no in-order load could have compiled: the JVM's
;; "Unable to resolve var", silently accepted. #f outside the mint; during it, a
;; table of the "ns/name" keys the seed loads defined that the walk has not yet
;; interned (hc-intern! at def analysis, or a top-level defmacro), each
;; invisible until then. Vars the host runtime defines are never in it: they
;; precede every form.
(define hc-mint-unwalked #f)
(define (hc-mint-gate! tbl) (set! hc-mint-unwalked tbl))
(define (hc-mint-walked! ns nm)
  (let ((t hc-mint-unwalked))
    (when t (hashtable-delete! t (string-append ns "/" nm)))))
;; A defmacro's expander runs only when a later form expands it, long after the
;; seed has every tier loaded, so the core tiers let expander bodies name what a
;; later tier defines (ns uses let, defn uses subvec); the mint lowers them with
;; the gate off. Its own (clojure.core/fn …) head, which 00-syntax defines below
;; its first macros, is covered by the same rule.
(define (hc-mint-ungated thunk)
  (let ((t hc-mint-unwalked))
    (if t
        (dynamic-wind
          (lambda () (set! hc-mint-unwalked #f))
          thunk
          (lambda () (set! hc-mint-unwalked t)))
        (thunk))))
(define (hc-mint-visible c)
  (let ((t hc-mint-unwalked))
    (and c
         (or (not t)
             (not (hashtable-contains? t (string-append (var-cell-ns c) "/" (var-cell-name c)))))
         c)))

;; Resolve a global symbol to its var cell against the compile ns then clojure.core
;; (a qualified ns wins). Shared by resolve-global / form-macro? / form-expand-1.
;; Normalizes the reader's unqualified-ns sentinel (#f / '() / jolt-nil) like
;; hc-sym-ns, so an unqualified symbol never looks up a bogus "#f" namespace.
(define (hc-resolve-cell ctx sym)
  ;; Every name a top-level form's analysis resolves is kept on its ctx: one
  ;; form asks about the same few (its macro heads, +, let*) many times, each
  ;; a walk of the namespace, refer and clojure.core tables by string. An entry
  ;; is keyed by the symbol's pooled name cell and its ns, and holds while the
  ;; compile ns is the one it was resolved in and neither the global nor that
  ;; ns's resolve epoch has moved (rt.ss jolt-resolve-epoch-in). Not during a mint's unwalked
  ;; pass or a build's ordinal walk, which answer per position in the file.
  (let ((nc (symbol-t-ncell sym))
        (cns (chez-actx-cns ctx)))
    (if (or (not nc) (not (string? cns)) hc-mint-unwalked (jolt-form-ordinal))
        (hc-resolve-cell* ctx sym)
        (let* ((tab (or (chez-actx-rtab ctx)
                        (let ((h (make-eq-hashtable))) (chez-actx-rtab-set! ctx h) h)))
               (sns (symbol-t-ns sym))
               (sns (and (string? sns) sns))
               (es (hashtable-ref tab nc '()))
               (e (let find ((es es))
                    (cond ((null? es) #f)
                          ((let ((k (vector-ref (car es) 0)))
                             (or (eq? k sns) (and k sns (string=? k sns))))
                           (car es))
                          (else (find (cdr es)))))))
          (if (and e
                   (eq? cns (vector-ref e 1))
                   (fx= (fx+ jolt-resolve-epoch (unbox (vector-ref e 3))) (vector-ref e 2)))
              (vector-ref e 4)
              (let ((c (hc-resolve-cell* ctx sym)))
                (when c
                  (let ((b (jolt-ns-epoch-box cns)))
                    (hashtable-set! tab nc
                      (cons (vector sns cns (fx+ jolt-resolve-epoch (unbox b)) b c)
                            (if e (remq e es) es)))))
                c))))))
(define (hc-resolve-cell* ctx sym)
  (let* ((nm (symbol-t-name sym))
         (sns (symbol-t-ns sym))
         (qualified (and sns (not (jolt-nil? sns)) (not (null? sns)) sns)))
    (if qualified
        ;; a qualified ns may be a require :as alias (s/split -> clojure.string/split)
        (let* ((target (or (chez-resolve-alias (chez-actx-cns ctx) qualified) qualified))
               (c (var-cell-lookup target nm)))
          ;; a qualified miss is not an error -- the analyzer takes it for a
          ;; late-bound host static -- so one the gate hides would compile to a
          ;; call on a class named after the alias. Refuse it here instead.
          (when (and c (not (hc-mint-visible c)))
            (jolt-throw (jolt-ex-info (string-append "No such var: " qualified "/" nm
                                                     " (its def is below this form)")
                                      (jolt-hash-map))))
          c)
        (or ;; an unqualified ns / in-ns is clojure.core's whatever the compile ns
            ;; maps, as in the JVM's Compiler.lookupVar: a file's ns form is read
            ;; in its REQUIRER's namespace, and sci.core (which excludes `ns` and
            ;; defines its own) requiring a lib otherwise analyzed that lib's
            ;; (ns ...) as a call to sci.core/ns.
            (and (or (string=? nm "ns") (string=? nm "in-ns"))
                 (var-cell-lookup "clojure.core" nm))
            (let ((c (hc-mint-visible (var-cell-lookup (chez-actx-cns ctx) nm))))
              ;; an undefined forward-intern must not shadow a real referred
              ;; or clojure.core var — e.g. the compiler ns referencing `set`,
              ;; which late-binds (interns `jolt.backend-scheme/set` undefined)
              ;; and would otherwise hide clojure.core/set on the mint fixpoint.
              (and c (var-cell-defined? c)
                   ;; def-ordinal visibility (rt.ss var-def-ordinals): during a
                   ;; build's emit walk the process holds the WHOLE program's
                   ;; defs, but this file's forms were analyzed in order — a
                   ;; same-ns var first defined by a LATER top-level form was
                   ;; NOT resolvable when the in-order load compiled the form
                   ;; being re-analyzed now, so it must not be here either
                   ;; (fall through to refer / clojure.core, the in-order
                   ;; answer). Unstamped vars read 0 and pass; the gate is #f
                   ;; (off) outside the build's walks.
                   (let ((cur (jolt-form-ordinal)))
                     (or (not cur)
                         (and (fx<=? (var-def-ordinal (chez-actx-cns ctx) nm) cur)
                              (var-def-visible-in-outer-frames? (chez-actx-cns ctx) nm))))
                   c))
            ;; a :refer'd name resolves to its source ns
            (let ((ref (chez-resolve-refer (chez-actx-cns ctx) nm)))
              (and ref (hc-mint-visible (var-cell-lookup (car ref) (cdr ref)))))
            ;; clojure.core last — unless (:refer-clojure :exclude [nm]) or
            ;; ns-unmap took the name out of this ns. The JVM has no core
            ;; mapping to fall back on then, so a use ABOVE the ns's own
            ;; (defn nm …) is "Unable to resolve symbol", not clojure.core/nm
            ;; (jolt#1095). The same guard jsq-resolve-symbol applies.
            ;; Public vars only, as the JVM's refer maps them.
            (hc-mint-visible (chez-core-refer-cell (chez-actx-cns ctx) nm))))))

;; Runtime macros: a defmacro is emitted into the prelude as a
;; def-var! of its cross-compiled expander fn plus (mark-macro! ns name), so the
;; var cell is flagged a macro (rt.ss var-cell macro? field). form-macro? checks the
;; flag; form-expand-1 applies the expander to the unevaluated arg forms (the rest
;; of the list), and the analyzer re-analyzes the returned form.
(define (hc-macro? ctx sym)
  (let ((c (hc-resolve-cell ctx sym)))
    (and c (let ((v (var-macro-version c)))
             (if (eq? v 'live) (macro-var? c) (and v #t))))))
;; What Compiler.lookupVar says of a name in call position that its namespace maps to a
;; class, or #f: it names no macro and no function. A var that holds a class under a
;; name that is not the class's own is a var like any other.
(define (hc-class-head-refusal ctx sym)
  (let* ((cell (and (not (string? (symbol-t-ns sym))) (hc-resolve-cell ctx sym)))
         (class (and cell (var-cell-root cell))))
    (and class (jclass? class)
         (string=? (symbol-t-name sym) (jch-import-name (jclass-name class)))
         (string-append "Expecting var, but " (symbol-t-name sym) " is mapped to " (jclass-tostring class)))))
;; The expander a macro's uses take: the var's root, or during a build's walks the
;; version current at the form being walked (rt.ss jolt-macro-log).
(define (hc-macro-root c)
  (let ((v (var-macro-version c)))
    (if (procedure? v) v (var-cell-root c))))
;; Clojure parity: a macro expansion inherits the call form's source position, so
;; errors/traces in macro-generated code point at the macro call site. Carry it
;; onto the top of a LIST expansion (code) that has none of its own — merged under
;; any meta the macro set, leaving collection literals (runtime data) alone. The
;; recursion through analyze re-expands inner macros, so each level's top form
;; picks up the position the same way (as the reference compiler does).
(define (hc-propagate-pos src dst)
  (if (cseq? dst)
      (let ((sp (hc-form-position src))
            (dm (jolt-meta dst)))
        (if (and (pmap? sp)
                 (or (jolt-nil? dm) (jolt-nil? (jolt-get dm hc-kw-line))))
            (jolt-with-meta dst
              (if (pmap? dm)
                  (pmap-fold-fwd sp (lambda (k v acc) (jolt-assoc1 acc k v)) dm)
                  sp))
            dst))
      dst))

;; --- rewriting a form the reader built, before anything else sees it ----------
;; Two things have to happen to a form between the reader and the code that reads
;; it: a syntax-quote marker gets lowered (hc-sq-expand-all), and a set-form or a
;; literal the reader left as a tagged form (1M, #inst, #uuid) gets turned into
;; the value the JVM's reader builds (hc-macro-arg/ctx). Both are "the reader's shape
;; is not the language's shape", both walk the same eager reader shapes, so both
;; go through this one traversal. `visit` gets first refusal on each node and
;; answers a replacement, or #f to keep descending. A collection's metadata is
;; walked like its items, since the reader reads a ^{...} map with the same read
;; as any value.
;;
;; A container is rebuilt only when something below it changed, so a form with
;; nothing to rewrite comes back as it went in, unallocated. A rebuilt one is
;; handed back the three things the reader keys off OBJECT IDENTITY and a plain
;; copy would drop: its metadata, its map source key order (which is its
;; evaluation order) and its record-literal mark.
(define (hc-keep-identity old new)
  (let ((m (jolt-meta old)))
    (if (jolt-nil? m)
        new
        (let ((c (jolt-with-meta new m)))
          (let ((order (and (pmap? new) (rdr-map-order-ref new))))
            (when order (rdr-map-order-set! c order)))
          c))))

(define (hc-walk-items visit clean items)
  (let loop ((xs items) (acc '()) (changed #f))
    (if (null? xs)
        (values (reverse acc) changed)
        (let ((y (hc-walk-form visit clean (car xs))))
          (loop (cdr xs) (cons y acc) (or changed (not (eq? y (car xs)))))))))

(define (hc-walk-map visit clean form)
  (let ((ty (jolt-get form hc-kw-jolt-type)))
    (cond
      ;; the reader's set FORM: {:jolt/type :jolt/set :value <pvec>}
      ((eq? ty hc-kw-jolt-set)
       (let* ((v (jolt-get form hc-kw-value))
              (nv (hc-walk-form visit clean v)))
         (if (eq? nv v) form (hc-keep-identity form (jolt-assoc form hc-kw-value nv)))))
      ;; a tagged literal: {:jolt/type :jolt/tagged :tag t :form f :tag-meta? m}
      ((eq? ty hc-kw-jolt-tagged)
       (let* ((tm (jolt-get form rdr-kw-tag-meta))
              (ntm (if (and (pmap? tm) (not (eq? (jolt-get form rdr-kw-tag-meta-settled) #t)))
                       (hc-walk-map visit clean tm)
                       tm))
              (f (jolt-get form hc-kw-form))
              (nf (hc-walk-form visit clean f)))
         (if (and (eq? nf f) (eq? ntm tm))
             form
             (let* ((d (if (eq? nf f) form (jolt-assoc form hc-kw-form nf)))
                    (d (if (eq? ntm tm) d (jolt-assoc d rdr-kw-tag-meta ntm))))
               (rdr-copied-tag form (hc-keep-identity form d))))))
      ((jolt-nil? ty)
       (let ((order (rdr-map-order-ref form)))
         (if order
             ;; rdr-make-map re-registers the source order for the rebuilt map
             (let-values (((kvs changed) (hc-walk-items visit clean order)))
               (if changed (hc-keep-identity form (rdr-make-map kvs)) form))
             (let-values (((kvs changed)
                           (hc-walk-items
                             visit clean (pmap-fold form (lambda (k v a) (cons k (cons v a))) '()))))
               (if changed (hc-keep-identity form (apply jolt-hash-map kvs)) form)))))
      (else form))))

;; A symbol's metadata map is walked too: a def evaluates its name's metadata, so
;; (def ^{:test (fn [] '`foo)} x …) — the shape clojure.test's deftest expands to
;; — must not keep a marker the same code in the init would have had lowered.
(define (hc-walk-sym-meta visit clean form)
  (let ((m (symbol-t-meta form)))
    (if (pmap? m)
        (let ((nm (hc-walk-map visit clean m)))
          (if (eq? nm m) form (jolt-with-meta form nm)))
        form)))

;; Metadata worth walking holds a collection or a reader form somewhere. A list's
;; position map (:line/:column/:file) and a ^:flag never do, so the common case
;; costs one fold over a two- or three-entry map and allocates nothing.
(define (hc-form-shape? x) (or (pmap? x) (pvec? x) (pset? x) (cseq? x)))
(define (hc-deep-meta? m)
  (and (pmap? m)
       (pmap-fold m (lambda (k v acc) (or acc (hc-form-shape? k) (hc-form-shape? v))) #f)))
;; res is form or its rebuild (which already carries form's metadata as read).
(define (hc-walk-coll-meta visit clean form res)
  (let ((m (jolt-meta form)))
    (if (not (hc-deep-meta? m))
        res
        (let ((nm (hc-walk-map visit clean m)))
          (if (eq? nm m)
              res
              (let ((c (jolt-with-meta res nm)))
                (let ((order (and (pmap? res) (rdr-map-order-ref res))))
                  (when order (rdr-map-order-set! c order)))
                (when (and (cseq? res) (rdr-ctor-call? res)) (rdr-mark-ctor-form c))
                c))))))

(define (hc-walk-form visit clean form)
  (cond
    ((visit form))
    ((symbol-t? form) (hc-walk-sym-meta visit clean form))
    ((or (hc-literal? form) (empty-list-t? form)) form)
    ;; a collection this top-level form's walk already found unchanged: a
    ;; macro's expansion hands its arguments on, so each level of a defn would
    ;; otherwise walk the same body again (CLEAN, per analysis ctx)
    ((and clean (hashtable-contains? clean form)) form)
    (else
     (let ((r (hc-walk-coll-meta visit clean form (hc-walk-coll visit clean form))))
       (when (and clean (eq? r form)) (hashtable-set! clean form #t))
       r))))

(define (hc-walk-coll visit clean form)
  (cond
    ((cseq? form)
     (let-values (((items changed) (hc-walk-items visit clean (seq->list form))))
       (if (not changed)
           form
           (let ((new (hc-keep-identity form
                        (if (cseq-list? form) (apply jolt-list items) (rdr-rt-list items)))))
             (when (rdr-ctor-call? form) (rdr-mark-ctor-form new))
             new))))
    ((pvec? form)
     (let-values (((items changed) (hc-walk-items visit clean (vector->list (pvec-v form)))))
       (if changed (hc-keep-identity form (apply jolt-vector items)) form)))
    ((pset? form)
     (let-values (((items changed) (hc-walk-items visit clean (pset-fold form cons '()))))
       (if changed (hc-keep-identity form (apply jolt-hash-set items)) form)))
    ((pmap? form) (hc-walk-map visit clean form))
    (else form)))

;; A set literal reads as the tagged set-form {:jolt/type :jolt/set :value [...]}
;; for the analyzer, but Clojure's ` #{...} ` is a reader macro: a real set exists
;; before any macro runs, so a macro must see one too — (set? arg), seq and conj
;; all depend on it, and hiccup's compiler does exactly that. The shape is jolt's,
;; not the language's, so it is normalized out of the WHOLE argument rather than
;; only its top level. A nested one used to arrive as the raw map, where (set? x)
;; was false and (map? x) TRUE, so the obvious cond over vector?/set?/map? routed
;; a set into the map branch and died on the key :jolt/type (#762).
(define (hc-set-form->set x)
  (and (rdr-set-form? x)
       ;; the set-form is what carries the literal's metadata, so the set built
       ;; from it has to inherit that — reitit writes ^:replace #{...} in route
       ;; data and meta-merge unions instead of replacing without it.
       (let ((items (hc-walk-form hc-macro-visit #f (jolt-get x rdr-kw-value))))
         (hc-walk-coll-meta hc-macro-visit #f x
           (hc-keep-identity x
             (let loop ((i 0) (s empty-pset))
               (if (fx>=? i (pvec-count items)) s
                   (loop (fx+ i 1) (pset-conj s (pvec-nth-d items i jolt-nil))))))))))
;; The same for the literals the reader leaves as tagged forms for the analyzer:
;; 1.5M, #inst and #uuid. The JVM's reader builds the BigDecimal, Date and UUID,
;; so a macro gets one — (class x), (= x 1.5M), (pr-str x) all depend on it, and
;; the raw form was a map. The analyzer compiles the value to the same leaf the
;; form compiles to (form-bigdec-value? and its kin), so a macro handing the
;; argument back loses nothing. A host with no BigDecimal or no Date (Gambit)
;; keeps the form, which is what it always had: the value cannot exist there.
(define (hc-literal-form->value x)
  (and (pmap? x)
       (eq? (jolt-get x hc-kw-jolt-type) hc-kw-jolt-tagged)
       (let ((tag (jolt-get x hc-kw-tag))
             (f (jolt-get x hc-kw-form)))
         (and (string? f)
              (or (eq? tag hc-kw-uuid)
                  (and (eq? tag hc-kw-bigdec) jolt-host-bigdec?)
                  (and (eq? tag hc-kw-inst) jolt-host-inst?))
              (begin
                (hc-settle-tag-meta! x)
                (hc-read-literal x (lambda () (rdr-built-in-value tag f))))))))
(define (hc-macro-visit x) (or (hc-set-form->set x) (hc-literal-form->value x)))
;; Rewrite X, remembering the collections found unchanged in CTX's table, which
;; lives as long as the top-level form's analysis.
(define (hc-macro-arg/ctx ctx x)
  (hc-walk-form hc-macro-visit
                (or (chez-actx-clean ctx)
                    (let ((h (make-eq-hashtable))) (chez-actx-clean-set! ctx h) h))
                x))
;; &form and &env are the expander fn's first two PARAMETERS, as on the JVM —
;; the lowering that adds them is analyzer.clj's macro-fn-arities (and its build
;; path twin, ce-macro-arities). They used to be dynamic vars bound around the
;; call instead, which read the same from inside a macro body but left the
;; expander fn taking only its declared parameters: (apply macro-fn form env args)
;; — the call every tools.analyzer-style macroexpand-1 makes — raised an
;; ArityException. Params also outlive the expansion, so a closure a macro
;; returns over &form still has it.
;; The analyzer passes amp-env (the in-scope locals); macroexpand-1 has none, so
;; it defaults to {}.
;; &form meta matches the JVM's {:line :column}. hc-kw-file is defined above
;; with hc-kw-line/hc-kw-column. hc-form-sans-file strips :file from &form meta
;; so a macro reading (meta &form) doesn't see it — libraries branch on its presence.
(define (hc-form-sans-file form)
  (let ((m (jolt-meta form)))
    (if (or (jolt-nil? m) (jolt-nil? (jolt-get m hc-kw-file jolt-nil)))
        form
        (jolt-with-meta form (jolt-dissoc2 m hc-kw-file)))))
;; The expansions compile-eval's top-level probe already made of the form it is
;; compiling, as an eq?-keyed alist (form . expansion): the analyzer takes them
;; from here instead of running each expander a second time, which the JVM's
;; Compiler.eval never does (a macro with an effect saw it twice). Bound by
;; jolt-compile-eval-form* around one form's analysis, so a nested compile
;; shadows it; only a top-level expansion (no locals in &env) is ever in it.
(define hc-probe-expansions (sa-make-fresh-parameter '()))
;; Where the expansion of a form would be there or in hc-replay-expansions, what its
;; expander raised.
(define-record-type hc-raised (fields condition) (nongenerative hc-raised-v1))
(define (hc-expansion x) (if (hc-raised? x) (raise (hc-raised-condition x)) x))
;; Expansions recorded by an aborted on-demand compile attempt (ondemand.ss)
;; so its fallback compilation replays them once (in FIFO order, matched by eq?
;; on `form`, or by normalized form+meta when an enclosing core macro
;; normalized a reader set/tagged literal via hc-macro-visit) instead of running
;; side-effecting macro expanders a second time. Holds #f outside an on-demand
;; fallback (zero cost when JOLT_ON_DEMAND is unset) or a box containing a list
;; of #(raw-form norm-form-or-#f expansion) entries.
(define hc-replay-expansions (sa-make-fresh-parameter #f))
;; The constants an on-demand fn already made, while the compiler takes it over
;; (ondemand.ss od-tier-compile): #(form local used?) for each, where LOCAL names a
;; parameter the constant is passed in. The analyzer reads FORM, by eq?, as that
;; local, so compiled code answers the object on-demand code did. '() otherwise.
(define hc-replay-consts (sa-make-fresh-parameter '()))
(define (hc-replayed-const form)
  (let loop ((bs (hc-replay-consts)))
    (cond ((null? bs) jolt-nil)
          ((eq? (vector-ref (car bs) 0) form)
           (vector-set! (car bs) 2 #t)
           (vector-ref (car bs) 1))
          (else (loop (cdr bs))))))
(define (hc-replay-pop! rb form)
  (let ((xs0 (unbox rb)))
    (let loop ((xs xs0) (rev '()))
      (cond
        ((null? xs)
         ;; Second pass: only entries whose reader-tagged literals were
         ;; normalized by hc-macro-visit (norm-form is non-#f).
         (let loop2 ((xs xs0) (rev '()))
           (cond
             ((null? xs) #f)
             ((let ((nf (vector-ref (car xs) 1)))
                (and nf (jolt= nf form) (jolt= (jolt-meta nf) (jolt-meta form))))
              (set-box! rb (append (reverse rev) (cdr xs)))
              (car xs))
             (else (loop2 (cdr xs) (cons (car xs) rev))))))
        ((eq? (vector-ref (car xs) 0) form)
         (set-box! rb (append (reverse rev) (cdr xs)))
         (car xs))
        (else (loop (cdr xs) (cons (car xs) rev)))))))
;; The compiler's expansion: the call form's position carried onto the
;; expansion (hc-propagate-pos), so code a macro built names the call site.
(define (hc-expand-1 ctx form . maybe-env)
  (let* ((hit (and (pair? (hc-probe-expansions))
                   (or (null? maybe-env) (eqv? 0 (jolt-count (car maybe-env))))
                   (assq form (hc-probe-expansions))))
         (rb (and (not hit) (hc-replay-expansions)))
         (rhit (and rb (hc-replay-pop! rb form))))
    (cond
      (hit (hc-expansion (cdr hit)))
      (rhit (hc-expansion (vector-ref rhit 2)))
      (else (hc-propagate-pos form (apply hc-expand-1-raw ctx form maybe-env))))))
;; What the macro itself returned. clojure.core/macroexpand-1 answers this: the
;; reference's hands back the expander's value untouched, so (meta
;; (macroexpand-1 '(when x y))) is nil there -- the position the compiler gives
;; an expansion comes from its LINE, not from the form.
(define (hc-expand-1-raw ctx form . maybe-env)
  ;; Normalize the WHOLE call form once, then take both the arguments and &form
  ;; out of the result. Walking each argument separately left &form holding the
  ;; raw shapes — a macro reading (nth &form 1) rather than its parameter still
  ;; saw a set literal as the tagged map, set? false and map? TRUE, which is the
  ;; #762 hazard surviving in the one place the argument walk did not reach. One
  ;; walk is also less work than one per argument, and an unchanged form comes
  ;; back unallocated.
  (let* ((nform (hc-macro-arg/ctx ctx form))
         (items (seq->list nform))
         (head (car items))
         (args (cdr items))
         (cell (hc-resolve-cell ctx head))
         (expander (hc-macro-root cell))
         (amp-env (if (pair? maybe-env) (car maybe-env) (jolt-hash-map))))
    ;; A macro's two implicit parameters are invisible to its caller, so an arity
    ;; error names the DECLARED count: (m 1 2) on a one-param macro is (2), not
    ;; the (4) the expander is actually called with. The JVM corrects that after
    ;; the fact (Compiler.macroexpand1 rethrows the ArityException with
    ;; actual - 2); jolt asks first, the way seq.ss's arity pre-check classifies
    ;; a site structurally rather than by matching a message afterwards — which
    ;; also means the count never has to be parsed back out of one.
    ;; Only for a real procedure: anything else jolt-invoke owns, error included.
    (when (and (procedure? expander)
               (not (proc-accepts? expander (fx+ 2 (length args)))))
      (jolt-arity-error-name (jolt-proc-arity-name expander) (length args)))
    (when cell (note-compile-input! (var-cell-ns cell)))
    (apply jolt-invoke expander (hc-form-sans-file nform) amp-env args)))

;; Classify a global (non-local) symbol reference against the var registry:
;;   {:kind :var :ns NS :name NAME}   — a defined var (compile ns / clojure.core)
;;   {:kind :unresolved :name NAME}   — not found (late-bind -> var-ref @ compile ns;
;;                                      a qualified one -> host-static in the analyzer)
;; No :host branch: there is no separate native-op env — the hot
;; clojure.core primitives (+,-,map,...) are declared in clojure.core below so
;; they classify as :var and the emitter's native-op path lowers them.
;; A var's declared numeric return (^double/^long on its name) -> :double/:long,
;; read from its meta. Lets jolt.passes.numeric type a call to it.
;;
;; :jolt/num-ret is the same answer from a definer that guarantees it rather than
;; a hint: jolt.ffi/defcfn sets :float on a binding whose C result is a float,
;; which the binding always answers as a java.lang.Float. A ^float tag is not
;; read, since on the JVM it is only a hint and coerces nothing.
;; Whether every arity's arglist carries the return tag NAME, (defn f ^long [x]
;; ...): the JVM compiles a call through the var's :arglists, so a ^double on
;; every arity makes the call answer a primitive double, and a ^long one a
;; primitive long.
;;
;; A ^double arglist types the call :double (hc-cell-num-ret), as clojure.math's
;; fns are on the JVM: (/ (f 1) 0) is then the primitive division, ##Inf (#2044).
;; A ^long one only decides the overload a quot/rem over the call takes
;; (jolt.passes.numeric jvm-long-expr?); the call's value is typed by :num-ret
;; alone.
(define (hc-cell-arglists-ret? cell name)
  (let* ((m (and cell (var-cell-meta cell)))
         (al (and m (jolt-get m hc-kw-arglists))))
    ;; :arglists is only data: alter-meta! can leave anything there, and a
    ;; reference to the var must still compile, as it does on the JVM
    (and al (jolt-sequential? al)
         (let loop ((s (jolt-seq al)) (any #f))
           (if (or (not s) (jolt-nil? s))
               any
               (let* ((v (seq-first s))
                      (vm (jolt-meta v))
                      (t (and vm (not (jolt-nil? vm)) (jolt-get vm hc-kw-tag)))
                      (n (cond ((symbol-t? t) (symbol-t-name t)) ((string? t) t) (else #f))))
                 (and (equal? n name) (loop (seq-step s) #t))))))))
(define (hc-cell-jvm-long-ret? cell) (hc-cell-arglists-ret? cell "long"))
;; A ^double/^long on the var, a :jolt/num-ret, or ^double on every arglist. The
;; numeric pass guards a :double call's answer (:num-ret-guard), so a stale
;; claim costs a conversion, never an unsafe fl op on a non-flonum.
(define (hc-cell-num-ret cell)
  (let ((m (and cell (var-cell-meta cell))))
    (and m (let ((declared (jolt-get m hc-kw-jolt-num-ret)))
             (cond
               ((memq declared (list hc-kw-double hc-kw-float)) declared)
               ;; a hinted def whose fn does not coerce (analyzer.clj analyze-def)
               ((eq? declared hc-kw-none) #f)
               (else
                 (let* ((t (jolt-get m hc-kw-tag))   ; ^double/^long is a symbol; ^"double" a string
                        (s (cond ((symbol-t? t) (symbol-t-name t)) ((string? t) t) (else #f))))
                   (cond ((equal? s "double") hc-kw-double)
                         ((equal? s "long") hc-kw-long)
                         ((hc-cell-arglists-ret? cell "double") hc-kw-double)
                         (else #f)))))))))

;; A ^:const var whose value the analyzer writes in at each reference, as the
;; JVM's Compiler does: (= CR x) then takes ='s typed fast path, as (= 13 x)
;; does, instead of reading the var (#2176). Only a scalar a :const node can
;; hold, and only once the def has run: a reference analyzed before that, or in
;; a walk that never runs the def (the seed mint), stays a var read. A dynamic
;; one is written in too, as on the JVM, where a binding never reaches it. A
;; collection is not: the JVM quotes it, and jolt keeps the var read, which
;; differs only if the root is altered after the reference compiles. The loader
;; counts a namespace holding one as compile-time relevant
;; (aot-ns-has-macro-var?), so a cached consumer misses when the value changes.
(define (hc-cell-inline-const? cell)
  (and (var-cell-defined? cell)
       (let ((m (var-cell-meta cell)))
         (and m (not (jolt-nil? m)) (jolt-truthy? (jolt-get m hc-kw-const))))
       (let ((v (var-cell-root cell)))
         (or (fixnum? v) (flonum? v) (char? v) (string? v) (keyword? v)
             (boolean? v) (jolt-nil? v)))))

;; A slash-free dotted symbol whose final segment is Capitalized is a class
;; reference (java.util.Map, clojure.lang.Named) — Clojure has no such vars.
;; Whether the runtime or a provider supplies the class is hc-class-provided?'s
;; answer: a supplied class symbol evaluates to its interned Class object, while
;; evaluating an absent one throws ClassNotFoundException at analysis like eval
;; on the JVM. A hint or catch clause naming an absent class still compiles.
(define (hc-fq-class-name? nm)
  (let ((n (string-length nm)))
    (let loop ((i (fx- n 1)))
      (cond ((fx<? i 0) #f)
            ((char=? (string-ref nm i) #\.)
             (and (fx<? (fx+ i 1) n) (char-upper-case? (string-ref nm (fx+ i 1)))))
            (else (loop (fx- i 1)))))))

;; Does `nm` name a host class? A fully-qualified class name (java.time.Instant),
;; or a short name registered with statics or a constructor (Long, Math, File).
;; The value classes (Long/Integer/String) also self-evaluate to a class through
;; a clojure.core var, so resolve-global tags them :var — this predicate lets the
;; analyzer still treat `(. Long parseLong x)` as a static call, mirroring the
;; `(Long/parseLong x)` slash form.
;;
;; So does the name of a type the namespace neither defines nor imports, which
;; lookup-class (java/host-static.ss) answers with the type of that name defined
;; last.
;;
;; Asked with a ctx, whether NM names a class THERE: a name the namespace maps to a
;; var is the var's value, as in the JVM's HostExpr.maybeClass.
(define hc-host-class-name?
  (case-lambda
    ((nm)
     (or (hc-fq-class-name? nm)
         (host-class-registered? nm)
         (and (chez-deftype-simple->tag nm) #t)))
    ((ctx nm)
     (and (hc-host-class-name? nm) (not (ns-value-name? (hc-current-ns ctx) nm))))))

;; The other side of that line, for a DOTTED name: dotted, with a LOWERCASE
;; segment after the last dot — jolt.host, clojure.string. That is what a
;; NAMESPACE looks like, and what no class jolt models looks like: every class the
;; host registers has a capitalized final segment, hc-fq-class-name? above calls
;; a lowercase one not-a-class, and the reader refuses to read one as a class
;; token.
;;
;; The analyzer needs the question asked this way because resolve-global cannot
;; tell the two apart on its own: a qualified sym it cannot resolve comes back
;; :unresolved whether it is `Math/sqrt` or `no.such.ns/foo`, and reading the
;; second as a class static is what made `(no.such.ns/foo 1)` report "Unknown
;; class no.such.ns" from inside the call. Paired with jolt.host/namespace-for
;; below (an alias in the compile ns, else ns.ss chez-ns-exists?, the rule find-ns
;; uses) it fires only on a namespace-shaped ns that names nothing loaded AT ALL
;; — the JVM's "No such namespace".
;; A loaded namespace missing only the var must stay late-bound: that is how
;; jolt-core reaches this very contract, and which jolt.host vars exist depends on
;; which host files the boot loaded, so the guard there is the static one
;; (jolt-host-manifest.txt) and the miss reports at the call.
;;
;; NOT merely (not (hc-fq-class-name? nm)): a name with no dot is read by its
;; FIRST letter, the same convention. Lowercase — `str/join` — is an :as alias
;; that was never registered, and the JVM's answer is the same "No such
;; namespace" (the analyzer still asks host-class-name? first: a (defrecord
;; point …) makes `point/create` a class, on both runtimes). A bare `Foo` is how
;; an :import-ed short name is spelled, and its class may not be registered until
;; its provider autoloads, so a Capitalized no-dot name stays with the host-static
;; arm (documented in known-divergences.edn). Anything but a lowercase LETTER at
;; the deciding position is left there too.
(define (hc-ns-shaped-name? nm)
  (let ((n (string-length nm)))
    (let loop ((i (fx- n 1)))
      (cond ((fx<? i 0) (and (fx>? n 0) (char-lower-case? (string-ref nm 0))))
            ((char=? (string-ref nm i) #\.)
             (and (fx<? (fx+ i 1) n) (char-lower-case? (string-ref nm (fx+ i 1)))))
            (else (loop (fx- i 1)))))))

;; Compiler.namespaceFor: the namespace `nm` names from the compile ns — an :as
;; alias registered there, else a namespace by that name — as its name string,
;; or #f when there is neither. The alias half is what keeps a loaded namespace
;; that merely lacks the var on the late-bound arm above when it is reached
;; THROUGH an alias (the mint compiles `op-registry/leaf-call-procs` against a
;; seed that has the alias but not yet the var); the analyzer's "No such
;; namespace" is this answering #f.
(define (hc-namespace-for ctx nm)
  (let ((target (or (chez-resolve-alias (chez-actx-cns ctx) nm) nm)))
    (and (chez-ns-exists? target) target)))

;; Does a reference to a var the LOADED namespace `target` lacks stay late-bound?
;; Only where a var can still arrive before the code runs. A form compiled to run
;; at once (jolt-analyze-emit-form: load, require, eval, -e, the REPLs) runs
;; after every form it depends on has, so a missing var is the JVM's compile-time
;; "No such var" (Compiler.resolveIn), and the reference must not fall through
;; to a class static: written through an alias, that static was resolved against
;; whatever *ns* was current when it RAN, so `(s/nope 1)` in a -main reported
;; "Unknown class s". The walks that analyze without running (the seed mint, build
;; inference) compile against a world where the var may come later, and keep the
;; late binding the miss then reports at the call. So does jolt.host in every
;; walk: which of its vars exist depends on the host files a boot loaded, and its
;; guard is the static one (jolt-host-manifest.txt).
(define hc-compiling-to-run (sa-make-fresh-parameter #f))
(define (hc-late-bound-namespace? ctx target)
  (or (not (hc-compiling-to-run))
      (string=? target "jolt.host")))

;; An array class token (including a JVM descriptor such as [Ljava.lang.String;
;; or [I) is supplied when its component class is, primitives always being
;; present. A malformed descriptor supplies no class, so resolving it fails.
(define (hc-array-class-name? nm)
  (and (fx>? (string-length nm) 0) (char=? (string-ref nm 0) #\[)))
(define (hc-array-class-provided? nm)
  (let ((n (string-length nm)))
    (and (fx>? n 1)
         (char=? (string-ref nm 0) #\[)
         (let ((c (string-ref nm 1)))
           (cond
             ((and (fx=? n 2) (memv c '(#\Z #\B #\C #\S #\I #\J #\F #\D))) #t)
             ((char=? c #\[) (hc-class-provided? (substring nm 1 n)))
             ((and (char=? c #\L) (fx>? n 3) (char=? (string-ref nm (fx- n 1)) #\;))
              (hc-class-provided? (substring nm 2 (fx- n 1))))
             (else #f))))))

;; Does the runtime or a provider supply class NM? Dotted class names in code
;; are checked with this: an optional-dependency probe like
;; (try (eval 'io.opentelemetry.context.Context) (catch Throwable _ false))
;; must throw like Class/forName when the class is absent instead of returning
;; the name string. A class a dependency declares counts as supplied without
;; loading its provider here: the provider loads on first use, at run time, so
;; code naming the class compiles even while that provider is loading or broken.
;; Otherwise a lazy host shim is given its chance to load before answering.
(define (hc-class-provided? nm)
  (let* ((reg (jch-registered-name nm))
         (reg (and reg (not (string=? reg nm)) reg)))
    (define (known? n)
      (or (deftype-tag-of-name n)
          (jch-known-exact? n)
          (jch-interface? n)
          (jch-jdk-class? n)
          (host-class-registered? n)
          (lib-provider-declares? n)
          (and (hc-array-class-name? n) (hc-array-class-provided? n))))
    (or (known? nm)
        (and reg (known? reg))
        (begin (lib-try-autoload! nm)
               (or (known? nm) (and reg (known? reg))))
        (and reg
             (begin (lib-try-autoload! reg)
                    (or (known? nm) (known? reg)))))))

(define (hc-resolve-global ctx sym)
  (let* ((nm (symbol-t-name sym))
         (cell (hc-resolve-cell ctx sym)))
    (if (and cell (var-cell-defined? cell))
        (let* ((base (jolt-hash-map hc-kw-kind hc-kw-var
                                    hc-kw-ns (var-cell-ns cell)
                                    hc-kw-name (var-cell-name cell)))
               (nr (hc-cell-num-ret cell))
               (base (if nr (jolt-assoc base hc-kw-num-ret nr) base))
               (base (if (and (not nr) (hc-cell-jvm-long-ret? cell))
                         (jolt-assoc base hc-kw-jvm-long-ret #t)
                         base))
               (const? (hc-cell-inline-const? cell))
               (base (if const?
                         (jolt-assoc base hc-kw-const-val (var-cell-root cell))
                         base))
               ;; :inline / :inline-arities metadata, read live from the cell so
               ;; alter-meta! applied before the next caller compiles reaches it.
               (vm (var-cell-meta cell))
               (inl (if (pmap? vm) (jolt-get vm hc-kw-inline jolt-nil) jolt-nil))
               (base (if (not (jolt-nil? inl))
                         (jolt-assoc base hc-kw-inline inl)
                         base))
               (iar (if (pmap? vm) (jolt-get vm hc-kw-inline-arities jolt-nil) jolt-nil))
               (base (if (not (jolt-nil? iar))
                         (jolt-assoc base hc-kw-inline-arities iar)
                         base)))
          ;; both were computed by running CELL's namespace
          (when (or const? (not (jolt-nil? inl))) (note-compile-input! (var-cell-ns cell)))
          ;; :private — a ^:private var of ANOTHER namespace, which the analyzer
          ;; refuses to reference ("var: a/hidden is not public"), as the JVM's
          ;; Compiler.resolveIn / isMacro do. (var a/hidden) still takes it.
          (if (and (not (string=? (var-cell-ns cell) (chez-actx-cns ctx)))
                   (var-private? cell)
                   (not (and (string=? (var-cell-ns cell) "clojure.core")
                             (hashtable-ref hc-native-op-name-table (var-cell-name cell) #f))))
              (jolt-assoc base hc-kw-private #t)
              base))
        (cond
          ;; java.util.Map / clojure.lang.Named — a dotted class name; or an
          ;; array class token such as [Ljava.lang.Object;.
          ((or (hc-fq-class-name? nm) (hc-array-class-name? nm))
           ;; A class nothing supplies is still :class, marked :absent: a hint
           ;; (^org.foo.Bar x), a catch clause or an interop target naming it
           ;; keeps compiling, and only evaluating the symbol as a value
           ;; (analyze-global-symbol) throws ClassNotFoundException.
           (if (hc-class-provided? nm)
               (jolt-hash-map hc-kw-kind hc-kw-class hc-kw-name nm)
               (jolt-hash-map hc-kw-kind hc-kw-class hc-kw-name nm hc-kw-absent #t)))
          ;; a dotted name that names a deftype/defrecord whatever its case: a
          ;; lowercase type name has no Capitalized last segment to go by, and
          ;; `exception-record in a macro is clj_commons.slingshot_test.exception-record
          ((deftype-tag-of-name nm)
           => (lambda (dtag) (jolt-hash-map hc-kw-kind hc-kw-class hc-kw-name dtag)))
          ;; a bare Capitalized name that names a registered host class — an
          ;; imported short name (`(:import [java.time ZonedDateTime])` then
          ;; `(. ZonedDateTime parse s)`). Only when otherwise unresolved, so a
          ;; same-named var still wins.
          ((and (fx>? (string-length nm) 0) (char-upper-case? (string-ref nm 0))
                (host-class-has-statics? nm))
           (jolt-hash-map hc-kw-kind hc-kw-class hc-kw-name nm))
          ;; a bare Capitalized name that names a deftype/defrecord defined in this
          ;; session resolves to its "ns.Name" class-name STRING (jolt models a class
          ;; as its name), matching (type inst)/(class inst) — so (= SomeType
          ;; (type inst)) holds and (instance? SomeType x) works whether the type was
          ;; :import-ed or referenced locally. As with host classes, only fires when
          ;; otherwise unresolved (a same-named var wins). chez-deftype-simple->tag
          ;; is a forward ref to records.ss (bound by analyze time).
          ((and (fx>? (string-length nm) 0) (char-upper-case? (string-ref nm 0))
                (chez-deftype-simple->tag nm))
           => (lambda (dtag) (jolt-hash-map hc-kw-kind hc-kw-class hc-kw-name dtag)))
          (else (jolt-hash-map hc-kw-kind hc-kw-unresolved hc-kw-name nm))))))

;; Every unqualified var name resolvable from the compile ns — the current ns's
;; own interns plus clojure.core's publics (referred into every namespace). The
;; analyzer matches an unresolved symbol against this pool for a "did you mean"
;; suggestion, so it runs only on the compile-error path (a full var-table scan is
;; fine there). Returns a jolt list of name strings; duplicates are harmless (the
;; analyzer dedupes).
(define (hc-resolvable-names ctx)
  (let ((cns (chez-actx-cns ctx))
        (acc '()))
    (vector-for-each
      (lambda (c)
        (when (var-cell-defined? c)
          (let ((ns (var-cell-ns c)))
            (when (or (string=? ns cns) (string=? ns "clojure.core"))
              (set! acc (cons (var-cell-name c) acc))))))
      (var-table-cells))
    (list->cseq acc)))

;; A def interns its name at analysis, as the JVM's DefExpr does, so this is where
;; replacing a refer warns (ns.ss ns-check-replacement!). A cached load of the
;; namespace runs the emitted Scheme without analyzing it, so while the loader is
;; capturing that Scheme the warning goes into it too, ahead of the def's own code
;; — the cached load then prints what the source load printed, at the same point.
;; The capture lives in compile-eval.ss, which installs the recorder; without it
;; (no loader cache) the warning is only printed.
(define hc-replacement-recorder #f)
(define (set-hc-replacement-recorder! f) (set! hc-replacement-recorder f))
;; The arglists on the name of a def are the var's from its analysis on, so that a call
;; of itself in the def's fn has the type they declare.
(define hc-intern!
  (case-lambda
    ((ctx ns-name nm) (hc-intern! ctx ns-name nm jolt-nil))
    ((ctx ns-name nm arglists)
     (let ((msg (ns-check-replacement! ns-name nm)))
       (when (and msg hc-replacement-recorder) (hc-replacement-recorder msg)))
     (hc-mint-walked! ns-name nm)
     (let ((cell (declare-var! ns-name nm)))
       (unless (jolt-nil? arglists)
         (let ((m (var-cell-meta cell)))
           (var-cell-meta-set! cell (jolt-assoc1 (if (pmap? m) m empty-pmap) hc-kw-arglists arglists)))))
     jolt-nil)))

;; --- syntax-quote lowering ---------------------------------------------------
;; Lowers a `form
;; to CONSTRUCTION CODE — Chez reader forms calling __sqcat/__sqvec/__sqmap/
;; __sqset/__sq1 + quote — that the analyzer re-analyzes, so a backtick compiles
;; with zero runtime cost (read -> macroexpand -> compile). Symbols resolve to
;; clojure.core / the compile ns; a foo# auto-gensym is stable within one `.
;; the specials, the resolver and the markers' test live in reader.ss (jsq-specials,
;; jsq-resolve-symbol, rdr-marker?), shared with the read-string data path.

;; The bump and the read are one step. This one runs during COMPILATION, which is
;; now parallel across namespaces, and unlocked two threads draw the same number
;; — see jolt-gensym in converters.ss.
(define hc-sq-gensym-counter 0)
(define hc-sq-gensym-mutex (make-mutex))
(define (hc-sq-gensym base)
  (jolt-symbol #f (string-append base "__"
                                 (number->string
                                  (or (jolt-name-frame-next! 3)
                                      (jolt-with-mutex hc-sq-gensym-mutex
                                        (set! hc-sq-gensym-counter (+ hc-sq-gensym-counter 1))
                                        hc-sq-gensym-counter)))
                                 "__auto__")))  ; the reference's x__N__auto__

(define (hc-sym nm) (jolt-symbol #f nm))
;; compile path: resolve against the compile ns, via the shared resolver
;; (reader.ss jsq-resolve-symbol). Same resolution the data path uses, so a
;; compiled ` and a read-string ` agree on every name.
(define (hc-sq-symbol ctx form gsmap)
  (jsq-resolve-symbol (chez-actx-cns ctx) form gsmap hc-sq-gensym))

(define (hc-sq-lower ctx form gsmap)
  ;; Non-nil metadata wraps the lowered form in with-meta, with the meta map
  ;; itself lowered as a template (so a ^Thread tag qualifies to its FQN) —
  ;; matches what the JVM emits for `^Thread [] and `^:foo a alike. A form
  ;; whose only metadata is the reader's position (:line/:column, and the :file
  ;; jolt's reader adds) gets none, or every macro template form would carry
  ;; its definition-site position into the expansion and shadow the reader
  ;; position of the macro's input form. A form with metadata of its own keeps
  ;; the position beside it, as LispReader's SyntaxQuoteReader does: it tests
  ;; the metadata without :line/:column for emptiness and then emits the whole
  ;; map, so (meta `^:foo (a b)) is {:line .. :column .. :foo true}.
  ;; An ~unquote's metadata is dropped, as LispReader drops it: `^long ~x is the
  ;; value of x, which need not take metadata at all.
  (let* ((out (hc-sq-lower-bare ctx form gsmap))
         (m (if (rdr-marker? form "unquote") jolt-nil (jolt-meta form)))
         (m (if (jolt-nil? m) m (jolt-dissoc m rdr-kw-file))))
    (if (or (jolt-nil? m)
            (zero? (jolt-count (jolt-dissoc m rdr-kw-line rdr-kw-column))))
        out
        (rdr-rt-list3 (hc-sym "with-meta") out (hc-sq-lower ctx m gsmap)))))

(define (hc-sq-lower-bare ctx form gsmap)
  (cond
    ((rdr-marker? form "unquote") (rdr-marked form))
    ;; A NESTED backquote, lowered INSIDE-OUT — the order the JVM gets for free
    ;; by resolving syntax-quote in the reader, where the inner ` has already
    ;; become construction code before the outer one walks it. Two things follow
    ;; from doing it in that order, and neither works without it:
    ;;
    ;;   * the inner template's ~unquotes belong to the INNER `. Lowering the
    ;;     nested form as an ordinary list let the outer walk claim them, so
    ;;     `(defmacro f [x#] `(g ~x#)) tried to resolve x# as a variable while
    ;;     merely DEFINING the outer macro — the parameter it names does not
    ;;     exist until the outer macro is called.
    ;;   * a bare symbol left in the inner's construction code (what an inner
    ;;     ~x# lowers to) is then walked by the OUTER gsmap, so the x# in the
    ;;     parameter vector and the x# in the body get the same gensym.
    ;;
    ;; Fresh gsmap for the inner: each ` has its own auto-gensym scope.
    ((rdr-marker? form "syntax-quote")
     (hc-sq-lower ctx (hc-syntax-quote-lower ctx (rdr-marked form)) gsmap))
    ((rdr-marker? form "unquote-splicing") (rdr-splice-outside-list))
    ((hc-literal? form) form)
    ((symbol-t? form) (rdr-rt-list2 (hc-sym "quote") (hc-sq-symbol ctx form gsmap)))
    ;; a record literal whose type was not loaded when it was read: the JVM's
    ;; reader would have built the record, which syntax-quote hands back whole,
    ;; so its constructor call stays a call rather than becoming list data
    ((rdr-ctor-call? form) form)
    ((hc-list? form)
     (rdr-rt-list (cons (hc-sym "__sqcat")
                        (map (lambda (it) (hc-sq-lower-part ctx it gsmap)) (seq->list form)))))
    ((hc-vec? form)
     (rdr-rt-list (cons (hc-sym "__sqvec")
                        (map (lambda (it) (hc-sq-lower-part ctx it gsmap)) (seq->list form)))))
    ((hc-set? form)
     (rdr-rt-list (cons (hc-sym "__sqset")
                        (map (lambda (it) (hc-sq-lower-part ctx it gsmap)) (seq->list (hc-set-items form))))))
    ((hc-map? form)
     (let ((pairs (map (lambda (p) (seq->list p)) (seq->list (hc-map-pairs form)))))
       (define (parts lower)
         (let loop ((pairs pairs) (acc '()))
           (if (null? pairs) (reverse acc)
               (loop (cdr pairs)
                     (cons (lower ctx (cadar pairs) gsmap)
                           (cons (lower ctx (caar pairs) gsmap) acc))))))
       ;; a ~@ among the keys and values splices its items in place, as in
       ;; `{:a ~@xs}; the JVM applies hash-map to the concatenation for every map
       (if (exists (lambda (p) (or (rdr-marker? (car p) "unquote-splicing")
                                   (rdr-marker? (cadr p) "unquote-splicing")))
                   pairs)
           (rdr-rt-list3 (jolt-symbol "clojure.core" "apply") (jolt-symbol "clojure.core" "hash-map")
                         (rdr-rt-list (cons (hc-sym "__sqcat") (parts hc-sq-lower-part))))
           (rdr-rt-list (cons (hc-sym "__sqmap") (parts hc-sq-lower))))))
    (else (rdr-rt-list2 (hc-sym "quote") form))))            ; tagged (char/regex/...) etc.

;; a list/vector/set element: a ~@ splice passes through (its seq is spliced by
;; __sqcat), any other item is wrapped (__sq1 <lowered>) so __sqcat flattens it.
(define (hc-sq-lower-part ctx item gsmap)
  (if (rdr-marker? item "unquote-splicing")
      (rdr-marked item)
      (rdr-rt-list2 (hc-sym "__sq1") (hc-sq-lower ctx item gsmap))))

(define (hc-syntax-quote-lower ctx inner)
  (hc-sq-lower ctx inner (make-hashtable string-hash string=?)))

;; --- lowering every marker in a form, before anything can see it -------------
;; Clojure's ` is a READER macro: by the time a program sees a form the backtick
;; is already gone, replaced by its expansion. jolt reads ` to a marker
;; (clojure.core/syntax-quote FORM) and lowers it in the analyzer, which is right
;; for a marker in evaluated position and leaves it VISIBLE everywhere else — a
;; macro reading its own argument forms, or a quoted form. typedclojure's
;; (f/sub-f sb `call-abstract-many* opts) asserts its argument is
;; (quote qualified-sym) and got (clojure.core/syntax-quote call-abstract-many*),
;; so the checker would not load (jolt-024c).
;;
;; So the analyzer lowers every marker in a top-level form up front, at the
;; reader's moment, through this same hc-syntax-quote-lower. A marker is replaced
;; by its lowering and NOT rewalked: it is already fully lowered, nested backticks
;; included (hc-sq-lower-bare does those inside-out).
;;
;; Only the reader's eager shapes are walked. A macro that builds its expansion
;; lazily can still hand back a marker; analyze's own syntax-quote case — the
;; evaluated-position path — is what lowers that one.
(define (hc-sq-expand-all ctx form)
  (hc-walk-form
    (lambda (f)
      (and (rdr-marker? f "syntax-quote") (hc-syntax-quote-lower ctx (rdr-marked f))))
    ;; another visitor: what hc-macro-visit left alone may still need this one
    #f
    form))
;; a ^Type param hint: name is the tag (a symbol, sometimes a string). Resolve it
;; against the record registry (records.ss) so the inference seeds the param as
;; that record — the open-world / cross-ns path where no caller type is inferred.
(define (hc-record-tag-name name)
  (cond ((symbol-t? name) (symbol-t-name name))
        ((string? name) name)
        (else #f)))
;; A record VALUE in a form -- a #ns.Rec{...} literal the reader built because
;; its type was loaded, or a record a macro put in its expansion -- answers its
;; "ns.Name" tag, the namespace (as written, not munged) whose map->Name
;; rebuilds it; anything else answers nil. A deftype instance is not a record.
(define (hc-record-value-tag x) (if (jrec-record? x) (jrec-tag x) jolt-nil))
;; A deftype instance in a form -- a #ns.T[...] literal the reader built, or one
;; a macro put in its expansion -- answers its "ns.Name" tag when that namespace
;; holds the ->Name factory that rebuilds it, as the JVM compiler re-emits an
;; IType constant through its constructor; anything else answers nil.
(define (hc-deftype-value-tag x)
  (if (and (jrec? x) (not (jrec-record? x)))
      (let ((tag (jrec-tag x)))
        (if (and (string? tag) (hashtable-ref chez-deftype-tag-set tag #f))
            (let ((i (rdr-string-rindex-char tag #\.)))
              (if (and i (rdr-bound-fn (substring tag 0 i)
                                       (string-append "->" (substring tag (+ i 1) (string-length tag)))))
                  tag
                  jolt-nil))
            jolt-nil))
      jolt-nil))
;; Values data readers made that have no code of their own, each with the name of the
;; reader's var and the form it was given: reader-value-call answers [ns name form],
;; the call that makes the value again, or nil.
(define hc-reader-values (make-weak-eq-hashtable))
(define hc-reader-values-mu (make-mutex))
(define hc-any-reader-value? #f)
(define (hc-carry-reader-value! v rdr inner)
  (jolt-with-mutex hc-reader-values-mu
    (hashtable-set! hc-reader-values v (jolt-vector (var-cell-ns rdr) (var-cell-name rdr) inner)))
  (set! hc-any-reader-value? #t))
(define (hc-reader-value-call x)
  (if hc-any-reader-value?
      (jolt-with-mutex hc-reader-values-mu (hashtable-ref hc-reader-values x jolt-nil))
      jolt-nil))
;; A java.util collection in a form, embedded by eval or a macro, answers the
;; class whose constructor rebuilds it (java/jutil-colls.ss); anything else nil.
(define (hc-java-coll-value-class x) (or (jutil-rebuild-class x) jolt-nil))
(define (hc-java-coll-value-map? x) (eq? (jutil-coll-kind x) 'map))
;; Its elements in iteration order, a map's as key, value, key, value.
(define (hc-java-coll-value-items x) (list->jolt-vector (jutil-rebuild-items x)))
;; The field values of a deftype instance, in declaration order, as a vector.
(define (hc-deftype-value-fields x)
  (let ((n (jrdesc-nfields (jrec-desc x))))
    (let loop ((i (fx- n 1)) (acc '()))
      (if (fx<? i 0) (apply jolt-vector acc) (loop (fx- i 1) (cons (jrec-field-ref x i) acc))))))
(define (hc-record-type? ctx name)
  (let ((nm (hc-record-tag-name name)))
    (if (and nm (chez-find-ctor-key nm (hc-current-ns ctx))) #t #f)))
(define (hc-record-ctor-key ctx name)
  (let ((nm (hc-record-tag-name name)))
    (or (and nm (chez-find-ctor-key nm (hc-current-ns ctx))) jolt-nil)))
;; The class the compile namespace maps CLASS to, by its registered name, or nil when
;; it maps the name to none -- what a constructor, a static, a dot form or an array
;; symbol means by it, as Compiler.maybeResolveIn does. A type the namespace
;; defines and one it imports are two ways to have the mapping (protocols.ss
;; ns-class-name): tools.reader's PushbackReader is its own, rewrite-clj's is
;; java.io's, whichever loaded last. A name with a dot is a class in full, and
;; alias/Name the type of the namespace the alias names (SCI builds
;; sci.impl.types/Reified this way).
;;
;; A default import (Math, String) answers nil unless the namespace has another
;; class by the name: every namespace has it, imported again or not, and the
;; compiler's tables know it by its simple name.
(define (hc-type-of-factory ns name)
  ;; a type whose definition is analyzed and has not run has its shape alone
  (and (hashtable-ref chez-record-shapes-tbl (string-append ns "/->" name) #f)
       (string-append ns "." name)))
(define (hc-deftype-ctor-class ctx class)
  (let* ((nm (jolt-str-render-one class))
         (cns (hc-current-ns ctx))
         (slash (proto-str-index nm #\/)))
    (or (if slash
            (let ((seg (substring nm 0 slash)))
              (hc-type-of-factory (or (chez-resolve-alias cns seg) seg)
                                  (substring nm (fx+ slash 1) (string-length nm))))
            (or (deftype-tag-of-name nm)
                (let ((c (ns-class-name cns nm)))
                  (and c (not (equal? c (jolt-default-import-fqn nm))) c))
                (hc-type-of-factory cns nm)))
        jolt-nil)))
;; The class NS's var NAME names: a type of NS's, or what an import holds; nil for
;; any other var. How a hint written with a simple name finds its class.
(define (hc-deftype-var-class ns name)
  (or (ns-class-name ns name) (hc-type-of-factory ns name) jolt-nil))
;; record + protocol-method shapes for the inference, from the runtime registries
;; (records.ss) populated as deftype/defprotocol forms load.
(define (hc-record-field-kw? kw) (chez-record-field-kw? kw))
(define (hc-record-shapes ctx) (chez-record-shapes-map))
(define (hc-protocol-methods ctx) (chez-protocol-methods-map))
;; Do the optimizing passes run at all? On for every build that is not --dev,
;; and for nothing else: the runtime compile spine (REPL, load-string, runtime
;; require) leaves it off, because a form compiled there must stay redefinable.
;;
;; ONE flag. There were two -- hc-optimize? for --opt and hc-release? for
;; release -- and (or …) of them was the only thing either was ever read for, so
;; they were the same question asked twice. That duplication is what let the
;; inline gate below read "--opt" when it meant "closed world".
(define hc-optimize? #f)
(define (set-optimize! on) (set! hc-optimize? on))
;; ...or for the one form the runtime compile spine is compiling under
;; (binding [*compiler-options* {:direct-linking true}] ...), JVM Clojure's opt-in
;; to the same closed-world commitment (#1377). A thread parameter, not a global:
;; *compiler-options* is a dynamic var, so two threads loading code can ask for
;; different linkage, and the build flags above must not leak into either.
(define hc-form-direct-link (sa-make-fresh-parameter #f))
;; Does the current thread's *compiler-options* ask for direct linking?
(define hc-kw-direct-linking (keyword #f "direct-linking"))
(define hc-read-compiler-options (hc-var-reader "clojure.core" "*compiler-options*"))
(define (hc-compiler-direct-linking?)
  (let ((o (hc-read-compiler-options)))
    (and (pmap? o) (jolt-truthy? (jolt-get o hc-kw-direct-linking jolt-nil)))))
(define (hc-inference-enabled? ctx) (or hc-optimize? (hc-form-direct-link)))
;; Inline requires direct-link, and that is the WHOLE condition: splicing a defn
;; body at a call site is sound exactly when the callee's var cannot be redefined
;; out from under the copy, which is the closed world direct-linking commits to.
;; A ^:dynamic/^:redef def, --no-direct-link and --dev all stay var-routed, so
;; none of them splice.
;;
;; It used to also require hc-optimize? -- i.e. --opt -- which made the DEFAULT
;; release build emit a real call everywhere the optimized build emitted a spliced
;; body, and Chez cannot make that up: it does not inline across top-level forms
;; in a compiled file. That was a policy dial on a pass whose precondition is a
;; correctness property, so it is gone rather than defaulted differently. There is
;; no configuration in which the un-spliced code is preferable to the spliced code
;; at the same linkage, so there is no reason to keep a second path to test.
(define hc-direct-link? #f)
(define (set-direct-link-flag! on) (set! hc-direct-link? on))
(define (hc-inline-enabled? ctx) (or hc-direct-link? (hc-form-direct-link)))
;; Guarded inlining (#1713): the open-world spine (`jolt run`, a REPL) splices a
;; small fn's body too, behind a test that the callee's var still holds the
;; procedure that body was compiled into -- (if (eq? (jolt-var-fn CELL) ROOT)
;; <body> <call>) -- so a redefinition, binding or with-redefs takes the call.
;; ROOT is read when the caller loads, and only if the def that set the root
;; stamped the same token the splice carries (rt.ss jolt-inline-root), so a
;; cached caller loaded after the callee was redefined at a REPL never runs the
;; old body. The CLI turns it on as the image boots (loader.ss); a build turns
;; it off (it direct-links or stays fully var-routed), as do the gates.
;; hc-guarded-inline-on is the switch; the spine opens hc-form-guarded around
;; each form it compiles with tracing off (compile-eval.ss), since the trace
;; reporter does not reconstruct a spliced fn's frame there, and an error report
;; under the default trace names every fn as it ran.
(define hc-guarded-inline-on #f)
(define (set-guarded-inline-flag! on) (set! hc-guarded-inline-on on))
(define hc-form-guarded (sa-make-fresh-parameter #f))
(define (hc-guarded-inline? ctx)
  (and (hc-form-guarded) (not (hc-inline-enabled? ctx))))
;; Either kind of runtime-spine splicing: direct-linked forms, or guarded ones.
(define (hc-spine-splicing?) (or (hc-form-direct-link) (hc-form-guarded)))
;; Inline-body registry: jolt.passes stashes an inline-eligible defn's
;; {:params :body :nhints :ret} here (keyed ns/name) as its form is optimized;
;; jolt.passes.inline fetches it to splice the body at a call site. The stash is an
;; opaque jolt value to the host — IR maps round-tripping through the table.
;; Shared across compilations on purpose — that is what makes cross-namespace
;; inlining possible — so it is written from every thread compiling once
;; namespaces load in parallel. Concurrent inserts into a strong hashtable lose
;; each other, and a lost stash is an inline that silently does not happen. The
;; fetch is a single-key read and stays unlocked: it sits at every candidate call
;; site, and an unlocked read of a strong table is safe (see var-table in rt.ss).
(define inline-stash-table (make-hashtable string-hash string=?))
(define inline-stash-mu (make-mutex))
;; Has this var been defined more than once, with a value, in the program loaded
;; so far? The inline pass asks before stashing: splicing a var that is redefined
;; later freezes whichever definition was current when the CALLER compiled, so one
;; binary answers two ways depending which side of the second def a call site sat
;; on (jolt-rtjm). `jolt build` loads the whole app from source before it emits any
;; of it, so the answer is already final by stash time.
;;
;; Conservative in the harmless direction: a var redefined for any reason at all
;; (the post-prelude native clobber, a reloaded namespace) loses its stash and
;; keeps a real call, which is exactly what it compiles to without direct-linking.
;; Every callee the inline pass actually spliced somewhere, "ns/name". A callee
;; whose every call site was spliced has no reference left in the emitted code, so
;; the tree-shake graph walk drops its def -- and the def's record is where the
;; (jolt-register-source! …) lives, which is the only thing that maps an inlined
;; frame back to ns/name (file:line). A --tree-shake binary then printed ONE frame
;; where the same build unshaken printed three (jolt-o13s). dce.ss roots this set,
;; so the identity survives the shake.
;;
;; Recorded at the SPLICE, not at the stash: a stashed fn nobody spliced is still
;; genuinely dead and should still shake away.
(define inline-spliced-set (make-hashtable string-hash string=?))
(define (hc-mark-spliced! ctx ns-name nm)
  (jolt-with-mutex inline-stash-mu
    (hashtable-set! inline-spliced-set (string-append ns-name "/" nm) #t))
  jolt-nil)
;; Start a build's emission from what its own forms stash and splice. An earlier
;; emission of the same namespaces (a whole-program retry, the last in-process
;; build) or the load phase leaves bodies a form emitted BEFORE the def would
;; splice, so a call that has to fail on the unbound var would succeed.
(define (inline-forget-namespaces! nss)
  (let ((ht (make-hashtable string-hash string=?)))
    (for-each (lambda (ns) (hashtable-set! ht ns #t)) nss)
    (jolt-with-mutex inline-stash-mu
      (hashtable-clear! inline-spliced-set)
      (vector-for-each
        (lambda (fqn)
          (let ((ns (let loop ((i 0))
                      (cond ((fx= i (string-length fqn)) fqn)
                            ((char=? (string-ref fqn i) #\/) (substring fqn 0 i))
                            (else (loop (fx+ i 1)))))))
            (when (hashtable-contains? ht ns)
              (hashtable-delete! inline-stash-table fqn)
              (hashtable-delete! inline-stash-owner fqn))))
        (hashtable-keys inline-stash-table)))))
(define (inline-spliced-fqns)
  (jolt-with-mutex inline-stash-mu (vector->list (hashtable-keys inline-spliced-set))))
;; Is the var's live cell linked to its jv$ binding (rt.ss def-var-linked!)? A
;; form the runtime spine compiles direct-linked may apply a var's binding only
;; then: remove-ns or ns-unmap drop the cell and leave the binding behind, and a
;; later def interns a fresh, unlinked cell the binding never hears about.
(define (hc-var-linked? ctx ns-name nm)
  (let ((c (var-cell-lookup ns-name nm)))
    (if (and c (var-linked-symbol c)) #t jolt-nil)))
;; Is the var still the method defprotocol made? The method def puts the
;; protocol's var under :protocol in its metadata, and any later def of the
;; name -- a defmulti or defn over it, or a fresh var after ns-unmap -- replaces
;; that metadata, so the inference's protocol-method registry entry is only good
;; while this holds.
;;
;; A method of a protocol defined :extend-via-metadata answers no here either: its
;; shim consults the receiver's metadata between the type's own impls and extend's
;; (protocols.ss protocol-resolve-meta), so the receiver's type alone does not
;; decide the impl, and a PIC or devirtualized resolve in place of the shim would
;; skip the metadata. The protocol value is read now, through its var, so a
;; redefinition with or without the option is what the next compile sees.
(define hc-kw-protocol (keyword #f "protocol"))
(define hc-kw-extend-via-metadata (keyword #f "extend-via-metadata"))
(define (hc-protocol-method-var? ctx ns-name nm)
  (let ((c (var-cell-lookup ns-name nm)))
    (if (and c
             (let* ((m (var-cell-meta c))
                    (pv (and (pmap? m) (jolt-get m hc-kw-protocol jolt-nil))))
               (and pv (jolt-truthy? pv)
                    (not (and (var-cell? pv)
                              (let ((p (var-cell-root pv)))
                                (and (pmap? p)
                                     (jolt-truthy? (jolt-get p hc-kw-extend-via-metadata jolt-nil)))))))))
        #t jolt-nil)))
;; Is the var the factory a deftype or defrecord made, so that a call of it makes one?
;; Any later def of the name, (defn ->P ..), is a fn like another.
(define (hc-type-factory? ctx ns-name nm)
  (let ((c (var-cell-lookup ns-name nm)))
    (if (or (not c) (not (var-cell-defined? c))
            (let ((shape (hashtable-ref chez-record-shapes-tbl (string-append ns-name "/" nm) #f)))
              (or (not shape)
                  (let ((root (var-cell-root c))
                        (tag (vector-ref shape 2)))
                    (or (eq? root (hashtable-ref type-factories-tbl tag #f))
                        (eq? root (hashtable-ref class-ctors-tbl tag #f)))))))
        #t jolt-nil)))
;; Is the var dynamic NOW? A direct-linked def can be made dynamic after it ran
;; (.setDynamic), and a form compiled after that must read it through the var
;; so a binding reaches it -- the JVM asks the Var the same question when it
;; compiles each reference.
(define (hc-var-dynamic? ctx ns-name nm)
  (let ((c (var-cell-lookup ns-name nm)))
    (if (and c (var-cell-dynamic? c)) #t jolt-nil)))
;; Is the var's root, right now, a procedure that takes NARGS arguments? A
;; direct-linked call applies the var's jv$ binding as a Scheme procedure, which
;; is only right while the root is one and admits that arity. A later defmulti
;; or (def f {:a 1}) over a fn makes it something jolt-invoke must dispatch, and
;; a wrong-arity call must reach jolt-invoke to raise the ArityException that
;; names the fn instead of Chez's bare "incorrect number of arguments". A build
;; has loaded the whole program before it emits, so the root it sees is the
;; one the binary runs with.
(define (hc-var-root-callable? ctx ns-name nm nargs)
  (let ((c (var-cell-lookup ns-name nm)))
    (if (and c (fixnum? nargs)
             (let ((r (var-cell-root c)))
               (and (procedure? r) (fxlogbit? nargs (procedure-arity-mask r)))))
        #t jolt-nil)))
;; What a form compiled direct-linked on the runtime spine may rely on in a
;; call to NS/NM with NARGS args: [token type] when the var's latest
;; direct-linked def stamped a return type (rt.ss jolt-dl-mark!) and the var
;; still holds the procedure that def made, linked, not dynamic, and taking that
;; many args, and not opted out since by .setDynamic or ^:redef meta
;; (hc-var-opted-out?) -- the call the back end then links to that procedure
;; (jolt.backend-scheme.dl/call-target). nil anywhere else, a build included: its
;; whole-program fixpoint types calls itself, and keeps them redefinable.
(define (hc-dl-mark ctx ns-name nm nargs)
  (let* ((c (and (hc-form-direct-link) (var-cell-lookup ns-name nm)))
         (e (and c (jolt-dl-mark-of c)))
         (r (and e (var-cell-root c))))
    (if (and e (eq? (vector-ref e 1) r) (procedure? r) (fixnum? nargs)
             (fxlogbit? nargs (procedure-arity-mask r))
             (var-linked-symbol c) (not (hc-var-opted-out? c)))
        (jolt-vector (vector-ref e 0) (vector-ref e 2))
        jolt-nil)))
;; The salt in a def's literal site ids (rt.ss jolt-site-const) and in its
;; guarded-inline token (rt.ss jolt-inline-mark!), from the def's analyzed NODE.
;; A build emits each def once and caches a namespace's compiled unit on its
;; text, so its ids are the def's name and the literal's position: "". The
;; runtime spine can compile the same def again in one process (a REPL re-eval)
;; and replays code an earlier process compiled (the AOT cache),
;; so a splice's guard must fail against any other body of the var: the salt is
;; a 60-bit digest of the node as printed. A redefinition with another body, or
;; the same source expanding differently because a macro changed, gets another
;; salt, and the guard (which also requires the var's root to be the procedure
;; that was stamped) refuses the old copy. The same body gets the same salt, so
;; the same def compiles to the same text, and a copy of it is that body.
;; Printed with the print vars at their defaults: under a program's
;; *print-length* or *print-level* two bodies that differ past the limit print
;; the same, and would share a salt and so each other's site constants and token.
(define (hc-site-const-salt ctx node)
  (if (hc-spine-splicing?)
      (string-append "@" (number->string (jolt-text-hash60 (hc-salt-print node)) 36))
      ""))
(define (hc-salt-print node)
  (jolt-with-thread-bindings
    (jolt-hash-map (jolt-var "clojure.core" "*print-length*") jolt-nil
                   (jolt-var "clojure.core" "*print-level*") jolt-nil
                   (jolt-var "clojure.core" "*print-meta*") #f)
    (lambda () (jolt-pr-str node))))
;; Does the var hold something other than its first definition gave it? Another def leaves
;; a mark (rt.ss var-redefined?). Another root, as from alter-var-root, counts for a seed
;; var, and only until its own fn is back, as with-redefs puts it.
(define (hc-var-redefined? ctx ns-name nm)
  (if (or (var-redefined? ns-name nm) (seed-fn-replaced? ns-name nm)) #t jolt-nil))
;; seed var -> the fn it booted with, kept from the first time its root is written again
(define seed-fn-roots (make-eq-hashtable))
(define seed-fn-roots-mu (make-mutex))
(define seed-fn-roots-any? #f)
(define (seed-fn-root-written! c)
  (let ((root (var-cell-root c)))
    (when (and (procedure? root) (hc-seed-ns? (var-cell-ns c)))
      (jolt-with-mutex seed-fn-roots-mu
        (unless (hashtable-contains? seed-fn-roots c)
          (hashtable-set! seed-fn-roots c root)
          (memory-order-release)
          (set! seed-fn-roots-any? #t))))))
(define (seed-fn-replaced? ns-name nm)
  (and seed-fn-roots-any?
       (let* ((c (var-cell-lookup ns-name nm))
              (own (and c (jolt-with-mutex seed-fn-roots-mu (hashtable-ref seed-fn-roots c #f)))))
         (and own (not (eq? own (var-cell-root c)))))))
(define (hc-stash-inline! ctx ns-name nm m)
  (let ((fqn (string-append ns-name "/" nm)))
    (jolt-with-mutex inline-stash-mu
      (hashtable-set! inline-stash-table fqn m)
      (if (and (hc-spine-splicing?) (not (jolt-nil? m)))
          (let ((c (jolt-var ns-name nm)))
            (hashtable-set! inline-stash-pending c #t)
            (hashtable-set! inline-stash-owner fqn c))
          (hashtable-delete! inline-stash-owner fqn))))
  jolt-nil)
;; A body stashed by a form the runtime spine compiled direct-linked is good
;; only until its var is written again. `jolt build` loads the whole program
;; before it compiles any of it, so var-redefined? already knows every later
;; def at stash time; a REPL does not, and a later (defn f …), (defmulti f …),
;; alter-var-root or with-redefs must stop callers compiled after it splicing
;; the body f had before. The stash is taken while the def COMPILES, so the
;; first root write after it is that def running: it moves the cell from
;; pending to live, and the next write drops the stash.
(define inline-stash-pending (make-eq-hashtable))
(define inline-stash-live (make-eq-hashtable))
;; fqn -> the cell a runtime stash was taken for. remove-ns / ns-unmap drop the
;; cell without writing it, and the next (defn f …) interns a fresh one, so a
;; stash is spliced only while the var resolves to the cell it was taken for
;; and that cell's def has run (hc-inline-ir).
(define inline-stash-owner (make-hashtable string-hash string=?))
(define (inline-stash-root-written! c)
  (unless (and (fx= 0 (hashtable-size inline-stash-pending))
               (fx= 0 (hashtable-size inline-stash-live)))
    (jolt-with-mutex inline-stash-mu
      (cond ((hashtable-contains? inline-stash-pending c)
             (hashtable-delete! inline-stash-pending c)
             (hashtable-set! inline-stash-live c #t))
            ((hashtable-contains? inline-stash-live c)
             (hashtable-delete! inline-stash-live c)
             (hashtable-delete! inline-stash-table
                                (string-append (var-cell-ns c) "/" (var-cell-name c))))))))
(set-var-root-write-hook! (lambda (c) (inline-stash-root-written! c) (seed-fn-root-written! c)))
;; A var made dynamic (.setDynamic) or given ^:redef meta after its body was
;; stashed opts out the same way a def written ^:dynamic does: neither writes the
;; root, so the stash outlives it, and a caller compiled afterwards must go
;; through the var for binding and with-redefs to reach it, as on the JVM.
(define (hc-var-opted-out? c)
  (and c
       (or (var-cell-dynamic? c)
           (let ((m (var-cell-meta c)))
             (and (pmap? m)
                  (or (jolt-truthy? (jolt-get m hc-kw-dynamic jolt-nil))
                      (jolt-truthy? (jolt-get m hc-kw-redef jolt-nil))))))))
(define (hc-inline-ir ctx ns-name nm)
  (let* ((fqn (string-append ns-name "/" nm))
         (owner (hashtable-ref inline-stash-owner fqn #f))
         (cell (var-cell-lookup ns-name nm)))
    (if (or (and owner
                 (not (and (eq? owner cell)
                           (hashtable-contains? inline-stash-live owner))))
            (hc-var-opted-out? cell))
        jolt-nil
        (or (hashtable-ref inline-stash-table fqn #f) jolt-nil))))

;; --- direct-link of a seed var --------------------------------------------------
;; The back end asks this before emitting a call to a var it did not define in
;; this build: may the site bind the var's ROOT procedure once, at load, and
;; call it directly? The answer is the same closed-world rule an app def gets
;; under direct-link, applied to the seed image:
;;   - the var's namespace was already defined when the runtime image booted
;;     (ldr-runtime-image-ns-copy — the set build.ss reads as bld-boot-loaded),
;;     so it is preloaded ahead of every app def and NOT emitted by this build;
;;   - its root is a procedure whose arity mask admits the call's arity, so the
;;     direct call cannot land on a keyword/map/multimethod or a wrong arity
;;     (those keep jolt-invoke, which owns the ArityException);
;;   - it is not ^:dynamic or ^:redef (the closed-world opt-outs), and the app
;;     has not redefined it (var-redefined?).
;; What changes for such a site is what changes under the JVM's direct linking:
;; a later alter-var-root / with-redefs of the var is not seen by the compiled
;; call. `jolt run` never direct-links, so the REPL and with-redefs in tests
;; keep the var-routed call.
(define hc-seed-ns-tbl #f)
;; The boot that owns the runtime supplies the set: loader.ss installs its
;; boot-time copy (ldr-runtime-image-ns-copy — the same set build.ss reads as
;; bld-boot-loaded) for the CLI and `jolt build`, and gate-boot.ss snapshots the
;; var table after the image loads for the pass gates. A boot that installs
;; nothing (the Gambit host) direct-links no seed var, which is the safe answer.
(define hc-seed-ns-source #f)
;; The one seam a driver calls when the runtime image has finished booting —
;; every namespace with vars is image-defined, no user code has run — with the
;; thunk that answers that set. Two things follow from "booted": the seed set
;; the direct-link rule reads, and the end of the boot's own re-assertions of
;; its natives, which are not redefinitions to anything compiled from here on
;; (rt.ss var-redefined-clear!).
(define (hc-runtime-image-booted! source)
  (set! hc-seed-ns-source source)
  (var-redefined-clear!))
(define (hc-seed-ns? ns)
  (and hc-seed-ns-source
       (begin
         (unless hc-seed-ns-tbl (set! hc-seed-ns-tbl (hc-seed-ns-source)))
         (hashtable-ref hc-seed-ns-tbl ns #f))))
(define hc-kw-dynamic (keyword #f "dynamic"))
(define hc-kw-redef (keyword #f "redef"))
;; Is NS-NAME/NM, right now, a protocol method fn defprotocol defined, called
;; with at least the receiver? Answers [proto method] -- the names its dispatch
;; resolves by -- so the back end can dispatch at the call site on the
;; receiver's own impl (protocols.ss jrdesc-vtable-ref, #1713), else nil. A
;; protocol with :extend-via-metadata answers a third element, true: its
;; metadata comes ahead of an extend-type impl the dispatch vector also holds,
;; so the site keeps only the declared-impl test a redefinition needs. Not for
;; a var that is dynamic, whose root is no longer a procedure, or whose meta no
;; longer names the protocol: a plain def over the method drops :protocol, and
;; on the JVM a call compiled after it is a plain call.
(define (hc-protocol-call-key ctx ns-name nm nargs)
  (let* ((e (jolt-with-mutex rec-tbl-mu
              (hashtable-ref chez-protocol-methods-tbl (string-append ns-name "/" nm) #f)))
         (cell (and e (var-cell-lookup ns-name nm)))
         (p (and cell
                 (let* ((pk (car e))
                        (slash (let loop ((i (fx- (string-length pk) 1)))
                                 (cond ((fx<? i 0) #f)
                                       ((char=? (string-ref pk i) #\/) i)
                                       (else (loop (fx- i 1))))))
                        (pc (and slash (var-cell-lookup (substring pk 0 slash)
                                                        (substring pk (fx+ slash 1) (string-length pk))))))
                   (and pc (var-cell-root pc))))))
    (if (and p (pmap? p) (fixnum? nargs) (fx>=? nargs 1)
             (procedure? (var-cell-root cell))
             (not (var-cell-dynamic? cell))
             (let ((m (var-cell-meta cell)))
               (and (pmap? m) (jolt-truthy? (jolt-get m hc-kw-protocol jolt-nil)))))
        (jolt-vector (car e) (cdr e)
                     (jolt-truthy? (jolt-get p hc-kw-extend-via-metadata jolt-nil)))
        jolt-nil)))
(define (hc-seed-callable? ctx ns-name nm nargs)
  (let ((cell (var-cell-lookup ns-name nm)))
    (if (and cell
             (hc-seed-ns? ns-name)
             (var-cell-defined? cell)
             (procedure? (var-cell-root cell))
             (fixnum? nargs)
             (fxlogbit? nargs (procedure-arity-mask (var-cell-root cell)))
             (let ((m (var-cell-meta cell)))
               (or (not m) (jolt-nil? m)
                   (and (not (jolt-truthy? (jolt-get m hc-kw-dynamic jolt-nil)))
                        (not (jolt-truthy? (jolt-get m hc-kw-redef jolt-nil))))))
             (not (var-redefined? ns-name nm)))
        ;; a var the seed minted direct-linked answers its jv$ binding name, so
        ;; the site applies the binding (rt.ss var-linked-symbol); any other
        ;; seed var answers #t and the site hoists its root at load
        (let ((sym (var-linked-symbol cell)))
          (if sym (symbol->string sym) #t))
        jolt-nil)))

;; --- declare the hot clojure.core primitives so resolve-global sees them ------
;; Mirrors backend_scheme.clj native-ops keys (op-registry entries with a :call)
;; minus the internal protocol-dispatch{1,2,3} emit helpers, which are not
;; clojure.core names. The emitter lowers each of these inline, so the declared
;; cell's unbound root is never deref'd. host/chez/manifest-check.sh fails CI if
;; this list drifts from native-ops.
(define hc-native-op-names
  '("+" "-" "*" "/" "<" ">" "<=" ">=" "=" "==" "inc" "dec" "not" "min" "max"
    "mod" "rem" "quot" "vector" "hash-map" "hash-set" "conj" "get" "nth" "count"
    "assoc" "dissoc" "contains?" "find" "empty?" "peek" "pop" "first" "rest" "next" "seq"
    "cons" "list" "reverse" "last" "map" "filter" "remove" "reduce" "reduce-kv" "into" "concat"
    "apply" "range" "take" "drop" "keys" "vals" "even?" "odd?" "pos?" "neg?"
    "zero?" "identity" "nil?" "some?" "double?" "identical?" "ex-info"
    ;; not a public name — the deftype macro's field bindings lower through it
    ;; (records.ss jrec-field). Declared here like the rest so the list matches
    ;; native-ops, which manifest-check.sh enforces.
    "__deftype-field"
    ;; ...and its field reads and writes by slot (records-dispatch.ss
    ;; jrec-slot-read / jrec-slot-write!)
    "__deftype-slot" "__deftype-mutable-slot" "__deftype-slot-set!"
    ;; the `lazy-seq` macro's two halves (lazy-bridge.ss): internal names too
    "make-lazy-seq" "coll->cells" "chunked-seq?"
    ;; doseq's chunk walk (natives-transduce.ss): internal names too
    "__chunk-vec" "__chunk-start" "__chunk-end" "__chunk-after" "__chunk-nth"
    ;; what a case of ints looks its value up by, and what delay makes its value with
    "__case-int" "make-delay"
    "aget" "aset" "alength"
    "bit-and" "bit-or" "bit-xor" "bit-not"
    "bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"
    "unchecked-add" "unchecked-subtract" "unchecked-multiply"
    "unchecked-inc" "unchecked-dec" "unchecked-negate"
    "unchecked-add-int" "unchecked-subtract-int" "unchecked-multiply-int"
    "unchecked-divide-int" "unchecked-remainder-int"
    "unchecked-inc-int" "unchecked-dec-int" "unchecked-negate-int"
    ;; their *unchecked-math* twins, internal names the analyzer rewrites an
    ;; -int call to in such a file (natives-seq.ss)
    "__unchecked-add-int" "__unchecked-subtract-int" "__unchecked-multiply-int"
    "__unchecked-divide-int" "__unchecked-remainder-int"
    "__unchecked-inc-int" "__unchecked-dec-int" "__unchecked-negate-int"))
(for-each (lambda (nm) (declare-var! "clojure.core" nm)) hc-native-op-names)
;; A ^:private one of these (doseq's __chunk-* walk helpers, __case-int) is plumbing a core
;; macro's expansion calls from the user's namespace: the back end lowers the
;; call to its procedure and never reads the var, so the not-public check that
;; guards a var reference does not apply to it (hc-resolve-global).
(define hc-native-op-name-table
  (let ((t (make-hashtable string-hash string=?)))
    (for-each (lambda (nm) (hashtable-set! t nm #t)) hc-native-op-names)
    t))


;; --- install: bind the contract into the jolt.host namespace -----------------
(define (hc-install!)
  (def-var! "jolt.host" "form-sym?" hc-sym?)
  (def-var! "jolt.host" "form-sym-name" hc-sym-name)
  (def-var! "jolt.host" "form-sym-ns" hc-sym-ns)
  (def-var! "jolt.host" "form-sym-meta" hc-sym-meta)
  (def-var! "jolt.host" "form-coll-meta" hc-coll-meta)
  (def-var! "jolt.host" "form-replayed-const" hc-replayed-const)
  (def-var! "jolt.host" "form-list?" hc-list?)
  (def-var! "jolt.host" "form-vec?" hc-vec?)
  (def-var! "jolt.host" "form-map?" hc-map?)
  (def-var! "jolt.host" "form-set?" hc-set?)
  (def-var! "jolt.host" "form-char?" hc-char?)
  (def-var! "jolt.host" "form-char-code" hc-char-code)
  (def-var! "jolt.host" "form-literal?" hc-literal?)
  (def-var! "jolt.host" "form-keyword?" hc-keyword?)
  (def-var! "jolt.host" "form-regex?" hc-regex?)
  (def-var! "jolt.host" "form-tagged?" hc-tagged?)
  (def-var! "jolt.host" "form-tag-name" hc-tag-name)
  (def-var! "jolt.host" "form-inst?" hc-inst?)
  (def-var! "jolt.host" "form-uuid?" hc-uuid?)
  (def-var! "jolt.host" "form-ns-value?" hc-ns-value?)
  (def-var! "jolt.host" "form-ns-value-name" hc-ns-value-name)
  (def-var! "jolt.host" "form-var-value?" hc-var-value?)
  (def-var! "jolt.host" "form-var-value-ns" hc-var-value-ns)
  (def-var! "jolt.host" "form-var-value-name" hc-var-value-name)
  (def-var! "jolt.host" "form-class-value?" hc-class-value?)
  (def-var! "jolt.host" "form-class-value-name" hc-class-value-name)
  (def-var! "jolt.host" "unchecked-math?" hc-unchecked-math?)
  (def-var! "jolt.host" "allow-unresolved-vars?" hc-allow-unresolved-vars?)
  (def-dynvar! "jolt.host" "*invoke-rewrite*" jolt-nil)
  (def-var! "jolt.host" "invoke-rewriter" hc-invoke-rewriter)
  (def-var! "jolt.host" "form-bigdec?" hc-bigdec?)
  (def-var! "jolt.host" "form-bigdec-source" hc-bigdec-source)
  (def-var! "jolt.host" "form-float-value?" hc-float-value?)
  (def-var! "jolt.host" "form-float-value-double" hc-float-value-double)
  (def-var! "jolt.host" "form-bigdec-value?" hc-bigdec-value?)
  (def-var! "jolt.host" "form-bigdec-value-source" hc-bigdec-value-source)
  (def-var! "jolt.host" "form-inst-value?" hc-inst-value?)
  (def-var! "jolt.host" "form-inst-value-source" hc-inst-value-source)
  (def-var! "jolt.host" "form-uuid-value?" hc-uuid-value?)
  (def-var! "jolt.host" "form-uuid-value-source" hc-uuid-value-source)
  (def-var! "jolt.host" "form-elements" hc-elements)
  (def-var! "jolt.host" "form-vec-items" hc-vec-items)
  (def-var! "jolt.host" "form-set-items" hc-set-items)
  (def-var! "jolt.host" "form-map-pairs" hc-map-pairs)
  (def-var! "jolt.host" "form-regex-source" hc-regex-source)
  (def-var! "jolt.host" "form-inst-source" hc-inst-source)
  (def-var! "jolt.host" "form-uuid-source" hc-uuid-source)
  (def-var! "jolt.host" "form-position" hc-form-position)
  (def-var! "jolt.host" "form-line" hc-form-line)
  ;; a number literal in CHEZ syntax for the backend's emitted source — jolt's
  ;; own str follows the reference printer (bigint N suffix, E exponents),
  ;; which Chez's reader rejects
  (def-var! "jolt.host" "chez-number-literal" (lambda (n) (number->string n)))
  (def-var! "jolt.host" "form-special?" hc-special?)
  (def-var! "jolt.host" "compile-ns" hc-current-ns)
  ;; A ctx for a DIFFERENT namespace than the one being compiled. The analyzer
  ;; needs one to re-analyze a registered fn literal's SOURCE form in the ns it
  ;; was compiled in (jolt-5n2p): its free symbols resolve there and not at the
  ;; site the value was spliced into, which is the same reason the image restore
  ;; path compiles its wrapper in (image-fnsrc-ns x).
  (def-var! "jolt.host" "ctx-for-ns" (lambda (ns) (make-analyze-ctx ns)))
  (def-var! "jolt.host" "late-bind?" hc-late-bind?)
  (def-var! "jolt.host" "form-macro?" hc-macro?)
  (def-var! "jolt.host" "class-head-refusal"
    (lambda (ctx sym) (or (hc-class-head-refusal ctx sym) jolt-nil)))
  (def-var! "jolt.host" "form-expand-1" hc-expand-1)
  (def-var! "jolt.host" "resolve-global" hc-resolve-global)
  (def-var! "jolt.host" "resolvable-names" hc-resolvable-names)
  (def-var! "jolt.host" "host-class-name?" hc-host-class-name?)
  (def-var! "jolt.host" "ns-shaped-name?" hc-ns-shaped-name?)
  (def-var! "jolt.host" "namespace-for" hc-namespace-for)
  (def-var! "jolt.host" "late-bound-namespace?" hc-late-bound-namespace?)
  (def-var! "jolt.host" "host-intern!" hc-intern!)
  (def-var! "jolt.host" "form-syntax-quote-lower" hc-syntax-quote-lower)
  (def-var! "jolt.host" "form-syntax-quote-expand" hc-sq-expand-all)
  (def-var! "jolt.host" "record-type?" hc-record-type?)
  (def-var! "jolt.host" "record-value-tag" hc-record-value-tag)
  (def-var! "jolt.host" "deftype-value-tag" hc-deftype-value-tag)
  (def-var! "jolt.host" "deftype-value-fields" hc-deftype-value-fields)
  (def-var! "jolt.host" "java-coll-value-class" hc-java-coll-value-class)
  (def-var! "jolt.host" "reader-value-call" hc-reader-value-call)
  (def-var! "jolt.host" "java-coll-value-map?" hc-java-coll-value-map?)
  (def-var! "jolt.host" "java-coll-value-items" hc-java-coll-value-items)
  (def-var! "jolt.host" "record-ctor-key" hc-record-ctor-key)
  (def-var! "jolt.host" "deftype-ctor-class" hc-deftype-ctor-class)
  (def-var! "jolt.host" "deftype-var-class" hc-deftype-var-class)
  (def-var! "jolt.host" "record-field-kw?" hc-record-field-kw?)
  (def-var! "jolt.host" "record-shapes" hc-record-shapes)
  (def-var! "jolt.host" "protocol-methods" hc-protocol-methods)
  (def-var! "jolt.host" "inline-enabled?" hc-inline-enabled?)
  (def-var! "jolt.host" "guarded-inline?" hc-guarded-inline?)
  (def-var! "jolt.host" "inference-enabled?" hc-inference-enabled?)
  (def-var! "jolt.host" "var-dynamic?" hc-var-dynamic?)
  (def-var! "jolt.host" "site-const-salt" hc-site-const-salt)
  (def-var! "jolt.host" "dl-mark" hc-dl-mark)
  (def-var! "jolt.host" "protocol-method-var?" hc-protocol-method-var?)
  (def-var! "jolt.host" "type-factory?" hc-type-factory?)
  (def-var! "jolt.host" "var-linked?" hc-var-linked?)
  (def-var! "jolt.host" "var-root-callable?" hc-var-root-callable?)
  (def-var! "jolt.host" "inline-ir" hc-inline-ir)
  (def-var! "jolt.host" "stash-inline!" hc-stash-inline!)
  (def-var! "jolt.host" "var-redefined?" hc-var-redefined?)
  (def-var! "jolt.host" "seed-callable?" hc-seed-callable?)
  (def-var! "jolt.host" "protocol-call-key" hc-protocol-call-key)
  (def-var! "jolt.host" "mark-spliced!" hc-mark-spliced!))

(hc-install!)

;; --- jolt.scheme's lookup half -----------------------------------------------
;; scheme-proc resolves a top-level Scheme binding at CALL time, through the
;; adapter's global-reflection seam (sa-baked-global — portcheck pins the raw
;; top-level-value/bound? primitives to scheme-adapter-runtime.ss). Its #f
;; sentinel conflates "unbound" with "bound to #f", which is fine here: this
;; fetches PROCEDURES, and a procedure is never #f. An unbound name answers a
;; catchable ex-info rather than Chez's raw error, because "you typo'd the
;; primitive" is the hatch's everyday failure — and in a tree-shaken binary it
;; is also how a shaken-out primitive reports itself. It lives HERE, in the
;; runtime half, because it needs no compiler: a build that drops the compiler
;; image (build.ss drop-compiler?) leaves compile-eval.ss out, and a program
;; whose only hatch use is jolt.scheme/proc must still answer. Its sibling
;; scheme-eval-string, which does compile, stays in compile-eval.ss.
(def-var! "jolt.host" "scheme-proc"
  (lambda (name)
    (let ((sym (string->symbol (jolt-need-string name))))
      (let ((v (sa-baked-global sym)))
        (or v
            (jolt-throw (jolt-ex-info
                         (string-append "no top-level Scheme binding: "
                                        (symbol->string sym))
                         (jolt-hash-map (jolt-keyword "name")
                                        (symbol->string sym)))))))))
