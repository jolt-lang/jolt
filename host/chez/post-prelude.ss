;; post-prelude overrides — loaded AFTER the assembled clojure.core
;; prelude, so these win over the overlay's own def-var!.

;; An identity guard can capture a procedure without making its Var a runtime
;; root. The linked call sites keep their own Vars alive and take ordinary
;; dispatch on a guard miss. Capture before app code can change the root. A
;; missing or unbound Var gets a private token, so even a call through a
;; non-procedure such as #f cannot accidentally enable the fast path.
(define (capture-optional-guard-procedure ns name)
  (let* ((cell (var-cell-lookup ns name))
         (root (and cell (var-cell-root cell))))
    (if (procedure? root) root (gensym "missing-guard-procedure"))))

(define jolt-vector-filter-map-comp
  (capture-optional-guard-procedure "clojure.core" "comp"))

;; What bean answers is a type here (clojure.core's BeanMap) and a proxy of
;; APersistentMap on the JVM, so its class has the proxy's place in the class graph.
(jch-set-supers! "clojure.core.BeanMap" '("clojure.lang.APersistentMap" "clojure.lang.IProxy"))

;; Native assoc-in / update-in / fnil (seq.ss, natives-seq.ss): installed before
;; jolt-assoc-in-original captures the final root so edit-chains' guard matches.
(def-var! "clojure.core" "assoc-in" jolt-assoc-in)
(def-var! "clojure.core" "update-in" jolt-update-in)
(def-var! "clojure.core" "fnil" jolt-fnil)

(define jolt-assoc-in-original
  (capture-optional-guard-procedure "clojure.core" "assoc-in"))

;; Native subvec over the kernel's Clojure definition (00-kernel.clj), which
;; stays the slow path: it owns every error (nil, a non-vector, a non-number
;; index, int overflow, out of bounds), index coercion (NaN, floats, ratios)
;; and the non-native IPersistentVector copy. A native vector with in-range
;; fixnum indices is answered here: the Clojure path paid a coerce closure, two
;; host var calls and a second record for the SubVector stamp, 68 ns and 192 B
;; for (subvec ["a" "b"] 1); this is one record and the copied tail. Installed
;; as a var root, not an op: with-redefs on subvec must still reach compiled
;; callers.
(define jolt-subvec-clojure
  (capture-optional-guard-procedure "clojure.core" "subvec"))
(define (jolt-subvec-native v s e)
  (cond
    ((fx=? s e) empty-pvec)                   ; RT.subvec's PersistentVector.EMPTY
    ((and (fx=? s 0) (fx=? e (pvec-cnt v)))
     ;; the full range is v as a fresh nil-meta SubVector
     (if (and (eq? (pvec-ent v) 'subvec) (eq? (pvec-meta v) jolt-nil))
         v
         (%mk-pvec (pvec-cnt v) (pvec-shift v) (pvec-root v) (pvec-tail v)
                   'subvec (pvec-hasheq v) jolt-nil)))
    (else (pvec-slice/ent v s e 'subvec))))
(define jolt-subvec
  (case-lambda
    ((v s)
     (if (and (pvec? v) (fixnum? s) (fx<=? 0 s) (fx<=? s (pvec-cnt v)))
         (jolt-subvec-native v s (pvec-cnt v))
         (jolt-subvec-clojure v s)))
    ((v s e)
     (if (and (pvec? v) (fixnum? s) (fixnum? e)
              (fx<=? 0 s) (fx<=? s e) (fx<=? e (pvec-cnt v)))
         (jolt-subvec-native v s e)
         (jolt-subvec-clojure v s e)))))
(def-var! "clojure.core" "subvec" jolt-subvec)
(define (jolt-assoc-in-root? f) (eq? f jolt-assoc-in-original))

;; Guard the linked root read at each scalar update site. The update guard
;; and the memo run on every loop write, so they are spliced (as
;; jolt-identical? is) rather than called.
(define jolt-loop-map-standard-update
  (capture-optional-guard-procedure "clojure.core" "update"))
;; jolt.passes.edit-chains' entry test for a chain with an update step.
(define (jolt-update-root? f) (eq? f jolt-loop-map-standard-update))
(define-syntax jolt-loop-map-update?
  (syntax-rules ()
    ((_ f) (eq? f jolt-loop-map-standard-update))))


;; Inspect the same seed procedure the ordinary destructurer would invoke.
(define (jolt-loop-map-standard-seq? proc)
  (eq? proc jolt-seq?))

;;
;; A few clojure.core predicates are implemented in the overlay by inspecting a
;; tagged value's :jolt/type key (e.g. (get x :jolt/type)). That key doesn't
;; exist for native representations: a jolt char is a Scheme char, an atom is a
;; Chez record. The overlay's def-var! loads after rt.ss, so it clobbers the
;; correct native shims (predicates.ss / atoms.ss) with versions that return
;; false on every Chez value. Re-assert the native versions here.
(def-var! "clojure.core" "char?" jolt-char-pred?)
(def-var! "clojure.core" "atom?" jolt-atom?)
;; atom watches/validators: the overlay drives these via jolt.host/ref-put! on a
;; tagged table (get a :watches), which a Chez atom record is not — re-assert the
;; native versions (defined in atoms.ss), and swap!/reset! notify+validate there.
(def-var! "clojure.core" "add-watch" jolt-add-watch)
(def-var! "clojure.core" "remove-watch" jolt-remove-watch)
(def-var! "clojure.core" "set-validator!" jolt-set-validator!)
(def-var! "clojure.core" "get-validator" jolt-get-validator)
;; volatiles: a Chez volatile is a jvol record, but the overlay vreset!/
;; volatile? drive it via jolt.host/ref-put!+get / :jolt/type (tagged-table only).
;; Override with the native versions (defined in natives-transduce.ss).
(def-var! "clojure.core" "vreset!" jolt-vreset!)
(def-var! "clojure.core" "volatile?" jolt-volatile-pred?)
;; bound?: the overlay reads (get v :root) — nil on a Chez var-cell record, so it
;; would wrongly report every var unbound. Native version (defined in vars.ss).
(def-var! "clojure.core" "bound?" jolt-bound?)
;; uuid? and tagged-literal? are overlay (they read a table's :jolt/type) — re-assert
;; the native versions (natives-misc.ss). random-uuid and parse-uuid have no other.
(def-var! "clojure.core" "uuid?" jolt-uuid-pred?)
(def-var! "clojure.core" "tagged-literal?" jolt-tagged-literal-pred?)
(def-var! "clojure.core" "random-uuid" jolt-random-uuid)
(def-var! "clojure.core" "parse-uuid" jolt-parse-uuid)
;; ns-name: the overlay reads (get ns :name) — nil on a jns namespace record.
;; Native version (defined in ns.ss) returns the namespace's name symbol.
(def-var! "clojure.core" "ns-name" jolt-ns-name)
;; concurrency: the overlay's future-done?/future-cancelled?/realized? read a
;; future-map's :cached/:cancelled keys, and promise/deliver are a non-blocking
;; atom shim. A Chez future/promise is a record, and we want JVM (blocking,
;; shared-heap) semantics — re-assert the native versions. realized?
;; wraps the overlay (which still handles delay/lazy-seq/atom) for non-futures.
(def-var! "clojure.core" "future-done?" jolt-native-future-done?)
(def-var! "clojure.core" "future-cancelled?" jolt-native-future-cancelled?)
(def-var! "clojure.core" "future?" jolt-any-future?)
(def-var! "clojure.core" "promise" jolt-promise-new)
(def-var! "clojure.core" "deliver" jolt-deliver)
;; agents: the overlay (50-io) is a synchronous shim (agent = atom, send applies
;; immediately). Re-assert the native async agents (per-agent serialized worker),
;; matching the JVM. await/restart-agent are new (the overlay has neither).
(def-var! "clojure.core" "agent" jolt-agent-new)
(def-var! "clojure.core" "agent?" jolt-agent?)
(def-var! "clojure.core" "send" jolt-agent-send)
(def-var! "clojure.core" "send-off" jolt-agent-send-off)
(def-var! "clojure.core" "await" jolt-agent-await)
(def-var! "clojure.core" "agent-error" jolt-agent-error)
(def-var! "clojure.core" "restart-agent" jolt-agent-restart)
(def-var! "clojure.core" "deref" jolt-deref)
;; Is x, a variable, realized, if it is one of jolt's own values that are an IPending;
;; else OTHER.
(define-syntax pending-realized
  (syntax-rules ()
    ((_ x other)
     (cond
       ((or (jolt-future? x) (jolt-promise? x) (jolt-delay? x)) (jolt-conc-realized? x))
       ;; a lazy-seq carries its own realized? flag (lazy-bridge.ss). The overlay
       ;; realized? reads :jolt/type and throws on a jolt-lazyseq record.
       ((jolt-lazyseq? x) (jolt-lazyseq-realized? x))
       ;; an Iterate (iterate, the unbounded range) or a Cycle: a cell's first element is
       ;; computed with the cell, so each answers true, as the JVM's do once their first
       ;; is known.
       ((and (cseq? x) (let ((k (cseq-kind x))) (or (fx=? k sk-iterate) (fx=? k sk-cycle)))) #t)
       (else other)))))
(set-rd-realized-hook! (lambda (x) (pending-realized x 'none)))
(let ((overlay-realized? (var-deref "clojure.core" "realized?")))
  (def-var! "clojure.core" "realized?"
    (lambda (x)
      (pending-realized x
        (cond
          ;; a record/reify implementing clojure.lang.IPending answers via its
          ;; isRealized method (the JVM casts to IPending and calls it); the
          ;; result is boolean-cast like any interface-boolean return.
          ((iface-method x "isRealized" 1)
           => (lambda (m) (if (jolt-truthy? (jolt-invoke m x)) #t #f)))
          ;; a PLAIN seq (list/cons/range - not a lazy-seq wrapper), a type or reify that
          ;; is none, and a java.util.concurrent.Future that is not a clojure future (a
          ;; FutureTask, a CompletableFuture) are no IPending: realized? throws. The
          ;; overlay would read the last through its own future? test and answer false.
          ((or (cseq? x) (empty-list-t? x) (jrec? x) (jreify? x) (jolt-java-future? x))
           (jolt-throw (jolt-host-throwable
                        "java.lang.ClassCastException"
                        (string-append "class " (guard (e (#t "?")) (jolt-class-label x))
                                       " cannot be cast to class clojure.lang.IPending"))))
          (else (jolt-invoke overlay-realized? x)))))))
;; clojure.edn/read's one form off STREAM, a java.io reader (io.ss host-reader-read) or
;; one of clojure.core's own, which *in* is (50-io.clj IReader): MAKE is how a tagged
;; element is made (reader.ss rdr-edn-mode).
(def-var! "clojure.core" "__read-edn-from"
  (lambda (stream make eof-error? eof-value)
    (cond
      ((reader-jhost? stream)
       (let-values (((v found? text)
                     (host-reader-read stream (rdr-edn-maker make) (jolt-truthy? eof-error?))))
         (if found? v eof-value)))
      ((reify-method-ref stream "-read-edn")
       => (lambda (m) (jolt-invoke m stream make eof-error? eof-value)))
      (else (jolt-cast-throw stream "java.io.PushbackReader"
                             (jolt-null-invoke "java.io.Reader.read()" "r"))))))
;; line-seq: a jhost reader (io/reader result) -> drain+split; a map-reader (the
;; overlay's :read-line-fn model, e.g. with-in-str) -> the overlay version.
(let ((overlay-line-seq (var-deref "clojure.core" "line-seq")))
  (def-var! "clojure.core" "line-seq"
    (lambda (rdr)
      (if (reader-jhost? rdr) (chez-line-seq rdr) (jolt-invoke overlay-line-seq rdr)))))
;; JVM-parity numeric tower. integer?/float? are on the compiler emit/inference
;; path (so they stay native) but the overlay (20-coll.clj) still carries an
;; all-flonum int?/double? (int? -> integer?, double? -> not-integer) that
;; misclassifies exact rationals (e.g. (double? 1/2) -> true). Re-assert the
;; native tower-correct versions so they win over those overlay defs. double?
;; is a Double only; int? an integer in long range. == is value-equality.
;; (ratio?/rational? are now correct in the overlay, built on jolt.host tower
;; tests, so they need no re-assertion.)
(def-var! "clojure.core" "integer?" jolt-integer?)
(def-var! "clojure.core" "int?" jolt-int?)
(def-var! "clojure.core" "float?" jolt-float?)
(def-var! "clojure.core" "double?" jolt-double?)
;; ratio?/rational? now live (correctly) in the overlay, so they no longer need a
;; native re-assertion here. decimal? stays (bigdec re-binds it).
(def-var! "clojure.core" "decimal?" jolt-decimal?)
(def-var! "clojure.core" "==" jolt-num-equiv)
;; chunked-seq? is true for a vector's seq (a real chunked-seq); the overlay's
;; always-false stub loaded over the host fn, so re-assert it.
(def-var! "clojure.core" "chunked-seq?" jolt-chunked-seq?)
;; refs: native record (jolt-ref) not a :jolt/type-tagged map. The overlay has
;; no Clojure-level ref?/ref-set/alter/commute/ensure/loaded-libs, but establish
;; the priority so a future overlay tier can't clobber the host fns. sync/io!
;; are overlay MACROS (30-macros.clj) over the __sync-call/__txn-running? seams.
(def-var! "clojure.core" "ref" jolt-ref-new)
(def-var! "clojure.core" "ref?" jolt-ref?)
(def-var! "clojure.core" "ref-set" jolt-ref-set)
(def-var! "clojure.core" "alter" jolt-alter)
(def-var! "clojure.core" "commute" jolt-commute)
(def-var! "clojure.core" "ensure" jolt-ensure)
(def-var! "clojure.core" "__sync-call" jolt-sync)
(def-var! "clojure.core" "__txn-running?" jolt-txn-running?)
(def-var! "clojure.core" "loaded-libs" (lambda () (jolt-deref (var-deref "clojure.core" "*loaded-libs*"))))
;; A ref is an instance of what clojure.lang.Ref is in the class graph. A bare
;; name is one the ns did not resolve: the simple names of the Clojure types.
(register-instance-check-arm!
  (lambda (type-sym val)
    (if (and (symbol-t? type-sym) (jolt-ref? val))
        (let ((tname (symbol-t-name type-sym)))
          (or (jch-isa? "clojure.lang.Ref" tname)
              (and (member tname '("Ref" "ARef" "IRef" "IDeref" "IFn")) #t)))
        'pass)))
;; instance? is a function on the JVM and a macro here, so that it can quote a
;; class name, which leaves the expander in its var. Called through the var --
;; (resolve 'instance?), #'instance? -- it takes a class and a value, as the
;; function does. The expander takes &form and &env before those two, so a macro
;; call with no arguments passes two as well: the first is then the form. A shaken
;; build drops the expander, and has nothing that expands.
(let ((expander (capture-optional-guard-procedure "clojure.core" "instance?")))
  (define instance-fn
    (case-lambda
      ((t x) (if (cseq? t)
                 (jolt-arity-error-name (jolt-proc-arity-name instance-fn) 0)
                 (jolt-instance-of t x)))
      ((form env t x) (expander form env t x))))
  (def-var! "clojure.core" "instance?" instance-fn))
;; compare orders refs by creation, and a ref is called as the fn it holds, read
;; as deref reads it (Ref.fn)
(register-compare-arm! (lambda (a b) (and (jolt-ref? a) (jolt-ref? b))) jolt-ref-compare)
(register-invoke-arm! jolt-ref? (lambda (f args) (apply jolt-invoke (jolt-deref f) args)))
;; record? is a host type check — true only for a defrecord, not a bare deftype
;; (jrec-record?), matching the JVM (instance? IRecord). The overlay's
;; (some? (get x :jolt/deftype)) get-trick would invoke a sorted-map comparator.
(def-var! "clojure.core" "record?" (lambda (x) (jrec-record? x)))

;; read / read+string over a HOST reader jhost (java.io StringReader/PushbackReader):
;; the overlay's IReader protocol only covers the reify map-reader, so a (read
;; pushback-reader) — cuerdas' string interpolation — would miss. Intercept a host
;; reader; everything else (the *in* reify) delegates to the overlay.
;; The 2-arity is Clojure's (read opts stream): :eof in opts is the end-of-input
;; value, and its ABSENCE is what makes EOF throw — {:eof nil} reads nil at EOF.
;; End of input raises inside the read (host-reader-read's EOF-ERROR?), so over a
;; LineNumberingPushbackReader it is the reference's ReaderException like any
;; other read error.
(define (host-read-eof-opt? opts kw-eof)
  (and (pmap? opts) (jolt-truthy? (jolt-contains? opts kw-eof))))
(let ((ov-read (var-deref "clojure.core" "read"))
      (kw-eof (keyword #f "eof")))
  (def-var! "clojure.core" "read"
    (case-lambda
      ;; through the var, not ov-read: the overlay's ([] (read *in*)) calls its
      ;; own 1-arity directly, skipping the host-reader test below, so
      ;; (binding [*in* (LineNumberingPushbackReader. …)] (read)) missed it.
      (() (jolt-invoke (var-deref "clojure.core" "read") (var-deref "clojure.core" "*in*")))
      ((stream)
       (if (reader-jhost? stream)
           (let-values (((form found? text) (host-reader-read stream #f #t)))
             form)
           (jolt-invoke ov-read stream)))
      ;; :features and :read-cond hold for the read (reader.ss
      ;; rdr-call-with-read-opts); the overlay's arity binds them itself
      ((opts stream)
       (if (reader-jhost? stream)
           (let* ((eof? (host-read-eof-opt? opts kw-eof)))
             (let-values (((form found? text)
                           (rdr-call-with-read-opts opts
                             (lambda () (host-reader-read stream #f (not eof?))))))
               (if found? form (jolt-get opts kw-eof))))
           (jolt-invoke ov-read opts stream)))
      ((stream e? ev)
       (if (reader-jhost? stream)
           (let-values (((form found? text) (host-reader-read stream #f (jolt-truthy? e?))))
             (if found? form ev))
           (jolt-invoke ov-read stream e? ev)))
      ;; the 4th argument is the JVM reader's recursive? bookkeeping, not ours
      ((stream e? ev recursive?)
       (jolt-invoke (var-deref "clojure.core" "read") stream e? ev)))))

;; read-line reads the line off whatever *in* holds, and *in* may hold a HOST
;; reader rather than the overlay's reify — tools.reader's own read-line does
;; (binding [*in* rdr] (clojure.core/read-line)) for a LineNumberingPushbackReader.
;; On the JVM that call is (.readLine *in*), so route a host reader to its own
;; readLine method; a reader that has none raises there, as it does on the JVM.
(let ((ov-read-line (var-deref "clojure.core" "read-line")))
  (def-var! "clojure.core" "read-line"
    (lambda ()
      (let ((in (var-deref "clojure.core" "*in*")))
        (if (reader-jhost? in)
            (record-method-dispatch in "readLine" jolt-nil)
            (jolt-invoke ov-read-line))))))
(let ((ov-rps (var-deref "clojure.core" "read+string"))
      (kw-eof (keyword #f "eof")))
  (def-var! "clojure.core" "read+string"
    (case-lambda
      ;; through the var, for the reason read's 0-arity above gives
      (() (jolt-invoke (var-deref "clojure.core" "read+string") (var-deref "clojure.core" "*in*")))
      ((stream) (jolt-invoke (var-deref "clojure.core" "read+string") stream #t jolt-nil))
      ((opts stream)
       (rdr-call-with-read-opts opts
         (lambda ()
           (if (and (pmap? opts) (jolt-contains? opts kw-eof))
               (jolt-invoke (var-deref "clojure.core" "read+string") stream #f (jolt-get opts kw-eof))
               (jolt-invoke (var-deref "clojure.core" "read+string") stream #t jolt-nil)))))
      ((stream e? ev recursive?)
       (jolt-invoke (var-deref "clojure.core" "read+string") stream e? ev))
      ;; the text is the reference's (.trim (.getString stream)): what the read
      ;; consumed, whitespace off both ends
      ((stream e? ev)
       (if (reader-jhost? stream)
           (let-values (((form found? text) (host-reader-read stream #f (jolt-truthy? e?) #t)))
             (jolt-vector (if found? form ev) (jstring-trim (fold-line-endings text))))
           (jolt-invoke ov-rps stream e? ev))))))

;; A throwable is not a collection, function, or meta carrier on the JVM. The
;; ex-info record type is NOT a pmap, so pmap?/coll?/seqable?/ifn?/associative?
;; /counted? are naturally false — no exclusion arms needed.
;;
;; Override the seed prelude's ex-info accessors (which read :jolt/type + jolt-get
;; on the old pmap backing) with record-field-based native implementations.
;; matched at call time, so remint is not required.
(def-var! "clojure.core" "ex-info-val?"
  (lambda (x) (jolt-ex-info-record? x)))
(def-var! "clojure.core" "ex-unwrap"
  (lambda (e) e))
;; a proxy over a Throwable class is one too: its getMessage / getCause answer,
;; the proxy's own when it writes them (ex-message is Throwable.getMessage)
(define (throwable-proxy? e) (and (jreify? e) (jreify-delegate e) (jolt-ex-info-record? (jreify-delegate e))))
(define (exception-info-proxy? e)
  (and (throwable-proxy? e)
       (let ((d (jreify-delegate e)))
         (exception-isa? (jolt-ex-info-record-class-name d) "clojure.lang.IExceptionInfo"))))
(def-var! "clojure.core" "ex-data"
  (lambda (e)
    (cond ((jolt-ex-info-record? e) (jolt-ex-info-record-data e))
          ((exception-info-proxy? e) (record-method-dispatch e "getData" jolt-nil))
          ((iface-method e "getData" 1) => (lambda (m) (jolt-invoke m e)))
          (else jolt-nil))))
(def-var! "clojure.core" "ex-message"
  (lambda (e) (cond ((jolt-ex-info-record? e) (jolt-ex-info-record-message e))
                    ((throwable-proxy? e) (record-method-dispatch e "getMessage" jolt-nil))
                    (else jolt-nil))))
(def-var! "clojure.core" "ex-cause"
  (lambda (e) (cond ((jolt-ex-info-record? e) (jolt-ex-info-record-cause e))
                    ((throwable-proxy? e) (record-method-dispatch e "getCause" jolt-nil))
                    (else jolt-nil))))
;; Throwable->map: the seed prelude version reads ex-data/ex-message/ex-cause
;; through the old var-deref chain; re-assert with the native versions.
;; seqable? additionally covers the iterable java.util shims (Iterable on the JVM)
;; and any deftype/reify that DECLARES Seqable / ISeq / Iterable / Iterator. The
;; shim set lives in java/host-static-classes.ss (jhost-seqable-shim?) and the
;; declared-interface half in records-dispatch.ss (iface-seqable?, which reads
;; the same probes the seq arms read) — do not duplicate either list here.
;; Any other host object is asked by its class: Iterable or CharSequence.
(define (jhost-seqable-class? x)
  (and (jhost? x)
       (let ((c (jolt-class-name x)))
         (and (string? c)
              (or (jch-isa? c "java.lang.Iterable") (jch-isa? c "java.lang.CharSequence"))))))
(let ((prev (var-deref "clojure.core" "seqable?")))
  (def-var! "clojure.core" "seqable?"
    (lambda (x)
      (if (or (jhost-seqable-shim? x) (iface-seqable? x) (jhost-seqable-class? x))
          #t
          (jolt-invoke1 prev x)))))
;; transients are IFn on the JVM (invoke = lookup); the queue is a full
;; sequential persistent collection; a reader-conditional is a record, not a
;; map — pmap?/coll?/seqable?/ifn?/associative? are naturally false.
(let ((prev (var-deref "clojure.core" "ifn?")))
  (def-var! "clojure.core" "ifn?"
    (lambda (x)
      (cond ((or (jolt-transient? x) (jolt-ref? x)) #t)
            ;; IFn is asked of the type itself: no collection interface extends
            ;; it, so a record or a reified map is a map and not a function
            ((jrec? x) (or (jrec-type-isa? x "clojure.lang.IFn") (and (jrec-method x "invoke") #t)))
            ((jreify? x) (reify-iface-pred? x "clojure.lang.IFn"))
            (else (jolt-invoke1 prev x))))))
(for-each
  (lambda (nm)
    (let ((prev (var-deref "clojure.core" nm)))
      (def-var! "clojure.core" nm
        (lambda (x) (if (jolt-queue? x) #t (jolt-invoke1 prev x))))))
  '("coll?" "sequential?" "seqable?"))
;; reader-conditional? override: the seed prelude checks (get x :jolt/type);
;; a record has no :jolt/type key — override with the native predicate.
(def-var! "clojure.core" "reader-conditional?"
  (lambda (x) (jolt-reader-conditional-record? x)))

;; a deftype or reify implementing a persistent-collection interface answers the
;; corresponding predicate, like the JVM's instance?-backed map?/vector?/set?
;; (a bare one stays out of all of them; records already answer via
;; jrec-record?).
(define (jrec-iface-pred? x iface)
  (and (jrec? x) (not (jrec-record? x)) (jrec-type-isa? x iface) #t))
;; the same question of a reify: what it declares, or what that extends
(define (reify-iface-pred? x iface)
  (and (jreify? x)
       (reify-isa? x iface)
       #t))
(for-each
  (lambda (p)
    (let ((nm (car p)) (iface (cdr p)))
      (let ((prev (var-deref "clojure.core" nm)))
        (def-var! "clojure.core" nm
          (lambda (x)
            (if (or (jrec-iface-pred? x iface) (reify-iface-pred? x iface)) #t (jolt-invoke1 prev x)))))))
  '(("map?" . "clojure.lang.IPersistentMap")
    ("vector?" . "clojure.lang.IPersistentVector")
    ("set?" . "clojure.lang.IPersistentSet")
    ("associative?" . "clojure.lang.Associative")))
;; These too, but from the interface alone: the overlay's reversible? goes through
;; sorted?, and Sorted is not Reversible. (jolt's own types answer first-hand, for
;; the reason counted? below does.) A record is none but counted.
(for-each
  (lambda (p)
    (let ((iface (cadr p)) (native? (caddr p)))
      (def-var! "clojure.core" (car p)
        (lambda (x)
          (cond ((jrec? x) (jrec-iface-pred? x iface))
                ((jreify? x) (reify-iface-pred? x iface))
                (else (native? x)))))))
  (list (list "list?" "clojure.lang.IPersistentList" (lambda (x) (and (or (jh-list? x) (jolt-queue? x)) #t)))
        (list "sorted?" "clojure.lang.Sorted" (lambda (x) (and (htable-sorted? x) #t)))
        (list "reversible?" "clojure.lang.Reversible" (lambda (x) (or (pvec? x) (and (htable-sorted? x) #t))))
        (list "indexed?" "clojure.lang.Indexed"
              (lambda (x) (or (pvec? x) (and (jolt-transient? x) (eq? (jolt-transient-shape x) 'vec)))))))
;; Register after the host collections. None owns a record with a declared
;; seq: even the iterator arms defer to that method (iface-prefers-seq?).
;; A later seq arm still has the usual precedence.
(register-seq-arm! jrec-seq-method self-seq-arm)
;; count of a reify that is no Counted (records-coll.ss count-from). Last in
;; the arm walk, so no host collection's count passes through it first.
(register-count-arm-last!
  (lambda (c) (and (jreify? c) (not (reify-core-method c "count")) (count-from c) #t))
  (lambda (c) (jnum->exact (jolt-invoke (count-from c) c))))
;; coll? of a reify too: a reify seq is a collection (ISeq extends
;; IPersistentCollection), as seq? below says it is a seq
(let ((prev (var-deref "clojure.core" "coll?")))
  (def-var! "clojure.core" "coll?"
    (lambda (x)
      (if (or (jrec-iface-pred? x "clojure.lang.IPersistentCollection")
              (reify-iface-pred? x "clojure.lang.IPersistentCollection"))
          #t
          (jolt-invoke1 prev x)))))

;; seq?: Clojure's is (instance? clojure.lang.ISeq x), so a deftype or reify
;; declaring ISeq is a seq — instaparse's and data.finger-tree's seq types are,
;; and (sequence s) / (seq? s) on one answered as if it were a collection. Set on
;; jolt-seq? itself, not only the var, so the runtime's own callers (sequence,
;; stream sources, ffi candidate lists) agree with the predicate. A record is
;; never one: defrecord's IPersistentCollection methods collide with ISeq's.
(define pp-iseq-name "clojure.lang.ISeq")
(set! jolt-seq?
  (lambda (x)
    ;; predicates.ss's and lazy-bridge.ss's jolt-seq?, inline
    (or (cseq? x) (empty-list-t? x) (jolt-lazyseq? x)
        (and (or (jrec? x) (jreify? x))
             (or (jrec-iface-pred? x pp-iseq-name)
                 (reify-iface-pred? x pp-iseq-name))))))
(def-var! "clojure.core" "seq?" jolt-seq?)

;; counted?: Clojure's is (instance? clojure.lang.Counted x), and jolt now models
;; that interface, so the ONE statement of which things count in O(1) is the class
;; graph (java/class-hierarchy.ss) — read here through cseq-counted?, which derives
;; from it per seq flavor. The overlay's hand-rolled (or (vector? x) (map? x) (set?
;; x) (list? x)) had drifted from the graph in both directions: it answered false
;; for a vector's own seq, which jolt-count answers without walking (pvec-count
;; less the cell's index), and false for a queue, which the JVM counts too.
;;
;; A native closure for the same reason sequential? below is one: the overlay
;; spelling routes every call through four more overlay fn invocations, and
;; counted? sits on core's own count/into fast paths.
;; Installed as host-table.ss's jolt-counted? too, which core's own paths call.
(let ((prev (var-deref "clojure.core" "counted?")))
  (set! jolt-counted?
    (lambda (x)
      (cond ((pvec? x) #t)              ; vectors, subvec views, map entries
            ((pmap? x) #t)
            ((pset? x) #t)
            ((cseq? x) (cseq-counted? x))
            ((empty-list-t? x) #t)
            ((jolt-queue? x) #t)
            ((jolt-transient? x) #t)    ; ITransientMap, -Set and -Vector are Counted
            ;; a String is NOT Counted on the JVM (count goes through
            ;; CharSequence.length, not an O(1) collection count), and a lazy seq
            ;; cannot be — its length is unknown until it is realized.
            ((or (string? x) (jolt-lazyseq? x) (jolt-nil? x) (number? x)
                 (keyword-t? x) (symbol-t? x) (boolean? x) (char? x) (procedure? x)
                 (jolt-host-object? x)) ; nor is an object of a Java class
             #f)
            ((or (jreify? x) (and (jrec? x) (not (jrec-record? x))))
             (or (jrec-iface-pred? x "clojure.lang.Counted") (reify-iface-pred? x "clojure.lang.Counted")))
            ;; sorted colls and records stay with the overlay, which answers them
            ;; through map?/set?.
            (else (jolt-invoke1 prev x)))))
  (def-var! "clojure.core" "counted?" jolt-counted?))

;; ident?: the overlay's (or (keyword? x) (symbol? x)) pays two overlay var
;; calls (~130ns) for two native predicates; dispatch-heavy code (honeysql's
;; format-selectable-dsl) calls it per branch. One native closure.
(def-var! "clojure.core" "ident?" (lambda (x) (or (keyword-t? x) (symbol-t? x))))
;; sequential?: the overlay's (or (vector? x) (seq? x)) routes EVERY call through
;; two overlay fn invocations (var deref + jolt-invoke each, ~250ns on a pmap —
;; and map destructuring expands to a sequential? test per binding form, so
;; honeysql's format path paid it per clause). One native closure: the fast
;; native types answer directly; concrete non-sequential natives answer #f
;; without touching the overlay; only exotic values fall through to it.
(let ((prev (var-deref "clojure.core" "sequential?")))
  (def-var! "clojure.core" "sequential?"
    (lambda (x)
      (cond ((pvec? x) #t)
            ((cseq? x) #t)
            ((jolt-lazyseq? x) #t)
            ((empty-list-t? x) #t)
            ((jolt-queue? x) #t)
            ;; a deftype or reify is sequential? only as it is Sequential, which
            ;; ISeq is not: the overlay's (seq? x) arm would say a seq type is
            ((or (jrec? x) (jreify? x)) (self-sequential? x))
            ((or (pmap? x) (pset? x) (string? x) (symbol-t? x) (keyword-t? x)
                 (number? x) (char? x) (boolean? x) (jolt-nil? x) (procedure? x))
             #f)
            (else (jolt-invoke1 prev x))))))

;; --- value-position natives are nameable ---------------------------------------
;; A core fn used as a VALUE compiles to the runtime's Scheme procedure, not to
;; the var's root, and the image writes a procedure as its var NAME. def-var!
;; records that name -- but only for the procedure it was handed, and seq/get/nth
;; are set!-EXTENDED afterwards (lazy-bridge for a lazy seq, records-coll for a
;; deftype, natives-array for an array, nio-file for a Path). The extension is a
;; new procedure nothing named, so (tree-seq vector? seq coll) refused to travel
;; while 37 of 40 core fns sampled were fine.
;;
;; Registered HERE rather than beside each set!, because "the last extension" is
;; not a place any one file can know it is: three files extend jolt-nth. This
;; runs after every one of them. Same fix rt.ss already applies to the comparison
;; chain singletons (jolt-lt/gt/le/ge), for the same reason (jolt-6cwk).
;;
;; `make coreproc` fails if any core fn goes unnameable, so a new extension that
;; forgets is caught rather than discovered by an image that will not write.
(for-each (lambda (p) (register-proc-name! (cdr p) "clojure.core" (car p)))
          (list (cons "seq" jolt-seq)
                  ;; def-var!'d as jolt.host's (natives-seq.ss), which names
                  ;; them first; the clojure.core vars hold the same procedures,
                  ;; and an arity error or (str mapv) names those
                  (cons "mapv" core-mapv)
                  (cons "group-by" core-group-by)
                  (cons "some" core-some)
                  ;; the op registry's alength (natives-array.ss): value-position
                  ;; alength compiles to it, so an image needs its name
                  (cons "alength" jolt-alength)
                  (cons "get" jolt-get)
                  ;; a proxy over APersistentMap answers dissoc through its own
                  ;; without (java/apersistent-map.ss)
                  (cons "dissoc" jolt-dissoc)
                  (cons "nth" jolt-nth)
                  (cons "sequential?" jolt-sequential?)
                  (cons "seq?" jolt-seq?)
                  (cons "peek" jolt-peek)
                  (cons "pop" jolt-pop)
                  ;; value position compiles to the checked numeric layer's own
                  ;; procedures, while the var roots went elsewhere -- the same
                  ;; split as the comparison chain registered in rt.ss
                  (cons "min" jolt-min)
                  (cons "max" jolt-max)
                  (cons "mod" jolt-mod)
                  (cons "rem" jolt-rem)
                  (cons "quot" jolt-quot)
                  (cons "bit-and" jolt-bit-and*)
                  (cons "bit-or" jolt-bit-or*)
                  (cons "bit-xor" jolt-bit-xor*)
                  (cons "some?" jolt-some?-fn)
                  ;; protocol dispatch entry points: internal, but they are var
                  ;; roots and a value built from one is as unwritable as any
                  (cons "protocol-dispatch1" protocol-dispatch1)
                  (cons "protocol-dispatch2" protocol-dispatch2)
                  (cons "protocol-dispatch3" protocol-dispatch3)
                  (cons "protocol-dispatch4" protocol-dispatch4)
                  (cons "protocol-dispatch5" protocol-dispatch5)))

;; Match JVM Clojure: default-data-readers holds the Vars from clojure.instant
;; and clojure.uuid once the prelude has loaded them.
(let ((inst-v (var-cell-lookup "clojure.instant" "read-instant-date"))
      (uuid-v (var-cell-lookup "clojure.uuid" "default-uuid-reader")))
  (when (and inst-v uuid-v
             (not (jolt-var-unbound? (var-cell-root inst-v)))
             (not (jolt-var-unbound? (var-cell-root uuid-v))))
    (def-var! "clojure.core" "default-data-readers"
      (jolt-hash-map (jolt-symbol #f "inst") inst-v
                     (jolt-symbol #f "uuid") uuid-v))))
