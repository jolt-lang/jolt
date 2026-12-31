;; protocols.ss — protocol identity, registry, and resolution: the "<ns>/<Name>"
;; dispatch key, type-registry + jolt-proto-epoch, method lookup
;; (find-protocol-method / find-method-any-protocol), value-host-tags (the host
;; type-tag candidates a non-record value dispatches through), make-deftype-ctor
;; / make-protocol, register-method + the extend plumbing, protocol-resolve with
;; the dispatchN entry points, the per-site PIC, devirt-resolve, and the
;; contagion clone registry.
;;
;; Loaded after records-coll.ss; uses the jrec layout + rec-tbl-mu from
;; records.ss. reify-method-ref is a free reference into records-dispatch.ss,
;; resolved at call time.

;; ---- protocol identity ------------------------------------------------------
;; A protocol's dispatch key is "<defining-ns>/<Name>". Two protocols named alike
;; in different namespaces are distinct interfaces on the JVM, so they must not
;; share a dispatch table — keying by the bare name let the later extend silently
;; replace the earlier one. defprotocol bakes the key into the protocol value and
;; into its method shims; the type definers read it back off the resolved var, so
;; every side of a protocol's identity agrees on one string.
;;
;; A key naming a HOST interface (Object, java.util.Map, an :import-ed
;; clojure.lang.ILookup) has no defining namespace and stays bare: that is the
;; spelling value-host-tags reports.
;;
;; The discriminator is the SAME keyword every other :jolt/type in the host is —
;; (keyword "jolt" "type"), namespace "jolt", name "type", which is what the
;; reader produces for :jolt/type in Clojure source and what host-contract.ss
;; (hc-kw-jolt-type), host-table.ss (kw-jtype) and natives-meta.ss (ty-kw-jtype)
;; all spell. It was once (keyword #f "jolt/type") — one keyword whose NAME was
;; the whole string — which printed identically, compared equal to none of them,
;; and so left the tag INERT: (:jolt/type P) was nil from source, and hc-map?
;; ("a map form is a pmap with no :jolt/type") read a protocol value as a plain
;; map form, re-analyzing a spliced one as a map literal. jolt-dkz.
(define proto-kw-jtype (keyword "jolt" "type"))
(define proto-kw-protocol (keyword "jolt" "protocol"))
(define proto-kw-name (keyword #f "name"))
(define (jolt-protocol-value? v)
  (and (pmap? v) (eq? (jolt-get v proto-kw-jtype jolt-nil) proto-kw-protocol)))
(define (protocol-value-key v)
  (and (jolt-protocol-value? v)
       (let ((n (jolt-get v proto-kw-name jolt-nil)))
         (cond ((symbol-t? n) (symbol-t-name n))
               ((string? n) n)
               (else #f)))))
(define (proto-str-index s ch)
  (let ((n (string-length s)))
    (let loop ((i 0)) (cond ((fx=? i n) #f) ((char=? (string-ref s i) ch) i) (else (loop (fx+ i 1)))))))
;; The JVM interface a protocol key names: "ns/Name" -> "ns.Name" (dashes munged,
;; as the JVM spells a namespace). A host interface name is already canonical.
(define (proto-iface-name key)
  (let ((i (proto-str-index key #\/)))
    (jch-munge-segments
     (if i
         (string-append (substring key 0 i) "." (substring key (fx+ i 1) (string-length key)))
         key))))
(define (proto-key-qualified? key) (and (proto-str-index key #\/) #t))
(define (dotted-name? s) (and (proto-str-index s #\.) #t))
;; Does a protocol key answer an instance?/satisfies? query for CLASS-NAME? A
;; qualified key must match in full — that is what keeps qb.core.Shape from
;; matching a reify of qa.core/Shape. A name with no namespace on either side is
;; matched by last segment: jolt has no import table to resolve a bare interface
;; name against, so ILookup and clojure.lang.ILookup are the same question.
(define (proto-class-match? key qname)
  (let ((ki (proto-iface-name key))
        (qi (proto-iface-name qname)))
    (or (string=? ki qi)
        (and (or (not (dotted-name? ki)) (not (dotted-name? qi)))
             (string=? (jch-last-segment ki) (jch-last-segment qi))))))

;; ---- protocol registry ------------------------------------------------------
;; type-tag -> (proto-key -> (method-name -> fn)) — the source of truth for the
;; open world (extend-type/extend-protocol at any time, incl. mode A REPL).
;; register-protocol-method also mirrors the impl into the type's jrdesc ptable
;; (keyed by an interned proto-method identity) so protocol-resolve's record
;; branch resolves by descriptor identity instead of re-walking this string tree.
(define type-registry (make-hashtable string-hash string=?))
;; type-tag -> (method-name -> ((proto . fn) ...)), the SAME impls the tree above
;; holds, indexed by method name instead of by protocol.
;;
;; "Which protocol declares this method?" is the question every collection op on
;; a record asks (count/contains?/conj/assoc/seq each look for a declared impl
;; before falling back to the record behaviour), and answering it from the tree
;; means snapshotting the type's protocol keys under the registry mutex and
;; probing each one — a lock, a vector allocation, and a string hash per
;; protocol, per operation. For a plain defrecord the answer is always "none",
;; so that whole walk is spent to conclude nothing. Measured on a record
;; implementing three protocols, 300k ops: count 90ms vs 32ms for the same
;; record with no protocols, contains? 161 vs 31, seq 415 vs 105 — i.e. the walk,
;; not the operation, was the cost, and it grew with the type's protocol count.
;;
;; Maintained HERE, at the one place impls are written, under the same mutex —
;; so it cannot drift from the tree — and read with a single unlocked
;; hashtable-ref on the same terms as the rest of this registry (strong tables,
;; consistent structure, a stale miss the worst outcome).
;;
;; The alist per method preserves registration order, which makes the "any
;; protocol" answer deterministic rather than dependent on hashtable iteration
;; order; a re-registration of the same (type, proto, method) replaces its entry
;; in place instead of shadowing it.
(define type-method-index (make-hashtable string-hash string=?))
(define (tmi-add! type-tag proto method fn)
  (let* ((mi (or (hashtable-ref type-method-index type-tag #f)
                 (let ((h (make-hashtable string-hash string=?)))
                   (hashtable-set! type-method-index type-tag h) h)))
         (entries (hashtable-ref mi method '())))
    (hashtable-set! mi method
      (if (assoc proto entries)
          (map (lambda (p) (if (string=? (car p) proto) (cons proto fn) p)) entries)
          (append entries (list (cons proto fn)))))))
;; TYPE-TAG has METHODS from PROTO no longer
(define (tmi-drop! type-tag proto methods)
  (let ((mi (hashtable-ref type-method-index type-tag #f)))
    (when mi
      (for-each
        (lambda (m)
          (let ((es (remp (lambda (p) (string=? (car p) proto)) (hashtable-ref mi m '()))))
            (if (null? es) (hashtable-delete! mi m) (hashtable-set! mi m es))))
        methods))))
(define (tmi-entries type-tag method)
  (let ((mi (hashtable-ref type-method-index type-tag #f)))
    (if mi (hashtable-ref mi method '()) '())))
;; Prune both tables together. The per-case harnesses (run-corpus.ss/run-unit.ss)
;; drop every type a case defined; pruning the tree alone would leave this index
;; answering for types that no longer exist, so the two are pruned through one
;; entry point rather than by remembering to do both.
;; A deftype redefinition is a new class on the JVM: neither the previous
;; definition's own methods nor an extend-type made against it carries over to
;; the NEW class (jolt-lnwq), but instances built before keep the OLD class, and
;; with it everything it implemented. make-deftype-ctor calls this when a fresh
;; descriptor replaces OLD-DESC, before the new definition's registrations run:
;; the tag's protocols, by-method index, class-answer memo and devirt clones are
;; dropped from the tag, and the first two move to the old descriptor's retired
;; registry tag (records.ss retire-desc!), whose own dispatch vector stays as it
;; is. The epoch bump is what retires the per-site inline caches that resolved
;; an impl under the tag.
;; The class token half of a retirement, set by class-model.ss (loaded later):
;; the token the tag's name interned to now stands for the OLD class.
(define retire-class-token-hook (lambda (tag old-desc) #f))
(define (retire-class-token! tag old-desc) (retire-class-token-hook tag old-desc))
(define (retire-type-desc! tag old-desc)
  (retire-class-token! tag old-desc)
  ;; source analyzed before now names the old class (rt.ss jolt-resolve-epoch)
  (jolt-resolve-epoch-bump!)
  (jolt-with-mutex rec-tbl-mu
    (let ((rtag (retire-desc! old-desc))
          (ti (hashtable-ref type-registry tag #f))
          (mi (hashtable-ref type-method-index tag #f)))
      (when ti (hashtable-set! type-registry rtag ti))
      (when mi (hashtable-set! type-method-index rtag mi))
      ;; record-ness goes with the old class too (records.ss
      ;; jrec-record?-uncached): a deftype redefining a defrecord's name is no
      ;; record, and a defrecord redefinition sets the flag again when its
      ;; register-record-type! runs.
      (when (hashtable-ref chez-record-type-tbl tag #f)
        (hashtable-set! chez-record-type-tbl rtag #t)
        (hashtable-delete! chez-record-type-tbl tag)))
    (hashtable-delete! type-registry tag)
    (hashtable-delete! type-method-index tag)
    (jolt-with-mutex type-class-memo-mu (hashtable-delete! type-class-memo tag))
    (hashtable-delete! clone-registry tag)
    ;; bumped AFTER the tables change: a derived vector (records-coll.ss
    ;; jrdesc-derive-ifc) reads the epoch before it reads them, so one derived
    ;; mid-retirement carries the old epoch and is re-derived, where bumping
    ;; first let it stamp a half-moved answer with the new one
    (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1)))
  ;; the inference maps (records.ss chez-record-shapes-map, the protocol-methods
  ;; map) are built from these registries: dropping a type changes them.
  (chez-infer-registry-bump!))

(define (prune-type-registry! keep?)
  ;; a registry change like any other to the caches keyed on the epoch (the
  ;; PICs, satisfies?'s memo): a tag a later definition reuses must not find a
  ;; pruned type's answer
  (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
  ;; ...and to the inference maps, as retire-type-desc! is.
  (chez-infer-registry-bump!)
  (vector-for-each
    (lambda (k)
      (unless (keep? k)
        (hashtable-delete! type-registry k)
        (hashtable-delete! type-method-index k)))
    (hashtable-keys type-registry))
  ;; a tag can reach a derived table without reaching the tree only if they ever
  ;; diverge; sweep both on the same rule so a leak cannot outlive the prune.
  (vector-for-each
    (lambda (k) (unless (keep? k) (hashtable-delete! type-method-index k)))
    (hashtable-keys type-method-index))
  (vector-for-each
    (lambda (k) (unless (keep? k) (hashtable-delete! type-class-memo k)))
    (hashtable-keys type-class-memo)))
;; Global protocol epoch: bumped on EVERY register-protocol-method. A per-site
;; inline cache (the PIC the back end emits) tags itself with the epoch at
;; populate time; a later extension (a new bump) invalidates it so a cached
;; site re-resolves instead of serving a stale impl.
(define jolt-proto-epoch 0)
;; interned (proto . method) -> eq?-comparable key, keyed by "proto<nul>method"
;; so two pairs that print alike but split differently never collide. Minted once
;; per pair; reused by the descriptor ptable (eq?-ref).
(define proto-method-keys (make-hashtable string-hash string=?))
;; ...and in front of it, the same answer keyed eq? on the two name OBJECTS. A
;; protocol call on a record resolves through here every time (the per-site PIC
;; exists only under --opt), and the names it passes are the literals the
;; defprotocol shim was compiled with, so a repeat is two eq?-refs where the
;; string table cost a string-append and a hash of the joined name per call.
;; A name spelled by another string object fills its own entry; the key it gets
;; is still the one identity the string table hands out.
(define pm-key-eq-cache (make-weak-eq-hashtable))
(define pm-key-eq-mu (make-mutex))
(define (intern-pm-key proto method)
  (let* ((inner (hashtable-ref pm-key-eq-cache proto #f))
         (k (and inner (hashtable-ref inner method #f))))
    (or k
        (let ((k (intern-pm-key-by-name proto method)))
          (jolt-with-mutex pm-key-eq-mu
            (let ((t (or (hashtable-ref pm-key-eq-cache proto #f)
                         (let ((t (make-weak-eq-hashtable)))
                           (hashtable-set! pm-key-eq-cache proto t)
                           t))))
              (hashtable-set! t method k)))
          k))))
(define (intern-pm-key-by-name proto method)
  (let* ((s (string-append proto (string (integer->char 0)) method))
         (k (hashtable-ref proto-method-keys s #f)))
    ;; double-checked: the whole point of this table is that one (proto . method)
    ;; has ONE eq?-comparable identity. Two threads racing a fresh pair used to
    ;; mint two gensyms, and the descriptor ptable is keyed by that identity — so
    ;; a store under one key and a lookup under the other miss each other for the
    ;; life of the process, silently demoting the record fast path.
    ;; The identity is a small fixnum, issued in order: a protocol method's slot
    ;; in every record type's dispatch vector (the descriptor's ptable, below).
    (or k (jolt-with-mutex rec-tbl-mu
            (or (hashtable-ref proto-method-keys s #f)
                (let ((nk pm-key-next))
                  (set! pm-key-next (fx+ pm-key-next 1))
                  (hashtable-set! proto-method-keys s nk) nk))))))
(define pm-key-next 0)
;; A record type's DISPATCH VECTOR: the descriptor's ptable, indexed by a
;; protocol method's interned id (intern-pm-key), holding the impl the type
;; itself registered for it -- inline in deftype/defrecord, or extend-type on the
;; type -- or #f. It is what a protocol call on a record reads (#1713): the back
;; end's protocol fn looks its receiver's descriptor up and calls the slot, with
;; no per-site cache, no epoch and no limit on how many types a call sees, where
;; a JVM interface call reads the class's itable. Only a type's own impls live
;; here: one inherited through an interface or Object is not the type's, and
;; resolves (and is cached per site) as before. The slots stay current with no
;; epoch because only register-protocol-method writes one, for this descriptor,
;; and a redefinition retires the old descriptor's vector (#f) wholesale. The
;; vector is replaced, never written in place, so a reader on another thread sees
;; the old one or the new one. #f on any miss, so protocol-resolve drops to the
;; string registry.
;; (The back end's call-site read of the same slot is rt.ss jrdesc-vtable-ref.)
(define (find-protocol-method-desc desc proto method)
  (let ((pt (jrdesc-ptable desc)) (id (intern-pm-key proto method)))
    (and pt (fx< id (vector-length pt)) (vector-ref pt id))))
;; The protocol fn defprotocol made for each method, keyed "ns/name". A
;; protocol call site (the back end's emit-proto-site-call) loads it once and
;; compares it with what the var holds per call: while they are the same fn, a
;; record receiver's own impl is read from its dispatch vector. It cannot be the
;; var's root at load, which a with-redefs or alter-var-root may already have
;; replaced. Absent (#f, e.g. after an image restore), the site always takes its
;; slow path, which gives the same answer.
(define protocol-fn-tbl (make-hashtable string-hash string=?))
(define (register-protocol-fn! ns nm f)
  (jolt-with-mutex rec-tbl-mu
    (let ((key (string-append ns "/" nm)))
      (hashtable-set! protocol-fn-tbl key f)
      ;; the protocol's current generation, for a site that loads this fn
      ;; (protocol-direct-impl/site)
      (let* ((pm (hashtable-ref chez-protocol-methods-tbl key #f))
             (g (and pm (hashtable-ref defined-protocols (car pm) #f))))
        (when g (hashtable-set! protocol-fn-gens f g)))))
  jolt-nil)
(define (protocol-fn-of ns nm)
  (jolt-with-mutex rec-tbl-mu
    (hashtable-ref protocol-fn-tbl (string-append ns "/" nm) #f)))
;; Told of every impl as it registers (and of a reify site's methods, once per
;; site): the stack-trace reporter (source-registry.ss on Chez) maps the impl's
;; procedure name to the protocol method it implements, so a tail call to the
;; protocol fn lands below the impl's live frame. A host without one keeps none.
(define protocol-impl-hook (lambda (proto method fn) #f))
;; An impl as every dispatch path applies it, a procedure: extend takes any IFn (a
;; keyword, a map, a var, a multimethod), invoked as one. A nil one is no impl, and
;; the type's all the same: the call is refused, not sent on to a superclass's.
(define (protocol-impl-procedure proto method f)
  (cond ((procedure? f) f)
        ((jolt-nil? f) (lambda (obj . args) (protocol-miss-throw proto method obj)))
        (else (case-lambda
                ((a) (jolt-invoke1 f a))
                ((a b) (jolt-invoke2 f a b))
                ((a . more) (apply jolt-invoke f a more))))))
(define (register-protocol-method type-tag proto method impl)
  (register-impl! type-tag proto method impl #t))
;; CLASS-METHOD? says whether the type's CLASS has METHOD: one declared in the
;; type's body is, one extend files is not. On the JVM extend adds no method to the
;; class, so (.toString x), (count x) and every other question asked by method name
;; alone still get the class's own answer.
(define (register-impl! type-tag proto method impl class-method?)
  (protocol-impl-hook proto method impl)
  (let ((fn (protocol-impl-procedure proto method impl)))
    (note-reduce-impl! type-tag proto fn)
    (register-protocol-procedure type-tag proto method fn
                                 (and class-method? (not (jolt-nil? impl))))))
;; METHOD? is #f when FN is no method of the type's class -- extend filed it, or it
;; only refuses the call (a nil impl) -- and then the by-method index leaves it out.
(define (register-protocol-procedure type-tag proto method fn method?)
  ;; the epoch bump, the two check-then-creates and the impl write are ONE step:
  ;; split, two threads extending the same type each build their own inner table
  ;; and the second overwrite drops the first's impl entirely.
  (jolt-with-mutex rec-tbl-mu
    (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
    (let* ((ti (or (hashtable-ref type-registry type-tag #f)
                   (let ((h (make-hashtable string-hash string=?))) (hashtable-set! type-registry type-tag h) h)))
           (pi (or (hashtable-ref ti proto #f)
                   (let ((h (make-hashtable string-hash string=?))) (hashtable-set! ti proto h) h))))
      (hashtable-set! pi method fn)
      ;; the by-method index of the same impl, inside the same critical section
      (if method?
          (tmi-add! type-tag proto method fn)
          (tmi-drop! type-tag proto (list method)))))
  ;; mirror onto the type's descriptor ptable (record types only — a host tag
  ;; like "String"/"Object" has no desc). A re-def invalidated the old desc's
  ;; ptable (set it to #f), and this call populates the new desc's ptable.
  (let ((desc (hashtable-ref chez-tag-desc type-tag #f)))
    (when desc
      ;; intern-pm-key first, OUTSIDE the lock it takes itself, then the ptable
      ;; create-and-write as one step for the same reason as above
      (let ((k (intern-pm-key proto method)))
        (jolt-with-mutex rec-tbl-mu
          (let* ((old (or (jrdesc-ptable desc) '#()))
                 (n (fxmax (vector-length old) (fx+ k 1)))
                 (new (make-vector n #f)))
            (vector-for-each (let ((i 0)) (lambda (x) (vector-set! new i x) (set! i (fx+ i 1)))) old)
            (vector-set! new k fn)
            (when jolt-mt? (memory-order-release))
            (jrdesc-ptable-set! desc new))))))
  ;; a (re)registration of this impl invalidates any contagion clone built for it —
  ;; the clone captured the prior body. Keyed exactly (type/proto/method) so a
  ;; sibling type's clone survives; devirt-resolve-fl then falls back to devirt-resolve.
  (remove-clone! type-tag proto method)
  ;; the protocol-methods map the passes read is built from this registry, so
  ;; the inference-registry cache has to rebuild.
  (chez-infer-registry-bump!)
  (if #f #f))
(define (find-protocol-method type-tag proto method)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (and ti (let ((pi (hashtable-ref ti proto #f))) (and pi (hashtable-ref pi method #f))))))

;; The key mark-extend! (below) writes into a protocol's impl table to record
;; that the type EXTENDED the protocol rather than declaring it inline. It lives
;; here rather than beside mark-extend! because the two questions this file
;; answers about a type — what it implements, and what its class declares — both
;; have to be able to tell the two apart.
(define extend-mark "__jolt_extend__")
;; …and its counterpart, written by register-inline-protocol! for a protocol a
;; deftype/defrecord DECLARES in its own body. Both marks can sit in one table:
;; jolt lets a type that already declares a protocol inline be extended with it
;; afterwards, which the JVM refuses outright ("class T already directly
;; implements interface P for protocol"). The class question still has the JVM's
;; answer there — the class declares the interface, so instance? is true and a
;; later extend cannot take that away — so the inline mark WINS.
(define inline-mark "__jolt_inline__")
;; Was this impl table filled by extend/extend-type/extend-protocol ALONE?
(define (extend-impl-table? pi)
  (and pi
       (hashtable-ref pi extend-mark #f)
       (not (hashtable-ref pi inline-mark #f))
       #t))
;; The impl for METHOD the type's class has, under any protocol — one ref into
;; the by-method index, first registration wins. This is the hot one (every
;; record collection op asks it), so it neither locks nor allocates.
(define (find-method-any-protocol type-tag method)
  (let ((entries (tmi-entries type-tag method)))
    (and (pair? entries) (cdar entries))))
;; A deftype can implement a method NAME at two arities from two interfaces (e.g.
;; data.priority-map's seq: Seqable.seq[this] and Sorted.seq[this ascending]),
;; registered under different protocols. Pick the impl whose procedure accepts
;; the call's arg count (this + args); fall back to any same-named impl.
(define (proc-accepts? f n)
  (and (procedure? f) (bitwise-bit-set? (procedure-arity-mask f) n)))
;; #f when TYPE-TAG declares METHOD only at other arities: that is another method,
;; and the class the type extends answers this one, as on the JVM.
(define (find-method-any-protocol-arity type-tag method nargs)
  (let loop ((es (tmi-entries type-tag method)))
    (cond ((not (pair? es)) #f)
          ((proc-accepts? (cdar es) nargs) (cdar es))
          (else (loop (cdr es))))))
(define (type-satisfies? type-tag proto)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (and ti (hashtable-ref ti proto #f) #t)))
;; instance?'s question, which arrives as a CLASS name rather than a protocol key:
;; (instance? clojure.lang.ILookup x), (instance? some.ns.SomeProtocol x). Exact
;; first (a host-interface key is spelled the same), then match each of the type's
;; protocol keys as an interface name.
;;
;; An EXTENDED protocol does not count. On the JVM, extend/extend-type/
;; extend-protocol only file the implementation in the protocol's own method
;; table — the target class is never touched, so it gains neither the protocol's
;; interface nor its methods, and (instance? <the protocol's interface> x) stays
;; false while satisfies? becomes true. jolt files both kinds of implementation
;; in one registry, so the extend mark is what keeps the two questions apart.
;; Code leans on the distinction: sci.impl.types/eval-node? is
;; (instance? sci.impl.types.Eval x), meant to be true only for the AST nodes
;; that DECLARE Eval — SCI extends the same protocol onto sci.lang.Var and
;; friends for the eval function's sake. Answering true there made SCI classify
;; every resolved var as an AST node, so `resolve` returned nil inside a jolt SCI
;; context and no defrecord could find its protocol ("Protocol not found: P").
(define (type-implements-class?-uncached type-tag qname)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (define (declared? k)
      (let ((pi (hashtable-ref ti k #f)))
        (and pi (not (extend-impl-table? pi)))))
    (and ti
         (or (declared? qname)
             (let* ((ks (jolt-with-mutex rec-tbl-mu (hashtable-keys ti))) (n (vector-length ks)))
               (let loop ((i 0))
                 (and (fx< i n)
                      (or (let ((k (vector-ref ks i)))
                            (and (declared? k) (proto-class-match? k qname)))
                          (loop (fx+ i 1))))))))))
;; …and memoized per (type-tag, class-name), because that walk is not cheap and
;; instance? asks it repeatedly with the same pair. Every candidate key is run
;; through proto-class-match?, which re-derives BOTH sides' interface names —
;; string munging and allocation per protocol, per call — on top of the usual
;; snapshot-under-the-mutex. Measured at 1.8us per (instance? SomeProtocol x)
;; against 140ns for satisfies? answering the same question.
;;
;; Guarded by the same epoch pair as the descriptor ifc cache: an extend-type can
;; add a protocol and a class registration can change what an interface name
;; resolves to, and both only ever increase. Nested tag -> qname -> (epoch . bool)
;; so a hit is two refs and no allocation.
(define type-class-memo (make-hashtable string-hash string=?))
(define type-class-memo-mu (make-mutex))
(define (type-implements-class? type-tag qname)
  (let* ((epoch (jrdesc-ifc-epoch))
         (inner (hashtable-ref type-class-memo type-tag #f))
         (hit (and inner (hashtable-ref inner qname #f))))
    (if (and hit (fx=? (car hit) epoch))
        (cdr hit)
        (let ((v (type-implements-class?-uncached type-tag qname)))
          (jolt-with-mutex type-class-memo-mu
            (let ((i2 (or (hashtable-ref type-class-memo type-tag #f)
                          (let ((h (make-hashtable string-hash string=?)))
                            (hashtable-set! type-class-memo type-tag h) h))))
              (hashtable-set! i2 qname (cons epoch v))))
          v))))
;; True when a deftype/record/reify instance DECLARES a method by this name (an
;; inline protocol impl), so clojure.core can prefer it over generic collection
;; behavior — e.g. (empty priority-map) must use the type's own empty, not return
;; {}, and (ifn? (reify IFn (invoke [_] …))) is true as on the JVM.
(def-var! "jolt.host" "jrec-method?"
  (lambda (v name)
    (cond ((jrec? v) (if (find-method-any-protocol (jrec-rtag v) name) #t #f))
          ((jreify? v) (if (reify-method-ref v name) #t #f))
          (else #f))))

;; the interfaces every defrecord carries, spelled both ways (the record arm of
;; value-host-tags below).
(define jrec-record-iface-tags
  '("IRecord" "clojure.lang.IRecord" "IPersistentMap" "clojure.lang.IPersistentMap"
    "APersistentMap" "Associative" "ILookup" "Seqable" "Counted"
    "IPersistentCollection" "IObj" "IMeta" "Map" "java.util.Map"
    "Iterable" "java.lang.Iterable" "Object"))

;; a jch-tags list always ends with "Object"; the tail without it, for splicing
;; ahead of another tag list.
(define (jch-tags-sans-object ts)
  (if (null? (cdr ts)) '() (cons (car ts) (jch-tags-sans-object (cdr ts)))))

;; A reify's dispatch tags: each declared protocol/interface as its JVM interface
;; name plus that interface's modeled ancestry, deduped, Object last — so an
;; extend-protocol filed under an interface name (clojure.lang.IReduceInit,
;; java.lang.Iterable, …) reaches a reify declaring it, exactly as instanceof
;; answers on the JVM. The reify's own method table is consulted before these
;; (protocol-resolve), so an inline impl still wins.
;;
;; A function of the protocol list and the class graph only, so it is memoized
;; per list (interned by make-reified-delegating, so one per reify site) and
;; stamped with jch-graph-epoch, which is what changes an interface's ancestry.
(define jreify-tags-memo (make-weak-eq-hashtable))
;; A reify form's or proxy's own generated class leads, so (extend (class r) P …)
;; reaches its instances.
(define (jreify-host-tags obj)
  (let ((tags (jreify-protos-host-tags obj)) (c (reify-class-name obj)))
    (if c (cons c tags) tags)))
(define (jreify-protos-host-tags obj)
  (let* ((ps (jreify-protos obj))
         (e (hashtable-ref jreify-tags-memo ps #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((epoch jch-graph-epoch)
               (tags (jreify-protos-tags ps)))
          (jolt-with-mutex jch-cache-mutex
            (when (fx= epoch jch-graph-epoch)
              (hashtable-set! jreify-tags-memo ps (cons epoch tags))))
          tags))))
(define (jreify-protos-tags protos)
  (let loop ((ps protos) (acc '()))
    (if (null? ps)
        (reverse (cons "Object" acc))
        (let inner ((ts (jch-tags (proto-iface-name (car ps)))) (acc acc))
          (if (null? ts)
              (loop (cdr ps) acc)
              (inner (cdr ts)
                     (let ((t (car ts)))
                       (if (or (string=? t "Object") (member t acc)) acc (cons t acc)))))))))

;; A class's tags with jolt's EXTRA spellings for the same representation spliced
;; in behind the class's own two: one Chez flonum answers for Double and Float,
;; one exact integer for Long and Integer. jch-tags is (fqn simple ancestors…
;; "Object"), so keeping the first two ahead of the extras leaves the concrete
;; class outranking both the supersets and the ancestry in dispatch order.
;;
;; Cached per name the way jch-tags is (same epoch stamp, same mutex, same
;; unlocked read), so every Long reports the ONE list rather than a fresh
;; splice per dispatch — which is also what lets the satisfies? memo
;; (records-dispatch.ss) keep an answer for a number: it stores only a list the
;; graph owns, and graph-owned-tags? below is how it asks.
(define jch-tags-plus-cache (make-hashtable string-hash string=?))
(define (jch-tags-plus name extra)
  (let ((e (hashtable-ref jch-tags-plus-cache name #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((epoch jch-graph-epoch)
               (ts (jch-tags name))
               (result (if (or (null? ts) (null? (cdr ts)))
                           (append ts extra)
                           (cons (car ts) (cons (cadr ts) (append extra (cddr ts)))))))
          (jolt-with-mutex jch-cache-mutex
            (when (fx= epoch jch-graph-epoch)
              (hashtable-set! jch-tags-plus-cache name (cons epoch result))))
          result))))
;; Is TAGS a list the class graph hands out and keeps — jch-tags' or
;; jch-tags-plus' cached list for its own head — as opposed to one built for a
;; single call (a record's cons onto its ancestry, a reify's, a named fn's)?
;; A per-call list is never the same object twice, so a cache keyed on the
;; object must not store it.
(define (graph-owned-tags? tags)
  (and (pair? tags)
       (let ((head (car tags)))
         (or (eq? tags (jch-tags head))
             (let ((e (hashtable-ref jch-tags-plus-cache head #f)))
               (and e (eq? tags (cdr e))))
             (let ((e (hashtable-ref fn-class-tags-tbl head #f)))
               (and e (eq? tags (cdr e))))))))
;; A fn class's dispatch tags: the class, then AFunction's ancestry. One list per
;; class (rebuilt when the class graph moves), so the memos keyed on the list
;; (resolve-memo, satisfies?'s) hit for every closure of a site. Read unlocked,
;; written under jch-cache-mutex: the jch-tags pattern.
(define fn-class-tags-tbl (make-hashtable string-hash string=?))
(define (fn-class-tags cls)
  (let ((e (hashtable-ref fn-class-tags-tbl cls #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((ge jch-graph-epoch)
               (tags (cons cls (jch-tags "clojure.lang.AFunction"))))
          (jolt-with-mutex jch-cache-mutex
            (hashtable-set! fn-class-tags-tbl cls (cons ge tags)))
          tags))))

;; Cached host tag lists for the fixed builtin types, published as a single
;; (epoch . vector) pair so unlocked readers never observe a torn epoch/vector
;; on weakly-ordered CPUs. Slots 0..19 fill lazily on first use (so class-graph
;; updates during library loading never recompute unused entries); slot 20 holds
;; a per-cseq-kind vector filled lazily from the same epoch, and slot 21 a Class's.
(define vht-cache (cons -1 #f))
(define (vht-refresh!)
  (let ((epoch jch-graph-epoch)
        (v (make-vector 22 #f)))
    (vector-set! v 20 (make-vector sk-count #f))
    (jolt-with-mutex jch-cache-mutex
      (if (fx= epoch jch-graph-epoch)
          (if (fx= (car vht-cache) epoch)
              (cdr vht-cache)
              (begin
                (set! vht-cache (cons epoch v))
                v))
          v))))
(define-syntax vht-slot
  (syntax-rules ()
    ((_ bv idx expr)
     (or (vector-ref bv idx)
         (let ((t expr))
           (vector-set! bv idx t)
           t)))))

;; host type-tag candidates for a non-record value (extend-protocol on builtins).
(define (value-host-tags obj)
  ;; numbers dispatch by actual type (a Double is NOT a Long): flonum -> Double,
  ;; exact ratio -> Ratio, exact integer -> Long.
  ;;
  ;; Every arm reads the class graph, so a scalar carries the SAME ancestry
  ;; isa?/supers report for its class and instance? (which answers from this
  ;; list) cannot disagree with them. These arms used to carry hand-written tag
  ;; lists that stopped at Number / CharSequence, so (instance? Comparable 1) was
  ;; false while (isa? Long Comparable) was true — and a protocol extended to an
  ;; interface a number implements never reached one.
  (let* ((c vht-cache)
         (bv (if (fx= (car c) jch-graph-epoch) (cdr c) (vht-refresh!))))
    (cond
      ((flonum? obj) (vht-slot bv 0 (jch-tags "java.lang.Double")))
      ((jfloat? obj) (vht-slot bv 1 (jch-tags "java.lang.Float")))
      ((and (number? obj) (exact? obj) (not (integer? obj)))
       (vht-slot bv 2 (jch-tags "clojure.lang.Ratio")))
      ;; exact integers split at the LONG RANGE (issue #627), the same
      ;; boundary the printer's N suffix uses — NOT the fixnum range: Chez
      ;; fixnums are 61-bit, so Long/MAX_VALUE is a Chez bignum that must
      ;; still be a Long (tools.reader asserts it). In range: Long, plus the
      ;; JVM-int breadth ported code checks for (Integer). Beyond: what the
      ;; JVM boxes as clojure.lang.BigInt, with the BigInteger tag kept —
      ;; jolt's one big representation serves both classes, a documented
      ;; superset. (instance? BigInt 21) is false on the JVM and now here.
      ((and (number? obj) (exact? obj) (integer? obj))
       (if (jolt-bigint-print? obj)
           (vht-slot bv 3 (jch-tags-plus "clojure.lang.BigInt" '("java.math.BigInteger" "BigInteger")))
           (vht-slot bv 4 (jch-tags-plus "java.lang.Long" '("java.lang.Integer" "Integer")))))
      ((number? obj) (vht-slot bv 5 (jch-tags "java.lang.Number")))
      ((string? obj) (vht-slot bv 6 (jch-tags "java.lang.String")))
      ((boolean? obj) (vht-slot bv 7 (jch-tags "java.lang.Boolean")))
      ((or (char? obj) (jsurr? obj)) (vht-slot bv 8 (jch-tags "java.lang.Character")))
      ((keyword? obj) (vht-slot bv 9 (jch-tags "clojure.lang.Keyword")))
      ((jolt-symbol? obj) (vht-slot bv 10 (jch-tags "clojure.lang.Symbol")))
      ;; a map entry is a flagged pvec — check before plain vectors so its
      ;; class tags are clojure.lang.MapEntry's (which include APersistentVector,
      ;; so vector checks still hold) plus java.util.Map$Entry.
      ((jolt-map-entry? obj) (vht-slot bv 11 (jch-tags "clojure.lang.MapEntry")))
      ;; a subvec view dispatches as the JVM's SubVector: through
      ;; APersistentVector every vector check holds, but an extend-protocol
      ;; on the concrete PersistentVector does NOT catch it (issue #629)
      ((jolt-subvec-view? obj) (vht-slot bv 12 (jch-tags "clojure.lang.APersistentVector$SubVector")))
      ((pvec? obj) (vht-slot bv 13 (jch-tags "clojure.lang.PersistentVector")))
      ((pmap? obj) (if (pmap-array? obj)
                       (vht-slot bv 14 (jch-tags "clojure.lang.PersistentArrayMap"))
                       (vht-slot bv 15 (jch-tags "clojure.lang.PersistentHashMap"))))
      ((pset? obj) (vht-slot bv 16 (jch-tags "clojure.lang.PersistentHashSet")))
      ;; A seq dispatches as the concrete class its flavor says it is — the same
      ;; answer (class …) gives, read from the same table (host-class.ss
      ;; cseq-class-name, a forward reference resolved at dispatch time). So
      ;; extend-protocol clojure.lang.IPersistentList (algo.monads' writer monad)
      ;; catches a real list, and an extend-protocol on the concrete
      ;; PersistentList no longer also swallows every vector seq and map seq.
      ((cseq? obj)
       (let* ((k (cseq-kind obj))
              (cv (vector-ref bv 20))
              (ts (vector-ref cv k)))
         (or ts
             (let ((t (jch-tags (cseq-class-name obj))))
               (vector-set! cv k t)
               t))))
      ((empty-list-t? obj) (vht-slot bv 17 (jch-tags "clojure.lang.PersistentList$EmptyList")))
      ;; a lazy seq (map/filter/… result) is clojure.lang.LazySeq: a Sequential
      ;; ISeq, but not a PersistentList — matching the JVM so extend-protocol /
      ;; instance? on a deferred seq dispatch like an eager one where they should.
      ((jolt-lazyseq? obj) (vht-slot bv 18 (jch-tags "clojure.lang.LazySeq")))
      ;; a var is clojure.lang.Var (also IDeref / IFn) — reitit's Expand protocol
      ;; extends to Var so a #'handler route dispatches.
      ((var-cell? obj) (vht-slot bv 19 (jch-tags "clojure.lang.Var")))
        ;; a Class VALUE — a modeled host Class (jhost "class") or a deftype/record
        ;; type token (make-type-token). Both are java.lang.Class on the JVM, so a
        ;; protocol extended to Class dispatches on them (schema extends its Schema
        ;; protocol to Class, then calls (spec SomeClass)).
        ((or (jclass? obj) (and (procedure? obj) (deftype-ctor-tag obj)))
         (vht-slot bv 21 (jch-tags "java.lang.Class")))
        ;; a named fn reports its own JVM-style class "ns$munged-name" (the same
        ;; (class the-fn) yields) ahead of AFunction's ancestry from the class
        ;; graph, so a protocol extended to a SPECIFIC fn's class dispatches on
        ;; it — schema keys its primitive schemas by (class @(resolve 'double))
        ;; and friends. The ancestry is the same list an anonymous fn reports
        ;; below; a hand-copied list here had no Comparator, Runnable or
        ;; Callable, so (instance? java.util.Comparator inc) was false while
        ;; (instance? java.util.Comparator (fn [a b] 0)) was true.
        ;; The class is a registered literal's site class (host-class.ss
        ;; procedure-class-name), else the var a def named it into; the list is
        ;; the one fn-class-tags keeps per class, so dispatch memoizes on it.
        ((and (procedure? obj)
              (or (procedure-class-name-hook obj)
                  ;; a miss may be another thread growing the table: ask again under its lock
                  (let ((p (or (hashtable-ref proc-name-tbl obj #f) (and jolt-mt? (proc-name-of obj)))))
                    (and p (var-fn-class-name (car p) (cdr p))))))
         => fn-class-tags)
        ;; a value-layer shim value (java.time.*, URI, ByteBuffer, java.io reader/
        ;; writer, ArrayList/HashMap, …) reports its class's whole ancestry from the
        ;; single jhost-tag->fqn registry (class-hierarchy.ss). So (extend-protocol
        ;; java.time.temporal.Temporal …) fires on an Instant, java.io.Reader on a
        ;; PushbackReader, java.util.List on an ArrayList — each inheriting the
        ;; modeled supers instead of a hand-copied literal that drifts. A tag naming
        ;; no modeled class (in-stream) returns #f and falls through.
        ((and (jhost? obj) (jhost-value-tags (jhost-tag obj))) => (lambda (tags) tags))
        ;; arrays dispatch by their JVM array-class name — extend-protocol to
        ;; (Class/forName "[B") for byte[] (data.json, aws-api), "[C" for char[].
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'byte)) '("[B" "Object"))
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'char)) '("[C" "Object"))
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'int)) '("[I" "Object"))
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'long)) '("[J" "Object"))
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'double)) '("[D" "Object"))
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'short)) '("[S" "Object"))
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'float)) '("[F" "Object"))
        ((and (jolt-array? obj) (eq? (jolt-array-kind obj) 'boolean)) '("[Z" "Object"))
        ;; a typed reference array (String[], int[][]) is also an Object[]
        ((jolt-array? obj)
         (let ((k (jolt-array-kind obj)))
           (if (string? k)
               (list (na-kind-class-name k) "[Ljava.lang.Object;" "Object")
               '("[Ljava.lang.Object;" "Object"))))
        ;; host value types with a distinct record repr (not jhost-backed): a regex,
        ;; a #uuid, a #inst Date, a BigDecimal — each derives its ancestry from the
        ;; class graph. A #inst is a java.util.Date and a (Timestamp. ms) the jinst
        ;; child that is a java.sql.Timestamp (the instance? arm in inst-time.ss agrees).
        ((regex-t? obj) (jch-tags "java.util.regex.Pattern"))
        ((matcher-t? obj) (jch-tags "java.util.regex.Matcher"))
        ((juuid? obj) (jch-tags "java.util.UUID"))
        ((jinst? obj) (jch-tags (if (jts? obj) "java.sql.Timestamp" "java.util.Date")))
        ((jbigdec? obj) (jch-tags "java.math.BigDecimal"))
        ;; a bare procedure (fn) — extend-protocol to clojure.lang.{Fn,IFn,AFn}.
        ((procedure? obj) (jch-tags "clojure.lang.AFunction"))
        ((jolt-nil? obj) '("nil"))
        ;; a defrecord IS the clojure.lang map/record interfaces, so a protocol
        ;; extended to IRecord / IPersistentMap / Associative / Seqable / … (and not
        ;; to the record's own type) dispatches to it — e.g. core.logic extends
        ;; IWalkTerm to clojure.lang.IRecord, and walking a record value must hit
        ;; that, not the Object default (which would recur forever). The record's
        ;; own type is tried first (dispatch checks jrec-tag before these tags).
        ;; a reify reports its declared interfaces and their ancestry — see
        ;; jreify-host-tags above.
        ((jreify? obj) (jreify-host-tags obj))
        ;; A record that declares FURTHER interfaces beyond the automatic map set
        ;; reports those too (register-inline-protocol! files them as the tag's
        ;; supers in the class graph, so cddr of the cached jch-tags list — own
        ;; tag and simple segment dropped — is exactly the declared ancestry).
        ;; The common record declares nothing extra and keeps the shared list,
        ;; costing this hot fallback path one cons, as before.
        ((jrec-record? obj)
         (let* ((tag (jrec-tag obj))
                (extra (cddr (jch-tags tag))))
           (cons (jrec-rtag obj) (if (null? (cdr extra))
                         jrec-record-iface-tags
                         (append (jch-tags-sans-object extra) jrec-record-iface-tags)))))
        ;; a bare deftype dispatches through its own tag first, then its declared
        ;; interfaces and their modeled ancestry — an extend-protocol filed under
        ;; clojure.lang.IReduceInit reaches a deftype declaring it, as instanceof
        ;; does. The tag's own SIMPLE segment is dropped (cddr): extensions on a
        ;; deftype name file under its ns-qualified tag, and a bare segment could
        ;; collide with a host class of the same name. A type declaring no
        ;; interfaces keeps (tag "Object").
        ;; A redefined type's old instance dispatches through its retired
        ;; registry tag (records.ss jrdesc-rtag) ahead of the same ancestry.
        ((jrec? obj) (let ((tag (jrec-tag obj))) (cons (jrec-rtag obj) (cddr (jch-tags tag)))))
        ;; a throwable reports its OWN class and that class's ancestry, so
        ;; (extend-protocol P Throwable …) reaches an ex-info or a host-constructed
        ;; RuntimeException. clojure.datafy extends Datafiable to Throwable exactly
        ;; this way; without it the Object default won and datafy never reached
        ;; Throwable->map.
        ((jolt-ex-info-record? obj) (jch-tags (jolt-ex-info-record-class-name obj)))
        ;; an atom is clojure.lang.Atom — an IRef, so a protocol extended to IRef
        ;; or IDeref dispatches on one (clojure.datafy again).
        ((jolt-atom? obj) (jch-tags "clojure.lang.Atom"))
        ;; a namespace value is clojure.lang.Namespace — (class *ns*) already says
        ;; so, and clojure.datafy extends Datafiable to it.
        ((jns? obj) (jch-tags "clojure.lang.Namespace"))
        ;; anything else that reports a modeled class — an agent, a volatile, a
        ;; delay, a future, a promise, a reduced box, a chunk buffer, a ref —
        ;; dispatches as that class and its ancestry: the class arms name it
        ;; (host-class.ss) and the graph carries its supers, so an extension on
        ;; clojure.lang.Volatile, or on IDeref for any of them, reaches the
        ;; value. The same class instance? reads. A value naming no modeled
        ;; class stays a plain Object; this is the last arm, so only values
        ;; every arm above declined pay for the lookup. jolt-class-name is the
        ;; java host layer's (host-class.ss, loaded after this file); the Gambit
        ;; runtime shares this file and shims it to answer no class (rt-core.ss).
        ((let ((n (jolt-class-name obj))) (and (string? n) (jch-known-exact? n) n))
         => jch-tags)
        (else '("Object")))))


;; assoc every entry of a map onto a record — the __extmap of the record
;; class's full constructor, carried as extension fields.
(define (jrec-assoc-entries r ext)
  (let loop ((s (jolt-seq ext)) (r r))
    (if (jolt-nil? s) r
        (let ((e (seq-first s)))
          (loop (seq-step s) (jolt-assoc r (jolt-nth e 0) (jolt-nth e 1)))))))

;; ---- the native that handles the analyzer/overlay call ----------------------
;; make-deftype-ctor: (name-sym field-kws field-tags field-muts field-metas
;; field-methods) -> ctor closure. field-methods, given only when there are any,
;; names the primitive fields the type also declares a no-arg method for.
;; The tag is baked at definition time in the type's ns (chez-current-ns).
;; A record's constructor, at its positional arity: one native allocation
;; (make-jrecN — desc, no extension map, the hasheq slot unset, then the fields
;; inline), with a ^double or ^long field cast as the field vector path does it. Every
;; other arity — the JVM's second (fields, __meta, __extmap) constructor, or a
;; wrong count — goes to SLOW. The variadic ctor this replaces consed a rest
;; list, measured its length, filled a field vector and applied a per-arity ctor
;; to it, so (R. …) and the ->R factory outside an optimized build cost 4x the
;; allocation they exist to perform. CO is a per-field cast vector (chez-field-prim-kind), or #f
;; when the type declares none, so an untagged record tests nothing per field.
(define-syntax jrec-fixed-ctor
  (syntax-rules ()
    ((_ mk desc co slow (a ...) (i ...))
     (case-lambda
       ((a ...)
        (if (or (not co) (and (jrec-prim-fits? (vector-ref co i) a) ...))
            (mk desc jolt-nil 0 jolt-nil a ...)
            (mk desc jolt-nil 0 jolt-nil (jrec-prim-coerce (vector-ref co i) a) ...)))
       (args (slow args))))))
;; The value a deftype's name holds stands for its class (deftype-ctor-tag), so it
;; constructs nothing: called, it is the ClassCastException a Class is. A closure
;; of its own per type, being keyed by identity.
(define (make-type-token tag)
  (lambda args
    (throw-jvm 'ClassCastException
               (string-append "class java.lang.Class cannot be cast to class clojure.lang.IFn (" tag ")"))))
;; fn? is (instance? clojure.lang.Fn x) on the JVM, so a deftype or reify that
;; declares the Fn marker answers true too, as instance? already does here
;; (own-type-declares? is records-interop.ss's, loaded later), and a type's token is
;; no fn. Every token runs the one code object of the lambda above, so a procedure
;; that runs another is a fn without a look in the table. Where procedures answer no
;; code (Gambit) each is looked up.
(define jolt-fn?
  (let ((token-code (sa-procedure-code (make-type-token ""))))
    (lambda (x)
      (if (procedure? x)
          (not (and (eq? (sa-procedure-code x) token-code) (deftype-ctor-tag x)))
          (own-type-declares? "clojure.lang.Fn" x)))))
(def-var! "clojure.core" "fn?" jolt-fn?)
;; the constructor of the type TOKEN names: what (Name. ...) calls and ->Name holds
(define (deftype-factory token)
  (hashtable-ref class-ctors-tbl (deftype-ctor-tag token) #f))
;; make-deftype-class is what the deftype macro calls: the type, as the token its name
;; holds. make-deftype-ctor makes the same type and answers its constructor, standing
;; for the class too, which is what the macro called before Name and ->Name were two
;; values: a seed minted then, as stage0 may be, still boots on this runtime.
(define (make-deftype-class . args) (apply define-deftype! #t args))
(define (make-deftype-ctor . args) (apply define-deftype! #f args))
(define (define-deftype! token? name-sym field-kws . rest-args)
  (let* ((tag (string-append (chez-current-ns) "." (symbol-t-name name-sym)))
         (kws (seq->list field-kws))
         (field-tags (if (pair? rest-args) (seq->list (car rest-args)) '()))
         ;; the cast each ^double or ^long field gives a value on construction
         ;; (JVM primitive-field parity), so reading it back is that primitive.
         (prim-flags (list->vector (map chez-field-prim-kind field-tags)))
         (nprim (vector-length prim-flags))
          (desc (make-jrdesc tag kws))
          ;; index the descriptor so register-protocol-method can mirror impls
          ;; onto its ptable (protocol-resolve's record fast path). A re-def of
          ;; the same type tag installs a fresh desc here, and the new definition
          ;; starts from nothing. The old descriptor is retired, not invalidated:
          ;; instances built before keep the old class's impls (its dispatch
          ;; vector stays) and stop being instances of the new class -- see
          ;; retire-type-desc!.
          (_ (let ((old-desc (hashtable-ref chez-tag-desc tag #f)))
               (when old-desc (retire-type-desc! tag old-desc))))
          (_ (jolt-with-mutex rec-tbl-mu
               (hashtable-set! chez-tag-desc tag desc)))
         (nf (length kws))
         ;; the ctor var's name, baked at definition (the JVM ArityException
         ;; names the positional ctor: "… passed to: ns/->Name").
         (ctor-name (string-append (chez-current-ns) "/->" (symbol-t-name name-sym)))
           (build (lambda (args)
                    (let ((v (make-vector nf jolt-nil)))
                      (let loop ((as args) (i 0))
                        (if (or (null? as) (fx=? i nf)) (make-jrec desc v jolt-nil)
                            (let ((a (car as)))
                             (vector-set! v i (jrec-flag-coerce prim-flags i a))
                             (loop (cdr as) (+ i 1))))))))
           (slow (lambda (args)
                   (let ((n (length args)))
                     (cond
                       ((= n nf) (build args))
                       ;; A record class has a second constructor on the JVM:
                       ;; the fields, then __meta and __extmap. (R. f1 .. fn m
                       ;; ext) is what a macro building records without the
                       ;; positional factory emits (typed.clojure's create-expr
                       ;; expands to `new` with all eight).
                       ((and (= n (+ nf 2)) (hashtable-ref chez-record-type-tbl tag #f))
                        (let* ((r (build args))
                               (m (list-ref args nf))
                               (ext (list-ref args (+ nf 1)))
                               (r (if (jolt-nil? ext) r (jrec-assoc-entries r ext))))
                          (if (jolt-nil? m) r (jolt-with-meta r m))))
                       (else
                        (throw-jvm (quote ArityException)
                          (string-append "Wrong number of args (" (jvm-arity-count n)
                                         ") passed to: " ctor-name)))))))
           ;; the positional arity, straight to the native per-field-count ctor —
           ;; see jrec-fixed-ctor
           (co (and (exists (lambda (x) x) (vector->list prim-flags))
                    (let ((v (make-vector nf #f)))
                      (do ((i 0 (fx+ i 1))) ((fx=? i (fxmin nf nprim)) v)
                        (vector-set! v i (vector-ref prim-flags i))))))
           (ctor (case nf
                   ;; not a case-lambda: a 0-arity clause beside a bare rest clause is the
                   ;; pair Gambit's expander drops the rest parameter of
                   ;; (backend_scheme.clj emit-fn)
                   ((0) (lambda args (if (null? args) (make-jrec0 desc jolt-nil 0 jolt-nil) (slow args))))
                   ((1) (jrec-fixed-ctor make-jrec1 desc co slow (a0) (0)))
                   ((2) (jrec-fixed-ctor make-jrec2 desc co slow (a0 a1) (0 1)))
                   ((3) (jrec-fixed-ctor make-jrec3 desc co slow (a0 a1 a2) (0 1 2)))
                   ((4) (jrec-fixed-ctor make-jrec4 desc co slow (a0 a1 a2 a3) (0 1 2 3)))
                   ((5) (jrec-fixed-ctor make-jrec5 desc co slow (a0 a1 a2 a3 a4) (0 1 2 3 4)))
                   ((6) (jrec-fixed-ctor make-jrec6 desc co slow (a0 a1 a2 a3 a4 a5) (0 1 2 3 4 5)))
                   ((7) (jrec-fixed-ctor make-jrec7 desc co slow (a0 a1 a2 a3 a4 a5 a6) (0 1 2 3 4 5 6)))
                   ((8) (jrec-fixed-ctor make-jrec8 desc co slow (a0 a1 a2 a3 a4 a5 a6 a7) (0 1 2 3 4 5 6 7)))
                   ;; wider: the generated per-width positional ctor (records.ss
                   ;; jrec-wide-ctor), the variadic path past its bound
                   (else (or (jrec-wide-ctor nf desc co slow)
                             (lambda args (slow args))))))
           (token (if token? (make-type-token tag) ctor))
           ;; is the simple name's constructor a deftype's? Asked before this type's
           ;; own goes in, which may replace the one it is compared with.
           (simple (symbol-t-name name-sym))
           (simple-free?
             (let ((cur (hashtable-ref class-ctors-tbl simple #f))
                   (t (hashtable-ref chez-simple-name-tag simple #f)))
               (or (not cur) (and t (eq? cur (hashtable-ref class-ctors-tbl t #f)))))))
    ;; Register the ctor under its fully-qualified tag ("ns.Name") — a bare
    ;; (Name. …) in the DEFINING ns is qualified to this by the analyzer, so a
    ;; deftype whose simple name collides with a built-in host class (tools.reader's
    ;; PushbackReader vs java.io.PushbackReader) still resolves correctly there.
    (class-ctor-set! tag ctor)
    ;; Also register the simple name so (Name. …) resolves ns-agnostically across
    ;; files — BUT never clobber a built-in host class of the same simple name (an
    ;; unrelated ns's bare (Name. …) must still reach the built-in). An entry that is
    ;; some deftype's ctor is fine to overwrite (last def wins, and a redefinition
    ;; replaces its own). simple-free? compares the entry itself: a deftype that left a
    ;; host class's entry alone still records its tag in chez-simple-name-tag, so the
    ;; tag alone let a second same-named deftype take java.io.IOException's bare ctor.
    ;; A host class whose shim loads on first reference (lazy-shims.ss) counts as
    ;; built in although its ctor is not in the table yet: babashka.process's
    ;; ProcessBuilder record must not take a bare (ProcessBuilder. cmd) elsewhere.
    (when (and simple-free? (not (lazy-shims-provides? simple)))
      (class-ctor-set! simple ctor))
    ;; index the tag so a cross-ns extend-protocol resolves the bare type name.
    (jolt-with-mutex rec-tbl-mu
      (hashtable-set! chez-deftype-tag-set tag #t)
      (hashtable-set! chez-simple-name-tag (symbol-t-name name-sym) tag))
    ;; graft the type onto the class graph so isa?/supers/ancestors see it. A
    ;; bare deftype is an IType; defrecord (which runs register-record-type!
    ;; right after) replaces the row with the record interface set.
    (jch-set-supers! tag '("clojure.lang.IType"))
    (deftype-ctor-tag-set! token tag)
    ;; every deftype and defrecord class has a static getBasis on the JVM: its
    ;; field symbols, each carrying the metadata it was declared with (hints,
    ;; mutability). The macro hands that meta over as a 4th argument.
    (let* ((metas (if (and (pair? rest-args) (pair? (cdr rest-args)) (pair? (cddr rest-args)))
                      (seq->list (caddr rest-args))
                      '()))
           (basis (apply jolt-vector
                         (let loop ((ks kws) (ms metas))
                           (if (null? ks) '()
                               (let ((s (jolt-symbol #f (keyword-t-name (car ks))))
                                     (m (if (pair? ms) (car ms) jolt-nil)))
                                 (cons (if (jolt-nil? m) s (jolt-with-meta s m))
                                       (loop (cdr ks) (if (pair? ms) (cdr ms) '())))))))))
      (user-type-statics-merge! tag (list (cons "getBasis" (lambda () basis)))))
    ;; record the shape for whole-program inference, keyed by the positional
    ;; ctor var "ns/->Name" the analyzer resolves a (->Name …) call to.
    (register-record-shape! (string-append (chez-current-ns) "/->" (symbol-t-name name-sym))
                            kws field-tags tag)
    (let ((arg (lambda (i) (if (fx>? (length rest-args) i) (seq->list (list-ref rest-args i)) '())))
          ;; a caller that says nothing of a field says nothing is wrong with it
          (pad (lambda (xs d) (let loop ((ks kws) (xs xs))
                                (cond ((null? ks) '())
                                      ((null? xs) (cons d (loop (cdr ks) '())))
                                      (else (cons (car xs) (loop (cdr ks) (cdr xs)))))))))
      (declare-type-fields! tag kws (pad field-tags jolt-nil) (pad (arg 1) #t) (arg 3)))
    token))

;; make-protocol: a protocol value the overlay reads via (get p :name)/(get p :methods),
;; carrying the keys Clojure's protocol map carries for everyone else — :sigs,
;; :doc and :method-map here, plus :var, which defprotocol assoc's after the def
;; (the var does not exist yet at this call).
;;
;; :doc is PRESENT ONLY WHEN THE PROTOCOL HAS A DOCSTRING, which is what the
;; reference does: its opts map starts with :on/:on-interface and picks up :doc
;; only if it reads a leading string, so (contains? P :doc) is false for an
;; undocumented protocol rather than true-with-nil. jolt-nil is the macro's "no
;; docstring" signal, so an assoc, not a fixed key.
;;
;; The keys the reference has that jolt does NOT set — :on, :on-interface,
;; :method-builders — are a deliberate omission, not an oversight: they
;; describe the interface defprotocol generates on the JVM, and jolt generates
;; none (dispatch is by the receiver's type tag, protocol-resolve). Pinned
;; jolt-side in unit.edn (defprotocol-value) and written up in the divergence
;; legend. defprotocol's leading keyword options (:extend-via-metadata) are
;; merged onto the value by the macro, not passed here.
;;
;; Each trailing argument is optional only so a seed minted before it existed
;; still loads while it mints the next one: the arity the OLD prelude spells is
;; the one that has to keep working.
(define (make-protocol name-str methods . rest)
  (let* ((sigs (if (null? rest) (jolt-hash-map) (car rest)))
         (rest2 (if (null? rest) '() (cdr rest)))
         (doc (if (null? rest2) jolt-nil (car rest2)))
         (rest3 (if (null? rest2) '() (cdr rest2)))
         (method-map (if (null? rest3) (jolt-hash-map) (car rest3)))
         (base (jolt-hash-map proto-kw-jtype proto-kw-protocol
                              proto-kw-name (jolt-symbol jolt-nil name-str)
                              (keyword #f "methods") methods
                              (keyword #f "sigs") sigs
                              (keyword #f "method-map") method-map)))
    (if (jolt-nil? doc) base (jolt-assoc base (keyword #f "doc") doc))))

;; register-protocol-methods!: record each method's var-key -> [proto method] for
;; the inference driver (devirtualization). Dispatch itself is by the receiver's
;; type tag at call time, so this table is read only by `jolt build` inference.
;; Called by defprotocol-emitted code in the protocol's ns -- once per evaluation
;; of the defprotocol, so a second call for the same protocol is a redefinition
;; (forget-protocol-declarations!). The table holds each protocol's GENERATION:
;; 0 for the first definition, one more per redefinition -- the JVM's sequence
;; of protocol interfaces, which a call site compiled against one of them keeps
;; (protocol-direct-impl/site).
(define defined-protocols (make-hashtable string-hash string=?))
(define (protocol-gen proto)
  (jolt-with-mutex rec-tbl-mu (hashtable-ref defined-protocols proto #f)))
(define (register-protocol-methods! proto-name method-names)
  (let ((old-gen (jolt-with-mutex rec-tbl-mu
                   (let ((g (hashtable-ref defined-protocols proto-name #f)))
                     (hashtable-set! defined-protocols proto-name (if g (fx+ g 1) 0))
                     g))))
    (when old-gen
      ;; source analyzed before now names the old protocol
      (jolt-resolve-epoch-bump!)
      (forget-protocol-declarations! proto-name old-gen)))
  (let ((ns (chez-current-ns)))
    (for-each (lambda (mn)
                (let ((m (if (symbol-t? mn) (symbol-t-name mn) mn)))
                  (jolt-with-mutex rec-tbl-mu
                    (hashtable-set! chez-protocol-methods-tbl
                                    (string-append ns "/" m) (cons proto-name m)))))
              (seq->list method-names)))
  (chez-infer-registry-bump!)
  jolt-nil)

;; Re-evaluating a defprotocol makes a NEW protocol interface on the JVM, and the
;; classes compiled against the old one -- a deftype, defrecord or reify that
;; declared the protocol in its own body -- implement only the old one: a call
;; through the protocol's fns finds no impl for them, satisfies? and instance?
;; say no, until the type is defined again. An impl filed by extend/extend-type/
;; extend-protocol lives in the protocol's own method table, which the
;; redefinition merges into rather than replaces (emit-protocol's
;; alter-var-root merge), so those keep working.
;;
;; So a redefinition drops every impl table a type DECLARED for PROTO (the
;; inline mark, register-inline-protocol!) -- under live and retired registry
;; tags alike -- with its by-method index entries, the slots it filled in the
;; descriptor's dispatch vector, its devirt clones and the protocol interface in
;; the type's class graph row; and retires PROTO on every reify site laid out
;; against it (records-dispatch.ss forget-reify-protocol!).
(define (vector-copy/jolt v)
  (let* ((n (vector-length v)) (new (make-vector n #f)))
    (let loop ((i 0))
      (if (fx=? i n) new (begin (vector-set! new i (vector-ref v i)) (loop (fx+ i 1)))))))
(define (forget-protocol-declarations! proto gen)
  (forget-protocol-tables! proto gen (lambda (pi) (hashtable-ref pi inline-mark #f))))
;; drop?: which of PROTO's impl tables go -- the declared ones on a redefinition,
;; every one on a fresh definition (protocol-fresh-def!)
(define (forget-protocol-tables! proto gen drop?)
  (let ((dropped '()))                  ; ((tag table method ...) ...)
    (jolt-with-mutex rec-tbl-mu
      (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
      (vector-for-each
        (lambda (tag)
          (let* ((ti (hashtable-ref type-registry tag #f))
                 (pi (and ti (hashtable-ref ti proto #f))))
            (when (and pi (drop? pi))
              (let ((methods (let loop ((ks (vector->list (hashtable-keys pi))) (acc '()))
                               (cond ((null? ks) acc)
                                     ((or (string=? (car ks) extend-mark) (string=? (car ks) inline-mark))
                                      (loop (cdr ks) acc))
                                     (else (loop (cdr ks) (cons (car ks) acc)))))))
                (hashtable-delete! ti proto)
                (tmi-drop! tag proto methods)
                (jolt-with-mutex type-class-memo-mu (hashtable-delete! type-class-memo tag))
                (set! dropped (cons (cons tag (cons pi methods)) dropped))))))
        (hashtable-keys type-registry)))
    (let ((retired (retired-descs))
          (iface (proto-iface-name proto)))
      (for-each
        (lambda (e)
          (let* ((tag (car e))
                 (table (cadr e))
                 (methods (cddr e))
                 (desc (or (hashtable-ref chez-tag-desc tag #f)
                           (let loop ((rs retired))
                             (cond ((null? rs) #f)
                                   ((string=? (cdar rs) tag) (caar rs))
                                   (else (loop (cdr rs)))))))
                 ;; interned outside the lock, which intern-pm-key-by-name takes
                 (ids (map (lambda (m) (intern-pm-key-by-name proto m)) methods)))
            ;; the dropped table stays the impl a call site compiled against
            ;; generation GEN reaches on this class (protocol-direct-impl/site)
            (when (and desc (hashtable-ref table inline-mark #f))
              (save-declared-impls! desc proto gen table))
            (when desc
              (jolt-with-mutex rec-tbl-mu
                (let ((pt (jrdesc-ptable desc)))
                  (when pt
                    (let ((new (vector-copy/jolt pt)))
                      (for-each (lambda (id) (when (fx< id (vector-length new)) (vector-set! new id #f))) ids)
                      (when jolt-mt? (memory-order-release))
                      (jrdesc-ptable-set! desc new))))))
            (for-each (lambda (m) (remove-clone! tag proto m)) methods)
            ;; a live type's class graph row loses the protocol's interface (a
            ;; retired tag has no row: it shares its name's)
            (when (hashtable-ref chez-tag-desc tag #f)
              (let ((supers (jch-direct-supers tag)))
                (when (member iface supers)
                  (jch-set-supers! tag (let loop ((ss supers) (acc '()))
                                         (cond ((null? ss) (reverse acc))
                                               ((string=? (car ss) iface) (loop (cdr ss) acc))
                                               (else (loop (cdr ss) (cons (car ss) acc)))))))))))
        dropped))
    (forget-reify-protocol! proto gen)
    (chez-infer-registry-bump!)))

;; A defprotocol whose var does not exist yet -- its namespace was removed, or the
;; name unmapped -- makes a NEW protocol on the JVM: emit-protocol's defonce
;; creates a fresh var holding {}, and the impls extend filed live in the OLD
;; protocol map, which nothing reaches any more. jolt files every impl under the
;; protocol's "<ns>/<Name>" key, which outlives the var, so a protocol defined
;; again after remove-ns kept every extension of the one before it (a reload kept
;; extensions its source no longer has). Called by defprotocol before its def:
;; when PNAME names no var with a value in the current namespace and PKEY was defined
;; before, the extend impls go now; the declared ones go with the redefinition
;; register-protocol-methods! does next, which keeps them for the call sites
;; compiled against the old generation. A protocol jolt.reload keeps is re-def'd
;; from its stashed value, never through defprotocol, so its impls stay.
(define (protocol-fresh-def! pkey pname)
  (let ((c (var-cell-lookup (chez-current-ns) (if (symbol-t? pname) (symbol-t-name pname) pname)))
        (gen (protocol-gen pkey)))
    ;; "has a value", not var-cell-defined?: the compiler interns (and marks
    ;; defined) a var as it classifies the def, before this call runs
    (when (and gen (not (and c (not (jolt-var-unbound? (var-cell-root c))))))
      (forget-protocol-tables! pkey gen (lambda (pi) (not (hashtable-ref pi inline-mark #f))))))
  jolt-nil)

;; ---- call sites compiled against an older protocol generation -----------------
;; A call compiled before a protocol was redefined is, on the JVM, an interface
;; call against the OLD interface: a class that declared the protocol back then
;; still answers its own impl there, while a fresh call misses (Compiler
;; emitProto: `instanceof` the interface the site was compiled with, else the
;; var's fn). The back end's protocol site (emit-proto-site-call) holds the
;; protocol fn it loaded against; when the var no longer holds it, it asks
;; protocol-direct-impl/site with that fn, whose generation says which interface
;; the site means.
;;
;; desc -> (((proto . gen) . impl-table) ...): the inline impls a redefinition of
;; PROTO dropped from the class DESC describes, under the generation they
;; implemented. Keyed by descriptor, so a later redefinition of the TYPE does not
;; hand them to the new class. Read only on that slow path.
(define declared-impls-by-gen (make-weak-eq-hashtable))
(define (save-declared-impls! desc proto gen table)
  (jolt-with-mutex rec-tbl-mu
    (hashtable-set! declared-impls-by-gen desc
                    (cons (cons (cons proto gen) table)
                          (hashtable-ref declared-impls-by-gen desc '())))))
;; protocol fn -> the generation of its protocol when defprotocol made it
(define protocol-fn-gens (make-weak-eq-hashtable))
(define (protocol-fn-gen f)
  (jolt-with-mutex rec-tbl-mu (hashtable-ref protocol-fn-gens f #f)))
(define (protocol-direct-impl/site proto-name method-name obj shim)
  (let ((g (and shim (protocol-fn-gen shim)))
        (cur (protocol-gen proto-name)))
    (if (and g cur (fx<? g cur))
        (cond
          ((jrec? obj)
           (let ((e (jolt-with-mutex rec-tbl-mu
                      (let loop ((es (hashtable-ref declared-impls-by-gen (jrec-desc obj) '())))
                        (cond ((null? es) #f)
                              ((and (string=? (caaar es) proto-name) (fx=? (cdaar es) g)) (cdar es))
                              (else (loop (cdr es))))))))
             (and e (hashtable-ref e method-name #f))))
          ((jreify? obj)
           (and (reify-proto-retired-at? obj proto-name g)
                (reify-method-ref obj method-name)))
          (else #f))
        (protocol-direct-impl proto-name method-name obj))))

;; register-method: extend-type/extend register an impl. Host type names keep a
;; bare canonical tag; record names qualify to the current ns.
(define host-type-set
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (n) (hashtable-set! h n #t))
              '("Long" "Integer" "Number" "Double" "Ratio" "BigInt" "BigInteger"
                "String" "CharSequence" "Boolean" "Character"
                "Keyword" "Symbol" "Named" "Object" "nil"
                "Fn" "IFn" "AFn" "URI" "Var" "IDeref"
                "PersistentVector" "APersistentVector" "IPersistentVector"
                "PersistentArrayMap" "APersistentMap" "IPersistentMap"
                "PersistentHashSet" "APersistentSet" "IPersistentSet"
                "ASeq" "ISeq" "IPersistentCollection" "Associative" "Sequential"
                "PersistentList" "IPersistentList" "IPersistentStack"
                "Map" "java.util.Map" "List" "java.util.List" "Set" "java.util.Set"
                "Collection" "java.util.Collection" "Iterable" "java.lang.Iterable"
                "UUID" "BigDecimal" "Date" "Timestamp" "Instant" "java.sql.Date"
                "Pattern" "java.util.regex.Pattern"
                "Matcher" "java.util.regex.Matcher" "MatchResult" "java.util.regex.MatchResult"
                ;; java.time value types (extend-protocol Duration / ZonedDateTime / …)
                "Duration" "Period" "LocalDate" "LocalTime" "LocalDateTime"
                "ZonedDateTime" "OffsetDateTime" "OffsetTime" "ZoneId" "ZoneOffset"
                "Clock" "Year" "YearMonth" "Month" "DayOfWeek"
                "ChronoUnit" "ChronoField" "TemporalAmount" "TemporalUnit" "TemporalField"
                ;; ByteBuffer + JVM array classes (extend-protocol to (Class/forName "[B"))
                "ByteBuffer" "java.nio.ByteBuffer"
                "[B" "[C" "[I" "[J" "[D" "[S" "[F" "[Z" "[Ljava.lang.Object;"
                ;; java.io readers/writers — extend-protocol java.io.Reader (data.csv)
                "Reader" "java.io.Reader" "Writer" "java.io.Writer"
                "StringReader" "java.io.StringReader" "PushbackReader" "java.io.PushbackReader"
                "BufferedReader" "java.io.BufferedReader" "FilterReader" "java.io.FilterReader"
                "InputStream" "java.io.InputStream" "OutputStream" "java.io.OutputStream"))
    h))
;; JVM array class name for an array of KIND ((class (int-array 3)) -> "[I", like
;; the JVM's Class.getName for arrays): a String[] is "[Ljava.lang.String;", and
;; an array whose component is itself an array prefixes one more "[". A reference
;; array's kind is its component class name (java/natives-array.ss).
(define (na-kind-class-name k)
  (case k
    ((int) "[I") ((long) "[J") ((short) "[S") ((double) "[D")
    ((float) "[F") ((boolean) "[Z") ((byte) "[B") ((char) "[C")
    (else (cond ((not (string? k)) "[Ljava.lang.Object;")
                ((char=? (string-ref k 0) #\[) (string-append "[" k))
                (else (string-append "[L" k ";"))))))
(define (strip-prefix s p)
  (let ((pl (string-length p)))
    (and (> (string-length s) pl) (string=? (substring s 0 pl) p) (substring s pl (string-length s)))))
(define (canonical-host-tag type-name)
  (let ((base (or (strip-prefix type-name "java.lang.")
                  (strip-prefix type-name "java.util.regex.")
                  (strip-prefix type-name "java.util.")
                  (strip-prefix type-name "java.net.")
                  (strip-prefix type-name "java.math.")
                  (strip-prefix type-name "java.time.")
                  (strip-prefix type-name "clojure.lang.")
                  type-name)))
    ;; a host class if the literal set lists it OR the class graph models it — both
    ;; feed value-host-tags (which emits the same bare segment), so a protocol
    ;; extended to any modeled class keys under a tag the value reports. A
    ;; deftype/defrecord is in the graph too (its ancestry), but its VALUES report
    ;; the ns-qualified tag, not the bare segment — so a name that resolves to a
    ;; deftype never canonicalizes through the graph arm.
    (cond
      ;; a "ns$name" fn-class / inner-class name (from a Class value, e.g.
      ;; (class some-fn) -> "clojure.core$double") is always a host tag — the
      ;; value reports the same string in value-host-tags — so use it verbatim
      ;; rather than localizing it to the current ns (schema extends its Schema
      ;; protocol to (class @(resolve 'double)) and friends).
      ((let loop ((i 0)) (cond ((fx>=? i (string-length type-name)) #f)
                               ((char=? (string-ref type-name i) #\$) #t)
                               (else (loop (fx+ i 1)))))
       type-name)
      ;; a literal host-type-set member canonicalizes to its stripped base (which
      ;; is already the simple segment or an FQN the value reports verbatim, e.g.
      ;; "[Ljava.lang.Object;").
      ((hashtable-ref host-type-set base #f) base)
      ;; a graph-modeled class canonicalizes to its simple last segment — the tag
      ;; value-host-tags emits via jch-tags. Using base here would leave a partial
      ;; segment for nested packages (java.time.temporal.Temporal -> "temporal.Temporal"),
      ;; which no dispatch tag matches, so a class-keyed protocol never fires.
      ;; A dotted name must be modeled under that exact spelling (or be a known
      ;; class once its java.*/clojure.lang prefix is stripped): jch-known? falls
      ;; back to the last segment, so my.Shape read as modeled the moment ANY
      ;; class or protocol interface named Shape existed, and the extension was
      ;; filed under "Shape" where a __register-class! value reporting
      ;; "my.Shape" never looks.
      ((and (not (hashtable-ref chez-simple-name-tag type-name #f))
            (not (hashtable-ref chez-deftype-tag-set type-name #f))
            (if (dotted-name? type-name)
                (or (jch-known-exact? type-name)
                    (and (not (string=? base type-name)) (jch-known? base)))
                (jch-known? type-name)))
       (jch-last-segment type-name))
      ;; A dotted name the graph does not model and that names no deftype is still
      ;; a CLASS name: one a library declared for its own values through
      ;; __register-class! (whose tags-fn reports this exact string), or one jolt
      ;; does not model. File it verbatim. Falling through localized it to the
      ;; EXTENDING ns instead — filing the impl under "jdbc.impl.java.sql.Connection"
      ;; for (extend-protocol IConnection java.sql.Connection …) — a tag no value
      ;; can carry, so the extension silently never fired. That defeated the whole
      ;; point of __register-class!, which exists to make such an extension
      ;; dispatch. A deftype tag is dotted too, and verbatim is right for it as
      ;; well: it is already the tag format, so a forward extend by fully-qualified
      ;; name lands correctly instead of being prefixed twice.
      ((dotted-name? type-name) type-name)
      ;; an array class name ("[[I", "[Ljava.lang.String;") is the tag an array
      ;; of that class reports (value-host-tags), whether or not it has a dot
      ((and (fx>? (string-length type-name) 1) (char=? (string-ref type-name 0) #\[)) type-name)
      (else #f))))
;; An extend/extend-type/extend-protocol registration marks the tag as an
;; extender of the protocol (recorded inside type-registry so the per-case prune
;; restores it). deftype/defrecord inline impls go through register-inline-method
;; and skip the mark: the JVM compiles inline protocol methods into the class, so
;; extenders excludes them.
(define (mark-extend! tag proto-name)
  (jolt-with-mutex rec-tbl-mu
    (let ((ti (hashtable-ref type-registry tag #f)))
      (when ti (let ((pi (hashtable-ref ti proto-name #f)))
                 (when pi (hashtable-set! pi extend-mark #t)))))))
;; A deftype named by its JVM spelling — the namespace munged, rf.def_two.R3 for
;; the tag rf.def-two.R3 — is what a library computes from (namespace-munge *ns*)
;; and how typedclojure's subtype table spells every type-rep class. The tag.
;;
;; Only a name with an underscore can be such a spelling: munging turns dashes
;; into underscores, and jch-registered-name answers a name other than NM only
;; from the JVM-name table, whose keys all differ from their registered name by
;; that munge. Testing for the underscore first returns the same #f for every
;; other name without the lookup, which rebuilds the class-name tables from
;; every modeled class whenever a class was registered since the last one: once
;; per extend-type or extend-protocol that follows a new defrecord or deftype.
(define (jch-string-has-underscore? s)
  (let loop ((i (fx- (string-length s) 1)))
    (and (fx>=? i 0)
         (or (char=? (string-ref s i) #\_) (loop (fx- i 1))))))
(define (deftype-tag-for-jvm-name type-name)
  (and (jch-string-has-underscore? type-name)
       (not (hashtable-ref chez-deftype-tag-set type-name #f))
       (let ((c (jch-registered-name type-name)))
         (and c (not (string=? c type-name))
              (hashtable-ref chez-deftype-tag-set c #f)
              c))))
;; The class the extending namespace MAPS type-name to: an :import binds the short
;; name to the class token (natives-str.ss chez-runtime-import), and its registered
;; name is the tag. This is the JVM's first question for a bare name
;; (Compiler.maybeClass reads the ns mapping before trying Class.forName). A var
;; holding a class answers too — a superset: the JVM reads only a class mapping
;; here and rejects the var.
(define (ns-mapped-class-tag type-name)
  (let ((cell (var-cell-lookup (chez-current-ns) type-name)))
    (and cell
         (let ((v (var-cell-root cell)))
           (and (jclass? v) (jclass-name v))))))
;; The deftype or defrecord a bare name means in the extending namespace: one it
;; defined, or one it imported. The JVM reads the ns mapping before any other
;; class (Compiler.maybeClass), so (defrecord Pattern ...) or an import of
;; another namespace's Pattern makes the name that record, not
;; java.util.regex.Pattern. An import of a host class maps to no deftype tag and
;; falls through to canonical-host-tag.
(define (ns-deftype-tag type-name local)
  (and (not (dotted-name? type-name))
       (or (and (hashtable-ref chez-deftype-tag-set local #f) local)
           (let ((mapped (ns-mapped-class-tag type-name)))
             (and mapped (hashtable-ref chez-deftype-tag-set mapped #f) mapped)))))
(define (register-method type-name proto-name method-name fn)
  (let* ((type-name (or (deftype-tag-for-jvm-name type-name) type-name))
         (local (string-append (chez-current-ns) "." type-name))
         (mine (ns-deftype-tag type-name local))
         (host (and (not mine) (canonical-host-tag type-name)))
         ;; a deftype this ns defined or imported -> its tag; a host class -> its
         ;; canonical tag; a fully-qualified deftype name -> itself; another class
         ;; the ns maps -> that class; a deftype from another ns by simple name ->
         ;; its tag via the simple-name index.
         ;; Anything else is "Unable to resolve classname", as the JVM raises at
         ;; load time — never a registration under a tag no value carries, which
         ;; surfaced as a dispatch miss at the first call instead.
         (tag (cond (mine mine)
                    (host host)
                    ;; a deftype named by its FULLY-QUALIFIED name — the tag
                    ;; format itself, so it needs no ns prefix. schema does this:
                    ;; (extend-protocol Completer schema.spec.variant.VariantSpec
                    ;; …) from a third namespace. Without this the name is
                    ;; prefixed with the EXTENDING ns and the impl is filed under
                    ;; a tag no value carries.
                    ((hashtable-ref chez-deftype-tag-set type-name #f) type-name)
                    ((ns-mapped-class-tag type-name))
                    ((hashtable-ref chez-simple-name-tag type-name #f))
                    (else (throw-jvm 'IllegalArgumentException
                            (string-append "Unable to resolve classname: " type-name))))))
    ;; a jolt type that declares PROTO itself keeps its methods the class's own, and
    ;; a host interface named where a protocol belongs (the JVM refuses both) has
    ;; only the by-method index to be found through
    (register-impl! tag proto-name method-name fn
                    (or (not (proto-key-qualified? proto-name))
                        (let* ((ti (hashtable-ref type-registry tag #f))
                               (pi (and ti (hashtable-ref ti proto-name #f))))
                          (and pi (hashtable-ref pi inline-mark #f) #t))))
    (mark-extend! tag proto-name)
    jolt-nil))

;; register-inline-method: a deftype/defrecord inline impl. Registers for dispatch
;; under the ns-qualified record tag but does NOT mark it as an extender.
(define (register-inline-method type-name proto-name method-name fn)
  (register-protocol-method (string-append (chez-current-ns) "." type-name) proto-name method-name fn)
  jolt-nil)
;; record that a deftype/defrecord implements a protocol even when it adds no
;; methods (a MARKER protocol, e.g. core.match's IPseudoPattern) — so
;; instance?/satisfies? on the protocol hold.
(define (register-inline-protocol! type-name proto-name)
  (let ((tag (string-append (chez-current-ns) "." type-name)))
    (jolt-with-mutex rec-tbl-mu
      ;; the type gains a protocol: an epoch bump like a method registration,
      ;; so a memoized satisfies? (records-dispatch.ss) re-asks
      (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1))
      (let ((ti (or (hashtable-ref type-registry tag #f)
                    (let ((h (make-hashtable string-hash string=?))) (hashtable-set! type-registry tag h) h))))
        (unless (hashtable-ref ti proto-name #f)
          (hashtable-set! ti proto-name (make-hashtable string-hash string=?)))
        ;; the type DECLARES this protocol, whatever else marks the same table
        ;; later (see inline-mark): the class carries the interface from here on.
        (hashtable-set! (hashtable-ref ti proto-name #f) inline-mark #t))))
  ;; the protocol's interface joins the type's class ancestry, spelled like the
  ;; JVM interface. A protocol key carries its defining ns, so "a.b/P" is the
  ;; interface a.b.P wherever the implementing type lives. A dotted host name
  ;; (clojure.lang.IPersistentMap, a java interface) is already canonical.
  (let ((iface (cond
                 ((proto-key-qualified? proto-name) (proto-iface-name proto-name))
                 ((dotted-name? proto-name) proto-name)
                 ;; a SIMPLE name: an imported JVM interface (IPersistentMap, from
                 ;; (:import (clojure.lang IPersistentMap))) resolves to its
                 ;; canonical FQN so the type inherits that interface's own
                 ;; ancestry (IPersistentMap → Associative → IPersistentCollection);
                 ;; anything else is qualified against the defining ns.
                 (else
                  (let ((fqn (jch-fqn-of-simple proto-name)))
                    (if (string=? fqn proto-name)
                        (string-append (jch-munge-segments (chez-current-ns)) "." proto-name)
                        fqn))))))
    (jch-mark-interface! iface)
    (jch-register-supers! (string-append (chez-current-ns) "." type-name) (list iface)))
  jolt-nil)

;; ---- a method declared and not defined ---------------------------------------
;; A type that names a protocol or interface in its body has every method of it,
;; and calling one it does not define is an AbstractMethodError. jolt files only
;; the methods a type defines, so a call that found none asks here, on its way to
;; the "No matching method" of a class that has no such member.
(define (abstract-method-throw obj method-name)
  (jolt-throw (jolt-host-throwable "java.lang.AbstractMethodError"
    (string-append "Method " (jolt-class-label obj) "/" (class-munge-name method-name) "() is abstract"))))
;; Every class has Object's methods, whatever an interface declares.
(define (object-member? name argc)
  (or (and (fx=? argc 0) (member name '("hashCode" "toString" "getClass" "notify" "notifyAll" "wait")) #t)
      (and (fx=? argc 1) (string=? name "equals"))))
(define (string-contains? s sub)
  (let ((n (string-length s)) (m (string-length sub)))
    (let loop ((i 0))
      (and (fx<=? (fx+ i m) n)
           (or (string=? (substring s i (fx+ i m)) sub) (loop (fx+ i 1)))))))
;; Does the interface IFACE leave NAME abstract at ARGC arguments (java/iface-methods.ss)?
(define (iface-abstract-method? iface name argc)
  (let ((row (hashtable-ref iface-abstract-methods iface #f)))
    (and row (string-contains? row (string-append " " name "/" (number->string argc) " ")))))
;; The same of a jolt protocol, whose every method is abstract, by its var's :sigs.
(define (protocol-abstract-method? key name argc)
  (let* ((i (proto-str-index key #\/))
         (cell (var-cell-lookup (substring key 0 i) (substring key (fx+ i 1) (string-length key))))
         (v (and cell (var-cell-root cell))))
    (and v (jolt-protocol-value? v)
         (let ((m (class-munge-name name)))
           (let loop ((es (seq->list (jolt-seq (jolt-get v (keyword #f "sigs") jolt-nil)))))
             (and (pair? es)
                  (or (and (string=? m (class-munge-name (keyword-t-name (jolt-nth (car es) 0))))
                           (exists (lambda (args) (fx=? (jolt-count args) (fx+ argc 1)))
                                   (seq->list (jolt-seq (jolt-get (jolt-nth (car es) 1) (keyword #f "arglists") jolt-nil)))))
                      (loop (cdr es)))))))))
(define (abstract-in-any? keys name argc)
  (and (not (object-member? name argc))
       (exists (lambda (k)
                 (if (proto-key-qualified? k)
                     (protocol-abstract-method? k name argc)
                     (iface-abstract-method? (if (dotted-name? k) k (jch-fqn-of-simple k)) name argc)))
               keys)))
;; What a defrecord's own class defines beside the interfaces it is written with.
(define record-ifaces
  '("clojure.lang.IHashEq" "clojure.lang.IKeywordLookup" "clojure.lang.IObj"
    "clojure.lang.IPersistentMap" "java.util.Map"))
;; The protocols and interfaces the type TAG was defined with, as their keys.
(define (tag-declared-ifaces tag)
  (let ((ti (hashtable-ref type-registry tag #f)))
    (if ti
        (filter (lambda (k) (let ((pi (hashtable-ref ti k #f))) (and pi (hashtable-ref pi inline-mark #f))))
                (vector->list (jolt-with-mutex rec-tbl-mu (hashtable-keys ti))))
        '())))
(define (tag-abstract-method? tag name argc)
  (and (abstract-in-any? (tag-declared-ifaces tag) name argc)
       (not (and (hashtable-ref chez-record-type-tbl tag #f)
                 (abstract-in-any? record-ifaces name argc)))))
;; Has OBJ's type a method NAME of ARGC arguments that it declares and does not
;; define? Asked once no definition was found. A proxy is not such a type: what
;; it leaves out raises UnsupportedOperationException.
(define (abstract-method? obj name argc)
  (cond ((jrec? obj) (tag-abstract-method? (jrec-rtag obj) name argc))
        ((jreify? obj)
         (and (not (jreify-proxy? obj))
              (abstract-in-any? (filter (lambda (p) (not (reify-proto-retired? obj p))) (jreify-protos obj))
                                name argc)))
        (else #f)))
;; The same question for a core fn that calls one method of one interface (get
;; and ILookup.valAt): only that interface makes the type one it calls, whatever a
;; protocol of the program's names its methods. An instance of a type since
;; redefined goes by its own body: the class graph's row is the new definition's.
(define (declares-iface? obj iface)
  (cond ((jrec? obj)
         (and (not (jrec-record? obj))
              (if (jrec-retired? obj)
                  (jrec-declares-class? (jrec-rtag obj) iface)
                  (jrec-type-isa? obj iface))))
        ((jreify? obj) (and (reify-isa? obj iface) (not (jreify-proxy? obj))))
        (else #f)))
(define (declares-protocol? obj key)
  (cond ((jrec? obj) (and (member key (tag-declared-ifaces (jrec-rtag obj))) #t))
        ((jreify? obj) (and (not (jreify-proxy? obj))
                            (member key (jreify-protos obj))
                            (not (reify-proto-retired? obj key))))
        (else #f)))

;; A dispatch miss is worded as the reference's emit-method-builder words it —
;; the method as a keyword, the protocol as its var, the receiver's class by
;; name, "nil" for nil — so a caller matching on the reference's message (a
;; library's own miss handling, seq.ss's hand-written IKVReduce miss) reads the
;; same string here. proto-name is defprotocol's "<ns>/<Name>" key, which is the
;; var's print form. jolt-class-name is the java host layer's (host-class.ss,
;; loaded after this file); a receiver it cannot name reports "?". A type that
;; names the protocol in its body has the method, abstract.
(define (protocol-miss-throw proto-name method-name obj)
  (when (declares-protocol? obj proto-name) (abstract-method-throw obj method-name))
  (throw-jvm (quote IllegalArgumentException)
             (string-append "No implementation of method: :" method-name
                            " of protocol: #'" proto-name
                            " found for class: "
                            (if (jolt-nil? obj)
                                "nil"
                                (let ((n (guard (e (#t #f)) (jolt-class-label obj))))
                                  (if (string? n) n "?"))))))

;; protocol-resolve's walk over a plain value's host tags, memoized per
;; (protocol method, tag list) the way satisfies? memoizes its own walk
;; (records-dispatch.ss satisfies-memo), and stamped with the same two epochs:
;; the registry's (jolt-proto-epoch, bumped by every registration, prune and
;; inline marker) and the class graph's (jch-graph-epoch, which changes what a
;; tag list holds). The method is its interned key (intern-pm-key: two eq?-refs
;; on the name objects the call site passes) and the list is keyed eq?, so only
;; a list the class graph hands out and keeps is ever stored (graph-owned-tags?)
;; -- one built per call could never hit again. Without it every call walked
;; the value's tags through the string-keyed registry, three string hashes a
;; tag, until one had the method: a protocol extended to Object cost ~5 us a
;; call on a vector and ~3.5 us on a map, which is what core.logic's unifier
;; pays on every term it walks. Read unlocked, written under jch-cache-mutex
;; with both epochs re-checked, as satisfies-memo is.
;; Compact host-kind classifier for hot builtin types, matching value-host-tags
;; exactly. Ordered with the hottest receiver types first; anything outside this
;; set (bignums, ratios, jfloat, jsurr, arrays, regexes, jhost, records, reify,
;; closures, etc.) returns #f and takes the resolve-memo / value-host-tags path.
(define proto-host-kind-count (fx+ 16 sk-count))
(define-syntax proto-host-kind
  (syntax-rules ()
    ((_ x)
     (let ((v x))
       (cond ((string? v) 0)
             ((pvec? v) (cond ((jolt-map-entry? v) 2) ((jolt-subvec-view? v) 3) (else 4)))
             ((cseq? v) (fx+ 16 (cseq-kind v)))
             ((keyword? v) 1)
             ((jolt-nil? v) 10)
             ((pmap? v) (if (pmap-array? v) 5 6))
             ((jolt-lazyseq? v) 8)
             ((fixnum? v) 13)
             ((jolt-symbol? v) 11)
             ((boolean? v) 12)
             ((empty-list-t? v) 9)
             ((pset? v) 7)
             ((flonum? v) 14)
             ((char? v) 15)
             (else #f))))))

;; Flat dispatch table for hot builtin receiver kinds, indexed by interned
;; protocol-method key (pm-key) and then by proto-host-kind. Each populated
;; outer slot holds #(pe ge vec) where pe = jolt-proto-epoch and ge =
;; jch-graph-epoch are compared separately (avoiding any theoretical ARM64
;; sum collision from reordered loads) and vec has proto-host-kind-count
;; entries (impl procedure or #f). Read lock-free from protocol-resolve and
;; emitted protocol call sites; written under jch-cache-mutex.
(define proto-host-vtables (make-vector 64 #f))

(define (proto-host-vtable-ref pm-key obj)
  (let ((hk (proto-host-kind obj)))
    (and hk
         (let ((tbl proto-host-vtables))
           (and (fx< pm-key (vector-length tbl))
                (let ((e (vector-ref tbl pm-key)))
                  (and e
                       (fx= (vector-ref e 0) jolt-proto-epoch)
                       (fx= (vector-ref e 1) jch-graph-epoch)
                       (vector-ref (vector-ref e 2) hk))))))))

(define (proto-host-vtable-set! pm-key hk pe ge f)
  (when (procedure? f)
    (jolt-with-mutex jch-cache-mutex
      (when (and (fx= pe jolt-proto-epoch) (fx= ge jch-graph-epoch))
        (let* ((tbl proto-host-vtables)
               (len (vector-length tbl))
               (tbl (if (fx< pm-key len)
                        tbl
                        (let* ((nlen (fxmax (fx+ pm-key 16) (fx+ len len)))
                               (nv (make-vector nlen #f)))
                          (let loop ((i 0))
                            (when (fx< i len)
                              (vector-set! nv i (vector-ref tbl i))
                              (loop (fx+ i 1))))
                          (when jolt-mt? (memory-order-release))
                          (set! proto-host-vtables nv)
                          nv)))
               (e (vector-ref tbl pm-key)))
          (if (and e (fx= (vector-ref e 0) pe) (fx= (vector-ref e 1) ge))
              (begin
                (when jolt-mt? (memory-order-release))
                (vector-set! (vector-ref e 2) hk f))
              (let ((v (make-vector proto-host-kind-count #f)))
                (vector-set! v hk f)
                (let ((ne (vector pe ge v)))
                  (when jolt-mt? (memory-order-release))
                  (vector-set! tbl pm-key ne)))))))))

(define resolve-memo (make-eq-hashtable))
(define (resolve-by-host-tags proto-name method-name obj tags)
  (let* ((k (intern-pm-key proto-name method-name))
         (inner (hashtable-ref resolve-memo k #f))
         (e (and inner (hashtable-ref inner tags #f))))
    (if (and e
             (fx= (vector-ref e 0) jolt-proto-epoch)
             (fx= (vector-ref e 1) jch-graph-epoch))
        (let ((f (vector-ref e 2))
              (hk (proto-host-kind obj)))
          (when hk
            (proto-host-vtable-set! k hk (vector-ref e 0) (vector-ref e 1) f))
          f)
        (let* ((pe jolt-proto-epoch)
               (ge jch-graph-epoch)
               (f (let loop ((ts tags))
                    (cond ((null? ts) #f)
                          ((find-protocol-method (car ts) proto-name method-name))
                          (else (loop (cdr ts)))))))
          (unless f (protocol-miss-throw proto-name method-name obj))
          (let ((hk (proto-host-kind obj)))
            (when hk
              (proto-host-vtable-set! k hk pe ge f)))
          (when (graph-owned-tags? tags)
            (jolt-with-mutex jch-cache-mutex
              (when (and (fx= pe jolt-proto-epoch) (fx= ge jch-graph-epoch))
                (let ((t (or (hashtable-ref resolve-memo k #f)
                             (let ((t (make-weak-eq-hashtable)))
                               (hashtable-set! resolve-memo k t)
                               t))))
                  (hashtable-set! t tags (vector pe ge f))))))
          f))))

;; protocol-resolve: the impl procedure for obj — by record type tag, a reify's
;; instance-local method, or the protocol's extended impls over obj's host tags.
;; Raises if none implements the method. The dispatchN entry points apply it
;; directly so a protocol call doesn't cons a rest-list (the impl fn is always a
;; procedure, registered by register-(inline-)method/extend). The record branch
;; reads the per-type descriptor once and tries its eq?-keyed ptable (the interned
;; proto-method identity, current-epoch) before walking the nested string tables —
;; one field read + one eq?-ref instead of two field reads + three string hashes.
(define (protocol-resolve proto-name method-name obj)
  (cond
    ((and (jrec? obj)
          (let* ((desc (jrec-desc obj))
                 (f (find-protocol-method-desc desc proto-name method-name)))
            (or f (find-protocol-method (jrdesc-rtag desc) proto-name method-name)))))
    ((jreify? obj)
     => (lambda (_)
          (or (and (not (reify-proto-retired? obj proto-name))
                   (let ((f (reify-method-ref obj method-name)))
                     (when (and f (jreify-layout obj) (member proto-name (jreify-protos obj)))
                       (reify-vtable-set! (jreify-layout obj) (intern-pm-key proto-name method-name) f))
                     f))
              ;; not implemented on the reify — fall back to the protocol's
              ;; extended impls over the reify's host tags (e.g. an Object/default
              ;; extension). malli reifies some protocols and leans on the default.
              (let loop ((tags (value-host-tags obj)))
                (cond ((null? tags) (protocol-miss-throw proto-name method-name obj))
                      ((find-protocol-method (car tags) proto-name method-name))
                      (else (loop (cdr tags))))))))
    (else
     (let ((k (intern-pm-key proto-name method-name)))
       (or (proto-host-vtable-ref k obj)
           (resolve-by-host-tags proto-name method-name obj (value-host-tags obj)))))))
;; --- reduce over a type with its own CollReduce / InternalReduce / IKVReduce --
;; clojure.core.protocols extends the three to everything core reduces itself,
;; with fns that run core's own reduction. Until something else registers an impl
;; there is none for reduce to find, so seq.ss's hooks stay #f; the first one sets
;; the hook it concerns. An impl registered while that namespace loads is core's
;; and is kept here, so a resolved impl can be told from a program's: the
;; CollReduce ones that reduce a seq, and so ask InternalReduce, and the rest.
(define reduce-internal-ext? #f)
;; has a program extended one of them to a class of the host's, rather than to
;; types of its own? Only then can a value of core's have such an impl.
(define reduce-host-ext? #f)
(define reduce-core-loading? #t)
(define reduce-seq-impls '())
(define reduce-core-impls '())
(define reduce-protocols
  '("clojure.core.protocols/CollReduce" "clojure.core.protocols/InternalReduce" "clojure.core.protocols/IKVReduce"))
;; TYPE-TAG is #f for a reify's method
(define (note-reduce-impl! type-tag proto fn)
  (when (member proto reduce-protocols)
    (cond
      (reduce-core-loading?
       (if (and (string=? proto "clojure.core.protocols/CollReduce")
                (member type-tag '("Object" "ASeq" "LazySeq" "PersistentVector")))
           (set! reduce-seq-impls (cons fn reduce-seq-impls))
           (set! reduce-core-impls (cons fn reduce-core-impls))))
      (else
       (when (and type-tag (not (hashtable-ref chez-deftype-tag-set type-tag #f)))
         (set! reduce-host-ext? #t))
       (cond
         ((string=? proto "clojure.core.protocols/IKVReduce") (set! jolt-reduce-kv-ext kv-reduce-ext))
         (else
          (when (string=? proto "clojure.core.protocols/InternalReduce") (set! reduce-internal-ext? #t))
          (set! jolt-reduce-ext coll-reduce-ext)))
       ;; after the flags above, which a verdict is made from
       (set! coll-reduce-verdicts (make-vector reduce-kinds #f))
       (set! kv-reduce-verdicts (make-vector reduce-kinds #f))))))
(def-var! "clojure.core" "__core-reduce-impls-done!"
  (lambda () (set! reduce-core-loading? #f) jolt-nil))
;; The impl of PROTO's METHOD to weigh for V: the one V's own type or reify gives,
;; else, when ANY? says one may matter, whatever the protocol resolves to. What a
;; record's type gives is jrec-proto-method's cache.
(define (reduce-impl-for proto method v any?)
  (or (cond ((jrec? v)
             (jrec-proto-method v proto method))
            ((jreify? v)
             (and (member proto (jreify-protos v))
                  (not (reify-proto-retired? v proto))
                  (reify-method-ref v method)))
            (else #f))
      (and any? (protocol-resolve proto method v))))
;; Once a program extends one to a class of the host's, every reduce asks. For
;; core's own collections the answer is a function of the class alone, so it is
;; kept per kind, as (epochs . impl or #f), stamped with the two epochs that can
;; change it, both of which only rise (resolve-memo above). Read and written
;; unlocked: a racing write stores the same answer, or one under a stale stamp.
(define reduce-kinds (fx+ 7 sk-count))
(define coll-reduce-verdicts (make-vector reduce-kinds #f))
(define kv-reduce-verdicts (make-vector reduce-kinds #f))
(define-syntax reduce-kind
  (syntax-rules ()
    ((_ x) (cond ((cseq? x) (fx+ 7 (cseq-kind x)))
                 ((pmap? x) (if (pmap-array? x) 0 1))
                 ((pset? x) 2)
                 ((jolt-lazyseq? x) 3)
                 ((string? x) 4)
                 ((empty-list-t? x) 5)
                 ((jolt-nil? x) 6)
                 (else #f)))))
(define-syntax reduce-verdict
  (syntax-rules ()
    ((_ verdicts resolve coll)
     ;; the table is read once: an impl registered while one resolves replaces it
     (let ((k (reduce-kind coll)) (vs verdicts) (epochs (fx+ jolt-proto-epoch jch-graph-epoch)))
       (if (not k)
           (resolve coll)
           (let ((e (vector-ref vs k)))
             (if (and e (fx=? (car e) epochs))
                 (cdr e)
                 (reduce-verdict-add! vs k epochs (resolve coll)))))))))
(define (reduce-verdict-add! vs k epochs m)
  (let ((e (cons epochs m)))
    ;; the pair's contents must be visible before the pointer to it is
    (when jolt-mt? (memory-order-release))
    (vector-set! vs k e)
    m))
(define (coll-reduce-ext coll) (reduce-verdict coll-reduce-verdicts coll-reduce-resolve coll))
(define (kv-reduce-ext coll) (reduce-verdict kv-reduce-verdicts kv-reduce-resolve coll))
(define (coll-reduce-resolve coll)
  (and (not (pvec? coll))
       (let ((m (reduce-impl-for "clojure.core.protocols/CollReduce" "coll-reduce" coll
                                 (or reduce-host-ext? (and reduce-internal-ext? (or (jrec? coll) (jreify? coll)))))))
         (cond ((memq m reduce-seq-impls) (and reduce-internal-ext? seq-reduce-internal))
               ((memq m reduce-core-impls) #f)
               (else m)))))
;; coll-reduce over a seq: InternalReduce is asked once, of the seq the reduction
;; starts from.
(define seq-reduce-internal
  (let ((run (lambda (s f init)
               (jolt-invoke (protocol-resolve "clojure.core.protocols/InternalReduce" "internal-reduce" s) s f init))))
    (case-lambda
      ((coll f)
       (let ((s (jolt-seq coll)))
         (if (jolt-nil? s) (jolt-invoke f) (run (jolt-seq (seq-more s)) f (seq-first s)))))
      ((coll f init) (run (jolt-seq coll) f init)))))
(define (kv-reduce-resolve coll)
  (and (not (pmap? coll)) (not (pvec? coll))
       (let ((m (reduce-impl-for "clojure.core.protocols/IKVReduce" "kv-reduce" coll reduce-host-ext?)))
         (and (not (memq m reduce-core-impls)) m))))
;; InternalReduce's impl for core's seqs: the walk, asking no protocol
(def-var! "clojure.core" "__reduce-seq" (lambda (f init s) (reduce-seq f init (jolt-seq s))))
(def-var! "clojure.core" "__reduce1" jolt-reduce1)
(def-var! "clojure.core" "__reduce-kv1" jolt-reduce-kv1)
(def-var! "clojure.core" "__seq-reduce"
  (case-lambda
    ((coll f) (if reduce-internal-ext? (seq-reduce-internal coll f) (jolt-reduce1 f coll)))
    ((coll f init) (if reduce-internal-ext? (seq-reduce-internal coll f init) (jolt-reduce1 f init coll)))))
;; Does reduce hand COLL to an impl of its own type, rather than walk it?
(def-var! "clojure.core" "__reduces-itself?"
  (lambda (coll) (and (or (iface-method coll "reduce" 3) (user-coll-reduce coll) (iterable-type? coll)) #t)))
;; Fixed-arity entry points the protocol-method shims call: no rest-list, no seq
;; round-trip — apply the resolved impl directly. defprotocol emits one clause per
;; declared arity that calls the matching dispatchN.
(define (protocol-dispatch1 proto-name method-name obj)
  ((protocol-resolve proto-name method-name obj) obj))
(define (protocol-dispatch2 proto-name method-name obj a)
  ((protocol-resolve proto-name method-name obj) obj a))
(define (protocol-dispatch3 proto-name method-name obj a b)
  ((protocol-resolve proto-name method-name obj) obj a b))
(define (protocol-dispatch4 proto-name method-name obj a b c)
  ((protocol-resolve proto-name method-name obj) obj a b c))
(define (protocol-dispatch5 proto-name method-name obj a b c d)
  ((protocol-resolve proto-name method-name obj) obj a b c d))
;; the variadic fallback (a declared arity of 6+ args) takes a seqable rest.
(define (protocol-dispatch proto-name method-name obj rest-args)
  (let ((rest (if (jolt-nil? rest-args) '() (seq->list rest-args))))
    (apply (protocol-resolve proto-name method-name obj) obj rest)))

;; ---- :extend-via-metadata -----------------------------------------------------
;; A protocol defined with :extend-via-metadata true lets a VALUE implement a
;; method through its metadata: the key is the method's fully-qualified symbol
;; (my.ns/foo), the value the implementation. The reference's lookup order is
;; direct definitions first (a defrecord/deftype/reify that declares the
;; protocol in its own body — on the JVM, an instance of the generated
;; interface), then the value's metadata, then external extensions
;; (extend/extend-type/extend-protocol, which includes a record type extended
;; after the fact). defprotocol's shims for such a protocol call
;; protocol-resolve-meta instead of protocol-dispatchN; every other protocol
;; keeps the plain path and pays nothing for this. The back end's PIC and devirt
;; only recognize protocol-dispatchN, so they never cache past the metadata
;; check.
;;
;; protocol-direct-impl answers the first step alone: the impl a value's own
;; type DECLARES for the protocol, or #f. A record type's impl table counts
;; unless extend alone filled it (extend-impl-table?); a reify counts when the
;; protocol is one of the reify's own.
;; It is also the JVM's interface call: a compiled protocol call on a value whose
;; type declares the protocol never reads the var, so with-redefs or a redef of
;; the protocol fn reaches only extended receivers (Compiler emitProto). The back
;; end's protocol call site (emit-proto-site-call) asks it when the var no longer
;; holds the protocol fn the site compiled against.
(define (protocol-direct-impl proto-name method-name obj)
  (cond
    ((jrec? obj)
     (let* ((tag (jrdesc-rtag (jrec-desc obj)))
            (ti (hashtable-ref type-registry tag #f))
            (pi (and ti (hashtable-ref ti proto-name #f))))
       (and pi (not (extend-impl-table? pi)) (hashtable-ref pi method-name #f))))
    ((jreify? obj)
     (and (member proto-name (jreify-protos obj))
          (not (reify-proto-retired? obj proto-name))
          (reify-method-ref obj method-name)))
    (else #f)))
;; The impl for obj under a metadata-extensible protocol, in the reference's
;; order. meta-sym is the method's qualified symbol. A metadata value need not
;; be a procedure (any IFn implements the method on the JVM), so the shim
;; invokes whatever comes back as a Clojure call rather than applying it here.
(define (protocol-resolve-meta proto-name method-name meta-sym obj)
  (or (protocol-direct-impl proto-name method-name obj)
      (let ((m (jolt-meta obj)))
        (and (not (jolt-nil? m))
             (let ((f (jolt-get m meta-sym)))
               (and f (not (jolt-nil? f)) f))))
      (protocol-resolve proto-name method-name obj)))

;; ---- per-site polymorphic inline cache (PIC) --------------------------------
;; The back end emits, at each protocol call site it recognizes under --opt, a
;; cache keyed on the receiver's descriptor identity: a vector of N (desc . impl)
;; pairs, most recent first, and the epoch at which they were resolved. The
;; emitted call inlines the eq? scan over the cached descs (no string hashing, no
;; table walk, no helper call after warmup); a miss (uncached desc) or a stale
;; epoch resolves through jolt-pic-add, which returns the site's next cache. The
;; epoch guard invalidates the whole cache when ANY register-protocol-method runs
;; after it was resolved, so an extend-type at runtime can't leave a cached site
;; serving a pre-extension impl. jolt-pic-n is the cache width — 4 covers the
;; megamorphic bench; a monomorphic site stays on the devirt path below.
;;
;; Every thread calling the function shares the site's cache, so a cache vector
;; is never written once published: a miss builds a new one and the site cell is
;; set! to it, a single pointer store. A reader holds whichever vector it loaded,
;; whose pairs and epoch always agree. Two threads missing at once each publish
;; their own and one entry is lost, which costs a later miss and nothing else.
;;
;; A site that has filled its cache in the current epoch is megamorphic: a miss
;; there resolves without caching, so a site seeing more types than it holds
;; keeps the types it has rather than allocating a cache per call.
(define jolt-pic-n 4)
;; #(d0 i0 d1 i1 d2 i2 d3 i3 epoch). The empty cache every site starts from: its
;; epoch, -1, never matches jolt-proto-epoch, so the first call misses.
(define jolt-pic-empty
  (let ((v (make-vector (+ (* jolt-pic-n 2) 1) #f)))
    (vector-set! v (* jolt-pic-n 2) -1)
    v))
;; A miss on desc d in cache v: the impl, when v is full and current, else the
;; site's next cache, with d and its impl in slot 0 followed by v's entries when
;; they are of the current epoch. The epoch is read before resolving, so an
;; extension that lands in between leaves the new cache stale rather than holding
;; a pre-extension impl under the new epoch.
(define (jolt-pic-add v d proto method obj)
  (let* ((e jolt-proto-epoch)
         (top (* jolt-pic-n 2))
         (current? (eqv? (vector-ref v top) e)))
    (if (and current? (vector-ref v (fx- top 2)))
        (protocol-resolve proto method obj)
        (let ((f (protocol-resolve proto method obj))
              (nv (make-vector (fx+ top 1) #f)))
          (vector-set! nv 0 d)
          (vector-set! nv 1 f)
          (when current?
            (let loop ((i 2))
              (when (fx< i top)
                (vector-set! nv i (vector-ref v (fx- i 2)))
                (loop (fx+ i 1)))))
          (vector-set! nv top e)
          ;; the vector's contents must be visible before the pointer to it is
          (when jolt-mt? (memory-order-release))
          nv))))

;; devirt-resolve: the impl for a call the inference proved monomorphic. Try the
;; static type tag directly (the fast path that skips receiver-type computation),
;; and fall back to ordinary dispatch when it misses — a record can satisfy a
;; protocol via an Object/host-tag default rather than a direct impl, which
;; find-protocol-method on its own tag wouldn't see. Mirrors jrec-field-at falling
;; back to jolt-get: correct regardless of how precise the inference was.
(define (devirt-resolve type-tag proto-name method-name obj)
  (or (find-protocol-method type-tag proto-name method-name)
      (protocol-resolve proto-name method-name obj)))

;; ---- contagion clone registry -----------------------------------
;; A devirtualized call site over an impl whose body has a :num field beside a
;; proven :double operand resolves a contagion-specialized clone (fl* + the :num
;; operand coerced via exact->inexact) instead of the shared impl body. The clone is
;; emitted once per (impl, record-type) in a whole-program build and registered here,
;; keyed exactly like devirt-resolve's lookup. PIC and the generic protocol registry
;; never see it — a megamorphic site resolves the shared impl through type-registry,
;; so the contagion is gated to monomorphic call sites by construction.
;; register-protocol-method invalidates a key's clone on (re)registration, so a
;; re-extend that replaces the impl makes devirt-resolve-fl fall back to the fresh
;; devirt-resolve. Startup order is sound: the impl registers first (bumping the
;; epoch and removing a not-yet-present clone), then the clone's sibling def registers.
(define clone-registry (make-hashtable string-hash string=?))
(define (register-clone type-tag proto method fn)
  (jolt-with-mutex rec-tbl-mu
    (let* ((ti (or (hashtable-ref clone-registry type-tag #f)
                   (let ((h (make-hashtable string-hash string=?))) (hashtable-set! clone-registry type-tag h) h)))
           (pi (or (hashtable-ref ti proto #f)
                   (let ((h (make-hashtable string-hash string=?))) (hashtable-set! ti proto h) h))))
      (hashtable-set! pi method fn)
      jolt-nil)))
;; the back end emits this alongside a register-inline-method call, passing the bare
;; type-name (the call's first arg); the runtime tags it via the current ns exactly
;; as register-inline-method does, so the clone and the impl land under the same tag
;; the devirt site's full :devirt-type names. No ns bookkeeping in the back end.
(define (register-clone* type-name proto method fn)
  (register-clone (string-append (chez-current-ns) "." type-name) proto method fn))
(define (find-clone type-tag proto method)
  (let ((ti (hashtable-ref clone-registry type-tag #f)))
    (and ti (let ((pi (hashtable-ref ti proto #f))) (and pi (hashtable-ref pi method #f))))))
(define (remove-clone! type-tag proto method)
  (jolt-with-mutex rec-tbl-mu
    (let ((ti (hashtable-ref clone-registry type-tag #f)))
      (when ti
        (let ((pi (hashtable-ref ti proto #f)))
          (when pi (hashtable-delete! pi method)))))))
;; a devirt site whose (type/proto/method) has a clone resolves it; otherwise the
;; ordinary devirt-resolve. The non-specialized path is byte-identical to before —
;; the back end emits devirt-resolve-fl only at a site it knows has a clone.
(define (devirt-resolve-fl type-tag proto-name method-name obj)
  (or (find-clone type-tag proto-name method-name)
      (devirt-resolve type-tag proto-name method-name obj)))


;; ---- compare over a declared Comparable ------------------------------------
;; clojure.core/compare calls compareTo on anything that implements Comparable
;; (Util.compare's ((Comparable) o1).compareTo(o2)), and a deftype/defrecord that
;; declares the interface is exactly that. Without this arm the type's own
;; compareTo was reachable as (.compareTo a b) but invisible to compare — so
;; sort, sorted-set and sorted-map-by all raised "cannot be compared to" on
;; values that carry an ordering, and (into (sorted-set) types) — how
;; typedclojure builds every union — could not be evaluated at all.
;;
;; Registered here rather than in converters.ss because it needs the protocol
;; registry, and it goes through find-method-any-protocol so a compareTo declared
;; under any interface the type implements answers, the same lookup
;; record-method-dispatch performs for the direct call.
(define (jrec-comparable-method v)
  (and (jrec? v) (find-method-any-protocol (jrec-rtag v) "compareTo")))
(register-compare-arm!
  (lambda (a b) (and (jrec-comparable-method a) #t))
  (lambda (a b) (jnum->exact (jolt-invoke (jrec-comparable-method a) a b))))
