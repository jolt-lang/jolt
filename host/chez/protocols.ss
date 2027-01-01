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
;; A key naming an INTERFACE that is no protocol (java.util.Map, an imported
;; clojure.lang.ILookup, a definterface's) is that class's full name, the spelling
;; value-host-tags reports it by; java.lang.Object alone goes as Object.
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
;; The JVM interface an impl head's key names: a protocol's "ns/Name" is ns.Name,
;; munged as the JVM spells a generated interface; an interface's key is its name.
(define (proto-iface-name key)
  (let ((i (proto-str-index key #\/)))
    (cond (i (jch-munge-segments
               (string-append (substring key 0 i) "." (substring key (fx+ i 1) (string-length key)))))
          ((string=? key "Object") "java.lang.Object")
          ;; a definterface keeps its name as written
          ((hashtable-ref jch-program-ifaces key #f) key)
          (else (jch-munge-segments key)))))
(define (proto-key-qualified? key) (and (proto-str-index key #\/) #t))
;; The protocol an interface belongs to, by the interface's JVM name: what a type
;; body that spells a protocol as a class (my_app.core.Shape) means. Filled as
;; each protocol is defined; the interface is a class from then on, whether or
;; not a type ever implements it.
(define proto-iface-keys (make-hashtable string-hash string=?))
(define (register-protocol-iface! key)
  (let ((iface (proto-iface-name key)))
    (jolt-with-mutex rec-tbl-mu (hashtable-set! proto-iface-keys iface key))
    (jch-register-program-iface! iface)))
(define (protocol-key-of-iface name)
  (or (hashtable-ref proto-iface-keys name #f)
      (hashtable-ref proto-iface-keys (jch-munge-ns-part name) #f)))
;; Does a protocol key answer an instance?/satisfies? query for CLASS-NAME? A
;; qualified key must match in full — that is what keeps qb.core.Shape from
;; matching a reify of qa.core/Shape. A name with no namespace on either side is
;; matched by last segment: it is one the namespace it was written in maps to no
;; class (ns-class-name), so nothing says whose it is.
(define (proto-class-match? key qname)
  (let ((ki (proto-iface-name key))
        (qi (proto-iface-name qname)))
    (or (string=? ki qi)
        (and (or (not (dotted-name? ki)) (not (dotted-name? qi)))
             (string=? (jch-last-segment ki) (jch-last-segment qi))))))

;; ---- what a class name means in a namespace ----------------------------------
;; The JVM reads a class name in code from the mapping of the namespace it is
;; written in: an import, or a type or interface the namespace defines
;; (Compiler.maybeResolveIn). Two namespaces that each define a Rec hold two
;; classes, and which was loaded last says nothing of what a third means by Rec.
;; jolt keeps a namespace's class mappings as vars holding the class, and this is
;; where they are read, by every place that takes a class NAME from source:
;; constructors, statics and array symbols (host-contract.ss
;; hc-deftype-ctor-class), hints, the heads of type bodies and extend forms
;; (records-dispatch.ss class-tag-of), resolve.
;;
;; The registered name of a Class, or #f for any other value.
(define (class-value-name v) (and (jclass? v) (jclass-name v)))
;; The var NS maps NAME to, its own or one it refers, or #f.
(define (ns-mapped-var ns name)
  (let* ((own (var-cell-lookup ns name))
         (cell (if (and own (var-cell-defined? own))
                   own
                   (let ((r (chez-resolve-refer ns name)))
                     (and r (var-cell-lookup (car r) (cdr r)))))))
    (and cell (var-cell-defined? cell) cell)))
;; The class the var NAME of namespace NS holds, NS's own or one it refers. The
;; class vars clojure.core has for the host's classes are the class model and no
;; mapping of any namespace, and its own types are its alone, so a name found only
;; there is one NS does not map.
(define (ns-name-class ns name)
  (let* ((cell (ns-mapped-var ns name))
         (c (and cell (class-value-name (var-cell-root cell)))))
    (and c
         (or (not (string=? (var-cell-ns cell) "clojure.core"))
             (and (string=? ns "clojure.core") (jch-program-class? c)))
         c)))
;; ...and the class NAME is mapped to: only under the class's own name, since a
;; var that holds a class under another ((def Text String)) is a value, and
;; (. Text getName) calls a method of it.
(define (ns-class-name ns name)
  (let ((c (ns-name-class ns name)))
    (and c (or (string=? name c) (string=? name (jch-import-name c))) c)))
;; Does NS map NAME to a var that is no class mapping? Then NAME is that var's
;; value, whatever a class of the host's or a type of another namespace is called.
(define (ns-value-name? ns name)
  (let ((cell (ns-mapped-var ns name)))
    (and cell
         (not (string=? (var-cell-ns cell) "clojure.core"))
         (not (ns-class-name ns name)))))
;; The deftype NM names in full: its tag (my-ns.t.R), or the JVM's spelling of it
;; (my_ns.t.R), which is what a library computes from (namespace-munge *ns*) and
;; how typedclojure's subtype table spells every type-rep class. #f for any other
;; name.
;;
;; Only a name with an underscore can be such a spelling: munging turns dashes
;; into underscores, and jch-registered-name answers a name other than NM only
;; from the JVM-name table, whose keys all differ from their registered name by
;; that munge. Testing for the underscore first returns the same #f for every
;; other name without the lookup.
(define (jch-string-has-underscore? s)
  (let loop ((i (fx- (string-length s) 1)))
    (and (fx>=? i 0)
         (or (char=? (string-ref s i) #\_) (loop (fx- i 1))))))
(define (deftype-tag-of-name nm)
  (if (hashtable-ref chez-deftype-tag-set nm #f)
      nm
      (and (jch-string-has-underscore? nm)
           (let ((c (jch-registered-name nm)))
             (and c (hashtable-ref chez-deftype-tag-set c #f) c)))))

;; ---- protocol registry ------------------------------------------------------
;; type-tag -> (proto-key -> (method-name -> fn)) — the source of truth for the
;; open world (extend-type/extend-protocol at any time, incl. mode A REPL).
;; file-impls! also mirrors the impl into the type's jrdesc ptable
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
(define (type-method-names type-tag)
  (let ((mi (hashtable-ref type-method-index type-tag #f)))
    (if mi (vector->list (jolt-with-mutex rec-tbl-mu (hashtable-keys mi))) '())))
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
    (hashtable-set! chez-redefined-type-tbl tag #t)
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
    (registry-changed!/locked))
  ;; ...and the interfaces the old class has: the row of TAG is the new one's
  (jch-set-supers! (jrdesc-rtag old-desc) (jch-direct-supers tag))
  ;; the inference maps (records.ss chez-record-shapes-map, the protocol-methods
  ;; map) are built from these registries: dropping a type changes them.
  (chez-infer-registry-bump!))

(define (prune-type-registry! keep?)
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
    (hashtable-keys type-class-memo))
  ;; a registry change like any other to the caches keyed on the epoch (the
  ;; PICs, satisfies?'s memo): a tag a later definition reuses must not find a
  ;; pruned type's answer
  (jolt-with-mutex rec-tbl-mu (registry-changed!/locked))
  ;; ...and to the inference maps, as retire-type-desc! is.
  (chez-infer-registry-bump!))
;; Global protocol epoch, one more for every change to the tables above. What
;; dispatch keeps -- the per-site inline caches the back end emits, the memos
;; below, a type's derived answers -- is stamped with the epoch it was found in, and
;; a stamp that is not the current one is no answer.
(define jolt-proto-epoch 0)
;; The bump is the last step of a change, under rec-tbl-mu, and registry-epoch the
;; first of a reader that keeps what it finds (class-hierarchy.ss epoch-bump-fence).
(define (registry-changed!/locked)
  (epoch-bump-fence)
  (set! jolt-proto-epoch (fx+ jolt-proto-epoch 1)))
(define-syntax registry-epoch
  (syntax-rules () ((_) (let ((e jolt-proto-epoch)) (epoch-read-fence) e))))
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
(define (pm-key-name proto method) (string-append proto (string (integer->char 0)) method))
(define (intern-pm-key-by-name proto method)
  (let* ((s (pm-key-name proto method))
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
;; epoch because only file-impls! writes one, for this descriptor,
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
;; An impl a type's own body gives (deftype, defrecord).
(define (register-protocol-method type-tag proto method impl)
  (file-impls! type-tag proto (list (cons method impl)) #f #f))
;; File IMPLS, (method . impl) pairs, as what the type TYPE-TAG has for PROTO: the
;; impls of its own body, or with EXTEND? an extend form's. An extend form's are
;; the type's whole impl map for the protocol where WHOLE?, and the methods an
;; earlier one gave go; otherwise they join what is there.
;;
;; Only a class's own impls go in the by-method index. On the JVM extend adds no
;; method to the class, so (.toString x), (count x) and every other question asked by
;; method name alone still get the class's own answer. A type that declares PROTO
;; itself keeps the methods an extension gives it its class's own, beside those of
;; its body, and a host interface named where a protocol belongs has only the
;; by-method index to be found through; the JVM refuses to extend either.
;;
;; Everything dispatch reads changes in one critical section, the epoch last: two
;; threads extending one type would each build an inner table of their own and lose
;; the other's impls, and a call between the parts would keep an old impl as current.
(define (file-impls! type-tag proto impls extend? whole?)
  (for-each (lambda (p) (protocol-impl-hook proto (car p) (cdr p))) impls)
  (let ((fns (map (lambda (p) (protocol-impl-procedure proto (car p) (cdr p))) impls))
        ;; interned outside the lock, which it takes
        (ids (map (lambda (p) (intern-pm-key proto (car p))) impls)))
    (for-each (lambda (f) (note-reduce-impl! type-tag proto f)) fns)
    (jolt-with-mutex rec-tbl-mu
      (let* ((ti (or (hashtable-ref type-registry type-tag #f)
                     (let ((h (make-hashtable string-hash string=?))) (hashtable-set! type-registry type-tag h) h)))
             (old (hashtable-ref ti proto #f))
             (own? (or (not extend?) (not (proto-key-qualified? proto))
                       (and old (hashtable-ref old inline-mark #f) #t)))
             (gone (if (and whole? old (not own?)) (impl-table-methods old) '()))
             (pi (if (and old (null? gone)) old (make-hashtable string-hash string=?))))
        (for-each (lambda (p f) (hashtable-set! pi (car p) f)) impls fns)
        (when extend? (hashtable-set! pi extend-mark #t))
        (unless (eq? pi old) (hashtable-set! ti proto pi))
        (forget-impls!/locked type-tag proto gone)
        (for-each (lambda (p f)
                    (if (and own? (not (jolt-nil? (cdr p))))
                        (tmi-add! type-tag proto (car p) f)
                        (tmi-drop! type-tag proto (list (car p)))))
                  impls fns)
        ;; a record type's dispatch vector (a host class has no descriptor)
        (let ((desc (hashtable-ref chez-tag-desc type-tag #f)))
          (when desc (jrdesc-ptable-write!/locked desc (map cons ids fns))))
        ;; a devirt clone captured the body of the impl this one replaces
        (drop-clones!/locked type-tag proto (map car impls))
        (registry-changed!/locked)))
    ;; the protocol-methods map the passes read is built from this registry, so
    ;; the inference-registry cache has to rebuild.
    (chez-infer-registry-bump!)))
(define (known-pm-key proto method) (hashtable-ref proto-method-keys (pm-key-name proto method) #f))
;; The impls the type TYPE-TAG had for METHODS of PROTO are gone: what is derived from
;; the registry forgets them.
(define (forget-impls!/locked type-tag proto methods)
  (when (pair? methods)
    (tmi-drop! type-tag proto methods)
    (let ((desc (hashtable-ref chez-tag-desc type-tag #f)))
      (when desc
        (jrdesc-ptable-write!/locked desc (map (lambda (m) (cons (known-pm-key proto m) #f)) methods))))
    (drop-clones!/locked type-tag proto methods)))
;; Set the slots of DESC's dispatch vector SLOTS gives, (id . impl or #f), in a new
;; vector.
(define (jrdesc-ptable-write!/locked desc slots)
  (let* ((old (or (jrdesc-ptable desc) '#()))
         (new (make-vector (fold-left (lambda (n s) (fxmax n (fx+ (car s) 1))) (vector-length old) slots) #f)))
    (let loop ((i 0))
      (when (fx<? i (vector-length old))
        (vector-set! new i (vector-ref old i))
        (loop (fx+ i 1))))
    (for-each (lambda (s) (vector-set! new (car s) (cdr s))) slots)
    (when jolt-mt? (memory-order-release))
    (jrdesc-ptable-set! desc new)))
;; What the type TYPE-TAG has for PROTO, or #f: a table method name -> impl, with the
;; marks below.
(define (impl-table type-tag proto)
  (let ((ti (hashtable-ref type-registry type-tag #f)))
    (and ti (hashtable-ref ti proto #f))))
(define (impl-table-methods pi)
  (remp (lambda (k) (or (string=? k extend-mark) (string=? k inline-mark)))
        (vector->list (hashtable-keys pi))))
(define (find-protocol-method type-tag proto method)
  (let ((pi (impl-table type-tag proto))) (and pi (hashtable-ref pi method #f))))
;; The impl of PROTO's METHOD for a value whose classes are TAGS, or #f. The first
;; class that has PROTO at all decides: where its impls leave METHOD out there is
;; none, whatever a superclass or Object has, as in Clojure's find-protocol-impl.
(define (find-tags-method tags proto method)
  (let loop ((ts tags))
    (and (pair? ts)
         (let ((pi (impl-table (car ts) proto)))
           (if pi (hashtable-ref pi method #f) (loop (cdr ts)))))))

;; The key an extension writes into a protocol's impl table to record that the type
;; EXTENDED the protocol rather than declaring it inline: extenders lists these, and
;; what a type's class declares is a question they have no part in.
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
(define (type-satisfies? type-tag proto) (and (impl-table type-tag proto) #t))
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
;; True when a deftype/record/reify instance has the method of this name that a core
;; fn calls (records-coll.ss iface-method), so clojure.core can prefer it over generic
;; collection behavior — e.g. (empty priority-map) must use the type's own empty, not
;; return {}, and (ifn? (reify IFn (invoke [_] …))) is true as on the JVM.
(def-var! "jolt.host" "jrec-method?"
  (lambda (v name) (if (iface-method v name #f) #t #f)))

;; A reify's dispatch tags: each declared protocol/interface as its JVM interface
;; name plus that interface's modeled ancestry, deduped, Object last — so an
;; extend-protocol filed under an interface name (clojure.lang.IReduceInit,
;; java.lang.Iterable, …) reaches a reify declaring it, exactly as instanceof
;; answers on the JVM. The reify's own method table is consulted before these
;; (protocol-resolve), so an inline impl still wins.
;;
;; The class a reify form or a proxy generates leads, so (extend (class r) P …)
;; reaches its instances. IObj, which every reify implements, or a proxy's IProxy is
;; among them, and what the instance a proxy extends is, which a library's class may say
;; more of than the graph. One list per class for as long as the graph stands, kept by the
;; class's name object, so the memos keyed on a tag list hold it. A reify made without a
;; form has no class: its list goes by its protocols (interned, make-reified-delegating).
(define jreify-tags-memo (make-weak-eq-hashtable))
(define (jreify-host-tags obj)
  (let* ((c (reify-class-name obj))
         (key (or c (jreify-protos obj)))
         (e (hashtable-ref jreify-tags-memo key #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((epoch jch-graph-epoch)
               (own (if (and c (jreify-proxy? obj)) "clojure.lang.IProxy" "clojure.lang.IObj"))
               (base (jreify-delegate obj))
               (tags (jch-spell-tags
                       (jch-linearize
                         (append (map proto-iface-name (jreify-protos obj))
                                 (if base (filter dotted-name? (value-host-tags base)) '())
                                 (list own)))))
               (tags (if c (cons c tags) tags)))
          (jolt-with-mutex jch-cache-mutex
            (when (fx= epoch jch-graph-epoch)
              (hashtable-set! jreify-tags-memo key (cons epoch tags))))
          tags))))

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
;; Is TAGS a list the class graph hands out and keeps — jch-tags', jch-tags-plus',
;; a fn class's, a library class's or a reify's cached list for its own head — as opposed
;; to one built for a single call?
;; A per-call list is never the same object twice, so a cache keyed on the
;; object must not store it.
(define (graph-owned-tags? tags)
  (and (pair? tags)
       (let ((head (car tags)))
         (or (eq? tags (jch-tags head))
             (let ((e (hashtable-ref jch-tags-plus-cache head #f)))
               (and e (eq? tags (cdr e))))
             (let ((e (hashtable-ref fn-class-tags-tbl head #f)))
               (and e (eq? tags (cdr e))))
             (let ((e (hashtable-ref lib-class-tags-tbl head #f)))
               (and e (eq? tags (vector-ref e 2))))
             (jolt-with-mutex jch-cache-mutex
               (let ((e (hashtable-ref jreify-tags-memo head #f)))
                 (and e (eq? tags (cdr e)))))))))
;; A fn class's dispatch tags: the class, then AFunction's ancestry. One list per
;; class (rebuilt when the class graph moves), so the memos keyed on the list
;; (resolve-memo, satisfies?'s) hit for every closure of a site. Read unlocked,
;; written under jch-cache-mutex: the jch-tags pattern.
(define fn-class-tags-tbl (make-hashtable string-hash string=?))
(define (fn-class-tags cls)
  (let ((e (hashtable-ref fn-class-tags-tbl cls #f)))
    (if (and e (fx= (car e) jch-graph-epoch))
        (cdr e)
        (let* ((ge (jch-epoch))
               (tags (cons cls (jch-tags "clojure.lang.AFunction"))))
          (jolt-with-mutex jch-cache-mutex
            (hashtable-set! fn-class-tags-tbl cls (cons ge tags)))
          tags))))
;; The dispatch tags of a value a library declared (__register-class!), whose class is CLS
;; and which NAMES also name. The class leads, then what it inherits from, in the class
;; graph's order: a protocol extended both to the class and to an interface of it goes to
;; the class's impl, as on the JVM, in whatever order the names come. One list for as long
;; as the names are equal, so the memos keyed on the list hit. Read unlocked, written
;; under jch-cache-mutex: the jch-tags pattern.
(define lib-class-tags-tbl (make-hashtable string-hash string=?))   ; CLS -> #(epoch NAMES tags)
(define (lib-class-tags cls names)
  (let ((e (hashtable-ref lib-class-tags-tbl cls #f)))
    (if (and e (fx= (vector-ref e 0) jch-graph-epoch)
             (let ((had (vector-ref e 1))) (or (eq? had names) (jolt=2 had names))))
        (vector-ref e 2)
        (let* ((ge jch-graph-epoch)
               (tags (lib-class-tags-of cls (seq->list (jolt-seq names)))))
          (jolt-with-mutex jch-cache-mutex
            (hashtable-set! lib-class-tags-tbl cls (vector ge names tags)))
          tags))))
(define (lib-class-tags-of cls names)
  (define (lacking tags) (remp (lambda (n) (member n tags)) names))
  (if (null? (lacking (jch-tags cls)))
      (jch-tags cls)
      ;; NAMES says more than the graph does: every class in it counts as a super
      (let* ((supers (jch-linearize (append (jch-direct-supers cls) (filter dotted-name? names))))
             (tags (jch-spell-tags
                     (if (string=? cls "java.lang.Object") supers (cons cls (remove-name cls supers)))))
             (bare (lacking tags)))
        (if (null? bare) tags (append (remove-name "Object" tags) bare '("Object"))))))
(define (remove-name name names) (remp (lambda (n) (string=? n name)) names))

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
        ;; a Class: a protocol extended to Class dispatches on one (schema extends
        ;; its Schema protocol to Class, then calls (spec SomeClass)).
        ((jclass? obj)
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
        ;; (Class/forName "[B") for byte[] (data.json, aws-api), "[C" for char[] — and
        ;; what every array is; a typed reference array (String[], int[][]) is also an
        ;; Object[]
        ((jolt-array? obj)
         (let* ((k (jolt-array-kind obj)) (name (na-kind-class-name k)))
           (if (string? k) (jch-tags-plus name '("[Ljava.lang.Object;")) (jch-tags name))))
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
        ;; a reify reports its declared interfaces and their ancestry — see
        ;; jreify-host-tags above.
        ((jreify? obj) (jreify-host-tags obj))
        ;; A type dispatches through its own tag first, then its declared interfaces
        ;; and their modeled ancestry — an extend-protocol filed under
        ;; clojure.lang.IReduceInit reaches a deftype declaring it, as instanceof
        ;; does. A defrecord's row has the record interfaces besides (records-dispatch.ss
        ;; register-record-type!), so a protocol extended to IRecord, Associative or
        ;; Seqable and not to the record's own type dispatches to it: core.logic
        ;; extends IWalkTerm to clojure.lang.IRecord, and walking a record must hit
        ;; that, not the Object default, which would recur forever.
        ;; A redefined type's old instance dispatches through its retired
        ;; registry tag (records.ss jrdesc-rtag) and the ancestry that had.
        ((jrec? obj) (jch-tags (jrec-rtag obj)))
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
;; fn? is (instance? clojure.lang.Fn x) on the JVM, so a deftype or reify that
;; declares the Fn marker answers true too, as instance? already does here
;; (own-type-declares? is records-interop.ss's, loaded later).
(define (jolt-fn? x) (or (procedure? x) (own-type-declares? "clojure.lang.Fn" x)))
(def-var! "clojure.core" "fn?" jolt-fn?)
;; Does the constructor of the program type TAG take N arguments? Its fields, and for
;; a record also its metadata and the map of its other keys after them.
(define (type-ctor-takes? tag n)
  (let* ((d (hashtable-ref chez-tag-desc tag #f)) (nf (if d (jrdesc-nfields d) -1)))
    (or (fx=? n nf)
        (and (fx=? n (fx+ nf 2)) (hashtable-ref chez-record-type-tbl tag #f) #t))))
;; An instance of DESC's type from the first of ARGS, a value for each field, each cast
;; as FLAGS says (chez-field-prim-kind).
(define (jrec-of-args desc flags args)
  (let* ((nf (jrdesc-nfields desc)) (v (make-vector nf jolt-nil)))
    (let loop ((as args) (i 0))
      (if (or (null? as) (fx=? i nf))
          (make-jrec desc v jolt-nil)
          (let ((a (car as)))
            (vector-set! v i (jrec-flag-coerce flags i a))
            (loop (cdr as) (+ i 1)))))))
;; What constructs DESC's type from a value for each field, by the native ctor of its
;; field count (jrec-fixed-ctor). OTHER is applied to a list of any other length.
(define (type-ctor desc flags other)
  (let* ((nf (jrdesc-nfields desc))
         (slow (lambda (args)
                 (if (fx=? (length args) nf) (jrec-of-args desc flags args) (other args))))
         (co (and (exists (lambda (x) x) (vector->list flags))
                  (let ((v (make-vector nf #f)))
                    (do ((i 0 (fx+ i 1))) ((fx=? i (fxmin nf (vector-length flags))) v)
                      (vector-set! v i (vector-ref flags i)))))))
    (case nf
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
                (lambda args (slow args)))))))
;; The JVM ArityException names the factory, "… passed to: ns/->Name", PREFIX its "->"
;; or "map->".
(define (type-factory-arity-error tag prefix args)
  (let ((nm (jch-import-name tag)))
    (jolt-arity-error-name
      (string-append (substring tag 0 (fx- (string-length tag) (string-length nm) 1)) "/" prefix nm)
      (length args))))
;; ->Name of the type whose class is C: it takes the fields and nothing else.
;; Remembered by tag so host-contract.ss hc-type-factory? tells a type's own
;; factory from a later (defn ->Name ..) over it.
(define type-factories-tbl (make-hashtable string-hash string=?))
(define (deftype-factory c)
  (let* ((tag (jclass-name c))
         (f (type-ctor (hashtable-ref chez-tag-desc tag #f) (hashtable-ref chez-record-prim-tbl tag #f)
                       (lambda (args) (type-factory-arity-error tag "->" args)))))
    (jolt-with-mutex rec-tbl-mu (hashtable-set! type-factories-tbl tag f))
    f))
;; make-deftype-class is what the deftype macro calls: the type's class, which its name
;; holds. make-deftype-ctor makes the same type and answers its constructor, which is
;; what the macro called when the name held that: a seed minted then, as stage0 may be,
;; still boots on this runtime.
(define (make-deftype-class . args) (jolt-class-for (apply define-deftype! args)))
(define (make-deftype-ctor . args) (hashtable-ref class-ctors-tbl (apply define-deftype! args) #f))
;; Define the type; its tag.
(define (define-deftype! name-sym field-kws . rest-args)
  (let* ((tag (string-append (chez-current-ns) "." (symbol-t-name name-sym)))
         (kws (seq->list field-kws))
         (field-tags (if (pair? rest-args) (seq->list (car rest-args)) '()))
         ;; the cast each ^double or ^long field gives a value on construction
         ;; (JVM primitive-field parity), so reading it back is that primitive.
         (prim-flags (list->vector (map chez-field-prim-kind field-tags)))
         (desc (make-jrdesc tag kws))
         (nf (length kws))
         ;; what (Name. ...) calls. A record class has a second constructor on the JVM:
         ;; the fields, then __meta and __extmap. (R. f1 .. fn m ext) is what a macro
         ;; building records without the positional factory emits (typed.clojure's
         ;; create-expr expands to `new` with all eight).
         (ctor (type-ctor desc prim-flags
                 (lambda (args)
                   (if (type-ctor-takes? tag (length args))
                       (let* ((r (jrec-of-args desc prim-flags args))
                              (m (list-ref args nf))
                              (ext (list-ref args (+ nf 1)))
                              (r (if (jolt-nil? ext) r (jrec-assoc-entries r ext))))
                         (if (jolt-nil? m) r (jolt-with-meta r m)))
                       (type-factory-arity-error tag "->" args))))))
    ;; index the descriptor so file-impls! can mirror impls
    ;; onto its ptable (protocol-resolve's record fast path). A re-def of
    ;; the same type tag installs a fresh desc here, and the new definition
    ;; starts from nothing. The old descriptor is retired, not invalidated:
    ;; instances built before keep the old class's impls (its dispatch
    ;; vector stays) and stop being instances of the new class -- see
    ;; retire-type-desc!.
    (let ((old-desc (hashtable-ref chez-tag-desc tag #f)))
      (when old-desc (retire-type-desc! tag old-desc)))
    (jolt-with-mutex rec-tbl-mu
      (hashtable-set! chez-tag-desc tag desc))
    ;; index the tag first: from here on the bare name answers this type wherever a
    ;; namespace maps it to nothing (host-static.ss lookup-class).
    (jolt-with-mutex rec-tbl-mu
      (hashtable-set! chez-deftype-tag-set tag #t)
      (hashtable-set! chez-simple-name-tag (symbol-t-name name-sym) tag))
    ;; Under the qualified tag ("ns.Name") alone: a bare (Name. …) in a namespace
    ;; that maps the name is qualified by the analyzer, so a deftype whose simple
    ;; name is a host class's (tools.reader's PushbackReader, java.io's) or another
    ;; namespace's type's keeps apart from it.
    (class-ctor-set! tag ctor)
    ;; graft the type onto the class graph so isa?/supers/ancestors see it. A
    ;; bare deftype is an IType; defrecord (which runs register-record-type!
    ;; right after) replaces the row with the record interface set.
    (jch-set-supers! tag '("clojure.lang.IType"))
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
    tag))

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
  (register-protocol-iface! proto-name)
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
(define (forget-protocol-declarations! proto gen)
  (forget-protocol-tables! proto gen (lambda (pi) (hashtable-ref pi inline-mark #f))))
;; drop?: which of PROTO's impl tables go -- the declared ones on a redefinition,
;; every one on a fresh definition (protocol-fresh-def!)
(define (forget-protocol-tables! proto gen drop?)
  (let ((dropped '()))                  ; ((tag table method ...) ...)
    (jolt-with-mutex rec-tbl-mu
      (vector-for-each
        (lambda (tag)
          (let ((pi (impl-table tag proto)))
            (when (and pi (drop? pi))
              (let ((methods (impl-table-methods pi)))
                (hashtable-delete! (hashtable-ref type-registry tag #f) proto)
                (tmi-drop! tag proto methods)
                (jolt-with-mutex type-class-memo-mu (hashtable-delete! type-class-memo tag))
                (drop-clones!/locked tag proto methods)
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
                                   (else (loop (cdr rs))))))))
            ;; the dropped table stays the impl a call site compiled against
            ;; generation GEN reaches on this class (protocol-direct-impl/site)
            (when (and desc (hashtable-ref table inline-mark #f))
              (save-declared-impls! desc proto gen table))
            (when (and desc (jrdesc-ptable desc))
              (jolt-with-mutex rec-tbl-mu
                (jrdesc-ptable-write!/locked desc (map (lambda (m) (cons (known-pm-key proto m) #f)) methods))))
            ;; the type's class graph row loses the protocol's interface
            (when desc
              (let ((supers (jch-direct-supers tag)))
                (when (member iface supers)
                  (jch-set-supers! tag (let loop ((ss supers) (acc '()))
                                         (cond ((null? ss) (reverse acc))
                                               ((string=? (car ss) iface) (loop (cdr ss) acc))
                                               (else (loop (cdr ss) (cons (car ss) acc)))))))))))
        dropped))
    (forget-reify-protocol! proto gen)
    (jolt-with-mutex rec-tbl-mu (registry-changed!/locked))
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
;; The method NAME taking NARGS arguments, the receiver counted, that the class DESC
;; describes declared of a protocol which was defined again since, or #f. The class still
;; has it, for (.m x) to call.
(define (dropped-method desc name nargs)
  (jolt-with-mutex rec-tbl-mu
    (let loop ((es (hashtable-ref declared-impls-by-gen desc '())))
      (cond ((null? es) #f)
            ((let ((f (hashtable-ref (cdar es) name #f))) (and (proc-accepts? f nargs) f)))
            (else (loop (cdr es)))))))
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
;; The bare names that mean the host's class wherever a namespace maps them to
;; nothing, even when some deftype has the name too: the JDK's and clojure.lang's
;; that code written for jolt extends a protocol to without importing them. The
;; classes every namespace imports are ns.ss's (jolt-default-import-fqn).
(define bare-host-class-names
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (n) (hashtable-set! h n #t))
              '("Ratio" "BigInt" "Keyword" "Symbol" "Named" "Fn" "IFn" "AFn" "Var" "IDeref"
                "PersistentVector" "APersistentVector" "IPersistentVector"
                "PersistentArrayMap" "APersistentMap" "IPersistentMap"
                "PersistentHashSet" "APersistentSet" "IPersistentSet"
                "ASeq" "ISeq" "IPersistentCollection" "Associative" "Sequential"
                "PersistentList" "IPersistentList" "IPersistentStack"
                "Map" "List" "Set" "Collection" "URI" "UUID" "Date" "Timestamp"
                "Pattern" "Matcher" "MatchResult" "ByteBuffer"
                "Instant" "Duration" "Period" "LocalDate" "LocalTime" "LocalDateTime"
                "ZonedDateTime" "OffsetDateTime" "OffsetTime" "ZoneId" "ZoneOffset"
                "Clock" "Year" "YearMonth" "Month" "DayOfWeek"
                "ChronoUnit" "ChronoField" "TemporalAmount" "TemporalUnit" "TemporalField"
                "Reader" "Writer" "StringReader" "PushbackReader" "BufferedReader"
                "FilterReader" "InputStream" "OutputStream"))
    h))
;; The registry tag of the host class TYPE-NAME names, or #f when it names none:
;; the class's full name, which is how its values report it (value-host-tags).
;; Object and nil keep the bare names those lists end in or hold.
;;
;; A dotted name is a class's as it stands, modeled or not: a library's class,
;; declared for its own values through __register-class!, is reported by the string
;; its tags-fn gives. So are an array's ("[[I") and a fn's ("user$f"), dotted or
;; not. A bare name is the host's class of that simple name, unless a deftype has
;; the name and it is none of the names above.
(define (canonical-host-tag type-name)
  (cond
    ((or (string=? type-name "Object") (string=? type-name "java.lang.Object")) "Object")
    ((string=? type-name "nil") type-name)
    ((or (dotted-name? type-name) (jch-array-class-name? type-name) (str-has-dollar? type-name))
     type-name)
    ((jolt-default-import-fqn type-name))
    ((and (hashtable-ref chez-simple-name-tag type-name #f)
          (not (hashtable-ref bare-host-class-names type-name #f)))
     #f)
    (else (let ((fqn (jch-fqn-of-simple type-name)))
            (and (not (string=? fqn type-name)) fqn)))))
;; The registry tag of the class NAME names in namespace NS: the one NS maps it to,
;; else the host's. #f when neither knows it.
(define (class-tag-in ns name)
  (canonical-host-tag
    (or (deftype-tag-of-name name)
        (and (not (dotted-name? name)) (ns-name-class ns name))
        name)))
;; The registry tag of the class an extend form names. The type macros resolve the
;; name as they expand (records-dispatch.ss jolt.host/class-tag-of) and pass the
;; class's own; a bare one is read in the namespace now current. One that nothing
;; maps, which the JVM refuses, is the deftype of that name defined last. Anything
;; else is "Unable to resolve classname", as the JVM raises at load time — never a
;; registration under a tag no value carries, which surfaced as a dispatch miss
;; at the first call instead.
(define (extend-tag type-name)
  (or (class-tag-in (chez-current-ns) type-name)
      (hashtable-ref chez-simple-name-tag type-name #f)
      (throw-jvm 'IllegalArgumentException
                 (string-append "Unable to resolve classname: " type-name))))
;; What an extend form gives the class TYPE-NAME for PROTO-NAME: METHODS is a method
;; name and its impl by turns, all of them, so a method the class was given before and
;; this form leaves out is gone.
(define (register-extension! type-name proto-name . methods)
  (file-impls! (extend-tag type-name) proto-name
               (let loop ((ms methods))
                 (if (null? ms) '() (cons (cons (car ms) (cadr ms)) (loop (cddr ms)))))
               #t #t)
  jolt-nil)
;; What (extend T P nil) does: T has no impls for P any more, and the next class in
;; line answers. An empty map would leave T with none and hide that class's. What a
;; type's own body gives stays.
(define (drop-extension! type-name proto-name)
  (let ((tag (extend-tag type-name)))
    (jolt-with-mutex rec-tbl-mu
      (let ((old (impl-table tag proto-name)))
        (when (extend-impl-table? old)
          (hashtable-delete! (hashtable-ref type-registry tag #f) proto-name)
          (forget-impls!/locked tag proto-name (impl-table-methods old))
          (registry-changed!/locked)))))
  (chez-infer-registry-bump!)
  jolt-nil)
;; One method of an extend form, joined to the class's others: what extend-type
;; expands to in a seed minted before register-extension!, as stage0 may be.
(define (register-method type-name proto-name method-name fn)
  (file-impls! (extend-tag type-name) proto-name (list (cons method-name fn)) #t #f)
  jolt-nil)

;; The registry key of a head in a type's body: a protocol's "<ns>/<Name>", or the
;; interface's registry tag. The type macros pass it as it is; a bare name one
;; could not resolve as it expanded is read in the namespace now current, and is
;; an interface of that namespace's when nothing has it.
(define (impl-head-key name)
  (cond ((proto-key-qualified? name) name)
        ((class-tag-in (chez-current-ns) name))
        (else (string-append (jch-munge-segments (chez-current-ns)) "." name))))
;; The tag of the type a registration names: extend-type's in full, a type's own
;; body its simple name, in the namespace the form runs in.
(define (named-type-tag type-name)
  (if (dotted-name? type-name) type-name (string-append (chez-current-ns) "." type-name)))
;; register-inline-method: a deftype/defrecord inline impl. Registers for dispatch
;; under the ns-qualified record tag but does NOT mark it as an extender.
(define (register-inline-method type-name proto-name method-name fn)
  (register-protocol-method (named-type-tag type-name)
                            (impl-head-key proto-name) method-name fn)
  jolt-nil)
;; record that a deftype/defrecord implements a protocol even when it adds no
;; methods (a MARKER protocol, e.g. core.match's IPseudoPattern) — so
;; instance?/satisfies? on the protocol hold.
(define (register-inline-protocol! type-name proto-name)
  (let ((tag (named-type-tag type-name))
        (key (impl-head-key proto-name)))
    (jolt-with-mutex rec-tbl-mu
      (let ((ti (or (hashtable-ref type-registry tag #f)
                    (let ((h (make-hashtable string-hash string=?))) (hashtable-set! type-registry tag h) h))))
        (unless (hashtable-ref ti key #f)
          (hashtable-set! ti key (make-hashtable string-hash string=?)))
        ;; the type DECLARES this protocol, whatever else marks the same table
        ;; later (see inline-mark): the class carries the interface from here on.
        (hashtable-set! (hashtable-ref ti key #f) inline-mark #t)
        (registry-changed!/locked)))
    ;; the interface joins the type's class ancestry, by its full name, so the type
    ;; inherits the interface's own (IPersistentMap -> Associative ->
    ;; IPersistentCollection)
    (let ((iface (proto-iface-name key)))
      (jch-declare-interface! iface)
      (jch-register-supers! tag (list iface))))
  jolt-nil)

;; ---- a method declared and not defined ---------------------------------------
;; A type that names a protocol or interface in its body has every method of it,
;; and calling one it does not define is an AbstractMethodError; a proxy's raises
;; UnsupportedOperationException with the method's name. jolt files only the methods a
;; type defines, so a call that found none asks here, on its way to the "No matching
;; method" of a class that has no such member.
(define (abstract-method-throw obj method-name)
  (jolt-throw
    (if (jreify-proxy? obj)
        (jolt-host-throwable "java.lang.UnsupportedOperationException" method-name)
        (jolt-host-throwable "java.lang.AbstractMethodError"
          (string-append "Method " (jolt-class-label obj) "/" (class-munge-name method-name) "() is abstract")))))
;; Every class has Object's methods, whatever an interface declares.
(define (object-member? name argc)
  (or (and (fx=? argc 0) (member name '("hashCode" "toString" "getClass" "notify" "notifyAll" "wait")) #t)
      (and (fx=? argc 1) (string=? name "equals"))))
;; A row of the interface tables (java/iface-methods.ss) is " name/count name/count ".
;; Where SUB starts in ROW, at or after I, or #f.
(define (row-index row sub i)
  (let* ((m (string-length sub)) (end (fx- (string-length row) m)))
    (let loop ((i i))
      (and (fx<=? i end)
           (if (let same? ((j 0))
                 (or (fx=? j m)
                     (and (char=? (string-ref row (fx+ i j)) (string-ref sub j)) (same? (fx+ j 1)))))
               i
               (loop (fx+ i 1)))))))
(define (row-has? row name argc)
  (and row (row-index row (string-append " " name "/" (number->string argc) " ") 0) #t))
;; The argument counts ROW has the method NAME at.
(define (row-arities row name)
  (let ((head (string-append " " name "/")))
    (let loop ((i 0))
      (let ((at (row-index row head i)))
        (if at
            (let* ((from (fx+ at (string-length head))) (to (row-index row " " from)))
              (cons (string->number (substring row from to)) (loop to)))
            '())))))
;; The parts of ROW between its SEPs.
(define (row-split row sep)
  (let loop ((i 0))
    (let ((end (row-index row sep i)))
      (if end
          (cons (substring row i end) (loop (fx+ end (string-length sep))))
          (list (substring row i (string-length row)))))))
;; The row's methods, each (name . argument count).
(define (row-methods row)
  (let loop ((i 1) (acc '()))
    (let ((end (and (fx<? i (string-length row)) (row-index row " " i))))
      (if end
          (let ((slash (row-index row "/" i)))
            (loop (fx+ end 1)
                  (cons (cons (substring row i slash) (string->number (substring row (fx+ slash 1) end))) acc)))
          (reverse acc)))))
;; definterface's row in that table, and with the CLASSES of its methods in one of its own:
;; those of their results and parameters in the row's order, "result,param,param result ...",
;; or nil when all are Object.
(define program-iface-rows (make-hashtable string-hash string=?))
(define (declare-iface-methods! iface row classes)
  (jolt-with-mutex rec-tbl-mu
    (hashtable-set! iface-abstract-methods iface row)
    (hashtable-set! program-iface-rows iface (cons row classes))))
;; Does the interface IFACE leave NAME abstract at ARGC arguments (java/iface-methods.ss)?
(define (iface-abstract-method? iface name argc)
  (row-has? (hashtable-ref iface-abstract-methods iface #f) name argc))
;; The jolt protocol of KEY, its var's value, or #f when the var is another's by now.
(define (protocol-of-key key)
  (let* ((i (proto-str-index key #\/))
         (cell (var-cell-lookup (substring key 0 i) (substring key (fx+ i 1) (string-length key))))
         (v (and cell (var-cell-root cell))))
    (and v (jolt-protocol-value? v) v)))
;; The methods of PROTOCOL, if there is one: the entries of its :sigs, each a method's name
;; there and the argument counts it has.
(define (protocol-sigs protocol)
  (if protocol (seq->list (jolt-seq (jolt-get protocol (keyword #f "sigs") jolt-nil))) '()))
(define (sig-name sig) (keyword-t-name (jolt-nth sig 0)))
(define (sig-counts sig)
  (map (lambda (args) (fx- (jolt-count args) 1))
       (seq->list (jolt-seq (jolt-get (jolt-nth sig 1) (keyword #f "arglists") jolt-nil)))))
;; The method of the protocol KEY that NAME calls, as its name there and its counts, or #f.
;; Two spellings of one munged name are one method.
(define (protocol-method key name)
  (let* ((m (class-munge-name name))
         (sig (find (lambda (sig) (string=? m (class-munge-name (sig-name sig)))) (protocol-sigs (protocol-of-key key)))))
    (and sig (cons (sig-name sig) (sig-counts sig)))))
(define object-class-name "java.lang.Object")
(define (object-classes n) (make-list n object-class-name))
;; Every method of the protocol or definterface that KEY files, as its class has them,
;; (name result param ...) with the classes by name; none for any other key. Listing a
;; class's methods asks this of each of its interfaces, so the answer is kept, with what
;; it was read from: a definition of the same name again is another.
(define declared-methods-memo (make-hashtable string-hash string=?))
(define (declared-methods key)
  (let* ((protocol? (proto-key-qualified? key))
         (source (if protocol? (protocol-of-key key) (hashtable-ref program-iface-rows key #f)))
         (kept (and source (jolt-with-mutex rec-tbl-mu (hashtable-ref declared-methods-memo key #f)))))
    (cond ((not source) '())
          ((and kept (eq? (car kept) source)) (cdr kept))
          (else
           (let ((methods (if protocol? (protocol-declared-methods source) (definterface-methods source))))
             (jolt-with-mutex rec-tbl-mu (hashtable-set! declared-methods-memo key (cons source methods)))
             methods)))))
(define (protocol-declared-methods protocol)
  (apply append (map (lambda (sig)
                       (let ((nm (class-munge-name (sig-name sig))))
                         (map (lambda (n) (cons nm (object-classes (fx+ n 1)))) (sig-counts sig))))
                     (protocol-sigs protocol))))
(define (definterface-methods declared)
  (let ((methods (row-methods (car declared))) (classes (cdr declared)))
    (if (jolt-nil? classes)
        (map (lambda (m) (cons (car m) (object-classes (fx+ (cdr m) 1)))) methods)
        (map (lambda (m cs) (cons (car m) (row-split cs ","))) methods (row-split classes " ")))))
;; The same of the class of an interface, by the class's name.
(define (program-iface-methods iface) (declared-methods (or (protocol-key-of-iface iface) iface)))
;; Every method of a protocol is abstract.
(define (protocol-abstract-method? key name argc)
  (let ((m (protocol-method key name))) (and m (memv argc (cdr m)) #t)))
(define (abstract-in-any? keys name argc)
  (and (not (object-member? name argc))
       (exists (lambda (k)
                 (if (proto-key-qualified? k)
                     (protocol-abstract-method? k name argc)
                     (iface-abstract-method? k name argc)))
               keys)))
;; The interfaces a defrecord's class is of beside those it is written with.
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
  (let ((record? (hashtable-ref chez-record-type-tbl tag #f)))
    (and (not (and record? (record-class-method name argc)))
         (abstract-in-any? (if record? (append record-ifaces (tag-declared-ifaces tag)) (tag-declared-ifaces tag))
                           name argc))))
;; Has OBJ's type a method NAME of ARGC arguments that it declares and does not
;; define? Asked once no definition was found.
(define (abstract-method? obj name argc)
  (cond ((jrec? obj) (tag-abstract-method? (jrec-rtag obj) name argc))
        ((jreify? obj)
         (abstract-in-any? (filter (lambda (p) (not (reify-proto-retired? obj p))) (jreify-protos obj))
                           name argc))
        (else #f)))
;; The same question for a core fn that calls one method of one interface (get
;; and ILookup.valAt): only that interface makes the type one it calls, whatever a
;; protocol of the program's names its methods.
(define (declares-iface? obj iface)
  (cond ((jrec? obj)
         (and (not (jrec-record? obj)) (jrec-type-isa? obj iface)))
        ((jreify? obj) (reify-isa? obj iface))
        (else #f)))
(define (declares-protocol? obj key)
  (cond ((jrec? obj)
         (let ((pi (impl-table (jrec-rtag obj) key))) (and pi (hashtable-ref pi inline-mark #f) #t)))
        ((jreify? obj) (and (member key (jreify-protos obj))
                            (not (reify-proto-retired? obj key))))
        (else #f)))

;; ---- a type's body against what its heads declare ----------------------------
;; The class a body makes has the methods of its interfaces and of Object, by name and
;; argument count and whatever head one is written beneath. The reference refuses any
;; other. Here one is refused beneath a protocol or a definterface, where it is a
;; misspelling. Written beneath Object or a host interface alone it is a method of the
;; type's own, which a dot call reaches: libraries written for jolt have such methods.
;; deftype, defrecord and reify ask (type-body-plan heads methods record?) as they expand:
;; HEADS is [[key name ...] ...], each head as protocol-key files it with the methods
;; beneath it, METHODS [[name count ...] ...], what the body gives, counted without `this`.
;; The answer is [error missing extra]:
;;
;;   error    the reference's message for a body that is refused, or nil. A head whose
;;            methods jolt does not know could have any, and with one there no method is
;;            refused
;;   missing  [name count ...] rows: a method given at some of the counts the interfaces
;;            declare, and the counts left out, which the class has, abstract
;;   extra    [key name written] rows: a method that the protocol KEY declares as NAME,
;;            written beneath another head or in another spelling of the munged name
(define object-overridables " clone/0 equals/1 finalize/0 hashCode/0 toString/0 ")
;; Object's final methods, which no class has one of its own of.
(define object-finals " getClass/0 notify/0 notifyAll/0 wait/0 wait/1 wait/2 ")
;; The argument counts KEY has the munged NAME at, as (abstract . defaults), or #f for
;; an interface whose methods jolt does not know.
(define (key-method-counts key name)
  (cond ((string=? key "Object") (cons '() (row-arities object-overridables name)))
        ((proto-key-qualified? key) (list (cond ((protocol-method key name) => cdr) (else '()))))
        ((hashtable-ref iface-abstract-methods key #f)
         => (lambda (row)
              (cons (row-arities row name)
                    (row-arities (hashtable-ref iface-default-methods key " ") name))))
        (else #f)))
;; COUNTS in order, each once: an interface has the methods of those it extends.
(define (distinct-counts counts)
  (let loop ((cs (list-sort < counts)))
    (cond ((or (null? cs) (null? (cdr cs))) cs)
          ((fx=? (car cs) (cadr cs)) (loop (cdr cs)))
          (else (cons (car cs) (loop (cdr cs)))))))
;; Is the method NAME written beneath a protocol or a definterface, among the HEADS?
(define (beneath-program-iface? heads name)
  (exists (lambda (h)
            (and (or (proto-key-qualified? (car h)) (hashtable-ref jch-program-ifaces (car h) #f))
                 (member name (cdr h))))
          heads))
(define (type-body-plan heads methods record?)
  (define (rows v) (map (lambda (r) (seq->list (jolt-seq r))) (seq->list (jolt-seq v))))
  (define (without xs ys) (remp (lambda (x) (memv x ys)) xs))
  (let* ((heads (rows heads))
         (own (if (jolt-truthy? record?) record-ifaces '()))
         (keys (cons "Object" (append own (map car heads)))))
    (let loop ((ms (rows methods)) (missing '()) (extra '()))
      (cond
        ((null? ms) (jolt-vector jolt-nil (apply jolt-vector missing) (apply jolt-vector extra)))
        (else
         (let* ((name (class-munge-name (caar ms)))
                (given (cdar ms))
                (counts (map (lambda (k) (key-method-counts k name)) keys))
                (known (filter values counts))
                (abstract (apply append (map car known)))
                (defaults (apply append (map cdr known)))
                (undeclared (without given (append abstract defaults))))
           (if (and (pair? undeclared)
                    (for-all values counts)
                    (or (beneath-program-iface? heads (caar ms))
                        (exists (lambda (n) (memv n (row-arities object-finals name))) undeclared)))
               (jolt-vector (string-append "Can't define method not in interfaces: " name)
                            (jolt-vector) (jolt-vector))
               (let ((left (without (without (distinct-counts abstract) (append given defaults))
                                    (apply append (map (lambda (k) (car (key-method-counts k name))) own)))))
                 (loop (cdr ms)
                       (if (null? left) missing (cons (apply jolt-vector (caar ms) left) missing))
                       (append (extra-filings heads (caar ms)) extra))))))))))
(define (extra-filings heads written)
  (fold-left (lambda (acc h)
               (let ((m (and (proto-key-qualified? (car h)) (protocol-method (car h) written))))
                 (if (and m (not (member (car m) (cdr h))))
                     (cons (jolt-vector (car h) (car m) written) acc)
                     acc)))
             '() heads))
(def-var! "jolt.host" "type-body-plan" type-body-plan)
;; The methods of those interfaces among KEYS whose definterface hints a class, as
;; [name result param ...] vectors of class names, or nil: most types are of none.
(def-var! "jolt.host" "hinted-interface-methods"
  (lambda (keys)
    (let ((ks (seq->list (jolt-seq keys))))
      (if (exists (lambda (k)
                    (let ((declared (hashtable-ref program-iface-rows k #f)))
                      (and declared (not (jolt-nil? (cdr declared))))))
                  ks)
          (list->cseq (map (lambda (m) (apply jolt-vector m))
                           (apply append (map program-iface-methods ks))))
          jolt-nil))))
;; The name of the class a head's KEY files, when it is a final one, as the program's own
;; types are, or nil. No type has it for a super. An open class a type may name, to be an
;; instance of it (pprint's writers are java.io.Writer), which the reference leaves to proxy.
(def-var! "jolt.host" "final-class-name"
  (lambda (key) (if (jch-final? key) (jch-jvm-spelling key) jolt-nil)))
;; What stands for a method the body leaves out at a count it gives others at.
(def-var! "clojure.core" "__abstract-method" abstract-method-throw)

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
        (let* ((ge jch-graph-epoch)
               (pe (registry-epoch))
               (f (find-tags-method tags proto-name method-name)))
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
;;
;; A type that has the protocol, declared or extended, answers for it alone: its tag
;; is the first of its host tags. A reify's methods answer for the protocols it
;; names; any other finds it by its interfaces, or as an Object, however its methods
;; are named.
(define (protocol-resolve proto-name method-name obj)
  (cond
    ((and (jrec? obj) (find-protocol-method-desc (jrec-desc obj) proto-name method-name)))
    ((jreify? obj)
     (or (if (declares-protocol? obj proto-name)
             (let ((f (reify-method-ref obj method-name)))
               (when (and f (jreify-layout obj))
                 (reify-vtable-set! (jreify-layout obj) (intern-pm-key proto-name method-name) f))
               f)
             (find-tags-method (value-host-tags obj) proto-name method-name))
         (protocol-miss-throw proto-name method-name obj)))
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
                (member type-tag '("Object" "clojure.lang.ASeq" "clojure.lang.LazySeq"
                                   "clojure.lang.PersistentVector")))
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
       (let ((cv (make-vector reduce-kinds #f))
             (kv (make-vector reduce-kinds #f)))
         (when jolt-mt? (memory-order-release))
         (set! coll-reduce-verdicts cv)
         (set! kv-reduce-verdicts kv))))))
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
                 (begin (epoch-read-fence)
                        (reduce-verdict-add! vs k epochs (resolve coll))))))))))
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
;; type DECLARES for the protocol, or #f for a type that declares no such protocol.
;; A method the type leaves out has an impl too, the one that raises, since its
;; class implements the interface: neither the metadata nor an extension is asked.
;; It is also the JVM's interface call: a compiled protocol call on a value whose
;; type declares the protocol never reads the var, so with-redefs or a redef of
;; the protocol fn reaches only extended receivers (Compiler emitProto). The back
;; end's protocol call site (emit-proto-site-call) asks it when the var no longer
;; holds the protocol fn the site compiled against.
(define (protocol-direct-impl proto-name method-name obj)
  (and (declares-protocol? obj proto-name)
       (or (if (jrec? obj)
               (find-protocol-method (jrec-rtag obj) proto-name method-name)
               (reify-method-ref obj method-name))
           (lambda (self . args) (protocol-miss-throw proto-name method-name self)))))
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
;; epoch guard invalidates the whole cache when ANY impl is filed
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
  (let* ((e (registry-epoch))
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

;; What such a site keeps: (epoch . impl), the impl RESOLVE, devirt-resolve or
;; devirt-resolve-fl, finds. The epoch is taken first, as jolt-pic-add takes it, and
;; the pair is whole before the site's cell points to it.
(define (devirt-cell resolve type-tag proto-name method-name obj)
  (let* ((e (registry-epoch)) (c (cons e (resolve type-tag proto-name method-name obj))))
    (when jolt-mt? (memory-order-release))
    c))

;; ---- contagion clone registry -----------------------------------
;; A devirtualized call site over an impl whose body has a :num field beside a
;; proven :double operand resolves a contagion-specialized clone (fl* + the :num
;; operand coerced via exact->inexact) instead of the shared impl body. The clone is
;; emitted once per (impl, record-type) in a whole-program build and registered here,
;; keyed exactly like devirt-resolve's lookup. PIC and the generic protocol registry
;; never see it — a megamorphic site resolves the shared impl through type-registry,
;; so the contagion is gated to monomorphic call sites by construction.
;; An impl filed anew drops its clone with it (file-impls!), so the sites go back to
;; the impl; the back end registers the clone after the impl.
(define clone-registry (make-hashtable string-hash string=?))
(define (register-clone type-tag proto method fn)
  (jolt-with-mutex rec-tbl-mu
    (let* ((ti (or (hashtable-ref clone-registry type-tag #f)
                   (let ((h (make-hashtable string-hash string=?))) (hashtable-set! clone-registry type-tag h) h)))
           (pi (or (hashtable-ref ti proto #f)
                   (let ((h (make-hashtable string-hash string=?))) (hashtable-set! ti proto h) h))))
      (hashtable-set! pi method fn)
      jolt-nil)))
;; the back end emits this alongside a registration, with the type's name as the
;; registration has it, so the clone and the impl land under the same tag, the
;; devirt site's :devirt-type. No ns bookkeeping in the back end.
(define (register-clone* type-name proto method fn)
  (register-clone (named-type-tag type-name) proto method fn))
(define (find-clone type-tag proto method)
  (let ((ti (hashtable-ref clone-registry type-tag #f)))
    (and ti (let ((pi (hashtable-ref ti proto #f))) (and pi (hashtable-ref pi method #f))))))
(define (drop-clones!/locked type-tag proto methods)
  (let* ((ti (hashtable-ref clone-registry type-tag #f)) (pi (and ti (hashtable-ref ti proto #f))))
    (when pi (for-each (lambda (m) (hashtable-delete! pi m)) methods))))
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
;; registry.
(define (jrec-comparable-method v) (and (jrec? v) (jrec-method v "compareTo")))
(register-compare-arm!
  (lambda (a b) (and (jrec-comparable-method a) #t))
  (lambda (a b) (jnum->exact (jolt-invoke (jrec-comparable-method a) a b))))
