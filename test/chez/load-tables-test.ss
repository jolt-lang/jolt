;; Side tables every namespace load writes, pinned to the answers their simpler
;; predecessors gave:
;;
;;   - the class graph's name tables (class-hierarchy.ss): a register that drops
;;     a super another row still names takes the row in place, and the tables
;;     then hold exactly what a rebuild from the graph would; one that drops the
;;     last mention of a name still drops them for a rebuild
;;   - the callsite tables' membership (rt.ss jolt-table-add!): a key's list
;;     holds each entry once, newest first, past the short-list scan bound too
;;   - the def-ordinal stamps (rt.ss var-def-ordinals): first writer wins, per
;;     file, and a file's stamps say nothing about another file's
;;   - the names these registries keep (rt.ss jolt-shared-string): one string
;;     per callee, caller, fn literal namespace and def :file, however many
;;     copies the loaded code carries
;;
;;   chez --script test/chez/load-tables-test.ss
(import (chezscheme))
(load "host/chez/rt.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))

;; --- class graph name tables --------------------------------------------------
(define (table->alist t)
  (let-values (((ks vs) (hashtable-entries t)))
    (list-sort (lambda (a b) (string<? (car a) (car b)))
               (map cons (vector->list ks) (vector->list vs)))))
;; the three tables as a rebuild from the graph makes them right now
(define (rebuilt)
  (let ((k jch-known-cache) (j jch-jvm-name-cache) (sf jch-simple->fqn-cache))
    (set! jch-known-cache #f) (set! jch-jvm-name-cache #f)
    (let ((r (list (table->alist (jch-known-table))
                   (table->alist (jch-jvm-name-table))
                   ;; the simple-name rebuild keeps the published winners
                   (jolt-with-mutex jch-cache-mutex
                     (table->alist (jch-rebuild-simple->fqn/locked))))))
      (set! jch-known-cache k) (set! jch-jvm-name-cache j) (set! jch-simple->fqn-cache sf)
      r)))
(define (published)
  (list (table->alist (jch-known-table))
        (table->alist (jch-jvm-name-table))
        (table->alist (jch-simple->fqn-table))))
;; every row's supers counted again from the graph
(define (refs-agree?)
  (let ((t (make-hashtable string-hash string=?)))
    (let-values (((ks vs) (hashtable-entries jvm-class-parents)))
      (vector-for-each
        (lambda (supers) (for-each (lambda (s) (hashtable-update! t s (lambda (n) (+ n 1)) 0)) supers))
        vs))
    (equal? (table->alist t) (table->alist jch-super-refs))))

(jch-register-supers! "lt.graph.Shared" '())
(jch-register-supers! "lt.graph.Other" '("lt.graph.Marker"))
(jch-set-supers! "lt.graph-ns.Rec" '("lt.graph.Marker" "lt.graph.Lonely"))
(published)                             ; build all three
(define known-before jch-known-cache)
(ok "refs: counted at every row write" (refs-agree?))

;; Rec drops Marker, which Other still names: in place
(jch-set-supers! "lt.graph-ns.Rec" '("lt.graph.Lonely" "lt.graph.Shared"))
(ok "drop of a still-named super: the tables are taken in place"
    (eq? jch-known-cache known-before))
(ok "drop of a still-named super: the tables equal a rebuild" (equal? (published) (rebuilt)))
(ok "drop of a still-named super: Marker is still known" (jch-known-exact? "lt.graph.Marker"))
(ok "refs: after an in-place drop" (refs-agree?))

;; Rec drops Lonely, which nothing else names and has no row: rebuilt
(jch-set-supers! "lt.graph-ns.Rec" '("lt.graph.Shared"))
(ok "drop of the last mention: the tables are dropped" (not (eq? jch-known-cache known-before)))
(ok "drop of the last mention: Lonely is gone" (not (jch-known-exact? "lt.graph.Lonely")))
(ok "drop of the last mention: the tables equal a rebuild" (equal? (published) (rebuilt)))
(ok "refs: after a rebuilding drop" (refs-agree?))

;; a super that is a row of its own stays known with no row naming it
(jch-set-supers! "lt.graph-ns.Rec2" '("lt.graph.Shared"))
(published)
(define known-2 jch-known-cache)
(jch-set-supers! "lt.graph-ns.Rec2" '())
(ok "drop of a super that has its own row: in place" (eq? jch-known-cache known-2))
(ok "drop of a super that has its own row: still known" (jch-known-exact? "lt.graph.Shared"))
(ok "drop of a super that has its own row: the tables equal a rebuild" (equal? (published) (rebuilt)))

;; a defrecord after its deftype, the shape that used to rebuild every time. A
;; program's bare deftypes keep IType named, as one does here.
(jch-set-supers! "lt.graph-ns.T" '("clojure.lang.IType"))
(published)
(define known-3 jch-known-cache)
(jch-set-supers! "lt.graph-ns.R" '("clojure.lang.IType"))
(jch-set-supers! "lt.graph-ns.R" '("clojure.lang.IRecord" "clojure.lang.IObj"))
(ok "deftype then defrecord: in place" (eq? jch-known-cache known-3))
(ok "deftype then defrecord: the tables equal a rebuild" (equal? (published) (rebuilt)))
(ok "deftype then defrecord: the record isa IRecord" (jch-isa? "lt.graph-ns.R" "clojure.lang.IRecord"))
(ok "deftype then defrecord: and no longer an IType" (not (jch-isa? "lt.graph-ns.R" "clojure.lang.IType")))
(ok "deftype then defrecord: the JVM spelling resolves" (equal? (jch-registered-name "lt.graph_ns.R") "lt.graph-ns.R"))

;; --- callsite table membership ------------------------------------------------
(define lt-tbl (make-hashtable string-hash string=?))
(define n-entries (* 3 jolt-table-scan-max))
(do ((round 0 (+ round 1))) ((= round 2))
  (do ((i 0 (+ i 1))) ((= i n-entries))
    (jolt-table-add! lt-tbl "lt/f" (cons i "lt/g"))))
(jolt-table-add! lt-tbl "lt/short" "a")
(jolt-table-add! lt-tbl "lt/short" "b")
(jolt-table-add! lt-tbl "lt/short" "a")
(ok "table-add: a short list holds each entry once, newest first"
    (equal? (hashtable-ref lt-tbl "lt/short" #f) '("b" "a")))
(ok "table-add: a long list holds each entry once, newest first"
    (equal? (hashtable-ref lt-tbl "lt/f" #f)
            (let loop ((i 0) (acc '())) (if (= i n-entries) acc (loop (+ i 1) (cons (cons i "lt/g") acc))))))
(jolt-table-add! lt-tbl "lt/f" (cons n-entries "lt/g"))
(ok "table-add: a long list still takes a new entry"
    (equal? (car (hashtable-ref lt-tbl "lt/f" #f)) (cons n-entries "lt/g")))
(jolt-register-callsite! "lt.ns/caller" 3 "lt.ns/callee" #t)
(jolt-register-callsite! "lt.ns/caller" 3 "lt.ns/callee" #t)
(ok "callsite: registered once"
    (equal? (jolt-callsite-callees "lt.ns/caller" (jolt-unit-line 3)) '("lt.ns/callee")))
(ok "callsite: the tail views registered once"
    (and (= 1 (length (jolt-callsite-tail-exits "lt.ns/caller")))
         (= 1 (length (jolt-callsite-tail-entries "lt.ns/callee")))))
;; Two namespaces naming the same callee each carry their own copy of the
;; string (a fasl shares constants only within a top-level form): what the tables
;; keep is one string per name, whichever copy came first.
(define (fresh s) (string-copy s))
(jolt-register-callsite! (fresh "lt.ns/a") 1 (fresh "lt.ns/shared") #f)
(jolt-register-callsite! (fresh "lt.ns/b") 2 (fresh "lt.ns/shared") #t)
(jolt-register-callsite! (fresh "lt.ns/b") 5 (fresh "lt.ns/a") #f)
(let ((a (car (jolt-callsite-callees "lt.ns/a" (jolt-unit-line 1))))
      (b (car (jolt-callsite-callees "lt.ns/b" (jolt-unit-line 2)))))
  (ok "callsite: one string per callee name" (eq? a b))
  (ok "callsite: the fn-callees view shares it"
      (eq? a (car (hashtable-ref jolt-fn-callees-table "lt.ns/a" '(#f)))))
  (ok "callsite: the tail views share it"
      (eq? a (cdar (jolt-callsite-tail-exits "lt.ns/b")))))
(ok "callsite: a caller's name is shared with the same name as a callee"
    (eq? (car (jolt-callsite-callees "lt.ns/b" (jolt-unit-line 5)))
         (let-values (((ks vs) (hashtable-entries jolt-fn-callees-table)))
           (find (lambda (k) (string=? k "lt.ns/a")) (vector->list ks)))))

;; A fn literal's namespace, and a def's :file, the same way: each literal and
;; each def's metadata is a constant of its own top-level form.
(image-register-fn-form! "jfn$lt.share/f$0" #f (fresh "lt.share") '())
(image-register-fn-form! "jfn$lt.share/g$0" #f (fresh "lt.share") '())
(ok "fn-form: one string per namespace"
    (eq? (vector-ref (fn-form-ref "jfn$lt.share/f$0") 1)
         (vector-ref (fn-form-ref "jfn$lt.share/g$0") 1)))
(define kw-file (keyword #f "file"))
(def-var-with-meta! "lt.share" "v1" 1 (jolt-hash-map kw-file (fresh "lt/share.clj")))
(def-var-with-meta! "lt.share" "v2" 2 (jolt-hash-map kw-file (fresh "lt/share.clj") (keyword #f "line") 7))
(define (file-of name) (jolt-get (var-cell-meta (jolt-var "lt.share" name)) kw-file jolt-nil))
(ok "def meta: one :file string per file" (eq? (file-of "v1") (file-of "v2")))
(ok "def meta: the rest of the map is kept"
    (equal? (jolt-get (var-cell-meta (jolt-var "lt.share" "v2")) (keyword #f "line") jolt-nil) 7))

;; --- def-ordinal stamps -------------------------------------------------------
(var-def-ordinal-stamp1! "/lt/a.clj" "lt.a" "x" 4)
(var-def-ordinal-stamp1! "/lt/a.clj" "lt.a" "x" 9)
(var-def-ordinal-stamp1! "/lt/b.clj" "lt.a" "x" 2)
(var-def-ordinal-stamp1! #f "lt.a" "y" 7)
(ok "ordinal: first writer wins"
    (= 4 (parameterize ((rdr-source-file "/lt/a.clj")) (var-def-ordinal "lt.a" "x"))))
(ok "ordinal: per file"
    (= 2 (parameterize ((rdr-source-file "/lt/b.clj")) (var-def-ordinal "lt.a" "x"))))
(ok "ordinal: unstamped in a file reads 0"
    (= 0 (parameterize ((rdr-source-file "/lt/b.clj")) (var-def-ordinal "lt.a" "y"))))
(ok "ordinal: no file stamps apart"
    (= 7 (parameterize ((rdr-source-file #f)) (var-def-ordinal "lt.a" "y"))))
(ok "ordinal: an unknown file reads 0"
    (= 0 (parameterize ((rdr-source-file "/lt/c.clj")) (var-def-ordinal "lt.a" "x"))))

;; --- Phase 1 (#2590): lazy callsite/site-base flush, eval-marker ring, ns-cells-index ---
(parameterize ((jolt-unit-line-base 100))
  (jolt-register-site-base! "lt.sb/f"))
(ok "site-base: lazy flush resolves pair"
    (equal? (jolt-site-resolve-pair (cons "lt.sb/f" (+ jolt-line-rel-flag 10)))
            (cons "lt.sb/f" 110)))
(jolt-register-callsite! "lt.flush/a" 7 "lt.flush/b" #f)
(ok "callsite: fn-callees flushes pending entries"
    (equal? (jolt-callsite-fn-callees "lt.flush/a") '("lt.flush/b")))

;; eval-marker ring wrap-around (> jolt-eval-source-max entries)
(let ((n (+ jolt-eval-source-max 17)))
  (do ((i 0 (+ i 1))) ((= i n))
    (jolt-restore-eval-markers! (string-append "jolt-eval-src-ring-" (number->string i))
                                1
                                (vector (cons 0 (+ 10 i)))))
  (ok "eval-marker ring: newest entry survives wrap-around"
      (equal? (jolt-eval-source-line (string-append "jolt-eval-src-ring-" (number->string (- n 1))) 5)
              (+ 10 (- n 1))))
  (ok "eval-marker ring: evicted oldest entry is dropped"
      (not (jolt-eval-source-entry "jolt-eval-src-ring-0" 5))))

;; two-level ns-cells-index & rebuild-ns-cells-index!
(def-var! "lt.idx" "alpha" 111)
(let ((c1 (jolt-var "lt.idx" "alpha")))
  (ok "ns-cells-index: jolt-var and var-cell-lookup return identical cell"
      (and (eq? c1 (var-cell-lookup "lt.idx" "alpha"))
           (= (var-cell-deref c1) 111)))
  (rebuild-ns-cells-index!)
  (ok "ns-cells-index: survives rebuild-ns-cells-index!"
      (and (eq? c1 (jolt-var "lt.idx" "alpha"))
           (eq? c1 (var-cell-lookup "lt.idx" "alpha")))))

;; lazy var-cell foundation (#2590): non-forcing jolt-var, forcing on deref/lookup/bound?/alter-var-root
(let ((forced-count 0)
      (pending? #t))
  (add-lazy-ns-hooks!
    (lambda (ns) (and pending? (string=? ns "lt.lazy")))
    (lambda (ns)
      (when (and pending? (string=? ns "lt.lazy"))
        (set! pending? #f)
        (set! forced-count (+ forced-count 1))
        (def-var! "lt.lazy" "x" 77)
        (def-var! "lt.lazy" "y" 88))))
  (let ((cx (jolt-var "lt.lazy" "x"))
        (cy (jolt-var "lt.lazy" "y")))
    (ok "lazy var: jolt-var does not force pending lazy ns" (= forced-count 0))
    (ok "lazy var: cell starts marked 'lazy" (eq? (var-cell-dyn-bound? cx) 'lazy))
    (ok "lazy var: var-cell-deref forces once and returns value"
        (and (= (var-cell-deref cx) 77) (= forced-count 1)))
    (ok "lazy var: steady-state clears 'lazy marker" (not (eq? (var-cell-dyn-bound? cx) 'lazy)))
    (ok "lazy var: cell identity preserved across force"
        (and (eq? cx (var-cell-lookup "lt.lazy" "x"))
             (eq? cy (var-cell-lookup "lt.lazy" "y"))
             (= (var-cell-deref cy) 88)
             (= forced-count 1)))))

(printf "load-tables: ~a checks, ~a failures\n" total fails)
(when (> fails 0) (exit 1))
