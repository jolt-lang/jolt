;; The host method registry's two tag relations (host-static.ss): alias and
;; derive. A tag is a representation — its table's procedures read the state
;; vector its constructor builds — and the class it reports is a separate fact
;; the class graph owns. derive lets a layout that extends another inherit its
;; table, and this gate pins what keeps that sound:
;;
;;   - a derivation is checked against the class graph: the child's class must
;;     be a strict descendant of the parent's, and both tags must name a class,
;;     so a layout claim cannot contradict the class claim and two layouts of one
;;     class cannot reach each other's procedures
;;   - the chain cannot cycle, so host-method-ref terminates
;;   - resolution is own table first, then the parents; an alias of a derived tag
;;     inherits the link; reflection's entries list a shadowed member once
;;   - the runtime's own derivations agree with the graph and with each other
;;   - every List shim has a row for each of List's two removes
;;   - a stream's methods run under its lock (stream-lock.ss), one a library adds
;;     included, and it keeps half of a surrogate pair itself
;;   - a java.util collection's kind is the one its class says, and = and equals find
;;     the arm that looks a Map's keys and a Set's members up
;;
;; It also checks the arms the class and print walks narrow by type (class-arms-for
;; and print-arms-for, host-static.ss), and those the seq and count walks keep for a
;; host object's tag (host-arm-finder): each answers from the type alone or is marked
;; live.
;;
;; Loads the full runtime: the real derivations live in java/concurrency.ss.
;;   chez --script test/chez/host-registry-test.ss
(import (chezscheme))
(load "host/chez/rt.ss")

(define total 0) (define fails 0)
(define (ok name pred)
  (set! total (+ total 1))
  (unless pred (set! fails (+ fails 1)) (printf "FAIL: ~a\n" name)))
(define (raises? thunk)
  (call/cc (lambda (k) (with-exception-handler (lambda (e) (k #t)) (lambda () (thunk) #f)))))

;; A small graph of its own: Sub extends Base, one tag each, plus a second
;; layout of Base and a tag with no class row.
(jch-register-supers! "reg.test.Base" '())
(jch-register-supers! "reg.test.Sub" '("reg.test.Base"))
(hashtable-set! jhost-tag->fqn "reg-base" "reg.test.Base")
(hashtable-set! jhost-tag->fqn "reg-base-2" "reg.test.Base")
(hashtable-set! jhost-tag->fqn "reg-sub" "reg.test.Sub")
(define (base-a self) 'base-a)
(define (base-b self) 'base-b)
(define (sub-b self) 'sub-b)
(define (sub-c self) 'sub-c)
(register-host-methods! "reg-base" (list (cons "a" base-a) (cons "b" base-b)))
(register-host-methods! "reg-base-2" (list (cons "a" base-a)))

;; refusals
(ok "derive: parent tag must have a table"
    (raises? (lambda () (derive-host-methods! "reg-sub" "reg-nothing" '()))))
(ok "derive: child tag must name a class"
    (raises? (lambda () (derive-host-methods! "reg-no-class" "reg-base" '()))))
(ok "derive: a class cannot derive from a class it does not extend"
    (raises? (lambda () (derive-host-methods! "reg-sub" "abq" '()))))
(ok "derive: two layouts of one class cannot reach each other"
    (raises? (lambda () (derive-host-methods! "reg-base-2" "reg-base" '()))))
(ok "derive: refused derivations leave no link behind"
    (and (not (host-tag-parent "reg-sub")) (not (host-tag-parent "reg-base-2"))))

;; the accepted derivation, and what resolves through it
(derive-host-methods! "reg-sub" "reg-base" (list (cons "b" sub-b) (cons "c" sub-c)))
(ok "derive: the child names its parent" (equal? (host-tag-parent "reg-sub") "reg-base"))
(ok "resolve: an inherited member" (eq? (host-method-ref "reg-sub" "a") base-a))
(ok "resolve: the child's own member shadows the parent's" (eq? (host-method-ref "reg-sub" "b") sub-b))
(ok "resolve: the child's new member" (eq? (host-method-ref "reg-sub" "c") sub-c))
(ok "resolve: the parent is untouched" (eq? (host-method-ref "reg-base" "b") base-b))
(ok "resolve: a miss is a miss" (not (host-method-ref "reg-sub" "d")))
;; a member registered on the parent AFTER the derivation reaches the child —
;; the property a copied table would not have
(register-host-methods! "reg-base" (list (cons "late" base-a)))
(ok "resolve: a member registered on the parent later reaches the child"
    (eq? (host-method-ref "reg-sub" "late") base-a))
;; entries: own first, a shadowed parent member once (the child's), every name once
(let ((es (host-method-entries "reg-sub")))
  (ok "entries: every name once"
      (= (length es) (length (list-sort string<? (map car es)))))
  (ok "entries: the shadowed member is the child's"
      (eq? (cdr (assoc "b" es)) sub-b))
  (ok "entries: inherited members are listed"
      (and (assoc "a" es) (assoc "late" es) #t))
  (ok "entries: the child's own come first"
      (equal? (list-sort string<? (map car (list-head es 2))) '("b" "c"))))
;; an alias of the derived tag inherits the link
(hashtable-set! jhost-tag->fqn "reg-sub-alias" "reg.test.Sub")
(alias-host-methods! "reg-sub-alias" "reg-sub")
(ok "alias: of a derived tag resolves the parent's members" (eq? (host-method-ref "reg-sub-alias" "a") base-a))
(ok "alias: shares the derived tag's own table" (eq? (host-method-ref "reg-sub-alias" "c") sub-c))

;; the chain cannot cycle, even over a graph a library grafted a cycle onto
(jch-register-supers! "reg.test.Cyc1" '("reg.test.Cyc2"))
(jch-register-supers! "reg.test.Cyc2" '("reg.test.Cyc1"))
(hashtable-set! jhost-tag->fqn "reg-cyc1" "reg.test.Cyc1")
(hashtable-set! jhost-tag->fqn "reg-cyc2" "reg.test.Cyc2")
(register-host-methods! "reg-cyc1" (list (cons "x" base-a)))
(register-host-methods! "reg-cyc2" (list (cons "y" base-b)))
(derive-host-methods! "reg-cyc1" "reg-cyc2" '())
(ok "derive: a cycle is refused" (raises? (lambda () (derive-host-methods! "reg-cyc2" "reg-cyc1" '()))))
(ok "derive: the refused cycle left the earlier link in place"
    (and (equal? (host-tag-parent "reg-cyc1") "reg-cyc2") (not (host-tag-parent "reg-cyc2"))))
(ok "resolve: terminates on the acyclic chain" (eq? (host-method-ref "reg-cyc1" "y") base-b))

;; the runtime's own derivations
(ok "runtime: scheduled-executor derives from executor-service"
    (equal? (host-tag-parent "scheduled-executor") "executor-service"))
(ok "runtime: scheduled-future derives from j-future"
    (equal? (host-tag-parent "scheduled-future") "j-future"))
(ok "runtime: the scheduled pool answers the executor's submit, the same procedure"
    (eq? (host-method-ref "scheduled-executor" "submit") (host-method-ref "executor-service" "submit")))
(ok "runtime: a plain pool has no schedule" (not (host-method-ref "executor-service" "schedule")))
(ok "runtime: the scheduled future answers j-future's get" 
    (eq? (host-method-ref "scheduled-future" "get") (host-method-ref "j-future" "get")))
;; every derivation in the runtime agrees with the class graph — the check derive
;; makes, re-made over the table so a link written any other way is caught too
(let-values (((tags parents) (hashtable-entries host-methods-parent)))
  (vector-for-each
    (lambda (tag parent)
      (let ((c (jhost-fqn tag)) (p (jhost-fqn parent)))
        (ok (format "runtime: ~a's class extends ~a's" tag parent)
            (and c p (not (string=? c p)) (jch-isa? c p)))))
    tags parents))

;; --- the class, print, seq and count walks ------------------------------------
;; class-arms-for and print-arms-for keep, for each type, the arms that claimed the
;; first value of it they were asked about, and host-arm-finder the one that claimed
;; the first host object of a tag. That is right only when an arm answers from what the
;; walk is keyed on, a host object's tag or a record's type. An arm that looks at what
;; the value holds has to be marked live (there is no such mark for seq and count);
;; unmarked, every later value of the type gets the first one's answer, and a test that
;; asks about one passes or fails by what ran before it.
;;
;; So each arm is asked, for every tag and every record type, about values that
;; differ only in what they hold: everything they hold is X, for each X below and
;; for an instance of every record type. The answers must agree, and none may
;; raise, since a predicate that raises has looked inside.
(define (ss-files dir)
  (map (lambda (n) (string-append dir "/" n))
       (filter (lambda (n)
                 (let ((k (string-length n)))
                   (and (fx> k 3) (string=? (substring n (fx- k 3) k) ".ss"))))
               (directory-list dir))))
;; the names of the record types the runtime's files define, and the tags of the
;; host objects they make
(define record-names '())
(define object-tags (make-hashtable string-hash string=?))
(define made-stream-tags '())
(define (scan-datum! d)
  (when (pair? d)
    (when (and (memq (car d) '(make-jhost make-jhost* make-jstream)) (pair? (cdr d)) (string? (cadr d)))
      (hashtable-set! object-tags (cadr d) #t)
      (when (eq? (car d) 'make-jstream) (set! made-stream-tags (cons (cadr d) made-stream-tags))))
    (let loop ((d d))
      (when (pair? d) (scan-datum! (car d)) (loop (cdr d))))))
(for-each
  (lambda (f)
    (let ((p (open-input-file f)))
      (let loop ()
        (let ((d (read p)))
          (unless (eof-object? d)
            (when (and (pair? d) (eq? (car d) 'define-record-type) (pair? (cdr d)))
              (set! record-names (cons (if (pair? (cadr d)) (caadr d) (cadr d)) record-names)))
            (scan-datum! d)
            (loop))))
      (close-port p)))
  (append (ss-files "host/chez") (ss-files "host/chez/java")))
(for-each (lambda (t) (vector-for-each (lambda (k) (when (string? k) (hashtable-set! object-tags k #t)))
                                       (hashtable-keys t)))
          (list jhost-tag->fqn host-methods-tbl))
;; the types of those names that this process has (a tool's file is not loaded)
(define record-types
  (fold-left (lambda (acc n)
               (let ((r (guard (e (#t #f)) (eval (list 'record-type-descriptor n)))))
                 (if (and r (not (memq r acc))) (cons r acc) acc)))
             '() record-names))
(define (field-count rtd)
  (let loop ((r rtd) (n 0))
    (if r (loop (record-type-parent r) (fx+ n (vector-length (record-type-field-names r)))) n)))
(define (record-of rtd x)
  (apply (record-constructor (make-record-constructor-descriptor rtd #f #f))
         (make-list (field-count rtd) x)))
(define contents
  (append (list #f #t 0 1 1.5 "" "x" 'x #\x '() (vector) (list 1) car)
          (map (lambda (r) (record-of r #f)) record-types)))
;; the values of one type: for a tag, state X itself and a state holding X
(define (objects-of tag)
  (define (make state) (if (member tag made-stream-tags) (make-jstream tag state #f) (make-jhost tag state)))
  (append (map make contents)
          (map (lambda (x) (make (make-vector 16 x))) contents)))
(define (records-of rtd) (map (lambda (x) (record-of rtd x)) contents))
(define host-object-rtds (map record-rtd (list (make-jhost "x" #f) (make-jstream "x" #f #f))))
;; The walks are not keyed on a deftype instance, a reify or a procedure, nor the
;; class walk on a host table, nor the seq and count walks on anything but a host
;; object, so there an arm may look inside.
(define (extends? r name)
  (and r (or (eq? (record-type-name r) name) (extends? (record-type-parent r) name))))
(define (unkeyed? r) (or (extends? r 'jrec) (extends? r 'jreify)))
(define (table? r) (extends? r 'htable))
;; values of those that an arm claims for what is in them
(define unkeyed-samples
  (list (var-deref "clojure.core" "identity")
        (jolt-make-proxy-in "reg.test" (jolt-hash-map) jolt-nil "java.util.ArrayList")
        (make-scoll scoll-map-tag #f 0 #f #f #f)
        (make-scoll kw-sorted-set #f 0 #f #f #f)))
;; #t or #f when PRED gives every one of VALUES that answer, else 'reads
(define (verdict pred values)
  (guard (e (#t 'reads))
    (let ((first (and (pred (car values)) #t)))
      (if (for-all (lambda (v) (eq? first (and (pred v) #t))) (cdr values)) first 'reads))))
(define (check-arms walk arms live keyed?) ; keyed?: on values of this record type
  (define types
    (append
      (map (lambda (t) (cons t (objects-of t)))
           (list-sort string<? (vector->list (hashtable-keys object-tags))))
      (map (lambda (r) (cons (record-type-name r) (records-of r)))
           (filter (lambda (r) (and (keyed? r) (not (memq r host-object-rtds)) (not (unkeyed? r)))) record-types))))
  (define others
    (append unkeyed-samples
            (map (lambda (r) (record-of r #f))
                 (filter (lambda (r) (or (unkeyed? r) (table? r) (not (keyed? r)))) record-types))))
  (for-each
    (lambda (arm)
      (let ((pred (car arm)))
        (unless (memq pred live)
          (let ((answers (map (lambda (t) (cons (car t) (verdict pred (cdr t)))) types)))
            (ok (format "~a arm ~s answers from the type alone, or is marked live: it looks into ~s"
                        walk pred (map car (filter (lambda (a) (eq? (cdr a) 'reads)) answers)))
                (for-all (lambda (a) (boolean? (cdr a))) answers))
            (ok (format "~a arm ~s claims a value of some type: it looks for something none of these holds" walk pred)
                (or (exists cdr answers) (exists (lambda (v) (verdict pred (list v))) others)))))))
    arms))
(ok "walks: the scan found the runtime's tags and record types"
    (and (fx> (hashtable-size object-tags) 400) (fx> (length record-types) 100)))
(define (any-type? r) #t)
(define (hosts-only? r) #f)
(check-arms "class" jolt-class-arms class-arm-live-preds (lambda (r) (not (table? r))))
(check-arms "pr-str" jolt-pr-str-arms print-arm-live-preds any-type?)
(check-arms "pr" jolt-pr-readable-arms print-arm-live-preds any-type?)
(check-arms "str" str-render-registry print-arm-live-preds any-type?)
(check-arms "seq" jolt-seq-arms '() hosts-only?)
(check-arms "count" jolt-count-arms '() hosts-only?)
;; and what the two walks keep for a tag is what they would find
(define (arm-of arms x) (let ((a (find (lambda (a) ((car a) x)) arms))) (and a (cdr a))))
(let ((seq-of (host-arm-finder (lambda () jolt-seq-arms)))
      (count-of (host-arm-finder (lambda () jolt-count-arms))))
  (vector-for-each
    (lambda (t)
      (let ((x (make-jhost t (make-vector 16 0))))
        (ok (format "~a: its seq and count arms are found by its tag" t)
            (and (eq? (seq-of x) (arm-of jolt-seq-arms x)) (eq? (count-of x) (arm-of jolt-count-arms x))
                 (eq? (seq-of x) (arm-of jolt-seq-arms x))))))
    (hashtable-keys object-tags))
  (let ((x (make-jhost "reg.test.late" (vector))) (late (lambda (x) jolt-nil)))
    (ok "a tag of no arm has none" (not (or (seq-of x) (count-of x))))
    (register-seq-arm! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "reg.test.late"))) late)
    (ok "an arm registered later is found" (eq? (seq-of x) late))))

;; List.remove is two overloads (host-static.ss host-overload-name). A shim with a
;; row for "remove" alone would take a call the compiler resolved to remove(int) for
;; remove(Object), and answer whether the list holds the index.
(lazy-shims-load-all!)
(define list-tags
  (let-values (((tags tables) (hashtable-entries host-methods-tbl)))
    (filter (lambda (tag) (let ((c (jhost-fqn tag))) (and c (jch-isa? c "java.util.List"))))
            (vector->list tags))))
(ok "runtime: the tables hold the java.util lists"
    (for-all (lambda (tag) (member tag list-tags))
             '("arraylist" "linkedlist" "jx-vector" "jx-stack" "jx-cow-list" "cd-sublist"
               "arrays-aslist" "immutable-list" "jx-unmod-list" "jx-sync-list" "jx-singleton-list")))
(for-each
  (lambda (tag)
    (ok (format "runtime: ~a tells remove(int) from remove(Object)" tag)
        (string=? (host-overload-name (make-jhost tag (vector)) "remove(int)" "remove" 1) "remove(int)")))
  list-tags)

;; --- a stream's lock -----------------------------------------------------------
;; What another thread does while this one is in a stream. No stream takes its lock
;; before the process has started a second thread.
(fork-thread void)
(define (while-held s thunk)
  (let ((answer 'waits))
    (call-with-stream s
      (lambda ()
        (fork-thread (lambda () (set! answer (thunk))))
        (let wait ((n 40))
          (when (and (eq? answer 'waits) (fx> n 0)) (sleep (make-time 'time-duration 5000000 0)) (wait (fx- n 1))))
        answer))))
(define (method-waits? s name . args)
  (eq? 'waits (while-held s (lambda () (apply (host-method-ref (jhost-tag s) name) s args) 'over))))
(define (bytes-in) (make-in-stream (open-bytevector-input-port (bytevector 1 2 3))))
(define (text-in) (make-char-reader (open-string-input-port "abc")))
(define (text-out) (make-char-writer (let-values (((port text) (open-string-output-port))) port)))
(ok "stream: every tag a stream is made with has a guard"
    (for-all (lambda (tag) (hashtable-contains? host-method-guards (hashtable-ref host-methods-tbl tag #f)))
             (remp (lambda (tag) (member tag '("piped-reader" "piped-writer"))) made-stream-tags)))
(ok "stream: a read waits for the call another thread is in" (method-waits? (bytes-in) "read"))
(ok "stream: a write waits for the call another thread is in" (method-waits? (text-out) "write" "x"))
(ok "stream: a close does not" (not (method-waits? (bytes-in) "close")))
(ok "stream: a stream made over another has its lock"
    (let ((in (text-in)))
      (eq? 'waits (while-held in (lambda () (record-method-dispatch (make-reader-adapter in) "read" jolt-nil) 'over)))))
(register-host-methods! "in-stream" (list (cons "regTest" (lambda (self) 'late))))
(ok "stream: a method registered later runs under the lock too"
    (and (eq? ((host-method-ref "in-stream" "regTest") (bytes-in)) 'late) (method-waits? (bytes-in) "regTest")))
(ok "stream: a tag with methods is too late to guard"
    (raises? (lambda () (guard-host-methods! "in-stream" (lambda (name f mask) f)))))
;; half a surrogate pair waits in the stream it was written to, so it costs no other
;; writer anything and goes when the stream does
(let ((w (text-out)))
  (record-method-dispatch w "write" (jolt-list #xD83D))
  (ok "stream: half a surrogate pair waits in its own writer"
      (and (sink-holds-half? w) (fx=? sink-pending-live 0))))

;; What a java.util collection is, equality asks the kind its tag is registered under
;; (jutil-colls.ss), so each kind has to say what the class graph says. And it reads a
;; Map through a get arm and a Set through a contains arm, so each has to have one.
(define (kinds-of-class c)
  (cond ((jch-isa? c "java.util.Map") '(map))
        ((jch-isa? c "java.util.Set") '(set entries))
        ((jch-isa? c "java.util.List") '(ralist list))
        (else '(#f coll entry))))
(define (claimed? arms x) (exists (lambda (arm) (guard (e (#t #f)) ((car arm) x))) arms))
(let-values (((tags classes) (hashtable-entries jhost-tag->fqn)))
  (vector-for-each
    (lambda (tag c)
      (let* ((x (make-jhost tag (make-vector 12 0))) (kind (jutil-any-kind x)))
        (ok (format "runtime: ~a, a ~a, is registered as ~a" tag c kind) (memq kind (kinds-of-class c)))
        (when (eq? kind 'map) (ok (format "runtime: ~a has a get arm" tag) (claimed? jolt-get-arms x)))
        (when (memq kind '(set entries))
          (ok (format "runtime: ~a has a contains arm" tag) (claimed? jolt-contains-arms x)))))
    tags classes))

(printf "host-registry: ~a checks, ~a failures\n" total fails)
(when (> fails 0) (exit 1))
