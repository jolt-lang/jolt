;; The seq tier on the Chez RT.
;;
;; One lazy-capable node (cseq) models Clojure's list, cons, and lazy seq — all
;; print as (...), all sequential-= to each other AND to vectors. `jolt-seq`
;; coerces any seqable (vector/map/set/string/list/seq/nil) to a cseq or nil.
;; The empty seq is a distinct value (jolt-empty-list) that prints "()" — Clojure
;; (rest [1]) is () not nil, (seq []) is nil. The higher-order fns
;; (map/filter/reduce/into/remove) apply their fn argument through `jolt-invoke`,
;; so a procedure, a keyword, or a collection all work as the fn (IFn dispatch).
;;
;; Loaded by rt.ss after collections.ss. values.ss / collections.ss reach the
;; jolt-sequential? / seq=? / seq-hash hooks defined here as forward refs (nothing
;; is CALLED during load).

;; ============================================================================
;; the seq node + the empty-seq sentinel
;; ============================================================================
;; head : the realized first element. tail : EITHER a realized seq (cseq |
;; jolt-nil) when forced? is #t, OR a 0-arg thunk producing one when forced? is
;; #f. Forcing memoizes (set the tail to the produced seq, flip forced?).
;; kind : WHICH flavor of seq this cell is (one of the sk-* constants below) —
;; the only thing that distinguishes a list from a vector's seq from a map's seq
;; on this host, since one record type backs them all. See the sk-* block.
;; cvec/ci: for a vector-backed seq cell, the backing vector and this cell's
;; element index — so it is a real chunked-seq (chunked-seq? true, chunk-first
;; hands out a 32-element block, chunk-rest is the seq at the next block) and
;; reduce iterates the vector directly with no per-element cells.
;; cvec is #f for every other seq; stored as two fields (not a cons) so a vector
;; seq cell costs no extra allocation. The rest of the seq layer ignores them, so
;; first/rest/count/printing are unchanged.
;; crest: the ChunkedCons case — cvec holds a STANDALONE chunk pvec (<=32 already-
;; realized elements), ci the offset within it, and crest the seq AFTER the whole
;; chunk (the clojure.lang.ChunkedCons _more). This is what map/filter/range emit
;; so their result is itself a chunked-seq (chained chunked transforms each batch
;; by 32, like the JVM). crest is #f for a plain vector-backed seq (whose "rest"
;; is the next 32-block of the SAME cvec) and for every non-chunked cell.
;; ---- the seq FLAVOR tag (sk = seq kind) ---------------------------------------
;; jolt backs Clojure's list, cons, lazy seq, chunked seq AND every collection's
;; seq view with this ONE record, so nothing on the cell said which of them it
;; was, and the class arms had no choice but to answer PersistentList for all of
;; them: (seq [1 2]) reported clojure.lang.PersistentList where the JVM says
;; PersistentVector$ChunkedSeq, and so did a map's seq, a set's, an array's, a
;; string's, a range and an rseq. `kind` is that missing bit.
;;
;; It costs nothing. The tag is a FIXNUM in the field the boolean list? marker
;; used to occupy, so a cell is exactly the size it was — no extra field, no
;; extra allocation on the hottest record in the runtime — and list? became one
;; fixnum compare (cseq-list? below) in place of a boolean field read.
;;
;; This tier stays JVM-free on purpose: the flavor is jolt's own taxonomy, and
;; the kind -> clojure.lang.* name mapping lives in java/host-class.ss next to
;; (class …), where every other JVM name mapping already lives. Adding a flavor
;; is one constant here, one row in that table, and one line in
;; java/class-hierarchy.ss — nothing else in the seq tier looks at kind.
;;
;; The flavor PROPAGATES along the tail, because that is what the JVM does: each
;; of its seq classes returns its own type from next(), so (next (seq "abc")) is
;; a StringSeq and (next (rseq v)) an RSeq. Every builder below therefore passes
;; its own kind down when it builds the following cell.
;;
;; sk-cons is the default, and deliberately so — a generic realized-or-lazy cell
;; with no more specific flavor is exactly clojure.lang.Cons on the JVM, which is
;; what (next (take-while odd? [1 3 5])) and (next (partition 1 [1 2 3])) report
;; there.
;; The three CHUNKED flavors are kept adjacent (2..4) so sk-chunked? is a range
;; test rather than three separate compares — it sits on the map/filter batching
;; path, which asks it once per chunk.
(define sk-cons          0)   ; generic cell: clojure.lang.Cons
(define sk-list          1)   ; a PersistentList node (list literal / (list …) / reverse)
(define sk-chunked-seq   2)   ; a vector's own seq (cvec = whole pvec, crest #f)
(define sk-chunked-cons  3)   ; a standalone chunk + an after-chunk rest (crest set)
(define sk-long-range    4)   ; a bounded (range …) over longs
(define sk-range         5)   ; a bounded (range …) that is not all-longs
(define sk-string-seq    6)   ; the characters of a string
(define sk-rseq          7)   ; a vector's reverse view (rseq)
(define sk-arraymap-seq  8)   ; an array-mode map's entry seq
(define sk-hashmap-seq   9)   ; a hash-mode map's entry seq
(define sk-treemap-seq  10)   ; a sorted map's / sorted set's entry seq
(define sk-key-seq      11)   ; keys of a map, and a set's own seq (RT.keys)
(define sk-val-seq      12)   ; vals of a map
(define sk-iterate      13)   ; (iterate f x) and the unbounded (range)
(define sk-repeat       14)   ; (range start end 0), which repeats start forever
;; An array's seq, one flavor per element type — the JVM has a distinct ArraySeq
;; subclass per primitive (ArraySeq$ArraySeq_int …) and the plain ArraySeq for an
;; object array. A cell of these holds its element: a sort's result (RT.sort is an
;; ArraySeq over a fresh array), and an array seq in an image dumped before
;; sk-array-cells-* below, which are what an array's own seq is made of now.
(define sk-array-seq    15)   ; Object[]
(define sk-array-int    16)
(define sk-array-long   17)
(define sk-array-short  18)
(define sk-array-double 19)
(define sk-array-float  20)
(define sk-array-bool   21)
(define sk-array-byte   22)
(define sk-array-char   23)
(define sk-cycle        24)   ; (cycle coll): clojure.lang.Cycle
;; An array's own seq, whose cells head with the array and read it on first
;; (cseq-first): the same flavors in the same order, each sk-array-* + 10.
(define sk-array-cells-seq    25)
(define sk-array-cells-int    26)
(define sk-array-cells-long   27)
(define sk-array-cells-short  28)
(define sk-array-cells-double 29)
(define sk-array-cells-float  30)
(define sk-array-cells-bool   31)
(define sk-array-cells-byte   32)
(define sk-array-cells-char   33)
;; How many there are — the java layer sizes its kind-indexed tables from this,
;; so adding a flavor above needs no second edit to keep them in step.
(define sk-count        34)

;; The cseq record (head tail kind meta, chez-cseq-v8) and its vector-backed
;; subtype cseqv (+ cvec ci crest) are defined in values.ss with the other collection layouts, ahead of every
;; dispatcher.
;; A cell's tail is ONE published word: the thunk (a procedure or a lazy-src
;; descriptor) or a lazy seq -- (cons x a-lazy-seq), which is the reference's Cons
;; with a LazySeq _more -- until it is forced, #f for a vector-backed cell whose tail follows
;; from its own fields, and whatever the thunk answered after -- a cseq, jolt-nil,
;; or () from a producer whose result is empty (filter's, say; jolt-seq coerces
;; it at every use). Pending is therefore a type test on that word and realized
;; is its complement, so a reader that finds an answer there is done without a
;; lock on any thread: a single aligned word store cannot tear, and every read
;; of what it points to is a dependent load. While a thread runs a pending tail
;; the word is a tail-claim holding it (cell-force-claimed!, below): pending too.
;; Macros, not procedures: this test is on the path of every element of every
;; lazy chain, and a cseq -- the common answer -- is one check.
(define-syntax seq-tail-pending?
  ;; #f first: a vector-backed (chunked) cell's word, on every element of a walk
  (syntax-rules () ((_ t) (let ((st t)) (or (not st) (procedure? st) (lazy-src? st) (jolt-lazyseq? st) (tail-claim? st))))))
(define-syntax seq-tail-realized?
  (syntax-rules () ((_ t) (let ((st t)) (or (cseq? st) (not (seq-tail-pending? st)))))))
(define-syntax cseq-forced?
  (syntax-rules () ((_ s) (seq-tail-realized? (cseq-tail s)))))
;; A running tail's claim: the pending word it replaced, the fiber or thread
;; running it, and this process's token -- a claim that arrives in a state image
;; belongs to a force that is not running, and is put back on the way to claiming.
(define-record-type tail-claim (fields tail owner token) (nongenerative jolt-tail-claim-v1))
;; the tail's position, for the compare-and-swap that claims a cell
;; (cell-force-claimed!, below). Checked at load: a wrong index would corrupt a
;; neighbouring field silently.
(define cseq-tail-index 1)
(let ((c (make-cseq 'h 't 0 jolt-nil)))
  (unless (and (sa-record-cas! c cseq-tail-index 't 'probe)
               (eq? (cseq-tail c) 'probe)
               (not (sa-record-cas! c cseq-tail-index 't 'again))
               (eq? (cseq-head c) 'h) (eqv? (cseq-kind c) 0))
    (error 'seq.ss "cseq-tail-index does not address the tail field")))
;; tail already a seq. The /k variants take the flavor; the bare ones are the
;; generic cell, which is the overwhelming majority of call sites.
(define (cseq-realized head tail) (make-cseq head tail sk-cons jolt-nil))
(define (cseq-lazy head tail-thunk) (make-cseq head tail-thunk sk-cons jolt-nil))
(define (cseq-lazy/k head tail-thunk kind) (make-cseq head tail-thunk kind jolt-nil))
;; A PersistentList node. Onto nil, or onto a cell that knows its count, it is a
;; counted cseqn (PersistentList._count); onto anything else (a lazy tail, a
;; Cons) it stays a plain cell, whose count walks until it reaches a counted one.
(define (cseq-list head tail)
  (cond ((jolt-nil? tail) (make-cseqn head tail sk-list jolt-nil 1))
        ((cseqn? tail) (make-cseqn head tail sk-list jolt-nil (fx+ (cseqn-cnt tail) 1)))
        (else (make-cseq head tail sk-list jolt-nil))))

;; --- a lazy cell's thunk, as DATA ---------------------------------------------
;; A thunk built in Scheme carries its captured values where nothing can read
;; them, which is why a lazy seq clojure.core produced could not be written to a
;; state image at all -- while one a user `lazy-seq` form produced could, its
;; thunk being an ordinary fn literal with a recorded source. Recording the
;; producer and its arguments closes that without forcing anything: the image
;; writes the producer's NAME and the arguments as data, and restore re-applies
;; it, so what comes back is STILL LAZY -- an infinite seq keeps generating and a
;; side effect still has not run.
;;
;; fn is the forcer, always a top-level procedure, so forcing a descriptor is one
;; indirect call: the same shape as invoking the closure it replaces, with no
;; dispatch on a tag added to the hot path. Three argument slots because that
;; covers every producer here; unused ones are #f.
;;
;; Defined in seq.ss rather than beside the lazy cell in lazy-bridge.ss because
;; the producers live here and lazy-bridge loads afterwards.
;; Fields are mutable so the image walk can memoize the record BEFORE walking its
;; arguments -- a self-referential producer ((def fib (lazy-cat [0 1] (map + fib
;; (rest fib))))) reaches its own cell through them.
(define-record-type lazy-src
  (fields (mutable fn) (mutable a) (mutable b))
  (nongenerative jolt-lazy-src-v1))

;; producer name <-> forcer. The dump needs name-of (a procedure cannot travel);
;; the restore needs proc-of. Registered at load, next to each producer.
(define lazy-src-name-tbl (make-eq-hashtable))
(define lazy-src-proc-tbl (make-eq-hashtable))
(define (register-lazy-src! name proc)
  (hashtable-set! lazy-src-name-tbl proc name)
  (hashtable-set! lazy-src-proc-tbl name proc)
  proc)
(define (lazy-src-name-of proc) (hashtable-ref lazy-src-name-tbl proc #f))
(define (lazy-src-proc-of name) (hashtable-ref lazy-src-proc-tbl name #f))
(define (lazy-src-force t) ((lazy-src-fn t) (lazy-src-a t) (lazy-src-b t)))
;; a cseq's unforced tail is either a thunk or a descriptor, same as a lazy
;; cell's. One record predicate on the force path, measured at no cost.
(define (cseq-run-tail t)
  (cond ((lazy-src? t) (lazy-src-force t))
        ((jolt-lazyseq? t) (force-lazyseq t))
        (else (t))))

;; forced tail of a seq whose own tail was not yet realized (jolt-rest)
(define lz-rest
  (register-lazy-src! 'rest (lambda (s _b) (seq-step s))))
(define lz-map-more
  (register-lazy-src! 'map-more
    (lambda (f s) (map-seq f (seq-step s)))))
(define lz-mapN-more
  (register-lazy-src! 'mapN-more
    (lambda (f seqs)
      (map-seq* f (map (lambda (s) (seq-step s)) seqs)))))
(define lz-filter-more
  (register-lazy-src! 'filter-more
    (lambda (pred s) (filter-seq pred (seq-step s) #t))))
(define lz-remove-more
  (register-lazy-src! 'remove-more
    (lambda (pred s) (filter-seq pred (seq-step s) #f))))
(define lz-str-seq
  (register-lazy-src! 'str-seq (lambda (s i) (str->seq s (fx+ i 1)))))
(define lz-range-from
  (register-lazy-src! 'range-from (lambda (n _b) (range-from (+ n 1)))))
(define lz-repeat
  (register-lazy-src! 'repeat
    (lambda (n end+step) (range-repeat n end+step))))
(define lz-iterate
  (register-lazy-src! 'iterate (lambda (f x) (jolt-iterate f (jolt-invoke1 f x)))))
;; (cycle coll): clojure.lang.Cycle — one lazy cell per element, walking the
;; coll's seq and starting over at its end. A cell holds the whole seq and its
;; place in it, so no element is realized ahead of the walk.
(define lz-cycle
  (register-lazy-src! 'cycle
    (lambda (all cur)
      (let ((n (jolt-next cur)))
        (cycle-cells all (if (jolt-nil? n) all n))))))
(define (cycle-cells all cur)
  (cseq-lazy/k (jolt-first cur) (make-lazy-src lz-cycle all cur) sk-cycle))
(define (jolt-cycle coll)
  (let ((s (jolt-seq coll)))
    (if (jolt-nil? s) jolt-empty-list (cycle-cells s s))))
;; (repeat x) / (repeat n x): clojure.lang.Repeat, one lazy cell per element whose
;; tail holds x and how many elements follow it (#f = unbounded), so a drop can
;; skip ahead instead of walking (repeat-skip), as Repeat's IDrop does.
(define lz-repeat-val
  (register-lazy-src! 'repeat-val (lambda (x left) (repeat-cells x left))))
(define (repeat-cells x n)            ; the first N elements (#f = all of them)
  (if (and n (<= n 0))
      jolt-empty-list
      (cseq-lazy/k x (make-lazy-src lz-repeat-val x (and n (- n 1))) sk-repeat)))
(define jolt-repeat
  (case-lambda
    ((x) (repeat-cells x #f))
    ;; Repeat.create takes a long: a nil count throws, 2.7 is 2
    ((n x) (repeat-cells x (jolt-long-cast n)))))
(define lz-map-chunk
  (register-lazy-src! 'map-chunk
    (lambda (f s) (jolt-seq (map-seq f (jolt-seq (na-chunk-rest s)))))))
(define lz-filter-chunk
  (register-lazy-src! 'filter-chunk
    (lambda (pred s) (jolt-seq (filter-seq pred (jolt-seq (na-chunk-rest s)) #t)))))
(define lz-remove-chunk
  (register-lazy-src! 'remove-chunk
    (lambda (pred s) (jolt-seq (filter-seq pred (jolt-seq (na-chunk-rest s)) #f)))))
;; range carries four values through three slots: step and kind share the last.
(define lz-range
  (register-lazy-src! 'range
    (lambda (v rest) (jolt-seq (range-chunked v (car rest) (cadr rest) (caddr rest))))))
(define lz-empty (register-lazy-src! 'empty (lambda (_a _b) jolt-empty-list)))
;; take's walk is a top-level fn, not a named let, so a cell's tail can name it
(define (take-walk n s)
  (cond
    ((or (fx<=? n 0) (jolt-nil? s)) jolt-empty-list)
    ((fx=? n 1) (cseq-lazy (seq-first s) (make-lazy-src lz-empty #f #f)))
    (else (cseq-lazy (seq-first s) (make-lazy-src lz-take-walk (fx- n 1) s)))))
(define lz-take-walk
  (register-lazy-src! 'take-walk (lambda (n s) (take-walk n (seq-step s)))))
;; How many elements a take/drop count steps over. clojure.core counts down with
;; (dec n) while (pos? n), so a positive count is ceil(n) steps whatever its type:
;; (take 1.5 xs) is two elements, (take 1/2 xs) one. Answers a fixnum, or 'all for
;; a count no fixnum reaches (+inf.0, a bigint, 1e30) — the countdown never ends
;; there, so a take takes everything. A Float, a BigDecimal or an AtomicLong counts
;; by its value; a count that is not a number is jolt-need-num's cast failure.
(define (take-drop-count n)
  (cond ((fixnum? n) (if (fx<=? n 0) 0 n))
        ((not (real? n)) (take-drop-count (jolt-need-num (jolt-num-count n))))
        ((not (> n 0)) 0)                       ; zero, negative, NaN
        ((and (flonum? n) (infinite? n)) 'all)
        (else (let ((k (exact (ceiling n)))) (if (fixnum? k) k 'all)))))
(define lz-take
  (register-lazy-src! 'take
    (lambda (n coll)
      (jolt-seq
       (let ((n (take-drop-count n)))
         (cond ((eq? n 'all) (jolt-seq coll))
               ((fx<=? n 0) jolt-empty-list)    ; (take 0 coll) must not seq its source
               (else (take-walk n (jolt-seq coll)))))))))
;; clojure.core/list? — Clojure's (instance? IPersistentList x), which among the
;; seq flavors only PersistentList is.
(define (cseq-list? s) (fx=? (cseq-kind s) sk-list))
;; Which flavors are chunked, i.e. hand out a whole block through chunk-first —
;; stated ONCE, here, because this tier is what drives chunk-first/chunk-rest.
;; host-class.ss grafts clojure.lang.IChunkedSeq onto exactly these flavors'
;; classes, so (chunked-seq? x) and (instance? IChunkedSeq x) are the same question
;; asked twice and cannot drift apart — which is what Clojure means by
;; (defn chunked-seq? [s] (instance? IChunkedSeq s)).
;;
;; Being chunked is a property of the FLAVOR, not of carrying cvec: a sorted coll's
;; seq is vector-backed here because the :seq op materializes the tree, but it is a
;; PersistentTreeMap$Seq and is no more a chunked seq than the JVM's is.
;; The chunked flavors are the contiguous run sk-chunked-seq..sk-range, so
;; this is two fixnum compares. Both range flavors are in it: clojure.lang.Range
;; implements IChunkedSeq on the JVM exactly as LongRange does, so
;; (chunked-seq? (range 0 1.0 0.1)) is true there.
(define (sk-chunked? k)
  (and (fx>=? k sk-chunked-seq) (fx<=? k sk-range)))
;; vector-backed: like a ChunkedCons, its tail follows from (v, i+1), so it
;; carries no thunk either — see cseq-cvec-more.
;; The flavor is passed in rather than assumed from cvec: cvec/ci is a
;; REPRESENTATION (vector-backed, ascending from ci) and more than one flavor uses
;; it — a vector's own seq is a ChunkedSeq, while a sorted map materialized into a
;; pvec is a PersistentTreeMap$Seq that happens to be vector-backed. Keeping the
;; two independent is what lets the class answer stay right while the O(1)
;; count/chunk fast paths keep keying off cvec alone.
(define (cseq-vec head v i kind) (make-cseqv head #f kind jolt-nil v i #f))
;; A ChunkedCons cell over a standalone chunk pvec: head is chunk[i], walking
;; (seq-more) advances within the chunk and then continues into `rest`. `rest` is
;; the already-coerced after-chunk seq (cseq | jolt-nil | a jolt-lazyseq), held in
;; crest for chunk-rest/chunk-next and forced lazily by the tail thunk at the chunk
;; boundary so a chunked map over an infinite chunked source stays productive.
;; NO TAIL THUNK. A cell that carries cvec knows its own tail from its own
;; fields — the next index in the same chunk, or the after-chunk rest at the
;; boundary — and every element of that chunk was already realized when the
;; chunk was built. So the tail is a pure function of the cell, computed on
;; demand by cseq-cvec-more below, and the lazy-seq machinery is skipped
;; entirely: nothing to allocate for the tail, nothing to memoize, nothing for a
;; concurrent reader to observe half-published.
;;
;; This is the granularity Clojure uses. Its chunked map wraps one Object[32] in
;; a single ChunkedCons under a single LazySeq node, and stepping WITHIN the
;; chunk is ChunkedCons.next() -> new ChunkedCons(chunk.dropFirst(), _more), a
;; pure computation. jolt used to allocate a closure per element and then have
;; seq-more publish it back through two mutable-field writes — i.e. it paid
;; lazy-seq memoization per ELEMENT where Clojure pays it per CHUNK, which is
;; why chunking bought nothing here (a chunkable source cost the same 86 ns/elem
;; as an unchunkable one, where the JVM gets 2.9x out of it).
;; A ChunkedCons by default; `kind` lets a producer that chunks say what it really
;; is instead (a bounded range chunks, and is a LongRange).
(define (cseq-chunked chunk i rest)
  (make-cseqv (pvec-nth-d chunk i jolt-nil) #f sk-chunked-cons jolt-nil chunk i rest))
(define (cseq-chunked/k chunk i rest kind)
  (make-cseqv (pvec-nth-d chunk i jolt-nil) #f kind jolt-nil chunk i rest))
;; The tail of a cvec-bearing cell. Two shapes share the field: a ChunkedCons
;; (crest set — cvec is a standalone <=32 chunk, and the after-chunk seq follows)
;; and a vector-backed index seq (crest #f — cvec is the whole backing vector).
;; FORCE? distinguishes Clojure's next() from its more(): at a chunk boundary
;; next() runs chunkedMore().seq() and realizes what follows, while more()
;; returns _more untouched. Getting that wrong makes (rest s) realize the next
;; chunk, which is a laziness regression a value test would never catch.
;; The vector-backed branch builds its next cell INLINE rather than calling
;; vec->seq/k. This is the tail of every (seq a-vector) walk — the hottest step in
;; the file — and the call it replaces was there before the flavor existed, so
;; folding it away pays for the flavor field this function now has to carry.
(define (cseq-cvec-more s force?)
  (let ((v (cseq-cvec s)) (i1 (fx+ (cseq-ci s) 1)) (cr (cseq-crest s)))
    (if cr
        (if (fx<? i1 (pvec-count v))
            (cseq-chunked/k v i1 cr (cseq-kind s))
            (if force? (jolt-seq cr) cr))
        (if (fx>=? i1 (pvec-count v))
            jolt-nil
            (make-cseqv (pvec-nth-in-range v i1) #f (cseq-kind s) jolt-nil v i1 #f)))))
;; An array's own seq (natives-array.ss arr->seq) is a cell of one of the
;; sk-array-cells kinds above, and its head is the ARRAY, not an element: first
;; reads the array at the cell's index (the array's length less the cell's
;; count) every time, as ArraySeq.first() reads array[i]. Holding the element
;; read it when the cell was made, so an aset between (seq a) and (first s) went
;; unseen. The kinds are their own because a cell of sk-array-seq..sk-array-char
;; holds an element: a sort's result, and an array seq in an image dumped before
;; this. The test is two compares on a field the cell already has.
;; natives-array.ss installs the read, and reduce-seq hands the rest of such a seq
;; to array-cells-reduce, a loop over the array with no cells, as ArraySeq.reduce
;; is. Gambit makes no array seqs.
(define array-cells-read (lambda (arr cnt) (error 'seq-first "no array seqs on this host")))
(define array-cells-reduce (lambda (f acc arr cnt) (error 'reduce "no array seqs on this host")))
(define array-cells-some (lambda (pred arr cnt) (error 'some "no array seqs on this host")))
(define (set-array-cells-ops! read reduce some)
  (set! array-cells-read read)
  (set! array-cells-reduce reduce)
  (set! array-cells-some some))
(unless (and (= sk-array-cells-seq 25) (= sk-array-cells-char 33))
  (error 'seq.ss "array-cells-kind?'s kind range is stale"))
(define-syntax array-cells-kind?
  (syntax-rules () ((_ k) (let ((x k)) (and (fx>=? x 25) (fx<=? x 33))))))
(define-syntax cseq-first
  (syntax-rules ()
    ((_ e) (let ((s e))
             (if (array-cells-kind? (cseq-kind s))
                 (array-cells-read (cseq-head s) (cseqn-cnt s))
                 (cseq-head s))))))
(define (seq-first s)
  (if (cseq? s) (cseq-first s) (self-iseq-first s)))
;; --- forcing once, without a mutex per cell -----------------------------------
;; Reading a cell needs no lock (seq-tail-realized?, above). What still needs
;; exclusion is running a tail thunk exactly once when two forcers (threads, or
;; fibers) reach the same unforced cell together, and that is a CLAIM, not a lock:
;; the forcer swaps the cell's lock field from #f to a claim, runs the thunk,
;; publishes the tail, and swaps it back. Two compare-and-swaps and no mutex,
;; so a program with a million lazy cells and a thread allocates nothing for
;; them but the claim pair -- where a mutex per cell made every collection
;; ~120x dearer the moment any thread had been forked, for the rest of the
;; process (a Chez mutex is a finalized object the collector visits: measured,
;; ~20x the cost of a vector its size).
;;
;; A forcer that finds a cell claimed by ANOTHER owner waits for the tail to
;; appear. Not on a mutex, because a mutex can only make a waiter wait if the
;; runner held it across the thunk, and that acquire/release pair is what this
;; design exists to avoid.
;;
;; The owner is the FIBER when the forcer runs on one, and the thread otherwise
;; (the loader's claims are keyed the same way, loader.ss ldr-load-ctx). Fibers
;; multiplex a carrier's thread, so a thread-id claim would read a sibling fiber's
;; claim as this forcer's own and walk into its half-run thunk. Keyed by fiber, a
;; thunk may do what any other code does -- wait on a lock, sleep, take from a
;; channel -- because a claim held across a park is still only its fiber's. That
;; is the JVM's LazySeq, whose sval is a monitor held across whatever the thunk
;; blocks on (jolt-lang/jolt#1142: an ordinary DB call inside (doall (map f xs))
;; on a fiber failed whenever another fiber held the DB's lock). It is also why
;; the claim's release is a jolt-finally-in winder (values.ss): a park is an
;; escape that is not an exit, and must not give the claim up.
;;
;; A waiter waits in the way its context allows:
;;   a thread       spins a little -- a tail thunk is usually a few dozen
;;                  nanoseconds of work -- then sleeps in growing steps up to 1ms;
;;   a fiber        gives its carrier away (locks.ss jolt-fiber-wait-turn!), since
;;                  the runner may be a fiber on the SAME carrier that can only
;;                  run once this one leaves;
;;   a fiber that holds a counted lock cannot leave, so it waits like a thread
;;                  -- which ends if the runner is anywhere but its own carrier.
;;                  On its own carrier the runner can never run again, and that
;;                  is raised rather than hung.
;; A thunk that reaches its OWN cell -- the claim is this owner's -- runs it
;; again, which is the reference's reentrant monitor: an infinite recursion
;; there, not a wait on itself. A thunk that raises leaves the tail pending and
;; the claim released; the next forcer runs it again, as before.
;;
;; The claim is (token . owner), with a token unique to THIS process: a cell
;; that arrives from a state image carries whatever its lock field held when it
;; was written -- a mutex, from a runtime that kept one per cell, or a claim of
;; the process that was mid-force -- and neither is live. Anything in the field
;; that is not this process's claim is stale and is cleared on the way to
;; claiming.
;;
;; (force-claimed! cell get-lock L get-tail body): body re-reads the cell and
;; either delivers its published tail or, holding the claim, runs the thunk and
;; publishes. L is the lock field's index (sa-record-cas!).
;; force-walking marks a lazy seq whose own thunk has run while its walk is
;; still going (lazy-bridge.ss lazyseq-realize!): pending to everyone but the
;; walker, who reaches it only by reentry, so another forcer waits on the claim.
(define force-walking (list 'lazyseq-walking))
(define (force-pending? t) (or (procedure? t) (lazy-src? t) (jolt-lazyseq? t) (tail-claim? t) (eq? t force-walking)))
(define force-claim-token (list 'forcing))
(define (force-owner) (or (jolt-current-fiber) (get-thread-id)))
(define (force-claimed! cell get-lock L get-tail body)
  (let ((me (force-owner)))
    (let retry ((spins 0))
      (let ((c (get-lock cell)))
        (cond
          ((not (force-pending? (get-tail cell))) (body))
          ((not c)
           ;; Masked from before the claim until the wind holds it, and from the
           ;; body's return until it is released (jolt-wind*, locks.ss): an
           ;; interrupt's escape in either gap left the claim held, and every
           ;; other forcer of the cell waited on it for good.
           (let ((claim (cons force-claim-token me)) (lv (jolt-locks-held)))
             (jolt-locks-enter!)
             ;; the claim is a fresh pair: release its stores before the CAS
             ;; publishes it, or a reader can see the pointer before the token
             ;; and take a live claim for a stale one
             (memory-order-release)
             (if (sa-record-cas! cell L #f claim)
                 ;; A compare-and-swap orders nothing but its own word: the acquire
                 ;; makes every store the previous holder released visible to this
                 ;; owner's re-read of the tail, and the release orders the
                 ;; published tail before the claim clears -- without them the
                 ;; cleared claim can be seen ahead of the tail, a second forcer
                 ;; claims a cell that only looks pending, and its thunk runs twice.
                 (begin
                   (memory-order-acquire)
                   (dynamic-wind
                     jolt-finally-in
                     (jolt-masked-body body)
                     (jolt-masked-after lv (memory-order-release) (sa-record-cas! cell L claim #f))))
                 (begin (jolt-locks-exit!) (retry spins)))))
          ((and (pair? c) (eq? (car c) force-claim-token))
           (if (eqv? (cdr c) me)
               (body)                                   ; this owner's own claim: recursion
               (begin (force-wait! spins (cdr c)) (retry (fx+ spins 1)))))
          (else (sa-record-cas! cell L c #f) (retry spins)))))))
;; One round of waiting on a cell OWNER is running.
(define (force-wait! spins owner)
  (unless (jolt-fiber-wait-turn! spins)
    (when (and (jolt-fiber? owner) (jolt-current-fiber)
               (eq? (jolt-fiber-carrier owner) (jolt-fiber-carrier (jolt-current-fiber))))
      (jolt-locks-assert-none! 'force-claimed!))
    (force-sleep! spins)))
;; the thread's wait: spin for the first hundred looks, then sleep 1us doubling to 1ms
(define (force-sleep! spins)
  (when (fx>? spins 100)
    (let ((k (fx- spins 100)))
      (sleep (make-time 'time-duration (fxmin 1000000 (fxsll 1000 (fxmin k 10))) 0)))))
;; Publish a forced tail on the multi-threaded path: the seq's own fields must be
;; visible before the word that points to it is, on a weakly ordered machine
;; (ARM64). The mirror flag follows the word.
(define (cseq-publish-tail! s r)
  (memory-order-release)
  (cseq-tail-set! s r))

(define (seq-more s)                  ; force the tail; returns a seq (cseq | jolt-nil)
  ;; Kept this small on purpose: Chez inlines it into every walk (fold-rest-seq,
  ;; jolt-next, the reduce loops), and it stops being inlined the moment the whole
  ;; pending test is spelled out here -- adding one type to that test made apply
  ;; over a range 1.10x slower. A realized cell, the answer on every step but the
  ;; first, is the one check; the rest is out of line. A self ISeq deftype/reify
  ;; advances through its own next/more (records-coll.ss, resolved at call time).
  (if (cseq? s)
      (let ((t (cseq-tail s)))
        (if (cseq? t) t (seq-more-other s t)))
      (self-iseq-next s)))
(define (seq-more-other s t)
  (if (seq-tail-pending? t) (seq-more-force s t) t))
;; Advance one seq step for the internal walks: the tail as a seq/nil, without
;; re-asking a self ISeq deftype/reify for its seq (it is already an ISeq; RT.seq
;; would call its seq method again, as #2385/#2392 showed).
(define (seq-step s)
  (let ((m (seq-more s)))
    (cond ((cseq? m) m)
          ((jolt-nil? m) m)
          ((self-iseq? m) m)
          (else (jolt-seq m)))))
;; The tail is a thunk, a descriptor, or #f. A cvec cell (#f) has no thunk: its
;; tail follows from its own fields, so it is COMPUTED rather than run, and needs
;; no exclusion -- two threads racing here build two equal cells and the later
;; store wins, which is what the reference does on EVERY step. It is still
;; memoized, which is where this beats the reference implementation -- Clojure's
;; ChunkedCons.next() rebuilds a ChunkedCons + an ArrayChunk on every traversal,
;; so re-walking a retained seq costs it the same as the first walk. Dropping the
;; closure without dropping the memo gets the first walk's saving AND keeps
;; re-walks cheap: measured over 100k, first walk 80 -> 58 ns/elem, re-walk
;; unchanged at ~23 (going memo-free the way Clojure does took re-walks to ~42).
(define (seq-more-force s t)
  (cond
    ;; a lazy seq as the tail stays the tail: it memoizes its own answer, and the
    ;; reference's Cons keeps its LazySeq _more after realizing it, so (rest s)
    ;; is that same, now realized, lazy seq
    ((jolt-lazyseq? t) (force-lazyseq t))
    ((tail-claim? t) (cell-force-claimed! s))
    ((not jolt-mt?)
     (let ((r (if t (cseq-run-tail t) (cseq-cvec-more s #t))))
       (cseq-tail-set! s r) r))
    ((not t)
     (let ((r (cseq-cvec-more s #t))) (cseq-publish-tail! s r) r))
    (else (cell-force-claimed! s))))
;; Run a cell's pending tail once, among threads: the word itself is the claim. A
;; forcer compare-and-swaps the pending word for a tail-claim carrying it, runs
;; it, and swaps the answer in; a forcer that finds another's claim waits in the
;; way its context allows (force-wait!, as for a lazy seq node); a claim of its
;; own is reentry, which the reference's reentrant monitor runs again; a claim
;; from another process (a state image) is stale and is put back. A tail that
;; escapes -- raises, or a fiber leaves by a continuation that is not a park -- is
;; put back as it was, so the next forcer runs it (jolt-finally-in: a park is not
;; an exit, and keeps the claim). The claim lived in a lock field on every cell;
;; in the word, it costs a cell nothing.
(define (cell-force-claimed! s)
  (let ((me (force-owner)))
    (let retry ((spins 0))
      (let ((w (cseq-tail s)))
        (cond
          ((tail-claim? w)
           (cond ((not (eq? (tail-claim-token w) force-claim-token))
                  (sa-record-cas! s cseq-tail-index w (tail-claim-tail w))
                  (retry spins))
                 ((eqv? (tail-claim-owner w) me) (cseq-run-tail (tail-claim-tail w)))
                 (else (force-wait! spins (tail-claim-owner w)) (retry (fx+ spins 1)))))
          ((not (seq-tail-pending? w)) w)
          ((jolt-lazyseq? w) (force-lazyseq w))
          ((not w) (let ((r (cseq-cvec-more s #t))) (cseq-publish-tail! s r) r))
          (else
           ;; Masked from before the claim until the wind holds it (jolt-wind*,
           ;; locks.ss): an escape between the two left the cell claimed by an
           ;; owner that would never publish. The body publishes before it
           ;; returns, so the far edge needs nothing.
           (let ((claim (make-tail-claim w me force-claim-token)))
             (jolt-locks-enter!)
             ;; a fresh record, published by the CAS: release its fields first
             (memory-order-release)
             (if (sa-record-cas! s cseq-tail-index w claim)
                 (let ((done #f))
                   (memory-order-acquire)
                   (dynamic-wind
                     jolt-finally-in
                     (lambda ()
                       (jolt-locks-exit!)
                       (let ((r (cseq-run-tail w)))
                         (memory-order-release)
                         (sa-record-cas! s cseq-tail-index claim r)
                         (set! done #t)
                         r))
                     (lambda () (unless done (sa-record-cas! s cseq-tail-index claim w)))))
                 (begin (jolt-locks-exit!) (retry spins))))))))))

;; The empty seq (Clojure's empty list ()), distinct from nil; the empty-list-t
;; record (one field, its metadata) is defined in values.ss. A metadata-bearing
;; () -- an `empty`/`pop`/`with-meta` result -- is a fresh instance, so the
;; shared jolt-empty-list never carries any.
(define (fresh-empty-list) (make-empty-list-t jolt-nil))
(define jolt-empty-list (fresh-empty-list))

;; reduced: a box a reducing fn returns to stop reduce early. The
;; reduce machinery below unwraps it; (deref a-reduced) / unreduced also read it.
;; reduced?/reduced are def-var!'d into clojure.core in natives-seq.ss.
(define-record-type jolt-reduced (fields val) (nongenerative jolt-reduced-v1))

;; ============================================================================
;; jolt-seq — coerce a seqable to a non-empty seq, or jolt-nil when empty
;; ============================================================================
;; Built whole, so every cell knows how many follow it: a counted cseqn chain,
;; at no cost in size (values.ss).
(define (list->cseq xs)               ; Scheme list -> realized cseq chain (jolt-nil if empty)
  (list->cseq/k xs sk-cons))
;; …with every cell of the chain carrying one flavor. A collection's seq view is
;; the same class all the way down on the JVM ((next (keys m)) is another KeySeq),
;; so the kind goes on the whole chain and not just its head.
;; Recursion spares a short list the reversed copy; past list->cseq-depth the
;; copy is made, or a flat list of a few million elements would be a stack that
;; deep and pass the limit (rt.ss jolt-install-stack-limit!).
(define list->cseq-depth 1000)
(define (list->cseq/k xs kind)
  (define (cell x t)
    (make-cseqn x t kind jolt-nil (if (jolt-nil? t) 1 (fx+ (cseqn-cnt t) 1))))
  (let rec ((xs xs) (room list->cseq-depth))
    (cond ((null? xs) jolt-nil)
          ((fx=? room 0)
           (let loop ((r (reverse xs)) (t jolt-nil))
             (if (null? r) t (loop (cdr r) (cell (car r) t)))))
          (else (let ((t (rec (cdr xs) (fx- room 1)))) (cell (car xs) t))))))

;; ---- variadic rest: passing a LAZY tail through a Chez rest parameter --------
;; A Chez rest parameter must be a proper list, so `apply` would have to realize
;; its trailing seqable to call a variadic fn — and an infinite tail then never
;; terminates. The JVM does not realize: RestFn.applyTo hands the seq straight to
;; the variadic arity. jolt gets the same behaviour by letting jolt-apply pass a
;; ONE-element rest list holding a lazy-rest box, which the arity's rest binding
;; (jolt-rest-seq, emitted by the back end) unwraps back into the seq.
;;
;; Only a jolt-EMITTED variadic arity binds its rest through jolt-rest-seq, so
;; only those may be handed a box: the ~100 hand-written Scheme variadics in the
;; runtime read their rest list directly and would see the box as a value. The
;; back end registers each emitted variadic closure here as it is created, which
;; is what makes the box safe — and gives a runtime variadic that IS lazy in its
;; rest (jolt-concat) one general way to opt in instead of a special case in
;; jolt-apply.
;;
;; The registered value is V, the variadic arity's fixed-parameter count. It is
;; recorded rather than derived from procedure-arity-mask because the mask cannot
;; recover it: (fn ([a] …) ([a b & r] …)) accepts {1,2,3,…}, from which V reads as
;; 1, while the variadic arity's real fixed count is 2 — and calling it with one
;; real argument plus a box would bind b to the box and r to nil.
(define-record-type lazy-rest (fields seq) (nongenerative jolt-lazy-rest-v1))
;; Consulted on variadic closure creation and by jolt-apply, from
;; whatever threads the program runs — and a Chez hashtable is not thread-safe.
;; An unsynchronized write racing a read corrupts the table's internals (a weak
;; table's resize relinks the cells a reader is walking), and the damage shows
;; up later as a SIGSEGV inside the collector or as a hang, never as an error
;; naming this table. Both sides take the lock.
;;
;; The lock is sa-with-spin-lock, a CAS word with interrupts off (hasheq.ss's
;; proc-hasheq-lock pattern), not a mutex: the section is at most two table operations,
;; and a mutex through jolt-with-mutex cost 35 ns of a 45 ns lookup, paid by every
;; apply and every variadic closure made.
(define variadic-fixed-arity-tbl (make-weak-eq-hashtable))
(define variadic-tbl-mu (box #f))
(define-syntax with-variadic-tbl
  (syntax-rules () ((_ e) (sa-with-spin-lock variadic-tbl-mu e))))
;; Every variadic lambda whose closures all bind the same number of fixed parameters is
;; registered by its code object, which they share: one weak key, whatever they capture
;; and however many are made. That is a compiled literal and a lambda of the runtime's
;; own. An apply asks for the code first, so one look also answers for a native that is
;; not registered. Where a target answers no code, the closure is the key.
(define (jolt-register-variadic-literal! v proc)
  (let ((key (or (sa-procedure-code proc) proc)))
    (with-variadic-tbl
      (let ((c (hashtable-ref variadic-fixed-arity-tbl key #f)))
        (unless (eqv? c v)
          (hashtable-set! variadic-fixed-arity-tbl key (if (pair? c) (list v) v))))))
  proc)
;; For a closure whose code is another's with another count, an interpreter's wrapper:
;; it has its own entry, and the code's becomes a pair that says so, of the count of the
;; code's other closures or #f.
(define (jolt-register-variadic! v proc)
  (let ((code (sa-procedure-code proc)))
    (with-variadic-tbl
      (let ((c (and code (hashtable-ref variadic-fixed-arity-tbl code #f))))
        (when (and code (not (pair? c)))
          (hashtable-set! variadic-fixed-arity-tbl code (list c)))
        (hashtable-set! variadic-fixed-arity-tbl proc v))))
  proc)
(define (variadic-fixed-arity-of proc)
  ;; A finite arity mask rules out a rest parameter. Its negative counterpart
  ;; does not tell us the fixed count.
  (and (negative? (procedure-arity-mask proc))
       (let ((key (or (sa-procedure-code proc) proc)))
         (with-variadic-tbl
           (let ((c (hashtable-ref variadic-fixed-arity-tbl key #f)))
             (if (pair? c)
                 (or (hashtable-ref variadic-fixed-arity-tbl proc #f) (car c))
                 c))))))
;; The rest binding emitted for every variadic arity. A boxed rest is the seq
;; itself; anything else is the ordinary Chez rest list.
(define (jolt-rest-seq xs)
  (if (and (pair? xs) (null? (cdr xs)) (lazy-rest? (car xs)))
      (lazy-rest-seq (car xs))
      (list->cseq xs)))
;; The same question jolt-rest-seq answers, but for a native that wants to keep
;; its eager path: the seq when jolt-apply handed a boxed lazy rest, #f when the
;; rest is an ordinary argument list.
(define (boxed-rest-seq xs)
  (and (pair? xs) (null? (cdr xs)) (lazy-rest? (car xs)) (lazy-rest-seq (car xs))))
;; Fold OP2 across a seq without holding its head. A native variadic that folds
;; its arguments (+ - * / min max, the comparison chains) needs no more than one
;; element at a time, so registering it with jolt-register-variadic! and walking
;; the boxed rest through here makes (apply max (range)) run in constant space —
;; the reference's behaviour. Unregistered, jolt-apply must seq->list the whole
;; argument seq first, which on an unbounded one allocates until the process dies.
;; A vector-backed cell (a vector's own seq, or a ChunkedCons) is folded across
;; its remaining run v[ci..count) by index, as reduce1 folds a chunk on the JVM,
;; rather than one fresh seq cell per element; an unbounded seq is never one.
(define (fold-rest-seq op2 acc s)
  (let loop ((acc acc) (s (if (self-iseq? s) s (jolt-seq s))))
    (cond
      ((jolt-nil? s) acc)
      ((and (cseqv? s) (cseqv-cvec s))
       (let* ((v (cseqv-cvec s)) (n (pvec-count v)))
         (let run ((i (cseqv-ci s)) (acc acc))
           (if (fx<? i n)
               (run (fx+ i 1) (op2 acc (pvec-nth-in-range v i)))
               (let ((cr (cseqv-crest s)))
                 (if cr (loop acc (jolt-seq cr)) acc))))))
      (else (loop (op2 acc (seq-first s)) (seq-step s))))))
;; Is this seq's tail empty? One element of lookahead, so it is safe on an
;; unbounded seq — used only to tell the 1-argument arities apart.
(define (rest-seq-empty? s) (jolt-nil? (seq-step s)))
(define (vec->seq v i)                 ; chunked index seq over a persistent vector
  (vec->seq/k v i sk-chunked-seq))
;; …as some other flavor that is nonetheless vector-backed (a sorted coll's seq,
;; materialized once into a pvec, still walks it with the O(1) count and the
;; chunk-at-a-time fast paths — it just isn't a ChunkedSeq).
(define (vec->seq/k v i kind)
  (if (fx>=? i (pvec-count v)) jolt-nil
      (cseq-vec (pvec-nth-d v i jolt-nil) v i kind)))
;; A string's characters. clojure.lang.StringSeq, and the tail is one too.
;; Counted, as StringSeq is: the cell knows the characters left from its index.
(define (str->seq s i)
  (let ((n (string-length s)))
    (if (fx>=? i n) jolt-nil
        (make-cseqn (string-ref s i) (make-lazy-src lz-str-seq s i) sk-string-seq jolt-nil (fx- n i)))))
;; ---- seq arms: host types register here instead of set!-wrapping jolt-seq ----
;; Arms dispatch newest-registration-first (cons front, walk head-first), matching
;; the precedence the set! chains produced. The built-in types stay inline in
;; jolt-seq itself.
;; Records are NOT on this fast path — jolt-seq walks the arms for them — so the
;; probe list deliberately omits jrec even though jolt-get's includes it. See
;; reject-fast-type-claim! (values.ss).
(define (seq-fast-probes)
  (list jolt-nil jolt-empty-list (probe-cseq) (probe-pvec) (probe-pmap) (probe-pset) "s"))
(define (seq-arm-reject-fast-type! who pred)
  (reject-fast-type-claim! who pred (seq-fast-probes) "the jolt-seq fast path"))
(define jolt-seq-arms '())
(define (register-seq-arm! pred handler)
  (seq-arm-reject-fast-type! 'register-seq-arm! pred)
  (set! jolt-seq-arms (cons (cons pred handler) jolt-seq-arms)))
;; A host collection, answered ahead of the arm walk: the arms run
;; newest-registration-first, and the java.util.ArrayList family's arm is
;; registered early (host-static-classes.ss), so a (seq list) paid one predicate
;; call per arm registered after it -- ~75 ns, which clojure.tools.reader pays on
;; every character it reads, as (seq pending-forms) of an empty LinkedList. A
;; host runtime sets this to a procedure answering such a value's seq as its arm
;; does, or #f for any other value, which then walks the arms.
(define jolt-seq-host-first (lambda (x) #f))
(define (set-jolt-seq-host-first! f) (set! jolt-seq-host-first f))
;; At the END of the walk, for a family of rare values (the arms run newest first).
(define (register-seq-arm-last! pred handler)
  (seq-arm-reject-fast-type! 'register-seq-arm-last! pred)
  (set! jolt-seq-arms (append jolt-seq-arms (list (cons pred handler)))))

;; A map's entries, keys or vals, and a set's elements, as a seq of the given
;; flavor. MODE picks what each element is: 0 the entry, 1 the key, 2 the value.
;;
;; A hash-mode map is walked LAZILY, a chunk at a time (hamt-chunk-seq below),
;; the way PersistentHashMap's NodeSeq is: (seq m), (first m), (keys m) and a
;; `(when (seq m) …)` cost one descent plus one chunk, not a copy of the map.
;; Building the whole view up front made every one of those O(n) — a worklist
;; that takes `first` and then `disj`s it was quadratic.
;;
;; An array-mode map is small (or an explicit array-map someone chose) and stays
;; VECTOR-BACKED: the selected values are built once into a pvec and the cells
;; walk it by index, so count is O(1) and reduce runs vec-reduce's tight loop.
;; The vector is filled from its END through pmap-fold, whose visit order is the
;; reverse of iteration order, so the view reads in iteration order.
;;
;; The flavor keeps the class answer (PersistentArrayMap$Seq, KeySeq…) and keeps
;; chunked-seq? false: chunking is a property of the flavor, not of the
;; representation.
(define (pmap-seq-sel mode k v)
  (cond ((fx=? mode 0) (make-map-entry k v)) ((fx=? mode 1) k) (else v)))
;; pmap-seq-sel spliced into the HAMT walk's per-entry step (one call less per
;; entry; key and val are read only when the mode wants them)
(define-syntax pmap-seq-pick
  (syntax-rules ()
    ((_ mode arr i)
     (let ((md mode) (a arr) (j i))
       (cond ((fx=? md 1) (vector-ref a j))
             ((fx=? md 0) (make-map-entry (vector-ref a j) (vector-ref a (fx+ j 1))))
             (else (vector-ref a (fx+ j 1))))))))
(define (pmap-view-seq m mode kind)
  (let ((n (pmap-cnt m)))
    (cond
      ((fx=? n 0) jolt-nil)
      ((hnode? (pmap-root m)) (hamt-chunk-seq m mode))
      (else
       (let ((v (make-vector n)))
         (pmap-fold m (lambda (k val i) (vector-set! v i (pmap-seq-sel mode k val)) (fx- i 1)) (fx- n 1))
         (cseq-vec (vector-ref v 0) (make-pvec v #f) 0 kind))))))
;; --- the lazy HAMT walk -------------------------------------------------------
;; Each chunk is up to 32 entries, read depth-first in exactly the order the
;; vector fill above produced: a node's fragments ascending, a branch's entries
;; in place of its fragment, and a collision bucket's alist in order (its
;; insertion order, the JVM's HashCollisionNode order). A chunk is a ChunkedCons
;; cell of the map's own flavor whose after-chunk rest is a lazy cell for the
;; next chunk, so walking within a chunk allocates nothing beyond the cell, and
;; the walk as a whole stays O(n).
;;
;; The walk keeps a stack of where it is, one frame per level (a 32-bit hash
;; spans at most 7 levels below the root, so 8 frames), four slots each in one
;; vector. A frame above the level being read is a node positioned ON the
;; branch being read below it: node, rem (its fragments not yet passed, that
;; branch's included), di and ni (the next entry's slot counting up, the next
;; branch's counting down from the end). When a chunk fills, the level being
;; read is written as the top frame -- a node and its position, a branch-free
;; node and its next key slot (rem 'leaf), or a bucket's remaining alist (rem
;; 'bucket) -- and the next chunk's lazy cell holds the stack itself, so the
;; next chunk resumes where this one stopped instead of re-descending from the
;; root. A cell is realized once (a lazy-src runs under its cell's claim), so
;; the next chunk may reuse the stack. The stack is nodes, alists and fixnums:
;; data, so the cell travels in a state image like any other producer.
;;
;; Images written before format 16 hold 'hamt-chunk cells instead: a path from
;; the root of RANKS (a fragment's index among its node's occupied ones, an
;; index into a bucket's alist), which that name still resumes by descending.
(define-syntax hamt-frag-of                    ; the fragment a single bit stands for
  (syntax-rules () ((_ low) (hamt-popcount (hamt-sub low 1)))))
(define (hamt-mode-kind mode)
  (cond ((fx=? mode 0) sk-hashmap-seq) ((fx=? mode 1) sk-key-seq) (else sk-val-seq)))
(define lz-hamt-chunk-resume
  (register-lazy-src! 'hamt-chunk-resume
    (lambda (m mode+state)
      (let ((stack (cadr mode+state)) (d (cddr mode+state)))
        (hamt-walk-resume m (car mode+state) (make-vector seq-chunk-size) stack d)))))
(define lz-hamt-chunk
  (register-lazy-src! 'hamt-chunk
    (lambda (m mode+path) (hamt-chunk-seq-ranks m (car mode+path) (cdr mode+path)))))

(define (hamt-walk-push! stack d node rem di ni)
  (let ((o (fx* 4 d)))
    (vector-set! stack o node) (vector-set! stack (fx+ o 1) rem)
    (vector-set! stack (fx+ o 2) di) (vector-set! stack (fx+ o 3) ni)))
;; the chunk is full: the level being read becomes the top frame and the next
;; chunk's cell carries the stack
(define (hamt-walk-stop m mode buf stack d node rem di ni)
  (hamt-walk-push! stack d node rem di ni)
  (hamt-chunk-cell m mode buf seq-chunk-size (cons stack d)))
;; continue at the top frame (d), as the stop above left it
(define (hamt-walk-resume m mode buf stack d)
  (let* ((o (fx* 4 d)) (node (vector-ref stack o)) (rem (vector-ref stack (fx+ o 1))))
    (cond ((eq? rem 'leaf) (hamt-walk-leaf m mode buf stack node (vector-ref stack (fx+ o 2)) d 0))
          ((eq? rem 'bucket) (hamt-walk-bucket m mode buf stack node d 0))
          (else (hamt-walk m mode buf stack node rem (vector-ref stack (fx+ o 2)) (vector-ref stack (fx+ o 3)) d 0)))))
;; back up a level, stepping past the branch that frame is on
(define (hamt-walk-pop m mode buf stack d n)
  (if (fx=? d 0)
      (hamt-chunk-cell m mode buf n #f)
      (let* ((o (fx* 4 (fx- d 1))) (rem (vector-ref stack (fx+ o 1))))
        (hamt-walk m mode buf stack (vector-ref stack o) (hamt-and rem (hamt-sub rem 1))
                   (vector-ref stack (fx+ o 2)) (fx- (vector-ref stack (fx+ o 3)) 1) (fx- d 1) n))))
;; start reading branch b at depth d
(define (hamt-walk-enter m mode buf stack b d n)
  (cond ((not (hnode? b)) (hamt-walk-bucket m mode buf stack (hcoll-alist b) d n))
        ((hamt=? 0 (hnode-nmap b)) (hamt-walk-leaf m mode buf stack b 0 d n))
        (else (let ((bdm (hnode-dmap b)))
                (hamt-walk m mode buf stack b (hamt-ior bdm (hnode-nmap b)) 0 (fx- (vector-length (hnode-arr b)) 1) d n)))))
;; a node with no branches (most leaves, and the big nodes of a small map): its
;; entries in slot order, from key slot i
(define (hamt-walk-leaf m mode buf stack node i d n)
  (let* ((arr (hnode-arr node)) (len (vector-length arr)))
    (let run ((i i) (n n))
      (cond ((fx=? i len) (hamt-walk-pop m mode buf stack d n))
            ((fx=? n seq-chunk-size) (hamt-walk-stop m mode buf stack d node 'leaf i 0))
            (else (vector-set! buf n (pmap-seq-pick mode arr i))
                  (run (fx+ i 2) (fx+ n 1)))))))
(define (hamt-walk m mode buf stack node rem di ni d n)
  ;; the entries in a run stay in this loop, and so does a leaf that fits in the
  ;; chunk -- most branches near the bottom of a trie are such leaves
  (let ((arr (hnode-arr node)) (dm (hnode-dmap node)))
    (let run ((rem rem) (di di) (ni ni) (n n))
      (cond
        ((hamt-u=? 0 rem) (hamt-walk-pop m mode buf stack d n))
        ((fx=? n seq-chunk-size) (hamt-walk-stop m mode buf stack d node rem di ni))
        (else
         (let ((low (hamt-ulow-bit rem)))
           (if (hamt-uentry? dm low)
               (begin
                 (vector-set! buf n (pmap-seq-pick mode arr di))
                 (run (hamt-uxor rem low) (fx+ di 2) ni (fx+ n 1)))
               (let ((b (vector-ref arr ni)))
                 (if (and (hnode? b) (hamt-u=? 0 (hnode-nmap b))
                          (fx<=? (fx+ n (fxsra (vector-length (hnode-arr b)) 1)) seq-chunk-size))
                     ;; a leaf that fits in this chunk is read in place: no frame
                     (let* ((barr (hnode-arr b)) (len (vector-length barr)))
                       (let copy ((i 0) (n n))
                         (if (fx=? i len)
                             (run (hamt-uxor rem low) di (fx- ni 1) n)
                             (begin
                               (vector-set! buf n (pmap-seq-pick mode barr i))
                               (copy (fx+ i 2) (fx+ n 1))))))
                     (begin
                       (hamt-walk-push! stack d node rem di ni)
                       (hamt-walk-enter m mode buf stack b (fx+ d 1) n)))))))))))
(define (hamt-walk-bucket m mode buf stack al d n)
  (cond ((null? al) (hamt-walk-pop m mode buf stack d n))
        ((fx=? n seq-chunk-size) (hamt-walk-stop m mode buf stack d al 'bucket 0 0))
        (else (vector-set! buf n (pmap-seq-sel mode (caar al) (cdar al)))
              (hamt-walk-bucket m mode buf stack (cdr al) d (fx+ n 1)))))
;; the first chunk of a hash-mode map's walk
(define (hamt-chunk-seq m mode)
  (hamt-walk-enter m mode (make-vector seq-chunk-size) (make-vector 32) (pmap-root m) 0 0))
;; a pre-format-16 'hamt-chunk cell's path of ranks: descend it, framing each
;; level, and read on from the last
(define (hamt-chunk-seq-ranks m mode path)
  (let ((buf (make-vector seq-chunk-size)) (stack (make-vector 32)))
    (let descend ((node (pmap-root m)) (path path) (d 0))
      (let ((dm (hnode-dmap node)))
        (let skip ((rem (hamt-ior dm (hnode-nmap node))) (di 0) (ni (fx- (vector-length (hnode-arr node)) 1)) (j (car path)))
          (cond
            ((and (fx>? j 0) (not (hamt=? 0 rem)))
             (if (hamt=? 0 (hamt-and dm (hamt-low-bit rem)))
                 (skip (hamt-and rem (hamt-sub rem 1)) di (fx- ni 1) (fx- j 1))
                 (skip (hamt-and rem (hamt-sub rem 1)) (fx+ di 2) ni (fx- j 1))))
            ((null? (cdr path)) (hamt-walk m mode buf stack node rem di ni d 0))
            (else
             (let ((b (vector-ref (hnode-arr node) ni)))
               (hamt-walk-push! stack d node rem di ni)
               (if (hnode? b)
                   (descend b (cdr path) (fx+ d 1))
                   (hamt-walk-bucket m mode buf stack (list-tail (hcoll-alist b) (cadr path)) (fx+ d 1) 0))))))))))
(define (hamt-chunk-cell m mode buf n next)
  (if (fx=? n 0)
      jolt-nil
      (cseq-chunked/k (make-pvec (if (fx=? n seq-chunk-size) buf (vec-copy-range buf 0 n)))
                      0
                      (if next (jolt-make-lazy-src lz-hamt-chunk-resume m (cons mode next)) jolt-nil)
                      (hamt-mode-kind mode))))
(define (jolt-seq x)
  (cond
    ((jolt-nil? x) jolt-nil)
    ((cseq? x) x)
    ;; a lazy seq is the next most common argument -- every lazy-seq body, every
    ;; step of a keep or a tree-seq -- and reached through the arms it cost seven
    ;; type tests and a closure call first (26% of a tree-seq walk, in jolt-seq)
    ((jolt-lazyseq? x) (force-lazyseq x))
    ((empty-list-t? x) jolt-nil)
    ((pvec? x) (vec->seq x 0))
    ;; array mode and hash mode are different classes on the JVM, the same split
    ;; (class …) already reports for the map itself. pmap-view-seq walks a
    ;; hash-mode map lazily, a chunk at a time, and indexes an array map's vector.
    ((pmap? x) (pmap-view-seq x 0 (if (pmap-array? x) sk-arraymap-seq sk-hashmap-seq)))
    ;; a set's seq is RT.keys over its backing map, i.e. an APersistentMap$KeySeq
    ((pset? x) (pmap-view-seq (pset-m x) 1 sk-key-seq))
    ((string? x) (str->seq x 0))
    ;; a plain defrecord's entries, ahead of the arm walk (records-coll.ss
    ;; jrec-plain?, loaded later — resolved at call time)
    ((and (jrec? x) (jrec-plain? x)) (list->cseq (jrec-plain-entries x)))
    ((jolt-seq-host-first x) => (lambda (s) s))
    (else (let loop ((as jolt-seq-arms))
            (cond ((null? as) (jolt-throw (jolt-host-throwable "java.lang.IllegalArgumentException"
                                          (string-append "Don't know how to create ISeq from: "
                                                         (guard (e (#t "?")) (jolt-class-label x))))))
                  (((caar as) x) ((cdar as) x))
                  (else (loop (cdr as))))))))

(define (jolt-sequential? x) (or (pvec? x) (cseq? x) (empty-list-t? x)))
;; Force a finite seq to a Scheme list. A vector-backed cell (a vector's own seq,
;; or a ChunkedCons) already holds its remaining elements as v[ci..count), so
;; they are copied out of v rather than stepped through a cell each: this is how
;; nearly every runtime seam turns a collection into a list (object-array,
;; into-array, apply, the java.util ctors), and stepping cost a cell per element.
(define (seq->list s)
  (let loop ((s (jolt-seq s)) (acc '()))
    (cond
      ((jolt-nil? s) (reverse acc))
      ((and (cseqv? s) (cseqv-cvec s))
       (let ((v (cseqv-cvec s)) (cr (cseqv-crest s)) (i0 (cseqv-ci s)))
         (let ((n (pvec-count v)))
           (if cr
               (let copy ((i i0) (acc acc))
                 (if (fx<? i n)
                     (copy (fx+ i 1) (cons (pvec-nth-in-range v i) acc))
                     (loop (jolt-seq cr) acc)))
               ;; nothing follows v: build its run back to front, no reverse
               (let copy ((i (fx- n 1)) (tail '()))
                 (if (fx>=? i i0)
                     (copy (fx- i 1) (cons (pvec-nth-in-range v i) tail))
                     (if (null? acc) tail (append (reverse acc) tail))))))))
      (else (loop (seq-step s) (cons (seq-first s) acc))))))

;; ============================================================================
;; the seq leaf ops the emitter lowers core fns to
;; ============================================================================
;; first: a cell's head, or a vector's element 0, with NO seq cell built — the
;; JVM allocates a ChunkedSeq for (first v); reading the backing store is a
;; superset that changes nothing observable and takes (first v) from 45 ns to
;; a type test and an indexed read (the allocation was 4 of those 45; the rest
;; was jolt-seq's dispatch and two set!-wrappers in front of it).
;; A host type whose first is not its seq's head — a sorted map answers from
;; the tree's leftmost node without materializing the tree — registers a
;; first arm here instead of set!-wrapping jolt-first, so these clauses stay
;; first. Same shape and guard as register-seq-arm!.
(define (first-fast-probes)
  (list jolt-nil jolt-empty-list (probe-cseq) (probe-pvec) "s"))
(define jolt-first-arms '())
(define (register-first-arm! pred handler)
  (reject-fast-type-claim! 'register-first-arm! pred (first-fast-probes) "the jolt-first fast path")
  (set! jolt-first-arms (cons (cons pred handler) jolt-first-arms)))
(define (jolt-first x)
  (cond
    ((cseq? x) (cseq-first x))
    ((pvec? x) (if (fx>? (pvec-cnt x) 0) (pvec-nth-in-range x 0) jolt-nil))
    ((jolt-nil? x) jolt-nil)
    ((self-iseq? x) (self-iseq-first x))
    (else (let loop ((as jolt-first-arms))
            (cond ((null? as) (let ((s (jolt-seq x))) (if (jolt-nil? s) jolt-nil (seq-first s))))
                  (((caar as) x) ((cdar as) x))
                  (else (loop (cdr as))))))))
;; rest = Clojure's more(): the tail as a (possibly empty) seq, NOT nil, and
;; WITHOUT realizing it. A forced cseq (list / realized chain) hands back its tail
;; directly. An UNFORCED tail (vector / string / lazy-seq cell) is returned as a
;; deferred seq so (rest s) does not realize the next node — matching Clojure,
;; where (rest (iterate f x)) does not call f and a side-effecting lazy seq is
;; realized one element at a time. next = (seq (rest s)) still realizes one.
;; jolt-make-lazy-seq (lazy-bridge.ss) resolves at call time.
(define (jolt-rest x)
  (if (and (not (cseq? x)) (self-iseq? x))
      (self-iseq-rest x)
  (let ((s (jolt-seq x)))
    (cond
      ;; the empty list's more() is the list itself, so its meta stays
      ((jolt-nil? s) (if (empty-list-t? x) x jolt-empty-list))
      ;; a Seqable whose seq() answered an ISeq deftype/reify: its own more()
      ((not (cseq? s)) (self-iseq-rest s))
      ;; A cvec cell's tail is already realized, so rest hands it back directly
      ;; rather than wrapping a lazy-seq around a value that is simply present.
      ;; force? #f is the whole point: at a chunk boundary this returns the
      ;; after-chunk seq WITHOUT seq-ing it, which is Clojure's more() (next()
      ;; forces, more() does not) — forcing here would make (rest s) realize the
      ;; following chunk.
      ((cseq-cvec s) (let ((m (cseq-cvec-more s #f)))
                       (if (jolt-nil? m) jolt-empty-list m)))
      ((cseq-forced? s) (let ((m (cseq-tail s))) (if (jolt-nil? m) jolt-empty-list m)))
      ;; a pending tail that IS a lazy seq is the rest, as Cons.more() answers _more
      ((jolt-lazyseq? (cseq-tail s)) (cseq-tail s))
      ;; A string seq's tail is a pure O(1) step to the next index of the same
      ;; string, so force it instead of wrapping a lazy-seq around it: (rest "abc")
      ;; is a StringSeq on the JVM, not a LazySeq, and there is no laziness to
      ;; protect here — no side effect and no unbounded work can hide behind a
      ;; string-ref. Below the forced? arm so the common path pays nothing.
      ;; An array's seq (ArraySeq) is the same: its tail is an index step.
      ((let ((k (cseq-kind s)))
         (or (fx=? k sk-string-seq) (and (fx>=? k sk-array-cells-seq) (fx<=? k sk-array-cells-char))))
       (let ((m (seq-more s))) (if (jolt-nil? m) jolt-empty-list m)))
      ;; the lazyseq forces to a seq (cseq | nil); an empty realized lazyseq is
      ;; still a sequence value, printing "()" (see lazy-bridge.ss), so (rest s)
      ;; is never nil even when the tail is empty. jolt-seq coerces seq-more's
      ;; result (which may be jolt-empty-list, e.g. map's tail) back to cseq | nil,
      ;; the contract force-lazyseq relies on — else (seq (rest s)) of an empty
      ;; tail yields a truthy empty-list and walkers (distinct, dedupe) overrun.
      (else (jolt-make-lazy-src lz-rest s #f))))))
(define (jolt-next x)                  ; nil when the rest is empty
  ;; next = (seq (rest x)): the rest must be RE-SEQ'd so an empty tail collapses to
  ;; nil. seq-more on a lazy seq (e.g. map's) forces to jolt-empty-list, which is
  ;; truthy — returning it raw made (next 1-elem-lazy-seq) non-nil, so butlast and
  ;; other (if (next s) ...) loops over a lazy seq ran one step too far.
  ;; A vector's first cell would be allocated only to force and discard it.
  (cond ((cseq? x) (seq-step x))
        ((pvec? x) (vec->seq x 1))
        ((self-iseq? x) (self-iseq-next x))
        (else (let ((s (jolt-seq x))) (if (jolt-nil? s) jolt-nil (seq-step s))))))
;; EVERY cell of a list is a list cell, not just its head. PersistentList._rest is
;; itself a PersistentList on the JVM, so (rest '(1 2)) is a PersistentList and
;; (list? (rest '(1 2))) is true there; marking only the head made both answers
;; wrong, and made the tail of a list uncounted when the JVM counts it in O(1).
;;
;; cons has RT.cons's two outcomes: onto nil a PersistentList, onto anything else a
;; Cons. A Cons is an ASeq but NOT an IPersistentList, so it is not list?, not
;; counted?, and not a stack — (peek (cons 1 '(2))) is a ClassCastException there,
;; which falls out of this for free because peek/pop already require a list cell.
;;
;; The split is on the ARGUMENT being nil, NOT on its seq being empty: RT.cons tests
;; (coll == null), so (cons 1 []) is a Cons whose tail is nil while (cons 1 nil) is a
;; one-element PersistentList. Testing (jolt-seq coll) for emptiness instead would
;; quietly turn every cons-onto-empty into a list.
;;
;; NOTE what this means for the rest of the runtime: a cons-built form is no longer
;; list?, and ~20 places that recognize a form — the eval path, the build driver's
;; ns/require scanners, the image emitter — used to spell that recognition
;; (and (cseq? f) (cseq-list? f)). The reference compiler tests ISeq, not
;; list-ness, because a macro that assembles its expansion with cons produces a form
;; whose head symbol is identical and only whose provenance differs; requiring a list
;; would have made every such expansion invisible. natives-reader.ss already hit that
;; exact bug with macroexpand-1. Those sites now test cseq? alone, which is both the
;; ISeq question and precisely what they answered for a cons before this change.
;; Both cells are built straight through make-cseq rather than via cseq-list /
;; cseq-realized, since cons is a primitive hot enough to notice. That does not buy
;; the whole cost back: knowing WHICH cell to build needs a nil test the single-shape
;; version did not, and a cons measures 25.8 -> 27.4 ns over 200k against the branch
;; before this one (folding the constructor call away recovered 0.4 of the 2.0).
;; The remainder is the test itself and is the price of the distinction.
(define (jolt-cons x coll)
  (if (jolt-nil? coll)
      (make-cseqn x jolt-nil sk-list jolt-nil 1)
      (make-cseq x (jolt-seq coll) sk-cons jolt-nil)))
;; Scheme list -> a jolt PersistentList. For (list …) and quoted list literals
;; (the emitter lowers '(a b) to (jolt-list a b)).
(define (jolt-list . xs) (list->jolt-list xs))
(define (list->jolt-list xs)
  (if (null? xs) jolt-empty-list (cseq-list (car xs) (list->cseq/k (cdr xs) sk-list))))
;; reverse yields a list (seed: (list? (reverse coll)) is always true). The chain
;; is built list-flavored as it goes, so the head needs no second cell to re-mark
;; it — one allocation less per reverse than re-wrapping did.
(define (jolt-reverse coll)
  (let loop ((s (jolt-seq coll)) (acc jolt-empty-list))
    (if (jolt-nil? s)
        acc
        (loop (seq-step s)
              (if (empty-list-t? acc)
                  (make-cseqn (seq-first s) jolt-nil sk-list jolt-nil 1)
                  (make-cseqn (seq-first s) acc sk-list jolt-nil (fx+ (cseqn-cnt acc) 1)))))))
(define (jolt-last coll)
  (cond
    ((pvec? coll)
     (let ((n (pvec-cnt coll)))
       (if (fx>? n 0) (pvec-nth-in-range coll (fx- n 1)) jolt-nil)))
    ((and (cseqv? coll) (not (cseqv-crest coll)))
     (let* ((v (cseqv-cvec coll)) (n (pvec-cnt v)))
       (if (fx>? n (cseqv-ci coll)) (pvec-nth-in-range v (fx- n 1)) jolt-nil)))
    (else
     (let loop ((s (jolt-seq coll)) (last jolt-nil))
       (if (jolt-nil? s) last (loop (seq-step s) (seq-first s)))))))
;; nth over a seq (walks; forces lazily). default? selects the 3-arg behavior.
(define (seq-nth coll i default? d)
  (if (fx<? i 0) (if default? d (jolt-throw (jolt-host-throwable "java.lang.IndexOutOfBoundsException" jolt-nil)))
      (let loop ((s (jolt-seq coll)) (i i))
        (cond ((jolt-nil? s) (if default? d (jolt-throw (jolt-host-throwable "java.lang.IndexOutOfBoundsException" jolt-nil))))
              ((fx=? i 0) (seq-first s))
              (else (loop (seq-step s) (fx- i 1)))))))

;; --- checked arithmetic: JVM Numbers.ops-style category dispatch -------------
;; Every arithmetic/comparison site (the inlined jolt-n* macros in call position,
;; the variadic shims in value position) funnels a binary op through ONE dispatch:
;; both operands inside Chez's tower take the native op with JVM contagion rules
;; patched in (a double operand wins — Chez's exact-zero shortcut must not leak:
;; (* 1.5 0) is 0.0, not 0; an exact zero divisor throws ArithmeticException, a
;; double zero divisor yields ##Inf/##NaN); an operand OUTSIDE the tower (e.g.
;; BigDecimal) falls to a slow hook the numeric shim extends (java/bigdec.ss).
;; A non-numeric operand is a ClassCastException, like the JVM.
(define (jolt-num-cast-throw x)
  (if (jolt-nil? x)
      ;; Numbers.ops(x) asks the operand its class before anything casts it
      (jolt-throw (jolt-host-throwable
                   "java.lang.NullPointerException"
                   "Cannot invoke \"Object.getClass()\" because \"x\" is null"))
      (jolt-throw (jolt-host-throwable
                   "java.lang.ClassCastException"
                   (string-append "class " (jolt-class-label x)
                                  " cannot be cast to class java.lang.Number")))))
(define (jolt-div0-throw)
  (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" "Divide by zero")))
;; Java's own integer division by zero: quot and rem over primitive longs
;; (Numbers.quotient(long, long) is Java's /), the unchecked int ops and
;; Math.floorDiv/floorMod. Everything that goes through Numbers' Object
;; overloads, mod and / included, says "Divide by zero" above.
(define (jolt-l-div0-throw)
  (jolt-throw (jolt-host-throwable "java.lang.ArithmeticException" "/ by zero")))

;; Checked coercions for host operations that would otherwise hand a wrong-typed
;; value straight to a Chez primitive. The condition Chez raises carries no class,
;; so it escapes as #object[:object] and no catch clause can select it; these name
;; the class the JVM names instead. nil is the JVM's NullPointerException.
;; The reference's message names the method the null was asked for, "Cannot invoke
;; \"String.substring(int, int)\" because \"s\" is null": a caller that stands
;; for one such method passes that text as NPE. A coercion shared by every
;; operation that needs a string cannot, and names the requirement instead.
(define (jolt-cast-throw x target . npe)
  (if (jolt-nil? x)
      (jolt-throw (jolt-host-throwable
                   "java.lang.NullPointerException"
                   (if (pair? npe)
                       (car npe)
                       (string-append "nil where a " target " is required"))))
      (jolt-throw (jolt-host-throwable
                   "java.lang.ClassCastException"
                   (string-append "class " (jolt-class-label x)
                                  " cannot be cast to class " target)))))
;; The same for a null the reference invokes METHOD on through a local VAR.
(define (jolt-null-invoke method var)
  (string-append "Cannot invoke \"" method "\" because \"" var "\" is null"))
;; RT.intCast(Object), which reads every int parameter (an array index, a
;; string index, int itself): a Number is narrowed, anything else is cast to
;; Character.
(define (jolt-int-cast-throw x)
  (jolt-cast-throw x "java.lang.Character" (jolt-null-invoke "java.lang.Character.charValue()" "x")))
;; The index of an nth, which is cast to Number; a nil one takes intCast's path.
(define (jolt-nth-index-throw i)
  (if (jolt-nil? i) (jolt-int-cast-throw i) (jolt-num-cast-throw i)))
;; A Float (a jfloat) is taken as the double it widens to, and a number outside
;; Chez's tower (a BigDecimal) as its doubleValue, through the hook (double) uses
;; (converters.ss, extended by java/bigdec.ss): a host method's double or long
;; parameter receives the Number's doubleValue/longValue, so (Math/sqrt 4M) is
;; 2.0. An AtomicLong is the exact long it holds. Anything else is still the
;; ClassCastException.
(define (jolt-need-num x)
  (cond ((number? x) x)
        ((jfloat? x) (jfloat-fl x))
        (else (let ((n (jolt-num-unbox x))) (if (number? n) n (jolt-double-slow n))))))
;; The number of Chez's tower a take or drop counts down from for X: a Float its
;; double, an AtomicLong its long, a BigDecimal the integer its countdown takes
;; (java/bigdec.ss). What is no number is itself.
(define (jolt-num-count x) (if (jolt-num-slow? x) (jolt-add2 x 0) x))
;; A number as a JVM long: the truncating coercion the host-method arms
;; (records-dispatch.ss compareTo) and compile-eval.ss read through. Here, in
;; the shared tier, because those files are shared — it used to sit in
;; java/host-static.ss, which the Gambit boot excludes.
;; A double reaches a host method's int or long parameter through the
;; reflector's RT.longCast (its intCast starts there too): a NaN is 0 and a
;; value past the long range is "Value out of range for long". truncate and
;; exact raised Chez's own "exact: no exact representation" for a NaN or an
;; infinity, and widened 1e20 to a bignum.
(define (jnum->exact n)
  (if (fixnum? n)                       ; nearly always, an address or a count
      n
      (let ((n (jolt-need-num n)))
        (if (flonum? n) (jolt-long-cast n) (exact (truncate n))))))
(define (jolt-need-str x) (if (string? x) x (jolt-cast-throw x "java.lang.CharSequence")))
(define (jolt-need-string x) (if (string? x) x (jolt-cast-throw x "java.lang.String")))

;; --- the numbers that are not Chez's own --------------------------------------
;; A Float, a BigDecimal, an AtomicLong and a proxy of Number are records. Each is
;; one KIND, registered with its record type; #t when every value of the type is a
;; number, or the test that tells for a type that holds other things too (a host
;; object, a reify); and (operand x other), the plain number X does arithmetic as
;; beside OTHER (0 where there is no other). A kind with arithmetic of its own
;; registers that through register-num-arm! and has #f for its operand: a
;; BigDecimal.
;;
;; Every op asks number? first and comes here only after, so these cost a plain
;; number nothing, and a value that is no number at all one search by record type.
;; Another kind is another entry in the table: no op gets a test for it.
;;
;; The table is #(type (number? . operand) ...), #f where no kind is. It has a fixed
;; number of slots, so that a search is that many compares in a row and no loop;
;; with-num-kind-slots names them, for the table and the search alike.
(define-syntax with-num-kind-slots
  (syntax-rules () ((_ (m arg ...)) (m arg ... (0 1) (2 3) (4 5) (6 7)))))
(define-syntax num-kind-table
  (syntax-rules () ((_ slot ...) (make-vector (fx* 2 (length '(slot ...))) #f))))
(define-syntax num-kind-of-type
  (syntax-rules ()
    ((_ type kinds (i j) ...)
     (cond ((eq? type (sa-uvector-ref kinds i)) (sa-uvector-ref kinds j)) ... (else #f)))))
(define jolt-num-kinds (with-num-kind-slots (num-kind-table)))
(define (register-num-kind! type number? operand)
  (let slot ((i 0))
    (cond ((fx=? i (vector-length jolt-num-kinds))
           (error 'register-num-kind! "every slot is taken: name another in with-num-kind-slots" type))
          ((vector-ref jolt-num-kinds i) (slot (fx+ i 2)))
          (else (vector-set! jolt-num-kinds (fx+ i 1) (cons number? operand))
                (vector-set! jolt-num-kinds i type)))))
(define-syntax jolt-num-kind
  (syntax-rules ()
    ((_ e)
     (let* ((x e) (type (sa-record-rtd x)))
       (and type
            (let* ((kinds jolt-num-kinds)
                   (k (with-num-kind-slots (num-kind-of-type type kinds))))
              (and k (or (eq? (car k) #t) ((car k) x)) k)))))))
;; whether X is one of them
(define (jolt-num-slow? x) (and (jolt-num-kind x) #t))
;; X's operand procedure, or #f for a plain number, a BigDecimal or no number
(define (jolt-num-operand x) (let ((k (jolt-num-kind x))) (and k (cdr k))))
;; (OP A B) with each operand as the plain number it stands for, or (SLOW A B) when
;; neither stands for one. Each is read once: an atomic's value can change between.
(define (jolt-num-redo op slow a b)
  (let* ((ka (jolt-num-kind a)) (kb (jolt-num-kind b))
         (fa (and ka (cdr ka))) (fb (and kb (cdr kb))))
    (if (or fa fb)
        (op (if fa (fa a b) a) (if fb (fb b a) b))
        (slow a b))))

;; slow hooks: one per op, taking over when an operand is outside Chez's tower and
;; stands for no number of it. A numeric shim (java/bigdec.ss) set!-extends them;
;; the base case is the JVM's: not a number -> ClassCastException. The hooks are
;; BINARY and never re-enter the variadic shims, so extension order can't recurse.
;;
;; WHICH operand is named follows the reference's order of operations.
;; Numbers.add/minus/multiply and the comparisons are
;; ops(x).combine(ops(y)).op(x, y): ops() calls getClass() on both operands
;; before anything casts one, so a nil ANYWHERE is the NullPointerException
;; ((+ "a" nil) included), and only then is the first non-number the
;; ClassCastException. divide/quotient/remainder look at the divisor first,
;; ops(y) and a (Number) cast for the zero test, then ops(x): so (/ nil "a") is
;; the ClassCastException and (/ "a" nil) the NullPointerException.
(define (jolt-num2-throw a b)
  (jolt-num-cast-throw (cond ((jolt-nil? a) a) ((jolt-nil? b) b) ((number? a) b) (else a))))
(define (jolt-num2-throw-divisor-first a b)
  (jolt-num-cast-throw (if (number? b) a b)))
(define (jolt-add-slow a b) (jolt-num2-throw a b))
(define (jolt-sub-slow a b) (jolt-num2-throw a b))
(define (jolt-mul-slow a b) (jolt-num2-throw a b))
(define (jolt-div-slow a b) (jolt-num2-throw-divisor-first a b))
;; comparison of operands outside the Chez tower: numeric shims extend this to a
;; 3-way compare; anything left over is not a number.
(define (jolt-num-cmp-slow a b) (jolt-num2-throw a b))
;; compare's -1, 0 or 1 for two numbers of any kind: 0 for a NaN operand too
(define (jolt-num-cmp a b)
  (if (and (number? a) (number? b))
      (jolt-cmp3 a b)
      (jolt-num-redo jolt-num-cmp jolt-num-cmp-slow a b)))

;; A Float (a jfloat) meeting a double or another Float is double arithmetic,
;; as on the JVM, so it is answered here, ahead of the search for its kind: a
;; jolt.ffi :float result is a Float.
(define (jolt-floating? x) (or (flonum? x) (jfloat? x)))
;; A long meeting a double is double arithmetic on the JVM: the long converts
;; first. Chez's + and - treat an exact 0 as a true identity, (+ 0 -0.0) is
;; -0.0 and (- 0 0.0) is -0.0, where the JVM answers 0.0 (#2040); so a flonum
;; operand converts both, as jolt-mul2 does. A fixnum pair is tested first:
;; that is the common case, and the one test made it cheaper than the bare
;; number? pair it replaced.
(define (jolt-add2 a b)
  (cond ((and (fixnum? a) (fixnum? b)) (+ a b))
        ((and (number? a) (number? b))
         (if (or (flonum? a) (flonum? b)) (fl+ (real->flonum a) (real->flonum b)) (+ a b)))
        ((and (jolt-floating? a) (jolt-floating? b)) (fl+ (jfloat-unbox a) (jfloat-unbox b)))
        (else (jolt-num-redo jolt-add2 jolt-add-slow a b))))
(define (jolt-sub2 a b)
  (cond ((and (fixnum? a) (fixnum? b)) (- a b))
        ((and (number? a) (number? b))
         (if (or (flonum? a) (flonum? b)) (fl- (real->flonum a) (real->flonum b)) (- a b)))
        ((and (jolt-floating? a) (jolt-floating? b)) (fl- (jfloat-unbox a) (jfloat-unbox b)))
        (else (jolt-num-redo jolt-sub2 jolt-sub-slow a b))))
;; (OP X) with X as the plain number it stands for, or (SLOW X) where it stands for none.
(define-syntax jolt-num-redo1
  (syntax-rules ()
    ((_ op slow x) (let ((f (jolt-num-operand x))) (if f (op (f x 0)) (slow x))))))
;; The one-operand ops: PLAIN is the answer for a number of Chez's, given as an
;; expression over X, and SLOW is the hook a kind with arithmetic of its own extends,
;; which refuses the rest as the JVM's cast does.
(define-syntax define-num-op1
  (syntax-rules ()
    ((_ (name x) slow plain)
     (begin
       (define (slow x) (jolt-num-cast-throw x))
       (define (name x) (if (number? x) plain (jolt-num-redo1 name slow x)))))))
;; unary minus is Numbers.negate and abs is Numbers.abs, neither an addition or
;; subtraction with 0: a BigDecimal keeps its scale
(define-num-op1 (jolt-negate x) jolt-negate-slow (- x))
(define-num-op1 (jolt-abs x) jolt-abs-slow (abs x))
(define-num-op1 (jolt-inc x) jolt-inc-slow (+ x 1))
(define-num-op1 (jolt-dec x) jolt-dec-slow (- x 1))
;; A fixnum answers first in the sign tests, as the /i forms (rt.ss jolt-zero?/i)
;; open-code it at a call: passed as a value, (filter zero? xs), the procedure is
;; what runs.
(define-num-op1 (jolt-pos? x) jolt-pos?-slow (if (fixnum? x) (fx>? x 0) (> x 0)))
(define-num-op1 (jolt-neg? x) jolt-neg?-slow (if (fixnum? x) (fx<? x 0) (< x 0)))
(define-num-op1 (jolt-zero? x) jolt-zero?-slow (if (fixnum? x) (fx=? x 0) (= x 0)))
(define (jolt-mul2 a b)
  (cond ((and (number? a) (number? b))
         (if (or (flonum? a) (flonum? b))
             (fl* (real->flonum a) (real->flonum b))
             (* a b)))
        ((and (jolt-floating? a) (jolt-floating? b)) (fl* (jfloat-unbox a) (jfloat-unbox b)))
        (else (jolt-num-redo jolt-mul2 jolt-mul-slow a b))))
;; Division is the one op whose answer depends on the overload the JVM compiler
;; picks. Numbers.divide(Object, Object) raises "Divide by zero" on ANY zero
;; divisor, 0.0 included, unless an operand is a NaN; an overload with a
;; primitive double operand divides as IEEE does and answers an infinity.
;; jolt-div2 is the Object path: every value-position, unary and boxed call.
;; jolt-div2-prim is the primitive one, which the back end emits for a step
;; with an operand jolt.passes.numeric proved a double or float (:div-prim).
;;
;; Numbers.isNaN: a Double's or a Float's, and no other Number is asked.
(define-syntax jolt-nan-operand?
  (syntax-rules ()
    ((_ e) (let ((x e))
             (or (and (flonum? x) (nan? x)) (and (jfloat? x) (nan? (jfloat-fl x))))))))
;; Any zero: a BigDecimal's, and an atomic's or a proxy's too.
(define (jolt-zero-divisor? b)
  (if (number? b)
      (or (eq? b 0) (and (flonum? b) (fl= b 0.0)))
      (and (jolt-num-slow? b) (jolt-zero? b))))
(define (jolt-div2 a b)
  (cond ((and (number? a) (number? b))
         (if (or (flonum? a) (flonum? b))
             (if (and (if (flonum? b) (fl= b 0.0) (eq? b 0))
                      (not (and (flonum? a) (nan? a))))
                 (jolt-div0-throw)
                 (fl/ (real->flonum a) (real->flonum b)))
             (if (eqv? b 0) (jolt-div0-throw) (/ a b))))
        ((and (jolt-zero-divisor? b) (not (jolt-nan-operand? a))) (jolt-div0-throw))
        (else (jolt-div2-prim a b))))
(define (jolt-div2-prim a b)
  (cond ((and (number? a) (number? b))
         (if (or (flonum? a) (flonum? b))
             (fl/ (real->flonum a) (real->flonum b))
             (if (eqv? b 0) (jolt-div0-throw) (/ a b))))
        ((and (jolt-floating? a) (jolt-floating? b)) (fl/ (jfloat-unbox a) (jfloat-unbox b)))
        (else (jolt-num-redo jolt-div2-prim jolt-div-slow a b))))
;; A long, BigInt or Ratio meeting a double compares as two doubles on the JVM:
;; Numbers takes DoubleOps for the pair and converts the exact one first. Chez
;; compares an exact integer and a flonum exactly, which disagrees whenever the
;; integer has no exact double -- (> 9007199254740993 9007199254740992.0) is
;; false on the JVM, and so is (< Long/MAX_VALUE (double Long/MAX_VALUE)) --
;; and left == (which converts) answering true for a pair < also called
;; unequal (#2282). A and B are both numbers.
(define (jolt-real-cmp-args a b k)
  (cond ((flonum? a) (if (flonum? b) (k a b) (k a (real->flonum b))))
        ((flonum? b) (k (real->flonum a) b))
        (else (k a b))))
(define (jolt-lt2 a b)
  (if (and (number? a) (number? b)) (jolt-real-cmp-args a b <) (< (jolt-num-cmp a b) 0)))
(define (jolt-gt2 a b)
  (if (and (number? a) (number? b)) (jolt-real-cmp-args a b >) (> (jolt-num-cmp a b) 0)))
(define (jolt-le2 a b)
  (if (and (number? a) (number? b))
      (jolt-real-cmp-args a b <=)
      (let ((c (jolt-num-cmp a b))) (if (eqv? c 0) (jolt-cmp-ordered? a b) (< c 0)))))
(define (jolt-ge2 a b)
  (if (and (number? a) (number? b))
      (jolt-real-cmp-args a b >=)
      (let ((c (jolt-num-cmp a b))) (if (eqv? c 0) (jolt-cmp-ordered? a b) (> c 0)))))
;; jolt-num-cmp answers 0 for a NaN operand, and <= and >= are false for a NaN.
(define (jolt-cmp-ordered? a b)
  (not (or (jolt-nan-operand? a) (jolt-nan-operand? b))))
;; min/max return the ORIGINAL operand (type and exactness kept, like
;; Numbers.min): (min 1 2.0) is 1, not 1.0. A NaN operand wins.
(define (jolt-min2 a b)
  (cond ((and (fixnum? a) (fixnum? b)) (if (fx<? a b) a b))
        ((and (flonum? a) (flonum? b)) (if (or (fl<? a b) (nan? a)) a b))
        ((jolt-nan-operand? a) a)
        ((jolt-nan-operand? b) b)
        (else (if (jolt-lt2 a b) a b))))
(define (jolt-max2 a b)
  (cond ((and (fixnum? a) (fixnum? b)) (if (fx>? a b) a b))
        ((and (flonum? a) (flonum? b)) (if (or (fl>? a b) (nan? a)) a b))
        ((jolt-nan-operand? a) a)
        ((jolt-nan-operand? b) b)
        (else (if (jolt-gt2 a b) a b))))

;; quot/rem/mod over the full tower: truncating division; a double operand makes
;; the result a double; mod has floor semantics (result takes the divisor's
;; sign). A zero divisor throws ArithmeticException in both worlds (JVM double
;; quot/rem check the divisor before dividing). Non-tower operands hit the
;; set!-extensible slow hooks.
;; the zero test comes before a non-number dividend is cast: (quot nil 0) is the
;; ArithmeticException
(define (jolt-quot-throw a b)
  (if (jolt-zero-divisor? b) (jolt-div0-throw) (jolt-num2-throw-divisor-first a b)))
(define (jolt-quot-slow a b) (jolt-quot-throw a b))
(define (jolt-rem-slow a b) (jolt-quot-throw a b))
(define (jolt-mod-slow a b) (jolt-quot-throw a b))
;; Numbers.quotient/remainder(double, double) truncate as (double)(long) q
;; below 2^63, and a long has no negative zero: (quot 0 -1.5) and (quot -0.5 1.0)
;; are 0.0, where fltruncate keeps q's sign (#2040). Past the long range q is
;; already an integer, never zero.
(define (jolt-quot-trunc q) (let ((t (fltruncate q))) (if (fl= t 0.0) 0.0 t)))
(define (jolt-quot a b)
  (cond ((not (and (number? a) (number? b))) (jolt-num-redo jolt-quot jolt-quot-slow a b))
        ((or (flonum? a) (flonum? b))
         (let ((n (real->flonum a)) (d (real->flonum b)))
           (if (fl= d 0.0) (jolt-div0-throw)
               (let ((q (fl/ n d)))
                 (when (or (nan? q) (infinite? q))
                   (jolt-throw (jolt-host-throwable "java.lang.NumberFormatException"
                                                    "Infinite or NaN")))
                 (jolt-quot-trunc q)))))
        ((eqv? b 0) (jolt-div0-throw))
        ((and (integer? a) (integer? b)) (quotient a b))
        (else (truncate (/ a b)))))
(define (jolt-rem a b)
  (cond ((not (and (number? a) (number? b))) (jolt-num-redo jolt-rem jolt-rem-slow a b))
        ((or (flonum? a) (flonum? b))
         (let ((n (real->flonum a)) (d (real->flonum b)))
           (if (fl= d 0.0) (jolt-div0-throw)
               (let ((q (fl/ n d)))
                 (when (or (nan? q) (infinite? q))
                   (jolt-throw (jolt-host-throwable "java.lang.NumberFormatException"
                                                    "Infinite or NaN")))
                 (fl- n (fl* d (jolt-quot-trunc q)))))))
        ((eqv? b 0) (jolt-div0-throw))
        ((and (integer? a) (integer? b)) (remainder a b))
        (else (- a (* b (truncate (/ a b)))))))
;; quot/rem whose operands the JVM types as primitive longs where jolt's numeric
;; pass does not prove :long (a let-bound literal, (count xs); jolt.passes.numeric
;; jvm-long-expr?): the generic op, but a zero divisor is Java's "/ by zero".
(define-syntax jolt-pquot
  (syntax-rules () ((_ ea eb) (let ((a ea) (b eb)) (if (eq? b 0) (jolt-l-div0-throw) (jolt-quot a b))))))
(define-syntax jolt-prem
  (syntax-rules () ((_ ea eb) (let ((a ea) (b eb)) (if (eq? b 0) (jolt-l-div0-throw) (jolt-rem a b))))))
(define (jolt-mod a b)
  (cond ((not (and (number? a) (number? b))) (jolt-num-redo jolt-mod jolt-mod-slow a b))
        ((and (integer? a) (integer? b) (not (flonum? a)) (not (flonum? b)))
         (if (eqv? b 0) (jolt-div0-throw) (modulo a b)))
        (else
         (let ((m (jolt-rem a b)))
           (if (or (zero? m) (eq? (negative? m) (negative? b))) m (jolt-add2 m b))))))

;; value-position arithmetic (the higher-order forms: (reduce + []), (apply * xs)).
;; Folded through the binary dispatch so contagion/edge rules hold; identities
;; (+)=0 / (*)=1 are exact, matching exact integer arithmetic. The hot path uses
;; the inlined native ops, not these.
;; the exact number an AtomicLong holds; X otherwise
(define (jolt-num-unbox x) x)

;; The one sanctioned way for a numeric shim outside the core (java/bigdec.ss)
;; to extend these hooks — the core owns the hook storage and the op-name
;; contract, the shim hands over (lambda (prev) handler) and never touches a
;; core var directly. Same convention as register-eq-arm!/register-compare-arm!.
;; `handler` must decline operands it can't handle by calling prev.
;;
;; OP NAMING RULE: an op is the runtime var it extends with the `jolt-` prefix
;; stripped, no abbreviating and no dropping the `-slow` suffix — 'add-slow is
;; jolt-add-slow, 'num-cmp-slow is jolt-num-cmp-slow. Nothing here has to be
;; memorized: read off the var name. Registrations are top level, so a name that
;; doesn't follow the rule hits the else below when the shim loads, not later.
;; The vars live in three files; the comments mark where each group is defined.
(define (register-num-arm! op extend)
  (case op
    ;; seq.ss (this file)
    ((add-slow)      (set! jolt-add-slow      (extend jolt-add-slow)))
    ((sub-slow)      (set! jolt-sub-slow      (extend jolt-sub-slow)))
    ((negate-slow)   (set! jolt-negate-slow   (extend jolt-negate-slow)))
    ((abs-slow)      (set! jolt-abs-slow      (extend jolt-abs-slow)))
    ((mul-slow)      (set! jolt-mul-slow      (extend jolt-mul-slow)))
    ((div-slow)      (set! jolt-div-slow      (extend jolt-div-slow)))
    ((quot-slow)     (set! jolt-quot-slow     (extend jolt-quot-slow)))
    ((rem-slow)      (set! jolt-rem-slow      (extend jolt-rem-slow)))
    ((mod-slow)      (set! jolt-mod-slow      (extend jolt-mod-slow)))
    ((num-cmp-slow)  (set! jolt-num-cmp-slow  (extend jolt-num-cmp-slow)))
    ((num-unbox)     (set! jolt-num-unbox     (extend jolt-num-unbox)))
    ((num-count)     (set! jolt-num-count     (extend jolt-num-count)))
    ((inc-slow)      (set! jolt-inc-slow      (extend jolt-inc-slow)))
    ((dec-slow)      (set! jolt-dec-slow      (extend jolt-dec-slow)))
    ((zero?-slow)    (set! jolt-zero?-slow    (extend jolt-zero?-slow)))
    ((pos?-slow)     (set! jolt-pos?-slow     (extend jolt-pos?-slow)))
    ((neg?-slow)     (set! jolt-neg?-slow     (extend jolt-neg?-slow)))
    ;; predicates.ss
    ((decimal?)      (set! jolt-decimal?      (extend jolt-decimal?)))
    ((num-equiv-slow) (set! jolt-num-equiv-slow (extend jolt-num-equiv-slow)))
    ;; converters.ss
    ((double-slow)   (set! jolt-double-slow   (extend jolt-double-slow)))
    ((float-slow)    (set! jolt-float-slow    (extend jolt-float-slow)))
    ((cast-truncate-slow) (set! jolt-cast-truncate-slow (extend jolt-cast-truncate-slow)))
    ((integral-value-slow) (set! jolt-integral-value-slow (extend jolt-integral-value-slow)))
    ((long-cast-slow) (set! jolt-long-cast-slow (extend jolt-long-cast-slow)))
    (else (error 'register-num-arm!
                 "unknown numeric extension point (an op is its jolt- var minus the prefix)"
                 op))))
;; (+ x)/(* x) return x but still type-check it. nil passes: the reference casts
;; the lone operand to Number, and null passes any cast.
(define (jolt-num-check1 x)
  (if (or (number? x) (jolt-nil? x) (jolt-num-slow? x)) x (jolt-num-cast-throw x)))
(define jolt-add
  (jolt-register-variadic-literal! 0
    (lambda xs
      (let ((bs (boxed-rest-seq xs)))
        (if bs
            (let ((s (jolt-seq bs)))
              (cond ((jolt-nil? s) 0)
                    ((rest-seq-empty? s) (jolt-num-check1 (seq-first s)))
                    (else (fold-rest-seq jolt-add2 (seq-first s) (seq-more s)))))
            (cond ((null? xs) 0)
                  ((null? (cdr xs)) (jolt-num-check1 (car xs)))
                  (else (fold-left jolt-add2 (car xs) (cdr xs)))))))))
(define (jolt-arity0-throw name)
  (jolt-arity-error-name (string-append "clojure.core/" name) 0))
(define jolt-sub
  (jolt-register-variadic-literal! 0
    (lambda xs
      (let ((bs (boxed-rest-seq xs)))
        (if bs
            (let ((s (jolt-seq bs)))
              (cond ((jolt-nil? s) (jolt-arity0-throw "-"))
                    ((rest-seq-empty? s) (jolt-negate (seq-first s)))
                    (else (fold-rest-seq jolt-sub2 (seq-first s) (seq-more s)))))
            (cond ((null? xs) (jolt-arity0-throw "-"))
                  ((null? (cdr xs)) (jolt-negate (car xs)))
                  (else (fold-left jolt-sub2 (car xs) (cdr xs)))))))))
(define jolt-mul
  (jolt-register-variadic-literal! 0
    (lambda xs
      (let ((bs (boxed-rest-seq xs)))
        (if bs
            (let ((s (jolt-seq bs)))
              (cond ((jolt-nil? s) 1)
                    ((rest-seq-empty? s) (jolt-num-check1 (seq-first s)))
                    (else (fold-rest-seq jolt-mul2 (seq-first s) (seq-more s)))))
            (cond ((null? xs) 1)
                  ((null? (cdr xs)) (jolt-num-check1 (car xs)))
                  (else (fold-left jolt-mul2 (car xs) (cdr xs)))))))))
(define jolt-div
  (jolt-register-variadic-literal! 0
    (lambda xs
      (let ((bs (boxed-rest-seq xs)))
        (if bs
            (let ((s (jolt-seq bs)))
              (cond ((jolt-nil? s) (jolt-arity0-throw "/"))
                    ((rest-seq-empty? s) (jolt-div2 1 (seq-first s)))
                    (else (fold-rest-seq jolt-div2 (seq-first s) (seq-more s)))))
            (cond ((null? xs) (jolt-arity0-throw "/"))
                  ((null? (cdr xs)) (jolt-div2 1 (car xs)))
                  (else (fold-left jolt-div2 (car xs) (cdr xs)))))))))
(define jolt-min
  (jolt-register-variadic-literal! 1
    (lambda (x . xs)
      (let ((bs (boxed-rest-seq xs)))
        (if bs (fold-rest-seq jolt-min2 x bs) (fold-left jolt-min2 x xs))))))
(define jolt-max
  (jolt-register-variadic-literal! 1
    (lambda (x . xs)
      (let ((bs (boxed-rest-seq xs)))
        (if bs (fold-rest-seq jolt-max2 x bs) (fold-left jolt-max2 x xs))))))
;; variadic comparison chains for value position ((apply < xs)).
(define (jolt-cmp-chain op2)
  (jolt-register-variadic-literal! 1
    (lambda (x . xs)
      (let ((bs (boxed-rest-seq xs)))
        (if bs
            ;; short-circuits on the first false, so an unbounded seq that stops
            ;; comparing stops walking — and one that never does still runs flat.
            (let loop ((a x) (s (jolt-seq bs)))
              (cond ((jolt-nil? s) #t)
                    ((op2 a (seq-first s)) (loop (seq-first s) (seq-step s)))
                    (else #f)))
            (let loop ((a x) (rest xs))
              (cond ((null? rest) #t)
                    ((op2 a (car rest)) (loop (car rest) (cdr rest)))
                    (else #f))))))))
(define jolt-lt (jolt-cmp-chain jolt-lt2))
(define jolt-gt (jolt-cmp-chain jolt-gt2))
(define jolt-le (jolt-cmp-chain jolt-le2))
(define jolt-ge (jolt-cmp-chain jolt-ge2))

;; call-position arithmetic: inlined macros with the both-Chez-numbers fast path
;; open-coded; anything else falls to the binary dispatch above — jolt-add2, not
;; the variadic jolt-add, whose rest list cost a Float operand ~10ns a step. Comparisons
;; return a genuine Scheme boolean (the backend's truthy elision relies on it).
(sa-define-sourced-syntax jolt-n+
  (syntax-rules ()
    ((_) 0)
    ((_ a) (jolt-add a))
    ((_ ea eb) (let ((a ea) (b eb))
                 (cond ((and (fixnum? a) (fixnum? b)) (+ a b))
                       ((and (number? a) (number? b))
                        (if (or (flonum? a) (flonum? b)) (fl+ (real->flonum a) (real->flonum b)) (+ a b)))
                       (else (jolt-add2 a b)))))
    ((_ a b c ...) (jolt-n+ (jolt-n+ a b) c ...))))
(sa-define-sourced-syntax jolt-n-
  (syntax-rules ()
    ((_) (jolt-sub))
    ((_ a) (jolt-sub a))
    ((_ ea eb) (let ((a ea) (b eb))
                 (cond ((and (fixnum? a) (fixnum? b)) (- a b))
                       ((and (number? a) (number? b))
                        (if (or (flonum? a) (flonum? b)) (fl- (real->flonum a) (real->flonum b)) (- a b)))
                       (else (jolt-sub2 a b)))))
    ((_ a b c ...) (jolt-n- (jolt-n- a b) c ...))))
(sa-define-sourced-syntax jolt-n*
  (syntax-rules ()
    ((_) 1)
    ((_ a) (jolt-mul a))
    ((_ ea eb) (let ((a ea) (b eb))
                 (if (and (number? a) (number? b))
                     (if (or (flonum? a) (flonum? b))
                         (fl* (real->flonum a) (real->flonum b))
                         (* a b))
                     (jolt-mul2 a b))))
    ((_ a b c ...) (jolt-n* (jolt-n* a b) c ...))))
(sa-define-sourced-syntax jolt-n-div
  (syntax-rules ()
    ((_) (jolt-div))
    ((_ a) (jolt-div a))
    ((_ a b) (jolt-div2 a b))
    ((_ a b c ...) (jolt-n-div (jolt-div2 a b) c ...))))
;; Comparisons test fixnum? first, like jolt-n+ / jolt-n-: the fixnum arm is an inline
;; fx compare, where number? plus generic < left Chez a second type dispatch inside <.
;; Two flonums take an inline fl compare next, so a double does not pay the failed
;; fixnum? test on top of generic <. fl<? and friends answer as < does for every pair
;; of doubles (NaN on either side false, -0.0 = 0.0, infinities ordered); a Float is
;; a jfloat record, not a flonum, and still goes to jolt-lt2.
(define-syntax define-n-cmp
  (syntax-rules ()
    ((_ name fxop flop op op2)
     (sa-define-sourced-syntax name
       (syntax-rules ()
         ((_) (op2))
         ((_ a) (begin a #t))
         ((_ ea eb) (let ((a ea) (b eb))
                      ;; a mixed pair goes through op2, which converts an
                      ;; exact operand meeting a double first (jolt-real-cmp-args)
                      (cond ((fixnum? a)
                             (cond ((fixnum? b) (fxop a b))
                                   ((flonum? b) (flop (fixnum->flonum a) b))
                                   (else (op2 a b))))
                            ((and (flonum? a) (flonum? b)) (flop a b))
                            (else (op2 a b)))))
         ((_ ea eb c (... ...)) (let ((a ea) (b eb))
                                  (and (name a b) (name b c (... ...))))))))))
(define-n-cmp jolt-n<  fx<?  fl<?  <  jolt-lt2)
(define-n-cmp jolt-n>  fx>?  fl>?  >  jolt-gt2)
(define-n-cmp jolt-n<= fx<=? fl<=? <= jolt-le2)
(define-n-cmp jolt-n>= fx>=? fl>=? >= jolt-ge2)
(sa-define-sourced-syntax jolt-n-min
  (syntax-rules ()
    ((_) (jolt-min))
    ((_ a) (jolt-min a))
    ((_ a b) (jolt-min2 a b))
    ((_ a b c ...) (jolt-n-min (jolt-min2 a b) c ...))))
(sa-define-sourced-syntax jolt-n-max
  (syntax-rules ()
    ((_) (jolt-max))
    ((_ a) (jolt-max a))
    ((_ a b) (jolt-max2 a b))
    ((_ a b c ...) (jolt-n-max (jolt-max2 a b) c ...))))
;; inc/dec in call position: open-coded number fast path (generic + promotes past
;; the fixnum boundary, keeps flonum/ratio contagion); anything else falls to the
;; jolt-inc/jolt-dec procedures, which take the other kinds of number.
(sa-define-sourced-syntax jolt-n-inc
  (syntax-rules ()
    ((_ ea) (let ((a ea)) (if (number? a) (+ a 1) (jolt-inc a))))))
(sa-define-sourced-syntax jolt-n-dec
  (syntax-rules ()
    ((_ ea) (let ((a ea)) (if (number? a) (- a 1) (jolt-dec a))))))

;; --- unchecked (Java long) arithmetic: wrap to signed 64 bits ----------------
;; Clojure's unchecked-* (and +/-/* under *unchecked-math*) are long ops that
;; WRAP on overflow; jolt's checked arithmetic is arbitrary-precision. These
;; truncate to the low 64 bits as a two's-complement signed long. Chez fixnums are
;; 61-bit, so wrapping uses bignum bit ops + a mask (no fx fast path). The backend
;; emits the binary jolt-unc* for :long-typed unchecked ops; the variadic
;; clojure.core/unchecked-* fns reduce through them.
(define unc-mask64 #xFFFFFFFFFFFFFFFF)
(define unc-2^63   #x8000000000000000)
(define unc-2^64   #x10000000000000000)
(define unc-neg-2^63 (- unc-2^63))
;; Wrap to a signed 64-bit value. Fast path: an exact integer already in
;; [-2^63, 2^63) is its own wrap — skip the bignum mask, which on Chez (61-bit
;; fixnums) allocates for any value past 2^60. Only an out-of-range result (a
;; multiply overflowing into 128 bits) needs the mask + sign fixup.
;; fixnum? first: a Chez fixnum is 61 bits wide, so it is always inside signed
;; 64-bit range and the bounds compares below — against BIGNUMS on this tower —
;; never needed to run for it. They cost 8 of the 12 ns of an unchecked-add.
(define (jolt-wrap64 x)
  (if (fixnum? x)
      x
      (if (and (exact? x) (integer? x) (>= x unc-neg-2^63) (< x unc-2^63))
          x
          (let ((m (bitwise-and (if (and (number? x) (exact? x) (integer? x)) x (exact (floor x))) unc-mask64)))
            (if (>= m unc-2^63) (- m unc-2^64) m)))))
;; unchecked-* only WRAP long/long math. On the JVM they are Numbers.unchecked_*
;; over Objects, which dispatch by operand category like + does: a Long pair
;; wraps at 64 bits, and anything else is the ordinary op of the wider
;; category. A BigInt operand gives a BigInt ((unchecked-add 9223372036854775808N
;; 1) is 9223372036854775809N, not a wrapped long), a BigDecimal a BigDecimal,
;; a double or Float a double, a ratio a ratio. test.check's rand-double and
;; gen/ratio lean on the double and ratio arms under *unchecked-math*.
;;
;; jolt has one exact integer type and classes an exact integer by its range
;; (protocols.ss): inside signed 64 bits it is a Long, past it a BigInt. So a
;; pair wraps iff both are integers inside that range (unc-long?), and every
;; other pair goes to the checked binary op (jolt-add2 and friends), which
;; already carries the category rules, the BigDecimal and Float hooks, and the
;; JVM's errors for nil and non-numbers.
;; fixnum? first, as everywhere here: it is the whole hot path, and a Chez
;; fixnum (61 bits; 62 on Gambit) is always inside the long range. A bignum asks
;; the host adapter, which on Chez reads the answer off its bigits rather than
;; paying two bignum compares.
(define-syntax unc-long?
  (syntax-rules ()
    ((_ e) (let ((x e))
             (or (fixnum? x)
                 (and (bignum? x) (sa-bignum-s64? x)))))))
;; Two fixnum operands are the whole of the hot path (loop counters, char code
;; points, accumulators). A fixnum is 61 bits on Chez (62 on Gambit), so the sum
;; or difference of two is at most 63 bits: always a signed long, never a wrap,
;; and jolt-wrap64 is skipped for them. Likewise inc, dec and negate of one.
;;
;; Past the fixnum range, every Chez bignum op is a C call, and the exact op
;; followed by jolt-wrap64's compares and mask is three or four of them (#1649).
;; rt.ss binds jolt-s64-{add,sub,mul}-wrap to kernel entries (chez-patches/0008)
;; that return the wrapped result in one; on a stock Chez, and on Gambit, they
;; are #f and the exact op and jolt-wrap64 answer the same value.
;;
;; NAME is the op being defined: an atomic or a proxy of Number is a long pair's
;; operand on the JVM, so it is asked again as the number it stands for.
(define-syntax unc-wide2
  (syntax-rules ()
    ((_ name op checked prim x y)
     (cond ((and (unc-long? x) (unc-long? y))
            (if prim (prim x y) (jolt-wrap64 (op x y))))
           ((and (number? x) (number? y)) (checked x y))
           (else (jolt-num-redo name checked x y))))))
(define (jolt-uncadd2 a b)
  (if (and (fixnum? a) (fixnum? b))
      (+ a b)
      (unc-wide2 jolt-uncadd2 + jolt-add2 jolt-s64-add-wrap a b)))
(define (jolt-uncsub2 a b)
  (if (and (fixnum? a) (fixnum? b))
      (- a b)
      (unc-wide2 jolt-uncsub2 - jolt-sub2 jolt-s64-sub-wrap a b)))
;; Two fixnum factors whose product is plainly inside the fixnum range multiply
;; with no wrap: both under 2^30 in magnitude (the cheapest test, and the usual
;; case), or a flonum estimate of the product under 1e18 (2^60 is 1.15e18, so
;; the estimate's rounding cannot carry a product past it). Every other product
;; goes to the kernel op whole, which answers a fixnum when it still fits, so the
;; exact bignum product is never built. The tests only pick the path: the
;; kernel op is exact for any operands. fxlength would be tighter, but it is a
;; call on Chez, not an inline op, and costs the small product 5 ns.
;; jolt-mul2, not a bare *, for the rest: (* 0 1.5) is an exact 0 on Chez, and
;; the JVM's (unchecked-multiply 0 1.5) is 0.0.
(define (jolt-uncmul2 a b)
  (if (and (fixnum? a) (fixnum? b))
      (if (or (and (fx< -1073741824 a 1073741824) (fx< -1073741824 b 1073741824))
              (fl< (flabs (fl* (fixnum->flonum a) (fixnum->flonum b))) 1e18))
          (* a b)
          (if jolt-s64-mul-wrap (jolt-s64-mul-wrap a b) (jolt-wrap64 (* a b))))
      (unc-wide2 jolt-uncmul2 * jolt-mul2 jolt-s64-mul-wrap a b)))
;; Only a long wraps. The rest is inc, dec and unary minus themselves, which carry the
;; BigDecimal arm and raise for nil and non-numbers as the JVM's do. Minus is no
;; subtraction from 0: that is 0.0 on 0.0, where negate must answer -0.0, and it gives
;; a BigDecimal 0's scale.
(define-syntax define-unc-op1
  (syntax-rules ()
    ((_ (name x) checked plain prim wrapped)
     (define (name x)
       (cond ((fixnum? x) plain)
             ((unc-long? x) (if prim wrapped (jolt-wrap64 plain)))
             ((number? x) (checked x))
             (else (jolt-num-redo1 name checked x)))))))
(define-unc-op1 (jolt-uncinc x) jolt-inc (+ x 1) jolt-s64-add-wrap (jolt-s64-add-wrap x 1))
(define-unc-op1 (jolt-uncdec x) jolt-dec (- x 1) jolt-s64-sub-wrap (jolt-s64-sub-wrap x 1))
(define-unc-op1 (jolt-uncneg x) jolt-negate (- x) jolt-s64-sub-wrap (jolt-s64-sub-wrap 0 x))
;; The -int family is Numbers.unchecked_int_add(int, int) and its siblings: the
;; compiler casts EACH operand to int before the op, and only the op wraps. So
;; (unchecked-add-int 1/2 1/2) is 0 + 0 and (unchecked-add-int 1.5 1.5) is 2.
;;
;; The operand cast is the one the compiler emits for an Object passed where an
;; int is wanted: a checkcast to Number, then RT.intCast(Object) — so nil is a
;; NullPointerException, a char or any other non-Number a ClassCastException,
;; a long outside int range the ArithmeticException "integer overflow", and a
;; value outside long range the IllegalArgumentException jolt-int-cast raises.
;; A ^long operand reaches RT.intCast(long), the same check. Under
;; *unchecked-math* the compiler emits uncheckedIntCast instead, which wraps;
;; the analyzer sends those calls to the -w twins below (clojure.core's
;; __unchecked-*-int natives). The var itself was compiled without it, so a
;; call through the var or apply is always the checked one.
;;
;; Each op keeps a fixnum fast path, and the op bodies are macros so a fast
;; path is one procedure, not three: two int-range fixnums need no cast. The
;; -w twins wrap every fixnum alike (the low 32 bits of a sum, difference or
;; product depend only on the operands' low 32 bits), so theirs is the old
;; fixnum? test; divide and remainder are not like that, and cast first.
(define-syntax unc-int-fx?
  (syntax-rules ()
    ((_ e) (let ((x e)) (and (fixnum? x) (fx>=? x -2147483648) (fx<=? x 2147483647))))))
(define (unc-int-arg x) (jolt-int-cast (jolt-num-check1 x)))
(define (unc-int-arg-w x) (jolt-unchecked-int (jolt-num-check1 x)))
(define-syntax unc-i32
  (syntax-rules ()
    ((_ e) (let* ((r e)
                  (m (if (fixnum? r) (fxand r #xffffffff) (bitwise-and r #xffffffff))))
             (if (fx>=? m #x80000000) (fx- m #x100000000) m)))))
;; Two int-range factors can overflow a fixnum product. The low 32 bits of x*y
;; only need x*(y low 16) plus ((x*(y high)) low 16) shifted up, and every
;; partial product stays a fixnum.
(define-syntax unc-muli
  (syntax-rules ()
    ((_ ea eb) (let ((a ea) (b eb))
                 (unc-i32 (+ (* a (fxand b #xffff))
                             (* (fxand (* a (fxsra b 16)) #xffff) 65536)))))))
;; A zero divisor raises, and MIN_VALUE / -1 is 2^31 here and folds back to
;; MIN_VALUE, as on the JVM.
(define-syntax unc-divi
  (syntax-rules ()
    ((_ ea eb) (let ((a ea) (b eb)) (if (eq? b 0) (jolt-l-div0-throw) (unc-i32 (quotient a b)))))))
(define-syntax unc-remi
  (syntax-rules ()
    ((_ ea eb) (let ((a ea) (b eb)) (if (eq? b 0) (jolt-l-div0-throw) (unc-i32 (remainder a b)))))))
(define-syntax unc-addi (syntax-rules () ((_ a b) (unc-i32 (+ a b)))))
(define-syntax unc-subi (syntax-rules () ((_ a b) (unc-i32 (- a b)))))
(define-syntax unc-inci (syntax-rules () ((_ a) (unc-i32 (+ a 1)))))
(define-syntax unc-deci (syntax-rules () ((_ a) (unc-i32 (- a 1)))))
(define-syntax unc-negi (syntax-rules () ((_ a) (unc-i32 (- a)))))
;; One definer per arity, so a checked op and its wrapping twin share a body.
;; let*, not the call's own argument list: the left operand is cast first, so
;; (unchecked-add-int Long/MAX_VALUE nil) is the overflow, not the NPE.
(define-syntax define-unc-int2
  (syntax-rules ()
    ((_ name fast? cast body)
     (define (name a b)
       (if (and (fast? a) (fast? b))
           (body a b)
           (let* ((x (cast a)) (y (cast b))) (body x y)))))))
(define-syntax define-unc-int1
  (syntax-rules ()
    ((_ name fast? cast body)
     (define (name a)
       (if (fast? a) (body a) (body (cast a)))))))
(define-unc-int2 jolt-uncaddi2 unc-int-fx? unc-int-arg unc-addi)
(define-unc-int2 jolt-uncsubi2 unc-int-fx? unc-int-arg unc-subi)
(define-unc-int2 jolt-uncmuli2 unc-int-fx? unc-int-arg unc-muli)
(define-unc-int2 jolt-uncdivi2 unc-int-fx? unc-int-arg unc-divi)
(define-unc-int2 jolt-uncremi2 unc-int-fx? unc-int-arg unc-remi)
(define-unc-int1 jolt-uncinci unc-int-fx? unc-int-arg unc-inci)
(define-unc-int1 jolt-uncdeci unc-int-fx? unc-int-arg unc-deci)
(define-unc-int1 jolt-uncnegi unc-int-fx? unc-int-arg unc-negi)
;; Any fixnum product is exact, so the -w multiply needs the partial-product
;; trick only for int-range factors; a wider one wraps first.
(define-unc-int2 jolt-uncaddi2w fixnum? unc-int-arg-w unc-addi)
(define-unc-int2 jolt-uncsubi2w fixnum? unc-int-arg-w unc-subi)
(define-unc-int2 jolt-uncmuli2w unc-int-fx? unc-int-arg-w unc-muli)
(define-unc-int2 jolt-uncdivi2w unc-int-fx? unc-int-arg-w unc-divi)
(define-unc-int2 jolt-uncremi2w unc-int-fx? unc-int-arg-w unc-remi)
(define-unc-int1 jolt-uncinciw fixnum? unc-int-arg-w unc-inci)
(define-unc-int1 jolt-uncdeciw fixnum? unc-int-arg-w unc-deci)
(define-unc-int1 jolt-uncnegiw fixnum? unc-int-arg-w unc-negi)
;; the clojure.core/unchecked-* vars are def-var!'d in natives-seq.ss (def-var! is
;; defined after this file loads).

;; --- ^long ops that tolerate a full 64-bit value -----------------------------
;; A ^long is 64-bit but a Chez fixnum is only 61-bit, so the backend's fast fx
;; ops would raise on a value past 2^60 (e.g. a long from the PRNG / wrapping
;; arithmetic). Everything below keeps a ^long correct across its whole range, in
;; one of two ways depending on the op. Macros (define-syntax) so the fast path
;; inlines.
;;
;; Ops whose RESULT can leave the fixnum range even when the operands are inside it
;; (+ - * inc dec) compute generically and bound the result here, throwing
;; ArithmeticException past a true long exactly as the reference does. This is a
;; macro rather than a procedure because it wraps every one of those ops, where a
;; call would cost more than the arithmetic; inlined, the common case is a single
;; fixnum? test, since every fixnum is a long and needs no bounds check.
;; (Wrapping instead of throwing is what unchecked-math is for — see jolt-uncadd2.)
(define l-long-min -9223372036854775808)
(define l-long-max 9223372036854775807)
(define (jolt-l-overflow) (throw-jvm 'ArithmeticException "long overflow"))
(sa-define-sourced-syntax jolt-l-checked
  (syntax-rules ()
    ((_ e) (let ((r e))
             (if (fixnum? r)
                 r
                 (if (and (>= r l-long-min) (<= r l-long-max))
                     r
                     (jolt-l-overflow)))))))

;; The rest — comparisons, quot/rem/mod, min/max — return a fixnum whenever both
;; operands are fixnums, so testing the operands settles it: fx fast path when they
;; are, generic op when they aren't.
(define-syntax define-l-binop
  (syntax-rules ()
    ((_ name fxop genop)
     (sa-define-sourced-syntax name
       (syntax-rules ()
         ((_ a b) (let ((x a) (y b))
                    (if (and (fixnum? x) (fixnum? y)) (fxop x y) (genop x y)))))))))
(define-l-binop jolt-l<  fx<?  <)
(define-l-binop jolt-l<= fx<=? <=)
(define-l-binop jolt-l>  fx>?  >)
(define-l-binop jolt-l>= fx>=? >=)
(define-l-binop jolt-l=  fx=?  =)
(define-l-binop jolt-l-min fxmin min)
(define-l-binop jolt-l-max fxmax max)
;; The division ops test the divisor too: Chez's fx ops raise their own
;; condition on a zero, where each of these raises the JVM's message. quot and
;; rem over primitive longs are Java's / and %; mod is a clojure.core fn taking
;; Objects, so its zero goes through Numbers' "Divide by zero" even on longs;
;; Math.floorMod is Java's again.
(define-syntax define-l-divop
  (syntax-rules ()
    ((_ name fxop genop div0)
     (sa-define-sourced-syntax name
       (syntax-rules ()
         ((_ a b) (let ((x a) (y b))
                    (if (and (fixnum? x) (fixnum? y) (not (eq? y 0)))
                        (fxop x y)
                        (if (eqv? y 0) (div0) (genop x y))))))))))
(define-l-divop jolt-l-quot fxquotient quotient jolt-l-div0-throw)
(define-l-divop jolt-l-rem  fxremainder remainder jolt-l-div0-throw)
;; ...and over a long the JVM holds boxed (jolt.passes.numeric boxed-long-ops), where
;; they are Numbers.quotient(Object, Object) and Numbers.remainder.
(define-l-divop jolt-l-quot-boxed fxquotient quotient jolt-div0-throw)
(define-l-divop jolt-l-rem-boxed  fxremainder remainder jolt-div0-throw)
(define-l-divop jolt-l-mod  fxmodulo modulo jolt-div0-throw)
(define-l-divop jolt-l-floor-mod fxmodulo modulo jolt-l-div0-throw)
;; java.lang.Math over proven-:long operands (jolt.passes.numeric math-lng-ops).
;; Most members reuse the ops above — Math.floorMod IS Scheme's modulo, and the
;; Exact family is the checked +/-/* whose overflow arm raises ArithmeticException,
;; which is what Math.addExact does. Two need their own name.
;;
;; Math.floorDiv is FLOOR division, where quotient above truncates toward zero:
;; (Math/floorDiv -7 2) is -4 and (quot -7 2) is -3. Built from quotient and
;; remainder rather than Chez's `div`, so the same definition compiles into the
;; Gambit unit (which includes this file and shims the fx spellings to generic
;; arithmetic) with no new shim.
(define (jolt-floor-quotient a b)
  (when (eqv? b 0) (jolt-l-div0-throw))
  (let ((q (quotient a b)))
    (cond ((and (not (eqv? 0 (remainder a b)))
                (if (negative? b) (positive? a) (negative? a)))
           (- q 1))
          ((eqv? q 9223372036854775808) -9223372036854775808)     ; Long.MIN_VALUE / -1 wraps
          (else q))))
;; Math.abs. Deliberately the generic `abs`, not fxabs: a :long is only promised
;; to be within the 64-bit range, not Chez's 61-bit fixnum range (jolt-l-checked
;; accepts the wider one), and fxabs additionally raises on the most-negative
;; fixnum. The win here is against host-static-call's string-keyed method lookup,
;; beside which fixnum-vs-generic abs is noise. Named (and jolt- prefixed) so the
;; emitted head cannot be shadowed by a user local.
;; Math.abs(long) wraps: Long.MIN_VALUE, the one long whose absolute value is
;; not a long, is its own.
(sa-define-sourced-syntax jolt-l-abs
  (syntax-rules () ((_ a) (let ((r (abs a)))
                            (if (eqv? r 9223372036854775808) -9223372036854775808 r)))))
;; Math.pow over proven doubles. Java's pow is not C's: a NaN exponent is NaN
;; even for a base of 1.0, and so is a base of magnitude 1.0 to an infinite
;; power, where flexpt (C's pow) answers 1.0. Every other special case agrees.
;; An exponent of 2.0 is the one multiply a*a, which is what HotSpot answers:
;; glibc's pow is only within an ulp, so (Math/pow -135965.65000000002 2)
;; came out one ulp above the JVM's, and the multiply is also far cheaper.
(sa-define-sourced-syntax jolt-fl-pow
  (syntax-rules ()
    ((_ ea eb) (let ((a ea) (b eb))
                 (cond ((fl= b 2.0) (fl* a a))
                       ((or (nan? b) (and (infinite? b) (fl= (flabs a) 1.0))) +nan.0)
                       (else (flexpt a b)))))))
(sa-define-sourced-syntax jolt-l-inc (syntax-rules () ((_ a) (jolt-l-checked (+ a 1)))))
(sa-define-sourced-syntax jolt-l-dec (syntax-rules () ((_ a) (jolt-l-checked (- a 1)))))

;; Chez dispatches fixnum-first inside +/-/*, so going generic here costs the
;; dispatch, not boxing.
(sa-define-sourced-syntax jolt-l+ (syntax-rules () ((_ a b) (jolt-l-checked (+ a b)))))
(sa-define-sourced-syntax jolt-l- (syntax-rules () ((_ a b) (jolt-l-checked (- a b)))
                                       ((_ a)   (jolt-l-checked (- a)))))
(sa-define-sourced-syntax jolt-l* (syntax-rules () ((_ a b) (jolt-l-checked (* a b)))))

;; ============================================================================
;; IFn dispatch — the dynamic "value as fn" fallback. A callee that the emitter
;; can't statically resolve to a procedure (a keyword/coll/proc held in a local)
;; routes here. Off the arithmetic/self-recursion hot path by construction.
;; ============================================================================
;; (pred . handler) arms making a host type invocable; handler gets (f args).
(define jolt-invoke-arms '())
(define (register-invoke-arm! pred handler)
  (set! jolt-invoke-arms (cons (cons pred handler) jolt-invoke-arms)))
(define (jolt-invoke-arm-for f)
  (let loop ((as jolt-invoke-arms))
    (cond ((null? as) #f)
          (((caar as) f) (cdar as))
          (else (loop (cdr as))))))

;; prefix arms: predicates consulted BEFORE the built-in cond below, so a later-
;; loaded module folds its dispatch into this single jolt-invoke instead of
;; set!-wrapping it (which cost an extra lambda + rest-list + apply per call).
;; vars.ss registers var-cell? (invoke a var -> invoke its root) and
;; multimethods.ss registers jolt-multifn?. Those types are never raw procedures,
;; so checking them after the procedure? fast path is safe and keeps the hot path
;; (a raw procedure) first. Handler signature: (lambda (f args) ...).
(define jolt-invoke-prefix-arms '())
(define (register-invoke-prefix-arm! pred handler)
  (set! jolt-invoke-prefix-arms (cons (cons pred handler) jolt-invoke-prefix-arms)))
(define (jolt-invoke-prefix-arm-for f)
  (let loop ((as jolt-invoke-prefix-arms))
    (cond ((null? as) #f)
          (((caar as) f) (cdar as))
          (else (loop (cdr as))))))

;; --- arity pre-check: throw typed ArityException BEFORE applying a proc or
;; invokable, so the site is classified structurally, not by matching Chez's
;; error message text after the fact.
;; ArityException names the fn by its class, demunged as Compiler.demunge does
;; (my.ns/mk/fn--123 for a literal in mk, my.ns/f for a defn): host-class.ss
;; procedure-class-name.
(define (jolt-proc-arity-name f)
  (let ((c (procedure-class-name f)))
    (if c (compiler-demunge c) "fn")))
;; ArityException's message, whose count is "> 20" past twenty (CLJ-2739). Its
;; actual and name fields are the count and the name as given.
(define (jolt-arity-message name nargs)
  (string-append "Wrong number of args (" (if (> nargs 20) "> 20" (number->string nargs))
                 ") passed to: " name))
(define (jolt-arity-error-name name nargs)
  (jolt-throw (jolt-host-throwable/detail "clojure.lang.ArityException"
                (jolt-arity-message name nargs) (vector nargs name))))
(define (jolt-arity-detail f nargs) (vector nargs (or (procedure-class-name f) "fn")))
(define (jolt-proc-arity-error f nargs)
  (jolt-throw (jolt-host-throwable/detail "clojure.lang.ArityException"
                (jolt-arity-message (jolt-proc-arity-name f) nargs) (jolt-arity-detail f nargs))))
;; check one-arg-or-two: the common arity rule for keywords, symbols, maps.
;; Macros, not procedures, so the NAME expression — a string-append for a
;; keyword, jolt-class-name for a collection — is evaluated only on the error
;; path; as procedures they built it on every successful call.
(define-syntax jolt-check-arity-1or2
  (syntax-rules ()
    ((_ name nargs)
     (let ((n nargs))
       (unless (or (fx=? n 1) (fx=? n 2))
         (jolt-arity-error-name name n))))))
;; check exactly-one-arg: vectors and sets on the JVM accept exactly 1 arg.
(define-syntax jolt-check-arity-1
  (syntax-rules ()
    ((_ name nargs)
     (let ((n nargs))
       (unless (fx=? n 1)
         (jolt-arity-error-name name n))))))

;; (jolt-nil-invoke-error sig): the NullPointerException for calling nil
;; through the IFn method SIG ("invoke(Object)", "applyTo(clojure.lang.ISeq)").
;; The JVM's helpful-NPE text goes on to name the local the fn came in
;; (because "g" is null); the runtime does not know it, so the message stops
;; at the method, which is also how the JVM words it when there is no local.
(define (jolt-nil-invoke-error sig)
  (jolt-throw (jolt-host-throwable "java.lang.NullPointerException"
                (string-append "Cannot invoke \"clojure.lang.IFn." sig "\""))))
;; IFn's invoke overload for N arguments: N Objects, past twenty the variadic
;; overload's twenty and an Object[] rest.
(define (jolt-ifn-invoke-sig n)
  (let loop ((i (fxmin n 20)) (acc '()))
    (if (fx>? i 0)
        (loop (fx- i 1) (cons "Object" acc))
        (let ((ps (if (fx>? n 20) (append acc '("Object[]")) acc)))
          (string-append "invoke("
                         (if (null? ps) ""
                             (fold-left (lambda (a b) (string-append a ", " b)) (car ps) (cdr ps)))
                         ")")))))
(define (jolt-invoke f . args)
  (cond
    ((procedure? f) (let ((n (length args)))
                      (unless (fxlogbit? n (procedure-arity-mask f))
                        (jolt-proc-arity-error f n))
                      (apply f args)))
    ((jolt-invoke-prefix-arm-for f) => (lambda (h) (h f args)))
    ((keyword? f) (let ((n (length args)))
                    (jolt-check-arity-1or2 (if (keyword-t-ns f) 
                                              (string-append ":" (keyword-t-ns f) "/" (keyword-t-name f))
                                              (string-append ":" (keyword-t-name f)))
                                           n)
                    (apply jolt-get (car args) f (cdr args))))   ; (:k m [d]) -> (get m :k [d])
    ((jolt-symbol? f) (let ((n (length args)))
                        (jolt-check-arity-1or2 "clojure.lang.Symbol" n)
                        (apply jolt-get (car args) f (cdr args))))   ; ('s m [d]) -> (get m 's [d])
    ;; a VECTOR invokes as nth, exactly one arg (a bad index throws, like
    ;; IPersistentVector.invoke); 0 or 2+ args are an ArityException.
    ((pvec? f) (let ((n (length args)))
                 (jolt-check-arity-1 (jolt-class-label f) n)
                 (pvec-nth! f (pvec-key-index! (car args)))))
    ;; a map invokes as get with 1 or 2 args; a set invokes as get with exactly 1.
    ((pmap? f) (let ((n (length args)))
                 (jolt-check-arity-1or2 (jolt-class-label f) n)
                 (apply jolt-get f args)))
    ((pset? f) (let ((n (length args)))
                 (jolt-check-arity-1 (jolt-class-label f) n)
                 (apply jolt-get f args)))
    ;; a transient invokes as its collection does: a vector as nth with exactly
    ;; one arg, a map or set as get with 1 or 2
    ((jolt-transient? f)
     (let ((n (length args)))
       (if (eq? (jolt-transient-shape f) 'vec)
           (begin (jolt-check-arity-1 (jolt-class-label f) n)
                  (jolt-nth f (pvec-key-index! (car args))))
           (begin (jolt-check-arity-1or2 (jolt-class-label f) n)
                  (apply jolt-get f args)))))
    ;; a record/reify implementing clojure.lang.IFn is callable: dispatch to its
    ;; inline `invoke` method with the value itself as the leading `this`.
    ((iface-method f "invoke" #f) => (lambda (m) (apply jolt-invoke m f args)))
    ;; host types registered as callable (promise delivers, …): consulted only
    ;; after every built-in case missed, so the hot dispatch pays nothing.
    ((jolt-invoke-arm-for f) => (lambda (h) (h f args)))
    ;; calling an unbound var (a declared-but-undefined var's root sentinel) is an
    ;; IllegalStateException on the JVM, not a cast error: "Attempting to call
    ;; unbound fn: #'ns/name".
    ((jolt-var-unbound? f)
     (jolt-throw (jolt-host-throwable "java.lang.IllegalStateException"
                  (string-append "Attempting to call unbound fn: #'"
                                 (jolt-var-unbound-ns f) "/" (jolt-var-unbound-name f)))))
    ;; calling nil: the JVM's call goes through a null IFn reference, so it is a
    ;; NullPointerException, never a cast error, naming the invoke overload for
    ;; the arity.
    ((jolt-nil? f) (jolt-nil-invoke-error (jolt-ifn-invoke-sig (length args))))
    ;; calling a non-fn: a ClassCastException naming the operator's CLASS (like
    ;; the JVM's "class clojure.lang.LazySeq cannot be cast to ... IFn" — never
    ;; the value, whose printed form may be unbounded: ((range)) must throw, not
    ;; hang rendering an infinite seq). Thrown via jolt-throw so it is catchable
    ;; and carries the throw-site continuation for a stack trace.
    (else (jolt-throw (jolt-host-throwable "java.lang.ClassCastException"
                        (string-append
                          "class "
                          (guard (e (#t "value"))
                            (let ((c (jolt-class-label f)))
                              (if (string? c) c (jolt-pr-str f))))
                          " cannot be cast to class clojure.lang.IFn"))))))

;; Fixed-arity entry points: the fast path is a raw-procedure application with NO
;; rest-list allocation (the overwhelmingly common case — a compiled call to a
;; clojure.core/app fn). Anything else (a var-cell, multimethod, keyword, map/vec/
;; set callable) delegates to the full variadic jolt-invoke above, which after the
;; prefix-arm collapse is one lambda, one rest-list, no re-apply. The back end
;; picks jolt-invokeN by arg count (N<=4); apply/variadic cases keep jolt-invoke.
;; None of them checks the arity first. Chez's own entry check already refuses
;; a wrong-arity application, and the raw condition it raises -- "incorrect
;; number of arguments" with the count and the procedure as irritants -- is an
;; ArityException by the time any catch or report sees it (host-faults.ss
;; fault-class, and fault-message, which renders the JVM's "Wrong number of
;; args (n) passed to: ns/fn" from those irritants). The pre-check was
;; procedure-arity-mask, an out-of-line library call: ~4 of the ~5.5 ns
;; jolt-invoke-t2 added to every var-routed call (#1713).
;;
;; Past the procedure? test they also answer the LOOKUP-SHAPED callables — a
;; keyword, symbol, map, set or vector in head position — instead of dropping to
;; variadic jolt-invoke. That fallback is expensive out of proportion to what it
;; does: a rest list per call, (length args), an `apply`, and an arity-name string
;; built by jolt-check-arity-1or2 whether or not the arity is wrong. Measured on a
;; 4-key map, (m k) cost 256 ns against 38.5 ns for the (get m k) it decays to,
;; and (k m) with k a LOCAL cost 71 ns against 33 ns for a literal :k head (which
;; the back end lowers straight to jolt-get and never routes here). honeysql's
;; format-dsl walks 92 clauses per format call as (k leftover) and (k
;; @clause-format), so the local-keyword shape is the one that matters.
;;
;; Ordering: these clauses sit ahead of jolt-invoke's prefix arms (var-cell?,
;; jolt-multifn?), which is safe because those arms own RECORD types — a var cell
;; is not a pmap and a multifn is not a keyword — so no predicate here can claim a
;; value a prefix arm would have. Everything else, records/reifies implementing
;; IFn, transients, sorted maps, unbound vars, still falls through unchanged.
;; A multifn is answered here too, by the fixed-arity entry the prefix arm would
;; have chosen, without the rest list and the arm walk that reach it (#1713).
;;
;; Only the arities each type actually accepts are answered here. A vector or set
;; takes exactly one argument and a map or keyword takes one or two, so
;; jolt-invoke2 answers fewer types than jolt-invoke1 and the rest fall through to
;; get their typed ArityException from jolt-invoke, unchanged.
(define (jolt-invoke-t0 f) (if (procedure? f) (f) (jolt-invoke f)))
(define (jolt-invoke-t1 f a)
  (cond
    ((procedure? f) (f a))
    ((jolt-multifn? f) (multifn-dispatch1 f a))
    ((keyword? f) (jolt-get a f))            ; (:k m) -> (get m :k)
    ((pmap? f) (pmap-fast-get f a jolt-nil)) ; (m k)  -> (get m k)
    ((jolt-symbol? f) (jolt-get a f))        ; ('s m) -> (get m 's)
    ;; (v i) -> nth at (.intValue i); an in-range fixnum is read inline
    ((pvec? f) (pvec-ref-or f a (pvec-nth! f (pvec-key-index! a))))
    ((pset? f) (pset-get f a jolt-nil))      ; (s x)  -> (get s x)
    (else (jolt-invoke f a))))
(define (jolt-invoke-t2 f a b)
  (cond
    ((procedure? f) (f a b))
    ((jolt-multifn? f) (multifn-dispatch2 f a b))
    ((keyword? f) (jolt-get a f b))          ; (:k m d) -> (get m :k d)
    ((pmap? f) (jolt-get f a b))             ; (m k d)  -> (get m k d)
    ((jolt-symbol? f) (jolt-get a f b))      ; ('s m d) -> (get m 's d)
    (else (jolt-invoke f a b))))
(define (jolt-invoke-t3 f a b c)
  (cond ((procedure? f) (f a b c))
        ((jolt-multifn? f) (multifn-dispatch3 f a b c))
        (else (jolt-invoke f a b c))))
(define (jolt-invoke-t4 f a b c d) (if (procedure? f) (f a b c d) (jolt-invoke f a b c d)))

;; jolt-invoke0..4: the same calls, from code that is not traced -- clojure.core,
;; the runtime's own Scheme -- calling a fn value that may be. A traced fn's tail
;; call stores its site pair in the slot (vreg 2, rt.ss jolt-vreg-site), and it
;; stands for that fn only while the tail call runs. When the call returns to
;; untraced code, nothing put the slot back, so a throw the caller raised after it
;; (into's conj on a callback's value, swap!'s validator) found the returned
;; callback's pair and either named it as its innermost frame or had to be
;; second-guessed by the report (jolt-gqtdc). So these put the slot back as it was
;; when the call returns: one load before the call and one store after
;; (jolt-site-kept, rt.ss; on a host that records no site it is the call alone). Traced
;; code's non-tail calls restore it themselves (backend site-restore), and every
;; emitted call in tail position must stay a tail call, so the back end emits
;; jolt-invoke-tN there and these only at an untraced non-tail site.
(define (jolt-invoke0 f)
  (if (procedure? f)
      (jolt-site-kept (f))
      (jolt-site-kept (jolt-invoke-t0 f))))
(define (jolt-invoke1 f a)
  (cond
    ((procedure? f)
     (jolt-site-kept (f a)))
    ;; (v i) with an in-range fixnum index can't throw or call out, so it skips
    ;; the site bookkeeping
    ((and (pvec? f) (fixnum? a) (fx>=? a 0) (fx<? a (pvec-cnt f)))
     (pvec-nth-in-range f a))
    ;; a map or a keyword as the fn -- (m k), (map :k xs) -- straight to the
    ;; lookup jolt-invoke-t1 and jolt-get would reach two calls later (#1713)
    ((pmap? f) (jolt-site-kept (pmap-fast-get f a jolt-nil)))
    ((keyword-t? f) (if (pmap? a) (pmap-fast-get a f jolt-nil) (jolt-site-kept (jolt-get a f))))
    (else (jolt-site-kept (jolt-invoke-t1 f a)))))
(define (jolt-invoke2 f a b)
  (cond
    ((procedure? f) (jolt-site-kept (f a b)))
    ((pmap? f) (jolt-site-kept (pmap-fast-get f a b)))
    ((keyword-t? f) (jolt-site-kept (jolt-get a f b)))
    (else (jolt-site-kept (jolt-invoke-t2 f a b)))))
(define (jolt-invoke3 f a b c)
  (if (procedure? f)
      (jolt-site-kept (f a b c))
      (jolt-site-kept (jolt-invoke-t3 f a b c))))
(define (jolt-invoke4 f a b c d)
  (if (procedure? f)
      (jolt-site-kept (f a b c d))
      (jolt-site-kept (jolt-invoke-t4 f a b c d))))

;; ============================================================================
;; chunked-seq accessors — the host side of the Clojure IChunkedSeq contract
;; (chunk-first ++ chunk-rest == the seq). Two chunked shapes share the cseq
;; record: a vector-backed seq (cvec = whole pvec, ci = absolute index, crest #f,
;; rest = next 32-block of cvec) and a ChunkedCons (cvec = standalone chunk pvec,
;; crest = the after-chunk seq). natives-array.ss binds these into clojure.core and
;; the chunk-buffer/chunk/chunk-cons builder API on top of them.
;; ============================================================================
(define seq-chunk-size 32)
;; (chunk-pvec . end-index) for a chunked cell, else #f. A ChunkedCons block is the
;; whole remaining chunk (crest carries what comes after); a vector seq block is the
;; next <=32 elements within cvec.
(define (na-vblock s)
  (and (cseq? s) (cseq-cvec s)
       (let ((v (cseq-cvec s)) (i (cseq-ci s)))
         (cons v (if (cseq-crest s) (pvec-count v) (fxmin (fx+ i seq-chunk-size) (pvec-count v)))))))
;; Clojure's chunked-seq? IS (instance? IChunkedSeq s), so this asks the flavor and
;; not just the representation. Both halves are needed: sk-chunked? says the class
;; claims the interface, na-vblock that this cell can actually produce a block. A
;; sorted coll's seq is vector-backed here (the :seq op materializes the tree) yet is
;; a PersistentTreeMap$Seq, which is no more chunked than the JVM's is — answering
;; true for it made chunked-seq? disagree with instance? on the same value.
;; The flavor test is first: it is a fixnum compare, na-vblock allocates a pair.
(define (na-chunked-seq? x)
  (and (cseq? x) (sk-chunked? (cseq-kind x)) (na-vblock x) #t))
;; clojure.core/chunked-seq?: that, or a type or reify that is an IChunkedSeq, whose
;; own methods the three accessors below call.
(define (jolt-chunked-seq? x)
  (or (na-chunked-seq? x) (and (iface-method x "chunkedFirst" 1) #t)))
;; Copy the block [i, end) straight out of the pvec trie's 32-element leaf node
;; (pv-chunk-for is O(log n)). seq-chunk-size == pv-width and vector-seq blocks are
;; 32-aligned, so a block is exactly one leaf; the rare non-aligned window crossing
;; a leaf boundary falls back to per-index reads. Flattening the whole backing
;; vector per block (pvec-v) made chunk-first O(n), so walking chunk-by-chunk was
;; O(n^2). A ChunkedCons chunk is a small tail-only pvec, so the leaf IS the chunk.
(define (na-chunk-first s)
  (let ((vb (na-vblock s)))
    (if vb
        (let*-values (((pv) (car vb)) ((i) (cseq-ci s)) ((end) (cdr vb)) ((len) (fx- end i))
                      ((node off) (pv-leaf-for pv i)))
          (if (fx<=? (fx+ off len) (vector-length node))
              (make-pvec (vec-copy-range node off (fx+ off len)))
              (let ((out (make-vector len)))
                (let loop ((j 0))
                  (if (fx<? j len)
                      (begin (vector-set! out j (pvec-nth-d pv (fx+ i j) jolt-nil)) (loop (fx+ j 1)))
                      (make-pvec out))))))
        (cond ((iface-method s "chunkedFirst" 1) => (lambda (m) (jolt-invoke m s)))
              (else (jolt-first s))))))               ; eager-buffer fallback
;; chunk-rest / chunk-next: drop the whole current chunk. For a ChunkedCons that is
;; crest (the after-chunk seq); for a vector seq it is the seq at the next block.
(define (na-chunk-rest s)
  (cond
    ;; the rest as it stands, unrealized, as ChunkedCons.chunkedMore hands it
    ;; back: realizing it here read the NEXT chunk before the walk reached it
    ;; (a doseq stopped by :while realized a chunk the JVM never touches)
    ((and (cseq? s) (cseq-crest s))
     (let ((r (cseq-crest s))) (if (jolt-nil? r) jolt-empty-list r)))
    ((na-vblock s) => (lambda (vb)
       (if (fx>=? (cdr vb) (pvec-count (car vb))) jolt-empty-list
           (vec->seq/k (car vb) (cdr vb) (cseq-kind s)))))
    ((iface-method s "chunkedMore" 1) => (lambda (m) (jolt-invoke m s)))
    (else (jolt-rest s))))
(define (na-chunk-next s)
  (cond
    ((and (cseq? s) (cseq-crest s)) (jolt-seq (cseq-crest s)))
    ((na-vblock s) => (lambda (vb)
       (if (fx>=? (cdr vb) (pvec-count (car vb))) jolt-nil
           (vec->seq/k (car vb) (cdr vb) (cseq-kind s)))))
    ((iface-method s "chunkedNext" 1) => (lambda (m) (jolt-invoke m s)))
    (else (jolt-next s))))

;; na-chunk-map-first / na-chunk-filter-first: transform a chunked seq's current
;; block straight out of the source pvec leaf into a fresh chunk pvec, without the
;; intermediate copy na-chunk-first makes (map/filter used to na-chunk-first into a
;; buffer and then re-read it element by element — one wasted pvec alloc + copy per
;; stage per chunk, and for filter also a Scheme list + reverse + list->vector).
;; Leaf resolution mirrors na-chunk-first exactly: one contiguous leaf when the
;; block is 32-aligned, per-index reads for the rare window crossing a leaf.
(define (na-chunk-map-first s g)
  (let*-values (((vb) (na-vblock s)) ((pv) (car vb)) ((i) (cseq-ci s)) ((end) (cdr vb))
                ((len) (fx- end i)) ((out) (make-vector len))
                ((node off) (pv-leaf-for pv i)))
    (if (fx<=? (fx+ off len) (vector-length node))
        (let loop ((j 0))
          (if (fx<? j len)
              (begin (vector-set! out j (jolt-site-kept (g (vector-ref node (fx+ off j))))) (loop (fx+ j 1)))
              (make-pvec out)))
        (let loop ((j 0))
          (if (fx<? j len)
              (begin (vector-set! out j (jolt-site-kept (g (pvec-nth-d pv (fx+ i j) jolt-nil)))) (loop (fx+ j 1)))
              (make-pvec out))))))
;; Returns the kept-elements chunk pvec, or #f when the whole block is rejected
;; (so the caller recurses straight into chunk-rest, emitting no empty cell).
(define (na-chunk-filter-first s tp keep)
  (let*-values (((vb) (na-vblock s)) ((pv) (car vb)) ((i) (cseq-ci s)) ((end) (cdr vb))
                ((len) (fx- end i)) ((out) (make-vector len))
                ((node off) (pv-leaf-for pv i))
                ((aligned?) (fx<=? (fx+ off len) (vector-length node))))
    (let loop ((j 0) (w 0))
      (if (fx<? j len)
          (let ((x (if aligned? (vector-ref node (fx+ off j)) (pvec-nth-d pv (fx+ i j) jolt-nil))))
            (if (eq? keep (tp x))
                (begin (vector-set! out w x) (loop (fx+ j 1) (fx+ w 1)))
                (loop (fx+ j 1) w)))
          (cond ((fx=? w 0) #f)
                ((fx=? w len) (make-pvec out))
                (else (make-pvec (vec-copy-range out 0 w))))))))

;; ============================================================================
;; map / filter / reduce / into / remove + range / take / concat / apply
;; ============================================================================
(define (any-nil? seqs) (and (pair? seqs) (or (jolt-nil? (car seqs)) (any-nil? (cdr seqs)))))
;; An EMPTY seq result is () (jolt-empty-list), NOT nil — Clojure's (map f []) is
;; an empty seq, so (= () (map f [])) is true and (nil? (map f [])) is false.
;; jolt-empty-list seqs back to nil, so it stays a valid lazy-tail terminator for
;; the non-empty case (printing / seq= / reduce all walk via jolt-seq).
;; Single-coll map (core.clj's [f coll] arity). Chunk-preserving: when the source
;; seq is chunked, realize the WHOLE first chunk — apply f to every element eagerly
;; into a fresh chunk — and chunk-cons it onto a lazy map of chunk-rest, so the
;; result is itself a chunked-seq. A non-chunked source maps one element at a time.
(define (map-seq f s)
  ;; g: f itself when it's a raw procedure (the common case), so the per-element
  ;; step is a direct (g x); a wrapper applying jolt-invoke otherwise. Bound once
  ;; per call (a local, not a per-element closure) — chunked map amortizes it
  ;; across a whole 32-element chunk.
  (let ((g (if (procedure? f) f (lambda (x) (jolt-invoke f x)))))
    (cond
      ((jolt-nil? s) jolt-empty-list)
      ((na-chunked-seq? s)
       (cseq-chunked (na-chunk-map-first s g) 0
                     (jolt-make-lazy-src lz-map-chunk f s)))
      (else
       (cseq-lazy (jolt-site-kept (g (seq-first s))) (make-lazy-src lz-map-more f s))))))
(define (map-seq* f seqs)              ; multi-collection map; stops at the shortest
  (if (any-nil? seqs) jolt-empty-list
      (cseq-lazy (apply jolt-invoke f (map seq-first seqs))
                 (make-lazy-src lz-mapN-more f seqs))))
;; map is fully lazy: Clojure's (map f coll) is a LazySeq whose body — including
;; (f (first coll)) — runs only when forced, so a side-effecting f does not fire
;; at construction. Wrap the (eager-headed) map-seq in a lazy-seq node; forcing it
;; once yields the cseq chain, which then iterates with no per-element overhead.
;; jolt-seq coerces map-seq's result (cseq | jolt-empty-list) to cseq | nil, the
;; contract force-lazyseq relies on (see jolt-rest).
(define lz-map1
  (register-lazy-src! 'map1 (lambda (f coll) (jolt-seq (map-seq f (jolt-seq coll))))))
(define lz-mapN
  (register-lazy-src! 'mapN (lambda (f colls) (jolt-seq (map-seq* f (map jolt-seq colls))))))
(define (jolt-map f . colls)
  (if (null? (cdr colls))
      (jolt-make-lazy-src lz-map1 f (car colls))
      (jolt-make-lazy-src lz-mapN f colls)))

;; Chunk-preserving, like core.clj filter: a chunked source has pred applied to the
;; whole chunk, the kept elements packed into a fresh (possibly smaller) chunk, and
;; that chunk-cons'd onto a lazy filter of chunk-rest. An all-rejected chunk emits
;; no empty cell — it recurses straight into chunk-rest (chunk-cons of an empty
;; chunk == its rest). A non-chunked source filters one element at a time.
(define (filter-seq pred s keep)
  ;; tp: a per-element test returning a Scheme boolean. pred itself when raw (the
  ;; common case), wrapped in jolt-truthy?; else jolt-invoke then jolt-truthy?.
  ;; Bound once per call, consulted in both loops below.
  (let ((tp (if (procedure? pred)
                (lambda (x) (jolt-truthy? (jolt-site-kept (pred x))))
                (lambda (x) (jolt-truthy? (jolt-invoke1 pred x))))))
    (cond
      ((jolt-nil? s) jolt-empty-list)         ; empty result is () (see map-seq)
      ((na-chunked-seq? s)
       (let ((c (na-chunk-filter-first s tp keep)))
         (if (not c)
             (filter-seq pred (jolt-seq (na-chunk-rest s)) keep)
             (cseq-chunked
              c 0
              (jolt-make-lazy-src (if keep lz-filter-chunk lz-remove-chunk) pred s)))))
      (else
       (let walk ((s s))
         (cond ((jolt-nil? s) jolt-empty-list)
               ((eq? keep (tp (seq-first s)))
                (cseq-lazy (seq-first s)
                           (make-lazy-src (if keep lz-filter-more lz-remove-more) pred s)))
               (else (walk (seq-step s)))))))))
;; filter/remove are fully lazy (LazySeq): defer the predicate and the source seq
;; until forced, like Clojure. (lazy-seq* = a 0-arg lazy node coercing to cseq|nil.)
(define lz-filter
  (register-lazy-src! 'filter (lambda (pred coll) (jolt-seq (filter-seq pred (jolt-seq coll) #t)))))
(define lz-remove
  (register-lazy-src! 'remove (lambda (pred coll) (jolt-seq (filter-seq pred (jolt-seq coll) #f)))))
(define (jolt-filter pred coll) (jolt-make-lazy-src lz-filter pred coll))
(define (jolt-remove pred coll) (jolt-make-lazy-src lz-remove pred coll))

;; ---- reduce and `reduced` ---------------------------------------------------
;; The contract every fold here keeps, and the JVM's: only what f RETURNS is a
;; stop. The accumulator a caller hands in -- reduce's init, the first element a
;; no-init reduce starts from -- is data, and reaches f as it is, a Reduced
;; included; an empty source answers it untouched. So each loop steps first and
;; tests that step's answer, and none tests the accumulator it was entered with.
;; A Reduced is unwrapped once, by the fold that saw f return it.
;;
;; Two kinds of fold follow. A full fold (reduce-seq, reduce-list,
;; reduce-iterator, reduce-string) answers reduce's value. A partial fold
;; (vec-reduce, and the map/vector reduce-kv walks below) answers RAW: a Reduced
;; f returned comes back still wrapped, so a caller that continues past it (a
;; ChunkedCons's rest, a trie's next node) can see the stop. A partial fold
;; entered with a Reduced on an empty range answers that same Reduced, which f
;; never returned; a caller that unwraps its answer must answer init itself for
;; an empty range (reduce-finish).
(define-syntax reduce-finish
  (syntax-rules ()
    ((_ empty? init raw) (if empty? init (let ((r raw)) (if (jolt-reduced? r) (jolt-reduced-val r) r))))))
;; One step: a procedure is called directly, any other IFn through invoke.
(define-syntax reduce-step
  (syntax-rules ()
    ((_ direct? f acc x) (if direct? (jolt-site-kept (f acc x)) (jolt-invoke2 f acc x)))))
;; (reduce + init v) / (reduce * init v): f is the core var's own procedure, a
;; variadic lambda, so every step built a rest list to add two numbers -- 12 ns an
;; element. Step with the open-coded two-operand form a compiled (+ acc x) uses
;; instead; it falls to jolt-add2 / jolt-mul2 for anything that isn't a number
;; (a Reduced init included), so the answers and the errors are the same.
;; Neither can return a `reduced`, so nothing is tested.
(define-syntax vec-reduce-arith
  (syntax-rules ()
    ((_ op acc v start n)
     (let outer ((i start) (acc acc))
       (if (fx>=? i n)
           acc
           (let*-values (((chunk offset) (pv-leaf-for v i))
                         ((clen) (vector-length chunk)))
             (let inner ((j offset) (k i) (acc acc))
               (if (fx>=? j clen)
                   (outer k acc)
                   (inner (fx+ j 1) (fx+ k 1) (op acc (vector-ref chunk j)))))))))))
;; The step's call form is fixed per expansion, so each loop tests nothing per
;; element but the step's answer.
(define-syntax vec-reduce-general
  (syntax-rules ()
    ((_ direct? f acc v start n)
     (let outer ((i start) (a acc))
       (if (fx>=? i n)
           a
           (let*-values (((chunk offset) (pv-leaf-for v i))
                         ((clen) (vector-length chunk)))
             (let inner ((j offset) (k i) (a a))
               (if (fx>=? j clen)
                   (outer k a)
                   (let ((r (reduce-step direct? f a (vector-ref chunk j))))
                     (if (jolt-reduced? r) r (inner (fx+ j 1) (fx+ k 1) r)))))))))))
;; A vector's backing store by index from element START, no per-element seq
;; cells: the chunked-seq fast path. A partial fold (above).
(define (vec-reduce f acc v start)
  (let ((n (pvec-count v)))
    (cond
      ((eq? f jolt-add) (vec-reduce-arith jolt-n+ acc v start n))
      ((eq? f jolt-mul) (vec-reduce-arith jolt-n* acc v start n))
      ((procedure? f) (vec-reduce-general #t f acc v start n))
      (else (vec-reduce-general #f f acc v start n)))))
(define (reduce-seq f acc s)
  ;; direct? is bound once (a boolean, no allocation) and consulted in the
  ;; non-chunked step so a raw fn steps with (f acc x) instead of jolt-invoke.
  ;; The chunked branch already hoists via vec-reduce.
  (let ((direct? (procedure? f)))
    (let rec ((acc acc) (s s))
      (cond
        ((jolt-nil? s) acc)
        ;; a chunked seq reduces its chunk pvec directly, in a tight loop. A vector seq
        ;; (crest #f) reduces the whole backing vector and is then done; a ChunkedCons
        ;; reduces this chunk and continues into its after-chunk rest. A seq is never
        ;; empty, so the chunk runs f at least once and a Reduced it answers is f's.
        ((and (cseq? s) (cseq-cvec s))
         (let ((acc2 (vec-reduce f acc (cseq-cvec s) (cseq-ci s))))
           (cond ((jolt-reduced? acc2) (jolt-reduced-val acc2))
                 ((cseq-crest s) (rec acc2 (jolt-seq (cseq-crest s))))
                 (else acc2))))
        ;; an array's seq reduces the rest of its array in place (seq-first above)
        ((and (cseq? s) (array-cells-kind? (cseq-kind s)))
         (array-cells-reduce f acc (cseq-head s) (cseqn-cnt s)))
        ;; Step first, and realize the rest only once the step is known not to
        ;; have stopped the reduction: the JVM's internal-reduce calls f, checks
        ;; reduced?, and only then calls next, so a lazy source is realized no
        ;; further than the element f stopped on (or threw on). As rec's argument
        ;; the rest was realized before f even ran.
        (else
         (let ((acc2 (reduce-step direct? f acc (if (cseq? s) (cseq-head s) (seq-first s)))))
           (if (jolt-reduced? acc2)
               (jolt-reduced-val acc2)
               (rec acc2 (seq-step s)))))))))
;; A program's impl of a clojure.core.protocols reduce protocol for COLL, or #f
;; where core's own reduction is the one to run: a record, deftype or reify's own,
;; or one extended to a host class or interface COLL is an instance of. Each hook
;; is #f, one test per reduce, until a program registers such an impl; then
;; protocols.ss sets it (note-reduce-impl!). A vector always reduces natively, and
;; a host without the protocol layer consults none.
(define jolt-reduce-ext #f)
(define jolt-reduce-kv-ext #f)
(define-syntax user-coll-reduce
  (syntax-rules () ((_ coll) (and jolt-reduce-ext (jolt-reduce-ext coll)))))
(define-syntax user-kv-reduce
  (syntax-rules () ((_ coll) (and jolt-reduce-kv-ext (jolt-reduce-kv-ext coll)))))
;; IReduceInit without IReduce or Iterable: a no-init reduce has nothing to
;; drive it. The JVM's CollReduce arm for IReduceInit casts to IReduce here, so
;; the answer is that ClassCastException. A record is Iterable as a map.
(define (reduce-init-only? coll)
  (cond ((jrec? coll)
         (and (not (jrec-record? coll))
              (jrec-declares? coll "clojure.lang.IReduceInit")
              (not (jrec-declares? coll "java.lang.Iterable"))))
        ((jreify? coll)
         (let ((ps (jreify-protos coll)))
           (and (memp (lambda (p) (proto-class-match? p "clojure.lang.IReduceInit")) ps)
                (not (memp (lambda (p) (proto-class-match? p "java.lang.Iterable")) ps))
                #t)))
        (else #f)))
;; A host collection that hands its elements out as a list (the java.util views,
;; jutil-views.ss) reduces over that list directly rather than through a seq of
;; it, as a Java Iterable reduces over its iterator. #f until a host sets it.
(define jolt-reduce-elems-hook #f)
;; A fail-fast java.util collection (one that keeps a modCount) reduces over its
;; own iterator, hasNext / next per element, as clojure.core.protocols'
;; iter-reduce does on the JVM, so a change the reducing fn makes is the next
;; next()'s ConcurrentModificationException. So does a type of the program's that
;; is an Iterable (records-dispatch.ss iterable-stepper), one that is Seqable too
;; included. The hook answers a stepper — a procedure that runs hasNext / next
;; once and answers the element or reduce-iter-done — or #f. #f until a host sets
;; it.
(define jolt-reduce-iter-hook #f)
(define reduce-iter-done (list 'reduce-iter-done))
(define (reduce-iterator f acc step)
  (let ((direct? (procedure? f)))
    (let rec ((acc acc))
      (let ((x (step)))
        (if (eq? x reduce-iter-done)
            acc
            (let ((r (reduce-step direct? f acc x)))
              (if (jolt-reduced? r) (jolt-reduced-val r) (rec r))))))))
(define (reduce-list f acc xs)
  (let ((direct? (procedure? f)))
    (let rec ((acc acc) (xs xs))
      (if (null? xs)
          acc
          (let ((r (reduce-step direct? f acc (car xs))))
            (if (jolt-reduced? r) (jolt-reduced-val r) (rec r (cdr xs))))))))

;; Read the same characters as str->seq without allocating or forcing its cells.
(define (reduce-string f init s)
  (let ((n (string-length s)) (direct? (procedure? f)))
    (let loop ((i 0) (acc init))
      (if (fx=? i n)
          acc
          (let ((r (reduce-step direct? f acc (string-ref s i))))
            (if (jolt-reduced? r) (jolt-reduced-val r) (loop (fx+ i 1) r)))))))

(define jolt-reduce
  (case-lambda
    ((f coll)
     ;; IReduce first: a deftype/reify DECLARING clojure.lang.IReduce drives the
     ;; no-init reduction, like the JVM's instanceof-IReduce check. The check is
     ;; interface-scoped, not method-name-scoped: Eduction declares only
     ;; IReduceInit and its one reduce method takes an init, so driving it from
     ;; here would pass the wrong arity — it seqs instead, as on the JVM.
     ;; Then, as the JVM's coll-reduce, a user type's own CollReduce impl, and
     ;; an IReduceInit with nothing else to reduce it by refuses.
     (cond
       ;; a plain defrecord reduces its entries (records-coll.ss jrec-plain?):
       ;; it declares none of IReduce, CollReduce or IReduceInit, though an
       ;; interface it implements may have been extended to CollReduce
       ((and (jrec? coll) (jrec-plain? coll) (not (user-coll-reduce coll)))
        (let ((es (jrec-plain-entries coll)))
          (if (null? es) (jolt-invoke f) (reduce-list f (car es) (cdr es)))))
       ;; The method's answer is reduce's, a Reduced included, as the JVM's
       ;; (.reduce ^IReduce coll f) hands it back: a transducer step running an
       ;; inner reduce relies on that Reduced reaching the outer reduction.
       ((and (declares-ireduce? coll) (iface-method coll "reduce" 2))
        => (lambda (m) (jolt-invoke m coll f)))
       ((user-coll-reduce coll) => (lambda (m) (jolt-invoke m coll f)))
       ((reduce-init-only? coll) (jolt-cast-throw coll "clojure.lang.IReduce"))
       ((and jolt-reduce-iter-hook (jolt-reduce-iter-hook coll))
        => (lambda (step) (let ((x (step)))
                            (if (eq? x reduce-iter-done) (jolt-invoke f) (reduce-iterator f x step)))))
       ((and jolt-reduce-elems-hook (jolt-reduce-elems-hook coll))
        => (lambda (xs) (if (null? xs) (jolt-invoke f) (reduce-list f (car xs) (cdr xs)))))
       (else (let ((s (jolt-seq coll)))
               (if (jolt-nil? s) (jolt-invoke f)          ; (reduce f []) -> (f)
                   (reduce-seq f (seq-first s) (seq-step s)))))))
    ((f init coll)
     ;; IReduceInit: a deftype/record OR reify with its own `reduce` method drives
     ;; the reduction, e.g. (reduce f init (reify clojure.lang.IReduceInit
     ;; (reduce [_ f i] ...))) or the same on a deftype. Its answer, a Reduced
     ;; included, is reduce's, as with IReduce above.
     (cond
       ((and (pvec? coll) (eq? f jolt-conj!) (transient-pvec-inserter init))
        => (lambda (insert!) (insert! init coll)))
       ((and (string? coll) (not (user-coll-reduce coll))) (reduce-string f init coll))
       ((and (jrec? coll) (jrec-plain? coll) (not (user-coll-reduce coll))) (reduce-list f init (jrec-plain-entries coll)))
       ((iface-method coll "reduce" 3)
        => (lambda (m) (jolt-invoke m coll f init)))
       ((user-coll-reduce coll) => (lambda (m) (jolt-invoke m coll f init)))
       ((and jolt-reduce-iter-hook (jolt-reduce-iter-hook coll)) => (lambda (it) (reduce-iterator f init it)))
       ((and jolt-reduce-elems-hook (jolt-reduce-elems-hook coll)) => (lambda (xs) (reduce-list f init xs)))
       (else (reduce-seq f init (jolt-seq coll)))))))

;; reduce asking no protocol, only the source's own reduce method: what set folds
;; with (the reference's reduce1) and what CollReduce's defaults run, so that a
;; type's impl can call one without coming back to itself.
(define jolt-reduce1
  (case-lambda
    ((f coll)
     (if (and (user-coll-reduce coll) (not (declares-ireduce? coll)))
         (let ((s (jolt-seq coll)))
           (if (jolt-nil? s) (jolt-invoke f) (reduce-seq f (seq-first s) (seq-step s))))
         (jolt-reduce f coll)))
    ((f init coll)
     (if (and (user-coll-reduce coll) (not (iface-method coll "reduce" 3)))
         (reduce-seq f init (jolt-seq coll))
         (jolt-reduce f init coll)))))

;; Fold through a transient so a pvec/pmap/pset target is built in O(n): a
;; persistent pvec-conj copies its whole backing vector each step, making a naive
;; fold O(n^2) (and into/vec/mapv/filterv all route here). A target with no
;; transient (a list, a sorted coll, nil) is folded with jolt-conj a step at a time.
;; Does v declare clojure.lang.IReduce (the no-init interface)? A deftype's
;; declared interfaces sit in the class graph; a reify's ride on the instance.
(define (declares-ireduce? v)
  (cond ((jrec? v) (jrec-declares? v "clojure.lang.IReduce"))
        ((jreify? v)
         (and (memp (lambda (p) (proto-class-match? p "clojure.lang.IReduce"))
                    (jreify-protos v))
              #t))
        (else #f)))
;; into is reduce, as on the JVM: (reduce conj to from), or through a transient
;; for an editable target. So its answer is reduce's, a Reduced included: a
;; source driving its own reduce (IReduceInit) may hand one back, and an empty
;; source hands back a Reduced `to`. The transient path's persistent! refuses a
;; Reduced with the JVM's ClassCastException.
;;
;; A host-internal gather (a sorted bulk load) folds with an fn that never
;; returns a Reduced, so it has no reduce answer to hand back: a source's own
;; reduce that answers one anyway is unwrapped to the accumulator it holds.
(define (fold-gather f acc from)
  (let ((r (jolt-reduce f acc from)))
    (if (jolt-reduced? r) (jolt-reduced-val r) r)))
;; The conj an into folds with onto a non-editable TO, and the finish that
;; completes the collection it built. The JVM's conj carries the accumulator's
;; meta at every step and the fold answers as it ends. When TO has no meta
;; nothing conj builds from it has any, so the raw conj is the same. When it
;; has, the meta is carried once, onto the finished collection: that is the
;; fold's answer for every source except one that drives its own reduce, which
;; can answer something else (a Reduced it builds), so that one folds with
;; conj's own carry. Into nil starts a list at the first conj.
(define (into-conj-onto-nil acc x) (jolt-conj1 (if (jolt-nil? acc) jolt-empty-list acc) x))
(define (into-conj-step to from)
  (cond ((jolt-nil? to) (values into-conj-onto-nil values))
        ((jolt-nil? (jolt-meta to)) (values jolt-conj1 values))
        ((or (iface-method from "reduce" 3) (user-coll-reduce from)) (values jolt-conj2 values))
        (else (values jolt-conj1 (lambda (c) (meta-carry-conj to c))))))
;; --- the functional transient ----------------------------------------------
;; A fold that can run user code (a lazy seq's fn, a source's own reduce, a
;; transducer step) can capture a continuation there, and resuming it must see
;; the output as it was at capture time, even after the fold has returned
;; (trace-smoke.sh re-entry). A real transient cannot give that: the resumed
;; fold would conj! onto output the first pass already extended, or onto one
;; persistent! closed. Where user code is handed the accumulator (a source's own
;; reduce gets it as init, a transducer step as its acc), it is this one: a
;; jolt-transient of kind fun, whose every op answers a new transient and never
;; changes the one it was given. That is a transient by the JVM's contract (an
;; op's return value is the one to use), so code that uses one as the JVM's
;; behaves the same, and each resumed branch holds its own.
;;
;; Two states. Pending (N > 0): BUF holds the N-1 things the fold's own step
;; pushed so far as a runs list (below), newest first, and ORD a fun-mat. Its
;; PROC builds the value from a base coll and that list, and its INIT is the
;; first base, an empty coll of the value's shape (or into's target): a push is
;; a cons, so a fold nobody else touches costs that. Built (N 0): BUF holds a
;; persistent coll and ORD #f. Any op or read (a conj! included) builds a pending one in place first
;; (fun-coll!): both states hold the same value, so every holder still sees what
;; it saw, and from then on the fold steps as the JVM's does, on that coll.
;; persistent! never closes one, so a resumed branch can finish again.
;;
;; A map or set can come out far smaller than its source (a long lazy seq of few
;; keys), and the JVM's fold holds no more than the value. So a fun-mat with a
;; BATCH flushes: once more things are pending than fun-limit allows, the
;; next push builds the base with PROC, which makes and closes a transient of
;; its own and runs no user code but the keys' hash and equality, and starts a
;; new list on it. A pending transient keeps that base in its ACTIVE field (#t
;; while it is INIT), which is truthy either way, as an active transient's is.
;; The flush makes a new transient and changes no other, so a resumed branch
;; still holds its own.
;;
;; What a fold gathers is a RUNS list, newest first: elements, and seq-runs, V
;; from index I to its end. An element is a cons as it arrives, and every 32
;; become a leaf-run, a fresh leaf that never changes (seal-run), so what is held
;; is a vector's leaves rather than a cons an element, and an empty vector
;; target takes those leaves as they are. A source's chunk is copied: resuming a
;; continuation captured as map filled it fills it again. A map's fold packs its
;; runs (pack-pairs) as k0 v0 k1 v1 ..., which lets the entries go.
(define-record-type seq-run (fields v i) (nongenerative jolt-seq-run-v3))
(define-record-type leaf-run (fields v) (nongenerative jolt-leaf-run-v1))
(define-record-type pair-run (fields kvs) (nongenerative jolt-pair-run-v1))
;; the first N of XS, newest first, as a vector oldest first
(define (elems->vector xs n)
  (let ((v (make-vector n)))
    (let loop ((xs xs) (i (fx- n 1)))
      (if (fx<? i 0)
          v
          (begin (vector-set! v i (car xs)) (loop (cdr xs) (fx- i 1)))))))
;; RUNS with its first 32, all elements, as one run
(define (seal-run runs pack)
  (cons (pack-run pack (make-leaf-run (elems->vector runs pv-width))) (list-tail runs pv-width)))
(define (pack-run pack r) (if pack (pack r) r))
(define (run-count r)
  (cond ((seq-run? r) (fx- (pvec-cnt (seq-run-v r)) (seq-run-i r)))
        ((leaf-run? r) pv-width)
        (else 1)))
;; The leaf R is, a full one (or, with SHORT?, one of any length), for a vector
;; to keep, or #f.
(define (run-leaf r short?)
  (cond ((leaf-run? r) (leaf-run-v r))
        ((seq-run? r)
         (let* ((v (seq-run-v r)) (n (pvec-cnt v)) (leaf (pvec-tail v)))
           (and (fx=? (seq-run-i r) 0) (fx=? n (vector-length leaf))
                (or short? (fx=? n pv-width))
                (sa-vector-copy leaf))))
        (else #f)))
;; R, or its elements as a pair-run when each is an entry as [k v] is one
(define (pack-pairs r)
  (let ((v (cond ((leaf-run? r) (leaf-run-v r))
                 ((and (fx=? (seq-run-i r) 0)
                       (fx=? (pvec-cnt (seq-run-v r)) (vector-length (pvec-tail (seq-run-v r)))))
                  (pvec-tail (seq-run-v r)))
                 (else #f))))
    (if (not v)
        r
        (let* ((n (vector-length v)) (kvs (make-vector (fx* 2 n))))
          (let loop ((i 0))
            (if (fx=? i n)
                (make-pair-run kvs)
                (let ((x (vector-ref v i)))
                  (if (and (pvec? x) (fx=? (pvec-cnt x) 2) (fx=? (vector-length (pvec-tail x)) 2))
                      (begin (vector-set! kvs (fx* 2 i) (vector-ref (pvec-tail x) 0))
                             (vector-set! kvs (fx+ (fx* 2 i) 1) (vector-ref (pvec-tail x) 1))
                             (loop (fx+ i 1)))
                      r))))))))
(define (pairs-put! t kvs)
  (let ((n (vector-length kvs)))
    (let loop ((i 0))
      (when (fx<? i n)
        (tmap-put! t (vector-ref kvs i) (vector-ref kvs (fx+ i 1)))
        (loop (fx+ i 2))))))
;; RUNS, newest first, as one flat vector, filled from the back.
(define (runs->vector runs)
  (let* ((n (fold-left (lambda (n r) (fx+ n (run-count r))) 0 runs))
         (out (make-vector n)))
    (let loop ((rs runs) (end n))
      (if (null? rs)
          out
          (let ((r (car rs)))
            (cond
              ((seq-run? r)
               (let* ((v (seq-run-v r)) (cnt (pvec-cnt v)) (at (fx- end (run-count r))))
                 (let copy ((i (seq-run-i r)) (at at))
                   (when (fx<? i cnt)
                     (let-values (((leaf off) (pv-leaf-for v i)))
                       (let ((m (fxmin (fx- (vector-length leaf) off) (fx- cnt i))))
                         (sa-vector-copy-range! out at leaf off (fx+ off m))
                         (copy (fx+ i m) (fx+ at m))))))
                 (loop (cdr rs) at)))
              ((leaf-run? r)
               (let ((at (fx- end pv-width)))
                 (sa-vector-copy-range! out at (leaf-run-v r) 0 pv-width)
                 (loop (cdr rs) at)))
              (else (vector-set! out (fx- end 1) r)
                    (loop (cdr rs) (fx- end 1)))))))))
;; RUNS, newest first, as a fresh vector, made after the fold, so a resumed fold
;; builds its own. Runs that are all full leaves but the newest go in as the
;; trie's own leaves; any others are copied flat and cut up again.
(define (runs->pvec runs)
  (let elems ((rs runs) (k 0))
    (cond
      ((and (pair? rs) (fx<? k pv-width) (not (leaf-run? (car rs))) (not (seq-run? (car rs)))) (elems (cdr rs) (fx+ k 1)))
      (else
       (let* ((run-tail (and (fx=? k 0) (pair? rs) (run-leaf (car rs) #t))))
         (let loop ((rs (if run-tail (cdr rs) rs)) (leaves '()) (n 0))
           (cond
             ((null? rs)
              (let* ((tail (or run-tail (elems->vector runs k))) (n (fx+ n (vector-length tail))))
                (cond ((null? leaves) (mk-pvec n pv-bits pv-empty-node tail #f))
                      ;; elements that ended on a leaf boundary: that leaf is the tail
                      ((fx=? 0 (vector-length tail)) (make-pvec (runs->vector runs)))
                      (else (let-values (((root shift) (pv-build-branches (list->vector leaves))))
                              (mk-pvec n shift root tail #f))))))
             ((run-leaf (car rs) #f)
              => (lambda (leaf) (loop (cdr rs) (cons leaf leaves) (fx+ n pv-width))))
             (else (make-pvec (runs->vector runs))))))))))
;; How many elements may be pending over BASE. A flush copies what it touches of
;; the base, for scattered keys all of it, so one costs up to a build of the
;; base's size: at 4096 and a doubling base, set over 10k distinct elements was
;; 1.4x a single build. The first waits for a batch, and the next ones for eight
;; times the base.
(define fun-batch 32768)
(define (fun-limit base) (fxmax fun-batch (fx* 8 (jolt-count base))))
(define-record-type fun-mat (fields proc init batch pack) (nongenerative jolt-fun-mat-v3))
(define (make-fun-transient coll) (make-jolt-transient 'fun coll 0 #t #f))
(define (make-fun-pending fm) (make-jolt-transient 'fun '() 1 #t fm))
(define (fun-transient? t) (and (jolt-transient? t) (eq? (jolt-transient-kind t) 'fun)))
(define (fun-pending? t) (fx>? (jolt-transient-n t) 0))
(define (fun-pending-value t)
  ((fun-mat-proc (jolt-transient-ord t)) (fun-pending-base t) (jolt-transient-buf t)))
(define (fun-pending-base t)
  (let ((base (jolt-transient-active t)))
    (if (eq? base #t) (fun-mat-init (jolt-transient-ord t)) base)))
(define (fun-coll! t)
  (if (fun-pending? t)
      (let ((c (fun-pending-value t)))
        (jolt-transient-buf-set! t c)
        (jolt-transient-ord-set! t #f)
        (jolt-transient-n-set! t 0)
        (jolt-transient-active-set! t #t)
        c)
      (jolt-transient-buf t)))
(define (fun-conj t x) (make-fun-transient (jolt-conj1 (fun-coll! t) x)))
;; What a transient is a transient OF: vec, map or set, as its kind says, or for
;; a fun one, as its coll (a pending one's INIT) is. #f for anything else.
(define (jolt-transient-shape t)
  (let ((k (jolt-transient-kind t)))
    (if (eq? k 'fun)
        (let ((c (if (fun-pending? t) (fun-mat-init (jolt-transient-ord t)) (jolt-transient-buf t))))
          (cond ((pvec? c) 'vec) ((pset? c) 'set) ((pmap? c) 'map) (else #f)))
        k)))
;; The step of a fold onto a fun transient pending on FM: PUSH makes what an
;; element adds to the pending list; SLOW is the JVM's step, for once user code
;; has touched the accumulator (or swapped in a transient of its own, or
;; something that is none, which SLOW's own op refuses as the JVM's does).
;; (A built one's ORD is #f, so ORD being FM says it is pending on FM.)
(define (fun-step fm push slow)
  (let ((batch (fun-mat-batch fm)) (pack (fun-mat-pack fm)))
    (lambda (acc x)
      (if (and (jolt-transient? acc) (eq? (jolt-transient-ord acc) fm))
          (let ((n (jolt-transient-n acc)))
            (if (and batch (fx>? n batch) (fx>? n (fun-limit (fun-pending-base acc))))
                (make-jolt-transient 'fun (list (push x)) 2 (fun-pending-value acc) fm)
                (let ((runs (cons (push x) (jolt-transient-buf acc))))
                  (make-jolt-transient 'fun (if (fx=? (fxand n pv-mask) 0) (seal-run runs pack) runs) (fx+ n 1)
                                       (jolt-transient-active acc) fm))))
          (slow acc x)))))
;; Fold FROM so, and answer persistent! of what the fold answers: the JVM's
;; finish, which is its ClassCastException for a Reduced or any other answer a
;; source's own reduce gives.
(define (fun-fold from fm push slow)
  (jolt-persistent! (jolt-reduce (fun-step fm push slow) (make-fun-pending fm) from)))
;; A list of elements, newest first, as a fresh vector.
(define (newest-first->pvec xs) (make-pvec (elems->vector xs (length xs))))
;; TO with RUNS (newest first) conj'ed on, built once, when no user code is left
;; to run: a vector as persistent! of a transient over TO builds it, a plain one.
(define (into-items-build to runs)
  (meta-carry to
    (cond ((not (pvec? to)) (into-runs-fold to (reverse runs)))
          ((fx=? (pvec-cnt to) 0) (runs->pvec runs))
          (else (let ((v (runs->vector runs))) (pvec-append-plain to v (vector-length v)))))))
;; into's: the value is TO with the pushed elements conj'ed on, and the step for
;; a touched accumulator is conj!, as the JVM's rf. persistent! of it is into's
;; answer, to's meta included.
(define (into-fun-mat to)
  (make-fun-mat into-items-build to (and (or (pmap? to) (pset? to)) fun-batch) (and (pmap? to) pack-pairs)))
(define (into-fun-identity x) x)
;; A vector's PROC: the pushed runs as a vector (BASE is the empty INIT; a
;; vector keeps every element, so its fun-mat never flushes).
(define (fun-items->pvec base runs) (runs->pvec runs))
;; Does X drive its own reduce (IReduceInit, or a program's CollReduce impl)?
;; Then that reduce, user code, is handed the accumulator, and so gets a fun
;; transient; any other source's fold is jolt's own, which never shows the
;; accumulator to user code, so it can gather onto a bare list.
(define (self-reducing? x)
  (or (and (or (jrec? x) (jreify? x))
           (not (and (jrec? x) (jrec-plain? x)))
           (iface-method x "reduce" 3)
           #t)
      (and (user-coll-reduce x) #t)))
;; Gather FROM, a source that does not drive its own reduce (so no user code
;; sees the list), as runs, newest first. A seq runs user code only as it
;; realizes (a lazy cell's thunk, the next chunk), never in an element already
;; realized, and a realized chunk does not change, so a chunk (or the vector a
;; vector seq walks) is a run as it stands. Resuming a continuation captured in
;; a thunk carries on with the list as it was then.
(define (gather-runs from)
  (if (seq-source? from)
      (seq-gather-runs (jolt-seq from))
      (jolt-reduce (lambda (acc x) (cons x acc)) '() from)))
(define (seq-gather-runs s)
  (let loop ((s s) (acc '()) (k 1))         ; k: the next element's place in its leaf
    (cond ((jolt-nil? s) acc)
          ((and (cseq? s) (cseq-cvec s))
           (let ((acc (cons (make-seq-run (cseq-cvec s) (cseq-ci s)) acc)) (cr (cseq-crest s)))
             (if cr (loop (jolt-seq cr) acc 1) acc)))
          (else
           (let ((acc (cons (seq-first s) acc)))
             (if (fx=? k pv-width)
                 (loop (seq-step s) (seal-run acc #f) 1)
                 (loop (seq-step s) acc (fx+ k 1))))))))
;; Fold F over RUNS, oldest first: elements, and seq-runs a chunk at a time.
;; F is a conj that never answers a Reduced.
(define (runs-reduce f acc runs)
  (let loop ((rs runs) (acc acc))
    (if (null? rs)
        acc
        (let ((r (car rs)))
          (loop (cdr rs)
                (cond ((leaf-run? r) (jolt-reduce f acc (make-pvec (leaf-run-v r))))
                      ((not (seq-run? r)) (f acc r))
                      ((fx=? (seq-run-i r) 0) (jolt-reduce f acc (seq-run-v r)))
                      (else (vec-reduce f acc (seq-run-v r) (seq-run-i r)))))))))
(define (runs-for-each f runs)
  (unless (null? runs)
    (let ((r (car runs)))
      (define (leaf-each leaf off end)
        (do ((j off (fx+ j 1))) ((fx>=? j end)) (f (vector-ref leaf j))))
      (cond
        ((seq-run? r)
         (let* ((v (seq-run-v r)) (n (pvec-cnt v)))
           (let outer ((i (seq-run-i r)))
             (when (fx<? i n)
               (let-values (((leaf off) (pv-leaf-for v i)))
                 (let ((m (fxmin (fx- (vector-length leaf) off) (fx- n i))))
                   (leaf-each leaf off (fx+ off m))
                   (outer (fx+ i m))))))))
        ((leaf-run? r) (leaf-each (leaf-run-v r) 0 pv-width))
        (else (f r))))
    (runs-for-each f (cdr runs))))
(define (seq-source? x) (or (cseq? x) (jolt-lazyseq? x) (lazy-src? x)))
;; Gather FROM so for a value that can be far smaller than it (a map or a set),
;; each run through PACK if it is not #f, and answer (FOLD base runs): whenever (LIMIT base) elements are pending, FOLD
;; builds the next BASE from the last and those runs, oldest first, through a
;; transient it makes and closes, running no user code but the keys' hash and
;; equality. The loop's state is immutable, so a resumed continuation carries on
;; from the base and runs it captured.
(define (gather-fold from base limit-of pack fold)
  (if (seq-source? from)
      (let loop ((s (jolt-seq from)) (acc '()) (n 0) (k 1) (base base) (limit (limit-of base)))
        (cond ((fx>=? n limit)
               (let ((base (fold base (reverse acc)))) (loop s '() 0 1 base (limit-of base))))
              ((jolt-nil? s) (fold base (reverse acc)))
              ((and (cseq? s) (cseq-cvec s))
               (let* ((v (cseq-cvec s)) (i (cseq-ci s))
                      (acc (cons (pack-run pack (make-seq-run v i)) acc))
                      (n (fx+ n (fx- (pvec-cnt v) i)))
                      (cr (cseq-crest s)))
                 (if cr (loop (jolt-seq cr) acc n 1 base limit) (fold base (reverse acc)))))
              (else
               (let ((acc (cons (seq-first s) acc)))
                 (if (fx=? k pv-width)
                     (loop (seq-step s) (seal-run acc pack) (fx+ n 1) 1 base limit)
                     (loop (seq-step s) acc (fx+ n 1) (fx+ k 1) base limit))))))
      (let ((g (jolt-reduce (lambda (g x)
                              (if (fx>=? (gather-n g) (gather-limit-n g))
                                  (let ((base (fold (gather-base g) (reverse (gather-items g)))))
                                    (make-gather (list x) 1 base (limit-of base)))
                                  (make-gather (cons x (gather-items g)) (fx+ (gather-n g) 1)
                                               (gather-base g) (gather-limit-n g))))
                            (make-gather '() 0 base (limit-of base)) from)))
        (fold (gather-base g) (reverse (gather-items g))))))
(define-record-type gather (fields items n base limit-n) (nongenerative jolt-gather-v2))
;; into's FOLD for a map or set: the runs conj'ed onto BASE, through a transient
;; no one else can reach, so each write skips conj!'s checks.
(define (into-runs-fold base runs)
  (let ((t (jolt-transient-new base)))
    (if (pmap? base)
        (runs-for-each (lambda (x) (if (pair-run? x) (pairs-put! t (pair-run-kvs x)) (tmap-conj-entry! t x))) runs)
        (runs-for-each (lambda (x) (tset-put! t x)) runs))
    (jolt-persistent! t)))
;; Is a value of the host's such a source too (a view over a persistent map,
;; java/apersistent-map.ss)? #f until a host sets it.
(define jolt-inert-source-hook #f)
;; A source whose fold runs no code but the conj!: a realized collection held
;; in place, or a seq over one -- a vector's (a cseqv with no chunk rest after
;; it) or one that knows its count (a cseqn: a list, an array's, a string's,
;; a vector's rseq; values.ss: a lazy or unknown tail never is one). Into an
;; editable target, one of these folds straight onto the transient, since
;; nothing can stop the fold partway and resume it.
(define (into-inert-source? from)
  (or (pvec? from) (pmap? from) (pset? from) (string? from) (jolt-nil? from)
      (empty-list-t? from) (cseqn? from)
      (and (cseqv? from) (not (cseqv-crest from)))
      (and jolt-inert-source-hook (jolt-inert-source-hook from))))
;; the elements of a seq that knows its count
(define (cseqn->vector s)
  (let* ((n (cseqn-cnt s)) (v (make-vector n)))
    (let loop ((i 0) (s s))
      (if (fx<? i n)
          (begin (vector-set! v i (seq-first s)) (loop (fx+ i 1) (seq-step s)))
          v))))
(define (jolt-into to from)
  (cond
    ;; a plain vector taking a source that is all tail (<= 32 elements): copy
    ;; the chunk onto to's tail, as the transient fold would. catvec's
    ;; rebalance costs ~5x this for (into v [x]), the shape of an accumulator.
    ;; pvec-append-flat is transients.ss's, bound by call time.
    ((and (pvec? to) (pvec? from) (not (pvec-ent to))
          (fx>? (pvec-cnt from) 0)
          (fx=? (pvec-cnt from) (vector-length (pvec-tail from))))
     (meta-carry to (pvec-append-flat to (pvec-tail from) (pvec-cnt from))))
    ;; two non-empty vectors: O(log n) RRB concatenation instead of a linear
    ;; element fold. Empty operands fall through — pvec-catvec answers those
    ;; with an INPUT identity, which would surface `from` (and any metadata
    ;; riding on it) as the result instead of `to`'s value with `to`'s meta.
    ((and (pvec? to) (pvec? from)
          (fx>? (pvec-cnt to) 0) (fx>? (pvec-cnt from) 0))
     (meta-carry to (pvec-catvec to from)))
    ;; a map into a map: the source's entries go straight into the transient —
    ;; no entry objects, no seq view. Same result as conj'ing each entry, which
    ;; is what the general path below does.
    ((and (pmap? to) (pmap? from))
     (meta-carry to
       (let ((t (jolt-transient-new to)))
         (pmap-fold-fwd from (lambda (k v acc) (tmap-put! t k v) acc) #f)
         (jolt-persistent! t))))
    ;; ...and a plain record into a map the same way: its slots and extension
    ;; map straight into the transient, no entry objects (records-coll.ss)
    ((and (pmap? to) (jrec? from) (jrec-plain? from) (not (user-coll-reduce from)))
     (meta-carry to
       (let ((t (jolt-transient-new to)))
         (jrec-plain-kv-reduce from (lambda (acc k v) (tmap-put! t k v) acc) #f)
         (jolt-persistent! t))))
    ;; only an editable collection is built through a transient; anything else
    ;; (PersistentQueue, sorted colls, seqs) folds through conj, like RT's
    ;; instanceof IEditableCollection split. A source that can run user code
    ;; mid-fold is gathered first (gather-runs; in batches, gather-fold, for a
    ;; map or set), or one driving its own reduce folds onto a fun transient.
    ((or (pvec? to) (pmap? to) (pset? to))
     (cond ((self-reducing? from) (fun-fold from (into-fun-mat to) into-fun-identity jolt-conj!))
           ;; a seq that knows its count, onto a vector: its elements in one
           ;; vector of that length
           ((and (pvec? to) (cseqn? from))
            (let ((v (cseqn->vector from)))
              (meta-carry to (if (fx=? (pvec-cnt to) 0) (make-pvec v) (pvec-append-plain to v (vector-length v))))))
           ((into-inert-source? from)
            (meta-carry to (jolt-persistent! (jolt-reduce jolt-conj! (jolt-transient-new to) from))))
           ((pvec? to) (into-items-build to (gather-runs from)))
           (else (meta-carry to (gather-fold from to fun-limit (and (pmap? to) pack-pairs) into-runs-fold)))))
    ;; a sorted coll takes the whole source in one :conj call, which sorts and
    ;; bulk-loads it (host-table.ss "many entries at once") instead of walking
    ;; the tree once per element; the result is the same as conj after conj
    ((htable-sorted? to) (sorted-into to #f from))
    ;; (reduce conj to from): into nil starts a list at the first conj and an
    ;; empty source leaves nil, as on the JVM
    (else (let-values (((step finish) (into-conj-step to from)))
            (finish (jolt-reduce step to from))))))

;; zipmap: the reference builds through (transient {}) — a slot buffer of 8
;; entries, promoted to a hash map by the 9th distinct key whatever the key
;; type — and so does this, through the same transient (transients.ss, bound by
;; call time). Duplicate keys keep their first position with the later value.
;; Keys or values that can run user code as they realize are gathered first and
;; built in batches, as gather-fold does for one source.
(define (jolt-zipmap ks vs)
  (define (direct walk!) (let ((t (jolt-transient-new empty-pmap))) (walk! t) (jolt-persistent! t)))
  (cond
    ((and (pvec? ks) (pvec? vs))
     ;; two vectors index straight into their tries — no seq cell per step
     (direct
       (lambda (t)
         (let ((n (fxmin (pvec-count ks) (pvec-count vs))))
           (let loop ((i 0))
             (when (fx<? i n)
               (tmap-put! t (pvec-nth-d ks i jolt-nil) (pvec-nth-d vs i jolt-nil))
               (loop (fx+ i 1))))))))
    ((and (into-inert-source? ks) (into-inert-source? vs))
     (direct
       (lambda (t)
         (let loop ((ks (jolt-seq ks)) (vs (jolt-seq vs)))
           (unless (or (jolt-nil? ks) (jolt-nil? vs))
             (tmap-put! t (seq-first ks) (seq-first vs))
             (loop (seq-step ks) (seq-step vs)))))))
    (else
     ;; RUNS: pair-runs, newest first; KVS: J pairs since, v k v k ..., newest first
     (let loop ((ks (jolt-seq ks)) (vs (jolt-seq vs)) (kvs '()) (j 0) (runs '()) (n 0) (base empty-pmap) (limit fun-batch))
       (define (close) (if (fx=? j 0) runs (cons (make-pair-run (elems->vector kvs (fx* 2 j))) runs)))
       (cond ((or (jolt-nil? ks) (jolt-nil? vs)) (into-runs-fold base (reverse (close))))
             ((fx=? j pv-width) (loop ks vs '() 0 (close) (fx+ n j) base limit))
             ((fx>=? n limit)
              (let ((base (into-runs-fold base (reverse runs)))) (loop ks vs kvs j '() 0 base (fun-limit base))))
             (else
              (let ((kvs (cons (seq-first vs) (cons (seq-first ks) kvs))))
                (loop (seq-step ks) (seq-step vs) kvs (fx+ j 1) runs n base limit))))))))
;; reduce-kv — the JVM's IKVReduce. A map folds its entries in place (no entry
;; objects, no seq cells) and a vector its index/element pairs; `reduced` stops
;; either. A deftype/reify declaring clojure.lang.IKVReduce drives its own
;; kvreduce (the JVM method name is lowercase); any other map-like value (a
;; record, a sorted map, a host map arm) folds over its keys, the reference's
;; IPersistentMap arm. nil folds to init.
(define (kv-step f) (if (procedure? f) (lambda (acc k v) (jolt-site-kept (f acc k v))) (lambda (acc k v) (jolt-invoke3 f acc k v))))
;; Keep kv-step in the ordinary walker's compilation scope so the host can
;; specialize its procedure and IFn arms. The confined path already has a
;; Scheme step and uses the same array, trie and collision traversal.
(define-syntax walk-pmap-kv
  (syntax-rules ()
    ((_ m step init)
     (let ((root (pmap-root m)))
       (if (not (hnode? root))
           (let ((n (vector-length root)))
             (let loop ((i 0) (acc init))
               (if (fx>=? i n)
                   acc
                   (let ((r (step acc (vector-ref root i) (vector-ref root (fx+ i 1)))))
                     (if (jolt-reduced? r) r (loop (fx+ i 2) r))))))
           ;; hash mode walks the trie in the seq view's order (hamt-kv-reduce
           ;; below), stopping at a reduced step anywhere
           (hamt-kv-reduce root step init))))))
;; A partial fold (the reduce contract above seq.ss's vec-reduce): a Reduced
;; step comes back wrapped.
(define (pmap-kv-reduce m f init)
  (let ((step (kv-step f)))
    (walk-pmap-kv m step init)))
;; collections.ss node-fold-fwd's walk with a stop at a reduced step, partial
;; like pmap-kv-reduce. Here, not there, so jolt-reduced? (this file's record
;; predicate) is open-coded rather than called per entry. A sub-node or a
;; collision list is never empty, so a Reduced it answers is a step's.
(define (hamt-kv-reduce node step acc)
  (let* ((dm (hnode-dmap node)) (nm (hnode-nmap node)) (arr (hnode-arr node))
         (base (fx* 2 (hamt-popcount dm))))
    (if (hamt-u=? 0 nm)
        (let run ((i 0) (acc acc))
          (if (fx=? i base)
              acc
              (let ((r (step acc (vector-ref arr i) (vector-ref arr (fx+ i 1)))))
                (if (jolt-reduced? r) r (run (fx+ i 2) r)))))
        (let loop ((rem (hamt-ior dm nm)) (di 0) (ni (fx- (vector-length arr) 1)) (acc acc))
          (if (hamt-u=? 0 rem)
              acc
              (let ((low (hamt-ulow-bit rem)))
                (if (hamt-uentry? dm low)
                    (let ((r (step acc (vector-ref arr di) (vector-ref arr (fx+ di 1)))))
                      (if (jolt-reduced? r) r (loop (hamt-uxor rem low) (fx+ di 2) ni r)))
                    (let* ((b (vector-ref arr ni))
                           (r (if (hnode? b)
                                  (hamt-kv-reduce b step acc)
                                  (let cl ((al (hcoll-alist b)) (acc acc))
                                    (if (null? al)
                                        acc
                                        (let ((r (step acc (caar al) (cdar al))))
                                          (if (jolt-reduced? r) r (cl (cdr al) r))))))))
                      (if (jolt-reduced? r) r (loop (hamt-uxor rem low) di (fx- ni 1) r))))))))))
;; M with its values replaced by VALS, in the walk's order (update-vals): the
;; same nodes and keys, so nothing is hashed.
(define (pmap-with-vals m vals)
  (define (next!) (let ((v (car vals))) (set! vals (cdr vals)) v))
  (define (node-vals node)
    (let* ((dm (hnode-dmap node)) (nm (hnode-nmap node)) (arr (vector-copy (hnode-arr node))))
      (let loop ((rem (hamt-ior dm nm)) (di 0) (ni (fx- (vector-length arr) 1)))
        (if (hamt-u=? 0 rem)
            (make-hnode dm nm arr)
            (let ((low (hamt-ulow-bit rem)))
              (cond ((hamt-uentry? dm low)
                     (vector-set! arr (fx+ di 1) (next!))
                     (loop (hamt-uxor rem low) (fx+ di 2) ni))
                    (else
                     (let ((b (vector-ref arr ni)))
                       (vector-set! arr ni
                         (if (hnode? b)
                             (node-vals b)
                             (make-hcoll (hcoll-hash b)
                               (let cl ((al (hcoll-alist b)))
                                 (if (null? al) '() (let ((e (cons (caar al) (next!)))) (cons e (cl (cdr al)))))))))
                       (loop (hamt-uxor rem low) di (fx- ni 1))))))))))
  (let ((root (pmap-root m)))
    (make-pmap (if (hnode? root)
                   (node-vals root)
                   (let ((v (vector-copy root)))
                     (let loop ((i 1))
                       (if (fx<? i (vector-length v))
                           (begin (vector-set! v i (next!)) (loop (fx+ i 2)))
                           v))))
               (pmap-cnt m))))
;; partial, as pmap-kv-reduce
(define (vec-kv-reduce v f init)
  (let ((step (kv-step f)) (n (pvec-count v)))
    (let outer ((i 0) (acc init))
      (if (fx>=? i n)
          acc
          (let*-values (((chunk offset) (pv-leaf-for v i))
                        ((clen) (vector-length chunk)))
            (let inner ((j offset) (k i) (acc acc))
              (if (fx>=? j clen)
                  (outer k acc)
                  (let ((r (step acc k (vector-ref chunk j))))
                    (if (jolt-reduced? r) r (inner (fx+ j 1) (fx+ k 1) r))))))))))
;; IKVReduce over a java.util.Map shim: its entries in iteration order, or #f
;; for anything else. The java layer (java/jutil-colls.ss) set!s this; it is a
;; hook rather than a predicate list here because the shims are its to know.
(define jolt-reduce-kv-entries (lambda (x) #f))
;; init is data here as in reduce: it reaches f as it is, a Reduced included,
;; and an empty source answers it untouched, whatever the source's kind. The
;; JVM's PersistentHashMap.kvreduce instead tests init first and unwraps it, so
;; there the answer for a Reduced init changes as a map grows past eight
;; entries; jolt keeps the one rule (known-divergences.edn).
(define (jolt-reduce-kv f init coll)
  (cond
    ;; a program's own IKVReduce impl first, as the JVM's protocol dispatch
    ;; prefers the type's extension to the interface's
    ((user-kv-reduce coll) => (lambda (m) (jolt-invoke m coll f init)))
    (else (jolt-reduce-kv1 f init coll))))
;; reduce-kv past IKVReduce, which is also what that protocol's defaults run
(define (jolt-reduce-kv1 f init coll)
  (cond
    ;; a plain record has no reduce impl of its own (records-coll.ss
    ;; jrec-map-method-names): it folds its slots
    ((and (jrec? coll) (jrec-plain? coll) (not (user-coll-reduce coll)))
     (jolt-reduce-kv-fold f init coll))
    ;; a type's own kvreduce answers as it returns — reduced or not, as the
    ;; reference's IKVReduce arm hands back .kvreduce's value untouched
    ((and (not (pmap? coll)) (not (pvec? coll)) (not (jolt-nil? coll))
          (not (jolt-reduce-kv-entries coll))
          (iface-method coll "kvreduce" 3))
     => (lambda (m) (jolt-invoke m coll f init)))
    ;; the JVM's Object arm is a reduce over the entries, so a CollReduce impl
    ;; drives it, its answer reduce-kv's; core's maps reduce themselves
    ((and (not (pmap? coll)) (not (htable-sorted-map? coll)) (user-coll-reduce coll)) => (lambda (m) (jolt-invoke m coll (entry-kv-step f) init)))
    ;; and so does a type's own reduce (IReduceInit)
    ((iface-method coll "reduce" 3) => (lambda (m) (jolt-invoke m coll (entry-kv-step f) init)))
    (else (jolt-reduce-kv-fold f init coll))))
;; f over a source's elements as entries: a java.util.Map$Entry's key and value,
;; or the ClassCastException of that cast for anything else (a vector included).
(define (entry-kv-step f)
  (let ((step (kv-step f)))
    (lambda (acc e)
      (cond ((jolt-map-entry? e) (step acc (jolt-nth e 0) (jolt-nth e 1)))
            ((jolt-host-entry e) => (lambda (kv) (step acc (car kv) (cdr kv))))
            (else (jolt-cast-throw e "java.util.Map$Entry"))))))
;; Each partial fold is entered only for a source with an entry, so a Reduced
;; it answers is f's and is unwrapped once (reduce-finish).
(define (jolt-reduce-kv-fold f init coll)
  (cond
    ((pmap? coll) (reduce-finish (fx=? 0 (pmap-cnt coll)) init (pmap-kv-reduce coll f init)))
    ;; a map entry is no IKVReduce: its key and value are reduced as entries
    ((jolt-map-entry? coll) (jolt-reduce (entry-kv-step f) init coll))
    ((pvec? coll) (reduce-finish (fx=? 0 (pvec-count coll)) init (vec-kv-reduce coll f init)))
    ((jolt-nil? coll) init)
    ;; a plain defrecord folds its slots, then its extension map, with
    ;; no entry objects (records-coll.ss, resolved at call time)
    ((and (jrec? coll) (jrec-plain? coll))
     (reduce-finish (fx=? 0 (jolt-count coll)) init (jrec-plain-kv-reduce coll f init)))
    ((jolt-reduce-kv-entries coll)
     => (lambda (es)
          (let ((step (kv-step f)))
            (let loop ((acc init) (es es))
              (if (null? es)
                  acc
                  (let ((r (step acc (jolt-nth (car es) 0) (jolt-nth (car es) 1))))
                    (if (jolt-reduced? r) (jolt-reduced-val r) (loop r (cdr es)))))))))
    ((iface-method coll "kvreduce" 3) => (lambda (m) (jolt-invoke m coll f init)))
    ;; a sorted map walks its tree's leaves, as PersistentTreeMap.kvreduce
    ;; walks its nodes, stopping at a reduced step (host-table.ss)
    ((htable-sorted-map? coll)
     (reduce-finish (fx=? 0 (jolt-count coll)) init (sc-reduce-kv coll (kv-step f) init)))
    ((and (jolt-map? coll) (not (jrec? coll)) (not (jreify? coll)))
     (let ((step (kv-step f)))
       (reduce-seq (lambda (acc k) (step acc k (jolt-get coll k))) init (jolt-seq (jolt-keys coll)))))
    ;; anything else takes the reference's slow-path default for
    ;; Object: a reduce over its elements, each a java.util.Map$Entry,
    ;; so a seq of a map's entries reduces as the map does, an empty
    ;; collection answers init, and an element that is no entry (a
    ;; vector included) is the ClassCastException of that cast
    (else (jolt-reduce (entry-kv-step f) init coll))))

;; (range) with no bound is clojure.lang.Iterate on the JVM — it IS (iterate inc' 0)
;; there — so it wears the same flavor jolt-iterate does.
(define (range-from n) (cseq-lazy/k n (make-lazy-src lz-range-from n #f) sk-iterate))
;; A bounded range is a real chunked-seq, like clojure.lang.LongRange: eager, with
;; chunk-first handing out a block of up to 32 consecutive values. Each block is
;; materialized into a pvec and chunk-cons'd onto a lazy continuation, so a chunked
;; map/filter over a range batches by 32 (the JVM's observable realization), while a
;; huge range still produces its tail one block at a time.
;; An empty range is () (jolt-empty-list), NOT nil — (range 0) and (range 5 5) are
;; empty seqs in Clojure, so (= () (range 0)) holds, and () seqs back to nil so it
;; also terminates the chunked tail (see jolt-take).
;; `kind` is the flavor the caller derived from the ARGUMENT TYPES (range-kind
;; below) — it cannot be re-derived here, because the values this recurses with are
;; sums, and a long start plus a double step is a double from the second element on.
;; clojure.core/range picks the class from what it was handed, once.
;; The size of the next chunk of a fixnum range, when start, end and step are all
;; fixnums, the range is not yet done, and n + size*step is a fixnum too (so every
;; value the chunk holds, and the start of the next one, is); #f otherwise.
(define (range-fx-chunk n end step)
  (and (fixnum? n) (fixnum? end) (fixnum? step) (not (fx=? step 0))
       (if (fx>? step 0) (< n end) (> n end))
       (let* ((left (if (fx>? step 0) (- end n) (- n end)))
              (s (abs step))
              (k (min seq-chunk-size (quotient (+ left s -1) s))))
         (and (fixnum? (+ n (* k step))) k))))
;; What Range.create and LongRange.create decide once: a range that is empty, one
;; whose step is 0, or the first block.
(define (range-create n end step kind)
  (cond
    ((range-fx-chunk n end step) => (lambda (k) (range-fx-block k n end step kind)))
    ((or (and (jolt-pos? step) (jolt-gt2 n end))
         (and (jolt-neg? step) (jolt-lt2 n end))
         (jolt-num-equiv2 n end))
     jolt-empty-list)
    ((jolt-zero? step) (range-repeat n (cons end step)))
    (else (range-block n end step kind))))
;; (range start end 0) is Repeat.create(start) — it repeats start forever, and is a
;; clojure.lang.Repeat, not a range class at all.
(define (range-repeat n end+step)
  (cseq-lazy/k n (make-lazy-src lz-repeat n end+step) sk-repeat))
;; The rest of a range from N on, which may be past its end.
(define (range-chunked n end step kind)
  (cond
    ((range-fx-chunk n end step) => (lambda (k) (range-fx-block k n end step kind)))
    ((range-exceeded? n end step) jolt-empty-list)
    (else (range-block n end step kind))))
;; all fixnums, and the chunk's last value one too: fill the chunk in place with
;; fixnum arithmetic. The general loop below conses each value, reverses the list
;; and copies it into a vector, all through generic arithmetic.
(define (range-fx-block k n end step kind)
  (let ((out (make-vector k)))
    (let fill ((i 0) (v n))
      (if (fx<? i k)
          (begin (vector-set! out i v) (fill (fx+ i 1) (fx+ v step)))
          (cseq-chunked/k (make-pvec out) 0
                          (jolt-make-lazy-src lz-range v (list end step kind))
                          kind)))))
;; Is V, a value STEP led to, past the range? Range's positiveStep and negativeStep,
;; so a NaN end or value never is.
(define (range-exceeded? v end step)
  (if (jolt-pos? step) (jolt-ge2 v end) (jolt-le2 v end)))
;; The block of a range that starts with N, which is in it. The arguments are the
;; ones the caller gave: only a value the step makes is a sum, so (range 1M 4) is
;; BigDecimals and (range 0 3 1M) starts with the long 0. Chez's own numbers take
;; its own arithmetic, half the time of the ops that ask about the others.
(define (range-block n end step kind)
  (define-syntax fill
    (syntax-rules ()
      ((_ add exceeded?)
       (let loop ((i 1) (v (add n step)) (acc (list n)))
         (if (and (fx<? i seq-chunk-size) (not (exceeded? v)))
             (loop (fx+ i 1) (add v step) (cons v acc))
             ;; chunked in REPRESENTATION but a range class by name, which is
             ;; exactly the JVM's own arrangement (both LongRange and Range
             ;; implement IChunkedSeq).
             (cseq-chunked/k (make-pvec (list->vector (reverse acc))) 0
                             (jolt-make-lazy-src lz-range v (list end step kind))
                             kind))))))
  (cond ((not (and (number? n) (number? end) (number? step)))
         (fill jolt-add2 (lambda (v) (range-exceeded? v end step))))
        ((> step 0) (fill + (lambda (v) (>= v end))))
        (else (fill + (lambda (v) (<= v end))))))
(define (range-exact? x) (and (number? x) (exact? x)))
;; How many elements a range's not-yet-built continuation (a chunk's crest, the
;; lz-range node above) will produce, from its start/end/step alone -- LongRange's
;; count(). #f once the node has been forced (its answer is then the next chunk,
;; which the caller walks to: one step per 32 elements), or when the bounds are
;; not all exact: a flonum range accumulates by repeated addition, and its length
;; is what that addition does, not what the division says (clojure.lang.Range is
;; not Counted either).
(define (range-rest-count cr)
  (and (jolt-lazyseq? cr)
       (let ((t (jolt-lazyseq-thunk cr)))
         (and (lazy-src? t) (eq? (lazy-src-fn t) lz-range)
              (let ((v (lazy-src-a t)) (end (car (lazy-src-b t))) (step (cadr (lazy-src-b t))))
                (and (range-exact? v) (range-exact? end) (range-exact? step)
                     (cond ((> step 0) (if (< v end) (ceiling (/ (- end v) step)) 0))
                           ((< step 0) (if (> v end) (ceiling (/ (- v end) (- step))) 0))
                           (else #f))))))))
;; Which range class the args select. clojure.core/range sends every argument
;; through `int?` and takes clojure.lang.LongRange only when they ALL pass,
;; clojure.lang.Range otherwise — so a double bound or step, or a ratio, gets Range
;; even when the values it yields start out as longs: (range 0 1.0 0.1) is a Range.
;;
;; The test is "is this value a java.lang.Long in jolt's model", i.e. the same
;; question host-class.ss answers for `class` — an exact integer inside the JVM long
;; range. That ties the two together: anything jolt calls a java.lang.Long counts as
;; a long here. It also means (range 0 (bigint 5)) is a LongRange in jolt while the
;; JVM makes it a Range, because jolt has no distinct BigInt type for a value that
;; small — (class (bigint 5)) is java.lang.Long here. That follows from the number
;; model, not from this tagging, and is allowlisted as such.
(define (range-long-arg? x)
  (and (number? x) (exact? x) (integer? x) (not (jolt-bigint-print? x))))
(define (range-kind . args)
  (if (for-all range-long-arg? args) sk-long-range sk-range))
;; numeric tower: exact 0/1 defaults so (range 3) yields exact ints
;; (= JVM longs); flonum args still produce flonums (Scheme arithmetic preserves).
;; The defaults are exact, so they never by themselves force the Range flavor —
;; matching the JVM, where the 1-arity checks only `end`.
;; (range) with no bound is the lazy, NON-chunked (iterate inc' 0) form.
(define jolt-range
  (case-lambda
    (() (range-from 0))
    ((end) (let ((e (range-arg end)))
             ;; a NaN end, which no value reaches, is an empty range here alone
             (if (or (fixnum? e) (jolt-pos? e)) (range-create 0 e 1 (range-kind e)) jolt-empty-list)))
    ((start end) (let ((s (range-arg start)) (e (range-arg end)))
                   (range-create s e 1 (range-kind s e))))
    ((start end step) (let ((s (range-arg start)) (e (range-arg end)) (p (range-arg step)))
                        (range-create s e p (range-kind s e p))))))
;; a number outside Chez's tower as it is; what is no number, jolt-need-num's refusal
(define (range-arg x) (if (or (number? x) (jolt-num-slow? x)) x (jolt-need-num x)))

;; An empty take result is () (jolt-empty-list), NOT nil — (take 0 coll) and
;; (take n []) are empty seqs in Clojure, so (= () (take 0 [:a])) and printing
;; "()" hold. jolt-empty-list seqs back to nil, so it also terminates the lazy
;; tail when n hits 0 mid-stream (see map-seq).
;; The LAST element (n=1) terminates without touching the rest, so (take n s)
;; realizes exactly n elements of a side-effecting seq — matching Clojure, where
;; (take 0 (rest s)) never seqs coll. Realizing one more, as forcing seq-more at
;; the boundary would, over-runs the source by one (medley's sequence-padded).
(define (jolt-take n coll)
  ;; lazy (LazySeq): realize exactly n elements, none at construction. (take
  ;; Double/POSITIVE_INFINITY coll) takes the whole coll on the JVM (the count
  ;; never reaches 0); test.check's rose-tree unchunk relies on it. Coercing +inf.0
  ;; to a fixnum index would throw, so take all up front in that case.
  (jolt-make-lazy-src lz-take n coll))
;; Dropping from a vector-backed cell is an index jump, not a walk: the result is
;; the same backing vector seen from further along. PersistentVector$ChunkedSeq
;; implements IDrop on the JVM for exactly this, and it is the difference between
;; 625ns and 18.5ms when dropping a million elements. As with count, the step
;; loop re-checks per cell so a few plain cells in front of a vector-backed one
;; still reach the jump.
;; The other skips build exactly the cell a walk would have reached, so what
;; comes back is the same seq, flavor and chunk boundaries included:
;;  - a ChunkedCons (a bounded range's block, a chunked map's) moves within its
;;    chunk by index and hops a whole chunk to its rest without a cell per element;
;;  - an unforced range block computes the block the target is in (range-skip)
;;    when the arithmetic is exact — a double range's values are running sums, so
;;    it hops a block at a time instead, generating each one as the walk would;
;;  - a StringSeq cell and the unbounded (range) re-enter at the target position;
;;  - a Repeat cell skips by its count (repeat-skip).
;; A cell whose tail is already forced is stepped through, as before.
;; The seq N (a fixnum) elements into seq S, or () when S runs out first.
(define (drop-walk n s)
  (let loop ((n n) (s s))
    (cond
      ((jolt-nil? s) jolt-empty-list)
      ((fx<=? n 0) s)
      ((cseq-cvec s)
       => (lambda (v)
            ;; the jump keeps the seq's own flavor: an array map's seq dropped into
            ;; is still a PersistentArrayMap$Seq, a vector's a ChunkedSeq
            (let ((left (fx- (pvec-count v) (cseq-ci s))) (cr (cseq-crest s)))
              (cond ((fx<? n left)
                     (if cr
                         (cseq-chunked/k v (fx+ (cseq-ci s) n) cr (cseq-kind s))
                         (vec->seq/k v (fx+ (cseq-ci s) n) (cseq-kind s))))
                    ((not cr) jolt-empty-list)
                    ((fx=? n left) (loop 0 (jolt-seq cr)))       ; nil there is ()
                    ((range-skip cr (fx- n left)))
                    (else (loop (fx- n left) (jolt-seq cr)))))))
      ((and (cseq? s) (fx=? (cseq-kind s) sk-repeat))
       (or (repeat-skip s n) (loop (fx- n 1) (seq-step s))))
      ((and (cseq? s) (fx=? (cseq-kind s) sk-string-seq))
       (let ((t (cseq-tail s)))
         (if (and (lazy-src? t) (eq? (lazy-src-fn t) lz-str-seq))
             (let ((str (lazy-src-a t)) (i (lazy-src-b t)))
               (if (fx>=? n (fx- (string-length str) i))
                   jolt-empty-list
                   (str->seq str (fx+ i n))))
             (loop (fx- n 1) (seq-step s)))))
      ((and (cseq? s) (fx=? (cseq-kind s) sk-iterate))
       (let ((t (cseq-tail s)))
         (if (and (lazy-src? t) (eq? (lazy-src-fn t) lz-range-from))
             (range-from (+ (cseq-head s) n))
             (loop (fx- n 1) (seq-step s)))))
      (else (loop (fx- n 1) (seq-step s))))))
;; The seq N (>0) elements into the bounded range whose next block CR has not been
;; generated, or #f when it is not one or its values are not exact. Blocks are
;; seq-chunk-size long from where the range started, so the target's block starts
;; a whole number of blocks along and is generated alone; inside it the target is
;; an index. A double range answers #f: its values are running sums, and v+k*step
;; rounds differently from k additions.
(define (range-skip cr n)
  (and (jolt-lazyseq? cr)
       (let ((t (jolt-lazyseq-thunk cr)))
         (and (lazy-src? t) (eq? (lazy-src-fn t) lz-range)
              (let ((v (lazy-src-a t)) (b (lazy-src-b t)))
                (and (range-exact? v) (range-exact? (car b)) (range-exact? (cadr b))
                     (let* ((step (cadr b))
                            (j (fxremainder n seq-chunk-size))
                            (c (range-chunked (+ v (* (fx- n j) step)) (car b) step (caddr b))))
                       (cond ((not (cseq? c)) jolt-empty-list)
                             ((fx=? j 0) c)
                             ((fx<? j (pvec-count (cseq-cvec c)))
                              (cseq-chunked/k (cseq-cvec c) j (cseq-crest c) (cseq-kind c)))
                             (else jolt-empty-list)))))))))
;; drop-walk for a take-drop-count: 'all walks the source to its end, realizing
;; it as the JVM's step loop does, since that countdown never ends.
(define (drop-walk-count c s)
  (if (eq? c 'all)
      (let loop ((s s))
        (if (jolt-nil? s) jolt-empty-list (loop (seq-step s))))
      (drop-walk c s)))
;; A Repeat cell N elements on, without walking: an unbounded repeat is the same
;; seq at every position, and a bounded one just has fewer left. #f when the
;; cell's tail has been forced already (its count is no longer at hand) — the
;; walk then steps through the cells that exist.
(define (repeat-skip s n)
  (let ((t (cseq-tail s)))
    (and (lazy-src? t)
         (cond ((eq? (lazy-src-fn t) lz-repeat) s)            ; (range a b 0): unbounded
               ((eq? (lazy-src-fn t) lz-repeat-val)
                (let ((left (lazy-src-b t)))
                  (if left
                      (repeat-cells (cseq-head s) (- (+ left 1) n))
                      s)))
               (else #f)))))
;; Is s (a seq) one of the JVM's infinite seq classes — Iterate (iterate, the
;; unbounded range), Cycle, or a Repeat with no count? Their hash and hashCode
;; throw UnsupportedOperationException rather than walk forever (CLJ-2839), so
;; the hash paths ask this first. An unbounded repeat is found by walking to the
;; first cell whose tail is still a source and reading the count it carries; a
;; bounded one fully realized ends at the empty list.
(define (seq-unbounded? s)
  (and (cseq? s)
       (let ((k (cseq-kind s)))
         (or (fx=? k sk-iterate) (fx=? k sk-cycle)
             (and (fx=? k sk-repeat)
                  (let loop ((s s))
                    (let ((t (cseq-tail s)))
                      (cond ((lazy-src? t)
                             (cond ((eq? (lazy-src-fn t) lz-repeat) #t)
                                   ((eq? (lazy-src-fn t) lz-repeat-val) (not (lazy-src-b t)))
                                   (else #f)))
                            ((and (cseq? t) (fx=? (cseq-kind t) sk-repeat)) (loop t))
                            (else #f)))))))))
(define (seq-hash-refuse-unbounded! s)
  (when (seq-unbounded? s) (throw-jvm 'UnsupportedOperationException jolt-nil)))
;; A count no fixnum reaches drops everything from a lazy source: the countdown
;; never ends, so the source is walked to its end, realizing it as the JVM's
;; step loop does.
(define lz-drop
  (register-lazy-src! 'drop
    (lambda (n0 coll)
     (jolt-seq (drop-walk-count (take-drop-count n0) (jolt-seq coll))))))
;; clojure.lang.IDrop — the colls Clojure 1.12's drop hands the count to, eagerly,
;; getting back the coll's own kind of seq: PersistentVector and its ChunkedSeq,
;; LongRange, Repeat, StringSeq, PersistentArrayMap and its Seq. Not Range, a
;; subvec, a hash map or a plain list; those drop lazily. A subvec's seq is
;; vector-backed here, but on the JVM it is APersistentVector$Seq, not IDrop.
(define (idrop-coll? c)
  (cond ((pvec? c) (not (jolt-subvec-view? c)))
        ((cseq? c)
         (let ((k (cseq-kind c)))
           (or (and (fx=? k sk-chunked-seq)
                    (not (and (cseq-cvec c) (jolt-subvec-view? (cseq-cvec c)))))
               (fx=? k sk-long-range) (fx=? k sk-string-seq)
               (fx=? k sk-arraymap-seq) (fx=? k sk-repeat))))
        ((pmap? c) (pmap-array? c))
        (else #f)))
;; The count IDrop.drop(int) receives: a long passes as itself, anything else
;; through Math/ceil, and the int cast refuses what does not fit — a long past
;; Integer/MAX_VALUE is an overflow, a double past the long range out of range.
(define (idrop-count n)
  (if (range-long-arg? n)
      (if (> n 2147483647) (throw-jvm 'ArithmeticException "integer overflow") n)
      (let ((d (ceiling (inexact (jolt-need-num n)))))
        (cond ((> d 9.223372036854775807e18)
               (throw-jvm 'java.lang.IllegalArgumentException
                          (string-append "Value out of range for long: " (jolt-str-render-one d))))
              ((> d 2147483647.0) (throw-jvm 'ArithmeticException "integer overflow"))
              (else (exact d))))))
(define (jolt-drop n coll)
  (if (idrop-coll? coll)
      (let ((s (jolt-seq coll)))
        (if (jolt-pos? n)
            (let ((k (idrop-count n)))
              (if (jolt-nil? s) jolt-empty-list (drop-walk k s)))
            (if (jolt-nil? s) jolt-empty-list s)))
      (jolt-make-lazy-src lz-drop n coll)))

;; clojure.core/nthrest and nthnext, as Clojure 1.12 has them: an IDrop coll is
;; handed the count (the skip drop-walk does), anything else is stepped — through
;; drop-walk too, whose skips land on the very cell the step loop would. Both are
;; eager. nthrest: coll itself for n<=0, () past the end. nthnext: (seq coll) for
;; n<=0, nil past the end; off an IDrop coll it checks n before seqing, off any
;; other an empty coll answers nil whatever n is, as the reference's
;; (and xs (pos? n)) does.
(define (jolt-nthrest coll n)
  (if (jolt-pos? n)
      (if (idrop-coll? coll)
          (let* ((k (idrop-count n)) (s (jolt-seq coll)))
            (if (jolt-nil? s) jolt-empty-list (drop-walk k s)))
          (let ((s (jolt-seq coll)))
            (if (jolt-nil? s) jolt-empty-list (drop-walk-count (take-drop-count n) s))))
      coll))
(define (jolt-nthnext coll n)
  ;; drop-walk answers a seq (a cseq, or an ISeq deftype/reify) or ()
  (define (nil-if-empty r)
    (cond ((cseq? r) r) ((self-iseq? r) r) (else (jolt-seq r))))
  (if (idrop-coll? coll)
      (if (jolt-pos? n)
          (let* ((k (idrop-count n)) (s (jolt-seq coll)))
            (if (jolt-nil? s) jolt-nil (nil-if-empty (drop-walk k s))))
          (jolt-seq coll))
      (let ((s (jolt-seq coll)))
        (cond ((jolt-nil? s) jolt-nil)
              ((jolt-pos? n) (nil-if-empty (drop-walk-count (take-drop-count n) s)))
              (else s)))))

;; (iterate f x) — x, (f x), (f (f x)), … as ONE lazy cell per element.
;; The overlay spelling, (cons x (lazy-seq (iterate f (f x)))), costs two records
;; and two closures per element: lazy-seq allocates a closure + a jolt-lazyseq
;; node, then cons-over-lazyseq wraps THAT in a cseq cell + another closure to
;; keep the tail unforced. Building the cell directly collapses both layers —
;; head is x and f runs only when the tail is forced, which is the property the
;; overlay spelling existed to protect ((first (iterate f x)) must not call f).
;; Not chunked, matching clojure.lang.Iterate: chunking would realize up to 31
;; elements ahead and break the laziness contract callers depend on.
(define (jolt-iterate f x)
  (cseq-lazy/k x (make-lazy-src lz-iterate f x) sk-iterate))

;; lazily append seq a then the seqable produced by the thunk `brest` — the rest
;; is NOT forced until a is exhausted, so concat is fully lazy (Clojure semantics).
;; This matters for a self-referential lazy-cat (fib = (lazy-cat [0 1] (map + (rest
;; fib) fib))): forcing the rest eagerly at construction would read fib before its
;; def binds, memoizing the tail as empty.
;; brest is the REMAINING COLLS, not a thunk over them: a thunk is a closure, and
;; a cell whose tail is one cannot be written to a state image (seq.ss lazy-src).
;; (apply jolt-concat '()) is the empty seq, so the exhausted case still ends.
(define (concat2 a brest)
  (if (jolt-nil? a) (jolt-seq (apply jolt-concat brest))
      (cseq-lazy (seq-first a) (make-lazy-src lz-concat2 a brest))))
(define lz-concat2
  (register-lazy-src! 'concat2
    (lambda (a brest) (concat2 (seq-step a) brest))))
(define lz-concat
  (register-lazy-src! 'concat
    (lambda (colls _b)
      (jolt-seq
       (cond ((null? colls) jolt-empty-list)
             ((null? (cdr colls)) (jolt-seq (car colls)))
             (else (concat2 (jolt-seq (car colls)) (cdr colls))))))))
(define (jolt-concat . colls) (jolt-make-lazy-src lz-concat colls #f))

;; Lazily concatenate a (possibly infinite) SEQ of colls — what (apply concat ss)
;; means, but without realizing ss. Pulls one coll at a time, so mapcat /
;; (apply concat …) over an infinite source stays lazy.
;;
;; Emits ONE cseq cell per ELEMENT and nothing per collection boundary. Routing
;; through jolt-concat instead — (jolt-concat inner (make-lazy-seq …)) — cost a
;; lazyseq node + closure for the tail, a second node + closure inside
;; jolt-concat (plus its variadic rest-args list), and a third through
;; `apply jolt-concat` when forced: ~3 nodes and ~5 closures per inner
;; collection, which dominates when the inner colls are small (mapcat over
;; 2-element lists is the common shape).
;;
;; An empty inner coll is skipped without emitting a cell.
;;
;; The pending tail holds the REMAINING colls, never the outer cell of the coll
;; being walked: that cell's first IS the coll, so holding it pinned every element
;; of the walk -- the whole tree, for a tree-seq at its root (writ's prover held
;; 9M cells, 3.8GB live, where the JVM held 256MB). The reference starts each coll
;; as (cat (first zs) (next zs)), advancing the outer seq as the coll starts, and
;; this does the same, which is also the reference's realization count.
;;
;; The LAST coll is returned as it is, not copied, as the reference's concat
;; does, and it is what keeps nested concats linear: tree-seq nests one mapcat
;; per level, so copying the last coll at every level cost each element its
;; depth (a 4000-deep chain took 1.6s to walk against the JVM's 1ms).
;; outer/inner are top-level rather than a named let, so a cell's tail can name
;; them instead of closing over them (seq.ss lazy-src).
(define (lazy-concat-outer s)
  (if (jolt-nil? s)
      jolt-empty-list
      (let ((cur (jolt-seq (seq-first s)))
            (more (seq-step s)))
        (if (jolt-nil? more)
            (if (jolt-nil? cur) jolt-empty-list cur)   ; last: share it
            (lazy-concat-inner cur more)))))
(define (lazy-concat-inner cur more)
  (if (jolt-nil? cur)
      (lazy-concat-outer more)                         ; empty inner: skip, no cell
      (cseq-lazy (seq-first cur) (make-lazy-src lz-concat-more cur more))))
(define lz-concat-more
  (register-lazy-src! 'concat-more
    (lambda (cur more)
      (let ((nx (seq-step cur)))
        (if (jolt-nil? nx)
            (lazy-concat-outer more)                   ; boundary
            (lazy-concat-inner nx more))))))
;; A lazy source's arguments are image surface. 'concat-inner is the walk images
;; of format 9 and older carry, whose second argument is the outer cell of the
;; coll being walked rather than the colls after it; it restores into the walk
;; above.
(register-lazy-src! 'concat-inner
  (lambda (cur s)
    (let ((nx (seq-step cur)))
      (if (jolt-nil? nx)
          (lazy-concat-outer (seq-step s))
          (lazy-concat-inner nx (seq-step s))))))
(define (lazy-concat-seq ss) (lazy-concat-outer (jolt-seq ss)))

;; (apply f a b ... coll): spread the trailing seqable into the call.
;;
;; A registered variadic callee (see jolt-register-variadic!) takes its rest as a
;; seq, so the tail is NOT realized: peel exactly V+1 elements off fixed++tail and
;; call with the first V plus a lazy-rest box holding the remainder. That is the
;; JVM's RestFn.applyTo, and it makes (apply f (range)) over a variadic f return
;; instead of allocating until the process dies.
;;
;; V+1, not V, because Clojure ACCEPTS a fixed arity equal to the variadic
;; threshold and the fixed arity wins there:
;;   (apply (fn ([a b] :fixed2) ([a b & r] :var2)) [1 2])  =>  :fixed2
;; Calling with V args plus a box would be V+1 args and would wrongly select the
;; variadic arity. At V+1 real elements the variadic arity is unambiguous, because
;; a fixed arity with MORE params than the variadic one is a compile error.
;; Fewer than V+1 available means the call is one of the small fixed arities:
;; fall through to the eager path, which is finite and settles arity selection
;; and any ArityException exactly as before.
;;
;; jolt-concat keeps its own arm rather than registering: it is lazy in its rest
;; but hand-written, and lazy-concat-seq is a better lowering than a boxed rest
;; would be (it walks the colls lazily as well as the tail).
;;
;; Peel exactly n elements off a seq: (peeled-list . rest-seq), or #f if the seq
;; is shorter than n. Only n elements are ever forced.
(define (jolt-peel n s)
  (let loop ((i 0) (s (jolt-seq s)) (acc '()))
    (cond ((fx=? i n) (cons (reverse acc) s))
          ((jolt-nil? s) #f)
          (else (loop (fx+ i 1) (seq-step s) (cons (seq-first s) acc))))))
;; clojure.lang.IFn.applyTo on a deftype/defrecord/reify that DECLARES it: the
;; JVM's apply is (.applyTo f (seq args)) for every IFn that is not an AFn, which
;; is the only way such a type can be called with more arguments than it has an
;; invoke arity for. Without it `apply` re-dispatched through jolt-invoke, which
;; looks for `invoke` alone and matches it by argument count — so a 21-parameter
;; varargs invoke was treated as a fixed 21-arg method and anything past it was
;; an ArityException. sci.lang.Var is exactly such a value, and SCI compiles a
;; call with 3+ arguments to (apply f args), so no SCI-evaluated call to a
;; variadic core fn could carry more than 21 arguments.
(define (jolt-apply-to-method f) (iface-method f "applyTo" #f))
;; The whole argument list of a call that takes every argument: fixed++tail. A
;; vector tail is read by index, without the seq a seq->list walk would make.
(define (apply-arg-list fixed tail)
  (let ((t (if (pvec? tail)
               (let loop ((i (fx- (pvec-cnt tail) 1)) (acc '()))
                 (if (fx<? i 0) acc (loop (fx- i 1) (cons (pvec-nth-in-range tail i) acc))))
               (seq->list (jolt-seq tail)))))
    (if (null? fixed) t (append fixed t))))
;; Generate a direct call for each arity that fits in a vector tail. At
;; arity k the accumulated indices are 0 through k-1. Stopping at eight
;; forced wider record constructors to build and then traverse a list.
(define-syntax apply-vector-tail
  (syntax-rules ()
    ((_ f v n (i ...) (arm ...) (k more ...))
     (apply-vector-tail f v n (i ... k)
                        (arm ... ((k) (f (vector-ref v i) ...))) (more ...)))
    ((_ f v n (i ...) (arm ...) ())
     (case n arm ...))))
;; A procedure called with every argument, arity-checked as jolt-invoke does.
(define (apply-proc-eager f fixed tail)
  (cond
    ;; Registered variadics with a nonempty rest already took the lazy path.
    ;; A sliced vector can have elements outside its tail even when short.
    ((and (null? fixed) (pvec? tail) (fx<=? (pvec-cnt tail) 32)
          (fx=? (pvec-cnt tail) (vector-length (pvec-tail tail))))
     (let ((n (pvec-cnt tail)) (v (pvec-tail tail)))
       (unless (fxlogbit? n (procedure-arity-mask f))
         (jolt-proc-arity-error f n))
       (apply-vector-tail f v n () ()
                          (0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15
                           16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 32))))
    (else
     ;; Two arguments in a reference array are common for query predicates.
     ;; Keep the arity check but skip the ArraySeq and argument list.
     (let ((a (and (null? fixed) (ref-array-backing tail))))
       (if (and a (fx=? (vector-length a) 2))
           (jolt-invoke f (vector-ref a 0) (vector-ref a 1))
           (let* ((args (apply-arg-list fixed tail)) (n (length args)))
             (unless (fxlogbit? n (procedure-arity-mask f))
               (jolt-proc-arity-error f n))
             (apply f args)))))))
(define (jolt-apply* f fixed tail)
  (let ((v (and (procedure? f) (variadic-fixed-arity-of f))))
    (cond
      ((eq? f jolt-concat)
       ;; the reference's RestFn.applyTo first measures the args against concat's
       ;; two required ones (RT.boundedLength(args, 2)): three next() calls, so
       ;; the fourth coll is realized before any element is asked for
       (let ((s (fold-right jolt-cons (jolt-seq tail) fixed)))
         (let walk ((x s) (i 0))
           (when (and (fx<? i 3) (not (jolt-nil? x))) (walk (jolt-next x) (fx+ i 1))))
         (lazy-concat-seq s)))
      ;; registered variadic, RestFn.applyTo: with more than V arguments the
      ;; variadic arity gets the first V and, as its rest, the argument seq
      ;; past them — that seq itself, so (apply f [1 2 3]) hands f the vector's
      ;; own ChunkedSeq and (apply f a-list) the list. V or fewer settle on a
      ;; fixed arity (or an ArityException) through the eager call.
      ;;
      ;; RT.boundedLength(args, V) steps one past the rest's first element, so
      ;; the JVM realizes V+2 arguments before the call: (apply (fn [& r]) s)
      ;; realizes two of s. The look one past the rest matches that count.
      (v
       (let ((p (jolt-peel v (if (null? fixed)
                                 (jolt-seq tail)
                                 (fold-right cseq-realized (jolt-seq tail) fixed)))))
         (if (and p (not (jolt-nil? (cdr p))))
             (begin
               (seq-step (cdr p))
               ;; The common fixed prefixes can pass the box directly without
               ;; copying the peeled list to append one argument.
               (let ((r (make-lazy-rest (cdr p))) (xs (car p)))
                 (case v
                   ((0) (f r))
                   ((1) (f (car xs) r))
                   ((2) (f (car xs) (cadr xs) r))
                   ((3) (f (car xs) (cadr xs) (caddr xs) r))
                   (else (apply f (append xs (list r)))))))
             (apply-proc-eager f fixed tail))))
      ((procedure? f) (apply-proc-eager f fixed tail))
      ;; apply of nil reaches IFn.applyTo on a null reference
      ((jolt-nil? f) (jolt-nil-invoke-error "applyTo(clojure.lang.ISeq)"))
      ;; a type's own applyTo takes ONE seq of every argument (nil when there are
      ;; none), so the tail is not realized here either.
      ((jolt-apply-to-method f)
       => (lambda (m) (jolt-invoke m f (fold-right cseq-realized (jolt-seq tail) fixed))))
      (else (apply jolt-invoke f (apply-arg-list fixed tail))))))
(define jolt-apply
  (case-lambda
    ((f tail) (jolt-apply* f '() tail))
    ((f a tail) (jolt-apply* f (list a) tail))
    ((f . args)
     (let ((r (reverse args)))
       (jolt-apply* f (reverse (cdr r)) (car r))))))

;; ============================================================================
;; get-in — a path of keys without a reduce's dispatch on what the path is
;; ============================================================================
;; The reference reduces get over KS, so a Reduced found on the way ends the walk of
;; a vector's chunk and is the answer; a list is walked a key at a time, and so is any
;; KS given a not-found value.
(define get-in-absent (list 'absent))
(define jolt-get-in
  (case-lambda
    ((m ks)
     (if (pvec? ks)
         (let ((n (pvec-cnt ks)))
           (let walk ((m m) (idx 0))
             (if (fx=? idx n)
                 m
                 (let ((v (jolt-get m (pvec-nth-in-range ks idx) jolt-nil)))
                   (if (jolt-reduced? v) v (walk v (fx+ idx 1)))))))
         (let walk ((m m) (s (jolt-seq ks)))
           (if (jolt-nil? s)
               m
               (walk (jolt-get m (seq-first s) jolt-nil) (seq-step s))))))
    ((m ks not-found)
     (let walk ((m m) (s (jolt-seq ks)))
       (if (jolt-nil? s)
           m
           (let ((v (jolt-get m (seq-first s) get-in-absent)))
             (if (eq? v get-in-absent) not-found (walk v (seq-step s)))))))))

;; ============================================================================
;; assoc-in / update-in — direct pvec index walk + single-descent pmap update
;; ============================================================================
;; Avoids per-call closure allocation, cseq destructuring of vector paths,
;; double map lookup+assoc on array/HAMT pmaps, and jolt-apply on 0..3 extra
;; arguments. Empty ks ([], (), nil) matches Clojure's [k & ks] destructuring:
;; k = nil, single-level leaf assoc/update.
(define (jolt-assoc-in m ks v)
  (if (pvec? ks)
      (let ((n (pvec-cnt ks)))
        (if (fx=? n 0)
            (jolt-assoc3 m jolt-nil v)
            (let ((last (fx- n 1)))
              (let walk ((m m) (idx 0))
                (let ((k (pvec-nth-in-range ks idx)))
                  (if (fx=? idx last)
                      (jolt-assoc3 m k v)
                      (pmap-update-step m k ov (walk ov (fx+ idx 1)))))))))
      (let ((s (jolt-seq ks)))
        (if (jolt-nil? s)
            (jolt-assoc3 m jolt-nil v)
            (let walk ((m m) (s s))
              (let ((k (seq-first s)) (nx (seq-step s)))
                (if (jolt-nil? nx)
                    (jolt-assoc3 m k v)
                    (pmap-update-step m k ov (walk ov nx)))))))))

(define (update-in-vec0 m ks n f)
  (let ((proc? (procedure? f)))
    (if (fx=? n 0)
        (pmap-update-step m jolt-nil ov
          (if proc? (jolt-site-kept (f ov)) (jolt-invoke1 f ov)))
        (let ((last (fx- n 1)))
          (let walk ((m m) (idx 0))
            (let ((k (pvec-nth-in-range ks idx)))
              (pmap-update-step m k ov
                (if (fx=? idx last)
                    (if proc? (jolt-site-kept (f ov)) (jolt-invoke1 f ov))
                    (walk ov (fx+ idx 1))))))))))

(define (update-in-vec1 m ks n f a)
  (let ((proc? (procedure? f)))
    (if (fx=? n 0)
        (pmap-update-step m jolt-nil ov
          (if proc? (jolt-site-kept (f ov a)) (jolt-invoke2 f ov a)))
        (let ((last (fx- n 1)))
          (let walk ((m m) (idx 0))
            (let ((k (pvec-nth-in-range ks idx)))
              (pmap-update-step m k ov
                (if (fx=? idx last)
                    (if proc? (jolt-site-kept (f ov a)) (jolt-invoke2 f ov a))
                    (walk ov (fx+ idx 1))))))))))

(define (update-in-vec2 m ks n f a b)
  (if (fx=? n 0)
      (jolt-assoc3 m jolt-nil (jolt-invoke3 f (jolt-get m jolt-nil jolt-nil) a b))
      (let ((last (fx- n 1)))
        (let walk ((m m) (idx 0))
          (let ((k (pvec-nth-in-range ks idx)))
            (if (fx=? idx last)
                (jolt-assoc3 m k (jolt-invoke3 f (jolt-get m k jolt-nil) a b))
                (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) (fx+ idx 1)))))))))

(define (update-in-vec3 m ks n f a b c)
  (if (fx=? n 0)
      (jolt-assoc3 m jolt-nil (jolt-invoke4 f (jolt-get m jolt-nil jolt-nil) a b c))
      (let ((last (fx- n 1)))
        (let walk ((m m) (idx 0))
          (let ((k (pvec-nth-in-range ks idx)))
            (if (fx=? idx last)
                (jolt-assoc3 m k (jolt-invoke4 f (jolt-get m k jolt-nil) a b c))
                (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) (fx+ idx 1)))))))))

(define (update-in-vec* m ks n f a b c args)
  (if (fx=? n 0)
      (jolt-assoc3 m jolt-nil (jolt-apply f (jolt-get m jolt-nil jolt-nil) a b c args))
      (let ((last (fx- n 1)))
        (let walk ((m m) (idx 0))
          (let ((k (pvec-nth-in-range ks idx)))
            (if (fx=? idx last)
                (jolt-assoc3 m k (jolt-apply f (jolt-get m k jolt-nil) a b c args))
                (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) (fx+ idx 1)))))))))

;; (update-in m ks nil) is the NullPointerException the JVM's
;; (apply f (get m k) args) raises, thrown where f is called, after the walk.
(define (update-in-nil-fn . _) (jolt-nil-invoke-error "applyTo(clojure.lang.ISeq)"))
(define-syntax update-in-fn
  (syntax-rules () ((_ f) (if (jolt-nil? f) update-in-nil-fn f))))

(define jolt-update-in
  (jolt-register-variadic-literal! 6
    (case-lambda
      ((m ks f)
       (let ((f (update-in-fn f)))
         (if (pvec? ks)
             (update-in-vec0 m ks (pvec-cnt ks) f)
             (let ((s (jolt-seq ks)))
               (if (jolt-nil? s)
                   (jolt-assoc3 m jolt-nil (jolt-invoke1 f (jolt-get m jolt-nil jolt-nil)))
                   (let walk ((m m) (s s))
                     (let ((k (seq-first s)) (nx (seq-step s)))
                       (if (jolt-nil? nx)
                           (jolt-assoc3 m k (jolt-invoke1 f (jolt-get m k jolt-nil)))
                           (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) nx))))))))))
      ((m ks f a)
       (let ((f (update-in-fn f)))
         (if (pvec? ks)
             (update-in-vec1 m ks (pvec-cnt ks) f a)
             (let ((s (jolt-seq ks)))
               (if (jolt-nil? s)
                   (jolt-assoc3 m jolt-nil (jolt-invoke2 f (jolt-get m jolt-nil jolt-nil) a))
                   (let walk ((m m) (s s))
                     (let ((k (seq-first s)) (nx (seq-step s)))
                       (if (jolt-nil? nx)
                           (jolt-assoc3 m k (jolt-invoke2 f (jolt-get m k jolt-nil) a))
                           (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) nx))))))))))
      ((m ks f a b)
       (let ((f (update-in-fn f)))
         (if (pvec? ks)
             (update-in-vec2 m ks (pvec-cnt ks) f a b)
             (let ((s (jolt-seq ks)))
               (if (jolt-nil? s)
                   (jolt-assoc3 m jolt-nil (jolt-invoke3 f (jolt-get m jolt-nil jolt-nil) a b))
                   (let walk ((m m) (s s))
                     (let ((k (seq-first s)) (nx (seq-step s)))
                       (if (jolt-nil? nx)
                           (jolt-assoc3 m k (jolt-invoke3 f (jolt-get m k jolt-nil) a b))
                           (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) nx))))))))))
      ((m ks f a b c)
       (let ((f (update-in-fn f)))
         (if (pvec? ks)
             (update-in-vec3 m ks (pvec-cnt ks) f a b c)
             (let ((s (jolt-seq ks)))
               (if (jolt-nil? s)
                   (jolt-assoc3 m jolt-nil (jolt-invoke4 f (jolt-get m jolt-nil jolt-nil) a b c))
                   (let walk ((m m) (s s))
                     (let ((k (seq-first s)) (nx (seq-step s)))
                       (if (jolt-nil? nx)
                           (jolt-assoc3 m k (jolt-invoke4 f (jolt-get m k jolt-nil) a b c))
                           (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) nx))))))))))
      ((m ks f a b c . more)
       ;; f unwrapped: jolt-apply raises the nil-f error without realizing args
       (let ((args (jolt-rest-seq more)))
         (if (pvec? ks)
             (update-in-vec* m ks (pvec-cnt ks) f a b c args)
             (let ((s (jolt-seq ks)))
               (if (jolt-nil? s)
                   (jolt-assoc3 m jolt-nil (jolt-apply f (jolt-get m jolt-nil jolt-nil) a b c args))
                   (let walk ((m m) (s s))
                     (let ((k (seq-first s)) (nx (seq-step s)))
                       (if (jolt-nil? nx)
                           (jolt-assoc3 m k (jolt-apply f (jolt-get m k jolt-nil) a b c args))
                           (jolt-assoc3 m k (walk (jolt-get m k jolt-nil) nx)))))))))))))

;; ============================================================================
;; even? / odd? / identity — usable in fn AND value position (map/filter). Return
;; Scheme #t/#f (= jolt true/false).
;; ============================================================================
;; N as the exact integer whose parity is asked, a bignum or a BigInteger proxy
;; too; anything but an integer is refused, as the JVM does.
(define (parity-int n)
  (unless (jolt-integer? n)
    (jolt-throw (jolt-host-throwable
                 "java.lang.IllegalArgumentException"
                 (string-append "Argument must be an integer: "
                                (guard (e (#t "?")) (jolt-str n))))))
  (if (number? n) n (jolt-integral-value-slow n 64)))
(define (jolt-even? n) (if (fixnum? n) (fx=? (fxand n 1) 0) (even? (parity-int n))))
(define (jolt-odd? n) (if (fixnum? n) (fx=? (fxand n 1) 1) (odd? (parity-int n))))
;; Spliced, like the predicates in values.ss (see jolt-nil? there for why). This
;; one is pure overhead when called: the whole body is the argument.
(define (jolt-identity-fn x) x)
(define-syntax jolt-identity
  (syntax-rules ()
    ((_ e) e)
    ((_ e ...) (jolt-identity-fn e ...))))

;; ============================================================================
;; keys / vals — return seqs (nil on the empty map), HAMT-iteration order
;; ============================================================================
;; keys/vals of anything empty is nil (RT.keys over a nil seq); a non-empty
;; non-map still fails (its elements are not MapEntries).
;; Like RT.keys/vals, a non-map argument is any seq of map entries — (keys
;; (filter pred a-map)) walks the entries.
;; An element the JVM could not cast to Map.Entry is a ClassCastException naming
;; its class — never a nil, and never a stray index into whatever the element
;; happened to be ((keys ["ab"]) must throw, not hand back the strings' first
;; characters). A plain 2-element vector is accepted where the JVM casts: jolt
;; reads a vector of pairs as a seq of entries, a documented superset.
(define (entry-like? e)
  (or (and (pvec? e) (= 2 (pvec-count e)))
      (jolt-host-entry? e)))
;; idx picks the half; the flavor says which half, since the JVM has a class for
;; each (APersistentMap$KeySeq / $ValSeq).
(define (entry-seq-part m idx kind)
  (let loop ((s (jolt-seq m)) (acc '()))
    (if (jolt-nil? s)
        (list->cseq/k (reverse acc) kind)
        (let ((e (seq-first s)))
          (unless (entry-like? e) (jolt-cast-throw e "java.util.Map$Entry"))
          (loop (seq-step s) (cons (jolt-nth e idx jolt-nil) acc))))))
(define (jolt-keys m)
  (cond ((jolt-nil? m) jolt-nil)
        ((pmap? m) (pmap-view-seq m 1 sk-key-seq))
        ((jolt-nil? (jolt-seq m)) jolt-nil)
        ((pmap? (jolt-seq m)) (pmap-view-seq m 1 sk-key-seq))
        (else (entry-seq-part m 0 sk-key-seq))))
(define (jolt-vals m)
  (cond ((jolt-nil? m) jolt-nil)
        ((pmap? m) (pmap-view-seq m 2 sk-val-seq))
        ((jolt-nil? (jolt-seq m)) jolt-nil)
        ((pmap? (jolt-seq m)) (pmap-view-seq m 2 sk-val-seq))
        (else (entry-seq-part m 1 sk-val-seq))))

;; ============================================================================
;; sequential equality + hash (hooks called from values.ss / collections.ss);
;; consistent with the persistent vector's element-wise =/hash so a vector and a
;; list of the same elements are jolt= and hash alike.
;; ============================================================================
;; How many elements X has, when that is known without walking or realizing
;; anything -- #f otherwise. The JVM's Counted, as ASeq.equiv and
;; APersistentVector.doEquiv consult it: a vector, (), a counted cell (cseqn: a
;; list, a string/array/reverse-vector seq), a vector's own seq, and a range whose
;; next chunk is not yet built (range-rest-count).
(define (seq-known-count x)
  (cond ((pvec? x) (pvec-count x))
        ((cseqn? x) (cseqn-cnt x))
        ((cseqv? x)
         (let ((here (fx- (pvec-count (cseqv-cvec x)) (cseqv-ci x))) (cr (cseqv-crest x)))
           (if cr
               (let ((k (range-rest-count cr))) (and k (+ here k)))
               here)))
        ((empty-list-t? x) 0)
        (else #f)))
;; Two sequential colls whose counts are both known and differ are unequal, so the
;; walk is skipped -- ASeq.equiv's `this instanceof Counted && obj instanceof
;; Counted && count() != count()`. Only when BOTH are known: counting a lazy side
;; would realize it, which the walk below may never have to do.
(define (seq=? a b)
  (let ((ca (seq-known-count a)))
    (if (and ca (let ((cb (seq-known-count b))) (and cb (not (= ca cb)))))
        #f
        (seq=?-walk a b))))
(define (seq=?-walk a b)
  (let loop ((sa (jolt-seq a)) (sb (jolt-seq b)))
    (cond ((and (jolt-nil? sa) (jolt-nil? sb)) #t)
          ((or (jolt-nil? sa) (jolt-nil? sb)) #f)
          ;; jolt=2, not the variadic jolt=: the latter conses a rest list per element.
          ((jolt=2 (seq-first sa) (seq-first sb)) (loop (seq-step sa) (seq-step sb)))
          (else #f))))
(define (seq-hash x)
  ;; JVM-compatible ordered-collection hash (Murmur3.hashOrdered via mixCollHash).
  ;; Routed through the per-object caches (hasheq.ss, runtime forward refs):
  ;; pvec's field, a cseq/lazyseq head's side-table entry; anything else
  ;; computes directly as before. Values are unchanged either way.
  (if (pvec? x) (pvec-hasheq-cached x) (seq-hasheq-cached x)))
