;; stream-lock.ss — one thread at a time inside a java.io stream.
;;
;; The JDK's streams, readers and writers hold a lock of their own around each call.
;; Here they work a Chez port, or a buffer and an index into it, and two threads in one
;; at once lose, repeat and garble what goes through. So a stream object has a lock,
;; and the methods registered for its tag run under it. The registry puts the lock
;; around each of them (host-static.ss guard-host-methods!), a library's included, so
;; no method can be added without it. Code that works a stream's port without going
;; through a method (slurp, spit, io/copy) takes the lock with call-with-stream.
;;
;; The lock is a box with the monitor the calls run under (concurrency.ss), which a
;; fiber parks for and keeps across a park, and which its owner may enter again. The
;; box holds #f until something needs the monitor: until there is a second thread
;; (jolt-mt?, values.ss) no two calls can meet, and none takes it. What can start that
;; thread in the middle of a call is the program's own code, so a stream over one of
;; the program's streams has its monitor from the start. A call that needs only what the
;; stream has buffered, as most do, takes the monitor another way, at a fraction of the
;; cost (stream-call, below).
;;
;; A stream made over another has the other's lock: the two work one port, or the one
;; calls the other from inside its own methods.
;;
;; The program's code runs under a lock only where the JDK runs it under one: in the
;; read, write, flush and close of a stream that is wrapped, and in the arguments of a
;; format. The text of a value is made before the lock is taken, and a value printed
;; into a writer goes there in blocks (io-streams.ss print-to-char-writer), with no
;; lock held in between.

(define-record-type jstream
  (parent jhost)
  ;; LOCK: the box, or #f for a stream that keeps threads apart by itself or that one
  ;; print has to itself. PRINTS: the ports prints into this writer go through
  ;; (io-streams.ss jprint). HALF: the high surrogate unit that was the last thing
  ;; written, waiting for its low one (host-static-classes.ss sink-text), or #f.
  (fields lock (mutable prints) (mutable half))
  (nongenerative jolt-jstream-v1)
  (sealed #t)
  (protocol (lambda (new) (lambda (tag state lock) ((new (io-stream-tag tag) state) lock '() #f)))))
;; A stream's tag is one of these strings itself, so that asking which stream a value is,
;; as each layer of a method does once a byte, compares no characters.
(define in-stream-tag "in-stream")
(define out-stream-tag "out-stream")
(define char-reader-tag "char-reader")
(define char-writer-tag "char-writer")
(define reader-adapter-tag "reader-adapter")
(define string-reader-tag "string-reader")
(define print-stream-tag "print-stream")
(define io-stream-tags
  (list in-stream-tag out-stream-tag char-reader-tag char-writer-tag reader-adapter-tag string-reader-tag
        pushback-reader-tag line-numbering-pushback-reader-tag print-stream-tag))
(define (io-stream-tag tag) (let ((known (member tag io-stream-tags))) (if known (car known) tag)))
(define (in-stream? x) (and (jstream? x) (eq? (jhost-tag x) in-stream-tag)))
(define (out-stream? x) (and (jstream? x) (eq? (jhost-tag x) out-stream-tag)))
(define (char-reader? x) (and (jstream? x) (eq? (jhost-tag x) char-reader-tag)))
(define (char-writer? x) (and (jstream? x) (eq? (jhost-tag x) char-writer-tag)))
(define (reader-adapter? x) (and (jstream? x) (eq? (jhost-tag x) reader-adapter-tag)))
(define (print-stream? x) (and (jstream? x) (eq? (jhost-tag x) print-stream-tag)))
(define jstream-prints-slot 3)   ; after tag, state and lock
(define (jstream-prints-cas! x old new) (sa-record-cas! x jstream-prints-slot old new))

(define (new-stream-lock) (box #f))
;; A lock that is taken from the first call on.
(define (new-program-lock) (box (make-stream-monitor)))
;; The lock of a stream made over INNER: INNER's own, or a new one.
(define (stream-lock-over inner)
  (cond ((and (jstream? inner) (jstream-lock inner)))
        ((or (jhost? inner) (jolt-nil? inner)) (new-stream-lock))
        (else (new-program-lock))))
(define (stream-monitor lock)
  (or (unbox lock)
      (begin (sa-box-cas! lock #f (make-stream-monitor)) (stream-monitor lock))))
(define (stream-lock-mine? m) (eq? (monitor-owner-id m) (monitor-self)))
(define (stream-locked m thunk)
  (if (and (vector-ref m (monitor-word-slot)) (stream-lock-mine? m))
      (thunk)
      (jolt-call-with-monitor m thunk)))

;; The monitor that a call on SELF has to have now, or #f.
(define-syntax stream-monitor-now
  (syntax-rules ()
    ((_ self)
     (let ((lock (jstream-lock self)))
       (and lock (or (unbox lock) (and jolt-mt? (stream-monitor lock))))))))
;; CALL under SELF's lock. HELD is how the same call goes when it needs nothing but what
;; the stream holds already, or #f. Most calls of a byte, a character or a line need no
;; more, and monitor-quick (locks.ss) gives them the lock for a moment, at a fraction of
;; what stream-locked costs. Its rules are HELD's: it is short, and it does not raise,
;; wait, take the lock of this or another stream, or reach the program's code. It answers
;; #f before it has changed anything, and then CALL runs, as it does from the time a close
;; has run beside another call (stream-soon).
(define-syntax stream-call
  (syntax-rules ()
    ((_ self #f call)
     (let ((m (stream-monitor-now self)))
       (if m (stream-locked m (lambda () call)) call)))
    ((_ self held call)
     (let ((m (stream-monitor-now self)))
       (if m
           (or (stream-quick m held) (stream-locked m (lambda () call)))
           (or held call))))))
;; HELD's value under SELF's lock, and #f when it cannot answer or another call has the
;; stream.
(define-syntax stream-held
  (syntax-rules ()
    ((_ self held)
     (let ((m (stream-monitor-now self)))
       (if m (stream-quick m held) held)))))
(define-syntax stream-quick
  (syntax-rules ()
    ((_ m held) (monitor-quick m (and (not (sa-uvector-ref m (monitor-passed-slot))) held)))))
;; HELD for the method NAME of TAG's streams, a procedure of the stream and the arguments.
;; It is registered before the method is.
(define stream-held-methods '())   ; ((tag . name) . held)
(define (register-held-method! tag name held)
  (set! stream-held-methods (cons (cons (cons tag name) held) stream-held-methods)))
;; The fields and the state of a stream as HELD reads them, unchecked: SELF is known to be
;; a jstream, and its state to have the slots its constructor made.
(define-syntax held-state (syntax-rules () ((_ self) (sa-record-slot self 1))))   ; after the tag
(define-syntax held-prints (syntax-rules () ((_ self) (sa-record-slot self 3))))
(define-syntax held-half (syntax-rules () ((_ self) (sa-record-slot self 4))))
(define-syntax held-ref (syntax-rules () ((_ st i) (sa-uvector-ref st i))))
(define-syntax held-set! (syntax-rules () ((_ st i v) (sa-uvector-set! st i v))))
;; How far HELD looks for the end of a line: a longer one is read as any other call is.
(define held-line-length 65536)
;; THUNK under X's lock, when X is a stream that has one.
(define (call-with-stream x thunk)
  (if (jstream? x) (stream-call x #f (thunk)) (thunk)))

;; A call that must not wait for a read another thread has blocked in: it takes the
;; lock if that comes free within a moment, and else answers (LATE). Without LATE it is a
;; close, and runs beside the other call. A monitor-quick blocks in nothing, so that one is
;; waited for.
(define stream-patience-ms 20)
(define (stream-late) stream-late)
(define (stream-soon lock thunk late)
  (let ((m (stream-monitor lock)))
    (if (stream-lock-mine? m)
        (thunk)
        (let ((r (jolt-try-with-monitor m thunk stream-late)))
          (if (not (eq? r stream-late))
              r
              (let ((deadline (ms->deadline-millis stream-patience-ms)))
                (let loop ()
                  (monitor-poll-round!)
                  (let ((r (jolt-try-with-monitor m thunk stream-late)))
                    (cond ((not (eq? r stream-late)) r)
                          ((and (mono-due? deadline) (if late (monitor-kept? m) (monitor-pass! m)))
                           ((or late thunk)))
                          (else (loop)))))))))))

;; The method F of a tag that is guarded. MASK is the numbers of arguments it is declared
;; for (host-static.ss host-arity-declared), and HELD #f or what register-held-method! has
;; for it. The shapes are those of read, write and their like, which are called once a
;; character.
(define (stream-method f mask held)
  (define-syntax under
    (syntax-rules () ((_ self arg ...) (stream-call self #f (f self arg ...)))))
  (define-syntax held-or-under
    (syntax-rules () ((_ self arg ...) (stream-call self (held self arg ...) (f self arg ...)))))
  (if held
      (case mask
        ((2) (lambda (self) (held-or-under self)))
        ((20) (case-lambda ((self a) (held-or-under self a)) ((self a b c) (under self a b c))))
        ((22) (case-lambda ((self) (held-or-under self)) ((self a) (under self a)) ((self a b c) (under self a b c))))
        (else (error 'stream-method "no such shape for a held method" mask)))
      (case mask
        ((2) (lambda (self) (under self)))
        ((4) (lambda (self a) (under self a)))
        ((6) (case-lambda ((self) (under self)) ((self a) (under self a))))
        ((20) (case-lambda ((self a) (under self a)) ((self a b c) (under self a b c))))
        ((22) (case-lambda ((self) (under self)) ((self a) (under self a)) ((self a b c) (under self a b c))))
        (else (make-arity-wrapper-procedure
                (lambda (self . args) (stream-call self #f (apply f self args)))
                mask #f)))))
(define (call-with-stream-soon x thunk late)
  (call-with-lock-soon (and (jstream? x) (jstream-lock x)) thunk late))
;; LOCK is a stream's, or #f.
(define (call-with-lock-soon lock thunk late)
  (if (or (not lock) (and (not jolt-mt?) (not (unbox lock))))
      (thunk)
      (stream-soon lock thunk late)))
;; …and of a close, an available or a ready, which take the stream alone.
(define (stream-soon-method f late)
  (lambda (self) (call-with-stream-soon self (lambda () (f self)) (and late (lambda () (late self))))))

;; Guard TAG. FREE names the methods that run without the lock: they touch neither port
;; nor buffer, or take it themselves. FREE-ON is an alist from a name of one argument to a
;; question: the method is free on the streams the question is true of. SOON is an alist
;; from a name to what the method answers when another call holds the stream, #t for a
;; close, which runs all the same: it is how a program ends that call.
(define (guard-stream-methods! tag free free-on soon)
  (guard-host-methods! tag
    (lambda (row f mask)
      (define name (overload-method-name row))
      (define (under-lock)
        (stream-method f mask (cond ((assoc (cons tag name) stream-held-methods) => cdr) (else #f))))
      (cond ((or (member name free) (member name stream-free-methods)) #f)
            ((assoc name free-on)
             => (lambda (e)
                  (let ((free? (cdr e)) (locked (under-lock)))
                    (lambda (self) (if (free? self) (f self) (locked self))))))
            ((assoc name soon)
             => (lambda (e) (stream-soon-method f (and (not (eq? (cdr e) #t)) (cdr e)))))
            (else (under-lock))))))
;; print for the row of one overload, print(Object): it takes the lock as its method does.
(define (overload-method-name row)
  (let loop ((i 0))
    (cond ((fx=? i (string-length row)) row)
          ((char=? (string-ref row i) #\() (substring row 0 i))
          (else (loop (fx+ i 1))))))
(define stream-free-methods
  '("markSupported" "toString" "hashCode" "equals" "getClass" "getEncoding" "getChannel" "getFD"))

(guard-stream-methods! "in-stream" '("transferTo" "skipNBytes") '()
  (list (cons "close" #t) (cons "available" (lambda (self) (in-stream-available-late self)))))
;; A close waits for a write in the stream, as the JDK's does: what a slow reader has not
;; taken yet still reaches it. A DataOutputStream is the exception. Only its write is
;; synchronized, so its close ends a write that a socket under it is blocked in.
(guard-stream-methods! "out-stream" '()
  (map (lambda (name) (cons name (lambda (self) (data-out-stream? self)))) '("flush" "close" "size"))
  '())
(define reader-soon (list (cons "close" #t) (cons "ready" (lambda (self) #f))))
(guard-stream-methods! "char-reader" '("transferTo") '() reader-soon)
(guard-stream-methods! "reader-adapter" '("transferTo") '() reader-soon)
(guard-stream-methods! "string-reader" '("transferTo") '() reader-soon)
(guard-stream-methods! "char-array-reader" '("transferTo") '() reader-soon)
(guard-stream-methods! "char-array-writer" '() '() '())
(guard-stream-methods! "pushback-reader" '("transferTo") '() reader-soon)
(guard-stream-methods! "char-writer" '("write" "append" "newLine") '() '())
(guard-stream-methods! "print-writer" '("print" "println" "append") '() '())
(guard-stream-methods! "print-writer-on" '("write" "append") '() '())
(guard-stream-methods! "print-stream" '("print" "println" "append") '() '())
(guard-stream-methods! "random-access-file" '() '() '())
