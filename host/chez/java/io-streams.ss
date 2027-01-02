;; java.io byte/char streams over Chez ports. Each stream is a jhost wrapping a
;; Chez port, so buffering, EOF and binary<->char transcoding come from Chez
;; rather than a hand-rolled buffer.
;;
;;   in-stream    #(binary-input-port)            FileInputStream / ByteArrayInputStream
;;   out-stream   #(binary-output-port extract acc) FileOutputStream / ByteArrayOutputStream
;;   char-reader  #(textual-input-port pending-lf?) FileReader / InputStreamReader
;;   char-writer  #(textual-output-port)           FileWriter / OutputStreamWriter
;;
;; Loaded after io.ss + natives-array.ss (uses make-jfile/slurp helpers + the
;; byte-array <-> bytevector bridge), and extends io.ss's reader-jhost? / slurp /
;; __close so the new readers/streams flow through slurp / line-seq / with-open.

;; one constructor under a class's simple and full name
(define (reg-ctor! names ctor) (for-each (lambda (n) (register-class-ctor! n ctor)) names))

;; --- byte input stream ------------------------------------------------------
;; The port is resolved through here rather than read straight out of the slot so
;; System/in can hold the SYMBOL 'stdin and open the process's standard input on
;; first use — the same live-resolution port-writer uses for 'out / 'err. A
;; program that never touches System/in never opens a handle on fd 0.
;;
;; This is the ONLY port jolt opens on fd 0, and everything that reads standard
;; input goes through it: System/in itself, the *in* reader below it, and the `-`
;; program source in cli-core.ss. A second port on the same descriptor buffers
;; ahead on its own, and whichever read first would eat input the other never
;; sees. Memoized under a mutex for the same reason across threads.
(define jolt-stdin-port-mu (make-mutex))
(define jolt-stdin-port-memo #f)
(define (jolt-stdin-binary-port)
  (unless jolt-stdin-port-memo
    (jolt-with-mutex jolt-stdin-port-mu
      (unless jolt-stdin-port-memo
        (set! jolt-stdin-port-memo (standard-input-port (buffer-mode block))))))
  jolt-stdin-port-memo)
;; Before a read that takes what PORT, the stdin port, already holds and waits
;; only when that is nothing.
(define-syntax jolt-stdin-about-to-read
  (syntax-rules ()
    ((_ port)
     (when (fx=? (binary-port-input-count port) 0)
       (jolt-show-process-output!)))))
(define (in-stream-port self)
  (let ((p (vector-ref (jhost-state self) 0)))
    (if (eq? p 'stdin)
        (let ((port (jolt-stdin-binary-port)))
          (jolt-stdin-about-to-read port)
          port)
        p)))
;; SELF, before a read that may wait whatever its port holds: to the end of the
;; input, or for a count.
(define (in-stream-reading-on self)
  (when (eq? (vector-ref (jhost-state self) 0) 'stdin) (jolt-show-process-output!))
  self)
;; state: #(port mark-supported? mark-pos). mark/reset are only honoured for a
;; source that declares support, which on the JVM means ByteArrayInputStream
;; (and BufferedInputStream) but NOT FileInputStream — a Chez file port is
;; seekable, so "can I seek" is the wrong test and would answer true where the
;; JVM answers false. The constructor says.
(define (make-in-stream port . opt)
  (make-jstream "in-stream" (vector port (and (pair? opt) (eq? (car opt) 'markable)) 0) (new-stream-lock)))
(define (in-stream-markable? self) (vector-ref (jhost-state self) 1))
(define (make-in-stream-markable port) (make-in-stream port 'markable))
;; A BufferedInputStream has no mark until mark is called, where a
;; ByteArrayInputStream starts with one at 0. #f in the mark slot says so.
(define (no-mark-yet! s) (vector-set! (jhost-state s) 2 #f) s)
;; The buffer of a BufferedInputStream over a stream that cannot seek, in the
;; markable slot in place of #t.
(define (in-stream-replay self)
  (let ((m (vector-ref (jhost-state self) 1))) (and (procedure? m) m)))
;; The JDK class a stream or reader was made as. One tag serves every byte
;; input stream (and one every output stream, one every port-backed Reader), so
;; the class is carried in the state, at a slot past every optional one: a
;; constructor names its class as it builds the value, before anything else
;; holds the state, and (class x) answers it (jolt-iad8f). A stream nothing
;; classed keeps the generic answer. The padding is #f, which is what each
;; optional slot reads as when absent.
(define stream-class-slot 9)
(define (stream-classed! x cls)
  (let* ((st (jhost-state x)) (n (vector-length st)))
    (if (fx>? n stream-class-slot)
        (vector-set! st stream-class-slot cls)
        (let ((v (make-vector (fx+ stream-class-slot 1) #f)))
          (do ((i 0 (fx+ i 1))) ((fx=? i n)) (vector-set! v i (vector-ref st i)))
          (vector-set! v stream-class-slot cls)
          (jhost-state-set! x v))))
  x)
(define (stream-class x)
  (let ((st (jhost-state x)))
    (and (vector? st) (fx>? (vector-length st) stream-class-slot)
         (vector-ref st stream-class-slot))))
;; A stream whose bytes a procedure produces, where the JDK's class decodes as it
;; reads (Base64.Decoder.wrap). State slot 11 holds #(fill available close check)
;; over the stream's own state:
;;   fill       (bv start len): the class's read(byte[],off,len) on a bytevector
;;              range — the count, or -1 at the end. read with a buffer calls it
;;              directly (after any bytes the port holds), so its count is the
;;              JDK's, and so is how far it reads into the source.
;;   available  the class's available(), an exact integer
;;   close      the class's close()
;;   check      raises the class's IOException when it has been closed
;; The port in slot 0 is for everything else (read(), readAllBytes, a Reader over
;; the stream). It refills through fill CHUNK bytes at most, so a read() never
;; waits on the source for more than the JDK's would.
(define in-stream-ops-slot 11)
(define (in-stream-ops x)
  (let ((st (and (jhost? x) (jhost-state x))))
    (and (vector? st) (fx>? (vector-length st) in-stream-ops-slot)
         (vector-ref st in-stream-ops-slot))))
(define (make-ops-in-stream over fill chunk available close check cls)
  (let ((v (make-vector (fx+ in-stream-ops-slot 1) #f)))
    (vector-set! v 0 (make-custom-binary-input-port
                      "ops-source"
                      (lambda (bv start n)
                        (let ((k (fill bv start (fxmin n chunk)))) (if (fx<? k 0) 0 k)))
                      ;; a Reader that closes the port it reads closes the class
                      #f #f close))
    (vector-set! v 2 0)
    (vector-set! v stream-class-slot cls)
    (vector-set! v in-stream-ops-slot (vector fill available close check))
    (make-jstream "in-stream" v (stream-lock-over over))))
;; read(buf) / read(buf, off, len) on such a stream: the bytes the port already
;; holds, then fill for the rest of the range. The array's own bytevector is
;; filled where it has one, so the bytes a read stored before an error raised
;; stay in the array, as they do on the JDK.
(define (in-stream-ops-read self ops rest)
  ((vector-ref ops 3))
  (let* ((buf (car rest))
         (_ (when (jolt-nil? buf) (raf-null-array!)))
         (off (if (pair? (cdr rest)) (jnum->exact (cadr rest)) 0))
         (len (if (pair? (cdr rest)) (jnum->exact (caddr rest)) (ja-len buf))))
    (check-from-index-size off len (ja-len buf) (in-stream-bare-range? self))
    (if (fx=? len 0)
        0
        (let* ((v (jolt-array-vec buf))
               (direct? (bytevector? v))
               (bv (if direct? v (make-bytevector len)))
               (start (if direct? off 0))
               (port (in-stream-port self))
               (k (fxmin len (port-buffered port)))
               (k (if (fx>? k 0) (get-bytevector-n! port bv start k) 0))
               (r (if (fx=? k len) 0 ((vector-ref ops 0) bv (fx+ start k) (fx- len k))))
               (n (if (fx<? r 0) (if (fx=? k 0) -1 k) (fx+ k r))))
          (when (and (not direct?) (fx>? n 0)) (ja-bv->bytes! bv 0 buf off n))
          n))))
;; read() from what the port holds, else #f (stream-lock.ss stream-held). A byte there is
;; the next one of every kind of in-stream but one: a DataInputStream over a stream that it
;; asks for each byte (slot 7).
(define (in-stream-held-byte self)
  (let* ((st (held-state self)) (p (held-ref st 0))
         (port (if (eq? p 'stdin) jolt-stdin-port-memo p)))
    (and port
         (fx>? (binary-port-input-count port) 0)
         (not (and (fx>? (vector-length st) 7) (held-ref st 7)))
         (get-u8 port))))
(register-held-method! "in-stream" "read" in-stream-held-byte)
;; What there is to read while another call has the stream, which only the source under
;; the port can say.
(define (in-stream-available-late self)
  (->num (cond ((piped-pipe self) => pipe-available)
               ((port-fionread (in-stream-port self)))
               (else 0))))
;; Two optional slots follow, each #f or absent on an ordinary stream: slot 3 is
;; a piped stream's shared pipe (piped-cell, below), slot 4 a
;; PushbackInputStream's pushback state (in-stream-pushback, below). Slot 5 is
;; a zip stream's record (zip-in-streams.ss); slot 6, on a SequenceInputStream
;; only, answers for its streams (in-stream-sequence).

;; The port behind a stream, or the JVM's IOException when it has been closed.
;; Reading a closed Chez port raises a classless host error instead, which no
;; (catch java.io.IOException …) can see and which prints with no class on it.
;; A piped stream does not close its port (it marks the shared pipe), so this
;; leaves those to pipe-read!'s own "Pipe closed".
;; A ByteArrayInputStream's port reads BV itself, from OFF up to END: what the program
;; writes into its array later is what the next read finds. Its close does nothing: the
;; array reads on.
(define byte-array-port-name "java.io.ByteArrayInputStream")
(define (open-byte-array-port bv off end)
  (let ((p (open-bytevector-input-port bv)))
    (set-port-name! p byte-array-port-name)
    (set-port-input-size! p end)
    (set-port-input-index! p off)
    p))
(define (byte-array-port? p) (eq? (port-name p) byte-array-port-name))
;; Slot 13: out-of-bounds ByteArrayInputStream state #(bv pos count mark) when
;; constructed with off < 0, off > n, or count < off (where Chez's bytevector
;; port cannot represent pos/count directly). Keeps JDK 21's exact semantics
;; without adding overhead to the normal in-range fast path.
(define bais-oob-slot 13)
(define (bais-oob x)
  (let ((st (and (jhost? x) (jhost-state x))))
    (and (vector? st) (fx>? (vector-length st) bais-oob-slot) (vector-ref st bais-oob-slot))))
(define (bais-s32 x)
  (let ((u (bitwise-and x #xffffffff)))
    (if (>= u #x80000000) (- u #x100000000) u)))
(define (bais-oob-avail b) (bais-s32 (- (vector-ref b 2) (vector-ref b 1))))
(define (bais-oob-read1 b)
  (let ((bv (vector-ref b 0)) (pos (vector-ref b 1)) (cnt (vector-ref b 2)))
    (if (< pos cnt)
        (let ((n (bytevector-length bv)))
          (when (or (< pos 0) (>= pos n))
            (throw-jvm 'ArrayIndexOutOfBoundsException
                       (string-append "Index " (number->string pos) " out of bounds for length " (number->string n))))
          (let ((v (bytevector-u8-ref bv pos)))
            (vector-set! b 1 (+ pos 1))
            (->num v)))
        -1)))
(define (bais-oob-copy-check bv pos)
  (let ((n (bytevector-length bv)))
    (when (or (< pos 0) (>= pos n))
      (throw-jvm 'ArrayIndexOutOfBoundsException
                 (string-append "arraycopy: source index " (number->string pos)
                                " out of bounds for byte[" (number->string n) "]")))))
(define (bais-oob-read-buf self b rest)
  (let-values (((buf off len) (in-stream-read-buf self rest)))
    (let ((bv (vector-ref b 0)) (pos (vector-ref b 1)) (cnt (vector-ref b 2)))
      (cond ((>= pos cnt) -1)
            ((eqv? len 0) 0)
            (else
             (bais-oob-copy-check bv pos)
             (let* ((avail (- cnt pos))
                    (k (min len avail))
                    (v (and (jolt-array? buf) (jolt-array-vec buf))))
               (if (bytevector? v)
                   (bytevector-copy! bv pos v off k)
                   (ja-bv->bytes! bv pos buf off k))
               (vector-set! b 1 (+ pos k))
               (->num k)))))))
(define (bais-oob-read-all b)
  (let ((bv (vector-ref b 0)) (pos (vector-ref b 1)) (cnt (vector-ref b 2)))
    (when (> pos cnt)
      (throw-jvm 'IllegalArgumentException
                 (string-append (number->string pos) " > " (number->string cnt))))
    (let ((n (bytevector-length bv)))
      (when (or (< pos 0) (> pos n))
        (bais-oob-copy-check bv pos))
      (let* ((len (- cnt pos)) (out (make-bytevector len)))
        (when (> len 0) (bytevector-copy! bv pos out 0 len))
        (vector-set! b 1 cnt)
        (make-jolt-array out 'byte)))))
(define (bais-oob-read-n b args)
  (let ((bv (vector-ref b 0)) (pos (vector-ref b 1)) (cnt (vector-ref b 2)))
    (if (= 1 (length args))
        (let ((len (jolt-box-int (car args))))
          (when (< len 0) (throw-jvm 'IllegalArgumentException "len < 0"))
          (if (or (= len 0) (>= pos cnt))
              (make-jolt-array (make-bytevector 0) 'byte)
              (begin
                (bais-oob-copy-check bv pos)
                (let* ((k (min len (- cnt pos))) (out (make-bytevector k)))
                  (bytevector-copy! bv pos out 0 k)
                  (vector-set! b 1 (+ pos k))
                  (make-jolt-array out 'byte)))))
        (let-values (((buf off len) (read-n-args args)))
          (if (or (= len 0) (>= pos cnt))
              (->num 0)
              (begin
                (bais-oob-copy-check bv pos)
                (let* ((k (min len (- cnt pos)))
                       (v (and (jolt-array? buf) (jolt-array-vec buf))))
                  (if (bytevector? v)
                      (bytevector-copy! bv pos v off k)
                      (ja-bv->bytes! bv pos buf off k))
                  (vector-set! b 1 (+ pos k))
                  (->num k))))))))
(define (bais-oob-skip b n)
  (let* ((n (jolt-box-long n))
         (avail (- (vector-ref b 2) (vector-ref b 1)))
         (k (if (< n avail) (if (< n 0) 0 n) avail)))
    (vector-set! b 1 (+ (vector-ref b 1) k))
    (->num k)))
(define (bais-oob-transfer b out)
  (let ((bv (vector-ref b 0)) (pos (vector-ref b 1)) (cnt (vector-ref b 2)))
    (let ((len (- cnt pos)))
      (when (> len 0)
        (when (jolt-nil? out)
          (throw-jvm 'NullPointerException
                     (jolt-null-invoke "java.io.OutputStream.write(byte[], int, int)" "out")))
        (bais-oob-copy-check bv pos)
        (let ((slice (make-bytevector len)))
          (bytevector-copy! bv pos slice 0 len)
          (vector-set! b 1 cnt)
          (record-method-dispatch out "write"
            (list->cseq (list (make-jolt-array slice 'byte) (->num 0) (->num len))))))
      (->num len))))
;; Slot 12: the stream a BufferedInputStream or a DataInputStream was made over, where
;; it reads that stream's port. Closing goes on to that stream's own close, which does
;; what closing the port would not: it tells a pipe's writer, closes a file's channel,
;; runs a program's method. A BufferedInputStream does that once and is closed itself,
;; whatever the wrapped stream does; a DataInputStream is as readable as the wrapped
;; one is after it.
(define wrapped-slot 12)
(define (in-stream-wrapped self)
  (let ((st (jhost-state self))) (and (fx>? (vector-length st) wrapped-slot) (vector-ref st wrapped-slot))))
;; An in-stream over WRAPPED that reads PORT: slots 0 to 2 as make-in-stream has them.
(define (make-in-stream-over wrapped port markable mark-at)
  (let ((st (make-vector (fx+ wrapped-slot 1) #f)))
    (vector-set! st 0 port)
    (vector-set! st 1 markable)
    (vector-set! st 2 mark-at)
    (vector-set! st wrapped-slot wrapped)
    (make-jstream "in-stream" st (stream-lock-over wrapped))))
(define closed-byte-port (let ((p (open-bytevector-input-port (bytevector)))) (close-port p) p))
(define (in-stream-close-wrapped! self wrapped)
  (let ((st (jhost-state self)))
    (cond ((data-in-stream? self)
           (record-method-dispatch wrapped "close" jolt-nil)
           (vector-set! st 0 (vector-ref (jhost-state wrapped) 0)))
          (else
           (vector-set! st wrapped-slot #f)
           (vector-set! st 0 closed-byte-port)
           (record-method-dispatch wrapped "close" jolt-nil)))))
;; Whose checks a call meets: a DataInputStream hands its arguments on.
(define (in-stream-origin-class self)
  (let ((wrapped (and (data-in-stream? self) (in-stream-wrapped self))))
    (if wrapped (in-stream-origin-class wrapped) (stream-class self))))
(define (in-stream-live-port self)
  (let ((port (in-stream-port self)))
    (when (port-closed? port) (in-stream-closed-throw self))
    port))
;; What a closed stream says, or the closed stream under an open wrapper.
(define (in-stream-closed-throw self)
  (let ((wrapped (in-stream-wrapped self)) (cls (stream-class self)))
    (when (and wrapped (in-stream? wrapped)) (in-stream-live-port wrapped))
    (cond ((equal? cls "java.io.FileInputStream") (io-throw "Stream Closed"))
          ((equal? cls "sun.nio.ch.ChannelInputStream")
           (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil))
          (else (io-throw "Stream closed")))))

;; InputStream.available: how many bytes can be read without blocking. jolt
;; answered 0, which the JVM's contract permits ("an estimate") but which leaves
;; (pos? (.available in)) false forever, so a loop written to drain what has
;; arrived never runs a single iteration.
;;
;; A seekable source knows its remainder exactly, and that is what
;; FileInputStream and ByteArrayInputStream answer. A pipe or a terminal has no
;; length, so the count is what Chez has buffered — and when the buffer is empty
;; but the descriptor is ready, one lookahead fills it: that consumes nothing and
;; turns the kernel's read into a real count. A port that cannot say whether it
;; is ready keeps whatever it has buffered, because a lookahead there would
;; block, and blocking is the one thing available must not do.
;;
;; The lookahead is the LAST resort. A descriptor is asked directly first —
;; ioctl(FIONREAD), the same syscall the JVM's available() makes — which is both
;; exact and free of side effects. Filling the buffer is a real read(2): the
;; bytes move from the kernel into the port, still readable through this stream
;; but no longer there for a descriptor handed to a subprocess, and the answer
;; is capped by the buffer. That is where a target without ioctl ends up.
(define (port-buffered port)
  (fx- (port-input-size port) (port-input-index port)))

;; FIONREAD — the kernel's own count of what can be read from a descriptor, the
;; same question the JVM's available() asks. It is the only way to answer for a
;; pipe or a terminal: those have no length, so everything else jolt can see is
;; what it has already buffered.
;;
;; ioctl is (int fd, unsigned long request, ...), and the binding says so. A
;; fixed-arity one puts the third argument in a register where Apple arm64's
;; callee reads the stack, and the call then returns SUCCESS with the
;; out-parameter untouched — a wrong count that looks like a right one.
;;
;; Resolved once and lazily, and #f when there is no ioctl to call: available
;; falls back to what it can see itself, which is what every platform without
;; this syscall gets.
(define fionread-request
  (if (eq? (sa-os-family) 'macos) #x4004667F #x541B))
(define fionread-fn 'unresolved)
(define (fionread-proc)
  (when (eq? fionread-fn 'unresolved)
    ;; a duplicate on a race is the same procedure, so this needs no lock
    (set! fionread-fn
          (and (not (eq? (sa-os-family) 'windows))
               (jolt-foreign-proc-safe (__varargs_after 2) "ioctl" '(int unsigned-long void*) 'int))))
  fionread-fn)

;; The count for descriptor FD, or #f when it cannot be had — no ioctl, or a
;; descriptor that does not answer FIONREAD (a regular file on macOS says ENOTTY).
(define (fd-waiting fd)
  (let ((f (fionread-proc)))
    (and f
         (let* ((out (sa-foreign-alloc 4))
                (n (guard (_ (#t #f))
                     (sa-foreign-set! 'int out 0 0)
                     (and (>= (f fd fionread-request out) 0)
                          (let ((c (sa-foreign-ref 'int out 0)))
                            (and (>= c 0) c))))))
           (sa-foreign-free out)
           n))))
;; A custom port keeps its state in closures nothing outside can ask, so what is
;; made as one registers how to answer for it: 'size, the size of the file behind
;; it; 'waiting, how many bytes a read would take without blocking, or #f; 'ready,
;; whether there are any.
(define port-probes (make-weak-eq-hashtable))   ; port -> alist
(define port-probes-mu (make-mutex))
(define (port-probe! port question answer)
  (jolt-with-mutex port-probes-mu
    (hashtable-set! port-probes port
      (cons (cons question answer) (hashtable-ref port-probes port '()))))
  port)
(define (port-probe port question)
  (let ((e (assq question (jolt-with-mutex port-probes-mu (hashtable-ref port-probes port '())))))
    (and e (cdr e))))
;; A read may answer 0 without the stream being at its end: it has nothing just now. A
;; Chez port can only say that it is at its end, so what is made over a program's stream
;; tells the two apart when asked 'again. A decoder refuses a read of nothing, as the
;; JDK's does; readAllBytes and its like read on.
(define (port-again? port)
  (let ((again? (port-probe port 'again))) (and again? (again?))))
(define (in-stream-again? self)
  (and (or (in-stream-wrapped self) (in-stream-pushback self) (in-stream-data-inner self))
       (port-again? (in-stream-port self))))
;; Whether N, which a read on IN answered, is such a 0. jolt's own streams may say -1 for it.
(define (read-gave-none? in n)
  (or (eqv? n 0) (and (< n 0) (in-stream? in) (in-stream-again? in))))
;; What a read of up to LEN bytes answers when SELF's port gave none. A
;; BufferedInputStream says -1 for a 0 too, unless the read is so long that it goes past
;; the buffer.
(define (in-stream-none self len)
  (if (and (in-stream-again? self)
           (not (and (fx<? len buffered-block-size) (equal? (stream-class self) "java.io.BufferedInputStream"))))
      0 -1))
;; What is left of SELF, up to N bytes or all for #f, as a bytevector.
(define (in-stream-bytes self n)
  (let ((port (in-stream-live-port (in-stream-reading-on self))))
    (let loop ((left n) (chunks '()) (total 0))
      (let* ((bv (if left (get-bytevector-n port left) (get-bytevector-all port)))
             (got (if (eof-object? bv) 0 (bytevector-length bv)))
             (chunks (if (fx=? got 0) chunks (cons bv chunks)))
             (total (fx+ total got)) (left (and left (fx- left got))))
        (if (and (not (eqv? left 0)) (in-stream-again? self))
            (loop left chunks total)
            (join-bytevectors chunks total))))))
;; CHUNKS, newest first and TOTAL bytes long, as one bytevector.
(define (join-bytevectors chunks total)
  (if (and (pair? chunks) (null? (cdr chunks)))
      (car chunks)
      (let ((all (make-bytevector total)))
        (let loop ((chunks chunks) (end total))
          (if (null? chunks)
              all
              (let ((start (fx- end (bytevector-length (car chunks)))))
                (bytevector-copy! (car chunks) 0 all start (fx- end start))
                (loop (cdr chunks) start)))))))
;; What the kernel holds for PORT, or #f when nothing can say.
(define (port-fionread port)
  (cond ((port-probe port 'waiting) => (lambda (waiting) (waiting)))
        (else
         (let ((fd (guard (_ (#t #f)) (port-file-descriptor port))))
           (and fd (fixnum? fd) (fx>=? fd 0) (fd-waiting fd))))))
;; The size of the file behind PORT, or #f when it is not a seekable file.
(define (port-file-size port)
  (cond ((port-probe port 'size) => (lambda (size) (size)))
        ((port-has-port-length? port) (port-length port))
        (else #f)))
;; What is left of a seekable source, or #f when it is not one. The two
;; predicates are not a promise: a port over a SOCKET descriptor answers #t to
;; both and then raises ESPIPE ("illegal seek") from port-position, so this asks
;; by trying rather than by asking.
(define (port-remaining port)
  (guard (_ (#t #f))
    (and (port-has-port-position? port)
         (let ((size (port-file-size port)))
           (and size (max 0 (- size (port-position port))))))))
(define (in-stream-available self)
  (let ((port (in-stream-live-port self))
        (p (piped-pipe self)))
    (cond
      ;; a stream a procedure fills answers its class's own count
      ((in-stream-ops self) => (lambda (ops) ((vector-ref ops 1))))
      ;; the stream a SequenceInputStream is on
      ((in-stream-sequence self)
       => (lambda (sequence)
            (let ((current (sequence 'current)))
              (+ (port-buffered port)
                 (if current (jnum->exact (record-method-dispatch current "available" jolt-nil)) 0)))))
      ;; a buffered stream's unread bytes, then the wrapped stream's own count
      ((in-stream-replay self)
       => (lambda (replay) (replay 'available #f)))
      ;; a pushback stream: what its port holds — the pushed-back bytes and any
      ;; block already pulled from the wrapped stream — plus the wrapped
      ;; stream's own count, asked through ITS available (a proxy's included)
      ((in-stream-pushback self)
       => (lambda (pb)
            (+ (port-buffered port)
               (jnum->exact (record-method-dispatch (pushback-inner pb) "available" jolt-nil)))))
      ;; a DataInputStream over a stream read through dispatch: what its port
      ;; holds plus the wrapped stream's own count
      ((in-stream-data-inner self)
       (+ (port-buffered port) (dis-d-available self)))
      ;; a piped stream holds its bytes in two places: what the writer has queued
      ;; and what an earlier read already pulled into the port's buffer
      (p (+ (port-buffered port) (pipe-available p)))
      (else (port-available port)))))
;; The same count for a bare byte port, whatever stream (if any) owns it.
(define (port-available port)
  (cond
    ((byte-array-port? port) (port-buffered port))
    ((port-remaining port) => values)
    ;; the kernel's count plus whatever was already pulled out of it into the
    ;; port's buffer — the bytes live in two places, as they do for a pipe
    ((port-fionread port) => (lambda (n) (+ (port-buffered port) n)))
    ((fx>? (port-buffered port) 0) (port-buffered port))
    ((guard (_ (#t #f)) (input-port-ready? port))
     (lookahead-u8 port)
     (port-buffered port))
    (else 0)))

;; --- will a read block? -------------------------------------------------------
;; Reader.ready() has to see through the layers a Reader is made of: the
;; decoder's own read-ahead, the byte port under it, and — for InputStreamReader
;; — the java.io stream under THAT. input-port-ready? on a custom Chez port
;; raises, so each one jolt builds for a Reader registers a 'ready probe (above).
;; Would reading a byte from BP answer without blocking?
(define (byte-port-ready? bp)
  (guard (_ (#t #f))
    (cond ((fx>? (port-buffered bp) 0) #t)
          ((port-probe bp 'ready) => (lambda (ready?) (ready?)))
          (else (> (port-available bp) 0)))))

;; InputStream.skip over a file moves the position instead of reading the bytes
;; through: to the end of a 20MB file that is one lseek, where reading took 12ms.
;; FileInputStream.skip is lseek(cur + n) and answers n, whether or not that is
;; past the end (the next read then answers -1), and a target before the start
;; of the file is IOException "Invalid argument", the errno text (JDK 25).
;;
;; A target the file system will not take (Long/MAX_VALUE on ext4, past its
;; s_maxbytes) is the same IOException there; macOS takes it. tmpfs and xfs on
;; Linux take it too, and the next read is then EINVAL, which reaches the caller
;; as the same "Invalid argument" (host-faults.ss port-errno-fault-message).
;;
;; Only a file stream takes this path: a port with no descriptor
;; (ByteArrayInputStream, a pipe's or a zip entry's custom port) or one that
;; cannot say where it is (a pipe or terminal on fd 0, which raises ESPIPE from
;; port-position) answers #f and keeps the reading loop. A pushback stream has
;; bytes of its own ahead of the port, so it stays on the loop too. A
;; BufferedInputStream over a file (the markable stream) goes no further than what its
;; buffer holds, and hands the skip to the file when that is nothing, as the JDK's
;; does. It answers 0 for n <= 0.
;; #f when the stream is not seekable, else the count skipped.
(define (in-stream-skip-by-seek! self port n)
  (and (not (and (in-stream-markable? self) (<= n 0)))
       (not (in-stream-pushback self))
       (not (piped-pipe self))
       (let ((pos (guard (_ (#t #f))
                    (and (port-file-descriptor port) (port-position port)))))
         (and pos
              (or (and (in-stream-markable? self) (in-stream-skip-held! self port pos n))
                  (let ((target (+ pos n)))
                    (when (< target 0) (io-throw "Invalid argument"))
                    (guard (_ (#t (io-throw "Invalid argument")))
                      (set-port-position! port target))
                    (->num n)))))))
;; A BufferedInputStream's skip in its buffer, POS being where it is in the file: how
;; far, or #f when the buffer is empty. With a mark that the JDK's buffer would still
;; have, an empty one is filled first, so that a reset finds what was skipped.
(define (in-stream-skip-held! self port pos n)
  (let* ((mark (vector-ref (jhost-state self) 2)) (mark? (and mark (< (- pos mark) 8192))))
    (when (and mark? (fx=? (port-buffered port) 0)) (lookahead-u8 port))
    (let ((k (min n (port-buffered port))))
      (and (or mark? (> k 0))
           (begin (set-port-input-index! port (fx+ (port-input-index port) k))
                  (->num k))))))

;; Files/newInputStream's stream is a ChannelInputStream over a seekable channel,
;; and its skip is the channel's (JDK 21): forward no further than the end of
;; the file, back no further than its start, answering how far it moved. #f
;; when the stream is some other kind or its port is not a seekable file (a
;; directory's stream), which keeps the other two ways.
(define (in-stream-skip-on-channel! self port n)
  (and (equal? (stream-class self) "sun.nio.ch.ChannelInputStream")
       (let ((pos (guard (_ (#t #f)) (and (port-has-port-position? port) (port-position port))))
             (size (guard (_ (#t #f)) (port-file-size port))))
         (and pos size
              (let ((to (if (> n 0) (min (+ pos n) size) (max (+ pos n) 0))))
                (set-port-position! port to)
                (->num (- to pos)))))))

;; InputStream.skip by reading: n <= 0 is 0, and the bytes go through a bounded
;; buffer, so a count past the end (Long/MAX_VALUE) stops at end of stream.
(define (in-stream-skip-by-reading! port n)
  (if (<= n 0)
      0
      (let ((buf (make-bytevector (min n 8192))))
        (let loop ((left n) (done 0))
          (if (zero? left)
              done
              (let ((k (get-bytevector-n! port buf 0 (min left 8192))))
                (cond ((not (eof-object? k)) (loop (- left k) (+ done k)))
                      ((port-again? port) (loop left done))
                      (else done))))))))

;; read(byte[]) and read(byte[],int,int)'s array, refused as the JDK refuses a
;; nil one: InputStream.read(byte[]) and most read(byte[],int,int)s take its
;; length first; FileInputStream's native read and the null tests of
;; PushbackInputStream and SequenceInputStream throw with no message. An
;; IndexOutOfBoundsException has none from FileInputStream and BufferedInputStream.
(define (in-stream-null-array self)
  (let ((cls (in-stream-origin-class self)))
    (cond ((equal? cls "sun.nio.ch.ChannelInputStream") (throw-null-array "bs"))
          ((or (equal? cls "java.io.FileInputStream") (equal? cls "java.io.PushbackInputStream")
               (in-stream-sequence self))
           (throw-jvm 'NullPointerException jolt-nil))
          (else (throw-null-array "b")))))
(define (in-stream-bare-range? self)
  (and (member (in-stream-origin-class self) '("java.io.FileInputStream" "java.io.BufferedInputStream")) #t))
(define (in-stream-read-buf self rest)
  (let ((buf (car rest)))
    (if (null? (cdr rest))
        (begin (when (jolt-nil? buf) (throw-null-array "b"))
               (values buf 0 (ja-len buf)))
        (let ((off (jolt-box-int (cadr rest))) (len (jolt-box-int (caddr rest))))
          (when (jolt-nil? buf) (in-stream-null-array self))
          (unless (range-within? off len (ja-len buf))
            (check-from-index-size off len (ja-len buf) (in-stream-bare-range? self)))
          (values buf off len)))))
;; asked first on each call, so that only a bad range costs finding out whose it is
(define (range-within? off len n)
  (and (fixnum? off) (fixnum? len) (fx>=? off 0) (fx>=? len 0) (fx<=? off (fx- n len))))
;; A closed FileInputStream or channel's stream looks at the arguments first, and a
;; read of no bytes is 0; every other stream says it is closed before that. A
;; SequenceInputStream past its last stream, or closed, answers -1 to anything.
(define (in-stream-args-first? self)
  (and (member (in-stream-origin-class self) '("java.io.FileInputStream" "sun.nio.ch.ChannelInputStream")) #t))
;; What a read of no bytes answers: 0, or -1 at the end of a ByteArrayInputStream.
(define (in-stream-read-none self)
  (if (and (equal? (in-stream-origin-class self) "java.io.ByteArrayInputStream")
           (fx=? (port-buffered (in-stream-port self)) 0))
      -1
      0))
(define (in-stream-read-into self rest)
  (if (and (in-stream-sequence self) (not ((in-stream-sequence self) 'current))
           (fx=? (port-buffered (in-stream-port self)) 0)
           ;; read(null) asks the array its length before it is about the stream
           (not (and (null? (cdr rest)) (jolt-nil? (car rest)))))
      -1
      (begin
        (when (port-closed? (in-stream-port self))
          (unless (in-stream-args-first? self) (in-stream-live-port self)))
        (let-values (((buf off len) (in-stream-read-buf self rest)))
          (if (eqv? len 0)
              (in-stream-read-none self)
              (let ((port (in-stream-live-port self)) (v (and (jolt-array? buf) (jolt-array-vec buf))))
                ;; STRAIGHT INTO THE ARRAY'S OWN BACKING. A byte array is backed by a
                ;; bytevector, which is exactly what the port fills, so the read needs
                ;; no buffer of its own: one per call, block-copied into the array,
                ;; copied the whole input a second time on its way through a decoder.
                (if (bytevector? v)
                    (let ((n (in-stream-read-some! self port v off len)))
                      (if (eof-object? n) (in-stream-none self len) n))
                    ;; a boxed backing: a promoted array, or an older image
                    (let* ((tmp (make-bytevector len))
                           (n (in-stream-read-some! self port tmp 0 len)))
                      (if (eof-object? n)
                          (in-stream-none self len)
                          (begin (ja-bv->bytes! tmp 0 buf off n) n))))))))))
;; readNBytes(byte[], int, int)'s arguments, checked.
(define (read-n-args args)
  (let ((buf (car args)) (off (jolt-box-int (cadr args))) (len (jolt-box-int (caddr args))))
    (when (jolt-nil? buf) (throw-null-array "b"))
    (check-from-index-size off len (ja-len buf) #f)
    (values buf off len)))
;; InputStream.skipNBytes, over the stream's own skip and read: a skip that moves
;; nothing may be at the end, which a read tells.
(define (in-stream-skip-exactly! self n)
  (let loop ((left (jolt-box-long n)))
    (when (> left 0)
      (let ((k (jnum->exact (record-method-dispatch self "skip" (jolt-list (->num left))))))
        (cond ((eqv? k 0)
               (when (eqv? -1 (jnum->exact (record-method-dispatch self "read" jolt-nil)))
                 (throw-jvm 'EOFException jolt-nil))
               (loop (- left 1)))
              ((<= 1 k left) (loop (- left k)))
              (else (io-throw "Unable to skip exactly"))))))
  jolt-nil)
(register-host-methods! "in-stream"
  (list
   (cons "read"
         (case-lambda
           ;; InputStream.read() returns the byte as an UNSIGNED int 0..255
           ;; (-1 at EOF) — the one place a byte is not signed, because the
           ;; return has to distinguish 0xff from end-of-stream.
           ;;
           ;; A pushback stream with nothing buffered asks the wrapped
           ;; stream's OWN read(), as the JVM's does (buffer, else
           ;; super.read()): a refill through the port would ask for a
           ;; whole block, and a reify's read(byte[],int,int) may well
           ;; block until it has all of it — the JVM's own default does.
           ((self)
            (cond ((bais-oob self) => bais-oob-read1)
                  (else
                   (let ((port (in-stream-live-port self)) (pb (in-stream-pushback self)))
                     (if (and pb (fx=? (port-buffered port) 0))
                         (record-method-dispatch (pushback-inner pb) "read" jolt-nil)
                         (let ((b (get-u8 port))) (if (eof-object? b) -1 (->num b))))))))
           ;; read(buf …) fills a byte-array, whose elements ARE signed.
           ;; Returns as soon as ANY byte is there, which is the JVM's
           ;; contract ("blocks until at least one byte is available") and
           ;; not "until the buffer is full": filling it first hung a read
           ;; over a pipe or a terminal, where the rest of the buffer only
           ;; arrives after whatever the program does with these bytes.
           ((self . rest)
            (cond ((bais-oob self) => (lambda (b) (bais-oob-read-buf self b rest)))
                  (else
                   (->num (if (in-stream-ops self)
                              (in-stream-ops-read self (in-stream-ops self) rest)
                              (in-stream-read-into self rest))))))))
   (cons "readAllBytes" (lambda (self)
                          (cond ((bais-oob self) => bais-oob-read-all)
                                (else (make-jolt-array (in-stream-bytes self #f) 'byte)))))
   (cons "skip" (lambda (self n)
                  (cond ((bais-oob self) => (lambda (b) (bais-oob-skip b n)))
                        (else
                         (let ((port (in-stream-live-port (in-stream-reading-on self))) (n (jolt-box-long n)))
                           (or (in-stream-skip-on-channel! self port n)
                               (in-stream-skip-by-seek! self port n)
                               (->num (in-stream-skip-by-reading! port n))))))))
   (cons "skipNBytes" in-stream-skip-exactly!)
   (cons "available" (lambda (self)
                       (cond ((bais-oob self) => (lambda (b) (->num (bais-oob-avail b))))
                             (else (->num (in-stream-available self))))))
   ;; PushbackInputStream.unread — see the pushback section below. Any other
   ;; stream has no such method, and says so the way every missing method does.
   (cons "unread" (lambda (self b . rest)
                    (if (in-stream-pushback self)
                        (in-stream-unread! self b rest)
                        (dispatch-miss self "unread" (cons b rest)))))
   ;; A piped stream marks its shared pipe instead of closing the Chez port: a
   ;; read after close has to raise the JVM's IOException, and a closed Chez port
   ;; raises a classless host error before the port's own reader is consulted.
   ;; A SequenceInputStream closes its streams and leaves its own port open:
   ;; a read after close is the end of input on the JVM, not an IOException.
   (cons "close" (lambda (self)
                   (let ((p (piped-pipe self)) (sq (in-stream-sequence self)))
                     (cond ((in-stream-wrapped self)
                            => (lambda (wrapped) (in-stream-close-wrapped! self wrapped)))
                           ((in-stream-ops self)
                            ;; the class closes; the port stays open and empty, so
                            ;; every later read reaches fill and its IOException
                            => (lambda (ops)
                                 (let ((port (in-stream-port self)))
                                   (unless (port-closed? port) (set-port-input-size! port 0)))
                                 ((vector-ref ops 2))))
                           (p (pipe-close-read! p)
                              (set-port-input-size! (in-stream-port self) 0))
                           (sq (sq 'close)
                               (set-port-input-size! (in-stream-port self) 0))
                           ((byte-array-port? (in-stream-port self)) (void))
                           (else (let ((port (in-stream-port self)))
                                   (unless (port-closed? port) (set-port-input-size! port 0))
                                   (close-port port)))))
                   jolt-nil))
   (cons "connect" (lambda (self other) (pipe-connect-method self other)))
   ;; readNBytes(len) reads UP TO len bytes and answers what it got — unlike
   ;; read(byte[],off,len), it does not stop at the first short read, and it
   ;; answers an empty array at EOF rather than -1.
   (cons "readNBytes"
         (lambda (self . args)
           (cond
             ((bais-oob self) => (lambda (b) (bais-oob-read-n b args)))
             ((= 1 (length args))
              (let ((len (jolt-box-int (car args))))
                (when (< len 0) (throw-jvm (quote IllegalArgumentException) "len < 0"))
                (make-jolt-array (if (and (eqv? len 0) (in-stream-args-first? self))
                                     (make-bytevector 0)
                                     (in-stream-bytes self len))
                                 'byte)))
             ;; (b off len) -> the count actually read, 0 at EOF (never -1)
             (else
              (let-values (((buf off len) (read-n-args args)))
                (if (eqv? len 0) (->num 0)
                    (let* ((bv (in-stream-bytes self len)) (n (bytevector-length bv)))
                      (ja-bv->bytes! bv 0 buf off n)
                      (->num n))))))))
   ;; transferTo writes to an OutputStream a chunk at a time, so a pipe's bytes move
   ;; as they arrive, and answers the byte count. A nil one is refused before any
   ;; read, by a ByteArrayInputStream only when it has something to write.
   (cons "transferTo"
         (lambda (self out)
           (cond
             ((bais-oob self) => (lambda (b) (bais-oob-transfer b out)))
             (else
              (when (jolt-nil? out)
                (cond ((not (equal? (stream-class self) "java.io.ByteArrayInputStream"))
                       (throw-jvm 'NullPointerException "out"))
                      ((fx>? (port-buffered (in-stream-port self)) 0)
                       (throw-jvm 'NullPointerException
                                  (jolt-null-invoke "java.io.OutputStream.write(byte[], int, int)" "out")))))
              (let* ((src (in-stream-reading-on self))
                     (port (in-stream-live-port src))
                     (arr (na-byte-array 8192))
                     (buf (jolt-array-vec arr)))
                (let loop ((total 0))
                  (let ((n (stream-call self #f (in-stream-read-some! src port buf 0 8192))))
                    (cond
                      ((not (eof-object? n))
                       (record-method-dispatch out "write" (list->cseq (list arr (->num 0) (->num n))))
                       (loop (+ total n)))
                      ((in-stream-again? src) (loop total))
                      (else (->num total))))))))))
   ;; mark/reset only where the source declares support (make-in-stream). The
   ;; JVM throws from reset() on a stream that does not support it; answering a
   ;; silent no-op there let a caller believe it had rewound.
   (cons "mark" (lambda (self . args)
                  (cond ((bais-oob self) => (lambda (b) (vector-set! b 3 (vector-ref b 1))))
                        ((not (in-stream-markable? self)) (void))
                        ((port-closed? (in-stream-port self)) (void))
                        ((in-stream-replay self)
                         => (lambda (replay)
                              (replay 'mark (if (pair? args) (jolt-box-int (car args)) 0))))
                        (else
                         (vector-set! (jhost-state self) 2 (port-position (in-stream-port self)))))
                  jolt-nil))
   (cons "reset" (lambda (self)
                   (cond ((bais-oob self) => (lambda (b) (vector-set! b 1 (vector-ref b 3))))
                         (else
                          (unless (in-stream-markable? self)
                            (io-throw "mark/reset not supported"))
                          (let ((port (in-stream-live-port self)))
                            (cond ((in-stream-replay self)
                                   => (lambda (replay) (replay 'reset #f)))
                                  ((vector-ref (jhost-state self) 2)
                                   => (lambda (at) (set-port-position! port at)))
                                  (else (io-throw "Resetting to invalid mark"))))))
                   jolt-nil))
   (cons "markSupported" (lambda (self) (if (in-stream-markable? self) #t #f)))
   (cons "toString" host-object-tostring)))

;; --- byte output stream -----------------------------------------------------
;; state #(port extract acc ... lock@8 size@10): all but port are #f or absent for a
;; file/passthrough stream; a ByteArrayOutputStream carries the R6RS extraction
;; proc + an accumulator bytevector (Chez's extract resets the port, so snapshot
;; on demand, not per write). A Chez port is not safe for concurrent writers and
;; ByteArrayOutputStream's methods are synchronized, so whatever touches its port
;; or accumulator does so inside baos-exclusive. The other streams are locked by
;; stream-lock.ss, with a lock a fiber may park under: one may write through to a
;; stream that parks it (a socket, a proxy).
(define (out-stream-port self) (vector-ref (jhost-state self) 0))
;; E must not raise: check the arguments first (sa-with-spin-lock).
(define-syntax baos-exclusive
  (syntax-rules () ((_ st e) (let ((b (vector-ref st 8))) (sa-with-spin-lock b e)))))
;; The port to write, or the JVM's IOException once closed — the mirror of
;; in-stream-live-port: a closed Chez port raised a classless "put-u8: not
;; permitted on closed port" that no (catch java.io.IOException …) could see.
;; flush and a second close are no-ops after close on the JVM, so those two
;; ask port-closed? themselves rather than come through here.
;;
;; A BufferedOutputStream does not know it is closed: a write goes on filling its
;; buffer, and the stream under it refuses when the buffer is handed over. One over
;; a file has no stream under it here, so its closed port is replaced with one that
;; refuses so.
(define (out-stream-live-port self)
  (let ((port (out-stream-port self)) (pipe (piped-pipe self)))
    ;; asked before the port buffers a byte the pipe would refuse, which a later
    ;; flush or close would try to hand over again
    (when pipe
      (jolt-with-mutex (jpipe-mu pipe) (pipe-check-writable! pipe #f)))
    (cond ((not (port-closed? port)) port)
          ((out-stream-filter-state self)
           => (lambda (state)
                (let ((sink (refusing-sink (if (eq? state 'closed) "Stream Closed" "Stream closed"))))
                  (vector-set! (jhost-state self) 0 sink)
                  sink)))
          (else (out-stream-closed-throw self)))))
(define (out-stream-closed-throw self)
  (let ((cls (stream-class self)))
    (cond ((equal? cls "java.io.FileOutputStream") (io-throw "Stream Closed"))
          ((equal? cls "sun.nio.ch.ChannelOutputStream")
           (throw-jvm 'java.nio.channels.ClosedChannelException jolt-nil))
          (else (io-throw "Stream closed")))))
(define (refusing-sink msg)
  (parameterize ((custom-port-buffer-size 8192))
    (make-custom-binary-output-port "closed" (lambda (bv start count) (io-throw msg)) #f #f #f)))
;; Slot 7 of a FilterOutputStream (BufferedOutputStream, DataOutputStream): 'open, or
;; 'closed once close has been called. #f on any other stream.
(define (out-stream-filter-state self)
  (let ((st (jhost-state self))) (and (fx>? (vector-length st) 7) (vector-ref st 7))))
(define (make-out-stream port) (make-jstream "out-stream" (vector port #f #f) (new-stream-lock)))
;; a BufferedOutputStream over a file or a process, which buffers in its own port
(define (make-buffered-port-stream port)
  (make-jstream "out-stream" (vector port #f #f #f #f #f #f 'open) (new-stream-lock)))
(define (bv-concat a b)
  (if (= 0 (bytevector-length b)) a
      (let ((m (make-bytevector (+ (bytevector-length a) (bytevector-length b)))))
        (bytevector-copy! a 0 m 0 (bytevector-length a))
        (bytevector-copy! b 0 m (bytevector-length a) (bytevector-length b))
        m)))
;; all bytes written to a ByteArrayOutputStream so far (folds the latest extract
;; into the accumulator)
(define (baos-bytes self)
  (let ((st (jhost-state self)))
    (baos-exclusive st
      (let ((merged (bv-concat (vector-ref st 2) ((vector-ref st 1)))))
        (vector-set! st 2 merged)
        merged))))
(define (out-stream-put! self bv off len)
  (let ((st (jhost-state self)))
    (cond
      ((vector-ref st 1)
       (baos-exclusive st
         (begin (put-bytevector (vector-ref st 0) bv off len)
                (vector-set! st 10 (fx+ (vector-ref st 10) len)))))
      ;; straight to the pipe: the port would hold the bytes back
      ((piped-pipe self) => (lambda (p) (pipe-write! p bv off len)))
      ((out-stream-buffer-size self) => (lambda (size) (out-stream-buffer! self size bv off len)))
      ;; none is not written, and only the null stream says it is closed for it
      ((fx>? len 0) (put-bytevector (out-stream-live-port self) bv off len))
      ((equal? (stream-class self) null-out-stream-class) (out-stream-live-port self)))))
(define null-out-stream-class "java.io.OutputStream$1")
;; BufferedOutputStream.write(byte[], int, int) over a stream: what fits in the
;; buffer goes there, after what is in it has gone on when there is no room for
;; both; an array as long as the buffer or longer goes straight on, as it came.
;; The port holds one byte more than SIZE, because Chez hands on a buffer that the
;; byte it was just given has filled, where the JDK waits for the byte after.
(define (out-stream-buffer-size self)
  (let ((st (jhost-state self)))
    (and (fx>? (vector-length st) out-buffer-slot) (vector-ref st out-buffer-slot))))
(define out-buffer-slot 11)
(define (out-stream-buffer! self size bv off len)
  (if (fx>=? len size)
      (out-stream-put-through! self (na-bv->bytearray bv) off len)
      (let ((port (out-stream-live-port self)))
        (when (fx>? len (fx- size (port-output-index port))) (flush-output-port port))
        (let ((at (port-output-index port)))
          (bytevector-copy! bv off (port-output-buffer port) at len)
          (set-port-output-index! port (fx+ at len))))))
;; write(int) into the buffer of a BufferedOutputStream, else #f (stream-lock.ss
;; stream-held). The byte that fills a port sends it on, so that one is left to the write.
(define (out-stream-held-write self x)
  (let ((st (held-state self)))
    (and (fixnum? x)
         (fx>? (vector-length st) 7)
         (held-ref st 7)
         (not (held-ref st 6))           ; a DataOutputStream counts what it writes
         (let ((port (held-ref st 0)))
           (and (fx>? (binary-port-output-count port) 1)
                (begin (put-u8 port (fxand x #xff)) jolt-nil))))))
(register-held-method! "out-stream" "write" out-stream-held-write)
(define (out-stream-put-through! self x off len)
  (flush-output-port (out-stream-live-port self))
  (record-method-dispatch (data-out-inner self "write(byte[], int, int)") "write"
    (list->cseq (list x (->num off) (->num len)))))
(define out-stream-write!
  (case-lambda
    ((self x)
     (cond
       ((fixnum? x) (out-stream-put1! self (fxand x #xff)))
       ((bytevector? x) (out-stream-put! self x 0 (bytevector-length x)))
       (else
        (out-write-args-check! self x '())
        (cond ((number? x) (out-stream-put1! self (bitwise-and (jolt-box-int x) #xff)))
              ((jolt-nil? x) (throw-null-array "b"))
              (else (out-stream-put-array! self x 0 (ja-len x))))))
     jolt-nil)
    ((self x off len)
     (out-write-args-check! self x (list off len))
     (out-stream-put-array! self x (jolt-box-int off) (jolt-box-int len))
     jolt-nil)))
;; OutputStream has write(int), write(byte[]) and write(byte[], int, int), so three
;; arguments can only be the last, and a first one that is no byte[] fails its cast.
(define (out-write-args-check! self x rest)
  (cond ((null? rest)
         (unless (or (byte-array-arg? x) (writer-int? x) (jolt-nil? x)) (no-method-throw "write" self 1)))
        ((and (pair? (cdr rest)) (null? (cddr rest)))
         (unless (byte-array-arg? x) (jolt-checkcast "[B" x)))
        (else (no-method-throw "write" self (fx+ 1 (length rest))))))
(define (out-stream-put1! self b)
  (let ((st (jhost-state self)))
    (cond
      ((vector-ref st 1)
       (baos-exclusive st
         (begin (put-u8 (vector-ref st 0) b)
                (vector-set! st 10 (fx+ (vector-ref st 10) 1)))))
      ((piped-pipe self) => (lambda (p) (pipe-write! p (make-bytevector 1 b) 0 1)))
      (else
       (let* ((port (vector-ref st 0))
              (port (if (port-closed? port) (out-stream-live-port self) port))
              (size (out-stream-buffer-size self)))
         ;; a full buffer goes on when the next byte needs its room, not before
         (when (and size (fx>=? (port-output-index port) size)) (flush-output-port port))
         (put-u8 port b))))))
(define (out-stream-put-array! self x off len)
  (let ((p (piped-pipe self)))
    (when p (pipe-check-connected! p))
    (if (and (not (jolt-nil? x)) (range-within? off len (ja-len x)))
        (let ((v (jolt-array-vec x)))
          (out-stream-put! self (if (bytevector? v) v (na-bytearray->bv x)) off len))
        (begin
          (if (and (out-stream-filter-state self) (< len (or (out-stream-buffer-size self) 8192)))
              (arraycopy-source-check! x off len)
              (out-array-check! self x off len))
          (out-stream-put-through! self x off len)))))
;; A FileOutputStream's native write says nothing about what it refuses, and a
;; channel's stream calls its array bs. An array at least as long as a
;; BufferedOutputStream's buffer goes to the wrapped stream, which looks at it.
(define (out-array-check! self x off len)
  (let* ((cls (stream-class self))
         (file? (or (equal? cls "java.io.FileOutputStream")
                    (and (out-stream-filter-state self) (not (out-stream-filter-inner self))))))
    (unless (out-stream-buffer-size self)
      (when (jolt-nil? x)
        (if file?
            (throw-jvm 'NullPointerException jolt-nil)
            (throw-null-array (if (equal? cls "sun.nio.ch.ChannelOutputStream") "bs" "b"))))
      (check-from-index-size off len (ja-len x) file?))))
;; All of BV by SELF's write(byte[], int, int), for a caller that holds raw bytes (spit,
;; io/copy, a PrintStream). A DataOutputStream counts what it hands on and a java.util.zip
;; stream compresses it, in a write of their own; the others only put the bytes in.
(define (out-stream-write-bytes! self bv)
  (if (out-stream-own-write? self)
      (record-method-dispatch self "write"
        (jolt-list (na-bv->bytearray bv) (->num 0) (->num (bytevector-length bv))))
      (stream-call self #f (out-stream-put! self bv 0 (bytevector-length bv)))))
(define (out-stream-own-write? self)
  (or (out-stream-data-count self)
      (let ((st (jhost-state self))) (and (fx>? (vector-length st) 4) (vector-ref st 4)))))
;; ByteArrayOutputStream's flush and close do nothing (toByteArray stays valid).
(define (out-stream-flush! self)
  (unless (or (vector-ref (jhost-state self) 1) (port-closed? (out-stream-port self)))
    (flush-output-port (out-stream-port self))
    (when (out-stream-filter-inner self)
      (record-method-dispatch (data-out-inner self "flush()") "flush" jolt-nil)))
  jolt-nil)
;; What a failed flush left behind is dropped with the port, not handed over again.
(define (abandon-port! port)
  (unless (port-closed? port)
    (clear-output-port port)
    (close-port port)))
;; try-with-resources: CLOSE runs whatever BODY did, and BODY's error is the one
;; that gets out, with CLOSE's suppressed.
(define (suppress-in! raised other)
  (let ((e (jolt-unwrap-throw raised)) (e2 (jolt-unwrap-throw other)))
    (unless (eq? e e2) (throwable-add-suppressed! e e2))))
(define (body-then-close body close)
  (guard (e (#t (guard (e2 (#t (suppress-in! e e2))) (close))
                (raise e)))
    (body))
  (close)
  jolt-nil)
;; FilterOutputStream.close: CLOSE runs whatever FLUSH did, once only, and here it is
;; CLOSE's error that gets out, with FLUSH's suppressed.
(define (filter-out-close! self flush close)
  (when (filter-out-closing! (jhost-state self))
    (guard (e (#t (guard (e2 (#t (suppress-in! e2 e) (raise e2))) (close))
                  (raise e)))
      (flush))
    (close))
  jolt-nil)
;; Is this the first close? A DataOutputStream's runs under no lock (stream-lock.ss).
(define filter-close-mu (make-mutex))
(define (filter-out-closing! st)
  (jolt-with-mutex filter-close-mu
    (and (not (eq? (vector-ref st 7) 'closed))
         (begin (vector-set! st 7 'closed) #t))))
(define (out-stream-close! self)
  (let ((port (out-stream-port self)))
    (cond
      ((vector-ref (jhost-state self) 1) jolt-nil)
      ((out-stream-filter-state self)
       (let ((inner (out-stream-filter-inner self)))
         (filter-out-close! self
           (lambda () (out-stream-flush! self))
           ;; over a stream the port stays: it is the buffer, and holds nothing else
           (lambda ()
             (if inner
                 (record-method-dispatch (data-out-inner self "close()") "close" jolt-nil)
                 (abandon-port! port))))))
      ((port-closed? port) jolt-nil)
      ;; PipedOutputStream.close flushes nothing and so cannot fail, but another
      ;; stream made over this one may have left bytes in the port
      ((piped-pipe self)
       => (lambda (p)
            (guard (_ (#t (clear-output-port port))) (flush-output-port port))
            (pipe-close-write! p "")))
      (else
       (body-then-close (lambda () (flush-output-port port))
                        (lambda () (abandon-port! port))))))
  jolt-nil)
(define (out-stream-write-to! self out)
  (when (jolt-nil? out)
    (throw-jvm 'NullPointerException
               (jolt-null-invoke "java.io.OutputStream.write(byte[], int, int)" "out")))
  (let ((bv (na-byte-array (bytevector-copy (baos-bytes self)))))
    (record-method-dispatch out "write"
      (list->cseq (list bv (->num 0) (->num (ja-len bv)))))
    jolt-nil))
(define (out-stream-size self)
  (let ((st (jhost-state self)))
    ;; a DataOutputStream counts what it was given; a
    ;; ByteArrayOutputStream holds it
    ;; (one word, so read without the lock)
    (cond ((vector-ref st 1) (->num (vector-ref st 10)))
          ((out-stream-data-count self) => (lambda (c) (->num (unbox c))))
          (else (dispatch-miss self "size" '())))))
(define (out-stream-reset! self)
  (let ((st (jhost-state self)))
    (baos-exclusive st
      (begin ((vector-ref st 1)) (vector-set! st 2 (make-bytevector 0)) (vector-set! st 10 0)))
    jolt-nil))
;; A method only ByteArrayOutputStream has. Another stream has no lock for E to
;; take, so it answers as for any method its class lacks: toString is Object's.
(define-syntax baos-method
  (syntax-rules ()
    ((_ name (self arg ...) e)
     (cons name (lambda (self arg ...)
                  (if (vector-ref (jhost-state self) 1)
                      e
                      (dispatch-miss self name (list arg ...))))))))
(register-host-methods! "out-stream"
  (list
   (cons "write" out-stream-write!)
   (cons "flush" out-stream-flush!)
   (cons "close" out-stream-close!)
   (cons "connect" (lambda (self other) (pipe-connect-method self other)))
   (baos-method "toByteArray" (self) (na-byte-array (bytevector-copy (baos-bytes self))))
   ;; ByteArrayOutputStream.writeTo: the buffered bytes, as one write(b, 0, n)
   ;; to OUT, and a nil OUT is the JDK's NullPointerException. Its writeBytes is
   ;; below, after DataOutputStream's writeBytes(String) shares the name.
   (baos-method "writeTo" (self out) (out-stream-write-to! self out))
   (cons "size" out-stream-size)
   (baos-method "reset" (self) (out-stream-reset! self))
   (cons "toString"
         (lambda (self . cs)
           (if (and (vector-ref (jhost-state self) 1) (or (null? cs) (null? (cdr cs))))
               (baos-text (baos-bytes self) cs)
               (dispatch-miss self "toString" cs))))))
;; toString(), toString(String or Charset) and the deprecated toString(int hibyte)
(define (baos-text bv cs)
  (cond ((null? cs) (decode-bytevector bv '()))
        ((jolt-nil? (car cs)) (throw-jvm 'NullPointerException jolt-nil))
        ((number? (car cs)) (string-from-hibyte-bv bv 0 (bytevector-length bv) (car cs)))
        (else (decode-bytevector bv (list (jolt-str-piece (car cs)))))))

;; --- the decoder every Reader reads through -----------------------------------
;; R6RS transcoded-port is Chez's UTF-8 codec, and that codec is not java.nio's:
;; it replaces malformed input per SEQUENCE where Java replaces per RUN, and it
;; swallows a leading BOM where Java hands back U+FEFF (natives-str.ss has the
;; table and the rules). Every Reader jolt hands out used to decode that way, so
;; the same bytes read through a Reader and through (String. bytes) came back
;; different, and a BOM'd file quietly lost its first character.
;;
;; Decoding is BULK, not character at a time. The obvious shape -- one
;; %utf8-java-step per character -- is a Scheme loop where the transcoder is C,
;; and it measured 573ms -> 808ms for line-seq over 8.1MB x3 and 224ms -> 526ms
;; for (slurp (io/reader f)). So each fill instead cuts the buffered bytes at a
;; sequence boundary and hands the whole run to utf8-bytes->string, which is the
;; same C decoder behind the same guard the whole-buffer path uses. The
;; character-at-a-time arm survives for the one case bulk cannot serve: a
;; sequence split across two reads, where there is nothing complete to cut.
;;
;; It must not read ahead further than it has to: io/reader over a fifo, a pipe
;; or a socket has to hand back a line as soon as the line is there (jolt-0nk),
;; so a fill blocks only while it has NOTHING to return and answers short
;; otherwise. get-bytevector-some! is what makes that possible -- plain
;; get-bytevector-n! blocks until the whole request is filled.
(define java-utf8-chunk 65536)

;; The end of the last COMPLETE sequence in bv[lo..end), or END when they are all
;; complete. Walks back to the last byte that could begin a sequence -- at most
;; four, since nothing is longer -- and asks the decoder itself whether that one
;; is finished, so the lead-byte special cases (E0/ED/F0/F4) are not restated
;; here. Trailing bytes with no lead among them are strays, and a stray is
;; complete on its own.
(define (%utf8-chunk-boundary bv lo end)
  (let loop ((k (fx- end 1)) (n 0))
    (cond
      ((or (fx<? k lo) (fx>=? n 4)) end)
      ((fx=? (fxand (bytevector-u8-ref bv k) #xC0) #x80) (loop (fx- k 1) (fx+ n 1)))
      (else
       (let-values (((c next) (%utf8-java-step bv k end #t)))
         (if c end k))))))

;; REPORT? (optional): malformed input is MalformedInputException, as a
;; reporting CharsetDecoder answers it, rather than U+FFFD. The check costs
;; nothing on the bulk path for well-formed input -- %utf8-java-plain? is already
;; asked there -- and only a run it turns down is decoded again, strictly.
(define (open-java-utf8-input-port bp id . report?)
  (let ((buf (make-bytevector java-utf8-chunk))
        (report? (and (pair? report?) (car report?)))
        (lo 0)
        (hi 0)
        (src-eof? #f))
    ;; Keep the unconsumed tail -- a sequence split across two reads lives there
    ;; -- and read in behind it. #t when at least one byte arrived.
    (define (refill!)
      (let ((left (fx- hi lo)))
        (when (fx>? lo 0)
          (bytevector-copy! buf lo buf 0 left)
          (set! lo 0)
          (set! hi left))
        (and (not src-eof?)
             (let ((got (get-bytevector-some! bp buf hi (fx- (bytevector-length buf) hi))))
               (cond ((eof-object? got) (set! src-eof? #t) #f)
                     ((fx=? got 0) #f)
                     (else (set! hi (fx+ hi got)) #t))))))
    (define (step-one! str start o terminal?)
      (let-values (((c next) (%utf8-java-step buf lo hi (not terminal?))))
        (when (and c report? (fx=? c #xFFFD))
          (let ((seq (make-bytevector (fx- next lo))))
            (bytevector-copy! buf lo seq 0 (fx- next lo))
            (charset-decode-report seq "UTF-8")))
        (and c
             (begin (string-set! str (fx+ start o) (integer->char c))
                    (set! lo next)
                    #t))))
    (define (read! str start count)
      (let loop ((o 0))
        (cond
          ((fx=? o count) o)
          ((fx>=? lo hi)
           ;; Nothing buffered. Block for more only while the caller has
           ;; received nothing at all; past that a short answer is the right
           ;; answer, and waiting would be the eager read jolt-0nk removed.
           (cond (src-eof? o)
                 ((fx>? o 0) o)
                 ((refill!) (loop o))
                 (else o)))
          (else
           ;; At most one character per byte, so a window of WANT bytes can
           ;; never overrun a request for WANT characters.
           (let* ((want (fx- count o))
                  (end (fx+ lo (fxmin want (fx- hi lo))))
                  (cut (if (and src-eof? (fx=? end hi))
                           end                     ; end of input: no sequence is pending
                           (%utf8-chunk-boundary buf lo end))))
             (cond
               ((fx>? cut lo)
                (let* ((len (fx- cut lo))
                       (slice (make-bytevector len)))
                  (bytevector-copy! buf lo slice 0 len)
                  (let* ((s (if report? (charset-decode-report slice "UTF-8") (utf8-bytes->string slice)))
                         (n (string-length s)))
                    ;; sa-string-copy-range!, not string-copy!: Chez's takes
                    ;; (from from-start to to-start count) and R7RS's the same
                    ;; five in the opposite direction, so the raw one compiles
                    ;; on both and copies backwards on one (CONTRACT.txt).
                    (sa-string-copy-range! str (fx+ start o) s 0 n)
                    (set! lo cut)
                    (loop (fx+ o n)))))
               ;; Nothing complete in the window: either the request has room
               ;; for fewer bytes than this sequence needs, or the sequence is
               ;; cut off at the buffer edge and the rest may still arrive.
               ((step-one! str start o #f) (loop (fx+ o 1)))
               ((fx>? o 0) o)
               ((refill!) (loop o))
               ;; the source really is finished, so the remainder is terminal
               (else (step-one! str start o #t) (loop (fx+ o 1)))))))))
    ;; Positions are BYTES of the underlying port -- where the next character
    ;; starts -- since lo..hi is read ahead that has not been handed out. Only
    ;; offered when the source has them: a socket does not, and advertising them
    ;; would make the Reader's mark/reset lie.
    (define (get-pos) (- (port-position bp) (fx- hi lo)))
    (define (set-pos! p)
      (set-port-position! bp p)
      (set! lo 0) (set! hi 0) (set! src-eof? #f))
    ;; Ready when a whole character already sits in lo..hi (or the source is
    ;; finished, and the tail is answered as it stands), or when the byte
    ;; source itself has more.
    (port-probe!
     (make-custom-textual-input-port
      id read!
      (and (port-has-port-position? bp) get-pos)
      (and (port-has-set-port-position!? bp) set-pos!)
      (lambda () (close-port bp)))
     'ready (lambda ()
       (or (and (fx<? lo hi) (or src-eof? (fx>? (%utf8-chunk-boundary buf lo hi) lo)))
           (byte-port-ready? bp))))))

;; --- char input (Reader) ----------------------------------------------------
;; state #(port pending-lf? scratch mark replay): pending-lf? is the \n owed by
;; a \r that ended the last line — see char-reader-get-char.
(define (char-reader-port self) (vector-ref (jhost-state self) 0))
;; read() from what the port holds, else #f (stream-lock.ss stream-held). One with a line
;; feed to pass over, a mark or a replay is left to the read.
(define (char-reader-held-char self)
  (let* ((st (held-state self)) (port (held-ref st 0)))
    (and (fx>? (textual-port-input-count port) 0)
         (not (held-ref st 1))
         (not (held-ref st 3))
         (null? (held-ref st 4))
         (char->integer (get-char port)))))
(register-held-method! "char-reader" "read" char-reader-held-char)
(define (char-reader-pending-lf? self) (vector-ref (jhost-state self) 1))
(define (char-reader-pending-lf! self v) (vector-set! (jhost-state self) 1 v))
;; Slot 2 is the block-read scratch string (see char-reader-read-block!), grown
;; on demand and reused across calls so a streaming read allocates once rather
;; than once per call.
;;
;; Slots 3 and 4 are BufferedReader's mark/reset, kept above the port rather
;; than as a port position because the port is as often a pipe, a socket or a
;; terminal as a file, and the JVM's mark works over all of them: it is the
;; buffer that remembers, not the source. The mark is #f or
;; #(pending-lf-at-mark limit recorded count) — every unit read from the port
;; after mark() is pushed onto `recorded` (reversed) — and replay is the list
;; of units reset() put back, delivered before the port is read again. The
;; recording is of RAW port units, below the CR-LF skip, and the skip flag is
;; saved with the mark (BufferedReader's markedSkipLF), so a reset re-reads
;; exactly what the reader saw. A read past the limit keeps the mark up to
;; the JVM's default buffer size (8192): its readAheadLimit is the size it
;; guarantees, and it does not invalidate a mark the buffer still holds.
;;
;; Until 0.8.11 the streamed file reader took mark as a no-op and reset as
;; "seek to 0" — a peek written as mark/read/reset restarted the file every
;; time, and Selmer's template parser never reached EOF.
(define (make-char-reader port . over)
  (make-jstream "char-reader" (vector port #f #f #f '())
    (if (pair? over) (stream-lock-over (car over)) (new-stream-lock))))
(define (char-reader-mark self) (vector-ref (jhost-state self) 3))
(define (char-reader-mark! self m) (vector-set! (jhost-state self) 3 m))
(define (char-reader-replay self) (vector-ref (jhost-state self) 4))
(define (char-reader-replay! self l) (vector-set! (jhost-state self) 4 l))
(define char-reader-mark-floor 8192)
;; Is a mark or a replay in force? Then the block reads take the one-unit path
;; through char-reader-raw-get, which is what records and replays; a reader
;; nobody has marked keeps its get-string-n! fill.
(define (char-reader-buffered? self)
  (or (char-reader-mark self) (pair? (char-reader-replay self))))
;; One raw unit: the replay first, then the port; recorded when a mark is on.
(define (char-reader-raw-get self)
  (let* ((replay (char-reader-replay self))
         (c (if (pair? replay)
                (begin (char-reader-replay! self (cdr replay)) (car replay))
                (get-char (char-reader-port self))))
         (m (char-reader-mark self)))
    ;; `vector? m`, not `m`: an invalidated mark is the symbol 'invalid, and the
    ;; reader goes on being read from after one — the JVM drops the mark and
    ;; keeps delivering characters, and only reset() raises. Testing `m` here
    ;; walked into (vector-ref 'invalid 3) on the next unit.
    (when (and (vector? m) (not (eof-object? c)))
      (let ((n (fx+ (vector-ref m 3) 1)))
        (if (fx>? n (fxmax (vector-ref m 1) char-reader-mark-floor))
            (char-reader-mark! self 'invalid)         ; read past what a mark keeps
            (begin (vector-set! m 2 (cons c (vector-ref m 2)))
                   (vector-set! m 3 n)))))
    c))
;; The classes that decode bytes have no mark; a BufferedReader has one.
(define (char-reader-markless? self)
  (and (member (stream-class self) '("java.io.InputStreamReader" "java.io.FileReader")) #t))
(define (char-reader-mark-set! self limit)
  (char-reader-mark! self (vector (char-reader-pending-lf? self) limit '() 0)))
(define (char-reader-reset! self)
  (let ((m (char-reader-mark self)))
    (cond
      ((not m) (io-throw "Stream not marked"))
      ((eq? m 'invalid) (io-throw "Mark invalid"))
      (else
       ;; what was read since the mark goes back in front of whatever a
       ;; previous reset already put back and is not yet consumed
       (char-reader-replay! self (append (reverse (vector-ref m 2)) (char-reader-replay self)))
       (vector-set! m 2 '())
       (vector-set! m 3 0)
       (char-reader-pending-lf! self (vector-ref m 0))))))
;; One character, minus the \n owed by a \r that ended the last line. Chez's
;; get-line splits on \n ALONE, so every line of CRLF input came back with its
;; \r still attached and a line-oriented protocol (HTTP headers, SMTP, RESP)
;; never recognized its own blank-line terminator.
;;
;; A \r ends a line at once and the \n that may follow is left for the next read
;; to skip rather than peeked for: over a pipe or a socket a peek blocks, and a
;; terminal's last line would not come back until the user typed something more.
;; That is why java.io.BufferedReader keeps this flag, and it is the same flag
;; System/in's hand-written loop below keeps, for the same reason.
(define (char-reader-get-char self)
  (let* ((plain? (not (char-reader-buffered? self)))
         (c (if plain? (get-char (char-reader-port self)) (char-reader-raw-get self))))
    (if (not (char-reader-pending-lf? self))
        c
        (begin (char-reader-pending-lf! self #f)
               (if (eqv? c #\newline)
                   (if plain? (get-char (char-reader-port self)) (char-reader-raw-get self))
                   c)))))
;; The next line when the port has all of it in its buffer, its terminator too, else #f.
;; A \r there ends it as below, whatever follows.
(define (char-reader-held-line self)
  (let* ((port (char-reader-port self))
         (buf (port-input-buffer port)) (at (port-input-index port)) (end (port-input-size port)))
    (and (fx<? at end)
         (not (char-reader-buffered? self))
         (let* ((start (if (and (char-reader-pending-lf? self) (char=? (string-ref buf at) #\newline))
                           (fx+ at 1)
                           at))
                (stop (line-end-in buf start end)))
           (and stop
                (begin
                  (set-port-input-index! port (fx+ stop 1))
                  (char-reader-pending-lf! self (char=? (string-ref buf stop) #\return))
                  (substring buf start stop)))))))
(register-held-method! "char-reader" "readLine" char-reader-held-line)
;; The next line without its terminator, or #f at end of input. A
;; line that ends at eof is still a line; only an immediate eof is the end.
(define (char-reader-line self)
  (or (char-reader-held-line self) (char-reader-line-across self)))
(define (char-reader-line-across self)
  ;; The first unit goes through char-reader-get-char for the LF a \r left
  ;; owed; after it nothing within this line can set that flag, so the rest of
  ;; an unmarked reader's line is read straight off the port — the mark and
  ;; replay tests are per line here, not per character.
  (let ((out (open-output-string))
        (port (char-reader-port self))
        (plain? (not (char-reader-buffered? self))))
    (let loop ((any? #f) (first? #t))
      (let ((c (if (and plain? (not first?)) (get-char port) (char-reader-get-char self))))
        (cond
          ((eof-object? c) (and any? (get-output-string out)))
          ((char=? c #\newline) (get-output-string out))
          ((char=? c #\return) (char-reader-pending-lf! self #t) (get-output-string out))
          (else (write-char c out) (loop #t #f)))))))
;; 64 KB: the knee measured on this path. Below it the per-call overhead starts
;; to show again; above it the scratch stops paying for itself.
(define char-reader-block-size 65536)
;; …but a drain starts here and doubles up to it, so reading a small file does
;; not allocate a 64 KB buffer to hold 200 bytes.
(define char-reader-scratch-initial 4096)
(define (char-reader-scratch self want)
  (let ((cur (vector-ref (jhost-state self) 2)))
    (if (and (string? cur) (fx>=? (string-length cur) want))
        cur
        (let ((s (make-string want)))
          (vector-set! (jhost-state self) 2 s)
          s))))

;; Will the next read answer without blocking? Something reset() put back, a
;; character Chez already holds, or whatever the decoder under the port says
;; (its 'ready probe) — a string port answers for itself. A \r that ended the
;; last line owes a \n that is skipped rather than returned, so a buffered \n
;; standing behind it is dropped first and the question asked again, as
;; java.io.BufferedReader's ready does.
(define (char-reader-ready? self)
  (let ((port (char-reader-port self)))
    (when (port-closed? port) (io-throw "Stream closed"))
    (when (and (char-reader-pending-lf? self)
               (not (char-reader-buffered? self))
               (fx>? (port-buffered port) 0))
      (when (eqv? (lookahead-char port) #\newline) (get-char port))
      (char-reader-pending-lf! self #f))
    (or (pair? (char-reader-replay self))
        (fx>? (port-buffered port) 0)
        (cond ((port-probe port 'ready) => (lambda (ready?) (ready?)))
              (else (guard (_ (#t #f)) (input-port-ready? port)))))))

;; One character at a time, through the generic array setter — the shape every
;; unusual call keeps: a mark or a replay in force (each unit has to be
;; recorded or replayed), a \n owed by the last readLine, a backing that is not
;; a plain string or vector, or a range the caller got wrong, where ja-set!
;; raises the JVM's own ArrayIndexOutOfBoundsException at the offending index.
(define (char-reader-read-elementwise! self buf off len)
  (reader-fill-available! buf off len
                          (lambda () (char-reader-get-char self))
                          (lambda () (char-reader-ready? self))))

;; read(char[], off, len) in ONE port operation instead of one get-char per
;; character, and with the JVM's contract: block until at least one character
;; is there, then answer what is — not "until the buffer is full". That is
;; get-string-some!, the textual twin of the get-bytevector-some! in-stream's
;; read is built on. Filling the buffer with get-string-n! instead hung a
;; read over a pipe, a socket or a terminal until the sender had said LEN
;; characters' worth, so an SSE stream delivering a few dozen bytes at a time
;; looked dead (jolt-lang/jolt#1364).
;;
;; The per-char loop this replaced was the SLOWEST way to read: a megabyte cost
;; a million get-char and ja-set! calls, ~31 ms per MB against babashka's ~1.
;; A char array's backing IS a Chez string (natives-array.ss), so the read goes
;; straight into it: no scratch, no copy. An array on the older boxed backing —
;; promoted by a store no character can hold, or restored from an image written
;; before the string backing — reads through a reused scratch and copies out.
(define (char-reader-read-block! self buf off len)
  (let ((v (and (jolt-array? buf) (jolt-array-vec buf))))
    (cond
      ((not (and (fixnum? off) (fixnum? len) (fx>=? off 0) (fx>=? len 0)))
       (char-reader-read-elementwise! self buf off len))
      ((fx=? len 0) (->num 0))
      ;; the pending \n sits ABOVE the port: without resolving it first, a
      ;; readLine that stopped on \r followed by a read(char[]) would hand back
      ;; the \n that readLine had already accounted for
      ((or (char-reader-buffered? self) (char-reader-pending-lf? self))
       (char-reader-read-elementwise! self buf off len))
      ((and (string? v) (fx<=? (fx+ off len) (string-length v)))
       (let ((got (get-string-some! (char-reader-port self) v off len)))
         (if (eof-object? got) -1 (->num got))))
      ((and (vector? v) (fx<=? (fx+ off len) (vector-length v)))
       ;; a REUSED scratch rather than one the size of the request: a 1 MB
       ;; buffer allocated per call cost more than the copy it fed
       (let* ((s (char-reader-scratch self (fxmin len char-reader-block-size)))
              (got (get-string-some! (char-reader-port self) s 0 (fxmin len (string-length s)))))
         (if (eof-object? got)
             -1
             (do ((i 0 (fx+ i 1))) ((fx=? i got) (->num got))
               (vector-set! v (fx+ off i) (string-ref s i))))))
      (else (char-reader-read-elementwise! self buf off len)))))

;; A closed Reader's IOException, for a call that may answer without asking the port.
;; One that reads it needs none: the closed port raises the same (host-faults.ss
;; closed-port-fault?), and close leaves nothing to hand out above it.
(define (char-reader-live! self)
  (when (port-closed? (char-reader-port self)) (io-throw "Stream closed")))
(define (char-reader-close! self)
  (char-reader-mark! self #f)
  (char-reader-replay! self '())
  (close-port (char-reader-port self)))
(register-host-methods! "char-reader"
  (list
   (cons "read"
         (with-charbuffer-read
         (lambda (self . rest)
           (if (null? rest)
               (let ((c (char-reader-get-char self))) (if (eof-object? c) -1 (->num (char->integer c))))
               (begin
                 (char-reader-live! self)
                 (let-values (((buf off len) (reader-read-buf-args rest)))
                   (char-reader-read-block! self buf off len)))))))
   (cons "readLine" (lambda (self) (or (char-reader-line self) jolt-nil)))
   (cons "lines" (lambda (self) (reader-line-stream self char-reader-held-line char-reader-line-across)))
   (cons "ready" char-reader-ready?)
   (cons "skip" (lambda (self n)
                  (reader-skip-check! n)
                  ;; of none, only a BufferedReader looks whether it is open
                  (unless (char-reader-markless? self) (char-reader-live! self))
                  (let loop ((i 0) (k (jnum->exact n)))
                    (if (or (>= i k) (eof-object? (char-reader-get-char self))) (->num i)
                        (loop (+ i 1) k)))))
   (cons "close" (lambda (self) (char-reader-close! self) jolt-nil))
   (cons "markSupported" (lambda (self) (not (char-reader-markless? self))))
   (cons "mark" (lambda (self limit)
                  (when (char-reader-markless? self) (reader-no-mark! self))
                  (let ((limit (read-ahead-limit limit)))
                    (char-reader-live! self)
                    (char-reader-mark-set! self limit)
                    jolt-nil)))
   (cons "reset" (lambda (self)
                   (when (char-reader-markless? self) (reader-no-reset! self))
                   (char-reader-live! self)
                   (char-reader-reset! self)
                   jolt-nil))
   (cons "toString" host-object-tostring)))

;; --- java.io.BufferedReader -------------------------------------------------
;; BufferedReader's constructor was the identity over jolt's own readers (each
;; wraps a Chez port, already buffered, already carrying the method table), and
;; over a Reader the USER wrote it was a delegating wrapper reading one
;; character at a time. Neither reads ahead, and the JVM's does: what it has
;; buffered is gone from the reader it wraps, so a program reading both saw
;; different input on jolt (jolt-kjlp), and (class (BufferedReader. sr)) was
;; StringReader.
;;
;; So: java.io.BufferedReader, ported from the JDK's. It fills a char buffer of
;; its own from the wrapped object's .read -- the one method java.io.Reader
;; leaves abstract -- asking for the whole buffer in one call, so what it has
;; read ahead is gone from the wrapped reader, as on the JVM: (io/reader *in*)
;; then read-line on *in* finds the lines the BufferedReader already holds.
;; read / readLine / skip / ready / mark / reset work off that buffer.
;;
;; state #(inner skip-lf? cb next n mark limit mark-skip-lf?): cb is the char
;; array (#f once closed), cb[next..n) the unread chars, mark the marked index,
;; -1 unmarked or -2 invalidated, and skip-lf? that a readLine ended on \r so a
;; \n next is the same line end.
(define (reader-adapter-inner self) (vector-ref (jhost-state self) 0))
(define (make-reader-adapter inner . size)
  (let ((sz (if (pair? size) (car size) 8192)))
    (when (<= sz 0) (throw-jvm (quote IllegalArgumentException) "Buffer size <= 0"))
    (make-jstream "reader-adapter" (vector inner #f (na-char-array sz) 0 0 -1 0 #f) (stream-lock-over inner))))
;; Does obj implement `name` at n arguments? A reify's method table is keyed by
;; NAME alone, so iface-method cannot answer the arity question for one; the
;; stored method is a plain procedure whose arity mask includes its own `self`,
;; so ask the procedure. A deftype's table is keyed by arity and iface-method
;; already answered. A proxy that does not write the method has its base object's.
(define (obj-has-method? obj name n)
  (if (jhost? obj)
      ;; a host shim's methods live in its tag table, not iface-method (which
      ;; knows only deftype/reify); closing a BufferedReader over one has to
      ;; reach its .close, as the JVM's does (with-open over io/reader of a pipe)
      (let ((f (host-method-ref (jhost-tag obj) name)))
        (and f (host-arity-ok? f n #t)))
      (let ((m (iface-method obj name n)))
        (if m
            (or (not (procedure? m)) (logbit? (+ n 1) (procedure-arity-mask m)))
            (let ((base (reify-delegate obj))) (and base (obj-has-method? base name n)))))))
;; A reify/proxy records the interfaces it was written against, and a
;; java.io.InputStream has a .read too — one that hands back BYTES. Decoding
;; those as characters would be a silent mojibake, so a value that declares
;; itself a byte stream is left to the coercion error it already got rather than
;; quietly read as latin-1.
(define (declares-class? x fqn)
  (and (jreify? x) (member fqn (jreify-host-tags x)) #t))
;; A stdlib class built on a host tagged-table (jolt.socket's SocketInputStream
;; and SocketOutputStream) says the same with a marker key, :jolt/in-stream or
;; :jolt/out-stream: it answers the whole java.io contract, read(byte[],int,int)
;; or write(byte[],int,int) included, so every coercion site can drive it the
;; way it drives a reify. Without it (io/reader (.getInputStream sock)) — the
;; ordinary way to read a socket in Clojure — and slurp, io/copy, io/writer and
;; io/output-stream over a socket's streams all raised "Cannot open".
;; :jolt/input-stream is an older, narrower marker (a read()-only byte shim that
;; slurp and io/copy drain a byte at a time) and is left as it is.
(define (marked-stream? x k)
  (and (htable? x) (jolt-truthy? (jolt-ref-get x k))))
(define in-stream-marker (keyword "jolt" "in-stream"))
(define out-stream-marker (keyword "jolt" "out-stream"))
(define (user-in-stream? x)
  (or (declares-class? x "java.io.InputStream") (marked-stream? x in-stream-marker)))
;; The concrete method NAME of java.io.InputStream / OutputStream for a marked
;; stream, or #f: what a reify declaring the class inherits (host-static.ss
;; abstract-class-method), for a tagged-table stream that defines only the
;; read / write the class leaves abstract. jolt.socket's SocketInputStream had
;; no readAllBytes.
(define (stream-contract-method obj name)
  (let ((h (cond ((marked-stream? obj in-stream-marker)
                  (hashtable-ref abstract-methods-tbl "java.io.InputStream" #f))
                 ((marked-stream? obj out-stream-marker)
                  (hashtable-ref abstract-methods-tbl "java.io.OutputStream" #f))
                 (else #f))))
    (and h (hashtable-ref h name #f))))
;; …and the other three java.io roots a reify/proxy extends. Each is the class it
;; declares to every coercion site — slurp, spit, io/reader, io/writer, io/copy,
;; io/input-stream, io/output-stream — which drive it through the read / write
;; the class leaves abstract, as the JVM's IOFactory does; the methods the class
;; supplies for free come from the tables below.
(define (user-out-stream? x)
  (or (declares-class? x "java.io.OutputStream") (marked-stream? x out-stream-marker)))
(define (user-writer? x) (declares-class? x "java.io.Writer"))
;; A value io/reader and BufferedReader should adapt rather than reject: not one
;; of jolt's own reader jhosts (those pass through), but something that answers
;; .read — the java.io.Reader contract as far as either of them needs it.
(define (user-reader? x)
  (and (not (jhost? x))
       (or (obj-has-method? x "read" 3) (obj-has-method? x "read" 0))
       (not (user-in-stream? x))))
;; One read of the wrapped reader into buf: the count, or -1 at end of input.
;; read(char[],int,int) is the abstract method, so a Reader has it -- every one
;; of jolt's does; a reify that wrote only read() gets a character and then the
;; rest while it says it is ready, which is how java.io.Reader's own
;; read(char[],int,int) would drive it.
(define (reader-adapter-inner-read inner buf off len)
  (if (or (jhost? inner) (obj-has-method? inner "read" 3))
      (let ((n (record-method-dispatch inner "read" (list->cseq (list buf (->num off) (->num len))))))
        (if (jolt-nil? n) -1 (jnum->exact n)))
      (jnum->exact
       (reader-fill-available! buf off len
         (lambda ()
           (let ((c (record-method-dispatch inner "read" jolt-nil)))
             (if (or (jolt-nil? c) (< (jnum->exact c) 0)) (eof-object) (integer->char (jnum->exact c)))))
         (lambda () (reader-ready? inner))))))
;; The N units READER has just put in BUF from OFF on, as text. A program's own Reader
;; may answer UTF-16 units: a pair is one jolt character, so a high unit that came
;; last is followed by the next one read, and that by another while it is high too.
(define (reader-chunk-text reader buf off n)
  (if (string? (jolt-array-vec buf))
      (substring (jolt-array-vec buf) off (+ off n))
      (let* ((one (na-char-array 1))
             (more? (lambda ()
                      (let again ()
                        (let ((k (reader-adapter-inner-read reader one 0 1)))
                          (if (= k 0) (again) (> k 0)))))))
        (let loop ((units '()) (last (ja-ref buf (+ off n -1))))
          (if (and (jsurr-high? last) (more?))
              (loop (cons (ja-ref one 0) units) (ja-ref one 0))
              (let ((all (na-char-array (+ n (length units)))))
                (do ((i 0 (+ i 1))) ((= i n)) (ja-set! all i (ja-ref buf (+ off i))))
                (do ((i n (+ i 1)) (l (reverse units) (cdr l))) ((null? l)) (ja-set! all i (car l)))
                (char-array->string all)))))))
(define (ra-open! self)
  (or (vector-ref (jhost-state self) 2) (throw-jvm 'java.io.IOException "Stream closed")))
(define (ra-avail st) (- (vector-ref st 4) (vector-ref st 3)))
;; cb is a char[]; its backing is a Scheme string, which the scans and copies
;; below use directly
(define (ra-str st) (jolt-array-vec (vector-ref st 2)))
(define (ra-peek st) (string-ref (ra-str st) (vector-ref st 3)))
(define (ra-advance! st k) (vector-set! st 3 (+ k (vector-ref st 3))))
;; BufferedReader.fill: keep what a live mark still covers, then one read of the
;; wrapped reader for the rest of the buffer (again while it answers 0).
(define (ra-fill! self)
  (let* ((st (jhost-state self))
         (mark (vector-ref st 5))
         (dst (if (< mark 0)
                  0
                  (let ((delta (- (vector-ref st 3) mark))
                        (limit (vector-ref st 6)))
                    (if (>= delta limit)
                        (begin (vector-set! st 5 -2) (vector-set! st 6 0) 0)
                        (let* ((kept (substring (ra-str st) mark (+ mark delta))))
                          (when (> limit (ja-len (vector-ref st 2)))
                            (vector-set! st 2 (na-char-array limit)))
                          (sa-string-copy-range! (ra-str st) 0 kept 0 delta)
                          (vector-set! st 5 0)
                          (vector-set! st 3 delta)
                          (vector-set! st 4 delta)
                          delta)))))
         (cb (vector-ref st 2))
         (n (let loop ()
              (let ((n (reader-adapter-inner-read (vector-ref st 0) cb dst (- (ja-len cb) dst))))
                (if (= n 0) (loop) n)))))
    (when (> n 0)
      ;; units in a backing that no longer is a string go back to one as text
      (let ((n (if (string? (jolt-array-vec cb))
                   n
                   (let ((kept (char-array-region cb 0 dst))
                         (text (reader-chunk-text (vector-ref st 0) cb dst n)))
                     ;; longer than what was asked for when it had to end a pair
                     (vector-set! st 2 (na-char-array (max (ja-len cb) (+ dst (string-length text)))))
                     (sa-string-copy-range! (ra-str st) 0 kept 0 dst)
                     (sa-string-copy-range! (ra-str st) dst text 0 (string-length text))
                     (string-length text)))))
        (vector-set! st 4 (+ dst n))
        (vector-set! st 3 dst)))))
;; read(): one character code, -1 at end of input. The common case -- open, a
;; character buffered, no \n owed -- is one string-ref.
(define (ra-read-char self) (or (ra-held-char self) (ra-read-char-slow self)))
;; The common case alone, else #f (stream-lock.ss stream-held). The wrapped reader, which
;; has seen the array, may have put in it what a string cannot hold.
(define (ra-held-char self)
  (let* ((st (held-state self)) (cb (held-ref st 2)) (i (held-ref st 3)))
    (and cb
         (fx<? i (held-ref st 4))
         (not (held-ref st 1))
         (let ((s (jolt-array-vec cb)))
           (and (string? s)
                (begin (held-set! st 3 (fx+ i 1))
                       (char->integer (string-ref s i))))))))
(register-held-method! "reader-adapter" "read" ra-held-char)
(define (ra-read-char-slow self)
  (ra-open! self)
  (let ((st (jhost-state self)))
    (let loop ()
      (when (<= (ra-avail st) 0) (ra-fill! self))
      (if (<= (ra-avail st) 0)
          -1
          (let ((c (char->integer (ra-peek st))))
            (ra-advance! st 1)
            (cond ((not (vector-ref st 1)) c)
                  (else (vector-set! st 1 #f) (if (= c 10) (loop) c))))))))
;; BufferedReader.read1: from the buffer, or straight into buf when the request
;; is at least a buffer's worth and nothing (a mark, an owed \n) needs the buffer
(define (ra-read1-into self buf off len)
  (let ((st (jhost-state self)))
    (define (copy)
      (if (<= (ra-avail st) 0)
          -1
          (let ((k (min len (ra-avail st))) (src (ra-str st)) (nx (vector-ref st 3))
                (v (and (jolt-array? buf) (jolt-array-vec buf))))
            (if (and (string? v) (<= (+ off k) (string-length v)))
                (sa-string-copy-range! v off src nx (+ nx k))
                (do ((i 0 (+ i 1))) ((= i k)) (ja-set! buf (+ off i) (string-ref src (+ nx i)))))
            (ra-advance! st k)
            k)))
    (define (after-fill)
      (when (and (vector-ref st 1) (> (ra-avail st) 0))
        (vector-set! st 1 #f)
        (when (char=? (ra-peek st) #\newline)
          (ra-advance! st 1)
          (when (<= (ra-avail st) 0) (ra-fill! self))))
      (copy))
    (cond ((> (ra-avail st) 0) (after-fill))
          ((and (>= len (ja-len (vector-ref st 2))) (< (vector-ref st 5) 0) (not (vector-ref st 1)))
           (reader-adapter-inner-read (vector-ref st 0) buf off len))
          (else (ra-fill! self) (after-fill)))))
;; read(cbuf, off, len): what the buffer has, then more only while the wrapped
;; reader says the next read would not block
(define (ra-read-into self buf off len)
  (ra-open! self)
  (if (= len 0)
      0
      (let ((n (ra-read1-into self buf off len)))
        (if (<= n 0)
            n
            (let loop ((n n))
              (if (and (< n len) (reader-ready? (reader-adapter-inner self)))
                  (let ((n1 (ra-read1-into self buf (+ off n) (- len n))))
                    (if (<= n1 0) n (loop (+ n n1))))
                  n))))))
;; readLine: \n, \r and \r\n end a line; a \r leaves skip-lf? set so the \n of
;; the pair is not the next line. The line, or #f at end of input.
(define (ra-read-line self) (or (ra-held-line self) (ra-read-line-across self)))
;; …when the buffer has all of it, its terminator too, and it is no longer than is looked
;; for under a held lock, else #f (stream-lock.ss stream-held)
(define (ra-held-line self)
  (let* ((st (jhost-state self)) (at (vector-ref st 3)) (end (vector-ref st 4)))
    (and (fx<? at end)
         (vector-ref st 2)
         (string? (ra-str st))
         (let* ((cb (ra-str st))
                (start (if (and (vector-ref st 1) (char=? (string-ref cb at) #\newline)) (fx+ at 1) at))
                (stop (line-end-in cb start (fxmin end (fx+ start held-line-length)))))
           (and stop
                (begin
                  (vector-set! st 3 (fx+ stop 1))
                  (vector-set! st 1 (char=? (string-ref cb stop) #\return))
                  (substring cb start stop)))))))
(register-held-method! "reader-adapter" "readLine" ra-held-line)
(define (ra-read-line-across self)
  (ra-open! self)
  (let ((st (jhost-state self)) (out #f))
    (define (port!) (or out (begin (set! out (open-output-string)) out)))
    (let loop ((omit-lf? (vector-ref st 1)) (any? #f))
      (when (<= (ra-avail st) 0) (ra-fill! self))
      (if (<= (ra-avail st) 0)
          (and any? (let ((s (get-output-string out))) (and (> (string-length s) 0) s)))
          (begin
            (when (and omit-lf? (char=? (ra-peek st) #\newline)) (ra-advance! st 1))
            (vector-set! st 1 #f)
            (let ((cb (ra-str st)) (start (vector-ref st 3)) (end (vector-ref st 4)))
              (let scan ((i start))
                (cond
                  ((fx=? i end)
                   (put-string (port!) cb start (fx- end start))
                   (vector-set! st 3 end)
                   (loop #f #t))
                  ((let ((c (string-ref cb i))) (or (char=? c #\newline) (char=? c #\return)))
                   (vector-set! st 3 (fx+ i 1))
                   (when (char=? (string-ref cb i) #\return) (vector-set! st 1 #t))
                   (if any?
                       (begin (put-string (port!) cb start (fx- i start)) (get-output-string out))
                       (substring cb start i)))
                  (else (scan (fx+ i 1)))))))))))
;; What is left, as a string: the buffered rest, then the wrapped reader's own
;; drain -- only over one of jolt's readers, so slurp keeps its fast path.
(define (ra-drain self drain-inner)
  (ra-open! self)
  (let ((st (jhost-state self)) (inner (reader-adapter-inner self)))
    (when (and (vector-ref st 1) (<= (ra-avail st) 0)) (ra-fill! self))
    (when (and (vector-ref st 1) (> (ra-avail st) 0))
      (when (char=? (ra-peek st) #\newline) (ra-advance! st 1)))
    (vector-set! st 1 #f)
    (if (>= (vector-ref st 3) (vector-ref st 4))
        (drain-inner inner)
        (let ((head (substring (ra-str st) (vector-ref st 3) (vector-ref st 4))))
          (vector-set! st 3 (vector-ref st 4))
          (string-append head (drain-inner inner))))))
(define (ra-skip self n)
  (reader-skip-check! n)
  (ra-open! self)
  (let ((st (jhost-state self)))
    (let loop ((r n))
      (if (<= r 0)
          n
          (begin
            (when (<= (ra-avail st) 0) (ra-fill! self))
            (if (<= (ra-avail st) 0)
                (- n r)
                (begin
                  (when (vector-ref st 1)
                    (vector-set! st 1 #f)
                    (when (char=? (ra-peek st) #\newline) (ra-advance! st 1)))
                  (let ((d (ra-avail st)))
                    (if (<= r d)
                        (begin (ra-advance! st r) n)
                        (begin (ra-advance! st d) (loop (- r d))))))))))))
(define (ra-ready? self)
  (ra-open! self)
  (let ((st (jhost-state self)) (inner (reader-adapter-inner self)))
    (when (vector-ref st 1)
      (when (and (<= (ra-avail st) 0) (reader-ready? inner)) (ra-fill! self))
      (when (> (ra-avail st) 0)
        (when (char=? (ra-peek st) #\newline) (ra-advance! st 1))
        (vector-set! st 1 #f)))
    (or (> (ra-avail st) 0) (reader-ready? inner))))
(register-host-methods! "reader-adapter"
  (list
   (cons "read"
         (with-charbuffer-read
         (lambda (self . rest)
           (if (null? rest)
               (ra-read-char self)
               (begin
                 ;; read(char[]) asks the array its length before it is about the reader
                 (when (pair? (cdr rest)) (ra-open! self))
                 (let-values (((buf off len) (reader-read-buf-args rest)))
                   (->num (ra-read-into self buf off len))))))))
   (cons "readLine" (lambda (self) (or (ra-read-line self) jolt-nil)))
   (cons "lines" (lambda (self) (reader-line-stream self ra-held-line ra-read-line-across)))
   (cons "skip" (lambda (self n) (->num (ra-skip self (jolt-box-long n)))))
   (cons "ready" (lambda (self) (ra-ready? self)))
   (cons "markSupported" (lambda (self) #t))
   (cons "mark" (lambda (self limit)
                  (let ((limit (read-ahead-limit limit)) (st (jhost-state self)))
                    (ra-open! self)
                    (vector-set! st 6 limit)
                    (vector-set! st 5 (vector-ref st 3))
                    (vector-set! st 7 (vector-ref st 1))
                    jolt-nil)))
   (cons "reset" (lambda (self)
                   (ra-open! self)
                   (let* ((st (jhost-state self)) (mark (vector-ref st 5)))
                     (when (< mark 0)
                       (throw-jvm 'java.io.IOException (if (= mark -2) "Mark invalid" "Stream not marked")))
                     (vector-set! st 3 mark)
                     (vector-set! st 1 (vector-ref st 7))
                     jolt-nil)))
   ;; the wrapped reader's close, when it has one -- a Reader that implements
   ;; none is still a legal argument here, and closing it does nothing
   (cons "close" (lambda (self)
                   (let ((st (jhost-state self)) (inner (reader-adapter-inner self)))
                     (when (vector-ref st 2)
                       (dynamic-wind
                         jolt-finally-in
                         (lambda () (when (obj-has-method? inner "close" 0)
                                      (record-method-dispatch inner "close" jolt-nil)))
                         (lambda () (vector-set! st 2 #f)))))
                   jolt-nil))
   (cons "toString" host-object-tostring)))

;; --- java.io.CharArrayReader --------------------------------------------------
;; state: #(array pos marked end), the array #f once closed. It is the program's own, read
;; as it stands at each read.
(define (char-array-reader? x) (and (jhost? x) (string=? (jhost-tag x) "char-array-reader")))
(define (make-char-array-reader a off end)
  (when (jolt-nil? a) (throw-null-array "buf"))
  (unless (char-array-arg? a)
    (throw-jvm 'IllegalArgumentException "No matching ctor found for class java.io.CharArrayReader"))
  (make-jstream "char-array-reader" (vector a off off (or end (ja-len a))) (new-stream-lock)))
(reg-ctor! '("CharArrayReader" "java.io.CharArrayReader")
  (case-lambda
    ((a) (make-char-array-reader a 0 #f))
    ((a off len)
     (let* ((off (jolt-box-int off)) (len (jolt-box-int len)) (r (make-char-array-reader a off #f))
            (n (vector-ref (jhost-state r) 3)))
       (unless (and (<= 0 off n) (<= 0 len) (<= (+ off len) 2147483647))
         (throw-jvm 'IllegalArgumentException jolt-nil))
       (vector-set! (jhost-state r) 3 (min n (+ off len)))
       r))))
;; read() from an array of characters alone, else #f (stream-lock.ss stream-held)
(define (char-array-reader-held-char self)
  (let* ((st (held-state self)) (a (held-ref st 0)) (s (and a (jolt-array-vec a))) (i (held-ref st 1)))
    (and (string? s)
         (if (fx<? i (held-ref st 3))
             (begin (held-set! st 1 (fx+ i 1)) (char->integer (string-ref s i)))
             -1))))
(register-held-method! "char-array-reader" "read" char-array-reader-held-char)
;; How many characters are left, or what a closed one raises.
(define (char-array-reader-left self)
  (let ((st (jhost-state self)))
    (unless (vector-ref st 0) (io-throw "Stream closed"))
    (fx- (vector-ref st 3) (vector-ref st 1))))
;; Where it is, before it moves on by N.
(define (char-array-reader-pass! self n)
  (let* ((st (jhost-state self)) (at (vector-ref st 1)))
    (vector-set! st 1 (fx+ at n))
    at))
(define (char-array-reader-read self . rest)
  (define (array) (vector-ref (jhost-state self) 0))
  (if (null? rest)
      (if (fx=? (char-array-reader-left self) 0)
          -1
          (->num (char-or-unit->integer (ja-ref (array) (char-array-reader-pass! self 1)))))
      (begin
        ;; read(char[]) asks the array its length before it is about the reader
        (when (pair? (cdr rest)) (char-array-reader-left self))
        (let-values (((buf off len) (reader-read-buf-args rest)))
          (let* ((left (char-array-reader-left self)) (n (min left len)))
            (cond ((and (fx=? left 0) (> len 0)) -1)
                  (else (sys-arraycopy (array) (char-array-reader-pass! self n) buf off n)
                        (->num n))))))))
(register-host-methods! "char-array-reader"
  (list
   (cons "read" (with-charbuffer-read char-array-reader-read))
   (cons "skip" (lambda (self n)
                  (let ((k (max 0 (min (jolt-box-long n) (char-array-reader-left self)))))
                    (char-array-reader-pass! self k)
                    (->num k))))
   (cons "ready" (lambda (self) (fx>? (char-array-reader-left self) 0)))
   (cons "markSupported" (lambda (self) #t))
   (cons "mark" (lambda (self limit)
                  (jolt-box-int limit)
                  (char-array-reader-left self)
                  (vector-set! (jhost-state self) 2 (char-array-reader-pass! self 0))
                  jolt-nil))
   (cons "reset" (lambda (self)
                   (char-array-reader-left self)
                   (vector-set! (jhost-state self) 1 (vector-ref (jhost-state self) 2))
                   jolt-nil))
   (cons "close" (lambda (self) (vector-set! (jhost-state self) 0 #f) jolt-nil))
   (cons "toString" host-object-tostring)))

;; --- java.io.CharArrayWriter --------------------------------------------------
;; state: #(buf count), a growable Chez string (fast path) or vector of
;; chars/jsurrs (when any UTF-16 surrogate unit is written) holding [0, count).
(define (caw-ensure! st need)
  (let* ((buf (vector-ref st 0))
         (str? (string? buf))
         (cap (if str? (string-length buf) (vector-length buf))))
    (when (fx>? need cap)
      (let ((ncap (max need (max 32 (fx* cap 2)))) (cnt (vector-ref st 1)))
        (if str?
            (let ((nbuf (make-string ncap #\nul)))
              (sa-string-copy-range! nbuf 0 buf 0 cnt)
              (vector-set! st 0 nbuf))
            (let ((nbuf (make-vector ncap #\nul)))
              (do ((i 0 (fx+ i 1))) ((fx=? i cnt)) (vector-set! nbuf i (vector-ref buf i)))
              (vector-set! st 0 nbuf)))))))
(define (caw-promote! st)
  (let ((buf (vector-ref st 0)))
    (when (string? buf)
      (let* ((cap (string-length buf)) (cnt (vector-ref st 1)) (v (make-vector cap #\nul)))
        (do ((i 0 (fx+ i 1))) ((fx=? i cnt)) (vector-set! v i (string-ref buf i)))
        (vector-set! st 0 v)))))
(define (caw-write-unit! st u)
  (let ((cnt (vector-ref st 1)))
    (if (and (fx>=? u #xD800) (fx<=? u #xDFFF))
        (begin
          (caw-promote! st)
          (caw-ensure! st (fx+ cnt 1))
          (vector-set! (vector-ref st 0) cnt (jolt-surrogate u)))
        (let ((ch (integer->char u)))
          (caw-ensure! st (fx+ cnt 1))
          (let ((buf (vector-ref st 0)))
            (if (string? buf) (string-set! buf cnt ch) (vector-set! buf cnt ch)))))
    (vector-set! st 1 (fx+ cnt 1))))
(define (caw-write-char! st ch)
  (let ((cnt (vector-ref st 1)))
    (caw-ensure! st (fx+ cnt 1))
    (let ((buf (vector-ref st 0)))
      (if (string? buf) (string-set! buf cnt ch) (vector-set! buf cnt ch)))
    (vector-set! st 1 (fx+ cnt 1))))
(define (caw-write-str! st s off len)
  (when (fx>? len 0)
    (let ((cnt (vector-ref st 1)))
      (caw-ensure! st (fx+ cnt len))
      (let ((buf (vector-ref st 0)))
        (if (string? buf)
            (sa-string-copy-range! buf cnt s off (fx+ off len))
            (do ((i 0 (fx+ i 1))) ((fx=? i len))
              (vector-set! buf (fx+ cnt i) (string-ref s (fx+ off i))))))
      (vector-set! st 1 (fx+ cnt len)))))
(define (caw-write-chars! st arr off len)
  (when (fx>? len 0)
    (let ((v (jolt-array-vec arr)))
      (if (string? v)
          (caw-write-str! st v off len)
          (do ((i 0 (fx+ i 1))) ((fx=? i len))
            (let ((el (ja-ref arr (fx+ off i))))
              (cond ((char? el) (caw-write-char! st el))
                    ((jsurr? el) (caw-write-unit! st (jsurr-unit el)))
                    (else (caw-write-unit! st (char-or-unit->integer el))))))))))
(define (caw-write-piece! st p)
  (cond ((string? p) (caw-write-str! st p 0 (string-length p)))
        ((jsurr? p) (caw-write-unit! st (jsurr-unit p)))
        ((torn-text? p)
         (when (torn-text-lead p) (caw-write-unit! st (torn-text-lead p)))
         (let ((s (torn-text-text p))) (caw-write-str! st s 0 (string-length s)))
         (when (torn-text-trail p) (caw-write-unit! st (torn-text-trail p))))))
(define (caw-to-char-array self)
  (let* ((st (jhost-state self)) (buf (vector-ref st 0)) (cnt (vector-ref st 1)))
    (if (string? buf)
        (make-jolt-array (substring buf 0 cnt) 'char)
        (let ((v (make-vector cnt #\nul)))
          (do ((i 0 (fx+ i 1))) ((fx=? i cnt)) (vector-set! v i (vector-ref buf i)))
          (make-jolt-array v 'char)))))
(define (caw-string self)
  (let* ((st (jhost-state self)) (buf (vector-ref st 0)) (cnt (vector-ref st 1)))
    (if (string? buf)
        (substring buf 0 cnt)
        (char-array-region (make-jolt-array buf 'char) 0 cnt))))
(reg-ctor! '("CharArrayWriter" "java.io.CharArrayWriter")
  (case-lambda
    (() (make-jstream "char-array-writer" (vector (make-string 32 #\nul) 0) (new-stream-lock)))
    ((n)
     (let ((cap (jolt-box-int n)))
       (when (< cap 0)
         (throw-jvm 'IllegalArgumentException (string-append "Negative initial size: " (number->string cap))))
       (make-jstream "char-array-writer" (vector (make-string (max cap 1) #\nul) 0) (new-stream-lock))))))
(register-host-methods! "char-array-writer"
  (list
   (cons "write"
         (case-lambda
           ((self x)
            (let ((st (jhost-state self)))
              (cond ((number? x)
                     (let ((n (jolt-box-int x)))
                       (caw-write-unit! st (if (and (fx>=? n #x10000) (fx<=? n #x10FFFF))
                                               n
                                               (bitwise-and n #xffff)))))
                    ((string? x) (caw-write-str! st x 0 (string-length x)))
                    ((char-array-arg? x) (caw-write-chars! st x 0 (ja-len x)))
                    ((jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil))
                    (else (no-method-throw "write" self 1))))
            jolt-nil)
           ((self x off len)
            (let ((st (jhost-state self)) (off (jolt-box-int off)) (len (jolt-box-int len)))
              (cond ((string? x)
                     (check-from-index-size off len (string-length x) #f)
                     (caw-write-str! st x off len))
                    ((char-array-arg? x)
                     (check-from-index-size off len (ja-len x) #f)
                     (caw-write-chars! st x off len))
                    ((jolt-nil? x) (throw-jvm 'NullPointerException jolt-nil))
                    (else (no-method-throw "write" self 3))))
            jolt-nil)))
   (cons "writeTo"
         (lambda (self out)
           (when (jolt-nil? out) (throw-jvm 'NullPointerException jolt-nil))
           (let ((arr (caw-to-char-array self)))
             (record-method-dispatch out "write" (list->cseq (list arr (->num 0) (->num (ja-len arr))))))
           jolt-nil))
   (cons "append"
         (case-lambda
           ((self x)
            (let ((st (jhost-state self)))
              (if (char? x)
                  (caw-write-char! st x)
                  (caw-write-piece! st (writer-append-text self x '()))))
            self)
           ((self csq start end)
            (caw-write-piece! (jhost-state self) (writer-append-text self csq (list start end)))
            self)))
   (cons "reset" (lambda (self) (vector-set! (jhost-state self) 1 0) jolt-nil))
   (cons "toCharArray" caw-to-char-array)
   (cons "size" (lambda (self) (->num (vector-ref (jhost-state self) 1))))
   (cons "toString" caw-string)
   (cons "flush" (lambda (self) jolt-nil))
   (cons "close" (lambda (self) jolt-nil))))
(register-str-render! (lambda (x) (and (jhost? x) (string=? (jhost-tag x) "char-array-writer"))) caw-string)

;; --- the java.io classes a reify/proxy extends ------------------------------
;; (proxy [java.io.InputStream] [] (read …)) inherits, on the JVM, every method
;; of InputStream it does not name; the proxy macro's fn stands in for ALL
;; overloads of a name it does name, and a method the class leaves abstract
;; that the body omits is a stub raising UnsupportedOperationException. These
;; tables are the four java.io roots' inherited surface (host-static.ss
;; register-abstract-methods!): each method takes the reify as self and reaches
;; the abstract read / write by dispatching on it, so the override runs, and the
;; abstract methods are the stubs. The JDK's own bodies, where they show:
;; InputStream's readers loop read(byte[],int,int) in blocks, Reader.skip reads
;; into a scratch buffer, Writer.append is write(String) / write(int).
(define (abstract-stub name)
  (lambda (self . _) (throw-jvm (quote UnsupportedOperationException) name)))
;; one read(b,off,len) on self -> the count, or -1
(define (user-read-into! self buf off len)
  (jnum->exact (record-method-dispatch self "read" (list->cseq (list buf (->num off) (->num len))))))
;; read(b,off,len) until LEN bytes or end of stream -> the count read
(define (user-read-fully! self buf off len)
  (let loop ((got 0))
    (if (fx>=? got len) got
        (let ((n (user-read-into! self buf (fx+ off got) (fx- len got))))
          (if (< n 0) got (loop (fx+ got n)))))))
;; What is left in the stream, up to LIMIT bytes, read in 8K blocks like
;; readAllBytes and joined once.
(define (user-read-bytes self limit)
  (let loop ((left limit) (blocks '()) (total 0))
    (let* ((size (min left 8192)) (block (na-byte-array size))
           (n (if (fx=? size 0) 0 (user-read-fully! self block 0 size)))
           (blocks (if (fx=? n 0) blocks (cons (cons block n) blocks)))
           (total (+ total n)))
      (if (and (fx>? size 0) (fx=? n size))
          (loop (- left n) blocks total)
          (let ((all (make-bytevector total)))
            (let copy ((blocks blocks) (end total))
              (if (null? blocks)
                  (make-jolt-array all 'byte)
                  (let* ((n (cdar blocks)) (start (- end n)))
                    (ja-bytes->bv! (caar blocks) 0 all start n)
                    (copy (cdr blocks) start)))))))))
(register-abstract-methods! "java.io.InputStream"
  (list
   (cons "read" (abstract-stub "read"))
   (cons "readAllBytes" (lambda (self) (user-read-bytes self 2147483647)))
   (cons "readNBytes"
         (lambda (self . args)
           (if (= 1 (length args))
               (let ((len (jolt-box-int (car args))))
                 (when (< len 0) (throw-jvm (quote IllegalArgumentException) "len < 0"))
                 (user-read-bytes self len))
               (let-values (((buf off len) (read-n-args args)))
                 (->num (user-read-fully! self buf off len))))))
   (cons "skip"
         (lambda (self n)
           (let ((wanted (max 0 (jolt-box-long n)))
                 (scratch (na-byte-array 2048)))
             (let loop ((done 0))
               (if (fx>=? done wanted) (->num done)
                   (let ((got (user-read-into! self scratch 0 (min 2048 (fx- wanted done)))))
                     (if (< got 0) (->num done) (loop (fx+ done got)))))))))
   (cons "skipNBytes" in-stream-skip-exactly!)
   (cons "transferTo"
         (lambda (self out)
           (when (jolt-nil? out) (throw-jvm 'NullPointerException "out"))
           (let ((block (na-byte-array 8192)))
             (let loop ((total 0))
               (let ((n (user-read-into! self block 0 8192)))
                 (if (< n 0) (->num total)
                     (begin
                       (record-method-dispatch out "write" (list->cseq (list block (->num 0) (->num n))))
                       (loop (fx+ total n)))))))))
   (cons "available" (lambda (self) (->num 0)))
   (cons "close" (lambda (self) jolt-nil))
   (cons "mark" (lambda (self . _) jolt-nil))
   (cons "reset" (lambda (self) (io-throw "mark/reset not supported")))
   (cons "markSupported" (lambda (self) #f))))
(register-abstract-methods! "java.io.OutputStream"
  (list
   (cons "write" (abstract-stub "write"))
   (cons "flush" (lambda (self) jolt-nil))
   (cons "close" (lambda (self) jolt-nil))))
;; one read(cbuf,off,len) on a Reader -> the count, or -1
(define (user-read-chars! self buf off len)
  (jnum->exact (record-method-dispatch self "read" (list->cseq (list buf (->num off) (->num len))))))
;; Reader's own methods, over read(cbuf,off,len). Named for the shims that inherit
;; one: a row that names it survives a shake, a lookup in Reader's table does not.
(define (reader-skip! self n)
  (reader-skip-check! n)
  (let ((wanted (jnum->exact n))
        (scratch (na-char-array 1024)))
    (let loop ((done 0))
      (if (fx>=? done wanted) (->num done)
          (let ((got (user-read-chars! self scratch 0 (min 1024 (fx- wanted done)))))
            (if (< got 0) (->num done) (loop (fx+ done got))))))))
(define (reader-transfer-to! self out)
  (when (jolt-nil? out) (throw-jvm 'NullPointerException "out"))
  (let ((block (na-char-array 1024)))
    (let loop ((total 0))
      (let ((n (user-read-chars! self block 0 1024)))
        (if (< n 0) (->num total)
            (begin
              (record-method-dispatch out "write" (list->cseq (list block (->num 0) (->num n))))
              (loop (fx+ total n))))))))
(define (reader-no-mark? self) #f)
(define (reader-no-mark! self . _) (io-throw "mark() not supported"))
(define (reader-no-reset! self) (io-throw "reset() not supported"))
(register-abstract-methods! "java.io.Reader"
  (list
   (cons "read" (abstract-stub "read"))
   (cons "close" (abstract-stub "close"))
   (cons "skip" reader-skip!)
   (cons "transferTo" reader-transfer-to!)
   (cons "ready" (lambda (self) #f))
   (cons "markSupported" reader-no-mark?)
   (cons "mark" reader-no-mark!)
   (cons "reset" reader-no-reset!)))
;; append(csq) is write(String); append(csq,start,end) the subsequence's;
;; append(char) is write(int)
(define (writer-append! self x . rest)
  (record-method-dispatch self "write"
    (jolt-list (if (and (null? rest) (or (char? x) (jsurr? x)))
                   (->num (if (char? x) (char->integer x) (jsurr-unit x)))
                   (writer-append-text self x rest))))
  self)
(register-abstract-methods! "java.io.Writer"
  (list
   (cons "write" (abstract-stub "write"))
   (cons "flush" (abstract-stub "flush"))
   (cons "close" (abstract-stub "close"))
   (cons "append" writer-append!)))

;; --- char output (Writer) ---------------------------------------------------
(define-syntax char-writer-port (syntax-rules () ((_ self) (vector-ref (jhost-state self) 0))))
;; Every jhost on the CHARACTER side of the io split, the mirror of reader-jhost?:
;; char-writer here, and StringWriter / *out* / io/writer-of-a-file over in io.ss
;; and host-static-classes.ss. A print-stream is deliberately absent -- it is a
;; java.io.OutputStream, so it is a legitimate thing to wrap in a writer.
(define (writer-jhost? x)
  (and (jhost? x)
       (member (jhost-tag x) '("char-writer" "writer" "port-writer" "piped-writer"))
       #t))
;; state #(port downstream sink class [size]): downstream is the stream this writer
;; wraps, when it wraps one; class is the java.io class it reports, #f for a
;; plain java.io.Writer; size is that of a BufferedWriter's own buffer. flush/close
;; have to reach downstream — java.io.OutputStreamWriter.flush
;; flushes its own encoder AND the stream underneath, which is what makes a
;; PrintStream over a logging proxy emit on (println …), since println flushes.
(define (make-char-writer port . down)
  (let ((down (and (pair? down) (car down))))
    (make-jstream "char-writer" (vector port down #f #f)
      (if down (stream-lock-over down) (new-stream-lock)))))
;; The writer a print-method is handed over the port of the print it is called from,
;; which that print has to itself.
(define (make-print-port-writer port)
  (make-jstream "char-writer" (vector port #f #f #f) #f))
(define (char-writer-downstream self) (vector-ref (jhost-state self) 1))
;; The byte port a charset writer encodes into (make-charset-writer), or #f. A
;; flush has to reach it: the encoder hands it whole blocks and leaves them in
;; its buffer, rather than flushing it once per block.
(define (char-writer-sink self) (vector-ref (jhost-state self) 2))
(define (char-writer-class self) (vector-ref (jhost-state self) 3))
(define-syntax char-writer-size
  (syntax-rules () ((_ self) (let ((st (jhost-state self))) (and (fx>? (vector-length st) 4) (vector-ref st 4))))))
(define (char-writer-classed! w cls) (vector-set! (jhost-state w) 3 cls) w)
(define (buffered-char-writer? x)
  (and (char-writer? x) (equal? (char-writer-class x) "java.io.BufferedWriter")))
;; The port to write, or the JVM's IOException once closed, as out-stream-live-port
;; does for the byte side: a closed Chez port raised a classless "put-string: not
;; permitted on closed port". A second close is a no-op on the JVM, so close asks
;; port-closed? itself.
(define (char-writer-live-port self)
  (let ((port (char-writer-port self)))
    (if (port-closed? port) (io-throw "Stream closed") port)))
;; What the calling thread is printing into SELF goes there before anything it writes
;; from inside the print (print-to-char-writer).
(define-syntax char-writer-own-prints!
  (syntax-rules ()
    ((_ self) (unless (null? (jstream-prints self)) (char-writer-hand-over! self)))))
;; The piece S into the writer when the buffer has room for it and to spare, else #f
;; (stream-lock.ss stream-held). To spare, as a piece that fills the buffer is sent on,
;; and the port of a BufferedWriter holds one character more than its buffer does. Syntax,
;; as newLine is little more than this.
(define-syntax char-writer-held-put
  (syntax-rules ()
    ((_ self s)
     (let ((port (held-ref (held-state self) 0)))
       (and (null? (held-prints self))
            (not (held-half self))
            (cond ((char? s) (and (fx>? (textual-port-output-count port) 2) (begin (put-char port s) #t)))
                  ((string? s) (and (fx>? (textual-port-output-count port) (fx+ (string-length s) 1))
                                    (begin (put-string port s) #t)))
                  (else #f)))))))
;; Any piece S: a character, or what writer-piece-range and writer-append-text make. It is
;; made before the lock is taken (stream-lock.ss). HOW is 'unit for write(int), 'array for
;; write(char[], int, int), else 'text.
(define (char-writer-put! self s how)
  (unless (stream-held self (char-writer-held-put self s))
    (char-writer-own-prints! self)
    (stream-call self #f
      (let ((port (char-writer-live-port self)) (text (sink-text self (if (char? s) (string s) s))))
        (char-writer-fill! self port text 0 (string-length text) how)))))
;; COUNT characters of S from START on into SELF's PORT. A BufferedWriter's own buffer
;; goes on as the JDK's does: as often as text fills it; when it is full already, for a
;; 'unit; and an 'array as long as the buffer or longer goes on whole after it. The port
;; holds one character more than SIZE, so it never goes on by itself.
(define (char-writer-fill! self port s start count how)
  (let ((size (char-writer-size self)))
    (cond
      ((not size) (put-string port s start count))
      ((eq? how 'unit)
       (when (fx>=? (port-output-index port) size) (flush-output-port port))
       (put-string port s start count))
      ((and (eq? how 'array) (fx>=? count size))
       (flush-output-port port)
       (put-string port s start count)
       (flush-output-port port))
      (else
       (let loop ((i start) (left count))
         (when (fx>? left 0)
           (let ((n (fxmin left (fx- size (port-output-index port)))))
             (put-string port s i n)
             (when (fx=? (port-output-index port) size) (flush-output-port port))
             (loop (fx+ i n) (fx- left n)))))))))
;; write and append take what every other Writer here takes (writer-piece-range,
;; append-text): an int as its character, a char[] or String with an (off len)
;; region, and append's (csq start end) subsequence with nil as "null".
(register-host-methods! "char-writer"
  (list
   (cons "write" (case-lambda
                   ((self x)
                    (cond ((string? x) (char-writer-put! self x 'text))
                          ;; an int that is a character by itself
                          ((and (fixnum? x) (fx<=? 0 x #xD7FF)) (char-writer-put! self (integer->char x) 'unit))
                          (else (char-writer-put! self (writer-piece-range self x '()) (if (number? x) 'unit 'array))))
                    jolt-nil)
                   ((self x off len)
                    (let ((how (if (string? x) 'text 'array)))
                      (cond
                        ((writer-range-piece x off len) => (lambda (s) (char-writer-put! self s how)))
                        (else
                         ;; A closed writer says so before it looks at the range, but that an
                         ;; encoder cuts a String first.
                         (when (or (buffered-char-writer? self) (not (string? x))) (char-writer-live-port self))
                         (char-writer-put! self (writer-piece-range self x (list off len)) how))))
                    jolt-nil)))
   (cons "append" (case-lambda
                    ((self x)
                     (cond ((char? x) (char-writer-put! self x 'unit))
                           ((string? x) (char-writer-put! self x 'text))
                           (else (char-writer-put! self (writer-append-text self x '()) 'text)))
                     self)
                    ((self x start end)
                     (char-writer-put! self (writer-append-text self x (list start end)) 'text)
                     self)))
   (cons "newLine" (lambda (self)
                     (or (stream-held self (char-writer-held-put self #\newline))
                         (char-writer-put! self #\newline 'text))
                     jolt-nil))
   (cons "flush" (lambda (self)
                   (char-writer-own-prints! self)
                   (flush-output-port (char-writer-live-port self))
                   (let ((bp (char-writer-sink self)))
                     (when (and bp (not (port-closed? bp))) (flush-output-port bp)))
                   (let ((d (char-writer-downstream self)))
                     (when d (record-method-dispatch d "flush" jolt-nil)))
                   jolt-nil))
   (cons "close" (lambda (self)
                   (char-writer-own-prints! self)
                   (let ((port (char-writer-port self)))
                     (unless (port-closed? port)
                       (body-then-close
                         (lambda ()
                           ;; a high surrogate still waiting for its low one
                           (put-string port (sink-text self ""))
                           (flush-output-port port)
                           ;; before the downstream close, which may close the
                           ;; stream the sink's buffered bytes are bound for; an
                           ;; OutputStreamWriter flushes that stream too
                           (let ((bp (char-writer-sink self)) (d (char-writer-downstream self)))
                             (when bp
                               (unless (port-closed? bp) (flush-output-port bp))
                               (when d (record-method-dispatch d "flush" jolt-nil)))))
                         (lambda ()
                           (dynamic-wind
                             jolt-finally-in
                             (lambda ()
                               (let ((d (char-writer-downstream self)))
                                 (when d (record-method-dispatch d "close" jolt-nil))))
                             (lambda ()
                               ;; the sink first: closing the port closes it
                               (let ((bp (char-writer-sink self))) (when bp (abandon-port! bp)))
                               (abandon-port! port)))))))
                   jolt-nil))
   (cons "toString" host-object-tostring)))

;; --- constructors -----------------------------------------------------------

;; --- text over bytes in a named charset ----------------------------------------
;; What io/reader and io/writer build when given :encoding, and what the
;; InputStreamReader / OutputStreamWriter / FileReader / FileWriter constructors
;; build when given a charset. Every one of those used to accept the charset and
;; read or write UTF-8 regardless. The charset is checked by name first, as the JVM does when the reader or writer is
;; constructed.
;;
;; Writing: each block the port hands over is encoded through charset-encode-bv
;; (natives-str.ss), the same encoder .getBytes uses. UTF-16 marks its byte order
;; once, at the start of the stream, and is plain big-endian after that -- else
;; the mark would reappear at every block boundary.
;;
;; The encoded bytes stay in bp's buffer until the writer flushes or closes,
;; which is why only make-charset-writer calls this: it records bp so the
;; writer's flush reaches it. Flushing bp once per block made every non-UTF-8
;; write cost a write(2) per block, 8x the UTF-8 writer's time.
;;
;; REPORT? encodes as a CharsetEncoder does by default: a character the charset
;; cannot hold is UnmappableCharacterException when its block is encoded -- at a
;; flush or close, as the JDK's StreamEncoder raises it -- rather than "?".
;;
;; UTF-8 hands each block to string->utf8 and the bytes to bp. It was an R6RS
;; transcoded-port, whose codec goes a character at a time through the
;; transcoder's own buffer: a 500 KB (.write w s) to a FileWriter cost 2x what
;; spit's string->utf8 + put-bytevector did, so (pr v) to a writer lost to
;; (spit f (pr-str v)). A write longer than the port's buffer reaches the
;; procedure whole, so a big write is one encode, as spit's is. A Chez string
;; holds no surrogate (a lone unit is a jsurr, paired or replaced by sink-text
;; before it gets here), so every character has a UTF-8 form and nothing is
;; replaced.
(define (utf8-output-port bp)
  (parameterize ((custom-port-buffer-size 65536))
    (make-custom-textual-output-port "utf8-writer"
      (lambda (str start count)
        (when (fx>? count 0)
          (put-bytevector bp (string->utf8
                               (if (and (fx=? start 0) (fx=? count (string-length str)))
                                   str
                                   (substring str start (fx+ start count))))))
        count)
      #f #f
      (lambda () (close-port bp)))))
(define (charset-output-port bp name . report?)
  (io-check-encoding! name)
  (if (io-utf8? name)
      (utf8-output-port bp)
      (let ((enc name) (utf16? (string=? (charset-canonical-down name) "utf-16"))
            (encode (if (and (pair? report?) (car report?)) charset-encode-report charset-encode-bv)))
        (make-custom-textual-output-port "charset-writer"
          (lambda (str start count)
            (when (fx>? count 0)
              (put-bytevector bp (encode (substring str start (fx+ start count)) enc))
              (when utf16? (set! utf16? #f) (set! enc "UTF-16BE")))
            count)
          #f #f
          (lambda () (close-port bp))))))
;; A char-writer encoding into byte port BP in charset ENC. DOWN is the stream
;; object a flush and close also go to, or #f. OWN?: BP was opened for this
;; writer, so a charset the host cannot write closes it again; a stream the
;; caller handed in is left open, as the JVM's OutputStreamWriter leaves it.
(define (make-charset-writer bp enc down own? . cls)
  (make-reporting-charset-writer bp enc down own? #f (and (pair? cls) (car cls))))
;; …and one that encodes with REPORT? (charset-output-port).
(define (make-reporting-charset-writer bp enc down own? report? cls)
  (make-jstream "char-writer"
    (vector (if own?
                (guard (e (#t (close-port bp) (raise e))) (charset-output-port bp enc report?))
                (charset-output-port bp enc report?))
            down
            bp
            cls)
    (if down (stream-lock-over down) (new-stream-lock))))
;; Reading: a one-byte charset decodes as the bytes arrive, so a pipe still
;; streams. A multi-byte or stateful one decodes the whole input on the first
;; read, through decode-bytevector -- the decoder (String. bytes cs) and slurp
;; use -- because a block boundary can fall inside a character, and inside an
;; iconv shift state, and only the full input decodes the way the JVM's does.
;;
;; REPORT? decodes as a CharsetDecoder does by default: malformed input is
;; MalformedInputException at the read that reaches it, where the plain reader
;; answers U+FFFD.
(define (charset-input-port bp name id . report?)
  (io-check-encoding! name)
  (let ((cs (charset-canonical-down name))
        (report? (and (pair? report?) (car report?))))
    (cond
      ((string=? cs "utf-8") (open-java-utf8-input-port bp id report?))
      ;; a charset with no streaming reporter here: the whole input, decoded
      ;; through the reporting CharsetDecoder at the first read
      ((and report? (not (or (string=? cs "iso-8859-1") (string=? cs "us-ascii"))))
       (let ((text #f) (pos 0))
         (make-custom-textual-input-port id
           (lambda (str start count)
             (unless text
               (let ((bv (get-bytevector-all bp)))
                 (set! text (charset-decode-report (if (eof-object? bv) (make-bytevector 0) bv) name))))
             (let ((n (fxmin count (fx- (string-length text) pos))))
               (sa-string-copy-range! str start text pos (fx+ pos n))
               (set! pos (fx+ pos n))
               n))
           #f #f
           (lambda () (close-port bp)))))
      ((or (string=? cs "iso-8859-1") (string=? cs "us-ascii"))
       (let ((top (if (string=? cs "us-ascii") 127 255))
             (buf (make-bytevector 4096)))
         (port-probe!
          (make-custom-textual-input-port id
           (lambda (str start count)
             (let ((n (get-bytevector-some! bp buf 0 (fxmin count 4096))))
               (if (eof-object? n)
                   0
                   (do ((i 0 (fx+ i 1))) ((fx=? i n) n)
                     (let ((b (bytevector-u8-ref buf i)))
                       ;; past 127 is not ASCII: U+FFFD, as decode-bytevector
                       ;; answers, or malformed to a reporting decoder
                       (when (and report? (fx>? b top)) (charset-report-malformed 1))
                       (string-set! str (fx+ start i) (if (fx<=? b top) (integer->char b) #\xFFFD)))))))
           #f #f
           (lambda () (close-port bp)))
          'ready (lambda () (byte-port-ready? bp)))))
      (else
       ;; Decoded as the bytes arrive (make-java-decoder, natives-str.ss): a
       ;; read blocks only while nothing at all is decoded, so a reader over a
       ;; pipe or a socket answers as soon as a character is complete.
       (let* ((dec (or (make-java-decoder cs name) (unsupported-encoding-throw name)))
              (step (car dec))
              (finish (cdr dec))
              (buf (make-bytevector 4096))
              (lo 0) (hi 0) (src-eof? #f) (done? #f)
              (text "") (pos 0))
         ;; what is buffered, as text; #t when any came out
         (define (decode!)
           (let-values (((s next) (step buf lo hi src-eof?)))
             (set! lo next)
             (when src-eof? (set! done? #t) (finish))
             (set! text s)
             (set! pos 0)
             (fx>? (string-length s) 0)))
         (define (refill!)
           (when (fx>? lo 0)
             (bytevector-copy! buf lo buf 0 (fx- hi lo))
             (set! hi (fx- hi lo))
             (set! lo 0))
           (when (fx=? hi (bytevector-length buf))
             (let ((big (make-bytevector (fx* 2 hi))))
               (bytevector-copy! buf 0 big 0 hi)
               (set! buf big)))
           (let ((got (get-bytevector-some! bp buf hi (fx- (bytevector-length buf) hi))))
             (if (eof-object? got) (set! src-eof? #t) (set! hi (fx+ hi got)))))
         (port-probe!
          (make-custom-textual-input-port id
           (lambda (str start count)
             (let loop ()
               (cond
                 ((fx<? pos (string-length text))
                  (let ((n (fxmin count (fx- (string-length text) pos))))
                    (sa-string-copy-range! str start text pos (fx+ pos n))
                    (set! pos (fx+ pos n))
                    n))
                 (done? 0)
                 ((and (or (fx<? lo hi) src-eof?) (decode!)) (loop))
                 (done? 0)
                 (else (refill!) (loop)))))
           #f #f
           (lambda () (finish) (close-port bp)))
          'ready (lambda ()
            (or (fx<? pos (string-length text))
                (and src-eof? (not done?))
                (byte-port-ready? bp)))))))))
;; The byte port a stream's text is read from: jolt's own stream is its port; a
;; reify/proxy one is read through its own read method.
(define (stream-byte-port s)
  (if (in-stream? s) (in-stream-port s) (in-stream-source-port s)))
;; A charset argument to one of the constructors below: a name or a Charset.
(define (ctor-charset? x)          ; a nil one finds the constructor and is refused inside it
  (or (string? x) (jolt-nil? x) (and (jhost? x) (string=? (jhost-tag x) "charset"))))
(define (path-of x) (project-relative (file-path-of x)))
;; The bytes of a byte[] or Chez bytevector, where they are. An array whose elements are
;; boxed has them nowhere, and gives a copy.
(define (src-bytevector x)
  (cond ((bytevector? x) x)
        ((jolt-nil? x) (throw-null-array "buf"))
        ((and (jolt-array? x) (eq? (jolt-array-kind x) 'byte))
         (let ((v (jolt-array-vec x))) (if (bytevector? v) v (na-bytearray->bv x))))
        (else (throw-jvm (quote ClassCastException) "expected a byte array"))))

;; Every file-opening constructor here opens through this, so a failure arrives
;; as the JVM's java.io.FileNotFoundException rather than a raw Chez condition.
;; The guard and the classification live in io.ss, which loads first, because
;; slurp reaches a file WITHOUT passing through here (read-file-bytes-on-disk)
;; and the two have to answer alike; the note above open-path-guarded there says
;; what each reason means.
(define (open-file-guarded src thunk)
  (when (jolt-nil? src) (throw-jvm 'NullPointerException jolt-nil))
  (open-path-guarded (file-path-of src) (path-of src) thunk))
;; FileInputStream/FileOutputStream/RandomAccessFile.getChannel: one channel per
;; stream, built over the stream's own port (nio-file.ss), remembering the path
;; and append flag for hosts without a shared descriptor.
(define file-stream-info-tbl (make-weak-eq-hashtable))
(define file-stream-info-mu (make-mutex))
(define (file-stream-note! stream path append?)
  (jolt-with-mutex file-stream-info-mu
    (hashtable-set! file-stream-info-tbl stream (vector path append? #f #f)))
  stream)
(define (file-stream-cached-channel stream)
  (jolt-with-mutex file-stream-info-mu
    (let ((info (hashtable-ref file-stream-info-tbl stream #f)))
      (and info (vector-ref info 2)))))
(define (file-stream-channel stream port readable? writable?)
  (let ((info (jolt-with-mutex file-stream-info-mu
                 (hashtable-ref file-stream-info-tbl stream #f))))
    (or (and info (vector-ref info 2))
        (jolt-with-mutex file-stream-info-mu
          (let ((info (hashtable-ref file-stream-info-tbl stream #f)))
            (or (and info (vector-ref info 2))
                (let* ((path (if info (vector-ref info 0) ""))
                       (append? (and info (vector-ref info 1)))
                       (ch (if (port-closed? port)
                               (nio-file-channel-closed path)
                               (nio-file-channel-on-port port path readable? writable? append? (jstream-lock stream)))))
                  (when info (vector-set! info 2 ch))
                  ch)))))))

;; (io/reader path) and (io/reader (io/file path)): the file's own port, read on
;; demand.  open-file-guarded gives the same FileNotFoundException/`Is a directory`
;; reporting every other file-opening ctor here gives, so a missing path still
;; fails at io/reader time and with the same message it always did.
(define (jio-file-char-reader path . given)   ; GIVEN: the caller's spelling, for the message
  (io-note-file-read! path)
  (open-path-guarded (if (pair? given) (car given) path) path
    (lambda (p)
      (make-char-reader (open-java-utf8-input-port
                          (open-file-input-port p (file-options) (buffer-mode block))
                          p)))))

;; FilterInputStream/FilterOutputStream are the JDK's delegating stream bases:
;; a proxy or subclass over one forwards every method it does not override to
;; the stream it wraps. jolt's proxy model extends by delegation (proxy.ss), so
;; constructing the base as the wrapped stream itself gives that inheritance,
;; and proxy-super reaches the wrapped stream's implementation too. The JDK
;; constructors are protected, but proxy construction is how they are reached.
;; FilterReader and FilterWriter are the same, and refuse nil.
(define (reg-filter-ctor! name takes-nil?)
  (let ((fqn (string-append "java.io." name)))
    (reg-ctor! (list name fqn)
      (lambda args
        (unless (= (length args) 1)
          (throw-jvm 'IllegalArgumentException (string-append "No matching ctor found for class " fqn)))
        (when (and (not takes-nil?) (jolt-nil? (car args))) (throw-jvm 'NullPointerException jolt-nil))
        (car args)))))
(reg-filter-ctor! "FilterInputStream" #t)
(reg-filter-ctor! "FilterOutputStream" #t)
(reg-filter-ctor! "FilterReader" #f)
(reg-filter-ctor! "FilterWriter" #f)
;; --- java.io.FileDescriptor --------------------------------------------------
;; state: #(fd-or-port): -1 for an invalid descriptor, 0/1/2 for in/out/err, or
;; the Chez port of a FileInputStream / FileOutputStream / RandomAccessFile.
(define (make-file-descriptor target) (make-jhost "file-descriptor" (vector target)))
(define (file-descriptor? x) (and (jhost? x) (string=? (jhost-tag x) "file-descriptor")))
(define (fd-native-int fd)
  (let ((t (vector-ref (jhost-state fd) 0)))
    (cond ((fixnum? t) t)
          ((and (port? t) (not (port-closed? t)))
           (or (guard (_ (#t -1)) (port-file-descriptor t)) -1))
          (else -1))))
(define (fd-valid? fd)
  (let ((t (vector-ref (jhost-state fd) 0)))
    (cond ((fixnum? t) (fx>=? t 0))
          ((port? t) (not (port-closed? t)))
          (else #f))))
(reg-ctor! '("FileDescriptor" "java.io.FileDescriptor")
  (lambda () (make-file-descriptor -1)))
(let ((fd-in (make-file-descriptor 0))
      (fd-out (make-file-descriptor 1))
      (fd-err (make-file-descriptor 2)))
  (let ((statics (list (cons "in" fd-in) (cons "out" fd-out) (cons "err" fd-err))))
    (register-class-statics! "FileDescriptor" statics)
    (register-class-statics! "java.io.FileDescriptor" statics)))
(register-host-methods! "file-descriptor"
  (list
   (cons "valid" fd-valid?)
   (cons "sync"
         (lambda (self)
           (let ((t (vector-ref (jhost-state self) 0)))
             (when (and (output-port? t) (not (port-closed? t))) (flush-output-port t))
             (let ((n (fd-native-int self)))
               (when (or (< n 0) (not c-fsync) (< (c-fsync n) 0))
                 (throw-jvm 'java.io.SyncFailedException "sync failed"))))
           jolt-nil))
   (cons "toString" host-object-tostring)))
(define (file-stream-fd stream port)
  (let ((info (jolt-with-mutex file-stream-info-mu
                (hashtable-ref file-stream-info-tbl stream #f))))
    (if (and info (fx>? (vector-length info) 3) (vector-ref info 3))
        (vector-ref info 3)
        (let ((fd (make-file-descriptor port)))
          (jolt-with-mutex file-stream-info-mu
            (let ((cur (hashtable-ref file-stream-info-tbl stream #f)))
              (when (and cur (fx>? (vector-length cur) 3))
                (unless (vector-ref cur 3) (vector-set! cur 3 fd))
                (set! fd (vector-ref cur 3)))))
          fd))))

(define (file-stream-note-fd! stream fd)
  (jolt-with-mutex file-stream-info-mu
    (hashtable-set! file-stream-info-tbl stream (vector "" #f #f fd)))
  stream)
(define (refusing-source msg)
  (parameterize ((custom-port-buffer-size 1))
    (make-custom-binary-input-port "closed" (lambda (bv start count) (io-throw msg)) #f #f #f)))
(define (refusing-unbuffered-sink msg)
  (parameterize ((custom-port-buffer-size 1))
    (make-custom-binary-output-port "closed" (lambda (bv start count) (io-throw msg)) #f #f #f)))

(reg-ctor! '("FileInputStream" "java.io.FileInputStream")
  (lambda (src . _)
    (cond
      ((file-descriptor? src)
       (let* ((t (vector-ref (jhost-state src) 0))
              (port (cond ((and (input-port? t) (not (port-closed? t))) t)
                          ((eqv? t 0) (jolt-stdin-binary-port))
                          (else (refusing-source "Stream Closed")))))
         (file-stream-note-fd!
           (stream-classed! (make-in-stream port) "java.io.FileInputStream")
           src)))
      (else
       (open-file-guarded src
         (lambda (p)
           (let ((s (stream-classed! (make-in-stream (open-file-input-port p (file-options) (buffer-mode block)))
                                     "java.io.FileInputStream")))
             (file-stream-note! s p #f))))))))
(reg-ctor! '("FileOutputStream" "java.io.FileOutputStream")
  (lambda (src . rest)
    (cond
      ((file-descriptor? src)
       (let* ((t (vector-ref (jhost-state src) 0))
              (port (cond ((and (output-port? t) (not (port-closed? t))) t)
                          ((eqv? t 1) (standard-output-port (buffer-mode none)))
                          ((eqv? t 2) (standard-error-port (buffer-mode none)))
                          (else (refusing-unbuffered-sink "Stream Closed")))))
         (file-stream-note-fd!
           (stream-classed! (make-out-stream port) "java.io.FileOutputStream")
           src)))
      (else
       (let ((append? (and (pair? rest) (jolt-truthy? (car rest)))))
         (open-file-guarded src
           (lambda (p)
             (let ((s (stream-classed!
                        ;; unbuffered, as the JVM's is: each write is a write(2)
                        (make-out-stream (open-file-output-port p
                                           (if append? (file-options no-fail no-truncate append) (file-options no-fail))
                                           (buffer-mode none)))
                        "java.io.FileOutputStream")))
               (file-stream-note! s p append?)))))))))
;; getChannel / getFD on the three java.io types that have them on the JVM. The stream
;; classes share tags with many other streams, so a different class gets the
;; ordinary missing-member error.
(register-host-methods! "in-stream"
  (list (cons "getChannel"
              (lambda (self)
                (if (equal? (stream-class self) "java.io.FileInputStream")
                    (file-stream-channel self (in-stream-port self) #t #f)
                    (dispatch-miss self "getChannel" '()))))
        (cons "getFD"
              (lambda (self)
                (if (equal? (stream-class self) "java.io.FileInputStream")
                    (file-stream-fd self (in-stream-port self))
                    (dispatch-miss self "getFD" '()))))))
(register-host-methods! "out-stream"
  (list (cons "getChannel"
              (lambda (self)
                (if (equal? (stream-class self) "java.io.FileOutputStream")
                    (file-stream-channel self (out-stream-port self) #f #t)
                    (dispatch-miss self "getChannel" '()))))
        (cons "getFD"
              (lambda (self)
                (if (equal? (stream-class self) "java.io.FileOutputStream")
                    (file-stream-fd self (out-stream-port self))
                    (dispatch-miss self "getFD" '()))))))
;; (buf) | (buf off len): JDK 21 sets pos = off, count = min((int)(off + len), n),
;; mark = off without throwing in the constructor. In-range streams use a direct
;; Chez bytevector port; out-of-range ones (off < 0, off > n, or count < off) keep
;; exact JDK pos/count/mark in bais-oob-slot.
(define make-byte-array-in-stream
  (case-lambda
    ((bytes) (let ((bv (src-bytevector bytes))) (byte-array-in-stream bv 0 (bytevector-length bv))))
    ((bytes off len)
     (let* ((bv (src-bytevector bytes)) (n (bytevector-length bv))
            (off (jolt-box-int off)) (len (jolt-box-int len))
            (end (min (bais-s32 (+ off len)) n)))
       (if (and (>= off 0) (<= off end) (<= end n))
           (byte-array-in-stream bv off end)
           (let ((s (byte-array-in-stream bv 0 0))
                 (v (make-vector (fx+ bais-oob-slot 1) #f)))
             (let ((st (jhost-state s)))
               (do ((i 0 (fx+ i 1))) ((fx=? i (vector-length st))) (vector-set! v i (vector-ref st i))))
             (vector-set! v bais-oob-slot (vector bv off end off))
             (jhost-state-set! s v)
             s))))))
(define (byte-array-in-stream bv from end)
  (let ((s (make-in-stream-markable (open-byte-array-port bv from end))))
    (vector-set! (jhost-state s) 2 from)      ; reset goes back to the first byte
    (stream-classed! s "java.io.ByteArrayInputStream")))
(reg-ctor! '("ByteArrayInputStream" "java.io.ByteArrayInputStream") make-byte-array-in-stream)
;; --- java.io.DataInput / DataOutput --------------------------------------------
;; DataInputStream, DataOutputStream and RandomAccessFile share one set of
;; members, written once over two small functions: how to reach a binary input
;; port, and how to put bytes out. Everything is big-endian, as the JDK's is.
;;
;; A short read is the JDK's EOFException with no message. The bytes it did get
;; are consumed, as they are on the JVM, which reads them one at a time.
(define (data-eof!) (throw-jvm 'EOFException jolt-nil))
;; the JDK's Objects.checkFromIndexSize on a byte[]
(define (data-array-check! arr off len)
  (when (jolt-nil? arr) (raf-null-array!))
  (check-from-index-size off len (ja-len arr) #f))
;; exactly N bytes from PORT as a bytevector, or EOFException
;; The three operations the readers are built on, as a vector #(read1 fill
;; after-cr) of procedures over SELF:
;;   read1     one byte 0..255, or -1 at the end (InputStream.read())
;;   fill      (self array off len) reads up to LEN bytes into a byte array and
;;             answers the count, or -1 at the end (read(byte[],int,int))
;;   after-cr  consumes the \n that follows a \r, if one does
;; A DataInputStream over a stream it reads through dispatch calls the wrapped
;; stream's own read() and read(byte[],int,int) exactly where the JDK does:
;; read() for readByte, readUnsignedByte, readBoolean and readLine, and
;; read(byte[],int,int) for every multi-byte value, repeated until the value is
;; complete. A fill that answers 0 is not the end.
(define (data-fill-fully! fill self arr off len)
  (let loop ((got 0))
    (when (fx<? got len)
      (let ((c (fill self arr (fx+ off got) (fx- len got))))
        (when (< c 0) (data-eof!))
        (loop (fx+ got c))))))
(define (data-take fill self n)
  (let ((arr (na-bv->bytearray (make-bytevector n))))
    (data-fill-fully! fill self arr 0 n)
    (na-bytearray->bv arr)))
(define (data-read-fully! fill self buf off len)
  (data-array-check! buf off len)
  (data-fill-fully! fill self buf off len))
;; Over a binary input port: RandomAccessFile's, or a DataInputStream's shared
;; with the jolt stream it wraps.
(define (data-ops-port port-of)
  (vector
   (lambda (self) (let ((b (get-u8 (port-of self)))) (if (eof-object? b) -1 b)))
   (lambda (self arr off len)
     (let* ((tmp (make-bytevector len))
            (n (get-bytevector-n! (port-of self) tmp 0 len)))
       (if (or (eof-object? n) (eqv? n 0))
           -1
           (begin (ja-bv->bytes! tmp 0 arr off n) n))))
   (lambda (self)
     (let ((p (port-of self)))
       (when (eqv? (lookahead-u8 p) 10) (get-u8 p))))))

;; The UTF-16 code units of S. A jolt string holds code points, so an astral one
;; is the surrogate pair the JVM's string holds, and writeBytes, writeChars and
;; writeUTF all see the two units.
(define (data-string-units s)
  (let loop ((i (fx- (string-length s) 1)) (acc '()))
    (if (fx<? i 0)
        acc
        (let ((cp (char->integer (string-ref s i))))
          (loop (fx- i 1)
                (if (fx<? cp #x10000)
                    (cons cp acc)
                    (let ((v (fx- cp #x10000)))
                      (cons (fx+ #xD800 (fxsrl v 10))
                            (cons (fx+ #xDC00 (fxand v #x3FF)) acc)))))))))
;; PARAM is the JDK method's parameter, which its helpful NPE names:
;; writeUTF's is str, writeBytes' and writeChars' s.
(define (data-need-string x param)
  (when (jolt-nil? x)
    (throw-jvm 'NullPointerException
               (string-append "Cannot invoke \"String.length()\" because \"" param "\" is null")))
  (jolt-str-piece x))

;; writeUTF: modified UTF-8, a two-byte length and then the bytes. U+0000 is C0 80
;; and an astral character is two three-byte surrogate units.
(define (data-encode-utf s)
  (let* ((units (data-string-units s))
         (len (let loop ((us units) (n 0))
                (if (null? us)
                    n
                    (loop (cdr us)
                          (+ n (let ((u (car us)))
                                 (cond ((and (fx>=? u 1) (fx<=? u #x7F)) 1)
                                       ((fx>? u #x7FF) 3)
                                       (else 2)))))))))
    (when (> len 65535)
      ;; the JDK names the first and last 8 UTF-16 units of the string
      (let ((n (length units)))
        (throw-jvm 'UTFDataFormatException
                   (string-append "encoded string ("
                                  (data-units->string (list-head units (min 8 n)))
                                  "..."
                                  (data-units->string (list-tail units (max 0 (- n 8))))
                                  ") too long: " (number->string len) " bytes"))))
    (let ((out (make-bytevector (+ 2 len))) (at 2))
      (bytevector-u8-set! out 0 (fxsrl len 8))
      (bytevector-u8-set! out 1 (fxand len #xFF))
      (for-each
       (lambda (u)
         (define (put! b) (bytevector-u8-set! out at b) (set! at (fx+ at 1)))
         (cond ((and (fx>=? u 1) (fx<=? u #x7F)) (put! u))
               ((fx>? u #x7FF)
                (put! (fxior #xE0 (fxand (fxsrl u 12) #x0F)))
                (put! (fxior #x80 (fxand (fxsrl u 6) #x3F)))
                (put! (fxior #x80 (fxand u #x3F))))
               (else
                (put! (fxior #xC0 (fxand (fxsrl u 6) #x1F)))
                (put! (fxior #x80 (fxand u #x3F))))))
       units)
      out)))

;; readUTF: DataInputStream.readUTF's decoder, with its messages. The units it
;; produces are paired into code points, and a half with no partner becomes
;; U+FFFD because a jolt string cannot hold one.
(define (data-utf-malformed! at)
  (throw-jvm 'UTFDataFormatException
             (string-append "malformed input around byte " (number->string at))))
(define (data-decode-utf bv)
  (let ((n (bytevector-length bv)))
    (define (cont? b) (fx=? (fxand b #xC0) #x80))
    (let loop ((count 0) (units '()))
      (if (fx>=? count n)
          (data-units->string (reverse units))
          (let* ((c (bytevector-u8-ref bv count)) (hi (fxsrl c 4)))
            (cond
              ((fx<=? hi 7) (loop (fx+ count 1) (cons c units)))
              ((or (fx=? hi 12) (fx=? hi 13))
               (let ((count (fx+ count 2)))
                 (when (fx>? count n)
                   (throw-jvm 'UTFDataFormatException "malformed input: partial character at end"))
                 (let ((c2 (bytevector-u8-ref bv (fx- count 1))))
                   (unless (cont? c2) (data-utf-malformed! count))
                   (loop count (cons (fxior (fxsll (fxand c #x1F) 6) (fxand c2 #x3F)) units)))))
              ((fx=? hi 14)
               (let ((count (fx+ count 3)))
                 (when (fx>? count n)
                   (throw-jvm 'UTFDataFormatException "malformed input: partial character at end"))
                 (let ((c2 (bytevector-u8-ref bv (fx- count 2)))
                       (c3 (bytevector-u8-ref bv (fx- count 1))))
                   (unless (and (cont? c2) (cont? c3)) (data-utf-malformed! (fx- count 1)))
                   (loop count (cons (fxior (fxsll (fxand c #x0F) 12)
                                            (fxsll (fxand c2 #x3F) 6)
                                            (fxand c3 #x3F))
                                     units)))))
              (else (data-utf-malformed! count))))))))
(define (data-units->string units)
  (let loop ((us units) (acc '()))
    (cond
      ((null? us) (list->string (reverse acc)))
      ((and (fx>=? (car us) #xD800) (fx<=? (car us) #xDBFF)
            (pair? (cdr us)) (fx>=? (cadr us) #xDC00) (fx<=? (cadr us) #xDFFF))
       (loop (cddr us)
             (cons (integer->char (fx+ #x10000
                                       (fxsll (fx- (car us) #xD800) 10)
                                       (fx- (cadr us) #xDC00)))
                   acc)))
      ((and (fx>=? (car us) #xD800) (fx<=? (car us) #xDFFF))
       (loop (cdr us) (cons #\xFFFD acc)))
      (else (loop (cdr us) (cons (integer->char (car us)) acc))))))

;; readLine: bytes taken as Latin-1, ended by \n, \r or \r\n; nil at the end of
;; the input when nothing was read.
;; Reads through OPS (see above).
(define (data-read-line ops self)
  (let ((read1 (vector-ref ops 0)) (after-cr (vector-ref ops 2)))
    (let loop ((acc '()) (any? #f))
      (let ((b (read1 self)))
        (cond ((< b 0) (if any? (list->string (reverse acc)) jolt-nil))
              ((fx=? b 10) (list->string (reverse acc)))
              ((fx=? b 13) (after-cr self) (list->string (reverse acc)))
              (else (loop (cons (integer->char b) acc) #t)))))))

;; The DataInput members. OPS-OF answers the operations above for SELF. OK? says
;; whether SELF really is a DataInput: the byte-stream tags serve every stream,
;; so a plain InputStream answers a missing method as it always did.
(define (data-input-members ops-of ok?)
  (define (mk name read)
    (cons name
          (case-lambda
            ((self) (if (ok? self)
                        (read self (ops-of self))
                        (dispatch-miss self name '()))))))
  (define (fill-of ops) (vector-ref ops 1))
  (define (bytes self ops n) (data-take (fill-of ops) self n))
  (define (sint n)
    (lambda (self ops) (->num (bytevector-sint-ref (bytes self ops n) 0 (endianness big) n))))
  (define (uint n)
    (lambda (self ops) (->num (bytevector-uint-ref (bytes self ops n) 0 (endianness big) n))))
  (define (byte1 self ops)
    (let ((b ((vector-ref ops 0) self)))
      (when (< b 0) (data-eof!))
      b))
  (list
   (mk "readBoolean" (lambda (self ops) (not (fx=? 0 (byte1 self ops)))))
   (mk "readByte" (lambda (self ops) (->num (let ((b (byte1 self ops))) (if (fx>? b 127) (fx- b 256) b)))))
   (mk "readUnsignedByte" (lambda (self ops) (->num (byte1 self ops))))
   (mk "readShort" (sint 2))
   (mk "readUnsignedShort" (uint 2))
   (mk "readChar" (lambda (self ops)
                    (jolt-code-point->char
                     (bytevector-uint-ref (bytes self ops 2) 0 (endianness big) 2))))
   (mk "readInt" (sint 4))
   (mk "readLong" (sint 8))
   (mk "readFloat" (lambda (self ops)
                     (jolt-int-bits->float
                      (bytevector-sint-ref (bytes self ops 4) 0 (endianness big) 4))))
   (mk "readDouble" (lambda (self ops)
                      (jolt-long-bits->double
                       (bytevector-sint-ref (bytes self ops 8) 0 (endianness big) 8))))
   (mk "readLine" (lambda (self ops) (data-read-line ops self)))
   (mk "readUTF" (lambda (self ops)
                   (let ((len (bytevector-uint-ref (bytes self ops 2) 0 (endianness big) 2)))
                     (data-decode-utf (bytes self ops len)))))
   (cons "readFully"
         (case-lambda
           ((self buf)
            (if (ok? self)
                (begin (when (jolt-nil? buf) (raf-null-array!))
                       (data-read-fully! (fill-of (ops-of self)) self buf 0 (ja-len buf))
                       jolt-nil)
                (dispatch-miss self "readFully" (list buf))))
           ((self buf off len)
            (if (ok? self)
                (begin (data-read-fully! (fill-of (ops-of self)) self buf
                                         (jnum->exact off) (jnum->exact len))
                       jolt-nil)
                (dispatch-miss self "readFully" (list buf off len))))))))

;; The DataOutput members. EMIT! (self bytevector) writes bytes the way the JDK's
;; write(byte[],0,n) does and EMIT1! (self int) the way write(int) does: the JDK
;; writes a boolean, a byte and each byte of writeBytes with write(int), and the
;; rest as one write(byte[],0,n) per value (per char for writeChars). A write that
;; fails must leave nothing behind, so neither one buffers.
(define (data-output-members emit! emit1! ok?)
  (define (mk name body)
    (cons name
          (case-lambda
            ((self x) (if (ok? self)
                          (begin (body self x) jolt-nil)
                          (dispatch-miss self name (list x)))))))
  (define (int-arg x)
    (if (or (char? x) (jsurr? x)) (char-or-unit->integer x) (jnum->exact x)))
  (define (uint-bytes n width)
    (let ((bv (make-bytevector width)))
      (bytevector-uint-set! bv 0 (bitwise-and n (- (expt 2 (* 8 width)) 1)) (endianness big) width)
      bv))
  (define (fixed width conv)
    (lambda (self x) (emit! self (uint-bytes (conv x) width))))
  (list
   (mk "writeBoolean" (lambda (self x) (emit1! self (if (jolt-truthy? x) 1 0))))
   (mk "writeByte" (lambda (self x) (emit1! self (int-arg x))))
   (mk "writeShort" (fixed 2 int-arg))
   (mk "writeChar" (fixed 2 int-arg))
   (mk "writeInt" (fixed 4 int-arg))
   (mk "writeLong" (fixed 8 int-arg))
   (mk "writeFloat" (fixed 4 jolt-float->int-bits))
   (mk "writeDouble" (fixed 8 jolt-double->long-bits))
   (mk "writeBytes"
       (lambda (self x)
         (for-each (lambda (u)
                     (let ((b (fxand u #xFF)))
                       (emit1! self (if (fx>? b 127) (fx- b 256) b))))
                   (data-string-units (data-need-string x "s")))))
   (mk "writeChars"
       (lambda (self x)
         (for-each (lambda (u) (emit! self (uint-bytes u 2)))
                   (data-string-units (data-need-string x "s")))))
   (mk "writeUTF" (lambda (self x) (emit! self (data-encode-utf (data-need-string x "str")))))))

;; DataInputStream. A jolt stream over a plain port is shared, which reads the
;; same bytes without a dispatch per byte. Any other stream (a proxy, a reify, a
;; replay or piped stream) is held in state slot 7 and called through its own
;; read, as FilterInputStream does, with no buffer between: it never sees a read
;; for bytes the caller has not asked for. Slot 8 holds the one byte readLine may
;; have to give back after a \r, which the JDK keeps in a PushbackInputStream it
;; swaps in. read, skip, available and close go to the wrapped stream (after that
;; byte), where the port is only what readAllBytes, transferTo and a reader over
;; the stream use.
(define (in-stream-data-inner x)
  (let ((st (and (jhost? x) (jhost-state x))))
    (and (vector? st) (fx>? (vector-length st) 7) (vector-ref st 7))))
(define (data-in-stream? x)
  (and (in-stream? x)
       (let ((c (stream-class x))) (and c (string=? c "java.io.DataInputStream")))))
;; The stream a dispatched DataInputStream reads, or the JDK's NPE for a null
;; one, which names the InputStream method it was about to call on this.in.
(define (dis-inner self sig)
  (let ((inner (in-stream-data-inner self)))
    (if (jolt-nil? inner)
        (throw-jvm 'NullPointerException
                   (string-append "Cannot invoke \"java.io.InputStream." sig
                                  "\" because \"this.in\" is null"))
        inner)))
(define (dis-pending self) (vector-ref (jhost-state self) 8))
(define (dis-pending-set! self b) (vector-set! (jhost-state self) 8 b))
;; read(): a byte 0..255, or -1
(define (dis-d-read1 self)
  (let ((p (dis-pending self)))
    (if p
        (begin (dis-pending-set! self #f) p)
        (jnum->exact (record-method-dispatch (dis-inner self "read()") "read" jolt-nil)))))
;; read(byte[],off,len): the count, or -1
(define (dis-d-fill self arr off len)
  (let ((p (dis-pending self)))
    (define (call arr off len)
      (jnum->exact (record-method-dispatch (dis-inner self "read(byte[], int, int)") "read"
                     (list->cseq (list arr (->num off) (->num len))))))
    (if (and p (fx>? len 0))
        (begin
          (dis-pending-set! self #f)
          (let ((one (make-bytevector 1)))
            (bytevector-u8-set! one 0 p)
            (ja-bv->bytes! one 0 arr off 1))
          (if (fx>? len 1)
              (let ((n (call arr (fx+ off 1) (fx- len 1))))
                (if (< n 0) 1 (fx+ n 1)))
              1))
        (call arr off len))))
(define (dis-d-available self)
  (+ (if (dis-pending self) 1 0)
     (jnum->exact (record-method-dispatch (dis-inner self "available()") "available" jolt-nil))))
(define (dis-d-skip self n)
  (let ((inner (dis-inner self "skip(long)")))
    (if (<= n 0)
        0
        (let* ((p (dis-pending self))
               (from-pending (if p (begin (dis-pending-set! self #f) 1) 0))
               (n (- n from-pending)))
          (+ from-pending
             (if (> n 0)
                 (jnum->exact (record-method-dispatch inner "skip" (list->cseq (list (->num n)))))
                 0))))))
(define data-dis-dispatch-ops
  (vector
   dis-d-read1
   dis-d-fill
   (lambda (self)
     (let ((c2 (dis-d-read1 self)))
       (when (and (fx<>? c2 10) (fx<>? c2 -1)) (dis-pending-set! self c2))))))
(define (fx<>? a b) (not (fx=? a b)))
(define data-dis-port-ops (data-ops-port in-stream-live-port))
(define (data-dis-ops self)
  (if (in-stream-data-inner self) data-dis-dispatch-ops data-dis-port-ops))

(define (make-data-in-stream inner)
  (when (reader-jhost? inner)
    (throw-jvm (quote IllegalArgumentException)
               "DataInputStream wraps an InputStream, not a Reader (it is already decoded)"))
  (stream-classed!
    (if (and (in-stream? inner)
             (not (in-stream-replay inner))
             (not (piped-pipe inner))
             (not (in-stream-sequence inner))
             (not (bais-oob inner)))
        (let ((st (jhost-state inner)))
          (make-in-stream-over inner (vector-ref st 0) (vector-ref st 1) (vector-ref st 2)))
        (let* ((self #f) (again? #f)
               (port (port-probe! (make-custom-binary-input-port
                       "data-source"
                       (lambda (bv start count)
                         (let* ((arr (make-jolt-array (make-bytevector count 0) 'byte))
                                (n (dis-d-fill self arr 0 count)))
                           (set! again? (and (<= n 0) (read-gave-none? inner n)))
                           (if (<= n 0)
                               0
                               (begin (ja-bytes->bv! arr 0 bv start n) n))))
                       #f #f
                       (lambda () #f))
                       'again (lambda () again?))))
          (set! self (make-jstream "in-stream" (vector port #f 0 #f #f #f #f inner #f) (stream-lock-over inner)))
          self))
    "java.io.DataInputStream"))
(reg-ctor! '("DataInputStream" "java.io.DataInputStream") make-data-in-stream)
(register-class-statics! "java.io.DataInputStream"
  (list (cons "readUTF" (lambda (in) (record-method-dispatch in "readUTF" jolt-nil)))))
(register-host-methods! "in-stream"
  (append
   (data-input-members data-dis-ops data-in-stream?)
   (list
    ;; DataInputStream.skipBytes asks the wrapped stream's skip until it answers 0
    (cons "skipBytes"
          (lambda (self n)
            (if (data-in-stream? self)
                (let ((n (jnum->exact n)))
                  (let loop ((total 0))
                    (if (>= total n)
                        (->num total)
                        (let ((cur (jnum->exact
                                     (record-method-dispatch self "skip"
                                       (list->cseq (list (->num (- n total))))))))
                          (if (> cur 0) (loop (+ total cur)) (->num total))))))
                (dispatch-miss self "skipBytes" (list n))))))))
;; The InputStream methods a DataInputStream over a dispatched stream hands on.
(define (wrap-host-method! tag name wrap)
  (let ((old (host-method-behind tag name)))
    (register-host-methods! tag (list (cons name (wrap old))))))
(wrap-host-method! "in-stream" "read"
  (lambda (old)
    (case-lambda
      ((self) (if (in-stream-data-inner self) (->num (dis-d-read1 self)) (old self)))
      ((self buf)
       (if (in-stream-data-inner self)
           (begin
             (when (jolt-nil? buf) (raf-null-array!))
             (->num (dis-d-fill self buf 0 (ja-len buf))))
           (old self buf)))
      ((self buf off len)
       (if (in-stream-data-inner self)
           (->num (dis-d-fill self buf (jnum->exact off) (jnum->exact len)))
           (old self buf off len))))))
(wrap-host-method! "in-stream" "skip"
  (lambda (old)
    (lambda (self n)
      (if (in-stream-data-inner self)
          (->num (dis-d-skip self (jnum->exact n)))
          (old self n)))))
(wrap-host-method! "in-stream" "available"
  (lambda (old)
    (lambda (self)
      (if (in-stream-data-inner self)
          (->num (dis-d-available self))
          (old self)))))
(wrap-host-method! "in-stream" "close"
  (lambda (old)
    (lambda (self)
      (if (in-stream-data-inner self)
          (begin (record-method-dispatch (dis-inner self "close()") "close" jolt-nil) jolt-nil)
          (old self)))))
;; FilterInputStream hands mark, reset and markSupported to this.in too; over a
;; null one each is the JDK's NPE
(define (dis-null-in-check! self sig)
  (when (and (data-in-stream? self) (jolt-nil? (in-stream-data-inner self)))
    (dis-inner self sig)))
(wrap-host-method! "in-stream" "mark"
  (lambda (old)
    (lambda (self . args) (dis-null-in-check! self "mark(int)") (apply old self args))))
(wrap-host-method! "in-stream" "reset"
  (lambda (old) (lambda (self) (dis-null-in-check! self "reset()") (old self))))
(wrap-host-method! "in-stream" "markSupported"
  (lambda (old) (lambda (self) (dis-null-in-check! self "markSupported()") (old self))))

;; DataOutputStream. Unbuffered, as the JDK's is: each write goes straight on to
;; the wrapped stream through its own write, with the call the JDK makes, and is
;; counted once that call has returned, so a write that fails leaves neither
;; bytes nor count behind. State slot 6 is the count size() answers, slot 5 the
;; wrapped stream flush and close go on to, and slot 7 whether close has run. It
;; has no port of its own, so slot 0 holds one that takes nothing.
(define no-out-port
  (let ((p (make-custom-binary-output-port "none" (lambda (bv start n) n) #f #f #f)))
    (close-port p)
    p))
(define (out-stream-data-count self)
  (let ((st (jhost-state self)))
    (and (fx>? (vector-length st) 6) (vector-ref st 6))))
(define (data-out-stream? x)
  (and (out-stream? x) (out-stream-data-count x) #t))
(define (data-out-count! self n)
  (let ((c (out-stream-data-count self)))
    (set-box! c (min 2147483647 (+ (unbox c) n)))))
(define (data-out-inner self sig)
  (let ((inner (out-stream-filter-inner self)))
    (if (jolt-nil? inner)
        (throw-jvm 'NullPointerException
                   (string-append "Cannot invoke \"java.io.OutputStream." sig
                                  "\" because \"this.out\" is null"))
        inner)))
(define (data-out-call! self args)
  (record-method-dispatch
    (data-out-inner self (if (null? (cdr args)) "write(int)" "write(byte[], int, int)"))
    "write" (list->cseq args)))
(define (data-out-emit! self bv)
  (data-out-call! self (list (na-bv->bytearray bv) (->num 0) (->num (bytevector-length bv))))
  (data-out-count! self (bytevector-length bv)))
(define (data-out-emit1! self b)
  (data-out-call! self (list (->num b)))
  (data-out-count! self 1))
;; write(int) | write(byte[]) | write(byte[],off,len), as FilterOutputStream and
;; DataOutputStream route them
(define (data-out-write! self x rest)
  (out-write-args-check! self x rest)
  (cond
    ((number? x) (data-out-emit1! self x))
    ;; the wrapped stream refuses a nil array, or a range outside one
    ((pair? rest)
     (data-out-call! self (list x (car rest) (cadr rest)))
     (data-out-count! self (jnum->exact (cadr rest))))
    ((jolt-nil? x) (raf-null-array!))
    (else
     (let ((len (ja-len x)))
       (data-out-call! self (list x (->num 0) (->num len)))
       (data-out-count! self len))))
  jolt-nil)
(define (data-out-flush! self)
  (record-method-dispatch (data-out-inner self "flush()") "flush" jolt-nil)
  jolt-nil)
(define (data-out-close! self)
  (filter-out-close! self
    (lambda () (data-out-flush! self))
    (lambda () (record-method-dispatch (data-out-inner self "close()") "close" jolt-nil))))
(define (make-data-out-stream inner)
  (when (writer-jhost? inner)
    (throw-jvm (quote IllegalArgumentException)
               "DataOutputStream wraps an OutputStream, not a Writer (it takes characters)"))
  (stream-classed!
    (make-jstream "out-stream"
                  (vector no-out-port #f #f #f #f inner (box 0) 'open)
                  (stream-lock-over inner))
    "java.io.DataOutputStream"))
(reg-ctor! '("DataOutputStream" "java.io.DataOutputStream") make-data-out-stream)
(register-host-methods! "out-stream"
  (data-output-members data-out-emit! data-out-emit1! data-out-stream?))
;; writeBytes is DataOutputStream's writeBytes(String) on a data stream and
;; ByteArrayOutputStream's writeBytes(byte[]) -- write(b, 0, b.length) -- on that
;; one, where a nil array is the JDK's NullPointerException. No other stream has it.
(wrap-host-method! "out-stream" "writeBytes"
  (lambda (old)
    (lambda (self x)
      (cond ((data-out-stream? self) (old self x))
            ((not (vector-ref (jhost-state self) 1)) (dispatch-miss self "writeBytes" (list x)))
            ((jolt-nil? x) (throw-null-array "b"))
            (else (record-method-dispatch self "write" (list->cseq (list x))) jolt-nil)))))
(wrap-host-method! "out-stream" "write"
  (lambda (old)
    (case-lambda
      ((self x) (if (data-out-stream? self) (data-out-write! self x '()) (old self x)))
      ((self x off len)
       (if (data-out-stream? self) (data-out-write! self x (list off len)) (old self x off len))))))
(wrap-host-method! "out-stream" "close"
  (lambda (old)
    (lambda (self)
      (if (data-out-stream? self)
          (data-out-close! self)
          (old self)))))
(wrap-host-method! "out-stream" "flush"
  (lambda (old)
    (lambda (self)
      (if (data-out-stream? self) (data-out-flush! self) (old self)))))

;; Closing a file stream closes its cached channel too, releasing the channel's
;; locks and closing the shared port; a stream with no channel yet keeps its
;; ordinary close.
(define (file-stream-close-via-channel! self old port)
  (let ((ch (file-stream-cached-channel self)))
    (if ch
        (begin
          (when (and (output-port? port) (not (port-closed? port)))
            (flush-output-port port))
          (record-method-dispatch ch "close" jolt-nil)
          jolt-nil)
        (old self))))
(wrap-host-method! "in-stream" "close"
  (lambda (old)
    (lambda (self)
      (file-stream-close-via-channel! self old (in-stream-port self)))))
(wrap-host-method! "out-stream" "close"
  (lambda (old)
    (lambda (self)
      (file-stream-close-via-channel! self old (out-stream-port self)))))

;; --- java.io.RandomAccessFile -------------------------------------------------
;; state #(port writable?). One Chez file port serves both directions: "r" opens
;; an input port, "rw" (and "rws"/"rwd", which differ only in how eagerly the JDK
;; syncs) an input/output port that creates a missing file and keeps an existing
;; one's contents. The port is unbuffered because the JDK's every read and write
;; is a system call: a second handle on the file, or another process, sees a
;; write the moment it returns, and a read sees what is on disk now.
;;
;; Messages are the JDK 25 ones, taken from a Java probe against the same cases.
;; Every method on a closed file raises IOException "Stream Closed", including
;; getFilePointer and length. A write on an "r" file is "Bad file descriptor" and
;; its setLength "Invalid argument", the errno text of the system call that fails.
(define (raf-port self)
  (let ((p (vector-ref (jhost-state self) 0)))
    (if (port-closed? p) (io-throw "Stream Closed") p)))
(define (raf-writable? self) (vector-ref (jhost-state self) 1))
(define (raf-writable-port self)
  (let ((p (raf-port self)))
    (unless (raf-writable? self) (io-throw "Bad file descriptor"))
    p))
(define (raf-mode mode)
  (cond ((jolt-nil? mode)
         (throw-jvm 'NullPointerException
                    "Cannot invoke \"String.equals(Object)\" because \"mode\" is null"))
        ((and (string? mode) (string=? mode "r")) 'r)
        ((and (string? mode) (member mode '("rw" "rws" "rwd"))) 'rw)
        (else (throw-jvm 'IllegalArgumentException
                         (string-append "Illegal mode \"" (jolt-str-piece mode)
                                        "\" must be one of \"r\", \"rw\", \"rws\", or \"rwd\"")))))
(define (raf-null-array!) (throw-null-array "b"))
;; (buf) or (buf off len) -> buf, off, len; a range outside the array is the
;; JDK's IndexOutOfBoundsException, which carries no message
(define (raf-buffer-args who args)
  (cond ((and (pair? args) (null? (cdr args)))
         (when (jolt-nil? (car args)) (raf-null-array!))
         (values (car args) 0 (ja-len (car args))))
        ((and (pair? args) (pair? (cdr args)) (pair? (cddr args)) (null? (cdddr args)))
         (when (jolt-nil? (car args)) (throw-jvm 'NullPointerException jolt-nil))
         (let ((off (jnum->exact (cadr args))) (len (jnum->exact (caddr args))))
           (check-from-index-size off len (ja-len (car args)) #t)
           (values (car args) off len)))
        (else (throw-jvm 'IllegalArgumentException
                         (string-append "No matching method " who " found taking "
                                        (number->string (length args)) " args for class java.io.RandomAccessFile")))))
;; Read up to LEN bytes into BUF at OFF, as many as the file has. The count, or
;; #f at end of file; LEN 0 is 0 even there, and in a closed file.
(define (raf-read-into! self buf off len)
    (if (fx=? len 0)
        0
        (let* ((port (raf-port self))
               (tmp (make-bytevector len))
               (n (get-bytevector-n! port tmp 0 len)))
          (if (or (eof-object? n) (fx=? n 0))
              #f
              (begin (ja-bv->bytes! tmp 0 buf off n) n)))))
(define (raf-length self)
  (let ((port (raf-port self)))
    (when (raf-writable? self) (flush-output-port port))
    (port-length port)))

(hashtable-set! jhost-tag->fqn "random-access-file" "java.io.RandomAccessFile")
(define (raf-data-emit! self bv)
  (let ((port (raf-writable-port self)))
    (put-bytevector port bv)
    (flush-output-port port)))
(define (raf-data-emit1! self b)
  (let ((port (raf-writable-port self)))
    (put-u8 port (bitwise-and b #xff))
    (flush-output-port port)))
(define raf-ops (data-ops-port raf-port))
(register-host-methods! "random-access-file"
  (append
   (data-input-members (lambda (self) raf-ops) (lambda (self) #t))
   (data-output-members raf-data-emit! raf-data-emit1! (lambda (self) #t))
  (list
   (cons "read"
         (lambda (self . args)
           (if (null? args)
               (let ((b (get-u8 (raf-port self)))) (if (eof-object? b) -1 (->num b)))
               (let-values (((buf off len) (raf-buffer-args "read" args)))
                 (->num (or (raf-read-into! self buf off len) -1))))))
   (cons "readFully"
         (lambda (self . args)
           (let-values (((buf off len) (raf-buffer-args "readFully" args)))
             (let ((n (raf-read-into! self buf off len)))
               (when (and (fx>? len 0) (or (not n) (fx<? n len)))
                 (throw-jvm 'EOFException jolt-nil))
               jolt-nil))))
   (cons "write"
         (lambda (self x . rest)
           (if (number? x)
               (raf-data-emit1! self (jnum->exact x))
               (let-values (((buf off len) (raf-buffer-args "write" (cons x rest))))
                 (when (fx>? len 0)
                   (let ((port (raf-writable-port self)))
                     (put-bytevector port (na-bytearray->bv buf) off len)
                     (flush-output-port port)))))
           jolt-nil))
   (cons "seek"
         (lambda (self pos)
           (let ((port (raf-port self)) (pos (jnum->exact pos)))
             (when (< pos 0) (io-throw "Negative seek offset"))
             (set-port-position! port pos)
             jolt-nil)))
   (cons "getFilePointer" (lambda (self) (->num (port-position (raf-port self)))))
   (cons "length" (lambda (self) (->num (raf-length self))))
   (cons "setLength"
         (lambda (self new-len)
           (let ((port (raf-port self)) (n (jnum->exact new-len)))
             (when (or (< n 0) (not (raf-writable? self)))
               (io-throw "Invalid argument"))
             (let ((pos (port-position port)))
               (set-port-length! port n)
               ;; a pointer past the new end moves back to it, as the JDK does
               (when (> pos n) (set-port-position! port n)))
             jolt-nil)))
   (cons "skipBytes"
         (lambda (self n)
           (let* ((len (raf-length self)) (port (raf-port self)) (n (jnum->exact n)))
             (if (<= n 0)
                 (->num 0)
                 ;; the JDK's arithmetic: from a pointer past the end this
                 ;; moves back to the end and answers a negative count
                 (let* ((pos (port-position port))
                        (new (min (+ pos n) len)))
                   (set-port-position! port new)
                   (->num (- new pos)))))))
   (cons "close"
         (lambda (self)
           (let* ((st (jhost-state self))
                  (p (vector-ref st 0))
                  (ch (file-stream-cached-channel self)))
             (if ch
                 (begin
                   (when (and (output-port? p) (not (port-closed? p)))
                     (flush-output-port p))
                   (record-method-dispatch ch "close" jolt-nil))
                 (unless (port-closed? p) (close-port p))))
           jolt-nil))
   (cons "getChannel"
         (lambda (self)
           (file-stream-channel self (vector-ref (jhost-state self) 0)
                                #t (raf-writable? self))))
   (cons "getFD"
         (lambda (self)
           (file-stream-fd self (vector-ref (jhost-state self) 0)))))))
(jch-register-supers! "java.io.RandomAccessFile" '("java.io.Closeable" "java.io.DataInput" "java.io.DataOutput"))
(reg-ctor! '("RandomAccessFile" "java.io.RandomAccessFile")
  (lambda args
    (unless (= (length args) 2)
      (throw-jvm 'IllegalArgumentException "No matching ctor found for class java.io.RandomAccessFile"))
    (let ((mode (raf-mode (cadr args))))
      (when (jolt-nil? (car args)) (throw-jvm 'NullPointerException jolt-nil))
      (open-file-guarded (car args)
        (lambda (p)
          (if (eq? mode 'r)
              (file-stream-note!
                (make-jstream "random-access-file"
                              (vector (open-file-input-port p (file-options) (buffer-mode none)) #f)
                              (new-stream-lock))
                p #f)
              (file-stream-note!
                (make-jstream "random-access-file"
                              (vector (open-file-input/output-port p (file-options no-fail no-truncate) (buffer-mode none))
                                      #t)
                              (new-stream-lock))
                p #f)))))))

;; --- java.io.PrintStream ------------------------------------------------------
;; A byte stream that renders values as text. The target is anything answering
;; write/flush — an out-stream, a port-writer, or a PROXY over one, which is what
;; clojure.tools.logging's log-stream builds. Writes go through
;; record-method-dispatch rather than a direct call so a proxy's override is the
;; thing that runs.
;; State is #(target autoflush? charset closed? trouble? kind); an image from
;; before has the first two or three.
(define (ps-slot self i)
  (let ((st (jhost-state self))) (and (fx> (vector-length st) i) (vector-ref st i))))
(define (ps-slot-set! self i v)
  (let ((st (jhost-state self)))
    (if (fx> (vector-length st) i)
        (vector-set! st i v)
        (let ((new (make-print-stream-state (vector-ref st 0) (vector-ref st 1) (ps-charset self))))
          (vector-set! new i v)
          (jhost-state-set! self new)))))
(define (make-print-stream-state target autoflush? charset)
  (vector target autoflush? charset #f #f (ps-target-kind target) (or charset "UTF-8")))
(define (ps-target self) (vector-ref (jhost-state self) 0))
(define (ps-autoflush? self) (vector-ref (jhost-state self) 1))
;; the charset to encode with, or #f for UTF-8 (System.out and System.err have none)
(define (ps-charset self) (ps-slot self 2))
;; #t once close is done, 'closing while it runs
(define (ps-closed? self) (eq? (ps-slot self 3) #t))
(define (ps-trouble! self) (ps-slot-set! self 4 #t))
;; What the target is: 'process (a port-writer: it takes text, and keeps its own
;; failure), 'memory (a ByteArrayOutputStream, which has none), 'stream (any other
;; out-stream) or 'object, whose methods are called by name. The last two can raise
;; an IOException.
(define (ps-target-kind t)
  (cond ((not (jhost? t)) 'object)
        ((string=? (jhost-tag t) "port-writer") 'process)
        ((not (string=? (jhost-tag t) "out-stream")) 'object)
        ((vector-ref (jhost-state t) 1) 'memory)
        (else 'stream)))
(define (ps-kind self) (or (ps-slot self 5) (ps-target-kind (ps-target self))))
;; ensureOpen, and what the JDK does with the target's IOException: neither is
;; raised, both set what checkError answers.
(define-syntax ps-guarded
  (syntax-rules ()
    ((_ self* body ...)
     (let* ((self self*) (st (jhost-state self)))
       (cond
         ((and (fx> (vector-length st) 5)
               (or (eq? (vector-ref st 5) 'process) (eq? (vector-ref st 5) 'memory))
               (not (eq? (vector-ref st 3) #t)))
          body ...)
         ((ps-closed? self) (ps-trouble! self))
         (else (swallow-io-exception self ps-trouble! (lambda () body ...))))
       jolt-nil))))
(define (ps-write-bytes self bv)
  (let ((t (ps-target self)))
    (cond
      ((not (eq? (ps-kind self) 'object)) (out-stream-write-bytes! t bv))
      ;; a proxy's own write, as the dispatcher would find it
      ((and (not (fx=? (caar method-dispatch-arms) arm-priority-user-override))
            (reify-method-ref t "write"))
       => (lambda (f) (jolt-invoke f t (na-byte-array bv) (->num 0) (->num (bytevector-length bv)))))
      (else
       (record-method-dispatch t "write"
         (list->cseq (list (na-byte-array bv) (->num 0) (->num (bytevector-length bv))))))))
  (when (ps-autoflush? self) (ps-flush-target self)))
(define (ps-flush-target self)
  (record-method-dispatch (ps-target self) "flush" jolt-nil))
(define (ps-put self str)
  (let ((t (ps-target self)))
    ;; a port-writer is jolt's process stream and takes text; every other target
    ;; is a byte stream, so encode.
    (if (eq? (ps-kind self) 'process)
        (let ((p (port-writer-port t)))
          (if (jolt-terminal-port? p)
              (begin (display str p) (flush-output-port p))
              (display str p)))
        ;; through write(byte[],int,int), the overload the JVM's PrintStream
        ;; hands its encoded text to, when there is any
        (unless (fx=? (string-length str) 0)
          (let ((cs (ps-charset self)))
            (ps-write-bytes self (if cs (charset-encode-bv str cs) (string->utf8 str)))
            ;; the stream has its byte order mark now (charset-output-port)
            (when (and cs (string=? cs "UTF-16")) (ps-slot-set! self 2 "UTF-16BE")))))))
(define (ps-emit self str) (ps-guarded self (ps-put self str)))
(define (ps-flush! self) (ps-guarded self (ps-flush-target self)))
(define (ps-emit-line self str)
  ;; autoFlush flushes on println, which is what makes a PrintStream over a
  ;; logging proxy emit one record per line.
  (ps-guarded self
    (ps-put self str)
    (when (ps-autoflush? self) (ps-flush-target self))))
(define (ps-format self a rest)
  ;; a closed stream does not look at the format
  (if (ps-closed? self)
      (ps-trouble! self)
      (jvm-format-pieces a rest (lambda (piece) (ps-emit self piece))))
  self)
(define (ps-write self x . rest)
  (cond
    ;; the text a writer over this stream hands on (spit, a BufferedWriter, a
    ;; PrintWriter)
    ((string? x) (ps-emit self (sink-text self (writer-piece-range self x rest))))
    ((and (jolt-nil? x) (null? rest)) (throw-null-array "buf"))
    (else
     (out-write-args-check! self x rest)
     (ps-guarded self
       ;; write(byte[]) is write(b, 0, b.length) on the JVM's PrintStream; the
       ;; int and the ranged forms pass through
       (record-method-dispatch (ps-target self) "write"
         (list->cseq (if (and (null? rest) (jolt-array? x) (eq? (jolt-array-kind x) 'byte))
                         (list x (->num 0) (->num (ja-len x)))
                         (cons x rest))))
       ;; with autoFlush an array flushes, and a byte when it is a newline; a
       ;; terminal shows either
       (when (or (and (ps-autoflush? self) (or (not (number? x)) (eqv? (jnum->exact x) 10)))
                 (and (eq? (ps-kind self) 'process)
                      (jolt-terminal-port? (port-writer-port (ps-target self)))))
         (ps-flush-target self))))))
;; Runs once, even when closing the target closes this stream again.
(define (ps-close self)
  (unless (ps-slot self 3)
    (ps-slot-set! self 3 'closing)
    ;; a high surrogate still waiting for its low one
    (let ((tail (sink-text self "")))
      (unless (string=? tail "") (ps-emit self tail)))
    (ps-flush! self)
    (ps-guarded self (record-method-dispatch (ps-target self) "close" jolt-nil))
    (ps-slot-set! self 3 #t))
  jolt-nil)
;; flush, then what has gone wrong: a target that is a PrintStream answers for
;; both, and System/out's port-writer says whether the process stream has failed.
(define (ps-check-error self)
  (let ((t (ps-target self)) (open? (not (ps-closed? self))))
    (when open? (ps-flush! self))
    (if (and open? (print-stream? t))
        (ps-check-error t)
        (or (ps-slot self 4)
            (and (eq? (ps-kind self) 'process)
                 (jolt-truthy? (record-method-dispatch t "checkError" jolt-nil)))))))
(define (ps-print! self piece newline?)
  (stream-call self #f
    (let ((s (sink-text self (or piece ""))))
      (if newline? (ps-emit-line self (string-append s "\n")) (ps-emit self s)))))
(register-host-methods! "print-stream"
  (list
   (cons "print" (print-row ps-print! print-piece))
   (cons "print(Object)" (print-row ps-print! print-object-piece))
   (cons "print([C)" (print-row ps-print! (print-chars-piece "cbuf")))
   (cons "println" (println-by-name ps-print!))
   (cons "println(Object)" (println-row ps-print! print-object-piece))
   (cons "println([C)" (println-row ps-print! (print-chars-piece "cbuf")))
   ;; printf and format are the same call, and both answer the stream
   (cons "printf" (lambda (self a . rest) (ps-format self a rest)))
   (cons "format" (lambda (self a . rest) (ps-format self a rest)))
   (cons "append" (lambda (self x . rest)
                    (let ((s (writer-append-text self x rest)))
                      (stream-call self #f (ps-emit self (sink-text self s))))
                    self))
   (cons "write" ps-write)
   (cons "writeBytes" (lambda (self b)
                        (unless (or (jolt-nil? b) (byte-array-arg? b)) (no-method-throw "writeBytes" self 1))
                        (when (jolt-nil? b) (throw-null-array "buf"))
                        (ps-write self b (->num 0) (->num (ja-len b)))))
   (cons "flush" ps-flush!)
   (cons "close" ps-close)
   (cons "checkError" ps-check-error)
   (cons "charset" (lambda (self)
                     (host-static-call "java.nio.charset.Charset" "forName"
                       (or (ps-slot self 6) (ps-charset self) "UTF-8"))))
   (cons "toString" host-object-tostring)))
(define (make-print-stream target autoflush? charset)
  (make-jstream "print-stream" (make-print-stream-state target autoflush? charset) (stream-lock-over target)))
;; (PrintStream. out) / (PrintStream. out autoFlush) / (PrintStream. out autoFlush
;; charset), the charset a Charset or its name; text is encoded through it, with
;; "?" for a character it cannot hold, as the JVM's PrintStream writes.
;; (PrintStream. file) / (PrintStream. file charset), a File or its name, opens it
;; as a FileOutputStream.
(define ps-output-stream (jolt-symbol #f "java.io.OutputStream"))
(define (ps-charset-arg x)
  (let* ((name (charset-arg-name x)) (cs (charset-canonical-down name)))
    (io-check-encoding! name)
    (cond ((string=? cs "utf-8") #f) ((string=? cs "utf-16") "UTF-16") (else name))))
(reg-ctor! '("PrintStream" "java.io.PrintStream")
  (lambda args
    (define (none) (throw-no-ctor "java.io.PrintStream"))
    (unless (<= 1 (length args) 3) (none))
    (let ((out (car args)) (rest (cdr args)))
      (cond
        ((jolt-nil? out) (throw-jvm 'NullPointerException "Null output stream"))
        ((or (string? out) (jolt-file? out))
         (when (and (pair? rest) (pair? (cdr rest))) (none))
         (let ((cs (and (pair? rest) (ps-charset-arg (car rest)))))
           (make-print-stream (host-new "java.io.FileOutputStream" out) #f cs)))
        ((not (or (htable? out) (jolt-truthy? (instance-check ps-output-stream out)))) (none))
        ((and (pair? rest) (not (boolean? (car rest)))) (none))
        (else
         (make-print-stream out (and (pair? rest) (car rest))
                            (and (pair? rest) (pair? (cdr rest)) (ps-charset-arg (cadr rest)))))))))

;; --- System/in, System/out, System/err ---------------------------------------
;; The three streams the JVM hands every program. jolt had out and err as bare
;; port-writers and no `in` at all, so a namespace that read stdin the ordinary
;; ported way — (slurp System/in), (io/reader System/in), (io/copy System/in
;; System/out) — failed to LOAD: "No matching field or method: System/in".
;;
;; System.in is a java.io.InputStream, so it is an in-stream over a binary port on
;; fd 0 and not a transcoded view of (current-input-port): an InputStream is
;; bytes, and (io/copy System/in out) has to come out byte-identical for input
;; that isn't UTF-8 text. It is also the one place standard input is read from —
;; see the *in* seam below.
;;
;; System.out and System.err are java.io.PrintStreams, NOT the java.io.PrintWriter
;; *out* is; ported code branches on the class and hands them to anything taking
;; an OutputStream. They wrap the process port-writers registered in
;; host-static-classes.ss, which is where the underlying ports resolve.  autoFlush
;; is on, as it is for the JVM's two.
;; NOT markable, and a known divergence: the JVM's System.in is a
;; BufferedInputStream (markSupported true); honouring a mark on interactive
;; stdin would need replay buffering over fd 0 (see stdin-one-port-on-fd0), so
;; jolt answers false and reset throws cleanly. See known-divergences.edn.
(define system-in-stream (stream-classed! (make-jstream "in-stream" (vector 'stdin #f 0) (new-stream-lock)) "java.io.BufferedInputStream"))
(define (sys-set-in! v)
  (for-each (lambda (c) (vector-set! (mutable-static-cell c "in" #t) 0 v))
            '("System" "java.lang.System"))
  jolt-nil)
(register-class-statics! "System"
  (list (cons "in" system-in-stream)
        (cons "setIn" (lambda (v) (sys-set-in! v)))))
(sys-set-in! system-in-stream)
(for-each (lambda (p)
            (sys-set-stream! (car p) (make-print-stream (cdr p) #t #f)))
          (list (cons "out" system-out-writer) (cons "err" system-err-writer)))

;; --- *in*: the reader over System/in ----------------------------------------
;; The JVM stacks the two rather than putting them side by side — System.in is the
;; byte stream, and *in* is a Reader built over it (RT.in is a
;; LineNumberingPushbackReader over an InputStreamReader over System.in) — so
;; read-line ultimately pulls its bytes out of System.in. jolt has the same shape:
;; the clojure.core *in* reader (50-io.clj over reader.ss's text reader) drives
;; read-line, read, read+string and its .read through these three seams, and they read
;; System/in.
;;
;; Standard input is therefore buffered in exactly one place, the Chez port on
;; fd 0, which is the layer the JVM's BufferedInputStream is. What jolt does not
;; add is the JVM's SECOND buffer: an InputStreamReader decodes into 8K of its
;; own, which is why (.read System/in) after a (read-line) answers -1 there with
;; the rest of stdin sitting inside the reader. Nothing here reads past the line
;; it returns, so that same read answers the next byte of the input.
;;
;; The other difference is that System/setIn redirects read-line, because the
;; stream is read out of the static on every line. The JVM builds *in* over
;; whatever System.in was at RT class-init, so a later setIn does not reach it and
;; with-in-str is the only way to feed read-line. Both differences are supersets:
;; on the JVM, mixing the two loses input and redirecting read-line is impossible.
;;
;; Waits in a nap, NOT inside the read. Chez's blocking read holds the whole
;; Scheme world while it waits: no other thread runs at all, so a future stopped
;; ticking and an agent stopped draining the moment the main thread reached a
;; prompt, and the SIGTERM watcher (concurrency.ss) could not wake to run the
;; shutdown hooks either. On the JVM those all keep running while a thread sits in
;; System.in.read(). The nap is collect-safe, so parking THERE and reading only
;; once the port has something leaves every other thread alive (jolt-p9ua). Backs
;; off 1ms -> 20ms, the shape proc-wait-blocking uses.
;;
;; Whether a port can answer input-port-ready? at all is settled ONCE per port
;; rather than under a guard per line — the guard was most of the cost when this
;; was measured. A port that cannot answer (a custom port, e.g. a pipe) reads the
;; blocking way. input-port-ready? and not char-ready?, which is textual only.
(define jolt-stdin-poll-step0 1)              ; 1ms
(define jolt-stdin-poll-step-max 20)          ; 20ms
(define jolt-stdin-poll-port (box #f))        ; the port the answer below is about
(define jolt-stdin-poll-ok (box #f))
(define (jolt-stdin-wait-ready! in)
  (unless (eq? (unbox jolt-stdin-poll-port) in)
    (set-box! jolt-stdin-poll-ok (guard (_ (#t #f)) (input-port-ready? in) #t))
    (set-box! jolt-stdin-poll-port in))
  (when (unbox jolt-stdin-poll-ok)
    (let loop ((step jolt-stdin-poll-step0))
      (unless (input-port-ready? in)
        ;; jolt-pause-ms and not (sleep): on a fiber this parks for the step and
        ;; gives the carrier up, so (read-line) from a go block no longer stops
        ;; every other fiber placed on that carrier until input arrives.
        (jolt-pause-ms step)
        (loop (min jolt-stdin-poll-step-max (* step 2)))))))

;; readLine ends a line on \n, on \r, or on \r\n. A \r ends the line at once; the
;; \n that may follow is taken then and there when the stream already has it, and
;; otherwise left for the next read to skip. Waiting to see whether one follows
;; would keep a terminal's last line from being returned until the user typed
;; something more, which is why BufferedReader keeps this flag; taking the byte
;; when it IS there keeps a stray \n out of what (.read System/in) sees next. The
;; flag names the stream it belongs to, so a System/setIn between the two halves
;; of a CRLF cannot make the new stream swallow a leading newline.
(define stdin-pending-lf (box #f))
(define stdin-cell (mutable-static-cell "System" "in" #t))
(define stdin-line-cap0 128)

;; The first byte of a line or a chunk, minus the \n owed by a \r that ended the last line.
(define (stdin-first-byte v get)
  (if (eq? (unbox stdin-pending-lf) v)
      (begin (set-box! stdin-pending-lf #f)
             (let ((b (get))) (if (eqv? b 10) (get) b)))
      (get)))
;; utf8-bytes->string, not utf8->string: this is the decoder seam for
;; (read-line) off the process's own stdin, and it answers to the same rules as
;; every other Reader (natives-str.ss) -- a leading BOM is U+FEFF and not a
;; signature to swallow, and a malformed run costs what java.nio charges it.
(define (stdin-line-string buf i)
  (let ((out (make-bytevector i)))
    (bytevector-copy! buf 0 out 0 i)
    (utf8-bytes->string out)))
(define (stdin-buf-double buf cap)
  (let ((grown (make-bytevector (fx* cap 2))))
    (bytevector-copy! buf 0 grown 0 cap)
    grown))

;; The \n of a CRLF, when the port can say it is already sitting there. One that
;; cannot answer, or that has nothing yet, would block on a peek, and blocking here
;; is what this must not do. -> was one taken?
(define (stdin-take-lf? port)
  (and (stdin-more-there? port)
       (eqv? (lookahead-u8 port) 10)
       (begin (get-u8 port) #t)))
(define (stdin-more-there? port)
  (or (fx>? (binary-port-input-count port) 0)
      (and (unbox jolt-stdin-poll-ok)
           (eq? (unbox jolt-stdin-poll-port) port)
           (input-port-ready? port))))

;; A thunk for the next byte of PORT, the stdin port, after jolt-stdin-about-to-read.
;; A line can end past what the port holds, so it counts down to the byte that
;; has to be waited for.
(define-syntax stdin-byte-getter
  (syntax-rules ()
    ((_ port)
     (let ((held (binary-port-input-count port)))
       (lambda ()
         (if (fx=? held 0)
             (begin
               (jolt-stdin-about-to-read port)
               (let ((b (get-u8 port)))
                 (set! held (binary-port-input-count port))
                 b))
             (begin (set! held (fx- held 1)) (get-u8 port))))))))

;; A line whose terminator B was read after I bytes of BUF. An empty one that a \r ends
;; comes with its end, "\r\n" or "\r", for *in* to tell: it reads the \r alone, and leaves
;; the \n for a bulk read to hand on (reader.ss txr-stdin-line!).
(define (stdin-line-ended v b buf i take-lf?)
  (cond ((fx=? b 10) (stdin-line-string buf i))
        ((fx=? i 0) (if (take-lf?) "\r\n" "\r"))
        (else (unless (take-lf?) (set-box! stdin-pending-lf v))
              (stdin-line-string buf i))))

;; System/in is an ordinary in-stream, so its bytes come straight off the port.
;; The dispatched twin below is the same loop over .read; kept apart because this
;; one is the one a piped read-line loop runs a million times, and reading the
;; byte through a passed-in procedure instead of inline costs it a quarter.
(define (stdin-line-from-port v port)
  (define next (stdin-byte-getter port))
  (jolt-stdin-wait-ready! port)
  (let loop ((b (stdin-first-byte v next))
             (buf (make-bytevector stdin-line-cap0))
             (cap stdin-line-cap0)
             (i 0))
    (cond
      ((eof-object? b) (if (fx=? i 0) jolt-nil (stdin-line-string buf i)))
      ((fx=? i cap) (loop b (stdin-buf-double buf cap) (fx* cap 2) i))
      ((or (fx=? b 10) (fx=? b 13))
       (stdin-line-ended v b buf i (lambda () (stdin-take-lf? port))))
      (else
        (bytevector-u8-set! buf i b)
        (loop (next) buf cap (fx+ i 1))))))

;; Anything else System/setIn was handed — a proxy, a library's stream shim — is
;; read through its own .read, so an override is seen. One byte at a time, so the
;; line takes nothing the caller did not ask for.
(define (stream-read-byte v)
  (let ((b (record-method-dispatch v "read" jolt-nil)))
    (if (or (jolt-nil? b) (not (number? b)) (< (jnum->exact b) 0))
        (eof-object)
        (bitwise-and (jnum->exact b) #xff))))
(define (stdin-line-from-stream v)
  (let ((get (lambda () (stream-read-byte v))))
    (let loop ((b (stdin-first-byte v get))
               (buf (make-bytevector stdin-line-cap0))
               (cap stdin-line-cap0)
               (i 0))
      (cond
        ((eof-object? b) (if (fx=? i 0) jolt-nil (stdin-line-string buf i)))
        ((fx=? i cap) (loop b (stdin-buf-double buf cap) (fx* cap 2) i))
        ((or (fx=? b 10) (fx=? b 13)) (stdin-line-ended v b buf i (lambda () #f)))
        (else
          (bytevector-u8-set! buf i b)
          (loop (get) buf cap (fx+ i 1)))))))

;; The next line of System/in, its terminator stripped (but see stdin-line-ended), or nil
;; at end of input: what readLine of *in* reads.
(def-var! "clojure.core" "__stdin-read-line"
  (lambda ()
    (let ((v (vector-ref stdin-cell 0)))
      (if (in-stream? v)
          (call-with-stream v (lambda () (stdin-line-from-port v (in-stream-live-port v))))
          (stdin-line-from-stream v)))))

;; The characters of System/in that have already arrived, for a .read of *in* or a form:
;; the first one waits as a read does, then come the rest of what the port holds. nil at
;; end of input. It stops after the first line end, as __stdin-read-line does, so it never
;; takes bytes past the line it is in and (.read System/in) after it still answers the next
;; byte. The line end comes as it stands, \n, \r or \r\n; the \n of a \r\n can start the
;; next chunk instead, when it had not arrived.
;; A character split across reads is finished before returning, so the decode
;; never sees half of one. A stream System/setIn was handed reads one character,
;; since it has no way to say more is there.
(define stdin-chunk-cap 8192)
(define (utf8-lead-len b)
  (cond ((fx<? b #x80) 1)
        ((fx=? (fxand b #xe0) #xc0) 2)
        ((fx=? (fxand b #xf0) #xe0) 3)
        ((fx=? (fxand b #xf8) #xf0) 4)
        (else 1)))
(define (stdin-chunk v get more? take-lf?)
  (let loop ((b (stdin-first-byte v get))
             (buf (make-bytevector stdin-line-cap0))
             (cap stdin-line-cap0)
             (i 0)
             (need 0))                  ; how many bytes the character at the end still wants
    (cond
      ((eof-object? b) (if (fx=? i 0) jolt-nil (stdin-line-string buf i)))
      ((fx=? i cap) (loop b (stdin-buf-double buf cap) (fx* cap 2) i need))
      (else
       (bytevector-u8-set! buf i b)
       (let ((i (fx+ i 1))
             (need (if (fx>? need 0) (fx- need 1) (fx- (utf8-lead-len b) 1))))
         (cond
           ((fx=? b 10) (stdin-line-string buf i))
           ((fx=? b 13)
            (let ((line (stdin-line-string buf i)))
              (if (take-lf?) (string-append line "\n") line)))
           ((or (fx>? need 0) (and (fx<? i stdin-chunk-cap) (more?))) (loop (get) buf cap i need))
           (else (stdin-line-string buf i))))))))
(def-var! "clojure.core" "__stdin-read-chunk"
  (lambda ()
    (let ((v (vector-ref stdin-cell 0)))
      (if (in-stream? v)
          (call-with-stream v
            (lambda ()
              (let ((port (in-stream-live-port v)))
                (jolt-stdin-wait-ready! port)
                (stdin-chunk v (stdin-byte-getter port)
                             (lambda () (fx>? (binary-port-input-count port) 0))
                             (lambda () (stdin-take-lf? port))))))
          (stdin-chunk v (lambda () (stream-read-byte v)) (lambda () #f) (lambda () #f))))))

;; Whether System/in has input a read would take without waiting: what .ready
;; on *in* answers once *in*'s own buffer is empty. A stream System/setIn was
;; handed, or a port that cannot say, answers false, as a Reader may.
(def-var! "clojure.core" "__stdin-ready?"
  (lambda ()
    (let ((v (vector-ref stdin-cell 0)))
      (and (in-stream? v)
           (let ((port (in-stream-port v)))
             ;; input-port-ready? is #t at end of input too; the JVM's ready
             ;; goes through available(), which is 0 there, and a loop draining
             ;; while .ready would never end. The lookahead cannot block once
             ;; the port is ready.
             (define (another?)
               (and (input-port-ready? port)
                    (not (eof-object? (if (binary-port? port)
                                          (lookahead-u8 port)
                                          (lookahead-char port))))))
             (guard (_ (#t #f))
               (call-with-stream-soon v
                 (lambda ()
                   (and (another?)
                        ;; a read passes over the \n that the last line's \r is owed
                        (or (not (and (eq? (unbox stdin-pending-lf) v) (stdin-take-lf? port)))
                            (begin (set-box! stdin-pending-lf #f) (another?)))))
                 (lambda () #f))))))))

;; --- System/console: java.io.Console ------------------------------------------
;; The JVM hands out a Console only when standard input AND standard output are
;; both terminals, and nil otherwise; stderr does not enter into it (measured on
;; OpenJDK 25.0.1: `| cat` and `</dev/null` give nil, `2>/dev/null` a Console).
;; A CLI asks it "is a person on the other end?", and libraries (pretty) read nil
;; as "not a tty, no ANSI", which still holds whenever either stream is
;; redirected. Windows asks GetConsoleMode of the standard handles instead
;; (jolt-std-fd-console?, rt.ss), so a console there gets a Console too (#1967).
;;
;; One Console per process, as System.console() answers the same object. It
;; reads the terminal through the one port on fd 0 (stdin-line-from-port above),
;; so a readLine and a read-line share a cursor rather than buffering apart, and
;; writes through the process's stdout, which a (binding [*out* ...]) leaves alone.
(define (console-fd-tty? fd) (jolt-std-fd-console? fd))
(define console-memo #f)
(define (system-console)
  (if (and (console-fd-tty? 0) (console-fd-tty? 1))
      (begin
        (unless console-memo
          (set! console-memo
            (make-jhost "console" (vector (make-jhost "port-writer" (vector 'stdout)) #f))))
        console-memo)
      jolt-nil))
(define (console-writer self) (vector-ref (jhost-state self) 0))
(define (console-flush! self) (record-method-dispatch (console-writer self) "flush" jolt-nil))
;; format(fmt, args...): the text to the terminal, flushed, the Console back.
(define (console-format! self args)
  (when (pair? args)
    (record-method-dispatch (console-writer self) "print"
      (jolt-list (jvm-format-string (car args) (cdr args))))
    (console-flush! self))
  self)
(define (console-line self)
  (let ((r (vector-ref (jhost-state self) 1)))
    (if r
        ;; once reader() has decoded ahead, the line is in its buffer
        (record-method-dispatch r "readLine" jolt-nil)
        (let ((line (call-with-stream system-in-stream
                      (lambda ()
                        (stdin-line-from-port system-in-stream (in-stream-port system-in-stream))))))
          (cond ((not (and (string? line) (bare-cr-line? line))) line)
                ;; stdin-line-ended has the end with an empty line that a \r ends
                (else (when (fx=? (string-length line) 1) (set-box! stdin-pending-lf system-in-stream))
                      ""))))))

;; Terminal echo, for readPassword. The JDK clears ECHO in c_lflag with
;; tcsetattr(TCSANOW) and puts the saved settings back afterwards; so does this.
;; struct termios opens with four tcflag_t fields, which are unsigned long on
;; macOS and unsigned int on Linux and the BSDs, so c_lflag sits at byte 24 or
;; 12. ECHO is 8 and TCSANOW 0 on all of them. 256 bytes covers every layout.
(define console-tcgetattr (jolt-foreign-proc-safe "tcgetattr" '(int u8*) 'int))
(define console-tcsetattr (jolt-foreign-proc-safe "tcsetattr" '(int int u8*) 'int))
(define (console-lflag-ref bv)
  (if (eq? (sa-os-family) 'macos) (bytevector-u64-native-ref bv 24) (bytevector-u32-native-ref bv 12)))
(define (console-lflag-set! bv v)
  (if (eq? (sa-os-family) 'macos) (bytevector-u64-native-set! bv 24 v) (bytevector-u32-native-set! bv 12 v)))
;; THUNK's value, read with echo off on fd 0. The saved settings go back however
;; THUNK leaves, and a shutdown hook puts them back if a signal ends the process
;; mid-read, which is why the JDK installs one too: otherwise ^C at a password
;; prompt leaves the shell not echoing what is typed.
;; Windows has no termios: the JDK clears ENABLE_ECHO_INPUT (4) in the stdin
;; handle's console mode with SetConsoleMode, and so does this. Answers
;; (set! . saved-mode) for console-without-echo, or #f when stdin is no console
;; (GetConsoleMode fails) or kernel32 cannot be reached.
(define (console-win-mode-access)
  (guard (e (#t #f))
    (sa-load-shared-object "kernel32.dll")
    (let* ((get-std (sa-foreign-procedure-runtime "GetStdHandle" '(int) 'void* #f))
           (get-mode (sa-foreign-procedure-runtime "GetConsoleMode" '(void* u8*) 'int #f))
           (set-mode (sa-foreign-procedure-runtime "SetConsoleMode" '(void* unsigned-32) 'int #f))
           (h (get-std -10))
           (bv (make-bytevector 4 0)))
      (and (not (= 0 (get-mode h bv)))
           (cons (lambda (mode) (set-mode h mode))
                 (bytevector-u32-native-ref bv 0))))))
;; (on-quiet!) turns echo off and answers the thunk that puts it back, or #f
;; when echo cannot be changed here.
(define (console-echo-control)
  (if (eq? (sa-os-family) 'windows)
      (let ((acc (console-win-mode-access)))
        (and acc
             (let ((set-mode (car acc)) (saved (cdr acc)))
               (cons (lambda () (set-mode (bitwise-and saved (bitwise-not 4))))
                     (lambda () (set-mode saved) jolt-nil)))))
      (let ((saved (make-bytevector 256 0)))
        (and console-tcgetattr console-tcsetattr (= 0 (console-tcgetattr 0 saved))
             (let ((quiet (bytevector-copy saved)))
               (console-lflag-set! quiet (bitwise-and (console-lflag-ref quiet) (bitwise-not 8)))
               (cons (lambda () (console-tcsetattr 0 0 quiet))
                     (lambda () (console-tcsetattr 0 0 saved) jolt-nil)))))))
(define (console-without-echo thunk)
  (let ((ctl (console-echo-control)))
    (if (not ctl)
        (thunk)
        (let ((quiet! (car ctl)) (restore (cdr ctl)))
          ;; jolt-finally-in: a fiber park must not restore echo mid-password;
          ;; setup is in the body so a throw from quiet! still removes the hook
          (dynamic-wind
            jolt-finally-in
            (lambda ()
              (jolt-add-runtime-shutdown-hook restore)
              (guard (e (#t (jolt-remove-shutdown-hook! restore) (raise e)))
                (quiet!))
              (thunk))
            (lambda ()
              (guard (e (#t #f)) (restore))
              (guard (e (#t #f)) (jolt-remove-shutdown-hook! restore))))))))

(register-host-methods! "console"
  (list (cons "isTerminal" (lambda (self) #t))
        (cons "writer" (lambda (self) (console-writer self)))
        ;; reader(): a Reader over the terminal, built once, as the JDK's is
        (cons "reader" (lambda (self)
                         (let ((st (jhost-state self)))
                           (or (vector-ref st 1)
                               (let ((r (stream-classed!
                                          (make-char-reader
                                            (charset-input-port (in-stream-source-port system-in-stream)
                                                                "UTF-8" "InputStreamReader" #f)
                                            system-in-stream)
                                          "java.io.InputStreamReader")))
                                 (vector-set! st 1 r)
                                 r)))))
        (cons "charset" (lambda (self) (make-jhost "charset" (vector "UTF-8" #x10FFFF))))
        (cons "flush" (lambda (self) (console-flush! self) jolt-nil))
        (cons "format" (lambda (self . args) (console-format! self args)))
        (cons "printf" (lambda (self . args) (console-format! self args)))
        ;; readLine([fmt, args...]): the prompt, then the next line without its
        ;; terminator, nil at end of input
        (cons "readLine" (lambda (self . args)
                           (console-format! self args)
                           (console-line self)))
        ;; readPassword([fmt, args...]): the same line read with echo off, as a
        ;; char[]. Echo goes off BEFORE the prompt, as the JDK orders it, so
        ;; nothing typed the moment the prompt shows is echoed. The Enter that
        ;; ended the line was not echoed either, so the newline is written here.
        (cons "readPassword" (lambda (self . args)
                               (let ((l (console-without-echo
                                          (lambda () (console-format! self args) (console-line self)))))
                                 (record-method-dispatch (console-writer self) "println" jolt-nil)
                                 (console-flush! self)
                                 (if (jolt-nil? l) jolt-nil (na-char-array l)))))
        (cons "toString" host-object-tostring)))

(reg-ctor! '("ByteArrayOutputStream" "java.io.ByteArrayOutputStream")
  (lambda size
    (when (and (pair? size) (number? (car size)) (< (car size) 0))
      (throw-jvm 'IllegalArgumentException
                 (string-append "Negative initial size: " (jolt-str-piece (car size)))))
    (call-with-values open-bytevector-output-port
      (lambda (port extract)
        (stream-classed!
          (make-jstream "out-stream"
                        (vector port extract (make-bytevector 0) #f #f #f #f #f (box #f) #f 0)
                        #f)
          "java.io.ByteArrayOutputStream")))))
;; getEncoding: the charset an InputStreamReader, OutputStreamWriter, FileReader
;; or FileWriter was built with, by the JDK's historical name for it (UTF8,
;; ISO8859_1, ...), and nil once the stream is closed. The other readers and
;; writers share these jhost tags and have no such method, so only the streams
;; recorded here answer it.
(define stream-encodings (make-weak-eq-hashtable))
(define stream-encodings-mu (make-mutex))
(define (stream-with-encoding! x name)
  (jolt-with-mutex stream-encodings-mu
    (hashtable-set! stream-encodings x (let ((hit (charset-lookup name))) (if hit (car hit) name))))
  x)
(define charset-historical-names
  '(("US-ASCII" . "ASCII") ("ISO-8859-1" . "ISO8859_1") ("UTF-8" . "UTF8")
    ("UTF-16BE" . "UnicodeBigUnmarked") ("UTF-16LE" . "UnicodeLittleUnmarked")))
(define (stream-get-encoding self)
  (let ((name (jolt-with-mutex stream-encodings-mu (hashtable-ref stream-encodings self #f))))
    (cond ((not name) (no-method-throw "getEncoding" self))
          ((port-closed? (vector-ref (jhost-state self) 0)) jolt-nil)
          (else (let ((h (assoc name charset-historical-names))) (if h (cdr h) name))))))
(register-host-methods! "char-reader" (list (cons "getEncoding" stream-get-encoding)))
(register-host-methods! "char-writer" (list (cons "getEncoding" stream-get-encoding)))
(reg-ctor! '("FileReader" "java.io.FileReader")
  (lambda (src . rest)   ; (FileReader. f) | (FileReader. f charset)
    (let ((has-cs? (and (pair? rest) (ctor-charset? (car rest)))))
      (open-file-guarded src
        (lambda (p)
          (let ((bp (open-file-input-port p (file-options) (buffer-mode block))))
            (guard (e (#t (close-port bp) (raise e)))
              (let ((cs (if has-cs? (charset-arg-name (car rest)) "UTF-8")))
                (stream-with-encoding!
                  (stream-classed!
                    (make-char-reader (charset-input-port bp cs p))
                    "java.io.FileReader")
                  cs)))))))))
;; (FileWriter. f), (FileWriter. f append), (FileWriter. f charset) and
;; (FileWriter. f charset append). The append flag was read as "the first extra
;; argument", so a Charset there opened the file for APPEND.
(reg-ctor! '("FileWriter" "java.io.FileWriter")
  (lambda (src . rest)
    (let* ((cs? (and (pair? rest) (ctor-charset? (car rest))))
           (flag (if cs? (cdr rest) rest))
           (append? (and (pair? flag) (jolt-truthy? (car flag)))))
      (open-file-guarded src
        (lambda (p)
          (let ((bp (open-file-output-port p
                      (if append? (file-options no-fail no-truncate append) (file-options no-fail))
                      (buffer-mode block))))
            (guard (e (#t (close-port bp) (raise e)))
              (let ((cs (if cs? (charset-arg-name (car rest)) "UTF-8")))
                (stream-with-encoding! (make-charset-writer bp cs #f #t "java.io.FileWriter") cs)))))))))
;; InputStreamReader / OutputStreamWriter decode / encode the wrapped byte stream
;; (UTF-8 default; an explicit charset is honored only as UTF-8 here).
;;
;; A byte port that pulls each block through the stream's OWN read method,
;; whatever kind of stream it is. Dispatching rather than transcoding the
;; stream's port directly is what lets a proxy's override see the read, and it
;; leaves the wrapped stream OPEN — R6RS transcoded-port takes ownership of the
;; port it is given, so (io/reader System/in) used to take standard input away
;; from System/in, and from read-line with it, the moment it was called.
;;
;; THE BUFFER IS REUSED, and each byte is copied ONCE. This callback sits under
;; every decoded read in the host — (io/reader stream), line-seq, slurp of a
;; stream, .read(char[]) — and it used to move every byte THREE times and
;; allocate twice per block: (na-byte-array (make-bytevector count)) built a
;; bytevector and then COPIED it into a fresh byte array (na-byte-array copies a
;; bytevector argument, because the caller usually keeps writing into its own),
;; na-bytearray->bv copied the array back out to a second bytevector, and
;; bytevector-copy! then moved it into the port's buffer. Only the last of those
;; was the port's actual business.
;;
;; IT BUFFERS, and that is the whole point. A transcoded port reads from the
;; binary port underneath it in 1024-BYTE units — measured, and not tunable:
;; custom-port-buffer-size has no effect on it — so serving each of those
;; requests with its own dispatch meant 7912 round trips per 8.1 MB, each one
;; consing an argument seq, boxing two numbers, hashing the jhost tag and then
;; hashing the method NAME. That is ~158k dispatches to read that file twenty
;; times, and it was the single largest remaining cost in every decoded read.
;;
;; So one dispatch fills a 64 KB byte array and the 1024-byte requests are
;; served out of it — 64x fewer crossings into the method layer. The bytes move
;; once either way: ja-bytes->bv! copies from the array's backing (a bytevector)
;; straight into the port's buffer at its offset.
;;
;; BLOCKING IS UNCHANGED. The refill asks for 64 KB but the stream's own read
;; answers as soon as ANY bytes are there — that is InputStream.read(byte[],
;; int,int)'s contract and what in-stream's get-bytevector-some! implements — so
;; a pipe, socket or terminal still delivers as data arrives rather than waiting
;; for a full buffer.
;; …but it STARTS SMALL and doubles, exactly as char-reader-scratch does, and
;; for the same reason: a buffer sized to the block rather than to the input
;; makes every stream pay 64 KB to hold a few hundred bytes. Reading one large
;; file cannot tell the difference, and a suite that opens many small ones
;; regresses — that regression has already shipped here once, from the
;; char-reader drain, and the small-file-drain arm of the fastpath ratio gate
;; caught this one (1.01 -> 1.57) before it left the branch.
(define stream-source-block 65536)
(define stream-source-initial 4096)
;; Also answers a thunk for the bytes held in the block, for a caller that has to
;; say how many are readable. NONE! is called when a read gave nothing though the stream
;; is not at its end; the port says it is, and 'again (port-again?) that it is not.
(define (in-stream-source-port in)
  (let-values (((port held) (in-stream-source-port+held in void))) port))
;; The port of a decoder.
(define (in-stream-text-port in)
  (let-values (((port held) (in-stream-source-port+held in refuse-empty-read))) port))
(define (refuse-empty-read) (io-throw "Underlying input stream returned zero bytes"))
(define (in-stream-source-port+held in none!)
  (let ((arr #f) (cap 0) (pos 0) (lim 0) (again? #f))
   ;; ready when a block is still here, or when the stream's own available says
   ;; more is — a PipedInputStream's queue, a socket's kernel count
   (values
   (port-probe! (port-probe!
    (make-custom-binary-input-port
     "stream-source"
     (lambda (bv start count)
       (when (fx=? pos lim)
         ;; grown only between refills, when the buffer holds nothing
         (let ((want (if (fx=? cap 0)
                         stream-source-initial
                         (fxmin stream-source-block (fx* cap 2)))))
           (when (fx>? want cap)
             (set! arr (na-byte-array want))
             (set! cap want)))
         (let ((n (jnum->exact (record-method-dispatch in "read"
                                 (list->cseq (list arr (->num 0) (->num cap)))))))
           (set! pos 0)
           (set! lim (if (fx>? n 0) n 0))
           (set! again? (and (fx<=? n 0) (read-gave-none? in n)))
           (when again? (none!))))
       (if (fx=? pos lim)
           0                                   ; the custom-port way of saying EOF
           (let ((n (fxmin count (fx- lim pos))))
             (ja-bytes->bv! arr pos bv start n)
             (set! pos (fx+ pos n))
             n)))
     #f #f
     ;; close reaches the wrapped stream, as InputStreamReader's does: a text
     ;; reader over a pipe that stopped here left the pipe open for good. Nothing
     ;; closes this port except a caller that owns the stream -- a copy or a
     ;; drain through it leaves it open.
     (lambda () (record-method-dispatch in "close" jolt-nil)))
    'ready (lambda ()
      (or (fx<? pos lim)
          (> (jnum->exact (record-method-dispatch in "available" jolt-nil)) 0))))
    'again (lambda () again?))
   (lambda () (fx- lim pos)))))
;; …and one dispatch that fills a caller-supplied range, for the pushback
;; port below, which asks the wrapped stream for exactly what its own buffer
;; wants rather than reading ahead of it. The count, or -1 at the end.
(define (stream-read-into! in bv start count)
  (let* ((arr (make-jolt-array (make-bytevector count 0) 'byte))
         (n (jnum->exact (record-method-dispatch in "read"
                           (list->cseq (list arr (->num 0) (->num count)))))))
    (cond ((fx>? n 0) (ja-bytes->bv! arr 0 bv start n) n)
          ((read-gave-none? in n) 0)
          (else -1))))
;; what is left of a port
(define (port-all-bytes port)
  (let ((bv (get-bytevector-all port)))
    (if (eof-object? bv) (make-bytevector 0) bv)))
;; BV into a reify/proxy OutputStream, through its write(byte[],int,int)
(define (user-out-stream-write! out bv)
  (record-method-dispatch out "write"
    (list->cseq (list (na-bv->bytearray bv) (->num 0) (->num (bytevector-length bv))))))
(reg-ctor! '("InputStreamReader" "java.io.InputStreamReader")
  (lambda (in . rest)
    ;; A Reader is already decoded characters, so there is nothing for an
    ;; InputStreamReader to decode and the JVM has no such constructor. Say so
    ;; here: the byte port below drives the wrapped stream's read(byte[],int,int),
    ;; which a Reader answers by writing CHARACTERS into the array, and the
    ;; failure then surfaces from whatever finally reads a char as a number --
    ;; far from the call that was actually wrong.
    (when (jolt-nil? in) (throw-jvm 'NullPointerException jolt-nil))
    (when (reader-jhost? in)
      (throw-jvm (quote IllegalArgumentException)
                 "InputStreamReader wraps an InputStream, not a Reader (it is already decoded)"))
    ;; (InputStreamReader. in decoder) decodes as the CharsetDecoder is set to:
    ;; REPORT, its default, refuses malformed input, where a charset replaces it.
    (let* ((decoder (and (pair? rest) (charset-decoder-jhost? (car rest)) (car rest)))
           (cs (cond (decoder (charset-name (decoder-charset decoder)))
                     ((and (pair? rest) (ctor-charset? (car rest)))
                      (charset-arg-name (car rest)))
                     (else "UTF-8"))))
      (stream-with-encoding!
        (stream-classed!
          (make-char-reader (charset-input-port (in-stream-text-port in) cs "InputStreamReader"
                                                (and decoder (decoder-reports-malformed? decoder)))
                            in)
          "java.io.InputStreamReader")
        cs))))
;; A byte port that hands each encoded block to the stream's OWN write method,
;; whatever kind of stream it is — a port-backed out-stream, a PrintStream, or a
;; proxy over one. Dispatching rather than writing to the stream's port directly
;; is what lets a proxy's override see the bytes; it also leaves the wrapped
;; stream open, where transcoding its port would close it (R6RS transcoded-port
;; takes ownership) and a later (.toString baos) would fail on a closed port.
(define (out-stream-sink-port out)
  (make-custom-binary-output-port
   "stream-sink"
   (lambda (bv start count)
     (when (jolt-nil? out)
       (throw-jvm 'NullPointerException
                  (jolt-null-invoke "java.io.OutputStream.write(byte[], int, int)" "this.out")))
     (let ((chunk (make-bytevector count)))
       (bytevector-copy! bv start chunk 0 count)
       ;; write(byte[],int,int), the overload the JVM's encoder calls — a
       ;; proxy's fn sees three arguments there, not one
       (record-method-dispatch out "write" (list->cseq (list (na-byte-array chunk) (->num 0) (->num count)))))
     count)
   #f #f (lambda () #f)))
;; ...holding 8192 bytes, as the JDK's StreamEncoder does, so an encoder that works in
;; smaller blocks does not cost the stream a write for each
(define (encoder-sink-port out)
  (parameterize ((custom-port-buffer-size 8192)) (out-stream-sink-port out)))
(reg-ctor! '("OutputStreamWriter" "java.io.OutputStreamWriter")
  (lambda (out . rest)
    ;; The mirror of InputStreamReader above: a Writer takes characters, so there
    ;; is nothing to encode and the JVM has no such constructor.
    (when (jolt-nil? out) (throw-jvm 'NullPointerException jolt-nil))
    (when (writer-jhost? out)
      (throw-jvm (quote IllegalArgumentException)
                 "OutputStreamWriter wraps an OutputStream, not a Writer (it already takes characters)"))
    ;; (OutputStreamWriter. out encoder): a CharsetEncoder reports what its
    ;; charset cannot hold, where a charset writes "?".
    (let* ((encoder (and (pair? rest) (charset-encoder-jhost? (car rest)) (car rest)))
           (cs (cond (encoder (charset-name (vector-ref (jhost-state encoder) 0)))
                     ((and (pair? rest) (ctor-charset? (car rest)))
                      (charset-arg-name (car rest)))
                     (else "UTF-8"))))
      (stream-with-encoding!
        (make-reporting-charset-writer (encoder-sink-port out) cs out #f (and encoder #t)
                                       "java.io.OutputStreamWriter")
        cs))))
;; BufferedOutputStream is its own stream, as on the JVM: (class x) is
;; BufferedOutputStream, and bytes written to it reach the wrapped stream through
;; that stream's own write when it flushes, closes or fills its 8192-byte buffer.
;; Slot 5 holds the wrapped stream, which flush and close then go on to. It used
;; to answer the wrapped stream itself (jolt-iad8f).
(define (out-stream-filter-inner self)
  (let ((st (jhost-state self)))
    (and (fx>? (vector-length st) 5) (vector-ref st 5))))
(define (make-buffered-out-stream inner . size)
  (let ((n (if (pair? size) (jnum->exact (car size)) 8192)))
    (when (<= n 0) (throw-jvm (quote IllegalArgumentException) "Buffer size <= 0"))
    (make-jstream "out-stream"
                  (vector (parameterize ((custom-port-buffer-size (fx+ n 1))) (out-stream-sink-port inner))
                          #f #f #f #f inner #f 'open #f "java.io.BufferedOutputStream" #f n)
                  (stream-lock-over inner))))
(for-each (lambda (n) (register-class-ctor! n make-buffered-out-stream))
          '("BufferedOutputStream" "java.io.BufferedOutputStream"))
;; COUNT characters of S from START on to the Writer W by the write a BufferedWriter
;; calls, write(char[], int, int), which is the one a Writer has to have. jolt's Writers
;; take the text as it is, and so does a program's that has no write of three arguments.
(define (writer-give! w s start count)
  (let ((text (substring s start (fx+ start count))))
    (record-method-dispatch w "write"
      (if (or (jhost? w) (not (obj-has-method? w "write" 3)))
          (jolt-list text)
          (jolt-list (na-char-array text) (->num 0) (->num count))))))
;; All of S to a program's Writer, in blocks of SIZE.
(define (writer-give-all! w s size)
  (let ((len (string-length s)))
    (let loop ((i 0))
      (when (fx<? i len)
        (let ((n (fxmin size (fx- len i))))
          (writer-give! w s i n)
          (loop (fx+ i n)))))))
;; A BufferedWriter is its own object, as on the JVM: it reports its class, and
;; what is written to it reaches the wrapped Writer when it flushes, closes or
;; fills its buffer. Over a jolt char-writer it writes into that writer's port,
;; which buffers already, and flush and close go on to the wrapped writer. Over
;; any other Writer (a StringWriter, *out*, a proxy, a BufferedWriter with a buffer of
;; its own) or with a size it has its own buffer, of 8192 characters like the JVM's,
;; which goes to the wrapped writer's write (char-writer-fill!).
(define (make-buffered-writer inner . size)
  (wrapped-stream inner "writer")
  (let ((sz (and (pair? size) (jolt-box-int (car size)))))
    (when (and sz (<= sz 0))
      (throw-jvm (quote IllegalArgumentException) "Buffer size <= 0"))
    (if (and (not sz) (char-writer? inner) (not (char-writer-size inner)))
        (char-writer-classed! (make-char-writer (char-writer-port inner) inner) "java.io.BufferedWriter")
        (let ((sz (or sz buffered-writer-size)))
          (make-jstream "char-writer"
            (vector (parameterize ((custom-port-buffer-size (fx+ sz 1)))
                      (make-custom-textual-output-port "buffered-writer"
                        (lambda (str start count)
                          (when (fx>? count 0) (writer-give! inner str start count))
                          count)
                        #f #f #f))
                    inner #f "java.io.BufferedWriter" sz)
            (stream-lock-over inner))))))
(define buffered-writer-size 8192)
(reg-ctor! '("BufferedWriter" "java.io.BufferedWriter")
  (case-lambda
    ((inner) (make-buffered-writer inner))
    ((inner sz) (make-buffered-writer inner sz))
    (_ (throw-no-ctor "java.io.BufferedWriter"))))
;; A BufferedReader is its own object over any Reader, jolt's or the program's:
;; the ported BufferedReader above, which reads ahead as the JDK's does.
(for-each (lambda (n)
            (register-class-ctor! n
              (lambda (inner . size)
                (wrapped-stream inner "in")
                (let ((size (map jnum->exact size)))
                  (when (and (pair? size) (<= (car size) 0))
                    (throw-jvm (quote IllegalArgumentException) "Buffer size <= 0"))
                  (if (or (user-reader? inner) (reader-jhost? inner))
                      (apply make-reader-adapter inner size)
                      inner)))))
          '("BufferedReader" "java.io.BufferedReader"))
;; --- java.io.BufferedInputStream over a stream that cannot seek ---------------
;; A port that seeks can rewind itself. Anything else (a proxy, a pipe, a socket,
;; a process's output) needs the bytes kept, which is what the JDK's class is for:
;; it marks whatever it wraps.
;;
;; Nearly every such stream is never marked, so it reads its source's port directly
;; and costs nothing. The first mark puts a replay port in its place: the source's
;; port stays underneath, so nothing it has buffered is lost.
;;
;; LOG holds the stream's bytes from BASE to END and POS is the next one to hand
;; out. With no mark, each refill replaces the block. With a mark, refills append,
;; until the kept bytes reach the limit and need another refill, when the JDK drops
;; the mark: a stream that marks and never resets costs a bound, not the whole body.
;;
;; A later mark can land inside what the port has already taken from LOG. That is
;; safe because the port refills only when its buffer is empty, so everything it
;; holds came from the block now in LOG.
(define buffered-block-size 8192)
(define (port-seeks? p)
  ;; by trying: a port over a socket answers #t to both predicates and then raises
  ;; ESPIPE from port-position (port-remaining)
  (and (port? p)
       (or (byte-array-port? p)
           (and (port-has-port-position? p)
                (port-has-set-port-position!? p)
                (guard (_ (#t #f)) (port-position p) #t)))))
;; WRAPPED is the stream closed with this one, SOURCE-SLOT the port slot it is read
;; through; SOURCE-AVAILABLE counts what the source's port holds and what is behind it.
(define (make-replay-in-stream wrapped source-slot source-available)
  (let ((log (make-bytevector 0)) (base 0) (end 0) (pos 0) (mark-at #f) (limit 0)
        (replay-port #f) (self #f))
    (define (refill! src)
      (when (and mark-at (>= (- end mark-at) limit)) (set! mark-at #f))
      (unless mark-at (set! base end))
      (let ((want (if mark-at
                      (min buffered-block-size (- limit (- end mark-at)))
                      buffered-block-size))
            (held (- end base)))
        (when (> (+ held want) (bytevector-length log))
          (let ((grown (make-bytevector (max (+ held want) (* 2 (bytevector-length log))))))
            (bytevector-copy! log 0 grown 0 held)
            (set! log grown)))
        (when (eq? src jolt-stdin-port-memo) (jolt-stdin-about-to-read src))
        (let ((n (get-bytevector-some! src log held want)))
          (unless (eof-object? n) (set! end (+ end n))))))
    (define (open-replay-port! src)
      (set! replay-port
        (port-probe! (port-probe!
         (make-custom-binary-input-port
          "buffered-stream"
          (lambda (bv start count)
            (when (= pos end) (refill! src))
            (let ((n (min count (- end pos))))
              (bytevector-copy! log (- pos base) bv start n)
              (set! pos (+ pos n))
              n))
          (lambda () pos)
          (lambda (at) (set! pos at))
          #f)
         'ready (lambda () (or (< pos end) (> (source-available) 0))))
         'again (lambda () (port-again? src))))
      (vector-set! (jhost-state self) 0 replay-port))
    (set! self
      (make-in-stream-over wrapped source-slot
        (lambda (op arg)
          (case op
            ((mark)
             (unless replay-port (open-replay-port! (in-stream-port self)))
             (let ((at (port-position replay-port)))
               (bytevector-copy! log (- at base) log 0 (- end at))
               (set! base at)
               (set! mark-at at)
               (set! limit (max arg buffered-block-size))))
            ((reset)
             (unless mark-at (io-throw "Resetting to invalid mark"))
             (set-port-position! replay-port mark-at))
            ((available)
             (+ (if replay-port (+ (port-buffered replay-port) (- end pos)) 0)
                (source-available)))))
        0))
    self))
;; Over a port that seeks, that port is marked and rewound where it is.
(define (make-buffered-in-stream inner . size)
  (define (inner-available)
    (jnum->exact (record-method-dispatch inner "available" jolt-nil)))
  (when (and (pair? size) (<= (jnum->exact (car size)) 0))
    (throw-jvm 'IllegalArgumentException "Buffer size <= 0"))
  (cond
    ((and (in-stream? inner) (not (bais-oob inner)))
     (let ((p (vector-ref (jhost-state inner) 0)))
       (stream-classed!
         (if (port-seeks? p)
             (make-in-stream-over inner p #t #f)
             (make-replay-in-stream inner p inner-available))
         "java.io.BufferedInputStream")))
    ((or (user-in-stream? inner) (and (in-stream? inner) (bais-oob inner)))
     (let-values (((src block-held) (in-stream-source-port+held inner void)))
       (stream-classed!
         (make-replay-in-stream inner src
           (lambda () (+ (port-buffered src) (block-held) (inner-available))))
         "java.io.BufferedInputStream")))
    ((jolt-nil? inner) (make-null-buffered-in-stream))
    (else inner)))
(reg-ctor! '("BufferedInputStream" "java.io.BufferedInputStream") make-buffered-in-stream)
;; A BufferedInputStream over nil has a buffer and nothing to fill it from: a read
;; looks at its arguments, then says "Stream closed", as each call that would reach
;; the wrapped stream does.
(define (make-null-buffered-in-stream)
  (let* ((closed (lambda _ (io-throw "Stream closed")))
         (check void)
         (self (make-ops-in-stream jolt-nil closed buffered-block-size closed (lambda () (set! check closed))
                                   (lambda () (check)) "java.io.BufferedInputStream")))
    (vector-set! (jhost-state self) 1
                 (lambda (op arg) (when (eq? op 'reset) (check) (io-throw "Resetting to invalid mark"))))
    self))
;; InputStream.nullInputStream and OutputStream.nullOutputStream
(define (null-stream-gate)
  (let ((open? #t))
    (values (lambda () (unless open? (io-throw "Stream closed")))
            (lambda () (set! open? #f)))))
(define (make-null-in-stream)
  (let-values (((check close) (null-stream-gate)))
    (make-ops-in-stream jolt-nil (lambda (bv start n) (check) -1) 1 (lambda () (check) 0) close void
                        "java.io.InputStream$1")))
(define (make-null-out-stream)
  (stream-classed!
    (make-out-stream (make-custom-binary-output-port "null" (lambda (bv start n) n) #f #f #f))
    null-out-stream-class))
(register-class-statics! "java.io.InputStream" (list (cons "nullInputStream" make-null-in-stream)))
(register-class-statics! "java.io.OutputStream" (list (cons "nullOutputStream" make-null-out-stream)))

;; --- java.io.PushbackInputStream ---------------------------------------------
;; An InputStream whose next bytes can be put back (bencode reads one byte to
;; classify a token and unreads it when it opens a netstring, which is how
;; babashka.pods and nrepl talk to a process). It is an in-stream like every
;; other: its port is a custom binary port that pulls each block through the
;; wrapped stream's OWN read — a proxy's override, a process or socket stream's
;; own read — and unread writes the bytes into the front of THAT port's buffer.
;; The port is the one place every reader of a stream goes: read / readAllBytes
;; / skip here, slurp, io/copy, an InputStreamReader over it, read-line over a
;; System/in it was setIn as. So a byte put back is the next byte for all of
;; them by construction, where a prefix buffer of its own would be honoured only
;; by the sites it was threaded through.
;;
;; pushback state #(inner capacity pb-end): capacity is the JVM's fixed buffer
;; size (unread past it is "Push back buffer is full"); pb-end the port-buffer
;; index where the pushed-back region ends, so the bytes still pending are
;; pb-end - index, and reading them back frees their room. A refill starts the
;; buffer over, and clears it.
(define (in-stream-pushback x)
  (let ((st (and (jhost? x) (jhost-state x))))
    (and (vector? st) (fx>? (vector-length st) 4) (vector-ref st 4))))
(define (pushback-inner pb) (vector-ref pb 0))
(define (pushback-pending pb port)
  (max 0 (fx- (vector-ref pb 2) (port-input-index port))))
(define (make-pushback-in-stream inner . rest)
  ;; A Reader is already decoded characters — the same guard InputStreamReader
  ;; makes, for the same reason: the byte port drives the wrapped value's
  ;; read(byte[],int,int), which a Reader answers with characters, and the
  ;; failure would surface from whatever finally reads a char as a number.
  (when (reader-jhost? inner)
    (throw-jvm (quote IllegalArgumentException)
               "PushbackInputStream wraps an InputStream, not a Reader (it is already decoded)"))
  (let ((capacity (if (pair? rest) (jnum->exact (car rest)) 1)))
    (when (<= capacity 0) (throw-jvm (quote IllegalArgumentException) "size <= 0"))
    (let* ((pb (vector inner capacity 0))
           (again? #f)
           ;; one over nil is closed already, as the JDK's ensureOpen has it
           (port (if (jolt-nil? inner) closed-byte-port (port-probe! (make-custom-binary-input-port
                  "pushback-source"
                  (lambda (bv start count)
                    (vector-set! pb 2 0)        ; drained: nothing pushed back is pending
                    (let ((n (stream-read-into! inner bv start count)))
                      (set! again? (fx=? n 0))
                      (fxmax n 0)))
                  #f #f
                  ;; close reaches the wrapped stream, as FilterInputStream's does
                  (lambda () (record-method-dispatch inner "close" jolt-nil)))
                  'again (lambda () again?)))))
      (stream-classed! (make-jstream "in-stream" (vector port #f 0 #f pb) (stream-lock-over inner))
                       "java.io.PushbackInputStream"))))
(reg-ctor! '("PushbackInputStream" "java.io.PushbackInputStream") make-pushback-in-stream)

;; SequenceInputStream over two streams or an Enumeration of them: each is read
;; to its end, then closed and the next one taken, as the JDK's nextStream
;; does, so an empty stream in the middle is skipped rather than ending the
;; whole. close closes the current stream and every one not reached yet, past one
;; whose close throws an IOException: the first of those is raised at the end, with
;; the others suppressed in it.
(define (make-sequence-in-stream . args)
  (let* ((two? (fx=? (length args) 2))
         (next (lambda ()
                 (let ((s (cond ((not two?)
                                 (and (jolt-truthy? (record-method-dispatch (car args) "hasMoreElements" jolt-nil))
                                      (record-method-dispatch (car args) "nextElement" jolt-nil)))
                                ((null? args) #f)
                                (else (let ((s (car args))) (set! args (cdr args)) s)))))
                   (when (jolt-nil? s) (throw-jvm 'NullPointerException jolt-nil))
                   s)))
         (cur (next)))
    (define (advance!)
      (record-method-dispatch cur "close" jolt-nil)
      (set! cur (next)))
    (define (close-all!)
      (let loop ((failed #f))
        (if cur
            (let ((failed (jolt-catch-when (e ((raised-io-exception e)
                                               (when failed (suppress-in! failed e))
                                               (or failed e)))
                            (record-method-dispatch cur "close" jolt-nil)
                            failed)))
              (set! cur (next))
              (loop failed))
            (when failed (raise failed)))))
    (make-jstream "in-stream"
      (vector (make-custom-binary-input-port
               "sequence-source"
               (lambda (bv start count)
                 (let loop ()
                   (if (not cur)
                       0
                       (let ((n (stream-read-into! cur bv start count)))
                         (if (fx>? n 0) n (begin (advance!) (loop)))))))
               #f #f close-all!)
              #f 0 #f #f #f
              (lambda (op) (if (eq? op 'close) (close-all!) cur)))
      (new-program-lock))))
;; ('close) closes the streams that are left; ('current) is the one being read, #f
;; when there is none.
(define (in-stream-sequence x)
  (let ((st (and (jhost? x) (jhost-state x))))
    (and (vector? st) (fx>? (vector-length st) 6) (vector-ref st 6))))
(reg-ctor! '("SequenceInputStream" "java.io.SequenceInputStream") make-sequence-in-stream)

;; unread(int) | unread(byte[]) | unread(byte[] off len). The int is the byte's
;; low 8 bits — bencode hands back the SIGNED value read-byte narrowed to — and
;; a byte[]'s elements are signed too, so both go in as their u8 view.
(define (in-stream-unread! self b rest)
  (let* ((port (in-stream-live-port self))
         (bytes (cond
                  ((number? b) (let ((bv (make-bytevector 1)))
                                 (bytevector-u8-set! bv 0 (bitwise-and (jnum->exact b) #xff))
                                 bv))
                  ((and (jolt-array? b) (eq? (jolt-array-kind b) 'byte))
                   (let* ((bv (na-bytearray->bv b))
                          (off (if (>= (length rest) 2) (jnum->exact (car rest)) 0))
                          (len (if (>= (length rest) 2) (jnum->exact (cadr rest)) (bytevector-length bv))))
                     (when (or (< off 0) (< len 0) (> (+ off len) (bytevector-length bv)))
                       (throw-jvm (quote IndexOutOfBoundsException) "unread range"))
                     (let ((out (make-bytevector len)))
                       (bytevector-copy! bv off out 0 len)
                       out)))
                  (else (throw-jvm (quote IllegalArgumentException)
                                   "PushbackInputStream/unread: expects an int or a byte[]")))))
    (pushback-prepend! (in-stream-pushback self) port bytes)
    jolt-nil))

;; Put BYTES in front of the port's unread bytes. When the buffer has that much
;; room before its index — the bytes just read are still there — back the index
;; up and write over them; otherwise rebuild the buffer as the bytes followed by
;; what is still unread, no smaller than the block the port was reading in, so a
;; byte-at-a-time reader keeps pulling whole blocks from the wrapped stream.
(define (pushback-prepend! pb port bytes)
  (let* ((n (bytevector-length bytes))
         (idx (port-input-index port))
         (size (port-input-size port))
         (pending (pushback-pending pb port)))
    (when (fx>? (fx+ pending n) (vector-ref pb 1))
      (io-throw "Push back buffer is full"))
    (if (fx>=? idx n)
        (let ((at (fx- idx n)))
          (bytevector-copy! bytes 0 (port-input-buffer port) at n)
          (set-port-input-index! port at)
          (vector-set! pb 2 (fx+ idx pending)))
        (let* ((rest (fx- size idx))
               (buf (port-input-buffer port))
               (nb (make-bytevector (fxmax (bytevector-length buf) (fx+ n rest)))))
          (bytevector-copy! bytes 0 nb 0 n)
          (bytevector-copy! buf idx nb n rest)
          (set-port-input-buffer! port nb)
          (set-port-input-index! port 0)
          (set-port-input-size! port (fx+ n rest))
          (vector-set! pb 2 (fx+ n pending))))))

;; read(byte[] …) for any in-stream: what the port has, or one read from the
;; source when it has nothing (get-bytevector-some!). A pushback stream adds the
;; JVM's rule for the pushed-back bytes: they come first, and when they fall
;; short of LEN the wrapped stream is read ONCE for the rest — so a caller that
;; put a header back and asks for header + body in one read gets both, as it
;; does on the JVM, instead of the header alone.
;; START, not always 0: read(byte[] …) fills the caller's array's own backing in
;; place where it can (the byte-array arm above), so the destination offset is
;; the caller's off and not a scratch buffer's zero.
(define (in-stream-read-some! self port bv start len)
  (let ((pb (in-stream-pushback self)))
    (if (and pb (fx>? (pushback-pending pb port) 0))
        (let ((n (get-bytevector-some! port bv start len)))
          (if (or (eof-object? n) (fx>=? n len))
              n
              (let ((more (get-bytevector-some! port bv (fx+ start n) (fx- len n))))
                (if (eof-object? more) n (fx+ n more)))))
        (get-bytevector-some! port bv start len))))

;; --- integration: slurp / line-seq / with-open ------------------------------
;; a char-reader joins the reader-jhost set (drain-reader / line-seq read it via
;; its .read method).
(let ((prev reader-jhost?))
  (set! reader-jhost? (lambda (x) (or (char-reader? x) (reader-adapter? x) (piped-reader? x) (char-array-reader? x) (prev x)))))

;; Drain a char-reader in BLOCKS.
;;
;; drain-reader's general arm (drain-reader-by-dispatch) asks for one character
;; at a time through record-method-dispatch — which finds the method table by
;; hashing the jhost's tag and the handler by hashing the method NAME, per
;; character — and conses each one onto a list to reverse and list->string at
;; the end. That is what every stream-backed (read rdr) paid: reading one form
;; out of a file through PushbackReader(InputStreamReader(FileInputStream))
;; measured ~70x slower than slurp + read-string over the same 332 files
;; (3909 ms vs 52 ms), and jolt was FASTER than babashka on the string form.
;;
;; Nothing about the buffering changes: the general arm drained the whole
;; reader too, and host-reader-read refills the pushback reader with the
;; unconsumed tail as a StringReader, so every subsequent read already took the
;; string cursor. Only the first drain was slow, and only because of how it
;; asked for the characters.
(define (char-reader-drain self)
  (char-reader-live! self)
  (let ((out (open-output-string))
        (port (char-reader-port self)))
    ;; the pending \r that char-reader-line may have left sits ABOVE the port
    (when (char-reader-pending-lf? self)
      (let ((c (char-reader-get-char self)))
        (unless (eof-object? c) (write-char c out))))
    ;; The scratch GROWS from small rather than starting at the block size.
    ;; Draining is what slurp and line-seq do, and most of those calls are small
    ;; files — a config, a fixture, a source file. Forcing a 64 KB allocation on
    ;; every one of them cost more than the per-character loop it replaced on a
    ;; suite that reads many small files (a 900 ms group of kmet namespaces went
    ;; to 1.8 s). Doubling on each full fill reaches the block size after a few
    ;; iterations, so large files pay a handful of extra rounds and small ones
    ;; allocate what they actually use.
    (let loop ((cap char-reader-scratch-initial))
      (let* ((s (char-reader-scratch self cap))
             (n (get-string-n! port s 0 cap)))
        (if (or (eof-object? n) (fx=? n 0))
            (get-output-string out)
            (begin
              (put-string out s 0 n)
              (loop (if (fx=? n cap)
                        (fxmin (fx* cap 2) char-reader-block-size)
                        cap))))))))

;; A form read through a pushback reader with nothing pushed back. The
;; adapter over a StringReader can take its buffered prefix and the remaining
;; string together. The file reader already has a block drain. In both cases
;; skip counting the whole input only to restore the counters before parsing.
;; Keep .read dispatch for overrides and for marks that must record each fill.
(define pbr-stock-read (host-method-ref "pushback-reader" "read"))
(define ra-stock-read (host-method-ref "reader-adapter" "read"))
(define sr-stock-read (host-method-ref "string-reader" "read"))
(define cr-stock-read (host-method-ref "char-reader" "read"))
(define (pbr-bulk-source? r w)
  (and (not (fx=? (caar method-dispatch-arms) arm-priority-user-override))
       (eq? (host-method-ref (jhost-tag r) "read") pbr-stock-read)
       (cond
         ((char-reader? w)
          (and (not (char-reader-buffered? w))
               (eq? (host-method-ref "char-reader" "read") cr-stock-read)))
         ((reader-adapter? w)
          (let ((inner (reader-adapter-inner w)))
            (and (< (vector-ref (jhost-state w) 5) 0)
                 (string-reader-jhost? inner)
                 (vector-ref (jhost-state inner) 0) ; still open, even if w has buffered text
                 (eq? (host-method-ref "reader-adapter" "read") ra-stock-read)
                 (eq? (host-method-ref "string-reader" "read") sr-stock-read))))
         (else #f))))
(define (pbr-drain-form r st)
  (let ((w (vector-ref st 0)))
    (if (pbr-bulk-source? r w)
        (begin
          (pbr-open! st)
          (drain-reader w))
        (if (pbr-stock-lines? r) (pbr-drain-raw r) (drain-reader-by-dispatch r)))))
;; A line-numbering reader's rest as a bulk read reads it, one character of its
;; reader at a time.
(define (pbr-stock-lines? r)
  (and (vector-ref (jhost-state r) 2)
       (eq? (host-method-ref (jhost-tag r) "read") pbr-stock-read)))
(define (pbr-drain-raw r)
  (let ((st (jhost-state r)) (out (open-output-string)))
    (pbr-open! st)
    (put-string out (pbr-pushed-string r))
    (vector-set! st 1 '())
    (let loop ()
      (let* ((c (pbr-next st #t)) (n (and (number? c) (jnum->exact c))))
        (if (or (not n) (< n 0))
            (begin (pbr-end-line! st) (get-output-string out))
            (begin (write-char (integer->char n) out) (loop)))))))

;; …and route drain-reader through it, for a bare char-reader and for the
;; PushbackReader-over-one that (read rdr) actually hands us, as io.ss's arm over a
;; string-reader does. Over anything else, or with a mark to keep, a line-numbering
;; one is drained by pbr-drain-raw.
(let ((prev drain-reader))
  (define (drain r)
    (cond
      ((char-reader? r) (char-reader-drain r))
      ((and (jhost? r) (pushback-reader-tag? (jhost-tag r))
            (char-reader? (vector-ref (jhost-state r) 0)))
       (pbr-rest! r (char-reader-drain (vector-ref (jhost-state r) 0))))
      ((and (jhost? r) (pushback-reader-tag? (jhost-tag r))
            (not (string-reader-jhost? (vector-ref (jhost-state r) 0)))
            (pbr-stock-lines? r))
       (pbr-drain-raw r))
      ((piped-reader? r) (piped-reader-drain r))
      (else (prev r))))
  (set! drain-reader (lambda (r) (call-with-stream r (lambda () (drain r))))))

;; What is left of a byte stream.
(define (in-stream-drain self)
  (stream-call self #f (port-all-bytes (in-stream-live-port (in-stream-reading-on self)))))
;; slurp a char-reader (drain chars) or a byte in-stream (drain bytes -> decode).
;; slurp is a with-open over a reader on the JVM, so a stream or reader handed
;; to it is closed once read, or when reading it throws.
(define (slurp-closes? src)
  (or (in-stream? src) (user-in-stream? src) (char-reader? src) (reader-adapter? src)
      (user-reader? src) (reader-jhost? src)))
(let* ((prev jolt-slurp)
       (slurp-source
        (lambda (src . opts)
          (cond
            ((char-reader? src) (drain-reader src))
            ((reader-adapter? src) (drain-reader src))
            ((piped-reader? src) (drain-reader src))
            ;; IOFactory's char[]: a CharArrayReader over it
            ((and (jolt-array? src) (eq? (jolt-array-kind src) 'char)) (char-array->string src))
            ((in-stream? src)
             (let ((bv (in-stream-drain src)))
               (when (in-stream-again? src) (refuse-empty-read))
               (decode-bytevector bv (slurp-encoding opts))))
            ;; a reify/proxy InputStream: its bytes through its own read, as the
            ;; JVM's InputStreamReader reads it; a reify/proxy Reader: through
            ;; the same adapter io/reader hands back for one
            ((user-in-stream? src) (decode-bytevector (port-all-bytes (in-stream-text-port src)) (slurp-encoding opts)))
            ((user-reader? src) (drain-reader (make-reader-adapter src)))
            ;; a type extended with IOFactory: slurp is a drain of io/reader on
            ;; the JVM, so it reads through the extension's reader (closed by
            ;; the reader arm of this slurp)
            ((jio-extension src "make-reader") (jolt-slurp (apply jolt-io-reader src opts)))
            (else (apply prev src opts))))))
  (set! jolt-slurp
        (lambda (src . opts)
          (if (slurp-closes? src)
              (with-closeable src (lambda (src) (apply slurp-source src opts)))
              (apply slurp-source src opts))))
  (def-var! "clojure.core" "slurp" jolt-slurp))

;; spit to a stream or writer writes INTO it and closes it, as on the JVM where
;; spit wraps the target in a writer under with-open. jolt rendered the target as
;; a path, so (spit an-output-stream "x") silently created a file literally named
;; "#object[java.io.OutputStream]" and the stream stayed empty.
(define (spit-encode-bytes text opts)
  (let ((enc (io-encoding opts)))
    (if (io-utf8? enc) (string->utf8 text) (charset-encode-bv text enc))))
;; How text goes into an open TARGET, or #f when it names something to open.
(define (spit-writer target opts)
  (cond
    ((out-stream? target)
     (lambda (text) (out-stream-write-bytes! target (spit-encode-bytes text opts))))
    ((char-writer? target)
     (lambda (text) (char-writer-put! target text 'text)))
    ;; a reify/proxy OutputStream takes the encoded bytes through its
    ;; write(byte[],int,int), the way the JVM's OutputStreamWriter hands them over
    ((user-out-stream? target)
     (lambda (text)
       (user-out-stream-write! target (spit-encode-bytes text opts))
       (record-method-dispatch target "flush" jolt-nil)))
    ;; the rest are Writers; a program's gets what the BufferedWriter around it would
    ;; hand on
    ((user-writer? target) (lambda (text) (writer-give-all! target text buffered-writer-size)))
    ((and (jhost? target) (text-sink-tag? (jhost-tag target)))
     (lambda (text) (record-method-dispatch target "write" (jolt-list text))))
    (else #f)))
(let ((prev jolt-spit))
  (set! jolt-spit
        (lambda (target content . opts)
          (cond
            ((spit-writer target opts)
             => (lambda (write!)
                  (io-opts-check! opts)
                  (body-then-close (lambda () (write! (jolt-str-piece content)))
                                   (lambda () (jolt-close target)))))
            ;; a type extended with IOFactory: spit writes through io/writer on
            ;; the JVM, so through the extension's writer, which the writer arms
            ;; above close
            ((jio-extension target "make-writer")
             (jolt-spit (apply jolt-io-writer target opts) content))
            (else (apply prev target content opts)))))
  (def-var! "clojure.core" "spit" jolt-spit))

;; with-open closes a host object through its .close method: any jhost whose
;; class registers one (the streams and readers here, a ZipFile, a socket) is
;; Closeable.
(define (host-closeable? x)
  (cond ((jhost? x) (host-method-ref (jhost-tag x) "close"))
        ;; a reify/proxy whose close is the one its class supplies
        ;; (InputStream's and OutputStream's do nothing)
        ((jreify? x) (or (abstract-class-method x "close") (host-closeable? (jreify-delegate x))))
        (else #f)))
(let ((prev jolt-close))
  (set! jolt-close
        (lambda (x)
          (if (host-closeable? x)
              (begin (record-method-dispatch x "close" jolt-nil) jolt-nil)
              (prev x))))
  (def-var! "clojure.core" "__close" jolt-close))

;; --- clojure.java.io: byte streams + copy / make-parents / delete-file -------
;; input-stream/output-stream now yield real byte streams (were char reader/writer).
;; the file branches announce themselves to the AOT cache (io-note-file-read!,
;; io.ss): opening a resource for reading at compile time is a read like a slurp.
(define (jio-open-in-file p . given)   ; GIVEN: the caller's spelling, for the message
  (io-note-file-read! p)
  ;; The one funnel for io/input-stream's file arms -- a path, an io/file, a
  ;; file: URL -- and it opened unguarded, so a missing path came back carrying
  ;; Chez's own wording where every FileInputStream above reports the JVM's.
  (open-path-guarded (if (pair? given) (car given) p) p
    (lambda (rp) (make-in-stream (open-file-input-port rp (file-options) (buffer-mode block))))))
;; Both take io.clj's options. A byte stream has no charset, so :encoding is
;; accepted and has nothing to do, as on the JVM; :append opens the output file
;; without truncating it.
;; A java.net.Socket (jolt.socket builds it as a host tagged-table carrying its
;; :class): io.clj's IOFactory opens a socket's own streams, so io/reader,
;; io/writer, io/input-stream and io/output-stream all take one.
(define socket-class-key (keyword #f "class"))
(define (socket-value? x)
  (and (htable? x)
       (let ((c (jolt-ref-get x socket-class-key)))
         (and (string? c) (jch-isa? c "java.net.Socket")))))
(define (socket-stream x getter) (record-method-dispatch x getter jolt-nil))
;; What io/input-stream opens over a file or bytes is, on the JVM, a
;; BufferedInputStream, so mark/reset work on it; these streams' ports seek, so
;; they are made markable the way the BufferedInputStream ctor makes them.
(define (jio-open-in-file-buffered fs-path given)
  (jio-buffered-in (make-in-stream-markable (in-stream-port (jio-open-in-file fs-path given)))))
(define (jio-buffered-in s) (stream-classed! (no-mark-yet! s) "java.io.BufferedInputStream"))
;; An IOFactory impl that extend registered for X's type or an inherited host
;; tag. The io fns dispatch on the source themselves, so each calls this only
;; where it would otherwise raise "Cannot open". The impl takes OPTS as a map.
(define jio-factory-key "clojure.java.io/IOFactory")
(define (jio-extension x method) (find-tags-method (value-host-tags x) jio-factory-key method))
(define (jio-extended x method opts otherwise)
  (let ((f (jio-extension x method)))
    (if f (f x (jolt-hash-map-build opts)) (otherwise))))
;; Any InputStream but a BufferedInputStream is wrapped in one, as the JVM's
;; make-input-stream does.
(define buffered-in-sym (jolt-symbol #f "java.io.BufferedInputStream"))
(define (jio-input-stream x . opts)
  (io-opts-check! opts)
  (cond ((or (in-stream? x) (user-in-stream? x))
         (if (jolt-truthy? (instance-check buffered-in-sym x)) x (make-buffered-in-stream x)))
        ((jfile? x) (jio-open-in-file-buffered (jfile-fs x) (jfile-path x)))
        ((or (bytevector? x) (and (jolt-array? x) (eq? (jolt-array-kind x) 'byte)))
         (jio-buffered-in (make-in-stream-markable (open-bytevector-input-port (src-bytevector x)))))
        ((uri-jhost? x) (apply jio-input-stream (uri->url x) opts))
        ((and (jhost? x) (string=? (jhost-tag x) "url"))
         (if (string=? (url-protocol (url-spec x)) "file")
             (let ((up (file-url->path (url-spec x)))) (jio-open-in-file-buffered up up))
             (make-buffered-in-stream (url-open-stream x))))
        ;; io/resource's answer for a resource baked into a built binary — a
        ;; java.net.URL with an openStream (io.ss embedded-res). Without this arm
        ;; (io/input-stream (io/resource "baked.txt")) threw in a built binary
        ;; while the same call on a file: URL worked. The content is the source
        ;; string or a bytevector, whichever the embed stored.
        ((embedded-res? x)
         (jio-buffered-in (make-in-stream-markable (open-bytevector-input-port (embedded-res-bytes x)))))
        ;; an entry inside a jar on the roots streams out of the archive (io.ss)
        ((jar-path? x) (make-buffered-in-stream (jar-path-stream x)))
        ((string? x) (jio-open-in-file-buffered (io-source-path x) (if (file-url-string? x) (file-url->path x) x)))
        ((socket-value? x) (socket-stream x "getInputStream"))
        (else (jio-extended x "make-input-stream" opts
                (lambda ()
                  (throw-jvm (quote IllegalArgumentException) (string-append "Cannot open <" (jolt-pr-readable x) "> as an InputStream.")))))))
;; Any OutputStream but a BufferedOutputStream is wrapped in one, as the JVM's
;; make-output-stream does; the bytes reach it at a flush or close.
(define buffered-out-sym (jolt-symbol #f "java.io.BufferedOutputStream"))
(define (jio-output-stream x . rest)
  (io-opts-check! rest)
  (cond ((or (out-stream? x) (print-stream? x) (user-out-stream? x))
         (if (jolt-truthy? (instance-check buffered-out-sym x)) x (make-buffered-out-stream x)))
        ;; a "file:" string is the URL's file, as it is for the read side
        ((and (string? x) (file-url-string? x)) (apply jio-output-stream (file-url->path x) rest))
        ((or (jfile? x) (string? x))
         (let ((append? (io-append? rest)))
           ;; through the same classifier every read-side opener uses: this
           ;; opened bare, so a directory came back as Chez's "is a directory"
           ;; inside a java.io.IOException where the JVM raises
           ;; FileNotFoundException, and a missing parent carried Chez's wording
           ;; inside the right class (jolt-g81).
           (open-path-guarded (file-path-of x) (path-of x)
             (lambda (p)
               (stream-classed!
                 (make-buffered-port-stream (open-file-output-port p
                                    (if append? (file-options no-fail no-truncate append) (file-options no-fail))
                                    (buffer-mode block)))
                 "java.io.BufferedOutputStream")))))
        ;; a file: URL writes its target, any other protocol raises (io.ss).
        ((url-jhost? x) (apply jio-output-stream (url-write-path x) rest))
        ((uri-jhost? x) (apply jio-output-stream (uri->url x) rest))
        ;; *out* and *err* take bytes too, and pass through. The JVM refuses them with
        ;; every other Writer (test/conformance/known-divergences.edn).
        ((and (jhost? x) (string=? (jhost-tag x) "port-writer")) x)
        ((socket-value? x) (socket-stream x "getOutputStream"))
        (else (jio-extended x "make-output-stream" rest
                (lambda ()
                  (throw-jvm (quote IllegalArgumentException) (string-append "Cannot open <" (jolt-pr-readable x) "> as an OutputStream.")))))))
(def-var! "clojure.java.io" "input-stream" jio-input-stream)
(def-var! "clojure.java.io" "output-stream" jio-output-stream)

;; io/reader and io/writer over a BYTE stream are an InputStreamReader and an
;; OutputStreamWriter on the JVM: the bytes, decoded / encoded. io.ss's coercions
;; predate the byte streams in this file and knew neither, so (io/reader
;; System/in) — the ordinary ported way to read stdin — and (io/writer
;; (FileOutputStream. f)) both raised "Cannot open <…> as a Reader/Writer".
;; A value that is already a reader/writer passes through, as io/reader and
;; io/writer do for every other reader/writer.
(let ((prev jolt-io-reader))
  (set! jolt-io-reader
        (lambda (x . opts)
          (io-opts-check! opts)
          (let ((enc (io-encoding opts)))
          ;; what io/reader opens is a BufferedReader on the JVM, and a Reader
          ;; that is not one already is wrapped in one (make-reader)
          (jio-buffered-reader x
          (cond
            ((char-reader? x)
             (if (and (stream-class x) (not (jch-isa? (stream-class x) "java.io.BufferedReader")))
                 (make-reader-adapter x)
                 x))
            ((reader-adapter? x) x)
            ((and (reader-jhost? x)
                  (not (and (string=? (jhost-tag x) "string-reader") (string-reader-buffered? x))))
             (make-reader-adapter x))
            ((char-array-arg? x) (make-reader-adapter (make-char-array-reader x 0 #f)))
            ((in-stream? x) (make-char-reader (charset-input-port (in-stream-text-port x) enc "reader") x))
            ;; a byte[] is a ByteArrayInputStream decoded as UTF-8 on the JVM.
            ;; It used to fall through to the seq arm in io.ss and read as the
            ;; TEXT of its element values, so (line-seq (io/reader (.getBytes
            ;; "a\nb"))) answered ("971098").
            ((and (jolt-array? x) (eq? (jolt-array-kind x) 'byte))
             (make-char-reader (charset-input-port (open-bytevector-input-port (src-bytevector x)) enc "reader")))
            ;; a java.io.InputStream the caller wrote: decoded through its own
            ;; read, the way the in-stream arm above decodes jolt's
            ((user-in-stream? x) (make-char-reader (charset-input-port (in-stream-text-port x) enc "reader") x))
            ;; a java.io.Reader the caller wrote: io/reader wraps a non-buffered
            ;; Reader in a BufferedReader on the JVM, and that is what the adapter
            ;; is. Without this arm io/reader refused every reify/proxy Reader.
            ((user-reader? x) (make-reader-adapter x))
            ;; Any other charset reads a byte source -- a file, a path, a URL, a
            ;; jar entry, an embedded resource -- through the stream
            ;; io/input-stream opens on it, the JVM's make-reader. The arms below
            ;; and io.ss's are text, read as UTF-8.
            ((and (not (io-utf8? enc))
                  (or (jfile? x) (string? x) (url-jhost? x) (embedded-res? x)))
             (let ((in (jio-input-stream x)))
               (make-char-reader (guard (e (#t (jolt-close in) (raise e)))
                                   (charset-input-port (stream-byte-port in) enc "reader"))
                                 in)))
            ;; A FILE is STREAMED, not slurped.  io.ss's file and path arms answer
            ;; a StringReader over the whole content, which is right for a file
            ;; sitting still and wrong for one that is not: the content had to be
            ;; read before the reader existed, so .readLine and line-seq over a
            ;; FIFO, a tailed log or a device could not return until EOF.  Against
            ;; a pipe held open for 3s, (.readLine (io/reader path)) took 3002 ms
            ;; where the JVM took 6 (jolt-0nk).  The JVM hands back a
            ;; BufferedReader over a FileReader and reads on demand; a char-reader
            ;; over the file's own port is exactly that, and is already what
            ;; (FileReader. path) builds a few hundred lines up.
            ;;
            ;; Only a real on-disk file takes this path.  A jar entry has to be
            ;; inflated out of its archive and an embedded resource is already in
            ;; memory, so both keep io.ss's StringReader arms — there is no port to
            ;; stream from.  slurp is unaffected either way: jolt-slurp answers a
            ;; UTF-8 path through slurp-path and never builds a reader at all.
            ((and (jfile? x) (not (jar-path? (jfile-fs x))))
             (jio-file-char-reader (jfile-fs x) (jfile-path x)))
            ((and (string? x) (not (jar-path? (io-source-path x))))
             (jio-file-char-reader (io-source-path x) (if (file-url-string? x) (file-url->path x) x)))
            ((socket-value? x) (apply jolt-io-reader (socket-stream x "getInputStream") opts))
            (else (jio-extended x "make-reader" opts (lambda () (prev x))))))))))
(define (jio-buffered-reader x r)
  (cond ((eq? r x) r)
        ((and (char-reader? r) (not (stream-class r))) (stream-classed! r "java.io.BufferedReader"))
        ((and (jhost? r) (string=? (jhost-tag r) "string-reader")) (string-reader-buffered! r))
        (else r)))
;; A File, a path or a URL is an encoding writer over the stream io/output-stream
;; opens on it, which is the JVM's make-writer, so :append reaches the open and
;; the target is truncated -- or created, or refused -- when the writer is made.
;; It used to be a buffer spat to the path at every flush, which could not
;; append: (io/writer f :append true) had no arity at all, and (io/writer f)
;; then a flush rewrote the whole file each time.
(let ((prev jolt-io-writer))
  (set! jolt-io-writer
        (lambda (x . opts)
          (io-opts-check! opts)
          (let ((enc (io-encoding opts)))
          ;; make-writer: a BufferedWriter is itself, any other Writer is
          ;; wrapped in one, and a byte stream is encoded into by one.
          (cond ((buffered-char-writer? x) x)
                ((char-writer? x) (make-buffered-writer x))
                ;; x is what flush and close reach, as OutputStreamWriter's are:
                ;; with #f the encoded bytes stopped in x's port buffer (#1379)
                ((out-stream? x)
                 (make-charset-writer (encoder-sink-port x) enc x #f "java.io.BufferedWriter"))
                ((and (jhost? x) (text-sink-tag? (jhost-tag x))) (make-buffered-writer x))
                ;; a java.io.OutputStream the caller wrote is encoded into, the
                ;; way jolt's is
                ((user-out-stream? x)
                 (make-charset-writer (encoder-sink-port x) enc x #f "java.io.BufferedWriter"))
                ((user-writer? x) (make-buffered-writer x))
                ((or (jfile? x) (string? x) (url-jhost? x) (uri-jhost? x))
                 (let ((out (apply jio-output-stream x opts)))
                   (make-charset-writer (out-stream-port out) enc #f #t "java.io.BufferedWriter")))
                ((socket-value? x) (apply jolt-io-writer (socket-stream x "getOutputStream") opts))
                (else (jio-extended x "make-writer" opts (lambda () (apply prev x opts)))))))))
;; re-bound: the clojure.java.io vars hold the VALUE these names had when io.ss
;; ran, so a set! above would not reach them.
(def-var! "clojure.java.io" "reader" jolt-io-reader)
(def-var! "clojure.java.io" "writer" jolt-io-writer)

;; io/make-parents: create the parent directories of the last path segment.
(define (jio-make-parents . args)
  (let ((p (apply-make-file-path args)))
    (let loop ((i (- (string-length p) 1)))
      (cond ((<= i 0) #f)
            ((char=? (string-ref p i) #\/) (mkdirs! (substring p 0 i)))
            (else (loop (- i 1)))))))
(define (apply-make-file-path args)
  ;; the JVM's make-parents builds (-> f as-file (apply file more) ...), so it
  ;; carries io/file's as-relative-path contract: an absolute child throws
  ;; here, it is not quietly joined the way the bare constructor would. It also
  ;; inherits the nil: (io/file nil) is nil, and .getParentFile raises on it.
  (let ((f (apply jolt-io-file args)))
    (when (jolt-nil? f)
      (throw-jvm (quote NullPointerException)
                 "Cannot invoke \"java.io.File.getParentFile()\" because the return value of \"clojure.core$apply.invokeStatic(Object, Object, Object)\" is null"))
    (jfile-path f)))
(def-var! "clojure.java.io" "make-parents" jio-make-parents)

;; io/delete-file is (or (.delete (file f)) silently (throw ...)) in
;; clojure.java.io, so a delete answers true and a quiet failure answers the
;; silently value itself. The path resolves against the user's directory like
;; every other io touch; the message names it as given.
(define (jio-delete-file f . opts)
  (cond ((delete-path! (path-of f)) #t)
        ((and (pair? opts) (jolt-truthy? (car opts))) (car opts))
        (else (throw-jvm (quote java.io.IOException)
                         (string-append "Couldn't delete " (file-path-of f))))))
(def-var! "clojure.java.io" "delete-file" jio-delete-file)

;; io/copy: file/path/reader/stream/string/byte[] -> writer/stream/file/path.
;; A byte source copies byte-exact to a byte/file destination (no lossy text
;; round-trip); otherwise the content is read as text. UTF-8 bridges byte<->char.
(define (input-bytes input)   ; bytevector for a byte source, else #f
  (cond ((in-stream? input) (in-stream-drain input))
        ((user-in-stream? input) (port-all-bytes (in-stream-source-port input)))
        ((bytevector? input) input)
        ((and (jolt-array? input) (eq? (jolt-array-kind input) 'byte)) (na-bytearray->bv input))
        ;; a File source is a BYTE source for every byte destination, not just for
        ;; another file: (io/copy f baos) used to fall through to input-text, slurp
        ;; the file as UTF-8, and replace every non-UTF-8 byte with U+FFFD.
        ((jfile? input) (read-file-bytes-on-disk (path-of input) (file-path-of input)))
        ;; a byte-input-stream shim (host tagged-table, :jolt/input-stream — e.g.
        ;; http-client's ByteArrayInputStream): drain it byte-exact, like slurp.
        ((and (htable? input) (jolt-truthy? (jolt-ref-get input (keyword "jolt" "input-stream"))))
         (drain-byte-stream input))
        (else #f)))
;; io.clj's do-copy is a multimethod on the two classes, with no default.
(define (copy-no-method input output)
  (throw-jvm 'IllegalArgumentException
             (string-append "No method in multimethod 'do-copy' for dispatch value: "
                            (mm-dv-string (jolt-vector (jolt-class input) (jolt-class output))))))
;; INPUT as text, on its way to OUTPUT. ENC (a charset name) decodes a byte
;; source, as io/copy's :encoding does on the JVM: (copy in-stream writer
;; :encoding "ISO-8859-1") reads one char per byte. A char source has no bytes
;; to decode, so ENC does not touch it.
(define (input-text input output enc)
  (cond ((string? input) input)
        ((or (char-reader? input) (reader-jhost? input)) (drain-reader input))
        ((user-reader? input) (drain-reader (make-reader-adapter input)))
        ((char-array-arg? input) (char-array->string input))
        ((jfile? input) (jolt-slurp input io-kw-encoding enc))
        ((input-bytes input) => (lambda (bv) (decode-bytevector bv (list enc))))
        (else (copy-no-method input output))))
;; INPUT's text encoded under ENC: what a char source becomes on its way to a
;; byte sink, io/copy's (copy reader out-stream :encoding enc).
(define (input-text-bytes input output enc)
  (let ((text (input-text input output enc)))
    (if (io-utf8? enc) (string->utf8 text) (charset-encode-bv text enc))))
;; A byte STREAM source as a binary input port to read a chunk at a time, with
;; the thunk that releases it, or #f for a source that is not a stream (a byte
;; array, a string, a shim table — those are already in memory). A jolt
;; in-stream is its port; a reify/proxy InputStream reads through its own
;; read(byte[],int,int); a File opens for the copy. This is what keeps a copy
;; in constant memory: input-bytes drains a source whole, and a 100 MB unzip
;; through it held 100 MB (test/zip_memory_test.clj, the copy arms).
(define copy-chunk-bytes 8192)
(define (stream-source-port input)
  (cond ((in-stream? input) (values (in-stream-live-port (in-stream-reading-on input)) (lambda () #f)))
        ((user-in-stream? input) (values (in-stream-source-port input) (lambda () #f)))
        ((jfile? input) (let ((p (open-file-guarded input (lambda (p) (open-file-input-port p)))))
                          (values p (lambda () (close-port p)))))
        (else (values #f #f))))
;; Read PORT, which is INPUT's (a stream, or the file or path it was opened from), to
;; its end, handing each bytevector to SINK!; the byte count. A read takes what is
;; there, so what a live process or socket has sent goes on at once.
(define (copy-port-chunks! input port sink!)
  (let loop ((total 0))
    (let* ((bv (make-bytevector copy-chunk-bytes))
           (n (call-with-stream input
                (lambda ()
                  (if (in-stream? input)
                      (in-stream-read-some! (in-stream-reading-on input) port bv 0 copy-chunk-bytes)
                      (get-bytevector-some! port bv 0 copy-chunk-bytes))))))
      (if (eof-object? n)
          total
          (begin
            (sink! (if (fx=? n copy-chunk-bytes) bv (bytevector-truncate! bv n)))
            (loop (+ total n)))))))
;; A Reader that produces its text as it goes (a StringReader has it all already).
(define (streaming-reader? x)
  (or (piped-reader? x)
      (char-reader? x)
      (reader-adapter? x)
      (and (jhost? x) (pushback-reader-tag? (jhost-tag x)))
      (user-reader? x)))
;; Read READER to its end a chunk at a time, handing each string to SINK!, so a copy
;; from one live pipe to another moves as the source does.
(define (copy-reader-chunks! reader sink!)
  (let ((buf (na-char-array copy-chunk-bytes)))
    (let loop ((total 0))
      (let ((s (call-with-stream reader
                 (lambda ()
                   (let ((n (reader-adapter-inner-read reader buf 0 copy-chunk-bytes)))
                     (cond ((< n 0) #f)
                           ((= n 0) "")
                           (else (reader-chunk-text reader buf 0 n))))))))
        (cond ((not s) total)
              ((fx=? (string-length s) 0) (loop total))
              (else (sink! s) (loop (+ total (string-length s)))))))))
(define (copy-chars-into! input output enc sink!)
  (cond ((streaming-reader? input) (copy-reader-chunks! input sink!))
        ((or (in-stream? input) (user-in-stream? input))
         (copy-reader-chunks! (jolt-io-reader input io-kw-encoding enc) sink!))
        (else (let ((s (input-text input output enc)))
                (sink! s)
                (string-length s)))))
;; INPUT's bytes into SINK! a chunk at a time when it is a stream, else its
;; bytes (or its text encoded under ENC, UTF-8 by default) whole; the byte count.
(define (copy-bytes-into! input output enc sink!)
  (let-values (((port release!) (stream-source-port input)))
    (cond
      (port
       (dynamic-wind jolt-finally-in
                     (lambda () (copy-port-chunks! input port sink!))
                     release!))
      ((and (streaming-reader? input) (io-utf8? enc))
       (let ((total 0))
         (copy-reader-chunks! input
           (lambda (s)
             (let ((bv (string->utf8 s)))
               (sink! bv)
               (set! total (+ total (bytevector-length bv))))))
         total))
      (else
       (let ((bv (or (input-bytes input)
                     (input-text-bytes input output enc))))
         (sink! bv)
         (bytevector-length bv))))))
;; COPY! with a sink that writes to the file OUTPUT, as a FileOutputStream does: each
;; piece is in the file at once.
(define (copy-into-file! output copy!)
  (with-port (open-file-guarded output
               (lambda (p) (open-file-output-port p (file-options no-fail) (buffer-mode none))))
    (lambda (port) (copy! (lambda (bv) (put-bytevector port bv))))))
;; Text goes to an OutputStream through an OutputStreamWriter that is flushed at the
;; end, and the stream with it; bytes are only written.
(define (copy-to-byte-stream! input output enc sink!)
  (copy-bytes-into! input output enc sink!)
  (when (or (string? input) (char-array-arg? input) (reader-jhost? input) (user-reader? input))
    (record-method-dispatch output "flush" jolt-nil)))
;; OPTS is io.clj's :buffer-size, how much a program's Writer is handed at a time, and
;; :encoding: the charset that decodes a byte source into a Writer and encodes a
;; char source into a byte sink. It used to be ignored, so (sh ... :out-enc
;; "ISO-8859-1") still decoded as UTF-8 and miscounted bytes.
(define (jio-copy input output . opts)
  (io-opts-check! opts)
  (let ((enc (io-encoding opts)))
  (cond
    ((out-stream? output)
     (copy-to-byte-stream! input output enc (lambda (bv) (out-stream-write-bytes! output bv))))
    ((char-writer? output)
     (copy-chars-into! input output enc (lambda (s) (char-writer-put! output s 'text))))
    ;; A PrintStream is a java.io.OutputStream, so a byte source reaches it byte
    ;; for byte — (io/copy System/in System/out) is the cat. The other text sinks
    ;; are java.io.Writers and take characters, as they do on the JVM.
    ((print-stream? output)
     (copy-to-byte-stream! input output enc
       (lambda (bv) (record-method-dispatch output "write" (list->cseq (list (na-bv->bytearray bv)))))))
    ((and (jhost? output) (text-sink-tag? (jhost-tag output)))
     (copy-chars-into! input output enc
       (lambda (s) (record-method-dispatch output "write" (list->cseq (list s))))))
    ;; a reify/proxy OutputStream takes bytes through write(byte[],int,int), as
    ;; the JVM's copy loop hands them; a reify/proxy Writer takes the text
    ((user-out-stream? output)
     (copy-to-byte-stream! input output enc (lambda (bv) (user-out-stream-write! output bv))))
    ((user-writer? output)
     (copy-chars-into! input output enc (lambda (s) (writer-give-all! output s (io-buffer-size opts)))))
    ((or (jfile? output) (string? output))
     ;; a string INPUT is its characters (io/copy's text source), never a filename
     (let-values (((src release!) (if (string? input) (values #f #f) (stream-source-port input))))
       (cond
         (src
          (dynamic-wind jolt-finally-in
                        (lambda ()
                          (copy-into-file! output (lambda (sink!) (copy-port-chunks! input src sink!))))
                        release!))
         ((streaming-reader? input)
          (copy-into-file! output (lambda (sink!) (copy-bytes-into! input output enc sink!))))
         ((and (not (string? input)) (input-bytes input))
          => (lambda (bv) (copy-into-file! output (lambda (sink!) (sink! bv)))))
         (else (jolt-spit output (input-text input output enc) io-kw-encoding enc)))))
    ;; a byte-output-stream shim (a host tagged-table with :jolt/output-stream,
    ;; e.g. http-client's ByteArrayOutputStream): write through its .write method,
    ;; byte-exact for a byte source.
    ((and (htable? output) (jolt-truthy? (jolt-ref-get output (keyword "jolt" "output-stream"))))
     (let ((bv (input-bytes input)))
       (record-method-dispatch output "write"
         (list->cseq (list (if bv (na-bv->bytearray bv) (input-text input output enc)))))))
    (else (copy-no-method input output))))
  jolt-nil)
(def-var! "clojure.java.io" "copy" jio-copy)

;; --- clojure.java.io: the IOFactory/Coercions surface ---------------------------
;; The reference spells reader/writer/input-stream/output-stream as calls to the
;; IOFactory protocol's make-* fns, which take the options as a MAP. Here the
;; four are host fns that dispatch on the source themselves, so each make-* fn
;; calls its own through the var (natives-array.ss rebinds "reader" later) with
;; the map spread back to keyword arguments. IOFactory and Coercions are the
;; protocol values, so code that names or extends them loads. The io fns consult
;; an extension only for a source they don't open themselves.
;; the map spread back to k1 v1 k2 v2 ..., folded here rather than through
;; clojure.core's apply/concat, which a tree-shaken app may not keep
(define (jio-opts->list opts)
  (if (jolt-nil? opts)
      '()
      (reverse (jolt-reduce-kv (lambda (acc k v) (cons v (cons k acc))) '() opts))))
(define (jio-make-via name)
  (lambda (x opts)
    (apply jolt-invoke (var-deref "clojure.java.io" name) x (jio-opts->list opts))))
(def-var! "clojure.java.io" "make-reader" (jio-make-via "reader"))
(def-var! "clojure.java.io" "make-writer" (jio-make-via "writer"))
(def-var! "clojure.java.io" "make-input-stream" (jio-make-via "input-stream"))
(def-var! "clojure.java.io" "make-output-stream" (jio-make-via "output-stream"))
(define (jio-def-protocol! key methods)
  (let* ((kw (lambda (n) (keyword #f n)))
         (by-method (lambda (f)
                      (jolt-hash-map-build
                        (apply append (map (lambda (m) (list (kw m) (f m))) methods))))))
    (register-protocol-iface! key)
    (def-var! "clojure.java.io" (substring key (string-length "clojure.java.io/") (string-length key))
      (make-protocol key
                     (by-method (lambda (m) (jolt-hash-map (kw "name") m)))
                     (by-method (lambda (m) (jolt-hash-map (kw "name") (jolt-symbol #f m))))
                     jolt-nil
                     (by-method kw)))))
(jio-def-protocol! jio-factory-key '("make-reader" "make-writer" "make-input-stream" "make-output-stream"))
;; default-streams-impl: the reference's Object impl of IOFactory. make-reader and
;; make-writer open through the source's own stream fn (an extension's if any),
;; so an impl that overrides only the stream side gets a reader and writer free.
(define (jio-default-open x opts method var-name)
  (let ((f (jio-extension x method)))
    (if f
        (f x opts)
        (apply jolt-invoke (var-deref "clojure.java.io" var-name) x (jio-opts->list opts)))))
(def-var! "clojure.java.io" "default-streams-impl"
  (jolt-hash-map
    (keyword #f "make-reader")
    (lambda (x opts)
      (apply jolt-invoke (var-deref "clojure.java.io" "reader")
             (jio-default-open x opts "make-input-stream" "input-stream")
             (jio-opts->list opts)))
    (keyword #f "make-writer")
    (lambda (x opts)
      (apply jolt-invoke (var-deref "clojure.java.io" "writer")
             (jio-default-open x opts "make-output-stream" "output-stream")
             (jio-opts->list opts)))
    (keyword #f "make-input-stream")
    (lambda (x opts)
      (throw-jvm (quote IllegalArgumentException)
                 (string-append "Cannot open <" (jolt-pr-readable x) "> as an InputStream.")))
    (keyword #f "make-output-stream")
    (lambda (x opts)
      (throw-jvm (quote IllegalArgumentException)
                 (string-append "Cannot open <" (jolt-pr-readable x) "> as an OutputStream.")))))
(jio-def-protocol! "clojure.java.io/Coercions" '("as-file" "as-url"))


;; --- instance? for the java.io stream taxonomy ------------------------------
(register-class-arm! in-stream?
  (lambda (x) (cond ((stream-class x))
                    ((in-stream-pushback x) "java.io.PushbackInputStream")
                    ((in-stream-sequence x) "java.io.SequenceInputStream")
                    (else "java.io.InputStream"))))
(register-class-arm! out-stream? (lambda (x) (or (stream-class x) "java.io.OutputStream")))
(register-class-arm! char-reader? (lambda (x) (or (stream-class x) "java.io.Reader")))
(register-class-arm! reader-adapter? (lambda (x) "java.io.BufferedReader"))
;; a StringReader that stands for the BufferedReader io/reader makes over text it has
;; live: whether it claims a string-reader depends on the reader, not its tag
(class-arm-live! buffered-string-reader?)
(register-class-arm! buffered-string-reader? (lambda (x) "java.io.BufferedReader"))
(register-class-arm! char-writer? (lambda (x) (or (char-writer-class x) "java.io.Writer")))
(register-instance-check-arm!
  (lambda (type-sym val)
    (if (not (and (symbol-t? type-sym)
                  (or (in-stream? val) (out-stream? val) (char-reader? val)
                      (reader-adapter? val) (char-writer? val))))
        'pass
    (let ((short (jch-simple-name-for (symbol-t-name type-sym))))
      (cond
        ;; a PushbackInputStream is the one in-stream that IS one; every other
        ;; in-stream answers false to it, as a ByteArrayInputStream does
        ((and (string=? short "PushbackInputStream") (in-stream? val)) (and (in-stream-pushback val) #t))
        ((and (string=? short "SequenceInputStream") (in-stream? val)) (and (in-stream-sequence val) #t))
        ;; a classed stream or reader answers from its class, as the JVM does: a
        ;; ByteArrayInputStream is not a FileInputStream
        ((and (or (in-stream? val) (out-stream? val) (char-reader? val)) (stream-class val))
         => (lambda (cls)
              (if (or (member short '("Closeable" "AutoCloseable"))
                      (jch-isa? cls (symbol-t-name type-sym)))
                  #t
                  'pass)))
        ((and (in-stream? val) (member short '("InputStream" "FileInputStream" "ByteArrayInputStream"
                                               "BufferedInputStream" "FilterInputStream" "Closeable" "AutoCloseable"))) #t)
        ((and (out-stream? val) (member short '("OutputStream" "FileOutputStream" "ByteArrayOutputStream"
                                                "BufferedOutputStream" "FilterOutputStream" "Closeable" "AutoCloseable" "Flushable"))) #t)
        ((and (char-reader? val) (member short '("Reader" "BufferedReader" "FileReader" "InputStreamReader"
                                                 "Closeable" "AutoCloseable" "Readable"))) #t)
        ((and (reader-adapter? val) (member short '("Reader" "BufferedReader"
                                                    "Closeable" "AutoCloseable" "Readable"))) #t)
        ((and (char-writer? val) (char-writer-class val))
         (if (or (member short '("Writer" "Closeable" "AutoCloseable" "Flushable" "Appendable"))
                 (jch-isa? (char-writer-class val) (symbol-t-name type-sym)))
             #t
             'pass))
        ((and (char-writer? val) (member short '("Writer" "BufferedWriter" "FileWriter" "OutputStreamWriter"
                                                 "Closeable" "AutoCloseable" "Flushable" "Appendable"))) #t)
        (else 'pass))))))

;; --- printing straight to a Writer ---------------------------------------------
;; The streaming printer (printing.ss pr-to!) writes to a Chez textual port. The port
;; of *out* and the other port-writers takes the text directly, and so does the port of
;; the print a print-method was called from. A char-writer (io/writer, FileWriter,
;; OutputStreamWriter, BufferedWriter) gets it in blocks, print-to-char-writer below.
;; Any other Writer -- a StringWriter, a proxy or reify, a PrintWriter shim -- gets a
;; port of its own whose writes go to the Writer's write method, so a proxy
;; java.io.Writer sees the output through its own methods, one write per printed token
;; as the JVM printer does. A pending surrogate half (sink-text) keeps the plain write
;; path, which knows how to pair it.
;;
;; While a print is under way, pr-sink holds (port . writer), unless it is into a
;; char-writer, whose print ports know it: a user print-method reached mid-stream is
;; handed that Writer, as on the JVM, with the port flushed first when it is not the
;; Writer's own, so its writes land in order.
(define pr-sink (sa-make-fresh-parameter #f))
(define (writer-direct-port w)
  (cond ((char-writer? w)
         (and (not (jstream-lock w)) (not (sink-holds-half? w)) (char-writer-live-port w)))
        ((and (jhost? w) (string=? (jhost-tag w) "port-writer"))
         (let ((port (port-writer-port w))) (and (not (sink-holds-half? port)) port)))
        (else #f)))
;; Printing runs the program's code (a print-method, the elements of a lazy seq), so it
;; cannot hold a char-writer's lock (stream-lock.ss), and the writer's port takes one
;; thread at a time. A print therefore goes into a port of its own, which hands the text
;; to the writer a block at a time, under the lock. The writer keeps these ports. One in
;; use has an OWNER (monitor-self): what that thread writes from inside the print comes
;; after what the print has written so far (char-writer-own-prints!). One without is
;; free for the next print.
(define-record-type jprint
  (fields (mutable owner) port)
  (nongenerative jolt-jprint-v1)
  (sealed #t))
(define jprint-owner-slot 0)
(define (make-print-port w)
  (let ((port (parameterize ((custom-port-buffer-size 4096))
                (make-custom-textual-output-port "print"
                  (lambda (s start count) (char-writer-put-block! w s start count) count)
                  #f #f #f))))
    ;; what pr-sink-writer hands to a print-method
    (set-port-name! port w)
    port))
(define (char-writer-put-block! w s start count)
  (when (fx>? count 0)
    (stream-call w #f
      (let ((port (char-writer-live-port w)))
        (put-string port (sink-text w ""))
        (char-writer-fill! w port s start count 'text)))))
(define (char-writer-take-print! w)
  (let ((me (monitor-self)))
    (let look ((prints (jstream-prints w)))
      (cond ((null? prints)
             (let ((print (make-jprint me (make-print-port w))))
               (let add ()
                 (let ((old (jstream-prints w)))
                   (unless (jstream-prints-cas! w old (cons print old)) (add))))
               print))
            ((jprint-owner (car prints)) (look (cdr prints)))
            ((sa-record-cas! (car prints) jprint-owner-slot #f me)
             (when jolt-mt? (memory-order-acquire))
             (car prints))
            (else (look prints))))))
(define (print-to-char-writer write! w x)
  (char-writer-live-port w)
  (char-writer-own-prints! w)
  (let* ((print (char-writer-take-print! w)) (port (jprint-port print)))
    (dynamic-wind
      (lambda () #f)
      (lambda () (write! port x) (flush-output-port port))
      (lambda ()
        (unless (jolt-park-unwinding?)
          ;; an error cut the print short: what it had written goes to the writer, or
          ;; nowhere when the writer is what failed
          (when (fx>? (port-output-index port) 0)
            (guard (_ (#t #f)) (flush-output-port port))
            (set-port-output-index! port 0))
          (when jolt-mt? (memory-order-release))
          (jprint-owner-set! print #f))))))
;; What this thread is printing into W goes there now.
(define (char-writer-hand-over! w)
  (let each ((prints (jstream-prints w)))
    (unless (null? prints)
      (let ((owner (jprint-owner (car prints))))
        (when (and owner (eq? owner (monitor-self))) (flush-output-port (jprint-port (car prints)))))
      (each (cdr prints)))))
;; Can W observe individual write calls? A plain StringWriter, port-writer,
;; char-writer or StringBuilder/Buffer cannot; a PrintWriter can only when its
;; target chain reaches something that can (a proxy/reify Writer, PipedWriter,
;; PrintStream, ...).
(define (writer-observable? w)
  (cond ((not (jhost? w)) #t)
        ((string=? (jhost-tag w) "print-writer") (writer-observable? (pw-target w)))
        ((or (string=? (jhost-tag w) "writer")
             (string=? (jhost-tag w) "port-writer")
             (string=? (jhost-tag w) "char-writer")
             (sb-jhost? w)) #f)
        (else #t)))
(define (writer-write-slice! w s start count)
  (when (fx>? count 0)
    (record-method-dispatch w "write" (jolt-list (substring s start (fx+ start count)))))
  count)
(define (writer-block-port w)
  ;; Observable writers (proxy/reify Writer, PrintWriter over one, ...) get an
  ;; unbuffered port so every put-string/put-char lands immediately as its own
  ;; write call, matching JVM Clojure's per-token granularity (a larger buffer
  ;; coalesces a whole printed value into one write, visible to a Writer that
  ;; inspects writes, e.g. a bounded printer). Sealed host writers (StringWriter,
  ;; PrintWriter over StringWriter/port) keep a 4096-char block buffer so bulk
  ;; printing stays fast.
  (if (writer-observable? w)
      (or (sa-make-output-port "print-method"
            (lambda (c) (record-method-dispatch w "write" (jolt-list (string c))))
            (lambda (s start count) (writer-write-slice! w s start count))
            void void void)
          (parameterize ((custom-port-buffer-size 1))
            (make-custom-textual-output-port "print-method"
              (lambda (s start count) (writer-write-slice! w s start count))
              #f #f #f)))
      (parameterize ((custom-port-buffer-size 4096))
        (make-custom-textual-output-port "print-method"
          (lambda (s start count) (writer-write-slice! w s start count))
          #f #f #f))))
;; *print-dup*, read by the print entries below and in the section further on
(define pd-flag-cell (jolt-var "clojure.core" "*print-dup*"))
(define (print-dup-on?) (jolt-truthy? (var-cell-deref pd-flag-cell)))
;; Neither under *print-dup* nor inside a print that was: the plain print entries
;; test this and nothing else. While nothing has ever bound the var and its root
;; is false, no print can have set the thread's print-dup slot either, so the
;; usual answer is two field reads.
(define-syntax print-plain?
  (syntax-rules ()
    ((_) (if (or (var-cell-dyn-bound? pd-flag-cell)
                 (jolt-truthy? (var-cell-root pd-flag-cell)))
             (and (not (eq? (virtual-register jolt-vreg-print-dup) #t))
                  (not (print-dup-on?)))
             #t))))
;; Print x to the Writer w with print (a procedure of port and value). Every
;; built-in print-method writes through here, so this is where a print under
;; *print-dup* starts sending elements to print-dup, and where one that binds it
;; off again stops.
(define (print-to-writer print w x)
  (if (print-plain?)
      (print-to-writer* print w x)
      (with-print-dup-mode (print-dup-on?) (print-to-writer* print w x))))
(define (print-to-writer* print w x)
  (cond ((and (char-writer? w) (jstream-lock w)) (print-to-char-writer print w x))
        ((writer-direct-port w)
         => (lambda (port) (parameterize ((pr-sink (cons port w))) (print port x))))
        (else
         (let ((p (writer-block-port w)))
           (parameterize ((pr-sink (cons p w)))
             (print p x)
             (flush-output-port p))))))
;; The Writer a user print-method is handed while printing into port p.
(define (pr-sink-writer p)
  (let ((w (port-name p)) (s (pr-sink)))
    (cond ((jstream? w) (flush-output-port p) w)
          ((and s (eq? (car s) p))
           (unless (writer-direct-port (cdr s)) (flush-output-port p))
           (cdr s))
          (else (make-print-port-writer p)))))

;; pr and print of one value to *out*, and print-method's :default to a Writer,
;; printing into the Writer as they go. A scalar is one small string, written as
;; before. So is anything while *out* is clojure.pprint's pretty writer
;; (jolt-write offers it each string, column-aware), or while a surrogate half
;; waits to be paired.
(define (stream-out write! x)
  (and (not (pr-fast-type? x))
       ;; the hook routes text only while *out* is a pretty writer, and says
       ;; so: an empty string tells which, writing nothing
       (not (pprint-takes? ""))
       (let ((w (out-writer)))
         (cond ((or (iface-method w "write" #f) (and (jhost? w) (not (out-port-writer? w))))
                (print-to-writer write! w x)
                #t)
               ((sink-holds-half? (current-output-port)) #f)
               (else (let ((p (current-output-port)))
                       (parameterize ((pr-sink (cons p w))) (write! p x)))
                     #t)))))
;; print: pr with *print-readably* off, as converters.ss jolt-print-one sets it
(define (print-to! p x)
  (let ((prev (virtual-register jolt-vreg-print-readably)) (lv (jolt-locks-held)))
    (jolt-locks-enter!)
    (dynamic-wind
      (lambda () (set-virtual-register! jolt-vreg-print-readably #f))
      (jolt-masked-body (lambda () (pr-to! p x)))
      (jolt-masked-after lv (set-virtual-register! jolt-vreg-print-readably prev)))))
;; --- *print-dup* -------------------------------------------------------------
;; With *print-dup* on, pr, print, pr-str and a collection's str hand each value to
;; the print-dup multimethod (50-io.clj), as the JVM's pr-on does; its methods
;; that defer to print-method reach the built-in printer, which sends the
;; elements back (printing.ss pr-to! while the thread's print-dup slot is set).
;; Reading the var is one flag test until something binds it.
(define pd-mf-cell #f)
(define (pr-dup-to! p x)
  (unless pd-mf-cell (set! pd-mf-cell (jolt-var "clojure.core" "print-dup")))
  (jolt-invoke (var-cell-deref pd-mf-cell) x (pr-sink-writer p)))
(set-pr-dup-write! (lambda (x p) (pr-dup-to! p x)))
(define (pr-dup-string x)
  (let ((p (open-output-string)))
    (with-print-dup-mode #t (pr-dup-to! p x))
    (get-output-string p)))
;; pr's write of one value under *print-dup*; print's is the same, strings and
;; chars printing readably under print-dup either way
(define (pr-dup-out x)
  (with-print-dup-mode #t
    (unless (stream-out pr-dup-to! x) (jolt-write (pr-dup-string x)))))

(define (pr-out-entry x)
  (cond ((print-plain?) (unless (stream-out pr-to! x) (jolt-write (jolt-pr-str1 x))))
        ((print-dup-on?) (pr-dup-out x))
        (else (with-print-dup-mode #f
                (unless (stream-out pr-to! x) (jolt-write (jolt-pr-str1 x))))))
  jolt-nil)
(define (print-out-entry x)
  (cond ((print-plain?) (unless (stream-out print-to! x) (jolt-write (jolt-print-one x))))
        ((print-dup-on?) (pr-dup-out x))
        (else (with-print-dup-mode #f
                (unless (stream-out print-to! x) (jolt-write (jolt-print-one x))))))
  jolt-nil)
(define (pr-str1-entry x)
  (cond ((print-plain?) (jolt-pr-str1 x))
        ((print-dup-on?) (pr-dup-string x))
        (else (with-print-dup-mode #f (jolt-pr-str1 x)))))
(def-var! "clojure.core" "__pr-out" pr-out-entry)
(def-var! "clojure.core" "__print-out" print-out-entry)
(def-var! "clojure.core" "__pr-str1" pr-str1-entry)
;; print-method's :default prints x itself; its elements follow *print-dup*
(def-var! "clojure.core" "__pr-to"
  (lambda (x w) (print-to-writer pr-plain-to! w x) jolt-nil))
;; A collection's toString is RT.printString, which prints through pr-on, so str
;; of one under *print-dup* is its print-dup form (converters.ss jolt-str-one).
(set-str-coll-render!
  (lambda (v)
    (cond ((print-plain?) (jolt-pr-readable v))
          ((print-dup-on?) (pr-dup-string v))
          (else (with-print-dup-mode #f (jolt-pr-readable v))))))

;; --- print-method: the built-in printers and the user-method hook ----------------
;; On the JVM print-method IS the printer: a multimethod on (type x) whose table
;; holds a method for clojure.lang.IPersistentMap, ISeq, String, Number, Object
;; and so on, resolved through isa? over the class hierarchy and prefer-method.
;; Here the printer is native (printing.ss), and this section keeps the two
;; views in step.
;;
;; The built-in methods. print-method's table carries one for each class key the
;; JVM's does, with its prefer-method pairs, so (methods print-method) and
;; get-method answer what they answer there. Libraries borrow them -- duratom
;; prints its tag and then calls (get (methods print-method) IPersistentMap) on
;; the map. Each is the printer for its type, writing to the Writer it is
;; handed as it walks the value (printing.ss pr-builtin-to!: *print-meta*, then
;; jolt's own rendering, with the elements going back through pr), except the nil
;; method, which writes "nil" whatever it is handed, as the JVM's does.
(define pm-builtin-class-names
  '("clojure.core.Eduction" "clojure.lang.BigInt" "clojure.lang.IDeref" "clojure.lang.IPersistentMap"
    "clojure.lang.IPersistentSet" "clojure.lang.IPersistentVector" "clojure.lang.IRecord"
    "clojure.lang.ISeq" "clojure.lang.Keyword" "clojure.lang.ReaderConditional"
    "clojure.lang.Symbol" "clojure.lang.TaggedLiteral" "clojure.lang.Var"
    "java.lang.Boolean" "java.lang.Character" "java.lang.Class" "java.lang.Double"
    "java.lang.Float" "java.lang.Number" "java.lang.Object" "java.lang.StackTraceElement"
    "java.lang.String" "java.lang.Throwable" "java.math.BigDecimal" "java.sql.Timestamp"
    "java.util.Calendar" "java.util.Date" "java.util.List" "java.util.Map"
    "java.util.RandomAccess" "java.util.Set" "java.util.UUID" "java.util.regex.Pattern"))
;; core_print.clj's prefer-method calls: preferred -> the keys it is preferred over
(define pm-builtin-prefers
  '(("clojure.lang.ISeq" "clojure.lang.IPersistentCollection" "java.util.Collection")
    ("clojure.lang.IPersistentCollection" "java.util.Collection" "java.util.RandomAccess" "java.util.Map")
    ("java.util.RandomAccess" "java.util.List")
    ("clojure.lang.IRecord" "java.util.Map" "clojure.lang.IPersistentMap")))
;; The built-in method fns, by identity. A user method replaces one under its key
;; (and is honored, as on the JVM); re-installing a saved built-in restores it.
(define pm-builtins (make-weak-eq-hashtable))
(define (pm-builtin? m) (hashtable-contains? pm-builtins m))
;; The keys whose method prints in its own shape (printing.ss pr-shape-to!), with
;; gvec.clj's two, which call IPersistentVector's and ISeq's. The java.util ones
;; write that shape only under *print-readably*; under print they write the
;; #object form, as core_print.clj's print-object does.
(define pm-builtin-shapes
  '(("clojure.lang.IPersistentVector" vec) ("clojure.lang.ISeq" seq)
    ("clojure.lang.IPersistentMap" map) ("clojure.lang.IPersistentSet" set)
    ("java.util.RandomAccess" vec java) ("java.util.List" seq java)
    ("java.util.Map" map java) ("java.util.Set" set java)))
(define (pm-builtin-shape key)
  (cond ((jclass? key)
         (let ((row (assoc (jclass-name key) pm-builtin-shapes)))
           (and row (cdr row))))
        ((equal? key (keyword "clojure.core" "Vec")) '(vec))
        ((equal? key (keyword "clojure.core" "VecSeq")) '(seq))
        (else #f)))
;; core_print.clj's print-object, as the java.util methods write a value under
;; print: #object[Class 0xhash toString], where a Clojure collection's toString
;; is its print form. (Its metadata would print first only readably.)
(define (pm-print-object-to! p x)
  (put-string p "#object[")
  (put-string p (jolt-class-label x))
  (put-string p " 0x")
  (put-string p (jolt-identity-hex x))
  (put-string p " ")
  (pr-own-to! p x)
  (put-string p "]"))
(define (make-pm-builtin key)
  (let* ((shape (pm-builtin-shape key))
         (f (cond
              ((jolt-nil? key)
               (lambda (x w) (record-method-dispatch w "write" (jolt-list "nil")) jolt-nil))
              ((not shape)
               (lambda (x w) (print-to-writer pr-builtin-to! w x) jolt-nil))
              ((null? (cdr shape))
               (let ((s (car shape)))
                 (lambda (x w) (print-to-writer (lambda (p x) (pr-shape-to! s p x)) w x) jolt-nil)))
              (else
               (let ((s (car shape)))
                 (lambda (x w)
                   (print-to-writer
                     (lambda (p x)
                       (if (jolt-pr-readable?)
                           (pr-shape-to! s p x)
                           (pm-print-object-to! p x)))
                     w x)
                   jolt-nil))))))
    (hashtable-set! pm-builtins f #t)
    f))
;; clojure.core.Eduction: the JVM's print-method writes the seq it yields under
;; pr, the elements as print-sequential writes them (the seq itself is not
;; dispatched on), and Object's #object form under print.
(define (eduction-value? x) (and (jrec? x) (equal? (jrec-tag x) "clojure.core.Eduction")))
(define (eduction-write! p x)
  (if (jolt-pr-readable?)
      (let ((s (jolt-seq x)))
        (cond ((jolt-nil? s) (pr-base-to! p jolt-empty-list))
              ((cseq? s) (pr-base-to! p s))
              (else (pr-own-to! p s))))
      (put-string p (jolt-object-repr x #t))))
;; Registered here, after records-coll.ss's deftype arm, which it refines.
(register-pr-readable-arm! eduction-value? (lambda (x) (pr-to-string eduction-write! x)))
(register-pr-stream-arm! eduction-value? eduction-write!)

(register-multifn-seed! "clojure.core" "print-method"
  (lambda (mf)
    (let ((methods (jolt-multifn-methods mf))
          (prefers (jolt-multifn-prefers mf))
          ;; and gvec.clj's two, which print as a vector and as a seq
          (keys (cons* jolt-nil (keyword "clojure.core" "Vec") (keyword "clojure.core" "VecSeq")
                       (map jolt-class-for pm-builtin-class-names))))
      ;; everything that allocates, interns a class (a lock of its own) or
      ;; registers a built-in is done first; the lock covers the table stores
      (let ((entries (map (lambda (k) (cons k (make-pm-builtin k))) keys))
            (prefs (map (lambda (row) (map jolt-class-for row)) pm-builtin-prefers))
            (subs (map (lambda (row) (new-mm-table)) pm-builtin-prefers)))
        (jolt-with-mutex mm-tbl-mu
          (for-each (lambda (e) (hashtable-set! methods (car e) (cdr e))) entries)
          (for-each
            (lambda (row fresh)
              (let ((sub (or (hashtable-ref prefers (car row) #f)
                             (begin (hashtable-set! prefers (car row) fresh) fresh))))
                (for-each (lambda (b) (hashtable-set! sub b #t)) (cdr row))))
            prefs subs)
          (mm-epoch-bump!))))))

;; The hook. printing.ss consults it before its native arms, so a user method IS
;; the printer for its type: it fires from pr/prn/pr-str and nested inside
;; collections, and a record or host class renders through it instead of the
;; arm the library that provided the class registered -- ring's session store,
;; for one, round-trips a java.time.Instant through a custom print-method.
;;
;; Two lookups. First the type tag the multimethod dispatches on (a record's
;; class name, or the :jolt/... tag of a built-in). Then the value's class,
;; resolved the way the JVM resolves print-method: a direct key, else every key
;; the class isa? (supers, and keywords it was derived from), the dominant one by
;; isa? and prefer-method, and an ambiguity raises as there. So a method on
;; IPersistentMap prints sorted maps but not records (IRecord is preferred), and
;; one on IPersistentCollection reaches a queue but not a vector
;; (IPersistentVector is more specific). A built-in answer means jolt's native
;; printer, which is what keeps ordinary printing on the fast path; only a user's
;; method is handed back. :default is never consulted -- it falls back to
;; __pr-str1, which returns here.
;;
;; The class lookup has to stay off the cost of printing. Resolving a class per
;; printed value -- its name, a class token, a scan of the table -- printed a
;; vector of 200k longs 3x slower once any class-keyed method existed. So:
;;  - The answer is memoized by class name, per generation of everything it
;;    depends on: the multimethod epoch (defmethod/prefer-method), the hierarchy
;;    value (derive), and the class graph's epoch (a library grafting supers).
;;  - With no user method a class can reach (no non-built-in class key, and no
;;    class derived from anything in the hierarchy), nothing is resolved at all.
;;  - The runtime's own values -- numbers, strings, keywords, symbols, chars,
;;    booleans, vectors, hash maps, hash sets and seqs -- have a fixed set of
;;    classes each (host-class.ss jolt-class-base; class-fast-name answers for
;;    exactly these). Per generation each such kind is decided once, by resolving
;;    all its classes; a kind no user method reaches skips the class lookup
;;    entirely, so a UUID printer costs a 10k-entry map of keywords and vectors
;;    one predicate chain and a vector-ref per value.
;;
;; The tag lookup does not probe the method table itself either: with the
;; built-ins' class keys in it, a keyword tag colliding with a class token in a
;; bucket paid jolt='s arm walk, and printing ran 3-4x slower. It probes a copy
;; of the table's user entries taken per generation, leaving out the built-ins,
;; :default and every class key: a class key is the class lookup's to find, and
;; a tag only names a class when :type metadata says so, which is checked apart.
;;
;; The state is one immutable vector published whole, so a reader never pairs a
;; new generation with an old answer:
;;   #(mm-epoch methods-table hierarchy graph-epoch user-keys? names kinds direct
;;     answers)
;; direct is that copy of the user entries. names maps a class name to the user
;; method or #f; a miss copies the table and publishes the copy, so a reader never
;; sees a table another thread is resizing. kinds holds per kind whether a user
;; method reaches one of its classes: 'unknown, #t (resolve per value) or #f.
;;
;; answers settles a value of a runtime kind whole, tag and class together. A
;; value of one of those kinds with no metadata has a fixed tag (pm-kind-tags; a
;; map's is its :jolt/type entry when it has one, checked per map), so per
;; generation each kind is answered once: the tag's user method, else #t when
;; its class lookup is live, else #f. Such a value then costs the kind test, a
;; metadata read and a vector-ref -- no jolt-type, whose arm walk and base cond
;; were most of what a single tag-keyed method added to printing a map of
;; vectors. A value with metadata (:type can name anything) takes the full path.
;; Filling a slot in kinds or answers is idempotent, so two threads deciding one
;; kind write one answer.
(define pm-kind-classes
  (vector
    '("java.lang.Double" "java.lang.Long" "clojure.lang.BigInt" "clojure.lang.Ratio" "java.lang.Number")
    '("java.lang.String")
    '("clojure.lang.Keyword")
    '("clojure.lang.Symbol")
    '("java.lang.Character")
    '("java.lang.Boolean")
    '("clojure.lang.MapEntry" "clojure.lang.APersistentVector$SubVector" "clojure.lang.PersistentVector")
    '("clojure.lang.PersistentArrayMap" "clojure.lang.PersistentHashMap")
    '("clojure.lang.PersistentHashSet")
    (cons* "clojure.lang.LazySeq" "clojure.lang.PersistentList$EmptyList"
           (vector->list seq-kind-class-v))))
(define (pm-kind x)
  (cond ((number? x) 0) ((string? x) 1) ((keyword? x) 2) ((symbol-t? x) 3)
        ((char? x) 4) ((boolean? x) 5) ((pvec? x) 6) ((pmap? x) 7) ((pset? x) 8)
        ((or (cseq? x) (empty-list-t? x) (jolt-lazyseq? x)) 9)
        (else #f)))
(define pm-kind-tags
  (vector (keyword #f "number") (keyword #f "string") (keyword #f "keyword")
          (keyword #f "symbol") (keyword #f "char") (keyword #f "boolean")
          (keyword #f "vector") (keyword #f "map") (keyword #f "set") (keyword #f "seq")))
(define pm-state (vector -1 #f #f -1 #f #f #f #f #f))
(define pm-hier-cell #f)
(define (pm-hierarchy mf)
  (let ((h (jolt-multifn-hierarchy mf)))
    (if h
        (mm-hierarchy-value h)
        ;; the global one is an atom in a var nothing binds: its root, then the
        ;; atom's value, two field reads on every printed value
        (begin
          (unless pm-hier-cell (set! pm-hier-cell (jolt-var "clojure.core" "global-hierarchy")))
          (let ((a (var-cell-root pm-hier-cell)))
            (if (jolt-atom? a) (jolt-atom-val a) (mm-hierarchy-value a)))))))
;; Does the hierarchy derive any class from anything? A keyword key reaches a
;; class only through such a derivation.
(define (pm-hier-derives-class? hier)
  (let ((ps (if (pmap? hier) (jolt-get hier (keyword #f "parents") jolt-nil) hier)))
    (if (pmap? ps)
        (pmap-fold ps (lambda (k v a) (or a (jclass? k))) #f)
        #t)))
(define (pm-user-entries mf tbl)
  (let-values (((ks vs) (jolt-with-mutex mm-tbl-mu (hashtable-entries tbl))))
    (let ((direct (new-mm-table))
          (default (jolt-multifn-default mf)))
      (let loop ((i 0) (class-keys? #f))
        (if (fx< i (vector-length ks))
            (let ((k (vector-ref ks i)) (m (vector-ref vs i)))
              (cond ((or (pm-builtin? m) (jolt= k default)) (loop (fx+ i 1) class-keys?))
                    ((jclass? k) (loop (fx+ i 1) #t))
                    (else (hashtable-set! direct k m) (loop (fx+ i 1) class-keys?))))
            (values class-keys? direct))))))
(define (pm-current-state mf tbl)
  (let* ((st pm-state)
         (e (let ((e jolt-mm-epoch)) (memory-order-acquire) e))
         (hier (pm-hierarchy mf))
         (g jch-graph-epoch))
    (if (and (fx= (vector-ref st 0) e) (eq? (vector-ref st 1) tbl)
             (eq? (vector-ref st 2) hier) (fx= (vector-ref st 3) g))
        st
        (let-values (((class-keys? direct) (pm-user-entries mf tbl)))
          (let ((st2 (vector e tbl hier g (or class-keys? (pm-hier-derives-class? hier))
                             (make-hashtable string-hash string=?)
                             (make-vector (vector-length pm-kind-classes) 'unknown)
                             direct
                             (make-vector (vector-length pm-kind-classes) 'unknown))))
            (memory-order-release)
            (set! pm-state st2)
            st2)))))
;; the method print-method resolves for the class named cname, built-in or not;
;; #f when none, and an ambiguity raises as dispatch does
(define (pm-resolve-class mf tbl cname)
  (let ((c (jolt-class-for cname)))
    (or (hashtable-ref tbl c #f) (mm-find-isa mf c))))
(define (pm-user-answer m) (and m (not (pm-builtin? m)) m))
(define (pm-kind-live? mf tbl st k)
  (let* ((kinds (vector-ref st 6))
         (v (vector-ref kinds k)))
    (if (eq? v 'unknown)
        (let ((live (let loop ((cs (vector-ref pm-kind-classes k)))
                      (and (pair? cs)
                           (or (guard (e (#t #t))   ; ambiguous: let the value's own lookup raise
                                 (and (pm-user-answer (pm-resolve-class mf tbl (car cs))) #t))
                               (loop (cdr cs)))))))
          (vector-set! kinds k live)
          live)
        v)))
;; the answer for a value of kind k that carries no metadata: its tag's user
;; method, #t to resolve its class, or #f when no user method reaches it
(define (pm-kind-answer mf tbl st k)
  (let* ((answers (vector-ref st 8))
         (v (vector-ref answers k)))
    (if (eq? v 'unknown)
        (let ((a (or (hashtable-ref (vector-ref st 7) (vector-ref pm-kind-tags k) #f)
                     (and (vector-ref st 4) (pm-kind-live? mf tbl st k)))))
          (vector-set! answers k a)
          a)
        v)))
;; does x, of kind k, print by its kind's fixed tag? Numbers, strings, keywords,
;; chars and booleans hold no metadata; the rest must have none, and a map no
;; :jolt/type entry while some tag key could match one.
(define-syntax pm-plain?
  (syntax-rules ()
    ((_ k* x* direct*)
     (let ((k k*) (x x*))
       (or (fx<? k 3) (fx=? k 4) (fx=? k 5)
           (and (jolt-nil? (jolt-meta x))
                (or (not (fx=? k 7))
                    (fx=? 0 (hashtable-size direct*))
                    (jolt-nil? (jolt-get x pm-jtype-kw jolt-nil)))))))))
(define pm-jtype-kw (keyword "jolt" "type"))
(define (pm-class-method mf tbl st x)
  (and (vector-ref st 4)
       (let ((k (pm-kind x)))
         (and (or (not k) (pm-kind-live? mf tbl st k))
              (let ((c (jolt-class-name x)))
                (and (string? c)
                     (let* ((names (vector-ref st 5))
                            (hit (hashtable-ref names c 'miss)))
                       (if (eq? hit 'miss)
                           (let ((m (pm-user-answer (pm-resolve-class mf tbl c)))
                                 (names2 (hashtable-copy names #t)))
                             (hashtable-set! names2 c m)
                             (memory-order-release)
                             ;; only over the state this read: a newer generation wins
                             (when (eq? pm-state st)
                               (let ((st2 (vector-copy st)))
                                 (vector-set! st2 5 names2)
                                 (set! pm-state st2)))
                             m)
                           hit))))))))

;; Resolved once: var-deref rebuilds "clojure.core/print-method" and hashes it on
;; every call, which this pays per printed value. The cell is stable — def-var!
;; mutates the root in place — so caching it is sound under redefinition.
(define pm-cell #f)
(define (user-print-method x)
  (unless pm-cell (set! pm-cell (jolt-var "clojure.core" "print-method")))
  (let ((mf (var-cell-deref pm-cell)))
    (and (jolt-multifn? mf)
         (let* ((tbl (jolt-multifn-methods mf))
                (st (pm-current-state mf tbl)))
           ;; with no user entry at all -- the usual table, where every entry is
           ;; a built-in -- there is nothing to look up
           (if (and (fx=? 0 (hashtable-size (vector-ref st 7))) (not (vector-ref st 4)))
               #f
               (let ((k (pm-kind x)))
                 (if (and k (pm-plain? k x (vector-ref st 7)))
                     (let ((a (pm-kind-answer mf tbl st k)))
                       (if (eq? a #t) (pm-class-method mf tbl st x) a))
                     (let ((t (jolt-type x)))
                       (or (hashtable-ref (vector-ref st 7) t #f)
                           ;; (with-meta x {:type SomeClass}) dispatches on that class
                           (and (not (keyword? t)) (jclass? t) (pm-user-answer (hashtable-ref tbl t #f)))
                           (pm-class-method mf tbl st x))))))))))
(set-pr-user-method-write!
  (lambda (x p)
    (let ((m (user-print-method x)))
      (and m (begin (jolt-invoke m x (pr-sink-writer p)) #t)))))
(set-pr-user-method-render!
  (lambda (x)
    (let ((m (user-print-method x)))
      (and m
           (let ((port (open-output-string)))
             (jolt-invoke m x (make-print-port-writer port))
             (get-output-string port))))))

;; --- pipes ------------------------------------------------------------------
;; PipedInputStream/PipedOutputStream and PipedReader/PipedWriter: two ends of one
;; queue, for two threads. Both pairs are the same jpipe, holding bytes or
;; characters.
;;
;; A stream end is an ordinary in-stream/out-stream jhost over a CUSTOM Chez port,
;; so slurp, with-open, io/copy and instance? treat it like any other stream; the
;; extra state slot holds a box carrying the shared pipe, and close marks that
;; rather than closing the port. A reader or writer end is a jhost of its own over
;; the same box.
(define-record-type jpipe
  ;; buf is a ring, a bytevector or a string, holding count elements from head on.
  ;; It grows by doubling to limit elements, so a write costs its own length however
  ;; much is queued (`make pipescaling`). reader and writer are the Thread that last
  ;; read and last wrote, or #f: a pipe whose other end's thread has ended without a
  ;; close will never move again, and says so.
  (fields mu cv limit (mutable buf) (mutable head) (mutable count)
          (mutable wclosed?) (mutable rclosed?) (mutable connected?)
          (mutable reader) (mutable writer))
  (nongenerative jpipe-v4))
(define (new-jpipe empty limit)
  (make-jpipe (make-mutex) (jolt-make-cv) limit empty 0 0 #f #f #f #f #f))
(define pipe-initial-capacity 1024)
(define pipe-kept-capacity 65536)              ; a larger ring goes once it is read dry

(define (io-throw msg) (jolt-throw (jolt-host-throwable "java.io.IOException" msg)))

;; The ring. Called with mu held.
(define (pipe-buffer-length b) (if (string? b) (string-length b) (bytevector-length b)))
(define (pipe-buffer-copy! from start to at n)
  (if (string? to)
      (sa-string-copy-range! to at from start (fx+ start n))
      (bytevector-copy! from start to at n)))
;; the oldest N elements into TO, leaving them queued
(define (pipe-peek! p to at n)
  (let* ((buf (jpipe-buf p)) (head (jpipe-head p))
         (first (fxmin n (fx- (pipe-buffer-length buf) head))))
    (pipe-buffer-copy! buf head to at first)
    (pipe-buffer-copy! buf 0 to (fx+ at first) (fx- n first))))
(define (pipe-grow! p need)
  (let* ((old (jpipe-buf p))
         (cap (max need (min (jpipe-limit p)
                             (max pipe-initial-capacity (* 2 (pipe-buffer-length old))))))
         (new (if (string? old) (make-string cap) (na-new-bytes cap 0))))
    (pipe-peek! p new 0 (jpipe-count p))
    (jpipe-buf-set! p new)
    (jpipe-head-set! p 0)))
(define (pipe-append! p from start n)
  (when (fx>? n 0)
    (let ((count (jpipe-count p)))
      (when (fx>? (fx+ count n) (pipe-buffer-length (jpipe-buf p))) (pipe-grow! p (fx+ count n)))
      (let* ((buf (jpipe-buf p)) (cap (pipe-buffer-length buf))
             (tail (fxmodulo (fx+ (jpipe-head p) count) cap))
             (first (fxmin n (fx- cap tail))))
        (pipe-buffer-copy! from start buf tail first)
        (pipe-buffer-copy! from (fx+ start first) buf 0 (fx- n first)))
      (jpipe-count-set! p (fx+ count n)))))
(define (pipe-empty! p)
  (let ((buf (jpipe-buf p)))
    (when (fx>? (pipe-buffer-length buf) pipe-kept-capacity)
      (jpipe-buf-set! p (if (string? buf) (make-string 0) (make-bytevector 0)))))
  (jpipe-head-set! p 0)
  (jpipe-count-set! p 0))
(define (pipe-take! p to at n)
  (let* ((count (jpipe-count p)) (k (fxmin n count)))
    (pipe-peek! p to at k)
    (if (fx=? k count)
        (pipe-empty! p)
        (begin
          (jpipe-head-set! p (fxmodulo (fx+ (jpipe-head p) k) (pipe-buffer-length (jpipe-buf p))))
          (jpipe-count-set! p (fx- count k))))
    k))

;; What the JDK asks before a read and before a write, in its order. WAITED? is
;; whether the caller has already found nothing to do and waited.
(define (pipe-check-connected! p)
  (unless (jpipe-connected? p) (io-throw "Pipe not connected")))
(define (pipe-thread-ended? t) (and t (jthread-gone? (jhost-state t))))
(define (pipe-check-readable! p waited?)
  (pipe-check-connected! p)
  (when (jpipe-rclosed? p) (io-throw "Pipe closed"))
  (when (and (fx=? 0 (jpipe-count p)) (not (jpipe-wclosed? p)) (pipe-thread-ended? (jpipe-writer p)))
    (io-throw (if waited? "Pipe broken" "Write end dead"))))
(define (pipe-check-writable! p waited?)
  (pipe-check-connected! p)
  (when (or (jpipe-rclosed? p) (jpipe-wclosed? p)) (io-throw "Pipe closed"))
  (when (pipe-thread-ended? (jpipe-reader p))
    (io-throw (if waited? "Pipe broken" "Read end dead"))))

;; ATTEMPT under the pipe's lock until it answers something other than
;; jolt-cv-again. A THREAD blocks in between and a FIBER parks, because blocking its
;; carrier would stop the very fiber it waits for if both are on it (jolt-x1no).
;;
;; Nothing wakes the wait when the other end's thread just ends, so it looks again
;; every second, as the JDK's wait(1000) does. An interrupt that is already pending
;; is taken only by an attempt that has to wait, as there, which is why the first
;; one is made outside the interruptible wait.
(define pipe-recheck-ms 1000)
(define (throw-interrupted-io)
  (jolt-throw (jolt-host-throwable "java.io.InterruptedIOException" jolt-nil)))
(define (pipe-wait p attempt)
  (let ((r (jolt-with-mutex (jpipe-mu p) (attempt #f))))
    (if (eq? r jolt-cv-again)
        (let loop ()
          (or (jolt-cv-wait-interruptibly throw-interrupted-io (jpipe-mu p) (jpipe-cv p)
                (jolt-timeout pipe-recheck-ms)
                (lambda (timed-out?)
                  (let ((r (attempt #t)))
                    (if (and timed-out? (eq? r jolt-cv-again)) #f r))))
              (loop)))
        r)))

;; N elements of FROM into the pipe, waiting for room as often as it takes. Writing
;; none asks only that the pipe is connected, as on the JVM.
(define (pipe-write! p from start n)
  (if (fx=? n 0)
      (pipe-check-connected! p)
      (let ((me (current-thread-handle)))
        (let loop ((start start) (left n))
          (when (fx>? left 0)
            (let ((k (pipe-wait p
                       (lambda (waited?)
                         (pipe-check-writable! p waited?)
                         (jpipe-writer-set! p me)
                         (let ((k (fxmin left (fx- (jpipe-limit p) (jpipe-count p)))))
                           (if (fx<=? k 0)
                               jolt-cv-again
                               (begin
                                 (pipe-append! p from start k)
                                 (jolt-cv-wake! (jpipe-cv p))
                                 k)))))))
              (loop (fx+ start k) (fx- left k)))))))
  n)
;; Up to N (> 0) elements into TO, waiting for the first; the count, 0 at the end.
(define (pipe-read! p to at n)
  (let ((me (current-thread-handle)))
    (pipe-wait p
      (lambda (waited?)
        (pipe-check-readable! p waited?)
        (jpipe-reader-set! p me)
        (cond
          ((fx>? (jpipe-count p) 0)
           (let ((k (pipe-take! p to at n)))
             (jolt-cv-wake! (jpipe-cv p))
             k))
          ((jpipe-wclosed? p) 0)
          (else jolt-cv-again))))))
;; what is written and not yet read; none once the reader has closed
(define (pipe-available p) (jolt-with-mutex (jpipe-mu p) (jpipe-count p)))
;; TAIL (a string) is what a closing writer still owes; it does not wait for room, so
;; close never blocks.
(define (pipe-close-write! p tail)
  (jolt-with-mutex (jpipe-mu p)
    (when (and (jpipe-connected? p) (not (jpipe-rclosed? p)) (not (jpipe-wclosed? p)))
      (pipe-append! p tail 0 (string-length tail)))
    (jpipe-wclosed?-set! p #t)
    (jolt-cv-wake! (jpipe-cv p))))
(define (pipe-close-read! p)
  (jolt-with-mutex (jpipe-mu p)
    (jpipe-rclosed?-set! p #t)
    (pipe-empty! p)
    (jolt-cv-wake! (jpipe-cv p))))

;; connect points the writing end's box at the reading end's pipe. An end that has
;; been connected stays so, and is refused a second time. A reading end closed
;; before it is connected stays closed; one closed WRITING end a stream forgets,
;; and with REFUSE-CLOSED? (the character pair) either is refused, as on the JVM.
;; One lock for every connect, so two at once cannot both take an end.
(define pipe-connect-mu (make-mutex))
(define (pipe-connect! in-cell out-cell refuse-closed?)
  (jolt-with-mutex pipe-connect-mu
    (let ((in (unbox in-cell)) (out (unbox out-cell)))
      (when (or (jpipe-connected? in) (jpipe-connected? out)) (io-throw "Already connected"))
      (when (and refuse-closed? (or (jpipe-rclosed? in) (jpipe-wclosed? out)))
        (io-throw "Pipe closed"))
      (jolt-with-mutex (jpipe-mu in) (jpipe-connected?-set! in #t))
      (set-box! out-cell in))))

;; A pair of pipe classes: their names, the message a size <= 0 gets, a predicate
;; and a maker for each end, an end's box, and whether connect refuses a closed end.
(define-record-type pipe-pair
  (fields in-class out-class size-message in? out? make-in make-out cell refuse-closed?)
  (nongenerative pipe-pair-v1))
(define (pipe-in-connect! pair self other)
  (cond ((jolt-nil? other)
         (throw-jvm 'NullPointerException
                    (jolt-null-invoke (string-append (pipe-pair-out-class pair) ".connect("
                                                     (pipe-pair-in-class pair) ")")
                                      "src")))
        (((pipe-pair-out? pair) other) (pipe-pair-connect! pair self other))
        (else (jolt-checkcast-fail other (pipe-pair-out-class pair)))))
(define (pipe-out-connect! pair self other)
  (cond ((jolt-nil? other) (throw-jvm 'NullPointerException jolt-nil))
        (((pipe-pair-in? pair) other) (pipe-pair-connect! pair other self))
        (else (jolt-checkcast-fail other (pipe-pair-in-class pair)))))
(define (pipe-pair-connect! pair in out)
  (let ((cell (pipe-pair-cell pair)))
    (pipe-connect! (cell in) (cell out) (pipe-pair-refuse-closed? pair))
    jolt-nil))
;; The reading end is made with a size, a source, both or neither; the writing end
;; with a sink or nothing.
(define (register-pipe-ctors! pair)
  (define (make-in size)
    (unless (> size 0) (throw-jvm 'IllegalArgumentException (pipe-pair-size-message pair)))
    ((pipe-pair-make-in pair) size))
  (define (make-in-over source size)
    (let ((self (make-in size))) (pipe-in-connect! pair self source) self))
  (define (source? x) (or (jolt-nil? x) ((pipe-pair-out? pair) x)))
  (define (no-in) (throw-no-ctor (pipe-pair-in-class pair)))
  (define (no-out) (throw-no-ctor (pipe-pair-out-class pair)))
  (define in-ctor
    (case-lambda
      (() (make-in 1024))
      ((x) (cond ((ctor-int-arg? x) (make-in x))
                 ((source? x) (make-in-over x 1024))
                 (else (no-in))))
      ;; the one constructor of two, so its arguments are converted, not matched
      ((x size) (if (source? x)
                    (make-in-over x (jolt-box-int size))
                    (jolt-checkcast-fail x (pipe-pair-out-class pair))))
      ((x size . more) (no-in))))
  (define out-ctor
    (case-lambda
      (() ((pipe-pair-make-out pair)))
      ((sink)
       (let ((self ((pipe-pair-make-out pair)))) (pipe-out-connect! pair self sink) self))
      ((sink . more) (no-out))))
  (define (reg! class ctor) (reg-ctor! (list (jch-last-segment class) class) ctor))
  (reg! (pipe-pair-in-class pair) in-ctor)
  (reg! (pipe-pair-out-class pair) out-ctor))

;; --- PipedInputStream / PipedOutputStream
;; The pipe behind a stream, or #f when it is an ordinary file/array stream.
(define (piped-cell x)
  (let ((st (and (jhost? x) (jhost-state x))))
    (and (vector? st) (fx>? (vector-length st) 3) (vector-ref st 3))))
(define (piped-pipe x) (let ((c (piped-cell x))) (and c (unbox c))))
(define (piped-in-stream? x) (and (in-stream? x) (piped-cell x) #t))
(define (piped-out-stream? x) (and (out-stream? x) (piped-cell x) #t))
;; A byte pipe has no limit: its size is checked and otherwise unused, and a writer
;; never waits for the reader (test/conformance/known-divergences.edn).
(define (new-byte-pipe) (new-jpipe (make-bytevector 0) (most-positive-fixnum)))
(define (make-piped-in-stream size)
  (let* ((cell (box (new-byte-pipe)))
         (port (make-custom-binary-input-port
                "piped-input"
                (lambda (bv start count) (pipe-read! (unbox cell) bv start count))
                #f #f (lambda () #f))))
    (stream-classed! (make-jstream "in-stream" (vector port #f 0 cell) (new-stream-lock)) "java.io.PipedInputStream")))
;; Writes go to the pipe itself (out-stream-put!); the port serves a writer or
;; another stream made over this one, which flushes it.
(define (make-piped-out-stream)
  (let* ((cell (box (new-byte-pipe)))
         (port (make-custom-binary-output-port
                "piped-output"
                (lambda (bv start count) (pipe-write! (unbox cell) bv start count))
                #f #f (lambda () #f))))
    (stream-classed! (make-jstream "out-stream" (vector port #f #f cell #f #f #f #f) #f)
                     "java.io.PipedOutputStream")))
(define byte-pipe-pair
  (make-pipe-pair "java.io.PipedInputStream" "java.io.PipedOutputStream" "Pipe Size <= 0"
                  piped-in-stream? piped-out-stream? make-piped-in-stream make-piped-out-stream
                  piped-cell #f))
(register-pipe-ctors! byte-pipe-pair)
;; PipedInputStream.connect(PipedOutputStream) and its mirror; a stream that is no
;; pipe has no such method.
(define (pipe-connect-method self other)
  (cond ((piped-out-stream? self) (pipe-out-connect! byte-pipe-pair self other))
        ((piped-in-stream? self) (pipe-in-connect! byte-pipe-pair self other))
        (else (dispatch-miss self "connect" (list other)))))

;; --- PipedReader / PipedWriter
;; A reader or writer whose state is #(the box). This pair has the JDK's limit: a
;; writer waits while the pipe is full. What it holds is jolt characters, code
;; points, so a supplementary character takes one place of the size, not two, and a
;; surrogate unit written alone waits for its partner (sink-text) as in any writer.
(define (piped-reader? x) (and (jhost? x) (string=? (jhost-tag x) "piped-reader")))
(define (piped-writer? x) (and (jhost? x) (string=? (jhost-tag x) "piped-writer")))
(define (char-pipe-cell x) (vector-ref (jhost-state x) 0))
(define (char-pipe x) (unbox (char-pipe-cell x)))
;; no lock: the pipe has its own, which a reader that waits gives up
(define (make-char-pipe-end tag size)
  (make-jstream tag (vector (box (new-jpipe (make-string 0) size))) #f))
(define char-pipe-pair
  (make-pipe-pair "java.io.PipedReader" "java.io.PipedWriter" "Pipe size <= 0"
                  piped-reader? piped-writer?
                  (lambda (size) (make-char-pipe-end "piped-reader" size))
                  (lambda () (make-char-pipe-end "piped-writer" 1))
                  char-pipe-cell #t))
(register-pipe-ctors! char-pipe-pair)

(define (piped-reader-check! self)
  (let ((p (char-pipe self)))
    (jolt-with-mutex (jpipe-mu p) (pipe-check-readable! p #f))))
(define (piped-reader-read-char self)
  (let ((s (make-string 1)))
    (if (fx=? 0 (pipe-read! (char-pipe self) s 0 1)) -1 (->num (char->integer (string-ref s 0))))))
;; read(char[]) takes the array's length before anything else; read(char[],int,int)
;; asks about the pipe first.
(define (piped-reader-read-into self rest)
  (when (and (null? (cdr rest)) (jolt-nil? (car rest))) (throw-null-array "cbuf"))
  (unless (or (jolt-nil? (car rest)) (char-array-arg? (car rest)))
    (no-method-throw "read" self (length rest)))
  (piped-reader-check! self)
  (let-values (((buf off len) (reader-read-buf-args rest)))
    (if (fx=? len 0)
        (->num 0)
        (let* ((v (jolt-array-vec buf))
               (direct? (string? v))
               (to (if direct? v (make-string len)))
               (at (if direct? off 0))
               (n (pipe-read! (char-pipe self) to at len)))
          (unless direct?
            (do ((i 0 (fx+ i 1))) ((fx=? i n)) (ja-set! buf (fx+ off i) (string-ref to i))))
          (if (fx=? n 0) -1 (->num n))))))
(define (piped-reader-drain self)
  (let ((out (open-output-string)) (s (make-string 4096)))
    (let loop ()
      (let ((n (pipe-read! (char-pipe self) s 0 4096)))
        (if (fx=? n 0)
            (get-output-string out)
            (begin (put-string out s 0 n) (loop)))))))
;; java.io.Reader.transferTo is every Reader's
(for-each (lambda (tag) (register-host-methods! tag (list (cons "transferTo" reader-transfer-to!))))
          '("char-reader" "string-reader" "char-array-reader" "reader-adapter" "pushback-reader"
            "line-numbering-pushback-reader"))
(register-host-methods! "piped-reader"
  (list
   (cons "skip" reader-skip!)
   (cons "transferTo" reader-transfer-to!)
   (cons "markSupported" reader-no-mark?)
   (cons "mark" reader-no-mark!)
   (cons "reset" reader-no-reset!)
   (cons "read" (with-charbuffer-read
                 (lambda (self . rest)
                   (if (null? rest)
                       (piped-reader-read-char self)
                       (piped-reader-read-into self rest)))))
   (cons "ready" (lambda (self)
                   (piped-reader-check! self)
                   (fx>? (pipe-available (char-pipe self)) 0)))
   (cons "close" (lambda (self) (pipe-close-read! (char-pipe self)) jolt-nil))
   (cons "connect" (lambda (self w) (pipe-in-connect! char-pipe-pair self w)))
   (cons "toString" host-object-tostring)))

;; A half refused by the pipe must not be left waiting for its partner, so the pipe
;; is asked before sink-text takes one.
(define (piped-writer-write! self x . rest)
  (let ((p (char-pipe self)))
    ;; write(char[],int,int) asks about the pipe before the range
    (when (char-array-arg? x)
      (pipe-check-connected! p)
      (when (and (pair? rest) (pair? (cdr rest)))
        (check-from-index-size (jolt-box-int (car rest)) (jolt-box-int (cadr rest)) (ja-len x) #f)))
    (let ((piece (writer-piece-range self x rest)))
      (unless (string? piece)
        (jolt-with-mutex (jpipe-mu p) (pipe-check-writable! p #f)))
      (let ((s (sink-text self piece)))
        (pipe-write! p s 0 (string-length s)))))
  jolt-nil)
(register-host-methods! "piped-writer"
  (list
   (cons "append" writer-append!)
   (cons "write" piped-writer-write!)
   ;; nothing is held back, so there is nothing to flush
   (cons "flush" (lambda (self)
                   (let ((p (char-pipe self)))
                     (when (and (jpipe-connected? p) (or (jpipe-rclosed? p) (jpipe-wclosed? p)))
                       (io-throw "Pipe closed")))
                   jolt-nil))
   (cons "close" (lambda (self) (pipe-close-write! (char-pipe self) (sink-text self "")) jolt-nil))
   (cons "connect" (lambda (self r) (pipe-out-connect! char-pipe-pair self r)))
   (cons "toString" host-object-tostring)))
