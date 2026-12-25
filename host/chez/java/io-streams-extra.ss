;; io-streams-extra.ss — lazy java.io.RandomAccessFile and
;; PipedInputStream / PipedOutputStream, extracted from io-streams.ss.
;; Loaded on first reference (lazy-shims.ss) after io-streams.ss.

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
;; (buf) or (buf off len) -> buf, off, len; a range outside the array is the
;; JDK's IndexOutOfBoundsException, which carries no message
(define (raf-buffer-args who args)
  (cond ((and (pair? args) (null? (cdr args)))
         (when (jolt-nil? (car args)) (raf-null-array!))
         (values (car args) 0 (ja-len (car args))))
        ((and (pair? args) (pair? (cdr args)) (pair? (cddr args)) (null? (cdddr args)))
         (when (jolt-nil? (car args)) (raf-null-array!))
         (let ((off (jnum->exact (cadr args))) (len (jnum->exact (caddr args))))
           (check-from-index-size off len (ja-len (car args)) #t)
           (values (car args) off len)))
        (else (throw-jvm 'IllegalArgumentException
                         (string-append "No matching method " who " found taking "
                                        (number->string (length args)) " args for class java.io.RandomAccessFile")))))
;; Read up to LEN bytes into BUF at OFF, as many as the file has. The count, or
;; #f at end of file; LEN 0 is 0 even there.
(define (raf-read-into! self buf off len)
  (let ((port (raf-port self)))
    (if (fx=? len 0)
        0
        (let* ((tmp (make-bytevector len))
               (n (get-bytevector-n! port tmp 0 len)))
          (if (or (eof-object? n) (fx=? n 0))
              #f
              (begin (ja-bv->bytes! tmp 0 buf off n) n))))))
(define (raf-length self)
  (let ((port (raf-port self)))
    (when (raf-writable? self) (flush-output-port port))
    (port-length port)))

(define (raf-data-emit! self bv)
  (let ((port (raf-writable-port self)))
    (put-bytevector port bv)
    (flush-output-port port)))
(define (raf-data-emit1! self b)
  (let ((port (raf-writable-port self)))
    (put-u8 port (bitwise-and b #xff))
    (flush-output-port port)))
(define raf-ops (data-ops-port raf-port))

;; --- piped streams ----------------------------------------------------------
;; A PipedOutputStream and its PipedInputStream share one buffer: the reader
;; blocks until the writer produces or closes. jolt runs futures on real OS
;; threads, which is what makes a pipe useful — ring.util.io/piped-input-stream
;; streams a response body out of one.
;;
;; Each end is an ordinary in-stream/out-stream jhost over a CUSTOM Chez port, so
;; slurp, with-open, io/copy and instance? treat it like any other stream. The
;; extra state slot holds a box carrying the shared pipe: connect makes both ends
;; point at one, and close marks it rather than closing the port.
(define-record-type jpipe
  ;; The chunk queue is a front/rear list pair — the standard amortized-O(1)
  ;; two-list queue. front holds bytevectors oldest-first (the dequeue end, with
  ;; `pos` bytes of its head already handed out); rear holds newly written chunks
  ;; newest-first and reverses onto front when front drains. A write is one cons,
  ;; where a single `chunks` list re-copied per write cost O(N^2) over N writes —
  ;; under the pipe mutex (`make pipescaling` gates the shape). nbytes counts
  ;; what is queued and unread, so available is O(1).
  (fields mu cv (mutable front) (mutable rear) (mutable pos) (mutable nbytes)
          (mutable wclosed?) (mutable rclosed?))
  (nongenerative jpipe-v2))
(define (new-jpipe) (make-jpipe (make-mutex) (jolt-make-cv) '() '() 0 0 #f #f))

;; the queue's dequeue end, rebalancing rear->front when front has drained.
(define (jpipe-front! p)
  (let ((f (jpipe-front p)))
    (if (pair? f)
        f
        (let ((f (reverse (jpipe-rear p))))
          (jpipe-front-set! p f)
          (jpipe-rear-set! p '())
          f))))


(define (jpipe-write! p bv start count)
  (jolt-with-mutex (jpipe-mu p)
    (when (jpipe-rclosed? p) (io-throw "Read end dead"))
    (when (jpipe-wclosed? p) (io-throw "Pipe closed"))
    (let ((chunk (make-bytevector count)))
      (bytevector-copy! bv start chunk 0 count)
      (jpipe-rear-set! p (cons chunk (jpipe-rear p)))
      (jpipe-nbytes-set! p (+ (jpipe-nbytes p) count))
      (jolt-cv-wake! (jpipe-cv p))))
  count)

;; Waits while the pipe is empty and the writer is still open. A THREAD blocks,
;; which releases the mutex so a writer can run; a FIBER parks, because blocking
;; its carrier would stop every other fiber on it until the writer wrote — and if
;; the writer is a fiber on that same carrier, forever (jolt-x1no).
(define (jpipe-read! p bv start count)
  (jolt-cv-wait (jpipe-mu p) (jpipe-cv p) #f
    (lambda (_timed-out?)
      (cond
        ((jpipe-rclosed? p) (io-throw "Pipe closed"))
        ((pair? (jpipe-front! p))
         (let* ((head (car (jpipe-front p)))
                (avail (- (bytevector-length head) (jpipe-pos p)))
                (n (min avail count)))
           (bytevector-copy! head (jpipe-pos p) bv start n)
           (if (= n avail)
               (begin (jpipe-front-set! p (cdr (jpipe-front p))) (jpipe-pos-set! p 0))
               (jpipe-pos-set! p (+ (jpipe-pos p) n)))
           (jpipe-nbytes-set! p (- (jpipe-nbytes p) n))
           n))
        ((jpipe-wclosed? p) 0)                      ; writer done: end of stream
        (else jolt-cv-again)))))

;; PipedInputStream.available: what the writer has queued and the reader has not
;; taken yet. The queue IS the buffer here, so this is exact rather than an
;; estimate — the running byte count writes maintain and reads drain.
(define (pipe-available p)
  (jolt-with-mutex (jpipe-mu p)
    (when (jpipe-rclosed? p) (io-throw "Pipe closed"))
    (jpipe-nbytes p)))

(define (pipe-close-write! p)
  (jolt-with-mutex (jpipe-mu p)
    (jpipe-wclosed?-set! p #t)
    (jolt-cv-wake! (jpipe-cv p))))
(define (pipe-close-read! p)
  (jolt-with-mutex (jpipe-mu p)
    (jpipe-rclosed?-set! p #t)
    (jolt-cv-wake! (jpipe-cv p))))


;; connect joins the two ends onto ONE pipe. Either end may be the receiver, and
;; either may already have been connected, so both boxes are pointed at the same
;; buffer rather than one adopting the other's.
(define (pipe-connect! a b)
  (let ((ca (piped-cell a)) (cb (piped-cell b)))
    (unless (and ca cb) (io-throw "Not a piped stream"))
    (let ((shared (unbox ca)))
      (set-box! cb shared))))

(define (make-piped-in-stream . rest)
  (let* ((cell (box (new-jpipe)))
         (port (make-custom-binary-input-port
                "piped-input"
                (lambda (bv start count) (jpipe-read! (unbox cell) bv start count))
                #f #f (lambda () #f)))
         (self (stream-classed! (make-jhost "in-stream" (vector port #f 0 cell)) "java.io.PipedInputStream")))
    (when (pair? rest) (pipe-connect! self (car rest)))
    self))

(define (make-piped-out-stream . rest)
  (let* ((cell (box (new-jpipe)))
         (port (make-custom-binary-output-port
                "piped-output"
                (lambda (bv start count) (jpipe-write! (unbox cell) bv start count))
                #f #f (lambda () #f)))
         (self (stream-classed! (make-jhost "out-stream" (vector port #f #f cell #f #f #f #f))
                                "java.io.PipedOutputStream")))
    (when (pair? rest) (pipe-connect! self (car rest)))
    self))

;; ---- registrations --------------------------------------------------------

(hashtable-set! jhost-tag->fqn "random-access-file" "java.io.RandomAccessFile")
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
           (let ((port (raf-writable-port self)))
             (if (number? x)
                 (put-u8 port (bitwise-and (jnum->exact x) #xff))
                 (let-values (((buf off len) (raf-buffer-args "write" (cons x rest))))
                   (put-bytevector port (na-bytearray->bv buf) off len)))
             (flush-output-port port)
             jolt-nil)))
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
                                #t (raf-writable? self)))))))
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
                (make-jhost "random-access-file"
                            (vector (open-file-input-port p (file-options) (buffer-mode none)) #f))
                p #f)
              (file-stream-note!
                (make-jhost "random-access-file"
                            (vector (open-file-input/output-port p (file-options no-fail no-truncate) (buffer-mode none))
                                    #t))
                p #f)))))))

(set-pipe-ops! pipe-available pipe-close-read! pipe-close-write!)
(register-host-methods! "in-stream"
  (list (cons "connect" (lambda (self other) (pipe-connect! self other) jolt-nil))))
(register-host-methods! "out-stream"
  (list (cons "connect" (lambda (self other) (pipe-connect! self other) jolt-nil))))

(register-class-ctor! "PipedInputStream" make-piped-in-stream)
(register-class-ctor! "java.io.PipedInputStream" make-piped-in-stream)
(register-class-ctor! "PipedOutputStream" make-piped-out-stream)
(register-class-ctor! "java.io.PipedOutputStream" make-piped-out-stream)
