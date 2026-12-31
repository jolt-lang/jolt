;; host-faults.ss — a fault the host itself raised becomes a typed throwable.
;;
;; Every operation site is meant to throw a typed jolt throwable before Chez can
;; raise, but a primitive handed the wrong value (string-append on nil, string-ref
;; past the end) raises a raw Chez condition, and a catch used to bind that
;; condition as it was: (class e) answered :object, ex-message nil, (instance?
;; Exception e) false, and only a broad clause matched it. jolt-unwrap-throw
;; (rt.ss) hands every raw condition through jolt-fault->throwable, so what a
;; catch binds always has the class, the message and the Throwable surface of a
;; host throwable, and catch clauses dispatch on that class like on any other.
;;
;; The class comes from the condition's message template and `who` — how Chez
;; names each kind of fault — mapped to the class the same misuse raises on the
;; JVM: a nil argument is a NullPointerException, a wrong-typed one a
;; ClassCastException, a bad index an IndexOutOfBoundsException (String's own
;; subclass from a string primitive), a wrong argument count an ArityException,
;; division by zero or overflow an ArithmeticException, an i/o failure an
;; IOException (FileNotFoundException for a missing file), heap exhaustion an
;; OutOfMemoryError. Anything unrecognised is a RuntimeException: a
;; (catch Exception e) still admits it, a (catch ArithmeticException e) no
;; longer does.
;;
;; One throwable per condition. The same fault observed twice (a future's deref
;; and its .getCause, a rethrow) is one identity, and the throwable finds its
;; condition again for the stack trace: Chez attaches the raise-time continuation
;; to the condition, and jolt-error-continuation (source-registry.ss) reads it
;; through jolt-fault-condition-of. Both maps are ephemeron tables — the
;; throwable and its condition reference each other only through the tables, so
;; neither keeps the other alive once jolt code drops it. A fault can be raised
;; on any thread; the tables are mutex-guarded. Error path only, never per call.

(define fault-throwables (make-ephemeron-eq-hashtable))   ; condition -> throwable
(define fault-conditions (make-ephemeron-eq-hashtable))   ; throwable -> condition
(define fault-mutex (make-mutex))

;; Substring test on a message template. Local so classification depends on
;; nothing loaded after this file: a fault raised while the runtime is still
;; loading is classified too.
(define (fault-template-has? m s)
  (let ((n (string-length m)) (k (string-length s)))
    (let loop ((i 0))
      (cond ((fx>? (fx+ i k) n) #f)
            ((string=? (substring m i (fx+ i k)) s) #t)
            (else (loop (fx+ i 1)))))))

(define string-index-whos
  '(string-ref substring string-copy string-set! string-fill! substring-fill! string-copy!))
;; The proven ^doubles path (jolt-flaget / jolt-flaset, natives-array.ss) relies
;; on flvector-ref's own range check — a pre-check there costs ~1ns per access —
;; so its escaping condition IS the array bounds error, and the unboxed
;; ^longs/^ints/^bytes reads (jolt-vaget / jolt-vaset) work the same way over
;; their own backings. Nothing else in the runtime reaches these primitives: an
;; fxvector, a flvector and a bytevector-s8 accessor exist HERE only as an
;; array's backing, and the generic array path pre-checks and throws typed.
(define array-index-whos
  '(flvector-ref flvector-set! fxvector-ref fxvector-set!
    bytevector-s8-ref bytevector-s8-set!))

;; The unboxed paths' range check sees the index after the JVM would have
;; refused it: an index outside the int range is RT.intCast's
;; ArithmeticException (or, past the long range, its IllegalArgumentException),
;; not an out-of-bounds read. index-int-check! (collections.ss) is that rule;
;; this asks it, and answers the throwable it raises as (class . message).
(define (array-index-int-refusal c)
  (and (who-condition? c) (memq (condition-who c) array-index-whos)
       (irritants-condition? c)
       (let ((irr (condition-irritants c)))
         (and (list? irr) (= (length irr) 2)
              (let ((i (car irr)))
                (and (integer? i) (exact? i)
                     (not (and (fixnum? i) (fx<=? -2147483648 i 2147483647)))
                     (if (and (>= i -9223372036854775808) (<= i 9223372036854775807))
                         (cons "java.lang.ArithmeticException" "integer overflow")
                         (cons "java.lang.IllegalArgumentException"
                               (string-append "Value out of range for long: " (number->string i))))))))))
(define (fault-class c)
  (let ((r (array-index-int-refusal c)))
    (cond (r (car r))
          ((array-cast-miss-of c) => (lambda (miss) (array-cast-fault-class (array-cast-miss-value miss))))
          (else (fault-class-of c)))))
(define (fault-class-of c)
  (let* ((m (if (message-condition? c) (condition-message c) ""))
         (m (if (string? m) m ""))
         (irr (if (irritants-condition? c) (condition-irritants c) '()))
         (irr (if (list? irr) irr '()))
         (who (and (who-condition? c) (condition-who c)))
         (has? (lambda (s) (fault-template-has? m s)))
         ;; a nil among the irritants is the value the primitive choked on
         (nil-or-cast (lambda ()
                        (if (exists (lambda (x) (jolt-nil? x)) irr)
                            "java.lang.NullPointerException"
                            "java.lang.ClassCastException"))))
    (cond
      ((i/o-file-does-not-exist-error? c) "java.io.FileNotFoundException")
      ((or (i/o-error? c) (closed-port-fault? c)) "java.io.IOException")
      ((has? "out of memory") "java.lang.OutOfMemoryError")
      ((or (has? "is not a valid index") (has? "are not valid start/end indices") (has? "is out of range"))
       (cond ((memq who string-index-whos) "java.lang.StringIndexOutOfBoundsException")
             ((memq who array-index-whos) "java.lang.ArrayIndexOutOfBoundsException")
             (else "java.lang.IndexOutOfBoundsException")))
      ((or (has? "incorrect argument count") (has? "incorrect number of arguments"))
       "clojure.lang.ArityException")
      ((has? "attempt to apply non-procedure") (nil-or-cast))
      ((or (has? "undefined for") (has? "divide by zero") (has? "overflow")) "java.lang.ArithmeticException")
      ;; an unbound Scheme variable is jolt's own error, not a cast
      ((has? "is not bound") "java.lang.RuntimeException")
      ((has? "is not ") (nil-or-cast))
      (else "java.lang.RuntimeException"))))

;; An array backing's own range check (array-index-whos) carries the index and
;; the backing as irritants; the JVM's message for it is "Index 5 out of bounds
;; for length 3", which is what the generic array path already throws.
(define (array-index-fault-message c)
  (and (who-condition? c) (memq (condition-who c) array-index-whos)
       (irritants-condition? c)
       (let ((irr (condition-irritants c)))
         (and (list? irr) (= (length irr) 2) (and (integer? (car irr)) (exact? (car irr)))
              (let* ((b (cadr irr))
                     (n (cond ((flvector? b) (flvector-length b))
                              ((fxvector? b) (fxvector-length b))
                              ((bytevector? b) (bytevector-length b))
                              (else #f))))
                (and n (string-append "Index " (number->string (car irr))
                                      " out of bounds for length " (number->string n))))))))
;; A ^doubles or ^floats binding that does not fit its hint binds as an
;; array-cast-miss (array-hints.ss), and the flvector-ref or flvector-set! the
;; body then makes on it is the cast failing: the exception is the one
;; array-hints.ss words for that hint and operation.
(define (array-cast-miss-of c)
  (and (who-condition? c) (memq (condition-who c) '(flvector-ref flvector-set!))
       (irritants-condition? c)
       (let ((irr (condition-irritants c)))
         (and (pair? irr) (array-cast-miss? (car irr)) (car irr)))))
(define (array-cast-miss-fault-message c)
  (let ((miss (array-cast-miss-of c)))
    (and miss (array-cast-fault-message (array-cast-miss-value miss) (array-cast-miss-hint miss)
                                        (if (eq? (condition-who c) 'flvector-set!) 'store 'load)))))
;; A read or write on a port that the OS refused: Chez raises "failed on ~s:
;; ~(~a~)" with the port and the errno's text, and the JDK's IOException message
;; is that text alone ("Invalid argument", "Is a directory"), with no port in it.
(define (port-errno-fault-message c)
  (and (i/o-error? c) (message-condition? c) (irritants-condition? c)
       (let ((m (condition-message c)) (irr (condition-irritants c)))
         (and (string? m) (fault-template-has? m "failed on ~s: ")
              (list? irr) (= (length irr) 2) (port? (car irr)) (string? (cadr irr))
              (cadr irr)))))
;; A read or a write on a closed port. The stream over it is closed then, so no stream
;; method has to ask first.
(define (closed-port-fault? c)
  (and (message-condition? c)
       (equal? (condition-message c) "not permitted on closed port ~s")))
;; A wrong-arity application, which Chez refuses at the callee's entry: the
;; irritants, the argument count and the procedure, or #f for another fault. The
;; fixed-arity invoke helpers (seq.ss jolt-invoke-tN) leave the check to Chez, so
;; this is the ArityException a wrong-arity call to a Clojure fn throws, and it
;; gets the message and the fields jolt-proc-arity-error gives it.
(define (arity-fault c)
  (and (message-condition? c) (irritants-condition? c)
       (let ((m (condition-message c)) (irr (condition-irritants c)))
         (and (string? m) (fault-template-has? m "incorrect number of arguments")
              (list? irr) (= (length irr) 2)
              (fixnum? (car irr)) (procedure? (cadr irr))
              irr))))
(define (arity-fault-message c)
  (let ((a (arity-fault c)))
    (and a (jolt-arity-message (jolt-proc-arity-name (cadr a)) (car a)))))
;; A value of the wrong type reaching a host primitive. Chez raises "~s is not a
;; fixnum" (a string, a real number, of type ~s) with the value and, for a record
;; accessor, the record type; the class that stands for what was wanted makes it
;; the JVM's cast message. A value jolt has no class for, and a number refused as
;; a fixnum, keep Chez's own words: those are the runtime's mistake, not a cast.
(define fault-wanted-classes
  '((" is not a fixnum" . "java.lang.Number") (" is not a real number" . "java.lang.Number")
    (" is not a number" . "java.lang.Number") (" is not a flonum" . "java.lang.Number")
    (" is not an exact integer" . "java.lang.Number") (" is not an integer" . "java.lang.Number")
    (" is not a string" . "java.lang.String") (" is not a character" . "java.lang.Character")))
(define fault-record-classes
  '((jolt-agent . "clojure.lang.Agent") (jolt-ref . "clojure.lang.Ref")
    (matcher-t . "java.util.regex.Matcher") (regex-t . "java.util.regex.Pattern")
    (symbol-t . "clojure.lang.Symbol") (keyword-t . "clojure.lang.Keyword") (var-cell . "clojure.lang.Var")
    (pvec . "clojure.lang.IPersistentVector") (pmap . "clojure.lang.IPersistentMap")
    (pset . "clojure.lang.IPersistentSet")))
(define (fault-wanted-class m irr)
  (if (and (fx=? (length irr) 2) (string=? m "~s is not of type ~s"))
      (let ((rtd (cadr irr)))
        (and (record-type-descriptor? rtd)
             (let ((e (assq (record-type-name rtd) fault-record-classes))) (and e (cdr e)))))
      (and (fx=? (length irr) 1)
           (let loop ((es fault-wanted-classes))
             (cond ((null? es) #f)
                   ((string=? m (string-append "~s" (caar es))) (cdar es))
                   (else (loop (cdr es))))))))
(define (wrong-type-fault-message c)
  (and (message-condition? c) (irritants-condition? c)
       (let ((m (condition-message c)) (irr (condition-irritants c)))
         (and (string? m) (list? irr) (pair? irr)
              (let ((to (fault-wanted-class m irr)) (x (car irr)))
                (cond ((not to) #f)
                      ((jolt-nil? x)
                       ;; the arithmetic a count or an index meets first asks a
                       ;; null its class
                       (and (string=? to "java.lang.Number") (jolt-null-invoke "Object.getClass()" "x")))
                      ((number? x) (and (not (string=? to "java.lang.Number")) (wrong-type-cast-message x to)))
                      ((or (pair? x) (null? x) (vector? x) (symbol? x)) #f)
                      (else (wrong-type-cast-message x to))))))))
(define (wrong-type-cast-message x to)
  (let ((n (jolt-class-label x)))
    (and (string? n) (not (string=? n "java.lang.Object"))
         (string-append "class " n " cannot be cast to class " to))))
;; A reference to a Scheme top-level variable that has no value: Chez raises
;; "variable ~:s is not bound" with the symbol. The generic rendering prints the
;; irritant through jolt's printer, where a raw Scheme symbol is just an
;; #object[:object …] -- which named nothing for anyone chasing one. The symbol's
;; own name, and a gensym's unique name, say which variable it was.
(define (unbound-variable-fault-message c)
  (and (message-condition? c) (irritants-condition? c)
       (let ((m (condition-message c)) (irr (condition-irritants c)))
         (and (string? m) (fault-template-has? m "is not bound")
              (list? irr) (= (length irr) 1) (symbol? (car irr))
              (let ((s (car irr)))
                (string-append "variable "
                               (if (gensym? s)
                                   (string-append (symbol->string s) " (" (gensym->unique-string s) ")")
                                   (symbol->string s))
                               " is not bound"))))))
(define (fault-message c)
  ;; a message that fails to render must not raise inside the handler that is
  ;; unwrapping the fault
  (guard (e (#t "host fault"))
    (or (let ((r (array-index-int-refusal c))) (and r (cdr r)))
        (arity-fault-message c)
        (array-index-fault-message c)
        (array-cast-miss-fault-message c)
        (port-errno-fault-message c)
        (and (closed-port-fault? c) "Stream closed")
        (unbound-variable-fault-message c)
        (wrong-type-fault-message c)
        (condition->message-string c))))

;; A record accessor Chez inlines into compiled code (cp0, through the
;; top-level inline info) reports a wrong receiver with the enclosing procedure
;; as its `who`, where the accessor called out of line passes #f. Chez's
;; error-help takes only #f, a string or a symbol there, so what is raised is
;; its complaint about the who, "invalid who argument ~s (message = ~s,
;; irritants = ~s)", with the real message and irritants as the last two
;; irritants: (.getName ^Keyword k) on nil in a compiled fn was a
;; RuntimeException quoting $record-oops, not a NullPointerException. The
;; fault is the one the accessor meant, so it is classified and worded as that.
(define fault-invalid-who-template
  "invalid who argument ~s (message = ~s, irritants = ~s)")
(define (fault-meant c)
  (let ((m (and (message-condition? c) (condition-message c)))
        (irr (and (irritants-condition? c) (condition-irritants c))))
    (if (and (string? m) (string=? m fault-invalid-who-template)
             (list? irr) (= (length irr) 3)
             (string? (cadr irr)) (list? (caddr irr)))
        (condition (make-message-condition (cadr irr))
                   (make-irritants-condition (caddr irr)))
        c)))

;; The continuation a condition's trace is read from. A memory fault is raised
;; after Chez has reset the faulting thread's stack, so its raise-time
;; continuation holds none of the program's frames; the patched kernel saves
;; the frames under the faulting one and hands them over as the error's extra
;; irritant, (msg (k)) (chez-patches/0016). Any other condition, and a fault on
;; a kernel without the patch, reads its raise-time continuation; #f for one that
;; carries none.
(define (jolt-condition-frames c)
  (or (jolt-fault-saved-frames c)
      (and (continuation-condition? c) (condition-continuation c))))
(define (jolt-fault-saved-frames c)
  (and (message-condition? c) (irritants-condition? c)
       (equal? (condition-message c) "~?.  Some debugging context lost")
       (let ((irr (condition-irritants c)))
         ;; Chez's own reset errors carry no arguments, so a procedure here
         ;; is the patch's continuation (#%$continuation? is not portable
         ;; host code: portcheck)
         (and (pair? irr) (equal? (car irr) "invalid memory reference")
              (pair? (cdr irr)) (null? (cddr irr))
              (pair? (cadr irr)) (null? (cdadr irr))
              (procedure? (caadr irr))
              (caadr irr)))))

;; First sight of a condition is also where its throw site is stashed, unless
;; the uncaught-path handler (jolt-capture-fault!, which runs before the stack
;; unwinds) already did for this very condition. A catch's guard handler is
;; nearer than that one, so a caught fault arrives here with the stash empty
;; and the site vreg still holding the faulting call — nothing but the unwind
;; has run since the raise. Read it before rendering the message: printing an
;; irritant can run jolt code whose own tail sites overwrite the slot.
(define (jolt-fault-throwable c)
  (jolt-with-mutex fault-mutex
    (or (hashtable-ref fault-throwables c #f)
        (begin
          (unless (eq? (jolt-fault-captured) c)
            (jolt-throw-sitep (jolt-live-site)))
          (let* ((m (fault-meant c))
                 (t (jolt-host-throwable (fault-class m) (fault-message m)))
                 (arity (arity-fault m))
                 (frames (jolt-condition-frames c)))
            (when arity
              (jolt-ex-info-record-error-offset-set! t (jolt-arity-detail (cadr arity) (car arity))))
            ;; Its stack trace is the raise's, not the catch's: the construction
            ;; above captured the stack as the catch sees it, after the frames
            ;; between the two are gone. And the thread is now handling t, raised
            ;; where c was: a catch that does not match rethrows it, and
            ;; jolt-throw keeps this capture for a rethrow rather than starting
            ;; the trace at the catch.
            (when frames
              (jolt-ex-info-record-capture-set! t (cons frames (jolt-throw-site)))
              (jolt-throw-cont (cons t frames)))
            (hashtable-set! fault-throwables c t)
            (hashtable-set! fault-conditions t c)
            t)))))

(set! jolt-fault->throwable jolt-fault-throwable)
(set! jolt-fault-condition-of
  (lambda (v)
    (and (jolt-ex-info-record? v)
         (jolt-with-mutex fault-mutex (hashtable-ref fault-conditions v #f)))))
