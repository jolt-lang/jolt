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
    (if r (car r) (fault-class-of c))))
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
      ((i/o-error? c) "java.io.IOException")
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
;; A ^doubles or ^floats read or write of something that is not a double array
;; is the JVM's checkcast to [D (or [F), and says so. Two faults stand for it:
;; a parameter's hoisted backing (jolt-array-vec-of, natives-array.ss) is the
;; argument itself when it has no flvector, so flvector-ref or flvector-set!
;; raises "~s is not an flvector" on it; jolt-flaget and its writers raise the
;; jolt-array accessor's "~s is not of type ~s" on a non-array. The accessor is
;; inlined, so its who is the helper's own gensym, matched by name, and its
;; record type is matched by name too: natives-array.ss defines it after this
;; file loads. A hoisted ^floats backing is a flvector as well, so that read
;; names [D. Not worded here: nil, which is the NullPointerException, and an
;; array of another element type whose backing the helper reached, since a
;; long[], an int[] and a short[] share one.
(define (array-cast-fault-message c)
  (and (who-condition? c) (message-condition? c) (irritants-condition? c)
       (let ((who (condition-who c)) (m (condition-message c)) (irr (condition-irritants c)))
         (and (symbol? who) (string? m) (list? irr) (pair? irr)
              (let* ((x (car irr))
                     (wn (symbol->string who))
                     (to (cond ((or (jolt-nil? x) (fxvector? x) (bytevector? x) (vector? x)) #f)
                               ((and (member wn '("flvector-ref" "flvector-set!"))
                                     (fault-template-has? m "is not an flvector"))
                                "[D")
                               ((and (member wn '("jolt-flaget" "jolt-flaset" "jolt-flaset-float"))
                                     (fault-template-has? m "is not of type")
                                     (= (length irr) 2)
                                     (record-type-descriptor? (cadr irr))
                                     (eq? (record-type-name (cadr irr)) 'jolt-array))
                                (if (string=? wn "jolt-flaset-float") "[F" "[D"))
                               (else #f))))
                (and to
                     (string-append "class "
                                    (if (jolt-array? x) (na-array-class-name x) (jolt-class-name x))
                                    " cannot be cast to class " to)))))))
;; A read or write on a port that the OS refused: Chez raises "failed on ~s:
;; ~(~a~)" with the port and the errno's text, and the JDK's IOException message
;; is that text alone ("Invalid argument", "Is a directory"), with no port in it.
(define (port-errno-fault-message c)
  (and (i/o-error? c) (message-condition? c) (irritants-condition? c)
       (let ((m (condition-message c)) (irr (condition-irritants c)))
         (and (string? m) (fault-template-has? m "failed on ~s: ")
              (list? irr) (= (length irr) 2) (port? (car irr)) (string? (cadr irr))
              (cadr irr)))))
;; A wrong-arity application, which Chez refuses at the callee's entry: the
;; irritants are the argument count and the procedure. The fixed-arity invoke
;; helpers (seq.ss jolt-invoke-tN) leave the check to Chez, so this is the
;; ArityException a wrong-arity call to a Clojure fn throws, and it gets the
;; JVM's message, naming the fn the way jolt-proc-arity-error does.
(define (arity-fault-message c)
  (and (message-condition? c) (irritants-condition? c)
       (let ((m (condition-message c)) (irr (condition-irritants c)))
         (and (string? m) (fault-template-has? m "incorrect number of arguments")
              (list? irr) (= (length irr) 2)
              (fixnum? (car irr)) (procedure? (cadr irr))
              (string-append "Wrong number of args (" (jvm-arity-count (car irr))
                             ") passed to: " (jolt-proc-arity-name (cadr irr)))))))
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
        (array-cast-fault-message c)
        (port-errno-fault-message c)
        (unbound-variable-fault-message c)
        (condition->message-string c))))

;; A record accessor Chez inlines into compiled code (cp0, through the
;; top-level inline info) reports a wrong receiver with the enclosing procedure
;; as its `who`, where the accessor called out of line passes #f. Chez's
;; error-help takes only #f, a string or a symbol there, so what is raised is
;; its complaint about the who, "invalid who argument ~s (message = ~s,
;; irritants = ~s)", with the real message and irritants as the last two
;; irritants: (.getName ^Keyword k) on nil was a NullPointerException on Tier-0
;; and a RuntimeException quoting $record-oops once the fn was compiled. The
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
;; a kernel without the patch, reads its raise-time continuation as before.
(define (jolt-condition-frames c)
  (or (jolt-fault-saved-frames c) (condition-continuation c)))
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
                 (saved (jolt-fault-saved-frames c)))
            ;; A memory fault's own frames (chez-patches/0016) are its stack
            ;; trace, not the catch's: the construction above captured the
            ;; stack as the catch sees it, after the fault's frames are gone.
            (when saved
              (jolt-ex-info-record-capture-set! t (cons saved (jolt-throw-site))))
            (hashtable-set! fault-throwables c t)
            (hashtable-set! fault-conditions t c)
            ;; The thread is now handling t, raised where c was: a catch that
            ;; does not match rethrows it, and jolt-throw keeps this capture
            ;; for a rethrow rather than starting the trace at the catch.
            (when (continuation-condition? c)
              (jolt-throw-cont (cons t (jolt-condition-frames c))))
            t)))))

(set! jolt-fault->throwable jolt-fault-throwable)
(set! jolt-fault-condition-of
  (lambda (v)
    (and (jolt-ex-info-record? v)
         (jolt-with-mutex fault-mutex (hashtable-ref fault-conditions v #f)))))
