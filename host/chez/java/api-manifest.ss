(define (api-kw name) (keyword #f name))
(define (api-map . kvs) (apply jolt-hash-map kvs))
(define (api-vec xs) (apply jolt-vector xs))

(define (api-package name)
  (let loop ((i (fx- (string-length name) 1)))
    (cond ((fx<? i 0) "")
          ((char=? (string-ref name i) #\.) (substring name 0 i))
          (else (loop (fx- i 1))))))

(define (api-public-member-name name)
  (let loop ((i 0))
    (cond ((fx=? i (string-length name)) name)
          ((char=? (string-ref name i) #\() (substring name 0 i))
          (else (loop (fx+ i 1))))))

(define (api-mask-fixed-arities mask limit)
  (let loop ((m mask) (n 0) (acc '()))
    (cond ((or (zero? m) (and limit (fx>=? n limit))) (reverse acc))
          ((bitwise-bit-set? m 0)
           (loop (bitwise-arithmetic-shift-right m 1) (fx+ n 1) (cons n acc)))
          (else (loop (bitwise-arithmetic-shift-right m 1) (fx+ n 1) acc)))))

(define (api-varargs-minimum mask)
  (let ((missing (bitwise-not mask)))
    (let loop ((m missing) (n 0))
      (cond ((zero? m) n)
            ((bitwise-bit-set? m 0)
             (loop (bitwise-arithmetic-shift-right m 1) (fx+ n 1)))
            (else n)))))

(define (api-mask-shape mask self?)
  (let* ((offset (if self? 1 0))
         (shift (lambda (ns)
                  (let loop ((xs ns) (acc '()))
                    (cond ((null? xs) (reverse acc))
                          ((fx>=? (car xs) offset)
                           (loop (cdr xs) (cons (fx- (car xs) offset) acc)))
                          (else (loop (cdr xs) acc)))))))
    (if (fx>=? mask 0)
        (list (shift (api-mask-fixed-arities mask #f)) #f #f)
        (let ((minimum (api-varargs-minimum mask)))
          (list (shift (api-mask-fixed-arities mask minimum)) #t
                (max 0 (fx- minimum offset)))))))

(define (api-procedure-shape f self?)
  (api-mask-shape (procedure-arity-mask f) self?))

(define (api-declared-shape row)
  (if (and row (pair? row) (eq? (car row) 'varargs))
      (list '() #t #f)
      (list (or row '()) #f #f)))

(define (api-origin-rank origin)
  (case origin
    ((shared-default) 0)
    ((native) 1)
    ((registry) 2)
    (else 3)))

(define (api-union-numbers a b)
  (let loop ((xs b) (acc a))
    (if (null? xs)
        acc
        (loop (cdr xs) (if (memv (car xs) acc) acc (cons (car xs) acc))))))

(define (api-varargs-minimum-merge a b)
  (cond ((not a) b)
        ((not b) a)
        (else (min a b))))

(define (api-method-add! methods name static? origin arities varargs varargs-min)
  (let* ((name (api-public-member-name name))
         (key (cons name static?))
         (current (hashtable-ref methods key #f)))
    (if current
        (begin
          (when (> (api-origin-rank origin) (api-origin-rank (vector-ref current 2)))
            (vector-set! current 2 origin))
          (vector-set! current 3 (api-union-numbers (vector-ref current 3) arities))
          (vector-set! current 4 (or (vector-ref current 4) varargs))
          (vector-set! current 5 (api-varargs-minimum-merge (vector-ref current 5)
                                                            varargs-min)))
        (hashtable-set! methods key (vector name static? origin arities varargs varargs-min)))))

(define (api-add-shape! methods name static? origin shape)
  (api-method-add! methods name static? origin (car shape) (cadr shape) (caddr shape)))

(define (api-add-procedure! methods name static? origin f self? declared)
  (api-add-shape! methods name static? origin (api-procedure-shape f self?))
  (api-add-shape! methods name static? origin (api-declared-shape declared)))

(define (api-static-member-table class)
  (lookup-class class-statics-tbl class))

;; A constructor's overload is a static member named <init> (records-interop.ss
;; register-ctor-sig!): the class's constructor lists it, not its methods.
(define (api-add-static-members! methods class)
  (let ((h (api-static-member-table class)))
    (when h
      (let-values (((names values) (hashtable-entries h)))
        (vector-for-each
          (lambda (name f)
            (let ((public-name (api-public-member-name name)))
              (when (and (procedure? f) (not (string=? public-name "<init>")))
                (api-add-procedure! methods name #t 'registry f #f
                  (hashtable-ref host-static-arities
                    (string-append (short-class-name class) "/" public-name) #f)))))
          names values)))))

(define (api-add-host-methods! methods class)
  (for-each
    (lambda (tag)
      (for-each
        (lambda (entry)
          (let* ((name (car entry))
                 (declared (hashtable-ref host-method-arities
                             (string-append tag "/" (api-public-member-name name)) #f)))
            (api-add-procedure! methods name #f 'registry (cdr entry) #t declared)))
        (host-method-entries tag)))
    (list-sort string<? (jhost-tags-for-fqn class))))

(define (api-add-default-table! methods class table)
  (for-each
    (lambda (owner)
      (for-each
        (lambda (entry)
          (api-method-add! methods (car entry) #f 'shared-default (list (cadr entry)) #f #f))
        (hashtable-ref table owner '())))
    (cons class (jch-closure class))))

(define (api-add-object-methods! methods class)
  (for-each
    (lambda (row)
      (api-method-add! methods (car row) #f
                       (if (string=? class "java.lang.Object") 'registry 'inherited)
                       (cdr row) #f #f))
    object-method-arities))

(define (api-add-class-methods! methods class)
  (when (string=? class "java.lang.Class")
    (for-each
      (lambda (entry)
        (let* ((name (car entry))
               (declared (hashtable-ref host-method-arities
                           (string-append "class/" (api-public-member-name name)) #f)))
          (api-add-procedure! methods name #f 'registry (cdr entry) #t declared)))
      (host-method-entries "class"))))

(define (api-add-throwable-methods! methods class)
  (when (jch-isa? class "java.lang.Throwable")
    (for-each
      (lambda (row)
        (api-method-add! methods (car row) #f
                         (if (string=? class "java.lang.Throwable") 'registry 'inherited)
                         (cdr row) #f #f))
      throwable-method-arities)))

(define (api-add-native-methods! methods class)
  (cond
    ((string=? class "java.lang.String")
     (let-values (((names masks) (hashtable-entries jolt-string-method-arities)))
       (vector-for-each
         (lambda (name mask)
           (when (not (assoc name jolt-string-delegated-method-arities))
             (api-add-shape! methods name #f 'native (api-mask-shape mask #f))))
         names masks)))
    ((string=? class "java.math.BigDecimal")
     (let-values (((names procs) (hashtable-entries jbd-instance-tbl)))
       (vector-for-each
         (lambda (name f)
           (api-add-procedure! methods name #f 'native f #t #f))
         names procs)))))

;; Methods a class answers from a dispatch arm or a record-method resolver, which are
;; procedures and name no methods: (classes (name arity ...) ...). Object's methods are
;; left out, as every class has them. Each row holds for the classes it names and not
;; for their subclasses. test/chez/api-manifest-test.clj has a value for every class
;; named here, and calls each of its methods on it.
(define api-dispatch-method-rows
  '((("java.io.BufferedInputStream" "java.io.ByteArrayInputStream" "java.io.InputStream")
     ("available" 0) ("close" 0) ("mark" 1) ("markSupported" 0) ("read" 0 1 3)
     ("readAllBytes" 0) ("readNBytes" 1 3) ("reset" 0) ("skip" 1) ("skipNBytes" 1)
     ("transferTo" 1))
    (("java.io.BufferedWriter")
     ("append" 1 3) ("close" 0) ("flush" 0) ("newLine" 0) ("write" 1 3))
    (("java.io.ByteArrayOutputStream")
     ("close" 0) ("flush" 0) ("reset" 0) ("size" 0) ("toByteArray" 0) ("toString" 1)
     ("write" 1 3) ("writeBytes" 1) ("writeTo" 1))
    (("java.io.DataInputStream")
     ("available" 0) ("close" 0) ("mark" 1) ("markSupported" 0) ("read" 0 1 3)
     ("readAllBytes" 0) ("readBoolean" 0) ("readByte" 0) ("readChar" 0) ("readDouble" 0)
     ("readFloat" 0) ("readFully" 1 3) ("readInt" 0) ("readLine" 0) ("readLong" 0)
     ("readNBytes" 1 3) ("readShort" 0) ("readUTF" 0) ("readUnsignedByte" 0)
     ("readUnsignedShort" 0) ("reset" 0) ("skip" 1) ("skipBytes" 1) ("skipNBytes" 1)
     ("transferTo" 1))
    (("java.io.DataOutputStream")
     ("close" 0) ("flush" 0) ("size" 0) ("write" 1 3) ("writeBoolean" 1) ("writeByte" 1)
     ("writeBytes" 1) ("writeChar" 1) ("writeChars" 1) ("writeDouble" 1)
     ("writeFloat" 1) ("writeInt" 1) ("writeLong" 1) ("writeShort" 1) ("writeUTF" 1))
    (("java.io.File")
     ("canExecute" 0) ("canRead" 0) ("canWrite" 0) ("compareTo" 1) ("createNewFile" 0)
     ("delete" 0) ("deleteOnExit" 0) ("exists" 0) ("getAbsoluteFile" 0)
     ("getAbsolutePath" 0) ("getCanonicalFile" 0) ("getCanonicalPath" 0)
     ("getFreeSpace" 0) ("getName" 0) ("getParent" 0) ("getParentFile" 0)
     ("getPath" 0) ("getTotalSpace" 0) ("getUsableSpace" 0) ("isAbsolute" 0)
     ("isDirectory" 0) ("isFile" 0) ("isHidden" 0) ("lastModified" 0) ("length" 0)
     ("list" 0 1) ("listFiles" 0 1) ("mkdir" 0) ("mkdirs" 0) ("renameTo" 1)
     ("setExecutable" 1 2) ("setLastModified" 1) ("setReadOnly" 0) ("setReadable" 1 2)
     ("setWritable" 1 2) ("toPath" 0) ("toURI" 0) ("toURL" 0))
    (("java.io.FileInputStream")
     ("available" 0) ("close" 0) ("getChannel" 0) ("getFD" 0) ("mark" 1) ("markSupported" 0)
     ("read" 0 1 3) ("readAllBytes" 0) ("readNBytes" 1 3) ("reset" 0) ("skip" 1)
     ("skipNBytes" 1) ("transferTo" 1))
    (("java.io.FileOutputStream")
     ("close" 0) ("flush" 0) ("getChannel" 0) ("getFD" 0) ("write" 1 3))
    (("java.io.FileReader")
     ("close" 0) ("getEncoding" 0) ("mark" 1) ("markSupported" 0) ("read" 0 1 3)
     ("ready" 0) ("reset" 0) ("skip" 1) ("transferTo" 1))
    (("java.io.FileWriter")
     ("append" 1 3) ("close" 0) ("flush" 0) ("getEncoding" 0) ("write" 1 3))
    (("java.io.BufferedOutputStream" "java.io.OutputStream")
     ("close" 0) ("flush" 0) ("write" 1 3))
    (("java.io.PushbackInputStream")
     ("available" 0) ("close" 0) ("mark" 1) ("markSupported" 0) ("read" 0 1 3)
     ("readAllBytes" 0) ("readNBytes" 1 3) ("reset" 0) ("skip" 1) ("skipNBytes" 1)
     ("transferTo" 1) ("unread" 1 3))
    (("java.io.Reader")
     ("close" 0) ("mark" 1) ("markSupported" 0) ("read" 0 1 3) ("ready" 0) ("reset" 0)
     ("skip" 1) ("transferTo" 1))
    (("java.io.Writer")
     ("append" 1 3) ("close" 0) ("flush" 0) ("write" 1 3))
    (("java.lang.Boolean")
     ("booleanValue" 0) ("compareTo" 1))
    (("java.lang.Character")
     ("charValue" 0) ("compareTo" 1))
    (("java.lang.Double" "java.lang.Float")
     ("byteValue" 0) ("compareTo" 1) ("doubleValue" 0) ("floatValue" 0) ("intValue" 0)
     ("isInfinite" 0) ("isNaN" 0) ("longValue" 0) ("shortValue" 0))
    (("java.lang.Number")
     ("byteValue" 0) ("doubleValue" 0) ("floatValue" 0) ("intValue" 0) ("longValue" 0)
     ("shortValue" 0))
    (("java.lang.Byte" "java.lang.Integer" "java.lang.Long" "java.lang.Short")
     ("byteValue" 0) ("compareTo" 1) ("doubleValue" 0) ("floatValue" 0) ("intValue" 0)
     ("longValue" 0) ("shortValue" 0))
    (("java.math.BigInteger")
     ("abs" 0) ("add" 1) ("and" 1) ("andNot" 1) ("bitCount" 0) ("bitLength" 0)
     ("byteValue" 0) ("byteValueExact" 0) ("clearBit" 1) ("compareTo" 1) ("divide" 1)
     ("divideAndRemainder" 1) ("doubleValue" 0) ("flipBit" 1) ("floatValue" 0) ("gcd" 1)
     ("getLowestSetBit" 0) ("intValue" 0) ("intValueExact" 0) ("isProbablePrime" 1)
     ("longValue" 0) ("longValueExact" 0) ("max" 1) ("min" 1) ("mod" 1) ("modInverse" 1)
     ("modPow" 2) ("multiply" 1) ("negate" 0) ("nextProbablePrime" 0) ("not" 0) ("or" 1)
     ("parallelMultiply" 1) ("pow" 1) ("remainder" 1) ("setBit" 1) ("shiftLeft" 1)
     ("shiftRight" 1) ("shortValue" 0) ("shortValueExact" 0) ("signum" 0) ("sqrt" 0)
     ("sqrtAndRemainder" 0) ("subtract" 1) ("testBit" 1) ("toByteArray" 0) ("toString" 1)
     ("xor" 1))
    (("java.net.URL")
     ("getAuthority" 0) ("getDefaultPort" 0) ("getFile" 0) ("getHost" 0) ("getPath" 0)
     ("getPort" 0) ("getProtocol" 0) ("getQuery" 0) ("getRef" 0) ("getUserInfo" 0)
     ("openConnection" 0 1) ("openStream" 0) ("toExternalForm" 0) ("toURI" 0))
    (("java.sql.Timestamp")
     ("after" 1) ("before" 1) ("compareTo" 1) ("getDate" 0) ("getDay" 0) ("getHours" 0)
     ("getMinutes" 0) ("getMonth" 0) ("getNanos" 0) ("getSeconds" 0) ("getTime" 0)
     ("getTimezoneOffset" 0) ("getYear" 0) ("toInstant" 0) ("toLocalDateTime" 0))
    (("java.util.Date")
     ("after" 1) ("before" 1) ("compareTo" 1) ("getDate" 0) ("getDay" 0) ("getHours" 0)
     ("getMinutes" 0) ("getMonth" 0) ("getSeconds" 0) ("getTime" 0)
     ("getTimezoneOffset" 0) ("getYear" 0) ("toInstant" 0))
    (("java.time.DayOfWeek" "java.time.Month" "java.time.temporal.ChronoField"
      "java.time.temporal.ChronoUnit")
     ("getDeclaringClass" 0))
    (("java.util.UUID")
     ("clockSequence" 0) ("compareTo" 1) ("getLeastSignificantBits" 0)
     ("getMostSignificantBits" 0) ("node" 0) ("timestamp" 0) ("variant" 0) ("version" 0))
    (("java.util.regex.Matcher")
     ("end" 0 1) ("find" 0 1) ("group" 0 1) ("groupCount" 0) ("lookingAt" 0)
     ("matches" 0) ("region" 2) ("regionEnd" 0) ("regionStart" 0) ("replaceAll" 1)
     ("replaceFirst" 1) ("reset" 0) ("start" 0 1))
    (("java.util.regex.Pattern")
     ("flags" 0) ("matcher" 1) ("pattern" 0) ("split" 1 2) ("splitWithDelimiters" 2))))
(define (api-add-dispatch-methods! methods class)
  (for-each
    (lambda (group)
      (when (member class (car group))
        (for-each
          (lambda (row) (api-method-add! methods (car row) #f 'registry (cdr row) #f #f))
          (cdr group))))
    api-dispatch-method-rows))

;; The java.time classes jolt has itself, by the tag their methods are registered under
;; (stdlib/jolt/time, __register-class-methods!).
(define api-tagged-classes
  '(("java.time.DayOfWeek" . "jolt.time/day-of-week")
    ("java.time.Duration" . "jolt.time/duration")
    ("java.time.Instant" . "jolt.time/instant")
    ("java.time.LocalDate" . "jolt.time/local-date")
    ("java.time.LocalDateTime" . "jolt.time/local-date-time")
    ("java.time.LocalTime" . "jolt.time/local-time")
    ("java.time.Month" . "jolt.time/month")
    ("java.time.MonthDay" . "jolt.time/month-day")
    ("java.time.Period" . "jolt.time/period")
    ("java.time.Year" . "jolt.time/year")
    ("java.time.YearMonth" . "jolt.time/year-month")
    ("java.time.temporal.ChronoField" . "jolt.time/chrono-field")
    ("java.time.temporal.ChronoUnit" . "jolt.time/chrono-unit")
    ("java.time.temporal.ValueRange" . "jolt.time/value-range")))
(define (api-tagged-method-entries tag)
  (jolt-with-mutex hsc-mu
    (let ((h (hashtable-ref tagged-methods-tbl tag #f)))
      (if h
          (let-values (((names procs) (hashtable-entries h)))
            (map cons (vector->list names) (vector->list procs)))
          '()))))
(define (api-add-tagged-methods! methods class)
  (let ((tagged (assoc class api-tagged-classes)))
    (when tagged
      (for-each
        (lambda (entry)
          (api-add-procedure! methods (car entry) #f 'registry (cdr entry) #t #f))
        (api-tagged-method-entries (cdr tagged))))))

(define (api-method-signatures class name static?)
  (let ((rows (filter
                (lambda (row)
                  (and (eq? static? (vector-ref row 1))
                       (if static?
                           (string=? class (vector-ref row 0))
                           (jch-isa? class (vector-ref row 0)))))
                (hashtable-ref method-sigs-tbl name '()))))
    (list-sort
      (lambda (a b)
        (let ((ap (format "~s" (vector-ref a 2)))
              (bp (format "~s" (vector-ref b 2))))
          (or (string<? ap bp)
              (and (string=? ap bp)
                   (string<? (vector-ref a 0) (vector-ref b 0))))))
      (sig-collapse-overrides rows))))

(define (api-proven-signature? class name static? origin row)
  (or static?
      (eq? origin 'native)
      (jolt-truthy?
        (method-instance-overload-entry class name (api-vec (vector-ref row 2))))))

(define (api-signature-map class name static? origin row)
  (api-map (api-kw "declaring-class") (vector-ref row 0)
           (api-kw "params") (api-vec (vector-ref row 2))
           (api-kw "return") (let ((ret (vector-ref row 3))) (if ret ret jolt-nil))
           (api-kw "support") (api-kw (if (api-proven-signature? class name static? origin row)
                                        "signature" "arity"))))

;; What a method and a constructor say alike: the counts they take, the signatures
;; registered for them, and whether those cover every count.
(define (api-callable-entries class name static? origin arities varargs varargs-min)
  (let* ((signatures (api-method-signatures class name static?))
         (arities (list-sort < arities))
         (exact-arities
           (map (lambda (row) (length (vector-ref row 2)))
                (filter (lambda (row) (api-proven-signature? class name static? origin row))
                        signatures)))
         (precision (cond ((null? exact-arities) "arity")
                          ((for-all (lambda (arity) (memv arity exact-arities)) arities) "signature")
                          (else "mixed"))))
    (append
      (list (api-kw "arities") (api-vec arities)
            (api-kw "varargs") varargs
            (api-kw "precision") (api-kw precision)
            (api-kw "signatures") (api-vec (map (lambda (row)
                                                  (api-signature-map class name static? origin row))
                                                signatures))
            (api-kw "targets") (api-kw "all"))
      (if varargs-min (list (api-kw "varargs-min") varargs-min) '()))))

(define (api-method-map class state)
  (let ((name (vector-ref state 0)) (static? (vector-ref state 1)) (origin (vector-ref state 2)))
    (apply api-map
      (api-kw "name") name
      (api-kw "static?") static?
      (api-kw "origin") (api-kw (symbol->string origin))
      (api-callable-entries class name static? origin (vector-ref state 3)
                            (vector-ref state 4) (vector-ref state 5)))))

(define (api-methods class)
  (let ((methods (make-hashtable equal-hash equal?)))
    (api-add-class-methods! methods class)
    (api-add-throwable-methods! methods class)
    (api-add-static-members! methods class)
    (api-add-host-methods! methods class)
    (api-add-default-table! methods class iface-default-tbl)
    (api-add-native-methods! methods class)
    (api-add-dispatch-methods! methods class)
    (api-add-tagged-methods! methods class)
    ;; Every value answers Object's methods, whatever interface it is called
    ;; through. An interface with no member of its own stays type-only: these are
    ;; no evidence that jolt models it.
    (when (or (not (jch-interface? class)) (fx>? (hashtable-size methods) 0)
              (api-static-member-table class))
      (api-add-object-methods! methods class))
    (let ((states (vector->list (hashtable-values methods))))
      (api-vec
        (map (lambda (state) (api-method-map class state))
             (list-sort
               (lambda (a b)
                 (let ((an (vector-ref a 0)) (bn (vector-ref b 0)))
                   (or (string<? an bn)
                       (and (string=? an bn)
                            (not (vector-ref a 1))
                            (vector-ref b 1)))))
               states))))))

(define (api-fields class)
  (let ((h (api-static-member-table class)))
    (if (not h)
        (api-vec '())
        (let-values (((names values) (hashtable-entries h)))
          (let loop ((i 0) (acc '()))
            (if (fx=? i (vector-length names))
                (api-vec
                  (map (lambda (name)
                         (api-map (api-kw "name") name
                                  (api-kw "static?") #t
                                  (api-kw "targets") (api-kw "all")))
                       (list-sort string<? acc)))
                (loop (fx+ i 1)
                      (if (procedure? (vector-ref values i))
                          acc
                          (cons (vector-ref names i) acc)))))))))

(define (api-constructors class)
  (let ((ctor (lookup-class class-ctors-tbl class)))
    (if (procedure? ctor)
        ;; the counts a call site checks against, which ctor-arities.ss states for a
        ;; constructor whose procedure takes any
        (let ((shape (api-mask-shape (or (ctor-arity-mask class ctor) (procedure-arity-mask ctor)) #f)))
          (api-vec
            (list (apply api-map
                    (api-callable-entries class "<init>" #t 'registry (car shape)
                                          (cadr shape) (caddr shape))))))
        (api-vec '()))))

;; The classes whose instance methods are listed in full, so a method with no row is
;; unsupported. Any other class can also answer one from a dispatch arm
;; (register-method-arm!) that nothing here lists, so there a method with no row is
;; unlisted, which is weaker. The java.time classes that the jolt-lang/time library adds
;; methods to (format, atZone, atOffset) stay out for that reason.
;; test/chez/api-manifest-test.clj checks both halves for each of these but BigDecimal,
;; whose own dispatch table is read above.
(define api-complete-instance-dispatch
  '("java.io.BufferedInputStream" "java.io.BufferedOutputStream"
    "java.io.BufferedReader" "java.io.BufferedWriter" "java.io.ByteArrayInputStream"
    "java.io.ByteArrayOutputStream" "java.io.DataInputStream" "java.io.DataOutputStream"
    "java.io.File" "java.io.FileInputStream" "java.io.FileOutputStream"
    "java.io.FileReader" "java.io.FileWriter" "java.io.InputStreamReader"
    "java.io.OutputStreamWriter" "java.io.PrintStream"
    "java.io.PrintWriter" "java.io.PushbackInputStream" "java.io.PushbackReader"
    "java.io.StringReader" "java.io.StringWriter" "java.lang.Boolean" "java.lang.Byte"
    "java.lang.Character" "java.lang.Double" "java.lang.Float" "java.lang.Integer"
    "java.lang.Long" "java.lang.Short" "java.lang.String" "java.math.BigDecimal"
    "java.math.BigInteger" "java.net.URI" "java.net.URL" "java.sql.Timestamp"
    "java.time.DayOfWeek" "java.time.Duration" "java.time.Month" "java.time.Period"
    "java.time.temporal.ChronoField" "java.time.temporal.ChronoUnit"
    "java.time.temporal.ValueRange"
    "java.util.Date" "java.util.GregorianCalendar" "java.util.Random" "java.util.UUID"
    "java.util.concurrent.atomic.AtomicBoolean"
    "java.util.concurrent.atomic.AtomicInteger" "java.util.concurrent.atomic.AtomicLong"
    "java.util.concurrent.atomic.AtomicReference" "java.util.regex.Matcher"
    "java.util.regex.Pattern"))

(define (api-class-entry class)
  (let* ((constructors (api-constructors class))
         (fields (api-fields class))
         (methods (api-methods class))
         (callable? (or (fx>? (jolt-count constructors) 0)
                        (fx>? (jolt-count fields) 0)
                        (fx>? (jolt-count methods) 0))))
    (api-map (api-kw "name") class
             (api-kw "package") (api-package class)
             (api-kw "kind") (api-kw (cond ((jch-interface? class) "interface")
                                           ((jch-enum? class) "enum")
                                           (else "class")))
             (api-kw "support") (api-kw (if callable? "callable" "type-only"))
             (api-kw "instance-dispatch")
             (api-kw (if (member class api-complete-instance-dispatch) "complete" "partial"))
             (api-kw "supers") (api-vec (list-sort string<? (jch-direct-supers class)))
             (api-kw "constructors") constructors
             (api-kw "fields") fields
             (api-kw "methods") methods)))

;; jolt's own classes that load at their first use (java.time, java.net) have no members
;; to list until then.
(define (api-load-core-providers!)
  (for-each (lambda (p) (lib-try-autoload! (car (vector-ref p 2)))) core-class-providers))

(define (java-api-inventory)
  (lazy-shims-load-all!)
  (api-load-core-providers!)
  (api-map (api-kw "classes") (api-vec (map api-class-entry (jolt-class-names)))))

(def-var! "jolt.host" "java-api-inventory" java-api-inventory)
