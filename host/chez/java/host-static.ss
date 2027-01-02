;; host-static.ss — the host-interop registry core: the class-statics / class-ctors
;; / tagged-methods tables, the jhost record, and the emit entry points. The actual
;; entries are registered by host-static-methods.ss (Class/member statics) and
;; host-static-classes.ss (instantiable object classes), loaded after this; the
;; number-parsing family the statics hand results through is java-parse.ss,
;; loaded before.
;;
;; The analyzer lowers `Class/member` to a :host-static node and `(Class. ...)` /
;; `(new Class ...)` to a :host-new node (jolt-core/jolt/analyzer.clj); the Chez
;; emit lowers a value ref to (host-static-ref "Class" "member"), a
;; call head to (host-static-call "Class" "member" args...), and a constructor to
;; (host-new "Class" args...). This file is the runtime registry those three
;; resolve against — the class-statics / class-ctors /
;; tagged-methods registries,
;; restricted to the java.lang/util/net/io surface portable cljc code calls.
;; (java.time formatting is a separate increment.)
;;
;; Constructed host objects are `jhost` records (a tag + mutable state); their
;; (.method ...) calls reach record-method-dispatch (records.ss), extended below
;; with a jhost arm that dispatches through host-tagged-methods.
;;
;; Loaded from rt.ss LAST (after natives-str.ss / records.ss): it extends
;; record-method-dispatch and reuses jolt-str-piece / jolt-re-pattern.

;; ---- registries -------------------------------------------------------------
(define class-statics-tbl (make-hashtable string-hash string=?))   ; "Class" -> (member-ht)
(define class-ctors-tbl   (make-hashtable string-hash string=?))   ; "Class" -> ctor proc
(define host-methods-tbl  (make-hashtable string-hash string=?))   ; tag -> (method-ht)
;; Serializes every write to the registries in this file (class-statics-write!,
;; class-ctor-set!, register-host-methods!, ...). Chez mutexes are recursive, so
;; a writer that calls another takes it again freely.
(define host-registry-mu (make-mutex))

;; Does `nm` name a registered host class (has statics or a constructor)? The
;; analyzer's contract layer asks this to treat a bare Capitalized symbol as a
;; class; exposing it keeps the registry tables private to the java layer.
(define (host-class-registered? nm)
  (or (and (hashtable-ref class-statics-tbl nm #f) #t)
      (and (hashtable-ref class-ctors-tbl nm #f) #t)
      ;; a class a host shim registers when it loads (lazy-shims.ss)
      (lazy-shims-provides? nm)))
;; narrower: registered with STATICS (not just a constructor) — an imported class
;; short name used as a static-call target, distinct from a deftype's bare name.
(define (host-class-has-statics? nm) (and (hashtable-ref class-statics-tbl nm #f) #t))

;; A class token may arrive fully qualified (java.io.StringReader) or short
;; (StringReader). Register both; resolve by exact then by last dotted segment.
(define (short-class-name s)
  (let loop ((i (- (string-length s) 1)))
    (cond ((< i 0) s)
          ((char=? (string-ref s i) #\.) (substring s (+ i 1) (string-length s)))
          (else (loop (- i 1))))))

;; A member re-registered with a DIFFERENT value across files is drift (two
;; sources fighting over one static, last-wins silently deciding). This is a
;; diagnostic for the Pattern/compile+quote class of bug, but it ALSO fires when
;; two libraries legitimately shim the same class (jolt-crypto + http-client both
;; provide javax.crypto.Cipher/getInstance, etc.) — routine, not a bug. Gate it
;; behind JOLT_DEBUG so a normal run stays quiet (issue #422); set JOLT_DEBUG to
;; surface real drift. Registering the same member object twice (the FQN+short
;; double-register below, or a value equal? to the prior one) is never a collision.
(define (registry-collision! kind class member old new)
  (when (and (getenv "JOLT_DEBUG") (not (eq? old new)) (not (equal? old new)))
    (fprintf (current-error-port)
             "warning: ~a member ~a/~a registered twice with different values\n"
             kind class member)))

;; The host's own boot-time registrations (io.ss, host-static-classes.ss, …), the
;; statics counterpart of host-class-ctors-tbl. Together they are what "the
;; runtime provides this class" means: register-class-provider! drops a claim on
;; a class already in the tables, and at declaration time — jolt.deps, before any
;; library code runs — the only entries there are these. Both spellings, because a
;; claim is tested under both (class-spellings).
(define host-class-statics-tbl (make-hashtable string-hash string=?))

;; A lazy host shim registers on first reference, from whichever thread made it,
;; so these writes can meet a library's on another thread.
(define (register-class-statics! name members)
  (jolt-with-mutex host-registry-mu
    (hashtable-set! host-class-statics-tbl name #t)
    (hashtable-set! host-class-statics-tbl (short-class-name name) #t)
    (class-statics-merge! name members)))

;; Would register-class-provider! drop a :jolt/provides claim on this class?
;; Answered from the HOST tables and not the live ones: a class ANOTHER library
;; registered is still free to be declared — nothing has claimed it — and a
;; registration that just landed must not make itself the reason.
;; Another package's class of the same simple name is not this one.
(define (runtime-provides-class? name)
  (or (runtime-provides-spelling? name)
      (let ((short (short-class-name name)))
        (and (short-name-stands-for? short name)
             (runtime-provides-spelling? short)))))
;; The same for one spelling exactly — what register-class-provider! asks of each
;; spelling of a claim.
(define (runtime-provides-spelling? c)
  (and (or (hashtable-ref host-class-statics-tbl c #f)
           (hashtable-ref host-class-ctors-tbl c #f)
           ;; one a host shim registers when it loads, which may not have happened
           (lazy-shims-provides? c)
           ;; one a core stdlib provider claims (java.time.*, java.net.*), so a
           ;; library or lazy defrecord cannot hijack its simple-name autoload
           (exists (lambda (p) (and (member c (vector-ref p 2)) #t)) core-class-providers))
       #t))

;; ---- arity, before the member runs ------------------------------------------
;; The JVM resolves a call by its ARITY before it runs anything: an extra trailing
;; argument is "No matching method X found taking N args", never a silently
;; dropped value. A table entry written with a fixed signature already says which
;; arities it has — procedure-arity-mask reads them straight off the procedure —
;; so the only thing missing was asking. A `. rest` entry says nothing, which is
;; how (String/valueOf ca 1 2) came back "abc": valueOf's one arm took the array
;; and never looked at the offset and count it was handed.
;;
;; So a member with overloads writes them as a case-lambda rather than as one
;; rest-taking arm that picks arguments out of a list — the mask then carries the
;; overload set, and the two invocation sites below (host-static-call for a
;; static, the jhost arm for an instance method) enforce it with one bit test. A
;; member that is genuinely variadic on the JVM — String/format, String/join —
;; keeps its rest arg and stays unchecked, which is correct rather than lax.
;;
;; N is the JAVA argument count; an instance method's procedure also takes the
;; receiver, which is not one of them.
(define (host-arity-ok? f n self?)
  (bitwise-bit-set? (procedure-arity-mask f) (if self? (fx+ n 1) n)))

;; A wrapper that takes `. args` to do something for every call — coerce the
;; operands, check the receiver, count the arguments itself — reads as "any
;; arity" to the bit test above, and so hid its member's overload set: every
;; Math entry went through one such wrapper and (Math/abs 1 2) reached Chez's
;; own arity error, which names an anonymous procedure. These give a wrapper the
;; mask it actually honours, so the check keeps working through it.
;;
;;   (host-arity-like f wrapper)            ; wrapper answers exactly f's arities
;;   (host-arity-of arities self? wrapper)  ; ARITIES are Java argument counts
;;   (host-arity-over prior arities wrapper) ; an instance method that answers
;;                                           ; ARITIES and hands every other
;;                                           ; receiver to PRIOR
(define (host-arities->mask arities self?)
  (fold-left (lambda (m n) (bitwise-ior m (bitwise-arithmetic-shift-left 1 (if self? (fx+ n 1) n))))
             0 arities))
(define (host-arity-like f wrapper)
  (make-arity-wrapper-procedure wrapper (procedure-arity-mask f) #f))
(define (host-arity-of arities self? wrapper)
  (make-arity-wrapper-procedure wrapper (host-arities->mask arities self?) #f))
(define (host-arity-over prior arities wrapper)
  (make-arity-wrapper-procedure
    wrapper
    (bitwise-ior (procedure-arity-mask prior) (host-arities->mask arities #t))
    #f))

;; ---- the JVM's overload arities, for members that cannot state their own ------
;; A member written `(lambda (self . args) ...)` picks its overload out of the
;; argument list, so its procedure takes any count and the arity check above
;; passes everything: (Integer/parseInt "1" 10 3) answered 1 and dropped the 3,
;; (Thread/sleep 1 0 1) slept and answered nil. Rewriting ~170 such members as
;; case-lambdas would restate each body once per overload, so they declare the
;; JVM's arities here instead, and registration gives the procedure that mask.
;;
;; Each row is (key member count ...): the counts are the Java argument counts of
;; the member's public overloads, read by reflection from the JDK, never the
;; receiver. A static's key is the class's simple name (the FQN and the simple
;; name share one member table); an instance method's key is its jhost tag, and
;; a tag that serves several classes (in-stream, out-stream) takes the union.
;; `varargs` marks a member with a trailing `...` parameter: jolt accepts its
;; elements loose as well as in an array, so it stays open on purpose.
;;
;; A member with a fixed signature, or a wrapper built with host-arity-like /
;; host-arity-of, already answers its own arities and needs no row. `make
;; hostarity` fails on any member that still takes any count without a row here,
;; and on a row that names nothing registered.
(define host-static-arity-rows
  '(
    ("Array" "newInstance" varargs)
    ("Arrays" "asList" varargs)
    ("Arrays" "stream" 1 3)
    ("Collectors" "joining" 0 1 3)
    ("DoubleStream" "of" varargs)
    ("IntStream" "of" varargs)
    ("LongStream" "of" varargs)
    ("Stream" "of" varargs)
    ("Base64" "getMimeEncoder" 0 2)
    ("BigDecimal" "valueOf" 1 2)
    ("Byte" "parseByte" 1 2)
    ("Byte" "toString" 1)
    ("Byte" "valueOf" 1 2)
    ("Calendar" "getInstance" 0 1 2)
    ("Class" "forName" 1 2 3)
    ("Compiler" "eval" 1 2)
    ("CompletableFuture" "allOf" varargs)
    ("CompletableFuture" "anyOf" varargs)
    ("EnumSet" "of" varargs)
    ("List" "of" varargs)
    ("Set" "of" varargs)
    ("Map" "of" varargs)
    ("Map" "ofEntries" varargs)
    ("Executors" "newCachedThreadPool" 0 1)
    ("Executors" "newFixedThreadPool" 1 2)
    ("Executors" "newScheduledThreadPool" 1 2)
    ("Executors" "newSingleThreadExecutor" 0 1)
    ("Executors" "newSingleThreadScheduledExecutor" 0 1)
    ("Executors" "newVirtualThreadPerTaskExecutor" 0)
    ("Executors" "newThreadPerTaskExecutor" 1)
    ("Executors" "newWorkStealingPool" 0 1)
    ("File" "createTempFile" 2 3)
    ("FileChannel" "open" varargs)
    ("FileTime" "from" 1 2)
    ("FileSystems" "newFileSystem" 1 2 3)
    ("AclEntry" "newBuilder" 0 1)
    ("Files" "deleteIfExists" 1)
    ("Files" "readString" 1 2)
    ("Files" "readAllBytes" 1)
    ("Files" "find" 3 4)
    ("Files" "newBufferedReader" 1 2)
    ("Files" "newByteChannel" varargs)
    ("Files" "isSameFile" 2)
    ("Files" "setOwner" 2)
    ("Files" "getFileStore" 1)
    ("Files" "delete" 1)
    ("Files" "lines" 1 2)
    ("Files" "readSymbolicLink" 1)
    ("Files" "mismatch" 2)
    ("Files" "walkFileTree" 2 4)
    ("Files" "probeContentType" 1)
    ("Files" "setLastModifiedTime" 2)
    ("Files" "getFileAttributeView" 2 3)
    ("Files" "walk" varargs)
    ("Files" "writeString" 2 3 4)
    ("Files" "list" 1)
    ("Files" "newBufferedWriter" varargs)
    ("Files" "copy" varargs)
    ("Files" "createDirectories" varargs)
    ("Files" "createDirectory" varargs)
    ("Files" "createFile" varargs)
    ("Files" "createLink" 2)
    ("Files" "createSymbolicLink" varargs)
    ("Files" "createTempDirectory" varargs)
    ("Files" "createTempFile" varargs)
    ("Files" "exists" varargs)
    ("Files" "getAttribute" varargs)
    ("Files" "getLastModifiedTime" varargs)
    ("Files" "getOwner" varargs)
    ("Files" "getPosixFilePermissions" varargs)
    ("Files" "isDirectory" varargs)
    ("Files" "isExecutable" 1)
    ("Files" "isHidden" 1)
    ("Files" "isReadable" 1)
    ("Files" "isRegularFile" varargs)
    ("Files" "isSymbolicLink" 1)
    ("Files" "isWritable" 1)
    ("Files" "move" varargs)
    ("Files" "newDirectoryStream" 1 2)
    ("Files" "newInputStream" varargs)
    ("Files" "newOutputStream" varargs)
    ("Files" "notExists" varargs)
    ("Files" "readAllLines" 1 2)
    ("Files" "readAttributes" varargs)
    ("Files" "setAttribute" varargs)
    ("Files" "setPosixFilePermissions" 2)
    ("Files" "size" 1)
    ("Files" "write" varargs)
    ("GregorianCalendar" "getInstance" 0 1 2)
    ("HexFormat" "fromHexDigits" 1 3)
    ("HexFormat" "fromHexDigitsToLong" 1 3)
    ("Integer" "parseInt" 1 2 4)
    ("Integer" "toString" 1 2)
    ("Integer" "valueOf" 1 2)
    ("Integer" "valueOf(reflect)" 1 2)
    ("Keyword" "find" 1 2)
    ("Keyword" "intern" 1 2)
    ("Long" "parseLong" 1 2 4)
    ("Long" "toString" 1 2)
    ("Long" "valueOf" 1 2)
    ("Math" "random" 0)
    ("Math" "abs(reflect)" 1)
    ("Math" "copySign(reflect)" 2)
    ("Math" "getExponent(reflect)" 1)
    ("Math" "max(reflect)" 2)
    ("Math" "min(reflect)" 2)
    ("Math" "nextAfter(reflect)" 2)
    ("Math" "nextDown(reflect)" 1)
    ("Math" "nextUp(reflect)" 1)
    ("Math" "round(reflect)" 1)
    ("Math" "scalb(reflect)" 2)
    ("Math" "signum(reflect)" 1)
    ("Math" "ulp(reflect)" 1)
    ("NumberFormat" "getCurrencyInstance" 0 1)
    ("NumberFormat" "getInstance" 0 1)
    ("NumberFormat" "getIntegerInstance" 0 1)
    ("NumberFormat" "getNumberInstance" 0 1)
    ("NumberFormat" "getPercentInstance" 0 1)
    ("Numbers" "equiv" 2)
    ("Objects" "hash" varargs)
    ("Optional" "empty" 0)
    ("Path" "of" varargs)
    ("Paths" "get" varargs)
    ("Pattern" "compile" 1 2)
    ("RT" "aget" 2)
    ("RT" "alength" 1)
    ("RT" "assoc" 3)
    ("RT" "classForName" 1 3)
    ("RT" "classForNameNonLoading" 1)
    ("RT" "conj" 2)
    ("RT" "dissoc" 2)
    ("RT" "find" 2)
    ("RT" "list" 0 1 2 3 4 5)
    ("RT" "subvec" 3)
    ("RT" "uncheckedByteCast" 1)
    ("RT" "uncheckedCharCast" 1)
    ("RT" "uncheckedShortCast" 1)
    ("Short" "parseShort" 1 2)
    ("Short" "toString" 1)
    ("Short" "valueOf" 1 2)
    ("StrictMath" "random" 0)
    ("String" "format" varargs)
    ("String" "join" varargs)
    ("Symbol" "create" 1 2)
    ("Symbol" "intern" 1 2)
    ("System" "console" 0)
    ("System" "exit" 1)
    ("System" "gc" 0)
    ("System" "getProperty" 1 2)
    ("System" "lineSeparator" 0)
    ("System" "mapLibraryName" 1)
    ("System" "runFinalization" 0)
    ("Thread" "holdsLock" 1)
    ("Thread" "interrupted" 0)
    ("Thread" "sleep" 1 2)
    ("Thread" "yield" 0)
    ("URLDecoder" "decode" 1 2)
    ("URLEncoder" "encode" 1 2)
    ("Var" "intern" 2 3 4)))
(define host-method-arity-rows
  '(
    ("abq" "offer" 1 3)
    ("abq" "poll" 0 2)
    ("abq" "toArray" 0 1)
    ;; PriorityBlockingQueue (priority-blocking-queue.ss): offer(e) / offer(e,
    ;; timeout, unit), poll() / poll(timeout, unit)
    ("jx-pbq" "offer" 1 3)
    ("jx-pbq" "poll" 0 2)
    ("arraydeque" "add" 1)
    ("arraydeque" "addAll" 1)
    ("arraydeque" "toArray" 0 1)
    ("arraylist" "add" 1 2)
    ("arraylist" "addAll" 1 2)
    ("arraylist" "toArray" 0 1)
    ("arrays-aslist" "toArray" 0 1)
    ("chm" "containsKey" 1)
    ("chm" "containsValue" 1)
    ("chm" "get" 1)
    ("chm" "put" 2)
    ("chm" "putIfAbsent" 2)
    ("chm" "remove" 1 2)
    ("immutable-list" "toArray" 0 1)
    ("calendar" "set" 2 3 5 6)
    ("char-array-reader" "mark" 1)
    ("char-array-reader" "read" 0 1 3)
    ("char-reader" "mark" 1)
    ("char-reader" "read" 0 1 3)
    ("char-writer" "append" 1 3)
    ("char-writer" "write" 1 3)
    ("charset-decoder" "decode" 1 3)
    ("class" "getConstructor" varargs)
    ("class" "getDeclaredConstructor" varargs)
    ("class" "getDeclaredMethod" varargs)
    ("class" "getMethod" varargs)
    ("class-ctor" "newInstance" varargs)
    ("count-down-latch" "await" 0 2)
    ("cyclic-barrier" "await" 0 2)
    ("timer" "schedule" 2 3)
    ("executor-service" "awaitTermination" 2)
    ("executor-service" "invokeAll" 1 3)
    ("executor-service" "invokeAny" 1 3)
    ("forkjoin-pool" "submit" 1 2)
    ("forkjoin-pool" "execute" 1)
    ("forkjoin-pool" "invokeAll" 1 3)
    ("forkjoin-pool" "invokeAny" 1 3)
    ("forkjoin-pool" "awaitTermination" 2)
    ("forkjoin-pool" "isShutdown" 0)
    ("forkjoin-pool" "isTerminated" 0)
    ("forkjoin-pool" "getPoolSize" 0)
    ("forkjoin-pool" "getActiveCount" 0)
    ("forkjoin-pool" "toString" 0)
    ("sync-queue" "offer" 1 3)
    ("sync-queue" "poll" 0 2)
    ("sync-queue" "toArray" 0 1)
    ("executor-queue-view" "toArray" 0 1)
    ("executor-queue-view-sync" "toArray" 0 1)
    ("executor-queue-view-abq" "toArray" 0 1)
    ("executor-queue-view-delayed" "toArray" 0 1)
    ("vthread-executor" "awaitTermination" 2)
    ("vthread-executor" "invokeAll" 1 3)
    ("vthread-executor" "invokeAny" 1 3)
    ("future-task" "cancel" 1)
    ("future-task" "get" 0 2)
    ("hashset" "toArray" 0 1)
    ;; java.util.stream (streams.ss). The primitive streams have no 3-argument
    ;; reduce or 1-argument collect, and toArray takes no generator.
    ("stream" "collect" 1 3)
    ("stream" "reduce" 1 2 3)
    ("stream" "toArray" 0 1)
    ("int-stream" "collect" 3)
    ("int-stream" "reduce" 1 2)
    ("int-stream" "toArray" 0)
    ("long-stream" "collect" 3)
    ("long-stream" "reduce" 1 2)
    ("long-stream" "toArray" 0)
    ("double-stream" "collect" 3)
    ("double-stream" "reduce" 1 2)
    ("double-stream" "toArray" 0)
    ("in-stream" "mark" 1)
    ("in-stream" "read" 0 1 3)
    ("in-stream" "readNBytes" 1 3)
    ("in-stream" "skip" 1)
    ("in-stream" "skipNBytes" 1)
    ("in-stream" "unread" 1 3)
    ("j-future" "cancel" 1)
    ("j-future" "get" 0 2)
    ("jolt-runtime" "exec" 1 2 3)
    ("linkedlist" "add" 1 2)
    ("linkedlist" "addAll" 1 2)
    ("linkedlist" "toArray" 0 1)
    ("nio-filesystem" "getPath" varargs)
    ("nio-path" "register" varargs)
    ("nio-path" "resolve" varargs)
    ("acl-entry-builder" "setPermissions" varargs)
    ("acl-entry-builder" "setFlags" varargs)
    ("nio-path" "toRealPath" varargs)
    ("zip-file-system-provider" "newFileSystem" varargs)
    ("zip-file-system-provider" "newInputStream" varargs)
    ("zip-file-system-provider" "newOutputStream" varargs)
    ("zip-file-system-provider" "newByteChannel" varargs)
    ("zip-file-system-provider" "newDirectoryStream" 1 2)
    ("zip-file-system-provider" "createDirectory" varargs)
    ("zip-file-system-provider" "delete" 1)
    ("zip-file-system-provider" "deleteIfExists" 1)
    ("zip-file-system-provider" "copy" varargs)
    ("zip-file-system-provider" "move" varargs)
    ("zip-file-system-provider" "isSameFile" 2)
    ("zip-file-system-provider" "isHidden" 1)
    ("zip-file-system-provider" "getFileStore" 1)
    ("zip-file-system-provider" "checkAccess" varargs)
    ("zip-file-system-provider" "readAttributes" varargs)
    ("zip-file-system-provider" "setAttribute" varargs)
    ("zip-nio-filesystem" "getPath" varargs)
    ("host-file-system-provider" "newFileSystem" varargs)
    ("host-file-system-provider" "newInputStream" varargs)
    ("host-file-system-provider" "newOutputStream" varargs)
    ("host-file-system-provider" "newFileChannel" varargs)
    ("host-file-system-provider" "newByteChannel" varargs)
    ("host-file-system-provider" "newDirectoryStream" 1 2)
    ("host-file-system-provider" "createDirectory" varargs)
    ("host-file-system-provider" "createSymbolicLink" varargs)
    ("host-file-system-provider" "createLink" 2)
    ("host-file-system-provider" "delete" 1)
    ("host-file-system-provider" "deleteIfExists" 1)
    ("host-file-system-provider" "readSymbolicLink" 1)
    ("host-file-system-provider" "copy" varargs)
    ("host-file-system-provider" "move" varargs)
    ("host-file-system-provider" "isSameFile" 2)
    ("host-file-system-provider" "isHidden" 1)
    ("host-file-system-provider" "getFileStore" 1)
    ("host-file-system-provider" "checkAccess" varargs)
    ("host-file-system-provider" "getFileAttributeView" varargs)
    ("host-file-system-provider" "readAttributes" varargs)
    ("host-file-system-provider" "readAttributesIfExists" varargs)
    ("host-file-system-provider" "setAttribute" varargs)
    ("host-file-system-provider" "exists" varargs)
    ("embedded-file-system-provider" "getScheme" 0)
    ("embedded-file-system-provider" "newFileSystem" varargs)
    ("embedded-file-system-provider" "getFileSystem" 1)
    ("embedded-file-system-provider" "getPath" 1)
    ("embedded-file-system-provider" "newInputStream" varargs)
    ("embedded-file-system-provider" "newOutputStream" varargs)
    ("embedded-file-system-provider" "newFileChannel" varargs)
    ("embedded-file-system-provider" "newAsynchronousFileChannel" varargs)
    ("embedded-file-system-provider" "newByteChannel" varargs)
    ("embedded-file-system-provider" "newDirectoryStream" 1 2)
    ("embedded-file-system-provider" "createDirectory" varargs)
    ("embedded-file-system-provider" "createSymbolicLink" varargs)
    ("embedded-file-system-provider" "createLink" 2)
    ("embedded-file-system-provider" "delete" 1)
    ("embedded-file-system-provider" "deleteIfExists" 1)
    ("embedded-file-system-provider" "readSymbolicLink" 1)
    ("embedded-file-system-provider" "copy" varargs)
    ("embedded-file-system-provider" "move" varargs)
    ("embedded-file-system-provider" "isSameFile" 2)
    ("embedded-file-system-provider" "isHidden" 1)
    ("embedded-file-system-provider" "getFileStore" 1)
    ("embedded-file-system-provider" "checkAccess" varargs)
    ("embedded-file-system-provider" "getFileAttributeView" varargs)
    ("embedded-file-system-provider" "readAttributes" varargs)
    ("embedded-file-system-provider" "readAttributesIfExists" varargs)
    ("embedded-file-system-provider" "setAttribute" varargs)
    ("embedded-file-system-provider" "exists" varargs)
    ("embedded-nio-filesystem" "provider" 0)
    ("embedded-nio-filesystem" "getPath" varargs)
    ("embedded-nio-filesystem" "getPathMatcher" 1)
    ("embedded-nio-filesystem" "getSeparator" 0)
    ("embedded-nio-filesystem" "getRootDirectories" 0)
    ("embedded-nio-filesystem" "getFileStores" 0)
    ("embedded-nio-filesystem" "supportedFileAttributeViews" 0)
    ("embedded-nio-filesystem" "getUserPrincipalLookupService" 0)
    ("embedded-nio-filesystem" "newWatchService" 0)
    ("embedded-nio-filesystem" "isReadOnly" 0)
    ("embedded-nio-filesystem" "isOpen" 0)
    ("embedded-nio-filesystem" "close" 0)
    ("embedded-file-store" "name" 0)
    ("embedded-file-store" "type" 0)
    ("embedded-file-store" "isReadOnly" 0)
    ("embedded-file-store" "getTotalSpace" 0)
    ("embedded-file-store" "getUsableSpace" 0)
    ("embedded-file-store" "getUnallocatedSpace" 0)
    ("embedded-file-store" "getBlockSize" 0)
    ("embedded-file-store" "getBlockCount" 0)
    ("embedded-file-store" "getFreeBlocks" 0)
    ("embedded-file-store" "getAvailableBlocks" 0)
    ("embedded-file-store" "supportsFileAttributeView" 1)
    ("embedded-file-store" "getAttribute" 1)
    ("embedded-file-store" "getFileStoreAttributeView" 1)
    ("embedded-principal-lookup" "lookupPrincipalByName" 1)
    ("embedded-principal-lookup" "lookupPrincipalByGroupName" 1)
    ("embedded-watch-service" "poll" 0 2)
    ("embedded-watch-service" "take" 0)
    ("embedded-watch-service" "close" 0)
    ("embedded-watch-key" "watchable" 0)
    ("embedded-watch-key" "pollEvents" 0)
    ("embedded-watch-key" "reset" 0)
    ("embedded-watch-key" "cancel" 0)
    ("embedded-watch-key" "isValid" 0)
    ("embedded-byte-channel" "read" 1)
    ("embedded-byte-channel" "write" 1)
    ("embedded-byte-channel" "position" 0 1)
    ("embedded-byte-channel" "size" 0)
    ("embedded-byte-channel" "truncate" 1)
    ("embedded-byte-channel" "isOpen" 0)
    ("embedded-byte-channel" "close" 0)
    ("embedded-jar-url-connection" "connect" 0)
    ("embedded-jar-url-connection" "setConnectTimeout" 1)
    ("embedded-jar-url-connection" "getConnectTimeout" 0)
    ("embedded-jar-url-connection" "setReadTimeout" 1)
    ("embedded-jar-url-connection" "getReadTimeout" 0)
    ("embedded-jar-url-connection" "getURL" 0)
    ("embedded-jar-url-connection" "getContentLength" 0)
    ("embedded-jar-url-connection" "getContentLengthLong" 0)
    ("embedded-jar-url-connection" "getContentType" 0)
    ("embedded-jar-url-connection" "getContentEncoding" 0)
    ("embedded-jar-url-connection" "getExpiration" 0)
    ("embedded-jar-url-connection" "getDate" 0)
    ("embedded-jar-url-connection" "getLastModified" 0)
    ("embedded-jar-url-connection" "getHeaderField" 1)
    ("embedded-jar-url-connection" "getHeaderFields" 0)
    ("embedded-jar-url-connection" "getHeaderFieldInt" 2)
    ("embedded-jar-url-connection" "getHeaderFieldLong" 2)
    ("embedded-jar-url-connection" "getHeaderFieldDate" 2)
    ("embedded-jar-url-connection" "getHeaderFieldKey" 1)
    ("embedded-jar-url-connection" "getContent" 0 1)
    ("embedded-jar-url-connection" "getPermission" 0)
    ("embedded-jar-url-connection" "getInputStream" 0)
    ("embedded-jar-url-connection" "getOutputStream" 0)
    ("embedded-jar-url-connection" "toString" 0)
    ("embedded-jar-url-connection" "setDoInput" 1)
    ("embedded-jar-url-connection" "getDoInput" 0)
    ("embedded-jar-url-connection" "setDoOutput" 1)
    ("embedded-jar-url-connection" "getDoOutput" 0)
    ("embedded-jar-url-connection" "setAllowUserInteraction" 1)
    ("embedded-jar-url-connection" "getAllowUserInteraction" 0)
    ("embedded-jar-url-connection" "setUseCaches" 1)
    ("embedded-jar-url-connection" "getUseCaches" 0)
    ("embedded-jar-url-connection" "setIfModifiedSince" 1)
    ("embedded-jar-url-connection" "getIfModifiedSince" 0)
    ("embedded-jar-url-connection" "setDefaultUseCaches" 1)
    ("embedded-jar-url-connection" "getDefaultUseCaches" 0)
    ("embedded-jar-url-connection" "setRequestProperty" 2)
    ("embedded-jar-url-connection" "addRequestProperty" 2)
    ("embedded-jar-url-connection" "getRequestProperty" 1)
    ("embedded-jar-url-connection" "getRequestProperties" 0)
    ("embedded-jar-url-connection" "getJarFileURL" 0)
    ("embedded-jar-url-connection" "getEntryName" 0)
    ("embedded-jar-url-connection" "getJarFile" 0)
    ("embedded-jar-url-connection" "getManifest" 0)
    ("embedded-jar-url-connection" "getJarEntry" 0)
    ("embedded-jar-url-connection" "getAttributes" 0)
    ("embedded-jar-url-connection" "getMainAttributes" 0)
    ("embedded-jar-url-connection" "getCertificates" 0)
    ("embedded-jar-file" "getEntry" 1)
    ("embedded-jar-file" "getJarEntry" 1)
    ("embedded-jar-file" "getInputStream" 1)
    ("embedded-jar-file" "entries" 0)
    ("embedded-jar-file" "stream" 0)
    ("embedded-jar-file" "versionedStream" 0)
    ("embedded-jar-file" "size" 0)
    ("embedded-jar-file" "getName" 0)
    ("embedded-jar-file" "toString" 0)
    ("embedded-jar-file" "getComment" 0)
    ("embedded-jar-file" "getManifest" 0)
    ("embedded-jar-file" "getVersion" 0)
    ("embedded-jar-file" "isMultiRelease" 0)
    ("embedded-jar-file" "close" 0)
    ("jar-manifest" "getMainAttributes" 0)
    ("jar-manifest" "getEntries" 0)
    ("jar-manifest" "getAttributes" 1)
    ("jar-manifest" "clear" 0)
    ("jar-manifest" "write" 1)
    ("jar-manifest" "read" 1)
    ("jar-manifest" "equals" 1)
    ("jar-manifest" "hashCode" 0)
    ("jar-manifest" "clone" 0)
    ("jar-attributes" "get" 1)
    ("jar-attributes" "getValue" 1)
    ("jar-attributes" "put" 2)
    ("jar-attributes" "putValue" 2)
    ("jar-attributes" "containsValue" 1)
    ("jar-attributes" "containsKey" 1)
    ("jar-attributes" "putAll" 1)
    ("jar-attributes" "clear" 0)
    ("jar-attributes" "size" 0)
    ("jar-attributes" "isEmpty" 0)
    ("jar-attributes" "keySet" 0)
    ("jar-attributes" "values" 0)
    ("jar-attributes" "entrySet" 0)
    ("jar-attributes" "clone" 0)
    ("jar-attributes" "equals" 1)
    ("jar-attributes" "hashCode" 0)
    ("attributes-name" "toString" 0)
    ("attributes-name" "equals" 1)
    ("attributes-name" "hashCode" 0)
    ("runtime-version" "feature" 0)
    ("runtime-version" "toString" 0)
    ("out-stream" "finish" 0)
    ("out-stream" "toString" 0 1)
    ("out-stream" "write" 1 3)
    ("port-writer" "append" 1 3)
    ("port-writer" "write" 1 3)
    ("print-stream" "append" 1 3)
    ("print-stream" "format" varargs)
    ("print-stream" "printf" varargs)
    ("print-stream" "write" 1 3)
    ("print-writer" "append" 1 3)
    ("print-writer" "format" varargs)
    ("print-writer" "printf" varargs)
    ("print-writer" "write" 1 3)
    ("console" "format" varargs)
    ("console" "printf" varargs)
    ("console" "readLine" varargs)
    ("console" "readPassword" varargs)
    ("print-writer-on" "append" 1 3)
    ("print-writer-on" "write" 1 3)
    ("process" "waitFor" 0 1 2)
    ("process-builder" "command" varargs)
    ("process-builder" "directory" 0 1)
    ("process-builder" "redirectError" 0 1)
    ("process-builder" "redirectErrorStream" 0 1)
    ("process-builder" "redirectInput" 0 1)
    ("process-builder" "redirectOutput" 0 1)
    ("properties" "getProperty" 1 2)
    ("piped-reader" "mark" 1)
    ("piped-reader" "read" 0 1 3)
    ("piped-writer" "append" 1 3)
    ("piped-writer" "write" 1 3)
    ("pushback-reader" "read" 0 1 3)
    ("pushback-reader" "unread" 1 3)
    ("random" "nextInt" 0 1 2)
    ("random" "nextLong" 0 1 2)
    ("random" "nextDouble" 0 1 2)
    ("random" "nextFloat" 0 1 2)
    ("random" "nextGaussian" 0 2)
    ("random" "ints" 0 1 2 3)
    ("random" "longs" 0 1 2 3)
    ("random" "doubles" 0 1 2 3)
    ("lbd" "offer" 1 3)
    ("lbd" "offerFirst" 1 3)
    ("lbd" "offerLast" 1 3)
    ("lbd" "poll" 0 2)
    ("lbd" "pollFirst" 0 2)
    ("lbd" "pollLast" 0 2)
    ("lbd" "toArray" 0 1)
    ("random-access-file" "read" 0 1 3)
    ("random-access-file" "readFully" 1 3)
    ("random-access-file" "write" 1 3)
    ("splittable-random" "nextDouble" 0 1 2)
    ("splittable-random" "nextInt" 0 1 2)
    ("splittable-random" "nextLong" 0 1 2)
    ("thread-local-random" "nextInt" 0 1 2)
    ("thread-local-random" "nextLong" 0 1 2)
    ("thread-local-random" "nextDouble" 0 1 2)
    ("thread-local-random" "nextFloat" 0 1 2)
    ("thread-local-random" "nextGaussian" 0 2)
    ("thread-local-random" "ints" 0 1 2 3)
    ("thread-local-random" "longs" 0 1 2 3)
    ("thread-local-random" "doubles" 0 1 2 3)
    ("hex-format" "formatHex" 1 2 3 4)
    ("hex-format" "parseHex" 1 3)
    ("hex-format" "toHexDigits" 1 2)
    ("reader-adapter" "mark" 1)
    ("reader-adapter" "read" 0 1 3)
    ("reentrant-lock" "tryLock" 0 2)
    ("condition" "await" 0 2)
    ("ref-queue" "poll" 0)
    ("ref-queue" "remove" 0 1)
    ("reflect-method" "invoke" varargs)
    ("rw-read-lock" "tryLock" 0 2)
    ("rw-write-lock" "tryLock" 0 2)
    ("securerandom" "nextInt" 0 1 2)
    ("semaphore" "acquire" 0 1)
    ("semaphore" "acquireUninterruptibly" 0 1)
    ("semaphore" "release" 0 1)
    ("semaphore" "tryAcquire" 0 1 2 3)
    ("securerandom" "setSeed" 1)
    ("string-reader" "mark" 1)
    ("string-reader" "read" 0 1 3)
    ("url" "openConnection" 0 1)
    ("user-thread" "interrupt" 0)
    ("vthread-builder" "name" 1 2)
    ("user-thread" "join" 0 1 2)
    ("writer" "append" 1 3)
    ("writer" "write" 1 3)
    ("writer" "write([C)" 1 3)
    ("zip-adler32" "update" 1 3)
    ("zip-crc32" "update" 1 3)))
;; The constructors' rows are ctor-arities.ss's.
(define host-ctor-arities
  (let ((t (make-hashtable string-hash string=?)))
    (for-each (lambda (r) (hashtable-set! t (car r) (cdr r))) host-ctor-arity-rows)
    t))
(define (host-arity-rows->table rows)
  (let ((t (make-hashtable string-hash string=?)))
    (for-each (lambda (r) (hashtable-set! t (string-append (car r) "/" (cadr r)) (cddr r))) rows)
    t))
(define host-static-arities (host-arity-rows->table host-static-arity-rows))
(define host-method-arities (host-arity-rows->table host-method-arity-rows))

;; A member procedure as registration stores it: an open procedure with a fixed
;; row gets the row's mask, narrowed to what the procedure itself accepts.
;;
;; One wrapper per procedure and mask: a class registered under both spellings
;; (Thread and java.lang.Thread) hands the same procedure over twice, and the
;; second registration must store the SAME value, or registry-collision!
;; reports the boot as drifting. The mask is part of the key because one
;; procedure can serve two members with different overloads.
(define host-arity-wrappers (make-weak-eq-hashtable))   ; f -> ((mask . wrapper) ...)
(define (host-arity-declared table key member f self?)
  (if (and (procedure? f) (< (procedure-arity-mask f) 0))
      (let ((row (hashtable-ref table (string-append key "/" member) #f)))
        (if (and row (not (eq? (car row) 'varargs)))
            (let ((mask (bitwise-and (procedure-arity-mask f) (host-arities->mask row self?))))
              (let* ((known (hashtable-ref host-arity-wrappers f '()))
                     (hit (assv mask known)))
                (if hit
                    (cdr hit)
                    (let ((w (make-arity-wrapper-procedure f mask #f)))
                      (hashtable-set! host-arity-wrappers f (cons (cons mask w) known))
                      w))))
            f))
      f))

;; ---- an argument no primitive overload fits -----------------------------------
;; The Reflector matches a primitive parameter only to that primitive's box
;; (paramArgTypeMatch): an int to an Integer or a Long, a long to a Long, a double
;; or float to a Double or a Float, a char to a Character, and never to nil. So a
;; call to a static with SEVERAL overloads at that argument count, made with an
;; argument at a position every one of them declares primitive, fits none when
;; no overload's primitive there takes it: (Character/isDigit (identity "a")),
;; (Character/getType (identity 1.5)) and (Math/abs (identity nil)) are all "No
;; matching method ... found taking 1 args", an IllegalArgumentException
;; (jolt#1928, jolt-0gxit). And a Long the Reflector hands an int parameter is
;; its intValue, which wraps: (Character/isLetter (identity 4294967393)) asks
;; about 97.
;;
;; Only a call the compiler could not resolve reaches the shim this way: an
;; argument jolt types as a primitive arrives converted, and an untyped one is
;; exactly the call the JVM compiler leaves to the Reflector. A member with ONE
;; overload at that count has no row: the JVM compiler resolves to it directly
;; and unboxes, which its shim does (Character/isAlphabetic,
;; Long/numberOfLeadingZeros).
;;
;; Each row is (key member count (position kind ...) ...): the positions, counted
;; from 0, where every public static overload of that count takes a primitive,
;; and the primitives they take there, read by reflection from the JDK. A member
;; may have one row per count. Registration wraps the member: an argument of the
;; shape the shim takes as it is (a char where a char overload is, a fixnum in
;; range where an int or long one is, a flonum where a double or float one is)
;; reaches it untouched, so a correct call pays a type test or two; anything else
;; takes the full match, which refuses what no kind takes and wraps a long for a
;; position no long overload has. `make hostnilprim` fails on a row that names
;; nothing registered at that count, and on a row whose member does not refuse.
(define host-static-nil-prim-rows
  '(
    ("Arrays" "compare" 6 (1 int) (2 int) (4 int) (5 int))
    ("Arrays" "compareUnsigned" 6 (1 int) (2 int) (4 int) (5 int))
    ("Arrays" "copyOf" 2 (1 int))
    ("Arrays" "copyOfRange" 3 (1 int) (2 int))
    ("Arrays" "fill" 4 (1 int) (2 int))
    ("Arrays" "mismatch" 6 (1 int) (2 int) (4 int) (5 int))
    ("Arrays" "parallelSort" 3 (1 int) (2 int))
    ("Arrays" "sort" 3 (1 int) (2 int))
    ("Arrays" "stream" 3 (1 int) (2 int))
    ("BigDecimal" "valueOf" 1 (0 long double))
    ("Character" "codePointAt" 2 (1 int))
    ("Character" "codePointBefore" 2 (1 int))
    ("Character" "codePointCount" 3 (1 int) (2 int))
    ("Character" "digit" 2 (0 char int) (1 int))
    ("Character" "getDirectionality" 1 (0 char int))
    ("Character" "getNumericValue" 1 (0 char int))
    ("Character" "getType" 1 (0 char int))
    ("Character" "isDefined" 1 (0 char int))
    ("Character" "isDigit" 1 (0 char int))
    ("Character" "isISOControl" 1 (0 char int))
    ("Character" "isIdentifierIgnorable" 1 (0 char int))
    ("Character" "isJavaIdentifierPart" 1 (0 char int))
    ("Character" "isJavaIdentifierStart" 1 (0 char int))
    ("Character" "isLetter" 1 (0 char int))
    ("Character" "isLetterOrDigit" 1 (0 char int))
    ("Character" "isLowerCase" 1 (0 char int))
    ("Character" "isMirrored" 1 (0 char int))
    ("Character" "isSpaceChar" 1 (0 char int))
    ("Character" "isTitleCase" 1 (0 char int))
    ("Character" "isUnicodeIdentifierPart" 1 (0 char int))
    ("Character" "isUnicodeIdentifierStart" 1 (0 char int))
    ("Character" "isUpperCase" 1 (0 char int))
    ("Character" "isWhitespace" 1 (0 char int))
    ("Character" "toLowerCase" 1 (0 char int))
    ("Character" "toString" 1 (0 char int))
    ("Character" "toTitleCase" 1 (0 char int))
    ("Character" "toUpperCase" 1 (0 char int))
    ("Math" "abs" 1 (0 int long float double))
    ("Math" "absExact" 1 (0 int long))
    ("Math" "addExact" 2 (0 int long) (1 int long))
    ("Math" "ceilDiv" 2 (0 int long) (1 int long))
    ("Math" "ceilDivExact" 2 (0 int long) (1 int long))
    ("Math" "ceilMod" 2 (0 int long) (1 int long))
    ("Math" "clamp" 3 (0 long float double) (1 int long float double) (2 int long float double))
    ("Math" "copySign" 2 (0 float double) (1 float double))
    ("Math" "decrementExact" 1 (0 int long))
    ("Math" "divideExact" 2 (0 int long) (1 int long))
    ("Math" "floorDiv" 2 (0 int long) (1 int long))
    ("Math" "floorDivExact" 2 (0 int long) (1 int long))
    ("Math" "floorMod" 2 (0 int long) (1 int long))
    ("Math" "fma" 3 (0 float double) (1 float double) (2 float double))
    ("Math" "getExponent" 1 (0 float double))
    ("Math" "incrementExact" 1 (0 int long))
    ("Math" "max" 2 (0 int long float double) (1 int long float double))
    ("Math" "min" 2 (0 int long float double) (1 int long float double))
    ("Math" "multiplyExact" 2 (0 int long) (1 int long))
    ("Math" "negateExact" 1 (0 int long))
    ("Math" "nextAfter" 2 (0 float double) (1 double))
    ("Math" "nextDown" 1 (0 float double))
    ("Math" "nextUp" 1 (0 float double))
    ("Math" "round" 1 (0 float double))
    ("Math" "scalb" 2 (0 float double) (1 int))
    ("Math" "signum" 1 (0 float double))
    ("Math" "subtractExact" 2 (0 int long) (1 int long))
    ("Math" "ulp" 1 (0 float double))
    ("Objects" "checkIndex" 2 (0 int long) (1 int long))
    ("Objects" "checkFromToIndex" 3 (0 int long) (1 int long) (2 int long))
    ("Objects" "checkFromIndexSize" 3 (0 int long) (1 int long) (2 int long))
    ("StrictMath" "abs" 1 (0 int long float double))
    ("StrictMath" "absExact" 1 (0 int long))
    ("StrictMath" "addExact" 2 (0 int long) (1 int long))
    ("StrictMath" "ceilDiv" 2 (0 int long) (1 int long))
    ("StrictMath" "ceilDivExact" 2 (0 int long) (1 int long))
    ("StrictMath" "ceilMod" 2 (0 int long) (1 int long))
    ("StrictMath" "clamp" 3 (0 long float double) (1 int long float double) (2 int long float double))
    ("StrictMath" "copySign" 2 (0 float double) (1 float double))
    ("StrictMath" "decrementExact" 1 (0 int long))
    ("StrictMath" "divideExact" 2 (0 int long) (1 int long))
    ("StrictMath" "floorDiv" 2 (0 int long) (1 int long))
    ("StrictMath" "floorDivExact" 2 (0 int long) (1 int long))
    ("StrictMath" "floorMod" 2 (0 int long) (1 int long))
    ("StrictMath" "fma" 3 (0 float double) (1 float double) (2 float double))
    ("StrictMath" "getExponent" 1 (0 float double))
    ("StrictMath" "incrementExact" 1 (0 int long))
    ("StrictMath" "max" 2 (0 int long float double) (1 int long float double))
    ("StrictMath" "min" 2 (0 int long float double) (1 int long float double))
    ("StrictMath" "multiplyExact" 2 (0 int long) (1 int long))
    ("StrictMath" "negateExact" 1 (0 int long))
    ("StrictMath" "nextAfter" 2 (0 float double) (1 double))
    ("StrictMath" "nextDown" 1 (0 float double))
    ("StrictMath" "nextUp" 1 (0 float double))
    ("StrictMath" "round" 1 (0 float double))
    ("StrictMath" "scalb" 2 (0 float double) (1 int))
    ("StrictMath" "signum" 1 (0 float double))
    ("StrictMath" "subtractExact" 2 (0 int long) (1 int long))
    ("StrictMath" "ulp" 1 (0 float double))
    ))
;; A position's kinds as bits: 1 char, 2 int, 4 long, 8 double or float.
(define (host-prim-kind-mask kinds)
  (fold-left (lambda (m k) (fxior m (case k ((char) 1) ((int) 2) ((long) 4) ((float double) 8) (else 0))))
             0 kinds))
;; "Key/member" -> ((count (position . mask) ...) ...), one entry per row
(define host-static-nil-prims
  (let ((t (make-hashtable string-hash string=?)))
    (for-each (lambda (r)
                (let ((k (string-append (car r) "/" (cadr r))))
                  (hashtable-set! t k (cons (cons (caddr r)
                                                  (map (lambda (p) (cons (car p) (host-prim-kind-mask (cdr p))))
                                                       (cdddr r)))
                                            (hashtable-ref t k '())))))
              host-static-nil-prim-rows)
    t))
(define (host-nil-prim-refuse member n)
  (throw-jvm 'IllegalArgumentException
             (string-append "No matching method " member " found taking "
                            (number->string n) " args")))
;; Whether X has a shape the shim takes as it is at a position of kinds MASK (0:
;; no guard there). Open code: it sits in front of Character/isDigit and Math/max.
(define-syntax host-prim-fast?
  (syntax-rules ()
    ((_ m x)
     (let ((v x))
       (or (fx=? m 0)
           (cond ((fixnum? v)
                  (or (not (fx=? 0 (fxand m 4)))
                      (and (not (fx=? 0 (fxand m 2))) (fx>=? v -2147483648) (fx<=? v 2147483647))))
                 ((char? v) (not (fx=? 0 (fxand m 1))))
                 ((flonum? v) (not (fx=? 0 (fxand m 8))))
                 (else #f)))))))
;; The Reflector's match of X at a position of kinds MASK: the argument as the
;; shim should see it, or FAIL when no kind there takes it. jolt has one integer
;; type, so every integer in the long range reads as a Long; a BigInt, a Ratio,
;; a BigDecimal, nil and anything that is no number or char fit nothing.
(define (host-prim-fit x m fail)
  (cond ((fx=? m 0) x)
        ((or (char? x) (jsurr? x)) (if (not (fx=? 0 (fxand m 1))) x fail))
        ((and (number? x) (exact? x) (integer? x)
              (<= -9223372036854775808 x 9223372036854775807))
         (cond ((not (fx=? 0 (fxand m 4))) x)
               ((not (fx=? 0 (fxand m 2))) (jvm-wrap x 32))
               (else fail)))
        ((or (flonum? x) (jfloat? x)) (if (not (fx=? 0 (fxand m 8))) x fail))
        (else fail)))
;; The call past the fast path: every guarded argument through the match, then
;; the shim with what the match made of them.
(define (host-prim-slow member f masks args)
  (let ((fail (list 'fail)))
    (let loop ((as args) (ms masks) (acc '()))
      (if (null? as)
          (apply f (reverse acc))
          (let ((v (host-prim-fit (car as) (car ms) fail)))
            (if (eq? v fail)
                (host-nil-prim-refuse member (length args))
                (loop (cdr as) (cdr ms) (cons v acc))))))))
;; The member as registration stores it, keeping its arity mask. The one- to
;; three-argument calls test their positions without consing an argument list:
;; Math/max and Character/isDigit are hot on an untyped argument. One wrapper per
;; procedure and member, as for host-arity-declared: the FQN and the simple name
;; hand the same procedure over twice, and must store the same value.
(define host-nil-prim-wrappers (make-weak-eq-hashtable))   ; f -> ((key . wrapper) ...)
(define (host-nil-prim-declared key member f)
  (let ((guards (and (procedure? f)
                     (hashtable-ref host-static-nil-prims (string-append key "/" member) #f))))
    (if (not guards)
        f
        (let* ((rk (string-append key "/" member))
               (known (hashtable-ref host-nil-prim-wrappers f '()))
               (hit (assoc rk known)))
          (if hit
              (cdr hit)
              (let* ((masks (lambda (n)       ; the kinds mask of each position at count n
                              (let ((g (assv n guards)))
                                (let loop ((i (fx- n 1)) (acc '()))
                                  (if (fx<? i 0)
                                      acc
                                      (loop (fx- i 1)
                                            (cons (let ((p (and g (assv i (cdr g))))) (if p (cdr p) 0)) acc)))))))
                     (m1 (masks 1)) (m2 (masks 2)) (m3 (masks 3))
                     (k10 (car m1)) (k20 (car m2)) (k21 (cadr m2))
                     (k30 (car m3)) (k31 (cadr m3)) (k32 (caddr m3))
                     (mask (procedure-arity-mask f))
                     ;; a member of one fixed count is wrapped by a lambda of that
                     ;; count, which has its mask already: no arity wrapper
                     ;; between the call and the test
                     (w (case mask
                          ((2) (lambda (a)
                                 (if (host-prim-fast? k10 a) (f a) (host-prim-slow member f m1 (list a)))))
                          ((4) (lambda (a b)
                                 (if (and (host-prim-fast? k20 a) (host-prim-fast? k21 b))
                                     (f a b)
                                     (host-prim-slow member f m2 (list a b)))))
                          (else
                        (make-arity-wrapper-procedure
                          (case-lambda
                            ((a)
                             (if (host-prim-fast? k10 a) (f a) (host-prim-slow member f m1 (list a))))
                            ((a b)
                             (if (and (host-prim-fast? k20 a) (host-prim-fast? k21 b))
                                 (f a b)
                                 (host-prim-slow member f m2 (list a b))))
                            ((a b c)
                             (if (and (host-prim-fast? k30 a) (host-prim-fast? k31 b) (host-prim-fast? k32 c))
                                 (f a b c)
                                 (host-prim-slow member f m3 (list a b c))))
                            (args
                             (let ((n (length args)))
                               (if (assv n guards)
                                   (host-prim-slow member f (masks n) args)
                                   (apply f args)))))
                          mask #f)))))
                (hashtable-set! host-nil-prim-wrappers f (cons (cons rk w) known))
                w))))))

;; ---- what a static site may cache ------------------------------------------
;; A `Class/member` site caches what the name resolved to (host-static-site
;; below). That answer holds until the registry changes, and the registry changes
;; in exactly two ways: a member is written into a class's member table, or a
;; mutable cell is created that now shadows the table. Both bump this epoch, and
;; a site revalidates against it — so every write to a member table goes through
;; class-statics-write!, never a bare hashtable-set!.
;; A box moved by CAS, not a set!: two writers bumping at once must move it twice,
;; or a site that read the value between them would validate against a write it
;; never saw. The release orders the table write before the new value.
(define host-static-epoch-box (box 0))
(define (host-static-epoch) (unbox host-static-epoch-box))
(define (host-static-epoch-bump!)
  (memory-order-release)
  (let retry ()
    (let ((e (unbox host-static-epoch-box)))
      (unless (box-cas! host-static-epoch-box e (fx+ e 1)) (retry)))))

;; ---- writing the class tables ----------------------------------------------
;; class-statics-tbl and class-ctors-tbl are read with no lock on every class
;; reference that misses a site cache (lookup-class), and written whenever a
;; library registers a class, a lazy host shim loads, or a deftype is defined --
;; at run time, from any thread: two namespaces loading in parallel each define
;; types. A Chez hashtable written by two threads at once loses entries and can
;; corrupt itself, with the damage surfacing later inside the collector, so every
;; writer takes host-registry-mu.
;;
;; Readers stay lock-free, on the reasoning rt.ss gives for var-table: these are
;; STRONG general tables, whose insert is one store of a fully built bucket list
;; and whose resize builds a whole new bucket vector before publishing it, so a
;; reader racing ONE writer walks a consistent structure and can at worst miss
;; the entry being inserted, which is the read happening first. The tables only
;; ever gain entries, so no read misses an entry that was already there.
;;
;; Not copy-on-write: a write would copy the whole table, 17 us for a ctor and
;; 25 us for a class's statics at 2.5k classes measured, and a program that
;; defines types by the thousand after its first thread would pay for that
;; quadratically. The lock costs a write ~50 ns and a read nothing.

;; The merge itself: also the LIBRARY path (register-class-statics-owned!,
;; extend-class!), which adds members without making the class the runtime's.
;; members: list of (str . val/proc)
(define (class-statics-merge! name members)
  (class-statics-write! name members #t))
;; A deftype's or defrecord's own statics (create, getBasis), under its "ns.Name"
;; tag alone: neither another namespace's type of that simple name nor a host class
;; has them (lookup-class).
(define (user-type-statics-merge! tag members)
  (jolt-with-mutex host-registry-mu
    (let ((h (or (hashtable-ref class-statics-tbl tag #f)
                 (make-hashtable string-hash string=?))))
      (hashtable-set! class-statics-tbl tag h)
      (for-each (lambda (p) (hashtable-set! h (car p) (cdr p))) members)
      (host-static-epoch-bump!))))
;; Replace members as they are (class-model.ss promotes Long/TYPE from a name to
;; the class token): not a second registration, so not reported as one.
(define (class-statics-replace! name members)
  (class-statics-write! name members #f))
(define (class-statics-write! name members report?)
  (jolt-with-mutex host-registry-mu
    (let* ((short (short-class-name name))
           ;; is the simple name's entry this class's, or another one's of that name
           ;; (java.util.Date's, for java.sql.Date), which has a table of its own?
           (shared? (or (string=? name short) (string=? (short-class-owner! name) name)))
           (h (or (hashtable-ref class-statics-tbl name #f)
                  (and shared? (hashtable-ref class-statics-tbl short #f))
                  (make-hashtable string-hash string=?))))
      ;; Both the FQN and short name share the same member table — registration
      ;; under either name lands in the merged table, so re-registrations under
      ;; one name are visible through the other.
      (hashtable-set! class-statics-tbl name h)
      (when (and shared? (not (string=? name short)))
        (hashtable-set! class-statics-tbl short h))
      (for-each (lambda (p)
                  (let ((v (host-nil-prim-declared
                             short (car p)
                             (host-arity-declared host-static-arities short (car p) (cdr p) #f)))
                        (old (hashtable-ref h (car p) #f)))
                    (when (and old report?) (registry-collision! "static" name (car p) old v))
                    (hashtable-set! h (car p) v)))
                members)
      ;; a class name newly resolving, or a member added, is a change a site
      ;; cache must see: the bump (a release, then a CAS) comes after the writes
      (host-static-epoch-bump!))))

;; Name -> the ctor the HOST registered (io.ss, io-streams.ss, …), as opposed to a
;; library registering a class jolt does not model. Only the host's own boot-time calls
;; land here — the Clojure-visible hook goes through register-class-ctor-user!.
(define host-class-ctors-tbl (make-hashtable string-hash string=?))

(define (register-class-ctor! name proc)
  (jolt-with-mutex host-registry-mu
    (hashtable-set! host-class-ctors-tbl name proc)
    (class-ctor-set! name proc)))

;; The plain table write, for a ctor that is NOT the runtime coming to provide a
;; host class: every deftype and defrecord binds (Name. …) through this table
;; (protocols.ss), under its "ns.Name" tag. host-class-ctors-tbl, which is what
;; runtime-provides-class? and the constructor-override warning read, does not
;; have those.
;; Bumped by every write to class-ctors-tbl, so host-new's front cache below can
;; tell a ctor it resolved from one a redefinition replaced. The bump comes AFTER
;; the table write, and under the writers' lock: a reader stamps what
;; it found with the epoch it read before looking, so an epoch that moved first
;; would let it stamp the old ctor as current, and two unserialized bumps could
;; land as one.
(define class-ctor-epoch 0)
(define (class-ctor-set! name proc)
  (jolt-with-mutex host-registry-mu
    (short-class-owner! name)
    (hashtable-set! class-ctors-tbl name proc)
    (memory-order-release)
    (set! class-ctor-epoch (fx+ class-ctor-epoch 1))))

;; clojure.core/__register-class-ctor! lands here. Registering a class jolt does
;; not model is the intended use; REPLACING one it does is a process-wide
;; substitution that every other namespace silently inherits, and the symptoms
;; are remote from the cause — jolt-lang/http-client swaps its own tagged-table
;; shim in for java.io.ByteArrayInputStream, and any library loaded alongside it
;; then finds (.readAllBytes body) unresolvable and io/copy ~3600x slower, with
;; nothing pointing at the override. Report it under JOLT_DEBUG the way
;; register-class-statics! reports a colliding static, so the cause is one env
;; var away instead of a bisect.
(define (register-class-ctor-user! name proc)
  ;; A constructor is one value, so there is no additive half to let through the
  ;; way register-class-statics-user! does with members.
  (cond
    ((lib-pending-claimer name)
     => (lambda (pending)
          (provider-claim-hold! name pending '())
          (lib-defer-registration! pending (lambda () (register-class-ctor-user! name proc)))))
    ((lib-provider-owner-elsewhere name)
     => (lambda (owner) (provider-claim-drop! name owner '())))
    (else
     (provider-claim-note! name)
     (when (and (getenv "JOLT_DEBUG") (hashtable-ref host-class-ctors-tbl name #f))
       (fprintf (current-error-port)
                "warning: a library replaced the host constructor for ~a — every (~a. ...) in this process now builds its shim, including in namespaces that never asked for it\n"
                name name))
     (lib-note-provider-registration! name)
     (class-ctor-set! name proc))))

;; clojure.core/__register-class-statics! lands here — the statics counterpart of
;; register-class-ctor-user!, and under the same provider guard. The host's own
;; boot-time registrations go straight to register-class-statics! and are not
;; subject to it: nothing has declared anything yet when they run.
(define (register-class-statics-user! name members)
  (let ((pending (lib-pending-claimer name)))
    (if pending
        ;; The claimer has not spoken yet, so there is nothing to compare this
        ;; against — and letting it land would put an entry in the registry for a
        ;; class whose provider has not loaded, which is exactly what stops the
        ;; autoload from ever running (jolt#914). Hold it until the claim settles.
        (begin (provider-claim-hold! name pending (map car members))
               (lib-defer-registration!
                pending (lambda () (register-class-statics-user! name members))))
        (register-class-statics-owned! name members))))

;; The claim on `name` has settled (or there never was one): what the class's
;; provider registered is authority, everything else is additive or refused.
(define (register-class-statics-owned! name members)
  (let ((owner (lib-provider-owner-elsewhere name)))
    (if owner
        ;; A provider owns the members it registered, not the whole name. Adding a
        ;; member its shim does not answer is the additive case extend-class! exists
        ;; for and stays allowed; REPLACING one is the substitution that made
        ;; resolution depend on load order, and that is what is refused.
        (let* ((h (lookup-class class-statics-tbl name))
               (taken (if h (filter (lambda (m) (hashtable-contains? h (car m))) members) '()))
               (fresh (if h (filter (lambda (m) (not (hashtable-contains? h (car m)))) members) members)))
          (when (pair? taken) (provider-claim-drop! name owner (map car taken)))
          (when (pair? fresh) (class-statics-merge! name fresh)))
        (begin
          (provider-claim-note! name)
          (lib-note-provider-registration! name)
          (class-statics-merge! name members)))))

;; Bumped by every change to what a tag resolves to (register, alias, derive),
;; so a method site's cached resolution (jolt-host-site-call*, below) knows it
;; was filled under tables that have since moved.
(define host-methods-epoch 0)
(define (host-methods-changed!) (set! host-methods-epoch (fx+ host-methods-epoch 1)))
;; A write to a host registry a library can reach at run time (an enum declared
;; by a namespace load, which may be on another thread) is serialized with every
;; other: readers stay lock-free, and a Chez hashtable survives a reader racing
;; one writer, never two writers.
(define (host-registry-write! thunk) (jolt-with-mutex host-registry-mu (thunk)))
(define (register-host-methods! tag members)
  (jolt-with-mutex host-registry-mu (register-host-methods!/locked tag members)))
(define (register-host-methods!/locked tag members)
  (host-methods-changed!)
  (let ((h (or (hashtable-ref host-methods-tbl tag #f)
               (let ((h (make-hashtable string-hash string=?)))
                 (hashtable-set! host-methods-tbl tag h) h))))
    (let ((guard (hashtable-ref host-method-guards h #f)))
      (for-each (lambda (p)
                  (let ((f (host-arity-declared host-method-arities tag (car p) (cdr p) #t)))
                    (hashtable-set! h (car p)
                      (if guard (guarded-host-method! guard (car p) (cdr p) f) f))))
                members))))

;; A tag's guard is what its methods run under, as a stream's run under the stream's
;; lock (stream-lock.ss): (guard name f mask) answers the procedure the table holds for
;; the method f, which takes the numbers of arguments in mask, or #f for a method that
;; runs as it is. It is set before the tag's first method, so none misses it, a library's
;; included.
(define host-method-guards (make-eq-hashtable))   ; method table -> (guard . name -> the method itself)
(define (guard-host-methods! tag guard)
  (when (hashtable-ref host-methods-tbl tag #f)
    (error 'guard-host-methods! "the tag has methods already" tag))
  (register-host-methods! tag '())
  (hashtable-set! host-method-guards (hashtable-ref host-methods-tbl tag #f)
    (cons guard (make-hashtable string-hash string=?))))
(define (guarded-host-method! guard name f declared)
  (hashtable-set! (cdr guard) name declared)
  (or ((car guard) name f (procedure-arity-mask declared)) declared))
;; The method NAME of TAG without its guard, or #f: what a method that takes its place
;; and may hand a call on to it calls, being under the guard itself.
(define (host-method-behind tag name)
  (let* ((h (hashtable-ref host-methods-tbl tag #f))
         (guard (and h (hashtable-ref host-method-guards h #f))))
    (and h (hashtable-ref (if guard (cdr guard) h) name #f))))

;; ---- how two tags relate ----------------------------------------------------
;; A tag is a REPRESENTATION: the procedures in its table read the state vector
;; its constructor builds. The class a tag reports is a separate fact, kept in
;; ONE place (jhost-tag->fqn, class-hierarchy.ss) and answered from the class
;; graph — instance?, class, the protocol tags. The two relations below are
;; between representations, and the second is checked against the graph so a
;; layout claim cannot contradict the class claim.
;;
;; alias: a second tag over the SAME table object, for a shim that differs from
;; another only in the class it reports — clojure.lang.LineNumberingPushbackReader
;; over java.io.PushbackReader. Sharing rather than copying is the point: a later
;; register-host-methods! on either tag reaches both, where a copy would let the
;; two silently drift apart. The alias inherits the original's parent link too,
;; so an alias of a derived tag answers what the derived tag answers.
(define host-methods-parent (make-hashtable string-hash string=?))   ; tag -> parent tag
(define (host-tag-parent tag) (hashtable-ref host-methods-parent tag #f))
(define (alias-host-methods! tag from)
  (jolt-with-mutex host-registry-mu
    (let ((h (or (hashtable-ref host-methods-tbl from #f)
                 (error 'alias-host-methods! "no methods registered for tag" from))))
      (host-methods-changed!)
      (hashtable-set! host-methods-tbl tag h)
      (let ((p (host-tag-parent from)))
        (when p (hashtable-set! host-methods-parent tag p))))))

;; derive: a tag whose LAYOUT EXTENDS another's — the scheduled future carries the
;; j-future's five slots and five more — answers every member the parent tag
;; answers plus its own. Neither an alias (the members differ) nor a copy (a copy
;; freezes the parent's table as it stood when it was taken, the drift alias
;; avoids): the child keeps a table of its own and names its parent, and
;; host-method-ref walks the chain on a MISS only, so a hit on the tag's own table
;; costs what it always did.
;;
;; CHECKED AGAINST THE CLASS GRAPH, because a parent's procedures reading the
;; child's state is a claim about the layout, and the layout follows the class:
;; the child's class must be a strict descendant of the parent's in the modeled
;; hierarchy, so the graph — already the single answer to instance? — is also the
;; single answer to "may this tag inherit that one". Two tags of ONE class are
;; two layouts of it (future-task and j-future are both FutureTask), which is
;; exactly why the graph cannot drive inheritance by itself: it names classes, not
;; layouts, and would let the scheduled future reach the future-task table whose
;; procedures read a different vector. A tag with no class row cannot derive: the
;; check would have nothing to hold it to.
(define (derive-host-methods! tag from members)
  (unless (hashtable-ref host-methods-tbl from #f)
    (error 'derive-host-methods! "no methods registered for tag" from))
  (let ((child (jhost-fqn tag)) (parent (jhost-fqn from)))
    (unless (and child parent)
      (error 'derive-host-methods! "both tags must name a class (jhost-tag->fqn)" tag from))
    (unless (and (not (string=? child parent)) (jch-isa? child parent))
      (error 'derive-host-methods! "the child's class must extend the parent's" child parent))
    ;; and the chain must end: a cycle would make host-method-ref loop
    (let walk ((t from))
      (when t
        (when (string=? t tag) (error 'derive-host-methods! "derivation cycle" tag from))
        (walk (host-tag-parent t)))))
  (jolt-with-mutex host-registry-mu
    (host-methods-changed!)
    (hashtable-set! host-methods-parent tag from)
    (register-host-methods!/locked tag members)))

;; The two resolvers, and the only readers of the chain. host-method-ref: the
;; member NAME resolves to on TAG — its own table first, then each parent's — or
;; #f; every dispatch goes through it. host-method-entries: every (name . proc)
;; TAG answers, the child's first and a parent's member SHADOWED by the child's
;; left out, as getMethods lists an override once; reflection (natives-array.ss)
;; reads this rather than the tables.
(define (host-method-ref tag name)
  (let loop ((tag tag))
    (and tag
         (let ((h (hashtable-ref host-methods-tbl tag #f)))
           (or (and h (hashtable-ref h name #f))
               (loop (host-tag-parent tag)))))))
(define (host-method-entries tag)
  (let loop ((tag tag) (seen '()) (acc '()))
    (if (not tag)
        (reverse acc)
        (let ((h (hashtable-ref host-methods-tbl tag #f)))
          (if (not h)
              (loop (host-tag-parent tag) seen acc)
              (let-values (((names procs) (hashtable-entries h)))
                (let walk ((i 0) (seen seen) (acc acc))
                  (if (fx=? i (vector-length names))
                      (loop (host-tag-parent tag) seen acc)
                      (let ((n (vector-ref names i)))
                        (if (member n seen)
                            (walk (fx+ i 1) seen acc)
                            (walk (fx+ i 1) (cons n seen)
                                  (cons (cons n (vector-ref procs i)) acc))))))))))))

;; An overload that behaves differently from the method its name reaches has a row
;; of its own, NAME(parameters), which a call the compiler resolved to it takes
;; (records-interop.ss method-overload-entries). The one of the two that OBJ answers
;; such a call of ARGC arguments by: its own row for ENTRY, its class's default for
;; it when the shim has neither, or, when a proxy writes no NAME, that of the class
;; under it. A type defined in Clojure has one method of the name for every
;; overload, and so may a library's shim.
(define (host-overload-name obj entry name argc)
  (cond ((jhost? obj)
         (let ((tag (jhost-tag obj)))
           (cond ((host-method-ref tag entry) entry)
                 ((host-method-ref tag name) name)
                 ((and iface-default-hook (iface-default-hook obj entry argc)) entry)
                 (else name))))
        ((or (not (jreify? obj)) (reify-method-ref obj name)) name)
        ((jreify-delegate obj) => (lambda (d) (host-overload-name d entry name argc)))
        ((and abstract-class-method-hook (abstract-class-method-hook obj entry)) entry)
        (else name)))
(define (overload-row-name? name)
  (let loop ((i (fx- (string-length name) 1)))
    (and (fx>=? i 0) (or (char=? (string-ref name i) #\() (loop (fx- i 1))))))

;; ---- bean properties ---------------------------------------------------------
;; clojure.core/bean reads a value's JavaBean properties: each no-arg getX/isX
;; method, keyed by the decapitalized rest (getStackTrace -> :stackTrace), plus
;; :class. A jhost's members are data already (host-method-entries); a value
;; whose methods are a dispatch over the receiver (a throwable) declares its
;; getters by class name here instead, and every class on its ancestry
;; contributes, as a superclass's getters are the subclass's properties.
(define bean-getter-tbl (make-hashtable string-hash string=?))   ; fqn -> names
(define (register-bean-getters! fqn names)
  (host-registry-write!
   (lambda () (hashtable-set! bean-getter-tbl fqn
                              (append names (hashtable-ref bean-getter-tbl fqn '()))))))
;; java.beans.Introspector's rule: getX or isX, X starting uppercase; getClass is
;; the :class property, read separately.
(define (bean-getter-property name)
  (let ((n (string-length name)))
    (define (prop i)
      (and (fx<? i n) (char-upper-case? (string-ref name i))
           (let ((rest (substring name i n)))
             ;; Introspector.decapitalize: URL stays URL, Message becomes message
             (if (and (fx>? (string-length rest) 1) (char-upper-case? (string-ref rest 1)))
                 rest
                 (string-append (string (char-downcase (string-ref rest 0)))
                                (substring rest 1 (string-length rest)))))))
    (cond ((string=? name "getClass") #f)
          ((and (fx>? n 3) (string=? (substring name 0 3) "get")) (prop 3))
          ((and (fx>? n 2) (string=? (substring name 0 2) "is")) (prop 2))
          (else #f))))
;; {property-keyword -> no-arg fn reading it from X}. The fns are called only when
;; a property is read: bean is lazy on the JVM, and some getters change state
;; (getAndIncrement) or block.
(define (jolt-bean-getters x)
  (let ((acc (make-hashtable string-hash string=?)))
    (define (add! name thunk)
      (let ((p (bean-getter-property name)))
        (when (and p (not (hashtable-ref acc p #f))) (hashtable-set! acc p thunk))))
    (when (jhost? x)
      (for-each (lambda (e)
                  (let ((f (cdr e)))
                    ;; a getter takes the receiver alone
                    (when (and (procedure? f) (logbit? 1 (procedure-arity-mask f)))
                      (add! (car e) (lambda () (f x))))))
                (host-method-entries (jhost-tag x))))
    (let ((c (jolt-class x)))
      (when (jclass? c)
        (for-each (lambda (cn)
                    ;; registered by full name or simple name
                    (for-each (lambda (m)
                                (add! m (lambda () (record-method-dispatch x m jolt-nil))))
                              (append (hashtable-ref bean-getter-tbl cn '())
                                      (let ((sn (jch-last-segment cn)))
                                        (if (string=? sn cn) '()
                                            (hashtable-ref bean-getter-tbl sn '()))))))
                  (cons (jclass-name c) (jch-closure (jclass-name c))))))
    (hashtable-set! acc "class" (lambda () (jolt-class x)))
    (let-values (((ks vs) (hashtable-entries acc)))
      (let loop ((i 0) (m (jolt-hash-map)))
        (if (fx=? i (vector-length ks)) m
            (loop (fx+ i 1) (jolt-assoc m (keyword #f (vector-ref ks i)) (vector-ref vs i))))))))
(def-var! "jolt.host" "bean-getters" jolt-bean-getters)

;; ---- the concrete methods of an abstract host class -------------------------
;; (proxy [java.io.InputStream] [] (read …)) extends the class on the JVM and
;; inherits every method it does not name — readAllBytes, skip, available,
;; close — each written against the abstract read() the proxy supplies and
;; reaching it by virtual dispatch. jolt generates no class: a proxy over a class
;; with no constructor is a bare reify, and a method it did not write was a
;; miss ("No matching field found: available"), so slurp, io/copy and a
;; PushbackInputStream over such a proxy all failed. These tables ARE that
;; inheritance. A reify's method miss (records-dispatch.ss) asks here; the
;; classes the reify declares and their modeled ancestry are walked in order, and
;; the method found runs against the reify itself, so its own calls back into
;; read() reach the override as the JVM's would. A method the class leaves
;; abstract is in its table too, raising what the proxy macro's stub raises for a
;; method the body omits: UnsupportedOperationException naming the method.
;; Keyed by the class's qualified name; io-streams.ss registers the java.io four.
;; A proxy of a class jolt can build inherits from the instance under it, which knows
;; its own way to do what the abstract class above it does too.
(define abstract-methods-tbl (make-hashtable string-hash string=?))   ; FQN -> (method-ht)
(define (register-abstract-methods! class members)
  (jolt-with-mutex host-registry-mu
    (let ((h (or (hashtable-ref abstract-methods-tbl class #f)
                 (let ((h (make-hashtable string-hash string=?)))
                   (hashtable-set! abstract-methods-tbl class h) h))))
      (for-each (lambda (p) (hashtable-set! h (car p) (cdr p))) members))))
(define (abstract-class-method obj method-name)
  (let loop ((tags (if (jreify-delegate obj) '() (jreify-host-tags obj))))
    (cond ((null? tags) #f)
          ((hashtable-ref abstract-methods-tbl (car tags) #f)
           => (lambda (h) (or (hashtable-ref h method-name #f) (loop (cdr tags)))))
          (else (loop (cdr tags))))))
(set-abstract-class-method-hook! abstract-class-method)
;; clojure.lang.AFn, and so every collection class that extends it: each is a call
(register-abstract-methods! "clojure.lang.AFn"
  (list (cons "applyTo" (lambda (self args) (apply jolt-invoke self (seq->list (jolt-seq args)))))
        (cons "call" (lambda (self) (jolt-invoke self)))
        (cons "run" (lambda (self) (jolt-invoke self) jolt-nil))))

;; ---- how a host value travels in a state image -------------------------------
;; A host value whose state is a Chez structure an image cannot write as it is —
;; a hashtable keyed through jolt's hash, a chain of nodes, a port — registers a
;; CODEC: (register-image-codec! kind tags dump make fill!). DUMP answers a
;; vector #(header items) of plain data the image writes like any other value
;; (nested values travel by their own rules, enum constants and keywords by
;; name); MAKE builds an empty value from the restored header and FILL! puts the
;; restored items in, after the value exists, so a collection that holds itself
;; restores as one. KIND names the codec in the image. TAGS are the jhost tags
;; it answers for; register-image-codec-pred! takes a predicate instead, for a
;; value that is no jhost.
;;
;; A value that cannot travel at all — a thread, an open stream, an executor —
;; is REFUSED with (register-image-refusal! tags reason): the image names the
;; class and the reason instead of descending into state it cannot carry.
;; state-image.ss reads both registries; test/chez/image-coverage-test.ss
;; (make imagecoverage) holds every java.util collection shim to one or the other.
(define image-codec-by-tag (make-hashtable string-hash string=?))
(define image-codec-by-kind (make-hashtable string-hash string=?))
(define image-codec-preds '())
(define image-refusal-by-tag (make-hashtable string-hash string=?))
(define (make-image-codec kind dump make fill!) (vector kind dump make fill!))
(define (image-codec-kind c) (vector-ref c 0))
(define (image-codec-dump c) (vector-ref c 1))
(define (image-codec-make c) (vector-ref c 2))
(define (image-codec-fill! c) (vector-ref c 3))
;; A shim registers these as it loads, and a lazy one loads on first reference
;; from any thread, so the writes take the registry lock like the others.
(define (register-image-codec! kind tags dump make fill!)
  (let ((c (make-image-codec kind dump make fill!)))
    (jolt-with-mutex host-registry-mu
      (hashtable-set! image-codec-by-kind kind c)
      (for-each (lambda (t) (hashtable-set! image-codec-by-tag t c)) tags))))
(define (register-image-codec-pred! kind pred dump make fill!)
  (let ((c (make-image-codec kind dump make fill!)))
    (jolt-with-mutex host-registry-mu
      (hashtable-set! image-codec-by-kind kind c)
      (set! image-codec-preds (cons (cons pred c) image-codec-preds)))))
(define (register-image-refusal! tags reason)
  (jolt-with-mutex host-registry-mu
    (for-each (lambda (t) (hashtable-set! image-refusal-by-tag t reason)) tags)))
(define (image-codec-for x)
  (if (jhost? x)
      (hashtable-ref image-codec-by-tag (jhost-tag x) #f)
      (let loop ((ps image-codec-preds))
        (cond ((null? ps) #f)
              (((caar ps) x) (cdar ps))
              (else (loop (cdr ps)))))))
;; A reify or proxy instance is refused too, unless a var roots it (then it
;; travels as the var's name, state-image.ss image-external?): its methods are
;; closures in a table keyed for this process's dispatch, which the walk would
;; otherwise report as an anonymous #<hashtable> with no class named.
(define image-reify-refusal
  "a reify or proxy's methods are code this process compiled; store it in a var, or write the data to rebuild it")
(define (image-refusal-for x)
  (cond ((jhost? x) (hashtable-ref image-refusal-by-tag (jhost-tag x) #f))
        ((and (jreify? x) (not (proc-name-of x))) image-reify-refusal)
        (else #f)))
;; A layout an older image may hold that this process cannot take: CHECK sees
;; the value as read, before anything is rebuilt from it, and answers why it
;; cannot be read (the image read then fails naming it) or #f. One that can be
;; brought up to date is given its present state there.
(define image-read-check-by-tag (make-hashtable string-hash string=?))
(define (register-image-read-check! tags check)
  (jolt-with-mutex host-registry-mu
    (for-each (lambda (t) (hashtable-set! image-read-check-by-tag t check)) tags)))
(define (image-read-refusal x)
  (and (jhost? x)
       (begin
         ;; a value of a lazy host shim's class: its file (and so its read check)
         ;; loads before the value is looked at (lazy-shims.ss)
         (lazy-shims-tag! (jhost-tag x))
         (let ((c (hashtable-ref image-read-check-by-tag (jhost-tag x) #f)))
           (and c (c x))))))

;; ---- host object ------------------------------------------------------------
(define-record-type jhost (fields tag (mutable state)) (nongenerative chez-jhost-v1))
;; jhost? as a procedure, for values.ss's equality fast path, which loads before
;; this file and may not name a record op defined after it.
(define (jolt-host-object? x) (jhost? x))

;; A question a host object's tag alone answers ("is this an ArrayList?", "which
;; kind of linked map is it?"), remembered by the tag OBJECT. The arm walks behind
;; count, get, contains?, seq, hash and = ask a run of these of every host object
;; that reaches them, and each used to compare strings: a HashMap's count paid a
;; string=? per arm registered ahead of its own, so every family added to the
;; front of a walk (ArrayDeque, the fail-fast and concurrent collections) made the
;; common ones slower. A tag is the literal its constructor passes, so the tags
;; seen are few and the same object recurs: the last tag answered truthy and the
;; last two answered #f each cost one eq?.
;;
;; Only for a TEST of the tag string alone, against constants: the answer is cached
;; for the life of the process, so a test reading a table that grows (a registry)
;; must not use this. Each slot is one (tag . answer) pair published by a single
;; reference write, so a racing reader sees an old pair or the new one, never half
;; (jutil-tag-entry's cache in jutil-colls.ss does the same).
(define (jhost-tag-memo test)
  (let ((hit '(#f . #f)) (miss1 '(#f . #f)) (miss2 '(#f . #f)))
    (lambda (x)
      (and (jhost? x)
           (let ((t (jhost-tag x)))
             (let ((h hit))
               (cond ((eq? (car h) t) (cdr h))
                     ((eq? (car miss1) t) #f)
                     ((eq? (car miss2) t) #f)
                     (else
                      (let ((a (test t)))
                        (if a
                            (set! hit (cons t a))
                            (begin (set! miss2 miss1) (set! miss1 (cons t #f))))
                        a)))))))))
;; (define-jhost-tag-pred (name t) body ...): NAME answers body's value for a host
;; object whose tag is T, #f for anything else.
(define-syntax define-jhost-tag-pred
  (syntax-rules ()
    ((_ (name t) body ...) (define name (jhost-tag-memo (lambda (t) body ...))))))

;; The print arm walks (print-arms-for, rt.ss), narrowed per TYPE. A java.io.File
;; is claimed by no pr or pr-str arm, so pr-str of one asked all ~90 predicates
;; of the three registries before reaching the #object fallback, and every host
;; family registered since 0.8.23 added to that. The arms that can claim a type
;; are found once, by asking each predicate of one value of it, and the walk
;; then visits only those.
;;
;; That is sound for the values whose type decides every runtime arm's answer: a
;; host object (its tag) and a plain Chez record (its descriptor). The runtime's
;; arm predicates are record-type tests and tag tests against constants, or read
;; a tag table whose registration calls print-arms-invalidate!
;; (register-jutil-coll!). A deftype or defrecord instance and a reify are not
;; keyed: one descriptor serves many types there, and the arms read per-type and
;; per-instance state (an enum constant, a reify's toString, a proxy's delegate),
;; so they walk in full as before. A LIBRARY arm (__register-str!, __register-pr!)
;; is code this file cannot vouch for, so it is kept in every narrowed walk and
;; asked live, in its place, as is any runtime arm that looks at more than the
;; type (print-arm-live!). test/chez/host-registry-test.ss asks every arm about
;; values that differ only in what they hold, and fails for one that should be.
;;
;; A narrowed walk is cached against the registry list it came from and the
;; invalidation epoch: registering an arm conses a new list, so a cached walk
;; from before it is never used after it.
(define print-arm-live-preds '())
(define (print-arm-live! pred) (set! print-arm-live-preds (cons pred print-arm-live-preds)))
(define (print-arm-key x)
  (cond ((jhost? x) (jhost-tag x))
        ((and (record? x) (not (jrec? x)) (not (jreify? x))) (record-rtd x))
        (else #f)))
;; key -> #(entry entry entry), one per registry; an entry is
;; (arms epoch . narrowed). Reads are lock-free (a Chez hashtable survives a
;; reader racing a writer; writer-vs-writer is what corrupts one), inserts take
;; the mutex, and an entry is replaced by one reference write. The key asked
;; last is kept as one (key . slots) pair, so a run of one type skips the table.
(define print-arms-tbl (make-weak-eq-hashtable))
(define print-arms-mutex (make-mutex))
(define print-arms-last (cons #f #f))
(define (print-arms-slots k)
  (let ((l print-arms-last))
    (if (eq? (car l) k)
        (cdr l)
        (let ((v (or (hashtable-ref print-arms-tbl k #f)
                     (jolt-with-mutex print-arms-mutex
                       (or (hashtable-ref print-arms-tbl k #f)
                           (let ((v (make-vector 3 #f)))
                             (hashtable-set! print-arms-tbl k v)
                             v))))))
          (set! print-arms-last (cons k v))
          v))))
(set-print-arms-for!
  (lambda (which arms x)
    ;; Reify instances from one site share their method names and interfaces.
    ;; A proxy builds a private slot table, since its delegate can affect str.
    ;; Cache the matching str arms on that table, then render the live receiver.
    (let ((k (if (and (fx=? which 2) (jreify? x))
                 (car (jreify-methods x))
                 (print-arm-key x))))
      (if (not k)
          arms
          (let* ((slots (print-arms-slots k))
                 (e (vector-ref slots which))
                 (ep print-arms-epoch))
            (if (and e (eq? (car e) arms) (fx=? (cadr e) ep))
                (cddr e)
                (let ((n (filter (lambda (arm)
                                   (or (memq (car arm) print-arm-live-preds)
                                       ;; one that raises is left to raise in the walk
                                       (guard (c (#t #t)) ((car arm) x))))
                                 arms)))
                  (vector-set! slots which (cons arms (cons ep n)))
                  n)))))))

;; The class arm walk (jolt-class-name, host-class.ss), narrowed the same way and
;; for the same reason: a fresh java.io.File's (class x) asked ~55 predicates, and
;; every #object print asks it. Keyed as the print walks are (print-arm-key: a
;; host object's tag, a plain record's descriptor) except for host tables, cached
;; against the arm list it came from, so a new arm retires it.
(define class-arms-tbl (make-weak-eq-hashtable))
(define class-arms-mutex (make-mutex))
(define class-arms-last (cons #f #f))
(set-class-arms-for!
  (lambda (arms x)
    ;; not a host table: one descriptor serves sorted maps and sets and
    ;; tagged tables alike, and the arms tell them apart by contents
    (let ((k (and (not (htable? x)) (print-arm-key x))))
     (if (not k)
        arms
        (let* (
               (l class-arms-last)
               (e (if (eq? (car l) k) (cdr l) (hashtable-ref class-arms-tbl k #f))))
          (if (and e (eq? (car e) arms))
              (begin (unless (eq? (car l) k) (set! class-arms-last (cons k e)))
                     (cdr e))
              (let* ((n (filter (lambda (arm)
                                  (or (memq (car arm) class-arm-live-preds)
                                      ;; one that raises is left to raise in the walk
                                      (guard (c (#t #t)) ((car arm) x))))
                                arms))
                     (e (cons arms n)))
                (jolt-with-mutex class-arms-mutex (hashtable-set! class-arms-tbl k e))
                (set! class-arms-last (cons k e))
                n)))))))

;; The seq and count walks (seq.ss, collections.ss) stop at the first arm that claims a
;; value, and for a host object that one is kept for its tag. (host-arm-finder ARMS)
;; answers a procedure from a host object to the handler of its arm, or to #f where it has
;; none; ARMS is a thunk of the walk's arm list. What is kept holds for that list and for
;; the epoch of the print walks, as theirs does.
(define (host-arm-finder arms)
  (let ((found (make-weak-eq-hashtable)) (mu (make-mutex)) (last (cons #f #f)))
    (lambda (x)
      (let* ((as (arms)) (ep print-arms-epoch) (t (jhost-tag x)) (l last)
             (e (if (eq? (car l) t) (cdr l) (jolt-with-mutex mu (hashtable-ref found t #f)))))
        (if (and e (eq? (vector-ref e 0) as) (fx=? (vector-ref e 1) ep))
            (begin (unless (eq? (car l) t) (set! last (cons t e)))
                   (vector-ref e 2))
            (let* ((arm (find (lambda (arm) ((car arm) x)) as))
                   (e (vector as ep (and arm (cdr arm)))))
              (jolt-with-mutex mu (hashtable-set! found t e))
              (set! last (cons t e))
              (vector-ref e 2)))))))

;; Object's instance methods on a Class object that the class table does not
;; carry: (.equals String String), (.hashCode Long). A call on a class token
;; reaches here only after the class table missed, and is read as a static of
;; the named class first; when that class registers no static of the name taking
;; this many arguments, the Class object answers it, as the JVM's compiler does
;; for (.equals String String). The hash is the one hash answers, so
;; (= (hash Long) (.hashCode Long)).
(define class-object-methods
  (list (cons "equals" (lambda (self o) (jolt=2 self o)))
        (cons "hashCode" (lambda (self) (nm-hash self)))))
(define (class-object-method cls name nargs)
  (let ((m (assoc name class-object-methods)))
    (and m
         (host-arity-ok? (cdr m) nargs #t)
         (let* ((h (lookup-class class-statics-tbl cls))
                (v (and h (hashtable-ref h name #f))))
           (not (and (procedure? v) (host-arity-ok? v nargs #f))))
         (cdr m))))

;; record-method-dispatch (records.ss) gets a jhost arm: dispatch (.method obj a*)
;; through the tag's method table.
(define host-type-arm
  (lambda (obj method-name rest-args)
    (cond
      ((jhost? obj)
       (let* ((f (host-method-ref (jhost-tag obj) method-name))
              (args (method-rest-args->list rest-args)))
         (cond
           ;; A member whose arities do not include this one is not this member:
           ;; fall to dispatch-miss, so a library extension still gets its say and
           ;; the report is the JVM's "No matching method … taking N args" rather
           ;; than whatever the body faulted on reading an argument it wasn't given
           ;; ((.append sb "x" 1) used to surface Chez's "cadr: incorrect list
           ;; structure").
           (f (if (host-arity-ok? f (length args) #t)
                  (apply f obj args)
                  (dispatch-miss obj method-name args)))
           ;; (. Foo bar args) where Foo names a class is a STATIC call — that is
           ;; what the form means on the JVM. A dotted name resolves as a class at
           ;; analysis time, but an IMPORTED simple name evaluates to a class
           ;; token and arrives here as a method call on it, so anything Class
           ;; itself does not answer is a static of the class the token names.
           ;; Routing it through host-static-ref also picks up the on-demand class
           ;; autoload, which the slash form (Foo/bar) always had and this form did
           ;; not: (. LocalDate parse s) threw "No matching method parse for class"
           ;; unless some earlier slash-form call happened to have loaded the
           ;; provider. time-literals' data readers are written in exactly this
           ;; form, so #time/date could not read at all.
           ((string=? (jhost-tag obj) "class")
            ;; A leading dash is the explicit FIELD spelling — (. Token -MIN)
            ;; lands here when the token came through a local or a cold import,
            ;; and used to look up "-MIN" verbatim. And a field VALUE answers a
            ;; zero-argument access instead of being applied as a procedure —
            ;; the same rule jolt.host/static-member and host-static-call use.
            (let* ((mname (if (and (> (string-length method-name) 1)
                                   (char=? (string-ref method-name 0) #\-))
                              (substring method-name 1 (string-length method-name))
                              method-name))
                   (om (class-object-method (jclass-name obj) mname (length args)))
                   (v (if om om (host-static-ref (jclass-name obj) mname))))
              (cond (om (apply om obj args))
                    ((procedure? v) (apply v args))
                    ((null? args) v)
                    (else (throw-jvm (quote IllegalArgumentException)
                            (string-append (jclass-name obj) "/" mname
                                           " is a static field; it takes no arguments"))))))
           ;; the shared end of the chain, so a host object reports its real class
           ;; rather than its internal tag, and a (.-x obj) read that no registered
           ;; member claimed reads as a missing FIELD like it does everywhere else
           (else (dispatch-miss obj method-name args)))))
      ((number? obj) (apply number-method method-name obj (if (jolt-nil? rest-args) '() (seq->list rest-args))))
      (else 'pass))))
(register-method-arm! arm-priority-host-type host-type-arm)

;; the class-name memo holds its value weakly (host-class.ss)
(set-class-name-memo-cons! weak-cons)

;; Object.toString: the class name and the identity hash, for a shim whose JDK
;; class does not override it.
(define (host-object-tostring x)
  (string-append (jolt-class-label x) "@" (jolt-identity-hex x)))

;; AbstractCollection.toString over ELEMS: [a, b]
(define (host-elems-tostring self elems)
  (string-append "["
                 (let loop ((xs elems) (acc "") (first? #t))
                   (if (null? xs)
                       acc
                       (loop (cdr xs)
                             (string-append acc (if first? "" ", ")
                                            (cond ((eq? (car xs) self) "(this Collection)")
                                                  (else (java-string-of (car xs)))))
                             #f)))
                 "]"))

;; str of a host object is its toString, as on the JVM. A shim with a str arm of
;; its own answers first; registered here, ahead of every shim, this arm sits at
;; the END of the str registry and only sees a host object nothing else claimed.
;; The tag's toString is remembered for the last tag asked, as one #(tag epoch
;; proc|#f) replaced whole: the walk reaches here for every unclaimed host object,
;; usually many of one class in a row.
(define host-tostring-last (vector #f -1 #f))
(define (host-tostring-of x)
  (let ((c host-tostring-last) (t (jhost-tag x)))
    (if (and (eq? (vector-ref c 0) t) (fx=? (vector-ref c 1) host-methods-epoch))
        (vector-ref c 2)
        (let ((f (host-method-ref t "toString")))
          (set! host-tostring-last (vector t host-methods-epoch f))
          f))))
;; One with no toString of its own answers Object's, as on the JVM.
(register-str-render!
  jhost?
  (lambda (x) (let ((f (host-tostring-of x))) (if f (f x) (host-object-tostring x)))))
(set! jolt-host-list-get
  (lambda (d i)
    (let ((m (and (jhost? d) (host-method-ref (jhost-tag d) "get"))))
      (if (and m (host-arity-ok? m 1 #t))
          (m d i)
          (jolt-nth d i)))))

;; ---- a method call site on a host object ------------------------------------
;; An unhinted (.size q) on a jhost walked every arm ahead of host-type-arm, each
;; answering 'pass, then hashed the tag and the name in host-method-ref: ~120 ns
;; before .size read its slot, plus the argument vector the call site built. The
;; backend gives such a site a box (jolt-host-site-make) and calls
;; jolt-host-site-callN with the arguments in place.
;;
;; The box holds #(tag proc arms epoch), replaced whole. It is filled only when
;; host-type-arm is the arm that resolved the call — the walk below is
;; record-method-dispatch's, with that one arm's lookup done here so its answer
;; can be kept — and only for an arity the member takes. A hit needs the same
;; tag, the arm list it was filled under (register-method-arm! rebuilds the list,
;; so a new arm ahead is seen at once), the same host-methods-epoch, and no
;; library override at the head of the arms (jolt.host/extend-class! adds members
;; to that arm without rebuilding the list). Anything else takes the walk.
(define (jolt-host-site-make) (box #f))
(define-syntax host-site-hit
  (syntax-rules ()
    ((_ site obj)
     (let ((c (unbox site)))
       (and c (jhost? obj)
            (let ((t (jhost-tag obj)) (ct (vector-ref c 0)))
              (or (eq? t ct) (and (string? ct) (string=? t ct))))
            (eq? (vector-ref c 2) method-dispatch-arms)
            (fx=? (vector-ref c 3) host-methods-epoch)
            (vector-ref c 1))))))
(define (host-site-miss site obj name argl)
  (if (and (jhost? obj)
           (not (fx=? (caar method-dispatch-arms) arm-priority-user-override)))
      (let ((arms method-dispatch-arms) (epoch host-methods-epoch)
            (rest (apply jolt-vector argl)))
        (let loop ((as arms))
          (cond
            ((null? as) (record-method-dispatch-base obj name rest))
            ((eq? (cdar as) host-type-arm)
             (let ((f (host-method-ref (jhost-tag obj) name)))
               (if (and f (host-arity-ok? f (length argl) #t))
                   (begin (set-box! site (vector (jhost-tag obj) f arms epoch))
                          (apply f obj argl))
                   (let ((r (host-type-arm obj name rest)))
                     (if (eq? r 'pass) (loop (cdr as)) r)))))
            (else
             (let ((r ((cdar as) obj name rest)))
               (if (eq? r 'pass) (loop (cdr as)) r))))))
      (record-method-dispatch obj name (apply jolt-vector argl))))
(define record-method-resolver-arms #f) ; initialized by rt.ss after loading built-in arms
;; A deftype or defrecord receiver: (.m x) on one resolves, once the arms ahead
;; of the dot-form arm have passed, to the method its class has (dot-forms.ss
;; dotform-method-arm, jrec-dot-method), so the site keeps that one too: #(desc proc arms epoch),
;; hit on the same descriptor, the same arm list and the same type-interface
;; epoch (jrdesc-ifc-epoch, which an extension of the type or its protocols
;; bumps). It was the full by-name walk, with an argument vector, on every call
;; (~220 ns for a method the JVM calls through an interface). For hashCode and
;; hasheq the site keeps the int conversion with the call, as invoke-declared-method
;; does. The method in the type's registry is still the original procedure. A (.f x)
;; that no arm and no method answers reads field f, and the site keeps a reader of
;; its slot the same way.
(define-syntax jrec-site-hit
  (syntax-rules ()
    ((_ site obj)
     (let ((c (unbox site)))
       (and c
            (eq? (vector-ref c 0) (sa-record-slot obj 0))
            (eq? (vector-ref c 2) method-dispatch-arms)
            (fx=? (vector-ref c 3) (jrdesc-ifc-epoch))
            (vector-ref c 1))))))
(define (jrec-site-miss site obj name argl)
  (let ((arms method-dispatch-arms) (epoch (jrdesc-ifc-epoch))
        (hash? (declared-hash-method? name)))
    ;; A dashed name with no arguments is a field read, which dotform-method-arm
    ;; answers ahead of any declared method of that name. The emitter never
    ;; sends one here (interop.clj host-site-emit), but the site must not cache
    ;; a method for it if a caller ever does.
    (if (or (fx=? (caar arms) arm-priority-user-override)
            ;; Only the no-arg hash methods narrow. A later arm can answer
            ;; for one instance and pass on another of the same type.
            (and hash? (or (pair? argl) (not (eq? arms record-method-resolver-arms))))
            (and (null? argl) (fx>? (string-length name) 1) (char=? (string-ref name 0) #\-)))
        (record-method-dispatch obj name (apply jolt-vector argl))
        (let loop ((as arms))
          (cond
            ((null? as)
             (let ((k (and (null? argl)
                           (not (jrec-dot-method obj name 1))
                           (jrec-bare-field obj name))))
               (if k
                   (let* ((i (jrec-field-index obj k))
                          (f (lambda (o) (jrec-field-ref o i)))
                          (new (vector (jrec-desc obj) f arms epoch)))
                     (memory-order-release)
                     (set-box! site new)
                     (f obj))
                   (record-method-dispatch-base obj name (apply jolt-vector argl)))))
            ;; the walk reached the arm that answers a method of the type's class
            ;; (dot-forms.ss dotform-method-arm): keep that method
            ((and (eq? (cdar as) dotform-method-arm)
                  (jrec-dot-method obj name (fx+ 1 (length argl))))
             => (lambda (f)
                  (if (procedure? f)
                      (let* ((call (if hash?
                                       (lambda (x) (declared-hash-int (f x)))
                                       f))
                             (new (vector (jrec-desc obj) call arms epoch)))
                        (memory-order-release)
                        (set-box! site new)
                        (apply call obj argl))
                      (record-method-dispatch obj name (apply jolt-vector argl)))))
            (else
             (let ((r ((cdar as) obj name (apply jolt-vector argl))))
               (if (eq? r 'pass) (loop (cdr as)) r))))))))
;; A runtime record type whose methods an arm answers by name (a regex Pattern,
;; a Matcher) can register a resolver, (name nargs) -> a procedure taking the
;; receiver and the arguments, or #f; the site then keeps the procedure for the
;; receiver's record type, #(rtd proc arms 0), hit on the same type and arm list.
;; A resolver claims only names no earlier built-in arm answers. An arm
;; registered after boot may claim a call based on the receiver or arguments, so
;; only the arm list from the end of runtime boot permits a resolver. An arm
;; registration also invalidates any existing hit by replacing that list.
(define record-method-resolvers '())   ; ((rtd . resolver) ...)
(define (register-record-method-resolver! rtd resolver)
  (set! record-method-resolvers (cons (cons rtd resolver) record-method-resolvers)))
(define-syntax rec-site-hit
  (syntax-rules ()
    ((_ site obj)
     (let ((c (unbox site)))
       (and c
            (eq? (vector-ref c 0) (record-rtd obj))
            (eq? (vector-ref c 2) method-dispatch-arms)
            (vector-ref c 1))))))
(define (rec-site-miss site obj name argl)
  (let* ((arms method-dispatch-arms)
         (r (and (eq? arms record-method-resolver-arms)
                 (assq (record-rtd obj) record-method-resolvers)))
         (f (and r ((cdr r) name (length argl)))))
    (if (procedure? f)
        (begin (set-box! site (vector (record-rtd obj) f arms 0)) (apply f obj argl))
        (record-method-dispatch obj name (apply jolt-vector argl)))))
;; A number receiver: the site keeps the number-method-tbl procedure the walk
;; reached host-type-arm for, #(number proc arms 0), hit on any number and the
;; same arm list. No arm ahead of host-type-arm answers a Chez number (they test
;; for a string, a record or a jhost first), and a library override heads the
;; arm list, which the miss checks, as host-site-miss does. A name the table
;; lacks, or an arity it refuses, keeps the walk and its JVM-worded miss.
(define-syntax number-site-hit
  (syntax-rules ()
    ((_ site)
     (let ((c (unbox site)))
       (and c
            (eq? (vector-ref c 0) 'number)
            (eq? (vector-ref c 2) method-dispatch-arms)
            (vector-ref c 1))))))
(define (number-site-miss site obj name argl)
  (let* ((arms method-dispatch-arms)
         (f (and (not (fx=? (caar arms) arm-priority-user-override))
                 (hashtable-ref number-method-tbl name #f)))
         (m (and f (hashtable-ref number-method-arities name #f))))
    (if (and f (or (not m) (bitwise-bit-set? m (length argl))))
        (let loop ((as arms))
          (cond
            ((null? as) (record-method-dispatch-base obj name (apply jolt-vector argl)))
            ((eq? (cdar as) host-type-arm)
             (let ((p (lambda (x . args) (f x args))))
               (set-box! site (vector 'number p arms 0))
               (apply p obj argl)))
            (else
             (let ((r ((cdar as) obj name (apply jolt-vector argl))))
               (if (eq? r 'pass) (loop (cdr as)) r)))))
        ;; a name or arity the table does not answer: the uncached walk, in
        ;; tail position, so its miss reports from the caller's frame
        (record-method-dispatch obj name (apply jolt-vector argl)))))
;; Any other receiver goes to record-method-dispatch exactly as an uncached site
;; did, so a map's .get or a vector's .count pays a few type tests.
(define-syntax host-site-call
  (syntax-rules ()
    ((_ site obj name (a ...))
     (cond
       ((jhost? obj)
        (let ((f (host-site-hit site obj))) (if f (f obj a ...) (host-site-miss site obj name (list a ...)))))
       ((record? obj (record-type-descriptor jrec))
        (let ((f (jrec-site-hit site obj))) (if f (f obj a ...) (jrec-site-miss site obj name (list a ...)))))
       ((and (record? obj) (pair? record-method-resolvers))
        (let ((f (rec-site-hit site obj))) (if f (f obj a ...) (rec-site-miss site obj name (list a ...)))))
       ((number? obj)
        (let ((f (number-site-hit site))) (if f (f obj a ...) (number-site-miss site obj name (list a ...)))))
       (else (record-method-dispatch obj name (jolt-vector a ...)))))))
;; java.util.regex: the Matcher and Pattern methods the regex arm answers
;; (host-static-classes.ss), by the same procedures it calls.
(register-record-method-resolver! (record-type-descriptor matcher-t)
  (lambda (name n)
    (cond ((string=? name "group") (case n ((1) jolt-matcher-group-n) ((0) jolt-matcher-group) (else #f)))
          ((string=? name "matches") (and (fx=? n 0) jolt-matcher-matches))
          ((string=? name "lookingAt") (and (fx=? n 0) jolt-matcher-looking-at))
          ((string=? name "groupCount") (and (fx=? n 0) jolt-matcher-group-count))
          ((string=? name "find") (and (fx=? n 0) jolt-matcher-find))
          (else #f))))
(register-record-method-resolver! (record-type-descriptor regex-t)
  (lambda (name n)
    (cond ((string=? name "matcher") (and (fx=? n 1) jolt-re-matcher))
          ((string=? name "pattern") (and (fx=? n 0) regex-t-source))
          (else #f))))
;; Cache the fixed-arity collection operations used by JVM-style transform
;; loops. These are the same operations dot-coll-method and rd-iterator-method
;; call. A different receiver (including a custom iterator or collection) is
;; resolved separately by the site's record-type guard.
(register-record-method-resolver! (record-type-descriptor pmap)
  (lambda (name n)
    (cond ((string=? name "valAt") (and (or (fx=? n 1) (fx=? n 2)) jolt-get))
          ((string=? name "assoc") (and (fx=? n 2) jolt-assoc3))
          ((string=? name "iterator") (and (fx=? n 0) rd-collection-iterator))
          (else #f))))
(register-record-method-resolver! (record-type-descriptor pvec)
  (lambda (name n)
    (cond ((string=? name "count") (and (fx=? n 0) jolt-count))
          ((string=? name "nth") (and (or (fx=? n 1) (fx=? n 2)) jolt-nth))
          ((string=? name "iterator") (and (fx=? n 0) rd-collection-iterator))
          ((string=? name "cons") (and (fx=? n 1) jolt-conj2))
          (else #f))))
(let ((iter-resolver (lambda (name n)
                       (and (fx=? n 0) (string=? name "iterator") rd-collection-iterator))))
  (for-each (lambda (rtd) (register-record-method-resolver! rtd iter-resolver))
    (list (record-type-descriptor cseq)
          (record-type-descriptor cseqv)
          (record-type-descriptor cseqn)
          (record-type-descriptor jolt-lazyseq)
          (record-type-descriptor pset)
          (record-type-descriptor empty-list-t))))
(register-record-method-resolver! (record-type-descriptor jiterator)
  (lambda (name n)
    (and (fx=? n 0)
         (cond ((string=? name "hasNext") rd-iterator-has-next?)
               ((string=? name "next") rd-iterator-next)
               (else #f)))))
;; Keyword and Symbol compareTo, which comparators written for the JVM call
;; under a ^Comparable hint: the site keeps rd-own-kind-compare instead of
;; walking every arm to record-method-dispatch-base on each call. No arm ahead of
;; the base answers a keyword or a symbol. An interned keyword compared with
;; itself is 0 without comparing names.
(define (keyword-compare-to k o)
  (if (eq? k o) 0 (rd-own-kind-compare k o keyword-t? "clojure.lang.Keyword")))
(define (symbol-compare-to s o)
  (rd-own-kind-compare s o symbol-t? "clojure.lang.Symbol"))
(register-record-method-resolver! (record-type-descriptor keyword-t)
  (lambda (name n) (and (fx=? n 1) (string=? name "compareTo") keyword-compare-to)))
(register-record-method-resolver! (record-type-descriptor symbol-t)
  (lambda (name n) (and (fx=? n 1) (string=? name "compareTo") symbol-compare-to)))
(define (jolt-host-site-call0 site obj name) (host-site-call site obj name ()))
(define (jolt-host-site-call1 site obj name a) (host-site-call site obj name (a)))
(define (jolt-host-site-call2 site obj name a b) (host-site-call site obj name (a b)))
(define (jolt-host-site-call3 site obj name a b c) (host-site-call site obj name (a b c)))
;; A call resolved to the overload ENTRY of NAME (host-overload-name). The site
;; keeps the row it took under the receiver's tag, which decides between the two.
(define-syntax host-overload-site-call
  (syntax-rules ()
    ((_ site obj entry name (a ...))
     (let ((f (and (jhost? obj) (host-site-hit site obj))))
       (if f
           (f obj a ...)
           (host-site-call site obj (host-overload-name obj entry name (length '(a ...))) (a ...)))))))
(define (jolt-host-overload-site-call1 site obj entry name a) (host-overload-site-call site obj entry name (a)))
(define (jolt-host-overload-site-call2 site obj entry name a b) (host-overload-site-call site obj entry name (a b)))
(define (jolt-host-overload-site-call3 site obj entry name a b c) (host-overload-site-call site obj entry name (a b c)))
(define (jolt-host-overload-site-call4 site obj entry name a b c d) (host-overload-site-call site obj entry name (a b c d)))

;; java.lang.Number method surface (the boxed-number methods cljc code calls). The
;; integer projections wrap modulo their width (ring-codec relies on byteValue
;; overflow: (.byteValue 255) => -1); the float projections are identity flonums.
;;
;; The arity table is the same device jolt-string-method uses (natives-str.ss) and
;; is here for the same reason: these arms take `. args` and most never read it, so
;; (.intValue (int 5) 1) answered 5 where the JVM raises "No matching method
;; intValue found taking 1 args". A name absent from the table is unchecked.
;; The bits of the argument counts NS.
(define (number-arity-mask ns)
  (fold-left (lambda (m k) (bitwise-ior m (bitwise-arithmetic-shift-left 1 k))) 0 ns))
(define number-method-arities
  (let ((h (make-hashtable string-hash string=?)))
    (for-each (lambda (e) (hashtable-set! h (car e) (number-arity-mask (cdr e))))
      '(("byteValue" 0) ("shortValue" 0) ("intValue" 0) ("longValue" 0)
        ("doubleValue" 0) ("floatValue" 0) ("toString" 0 1) ("hashCode" 0)
        ("isNaN" 0) ("isInfinite" 0) ("equals" 1)
        ("compareTo" 1) ("numerator" 0) ("denominator" 0)))
    h))
(define (number-method method n . args)
  ;; Every arity is checked, a missing argument too: (.shiftLeft 1) faulted
  ;; reading the argument it was not given. A method site keeps the procedure
  ;; for a number receiver (number-site-miss), so this walk is the cold path.
  (if (let ((m (hashtable-ref number-method-arities method #f)))
        (and m (not (bitwise-bit-set? m (length args)))))
      (dispatch-miss n method args)
      (number-method-arms method n args)))

;; The number method surface as a table, name -> (lambda (n args) ...), so a
;; method call site can keep the procedure for a number receiver (number-site-
;; miss below) rather than walk a string=? chain per call: tools.reader reads
;; every integer through .bitLength and .longValue (#1713).
(define number-method-tbl (make-hashtable string-hash string=?))
(define-syntax define-number-methods
  (syntax-rules ()
    ((_ (n args) (name expr) ...)
     (begin (hashtable-set! number-method-tbl name (lambda (n args) expr)) ...))))
;; The Number projections as the JVM computes them. An integer truncates and
;; keeps the low bits of its width (BigInteger.intValue, the narrowing casts); a
;; double saturates at the width's range with NaN as 0, the JLS (int)/(long)
;; conversion, and Double.shortValue/byteValue narrow from that int. A Ratio is
;; both: Ratio.longValue keeps the low 64 bits of its truncation, but
;; Ratio.intValue is (int)doubleValue, so it saturates, and short/byte narrow
;; from that int. doubleValue is the nearest double and floatValue the nearest
;; float, a jfloat. A fixnum is in range for 64 bits, and tools.reader reads
;; every integer through .longValue (#1713), so it returns before any bignum.
(define (num-wrap e bits)
  (if (and (fixnum? e) (or (fx=? bits 64) (let ((h (fxsll 1 (fx- bits 1)))) (and (fx<? e h) (fx<=? (fx- h) e)))))
      e
      (let* ((m (bitwise-arithmetic-shift-left 1 bits))
             (b (modulo e m)))
        (if (>= b (bitwise-arithmetic-shift-right m 1)) (- b m) b))))
(define (num-flo-sat d bits)
  (let ((hi (- (bitwise-arithmetic-shift-left 1 (- bits 1)) 1)))
    (cond ((nan? d) 0)
          ((>= d (inexact hi)) hi)
          ((<= d (inexact (- -1 hi))) (- -1 hi))
          (else (exact (truncate d))))))
(define (num-flo n) (cond ((jfloat? n) (jfloat-fl n)) ((flonum? n) n) (else #f)))
(define (num-integral n bits)
  (cond ((fixnum? n)
         (if (or (fx=? bits 64) (fx<=? -2147483648 n 2147483647)) n (num-wrap n bits)))
        ((num-flo n) => (lambda (d) (num-flo-sat d bits)))
        ((and (fx=? bits 32) (num-ratio? n)) (num-flo-sat (inexact n) 32))
        (else (num-wrap (jnum->exact n) bits))))
(define (num-exact-integer? n) (and (number? n) (exact? n) (integer? n)))
(define (num-ratio? n) (and (number? n) (exact? n) (not (integer? n))))
(define-number-methods (n args)
    ("byteValue" (num-wrap (num-integral n 32) 8))
    ("shortValue" (num-wrap (num-integral n 32) 16))
    ("intValue" (num-integral n 32))
    ("longValue" (num-integral n 64))
    ("doubleValue" (or (num-flo n) (inexact (jolt-need-num n))))
    ("floatValue" (jolt-unchecked-float n))
    ;; Comparable.compareTo, shared with the Gambit host (records-interop.ss)
    ("compareTo" (jolt-num-compare-to n (car args)))
    ("numerator" (if (num-ratio? n) (numerator n) (dispatch-miss n "numerator" args)))
    ("denominator" (if (num-ratio? n) (denominator n) (dispatch-miss n "denominator" args)))
    ;; .toString(radix) — BigInteger/Integer render in a base, lowercase like the
    ;; JVM (rewrite-clj's integer node reconstructs 0xff / 0377 / 2r1001 this way).
    ;; It is BigInteger's overload, the one jolt's single integer type can take, so
    ;; it follows BigInteger: a radix outside 2..36 renders in base 10 rather than
    ;; raising, and a double has no such overload.
    ("toString"
     ;; Double.toString spells the non-finite values Infinity and NaN; the
     ;; ##Inf spelling is the reader's, which jolt-num->string renders for pr.
     ;; cl-format's ~f reads its digits off this.
     (cond ((and (null? args) (flonum? n) (not (finite? n))) (jolt-str-piece n))
           ((null? args) (jolt-num->string n))
           ((and (exact? n) (integer? n))
            (let ((radix (jnum->exact (car args))))
              (string-downcase
                (number->string n (if (and (fixnum? radix) (fx<=? 2 radix 36)) radix 10)))))
           (else (dispatch-miss n "toString" args))))
    ("hashCode" (jolt-java-number-hashcode n))
    ("equals" (java-number-equals? n (car args)))
    ;; Double/Float .isNaN / .isInfinite (a non-flonum is neither).
    ("isNaN" (and (flonum? n) (not (= n n))))
    ("isInfinite" (and (flonum? n) (infinite? n))))
(define (number-method-arms method n args)
  (let ((f (hashtable-ref number-method-tbl method #f)))
    (if f (f n args) (dispatch-miss n method args))))

;; Mutable static fields: "Class" -> (member -> 1-vector cell). A library that
;; writes a static field — clojure.spec.alpha's (set! (. clojure.lang.RT
;; checkSpecAsserts) flag) — lands here; the analyzer lowers the set! to a
;; set-static-field! call and a plain Class/member read consults the cell first.
;; A set! of a mutable static runs at RUN time from any thread. Both
;; check-then-creates go under one mutex: split, two threads setting different
;; members of the same class each build their own inner table and one member's
;; cell is dropped with it, so a later read of that member sees nil forever. The
;; cell itself is a mutable vector whose slot is written outside the lock, which
;; is a whole-value write and needs none — this only has to guarantee that both
;; writers reach the SAME cell.
(define mutable-statics-mu (make-mutex))
(define mutable-statics-tbl (make-hashtable string-hash string=?))
(define (mutable-static-cell class member create?)
  (if create?
      (jolt-with-mutex mutable-statics-mu
        (let ((h (or (hashtable-ref mutable-statics-tbl class #f)
                     (let ((nh (make-hashtable string-hash string=?)))
                       (hashtable-set! mutable-statics-tbl class nh) nh))))
          (or (hashtable-ref h member #f)
              (let ((c (vector jolt-nil)))
                (hashtable-set! h member c)
                ;; the cell shadows whatever the member table held for this name
                (host-static-epoch-bump!)
                c))))
      (let ((h (hashtable-ref mutable-statics-tbl class #f)))
        (and h (hashtable-ref h member #f)))))
;; What has no cell is no field to write: the read says so when there is none by that
;; name, and any other is a constant.
(define (host-static-set! class member val)
  (let ((cell (mutable-static-cell class member #f)))
    (unless cell
      (host-static-ref class member)
      (throw-jvm 'IllegalAccessError
                 (string-append "Update to static final field " class "." member
                                " attempted from a different class than the field's declaring class")))
    (vector-set! cell 0 val)
    val))
(def-var! "jolt.host" "set-static-field!" host-static-set!)
;; clojure.lang.RT.checkSpecAsserts — a JVM-internal flag clojure.spec.alpha reads
;; and writes; default false. Pre-seed the cell so a read before any write works.
(vector-set! (mutable-static-cell "clojure.lang.RT" "checkSpecAsserts" #t) 0 #f)

;; ---- autoload the java.time base on first use -------------------------------
;; ---- host-class providers (RFC 0014) ----------------------------------------
;; A JVM library reaches for MessageDigest/getInstance or java.sql.ResultSet
;; without requiring an install namespace first, because on the JVM the class is
;; simply there. Jolt has no such class, so something has to load the namespace
;; that installs it — on the FIRST reference, before anything of the provider has
;; loaded. That ordering is why a provider cannot just register itself as it
;; loads: nothing has loaded it yet.
;;
;; So the mapping class -> provider arrives as DATA, ahead of the load. A library
;; declares it in its own deps.edn and jolt.deps collects it through the walk it
;; already does for :jolt/native:
;;
;;     :jolt/provides {jolt.crypto ["java.security.MessageDigest" ...]}
;;
;; The runtime keeps no list of libraries. What it keeps below is jolt's OWN
;; stdlib — core declaring the classes core implements, which is a different
;; thing from core knowing what jolt-lang/db is. Everything else is registered
;; through register-class-provider! from the resolved dependency graph.
;;
;; Each entry is #(install-ns coordinate (class-name ...) done-latch); coordinate
;; is #f for jolt's own stdlib, which needs no dependency to be added.
(define (class-simple-name c)
  (let loop ((i (- (string-length c) 1)))
    (cond ((< i 0) c)
          ((char=? (string-ref c i) #\.) (substring c (+ i 1) (string-length c)))
          (else (loop (- i 1))))))
;; A class is claimed under BOTH spellings: a token arrives fully qualified
;; (java.time.LocalDate) or simple (LocalDate) — jolt has no import map, so both
;; reach here. Deriving the simple form is what removes the hand-sync failure the
;; old hardcoded table kept hitting: it listed both spellings by hand, and a name
;; present only as the qualified one failed for the IMPORTED SIMPLE form, which is
;; how libraries actually write it.
(define (class-spellings classes)
  (let loop ((cs classes) (acc '()))
    (if (null? cs)
        (reverse acc)
        (let* ((c (car cs)) (simple (class-simple-name c)))
          (loop (cdr cs)
                (if (string=? simple c) (cons c acc) (cons simple (cons c acc))))))))

;; Core's own stdlib. jolt.time.base is the base java.time VALUE types (RFC 0008)
;; that must resolve with no explicit require; jolt.socket is java.net over POSIX
;; sockets. Both ship with jolt, so neither names a coordinate: there is no
;; dependency for a caller to add, and the autoload always finds them.
;;
;; Everything that FORMATS or names a zone — DateTimeFormatter, ZoneId,
;; ZonedDateTime, Locale, ... — is the jolt-lang/time LIBRARY and is declared by
;; that library, not here.
(define core-class-providers
  (list
   (vector "jolt.time.enums" #f
           (class-spellings
            '("java.time.Month" "java.time.DayOfWeek"
              "java.time.temporal.ChronoUnit" "java.time.temporal.ChronoField"
              "java.time.temporal.ValueRange"))
           (box #f))
   (vector "jolt.time.local" #f
           (class-spellings
            '("java.time.LocalDate" "java.time.LocalTime"
              "java.time.LocalDateTime"))
           (box #f))
   (vector "jolt.time.amount" #f
           (class-spellings
            '("java.time.Duration" "java.time.Period"))
           (box #f))
   (vector "jolt.time.year" #f
           (class-spellings
            '("java.time.Year" "java.time.YearMonth" "java.time.MonthDay"))
           (box #f))
   (vector "jolt.time.instant" #f
           (class-spellings
            '("java.time.Instant"))
           (box #f))
   (vector "jolt.time.temporal" #f
           (class-spellings
            '("java.time.temporal.TemporalAdjusters"
              "java.time.temporal.IsoFields" "java.time.temporal.JulianFields"))
           (box #f))
   (vector "jolt.socket" #f
           (class-spellings
            '("java.net.InetAddress" "java.net.Inet4Address"
              "java.net.Inet6Address" "java.net.InterfaceAddress"
              "java.net.NetworkInterface" "java.net.Socket"
              "java.net.ServerSocket" "java.net.InetSocketAddress"
              "java.net.StandardSocketOptions" "java.net.UnixDomainSocketAddress"
              "java.nio.channels.SocketChannel" "java.nio.channels.ServerSocketChannel"
              "java.nio.channels.Channels"))
           (box #f))))
(define lib-class-providers core-class-providers)
;; Methods of runtime classes that answer a value of a class one of those installs:
;; toInstant of Date and FileTime, java.sql.Date.toLocalDate, TimeUnit.toChronoUnit,
;; ProcessHandle.Info's startInstant and totalCpuDuration. Calling one loads the
;; provider though the program names no class of it, so the build's scan goes by
;; the method's name (lib-member-install-nss), as for a library's member claim.
(define core-provider-methods
  '(("toInstant" . "jolt.time.instant") ("toLocalDate" . "jolt.time.local")
    ("toLocalTime" . "jolt.time.local") ("toLocalDateTime" . "jolt.time.local")
    ("toChronoUnit" . "jolt.time.enums")
    ("startInstant" . "jolt.time.instant") ("totalCpuDuration" . "jolt.time.amount")))

;; ---- claim index: which claims have not had their chance yet ----------------
;; One entry per SPELLING for the claims of providers that have not been
;; autoloaded yet; entries leave the moment their provider is attempted. Two
;; questions read it, and neither is on the hot path: which provider to autoload
;; when a class reference MISSES (lib-try-autoload!), and whether a registration
;; is about to squat on a class whose claimer has not spoken (lib-pending-claimer).
;; The flag keeps the second one — asked once per registration — a boolean test
;; when nothing is declared.
(define lib-pending-claims-tbl (make-hashtable string-hash string=?))
(define lib-any-pending-claims? #f)
;; The claims that HAVE had their chance, one entry per spelling, moved here
;; from the index when the autoload is claimed (lib-claim-settled!), so a context
;; that misses one of the classes while the load runs can find the load to wait
;; for (lib-await-provider-load!). Read and written only under lib-claims-mu: a
;; lock-free read of the index can land while a claim moves from one table to
;; the other and miss in both.
(define lib-settled-claims-tbl (make-hashtable string-hash string=?))
;; Autoload is one-shot per provider, and two threads reaching a claimed class at
;; once must not both load the install namespace. The latch flip, the index purge
;; and the held-registration list go under this mutex; the load itself does NOT,
;; because an install namespace requires others and a nested autoload would
;; deadlock on a non-recursive mutex.
(define lib-claims-mu (make-mutex))
;; Called under lib-claims-mu, except for the core providers below, which claim
;; at boot before any second thread exists.
(define (lib-claim-pending! p)
  (for-each (lambda (c) (hashtable-set! lib-pending-claims-tbl c p)) (vector-ref p 2))
  ;; a provider of members only (lib-member-claims-tbl) has no class to pend
  (when (pair? (vector-ref p 2)) (set! lib-any-pending-claims? #t)))
(define (lib-claim-settled! p)
  (for-each (lambda (c)
              (hashtable-delete! lib-pending-claims-tbl c)
              (hashtable-set! lib-settled-claims-tbl c p))
            (vector-ref p 2))
  (set! lib-any-pending-claims? (> (hashtable-size lib-pending-claims-tbl) 0)))
(for-each lib-claim-pending! core-class-providers)

;; Registrations HELD because the class's declared provider has not loaded yet.
;; Letting one land would put an entry in the registry for a class whose claimer
;; has not spoken — and a registry HIT is exactly what stops the autoload, which
;; is how resolution came to depend on compile order (jolt#914). They are replayed
;; the moment the claim settles, through the same guard as any other registration:
;; what the provider implements wins, what it left unanswered still lands. Keyed
;; by provider, because the provider is what settles.
(define lib-deferred-tbl (make-eq-hashtable))
(define (lib-defer-registration! p thunk)
  (jolt-with-mutex lib-claims-mu
    (hashtable-set! lib-deferred-tbl p (cons thunk (hashtable-ref lib-deferred-tbl p '())))))
;; Called for every settled claim, including one whose install namespace was off
;; the source roots or raised: a provider that cannot deliver must not swallow
;; somebody else's registration with it. Answers whether anything was held, which
;; is a change to what the registry says and so a reason for the caller to retry.
;;
;; One replay runs at a time, and the lock is held while the registrations run, not
;; only while the list is taken. A context that found the list already taken used
;; to answer at once and look again while the replay was still running, and miss:
;; eight futures reaching a class whose install namespace a plain require had
;; loaded before the autoload got one value and seven misses. It now waits for
;; that replay to finish. lib-claims-mu cannot be the lock, because a replayed
;; registration takes it (lib-pending-claimer). A registration loads nothing and
;; waits on no other context, so a replay cannot block on a context waiting
;; here.
(define lib-replay-mu (make-mutex))
(define (lib-replay-deferred! p)
  (jolt-with-mutex lib-replay-mu
    (let ((held (jolt-with-mutex lib-claims-mu
                  (let ((h (hashtable-ref lib-deferred-tbl p '())))
                    (hashtable-delete! lib-deferred-tbl p)
                    h))))
      (for-each (lambda (t) (t)) (reverse held))
      (pair? held))))

;; The provider whose install namespace is loading on THIS thread, or #f. A
;; provider registers its classes as its install namespace loads, and the
;; registration guard (lib-provider-owner-elsewhere) has to tell that registration
;; apart from another library squatting on the same class.
;;
;; Whoever LOADS an install namespace sets the mark (loader.ss load-namespace*,
;; through lib-with-install-ns-mark) — not the autoload alone. A provider whose
;; install namespace requires a SECOND provider's, which is how kmet reached
;; jolt.crypto, registers that second provider's classes under a plain require;
;; marking the whole load with the outer provider left the inner one's classes
;; owned by nobody, so a later registration for a member it answers was accepted
;; instead of dropped — jolt#914 one level down — and JOLT_DEBUG named the wrong
;; namespace (jolt#926).
;;
;; Work an install namespace starts on another thread or fiber does not have the
;; mark, since it is not the load: it waits for the load like any other context, and
;; the loader raises if the load is itself blocked on that work (loader.ss
;; ldr-wait-walk).
(define lib-loading-provider (sa-make-fresh-parameter #f))

(define (lib-provider-by-install-ns ns)
  (let loop ((ps lib-class-providers))
    (cond ((null? ps) #f)
          ((string=? ns (vector-ref (car ps) 0)) (car ps))
          (else (loop (cdr ps))))))

;; Run `thunk` marked with the provider `ns` installs, if it installs one. A
;; namespace that is NOT an install namespace leaves the mark alone rather than
;; clearing it: a provider whose install! calls a helper namespace of its own is
;; still that provider registering, and only another DECLARED provider is a
;; different registrant.
(define (lib-with-install-ns-mark ns thunk)
  (let ((p (lib-provider-by-install-ns ns)))
    (if p
        (let ((r (parameterize ((lib-loading-provider p))
                   (guard (c (#t (lib-note-provider-failed! p c) (raise c)))
                     (thunk)))))
          ;; Replay the registrations held against an autoloaded provider HERE,
          ;; while the loader still holds the load (loader.ss ldr-end-load! runs
          ;; after this returns), and outside the mark, so they pass the
          ;; registration guard as somebody else's (jolt#914). A context that
          ;; missed one of the provider's classes waits on this load
          ;; (lib-await-provider-load!), so it wakes with them in. Left to
          ;; lib-load-provider! after the load, a waiter that woke while the
          ;; claimer was still replaying found the held list already taken,
          ;; looked again and missed: six futures resolving java.time.Instant
          ;; through jolt-lang/time got one value and five "No dependency
          ;; provides java.time.Instant". A plain require before any autoload
          ;; leaves them held, since the claim has not settled.
          (when (eq? (jolt-with-mutex lib-claims-mu (unbox (vector-ref p 3))) 'ok)
            (lib-replay-deferred! p))
          r)
        (thunk))))

;; An install namespace that raised while an autoload of its provider was
;; claimed is the provider failing, whichever context ran it. Recorded here, by
;; the context running the load and before the loader drops its claim, so a
;; context that waited on that load and wakes from it already sees 'failed, and
;; does not run the namespace a second time (lib-run-install!). A plain require
;; of an install namespace nothing has autoloaded yet leaves the latch alone: the
;; autoload still gets its own chance.
(define (lib-note-provider-failed! p c)
  (jolt-with-mutex lib-claims-mu
    (when (eq? (unbox (vector-ref p 3)) 'ok)
      (hashtable-set! lib-provider-failures p c)
      (set-box! (vector-ref p 3) 'failed))))

;; Classes a declared provider actually registered as its install namespace
;; loaded. This is what the registration guard protects: a class whose provider
;; has spoken for it is that provider's, and a later registration from anywhere
;; else is dropped rather than allowed to win by being last (jolt#914). Filled at
;; REGISTRATION time, not from the declaration, so a class a provider declares and
;; never registers stays open — the declaration alone is not an implementation.
(define lib-provider-owned-tbl (make-hashtable string-hash string=?))
;; jolt.time.base and jolt.socket are the runtime's own BASE tier, and a base tier
;; exists to be extended: jolt-lang/time declares only the formatting classes
;; (DateTimeFormatter, ZoneId, ...) and adds a DateTimeFormatter arm to
;; java.time.LocalDate/from, a class the base declares. That is the arrangement
;; working, not a squat — the base ships the value types that must resolve with no
;; dependency, and the library completes them.
;;
;; So what jolt ships claims a NAME, not the implementation of every member under
;; it. RFC 0014's guard is about two DEPENDENCIES disagreeing over who implements a
;; class (jolt#914), and the base tier is not one of them. Without this the tick
;; suite lost five parse tests to "dropping a registration for LocalDate/from".
(define (lib-core-provider? p) (and (memq p core-class-providers) #t))

;; Every SPELLING of the class goes in, not just the one written: the statics
;; table keys the fully-qualified and the simple name to ONE member table
;; (register-class-statics!), so a registration under either spelling reaches the
;; same members and both have to be covered.
(define (lib-note-provider-registration! name)
  (let ((p (lib-loading-provider)))
    (when (and p (not (lib-core-provider? p)) (member name (vector-ref p 2)))
      (let ((short (short-class-name name)))
        ;; two providers' install namespaces can load on two threads at once
        (jolt-with-mutex lib-claims-mu
          (for-each (lambda (c)
                      (when (string=? (short-class-name c) short)
                        (hashtable-set! lib-provider-owned-tbl c p)))
                    (vector-ref p 2)))))))

;; Declared providers from the dependency graph, installed at startup by
;; jolt.deps. A claim on a class the runtime already IMPLEMENTS is dropped with
;; a warning, and the rest of the claim stands: a dependency does not get to
;; redefine what String means — the same posture is why extend-class! will not
;; replace a built-in — but a claim like that is a library from before the
;; runtime grew the class, not two dependencies disagreeing (RFC 0014's case,
;; jolt#914). It used to be refused outright, and when java.util.zip moved into
;; the runtime (jolt#916) every project pinned to an older jolt-lang/http-client
;; release stopped at resolution with nothing in its own deps.edn to change. The
;; runtime's class answers; the library's install namespace still autoloads for
;; whatever it alone provides, and its registrations for the overtaken class land
;; as any library's on a runtime class do (register-class-ctor-user!). The
;; warning names what to upgrade.
;;
;; "Implements" is the statics/ctor tables, not the class hierarchy. The
;; hierarchy knows names it does not implement — java.time.ZoneId is in it so
;; isa?/instance? answer correctly, while the implementation is jolt-lang/time's
;; to install. Checking the hierarchy rejected every provider for the classes it
;; exists to provide.
(define (register-class-provider! install-ns coordinate entries)
  (let* ((members (filter lib-member-claim? entries))
         (classes (filter (lambda (c) (not (lib-member-claim? c))) entries))
         (cs (class-spellings classes))
         ;; the live tables, and runtime-provides-spelling? for a class a host shim
         ;; registers when it loads (lazy-shims.ss), which may not have happened
         ;; yet: whether the claim stands must not depend on that
         (taken? (lambda (c) (or (hashtable-ref class-statics-tbl c #f)
                                 (hashtable-ref class-ctors-tbl c #f)
                                 (runtime-provides-spelling? c))))
         ;; the fully-qualified spellings the runtime provides, as declared
         (stale (filter (lambda (c) (taken? c)) classes))
         (kept (filter (lambda (c) (not (taken? c))) cs)))
    (when (and (pair? stale) (jolt-warnings?))
      (fprintf (current-error-port)
               "warning: ~a claims ~a, which this jolt provides; the runtime's ~a and the ~a dropped — upgrade ~a\n"
               install-ns
               (fold-left (lambda (a c) (if (string=? a "") c (string-append a ", " c))) "" stale)
               (if (null? (cdr stale)) "class answers" "classes answer")
               (if (null? (cdr stale)) "claim is" "claims are")
               (if coordinate (jolt-str-piece coordinate) "the library")))
    ;; add-deps declares providers at run time, while other threads may be
    ;; claiming and settling
    (when (or (pair? kept) (pair? members))
      (let ((p (vector install-ns coordinate kept (box #f))))
        (jolt-with-mutex lib-claims-mu
          (set! lib-class-providers (append lib-class-providers (list p)))
          (lib-claim-pending! p)
          (for-each (lambda (k)
                      (unless (hashtable-ref lib-member-claims-tbl k #f)
                        (hashtable-set! lib-member-claims-tbl k p)))
                    (member-claim-spellings members)))))))

;; Register exact fully-qualified class names for a lazy compiled unit's own
;; defrecord/deftype/defprotocol types (build.ss bld-emit-lazy-providers!).
;; Unlike register-class-provider!, does NOT expand bare simple names (so two
;; lazy namespaces with a same-named record never collide or shadow core types)
;; and never overwrites an existing claim.
(define (register-lazy-type-provider! install-ns fqns)
  (let* ((taken? (lambda (c) (or (hashtable-ref class-statics-tbl c #f)
                                 (hashtable-ref class-ctors-tbl c #f)
                                 (runtime-provides-spelling? c))))
         (kept (filter (lambda (c) (not (taken? c))) fqns)))
    (when (pair? kept)
      (jolt-with-mutex lib-claims-mu
        (let ((open (filter (lambda (c) (not (hashtable-ref lib-pending-claims-tbl c #f))) kept)))
          (when (pair? open)
            (let ((p (vector install-ns #f open (box #f))))
              (set! lib-class-providers (append lib-class-providers (list p)))
              (lib-claim-pending! p))))))))

;; ---- members a library adds to a runtime class -----------------------------
;; A :jolt/provides entry written Class#member, "java.util.TimeZone#getDisplayName",
;; claims one member, a method or a static, of a class the runtime already has.
;; A class claim cannot do that: register-class-provider! drops one on a runtime
;; class, so referring to the class never loads the library. core's TimeZone has
;; no display names, since they come from jolt-lang/time's zone data (jolt#2421).
;; A miss on a claimed member loads the provider and looks again once
;; (lib-member-autoload!). An older jolt reads the entry as a class that nothing
;; names, so declaring one is harmless there.
(define lib-member-claims-tbl (make-hashtable string-hash string=?))
(define (lib-member-claim? c)
  (let loop ((i 0))
    (and (< i (string-length c))
         (or (char=? (string-ref c i) #\#) (loop (+ i 1))))))
(define (member-claim-split c)
  (let loop ((i 0))
    (if (char=? (string-ref c i) #\#)
        (values (substring c 0 i) (substring c (+ i 1) (string-length c)))
        (loop (+ i 1)))))
;; both spellings of the class, as a class claim has
(define (member-claim-spellings members)
  (apply append
         (map (lambda (m)
                (let-values (((cls mem) (member-claim-split m)))
                  (map (lambda (c) (string-append c "#" mem)) (class-spellings (list cls)))))
              members)))
;; Core member claims: methods and statics that jolt.time.temporal and
;; jolt.time.instant add onto classes defined by sibling jolt.time.* namespaces.
;; Registering them here lets referencing Month/LocalDate/Instant stay
;; lightweight while transparently autoloading jolt.time.temporal (or instant)
;; on first call to a generic temporal method or static.
(let ((claim!
       (lambda (ns members)
         (let ((p (lib-provider-by-install-ns ns)))
           (when p
             (for-each (lambda (k)
                         (unless (hashtable-ref lib-member-claims-tbl k #f)
                           (hashtable-set! lib-member-claims-tbl k p)))
                       (member-claim-spellings members))))))
      (cross (lambda (classes methods)
               (apply append
                      (map (lambda (c)
                             (map (lambda (m) (string-append c "#" m)) methods))
                           classes)))))
  (claim! "jolt.time.temporal"
          (append
           (cross '("java.time.LocalDate" "java.time.LocalTime" "java.time.LocalDateTime"
                    "java.time.Year" "java.time.YearMonth" "java.time.Instant")
                  '("plus" "minus" "until" "with" "get" "getLong" "isSupported" "range" "adjustInto"))
           (cross '("java.time.MonthDay" "java.time.Month" "java.time.DayOfWeek")
                  '("get" "getLong" "isSupported" "range" "adjustInto"))
           '("java.time.Year#from" "java.time.YearMonth#from" "java.time.MonthDay#from"
             "java.time.Month#from" "java.time.DayOfWeek#from")
           (cross '("java.time.temporal.ChronoUnit")
                  '("between" "addTo" "isSupportedBy" "getDuration"))
           (cross '("java.time.temporal.ChronoField")
                  '("getFrom" "isSupportedBy" "rangeRefinedBy" "adjustInto"))
           (cross '("java.time.Duration")
                  '("between" "addTo" "subtractFrom" "getUnits" "get"))
           (cross '("java.time.Period")
                  '("addTo" "subtractFrom" "getUnits" "get"))))
  (claim! "jolt.time.instant"
          '("java.time.LocalDateTime#toInstant"
            "java.util.Date#from"
            "java.sql.Timestamp#from")))
(define (lib-member-provider tags member)
  (and (fx>? (hashtable-size lib-member-claims-tbl) 0)
       (jolt-with-mutex lib-claims-mu
         (let loop ((ts tags))
           (cond ((null? ts) #f)
                 ((hashtable-ref lib-member-claims-tbl (string-append (car ts) "#" member) #f)
                  => values)
                 (else (loop (cdr ts))))))))

;; Load the provider that claims MEMBER of a class among TAGS (most specific
;; first), so the caller can look once more. #f when nothing claims it, or when
;; it is the provider loading on this context: its own install namespace has not
;; registered the member yet, and a require would only answer 'recursive. A
;; provider another context already loaded, or is loading, is waited for.
;; A provider that raised while loading is reported as that, on every later miss
;; too, as a failed class provider is (unknown-class-message): an ordinary miss
;; message would send the caller looking at their own code.
;; Is a provider install namespace available either on the source roots or as a
;; lazy compiled unit baked into a built binary?
(define (lib-provider-loadable? ns)
  (or (find-ns-file ns) (ns-lazy-unit-known? ns)))
(set-lazy-ns-unit-load-wrapper! lib-with-install-ns-mark)

(define (lib-member-autoload! tags member)
  (let ((p (lib-member-provider tags member)))
    (and p
         (not (eq? p (lib-loading-provider)))
         (lib-provider-loadable? (vector-ref p 0))
         (begin
           ;; the claimer loads it; anyone else waits for that load, and may
           ;; wake to find it failed, so the latch is read after the wait
           (unless (lib-load-provider! p)
             (lib-run-install! p)
             (lib-replay-deferred! p))
           (let ((failure (jolt-with-mutex lib-claims-mu
                            (and (eq? (unbox (vector-ref p 3)) 'failed)
                                 (list (hashtable-ref lib-provider-failures p #f))))))
             (when failure
               (throw-jvm (quote IllegalArgumentException)
                 (provider-load-failed-message
                   (string-append (car tags) "." member)
                   (or (vector-ref p 1) "declared") (vector-ref p 0) (car failure)))))
           #t))))

;; The static-member miss (host-static-ref*). CLASS is as the code wrote it; a
;; simple name the namespace imported is the class its :import names, not
;; another package's class of that name.
(define (lib-static-autoload! class member)
  (and (fx>? (hashtable-size lib-member-claims-tbl) 0)
       (lib-member-autoload! (list (or (imported-class-fqn class) class)) member)))

;; For the build's provider scan (build.ss bld-ns-class-providers*): the install
;; namespaces whose member claims a reference could reach. "Class/member" is
;; exact. An instance call names only the method, so any claim on a member of
;; that name counts; pulling a provider in that the program doesn't need only
;; costs binary size, and leaving one out breaks the call.
(define (lib-member-install-nss class name)
  (define core
    (cond ((and (not class) (assoc name core-provider-methods)) => (lambda (p) (list (cdr p))))
          (else '())))
  (if (fx=? (hashtable-size lib-member-claims-tbl) 0)
      core
      (let-values (((ks vs) (jolt-with-mutex lib-claims-mu (hashtable-entries lib-member-claims-tbl))))
        (let loop ((i 0) (acc core))
          (if (fx=? i (vector-length ks))
              acc
              (let-values (((c m) (member-claim-split (vector-ref ks i))))
                (let ((p (vector-ref vs i))
                      (ns (vector-ref (vector-ref vs i) 0)))
                  (loop (fx+ i 1)
                        ;; Core member claims (e.g. LocalDate#get, Instant#plus)
                        ;; match only explicit static Class/member calls here;
                        ;; untyped .get/.plus calls must not pull jolt.time.temporal
                        ;; into date-free binaries (build.ss pulls temporal once
                        ;; any jolt.time.* core provider enters the closure).
                        (if (and (string=? m name)
                                 (or (and (not class) (not (lib-core-provider? p)))
                                     (and class
                                          (or (string=? c class)
                                              (string=? c (short-class-name class)))))
                                 (not (member ns acc)))
                            (cons ns acc)
                            acc)))))))))

;; The instance-method miss (records-dispatch.ss dispatch-miss): the key being
;; looked at again, or #f. A miss on the same key during that look is final, so
;; a provider that declares a method and never registers it ends in the ordinary
;; message instead of a loop.
(define lib-member-retrying (sa-make-fresh-parameter #f))
(define (lib-method-autoload-key obj method-name)
  (and (fx>? (hashtable-size lib-member-claims-tbl) 0)
       (let ((cn (jolt-class-name obj)))
         (and (string? cn)
              (let ((key (string-append cn "#" method-name)))
                (and (not (equal? key (lib-member-retrying)))
                     (lib-member-autoload! (jch-tags cn) method-name)
                     key))))))

;; The Clojure-facing seam. jolt.deps calls this once per declared provider after
;; it resolves the dependency graph, before any user code compiles — which is the
;; ordering the whole mechanism depends on: the table has to be complete before
;; the first class reference can miss.
(def-var! "jolt.host" "register-class-provider!"
  (lambda (install-ns coordinate classes)
    (register-class-provider! install-ns
                              (if (jolt-nil? coordinate) #f coordinate)
                              (seq->list classes))
    jolt-nil))

(define (lib-provider-for class)
  (let loop ((ps lib-class-providers))
    (cond ((null? ps) #f)
          ((member class (vector-ref (car ps) 2)) (car ps))
          (else (loop (cdr ps))))))
;; Does a dependency declare CLASS? Its provider loads on first use of the
;; class, not when code naming it compiles (host-contract.ss hc-class-provided?).
(define (lib-provider-declares? class) (and (lib-provider-for class) #t))
;; The latch holds #f (not attempted), 'ok, or 'failed — the install namespace was
;; on the source roots and raised while loading. 'failed is what separates a
;; dependency the caller forgot to declare from one that is declared and broken;
;; see unknown-class-message.
(define (lib-load-provider! p)
  ;; claim the load: whoever flips the latch from #f does it. Everyone else sees
  ;; a provider that has already had its chance, and a context that arrives
  ;; while the load is still running waits for it in lib-await-provider-load!.
  (and (jolt-with-mutex lib-claims-mu
         (and (not (unbox (vector-ref p 3)))
              (begin (set-box! (vector-ref p 3) 'ok)
                     (lib-claim-settled! p)
                     #t)))
       ;; The claim is settled from here whatever happens next, so registrations
       ;; held against it are replayed on every exit — including the install
       ;; namespace being off the roots, and the one that raises. A provider that
       ;; cannot deliver leaves the class to whoever else registered it, which is
       ;; what happened before the claim was honoured at all. A raise out of the
       ;; namespace itself has already marked the provider 'failed
       ;; (lib-with-install-ns-mark); one out of the wait for another context's
       ;; load of it (a require cycle, the load watchdog) says nothing about the
       ;; provider and leaves the latch alone.
       ;;
       ;; Either half is a reason for the caller to look again, so the answer is
       ;; their OR: a class can become resolvable through a replay alone.
       (let* ((loaded (and (lib-provider-loadable? (vector-ref p 0))
                           (begin (guard (c (#t (lib-replay-deferred! p) (raise c)))
                                    (lib-run-install! p))
                                  #t)))
              (replayed (lib-replay-deferred! p)))
         (or loaded replayed))))

;; Load P's install namespace for its autoload: the claimer, and every context
;; that waits for it, comes through here. The loader decides who runs it (one
;; context, the rest wait for it, loader.ss) and the mark comes from
;; load-namespace* itself (lib-with-install-ns-mark), which is the only way it
;; also covers an install namespace reached by a plain require. A waiter can be
;; the one that runs it: it may reach the loader before the claimer, which is
;; still between its latch flip and its own require. A context that gets the
;; loader's claim after the provider has failed does not run the namespace a
;; second time.
(define (lib-run-install! p)
  (load-namespace/when (vector-ref p 0)
                       (lambda () (not (eq? (unbox (vector-ref p 3)) 'failed)))))

;; A class that missed after its provider's autoload was claimed. The context
;; that claims the load is the only one lib-load-provider! answers #t, and the
;; claim index entry is gone from that moment, so to every other thread a class
;; whose provider was still loading used to look exactly like a class nobody
;; provides: eight futures touching java.time.Instant at once got one value and
;; seven "No dependency provides java.time.Instant". The JVM makes a thread that
;; reaches a class during its initialization wait for it, and this does the
;; same.
;;
;; The wait is the loader's (lib-run-install!): it blocks a thread or parks a
;; fiber until the context loading the namespace finishes, returns at once when
;; it already has, and raises on a require cycle between two loaders. Whether
;; the load is still running cannot decide whether to look again: a context can
;; miss while the provider is loading and only get here after it has finished,
;; and it must look again too. So this answers #t whenever the provider's claim
;; settled 'ok, and its callers look again once (host-static-ref, host-new): a
;; class the provider never registers misses on that retry and gets the ordinary
;; message. host-static-ref asks on a MEMBER miss too, since a class lands with
;; its first member and a context can find it before the rest are in.
;;
;; Except for the loading context itself, missing one of its provider's classes
;; before it has registered it: it gets #f, since its require would only answer
;; 'recursive, and replaying held registrations mid-load would let them in
;; before the provider's own (jolt#914). Work the load started -- a future, a
;; fiber, a thread its top level spawned -- waits like anyone, as a JVM thread
;; waits for a class another thread is initializing, and gets the class when
;; the load finishes. If the load is itself blocked on that work (a top-level
;; @(future ...) that reaches one of the provider's classes), the two would wait
;; for each other forever, as they do on the JVM; the loader follows the load
;; through what it is blocked on and the waiting work raises instead
;; (loader.ss ldr-wait-walk, locks.ss jolt-blocked-on).
;;
;; The latch belongs to the context that claimed the autoload: a waiter's raise,
;; a require cycle or a wait timeout, passes through and leaves it alone.
(define (lib-await-provider-load! class)
  (let ((p (jolt-with-mutex lib-claims-mu
             (let ((p (hashtable-ref lib-settled-claims-tbl class #f)))
               (and p (eq? (unbox (vector-ref p 3)) 'ok) p)))))
    (and p
         (not (eq? p (lib-loading-provider)))
         (begin
           ;; an install namespace off the source roots has no load to wait
           ;; for, but its claim settled all the same and the held
           ;; registrations are replayed
           (when (lib-provider-loadable? (vector-ref p 0))
             (lib-run-install! p))
           ;; registrations held against the claim, which the claimer may not
           ;; have replayed yet, or may be replaying now
           (lib-replay-deferred! p)
           #t))))

;; RFC 0014's resolution step: a class reference that MISSES the registry
;; autoloads the provider that declares the class, and retries.
;;
;; A miss is enough because a claimed class cannot be a HIT before its claimer has
;; loaded — register-class-provider! drops a claim on a class the runtime
;; already implements, and lib-pending-claimer holds any other library's
;; registration until the claim settles. That is what makes resolution a property
;; of the dependency graph rather than of compile order (jolt#914): the table hit
;; that used to serve an undeclared registration — jolt.crypto registers an
;; EC-only java.security.Signature while declaring only the symmetric classes —
;; never forms, so the claimer still autoloads and still wins.
;;
;; Keeping it on the miss path is also what keeps it off the hot one: every
;; static reference and every (Class. ...) would otherwise pay a lookup here, and
;; jolt.time.base / jolt.socket leave a claim pending in almost every program, so
;; there is no steady state in which that lookup goes away.
(define (lib-try-autoload! class)
  ;; a host shim that loads on first reference (lazy-shims.ss) answers first: the
  ;; runtime provides the class, so no library claim on it stands
  (or (lazy-shims-class! class)
      (and lib-any-pending-claims?
           (let ((p (hashtable-ref lib-pending-claims-tbl class #f)))
             ;; an install namespace reached by a plain require has not claimed
             ;; its autoload, and its own loading context must not claim it now:
             ;; the require would answer 'recursive, and the replay of held
             ;; registrations would run mid-load (jolt#914)
             (and p (not (eq? p (lib-loading-provider))) (lib-load-provider! p))))
      (lib-await-provider-load! class)))

;; The provider that DECLARES this class and has not had its chance yet — meaning
;; the registration about to happen is somebody else's, and must wait. #f when
;; nothing claims the class, when the claim has already settled, or when this IS
;; the claimer registering.
(define (lib-pending-claimer name)
  (and lib-any-pending-claims?
       (let ((p (hashtable-ref lib-pending-claims-tbl name #f)))
         (and p
              (not (eq? p (lib-loading-provider)))
              ;; An install namespace pulled in by a plain require rather than by
              ;; the autoload carries no lib-loading-provider mark, and its own
              ;; registrations must not be held against it.
              (not (ns-dedup-loaded? (vector-ref p 0)))
              p))))

;; ---- the registration guard -------------------------------------------------
;; A class a dependency DECLARES is that dependency's to implement, and RFC 0014
;; already refuses two libraries claiming one class (jolt.deps host-class-providers)
;; — so a claimed class has exactly one implementor and the only thing that can
;; take it away is an undeclared side-effect registration from someone else's
;; install!. That is what made resolution depend on compile order: whoever
;; registered last decided what java.security.Signature meant, and who registered
;; last depended on which namespace happened to compile first.
;;
;; So once the declared provider has registered a class member, a registration of
;; that member from anywhere else is dropped. Loudly: the library asked for
;; something it did not get, and the symptom otherwise shows up somewhere else
;; entirely. Members the provider does NOT answer still go through — a shim with a
;; gap in it is the case class-extensions.ss exists for, and a claim is authority
;; over what the provider implements, not a reservation on the name.
(define (lib-provider-owner-elsewhere name)
  (let ((p (hashtable-ref lib-provider-owned-tbl name #f)))
    (and p (not (eq? p (lib-loading-provider))) p)))

;; One warning per class, not per registration: an install namespace registers
;; the fully-qualified name, the simple name, and a constructor for the same
;; class, and four copies of one message reads like four problems.
(define lib-claim-warned-tbl (make-hashtable string-hash string=?))
(define (claim-warn-once? tag name)
  (let ((k (string-append tag "/" (short-class-name name))))
    ;; the test and the set are one step: registrations race across threads
    (jolt-with-mutex lib-claims-mu
      (and (not (hashtable-ref lib-claim-warned-tbl k #f))
           (begin (hashtable-set! lib-claim-warned-tbl k #t) #t)))))

(define (provider-claim-drop! name owner members)
  (when (and (jolt-warnings?) (claim-warn-once? "drop" name))
    (fprintf (current-error-port)
             "warning: dropping ~a — ~a declares that class (:jolt/provides, RFC 0014) and implements ~a; a library may only register the classes it declares\n"
             (if (null? members)
                 (string-append "a constructor registration for " name)
                 (string-append "a registration for "
                                (fold-left (lambda (a m)
                                             (let ((one (string-append name "/" m)))
                                               (if (string=? a "") one (string-append a ", " one))))
                                           "" members)))
             (or (vector-ref owner 1) (vector-ref owner 0))
             (cond ((null? members) "it")
                   ((null? (cdr members)) "that member")
                   (else "those members")))))

;; The same registration BEFORE the claimer has loaded costs nobody the class:
;; it is held, the claimer autoloads on the first reference and registers, and
;; whatever the claimer left unanswered lands after it. So this is a note, not the
;; refusal provider-claim-drop! reports — but it is still a library registering a
;; class it did not declare, which is the thing to fix at the source, so say so
;; under JOLT_DEBUG the way the other registry diagnostics do.
(define (provider-claim-hold! name pending members)
  (when (and (getenv "JOLT_DEBUG") (claim-warn-once? "hold" name))
    (fprintf (current-error-port)
             "warning: holding ~a — ~a declares that class (:jolt/provides, RFC 0014) and has not loaded yet; it loads on the first reference to ~a, and what it does not implement is registered after it\n"
             (if (null? members)
                 (string-append "a constructor registration for " name)
                 (string-append "a registration for "
                                (fold-left (lambda (a m)
                                             (let ((one (string-append name "/" m)))
                                               (if (string=? a "") one (string-append a ", " one))))
                                           "" members)))
             (vector-ref pending 0) name)))

;; The contract from the other side: an install namespace registering a class it
;; does not declare. Nothing autoloads a provider for a class it never claimed, so
;; whether that class resolves at all depends on what else happens to pull the
;; namespace in first — which is how a reference to java.security.KeyPairGenerator
;; reported "No dependency provides" in one namespace and answered an EC-only shim
;; in the next (jolt#914).
(define (provider-claim-note! name)
  (when (getenv "JOLT_DEBUG")
    (let ((self (lib-loading-provider)))
      (when (and self (not (member name (vector-ref self 2)))
                 ;; ...but not for a class the RUNTIME implements. There the
                 ;; declaration the note asks for is refused ("which the runtime
                 ;; already provides"), so the advice cannot be taken: registering
                 ;; the members at install IS the route, and it is the additive
                 ;; case class-extensions.ss exists for. Nothing autoloads for a
                 ;; class that is already there either, so there is no order
                 ;; dependence left to warn about (jolt#926).
                 (not (runtime-provides-class? name))
                 (claim-warn-once? "note" name))
        (fprintf (current-error-port)
                 "warning: ~a registers ~a without declaring it in :jolt/provides (RFC 0014); nothing autoloads ~a for a class it does not declare, so whether ~a resolves depends on what else pulls that namespace in\n"
                 (vector-ref self 0) name (vector-ref self 0) name)))))

;; A provider that is on the source roots but raised while loading leaves the
;; class unregistered exactly like an undeclared dependency does — but the fix is
;; the opposite one. Telling someone to add a dependency their deps.edn already
;; declares sends them the wrong way, so say which case it is.
;;
;; The load error itself travels with the message. The latch is one-shot, so this
;; message is what every LATER miss reports, and the first miss's error is often
;; caught on the way: tick reaches jolt.time through a require a caller may wrap
;; in try. "See the earlier error" then pointed at nothing anyone saw.
(define lib-provider-failures (make-weak-eq-hashtable))

;; The first line of the load error, and when that error wraps another — the
;; CompilerException a top-level throw arrives in names only the form, "Syntax
;; error macroexpanding at (jolt/time.clj:2:1)." — the root cause's class and
;; message after it, since that is the part that says what went wrong. A trailing
;; period is dropped: the text goes inside parentheses that end the sentence.
(define (provider-failure-text c)
  (define (first-line m)
    (and (string? m)
         (let* ((n (string-length m))
                (end (let loop ((i 0))
                       (cond ((= i n) n)
                             ((char=? (string-ref m i) #\newline) i)
                             (else (loop (+ i 1))))))
                (line (substring m 0 end)))
           (and (not (string=? line "")) line))))
  (define (message-of v)
    (cond ((jolt-ex-info-record? v)
           (let ((m (jolt-ex-info-record-message v)))
             (and (not (jolt-nil? m)) (first-line (jolt-str-piece m)))))
          ((condition? v) (first-line (condition->message-string v)))
          (else #f)))
  (define (trim-period s)
    (let ((n (string-length s)))
      (if (and (> n 0) (char=? (string-ref s (- n 1)) #\.)) (substring s 0 (- n 1)) s)))
  (let* ((v (guard (_ (#t c)) (jolt-unwrap-throw c)))
         (root (let loop ((x v) (depth 0))
                 (let ((next (and (jolt-ex-info-record? x)
                                  (let ((k (jolt-ex-info-record-cause x)))
                                    (and (not (jolt-nil? k)) k)))))
                   (if (and next (< depth 64))
                       (loop (guard (_ (#t next)) (jolt-unwrap-throw next)) (+ depth 1))
                       x))))
         (top (message-of v))
         (why (and (not (eq? root v))
                   (let ((rm (message-of root))
                         (rc (and (jolt-ex-info-record? root)
                                  (let ((cn (jolt-ex-info-record-class-name root)))
                                    (and (string? cn) cn)))))
                     (cond ((and rc rm) (string-append rc ": " rm))
                           (rc rc)
                           (else rm))))))
    (cond ((and top why) (string-append (trim-period top) ", caused by " (trim-period why)))
          (top (trim-period top))
          (why (trim-period why))
          (else #f))))

(define (provider-load-failed-message class coordinate install-ns cause)
  (let ((why (and cause (provider-failure-text cause))))
    (string-append class " is provided by the " coordinate " library, which is on "
                   "the source roots but failed to load"
                   (if why
                       (string-append " (" install-ns ": " why ")")
                       (string-append " — see the earlier error from " install-ns))
                   ". This is not a missing dependency.")))

;; A JDK-shaped name jolt has no implementation for. The message does NOT name a
;; library: which one supplies java.sql or java.time is not the runtime's to say,
;; and a caller is free to write the shim themselves — declaring it through
;; :jolt/provides is the whole point. Naming a specific library here would put
;; back, as a string, the coupling RFC 0014 removed.
(define (jdk-class-name? class)
  (or (and (>= (string-length class) 5) (string=? (substring class 0 5) "java."))
      (and (>= (string-length class) 6) (string=? (substring class 0 6) "javax."))
      ;; A SIMPLE name carries no package to test — a token arrives as ZoneOffset
      ;; as often as java.time.ZoneOffset. The hierarchy answers it: reaching this
      ;; message means the class has no implementation, so a name the hierarchy
      ;; models is one jolt describes but nothing supplies. jch-known? matches the
      ;; last segment, which is exactly the simple-name case; a dotted name is
      ;; that class or none (nope.ArrayList).
      (if (dotted-name? class) (jch-known-exact? class) (jch-known? class))))

;; The class the current namespace maps a simple name to -- (:import
;; (java.security.cert CertificateFactory)) -- so that a message is about
;; java.security.cert.CertificateFactory and says a library provides it, not
;; "Unknown class CertificateFactory", which reads as a typo.
(define (imported-class-fqn class)
  (ns-class-name (chez-current-ns) class))

;; The class a static call names, spelled as the JVM reports it: a qualified
;; name as written, an imported simple name through its import, and one of the
;; default java.lang imports (Math, String, Thread) through ns.ss's canonical
;; table.
(define (static-class-fqn class)
  (cond ((hashtable-ref chez-deftype-tag-set class #f) (jch-jvm-spelling class))
        ((dotted-name? class) class)
        ((imported-class-fqn class))
        ((member class jolt-default-import-names) (jolt-default-import-canonical class))
        (else class)))

(define (unknown-class-message class)
  (let ((class (or (imported-class-fqn class) class)))
  (cond
    ;; A provider CLAIMS this class and is on the source roots, but raised while
    ;; loading. Naming it is not a catalogue — it is the dependency the caller
    ;; declared themselves, read back from their own deps.edn — and the fix is the
    ;; opposite of adding something, so the two cases must not read alike.
    ((and (lib-provider-for class)
          (eq? (unbox (vector-ref (lib-provider-for class) 3)) 'failed))
     => (lambda (_)
          (let ((p (lib-provider-for class)))
            (provider-load-failed-message class (or (vector-ref p 1) "declared")
                                          (vector-ref p 0)
                                          (jolt-with-mutex lib-claims-mu
                                            (hashtable-ref lib-provider-failures p #f))))))
    ;; The provider's own install namespace, reaching the class before it has
    ;; registered it (lib-await-provider-load!): say that, not that nothing
    ;; provides it.
    ((let ((p (lib-provider-for class)))
       (and p (eq? p (lib-loading-provider)) p))
     => (lambda (p)
          (string-append
            class " is not installed yet: this code runs in " (vector-ref p 0)
            ", which provides it, before it has registered it.")))
    ((jdk-class-name? class)
     (string-append "No dependency provides " class
                    " — a concrete implementation of the JDK classes must be "
                    "provided. A library supplies one by declaring :jolt/provides "
                    "in its deps.edn (RFC 0014)."))
    (else (string-append "Unknown class " class)))))

;; ---- emit entry points ------------------------------------------------------
;; A qualified reference whose namespace segment names a live namespace — directly
;; or through a require :as alias — is a missing VAR, not a missing class. The
;; analyzer reads any unresolved ns/name as a host static, so a typo in a
;; clojure.string call used to report "Unknown class s", naming the alias as a
;; class and sending the reader looking in the wrong place.
(define (static-miss-message class member)
  (let ((target (or (chez-resolve-alias (chez-current-ns) class) class)))
    (cond
      ((chez-ns-exists? target)
       (string-append "No such var: " class "/" member))
      ;; A class the RUNTIME implements is not a missing dependency, whatever the
      ;; member lookup did: jolt registers a constructor and an instance method
      ;; table for java.lang.StringBuilder and no statics at all, so the first
      ;; StringBuilder/... reference fell off the end of the class table and
      ;; reported "No dependency provides java.lang.StringBuilder" — advice that
      ;; cannot be taken, since register-class-provider! drops a claim on a
      ;; class the runtime already provides. The miss is the MEMBER's, and that is
      ;; the same message the class-with-statics path already gives (jolt#983).
      ((runtime-provides-class? (or (imported-class-fqn class) class))
       (string-append "No matching field or method: " class "/" member))
      ;; and so is one a library or a deftype gave a constructor: the class is
      ;; there, only this static is not. (InetSocketAddress/createUnresolved)
      ;; before jolt.socket had it said "No dependency provides
      ;; java.net.InetSocketAddress" with InetSocketAddress loaded and working.
      ((lookup-class class-ctors-tbl (or (imported-class-fqn class) class))
       (string-append "No matching field or method: " class "/" member))
      (else (unknown-class-message class)))))

;; A member the class does not have is a miss, including a java.lang.Class
;; instance method: (Math/getName) and (. Math getName) have no static to call on
;; the JVM either. (.getName Math) is the Class-object call, and it reaches the
;; class value through the instance path, not through here. This used to fall
;; back to the Class instance table, which answered "Math" for (Math/getName)
;; where the JVM refuses the call.
;; Unique miss marker: the registry holds fields and methods in one table, and a
;; field may legitimately hold a falsy value (Boolean/FALSE is #f), so absence
;; cannot be read off a #f result.
(define host-static-miss (list 'host-static-miss))
;; A static FIELD whose value can only be made once clojure.core has loaded:
;; PersistentTreeMap/EMPTY is (sorted-map), and the sorted collections are minted
;; by the overlay (25-sorted.clj), which runs after this file. The registry holds
;; the thunk, and the first read runs it and keeps the answer, so every read
;; after that is the same object, as a JVM static final is. Two threads racing
;; the first read each run it; the CAS keeps one answer and both return that.
(define static-deferred-unset (list 'static-deferred-unset))
(define-record-type (static-deferred make-static-deferred* static-deferred?)
  (fields thunk cell) (nongenerative jolt-static-deferred-v1))
(define (make-static-deferred thunk)
  (make-static-deferred* thunk (box static-deferred-unset)))
(define (static-deferred-force d)
  (let* ((b (static-deferred-cell d)) (v (unbox b)))
    (if (not (eq? v static-deferred-unset))
        (begin (memory-order-acquire) v)
        (let ((nv ((static-deferred-thunk d))))
          ;; publish nv's fields before the box points at it (arm64)
          (memory-order-release)
          (if (sa-box-cas! b static-deferred-unset nv)
              nv
              (let ((winner (unbox b)))
                (memory-order-acquire)
                winner))))))
(define (static-value v) (if (static-deferred? v) (static-deferred-force v) v))
(define (host-static-ref class member) (host-static-ref* class member #t))
;; AUTOLOAD? says what a miss may still load: #t, the provider of the class and
;; then the one claiming the member; 'member, only the second, once the first has
;; had its look; #f, nothing. Each gets one look again: what it did not register
;; misses then for good, and a provider settled earlier would otherwise be waited
;; on and answered #t on every retry.
(define (host-static-ref* class member autoload?)
  (let ((cell (mutable-static-cell class member #f)))
    (if cell
        (vector-ref cell 0)
        (let ((h (lookup-class class-statics-tbl class)))
          (if h
              (let ((v (hashtable-ref h member host-static-miss)))
                (cond
                  ((not (eq? v host-static-miss)) (static-value v))
                  ;; a member a lazy host shim adds to this class (Runtime/getRuntime)
                  ((lazy-shims-static! class member) (host-static-ref* class member autoload?))
                  ;; The class is in, but its provider may still be loading, or
                  ;; the registrations held against its claim still replaying:
                  ;; the class lands with its first member and the rest follow.
                  ;; Wait for both, as for a class miss, and look again once.
                  ((and (eq? autoload? #t) (lib-await-provider-load! class))
                   (host-static-ref* class member 'member))
                  ((and autoload? (lib-static-autoload! class member))
                   (host-static-ref* class member #f))
                  (else (throw-jvm (quote IllegalArgumentException) (string-append "No matching field or method: " class "/" member)))))
              ;; class miss — autoload the provider that declares the class (the
              ;; java.time base, jolt.socket, or a library that installs it) and
              ;; retry once. A claimed class cannot be a hit before its claimer
              ;; has loaded, so the miss is where resolution belongs (jolt#914).
              (cond
                ((and (eq? autoload? #t) (lib-try-autoload! class))
                 (host-static-ref* class member 'member))
                ;; a runtime class with no statics of its own (StringBuilder)
                ;; misses here, and a library may claim one on it
                ((and autoload? (lib-static-autoload! class member))
                 (host-static-ref* class member #f))
                (else (throw-jvm (quote IllegalArgumentException) (static-miss-message class member)))))))))

(define (host-static-call class member . args)
  ;; the registry's one rule: a procedure is a method to call, anything else is
  ;; a field value — which answers a zero-argument access and nothing more.
  ;; Applying the field's value used to raise Chez's bare "attempt to apply
  ;; non-procedure" with no message.
  (let ((v (host-static-ref class member)))
    (cond ((procedure? v)
           (if (host-arity-ok? v (length args) #f)
               (apply v args)
               ;; the compiler's miss for a static call with no overload of that
               ;; arity — (String/valueOf ca 0) is "No matching method valueOf
               ;; found taking 2 args for class java.lang.String", not
               ;; valueOf(char[]) with the 0 thrown away.
               (throw-jvm (quote IllegalArgumentException)
                 (string-append "No matching method " member " found taking "
                                (number->string (length args)) " args for class "
                                (static-class-fqn class)))))
          ((null? args) v)
          (else (throw-jvm (quote IllegalArgumentException)
                  (string-append class "/" member " is a static field; it takes no arguments"))))))

;; ---- per-site caches -----------------------------------------------------------
;; The emitter hoists one of these per `Class/member` site (backend_scheme.clj),
;; the same shape as jolt-instance-site. Without it every evaluation hashed the
;; class and member strings two or three times over — mutable-static-cell, then
;; lookup-class, then the member table — which put Long/MIN_VALUE at ~58 ns and a
;; Long/numberOfLeadingZeros call at ~142 ns against the JVM's ~2, and made
;; test.check's generators spend a fifth of their time in string-hash.
;;
;; A site holds #f or #(epoch kind value): kind 'cell is a mutable static's cell
;; (read through on every hit, so a set-static-field! is seen), 'val a registered
;; value, 'proc the procedure a call site applies. It is valid while the registry
;; epoch has not moved (host-static-epoch above). A miss that raises or autoloads
;; caches nothing and takes the uncached path, so its errors and its provider
;; loading stay exactly host-static-ref's.
(define (host-static-site-make) (vector #f))
(define (host-static-site-hit site)
  (let ((st (vector-ref site 0)))
    (and st (fx=? (vector-ref st 0) (host-static-epoch)) st)))
;; What CLASS/MEMBER resolves to without raising or loading anything:
;; (values kind value), or (values #f #f) when only the slow path can answer.
(define (host-static-resolve class member)
  (let ((cell (mutable-static-cell class member #f)))
    (if cell
        (values 'cell cell)
        (let ((h (lookup-class class-statics-tbl class)))
          (if h
              (let ((v (hashtable-ref h member host-static-miss)))
                (if (eq? v host-static-miss) (values #f #f) (values 'val (static-value v))))
              (values #f #f))))))

(define (host-static-ref-site site class member)
  (let ((st (host-static-site-hit site)))
    (if st
        (let ((v (vector-ref st 2)))
          (if (eq? (vector-ref st 1) 'cell) (vector-ref v 0) v))
        (host-static-ref-site-miss site class member))))
(define (host-static-ref-site-miss site class member)
  ;; the epoch is read BEFORE resolving: a write landing after it leaves the entry
  ;; already stale rather than valid for a table it never saw
  (let ((e (host-static-epoch)))
    (memory-order-acquire)
    (let-values (((kind v) (host-static-resolve class member)))
      (if kind
          ;; a release before the store that publishes the entry: on a weakly
          ;; ordered machine (ARM64) another thread could otherwise see the new
          ;; entry before its slots, and apply a stale procedure
          (begin (memory-order-release)
                 (vector-set! site 0 (vector e kind v))
                 (if (eq? kind 'cell) (vector-ref v 0) v))
          (host-static-ref class member)))))

;; A call site: (host-static-proc-site site class member n) answers the procedure
;; the n-argument call applies, so the call itself is a plain application with no
;; rest list. A field read with no arguments answers a thunk over the field. What
;; host-static-call would raise (an arity miss, a field given arguments, an
;; unknown member) is never cached: the answer is a procedure that makes the
;; uncached call, so the error, and any provider load, happen exactly as before.
(define (host-static-proc-site site class member n)
  (let ((st (host-static-site-hit site)))
    (if st
        (vector-ref st 2)
        (host-static-proc-site-miss site class member n))))
;; The same, open-coded at the call site (the Chez back end emits it, #1713): the
;; hit is a slot read and an epoch compare, where the procedure above was three
;; calls -- itself, host-static-site-hit, host-static-epoch -- ahead of the
;; method, on every Character/isWhitespace a scanner makes per character.
(sa-define-sourced-syntax host-static-proc-site/i
  (syntax-rules ()
    ((_ site0 class member n)
     (let* ((site site0) (st (vector-ref site 0)))
       (if (and st (fx= (vector-ref st 0) (unbox host-static-epoch-box)))
           (vector-ref st 2)
           (host-static-proc-site-miss site class member n))))))
(define (host-static-proc-site-miss site class member n)
  (let ((e (host-static-epoch)))
    (memory-order-acquire)
    (let-values (((kind v) (host-static-resolve class member)))
      (let ((p (cond
                 ((not kind) #f)
                 ;; a mutable static's value can change between calls, and whether
                 ;; it is a procedure decides call-or-field per call; leave it on
                 ;; the uncached path (they are clojure.lang.RT/Compiler flags)
                 ((eq? kind 'cell) #f)
                 ((procedure? v) (and (host-arity-ok? v n #f) v))
                 ((fx=? n 0) (lambda () v))
                 (else #f))))
        (if p
            (begin (memory-order-release) (vector-set! site 0 (vector e 'proc p)) p)
            (lambda args (apply host-static-call class member args)))))))

;; (. Class member) with no arguments is ambiguous on the JVM too: it reads a
;; static FIELD when one exists and otherwise calls a no-arg static method. jolt
;; keeps one registry for both, so the decision is by what is registered — a
;; procedure is a method to call, anything else is a field value. Without this
;; the dot form applied a field's value as a zero-arg procedure.
(def-var! "jolt.host" "static-member"
  (lambda (class member)
    (let ((v (static-member-value class member)))
      (if (procedure? v) (v) v))))
;; host-static-ref, cached eq? on the member's literal: a site passes the same two strings
;; each time, and to look a class up by its full name hashes two spellings of it. An entry
;; is #(epoch class value), good while no static has been registered since.
(define static-member-cache (make-weak-eq-hashtable))
(define static-member-cache-mu (make-mutex))
(define (static-member-value class member)
  (let ((e (hashtable-ref static-member-cache member #f)))
    (if (and e (eq? (vector-ref e 1) class) (fx=? (vector-ref e 0) (host-static-epoch)))
        (vector-ref e 2)
        ;; the epoch is read before the lookup, as a site's is (host-static-ref-site-miss)
        (let ((epoch (host-static-epoch)))
          (memory-order-acquire)
          (let-values (((kind v) (host-static-resolve class member)))
            (cond ((eq? kind 'val)
                   (let ((e (vector epoch class v)))
                     (memory-order-release)
                     (jolt-with-mutex static-member-cache-mu (hashtable-set! static-member-cache member e))
                     v))
                  ;; a static that can be set, or one that is not there yet
                  (else (host-static-ref class member))))))))

;; What constructs CLASS, as #(epoch ctor mask) with the argument counts it takes (#f for
;; a program's own type, whose fields say), or #f. Cached eq? on the name object:
;; (Name. …) compiles to (host-new "ns.Name" …) with the name as a literal, so every
;; construction at a site passes the same string, and lookup-class hashed it — twice on
;; a miss of the qualified spelling — per object built. core.logic builds a
;; Substitutions per binding step. Stamped with class-ctor-epoch, read BEFORE the lookup
;; so a racing registration can only understamp; a miss is not cached, so the autoload
;; and var paths below still run every time they are needed.
(define host-new-cache (make-weak-eq-hashtable))
(define host-new-cache-mu (make-mutex))
(define (host-ctor-entry class)
  (let ((e (hashtable-ref host-new-cache class #f)))
    (if (and e (fx= (vector-ref e 0) class-ctor-epoch))
        e
        (let* ((epoch class-ctor-epoch)
               (ctor (lookup-class class-ctors-tbl class)))
          (and ctor
               (let ((e (vector epoch ctor (ctor-arity-mask class ctor))))
                 (jolt-with-mutex host-new-cache-mu (hashtable-set! host-new-cache class e))
                 e))))))
(define (ctor-arity-mask class ctor)
  (if (deftype-tag-of-name class)
      #f
      (let ((row (and (eq? ctor (lookup-class host-class-ctors-tbl class))
                      (or (hashtable-ref host-ctor-arities class #f)
                          (hashtable-ref host-ctor-arities (short-class-name class) #f)))))
        (if (and row (not (eq? (car row) 'varargs)))
            (host-arities->mask row #f)
            (procedure-arity-mask ctor)))))
(define (host-new-ctor class) (let ((e (host-ctor-entry class))) (and e (vector-ref e 1))))
;; The ctor of E, CLASS's entry, when it takes N arguments, else #f.
(define (ctor-taking e class n)
  (let ((mask (vector-ref e 2)))
    (and (if mask (bitwise-bit-set? mask n) (type-ctor-takes? (deftype-tag-of-name class) n))
         (vector-ref e 1))))
(define (no-matching-ctor class)
  (throw-jvm 'IllegalArgumentException
             (string-append "No matching ctor found for " (jclass-tostring (jolt-class-for (static-class-fqn class))))))
;; The ctor of CLASS that takes N arguments, or #f: one the runtime or a loaded
;; library has.
(define (host-ctor-for class n)
  (let ((e (or (host-ctor-entry class) (and (lazy-shims-class! class) (host-ctor-entry class)))))
    (and e (ctor-taking e class n))))
(define (host-new class . args) (host-new* class args #t))
(define (host-new* class args autoload?)
  (let ((e (host-ctor-entry class)))
    (cond
      (e (apply (or (ctor-taking e class (length args)) (no-matching-ctor class)) args))
      ;; the constructor may live in a provider that has not loaded yet — autoload
      ;; and retry once before falling through to the var / no-ctor paths.
      ((and autoload? (lib-try-autoload! class)) (host-new* class args #f))
      (else
       (let ((mapped (ns-class-name (chez-current-ns) class)))
         (cond
           ;; a simple name the current namespace maps to a class: one that code
           ;; built at run time hands over, since the analyzer passes a mapped
           ;; name's class in full
           ((and mapped (host-ctor-entry mapped)) (host-new* mapped args #f))
           ;; (clojure.core$inc.): a named fn's class, which print-dup writes
           ;; for a fn as #=(clojure.core$inc. ). The JVM makes a fresh instance
           ;; of the class; a fn here is its own only instance.
           ((and (null? args) (fn-class-instance class)))
           ;; a ctor for a class some provider CLAIMS, that never resolved,
           ;; is that provider's absence — name it. So is one for a class jolt
           ;; knows nothing about at all: an :import of com.nosuch.Thing
           ;; succeeds here (a library may import a class it never touches),
           ;; and "No matching ctor found for class Thing" then read as an
           ;; arity mismatch on a class that exists (#1683). Only a class jolt
           ;; does have — statics, or a place in the class graph — is a
           ;; genuinely missing ctor.
           ((or (lib-provider-for class) (not (host-class-known? class)))
            (throw-jvm (quote IllegalArgumentException) (unknown-class-message class)))
           (else (no-matching-ctor class))))))))

;; The fn a var holds whose class is CLASS (ns$name, munged), or #f. Only a
;; top-level fn's class names a var: one with a further $ (ns$f$fn__12) is a
;; literal inside another, and no var holds it.
(define (fn-class-instance class)
  (let* ((dollar (let loop ((i 0))
                   (cond ((fx=? i (string-length class)) #f)
                         ((char=? (string-ref class i) #\$) i)
                         (else (loop (fx+ i 1))))))
         (rest (and dollar (substring class (fx+ dollar 1) (string-length class)))))
    (and rest
         (not (memv #\$ (string->list rest)))
         (let* ((ns (compiler-demunge (substring class 0 dollar)))
                (cell (var-cell-lookup ns (compiler-demunge rest))))
           (and cell (var-cell-defined? cell)
                (let ((f (var-cell-root cell)))
                  (and (procedure? f)
                       (equal? (jolt-class-name f) class)
                       f)))))))

;; (Name. arg …) at a call site that keeps the constructor it resolved (the
;; backend emits host-new-site/i on Chez): the box holds (epoch . ctor), stamped
;; with class-ctor-epoch as host-new-cache is, and a hit calls the ctor with the
;; arguments in place -- no class-name hash, rest list or apply per object, which
;; was most of a tools.reader reader's construction. Only a registered ctor is
;; kept; the autoload and var paths stay host-new's, every time.
(define (host-new-site-make) (box #f))
(define (host-new-site-miss site class . args)
  (apply (host-new-site-resolve site class (length args)) args))
(sa-define-sourced-syntax host-new-site/i
  (syntax-rules ()
    ((_ site0 class arg ...)
     (let* ((site site0) (c (unbox site)))
       (if (and c (fx= (car c) class-ctor-epoch))
           ((cdr c) arg ...)
           (host-new-site-miss site class arg ...))))))

;; The constructor alone, for a caller that writes the call out itself: a call a
;; macro makes has no source position, so a throwable built by it had no line. The site
;; always passes N arguments, so the constructor it keeps is one that takes them.
(define (host-new-site-resolve site class n)
  (let ((e (host-ctor-entry class)))
    (if e
        (let ((ctor (or (ctor-taking e class n) (no-matching-ctor class))))
          (memory-order-release)
          (set-box! site (cons (vector-ref e 0) ctor))
          ctor)
        (lambda args (apply host-new class args)))))
(sa-define-sourced-syntax host-new-site-ctor/i
  (syntax-rules ()
    ((_ site0 class n)
     (let* ((site site0) (c (unbox site)))
       (if (and c (fx= (car c) class-ctor-epoch))
           (cdr c)
           (host-new-site-resolve site class n))))
    ;; a seed minted before the site gave its count passes none
    ((_ site class) (lambda args (apply host-new class args)))))

;; Does jolt know CLASS — a simple, imported or qualified name — as a class, ctor
;; or no ctor: the runtime registers statics or a ctor for it, or the class graph
;; models it (java.lang.Number, an interface).
(define (host-class-known? class)
  (let ((fqn (static-class-fqn class)))
    (or (runtime-provides-class? fqn)
        (lookup-class class-statics-tbl fqn)
        (and (jch-registered-name fqn) #t)
        (jch-interface? fqn))))
